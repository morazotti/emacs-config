;; -*- lexical-binding: t; -*-

;; O `omp acp' desliga a geração automática de título (PI_NO_TITLE), então as
;; sessões criadas pelo agent-shell ficam com o título vazio e o seletor de
;; sessões mostra "Untitled".  O primeiro registro do .jsonl da sessão é um
;; "title slot" de tamanho fixo (256 bytes, com padding); aqui o preenchemos
;; in place.  O título sai de uma chamada `omp -p' a um modelo pequeno com um
;; prompt adaptado do `title-fork.md' do omp (cartão "emoji CÓDIGO: título");
;; se a chamada falhar, usa-se o próprio prompt do usuário, truncado.

(require 'cl-lib)
(require 'json)
(require 'map)
(require 'subr-x)

(declare-function agent-shell--state "agent-shell")
(declare-function agent-shell-subscribe-to "agent-shell")

(defconst omp-session-title-slot-size 256
  "Tamanho em bytes, fixo, do registro de título no início do .jsonl do omp.")

(defcustom omp-session-title-max-length 80
  "Máximo de caracteres do título gravado numa sessão do omp."
  :type 'natnum
  :group 'agent-shell)

(defcustom omp-sessions-directory (expand-file-name "~/.omp/agent/sessions/")
  "Diretório onde o omp guarda os .jsonl das sessões."
  :type 'directory
  :group 'agent-shell)

(defcustom omp-session-title-command '("omp")
  "Comando (e argumentos iniciais) usado para gerar títulos via `omp -p'."
  :type '(repeat string)
  :group 'agent-shell)

(defcustom omp-session-title-model "anthropic/claude-haiku-5-5"
  "Modelo usado para gerar os títulos."
  :type 'string
  :group 'agent-shell)

(defcustom omp-session-title-backfill-jobs 4
  "Quantas gerações de título `omp-session-title-backfill' roda em paralelo."
  :type 'natnum
  :group 'agent-shell)

(defconst omp-session-title--system-prompt
  "You name coding-agent sessions with a small card plus a title. Write the card and a 3-6 word title for the task in the next message, in the language of the user's own message.

- emoji: the most specific emoji picture of this session's subject, one that tells it apart from the user's other sessions in the same project: the concrete object or feature the title names (🌲 for a directory walker, 🔕 for muting notifications); a mascot or symbol whenever the session is about that language, tool or service (🐳 for Docker builds), never just because the project is written in it; 🐛, 🧪 or ⚡ only when the session is about that very thing, never as a stand-in for the kind of work (any fix, test or speedup); never a generic ✨, 🚀, 🔧, ⚙️ or 🧩.
- code: 1-6 capital letters or digits, never more, that name the subject at a glance, made from one word or name in the title: the whole word when it has 6 letters or fewer (SEED, SCOPE, FREEZE, Z3, 404), else cut to its first syllable or leading consonants (PROV for provider, FLBK for fallback). Never initials of several words unless the user writes them so (CTA, SDK), nor a code that passes for an unrelated name.
- Title: imperative phrase built from the user's own key words: the feature, component, or error they name. Avoid vague filler like \"logic\", \"issues\", \"functionality\".
- No task to name (greeting, acknowledgement, gibberish, or a request too vague to name without context you cannot see)? Answer `<title/>`.
- No quotes, trailing punctuation, or explanation.

Output exactly one line: `<title emoji=\"🅿️\" code=\"PARK\">Fix flaky park tests</title>` (your own emoji, code and title), or `<title/>`."
  "Prompt de sistema da geração de títulos (cartão + título).")

(defun omp-session-title--normalize (text)
  "Colapsa espaços de TEXT e trunca em `omp-session-title-max-length'.
Retorna nil se sobrar texto vazio."
  (let ((title (string-trim (replace-regexp-in-string "[ \t\n\r\f]+" " " text))))
    (unless (string-empty-p title)
      (if (> (length title) omp-session-title-max-length)
          (concat (string-trim-right
                   (substring title 0 (1- omp-session-title-max-length)))
                  "…")
        title))))

(defun omp-session-title--parse (output)
  "Extrai \"EMOJI CÓDIGO: título\" da saída OUTPUT do modelo, ou nil.
Aceita `<title emoji=\"..\" code=\"..\">texto</title>' e a variante
`<title emoji=\"..\" code=\"..\" title=\"texto\"/>'."
  (when (string-match "<title\\b\\([^>]*\\)>\\([^<]*\\)" output)
    (let* ((attrs (match-string 1 output))
           (raw-body (match-string 2 output))
           (body (if (string-suffix-p "/" (string-trim-right attrs))
                     ""
                   (string-trim raw-body)))
           (attr (lambda (name)
                   (and (string-match (format "%s=\"\\([^\"]*\\)\"" name) attrs)
                        (match-string 1 attrs))))
           (title (if (string-empty-p body) (funcall attr "title") body))
           (prefix (string-join
                    (seq-remove #'string-empty-p
                                (delq nil (list (funcall attr "emoji")
                                                (funcall attr "code"))))
                    " ")))
      (unless (or (null title) (string-empty-p (string-trim title)))
        (if (string-empty-p prefix)
            (string-trim title)
          (concat prefix ": " (string-trim title)))))))

(defun omp-session-title--generate (text callback)
  "Gera um título para TEXT com `omp -p' e chama CALLBACK com ele (ou nil).
Assíncrono.  CALLBACK recebe nil se o comando falhar ou o modelo não
achar tarefa a nomear."
  (let ((out (generate-new-buffer " *omp-title*"))
        (err (generate-new-buffer " *omp-title-err*"))
        (clip (substring text 0 (min (length text) 2000)))
        (default-directory temporary-file-directory)
        (locale-coding-system 'utf-8)
        (coding-system-for-read 'utf-8))
    (condition-case nil
        (process-send-eof
         (make-process
          :name "omp-title" :buffer out :stderr err :noquery t
          :connection-type 'pipe
          :command (append omp-session-title-command
                           (list "-p" "--no-session" "--no-tools" "--no-lsp"
                                 "--no-extensions" "--no-skills" "--no-rules"
                                 "--no-title" "--thinking" "off"
                                 "--model" omp-session-title-model
                                 "--system-prompt" omp-session-title--system-prompt
                                 (format "<user>\n%s\n</user>" clip)))
          :sentinel (lambda (proc _event)
                      (unless (process-live-p proc)
                        (let ((title (and (zerop (process-exit-status proc))
                                          (with-current-buffer out
                                            (omp-session-title--parse (buffer-string))))))
                          (kill-buffer out)
                          (kill-buffer err)
                          (funcall callback title))))))
      (error (kill-buffer out)
             (kill-buffer err)
             (funcall callback nil)))))

(defun omp-session-title--serialize (title padding)
  "Serializa o registro de título de TITLE com PADDING espaços, em bytes."
  (let ((json (json-serialize
               `((type . "title") (v . 1) (title . ,title) (source . "auto")
                 (updatedAt . ,(format-time-string "%FT%T.%3NZ" nil t))
                 (pad . ,(make-string padding ?\s))))))
    (concat (if (multibyte-string-p json) (encode-coding-string json 'utf-8) json)
            "\n")))

(defun omp-session-title--slot (title)
  "Retorna o registro de TITLE com exatamente `omp-session-title-slot-size' bytes.
Encurta TITLE se necessário.  Retorna nil se nem o título vazio couber."
  (let ((size omp-session-title-slot-size))
    (when (<= (length (omp-session-title--serialize "" 0)) size)
      (while (> (length (omp-session-title--serialize title 0)) size)
        (setq title (concat (string-trim-right
                             (substring title 0 (- (length title) 2)))
                            "…")))
      (omp-session-title--serialize
       title (- size (length (omp-session-title--serialize title 0)))))))

(defun omp-session-title--file (session-id)
  "Retorna o .jsonl da sessão SESSION-ID do omp, ou nil."
  (car (file-expand-wildcards
        (expand-file-name (format "*/*_%s.jsonl" session-id)
                          omp-sessions-directory))))

(defun omp-session-title--slot-empty-p (file)
  "Non-nil se o início de FILE é um registro de título vazio e válido."
  (let ((size omp-session-title-slot-size))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file nil 0 size)
      (and (= (buffer-size) size)
           (eq (char-before (point-max)) ?\n)
           (let ((slot (ignore-errors
                         (json-parse-string
                          (decode-coding-string (buffer-string) 'utf-8)
                          :object-type 'alist))))
             (and (equal (alist-get 'type slot) "title")
                  (stringp (alist-get 'title slot))
                  (string-empty-p (string-trim (alist-get 'title slot)))))))))

(defun omp-session-title--write (file title)
  "Grava TITLE no registro de título de FILE, se ainda estiver vazio.
Mantém o tamanho do arquivo.  Retorna non-nil se gravou."
  (when-let* ((title (omp-session-title--normalize title))
              (slot (omp-session-title--slot title))
              ((omp-session-title--slot-empty-p file)))
    (let ((coding-system-for-write 'no-conversion))
      (write-region slot nil file 0 'silent))
    t))

(defun omp-session-title-set (session-id title)
  "Grava TITLE na sessão SESSION-ID do omp, se ela ainda não tem título."
  (when-let* ((file (omp-session-title--file session-id)))
    (omp-session-title--write file title)))

(defun omp-session-title--first-user-text (file)
  "Retorna o texto da primeira mensagem do usuário em FILE, ou nil.
Lê só o começo do arquivo."
  (with-temp-buffer
    (insert-file-contents file nil 0 (* 512 1024))
    (goto-char (point-min))
    (catch 'found
      (while (not (eobp))
        (let* ((record (ignore-errors
                         (json-parse-string
                          (buffer-substring (pos-bol) (pos-eol))
                          :object-type 'alist :array-type 'list)))
               (message (alist-get 'message record))
               (content (alist-get 'content message))
               (text (if (stringp content)
                         content
                       (mapconcat (lambda (block)
                                    (if (equal (alist-get 'type block) "text")
                                        (or (alist-get 'text block) "")
                                      ""))
                                  content "\n"))))
          (when (and (equal (alist-get 'type record) "message")
                     (equal (alist-get 'role message) "user")
                     (member (alist-get 'attribution message) '(nil "user"))
                     (not (string-blank-p text)))
            (throw 'found text)))
        (forward-line 1)))))

(defun omp-session-title-backfill (&optional on-done)
  "Dá título às sessões do omp que ainda não têm, a partir do 1º prompt de cada.
Assíncrono, com até `omp-session-title-backfill-jobs' gerações em paralelo.
Chama ON-DONE com o número de sessões tituladas ao terminar."
  (interactive)
  (let* ((queue (delq nil
                      (mapcar (lambda (file)
                                (when-let* (((omp-session-title--slot-empty-p file))
                                            (text (omp-session-title--first-user-text file)))
                                  (cons file text)))
                              (file-expand-wildcards
                               (expand-file-name "*/*.jsonl" omp-sessions-directory)))))
         (total (length queue))
         (done 0)
         (titled 0)
         (running 0))
    (cl-labels
        ((finish ()
           (message "omp: %d de %d sessões tituladas" titled total)
           (when on-done (funcall on-done titled)))
         (pump ()
           (while (and queue (< running omp-session-title-backfill-jobs))
             (let ((job (pop queue)))
               (cl-incf running)
               (omp-session-title--generate
                (cdr job)
                (lambda (title)
                  (cl-decf running)
                  (cl-incf done)
                  (when (omp-session-title--write (car job) (or title (cdr job)))
                    (cl-incf titled))
                  (message "omp: títulos %d/%d" done total)
                  (if (= done total) (finish) (pump))))))))
      (if (zerop total)
          (finish)
        (pump)))))

(defun omp-session-title--on-event (shell-buffer event)
  "Titula a sessão de SHELL-BUFFER a partir de EVENT (`session-title-changed')."
  (when (buffer-live-p shell-buffer)
    (with-current-buffer shell-buffer
      (let ((state (agent-shell--state)))
        (when-let* (((eq (map-nested-elt state '(:agent-config :identifier)) 'omp))
                    (id (map-nested-elt state '(:session :id)))
                    (text (map-nested-elt event '(:data :title))))
          (omp-session-title--generate
           text
           (lambda (title) (omp-session-title-set id (or title text)))))))))

(defun omp-session-title--subscribe ()
  "Em `agent-shell-mode-hook': titula a sessão quando ela receber o 1º prompt."
  (let ((shell-buffer (current-buffer)))
    (agent-shell-subscribe-to
     :shell-buffer shell-buffer
     :event 'session-title-changed
     :on-event (lambda (event) (omp-session-title--on-event shell-buffer event)))))

(with-eval-after-load 'agent-shell
  (add-hook 'agent-shell-mode-hook #'omp-session-title--subscribe))

(provide 'ai-agent-omp-config)
