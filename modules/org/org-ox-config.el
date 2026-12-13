;; org-export hook: if I have compiled the file once this session  -*- lexical-binding: t; -*-
;; it must redo it async each save
(defun my/org-export-and-set-async-hook ()
  (interactive)
  (org-export-dispatch)
  (setq-local local-org-export-dispatch-last-action
	      (append (list (car org-export-dispatch-last-action)
			    'async)
		      (if (eq (cadr org-export-dispatch-last-action) 'async)
			  (cddr org-export-dispatch-last-action)
			(cdr org-export-dispatch-last-action)))))

(defun my/org-export-run-on-save ()
  (interactive)
  (when (bound-and-true-p local-org-export-dispatch-last-action)
    (setq org-export-dispatch-last-action local-org-export-dispatch-last-action)
    (org-export-dispatch 1)))

(defun my/org-latex-centering-filter (text backend info)
  "Adiciona \\centering automaticamente dentro de blocos figure no LaTeX."
  (when (org-export-derived-backend-p backend 'latex)
    (replace-regexp-in-string "\\\\begin{figure}" "\\\\begin{figure}\n\\\\centering" text)))

(if (bound-and-true-p org-export-filter-special-block-functions)
    (add-to-list 'org-export-filter-special-block-functions
		 'my/org-latex-centering-filter)
  (setq org-export-filter-special-block-functions (list 'my/org-latex-centering-filter)))

(use-package org-re-reveal)
;; Rodapés numerados por slide: com `t' (padrão) a referência recebe o número
;; global e a definição o local, e os passos de :passos: (cópias do mesmo
;; slide) mostram 1, 2, 3... enquanto a nota diz 1.  Exige também
;; `org-footnote-section' nil, definida no próprio .org (Local Variables).
(setq org-re-reveal-footnotes-use-user-labels nil)
(require 'org-reveal-steps)

;; templates de apresentação: submódulos git em templates/, montados em
;; cada apresentação como submódulo (M-x my/presentation-new).  Módulos
;; (my/presentation-modules) são submódulos do mesmo jeito, independentes de
;; tema, e entram com um #+SETUPFILE depois do template.
(defvar my/presentation-templates-dir
   (expand-file-name "templates" user-emacs-directory)
  "Diretório com os templates e módulos de apresentação (submódulos git).")

(defvar my/presentation-templates
  '(("reveal-quanta" :mount "quanta" :setupfile "quanta.setup"))
  "Templates: nome do diretório em `my/presentation-templates-dir',
pasta onde o submódulo é montado na apresentação e setupfile do org.")

(defvar my/presentation-modules
  '(("reveal-anima" :mount "anima" :setupfile "anima.setup"))
  "Módulos que servem a qualquer template, no formato de
`my/presentation-templates'.")

(defun my/--git (dir &rest args)
  "Roda git ARGS em DIR; erro com a saída do git se falhar."
  (let ((default-directory (file-name-as-directory dir)))
    (with-temp-buffer
      (unless (zerop (apply #'process-file "git" nil t nil args))
        (error "git %s: %s" (string-join args " ") (string-trim (buffer-string))))
      (string-trim (buffer-string)))))

(defun my/presentation--add-submodule (dir name spec)
  "Monta NAME (de `my/presentation-templates-dir') em DIR conforme SPEC.
Devolve a linha #+SETUPFILE correspondente."
  (let* ((mount (plist-get spec :mount))
         (local (expand-file-name name my/presentation-templates-dir))
         (url (my/--git local "remote" "get-url" "origin")))
    (if (file-exists-p (expand-file-name mount dir))
        (message "%s/ já existe; submódulo não adicionado" mount)
      ;; Clona do template local (sem rede) e aponta o submódulo para o remoto.
      (my/--git dir "-c" "protocol.file.allow=always"
                "submodule" "add" local mount)
      (my/--git dir "submodule" "set-url" mount url)
      (my/--git dir "add" ".gitmodules"))
    (format "#+SETUPFILE: %s/%s" mount (plist-get spec :setupfile))))

(defun my/presentation-new (dir template modules)
  "Cria (ou prepara) a apresentação em DIR com TEMPLATE e MODULES."
  (interactive
   (list (read-directory-name "Diretório da apresentação: ")
         (completing-read "Template: " my/presentation-templates nil t
                          nil nil (caar my/presentation-templates))
         (completing-read-multiple "Módulos (vírgula separa; vazio: nenhum): "
                                   my/presentation-modules nil t
                                   (mapconcat #'car my/presentation-modules ","))))
  (make-directory dir t)
  (unless (file-directory-p (expand-file-name ".git" dir))
    (my/--git dir "init"))
  (let ((org (expand-file-name "present.org" dir))
        (setupfiles
         (cons (my/presentation--add-submodule
                dir template (cdr (assoc template my/presentation-templates)))
               (mapcar (lambda (m)
                         (my/presentation--add-submodule
                          dir m (cdr (assoc m my/presentation-modules))))
                       modules))))
    (unless (file-exists-p org)
      (with-temp-file org
        (insert (format "#+title: \n#+author: %s\n#+email: %s\n#+language: pt-br\n%s\n\n* \n"
                        user-full-name user-mail-address
                        (string-join setupfiles "\n")))))
    (find-file org)
    (goto-char (point-min))
    (end-of-line)))

(defun my/presentation-add-module (module)
  "Acrescenta MODULE à apresentação do .org atual.
Monta o submódulo no diretório do arquivo e põe o #+SETUPFILE dele depois
do último #+SETUPFILE do buffer (ou no início)."
  (interactive
   (list (completing-read "Módulo: " my/presentation-modules nil t)))
  (unless (derived-mode-p 'org-mode)
    (user-error "Use num buffer .org de apresentação"))
  (let ((line (my/presentation--add-submodule
               default-directory module (cdr (assoc module my/presentation-modules)))))
    (save-excursion
      (goto-char (point-min))
      (let ((case-fold-search t)
            (pos (point-min)))
        (while (re-search-forward "^[ \t]*#\\+SETUPFILE:.*$" nil t)
          (setq pos (line-beginning-position 2)))
        (goto-char pos)
        (unless (bolp) (insert "\n"))
        (unless (save-excursion
                  (re-search-backward (concat "^" (regexp-quote line) "$") nil t))
          (insert line "\n"))))))

(require 'org-reveal-transient)

;; fixes preview with #+cite_export malforming
(defun my/fix-org-cite-export-parsing (info)
  "Fix the :cite-export data type before Org attempts to process it.
Converts strings (\"biblatex opt\") or symbols ('bibtex) into lists."
  (let ((cite-export (plist-get info :cite-export)))
    (cond
     ;; Case 1: It is a string (Yu Huang's email bug)
     ;; Ex: "biblatex backend=biber" -> (biblatex "backend=biber")
     ((stringp cite-export)
      (let* ((parts (split-string cite-export))
             (processor (intern (car parts)))
             (args (cdr parts)))
        (plist-put info :cite-export (cons processor args))))

     ;; Case 2: It is a loose symbol (Your initial error)
     ;; Ex: 'bibtex -> (bibtex)
     ((symbolp cite-export)
      (plist-put info :cite-export (list cite-export)))))
  info)

;; Apply the advice to run BEFORE feature processing
(advice-add 'org-export-process-features :before #'my/fix-org-cite-export-parsing)

;; allows correct quotation on portuguese export
(add-to-list 'org-export-smart-quotes-alist
	     '("pt"
	       (primary-opening   :utf-8 "“" :html "&ldquo;" :latex "\\enquote{"  :texinfo "``")
	       (primary-closing   :utf-8 "”" :html "&rdquo;" :latex "}"           :texinfo "''")
	       (secondary-opening :utf-8 "‘" :html "&lsquo;" :latex "\\enquote*{" :texinfo "`")
	       (secondary-closing :utf-8 "’" :html "&rsquo;" :latex "}"           :texinfo "'")
	       (apostrophe        :utf-8 "’" :html "&rsquo;")))

;; adds default backend to biblatex
(with-eval-after-load 'oc
  (setf (alist-get 'latex org-cite-export-processors)
        '(biblatex "numeric" "backend=biber")))

(require 'org-ox-classes-config)
(provide 'org-ox-config)
