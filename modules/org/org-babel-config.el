;; -*- lexical-binding: t; -*-
(require 'org-ob-jupyter-config)

(defvar my/org-latex-babel-lang-list
  '(C jupyter shell latex fortran python ledger emacs-lisp))

(setq org-babel-load-languages '())
(dolist (lang my/org-latex-babel-lang-list)
  (add-to-list 'org-babel-load-languages (cons lang t)))
(org-babel-do-load-languages
 'org-babel-load-languages
 org-babel-load-languages)

;; O Org em uso (9.8-pre) compila o LaTeX em segundo plano fora do modo
;; batch (`org-latex-compile' com `org-async-call'), mas o ob-latex espera o
;; PDF pronto quando `org-babel-latex-tex-to-pdf' volta: em blocos latex com
;; :file .svg, o Inkscape rodava antes de o PDF existir ("File ... wasn't
;; produced").  Durante essa chamada, `org-latex-pdf-process' vira uma
;; função, e com função o `org-latex-compile' é síncrono; ela roda os mesmos
;; comandos com `org-compile-file', que espera cada um terminar.
(defun my/org-babel-latex-tex-to-pdf-sync (orig file)
  "Chama ORIG em FILE compilando o LaTeX de forma síncrona."
  (require 'ox-latex)
  (let* ((commands org-latex-pdf-process)
         (org-latex-pdf-process
          (if (functionp commands)
              commands
            (lambda (_)
              (org-compile-file
               file
               ;; Mesma troca que `org-latex-compile' faz: %latex -> %L, %bib -> %B.
               (mapcar (lambda (command)
                         (replace-regexp-in-string
                          "%\\(?:\\(?:bib\\|la\\)tex\\|bib\\)\\>"
                          (lambda (m) (upcase (substring m 0 2)))
                          command))
                       commands)
               "pdf" nil "*Org PDF LaTeX Output*"
               `((?B . ,(shell-quote-argument org-latex-bib-compiler))
                 (?L . ,(shell-quote-argument org-latex-compiler))))))))
    (funcall orig file)))

(advice-add 'org-babel-latex-tex-to-pdf :around #'my/org-babel-latex-tex-to-pdf-sync)

(provide 'org-babel-config)
