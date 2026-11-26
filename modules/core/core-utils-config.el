;; Ibuffer  -*- lexical-binding: t; -*-
(use-package ibuffer
    :bind  ("C-x C-b" . ibuffer)
    :config (setq ibuffer-saved-filter-groups
          (quote (("default"
                   ("dired" (mode . dired-mode))
                   ("org" (mode . org-mode))
		   ("agent-shell" (or
                                   (mode . agent-shell-mode)
                                   (name . "^\\*agent-shell.*")
                                   (name . "^\\*Claude.*")))
  		 
                   ("programming" (or
                                   (mode . sh-mode)
                                   (mode . c-mode)
                                   (mode . python-mode)
                                   (mode . c++-mode)))
                   ("latex" (mode . latex-mode))
                   ("document" (mode . pdf-view-mode))
                   ("image" (mode . image-mode)) 
                   ("magit" (name . "^\\Magit.*"))
                   ("IRC" (mode . erc-mode))
                   ("notmuch" (or
                               (name . "^.*otmuch.*$")
                               (mode . notmuch-hello-mode)
                               (mode . notmuch-search-mode)
                               (mode . notmuch-show-mode)
                               (mode . notmuch-tree-mode)
                               (mode . notmuch-message-mode)))
                   ("ledger" (or (mode . ledger-mode) (mode . ledger-report-mode)))
                   ("emms" (name . "^\\*EMMS.*"))
                   ("emacs" (or
                             (name . "^\\*scratch\\*$")
                             (name . "^\\*Messages\\*$")))
                   ))))
    :config (add-hook 'ibuffer-mode-hook
              (lambda ()
                (ibuffer-auto-mode 1)
                (ibuffer-switch-to-saved-filter-groups "default")))
    :config (setq ibuffer-show-empty-filter-groups nil)
    :config (setq ibuffer-expert t)
    :hook (ibuffer-mode . (lambda ()
   (setq ibuffer-filter-groups (ibuffer-project-generate-filter-groups))
   (unless (eq ibuffer-sorting-mode 'project-file-relative)
     (ibuffer-do-sort-by-project-file-relative)))))

(use-package ibuffer-project)

;; ace-window - avy for windows
(use-package ace-window
  :custom (aw-keys '(?a ?r ?s ?t ?n ?e ?i ?o))
  :bind (("C-x o" . other-window)
	 ("C-M-s-o" . other-window)
	 ("M-o" . ace-window)))

;; avy
(use-package avy
    :init (setq avy-keys '(?a ?r ?s ?t ?n ?e ?i ?o))
    :config (setf (alist-get ?. avy-dispatch-alist) 'avy-action-embark)
    :bind (("M-s M-s" . avy-goto-char-timer)
           ("M-g M-g" . avy-goto-line)))

(defun avy-action-embark (pt)
    (unwind-protect
        (save-excursion
          (goto-char pt)
          (embark-act))
      (select-window
       (cdr (ring-ref avy-ring 0))))
    t)

;; ivy - some things need it
;; (use-package ivy
;;   :demand t
;;   :config
;;   (ivy-mode 1)
;;   (ivy-mode -1))

;;consult - embark: better framework to find and act on things

(use-package consult
  ;; Replace bindings. Lazily loaded due by `use-package'.
  :bind (;; C-c bindings in `mode-specific-map'
         ("C-c M-x" . consult-mode-command)
         ;; ("C-c h" . consult-history)
         ("C-c k" . consult-kmacro)
         ;; ("C-c m" . consult-man)
         ("C-c i" . consult-info)
         ([remap Info-search] . consult-info)
         ;; C-x bindings in `ctl-x-map'
         ("C-x M-:" . consult-complex-command) ;; orig. repeat-complex-command
         ("C-x b" . consult-buffer) ;; orig. switch-to-buffer
         ("C-x 4 b" . consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
         ("C-x 5 b" . consult-buffer-other-frame) ;; orig. switch-to-buffer-other-frame
         ("C-x r b" . consult-bookmark)	;; orig. bookmark-jump
         ("C-c p b" . consult-project-buffer) ;; orig. project-switch-to-buffer
         ;; Custom M-# bindings for fast register access
         ("M-#" . consult-register-load)
         ("M-'" . consult-register-store) ;; orig. abbrev-prefix-mark (unrelated)
         ("C-M-#" . consult-register)
         ;; Other custom bindings
         ("M-y" . consult-yank-pop) ;; orig. yank-pop
         ;; M-g bindings in `goto-map'
         ("M-g e" . consult-compile-error)
         ("M-g f" . consult-make) ;; Alternative: consult-flycheck
         ("M-g g" . consult-goto-line) ;; orig. goto-line
         ;; ("M-g M-g" . consult-goto-line)           ;; orig. goto-line
         ("M-g o" . consult-outline) ;; Alternative: consult-org-heading
         ("M-g m" . consult-mark)
         ("M-g k" . consult-global-mark)
         ("M-g i" . consult-imenu)
         ("M-g I" . consult-imenu-multi)
         ;; M-s bindings in `search-map'
         ("M-s d" . consult-find)
         ("M-s D" . consult-locate)
         ("M-s g" . consult-grep)
         ("M-s G" . consult-git-grep)
         ("M-s r" . consult-ripgrep)
         ("C-s" . consult-line)
         ("M-s L" . consult-line-multi)
         ("M-s k" . consult-keep-lines)
         ("M-s u" . consult-focus-lines)
         ;; Isearch integration
         ("M-s e" . consult-isearch-history)
         :map isearch-mode-map
         ("M-e" . consult-isearch-history) ;; orig. isearch-edit-string
         ("M-s e" . consult-isearch-history) ;; orig. isearch-edit-string
         ("M-s l" . consult-line) ;; needed by consult-line to detect isearch
         ("M-s L" . consult-line-multi)	;; needed by consult-line to detect isearch
         ;; Minibuffer history
         :map minibuffer-local-map
         ("M-s" . consult-history) ;; orig. next-matching-history-element
         ("M-r" . consult-history)) ;; orig. previous-matching-history-element

  ;; Enable automatic preview at point in the *Completions* buffer. This is
  ;; relevant when you use the default completion UI.
  :hook (completion-list-mode . consult-preview-at-point-mode)

  ;; The :init configuration is always executed (Not lazy)
  :init

  ;; Optionally configure the register formatting. This improves the register
  ;; preview for `consult-register', `consult-register-load',
  ;; `consult-register-store' and the Emacs built-ins.
  (setq register-preview-delay 0.5
        register-preview-function #'consult-register-format)

  ;; Optionally tweak the register preview window.
  ;; This adds thin lines, sorting and hides the mode line of the window.
  (advice-add #'register-preview :override #'consult-register-window)

  ;; Use Consult to select xref locations with preview
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)

  ;; Configure other variables and modes in the :config section,
  ;; after lazily loading the package.
  :config

  ;; Optionally configure preview. The default value
  ;; is 'any, such that any key triggers the preview.
  ;; (setq consult-preview-key 'any)
  ;; (setq consult-preview-key "M-.")
  ;; (setq consult-preview-key '("S-<down>" "S-<up>"))
  ;; For some commands and buffer sources it is useful to configure the
  ;; :preview-key on a per-command basis using the `consult-customize' macro.
  (consult-customize
   consult-theme :preview-key '(:debounce 0.4 any)
   consult-ripgrep consult-git-grep consult-grep
   consult-bookmark consult-recent-file consult-xref
   consult--source-bookmark consult--source-file-register
   consult--source-recent-file consult--source-project-recent-file
   ;; :preview-key "M-."
   :preview-key '(:debounce 0.4 any))

  ;; Optionally configure the narrowing key.
  ;; Both < and C-+ work reasonably well.
  (setq consult-narrow-key "<") ;; "C-+"

  ;; Optionally make narrowing help available in the minibuffer.
  ;; You may want to use `embark-prefix-help-command' or which-key instead.
  ;; (define-key consult-narrow-map (vconcat consult-narrow-key "?") #'consult-narrow-help)

  ;; By default `consult-project-function' uses `project-root' from project.el.
  ;; Optionally configure a different project root function.
;;;; 1. project.el (the default)
  ;; (setq consult-project-function #'consult--default-project--function)
;;;; 2. vc.el (vc-root-dir)
  ;; (setq consult-project-function (lambda (_) (vc-root-dir)))
;;;; 3. locate-dominating-file
  ;; (setq consult-project-function (lambda (_) (locate-dominating-file "." ".git")))
;;;; 4. projectile.el (projectile-project-root)
  ;; (autoload 'projectile-project-root "projectile")
  ;; (setq consult-project-function (lambda (_) (projectile-project-root)))
;;;; 5. No project support
  ;; (setq consult-project-function nil)
  )

(use-package consult-reftex
  :after consult
  :straight (:host github :repo "karthink/consult-reftex" :branch "master"))

(defun my/consult-reftex-insert-reference ()
  "Insert references and wrap certain ones in parentheses."
  (interactive)
  (let ((inserted-text (consult-reftex-insert-reference t t))) ; assume this function inserts the reference
    (when (string-match "\\\\ref{eq:" inserted-text)
      (setq inserted-text (replace-regexp-in-string "\\(\\\\ref{eq:[^}]+}\\)" "(\\1)" inserted-text)))
    (insert inserted-text)))
  
(global-set-key (kbd "C-M-s-n") 'my/consult-reftex-insert-reference)

(use-package embark
  :bind
  (("C-." . embark-act)		  ;; pick some comfortable binding
   ("C-;" . embark-dwim)	  ;; good alternative: M-.
   ("C-h B" . embark-bindings)) ;; alternative for `describe-bindings'

  :init
  ;; Optionally replace the key help with a completing-read interface
  (setq prefix-help-command #'embark-prefix-help-command)

  ;; Show the Embark target at point via Eldoc.  You may adjust the Eldoc
  ;; strategy, if you want to see the documentation from multiple providers.
  ;; (add-hook 'eldoc-documentation-functions #'embark-eldoc-first-target)
  ;; (setq eldoc-documentation-strategy #'eldoc-documentation-compose-eagerly)

  :config
  ;; Hide the mode line of the Embark live/completions buffers
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none))))

  ;; jinx
  (keymap-set jinx-repeat-map "RET" 'jinx-correct)
  (embark-define-overlay-target jinx category (eq %p 'jinx-overlay))
  (add-to-list 'embark-target-finders 'embark-target-jinx-at-point)
  (add-to-list 'embark-keymap-alist '(jinx jinx-repeat-map embark-general-map))
  (add-to-list 'embark-repeat-actions #'jinx-next)
  (add-to-list 'embark-repeat-actions #'jinx-previous)
  (add-to-list 'embark-target-injection-hooks (list #'jinx-correct #'embark--ignore-target))
  (add-to-list 'embark-default-action-overrides (list jinx #'jinx-correct)))

;; Consult users will also want the embark-consult package.
(use-package embark-consult
  :ensure t ; only need to install it, embark loads it after consult if found
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))

;; recentf
(recentf-mode)

;; vertico - marginalia - orderless: minibuffer framework
(use-package vertico
  :init
  (vertico-mode)
  (vertico-multiform-mode)

  :config
  (add-to-list 'vertico-multiform-categories '(embark-keybinding grid))
  :straight (:files (:defaults "extensions/*"))
  :bind (:map vertico-map
              ("RET" . vertico-directory-enter)
              ("DEL" . vertico-directory-delete-char)
              ("M-DEL" . vertico-directory-delete-word))
  :hook (rfn-eshadow-update-overlay . vertico-directory-tidy)
  :config (setq read-file-name-completion-ignore-case t
                read-buffer-completion-ignore-case t
                completion-ignore-case t))

(use-package marginalia
  :init (marginalia-mode))

(use-package orderless
    :custom
    (completion-styles '(orderless basic flex))
    (completion-category-overrides '((file (styles basic partial-completion)))))


;; wgrep - allows changing grep buffers
(use-package wgrep)

(provide 'core-utils-config)
