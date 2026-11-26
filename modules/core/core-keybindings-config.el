;; -*- lexical-binding: t; -*-
(defun my/duplicate-line ()
  (interactive)
  (let ((line (buffer-substring (line-beginning-position) (line-end-position))))
    (save-excursion
      (end-of-line)
      (insert "\n" line))))

(global-set-key (kbd "<f5>") 'revert-buffer)
(global-set-key (kbd "C-x 2") 'my/split-and-follow-horizontally)
(global-set-key (kbd "C-x 3") 'my/split-and-follow-vertically)
(global-set-key (kbd "C-M-s-<") 'my/duplicate-line)

; NOTES: (#NICOLAS-1) [[id:527c82273cee6813c7a15affb3f68eab][Colocar num lugar melhor]] 

;; vim-keybindings

(use-package evil
  :init
  (setq evil-want-integration t)
  (setq evil-want-keybinding nil)
  (setq evil-respect-visual-line-mode t)
  (setq evil-want-C-i-jump nil)
  (setq evil-want-C-u-scroll t)
  (evil-mode)

  :config
  (define-key evil-visual-state-map (kbd "=") 'er/expand-region)
  (define-key evil-visual-state-map (kbd "-") 'er/contract-region)
  (define-key evil-normal-state-map (kbd "/") 'avy-goto-char-timer)
  (define-key evil-visual-state-map (kbd "/") 'avy-goto-char-timer)
  (define-key evil-motion-state-map (kbd "j") 'evil-next-visual-line)
  (define-key evil-motion-state-map (kbd "k") 'evil-previous-visual-line)
  (define-key evil-motion-state-map (kbd "<down>") 'evil-next-visual-line)
  (define-key evil-motion-state-map (kbd "<up>") 'evil-previous-visual-line)
  (evil-set-initial-state 'dired-mode 'emacs)
  (evil-set-initial-state 'ibuffer-mode 'emacs)
  (evil-set-initial-state 'vterm-mode 'emacs)
  (evil-set-initial-state 'eshell-mode 'emacs)
  (evil-set-initial-state 'elfeed-search-mode 'emacs)
  (evil-set-initial-state 'elfeed-show-mode 'emacs)
  (evil-set-initial-state 'ebib-log-mode 'emacs)
  (evil-set-initial-state 'ebib-index-mode 'emacs)
  (evil-set-initial-state 'ebib-entry-mode 'emacs)
  (evil-set-initial-state 'ebib-strings-mode 'emacs)
  (evil-set-initial-state 'ebib-multiline-mode 'emacs))

(use-package evil-numbers
  :bind (:map evil-normal-state-map
              ("C-c +" . evil-numbers/inc-at-pt)
              ("C-c -" . evil-numbers/dec-at-pt)))

(use-package evil-mc
  :demand t
  :after evil
  :init (global-evil-mc-mode 1))

(use-package evil-surround
  :ensure t
  :config (global-evil-surround-mode 1))

;; leader-key
(use-package general
  :init
  (define-key key-translation-map (kbd "C-M-s-<f12>") (kbd "<leader>"))
  :config
  (general-evil-setup t)
  (general-create-definer my/leader-keys
    :keymaps '(normal visual insert emacs)
    ;; :keymaps 'global-map
    :prefix "<leader>")

  (my/leader-keys
   ;; file and buffer general usage
   "SPC" 'find-file
   "RET" 'consult-bookmark
   "," 'consult-buffer
   "be" 'eval-buffer
   "bb" 'ibuffer
   "bk" 'kill-buffer
   "bs" 'save-buffer
   "." 'dired
   "z" 'zoom-window-zoom
   "fr" 'recentf
   "hh" 'beginning-of-buffer
   "kk" 'end-of-buffer


   ;; harpoon
   "<leader>" 'harpoon-add-file
   "ESC" 'harpoon-toggle-quick-menu
   "<backspace>" 'harpoon-clear
   "C-t" 'harpoon-quick-menu-hydra

   ;; commands
   ":" 'eval-expression
   ";" 'avy-goto-line
   "j" 'my/duplicate-line

   ;; movement
   "TAB" 'other-window
   "s" 'avy-goto-char

   ;; gptel
   "gg" 'gptel
   "ga" 'gptel-add
   "gm" 'gptel-menu
   "gr" 'gptel-rewrite
   "gs" 'gptel-send
   "gb" 'gptel-buffer
   "gq" 'gptel-abort
   "gc" 'gptel-commit
   "gk" 'gptel-quick

   ;; jinx
   "tb" 'jinx-correct-all
   "tw" 'jinx-correct-nearest

   ;; windows
   "wk" 'delete-window
   "ww" 'delete-other-windows
   "wh" 'my/split-and-follow-horizontally
   "wv" 'my/split-and-follow-vertically
   "wp" 'winner-undo
   "wn" 'winner-redo
   "w-" 'balance-windows
   ;; "wt" 'transpose-frame

   ;; open - general
   "om" 'notmuch
   "of" 'find-file-other-window
   "Of" 'find-file-other-frame
   "ob" 'consult-buffer-other-window
   "Ob" 'consult-buffer-other-frame

   ;; project.el
   "pf" 'project-find-file
   "pb" 'consult-project-buffer
   "pc" 'project-compile
   "pp" 'project-switch-project
   "pk" 'project-kill-buffers
   "ps" 'project-shell
   "p!" 'project-shell-command

   ;; help
   "ha" 'apropos-command
   "hf" 'describe-function
   "hk" 'describe-key
   "hv" 'describe-variable
   "hm" 'describe-mode
   "hR" 'info-display-manual
   "hd" 'eldoc
   "h." 'eldoc-box-help-at-point

   ;; register
   ;; "rs" 'consult-register-store
   ;; "rl" 'consult-register-load
   ;; "rr" 'consult-register

   ;; org roam
   "r" 'casual-org-roam-tmenu
   "q" 'casual-org-ql-tmenu
   ;; "rf" 'org-roam-node-find
   ;; "rc" 'org-roam-capture
   ;; "rb" 'org-roam-buffer-toggle
   ;; "rI" 'org-roam-node-insert-immediate
   ;; "ri" 'org-roam-node-insert
   ;; "ra" 'org-roam-alias-add
   ;; "r]" 'org-roam-ref-find
   ;; ;; "rd" 'org-roam-dailies-goto-today
   ;; ;; "rg" 'org-roam-dailies-find-date
   ;; "rt" 'org-transclusion-add

   ;; consult
   "/"  'consult-ripgrep
   "cd" 'consult-find
   "cg" 'consult-git-grep
   "cu" 'consult-focus-lines

   ;; org ref
   "[" 'citar-open
   "]" 'org-cite-insert
   ")" 'my/consult-reftex-insert-reference

   ;; snippets
   "yi" 'yas-insert-snippet
   "yn" 'yas-new-snippet
   "yv" 'yas-visit-snippet-file

   ;; agenda
   "aa" 'org-agenda
   "a[" 'org-agenda-file-to-front
   "a]" 'org-remove-file

   ;; store link
   "ls" 'org-store-link
   "li" 'org-insert-link
   "ln" 'org-snitch-insert-link

   ;; excalidraw
   "xc" 'org-excalidraw-create-drawing
   
   ;; smart-parens
   "(k" 'sp-unwrap-sexp
   "((" 'sp-rewrap-sexp

   ;; ;; multiple cursors
   ;; "@" 'evil-multiedit-toggle-marker-here
   ;; "m@" 'evil-multiedit-match-all
   ;; "mn" 'evil-multiedit-match-and-next
   ;; "mp" 'evil-multiedit-match-and-prev

   ;; emms
   "mm" 'emms
   "mt" 'emms-pause
   "mn" 'emms-player-mpd-next
   "mp" 'emms-player-mpd-previous
   
   ;; narrow
   "ns" 'org-narrow-to-subtree
   "nn" 'narrow-to-region
   "np" 'narrow-to-page
   "nd" 'narrow-to-defun
   "nw" 'widen

   ;; vundo
   "u" 'vundo

   ;; elfeed
   "ee" 'elfeed

   ;; ebib
   "eb" 'ebib


   ;; org emphasize
   "em" 'my/org-emphasis-autocomplete

   ;; terminal
   "tt" 'vterm
   "et" 'eshell

   ;; dape
   "dd" 'dape
   "di" 'dape-info
   "dk" 'dape-kill
   "dn" 'dape-next
   "dr" 'dape-restart
   "db" 'dape-breakpoint-toggle
   "dl" 'dape-breakpoint-log
   "dh" 'dape-breakpoint-hits
   "de" 'dape-breakpoint-expression
   "dB" 'dape-breakpoint-remove-all
   "dq" 'dape-quit
   "dR" 'dape-repl
   "dc" 'dape-continue
   "dw" 'dape-watch-dwim
   "dx" 'dape-evaluate-expression

   ;;org outline navigation
   "ff" 'org-forward-heading-same-level
   "fb" 'org-backward-heading-same-level
   "fn" 'org-next-visible-heading
   "fp" 'org-previous-visible-heading
   "fu" 'outline-up-heading

   ;; other commands
   "ie" 'emoji-search
   "ip" 'org-paste-image
   "ev" 'org-babel-tangle
   "ex" 'org-export-dispatch))

(advice-add 'eval-buffer :after (lambda (&rest _) (message "Buffer evaluated")))

(provide 'core-keybindings-config)

