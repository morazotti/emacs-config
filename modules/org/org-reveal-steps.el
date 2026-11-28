;;; org-reveal-steps.el --- Generate auto-animate slides from a single one -*- lexical-binding: t; -*-

;; Usage: mark the slide with the :passos: tag and put, at the end of a line,
;; a Beamer-style specification:
;;
;;   <2>     only at step 2
;;   <2->    from step 2 onwards
;;   <1-2>   from step 1 to 2
;;
;; Lines without a specification appear in every step.  On export to
;; reveal, the slide is copied once per step, each copy gets
;; data-auto-animate, copies after the first get
;; data-visibility="uncounted" (so the slide number, total and
;; progress count the slide once), and the .org file is left untouched.
;;
;; #+ATTR_..., #+CAPTION and #+NAME lines right above a marked line
;; follow the same destination as that line.
;;
;; The specification is separated by whitespace (`texto <2>') or written
;; right after closing math or a link: `\]<2>', `\)<2>', `$<2>', `]]<2>'.

(require 'org)
(require 'ox)

(defvar org-reveal-steps-tag "passos"
  "Tag that enables the expansion of a slide into steps.")

(defconst org-reveal-steps--spec-re
  "\\(?:[ \t]+\\|\\(\\\\[])]\\|]]\\|\\$\\)\\)<\\([0-9]+\\)\\(-\\)?\\([0-9]+\\)?>[ \t]*$"
  "Step specification at the end of the line: <n>, <n-> or <n-m>.
Group 1 is the closing delimiter it is glued to, kept on removal.")

(defconst org-reveal-steps--affiliated-re
  "^[ \t]*#\\+\\(ATTR_[^:]*\\|CAPTION\\|NAME\\):"
  "Affiliated keywords, which go with the element right below them.")

(defun org-reveal-steps--spec (line)
  "Return (START . END) of the specification in LINE, or nil.
END is nil when the specification is open-ended (<n->)."
  (when (string-match org-reveal-steps--spec-re line)
    (let ((a (string-to-number (match-string 2 line))))
      (cons a (cond ((match-string 4 line)
                     (string-to-number (match-string 4 line)))
                    ((match-string 3 line) nil)
                    (t a))))))

(defun org-reveal-steps--visible-p (spec k)
  "Non-nil if a line with SPEC appears at step K."
  (or (null spec)
      (and (>= k (car spec))
           (or (null (cdr spec)) (<= k (cdr spec))))))

(defun org-reveal-steps--n-steps (lines)
  "Highest step number mentioned in LINES."
  (let ((n 1))
    (dolist (l lines n)
      (let ((s (org-reveal-steps--spec l)))
        (when s (setq n (max n (car s) (or (cdr s) 0))))))))

(defun org-reveal-steps--body-for-step (lines k)
  "Lines of LINES visible at step K, with the specifications removed."
  (let (out pending)
    (dolist (l lines)
      (if (string-match-p org-reveal-steps--affiliated-re l)
          (push l pending)
        (let ((spec (org-reveal-steps--spec l)))
          (when (org-reveal-steps--visible-p spec k)
            (setq out (append pending out))
            (push (if spec (replace-regexp-in-string
                            org-reveal-steps--spec-re "\\1" l)
                    l)
                  out))
          (setq pending nil))))
    (setq out (append pending out))
    (nreverse out)))

(defun org-reveal-steps--fix-copy (k)
  "Adjust copy K of the slide at the heading where point is."
  (org-back-to-heading t)
  (org-set-tags (remove org-reveal-steps-tag (org-get-tags nil t)))
  (let ((attr (or (org-entry-get nil "REVEAL_EXTRA_ATTR") "")))
    ;; Só o atributo inteiro conta: data-auto-animate-id e -restart não o
    ;; ativam por si.
    (unless (string-match-p "\\(?:\\`\\|[[:space:]]\\)data-auto-animate\\(?:[[:space:]=]\\|\\'\\)" attr)
      (setq attr (concat attr " data-auto-animate")))
    ;; Do 2º passo em diante o slide fica fora da numeração e do progresso.
    (when (and (> k 1)
               (not (string-match-p "\\(?:\\`\\|[[:space:]]\\)data-visibility\\(?:[[:space:]=]\\|\\'\\)" attr)))
      (setq attr (concat attr " data-visibility=\"uncounted\"")))
    (org-entry-put nil "REVEAL_EXTRA_ATTR" (string-trim attr)))
  (let ((id (org-entry-get nil "CUSTOM_ID")))
    (when (and id (> k 1))
      (org-entry-put nil "CUSTOM_ID" (format "%s-%d" id k)))))

(defun org-reveal-steps--expand-entry ()
  "Expand the slide at point, which must be on a heading."
  (let* ((beg (line-beginning-position))
         (end (save-excursion (outline-next-heading) (point)))
         (text (buffer-substring-no-properties beg end))
         (lines (split-string text "\n"))
         (head (car lines))
         (body (cdr lines))
         (n (org-reveal-steps--n-steps body))
         (starts nil))
    (delete-region beg end)
    (goto-char beg)
    (dotimes (i n)
      (push (point-marker) starts)
      (insert head "\n"
              (string-join (org-reveal-steps--body-for-step body (1+ i)) "\n"))
      (unless (bolp) (insert "\n")))
    (let ((k n))
      (dolist (m starts)
        (goto-char m)
        (org-reveal-steps--fix-copy k)
        (set-marker m nil)
        (setq k (1- k))))))

(defun org-reveal-steps-expand (backend)
  "Expand the slides tagged `org-reveal-steps-tag' on export.
Only acts when BACKEND derives from re-reveal (or reveal)."
  (when (or (org-export-derived-backend-p backend 're-reveal)
            (org-export-derived-backend-p backend 'reveal))
    (let ((case-fold-search nil)
          (tag-re (format ":%s:" (regexp-quote org-reveal-steps-tag)))
          marks)
      (goto-char (point-min))
      (while (re-search-forward org-heading-regexp nil t)
        (when (and (save-excursion
                     (beginning-of-line)
                     (re-search-forward tag-re (line-end-position) t))
                   (member org-reveal-steps-tag (org-get-tags nil t)))
          (push (copy-marker (line-beginning-position)) marks)))
      ;; `marks' is ordered bottom to top, so expanding one slide does not
      ;; shift the ones still to come.
      (dolist (m marks)
        (goto-char m)
        (org-reveal-steps--expand-entry)
        (set-marker m nil)))))

(add-hook 'org-export-before-parsing-functions #'org-reveal-steps-expand)

(provide 'org-reveal-steps)
;;; org-reveal-steps.el ends here
