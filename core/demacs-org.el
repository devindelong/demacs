;;; demacs-org.el --- Org configuration.  -*- lexical-binding: t; -*-
;;
;;; Commentary:
;;
;; In this section, Org mode and related packages are configured
;;
;;; Packages:
;;
;; - org
;; - org-modern
;; - mixed-pitch
;; - toc-org
;; - org-pomodoro
;;
;;; Code:


(use-package org
  :mode ("\\.org\\'" . org-mode)
  :config
  (require 'org-mouse) ;; Org mouse for checkboxes
  (setq org-agenda-files (list "~/org/agenda.org")
        org-support-shift-select t
        org-hide-emphasis-markers t  ;; Hide markers for italic, bold etc
        org-pretty-entities t        ;; Show \alpha as α, x^2 as a superscript, etc.
        org-ellipsis "…"             ;; Shown after a folded heading
        org-fontify-quote-and-verse-blocks t
        org-log-done 'time           ;; Print timestamp when done
        org-src-tab-acts-natively t  ;; Handle source blocks
        ;; Editing, as recommended by org-modern.
        org-auto-align-tags nil      ;; Tags right after the heading text, not in a column
        org-tags-column 0
        org-agenda-tags-column 0
        org-catch-invisible-edits 'show-and-error ;; Don't edit text hidden in a fold
        org-special-ctrl-a/e t       ;; C-a/C-e skip the stars and tags of a heading
        org-insert-heading-respect-content t
        org-latex-src-block-backend 'minted ;; Make LaTeX use minted when exporting
        org-latex-pdf-process
        '("pdflatex --shell-escape -interaction nonstopmode -output-directory %o %f"
          "pdflatex --shell-escape -interaction nonstopmode -output-directory %o %f"
          "pdflatex --shell-escape -interaction nonstopmode -output-directory %o %f"))
  :bind (("C-c l" . org-store-link)
         ("C-c a" . org-agenda)
         ("C-c c" . org-capture))
  :hook
  (org-mode . demacs/org-wrap-lines)
  (org-mode . demacs/org-appearance))


(defun demacs/org-wrap-lines ()
  "Wrap long lines at word boundaries in Org buffers.
Sets the values directly instead of toggling them, and unlike
`visual-line-mode' keeps line commands such as C-k on logical lines."
  (setq-local truncate-lines nil
              word-wrap t))


(defun demacs/org-appearance ()
  "Make Org buffers read like a document.
No line numbers (text-mode turns them on), a little more space between
lines, and larger headings. Only this buffer's faces change."
  (display-line-numbers-mode -1)
  (setq-local line-spacing 0.2)
  (pcase-dolist (`(,face . ,height) '((org-document-title . 1.5)
                                      (org-level-1 . 1.3)
                                      (org-level-2 . 1.2)
                                      (org-level-3 . 1.1)))
    (face-remap-add-relative face :height height)))


;; Fonts. Text in Org (and other buffers using mixed-pitch-mode) uses the variable-pitch
;; face; code, tables and other fixed-width parts use fixed-pitch, which is made the same
;; font as the rest of Emacs. The default font is set in custom.el, which loads at the
;; end of init.el, so fixed-pitch copies it once init is done.
(set-face-attribute 'variable-pitch nil :family "Source Sans 3")

(defun demacs/fixed-pitch-like-default ()
  "Make the fixed-pitch faces use the default face's font family."
  (let ((family (face-attribute 'default :family)))
    (set-face-attribute 'fixed-pitch nil :family family)
    (set-face-attribute 'fixed-pitch-serif nil :family family)))

(add-hook 'after-init-hook #'demacs/fixed-pitch-like-default)


;; Proportional font for text; code blocks, inline code, tables, #+ lines and so on stay
;; fixed-width.
(use-package mixed-pitch
  :hook
  (org-mode . mixed-pitch-mode))


;; Modern-looking headings (replaces org-bullets), lists, checkboxes, tags, tables,
;; timestamps and source block labels. Only changes how the text looks.
(use-package org-modern
  :hook
  (org-mode . org-modern-mode)
  (org-agenda-finalize . org-modern-agenda))


(use-package toc-org
  :after org
  :hook
  (org-mode . toc-org-mode))


(use-package org-pomodoro
  :after org)


;; Provide the package
(provide 'demacs-org)

;;; demacs-org.el ends here
