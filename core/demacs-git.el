;;; demacs-git.el --- Git configuration.  -*- lexical-binding: t; -*-
;;
;;; Commentary:
;;
;; This file contains git configuration.
;;
;; Packages:
;;
;; - magit
;; - forge
;; - diff-hl
;;
;;; Code:


(defun demacs/magit-display-buffer (buffer)
  "Display magit BUFFER without splitting a window into rows.
Magit's default lets Emacs split a window when it needs a new one, and
columns too narrow to split side by side get split top and bottom into
two short windows. With `split-height-threshold' nil, Emacs splits side
by side when the window is wide enough, and otherwise shows BUFFER in
another whole window (column) instead."
  (let ((split-height-threshold nil))
    (magit-display-buffer-traditional buffer)))


;; Magical git.
(use-package magit
  :diminish magit-auto-revert-mode
  :diminish auto-revert-mode
  :bind (("C-c g" . #'magit-status))
  :custom
  (magit-display-buffer-function #'demacs/magit-display-buffer)
  :config
  (add-to-list 'magit-no-confirm 'stage-all-changes))


;; (use-package git-commit
;;   :straight t
;;   :config
;;   (global-git-commit-mode 1))


;; Integration with Git-hub.
(use-package forge
  :after magit)


;; Highlights the git gutter.
(use-package diff-hl
  :config
  (global-diff-hl-mode)
  (diff-hl-flydiff-mode)
  (diff-hl-margin-mode)
  (add-hook 'magit-pre-refresh-hook 'diff-hl-magit-pre-refresh)
  (add-hook 'magit-post-refresh-hook 'diff-hl-magit-post-refresh)
  :custom
  (diff-hl-disable-on-remote t)
  (diff-hl-margin-symbols-alist
   '((insert . " ")
     (delete . " ")
     (change . " ")
     (unknown . "?")
     (ignored . "i"))))

(provide 'demacs-git)

;;; demacs-git.el ends here.
