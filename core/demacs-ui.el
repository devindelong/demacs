;;; demacs-ui.el --- UI configuration.  -*- lexical-binding: t; -*-
;;
;;; Commentary:
;;
;; This file contains UI configuration options.
;;
;;; Packages:
;;
;; - rainbow-delimiters
;; - solaire-mode
;; - bar-cursor
;; - multiple-cursors
;; - highlight-numbers
;; - hl-line
;; - hide-mode-line
;; - highlight-indent-guides
;; - doom-modeline
;; - treemacs
;; - treemacs-projectile
;; - treemacs-magit
;; - centaur-tabs
;;
;;; Code:



(defun demacs/split-window-horizontally ()
  "Split a window horizontally and balance them."
  (interactive)
  (split-window-horizontally)
  (balance-windows)
  (other-window 1))


(defun demacs/split-window-vertically ()
  "Split a window vertically and balance them."
  (interactive)
  (split-window-vertically)
  (balance-windows)
  (other-window 1))


(defun demacs/close-window ()
  (interactive)
  (delete-window)
  (balance-windows))


;; Pretty delimiter pairs.
(use-package rainbow-delimiters
  :hook
  (prog-mode . rainbow-delimiters-mode))


;; Solaire-mode is an aesthetic plugin designed to visually distinguish "real" buffers
;; (i.e. file-visiting code buffers where you do most of your work) from "unreal" buffers
;; (like popups, sidebars, log buffers, terminals, etc) by giving the latter a slightly
;; different -- often darker -- background
(use-package solaire-mode
  :config
  ;; The fringe is remapped by default on Emacs 27+ (see `solaire-mode-remap-alist').
  (solaire-global-mode))


;; Emacs Lisp package that changes the Emacs cursor from a block into a bar. In
;; overwrite-mode, the cursor will change into a block.
(use-package bar-cursor
  :after diminish
  :diminish
  :config
  (bar-cursor-mode 1))


;; Support for multiple cursor selection and editing.
(use-package multiple-cursors
  :bind (("C->" . mc/mark-next-like-this)
         ("C-<" . mc/mark-previous-like-this)
         ("C-c C-SPC" . mc/mark-all-like-this)))


;; Custom syntax highlighting for numbers.
(use-package highlight-numbers
  :diminish
  :hook
  (prog-mode . highlight-numbers-mode))


;; Highlight the current line.
(use-package hl-line
  :hook
  (prog-mode . hl-line-mode)
  (text-mode . hl-line-mode))

(use-package hide-mode-line
  :hook (treemacs-mode . hide-mode-line-mode))

;; Highlight indent guides.
(use-package highlight-indent-guides
  :config
  (progn
    (setq
     ;; Use bitmaps instead of characters.
     highlight-indent-guides-method 'bitmap
     ;; Responsive guides allow you to visualize not only the indentation
     ;; itself, but your place in it. To enable this feature, customize
     ;; highlight-indent-guides-responsive, and set it to one of the following:
     ;;
     ;;   nil: The default. Responsive guides are disabled.
     ;;
     ;;   top: Use a different color to highlight the "current" guide (the
     ;;        indentation block of the line that the cursor is on). This
     ;;        changes as the cursor moves.
     ;;
     ;;   stack: Like top, but also use a third color for all "ancestor" guides
     ;;          of the current guide. Again, this will change as the cursor
     ;;          moves around.
     highlight-indent-guides-responsive 'stack

     ;; If you're using the 'bitmap display method, you may set a custom bitmap
     ;; function, which determines what your guides will look like. Customize
     ;; highlight-indent-guides-bitmap-function, and set it to:
     ;;
     ;;   highlight-indent-guides--bitmap-dots: A guide is a column of small dots.
     ;;                                         This is the default.
     ;;
     ;;   highlight-indent-guides--bitmap-line: A guide is a solid vertical line.
     ;;
     ;; Or, write your own.
     highlight-indent-guides-bitmap-function 'highlight-indent-guides--bitmap-dots))

  :hook
  ;; Only display indentation guides when in a programming mode.
  (prog-mode . highlight-indent-guides-mode))


;; Doom modeline
(use-package doom-modeline
  :init (doom-modeline-mode 1)
  :config
  ;; Show the column number and the buffer size in the mode line.
  (column-number-mode)
  (size-indication-mode)
  (setq doom-modeline-buffer-file-name-style 'auto
        doom-modeline-height 38
        doom-modeline-icon t
        doom-modeline-major-mode-icon t
        doom-modeline-major-mode-color-icon t
        doom-modeline-lsp t
        doom-modeline-env-version t
        ))


;; -----------------------------------------------------------------------------
;; Treemacs
;; -----------------------------------------------------------------------------


(use-package treemacs
  :config
  (progn
    (setq treemacs-collapse-dirs                   (if treemacs-python-executable 3 0)
          treemacs-deferred-git-apply-delay        0.5
          treemacs-directory-name-transformer      #'identity
          treemacs-display-in-side-window          t
          treemacs-eldoc-display                   'simple
          treemacs-file-event-delay                2000
          treemacs-file-extension-regex            treemacs-last-period-regex-value
          treemacs-file-follow-delay               0.2
          treemacs-file-name-transformer           #'identity
          treemacs-follow-after-init               t
          treemacs-expand-after-init               t
          treemacs-find-workspace-method           'find-for-file-or-pick-first
          treemacs-git-command-pipe                ""
          treemacs-goto-tag-strategy               'refetch-index
          treemacs-header-scroll-indicators        '(nil . "^^^^^^")
          treemacs-hide-dot-git-directory          t
          treemacs-indentation                     2
          treemacs-indentation-string              " "
          treemacs-is-never-other-window           nil
          treemacs-max-git-entries                 5000
          treemacs-missing-project-action          'ask
          treemacs-move-forward-on-expand          nil
          treemacs-no-png-images                   nil
          treemacs-no-delete-other-windows         t
          treemacs-project-follow-cleanup          nil
          treemacs-persist-file                    (expand-file-name ".cache/treemacs-persist" user-emacs-directory)
          treemacs-position                        'left
          treemacs-read-string-input               'from-child-frame
          treemacs-recenter-distance               0.1
          treemacs-recenter-after-file-follow      nil
          treemacs-recenter-after-tag-follow       nil
          treemacs-recenter-after-project-jump     'always
          treemacs-recenter-after-project-expand   'on-distance
          treemacs-litter-directories              '("/node_modules" "/.venv" "/.cask")
          treemacs-project-follow-into-home        nil
          treemacs-show-cursor                     nil
          treemacs-show-hidden-files               t
          treemacs-silent-filewatch                nil
          treemacs-silent-refresh                  nil
          treemacs-sorting                         'alphabetic-asc
          treemacs-select-when-already-in-treemacs 'move-back
          treemacs-space-between-root-nodes        t
          treemacs-tag-follow-cleanup              t
          treemacs-tag-follow-delay                1.5
          treemacs-text-scale                      0.5
          treemacs-user-mode-line-format           nil
          treemacs-user-header-line-format         nil
          treemacs-wide-toggle-width               70
          treemacs-width                           35
          treemacs-width-increment                 1
          treemacs-width-is-initially-locked       t
          treemacs-workspace-switch-cleanup        nil)

    ;; The default width and height of the icons is 22 pixels. If you are
    ;; using a Hi-DPI display, uncomment this to double the icon size.
    ;;(treemacs-resize-icons 44)

    (treemacs-follow-mode t)
    (treemacs-filewatch-mode t)
    (treemacs-fringe-indicator-mode 'always)
    (when treemacs-python-executable
      (treemacs-git-commit-diff-mode t))

    (pcase (cons (not (null (executable-find "git")))
                 (not (null treemacs-python-executable)))
      (`(t . t)
       (treemacs-git-mode 'deferred))
      (`(t . _)
       (treemacs-git-mode 'simple)))

    (treemacs-hide-gitignored-files-mode nil))

  :bind
  (:map global-map
        ("M-0"       . treemacs-select-window)
        ("C-x t 1"   . treemacs-delete-other-windows)
        ("C-x t t"   . treemacs)
        ("C-x t d"   . treemacs-select-directory)
        ("C-x t B"   . treemacs-bookmark)
        ("C-x t C-t" . treemacs-find-file)
        ("C-x t M-t" . treemacs-find-tag))

  :hook (emacs-startup . treemacs))


;; Integration with projectile.
(use-package treemacs-projectile
  :diminish
  :after (treemacs projectile))


;; Integration with magit.
(use-package treemacs-magit
  :after (treemacs magit))


;; Treemacs icons come from doom-themes' "doom-colors" theme (see demacs-themes.el).

;; -----------------------------------------------------------------------------
;; Centaur tabs
;; -----------------------------------------------------------------------------


(defun demacs/centaur-tabs-hidden-buffer-p (buffer)
  "Non-nil if BUFFER should not be a tab.
That is: Emacs's special buffers, whose names start with \"*\" or a space
\(*scratch*, *Messages*, *Help*, *compilation*, eglot's logs, ...),
treemacs, and magit's buffers (status, log, diff, ...; their modes all derive
from `magit-mode') and commit message. Buffers visiting a file, dired,
eshell and vterm buffers are kept."
  (with-current-buffer buffer
    (or (bound-and-true-p git-commit-mode) ; COMMIT_EDITMSG visits a file
        (and (not buffer-file-name)
             (not (derived-mode-p 'dired-mode 'eshell-mode 'vterm-mode))
             (or (string-match-p "\\`[ *]" (buffer-name))
                 (derived-mode-p 'treemacs-mode 'magit-mode))))))


(defun demacs/centaur-tabs-buffer-list ()
  "Buffers to show as tabs: centaur-tabs' usual list, without special buffers.
See `demacs/centaur-tabs-hidden-buffer-p'. centaur-tabs already hides the tab
bar inside such buffers, but by default they still appear as tabs: magit's in
the project's group, the others in Misc and Term, and any of them while it is
the current buffer (e.g. treemacs after clicking into it)."
  (seq-remove #'demacs/centaur-tabs-hidden-buffer-p (centaur-tabs-buffer-list)))


(defun demacs/centaur-tabs-buffer-groups ()
  "Tab group of the current buffer: its projectile project, as usual.
An eshell or vterm buffer goes in the project of the directory it was started
in; centaur-tabs would otherwise put it in Misc or Term, away from the
project's files, because its name starts with \"*\" or it runs a process."
  (if-let* (((derived-mode-p 'eshell-mode 'vterm-mode))
            (root (ignore-errors (projectile-project-root))))
      (list (projectile-project-name root))
    (centaur-tabs-projectile-buffer-groups)))


(use-package centaur-tabs
  :init
  ;; centaur-tabs picks its icon set when it loads, so these must be set before then.
  ;; Use nerd-icons, like the mode line, treemacs and dired.
  (setq centaur-tabs-set-icons t
        centaur-tabs-icon-type 'nerd-icons)
  :config
  (setq centaur-tabs-show-new-tab-button t
        centaur-tabs-set-close-button t
        centaur-tabs-enable-ido-completion nil
        centaur-tabs-style 'rounded
        centaur-tabs-set-modified-marker t
        centaur-tabs-height 38
        centaur-tabs-gray-out-icons 'buffer
        centaur-tabs-modified-marker ""
        centaur-tabs-show-navigation-buttons nil)

  ;; Leave magit, treemacs and other special buffers out of the tabs.
  (setq centaur-tabs-buffer-list-function #'demacs/centaur-tabs-buffer-list)

  (centaur-tabs-headline-match)
  (centaur-tabs-mode t)

  ;; Group tabs by projectile project. This is a command, not a variable: it sets
  ;; `centaur-tabs-buffer-groups-function' and refreshes the tabs.
  (centaur-tabs-group-by-projectile-project)
  ;; ...but with eshell and vterm in their project's group, next to its files.
  (setq centaur-tabs-buffer-groups-function #'demacs/centaur-tabs-buffer-groups)

  :bind
  (("C-{" . #'centaur-tabs-backward)
   ("C-}" . #'centaur-tabs-forward)
   ("C-|" . #'centaur-tabs-toggle-groups)))


;; -----------------------------------------------------------------------------
;; Key bindings.
;; -----------------------------------------------------------------------------


(bind-key "C-x 0" #'demacs/close-window)
(bind-key "C-x 2" #'demacs/split-window-vertically)
(bind-key "C-x 3" #'demacs/split-window-horizontally)


;; -----------------------------------------------------------------------------
;; Hooks
;; -----------------------------------------------------------------------------


;; Column indicator line.
;; (add-hook 'prog-mode-hook #'display-fill-column-indicator-mode)


;; Provide this package.
(provide 'demacs-ui)

;;; demacs-ui.el ends here.
