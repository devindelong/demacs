;;; demacs-general.el --- General configuration. -*- lexical-binding: t; -*-
;;
;;; Commentary:
;;
;; This file contains general configuration options.
;;
;;
;;; Code:

(setq
 ;; No need to see GNU agitprop.
 inhibit-startup-screen t
 ;; No need to remind me what a scratch buffer is.
 initial-scratch-message nil
 ;; Double-spaces after periods is morally wrong.
 sentence-end-double-space nil
 ;; Never ding at me, ever.
 ring-bell-function 'ignore
 ;; Save existing clipboard text into the kill ring before replacing it.
 save-interprogram-paste-before-kill t
 ;; Prompts should go in the minibuffer, not in a GUI.
 use-dialog-box nil
 ;; Fix undo in commands affecting the mark.
 mark-even-if-inactive nil
 ;; Let C-k delete the whole line.
 kill-whole-line t
 ;; accept 'y' or 'n' instead of yes/no
 ;; the documentation advises against setting this variable
 ;; the documentation can get bent imo
 use-short-answers t
 ;; my source directory
 ;; default-directory "~/src/"
 ;; eke out a little more scrolling performance
 fast-but-imprecise-scrolling t
 ;; prefer newer elisp files
 load-prefer-newer t
 ;; when I say to quit, I mean quit
 confirm-kill-processes nil
 ;; I want to close these fast, so switch to it so I can just hit 'q'
 help-window-select t
 ;; this certainly can't hurt anything
 delete-by-moving-to-trash t
 ;; keep the point in the same place while scrolling
 scroll-preserve-screen-position t
 ;; more info in completions
 completions-detailed t
 ;; highlight error messages more aggressively
 next-error-message-highlight t
 ;; don't let the minibuffer muck up my window tiling
 read-minibuffer-restore-windows t
 ;; scope save prompts to individual projects
 save-some-buffers-default-predicate 'save-some-buffers-root
 ;; don't keep duplicate entries in kill ring
 kill-do-not-save-duplicates t
 ;; comment empty lines.
 comment-empty-lines t
 )

;; Searches are case-sensitive by default. `case-fold-search' is buffer-local, so it
;; needs setq-default. Toggle it for a single isearch with M-c.
(setq-default case-fold-search nil)

;; Indent with spaces unless a mode asks for tabs (makefile-mode and go-mode do).
(setq-default indent-tabs-mode nil)

;; Default to 90 for fill column.
(setq-default fill-column 90)

;; Prevent backup files from littering the filesystem.
(setq make-backup-files nil
      auto-save-default nil
      create-lockfiles nil)

;; Saves minibuffer history across Emacs restarts.
(savehist-mode)

;; Highlight matching braces
;; (show-paren-mode 1)
;; (setq show-paren-style 'parenthesis)

;; If you enable Delete Selection mode, a minor mode, then inserting text while
;; the mark is active causes the selected text to be deleted first. This is
;; normally default behaviour for text editors.
(delete-selection-mode t)

;; It’s good that Emacs supports the wide variety of file encodings it does, but UTF-8
;; should always, always be the default.
(set-charset-priority 'unicode)
(prefer-coding-system 'utf-8-unix)
(set-default-coding-systems 'utf-8-unix)

;; No menu bar, in the GUI or the terminal. In the macOS GUI, the bar at the top of the
;; screen belongs to the system, so this only empties it down to the application menu.
(menu-bar-mode -1)

;; No tool bar. Also outside the `when' below, so that GUI frames opened later from a
;; daemon (emacsclient -c), which has no window system during init, don't get one.
(when (fboundp 'tool-bar-mode)
  (tool-bar-mode -1))   ;; Emacs has the ugliest toolbar icons.

;; Configure UI elements when using the GUI version of Emacs.
(when (window-system)
  (scroll-bar-mode -1)  ;; Scroll bars don't look nice with the sidebar.
  (tooltip-mode -1))    ;; Annoying.

;; Change key bindings on Mac OS.
(when (eq system-type 'darwin)
  (setq mac-command-modifier 'meta)    ;; Set Command (⌘) as Meta
  (setq mac-option-modifier 'super)    ;; Set Option (⌥) as Super
  (setq mac-control-modifier 'control) ;; Optional: keep Control and Function keys as they are
  (setq mac-function-modifier 'none))


;; Scroll horizontally with the trackpad or by tilting the mouse wheel (useful with the
;; truncated lines below), with the horizontal direction inverted.
(setq mouse-wheel-tilt-scroll t
      mouse-wheel-flip-direction t)

;; Truncate lines that are too long rather than wrapping them. New buffers that don't
;; pick a mode of their own (such as a new buffer from C-x b) start in text-mode.
(setq-default truncate-lines t
              major-mode 'text-mode)


(add-hook 'text-mode-hook 'flyspell-mode)

;; Open Emacs on full screen.
(add-to-list 'default-frame-alist '(fullscreen . maximized))


(provide 'demacs-general)

;;; demacs-general.el ends here.
