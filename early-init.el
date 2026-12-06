;;; early-init.el --- Emacs early init.  -*- lexical-binding: t; -*-
;;
;;; Commentary:
;;
;;  Loaded before init.el, before package.el and the first frame are set up.
;;  ~/.emacs.d/early-init.el is a symlink to this file, like init.el.
;;
;;; Code:
;;

;; Packages are managed by straight.el (see init.el), so stop package.el from
;; activating packages at startup. This only works here: by the time init.el
;; runs, package.el has already started.
(setq package-enable-at-startup nil)

;; Packages are natively compiled in the background, and the compiler's warnings about
;; their code (such as go-mode's optional calls into eglot) popped up the *Warnings*
;; buffer. They are about the packages, not this config, so only log them: they're still
;; in *Warnings*, but it no longer opens by itself.
(setq native-comp-async-report-warnings-errors 'silent)

;;; early-init.el ends here.
