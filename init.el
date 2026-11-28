;;; init.el --- Emacs Init.  -*- lexical-binding: t; -*-
;;
;;; Commentary:
;;
;;  Sets up straight.el and use-package, then loads the demacs modules in core/.
;;  early-init.el runs before this file, and custom.el is loaded at the end.
;;
;;; Code:
;;

;; ----------------------------------------------------------------------------
;;
;; Define and initialize package repositories
;;
;; ----------------------------------------------------------------------------

;; https://www.reddit.com/r/emacs/comments/mtb05k/emacs_init_time_decreased_65_after_i_realized_the/
(defvar straight-check-for-modifications '(check-on-save find-when-checking))
;; (setq gc-cons-threshold (* 100 1024 1024))

;; This preamble is part of straight-use-package My understanding, in
;; reading straight documentation is that it has better load
;; times. However, the configuration options I often see leverage
;; "use-package" which is why most of my package declarations look as
;; they do.
;;
;; The bootstrap snippet from straight's README (bootstrap version 7). It downloads
;; and runs straight's installer only on a fresh setup, when straight isn't cloned yet.
;;
;; The installer reads `bootstrap-version' as a dynamic variable, so declare it special;
;; otherwise lexical-binding makes the `let' below invisible to it.
(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name
        "straight/repos/straight.el/bootstrap.el"
        (or (bound-and-true-p straight-base-dir)
            user-emacs-directory)))
      (bootstrap-version 7))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
        (url-retrieve-synchronously
         "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
         'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))

;; I saw that straight loaded use-package to take advantage of the
;; use-package syntax which is often how things are documented.
;;
;; straight.el is the only package manager: package.el is kept from starting in
;; early-init.el, and every use-package declaration is installed by straight.
(straight-use-package 'project)
;; Use the eglot that comes with Emacs, not straight's copy. Newer eglot releases need
;; packages from newer Emacs versions (such as refactor.el); declaring it here, before
;; anything that depends on it, also stops straight from installing it as a dependency.
(straight-use-package '(eglot :type built-in))
(straight-use-package 'use-package)
(setq straight-use-package-by-default t)

;; Emacs needs ispell on macos. Installed aspell via Homebrew.
(setq ispell-program-name "aspell")

;; ----------------------------------------------------------------------------
;;
;; Configure project directories.
;;
;; ----------------------------------------------------------------------------

;; Emacs user directory.
(defvar emacs-dir (expand-file-name user-emacs-directory))

;; Settings
(defvar demacs-dir
  (expand-file-name "demacs/core" user-emacs-directory))
(add-to-list 'load-path demacs-dir)

(require 'demacs-general)
(require 'demacs-org)
(require 'demacs-system)
(require 'demacs-ui)
(require 'demacs-themes)
(require 'demacs-editor)
(require 'demacs-treesit)
(require 'demacs-languages)
(require 'demacs-git)

;; -----------------------------------------------------------------------------
;;
;; Customize
;;
;; -----------------------------------------------------------------------------

;; Keep the settings Emacs saves through M-x customize (fonts, safe themes, safe
;; local variables, ...) in custom.el next to this file, instead of appending them
;; to init.el.
(setq custom-file (expand-file-name "demacs/custom.el" user-emacs-directory))
(when (file-exists-p custom-file)
  (load custom-file nil 'nomessage))

;; Commands enabled with M-x enable-command (Emacs writes these lines to init.el).
(put 'downcase-region 'disabled nil)
(put 'upcase-region 'disabled nil)

;;; init.el ends here.
