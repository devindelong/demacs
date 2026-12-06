;;; demacs-languages.el --- Language support configuration.  -*- lexical-binding: t; -*-
;;
;;; Commentary:
;;
;; This file contains packages and general support for various programming
;; languages.
;;
;;
;;; Packages:
;;
;; - yaml-mode
;; - protobuf-mode
;; - dockerfile-mode
;; - csv-mode
;; - cuda-mode
;; - cmake-mode
;; - rust-mode (installed by rustic)
;; - rustic
;; - go-mode
;; - gotest
;; - cc-mode
;; - modern-cpp-font-lock
;; - markdown-mode
;; - swift-mode
;; - swift-ts-mode
;; - kotlin-ts-mode
;; - zig-ts-mode
;;
;;
;;; Code:


;; (use-package highlight-doxygen
;;   :straight t
;;   :hook (prog-mode . highlight-doxygen-mode))

(use-package yaml-mode
  :mode (("\\.yaml\\'" . yaml-mode)
         ("\\.yml\\'" . yaml-mode)
         ("\\.clangd\\'" . yaml-mode)
         ("\\.clang-format\\'" . yaml-mode)
         ("\\.circleci/config\\.yml\\'" . yaml-mode)))

(use-package protobuf-mode)

(use-package dockerfile-mode)

(use-package csv-mode
  :mode
  ("\\.[Cc][Ss][Vv]\\'" . csv-mode))


(use-package cuda-mode
  :mode
  ("\\.cuh?\\'" . cuda-mode))


(use-package cmake-mode
  :mode
  ("\\.cmake\\'" . cmake-mode)
  ("CMakeLists\\.txt\\'" . cmake-mode))


;; Rust. rustic-mode is derived from rust-mode, and rustic installs rust-mode as a
;; dependency, so rust-mode needs no configuration of its own. Formatting on save is
;; left to rustic; turning on `rust-format-on-save' too would run rustfmt twice.
(use-package rustic
  :init
  ;; Derive rustic-mode from rust-ts-mode instead of rust-mode's own when the Rust
  ;; tree-sitter grammar is installed (see demacs-treesit.el). Must be set before
  ;; rust-mode loads.
  (setq rust-mode-treesitter-derive (treesit-language-available-p 'rust))
  :bind (:map rustic-mode-map
              ("C-c a t" . rustic-cargo-current-test)
              ("C-c m" . rustic-compile))
  :custom
  (rustic-lsp-client 'eglot)
  (rustic-format-trigger 'on-save))  ;; Replaces the obsolete `rustic-format-on-save'.


;; go-mode's `gofmt-before-save' only formats go-mode buffers, not go-ts-mode ones.
(defun demacs/gofmt-before-save ()
  "Run gofmt before saving a Go buffer, in `go-mode' or `go-ts-mode'."
  (when (derived-mode-p 'go-mode)
    (require 'go-mode)
    (gofmt)))


(use-package go-mode
  :hook
  (before-save . demacs/gofmt-before-save))


(use-package gotest)


;; Python: format with ruff on save (black-compatible; finds the project's ruff or
;; pyproject.toml settings). Language features come from basedpyright through eglot.
(defun demacs/ruff-format-buffer ()
  "Format the current Python buffer with `ruff format', keeping point in place."
  (interactive)
  (let ((output (generate-new-buffer " *ruff format*"))
        (errors (make-temp-file "ruff-format")))
    (unwind-protect
        (if (zerop (call-process-region (point-min) (point-max) "ruff" nil
                                        (list output errors) nil
                                        "format" "--stdin-filename"
                                        (or buffer-file-name "stdin.py") "-"))
            (replace-buffer-contents output)
          (message "ruff format failed: %s"
                   (with-temp-buffer (insert-file-contents errors)
                                     (string-trim (buffer-string)))))
      (kill-buffer output)
      (delete-file errors))))


(defun demacs/ruff-format-on-save ()
  "Format this Python buffer with ruff before each save, if ruff is installed."
  (when (executable-find "ruff")
    (add-hook 'before-save-hook #'demacs/ruff-format-buffer nil t)))


(add-hook 'python-mode-hook #'demacs/ruff-format-on-save)
(add-hook 'python-ts-mode-hook #'demacs/ruff-format-on-save)


(use-package cc-mode)


(use-package modern-cpp-font-lock)


(use-package markdown-mode
  :commands gfm-mode markdown-mode
  :mode
  ("README\\.md\\'" . gfm-mode)
  ("\\.md\\'" . markdown-mode)
  ("\\.markdown\\'" . markdown-mode))


(use-package swift-mode)


;; Tree-sitter modes for Swift, Kotlin and Zig. Their grammars are in demacs-treesit.el.
;; swift-ts-mode replaces swift-mode when the Swift grammar is installed.
(use-package swift-ts-mode
  :defer t)


(use-package kotlin-ts-mode
  :mode "\\.kts?\\'")


(use-package zig-ts-mode
  :mode "\\.\\(?:zig\\|zon\\)\\'")


(provide 'demacs-languages)

;;; demacs-languages.el ends here
