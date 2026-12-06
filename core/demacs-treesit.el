;;; demacs-treesit.el --- Tree-sitter configuration.  -*- lexical-binding: t; -*-
;;
;;; Commentary:
;;
;; Uses Emacs's built-in tree-sitter major modes (c-ts-mode, python-ts-mode, ...) for
;; every language whose grammar is installed, and the classic modes otherwise.
;;
;; Grammars are compiled from source into ~/.emacs.d/tree-sitter. They are not
;; installed automatically: run M-x demacs/treesit-install-grammars once (it needs git
;; and a C compiler), then restart Emacs or reopen the files.
;;
;; The versions are pinned. This Emacs links libtree-sitter 0.24, which loads grammars
;; whose generated parser uses ABI 13 or 14; newer grammar releases are generated for
;; ABI 15 and fail to load. They are also releases the tree-sitter modes in Emacs 30
;; were written against.
;;
;;; Code:

(require 'treesit)

;; Language -> (repository revision source-directory). See
;; `treesit-language-source-alist'.
(setq treesit-language-source-alist
      '((bash       "https://github.com/tree-sitter/tree-sitter-bash" "v0.23.3")
        (c          "https://github.com/tree-sitter/tree-sitter-c" "v0.23.6")
        (cpp        "https://github.com/tree-sitter/tree-sitter-cpp" "v0.23.4")
        (cmake      "https://github.com/uyha/tree-sitter-cmake" "v0.5.0")
        (css        "https://github.com/tree-sitter/tree-sitter-css" "v0.23.2")
        (c-sharp    "https://github.com/tree-sitter/tree-sitter-c-sharp" "v0.23.1")
        (dockerfile "https://github.com/camdencheek/tree-sitter-dockerfile" "v0.2.0")
        (elixir     "https://github.com/elixir-lang/tree-sitter-elixir" "v0.3.4")
        (heex       "https://github.com/phoenixframework/tree-sitter-heex" "v0.8.0")
        (go         "https://github.com/tree-sitter/tree-sitter-go" "v0.23.4")
        (gomod      "https://github.com/camdencheek/tree-sitter-go-mod" "v1.1.0")
        (html       "https://github.com/tree-sitter/tree-sitter-html" "v0.23.2")
        (java       "https://github.com/tree-sitter/tree-sitter-java" "v0.23.5")
        (javascript "https://github.com/tree-sitter/tree-sitter-javascript" "v0.23.1" "src")
        (jsdoc      "https://github.com/tree-sitter/tree-sitter-jsdoc" "v0.23.2")
        (json       "https://github.com/tree-sitter/tree-sitter-json" "v0.24.8")
        ;; kotlin-ts-mode's queries need node types that no tagged release has yet
        ;; (interpolation_identifier_start, ...). Emacs 30 can only install a branch or
        ;; tag, not a commit, so this follows main (ABI 14 as of 2026-10-31, d6af96d).
        ;; If a later main fails to load, reinstall from a newer tag once one exists.
        (kotlin     "https://github.com/fwcd/tree-sitter-kotlin" "main")
        (lua        "https://github.com/tree-sitter-grammars/tree-sitter-lua" "v0.2.0")
        ;; php-ts-mode also needs html, javascript, jsdoc and css. Same pin as Emacs's
        ;; own `php-ts-mode-install-parsers'.
        (php        "https://github.com/tree-sitter/tree-sitter-php" "v0.23.11" "php/src")
        (phpdoc     "https://github.com/claytonrcarter/tree-sitter-phpdoc" "v0.1.5")
        (python     "https://github.com/tree-sitter/tree-sitter-python" "v0.23.6")
        (ruby       "https://github.com/tree-sitter/tree-sitter-ruby" "v0.23.1")
        (rust       "https://github.com/tree-sitter/tree-sitter-rust" "v0.23.2")
        ;; The swift repository only includes the generated parser on these tags.
        (swift      "https://github.com/alex-pinkus/tree-sitter-swift"
                    "0.7.3-with-generated-files")
        (toml       "https://github.com/tree-sitter-grammars/tree-sitter-toml" "v0.7.0")
        (tsx        "https://github.com/tree-sitter/tree-sitter-typescript" "v0.23.2" "tsx/src")
        (typescript "https://github.com/tree-sitter/tree-sitter-typescript" "v0.23.2"
                    "typescript/src")
        (yaml       "https://github.com/tree-sitter-grammars/tree-sitter-yaml" "v0.7.0")
        (zig        "https://github.com/tree-sitter-grammars/tree-sitter-zig" "v1.1.2")))


(defconst demacs/treesit-mode-remaps
  '((c-mode          c-ts-mode        c)
    (c++-mode        c++-ts-mode      cpp)
    (c-or-c++-mode   c-or-c++-ts-mode c cpp)
    (cmake-mode      cmake-ts-mode    cmake)
    (conf-toml-mode  toml-ts-mode     toml)
    (csharp-mode     csharp-ts-mode   c-sharp)
    (css-mode        css-ts-mode      css)
    (dockerfile-mode dockerfile-ts-mode dockerfile)
    (go-dot-mod-mode go-mod-ts-mode   gomod)
    (go-mode         go-ts-mode       go)
    (java-mode       java-ts-mode     java)
    (javascript-mode js-ts-mode       javascript) ; what auto-mode-alist uses for .js
    (js-json-mode    json-ts-mode     json)
    (js-mode         js-ts-mode       javascript)
    (mhtml-mode      html-ts-mode     html)
    (python-mode     python-ts-mode   python)
    (ruby-mode       ruby-ts-mode     ruby)
    (sh-mode         bash-ts-mode     bash)
    (swift-mode      swift-ts-mode    swift)
    (yaml-mode       yaml-ts-mode     yaml))
  "Classic modes to replace with tree-sitter modes: (MODE TS-MODE GRAMMAR...).
A classic mode is only replaced when all of its grammars are installed.
Rust is handled by rustic, see demacs-languages.el.")


(defconst demacs/treesit-auto-modes
  '(("\\.ts\\'"                          typescript-ts-mode typescript)
    ("\\.tsx\\'"                         tsx-ts-mode        tsx)
    ("\\.lua\\'"                         lua-ts-mode        lua)
    ("\\.exs?\\'"                        elixir-ts-mode     elixir heex)
    ("mix\\.lock\\'"                     elixir-ts-mode     elixir heex)
    ("\\.[hl]?eex\\'"                    heex-ts-mode       heex elixir)
    ("\\.\\(?:php[s345]?\\|phtml\\)\\'"  php-ts-mode        php html javascript jsdoc css))
  "File names for languages that only have a tree-sitter mode here:
\(REGEXP TS-MODE GRAMMAR...).  Added when all of the grammars are installed.")


(defun demacs/treesit-ready-p (grammars)
  "Return non-nil if every language in GRAMMARS has an installed grammar."
  (seq-every-p #'treesit-language-available-p grammars))


(defun demacs/treesit-setup-modes ()
  "Use tree-sitter modes for every language whose grammars are installed."
  (pcase-dolist (`(,mode ,ts-mode . ,grammars) demacs/treesit-mode-remaps)
    (when (demacs/treesit-ready-p grammars)
      (add-to-list 'major-mode-remap-alist (cons mode ts-mode))))
  (pcase-dolist (`(,regexp ,ts-mode . ,grammars) demacs/treesit-auto-modes)
    (when (demacs/treesit-ready-p grammars)
      (add-to-list 'auto-mode-alist (cons regexp ts-mode)))))


(defun demacs/treesit-install-grammars ()
  "Install every grammar in `treesit-language-source-alist' that isn't installed.
Then switch to the tree-sitter modes for files opened from now on."
  (interactive)
  (let ((missing (seq-remove #'treesit-language-available-p
                             (mapcar #'car treesit-language-source-alist))))
    (dolist (lang missing)
      (message "Installing tree-sitter grammar for %s..." lang)
      (treesit-install-language-grammar lang))
    (demacs/treesit-setup-modes)
    (message "Installed %d tree-sitter grammars%s" (length missing)
             (if missing "; reopen files to use the new modes" ""))))


(demacs/treesit-setup-modes)

(provide 'demacs-treesit)

;;; demacs-treesit.el ends here.
