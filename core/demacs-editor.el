;;; demacs-editor.el --- Editor configuration.  -*- lexical-binding: t; -*-
;;
;;; Commentary:
;;
;; This file contains editor configuration options.
;;
;;
;;; Code:

;; Default tab width.
(defvar demacs/c-mode-tab-width 3
  "Default tab width for C, C++, Java, Objective-C.")

;; Set this globally at the top level of your file
(setq-default c-default-style "ellemtel")
(setq-default c-basic-offset demacs/c-mode-tab-width)

;; Indentation for the tree-sitter modes (see demacs-treesit.el), to match the
;; clang-format style used in ptl (.clang-format): 3 columns, braces on their own lines,
;; no indentation inside namespaces, and arguments continued on the next line indented
;; one step rather than aligned with the opening parenthesis.
(defun demacs/c-ts-list-opens-on-own-line-p (_node parent _bol &rest _)
  "Non-nil if PARENT is an argument or parameter list broken after its opening.
That is, its first element starts on a later line than the \"(\" or \"<\"."
  (and (member (treesit-node-type parent)
               '("argument_list" "parameter_list"
                 "template_argument_list" "template_parameter_list"))
       (let ((first (treesit-node-child parent 0 t)))
         (and first
              (/= (line-number-at-pos (treesit-node-start parent))
                  (line-number-at-pos (treesit-node-start first)))))))


(defun demacs/c-ts-preproc-member-anchor (node parent _bol &rest _)
  "Where code inside an #if block at namespace or file level lines up.
Returns the start of the line of the enclosing namespace (or column 0 at file
level) when NODE is inside one or more preprocessor blocks there; nil otherwise."
  (unless (string-prefix-p "preproc" (treesit-node-type node))
    (let ((p parent))
      (while (and p (string-prefix-p "preproc" (treesit-node-type p)))
        (setq p (treesit-node-parent p)))
      (when (and p (not (eq p parent)))
        (pcase (treesit-node-type p)
          ("translation_unit" (save-excursion (goto-char (treesit-node-start node))
                                              (line-beginning-position)))
          ("declaration_list"
           (let ((ns (treesit-node-parent p)))
             (when (equal (treesit-node-type ns) "namespace_definition")
               (save-excursion (goto-char (treesit-node-start ns))
                               (back-to-indentation)
                               (point))))))))))


(defun demacs/c-ts-indent-style ()
  "Indentation rules for `c-ts-mode' and `c++-ts-mode': bsd, plus some changes.
- Preprocessor lines start in column 0 (IndentPPDirectives: AfterHash).
- The contents of a C++ namespace are not indented (NamespaceIndentation: None),
  also inside #if blocks.
- case labels line up with their switch (IndentCaseLabels: false), and a
  requires clause is indented under its template.
- An opening brace lines up with its statement, also for range-for loops and
  lambdas (BreakBeforeBraces: Allman). A plain block inside a block is still
  indented.
- Arguments and parameters (also template ones) broken after the \"(\" or
  \"<\" are indented one step from the line that opens them
  (AlignAfterOpenBracket: AlwaysBreak); otherwise they line up after the
  opening, as before."
  (let ((language (if (derived-mode-p 'c++-ts-mode) 'cpp 'c)))
    `(;; Preprocessor lines always start in column 0 (IndentPPDirectives: AfterHash).
      ((or (node-is "preproc") (node-is "#endif")) column-0 0)
      ;; Code inside #if blocks in a namespace or at file level is not indented.
      (demacs/c-ts-preproc-member-anchor demacs/c-ts-preproc-member-anchor 0)
      ((n-p-gp nil "declaration_list" "namespace_definition") parent-bol 0)
      ;; case labels line up with their switch (IndentCaseLabels: false).
      ((node-is "case_statement") standalone-parent 0)
      ;; A requires clause on its own line is indented under its template.
      ((node-is "requires_clause") parent-bol c-ts-mode-indent-offset)
      ((and (node-is "compound_statement") (not (parent-is "compound_statement")))
       standalone-parent 0)
      (demacs/c-ts-list-opens-on-own-line-p parent-bol c-ts-mode-indent-offset)
      ,@(alist-get 'bsd (c-ts-mode--indent-styles language)))))

(setq c-ts-mode-indent-offset demacs/c-mode-tab-width
      c-ts-mode-indent-style #'demacs/c-ts-indent-style
      java-ts-mode-indent-offset demacs/c-mode-tab-width)

;; -----------------------------------------------------------------------------
;; Clang format
;; -----------------------------------------------------------------------------

(use-package clang-format
  :commands (clang-format-buffer clang-format-region)
  :bind (("C-c f" . clang-format-buffer)
         ("C-c r" . clang-format-region)))

;; Formats on save. clang-format+-mode only turns formatting on when the project has a
;; .clang-format (or _clang-format) file; set `clang-format+-always-enable' to format
;; without one. To format by hand, use C-c f / C-c r above.
;;
;; It reformats only the lines changed since the last save. Its default, `definition'
;; (the whole function or class around each change), finds that function with CC Mode's
;; parser, which the tree-sitter modes (c-ts-mode, c++-ts-mode) do not set up: saving then
;; failed with "Before-save hook error: (wrong-type-argument stringp nil)". `buffer'
;; would also work, but reformats untouched lines in files not yet clang-formatted.
(use-package clang-format+
  :hook ((c-mode c++-mode java-mode objc-mode protobuf-mode
          c-ts-mode c++-ts-mode java-ts-mode) . clang-format+-mode)
  :custom
  (clang-format+-context 'modification))

;; -----------------------------------------------------------------------------
;; Whitespace handling
;; -----------------------------------------------------------------------------

;; Cleans up whitespace (trailing whitespace, blank lines at the start and end, etc.)
;; when saving, but only in files that were already clean when opened, so editing
;; someone else's messy file doesn't turn into a whitespace-only diff.
(use-package whitespace-cleanup-mode
  :config
  (global-whitespace-cleanup-mode 1))

;; -----------------------------------------------------------------------------
;; Functions
;; -----------------------------------------------------------------------------

(defun demacs/untabify-unless-indent-tabs ()
  "Replace tabs with spaces, unless this buffer indents with tabs.
Modes that need tabs, such as `makefile-mode' and `go-mode', set
`indent-tabs-mode' to t and are left alone."
  (unless indent-tabs-mode
    (untabify (point-min) (point-max))))


(defun demacs/indent-just-yanked ()
  "Re-indent whatever you just yanked appropriately."
  (interactive)
  (exchange-point-and-mark)
  (indent-region (region-beginning) (region-end))
  (deactivate-mark))


;; -----------------------------------------------------------------------------
;; Programming mode hooks
;; -----------------------------------------------------------------------------

;; Programming modes already add a final newline on save: prog-mode sets
;; `require-final-newline' from `mode-require-final-newline', which is t. Spaces vs tabs
;; comes from the global default of `indent-tabs-mode' (nil, in demacs-general.el), so
;; that modes that need tabs, such as go-mode, can still turn them on.

(defun demacs/c-mode-common-hook ()
  "Customizations for \='c-mode', \='c++-mode', \='objc-mode' and \='java-mode'."

  (setq
   tab-width demacs/c-mode-tab-width
   indent-tabs-mode nil)    ;; Ensure that tabs are not inserted.

  ;; Ensure that substatement indentation brackets do not get indented.
  (c-set-offset 'substatement-open 0))


(defun demacs/c-ts-mode-hook ()
  "Customizations for the tree-sitter C, C++ and Java modes."
  (setq tab-width demacs/c-mode-tab-width))


(defun demacs/makefile-mode-hook ()
  "Customization for makefile mode."
  (setq indent-tabs-mode t))

;; -----------------------------------------------------------------------------
;; Hooks
;; -----------------------------------------------------------------------------

(add-hook 'c-mode-common-hook #'demacs/c-mode-common-hook)
(add-hook 'c-ts-base-mode-hook #'demacs/c-ts-mode-hook)
(add-hook 'java-ts-mode-hook #'demacs/c-ts-mode-hook)
(add-hook 'makefile-mode-hook #'demacs/makefile-mode-hook)

;; Convert tabs to spaces upon saving the file, unless the buffer indents with tabs.
(add-hook 'before-save-hook #'demacs/untabify-unless-indent-tabs)

;; Turn on electric pair mode for now.
(add-hook 'prog-mode-hook #'electric-pair-mode)

;; Line numbers in code and text buffers.
(add-hook 'prog-mode-hook #'display-line-numbers-mode)
(add-hook 'text-mode-hook #'display-line-numbers-mode)

;; Use visual line mode when compiling.
(add-hook 'compilation-mode-hook 'visual-line-mode)

;; Treat underscores as part of the word.
(add-hook 'prog-mode-hook 'superword-mode)

;; -----------------------------------------------------------------------------
;; Key Bindings
;; -----------------------------------------------------------------------------

;; Toggle comments on the region, or on the current line and move to the next.
;; Replaces `comment-dwim', which is still available through M-x.
(bind-key "M-;"   #'comment-line)
(bind-key "C-c q" #'fill-paragraph)
(bind-key "C-c Q" #'set-fill-column)
(bind-key "C-c I" #'demacs/indent-just-yanked)

(bind-key "C-j"   #'newline-and-indent)

(provide 'demacs-editor)

;;; demacs-editor.el ends here.
