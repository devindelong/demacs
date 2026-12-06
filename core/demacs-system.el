;;; demacs-system.el --- System configuration.  -*- lexical-binding: t; -*-
;;
;;; Commentary:
;;
;; This file contains system configuration options.
;;
;;
;;; Packages:
;;
;; - wgrep
;; - yasnippet
;; - yasnippet-snippets
;; - vundo
;; - avy
;; - ace-window
;; - envrc
;; - helpful
;; - ripgrep
;; - which-key
;; - exec-path-from-shell
;; - docker
;; - vterm
;; - projectile
;; - color
;; - ansi-color
;; - diminish
;; - eglot
;; - dape
;; - beardbolt
;; - nerd-icons
;; - marginalia
;; - nerd-icons-completion
;; - dired
;; - dired-subtree
;; - dired-collapse
;; - dired-filter
;; - dired-narrow
;; - dired-ranger
;; - dired-hacks-utils
;; - nerd-icons-dired
;; - flycheck
;; - flycheck-posframe
;; - corfu
;; - cape
;; - vertico
;; - orderless
;; - emacs
;; - consult
;; - consult-flycheck
;; - consult-projectile
;; - consult-yasnippet
;; - embark
;; - embark-consult
;;
;;
;;; Code:

;; -----------------------------------------------------------------------------
;; Tools
;; -----------------------------------------------------------------------------

;; Doxygen formatting.
;; (use-package doxygen-mode
;;   :straight t
;;   :hook ((c++-mode c-mode) . doxygen-mode))

;; Useful for editing grep results:
;;
;; 1) "M-s r" invoke `consult-ripgrep' and type the search
;; 2) "C-. E" invoke `embark-act', then `embark-export', to put the matches in a grep
;;    buffer
;; 3) "C-c C-p" invoke `wgrep-change-to-wgrep-mode' and edit the matching lines
;; 4) Apply or cancel
;;    a) Apply: "C-c C-c" (or "C-x C-s") invoke `wgrep-finish-edit'. This changes the
;;       files' buffers but doesn't save them; "C-x s" saves them.
;;    b) Cancel: "C-c C-k" invoke `wgrep-abort-changes'
;;
(use-package wgrep
  :after (embark-consult ripgrep))


;; YASnippet is a template system for Emacs. It allows you to type an
;; abbreviation and automatically expand it into function templates.
;; Bundled language templates include: C, C++, C#, Perl, Python, Ruby,
;; SQL, LaTeX, HTML, CSS and more.
(use-package yasnippet
  :diminish yas-minor-mode
  :config
  (yas-global-mode)
  :custom
  (yas-prompt-functions '(yas-completing-prompt)))


;; A large collection of ready-made snippets (C++, CMake, Python, Org, ...) for yasnippet.
;; Type a snippet's key and press TAB; M-x consult-yasnippet lists the available ones.
(use-package yasnippet-snippets
  :after yasnippet)


;; Better help.
(use-package helpful
  :bind
  (("C-h k"   . helpful-key)
   ("C-h f"   . helpful-callable)
   ("C-h v"   . helpful-variable)
   ("C-c C-d" . helpful-at-point)
   ("C-h F"   . helpful-function)
   ("C-h C"   . helpful-command)))


(use-package ripgrep)


(use-package which-key
  :custom
  (which-key-show-remaining-keys t)
  (which-key-sort-order 'which-key-prefix-then-key-order)
  :config
  (which-key-mode 1)
  (which-key-setup-minibuffer)
  (set-face-attribute
    'which-key-local-map-description-face nil :weight 'bold))


;; A GNU Emacs library to ensure environment variables inside Emacs look the same as in
;; the user's shell. Basically commands on a shell path are visible in emacs
;;
;; Only needed when Emacs isn't started from a shell: the macOS GUI (launched from the
;; Dock or Finder) and a daemon. Emacs in a terminal already inherits the shell's
;; environment, so it skips starting an extra shell.
(use-package exec-path-from-shell
  :if (or (memq window-system '(mac ns x pgtk)) (daemonp))
  :init
  (exec-path-from-shell-initialize))


;; Run Docker commands in Emacs.
(use-package docker
  :bind ("C-c d" . docker))


;; A real terminal in Emacs: vterm runs your shell (zsh) in a terminal emulator built
;; on libvterm, so full-screen programs (htop, less, ssh, ...) work as in a terminal
;; app. C-c t opens one in the current directory; C-u C-c t opens another. Inside it,
;; most keys go to the shell; C-c C-t switches to copy mode (move and copy like a normal
;; buffer, RET to copy and return). It needs a compiled module, which uses Homebrew's
;; libvterm and cmake (brew install libvterm cmake); it's built automatically the first
;; time vterm loads on a new machine.
(use-package vterm
  :bind ("C-c t" . vterm)
  :custom
  (vterm-always-compile-module t) ; Build the module without asking
  (vterm-max-scrollback 10000)
  (vterm-kill-buffer-on-exit t))  ; Close the buffer when the shell exits

;; -----------------------------------------------------------------------------
;; Miscellaneous
;; -----------------------------------------------------------------------------


;; Project management.
(use-package projectile)


(use-package color)


(use-package ansi-color
  :config
  (ansi-color-for-comint-mode-on)
  (setq ansi-color-for-compilation-mode t)
  :hook
  (compilation-filter . ansi-color-compilation-filter))


;; When we diminish a mode, we are saying we want it to continue doing its work for us,
;; but we no longer want to be reminded of it
(use-package diminish
  :config
  (diminish 'visual-line-mode))


;; Follow a project's .editorconfig file (indent style and size, final newline, ...).
;; Built into Emacs 30.
(editorconfig-mode 1)


;; Undo history as a tree: C-x u opens it, then move with the arrow keys (or f/b, n/p)
;; to any earlier state, including ones undone and redone, and q to leave.
(use-package vundo
  :bind ("C-x u" . vundo))


;; Jump to any visible text: C-: then type a few characters of the target, then the
;; highlighted letters that appear on the matches.
(use-package avy
  :bind ("C-:" . avy-goto-char-timer))


;; Jump between windows: M-o then the number shown in the window. With two windows it
;; just switches.
(use-package ace-window
  :bind ("M-o" . ace-window))


;; Per-project environment variables from a project's .envrc file, using direnv
;; (brew install direnv). Each buffer, compilation and language server in the project
;; gets them, e.g. PICO_SDK_PATH or a toolchain on PATH. Run `direnv allow' in the
;; project once (or M-x envrc-allow) to trust its .envrc. Enabled after init so its
;; hook runs before other modes' hooks.
(use-package envrc
  :hook (after-init . envrc-global-mode))


;; -----------------------------------------------------------------------------
;; Eglot
;; -----------------------------------------------------------------------------

;; Language servers, by major mode: ((MODE...) PROGRAM ARG...). Eglot starts in these
;; modes only if PROGRAM is installed, so a language without its server installed
;; simply has no LSP. Installed with Homebrew: clangd (llvm), basedpyright,
;; neocmakelsp, bash-language-server, yaml-language-server,
;; vscode-langservers-extracted (JSON, HTML, CSS), taplo and marksman. sourcekit-lsp
;; comes with Xcode. Rust is not here: rustic starts eglot with rust-analyzer itself.
(defconst demacs/lsp-servers
  '(((c-mode c-ts-mode c++-mode c++-ts-mode objc-mode cuda-mode)
     "/opt/homebrew/opt/llvm/bin/clangd")
    ((python-mode python-ts-mode)        "basedpyright-langserver" "--stdio")
    ((cmake-mode cmake-ts-mode)          "neocmakelsp" "stdio")
    ((sh-mode bash-ts-mode)              "bash-language-server" "start")
    ((yaml-mode yaml-ts-mode)            "yaml-language-server" "--stdio")
    ((js-json-mode json-ts-mode)         "vscode-json-language-server" "--stdio")
    ((mhtml-mode html-ts-mode)           "vscode-html-language-server" "--stdio")
    ((css-mode css-ts-mode)              "vscode-css-language-server" "--stdio")
    ((conf-toml-mode toml-ts-mode)       "taplo" "lsp" "stdio")
    ((markdown-mode gfm-mode)            "marksman" "server")
    ((swift-mode swift-ts-mode)          "sourcekit-lsp")
    ;; Not installed yet (brew install ...):
    ((go-mode go-ts-mode go-dot-mod-mode go-mod-ts-mode) "gopls")         ; go, gopls
    ((js-mode js-ts-mode typescript-ts-mode tsx-ts-mode)
     "typescript-language-server" "--stdio")                              ; typescript-language-server
    ((lua-ts-mode)                       "lua-language-server")           ; lua-language-server
    ((kotlin-ts-mode)                    "kotlin-language-server")        ; kotlin-language-server
    ((zig-ts-mode)                       "zls")                           ; zls
    ((java-mode java-ts-mode)            "jdtls")                         ; jdtls
    ((ruby-mode ruby-ts-mode)            "ruby-lsp")                      ; ruby-lsp
    ((elixir-ts-mode heex-ts-mode)       "elixir-ls"))                    ; elixir-ls
  "Language server for each group of major modes: ((MODE...) PROGRAM ARG...).")


(defun demacs/eglot-ensure-if-installed ()
  "Start eglot in this buffer if its mode's server in `demacs/lsp-servers' is installed."
  (when-let* ((server (seq-find (lambda (entry) (memq major-mode (car entry)))
                                demacs/lsp-servers)))
    (when (executable-find (cadr server))
      (eglot-ensure))))


(dolist (server demacs/lsp-servers)
  (dolist (mode (car server))
    (add-hook (intern (format "%s-hook" mode)) #'demacs/eglot-ensure-if-installed)))


(use-package eglot
  :straight (:type built-in) ; see init.el
  :custom
  (eglot-autoshutdown t)
  (eglot-events-buffer-config '(:size 0 :format full)) ;; Size 0 disables the events log.
  (eglot-extend-to-xref nil)
  (eglot-ignored-server-capabilities
   '(:hoverProvider
     :inlayHintProvider
     :documentHighlightProvider
     :documentFormattingProvider
     :documentRangeFormattingProvider
     :documentOnTypeFormattingProvider
     :colorProvider
     :foldingRangeProvider
     :codeActionProvider
     ))
  (eglot-stay-out-of '(yasnippet)))

(with-eval-after-load 'eglot
  (dolist (server demacs/lsp-servers)
    (add-to-list 'eglot-server-programs (cons (car server) (cdr server)))))

;; -----------------------------------------------------------------------------
;; Debugging and code generation
;; -----------------------------------------------------------------------------

;; Debugger client (Debug Adapter Protocol). M-x dape, pick a configuration, then use
;; the C-x C-a prefix (C-x C-a C-h lists the keys) to step, set breakpoints, etc.
;;
;; `gdb-rp2350' attaches to firmware running on a board through a debug probe: start
;; OpenOCD first (it serves gdb on localhost:3333), then pick the ELF that's on the
;; board. It uses Homebrew's gdb, which supports ARM and the gdb --interpreter=dap mode
;; dape needs; the Arm toolchain's arm-none-eabi-gdb is built without Python, so it
;; can't. The RP2350 needs Raspberry Pi's OpenOCD (from the Pico SDK tools) rather than
;; Homebrew's.
(use-package dape
  :commands dape
  :config
  (add-to-list 'dape-configs
               '(gdb-rp2350
                 modes (c-mode c-ts-mode c++-mode c++-ts-mode)
                 ensure dape-ensure-command
                 command "gdb"
                 command-args ("--interpreter=dap")
                 command-cwd dape-command-cwd
                 :request "attach"
                 :program demacs/dape-read-elf
                 :target "localhost:3333")))


(defun demacs/dape-read-elf ()
  "Ask for the firmware ELF to debug, starting in the project's build directory."
  (let ((build (expand-file-name "build/" (dape-cwd))))
    (expand-file-name
     (read-file-name "Firmware ELF: " (if (file-directory-p build) build (dape-cwd))
                     nil t))))


;; Shows the assembly the compiler generates for the current C, C++ or Rust buffer,
;; side by side; matching source and assembly lines are highlighted together. C-c b
;; compiles and shows it (M-x beardbolt-mode recompiles as you edit); C-c B clears the
;; colours. It compiles with the file's command from compile_commands.json, found by
;; searching upward from the file; ptl's CMakeLists.txt links its build's file into
;; the project root (otherwise beardbolt uses the host's gcc/g++, whose Mach-O
;; assembly it can't read).
(use-package beardbolt
  :bind (("C-c b" . beardbolt-compile)
         ;; Remove the matching-line colours from the source and assembly buffers.
         ;; beardbolt only does this itself when the assembly buffer is killed, not
         ;; when its window is closed or it's hidden.
         ("C-c B" . beardbolt-clear-rainbow-overlays))
  :config
  ;; Rust buffers are in rustic-mode, which beardbolt doesn't know by name.
  (add-to-list 'beardbolt-languages
               (cons 'rustic-mode (cdr (assq 'rust-mode beardbolt-languages)))))

;; -----------------------------------------------------------------------------
;; Icons
;; -----------------------------------------------------------------------------


(use-package nerd-icons
  ;; :custom The Nerd Font you want to use in GUI "Symbols Nerd Font Mono" is the default
  ;; and is recommended but you can use any other Nerd Font if you want
  ;; (nerd-icons-font-family "Symbols Nerd Font Mono")
  )


;; -----------------------------------------------------------------------------
;; Marginalia
;; -----------------------------------------------------------------------------

;; Adds marginalia to the minibuffer completions. Marginalia are marks or annotations
;; placed at the margin of the page of a book or in this case helpful colorful annotations
;; placed at the margin of the minibuffer for your completion candidates.
(use-package marginalia
  :config
  (marginalia-mode))


;; Nerd icons for marginalia.
(use-package nerd-icons-completion
  :after marginalia
  :config
  (nerd-icons-completion-mode)
  (add-hook 'marginalia-mode-hook #'nerd-icons-completion-marginalia-setup))


;; -----------------------------------------------------------------------------
;; Dired
;; -----------------------------------------------------------------------------


;; File browser.
(use-package dired
  :straight (:type built-in)
  :hook ((dired-mode . hl-line-mode)
         (dired-mode . dired-hide-details-mode)))


;; Adds collapsible sub-menus.
(use-package dired-subtree
        :after dired
        :bind (:map dired-mode-map
                    ("i" . dired-subtree-insert)
                    (";" . dired-subtree-remove)
                    ("<tab>" . dired-subtree-toggle)
                    ("<backtab>" . dired-subtree-cycle)))


;; Collapses nested folders with single elements.
(use-package dired-collapse
  :hook (dired-mode . dired-collapse-mode))


(use-package dired-filter
  :after dired)


;; Narrow down the files with search.
(use-package dired-narrow
  :after dired
  :bind (:map dired-mode-map
              ("C-s" . dired-narrow)))


(use-package dired-ranger
  :after dired)


(use-package dired-hacks-utils
  :after dired)


(use-package nerd-icons-dired
  :after (dired nerd-icons)
  :hook
  (dired-mode . nerd-icons-dired-mode))


;; -----------------------------------------------------------------------------
;; Flycheck
;; -----------------------------------------------------------------------------


;; Flycheck is a modern on-the-fly syntax checking extension for GNU Emacs, intended as
;; replacement for the older Flymake extension which is part of GNU Emacs.
;;
;; Flycheck 38 and newer report Eglot's diagnostics themselves, with
;; `global-flycheck-eglot-mode'. The separate flycheck-eglot package defines the same names,
;; so the two must not both be loaded: running both mixed their functions and broke
;; automatic checking with (wrong-type-argument listp ...) errors.
(use-package flycheck
  :hook (after-init . global-flycheck-mode)
  :config
  (global-flycheck-eglot-mode 1))


(use-package flycheck-posframe
  :after flycheck
  :config (add-hook 'flycheck-mode-hook #'flycheck-posframe-mode))


;; -----------------------------------------------------------------------------
;; Corfu (in-buffer completion)
;; -----------------------------------------------------------------------------


;; Completion popup as you type, using Emacs's own completion-at-point (eglot, the
;; major modes, cape below) and the same orderless matching as the minibuffer. Type
;; a space to add another orderless component. RET or TAB inserts the selection,
;; M-n/M-p or the arrows move, C-g closes. Recently chosen candidates come first
;; (corfu-history, saved by savehist), and the documentation of the selected one
;; pops up beside it (corfu-popupinfo).
(use-package corfu
  :custom
  (corfu-auto t)                ;; Pop up while typing, not only on TAB
  (corfu-auto-prefix 2)         ;; ... after 2 characters
  (corfu-auto-delay 0.2)
  (corfu-cycle t)
  (corfu-popupinfo-delay '(0.5 . 0.2))
  :init
  (global-corfu-mode)
  (corfu-history-mode)
  (corfu-popupinfo-mode)
  :config
  (add-to-list 'savehist-additional-variables 'corfu-history))


;; TAB indents the line, or completes if it's already indented.
(setq tab-always-indent 'complete)

;; Don't offer dictionary words while typing prose (Emacs 30 does this in text modes).
(setq text-mode-ispell-word-completion nil)


;; Extra completion sources. Words from open buffers come after the mode's own
;; completion, so outside eglot buffers names from the current project still complete
;; (this replaces company's dabbrev-code backend), and file names complete anywhere.
(use-package cape
  :init
  (add-hook 'completion-at-point-functions #'cape-dabbrev)
  (add-hook 'completion-at-point-functions #'cape-file)
  :config
  ;; Ask the language server again as you type, instead of filtering its first answer.
  (advice-add 'eglot-completion-at-point :around #'cape-wrap-buster))


;; -----------------------------------------------------------------------------
;; Vertico
;; -----------------------------------------------------------------------------


;; Vertical completions.
(use-package vertico
  :init
  (vertico-mode)
  :custom
  (vertico-count 20)
  (vertico-resize t)
  (vertico-cycle t)
  :bind (:map vertico-map
              ("<tab>"    . vertico-insert)
              ("<escape>" . minibuffer-keyboard-quit)
              ("?"        . minibuffer-completion-help)
              ("C-M-n"    . vertico-next-group)
              ("C-M-p"    . vertico-previous-group)))


;; -----------------------------------------------------------------------------
;; Orderless
;; -----------------------------------------------------------------------------


(use-package orderless
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles basic partial-completion))))
  (orderless-component-separator 'orderless-escapable-split)
  (orderless-matching-styles
   '(orderless-literal
     orderless-prefixes
     orderless-initialism
     orderless-regexp
     ;; orderless-flex
     ;; orderless-strict-leading-initialism
     ;; orderless-strict-initialism
     ;; orderless-strict-full-initialism
     ;; orderless-without-literal          ; Recommended for dispatches instead
     ))
  )


;; -----------------------------------------------------------------------------
;; Emacs
;; -----------------------------------------------------------------------------


(use-package emacs
  :init
  ;; Add prompt indicator to `completing-read-multiple'.
  ;; We display [CRM<separator>], e.g., [CRM,] if the separator is a comma.
  (defun crm-indicator (args)
    (cons (format "[CRM%s] %s"
                  (replace-regexp-in-string
                   "\\`\\[.*?]\\*\\|\\[.*?]\\*\\'" ""
                   crm-separator)
                  (car args))
          (cdr args)))
  (advice-add #'completing-read-multiple :filter-args #'crm-indicator)

  ;; Do not allow the cursor in the minibuffer prompt
  (setq minibuffer-prompt-properties
        '(read-only t cursor-intangible t face minibuffer-prompt))
  (add-hook 'minibuffer-setup-hook #'cursor-intangible-mode)

  ;; Emacs 28: Hide commands in M-x which do not work in the current mode.
  ;; Vertico commands are hidden in normal buffers.
   (setq read-extended-command-predicate
         #'command-completion-default-include-p)

  ;; Enable recursive minibuffers
  (setq enable-recursive-minibuffers t))


;; -----------------------------------------------------------------------------
;; Consult
;; -----------------------------------------------------------------------------


(use-package consult
  ;; Replace bindings. Lazily loaded due by `use-package'.
  :bind (;; C-c bindings (mode-specific-map)
         ("C-c h" . consult-history)
         ("C-c m" . consult-mode-command)
         ("C-c k" . consult-kmacro)
         ;; C-x bindings (ctl-x-map)
         ("C-x M-:" . consult-complex-command)     ;; orig. repeat-complex-command
         ("C-x b"   . consult-buffer)              ;; orig. switch-to-buffer
         ("C-x 4 b" . consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
         ("C-x 5 b" . consult-buffer-other-frame)  ;; orig. switch-to-buffer-other-frame
         ("C-x r b" . consult-bookmark)            ;; orig. bookmark-jump
         ("C-x p b" . consult-project-buffer)      ;; orig. project-switch-to-buffer
         ;; Custom M-# bindings for fast register access
         ("M-#"   . consult-register-load)
         ("M-'"   . consult-register-store)        ;; orig. abbrev-prefix-mark (unrelated)
         ("C-M-#" . consult-register)
         ;; Other custom bindings
         ("M-y" . consult-yank-pop)                ;; orig. yank-pop
         ;; M-g bindings (goto-map)
         ("M-g e"   . consult-compile-error)
         ("M-g g"   . consult-goto-line)           ;; orig. goto-line
         ("M-g M-g" . consult-goto-line)           ;; orig. goto-line
         ("M-g o"   . consult-outline)             ;; Alternative: consult-org-heading
         ("M-g m"   . consult-mark)
         ("M-g k"   . consult-global-mark)
         ("M-g i"   . consult-imenu)
         ("M-g I"   . consult-imenu-multi)
         ;; M-s bindings (search-map)
         ("M-s d"   . consult-find)
         ("M-s D"   . consult-locate)
         ("M-s g"   . consult-grep)
         ("M-s G"   . consult-git-grep)
         ("M-s r"   . consult-ripgrep)
         ("M-s l"   . consult-line)
         ("M-s L"   . consult-line-multi)
         ("M-s m"   . consult-multi-occur)
         ("M-s k"   . consult-keep-lines)
         ("M-s u"   . consult-focus-lines)
         ;; Isearch integration
         ("M-s e"   . consult-isearch-history)
         :map isearch-mode-map
         ("M-e"   . consult-isearch-history)       ;; orig. isearch-edit-string
         ("M-s e" . consult-isearch-history)       ;; orig. isearch-edit-string
         ("C-s"   . consult-line)                  ;; needed by consult-line to detect isearch
         ("M-s L" . consult-line-multi)            ;; needed by consult-line to detect isearch
         ;; Minibuffer history
         :map minibuffer-local-map
         ("M-s" . consult-history)                 ;; orig. next-matching-history-element
         ("M-r" . consult-history))                ;; orig. previous-matching-history-element

  ;; Enable automatic preview at point in the *Completions* buffer. This is
  ;; relevant when you use the default completion UI.
  :hook (completion-list-mode . consult-preview-at-point-mode)

  ;; The :init configuration is always executed (Not lazy)
  :init

  ;; Optionally configure the register formatting. This improves the register
  ;; preview for `consult-register', `consult-register-load',
  ;; `consult-register-store' and the Emacs built-ins.
  (setq register-preview-delay 0.5
        register-preview-function #'consult-register-format)

  ;; Optionally tweak the register preview window.
  ;; This adds thin lines, sorting and hides the mode line of the window.
  (advice-add #'register-preview :override #'consult-register-window)

  ;; Use Consult to select xref locations with preview
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)

  ;; Configure other variables and modes in the :config section,
  ;; after lazily loading the package.
  :config
  (setq consult-preview-key '(:debounce 0.2 any))

  ;; Optionally configure the narrowing key.
  ;; Both < and C-+ work reasonably well.
  (setq consult-narrow-key "<") ;; (kbd "C-+")

  ;; Make consult-grep (and rgrep/lgrep) skip build directories.
  (with-eval-after-load 'grep
    (add-to-list 'grep-find-ignored-directories "build"))

  ;; Optionally make narrowing help available in the minibuffer.
  ;; You may want to use `embark-prefix-help-command' or which-key instead.
  ;; (define-key consult-narrow-map (vconcat consult-narrow-key "?") #'consult-narrow-help)

  ;; By default `consult-project-function' uses `project-root' from project.el.
  ;; Optionally configure a different project root function.
  ;; There are multiple reasonable alternatives to chose from.
  ;;; 1. project.el (the default)
  ;; (setq consult-project-function #'consult--default-project--function)
  ;;; 2. projectile.el (projectile-project-root)
  ;; (autoload 'projectile-project-root "projectile")
  ;; (setq consult-project-function (lambda (_) (projectile-project-root)))
  ;;; 3. vc.el (vc-root-dir)
  ;; (setq consult-project-function (lambda (_) (vc-root-dir)))
  ;;; 4. locate-dominating-file
  ;; (setq consult-project-function (lambda (_) (locate-dominating-file "." ".git")))
)


(use-package consult-flycheck
  ;; No :after: it would hold back the key binding until consult is loaded. The package
  ;; requires consult and flycheck itself, so :bind loading it on first use is enough.
  :bind ("M-g f" . consult-flycheck))              ;; orig. consult-flymake


(use-package consult-projectile
  :after (consult projectile))


(use-package consult-yasnippet
  :after (consult yasnippet))


;; -----------------------------------------------------------------------------
;; Embark
;; -----------------------------------------------------------------------------


(use-package embark

  :bind
  (("C-."   . embark-act)       ;; pick some comfortable binding
   ("C-;"   . embark-dwim)      ;; good alternative: M-.
   ("C-h B" . embark-bindings)) ;; alternative for `describe-bindings'

  :init

  ;; Optionally replace the key help with a completing-read interface
  (setq prefix-help-command #'embark-prefix-help-command)

  :config

  ;; Hide the mode line of the Embark live/completions buffers
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none)))))


(use-package embark-consult
  ;; Only need to install it, embark loads it after consult if found.
  :after (embark consult)
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))


(provide 'demacs-system)
;;; demacs-system.el ends here.
