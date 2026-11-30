;;; -*- lexical-binding: t -*-

(use-package display-line-numbers
  :straight (:type built-in)
  :hook
  (prog-mode . display-line-numbers-mode)
  (modus-themes-post-load . #'bg/setup-line-number-faces)
  :init
  (defun bg/setup-line-number-faces ()
    (set-face-attribute 'line-number nil
                        :family bg--monaspace-keyword-font :weight 'light)
    (set-face-attribute 'line-number-current-line nil
                        :family bg--monaspace-keyword-font :weight 'bold))
  :config
  (bg/setup-line-number-faces))


(use-package xref
  :straight (:type built-in)
  :custom
  (xref-search-program 'ripgrep))

(use-package apheleia
  :straight t
  :hook (prog-mode . apheleia-mode)
  ;; FIXME: Clj specific stuff should be moved out of here
  ;; :ensure-system-package cljstyle
  :config
  (setf (alist-get 'cljstyle apheleia-formatters)
        '("cljstyle" "pipe"))
  ;; NOTE: Need to install `isort` and `ruff` for this
  (add-to-list 'apheleia-mode-alist '(python-ts-mode . (isort ruff)))
  (add-to-list 'apheleia-mode-alist '(clojure-mode . cljstyle))
  (add-to-list 'apheleia-mode-alist '(clojurec-mode . cljstyle))
  (add-to-list 'apheleia-mode-alist '(clojurescript-mode . cljstyle))
  (apheleia-global-mode t))


(use-package magit
  :straight t
  :commands (magit-status)
  :custom
  (magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1)
  (magit-diff-refine-hunk t)
  (git-commit-fill-column 72)
  (magit-diff-refine-hunk t)
  (magit-section-highlight-hook nil)
  (magit-define-global-key-bindings nil)
  (magit-log-arguments '("--graph" "--decorate" "--color"))
  :config
  (dolist (face '(magit-hash magit-blame-hash))
    (set-face-attribute face nil :family bg--monaspace-keyword-font))
  (add-hook 'git-commit-setup-hook (lambda () (corfu-mode -1)))
  :bind
  ("C-x g" . magit-status))


(use-package magit-prime
  :straight (:type git :host github :repo "Azkae/magit-prime")
  :config
  (add-hook 'magit-pre-refresh-hook 'magit-prime-refresh-cache))


(use-package git-timemachine
  :after magit
  :straight (git-timemachine :type git
                             :host gitlab
                             :repo "pidu/git-timemachine"
                             :fork (:host github
                                          :repo "emacsmirror/git-timemachine"))
  :bind (:map prog-mode-map
              ("C-c g t" . git-timemachine)))


(use-package git-modes
  :straight t
  :mode (("\\.gitattributes\\'" . gitattributes-mode)
         ("\\.gitconfig\\'" . gitconfig-mode)
         ("\\.gitignore\\'" . gitignore-mode)))


(use-package diff-hl
  :straight t
  :after magit
  :hook
  (magit-post-refresh . #'diff-hl-magit-post-refresh)
  :custom
  (diff-hl-side 'left)
  (diff-hl-margin-symbols-alist '((insert . "│")
                                  (delete . "-")
                                  (change . "│")
                                  (unknown . "?")
                                  (ignored . "i")))
  :config
  (setq vc-git-diff-switches '("--histogram"))
  (global-diff-hl-mode))


;; NOTE: Load this after `ef-themes` because we depend on their colors
(use-package hl-todo
  :straight t
  :after (ef-themes)
  :init
  (global-hl-todo-mode 1)
  :config
  (ef-themes-with-colors
    (setq hl-todo-keyword-faces
          `(("DONE" . ,green)
            ("TODO" . ,red)
            ("HOLD" . ,yellow)
            ("OKAY" . ,green-warmer)
            ("NEXT" . ,blue)
            ("NOTE" . ,blue-warmer)
            ("DONT" . ,yellow-warmer)
            ("FAIL" . ,red-warmer)
            ("BUG" . ,red-warmer)
            ("FIXME" . ,red-warmer)
            ("XXX" . ,red-warmer)
            ("DEPRECATED" . ,yellow)
            ("HACK" . ,cyan)))))


(use-package rainbow-delimiters
  :straight t
  :hook ((prog-mode . rainbow-delimiters-mode)
         (emacs-lisp-mode . rainbow-delimiters-mode)))


(use-package jarchive
  :straight (jarchive :type git :host sourcehut :repo "dannyfreeman/jarchive")
  :hook (clojure-mode . jarchive-mode))


;; use eglot-mode as lsp client because it's a lot less intrusive
(use-package eglot
  :straight (:type built-in)
  :bind (:map eglot-mode-map
              ("C-c r" . eglot-rename))
  :hook
  (go-mode . eglot-ensure)
  :config
  (jarchive-mode 1)
  (add-to-list 'eglot-server-programs
               `((python-mode python-ts-mode)
                 "basedpyright-langserver" "--stdio"))
  :custom
  (eglot-autoshutdown t)
  (eglot-extend-to-xref nil)
  (eglot-confirm-server-initiated-edits nil)
  (eglot-sync-connect nil)
  ;; don't need these features as they are provided from elsewhere
  (eglot-ignored-server-capabilities '(:hoverProvider
                                       :documentOnTypeFormattingProvider
                                       :executeCommandProvider))
  (eglot-connect-timeout 120)
  :custom-face
  (eglot-inlay-hint-face  ((t (:inherit shadow :weight semi-light :height 0.8)))))


;; NOTE: This is for making LSP faster.
;; `cargo install emacs-lsp-booster`
(use-package eglot-booster
  :disabled t
  :straight (eglot-booster :type git
                           :host github
                           :repo "jdtsmith/eglot-booster"
                           :branch "main")
  :after eglot
  :config (eglot-booster-mode))


(use-package markdown-mode
  :straight t
  :blackout "μ "
  :ensure-system-package (multimarkdown)
  :commands (markdown-mode gfm-mode)
  :mode (("README\\.md\\'" . gfm-mode)
         ("\\.md\\'" . markdown-mode)
         ("\\.markdown\\'" . markdown-mode))
  :init (setq markdown-command "multimarkdown")
  :custom
  (markdown-fontify-code-block-natively t)
  (markdown-header-scaling t)
  (markdown-header-scaling-values '(1.4 1.3 1.2 1.1 1.0 0.9))
  :config
  (markdown-update-header-faces t markdown-header-scaling-values)
  ;; Krypton
  (dolist (face '(markdown-language-keyword-face
                  markdown-metadata-key-face
                  markdown-markup-face
                  markdown-list-face))
    (set-face-attribute face nil :family bg--monaspace-keyword-font :weight 'light))
  ;; Argon
  (dolist (face '(markdown-header-face
                  markdown-header-face-1
                  markdown-header-face-2
                  markdown-header-face-3
                  markdown-header-face-4
                  markdown-header-face-5
                  markdown-header-face-6
                  markdown-header-rule-face
                  markdown-header-delimiter-face
                  markdown-blockquote-face
                  markdown-comment-face
                  markdown-footnote-text-face
                  markdown-footnote-marker-face
                  markdown-italic-face))
    (set-face-attribute face nil :family bg--monaspace-comment-font))
  ;; Xenon
  (dolist (face '(markdown-link-face
                  markdown-url-face
                  markdown-plain-url-face
                  markdown-math-face
                  markdown-metadata-value-face
                  markdown-reference-face))
    (set-face-attribute face nil :family bg--monaspace-string-font))
  ;; Code block background from active ef-theme palette, re-applied on theme change.
  (defun bg/setup-markdown-code-face ()
    (set-face-attribute 'markdown-code-face nil
                        :background (ef-themes-get-color-value 'bg-dim)
                        :extend t))
  (bg/setup-markdown-code-face)
  (add-hook 'modus-themes-post-load-hook #'bg/setup-markdown-code-face))


(use-package yaml-mode :straight t)

(use-package yaml-ts-mode
  :straight (:type built-in)
  :blackout "☰"
  :mode ("\\.ya?ml\\'" . yaml-ts-mode))


(use-package flycheck
  :straight t
  :config
  (setq-default flycheck-indication-mode 'left-fringe)
  (setq-default flycheck-highlighting-mode 'columns)
  :hook
  ;; limiting its use because for other langs we have lsp
  ((emacs-lisp-mode . flycheck-mode)
   (flycheck-mode . flycheck-set-indication-mode)))


(defcustom bg--project-root-markers
  '("project.clj" "shadow-cljs.edn" ".git"
    "Cargo.toml" "compile_commands.json" "compile_flags.txt"
    "deps.edn" "pyproject.toml")
  "Files or directories that indicate the root of a project."
  :type '(repeat string)
  :group 'project)


(defun bg/project-root-p (path)
  "Check if the current PATH has any of the project root markers."
  (catch 'found
    (dolist (marker bg--project-root-markers)
      (when (file-exists-p (concat path marker))
        (throw 'found marker)))))


(defun bg/project-find-root (path)
  "Search up the PATH for `bg--project-root-markers'."
  (when-let* ((root (locate-dominating-file path #'bg/project-root-p)))
    (cons 'transient (expand-file-name root))))


(use-package project
  :straight (:type built-in)
  :demand t
  :commands (project-root project-current)
  :bind (:map project-prefix-map ("m" . magit-project-status))
  :config
  (setq project-find-functions (nconc project-find-functions (list #'bg/project-find-root)))
  (add-to-list 'project-switch-commands '(magit-project-status "Magit") t))


(use-package rg
  :straight t
  :commands (rg-menu rg-dwim)
  :ensure-system-package (rg . ripgrep)
  :bind (("C-c s" . rg-menu)
         ("C-c d" . rg-dwim))
  :config
  (rg-enable-default-bindings))


(use-package python
  :straight (:type built-in)
  :mode ("\\.py\\'" . python-ts-mode)
  :blackout "Π"
  :config
  (blackout 'python-ts-mode "Π"))


(use-package pet
  :disabled t
  :straight t
  :commands (pet-mode)
  :init
  (add-hook 'python-base-mode-hook 'pet-mode -10)
  (add-hook 'python-mode-hook
            (lambda ()
              (setq-local python-shell-interpreter (pet-executable-find "python")
                          python-shell-virtualenv-root (pet-virtualenv-root))
              (pet-eglot-setup)
              (pet-flycheck-setup))))


(use-package combobulate
  :straight t
  :disabled t
  :custom
  (combobulate-key-prefix "C-c o")
  :hook (python-ts-mode . combobulate-mode))


(use-package paredit
  :straight t
  :blackout t
  :bind
  (:map paredit-mode-map
        ("M-(" . paredit-wrap-round)
        ("M-{" . paredit-wrap-curly)
        ("{" . paredit-open-curly)
        ("M-[" . paredit-wrap-square)
        ("M-]" . paredit-close-square-and-newline)
        ("C-(" . paredit-forward-slurp-sexp)
        ("C-{" . paredit-forward-barf-sexp)
        ("C-)" . paredit-backward-slurp-sexp)
        ("C-}" . paredit-backward-barf-sexp)
        ("RET" . nil)
        ("M-;" . nil)
        ("M-j" . paredit-newline))
  :hook ((clojure-mode . enable-paredit-mode)
         (clojurescript-mode . enable-paredit-mode)
         (clojurec-mode . enable-paredit-mode)
         (cider-repl-mode . enable-paredit-mode)
         (emacs-lisp-mode . enable-paredit-mode)
         (eval-expression-minibuffer-setup . enable-paredit-mode)
         (lisp-interaction-mode . enable-paredit-mode))
  :config
  (show-paren-mode t))


(use-package parinfer-rust-mode
  :disabled t
  :hook ((emacs-lisp-mode . parinfer-rust-mode)
         (lisp-interaction-mode . parinfer-rust-mode)
         (eval-expression-minibuffer-setup . parinfer-rust-mode))
  :custom
  (parinfer-rust-library "~/.emacs.d/.local/var/parinfer-rust/libparinfer_rust.dylib"))


(use-package sql-indent
  :straight t
  :mode ("\\.sql\\'" . sqlind-minor-mode))


(use-package csv-mode
  :straight t
  :blackout "CSV"
  :mode ("\\.csv\\'" . csv-mode)
  :custom (csv-align-max-width 115))


(use-package tempel
  :straight t
  :custom
  (tempel-trigger-prefix "<")
  (tempel-path (expand-file-name "tempel-templates.el" bg--conf-dir))
  :bind (("M-+" . tempel-complete) ;; Alternative tempel-expand
         ("M-*" . tempel-insert))
  :init
  ;; Setup completion at point
  (defun tempel-setup-capf ()
    (setq-local completion-at-point-functions
                (cons #'tempel-expand
                      completion-at-point-functions)))
  :hook
  (prog-mode . tempel-setup-capf)
  (text-mode . tempel-setup-capf))


(use-package jsonian
  :disabled t
  :straight (jsonian :type git
                     :host github
                     :repo "iwahbe/jsonian"
                     :branch "main")
  :mode ("\\.json\\'" . jsonian-mode))


(use-package json-ts-mode
  :blackout "⦃"
  :straight (:type built-in)
  :mode ("\\.json\\'" . json-ts-mode))


(use-package zig-ts-mode
  :straight (zig-ts-mode
             :type git
             :host codeberg
             :repo "meow_king/zig-ts-mode")
  :blackout "𝒵"
  :mode ("\\.zig\\'" . zig-ts-mode))


(use-package astro-ts-mode
  :blackout "Astro"
  :straight t
  :mode ("\\.astro\\'" . astro-ts-mode))


(use-package tla-ts-mode
  :straight nil
  :load-path "conf"
  :mode "\\.tla\\'")


(use-package tla-tools
  :straight nil
  :load-path "conf"
  :hook (tla-ts-mode . tla-tools-mode)
  :commands (tla-cfg-mode tla-tools-menu tla-tools-config-spec)
  :init
  (defun bg/tla-cfg-file-p ()
    "Return non-nil in a TLC config: a .cfg file that belongs to a .tla file.
See `tla-tools-config-spec'; tla-tools loads only next to .tla files."
    (and buffer-file-name
         (string-suffix-p ".cfg" buffer-file-name)
         (directory-files (file-name-directory buffer-file-name) nil "\\.tla\\'" t 1)
         (tla-tools-config-spec buffer-file-name)))
  (add-to-list 'magic-mode-alist '(bg/tla-cfg-file-p . tla-cfg-mode))
  ;; Show the TLA+ tool output and TLC trace buffers as popper popups.
  (with-eval-after-load 'popper
    (dolist (mode '(tla-tools-output-mode tla-tools-trace-mode))
      (add-to-list 'popper-reference-buffers mode t))
    (when (bound-and-true-p popper-mode)
      (popper--set-reference-vars))))


(use-package quint-ts-mode
  :straight (:host github :repo "ghoseb/quint-ts-mode")
  :mode "\\.qnt\\'"
  :hook (quint-ts-mode . bg/quint-eglot)
  :init
  (defun bg/quint-eglot ()
    "Start Eglot in a Quint buffer, with hover and diagnostics in Flycheck.
Completion merges the server's candidates with the tree-sitter ones."
    (require 'eglot)
    (setq-local eglot-ignored-server-capabilities
                (remq :hoverProvider (default-value 'eglot-ignored-server-capabilities)))
    (add-hook 'eglot-managed-mode-hook #'bg/quint-eglot-managed nil t)
    (eglot-ensure))
  (defun bg/quint-eglot-managed ()
    "Set up Flycheck and completion when Eglot starts or stops managing."
    (let ((managed (eglot-managed-p)))
      (flycheck-eglot-mode (if managed 1 -1))
      (when managed
        (setq-local completion-at-point-functions
                    (cons (cape-capf-super #'eglot-completion-at-point
                                           #'quint-ts-mode-completion-at-point)
                          (seq-remove (lambda (f)
                                        (memq f '(eglot-completion-at-point
                                                  quint-ts-mode-completion-at-point)))
                                      completion-at-point-functions)))))))


;; Part of the quint-ts-mode package.
(use-package quint-tools
  :straight nil
  :hook (quint-ts-mode . quint-tools-mode)
  :custom
  (quint-tools-apalache-directory "/tmp/")
  (quint-tools-pretty-print-json t)
  :init
  ;; quint prints plain output through a pipe; keep it out of ghostel.
  (with-eval-after-load 'ghostel-compile
    (add-to-list 'ghostel-compile-global-mode-excluded-modes 'quint-tools-compilation-mode))
  ;; Show the quint output buffers as popper popups.
  (with-eval-after-load 'popper
    (dolist (mode '(quint-tools-compilation-mode quint-tools-repl-mode))
      (add-to-list 'popper-reference-buffers mode t))
    (when (bound-and-true-p popper-mode)
      (popper--set-reference-vars))))


(use-package dockerfile-ts-mode
  :straight (:type built-in)
  :hook (dockerfile-ts-mode . bg/dockerfile-ts-mode-embed-bash)
  :init
  ;; dockerfile-ts-mode leaves the shell code in RUN, CMD, ENTRYPOINT etc. as
  ;; plain text.  Parse each shell command with the bash grammar and add
  ;; bash-ts-mode's font-lock rules (`sh-mode--treesit-settings').
  (defun bg/dockerfile-ts-mode-embed-bash ()
    "Highlight the shell commands in a Dockerfile with the bash grammar."
    (when (treesit-ready-p 'bash t)
      (require 'sh-script)
      (setq-local treesit-range-settings
                  (append treesit-range-settings
                          (treesit-range-rules
                           :embed 'bash :host 'dockerfile :local t
                           '((shell_command) @cap))))
      (setq-local treesit-font-lock-settings
                  (append treesit-font-lock-settings sh-mode--treesit-settings))
      ;; Merge level by level with bash-ts-mode's feature list.
      (setq-local treesit-font-lock-feature-list
                  (cl-mapcar (lambda (docker bash) (seq-uniq (append docker bash)))
                             treesit-font-lock-feature-list
                             '((comment function)
                               (command declaration-command keyword string)
                               (builtin-variable constant heredoc number
                                                 string-interpolation variable)
                               (bracket delimiter misc-punctuation operator))))
      (treesit-font-lock-recompute-features))))


(use-package deadgrep
  :straight (deadgrep :type git
                      :host github
                      :repo "Wilfred/deadgrep")
  :bind ("<f5>" . deadgrep))


(use-package jinx
  :hook (emacs-startup . global-jinx-mode)
  :bind (("M-$" . jinx-correct)
         ("C-M-$" . jinx-languages)))


(use-package elisp-slime-nav
  :straight t
  :hook (emacs-lisp-mode . turn-on-elisp-slime-nav-mode))


(use-package devdocs
  :straight t
  :commands (devdocs-install devdocs-peruse devdocs-lookup))


(use-package consult-eglot
  :after (eglot)
  :commands (consult-eglot-symbols))


(use-package go-mode
  :after (eglot)
  :mode "\\.go\\'"
  :config
  (setq-default eglot-workspace-configuration
                '((:gopls . ((gofumpt . t))))))


(use-package rust-ts-mode
  :mode "\\.rs\\'")


(use-package transpose-frame
  :straight t
  :commands (transpose-frame flip-frame flop-frame rotate-frame rotate-frame-clockwise rotate-frame-anti-clockwise))


;; Major mode for OCaml programming
(use-package tuareg
  :straight t
  :mode (("\\.ocamlinit\\'" . tuareg-mode)
         ("\\.ml\\'" . tuareg-mode)))

;; Major mode for editing Dune project files
(use-package dune
  :straight t)

;; Merlin provides advanced IDE features
(use-package merlin
  :straight t
  :hook
  (tuareg-mode . merlin-mode)
  :config
  (setq merlin-error-after-save nil))

(use-package merlin-eldoc
  :straight t
  :hook (tuareg-mode . merlin-eldoc-setup))

;; This uses Merlin internally
(use-package flycheck-ocaml
  :straight t
  :hook
  (tuareg-mode . flycheck-ocaml-setup))


(use-package utop
  :straight t
  :hook (tuareg-mode . utop-minor-mode)
  :config
  (setq utop-command "opam exec -- dune utop . -- -emacs"))


(use-package gptel
  :straight t
  :init
  ;; Instruct `auth-source` to look into ~/.emacs.d/ for secrets
  (with-eval-after-load 'auth-source
    (add-to-list 'auth-sources (expand-file-name "var/.authinfo" bg--local-dir)))
  (defun bg/get-api-key (hostname)
    "Return a function that retrieves the API key for the given HOSTNAME."
    (lambda ()
      (let ((secret (plist-get (car (auth-source-search :host hostname :user "apikey")) :secret)))
        (when secret
          (funcall secret)))))
  :config
  (add-hook 'gptel-post-response-functions 'gptel-end-of-response)
  (setq gptel-model 'z-ai/glm-5.3-flash
        gptel-backend
        (gptel-make-openai "OpenRouter"
          :host "openrouter.ai"
          :endpoint "/api/v1/chat/completions"
          :stream t
          :key (bg/get-api-key "openrouter.ai")
          :models '(z-ai/glm-5.3-flash
                    moonshotai/kimi-k3
                    minimax/minimax-m3.1-flash))))


;; Tools from gptel-agent, without its agent mode/presets (gptel-agent.el).
;; Loading this only registers tools; the `coding' preset selects a curated
;; set. Edit, Write, Bash and Eval ask for confirmation before running.
(use-package gptel-agent-tools
  :straight (gptel-agent :type git :host github :repo "karthink/gptel-agent")
  :after gptel
  :demand t                             ; load as soon as gptel does
  :config
  (gptel-make-preset 'coding
                     :description "Read/edit/write files, search, run Bash and Elisp"
                     :tools '("Read" "Edit" "Write" "Bash" "Eval" "Grep" "Glob")))


(use-package flycheck-overlay
  :straight (flycheck-overlay
             :type git
             :host github
             :repo "konrad1977/flycheck-overlay"))


(use-package hl-column-mode
  :straight (hl-column-mode
             :type git
             :host codeberg
             :repo "akib/emacs-hl-column")
  :after ef-themes
  :custom-face
  (hl-column ((t (:background ,(ef-themes-get-color-value 'bg-alt)))))
  :commands (global-hl-column-mode))


(use-package treesit-fold
  :straight (treesit-fold :type git :host github :repo "emacs-tree-sitter/treesit-fold")
  :bind-keymap ("C-c f" . bg--treesit-fold-keymap)
  :commands treesit-fold-mode
  :hook
  (zig-ts-mode . treesit-fold-line-comment-mode)
  :init
  (defvar-keymap bg--treesit-fold-keymap
    :doc "Prefix map for Treesit Fold Mode"
    "c" `("Close fold" . ,#'treesit-fold-close)
    "o" `("Open fold". ,#'treesit-fold-open)
    "O" `("Open fold recursive" . ,#'treesit-fold-open-recursively)
    "M-c" `("Close all folds" . ,#'treesit-fold-close-all)
    "M-o" `("Open all folds" . ,#'treesit-fold-open-all))
  ;; Load on the first tree-sitter buffer, then enable folding and indicators
  ;; in every supported tree-sitter buffer, including that one.  Enabling
  ;; after `require' returns, rather than in :config, lets packages that
  ;; register fold rules on load (`tla-ts-mode') add them first.
  (defun bg/treesit-fold--load-on-demand ()
    "Load treesit-fold once a buffer with a tree-sitter parser appears."
    (when (treesit-parser-list)
      (remove-hook 'after-change-major-mode-hook #'bg/treesit-fold--load-on-demand)
      (require 'treesit-fold)
      (global-treesit-fold-indicators-mode 1)))
  (add-hook 'after-change-major-mode-hook #'bg/treesit-fold--load-on-demand)
  :config
  ;; At the first character of a buffer, tree-sitter finds no node smaller
  ;; than the whole file, so a fold starting there (a header comment)
  ;; could not be toggled, from the fringe either.  Look one character
  ;; further.
  (define-advice treesit-fold--foldable-node-at-pos
      (:around (fn &optional pos) bg/first-char)
    (let ((pos (or pos (point))))
      (or (funcall fn pos)
          (and (= pos (point-min)) (< pos (point-max))
               (funcall fn (1+ pos))))))

  ;; treesit-fold only ships rules for `zig-mode', written for the old
  ;; grammar's node names; these match tree-sitter-grammars/tree-sitter-zig.
  (defun bg/treesit-fold-range-zig-braces (node offset)
    "Fold NODE from its opening brace, with OFFSET."
    (treesit-fold-range-markers node offset "{"))
  (setf (alist-get 'zig-ts-mode treesit-fold-range-alist)
        '((block                        . treesit-fold-range-seq)
          (initializer_list             . treesit-fold-range-seq)
          (struct_declaration           . bg/treesit-fold-range-zig-braces)
          (enum_declaration             . bg/treesit-fold-range-zig-braces)
          (union_declaration            . bg/treesit-fold-range-zig-braces)
          (opaque_declaration           . bg/treesit-fold-range-zig-braces)
          (error_set_declaration        . bg/treesit-fold-range-zig-braces)
          (switch_expression            . bg/treesit-fold-range-zig-braces)
          (anonymous_struct_initializer . bg/treesit-fold-range-zig-braces)
          (comment                      . treesit-fold-range-c-like-comment)))

  ;; treesit-fold has no Dockerfile rules.  Fold multi-line instructions (line
  ;; continuations, heredocs, JSON arrays) after their first line, and runs
  ;; of `#' comments.
  (defun bg/treesit-fold-range-after-first-line (node offset)
    "Fold NODE from the end of its first line, with OFFSET."
    (treesit-fold--cons-add
     (cons (treesit-fold--eol (treesit-node-start node)) (treesit-node-end node))
     offset))
  (defun bg/treesit-fold-range-hash-comment (node offset)
    "Fold the run of `#' line comments at NODE, with OFFSET."
    (treesit-fold-range-line-comment node offset "#"))
  (setf (alist-get 'dockerfile-ts-mode treesit-fold-range-alist)
        (cons '(comment . bg/treesit-fold-range-hash-comment)
              (mapcar (lambda (type) (cons type #'bg/treesit-fold-range-after-first-line))
                      '( add_instruction arg_instruction cmd_instruction copy_instruction
                         cross_build_instruction entrypoint_instruction env_instruction
                         expose_instruction from_instruction healthcheck_instruction
                         label_instruction maintainer_instruction onbuild_instruction
                         run_instruction shell_instruction stopsignal_instruction
                         user_instruction volume_instruction workdir_instruction))))

  ;; treesit-fold's YAML `block_sequence_item' rule assumes every item holds a
  ;; `key: value' pair; plain items (`- foo') make it call `treesit-node-end'
  ;; on nil and error.  Same fold range, but nil (not foldable) without one.
  (defun bg/treesit-fold-range-yaml-sequence-item (node offset)
    "Fold YAML sequence item NODE after its first key or value, with OFFSET."
    (let* ((field-node (lambda (field)
                         (treesit-search-subtree
                          node (lambda (n) (equal field (treesit-node-field-name n))))))
           (key (funcall field-node "key"))
           (value (funcall field-node "value"))
           (anchor (if (and value (not (equal "block_node" (treesit-node-type value))))
                       value
                     key)))
      (when anchor
        (treesit-fold--cons-add
         (cons (treesit-node-end anchor) (treesit-node-end node)) offset))))
  ;; Copy the rule list: treesit-fold shares one quoted list between modes.
  (let ((rules (copy-alist (alist-get 'yaml-ts-mode treesit-fold-range-alist))))
    (setf (alist-get 'block_sequence_item rules)
          #'bg/treesit-fold-range-yaml-sequence-item)
    (setf (alist-get 'yaml-ts-mode treesit-fold-range-alist) rules))

  ;; treesit-fold asks for `treesit-buffer-root-node' without a language,
  ;; which returns the *first* parser.  Modes with embedded parsers (e.g.
  ;; zig-ts-mode's Markdown doc comments) put those first, so fold queries
  ;; get compiled against the wrong grammar.  Use the primary parser.
  (defun bg/treesit-fold--use-primary-parser (fn &rest args)
    "Call FN with language-less root-node lookups using the primary parser."
    (if (not treesit-primary-parser)
        (apply fn args)
      (let ((root-node (symbol-function 'treesit-buffer-root-node)))
        (cl-letf (((symbol-function 'treesit-buffer-root-node)
                   (lambda (&optional language tag)
                     (if language
                         (funcall root-node language tag)
                       (treesit-parser-root-node treesit-primary-parser)))))
          (apply fn args)))))
  (dolist (fn '(treesit-fold-close-all
                treesit-fold--foldable-node-at-pos
                treesit-fold-indicators-refresh))
    (advice-add fn :around #'bg/treesit-fold--use-primary-parser))

  ;; Rules are looked up by exact `major-mode', so derived modes such as
  ;; `mhtml-ts-mode' (from `html-ts-mode') get none.  Give a mode without
  ;; rules those of its nearest parent that has some.
  (defun bg/treesit-fold--inherit-rules (&optional mode)
    "Register the fold rules of MODE's nearest ruled parent for MODE.
MODE defaults to `major-mode'."
    (let ((mode (or mode major-mode)))
      (unless (assq mode treesit-fold-range-alist)
        (when-let* ((parent (seq-find (lambda (m) (assq m treesit-fold-range-alist))
                                      (cdr (derived-mode-all-parents mode)))))
          (push (cons mode (alist-get parent treesit-fold-range-alist))
                treesit-fold-range-alist)))))
  (advice-add 'treesit-fold-usable-mode-p :before #'bg/treesit-fold--inherit-rules))


(use-package emmet-mode
  :straight t
  :commands (emmet-mode)
  :hook
  ((sgml-mode . emmet-mode)
   (css-mode . emmet-mode)))


(use-package symbol-overlay
  :straight t
  :hook
  ((prog-mode text-mode) . symbol-overlay-mode)
  :custom-face
  (symbol-overlay-face-1 ((t ( :foreground ,(ef-themes-get-color-value 'bg-main)
                               :background ,(ef-themes-get-color-value 'blue)))))
  (symbol-overlay-face-2 ((t ( :foreground ,(ef-themes-get-color-value 'bg-main)
                               :background ,(ef-themes-get-color-value 'magenta)))))
  (symbol-overlay-face-3 ((t ( :foreground ,(ef-themes-get-color-value 'bg-main)
                               :background ,(ef-themes-get-color-value 'yellow)))))
  (symbol-overlay-face-4 ((t ( :foreground ,(ef-themes-get-color-value 'bg-main)
                               :background ,(ef-themes-get-color-value 'magenta-cooler)))))
  (symbol-overlay-face-5 ((t ( :foreground ,(ef-themes-get-color-value 'bg-main)
                               :background ,(ef-themes-get-color-value 'red)))))
  (symbol-overlay-face-6 ((t ( :foreground ,(ef-themes-get-color-value 'bg-main)
                               :background ,(ef-themes-get-color-value 'red-faint)))))
  (symbol-overlay-face-7 ((t ( :foreground ,(ef-themes-get-color-value 'bg-main)
                               :background ,(ef-themes-get-color-value 'green)))))
  (symbol-overlay-face-8 ((t ( :foreground ,(ef-themes-get-color-value 'bg-main)
                               :background ,(ef-themes-get-color-value 'cyan)))))
  (symbol-overlay-default-face ((t (:underline
                                    ( :style dots
                                      :position 1
                                      :color ,(ef-themes-get-color-value 'green-cooler))
                                    :background unspecified
                                    :inherit unspecified)))))


(use-package symbol-overlay-mc
  :straight t)


(use-package casual-symbol-overlay
  :straight t
  :after (symbol-overlay)
  :commands (casual-symbol-overlay-tmenu)
  :bind
  ("C-o" . casual-symbol-overlay-tmenu)
  :config
  (symbol-overlay-mc-insert-into-casual-tmenu))


(use-package blamer
  :straight (:host github :repo "artawower/blamer.el")
  :bind (("s-i" . blamer-show-posframe-commit-info))
  :custom
  (blamer-idle-time 0.5)
  (blamer-min-offset 10)
  (blamer-author-formatter "  ✎ %s ")
  (blamer-datetime-formatter "[%s]")
  (blamer-commit-formatter " ● %s")
  (blamer-type 'visual)
  (blamer-view 'overlay-right)
  (blamer-max-commit-message-length 70)
  :custom-face
  (blamer-face ((t :foreground ,(ef-themes-get-color-value 'fg-changed)
                   :background unspecified
                   :height 200
                   :italic t)))
  :commands (blamer-mode))


(use-package typst-ts-mode
  :straight '(:type git :host codeberg :repo "meow_king/typst-ts-mode")
  :mode ("\\.typ\\'" . typst-ts-mode)
  :config
  (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs
                 `((typst-ts-mode)
                   "tinymist" "lsp" "--font-path" "/Users/bg/Library/Fonts/"))))


(use-package jj-mode
  :commands (jj-log)
  :straight (:host github :repo "bolivier/jj-mode.el")
  :bind
  ("C-x j" . jj-log))
