;;; core.el  -*- lexical-binding: t; -*-

(use-package emacs
  :hook
  (before-save . delete-trailing-whitespace)
  :custom
  ;; Editing. `:custom' sets the default value, which matters for
  ;; buffer-local variables like `tab-width' and `indent-tabs-mode'.
  (indent-tabs-mode nil)
  (tab-width 4)
  (tab-always-indent 'complete)
  (fill-column 115)
  (sentence-end-double-space nil)
  (require-final-newline t)
  (bidi-paragraph-direction 'left-to-right)

  ;; Files
  (make-backup-files nil)
  (global-auto-revert-non-file-buffers t)

  ;; UI
  (cursor-type '(box . 2))
  (cursor-in-non-selected-windows nil)
  (truncate-string-ellipsis "…")
  (ring-bell-function #'ignore)
  (echo-keystrokes 1e-6)
  (use-dialog-box nil)
  (use-file-dialog nil)
  (custom-safe-themes t)

  ;; Scrolling (`ultra-scroll' sets `scroll-conservatively' and `scroll-margin')
  (scroll-preserve-screen-position 1)
  (mouse-wheel-scroll-amount '(1 ((shift) . 5)))
  (mouse-wheel-follow-mouse t)

  ;; Minibuffer and completion
  (use-short-answers t)
  (completion-cycle-threshold 3)
  (history-delete-duplicates t)
  ;; Do not allow the cursor in the minibuffer prompt
  (minibuffer-prompt-properties '(read-only t cursor-intangible t face minibuffer-prompt))

  ;; Quitting
  (confirm-kill-emacs #'yes-or-no-p)
  (confirm-kill-processes nil)
  :init
  (defun prot/keyboard-quit-dwim ()
    "Do-What-I-Mean behaviour for a general `keyboard-quit'.

    The generic `keyboard-quit' does not do the expected thing when
    the minibuffer is open.  Whereas we want it to close the
    minibuffer, even without explicitly focusing it.

    The DWIM behaviour of this command is as follows:

      - When the region is active, disable it.
      - When a minibuffer is open, but not focused, close the minibuffer.
      - When the Completions buffer is selected, close it.
      - In every other case use the regular `keyboard-quit'."
    (interactive)
    (cond
     ((region-active-p)
      (keyboard-quit))
     ((derived-mode-p 'completion-list-mode)
      (delete-completion-window))
     ((> (minibuffer-depth) 0)
      (abort-recursive-edit))
     (t
      (keyboard-quit))))
  :config
  (add-hook 'minibuffer-setup-hook #'cursor-intangible-mode)

  (delete-selection-mode 1)
  (column-number-mode 1)
  (size-indication-mode 1)
  (global-auto-revert-mode 1)
  (blink-cursor-mode -1)

  (prefer-coding-system 'utf-8)
  (set-default-coding-systems 'utf-8)
  (set-terminal-coding-system 'utf-8)
  (set-keyboard-coding-system 'utf-8)
  (set-language-environment "UTF-8")

  ;; Start *scratch* in ~ (Emacs.app launched from Finder starts in /).
  (setq default-directory "~/")
  :bind
  ("<pinch>" . ignore)
  ("<C-wheel-up>" . ignore)
  ("<C-wheel-down>" . ignore)
  ("C-g" . prot/keyboard-quit-dwim)
  ("C-c q" . bury-buffer)
  ("<escape>" . keyboard-escape-quit))


;; Keep .emacs.d clean
(use-package no-littering
  :straight t
  :demand t
  :init
  (setq no-littering-etc-directory (expand-file-name "config/"  bg--save-dir)
        no-littering-var-directory (expand-file-name "data/" bg--save-dir))
  :config
  (eval-after-load "recentf"
    '(progn
       (add-to-list 'recentf-exclude no-littering-var-directory)
       (add-to-list 'recentf-exclude no-littering-etc-directory)))
  (setq auto-save-file-name-transforms
        `((".*" ,(no-littering-expand-var-file-name "auto-save/") t)))
  (setq custom-file (no-littering-expand-etc-file-name "custom.el")))


(use-package prescient
  :straight t
  :demand t
  :custom
  (prescient-filter-method '(literal initialism prefix regexp fuzzy))
  (prescient-history-length 1000)
  (prescient-use-char-folding t)
  (prescient-use-case-folding 'smart)
  (prescient-sort-full-matches-first t)
  (prescient-sort-length-enable t)
  (prescient-save-file
   (expand-file-name "prescient-save.el"
                     no-littering-var-directory))
  :config
  (prescient-persist-mode +1))


(use-package nerd-icons
  :straight t
  :demand t
  :custom
  (nerd-icons-font-family bg--nerd-font))


(use-package nerd-icons-completion
  :straight t
  :after (marginalia)
  :demand t
  :config
  (nerd-icons-completion-mode)
  :hook
  (marginalia-mode . nerd-icons-completion-marginalia-setup))


(use-package nerd-icons-corfu
  :straight t)


(use-package vertico
  :straight '(vertico :files (:defaults "extensions/*")
                      :includes (vertico-buffer
                                 vertico-directory
                                 vertico-flat
                                 vertico-grid
                                 vertico-indexed
                                 vertico-mouse
                                 vertico-quick
                                 vertico-repeat
                                 vertico-reverse))
  :bind (:map vertico-map
              ("M-." . vertico-repeat)
              ("C-n" . vertico-next)
              ("C-p" . vertico-previous)
              ("C-f" . vertico-exit)
              ("C-M-n" . vertico-next-group)
              ("C-M-p" . vertico-previous-group)
              ("C-<backspace>" . vertico-directory-delete-word))
  :hook
  (minibuffer-setup . vertico-repeat-save)
  :custom
  (vertico-cycle t)
  (vertico-count 10)
  (vertico-resize nil)
  (vertico-preselect 'first)
  (read-file-name-completion-ignore-case t)
  (read-buffer-completion-ignore-case t)
  (completion-ignore-case t)
  (minibuffer-prompt-properties
   '(read-only t
               cursor-intangible t
               face (:inherit minibuffer-prompt :weight bold :height 1.0)))
  (vertico-count-format
   `("%-6s " . ,(concat (nerd-icons-octicon "nf-oct-search")
                        " (%s/%s)")))
  :config
  (advice-add #'vertico--format-candidate :around
              (lambda (orig cand prefix suffix index start)
                (concat
                 (if (= vertico--index index)
                     (propertize "» " 'face '(:foreground "#80adf0" :weight bold))
                   "  ")
                 (funcall orig cand prefix suffix index start))))
  :init
  (vertico-mode)
  (add-hook 'rfn-eshadow-update-overlay-hook #'vertico-directory-tidy))


(use-package vertico-prescient
  :straight t
  :after vertico
  :config
  (vertico-prescient-mode 1))


(use-package marginalia
  :after vertico
  :straight t
  :bind (:map minibuffer-local-map
              ("M-A" . marginalia-cycle))
  :custom
  (marginalia-align-offset 2)
  :init
  (marginalia-mode))


(use-package ctrlf
  :straight t
  :bind (("C-s" . ctrlf-forward-default)
         ("C-M-s" . ctrlf-forward-alternate)
         ("C-r" . ctrlf-backward-default)
         ("C-M-r" . ctrlf-backward-alternate))
  :config (ctrlf-mode +1))


(use-package blackout
  :straight t
  :demand t
  :config
  (blackout 'auto-fill-mode)
  (blackout 'eldoc-mode)
  (blackout 'emacs-lisp-mode "EL"))


(use-package corfu
  :straight (corfu :repo "minad/corfu" :branch "main" :files (:defaults "extensions/*.el"))
  :config
  (defun corfu-complete-and-quit ()
    (interactive)
    (corfu-complete)
    (corfu-quit))
  (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter)
  :init
  (global-corfu-mode)
  (corfu-popupinfo-mode +1)
  :bind (:map corfu-map
              ("C-n" . corfu-next)
              ("TAB" . corfu-next)
              ([tab] . corfu-next)
              ("C-p" . corfu-previous)
              ("S-TAB" . corfu-previous)
              ([backtab] . corfu-previous)
              ("RET" . corfu-complete-and-quit)
              ("<return>" . corfu-complete-and-quit)
              ("C-g" . corfu-quit)
              ("C-q" . corfu-quick-insert)
              ("S-SPC" . corfu-insert-separator)
              ([remap completion-at-point] . corfu-complete)
              ("M-d" . corfu-popupinfo-toggle)
              ("M-p" . corfu-popupinfo-scroll-down)
              ("M-n" . corfu-popupinfo-scroll-up))
  :custom
  (corfu-cycle nil)
  (corfu-auto t)
  (corfu-count 9)
  (corfu-on-exact-match 'quit)
  (corfu-preselect-first t)
  (corfu-quit-at-boundary 'separator)
  (corfu-preview-current 'insert)
  (corfu-separator ?\s)
  (corfu-auto-delay 0.25)
  (corfu-min-width 20)
  (corfu-max-width 100)
  (corfu-auto-prefix 2)
  (corfu-quit-no-match t)
  (corfu-scroll-margin 10))


(use-package corfu-prescient
  :straight t
  :after (prescient corfu)
  :demand t
  :init
  (corfu-prescient-mode +1))


(use-package cape
  :demand t
  :init
  (add-to-list 'completion-at-point-functions #'cape-file))


(use-package orderless
  :straight t
  :after (vertico prescient)
  :demand t
  :custom
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides '((file (styles partial-completion basic))))
  (orderless-component-separator 'orderless-escapable-split-on-space))


(use-package which-key
  :straight t
  :hook (emacs-startup . which-key-mode)
  :custom
  (which-key-popup-type 'side-window))


(use-package treemacs
  :straight t
  :init
  (with-eval-after-load 'winum
    (define-key winum-keymap (kbd "M-0") #'treemacs-select-window))
  :config
  (progn
    (setq treemacs-collapse-dirs                   (if treemacs-python-executable 3 0)
          treemacs-deferred-git-apply-delay        0.5
          treemacs-directory-name-transformer      #'identity
          treemacs-display-in-side-window          t
          treemacs-eldoc-display                   'simple
          treemacs-file-event-delay                5000
          treemacs-file-extension-regex            treemacs-last-period-regex-value
          treemacs-file-follow-delay               0.2
          treemacs-file-name-transformer           #'identity
          treemacs-follow-after-init               t
          treemacs-expand-after-init               t
          treemacs-find-workspace-method           'find-for-file-or-pick-first
          treemacs-git-command-pipe                ""
          treemacs-goto-tag-strategy               'refetch-index
          treemacs-indentation                     1
          treemacs-indentation-string              " "
          treemacs-is-never-other-window           nil
          treemacs-max-git-entries                 5000
          treemacs-missing-project-action          'ask
          treemacs-move-forward-on-expand          nil
          treemacs-no-png-images                   nil
          treemacs-no-delete-other-windows         t
          treemacs-project-follow-cleanup          nil
          treemacs-persist-file                    (expand-file-name "treemacs-persist" no-littering-var-directory)
          treemacs-position                        'left
          treemacs-read-string-input               'from-child-frame
          treemacs-recenter-distance               0.1
          treemacs-recenter-after-file-follow      nil
          treemacs-recenter-after-tag-follow       nil
          treemacs-recenter-after-project-jump     'always
          treemacs-recenter-after-project-expand   'on-distance
          treemacs-show-cursor                     nil
          treemacs-show-hidden-files               t
          treemacs-silent-filewatch                nil
          treemacs-silent-refresh                  nil
          treemacs-sorting                         'alphabetic-asc
          treemacs-select-when-already-in-treemacs 'move-back
          treemacs-space-between-root-nodes        t
          treemacs-tag-follow-cleanup              t
          treemacs-tag-follow-delay                1.5
          treemacs-text-scale                      nil
          treemacs-user-mode-line-format           nil
          treemacs-user-header-line-format         nil
          treemacs-wide-toggle-width               60
          treemacs-width                           30
          treemacs-width-increment                 1
          treemacs-width-is-initially-locked       t
          treemacs-workspace-switch-cleanup        nil)

    ;; The default width and height of the icons is 22 pixels. If you are
    ;; using a Hi-DPI display, uncomment this to double the icon size.
    (treemacs-resize-icons 20)

    (treemacs-follow-mode t)
    (treemacs-filewatch-mode t)
    (treemacs-git-commit-diff-mode t)
    (treemacs-fringe-indicator-mode 'always)

    (pcase (cons (not (null (executable-find "git")))
                 (not (null treemacs-python-executable)))
      (`(t . t)
       (treemacs-git-mode 'deferred))
      (`(t . _)
       (treemacs-git-mode 'simple)))
    (treemacs-hide-gitignored-files-mode t))
  (treemacs-project-follow-mode 1)
  :bind
  (:map global-map
        ("s-t"       . treemacs-add-and-display-current-project)
        ("M-0"       . treemacs-select-window)
        ("C-x t 1"   . treemacs-delete-other-windows)
        ("C-x t t"   . treemacs)
        ("C-x t d"   . treemacs-select-directory)
        ("C-x t B"   . treemacs-bookmark)
        ("C-x t C-t" . treemacs-find-file)
        ("C-x t M-t" . treemacs-find-tag)))


(use-package treemacs-nerd-icons
  :straight t
  :demand t
  :after (treemacs nerd-icons)
  :config
  (treemacs-load-theme "nerd-icons"))


(use-package nerd-icons-dired
  :straight t
  :hook
  (dired-mode . nerd-icons-dired-mode))


(use-package treemacs-magit
  :straight t
  :hook treemacs
  :after (treemacs magit)
  :ensure t)

(use-package whitespace
  :disabled t
  :straight t
  :commands (whitespace-mode)
  :hook ((prog-mode . whitespace-mode)
         (text-mode . whitespace-mode)
         (before-save . whitespace-cleanup))
  :config
  (setq whitespace-line-column 115)
  (setq whitespace-style '(face tabs empty trailing lines-tail)))


(use-package multiple-cursors
  :straight t
  :bind
  (("C-M-s-. C-M-s-." . mc/edit-lines)
   ("C->" . mc/mark-next-like-this)     ;FIXME: conflicts with paredit
   ("C-<" . mc/mark-previous-like-this)
   ("C-c C-<" . mc/mark-all-like-this)))


(use-package super-save
  :straight t
  :init
  (super-save-mode 1)
  :config
  (setq super-save-auto-save-when-idle t)
  (setq auto-save-default nil))


(use-package saveplace
  :straight (:type built-in)
  :init
  (save-place-mode 1)
  :config
  (setq-default save-place t))


(use-package savehist
  :straight (:type built-in)
  :demand t
  :init
  (savehist-mode 1)
  :config
  (setq savehist-additional-variables
        '(search-ring regexp-search-ring kill-ring mark-ring)
        savehist-autosave-interval 60))


(use-package recentf
  :straight (:type built-in)
  :demand t
  :custom
  (recentf-max-saved-items 500)
  (recentf-max-menu-items 50)
  ;; Must be set before `recentf-mode' is enabled, else it cleans up
  ;; (stats every entry) at startup.
  (recentf-auto-cleanup 60)
  :config
  (add-to-list 'recentf-exclude bg--local-dir)
  (add-to-list 'recentf-exclude "/opt/homebrew/Cellar/")
  (recentf-mode 1))


(use-package uniquify
  :straight (:type built-in)
  :custom (uniquify-buffer-name-style 'forward))


(use-package helpful
  :straight t
  :bind
  ([remap describe-function] . helpful-callable)
  ([remap describe-command] . helpful-command)
  ([remap describe-variable] . helpful-variable)
  ([remap describe-key] . helpful-key))


(use-package undo-fu
  :straight t
  :bind (("M-z" . undo-fu-only-undo)
         ("M-Z" . undo-fu-only-redo))
  :init
  (global-unset-key (kbd "C-z")))


(use-package vundo
  :straight t
  :commands vundo
  :custom
  (vundo-glyph-alist vundo-unicode-symbols))


(use-package ace-window
  :straight t
  :bind
  ("M-o" . ace-window))


(use-package avy
  :straight t
  :bind
  ("M-g M-c" . avy-goto-char-timer)
  ("M-g M-g" . avy-goto-line)
  :config
  (setq avy-background t)
  (defun avy-action-helpful (pt)
    (save-excursion
      (goto-char pt)
      (helpful-at-point))
    (select-window
     (cdr (ring-ref avy-ring 0)))
    t)
  (setf (alist-get ?H avy-dispatch-alist) 'avy-action-helpful))


(use-package casual-avy
  :straight t
  :commands (casual-avy-tmenu)
  :bind
  ("M-g M-i" . casual-avy-tmenu))


(use-package outline-indent
  :straight t
  :disabled t
  :commands (outline-indent-minor-mode)
  :hook ((prog-mode . outline-indent-minor-mode))
  :bind-keymap ("C-c f" . bg--outline-indent-keymap)
  :init
  (defvar-keymap bg--outline-indent-keymap
    :doc "Prefix map for Outline Indent Mode"
    "c" `("Close fold" . ,#'outline-indent-close-fold)
    "o" `("Open fold". ,#'outline-indent-open-fold)
    "O" `("Open fold recursive" . ,#'outline-indent-open-fold-rec)
    "M-c" `("Close all folds" . ,#'outline-indent-close-folds)
    "M-o" `("Open all folds" . ,#'outline-indent-open-folds))
  :custom
  (outline-blank-line t)
  (outline-indent-ellipsis " ↘ "))


(use-package pulsar
  :straight t
  :defer 5
  :after (ef-themes)
  :init
  (pulsar-global-mode 1)
  :config
  (setq pulsar-pulse t)
  (setq pulsar-delay 0.05)
  (setq pulsar-iterations 13)
  (setq pulsar-face 'pulsar-green)
  (setq pulsar-highlight-face 'pulsar-green)
  :custom-face
  (pulsar-green ((t (:background ,(ef-themes-get-color-value 'green)))))
  (pulsar-red ((t (:background ,(ef-themes-get-color-value 'red)))))
  :bind
  ("C-x l" . #'pulsar-pulse-line-red)
  ("C-c h h" . #'pulsar-highlight-dwim)
  :hook
  ((next-error . #'pulsar-pulse-line)
   (minibuffer-setup . #'pulsar-pulse-line)))


(use-package expand-region
  :straight t
  :bind
  ("C-=" . #'er/expand-region))


(use-package consult
  :bind ;; C-c bindings in `mode-specific-map'
  ("C-c M-x" . consult-mode-command)
  ("C-x M-f" . consult-recent-file)
  ("C-c k" . consult-kmacro)
  ("C-c m" . consult-man)
  ("C-c i" . consult-info)
  ("C-c C-g" . consult-ripgrep)
  ([remap Info-search] . consult-info)
  ;; C-x bindings in `ctl-x-map'
  ("C-x M-:" . consult-complex-command)     ;; orig. repeat-complex-command
  ("C-x b" . consult-buffer)                ;; orig. switch-to-buffer
  ("C-x 4 b" . consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
  ("C-x 5 b" . consult-buffer-other-frame)  ;; orig. switch-to-buffer-other-frame
  ("C-x r b" . consult-bookmark)            ;; orig. bookmark-jump
  ;; Custom M-# bindings for fast register access
  ("M-#" . consult-register-load)
  ("M-'" . consult-register-store) ;; orig. abbrev-prefix-mark (unrelated)
  ("C-M-#" . consult-register)
  ;; Other custom bindings
  ("M-y" . consult-yank-pop)    ;; orig. yank-pop
  ;; M-g bindings in `goto-map'
  ("M-g g" . consult-goto-line) ;; orig. goto-line

  ;; In `project-prefix-map' directly: `disproject' rebinds `C-x p' itself.
  (:map project-prefix-map
        ("b" . consult-project-buffer)) ;; orig. project-switch-to-buffer

  ;; Minibuffer history
  (:map minibuffer-local-map
        ;; orig. next-matching-history-element
        ("C-r" . consult-history)
        ;; orig. previous-matching-history-element
        ("M-r" . consult-history))

  ;; Enable automatic preview at point in the *Completions* buffer. This is
  ;; relevant when you use the default completion UI.
  :hook (completion-list-mode . consult-preview-at-point-mode)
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

  :custom
  (consult-narrow-key "C-,")
  (consult-widen-key "C-.")
  :config
  (consult-customize
   consult-theme :preview-key '(:debounce 0.2 any)

   consult-line
   consult-ripgrep
   :initial (when (use-region-p)
              (buffer-substring-no-properties
               (region-beginning) (region-end)))

   consult-ripgrep consult-git-grep consult-grep
   consult-bookmark consult-recent-file consult-xref
   consult-source-bookmark consult-source-file-register
   consult-source-recent-file consult-source-project-recent-file
   :preview-key '(:debounce 0.4 any))

  ;; Group `consult-buffer' buffers: one group per project (current project
  ;; first, the rest by recency), then non-project buffers, then special
  ;; `*...*' buffers.  The groups replace the flat `consult-source-buffer'.
  (defun bg/consult--buffer-project-root (buffer cache)
    "Return the project root of BUFFER, memoised by directory in CACHE."
    (let ((dir (buffer-local-value 'default-directory buffer)))
      (when (and dir (not (file-remote-p dir)))
        (let ((root (gethash dir cache 'unset)))
          (when (eq root 'unset)
            (setq root (when-let* ((project (project-current nil dir)))
                         (expand-file-name (project-root project))))
            (puthash dir root cache))
          root))))

  (defun bg/consult--buffer-source (name narrow buffers)
    "Return a `consult-buffer' source called NAME listing BUFFERS.
NARROW is the narrowing key."
    `( :name ,name :narrow ,narrow :category buffer :face consult-buffer
       :history buffer-name-history :state ,#'consult--buffer-state
       :items ,(mapcar #'consult--buffer-pair buffers)))

  (defun bg/consult-buffer-group-sources ()
    "Return `consult-buffer' sources that group buffers by project.
One source per project (current project first, the rest by recency),
then non-project buffers, then special buffers named `*...*'."
    (let ((cache (make-hash-table :test #'equal))
          (current (when-let* ((project (project-current)))
                     (expand-file-name (project-root project))))
          projects other special)
      (dolist (buffer (consult--buffer-query :sort 'visibility))
        (let ((root (bg/consult--buffer-project-root buffer cache)))
          (cond ((string-prefix-p "*" (buffer-name buffer)) (push buffer special))
                (root (if-let* ((group (assoc root projects)))
                          (push buffer (cdr group))
                        (push (list root buffer) projects)))
                (t (push buffer other)))))
      (setq projects (nreverse projects))
      (when-let* ((group (assoc current projects)))
        (setq projects (cons group (delq group projects))))
      (append
       (mapcar (pcase-lambda (`(,root . ,buffers))
                 (bg/consult--buffer-source
                  (format "Project: %s" (file-name-nondirectory
                                         (directory-file-name root)))
                  '(?p . "Project") (nreverse buffers)))
               projects)
       (when other
         (list (bg/consult--buffer-source "Non-project" ?b (nreverse other))))
       (when special
         (list (bg/consult--buffer-source "Special" ?s (nreverse special)))))))

  (defun bg/consult-buffer-grouped (fn &optional sources)
    "Call FN (`consult-buffer') with project-grouped buffer sources.
Explicit SOURCES are passed through unchanged."
    (funcall fn (or sources
                    (mapcan (lambda (source)
                              (if (eq source 'consult-source-buffer)
                                  (bg/consult-buffer-group-sources)
                                (list source)))
                            consult-buffer-sources))))
  (advice-add 'consult-buffer :around #'bg/consult-buffer-grouped)
  ;; The project groups cover the current project's buffers on `p'.
  (setq consult-buffer-sources
        (remq 'consult-source-project-buffer-hidden consult-buffer-sources)))


(use-package scrollkeeper
  :straight t
  :bind
  ([remap scroll-up-command] . scrollkeeper-contents-up)
  ([remap scroll-down-command] . scrollkeeper-contents-down))


(use-package dired
  :straight (:type built-in)
  :commands (dired)
  :hook
  ((dired-mode . dired-hide-details-mode)
   ;; (dired-mode . hl-line-mode)
   )
  :config
  (setq dired-recursive-copies 'always)
  (setq dired-recursive-deletes 'always)
  (setq delete-by-moving-to-trash t)
  (setq dired-dwim-target t)
  (setq dired-kill-when-opening-new-dired-buffer t))


(use-package dired-subtree
  :straight t
  :after dired
  :bind
  ( :map dired-mode-map
    ("<tab>" . dired-subtree-toggle)
    ("TAB" . dired-subtree-toggle)
    ("<backtab>" . dired-subtree-remove)
    ("S-TAB" . dired-subtree-remove))
  :config
  (setq dired-subtree-use-backgrounds nil))


(use-package trashed
  :straight t
  :commands (trashed)
  :config
  (setq trashed-action-confirmer 'y-or-n-p)
  (setq trashed-use-header-line t)
  (setq trashed-sort-key '("Date deleted" . t))
  (setq trashed-date-format "%Y-%m-%d %H:%M:%S"))


(use-package disproject
  :straight t
  :after (project)
  :bind (:map ctl-x-map
              ("p" . disproject-dispatch)))


(use-package ultra-scroll
  :straight (ultra-scroll
             :type git
             :host github
             :repo "jdtsmith/ultra-scroll"
             :branch "main")
  :demand t
  :init
  (setq scroll-conservatively 101       ; important!
        scroll-margin 0)
  :config
  (ultra-scroll-mode 1))


(use-package dictionary
  :straight (:type built-in)
  :after (org)
  :bind (:map text-mode-map
              ("M-." . dictionary-lookup-definition)
              :map org-mode-map
              ("M-." . dictionary-lookup-definition)
              :map dictionary-mode-map
              ("M-." . dictionary-lookup-definition))
  :init
  (add-to-list 'display-buffer-alist
               '("^\\*Dictionary\\*" display-buffer-in-side-window
                 (side . right)
                 (window-width . 50)))
  :custom
  (dictionary-server "dict.org"))


(use-package popper
  :straight t
  :bind (("C-`"   . popper-toggle)
         ("M-`"   . popper-cycle)
         ("C-M-`" . popper-toggle-type))
  :hook ((after-init . popper-mode)
         (after-init . popper-echo-mode))
  :custom
  (popper-group-function #'popper-group-by-project)
  ;; Modes match exactly (not derived modes); ghostel-compile and
  ;; ghostel-shell-command buffers are matched by name instead.
  (popper-reference-buffers
   '("\\*Messages\\*"
     "Output\\*$"
     "\\*Async Shell Command\\*"
     "\\*Ghostel Shell Command\\*"
     "\\*ghostel-compile\\*"
     help-mode
     helpful-mode
     compilation-mode
     grep-mode)))


(defvar bg--treesit-grammar-dir (expand-file-name "var/tree-sitter/" bg--local-dir)
  "Directory where tree-sitter grammars are installed and loaded from.")

(defvar treesit--install-language-grammar-out-dir-history) ; dynamic, for `let' below

(defun bg--treesit-install-to-grammar-dir (orig &rest args)
  "Call ORIG with ARGS, defaulting the install dir to `bg--treesit-grammar-dir'.
Redirects only the \"tree-sitter\" lookup of `locate-user-emacs-file', which
`treesit-install-language-grammar' uses both for its interactive prompt
default and when called without OUT-DIR.  An explicit OUT-DIR still wins.

The OUT-DIR history is shadowed too: its first entry takes precedence over
the default, and savehist persists it (it held ~/.emacs.d/tree-sitter)."
  (let ((treesit--install-language-grammar-out-dir-history nil))
    (cl-letf* ((locate (symbol-function 'locate-user-emacs-file))
               ((symbol-function 'locate-user-emacs-file)
                (lambda (name &rest rest)
                  (if (equal name "tree-sitter")
                      (directory-file-name bg--treesit-grammar-dir)
                    (apply locate name rest)))))
      (apply orig args))))

(use-package treesit
  :straight (:type built-in)
  :demand t
  :config
  ;; First entry: grammars load from here, and `treesit-ensure-installed'
  ;; installs here (it uses the first writable directory in this list).
  (add-to-list 'treesit-extra-load-path bg--treesit-grammar-dir)
  ;; `treesit-install-language-grammar' ignores `treesit-extra-load-path' and
  ;; falls back to ~/.emacs.d/tree-sitter/, both for M-x and for callers such
  ;; as treesit-auto and zig-ts-install-grammars that pass no OUT-DIR.
  (advice-add #'treesit-install-language-grammar :around #'bg--treesit-install-to-grammar-dir))


(use-package treesit-auto
  :straight t
  :demand t
  :custom
  (treesit-auto-install 'prompt)
  :config
  (treesit-auto-add-to-auto-mode-alist 'all)
  (global-treesit-auto-mode)
  ;; treesit-auto--build-major-mode-remap-alist probes every installed grammar
  ;; via treesit-language-available-p on every find-file. The result is static
  ;; at runtime so cache it after the first call.
  (defvar bg--treesit-auto-remap-cache nil)
  (advice-add #'treesit-auto--set-major-remap :override
              (lambda (&rest _)
                (unless bg--treesit-auto-remap-cache
                  (setq bg--treesit-auto-remap-cache
                        (treesit-auto--build-major-mode-remap-alist)))
                (setq-local major-mode-remap-alist bg--treesit-auto-remap-cache))))

(use-package server
  :straight (:type built-in)
  :demand t
  :config
  (defun bg/hide-daemon-startup-warnings ()
    "Close the *Warnings* window that a daemon pops up on its first client frame.
Warnings raised during daemon init bypass `warning-minimum-level' and are
shown on the first client frame (see `display-warning'). Keep the window
if any entry is an error."
    (remove-hook 'server-after-make-frame-hook #'bg/hide-daemon-startup-warnings)
    (when-let* ((buf (get-buffer "*Warnings*"))
                (win (get-buffer-window buf)))
      (unless (with-current-buffer buf
                (save-excursion
                  (goto-char (point-min))
                  (re-search-forward "^.*Error (" nil t)))
        (quit-window nil win))))

  (if (daemonp)
      (add-hook 'server-after-make-frame-hook #'bg/hide-daemon-startup-warnings)
    (unless (server-running-p) (server-start))))
