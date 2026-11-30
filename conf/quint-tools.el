;;; quint-tools.el --- Quint CLI and REPL for quint-ts-mode -*- lexical-binding: t -*-

;;; Commentary:

;; Runs the quint command line tool on the spec of the current buffer:
;; parse, typecheck, run (simulate), test, verify, compile and docs.
;; Output goes to a compilation buffer, so errors link back to the spec.
;; A transient menu on C-c C-c offers every command with its options.
;;
;; The REPL runs `quint repl' in a comint buffer with the spec loaded.
;; Text sent to it from the spec buffer is evaluated in the spec's module.

;;; Code:

(require 'comint)
(require 'compile)
(require 'transient)
(require 'treesit)

(declare-function quint-ts-mode--qualifier "quint-ts-mode")
(declare-function quint-ts-mode-completion-in-text "quint-ts-mode-completion")

(defgroup quint-tools nil
  "Quint command line tool and REPL."
  :group 'languages
  :prefix "quint-tools-")

(defcustom quint-tools-program "quint"
  "The quint command line tool."
  :type 'string)

(defcustom quint-tools-repl-arguments nil
  "Extra arguments for `quint repl', such as (\"--backend=typescript\")."
  :type '(repeat string)
  :safe #'list-of-strings-p)

(defcustom quint-tools-apalache-directory "/tmp/"
  "Directory where Apalache writes its `_apalache-out' output, or nil.
Commands that use Apalache (verify, compile to TLA+) run there.  Nil
means the directory of the spec, which is what quint does itself."
  :type '(choice (const :tag "Directory of the spec" nil) directory))

;;;; The spec at point

(defun quint-tools--file ()
  "Return the file of the current buffer, saving it first if needed."
  (unless buffer-file-name
    (user-error "The buffer is not visiting a file"))
  (when (and (buffer-modified-p)
             (or (not compilation-ask-about-save)
                 (y-or-n-p (format "Save %s first? " (buffer-name)))))
    (save-buffer))
  buffer-file-name)

(defun quint-tools--module-nodes ()
  "Return the module definitions of the current buffer."
  (when (treesit-parser-list nil 'quint)
    (seq-filter (lambda (node) (equal (treesit-node-type node) "module_definition"))
                (treesit-node-children (treesit-buffer-root-node 'quint)))))

(defun quint-tools--node-name (node)
  "Return the name defined by NODE."
  (treesit-node-text (treesit-node-child-by-field-name node "name") t))

(defun quint-tools--module-node ()
  "Return the module definition at point, or the last one in the buffer.
Quint takes the last module of a file as its main module."
  (let ((modules (quint-tools--module-nodes)))
    (or (seq-find (lambda (node) (and (<= (treesit-node-start node) (point))
                                      (< (point) (treesit-node-end node))))
                  modules)
        (car (last modules)))))

(defun quint-tools--module ()
  "Return the name of the module at point, or nil."
  (when-let* ((node (quint-tools--module-node)))
    (quint-tools--node-name node)))

(defun quint-tools--definitions (&rest qualifiers)
  "Return the names of definitions in the module at point.
Only definitions whose qualifier, such as \"action\" or \"val\", is
one of QUALIFIERS are returned."
  (when-let* ((module (quint-tools--module-node)))
    (delq nil
          (mapcar (lambda (node)
                    (and (member (treesit-node-type node)
                                 '("operator_definition" "value_definition"))
                         (member (quint-ts-mode--qualifier node) qualifiers)
                         (quint-tools--node-name node)))
                  (treesit-node-children module)))))

;;;; Running quint

(defvar-local quint-tools--arguments nil
  "The arguments of the quint command shown in this output buffer.")
(put 'quint-tools--arguments 'permanent-local t)

(defconst quint-tools--error-regexp
  (rx bol (* blank) "at " (group (+ (not (any ":\n")))) ":"
      (group (+ digit)) ":" (group (+ digit)) eol)
  "Regexp matching the location line quint prints after an error.")

(defconst quint-tools--output-regexp
  (rx (group "/" (* (not (any " ,\n"))) "/_apalache-out/" (* (not (any " ,\n")))))
  "Regexp matching a file or directory Apalache wrote, such as a trace.")

(defconst quint-tools--seed-regexp
  (rx "Use " (group "--seed=0x" (+ hex)) (* " --" (+ (not (any " \n"))))
      " to " (or "reproduce" "repeat"))
  "Regexp matching the line where quint tells how to rerun with the seed.")

(defvar quint-tools-compilation-font-lock-keywords
  `((,(rx bol (* blank) "ok " (+ (not (any " \n"))) " passed") . 'success)
    (,(rx bol (* blank) (+ digit) ") " (+ (not (any " \n"))) " failed") . 'error)
    (,(rx "[" (or "ok" "violation") "]") . 'bold)
    (,(rx "[violation]" (* nonl)) . 'error)
    (,(rx "❌" (* nonl)) . 'error)
    (,(rx "[ok]" (* nonl)) . 'success)
    (,(rx bol "[State " (+ digit) "]") . 'font-lock-keyword-face)
    (,quint-tools--seed-regexp 1 'font-lock-constant-face))
  "Extra highlighting in quint output buffers.")

(define-compilation-mode quint-tools-compilation-mode "Quint"
  "Mode for the output of the quint command line tool."
  (setq-local compilation-error-regexp-alist '(quint quint-output))
  ;; Output files are links of type info, which `next-error' skips.
  (setq-local compilation-error-regexp-alist-alist
              `((quint ,quint-tools--error-regexp 1 2 3 2)
                (quint-output ,quint-tools--output-regexp 1 nil nil 0)))
  (setq-local compilation-mode-font-lock-keywords
              quint-tools-compilation-font-lock-keywords))

(define-key quint-tools-compilation-mode-map "s" #'quint-tools-rerun-with-seed)

(defun quint-tools--directory (arguments)
  "Return the directory to run quint with ARGUMENTS in.
That is `quint-tools-apalache-directory' when Apalache does the work."
  (if (and quint-tools-apalache-directory
           (or (equal (car arguments) "verify")
               (member "--target=tlaplus" arguments)))
      (let ((directory (file-name-as-directory
                        (expand-file-name quint-tools-apalache-directory))))
        (make-directory directory t)
        directory)
    default-directory))

(defun quint-tools--start (arguments)
  "Run quint with ARGUMENTS and show its output."
  (let* ((default-directory (quint-tools--directory arguments))
         (command (mapconcat #'shell-quote-argument
                             (cons quint-tools-program arguments) " "))
         ;; Through a pipe quint prints no colors and no progress bars.
         (buffer (let ((process-connection-type nil)
                       (compilation-environment (cons "FORCE_COLOR=0" compilation-environment)))
                   (compilation-start command #'quint-tools-compilation-mode
                                      (lambda (_) (format "*Quint: %s*" (car arguments)))))))
    (with-current-buffer buffer
      (setq quint-tools--arguments arguments))
    buffer))

(defun quint-tools--run (command &optional arguments)
  "Run the quint COMMAND with ARGUMENTS on the file of the current buffer."
  (quint-tools--start (append (list command) arguments (list (quint-tools--file)))))

(defun quint-tools-rerun-with-seed ()
  "Rerun the command of this output buffer with the seed it reported."
  (interactive nil quint-tools-compilation-mode)
  (let ((arguments quint-tools--arguments) seed)
    (save-excursion
      (goto-char (point-max))
      (unless (re-search-backward quint-tools--seed-regexp nil t)
        (user-error "No seed in this output"))
      (setq seed (match-string-no-properties 1)))
    (quint-tools--start
     (append (seq-remove (lambda (argument) (string-prefix-p "--seed=" argument))
                         (butlast arguments))
             (list seed)
             (last arguments)))))

(defun quint-tools-parse ()
  "Check that the spec parses and its names resolve."
  (interactive)
  (quint-tools--run "parse"))

(defun quint-tools-typecheck ()
  "Check the types of the spec."
  (interactive)
  (quint-tools--run "typecheck"))

(defun quint-tools-docs ()
  "Show the documentation of the spec, made from its /// comments."
  (interactive)
  (let ((file (quint-tools--file))
        (buffer (get-buffer-create (format "*Quint docs: %s*" (buffer-name)))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (unless (zerop (call-process quint-tools-program nil t nil "docs" file))
          (compilation-mode)
          (error "quint docs failed; see %s" (buffer-name buffer)))
        (goto-char (point-min))
        (if (fboundp 'markdown-view-mode) (markdown-view-mode) (view-mode))))
    (pop-to-buffer buffer)))

(defun quint-tools--set-mode-for (file-name)
  "Turn on the major mode Emacs would choose for a file called FILE-NAME."
  (let ((buffer-file-name (expand-file-name file-name)))
    (set-auto-mode t)))

(defun quint-tools--compiled-start (buffer target)
  "Return where the compiled TARGET starts in the output BUFFER.
TLA+ starts at the module header; anything before it is a log."
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-min))
      (if (and (equal target "tlaplus")
               (re-search-forward "^-\\{4,\\} *MODULE " nil t))
          (line-beginning-position)
        (point-min)))))

(defun quint-tools-compile (target arguments)
  "Compile the spec to TARGET (\"tlaplus\" or \"json\") with ARGUMENTS.
Show the result in a read-only buffer, or the errors in *Quint: compile*."
  (let* ((file (quint-tools--file))
         (name (format "*Quint %s: %s*" (if (equal target "json") "JSON" "TLA+")
                       (file-name-nondirectory file)))
         (result (generate-new-buffer " *quint compile*"))
         (errors (get-buffer-create "*Quint: compile*"))
         (process-environment (cons "FORCE_COLOR=0" process-environment)))
    (with-current-buffer errors
      (let ((inhibit-read-only t)) (erase-buffer))
      (quint-tools-compilation-mode)
      (setq quint-tools--arguments (append (list "compile" (concat "--target=" target))
                                           arguments (list file))))
    (let ((default-directory
           (quint-tools--directory (buffer-local-value 'quint-tools--arguments errors))))
      (make-process
       :name "quint compile"
       :buffer result
       :stderr (make-pipe-process :name "quint compile errors" :buffer errors
                                  :noquery t :sentinel #'ignore)
       :connection-type 'pipe
       :command (cons quint-tools-program (buffer-local-value 'quint-tools--arguments errors))
       :sentinel
       (lambda (process _event)
         (unless (process-live-p process)
           (if (zerop (process-exit-status process))
               (with-current-buffer (get-buffer-create name)
                 (let ((inhibit-read-only t)
                       (start (quint-tools--compiled-start result target)))
                   (erase-buffer)
                   ;; Apalache logs its start-up to stdout, before the module.
                   (when (> start 1)
                     (with-current-buffer errors
                       (let ((inhibit-read-only t))
                         (insert-buffer-substring result 1 start))))
                   (insert-buffer-substring result start)
                   (quint-tools--set-mode-for
                    (concat (file-name-base file) (if (equal target "json") ".json" ".tla")))
                   (goto-char (point-min))
                   (setq buffer-read-only t))
                 (display-buffer (current-buffer))
                 (message "Compiled %s" (file-name-nondirectory file)))
             (display-buffer errors)
             (message "quint compile failed"))
           (kill-buffer result)))))))

;;;; Transient menus

(defun quint-tools--read-module (prompt _initial history)
  "Read a module name of the current spec with PROMPT and HISTORY."
  (completing-read prompt (mapcar #'quint-tools--node-name (quint-tools--module-nodes))
                   nil nil nil history))

(defun quint-tools--definition-reader (&rest qualifiers)
  "Return a reader of definition names with one of QUALIFIERS."
  (lambda (prompt _initial history)
    (completing-read prompt (apply #'quint-tools--definitions qualifiers)
                     nil nil nil history)))

(defun quint-tools--read-names (&rest qualifiers)
  "Return a reader of space separated definition names with QUALIFIERS."
  (lambda (prompt _initial history)
    (string-join (completing-read-multiple prompt (apply #'quint-tools--definitions qualifiers)
                                           nil nil nil history)
                 " ")))

(defun quint-tools--read-actions (prompt initial history)
  "Read an action name with PROMPT, INITIAL and HISTORY."
  (funcall (quint-tools--definition-reader "action") prompt initial history))

(defun quint-tools--read-invariant (prompt initial history)
  "Read an invariant name with PROMPT, INITIAL and HISTORY."
  (funcall (quint-tools--definition-reader "val" "def" "pure val" "pure def" "invariant")
           prompt initial history))

(defun quint-tools--read-invariants (prompt initial history)
  "Read invariant names with PROMPT, INITIAL and HISTORY."
  (funcall (quint-tools--read-names "val" "def" "pure val" "pure def" "invariant")
           prompt initial history))

(defun quint-tools--read-temporal (prompt initial history)
  "Read temporal property names with PROMPT, INITIAL and HISTORY."
  (funcall (quint-tools--read-names "temporal") prompt initial history))

(defun quint-tools--read-tests (prompt initial history)
  "Read a test name or regexp with PROMPT, INITIAL and HISTORY."
  (funcall (quint-tools--definition-reader "run") prompt initial history))

(transient-define-argument quint-tools--main ()
  :description "Main module"
  :class 'transient-option
  :argument "--main="
  :reader #'quint-tools--read-module)

(transient-define-argument quint-tools--init ()
  :description "Init action"
  :class 'transient-option
  :argument "--init="
  :reader #'quint-tools--read-actions)

(transient-define-argument quint-tools--step ()
  :description "Step action"
  :class 'transient-option
  :argument "--step="
  :reader #'quint-tools--read-actions)

(transient-define-argument quint-tools--verbosity ()
  :description "Verbosity"
  :class 'transient-option
  :argument "--verbosity="
  :choices '("0" "1" "2" "3" "4" "5"))

(defun quint-tools--menu-file ()
  "Return the description of the file the menus act on."
  (propertize (format "Quint: %s, module %s"
                      (buffer-name) (or (quint-tools--module) "none"))
              'face 'transient-heading))

(transient-define-suffix quint-tools--run-suffix (arguments)
  "Simulate the spec with ARGUMENTS."
  :description "Run"
  (interactive (list (transient-args 'quint-tools-run-menu)))
  (quint-tools--run "run" arguments))

(transient-define-prefix quint-tools-run-menu ()
  "Simulate the spec with quint run."
  :value '("--max-samples=10000")
  [:description quint-tools--menu-file
   ["Model"
    ("-m" quint-tools--main)
    ("-i" quint-tools--init)
    ("-s" quint-tools--step)]
   ["Properties"
    ("-v" "Invariant" "--invariant=" :reader quint-tools--read-invariant)
    ("-V" "Invariants" "--invariants=" :reader quint-tools--read-invariants)
    ("-n" "No invariants" "--no-invariant")
    ("-o" "Observation" "--observation=" :reader quint-tools--read-invariant)
    ("-w" "Witnesses" "--witnesses=" :reader quint-tools--read-invariants)]
   ["Search"
    ("-S" "Max samples" "--max-samples=" :reader transient-read-number-N+)
    ("-x" "Max steps" "--max-steps=" :reader transient-read-number-N+)
    ("-r" "Seed" "--seed=")
    ("-t" "Threads" "--n-threads=" :reader transient-read-number-N+)
    ("-b" "Backend" "--backend=" :choices ("rust" "typescript"))
    ("-d" quint-tools--verbosity)]]
  [("r" quint-tools--run-suffix)])

(transient-define-suffix quint-tools--test-suffix (arguments)
  "Run the tests of the spec with ARGUMENTS."
  :description "Test"
  (interactive (list (transient-args 'quint-tools-test-menu)))
  (quint-tools--run "test" arguments))

(transient-define-prefix quint-tools-test-menu ()
  "Run the tests of the spec with quint test."
  [:description quint-tools--menu-file
   ["Tests"
    ("-m" quint-tools--main)
    ("-t" "Match" "--match=" :reader quint-tools--read-tests)]
   ["Search"
    ("-S" "Max samples" "--max-samples=" :reader transient-read-number-N+)
    ("-r" "Seed" "--seed=")
    ("-b" "Backend" "--backend=" :choices ("rust" "typescript"))
    ("-d" quint-tools--verbosity)]]
  [("t" quint-tools--test-suffix)])

(transient-define-suffix quint-tools--verify-suffix (arguments)
  "Verify the spec with ARGUMENTS."
  :description "Verify"
  (interactive (list (transient-args 'quint-tools-verify-menu)))
  (quint-tools--run "verify" arguments))

(transient-define-prefix quint-tools-verify-menu ()
  "Model check the spec with quint verify."
  [:description quint-tools--menu-file
   ["Model"
    ("-m" quint-tools--main)
    ("-i" quint-tools--init)
    ("-s" quint-tools--step)]
   ["Properties"
    ("-v" "Invariants" "--invariants=" :reader quint-tools--read-invariants)
    ("-T" "Temporal" "--temporal=" :reader quint-tools--read-temporal)
    ("-I" "Inductive invariant" "--inductive-invariant="
     :reader quint-tools--read-invariant)
    ("-n" "No invariants" "--no-invariant")]
   ["Search"
    ("-x" "Max steps" "--max-steps=" :reader transient-read-number-N+)
    ("-R" "Random transitions" "--random-transitions=" :choices ("true" "false"))
    ("-b" "Backend" "--backend=" :choices ("apalache" "tlc" "veil"))
    ("-d" quint-tools--verbosity)]]
  [("v" quint-tools--verify-suffix)])

(transient-define-suffix quint-tools--compile-tla (arguments)
  "Compile the spec to TLA+ with ARGUMENTS."
  :description "TLA+"
  (interactive (list (transient-args 'quint-tools-compile-menu)))
  (quint-tools-compile "tlaplus" arguments))

(transient-define-suffix quint-tools--compile-json (arguments)
  "Compile the spec to JSON with ARGUMENTS."
  :description "JSON"
  (interactive (list (transient-args 'quint-tools-compile-menu)))
  (quint-tools-compile "json" arguments))

(transient-define-prefix quint-tools-compile-menu ()
  "Compile the spec with quint compile."
  [:description quint-tools--menu-file
   ["Model"
    ("-m" quint-tools--main)
    ("-i" quint-tools--init)
    ("-s" quint-tools--step)
    ("-f" "Don't flatten modules" "--flatten=false")]]
  [["Compile to"
    ("t" quint-tools--compile-tla)
    ("j" quint-tools--compile-json)]])

;;;###autoload (autoload 'quint-tools-menu "quint-tools" nil t)
(transient-define-prefix quint-tools-menu ()
  "Run the quint tools on the current spec."
  [:description quint-tools--menu-file
   ["Check"
    ("p" "Parse" quint-tools-parse)
    ("t" "Typecheck" quint-tools-typecheck)]
   ["Simulate"
    ("r" "Run..." quint-tools-run-menu)
    ("T" "Test..." quint-tools-test-menu)]
   ["Verify"
    ("v" "Verify..." quint-tools-verify-menu)
    ("c" "Compile..." quint-tools-compile-menu)]
   ["REPL"
    ("z" "Start or show" quint-tools-repl)
    ("l" "Load spec" quint-tools-repl-load)
    ("e" "Send region" quint-tools-repl-send-region :if region-active-p)]
   ["Other"
    ("d" "Docs" quint-tools-docs)]])

;;;; REPL

(defcustom quint-tools-repl-buffer-name "*Quint REPL*"
  "Name of the Quint REPL buffer."
  :type 'string)

(defconst quint-tools--repl-prompt-regexp (rx bol (or ">>>" "...") " ")
  "Regexp matching the prompts of the Quint REPL.")

(define-derived-mode quint-tools-repl-mode comint-mode "Quint REPL"
  "Major mode for the Quint REPL."
  (setq-local comint-prompt-regexp quint-tools--repl-prompt-regexp)
  (setq-local comint-prompt-read-only t)
  (setq-local comint-use-prompt-regexp t)
  (setq-local comment-start "// ")
  (setq-local compilation-error-regexp-alist '(quint))
  (setq-local compilation-error-regexp-alist-alist
              `((quint ,quint-tools--error-regexp 1 2 3 2)))
  (setq-local completion-at-point-functions (list #'quint-tools-repl-completion-at-point))
  (compilation-shell-minor-mode 1))

(defvar-local quint-tools--repl-loaded nil
  "(FILE . MODULE) given to the REPL when it started, or nil.")

(defun quint-tools--repl-process ()
  "Return the live process of the Quint REPL, or nil."
  (when-let* ((buffer (get-buffer quint-tools-repl-buffer-name)))
    (and (comint-check-proc buffer) (get-buffer-process buffer))))

(defun quint-tools--repl-start (file module)
  "Start the Quint REPL with MODULE of FILE loaded, and return its buffer."
  (let ((process-connection-type nil)
        (process-environment (cons "NODE_NO_READLINE=1" process-environment))
        (buffer (get-buffer-create quint-tools-repl-buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'quint-tools-repl-mode)
        (quint-tools-repl-mode))
      (setq quint-tools--repl-loaded (and file (cons file module)))
      (apply #'make-comint-in-buffer "Quint REPL" buffer quint-tools-program nil
             "repl" (append quint-tools-repl-arguments
                            (and file (list "-r" (if module (concat file "::" module) file))))))
    buffer))

;;;###autoload
(defun quint-tools-repl ()
  "Show the Quint REPL, starting it with the current spec loaded."
  (interactive)
  (pop-to-buffer
   (if (quint-tools--repl-process)
       quint-tools-repl-buffer-name
     (quint-tools--repl-start (and (derived-mode-p 'quint-ts-mode) (quint-tools--file))
                              (and (derived-mode-p 'quint-ts-mode) (quint-tools--module))))))

(defun quint-tools--repl-send (text)
  "Send TEXT to the Quint REPL, starting it if needed."
  (let ((process (or (quint-tools--repl-process)
                     (get-buffer-process (quint-tools--repl-start
                                          (quint-tools--file) (quint-tools--module))))))
    (with-current-buffer (process-buffer process)
      (goto-char (process-mark process))
      (let ((text (string-trim text)))
        ;; An empty line ends input that spans lines.
        (comint-send-string process (concat text (if (string-search "\n" text) "\n\n" "\n")))))
    (display-buffer (process-buffer process))))

(defun quint-tools-repl-load ()
  "Load the current spec into the Quint REPL, in the module at point.
This also brings edited definitions up to date: definitions sent to
the REPL may not redefine names of the loaded module."
  (interactive)
  (let ((file (quint-tools--file)) (module (quint-tools--module)))
    (if (quint-tools--repl-process)
        (quint-tools--repl-send (string-join (delq nil (list ".load" file module)) " "))
      (display-buffer (quint-tools--repl-start file module)))))

(defun quint-tools-repl-send-region (start end)
  "Send the text from START to END to the Quint REPL."
  (interactive "r")
  (quint-tools--repl-send (buffer-substring-no-properties start end)))

;;;; REPL completion

;; The REPL session is a module that imports the loaded one and holds the
;; definitions typed so far; the input is completed as part of it.

(defconst quint-tools--repl-commands
  '(".clear" ".exit" ".help" ".load" ".reload" ".save" ".verbosity=" ".seed")
  "Commands of the Quint REPL.")

(defconst quint-tools--declaration-keywords
  '("action" "const" "def" "import" "nondet" "pure" "run" "temporal" "type"
    "val" "var")
  "Keywords that start a declaration rather than an expression.")

(defun quint-tools--repl-inputs ()
  "Return the inputs typed into the REPL before the current one.
An input that spans lines is one string."
  (let ((current (save-excursion (goto-char (point-max)) (line-beginning-position)))
        inputs)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward quint-tools--repl-prompt-regexp current t)
        (let ((line (buffer-substring-no-properties (point) (line-end-position))))
          (if (and inputs (string-prefix-p "..." (match-string 0)))
              (setcar inputs (concat (car inputs) "\n" line))
            (push line inputs)))))
    (nreverse (seq-remove #'string-blank-p (mapcar #'string-trim inputs)))))

(defun quint-tools--repl-session ()
  "Return (LOADED . DEFINITIONS) of the current REPL session.
LOADED is (FILE . MODULE) or nil; DEFINITIONS are the declarations
typed since it was loaded.  .clear forgets both, .load replaces them."
  (let ((loaded quint-tools--repl-loaded) definitions)
    (dolist (input (quint-tools--repl-inputs))
      (let ((words (split-string input)))
        (pcase (car words)
          (".clear" (setq loaded nil definitions nil))
          (".reload" (setq definitions nil))
          (".load" (setq loaded (and (cadr words)
                                     (cons (expand-file-name (cadr words)) (caddr words)))
                         definitions nil))
          ((pred (lambda (word) (member word quint-tools--declaration-keywords)))
           (push input definitions)))))
    (cons loaded (nreverse definitions))))

(defun quint-tools-repl-completion-at-point ()
  "Complete the REPL command, file name, or Quint name at point.
Quint names are those of the loaded module and its imports, the
definitions typed in the session, built-ins and keywords."
  (let* ((start (comint-line-beginning-position))
         (input (buffer-substring-no-properties start (line-end-position)))
         (beg (save-excursion (skip-chars-backward "[:alnum:]_") (point)))
         (end (save-excursion (skip-chars-forward "[:alnum:]_") (point))))
    (cond
     ((< (point) start) nil)
     ;; .load and .save take a file name
     ((string-match-p "\\`\\.\\(load\\|save\\) " input)
      (comint-filename-completion))
     ((and (string-prefix-p "." input) (= beg (1+ start)))
      (list start end quint-tools--repl-commands :exclusive 'no))
     ((not (string-prefix-p "." input))
      (require 'quint-ts-mode-completion)
      (pcase-let* ((`(,loaded . ,definitions) (quint-tools--repl-session))
                   (declaration (member (car (split-string input))
                                        quint-tools--declaration-keywords))
                   (head (concat "module __repl {\n"
                                 (and (cdr loaded)
                                      (format "import %s.* from %S\n" (cdr loaded)
                                              (file-name-sans-extension (car loaded))))
                                 (mapconcat (lambda (d) (concat d "\n")) definitions)
                                 (if declaration "" "val __input = ")))
                   (text (concat head input "\n}\n")))
        (quint-ts-mode-completion-in-text
         text (+ 1 (length head) (- beg start)) beg end))))))

;;;; Minor mode

(defvar-keymap quint-tools-mode-map
  :doc "Keymap for `quint-tools-mode'."
  "C-c C-c" #'quint-tools-menu
  "C-c C-z" #'quint-tools-repl
  "C-c C-l" #'quint-tools-repl-load
  "C-c C-r" #'quint-tools-repl-send-region
  "C-M-x" #'quint-tools-repl-load)

;;;###autoload
(define-minor-mode quint-tools-mode
  "Run the quint tools and REPL from a Quint spec.

\\{quint-tools-mode-map}"
  :lighter nil
  :keymap quint-tools-mode-map)

(provide 'quint-tools)
;;; quint-tools.el ends here
