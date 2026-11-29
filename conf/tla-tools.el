;;; tla-tools.el --- SANY, PlusCal and TLC for tla-ts-mode  -*- lexical-binding: t; -*-

;;; Commentary:

;; Runs the TLA+ tools in tla2tools.jar on the specification in the
;; current buffer:
;;
;; - SANY checks syntax, semantics and levels as a flycheck checker,
;;   and on demand.
;; - The PlusCal translator rewrites the translation in the file.
;; - TLC checks the model.  Its tool-mode output becomes a compilation
;;   buffer whose locations link to the source, and its counterexamples
;;   open in a trace viewer that highlights the variables each step
;;   changes.
;;
;; `tla-tools-menu', on C-c C-c in `tla-tools-mode', is a transient menu
;; with the TLC and PlusCal options and every command.  `tla-cfg-mode'
;; edits TLC configuration files.

;;; Code:

(require 'cl-lib)
(require 'compile)
(require 'outline)
(require 'pulse)
(require 'transient)
(require 'tla-ts-mode)

(defvar flycheck-checkers)
(defvar flycheck-check-syntax-automatically)
(defvar flycheck-tla-sany-executable)
(declare-function flycheck-define-command-checker "flycheck" (symbol docstring &rest properties))
(declare-function flycheck-error-new-at "flycheck" (line column &optional level message &rest args))
(declare-function flycheck-buffer "flycheck" ())
(declare-function flycheck-define-generic-checker "flycheck" (symbol docstring &rest properties))


;;;; Options

(defgroup tla-tools nil
  "Run SANY, the PlusCal translator and TLC on TLA+ specifications."
  :group 'tla-ts
  :prefix "tla-tools-")

(defcustom tla-tools-jar
  (seq-find #'file-exists-p
            (delq nil (list (getenv "TLA2TOOLS_JAR")
                            "/Applications/TLA+ Toolbox.app/Contents/Eclipse/tla2tools.jar"
                            (expand-file-name "~/.local/share/tla/tla2tools.jar"))))
  "The tla2tools.jar that provides SANY, the PlusCal translator and TLC.
The default is $TLA2TOOLS_JAR, else the copy in the TLA+ Toolbox."
  :type '(choice (const :tag "Not installed" nil) file))

(defcustom tla-tools-java "java"
  "The Java executable that runs the TLA+ tools."
  :type 'string)

(defcustom tla-tools-classpath nil
  "Jars to add to the class path, such as the TLA+ Community Modules."
  :type '(repeat file))

(defcustom tla-tools-library-path nil
  "Directories to search for imported modules.
The directory of the specification is always searched first."
  :type '(repeat directory))

(defcustom tla-tools-tlc-java-options '("-XX:+UseParallelGC")
  "Options for the Java VM that runs TLC, such as \"-Xmx8g\"."
  :type '(repeat string))

(defun tla-tools--string-list-p (value)
  "Return non-nil if VALUE is a list of strings."
  (and (listp value) (seq-every-p #'stringp value)))

(defcustom tla-tools-default-arguments '("--workers=auto" "--translate")
  "Arguments `tla-tools-menu' starts with.
They apply until the arguments are set (\\`C-x s') or saved (\\`C-x C-s')
in the menu.  A project can set them in .dir-locals.el, for example to
add \"--no-deadlock\"."
  :type '(repeat string)
  :safe #'tla-tools--string-list-p)

(defcustom tla-tools-expect-regexp "\\`\\\\\\*[ \t]*Expect:[ \t]*\\(.+?\\)[ \t]*$"
  "Regexp for what TLC must find, on the first line of a config file.
Group 1 is \"pass\" for no error, or \"<Invariant> is violated\" for a
config that must break that invariant, as in \"\\* Expect: pass\".  TLC
runs of a config with such a line say whether TLC found what it expects.
nil ignores the line."
  :type '(choice (const :tag "Ignore" nil) regexp)
  :safe (lambda (value) (or (null value) (stringp value))))

(defcustom tla-tools-check-all-exclude nil
  "Config file names that checking all configs skips, such as slow ones.
They can still be checked one at a time."
  :type '(repeat string)
  :safe #'tla-tools--string-list-p)

(defcustom tla-tools-show-trace t
  "Whether to show the error trace when TLC finds a violation."
  :type 'boolean)

(defcustom tla-tools-flycheck t
  "Whether `tla-tools-mode' checks the buffer through flycheck.
Specifications are checked with SANY, and TLC config files with TLC if
`tla-tools-flycheck-configs' is non-nil."
  :type 'boolean)

(defcustom tla-tools-flycheck-configs t
  "Whether flycheck checks TLC config files with TLC.
TLC reads the config against its specification and stops before it
checks the model.  Each check starts a Java VM."
  :type 'boolean)

(defcustom tla-tools-flycheck-check-on '(save mode-enabled)
  "When flycheck checks, as in `flycheck-check-syntax-automatically'.
Each check starts a Java VM, so the default does not check while typing."
  :type '(set (const save) (const idle-change) (const new-line)
              (const mode-enabled) (const idle-buffer-switch)))

(defcustom tla-tools-trace-fontify-limit 4000
  "Longest value, in characters, that the trace viewer highlights as TLA+."
  :type 'natnum)

(defface tla-tools-trace-heading
  '((t :inherit (bold font-lock-function-name-face)))
  "Face for the state headings in the trace viewer.")

(defface tla-tools-trace-changed
  '((t :inherit (bold font-lock-warning-face)))
  "Face for variables whose value changed in a trace state.")


;;;; Running the tools

(defun tla-tools--jar ()
  "Return `tla-tools-jar', or signal an error if it does not exist."
  (if (and tla-tools-jar (file-exists-p tla-tools-jar))
      (expand-file-name tla-tools-jar)
    (user-error "No tla2tools.jar; customize `tla-tools-jar'")))

(defun tla-tools--java-arguments (dir jvm-options class)
  "Return the Java arguments that run CLASS for a specification in DIR.
JVM-OPTIONS go before the class path."
  `(,@jvm-options
    "-cp" ,(string-join (cons (tla-tools--jar) (mapcar #'expand-file-name tla-tools-classpath))
                        path-separator)
    ,(concat "-DTLA-Library="
             (string-join (mapcar #'expand-file-name (cons dir tla-tools-library-path))
                          path-separator))
    ,class))

(defvar-local tla-tools--spec nil
  "The specification file of an output or trace buffer.")

(defvar-local tla-tools--config nil
  "The TLC config file of an output or trace buffer, if it is about one.")

(defvar-local tla-tools--output nil
  "The output buffer whose error traces a trace buffer shows.")

(defvar-local tla-tools--rerun nil
  "Function that repeats the run in an output buffer.")

(defvar-local tla-tools--pending ""
  "Output received after the last complete line.")

(defun tla-tools-config-spec (config)
  "Return the specification that the TLC CONFIG file belongs to, or nil.
It is the .tla file in the directory of CONFIG with the longest name
that starts CONFIG's name: Foo.tla for Foo.cfg and FooSafety.cfg."
  (let ((name (file-name-base config))
        (dir (file-name-directory (expand-file-name config))))
    (when-let* ((specs (seq-filter (lambda (spec) (string-prefix-p (file-name-base spec) name))
                                   (directory-files dir t "\\.tla\\'" t))))
      (car (sort specs :key (lambda (spec) (length (file-name-base spec))) :reverse t)))))

(defun tla-tools-spec-configs (spec)
  "Return the TLC config files that belong to the specification SPEC."
  (let ((spec (expand-file-name spec)))
    (seq-filter (lambda (config) (equal (tla-tools-config-spec config) spec))
                (directory-files (file-name-directory spec) t
                                 (concat "\\`" (regexp-quote (file-name-base spec))
                                         ".*\\.cfg\\'")))))

(defun tla-tools-config-expect (config)
  "Return what the first line of CONFIG says TLC must find, or nil.
The result is the text of group 1 of `tla-tools-expect-regexp'."
  (when (and tla-tools-expect-regexp (file-readable-p config))
    (with-temp-buffer
      (insert-file-contents config nil 0 1000)
      (when (looking-at tla-tools-expect-regexp)
        (match-string-no-properties 1)))))

(defun tla-tools--expected-violation (expect)
  "Return the invariant that EXPECT says is violated, nil for a pass.
Return t if EXPECT says something else."
  (cond ((string-match-p "\\`pass\\_>" expect) nil)
        ((string-match "\\`\\([^ \t]+\\) is violated" expect) (match-string 1 expect))
        (t t)))

(defun tla-tools--spec-file ()
  "Return the specification file the current buffer is about."
  (cond ((and (derived-mode-p 'tla-ts-mode) buffer-file-name) buffer-file-name)
        ((and (derived-mode-p 'tla-cfg-mode) buffer-file-name)
         (or (tla-tools-config-spec buffer-file-name)
             (user-error "No specification for %s" (file-name-nondirectory buffer-file-name))))
        (tla-tools--spec)
        ((derived-mode-p 'tla-tools-results-mode) (tla-tools--result-spec))
        (t (user-error "Not in a TLA+ specification"))))

(defvar tla-tools--chosen-configs (make-hash-table :test #'equal)
  "The config file last checked for each specification file.")

(defun tla-tools--known-config (spec args)
  "Return the config to check SPEC with, without asking, or nil.
It is the --config= in ARGS, the config of the current buffer, the one
last checked, or the only one."
  (let ((dir (file-name-directory spec)))
    (cond ((transient-arg-value "--config=" args)
           (expand-file-name (transient-arg-value "--config=" args) dir))
          ((and (derived-mode-p 'tla-cfg-mode) buffer-file-name))
          (tla-tools--config)
          ((derived-mode-p 'tla-tools-results-mode) (tla-tools--result-config))
          ((when-let* ((config (gethash spec tla-tools--chosen-configs)))
             (and (file-exists-p config) config)))
          (t (let ((configs (tla-tools-spec-configs spec)))
               (and configs (null (cdr configs)) (car configs)))))))

(defun tla-tools--config-annotation (config)
  "Return the completion annotation for CONFIG: its Expect line."
  (if-let* ((expect (tla-tools-config-expect config)))
      (concat (make-string (max 1 (- 36 (length (file-name-nondirectory config)))) ?\s)
              (propertize expect 'face 'completions-annotations))
    ""))

(defun tla-tools--read-spec-config (spec &optional prompt)
  "Read one of the config files of SPEC with PROMPT, or nil if it has none."
  (let ((dir (file-name-directory spec))
        (configs (tla-tools-spec-configs spec)))
    (when configs
      (let* ((default (gethash spec tla-tools--chosen-configs))
             (choice
              (completing-read
               (or prompt (format "Config for %s: " (file-name-nondirectory spec)))
               (lambda (string predicate action)
                 (if (eq action 'metadata)
                     `(metadata (category . file)
                                (annotation-function
                                 . ,(lambda (name) (tla-tools--config-annotation
                                                    (expand-file-name name dir))))
                                (display-sort-function . identity))
                   (complete-with-action action (mapcar #'file-name-nondirectory configs)
                                         string predicate)))
               nil t nil nil (and default (file-name-nondirectory default)))))
        (when (string-empty-p choice)
          (user-error "No config chosen"))
        (expand-file-name choice dir)))))

(defun tla-tools--output-name (spec config)
  "Return the name of the output buffer for SPEC, or for its CONFIG."
  (if config
      (format "*TLC: %s*" (file-name-base config))
    (format "*TLA+: %s*" (file-name-base spec))))

(defun tla-tools--save-buffers (file)
  "Offer to save the modified TLA+ and TLC files in the directory of FILE."
  (let ((dir (file-name-directory file)))
    (save-some-buffers (not compilation-ask-about-save)
                       (lambda ()
                         (and buffer-file-name
                              (string-prefix-p dir buffer-file-name)
                              (member (file-name-extension buffer-file-name)
                                      '("tla" "cfg")))))))

(defun tla-tools--output-buffer (file &optional config)
  "Return the output buffer for the specification FILE, or for its CONFIG.
SANY and the PlusCal translator write to the specification's buffer,
TLC to one buffer per config."
  (let ((buffer (get-buffer-create (tla-tools--output-name file config))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'tla-tools-output-mode)
        (tla-tools-output-mode))
      (setq default-directory (file-name-directory file)
            tla-tools--spec file
            tla-tools--config config))
    buffer))

(defun tla-tools--spec-outputs (spec)
  "Return the output buffers of SPEC, most recently used first."
  (seq-filter (lambda (buffer)
                (and (eq (buffer-local-value 'major-mode buffer) 'tla-tools-output-mode)
                     (equal (buffer-local-value 'tla-tools--spec buffer) spec)))
              (buffer-list)))

(defun tla-tools--live-p (buffer)
  "Return non-nil if a tool runs in BUFFER."
  (when-let* ((process (get-buffer-process buffer)))
    (process-live-p process)))

(defun tla-tools--current-output ()
  "Return the output buffer the current buffer is about, or nil."
  (cond ((derived-mode-p 'tla-tools-output-mode) (current-buffer))
        ((derived-mode-p 'tla-tools-trace-mode) tla-tools--output)
        ((derived-mode-p 'tla-tools-results-mode) (tla-tools--result-output))
        (t (when-let* ((spec (ignore-errors (tla-tools--spec-file))))
             (or (when-let* ((config (tla-tools--known-config spec nil)))
                   (get-buffer (tla-tools--output-name spec config)))
                 (car (tla-tools--spec-outputs spec)))))))

(defun tla-tools--reset (buffer rerun)
  "Empty the output BUFFER for a new run that RERUN repeats."
  (with-current-buffer buffer
    (when-let* ((process (get-buffer-process buffer))
                ((process-live-p process)))
      (user-error "%s is still running; stop it first" (process-name process)))
    (let ((inhibit-read-only t))
      (erase-buffer))
    (setq tla-tools--rerun rerun)
    (tla-tools--reset-tlc)))

(defun tla-tools--insert (text &optional face)
  "Insert TEXT at the end of the buffer, with FACE.
Windows that show the end of the buffer keep showing it."
  (let ((inhibit-read-only t)
        (follow (seq-filter (lambda (window) (= (window-point window) (point-max)))
                            (get-buffer-window-list nil nil t))))
    (save-excursion
      (goto-char (point-max))
      (insert (if face (propertize text 'font-lock-face face) text)))
    (dolist (window follow)
      (set-window-point window (point-max)))))

(defun tla-tools--start (buffer title command handler on-exit)
  "Run COMMAND for BUFFER after a TITLE line.
HANDLER receives each chunk of complete output lines, in BUFFER.  ON-EXIT
is called in BUFFER with the exit status once the process ends."
  (with-current-buffer buffer
    (tla-tools--insert (concat (if (bobp) "" "\n") title "\n") 'bold)
    (setq tla-tools--pending "")
    (let ((process
           (make-process
            :name (car (last command))
            :buffer buffer
            :command (cons tla-tools-java command)
            :connection-type 'pipe
            :noquery t
            :filter (lambda (process string)
                      (when (buffer-live-p (process-buffer process))
                        (with-current-buffer (process-buffer process)
                          (let* ((text (concat tla-tools--pending string))
                                 (end (1+ (or (cl-position ?\n text :from-end t) -1))))
                            (setq tla-tools--pending (substring text end))
                            (when (> end 0)
                              (funcall handler (substring text 0 end)))))))
            :sentinel (lambda (process _event)
                        (when (and (memq (process-status process) '(exit signal))
                                   (buffer-live-p (process-buffer process)))
                          (with-current-buffer (process-buffer process)
                            (unless (string-empty-p tla-tools--pending)
                              (funcall handler (concat tla-tools--pending "\n")))
                            (setq mode-line-process nil)
                            (funcall on-exit (if (or (eq (process-status process) 'signal)
                                                     (process-get process 'tla-tools-stopped))
                                                 'stopped
                                               (process-exit-status process)))))))))
      (setq mode-line-process '(":" (:propertize "run" face compilation-mode-line-run)))
      process)))

(defun tla-tools--insert-plain (text)
  "Insert the tool output TEXT as it is."
  (tla-tools--insert text))

(defun tla-tools--revert (file)
  "Revert the unmodified buffer visiting FILE, keeping point."
  (when-let* ((buffer (find-buffer-visiting file)))
    (with-current-buffer buffer
      (unless (buffer-modified-p)
        (revert-buffer t t t)))))


;;;; Output buffer

(defvar tla-tools--error-regexps
  (let ((range '(seq (group (+ digit)) ", col" (? "umn") " " (group (+ digit))
                     " to line " (group (+ digit)) ", col" (? "umn") " " (group (+ digit)))))
    `(;; A trace step: "2: <Next line 5, col 9 to ... of module M>".
      (,(rx-to-string `(seq bol (+ digit) ": " (? "Back to state: ") "<" (*? nonl)
                            " line " ,range " of module " (group (+ (not (any " >\n")))) ">"))
       (5 "%s.tla") (1 . 3) (2 . 4) 0)
      ;; SANY and TLC: "line L, col C to line L, col C of module M" and the
      ;; TLC error stack: "Line L, column C to line L, column C in M".
      (,(rx-to-string `(seq word-boundary (any "Ll") "ine " ,range
                            " " (or "of module" "in") " " (group (+ (any alnum "_")))))
       (5 "%s.tla") (1 . 3) (2 . 4))
      ;; The file the next locations without a file name belong to.
      (,(rx bol (or "Parsing" "Translating") " file " (group "/" (+ nonl) ".tla") eol)
       1 nil nil 0)
      ;; SANY parse errors and PlusCal errors: "... at line L, column C".
      (,(rx bol (or (seq "Encountered " (* nonl) " at") "Lexical error at" (seq (+ " ") (? "at")))
            (? " ") "line " (group (+ digit)) ", column " (group (+ digit)))
       nil 1 2)))
  "Compilation error regexps for the output of SANY, PlusCal and TLC.")

(defvar-keymap tla-tools-output-mode-map
  :doc "Keymap for `tla-tools-output-mode'."
  :parent compilation-mode-map
  "g" #'tla-tools-rerun
  "k" #'tla-tools-stop
  "t" #'tla-tools-show-trace
  "?" #'tla-tools-menu)

(define-derived-mode tla-tools-output-mode compilation-mode "TLA+ tools"
  "Mode for the output of SANY, the PlusCal translator and TLC.
Locations in the output link to the source.

\\{tla-tools-output-mode-map}"
  (setq-local compilation-error-regexp-alist tla-tools--error-regexps)
  (setq-local compilation-first-column 1)
  (setq-local compilation-error-screen-columns nil))

(defun tla-tools-rerun ()
  "Repeat the last run in this output buffer."
  (interactive)
  (unless tla-tools--rerun
    (user-error "Nothing to run again"))
  (funcall tla-tools--rerun))

(defun tla-tools-show-output ()
  "Show the output buffer of the current config or specification."
  (interactive)
  (display-buffer (or (tla-tools--current-output)
                      (user-error "No output for this specification yet"))))


;;;; SANY

(defun tla-tools--sany-command (file)
  "Return the arguments that run SANY on FILE."
  (append (tla-tools--java-arguments (file-name-directory file) nil "tla2sany.SANY")
          (list (file-name-nondirectory file))))

(defun tla-tools-parse ()
  "Check the current specification with SANY and show its output."
  (interactive)
  (let* ((file (tla-tools--spec-file))
         (buffer (tla-tools--output-buffer file)))
    (tla-tools--save-buffers file)
    (tla-tools--reset buffer #'tla-tools-parse)
    (tla-tools--start
     buffer (format "SANY: %s" (file-name-nondirectory file))
     (tla-tools--sany-command file) #'tla-tools--insert-plain
     (lambda (status)
       (let* ((output (buffer-substring-no-properties (point-min) (point-max)))
              (errors (tla-tools--sany-problems output file))
              (count (length errors)))
         (dolist (hint (seq-filter (lambda (p) (plist-get p :hint)) errors))
           (tla-tools--insert (format "\n%s\n" (plist-get hint :message)) 'compilation-error))
         (tla-tools--insert
          (cond ((> count 0) (format "\nSANY found %d problem%s\n" count (if (> count 1) "s" "")))
                ((eql status 0) "\nSANY found no errors\n")
                (t (format "\nSANY failed (exit status %s)\n" status)))
          (if (or errors (not (eql status 0))) 'compilation-error 'success))
         (message "SANY: %s" (if (or errors (not (eql status 0))) "problems found" "no errors")))))
    (display-buffer buffer)
    (when-let* ((source (find-buffer-visiting file)))
      (with-current-buffer source
        (when (bound-and-true-p flycheck-mode)
          (flycheck-buffer))))))

(defun tla-tools--paragraph ()
  "Return the lines after point up to the next blank line, joined.
Blank lines right after point are skipped; point ends on the blank line."
  (forward-line 1)
  (while (and (not (eobp)) (looking-at-p "[ \t]*$"))
    (forward-line 1))
  (let (lines)
    (while (and (not (eobp)) (not (looking-at-p "[ \t]*$")))
      (push (string-trim-right (buffer-substring-no-properties (point) (line-end-position)))
            lines)
      (forward-line 1))
    (string-join (nreverse lines) "\n")))

(defun tla-tools--sany-problems (output file)
  "Return the problems in SANY's OUTPUT for FILE, as `tla-tools--parse-sany'.
When SANY gives no location, as when it crashes on a file without a
module header, a problem with :hint t says what the module is missing."
  (let ((problems (tla-tools--parse-sany output)))
    (if-let* (((not (cl-find-if (lambda (p) (plist-get p :line)) problems)))
              (missing (tla-tools--module-problem file)))
        (list (list :level 'error :module (file-name-base file) :hint t
                    :line 1 :column 1 :end-line 1 :end-column 1 :message missing))
      problems)))

(defun tla-tools--module-problem (file)
  "Return why FILE is not a complete TLA+ module, or nil.
SANY crashes with a NullPointerException on a file without a module
header or end line, so this says what is missing.  An unsaved buffer
visiting FILE is read instead of the file."
  (let ((check (lambda ()
                 (save-excursion
                   (save-restriction
                     (widen)
                     (goto-char (point-min))
                     (cond
                      ((not (re-search-forward "^[ \t]*-\\{4,\\}[ \t]*MODULE\\_>" nil t))
                       (format "No module header: start the file with \"---- MODULE %s ----\" and end it with \"====\""
                               (file-name-base file)))
                      ((not (re-search-forward "^[ \t]*=\\{4,\\}" nil t))
                       "No end of module: end it with a \"====\" line")))))))
    (if-let* ((buffer (find-buffer-visiting file)))
        (with-current-buffer buffer (funcall check))
      (with-temp-buffer
        (insert-file-contents file)
        (funcall check)))))

(defun tla-tools--parse-sany (output)
  "Return the problems SANY reports in OUTPUT, as plists.
Each has :level (error or warning), :message, and either :file (where
SANY was parsing), :module with a line and column range, or :import, a
module name the problem is about.  Locations are 1-based and inclusive."
  (with-temp-buffer
    (insert output)
    (goto-char (point-min))
    (let (file root expecting (level 'error) problems)
      (while (not (eobp))
        (cond
         ((looking-at "Parsing file \\(.+\\)$")
          (setq file (match-string-no-properties 1))
          (unless root (setq root (file-name-base file))))
         ((looking-at "\\*\\*\\* \\(Errors\\|Warnings\\): ")
          (setq level (if (equal (match-string 1) "Errors") 'error 'warning)))
         ((looking-at "Was expecting \"?\\(.*?\\)\"?[ \t]*$")
          (setq expecting (match-string-no-properties 1)))
         ((looking-at "Encountered \"\\(.*\\)\" at line \\([0-9]+\\), column \\([0-9]+\\) and token \"\\(.*\\)\"")
          (let ((found (match-string-no-properties 1))
                (line (string-to-number (match-string 2)))
                (column (string-to-number (match-string 3)))
                (after (match-string-no-properties 4))
                (context (tla-tools--parse-context)))
            (push (list :level 'error :file file :line line :column column
                        :end-line line :end-column column
                        :message (concat "Parse error: "
                                         (if expecting (format "expected %s, found " expecting)
                                           "unexpected ")
                                         (if (equal found "<EOF>") "end of file"
                                           (format "\"%s\" after \"%s\"" found after))
                                         (if context (concat " in " context) "")))
                  problems)
            (setq expecting nil)))
         ((looking-at "Lexical error at line \\([0-9]+\\), column \\([0-9]+\\)\\.?[ \t]*\\(.*\\)")
          (let ((line (string-to-number (match-string 1)))
                (column (string-to-number (match-string 2))))
            (push (list :level 'error :file file :line line :column column
                        :end-line line :end-column column
                        :message (concat "Lexical error: "
                                         (string-trim (match-string-no-properties 3))))
                  problems)))
         ((looking-at "line \\([0-9]+\\), col \\([0-9]+\\) to line \\([0-9]+\\), col \\([0-9]+\\) of module \\([^ \n]+\\)$")
          (let ((location (mapcar (lambda (n) (string-to-number (match-string n))) '(1 2 3 4)))
                (module (match-string-no-properties 5)))
            (push (list :level level :module module
                        :line (nth 0 location) :column (nth 1 location)
                        :end-line (nth 2 location) :end-column (nth 3 location)
                        :message (tla-tools--paragraph))
                  problems)))
         ((looking-at "Unknown location$")
          (let ((message (tla-tools--paragraph)))
            (push (list :level 'error :message message
                        :import (and (string-match "for module \\([^ ]+\\) imported" message)
                                     (match-string 1 message)))
                  problems)))
         ((looking-at "Fatal errors while parsing TLA\\+ spec")
          (push (list :level 'error :file file :fatal t
                      :message (concat "SANY failed: " (tla-tools--paragraph)))
                problems))
         ((looking-at "Could not parse module \\([^ ]+\\) from file")
          ;; For the module being checked, this repeats its parse error.
          (unless (equal (match-string 1) root)
            (push (list :level 'error :import (match-string-no-properties 1)
                        :message (string-trim (buffer-substring-no-properties
                                               (point) (line-end-position))))
                  problems))))
        (forward-line 1))
      ;; The fatal error only says that parsing stopped, after the others.
      (nreverse (if (cl-find-if-not (lambda (p) (plist-get p :fatal)) problems)
                    (cl-remove-if (lambda (p) (plist-get p :fatal)) problems)
                  problems)))))

(defun tla-tools--parse-context ()
  "Return the innermost construct in SANY's stack trace after point, or nil.
For example \"IF THEN ELSE starting at line 2, column 6\"."
  (save-excursion
    (let ((bound (save-excursion
                   (forward-line 1)
                   (if (re-search-forward "^\\(?:Fatal errors\\|\\*\\*\\*Parse Error\\)" nil t)
                       (match-beginning 0)
                     (point-max)))))
      (when (re-search-forward "^\\(.+ starting at line [0-9]+, column [0-9]+\\)\\.$" bound t)
        (match-string-no-properties 1)))))

(defun tla-tools--import-position (module)
  "Return the start of the EXTENDS or INSTANCE reference to MODULE, or nil."
  (when-let* ((root (ignore-errors (treesit-buffer-root-node 'tlaplus))))
    (cl-loop for (_ . node) in (treesit-query-capture
                                root (tla-ts-mode--query tla-ts-mode--imports-query))
             when (equal (treesit-node-text node t) module)
             return (treesit-node-start node))))

(defun tla-tools--sany-flycheck-errors (output checker buffer)
  "Turn SANY OUTPUT into flycheck errors for CHECKER in BUFFER."
  (with-current-buffer buffer
    (let* ((file buffer-file-name)
           (module (file-name-base file))
           (dir (file-name-directory file)))
      (cl-loop
       for problem in (tla-tools--sany-problems output file)
       for message = (plist-get problem :message)
       for other = (or (plist-get problem :module)
                       (and (plist-get problem :file)
                            (file-name-base (plist-get problem :file))))
       for import = (plist-get problem :import)
       ;; "Could not parse module M" repeats the parse error in M itself.
       unless (equal import module)
       collect
       (cond
        ;; A location in this buffer, or in a sibling module.
        ((and other (plist-get problem :line)
              (or (equal other module)
                  (file-exists-p (expand-file-name (concat other ".tla") dir))))
         (flycheck-error-new-at
          (plist-get problem :line) (plist-get problem :column)
          (plist-get problem :level) message
          :end-line (plist-get problem :end-line)
          :end-column (1+ (plist-get problem :end-column))
          :checker checker :buffer buffer
          :filename (if (equal other module) file
                      (expand-file-name (concat other ".tla") dir))))
        ;; About an imported module: show it at the import.
        ((and import (tla-tools--import-position import))
         (let ((start (tla-tools--import-position import)))
           (flycheck-error-new-at
            (line-number-at-pos start) (save-excursion (goto-char start) (1+ (current-column)))
            (plist-get problem :level) message
            :end-column (save-excursion (goto-char start) (+ 1 (current-column) (length import)))
            :checker checker :buffer buffer :filename file)))
        (t
         (flycheck-error-new-at
          1 nil (plist-get problem :level)
          (if (and other (not (equal other module)))
              (format "In module %s: %s" other message)
            message)
          :checker checker :buffer buffer :filename file)))))))

(with-eval-after-load 'flycheck
  (flycheck-define-command-checker 'tla-sany
    "Check TLA+ syntax, semantics and levels with SANY from tla2tools.jar.
See `tla-tools-jar'."
    :command '("java"
               (eval (tla-tools--java-arguments
                      (file-name-directory buffer-file-name) nil "tla2sany.SANY"))
               source)
    :error-parser #'tla-tools--sany-flycheck-errors
    :modes '(tla-ts-mode)
    :predicate (lambda () (and buffer-file-name tla-tools-jar (file-exists-p tla-tools-jar))))
  (add-to-list 'flycheck-checkers 'tla-sany))


;;;; PlusCal

(defun tla-tools--pcal-options (args)
  "Return the PlusCal translator options in the menu ARGS."
  `("-nocfg"
    ,@(when-let* ((fairness (transient-arg-value "--fairness=" args)))
        (list (concat "-" fairness)))
    ,@(when (member "--termination" args) '("-termination"))
    ,@(when (member "--label" args) '("-label"))))

(defun tla-tools--has-algorithm-p (file)
  "Return non-nil if FILE has a PlusCal algorithm."
  (with-temp-buffer
    (insert-file-contents file)
    (re-search-forward "--\\(?:fair[ \t\n]+\\)?algorithm\\_>" nil t)))

(defun tla-tools--translate (file args buffer on-success &optional on-failure)
  "Translate the PlusCal in FILE with ARGS, in BUFFER, then call ON-SUCCESS.
If the translation fails, call ON-FAILURE.  The translator's backup of
the file is deleted unless it existed before."
  (let* ((backup (concat (file-name-sans-extension file) ".old"))
         (had-backup (file-exists-p backup)))
    (tla-tools--start
     buffer (format "Translating file %s" file)
     (append (tla-tools--java-arguments (file-name-directory file) nil "pcal.trans")
             (tla-tools--pcal-options args)
             (list (file-name-nondirectory file)))
     #'tla-tools--insert-plain
     (lambda (status)
       (when (and (not had-backup) (file-exists-p backup))
         (delete-file backup))
       (cond ((eql status 0)
              (tla-tools--revert file)
              (funcall on-success))
             (t
              (tla-tools--insert "\nPlusCal translation failed\n" 'compilation-error)
              (if on-failure
                  (funcall on-failure)
                (display-buffer buffer)
                (message "PlusCal translation failed"))))))))

(defun tla-tools-translate (&optional args)
  "Translate the PlusCal algorithm of the current specification.
ARGS are the arguments of `tla-tools-menu'."
  (interactive (list (transient-args 'tla-tools-menu)))
  (let* ((file (tla-tools--spec-file))
         (buffer (tla-tools--output-buffer file)))
    (tla-tools--save-buffers file)
    (tla-tools--reset buffer (lambda () (tla-tools-translate args)))
    (tla-tools--translate file args buffer
                          (lambda ()
                            (tla-tools--insert "\nPlusCal translation done\n" 'success)
                            (message "PlusCal translation done")))))


;;;; TLC

(cl-defstruct (tla-tools-state (:constructor tla-tools-state-create))
  "A state of a TLC error trace."
  number action location vars back-to)

(cl-defstruct (tla-tools-trace (:constructor tla-tools-trace-create))
  "A TLC error trace: the ERROR message and the STATES leading to it."
  error states)

(defvar-local tla-tools--stack nil
  "The TLC messages being read, innermost first, as (CODE CLASS TEXT).")

(defvar-local tla-tools--traces nil
  "The error traces of the TLC run, latest first.")

(defvar-local tla-tools--errors nil
  "The error messages of the TLC run, latest first.")

(defvar-local tla-tools--stats nil
  "The latest TLC statistics, as a plist.")

(defvar-local tla-tools--success nil
  "Non-nil once TLC reports that it found no error.")

(defvar-local tla-tools--violations nil
  "The invariants TLC found violated in the run.")

(defvar-local tla-tools--outcome nil
  "The result of the finished TLC run, as a plist.
Keys: :summary, :status, :expect (the config's Expect line) and :verdict
\(`expected', `unexpected', or nil without an Expect line).")

(defvar-local tla-tools--quiet nil
  "Non-nil if the TLC run must not pop up its output or trace.")

(defvar-local tla-tools--on-done nil
  "Function to call in the output buffer when the TLC run has ended.")

(defvar tla-tools--running nil
  "The output buffers whose TLC is running.")

(defvar tla-tools--mode-line ""
  "The TLC runs, for `global-mode-string'.")
(put 'tla-tools--mode-line 'risky-local-variable t)

(defun tla-tools--reset-tlc ()
  "Forget the results of the previous TLC run in this buffer."
  (setq tla-tools--stack nil tla-tools--traces nil tla-tools--errors nil
        tla-tools--stats nil tla-tools--success nil tla-tools--violations nil
        tla-tools--outcome nil))

(defun tla-tools--update-mode-line ()
  "Show the running TLC checks in the mode line."
  (setq tla-tools--running (seq-filter #'buffer-live-p tla-tools--running))
  (setq tla-tools--mode-line
        (mapconcat (lambda (buffer)
                     (let ((distinct (plist-get (buffer-local-value 'tla-tools--stats buffer)
                                                :distinct)))
                       (propertize (format " TLC:%s %s"
                                           (file-name-base
                                            (or (buffer-local-value 'tla-tools--config buffer)
                                                (buffer-local-value 'tla-tools--spec buffer)))
                                           (if distinct (format "%s states" distinct) "starting"))
                                   'face 'compilation-mode-line-run)))
                   tla-tools--running ""))
  (unless (memq 'tla-tools--mode-line global-mode-string)
    (setq global-mode-string (append global-mode-string '(tla-tools--mode-line))))
  (force-mode-line-update t))

(defconst tla-tools--marker-regexp
  (rx "@!@!@" (or (seq "STARTMSG " (group (+ digit)) ":" (group (+ digit)))
                  (seq "ENDMSG " (+ digit)))
      " @!@!@" (? "\n"))
  "Regexp for the start and end markers of TLC tool-mode messages.")

(defun tla-tools--insert-tlc (text)
  "Insert TLC tool-mode output TEXT, reading the messages in it.
Messages nest, and markers can start mid-line."
  (let ((start 0))
    (while (string-match tla-tools--marker-regexp text start)
      (let ((before (substring text start (match-beginning 0)))
            (code (and (match-beginning 1) (string-to-number (match-string 1 text))))
            (class (and (match-beginning 2) (string-to-number (match-string 2 text)))))
        (setq start (match-end 0))
        (tla-tools--tlc-text before)
        (if code
            (push (list code class "") tla-tools--stack)
          (when-let* ((message (pop tla-tools--stack)))
            (if tla-tools--stack
                (tla-tools--tlc-text (nth 2 message))
              (apply #'tla-tools--tlc-message message))))))
    (tla-tools--tlc-text (substring text start))))

(defun tla-tools--tlc-text (text)
  "Add TEXT to the message being read, or insert it outside messages."
  (unless (string-empty-p text)
    (if tla-tools--stack
        (setf (nth 2 (car tla-tools--stack)) (concat (nth 2 (car tla-tools--stack)) text))
      (tla-tools--insert text))))

(defun tla-tools--parse-number (string)
  "Return the number in STRING, which may have thousands separators."
  (string-to-number (string-replace "," "" string)))

(defun tla-tools--tlc-message (code class text)
  "Handle the TLC message CODE of CLASS with TEXT."
  (pcase code
    ((or 2121 2264)                     ; The behavior up to this point is:
     (push (tla-tools-trace-create :error (car tla-tools--errors)) tla-tools--traces))
    ((or 2217 2122)                     ; A state, or the state a lasso returns to.
     (when-let* ((state (tla-tools--parse-state text (= code 2122))))
       (unless tla-tools--traces
         (push (tla-tools-trace-create) tla-tools--traces))
       (setf (tla-tools-trace-states (car tla-tools--traces))
             (append (tla-tools-trace-states (car tla-tools--traces)) (list state)))))
    ((or 2199 2200)                     ; Statistics, final and in progress.
     (when (string-match "\\([0-9,]+\\) states generated.*?\\([0-9,]+\\) distinct states found.*?\\([0-9,]+\\) states left" text)
       (setq tla-tools--stats
             (plist-put (plist-put (plist-put tla-tools--stats
                                              :generated (match-string 1 text))
                                   :distinct (match-string 2 text))
                        :left (match-string 3 text)))
       (tla-tools--update-mode-line)))
    (2194                               ; The depth of the complete state graph.
     (when (string-match "is \\([0-9,]+\\)" text)
       (setq tla-tools--stats (plist-put tla-tools--stats :depth (match-string 1 text)))))
    (2186                               ; Finished in TIME at ...
     (when (string-match "Finished in \\([^ ]+\\)" text)
       (setq tla-tools--stats (plist-put tla-tools--stats :time (match-string 1 text)))))
    (2193 (setq tla-tools--success t)))
  (when (and (= code 2110) (string-match "Invariant \\([^ \n]+\\) is violated" text))
    (push (match-string 1 text) tla-tools--violations))
  (when (and (= class 1) (not (memq code '(2121 2264))))
    (push (string-trim text) tla-tools--errors))
  (let ((text (if (string-suffix-p "\n" text) text (concat text "\n"))))
    (pcase class
      (1 (tla-tools--insert text 'compilation-error))
      (3 (tla-tools--insert text 'compilation-warning))
      (_ (tla-tools--insert text)))))

(defun tla-tools--parse-state (text back-to)
  "Parse the TLC state message TEXT; BACK-TO if it closes a lasso."
  (when (string-match
         (rx bos (group (+ digit)) ": " (? "Back to state: ") "<" (group (*? nonl))
             (? " line " (group (+ digit)) ", col " (group (+ digit))
                " to line " (group (+ digit)) ", col " (group (+ digit))
                " of module " (group (+ (not (any " >\n")))))
             ">" (* nonl) (? "\n"))
         text)
    (tla-tools-state-create
     :number (string-to-number (match-string 1 text))
     :action (match-string 2 text)
     :location (when (match-beginning 3)
                 (cons (match-string 7 text)
                       (mapcar (lambda (n) (string-to-number (match-string n text)))
                               '(3 4 5 6))))
     :back-to back-to
     :vars (tla-tools--parse-vars (string-trim-right (substring text (match-end 0)))))))

(defun tla-tools--parse-vars (text)
  "Parse the variables of a TLC state TEXT into (NAME . VALUE) pairs.
A single variable is \"x = 1\"; several are \"/\\ x = 1\" lines."
  (unless (string-empty-p text)
    (let ((conjunction (string-prefix-p "/\\ " text)))
      (delq nil
            (mapcar (lambda (chunk)
                      (when (string-match "\\`\\([^ \n]+\\) = \\(\\(?:.\\|\n\\)*\\)\\'" chunk)
                        (cons (match-string 1 chunk)
                              ;; Continuation lines are indented for the "/\ " prefix.
                              (if conjunction
                                  (replace-regexp-in-string "\n   " "\n" (match-string 2 chunk))
                                (match-string 2 chunk)))))
                    (if conjunction
                        (split-string (substring text 3) "\n/\\\\ ")
                      (list text)))))))

(defun tla-tools--tlc-arguments (args config file metadir)
  "Return the TLC arguments for the menu ARGS, CONFIG, FILE and METADIR."
  `("-tool" "-metadir" ,metadir "-config" ,config
    ,@(when-let* ((workers (transient-arg-value "--workers=" args)))
        (list "-workers" workers))
    ,@(when (member "--no-deadlock" args) '("-deadlock"))
    ,@(when (member "--continue" args) '("-continue"))
    ,@(when (member "--simulate" args) '("-simulate"))
    ,@(when-let* ((depth (transient-arg-value "--depth=" args)))
        (list "-depth" depth))
    ,@(when-let* ((extra (transient-arg-value "--tlc-args=" args)))
        (split-string-and-unquote extra))
    ,(file-name-nondirectory file)))

(defun tla-tools--verdict (expect status)
  "Return whether the TLC run that ended with STATUS found what EXPECT says.
The result is `expected', `unexpected', or nil if there is no EXPECT, it
cannot be read, or the run was stopped."
  (let ((violation (and expect (tla-tools--expected-violation expect))))
    (cond ((or (null expect) (eq violation t) (eq status 'stopped)) nil)
          ((if violation
               (member violation tla-tools--violations)
             (and tla-tools--success (null tla-tools--errors)))
           'expected)
          (t 'unexpected))))

(defun tla-tools--tlc-headline (status)
  "Return what the TLC run that ended with STATUS found, in one line."
  (cond ((eq status 'stopped) "Stopped")
        (tla-tools--errors
         (truncate-string-to-width
          (string-join (split-string
                        (replace-regexp-in-string
                         "This was probably caused by an error in the spec or model\\.\\|See the User Output or TLC Console for clues to what happened\\."
                         "" (car (last tla-tools--errors)))
                        "\n" t "[ \t]+")
                       " ")
          160 nil nil "…"))
        (tla-tools--success "No error found")
        ((eql status 0) "Finished")
        (t (format "TLC exited with status %s" status))))

(defun tla-tools--tlc-summary (status)
  "Return a summary of the TLC run that ended with STATUS."
  (let* ((stats tla-tools--stats)
         (numbers (string-join
                   (delq nil (list (when-let* ((d (plist-get stats :distinct)))
                                     (format "%s distinct states" d))
                                   (when-let* ((d (plist-get stats :depth)))
                                     (format "depth %s" d))
                                   (plist-get stats :time)))
                   ", ")))
    (concat (tla-tools--tlc-headline status)
            (if (string-empty-p numbers) "" (concat " (" numbers ")")))))

(defun tla-tools--run-tlc (file args config buffer)
  "Run TLC on FILE with ARGS and CONFIG, in BUFFER."
  (let ((metadir (make-temp-file "tlc-" t)))
    (tla-tools--start
     buffer (format "Checking file %s with %s" file (file-relative-name config (file-name-directory file)))
     (append (tla-tools--java-arguments (file-name-directory file)
                                        tla-tools-tlc-java-options "tlc2.TLC")
             (tla-tools--tlc-arguments args config file metadir))
     #'tla-tools--insert-tlc
     (lambda (status)
       (delete-directory metadir t)
       (setq tla-tools--running (delq (current-buffer) tla-tools--running))
       (tla-tools--update-mode-line)
       (let* ((summary (tla-tools--tlc-summary status))
              (expect (tla-tools-config-expect config))
              (verdict (tla-tools--verdict expect status))
              (failed (if verdict
                          (eq verdict 'unexpected)
                        (or tla-tools--errors (not (memq status '(0 stopped))))))
              (line (concat summary
                            (pcase verdict
                              ('expected ", as expected")
                              ('unexpected (format "; UNEXPECTED, expected %s" expect))
                              (_ "")))))
         (setq tla-tools--outcome (list :summary summary :status status
                                        :headline (tla-tools--tlc-headline status)
                                        :expect expect :verdict verdict))
         (tla-tools--insert (format "\nTLC: %s\n" line)
                            (if failed 'compilation-error 'success))
         (unless tla-tools--quiet
           (message "TLC %s: %s" (file-name-base config) line)
           (cond ((and tla-tools--traces tla-tools-show-trace)
                  (tla-tools-show-trace))
                 (failed (display-buffer (current-buffer)))))
         (when tla-tools--on-done
           (funcall tla-tools--on-done)))))
    (push buffer tla-tools--running)
    (tla-tools--update-mode-line)))

(defun tla-tools-check (&optional args)
  "Check the model of the current specification with TLC.
The config is the --config= in ARGS, the current config file, or the one
checked last; a specification with several configs asks which one.
ARGS are the arguments of `tla-tools-menu'.  With --translate, the
PlusCal algorithm, if there is one, is translated first."
  (interactive (list (transient-args 'tla-tools-menu)))
  (let* ((file (tla-tools--spec-file))
         (config (or (tla-tools--known-config file args)
                     (tla-tools--read-spec-config file))))
    (cond (config
           (tla-tools--save-buffers file)
           (tla-tools--check file config args))
          ((y-or-n-p (format "No config for %s; create one? " (file-name-base file)))
           (tla-tools-new-config))
          (t (user-error "TLC needs a configuration file")))))

(defun tla-tools-check-other (&optional args)
  "Choose a config of the current specification and check it with TLC.
ARGS are the arguments of `tla-tools-menu'."
  (interactive (list (transient-args 'tla-tools-menu)))
  (let* ((file (tla-tools--spec-file))
         (config (or (tla-tools--read-spec-config file)
                     (user-error "No config for %s" (file-name-base file)))))
    (tla-tools--save-buffers file)
    (tla-tools--check file config args)))

(defun tla-tools--check (file config args &optional quiet on-done)
  "Check FILE with TLC and CONFIG, with the menu ARGS.
With QUIET, do not show the output or trace.  Call ON-DONE in the
output buffer once the run has ended, or failed to start."
  (let ((buffer (tla-tools--output-buffer file config)))
    (puthash file config tla-tools--chosen-configs)
    (tla-tools--reset buffer (lambda ()
                               (tla-tools--save-buffers file)
                               (tla-tools--check file config args)))
    (with-current-buffer buffer
      (setq tla-tools--quiet quiet
            tla-tools--on-done on-done))
    (unless quiet
      (display-buffer buffer))
    (if (and (member "--translate" args) (tla-tools--has-algorithm-p file))
        (tla-tools--translate file args buffer
                              (lambda () (tla-tools--run-tlc file args config buffer))
                              (lambda ()
                                (setq tla-tools--outcome
                                      (list :summary "PlusCal translation failed" :status 'error
                                            :expect (tla-tools-config-expect config)
                                            :verdict (and (tla-tools-config-expect config)
                                                          'unexpected)))
                                (unless quiet (display-buffer buffer))
                                (when on-done (funcall on-done))))
      (tla-tools--run-tlc file args config buffer))
    buffer))

(defun tla-tools--stop-buffer (buffer)
  "Stop the tool running in BUFFER."
  (let ((process (get-buffer-process buffer)))
    (process-put process 'tla-tools-stopped t)
    (interrupt-process process)
    (run-at-time 3 nil (lambda ()
                         (when (process-live-p process)
                           (kill-process process))))))

(defun tla-tools-stop ()
  "Stop the tool running for the current buffer.
In a results buffer, stop checking all configs.  When several tools run
for the specification, ask which one to stop."
  (interactive)
  (if (derived-mode-p 'tla-tools-results-mode)
      (tla-tools-results-stop)
    (let* ((current (tla-tools--current-output))
           (running (if (and current (tla-tools--live-p current))
                        (list current)
                      (seq-filter #'tla-tools--live-p
                                  (tla-tools--spec-outputs (tla-tools--spec-file)))))
           (buffer (cond ((null running) (user-error "Nothing is running"))
                         ((null (cdr running)) (car running))
                         (t (get-buffer (completing-read "Stop: " (mapcar #'buffer-name running)
                                                         nil t))))))
      (tla-tools--stop-buffer buffer))))


;;;; Checking all configs

(defvar-local tla-tools--results nil
  "The config files of a results buffer, in order.")

(defvar-local tla-tools--results-root nil
  "The directory the config names of a results buffer are relative to.")

(defvar-local tla-tools--results-args nil
  "The `tla-tools-menu' arguments a results buffer checks with.")

(defvar-local tla-tools--results-skipped nil
  "The configs of a results buffer that checking all configs skips.")

(defvar-local tla-tools--results-queue nil
  "The configs of a results buffer waiting to be checked.")

(defvar-local tla-tools--results-current nil
  "The output buffer of the config a results buffer is checking.")

(defun tla-tools--running-p ()
  "Return non-nil if a tool runs for the current specification."
  (if (derived-mode-p 'tla-tools-results-mode)
      (or tla-tools--results-queue
          (and tla-tools--results-current (tla-tools--live-p tla-tools--results-current)))
    (when-let* ((file (ignore-errors (tla-tools--spec-file))))
      (seq-some #'tla-tools--live-p (tla-tools--spec-outputs file)))))

(defvar-local tla-tools--results-timer nil
  "The timer that redraws a results buffer while it checks.")

(defvar-local tla-tools--results-total 0
  "The number of configs the results buffer started checking.")

(defun tla-tools--result-config ()
  "Return the config file on the line at point in a results buffer."
  (tabulated-list-get-id))

(defun tla-tools--result-spec ()
  "Return the specification of the config at point in a results buffer."
  (when-let* ((config (or (tla-tools--result-config) (car tla-tools--results))))
    (tla-tools-config-spec config)))

(defun tla-tools--result-output (&optional config)
  "Return the output buffer of CONFIG, or of the config at point, or nil."
  (when-let* ((config (or config (tla-tools--result-config))))
    (get-buffer (tla-tools--output-name (tla-tools-config-spec config) config))))

(defun tla-tools--expect-label (expect)
  "Return EXPECT without its explanation in parentheses."
  (and expect (replace-regexp-in-string "[ \t]*(.*\\'" "" expect)))

(defun tla-tools--result-columns (config)
  "Return the result, states, time and summary of CONFIG, as strings."
  (let* ((output (tla-tools--result-output config))
         (outcome (and output (buffer-local-value 'tla-tools--outcome output)))
         (stats (and output (buffer-local-value 'tla-tools--stats output)))
         (result
          (cond ((member config tla-tools--results-queue) '("queued" shadow))
                ((and output (tla-tools--live-p output)) '("running" compilation-mode-line-run))
                (outcome
                 (pcase (plist-get outcome :verdict)
                   ('expected '("ok" success))
                   ('unexpected '("FAIL" error))
                   (_ (cond ((eq (plist-get outcome :status) 'stopped) '("stopped" warning))
                            ((or (buffer-local-value 'tla-tools--errors output)
                                 (not (eql (plist-get outcome :status) 0)))
                             '("error" error))
                            (t '("done" success))))))
                ((member config tla-tools--results-skipped) '("skipped" shadow))
                (t '("" nil)))))
    (list (propertize (car result) 'face (cadr result))
          (or (plist-get stats :distinct) "")
          (or (plist-get stats :time) "")
          (or (plist-get outcome :headline) (plist-get outcome :summary) ""))))

(defun tla-tools--results-entries ()
  "Return the `tabulated-list-entries' of the current results buffer."
  (mapcar (lambda (config)
            (pcase-let ((`(,result ,states ,time ,summary) (tla-tools--result-columns config)))
              (list config
                    (vector (file-relative-name config tla-tools--results-root)
                            (or (tla-tools--expect-label (tla-tools-config-expect config)) "")
                            result states time summary))))
          tla-tools--results))

(defun tla-tools--results-refresh (&optional buffer)
  "Redraw the results BUFFER, or the current one."
  (with-current-buffer (or buffer (current-buffer))
    (setq mode-line-process
          (when (tla-tools--running-p)
            `(":" (:propertize ,(format "run %d/%d"
                                        (- tla-tools--results-total
                                           (length tla-tools--results-queue))
                                        tla-tools--results-total)
                               face compilation-mode-line-run))))
    (tabulated-list-print t)))

(defun tla-tools--results-tally ()
  "Return a summary of the verdicts in the current results buffer."
  (let ((counts (make-hash-table :test #'equal)))
    (dolist (config tla-tools--results)
      (unless (member config tla-tools--results-skipped)
        (let ((result (substring-no-properties (car (tla-tools--result-columns config)))))
          (puthash result (1+ (gethash result counts 0)) counts))))
    (string-join (delq nil (mapcar (lambda (result)
                                     (when-let* ((n (gethash result counts)))
                                       (format "%d %s" n result)))
                                   '("ok" "FAIL" "error" "done" "stopped")))
                 ", ")))

(defun tla-tools--results-next (results)
  "Check the next queued config of the RESULTS buffer."
  (when (buffer-live-p results)
    (with-current-buffer results
      (setq tla-tools--results-current nil)
      (while (and (null tla-tools--results-current) tla-tools--results-queue)
        (let ((config (pop tla-tools--results-queue)))
          (condition-case err
              (setq tla-tools--results-current
                    (tla-tools--check (tla-tools-config-spec config) config
                                      tla-tools--results-args t
                                      (lambda () (tla-tools--results-next results))))
            (error (message "TLC %s: %s" (file-name-base config) (error-message-string err))))))
      (unless tla-tools--results-current
        (when (timerp tla-tools--results-timer)
          (cancel-timer tla-tools--results-timer))
        (setq tla-tools--results-timer nil)
        (message "TLC: %s" (tla-tools--results-tally)))
      (tla-tools--results-refresh))))

(defun tla-tools--results-start (configs)
  "Check CONFIGS one after another in the current results buffer."
  (when (tla-tools--running-p)
    (user-error "Still checking; stop it first"))
  (tla-tools--save-buffers (file-name-as-directory tla-tools--results-root))
  (setq tla-tools--results-queue configs
        tla-tools--results-total (length configs))
  (let ((results (current-buffer)))
    (setq tla-tools--results-timer
          (run-at-time 1 1 (lambda ()
                             (when (and (buffer-live-p results) (get-buffer-window results t))
                               (tla-tools--results-refresh results)))))
    (tla-tools--results-next results)))

(defun tla-tools--results-set-format ()
  "Make the Config and Expect columns of the results buffer fit."
  (let ((width (lambda (strings)
                 (1+ (apply #'max 6 (mapcar #'string-width strings))))))
    (setq tabulated-list-format
          (vector (list "Config" (funcall width (mapcar (lambda (config)
                                                          (file-relative-name
                                                           config tla-tools--results-root))
                                                        tla-tools--results))
                        t)
                  (list "Expect" (funcall width (mapcar (lambda (config)
                                                          (or (tla-tools--expect-label
                                                               (tla-tools-config-expect config))
                                                              ""))
                                                        tla-tools--results))
                        t)
                  '("Result" 8 t) '("States" 10 nil :right-align t) '("Time" 10 nil)
                  '("Summary" 0 nil)))
    (tabulated-list-init-header)))

(defun tla-tools--check-configs (name root configs args)
  "Check CONFIGS one after another with ARGS, in a results buffer for NAME.
Config names are shown relative to ROOT.  Configs in
`tla-tools-check-all-exclude' are skipped."
  (unless configs
    (user-error "No TLC configs in %s" name))
  (let ((exclude tla-tools-check-all-exclude)
        (buffer (get-buffer-create (format "*TLC results: %s*" name))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'tla-tools-results-mode)
        (tla-tools-results-mode))
      (when (tla-tools--running-p)
        (user-error "Still checking %s; stop it first" name))
      (setq default-directory root
            tla-tools--results configs
            tla-tools--results-root root
            tla-tools--results-args args
            tla-tools--results-skipped
            (seq-filter (lambda (config) (member (file-name-nondirectory config) exclude))
                        configs))
      (tla-tools--results-set-format)
      (tla-tools--results-start (seq-difference configs tla-tools--results-skipped)))
    (pop-to-buffer buffer)))

(defun tla-tools-check-all (&optional args)
  "Check all the configs of the current specification with TLC.
The results are listed in a table.  ARGS are the arguments of
`tla-tools-menu'; --config= is ignored."
  (interactive (list (transient-args 'tla-tools-menu)))
  (let ((file (tla-tools--spec-file)))
    (tla-tools--check-configs (file-name-base file) (file-name-directory file)
                              (tla-tools-spec-configs file)
                              (seq-remove (lambda (arg) (string-prefix-p "--config=" arg)) args))))

(defun tla-tools-check-directory (directory &optional args)
  "Check the TLC configs in DIRECTORY and its subdirectories.
Only configs that belong to a specification are checked.  ARGS are the
arguments of `tla-tools-menu'; --config= is ignored."
  (interactive (list (read-directory-name "Check the configs in: " nil nil t)
                     (transient-args 'tla-tools-menu)))
  (let* ((directory (file-name-as-directory (expand-file-name directory)))
         (configs (seq-filter #'tla-tools-config-spec
                              (directory-files-recursively
                               directory "\\.cfg\\'" nil
                               (lambda (dir)
                                 (not (string-match-p "\\`\\.\\|\\`node_modules\\'"
                                                      (file-name-nondirectory dir))))))))
    (tla-tools--check-configs (file-name-nondirectory (directory-file-name directory))
                              directory (sort configs)
                              (seq-remove (lambda (arg) (string-prefix-p "--config=" arg)) args))))

(defun tla-tools-results-stop ()
  "Stop checking the configs of this results buffer."
  (interactive)
  (setq tla-tools--results-queue nil)
  (if (and tla-tools--results-current (tla-tools--live-p tla-tools--results-current))
      (tla-tools--stop-buffer tla-tools--results-current)
    (tla-tools--results-next (current-buffer))))

(defun tla-tools-results-rerun-failed ()
  "Check again the configs whose result is FAIL, error or stopped."
  (interactive)
  (tla-tools--results-start
   (seq-filter (lambda (config)
                 (member (substring-no-properties (car (tla-tools--result-columns config)))
                         '("FAIL" "error" "stopped")))
               tla-tools--results)))

(defun tla-tools-results-rerun ()
  "Check all the configs of this results buffer again, except skipped ones."
  (interactive)
  (tla-tools--results-start (seq-difference tla-tools--results tla-tools--results-skipped)))

(defun tla-tools-results-check ()
  "Check the config at point, showing its output."
  (interactive)
  (let ((config (or (tla-tools--result-config) (user-error "No config here"))))
    (tla-tools--save-buffers config)
    (tla-tools--check (tla-tools-config-spec config) config tla-tools--results-args)))

(defun tla-tools-results-show-output ()
  "Show the output of the config at point."
  (interactive)
  (display-buffer (or (tla-tools--result-output) (user-error "Not checked yet"))))

(defun tla-tools-results-visit-config ()
  "Visit the config file at point."
  (interactive)
  (find-file-other-window (or (tla-tools--result-config) (user-error "No config here"))))

(defvar-keymap tla-tools-results-mode-map
  :doc "Keymap for `tla-tools-results-mode'."
  :parent tabulated-list-mode-map
  "RET" #'tla-tools-results-show-output
  "o" #'tla-tools-results-show-output
  "t" #'tla-tools-show-trace
  "e" #'tla-tools-results-visit-config
  "c" #'tla-tools-results-check
  "g" #'tla-tools-results-rerun-failed
  "G" #'tla-tools-results-rerun
  "k" #'tla-tools-results-stop
  "?" #'tla-tools-menu)

(define-derived-mode tla-tools-results-mode tabulated-list-mode "TLC results"
  "Mode for the results of checking many TLC configs.
Result is ok when TLC found what the config's Expect line says, FAIL
when it did not, and done or error for configs without one.

\\{tla-tools-results-mode-map}"
  (setq tabulated-list-format
        [("Config" 36 t) ("Expect" 30 t) ("Result" 8 t)
         ("States" 10 nil :right-align t) ("Time" 9 nil) ("Summary" 0 nil)])
  (setq tabulated-list-padding 1)
  (setq tabulated-list-entries #'tla-tools--results-entries)
  (add-hook 'kill-buffer-hook
            (lambda () (when (timerp tla-tools--results-timer)
                         (cancel-timer tla-tools--results-timer)))
            nil t)
  (tabulated-list-init-header))


;;;; Trace viewer

(defvar-local tla-tools--trace-index 0
  "The index of the trace shown in a trace buffer.")

(defvar-local tla-tools--trace-changed-only nil
  "Non-nil if the trace buffer hides the variables a state did not change.")

(defun tla-tools--fontify-value (value)
  "Return VALUE highlighted as a TLA+ expression, unless it is too long."
  (if (> (length value) tla-tools-trace-fontify-limit)
      value
    (with-current-buffer (get-buffer-create " *tla-tools-fontify*")
      (unless (derived-mode-p 'tla-ts-mode)
        (delay-mode-hooks (tla-ts-mode))
        ;; `font-lock-mode' refuses to start in hidden buffers, so set up
        ;; its defaults and fontify by hand.
        (font-lock-set-defaults))
      (erase-buffer)
      (insert "---- MODULE V ----\nV == ")
      (let ((start (point)))
        (insert value "\n====\n")
        (font-lock-fontify-region (point-min) (point-max))
        (let ((string (buffer-substring start (+ start (length value))))
              (pos 0))
          (while (< pos (length string))
            (let ((next (or (next-single-property-change pos 'face string) (length string))))
              (when-let* ((face (get-text-property pos 'face string)))
                (put-text-property pos next 'font-lock-face face string))
              (setq pos next)))
          (remove-text-properties 0 (length string) '(face nil) string)
          string)))))

(defun tla-tools--location-file (location)
  "Return the file of the trace LOCATION, (MODULE LINE COLUMN ...)."
  (expand-file-name (concat (car location) ".tla") (file-name-directory tla-tools--spec)))

(defun tla-tools--trace-heading (state)
  "Return the heading line of the trace STATE."
  (let ((location (tla-tools-state-location state)))
    (concat (propertize (format "%s %d" (if (tla-tools-state-back-to state) "Back to state" "State")
                                (tla-tools-state-number state))
                        'font-lock-face 'tla-tools-trace-heading)
            (propertize (concat "  " (tla-tools-state-action state))
                        'font-lock-face 'font-lock-function-name-face)
            (if location
                (propertize (format "  %s.tla:%d" (car location) (nth 1 location))
                            'font-lock-face 'shadow)
              ""))))

(defun tla-tools--render-trace ()
  "Draw the trace `tla-tools--trace-index' in the current trace buffer."
  (let* ((traces (reverse (buffer-local-value 'tla-tools--traces tla-tools--output)))
         (trace (nth tla-tools--trace-index traces))
         (inhibit-read-only t)
         previous)
    (erase-buffer)
    (when-let* ((error (tla-tools-trace-error trace)))
      (insert (propertize error 'font-lock-face 'compilation-error) "\n"))
    (insert (propertize (format "%s%d states%s\n\n"
                                (if (cdr traces)
                                    (format "Trace %d of %d, " (1+ tla-tools--trace-index)
                                            (length traces))
                                  "")
                                (length (tla-tools-trace-states trace))
                                (if tla-tools--trace-changed-only ", changed variables only" ""))
                        'font-lock-face 'shadow))
    (dolist (state (tla-tools-trace-states trace))
      (let ((start (point)))
        (insert (tla-tools--trace-heading state) "\n")
        (pcase-dolist (`(,name . ,value) (tla-tools-state-vars state))
          (let ((changed (and previous
                              (not (equal value (cdr (assoc name previous)))))))
            (when (or changed (not previous) (not tla-tools--trace-changed-only))
              (let ((line-start (point)))
                (insert (if changed "  * " "    ")
                        (propertize name 'font-lock-face
                                    (if changed 'tla-tools-trace-changed
                                      'font-lock-variable-name-face))
                        " = "
                        (replace-regexp-in-string
                         "\n" (concat "\n" (make-string (+ 7 (length name)) ?\s))
                         (tla-tools--fontify-value value))
                        "\n")
                (put-text-property line-start (point) 'tla-tools-var (cons name value))))))
        (insert "\n")
        (put-text-property start (point) 'tla-tools-state state)
        (unless (tla-tools-state-back-to state)
          (setq previous (tla-tools-state-vars state)))))
    (goto-char (point-min))))

(defvar-keymap tla-tools-trace-mode-map
  :doc "Keymap for `tla-tools-trace-mode'."
  :parent special-mode-map
  "n" #'tla-tools-trace-next
  "p" #'tla-tools-trace-previous
  "]" #'tla-tools-trace-next-trace
  "[" #'tla-tools-trace-previous-trace
  "RET" #'tla-tools-trace-visit
  "o" #'tla-tools-trace-display
  "TAB" #'tla-tools-trace-toggle
  "c" #'tla-tools-trace-toggle-changed
  "w" #'tla-tools-trace-copy-value
  "g" #'tla-tools-trace-refresh
  "?" #'tla-tools-trace-menu
  "h" #'tla-tools-trace-menu)

(define-derived-mode tla-tools-trace-mode special-mode "TLC trace"
  "Mode for a TLC error trace.
Each state lists the variables, marking with * those the step changed.

\\{tla-tools-trace-mode-map}"
  (setq-local outline-regexp "\\(?:State\\|Back to state\\) [0-9]+")
  (setq-local outline-level (lambda () 1))
  (outline-minor-mode 1)
  (setq truncate-lines t))

(defun tla-tools-show-trace ()
  "Show the latest TLC error trace of the current config or specification."
  (interactive)
  (let ((output (tla-tools--current-output)))
    (unless (and output (buffer-local-value 'tla-tools--traces output))
      (user-error "No error trace%s"
                  (if output (concat " in " (buffer-name output)) "")))
    (let* ((spec (buffer-local-value 'tla-tools--spec output))
           (config (buffer-local-value 'tla-tools--config output))
           (buffer (get-buffer-create (format "*TLC trace: %s*" (file-name-base (or config spec))))))
      (with-current-buffer buffer
        (tla-tools-trace-mode)
        (setq tla-tools--spec spec
              tla-tools--config config
              tla-tools--output output
              default-directory (file-name-directory spec)
              tla-tools--trace-index 0)
        (tla-tools--render-trace))
      (display-buffer buffer))))

(defun tla-tools-trace-refresh ()
  "Draw the trace again, keeping the current state in view."
  (interactive)
  (let ((state (tla-tools--trace-state-at-point)))
    (tla-tools--render-trace)
    (when state
      (tla-tools--trace-goto (tla-tools-state-number state)
                             (tla-tools-state-back-to state)))))

(defun tla-tools--trace-state-at-point ()
  "Return the trace state at point."
  (or (get-text-property (point) 'tla-tools-state)
      (user-error "No state here")))

(defun tla-tools--trace-goto (number back-to)
  "Move to the heading of state NUMBER, or of the lasso if BACK-TO."
  (goto-char (point-min))
  (let (found)
    (while (and (not found) (outline-next-heading))
      (let ((state (get-text-property (point) 'tla-tools-state)))
        (setq found (and state (= (tla-tools-state-number state) number)
                         (eq (tla-tools-state-back-to state) back-to)))))))

(defun tla-tools-trace-next (n)
  "Move to the next N states."
  (interactive "p")
  (outline-next-heading)
  (when (> n 1) (outline-forward-same-level (1- n))))

(defun tla-tools-trace-previous (n)
  "Move to the previous N states."
  (interactive "p")
  (if (outline-on-heading-p) (outline-previous-heading) (outline-back-to-heading))
  (when (> n 1) (outline-backward-same-level (1- n))))

(defun tla-tools--trace-switch (delta)
  "Show the trace DELTA traces away from the current one."
  (let* ((count (length (buffer-local-value 'tla-tools--traces tla-tools--output)))
         (index (+ tla-tools--trace-index delta)))
    (unless (< -1 index count)
      (user-error "No %s trace" (if (> delta 0) "next" "previous")))
    (setq tla-tools--trace-index index)
    (tla-tools--render-trace)))

(defun tla-tools-trace-next-trace ()
  "Show the next error trace of the run."
  (interactive)
  (tla-tools--trace-switch 1))

(defun tla-tools-trace-previous-trace ()
  "Show the previous error trace of the run."
  (interactive)
  (tla-tools--trace-switch -1))

(defun tla-tools--trace-show-location (select)
  "Show the source of the action of the state at point; SELECT its window."
  (let* ((state (tla-tools--trace-state-at-point))
         (location (or (tla-tools-state-location state)
                       (user-error "%s has no source location" (tla-tools-state-action state))))
         (buffer (find-file-noselect (tla-tools--location-file location)))
         (window (display-buffer buffer '(nil (inhibit-same-window . t)))))
    (with-selected-window window
      (pcase-let ((`(,_ ,line ,column ,end-line ,end-column) location))
        (let ((start (progn (goto-char (point-min)) (forward-line (1- line))
                            (forward-char (1- column)) (point)))
              (end (progn (goto-char (point-min)) (forward-line (1- end-line))
                          (forward-char end-column) (point))))
          (goto-char start)
          (pulse-momentary-highlight-region start end))))
    (when select (select-window window))))

(defun tla-tools-trace-visit ()
  "Go to the source of the action of the state at point."
  (interactive)
  (tla-tools--trace-show-location t))

(defun tla-tools-trace-display ()
  "Show the source of the action of the state at point in another window."
  (interactive)
  (tla-tools--trace-show-location nil))

(defun tla-tools-trace-toggle ()
  "Fold or unfold the variables of the state at point."
  (interactive)
  (save-excursion
    (outline-back-to-heading)
    (if (outline-invisible-p (line-end-position))
        (outline-show-entry)
      (outline-hide-entry))))

(defun tla-tools-trace-toggle-changed ()
  "Toggle showing only the variables each state changed."
  (interactive)
  (setq tla-tools--trace-changed-only (not tla-tools--trace-changed-only))
  (tla-tools-trace-refresh))

(defun tla-tools-trace-copy-value ()
  "Copy the value of the variable at point."
  (interactive)
  (let ((var (or (get-text-property (point) 'tla-tools-var)
                 (user-error "No variable here"))))
    (kill-new (cdr var))
    (message "Copied the value of %s" (car var))))

(transient-define-prefix tla-tools-trace-menu ()
  "Commands for a TLC error trace."
  [["Move"
    ("n" "Next state" tla-tools-trace-next :transient t)
    ("p" "Previous state" tla-tools-trace-previous :transient t)
    ("]" "Next trace" tla-tools-trace-next-trace :transient t)
    ("[" "Previous trace" tla-tools-trace-previous-trace :transient t)]
   ["Show"
    ("RET" "Visit action" tla-tools-trace-visit)
    ("o" "Display action" tla-tools-trace-display :transient t)
    ("TAB" "Fold state" tla-tools-trace-toggle :transient t)
    ("c" "Changed variables only" tla-tools-trace-toggle-changed :transient t)]
   ["Other"
    ("w" "Copy value" tla-tools-trace-copy-value)
    ("O" "TLC output" tla-tools-show-output)
    ("q" "Quit trace" quit-window)]])


;;;; TLC configuration files

(defconst tla-cfg-keywords
  '("CONSTANT" "CONSTANTS" "INIT" "NEXT" "SPECIFICATION" "INVARIANT" "INVARIANTS"
    "PROPERTY" "PROPERTIES" "CONSTRAINT" "CONSTRAINTS" "ACTION_CONSTRAINT"
    "ACTION_CONSTRAINTS" "SYMMETRY" "VIEW" "CHECK_DEADLOCK" "POSTCONDITION" "ALIAS")
  "The keywords of TLC configuration files.")

(defconst tla-cfg--assignment-regexp
  "^[ \t]*\\(?:CONSTANTS?[ \t]+\\)?\\([[:alpha:]_][[:alnum:]_]*\\)[ \t]*\\(?:=\\|<-\\)"
  "Regexp for a constant assignment or substitution; group 1 is the name.")

(defconst tla-cfg--operator-keywords
  '("INIT" "NEXT" "SPECIFICATION" "INVARIANT" "INVARIANTS" "PROPERTY" "PROPERTIES"
    "CONSTRAINT" "CONSTRAINTS" "ACTION_CONSTRAINT" "ACTION_CONSTRAINTS" "SYMMETRY"
    "VIEW" "POSTCONDITION" "ALIAS")
  "The config keywords followed by names of definitions.")

(defvar tla-cfg-mode-font-lock-keywords
  `((,(regexp-opt tla-cfg-keywords 'words) . font-lock-keyword-face)
    (,(regexp-opt '("TRUE" "FALSE") 'words) . font-lock-constant-face)
    (,tla-cfg--assignment-regexp 1 font-lock-variable-name-face))
  "Font lock keywords for `tla-cfg-mode'.")

(defun tla-cfg--section (pos)
  "Return the config keyword whose section POS is in, or nil."
  (save-excursion
    (goto-char pos)
    (let ((regexp (regexp-opt tla-cfg-keywords 'symbols))
          section)
      (while (and (null section) (re-search-backward regexp nil t))
        (unless (nth 8 (syntax-ppss))
          (setq section (match-string-no-properties 0))))
      section)))

(defun tla-cfg--spec-names (spec)
  "Return the names SPEC defines and imports, as (NAME KIND MODULE) lists.
A buffer visiting SPEC is used as it is, unsaved changes included."
  (pcase-let ((`(,defs ,imports)
               (if-let* ((buffer (find-buffer-visiting spec))
                         ((eq (buffer-local-value 'major-mode buffer) 'tla-ts-mode)))
                   (with-current-buffer buffer (tla-ts-mode--buffer-module))
                 (tla-ts-mode--file-module spec))))
    (append (cl-loop for (name kind) in defs
                     unless (memq kind tla-ts-mode--pcal-only-kinds)
                     collect (list name kind nil))
            (tla-ts-mode--module-exports imports (file-name-directory spec)))))

(defun tla-cfg--assigned-constants (beg)
  "Return the constants the config assigns, except the one at BEG."
  (save-excursion
    (goto-char (point-min))
    (let (names)
      (while (re-search-forward tla-cfg--assignment-regexp nil t)
        (unless (or (= (match-beginning 1) beg) (nth 8 (syntax-ppss (match-beginning 1))))
          (push (match-string-no-properties 1) names)))
      names)))

(defun tla-cfg--completion-candidates (beg)
  "Return the completion candidates for the word at BEG in a config.
They have the text properties of `tla-ts-mode--completion-candidates'."
  (let* ((before (buffer-substring-no-properties (line-beginning-position) beg))
         (first-word (string-blank-p before))
         (section (tla-cfg--section beg))
         (spec (and buffer-file-name (tla-tools-config-spec buffer-file-name)))
         (names (and spec (tla-cfg--spec-names spec)))
         (seen (make-hash-table :test #'equal))
         candidates)
    (cl-labels ((add (name kind &optional module)
                  (unless (gethash name seen)
                    (puthash name t seen)
                    (push (propertize name 'tla-ts-mode-kind kind 'tla-ts-mode-module module)
                          candidates)))
                (add-names (kinds &optional exclude)
                  ;; Standard module operators (Len, Cardinality...) are
                  ;; only useful as substitutions.
                  (let ((standard (not (string-match-p "<-[ \t]*\\'" before))))
                    (pcase-dolist (`(,name ,kind ,module) names)
                      (when (and (memq kind kinds) (not (member name exclude))
                                 (not (and standard
                                           (assoc module tla-ts-mode--standard-modules))))
                        (add name kind module))))))
      (cond
       ;; A substitution: N <- Op.
       ((string-match-p "<-[ \t]*\\'" before) (add-names '(operator)))
       ;; A value: N = 3, N = {a, b}.
       ((string-match-p "=[ \t]*\\'\\|[{,][ \t]*\\'" before))
       ((member section '("CONSTANT" "CONSTANTS"))
        (add-names '(constant) (tla-cfg--assigned-constants beg)))
       ((member section tla-cfg--operator-keywords) (add-names '(operator)))
       ((equal section "CHECK_DEADLOCK")
        (unless first-word
          (add "TRUE" 'keyword)
          (add "FALSE" 'keyword))))
      (when first-word
        (dolist (keyword tla-cfg-keywords)
          (add keyword 'keyword))))
    (nreverse candidates)))

(defun tla-cfg-completion-at-point ()
  "Complete the keyword or name at point in a TLC config.
After CONSTANTS, offer the specification's constants that the config
does not assign yet; after INIT, INVARIANT, PROPERTY and the like, and
after <-, its definitions and those of the modules it imports; at the
start of a line, the config keywords."
  (let* ((beg (save-excursion (skip-chars-backward "[:alnum:]_") (point)))
         (end (save-excursion (skip-chars-forward "[:alnum:]_") (point))))
    (unless (or (nth 8 (save-excursion (syntax-ppss beg)))
                (string-match-p "\\`[0-9]" (buffer-substring-no-properties beg end)))
      (let (candidates)
        (list beg end
              (lambda (string pred action)
                (complete-with-action
                 action
                 (or candidates (setq candidates (tla-cfg--completion-candidates beg)))
                 string pred))
              :exclusive 'no
              :annotation-function #'tla-ts-mode--completion-annotation
              :company-kind #'tla-ts-mode--completion-kind)))))

(defvar-keymap tla-cfg-mode-map
  :doc "Keymap for `tla-cfg-mode'."
  "C-j" #'newline-and-indent)

;;;###autoload
(define-derived-mode tla-cfg-mode prog-mode "TLC-Config"
  "Major mode for TLC configuration files."
  :syntax-table tla-ts-mode--syntax-table
  (setq-local syntax-propertize-function #'tla-ts-mode--syntax-propertize)
  (setq-local comment-start "\\* ")
  (setq-local comment-start-skip "\\\\\\*+[ \t]*\\|(\\*+[ \t]*")
  (setq-local font-lock-defaults '(tla-cfg-mode-font-lock-keywords))
  (add-hook 'completion-at-point-functions #'tla-cfg-completion-at-point nil t)
  (add-hook 'xref-backend-functions #'tla-cfg-xref-backend nil t)
  (tla-tools-mode 1))

(defun tla-tools--config-text (file)
  "Return a TLC configuration for the specification in FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (delay-mode-hooks (tla-ts-mode))
    (let* ((definitions (tla-ts-mode--definitions (treesit-buffer-root-node 'tlaplus) t))
           (names (lambda (kind) (cl-loop for (name k) in definitions
                                          when (eq k kind) collect name)))
           (operators (funcall names 'operator))
           (constants (funcall names 'constant))
           (invariants (seq-filter (lambda (name)
                                     (string-match-p "\\`\\(?:TypeOK\\|TypeInv\\|Inv\\)\\|Invariant\\'"
                                                     name))
                                   operators)))
      (concat
       (format "\\* TLC configuration for %s\n\n" (file-name-nondirectory file))
       (if constants
           (concat "CONSTANTS\n"
                   (mapconcat (lambda (name) (format "    %s = \n" name)) constants "")
                   "\n")
         "")
       (cond ((member "Spec" operators) "SPECIFICATION Spec\n")
             (t (format "INIT %s\nNEXT %s\n"
                        (if (member "Init" operators) "Init" "")
                        (if (member "Next" operators) "Next" ""))))
       (mapconcat (lambda (name) (format "INVARIANT %s\n" name)) invariants "")
       (if (member "Termination" operators) "\\* PROPERTY Termination\n" "")
       "\\* CHECK_DEADLOCK FALSE\n"))))

(defun tla-tools-new-config ()
  "Create a TLC configuration for the current specification.
It names Spec, or Init and Next, the constants, and the operators that
look like invariants.  Fill in the constant values before checking.
The file is Spec.cfg; when the specification has configs, ask for the
name, which must start with the specification's."
  (interactive)
  (let* ((file (tla-tools--spec-file))
         (base (file-name-base file))
         (config (if (tla-tools-spec-configs file)
                     (let ((name (read-string "New config: " base)))
                       (unless (string-prefix-p base name)
                         (user-error "The name must start with %s" base))
                       (expand-file-name (concat (file-name-sans-extension name) ".cfg")
                                         (file-name-directory file)))
                   (concat (file-name-sans-extension file) ".cfg")))
         (create (or (not (file-exists-p config))
                     (y-or-n-p (format "Replace %s? " (file-name-nondirectory config))))))
    (when create
      (tla-tools--save-buffers file))
    (pop-to-buffer (find-file-noselect config))
    (when create
      (erase-buffer)
      (insert (tla-tools--config-text file))
      (goto-char (point-min))
      (if (re-search-forward "^    [^ ]+ = $" nil t)
          (message "Fill in the constant values, then save")
        (goto-char (point-min))))))


;;;; Checking config files

;; TLC reads the config and checks it against the specification before
;; it computes the initial states, so a check stops TLC there.

(defconst tla-tools--config-checked-regexp
  (concat "STARTMSG " (regexp-opt '("2189" "2190" "2193" "2200")) ":")
  "Regexp for the TLC messages that show it has accepted the config.
Computing initial states, finished them, success, and progress.")

(defconst tla-tools--config-check-timeout 30
  "Seconds after which a config check stops TLC.
TLC can take long to evaluate constants and ASSUME before it would stop.")

(defun tla-tools--config-check-filter (process text)
  "Collect TLC's output TEXT, and stop PROCESS once it accepts the config."
  (let ((from (max 0 (- (length (process-get process 'output)) 40))))
    (process-put process 'output (concat (process-get process 'output) text))
    ;; Search from before TEXT: a marker can be split between chunks.
    (when (string-match-p tla-tools--config-checked-regexp (process-get process 'output) from)
      (delete-process process))))

(defun tla-tools--tlc-messages (output)
  "Return the complete TLC tool-mode messages in OUTPUT as (CODE CLASS TEXT).
They are in the order they end; a message keeps only its own text, not
that of messages nested in it."
  (let ((start 0) messages stack)
    (while (string-match tla-tools--marker-regexp output start)
      (let ((text (substring output start (match-beginning 0))))
        (when stack
          (setf (nth 2 (car stack)) (concat (nth 2 (car stack)) text)))
        (setq start (match-end 0))
        (if (match-beginning 1)
            (push (list (string-to-number (match-string 1 output))
                        (string-to-number (match-string 2 output))
                        "")
                  stack)
          (when stack (push (pop stack) messages)))))
    (nreverse messages)))

(defun tla-tools--config-name-position (name)
  "Return the position of the name matching regexp NAME in the current
config, outside comments."
  (save-excursion
    (goto-char (point-min))
    (cl-loop while (re-search-forward (concat "\\_<" name "\\_>") nil t)
             unless (nth 8 (save-excursion (syntax-ppss (match-beginning 0))))
             return (match-beginning 0))))

(defun tla-tools--config-error-position (message)
  "Return the position in the current config that TLC MESSAGE is about.
It is the line the message names, else the name it says is undefined
or unknown, else a missing constant's CONSTANT keyword, else nil."
  (cond
   ((string-match "at line \\([0-9]+\\)" message)
    (save-excursion
      (goto-char (point-min))
      (forward-line (1- (string-to-number (match-string 1 message))))
      (point)))
   ((and (or (string-match "undefined identifier \\([^ \n.]+\\)" message)
             (string-match "\\`The [a-z ]+ \\([^ \n]+\\) specified in the configuration file"
                           message))
         (tla-tools--config-name-position (regexp-quote (match-string 1 message)))))
   ((string-match-p "\\`The constant parameter .* is not assigned" message)
    (tla-tools--config-name-position "CONSTANTS?"))))

(defun tla-tools--config-missing-values ()
  "Return the constants in the current config whose value is missing.
Each is (POSITION NAME OPERATOR), where OPERATOR is = or <-."
  (save-excursion
    (goto-char (point-min))
    (let ((keyword (concat "\\(?:" (regexp-opt tla-cfg-keywords 'symbols) "\\|\\'\\)"))
          missing)
      (while (re-search-forward tla-cfg--assignment-regexp nil t)
        (let ((name (match-beginning 1))
              (text (match-string-no-properties 1))
              (operator (string-trim (buffer-substring-no-properties (match-end 1) (point)))))
          (unless (nth 8 (save-excursion (syntax-ppss name)))
            (forward-comment (buffer-size))
            (when (looking-at keyword)
              (push (list name text operator) missing)))))
      (nreverse missing))))

(defun tla-tools--config-flycheck-errors (output checker)
  "Return the CHECKER errors for the TLC OUTPUT of a check of the current config."
  (let* ((messages (tla-tools--tlc-messages output))
         (errors (seq-filter (lambda (m) (or (= (nth 1 m) 1) (= (car m) 5006))) messages)))
    ;; 1000 only says TLC threw: the 5006 in it says where.
    (when (assq 5006 errors)
      (setq errors (seq-remove (lambda (m) (= (car m) 1000)) errors)))
    (cond
     ;; TLC reads the next keyword as the value, so its errors are about
     ;; the config it misread.
     ((when-let* ((missing (tla-tools--config-missing-values)))
        (mapcar (pcase-lambda (`(,pos ,name ,operator))
                   (save-excursion
                     (goto-char pos)
                     (flycheck-error-new-at
                      (line-number-at-pos) (1+ (current-column)) 'error
                      (format (if (equal operator "<-") "No definition substituted for %s"
                                "No value for %s")
                              name)
                      :end-column (+ 1 (current-column) (length name))
                      :checker checker :buffer (current-buffer))))
                missing)))
     ((assq 3002 messages)              ; Parsing or semantic analysis failed.
      (list (flycheck-error-new-at
             1 nil 'error
             (format "%s does not parse; check it with SANY"
                     (file-name-nondirectory (tla-tools-config-spec buffer-file-name)))
             :checker checker :buffer (current-buffer))))
     (t (tla-tools--config-flycheck-errors-1 errors checker)))))

(defun tla-tools--config-flycheck-errors-1 (messages checker)
  "Return the CHECKER errors for the TLC error MESSAGES about the current config."
  (mapcar
   (lambda (m)
     (let* ((text (string-join (split-string (nth 2 m) "\n" t "[ \t]+") " "))
            (pos (or (tla-tools--config-error-position text) (point-min))))
       ;; The error is shown at the line.
       (setq text (replace-regexp-in-string
                   "\\`TLC found an error in the configuration file at line [0-9]+ " "" text))
       (save-excursion
         (goto-char pos)
         (flycheck-error-new-at
          (line-number-at-pos) (1+ (current-column)) 'error text
          :end-column (and (looking-at "\\_<[^ \t\n]+")
                           (1+ (- (match-end 0) (line-beginning-position))))
          :checker checker :buffer (current-buffer)))))
   messages))

(defun tla-tools--config-flycheck-start (checker callback)
  "Check the current config with TLC for CHECKER, then call CALLBACK.
The unsaved buffer text is checked, against the saved specification."
  (let* ((buffer (current-buffer))
         (spec (tla-tools-config-spec buffer-file-name))
         (dir (make-temp-file "tla-tools-config" t))
         (config (expand-file-name (file-name-nondirectory buffer-file-name) dir))
         (default-directory (file-name-directory spec))
         process)
    (let ((coding-system-for-write 'utf-8-unix))
      (write-region nil nil config nil 'silent))
    (setq process
          (make-process
           :name "tla-tools-config-check"
           :command `(,tla-tools-java
                      ,@(tla-tools--java-arguments default-directory nil "tlc2.TLC")
                      "-tool" "-workers" "1" "-metadir" ,(expand-file-name "states" dir)
                      "-config" ,config ,(file-name-nondirectory spec))
           :connection-type 'pipe
           :noquery t
           :filter #'tla-tools--config-check-filter
           :sentinel (lambda (process _event)
                       (unless (process-live-p process)
                         (when-let* ((timer (process-get process 'timer))) (cancel-timer timer))
                         (ignore-errors (delete-directory dir t))
                         (when (buffer-live-p buffer)
                           (if (process-get process 'timed-out)
                               (funcall callback 'errored
                                        (format "TLC did not read the config within %d s"
                                                tla-tools--config-check-timeout))
                             (condition-case err
                                 (funcall callback 'finished
                                          (with-current-buffer buffer
                                            (tla-tools--config-flycheck-errors
                                             (process-get process 'output) checker)))
                               (error (funcall callback 'errored (error-message-string err))))))))))
    (process-put process 'output "")
    (process-put process 'timer
                 (run-at-time tla-tools--config-check-timeout nil
                              (lambda ()
                                (when (process-live-p process)
                                  (process-put process 'timed-out t)
                                  (delete-process process)))))
    process))

(with-eval-after-load 'flycheck
  (flycheck-define-generic-checker 'tla-tlc-config
    "Check a TLC config file against its specification with TLC.
TLC stops once it has read the config, before it checks the model."
    :start #'tla-tools--config-flycheck-start
    :interrupt (lambda (_checker process) (when (processp process) (delete-process process)))
    :modes '(tla-cfg-mode)
    :predicate (lambda () (and tla-tools-flycheck-configs
                               buffer-file-name tla-tools-jar (file-exists-p tla-tools-jar)
                               (tla-tools-config-spec buffer-file-name))))
  (add-to-list 'flycheck-checkers 'tla-tlc-config))


;;;; Menu

(defun tla-tools--read-config (prompt _initial-input _history)
  "Read a config of the current specification with PROMPT."
  (let ((file (tla-tools--spec-file)))
    (file-name-nondirectory
     (or (tla-tools--read-spec-config file prompt)
         (user-error "No config for %s" (file-name-base file))))))

(defun tla-tools--menu-description ()
  "Return the heading of `tla-tools-menu'."
  (let* ((file (ignore-errors (tla-tools--spec-file)))
         (config (and file (tla-tools--known-config file nil))))
    (concat (propertize "TLA+ " 'face 'transient-heading)
            (if file (propertize (file-name-nondirectory file) 'face 'transient-value) "")
            (if config
                (concat (propertize "  config " 'face 'transient-heading)
                        (propertize (file-name-nondirectory config) 'face 'transient-value))
              "")
            (if (tla-tools--running-p) (propertize "  running" 'face 'compilation-mode-line-run) ""))))

;;;###autoload (autoload 'tla-tools-menu "tla-tools" nil t)
(transient-define-prefix tla-tools-menu ()
  "Run SANY, the PlusCal translator or TLC on the current specification."
  :value (lambda () tla-tools-default-arguments)
  [:description tla-tools--menu-description
   ["TLC"
    ("-c" "Config file" "--config=" :reader tla-tools--read-config :unsavable t)
    ("-w" "Workers" "--workers=" :prompt "Workers (a number, or auto): ")
    ("-d" "No deadlock check" "--no-deadlock")
    ("-k" "Continue after violations" "--continue")
    ("-s" "Simulate" "--simulate")
    ("-D" "Simulation depth" "--depth=" :reader transient-read-number-N+)
    ("-x" "Extra TLC arguments" "--tlc-args=")]
   ["PlusCal"
    ("-t" "Translate before checking" "--translate")
    ("-f" "Fairness" "--fairness=" :choices ("wf" "sf" "wfNext" "nof"))
    ("-T" "Termination" "--termination")
    ("-l" "Add missing labels" "--label")]]
  [["Model"
    ("c" "Check" tla-tools-check)
    ("C" "Check config…" tla-tools-check-other)
    ("a" "Check all configs" tla-tools-check-all)
    ("A" "Check directory…" tla-tools-check-directory)
    ("k" "Stop" tla-tools-stop :inapt-if-not tla-tools--running-p)
    ("n" "New config file" tla-tools-new-config)]
   ["Specification"
    ("p" "Parse with SANY" tla-tools-parse)
    ("t" "Translate PlusCal" tla-tools-translate)
    ("=" tla-ts-mode-reindent
     :description (lambda () (if (use-region-p) "Reindent region" "Reindent buffer"))
     :if (lambda () (derived-mode-p 'tla-ts-mode)))
    ("u" "Unicode view" tla-ts-mode-pretty-print
     :if (lambda () (and (derived-mode-p 'tla-ts-mode)
                         (not (derived-mode-p 'tla-ts-pretty-mode)))))]
   ["Results"
    ("o" "Output" tla-tools-show-output)
    ("e" "Error trace" tla-tools-show-trace)]])


;;;; Minor mode

(defvar-keymap tla-tools-mode-map
  :doc "Keymap for `tla-tools-mode'."
  "C-c C-c" #'tla-tools-menu)

;;;###autoload
(define-minor-mode tla-tools-mode
  "Minor mode to run the TLA+ tools from a specification or TLC config.
\\<tla-tools-mode-map>\\[tla-tools-menu] opens `tla-tools-menu'.  With
`tla-tools-flycheck', specifications are checked with SANY, and with
`tla-tools-flycheck-configs', config files with TLC."
  :keymap tla-tools-mode-map
  (when (and tla-tools-mode tla-tools-flycheck
             (or (derived-mode-p 'tla-ts-mode)
                 (and tla-tools-flycheck-configs (derived-mode-p 'tla-cfg-mode)))
             (require 'flycheck nil t))
    (setq-local flycheck-tla-sany-executable tla-tools-java)
    (setq-local flycheck-check-syntax-automatically tla-tools-flycheck-check-on)
    (flycheck-mode 1)))

(provide 'tla-tools)
;;; tla-tools.el ends here
