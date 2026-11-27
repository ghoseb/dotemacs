;;; tla-ts-mode.el --- Tree-sitter mode for TLA+ and PlusCal  -*- lexical-binding: t -*-

;;; Commentary:

;; Major mode for TLA+ specifications, with PlusCal algorithms in comments,
;; using the tree-sitter-tlaplus grammar.  The highlighting rules follow the
;; grammar's own queries/highlights.scm at the pinned commit.
;;
;; Install the grammar with M-x treesit-install-language-grammar RET tlaplus.

;;; Code:

(require 'treesit)
(eval-when-compile (require 'cl-lib) (require 'rx))

(add-to-list 'treesit-language-source-alist
             '(tlaplus "https://github.com/tlaplus-community/tree-sitter-tlaplus"
                       :commit "add40814fda369f6efd989977b2c498aaddde984"))

(defgroup tla-ts nil
  "Major mode for TLA+ specifications."
  :group 'languages)

(defcustom tla-ts-mode-indent-offset 2
  "Number of spaces for each indentation step in `tla-ts-mode'."
  :type 'natnum
  :safe 'natnump)

(defvar tla-ts-mode--syntax-table
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?_ "_" table)
    (modify-syntax-entry ?' "_" table)          ; primed variables: x'
    (modify-syntax-entry ?\\ "." table)
    ;; (* block comments *), which nest.  \* line comments are marked by
    ;; `tla-ts-mode--syntax-propertize', since both start with `*'.
    (modify-syntax-entry ?\( "()1n" table)
    (modify-syntax-entry ?* ". 23n" table)
    (modify-syntax-entry ?\) ")(4n" table)
    (modify-syntax-entry ?\n "> b" table)
    (dolist (c '(?+ ?- ?= ?< ?> ?/ ?& ?| ?~ ?# ?@ ?% ?^ ?: ?. ?!))
      (modify-syntax-entry c "." table))
    table)
  "Syntax table for `tla-ts-mode'.")

(defun tla-ts-mode--syntax-propertize (start end)
  "Mark \\* line comments between START and END."
  (goto-char start)
  (funcall (syntax-propertize-rules
            ((rx (group "\\") "*")
             (1 (unless (nth 8 (save-excursion (syntax-ppss (match-beginning 0))))
                  (string-to-syntax "< b")))))
           (point) end))

(defvar tla-ts-mode--keywords
  '("ACTION" "ASSUME" "ASSUMPTION" "AXIOM" "BY" "CASE" "CHOOSE" "CONSTANT"
    "CONSTANTS" "COROLLARY" "DEF" "DEFINE" "DEFS" "ELSE" "EXCEPT" "EXTENDS"
    "HAVE" "HIDE" "IF" "IN" "INSTANCE" "LAMBDA" "LEMMA" "LET" "LOCAL" "MODULE"
    "NEW" "OBVIOUS" "OMITTED" "ONLY" "OTHER" "PICK" "PROOF" "PROPOSITION"
    "PROVE" "QED" "RECURSIVE" "SF_" "STATE" "SUFFICES" "TAKE" "TEMPORAL" "THEN"
    "THEOREM" "USE" "VARIABLE" "VARIABLES" "WF_" "WITH" "WITNESS"
    ;; Word operators, which the grammar parses as operator symbols.
    (domain) (enabled) (powerset) (unchanged) (union)
    (address) (all_map_to) (assign) (case_arrow) (case_box) (def_eq) (exists)
    (forall) (gets) (label_as) (maps_to) (set_in) (temporal_exists)
    (temporal_forall))
  "TLA+ keywords.")

(defvar tla-ts-mode--pcal-keywords
  '("algorithm" "assert" "await" "begin" "call" "define" "do" "either"
    "else" "elsif" "end" "fair" "goto" "if" "macro" "or" "print"
    "procedure" "process" "variable" "variables" "when" "while" "with"
    "then"
    (pcal_algorithm_start) (pcal_end_either) (pcal_end_if) (pcal_end_while)
    (pcal_end_with) (pcal_return) (pcal_skip))
  "PlusCal keywords.")

(defvar tla-ts-mode--font-lock-settings
  (treesit-font-lock-rules
   ;; Earlier rules win: none of these use :override.
   :language 'tlaplus
   :feature 'comment
   '((comment) @font-lock-comment-face
     (block_comment "(*" @font-lock-comment-delimiter-face)
     (block_comment "*)" @font-lock-comment-delimiter-face)
     (block_comment_text) @font-lock-comment-face
     (extramodular_text) @font-lock-comment-face
     [(header_line) (single_line) (double_line)] @font-lock-comment-delimiter-face)

   :language 'tlaplus
   :feature 'keyword
   `([,@tla-ts-mode--keywords ,@tla-ts-mode--pcal-keywords] @font-lock-keyword-face
     (pcal_process "=" @font-lock-keyword-face)
     (pcal_with "=" @font-lock-keyword-face)
     [(binary_number (format)) (hex_number (format)) (octal_number (format))]
     @font-lock-keyword-face)

   :language 'tlaplus
   :feature 'definition
   '((module name: (_) @font-lock-type-face)
     (extends (identifier_ref) @font-lock-type-face)
     (instance (identifier_ref) @font-lock-type-face)
     (pcal_algorithm name: (identifier) @font-lock-type-face)
     (constant_declaration (identifier) @font-lock-constant-face)
     (constant_declaration (operator_declaration name: (_) @font-lock-constant-face))
     (variable_declaration (identifier) @font-lock-variable-name-face)
     (pcal_var_decl (identifier) @font-lock-variable-name-face)
     (operator_definition name: (_) @font-lock-function-name-face)
     (function_definition name: (identifier) @font-lock-function-name-face)
     (module_definition name: (_) @font-lock-function-name-face)
     (recursive_declaration (identifier) @font-lock-function-name-face)
     (recursive_declaration (operator_declaration name: (_) @font-lock-function-name-face))
     (pcal_macro_decl name: (identifier) @font-lock-function-name-face)
     (pcal_proc_decl name: (identifier) @font-lock-function-name-face)
     (pcal_process name: (identifier) @font-lock-function-name-face)
     (theorem name: (identifier) @font-lock-function-name-face)
     (assumption name: (identifier) @font-lock-function-name-face)
     ;; Parameters and bound variables.
     (choose (identifier) @font-lock-variable-name-face)
     (choose (tuple_of_identifiers (identifier) @font-lock-variable-name-face))
     (lambda (identifier) @font-lock-variable-name-face)
     (module_definition (operator_declaration name: (_) @font-lock-variable-name-face))
     (module_definition parameter: (identifier) @font-lock-variable-name-face)
     (operator_definition (operator_declaration name: (_) @font-lock-variable-name-face))
     (operator_definition parameter: (identifier) @font-lock-variable-name-face)
     (function_definition (quantifier_bound (identifier) @font-lock-variable-name-face))
     (pcal_macro_decl parameter: (identifier) @font-lock-variable-name-face)
     (pcal_proc_var_decl (identifier) @font-lock-variable-name-face)
     (pcal_with (identifier) @font-lock-variable-name-face)
     (quantifier_bound (identifier) @font-lock-variable-name-face)
     (quantifier_bound (tuple_of_identifiers (identifier) @font-lock-variable-name-face))
     (unbounded_quantification (identifier) @font-lock-variable-name-face)
     (assume_prove (new (identifier) @font-lock-variable-name-face))
     (assume_prove (new (operator_declaration name: (_) @font-lock-variable-name-face)))
     (pick_proof_step (identifier) @font-lock-variable-name-face)
     (take_proof_step (identifier) @font-lock-variable-name-face))

   :language 'tlaplus
   :feature 'string
   '((string) @font-lock-string-face)

   :language 'tlaplus
   :feature 'type
   '([(boolean_set) (int_number_set) (nat_number_set) (real_number_set)
      (string_set)]
     @font-lock-type-face)

   :language 'tlaplus
   :feature 'escape-sequence
   '((escape_char) @font-lock-escape-face)

   :language 'tlaplus
   :feature 'constant
   '((boolean) @font-lock-constant-face)

   :language 'tlaplus
   :feature 'number
   '([(nat_number) (real_number) (binary_number (value)) (hex_number (value))
      (octal_number (value))]
     @font-lock-number-face)

   :language 'tlaplus
   :feature 'label
   '((_ label: (identifier) @font-lock-constant-face)
     (label name: (_) @font-lock-constant-face)
     (pcal_goto statement: (identifier) @font-lock-constant-face)
     (proof_step_id [(level) (name)] @font-lock-constant-face)
     (proof_step_ref [(level) (name)] @font-lock-constant-face))

   :language 'tlaplus
   :feature 'property
   '(((".") :anchor (identifier) @font-lock-property-use-face)
     (record_literal (identifier) @font-lock-property-name-face)
     (set_of_records (identifier) @font-lock-property-name-face))

   :language 'tlaplus
   :feature 'function
   '((pcal_macro_call name: (identifier) @font-lock-function-call-face)
     (pcal_proc_call name: (identifier) @font-lock-function-call-face))

   :language 'tlaplus
   :feature 'bracket
   '([(langle_bracket) (rangle_bracket) (rangle_bracket_sub)
      "{" "}" "[" "]" "]_" "(" ")"]
     @font-lock-bracket-face
     (proof_step_id ["<" ">"] @font-lock-bracket-face)
     (proof_step_ref ["<" ">"] @font-lock-bracket-face))

   :language 'tlaplus
   :feature 'delimiter
   '(["," ":" "." "!" ";" (bullet_conj) (bullet_disj) (prev_func_val)
      (placeholder)]
     @font-lock-delimiter-face)

   :language 'tlaplus
   :feature 'operator
   '((bound_infix_op symbol: (_) @font-lock-operator-face)
     (bound_nonfix_op symbol: (_) @font-lock-operator-face)
     (bound_postfix_op symbol: (_) @font-lock-operator-face)
     (bound_prefix_op symbol: (_) @font-lock-operator-face)
     [(prefix_op_symbol) (infix_op_symbol) (postfix_op_symbol)]
     @font-lock-operator-face)

   :language 'tlaplus
   :feature 'variable
   '((identifier_ref) @font-lock-variable-use-face))
  "Tree-sitter font-lock settings for `tla-ts-mode'.")

(defun tla-ts-mode--blank-line-p (_node _parent bol &rest _)
  "Return non-nil if the line at BOL is blank."
  (save-excursion (goto-char bol) (eolp)))

(defun tla-ts-mode--after-def-eq-p (node parent bol &rest _)
  "Return non-nil if the line at BOL is blank and follows a line ending in ==."
  (and (tla-ts-mode--blank-line-p node parent bol)
       (save-excursion
         (goto-char bol)
         (skip-chars-backward " \t\n")
         (looking-back (rx (or "==" "\u225c")) (- (point) 2)))))

(defvar tla-ts-mode--indent-rules
  `((tlaplus
     ;; TLA+ layout is free-form and often aligned by hand, so only lines with
     ;; an unambiguous position are reindented; the rest keep their indentation.
     (tla-ts-mode--after-def-eq-p prev-line tla-ts-mode-indent-offset)
     (tla-ts-mode--blank-line-p prev-line 0)
     ((node-is ,(rx bos (or "comment" "block_comment") eos)) no-indent 0)
     ((parent-is ,(rx bos (or "source_file" "module") eos)) column-0 0)
     ;; Bulleted /\ and \/ lists: align the bullets, and continuation lines
     ;; with the expression after the bullet.
     ((node-is ,(rx bos (or "conj_item" "disj_item") eos)) first-sibling 0)
     ((parent-is ,(rx bos (or "conj_item" "disj_item") eos)) first-sibling 3)
     ((node-is "case_box") parent 2)
     (catch-all no-indent 0)))
  "Tree-sitter indentation rules for `tla-ts-mode'.")

(defun tla-ts-mode--defun-name (node)
  "Return the name of the definition NODE, or nil if it has none."
  (when-let* ((decl (if (member (treesit-node-type node) '("pcal_procedure" "pcal_macro"))
                        (treesit-node-child node 0 t)
                      node))
              (name (treesit-node-child-by-field-name decl "name")))
    (treesit-node-text name t)))

(defun tla-ts-mode--top-level-p (node)
  "Return non-nil if NODE is a direct child of a module, and has a name."
  (and (equal (treesit-node-type (treesit-node-parent node)) "module")
       (tla-ts-mode--defun-name node)))

;;;; Folding

(defvar treesit-fold-range-alist)
(declare-function treesit-fold--cons-add "treesit-fold-util" (&rest args))
(declare-function treesit-fold--eol "treesit-fold-util" (point))
(declare-function treesit-fold-range-line-comment "treesit-fold" (node offset prefix))

(defun tla-ts-mode--fold-after-first-line (node offset)
  "Fold NODE from the end of its first line, with OFFSET.
The fold stops at NODE's last non-blank character: nodes ending in a
/\\ or \\/ list extend over the blank lines up to the next token."
  (let ((beg (treesit-fold--eol (treesit-node-start node)))
        (end (save-excursion
               (goto-char (treesit-node-end node))
               (skip-chars-backward " \t\n")
               (point))))
    (when (< beg end)
      (treesit-fold--cons-add (cons beg end) offset))))

(defun tla-ts-mode--fold-nested-module (node offset)
  "Fold module NODE like `tla-ts-mode--fold-after-first-line', with OFFSET.
The file's own module is not foldable, so closing all folds keeps it open."
  (unless (equal (treesit-node-type (treesit-node-parent node)) "source_file")
    (tla-ts-mode--fold-after-first-line node offset)))

(defun tla-ts-mode--fold-line-comments (node offset)
  "Fold the run of \\* line comments at NODE, with OFFSET.
This needs `treesit-fold-line-comment-mode'."
  (treesit-fold-range-line-comment node offset "\\*"))

(defvar tla-ts-mode--fold-rules
  (append '((module  . tla-ts-mode--fold-nested-module)
            (comment . tla-ts-mode--fold-line-comments))
          (mapcar (lambda (type) (cons type #'tla-ts-mode--fold-after-first-line))
                  '( operator_definition function_definition module_definition
                     theorem assumption proof_step qed_step conj_list disj_list
                     block_comment pcal_algorithm pcal_definitions pcal_macro
                     pcal_procedure pcal_process pcal_while pcal_if pcal_either
                     pcal_with)))
  "treesit-fold rules for `tla-ts-mode'.
Multi-line definitions, proof steps, bullet lists, comments, nested modules and
PlusCal blocks fold after their first line.")

(with-eval-after-load 'treesit-fold
  (setf (alist-get 'tla-ts-mode treesit-fold-range-alist) tla-ts-mode--fold-rules))

;;;; Completion

(defvar tla-ts-mode--definitions-query
  '((operator_definition
     name: [(identifier) (nat_number_set) (int_number_set) (real_number_set)] @operator)
    (function_definition name: (identifier) @operator)
    (module_definition name: (identifier) @module)
    (recursive_declaration (identifier) @operator)
    (recursive_declaration (operator_declaration name: (identifier) @operator))
    (constant_declaration (identifier) @constant)
    (constant_declaration (operator_declaration name: (identifier) @constant))
    (variable_declaration (identifier) @variable)
    (theorem name: (identifier) @theorem)
    (assumption name: (identifier) @theorem)
    (pcal_var_decl (identifier) @variable)
    (pcal_proc_decl name: (identifier) @procedure)
    (pcal_macro_decl name: (identifier) @macro)
    (pcal_algorithm_body label: (identifier) @label)
    (pcal_with label: (identifier) @label))
  "Query capturing definition names, with their kind as the capture name.")

(defvar tla-ts-mode--imports-query
  '((extends (identifier_ref) @module)
    (instance :anchor (identifier_ref) @module))
  "Query capturing the module names in EXTENDS and INSTANCE.")

(defvar tla-ts-mode--compiled-queries nil
  "Alist of query to its compiled form; compiling takes longer than running it.")

(defun tla-ts-mode--query (query)
  "Return QUERY compiled, compiling it on first use."
  (or (alist-get query tla-ts-mode--compiled-queries nil nil #'eq)
      (setf (alist-get query tla-ts-mode--compiled-queries nil nil #'eq)
            (treesit-query-compile 'tlaplus query t))))

(defvar tla-ts-mode--pcal-only-kinds '(procedure macro label)
  "Kinds of name that only PlusCal code can refer to.")

(defvar tla-ts-mode--standard-modules
  '(("Naturals" nil "Nat")
    ("Integers" ("Naturals") "Int")
    ("Reals" ("Integers") "Real" "Infinity")
    ("Sequences" nil "Seq" "Len" "Append" "Head" "Tail" "SubSeq" "SelectSeq")
    ("FiniteSets" nil "IsFiniteSet" "Cardinality")
    ("Bags" nil "IsABag" "BagToSet" "SetToBag" "BagIn" "EmptyBag" "BagUnion"
      "SubBag" "BagOfAll" "BagCardinality" "CopiesIn")
    ("TLC" nil "Print" "PrintT" "Assert" "JavaTime" "TLCGet" "TLCSet"
      "Permutations" "SortSeq" "RandomElement" "Any" "ToString" "TLCEval")
    ("TLCExt" nil "AssertEq" "AssertError" "TLCGetOrDefault" "TLCGetAndSet"
      "Trace" "CounterExample" "ToTrace" "TLCModelValue" "TLCDefer"
      "TLCNoOp" "PickSuccessor" "TLCCache" "TLCFP" "TLCEvalDefinition")
    ("RealTime" ("Reals") "now" "RTBound" "RTnow")
    ("Randomization" nil "RandomSubset" "RandomSetOfSubsets"
      "TestRandomSetOfSubsets")
    ("Json" nil "ToJsonObjectString" "ToJsonArrayString" "ToJsonString"
      "ToJson" "ToJsonArray" "ToJsonObject" "JsonSerialize"
      "JsonDeserialize" "ndJsonSerialize" "ndJsonDeserialize")
    ("TLAPS" nil "SimpleArithmetic" "SMT" "SMTT" "CVC3" "CVC3T" "CVC4"
      "CVC4T" "Yices" "YicesT" "veriT" "veriTT" "Zipper" "ZipperT" "Z3"
      "Z3T" "Spass" "SpassT" "LS4" "LS4T" "PTL" "Zenon" "ZenonT" "Isa"
      "IsaT" "IsaM" "IsaMT" "IsaWithSetExtensionality" "SetExtensionality"
      "NoSetContainsEverything" "SlowZenon" "SlowerZenon" "VerySlowZenon"
      "SlowestZenon" "Auto" "SlowAuto" "SlowerAuto" "SlowestAuto" "Force"
      "SlowForce" "SlowerForce" "SlowestForce" "SimplifyAndSolve"
      "SlowSimplifyAndSolve" "SlowerSimplifyAndSolve"
      "SlowestSimplifyAndSolve" "Simplification" "SlowSimplification"
      "SlowerSimplification" "SlowestSimplification" "Blast" "SlowBlast"
      "SlowerBlast" "SlowestBlast" "AutoBlast" "AllProvers" "AllProversT"
      "AllSMT" "AllSMTT" "AllIsa" "AllIsaT" "ExpandENABLED" "ExpandCdot"
      "AutoUSE" "Lambdify" "ENABLEDaxioms" "ENABLEDrewrites" "ENABLEDrules"
      "LevelComparison" "EnabledWrapper" "CdotWrapper" "Trivial"))
  "Standard modules as (MODULE EXTENDS . NAMES).
EXTENDS lists the modules MODULE exports through EXTENDS, NAMES the
identifiers it defines.  Generated from the module sources in tlaplus
(tla2sany/StandardModules) and tlapm (library/TLAPS.tla).")

(defvar tla-ts-mode--completion-words
  (append (seq-filter #'stringp tla-ts-mode--keywords)
          '("DOMAIN" "ENABLED" "SUBSET" "UNCHANGED" "UNION"
            "TRUE" "FALSE" "BOOLEAN" "STRING"))
  "TLA+ keywords and built-in constants offered for completion.")

(defvar tla-ts-mode--pcal-completion-words
  (append (seq-filter #'stringp tla-ts-mode--pcal-keywords) '("return" "skip"))
  "PlusCal keywords offered for completion inside an algorithm.")

(defun tla-ts-mode--ancestor (node type)
  "Return NODE or its nearest ancestor of TYPE, or nil."
  (treesit-parent-until node (lambda (n) (equal (treesit-node-type n) type)) t))

(defun tla-ts-mode--definitions (root &optional exported)
  "Return the definitions under ROOT as (NAME KIND START) lists.
LET definitions are left out.  With EXPORTED, return only what another
module gets by extending ROOT's module: no LOCAL definitions, no
definitions inside nested modules, and nothing PlusCal-only."
  (let (defs)
    (pcase-dolist (`(,kind . ,node)
                   (treesit-query-capture
                    root (tla-ts-mode--query tla-ts-mode--definitions-query)))
      (unless (or (tla-ts-mode--ancestor node "let_in")
                  (and exported
                       (or (memq kind tla-ts-mode--pcal-only-kinds)
                           (tla-ts-mode--ancestor node "local_definition")
                           (tla-ts-mode--nested-module-p node))))
        (push (list (treesit-node-text node t) kind (treesit-node-start node))
              defs)))
    (nreverse defs)))

(defun tla-ts-mode--nested-module-p (node)
  "Return non-nil if NODE is inside a module nested in another module."
  (when-let* ((module (tla-ts-mode--ancestor node "module")))
    (tla-ts-mode--ancestor (treesit-node-parent module) "module")))

(defun tla-ts-mode--imported-modules (root &optional exported)
  "Return the names of the modules ROOT imports with EXTENDS or INSTANCE.
Named instances (M == INSTANCE N) import nothing, so they are left out.
With EXPORTED, leave out LOCAL instances too, which a module importing
ROOT's module does not see."
  (let (modules)
    (pcase-dolist (`(,_ . ,node)
                   (treesit-query-capture
                    root (tla-ts-mode--query tla-ts-mode--imports-query)))
      (unless (or (tla-ts-mode--ancestor node "module_definition")
                  (and exported (tla-ts-mode--ancestor node "local_definition")))
        (cl-pushnew (treesit-node-text node t) modules :test #'equal)))
    (nreverse modules)))

(defvar tla-ts-mode--file-cache (make-hash-table :test #'equal)
  "Map of file name to (MTIME DEFINITIONS IMPORTS) for imported modules.")

(defun tla-ts-mode--file-module (file)
  "Return (DEFINITIONS IMPORTS) for the module in FILE, cached by mtime."
  (let ((mtime (file-attribute-modification-time (file-attributes file)))
        (cached (gethash file tla-ts-mode--file-cache)))
    (if (equal (car cached) mtime)
        (cdr cached)
      (let ((module (with-temp-buffer
                      (insert-file-contents file)
                      (let ((root (treesit-parser-root-node
                                   (treesit-parser-create 'tlaplus))))
                        (list (tla-ts-mode--definitions root t)
                              (tla-ts-mode--imported-modules root t))))))
        (puthash file (cons mtime module) tla-ts-mode--file-cache)
        module))))

(defun tla-ts-mode--module-exports (modules dir)
  "Return the names that importing MODULES gives, as (NAME KIND MODULE).
Standard modules are looked up in `tla-ts-mode--standard-modules', others
as MODULE.tla in DIR.  Their own imports are followed too."
  (let ((queue modules) seen exports)
    (while queue
      (let ((module (pop queue)))
        (unless (member module seen)
          (push module seen)
          (if-let* ((standard (assoc module tla-ts-mode--standard-modules)))
              (progn
                (setq queue (append queue (nth 1 standard)))
                (dolist (name (nthcdr 2 standard))
                  (push (list name 'operator module) exports)))
            (let ((file (and dir (expand-file-name (concat module ".tla") dir))))
              (when (and file (file-readable-p file))
                (pcase-let ((`(,defs ,imports) (tla-ts-mode--file-module file)))
                  (setq queue (append queue imports))
                  (pcase-dolist (`(,name ,kind) defs)
                    (push (list name kind module) exports)))))))))
    (nreverse exports)))

(defun tla-ts-mode--bound-names (node)
  "Return the identifier nodes that NODE binds in its subexpressions.
These are operator parameters, quantifier and CHOOSE variables, LET
definitions, and PlusCal procedure, macro, process and `with' variables."
  (let (names)
    (dolist (child (treesit-node-children node t))
      (pcase (treesit-node-type child)
        ("identifier" (push child names))
        ((or "operator_declaration" "operator_definition" "function_definition"
             "module_definition")
         (push (treesit-node-child-by-field-name child "name") names))
        ((or "quantifier_bound" "tuple_of_identifiers" "recursive_declaration"
             "pcal_proc_decl" "pcal_proc_var_decls" "pcal_proc_var_decl"
             "pcal_macro_decl")
         (setq names (nconc (tla-ts-mode--bound-names child) names)))))
    (seq-filter (lambda (n) (equal (treesit-node-type n) "identifier"))
                (nreverse names))))

(defun tla-ts-mode--local-names (node)
  "Return the names bound by the ancestors of NODE, innermost first."
  (let (names)
    (while node
      (pcase (treesit-node-type node)
        ;; Module-level names come from `tla-ts-mode--definitions'.
        ((or "source_file" "module" "local_definition" "block_comment"
             "pcal_algorithm" "pcal_algorithm_body" "pcal_definitions"))
        (type
         (when (member type '("pcal_process" "pcal_procedure"))
           (push (cons "self" nil) names))
         ;; A definition's own name is a module-level name, not a local one;
         ;; a process's name is the process variable, as in (p \in Procs).
         (let ((own-name (and (not (equal type "pcal_process"))
                              (treesit-node-child-by-field-name node "name"))))
           (dolist (name (tla-ts-mode--bound-names node))
             (unless (treesit-node-eq name own-name)
               (push (cons (treesit-node-text name t) (treesit-node-start name))
                     names))))))
      (setq node (treesit-node-parent node)))
    (nreverse names)))

(defvar-local tla-ts-mode--buffer-cache nil
  "(TICK DEFINITIONS IMPORTS) for the buffer at `buffer-chars-modified-tick'.")

(defun tla-ts-mode--buffer-module ()
  "Return (DEFINITIONS IMPORTS) for the current buffer."
  (let ((tick (buffer-chars-modified-tick)))
    (unless (eql (car tla-ts-mode--buffer-cache) tick)
      (let ((root (treesit-buffer-root-node 'tlaplus)))
        (setq tla-ts-mode--buffer-cache
              (list tick (tla-ts-mode--definitions root)
                    (tla-ts-mode--imported-modules root)))))
    (cdr tla-ts-mode--buffer-cache)))

(defun tla-ts-mode--completion-candidates (node beg pcal)
  "Return completion candidates for the identifier at BEG in NODE.
PCAL non-nil means BEG is inside a PlusCal algorithm.  Each candidate has
the text properties `tla-ts-mode-kind' and, if imported, `tla-ts-mode-module'."
  (let ((seen (make-hash-table :test #'equal))
        candidates)
    (cl-flet ((add (name kind &optional module)
                (unless (gethash name seen)
                  (puthash name t seen)
                  (push (propertize name 'tla-ts-mode-kind kind
                                    'tla-ts-mode-module module)
                        candidates))))
      (pcase-dolist (`(,name . ,start) (tla-ts-mode--local-names node))
        (unless (eql start beg) (add name 'local)))
      (pcase-let ((`(,defs ,imports) (tla-ts-mode--buffer-module)))
        (pcase-dolist (`(,name ,kind ,start) defs)
          (unless (or (eql start beg)
                      (and (not pcal) (memq kind tla-ts-mode--pcal-only-kinds)))
            (add name kind)))
        (pcase-dolist (`(,name ,kind ,module)
                       (tla-ts-mode--module-exports
                        imports (and buffer-file-name
                                     (file-name-directory buffer-file-name))))
          (add name kind module)))
      (dolist (word (if pcal
                        (append tla-ts-mode--pcal-completion-words
                                tla-ts-mode--completion-words)
                      tla-ts-mode--completion-words))
        (add word 'keyword)))
    (nreverse candidates)))

(defun tla-ts-mode--completion-annotation (candidate)
  "Return the kind, or the module it comes from, of CANDIDATE."
  (concat " " (or (get-text-property 0 'tla-ts-mode-module candidate)
                  (symbol-name (get-text-property 0 'tla-ts-mode-kind candidate)))))

(defun tla-ts-mode--completion-kind (candidate)
  "Return the `company-kind' of CANDIDATE."
  (pcase (get-text-property 0 'tla-ts-mode-kind candidate)
    ('operator 'function)
    ('procedure 'method)
    ('theorem 'text)
    ('label 'reference)
    ('local 'variable)
    (kind kind)))

(defun tla-ts-mode-completion-at-point ()
  "Complete the TLA+ or PlusCal identifier at point.
Candidates are the names in scope at point, the module's definitions,
the definitions of the modules it imports (standard modules, and others
from the same directory), and keywords.  Nothing is offered in strings
or comments, except inside PlusCal algorithms, or after a backslash."
  (let* ((beg (save-excursion (skip-chars-backward "[:alnum:]_") (point)))
         (end (save-excursion (skip-chars-forward "[:alnum:]_") (point)))
         (ppss (save-excursion (syntax-ppss beg)))
         (node (treesit-node-on beg end 'tlaplus))
         (pcal (and node (tla-ts-mode--ancestor node "pcal_algorithm"))))
    (unless (or (null node)
                (nth 3 ppss)                             ; string
                (eq (nth 4 ppss) t)                      ; \* comment
                (and (nth 4 ppss) (not pcal))            ; (* comment *)
                (eq (char-before beg) ?\\)               ; \in, \cup...
                (string-match-p "\\`[0-9]+\\'" (buffer-substring-no-properties beg end)))
      (let (candidates)
        (list beg end
              (lambda (string pred action)
                (complete-with-action
                 action
                 (or candidates
                     (setq candidates
                           (tla-ts-mode--completion-candidates node beg pcal)))
                 string pred))
              :exclusive 'no
              :annotation-function #'tla-ts-mode--completion-annotation
              :company-kind #'tla-ts-mode--completion-kind)))))

;;;###autoload
(define-derived-mode tla-ts-mode prog-mode "TLA+"
  "Major mode for TLA+ specifications and PlusCal, powered by tree-sitter."
  :syntax-table tla-ts-mode--syntax-table
  (when (treesit-ensure-installed 'tlaplus)
    (setq-local treesit-primary-parser (treesit-parser-create 'tlaplus))

    (setq-local comment-start "\\* "
                comment-end ""
                comment-start-skip (rx (or (seq "\\" (+ "*")) (seq "(" (+ "*")))
                                       (* (syntax whitespace)))
                comment-end-skip (rx (* (syntax whitespace)) (or (+ "*") ")")))
    (setq-local syntax-propertize-function #'tla-ts-mode--syntax-propertize)

    (setq-local treesit-font-lock-settings tla-ts-mode--font-lock-settings
                treesit-font-lock-feature-list
                '((comment definition)
                  (keyword string type)
                  (constant escape-sequence label number property)
                  (bracket delimiter function operator variable)))

    (setq-local treesit-simple-indent-rules tla-ts-mode--indent-rules
                indent-tabs-mode nil)

    (setq-local treesit-defun-type-regexp
                (rx bos (or "operator_definition" "function_definition"
                            "module_definition" "theorem" "pcal_algorithm"
                            "pcal_process" "pcal_procedure" "pcal_macro")
                    eos)
                treesit-defun-name-function #'tla-ts-mode--defun-name)
    (setq-local treesit-simple-imenu-settings
                `(("Operator" ,(rx bos (or "operator_definition" "function_definition"
                                           "module_definition")
                                   eos)
                   tla-ts-mode--top-level-p nil)
                  ("Theorem" "\\`theorem\\'" tla-ts-mode--top-level-p nil)
                  ("Process" "\\`pcal_process\\'" nil nil)
                  ("Procedure" "\\`pcal_procedure\\'" nil nil)
                  ("Macro" "\\`pcal_macro\\'" nil nil)))

    (add-hook 'completion-at-point-functions #'tla-ts-mode-completion-at-point nil t)

    (treesit-major-mode-setup)))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.tla\\'" . tla-ts-mode))

(provide 'tla-ts-mode)
;;; tla-ts-mode.el ends here
