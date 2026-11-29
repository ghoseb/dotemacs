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

(autoload 'tla-ts-mode-eldoc "tla-ts-mode-doc")
(autoload 'tla-ts-mode-pretty-print "tla-ts-mode-pretty" nil t)
(autoload 'tla-ts-mode-xref-backend "tla-ts-mode-xref")
(autoload 'tla-cfg-xref-backend "tla-ts-mode-xref")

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

;;;; Indentation
;;
;; Every rule works from the syntax tree.  A line lines up with the first
;; element of the list it belongs to (bullets, proof steps, arguments,
;; PlusCal statements), a closing keyword or bracket with its construct,
;; and anything else is indented from the node it continues, its parent.
;; Code being typed does not parse yet: tree-sitter then puts the tokens
;; of the unfinished construct under an ERROR node, and
;; `tla-ts-mode--error-indent' finds the construct still open among them.

(defun tla-ts-mode--type-in (&rest types)
  "Return an indent matcher for nodes of one of TYPES, compared exactly.
\(`node-is' matches a regexp, ignoring case, so \"IN\" matches
\"operator_definition\".)"
  (lambda (node &rest _)
    (and node (member (treesit-node-type node) types) t)))

(defun tla-ts-mode--parent-in (&rest types)
  "Return an indent matcher for nodes whose parent is of one of TYPES."
  (lambda (_node parent &rest _)
    (and parent (member (treesit-node-type parent) types) t)))

(defun tla-ts-mode--field-is (field)
  "Return an indent matcher for nodes that fill FIELD of their parent."
  (lambda (node &rest _)
    (and node (equal (treesit-node-field-name node) field))))

(defun tla-ts-mode--column (pos)
  "Return the column of POS."
  (save-excursion (goto-char pos) (current-column)))

(defun tla-ts-mode--indentation-at (pos)
  "Return the indentation of the line of POS."
  (save-excursion (goto-char pos) (current-indentation)))

(defun tla-ts-mode--bol (pos)
  "Return the first non-blank position on the line of POS."
  (save-excursion (goto-char pos) (back-to-indentation) (point)))

(defvar tla-ts-mode--pcal-statement-types
  '("pcal_algorithm_body" "pcal_assert" "pcal_assign" "pcal_await"
    "pcal_either" "pcal_goto" "pcal_if" "pcal_macro_call" "pcal_print"
    "pcal_proc_call" "pcal_return" "pcal_skip" "pcal_while" "pcal_with")
  "Node types of PlusCal statements.")

(defun tla-ts-mode--kind (node)
  "Return what NODE is an element of in its parent's list.
That is its field, an element of a tuple or set, a PlusCal statement, or
else its type.  A comment is never an element."
  (let ((type (treesit-node-type node)))
    (cond ((member type '("comment" "block_comment")) type)
          ((treesit-node-field-name node))
          ((and (member (treesit-node-type (treesit-node-parent node))
                        '("tuple_literal" "finite_set_literal"))
                (not (member type '("langle_bracket" "rangle_bracket"))))
           'element)
          ((member type tla-ts-mode--pcal-statement-types) 'statement)
          (t type))))

(defun tla-ts-mode--first-of-kind (node parent)
  "Return the first named child of PARENT before NODE of NODE's kind.
See `tla-ts-mode--kind'.  Return nil if there is none."
  (let ((kind (tla-ts-mode--kind node)))
    (seq-find (lambda (sibling)
                (and (< (treesit-node-start sibling) (treesit-node-start node))
                     (equal (tla-ts-mode--kind sibling) kind)))
              (treesit-node-children parent t))))

(defun tla-ts-mode--later-element-p (node parent &rest _)
  "Return non-nil if NODE follows an element of its kind in PARENT."
  (and node (tla-ts-mode--first-of-kind node parent)))

(defun tla-ts-mode--first-element (node parent &rest _)
  "Indent anchor: the first element of NODE's kind in PARENT."
  (treesit-node-start (tla-ts-mode--first-of-kind node parent)))

(defun tla-ts-mode--item-bullet-p (node parent bol)
  "Return non-nil if NODE is a misaligned /\\ or \\/ list item.
A list item that is not lined up with the others parses as an infix
operator NODE in the item before it.  It is an item, not an operator in
the item's expression, if it starts left of that expression (at BOL)."
  (and node
       (equal (treesit-node-field-name node) "symbol")
       (when-let* ((item (pcase (treesit-node-type node)
                           ("land" (tla-ts-mode--ancestor parent "conj_item"))
                           ("lor" (tla-ts-mode--ancestor parent "disj_item")))))
         (< (tla-ts-mode--column bol)
            (tla-ts-mode--column (tla-ts-mode--item-expression nil item))))))

(defun tla-ts-mode--enclosing-item (node &rest _)
  "Indent anchor: the /\\ or \\/ list item around operator NODE.
That is the nearest /\\ item for /\\, and \\/ item for \\/."
  (let ((item (if (equal (treesit-node-type node) "land") "conj_item" "disj_item")))
    (treesit-node-start
     (treesit-parent-until node (lambda (n) (equal (treesit-node-type n) item))))))

(defun tla-ts-mode--item-expression (_node parent &rest _)
  "Indent anchor: the expression after the bullet of list item PARENT."
  (treesit-node-start (or (treesit-node-child parent 1) parent)))

(defvar tla-ts-mode--bracket-pairs
  '((")" . "(") ("]" . "[") ("]_" . "[") ("}" . "{")
    ("rangle_bracket" . "langle_bracket")
    ("rangle_bracket_sub" . "langle_bracket"))
  "Closing brackets, and the opening bracket each one closes.")

(defvar tla-ts-mode--closing-tokens '(")" "]" "]_" "}" ">>" ">>_")
  "Tokens that close a bracket.")

(defun tla-ts-mode--opening-bracket (node parent &rest _)
  "Indent anchor: the bracket that closing bracket NODE closes.
It is the last such opening bracket before NODE among the children of
PARENT; PARENT if there is none."
  (let ((open (cdr (assoc (treesit-node-type node) tla-ts-mode--bracket-pairs))))
    (treesit-node-start
     (or (car (last (seq-filter
                     (lambda (sibling)
                       (and (equal (treesit-node-type sibling) open)
                            (< (treesit-node-start sibling) (treesit-node-start node))))
                     (treesit-node-children parent))))
         parent))))

(defun tla-ts-mode--theorem-proof-p (node parent &rest _)
  "Return non-nil if NODE is the proof of a theorem, not of a proof step."
  (and node
       (equal (treesit-node-field-name node) "proof")
       (member (treesit-node-type parent) '("theorem" "assumption"))))

(defun tla-ts-mode--step-proof-p (node parent &rest _)
  "Return non-nil if NODE is the proof of a proof step."
  (and node
       (member (treesit-node-type node) '("terminal_proof" "non_terminal_proof"))
       (string-suffix-p "_step" (treesit-node-type parent))))

(defun tla-ts-mode--node-p (node &rest _)
  "Return non-nil if NODE is non-nil: the line is not blank."
  node)

(defun tla-ts-mode--inside-token-p (node parent &rest _)
  "Return non-nil if the line starts inside a token, such as a comment.
Then there is no NODE at the start of the line, and PARENT is the token."
  (and (null node) parent (zerop (treesit-node-child-count parent))))

(defun tla-ts-mode--and (&rest matchers)
  "Return an indent matcher for nodes that all of MATCHERS match."
  (lambda (&rest args)
    (seq-every-p (lambda (matcher) (apply matcher args)) matchers)))

(defun tla-ts-mode--parent-start (_node parent &rest _)
  "Indent anchor: the start of PARENT."
  (treesit-node-start parent))

(defun tla-ts-mode--parent-bol (_node parent &rest _)
  "Indent anchor: the start of the line where PARENT starts."
  (tla-ts-mode--bol (treesit-node-start parent)))

(defun tla-ts-mode--operator-rule (node parent bol)
  "Indent rule for an infix operator NODE that starts a line.
A line indented as far as the start of the left operand, the start of
PARENT, or further keeps its offset from it.  Otherwise the operand after NODE
lines up with the one before it, but the line does not go left of the
expression of the /\\ or \\/ item around PARENT (it would leave the item),
nor left of column 0."
  (when (equal (treesit-node-field-name node) "symbol")
    (let* ((lhs (treesit-node-start parent))
           (rhs (treesit-node-next-sibling node t))
           (item (treesit-parent-until
                  parent (lambda (n) (member (treesit-node-type n) '("conj_item" "disj_item")))))
           (floor (if item (tla-ts-mode--column (tla-ts-mode--item-expression nil item)) 0)))
      (cond
       ((>= (tla-ts-mode--column bol) (tla-ts-mode--column lhs))
        (cons lhs (- (tla-ts-mode--column bol) (tla-ts-mode--column lhs))))
       ((and rhs (= (line-number-at-pos (treesit-node-start rhs))
                    (line-number-at-pos (treesit-node-start node))))
        (cons lhs (max (- floor (tla-ts-mode--column lhs))
                       (- (tla-ts-mode--column (treesit-node-start node))
                          (tla-ts-mode--column (treesit-node-start rhs))))))
       (t (cons lhs 0))))))

(defun tla-ts-mode--align-rule (matcher anchor)
  "Return an indent rule that lines a line up with ANCHOR or right of it.
Where MATCHER matches, a line left of ANCHOR moves to it, and the
others keep their offset from it, so they move with it."
  (lambda (node parent bol)
    (when (funcall matcher node parent bol)
      (let ((anchor (funcall anchor node parent bol)))
        (cons anchor (max 0 (- (tla-ts-mode--column bol) (tla-ts-mode--column anchor))))))))

(defun tla-ts-mode--block-rule (matcher anchor &optional offset)
  "Return an indent rule for the first line of a block.
Where MATCHER matches, indent OFFSET columns (default
`tla-ts-mode-indent-offset') from ANCHOR.  But a line that is already
indented past the line of PARENT keeps its offset from that line, and so
sets the indentation of the lines in the block that line up with it: how far a
block is indented is a matter of style, and the lines of a /\\ or \\/
list must keep their columns relative to each other."
  (lambda (node parent bol)
    (when (funcall matcher node parent bol)
      (let* ((line (tla-ts-mode--parent-bol node parent))
             (past (- (tla-ts-mode--column bol) (tla-ts-mode--column line))))
        (if (and node (> past 0))
            (cons line past)
          (cons (funcall anchor node parent bol) (or offset tla-ts-mode-indent-offset)))))))

(defun tla-ts-mode--pcal-parent-p (_node parent &rest _)
  "Return non-nil if PARENT is a PlusCal construct."
  (and parent (string-prefix-p "pcal_" (treesit-node-type parent))))

(defvar tla-ts-mode--pcal-compound-types
  '("pcal_if" "pcal_while" "pcal_either" "pcal_with")
  "PlusCal statements that contain blocks.")

(defun tla-ts-mode--pcal-block-owner (_node parent &rest _)
  "Indent anchor for a line in PlusCal block PARENT.
In a block of a compound statement (if, while, either, with), that is
the statement; elsewhere (an algorithm, process, procedure or macro
body), the start of the line where the block starts."
  (let ((owner (treesit-node-parent parent)))
    (if (member (treesit-node-type owner) tla-ts-mode--pcal-compound-types)
        (treesit-node-start owner)
      (tla-ts-mode--bol (treesit-node-start parent)))))

;;;;; Code that does not parse yet

(defun tla-ts-mode--quantifier-token-p (node)
  "Return non-nil if NODE is the keyword of a quantifier or CHOOSE."
  (member (treesit-node-type node)
          '("forall" "exists" "temporal_forall" "temporal_exists" "CHOOSE")))

(defun tla-ts-mode--open-construct (tokens)
  "Return the opening token of the construct left open after TOKENS.
TOKENS are the children of an ERROR node before the line being indented,
last first: tokens of unfinished constructs and complete nodes.  The
construct is an IF without ELSE, a LET without IN, a CASE, a bracket, a
/\\ or \\/ item, or else the body of the top-level definition.  Return
nil if there is none."
  (let (closed open)
    (while (and tokens (not open))
      (let* ((token (pop tokens))
             (type (treesit-node-type token)))
        (cond
         ((assoc type tla-ts-mode--bracket-pairs)
          (push (cdr (assoc type tla-ts-mode--bracket-pairs)) closed))
         ((equal type "ELSE") (push "IF" closed))
         ((equal type "IN") (push "LET" closed))
         ((member type '("(" "[" "{" "langle_bracket" "IF" "LET"))
          (if (equal type (car closed)) (pop closed) (setq open token)))
         (closed)
         ((member type '("CASE" "bullet_conj" "bullet_disj"))
          (setq open token))
         ;; A top-level definition; definitions in a LET are indented.
         ((and (equal type "def_eq")
               (zerop (tla-ts-mode--indentation-at (treesit-node-start token))))
          (setq open token))
         ((member type '("header_line" "single_line" "double_line"))
          (setq tokens nil)))))
    open))

(defun tla-ts-mode--open-construct-indent (open after first)
  "Return (ANCHOR . OFFSET) for a line inside the construct opened by OPEN.
AFTER is the token or node after OPEN, if it comes before the line.
FIRST is the type of the line's first token, nil if the line is blank."
  (let ((start (treesit-node-start open)))
    (pcase (treesit-node-type open)
      ("IF" (cons start (if (member first '(nil "THEN" "ELSE"))
                            0
                          tla-ts-mode-indent-offset)))
      ("LET" (cond ((equal first "IN") (cons start 0))
                   (after (cons (treesit-node-start after) 0))
                   (t (cons start 4))))
      ("CASE" (cons start 2))
      ((or "bullet_conj" "bullet_disj")
       (cons start (if (member first '("bullet_conj" "bullet_disj" "land" "lor"
                                       "/\\" "\\/" "\u2227" "\u2228"))
                       0 3)))
      ("def_eq" (cons (tla-ts-mode--bol start) tla-ts-mode-indent-offset))
      (_ (cond ((member first tla-ts-mode--closing-tokens) (cons start 0))
               ((and after
                     (= (line-number-at-pos start)
                        (line-number-at-pos (treesit-node-start after))))
                (cons (treesit-node-start after) 0))
               (t (cons start tla-ts-mode-indent-offset)))))))

(defun tla-ts-mode--continued-indent (before)
  "Return (ANCHOR . OFFSET) if the last of BEFORE wants a continuation.
BEFORE are the children of an ERROR node before the line being indented.
After THEN, ELSE, `==', a quantifier's colon or a CASE arrow, the line is
the expression that follows, indented from its construct; after IN, it
is the body of the LET and lines up with it."
  (let* ((tokens (reverse before))
         (last (car tokens)))
    (pcase (and last (treesit-node-type last))
      ("def_eq" (cons (tla-ts-mode--bol (treesit-node-start last))
                      tla-ts-mode-indent-offset))
      ((or "THEN" "ELSE")
       (when-let* ((if (tla-ts-mode--open-construct (cdr tokens)))
                   ((equal (treesit-node-type if) "IF")))
         (cons (treesit-node-start if) tla-ts-mode-indent-offset)))
      ("IN"
       (when-let* ((let (tla-ts-mode--open-construct (cdr tokens)))
                   ((equal (treesit-node-type let) "LET")))
         (cons (treesit-node-start let) 0)))
      (":"
       (when-let* ((quantifier (seq-find #'tla-ts-mode--quantifier-token-p (cdr tokens))))
         (cons (treesit-node-start quantifier) tla-ts-mode-indent-offset)))
      ("case_arrow"
       (when-let* ((box (seq-find (lambda (token)
                                    (member (treesit-node-type token) '("CASE" "case_box")))
                                  tokens))
                   (arm (cadr (memq box before))))
         (cons (treesit-node-start arm) tla-ts-mode-indent-offset))))))

(defun tla-ts-mode--starts-definition-p (node)
  "Return non-nil if NODE starts a definition or a module-level unit.
That is `Name ==' or `Name(...) ==', or a keyword such as VARIABLES."
  (or (member (treesit-node-type node)
              '("operator_definition" "function_definition" "module_definition"
                "constant_declaration" "variable_declaration" "theorem"
                "assumption" "extends" "instance" "local_definition"
                "recursive_declaration" "VARIABLE" "VARIABLES" "CONSTANT"
                "CONSTANTS" "THEOREM" "LEMMA" "COROLLARY" "PROPOSITION"
                "ASSUME" "ASSUMPTION" "AXIOM" "EXTENDS" "INSTANCE" "LOCAL"
                "RECURSIVE" "double_line" "single_line"))
      (and (equal (treesit-node-type node) "identifier")
           (let ((next (treesit-node-next-sibling node)))
             (while (and next (member (treesit-node-type next) '("(" ")" "," "identifier" "_")))
               (setq next (treesit-node-next-sibling next)))
             (and next (equal (treesit-node-type next) "def_eq"))))))

(defun tla-ts-mode--error-indent (node parent bol)
  "Indentation rule for a line in code that does not parse yet.
Return (ANCHOR . OFFSET), or nil if the line is not in an ERROR node or
nothing before it is left open.  NODE, PARENT and BOL are as for
`treesit-simple-indent-rules'."
  (let* ((blank (save-excursion (goto-char bol) (eolp)))
         (error (if node
                    (and (equal (treesit-node-type parent) "ERROR") parent)
                  (when-let* ((prev (save-excursion
                                      (goto-char bol)
                                      (skip-chars-backward " \t\n")
                                      (and (not (bobp))
                                           (treesit-node-at (1- (point)) 'tlaplus)))))
                    (treesit-parent-until
                     prev (lambda (n) (equal (treesit-node-type n) "ERROR")) t)))))
    (when error
      (let* ((first (and (not blank)
                         (treesit-node-type (treesit-node-at bol 'tlaplus))))
             (before (seq-filter (lambda (token) (< (treesit-node-start token) bol))
                                 (treesit-node-children error)))
             (open (tla-ts-mode--open-construct (reverse before))))
        (cond
         ((and node (tla-ts-mode--starts-definition-p node))
          (if (and open (equal (treesit-node-type open) "LET"))
              (tla-ts-mode--open-construct-indent open (cadr (memq open before)) first)
            (cons (point-min) 0)))
         ((tla-ts-mode--continued-indent before))
         (open (tla-ts-mode--open-construct-indent open (cadr (memq open before)) first)))))))

;;;;; Rules

(defvar tla-ts-mode--indent-undecided nil
  "Set by `tla-ts-mode--undecided' when no rule decides a line's indentation.")

(defun tla-ts-mode--undecided (_node _parent bol &rest _)
  "Indentation anchor that keeps the line at BOL as it is.
It sets `tla-ts-mode--indent-undecided', so that
`tla-ts-mode-indent-for-tab' can offer alignment stops instead."
  (setq tla-ts-mode--indent-undecided t)
  bol)

(defvar tla-ts-mode--indent-rules
  `((tlaplus
     tla-ts-mode--error-indent
     ;; Comments, text outside the module and PlusCal labels keep their
     ;; indentation, and so does code in an ERROR node with nothing open
     ;; before it.
     (,(tla-ts-mode--type-in "comment" "block_comment" "block_comment_text"
                             "*)" "extramodular_text")
      tla-ts-mode--undecided 0)
     (,(tla-ts-mode--parent-in "comment" "block_comment" "block_comment_text"
                               "extramodular_text" "--algorithm" "ERROR")
      tla-ts-mode--undecided 0)
     ((and ,(tla-ts-mode--field-is "label") tla-ts-mode--pcal-parent-p)
      tla-ts-mode--undecided 0)
     (tla-ts-mode--inside-token-p tla-ts-mode--undecided 0)
     ;; Top-level units line up with the module header, which stays.
     (,(tla-ts-mode--parent-in "module") parent 0)
     (,(tla-ts-mode--parent-in "source_file") tla-ts-mode--undecided 0)
     ;; Closing brackets and keywords line up with their construct.
     ((and ,(tla-ts-mode--type-in "}") ,(tla-ts-mode--parent-in "pcal_algorithm_body"))
      tla-ts-mode--pcal-block-owner 0)
     ((and ,(tla-ts-mode--type-in "}" "end") tla-ts-mode--pcal-parent-p) parent-bol 0)
     (,(tla-ts-mode--type-in "pcal_end_if" "pcal_end_while" "pcal_end_either"
                             "pcal_end_with")
      parent 0)
     ((and ,(tla-ts-mode--type-in "pcal_algorithm_body")
           ,(tla-ts-mode--parent-in "pcal_algorithm" "pcal_process"
                                    "pcal_procedure" "pcal_macro"))
      parent-bol 0)
     (,(tla-ts-mode--type-in "pcal_algorithm_body") parent 0)
     (,(apply #'tla-ts-mode--type-in (mapcar #'car tla-ts-mode--bracket-pairs))
      tla-ts-mode--opening-bracket 0)
     ;; THEN and ELSE line up with IF, or stay further right (under THEN).
     ,(tla-ts-mode--align-rule
       (tla-ts-mode--and (tla-ts-mode--type-in "THEN" "ELSE")
                         (tla-ts-mode--parent-in "if_then_else"))
       #'tla-ts-mode--parent-start)
     ((and ,(tla-ts-mode--type-in "IN") ,(tla-ts-mode--parent-in "let_in")) parent 0)
     ((and ,(tla-ts-mode--field-is "expression") ,(tla-ts-mode--parent-in "let_in"))
      parent 0)
     ((and ,(tla-ts-mode--type-in "case_box") ,(tla-ts-mode--parent-in "case")) parent 2)
     ((and ,(tla-ts-mode--type-in "PROVE") ,(tla-ts-mode--parent-in "assume_prove"))
      parent 0)
     ((and ,(tla-ts-mode--type-in "else" "elsif" "or")
           ,(tla-ts-mode--parent-in "pcal_if" "pcal_either"))
      parent 0)
     ;; Lists: bullets, proof steps, LET definitions, arguments and PlusCal
     ;; statements line up with the list's first element.  A misaligned /\
     ;; or \/ that parses as an operator joins its list.
     (tla-ts-mode--item-bullet-p tla-ts-mode--enclosing-item 0)
     (,(tla-ts-mode--parent-in "conj_list" "disj_list" "non_terminal_proof")
      first-sibling 0)
     (tla-ts-mode--later-element-p tla-ts-mode--first-element 0)
     (,(tla-ts-mode--parent-in "conj_item" "disj_item") tla-ts-mode--item-expression 0)
     ;; An operator that starts a line lines up the operand after it with
     ;; the one before it.
     tla-ts-mode--operator-rule
     ;; Blank lines in constructs whose next line is a keyword.
     ((and (not tla-ts-mode--node-p) ,(tla-ts-mode--parent-in "if_then_else" "let_in"))
      parent 0)
     ((and (not tla-ts-mode--node-p) ,(tla-ts-mode--parent-in "case")) parent 2)
     ;; Blocks: the first line of a definition body, a proof, a PlusCal
     ;; block and so on is indented from what it belongs to.  How far is a
     ;; matter of style, so a line already indented further stays.
     ,(tla-ts-mode--block-rule
       (tla-ts-mode--and (tla-ts-mode--field-is "definitions")
                         (tla-ts-mode--parent-in "let_in"))
       #'tla-ts-mode--parent-start 4)
     ,(tla-ts-mode--block-rule (tla-ts-mode--parent-in "pcal_algorithm_body")
                               #'tla-ts-mode--pcal-block-owner)
     ,(tla-ts-mode--block-rule (tla-ts-mode--parent-in "pcal_algorithm")
                               #'tla-ts-mode--parent-bol)
     ,(tla-ts-mode--block-rule #'tla-ts-mode--theorem-proof-p
                               #'tla-ts-mode--parent-start 0)
     ;; An operand on its own line lines up with the one before it.
     ,(tla-ts-mode--block-rule (tla-ts-mode--field-is "rhs")
                               #'tla-ts-mode--parent-start 0)
     ,(tla-ts-mode--block-rule #'tla-ts-mode--step-proof-p #'tla-ts-mode--parent-bol)
     ;; A definition body on its own line, from the definition's line.
     ,(tla-ts-mode--block-rule (tla-ts-mode--field-is "definition")
                               #'tla-ts-mode--parent-bol)
     ;; Everything else continues its parent.
     ,(tla-ts-mode--block-rule #'always #'tla-ts-mode--parent-start)))
  "Tree-sitter indentation rules for `tla-ts-mode'.")

(defvar tla-ts-mode--electric-keywords
  '("THEN" "ELSE" "IN" "[]" "/\\" "\\/" "\u2227" "\u2228" "PROVE" "BY"
    "else" "elsif" "or")
  "Keywords whose line is reindented when a space is typed after them.
Each one starts a line whose indentation depends on it.")

(defun tla-ts-mode--electric-indent (char)
  "Reindent a line that starts with a keyword or a closing bracket.
Return `do-indent' if CHAR, just typed, is a space after a keyword of
`tla-ts-mode--electric-keywords' or is a closing bracket, either of them
alone on the line so far.  For `electric-indent-functions'."
  (let ((typed (buffer-substring-no-properties
                (save-excursion (back-to-indentation) (point))
                (point))))
    (and (pcase char
           (?\s (member (string-trim-right typed) tla-ts-mode--electric-keywords))
           ((or ?\) ?\] ?}) (equal typed (string char))))
         'do-indent)))

(defun tla-ts-mode--indent-stops ()
  "Return the alignment stops for the current line, in ascending order.
They are column 0, the columns where nodes start on the previous
non-blank line, and that line's indentation plus
`tla-ts-mode-indent-offset'."
  (save-excursion
    (let ((stops (list 0)))
      (beginning-of-line)
      (when (re-search-backward "[^ \t\n]" nil t)
        (let ((beg (line-beginning-position))
              (end (line-end-position)))
          (push (+ (current-indentation) tla-ts-mode-indent-offset) stops)
          (dolist (capture (treesit-query-capture 'tlaplus "_ @node" beg end))
            (let ((start (treesit-node-start (cdr capture))))
              (when (<= beg start end)
                (push (tla-ts-mode--column start) stops))))))
      (sort (delete-dups stops) #'<))))

(defun tla-ts-mode-reindent ()
  "Reindent the region if it is active, else the whole buffer."
  (interactive)
  (if (use-region-p)
      (indent-region (region-beginning) (region-end))
    (indent-region (point-min) (point-max))))

(defun tla-ts-mode-indent-for-tab ()
  "Indent the current line, or the region if it is active.
Indent as the rules decide; on lines they leave alone (comments), and
when the command is repeated, move the line to the next alignment stop
\(see `tla-ts-mode--indent-stops'), wrapping to column 0."
  (interactive)
  (if (use-region-p)
      (indent-region (region-beginning) (region-end))
    (let* ((tla-ts-mode--indent-undecided nil)
           (repeated (eq last-command this-command))
           (column (current-indentation))
           ;; Where point goes back to: the indentation if it is in it,
           ;; else the same place in the text.
           (in-indentation (<= (current-column) column))
           (from-end (- (point-max) (point))))
      (unless repeated (treesit-indent))
      (when (or repeated tla-ts-mode--indent-undecided)
        (let ((stops (tla-ts-mode--indent-stops)))
          (indent-line-to (or (seq-find (lambda (stop) (> stop column)) stops)
                              (car stops)))
          (unless in-indentation
            (goto-char (- (point-max) from-end)))))
      (when in-indentation
        (back-to-indentation)))))

(defvar-keymap tla-ts-mode-map
  :doc "Keymap for `tla-ts-mode'."
  "TAB" #'tla-ts-mode-indent-for-tab
  "C-j" #'newline-and-indent)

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
definitions, the NEW names of ASSUME ... PROVE, proof DEFINE definitions,
and PlusCal procedure, macro, process and `with' variables."
  (let (names)
    (dolist (child (treesit-node-children node t))
      (pcase (treesit-node-type child)
        ("identifier" (push child names))
        ((or "operator_declaration" "operator_definition" "function_definition"
             "module_definition")
         (push (treesit-node-child-by-field-name child "name") names))
        ((or "quantifier_bound" "tuple_of_identifiers" "recursive_declaration"
             "pcal_proc_decl" "pcal_proc_var_decls" "pcal_proc_var_decl"
             "pcal_macro_decl" "assume_prove" "new" "proof_step"
             "definition_proof_step")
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
           (push (cons "self" (treesit-node-start node)) names))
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
    (add-hook 'electric-indent-functions #'tla-ts-mode--electric-indent nil t)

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
    (add-hook 'eldoc-documentation-functions #'tla-ts-mode-eldoc nil t)
    (add-hook 'xref-backend-functions #'tla-ts-mode-xref-backend nil t)

    (treesit-major-mode-setup)))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.tla\\'" . tla-ts-mode))

(provide 'tla-ts-mode)
;;; tla-ts-mode.el ends here
