;;; quint-ts-mode.el --- Tree-sitter mode for Quint  -*- lexical-binding: t -*-

;;; Commentary:

;; Major mode for Quint specifications, using the tree-sitter-quint
;; grammar of LegacyCodeHQ.  The highlighting rules follow the grammar's
;; own queries/highlights.scm at the pinned commit.  Types, completion,
;; definitions, references, rename and diagnostics come from
;; quint-language-server through eglot.
;;
;; Install the grammar with M-x treesit-install-language-grammar RET quint.

;;; Code:

(require 'treesit)
(eval-when-compile (require 'cl-lib) (require 'rx))

(add-to-list 'treesit-language-source-alist
             '(quint "https://github.com/LegacyCodeHQ/tree-sitter-quint"
                     :commit "92e18fa3106e4884962d6846386f7f6a7ff37be7"))

(defgroup quint-ts nil
  "Major mode for Quint specifications."
  :group 'languages)

(defcustom quint-ts-mode-indent-offset 2
  "Number of spaces for each indentation step in `quint-ts-mode'."
  :type 'natnum
  :safe 'natnump)

(defvar quint-ts-mode--syntax-table
  (let ((table (make-syntax-table)))
    ;; // line comments and /* block comments */.
    (modify-syntax-entry ?/ ". 124b" table)
    (modify-syntax-entry ?* ". 23" table)
    (modify-syntax-entry ?\n "> b" table)
    (modify-syntax-entry ?_ "_" table)
    (modify-syntax-entry ?' "_" table)          ; primed variables: x'
    (dolist (char '(?+ ?- ?= ?< ?> ?! ?% ?^ ?& ?| ?. ?: ?,))
      (modify-syntax-entry char "." table))
    table)
  "Syntax table for `quint-ts-mode'.")

;;;; Font lock

(defconst quint-ts-mode--keywords
  '("action" "all" "any" "as" "assume" "const" "def" "else" "export" "from"
    "if" "import" "match" "module" "nondet" "pure" "run" "temporal" "type"
    "val" "var")
  "Quint keywords.  Qualifiers such as invariant are matched by field.")

(defconst quint-ts-mode--word-operators
  '("and" "iff" "implies" "leadsTo" "or")
  "Quint operators written as words.")

(defconst quint-ts-mode--operators
  '("=" "==" "!=" "<" "<=" ">" ">=" "+" "-" "*" "/" "%" "^" "=>" "->" "...")
  "Quint operators written as symbols.")

(defconst quint-ts-mode--builtins
  '("Bool" "Int" "Nat" "Set" "List" "Map" "Rec" "Tup"
    "allLists" "allListsUpTo" "always" "append" "assert" "assign"
    "applyTo" "chooseSome" "concat" "contains" "enabled" "eq" "eventually"
    "exclude" "exists" "expect" "fail" "fieldNames" "fields" "filter" "flatten"
    "fold" "foldl" "foldr" "forall" "get"
    "getOnlyElement" "head" "iadd" "idiv" "iff" "igt" "igte" "ilt" "ilte"
    "imod" "implies" "imul" "in" "indices" "intersect" "ipow" "isFinite"
    "isub" "ite" "iuminus" "keys" "leadsTo" "length" "map" "mapBy"
    "mustChange" "neq" "next" "not" "nth" "oneOf" "orKeep" "powerset" "put"
    "range" "replaceAt" "reps" "select" "set" "setBy" "setOfMaps"
    "setToMap" "size" "slice" "strongFair" "subseteq" "tail" "then" "to"
    "tuples" "union" "weakFair" "with")
  "Built-in operators of Quint, from builtin.qnt of the Quint compiler.")

(defun quint-ts-mode--names (&rest types)
  "Return a query alternative of TYPES, each a node holding a name."
  (vconcat (mapcar #'list (or types '(identifier qualified_identifier)))))

(defvar quint-ts-mode--font-lock-settings
  (let ((names (quint-ts-mode--names))
        (builtins (rx-to-string `(seq bos (or ,@quint-ts-mode--builtins) eos))))
    (treesit-font-lock-rules
     :language 'quint
     :feature 'comment
     '((documentation_comment) @font-lock-doc-face
       (comment) @font-lock-comment-face
       (hashbang) @font-lock-comment-face)

     :language 'quint
     :feature 'definition
     `((module_definition name: ,names @font-lock-type-face)
       (constant_declaration name: ,names @font-lock-constant-face)
       (assumption_declaration name: ,names @font-lock-constant-face)
       (variable_declaration name: ,names @font-lock-variable-name-face)
       (value_definition name: ,names @font-lock-function-name-face)
       (operator_definition
        name: ,(quint-ts-mode--names 'identifier 'qualified_identifier 'reserved_operator)
        @font-lock-function-name-face)
       (type_alias_declaration name: ,names @font-lock-type-face)
       (uninterpreted_type_declaration name: ,names @font-lock-type-face)
       (sum_type_variant name: (identifier) @font-lock-constant-face)
       (parameter name: ,names @font-lock-variable-name-face)
       (annotated_parameter name: ,names @font-lock-variable-name-face)
       (lambda_expression parameter: ,names @font-lock-variable-name-face)
       (match_arm parameter: (identifier) @font-lock-variable-name-face)
       (nondet_binding name: ,names @font-lock-variable-name-face)
       (tuple_pattern element: ,names @font-lock-variable-name-face)
       (record_pattern field: (identifier) @font-lock-variable-name-face))

     :language 'quint
     :feature 'keyword
     `([,@quint-ts-mode--keywords] @font-lock-keyword-face
       (operator_definition qualifier: _ @font-lock-keyword-face)
       (value_definition qualifier: _ @font-lock-keyword-face)
       [,@quint-ts-mode--word-operators] @font-lock-keyword-face)

     :language 'quint
     :feature 'string
     '((string_literal) @font-lock-string-face)

     :language 'quint
     :feature 'type
     `((primitive_type) @font-lock-type-face
       ["List" "Map" "Set"] @font-lock-type-face
       (type_variable) @font-lock-type-face
       (named_type name: ,names @font-lock-type-face)
       (type_application constructor: ,names @font-lock-type-face)
       (record_row name: (identifier) @font-lock-type-face))

     :language 'quint
     :feature 'module
     `((namespace_access_expression namespace: (identifier) @font-lock-type-face)
       (module_import_declaration module: ,names @font-lock-type-face)
       (module_import_declaration alias: ,names @font-lock-type-face)
       (instance_declaration module: ,names @font-lock-type-face)
       (instance_declaration alias: ,names @font-lock-type-face)
       (wildcard_import_declaration module: ,names @font-lock-type-face)
       (named_import_declaration module: ,names @font-lock-type-face)
       (wildcard_export_declaration module: ,names @font-lock-type-face)
       (named_export_declaration module: ,names @font-lock-type-face)
       (module_export_declaration module: ,names @font-lock-type-face)
       (module_export_declaration alias: ,names @font-lock-type-face)
       (anonymous_instance_declaration module: ,names @font-lock-type-face))

     :language 'quint
     :feature 'constant
     '((boolean_literal) @font-lock-constant-face
       (match_arm variant: (identifier) @font-lock-constant-face)
       (hole) @font-lock-constant-face)

     :language 'quint
     :feature 'number
     '((integer_literal) @font-lock-number-face)

     :language 'quint
     :feature 'builtin
     `((call_expression
        function: (name_reference name: (identifier) @font-lock-builtin-face
                                  (:match ,builtins @font-lock-builtin-face)))
       (ufcs_call_expression
        method: (identifier) @font-lock-builtin-face
        (:match ,builtins @font-lock-builtin-face))
       ((name_reference name: (identifier) @font-lock-builtin-face)
        (:match ,(rx bos (or "Bool" "Int" "Nat") eos) @font-lock-builtin-face)))

     :language 'quint
     :feature 'function
     '(;; Calls of capitalised names build values of sum types.
       (call_expression
        function: (name_reference name: (identifier) @font-lock-constant-face
                                  (:match "\\`[[:upper:]]" @font-lock-constant-face)))
       (call_expression
        function: (name_reference name: (identifier) @font-lock-function-call-face))
       (call_expression
        function: (namespace_access_expression member: (identifier) @font-lock-function-call-face :anchor))
       (ufcs_call_expression
        method: [(identifier) (qualified_identifier)] @font-lock-function-call-face))

     :language 'quint
     :feature 'property
     '((record_literal_field name: (identifier) @font-lock-property-name-face)
       (record_type_field name: (identifier) @font-lock-property-name-face)
       (field_access_expression field: [(identifier) (qualified_identifier)]
                                @font-lock-property-use-face))

     :language 'quint
     :feature 'assignment
     '((primed_identifier name: [(identifier) (qualified_identifier)]
                          @font-lock-variable-name-face))

     :language 'quint
     :feature 'variable
     '((name_reference name: (identifier) @font-lock-variable-use-face)
       (namespace_access_expression member: (identifier) @font-lock-variable-use-face)
       (instance_override name: [(identifier) (qualified_identifier)]
                          @font-lock-variable-use-face))

     :language 'quint
     :feature 'operator
     `([,@quint-ts-mode--operators "'"] @font-lock-operator-face)

     :language 'quint
     :feature 'bracket
     '(["(" ")" "[" "]" "{" "}"] @font-lock-bracket-face)

     :language 'quint
     :feature 'delimiter
     '(["," ":" ";" "|" "." "::"] @font-lock-delimiter-face)

     :language 'quint
     :feature 'error
     :override t
     '((invalid_identifier) @font-lock-warning-face
       (invalid_equality_expression "=" @font-lock-warning-face))))
  "Tree-sitter font-lock settings for `quint-ts-mode'.")

(defconst quint-ts-mode--font-lock-feature-list
  '((comment definition)
    (keyword string type module)
    (constant number builtin function assignment error)
    (property variable operator bracket delimiter))
  "Font-lock features of `quint-ts-mode', by level.")

;;;; Indentation

;; In a complete tree one rule decides every line.  It finds the innermost
;; node that started on an earlier line and holds the line: the line is
;; indented from the line where that node starts, or from the line of its
;; open bracket.
;;
;;   - Inside brackets, a line is indented one step from the line of the
;;     open bracket, and a closing bracket lines up with that line.  When
;;     the first element of ( or [ follows the bracket on its line, the
;;     others line up with it.
;;   - else lines up with its if; a branch is one step past its if or else.
;;   - After val x = ... in an expression, the body stays at the val.
;;   - Variants of a sum type that starts its line line up with the first.
;;   - Any other continuation is one step past the line its node starts on.
;;
;; While typing, the code after point is often missing: a blank line past
;; the end of every node, or a line in an ERROR node.  Such a line goes on
;; from the token before it: one step in after a bracket, = or another
;; token that needs more, else at the start of the element that token ends.

(defconst quint-ts-mode--open-brackets '("{" "(" "[")
  "Opening brackets of Quint.")

(defconst quint-ts-mode--close-brackets '("}" ")" "]")
  "Closing brackets of Quint.")

(defconst quint-ts-mode--module-keywords
  '("action" "assume" "const" "export" "import" "module" "run" "temporal"
    "type" "var")
  "Keywords that start a declaration only allowed directly in a module.")

(defconst quint-ts-mode--continuation-tokens
  '("=" "=>" "->" "else" ":" "and" "or" "implies" "iff" "+" "-" "*" "/" "%" "^"
    "==" "!=" "<" "<=" ">" ">=" "'")
  "Tokens that a line cannot end an expression with.")

(defun quint-ts-mode--line-indentation (pos)
  "Return the position of the first non-blank character on the line of POS."
  (save-excursion (goto-char pos) (back-to-indentation) (point)))

(defun quint-ts-mode--starts-line-p (pos)
  "Return non-nil if only blanks come before POS on its line."
  (= pos (quint-ts-mode--line-indentation pos)))

(defun quint-ts-mode--anchor (node)
  "Return the start of the innermost node holding NODE that begins its line.
Continuation lines of NODE are indented from there.  A match arm or sum
type variant begins its line if its | does.  In an ERROR node, whose
children are loose tokens, it is the indentation of NODE's line."
  (let (start)
    (while (not start)
      (let* ((bar (treesit-node-prev-sibling node))
             (begin (if (equal (treesit-node-type bar) "|")
                        (treesit-node-start bar)
                      (treesit-node-start node)))
             (parent (treesit-node-parent node)))
        (cond ((quint-ts-mode--starts-line-p begin) (setq start begin))
              ((or (null parent) (equal (treesit-node-type parent) "ERROR"))
               (setq start (quint-ts-mode--line-indentation begin)))
              (t (setq node parent)))))
    start))

(defun quint-ts-mode--brackets (node before)
  "Return the open brackets among NODE's children before BEFORE, unclosed.
The innermost comes first.  A closing bracket the parser made up does
not close anything."
  (let (stack)
    (dolist (child (treesit-node-children node))
      (when (< (treesit-node-start child) before)
        (let ((type (treesit-node-type child)))
          (cond ((member type quint-ts-mode--open-brackets) (push child stack))
                ((and (member type quint-ts-mode--close-brackets)
                      (not (treesit-node-check child 'missing)))
                 (pop stack))))))
    stack))

(defun quint-ts-mode--line-anchor (pos)
  "Return the position that lines going on from the line of POS indent from.
That is the indentation of the line of POS, unless the line goes on
with a bracket that opened on an earlier line:

  pure def f(a: int,
             b: int): int = {
    a + b
  }

Then it is the anchor of the line of that bracket."
  (let* ((indentation (quint-ts-mode--line-indentation pos))
         (node (treesit-node-at indentation))
         earlier)
    (while (and node (not earlier))
      (let (stack)
        (dolist (child (treesit-node-children node))
          (let ((type (treesit-node-type child))
                (start (treesit-node-start child)))
            (cond ((>= start pos))
                  ((member type quint-ts-mode--open-brackets) (push child stack))
                  ((member type quint-ts-mode--close-brackets)
                   (let ((opened (pop stack)))
                     (when (and opened (>= start indentation)
                                (< (treesit-node-start opened) indentation))
                       (setq earlier opened))))))))
      (setq node (treesit-node-parent node)))
    (if earlier (quint-ts-mode--line-anchor (treesit-node-start earlier)) indentation)))

(defun quint-ts-mode--trailing-comment (bol)
  "Return the comment after code at the end of the line before BOL, or nil."
  (save-excursion
    (goto-char bol)
    (when (zerop (forward-line -1))
      (end-of-line)
      (skip-chars-backward " \t")
      (let ((comment (and (> (point) (point-min)) (treesit-node-at (1- (point))))))
        (and comment
             (equal (treesit-node-type comment) "comment")
             (not (quint-ts-mode--starts-line-p (treesit-node-start comment)))
             comment)))))

(defun quint-ts-mode--holder (node parent bol)
  "Return the innermost node that started before the line of BOL and holds it.
NODE and PARENT are as given to an indentation rule.  Return a cons
\(HOLDER . CHILD), where CHILD is the child of HOLDER on the line, or nil."
  (let ((line-start (save-excursion (goto-char bol) (line-beginning-position)))
        (child node)
        (holder (or parent (and node (treesit-node-parent node)))))
    (while (and holder
                (treesit-node-parent holder)
                (>= (treesit-node-start holder) line-start))
      (setq child holder
            holder (treesit-node-parent holder)))
    (when (and child (not (treesit-node-eq (treesit-node-parent child) holder)))
      ;; NODE is nil on a blank line: find the child holding BOL.
      (setq child nil))
    (unless child
      (setq child (seq-find (lambda (c) (and (<= (treesit-node-start c) bol)
                                             (< bol (treesit-node-end c))))
                            (and holder (treesit-node-children holder)))))
    (and holder (cons holder child))))

(defun quint-ts-mode--bracket-indent (open child bol)
  "Return (ANCHOR . OFFSET) for the line at BOL inside the bracket OPEN.
CHILD is the node on the line, if any."
  (let ((next (treesit-node-next-sibling open)))
    (cond
     ((and child (member (treesit-node-type child) quint-ts-mode--close-brackets))
      (cons (quint-ts-mode--line-anchor (treesit-node-start open)) 0))
     ;; f(a,
     ;;   b): line up with the first element.
     ((and (member (treesit-node-type open) '("(" "["))
           next
           (< (treesit-node-start next) bol)
           (not (member (treesit-node-type next) quint-ts-mode--close-brackets))
           (= (line-number-at-pos (treesit-node-start next))
              (line-number-at-pos (treesit-node-start open))))
      (cons (treesit-node-start next) 0))
     (t (cons (quint-ts-mode--line-anchor (treesit-node-start open))
              quint-ts-mode-indent-offset)))))

;;;;; Incomplete code

(defun quint-ts-mode--token-before (pos)
  "Return the last token that ends at or before POS, or nil."
  (save-excursion
    (goto-char pos)
    (skip-chars-backward " \t\n")
    (when (> (point) (point-min))
      (let ((node (treesit-node-at (1- (point)))))
        ;; At the end of the buffer treesit-node-at may give the first
        ;; token after (point): take the one before.
        (while (and node (> (treesit-node-start node) (1- (point))))
          (setq node (treesit-node-prev-sibling node)))
        node))))

(defun quint-ts-mode--open-bracket-before (token bol)
  "Return the innermost bracket opened before BOL holding TOKEN, or nil."
  (let ((node (treesit-node-parent token)) open)
    (while (and node (not open))
      (setq open (car (quint-ts-mode--brackets node bol))
            node (treesit-node-parent node)))
    open))

(defun quint-ts-mode--if-condition-end-p (token)
  "Return non-nil if TOKEN is the ) closing the condition of an if."
  (and (equal (treesit-node-type token) ")")
       (let ((node (treesit-node-prev-sibling token)) (depth 0) found)
         (while (and node (not found))
           (pcase (treesit-node-type node)
             (")" (setq depth (1+ depth)))
             ("(" (if (zerop depth)
                      (setq found (or (equal (treesit-node-type (treesit-node-prev-sibling node)) "if")
                                      'no))
                    (setq depth (1- depth)))))
           (setq node (treesit-node-prev-sibling node)))
         (eq found t))))

(defun quint-ts-mode--matching-open (close)
  "Return the open bracket that the bracket CLOSE closes, from its siblings."
  (let ((node (treesit-node-prev-sibling close)) (depth 0) open)
    (while (and node (not open))
      (let ((type (treesit-node-type node)))
        (cond ((member type quint-ts-mode--close-brackets) (setq depth (1+ depth)))
              ((member type quint-ts-mode--open-brackets)
               (if (zerop depth) (setq open node) (setq depth (1- depth))))))
      (setq node (treesit-node-prev-sibling node)))
    open))

(defun quint-ts-mode--incomplete-indent (first bol)
  "Return (ANCHOR . OFFSET) for the line at BOL, going on from the code before.
FIRST is the token at BOL, or nil on a blank line."
  (let* ((type (and first (treesit-node-type first)))
         (token (quint-ts-mode--token-before bol))
         (token-type (and token (treesit-node-type token))))
    (cond
     ((null token) (cons (point-min) 0))
     ;; }  lines up with the line of its {
     ((and (member type quint-ts-mode--close-brackets)
           (or (quint-ts-mode--matching-open first)
               (quint-ts-mode--open-bracket-before token bol)))
      (cons (quint-ts-mode--line-anchor
             (treesit-node-start (or (quint-ts-mode--matching-open first)
                                     (quint-ts-mode--open-bracket-before token bol))))
            0))
     ;; A declaration only allowed in a module lines up with the others.
     ((and (member type quint-ts-mode--module-keywords)
           (let ((open (quint-ts-mode--open-bracket-before token bol)))
             (while (and open (not (equal (treesit-node-type
                                           (treesit-node-prev-sibling
                                            (treesit-node-prev-sibling open)))
                                          "module")))
               (setq open (quint-ts-mode--open-bracket-before
                           open (treesit-node-start open))))
             (and open (quint-ts-mode--bracket-indent open nil bol)))))
     ;; else  lines up with its if
     ((and (equal type "else")
           (let ((node (treesit-node-prev-sibling first)))
             (while (and node (not (equal (treesit-node-type node) "if")))
               (setq node (treesit-node-prev-sibling node)))
             (and node (cons (quint-ts-mode--anchor node) 0)))))
     ;; f(a,
     ;;   b
     ((and (equal token-type ",")
           (let ((open (quint-ts-mode--open-bracket-before token bol)))
             (and open
                  (= (line-number-at-pos (treesit-node-start open))
                     (line-number-at-pos (treesit-node-start token)))
                  (quint-ts-mode--bracket-indent open nil bol)))))
     ((member token-type quint-ts-mode--open-brackets)
      (quint-ts-mode--bracket-indent token nil bol))
     ((or (member token-type quint-ts-mode--continuation-tokens)
          (quint-ts-mode--if-condition-end-p token))
      (cons (quint-ts-mode--line-anchor (treesit-node-start token))
            quint-ts-mode-indent-offset))
     ;; init
     ;;   .then(a)
     ;;   .then(b)
     ((equal type ".")
      (let ((previous (quint-ts-mode--line-indentation (treesit-node-start token))))
        (if (equal (treesit-node-type (treesit-node-at previous)) ".")
            (cons previous 0)
          (cons (quint-ts-mode--line-anchor (treesit-node-start token))
                quint-ts-mode-indent-offset))))
     ;; After a whole element: the next one lines up with it.
     (t (cons (quint-ts-mode--anchor (quint-ts-mode--element-ending token)) 0)))))

(defun quint-ts-mode--element-ending (token)
  "Return the largest complete node that ends with TOKEN.
For a comma, that is the node before it."
  (let ((node (if (equal (treesit-node-type token) ",")
                  (or (treesit-node-prev-sibling token) token)
                token)))
    (while (let ((parent (treesit-node-parent node)))
             (and parent
                  (= (treesit-node-end parent) (treesit-node-end node))
                  (not (treesit-node-check parent 'has-error))))
      (setq node (treesit-node-parent node)))
    node))

(defun quint-ts-mode--in-error-p (node)
  "Return non-nil if NODE is inside an ERROR node."
  (treesit-parent-until node (lambda (n) (equal (treesit-node-type n) "ERROR"))))

(defun quint-ts-mode--indent-rule (node parent bol)
  "Return (ANCHOR . OFFSET) for the line at BOL, from NODE and PARENT."
  (pcase-let* ((`(,holder . ,child) (or (quint-ts-mode--holder node parent bol)
                                        (list nil)))
               (type (and holder (treesit-node-type holder))))
    (cond
     ;; Inside a comment or string spanning lines: keep the line as it is.
     ((member type '("comment" "documentation_comment" "string_literal"))
      (cons bol 0))
     ;; x = 1   // a comment
     ;;         // that goes on: stays lined up with it.
     ((and (equal (and child (treesit-node-type child)) "comment")
           (when-let* ((comment (quint-ts-mode--trailing-comment bol)))
             (and (= (save-excursion (goto-char bol) (current-column))
                     (save-excursion (goto-char (treesit-node-start comment))
                                     (current-column)))
                  (cons (treesit-node-start comment) 0)))))
     ((or (null holder)
          (equal type "ERROR")
          (and (equal type "source_file")
               (or (null node) (treesit-node-check holder 'has-error))))
      (if (and (equal type "source_file") node (not (quint-ts-mode--in-error-p node))
               (not (treesit-node-check node 'has-error)))
          (cons (point-min) 0)
        (quint-ts-mode--incomplete-indent
         (and node (treesit-node-at bol)) bol)))
     ((equal type "source_file") (cons (point-min) 0))
     ((car (quint-ts-mode--brackets holder bol))
      (quint-ts-mode--bracket-indent (car (quint-ts-mode--brackets holder bol)) child bol))
     ((equal type "if_expression")
      (cons (quint-ts-mode--anchor holder)
            (if (equal (and child (treesit-node-type child)) "else")
                0
              quint-ts-mode-indent-offset)))
     ;; val x = ...
     ;; body, or a comment before it
     ((equal type "nested_definition_expression")
      (cons (quint-ts-mode--anchor holder) 0))
     ;; type T =
     ;;   | A
     ;;   | B
     ((and (equal type "sum_type")
           (quint-ts-mode--starts-line-p (treesit-node-start holder)))
      (cons (treesit-node-start holder) 0))
     (t (cons (quint-ts-mode--anchor holder) quint-ts-mode-indent-offset)))))

(defun quint-ts-mode--electric-indent (char)
  "Reindent the line when CHAR is a space ending an else that starts the line."
  (and (eq char ?\s)
       (let ((token (quint-ts-mode--token-before (point))))
         (and token
              (equal (treesit-node-type token) "else")
              (quint-ts-mode--starts-line-p (treesit-node-start token))
              'do-indent))))

(defvar quint-ts-mode--indent-rules
  `((quint ,#'quint-ts-mode--indent-rule))
  "Tree-sitter indentation rules for `quint-ts-mode'.")

;;;; Navigation

(defconst quint-ts-mode--definition-types
  '("module_definition" "operator_definition" "value_definition"
    "constant_declaration" "variable_declaration" "assumption_declaration"
    "type_alias_declaration" "uninterpreted_type_declaration")
  "Node types that define a name.")

(defun quint-ts-mode--defun-name (node)
  "Return the name defined by NODE, or nil."
  (when (member (treesit-node-type node) quint-ts-mode--definition-types)
    (when-let* ((name (treesit-node-child-by-field-name node "name")))
      (treesit-node-text name t))))

(defun quint-ts-mode--top-level-p (node)
  "Return non-nil if NODE is a definition directly in a module."
  (equal (treesit-node-type (treesit-node-parent node)) "module_definition"))

(defun quint-ts-mode--qualifier (node)
  "Return the qualifier of the definition NODE: action, pure def, val..."
  (let ((words (seq-take-while
                (lambda (child) (not (equal (treesit-node-field-name child) "name")))
                (treesit-node-children node))))
    (mapconcat (lambda (child) (treesit-node-text child t)) words " ")))

(defun quint-ts-mode--imenu-kind-p (kinds)
  "Return a predicate for top-level operator definitions qualified by KINDS."
  (lambda (node)
    (and (quint-ts-mode--top-level-p node)
         (member (quint-ts-mode--qualifier node) kinds))))

(defconst quint-ts-mode--imenu-settings
  `(("Module" "\\`module_definition\\'" nil nil)
    ("Type" ,(rx bos (or "type_alias_declaration" "uninterpreted_type_declaration") eos)
     quint-ts-mode--top-level-p nil)
    ("Constant" "\\`constant_declaration\\'" nil nil)
    ("Assumption" "\\`assumption_declaration\\'" nil nil)
    ("Variable" "\\`variable_declaration\\'" nil nil)
    ("Value" "\\`value_definition\\'" quint-ts-mode--top-level-p nil)
    ("Function" "\\`operator_definition\\'"
     ,(quint-ts-mode--imenu-kind-p '("def" "pure def")) nil)
    ("Action" "\\`operator_definition\\'" ,(quint-ts-mode--imenu-kind-p '("action")) nil)
    ("Temporal" "\\`operator_definition\\'" ,(quint-ts-mode--imenu-kind-p '("temporal")) nil)
    ("Invariant" "\\`operator_definition\\'"
     ,(quint-ts-mode--imenu-kind-p '("invariant" "observation")) nil)
    ("Run" "\\`operator_definition\\'" ,(quint-ts-mode--imenu-kind-p '("run")) nil))
  "Imenu settings for `quint-ts-mode'.")

(defun quint-ts-mode--outline-p (node)
  "Return non-nil if NODE heads an outline section: a module or definition."
  (and (member (treesit-node-type node) quint-ts-mode--definition-types)
       (or (equal (treesit-node-type node) "module_definition")
           (quint-ts-mode--top-level-p node))))

(defconst quint-ts-mode--thing-settings
  `((quint
     (sexp (not ,(rx bos (or "{" "}" "(" ")" "[" "]" "," ":" "." "|") eos)))
     (list ,(rx bos (or "record_literal" "record_type" "tuple_literal" "tuple_type"
                        "list_literal" "all_expression" "any_expression"
                        "and_block_expression" "or_block_expression"
                        "block_expression" "match_expression"
                        "parenthesized_expression" "call_expression"
                        "module_definition")
                eos))
     (sentence ,(regexp-opt quint-ts-mode--definition-types 'symbols))
     (comment ,(rx bos (or "comment" "documentation_comment") eos))
     (string "\\`string_literal\\'")
     (text ,(rx bos (or "comment" "documentation_comment" "string_literal") eos))))
  "Things for `treesit-thing-settings' in `quint-ts-mode'.")

;;;; Folding

;; Registered with treesit-fold when it loads.  A bracketed node folds
;; between its brackets, another definition after its first line.

(defvar treesit-fold-range-alist)
(declare-function treesit-fold--cons-add "treesit-fold-util" (&rest args))

(defun quint-ts-mode--fold-brackets (node offset)
  "Return the range between the outermost brackets of NODE, moved by OFFSET."
  (let* ((children (treesit-node-children node))
         (open (seq-find (lambda (c) (member (treesit-node-type c) quint-ts-mode--open-brackets))
                         children))
         (close (seq-find (lambda (c) (member (treesit-node-type c) quint-ts-mode--close-brackets))
                          (reverse children))))
    (when (and open close)
      (let ((beg (treesit-node-end open))
            (end (treesit-node-start close)))
        (when (< beg end)
          (treesit-fold--cons-add (cons beg end) offset))))))

(defun quint-ts-mode--fold-after-first-line (node offset)
  "Return the range of NODE after its first line, moved by OFFSET.
The range ends at NODE's last non-blank character, so a fold keeps the
line break after it."
  (let ((beg (save-excursion (goto-char (treesit-node-start node)) (line-end-position)))
        (end (save-excursion (goto-char (treesit-node-end node))
                             (skip-chars-backward " \t\n")
                             (point))))
    (when (< beg end)
      (treesit-fold--cons-add (cons beg end) offset))))

(defun quint-ts-mode--fold-definition (node offset)
  "Fold the definition NODE: between its brackets if its body is bracketed."
  (let ((body (or (treesit-node-child-by-field-name node "body")
                  (treesit-node-child-by-field-name node "value"))))
    (if (and body (quint-ts-mode--fold-brackets body 0)
             (= (line-number-at-pos (treesit-node-start body))
                (line-number-at-pos (treesit-node-start node))))
        (quint-ts-mode--fold-brackets body offset)
      (quint-ts-mode--fold-after-first-line node offset))))

(defconst quint-ts-mode--fold-rules
  `((module_definition . quint-ts-mode--fold-brackets)
    (operator_definition . quint-ts-mode--fold-definition)
    (value_definition . quint-ts-mode--fold-definition)
    (type_alias_declaration . quint-ts-mode--fold-definition)
    ,@(mapcar (lambda (type) (cons type 'quint-ts-mode--fold-brackets))
              '(all_expression any_expression and_block_expression or_block_expression
                block_expression match_expression record_literal record_type
                list_literal tuple_literal call_expression ufcs_call_expression
                instance_declaration anonymous_instance_declaration))
    (comment . quint-ts-mode--fold-after-first-line)
    (documentation_comment . quint-ts-mode--fold-after-first-line))
  "Fold rules for treesit-fold in `quint-ts-mode'.")

(with-eval-after-load 'treesit-fold
  (setf (alist-get 'quint-ts-mode treesit-fold-range-alist) quint-ts-mode--fold-rules))

;;;; Mode

(autoload 'quint-ts-mode-completion-at-point "quint-ts-mode-completion")

(defvar-keymap quint-ts-mode-map
  :doc "Keymap for `quint-ts-mode'."
  "C-j" #'newline-and-indent)

;;;###autoload
(define-derived-mode quint-ts-mode prog-mode "Quint"
  "Major mode for Quint specifications, using tree-sitter."
  :syntax-table quint-ts-mode--syntax-table
  (setq-local indent-tabs-mode nil)
  (setq-local comment-start "// ")
  (setq-local comment-end "")
  (setq-local comment-start-skip (rx (or (seq "/" (+ "/")) (seq "/" (+ "*"))) (* (syntax whitespace))))
  (setq-local comment-end-skip (rx (* (syntax whitespace)) (group (or (syntax comment-end) (seq (+ "*") "/")))))
  (setq-local electric-indent-chars (append "{}()[]|" electric-indent-chars))
  (add-hook 'electric-indent-functions #'quint-ts-mode--electric-indent nil t)
  (add-hook 'completion-at-point-functions #'quint-ts-mode-completion-at-point nil t)
  (when (treesit-ready-p 'quint)
    (setq-local treesit-primary-parser (treesit-parser-create 'quint))
    (setq-local treesit-font-lock-settings quint-ts-mode--font-lock-settings
                treesit-font-lock-feature-list quint-ts-mode--font-lock-feature-list)
    (setq-local treesit-simple-indent-rules quint-ts-mode--indent-rules)
    (setq-local treesit-defun-type-regexp (regexp-opt quint-ts-mode--definition-types 'symbols)
                treesit-defun-name-function #'quint-ts-mode--defun-name
                treesit-defun-tactic 'top-level)
    (setq-local treesit-simple-imenu-settings quint-ts-mode--imenu-settings)
    (setq-local treesit-outline-predicate #'quint-ts-mode--outline-p)
    (setq-local treesit-thing-settings quint-ts-mode--thing-settings)
    (treesit-major-mode-setup)))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.qnt\\'" . quint-ts-mode))

(provide 'quint-ts-mode)
;;; quint-ts-mode.el ends here
