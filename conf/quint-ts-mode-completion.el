;;; quint-ts-mode-completion.el --- Completion for quint-ts-mode -*- lexical-binding: t -*-

;;; Commentary:

;; Completion at point for Quint, from the tree-sitter tree:
;;
;;   - names bound around point: parameters, lambda and match arm
;;     bindings, nondet bindings and nested val/def;
;;   - the definitions of the module, including sum type constructors;
;;   - the names it imports, from modules in the same buffer or from
;;     the files named in `from "./file"';
;;   - built-in operators, with their signature and documentation read
;;     from builtin.qnt of the installed quint;
;;   - keywords.
;;
;; After `x.' only operators and record fields are offered; after `M::'
;; only the names of the module imported as M.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'treesit)

(declare-function quint-ts-mode--qualifier "quint-ts-mode")
(defvar quint-ts-mode--builtins)
(defvar quint-ts-mode--definition-types)
(defvar quint-ts-mode--keywords)
(defvar quint-ts-mode--word-operators)

(defcustom quint-ts-mode-builtin-file nil
  "The builtin.qnt file of the Quint compiler, with the built-in operators.
When nil, it is looked up next to the installed quint program."
  :type '(choice (const :tag "Next to quint" nil) file)
  :group 'quint-ts)

;;;; Names in a tree

(defun quint-ts-mode--pattern-names (node)
  "Return the identifier nodes bound by the name or pattern NODE."
  (pcase (and node (treesit-node-type node))
    ((or "identifier" "qualified_identifier") (list node))
    ((or "tuple_pattern" "record_pattern")
     (seq-filter (lambda (child) (equal (treesit-node-type child) "identifier"))
                 (treesit-node-children node t)))))

(defun quint-ts-mode--field-nodes (node field)
  "Return the children of NODE in FIELD."
  (seq-filter (lambda (child) (equal (treesit-node-field-name child) field))
              (treesit-node-children node)))

(defun quint-ts-mode--parameter-names (node)
  "Return the identifier nodes of the parameters of NODE."
  (mapcan (lambda (parameter)
            (if (member (treesit-node-type parameter) '("parameter" "annotated_parameter"))
                (quint-ts-mode--pattern-names
                 (treesit-node-child-by-field-name parameter "name"))
              (quint-ts-mode--pattern-names parameter)))
          (quint-ts-mode--field-nodes node "parameter")))

(defun quint-ts-mode--declaration-kind (node)
  "Return the kind of the declaration NODE, as a string."
  (pcase (treesit-node-type node)
    ("constant_declaration" "const")
    ("variable_declaration" "var")
    ("assumption_declaration" "assume")
    ((or "type_alias_declaration" "uninterpreted_type_declaration") "type")
    (_ (let ((qualifier (quint-ts-mode--qualifier node)))
         (if (string-empty-p qualifier) "def" qualifier)))))

(defun quint-ts-mode--documentation (node)
  "Return the text of the /// comments just before NODE, or nil."
  (let ((comment (treesit-node-prev-sibling node)) lines)
    (while (equal (treesit-node-type comment) "documentation_comment")
      (push (replace-regexp-in-string "\\`/// ?" ""
                                      (string-trim-right (treesit-node-text comment t)))
            lines)
      (setq comment (treesit-node-prev-sibling comment)))
    (and lines (string-join lines "\n"))))

(defun quint-ts-mode--signature (node)
  "Return the first line of the definition NODE, without its body."
  (let* ((body (or (treesit-node-child-by-field-name node "body")
                   (treesit-node-child-by-field-name node "value")))
         (text (buffer-substring-no-properties
                (treesit-node-start node)
                (if body (treesit-node-start body) (treesit-node-end node)))))
    (string-trim-right (car (split-string text "\n")) "[ \t=]+")))

(defun quint-ts-mode--candidate (name kind &optional node source)
  "Return NAME as a completion candidate of KIND.
NODE is its definition, if any; SOURCE the module it is imported from."
  (propertize name
              'quint-kind kind
              'quint-arity (and node (length (quint-ts-mode--field-nodes node "parameter")))
              'quint-source source
              'quint-signature (and node (quint-ts-mode--signature node))
              'quint-doc (and node (quint-ts-mode--documentation node))))

(defun quint-ts-mode--declaration-candidates (declarations &optional source)
  "Return the candidates defined by DECLARATIONS, imported from SOURCE."
  (let (candidates)
    (dolist (node declarations)
      (let ((type (treesit-node-type node)))
        (when (member type quint-ts-mode--definition-types)
          (unless (equal type "module_definition")
            (let ((kind (quint-ts-mode--declaration-kind node)))
              (dolist (name (quint-ts-mode--pattern-names
                             (treesit-node-child-by-field-name node "name")))
                (push (quint-ts-mode--candidate (treesit-node-text name t) kind node source)
                      candidates))))
          ;; type T = A | B(int): the constructors.
          (when-let* ((sum (and (equal type "type_alias_declaration")
                                (treesit-node-child-by-field-name node "value")))
                      ((equal (treesit-node-type sum) "sum_type")))
            (dolist (variant (treesit-node-children sum t))
              (when-let* ((name (treesit-node-child-by-field-name variant "name")))
                (push (quint-ts-mode--candidate (treesit-node-text name t) "constructor"
                                                node source)
                      candidates)))))))
    (nreverse candidates)))

(defun quint-ts-mode--module-declarations (module)
  "Return the declaration nodes of the module definition MODULE."
  (seq-remove (lambda (child) (member (treesit-node-type child) '("comment" "documentation_comment")))
              (treesit-node-children module t)))

(defun quint-ts-mode--module-named (root name)
  "Return the module definition called NAME under ROOT, or nil."
  (seq-find (lambda (node)
              (equal (treesit-node-text (treesit-node-child-by-field-name node "name") t)
                     name))
            (quint-ts-mode--modules root)))

;;;; Imports

;; A module entry is (CANDIDATES FIELDS EXPORTS): the names the module
;; defines, the record fields it declares, and the modules it re-exports
;; with `export M.*', as (NAME . FILE).  FILE is nil for a module of the
;; same file.  Entries of other files are cached until the file changes;
;; re-exports are followed when a module is looked up, so a changed
;; file is seen by every module that re-exports it.

(defvar quint-ts-mode--file-cache (make-hash-table :test #'equal)
  "Map of a file name to (MODIFICATION-TIME . MODULES).
MODULES maps the name of each module in the file to its entry.")

(defun quint-ts-mode--modules (root)
  "Return the module definitions under ROOT."
  (treesit-filter-child root (lambda (node) (equal (treesit-node-type node) "module_definition"))))

(defun quint-ts-mode--node-field-text (node field)
  "Return the text of the child of NODE in FIELD, or nil."
  (when-let* ((child (treesit-node-child-by-field-name node field)))
    (treesit-node-text child t)))

(defun quint-ts-mode--import-file (import)
  "Return the file the declaration IMPORT names in its from clause, or nil.
The name is relative to `default-directory'."
  (when-let* ((source (quint-ts-mode--node-field-text import "source")))
    (let ((file (expand-file-name (string-trim source "\"" "\""))))
      (seq-find #'file-readable-p (list (concat file ".qnt") file)))))

(defconst quint-ts-mode--import-types
  '("wildcard_import_declaration" "named_import_declaration"
    "module_import_declaration" "instance_declaration"
    "anonymous_instance_declaration")
  "Node types that import a module.")

(defun quint-ts-mode--module-entry (module)
  "Return the entry of the module definition MODULE."
  (let* ((name (quint-ts-mode--node-field-text module "name"))
         (declarations (quint-ts-mode--module-declarations module))
         (sources (mapcan (lambda (node)
                            (when (member (treesit-node-type node) quint-ts-mode--import-types)
                              (list (cons (quint-ts-mode--node-field-text node "module")
                                          (quint-ts-mode--import-file node)))))
                          declarations)))
    (list (quint-ts-mode--declaration-candidates declarations name)
          (quint-ts-mode--field-candidates declarations)
          (mapcan (lambda (node)
                    (when (equal (treesit-node-type node) "wildcard_export_declaration")
                      (let ((exported (quint-ts-mode--node-field-text node "module")))
                        (list (or (assoc exported sources) (list exported))))))
                  declarations))))

(defun quint-ts-mode--file-modules (file)
  "Return an alist of the modules in the Quint FILE and their entries."
  (let ((time (file-attribute-modification-time (file-attributes file)))
        (cached (gethash file quint-ts-mode--file-cache)))
    (if (and cached (equal (car cached) time))
        (cdr cached)
      (let ((modules
             (with-temp-buffer
               (setq default-directory (file-name-directory file))
               (insert-file-contents file)
               (mapcar (lambda (module)
                         (cons (quint-ts-mode--node-field-text module "name")
                               (quint-ts-mode--module-entry module)))
                       (quint-ts-mode--modules
                        (treesit-parser-root-node (treesit-parser-create 'quint)))))))
        (puthash file (cons time modules) quint-ts-mode--file-cache)
        modules))))

(defun quint-ts-mode--resolve-module (name file root &optional seen)
  "Return (CANDIDATES . FIELDS) of the module NAME, with its re-exports.
The module is in FILE, or under ROOT when FILE is nil.  SEEN lists the
modules already followed, against export cycles."
  (let ((entry (if file
                   (ignore-errors (alist-get name (quint-ts-mode--file-modules file)
                                             nil nil #'equal))
                 (when-let* ((node (quint-ts-mode--module-named root name)))
                   (quint-ts-mode--module-entry node))))
        (key (cons name file)))
    (when (and entry (not (member key seen)))
      (push key seen)
      (let ((candidates (nth 0 entry)) (fields (nth 1 entry)))
        (pcase-dolist (`(,exported . ,exported-file) (nth 2 entry))
          ;; A module of the same file as the exporting one.
          (let ((more (quint-ts-mode--resolve-module
                       exported (or exported-file file) root seen)))
            (setq candidates (append candidates (car more))
                  fields (append fields (cdr more)))))
        (cons candidates fields)))))

(defun quint-ts-mode--imported-module (import root)
  "Return (CANDIDATES . FIELDS) of the module that IMPORT names.
The module is looked for in the file of its from clause, else under ROOT."
  (quint-ts-mode--resolve-module (quint-ts-mode--node-field-text import "module")
                                 (quint-ts-mode--import-file import)
                                 root))

(defun quint-ts-mode--imports (declarations root)
  "Return the imports among DECLARATIONS as (NAMESPACE CANDIDATES FIELDS).
NAMESPACE is nil for names imported unqualified.  FIELDS are the record
fields the module declares.  ROOT is the root of the tree, for modules
of the same file."
  (let (imports)
    (dolist (node declarations)
      (pcase (treesit-node-type node)
        ((or "wildcard_import_declaration" "anonymous_instance_declaration")
         (let ((module (quint-ts-mode--imported-module node root)))
           (push (list nil (car module) (cdr module)) imports)))
        ("named_import_declaration"
         (let ((name (quint-ts-mode--node-field-text node "name"))
               (module (quint-ts-mode--imported-module node root)))
           (push (list nil (seq-filter (lambda (candidate) (equal candidate name))
                                       (car module))
                       (cdr module))
                 imports)))
        ((or "module_import_declaration" "instance_declaration")
         (let ((alias (or (quint-ts-mode--node-field-text node "alias")
                          (quint-ts-mode--node-field-text node "module")))
               (module (quint-ts-mode--imported-module node root)))
           (push (list alias (car module) (cdr module)) imports)))))
    (nreverse imports)))

;;;; Built-in operators

(defvar quint-ts-mode--builtin-cache nil
  "Cons of the builtin.qnt file read and its candidates.")

(defun quint-ts-mode--builtin-file ()
  "Return the builtin.qnt file of the installed quint, or nil."
  (or quint-ts-mode-builtin-file
      (when-let* ((program (executable-find "quint"))
                  (file (expand-file-name "builtin.qnt"
                                          (file-name-directory (file-truename program)))))
        (and (file-readable-p file) file))))

(defun quint-ts-mode--builtin-candidates ()
  "Return the built-in operators as candidates.
Those of builtin.qnt come first, with their signature and documentation,
then the others of `quint-ts-mode--builtins', such as Set and tuples."
  (let ((file (quint-ts-mode--builtin-file)))
    (unless (equal (car quint-ts-mode--builtin-cache) file)
      (let ((documented
             (and file
                  (ignore-errors
                    (mapcar (lambda (candidate)
                              (propertize (copy-sequence candidate)
                                          'quint-kind "builtin" 'quint-source nil))
                            (car (alist-get "builtin" (quint-ts-mode--file-modules file)
                                            nil nil #'equal)))))))
        (setq quint-ts-mode--builtin-cache
              (cons file
                    (append documented
                            (mapcar (lambda (name) (propertize name 'quint-kind "builtin"))
                                    (seq-difference quint-ts-mode--builtins documented)))))))
    (cdr quint-ts-mode--builtin-cache)))

;;;; Names in scope at point

(defun quint-ts-mode--local-candidates (node pos)
  "Return the names bound around NODE that are in scope at POS."
  (let (candidates)
    (cl-flet ((add (names)
                (dolist (name names)
                  (push (quint-ts-mode--candidate (treesit-node-text name t) "local")
                        candidates))))
      (while node
        (pcase (treesit-node-type node)
          ((or "operator_definition" "lambda_expression" "match_arm")
           (add (quint-ts-mode--parameter-names node)))
          ("block_expression"
           (dolist (binding (quint-ts-mode--field-nodes node "binding"))
             (when (<= (treesit-node-end binding) pos)
               (add (quint-ts-mode--pattern-names
                     (treesit-node-child-by-field-name binding "name"))))))
          ("nested_definition_expression"
           (let ((definition (treesit-node-child-by-field-name node "definition")))
             (when (and definition (<= (treesit-node-end definition) pos))
               (add (quint-ts-mode--pattern-names
                     (treesit-node-child-by-field-name definition "name")))))))
        (setq node (treesit-node-parent node))))
    (nreverse candidates)))

(defun quint-ts-mode--module-at (node)
  "Return the module definition holding NODE, or nil."
  (treesit-parent-until node (lambda (n) (equal (treesit-node-type n) "module_definition")) t))

(defun quint-ts-mode--top-level-declarations (node)
  "Return the declarations of the module holding NODE.
When the module does not parse as one, return every declaration whose
parent is a module or an ERROR node."
  (if-let* ((module (quint-ts-mode--module-at node)))
      (quint-ts-mode--module-declarations module)
    (let (declarations)
      (treesit-search-subtree
       (treesit-buffer-root-node 'quint)
       (lambda (n)
         (when (and (member (treesit-node-type (treesit-node-parent n))
                            '("module_definition" "ERROR"))
                    (treesit-node-check n 'named))
           (push n declarations))
         nil))
      (nreverse declarations))))

(defun quint-ts-mode--field-candidates (declarations)
  "Return the record field names declared in DECLARATIONS."
  (let (names)
    (dolist (declaration declarations)
      (treesit-search-subtree
       declaration
       (lambda (n)
         (when (member (treesit-node-type n) '("record_type_field" "record_literal_field"))
           (when-let* ((name (treesit-node-child-by-field-name n "name")))
             (push (quint-ts-mode--candidate (treesit-node-text name t) "field") names)))
         nil)))
    names))

(defun quint-ts-mode--completion-candidates (node beg)
  "Return the completion candidates for the name starting at BEG in NODE."
  (let* ((root (treesit-buffer-root-node 'quint))
         (declarations (quint-ts-mode--top-level-declarations node))
         (imports (quint-ts-mode--imports declarations root))
         (namespace (and (eq (char-before beg) ?:) (eq (char-before (1- beg)) ?:)
                         (save-excursion
                           (goto-char (- beg 2))
                           (buffer-substring-no-properties
                            (progn (skip-chars-backward "[:alnum:]_") (point)) (- beg 2)))))
         ;; x.f, but not the spread ...x
         (method (and (eq (char-before beg) ?.) (not (eq (char-before (1- beg)) ?.))))
         (parent (treesit-node-parent node))
         (field (equal (treesit-node-type parent) "record_literal_field"))
         ;; import M.* from "file": M
         (import (and (member (treesit-node-type parent) quint-ts-mode--import-types)
                      (equal (treesit-node-field-name node) "module")
                      parent))
         ;; import M(N = 3).*: N, a constant of M
         (instance (and (equal (treesit-node-type parent) "instance_override")
                        (equal (treesit-node-field-name node) "name")
                        (treesit-node-parent parent)))
         (seen (make-hash-table :test #'equal))
         candidates)
    (cl-flet ((add (list &optional filter)
                (dolist (candidate list)
                  (when (and (or (null filter) (funcall filter candidate))
                             (not (gethash candidate seen)))
                    (puthash candidate t seen)
                    (push candidate candidates)))))
      (cond
       (import
        (add (mapcar (lambda (name) (quint-ts-mode--candidate name "module"))
                     (if-let* ((file (quint-ts-mode--import-file import)))
                         (mapcar #'car (ignore-errors (quint-ts-mode--file-modules file)))
                       (mapcar (lambda (module) (quint-ts-mode--node-field-text module "name"))
                               (quint-ts-mode--modules root))))))
       (instance
        (add (car (quint-ts-mode--imported-module instance root))
             (lambda (candidate) (equal (get-text-property 0 'quint-kind candidate) "const"))))
       (namespace
        (dolist (import imports)
          (when (equal (car import) namespace) (add (cadr import))))
        ;; Definitions named with a namespace, as in def NS::f(x) = ...
        (let ((prefix (concat namespace "::")))
          (add (mapcan (lambda (candidate)
                         (when (string-prefix-p prefix candidate)
                           (list (substring candidate (length prefix)))))
                       (quint-ts-mode--declaration-candidates declarations)))))
       ((or method field)
        ;; x.f(...) is f(x, ...): operators that take parameters.  Names
        ;; of unknown arity (plain built-ins) are kept.
        (let ((operator-p (lambda (candidate)
                            (not (eql (get-text-property 0 'quint-arity candidate) 0)))))
          (add (quint-ts-mode--field-candidates declarations))
          (dolist (import imports) (add (nth 2 import)))
          (when method
            (add (quint-ts-mode--declaration-candidates declarations) operator-p)
            (dolist (import imports)
              (unless (car import) (add (cadr import) operator-p)))
            (add (quint-ts-mode--builtin-candidates) operator-p)
            ;; Tuple components
            (add (mapcar (lambda (n) (quint-ts-mode--candidate (format "_%d" n) "field"))
                         (number-sequence 1 9))))))
       (t
        (add (quint-ts-mode--local-candidates node beg))
        (add (quint-ts-mode--declaration-candidates declarations))
        (dolist (import imports)
          (if (car import)
              (add (list (quint-ts-mode--candidate (car import) "module")))
            (add (cadr import))))
        (dolist (module (quint-ts-mode--modules root))
          (when-let* ((name (treesit-node-child-by-field-name module "name")))
            (add (list (quint-ts-mode--candidate (treesit-node-text name t) "module")))))
        (add (quint-ts-mode--builtin-candidates))
        (add (mapcar (lambda (word) (propertize word 'quint-kind "keyword"))
                     (append quint-ts-mode--keywords quint-ts-mode--word-operators
                             '("true" "false" "invariant" "observation")))))))
    (nreverse candidates)))

;;;; Completion at point

(defconst quint-ts-mode--binder-types
  '("operator_definition" "value_definition" "constant_declaration"
    "variable_declaration" "assumption_declaration" "type_alias_declaration"
    "uninterpreted_type_declaration" "module_definition" "nondet_binding"
    "parameter" "annotated_parameter" "lambda_expression" "match_arm"
    "tuple_pattern" "record_pattern" "record_type_field" "sum_type_variant"
    "type_parameter" "module_import_declaration" "instance_declaration")
  "Node types whose name or parameter fields introduce a new name.")

(defun quint-ts-mode--new-name-p (node)
  "Return non-nil if NODE is a name being introduced, not a use."
  (let ((parent (treesit-node-parent node)))
    (and parent
         (member (treesit-node-type parent) quint-ts-mode--binder-types)
         (or (member (treesit-node-field-name node)
                     '("name" "parameter" "element" "field" "alias"))
             ;; e.g. tuple patterns as parameters, or a module alias
             (member (treesit-node-type parent) '("tuple_pattern" "record_pattern")))
         ;; In match arms only the parameter is new, not the variant.
         (not (equal (treesit-node-field-name node) "variant")))))

(defun quint-ts-mode--completion-annotation (candidate)
  "Return the kind of CANDIDATE, and the module it comes from."
  (let ((source (get-text-property 0 'quint-source candidate)))
    (concat " " (get-text-property 0 'quint-kind candidate)
            (and source (concat " " source)))))

(defun quint-ts-mode--completion-kind (candidate)
  "Return the `company-kind' of CANDIDATE."
  (pcase (get-text-property 0 'quint-kind candidate)
    ("action" 'method)
    ((or "def" "pure def" "builtin" "temporal" "run") 'function)
    ((or "val" "pure val" "const" "invariant" "observation") 'constant)
    ((or "var" "local") 'variable)
    ("type" 'class)
    ("constructor" 'enum-member)
    ("field" 'field)
    ("module" 'module)
    ("keyword" 'keyword)
    (_ 'text)))

(defun quint-ts-mode--completion-doc-buffer (candidate)
  "Return a buffer with the signature and documentation of CANDIDATE."
  (let ((signature (get-text-property 0 'quint-signature candidate))
        (doc (get-text-property 0 'quint-doc candidate)))
    (when (or signature doc)
      (with-current-buffer (get-buffer-create " *quint-doc*")
        (erase-buffer)
        (when signature (insert signature "\n\n"))
        (when doc (insert doc))
        (current-buffer)))))

;; The result is built the same way for a buffer and for text parsed on
;; its own, as for the REPL.

(defun quint-ts-mode--completion-result (beg end candidates)
  "Return the completion-at-point result for BEG..END with CANDIDATES.
CANDIDATES is a function returning the candidates; it is called once,
when they are first needed."
  (let (cache)
    (list beg end
          (lambda (string pred action)
            (complete-with-action action (or cache (setq cache (funcall candidates)))
                                  string pred))
          :exclusive 'no
          :annotation-function #'quint-ts-mode--completion-annotation
          :company-kind #'quint-ts-mode--completion-kind
          :company-docsig (lambda (candidate) (get-text-property 0 'quint-signature candidate))
          :company-doc-buffer #'quint-ts-mode--completion-doc-buffer)))

(defun quint-ts-mode--completable-node (beg end)
  "Return the node of the name from BEG to END, if names may be completed there.
Nothing is completed in strings and comments, in numbers, and where a
new name is being introduced."
  (let ((node (treesit-node-on beg end 'quint)))
    (unless (or (null node)
                (quint-ts-mode--new-name-p node)
                (member (treesit-node-type node)
                        '("string_literal" "comment" "documentation_comment"))
                (string-match-p "\\`[0-9]" (buffer-substring-no-properties beg end)))
      node)))

;;;###autoload
(defun quint-ts-mode-completion-at-point ()
  "Complete the Quint name at point from the tree-sitter tree.
See the commentary of quint-ts-mode-completion.el for the candidates."
  (let* ((beg (save-excursion (skip-chars-backward "[:alnum:]_") (point)))
         (end (save-excursion (skip-chars-forward "[:alnum:]_") (point)))
         (node (and (not (nth 8 (save-excursion (syntax-ppss beg))))
                    (quint-ts-mode--completable-node beg end))))
    (when node
      (quint-ts-mode--completion-result
       beg end (lambda () (quint-ts-mode--completion-candidates node beg))))))

;;;###autoload
(defun quint-ts-mode-completion-in-text (text position beg end)
  "Complete BEG..END of the current buffer as the name at POSITION of TEXT.
TEXT is Quint source parsed on its own, with the name at POSITION, a
1-based position.  Files of from clauses are relative to
`default-directory'.  Return a `completion-at-point-functions' result,
or nil where nothing is completed."
  (let ((candidates
         (with-temp-buffer
           (insert text)
           (treesit-parser-create 'quint)
           (when-let* ((node (quint-ts-mode--completable-node
                              position (+ position (- end beg)))))
             (quint-ts-mode--completion-candidates node position)))))
    (when candidates
      (quint-ts-mode--completion-result beg end (lambda () candidates)))))

(provide 'quint-ts-mode-completion)
;;; quint-ts-mode-completion.el ends here
