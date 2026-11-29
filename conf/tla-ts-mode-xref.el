;;; tla-ts-mode-xref.el --- Xref backend for tla-ts-mode  -*- lexical-binding: t -*-

;;; Commentary:

;; Find the definition (M-.) and the references (M-?) of TLA+ and PlusCal
;; names.  A name is looked up as TLA+ scopes it: bound variables first, then
;; the module's definitions, then the definitions of the modules it imports
;; from its directory, through EXTENDS, INSTANCE and M!Op.  Standard modules
;; have no source here, so their definitions are not found.
;;
;; References are searched in the .tla files of the directory, and in the TLC
;; config files of the specifications that see the same definition.  In TLC
;; config files, M-. goes to the definition in the specification.

;;; Code:

(require 'tla-ts-mode)
(require 'xref)
(eval-when-compile (require 'cl-lib) (require 'rx))

(declare-function tla-tools-config-spec "tla-tools" (config))

;;;; Modules

(defvar-local tla-ts-mode-xref--file nil
  "The file whose text a temporary buffer holds.")

(defun tla-ts-mode-xref--source ()
  "Return what positions in the current buffer belong to: a file or the buffer."
  (if-let* ((file (or tla-ts-mode-xref--file buffer-file-name)))
      (expand-file-name file)
    (current-buffer)))

(defun tla-ts-mode-xref--dir ()
  "Return the directory of the current module."
  (let ((source (tla-ts-mode-xref--source)))
    (if (stringp source) (file-name-directory source) default-directory)))

(defun tla-ts-mode-xref--call-in (source function)
  "Call FUNCTION in a buffer holding SOURCE, a file or a buffer, parsed as TLA+.
For a file, the buffer visiting it is used if it is in `tla-ts-mode',
unsaved changes included."
  (let ((buffer (if (bufferp source) source (find-buffer-visiting source))))
    (if (and (buffer-live-p buffer)
             (with-current-buffer buffer (derived-mode-p 'tla-ts-mode)))
        (with-current-buffer buffer (funcall function))
      (with-temp-buffer
        (insert-file-contents source)
        (setq tla-ts-mode-xref--file source)
        (treesit-parser-create 'tlaplus)
        (funcall function)))))

(defun tla-ts-mode-xref--module-file (module dir)
  "Return the file of MODULE in DIR, or nil if there is none."
  (let ((file (expand-file-name (concat module ".tla") dir)))
    (and (file-readable-p file) file)))

(defvar tla-ts-mode-xref--memo nil
  "Hash table of module-level lookups during one xref command, or nil.")

(defun tla-ts-mode-xref--module-definitions (name &optional exported)
  "Return the locations of the module-level definitions of NAME.
They are definitions in the current module or, failing that, in the
modules it imports from its directory, as (SOURCE . POS) pairs.  With
EXPORTED, only what importing the current module gives is found."
  (if-let* ((memo tla-ts-mode-xref--memo))
      (let ((key (list (tla-ts-mode-xref--source) name exported)))
        (pcase (gethash key memo 'none)
          ('none (puthash key (tla-ts-mode-xref--find-definitions name exported) memo))
          (locations locations)))
    (tla-ts-mode-xref--find-definitions name exported)))

(defun tla-ts-mode-xref--find-definitions (name exported)
  "Find the module-level definitions of NAME, see `tla-ts-mode-xref--module-definitions'."
  (pcase-let* ((root (treesit-buffer-root-node 'tlaplus))
               (`(,defs ,imports)
                (if exported
                    (list (tla-ts-mode--definitions root t)
                          (tla-ts-mode--imported-modules root t))
                  (tla-ts-mode--buffer-module)))
               (source (tla-ts-mode-xref--source))
               (dir (tla-ts-mode-xref--dir)))
    (or (cl-loop for (def _ start) in defs
                 when (equal def name) collect (cons source start))
        (cl-loop for module in (delete-dups
                                (cl-loop for (def _ module) in (tla-ts-mode--module-exports imports dir)
                                         when (equal def name) collect module))
                 for file = (tla-ts-mode-xref--module-file module dir)
                 when file
                 nconc (tla-ts-mode-xref--call-in
                        file
                        (lambda ()
                          (cl-loop for (def _ start) in (tla-ts-mode--definitions
                                                         (treesit-buffer-root-node 'tlaplus) t)
                                   when (equal def name)
                                   collect (cons file start))))))))

(defun tla-ts-mode-xref--in-module (module name)
  "Return the locations of the definitions of NAME that MODULE exports."
  (when-let* ((file (and module (tla-ts-mode-xref--module-file
                                 module (tla-ts-mode-xref--dir)))))
    (tla-ts-mode-xref--call-in
     file (lambda () (tla-ts-mode-xref--module-definitions name t)))))

(defun tla-ts-mode-xref--instance-module (location)
  "Return the module that the definition N == INSTANCE M at LOCATION names."
  (tla-ts-mode-xref--call-in
   (car location)
   (lambda ()
     (when-let* ((node (treesit-node-at (cdr location) 'tlaplus))
                 (definition (treesit-node-parent node))
                 ((equal (treesit-node-type definition) "module_definition"))
                 (instance (treesit-node-child-by-field-name definition "definition"))
                 (module (treesit-node-child instance 0 t)))
       (cons (treesit-node-text module t) (tla-ts-mode-xref--dir))))))

(defun tla-ts-mode-xref--module-start ()
  "Return the position of the name of the current buffer's module."
  (if-let* ((module (treesit-search-subtree (treesit-buffer-root-node 'tlaplus)
                                            "\\`module\\'" nil nil 1))
            (name (treesit-node-child-by-field-name module "name")))
      (treesit-node-start name)
    (point-min)))

;;;; Resolution

(defun tla-ts-mode-xref--prefix (node)
  "Return the names before NODE in C1!C2!NODE, or nil if it has no prefix."
  (let* ((parent (treesit-node-parent node))
         (op (if (and (equal (treesit-node-type parent) "bound_op")
                      (equal (treesit-node-field-name node) "name"))
                 parent
               node))
         (prefixed (treesit-node-parent op)))
    (when (and (equal (treesit-node-type prefixed) "prefixed_op")
               (equal (treesit-node-field-name op) "op"))
      (cl-loop for component in (treesit-node-children
                                 (treesit-node-child-by-field-name prefixed "prefix") t)
               for ref = (treesit-search-subtree component "\\`identifier_ref\\'")
               when ref collect (treesit-node-text ref t)))))

(defun tla-ts-mode-xref--prefixed (components name)
  "Return the locations of NAME in the instance C1!...!Cn!NAME.
COMPONENTS are C1 ... Cn."
  (let ((locations (tla-ts-mode-xref--module-definitions (car components))))
    (dolist (component (append (cdr components) (list name)))
      (setq locations
            (cl-loop for (module . dir) in (delete-dups
                                            (delq nil (mapcar #'tla-ts-mode-xref--instance-module
                                                              locations)))
                     for file = (tla-ts-mode-xref--module-file module dir)
                     when file
                     nconc (tla-ts-mode-xref--call-in
                            file (lambda ()
                                   (tla-ts-mode-xref--module-definitions component t))))))
    locations))

(defun tla-ts-mode-xref--resolve (node)
  "Return the locations of the definition of the name NODE, as (SOURCE . POS)."
  (let* ((name (treesit-node-text node t))
         (parent (treesit-node-parent node))
         (parent-type (treesit-node-type parent))
         (first-child-p (treesit-node-eq node (treesit-node-child parent 0 t)))
         (prefix nil))
    (cond
     ;; A record field: r.f, [r EXCEPT !.f = e].
     ((or (and (equal parent-type "record_value") (not first-child-p))
          (equal parent-type "except_update_record_field"))
      nil)
     ;; A binding occurrence: a definition, parameter or bound variable.
     ((equal (treesit-node-type node) "identifier")
      (list (cons (tla-ts-mode-xref--source) (treesit-node-start node))))
     ;; The module in EXTENDS M or INSTANCE M.
     ((or (equal parent-type "extends")
          (and (equal parent-type "instance") first-child-p))
      (when-let* ((file (tla-ts-mode-xref--module-file name (tla-ts-mode-xref--dir))))
        (tla-ts-mode-xref--call-in
         file (lambda () (list (cons file (tla-ts-mode-xref--module-start)))))))
     ;; A parameter of the instanced module: INSTANCE M WITH p <- e.
     ((and (equal parent-type "substitution") first-child-p)
      (tla-ts-mode-xref--in-module
       (treesit-node-text (treesit-node-child (treesit-node-parent parent) 0 t) t)
       name))
     ((setq prefix (tla-ts-mode-xref--prefix node))
      (tla-ts-mode-xref--prefixed prefix name))
     (t
      (if-let* ((local (assoc name (tla-ts-mode--local-names node)))
                ((cdr local)))
          (list (cons (tla-ts-mode-xref--source) (cdr local)))
        (tla-ts-mode-xref--module-definitions name))))))

(defun tla-ts-mode-xref--node-at (pos)
  "Return the name node at POS, or the one ending at POS, or nil."
  (cl-loop for p in (list pos (1- pos))
           for node = (and (>= p (point-min)) (treesit-node-at p 'tlaplus))
           when (and node
                     (member (treesit-node-type node) '("identifier" "identifier_ref"))
                     (<= (treesit-node-start node) pos (treesit-node-end node)))
           return node))

;;;; Items

(defun tla-ts-mode-xref--item (pos length)
  "Return an xref item for the LENGTH characters at POS in the current buffer."
  (save-excursion
    (goto-char pos)
    (let* ((bol (line-beginning-position))
           (summary (buffer-substring bol (line-end-position)))
           (column (- pos bol)))
      (add-face-text-property column (min (length summary) (+ column length))
                              'xref-match t summary)
      (xref-make summary
                 (if tla-ts-mode-xref--file
                     (xref-make-file-location tla-ts-mode-xref--file
                                              (line-number-at-pos) column)
                   (xref-make-buffer-location (current-buffer) pos))))))

(defun tla-ts-mode-xref--items (locations name)
  "Return xref items for LOCATIONS, (SOURCE . POS) pairs of NAME."
  (cl-loop for (source . pos) in (delete-dups (copy-sequence locations))
           collect (tla-ts-mode-xref--call-in
                    source (lambda () (tla-ts-mode-xref--item pos (length name))))))

;;;; References

(defun tla-ts-mode-xref--mentions-p (name)
  "Return non-nil if the current buffer has the symbol NAME."
  (save-excursion
    (goto-char (point-min))
    (let ((case-fold-search nil))
      (re-search-forward (rx symbol-start (literal name) symbol-end) nil t))))

(defun tla-ts-mode-xref--module-references (name targets)
  "Return items for the uses of NAME in the current module that mean TARGETS."
  (when (tla-ts-mode-xref--mentions-p name)
    (cl-loop for (_ . node) in (treesit-query-capture
                                (treesit-buffer-root-node 'tlaplus)
                                (tla-ts-mode--query '([(identifier) (identifier_ref)] @name)))
             when (and (equal (treesit-node-text node t) name)
                       (seq-some (lambda (location) (member location targets))
                                 (tla-ts-mode-xref--resolve node)))
             collect (tla-ts-mode-xref--item (treesit-node-start node) (length name)))))

(defun tla-ts-mode-xref--config-references (config name targets)
  "Return items for NAME in the TLC CONFIG file if its spec means TARGETS by it."
  (when-let* (((fboundp 'tla-tools-config-spec))
              (spec (tla-tools-config-spec config))
              ((seq-some (lambda (location) (member location targets))
                         (tla-ts-mode-xref--call-in
                          spec (lambda () (tla-ts-mode-xref--module-definitions name))))))
    (with-temp-buffer
      (if-let* ((buffer (find-buffer-visiting config)))
          (insert-buffer-substring buffer)
        (insert-file-contents config))
      (setq tla-ts-mode-xref--file config)
      (set-syntax-table tla-ts-mode--syntax-table)
      (setq-local syntax-propertize-function #'tla-ts-mode--syntax-propertize)
      (goto-char (point-min))
      (let ((case-fold-search nil)
            items)
        (while (re-search-forward (rx symbol-start (literal name) symbol-end) nil t)
          (let ((start (match-beginning 0)))
            (unless (nth 8 (save-excursion (syntax-ppss start)))
              (push (tla-ts-mode-xref--item start (length name)) items))))
        (nreverse items)))))

(defun tla-ts-mode-xref--references (name targets dir)
  "Return items for the uses of NAME that mean TARGETS, in the files of DIR.
The current module is searched even if it has no file."
  (let ((current (tla-ts-mode-xref--source)))
    (append
     (when (bufferp current) (tla-ts-mode-xref--module-references name targets))
     (when dir
       (cl-loop for file in (directory-files dir t "\\.tla\\'" t)
                nconc (tla-ts-mode-xref--call-in
                       file (lambda () (tla-ts-mode-xref--module-references name targets)))))
     (when dir
       (cl-loop for config in (directory-files dir t "\\.cfg\\'" t)
                nconc (tla-ts-mode-xref--config-references config name targets))))))

;;;; Backend for TLA+

;;;###autoload
(defun tla-ts-mode-xref-backend ()
  "Return the xref backend of `tla-ts-mode'."
  'tla-ts)

(cl-defmethod xref-backend-identifier-at-point ((_backend (eql tla-ts)))
  (when-let* ((node (tla-ts-mode-xref--node-at (point))))
    (propertize (treesit-node-text node t) 'tla-ts-mode-xref-node node)))

(defun tla-ts-mode-xref--targets (identifier)
  "Return the definition locations of IDENTIFIER.
An identifier from point is resolved in its scope, a typed one at module level."
  (let ((node (get-text-property 0 'tla-ts-mode-xref-node identifier)))
    (if (and node (eq (treesit-node-buffer node) (current-buffer)))
        (tla-ts-mode-xref--resolve node)
      (tla-ts-mode-xref--module-definitions (substring-no-properties identifier)))))

(cl-defmethod xref-backend-definitions ((_backend (eql tla-ts)) identifier)
  (let ((tla-ts-mode-xref--memo (make-hash-table :test #'equal)))
    (tla-ts-mode-xref--items (tla-ts-mode-xref--targets identifier)
                             (substring-no-properties identifier))))

(cl-defmethod xref-backend-references ((_backend (eql tla-ts)) identifier)
  (when-let* ((tla-ts-mode-xref--memo (make-hash-table :test #'equal))
              (targets (tla-ts-mode-xref--targets identifier)))
    (let ((source (tla-ts-mode-xref--source)))
      (tla-ts-mode-xref--references (substring-no-properties identifier) targets
                                    (and (stringp source) (file-name-directory source))))))

(cl-defmethod xref-backend-identifier-completion-table ((_backend (eql tla-ts)))
  (pcase-let ((`(,defs ,imports) (tla-ts-mode--buffer-module)))
    (delete-dups
     (append (mapcar #'car defs)
             (mapcar #'car (tla-ts-mode--module-exports imports (tla-ts-mode-xref--dir)))))))

;;;; Backend for TLC config files

;;;###autoload
(defun tla-cfg-xref-backend ()
  "Return the xref backend of TLC config files."
  'tla-cfg)

(defun tla-cfg-xref--spec ()
  "Return the specification of the config in the current buffer, or nil."
  (and buffer-file-name (fboundp 'tla-tools-config-spec)
       (tla-tools-config-spec buffer-file-name)))

(cl-defmethod xref-backend-identifier-at-point ((_backend (eql tla-cfg)))
  (unless (nth 8 (syntax-ppss))
    (thing-at-point 'symbol t)))

(defun tla-cfg-xref--targets (identifier)
  "Return the locations of the definitions of IDENTIFIER in the spec."
  (when-let* ((spec (tla-cfg-xref--spec)))
    (tla-ts-mode-xref--call-in
     spec (lambda () (tla-ts-mode-xref--module-definitions identifier)))))

(cl-defmethod xref-backend-definitions ((_backend (eql tla-cfg)) identifier)
  (let ((tla-ts-mode-xref--memo (make-hash-table :test #'equal)))
    (tla-ts-mode-xref--items (tla-cfg-xref--targets identifier) identifier)))

(cl-defmethod xref-backend-references ((_backend (eql tla-cfg)) identifier)
  (when-let* ((tla-ts-mode-xref--memo (make-hash-table :test #'equal))
              (targets (tla-cfg-xref--targets identifier)))
    (tla-ts-mode-xref--references identifier targets
                                  (file-name-directory buffer-file-name))))

(cl-defmethod xref-backend-identifier-completion-table ((_backend (eql tla-cfg)))
  (when-let* ((spec (tla-cfg-xref--spec)))
    (tla-ts-mode-xref--call-in spec (lambda ()
                                      (xref-backend-identifier-completion-table 'tla-ts)))))

(provide 'tla-ts-mode-xref)
;;; tla-ts-mode-xref.el ends here
