;;; tla-ts-mode-doc.el --- Eldoc documentation for tla-ts-mode  -*- lexical-binding: t -*-

;;; Commentary:

;; Documentation of the TLA+ built-in operators and keywords, and of the
;; definitions of the standard modules, shown by `eldoc' in `tla-ts-mode'.

;;; Code:

(require 'tla-ts-mode)

(defconst tla-ts-mode--builtin-docs
  '(;; Logic
    ("land" "A /\\ B" "Conjunction: A and B.")
    ("bullet_conj" "/\\ A /\\ B ..." "Conjunction list: all the items are true.  Items are lined up by column.")
    ("lor" "A \\/ B" "Disjunction: A or B.")
    ("bullet_disj" "\\/ A \\/ B ..." "Disjunction list: some item is true.  Items are lined up by column.")
    ("lnot" "~A" "Negation: not A.  Also \\lnot, \\neg.")
    ("implies" "A => B" "Implication: if A then B.")
    ("iff" "A <=> B" "Equivalence: A if and only if B.  Also \\equiv.")
    ("equiv" "A \\equiv B" "Equivalence: A if and only if B.  Also <=>.")
    ("eq" "e = f" "Equality.")
    ("neq" "e # f" "Inequality: ~(e = f).  Also /=.")
    ("boolean" "TRUE, FALSE" "The Boolean values.")
    ("boolean_set" "BOOLEAN" "The set {TRUE, FALSE}.")
    ("string_set" "STRING" "The set of all strings.")
    ("forall" "\\A x \\in S : P" "Universal quantification: P is true for every x in S.  Unbounded: \\A x : P.")
    ("exists" "\\E x \\in S : P" "Existential quantification: P is true for some x in S.  Unbounded: \\E x : P.")
    ("choose" "CHOOSE x \\in S : P" "An x in S for which P is true.  Arbitrary but fixed: the same for the same S and P.  Unspecified if there is none.")
    ("set_in" "x \\in S" "x ranges over the elements of S.")
    ("if_then_else" "IF P THEN e1 ELSE e2" "e1 if P is true, else e2.")
    ("case" "CASE p1 -> e1 [] ... [] OTHER -> e" "The e_i whose p_i is true (any one if several are), else the OTHER value.  Unspecified if no p_i is true and there is no OTHER.")
    ("case_arm" "p -> e" "A CASE arm: the value is e if p is true.")
    ("case_arrow" "p -> e" "A CASE arm: the value is e if p is true.")
    ("case_box" "[] p -> e" "Separates the arms of a CASE.")
    ("other_arm" "OTHER -> e" "The value of a CASE when no arm's condition is true.")
    ("let_in" "LET d1 == e1 ... IN e" "e, with the local definitions d1 ...")
    ("def_eq" "Op(p, q) == e" "Defines Op: Op(a, b) is e with a for p and b for q.  Also \\triangleq.")
    ;; Sets
    ("in" "x \\in S" "Membership: x is an element of S.")
    ("notin" "x \\notin S" "Non-membership: ~(x \\in S).")
    ("cup" "S \\cup T" "Union: the elements of S or T.  Also \\union.")
    ("cap" "S \\cap T" "Intersection: the elements of both S and T.  Also \\intersect.")
    ("setminus" "S \\ T" "Difference: the elements of S that are not in T.")
    ("subseteq" "S \\subseteq T" "Subset: every element of S is in T.")
    ("powerset" "SUBSET S" "The set of all subsets of S.")
    ("union" "UNION S" "The union of the sets in S: the elements of the elements of S.")
    ("finite_set_literal" "{e1, ..., en}" "The set of e1, ..., en.  {} is the empty set.")
    ("set_filter" "{x \\in S : P}" "The elements x of S for which P is true.")
    ("set_map" "{e : x \\in S}" "The set of the values of e for all x in S.")
    ("times" "S \\X T" "Cartesian product: the set of the tuples <<s, t>> with s in S and t in T.  Also \\times.")
    ;; Functions, records and tuples
    ("domain" "DOMAIN f" "The domain of function f.  1..Len(s) for a sequence s, the field names for a record.")
    ("function_literal" "[x \\in S |-> e]" "The function with domain S that maps each x to e.")
    ("function_definition" "f[x \\in S] == e" "Defines the function f with domain S that maps x to e.  It can be recursive.")
    ("function_evaluation" "f[e]" "The value of function f at e.")
    ("all_map_to" "x |-> e" "Maps x to e, in [x \\in S |-> e] and in a record [a |-> e].")
    ("set_of_functions" "[S -> T]" "The set of all functions with domain S and values in T.")
    ("maps_to" "[S -> T]" "The set of all functions with domain S and values in T.")
    ("except" "[f EXCEPT ![a] = e]" "The function f, except that it maps a to e.  In e, @ is f[a].  ![a][b] and !.field update nested values.")
    ("except_update" "![a] = e" "In EXCEPT: the new value e at a.  In e, @ is the old value.")
    ("prev_func_val" "@" "In EXCEPT: the old value at the position being updated.")
    ("record_literal" "[a |-> e1, b |-> e2]" "The record with field a equal to e1 and b to e2.")
    ("set_of_records" "[a : S, b : T]" "The set of the records with field a in S and b in T.")
    ("record_value" "r.a" "Field a of record r: r[\"a\"].")
    ("tuple_literal" "<<e1, ..., en>>" "The tuple (sequence) of e1, ..., en: a function with domain 1..n.  <<>> is the empty sequence.")
    ;; Actions and temporal logic
    ("prime" "e'" "The value of e in the next state.")
    ("unchanged" "UNCHANGED e" "e' = e: the step does not change e.")
    ("step_expr_or_stutter" "[A]_v" "A \\/ (v' = v): an A step, or a step that does not change v.")
    ("step_expr_no_stutter" "<<A>>_v" "A /\\ (v' # v): an A step that changes v.")
    ("enabled" "ENABLED A" "A step satisfying the action A is possible in the current state.")
    ("cdot" "A \\cdot B" "Action composition: an A step followed by a B step, as one step.")
    ("always" "[]F" "Always: F is true in every state of the behavior.")
    ("eventually" "<>F" "Eventually: F is true in some state of the behavior.  ~[]~F.")
    ("leads_to" "F ~> G" "Leads to: whenever F is true, G is true then or later.  [](F => <>G).")
    ("plus_arrow" "F -+-> G" "G stays true at least one step longer than F does.")
    ("WF_" "WF_v(A)" "Weak fairness: if <<A>>_v stays enabled forever, an <<A>>_v step eventually happens.")
    ("SF_" "SF_v(A)" "Strong fairness: if <<A>>_v is enabled infinitely often, infinitely many <<A>>_v steps happen.")
    ("temporal_forall" "\\AA x : F" "Temporal universal quantification: F is true for every value sequence of the variable x.")
    ("temporal_exists" "\\EE x : F" "Temporal existential quantification, hiding: F is true for some value sequence of the variable x.")
    ;; Numbers
    ("nat_number_set" "Nat" "The set of natural numbers 0, 1, 2, ...  [Naturals]")
    ("int_number_set" "Int" "The set of integers.  [Integers]")
    ("real_number_set" "Real" "The set of real numbers.  TLC does not support it.  [Reals]")
    ("plus" "a + b" "Addition.  [Naturals]")
    ("minus" "a - b" "Subtraction.  [Naturals]")
    ("negative" "-a" "Negation.  [Integers]")
    ("mul" "a * b" "Multiplication.  [Naturals]")
    ("pow" "a ^ b" "Exponentiation.  [Naturals]")
    ("slash" "a / b" "Division.  [Reals]")
    ("div" "a \\div b" "Integer division, rounding down.  [Naturals]")
    ("mod" "a % b" "Remainder of a \\div b, for b > 0.  [Naturals]")
    ("lt" "a < b" "Less than.  [Naturals]")
    ("gt" "a > b" "Greater than.  [Naturals]")
    ("leq" "a \\leq b" "Less than or equal.  Also =<, <=.  [Naturals]")
    ("geq" "a \\geq b" "Greater than or equal.  Also >=.  [Naturals]")
    ("dots_2" "a .. b" "The integers from a to b; empty if a > b.  [Naturals]")
    ;; Operators defined by other standard modules
    ("circ" "s \\o t" "Concatenation of the sequences s and t.  Also \\circ.  [Sequences]")
    ("map_to" "d :> e" "The function with domain {d} that maps d to e.  [TLC]")
    ("compose" "f @@ g" "The function that equals f on DOMAIN f and g on the rest of DOMAIN g.  [TLC]")
    ("oplus" "B1 (+) B2" "Bag union: the counts add up.  Also \\oplus.  [Bags]")
    ("ominus" "B1 (-) B2" "Bag difference: the counts are subtracted.  Also \\ominus.  [Bags]")
    ("sqsubseteq" "B1 \\sqsubseteq B2" "B1 is a subbag of B2: no element has more copies in B1.  [Bags]")
    ;; Modules
    ("extends" "EXTENDS M1, M2" "Includes the definitions of the modules M1 and M2, and of the modules they extend.")
    ("instance" "INSTANCE M WITH p <- e" "The definitions of module M, with e substituted for its parameter p.  A parameter not listed is substituted by the name in scope.")
    ("module_definition" "N == INSTANCE M" "The definitions of M, used as N!Op.")
    ("variable_declaration" "VARIABLE x, y" "Declares the state variables x and y.  Also VARIABLES.")
    ("constant_declaration" "CONSTANT N, Op(_)" "Declares constant parameters, which a TLC config gives values.  Also CONSTANTS.")
    ("assumption" "ASSUME P" "An assumption about the constants.  TLC checks it.")
    ("theorem" "THEOREM P" "Asserts that P follows from the module.  TLAPS checks its proof; TLC ignores it.")
    ("recursive_declaration" "RECURSIVE Op(_)" "Declares Op so that its definition can use it.")
    ("local_definition" "LOCAL d" "A definition that modules extending or instancing this one do not get."))
  "Documentation of TLA+ built-in constructs, as (KEY SIGNATURE DOC).
KEY is the tree-sitter node type of the construct, or the keyword WF_ or
SF_.  Operators that standard modules define say so in brackets.")

(defconst tla-ts-mode--user-definable-operators
  '("sqcap" "sqcup" "sqsubset" "sqsupset" "sqsupseteq" "prec" "succ" "preceq"
    "succeq" "ll" "gg" "sim" "simeq" "approx" "cong" "doteq" "asymp" "propto"
    "odot" "otimes" "oslash" "uplus" "star" "bigcirc" "bullet" "subset" "supset"
    "supseteq" "plusplus" "minusminus" "mulmul" "slashslash" "powpow" "vertvert"
    "ampamp" "amp" "dol" "doldol" "qq" "hashhash" "excl" "wr" "ld_ttile"
    "ls_ttile" "rs_ttile" "rd_ttile" "assign" "bnf_rule" "sup_plus" "sup_hash"
    "asterisk" "modmod" "vert" "map_from" "dots_3")
  "Node types of operator symbols with no built-in meaning.")

(defconst tla-ts-mode--standard-docs
  '(;; Sequences
    ("Seq" "Seq(S)" "The set of all finite sequences of elements of S.")
    ("Len" "Len(s)" "The length of the sequence s.")
    ("Append" "Append(s, e)" "The sequence s with e added at the end.")
    ("Head" "Head(s)" "The first element of the non-empty sequence s.")
    ("Tail" "Tail(s)" "The non-empty sequence s without its first element.")
    ("SubSeq" "SubSeq(s, m, n)" "<<s[m], ..., s[n]>>; empty if m > n.")
    ("SelectSeq" "SelectSeq(s, Test(_))" "The subsequence of the elements e of s for which Test(e) is true.")
    ;; FiniteSets
    ("IsFiniteSet" "IsFiniteSet(S)" "S is a finite set.")
    ("Cardinality" "Cardinality(S)" "The number of elements of the finite set S.")
    ;; Reals
    ("Infinity" "Infinity" "A real number greater than all others.  TLC does not support it.")
    ;; Bags
    ("IsABag" "IsABag(B)" "B is a bag: a function from its elements to their (positive) numbers of copies.")
    ("BagToSet" "BagToSet(B)" "The set of the elements of the bag B.")
    ("SetToBag" "SetToBag(S)" "The bag with one copy of each element of S.")
    ("BagIn" "BagIn(e, B)" "e is in the bag B.")
    ("EmptyBag" "EmptyBag" "The bag with no elements.")
    ("BagUnion" "BagUnion(S)" "The bag union of all the bags in the set S.")
    ("SubBag" "SubBag(B)" "The set of all subbags of B.")
    ("BagOfAll" "BagOfAll(F(_), B)" "The bag of the values F(e) for the elements e of B, keeping the numbers of copies.")
    ("BagCardinality" "BagCardinality(B)" "The total number of copies in the finite bag B.")
    ("CopiesIn" "CopiesIn(e, B)" "The number of copies of e in the bag B: 0 if e is not in it.")
    ;; TLC
    ("Print" "Print(out, val)" "val; TLC prints out when it evaluates it.")
    ("PrintT" "PrintT(out)" "TRUE; TLC prints out when it evaluates it.")
    ("Assert" "Assert(val, out)" "TRUE if val is TRUE; otherwise TLC stops with the error out.")
    ("JavaTime" "JavaTime" "The current time, in seconds since 1 January 1970, when TLC evaluates it.")
    ("TLCGet" "TLCGet(i)" "Register i of the TLC worker, or a statistic: \"level\", \"distinct\", \"diameter\", \"queue\", \"duration\", \"all\"...")
    ("TLCSet" "TLCSet(i, v)" "TRUE; sets register i of the TLC worker to v.")
    ("Permutations" "Permutations(S)" "The set of the permutations of S, as functions.  For SYMMETRY.")
    ("SortSeq" "SortSeq(s, Op(_, _))" "The sequence s sorted so that Op(a, b) holds for each element a before b.")
    ("RandomElement" "RandomElement(S)" "A pseudo-random element of S, chosen each time TLC evaluates it.")
    ("Any" "Any" "A value such that v \\in Any is TRUE for every v.  Kept for compatibility.")
    ("ToString" "ToString(v)" "The TLA+ representation of the value v, as a string.")
    ("TLCEval" "TLCEval(v)" "v, but TLC evaluates it at once rather than lazily.")
    ;; TLCExt
    ("AssertEq" "AssertEq(a, b)" "a = b; if they are not equal, TLC prints both.")
    ("AssertError" "AssertError(err, exp)" "TRUE if evaluating exp fails with the error message err.")
    ("TLCGetOrDefault" "TLCGetOrDefault(key, defaultVal)" "TLCGet(key), or defaultVal if the register is not set.")
    ("TLCGetAndSet" "TLCGetAndSet(key, Op(_,_), val, defaultVal)" "The old TLCGetOrDefault(key, defaultVal); sets the register to Op(old, val).")
    ("Trace" "Trace" "The states from an initial state to the current one, as records of the variables.  Expensive.")
    ("CounterExample" "CounterExample" "In a POSTCONDITION, the counterexample TLC found, as [state: ..., action: ...].")
    ("ToTrace" "ToTrace(CE)" "The states of the counterexample CE, as a sequence.")
    ("TLCModelValue" "TLCModelValue(str)" "The model value named str.  Only in constant definitions.")
    ("TLCDefer" "TLCDefer(expression)" "TRUE; evaluates expression later, in simulation once the successor state is chosen.")
    ("TLCNoOp" "TLCNoOp(val)" "val.  A hook to debug TLC's evaluator.")
    ("PickSuccessor" "PickSuccessor(exp)" "As an action constraint: when exp is FALSE, the user picks the successor states.")
    ("TLCCache" "TLCCache(expression, closure)" "expression, reusing an earlier value if closure is equal.")
    ("TLCFP" "TLCFP(var)" "TLC's fingerprint of the value (its lower 32 bits).")
    ("TLCEvalDefinition" "TLCEvalDefinition(definitionName)" "The value of the definition with the name definitionName.")
    ;; Randomization
    ("RandomSubset" "RandomSubset(k, S)" "A pseudo-random subset of S with k elements.")
    ("RandomSetOfSubsets" "RandomSetOfSubsets(k, n, S)" "A pseudo-random set of at most k subsets of S, each with n elements on average.")
    ("TestRandomSetOfSubsets" "TestRandomSetOfSubsets(k, n, S)" "The sizes of five RandomSetOfSubsets(k, n, S), to choose k.")
    ;; Json
    ("ToJson" "ToJson(value)" "value as a JSON string: records as objects, tuples as arrays.")
    ("ToJsonArray" "ToJsonArray(value)" "The tuple value as a JSON array string.")
    ("ToJsonObject" "ToJsonObject(value)" "value as a JSON object string.")
    ("JsonSerialize" "JsonSerialize(absoluteFilename, value)" "TRUE; writes the tuple of values value to the file as JSON.")
    ("JsonDeserialize" "JsonDeserialize(absoluteFilename)" "The JSON value in the file: objects as records, arrays as tuples.")
    ("ndJsonSerialize" "ndJsonSerialize(absoluteFilename, value)" "TRUE; writes the tuple of values value to the file as newline-delimited JSON.")
    ("ndJsonDeserialize" "ndJsonDeserialize(absoluteFilename)" "The newline-delimited JSON values in the file, as a tuple.")
    ;; RealTime
    ("now" "now" "The variable for the current time, a real number.")
    ("RTBound" "RTBound(A, v, D, E)" "Each <<A>>_v step happens at least D and at most E time units after <<A>>_v becomes enabled.")
    ("RTnow" "RTnow(v)" "now increases without bound, in steps that leave v unchanged.")
    ;; TLAPS
    ("Zenon" "Zenon" "Proof backend: the Zenon tableau prover.  BY Zenon.")
    ("Isa" "Isa" "Proof backend: Isabelle/TLA+.  BY Isa.")
    ("SMT" "SMT" "Proof backend: the default SMT solver.  BY SMT.")
    ("PTL" "PTL" "Proof backend: propositional temporal logic decision procedure.  BY PTL.")
    ("SimpleArithmetic" "SimpleArithmetic" "Proof backend for simple arithmetic: an SMT solver.")
    ("ExpandENABLED" "ExpandENABLED" "Proof directive: expand ENABLED into its definition.")
    ("ExpandCdot" "ExpandCdot" "Proof directive: expand \\cdot into its definition."))
  "Documentation of the standard module definitions, as (NAME SIGNATURE DOC).")

(defun tla-ts-mode--doc-leaves (pos)
  "Return the leaf nodes at POS: the one around POS, then the one ending at it."
  (let ((at (treesit-node-at pos 'tlaplus))
        (before (and (> pos (point-min)) (treesit-node-at (1- pos) 'tlaplus))))
    (delq nil (list (and at (<= (treesit-node-start at) pos) (< pos (treesit-node-end at)) at)
                    (and before (= (treesit-node-end before) pos) before)))))

(defun tla-ts-mode--doc-key (leaf)
  "Return what LEAF documents: a node type or WF_/SF_, (name . NAME), or nil."
  (let ((type (treesit-node-type leaf))
        (parent (treesit-node-parent leaf)))
    (cond
     ((member type '("comment" "block_comment" "block_comment_text" "string" "identifier"))
      nil)
     ((equal type "identifier_ref") (cons 'name (treesit-node-text leaf t)))
     ((treesit-node-check leaf 'named) type)
     ((null parent) nil)
     ((equal (treesit-node-type parent) "fairness") type)
     ;; << and >> of a tuple or <<A>>_v are wrapped in a bracket node.
     ((member (treesit-node-type parent) '("langle_bracket" "rangle_bracket" "rangle_bracket_sub"))
      (treesit-node-type (treesit-node-parent parent)))
     (t (treesit-node-type parent)))))

(defun tla-ts-mode--standard-definition (leaf name)
  "Return the standard module that defines NAME at LEAF, or nil.
NAME must not be bound at LEAF or defined in the buffer, and the buffer
must import the module, directly or not."
  (unless (or (assoc name (tla-ts-mode--local-names leaf))
              (assoc name (car (tla-ts-mode--buffer-module))))
    (when-let* ((export (assoc name (tla-ts-mode--module-exports
                                     (cadr (tla-ts-mode--buffer-module))
                                     (and buffer-file-name
                                          (file-name-directory buffer-file-name))))))
      (and (assoc (nth 2 export) tla-ts-mode--standard-modules)
           (nth 2 export)))))

(defun tla-ts-mode--doc (leaf)
  "Return (SIGNATURE . DOC) for the construct at LEAF, or nil."
  (pcase (tla-ts-mode--doc-key leaf)
    ('nil nil)
    ((and `(name . ,name)
          (guard (member (treesit-node-type (treesit-node-parent leaf)) '("extends" "instance")))
          (let `(,_ ,extends . ,names) (assoc name tla-ts-mode--standard-modules))
          (guard names))
     (cons name (format "Standard module%s.  Defines %s."
                        (if extends (format ", extends %s" (string-join extends ", ")) "")
                        (string-join names ", "))))
    (`(name . ,name)
     (when-let* ((module (tla-ts-mode--standard-definition leaf name)))
       (pcase (assoc name tla-ts-mode--standard-docs)
         (`(,_ ,signature ,doc) (cons signature (format "%s  [%s]" doc module)))
         (_ (cons name (if (equal module "TLAPS")
                           "Proof backend or directive.  [TLAPS]"
                         (format "Defined in %s." module)))))))
    ((and key (guard (member key tla-ts-mode--user-definable-operators)))
     (cons (treesit-node-text leaf t)
           "Operator symbol with no built-in meaning: it means what a definition makes it."))
    (key (pcase (assoc key tla-ts-mode--builtin-docs)
           (`(,_ ,signature ,doc) (cons signature doc))))))

;;;###autoload
(defun tla-ts-mode-eldoc (callback &rest _)
  "Document the TLA+ construct at point for `eldoc', through CALLBACK.
Built-in operators and keywords, and the definitions of the standard
modules the buffer imports, are documented."
  (when-let* ((doc (seq-some #'tla-ts-mode--doc (tla-ts-mode--doc-leaves (point)))))
    (funcall callback (cdr doc) :thing (car doc) :face 'font-lock-keyword-face)))

(provide 'tla-ts-mode-doc)
;;; tla-ts-mode-doc.el ends here
