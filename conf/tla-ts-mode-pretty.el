;;; tla-ts-mode-pretty.el --- Unicode view of TLA+ specifications  -*- lexical-binding: t -*-

;;; Commentary:

;; `tla-ts-mode-pretty-print' shows the current specification with the
;; standard Unicode symbols of TLA+ (RFC 5 of tlaplus/rfcs) instead of their
;; ASCII forms: /\ becomes ∧, \in becomes ∈, == becomes ≜ and so on.  It is
;; meant for reading and presenting, in a read-only buffer.
;;
;; A Unicode symbol is narrower than its ASCII form, so the text after it
;; moves left.  TLA+ /\ and \/ lists depend on columns, so every later line
;; that hangs under text moved this way moves left with it, as in the tlauc
;; converter.  The result keeps the same parse tree.  Comments are not
;; changed, except for PlusCal algorithms.
;;
;; The view has its own fonts: `tla-ts-pretty-default' (Noto Sans Mono)
;; for code, `tla-ts-pretty-comment' (Noto Serif) for comments, and
;; `tla-ts-mode-pretty-symbol-fonts' (Noto Sans Math) for symbols the mono
;; font lacks.  Every symbol fills a whole number of cells: it is padded
;; with spaces in the text, so columns stay right for the parser, and
;; composed with them, so it is drawn centred in exactly those cells at
;; the height of the mono font.
;;
;; The view also draws the module's ---- and ==== lines with box-drawing
;; characters.  Comments on lines of their own are drawn in boxes, with
;; their delimiters and old ASCII borders hidden and their text in
;; `tla-ts-pretty-comment', a serif face.  These are overlays, so the
;; buffer text stays TLA+.  Coding minor modes, such as folding, line
;; numbers and checkers, are turned off in the view.

;;; Code:

(require 'tla-ts-mode)
(eval-when-compile (require 'cl-lib))

(defconst tla-ts-mode-pretty--symbols
  '(("def_eq" "≜" "==")
    ("set_in" "∈" "\\in")
    ("gets" "←" "<-")
    ("forall" "∀" "\\A" "\\forall")
    ("exists" "∃" "\\E" "\\exists")
    ("all_map_to" "↦" "|->")
    ("maps_to" "→" "->")
    ("langle_bracket" "⟨" "<<")
    ("rangle_bracket" "⟩" ">>")
    ("rangle_bracket_sub" "⟩_" ">>_")
    ("case_box" "□" "[]")
    ("case_arrow" "→" "->")
    ("label_as" "∷" "::")
    ("lnot" "¬" "~" "\\lnot" "\\neg")
    ("always" "□" "[]")
    ("eventually" "◇" "<>")
    ("implies" "⇒" "=>")
    ("plus_arrow" "⇸" "-+->")
    ("equiv" "≡" "\\equiv")
    ("iff" "⇔" "<=>")
    ("leads_to" "↝" "~>")
    ("land" "∧" "/\\" "\\land")
    ("lor" "∨" "\\/" "\\lor")
    ("assign" "≔" ":=")
    ("bnf_rule" "⩴" "::=")
    ("neq" "≠" "/=" "#")
    ("leq" "≤" "<=" "=<" "\\leq")
    ("geq" "≥" ">=" "\\geq")
    ("approx" "≈" "\\approx")
    ("rs_ttile" "⊢" "|-")
    ("rd_ttile" "⊨" "|=")
    ("ls_ttile" "⊣" "-|")
    ("ld_ttile" "⫤" "=|")
    ("asymp" "≍" "\\asymp")
    ("cong" "≅" "\\cong")
    ("doteq" "≐" "\\doteq")
    ("gg" "≫" "\\gg")
    ("ll" "≪" "\\ll")
    ("in" "∈" "\\in")
    ("notin" "∉" "\\notin")
    ("prec" "≺" "\\prec")
    ("succ" "≻" "\\succ")
    ("preceq" "⪯" "\\preceq")
    ("succeq" "⪰" "\\succeq")
    ("propto" "∝" "\\propto")
    ("sim" "∼" "\\sim")
    ("simeq" "≃" "\\simeq")
    ("sqsubset" "⊏" "\\sqsubset")
    ("sqsupset" "⊐" "\\sqsupset")
    ("sqsubseteq" "⊑" "\\sqsubseteq")
    ("sqsupseteq" "⊒" "\\sqsupseteq")
    ("subset" "⊂" "\\subset")
    ("supset" "⊃" "\\supset")
    ("subseteq" "⊆" "\\subseteq")
    ("supseteq" "⊇" "\\supseteq")
    ("cap" "∩" "\\intersect" "\\cap")
    ("cup" "∪" "\\union" "\\cup")
    ("dots_2" "‥" "..")
    ("dots_3" "…" "...")
    ("oplus" "⊕" "(+)" "\\oplus")
    ("ominus" "⊖" "(-)" "\\ominus")
    ("vertvert" "‖" "||")
    ("odot" "⊙" "(.)" "\\odot")
    ("oslash" "⊘" "(/)" "\\oslash")
    ("otimes" "⊗" "(\\X)" "\\otimes")
    ("bigcirc" "◯" "\\bigcirc")
    ("bullet" "●" "\\bullet")
    ("div" "÷" "\\div")
    ("circ" "∘" "\\o" "\\circ")
    ("star" "⋆" "\\star")
    ("excl" "‼" "!!")
    ("qq" "⁇" "??")
    ("sqcap" "⊓" "\\sqcap")
    ("sqcup" "⊔" "\\sqcup")
    ("uplus" "⊎" "\\uplus")
    ("times" "×" "\\X" "\\times")
    ("wr" "≀" "\\wr")
    ("cdot" "⋅" "\\cdot")
    ("sup_plus" "⁺" "^+")
    ("nat_number_set" "ℕ" "Nat")
    ("int_number_set" "ℤ" "Int")
    ("real_number_set" "ℝ" "Real")
    ("bullet_conj" "∧" "/\\")
    ("bullet_disj" "∨" "\\/"))
  "TLA+ symbols as (NODE-TYPE UNICODE . ASCII-FORMS).
From tla-unicode.csv in RFC 5 of tlaplus/rfcs.")

(defvar tla-ts-mode-pretty--query nil
  "Compiled query capturing the nodes of `tla-ts-mode-pretty--symbols'.")

(defun tla-ts-mode-pretty--query ()
  "Return the query capturing symbol nodes, compiling it on first use.
Node types the installed grammar does not have are left out."
  (or tla-ts-mode-pretty--query
      (setq tla-ts-mode-pretty--query
            (treesit-query-compile
             'tlaplus
             `([,@(cl-loop for (type) in tla-ts-mode-pretty--symbols
                           when (ignore-errors
                                  (treesit-query-compile 'tlaplus `((,(intern type))) t))
                           collect (list (intern type)))]
               @symbol)
             t))))

(defun tla-ts-mode-pretty--replacements (root)
  "Return the symbols under ROOT to replace, as (START END UNICODE), in order."
  (let (replacements (last-end 0))
    (pcase-dolist (`(,_ . ,node) (treesit-query-capture root (tla-ts-mode-pretty--query)))
      (let ((start (treesit-node-start node))
            (end (treesit-node-end node)))
        ;; A symbol node may contain another one; keep the outer node.
        (when (>= start last-end)
          (pcase-let ((`(,_ ,unicode . ,ascii)
                       (assoc (treesit-node-type node) tla-ts-mode-pretty--symbols)))
            (when (member (treesit-node-text node t) ascii)
              (push (list start end unicode) replacements)
              (setq last-end end))))))
    (nreverse replacements)))

(defun tla-ts-mode-pretty--line-start (pos)
  "Return the start of the line of POS."
  (save-excursion (goto-char pos) (line-beginning-position)))

(defun tla-ts-mode-pretty--column (pos)
  "Return the column of POS."
  (save-excursion (goto-char pos) (current-column)))

(defun tla-ts-mode-pretty--moved (line column shrinks shifts)
  "Return how far left the text at COLUMN of the line starting at LINE moves.
SHRINKS maps a line's start to its replacements as (COLUMN OLD NEW),
the column and the old and new widths; SHIFTS maps it to how far the
whole line moves left.  A column inside a replaced symbol moves only as
far as needed to stay inside or just after it."
  (+ (gethash line shifts 0)
     (cl-loop for (col old new) in (gethash line shrinks)
              when (< col column)
              sum (max 0 (- (min (- column col) old) new)))))

(defun tla-ts-mode-pretty--line-shift (bol shrinks shifts)
  "Return how far left the line at BOL moves.
A line hangs under the line where the innermost node containing its
first token starts, when that is an earlier line.  It stays aligned with
the text that was at its indentation column on that line, so it moves as
far as that text.  SHRINKS and SHIFTS are as in
`tla-ts-mode-pretty--moved'."
  (let* ((indent (save-excursion (goto-char bol) (skip-chars-forward " \t") (point)))
         (node (and (< indent (save-excursion (goto-char bol) (line-end-position)))
                    (treesit-node-at indent 'tlaplus)))
         anchor)
    ;; The innermost node starting on an earlier line is what the line hangs under.
    (while (and node (not anchor))
      (if (< (treesit-node-start node) bol)
          (setq anchor (treesit-node-start node))
        (setq node (treesit-node-parent node))))
    (if (not anchor)
        0
      (min (tla-ts-mode-pretty--moved (tla-ts-mode-pretty--line-start anchor)
                                      (- indent bol)
                                      shrinks shifts)
           (- indent bol)))))

(defun tla-ts-mode-pretty--pad (unicode cells room)
  "Return UNICODE with each symbol followed by spaces to fill its cells.
CELLS gives the cells a character fills.  Each symbol gets the property
`tla-ts-pretty-cells', its cell count.  The result has at most ROOM
characters, the length of the ASCII form it replaces."
  (let ((spare (- room (length unicode))))
    (mapconcat (lambda (char)
                 (let ((pad (min spare (1- (max 1 (funcall cells char))))))
                   (setq spare (- spare pad))
                   (concat (propertize (string char) 'tla-ts-pretty-cells (1+ pad))
                           (make-string pad ?\s))))
               unicode)))

(defun tla-ts-mode-pretty--edits (cells)
  "Return the edits that make the current buffer Unicode, last first.
Each is (START END TEXT): replace START..END by TEXT.  CELLS gives the
cells a character fills, as for `tla-ts-mode-pretty--pad'."
  (let ((shrinks (make-hash-table))
        (shifts (make-hash-table))
        edits)
    (pcase-dolist (`(,start ,end ,unicode)
                   (tla-ts-mode-pretty--replacements (treesit-buffer-root-node 'tlaplus)))
      (setq unicode (tla-ts-mode-pretty--pad unicode cells (- end start)))
      (when (> (- end start) (length unicode))
        (push (list (tla-ts-mode-pretty--column start) (- end start) (length unicode))
              (gethash (tla-ts-mode-pretty--line-start start) shrinks)))
      (push (list start end unicode) edits))
    (when (> (hash-table-count shrinks) 0)
      (save-excursion
        (goto-char (point-min))
        (while (zerop (forward-line 1))
          (let ((shift (tla-ts-mode-pretty--line-shift (point) shrinks shifts)))
            (when (> shift 0)
              (puthash (point) shift shifts)
              (push (list (point) (+ (point) shift) "") edits))))))
    (sort edits :key #'car :reverse t)))

(defun tla-ts-mode-pretty-text (&optional buffer cells)
  "Return the text of BUFFER, or the current buffer, with Unicode TLA+ symbols.
CELLS is a function giving the cells a character fills; by default each
symbol fills one.  Symbols carry the property `tla-ts-pretty-cells'."
  (with-current-buffer (or buffer (current-buffer))
    (let ((edits (tla-ts-mode-pretty--edits (or cells (lambda (_) 1))))
          (text (buffer-substring-no-properties (point-min) (point-max)))
          (offset (point-min)))
      (with-temp-buffer
        (insert text)
        (pcase-dolist (`(,start ,end ,new) edits)
          (goto-char (- start offset -1))
          (delete-region (point) (- end offset -1))
          (insert new))
        (buffer-string)))))

;;;; View

;;;; Fonts

(defface tla-ts-pretty-default
  '((t :family "Noto Sans Mono"))
  "Default face of the Unicode view of a TLA+ specification.
It should be a monospaced font.  Symbols it lacks come from
`tla-ts-mode-pretty-symbol-fonts'."
  :group 'tla-ts)

(defcustom tla-ts-mode-pretty-symbol-fonts
  '("Noto Sans Math" "Noto Sans Symbols" "Noto Sans Symbols 2")
  "Font families for the symbols `tla-ts-pretty-default' lacks, in order.
Families that are not installed are skipped."
  :type '(repeat string)
  :group 'tla-ts)

(defconst tla-ts-mode-pretty--fontset "fontset-tlapretty"
  "Name of the fontset of `tla-ts-pretty-default'.")

(defun tla-ts-mode-pretty--setup-fonts ()
  "Give `tla-ts-pretty-default' a fontset of `tla-ts-mode-pretty-symbol-fonts'.
Rebuilt each time, so changes to the option take effect."
  (when (display-graphic-p)
    (let* ((mono (face-attribute 'tla-ts-pretty-default :family nil 'default))
           (fontset (or (query-fontset tla-ts-mode-pretty--fontset)
                        (create-fontset-from-fontset-spec
                         (font-xlfd-name
                          (font-spec :family mono :registry tla-ts-mode-pretty--fontset))))))
      ;; Replacing the whole range drops the fonts appended last time.
      (set-fontset-font fontset 'unicode (font-spec :family mono))
      (dolist (family tla-ts-mode-pretty-symbol-fonts)
        (when (find-font (font-spec :family family))
          (set-fontset-font fontset 'unicode (font-spec :family family) nil 'append)))
      (set-face-attribute 'tla-ts-pretty-default nil :fontset fontset))))

(defvar-local tla-ts-mode-pretty--cell-width nil
  "Width of a cell of the view in pixels, or nil on a text terminal.")

(defun tla-ts-mode-pretty--cells-function ()
  "Return a function giving the cells a character fills in this buffer."
  (let ((buffer (current-buffer))
        (width tla-ts-mode-pretty--cell-width)
        (cache (make-hash-table)))
    (if (not width)
        #'char-width
      (lambda (char)
        (with-memoization (gethash char cache)
          (max 1 (ceiling (string-pixel-width (string char) buffer) (float width))))))))

(defun tla-ts-mode-pretty--compose-symbols ()
  "Draw each symbol centred in the cells it fills, at the mono font's height.
The cells are the symbol and its padding spaces; composing them with
spaces of the mono font sets the width and height of the result."
  (when tla-ts-mode-pretty--cell-width
    (let ((pos (point-min)))
      (while (setq pos (text-property-not-all pos (point-max) 'tla-ts-pretty-cells nil))
        (let ((cells (get-text-property pos 'tla-ts-pretty-cells)))
          (compose-region pos (+ pos cells)
                          (append (cl-loop repeat (1- cells) append '(?\s (Br . Bl)))
                                  (list ?\s '(Bc . Bc) (char-after pos))))
          (setq pos (+ pos cells)))))))

(defconst tla-ts-mode-pretty--own-font-faces
  '(tla-ts-pretty-default tla-ts-pretty-comment)
  "Faces whose fonts the view keeps.")

(defun tla-ts-mode-pretty--remap-fonts ()
  "Show the text of this buffer in `tla-ts-pretty-default' only.
Font lock faces and others that name their own font family, such as a
keyword face in another font, are remapped to it here.  Faces of the
mode line and other window parts are left alone."
  (face-remap-add-relative 'default 'tla-ts-pretty-default)
  (dolist (face (face-list))
    (unless (or (memq face tla-ts-mode-pretty--own-font-faces)
                (eq face 'default)
                (string-match-p (rx bos (or "mode-line" "header-line" "tab-line" "tab-bar"
                                            "line-number" "fringe" "window-divider"))
                                (symbol-name face))
                (eq (face-attribute face :family nil) 'unspecified))
      (face-remap-add-relative face 'tla-ts-pretty-default))))

(defun tla-ts-mode-pretty--column-spec (column)
  "Return COLUMN of the view as a position for `:align-to'."
  (if tla-ts-mode-pretty--cell-width
      (list (* column tla-ts-mode-pretty--cell-width))
    column))

;;;; Comments

;; `tla-ts-pretty-comment' is an overlay face, so it adds to the comment
;; face of font lock rather than replacing it.
(defface tla-ts-pretty-comment
  '((t :family "Noto Serif" :slant normal))
  "Face added to comment text in the Unicode view of a TLA+ specification."
  :group 'tla-ts)

(defface tla-ts-pretty-comment-box
  '((t :inherit shadow :slant normal))
  "Face of the box drawn around comments in the Unicode view."
  :group 'tla-ts)

(defcustom tla-ts-mode-pretty-keep-modes
  '(font-lock-mode eldoc-mode ligature-mode ctrlf-local-mode pulsar-mode)
  "Minor modes the Unicode view keeps.
The view turns off every other buffer-local minor mode that its major
mode turned on, such as folding, line numbers, checkers and completion."
  :type '(repeat symbol)
  :group 'tla-ts)

(defconst tla-ts-mode-pretty--rules
  '(("header_line" . ?─) ("single_line" . ?─) ("double_line" . ?═))
  "Module rule node types and the box-drawing character drawing them.")

(defun tla-ts-mode-pretty--overlay (beg end &rest properties)
  "Add an overlay from BEG to END with PROPERTIES."
  (let ((overlay (make-overlay beg end nil t)))
    (overlay-put overlay 'tla-ts-pretty t)
    (while properties
      (overlay-put overlay (pop properties) (pop properties)))
    overlay))

(defun tla-ts-mode-pretty--box (&rest strings)
  "Return STRINGS concatenated in `tla-ts-pretty-comment-box'."
  (propertize (apply #'concat strings) 'face 'tla-ts-pretty-comment-box))

;; On a graphic display the box is drawn with stretch glyphs painted in
;; the colour of `tla-ts-pretty-comment-box': box-drawing characters do not
;; fill the line height of most fonts, so their lines would not meet.
;; The borders, the padding inside them and the margin outside are lines
;; of their own, given their height by a face on everything in them,
;; including the newline.

(defconst tla-ts-mode-pretty--thin 10
  "Height of a box border line, in tenths of a point.")

(defcustom tla-ts-mode-pretty-box-padding 0.5
  "Height of the space inside a comment box, above and below its text.
In lines of the view."
  :type 'number
  :group 'tla-ts)

(defcustom tla-ts-mode-pretty-box-margin 0.5
  "Height of the space outside a comment box, above and below it.
In lines of the view."
  :type 'number
  :group 'tla-ts)

(defun tla-ts-mode-pretty--ink ()
  "Return face attributes painting a stretch glyph in the box colour."
  (list :background (face-foreground 'tla-ts-pretty-comment-box nil 'default)))

(defun tla-ts-mode-pretty--vertical ()
  "Return a vertical side of a comment box."
  (if tla-ts-mode-pretty--cell-width
      (propertize " " 'display '(space :width (1)) 'face (tla-ts-mode-pretty--ink))
    (tla-ts-mode-pretty--box "│")))

(defun tla-ts-mode-pretty--line (height &rest strings)
  "Return STRINGS and a newline as a line HEIGHT lines of the view high."
  (let ((line (apply #'concat (append strings '("\n")))))
    (add-face-text-property 0 (length line) (list :height height) t line)
    line))

(defun tla-ts-mode-pretty--box-top (left right)
  "Return the lines above the first line of a box from column LEFT to RIGHT.
Without a graphic display, that is a line of box-drawing characters."
  (if (not tla-ts-mode-pretty--cell-width)
      (tla-ts-mode-pretty--box (make-string left ?\s) "┌" (make-string (- right left 1) ?─) "┐\n")
    (concat (tla-ts-mode-pretty--line tla-ts-mode-pretty-box-margin "")
            (tla-ts-mode-pretty--border left right)
            (tla-ts-mode-pretty--padding left right))))

(defun tla-ts-mode-pretty--box-bottom (left right)
  "Return the lines below the last line of a box from column LEFT to RIGHT.
They start with a newline, ending that line, and end before the newline
of the buffer, which ends the margin line; see `tla-ts-mode-pretty--margin'."
  (if (not tla-ts-mode-pretty--cell-width)
      (tla-ts-mode-pretty--box "\n" (make-string left ?\s) "└" (make-string (- right left 1) ?─) "┘")
    (concat "\n"
            (tla-ts-mode-pretty--padding left right)
            (tla-ts-mode-pretty--border left right))))

(defun tla-ts-mode-pretty--margin ()
  "Return the face attributes of the newline ending a box's bottom margin."
  (list :height tla-ts-mode-pretty-box-margin))

(defun tla-ts-mode-pretty--border (left right)
  "Return a thin line painted from column LEFT to RIGHT, a box border."
  (let ((from (* left tla-ts-mode-pretty--cell-width))
        (to (+ (* right tla-ts-mode-pretty--cell-width) 1)))
    (tla-ts-mode-pretty--line
     tla-ts-mode-pretty--thin
     (propertize " " 'display `(space :align-to (,from)))
     (propertize " " 'display `(space :width (,(- to from))) 'face (tla-ts-mode-pretty--ink)))))

(defun tla-ts-mode-pretty--padding (left right)
  "Return a line with only the sides of a box at columns LEFT and RIGHT."
  (tla-ts-mode-pretty--line tla-ts-mode-pretty-box-padding
                            (tla-ts-mode-pretty--align left)
                            (tla-ts-mode-pretty--vertical)
                            (tla-ts-mode-pretty--align right)
                            (tla-ts-mode-pretty--vertical)))

(defun tla-ts-mode-pretty--align (column)
  "Return a space that reaches COLUMN."
  (propertize " " 'display `(space :align-to ,(tla-ts-mode-pretty--column-spec column))))

(defun tla-ts-mode-pretty--whole-line-p (node)
  "Return non-nil if only blank space shares the lines of NODE."
  (save-excursion
    (and (progn (goto-char (treesit-node-start node)) (skip-chars-backward " \t") (bolp))
         (progn (goto-char (treesit-node-end node)) (skip-chars-forward " \t") (eolp)))))

(defun tla-ts-mode-pretty--pluscal-p (node)
  "Return non-nil if the comment NODE holds a PlusCal algorithm."
  (seq-some (lambda (child) (equal (treesit-node-type child) "pcal_algorithm"))
            (treesit-node-children node)))

(defun tla-ts-mode-pretty--comment-lines (node)
  "Return the lines of the comment NODE, one plist each.
:bol and :eol are the line's ends, :beg and :end the part of the comment
on it, :open and :close the ends of the text between its delimiters,
:text the start of that text after blank space, and :border non-nil if
the line is only a box border."
  (let ((node-end (treesit-node-end node))
        lines)
    (save-excursion
      (goto-char (treesit-node-start node))
      (while (< (point) node-end)
        (let* ((bol (line-beginning-position))
               (eol (line-end-position))
               (beg (max bol (treesit-node-start node)))
               (end (min eol node-end))
               (open (progn (goto-char beg)
                            (skip-chars-forward " \t" end)
                            (if (looking-at (rx (or (seq "(" (+ "*")) (seq "\\" (+ "*")))
                                                (? (any " \t"))))
                                (min (match-end 0) end)
                              (point))))
               (close (progn (goto-char end)
                             (if (looking-back (rx (+ "*") ")") open)
                                 (match-beginning 0)
                               end)))
               (close (progn (goto-char close) (skip-chars-backward " \t" open) (point)))
               (text (progn (goto-char open) (skip-chars-forward " \t" close) (point)))
               (string (buffer-substring-no-properties beg end)))
          (push (list :bol bol :eol eol :beg beg :end end :open open :close close :text text
                      :border (and (string-match-p (rx bos (* (any " \t()*\\=_~-")) eos) string)
                                   (>= (cl-count-if (lambda (c) (memq c '(?* ?= ?_ ?~ ?-))) string)
                                       4)))
                lines)
          (goto-char eol)
          (forward-line 1))))
    (tla-ts-mode-pretty--strip-gutter (nreverse lines))))

(defun tla-ts-mode-pretty--strip-gutter (lines)
  "Drop the * gutter from LINES of a comment, as in C-style comments.
The gutter is a * starting every line after the first, followed by a
space.  Only when all of them have it is it a gutter, not a bullet."
  (let ((gutter-end
         (lambda (line)
           (save-excursion
             (goto-char (plist-get line :open))
             (cond ((looking-at (rx "*" (or (any " \t") eol))) (match-end 0))
                   ((looking-at (rx (+ "*") ")")) (point)))))))
    (when (and (cdr lines) (seq-every-p gutter-end (cdr lines)))
      (dolist (line (cdr lines))
        (let ((open (max (plist-get line :open)
                         (min (funcall gutter-end line) (plist-get line :close)))))
          (plist-put line :open open)
          (plist-put line :text (save-excursion
                                  (goto-char open)
                                  (skip-chars-forward " \t" (plist-get line :close))
                                  (point))))))
    lines))

(defun tla-ts-mode-pretty--comment-groups (nodes)
  "Group the whole-line comment NODES into boxes.
Comments on consecutive lines starting at the same column share a box."
  (let (groups)
    (dolist (node nodes)
      (let ((last (car (car groups))))
        (if (and last
                 (= (tla-ts-mode-pretty--column (treesit-node-start node))
                    (tla-ts-mode-pretty--column (treesit-node-start last)))
                 (= (line-number-at-pos (treesit-node-start node))
                    (1+ (line-number-at-pos (treesit-node-end last)))))
            (push node (car groups))
          (push (list node) groups))))
    (mapcar #'reverse (nreverse groups))))

(defun tla-ts-mode-pretty--text-width (beg end)
  "Return the width of the comment text BEG..END in columns, rounded up.
On a graphic display it is measured in `tla-ts-pretty-comment'."
  (let ((text (buffer-substring-no-properties beg end)))
    (if tla-ts-mode-pretty--cell-width
        (ceiling (string-pixel-width
                  (propertize text 'face '(tla-ts-pretty-comment font-lock-comment-face))
                  (current-buffer))
                 tla-ts-mode-pretty--cell-width)
      (string-width text))))

(defun tla-ts-mode-pretty--hide-line (line)
  "Hide LINE, a plist of `tla-ts-mode-pretty--comment-lines', with its newline."
  (tla-ts-mode-pretty--overlay (plist-get line :bol)
                               (min (point-max) (1+ (plist-get line :eol)))
                               'invisible t))

(defun tla-ts-mode-pretty--boxed-comments (nodes)
  "Draw the whole-line comment NODES, which share a box, as that box.
Delimiters and borders are hidden, and the text is set in
`tla-ts-pretty-comment' between box-drawing lines."
  (let* ((lines (mapcan #'tla-ts-mode-pretty--comment-lines nodes))
         (texts (seq-filter (lambda (line) (and (not (plist-get line :border))
                                                (< (plist-get line :text) (plist-get line :close))))
                            lines))
         ;; Blank lines before the first text or after the last are dropped.
         (shown (and texts (seq-subseq lines (seq-position lines (car texts))
                                      (1+ (seq-position lines (car (last texts)))))))
         (shown (seq-remove (lambda (line) (plist-get line :border)) shown))
         (left (tla-ts-mode-pretty--column (treesit-node-start (car nodes)))))
    (if (not texts)
        ;; Only borders, such as a \* ------ separator: draw a rule.
        (let ((first (car lines)))
          (tla-ts-mode-pretty--overlay
           (plist-get first :beg) (plist-get first :end)
           'display (tla-ts-mode-pretty--box (make-string (- (plist-get first :end)
                                                             (plist-get first :beg))
                                                          ?─)))
          (mapc #'tla-ts-mode-pretty--hide-line (cdr lines)))
      (let* ((columns (mapcar (lambda (line) (tla-ts-mode-pretty--column (plist-get line :text)))
                              texts))
             (text-left (apply #'min columns))
             (width (apply #'max (cl-mapcar (lambda (line column)
                                              (+ (- column text-left)
                                                 (tla-ts-mode-pretty--text-width
                                                  (plist-get line :text) (plist-get line :close))))
                                            texts columns)))
             (right (+ left 2 width 2))
             (top (tla-ts-mode-pretty--box-top left right))
             (bottom (tla-ts-mode-pretty--box-bottom left right))
             (first (car shown))
             (last (car (last shown))))
        (dolist (line lines)
          (if (not (memq line shown))
              (tla-ts-mode-pretty--hide-line line)
            (let* ((text (plist-get line :text))
                   (close (plist-get line :close))
                   (has-text (< text close))
                   (column (if has-text (tla-ts-mode-pretty--column text) text-left))
                   (left-part (tla-ts-mode-pretty--overlay
                               (plist-get line :bol) (if has-text text (plist-get line :eol))
                               'display ""
                               'before-string
                               (concat (tla-ts-mode-pretty--align left)
                                       (tla-ts-mode-pretty--vertical)
                                       (tla-ts-mode-pretty--align
                                        (+ left 2 (- column text-left))))))
                   (right-part (if has-text
                                   (tla-ts-mode-pretty--overlay close (plist-get line :eol)
                                                                'display "")
                                 left-part)))
              (when has-text
                (tla-ts-mode-pretty--overlay text close 'face 'tla-ts-pretty-comment))
              (overlay-put right-part (if (eq right-part left-part) 'after-string 'before-string)
                           (concat (tla-ts-mode-pretty--align right)
                                   (tla-ts-mode-pretty--vertical)))
              (when (eq line first)
                (overlay-put left-part 'before-string
                             (concat top (overlay-get left-part 'before-string))))
              (when (eq line last)
                (overlay-put right-part 'after-string
                             (concat (overlay-get right-part 'after-string) bottom))
                ;; The newline ending the bottom margin.
                (when tla-ts-mode-pretty--cell-width
                  (tla-ts-mode-pretty--overlay (plist-get line :eol)
                                               (min (point-max) (1+ (plist-get line :eol)))
                                               'face (tla-ts-mode-pretty--margin)))))))))))

(defun tla-ts-mode-pretty--inline-comment (node)
  "Show the comment NODE, which shares a line with code, without delimiters."
  (dolist (line (tla-ts-mode-pretty--comment-lines node))
    (cl-destructuring-bind (&key beg end open close text &allow-other-keys) line
      (when (< beg open) (tla-ts-mode-pretty--overlay beg open 'display ""))
      (when (< close end) (tla-ts-mode-pretty--overlay close end 'display ""))
      (when (< text close)
        (tla-ts-mode-pretty--overlay text close 'face 'tla-ts-pretty-comment)))))

(defun tla-ts-mode-pretty--pluscal (node)
  "Blank the delimiters of NODE, a comment holding a PlusCal algorithm."
  (dolist (delimiter (list (treesit-node-child node 0) (treesit-node-child node -1)))
    (when (member (treesit-node-type delimiter) '("(*" "*)"))
      (tla-ts-mode-pretty--overlay (treesit-node-start delimiter) (treesit-node-end delimiter)
                                   'display "  "))))

(defun tla-ts-mode-pretty--decorate ()
  "Add the overlays of the Unicode view to the current buffer."
  (remove-overlays (point-min) (point-max) 'tla-ts-pretty t)
  ;; INLINE maps the lines of comments that share a line with code to
  ;; their column: a comment alone on the next line at that column
  ;; continues it, so it is shown inline too.
  (let ((inline (make-hash-table))
        boxed)
    (pcase-dolist (`(,_ . ,node)
                   (treesit-query-capture
                    'tlaplus '([(header_line) (single_line) (double_line)
                                (comment) (block_comment)]
                               @node)))
      (let ((type (treesit-node-type node)))
        (cond
         ((alist-get type tla-ts-mode-pretty--rules nil nil #'equal)
          (tla-ts-mode-pretty--overlay
           (treesit-node-start node) (treesit-node-end node)
           'display (make-string (- (treesit-node-end node) (treesit-node-start node))
                                 (alist-get type tla-ts-mode-pretty--rules nil nil #'equal))))
         ((tla-ts-mode-pretty--pluscal-p node) (tla-ts-mode-pretty--pluscal node))
         ((let ((line (line-number-at-pos (treesit-node-start node)))
                (column (tla-ts-mode-pretty--column (treesit-node-start node))))
            (when (or (not (tla-ts-mode-pretty--whole-line-p node))
                      (eql (gethash (1- line) inline) column))
              (puthash (line-number-at-pos (treesit-node-end node)) column inline)
              t))
          (tla-ts-mode-pretty--inline-comment node))
         (t (push node boxed)))))
    (mapc #'tla-ts-mode-pretty--boxed-comments
          (tla-ts-mode-pretty--comment-groups (nreverse boxed)))))

(defun tla-ts-mode-pretty--quiet ()
  "Turn off the minor modes not in `tla-ts-mode-pretty-keep-modes'."
  (dolist (mode local-minor-modes)
    (unless (memq mode tla-ts-mode-pretty-keep-modes)
      (ignore-errors (funcall mode -1)))))

(defvar-local tla-ts-mode-pretty--source nil
  "The buffer a Unicode view shows.")

(defvar-keymap tla-ts-pretty-mode-map
  :doc "Keymap for `tla-ts-pretty-mode'."
  :parent special-mode-map)

(define-derived-mode tla-ts-pretty-mode tla-ts-mode "TLA+ Unicode"
  "Major mode for the read-only Unicode view of a TLA+ specification.
\\<tla-ts-pretty-mode-map>\\[revert-buffer] regenerates it from the specification, \
\\[quit-window] closes it."
  (setq-local revert-buffer-function #'tla-ts-mode-pretty--revert)
  (tla-ts-mode-pretty--setup-fonts)
  (tla-ts-mode-pretty--remap-fonts)
  (setq buffer-read-only t))

(defun tla-ts-mode-pretty--revert (&rest _)
  "Regenerate the Unicode view from its specification."
  (unless (buffer-live-p tla-ts-mode-pretty--source)
    (user-error "The specification buffer is gone"))
  (let ((line (line-number-at-pos))
        (inhibit-read-only t))
    (remove-overlays (point-min) (point-max) 'tla-ts-pretty t)
    (erase-buffer)
    (setq tla-ts-mode-pretty--cell-width
          (and (display-graphic-p) (string-pixel-width " " (current-buffer))))
    (insert (tla-ts-mode-pretty-text tla-ts-mode-pretty--source
                                     (tla-ts-mode-pretty--cells-function)))
    (tla-ts-mode-pretty--compose-symbols)
    (tla-ts-mode-pretty--decorate)
    (goto-char (point-min))
    (forward-line (1- line))))

;;;###autoload
(defun tla-ts-mode-pretty-print ()
  "Show the current TLA+ specification with Unicode symbols, read-only.
The view opens at the current line.  In it, \\<tla-ts-pretty-mode-map>\
\\[revert-buffer] regenerates it after the specification changes."
  (interactive nil tla-ts-mode)
  (let ((source (current-buffer))
        (line (line-number-at-pos))
        (buffer (get-buffer-create (format "*TLA+ Unicode: %s*" (buffer-name)))))
    (with-current-buffer buffer
      ;; Without the hooks of `tla-ts-mode', such as the TLC menu.
      (let ((tla-ts-mode-hook nil))
        (unless (derived-mode-p 'tla-ts-pretty-mode)
          (tla-ts-pretty-mode)
          (tla-ts-mode-pretty--quiet)))
      (setq tla-ts-mode-pretty--source source)
      (tla-ts-mode-pretty--revert)
      (goto-char (point-min))
      (forward-line (1- line)))
    (pop-to-buffer buffer)))

(provide 'tla-ts-mode-pretty)
;;; tla-ts-mode-pretty.el ends here
