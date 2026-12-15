;;; org-pretty-math-render.el --- Render parsed math as a string -*- lexical-binding: t; -*-

;;; Code:
(require 'org-pretty-math-parser)

(defgroup org-pretty-math nil
  "Display mathematical notation in Org buffers."
  :group 'org)

(defcustom org-pretty-math-script-scale 0.75
  "Size factor per level of scripts."
  :type 'float)
(defcustom org-pretty-math-script-minimum 0.55
  "Minimum size of nested scripts relative to normal text."
  :type 'float)
(defcustom org-pretty-math-superscript-raise 0.4
  "Raise superscripts by this fraction of the parent height."
  :type 'float)
(defcustom org-pretty-math-subscript-lower 0.22
  "Lower subscripts by this fraction of the parent height."
  :type 'float)
(defcustom org-pretty-math-scale 1.0
  "Scale formula text and Hybrid math previews relative to the body font."
  :type 'float)
(defcustom org-pretty-math-fraction-style 'compact
  "How to display fractions.
Nil leaves them to LaTeX in Hybrid and shows source in Pretty.
Linear uses a slash at the surrounding size.  In graphical Emacs,
compact also raises the numerator and lowers the denominator when
both are single letters or short integers outside scripts."
  :type '(choice (const compact) (const linear) (const :tag "Source or LaTeX" nil)))
(defcustom org-pretty-math-relation-space ""
  "Extra space on each side of a relation."
  :type 'string)
(defcustom org-pretty-math-mathscr-font nil
  "Distinct script family with Latin letters at ASCII positions.
Nil preserves the source to distinguish mathscr from mathcal."
  :type '(choice (const nil) string))

;; Display strings otherwise inherit the size of the hidden LaTeX source.
;; Use the buffer's remapped default, including text-scale-mode, as the base.
(defface org-pretty-math-variable-face '((t :inherit default :slant italic))
  "Mathematical variables.")
(defface org-pretty-math-operator-face '((t :inherit default :slant normal))
  "Named operators.")
(defface org-pretty-math-symbol-face '((t :inherit default))
  "Mathematical symbols.")
(defface org-pretty-math-script-face '((t nil))
  "Additional styling of indices.")
(defface org-pretty-math-number-face '((t :inherit default :slant normal))
  "Numerals in mathematical expressions.")

(defconst org-pretty-math--alphabets
  '(("mathbb" #x1D538 #x1D552 "ℂℍℕℙℚℝℤ" "CHNPQRZ")
    ("mathcal" #x1D49C #x1D4B6 "ℬℰℱℋℐℒℳℛℯℊℴ" "BEFHILMRego")
    ("mathfrak" #x1D504 #x1D51E "ℭℌℑℜℨ" "CHIRZ")
    ("symbfit" #x1D468 #x1D482)
    ("boldsymbol" #x1D468 #x1D482)
    ("mathbf" #x1D400 #x1D41A)
    ("mathsf" #x1D5A0 #x1D5BA)
    ("mathtt" #x1D670 #x1D68A)))

(defun org-pretty-math--styled (char alphabet)
  "Map CHAR to a Unicode mathematical ALPHABET, or reject it."
  (let* ((spec (assoc alphabet org-pretty-math--alphabets))
         (special (cl-position char (nth 4 spec))))
    (cond (special (aref (nth 3 spec) special))
          ;; Preserve the looped shape of \ell, distinct from bold italic l.
          ((and (eq char ?ℓ) (member alphabet '("boldsymbol" "symbfit"))) ?𝓵)
          ((and spec (<= ?A char ?Z)) (+ (nth 1 spec) (- char ?A)))
          ((and spec (<= ?a char ?z)) (+ (nth 2 spec) (- char ?a)))
          ((and (member alphabet '("symbfit" "boldsymbol")) (<= ?α char ?ω))
           (+ #x1D736 (- char ?α)))
          ((and (member alphabet '("symbfit" "boldsymbol")) (<= ?Α char ?Ω))
           (+ #x1D71C (- char ?Α)))
          ((and (equal alphabet "mathbb") (<= ?0 char ?9))
           (+ #x1D7D8 (- char ?0)))
          ((and (equal alphabet "mathtt") (<= ?0 char ?9))
           (+ #x1D7F6 (- char ?0)))
          ;; Unicode provides bold digits, but no bold italic digit series.
          ((and (member alphabet '("mathbf" "symbfit" "boldsymbol")) (<= ?0 char ?9))
           (+ #x1D7CE (- char ?0)))
          (t (throw 'unsupported nil)))))

(defun org-pretty-math--compact-term-p (nodes)
  "Whether NODES can be reduced to script size without losing detail."
  (or (and (null (cdr nodes))
           (memq (caar nodes) '(variable symbol))
           (string-match-p (rx string-start alpha string-end) (cadar nodes)))
      (and (<= 1 (length nodes) 4)
           (cl-every (lambda (item)
                       (and (eq (car item) 'literal)
                            (string-match-p (rx string-start digit string-end) (cadr item))))
                     nodes))))

(defun org-pretty-math--fraction-atomic-p (nodes text)
  "Can TEXT for NODES stand beside a slash without extra parentheses?
Check visible delimiters after macro expansion.  In particular, the
first and last parentheses in (a+b)(c+d) do not enclose the product."
  ;; A spacing command such as \, is not a visible denominator.
  (when (cl-every (lambda (c) (eq (get-char-code-property c 'general-category) 'Zs)) text)
    (throw 'unsupported nil))
  (let (stack end)
    (dotimes (i (length text))
      (let ((c (aref text i)))
        (cond
         ((memq c '(?\( ?\[ ?{ ?⟨ ?⌊ ?⌈))
          (push (aref (cdr (assoc (string c) org-pretty-math--brackets)) 0) stack))
         ((memq c '(?\) ?\] ?} ?⟩ ?⌋ ?⌉))
          (unless (eq c (pop stack)) (throw 'unsupported nil))
          (unless (or stack end) (setq end (1+ i)))))))
    (when stack (throw 'unsupported nil))
    (or (and (string-prefix-p "(" text) (eq end (length text)))
        (string-match-p (rx string-start alnum string-end) text)
        (and (cl-every (lambda (node) (eq (car node) 'literal)) nodes)
             (string-match-p (rx string-start (+ digit) string-end) text))
        (and (or (memq (caar nodes) '(variable root binomial))
                 (and (memq (caar nodes) '(literal symbol))
                      (string-match-p (rx string-start alnum string-end) (cadar nodes))))
             (cl-every (lambda (node) (eq (car node) 'script)) (cdr nodes))))))

(defun org-pretty-math--fraction-boundary-p (node before)
  "Whether NODE separates a fraction from a neighbouring term."
  (or (null node)
      (and (memq (car node) '(literal symbol))
           (or (member (cadr node) '("=" "+" "-" "±" "∓" "≤" "≥" "<" ">" "≠" "≈" ","))
               (member (cadr node) (if before '("(" "[") '(")" "]")))))))

(defconst org-pretty-math--spaced-relations
  '("=" "∈" "∉" "→" "≤" "≥" "≠" "<" ">" "≈" "≡" "⪯" "⪰" "≳" "≲" "≪̸" "≫̸" "≝"
    "∼" "≅" "≃" "⋍" "≍" "∝" "≐" "≜" "⋘" "⋙" "⊋" "⊏" "⊐" "⊑" "⊒" "⊧" "⊢"
    "↔" "⟷" "⟺" "⟹" "⟸" "⇝" "↪" "↩" "↠" "↞" "↕" "⇑" "⇓" "⇕" "↗" "↘" "↖" "↙")
  "Relations spaced according to `org-pretty-math-relation-space'.")

(defun org-pretty-math--column-layout (rows measure gap)
  "Return the block width and rows of (PADDING . TEXT) for rendered ROWS.
MEASURE returns a width in the same units as GAP.  Each pair of columns
meets at an alignment point.  Missing trailing cells take no space."
  (let* ((columns (cl-loop for row in rows maximize (length row)))
         (widths (make-vector columns 0))
         (sizes (cl-loop for row in rows collect
                         (cl-loop for text in row for i from 0
                                  for w = (if (string-empty-p text) 0 (funcall measure text))
                                  do (aset widths i (max w (aref widths i)))
                                  collect w))))
    (cons (+ (cl-reduce #'+ widths) (* gap (/ (1- columns) 2)))
          (cl-loop for row in rows for ws in sizes collect
                   (let ((pad 0) parts)
                     (cl-loop for text in row for w in ws for i from 0
                              for extra = (- (aref widths i) w) do
                              (when (cl-evenp i)
                                (unless (zerop i) (cl-incf pad gap))
                                (cl-incf pad extra))
                              (unless (string-empty-p text)
                                (push (cons pad text) parts)
                                (setq pad 0))
                              (when (cl-oddp i) (cl-incf pad extra)))
                     (nreverse parts))))))

(defun org-pretty-math--join-rows (rows align graphical)
  "Lay out ROWS in character columns and retain cells for pixel alignment."
  (when (cl-some (lambda (row) (cl-every #'string-blank-p row)) rows)
    (throw 'unsupported nil))
  (if (not align)
      (mapconcat #'car rows "\n")
    (let ((lines (cdr (org-pretty-math--column-layout rows #'string-width 2))))
      (mapconcat
       (lambda (row)
         (let ((line (mapconcat (lambda (part)
                                  (concat (make-string (car part) ?\s) (cdr part)))
                                (pop lines) "")))
           (when graphical
             (put-text-property 0 1 'org-pretty-math-cells row line))
           line))
       rows "\n"))))

(defun org-pretty-math--render (tree &optional graphical)
  "Render TREE.  Use raised scripts when GRAPHICAL is non-nil."
  (catch 'unsupported
    (let ((remaining 8192) in-fraction)
     (cl-labels
        ((wrap (text depth offset)
           (concat (draw '((literal "(")) depth offset nil) text
                   (draw '((literal ")")) depth offset nil)))
         (term (nodes depth offset)
           (let ((text (draw nodes depth offset nil)))
             (if (org-pretty-math--fraction-atomic-p nodes text) text
               (wrap text depth offset))))
         (draw (nodes depth offset alphabet &optional independent)
           (let ((tail (cons nil nodes))
                 (size (max org-pretty-math-script-minimum
                            (expt org-pretty-math-script-scale depth))))
             (mapconcat
              (lambda (node)
                (when (< (cl-decf remaining) 0) (throw 'unsupported nil))
                (let ((kind (car node)) (value (cadr node)) (children (nth 2 node))
                      (previous (car tail)))
                  (setq tail (cdr tail))
                  (pcase kind
                    ('group (draw children depth offset alphabet))
                    ('rows
                     (org-pretty-math--join-rows
                      (mapcar (lambda (row)
                                (mapcar (lambda (cell)
                                          (draw cell depth offset nil (not value)))
                                        row))
                              children)
                      value graphical))
                    ('sample
                     ;; Keep the two glyphs together.  Only the dollar is
                     ;; raised, and the relation spacing surrounds the pair.
                     (let ((gap org-pretty-math-relation-space)
                           (org-pretty-math-relation-space ""))
                       (concat gap
                               (draw (if graphical
                                         '((symbol "←") (script ?^ ((literal "$"))))
                                       (list (list 'symbol value)))
                                     depth offset alphabet)
                               gap)))
                    ('root
                     (draw (append '((symbol "√") (literal "(")) children
                                   '((literal ")"))) depth offset alphabet))
                    ('fraction
                     (unless (and org-pretty-math-fraction-style (null alphabet)
                                  (not in-fraction))
                       (throw 'unsupported nil))
                     (setq in-fraction t)
                     (let* ((lower (nth 3 node))
                            (compact (and graphical (zerop depth)
                                          (eq org-pretty-math-fraction-style 'compact)
                                          (org-pretty-math--compact-term-p children)
                                          (org-pretty-math--compact-term-p lower)))
                            (ratio (if compact
                                       (concat (draw children 1 0.32 nil)
                                               (draw '((symbol "⁄")) 0 0 nil)
                                               (draw lower 1 -0.16 nil))
                                     (concat (term children depth offset)
                                             (draw '((literal "/")) depth offset nil)
                                             (term lower depth offset)))))
                       (setq in-fraction nil)
                       ;; A following power or adjacent factor must not look
                       ;; like part of the denominator or a mixed number.
                       (if (and independent
                                (org-pretty-math--fraction-boundary-p previous t)
                                (org-pretty-math--fraction-boundary-p (cadr tail) nil))
                           ratio
                         (wrap ratio depth offset))))
                    ('binomial
                     ;; Use an explicit function name.  Protect commas inside
                     ;; either argument from becoming extra argument separators.
                     (let ((args (mapcar (lambda (nodes)
                                           (let ((s (draw nodes depth offset alphabet)))
                                             (if (string-search "," s)
                                                 (concat "(" s ")") s)))
                                         (list children (nth 3 node)))))
                       (concat (draw '((operator "binom") (literal "(")) depth offset nil)
                               (car args) (draw '((literal ", ")) depth offset nil)
                               (cadr args) (draw '((literal ")")) depth offset nil))))
                    ('accent
                     (let ((inner (draw children depth offset alphabet))
                           (mark (cdr (assoc value org-pretty-math--accents))))
                       (cond
                        ((and graphical (member value '("overline" "underline")))
                         (add-face-text-property
                          0 (length inner) (if (equal value "overline")
                                               '(:overline t) '(:underline t)) nil inner)
                         inner)
                        ((and (= (length inner) 1)
                              (or (and noninteractive (not graphical)) (char-displayable-p mark)))
                         (let ((result (concat inner (string mark))))
                           (set-text-properties 1 2 (text-properties-at 0 inner) result)
                           result))
                        (t (throw 'unsupported nil)))))
                    ('alphabet
                     (when alphabet (throw 'unsupported nil))
                     (if (not (equal value "mathscr"))
                         (draw children depth offset value)
                       (let* ((inner (draw children depth offset "mathrm"))
                              (family org-pretty-math-mathscr-font)
                              (entity (and graphical family
                                           (find-font (font-spec :family family))))
                              (font (and entity (open-font entity 18))))
                         (unless (and font (string-match-p "\\`[A-Za-z]+\\'" inner)
                                      (cl-every (lambda (c) (font-has-char-p font c)) inner))
                           (throw 'unsupported nil))
                         (add-face-text-property 0 (length inner)
                                                 (list :family family :slant 'normal) nil inner)
                         inner)))
                    ('script
                     (let* ((up (= value ?^))
                            (delta (if up org-pretty-math-superscript-raise
                                     (- org-pretty-math-subscript-lower)))
                            (inner (draw children (1+ depth) (+ offset (* size delta))
                                         alphabet t)))
                       (if graphical inner (concat (string value) "{" inner "}"))))
                    (_
                     (let* ((roman (member alphabet '("mathrm" "symup")))
                            (italic (equal alphabet "mathit"))
                            (text (if (and alphabet (not roman) (not italic))
                                      (concat (mapcar (lambda (c)
                                                        (org-pretty-math--styled c alphabet))
                                                      value))
                                    (copy-sequence value)))
                            (face (cond ((and alphabet (not roman) (not italic))
                                         'org-pretty-math-symbol-face)
                                        ((string-match-p "^[0-9]$" text)
                                         'org-pretty-math-number-face)
                                        (roman 'org-pretty-math-operator-face)
                                        ((and (or italic (not alphabet)) (eq kind 'variable))
                                         'org-pretty-math-variable-face)
                                        ((eq kind 'symbol) 'org-pretty-math-symbol-face)
                                        (t 'org-pretty-math-operator-face))))
                       (when (and (or graphical (not noninteractive))
                                  (not (cl-every #'char-displayable-p text)))
                         (throw 'unsupported nil))
                       (when (and (not (string-empty-p org-pretty-math-relation-space))
                                  (member text org-pretty-math--spaced-relations))
                         (setq text (concat org-pretty-math-relation-space text
                                            org-pretty-math-relation-space)))
                       (when graphical
                         (setq face (list (list :height (float (* size org-pretty-math-scale)))
                                          face))
                         (when (> depth 0)
                           (push 'org-pretty-math-script-face (cdr face))
                           (put-text-property 0 (length text) 'display (list 'raise offset) text)))
                       (when (and (eq kind 'symbol) (eq children 'bold))
                         (setq face (cons 'bold (ensure-list face))))
                       (propertize text 'face face))))))
              nodes ""))))
      (when tree (draw tree 0 0.0 nil t))))))

(provide 'org-pretty-math-render)
;;; org-pretty-math-render.el ends here
