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
  "How to display fractions of letters and short integers.
Nil leaves them to LaTeX in Hybrid and shows source in Pretty.
Compact uses a raised numerator and lowered denominator in graphical
Emacs.  Linear uses a slash at normal size."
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

(defun org-pretty-math--fraction-boundary-p (node)
  "Whether NODE separates a fraction from a neighbouring term."
  (or (null node)
      (and (memq (car node) '(literal symbol))
           (member (cadr node) '("=" "+" "-" "±" "∓" "≤" "≥" "<" ">" "≠" "≈" ",")))))

(defconst org-pretty-math--spaced-relations
  '("=" "∈" "∉" "→" "≤" "≥" "≠" "<" ">" "≈" "≡" "⪯" "⪰" "≳" "≲" "≪̸" "≫̸" "≝"
    "∼" "≅" "≃" "⋍" "≍" "∝" "≐" "≜" "⋘" "⋙" "⊋" "⊏" "⊐" "⊑" "⊒" "⊧" "⊢"
    "↔" "⟷" "⟺" "⟹" "⟸" "⇝" "↪" "↩" "↠" "↞" "↕" "⇑" "⇓" "⇕" "↗" "↘" "↖" "↙")
  "Relations spaced according to `org-pretty-math-relation-space'.")

(defun org-pretty-math--render (tree &optional graphical)
  "Render TREE.  Use raised scripts when GRAPHICAL is non-nil."
  (catch 'unsupported
    (let ((remaining 8192))
     (cl-labels
        ((draw (nodes depth offset alphabet)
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
                                  (zerop depth))
                       (throw 'unsupported nil))
                     (let* ((compact (and graphical (eq org-pretty-math-fraction-style 'compact)))
                            (level (if compact 1 0))
                            (num (draw children level (if compact 0.32 0.0) nil))
                            (den (draw (nth 3 node) level (if compact -0.16 0.0) nil))
                            (slash (draw (if compact '((symbol "⁄")) '((literal "/"))) 0 0 nil))
                            (ratio (concat num slash den)))
                       ;; A following power or adjacent factor must not look
                       ;; like part of the denominator or a mixed number.
                       (if (and (eq nodes tree)
                                (org-pretty-math--fraction-boundary-p previous)
                                (org-pretty-math--fraction-boundary-p (cadr tail)))
                           ratio
                         (concat (draw '((literal "(")) 0 0 nil) ratio
                                 (draw '((literal ")")) 0 0 nil)))))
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
                                         alphabet)))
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
      (when tree (draw tree 0 0.0 nil))))))

(provide 'org-pretty-math-render)
;;; org-pretty-math-render.el ends here
