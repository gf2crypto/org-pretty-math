;;; org-pretty-math-parser.el --- Parse a subset of math -*- lexical-binding: t; -*-

;;; Commentary:
;; Input is the body of one Org fragment, without the delimiters.  Reject
;; the whole fragment if a command, group or script cannot be interpreted.

;;; Code:
(require 'cl-lib)
(require 'org-entities)
(require 'org-pretty-math-registry)

(defconst org-pretty-math--symbols
  '(("epsilon" . "ϵ") ("varepsilon" . "ε") ("phi" . "ϕ") ("varphi" . "φ")
    ("mid" . "∣") ("ell" . "ℓ") ("leq" . "≤") ("geq" . "≥") ("ne" . "≠")
    ("to" . "→") ("gets" . "←") ("mapsto" . "↦") ("perp" . "⊥") ("top" . "⊤")
    ("subseteq" . "⊆") ("supseteq" . "⊇") ("setminus" . "∖") ("times" . "×")
    ("leqslant" . "⩽") ("geqslant" . "⩾") ("varnothing" . "∅")
    ("pm" . "±") ("mp" . "∓") ("ll" . "≪") ("gg" . "≫") ("downarrow" . "↓")
    ("uparrow" . "↑") ("dotsc" . "…") ("dotsb" . "⋯") ("dotsm" . "⋯")
    ("vdots" . "⋮") ("ddots" . "⋱") ("lceil" . "⌈") ("rceil" . "⌉")
    ("lfloor" . "⌊") ("rfloor" . "⌋") ("lVert" . "‖") ("rVert" . "‖")
    ("bigcup" . "⋃") ("bigcap" . "⋂") ("bigoplus" . "⨁") ("bigotimes" . "⨂")
    ("longrightarrow" . "⟶") ("Longrightarrow" . "⟹") ("longmapsto" . "⟼")
    ("iff" . "⟺") ("varkappa" . "ϰ") ("chi" . "χ") ("nmid" . "∤")
    ("ldots" . "…") ("cdots" . "⋯") ("dots" . "…") ("circ" . "∘")
    ("langle" . "⟨") ("rangle" . "⟩") ("lvert" . "|") ("rvert" . "|")
    ("vert" . "|") ("Vert" . "‖") ("|" . "‖") ("{" . "{") ("}" . "}")
    (" " . " ") ("," . " ") (";" . " ") ("quad" . " ") ("qquad" . "  ")))

(defconst org-pretty-math--entities
  (split-string
   "alpha beta gamma delta zeta eta theta vartheta iota kappa lambda mu nu xi
    pi rho sigma tau upsilon chi psi omega Gamma Delta Theta Lambda Xi Pi Sigma
    Upsilon Phi Psi Omega infty in notin le ge neq equiv approx sim cdot
    oplus otimes cap cup subset supset emptyset forall exists pm partial nabla
    sum prod int rightarrow leftarrow Rightarrow Leftarrow Leftrightarrow star"))

(defconst org-pretty-math--operators
  (split-string "sin cos tan log ln exp lim sup inf max min dim gcd det ker deg arg mod bmod"))

(defconst org-pretty-math--delimiter-sizes
  '(("left" "middle" "right") ("bigl" "bigm" "bigr")
    ("Bigl" "Bigm" "Bigr") ("biggl" "biggm" "biggr") ("Biggl" "Biggm" "Biggr")))
(defconst org-pretty-math--brackets
  '(("(" . ")") ("[" . "]") ("{" . "}") ("⟨" . "⟩") ("|" . "|") ("‖" . "‖")
    ("⌊" . "⌋") ("⌈" . "⌉")))
(defconst org-pretty-math--accents
  '(("vec" . #x20D7) ("hat" . #x302) ("widehat" . #x302) ("bar" . #x304)
    ("tilde" . #x303) ("widetilde" . #x303) ("overline" . #x305)
    ("underline" . #x332)))

(defun org-pretty-math--symbol (name)
  (or (cdr (assoc name org-pretty-math--symbols))
      (when (member name org-pretty-math--entities)
        (let ((entity (org-entity-get name)))
          (when (and (nth 2 entity) (= 1 (length (nth 6 entity))))
            (nth 6 entity))))))

(defconst org-pretty-math--fonts
  '("mathbb" "mathcal" "mathscr" "mathfrak" "mathrm" "mathbf" "mathit" "mathsf"
    "boldsymbol" "symbfit" "symup"))

(defun org-pretty-math--known-p (name)
  (or (org-pretty-math--lookup name)
      (org-pretty-math--symbol name)
      (member name org-pretty-math--operators)
      (member name org-pretty-math--fonts)
      (assoc name org-pretty-math--accents)
      (cl-some (lambda (sizes) (member name sizes)) org-pretty-math--delimiter-sizes)
      (member name '("operatorname" "text"))))

(defvar org-pretty-math--budget nil)

(defun org-pretty-math--parse (body &optional stack parameters)
  "Return a tree for BODY or nil for an unsupported expression.
STACK bounds recursive expansion.  PARAMETERS holds parsed arguments."
  (catch 'unsupported
    (let ((i 0) (n (length body)) (case-fold-search nil)
          (org-pretty-math--budget (if stack org-pretty-math--budget (list 8192))))
      (cl-labels
          ((fail () (throw 'unsupported nil))
           (peek () (and (< i n) (aref body i)))
           (take () (prog1 (or (peek) (fail)) (cl-incf i)))
           (space () (while (memq (peek) '(?\s ?\t)) (take)))
           (letter (c) (and c (or (<= ?A c ?Z) (<= ?a c ?z))))
           (argument (depth)
             (space)
             (if (eq (peek) ?{)
                 (progn (take) (sequence-of depth ?}))
               (let ((node (atom-at depth)))
                 (when (eq (car node) 'delimiter) (fail))
                 (list node))))
           (expand (name rule depth)
             (when (or (member name stack) (>= (length stack) 12)) (fail))
             (if (eq (car rule) 'literal)
                 (list 'literal (cadr rule))
               (let ((default (nth 3 rule)) args)
                 (dotimes (index (cadr rule))
                   (space)
                   (push (if (and (zerop index) default)
                             (if (eq (peek) ?\[)
                                 (progn (take) (sequence-of (1+ depth) ?\]))
                               (or (org-pretty-math--parse default (cons name stack))
                                   (fail)))
                           (argument (1+ depth)))
                         args))
                 (setq args (nreverse args))
                 (if (eq (car rule) 'handler)
                     (let ((s (ignore-errors (apply (nth 2 rule) args))))
                       (unless (and (stringp s) (> (length s) 0)) (fail))
                       (list 'literal s))
                   (list 'group name
                         (or (org-pretty-math--parse (nth 2 rule) (cons name stack) args)
                             (fail)))))))
           (command (depth)
             (let* ((start i)
                    (name (progn (if (letter (peek))
                                     (while (letter (peek)) (take))
                                   (take))
                                 (substring body start i)))
                    (rule (org-pretty-math--lookup name))
                    (symbol (org-pretty-math--symbol name)))
               (cond
                (rule (expand name rule depth))
                (symbol (list 'symbol symbol))
                ((member name '("mod" "bmod")) (list 'operator " mod"))
                ((member name org-pretty-math--operators) (list 'operator name))
                ((assoc name org-pretty-math--accents)
                 (list 'accent name (argument (1+ depth))))
                ((cl-some (lambda (sizes) (member name sizes))
                          org-pretty-math--delimiter-sizes)
                 (space)
                 (let ((delimiter (atom-at (1+ depth))))
                   (unless (memq (car delimiter) '(literal symbol)) (fail))
                   (list 'delimiter (cadr delimiter) name)))
                ((member name org-pretty-math--fonts)
                 (list 'alphabet name (argument (1+ depth))))
                ((member name '("operatorname" "text"))
                 (space)
                 (unless (eq (take) ?{) (fail))
                 (let ((beg i))
                   (while (and (peek) (not (eq (peek) ?})))
                     (when (memq (take) '(?{ ?\\ ?$ ?% ?# ?& ?^ ?_ ?~ ?\n)) (fail)))
                   (let ((value (substring body beg i)))
                     (take)
                     (list 'operator value))))
                (t (fail)))))
           (atom-at (depth)
             (when (or (> depth 24) (< (cl-decf (car org-pretty-math--budget)) 0)) (fail))
             (let ((c (take)))
               (cond ((= c ?\\) (command depth))
                     ((and (= c ?#) parameters)
                      (let ((index (- (take) ?1)))
                        (unless (<= 0 index (1- (length parameters))) (fail))
                        (list 'group "" (nth index parameters))))
                     ((memq c '(?{ ?} ?^ ?_ ?& ?# ?$ ?% ?~ ?\n ?\r)) (fail))
                     ((letter c) (list 'variable (string c)))
                     (t (list 'literal (string c))))))
           (sequence-of (depth grouped)
             (when (> depth 24) (fail))
             (let (nodes scripts pairs)
               (space)
               (while (and (peek) (not (eq (peek) grouped)))
                 (cond
                  ((memq (peek) '(?^ ?_))
                   (let ((kind (take)))
                     (when (or (null nodes) (memq kind scripts)) (fail))
                     (push kind scripts)
                     (push (list 'script kind (argument (1+ depth))) nodes)))
                  (t
                   (setq scripts nil)
                   (let ((next (atom-at depth)))
                     (when (eq (car next) 'delimiter)
                       (let* ((name (nth 2 next)) (char (cadr next))
                              (sizes (assoc name org-pretty-math--delimiter-sizes))
                              (close (cdr (assoc char org-pretty-math--brackets))))
                         (cond ((and sizes close)
                                (push (list (cadr sizes) (nth 2 sizes) close) pairs))
                               ((and pairs (equal name (caar pairs))
                                     (member char '("|" "‖" "∣"))))
                               ((and pairs (equal (cdr (car pairs)) (list name char)))
                                (pop pairs))
                               (t (fail)))
                         (setq next (list 'symbol char))))
                     (when (and (eq (caar nodes) 'operator)
                                (or (memq (car next) '(variable operator alphabet))
                                    (string-match-p "^[0-9]" (cadr next))))
                       (push '(literal " ") nodes))
                     (push next nodes))))
                 (space))
               (when pairs (fail))
               (when grouped (unless (eq (take) grouped) (fail)))
               (or (nreverse nodes) (fail)))))
        (when (<= n 4096)
          (let ((tree (sequence-of 0 nil)))
            (and (= i n) tree)))))))

(provide 'org-pretty-math-parser)
;;; org-pretty-math-parser.el ends here
