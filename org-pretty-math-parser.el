;;; org-pretty-math-parser.el --- Parse a subset of math -*- lexical-binding: t; -*-

;;; Commentary:
;; Input is the body of one Org fragment, without the delimiters.  Reject
;; the whole fragment if a command, group or script cannot be interpreted.

;;; Code:
(require 'cl-lib)
(require 'org-entities)

(defconst org-pretty-math--symbols
  '(("epsilon" . "ϵ") ("varepsilon" . "ε") ("phi" . "ϕ") ("varphi" . "φ")
    ("mid" . "∣") ("ell" . "ℓ") ("leq" . "≤") ("geq" . "≥") ("ne" . "≠")
    ("to" . "→") ("gets" . "←") ("mapsto" . "↦") ("perp" . "⊥") ("top" . "⊤")
    ("subseteq" . "⊆") ("supseteq" . "⊇") ("setminus" . "∖") ("times" . "×")
    ("leqslant" . "⩽") ("geqslant" . "⩾") ("varnothing" . "∅")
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
  (split-string "sin cos tan log ln exp lim sup inf max min dim gcd det ker deg arg"))

(defun org-pretty-math--symbol (name)
  (or (cdr (assoc name org-pretty-math--symbols))
      (when (member name org-pretty-math--entities)
        (let ((entity (org-entity-get name)))
          (when (and (nth 2 entity) (= 1 (length (nth 6 entity))))
            (nth 6 entity))))))

(defun org-pretty-math--parse (body)
  "Return a tree for BODY or nil for an unsupported expression."
  (catch 'unsupported
    (let ((i 0) (n (length body)) (case-fold-search nil))
      (cl-labels
          ((fail () (throw 'unsupported nil))
           (peek () (and (< i n) (aref body i)))
           (take () (prog1 (or (peek) (fail)) (cl-incf i)))
           (space () (while (memq (peek) '(?\s ?\t)) (take)))
           (letter (c) (and c (or (<= ?A c ?Z) (<= ?a c ?z))))
           (argument (depth)
             (space)
             (if (eq (peek) ?{)
                 (progn (take) (sequence-of depth t))
               (list (atom-at depth))))
           (command (depth)
             (let* ((start i)
                    (name (progn (if (letter (peek))
                                     (while (letter (peek)) (take))
                                   (take))
                                 (substring body start i)))
                    (symbol (org-pretty-math--symbol name)))
               (cond
                (symbol (list 'symbol symbol))
                ((member name org-pretty-math--operators) (list 'operator name))
                ((member name '("mathbb" "mathcal" "mathfrak" "mathrm" "mathbf"
                                "mathit" "mathsf" "boldsymbol" "symbfit" "symup"))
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
             (when (> depth 24) (fail))
             (let ((c (take)))
               (cond ((= c ?\\) (command depth))
                     ((memq c '(?{ ?} ?^ ?_ ?& ?# ?$ ?% ?~ ?\n ?\r)) (fail))
                     ((letter c) (list 'variable (string c)))
                     (t (list 'literal (string c))))))
           (sequence-of (depth grouped)
             (when (> depth 24) (fail))
             (let (nodes scripts)
               (space)
               (while (and (peek) (not (eq (peek) ?})))
                 (cond
                  ((memq (peek) '(?^ ?_))
                   (let ((kind (take)))
                     (when (or (null nodes) (memq kind scripts)) (fail))
                     (push kind scripts)
                     (push (list 'script kind (argument (1+ depth))) nodes)))
                  (t
                   (setq scripts nil)
                   (let ((next (atom-at depth)))
                     (when (and (eq (caar nodes) 'operator)
                                (or (memq (car next) '(variable operator alphabet))
                                    (string-match-p "^[0-9]" (cadr next))))
                       (push '(literal " ") nodes))
                     (push next nodes))))
                 (space))
               (when grouped (unless (eq (take) ?}) (fail)))
               (or (nreverse nodes) (fail)))))
        (when (<= n 4096)
          (let ((tree (sequence-of 0 nil)))
            (and (= i n) tree)))))))

(provide 'org-pretty-math-parser)
;;; org-pretty-math-parser.el ends here
