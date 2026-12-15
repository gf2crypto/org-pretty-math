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
    ("longleftarrow" . "⟵") ("Longleftarrow" . "⟸")
    ("longleftrightarrow" . "⟷") ("Longleftrightarrow" . "⟺")
    ("preceq" . "⪯") ("succeq" . "⪰") ("gtrsim" . "≳") ("lesssim" . "≲")
    ("%" . "%")
    ("iff" . "⟺") ("varkappa" . "ϰ") ("chi" . "χ") ("nmid" . "∤")
    ("prec" . "≺") ("preccurlyeq" . "≼") ("subsetneq" . "⊊") ("ni" . "∋")
    ("wedge" . "∧") ("bigwedge" . "⋀") ("vee" . "∨") ("colon" . ":")
    ;; Some Org names denote text characters or different relations.
    ("simeq" . "≃") ("asymp" . "≍") ("backsimeq" . "⋍") ("doteq" . "≐")
    ("thicksim" . "∼") ("supsetneq" . "⊋")
    ("sqsubset" . "⊏") ("sqsupset" . "⊐") ("sqsubseteq" . "⊑") ("sqsupseteq" . "⊒")
    ("sqcup" . "⊔") ("sqcap" . "⊓") ("uplus" . "⊎")
    ("bigsqcup" . "⨆") ("bigsqcap" . "⨅") ("biguplus" . "⨄")
    ("odot" . "⊙") ("ominus" . "⊖") ("oslash" . "⊘") ("boxplus" . "⊞")
    ("boxtimes" . "⊠") ("diamond" . "⋄") ("bullet" . "∙")
    ("bot" . "⊥") ("models" . "⊧") ("vdash" . "⊢")
    ("implies" . "⟹") ("impliedby" . "⟸")
    ("rightsquigarrow" . "⇝") ("hookrightarrow" . "↪") ("hookleftarrow" . "↩")
    ("twoheadrightarrow" . "↠") ("twoheadleftarrow" . "↞")
    ("updownarrow" . "↕") ("Updownarrow" . "⇕")
    ("nearrow" . "↗") ("searrow" . "↘") ("nwarrow" . "↖") ("swarrow" . "↙")
    ("iint" . "∬") ("iiint" . "∭") ("iiiint" . "⨌")
    ("oint" . "∮") ("oiint" . "∯") ("oiiint" . "∰")
    ("Box" . "□") ("square" . "□") ("hslash" . "ℏ") ("Re" . "ℜ") ("Im" . "ℑ")
    ("ldots" . "…") ("cdots" . "⋯") ("dots" . "…") ("circ" . "∘") ("ast" . "∗")
    ("langle" . "⟨") ("rangle" . "⟩") ("lvert" . "|") ("rvert" . "|")
    ("vert" . "|") ("Vert" . "‖") ("|" . "‖") ("{" . "{") ("}" . "}")
    (" " . " ") ("," . " ") (";" . " ") ("quad" . " ") ("qquad" . "  ")))

(defconst org-pretty-math--entities
  (split-string
   "alpha beta gamma delta zeta eta theta vartheta iota kappa lambda mu nu xi
    pi rho sigma tau upsilon chi psi omega Gamma Delta Theta Lambda Xi Pi Sigma
    Upsilon Phi Psi Omega infty in notin le ge neq equiv approx sim cdot
    oplus otimes cap cup subset supset emptyset forall exists pm partial nabla
    sum prod int rightarrow leftarrow leftrightarrow Rightarrow Leftarrow Leftrightarrow star
    cong propto triangleq lll ggg neg land lor nexists Uparrow Downarrow hbar aleph"))

(defconst org-pretty-math--large-operators
  '("∑" "∏" "∫" "∬" "∭" "⨌" "∮" "∯" "∰" "⋃" "⋂" "⋀" "⨁" "⨂" "⨆" "⨅" "⨄")
  "Symbols that accept explicit limits or nolimits.")

(defconst org-pretty-math--operators
  (split-string "sin cos tan log ln exp lim sup inf max min dim gcd det ker deg arg mod bmod Pr"))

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
    "mathtt" "boldsymbol" "symbfit" "symup"))

(defun org-pretty-math--known-p (name)
  (or (org-pretty-math--lookup name)
      (org-pretty-math--symbol name)
      (member name org-pretty-math--operators)
      (member name org-pretty-math--fonts)
      (assoc name org-pretty-math--accents)
      (cl-some (lambda (sizes) (member name sizes)) org-pretty-math--delimiter-sizes)
      (member name '("operatorname" "text" "sample" "binom" "tbinom" "dbinom" "sqrt"
                     "frac" "tfrac" "dfrac" "begin" "end" "\\"
                     "mathpunct" "mathord" "mathbin" "stackrel" "rm" "pmod"
                     "limits" "nolimits" "liminf" "limsup"
                     "big" "Big" "not" "!"))))

(defvar org-pretty-math--budget nil)

(defun org-pretty-math--operator-space-p (left right)
  "Check the adjacent atoms of LEFT and RIGHT through expanded macros."
  ;; Keep the groups intact for scripts and rendering.  Only their edges
  ;; determine spacing, as in \rank\matr{G} or \dim\code{C}.
  (while (eq (car left) 'group)
    (setq left (car (last (nth 2 left)))))
  (when (eq (car left) 'operator)
    (while (eq (car right) 'group)
      (setq right (car (nth 2 right))))
    (and (not (string-match-p (rx space string-end) (cadr left)))
         (or (memq (car right) '(variable alphabet))
             (and (memq (car right) '(operator literal symbol))
                  (string-match-p (rx string-start alnum) (cadr right)))))))

(defun org-pretty-math--parse-rows (body)
  "Parse a complete display into rows of independently parsed cells.
Each cell must be self-contained.  Share the outer expansion budget and
reject the whole display if even one cell cannot be parsed."
  (when (string-match
         (rx string-start "\\begin{"
             (group (or (seq (or "align" "gather" "multline") (? "*"))
                        "aligned" "split" "gathered" "multlined"))
             "}" (group (* nonl)) "\\end{" (backref 1) "}"
             (* blank) (group (? (in ".,;"))) string-end)
         body)
    (let* ((name (match-string 1 body))
           (suffix (match-string 3 body))
           (content (string-trim (match-string 2 body)))
           (align (string-search "&" content))
           (lines (split-string (concat (string-remove-suffix "\\\\" content) suffix)
                                (regexp-quote "\\\\") nil "[ \t]+"))
           rows)
      (when (and align (not (member name '("align" "align*" "aligned" "split"))))
        (throw 'unsupported nil))
      (dolist (line lines)
        ;; Do not mistake an optional row distance or placement for math.
        (when (or (string-empty-p line) (string-match-p (rx string-start (in "[*")) line))
          (throw 'unsupported nil))
        ;; Keep empty cells in && and leading &.  A separate equals sign
        ;; in a three-cell row belongs to the right side of the equation.
        (let ((cells (split-string line "&" nil "[ \t]+")))
          (when (and (length= cells 3) (equal (cadr cells) "="))
            (setq cells (list (car cells) (concat "=" (nth 2 cells)))))
          (push (mapcar (lambda (cell)
                          (unless (string-empty-p cell)
                            (org-pretty-math--parse-sequence cell nil nil)))
                        cells)
                rows)))
      (list (list 'rows (and align t) (nreverse rows))))))

(defun org-pretty-math--parse (body &optional stack parameters)
  "Return a tree for BODY or nil for an unsupported expression.
STACK bounds recursive expansion.  PARAMETERS holds parsed arguments."
  (catch 'unsupported
    (when (> (length body) 4096) (throw 'unsupported nil))
    (let ((case-fold-search nil)
          (org-pretty-math--budget (if stack org-pretty-math--budget (list 8192))))
      ;; A physical line break in math is whitespace, including after a
      ;; control word.  Never join paragraphs or discard TeX comments.
      (when (string-search "\n" body)
        (when (string-match-p (rx "\n" (* blank) "\n") body) (throw 'unsupported nil))
        (setq body (replace-regexp-in-string (rx "\n" (* blank)) " " body)))
      (when (and (null stack) (string-match-p (rx string-start (* blank) "\\begin{") body))
        (setq body (string-trim body))
        (when (string-match (rx string-start "\\begin{" (group "equation" (? "*")) "}"
                                (group (* nonl)) "\\end{" (backref 1) "}" string-end) body)
          (setq body (string-trim (match-string 2 body)))))
      (if (and (null stack) (string-prefix-p "\\begin{" body))
          (org-pretty-math--parse-rows body)
        (org-pretty-math--parse-sequence body stack parameters)))))

(defun org-pretty-math--parse-sequence (body stack parameters)
  "Parse a single sequence of math atoms in BODY."
  (let ((i 0) (n (length body)))
    (save-match-data
      (cl-labels
          ((fail () (throw 'unsupported nil))
           (peek () (and (< i n) (aref body i)))
           (take () (prog1 (or (peek) (fail)) (cl-incf i)))
           ;; An explicit \! suppresses the automatic operator space.
           (space ()
             (let (tight)
               (while (cond ((memq (peek) '(?\s ?\t)) (take))
                            ((and (eq (peek) ?\\) (< (1+ i) n)
                                  (= (aref body (1+ i)) ?!))
                             (cl-incf i 2)
                             (setq tight t))))
               tight))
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
                ((equal name "thicksim") (list 'symbol symbol 'bold))
                (symbol (list 'symbol symbol))
                ;; Cryptocode's sampling relation is one atom, including the dollar.
                ((equal name "sample") '(sample "←$"))
                ((member name '("mod" "bmod")) (list 'operator " mod"))
                ((member name '("liminf" "limsup"))
                 (list 'operator (concat "lim " (substring name 3))))
                ((equal name "pmod")
                 (list 'group name
                       (append '((operator " (mod ")) (argument (1+ depth))
                               '((literal ")")))))
                ((member name '("mathpunct" "mathord" "mathbin"))
                 (let ((arg (argument (1+ depth))))
                   (unless (and (= (length arg) 1)
                                (memq (caar arg) '(literal symbol variable)))
                     (fail))
                   (car arg)))
                ((equal name "stackrel")
                 ;; U+225D is specifically equality by definition.
                 (let ((top (argument (1+ depth))) (base (argument (1+ depth))))
                   (unless (and (equal base '((literal "=")))
                                (equal top '((alphabet "mathrm" ((variable "d")
                                                                (variable "e")
                                                                (variable "f"))))))
                     (fail))
                   '(symbol "≝")))
                ((member name org-pretty-math--operators) (list 'operator name))
                ((member name '("frac" "tfrac" "dfrac" "binom" "tbinom" "dbinom"))
                 (list (if (string-suffix-p "frac" name) 'fraction 'binomial)
                       name (argument (1+ depth)) (argument (1+ depth))))
                ((equal name "sqrt")
                 (space)
                 ;; An optional degree cannot be treated as the radicand.
                 (when (eq (peek) ?\[) (fail))
                 (list 'root name (argument (1+ depth))))
                ((member name '("big" "Big"))
                 (space)
                 (let ((node (atom-at (1+ depth))))
                   (unless (and (memq (car node) '(literal symbol))
                                (member (cadr node) '("/" "|" "‖" "∣"))) (fail))
                   node))
                ((equal name "not")
                 (space)
                 (let* ((rel (atom-at (1+ depth)))
                        (neg (cdr (assoc (cadr rel) '(("∈" . "∉") ("∋" . "∌")
                                        ("=" . "≠") ("∣" . "∤") ("⊆" . "⊈")
                                        ("≪" . "≪̸") ("≫" . "≫̸")
                                        ("⊂" . "⊄") ("≡" . "≢") ("∼" . "≁"))))))
                   (unless (and neg (memq (car rel) '(literal symbol))) (fail))
                   (list 'symbol neg)))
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
                 (when (and (equal name "operatorname") (eq (peek) ?*)) (take))
                 (space)
                 (unless (eq (take) ?{) (fail))
                 (let ((beg i))
                   (while (and (peek) (not (eq (peek) ?})))
                     (pcase (take)
                       (?\\ (unless (and (equal name "operatorname") (eq (take) ?,)) (fail)))
                       (?~ (unless (equal name "text") (fail)))
                       ((or ?{ ?$ ?% ?# ?& ?^ ?_ ?\n) (fail))))
                   (let ((value (string-replace "~" " "
                                                (string-replace "\\," " " (substring body beg i)))))
                     (take)
                     (list 'operator value))))
                (t (fail)))))
           (atom-at (depth)
             (when (or (> depth 24) (< (cl-decf (car org-pretty-math--budget)) 0)) (fail))
             (let ((c (take)))
               (cond ((= c ?\\) (command depth))
                     ((= c ?{)
                      ;; Dropping the braces of {a+b}^2 would change the base.
                      (let* ((outer (and (zerop depth)
                                         (string-blank-p (substring body 0 (1- i)))))
                             (nodes (sequence-of (1+ depth) ?})))
                        (cond ((null (cdr nodes)) (car nodes))
                              ((and outer (string-blank-p (substring body i)))
                               (list 'group "" nodes))
                              (t (fail)))))
                     ((and (= c ?#) parameters)
                      (let ((index (- (take) ?1)))
                        (unless (<= 0 index (1- (length parameters))) (fail))
                        (list 'group "" (nth index parameters))))
                     ((memq c '(?} ?^ ?_ ?& ?# ?$ ?% ?~ ?\n ?\r)) (fail))
                     ((letter c) (list 'variable (string c)))
                     (t (list 'literal (string c))))))
           (sequence-of (depth grouped)
             (when (> depth 24) (fail))
             (let (nodes scripts pairs tight)
               (space)
               ;; The legacy font switch is scoped to a braced text label.
               (when (and (eq grouped ?}) (eq (peek) ?\\)
                          (eql i (string-match (rx "\\rm" (+ blank) (group (+ alpha))
                                                   (* blank) "}") body i)))
                 (push (list 'operator (match-string 1 body)) nodes)
                 (setq i (1- (match-end 0))))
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
                     (when (and (not tight)
                                (org-pretty-math--operator-space-p (car nodes) next))
                       (push '(literal " ") nodes))
                     (push next nodes))))
                 (setq tight (space))
                 ;; Keep both scripts, placing them beside the operator.
                 (when (and (eq (peek) ?\\)
                            (or (eq (caar nodes) 'operator)
                                (and (eq (caar nodes) 'symbol)
                                     (member (cadar nodes) org-pretty-math--large-operators)))
                            (eql i (string-match (rx "\\" (or "limits" "nolimits")
                                                     (group (or string-end (not (in "a-zA-Z")))))
                                                 body i)))
                   (setq i (match-beginning 1))
                   (setq tight (space))))
               (when pairs (fail))
               (when grouped (unless (eq (take) grouped) (fail)))
               (or (nreverse nodes) (fail)))))
        (let ((tree (sequence-of 0 nil)))
          (unless (= i n) (fail))
          tree)))))

(provide 'org-pretty-math-parser)
;;; org-pretty-math-parser.el ends here
