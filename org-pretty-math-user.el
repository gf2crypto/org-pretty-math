;;; org-pretty-math-user.el --- Personal notation for articles and lectures -*- lexical-binding: t; -*-

;;; Code:
(require 'org-pretty-math-registry)
(require 'org-pretty-math-auto)
(require 'org-pretty-math-render)

;; Palette of the course slides in pres_header.sty.
(dolist (entry '(("Secondary" . "#2563EB") ("Accent" . "#F59E0B") ("Muted" . "#6B7280")))
  (unless (assoc (car entry) org-pretty-math-colors)
    (push entry org-pretty-math-colors)))

(declare-function my/paper--templates "paper-export" (beamer))
(declare-function my/paper--source-beamer-p "paper-export" ())
(declare-function my/paper--read-template "paper-export" (&optional ask))

(defun org-pretty-math-user--paper-template ()
  "Use the same template as F9 without prompting or exporting."
  (when (and buffer-file-name (not (file-remote-p buffer-file-name))
             (fboundp 'my/paper--read-template)
             (not (equal (file-name-nondirectory (directory-file-name default-directory))
                         "build")))
    (let ((name (my/paper--read-template)))
      (unless (equal name "-")
        (cdr (assoc name (my/paper--templates (my/paper--source-beamer-p))))))))

(setq org-pretty-math-preview-template-function #'org-pretty-math-user--paper-template)

(org-pretty-math-register-macro "\\vect" 1 "\\symbfit{#1}")
(org-pretty-math-register-macro "\\matr" 1 "\\symbfit{#1}")
(org-pretty-math-register-macro "\\code" 1 "\\mathcal{#1}")
(org-pretty-math-register-macro "\\elt" 1 "\\symup{#1}")
(org-pretty-math-register-macro "\\str" 1 "\\symup{#1}")
(org-pretty-math-register-macro "\\getsR" 0 "\\sample")
(org-pretty-math-register-scale "\\scalemath")

;; The operator in the articles takes no argument.  The coding course
;; supplies its own parentheses and consumes one argument.
(dolist (profile '(article pqsigrm book crypto-slides public-key-slides))
  (dolist (name '("wt" "rank" "supp"))
    (org-pretty-math-register-macro
     (concat "\\" name) 0 (concat "\\operatorname{" name "}") profile)))
(dolist (profile '(article pqsigrm coding-slides crypto-slides public-key-slides))
  (org-pretty-math-register-macro "\\ord" 0 "\\operatorname{ord}" profile))
(dolist (profile '(book coding-slides))
  (org-pretty-math-register-macro "\\floor" 1 "\\lfloor#1\\rfloor" profile)
  (org-pretty-math-register-macro "\\ceil" 1 "\\lceil#1\\rceil" profile))
(dolist (profile '(coding-slides crypto-slides))
  (org-pretty-math-register-macro "\\bydef" 0 "\\stackrel{\\mathrm{def}}{=}" profile))

;; Slides using optional letters, including the bare default forms.
(org-pretty-math-register-macro "\\vect" 1 "\\symbfit{#1}" 'coding-slides "v")
(org-pretty-math-register-macro "\\matr" 1 "\\symbfit{#1}" 'coding-slides "M")
(org-pretty-math-register-macro "\\code" 0 "\\mathcal{C}" 'coding-slides)
(org-pretty-math-register-macro "\\gf" 1 "\\mathbb{F}_{#1}" 'coding-slides "2")
(org-pretty-math-register-macro "\\gl" 1 "\\mathrm{GL}_{#1}" 'coding-slides "2")
(org-pretty-math-register-macro "\\GL" 0 "\\mathrm{GL}" 'coding-slides)
(org-pretty-math-register-macro "\\supp" 1 "\\operatorname{supp}(#1)" 'coding-slides)
(org-pretty-math-register-macro "\\Supp" 1 "\\operatorname{supp}(#1)" 'coding-slides)
(org-pretty-math-register-macro "\\wt" 1 "\\operatorname{wt}(#1)" 'coding-slides)
(org-pretty-math-register-macro "\\rank" 1 "\\operatorname{rank}#1" 'coding-slides)
(dolist (letter '("a" "b" "c" "e" "g" "h" "m" "s" "u" "x" "y"))
  (org-pretty-math-register-macro (concat "\\" letter "ect") 0
                                  (concat "\\vect[" letter "]") 'coding-slides))
(dolist (letter '("a" "b" "e" "f" "g" "h"))
  (org-pretty-math-register-macro (concat "\\" letter "atr") 0
                                  (concat "\\matr[" (upcase letter) "]") 'coding-slides))
(org-pretty-math-register-macro "\\svect" 0 "\\vect[s]" 'coding-slides)
(org-pretty-math-register-macro "\\gpub" 0 "\\gatr_{\\mathsf{pub}}" 'coding-slides)
(org-pretty-math-register-macro "\\hpub" 0 "\\hatr_{\\mathsf{pub}}" 'coding-slides)
(org-pretty-math-register-macro "\\mcel" 0 "\\mathrm{McEl}" 'coding-slides)
(org-pretty-math-register-macro "\\nied" 0 "\\mathrm{NiEd}" 'coding-slides)

;; Cryptocode with keys, primitives, asymptotics and security parameter n.
(org-pretty-math-register-macro "\\pcalgostyle" 1 "\\mathsf{#1}" 'coding-slides)
(dolist (op '(("pk" . "pk") ("sk" . "sk") ("kgen" . "KGen")
              ("enc" . "Enc") ("dec" . "Dec") ("cgen" . "CGen")
              ("decode" . "Decode") ("proj" . "proj")))
  (org-pretty-math-register-macro (concat "\\" (car op)) 0
                                  (concat "\\mathsf{" (cdr op) "}") 'coding-slides))
(org-pretty-math-register-macro "\\secpar" 0 "n" 'coding-slides)
(org-pretty-math-register-macro "\\negl" 1 "\\mathsf{negl}(#1)" 'coding-slides "\\secpar")
(org-pretty-math-register-macro "\\adv" 0 "\\mathcal{A}" 'coding-slides)
(org-pretty-math-register-macro "\\NN" 0 "\\mathbb{N}" 'coding-slides)
(org-pretty-math-register-macro "\\set" 1 "\\{#1\\}" 'coding-slides)

(dolist (letter '("F" "N" "R" "Z"))
  (org-pretty-math-register-macro (concat "\\" letter) 0
                                  (concat "\\mathbb{" letter "}") 'book))
(dolist (letter '("a" "b" "c" "e" "u" "x" "y" "z"))
  (org-pretty-math-register-macro (concat "\\bf" letter) 0
                                  (concat "\\mathbf{" letter "}") 'book))
(org-pretty-math-register-macro "\\Pr" 2 "\\mathrm{Pr}_{#1}[#2]" 'book)
(org-pretty-math-register-macro "\\Exp" 2 "\\mathrm{E}_{#1}[#2]" 'book)
(org-pretty-math-register-macro "\\bfzero" 0 "\\mathbf{0}" 'book)
(org-pretty-math-register-macro "\\dist" 0 "\\operatorname{dist}" 'book)
(org-pretty-math-register-macro "\\scalarmul" 2 "\\langle#1,#2\\rangle" 'book)

(dolist (profile '(article pqsigrm))
  (org-pretty-math-register-macro "\\GF" 1 "\\mathbb{F}_{#1}" profile)
  (org-pretty-math-register-macro "\\vecspace" 1 "\\mathcal{#1}" profile))
(org-pretty-math-register-macro "\\eval" 0 "\\operatorname{eval}" 'article)
(org-pretty-math-register-macro "\\HRM" 0 "\\code{HRM}" 'article)
(org-pretty-math-register-macro "\\eval" 0 "\\mathsf{eval}" 'pqsigrm)
(org-pretty-math-register-macro "\\Gpub" 0 "G_{\\mathrm{pub}}" 'pqsigrm)
(org-pretty-math-register-macro "\\GL" 0 "\\mathrm{GL}" 'pqsigrm)

;; Both slide decks use mu for negligible functions, but the public-key
;; course uses upright roman letters for PubK instead of sans serif.
(dolist (profile '(crypto-slides public-key-slides))
  (dolist (name '("Enc" "Gen" "Dec"))
    (org-pretty-math-register-macro
     (concat "\\" name) 0 (concat "\\operatorname{" name "}") profile))
  (org-pretty-math-register-macro "\\negl" 0 "\\mu" profile)
  (org-pretty-math-register-macro
   "\\PubK" 0 (if (eq profile 'crypto-slides) "\\mathsf{PubK}" "\\mathrm{PubK}") profile)
  (dolist (suffix '("EAV" "CPA" "CCA" "LR"))
    (org-pretty-math-register-macro
     (concat "\\PubK" suffix) 0
     (concat "\\PubK^{\\mathrm{" (if (equal suffix "LR") "LR-cpa" suffix) "}}") profile)))

(dolist (op '(("Mac" . "Mac") ("Verify" . "Vrfy") ("SignForge" . "Sig-forge")
              ("MacForge" . "Mac-forge") ("MacSForge" . "Mac-sforge")
              ("HashColl" . "Hash-coll") ("EncForge" . "Enc-Forge") ("RSAinv" . "RSA-inv")))
  (org-pretty-math-register-macro (concat "\\" (car op)) 0
                                  (concat "\\operatorname{" (cdr op) "}") 'crypto-slides))
(dolist (name '("PrivK" "Init" "GetBits" "Dist" "Sign" "Trans" "Ident"))
  (org-pretty-math-register-macro (concat "\\" name) 0 (concat "\\mathsf{" name "}") 'crypto-slides))
(dolist (suffix '("EAV" "CPA" "CCA"))
  (org-pretty-math-register-macro (concat "\\PrivK" suffix) 0
                                  (concat "\\PrivK^{\\mathrm{" suffix "}}") 'crypto-slides))
(org-pretty-math-register-macro "\\fnc" 1 "\\mathsf{#1}" 'crypto-slides)

;; The corresponding lecture notes use typewriter lettering.
(dolist (name '("Enc" "Dec" "Gen" "PrivK" "PubK" "Dist" "Init" "GetBits"))
  (org-pretty-math-register-macro (concat "\\" name) 0 (concat "\\mathtt{" name "}") 'crypto-notes))
(org-pretty-math-register-macro "\\fnc" 1 "\\mathtt{#1}" 'crypto-notes)

;; The project names below are fallbacks for macros supplied by packages
;; or export templates.  A literal definition in the document wins.
(defun org-pretty-math-user--profile (template rules)
  (let* ((file (or buffer-file-name template ""))
         (case-fold-search nil)
         (profile
          (cond
           ((or (and (gethash "mect" rules) (gethash "gatr" rules))
                (string-match-p "/intro_to_codebased_cryptography_slides/" file)) 'coding-slides)
           ((or (and (gethash "Pr" rules) (gethash "Exp" rules))
                (string-match-p "/modern-cryptography-book/" file)) 'book)
           ((or (equal (nth 2 (gethash "PubK" rules)) "\\mathsf{PubK}")
                (string-match-p "/foundations_of_cryptography\\.lecture_course/slides\\.org\\'" file))
            'crypto-slides)
           ((or (equal (nth 2 (gethash "PubK" rules)) "\\mathrm{PubK}")
                (string-match-p "/lecture_public_key_crypto/pkc\\.slides\\.org\\'" file))
            'public-key-slides)
           ((string-match-p "/cmc\\.master\\.cryptography-into\\.lecture-notes/" file)
            'crypto-notes)
           ((or (gethash "HRM" rules) (string-match-p "/article_hadamard[^/]*/" file)) 'article)
           ((or (gethash "Gpub" rules) (string-match-p "/pqsigrm-article/" file)) 'pqsigrm))))
    ;; These are intentional display conventions even if the TeX
    ;; implementation uses a font switch or a more elaborate construction.
    (dolist (name '("vect" "matr" "symbfit" "getsR" "scalemath"))
      (remhash name rules))
    (when (eq profile 'coding-slides)
      ;; The course template applies blackboard bold twice to F and
      ;; builds an operator name indirectly.  Use the equivalent rules.
      (dolist (pair '(("gf" . "\\mathbb{\\field}") ("supp" . "\\operatorname{\\supportname}")
                      ("mcel" . "\\pcnotionstyle{McEl}") ("nied" . "\\pcnotionstyle{NiEd}")))
        (when (string-search (cdr pair) (or (nth 2 (gethash (car pair) rules)) ""))
          (remhash (car pair) rules))))
    ;; Reuse notation shared by all profiles that define it.  Reject
    ;; indirect conflicts too, e.g. \gatr expands via the optional \matr.
    (let ((shared (make-hash-table :test #'equal)))
      (maphash
       (lambda (key rule)
         (let* ((name (cdr key)) (old (gethash name shared)))
           (puthash name (if (or (null old) (equal old rule)) rule 'conflict) shared)))
       org-pretty-math--rules)
      (let ((again t))
        (while again
          (setq again nil)
          (maphash
           (lambda (name rule)
             (when (eq (car-safe rule) 'macro)
               (let ((body (concat (nth 2 rule) " " (nth 3 rule))) (pos 0))
                 (while (string-match (rx "\\" (group (+ (in "a-zA-Z")))) body pos)
                   (setq pos (match-end 0))
                   (when (eq (gethash (match-string 1 body) shared) 'conflict)
                     (puthash name 'conflict shared)
                     (setq again t))))))
           shared)))
      (maphash
       (lambda (name rule)
         (unless (or (eq rule 'conflict) (gethash name rules)
                     (gethash (cons nil name) org-pretty-math--rules)
                     (and profile (gethash (cons profile name) org-pretty-math--rules))
                     (org-pretty-math--known-p name))
           (puthash name rule rules)))
       shared))
    profile))

(setq org-pretty-math-auto-profile-function #'org-pretty-math-user--profile)

(defun org-pretty-math-user--template-changed (property _value)
  (when (and (eq property :template) (bound-and-true-p org-pretty-math-mode))
    (org-pretty-math--queue-preamble)))

(with-eval-after-load 'paper-export
  (advice-add 'my/paper--remember :after #'org-pretty-math-user--template-changed))

(provide 'org-pretty-math-user)
;;; org-pretty-math-user.el ends here
