;;; org-pretty-math-user.el --- Personal notation for articles and lectures -*- lexical-binding: t; -*-

;;; Code:
(require 'org-pretty-math-registry)
(require 'org-pretty-math-hybrid)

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

;; Slides using optional letters, including the bare default forms.
(org-pretty-math-register-macro "\\vect" 1 "\\symbfit{#1}" 'coding-slides "v")
(org-pretty-math-register-macro "\\matr" 1 "\\symbfit{#1}" 'coding-slides "M")
(org-pretty-math-register-macro "\\code" 0 "\\mathcal{C}" 'coding-slides)
(org-pretty-math-register-macro "\\gf" 1 "\\mathbb{F}_{#1}" 'coding-slides "2")
(org-pretty-math-register-macro "\\wt" 1 "\\operatorname{wt}(#1)" 'coding-slides)
(org-pretty-math-register-macro "\\rank" 1 "\\operatorname{rank}#1" 'coding-slides)
(dolist (letter '("a" "b" "c" "e" "g" "h" "m" "s" "u" "x" "y"))
  (org-pretty-math-register-macro (concat "\\" letter "ect") 0
                                  (concat "\\vect[" letter "]") 'coding-slides))
(dolist (letter '("a" "b" "e" "f" "g" "h"))
  (org-pretty-math-register-macro (concat "\\" letter "atr") 0
                                  (concat "\\matr[" (upcase letter) "]") 'coding-slides))

(dolist (letter '("F" "N" "R" "Z"))
  (org-pretty-math-register-macro (concat "\\" letter) 0
                                  (concat "\\mathbb{" letter "}") 'book))
(dolist (letter '("a" "b" "c" "e" "u" "x" "y" "z"))
  (org-pretty-math-register-macro (concat "\\bf" letter) 0
                                  (concat "\\mathbf{" letter "}") 'book))
(org-pretty-math-register-macro "\\Pr" 2 "\\mathrm{Pr}_{#1}[#2]" 'book)
(org-pretty-math-register-macro "\\Exp" 2 "\\mathrm{E}_{#1}[#2]" 'book)
(dolist (profile '(book article))
  (org-pretty-math-register-macro "\\wt" 0 "\\operatorname{wt}" profile)
  (org-pretty-math-register-macro "\\rank" 0 "\\operatorname{rank}" profile))
(org-pretty-math-register-macro "\\GF" 1 "\\mathbb{F}_{#1}" 'article)
(org-pretty-math-register-macro "\\vecspace" 1 "\\mathcal{#1}" 'article)

;; Algorithms declared as named operators in the cryptography slides.
(dolist (op '(("Enc" . "Enc") ("Gen" . "Gen") ("Dec" . "Dec") ("Mac" . "Mac")
              ("Verify" . "Vrfy") ("SignForge" . "Sig-forge") ("MacForge" . "Mac-forge")))
  (org-pretty-math-register-macro (concat "\\" (car op)) 0
                                  (concat "\\operatorname{" (cdr op) "}") 'crypto-slides))

(provide 'org-pretty-math-user)
;;; org-pretty-math-user.el ends here
