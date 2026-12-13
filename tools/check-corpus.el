;;; check-corpus.el --- Measure complete strings, never emit source -*- lexical-binding: t; -*-

(require 'org-pretty-math)
(let (command-line-args-left)
  (load (expand-file-name "inventory.el" (file-name-directory load-file-name)) nil t))

(defun opm-corpus-row (path)
  "Count successes for PATH with built-in, global and selected rules."
  (let* ((data (opm-inventory-file path))
         (formulas (aref data 1))
         (n (length formulas))
         (plain 0) (global 0) (selected 0) (errors 0)
         (builtin (make-hash-table :test #'equal))
         (profile
          (cond ((string-match-p "/intro_to_codebased_cryptography_slides/" path)
                 'coding-slides)
                ((string-match-p "/modern-cryptography-book/" path) 'book)
                ((string-match-p "/\\(article_hadamard[^/]*\\|pqsigrm-article\\)/" path)
                 'article))))
    (when (> n 0)
      (cl-labels ((draw (body)
                    (let ((text (org-pretty-math--render (org-pretty-math--parse body))))
                      (and text (not (string-empty-p text))))))
        (cl-loop for entry across formulas
                 for body = (aref entry 1)
                 unless (or (equal (aref entry 0) "env") (string-match-p "\n" body))
                 do (condition-case nil
                        (progn
                          (let ((org-pretty-math--rules builtin))
                            (when (draw body) (cl-incf plain)))
                          (when (draw body) (cl-incf global))
                          (let ((org-pretty-math-preamble-profile profile))
                            (when (draw body) (cl-incf selected))))
                      (error (cl-incf errors)))))
      (list n plain global selected errors))))

(let ((gc-cons-threshold (* 64 1024 1024))
      (sums '(0 0 0 0 0)) (i 0))
  (org-pretty-math-reload-commands (locate-library "org-pretty-math-user.el"))
  (dolist (path (sort (delete-dups (mapcar #'file-truename command-line-args-left)) #'string<))
    (unless (member (downcase (file-name-nondirectory path)) '("readme.org" "worklog.org"))
      (when-let* ((row (opm-corpus-row path)))
        (princ (format "%2d %S\n" (cl-incf i) row))
        (setq sums (cl-mapcar #'+ sums row)))))
  (princ (format "Total %S\n" sums))
  (setq command-line-args-left nil)
  (unless (zerop (car (last sums))) (kill-emacs 1)))

;;; check-corpus.el ends here
