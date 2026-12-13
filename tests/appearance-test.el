;;; appearance-test.el --- Check Org presentation -*- lexical-binding: t; -*-

(require 'ert)
(require 'org-pretty-math-appearance)
(require 'ox-latex)

(defun opm-test-labels ()
  (delq nil (mapcar (lambda (ov) (overlay-get ov 'org-pretty-math-label))
                    (overlays-in (point-min) (point-max)))))

(ert-deftest opm-blocks-and-qed ()
  (with-temp-buffer
    (org-mode)
    (insert "#+language: ru\n\n#+begin_theorem\nTest\n#+end_theorem\n"
            "#+begin_proof\nText.\n#+end_proof\n"
            "#+begin_proof\nDone. \\qedhere\n#+end_proof\n"
            "#+begin_src text\n#+begin_proof\n#+end_proof\n#+end_src\n")
    (let ((text (buffer-string)))
      (org-pretty-math-appearance-mode 1)
      (jit-lock-fontify-now)
      (should (member "Теорема." (opm-test-labels)))
      (should (= (cl-count "□" (opm-test-labels) :test #'equal) 1))
      (should (= (cl-count "Доказательство." (opm-test-labels) :test #'equal) 2))
      (goto-char 1)
      (search-forward "Text.")
      (insert " □")
      (jit-lock-fontify-now)
      (should-not (member "□" (opm-test-labels)))
      (delete-char -2)
      (setq-local org-pretty-math-block-language 'en)
      (org-pretty-math-appearance-mode 1)
      (jit-lock-fontify-now)
      (should (member "Theorem." (opm-test-labels)))
      (org-pretty-math-appearance-mode -1)
      (should-not (opm-test-labels))
      (should (equal text (buffer-string))))))

(ert-deftest opm-hidden-tags-export ()
  (with-temp-buffer
    (org-mode)
    (insert "#+SELECT_TAGS: keep\n#+LATEX_HEADER: \\usepackage{amsmath}\n"
            "* First :keep:\n:PROPERTIES:\n:CUSTOM_ID: first\n:END:\n"
            "Included.\n* Second :drop:\nExcluded.\n")
    (setq-local org-pretty-math-appearance-features '(tags preamble export))
    (let* ((org-export-use-babel nil)
           (org-latex-prefer-user-labels t)
           (before (org-export-as 'latex nil nil t)))
      (org-pretty-math-appearance-mode 1)
      (jit-lock-fontify-now)
      (should (string-match-p "Included" before))
      (should-not (string-match-p "Excluded" before))
      (should (equal before (org-export-as 'latex nil nil t)))
      (goto-char 1)
      (search-forward ":keep:")
      (let ((pos (1- (point))))
        (should (equal (get-char-property pos 'display) ""))
        (org-pretty-math--appearance-move)
        (should-not (get-char-property pos 'display))
        (should (member "keep" (org-get-tags)))
        (forward-line)
        (org-pretty-math--appearance-move)
        (should (equal (get-char-property pos 'display) "")))
      (org-pretty-math-toggle-appearance-feature 'tags)
      (jit-lock-fontify-now)
      (should (= (length (opm-test-labels)) 2)))))

(ert-deftest opm-drawers-comments-and-markers ()
  (with-temp-buffer
    (org-mode)
    (insert "* Heading\n:PROPERTIES:\n:ID: one\n:END:\n:DRAW:\nText\n:END:\n# Note\n\nBody\n")
    (setq-local org-pretty-math-appearance-features '(properties comments emphasis))
    (let ((old org-hide-emphasis-markers))
      (org-pretty-math-appearance-mode 1)
      (jit-lock-fontify-now)
      (should org-hide-emphasis-markers)
      (should (= 4 (length (opm-test-labels))))
      (org-pretty-math-toggle-appearance-feature 'drawers)
      (jit-lock-fontify-now)
      (should (= 7 (length (opm-test-labels))))
      (org-pretty-math-appearance-mode -1)
      (should (eq old org-hide-emphasis-markers)))))

(provide 'appearance-test)
;;; appearance-test.el ends here
