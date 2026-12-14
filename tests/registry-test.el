;;; registry-test.el --- Check profile resolution and expansion -*- lexical-binding: t; -*-

(require 'math-test)
(require 'org-pretty-math-preamble)

(defmacro opm-test-with-registry (&rest body)
  (declare (indent 0))
  `(let ((org-pretty-math--rules (make-hash-table :test #'equal))
         (org-pretty-math--session-rules (make-hash-table :test #'equal))
         (org-pretty-math--config-file nil))
     (with-temp-buffer
       (org-mode)
       ,@body)))

(ert-deftest opm-paper-export-template-selection ()
  (opm-test-with-registry
    (let ((org-pretty-math-preview-template-function nil)
          (buffer-file-name (expand-file-name "test.org"))
          (choice "last"))
      (org-pretty-math-reload-commands (locate-library "org-pretty-math-user.el"))
      (cl-letf (((symbol-function 'my/paper--read-template) (lambda () choice))
                ((symbol-function 'my/paper--source-beamer-p) (lambda () t))
                ((symbol-function 'my/paper--templates)
                 (lambda (slides)
                   (should slides)
                   '(("default" . "default.org") ("last" . "chosen.org")))))
        (should (equal (funcall org-pretty-math-preview-template-function) "chosen.org"))
        (setq choice "-")
        (should-not (funcall org-pretty-math-preview-template-function))))))

(ert-deftest opm-test-profiles ()
  (opm-test-with-registry
    (org-pretty-math-reload-commands (locate-library "org-pretty-math-user.el"))
    (should (equal (opm-test-draw "\\vect{x}\\matr{A}\\vect{\\alpha}") "𝒙𝑨𝜶"))
    (should (equal (opm-test-draw "\\code{C}") "𝒞"))
    (should (equal (opm-test-draw "\\matr{G}_{\\str{pub}}") "𝑮_{pub}"))
    (should-not (opm-test-draw "\\code"))
    (org-pretty-math-select-preamble 'coding-slides)
    (should (equal (opm-test-draw "\\code+\\vect+\\matr") "𝒞+𝒗+𝑴"))
    (should (equal (opm-test-draw "\\eect\\gatr") "𝒆𝑮"))
    (should (equal (opm-test-draw "\\gf[q^m]") "𝔽_{q^{m}}"))
    (should-not (opm-test-draw "\\vect[x"))
    (org-pretty-math-select-preamble 'crypto-slides)
    (should (equal (opm-test-draw "\\Verify(x)") "Vrfy(x)"))
    (org-pretty-math-select-preamble 'book)
    (should (equal (opm-test-draw "\\Pr{i}{A}") "Pr_{i}[A]"))
    (should-not (opm-test-draw "\\gatr"))))

(ert-deftest opm-test-live-rule ()
  (opm-test-with-registry
    (insert "A \\(\\alpha\\) b.")
    (org-pretty-math-mode 1)
    (org-pretty-math-register "\\alpha" "global")
    (org-pretty-math-register "\\alpha" "local" 'article)
    (should (equal (opm-test-strings) '("global")))
    (org-pretty-math-select-preamble 'article)
    (should (equal (opm-test-strings) '("local")))
    (org-pretty-math-add-command "\\alpha" "mine")
    (org-pretty-math-reload-commands (locate-library "org-pretty-math-user.el"))
    (should (equal (opm-test-strings) '("mine")))
    (with-temp-buffer
      (should (equal (opm-test-draw "\\alpha") "α")))
    (org-pretty-math-mode -1)))

(ert-deftest opm-test-cycle-and-invalid-macro ()
  (opm-test-with-registry
    (org-pretty-math-register-macro "\\one" 0 "\\two")
    (org-pretty-math-register-macro "\\two" 0 "\\one")
    (org-pretty-math-register-macro "\\bad" 1 "#2")
    (org-pretty-math-register-handler "\\test" 1 (lambda (_) "result"))
    (should-not (opm-test-draw "a+\\one"))
    (should-not (opm-test-draw "\\bad{x}"))
    (should (equal (opm-test-draw "\\test{z}") "result"))))

(ert-deftest opm-test-report ()
  (opm-test-with-registry
    (insert "#+LATEX_HEADER: \\newcommand{\\foo}{\\unknownbar}\n"
            "#+LATEX_HEADER_EXTRA: % \\def\\skip{x}\n\n"
            "\\(\\foo\\foo+\\unknownbar+\\alpha\\)\n\n"
            "#+begin_src text\n\\(\\skip\\)\n#+end_src\n")
    (should (equal (org-pretty-math--declarations) '(("foo" "newcommand" 1))))
    (should (equal (org-pretty-math--unknown) '(("foo" . 2) ("unknownbar" . 1))))
    (org-pretty-math-register "\\foo" "F")
    (org-pretty-math-scan-preamble)
    (should (equal (org-pretty-math--unknown) '(("unknownbar" . 1))))))

(provide 'registry-test)
;;; registry-test.el ends here
