;;; hybrid-test.el --- Check trusted preview lifecycle -*- lexical-binding: t; -*-

(require 'math-test)
(require 'check-hybrid)

(defun opm-test-images ()
  (cl-remove-if-not (lambda (ov) (overlay-get ov 'org-pretty-math-hybrid))
                    (overlays-in 1 (point-max))))

(defmacro opm-test-preview-buffer (&rest body)
  (declare (indent 0))
  `(with-temp-buffer
     (org-mode)
     (insert "A \\(x\\) B \\(\\frac{a}{b}\\) C.\n\n#+name: eq-test\n"
             "\\begin{equation}\nx=1\n\\end{equation}\n\nD\n")
     (let* ((buffer-file-name (expand-file-name "test.org"))
            (org-pretty-math-trusted-previews (list (list buffer-file-name :header "test")))
            (org-pretty-math-time-budget nil)
            (org-pretty-math-auto-preview t))
       (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                 ((symbol-function 'image-type-available-p) (lambda (_) t))
                 ((symbol-function 'char-displayable-p) (lambda (_) t))
                 ((symbol-function 'org-pretty-math--preview-schedule) #'ignore))
         (unwind-protect (progn ,@body) (org-pretty-math-mode -1))))))

(ert-deftest opm-hybrid-trusted-only ()
  (opm-test-preview-buffer
    (let ((org-pretty-math-trusted-previews nil))
      (org-pretty-math-set-display 'hybrid)
      (org-pretty-math--fontify 1 (point-max))
      (should-not (opm-test-images)))
    (let ((org-pretty-math-auto-preview nil))
      (org-pretty-math-set-display 'hybrid)
      (org-pretty-math--fontify 1 (point-max))
      (should-not (opm-test-images)))
    (org-pretty-math-set-display 'pretty)
    (org-pretty-math--fontify 1 (point-max))
    (should-not (opm-test-images))
    (org-pretty-math-set-display 'hybrid)
    (dotimes (_ 2) (org-pretty-math--fontify 1 (point-max)))
    (should (= (length (opm-test-images)) 2))
    (should (equal (opm-test-strings) '("x")))
    (goto-char 1)
    (search-forward "#+name:")
    (should-not (get-char-property (point) 'org-pretty-math-hybrid))
    (search-forward "x=1")
    (should (eq (get-char-property (point) 'org-pretty-math-hybrid) 'pending))
    (should (org-pretty-math--ignore-preview))
    (org-pretty-math-set-display 'source)
    (should-not (opm-test-images))
    (should-not (opm-test-overlays))))

(ert-deftest opm-hybrid-edit-and-invalidate ()
  (opm-test-preview-buffer
    (org-pretty-math-set-display 'hybrid)
    (org-pretty-math--fontify 1 (point-max))
    (goto-char 1)
    (search-forward "frac")
    (let ((ov (cl-find-if (lambda (o) (overlay-get o 'org-pretty-math-hybrid))
                          (overlays-at (point)))))
      (org-pretty-math--preview-put ov "image")
      (should-not (overlay-get ov 'display))
      (end-of-line)
      (org-pretty-math--move)
      (should (equal (overlay-get ov 'display) "image"))
      (search-backward "frac")
      (org-pretty-math--move)
      (should-not (overlay-get ov 'display))
      (insert "a")
      (should-not (overlay-buffer ov)))))

(ert-deftest opm-hybrid-input-scope ()
  (let* ((dir (make-temp-file (expand-file-name ".opm-test-" default-directory) t))
         (buffer-file-name (expand-file-name "a.org" dir))
         (profile '(:header "main" :figures "figures" :tikz "extra"))
         (file (expand-file-name "figures/a.tikz" dir)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory file))
          (with-temp-file file (insert "\\begin{tikzpicture}\\end{tikzpicture}"))
          (should (equal (org-pretty-math--preview-request
                          "\\begin{figure}[!htbp]\n\\centering\\small\\input{figures/a.tikz}\n\\end{figure}"
                          profile)
                         '("main\nextra" "\\small\n\\begin{tikzpicture}\\end{tikzpicture}\n")))
          (dolist (bad '("\\input{figures/a.tikz}"
                         "\\begin{figure}\\input{figures/../a.tikz}\\end{figure}"
                         "\\begin{figure}\\input{missing.tikz}\\end{figure}"
                         "\\begin{figure}\\input{figures/a.tikz}\\input{figures/a.tikz}\\end{figure}"))
            (should-not (org-pretty-math--preview-request bad profile)))
          (with-temp-file file (insert "\\input{other}"))
          (should-not (org-pretty-math--preview-request
                       "\\begin{figure}\\input{figures/a.tikz}\\end{figure}" profile)))
      (delete-directory dir t))))

(ert-deftest opm-hybrid-no-export-number ()
  (let ((source "\\begin{equation}\nx=1\n\\end{equation}"))
    (should (equal (org-pretty-math--preview-request source '(:header "main"))
                   '("main" "\\begin{equation*}\nx=1\n\\end{equation*}")))
    (should-not (string-search "*" source))))

(ert-deftest opm-hybrid-audit-excludes-captions-and-code ()
  (with-temp-buffer
    (org-mode)
    (insert "#+caption: test\n\\begin{equation}\nx=1\n\\end{equation}\n\n"
            "Text \\(x\\).\n\n#+begin_src text\n\\(y\\)\n#+end_src\n")
    (let ((rows (opm-check-hybrid--rows)))
      (should (equal (mapcar #'last rows) '((:environments) (:fragments))))
      (should (equal (buffer-substring-no-properties (caar rows) (cadar rows))
                     "\\begin{equation}\nx=1\n\\end{equation}")))))

(provide 'hybrid-test)
;;; hybrid-test.el ends here
