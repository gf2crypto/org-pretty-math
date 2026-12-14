;;; hybrid-test.el --- Check document preview lifecycle -*- lexical-binding: t; -*-

(require 'math-test)
(require 'check-hybrid)

(defun opm-test-images ()
  (cl-remove-if-not (lambda (ov) (overlay-get ov 'org-pretty-math-hybrid))
                    (overlays-in 1 (point-max))))

(defmacro opm-test-preview-buffer (&rest body)
  (declare (indent 0))
  `(with-temp-buffer
     (org-mode)
     (insert "A \\(x\\) B \\(\\frac{a}{b+1}\\) C.\n\n#+name: eq-test\n"
             "\\begin{equation}\nx=1\n\\end{equation}\n\nD\n")
     (let* ((buffer-file-name (expand-file-name "test.org"))
            (org-pretty-math-preview-template-function nil)
            (org-pretty-math-time-budget nil)
            (org-pretty-math-auto-preview t))
       (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                 ((symbol-function 'image-type-available-p) (lambda (_) t))
                 ((symbol-function 'char-displayable-p) (lambda (_) t))
                 ((symbol-function 'org-pretty-math--preview-schedule) #'ignore))
         (unwind-protect (progn ,@body) (org-pretty-math-mode -1))))))

(ert-deftest opm-hybrid-mode-boundaries ()
  (opm-test-preview-buffer
    (let ((org-pretty-math-auto-preview nil))
      (org-pretty-math-set-display 'hybrid)
      (org-pretty-math--fontify 1 (point-max))
      (should-not (opm-test-images)))
    (org-pretty-math-set-display 'pretty)
    (org-pretty-math--fontify 1 (point-max))
    (should-not (opm-test-images))
    (should (member "x=1" (opm-test-strings)))
    (org-pretty-math-set-display 'hybrid)
    (dotimes (_ 2) (org-pretty-math--fontify 1 (point-max)))
    (should (= (length (opm-test-images)) 1))
    (should (equal (opm-test-strings) '("x" "x=1")))
    (goto-char 1)
    (search-forward "#+name:")
    (should-not (get-char-property (point) 'org-pretty-math-hybrid))
    (search-forward "x=1")
    (should (get-char-property (point) 'org-pretty-math))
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

(ert-deftest opm-equations-share-text-rendering ()
  (opm-test-preview-buffer
    (erase-buffer)
    (insert "#+caption: Eq\n#+name: eq-test\n"
            "\\begin{equation*}\n  x^2\n\\end{equation*}\n\n"
            "\\begin{equation}x^2\\end{equation}\n\n\\[x^2\\]\n\n"
            "\\begin{equation}\n\\unknown{n}\n\\end{equation}\n\n"
            "\\begin{equation}\nx+y\n=z\n\\end{equation}\n\n"
            "#+begin_src text\n\\begin{equation}\nx\n\\end{equation}\n#+end_src\n")
    (let ((source (buffer-string)))
      (dolist (mode '(pretty hybrid pretty))
        (org-pretty-math-set-display mode)
        (jit-lock-fontify-now)
        (should (equal (opm-test-strings) '("x2" "x2" "x2")))
        (should (= (length (opm-test-images)) (if (eq mode 'hybrid) 2 0)))
        (goto-char 1)
        (search-forward "#+name:")
        (should-not (get-char-property (point) 'org-pretty-math))
        (search-forward "x^2")
        (should (cl-some (lambda (ov) (overlay-get ov 'before-string)) (overlays-at (point))))
        (org-pretty-math--move)
        (should-not (get-char-property (point) 'display))
        (goto-char (point-max))
        (org-pretty-math--move)
        (should (equal (opm-test-strings) '("x2" "x2" "x2")))
        (should (equal source (buffer-string)))))))

(ert-deftest opm-hybrid-matches-digit-height-and-retains-cache ()
  (let* ((svg "<svg viewBox='10.1 0 42 100'></svg>\n<!-- opm-digit 20.000000 -->\n")
         (ref (org-pretty-math--preview-reference svg))
         (image (list 'image :type 'svg :scale 1.0 :opm-digit (* ref 150)))
         (small (org-pretty-math--preview-fit image 200 12))
         (large (org-pretty-math--preview-fit small 100 18)))
    (should (= ref 0.2))
    (should (= (plist-get (cdr image) :scale) 1.0))
    (should (= (plist-get (cdr small) :scale) 0.4))
    (should (= (plist-get (cdr large) :scale) 0.6))
    (should (= (plist-get (cdr large) :max-width) 100))
    (should (eq large (org-pretty-math--preview-fit large 100 18)))
    (should-not (org-pretty-math--preview-reference "<svg/>"))
    (should-not (plist-get (cdr (org-pretty-math--preview-fit '(image :type svg) 40 12))
                           :scale))))

(ert-deftest opm-hybrid-fit-narrowest-window ()
  (save-window-excursion
    (opm-test-preview-buffer
      (switch-to-buffer (current-buffer))
      (delete-other-windows)
      (let* ((wide (selected-window))
             (narrow (split-window-right))
             (pixels 462)
             (original '(image :type svg :data "test"))
             (ov (opm-test-fraction)))
        (cl-letf (((symbol-function 'window-body-width)
                   (lambda (win pixelwise)
                     (should pixelwise)
                     (if (eq win wide) 946 pixels)))
                  ((symbol-function 'line-number-display-width)
                   (lambda (pixelwise)
                     (should pixelwise)
                     (if (eq (selected-window) wide) 66 77)))
                  ((symbol-function 'frame-char-width) (lambda () 11)))
          (org-pretty-math--preview-put ov original)
          (should (= (plist-get (cdr (overlay-get ov 'display)) :max-width) 363))
          (should (eq (selected-window) wide))
          (should (memq #'org-pretty-math--preview-resize window-size-change-functions))
          (setq pixels 130)
          (org-pretty-math--preview-resize narrow)
          (should (= (plist-get (cdr (overlay-get ov 'display)) :max-width) 31))
          (goto-char (overlay-start ov))
          (org-pretty-math--move)
          (setq pixels 1200)
          (org-pretty-math--preview-resize wide)
          (should-not (overlay-get ov 'display))
          (goto-char 1)
          (org-pretty-math--move)
          (should (= (plist-get (cdr (overlay-get ov 'display)) :max-width) 858))
          (should-not (plist-member (cdr original) :max-width)))
        (org-pretty-math-set-display 'pretty)
        (should-not (memq #'org-pretty-math--preview-resize window-size-change-functions))))))

(ert-deftest opm-hybrid-document-figure ()
  (let* ((dir (make-temp-file (expand-file-name ".opm-test-" default-directory) t))
         (buffer-file-name (expand-file-name "a.org" dir))
         (file (expand-file-name "figures/a.tikz" dir))
         (source "\\begin{figure}[!htbp]\n\\centering\\small\\input{figures/a.tikz}\n\\end{figure}"))
    (unwind-protect
        (progn
          (should-not (org-pretty-math--preview-source source))
          (make-directory (file-name-directory file))
          (with-temp-file file (insert "\\begin{tikzpicture}\\end{tikzpicture}"))
          (should (equal (org-pretty-math--preview-source source)
                         "\\small\n\\begin{tikzpicture}\\end{tikzpicture}")))
      (delete-directory dir t))))

(ert-deftest opm-hybrid-no-export-number ()
  (let ((source "\\begin{equation}\nx=1\n\\end{equation}"))
    (should (equal (org-pretty-math--preview-source source)
                   "\\begin{equation*}\nx=1\n\\end{equation*}"))
    (should-not (string-search "*" source))))

(ert-deftest opm-hybrid-fallback-for-entire-expression ()
  (opm-test-preview-buffer
    (setq buffer-file-name nil)
    (erase-buffer)
    (insert "A \\(x+\\unknown{z}\\) B \\(x^\\) C \\(\\binom{n}{2}\\) "
            "\\(\\tbinom n2\\) \\(\\dbinom{n}{2}\\) \\(x\\).\n"
            "#+begin_src text\n\\(\\secret\\)\n#+end_src\n")
    (org-pretty-math-set-display 'hybrid)
    (dotimes (_ 2) (org-pretty-math--fontify 1 (point-max)))
    (should (= (length (opm-test-images)) 5))
    (should (equal (opm-test-strings) '("x")))
    (goto-char 1)
    (search-forward "unknown")
    (let ((ov (car (overlays-at (point)))))
      (should (equal (buffer-substring (overlay-start ov) (overlay-end ov))
                     "\\(x+\\unknown{z}\\)")))
    (org-pretty-math-set-display 'pretty)
    (org-pretty-math--fontify 1 (point-max))
    (should-not (opm-test-images))))

(ert-deftest opm-hybrid-render-failure ()
  (opm-test-preview-buffer
    (cl-letf (((symbol-function 'org-pretty-math--render) #'ignore))
      (org-pretty-math-set-display 'hybrid)
      (org-pretty-math--fontify 1 (point-max))
      (should (= (length (opm-test-images)) 3)))))

(ert-deftest opm-hybrid-simple-fractions-and-limits ()
  (opm-test-preview-buffer
    (erase-buffer)
    (insert "A \\(\\sum\\limits_{i=1}^n x_i\\) B \\(\\frac1n\\) "
            "C \\(\\frac{x}{y+1}\\) D \\(\\binom{n}{2}\\).\n"
            "\\[\n  x=y\n\\]\n\n\\[\n x+y\n =z\n\\]\n")
    (let ((text (buffer-string)))
      (org-pretty-math-set-display 'hybrid)
      (should (eq org-pretty-math-fraction-style 'compact))
      (dolist (style '(compact linear nil default))
        (org-pretty-math-set-fraction-style style)
        (when (eq style 'default)
          (should-not (local-variable-p 'org-pretty-math-fraction-style)))
        (org-pretty-math--fontify 1 (point-max))
        (should (member "x=y" (opm-test-strings)))
        (should (member "∑i=1nxi" (opm-test-strings)))
        (should (= (length (opm-test-images)) (if style 3 4)))
        (when style
          (should (member (if (eq style 'linear) "1/n" "1⁄n") (opm-test-strings))))
        (should (equal text (buffer-string)))))))

(ert-deftest opm-hybrid-audit-excludes-captions-and-code ()
  (with-temp-buffer
    (org-mode)
    (insert "#+caption: test\n\\begin{equation}\nx=1\n\\end{equation}\n\n"
            "Text \\(x\\).\n\n#+begin_src text\n\\(y\\)\n#+end_src\n")
    (let ((rows (opm-check-hybrid--rows)))
      (should (equal (mapcar #'last rows) '((:environments) (:fragments))))
      (should (equal (buffer-substring-no-properties (caar rows) (cadar rows))
                     "\\begin{equation}\nx=1\n\\end{equation}")))))

(defconst opm-test-svg "<svg width='10' height='10'><rect width='9' height='9'/></svg>")

(defmacro opm-test-with-cache (&rest body)
  (declare (indent 0))
  (let ((dir (make-symbol "dir")))
    `(let* ((,dir (make-temp-file (expand-file-name ".opm-test-" default-directory) t))
            (default-directory (file-name-as-directory ,dir))
            (org-preview-latex-image-directory "images/")
            (org-preview-latex-default-process 'dvisvgm)
            (org-format-latex-options '(:foreground "black" :background "white" :scale 1.0)))
       (unwind-protect
           (cl-letf (((symbol-function 'create-image)
                      (lambda (bytes &rest _) (list 'image :data bytes)))
                     ((symbol-function 'image-size) (lambda (&rest _) '(10 . 10)))
                     ((symbol-function 'clear-image-cache) #'ignore)
                     ((symbol-function 'org-latex-color-format) #'identity)
                     ((symbol-function 'org--get-display-dpi) (lambda () 140.0)))
             ,@body)
         (delete-directory ,dir t)))))

(defun opm-test-fraction ()
  (org-pretty-math-set-display 'hybrid)
  (org-pretty-math--fontify 1 (point-max))
  (cl-find-if (lambda (ov) (< (overlay-start ov) 12)) (opm-test-images)))

(ert-deftest opm-hybrid-export-preamble ()
  (opm-test-with-cache
    (with-temp-file "setup.org"
      (insert "#+LATEX_HEADER: \\newcommand{\\setupOnly}{2}\n"))
    (with-temp-file "extra.org"
      (insert "#+LATEX_HEADER_EXTRA: \\newcommand{\\included}{3}\n"))
    (with-temp-file "template.org"
      (insert "#+LATEX_CLASS: special\n#+LATEX_CLASS_OPTIONS: [12pt]\n"
              "#+LATEX_COMPILER: xelatex\n#+LATEX_HEADER_EXTRA: \\newcommand{\\templateOnly}{4}\n"))
    (with-temp-buffer
      (org-mode)
      (insert "#+SETUPFILE: setup.org\n#+INCLUDE: \"extra.org\"\n"
              "#+LATEX_HEADER: \\newcommand{\\sourceOnly}{1}\n"
              "#+begin_src emacs-lisp\n(error \"Do not evaluate\")\n#+end_src\n"
              "\n\\(\\sourceOnly\\)\n")
      (setq-local org-latex-classes
                  '(("special" "\\documentclass{article}\n\\newcommand{\\classOnly}{0}")))
      (let ((org-pretty-math-preview-template-function (lambda () "template.org"))
            (org-format-latex-header "WRONG")
            (tick (buffer-chars-modified-tick)))
        (save-restriction
          (narrow-to-region (1- (point-max)) (point-max))
          (pcase-let ((`(,header ,engine) (org-pretty-math--document-preamble)))
            (should (equal engine "xelatex"))
            (dolist (part '("\\documentclass[12pt]{article}" "\\classOnly" "\\setupOnly"
                            "\\included" "\\templateOnly" "\\sourceOnly"))
              (should (string-search part header)))
            (should-not (string-search "WRONG" header))))
        (should (= tick (buffer-chars-modified-tick)))))))

(ert-deftest opm-hybrid-beamer-omits-slide-canvas-only-in-previews ()
  (with-temp-buffer
    (org-mode)
    (setq-local org-latex-classes
                '(("slides" "\\documentclass{beamer}\n[EXTRA]")))
    (insert "#+LATEX_CLASS: slides\n#+LATEX_CLASS_OPTIONS: [t,aspectratio=169]\n"
            "#+LATEX_HEADER: \\setbeamertemplate{background}{My slide}\n"
            "#+LATEX_HEADER: \\newcommand{\\pairs}[1]{\\binom{#1}{2}}\n\n"
            "\\[\\pairs{n}\\]\n")
    (let* ((org-pretty-math-preview-template-function nil)
           (org-export-use-babel nil)
           (before (org-export-as 'latex))
           (header (car (org-pretty-math--preview-context))))
      (should (string-search "\\documentclass[t,aspectratio=169]{beamer}" header))
      (should (string-search "\\newcommand{\\pairs}" header))
      (dolist (name '("background canvas" "background" "navigation symbols"))
        (let ((reset (format "\\setbeamertemplate{%s}{}" name)))
          (should (< (string-search "My slide" header) (string-search reset header)))
          (should-not (string-search reset before))))
      (should (equal before (org-export-as 'latex)))))
  (let ((article "\\documentclass{article}\n% \\documentclass{beamer}\n"))
    (should (equal article (org-pretty-math--preview-header article)))))

(ert-deftest opm-hybrid-keep-context-until-directive-change ()
  (opm-test-preview-buffer
    (org-pretty-math-set-display 'hybrid)
    (let ((first (org-pretty-math--preview-context)))
      (should (consp first))
      (insert "Plain edit.\n")
      (should (eq first (org-pretty-math--preview-context)))
      (let ((start (point)))
        (insert "#+LATEX_HEADER_EXTRA: \\newcommand{\\foo}{B}\n")
        (should-not org-pretty-math--preview-preamble)
        (should (string-search "\\foo" (car (org-pretty-math--preview-context))))
        (delete-region start (point))
        (should-not org-pretty-math--preview-preamble)
        (should (equal first (org-pretty-math--preview-context)))))))

(ert-deftest opm-hybrid-refresh-external-files ()
  (opm-test-with-cache
    (opm-test-preview-buffer
      (let ((file (expand-file-name "old.svg"))
            (ov (opm-test-fraction))
            (calls 0))
        (with-temp-file file (insert opm-test-svg))
        (set-file-times file (time-subtract (current-time) 60))
        (should (org-pretty-math--preview-restore ov "key" file))
        (should (consp (org-pretty-math--preview-context)))
        (org-pretty-math-refresh-previews)
        (should-not (overlay-buffer ov))
        (should-not org-pretty-math--preview-preamble)
        (setq ov (opm-test-fraction))
        (should-not (org-pretty-math--preview-restore ov "key" file))
        (cl-letf (((symbol-function 'org-pretty-math--preview-launch)
                   (lambda (&rest _) (cl-incf calls))))
          (org-pretty-math--preview-start ov)
          (should (= calls 1)))))))

(ert-deftest opm-hybrid-cache-reopen-and-repair ()
  (opm-test-with-cache
    (let ((worker (expand-file-name "worker.svg")) (jobs 0) file)
      (with-temp-file worker (insert opm-test-svg))
      (cl-letf (((symbol-function 'org-pretty-math--preview-launch)
                 (lambda (ov key _payload destination)
                   (cl-incf jobs)
                   (setq file destination)
                   (org-pretty-math--preview-ready ov key worker destination))))
        (opm-test-preview-buffer
          (org-pretty-math--preview-start (opm-test-fraction))
          (should (= jobs 1))
          (should (file-in-directory-p file "images")))
        (opm-test-preview-buffer
          (org-pretty-math--preview-start (opm-test-fraction))
          (should (= jobs 1))
          (with-temp-file file (insert "corrupt"))
          (org-pretty-math--preview-start (opm-test-fraction))
          (should (= jobs 1)))
        (opm-test-preview-buffer
          (org-pretty-math--preview-start (opm-test-fraction))
          (should (= jobs 2))
          (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string))
                         opm-test-svg))
          (let ((org-format-latex-options '(:foreground "black" :background "white" :scale 2)))
            (org-pretty-math--preview-start (opm-test-fraction))
            (should (= jobs 3)))
          (insert "#+LATEX_HEADER: \\newcommand{\\changed}{1}\n")
          (org-pretty-math--preview-start (opm-test-fraction))
          (should (= jobs 4)))
        (let ((org-pretty-math-disk-cache nil))
          (opm-test-preview-buffer
            (org-pretty-math--preview-start (opm-test-fraction))
            (should (= jobs 5))
            (should-not file)))
        (let ((org-preview-latex-image-directory "worker.svg/cache/"))
          (opm-test-preview-buffer
            (let ((ov (opm-test-fraction)))
              (org-pretty-math--preview-start ov)
              (should (eq (overlay-get ov 'org-pretty-math-hybrid) 'ready)))))))))

(provide 'hybrid-test)
;;; hybrid-test.el ends here
