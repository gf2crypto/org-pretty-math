;;; org-pretty-math.el --- Read and edit math in Org -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "29.1") (org "9.6"))
;; Version: 0.1.0

;;; Commentary:
;; Enable org-pretty-math-mode in an Org buffer.  The formula at point
;; stays editable.  Toggle rendering with org-pretty-math-set-display.

;;; Code:
(require 'org)
(require 'org-element)
(require 'jit-lock)
(require 'org-pretty-math-render)
(require 'org-pretty-math-preamble)

(defvar org-fragtog-ignore-predicates)
(defvar org-pretty-math-mode)
(defvar-local org-pretty-math-display 'pretty)
(defvar-local org-pretty-math--cache nil)
(defvar-local org-pretty-math--current nil)

(defcustom org-pretty-math-auto-preview t
  "Allow active org-fragtog to preview complex formulas in Hybrid.
Leave this off when editing untrusted documents."
  :group 'org-pretty-math :type 'boolean)

(defcustom org-pretty-math-complex-regexp
  (rx (or "\n" (seq "\\" (or "begin" "frac" "tfrac" "dfrac" "sfrac"
                             "binom" "tbinom" "sqrt" "substack") word-end)))
  "Pattern identifying fragments to leave to Org in Hybrid.
Org LaTeX environments are always complex."
  :group 'org-pretty-math :type 'regexp)

(defun org-pretty-math--complex-p (value)
  (let ((case-fold-search nil))
    (and (eq org-pretty-math-display 'hybrid)
         (string-match-p org-pretty-math-complex-regexp value))))

(defun org-pretty-math--parse-cached (body)
  (let ((key (gethash body org-pretty-math--cache 'absent)))
    (if (eq key 'absent)
        (progn
          (when (>= (hash-table-count org-pretty-math--cache) 2048)
            (clrhash org-pretty-math--cache))
          (puthash body (org-pretty-math--parse body) org-pretty-math--cache))
      key)))

(defun org-pretty-math--fragment (beg)
  "Return (END BODY) for a complete one-line formula starting at BEG."
  (let* ((item (org-element-context))
         (value (org-element-property :value item)))
    (when (and (eq (org-element-type item) 'latex-fragment)
               (= beg (org-element-property :begin item))
               value (string-match-p (rx string-start (or "\\(" "\\[" "$")) value)
               (<= (length value) 4100)
               (not (org-pretty-math--complex-p value))
               (not (string-match-p "\n" value)))
      (let* ((end (- (org-element-property :end item)
                     (org-element-property :post-blank item)))
             (n (if (and (string-prefix-p "$" value)
                         (not (string-prefix-p "$$" value))) 1 2)))
        (when (and (= (- end beg) (length value)) (> (length value) (* 2 n)))
          (list end (substring-no-properties value n (- n))))))))

(defun org-pretty-math--show (beg end body)
  (unless (or (invisible-p beg)
              (cl-some (lambda (ov) (overlay-get ov 'display))
                       (overlays-in beg end)))
    (when-let* ((tree (org-pretty-math--parse-cached body))
                (text (org-pretty-math--render tree (display-graphic-p)))
                ((not (string-empty-p text))))
      (let ((ov (make-overlay beg end nil t nil)))
        (overlay-put ov 'org-pretty-math t)
        (overlay-put ov 'evaporate t)
        (overlay-put ov 'display text)))))

(defun org-pretty-math--fontify (start end)
  "Consider whole lines touching START through END, preserving match data."
  (when (and org-pretty-math-mode (memq org-pretty-math-display '(pretty hybrid)))
    (let ((cursor (point)))
      (save-match-data
        (save-excursion
          (goto-char end)
          (setq end (line-end-position))
          (goto-char start)
          (beginning-of-line)
          (while (re-search-forward (rx (or "\\(" "\\[" "$")) end t)
            (let* ((beg (match-beginning 0))
                   (resume (point))
                   (fragment (save-excursion
                               (goto-char beg)
                               (org-pretty-math--fragment beg))))
              (if (not fragment)
                  (goto-char resume)
                (pcase-let ((`(,finish ,body) fragment))
                  (if (and (<= beg cursor) (< cursor finish))
                      (setq org-pretty-math--current (cons beg finish))
                    (org-pretty-math--show beg finish body))
                  (goto-char finish)))))))))
  nil)

(defun org-pretty-math--move ()
  "Reveal the fragment at point and restore the one just left."
  (when (memq org-pretty-math-display '(pretty hybrid))
    (let ((old org-pretty-math--current))
      (when (and old (not (and (<= (car old) (point)) (< (point) (cdr old)))))
        (setq org-pretty-math--current nil)
        (when (<= (point-min) (car old) (point-max))
          (save-match-data
            (save-excursion
              (goto-char (car old))
              (when-let* ((frag (org-pretty-math--fragment (point))))
                (org-pretty-math--show (point) (car frag) (cadr frag))))))))
    (dolist (ov (overlays-at (point)))
      (when (overlay-get ov 'org-pretty-math)
        (setq org-pretty-math--current (cons (overlay-start ov) (overlay-end ov)))
        (delete-overlay ov)))))

(defun org-pretty-math--change (beg end _old-length)
  (when (memq org-pretty-math-display '(pretty hybrid))
    (let ((from (save-excursion (goto-char beg) (line-beginning-position)))
          (to (save-excursion (goto-char end) (line-end-position))))
      (remove-overlays from to 'org-pretty-math t)
      (setq org-pretty-math--current nil)
      (jit-lock-refontify from to))))

(defun org-pretty-math--ignore-preview ()
  "Let org-fragtog handle only complex fragments in Hybrid.
Use point here because org-fragtog also checks the previous position."
  (and org-pretty-math-mode
       (or (not (eq org-pretty-math-display 'hybrid))
           (not org-pretty-math-auto-preview)
           (save-match-data
             (let ((item (org-element-context)))
               (pcase (org-element-type item)
                 ('latex-environment nil)
                 ('latex-fragment
                  (not (org-pretty-math--complex-p (org-element-property :value item))))
                 (_ t)))))))

(defun org-pretty-math--clear ()
  (setq org-pretty-math--current nil)
  (save-restriction
    (widen)
    (remove-overlays (point-min) (point-max) 'org-pretty-math t)))

(defun org-pretty-math--refresh ()
  (org-pretty-math--clear)
  (when (memq org-pretty-math-display '(pretty hybrid))
    (jit-lock-refontify)
    (org-pretty-math--fontify (point) (point))))

(defun org-pretty-math--reset-notation ()
  (when org-pretty-math-mode
    (clrhash org-pretty-math--cache)
    (org-pretty-math--refresh)))

(defun org-pretty-math--rules-changed (profile)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and org-pretty-math-mode
                 (or (null profile) (eq profile org-pretty-math-preamble-profile)))
        (org-pretty-math--reset-notation)))))

(add-hook 'org-pretty-math--rules-changed-hook #'org-pretty-math--rules-changed)

;;;###autoload
(defun org-pretty-math-set-display (mode)
  "Select MODE, either ‘source’, ‘pretty’ or ‘hybrid’, in this buffer."
  (interactive (list (intern (completing-read "Math: " '("source" "pretty" "hybrid") nil t))))
  (unless (memq mode '(pretty source hybrid)) (user-error "Unknown display %s" mode))
  (setq org-pretty-math-display mode)
  (if org-pretty-math-mode (org-pretty-math--refresh) (org-pretty-math-mode 1)))

(defun org-pretty-math--disable ()
  (remove-hook 'org-pretty-math--profile-changed-hook #'org-pretty-math--reset-notation t)
  (remove-hook 'post-command-hook #'org-pretty-math--move t)
  (remove-hook 'after-change-functions #'org-pretty-math--change t)
  (remove-hook 'change-major-mode-hook #'org-pretty-math--disable t)
  (remove-hook 'org-fragtog-ignore-predicates #'org-pretty-math--ignore-preview t)
  (jit-lock-unregister #'org-pretty-math--fontify)
  (org-pretty-math--clear)
  (setq org-pretty-math--cache nil))

;;;###autoload
(define-minor-mode org-pretty-math-mode
  "Display simple math while keeping the fragment at point editable."
  :lighter " ∑"
  (if (not org-pretty-math-mode)
      (org-pretty-math--disable)
    (unless (derived-mode-p 'org-mode)
      (setq org-pretty-math-mode nil)
      (user-error "This mode requires Org"))
    (setq org-pretty-math--cache (make-hash-table :test #'equal))
    (add-hook 'org-pretty-math--profile-changed-hook #'org-pretty-math--reset-notation nil t)
    (add-hook 'org-fragtog-ignore-predicates #'org-pretty-math--ignore-preview nil t)
    (add-hook 'post-command-hook #'org-pretty-math--move nil t)
    (add-hook 'after-change-functions #'org-pretty-math--change nil t)
    (add-hook 'change-major-mode-hook #'org-pretty-math--disable nil t)
    (jit-lock-register #'org-pretty-math--fontify)
    (org-pretty-math--refresh)))

(provide 'org-pretty-math)
;;; org-pretty-math.el ends here
