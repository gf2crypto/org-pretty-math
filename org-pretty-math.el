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
(require 'org-pretty-math-hybrid)

(defvar org-fragtog-ignore-predicates)
(defvar org-pretty-math-mode)
(defvar-local org-pretty-math-display 'pretty)
(defvar-local org-pretty-math--cache nil)
(defvar-local org-pretty-math--current nil)
(defvar-local org-pretty-math--pending nil)
(defvar-local org-pretty-math--resume-timer nil)

(defcustom org-pretty-math-time-budget 0.008
  "Seconds per rendering pass, checked between fragments.  Nil is unlimited."
  :group 'org-pretty-math :type '(choice (const nil) number))
(defcustom org-pretty-math-skip-hidden t
  "Skip invisible fragments before asking Org to parse them."
  :group 'org-pretty-math :type 'boolean)
(defcustom org-pretty-math-center-display t
  "Center single-line display equations rendered as text on their own line."
  :group 'org-pretty-math :type 'boolean)

(defcustom org-pretty-math-auto-preview t
  "Allow Hybrid to run LaTeX for complex or unsupported formulas.
Leave this off when editing untrusted documents."
  :group 'org-pretty-math :type 'boolean)

(defcustom org-pretty-math-complex-regexp
  (rx (or "\n" (seq "\\" (or "begin" "sfrac"
                             "binom" "tbinom" "dbinom" "substack" "underbrace" "xrightarrow") word-end)))
  "Pattern identifying fragments to leave to Org in Hybrid.
For equation and equation*, match the body without the outer environment."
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

(defun org-pretty-math--normalize-display (value)
  "Allow display delimiters on separate lines around a one-line body."
  (if (and (or (string-prefix-p "\\[" value) (string-prefix-p "$$" value))
           (string-match-p "\n" value))
      (concat (substring value 0 2)
              (string-trim (substring value 2 -2) "[ \t]*\n" "\n[ \t]*")
              (substring value -2))
    value))

(defun org-pretty-math--fragment (beg)
  "Return (END BODY) for a complete one-line formula starting at BEG."
  (let* ((item (org-element-context))
         (value (org-element-property :value item)))
    (cond
     ((and (eq (org-element-type item) 'latex-environment)
           (= beg (org-element-property :post-affiliated item)))
      ;; Keep affiliated #+NAME and #+CAPTION outside either representation.
      (let* ((end (+ beg (length (string-trim-right value))))
             (case-fold-search nil)
             (body (and (<= (length value) 4100)
                        (string-match
                         (rx string-start (* blank) "\\begin{" (group "equation" (? "*")) "}"
                             (group (* anything)) "\\end{" (backref 1) "}" (* space) string-end)
                         value)
                        (string-trim (match-string-no-properties 2 value)))))
        (if (and body (not (string-empty-p body)) (not (string-search "\n" body))
                 (not (org-pretty-math--complex-p body)))
            (list end body)
          (org-pretty-math--preview-offer beg end)
          nil)))
     ((and (eq (org-element-type item) 'latex-fragment)
           (= beg (org-element-property :begin item))
           value (string-match-p (rx string-start (or "\\(" "\\[" "$")) value))
      (let ((end (- (org-element-property :end item)
                    (org-element-property :post-blank item)))
            (n (if (and (string-prefix-p "$" value)
                        (not (string-prefix-p "$$" value))) 1 2)))
        (when (and (= (- end beg) (length value)) (> (length value) (* 2 n)))
          (let ((line (and (<= (length value) 4100) (org-pretty-math--normalize-display value))))
            (if (and line (not (string-match-p "\n" line))
                     (not (org-pretty-math--complex-p line)))
                (list end (substring-no-properties line n (- n)))
              (org-pretty-math--preview-offer beg end)
              nil))))))))

(defun org-pretty-math--center (ov)
  "Align OV relative to each window, without padding its display string."
  ;; `string-pixel-width' uses a buffer without the active profile's fonts.
  (let* ((faces face-remapping-alist)
         (half (with-temp-buffer
                 (setq-local face-remapping-alist faces
                             display-line-numbers nil line-prefix nil wrap-prefix nil)
                 (insert (overlay-get ov 'display))
                 (/ (car (buffer-text-pixel-size nil nil t)) 2))))
    (overlay-put ov 'before-string
                 (propertize " " 'display (list 'space :align-to
                                                 (list '- 'center (list half)))))))

(defun org-pretty-math--recenter ()
  "Refresh text alignment and image sizes after a buffer zoom."
  (when-let* ((win (get-buffer-window nil t))
              ((eq org-pretty-math-display 'hybrid)))
    (org-pretty-math--preview-resize win))
  (save-restriction
    (widen)
    (dolist (ov (overlays-in (point-min) (point-max)))
      (when (and (overlay-get ov 'org-pretty-math) (overlay-get ov 'before-string))
        (org-pretty-math--center ov)))))

(defun org-pretty-math--show (beg end body)
  (unless (or (invisible-p beg)
              (cl-some (lambda (ov) (overlay-get ov 'display))
                       (overlays-in beg end)))
    (if-let* ((tree (org-pretty-math--parse-cached body))
              (text (org-pretty-math--render tree (display-graphic-p)))
              ((not (string-empty-p text))))
        (let ((ov (make-overlay beg end nil t nil)))
          (overlay-put ov 'org-pretty-math t)
          (overlay-put ov 'evaporate t)
          (overlay-put ov 'display text)
          (when (and org-pretty-math-center-display (display-graphic-p)
                     (save-excursion
                       (goto-char beg)
                       (and (bolp) (looking-at-p (rx (or "\\[" "$$" (seq (* blank) "\\begin{equation"))))
                            (progn (goto-char end) (looking-at-p "[ \t]*$")))))
            (org-pretty-math--center ov)))
      (org-pretty-math--preview-offer beg end))))

(defun org-pretty-math--schedule ()
  (when (and org-pretty-math--pending (not org-pretty-math--resume-timer))
    (setq org-pretty-math--resume-timer
          (run-at-time 0.01 nil #'org-pretty-math--resume (current-buffer)))))

(defun org-pretty-math--resume (buffer)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq org-pretty-math--resume-timer nil)
      (when (and org-pretty-math-mode org-pretty-math--pending (not (input-pending-p)))
        (let* ((range (pop org-pretty-math--pending))
               (beg (max (point-min) (car range)))
               (end (min (point-max) (cdr range))))
          (when (< beg end)
            (if (or noninteractive
                    (cl-some (lambda (w) (and (< beg (window-end w t))
                                               (< (window-start w) end)))
                             (get-buffer-window-list nil nil 'visible)))
                (org-pretty-math--fontify beg end t)
              (jit-lock-refontify beg end)))))
      (org-pretty-math--schedule))))

(defun org-pretty-math--fontify (start end &optional continuing)
  "Process lines from START to END, or resume at START if CONTINUING."
  (when (and org-pretty-math-mode (memq org-pretty-math-display '(pretty hybrid)))
    (let ((cursor (point))
          (deadline (and org-pretty-math-time-budget
                         (+ (float-time) org-pretty-math-time-budget))))
      (save-match-data
        (save-excursion
          (goto-char end)
          (setq end (line-end-position))
          (goto-char start)
          (unless continuing
            (beginning-of-line)
            ;; A JIT chunk or a newly exposed window can start in a formula
            ;; whose opening delimiter is on the preceding line.
            (unless (or (bobp) (and org-pretty-math-skip-hidden (invisible-p (point))))
              (let* ((item (org-element-context))
                     (beg (pcase (org-element-type item)
                            ('latex-environment (org-element-property :post-affiliated item))
                            ('latex-fragment (org-element-property :begin item)))))
                (when (and beg (<= (point-min) beg) (< beg (point)))
                  (goto-char beg)))))
          ;; A complete formula may also extend past the requested end.
          (while (and (< (point) end)
                      (re-search-forward (rx (or "\\(" "\\[" "$" (seq bol (* blank) "\\begin{")))
                                         end t))
            (let* ((beg (match-beginning 0))
                   (resume (point))
                   ;; A revealed fragment has no overlay to update.  Recheck
                   ;; its Org context on exit, not for each letter typed.
                   (fragment (unless (or (get-char-property beg 'org-pretty-math)
                                         (get-char-property beg 'org-pretty-math-hybrid)
                                         (and org-pretty-math-skip-hidden (invisible-p beg))
                                         (and org-pretty-math--current
                                              (= beg (car org-pretty-math--current))
                                              (<= beg cursor)
                                              (< cursor (cdr org-pretty-math--current))))
                               (save-excursion
                                 (goto-char beg)
                                 (org-pretty-math--fragment beg)))))
              (if (not fragment)
                  (goto-char resume)
                (pcase-let ((`(,finish ,body) fragment))
                  (if (and (<= beg cursor) (< cursor finish))
                      (setq org-pretty-math--current (cons beg finish))
                    (org-pretty-math--show beg finish body))
                  (goto-char finish)))
              (when (and deadline (< (point) end) (> (float-time) deadline))
                (push (cons (copy-marker (point)) (copy-marker end t))
                      org-pretty-math--pending)
                (org-pretty-math--schedule)
                (goto-char end))))))))
  nil)

(defun org-pretty-math--cycle (&optional state)
  (when org-pretty-math-skip-hidden
    ;; JIT can mark hidden text fontified without rendering it.  Invalidate
    ;; the whole newly opened region, including lines below the window.
    (cond
     ((eq state 'all) (jit-lock-refontify))
     ((and (memq state '(children subtree)) (org-at-heading-p))
      (jit-lock-refontify (line-beginning-position)
                          (save-excursion (org-end-of-subtree t t))))
     (t (dolist (window (get-buffer-window-list nil nil 'visible))
          (jit-lock-refontify (window-start window) (window-end window t)))))))

(defun org-pretty-math--move ()
  "Reveal the fragment at point and restore the one just left."
  (when (eq org-pretty-math-display 'hybrid)
    (org-pretty-math--preview-move))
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

(defun org-pretty-math--change (beg end old-length)
  (when (memq org-pretty-math-display '(pretty hybrid))
    (let ((from (save-excursion (goto-char beg) (line-beginning-position)))
          (to (save-excursion (goto-char end) (line-end-position))))
      ;; Removing only the intersecting part can split a display overlay
      ;; when a delimiter occupies a separate line.
      (dolist (ov (overlays-in from to))
        (when (overlay-get ov 'org-pretty-math)
          (setq from (min from (overlay-start ov))
                to (max to (overlay-end ov)))
          (delete-overlay ov)))
      (let ((old org-pretty-math--current))
        (setq org-pretty-math--current
              (when (and old (< (car old) beg)
                         (< (+ beg old-length) (cdr old)))
                (cons (car old) (+ (cdr old) (- end beg old-length))))))
      (jit-lock-refontify from to))))

(defun org-pretty-math--theme-updated (&rest _)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and org-pretty-math-mode (eq org-pretty-math-display 'hybrid))
        (org-pretty-math--preview-clear)
        (jit-lock-refontify)))))

(add-hook 'enable-theme-functions #'org-pretty-math--theme-updated)
(add-hook 'disable-theme-functions #'org-pretty-math--theme-updated)

(defun org-pretty-math--ignore-preview ()
  "Avoid a second, synchronous org-fragtog job with a different header."
  org-pretty-math-mode)

(defun org-pretty-math--clear (&optional keep-previews)
  (unless keep-previews (org-pretty-math--preview-clear))
  (when org-pretty-math--resume-timer (cancel-timer org-pretty-math--resume-timer))
  (setq org-pretty-math--pending nil org-pretty-math--resume-timer nil)
  (setq org-pretty-math--current nil)
  (save-restriction
    (widen)
    (remove-overlays (point-min) (point-max) 'org-pretty-math t)))

(defun org-pretty-math--refresh (&optional keep-previews)
  "Refresh visible math first.  KEEP-PREVIEWS retains compatible SVG jobs."
  (org-pretty-math--clear keep-previews)
  (when (memq org-pretty-math-display '(pretty hybrid))
    (jit-lock-refontify)
    ;; Resolve an actual glyph before char-displayable-p looks up fallback
    ;; fonts.  On macOS querying the font name alone can leave faces unrealized.
    (when (and (not noninteractive) (display-graphic-p)) (face-font 'default nil ?0))
    ;; Redisplay may reuse fontified text.  Do not depend on a new JIT
    ;; request for each line after tearing down the display overlays.
    (let ((windows (get-buffer-window-list nil nil 'visible)))
      (if (not windows)
          (org-pretty-math--fontify (point) (point))
        (dolist (win windows)
          (let* ((start (min (point-max) (max (point-min) (window-start win))))
                 ;; A window not yet displayed can report the buffer end.
                 (end (min (or (window-end win) (point-max))
                           (save-excursion
                             (goto-char start)
                             (forward-line (window-body-height win))
                             (point)))))
            (when (< start end)
              (org-pretty-math--fontify start end))
            (when (and keep-previews (memq #'org-pretty-math--preview-resize
                                          window-size-change-functions))
              (org-pretty-math--preview-resize win))))))))

(defun org-pretty-math--reset-notation ()
  (when org-pretty-math-mode
    (clrhash org-pretty-math--cache)
    (org-pretty-math--refresh)))

;;;###autoload
(defun org-pretty-math-set-fraction-style (style)
  "Set STYLE locally.  Use `default' to follow the global setting.
Nil selects source in Pretty and LaTeX in Hybrid."
  (interactive
   (list (pcase (completing-read "Simple fractions: "
                                 '("compact" "linear" "latex" "default") nil t nil nil "default")
           ("compact" 'compact) ("linear" 'linear) ("default" 'default) ("latex" nil))))
  (pcase style
    ('default (kill-local-variable 'org-pretty-math-fraction-style))
    ((or 'compact 'linear 'nil) (setq-local org-pretty-math-fraction-style style))
    (_ (user-error "Unknown fraction style")))
  (when org-pretty-math-mode (org-pretty-math--refresh)))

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
  (remove-hook 'text-scale-mode-hook #'org-pretty-math--recenter t)
  (remove-hook 'window-scroll-functions #'org-pretty-math--preview-schedule t)
  (remove-hook 'org-cycle-hook #'org-pretty-math--cycle t)
  (remove-hook 'before-change-functions #'org-pretty-math--preview-invalidate t)
  (remove-hook 'after-change-functions #'org-pretty-math--preview-invalidate t)
  (remove-hook 'org-pretty-math--profile-changed-hook #'org-pretty-math--reset-notation t)
  (remove-hook 'post-command-hook #'org-pretty-math--move t)
  (remove-hook 'after-change-functions #'org-pretty-math--change t)
  (remove-hook 'change-major-mode-hook #'org-pretty-math--disable t)
  (remove-hook 'org-fragtog-ignore-predicates #'org-pretty-math--ignore-preview t)
  (jit-lock-unregister #'org-pretty-math--fontify)
  (org-pretty-math--clear)
  (setq org-pretty-math--cache nil
        org-pretty-math--preview-cache nil))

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
    (setq org-pretty-math--preview-cache (make-hash-table :test #'equal))
    (add-hook 'text-scale-mode-hook #'org-pretty-math--recenter nil t)
    (add-hook 'window-scroll-functions #'org-pretty-math--preview-schedule nil t)
    (add-hook 'before-change-functions #'org-pretty-math--preview-invalidate nil t)
    (add-hook 'after-change-functions #'org-pretty-math--preview-invalidate nil t)
    (add-hook 'org-cycle-hook #'org-pretty-math--cycle nil t)
    (add-hook 'org-pretty-math--profile-changed-hook #'org-pretty-math--reset-notation nil t)
    (add-hook 'org-fragtog-ignore-predicates #'org-pretty-math--ignore-preview nil t)
    (add-hook 'post-command-hook #'org-pretty-math--move nil t)
    (add-hook 'after-change-functions #'org-pretty-math--change nil t)
    (add-hook 'change-major-mode-hook #'org-pretty-math--disable nil t)
    (jit-lock-register #'org-pretty-math--fontify)
    (org-pretty-math--refresh)))

(provide 'org-pretty-math)
;;; org-pretty-math.el ends here
