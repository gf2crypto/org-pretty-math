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
(defvar-local org-pretty-math--preview-candidates nil)
(defvar-local org-pretty-math--image-timer nil)
(defvar-local org-pretty-math--images nil)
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
  "Allow active org-fragtog to preview complex formulas in Hybrid.
Leave this off when editing untrusted documents."
  :group 'org-pretty-math :type 'boolean)

(defcustom org-pretty-math-complex-regexp
  (rx (or "\n" (seq "\\" (or "begin" "frac" "tfrac" "dfrac" "sfrac"
                             "substack" "underbrace" "xrightarrow" "limits") word-end)))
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
    (when (and org-pretty-math--preview-profile value
               (or (and (eq (org-element-type item) 'latex-environment)
                        (= beg (org-element-property :post-affiliated item)))
                   (and (eq (org-element-type item) 'latex-fragment)
                        (= beg (org-element-property :begin item))
                        (org-pretty-math--complex-p value))))
      ;; Keep affiliated #+NAME and #+CAPTION keywords outside the image.
      (org-pretty-math--preview-offer beg (+ beg (length (string-trim-right value)))))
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
  (save-restriction
    (widen)
    (dolist (ov (overlays-in (point-min) (point-max)))
      (when (and (overlay-get ov 'org-pretty-math) (overlay-get ov 'before-string))
        (org-pretty-math--center ov)))))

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
        (overlay-put ov 'display text)
        (when (and org-pretty-math-center-display (display-graphic-p)
                   (save-excursion
                     (goto-char beg)
                     (and (bolp) (looking-at-p (rx (or "\\[" "$$")))
                          (progn (goto-char end) (looking-at-p "[ \t]*$")))))
          (org-pretty-math--center ov))))))

(defun org-pretty-math--schedule ()
  (when (and org-pretty-math--pending (not org-pretty-math--resume-timer))
    (setq org-pretty-math--resume-timer
          (run-at-time 0.05 nil #'org-pretty-math--resume (current-buffer)))))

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
          (unless continuing (beginning-of-line))
          (while (re-search-forward
                  (if (and (eq org-pretty-math-display 'hybrid) org-pretty-math--preview-profile)
                      (rx (or "\\(" "\\[" "$" (seq bol (* blank) "\\begin{")))
                    (rx (or "\\(" "\\[" "$")))
                  end t)
            (let* ((beg (match-beginning 0))
                   (resume (point))
                   ;; A revealed fragment has no overlay to update.  Recheck
                   ;; its Org context on exit, not for each letter typed.
                   (fragment (unless (or (and org-pretty-math-skip-hidden (invisible-p beg))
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

(defun org-pretty-math--cycle (&rest _)
  (when org-pretty-math-skip-hidden
    (dolist (window (get-buffer-window-list nil nil 'visible))
      (jit-lock-refontify (window-start window) (window-end window t)))))

(defun org-pretty-math--move ()
  "Reveal the fragment at point and restore the one just left."
  (when (and (eq org-pretty-math-display 'hybrid) org-pretty-math--preview-profile)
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
      (remove-overlays from to 'org-pretty-math t)
      (let ((old org-pretty-math--current))
        (setq org-pretty-math--current
              (when (and old (< (car old) beg)
                         (< (+ beg old-length) (cdr old))
                         (<= from (car old)) (<= (cdr old) (+ to old-length (- beg end))))
                (cons (car old) (+ (cdr old) (- end beg old-length))))))
      (jit-lock-refontify from to))))

(defun org-pretty-math--image-at (pos)
  (cl-find-if (lambda (ov) (eq (overlay-get ov 'org-overlay-type) 'org-latex-overlay))
              (overlays-at pos)))

(defun org-pretty-math--image-colors ()
  (list (face-foreground 'default nil t) (face-background 'default nil t)
        (face-foreground 'org-latex-and-related nil t)))

(defun org-pretty-math--record-images ()
  ;; Only record images just supplied by org-fragtog, never pre-existing ones.
  (dolist (pos org-pretty-math--preview-candidates)
    (when-let* (((<= (point-min) pos (point-max)))
                (ov (org-pretty-math--image-at pos)))
      (puthash ov (org-pretty-math--image-colors) org-pretty-math--images)))
  (setq org-pretty-math--preview-candidates nil))

(defun org-pretty-math--queue-images (&rest _)
  (when (and org-pretty-math-mode (eq org-pretty-math-display 'hybrid)
             org-pretty-math-auto-preview (bound-and-true-p org-fragtog-mode)
             org-pretty-math--images (> (hash-table-count org-pretty-math--images) 0)
             (not org-pretty-math--image-timer))
    (setq org-pretty-math--image-timer
          (run-with-idle-timer 0.3 nil #'org-pretty-math--update-image (current-buffer)))))

(defun org-pretty-math--update-image (buffer)
  "Refresh at most one visible, outdated Hybrid image in BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq org-pretty-math--image-timer nil)
      (when (and org-pretty-math-mode (eq org-pretty-math-display 'hybrid)
                 org-pretty-math-auto-preview (bound-and-true-p org-fragtog-mode))
        (catch 'done
          (dolist (window (get-buffer-window-list nil nil 'visible))
            (with-selected-window window
              (let ((colors (org-pretty-math--image-colors)))
                (dolist (ov (overlays-in (window-start) (window-end nil t)))
                  (when-let* ((previous (gethash ov org-pretty-math--images))
                              ((not (equal previous colors)))
                              (pos (overlay-start ov))
                              ((not (or (invisible-p pos)
                                        (and (<= pos (point)) (< (point) (overlay-end ov)))))))
                    (remhash ov org-pretty-math--images)
                    (save-excursion
                      (goto-char pos)
                      (let ((mark-active nil))
                        (when (memq (org-element-type (org-element-context))
                                    '(latex-fragment latex-environment))
                          (delete-overlay ov)
                          (org-latex-preview)
                          (when-let* ((new (org-pretty-math--image-at pos)))
                            (puthash new colors org-pretty-math--images)))))
                    (org-pretty-math--queue-images)
                    (throw 'done t)))))))))))

(defun org-pretty-math--theme-updated (&rest _)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when org-pretty-math-mode
        (org-pretty-math--queue-images)
        (when (and org-pretty-math--preview-profile (eq org-pretty-math-display 'hybrid))
          (org-pretty-math--preview-clear)
          (jit-lock-refontify))))))

(add-hook 'enable-theme-functions #'org-pretty-math--theme-updated)
(add-hook 'disable-theme-functions #'org-pretty-math--theme-updated)

(defun org-pretty-math--ignore-preview ()
  "Let org-fragtog handle only complex fragments in Hybrid.
Use point here because org-fragtog also checks the previous position."
  (and org-pretty-math-mode
       (or (not (eq org-pretty-math-display 'hybrid))
           (not org-pretty-math-auto-preview)
           org-pretty-math--preview-profile
           (save-match-data
             (let* ((item (org-element-context))
                    (complex (pcase (org-element-type item)
                               ('latex-environment t)
                               ('latex-fragment
                                (org-pretty-math--complex-p
                                 (org-element-property :value item))))))
               (when complex
                 (let ((pos (org-element-property :begin item)))
                   (unless (org-pretty-math--image-at pos)
                     (cl-pushnew pos org-pretty-math--preview-candidates))))
               (not complex))))))

(defun org-pretty-math--clear ()
  (when org-pretty-math--preview-profile (org-pretty-math--preview-clear))
  (when org-pretty-math--resume-timer (cancel-timer org-pretty-math--resume-timer))
  (setq org-pretty-math--pending nil org-pretty-math--resume-timer nil)
  (setq org-pretty-math--current nil)
  (save-restriction
    (widen)
    (remove-overlays (point-min) (point-max) 'org-pretty-math t)))

(defun org-pretty-math--refresh ()
  (org-pretty-math--clear)
  (setq org-pretty-math--preview-profile (org-pretty-math--trusted-profile))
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
  (remove-hook 'text-scale-mode-hook #'org-pretty-math--recenter t)
  (remove-hook 'window-scroll-functions #'org-pretty-math--preview-schedule t)
  (remove-hook 'org-cycle-hook #'org-pretty-math--cycle t)
  (when org-pretty-math--image-timer (cancel-timer org-pretty-math--image-timer))
  (setq org-pretty-math--image-timer nil org-pretty-math--images nil
        org-pretty-math--preview-candidates nil)
  (remove-hook 'window-scroll-functions #'org-pretty-math--queue-images t)
  (remove-hook 'post-command-hook #'org-pretty-math--record-images t)
  (remove-hook 'org-pretty-math--profile-changed-hook #'org-pretty-math--reset-notation t)
  (remove-hook 'post-command-hook #'org-pretty-math--move t)
  (remove-hook 'after-change-functions #'org-pretty-math--change t)
  (remove-hook 'change-major-mode-hook #'org-pretty-math--disable t)
  (remove-hook 'org-fragtog-ignore-predicates #'org-pretty-math--ignore-preview t)
  (jit-lock-unregister #'org-pretty-math--fontify)
  (org-pretty-math--clear)
  (setq org-pretty-math--cache nil org-pretty-math--preview-profile nil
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
    (unless org-pretty-math--images
      (setq org-pretty-math--images (make-hash-table :test #'eq :weakness 'key)))
    (add-hook 'window-scroll-functions #'org-pretty-math--queue-images nil t)
    (add-hook 'org-cycle-hook #'org-pretty-math--cycle nil t)
    (add-hook 'post-command-hook #'org-pretty-math--record-images 90 t)
    (add-hook 'org-pretty-math--profile-changed-hook #'org-pretty-math--reset-notation nil t)
    (add-hook 'org-fragtog-ignore-predicates #'org-pretty-math--ignore-preview nil t)
    (add-hook 'post-command-hook #'org-pretty-math--move nil t)
    (add-hook 'after-change-functions #'org-pretty-math--change nil t)
    (add-hook 'change-major-mode-hook #'org-pretty-math--disable nil t)
    (jit-lock-register #'org-pretty-math--fontify)
    (org-pretty-math--refresh)))

(provide 'org-pretty-math)
;;; org-pretty-math.el ends here
