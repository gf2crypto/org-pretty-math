;;; org-pretty-math.el --- Read and edit math in Org -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "29.1") (org "9.6"))
;; Version: 0.1.0

;;; Commentary:
;; Enable org-pretty-math-mode in an Org buffer.  The formula at point
;; stays editable.  Toggle rendering with org-pretty-math-set-display.

;;; Code:
(require 'org)
(require 'org-element)
(require 'org-fold)
(require 'jit-lock)
(require 'org-pretty-math-render)
(require 'org-pretty-math-preamble)
(require 'org-pretty-math-hybrid)
(require 'org-pretty-math-auto)

(defvar org-fragtog-ignore-predicates)
(defvar org-pretty-math-mode)
(defvar-local org-pretty-math-display 'pretty)
(defvar-local org-pretty-math--cache nil)
(defvar-local org-pretty-math--current nil)
(defvar-local org-pretty-math--pending nil)
(defvar-local org-pretty-math--resume-timer nil)
(defvar-local org-pretty-math--scroll-timer nil)

(defcustom org-pretty-math-time-budget 0.008
  "Seconds per rendering pass, checked between fragments.  Nil is unlimited."
  :group 'org-pretty-math :type '(choice (const nil) number))
(defcustom org-pretty-math-skip-hidden t
  "Skip invisible fragments before asking Org to parse them."
  :group 'org-pretty-math :type 'boolean)
(defcustom org-pretty-math-center-display t
  "Center display equations rendered as text on their own lines."
  :group 'org-pretty-math :type 'boolean)

(defcustom org-pretty-math-auto-preview t
  "Allow Hybrid to run LaTeX when Pretty cannot display a formula.
Leave this off when editing untrusted documents."
  :group 'org-pretty-math :type 'boolean)

(defun org-pretty-math--parse-cached (body)
  ;; Record failed lookups too.  A newly defined macro can unblock them.
  (car (or (gethash body org-pretty-math--cache)
           (let ((org-pretty-math--record-names (list nil)))
             (when (>= (hash-table-count org-pretty-math--cache) 2048)
               (clrhash org-pretty-math--cache))
             (setcar org-pretty-math--record-names (org-pretty-math--parse body))
             (puthash body org-pretty-math--record-names org-pretty-math--cache)))))

(defun org-pretty-math--update-notation (old rules files-changed)
  "Invalidate only cached trees that depend on changed names."
  (let ((changes (make-hash-table :test #'equal)))
    (unless (or org-pretty-math-preamble-profile org-pretty-math--manual-default)
      (dolist (table (delq nil (list old rules)))
        (maphash (lambda (name _)
                   (unless (equal (and old (gethash name old)) (gethash name rules))
                     (puthash name t changes)))
                 table)))
    (when (> (hash-table-count changes) 0)
      (maphash (lambda (body entry)
                 (when (cl-some (lambda (name) (gethash name changes)) (cdr entry))
                   (remhash body org-pretty-math--cache)))
               org-pretty-math--cache))
    (when (or files-changed (> (hash-table-count changes) 0))
      (org-pretty-math--refresh))))

(defun org-pretty-math--wrapped-environment ()
  "Recognize a display split by Org into a paragraph, environment and paragraph."
  (save-excursion
    (when (and (looking-at (rx (group (or "\\[" "$$")) (* blank) "\n"))
               (string-blank-p (buffer-substring-no-properties (line-beginning-position) (point))))
      (let ((close (if (equal (match-string 1) "$$") "$$" "\\]")))
        (goto-char (match-end 0))
        (when (looking-at-p (rx (* blank) "\\begin{"))
          (let* ((item (org-element-context))
                 (value (org-element-property :value item)))
            (when (and (eq (org-element-type item) 'latex-environment)
                       (= (point) (org-element-property :post-affiliated item))
                       (<= (length value) 4096)
                       (string-match-p (rx string-start (* blank) "\\begin{"
                                           (or "aligned" "split" "gathered" "multlined"
                                               (regexp (regexp-opt org-pretty-math--grid-names))) "}")
                                       value))
              (forward-char (length value))
              (when (looking-at (rx (* blank) (literal close) (group (* blank)) eol))
                (list (match-beginning 1) (string-trim value))))))))))

(defun org-pretty-math--fragment (beg)
  "Return (END BODY) for a complete math fragment starting at BEG."
  (let* ((item (org-element-context))
         (value (org-element-property :value item)))
    (cond
     ((eq (org-element-type item) 'paragraph)
      (org-pretty-math--wrapped-environment))
     ((and (eq (org-element-type item) 'latex-environment)
           (= beg (org-element-property :post-affiliated item)))
      ;; Keep affiliated #+NAME and #+CAPTION outside either representation.
      (let* ((end (+ beg (length (string-trim-right value))))
             (case-fold-search nil)
             (math (and (<= (length value) 4100)
                        (string-match-p
                         (rx string-start (* blank) "\\begin{"
                             (or (seq (or "equation" "eqnarray" "align" "gather" "multline") (? "*"))
                                 "aligned" "split" "gathered" "multlined" "tabular"
                                 (regexp (regexp-opt org-pretty-math--grid-names))) "}")
                         value))))
        (if math
            (list end (substring-no-properties value 0 (- end beg)))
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
          (if (<= (length value) 4100)
              (list end (substring-no-properties value n (- n)))
            (org-pretty-math--preview-offer beg end)
            nil)))))))

(defun org-pretty-math--center-space (half)
  (propertize " " 'display (list 'space :align-to (list '- 'center (list half)))))

(defun org-pretty-math--layout-rows (ov lines center measure)
  "Align LINES in pixels, keeping OV a single editing target."
  (let* ((grid (get-text-property 0 'org-pretty-math-grid (car lines)))
         (cells (mapcar (lambda (line) (get-text-property 0 'org-pretty-math-cells line))
                        lines))
         (layout (cond
                  (grid (org-pretty-math--grid-layout
                         grid measure (funcall measure (propertize "0" 'face 'org-pretty-math-number-face))))
                  ((car cells)
                   (org-pretty-math--column-layout
                    cells measure (funcall measure (propertize "000" 'face 'org-pretty-math-number-face))))))
         (rows (cdr layout))
         (spacing 0)
         parts)
    ;; Emacs ignores replacing display specs inside a replacement string.
    ;; Keep all spacers in the before-string, including those on the last row.
    (dolist (line lines)
      (let ((row (if layout (pop rows) (list (cons 0 line)))))
        (when parts
          (push (if grid (propertize "\n" 'line-spacing spacing 'face 'default) "\n") parts)
          (setq spacing 0))
        (when center
          (let ((width (if layout (car layout) (funcall measure line))))
            (push (org-pretty-math--center-space (/ width 2)) parts)))
        (dolist (cell row)
          (when-let* ((pt (get-text-property 0 'org-pretty-math-row-space (cdr cell))))
            ;; Scale a TeX point interval with the surrounding font.
            (setq spacing (max spacing (/ pt 12.0))))
          (when (> (car cell) 0)
            (push (propertize " " 'display (list 'space :width (list (car cell)))) parts))
          (push (cdr cell) parts))))
    (overlay-put ov 'display (pop parts))
    (overlay-put ov 'before-string (apply #'concat (nreverse parts)))))

(defun org-pretty-math--center (ov)
  "Align OV relative to each window."
  (let ((faces face-remapping-alist)
        (center org-pretty-math-center-display))
    (with-temp-buffer
      (setq-local face-remapping-alist faces
                  display-line-numbers nil line-prefix nil wrap-prefix nil)
      ;; The grid reuses each run when converting cell offsets to spacers.
      ;; Cache by identity so equal text with different faces stays distinct.
      (let ((widths (when (overlay-get ov 'org-pretty-math-lines)
                      (make-hash-table :test #'eq))))
        (cl-flet ((measure (text)
                    (or (and widths (gethash text widths))
                        (progn
                          (erase-buffer)
                          (insert text)
                          (let ((width (car (buffer-text-pixel-size nil nil t))))
                            (when widths (puthash text width widths))
                            width)))))
          (if-let* ((lines (overlay-get ov 'org-pretty-math-lines)))
              (org-pretty-math--layout-rows ov lines center #'measure)
            (overlay-put ov 'before-string
                         (org-pretty-math--center-space
                          (/ (measure (overlay-get ov 'display)) 2)))))))))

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

(defun org-pretty-math--standalone-p (beg end)
  "Whether BEG to END is a display formula on its own lines."
  (save-excursion
    (goto-char beg)
    (skip-chars-backward " \t")
    (and (bolp) (looking-at-p (rx (* blank) (or "\\[" "$$" "\\begin{")))
         (progn (goto-char end) (looking-at-p "[ \t]*$")))))

(defun org-pretty-math--show (beg end body)
  (unless (or (invisible-p beg)
              (cl-some (lambda (ov) (overlay-get ov 'display))
                       (overlays-in beg end)))
    (if-let* ((tree (org-pretty-math--parse-cached body))
              (text (org-pretty-math--render
                     tree (display-graphic-p)
                     (and (eq (caar tree) 'grid-expression)
                          (not (org-pretty-math--standalone-p beg end)))))
              ((not (string-empty-p text))))
        (let ((ov (make-overlay beg end nil t nil)))
          (overlay-put ov 'org-pretty-math t)
          (overlay-put ov 'evaporate t)
          (overlay-put ov 'display text)
          (when (and (display-graphic-p) (org-pretty-math--standalone-p beg end))
            (when (memq (caar tree) '(rows grid-expression))
              (overlay-put ov 'org-pretty-math-lines (split-string text "\n")))
            (when (or org-pretty-math-center-display (overlay-get ov 'org-pretty-math-lines))
              (org-pretty-math--center ov))))
      (org-pretty-math--preview-offer beg end))))

(defun org-pretty-math--schedule ()
  (when (and org-pretty-math--pending (not org-pretty-math--resume-timer))
    (setq org-pretty-math--resume-timer
          (run-at-time 0.01 nil #'org-pretty-math--resume (current-buffer)))))

(defun org-pretty-math--queue-region (beg end)
  "Recheck math in BEG..END independently of the JIT fontified flag."
  (when (< beg end)
    ;; Repeated edits to the same line can arrive before the timer runs.
    (let ((next (car org-pretty-math--pending)))
      (unless (and next (<= (car next) beg) (<= end (cdr next)))
        (push (cons (copy-marker beg) (copy-marker end t))
              org-pretty-math--pending)))
    (org-pretty-math--schedule)))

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
              (let* ((item (save-excursion
                             (when (looking-at-p (rx (* blank) (or "\\]" "$$") (* blank) eol))
                               (forward-line -1))
                             (org-element-context)))
                     (beg (pcase (org-element-type item)
                            ('latex-environment (org-element-property :post-affiliated item))
                            ('latex-fragment (org-element-property :begin item)))))
                (when (and beg (<= (point-min) beg) (<= beg (point)))
                  (goto-char beg)
                  (when (and (eq (org-element-type item) 'latex-environment)
                             (not (bobp)))
                    (forward-line -1)
                    (unless (looking-at-p (rx (* blank) (or "\\[" "$$") (* blank) eol))
                      (goto-char beg)))))))
          ;; An ordinary JIT pass usually gets here first.  Retire the
          ;; covered request now and queue only the unfinished tail below.
          (when-let* ((next (car org-pretty-math--pending))
                      ((<= (point) (car next) (cdr next) end)))
            (pop org-pretty-math--pending))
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
                                              (<= (car org-pretty-math--current) beg)
                                              (< beg (cdr org-pretty-math--current))
                                              (<= (car org-pretty-math--current) cursor)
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
                (org-pretty-math--queue-region (point) end)
                (goto-char end))))))))
  nil)

(defun org-pretty-math--check-visible (buffer)
  "Catch missing overlays on lines JIT already marked fontified in BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq org-pretty-math--scroll-timer nil)
      (when (and org-pretty-math-mode (memq org-pretty-math-display '(pretty hybrid)))
        (dolist (win (get-buffer-window-list nil nil 'visible))
          ;; Read the final viewport after redisplay.  The normal matcher
          ;; skips existing overlays and respects point and the time budget.
          (when-let* ((limit (window-end win t))
                      (beg (max (point-min) (window-start win)))
                      (end (min (point-max) limit))
                      ((< beg end)))
            ;; Window end is exclusive and fontify extends to end of line.
            (org-pretty-math--fontify beg (1- end))))))))

(defun org-pretty-math--scroll (&rest _)
  "Coalesce scroll events without parsing during redisplay."
  (when (and (memq org-pretty-math-display '(pretty hybrid))
             (not org-pretty-math--scroll-timer))
    (setq org-pretty-math--scroll-timer
          (run-with-idle-timer 0.1 nil #'org-pretty-math--check-visible (current-buffer)))))

(defun org-pretty-math--unfold-block (beg end hide &optional spec)
  "Invalidate skipped math in an Org block revealed between BEG and END.
HIDE and SPEC are the visibility flag and folding spec used by Org."
  ;; TAB on a block bypasses org-cycle-hook.  Org refreshes the boundary
  ;; newlines, but the body can still be marked fontified from a hidden pass.
  (when-let* (((and (not hide) spec (bound-and-true-p org-pretty-math-mode)
                    (memq org-pretty-math-display '(pretty hybrid))))
              (block (org-fold-core-get-folding-spec-from-alias 'block))
              ((eq block (org-fold-core-get-folding-spec-from-alias spec))))
    ;; Before Org removes the folds we can limit even a buffer-wide
    ;; "show all" to the blocks that were actually hidden.
    (pcase-dolist (`(,start ,stop ,_) (org-fold-get-regions :specs block :from beg :to end))
      (jit-lock-refontify (max beg start) (min end stop)))))

(advice-add 'org-fold-core-region :before #'org-pretty-math--unfold-block)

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
          (to (save-excursion (goto-char end) (line-end-position)))
          removed)
      ;; Removing only the intersecting part can split a display overlay
      ;; when a delimiter occupies a separate line.
      (dolist (ov (overlays-in from to))
        (when (overlay-get ov 'org-pretty-math)
          (setq removed t
                from (min from (overlay-start ov))
                to (max to (overlay-end ov)))
          (delete-overlay ov)))
      (let ((old org-pretty-math--current))
        (setq org-pretty-math--current
              (when (and old (< (car old) beg)
                         (< (+ beg old-length) (cdr old)))
                (cons (car old) (+ (cdr old) (- end beg old-length))))))
      (jit-lock-refontify from to)
      ;; A delayed jit-lock-force-redisplay can mark the line fontified
      ;; without running our matcher.  Keep the invalidated range until
      ;; math has had a chance to run, even if ordinary font lock skips it.
      (when removed (org-pretty-math--queue-region from to)))))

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

(defun org-pretty-math--emphasis (limit)
  "Let Org style emphasis up to LIMIT, skipping markers inside math.
For example, the equals signs in two occurrences of x'=\\alpha can otherwise
turn the intervening prose into verbatim text before Org fontifies LaTeX."
  (let ((opener (format "\\([%s]\\|^\\)\\([~=*/_+]\\)"
                        (car org-emphasis-regexp-components))))
    (catch 'found
      (while (re-search-forward opener limit t)
        (let ((start (match-beginning 0)) (marker (match-beginning 2)) (end (point)))
          (goto-char start)
          ;; Ask the parser only for plausible pairs.  Overlays may not
          ;; exist yet, or may have been removed for editing at point.
          (when (and (looking-at (if (memq (char-after marker) '(?= ?~))
                                     org-verbatim-re org-emph-re))
                     (not (save-excursion
                            (goto-char marker)
                            (memq (org-element-type (org-element-context))
                                  '(latex-fragment latex-environment))))
                     (org-do-emphasis-faces end))
            (throw 'found t))
          (goto-char end))))))

(defun org-pretty-math--font-lock (fontify &rest args)
  "Run FONTIFY with ARGS and guard Org's emphasis matcher in this buffer."
  ;; Preserve keyword order and pick up changes by org-modern.  Do not
  ;; mutate Org's shared rules or the cached list used outside this pass.
  (let ((font-lock-keywords
         (mapcar (lambda (rule)
                   (if (eq (car-safe rule) 'org-do-emphasis-faces)
                       (cons #'org-pretty-math--emphasis (cdr rule))
                     rule))
                 font-lock-keywords)))
    (apply fontify args)))

(defun org-pretty-math--clear (&optional keep-previews)
  (unless keep-previews (org-pretty-math--preview-clear))
  (when org-pretty-math--scroll-timer (cancel-timer org-pretty-math--scroll-timer))
  (setq org-pretty-math--scroll-timer nil)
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
   (list (pcase (completing-read "Fractions: "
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
                 (or (null profile) (eq profile org-pretty-math-preamble-profile)
                     (and org-pretty-math--notation-active (not org-pretty-math-preamble-profile))))
        (when org-pretty-math--notation-active (org-pretty-math--queue-preamble))
        (org-pretty-math--reset-notation)))))

(add-hook 'org-pretty-math--rules-changed-hook #'org-pretty-math--rules-changed)

;;;###autoload
(defun org-pretty-math-set-display (mode)
  "Select MODE, either ‘source’, ‘pretty’ or ‘hybrid’, in this buffer.
Pretty and Hybrid render the same formulas as text.  For the rest,
Pretty keeps the source and Hybrid can request a LaTeX preview."
  (interactive (list (intern (completing-read "Math: " '("source" "pretty" "hybrid") nil t))))
  (unless (memq mode '(pretty source hybrid)) (user-error "Unknown display %s" mode))
  (setq org-pretty-math-display mode)
  (if org-pretty-math-mode (org-pretty-math--refresh) (org-pretty-math-mode 1)))

(defun org-pretty-math--disable ()
  (remove-function (local 'font-lock-fontify-region-function) #'org-pretty-math--font-lock)
  (font-lock-flush)
  (org-pretty-math--auto-stop)
  (remove-hook 'org-pretty-math--notation-updated-hook #'org-pretty-math--update-notation t)
  (remove-hook 'text-scale-mode-hook #'org-pretty-math--recenter t)
  (remove-hook 'window-scroll-functions #'org-pretty-math--preview-schedule t)
  (remove-hook 'window-scroll-functions #'org-pretty-math--scroll t)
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
    (add-function :around (local 'font-lock-fontify-region-function)
                  #'org-pretty-math--font-lock)
    (add-hook 'text-scale-mode-hook #'org-pretty-math--recenter nil t)
    (add-hook 'window-scroll-functions #'org-pretty-math--preview-schedule nil t)
    (add-hook 'window-scroll-functions #'org-pretty-math--scroll nil t)
    (add-hook 'before-change-functions #'org-pretty-math--preview-invalidate nil t)
    (add-hook 'after-change-functions #'org-pretty-math--preview-invalidate nil t)
    (add-hook 'org-cycle-hook #'org-pretty-math--cycle nil t)
    (add-hook 'org-pretty-math--profile-changed-hook #'org-pretty-math--reset-notation nil t)
    (add-hook 'org-fragtog-ignore-predicates #'org-pretty-math--ignore-preview nil t)
    (add-hook 'post-command-hook #'org-pretty-math--move nil t)
    (add-hook 'after-change-functions #'org-pretty-math--change nil t)
    (add-hook 'change-major-mode-hook #'org-pretty-math--disable nil t)
    (jit-lock-register #'org-pretty-math--fontify)
    (org-pretty-math--auto-start)
    (add-hook 'org-pretty-math--notation-updated-hook #'org-pretty-math--update-notation nil t)
    (org-pretty-math--refresh)))

(provide 'org-pretty-math)
;;; org-pretty-math.el ends here
