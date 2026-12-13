;;; org-pretty-math-hybrid.el --- Visible previews for trusted Org files -*- lexical-binding: t; -*-

;;; Commentary:
;; A profile is an explicit grant to typeset snippets from one local file.
;; Run stable Org's converter in a separate Emacs, one job per buffer.
;; Only verified SVGs persist in Org's preview directory.

;;; Code:
(require 'cl-lib)
(require 'org)
(require 'org-element)
(require 'subr-x)

(defvar org-pretty-math-mode)
(defvar org-pretty-math-display)
(defvar org-pretty-math-auto-preview)
(defcustom org-pretty-math-disk-cache t
  "Reuse and save trusted Hybrid SVGs in `org-preview-latex-image-directory'.
When nil, only cache background previews in the current buffer."
  :group 'org-pretty-math :type 'boolean)

(defvar org-pretty-math-trusted-previews nil
  "Alist of trusted local file names and preview settings.
Each entry has the form (FILE :header STRING :figures DIR :tikz STRING).
DIR, relative to FILE, and the extra TikZ preamble are optional.
Optional :org-cache-p is a predicate on unchanged source that explicitly
allows reusing Org's own SVG despite differences in the preview preamble.
Only set this in your own Lisp configuration.  TeX is executable code.")

(defvar-local org-pretty-math--preview-profile nil)
(defvar-local org-pretty-math--preview-cache nil)
(defvar-local org-pretty-math--preview-process nil)
(defvar-local org-pretty-math--preview-timer nil)
(defvar-local org-pretty-math--preview-editing nil)
(defconst org-pretty-math--worker-file (or load-file-name buffer-file-name))

(defun org-pretty-math--trusted-profile ()
  (when (and buffer-file-name (not (file-remote-p buffer-file-name))
             (not (file-symlink-p buffer-file-name)))
    (cdr (assoc (expand-file-name buffer-file-name)
                org-pretty-math-trusted-previews))))

(defun org-pretty-math--preview-active-p ()
  (and org-pretty-math-mode (eq org-pretty-math-display 'hybrid)
       org-pretty-math-auto-preview org-pretty-math--preview-profile
       (not (bound-and-true-p untrusted-content))
       (display-graphic-p) (image-type-available-p 'svg)))

(defun org-pretty-math--preview-request (value profile)
  "Prepare a trusted VALUE with the fixed header in PROFILE.
Resolve a single local TikZ input only inside the configured directory."
  (let ((header (plist-get profile :header))
        (dir (plist-get profile :figures))
        (case-fold-search nil))
    (cond
     ((not (and (stringp header) (not (string-empty-p header)))) nil)
     ((and dir (string-match
                (rx string-start (* space) "\\begin{figure}" (? "[" (* (in "!htbpH")) "]")
                    (* space) (? "\\centering") (* space)
                    (group (? (or "\\small" "\\footnotesize" "\\scriptsize")))
                    (* space) "\\input{" (group (+ (in "a-zA-Z0-9_./-")) ".tikz") "}"
                    (* space) "\\end{figure}" (* space) string-end)
                value))
      (let* ((size (match-string 1 value))
             (name (match-string 2 value))
             (base (file-name-directory buffer-file-name))
             (root (expand-file-name dir base))
             (file (expand-file-name name base)))
        (when (and (not (file-name-absolute-p name))
                   (not (member ".." (split-string name "/")))
                   (file-in-directory-p root base)
                   (file-in-directory-p file root)
                   (file-regular-p file))
          (let ((picture (with-temp-buffer
                           (insert-file-contents file)
                           (buffer-string))))
            (unless (string-match-p (rx "\\" (or "input" "include" "write" "openout")) picture)
              (list (concat header "\n" (plist-get profile :tikz))
                    (concat size "\n" picture "\n")))))))
     ((string-match-p (rx "\\" (or "input" "include" "write" "openout" "begin{figure}")) value)
      nil)
     ;; An isolated equation would otherwise acquire a spurious number 1.
     ((and (string-prefix-p "\\begin{equation}" (string-trim-left value))
           (string-suffix-p "\\end{equation}" (string-trim-right value)))
      (list header (replace-regexp-in-string
                    (rx "\\" (or "begin" "end") "{equation}")
                    (lambda (s) (concat (substring s 0 -1) "*}")) value t t)))
     (t (list header value)))))

(defun org-pretty-math--preview-worker ()
  "Run one Org preview job in a clean batch Emacs."
  (require 'ox-latex)
  (let* ((temporary-file-directory default-directory)
         (user-emacs-directory default-directory)
         (line (read-string ""))
         (data (read (decode-coding-string (base64-decode-string line) 'utf-8)))
         (proc (copy-tree (cdr (assq 'dvisvgm org-preview-latex-process-alist))))
         (org-preview-latex-process-alist
          (list (cons 'dvisvgm (org-combine-plists
                                 proc (list :latex-header (nth 0 data)
                                            :latex-compiler
                                            '("latex -no-shell-escape -halt-on-error -interaction nonstopmode -output-directory %o %f")))))))
    ;; Colors already came from the graphical frame.  A second conversion
    ;; here would quantize them to the batch terminal's palette.
    (cl-letf (((symbol-function 'org-latex-color-format) #'identity))
      (org-create-formula-image (nth 1 data) (expand-file-name "preview.svg")
                                (nth 2 data) t 'dvisvgm))))

(defun org-pretty-math--preview-options ()
  (let ((fg (plist-get org-format-latex-options :foreground))
        (bg (plist-get org-format-latex-options :background)))
    (list :foreground (org-latex-color-format
                       (if (stringp fg) fg (face-foreground 'default nil t)))
          :background (if (and (stringp bg) (not (equal bg "Transparent")))
                          (org-latex-color-format bg) "Transparent")
          :scale (* (or (plist-get org-format-latex-options :scale) 1.0)
                    (/ (org--get-display-dpi) 140.0)))))

(defun org-pretty-math--preview-at-point-p (ov)
  (and (overlay-buffer ov) (<= (overlay-start ov) (point)) (< (point) (overlay-end ov))))

(defun org-pretty-math--preview-width ()
  "Return the pixel budget shared by all windows showing this buffer."
  ;; With visual-line-mode an oversized image can stall Emacs 30 redisplay.
  ;; Body width includes line numbers.  Leave room for continuation glyphs.
  (cl-loop for win in (get-buffer-window-list nil nil t)
           when (display-graphic-p (window-frame win))
           minimize (with-selected-window win
                      (max 1 (- (window-body-width win t)
                                (line-number-display-width t)
                                (* 2 (frame-char-width)))))))

(defun org-pretty-math--preview-fit (image width)
  "Limit IMAGE to WIDTH without changing the cached image descriptor."
  (if (and width (eq (car-safe image) 'image)
           (not (eql width (plist-get (cdr image) :max-width))))
      (cons 'image (plist-put (copy-sequence (cdr image)) :max-width width))
    image))

(defun org-pretty-math--preview-resize (win)
  "Refit ready previews after WIN or its margins change."
  (with-current-buffer (window-buffer win)
    (save-restriction
      (widen)
      (let ((width (org-pretty-math--preview-width)))
        (dolist (ov (overlays-in (point-min) (point-max)))
          (when-let* ((image (overlay-get ov 'org-pretty-math-svg))
                      (fitted (org-pretty-math--preview-fit image width))
                      ((not (eq fitted image))))
            (overlay-put ov 'org-pretty-math-svg fitted)
            ;; Keep the source visible while editing the fragment.
            (when (eq image (overlay-get ov 'display))
              (overlay-put ov 'display fitted))))))))

(defun org-pretty-math--preview-put (ov image)
  ;; Run after margin adjustments by modes such as Olivetti.
  (add-hook 'window-size-change-functions #'org-pretty-math--preview-resize 95 t)
  (setq image (org-pretty-math--preview-fit image (org-pretty-math--preview-width)))
  (overlay-put ov 'org-pretty-math-hybrid 'ready)
  (overlay-put ov 'org-pretty-math-svg image)
  (if (org-pretty-math--preview-at-point-p ov)
      (setq org-pretty-math--preview-editing ov)
    (overlay-put ov 'display image)))

(defun org-pretty-math--preview-directory ()
  (when (and org-pretty-math-disk-cache buffer-file-name
             (stringp org-preview-latex-image-directory)
             (not (string-empty-p org-preview-latex-image-directory))
             (not (file-remote-p buffer-file-name))
             (not (file-remote-p org-preview-latex-image-directory)))
    (expand-file-name org-preview-latex-image-directory
                      (file-name-directory buffer-file-name))))

(defun org-pretty-math--org-preview-file (dir value)
  "Return the native SVG file name for VALUE at point in DIR.
Stable Org has no separate lookup API.  Mirror the forbuffer branch of
`org-format-latex' without creating directories, overlays or TeX jobs."
  (let ((proc (cdr (assq org-preview-latex-default-process
                         org-preview-latex-process-alist))))
    (when (and (equal (plist-get proc :image-output-type) "svg")
               (not (plist-get proc :latex-header))
               (when-let* ((compatible (plist-get org-pretty-math--preview-profile :org-cache-p)))
                 (funcall compatible value)))
      (let* ((colors
              (mapcar (lambda (attr)
                        (pcase (plist-get org-format-latex-options attr)
                          ('auto (face-attribute (face-at-point) attr nil 'default))
                          ('default (face-attribute 'default attr nil))
                          (other other)))
                      '(:foreground :background)))
             (hash (sha1 (prin1-to-string
                          (append (list org-format-latex-header
                                        org-latex-default-packages-alist
                                        org-latex-packages-alist
                                        org-format-latex-options 'forbuffer value)
                                  colors)))))
        (expand-file-name (concat "org-ltximg_" hash ".svg") dir)))))

(defun org-pretty-math--save-svg (file bytes)
  "Publish BYTES atomically.  A read-only cache must not prevent display."
  (when (and file org-pretty-math-disk-cache)
    (condition-case nil
        (let ((dir (file-name-directory file)) tmp)
          (make-directory dir t)
          (unless (or (file-symlink-p file) (file-directory-p file))
            (unwind-protect
                (let ((coding-system-for-write 'no-conversion))
                  (setq tmp (make-temp-file (expand-file-name ".opm-" dir)))
                  (write-region bytes nil tmp nil 'silent)
                  (rename-file tmp file t)
                  (setq tmp nil))
              (when tmp (delete-file tmp)))))
      (file-error nil))))

(defun org-pretty-math--preview-ready (ov key path &optional destination)
  (let* ((bytes (with-temp-buffer
                  (set-buffer-multibyte nil)
                  (insert-file-contents-literally path)
                  (buffer-string)))
         (image (create-image bytes 'svg t :ascent 'center)))
    (unless (and image (string-match-p "<svg\\b" bytes) (string-search "</svg>" bytes)
                 (string-match-p (rx "<" (or "path" "use" "rect" "text" "polygon")) bytes)
                 (let ((size (image-size image t)))
                   (and (> (car size) 0) (> (cdr size) 0))))
      (error "Empty SVG"))
    (org-pretty-math--save-svg destination bytes)
    (when (>= (hash-table-count org-pretty-math--preview-cache) 128)
      (clrhash org-pretty-math--preview-cache))
    (puthash key image org-pretty-math--preview-cache)
    (org-pretty-math--preview-put ov image)
    t))

(defun org-pretty-math--preview-restore (ov key file)
  (if-let* ((image (gethash key org-pretty-math--preview-cache)))
      (progn (org-pretty-math--preview-put ov image) t)
    (and file
         (condition-case nil
             (and (file-regular-p file) (not (file-symlink-p file))
                  (org-pretty-math--preview-ready ov key file))
           (error nil)))))

(defun org-pretty-math--preview-finish (process buffer ov key dir destination)
  (unwind-protect
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (when (eq process org-pretty-math--preview-process)
            (setq org-pretty-math--preview-process nil)
            (when (and (overlay-buffer ov)
                       (eq (overlay-get ov 'org-pretty-math-hybrid) 'running)
                       (org-pretty-math--preview-active-p))
              (condition-case nil
                  (if (zerop (process-exit-status process))
                      (org-pretty-math--preview-ready
                       ov key (expand-file-name "preview.svg" dir) destination)
                    (overlay-put ov 'org-pretty-math-hybrid 'failed))
                (error (overlay-put ov 'org-pretty-math-hybrid 'failed))))
            (org-pretty-math--preview-schedule))))
    (when-let* ((timer (process-get process 'timeout))) (cancel-timer timer))
    (when (file-directory-p dir) (delete-directory dir t))))

(defun org-pretty-math--preview-launch (ov key payload destination)
  (let* ((buffer (current-buffer))
         (dir (make-temp-file "opm-preview-" t))
         (default-directory (file-name-as-directory dir))
         (process-environment (copy-sequence process-environment)))
    (setenv "TEXMFOUTPUT" dir)
    (setenv "openout_any" "p")
    (condition-case err
        (progn
          (setq org-pretty-math--preview-process
                (make-process
                 :name "org-pretty-math-preview" :buffer nil :noquery t
                 :connection-type 'pipe :coding 'binary
                 :command (list (expand-file-name invocation-name invocation-directory)
                                "-Q" "--batch" "-l" org-pretty-math--worker-file
                                "-f" "org-pretty-math--preview-worker")
                 :sentinel
                 (lambda (p _event)
                   (when (memq (process-status p) '(exit signal))
                     (org-pretty-math--preview-finish p buffer ov key dir destination)))))
          (overlay-put ov 'org-pretty-math-hybrid 'running)
          (process-put org-pretty-math--preview-process 'timeout
                       (run-at-time 45 nil
                                    (lambda (p)
                                      (when (process-live-p p) (delete-process p)))
                                    org-pretty-math--preview-process))
          (process-send-string org-pretty-math--preview-process
                               (concat (base64-encode-string payload t) "\n"))
          (process-send-eof org-pretty-math--preview-process))
      (error
       (unless org-pretty-math--preview-process (delete-directory dir t))
       (signal (car err) (cdr err))))))

(defun org-pretty-math--preview-start (ov)
  "Restore OV immediately or queue it behind the single running job."
  (when (and (org-pretty-math--preview-active-p)
             (equal org-pretty-math--preview-profile (org-pretty-math--trusted-profile))
             (eq (overlay-get ov 'org-pretty-math-hybrid) 'pending)
             (not (org-pretty-math--preview-at-point-p ov)))
    (let* ((source (buffer-substring-no-properties (overlay-start ov) (overlay-end ov)))
           (request (org-pretty-math--preview-request source org-pretty-math--preview-profile)))
      (if (not request)
          (overlay-put ov 'org-pretty-math-hybrid 'failed)
        (let* ((print-length nil) (print-level nil)
               (payload (encode-coding-string
                         (prin1-to-string (append request (list (org-pretty-math--preview-options))))
                         'utf-8))
               ;; Bump the prefix when changing the worker's rendering pipeline.
               (key (secure-hash 'sha256 (concat "opm-dvisvgm-1:" payload)))
               (dir (org-pretty-math--preview-directory))
               (file (and dir (expand-file-name (concat "org-pretty-math_" key ".svg") dir))))
          (or (org-pretty-math--preview-restore ov key file)
              (and dir (equal source (cadr request))
                   (when-let* ((native (save-excursion
                                         (goto-char (overlay-start ov))
                                         (org-pretty-math--org-preview-file dir source))))
                     (org-pretty-math--preview-restore ov native native)))
              org-pretty-math--preview-process
              (org-pretty-math--preview-launch ov key payload file)))))))

(defun org-pretty-math--preview-next (buffer)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq org-pretty-math--preview-timer nil)
      (when (org-pretty-math--preview-active-p)
        ;; Cached neighbours need not wait for a slow TeX job.
        (dolist (win (get-buffer-window-list nil nil 'visible))
          (with-selected-window win
            (dolist (ov (overlays-in (window-start) (window-end nil t)))
              (when (and (eq (overlay-get ov 'org-pretty-math-hybrid) 'pending)
                         (not (org-pretty-math--preview-at-point-p ov))
                         (not (invisible-p (overlay-start ov))))
                (condition-case nil (org-pretty-math--preview-start ov)
                  (error (overlay-put ov 'org-pretty-math-hybrid 'failed)))))))))))

(defun org-pretty-math--preview-schedule (&rest _)
  (when (and (org-pretty-math--preview-active-p)
             (not org-pretty-math--preview-timer))
    (setq org-pretty-math--preview-timer
          (run-with-idle-timer 0.2 nil #'org-pretty-math--preview-next (current-buffer)))))

(defun org-pretty-math--preview-offer (beg end)
  (when (and (org-pretty-math--preview-active-p)
             (not (invisible-p beg))
             (not (cl-some (lambda (o) (or (overlay-get o 'org-pretty-math-hybrid)
                                           (overlay-get o 'display)))
                           (overlays-in beg end))))
    (let ((ov (make-overlay beg end nil t nil)))
      (overlay-put ov 'org-pretty-math-hybrid 'pending)
      (overlay-put ov 'org-pretty-math-owned t)
      (overlay-put ov 'evaporate t)
      (overlay-put ov 'modification-hooks (list #'org-pretty-math--preview-modified))
      (when (org-pretty-math--preview-at-point-p ov)
        (setq org-pretty-math--preview-editing ov))
      (org-pretty-math--preview-schedule))))

(defun org-pretty-math--preview-modified (ov &rest _)
  (when-let* ((beg (overlay-start ov)))
    (jit-lock-refontify beg (overlay-end ov))
    (delete-overlay ov)))

(defun org-pretty-math--preview-move ()
  (let ((old org-pretty-math--preview-editing))
    (when (and old (not (org-pretty-math--preview-at-point-p old)))
      (setq org-pretty-math--preview-editing nil)
      (when (overlay-buffer old)
        (overlay-put old 'display (overlay-get old 'org-pretty-math-svg))
        (org-pretty-math--preview-schedule))))
  (dolist (ov (overlays-at (point)))
    (when (overlay-get ov 'org-pretty-math-hybrid)
      (setq org-pretty-math--preview-editing ov)
      (overlay-put ov 'display nil))))

(defun org-pretty-math--preview-clear ()
  (remove-hook 'window-size-change-functions #'org-pretty-math--preview-resize t)
  (when org-pretty-math--preview-timer (cancel-timer org-pretty-math--preview-timer))
  (setq org-pretty-math--preview-timer nil org-pretty-math--preview-editing nil)
  (save-restriction
    (widen)
    (remove-overlays (point-min) (point-max) 'org-pretty-math-owned t)))

(provide 'org-pretty-math-hybrid)
;;; org-pretty-math-hybrid.el ends here
