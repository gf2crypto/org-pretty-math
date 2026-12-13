;;; org-pretty-math-appearance.el --- Optional presentation of Org markup -*- lexical-binding: t; -*-

;;; Commentary:
;; One line at a time, independently of math parsing and typography.
;; Org retains ownership of folds, tags and the underlying document.

;;; Code:
(require 'org)
(require 'org-element)
(require 'jit-lock)
(require 'cl-lib)

(defgroup org-pretty-math-appearance nil
  "Optional presentation of Org markup."
  :group 'org)

(defcustom org-pretty-math-block-language 'auto
  "Choose label language from the document or explicitly."
  :type '(choice (const auto) (const ru) (const en)))
(defcustom org-pretty-math-block-labels
  '(("definition" "Определение" "Definition" org-pretty-math-definition-face)
    ("theorem" "Теорема" "Theorem" org-pretty-math-theorem-face)
    ("lemma" "Лемма" "Lemma" org-pretty-math-lemma-face)
    ("proposition" "Предложение" "Proposition" org-pretty-math-proposition-face)
    ("corollary" "Следствие" "Corollary" org-pretty-math-corollary-face)
    ("proof" "Доказательство" "Proof" org-pretty-math-proof-face)
    ("remark" "Замечание" "Remark" org-pretty-math-remark-face)
    ("exmpl" "Пример" "Example" org-pretty-math-example-face))
  "Names of special blocks with Russian and English titles and label faces."
  :type '(repeat (list string string string face)))
(defcustom org-pretty-math-block-start 'label
  "How to show beginning lines."
  :type '(choice (const label) (const source) (const hide)))
(defcustom org-pretty-math-block-end 'hide
  "How to show closing lines."
  :type '(choice (const hide) (const source) (const label)))
(defcustom org-pretty-math-proof-end "□"
  "End mark for proofs.  Nil disables it."
  :type '(choice (const nil) string))
(defcustom org-pretty-math-block-border nil
  "Add a left rule where org-modern does not already supply one."
  :type 'boolean)
(defcustom org-pretty-math-block-indent 0
  "Number of additional spaces before block lines."
  :type 'natnum)
(defcustom org-pretty-math-appearance-features '(blocks)
  "Select independent changes to the current buffer's Org presentation."
  :type '(set (const blocks) (const stars) (const tags) (const muted-tags)
              (const preamble) (const export) (const properties)
              (const drawers) (const comments) (const emphasis)))

(defface org-pretty-math-theorem-face '((t :inherit org-level-3 :weight bold))
  "Theorem heading.")
(defface org-pretty-math-definition-face '((t :inherit org-level-2 :weight bold))
  "Definition heading.")
(defface org-pretty-math-lemma-face '((t :inherit org-pretty-math-theorem-face))
  "Lemma heading.")
(defface org-pretty-math-proposition-face '((t :inherit org-pretty-math-theorem-face))
  "Proposition heading.")
(defface org-pretty-math-corollary-face '((t :inherit org-pretty-math-theorem-face))
  "Corollary heading.")
(defface org-pretty-math-proof-face '((t :inherit default :slant italic))
  "Proof heading.")
(defface org-pretty-math-proof-end-face '((t :inherit default :slant normal))
  "End mark, kept upright even when the proof heading is italic.")
(defface org-pretty-math-remark-face '((t :inherit org-level-4 :slant italic))
  "Remark heading.")
(defface org-pretty-math-example-face '((t :inherit org-pretty-math-remark-face))
  "Example heading.")
(defface org-pretty-math-block-border-face '((t :inherit shadow))
  "Optional block border.")

(defvar org-pretty-math-appearance-mode)
(defvar-local org-pretty-math--labels-ru nil)
(defvar-local org-pretty-math--revealed nil)
(defvar-local org-pretty-math--saved-emphasis nil)

(defun org-pretty-math--appearance-mark (beg end text &optional face prefix)
  (when (< beg end)
    (let ((ov (make-overlay beg end nil t nil)))
      (overlay-put ov 'org-pretty-math-appearance t)
      (overlay-put ov 'evaporate t)
      (overlay-put ov 'priority '(nil . 30))
      (overlay-put ov 'org-pretty-math-label text)
      (when text (overlay-put ov 'display text))
      (when face (overlay-put ov 'face face))
      (when prefix (overlay-put ov 'before-string prefix)))))

(defun org-pretty-math--appearance-move ()
  "Reveal markup anywhere on the line being edited."
  (let ((beg (line-beginning-position)) (end (line-end-position)))
    (dolist (ov org-pretty-math--revealed)
      (when (overlay-buffer ov)
        (overlay-put ov 'display (overlay-get ov 'org-pretty-math-label))))
    (setq org-pretty-math--revealed nil)
    (dolist (ov (overlays-in beg end))
      (when (and (overlay-get ov 'org-pretty-math-appearance)
                 (overlay-get ov 'org-pretty-math-label))
        (push ov org-pretty-math--revealed)
        (overlay-put ov 'display nil)))))

(defun org-pretty-math--proof-mark (block)
  (and org-pretty-math-proof-end
       (save-excursion
         (goto-char (or (org-element-property :contents-begin block) (point)))
         (not (re-search-forward
               (rx (or "□" "∎" "▯" (seq "\\" (or "qed" "qedhere" "square" "Box") word-end)))
               (or (org-element-property :contents-end block) (point)) t)))
       org-pretty-math-proof-end))

(defun org-pretty-math--decorate-block (block beg end)
  (when-let* ((name (downcase (org-element-property :type block)))
              (entry (assoc name org-pretty-math-block-labels)))
    (let* ((open (looking-at-p "[ \t]*#\\+begin_"))
           (close (looking-at-p "[ \t]*#\\+end_"))
           (style (cond (open org-pretty-math-block-start)
                        (close org-pretty-math-block-end)))
           (prefix (concat (make-string org-pretty-math-block-indent ?\s)
                           (when (and org-pretty-math-block-border
                                      (not (and (bound-and-true-p org-modern-mode)
                                                (bound-and-true-p org-modern-block-fringe))))
                             (propertize "│ " 'face 'org-pretty-math-block-border-face))))
           (title (nth (if org-pretty-math--labels-ru 1 2) entry))
           (mark (and close (equal name "proof") (org-pretty-math--proof-mark block)))
           (label (cond ((eq style 'source) nil)
                        (mark mark)
                        ((eq style 'hide) "")
                        ((eq style 'label) (concat title ".")))))
      (cond
       (label (org-pretty-math--appearance-mark
               beg end (propertize label 'face
                                   (if mark 'org-pretty-math-proof-end-face (nth 3 entry)))
               nil prefix))
       ((not (string-empty-p prefix))
        (org-pretty-math--appearance-mark beg (min end (1+ beg)) nil nil prefix))))))

(defun org-pretty-math--appearance-line (features)
  (let ((beg (point)) (end (line-end-position)) (case-fold-search t))
    (cond
     ((looking-at org-complex-heading-regexp)
      (when (match-beginning 5)
        (cond ((memq 'tags features)
               (org-pretty-math--appearance-mark (match-beginning 5) (match-end 5) ""))
              ((memq 'muted-tags features)
               (org-pretty-math--appearance-mark (match-beginning 5) (match-end 5) nil 'shadow))))
      (when (and (memq 'stars features) (not (bound-and-true-p org-modern-mode)))
        (org-pretty-math--appearance-mark beg (match-end 1) "›")))
     ((or (looking-at-p "[ \t]*#")
          (memq 'drawers features) (memq 'properties features) (memq 'comments features)
          (and (memq 'blocks features)
               (or org-pretty-math-block-border (> org-pretty-math-block-indent 0))))
      (let* ((item (org-element-at-point))
             (type (org-element-type item))
             (drawer (org-element-lineage item '(drawer property-drawer) t))
             (block (org-element-lineage item 'special-block t)))
        (cond
         ((memq type '(src-block example-block fixed-width)) nil)
         ((or (and drawer (memq (if (eq (org-element-type drawer) 'drawer)
                                    'drawers 'properties) features))
              (and (memq 'comments features) (memq type '(comment comment-block)))
              (and (eq type 'keyword)
                   (let ((key (org-element-property :key item)))
                     (or (and (memq 'preamble features)
                              (string-match-p "^[[:blank:]]*\\(SETUPFILE\\|LATEX_.*\\)$" key))
                         (and (memq 'export features)
                              (string-match-p "^\\(OPTIONS\\|EXPORT_.*\\|SELECT_TAGS\\|EXCLUDE_TAGS\\|REQUIRED_TAGS\\|CITE_EXPORT\\)$" key))))))
          (org-pretty-math--appearance-mark beg end ""))
         ((and block (memq 'blocks features))
          (org-pretty-math--decorate-block block beg end))))))))

(defun org-pretty-math--appearance-fontify (start end)
  (save-match-data
    (save-excursion
      (goto-char end)
      (setq end (line-end-position))
      (goto-char start)
      (beginning-of-line)
      (remove-overlays (point) end 'org-pretty-math-appearance t)
      (while (< (point) end)
        (save-excursion (org-pretty-math--appearance-line org-pretty-math-appearance-features))
        (forward-line))))
  (org-pretty-math--appearance-move)
  nil)

(defun org-pretty-math--appearance-change (beg end _len)
  (save-excursion
    (goto-char beg)
    (let ((from (line-beginning-position)))
      (goto-char end)
      (let* ((block (and (memq 'blocks org-pretty-math-appearance-features)
                         (org-element-lineage (org-element-at-point) 'special-block t)))
             (to (or (and block (org-element-property :end block)) (line-end-position))))
        (remove-overlays from to 'org-pretty-math-appearance t)
        (jit-lock-refontify from to)))))

(defun org-pretty-math--appearance-off ()
  (remove-hook 'change-major-mode-hook #'org-pretty-math--appearance-off t)
  (remove-hook 'post-command-hook #'org-pretty-math--appearance-move t)
  (remove-hook 'after-change-functions #'org-pretty-math--appearance-change t)
  (jit-lock-unregister #'org-pretty-math--appearance-fontify)
  (save-restriction
    (widen)
    (remove-overlays (point-min) (point-max) 'org-pretty-math-appearance t))
  (setq org-pretty-math--revealed nil)
  (when org-pretty-math--saved-emphasis
    (if (car org-pretty-math--saved-emphasis)
        (setq-local org-hide-emphasis-markers (cdr org-pretty-math--saved-emphasis))
      (kill-local-variable 'org-hide-emphasis-markers))
    (setq org-pretty-math--saved-emphasis nil)
    (font-lock-flush)))

;;;###autoload
(define-minor-mode org-pretty-math-appearance-mode
  "Display selected Org markup without changing source or export."
  :lighter nil
  (when (or (not org-pretty-math-appearance-mode)
            (memq #'org-pretty-math--appearance-fontify jit-lock-functions))
    (org-pretty-math--appearance-off))
  (when org-pretty-math-appearance-mode
    (unless (derived-mode-p 'org-mode)
      (setq org-pretty-math-appearance-mode nil)
      (user-error "This mode requires Org"))
    (setq org-pretty-math--labels-ru
          (or (eq org-pretty-math-block-language 'ru)
              (and (eq org-pretty-math-block-language 'auto)
                   (save-excursion
                     (goto-char (point-min))
                     (let ((case-fold-search t))
                       (re-search-forward "^[ \t]*#\\+language:[ \t]*ru\\b" nil t))))))
    (when (memq 'emphasis org-pretty-math-appearance-features)
      (setq org-pretty-math--saved-emphasis
            (cons (local-variable-p 'org-hide-emphasis-markers) org-hide-emphasis-markers))
      (setq-local org-hide-emphasis-markers t)
      (font-lock-flush))
    (add-hook 'post-command-hook #'org-pretty-math--appearance-move nil t)
    (add-hook 'after-change-functions #'org-pretty-math--appearance-change 80 t)
    (add-hook 'change-major-mode-hook #'org-pretty-math--appearance-off nil t)
    (jit-lock-register #'org-pretty-math--appearance-fontify)
    (jit-lock-refontify)))

(defun org-pretty-math-toggle-appearance-feature (feature)
  "Toggle FEATURE in the current Org buffer only."
  (interactive
   (list (intern (completing-read
                  "Toggle: " '(blocks stars tags muted-tags preamble export
                               properties drawers comments emphasis) nil t))))
  (setq-local org-pretty-math-appearance-features
              (if (memq feature org-pretty-math-appearance-features)
                  (remq feature org-pretty-math-appearance-features)
                (cons feature org-pretty-math-appearance-features)))
  (org-pretty-math-appearance-mode 1))

(provide 'org-pretty-math-appearance)
;;; org-pretty-math-appearance.el ends here
