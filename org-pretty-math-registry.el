;;; org-pretty-math-registry.el --- Rules for mathematical notation -*- lexical-binding: t; -*-

;;; Commentary:
;; Only trusted Lisp registers rules.  No command from a document is evaluated.

;;; Code:
(require 'cl-lib)
(require 'subr-x)

(defvar org-pretty-math--rules (make-hash-table :test #'equal))
(defvar org-pretty-math--session-rules (make-hash-table :test #'equal))
(defvar-local org-pretty-math-preamble-profile nil
  "Selected notation profile, independent of the typography profile.")
(defvar org-pretty-math--rules-changed-hook nil)
(defvar org-pretty-math--config-file nil)

(defun org-pretty-math--lookup (name)
  (cl-loop for profile in (list org-pretty-math-preamble-profile nil)
           for key = (cons profile name)
           thereis (or (gethash key org-pretty-math--session-rules)
                       (gethash key org-pretty-math--rules))))

(defun org-pretty-math--put (name rule profile)
  (unless (and (string-match-p "\\`\\\\[a-zA-Z]+\\'" name) (symbolp profile))
    (user-error "Expected a backslash and a command name, and a symbol profile"))
  (puthash (cons profile (substring name 1)) rule org-pretty-math--rules)
  (run-hook-with-args 'org-pretty-math--rules-changed-hook profile))

(defun org-pretty-math-register (name text &optional profile)
  "Register a literal replacement TEXT for NAME in PROFILE or globally."
  (unless (and (stringp text) (not (string-empty-p text)))
    (user-error "Expected a non-empty replacement"))
  (org-pretty-math--put name (list 'literal text) profile))

(defun org-pretty-math-register-macro (name arity template &optional profile default)
  "Register NAME with ARITY arguments in PROFILE or globally.
TEMPLATE is math with placeholders #1 through #9.  DEFAULT, when set,
makes the first argument optional and enclosed in square brackets."
  (unless (and (integerp arity) (<= 0 arity 9) (stringp template)
               (or (null default) (and (stringp default) (> arity 0))))
    (user-error "Invalid macro signature"))
  (org-pretty-math--put name (list 'macro arity template default) profile))

(defun org-pretty-math-register-handler (name arity function &optional profile)
  "Register a trusted FUNCTION accepting ARITY parsed argument trees.
It must return a display string or nil to decline rendering."
  (unless (and (functionp function) (integerp arity) (<= 0 arity 9))
    (user-error "Invalid handler"))
  (org-pretty-math--put name (list 'handler arity function) profile))

(defun org-pretty-math-register-scale (name &optional profile)
  "Register NAME in PROFILE to scale math by a literal factor.
The first braced argument is a decimal number, the second is math."
  (org-pretty-math--put name '(scale 2) profile))

(defun org-pretty-math-select-preamble (profile)
  "Set the active PROFILE in this buffer, or nil for global rules."
  (interactive
   (list (let ((choices '("default")))
           (maphash (lambda (k _)
                      (when (car k) (cl-pushnew (symbol-name (car k)) choices :test #'equal)))
                    org-pretty-math--rules)
           (let ((value (completing-read "Preamble: " choices nil t)))
             (unless (equal value "default") (intern value))))))
  (setq org-pretty-math-preamble-profile profile)
  (run-hooks 'org-pretty-math--profile-changed-hook))

(defvar org-pretty-math--profile-changed-hook nil)

(defun org-pretty-math-add-command (name text)
  "Add a literal NAME and TEXT to the current profile for this session."
  (interactive (list (read-string "Command: " "\\") (read-string "Display: ")))
  (let ((org-pretty-math--rules org-pretty-math--session-rules)
        (org-pretty-math--rules-changed-hook nil))
    (org-pretty-math-register name text org-pretty-math-preamble-profile))
  (run-hook-with-args 'org-pretty-math--rules-changed-hook org-pretty-math-preamble-profile))

(defun org-pretty-math-describe-command (name)
  "Show the user rule for NAME."
  (interactive (list (read-string "Command: " "\\")))
  (let ((rule (org-pretty-math--lookup (string-remove-prefix "\\" name))))
    (if rule (message "%s → %S" name rule) (message "No user rule for %s" name))))

(defun org-pretty-math-list-commands ()
  "List all registered user rules and their profiles."
  (interactive)
  (let (lines)
    (dolist (table (list org-pretty-math--rules org-pretty-math--session-rules))
      (maphash (lambda (key rule)
                 (push (format "%s\t\\%s\t%S%s\n" (or (car key) 'global) (cdr key) rule
                               (if (eq table org-pretty-math--session-rules) " (session)" ""))
                       lines))
               table))
    (with-output-to-temp-buffer "*Org math rules*"
      (mapc #'princ (sort lines #'string<)))))

(defun org-pretty-math-reload-commands (file)
  "Load trusted user Lisp FILE, preserving separately registered rules."
  (interactive (list (read-file-name "Trusted Lisp file: " nil org-pretty-math--config-file t)))
  (setq org-pretty-math--rules
        (let ((org-pretty-math--rules-changed-hook nil)
              (org-pretty-math--rules (make-hash-table :test #'equal)))
          (load (expand-file-name file) nil t t)
          org-pretty-math--rules))
  (setq org-pretty-math--config-file (expand-file-name file))
  (run-hook-with-args 'org-pretty-math--rules-changed-hook nil))

(defun org-pretty-math-edit-command ()
  "Open the trusted user configuration to edit persistent rules."
  (interactive)
  (find-file (or org-pretty-math--config-file (read-file-name "User rules: "))))

(provide 'org-pretty-math-registry)
;;; org-pretty-math-registry.el ends here
