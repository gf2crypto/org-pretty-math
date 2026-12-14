;;; init.el --- Opt-in integration for an existing Emacs -*- lexical-binding: t; -*-

;; Load this file from the checkout.  It does not open a buffer, change the
;; theme, install packages, or modify any configuration file.
(let ((root (expand-file-name "../" (file-name-directory (or load-file-name buffer-file-name)))))
  (add-to-list 'load-path root)
  (require 'org-pretty-math)
  (require 'org-pretty-math-typography)
  (require 'org-pretty-math-appearance)
  (org-pretty-math-reload-commands (expand-file-name "org-pretty-math-user.el" root)))

(defcustom org-pretty-math-default-display 'hybrid
  "Math display selected by `my/org-pretty-math-setup'.
Hybrid can run LaTeX automatically.  Use it only with trusted documents."
  :group 'org-pretty-math
  :type '(choice (const hybrid) (const pretty) (const source)))

(defcustom org-pretty-math-default-profile 'minimal
  "Initial typography profile selected by `my/org-pretty-math-setup'."
  :group 'org-pretty-math-typography
  :type '(choice (const minimal) (const classic) (const paper) (const book) (const reading)
                 (symbol :tag "User profile")))

(defun my/org-pretty-math-setup ()
  "Apply the configured math display and keep any active typography profile."
  (interactive)
  (org-pretty-math-set-display org-pretty-math-default-display)
  (unless org-pretty-math-typography-mode
    (org-pretty-math-select-profile org-pretty-math-default-profile))
  (unless org-pretty-math-appearance-mode
    (org-pretty-math-appearance-mode 1)))

(add-hook 'org-mode-hook #'my/org-pretty-math-setup 90)

;;; init.el ends here
