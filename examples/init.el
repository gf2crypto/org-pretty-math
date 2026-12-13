;;; init.el --- Opt-in integration for an existing Emacs -*- lexical-binding: t; -*-

;; Load this file from the checkout.  It does not open a buffer, change the
;; theme, install packages, or modify any configuration file.
(let ((root (expand-file-name "../" (file-name-directory (or load-file-name buffer-file-name)))))
  (add-to-list 'load-path root)
  (require 'org-pretty-math)
  (require 'org-pretty-math-typography)
  (require 'org-pretty-math-appearance)
  (org-pretty-math-reload-commands (expand-file-name "org-pretty-math-user.el" root)))

(defun my/org-pretty-math-setup ()
  "Enable Pretty and keep the current layout in this Org buffer."
  (interactive)
  (org-pretty-math-set-display 'pretty)
  (org-pretty-math-select-profile 'minimal))

(add-hook 'org-mode-hook #'my/org-pretty-math-setup 90)

;;; init.el ends here
