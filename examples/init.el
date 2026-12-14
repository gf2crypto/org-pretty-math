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
  "Use Hybrid for trusted local files and Pretty elsewhere.
Keep an active typography profile, starting new buffers in Minimal."
  (interactive)
  (org-pretty-math-set-display
   (if (and (not (bound-and-true-p untrusted-content))
            (org-pretty-math--trusted-profile))
       'hybrid
     'pretty))
  (unless org-pretty-math-typography-mode
    (org-pretty-math-select-profile 'minimal))
  (unless org-pretty-math-appearance-mode
    (org-pretty-math-appearance-mode 1)))

(add-hook 'org-mode-hook #'my/org-pretty-math-setup 90)

;;; init.el ends here
