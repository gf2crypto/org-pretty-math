;;; quickstart.el --- Paste into init.el with Emacs 30+ and Git -*- lexical-binding: t; -*-

;; For a local checkout, replace :vc with :load-path "~/src/org-pretty-math/".
(use-package org-pretty-math
  :ensure nil
  :vc (:url "https://github.com/gf2crypto/org-pretty-math.git" :rev :newest)
  :hook (org-mode . org-pretty-math-mode)
  :config
  (require 'org-pretty-math-typography)
  (require 'org-pretty-math-appearance))

;;; quickstart.el ends here
