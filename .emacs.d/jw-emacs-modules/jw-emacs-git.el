;;; jw-emacs-git.el --- Git and version control -*- lexical-binding: t; -*-

(setq forge-add-default-bindings nil)

(use-package magit
  :custom
  (magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1))

;; NOTE: Make sure to configure a GitHub token before using this package!
;; - https://magit.vc/manual/forge/Token-Creation.html#Token-Creation
;; - https://magit.vc/manual/ghub/Getting-Started.html#Getting-Started
;; evil-collection (including its forge setup) is initialized once in
;; init.el; no second `evil-collection-init' here.
(use-package forge
  :after magit)

(provide 'jw-emacs-git)
