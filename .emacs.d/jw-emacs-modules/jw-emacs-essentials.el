;;; jw-emacs-essentials.el --- Essential editor defaults -*- lexical-binding: t; -*-

;; Enable column numbers
(column-number-mode)

(global-display-line-numbers-mode t)

;; Disable line numbers for some modes
(dolist (mode '(org-mode-hook
                markdown-mode-hook
                term-mode-hook
                shell-mode-hook
                eshell-mode-hook))
  (add-hook mode (lambda () (display-line-numbers-mode 0))))

(setq-default fill-column 80)

(use-package helpful
  :bind
  ([remap describe-command] . helpful-command)
  ([remap describe-key] . helpful-key))

(setq auth-sources '("~/.authinfo" "~/.netrc"))

(provide 'jw-emacs-essentials)
