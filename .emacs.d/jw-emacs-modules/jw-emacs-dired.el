;;; jw-emacs-dired.el --- Dired configuration -*- lexical-binding: t; -*-

(setq dired-listing-switches "-alD")

;; Only on machines that actually have coreutils' gls; otherwise dired
;; would fail on every listing (e.g. Linux hosts sharing these dotfiles).
(when (executable-find "gls")
  (setq insert-directory-program "gls"
        dired-use-ls-dired t))

(provide 'jw-emacs-dired)
