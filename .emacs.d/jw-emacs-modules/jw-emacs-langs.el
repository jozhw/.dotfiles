;;; jw-emacs-langs.el --- Language and tree-sitter configuration -*- lexical-binding: t; -*-

(setq treesit-language-source-alist
      '((typescript .        ("https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src"))
        (tsx . ("https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src"))
        (python . ("https://github.com/tree-sitter/tree-sitter-python"))
        (json "https://github.com/tree-sitter/tree-sitter-json")
        (css "https://github.com/tree-sitter/tree-sitter-css")
        (html "https://github.com/tree-sitter/tree-sitter-html")
        (yaml "https://github.com/ikatyang/tree-sitter-yaml")
        (toml "https://github.com/tree-sitter/tree-sitter-toml")
        (make "https://github.com/alemuller/tree-sitter-make")
        (markdown "https://github.com/ikatyang/tree-sitter-markdown")
        (elisp "https://github.com/Wilfred/tree-sitter-elisp")
        (cmake "https://github.com/uyha/tree-sitter-cmake")
        (c "https://github.com/tree-sitter/tree-sitter-c")
        (cpp "https://github.com/tree-sitter/tree-sitter-cpp")
        (r "https://github.com/r-lib/tree-sitter-r")
        (bash "https://github.com/tree-sitter/tree-sitter-bash")
        ))

;; Install any missing grammars.  Guard each one individually:
;; `treesit-install-language-grammar' signals an error when a grammar cannot
;; be fetched or compiled, which would abort the whole loop and leave later
;; grammars (e.g. `bash', the last entry) uninstalled.  Wrapping each call so
;; one bad grammar cannot block the rest.
(dolist (source treesit-language-source-alist)
  (let ((lang (car source)))
    (unless (treesit-language-available-p lang)
      (condition-case err
          (treesit-install-language-grammar lang)
        (error
         (message "Could not install tree-sitter grammar for `%s': %s"
                  lang (error-message-string err)))))))

(add-to-list 'auto-mode-alist '("\\.ts\\'" . typescript-ts-mode))
(add-to-list 'auto-mode-alist '("\\.tsx\\'" . tsx-ts-mode))
(add-to-list 'auto-mode-alist '("\\.cpp\\'" . c++-ts-mode))
(add-to-list 'auto-mode-alist '("\\.c\\'" . c-ts-mode))
(add-to-list 'auto-mode-alist '("\\.mdx\\'" . markdown-mode))
;; `major-mode-remap-alist' is consulted with assq, so each remap must be
;; its own (MODE . TS-MODE) element.
(dolist (remap '((python-mode . python-ts-mode)
                 (json-mode . json-ts-mode)
                 (css-mode . css-ts-mode)
                 (bash-mode . bash-ts-mode)
                 (yaml-mode . yaml-ts-mode)
                 (c++-mode . c++-ts-mode)
                 (c-mode . c-ts-mode)))
  (add-to-list 'major-mode-remap-alist remap))

(use-package treesit-auto
  :straight t
  :custom
  (treesit-auto-install 'prompt)
  :config
  (treesit-auto-add-to-auto-mode-alist 'all)
  (global-treesit-auto-mode))

(use-package auctex
  :straight t
  :defer t
  :init
  (setq TeX-auto-save t)
  (setq TeX-parse-self t)
  (setq TeX-PDF-mode t)
  :config
  (setq TeX-engine 'default)
  (setq TeX-output-dir "tmp/")
  (setq LaTeX-output-directory "tmp/")

  (when (eq system-type 'darwin)
    (setq TeX-view-program-list
          '(("Preview.app" "open -a Preview.app %o")
            ("Skim" "open -a Skim.app %o")
            ("displayline" "displayline -g -b %n %o %b")
            ("open" "open %o")))
    (setq TeX-view-program-selection '((output-pdf "Skim"))))

  (unless (eq system-type 'darwin)
    (setq TeX-view-program-selection '((output-pdf "PDF Tools"))))

  (setq TeX-command-default "LaTeX")
  (add-hook 'TeX-after-compilation-finished-functions
            #'TeX-revert-document-buffer)

  (add-hook 'LaTeX-mode-hook #'visual-line-mode)
  (add-hook 'LaTeX-mode-hook #'flyspell-mode)
  (add-hook 'LaTeX-mode-hook #'LaTeX-math-mode)
  (add-hook 'LaTeX-mode-hook #'turn-on-reftex)

  (setq reftex-plug-into-AUCTeX t))

(use-package conda
  :straight t
  :config
  ;; Miniconda lives under Homebrew's cask on macOS and in $HOME on Linux
  ;; (the apt_20_langs.sh installer puts it there); use the first root that
  ;; exists on this machine.
  (let ((root (seq-find #'file-directory-p
                        (list (expand-file-name "~/miniconda3/")
                              "/opt/homebrew/Caskroom/miniconda/base/"))))
    (when root
      (setq conda-anaconda-home root)
      (setq conda-env-home-directory (expand-file-name "envs/" root))))
  (conda-env-autoactivate-mode t))

(use-package python-black
  :demand t
  :after python
  :hook (python-ts-mode . python-black-on-save-mode))

(use-package ess
  :straight t
  :mode (("\\.R\\'" . ess-r-mode)
         ("\\.r\\'" . ess-r-mode)))

;; WEB MODE
(use-package web-mode
:straight t)

;; astro
;; ASTRO
(define-derived-mode astro-mode web-mode "astro")
(setq auto-mode-alist
    (append '((".*\\.astro\\'" . astro-mode))
            auto-mode-alist))

(use-package pandoc-mode
  :straight t
  :hook (markdown-mode . pandoc-mode))

(use-package rust-mode
:straight t
:mode "\\.rs\\'")

(defun jw/find-rust-analyzer ()
  (or (executable-find "rust-analyzer")
      (expand-file-name "~/.cargo/bin/rust-analyzer")))

;; (use-package typescript-mode
;; :ensure t
;; :mode "\\.ts\\'")

;; (use-package json-mode
;; :ensure t
;; :mode "\\.json\\'")

(use-package apheleia
  :straight t
  :config
  (setf (alist-get 'prettier-json apheleia-formatters)
      '("prettier" "--stdin-filepath" filepath))
  ;; R formatter via styler (requires `install.packages("styler")` in R)
  (setf (alist-get 'r-styler apheleia-formatters)
        '("Rscript" "--vanilla" "-e"
          "con<-file('stdin');txt<-readLines(con,warn=FALSE);close(con);cat(styler::style_text(txt),sep='\\n')"))
  ;; Map json-ts-mode to the prettier-json formatter
  (setf (alist-get 'json-ts-mode apheleia-mode-alist)
      '(prettier-json))
  (setf (alist-get 'ess-r-mode apheleia-mode-alist)
        '(r-styler))
  (add-to-list 'apheleia-mode-alist '(tsx-ts-mode . prettier))
  (add-to-list 'apheleia-mode-alist '(typescript-ts-mode . prettier))
  (add-to-list 'apheleia-mode-alist '(c++-ts-mode . clang-format))
  (add-to-list 'apheleia-mode-alist '(c-ts-mode . clang-format))
  (apheleia-global-mode +1))

;; Dynamic server program functions
(defun jw/python-lsp-program (&optional _interactive)
"Get Python LSP program."
(if (file-remote-p default-directory)
    '("/home/jozhw/bin/pylsp-wrapper")
    ;; Prefer conda's pyright (installed there so it tracks the base env),
    ;; wherever miniconda lives on this machine; fall back to $PATH.
    (list (or (seq-find #'file-executable-p
                        (list (expand-file-name "~/miniconda3/bin/pyright-langserver")
                              "/opt/homebrew/Caskroom/miniconda/base/bin/pyright-langserver"))
              (executable-find "pyright-langserver")
              "pyright-langserver")
          "--stdio")))

    (defun jw/rust-lsp-program (&optional _interactive)
    "Get Rust LSP program."
    (list (jw/find-rust-analyzer)))

    (defun jw/clangd-lsp-program (&optional _interactive)
    "Get clangd LSP program."
    '("clangd"))

    (defun jw/typescript-lsp-program (&optional _interactive)
    "Get TypeScript LSP program."
    '("typescript-language-server" "--stdio"))

    (defun jw/marksman-lsp-program (&optional _interactive)
    "Get Marksman LSP program."
    '("marksman"))

    (defun jw/astro-lsp-program (&optional _interactive)
    "Get Astro LSP program."
    '("astro-ls" "--stdio" :initializationOptions (:typescript (:tsdk "./node_modules/typescript/lib"))))

    (defun jw/tex-lsp-program (&optional _interactive)
     "Get latex lsp program"
     '("texlab")
     )

    (defun jw/r-lsp-program (&optional _interactive)
    "Get R LSP program."
    '("R" "--slave" "-e" "languageserver::run()"))

;; Enhanced eglot configuration
(with-eval-after-load 'eglot
;; undo elgot modifications of completion-category-defaults
(setq completion-category-defaults nil)
(setq eglot-connect-timeout 120)

(setq eglot-watch-files-outside-project-root nil)
(setq eglot-max-file-watches 400)

;; Use function symbols - eglot will call these functions to get the command
(add-to-list 'eglot-server-programs
            '(python-ts-mode . jw/python-lsp-program))
(add-to-list 'eglot-server-programs
            '(rust-mode . jw/rust-lsp-program))
(add-to-list 'eglot-server-programs 
            '((c++-ts-mode c-ts-mode) . jw/clangd-lsp-program))
(add-to-list 'eglot-server-programs
            '(typescript-ts-mode . jw/typescript-lsp-program))
(add-to-list 'eglot-server-programs
            '(tsx-ts-mode . jw/typescript-lsp-program))
(add-to-list 'eglot-server-programs 
            '(markdown-mode . jw/marksman-lsp-program))
(add-to-list 'eglot-server-programs 
            '((latex-mode tex-mode LaTeX-mode) . jw/tex-lsp-program))
(add-to-list 'eglot-server-programs
            '(ess-r-mode . jw/r-lsp-program))
(add-to-list 'eglot-server-programs 
            '(astro-mode . jw/astro-lsp-program)))

;; Function to start eglot
  (defun jw/maybe-start-eglot ()
  "Start eglot if current mode is supported and file is not remote."
  (when (and (not (file-remote-p default-directory))
              (or (derived-mode-p 'python-mode)
                  (derived-mode-p 'python-ts-mode)
                  (derived-mode-p 'rust-mode)
                  (derived-mode-p 'tex-mode)
                  (derived-mode-p 'c-ts-mode)
                  (derived-mode-p 'c++-ts-mode)
                  (derived-mode-p 'typescript-ts-mode)
                  (derived-mode-p 'tsx-ts-mode)
                  (derived-mode-p 'markdown-mode)
                  (derived-mode-p 'astro-mode)
                  (derived-mode-p 'ess-r-mode)))
      (eglot-ensure)))

;; Helper function to restart eglot in current buffer
(defun jw/restart-eglot ()
  "Restart eglot in current buffer."
  (interactive)
  (when (eglot-current-server)
    (eglot-shutdown (eglot-current-server))
    (eglot-ensure)))

(add-hook 'python-ts-mode-hook #'jw/maybe-start-eglot)
(add-hook 'rust-mode-hook #'jw/maybe-start-eglot)
(add-hook 'c-ts-mode-hook #'jw/maybe-start-eglot)
(add-hook 'c++-ts-mode-hook #'jw/maybe-start-eglot)
(add-hook 'typescript-ts-mode-hook #'jw/maybe-start-eglot)
(add-hook 'tsx-ts-mode-hook #'jw/maybe-start-eglot)
(add-hook 'markdown-mode-hook #'jw/maybe-start-eglot)
(add-hook 'astro-mode-hook #'jw/maybe-start-eglot)
(add-hook 'tex-mode-hook #'jw/maybe-start-eglot)
(add-hook 'ess-r-mode-hook #'jw/maybe-start-eglot)

(straight-use-package '(jsonrpc :type built-in))

(use-package dape
  :straight t
  ;; :preface
  ;; By default dape shares the same keybinding prefix as `gud'
  ;; If you do not want to use any prefix, set it to nil.
  ;; (setq dape-key-prefix "\C-x\C-a")

  :hook
  ;; Save breakpoints on quit
  (kill-emacs . dape-breakpoint-save)
  ;; Load breakpoints on startup
  ;; (after-init . dape-breakpoint-load)

  :config
  ;; Turn on global bindings for setting breakpoints with mouse
  ;; (dape-breakpoint-global-mode)

  ;; Info buffers to the right
  (setq dape-buffer-window-arrangement 'right)

  ;; Info buffers like gud (gdb-mi)
  (setq dape-buffer-window-arrangement 'gud)
  (setq dape-info-hide-mode-line nil)

  ;; Pulse source line (performance hit)
  (add-hook 'dape-display-source-hook 'pulse-momentary-highlight-one-line)

  ;; Showing inlay hints
  (setq dape-inlay-hints t)

  ;; Save buffers on startup, useful for interpreted languages
  (add-hook 'dape-start-hook (lambda () (save-some-buffers t t)))

  ;; Kill compile buffer on build success
  (add-hook 'dape-compile-hook 'kill-buffer)

  ;; Projectile users
  ;; (setq dape-cwd-function 'projectile-project-root)
  )

;; Enable repeat mode for more ergonomic `dape' use
(use-package repeat
  :config
  (repeat-mode))

;; for remote configs
(with-eval-after-load 'tramp
  (require 'tramp-sh)
  ;; `tramp-own-remote-path' is a placeholder symbol, not a variable:
  ;; tramp substitutes it with the remote login shell's own $PATH.
  (add-to-list 'tramp-remote-path 'tramp-own-remote-path))

(provide 'jw-emacs-langs)
