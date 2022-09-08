;;; Mode customisations

;; Markdown
(setq markdown-command
      (list "pandoc" "-f" "markdown+tex_math_single_backslash+smart" "-t" "html" "-s"
            "--mathjax" "--highlight-style=tango"
            "--css" "https://cdn.jsdelivr.net/npm/latex.css@1.14.0/style.css"
            ;; Override LaTeX.css's 80ch column linked after it, so it wins.
            ;; %20 is a space.
            "--css" "data:text/css,body{max-width:120ch}@media%20print{body{max-width:none}}"))

;; Eglot
(with-eval-after-load 'eglot
  (setq eglot-confirm-server-initiated-edits nil))



;;; Global customisations

;; Disable lax space matching
(setq search-whitespace-regexp nil)

;; Suppress automatic horizontal splitting of windows
(setq split-height-threshold nil)



;;; Writing and language
;; Spell check
(setq ispell-dictionary "en_GB")

;; Proselint
(when (and (executable-find "proselint")
           (maybe-require-package 'flymake-flycheck))
  (put 'flymake-flycheck:proselint 'flymake-always-safe t)

  (defun arthur/flymake-proselint-setup ()
    "Enable Flycheck's proselint backend in the current buffer."
    (add-hook 'flymake-diagnostic-functions
              (flymake-flycheck-diagnostic-function-for 'proselint)
              nil t))

  (dolist (hook '(prose-mode-hook
                  text-mode-hook
                  markdown-mode-hook
                  gfm-mode-hook
                  latex-mode-hook
                  mu4e-compose-mode-hook))
    (add-hook hook #'arthur/flymake-proselint-setup)))


(provide 'init-local)
