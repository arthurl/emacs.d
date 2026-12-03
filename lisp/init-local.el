;;; Mode customisations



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
