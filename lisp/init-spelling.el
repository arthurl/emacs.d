;;; init-spelling.el --- Spell check settings -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(require 'ispell)

;; Emacs 30.1+ adds `ispell-completion-at-point' to
;; `completion-at-point-functions' in text modes. That needs a plain word-list,
;; so Corfu auto-completion signals "No plain word-list found" here. Disable it;
;; flyspell and aspell are unaffected.
(setq text-mode-ispell-word-completion nil)

(when (executable-find ispell-program-name)
  ;; Add spell-checking in comments for all programming language modes
  (add-hook 'prog-mode-hook 'flyspell-prog-mode)

  (with-eval-after-load 'flyspell
    (add-to-list 'flyspell-prog-text-faces 'nxml-text-face)))

(add-hook 'text-mode-hook 'flyspell-mode)

(eval-after-load "flyspell"
  '(progn
     (define-key flyspell-mouse-map [down-mouse-3] 'flyspell-correct-word)
     (define-key flyspell-mouse-map [mouse-3] nil)
     (define-key flyspell-mode-map (kbd "C-.") nil)
     (define-key flyspell-mode-map (kbd "C-,") nil)))


(provide 'init-spelling)
;;; init-spelling.el ends here
