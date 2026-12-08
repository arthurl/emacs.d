;;; Mode customisations

;; Markdown
(setq markdown-command
      (list "pandoc" "-f" "markdown+tex_math_single_backslash" "-t" "html" "-s"
            "--mathjax" "--highlight-style=tango"
            ;; Hyphenation needs the page language.
            "-M" "lang=en-GB"
            ;; Otherwise a pipe table with a line over 72 chars gets fixed
            ;; column widths from its |---| dashes (usually equal); let the
            ;; browser size columns to their content instead.
            "--columns=10000"
            ;; Footnotes at the end of each top-level section rather than of the
            ;; whole document; numbering still runs through it.
            "--reference-location=section"
            "--css" "https://cdn.jsdelivr.net/npm/latex.css@1.14.0/style.css"
            ;; Linked after LaTeX.css, so these win. A 120ch column instead of
            ;; its 80ch (the full page in print). pdflatex-like paragraphs:
            ;; justified and hyphenated (with TeX's 2/3-letter minimums),
            ;; indented rather than spaced, ragged headings and tables.
            ;; text-wrap:pretty breaks lines looking at more than one line at a
            ;; time, a little like TeX: Chrome rebalances a paragraph's last few
            ;; lines to avoid a lone short word at its end. Browsers without it
            ;; break lines as before. Diagram labels inherit it. Code blocks
            ;; don't: a long line in one wraps (always for a block without a
            ;; language, which pandoc gives white-space:pre-wrap, and in print
            ;; for highlighted ones), and its wrapped lines were justified.
            "--css" (concat "data:text/css,"
                            (url-hexify-string
                             "body { max-width: 120ch; text-align: justify; hyphenate-limit-chars: auto 2 3; text-wrap: pretty; }
@media print { body { max-width: none; } }
h1, h2, h3, h4, h5, h6, th, td, caption, figcaption { text-align: left; hyphens: manual; }
pre:not(.mermaid) { text-align: left; text-wrap-style: auto; }
p + p { text-indent: var(--text-indent-size); margin-top: 0; }"))
            ;; Draw ```mermaid blocks as diagrams with mermaid.js.
            "--lua-filter" (expand-file-name "pandoc/mermaid.lua" user-emacs-directory)))

;; Eglot
(with-eval-after-load 'eglot
  (setq eglot-confirm-server-initiated-edits nil))



;;; Global customisations

;; Disable lax space matching
(setq search-whitespace-regexp nil)

;; Suppress automatic horizontal splitting of windows
(setq split-height-threshold nil)

;; Font
;; see format: https://www.gnu.org/software/emacs/manual/html_node/emacs/Fonts.html
;; Use `face-spec-set' rather than `set-face-font': the daemon has no GUI frame
;; at init time, so `set-face-font' is a silent no-op there, while a face spec
;; applies to every frame, including later emacsclient frames.
;;(face-spec-set 'default '((t (:font "PragmataPro Mono-12"))))
(face-spec-set 'default '((t (:font "Iosevka Term-11"))))  ;; 59 x 118
;;(face-spec-set 'default '((t (:font "Fira Mono-10"))))  ;; 67 x 102
;;(face-spec-set 'default '((t (:font "Source Code Pro-10"))))  ;; 64 x 102
(face-spec-set 'variable-pitch '((t (:font "Fira Sans Light-12"))))
(face-spec-set 'fixed-pitch '((t . (:inherit default))) 'face-defface-spec)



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



;;; Org-mode
;; Parent cannot be marked as DONE if child nodes are not all DONE.
(setq org-enforce-todo-dependencies t)

;; Set up custom agenda view
(setq org-agenda-custom-commands
      '(("c" "(C)ore / Export view"
         ((tags-todo
           ;; Show NEXT items, but not if they are scheduled for the future, or
           ;; if they are due today (because those will already appear in the
           ;; list of deadlines).
           "-SCHEDULED>\"<now>\"-DEADLINE<=\"<today>\"/!NEXT"
           ((org-agenda-overriding-header "Next actions:")
            (org-agenda-sorting-strategy
             '(category-keep priority-down tag-up effort-up))
            (org-agenda-skip-function
             '(org-agenda-skip-entry-if 'regexp ":STYLE:[[:space:]]+habit"))))
          (agenda
           ""
           ((org-agenda-span 7)
            (org-agenda-time-grid nil)
            (org-deadline-warning-days 0)
            (org-agenda-sorting-strategy
             '(habit-down todo-state-up category-keep priority-down tag-up effort-up))
            (org-agenda-entry-types '(:deadline :scheduled))
            (org-agenda-skip-function
             '(or
               ;; 'done = '("DONE" "DEFERRED" "CANCELLED")
               (org-agenda-skip-entry-if 'todo 'done)
               (and
                ;; Skip if NEXT but not a habit or with a deadline.
                (org-agenda-skip-entry-if 'todo '("NEXT"))
                (org-agenda-skip-entry-if 'notregexp ":STYLE:[[:space:]]+habit")
                                        ; regex /s- does not work ..?
                (org-agenda-skip-entry-if 'notdeadline)))))))
         ((org-agenda-dim-blocked-tasks 'invisible)
          (org-agenda-prefix-format "- ")
          (org-agenda-remove-tags '"prefix")
          (org-agenda-with-colors t))
         ("agenda.html"))))

(with-eval-after-load 'org (require 'org-habit))
;; Org habit graph position
(setq org-habit-graph-column 55
      org-habit-following-days 3)


(provide 'init-local)
