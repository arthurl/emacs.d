;;; init-markdown.el --- Markdown support -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(when (maybe-require-package 'markdown-mode)
  (add-auto-mode 'markdown-mode "\\.md\\.html\\'")

  (with-eval-after-load 'markdown-mode
    (define-key markdown-mode-map (kbd "C-c C-x C-b") #'org-toggle-checkbox))
  (with-eval-after-load 'gfm-mode
    (define-key gfm-mode-map (kbd "C-c C-x C-b") #'org-toggle-checkbox))

  (with-eval-after-load 'whitespace-cleanup-mode
    (add-to-list 'whitespace-cleanup-mode-ignore-modes 'markdown-mode))

  ;; Live preview in the browser with impatient-mode: like `markdown-preview'
  ;; (same `markdown-command', shown in the default browser), but the page
  ;; updates while you edit. Pandoc runs locally on the buffer text, so TRAMP
  ;; files work too. `C-c C-c l' toggles it.
  (when (maybe-require-package 'impatient-mode)
    ;; simple-httpd listens on every network interface and serves ~/public_html
    ;; by default; keep it to this machine and to impatient-mode's own pages.
    (setq httpd-host "127.0.0.1"
          httpd-serve-files nil
          httpd-listings nil)
    ;; Re-render after a pause in typing, not on every keystroke.
    (setq impatient-mode-delay 0.5)

    (defun arthur/imp-markdown-filter (buffer)
      "Render BUFFER for impatient-mode the way `markdown-preview' does."
      (princ (with-current-buffer buffer
               (let ((mark-active nil)) ; whole buffer, never just the region
                 (with-current-buffer (markdown " *imp-markdown*")
                   (buffer-string))))))

    ;; simple-httpd ignores the Host header, so a web page using DNS rebinding
    ;; could read its replies. Answer only requests addressed to localhost.
    (defun arthur/httpd-localhost-only (request)
      "Turn REQUEST into a 403 error unless it is addressed to localhost."
      (if (string-match-p "\\`\\(localhost\\|127\\.0\\.0\\.1\\)\\(:[0-9]+\\)?\\'"
                          (or (cadr (assoc "Host" request)) ""))
          request
        '(("GET" "/error?status=403" "HTTP/1.1") ("Connection" "close"))))
    (add-hook 'httpd-filter-functions #'arthur/httpd-localhost-only)

    ;; impatient-mode's own page shows the document inside a scrolling iframe,
    ;; so printing it gives a single boxed page. For Markdown buffers, serve the
    ;; rendered document itself as the page, plus a script that long-polls
    ;; impatient-mode for updates and swaps in the new body. This also avoids
    ;; reloading MathJax and the CSS on each update.
    (defconst arthur/imp-live-script
      (expand-file-name "pandoc/imp-live.js" user-emacs-directory)
      "Script added to live Markdown pages; see `arthur/imp-live-page'.")

    ;; impatient-mode's /imp/live/<buffer>/<path> URLs also serve any file under
    ;; the previewed file's folder (meant for relative images), dotfiles such as
    ;; .env and .git/config included. Serve only images, stylesheets and fonts.
    (defun arthur/imp-live-page (orig proc path query request &rest args)
      "Serve a Markdown buffer's /imp/live/ page as the rendered document
itself. Refuse files next to the previewed file other than images,
stylesheets and fonts. Other requests go to impatient-mode's servlet
ORIG."
      (let* ((parts (cdr (split-string (url-unhex-string path) "/")))
             (buffer (get-buffer (or (nth 2 parts) "")))
             (file (string-join (nthcdr 3 parts) "/")))
        (cond
         ((and (equal (nthcdr 3 parts) '(""))
               buffer (imp-buffer-enabled-p buffer)
               (eq (buffer-local-value 'imp-user-filter buffer)
                   #'arthur/imp-markdown-filter))
          (with-temp-buffer
            (let ((standard-output (current-buffer)))
              (arthur/imp-markdown-filter buffer))
            (goto-char (point-max))
            (search-backward "</body>" nil t)
            ;; The update state this render shows.
            (insert (format "<script data-id=\"%d\">\n"
                            (buffer-local-value 'imp-last-state buffer))
                    "</script>\n")
            (search-backward "</script>")
            (insert-file-contents arthur/imp-live-script)
            (httpd-send-header proc "text/html; charset=utf-8" 200
                               :Cache-Control "no-cache")))
         ((and (not (string-empty-p file))
               (not (string-match-p
                     "\\.\\(png\\|jpe?g\\|gif\\|svg\\|webp\\|css\\|woff2?\\|ttf\\|otf\\)\\'"
                     (downcase file))))
          (httpd-error proc 403
                       "Only images, stylesheets and fonts next to the previewed file are served."))
         (t (apply orig proc path query request args)))))

    (with-eval-after-load 'impatient-mode
      (dolist (mode '(markdown-mode gfm-mode))
        (setf (alist-get mode imp-default-user-filters) #'arthur/imp-markdown-filter))
      (advice-add 'httpd/imp/live :around #'arthur/imp-live-page))

    ;; Re-running the major mode (`revert-buffer', `normal-mode', switching
    ;; between markdown-mode and gfm-mode) wipes buffer-local variables,
    ;; including impatient-mode's `imp--idle-timer', but leaves the repeating
    ;; idle timer running. Once the buffer is killed, that timer fails with
    ;; "Selecting deleted buffer" whenever Emacs is idle. So turn impatient-mode
    ;; off properly before the mode changes.
    (defun arthur/imp--off-before-mode-change ()
      "Turn off impatient-mode before the major mode resets its local state."
      (when (bound-and-true-p impatient-mode)
        (impatient-mode -1)))
    (add-hook 'change-major-mode-hook #'arthur/imp--off-before-mode-change)

    (defun arthur/markdown-live-preview ()
      "Toggle a live browser preview of this buffer, using impatient-mode."
      (interactive)
      (require 'impatient-mode)
      (if impatient-mode
          (impatient-mode -1)
        (imp-visit-buffer)))

    (with-eval-after-load 'markdown-mode
      (define-key markdown-mode-map (kbd "C-c C-c l") #'arthur/markdown-live-preview))))

;; Enable syntax highlighting for math LaTeX fragments
(setq-default markdown-enable-math t)


(provide 'init-markdown)
;;; init-markdown.el ends here
