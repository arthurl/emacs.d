;;; init-exec-path.el --- Set up exec-path to help Emacs find programs  -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(require-package 'exec-path-from-shell)

(with-eval-after-load 'exec-path-from-shell
  (dolist (var '("SSH_AUTH_SOCK" "SSH_AGENT_PID" "GPG_AGENT_INFO" "LANG" "LC_CTYPE" "NIX_SSL_CERT_FILE" "NIX_PATH"))
    (add-to-list 'exec-path-from-shell-variables var)))


(when (or (memq window-system '(mac ns x pgtk))
          (unless (memq system-type '(ms-dos windows-nt))
            (daemonp)))
  (exec-path-from-shell-initialize))

;; On Windows `exec-suffixes' is (".exe" ".com" ".bat" ".cmd" ".btm" ""), and
;; `executable-find' with REMOTE applies it on the remote host too: every
;; candidate costs one TRAMP round trip per suffix per remote PATH dir. Remote
;; hosts here are Unix, so only try the bare name there.
(when (eq system-type 'windows-nt)
  (define-advice executable-find (:around (orig command &optional remote) unix-remote)
    (let ((exec-suffixes (if (and remote (file-remote-p default-directory))
                             '("")
                           exec-suffixes)))
      (funcall orig command remote))))

(provide 'init-exec-path)
;;; init-exec-path.el ends here
