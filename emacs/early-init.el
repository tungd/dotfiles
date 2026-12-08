;;; early-init.el --- Early startup configuration -*- lexical-binding: t; -*-

;; Finder launches with a system PATH. Native compilation can start before
;; init.el finishes loading, and its workers need the MacPorts toolchain.
(defconst td/extra-exec-path
  '("/opt/local/bin"
    "/opt/local/sbin"
    "/usr/local/bin"
    "~/Library/Python/3.14/bin"
    "~/Library/pnpm/bin"
    "~/.local/bin"
    "~/.opam/default/bin"
    "~/.claude/local")
  "Stable executable directories to prepend to Emacs process search paths.")

(let ((extra-exec-path
       (delq nil
             (mapcar (lambda (path)
                       (let ((expanded (directory-file-name
                                        (expand-file-name path))))
                         (when (file-directory-p expanded) expanded)))
                     td/extra-exec-path))))
  (setq exec-path (delete-dups (append extra-exec-path exec-path)))
  (setenv "PATH"
          (mapconcat #'identity
                     (delete-dups
                      (append extra-exec-path
                              (split-string (or (getenv "PATH") "") path-separator t)))
                     path-separator)))

(defun td/early-frame-parameter (parameter value)
  "Set PARAMETER to VALUE for the initial and future frames."
  (setq initial-frame-alist
        (cons (cons parameter value)
              (assq-delete-all parameter initial-frame-alist))
        default-frame-alist
        (cons (cons parameter value)
              (assq-delete-all parameter default-frame-alist))))

(td/early-frame-parameter 'tool-bar-lines 0)

(when (fboundp 'tool-bar-mode)
  (tool-bar-mode -1))

;;; early-init.el ends here
