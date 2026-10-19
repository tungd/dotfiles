;;; amx-worker.el --- Batch worker for slow management actions -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'amx-session)

(defun amx-worker-main ()
  "Dispatch a JSON request on stdin; print a single JSON response."
  (let* ((request (amx-store--read "/dev/stdin"))
         (amx-state-directory (plist-get request :root))
         (amx-tmux-program (plist-get request :tmux))
         (amx-tmux-socket (plist-get request :socket))
         (amx-emacs-program (plist-get request :emacs))
         (options (plist-get request :options))
         (action (plist-get request :action))
         (id (plist-get request :id)) value)
    (setq value
          (pcase action
            ("new" (amx-session-new (plist-get request :text) (plist-get request :cwd)
                     :vendor (plist-get options :vendor) :model (plist-get options :model)
                     :permission (plist-get options :permission) :effort (plist-get options :effort)
                     :worktree (plist-get options :worktree) :contexts (plist-get request :context)
                     :resume (plist-get options :resume) :fork (plist-get options :fork)))
            ("send" (amx-session-send id (plist-get request :text) (plist-get request :context)))
            ("resume" (amx-session-resume id (plist-get request :text)))
            ("stop" (amx-session-stop id))
            ("diff" (list :text (amx-session-diff (amx-store-read id))))
            (_ (error "Unknown action: %s" action))))
    (princ (json-serialize (list :ok t :value value) :null-object nil :false-object :false))))

(defun amx-worker-run ()
  "Batch entry point."
  (condition-case err (amx-worker-main)
    (error (princ (json-serialize (list :error (error-message-string err)))) (kill-emacs 1))))
(provide 'amx-worker)
;;; amx-worker.el ends here
