;;; amx-hook.el --- Detached hook recorder, run with emacs --batch -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT

(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'amx-store)

(defun amx-hook-main ()
  "Record the JSON on standard input without requiring a running GUI Emacs.
Never emit agent context or grant permissions.  Permissions remain under
the agent's native UI until the person answers from AMX or its terminal."
  (let* ((amx-state-directory (or (getenv "AMX_STATE_DIRECTORY") amx-state-directory))
         (id (getenv "AMX_TASK_ID"))
         (generation (getenv "AMX_GENERATION"))
         (payload (with-temp-buffer
                    (insert-file-contents "/dev/stdin")
                    (json-parse-buffer :object-type 'plist :array-type 'array
                                       :null-object nil :false-object nil))))
    (unless (and id generation) (error "Not a managed AMX agent"))
    (let ((kind (or (plist-get payload :hook_event_name) (getenv "AMX_HOOK_EVENT"))))
      (when (plist-get payload :conversationId)
        (setq payload (plist-put payload :session_id (plist-get payload :conversationId)))
        (setq payload (plist-put payload :transcript_path (plist-get payload :transcriptPath)))
        (setq payload (plist-put payload :tool_name (plist-get (plist-get payload :toolCall) :name)))
        (setq kind (pcase kind ("PreInvocation" "UserPromptSubmit") ("Stop" "AGYStop") (_ kind))))
      (amx-store-event id generation kind payload)
      ;; AGY observers return inert JSON, not model context or permissions.
      (when (getenv "AMX_HOOK_EVENT") (princ "{}")))))

(defun amx-hook-run ()
  "Batch entry point."
  (condition-case err (amx-hook-main)
    (error (message "AMX hook: %s" (error-message-string err)) (kill-emacs 1))))

(provide 'amx-hook)
;;; amx-hook.el ends here
