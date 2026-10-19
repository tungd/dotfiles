;;; amx-store.el --- Durable agent records and hook events -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;; Package-Requires: ((emacs "29.1"))

(require 'cl-lib)
(require 'json)
(require 'subr-x)

(defgroup amx nil "Coding agents with an AMX overview." :group 'tools)
(defcustom amx-state-directory
  (expand-file-name "amx-emacs/" (or (getenv "XDG_STATE_HOME") "~/.local/state/"))
  "Directory for task records and immutable hook events."
  :type 'directory :group 'amx)

(defun amx-store--token ()
  "Return an unpredictable filesystem-safe token."
  (substring (secure-hash 'sha256 (format "%S-%S-%S" (current-time) (random) (emacs-pid))) 0 24))

(defun amx-store--directory (id)
  "Return the directory for task ID, checking its shape."
  (unless (string-match-p "\\`[a-z0-9][a-z0-9-]*\\'" id)
    (error "Invalid task ID: %s" id))
  (expand-file-name (concat "agents/" id "/") amx-state-directory))

(defun amx-store--read (file &optional preserve-false)
  "Read JSON from FILE.  PRESERVE-FALSE keeps foreign configuration booleans."
  (with-temp-buffer
    (insert-file-contents file)
    (json-parse-buffer :object-type 'plist :array-type 'array
                       :null-object nil :false-object (if preserve-false :false nil))))

(defun amx-store--write (file value)
  "Atomically replace FILE with JSON VALUE, private to its owner."
  (let* ((directory (file-name-directory file)) (mode (file-modes file)) temporary)
    (unless (file-directory-p directory)
      (make-directory directory t)
      (set-file-modes directory #o700))
    (setq temporary (make-temp-file (expand-file-name ".write-" directory)))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region (json-serialize value :null-object nil :false-object :false)
                          nil temporary nil 'silent))
          (set-file-modes temporary (or mode #o600))
          (rename-file temporary file t))
      (when (file-exists-p temporary) (delete-file temporary)))))

(defun amx-store-read (id)
  "Read the persistent task ID."
  (amx-store--read (expand-file-name "task.json" (amx-store--directory id))))

(defun amx-store-save (task)
  "Save TASK's lifecycle and launch policy.  Hooks never modify this file."
  (amx-store--write (expand-file-name "task.json" (amx-store--directory (plist-get task :id))) task)
  task)

(defun amx-store-list ()
  "Read saved tasks.  A damaged record cannot hide other tasks."
  (let ((directory (expand-file-name "agents/" amx-state-directory)) tasks)
    (when (file-directory-p directory)
      (dolist (file (directory-files directory t "\\`[^.]"))
        (when (file-exists-p (expand-file-name "task.json" file))
          (condition-case err
              (push (amx-store--read (expand-file-name "task.json" file)) tasks)
            (error (message "AMX: cannot read %s: %s" file (error-message-string err)))))))
    (sort tasks (lambda (a b) (> (plist-get a :created) (plist-get b :created))))))

(defun amx-store-event (id generation kind payload)
  "Write an independent KIND event for ID and GENERATION with PAYLOAD.
Each writer owns a different file, so detached hooks need neither an Emacs
server nor a shared read-modify-write lock.  Interrupted temporary files
are ignored.  Event files also retain the evidence for displayed states."
  (let* ((directory (expand-file-name "events/" (amx-store--directory id)))
         (time (float-time))
         (file (expand-file-name (format "%020.6f-%s.json" time (amx-store--token)) directory)))
    (amx-store--write file (list :generation generation :kind kind :time time :payload payload))
    file))

(defun amx-store-events (task)
  "Read TASK's current generation of events in timestamp order."
  (let ((directory (expand-file-name "events/" (amx-store--directory (plist-get task :id)))) events)
    (when (file-directory-p directory)
      (dolist (file (directory-files directory t "\\.json\\'"))
        (condition-case nil
            (let ((event (amx-store--read file)))
              (when (equal (plist-get event :generation) (plist-get task :generation))
                (push event events)))
          (error nil))))
    (nreverse events)))

(defun amx-store-observe (task)
  "Fold recorded evidence into a copy of TASK.
Silence never implies completion.  Stop from an older run or before a
submitted prompt is acknowledged cannot mark the new turn ready."
  (let ((result (copy-sequence task)) awaiting turn)
    (unless (equal (plist-get task :state) "stopped")
      (dolist (event (amx-store-events task))
        (let ((payload (plist-get event :payload)) (kind (plist-get event :kind)))
          (dolist (key '(:session_id :transcript_path))
            (when (plist-get payload key)
              (setq result (plist-put result key (plist-get payload key)))))
          (setq result (plist-put result :updated (plist-get event :time)))
          (pcase kind
            ("submitted"
             (setq awaiting t result (plist-put result :state "working"))
             (setq result (plist-put result :result nil))
             (setq result (plist-put result :summary "Message submitted")))
            ("UserPromptSubmit"
             (setq awaiting nil turn (plist-get payload :turn_id))
             (setq result (plist-put result :state "working"))
             (setq result (plist-put result :result nil))
             (setq result (plist-put result :question nil))
             (setq result (plist-put result :summary "Working")))
            ("SessionStart" (setq result (plist-put result :summary "Agent started")))
            ((or "PreToolUse" "PostToolUse")
             (setq result (plist-put result :state "working"))
             (setq result (plist-put result :question nil))
             (setq result (plist-put result :summary (concat "Running " (or (plist-get payload :tool_name) "tool")))))
            ("PermissionRequest"
             (setq result (plist-put result :state "waiting"))
             (setq result (plist-put result :summary "Permission requested"))
             (setq result (plist-put result :question payload)))
            ("Notification"
             (when (member (plist-get payload :notification_type) '("permission_prompt" "elicitation_dialog"))
               (setq result (plist-put result :state "waiting"))
               (setq result (plist-put result :summary (or (plist-get payload :message) "Agent needs input")))))
            ("answered"
             (setq result (plist-put result :state "working"))
             (setq result (plist-put result :question nil)))
            ("Stop"
             (when (and (not awaiting)
                        (or (not turn) (not (plist-get payload :turn_id))
                            (equal turn (plist-get payload :turn_id))))
               (setq result (plist-put result :state "idle"))
               (setq result (plist-put result :question nil))
               (setq result (plist-put result :summary "Ready for review"))
               (setq result (plist-put result :result (plist-get payload :last_assistant_message)))))
            ("StopFailure"
             (setq result (plist-put result :state "failed"))
             (setq result (plist-put result :summary (or (plist-get payload :error) "Agent failed"))))
            ("AGYStop"
             (cond
              ((or (equal (plist-get payload :terminationReason) "error")
                   (not (string-empty-p (or (plist-get payload :error) ""))))
               (setq result (plist-put result :state "failed"))
               (setq result (plist-put result :summary (or (plist-get payload :error) "AGY execution failed"))))
              ((and (plist-get payload :fullyIdle) (not awaiting))
               (setq result (plist-put result :state "idle"))
               (setq result (plist-put result :question nil))
               (setq result (plist-put result :summary "Ready for review")))
              (t
               (setq result (plist-put result :state "working"))
               (setq result (plist-put result :summary "Background tasks running")))))))))
    result))

(provide 'amx-store)
;;; amx-store.el ends here
