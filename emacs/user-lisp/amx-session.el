;;; amx-session.el --- Agent lifecycle over ordinary tmux -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT

(require 'amx-store)
(require 'amx-context)

(defcustom amx-tmux-program "tmux" "Tmux executable." :type 'string :group 'amx)
(defcustom amx-tmux-socket "amx-emacs" "Private tmux socket name." :type 'string :group 'amx)
(defcustom amx-emacs-program (expand-file-name invocation-name invocation-directory)
  "Emacs executable used by detached event hooks." :type 'file :group 'amx)
(defcustom amx-agent-vendor "codex" "Agent used for new tasks."
  :type '(choice (const "codex") (const "claude") (const "agy")) :group 'amx)
(defcustom amx-agent-model nil "Optional model for new tasks." :type '(choice (const nil) string) :group 'amx)
(defcustom amx-agent-permission nil "Vendor-specific permission mode for new tasks."
  :type '(choice (const nil) string) :group 'amx)
(defcustom amx-agent-effort nil "Optional reasoning effort for new tasks." :type '(choice (const nil) string) :group 'amx)
(defcustom amx-use-worktrees t "Create a Git worktree for each new task when HEAD exists."
  :type 'boolean :group 'amx)
(defconst amx-session--hook-file
  (expand-file-name "amx-hook.el" (file-name-directory (or load-file-name buffer-file-name))))

(cl-defun amx-session--run (argv &key input allow-failure (directory default-directory))
  "Run literal ARGV with optional INPUT and a bounded wait.
Only management commands use Lisp pipes.  Agent PTY I/O belongs to tmux
and tterm's native runtime.  Return (EXIT-CODE . OUTPUT)."
  (let ((default-directory directory) process
        (output (generate-new-buffer " *amx-command*"))
        (errors (generate-new-buffer " *amx-errors*")))
    (unwind-protect
        (progn
          (setq process (make-process :name "amx-command" :buffer output :stderr errors
                                      :command argv :connection-type 'pipe :coding 'utf-8-unix :noquery t :sentinel #'ignore))
          (when-let* ((stderr-process (get-buffer-process errors)))
            (set-process-sentinel stderr-process #'ignore))
          (when input (process-send-string process input))
          (when (process-live-p process)
            (condition-case err (process-send-eof process)
              (error (when (process-live-p process) (signal (car err) (cdr err))))))
          (let ((deadline (+ (float-time) 30)))
            (while (and (process-live-p process) (< (float-time) deadline))
              (accept-process-output process 0.05))
            (when (process-live-p process) (error "Command timed out: %s" (car argv))))
          (let ((code (process-exit-status process))
                (text (with-current-buffer output (buffer-string)))
                (error-text (with-current-buffer errors (buffer-string))))
            (unless (or (zerop code) allow-failure)
              (error "%s: %s" (file-name-nondirectory (car argv)) (string-trim (concat text error-text))))
            (cons code text)))
      (when (and process (process-live-p process)) (delete-process process))
      (kill-buffer output) (kill-buffer errors))))

(defun amx-session--tmux (task args &optional allow-failure input)
  "Run tmux ARGS on TASK's socket."
  (amx-session--run (append (list amx-tmux-program "-L" (or (plist-get task :socket) amx-tmux-socket)) args)
                    :input input :allow-failure allow-failure))

(defun amx-session--git (directory args &optional allow-failure)
  "Run Git ARGS in DIRECTORY."
  (amx-session--run (append (list "git" "-C" directory) args) :allow-failure allow-failure))

(defun amx-session--uuid ()
  "Return a UUID-shaped random Claude conversation ID."
  (let ((token (concat (amx-store--token) (substring (amx-store--token) 0 8))))
    (format "%s-%s-4%s-a%s-%s" (substring token 0 8) (substring token 8 12)
            (substring token 13 16) (substring token 17 20) (substring token 20 32))))

(defun amx-session--agy-hooks (task hook)
  "Merge an AMX observer into TASK's workspace hooks, preserving other keys.
The observer runs only in an AMX-managed process and never approves tools.
AGY has no invocation-local hooks flag; its documented workspace file is
the scope of this integration.  Global AGY configuration is untouched."
  (let* ((file (expand-file-name ".agents/hooks.json" (plist-get task :cwd)))
         (config (if (file-exists-p file) (amx-store--read file t) nil))
         (key :amx-observer)
         (existing (plist-get config key))
         (definition (list :description "AMX managed-session status observer")))
    (when (and existing (not (equal (plist-get existing :description) (plist-get definition :description))))
      (error "Workspace already has a different amx-observer hook"))
    (dolist (event '("PreInvocation" "PostToolUse" "Stop"))
      (let ((command (concat "if [ -n \"${AMX_TASK_ID:-}\" ] && [ -n \"${AMX_GENERATION:-}\" ]; then "
                             "AMX_HOOK_EVENT=" (shell-quote-argument event) " " hook "; fi")))
        (setq definition (plist-put definition (intern (concat ":" event))
             (if (equal event "PostToolUse")
                 (vector (list :matcher ".*" :hooks (vector (list :type "command" :command command :timeout 30))))
               (vector (list :type "command" :command command :timeout 30)))))))
    (amx-store--write file (plist-put config key definition))
    file))

(defun amx-session--argv (task prompt &optional resume fork)
  "Construct TASK's vendor invocation for PROMPT, RESUME and FORK.
Hook settings are invocation-local.  Existing user configuration and hook
trust decisions are respected.  No blanket permission or trust bypass."
  (let* ((vendor (plist-get task :vendor))
         (program (or (and (equal vendor "command") (elt (plist-get task :command) 0))
                      (executable-find vendor)))
         (hook (mapconcat #'shell-quote-argument
                          (list amx-emacs-program "-Q" "--batch" "-l" amx-session--hook-file "-f" "amx-hook-run") " "))
         (events '("SessionStart" "UserPromptSubmit" "PreToolUse" "PostToolUse" "Stop"))
         (model (plist-get task :model)) (permission (plist-get task :permission))
         (effort (plist-get task :effort)) argv)
    (unless program (error "Executable not found: %s" vendor))
    (pcase vendor
      ("command" (setq argv (append (plist-get task :command) nil)))
      ("claude"
       (let ((settings (expand-file-name "claude-settings.json" (amx-store--directory (plist-get task :id)))) hooks)
         (dolist (event (append events '("PermissionRequest" "Notification" "StopFailure")))
           (setq hooks (plist-put hooks (intern (concat ":" event))
                                  (vector (list :hooks (vector (list :type "command" :command hook :timeout 30)))))))
         (amx-store--write settings (list :hooks hooks))
         (setq argv (list program "--settings" settings))
         (setq argv (append argv (if resume (append (list "--resume" resume) (when fork '("--fork-session")))
                                  (list "--session-id" (plist-get task :session_id))))))
       (when permission (setq argv (append argv (list "--permission-mode" permission))))
       (when effort (setq argv (append argv (list "--effort" effort)))))
      ("codex"
       (setq argv (list program "--no-daemon"))
       (dolist (event events)
         (setq argv (append argv (list "-c" (format "hooks.%s=[{hooks=[{type=\"command\",command=%s,timeout=30}]}]"
                                                   event (json-serialize hook))))))
       (when permission (setq argv (append argv (list "--sandbox" permission))))
       (when effort (setq argv (append argv (list "-c" (concat "model_reasoning_effort=" (json-serialize effort))))))
       (when resume (setq argv (append argv (list (if fork "fork" "resume") resume)))))
      ("agy"
       (when fork (user-error "AGY forks use /fork in the attached terminal"))
       (unless (or (null permission) (member permission '("accept-edits" "plan")))
         (user-error "AGY mode must be accept-edits or plan"))
       (amx-session--agy-hooks task hook)
       (setq argv (list program "--log-file" (expand-file-name
                     (concat "agy-" (plist-get task :generation) ".log") (amx-store--directory (plist-get task :id)))))
       (when resume (setq argv (append argv (list "--conversation" resume))))
       (when permission (setq argv (append argv (list "--mode" permission))))
       (when effort (setq argv (append argv (list "--effort" effort)))))
      (_ (error "Unknown agent: %s" vendor)))
    (unless (equal vendor "command")
      (when model (setq argv (append argv (list "--model" model))))
      (when (and prompt (not (string-empty-p prompt)))
        (setq argv (append argv (list (if (equal vendor "agy") "--prompt-interactive" "--") prompt)))))
    argv))

(defun amx-session--launch (task argv)
  "Launch ARGV in TASK's durable session.
Configure ownership and exit retention before replacing the temporary
sleep process, so even an immediately exiting agent has a recorded exit."
  (let* ((id (plist-get task :id)) (session (plist-get task :session))
         (pane (string-trim (cdr (amx-session--tmux task
                  (list "new-session" "-d" "-x" "120" "-y" "36" "-s" session
                        "-c" (plist-get task :cwd) "-P" "-F" "#{pane_id}" "/bin/sleep" "60"))))))
    (setq task (plist-put task :pane pane))
    (amx-store-save task)
    (amx-session--tmux task (list "set-option" "-t" session "@amx-id" id
                                  ";" "set-option" "-t" session "@amx-generation" (plist-get task :generation)
                                  ";" "set-option" "-w" "-t" pane "remain-on-exit" "on"))
    (amx-session--tmux task
      (append (list "respawn-pane" "-k" "-t" pane "-c" (plist-get task :cwd)
                    "-e" (concat "AMX_STATE_DIRECTORY=" (expand-file-name amx-state-directory))
                    "-e" (concat "AMX_TASK_ID=" id)
                    "-e" (concat "AMX_GENERATION=" (plist-get task :generation))) argv))
    task))

(cl-defun amx-session-new (prompt directory &key (vendor amx-agent-vendor) command
                                (worktree amx-use-worktrees) (model amx-agent-model)
                                (permission amx-agent-permission) (effort amx-agent-effort)
                                resume fork contexts)
  "Create a durable agent for PROMPT in DIRECTORY.
COMMAND is literal argv for integration tests or custom agent adapters."
  (when (string-empty-p (string-trim prompt)) (user-error "Enter a task"))
  (when (file-remote-p directory) (user-error "Select a local project directory"))
  (unless (file-directory-p directory) (user-error "Directory does not exist: %s" directory))
  (unless (string-match-p "\\`[a-zA-Z0-9_-]+\\'" amx-tmux-socket) (error "Invalid tmux socket"))
  (let* ((directory (expand-file-name directory))
         (slug (substring (replace-regexp-in-string "[^a-z0-9]+" "-" (downcase (string-trim prompt)))
                          0 (min 36 (length (replace-regexp-in-string "[^a-z0-9]+" "-" (downcase (string-trim prompt)))))))
         (id (concat "task-" slug "-" (substring (amx-store--token) 0 8)))
         (repo-output (amx-session--git directory '("rev-parse" "--show-toplevel") t))
         (project (if (zerop (car repo-output)) (string-trim (cdr repo-output)) directory))
         (base-output (amx-session--git directory '("rev-parse" "--verify" "HEAD") t))
         (base (when (zerop (car base-output)) (string-trim (cdr base-output))))
         (cwd directory) branch
         (task (list :id id :title (car (split-string prompt "\n")) :prompt prompt :vendor vendor
                     :project project :cwd cwd :base base :socket amx-tmux-socket :session (concat "amx-" id)
                     :generation (amx-store--token) :created (float-time) :state "starting"
                     :summary "Starting" :model model :permission permission :effort effort
                     :command (vconcat command) :session_id (or resume (when (equal vendor "claude") (amx-session--uuid))))))
    (when (and base worktree)
      (setq cwd (expand-file-name (concat "worktrees/" id) amx-state-directory) branch (concat "amx/" id))
      (make-directory (file-name-directory cwd) t)
      (amx-session--git project (list "worktree" "add" "-b" branch cwd base))
      (setq task (plist-put task :cwd cwd) task (plist-put task :worktree cwd) task (plist-put task :branch branch)))
    (amx-store-save task)
    (condition-case err
        (let ((stored (when (length> contexts 0) (amx-context-store task contexts))))
          (when stored (setq task (car stored) prompt (amx-context-prompt prompt (cdr stored))))
          (amx-session--launch task (amx-session--argv task prompt resume fork)))
      (error
       (setq task (plist-put (amx-store-read id) :state "failed"))
       (setq task (plist-put task :summary (error-message-string err)))
       (amx-store-save task) (signal (car err) (cdr err))))))

(defun amx-session--pane (task)
  "Return TASK's pane evidence only when session, ID and generation match."
  (let* ((result (amx-session--tmux task
                   '("list-panes" "-a" "-F" "#{pane_id}\t#{session_name}\t#{@amx-id}\t#{@amx-generation}\t#{pane_dead}\t#{pane_dead_status}") t))
         (rows (split-string (cdr result) "\n" t)))
    (cl-find-if (lambda (row)
                  (and (equal (nth 0 row) (plist-get task :pane))
                       (equal (nth 1 row) (plist-get task :session))
                       (equal (nth 2 row) (plist-get task :id))
                       (equal (nth 3 row) (plist-get task :generation))))
                (mapcar (lambda (row) (split-string row "\t")) rows))))

(defun amx-session-capture (task)
  "Return visible text only from the pane owned by TASK."
  (when (amx-session--pane task)
    (cdr (amx-session--tmux task (list "capture-pane" "-p" "-J" "-t" (plist-get task :pane)) t))))

(defun amx-session--screen-question (vendor text)
  "Recognize a numbered VENDOR menu in current visible TEXT.
Return an exact fingerprint so a changed prompt cannot receive an old answer."
  (let* ((lines (split-string (string-trim-right (or text "")) "\n"))
         (floor (mapconcat #'identity (last lines (min 24 (length lines))) "\n"))
         (case-fold-search t) choices marked)
    ;; AGY's workspace dialog is unnumbered; preserve its actual order.
    (when (and (equal vendor "agy") (string-match-p "accessing workspace:" floor)
               (string-match-p "do you trust the contents of this project\\?" floor)
               (string-match-p "enter confirm" floor))
      (let ((index 0))
        (dolist (line (split-string floor "\n"))
          (when (string-match "^[[:space:]]*\\([›❯>]?[[:space:]]*\\)\\(No, exit\\|Yes, I trust this folder\\)[[:space:]]*$" line)
            (setq index (1+ index))
            (let ((label (match-string 2 line)) (selected (string-match-p "[›❯>]" (match-string 1 line))))
              (push (list :value (number-to-string index) :label label) choices)
              (when selected (setq marked (number-to-string index))))))))
    ;; Claude 2.1.291's workspace dialog has no numbers.  Accept only its
    ;; exact choices together with the current workspace/confirm chrome.
    (when (and (equal vendor "claude") (string-match-p "accessing workspace:" floor)
               (string-match-p "enter to confirm" floor)
               (string-match-p "no, exit" floor) (string-match-p "yes, i trust this folder" floor))
      (dolist (line (split-string floor "\n"))
        (when (string-match "^[[:space:]]*\\([›❯>]?[[:space:]]*\\)\\(No, exit\\|Yes, I trust this folder\\)[[:space:]]*$" line)
          (let ((value (if (equal (downcase (match-string 2 line)) "no, exit") "1" "2"))
                (label (match-string 2 line)) (selected (string-match-p "[›❯>]" (match-string 1 line))))
            (push (list :value value :label label) choices)
            (when selected (setq marked value))))))
    (when (pcase vendor
            ("agy" (and (string-match-p "do you trust the contents of this project\\?" floor)
                        (string-match-p "yes, i trust this folder" floor)))
            ("claude" (or (and (string-match-p "do you want to proceed\\?" floor)
                               (string-match-p "esc to cancel\\|yes" floor))
                          (and (string-match-p "trust this folder" floor) (string-match-p "yes" floor))))
            ("codex" (or (and (string-match-p "press enter to confirm" floor) (string-match-p "yes, proceed" floor))
                         (and (string-match-p "trust this folder\\?" floor) (string-match-p "trust and continue" floor))
                         (and (string-match-p "hooks need review" floor) (string-match-p "trust all" floor)))))
      (dolist (line (split-string floor "\n"))
        (when (string-match "^[[:space:]]*\\([›❯>]?[[:space:]]*\\)\\([0-9]+\\)[.)][[:space:]]+\\(.+\\)$" line)
          (let ((value (match-string 2 line)) (label (match-string 3 line))
                (selected (string-match-p "[›❯>]" (match-string 1 line))))
            (push (list :value value :label label) choices)
            (when selected (setq marked value)))))
      (when (and choices marked)
        (list :text floor :choices (nreverse choices) :marked marked
              :fingerprint (secure-hash 'sha256 floor))))))

(defun amx-session-status (task)
  "Reconcile TASK's hooks with durable pane ownership and exit evidence."
  (let* ((result (amx-store-observe task)) (pane (amx-session--pane task))
         (alive (and pane (equal (nth 4 pane) "0"))))
    (setq result (plist-put result :alive alive))
    (cond
     ((equal (plist-get task :state) "stopped") nil)
     ((and pane (not alive))
      (setq result (plist-put result :exit_code (string-to-number (or (nth 5 pane) "1"))))
      (setq result (plist-put result :state (if (zerop (plist-get result :exit_code)) "done" "failed")))
      (setq result (plist-put result :summary (format "Exited (%s)" (plist-get result :exit_code)))))
     ((not pane)
      (unless (equal (plist-get task :state) "failed")
        (setq result (plist-put result :state "stopped"))
        (setq result (plist-put result :summary "Session is gone"))))
     (t
      (when-let* ((question (amx-session--screen-question (plist-get task :vendor) (amx-session-capture task))))
        (setq result (plist-put result :state "waiting"))
        (setq result (plist-put result :menu question))
        (setq result (plist-put result :summary "Agent needs input")))))
    result))

(defun amx-session-list ()
  "Return reconciled, unarchived tasks."
  (mapcar #'amx-session-status (cl-remove-if (lambda (task) (plist-get task :archived)) (amx-store-list))))

(defun amx-session-send (id text &optional contexts)
  "Paste literal TEXT to ID, resuming a parked conversation if necessary."
  (when (string-empty-p (string-trim text)) (user-error "Enter a message"))
  (let* ((task (amx-session-status (amx-store-read id)))
         (buffer (concat "amx-" (amx-store--token))))
    (when (equal (plist-get task :state) "waiting") (user-error "Answer or attach to the active question first"))
    (unless (or (plist-get task :alive) (plist-get task :session_id)
                (equal (plist-get task :vendor) "command"))
      (user-error "No native conversation ID recorded for this agent"))
    (when (length> contexts 0)
      (let ((stored (amx-context-store task contexts)))
        (setq task (car stored) text (amx-context-prompt text (cdr stored)))))
    (if (not (plist-get task :alive))
        (amx-session-resume id text)
      (unless (amx-session--pane task) (user-error "The agent session changed"))
      (unwind-protect
          (progn
            (amx-session--tmux task (list "load-buffer" "-b" buffer "-") nil text)
            ;; Persist before Enter: the agent may acknowledge immediately.
            (amx-store-event id (plist-get task :generation) "submitted" (list :text text))
            (amx-session--tmux task (list "paste-buffer" "-p" "-r" "-d" "-b" buffer "-t" (plist-get task :pane)
                                          ";" "send-keys" "-t" (plist-get task :pane) "Enter")))
        (amx-session--tmux task (list "delete-buffer" "-b" buffer) t))
      (amx-session-status task))))

(defun amx-session-answer (id fingerprint value)
  "Answer only ID's still-current menu FINGERPRINT with VALUE."
  (let* ((task (amx-session-status (amx-store-read id))) (menu (plist-get task :menu))
         (choices (plist-get menu :choices))
         (index (cl-position value choices :test #'equal :key (lambda (choice) (plist-get choice :value))))
         (current (cl-position (plist-get menu :marked) choices :test #'equal :key (lambda (choice) (plist-get choice :value)))))
    (unless (and menu (equal fingerprint (plist-get menu :fingerprint)) index current (plist-get task :alive))
      (user-error "The question changed; reopen its card"))
    (let ((delta (- index current)))
      (when (/= delta 0)
        (amx-session--tmux task (list "send-keys" "-t" (plist-get task :pane) "-N" (number-to-string (abs delta))
                                      (if (> delta 0) "Down" "Up")))))
    (amx-session--tmux task (list "send-keys" "-t" (plist-get task :pane) "Enter"))
    (amx-store-event id (plist-get task :generation) "answered" (list :value value))))

(defun amx-session-stop (id)
  "Explicitly stop ID.  Closing an attached tterm buffer never calls this."
  (let* ((task (amx-store-read id)) (owned (amx-session--pane task)))
    (setq task (plist-put task :state "stopped") task (plist-put task :summary "Stopped"))
    (amx-store-save task)
    (when owned (amx-session--tmux task (list "kill-session" "-t" (plist-get task :session))))
    task))

(defun amx-session-resume (id &optional prompt)
  "Resume ID's native vendor conversation with PROMPT."
  (let* ((task (amx-session-status (amx-store-read id))) (session-id (plist-get task :session_id)))
    (when (plist-get task :alive) (user-error "Agent is already attached to a live session"))
    (unless (or session-id (equal (plist-get task :vendor) "command"))
      (user-error "No native conversation ID recorded for this agent"))
    (when (amx-session--pane task) (amx-session--tmux task (list "kill-session" "-t" (plist-get task :session))))
    (setq task (plist-put task :generation (amx-store--token)) task (plist-put task :state "starting"))
    (setq task (plist-put task :result nil) task (plist-put task :summary "Resuming"))
    (amx-store-save task)
    (amx-session--launch task (amx-session--argv task prompt session-id))))

(defun amx-session-diff (task)
  "Show tracked, committed and untracked changes since TASK's starting HEAD."
  (let ((cwd (plist-get task :cwd)) (base (plist-get task :base)))
    (if (not base) "This task has no Git starting commit.\n"
      (let ((text (cdr (amx-session--git cwd (list "diff" "--no-ext-diff" base "--"))))
            (untracked (split-string (cdr (amx-session--git cwd '("ls-files" "--others" "--exclude-standard" "-z"))) "\0" t)))
        (dolist (file untracked)
          (setq text (concat text (cdr (amx-session--git cwd (list "diff" "--no-ext-diff" "--no-index" "--" "/dev/null" file) t)))))
        (if (string-empty-p text) "No changes since the task started.\n" text)))))

(provide 'amx-session)
;;; amx-session.el ends here
