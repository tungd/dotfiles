;;; amx.el --- AMX-style coding agent workspace -*- lexical-binding: t; -*-
;; Copyright (C) 2026
;; SPDX-License-Identifier: MIT
;; Version: 0.3.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, processes

;;; Commentary:
;; AMX interaction model, implemented independently in Emacs Lisp.  Agent
;; sessions survive closing the terminal and exiting Emacs.  The main view remains
;; a compact list; a bottom card and composer expose the selected task.

;;; Code:
(require 'amx-session)
(require 'button)
(require 'hl-line)
(require 'project)

(declare-function term-char-mode "term" ())
(defvar term-raw-map)
(defconst amx--worker-file (expand-file-name "amx-worker.el" (file-name-directory amx-session--hook-file)))
(defvar amx--timer nil)
(defvar amx--tasks nil)
(defvar amx--busy nil)
(defvar amx--refreshing nil)
(defvar amx--error nil)
(defvar amx--card-id nil)
(defvar amx--card-kind 'conversation)
(defvar amx--group-axis 'state)
(defvar amx--project-filter nil)
(defvar amx--drafts (make-hash-table :test #'equal))
(defvar amx--project-directory nil)
(defvar amx--draft-contexts (make-hash-table :test #'equal))
(defvar-local amx--compose-contexts nil)
(defvar-local amx--compose-target nil)
(defvar-local amx--compose-directory nil)
(defvar-local amx--compose-worktree nil)
(defvar-local amx--attachment-id nil)

(defface amx-heading '((t :inherit font-lock-function-name-face :weight bold)) "Group heading." :group 'amx)
(defface amx-working '((t :inherit font-lock-keyword-face)) "Working agent." :group 'amx)
(defface amx-waiting '((t :inherit warning :weight bold)) "Agent waiting for input." :group 'amx)
(defface amx-ready '((t :inherit success)) "Reviewable result." :group 'amx)

(defun amx--selected-id ()
  "Return the task at point in the overview."
  (with-current-buffer (get-buffer-create "*AMX*")
    (get-text-property (line-beginning-position) 'amx-id)))

(defun amx--selected ()
  (or (cl-find (amx--selected-id) amx--tasks :test #'equal :key (lambda (task) (plist-get task :id)))
      (user-error "Select an agent row")))

(defun amx--state-label (task)
  (pcase (plist-get task :state)
    ("idle" "Ready") ("waiting" "Input") ("starting" "Starting")
    ("working" "Working") ("done" "Done") ("failed" "Failed") (_ "Stopped")))

(defun amx--group (task)
  (cond ((plist-get task :pinned) "Pinned")
        ((plist-get task :asleep) "Sleeping")
        ((eq amx--group-axis 'project) (abbreviate-file-name (directory-file-name (plist-get task :project))))
        (t (pcase (plist-get task :state)
             ("idle" "Ready for review") ("waiting" "Needs input")
             ((or "working" "starting") "Working") (_ "Completed")))))

(defun amx--face (task)
  (pcase (plist-get task :state)
    ("waiting" 'amx-waiting) ((or "idle" "done") 'amx-ready)
    ("failed" 'error) ((or "working" "starting") 'amx-working) (_ 'shadow)))

(defun amx--fit (text width)
  (truncate-string-to-width (replace-regexp-in-string "[\n\r\t]" " " (or text "")) width nil ?\s t))

(defun amx--render ()
  "Render compact groups without moving the selected task."
  (let* ((id (amx--selected-id)) (buffer (get-buffer-create "*AMX*"))
         (tasks (if amx--project-filter
                    (cl-remove-if-not (lambda (task) (equal (plist-get task :project) amx--project-filter)) amx--tasks)
                  amx--tasks))
         (counts (mapcar (lambda (state) (cl-count state tasks :test #'equal :key (lambda (task) (plist-get task :state))))
                         '("working" "waiting" "idle")))
         groups)
    (with-current-buffer buffer
      (unless (derived-mode-p 'amx-mode) (amx-mode))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize "AMX" 'face 'amx-heading)
                (format "   %d agents   %d working   %d input   %d ready\n\n"
                        (length tasks) (nth 0 counts) (nth 1 counts) (nth 2 counts)))
        (insert (propertize (format "New: %s%s  ·  %s  ·  %s\n"
                                   (capitalize amx-agent-vendor) (if amx-agent-model (concat " / " amx-agent-model) "")
                                   (or amx-agent-permission "agent permissions")
                                   (if amx-use-worktrees "Git worktree" "project directory")) 'face 'shadow))
        (insert-text-button (format "Directory: %s  [P change]\n"
                             (abbreviate-file-name (or amx--project-directory default-directory)))
                            'follow-link t 'action (lambda (_button) (amx-project)))
        (when amx--busy (insert (propertize (concat "\n" amx--busy "…\n") 'face 'amx-working)))
        (when amx--error (insert (propertize (concat "\n" amx--error "\n") 'face 'error)))
        (insert "\n")
        (dolist (task tasks)
          (let* ((name (amx--group task)) (group (assoc name groups)))
            (if group (setcdr group (append (cdr group) (list task)))
              (setq groups (append groups (list (cons name (list task))))))))
        (when (eq amx--group-axis 'state)
          (setq groups (cl-stable-sort groups #'< :key
                       (lambda (group) (or (cl-position (car group) '("Pinned" "Ready for review" "Needs input" "Working" "Completed" "Sleeping") :test #'equal) 99)))))
        (if (null tasks)
            (insert "No agents yet. Press n to write a task.\n")
          (dolist (group groups)
            (insert (propertize (format "%s  %d\n" (car group) (length (cdr group))) 'face 'amx-heading))
            (dolist (task (cdr group))
              (let ((start (point)))
                (insert "  " (propertize (amx--fit (amx--state-label task) 8) 'face (amx--face task)) "  "
                        (amx--fit (plist-get task :title) 32) "  "
                        (propertize (amx--fit (file-name-nondirectory (directory-file-name (plist-get task :project))) 16) 'face 'shadow) "  "
                        (propertize (amx--fit (plist-get task :vendor) 7) 'face 'shadow) "  "
                        (amx--fit (plist-get task :summary) (max 10 (- (window-width) 76))) "\n")
                (add-text-properties start (point) (list 'amx-id (plist-get task :id) 'mouse-face 'highlight))))
            (insert "\n")))
        (goto-char (point-min))
        (when id
          (let ((position (text-property-any (point-min) (point-max) 'amx-id id)))
            ;; `text-property-any' compares with eq; JSON reads new strings.
            (unless position
              (setq position (cl-loop for pos from (point-min) below (point-max)
                                      when (equal (get-text-property pos 'amx-id) id) return pos)))
            (when position (goto-char position))))
        (unless (amx--selected-id) (amx-next-agent 1))))))

(defun amx-refresh ()
  "Refresh agent evidence; preserve composer input and card scroll."
  (interactive)
  (when (and (get-buffer "*AMX*") (not amx--refreshing) (not (minibufferp (current-buffer))))
    (let ((amx--refreshing t))
    (condition-case err
        (progn (setq amx--tasks (amx-session-list)) (amx--render)
               (when (and amx--card-id (eq amx--card-kind 'conversation)) (amx--render-card)))
      (error (setq amx--error (error-message-string err)) (amx--render))))))

(defun amx-next-agent (&optional direction)
  "Move to next agent row in DIRECTION, skipping group headings."
  (interactive)
  (let ((direction (or direction 1)) (start (point)))
    (forward-line direction)
    (while (and (not (get-text-property (line-beginning-position) 'amx-id))
                (not (if (> direction 0) (eobp) (bobp))))
      (forward-line direction))
    (unless (get-text-property (line-beginning-position) 'amx-id) (goto-char start))
    (when (and amx--card-id (get-text-property (line-beginning-position) 'amx-id))
      (setq amx--card-id (get-text-property (line-beginning-position) 'amx-id) amx--card-kind 'conversation)
      (amx--render-card))))

(defun amx-previous-agent () (interactive) (amx-next-agent -1))

(defun amx--conversation (task)
  "Read recent vendor transcript messages, falling back to pane text."
  (let ((file (plist-get task :transcript_path)) messages)
    (when (and file (file-readable-p file) (not (file-remote-p file)))
      (condition-case nil
          (with-temp-buffer
            (let* ((size (file-attribute-size (file-attributes file))) (start (max 0 (- size 262144))))
              (insert-file-contents file nil start)
              (when (> start 0) (goto-char (point-min)) (delete-region (point-min) (progn (forward-line 1) (point))))
              (goto-char (point-min))
              (while (not (eobp))
                (condition-case nil
                    (let* ((entry (json-parse-string (buffer-substring-no-properties (line-beginning-position) (line-end-position))
                                                     :object-type 'plist :array-type 'array :null-object nil :false-object nil))
                           (type (plist-get entry :type)) (payload (plist-get entry :payload))
                           (message (or (plist-get entry :message) (when (equal type "response_item") payload)))
                           (role (or (plist-get message :role) (when (member type '("user" "assistant")) type)))
                           (content (plist-get message :content)) text)
                      (cond ((stringp content) (setq text content))
                            ((vectorp content)
                             (setq text (mapconcat (lambda (item) (or (plist-get item :text) "")) (append content nil) "\n"))))
                      (when (and (member role '("user" "assistant")) text (not (string-empty-p text)))
                        (push (concat (capitalize role) "\n" text "\n") messages)))
                  (error nil))
                (forward-line 1))))
        (error nil)))
    (cond (messages (mapconcat #'identity (last (nreverse messages) (min 6 (length messages))) "\n"))
          ((plist-get task :result) (plist-get task :result))
          ((plist-get task :alive) (or (amx-session-capture task) "No output yet."))
          (t (or (amx-session-capture task) (plist-get task :summary))))))

(defun amx--render-card (&optional content)
  (when-let* ((task (cl-find amx--card-id amx--tasks :test #'equal :key (lambda (item) (plist-get item :id)))))
    (let* ((buffer (get-buffer-create "*AMX Card*"))
           (window (get-buffer-window buffer))
           (scroll (when window (window-start window)))
           (menu (plist-get task :menu)))
      (with-current-buffer buffer
        (let ((inhibit-read-only t) (old-point (point)))
          (erase-buffer)
          (if (eq amx--card-kind 'diff)
              (progn (insert (or content "Loading changes…")) (diff-mode) (setq buffer-read-only t))
            (amx-card-mode)
            (insert (propertize (plist-get task :title) 'face 'amx-heading) "  ·  "
                    (propertize (amx--state-label task) 'face (amx--face task)) "\n\n")
            (when (length> (plist-get task :context) 0)
              (let ((id (plist-get task :id)))
                (insert-text-button "Source" 'follow-link t 'action (lambda (_) (amx-source id)))
                (when (cl-some (lambda (context) (equal (plist-get context :kind) "org"))
                               (append (plist-get task :context) nil))
                  (insert " · ")
                  (insert-text-button "Collect Org report" 'follow-link t 'action
                                      (lambda (_) (amx-collect-org-report id))))
                (insert "\n\n")))
            (if menu
                (progn
                  (insert (plist-get menu :text) "\n\n")
                  (dolist (choice (plist-get menu :choices))
                    (let ((id (plist-get task :id)) (fingerprint (plist-get menu :fingerprint)) (value (plist-get choice :value)))
                      (insert-text-button (concat "[" value "] " (plist-get choice :label))
                         'follow-link t 'action
                         (lambda (_button)
                           (condition-case err (progn (amx-session-answer id fingerprint value) (amx-refresh))
                             (error (message "%s" (error-message-string err))))) )
                      (insert "\n"))))
              (when (equal (plist-get task :state) "waiting")
                (insert (propertize "Agent needs input. RET opens its terminal.\n\n" 'face 'amx-waiting)))
              (insert (or content (amx--conversation task)))))
          (goto-char (min old-point (point-max)))))
      (unless window
        (setq window (display-buffer-in-side-window buffer '((side . bottom) (slot . 0) (window-height . 14)))))
      (set-window-parameter window 'no-delete-other-windows t)
      (when scroll (set-window-start window (min scroll (with-current-buffer buffer (point-max))) t)))))

(defun amx-toggle-card ()
  (interactive)
  (let ((id (plist-get (amx--selected) :id)))
    (if (and (equal id amx--card-id) (get-buffer-window "*AMX Card*"))
        (progn (delete-window (get-buffer-window "*AMX Card*")) (setq amx--card-id nil))
      (setq amx--card-id id amx--card-kind 'conversation) (amx--render-card))))

(defun amx--job (action request success)
  "Run management ACTION asynchronously with REQUEST; call SUCCESS on completion."
  (when amx--busy (user-error "%s is still running" amx--busy))
  (setq amx--busy (capitalize action) amx--error nil)
  (amx--render)
  (let* ((buffer (generate-new-buffer " *amx-worker*"))
         (environment (copy-sequence process-environment))
         (process-environment environment)
         (_path (setenv "PATH" (mapconcat #'identity (delete-dups (append (delq nil (copy-sequence exec-path))
                                               (split-string (or (getenv "PATH") "") path-separator t))) path-separator)))
         (process (make-process :name "amx-worker" :buffer buffer :connection-type 'pipe :coding 'utf-8-unix :noquery t
                    :command (list amx-emacs-program "-Q" "--batch" "-l" amx--worker-file "-f" "amx-worker-run")
                    :sentinel
                    (lambda (worker _event)
                      (unless (process-live-p worker)
                        (setq amx--busy nil)
                        (unwind-protect
                            (condition-case err
                                (let ((result (with-current-buffer buffer
                                                (goto-char (point-min))
                                                (json-parse-buffer :object-type 'plist :array-type 'array :null-object nil :false-object nil))))
                                  (if (plist-get result :error) (error "%s" (plist-get result :error))
                                    (funcall success (plist-get result :value))))
                              (error (setq amx--error (error-message-string err))))
                          (kill-buffer buffer) (amx-refresh)))))))
    ;; GUI PATH can differ from the interactive shell.  Resolve before launch.
    (setq request (append (list :action action :root (expand-file-name amx-state-directory)
                                :tmux (or (executable-find amx-tmux-program) amx-tmux-program)
                                :socket amx-tmux-socket :emacs amx-emacs-program) request))
    (process-send-string process (json-serialize request :null-object nil :false-object :false))
    (process-send-eof process)))

(defun amx--remember-draft ()
  (when (derived-mode-p 'amx-compose-mode)
    (puthash amx--compose-target (buffer-string) amx--drafts)
    (puthash amx--compose-target amx--compose-contexts amx--draft-contexts)))

(defun amx-answer-choice ()
  "Answer the selected card's numbered menu from the overview."
  (interactive)
  (let* ((task (amx--selected)) (menu (plist-get task :menu)))
    (unless menu (user-error "No numbered question; RET opens the agent"))
    (amx-session-answer (plist-get task :id) (plist-get menu :fingerprint) (char-to-string last-command-event))
    (amx-refresh)))

(defun amx-compose (&optional new task)
  "Open the inline composer for selected agent, or a NEW task."
  (interactive)
  (let* ((task (unless new (or task (amx--selected))))
         (target (if new :new (plist-get task :id)))
         (directory (if new (or amx--project-directory default-directory) (plist-get task :cwd)))
         (buffer (get-buffer-create "*AMX Compose*")))
    (with-current-buffer buffer
      (amx--remember-draft)
      (let ((inhibit-read-only t)) (erase-buffer) (insert (or (gethash target amx--drafts) "")))
      (amx-compose-mode)
      (setq amx--compose-target target amx--compose-directory directory amx--compose-worktree amx-use-worktrees)
      (setq amx--compose-contexts (gethash target amx--draft-contexts))
      (setq header-line-format '(:eval (amx--compose-header)))
      (goto-char (point-max)))
    (let ((window-min-height 3))
      (select-window (display-buffer-in-side-window buffer '((side . bottom) (slot . 1) (window-height . 4)))))))

(defun amx--compose-header ()
  "Show launch directory and destination alongside composer actions."
  (concat (when amx--compose-contexts
            (format "%d context · C-c C-p preview · C-c C-k clear | " (length amx--compose-contexts)))
    (if (eq amx--compose-target :new)
      (format "New %s · %s · %s   C-c C-d directory · C-c C-w destination · RET send"
              amx-agent-vendor (abbreviate-file-name amx--compose-directory)
              (if amx--compose-worktree "New worktree" "Selected directory"))
    (format "Reply · %s   RET send · C-j newline · C-g close" (abbreviate-file-name amx--compose-directory)))))

(defun amx-compose-preview ()
  "Review context snapshots attached to the current draft."
  (interactive)
  (unless amx--compose-contexts (user-error "No context in this draft"))
  (let ((snapshots amx--compose-contexts))
    (with-current-buffer (get-buffer-create "*AMX Context*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (dolist (snapshot snapshots)
          (let ((origin (plist-get snapshot :origin)))
            (insert (format "Source: %s\nKind: %s\nOrigin: %s:%s\n"
                            (plist-get snapshot :title) (plist-get snapshot :kind)
                            (or (plist-get origin :file) (plist-get origin :buffer) "Emacs")
                            (or (plist-get origin :line) 1)))
            (dolist (path (append (plist-get snapshot :attachments) nil))
              (insert "Attachment directory: " path "\n"))
            (insert "\n" (plist-get snapshot :text) "\n\n")))
        (special-mode) (goto-char (point-min)))
      (display-buffer (current-buffer)))))

(defun amx-compose-clear-context ()
  "Remove context from this draft without changing its instructions."
  (interactive)
  (setq amx--compose-contexts nil)
  (amx--remember-draft) (force-mode-line-update))

(defun amx-compose-directory ()
  "Choose the directory for this new task, preserving the prompt."
  (interactive)
  (unless (eq amx--compose-target :new) (user-error "An existing task keeps its working directory"))
  (let ((directory (read-directory-name "Working directory: " amx--compose-directory nil t)))
    (when (file-remote-p directory) (user-error "Select a local directory"))
    (setq amx--compose-directory (file-name-as-directory (expand-file-name directory)))
    (force-mode-line-update)))

(defun amx-compose-destination ()
  "Choose an independent worktree or the exact selected directory."
  (interactive)
  (unless (eq amx--compose-target :new) (user-error "An existing task keeps its working directory"))
  (setq amx--compose-worktree (equal (completing-read "Run in: " '("Selected directory" "New Git worktree") nil t)
                                    "New Git worktree"))
  (force-mode-line-update))

(defun amx-new (&optional choose-directory)
  "Compose a new task; with prefix CHOOSE-DIRECTORY, select its directory first."
  (interactive "P")
  (when choose-directory (amx-project))
  (amx-compose t))

(defun amx-compose-cancel ()
  (interactive) (amx--remember-draft)
  (when (get-buffer-window (current-buffer)) (quit-window))
  (when-let* ((window (get-buffer-window "*AMX*"))) (select-window window)))

(defun amx-compose-send ()
  (interactive)
  (let ((text (string-trim (buffer-string))) (target amx--compose-target)
        (directory amx--compose-directory) (buffer (current-buffer))
        (contexts amx--compose-contexts))
    (when (string-empty-p text) (user-error "Enter a message"))
    (amx--remember-draft)
    (amx--job (if (eq target :new) "new" "send")
              (if (eq target :new)
                  (list :text text :context (vconcat contexts) :cwd directory :options (list :vendor amx-agent-vendor :model amx-agent-model
                       :permission amx-agent-permission :effort amx-agent-effort :worktree amx--compose-worktree))
                (list :id target :text text :context (vconcat contexts)))
              (lambda (task)
                (when (and (equal (string-trim (or (gethash target amx--drafts) "")) text)
                           (equal (gethash target amx--draft-contexts) contexts))
                  (remhash target amx--drafts) (remhash target amx--draft-contexts))
                (when (buffer-live-p buffer)
                  (with-current-buffer buffer
                    ;; Preserve edits made while the command was in flight.
                    (when (and (equal amx--compose-target target)
                               (equal (string-trim (buffer-string)) text)
                               (equal amx--compose-contexts contexts))
                      (setq amx--compose-contexts nil)
                      (erase-buffer)
                      (when (get-buffer-window buffer) (quit-window nil (get-buffer-window buffer))))))
                (setq amx--card-id (plist-get task :id) amx--card-kind 'conversation)))))

(defun amx-attach ()
  "Attach to the selected agent's tmux session."
  (interactive)
  (let* ((task (amx--selected))
         (id (plist-get task :id))
         (existing (cl-find-if (lambda (buffer)
                                 (with-current-buffer buffer
                                   (and (equal amx--attachment-id id)
                                        (process-live-p (get-buffer-process buffer)))))
                               (buffer-list))))
    (unless (plist-get (amx-session-status (amx-store-read id)) :alive)
      (user-error "Agent is stopped; r resumes its conversation"))
    (if existing
        (pop-to-buffer existing)
      (let* ((default-directory (file-name-as-directory (plist-get task :cwd)))
             (buffer (make-term (format "AMX %s" id) amx-tmux-program nil
                                "-L" (or (plist-get task :socket) amx-tmux-socket)
                                "attach-session" "-t" (plist-get task :session))))
        (with-current-buffer buffer
          (setq-local amx--attachment-id id
                      term-raw-map (copy-keymap term-raw-map))
          (keymap-set term-raw-map "C-c C-o" #'amx)
          (term-char-mode)
          (set-process-query-on-exit-flag (get-buffer-process buffer) nil)
          (rename-buffer (format "*AMX %s*" (plist-get task :title)) t))
        (pop-to-buffer buffer)))))

(defun amx-diff ()
  (interactive)
  (let ((id (plist-get (amx--selected) :id)))
    (setq amx--card-id id amx--card-kind 'diff)
    (amx--render-card)
    (amx--job "diff" (list :id id)
              (lambda (result) (when (and (equal id amx--card-id) (eq amx--card-kind 'diff))
                                 (amx--render-card (plist-get result :text)))))))

(defun amx-stop ()
  (interactive)
  (amx--job "stop" (list :id (plist-get (amx--selected) :id)) #'ignore))
(defun amx-resume ()
  (interactive)
  (amx--job "resume" (list :id (plist-get (amx--selected) :id)) #'ignore))
(defun amx--toggle-flag (flag)
  (let* ((id (plist-get (amx--selected) :id)) (task (amx-store-read id)))
    (setq task (plist-put task flag (not (plist-get task flag))))
    (when (and (eq flag :pinned) (plist-get task :pinned)) (setq task (plist-put task :asleep nil)))
    (when (and (eq flag :asleep) (plist-get task :asleep)) (setq task (plist-put task :pinned nil)))
    (amx-store-save task) (amx-refresh)))
(defun amx-pin () (interactive) (amx--toggle-flag :pinned))
(defun amx-sleep () (interactive) (amx--toggle-flag :asleep))
(defun amx-archive ()
  (interactive)
  (when (plist-get (amx--selected) :alive) (user-error "Stop the agent before archiving"))
  (amx--toggle-flag :archived))
(defun amx-group ()
  (interactive) (setq amx--group-axis (if (eq amx--group-axis 'state) 'project 'state)) (amx--render))
(defun amx-filter-project ()
  (interactive)
  (setq amx--project-filter
        (let ((choice (completing-read "Project (All clears filter): "
                                      (cons "All" (delete-dups (mapcar (lambda (task) (plist-get task :project)) amx--tasks))) nil t)))
          (unless (equal choice "All") choice)))
  (amx--render))
(defun amx-launch-settings ()
  (interactive)
  (let ((vendor (completing-read "Agent: " '("codex" "claude" "agy") nil t nil nil amx-agent-vendor)))
    (unless (equal vendor amx-agent-vendor)
      (setq amx-agent-model nil amx-agent-permission nil amx-agent-effort nil))
    (setq amx-agent-vendor vendor))
  (setq amx-agent-model (let ((text (read-string "Model (blank uses agent default): " amx-agent-model))) (unless (string-empty-p text) text)))
  (setq amx-agent-permission (let ((text (read-string "Permission mode (blank uses agent default): " amx-agent-permission))) (unless (string-empty-p text) text)))
  (setq amx-use-worktrees (equal (completing-read "New task directory: " '("Git worktree" "Project directory") nil t) "Git worktree"))
  (amx--render))
(defun amx-project ()
  (interactive)
  (let ((directory (read-directory-name "Working directory for new tasks: " amx--project-directory nil t)))
    (when (file-remote-p directory) (user-error "Select a local directory"))
    (setq amx--project-directory (file-name-as-directory (expand-file-name directory))))
  (amx--render))
(defun amx-fork ()
  (interactive)
  (let* ((task (amx--selected)) (native-id (plist-get task :session_id)))
    (when (equal (plist-get task :vendor) "agy") (user-error "AGY forks use /fork in the attached terminal"))
    (unless native-id (user-error "No native conversation ID recorded"))
    (let ((text (read-string "Fork task: ")))
      (amx--job "new" (list :text text :cwd (plist-get task :project)
        :options (list :vendor (plist-get task :vendor) :model (plist-get task :model)
                       :permission (plist-get task :permission) :effort (plist-get task :effort)
                       :worktree amx-use-worktrees :resume native-id :fork t)) #'ignore))))
(defun amx-help ()
  (interactive)
  (message "AMX: n new · RET attach · SPC card · m message · h handoff · o source · R collect Org report · d diff · p pin · z sleep · r resume · K stop · a archive · f fork · g refresh · G group · / project filter · , defaults · P new project"))
(defun amx-quit ()
  (interactive)
  (dolist (name '("*AMX Card*" "*AMX Compose*"))
    (when-let* ((window (get-buffer-window name)))
      (when (equal name "*AMX Compose*") (with-current-buffer (window-buffer window) (amx--remember-draft)))
      (delete-window window)))
  (setq amx--card-id nil) (quit-window))

(defvar amx-mode-map
  (let ((map (make-sparse-keymap)))
    (dolist (entry '(("n" . amx-new) ("j" . amx-next-agent) ("k" . amx-previous-agent)
                     ("<down>" . amx-next-agent) ("<up>" . amx-previous-agent)
                     ("RET" . amx-attach) ("SPC" . amx-toggle-card) ("m" . amx-compose) ("d" . amx-diff)
                     ("p" . amx-pin) ("z" . amx-sleep) ("r" . amx-resume) ("K" . amx-stop)
                     ("a" . amx-archive) ("f" . amx-fork) ("g" . amx-refresh) ("G" . amx-group)
                     ("/" . amx-filter-project) ("," . amx-launch-settings) ("P" . amx-project)
                     ("h" . amx-handoff) ("o" . amx-source) ("R" . amx-collect-org-report)
                     ("?" . amx-help) ("q" . amx-quit)))
      (define-key map (kbd (car entry)) (cdr entry)))
    (dotimes (i 9) (define-key map (number-to-string (1+ i)) #'amx-answer-choice)) map))
(define-derived-mode amx-mode special-mode "AMX"
  "AMX coding-agent overview."
  (setq-local truncate-lines t)
  (setq-local mode-line-format '(" " mode-line-buffer-identification "  n new · RET attach · SPC card · m reply · d diff · ? help"))
  (hl-line-mode 1))
(defvar amx-card-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "q") #'quit-window)
    (define-key map (kbd "RET") (lambda () (interactive) (if (button-at (point)) (push-button) (amx-attach)))) map))
(define-derived-mode amx-card-mode special-mode "AMX Card" "Selected agent's conversation or question.")
(defvar amx-compose-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'amx-compose-send)
    (define-key map (kbd "C-j") #'newline)
    (define-key map (kbd "C-c C-d") #'amx-compose-directory)
    (define-key map (kbd "C-c C-w") #'amx-compose-destination)
    (define-key map (kbd "C-c C-p") #'amx-compose-preview)
    (define-key map (kbd "C-c C-k") #'amx-compose-clear-context)
    (define-key map (kbd "C-g") #'amx-compose-cancel) map))
(define-derived-mode amx-compose-mode text-mode "AMX Message" "Inline message composer."
  (visual-line-mode 1))

;;;###autoload
(defun amx ()
  "Open the AMX coding agent overview."
  (interactive)
  (unless amx--project-directory
    (setq amx--project-directory (if-let* ((project (project-current))) (project-root project) default-directory)))
  (switch-to-buffer (get-buffer-create "*AMX*"))
  (amx-mode) (amx-refresh)
  (unless (timerp amx--timer)
    (setq amx--timer (run-with-timer 2 2 (lambda () (when (get-buffer-window "*AMX*") (amx-refresh)))))))

(provide 'amx)
;;; amx.el ends here
