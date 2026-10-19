;;; aa.el --- AutoAgent remote control integration -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Tung Dao

;; Author: Tung Dao <me@tungdao.com>
;; Keywords: tools, processes, convenience

;;; Commentary:
;; External control integration for AutoAgent (aa) sessions over the
;; local UNIX domain socket control interface (~/.aa/host/<session_id>.sock).
;;
;; Provides commands to:
;; - Inspect running sessions (`aa-sessions')
;; - Attach an interactive terminal buffer (`aa-attach')
;; - Stream real-time events (`aa-follow')
;; - Submit prompts or cancel active work (`aa-submit', `aa-cancel')
;; - Minor mode (`aa-mode') with convenient keybindings.

;;; Code:

(require 'cl-lib)
(require 'comint)
(require 'ansi-color)
(require 'json)

(defgroup aa nil
  "AutoAgent remote control integration."
  :group 'tools)

(defcustom aa-program "aa"
  "Path to the AutoAgent executable."
  :type 'string
  :group 'aa)

(defcustom aa-default-session-id nil
  "Default session ID to target, or nil to auto-target current directory."
  :type '(choice (const :tag "Auto-target" nil) string)
  :group 'aa)

(defvar aa--follow-process nil
  "Active follow process for `aa-follow'.")

(defun aa--target-args (&optional session-id)
  "Return command-line arguments to target SESSION-ID or default."
  (let ((id (or session-id aa-default-session-id)))
    (if (and id (not (string-empty-p id)))
        (list "-s" id)
      nil)))

(defun aa--call-sync (args)
  "Execute `aa-program' with ARGS synchronously and return output string."
  (with-temp-buffer
    (let* ((exit-code (apply #'call-process aa-program nil t nil args))
           (output (string-trim (buffer-string))))
      (if (eq exit-code 0)
          output
        (error "AutoAgent (%s): %s" (string-join args " ") output)))))

;;;###autoload
(defun aa-sessions ()
  "Display a list of active AutoAgent sessions."
  (interactive)
  (let* ((buffer (get-buffer-create "*AutoAgent Sessions*"))
         (output (aa--call-sync '("sessions"))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert output)
        (goto-char (point-min))
        (special-mode)
        (local-set-key (kbd "RET") #'aa--sessions-attach-at-point)
        (local-set-key (kbd "a") #'aa--sessions-attach-at-point)
        (local-set-key (kbd "f") #'aa--sessions-follow-at-point)
        (local-set-key (kbd "g") #'aa-sessions)))
    (pop-to-buffer buffer)))

(defun aa--session-id-at-point ()
  "Extract the session ID from the current line in `*AutoAgent Sessions*'."
  (save-excursion
    (beginning-of-line)
    (let ((line (string-trim (thing-at-point 'line t))))
      (if (or (string-prefix-p "SESSION ID" line)
              (string-prefix-p "---" line)
              (string-prefix-p "No active" line)
              (string-empty-p line))
          nil
        (car (split-string line "[ \t]+" t))))))

(defun aa--sessions-attach-at-point ()
  "Attach to the AutoAgent session on the current line."
  (interactive)
  (if-let* ((session-id (aa--session-id-at-point)))
      (aa-attach session-id)
    (user-error "No valid session on this line")))

(defun aa--sessions-follow-at-point ()
  "Follow the AutoAgent session on the current line."
  (interactive)
  (if-let* ((session-id (aa--session-id-at-point)))
      (aa-follow session-id)
    (user-error "No valid session on this line")))

;;;###autoload
(defun aa-snapshot (&optional session-id)
  "Query and display the snapshot for SESSION-ID or active session."
  (interactive)
  (let* ((args (append (aa--target-args session-id) '("control" "snapshot")))
         (output (aa--call-sync args)))
    (message "AutoAgent Snapshot: %s" output)
    output))

;;;###autoload
(defun aa-submit (prompt &optional session-id)
  "Submit PROMPT to SESSION-ID or active AutoAgent session."
  (interactive
   (let* ((default-text (if (use-region-p)
                            (buffer-substring-no-properties (region-beginning) (region-end))
                          ""))
          (prompt (read-string (if (string-empty-p default-text)
                                   "AutoAgent Prompt: "
                                 (format "AutoAgent Prompt (default: region): "))
                               nil nil default-text)))
     (list prompt nil)))
  (when (string-empty-p prompt)
    (user-error "Prompt must not be empty"))
  (let* ((args (append (aa--target-args session-id) (list "control" "submit" prompt)))
         (output (aa--call-sync args)))
    (message "AutoAgent: submitted (%s)" output)))

;;;###autoload
(defun aa-cancel (&optional session-id)
  "Cancel active execution in SESSION-ID or active AutoAgent session."
  (interactive)
  (let* ((args (append (aa--target-args session-id) '("control" "cancel")))
         (output (aa--call-sync args)))
    (message "AutoAgent: cancel sent (%s)" output)))

;;;###autoload
(defun aa-follow (&optional session-id)
  "Follow streaming events from SESSION-ID or active AutoAgent session."
  (interactive)
  (let* ((buf-name (if session-id
                       (format "*AutoAgent Follow: %s*" session-id)
                     "*AutoAgent Follow*"))
         (buffer (get-buffer-create buf-name))
         (args (append (aa--target-args session-id) '("control" "follow"))))
    (with-current-buffer buffer
      (special-mode)
      (setq-local truncate-lines nil)
      (setq-local word-wrap t)
      (let ((inhibit-read-only t))
        (goto-char (point-max))
        (insert (format "\n=== AutoAgent Follow started at %s ===\n\n" (current-time-string))))
      (let ((proc (apply #'start-process "aa-follow" buffer aa-program args)))
        (setq aa--follow-process proc)
        (set-process-filter
         proc
         (lambda (process string)
           (when (buffer-live-p (process-buffer process))
             (with-current-buffer (process-buffer process)
               (let ((inhibit-read-only t)
                     (moving (= (point) (point-max))))
                 (save-excursion
                   (goto-char (point-max))
                   (insert (ansi-color-apply string)))
                 (when moving
                   (goto-char (point-max))))))))
        (set-process-sentinel
         proc
         (lambda (process event)
           (when (buffer-live-p (process-buffer process))
             (with-current-buffer (process-buffer process)
               (let ((inhibit-read-only t))
                 (save-excursion
                   (goto-char (point-max))
                   (insert (format "\n=== AutoAgent Follow %s ===\n" (string-trim event)))))))))))
    (pop-to-buffer buffer)))

;;;###autoload
(defun aa-attach (&optional session-id)
  "Open an interactive terminal attached to SESSION-ID or active AutoAgent session."
  (interactive)
  (let* ((buf-name (if session-id
                       (format "*AutoAgent: %s*" session-id)
                     "*AutoAgent*"))
         (buffer (get-buffer-create buf-name))
         (args (append (aa--target-args session-id) '("attach"))))
    (unless (comint-check-proc buffer)
      (with-current-buffer buffer
        (apply #'make-comint-in-buffer "AutoAgent" buffer aa-program nil args)
        (ansi-color-for-comint-mode-on)
        (setq-local comint-prompt-read-only t)
        (setq-local truncate-lines nil)
        (setq-local word-wrap t)))
    (pop-to-buffer buffer)))

;;;###autoload
(defvar aa-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c a s") #'aa-submit)
    (define-key map (kbd "C-c a c") #'aa-cancel)
    (define-key map (kbd "C-c a f") #'aa-follow)
    (define-key map (kbd "C-c a a") #'aa-attach)
    (define-key map (kbd "C-c a l") #'aa-sessions)
    (define-key map (kbd "C-c a p") #'aa-snapshot)
    map)
  "Keymap for `aa-mode'.")

;;;###autoload
(define-minor-mode aa-mode
  "Minor mode for interacting with AutoAgent."
  :lighter " AA"
  :keymap aa-mode-map
  :group 'aa)

(provide 'aa)

;;; aa.el ends here
