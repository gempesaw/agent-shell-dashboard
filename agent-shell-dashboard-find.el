;;; agent-shell-dashboard-find.el --- Find a session by asking Claude -*- lexical-binding: t; -*-

;;; Commentary:

;; `agent-shell-dashboard-find' takes a free-text description of a
;; session, hands it and an index of every known session to a
;; throwaway headless Claude, and shows the session it picks.

;;; Code:

(require 'dash)
(require 's)
(require 'agent-shell-dashboard-data)
(require 'agent-shell-dashboard-commands)

(defcustom agent-shell-dashboard-find-model "claude-sonnet-5-5"
  "Model the throwaway Claude uses to find a session."
  :type 'string
  :group 'agent-shell-dashboard)

(defcustom agent-shell-dashboard-find-closed-limit 300
  "How many of the most recent closed sessions to offer, besides live ones."
  :type 'integer
  :group 'agent-shell-dashboard)

(defcustom agent-shell-dashboard-find-timeout 240
  "Seconds before a find is abandoned."
  :type 'integer
  :group 'agent-shell-dashboard)

(defun agent-shell-dashboard-find--index-line (row)
  (let* ((buffer (plist-get row :buffer))
         (live (buffer-live-p buffer))
         (transcript (and live (agent-shell-dashboard--transcript buffer))))
    (string-join
     (delq nil
           (list (plist-get row :session-id)
                 (if live (format "live buffer %S" (buffer-name buffer)) "closed")
                 (format "cwd %s" (or (plist-get row :cwd) "?"))
                 (when-let* ((time (agent-shell-dashboard--row-time row)))
                   (format "last active %s" (format-time-string "%F %R" time)))
                 (when-let* ((summary (plist-get row :summary)))
                   (format "label %S" (agent-shell-dashboard--collapse-whitespace summary)))
                 (when-let* ((prompt (plist-get row :last-prompt-text)))
                   (format "last prompt %S"
                           (truncate-string-to-width
                            (agent-shell-dashboard--collapse-whitespace prompt) 200)))
                 (when transcript (format "transcript %s" transcript))))
     " | ")))

(defun agent-shell-dashboard-find--rows ()
  (let ((rows (agent-shell-dashboard--rows)))
    (append (--filter (buffer-live-p (plist-get it :buffer)) rows)
            (-take agent-shell-dashboard-find-closed-limit
                   (--remove (buffer-live-p (plist-get it :buffer)) rows)))))

(defun agent-shell-dashboard-find--prompt (query index-file)
  (concat
   "I am looking for one of my Claude sessions. My description of it:\n\n"
   query
   "\n\nEvery candidate is one line of " index-file
   ", fields separated by \" | \": session id, live buffer or closed, working directory, last activity, its label, its last prompt, and its transcript."
   " Live sessions come first."
   " Start from the labels and last prompts. When they do not settle it, grep the transcripts: a live session's is named on its line, and any session's full log is "
   (expand-file-name "*/<session id>.jsonl" agent-shell-dashboard-claude-projects-dir) "."
   " Prefer a live session when a live and a closed one fit equally."
   "\n\nReply with only the session id of the best match on the last line, or NONE if nothing fits."))

(defun agent-shell-dashboard-find--add-dirs (rows)
  (-uniq
   (delq nil
         (cons agent-shell-dashboard-claude-projects-dir
               (--map (when-let* ((buffer (plist-get it :buffer))
                                  ((buffer-live-p buffer))
                                  (transcript (agent-shell-dashboard--transcript buffer)))
                        (file-name-directory transcript))
                      rows)))))

(defun agent-shell-dashboard-find--show (session-id rows)
  (let ((row (or (--find (equal (plist-get it :session-id) session-id) rows)
                 (user-error "Claude picked %s, which is not a known session" session-id))))
    (pop-to-buffer-same-window (agent-shell-dashboard--ensure-buffer row))
    (message "Found %s" (or (agent-shell-dashboard--collapse-whitespace (plist-get row :summary))
                            session-id))))

(defun agent-shell-dashboard-find--sentinel (process rows index-file query)
  (when (memq (process-status process) '(exit signal))
    (let ((output (with-current-buffer (process-buffer process) (buffer-string))))
      (kill-buffer (process-buffer process))
      (delete-file index-file)
      (let ((picked (s-match "[0-9a-f]\\{8\\}-[0-9a-f]\\{4\\}-[0-9a-f]\\{4\\}-[0-9a-f]\\{4\\}-[0-9a-f]\\{12\\}"
                             (car (last (split-string output "\n" t "[ \t]+"))))))
        (cond
         (picked (agent-shell-dashboard-find--show (car picked) rows))
         ((zerop (process-exit-status process))
          (message "Claude found no session matching %S" query))
         (t (message "Session find failed: %s" (s-trim output))))))))

;;;###autoload
(defun agent-shell-dashboard-find (query)
  "Ask a throwaway Claude to find the session QUERY describes, and show it.
Claude reads the labels and last prompts of every live session and the
most recent closed ones, greps their transcripts when those are not
enough, and the session it names is shown, resumed first if closed."
  (interactive "sFind session: ")
  (let* ((rows (agent-shell-dashboard-find--rows))
         (index-file (make-temp-file "agent-shell-find-" nil ".txt"
                                     (mapconcat #'agent-shell-dashboard-find--index-line rows "\n")))
         (default-directory temporary-file-directory)
         (process
          (make-process
           :name "agent-shell-dashboard-find"
           :buffer (generate-new-buffer " *agent-shell-dashboard-find*")
           :connection-type 'pipe
           :stderr (get-buffer-create " *agent-shell-dashboard-find-stderr*")
           :command (append
                     (list "claude" "-p"
                           "--model" agent-shell-dashboard-find-model
                           "--no-session-persistence"
                           "--strict-mcp-config"
                           "--disable-slash-commands"
                           "--tools" "Read,Grep,Glob"
                           "--add-dir")
                     (cons (file-name-directory index-file)
                           (agent-shell-dashboard-find--add-dirs rows))
                     (list "--" (agent-shell-dashboard-find--prompt query index-file)))
           :sentinel (lambda (process _event)
                       (agent-shell-dashboard-find--sentinel process rows index-file query)))))
    (run-at-time agent-shell-dashboard-find-timeout nil
                 (lambda ()
                   (when (process-live-p process)
                     (kill-process process))))
    (message "Asking Claude to find %S among %d sessions..." query (length rows))))

(provide 'agent-shell-dashboard-find)
;;; agent-shell-dashboard-find.el ends here
