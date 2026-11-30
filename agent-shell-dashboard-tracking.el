;;; agent-shell-dashboard-tracking.el --- Opt-in tracking (advice, hooks, summary capture) -*- lexical-binding: t; -*-

;;; Commentary:

;; The advice/hook layer that enriches dashboard rows with summaries,
;; last-prompt metadata, and active-session persistence.  None of
;; this fires unless the user calls `agent-shell-dashboard-setup'.

;;; Code:

(require 'dash)
(require 'ht)
(require 's)
(require 'agent-shell-dashboard-data)

(defvar-local agent-shell-dashboard--prompt-count 0
  "Number of user prompts sent in this agent-shell session.
Maintained by submission-tracking advice; rolls over the summary
capture every `agent-shell-dashboard-summary-interval' prompts.")

(defvar-local agent-shell-dashboard--summary-pending nil
  "Non-nil if a summary request was just queued and we're waiting
for the agent's response so we can parse it out of the buffer.")

(defcustom agent-shell-dashboard-summary-prompt
  "Reply with ONLY: a 3-6 word summary of what we're working on. No other text."
  "Prompt injected into each agent-shell session to capture a summary.
The first response after this prompt is parsed out of the buffer
and stored as the session summary."
  :type 'string
  :group 'agent-shell-dashboard)

(defcustom agent-shell-dashboard-summary-interval 10
  "Number of user prompts between automatic summary captures.
The first capture fires after the very first prompt; subsequent
captures fire when the prompt count is divisible by this value."
  :type 'integer
  :group 'agent-shell-dashboard)

(defun agent-shell-dashboard--replayed-submission-p (input)
  "Return non-nil if INPUT is a replayed turn rather than a live submit.
Replayed turns (native session resume/load) carry the whole turn —
including the `<shell-maker-end-of-prompt>' marker — while a live
submission is read before that marker is inserted."
  (s-contains? "<shell-maker-end-of-prompt>" input))

(defun agent-shell-dashboard--track-prompt-submission (orig-fun &rest args)
  "Advice around `shell-maker-submit' to track prompts and capture last prompt."
  (when (derived-mode-p 'agent-shell-mode)
    (let ((input (s-trim (buffer-substring-no-properties
                          (shell-maker--prompt-end-position) (point-max)))))
      (unless (or (s-blank? input)
                  ;; Never track a replayed turn (native session
                  ;; resume/load): it corrupts last-prompt and count.
                  (agent-shell-dashboard--replayed-submission-p input))
        (if (s-equals? input agent-shell-dashboard-summary-prompt)
            (progn
              (setq agent-shell-dashboard--summary-pending t)
              ;; Start polling now, as the summary turn begins — not at
              ;; queue time.  The request may have waited in the pending
              ;; queue behind a busy request for minutes, by which point
              ;; a queue-time poll would long since have exhausted its
              ;; attempts: it only reschedules while `--summary-pending'
              ;; is set, and that isn't true until this very submission.
              (let ((buf (current-buffer)))
                (run-with-timer 2 nil
                                #'agent-shell-dashboard--poll-for-summary
                                buf 30)))
          (setq agent-shell-dashboard--buffer-last-prompt-text input)
          (setq agent-shell-dashboard--buffer-last-prompt-time (current-time))
          (cl-incf agent-shell-dashboard--prompt-count)
          (agent-shell-dashboard--maybe-queue-summary)))))
  (apply orig-fun args))

(defun agent-shell-dashboard--poll-for-summary (buf attempts)
  "Poll BUF for the summary response, up to ATTEMPTS times.
Captures once the shell is idle; keeps waiting (without consuming
the idle check) while the summary turn is still running.  Gives up
when ATTEMPTS run out and clears `--summary-pending' so a summary
that never parses can't wedge every future capture."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (cond
       ((not agent-shell-dashboard--summary-pending))   ; captured or cancelled
       ((<= attempts 0)
        (setq agent-shell-dashboard--summary-pending nil))
       (t
        (unless (shell-maker-busy)
          (agent-shell-dashboard--check-for-summary-capture))
        (when agent-shell-dashboard--summary-pending
          (run-with-timer 2 nil
                          #'agent-shell-dashboard--poll-for-summary
                          buf (1- attempts))))))))

(defun agent-shell-dashboard--maybe-queue-summary ()
  "Queue a summary request if conditions are met.
Polling for the response is started later, by
`agent-shell-dashboard--track-prompt-submission', when the queued
request is actually submitted — until then it may sit in the
pending queue behind a busy request and there is nothing to poll."
  (when (and (derived-mode-p 'agent-shell-mode)
             (not agent-shell-dashboard--summary-pending)
             (not (agent-shell-dashboard--manual-summary
                   (map-nested-elt agent-shell--state '(:session :id))))
             (or (= agent-shell-dashboard--prompt-count 1)
                 (= 0 (mod agent-shell-dashboard--prompt-count agent-shell-dashboard-summary-interval))))
    (let ((buf (current-buffer)))
      (run-with-timer 1 nil
                      (lambda ()
                        (when (buffer-live-p buf)
                          (with-current-buffer buf
                            (agent-shell-dashboard--queue-prompt agent-shell-dashboard-summary-prompt))))))))

(defun agent-shell-dashboard--status-line-p (line)
  "Return non-nil if LINE is an agent-shell status message to skip."
  (or (s-blank? line)
      (s-starts-with? "▶" line)
      (s-equals? line "Done")
      (s-starts-with? "Requesting " line)
      (s-starts-with? "Creating " line)
      (s-starts-with? "Subscribing" line)
      (s-starts-with? "Initializing" line)
      (s-equals? line "Ready")
      (s-starts-with? "💡" line)
      (s-starts-with? "<shell-maker" line)))

(defun agent-shell-dashboard--thought-line-p ()
  "Non-nil when the line at point is the agent's thinking, not its reply."
  (save-excursion
    (skip-chars-forward " \t")
    (when-let* ((id (map-elt (get-text-property (point) 'agent-shell-ui-state)
                             :qualified-id)))
      (string-suffix-p "agent_thought_chunk" id))))

(defun agent-shell-dashboard--check-for-summary-capture ()
  "Check if we should capture a summary from the buffer."
  (when agent-shell-dashboard--summary-pending
    (save-excursion
      (goto-char (point-max))
      (let* ((shell-prompt (or (map-nested-elt agent-shell--state '(:agent-config :shell-prompt))
                               "Claude> "))
             (prompt-line-re (concat "^" (regexp-quote shell-prompt)))
             (search-pattern (concat prompt-line-re (regexp-quote agent-shell-dashboard-summary-prompt))))
        (when (re-search-backward search-pattern nil t)
          (when (re-search-forward "<shell-maker-end-of-prompt>\n" nil t)
            (let* ((start (point))
                   (end (if (re-search-forward prompt-line-re nil t)
                            (match-beginning 0)
                          (point-max)))
                   (lines '()))
              ;; Collect every content line of the response, top to
              ;; bottom, dropping interleaved status spam.  The summary
              ;; prompt asks for a multi-line answer (ticket / branch /
              ;; keywords), so we keep the whole block, not just one line.
              (goto-char start)
              (while (< (point) end)
                (let ((line (s-trim (buffer-substring-no-properties
                                     (line-beginning-position)
                                     (line-end-position)))))
                  (unless (or (agent-shell-dashboard--status-line-p line)
                              (agent-shell-dashboard--thought-line-p))
                    (push line lines)))
                (forward-line 1))
              (when-let* ((found-summary
                           (let ((joined (s-trim (s-join "\n" (nreverse lines)))))
                             (unless (s-blank? joined) joined))))
                (setq agent-shell-dashboard--summary-pending nil)
                ;; Store the full multi-line response verbatim (minus UI
                ;; status spam).  Cleaning is non-destructive and happens
                ;; at display time (`--clean-summary' + `--collapse-whitespace');
                ;; search reads :summary in full so the whole block — labels
                ;; and all — stays queryable.
                (setq agent-shell-dashboard--buffer-summary found-summary)
                (when-let* ((sid (map-nested-elt agent-shell--state '(:session :id))))
                  (agent-shell-dashboard--archive-summary
                   sid agent-shell-dashboard--buffer-summary default-directory))
                (message "Summary for %s: %s" (buffer-name) agent-shell-dashboard--buffer-summary)))))))))

(defun agent-shell-dashboard--backfill-summary-from-buffer (session-id attempts)
  "Re-extract SESSION-ID's summary from its replayed buffer text.
Resumed/restored sessions re-insert their entire conversation —
including any summary turn — but never set `--summary-pending', so
live capture misses it while the buffer holds the text.  This
parses it back out (and archives it via
`agent-shell-dashboard--check-for-summary-capture').

Retries up to ATTEMPTS times only while the buffer has not
materialized yet or the ACP replay is still streaming (shell busy).
Once the shell is idle it does a single extraction: if no summary
turn is present the session simply has none (e.g. a fresh session),
so it stops rather than polling forever."
  (when (> attempts 0)
    (let ((buf (agent-shell-dashboard--find-live-buffer-for-session session-id)))
      (cond
       ((null buf)
        ;; Session/buffer not materialized yet — wait for replay.
        (run-with-timer 3 nil #'agent-shell-dashboard--backfill-summary-from-buffer
                        session-id (1- attempts)))
       (t
        (with-current-buffer buf
          (cond
           (agent-shell-dashboard--buffer-summary)   ; already have one
           ((agent-shell-dashboard--manual-summary session-id)
            (setq agent-shell-dashboard--buffer-summary
                  (agent-shell-dashboard--manual-summary session-id)))
           ((shell-maker-busy)                       ; replay still streaming
            (run-with-timer 3 nil #'agent-shell-dashboard--backfill-summary-from-buffer
                            session-id (1- attempts)))
           (t
            ;; Replay finished (or nothing to replay).  One extraction
            ;; attempt; whatever it finds — a summary or nothing — is
            ;; final, so don't keep polling an idle session.
            (setq agent-shell-dashboard--summary-pending t)
            (agent-shell-dashboard--check-for-summary-capture)
            (unless agent-shell-dashboard--buffer-summary
              (setq agent-shell-dashboard--summary-pending nil)
              (setq agent-shell-dashboard--buffer-summary
                    (agent-shell-dashboard--archived-summary session-id)))))))))))

(defun agent-shell-dashboard--archived-summary (session-id)
  (let ((known (agent-shell-dashboard--all-known-summaries))
        (lineage (agent-shell-dashboard--fork-lineage))
        (seen nil)
        found)
    (while (and session-id (not found) (not (member session-id seen)))
      (push session-id seen)
      (setq found (ht-get known session-id)
            session-id (cdr (assoc session-id lineage))))
    found))

(defvar-local agent-shell-dashboard--summary-backfilled nil)

(defun agent-shell-dashboard--ensure-summary (buffer)
  (with-current-buffer buffer
    (unless (or agent-shell-dashboard--buffer-summary
                agent-shell-dashboard--summary-backfilled)
      (setq agent-shell-dashboard--summary-backfilled t)
      (when-let* ((sid (map-nested-elt agent-shell--state '(:session :id))))
        (run-with-idle-timer 1 nil #'agent-shell-dashboard--backfill-summary-from-buffer
                             sid 12)))))

(defun agent-shell-dashboard--backfill-on-init-finished (&rest args)
  "Re-parse a resumed session's summary once its init finishes.
Advice on `agent-shell--emit-event'.  Native `agent-shell' session
resume/load replays the whole conversation (summary turn included)
but never sets `--summary-pending', and only the dashboard's own
`agent-shell-dashboard-restore-active-sessions' wired in a backfill.
Hook the agent's `init-finished' event so every resume — however it
was started — gets the same treatment.  Harmless for fresh sessions:
the backfill finds no summary turn and stops."
  (when (eq (plist-get args :event) 'init-finished)
    (when-let* ((sid (map-nested-elt (agent-shell--state) '(:session :id))))
      (unless agent-shell-dashboard--buffer-summary
        (run-with-timer 3 nil #'agent-shell-dashboard--backfill-summary-from-buffer
                        sid 12)))))

(defun agent-shell-dashboard--capture-on-turn-complete (&rest args)
  "Capture a summary when a turn ends.  Advice on `agent-shell--emit-event'."
  (when (eq (plist-get args :event) 'turn-complete)
    (when-let* ((buffer (map-elt (agent-shell--state) :buffer))
                ((buffer-live-p buffer)))
      (with-current-buffer buffer
        (agent-shell-dashboard--check-for-summary-capture)))))

(defun agent-shell-dashboard--queue-prompt (prompt)
  "Send PROMPT to this buffer's agent, queueing it behind a running turn."
  (if (shell-maker-busy)
      (agent-shell--prompt-queue-enqueue :prompt prompt)
    (agent-shell--insert-to-shell-buffer :text prompt :submit t :no-focus t)))

(defun agent-shell-dashboard--safe-clean-up (orig-fun &rest args)
  "Advice around `agent-shell--clean-up', so it cannot block a buffer kill.
The upstream clean-up can fail with \"Cannot modify map in-place\" or
\"Text is read-only\", which prevents killing agent-shell buffers."
  (let ((inhibit-read-only t))
    (condition-case err
        (apply orig-fun args)
      (error (message "agent-shell clean-up error (ignored): %s" err)))))

(defun agent-shell-dashboard--collect-active-sessions (&optional exclude-buffer)
  "Collect persistable data for all live agent-shell buffers with session IDs.
EXCLUDE-BUFFER is omitted from the result if non-nil."
  (--keep (unless (eq it exclude-buffer)
            (agent-shell-dashboard--buffer-session-data it))
          (agent-shell-dashboard--all-buffers)))

(defun agent-shell-dashboard-save-active-sessions (&optional exclude-buffer)
  "Write active agent-shell session metadata out for later restore.
The destination is `agent-shell-dashboard-active-sessions-file'.
EXCLUDE-BUFFER, when non-nil, is omitted (e.g. a buffer being killed)."
  (interactive)
  (let ((sessions (agent-shell-dashboard--collect-active-sessions exclude-buffer)))
    (with-temp-file agent-shell-dashboard-active-sessions-file
      (let ((print-length nil)
            (print-level nil))
        (insert ";; -*- mode: lisp-data; -*-\n")
        (insert ";; Auto-generated by agent-shell-dashboard. Do not edit.\n")
        (prin1 sessions (current-buffer))
        (insert "\n")))
    (when (called-interactively-p 'interactive)
      (message "Saved %d agent-shell session%s"
               (length sessions)
               (if (= 1 (length sessions)) "" "s")))))

(defun agent-shell-dashboard--save-on-buffer-kill ()
  "Re-save the session list when an agent-shell buffer is killed."
  (when (derived-mode-p 'agent-shell-mode)
    (let ((dying-buffer (current-buffer)))
      (run-at-time 0 nil
                   (lambda ()
                     (agent-shell-dashboard-save-active-sessions dying-buffer))))))

(defun agent-shell-dashboard--manual-summary (session-id)
  "Return SESSION-ID's archived summary if the user set it by hand."
  (when session-id
    (when-let* ((entry (--find (equal (plist-get it :session-id) session-id)
                               (agent-shell-dashboard--read-summary-archive)))
                ((plist-get entry :manual)))
      (plist-get entry :summary))))

(defun agent-shell-dashboard--archive-summary (session-id summary &optional cwd manual)
  "Upsert SESSION-ID's SUMMARY in the archive, optionally with CWD context.
MANUAL marks a summary the user wrote, which automatic capture leaves alone."
  (when (and session-id summary (not (s-blank? summary)))
    (let* ((existing (or (agent-shell-dashboard--read-summary-archive) '()))
           (without (--remove (equal (plist-get it :session-id) session-id)
                              existing))
           (project (and cwd (file-name-nondirectory
                              (directory-file-name cwd))))
           (entry (list :session-id session-id
                        :summary summary
                        :project (or project "")
                        :cwd (or cwd "")
                        :updated-at (format-time-string "%FT%T%z")
                        :manual manual)))
      (agent-shell-dashboard--write-summary-archive (cons entry without)))))

(defun agent-shell-dashboard--all-known-summaries ()
  "Return a hash table mapping session-id to our session summary.
Live buffers > active-sessions file > long-term summary archive."
  (let ((map (ht-create)))
    (dolist (entry (or (ignore-errors (agent-shell-dashboard--read-summary-archive))
                       '()))
      (when-let* ((id (plist-get entry :session-id))
                  (s (plist-get entry :summary)))
        (ht-set! map id s)))
    (dolist (entry (or (ignore-errors (agent-shell-dashboard--read-active-sessions))
                       '()))
      (when-let* ((id (plist-get entry :session-id))
                  (s (plist-get entry :summary)))
        (ht-set! map id s)))
    (dolist (buf (agent-shell-dashboard--all-buffers))
      (with-current-buffer buf
        (when-let* ((id (map-nested-elt agent-shell--state '(:session :id)))
                    (s agent-shell-dashboard--buffer-summary))
          (ht-set! map id s))))
    map))

(defun agent-shell-dashboard--session-selection-columns-advice (cols)
  "Append `summary' column to COLS for the session-selection prompt."
  (append cols '(summary)))

(defun agent-shell-dashboard--session-column-value-advice (orig-fun column acp-session)
  "Provide value for our `summary' COLUMN; delegate to ORIG-FUN otherwise.
ACP-SESSION is the alist describing the session being labelled."
  (if (eq column 'summary)
      (let* ((id (map-elt acp-session 'sessionId))
             (summaries (agent-shell-dashboard--all-known-summaries))
             (s (and id (ht-get summaries id))))
        (agent-shell-dashboard--collapse-whitespace
         (agent-shell-dashboard--clean-summary s)))
    (funcall orig-fun column acp-session)))

(defun agent-shell-dashboard--session-column-face-advice (orig-fun column)
  "Face for our `summary' COLUMN; delegate to ORIG-FUN otherwise."
  (if (eq column 'summary)
      'font-lock-doc-face
    (funcall orig-fun column)))

(defun agent-shell-dashboard-restore-active-sessions ()
  "Reopen the sessions recorded by `agent-shell-dashboard-save-active-sessions'.
They are read back from `agent-shell-dashboard-active-sessions-file'.
Each session is reopened via ACP session resume/load, replaying
its conversation history.  Skips sessions already open and ones
whose cwd no longer exists."
  (interactive)
  (let* ((sessions (agent-shell-dashboard--read-active-sessions))
         (existing-ids (--keep (with-current-buffer it
                                 (map-nested-elt agent-shell--state '(:session :id)))
                               (agent-shell-dashboard--all-buffers)))
         (restored 0)
         (skipped 0))
    (dolist (entry sessions)
      (let* ((session-id (plist-get entry :session-id))
             (cwd (plist-get entry :cwd))
             (summary (plist-get entry :summary))
             (identifier (plist-get entry :identifier))
             (config-fn (alist-get identifier agent-shell-dashboard-identifier-to-config-fn-alist)))
        (cond
         ((member session-id existing-ids)
          (cl-incf skipped))
         ((not (and config-fn (fboundp config-fn)))
          (message "agent-shell: no config builder for %S, skipping %s"
                   identifier session-id)
          (cl-incf skipped))
         ((not (and cwd (file-directory-p cwd)))
          (message "agent-shell: cwd %s no longer exists, skipping" cwd)
          (cl-incf skipped))
         (t
          (let* ((default-directory cwd)
                 (agent-shell-cwd-function (lambda () cwd))
                 (config (funcall config-fn)))
            (agent-shell-start :config config :session-id session-id)
            (if summary
                (dolist (buf (agent-shell-dashboard--all-buffers))
                  (with-current-buffer buf
                    (when (and (not agent-shell-dashboard--buffer-summary)
                               (equal session-id
                                      (map-nested-elt agent-shell--state
                                                      '(:session :id))))
                      (setq-local agent-shell-dashboard--buffer-summary summary))))
              ;; No summary was saved, but the replay re-inserts any
              ;; summary turn from history; parse it back out once that
              ;; text lands.
              (run-with-timer 3 nil
                              #'agent-shell-dashboard--backfill-summary-from-buffer
                              session-id 10)))
          (cl-incf restored)))))
    (message "agent-shell: restored %d session%s, skipped %d"
             restored (if (= 1 restored) "" "s") skipped)))

(defun agent-shell-dashboard-setup ()
  "Install the dashboard's tracking machinery.
Adds advice on `shell-maker-submit', `agent-shell--emit-event' (to
capture summaries at turn end and backfill them on resume),
`agent-shell--clean-up',
and the three session-picker hooks.  Adds `kill-emacs-hook' and
`kill-buffer-hook' for active-sessions persistence.

This is the function users should call from their init.el to
opt into automatic summary capture and active-session tracking."
  (interactive)
  (advice-add 'shell-maker-submit               :around #'agent-shell-dashboard--track-prompt-submission)
  (advice-add 'agent-shell--emit-event          :after  #'agent-shell-dashboard--capture-on-turn-complete)
  (advice-add 'agent-shell--emit-event          :after  #'agent-shell-dashboard--backfill-on-init-finished)
  (advice-add 'agent-shell--clean-up            :around #'agent-shell-dashboard--safe-clean-up)
  (advice-add 'agent-shell--session-selection-columns :filter-return #'agent-shell-dashboard--session-selection-columns-advice)
  (advice-add 'agent-shell--session-column-value :around #'agent-shell-dashboard--session-column-value-advice)
  (advice-add 'agent-shell--session-column-face  :around #'agent-shell-dashboard--session-column-face-advice)
  (add-hook 'kill-emacs-hook  #'agent-shell-dashboard-save-active-sessions)
  (add-hook 'kill-buffer-hook #'agent-shell-dashboard--save-on-buffer-kill)
  (message "agent-shell-dashboard: tracking enabled"))

(defun agent-shell-dashboard-teardown ()
  "Remove the dashboard's tracking machinery installed by `setup'."
  (interactive)
  (advice-remove 'shell-maker-submit               #'agent-shell-dashboard--track-prompt-submission)
  (advice-remove 'agent-shell--emit-event          #'agent-shell-dashboard--capture-on-turn-complete)
  (advice-remove 'agent-shell--emit-event          #'agent-shell-dashboard--backfill-on-init-finished)
  (advice-remove 'agent-shell--clean-up            #'agent-shell-dashboard--safe-clean-up)
  (advice-remove 'agent-shell--session-selection-columns #'agent-shell-dashboard--session-selection-columns-advice)
  (advice-remove 'agent-shell--session-column-value #'agent-shell-dashboard--session-column-value-advice)
  (advice-remove 'agent-shell--session-column-face  #'agent-shell-dashboard--session-column-face-advice)
  (remove-hook 'kill-emacs-hook  #'agent-shell-dashboard-save-active-sessions)
  (remove-hook 'kill-buffer-hook #'agent-shell-dashboard--save-on-buffer-kill)
  (message "agent-shell-dashboard: tracking disabled"))

(provide 'agent-shell-dashboard-tracking)
;;; agent-shell-dashboard-tracking.el ends here
