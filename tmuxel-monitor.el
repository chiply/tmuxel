;;; tmuxel-monitor.el --- tmux control-mode monitor for tmuxel -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Charlie Holland
;;
;; This file is not part of GNU Emacs.
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; While any tmuxel buffer exists, one tmux control-mode client
;; (`tmux -C') runs attached to one of the helper sessions, so it adds
;; no session of its own.  One control client is told about every
;; session's window changes, renames, and window add/close.  Each
;; notification schedules one debounced reconcile, which asks for a
;; snapshot over the control channel itself (no fork) and then:
;;
;; - renames buffers after their windows;
;; - records drift (a buffer showing a window other than its own);
;; - re-homes a buffer whose window moved to another session;
;; - kills buffers whose window or session is gone.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'tmuxel-tmux)
(require 'tmuxel-terminal)

(defcustom tmuxel-monitor t
  "When non-nil, keep buffers in sync with tmux through a control client.
Without it, buffer names and drift are refreshed only when tmuxel
commands run."
  :group 'tmuxel
  :type 'boolean)

(defcustom tmuxel-on-window-close 'kill
  "What happens to a buffer whose tmux window is closed.
`kill' kills the buffer; `keep' leaves it showing whatever tmux
moved its client to, marked as drifted."
  :group 'tmuxel
  :type '(choice (const kill) (const keep)))

(defcustom tmuxel-reconcile-delay 0.1
  "Seconds to wait after a tmux notification before reconciling.
Bursts of notifications within this window cost one reconcile."
  :group 'tmuxel
  :type 'number)

(defvar tmuxel-reconcile-functions nil
  "Functions called with the snapshot after each reconcile.
The monitor reconciles after every tmux change it hears of, so these
see the server change too (a dashboard redraws from here).")

(defvar tmuxel--monitor nil
  "The control-mode client process.")

(defvar tmuxel--monitor-queue nil
  "Pending requests: list of (BLOCKS CALLBACK LINES ERRORP), oldest first.")

(defvar tmuxel--monitor-block nil
  "Lines of the reply block being read, or nil outside a block.")

(defvar tmuxel--monitor-reading nil
  "Non-nil while inside a %begin/%end block.")

(defvar tmuxel--monitor-own-block nil
  "Non-nil when the current block answers one of our commands.")

(defvar tmuxel--monitor-partial ""
  "Unterminated output carried to the next filter call.")

(defvar tmuxel--reconcile-timer nil
  "Pending debounced reconcile.")

(defvar tmuxel--monitor-failures 0
  "Consecutive monitor exits before tmux said anything.")

(defconst tmuxel--monitor-ignored
  '("output" "extended-output" "pause" "continue"
    "message" "config-error" "paste-buffer-changed" "paste-buffer-deleted")
  "Notifications that never change what tmuxel buffers show.")

;; tmux sends no notification when a pane's title, a user option or
;; its directory changes, so the monitor subscribes to every title,
;; agent state, agent task stamp, agent note and directory on the server (tmux
;; 3.2+); a change arrives as %subscription-changed, at most once a
;; second.
(defconst tmuxel--monitor-subscription
  (concat "tmuxel-titles::"
          ;; Not the helper sessions: they show the same windows again.
          "#{S:#{?#{m:" tmuxel-helper-prefix "*,#{session_name}},,"
          "#{W:#{P:#{pane_id}=#{pane_title}=#{" tmuxel-agent-option "}"
          "=#{" tmuxel-agent-tasks-time-option "}"
          "=#{" tmuxel-agent-links-option "}"
          "=#{" tmuxel-agent-note-option "}"
          "=#{@cmd_state}"
          "=#{pane_current_path}"
          tmuxel--sep "}}}}")
  "The `refresh-client -B' subscription that reports title changes.")

;;;; Quoting and sending

(defun tmuxel--tmux-quote (arg)
  "Quote ARG for tmux's command parser."
  (concat "'" (string-replace "'" "'\\''" arg) "'"))

(defun tmuxel--monitor-send (commands callback)
  "Send COMMANDS (argument lists) over the control channel.
CALLBACK receives the reply lines and a non-nil second argument when
any command failed."
  (when (process-live-p tmuxel--monitor)
    (setq tmuxel--monitor-queue
          (append tmuxel--monitor-queue
                  (list (list (length commands) callback nil nil))))
    (process-send-string
     tmuxel--monitor
     (concat (mapconcat (lambda (cmd) (mapconcat #'tmuxel--tmux-quote cmd " "))
                        commands " ; ")
             "\n"))))

(defun tmuxel--monitor-deliver (lines errorp)
  "Credit one reply block of LINES (ERRORP if it failed) to the queue head."
  (when-let* ((head (car tmuxel--monitor-queue)))
    (setf (nth 2 head) (append (nth 2 head) lines))
    (when errorp (setf (nth 3 head) t))
    (when (<= (cl-decf (car head)) 0)
      (pop tmuxel--monitor-queue)
      (condition-case err
          (funcall (nth 1 head) (nth 2 head) (nth 3 head))
        (error (message "tmuxel: %s" (error-message-string err)))))))

;;;; Parsing

(defun tmuxel--monitor-line (line)
  "Handle one LINE from the control client."
  (cond
   (tmuxel--monitor-reading
    (if (string-match "\\`%\\(end\\|error\\) [^ ]+ [^ ]+ \\([0-9]+\\)" line)
        (let ((errorp (equal (match-string 1 line) "error"))
              (lines (nreverse tmuxel--monitor-block)))
          (setq tmuxel--monitor-reading nil tmuxel--monitor-block nil)
          (when tmuxel--monitor-own-block
            (tmuxel--monitor-deliver lines errorp)))
      (push line tmuxel--monitor-block)))
   ((string-match "\\`%begin [^ ]+ [^ ]+ \\([0-9]+\\)" line)
    ;; Flag bit 1 marks a reply to a command this client sent; the
    ;; block that answers the attach itself has it clear.
    (setq tmuxel--monitor-reading t
          tmuxel--monitor-block nil
          tmuxel--monitor-own-block
          (= 1 (logand 1 (string-to-number (match-string 1 line))))))
   ((string-match "\\`%\\([a-z-]+\\)" line)
    (unless (member (match-string 1 line) tmuxel--monitor-ignored)
      (tmuxel--schedule-reconcile)))))

(defun tmuxel--monitor-filter (_proc output)
  "Split OUTPUT into lines for `tmuxel--monitor-line'."
  ;; Hearing from tmux at all means the attach worked; only exits
  ;; before that count towards giving up.
  (setq tmuxel--monitor-failures 0)
  (let ((lines (split-string (concat tmuxel--monitor-partial output) "\n")))
    (setq tmuxel--monitor-partial (car (last lines)))
    (dolist (line (butlast lines))
      (tmuxel--monitor-line (string-trim-right line "\r")))))

;;;; Lifecycle

(defun tmuxel--monitor-reset ()
  "Forget all per-connection state."
  (setq tmuxel--monitor-queue nil tmuxel--monitor-block nil
        tmuxel--monitor-reading nil tmuxel--monitor-own-block nil
        tmuxel--monitor-partial ""))

(defun tmuxel--monitor-sentinel (proc _event)
  "Restart the monitor after PROC exits while buffers still need it."
  (unless (process-live-p proc)
    (when (eq proc tmuxel--monitor)
      (setq tmuxel--monitor nil)
      (tmuxel--monitor-reset)
      (cl-incf tmuxel--monitor-failures)
      (if (> tmuxel--monitor-failures 5)
          (message "tmuxel: monitor keeps exiting; buffers sync on demand only")
        (run-at-time (* 0.5 tmuxel--monitor-failures) nil
                     #'tmuxel--monitor-sync)))))

(defun tmuxel--monitor-start (helper)
  "Start the control client attached to session HELPER."
  (tmuxel--monitor-reset)
  (let ((process-environment (tmuxel--environment)))
    (setq tmuxel--monitor
          (make-process
           :name "tmuxel-monitor"
           :command (append (list tmuxel-tmux-program) tmuxel-tmux-args
                            (list "-C" "attach-session"
                                  "-f" "no-output,ignore-size,read-only"
                                  "-t" (tmuxel-exact helper)))
           :connection-type 'pipe
           :coding 'utf-8-unix
           :noquery t
           :filter #'tmuxel--monitor-filter
           :sentinel #'tmuxel--monitor-sentinel))
    ;; Older tmux rejects -B; titles then refresh with other changes.
    (tmuxel--monitor-send
     `(("refresh-client" "-B" ,tmuxel--monitor-subscription))
     #'ignore)))

(defun tmuxel--monitor-stop ()
  "Stop the control client."
  (when (timerp tmuxel--reconcile-timer)
    (cancel-timer tmuxel--reconcile-timer))
  (setq tmuxel--reconcile-timer nil)
  (let ((proc tmuxel--monitor))
    (setq tmuxel--monitor nil)
    (tmuxel--monitor-reset)
    (when (process-live-p proc)
      (delete-process proc))))

(defun tmuxel--monitor-sync ()
  "Run the monitor exactly while tmuxel buffers exist."
  (let ((buffers (tmuxel-buffers)))
    (cond
     ((and tmuxel-monitor buffers (not (process-live-p tmuxel--monitor)))
      (when-let* ((helper (seq-some (lambda (b) (buffer-local-value
                                                 'tmuxel--helper b))
                                    buffers)))
        (tmuxel--monitor-start helper)))
     ((and (null buffers) (process-live-p tmuxel--monitor))
      (setq tmuxel--monitor-failures 0)
      (tmuxel--monitor-stop)))))

;;;; Directory tracking

(defcustom tmuxel-track-directory t
  "When non-nil, a tmuxel buffer's `default-directory' follows tmux.
It is the directory of the active pane in the window the buffer
shows, as tmux reads it from the pane's process -- so it follows `cd'
in any shell, and any program, with no shell setup.  Inside tmux the
terminal never sees a shell's OSC 7 report, so without this the
buffer keeps the directory it was opened in.  A pane running ssh
reports the local directory ssh was started in."
  :group 'tmuxel
  :type 'boolean)

(defun tmuxel--shown-window (buffer snap)
  "Return the window on screen in BUFFER per SNAP: its client's, else home."
  (with-current-buffer buffer
    (or (when-let* ((client (tmuxel--buffer-client buffer snap))
                    (wid (tmuxel-client-window-id client)))
          (tmuxel-snapshot-window
           snap (or (tmuxel-snapshot-real-session-of snap wid)
                    (tmuxel-client-session-id client))
           wid))
        (tmuxel-snapshot-window snap (car tmuxel--home) (cdr tmuxel--home)))))

(defun tmuxel--track-directory (buffer snap)
  "Point BUFFER's `default-directory' at its pane on screen in SNAP."
  (when-let* ((tmuxel-track-directory)
              (window (tmuxel--shown-window buffer snap))
              (path (tmuxel-window-path window))
              ((not (string-empty-p path)))
              (dir (file-name-as-directory path)))
    (with-current-buffer buffer
      (unless (or (equal default-directory dir)
                  (file-remote-p default-directory)
                  (not (file-directory-p dir)))
        (setq default-directory dir)))))

;;;; Reconcile

(defun tmuxel--schedule-reconcile ()
  "Reconcile once, `tmuxel-reconcile-delay' from now."
  (unless (timerp tmuxel--reconcile-timer)
    (setq tmuxel--reconcile-timer
          (run-at-time tmuxel-reconcile-delay nil #'tmuxel--reconcile-request))))

(defun tmuxel--reconcile-request ()
  "Ask for a snapshot over the control channel and reconcile with it."
  (setq tmuxel--reconcile-timer nil)
  (tmuxel--monitor-send
   (tmuxel--list-commands)
   (lambda (lines _errorp)
     (tmuxel-reconcile (tmuxel--parse lines)))))

(defun tmuxel--drift-of (buffer snap)
  "Describe the window BUFFER's client is on in SNAP, unless it is home."
  (with-current-buffer buffer
    (when-let* ((client (tmuxel--buffer-client buffer snap)))
      (let ((cwid (tmuxel-client-window-id client)))
        (unless (and (equal (tmuxel-client-session-name client) tmuxel--helper)
                     (equal cwid (cdr tmuxel--home)))
          (let* ((sid (or (tmuxel-snapshot-real-session-of snap cwid)
                          (tmuxel-client-session-id client)))
                 (shown (tmuxel-snapshot-window snap sid cwid)))
            (if shown (tmuxel--describe-window shown) "?")))))))

(defun tmuxel--rehome (buffer snap new-sid)
  "Move BUFFER's home window to session NEW-SID.  SNAP is current."
  (with-current-buffer buffer
    (let* ((wid (cdr tmuxel--home))
           (old tmuxel--helper)
           (client (tmuxel--buffer-client buffer snap))
           (helper (tmuxel--ensure-helper new-sid wid snap)))
      (when client
        (tmuxel--call "switch-client" "-c" (tmuxel-client-name client)
                      "-t" (tmuxel-exact helper)))
      (setq tmuxel--home (cons new-sid wid) tmuxel--helper helper)
      (unless (equal old helper)
        (ignore-errors (tmuxel--call "kill-session" "-t" (tmuxel-exact old)))))))

(defun tmuxel--kill-quietly (buffer)
  "Kill BUFFER without queries."
  (let ((kill-buffer-query-functions nil))
    (kill-buffer buffer)))

(defun tmuxel-reconcile (&optional snap)
  "Bring every tmuxel buffer in line with SNAP (default: a fresh one)."
  (interactive)
  (let ((snap (or snap (tmuxel-snapshot))))
    (dolist (buffer (tmuxel-buffers))
      (with-current-buffer buffer
        (let* ((sid (car tmuxel--home))
               (wid (cdr tmuxel--home))
               (window (tmuxel-snapshot-window snap sid wid))
               (elsewhere (and (not window)
                               (tmuxel-snapshot-real-session-of snap wid))))
          (cond
           ((not (tmuxel--buffer-live-p buffer))
            (when tmuxel-kill-buffer-on-exit (tmuxel--kill-quietly buffer)))
           (elsewhere
            (tmuxel--rehome buffer snap elsewhere)
            (tmuxel--schedule-reconcile))
           ((not window)
            (if (eq tmuxel-on-window-close 'kill)
                (tmuxel--kill-quietly buffer)
              (setq tmuxel--drift "closed")
              (force-mode-line-update)))
           (t
            (tmuxel--rename buffer window)
            (let ((drift (tmuxel--drift-of buffer snap)))
              (unless (equal drift tmuxel--drift)
                (setq tmuxel--drift drift)
                (force-mode-line-update)))
            (tmuxel--track-directory buffer snap))))))
    (tmuxel--monitor-sync)
    (run-hook-with-args 'tmuxel-reconcile-functions snap)))

(provide 'tmuxel-monitor)

;;; tmuxel-monitor.el ends here
