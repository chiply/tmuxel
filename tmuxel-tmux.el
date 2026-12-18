;;; tmuxel-tmux.el --- tmux command layer for tmuxel -*- lexical-binding: t; -*-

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

;; Everything that talks to tmux or understands its output: running
;; commands, the list formats, the record structs, choose-tree ordering
;; and the naming scheme of the per-buffer helper sessions.
;;
;; State is keyed by tmux ids ($N sessions, @N windows, %N panes), never
;; by names, so renames on the tmux side never orphan anything.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)

(defgroup tmuxel nil
  "Instant access to tmux sessions, windows and panes."
  :group 'terminals
  :prefix "tmuxel-")

(defcustom tmuxel-tmux-program "tmux"
  "The tmux executable."
  :group 'tmuxel
  :type 'string)

(defcustom tmuxel-tmux-args nil
  "Arguments placed before every tmux command.
Use this to talk to a non-default server, e.g. (\"-L\" \"work\") or
\(\"-S\" \"/path/to/socket\")."
  :group 'tmuxel
  :type '(repeat string))

(defcustom tmuxel-helper-prefix "_tmuxel_"
  "Name prefix of the grouped helper sessions tmuxel attaches through.
A helper is named PREFIX<session-number>_<window-number>.  tmuxel hides
sessions with this prefix from all of its listings."
  :group 'tmuxel
  :type 'string)

(defcustom tmuxel-sort-order 'index
  "How sessions and windows are ordered, mirroring `choose-tree -O'.
`index' sorts sessions by id and windows by index (tmux's default),
`name' sorts both by name, `time' puts the most recently active first.
`completion' leaves sorting to the completion UI (e.g. prescient)."
  :group 'tmuxel
  :type '(choice (const :tag "tmux default (index)" index)
                 (const :tag "Name" name)
                 (const :tag "Activity, newest first" time)
                 (const :tag "Completion UI decides" completion)))

(define-error 'tmuxel-error "tmux error")

;;;; Records

(cl-defstruct (tmuxel-session (:constructor tmuxel--make-session)
                              (:copier nil))
  "A tmux session."
  id name windows attached group grouped created activity)

(cl-defstruct (tmuxel-window (:constructor tmuxel--make-window)
                             (:copier nil))
  "A window as linked into one session.
COMMAND, PATH, TITLE, TTY, PID, IN-MODE, MODE (the mode's name, such as
copy-mode or view-mode), SYNCED, DEAD and DEAD-STATUS describe its
active pane.  BELL, ACTIVITY-FLAG and SILENCE are the
alerts tmux has raised on it; LAST marks the session's previous window.
AGENTS lists the agent states published on its panes (see
`tmuxel-agent-option'), one string per pane that has one."
  session-id session-name id index name flags panes active
  activity width height command path title host
  bell activity-flag silence zoomed last in-mode synced dead dead-status
  tty pid agents mode)

(cl-defstruct (tmuxel-pane (:constructor tmuxel--make-pane)
                           (:copier nil))
  "A pane of a window as linked into one session.
AGENT is the agent state published on it, or nil; AGENT-NAME names the
agent (claude, codex...) and AGENT-AT is when the state last changed.
SPAWNED-BY is the pane id of the agent that opened this pane, and
SPAWNED-NAME the name it gave it.  CMD-STATE (running, ok or failed),
CMD, CMD-STATUS, CMD-STARTED and CMD-FINISHED describe the shell's
current or last command, when a shell hook publishes them (see
`tmuxel-command-options').  AGENT-MODEL, AGENT-EFFORT, AGENT-COST (US
dollars, a string), AGENT-CTX (percent of the context window used),
AGENT-SESSION (the agent's own session name) and AGENT-TASKS (a file
listing its subagents and background commands) and AGENT-PROMPT-AT
(when you last sent it a prompt) come from `tmuxel-agent-meta-options',
AGENT-LINKS from `tmuxel-agent-links-option' and AGENT-NOTE from
`tmuxel-agent-note-option'.  MODE names the mode the pane is in (such
as copy-mode), and FLOATING is non-nil for a floating pane (tmux 3.8).
Floating panes showing a tree (the PREFIX s / w choosers) are left
out of snapshots: they come and go with the chooser."
  session-id session-name window-id window-index window-name
  id index command path title pid active width height host dead
  dead-status in-mode tty agent agent-name agent-at spawned-by spawned-name
  cmd-state cmd cmd-status cmd-started cmd-finished
  agent-model agent-effort agent-cost agent-ctx agent-session agent-tasks
  agent-prompt-at agent-links agent-note mode floating)

(cl-defstruct (tmuxel-client (:constructor tmuxel--make-client)
                             (:copier nil))
  "A client attached to the server."
  name tty session-id session-name window-id flags pid)

(cl-defstruct (tmuxel-snapshot (:constructor tmuxel--make-snapshot)
                               (:copier nil))
  "One consistent view of the server.
SESSIONS excludes helper sessions, which live in HELPERS.  WINDOWS
and PANES are lists of every (session, window) and (session, pane)
link, helpers included."
  sessions helpers windows panes clients)

;;;; Formats

(defconst tmuxel--sep "\x1f"
  "Field separator inside list formats (ASCII unit separator).")

(defconst tmuxel-agent-option "@agent_state"
  "The pane user option a coding agent publishes its state in.
A hook of the agent sets it to working, blocked, done or idle with
`tmux set -p -t $TMUX_PANE @agent_state STATE'; tmuxel reads it and
marks done as idle once you look at the window.")

(defconst tmuxel-agent-name-option "@agent_name"
  "The pane user option naming the agent, such as claude or codex.")

(defconst tmuxel-agent-time-option "@agent_state_at"
  "The pane user option holding when the agent state last changed.")

(defconst tmuxel-agent-meta-options
  '("@agent_model" "@agent_effort" "@agent_cost" "@agent_ctx" "@agent_session"
    "@agent_tasks" "@agent_prompt_at")
  "Pane user options describing a coding agent beyond its state.
A status-line script sets the model, effort level, session cost,
percent of the context window used and session name; a hook keeps
@agent_tasks naming a JSON-lines file of the agent's subagents and
background commands (see `tmuxel-sidebar-tasks'), and @agent_prompt_at
when you last sent it a prompt: the sidebar lists the tasks of that
prompt and any still running from before.")

(defconst tmuxel-agent-tasks-time-option "@agent_tasks_at"
  "The pane user option holding when the agent's task file last changed.
The monitor subscribes to it, so a new subagent shows at once.")

(defconst tmuxel-agent-links-option "@agent_links"
  "The pane user option holding an agent's links to other agents.
Space-separated KIND:PANE or KIND:PANE:UNTIL, as in
\"waits:%5:1766000000\": what links it to the agent in pane PANE, and
the epoch second after which that no longer holds.  The sidebar draws
them; see `tmuxel-sidebar-links'.")

(defconst tmuxel-agent-note-option "@agent_note"
  "The pane user option holding the note you put on an agent.
One line of your own, which `tmuxel-note' sets and the sidebar shows.")

(defconst tmuxel-session-order-option "@tmuxel_session_order"
  "The global option holding the order you gave sessions, as their ids.
tmux keeps no order of its own; tmuxel lists sessions in this one
under `tmuxel-sort-order' `index', the rest after them by id.")

(defvar tmuxel--session-order nil
  "Session ids in the order you gave them, from the last snapshot.")

(defconst tmuxel-command-options
  '("@cmd_state" "@cmd" "@cmd_status" "@cmd_started" "@cmd_finished")
  "Pane user options a shell hook sets around each command.
@cmd_state is running, ok or failed; @cmd the command line; @cmd_status
its exit status; @cmd_started and @cmd_finished epoch seconds.  A zsh
hook: preexec sets running, precmd sets ok or failed.")

(defun tmuxel--format (tag &rest fields)
  "Return a tmux -F format: TAG then FIELDS, all separated by `tmuxel--sep'."
  (mapconcat #'identity (cons tag (mapcar (lambda (f) (format "#{%s}" f)) fields))
             tmuxel--sep))

(defconst tmuxel--session-fields
  '(session_id session_name session_windows session_attached
    session_group session_grouped session_created session_activity))

(defconst tmuxel--window-fields
  `(session_id session_name window_id window_index window_name window_flags
    window_panes window_active window_activity window_width
    window_height pane_current_command pane_current_path pane_title host_short
    window_bell_flag window_activity_flag window_silence_flag
    window_zoomed_flag window_last_flag pane_in_mode pane_synchronized
    pane_dead pane_dead_status pane_tty pane_pid
    ;; Every pane's agent state, space separated: the window's own
    ;; option would only be its active pane's.
    ,(concat "P:#{" tmuxel-agent-option "} ")
    pane_mode))

(defconst tmuxel--pane-fields
  `(session_id session_name window_id window_index window_name pane_id
    pane_index pane_current_command pane_current_path pane_title pane_pid
    pane_active pane_width pane_height host_short pane_dead pane_dead_status
    pane_in_mode pane_tty ,tmuxel-agent-option ,tmuxel-agent-name-option
    ,tmuxel-agent-time-option @spawned_by @spawned_name
    ,@tmuxel-command-options ,@tmuxel-agent-meta-options
    ,tmuxel-agent-links-option ,tmuxel-agent-note-option
    pane_mode pane_floating_flag))

(defconst tmuxel--client-fields
  '(client_name client_tty session_id session_name window_id client_flags
    client_pid))

(defun tmuxel--list-commands ()
  "Return the tmux command lists that produce a full snapshot."
  (list
   (list "list-sessions" "-F" (apply #'tmuxel--format "S" tmuxel--session-fields))
   (list "list-windows" "-a" "-F" (apply #'tmuxel--format "W" tmuxel--window-fields))
   (list "list-panes" "-a" "-F" (apply #'tmuxel--format "P" tmuxel--pane-fields))
   (list "list-clients" "-F" (apply #'tmuxel--format "C" tmuxel--client-fields))
   (list "display-message" "-p" (concat "O" tmuxel--sep "#{" tmuxel-session-order-option "}"))))

;;;; Running tmux

(defun tmuxel--chain (commands)
  "Join COMMANDS, a list of argument lists, into one tmux argv."
  (let (argv)
    (dolist (cmd commands)
      (when argv (push ";" argv))
      (dolist (arg cmd) (push arg argv)))
    (nreverse argv)))

(defun tmuxel--call (&rest args)
  "Run tmux with ARGS synchronously; return stdout.
Signal `tmuxel-error' with tmux's message on failure."
  (let ((err (make-temp-file "tmuxel-err")))
    (unwind-protect
        (with-temp-buffer
          (let ((status (apply #'call-process tmuxel-tmux-program nil
                               (list t err) nil
                               (append tmuxel-tmux-args args))))
            (unless (eql status 0)
              (signal 'tmuxel-error
                      (list (string-trim
                             (with-temp-buffer
                               (insert-file-contents err)
                               (buffer-string)))
                            args)))
            (buffer-string)))
      (delete-file err))))

(defun tmuxel--call-input (input &rest args)
  "Run tmux with ARGS, INPUT on its standard input; return stdout.
Signal `tmuxel-error' with tmux's message on failure."
  (let ((err (make-temp-file "tmuxel-err")))
    (unwind-protect
        (with-temp-buffer
          (insert input)
          (let* ((coding-system-for-write 'utf-8-unix)
                 (status (apply #'call-process-region (point-min) (point-max)
                                tmuxel-tmux-program t (list t err) nil
                                (append tmuxel-tmux-args args))))
            (unless (eql status 0)
              (signal 'tmuxel-error
                      (list (string-trim
                             (with-temp-buffer
                               (insert-file-contents err)
                               (buffer-string)))
                            args)))
            (buffer-string)))
      (delete-file err))))

(defun tmuxel--call-chain (&rest commands)
  "Run COMMANDS (argument lists) as one tmux invocation; return stdout."
  (apply #'tmuxel--call (tmuxel--chain commands)))

(defun tmuxel-available-p ()
  "Return non-nil when the tmux executable can be found."
  (executable-find tmuxel-tmux-program))

;;;; Parsing

(defun tmuxel--int (s)
  "Return S as an integer, or nil when S is empty."
  (and s (not (string-empty-p s)) (string-to-number s)))

(defun tmuxel--flag (s)
  "Return non-nil when S is the tmux boolean \"1\"."
  (equal s "1"))

(defun tmuxel--nonempty (s)
  "Return S, or nil when it is empty."
  (and s (not (string-empty-p s)) s))

(defun tmuxel--parse-line (line)
  "Parse one tagged LINE of list output into a record, or nil."
  (pcase (split-string line tmuxel--sep)
    (`("S" ,id ,name ,windows ,attached ,group ,grouped ,created ,activity)
     (tmuxel--make-session
      :id id :name name :windows (tmuxel--int windows)
      :attached (tmuxel--int attached)
      :group (and (not (string-empty-p group)) group)
      :grouped (tmuxel--flag grouped)
      :created (tmuxel--int created) :activity (tmuxel--int activity)))
    (`("W" ,sid ,sname ,id ,index ,name ,flags ,panes ,active ,activity
       ,width ,height ,command ,path ,title ,host ,bell ,act ,silence
       ,zoomed ,last ,in-mode ,synced ,dead ,dead-status ,tty ,pid ,agents
       ,mode)
     (tmuxel--make-window
      :session-id sid :session-name sname :id id :index (tmuxel--int index)
      :name name :flags flags :panes (tmuxel--int panes)
      :active (tmuxel--flag active) :activity (tmuxel--int activity)
      :width (tmuxel--int width) :height (tmuxel--int height)
      :command command :path path :title title :host host
      :bell (tmuxel--flag bell) :activity-flag (tmuxel--flag act)
      :silence (tmuxel--flag silence) :zoomed (tmuxel--flag zoomed)
      :last (tmuxel--flag last) :in-mode (tmuxel--flag in-mode)
      :synced (tmuxel--flag synced) :dead (tmuxel--flag dead)
      :dead-status (tmuxel--int dead-status) :tty tty :pid (tmuxel--int pid)
      :agents (split-string agents " " t)
      :mode (tmuxel--nonempty mode)))
    (`("P" ,sid ,sname ,wid ,windex ,wname ,id ,index ,command ,path ,title
       ,pid ,active ,width ,height ,host ,dead ,dead-status ,in-mode ,tty ,agent
       ,agent-name ,agent-at ,spawned-by ,spawned-name
       ,cmd-state ,cmd ,cmd-status ,cmd-started ,cmd-finished
       ,model ,effort ,cost ,ctx ,session ,tasks ,prompt-at ,links ,note
       ,mode ,floating)
     (tmuxel--make-pane
      :session-id sid :session-name sname :window-id wid
      :window-index (tmuxel--int windex) :window-name wname :id id
      :index (tmuxel--int index) :command command :path path :title title
      :pid (tmuxel--int pid) :active (tmuxel--flag active)
      :width (tmuxel--int width) :height (tmuxel--int height) :host host
      :dead (tmuxel--flag dead) :dead-status (tmuxel--int dead-status)
      :in-mode (tmuxel--flag in-mode) :tty tty
      :agent (and (not (string-empty-p agent)) agent)
      :agent-name (and (not (string-empty-p agent-name)) agent-name)
      :agent-at (tmuxel--int agent-at)
      :spawned-by (and (not (string-empty-p spawned-by)) spawned-by)
      :spawned-name (and (not (string-empty-p spawned-name)) spawned-name)
      :cmd-state (and (not (string-empty-p cmd-state)) cmd-state)
      :cmd (and (not (string-empty-p cmd)) cmd)
      :cmd-status (tmuxel--int cmd-status)
      :cmd-started (tmuxel--int cmd-started)
      :cmd-finished (tmuxel--int cmd-finished)
      :agent-model (tmuxel--nonempty model)
      :agent-effort (tmuxel--nonempty effort)
      :agent-cost (tmuxel--nonempty cost)
      :agent-ctx (tmuxel--int ctx)
      :agent-session (tmuxel--nonempty session)
      :agent-tasks (tmuxel--nonempty tasks)
      :agent-prompt-at (tmuxel--int prompt-at)
      :agent-links (tmuxel--nonempty links)
      :agent-note (tmuxel--nonempty note)
      :mode (tmuxel--nonempty mode) :floating (tmuxel--flag floating)))
    (`("O" ,order) (cons 'order (split-string order " " t)))
    (`("C" ,name ,tty ,sid ,sname ,wid ,flags ,pid)
     (tmuxel--make-client :name name :tty tty :session-id sid
                          :session-name sname :window-id wid :flags flags
                          :pid (tmuxel--int pid)))))

(defun tmuxel--parse (lines)
  "Build a `tmuxel-snapshot' from tagged LINES."
  (let (sessions helpers windows panes clients)
    (dolist (line lines)
      (let ((rec (tmuxel--parse-line line)))
        (cond
         ((eq (car-safe rec) 'order) (setq tmuxel--session-order (cdr rec)))
         ((tmuxel-session-p rec)
          (if (tmuxel-helper-name-p (tmuxel-session-name rec))
              (push rec helpers)
            (push rec sessions)))
         ((tmuxel-window-p rec) (push rec windows))
         ((tmuxel-pane-p rec)
          (unless (and (tmuxel-pane-floating rec)
                       (equal (tmuxel-pane-mode rec) "tree-mode"))
            (push rec panes)))
         ((tmuxel-client-p rec) (push rec clients)))))
    (tmuxel--make-snapshot
     :sessions (tmuxel--sort-sessions (nreverse sessions))
     :helpers (nreverse helpers)
     :windows (nreverse windows) :panes (nreverse panes)
     :clients (nreverse clients))))

(defun tmuxel--no-server-p (err)
  "Return non-nil when ERR is tmux reporting that no server is running."
  (string-match-p "no server running\\|error connecting to\\|No such file"
                  (or (car-safe (cdr err)) "")))

(defun tmuxel-snapshot ()
  "Return a fresh `tmuxel-snapshot' of the tmux server.
With no server running, return an empty snapshot."
  (condition-case err
      (tmuxel--parse
       (split-string (apply #'tmuxel--call-chain (tmuxel--list-commands))
                     "\n" t))
    (tmuxel-error
     (if (tmuxel--no-server-p err)
         (tmuxel--make-snapshot)
       (signal (car err) (cdr err))))))

;;;; Ordering (window-tree.c)

(defun tmuxel--id-number (id)
  "Return the number of tmux ID such as \"$3\", \"@12\" or \"%4\"."
  (string-to-number (substring id 1)))

(defun tmuxel--time-then-name (ta tb na nb)
  "Compare activity TA/TB newest first, falling back to names NA/NB."
  (cond ((and ta tb (> ta tb)) t)
        ((and ta tb (< ta tb)) nil)
        (t (string< na nb))))

(defun tmuxel--sort-sessions (sessions)
  "Sort SESSIONS per `tmuxel-sort-order'.
Under `index', sessions you ordered (`tmuxel-set-session-order') come
first in that order."
  (pcase tmuxel-sort-order
    ('name (seq-sort-by #'tmuxel-session-name #'string< sessions))
    ('time (seq-sort (lambda (a b)
                       (tmuxel--time-then-name
                        (tmuxel-session-activity a) (tmuxel-session-activity b)
                        (tmuxel-session-name a) (tmuxel-session-name b)))
                     sessions))
    (_ (seq-sort-by (lambda (s)
                      (let ((pos (seq-position tmuxel--session-order (tmuxel-session-id s))))
                        ;; Ordered sessions first, the rest after by id.
                        (if pos (- pos 1000000) (tmuxel--id-number (tmuxel-session-id s)))))
                    #'< sessions))))

(defun tmuxel-set-session-order (ids)
  "Make IDS, session ids, the order tmuxel lists sessions in."
  (setq tmuxel--session-order ids)
  (tmuxel--call "set-option" "-g" tmuxel-session-order-option (string-join ids " ")))

(defun tmuxel--sort-windows (windows)
  "Sort WINDOWS of one session per `tmuxel-sort-order'."
  (pcase tmuxel-sort-order
    ('name (seq-sort-by #'tmuxel-window-name #'string< windows))
    ('time (seq-sort (lambda (a b)
                       (tmuxel--time-then-name
                        (tmuxel-window-activity a) (tmuxel-window-activity b)
                        (tmuxel-window-name a) (tmuxel-window-name b)))
                     windows))
    (_ (seq-sort-by #'tmuxel-window-index #'< windows))))

;;;; Snapshot queries

(defun tmuxel-snapshot-session (snap id)
  "Return the session with ID in SNAP (helpers included)."
  (or (seq-find (lambda (s) (equal (tmuxel-session-id s) id))
                (tmuxel-snapshot-sessions snap))
      (seq-find (lambda (s) (equal (tmuxel-session-id s) id))
                (tmuxel-snapshot-helpers snap))))

(defun tmuxel-snapshot-session-windows (snap session-id)
  "Return the sorted windows of SESSION-ID in SNAP."
  (tmuxel--sort-windows
   (seq-filter (lambda (w) (equal (tmuxel-window-session-id w) session-id))
               (tmuxel-snapshot-windows snap))))

(defun tmuxel-snapshot-window (snap session-id window-id)
  "Return the link of WINDOW-ID into SESSION-ID in SNAP, or nil."
  (seq-find (lambda (w) (and (equal (tmuxel-window-session-id w) session-id)
                             (equal (tmuxel-window-id w) window-id)))
            (tmuxel-snapshot-windows snap)))

(defun tmuxel-snapshot-window-panes (snap session-id window-id)
  "Return the panes of WINDOW-ID as linked in SESSION-ID of SNAP, by index."
  (seq-sort-by #'tmuxel-pane-index #'<
               (seq-filter (lambda (p)
                             (and (equal (tmuxel-pane-session-id p) session-id)
                                  (equal (tmuxel-pane-window-id p) window-id)))
                           (tmuxel-snapshot-panes snap))))

(defun tmuxel-snapshot-active-window (snap session-id)
  "Return the current window of SESSION-ID in SNAP."
  (seq-find #'tmuxel-window-active
            (tmuxel-snapshot-session-windows snap session-id)))

(defun tmuxel-snapshot-client (snap name)
  "Return the client called NAME (its tty for normal clients) in SNAP."
  (seq-find (lambda (c) (or (equal (tmuxel-client-name c) name)
                            (equal (tmuxel-client-tty c) name)))
            (tmuxel-snapshot-clients snap)))

(defun tmuxel-snapshot-real-session-of (snap window-id)
  "Return the first non-helper session id that links WINDOW-ID in SNAP."
  (let ((real (mapcar #'tmuxel-session-id (tmuxel-snapshot-sessions snap))))
    (seq-some (lambda (w) (and (equal (tmuxel-window-id w) window-id)
                               (member (tmuxel-window-session-id w) real)
                               (tmuxel-window-session-id w)))
              (tmuxel-snapshot-windows snap))))

;;;; Helper sessions

(defun tmuxel-helper-name (session-id window-id)
  "Return the helper session name for SESSION-ID and WINDOW-ID."
  (format "%s%d_%d" tmuxel-helper-prefix
          (tmuxel--id-number session-id) (tmuxel--id-number window-id)))

(defun tmuxel-helper-name-p (name)
  "Return non-nil when session NAME is a tmuxel helper."
  (string-prefix-p tmuxel-helper-prefix name))

(defun tmuxel-helper-home (name)
  "Return (SESSION-ID . WINDOW-ID) encoded in helper NAME, or nil."
  (when (string-match (concat "\\`" (regexp-quote tmuxel-helper-prefix)
                              "\\([0-9]+\\)_\\([0-9]+\\)\\'")
                      name)
    (cons (concat "$" (match-string 1 name))
          (concat "@" (match-string 2 name)))))

;;;; Titles

(defun tmuxel--title (title host)
  "Return TITLE unless it is empty or just the host name.
choose-tree hides a title equal to HOST (the short host name); tmux's
default title is often the fully qualified name, hidden here as well."
  (if (or (null title) (string-empty-p title) (equal title host)
          (and host (string-prefix-p (concat host ".") title)))
      ""
    title))

;;;; Targets

(defun tmuxel-exact (name)
  "Return a tmux target that matches session NAME exactly."
  (concat "=" name))

(defun tmuxel-window-target (window)
  "Return the canonical target of WINDOW record: \"$S:@W\"."
  (concat (tmuxel-window-session-id window) ":" (tmuxel-window-id window)))

(defun tmuxel-pane-target (pane)
  "Return the canonical target of PANE record: \"%P\"."
  (tmuxel-pane-id pane))

(defun tmuxel-target-kind (target)
  "Return the kind of canonical TARGET: `session', `window' or `pane'."
  (cond ((string-match-p "\\`\\$[0-9]+\\'" target) 'session)
        ((string-match-p "\\`\\$[0-9]+:@[0-9]+\\'" target) 'window)
        ((string-match-p "\\`%[0-9]+\\'" target) 'pane)))

(defun tmuxel-resolve (target &optional snap)
  "Return the record for canonical TARGET, from SNAP or a fresh snapshot.
A record carried in TARGET's `tmuxel' text property is trusted only
when SNAP is nil and refreshing is not needed by the caller; callers
that act on tmux should pass a fresh SNAP."
  (let ((snap (or snap (tmuxel-snapshot))))
    (pcase (tmuxel-target-kind target)
      ('session (tmuxel-snapshot-session snap target))
      ('window (let ((parts (split-string target ":")))
                 (tmuxel-snapshot-window snap (car parts) (cadr parts))))
      ('pane (let ((real (mapcar #'tmuxel-session-id
                                 (tmuxel-snapshot-sessions snap))))
               (or (seq-find (lambda (p) (and (equal (tmuxel-pane-id p) target)
                                              (member (tmuxel-pane-session-id p)
                                                      real)))
                             (tmuxel-snapshot-panes snap))
                   (seq-find (lambda (p) (equal (tmuxel-pane-id p) target))
                             (tmuxel-snapshot-panes snap))))))))

(provide 'tmuxel-tmux)

;;; tmuxel-tmux.el ends here
