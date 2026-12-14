;;; tmuxel-sidebar.el --- Agents and the tmux tree in a side window -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Charlie Holland

;; Author: Charlie Holland <mister.chiply@gmail.com>
;; URL: https://github.com/chiply/tmuxel

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; `tmuxel-sidebar' toggles a side window with two sections:
;;
;; - agents: every coding agent (a pane with @agent_state), its state,
;;   name and how long it has been in that state; agents an agent
;;   opened (@spawned_by) are nested under it.
;; - tmux: every session, window and pane, as `PREFIX w' shows them,
;;   each with a status.  A pane's status is, most urgent first:
;;   its agent's state; failed (its last command or its process exited
;;   non-zero); serving (a process on its tty listens on a TCP port);
;;   running (a command other than the shell is in the foreground);
;;   ok (its last command succeeded); idle.  A window shows the most
;;   urgent status of its panes and tmux's bell and activity flags; a
;;   session, the most urgent of its windows.
;;
;; Failed, ok and the running command's start come from pane options a
;; shell hook sets (`tmuxel-command-options'); serving and running come
;; from `ps' and `lsof', run asynchronously on each refresh.
;;
;; RET or a click opens a row (a session, window, pane or agent) in its
;; tmuxel buffer; TAB folds a session or window, S-TAB folds all; n and
;; p move between rows; `.' acts on a row; a jumps to the agent that
;; wants you; g refreshes.  The row of the window you are in is
;; highlighted.  It refreshes every `tmuxel-sidebar-refresh-interval'
;; seconds while it is on screen, and after the monitor's reconciles.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'tmuxel-tmux)
(require 'tmuxel-terminal)
(require 'tmuxel-annotate)
(require 'tmuxel-agent)

(declare-function tmuxel-act "tmuxel-actions" (target))

(defvar tmuxel-reconcile-functions)

(defgroup tmuxel-sidebar nil
  "Agents and the tmux tree in a side window."
  :group 'tmuxel
  :prefix "tmuxel-sidebar-")

(defcustom tmuxel-sidebar-side 'left
  "Side of the frame the sidebar is shown on."
  :type '(choice (const left) (const right)))

(defcustom tmuxel-sidebar-width 42
  "Width of the sidebar window in columns."
  :type 'natnum)

(defcustom tmuxel-sidebar-refresh-interval 2
  "Seconds between refreshes while the sidebar is on screen, or nil."
  :type '(choice (const :tag "Only on changes and g" nil) number))

(defcustom tmuxel-sidebar-probe t
  "When non-nil, run `ps' and `lsof' on each refresh.
They supply the command a pane runs, how long it has run and the
ports it listens on; without them a pane is running or idle by
`pane_current_command' alone."
  :type 'boolean)

(defcustom tmuxel-sidebar-agent-programs
  '("claude" "codex" "opencode" "aider" "gemini" "cursor-agent" "crush" "goose" "amp")
  "Program names of coding agents.
A pane running one without publishing @agent_state (no hook, or
started before the hook) shows as an agent of unknown state, and the
ports it listens on (IDE bridges, MCP) do not make it a server."
  :type '(repeat string))

(defcustom tmuxel-sidebar-shells '("zsh" "bash" "fish" "sh" "dash" "ksh" "nu" "xonsh")
  "Program names counted as a shell waiting at its prompt."
  :type '(repeat string))

;;;; Faces

(defface tmuxel-sidebar-heading '((t :inherit shadow))
  "Face of the section headings."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-name '((t :weight bold))
  "Face of session names and agent labels."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-detail '((t :inherit shadow))
  "Face of details: paths, counts, ages."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-current '((t :inherit hl-line :extend t))
  "Face of the rows of the window you are in."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-failed '((t :weight bold))
  "Face of a failed command or a pane that exited non-zero."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-bell '((t :weight bold))
  "Face of a window that rang the bell."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-running '((t))
  "Face of a running command."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-serving '((t))
  "Face of a pane with a process listening on a port."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-activity '((t))
  "Face of a window with unseen activity."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-ok '((t :inherit shadow))
  "Face of a pane whose last command succeeded."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-idle '((t :inherit shadow))
  "Face of a shell at its prompt."
  :group 'tmuxel-sidebar)

;;;; State

(defconst tmuxel-sidebar-buffer-name "*tmuxel-sidebar*"
  "Name of the sidebar buffer.")

(defvar tmuxel-sidebar--snap nil
  "The snapshot the sidebar was last drawn from.")

(defvar tmuxel-sidebar--timer nil
  "Timer refreshing the sidebar while it is visible.")

(defvar tmuxel-sidebar--probe nil
  "Last `ps'/`lsof' result: a plist of :fg and :ports tables by tty.")

(defvar tmuxel-sidebar--probe-process nil
  "The running probe process, or nil.")

(defvar tmuxel-sidebar--folded (make-hash-table :test #'equal)
  "Session and window ids folded in the tree.")

(defvar tmuxel-sidebar--width nil
  "Width of the window being rendered for, while rendering.")

;;;; Status kinds

(defconst tmuxel-sidebar-kinds
  '((blocked "◆" "!" tmuxel-agent-blocked)
    (failed "✗" "x" tmuxel-sidebar-failed)
    (done "✓" "+" tmuxel-agent-done)
    (bell "⚑" "!" tmuxel-sidebar-bell)
    (working "●" "*" tmuxel-agent-working)
    (running "●" "*" tmuxel-sidebar-running)
    (agent "◇" "?" tmuxel-sidebar-running)
    (serving "◉" "@" tmuxel-sidebar-serving)
    (activity "•" "." tmuxel-sidebar-activity)
    (ok "✓" "+" tmuxel-sidebar-ok)
    (idle "○" "-" tmuxel-sidebar-idle))
  "Status kinds, most urgent first: (KIND GLYPH ASCII FACE).")

(defun tmuxel-sidebar--rank (kind)
  "Return the urgency rank of KIND, 0 most urgent."
  (or (cl-position kind tmuxel-sidebar-kinds :key #'car)
      (length tmuxel-sidebar-kinds)))

(defun tmuxel-sidebar--most-urgent (kinds)
  "Return the most urgent of KINDS, or `idle' when there are none."
  (or (car (seq-sort-by #'tmuxel-sidebar--rank #'< (delq nil kinds))) 'idle))

(defun tmuxel-sidebar--face (kind)
  "Return the face of status KIND."
  (nth 3 (assq kind tmuxel-sidebar-kinds)))

(defun tmuxel-sidebar--glyph (kind)
  "Return the glyph of status KIND, in its face."
  (let ((entry (or (assq kind tmuxel-sidebar-kinds) (assq 'idle tmuxel-sidebar-kinds))))
    (propertize (tmuxel--glyph (nth 1 entry) (nth 2 entry)) 'face (nth 3 entry))))

;;;; Probe: ps and lsof

(defun tmuxel-sidebar--etime (s)
  "Return `ps' elapsed time S ([[dd-]hh:]mm:ss) in seconds."
  (when (string-match "\\`\\(?:\\([0-9]+\\)-\\)?\\(?:\\([0-9]+\\):\\)?\\([0-9]+\\):\\([0-9]+\\)\\'" s)
    (+ (* 86400 (string-to-number (or (match-string 1 s) "0")))
       (* 3600 (string-to-number (or (match-string 2 s) "0")))
       (* 60 (string-to-number (match-string 3 s)))
       (string-to-number (match-string 4 s)))))

(defun tmuxel-sidebar--parse-probe (output)
  "Parse the probe's OUTPUT into a plist of :fg and :ports tables.
:fg maps a tty to (ARGS . SECONDS), its foreground process group's
leader and how long it has run; :ports maps a tty to the TCP ports
processes on it listen on, as \":PORT\" strings."
  (let* ((parts (split-string output "^@@lsof@@\n"))
         (fg (make-hash-table :test #'equal))
         (ports (make-hash-table :test #'equal))
         (pid-tty (make-hash-table :test #'equal)))
    (dolist (line (split-string (or (car parts) "") "\n" t))
      (when (string-match "\\` *\\([0-9]+\\) +\\([0-9]+\\) +\\(-?[0-9]+\\) +\\([-0-9:]+\\) +\\([^ ]+\\) +\\(.*?\\) *\\'"
                          line)
        (let ((pid (match-string 1 line)) (pgid (match-string 2 line))
              (tpgid (match-string 3 line)) (etime (match-string 4 line))
              (tty (match-string 5 line)) (args (match-string 6 line)))
          (unless (member tty '("??" "?" "-"))
            (puthash pid tty pid-tty)
            (when (and (equal pgid tpgid)
                       (or (equal pid pgid) (not (gethash tty fg))))
              (puthash tty (cons args (tmuxel-sidebar--etime etime)) fg))))))
    (let (pid)
      (dolist (line (split-string (or (cadr parts) "") "\n" t))
        (pcase (aref line 0)
          (?p (setq pid (substring line 1)))
          (?n (when-let* ((tty (gethash pid pid-tty))
                          ((string-match ":\\([0-9]+\\)\\'" line)))
                (let ((port (concat ":" (match-string 1 line))))
                  (unless (member port (gethash tty ports))
                    (puthash tty (append (gethash tty ports) (list port)) ports))))))))
    (list :fg fg :ports ports)))

(defun tmuxel-sidebar--probe-sentinel (proc _event)
  "Store the result of probe PROC and redraw."
  (unless (process-live-p proc)
    (let ((out (process-buffer proc)))
      (setq tmuxel-sidebar--probe-process nil)
      (when (and (eq (process-status proc) 'exit) (buffer-live-p out))
        (setq tmuxel-sidebar--probe
              (tmuxel-sidebar--parse-probe (with-current-buffer out (buffer-string))))
        (ignore-errors (tmuxel-sidebar--redraw)))
      (when (buffer-live-p out) (kill-buffer out)))))

(defun tmuxel-sidebar--run-probe ()
  "Start the `ps'/`lsof' probe, unless one is running."
  (when (and tmuxel-sidebar-probe (not (process-live-p tmuxel-sidebar--probe-process)))
    (setq tmuxel-sidebar--probe-process
          (ignore-errors
            (make-process
             :name "tmuxel-sidebar-probe"
             :buffer (generate-new-buffer " *tmuxel-sidebar-probe*")
             :command '("sh" "-c" "ps -A -o pid=,pgid=,tpgid=,etime=,tty=,args=; echo @@lsof@@; lsof -nP -iTCP -sTCP:LISTEN -Fpn 2>/dev/null; true")
             :connection-type 'pipe
             :noquery t
             :sentinel #'tmuxel-sidebar--probe-sentinel)))))

;;;; Statuses

(defun tmuxel-sidebar--program (command-line)
  "Return the program name of COMMAND-LINE, without path, dash or .exe."
  (when (and command-line (not (string-empty-p command-line)))
    (string-remove-suffix
     ".exe" (file-name-nondirectory
             (string-remove-prefix "-" (car (split-string command-line " " t)))))))

(defun tmuxel-sidebar--shell-p (program)
  "Return non-nil when PROGRAM (a name or command line) is a shell."
  (member (tmuxel-sidebar--program program) tmuxel-sidebar-shells))

(defun tmuxel-sidebar--duration (s)
  "Return S seconds compactly: <1m, 4m, 3h, 2d."
  (cond ((null s) "")
        ((< s 60) "<1m")
        ((< s 3600) (format "%dm" (/ s 60)))
        ((< s 86400) (format "%dh" (/ s 3600)))
        (t (format "%dd" (/ s 86400)))))

(defun tmuxel-sidebar--age (time)
  "Return how long ago epoch TIME was, compactly: <1m, 4m, 3h, 2d.
Minutes at the finest, so the text changes at most once a minute and
an unchanged sidebar is not redrawn under your cursor."
  (if (null time) ""
    (tmuxel-sidebar--duration (max 0 (truncate (- (float-time) time))))))

(defun tmuxel-sidebar--join (&rest parts)
  "Join the non-empty PARTS with \" · \"."
  (string-join (seq-remove (lambda (p) (or (null p) (string-empty-p p))) parts) " · "))

(defun tmuxel-sidebar--agent-label (pane)
  "Return the label of agent PANE: its given name, title or window."
  (or (tmuxel-pane-spawned-name pane)
      ;; tmux titles a pane with the host name until its program sets
      ;; one (Claude Code sets its task).
      (let ((title (string-trim (or (tmuxel-pane-title pane) "")))
            (host (or (tmuxel-pane-host pane) "")))
        (and (not (string-empty-p title))
             (not (and (not (string-empty-p host)) (string-prefix-p host title)))
             title))
      (tmuxel-pane-window-name pane)))

(defun tmuxel-sidebar-pane-status (pane)
  "Return the status of PANE: (KIND LABEL DETAIL).
LABEL names what the pane is about, DETAIL says how it is doing.
KIND is the agent's state; failed, for a pane that exited non-zero;
agent, for a coding agent that publishes no state; serving, running,
failed or ok by its command; else idle."
  (let* ((tty (and (tmuxel-pane-tty pane) (tmuxel--tty-key (tmuxel-pane-tty pane))))
         (fg-table (plist-get tmuxel-sidebar--probe :fg))
         (port-table (plist-get tmuxel-sidebar--probe :ports))
         (fg (and tty fg-table (gethash tty fg-table)))
         (fg-args (and fg (tmuxel--shorten-command (car fg))))
         (ports (and tty port-table (gethash tty port-table)))
         (program (or fg-args (tmuxel-pane-command pane)))
         (shell (tmuxel-sidebar--shell-p program))
         (cmd (tmuxel-pane-cmd pane))
         (cmd-state (tmuxel-pane-cmd-state pane))
         (running-cmd (and (equal cmd-state "running") cmd))
         (agent (tmuxel-pane-agent pane))
         (agent-program (seq-find (lambda (p) (member p tmuxel-sidebar-agent-programs))
                                  (list (tmuxel-sidebar--program fg-args)
                                        (tmuxel-sidebar--program
                                         (tmuxel-pane-command pane))))))
    (cond
     (agent
      (list (intern agent) (tmuxel-sidebar--agent-label pane)
            (tmuxel-sidebar--join agent (tmuxel-pane-agent-name pane)
                                  (tmuxel-sidebar--age (tmuxel-pane-agent-at pane)))))
     (agent-program
      (list 'agent (tmuxel-sidebar--agent-label pane)
            (tmuxel-sidebar--join agent-program (tmuxel-sidebar--duration (cdr fg)))))
     ((tmuxel-pane-dead pane)
      (let ((status (tmuxel-pane-dead-status pane)))
        (list (if (and status (/= status 0)) 'failed 'ok)
              (or (tmuxel-pane-command pane) "")
              (if (and status (/= status 0)) (format "exited %d" status) "exited"))))
     (ports
      (list 'serving (if shell (or cmd program) (or running-cmd program))
            (tmuxel-sidebar--join (string-join ports " ")
                                  (and (not shell) (tmuxel-sidebar--duration (cdr fg))))))
     ((not shell)
      (list 'running (or running-cmd program)
            (if (and running-cmd (tmuxel-pane-cmd-started pane))
                (tmuxel-sidebar--age (tmuxel-pane-cmd-started pane))
              (tmuxel-sidebar--duration (cdr fg)))))
     ((equal cmd-state "failed")
      (list 'failed cmd
            (tmuxel-sidebar--join (format "exit %s" (tmuxel-pane-cmd-status pane))
                                  (tmuxel-sidebar--age (tmuxel-pane-cmd-finished pane)))))
     ((equal cmd-state "ok")
      (list 'ok cmd (tmuxel-sidebar--age (tmuxel-pane-cmd-finished pane))))
     (t (list 'idle (abbreviate-file-name (or (tmuxel-pane-path pane) ""))
              (file-name-nondirectory (or (tmuxel-pane-command pane) "")))))))

(defun tmuxel-sidebar--window-kind (window panes)
  "Return the status kind of WINDOW from its PANES' statuses and flags."
  (tmuxel-sidebar--most-urgent
   (append (mapcar (lambda (p) (car (tmuxel-sidebar-pane-status p))) panes)
           (list (and (tmuxel-window-bell window) 'bell)
                 (and (tmuxel-window-activity-flag window) 'activity)))))

;;;; Data

(defun tmuxel-sidebar--real-panes (snap)
  "Return SNAP's panes outside helper sessions, each pane once."
  (let ((seen (make-hash-table :test #'equal)))
    (seq-filter (lambda (p)
                  (and (not (tmuxel-helper-name-p (tmuxel-pane-session-name p)))
                       (not (gethash (tmuxel-pane-id p) seen))
                       (puthash (tmuxel-pane-id p) t seen)))
                (tmuxel-snapshot-panes snap))))

(defun tmuxel-sidebar--session-rank (snap)
  "Return a function mapping a session id to its place in SNAP's order."
  (let ((order (mapcar #'tmuxel-session-id
                       (tmuxel--sort-sessions (tmuxel-snapshot-sessions snap)))))
    (lambda (sid) (or (seq-position order sid) most-positive-fixnum))))

(defun tmuxel-sidebar--agent-p (pane)
  "Return non-nil when a coding agent is in PANE.
One that publishes @agent_state, or one of
`tmuxel-sidebar-agent-programs' that does not (state unknown)."
  (or (tmuxel-pane-agent pane)
      (eq (car (tmuxel-sidebar-pane-status pane)) 'agent)))

(defun tmuxel-sidebar-agents (snap)
  "Return the agent panes of SNAP as a tree: a list of (PANE . CHILDREN).
Roots are in session, window and pane order; a pane whose
@spawned_by names another agent pane is listed under it.  Agents
that publish no state are included (see `tmuxel-sidebar--agent-p')."
  (let* ((rank (tmuxel-sidebar--session-rank snap))
         (agents (seq-sort
                  (lambda (a b)
                    (let ((ra (funcall rank (tmuxel-pane-session-id a)))
                          (rb (funcall rank (tmuxel-pane-session-id b))))
                      (or (< ra rb)
                          (and (= ra rb)
                               (or (< (tmuxel-pane-window-index a) (tmuxel-pane-window-index b))
                                   (and (= (tmuxel-pane-window-index a)
                                           (tmuxel-pane-window-index b))
                                        (< (tmuxel-pane-index a) (tmuxel-pane-index b))))))))
                  (seq-filter #'tmuxel-sidebar--agent-p (tmuxel-sidebar--real-panes snap))))
         (ids (mapcar #'tmuxel-pane-id agents)))
    (cl-labels ((children (id)
                  (mapcar (lambda (p) (cons p (children (tmuxel-pane-id p))))
                          (seq-filter (lambda (p) (equal (tmuxel-pane-spawned-by p) id))
                                      agents))))
      (mapcar (lambda (p) (cons p (children (tmuxel-pane-id p))))
              (seq-remove (lambda (p) (member (tmuxel-pane-spawned-by p) ids))
                          agents)))))

;;;; Rendering

(defun tmuxel-sidebar--fit (left right)
  "Return LEFT and RIGHT on one line, RIGHT against the right edge.
LEFT is cut short with an ellipsis when both would not fit."
  (let* ((width (or tmuxel-sidebar--width tmuxel-sidebar-width))
         (room (- width (string-width right) 2))
         (left (if (> (string-width left) room)
                   (truncate-string-to-width left (max 8 room) nil nil "…")
                 left)))
    (concat left
            (propertize " " 'display `(space :align-to (- right ,(1+ (string-width right)))))
            right)))

(defun tmuxel-sidebar--fit-right (left right)
  "Return LEFT and RIGHT on one line, cutting RIGHT short to fit.
For a row whose name matters more than its detail."
  (let* ((width (or tmuxel-sidebar--width tmuxel-sidebar-width))
         (room (- width (string-width left) 3)))
    (if (< room 6)
        (tmuxel-sidebar--fit left "")
      (tmuxel-sidebar--fit left (if (> (string-width right) room)
                                    (truncate-string-to-width right room nil nil "…")
                                  right)))))

(defun tmuxel-sidebar--clip (string indent)
  "Return STRING cut to the window width less INDENT columns."
  (truncate-string-to-width string (max 8 (- (or tmuxel-sidebar--width tmuxel-sidebar-width)
                                             indent 1))
                            nil nil "…"))

(defun tmuxel-sidebar--row (target current lines &rest props)
  "Insert LINES as one row opening TARGET; highlight it when CURRENT.
PROPS are more text properties for the whole row."
  (let ((start (point)))
    (dolist (line lines) (insert line "\n"))
    (add-text-properties start (point)
                         `(tmuxel-target ,target mouse-face highlight
                           help-echo "RET: open  TAB: fold" ,@props))
    (when current
      (add-face-text-property start (point) 'tmuxel-sidebar-current t))))

(defun tmuxel-sidebar--fold-glyph (id)
  "Return the fold marker of session or window ID."
  (if (gethash id tmuxel-sidebar--folded)
      (tmuxel--glyph "▸" ">")
    (tmuxel--glyph "▾" "v")))

(defun tmuxel-sidebar--status-text (status)
  "Return the LABEL · DETAIL of STATUS, LABEL in its kind's face."
  (pcase-let ((`(,kind ,label ,detail) status))
    (let ((label (or label "")))
      (concat (propertize label 'face (tmuxel-sidebar--face kind))
              (if (and detail (not (string-empty-p detail)))
                  (propertize (concat (if (string-empty-p label) "" " · ") detail)
                              'face 'tmuxel-sidebar-detail)
                "")))))

(defun tmuxel-sidebar--insert-agent (node depth current-wid)
  "Insert agent NODE, a (PANE . CHILDREN), indented DEPTH levels.
Rows in window CURRENT-WID are highlighted."
  (let* ((p (car node))
         (state (tmuxel-pane-agent p))
         (status (unless state (tmuxel-sidebar-pane-status p)))
         (indent (make-string (* 2 depth) ?\s)))
    (tmuxel-sidebar--row
     (tmuxel-pane-id p) (equal (tmuxel-pane-window-id p) current-wid)
     (list (tmuxel-sidebar--fit
            (concat " " indent
                    (if (> depth 0) (concat (tmuxel--glyph "↳" ">") " ") "")
                    (tmuxel-sidebar--glyph (if state (intern state) 'agent)) " "
                    (propertize (tmuxel-sidebar--agent-label p) 'face 'tmuxel-sidebar-name))
            (propertize (format "%s:%s" (tmuxel-pane-session-name p)
                                (tmuxel-pane-window-index p))
                        'face 'tmuxel-sidebar-detail))
           (concat "   " indent (if (> depth 0) "  " "")
                   (if state
                       (concat
                        (tmuxel-agent-propertize state)
                        (propertize (concat (if (tmuxel-pane-agent-name p)
                                                (concat " · " (tmuxel-pane-agent-name p))
                                              "")
                                            (if (tmuxel-pane-agent-at p)
                                                (concat " · " (tmuxel-sidebar--age
                                                               (tmuxel-pane-agent-at p)))
                                              ""))
                                    'face 'tmuxel-sidebar-detail))
                     ;; No hook: what is known is the program and its age.
                     (propertize (tmuxel-sidebar--join "state unknown" (nth 2 status))
                                 'face 'tmuxel-sidebar-detail)))))
    (dolist (child (cdr node))
      (tmuxel-sidebar--insert-agent child (1+ depth) current-wid))))

(defun tmuxel-sidebar--insert-pane (pane home)
  "Insert the row of PANE; it is highlighted when in window HOME."
  (let ((status (tmuxel-sidebar-pane-status pane)))
    (tmuxel-sidebar--row
     (tmuxel-pane-id pane) (equal (tmuxel-pane-window-id pane) (cdr home))
     (list (tmuxel-sidebar--clip
            (concat "       "
                    (propertize (format "%d" (tmuxel-pane-index pane))
                                'face (if (tmuxel-pane-active pane) 'tmuxel-sidebar-name
                                        'tmuxel-sidebar-detail))
                    " " (tmuxel-sidebar--glyph (car status)) " "
                    (tmuxel-sidebar--status-text status))
            0)))))

(defun tmuxel-sidebar--insert-window (snap window home)
  "Insert the row of WINDOW of SNAP and, unfolded, its panes.
Rows of window HOME are highlighted.  A one-pane window shows its
pane's status on its own row instead of a pane row."
  (let* ((panes (tmuxel-snapshot-window-panes snap (tmuxel-window-session-id window)
                                              (tmuxel-window-id window)))
         (single (<= (length panes) 1))
         (kind (tmuxel-sidebar--window-kind window panes))
         (wid (tmuxel-window-id window))
         (current (equal wid (cdr home)))
         (name (concat (propertize (format "%d" (tmuxel-window-index window))
                                   'face (if (tmuxel-window-active window)
                                             'tmuxel-sidebar-name 'tmuxel-sidebar-detail))
                       " " (tmuxel-sidebar--glyph kind) " "
                       (propertize (tmuxel-window-name window)
                                   'face (if current 'tmuxel-sidebar-name 'default)))))
    (tmuxel-sidebar--row
     (tmuxel-window-target window) current
     (if single
         (list (tmuxel-sidebar--fit-right
                (concat "     " name)
                (if panes (tmuxel-sidebar--status-text
                           (tmuxel-sidebar-pane-status (car panes)))
                  "")))
       (list (tmuxel-sidebar--fit
              (concat "   " (tmuxel-sidebar--fold-glyph wid) " " name)
              (propertize (format "%d panes" (length panes)) 'face 'tmuxel-sidebar-detail))))
     'tmuxel-fold (and (not single) wid))
    (unless (or single (gethash wid tmuxel-sidebar--folded))
      (dolist (p panes) (tmuxel-sidebar--insert-pane p home)))))

(defun tmuxel-sidebar--insert-session (snap s home)
  "Insert session S of SNAP and, unfolded, its windows; HOME is highlighted."
  (let* ((sid (tmuxel-session-id s))
         (windows (tmuxel-snapshot-session-windows snap sid))
         (kind (tmuxel-sidebar--most-urgent
                (mapcar (lambda (w)
                          (tmuxel-sidebar--window-kind
                           w (tmuxel-snapshot-window-panes snap sid (tmuxel-window-id w))))
                        windows)))
         (active (tmuxel-snapshot-active-window snap sid))
         (path (and active (tmuxel-window-path active)))
         (branch (tmuxel--git-branch path)))
    (tmuxel-sidebar--row
     sid (equal sid (car home))
     (list (tmuxel-sidebar--fit
            (concat " " (tmuxel-sidebar--fold-glyph sid) " "
                    (tmuxel-sidebar--glyph kind) " "
                    (propertize (tmuxel-session-name s) 'face 'tmuxel-sidebar-name))
            (propertize (concat (tmuxel--count (length windows) "window")
                                (if (> (or (tmuxel-session-attached s) 0) 0)
                                    " · attached" ""))
                        'face 'tmuxel-sidebar-detail))
           (tmuxel-sidebar--clip
            (propertize (concat "     " (tmuxel-sidebar--join
                                         (and path (abbreviate-file-name path))
                                         (and (not (string-empty-p branch)) branch)))
                        'face 'tmuxel-sidebar-detail)
            0))
     'tmuxel-fold sid)
    (unless (gethash sid tmuxel-sidebar--folded)
      (dolist (w windows) (tmuxel-sidebar--insert-window snap w home)))))

(defun tmuxel-sidebar--current-home ()
  "Return the home (SESSION-ID . WINDOW-ID) of the window you are in."
  (let* ((sidebar (get-buffer-window tmuxel-sidebar-buffer-name))
         (win (if (eq (selected-window) sidebar)
                  (get-mru-window nil nil t)
                (selected-window))))
    (and (window-live-p win)
         (buffer-local-value 'tmuxel--home (window-buffer win)))))

(defun tmuxel-sidebar--heading (title right)
  "Insert the heading TITLE with RIGHT against the right edge."
  (insert (tmuxel-sidebar--fit (propertize (concat " " title) 'face 'tmuxel-sidebar-heading)
                               (or right ""))
          "\n"))

(defun tmuxel-sidebar--render (snap)
  "Fill the current buffer with the sidebar of SNAP."
  (let* ((home (tmuxel-sidebar--current-home))
         (tmuxel--extras (list :branches (make-hash-table :test #'equal)))
         (agents (tmuxel-sidebar-agents snap))
         (sessions (tmuxel--sort-sessions (tmuxel-snapshot-sessions snap))))
    (tmuxel-sidebar--heading "agents" (tmuxel-agent-summary))
    (if agents
        (dolist (node agents)
          (tmuxel-sidebar--insert-agent node 0 (cdr home)))
      (insert (propertize "   none" 'face 'tmuxel-sidebar-detail) "\n"))
    (insert "\n")
    (tmuxel-sidebar--heading
     "tmux" (propertize (tmuxel--count (length sessions) "session")
                        'face 'tmuxel-sidebar-detail))
    (dolist (s sessions)
      (tmuxel-sidebar--insert-session snap s home))))

;;;; Redrawing in place

(defun tmuxel-sidebar--row-starts ()
  "Return the start positions of the rows, in order."
  (let (starts (pos (point-min)) prev)
    (while (< pos (point-max))
      (let ((target (get-text-property pos 'tmuxel-target)))
        (when (and target (not (equal target prev)))
          (push pos starts))
        (setq prev target
              pos (or (next-single-property-change pos 'tmuxel-target) (point-max)))))
    (nreverse starts)))

(defun tmuxel-sidebar--find (target)
  "Return the start of TARGET's row, or nil.
Not `text-property-any': it compares with `eq', and a target is a
string that a redraw makes anew."
  (seq-find (lambda (pos) (equal (get-text-property pos 'tmuxel-target) target))
            (tmuxel-sidebar--row-starts)))

(defun tmuxel-sidebar--place (pos)
  "Return where POS is: (TARGET LINES-INTO-ROW COLUMN LINE).
TARGET is the row's, or nil between rows; LINE is the line number."
  (save-excursion
    (goto-char pos)
    (let* ((target (get-text-property (point) 'tmuxel-target))
           (column (current-column))
           (line (line-number-at-pos))
           (into (if target
                     (let ((start (if (and (> (point) (point-min))
                                           (equal (get-text-property (1- (point))
                                                                     'tmuxel-target)
                                                  target))
                                      (or (previous-single-property-change
                                           (point) 'tmuxel-target)
                                          (point-min))
                                    (point))))
                       (count-lines start (line-beginning-position)))
                   0)))
      (list target into column line))))

(defun tmuxel-sidebar--restore (place)
  "Return the position of PLACE from `tmuxel-sidebar--place' in the new text.
The same line and column of the same row when the row is still there,
else the same line number."
  (pcase-let ((`(,target ,into ,column ,line) place))
    (save-excursion
      (if-let* ((start (and target (tmuxel-sidebar--find target))))
          (let ((end (or (next-single-property-change start 'tmuxel-target)
                         (point-max))))
            (goto-char start)
            (forward-line into)
            (when (>= (point) end) (goto-char start)))
        (goto-char (point-min))
        (forward-line (1- line)))
      (move-to-column column)
      (point))))

(defun tmuxel-sidebar--redraw (&optional snap)
  "Redraw the sidebar buffer from SNAP, leaving every cursor where it was.
Nothing is touched when the text would not change."
  (when-let* ((buffer (get-buffer tmuxel-sidebar-buffer-name)))
    (let ((snap (or snap tmuxel-sidebar--snap (tmuxel-snapshot))))
      (setq tmuxel-sidebar--snap snap)
      (unless tmuxel-agent-counts
        (setq tmuxel-agent-counts (tmuxel-agent--count snap)))
      (let* ((win (get-buffer-window buffer t))
             (text (let ((tmuxel-sidebar--width
                          (if win (window-max-chars-per-line win) tmuxel-sidebar-width)))
                     (with-temp-buffer
                       (tmuxel-sidebar--render snap)
                       (buffer-string)))))
        (with-current-buffer buffer
          (unless (equal-including-properties text (buffer-string))
            (let* ((wins (get-buffer-window-list buffer nil t))
                   (places (mapcar (lambda (w)
                                     (list w (tmuxel-sidebar--place (window-point w))
                                           (window-start w)))
                                   wins))
                   (here (tmuxel-sidebar--place (point)))
                   (inhibit-read-only t))
              (erase-buffer)
              (insert text)
              (goto-char (tmuxel-sidebar--restore here))
              (pcase-dolist (`(,w ,place ,start) places)
                (set-window-start w (min start (point-max)) t)
                (set-window-point w (tmuxel-sidebar--restore place))))))))))

;;;; Keeping it current

(defun tmuxel-sidebar--visible-p ()
  "Return non-nil when the sidebar is on screen."
  (when-let* ((buffer (get-buffer tmuxel-sidebar-buffer-name)))
    (get-buffer-window buffer 'visible)))

(defun tmuxel-sidebar-refresh ()
  "Take a fresh snapshot and redraw, when the sidebar is visible.
The `ps'/`lsof' probe runs too; its result redraws when it arrives."
  (interactive)
  (if (not (get-buffer tmuxel-sidebar-buffer-name))
      (tmuxel-sidebar--stop)
    (when (tmuxel-sidebar--visible-p)
      (ignore-errors
        (let ((snap (tmuxel-snapshot)))
          (setq tmuxel-agent-counts (tmuxel-agent--count snap))
          (tmuxel-sidebar--redraw snap)))
      (tmuxel-sidebar--run-probe))))

(defun tmuxel-sidebar--on-reconcile (snap)
  "Redraw the visible sidebar from SNAP after a reconcile."
  (when (tmuxel-sidebar--visible-p)
    (ignore-errors (tmuxel-sidebar--redraw snap))))

(defun tmuxel-sidebar--on-selection (&rest _)
  "Move the highlight to the window you are in."
  (when (and tmuxel-sidebar--snap (tmuxel-sidebar--visible-p))
    (ignore-errors (tmuxel-sidebar--redraw tmuxel-sidebar--snap))))

(defun tmuxel-sidebar--start ()
  "Start following tmux for the new sidebar."
  (add-hook 'tmuxel-reconcile-functions #'tmuxel-sidebar--on-reconcile)
  (add-hook 'window-selection-change-functions #'tmuxel-sidebar--on-selection)
  (when (and tmuxel-sidebar-refresh-interval (not (timerp tmuxel-sidebar--timer)))
    (setq tmuxel-sidebar--timer
          (run-at-time tmuxel-sidebar-refresh-interval tmuxel-sidebar-refresh-interval
                       #'tmuxel-sidebar-refresh))))

(defun tmuxel-sidebar--stop ()
  "Stop following tmux; the sidebar is gone."
  (remove-hook 'tmuxel-reconcile-functions #'tmuxel-sidebar--on-reconcile)
  (remove-hook 'window-selection-change-functions #'tmuxel-sidebar--on-selection)
  (when (timerp tmuxel-sidebar--timer) (cancel-timer tmuxel-sidebar--timer))
  (setq tmuxel-sidebar--timer nil tmuxel-sidebar--snap nil))

;;;; Commands

(defun tmuxel-sidebar--target ()
  "Return the target of the row at point, or signal a `user-error'."
  (or (get-text-property (point) 'tmuxel-target)
      (user-error "Nothing to open on this line")))

(defun tmuxel-sidebar-open (&optional event)
  "Open the row at point, or the one clicked with EVENT, in its buffer.
A session opens its current window, a pane its window with the pane
selected.  The buffer is shown in the window you were last in."
  (interactive (list last-nonmenu-event))
  (when (and event (mouse-event-p event))
    (posn-set-point (event-end event)))
  (let ((target (tmuxel-sidebar--target))
        (win (get-mru-window nil nil t)))
    (when (window-live-p win) (select-window win))
    (tmuxel-open target)))

(defun tmuxel-sidebar--fold-id ()
  "Return the session or window id to fold for the row at point."
  (or (get-text-property (point) 'tmuxel-fold)
      (let ((target (get-text-property (point) 'tmuxel-target)))
        (and target (string-prefix-p "%" target) tmuxel-sidebar--snap
             (when-let* ((p (seq-find (lambda (p) (equal (tmuxel-pane-id p) target))
                                      (tmuxel-snapshot-panes tmuxel-sidebar--snap))))
               (tmuxel-pane-window-id p))))))

(defun tmuxel-sidebar-toggle ()
  "Fold or unfold the session or window at point; on a pane, its window."
  (interactive)
  (let ((id (or (tmuxel-sidebar--fold-id) (user-error "Nothing to fold on this line"))))
    (if (gethash id tmuxel-sidebar--folded)
        (remhash id tmuxel-sidebar--folded)
      (puthash id t tmuxel-sidebar--folded))
    (tmuxel-sidebar--redraw)
    (when-let* ((pos (seq-find (lambda (pos) (equal (get-text-property pos 'tmuxel-fold) id))
                               (tmuxel-sidebar--row-starts))))
      (goto-char pos)
      (when-let* ((win (get-buffer-window (current-buffer))))
        (set-window-point win pos)))))

(defun tmuxel-sidebar-toggle-all ()
  "Fold every window with panes, or unfold everything when anything is folded."
  (interactive)
  (if (> (hash-table-count tmuxel-sidebar--folded) 0)
      (clrhash tmuxel-sidebar--folded)
    (when tmuxel-sidebar--snap
      (dolist (w (tmuxel-snapshot-windows tmuxel-sidebar--snap))
        (when (> (or (tmuxel-window-panes w) 0) 1)
          (puthash (tmuxel-window-id w) t tmuxel-sidebar--folded)))))
  (tmuxel-sidebar--redraw))

(defun tmuxel-sidebar-act ()
  "Choose an action to run on the row at point."
  (interactive)
  (tmuxel-act (tmuxel-sidebar--target))
  (tmuxel-sidebar-refresh))

(defun tmuxel-sidebar--move (n)
  "Move point N rows forward (backward when negative)."
  (when-let* ((starts (tmuxel-sidebar--row-starts)))
    (let* ((pt (point))
           ;; The row point is on: the last one starting at or before it,
           ;; -1 above the first row (on a heading).
           (current (1- (or (cl-position-if (lambda (s) (> s pt)) starts)
                            (length starts))))
           (to (if (and (< current 0) (> n 0)) (1- n) (+ current n))))
      (goto-char (nth (max 0 (min (1- (length starts)) to)) starts)))))

(defun tmuxel-sidebar-next (n)
  "Move to the next row; with N, the Nth."
  (interactive "p")
  (tmuxel-sidebar--move n))

(defun tmuxel-sidebar-previous (n)
  "Move to the previous row; with N, the Nth."
  (interactive "p")
  (tmuxel-sidebar--move (- n)))

(defvar-keymap tmuxel-sidebar-mode-map
  :doc "Keymap of `tmuxel-sidebar-mode'.
Evil's normal state shadows these keys; to use them there, bind them
in this map with `evil-define-key*' for the normal state."
  :parent special-mode-map
  "RET" #'tmuxel-sidebar-open
  "<mouse-1>" #'tmuxel-sidebar-open
  "TAB" #'tmuxel-sidebar-toggle
  "<backtab>" #'tmuxel-sidebar-toggle-all
  "n" #'tmuxel-sidebar-next
  "p" #'tmuxel-sidebar-previous
  "." #'tmuxel-sidebar-act
  "a" #'tmuxel-agent-next
  "g" #'tmuxel-sidebar-refresh)

(define-derived-mode tmuxel-sidebar-mode special-mode "tmuxel-sidebar"
  "Major mode of the tmuxel sidebar.

\\{tmuxel-sidebar-mode-map}"
  (setq-local truncate-lines t
              revert-buffer-function (lambda (&rest _) (tmuxel-sidebar-refresh)))
  (setq-local mode-line-format nil)
  (add-hook 'kill-buffer-hook #'tmuxel-sidebar--stop nil t))

;;;###autoload
(defun tmuxel-sidebar ()
  "Toggle the sidebar of coding agents and the tmux tree."
  (interactive)
  (if-let* ((win (get-buffer-window tmuxel-sidebar-buffer-name)))
      (delete-window win)
    (let ((buffer (get-buffer-create tmuxel-sidebar-buffer-name)))
      (with-current-buffer buffer
        (unless (derived-mode-p 'tmuxel-sidebar-mode) (tmuxel-sidebar-mode)))
      (display-buffer-in-side-window
       buffer `((side . ,tmuxel-sidebar-side) (slot . 0)
                (window-width . ,tmuxel-sidebar-width)
                (preserve-size . (t . nil))
                (window-parameters . ((no-delete-other-windows . t)))))
      (tmuxel-sidebar--start)
      (setq tmuxel-sidebar--snap nil)
      (tmuxel-sidebar-refresh)
      buffer)))

(provide 'tmuxel-sidebar)

;;; tmuxel-sidebar.el ends here
