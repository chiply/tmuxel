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
;;   how long it has been in it, its model and effort, its cost and
;;   context use (`tmuxel-agent-meta-options'); agents an agent opened
;;   (@spawned_by) are nested under it, and so are its subagents and
;;   background commands (`tmuxel-sidebar-tasks').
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
;; A bar in the first column marks the rows Emacs shows: heavy for the
;; window you are in, light for other tmuxel buffers on screen.
;;
;; RET or a click opens a row in its tmuxel buffer, a subagent's
;; transcript or a background command's output; TAB folds; n and p
;; move between rows; c, r, D, |, _, s, <, >, b, z, x, v and R act on
;; the row (`?' lists them, `.' offers every action); a jumps to the
;; agent that wants you; g refreshes.
;;
;; It is also where you rearrange tmux.  m marks rows (u and U unmark);
;; w picks up the marked rows, or the row at point, and y drops them
;; after the row you move to, Y before it: windows land exactly there,
;; in any session, panes join the window, sessions take that place in
;; the list.  M does the same with the destination named in the
;; minibuffer.  < and > move a window, or a session, one place.  D
;; kills the marked rows.  e edits the whole tree as text, the way
;; wdired edits a directory (`tmuxel-edit').  It refreshes every
;; `tmuxel-sidebar-refresh-interval' seconds while it is on screen, and
;; after the monitor's reconciles.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'tmuxel-tmux)
(require 'tmuxel-terminal)
(require 'tmuxel-annotate)
(require 'tmuxel-agent)
(require 'tmuxel-actions)
(require 'tmuxel-transcript)
(require 'tmuxel-arrange)
(require 'tmuxel-edit)


(defvar tmuxel-reconcile-functions)
(defvar hl-line-range-function)
(declare-function hl-line-highlight "hl-line")
(declare-function global-hl-line-highlight "hl-line")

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

(defcustom tmuxel-sidebar-task-linger 900
  "Seconds a finished subagent or background command stays listed.
Only for an agent that does not publish when you last prompted it
\(@agent_prompt_at); otherwise the tasks of that prompt stay, and
those of earlier prompts go unless they are still running."
  :type 'natnum)

(defcustom tmuxel-sidebar-task-limit nil
  "Most subagents and background commands listed under one agent, or nil.
With nil, all of them; with a number, the newest ones."
  :type '(choice (const :tag "All" nil) natnum))

(defcustom tmuxel-sidebar-group-done nil
  "Fewest finished tasks of an agent that share one row, or nil.
The row counts them (\"8 done\") and comes after the tasks that still
run or failed.  It starts folded; unfold it to see each.  With nil,
every finished task has a row of its own."
  :type '(choice (const :tag "Never" nil) natnum))

(defcustom tmuxel-sidebar-fade nil
  "Faces for the names of agents that have been idle a while, or nil.
A list of (SECONDS . FACE), shortest first: an agent idle for at least
SECONDS has its name in FACE, over `tmuxel-sidebar-agent'.  The last
one that applies wins.  Agents in any other state do not fade.  For
example, after an hour and after a day:

  (setq tmuxel-sidebar-fade \\='((3600 . tmuxel-sidebar-old)
                               (86400 . tmuxel-sidebar-older)))"
  :type '(alist :key-type (natnum :tag "Seconds") :value-type face))

(defcustom tmuxel-sidebar-agent-functions nil
  "Functions that add to an agent's row in the sidebar.
Each is called with the agent's `tmuxel-pane' and returns a string, or
nil to add nothing.  The strings go on the row's third line, after the
agent's cost and context use, separated by \" · \"; give them faces of
their own.  An error in one is ignored."
  :type 'hook
  :group 'tmuxel)

(defcustom tmuxel-sidebar-bars t
  "Whether the sidebar draws bars at rows whose buffers are on screen.
One bar marks the terminal, a second one the companion, if there is
a `tmuxel-sidebar-companion-function'.  Set this to nil to show it
another way, in the margin for example.  With or without the bars the
rows carry text properties that say it: `tmuxel-shown' is `selected'
for the terminal you are in and `shown' for others on screen, and
`tmuxel-companion' is t where the companion is.  Draw from them in
`tmuxel-sidebar-redraw-hook'."
  :type 'boolean)

(defcustom tmuxel-sidebar-redraw-hook nil
  "Hook run in the sidebar buffer each time its text has been redrawn.
A redraw replaces all of the text, so this is where to put back what
was attached to it, such as overlays.  It does not run when the text
would not have changed."
  :type 'hook)

(defcustom tmuxel-sidebar-companion-function nil
  "Function that says whether a pane's companion view is on screen, or nil.
A companion is whatever else you open for a pane: the diff of what its
agent changed, its log.  The function is called with a `tmuxel-pane'
and returns non-nil when Emacs shows that pane's companion.  Its row,
and those of its window and session, then get a second bar, in
`tmuxel-sidebar-companion', next to the bar of rows whose terminal is
on screen: both bars on one row mean the two belong together.  With
nil the sidebar has no column for it.  An error in it is ignored."
  :type '(choice (const :tag "None" nil) function))

(defcustom tmuxel-sidebar-initially-folded nil
  "What the sidebar shows folded until you unfold it.
A list of node types: `agents' and `tmux' are the two sections,
`session' and `window' rows of the tmux tree, `agent' an agent's
subagents and background commands.  Or a function called with the
TYPE and the node's id that returns non-nil to fold.  What you fold
or unfold yourself stays so, whatever this says, until the node goes
away.  For example, to keep the tmux tree closed until you want it:

  (setq tmuxel-sidebar-initially-folded \\='(tmux))"
  :type '(choice (set (const :tag "The agents section" agents)
                      (const :tag "The tmux section" tmux)
                      (const :tag "Sessions" session)
                      (const :tag "Windows with panes" window)
                      (const :tag "An agent's tasks" agent))
                 function))

(defcustom tmuxel-sidebar-shells '("zsh" "bash" "fish" "sh" "dash" "ksh" "nu" "xonsh")
  "Program names counted as a shell waiting at its prompt."
  :type '(repeat string))

;;;; Faces

;; One face for each thing a row can name, so that each can have a font
;; of its own.  Give `tmuxel-sidebar' the family the others' are metrically
;; compatible with: it is the default face of the whole buffer.

(defface tmuxel-sidebar '((t))
  "Face of the whole sidebar, under every other.
Give it a font family to set the sidebar in."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-heading '((t :inherit shadow))
  "Face of the section headings."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-heading-line '((t))
  "Face of the whole line of a section heading, under the others.
With a background and `:extend' it makes a band."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-tree '((t :inherit shadow))
  "Face of the lines that join a row to those under it."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-session '((t :inherit tmuxel-sidebar-name))
  "Face of tmux session names."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-agent '((t :inherit tmuxel-sidebar-name))
  "Face of agents' names."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-subagent '((t))
  "Face of what a subagent was asked to do."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-command '((t))
  "Face of an agent's background command."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-old '((t :inherit shadow))
  "Face for the name of an agent idle for long; see `tmuxel-sidebar-fade'.")

(defface tmuxel-sidebar-older '((t :inherit shadow :weight normal))
  "Face for the name of an agent idle for longer; see `tmuxel-sidebar-fade'.")

(defface tmuxel-sidebar-note '((t))
  "Face of the note you put on an agent; see `tmuxel-sidebar-note'."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-link-waits '((t :inherit default))
  "Face of the link from an agent to one it waits for.")

(defface tmuxel-sidebar-link-message '((t :inherit tmuxel-sidebar-detail))
  "Face of the link from an agent to one it sent a message.")

(defface tmuxel-sidebar-link-files '((t :inherit tmuxel-sidebar-tree))
  "Face of the link between agents that edited the same files.")

(defface tmuxel-sidebar-window '((t))
  "Face of tmux window names.
`tmuxel-sidebar-name' goes over it while Emacs shows the window."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-name-icon '((t))
  "Face of an icon that is part of a tmux window's name.
Some tmux plugins put one there, from an icon font.")

(defface tmuxel-sidebar-number '((t :inherit tmuxel-sidebar-detail))
  "Face of figures: ages, costs, counts, indexes."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-name '((t :weight bold))
  "Face of session names and agent labels."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-fold '((t :inherit shadow))
  "Face of the fold markers.")

(defface tmuxel-sidebar-detail '((t :inherit shadow))
  "Face of details: paths, counts, ages."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-shown '((t :inherit font-lock-keyword-face :weight bold))
  "Face of the bar marking rows that an Emacs window shows.
The bar is drawn in the row's first column; the row of the window
you are in gets the heavier bar."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-companion '((t :inherit default :weight bold))
  "Face of the second bar, marking rows whose companion is on screen.
See `tmuxel-sidebar-companion-function'."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-marked '((t :inherit match))
  "Face of the rows you marked (\\<tmuxel-sidebar-mode-map>\\[tmuxel-sidebar-mark])."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-held '((t :inherit region))
  "Face of the rows you picked up, until you drop them."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-model '((t :inherit default))
  "Face of an agent's model and effort level."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-tight '((t :inherit warning :weight normal))
  "Face of an agent's context use once it passes 75%."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-full '((t :inherit error :weight normal))
  "Face of an agent's context use once it passes 90%."
  :group 'tmuxel-sidebar)

(defface tmuxel-sidebar-failed '((t :inherit error :weight bold))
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
  "What you folded or unfolded: a node's id to `folded' or `open'.
Ids are tmux's (`$1', `@3', `%7') and the sections' (`agents', `tmux');
a node not here is as `tmuxel-sidebar-initially-folded' says.")

(defcustom tmuxel-sidebar-gauge nil
  "Cells of the gauge of an agent's context use, or nil for none.
It takes the place of \"ctx\" before the percentage, and steps by half
a cell.  A narrow sidebar gets a shorter one, of 4 cells at least; how
long depends on the window alone, not on what there is to show."
  :type '(choice (const :tag "No gauge" nil) natnum))

(defcustom tmuxel-sidebar-columns nil
  "Non-nil lines up the figures on the third line of agents.
Cost, context use and what `tmuxel-sidebar-agent-functions' add each
start in a column of their own, with room left where one is missing.
With nil they follow one another, a dot between them."
  :type 'boolean)

(defcustom tmuxel-sidebar-agent-icons t
  "Whether agents have their icon in the agents section too.
Every row at the top of that section is an agent.  Without the icon, an
agent's name lines up with the lines below it.  The icon is the one
`tmuxel-icon-functions' give for `agent-pane'; the tmux section, where
it tells agents from other panes, always has it."
  :type 'boolean)

(defcustom tmuxel-sidebar-short-location nil
  "Non-nil shows where an agent is as 3, not work:3, where that is enough.
That is while all agents are in one tmux session."
  :type 'boolean)

(defcustom tmuxel-sidebar-count-idle nil
  "Non-nil counts idle agents too in the heading of the agents section.
They are left out where the window has no room for them."
  :type 'boolean)

(defcustom tmuxel-sidebar-repeat-agent-state t
  "Whether the tmux section spells out the state of agents.
Their icon says it either way.  With nil the words are left to the
agents section, and come back while that is folded."
  :type 'boolean)

(defcustom tmuxel-sidebar-one-line-sessions nil
  "Non-nil gives tmux sessions one line, with their directory and branch.
How many windows a session has is then shown while it is folded.  With
nil the directory has a second line, and the first says how many windows
there are and whether the session is attached."
  :type 'boolean)

;; Links: what connects agents beyond who started whom, which the tree
;; shows.  They can form any graph, so each is a rail beside the rows.

(defcustom tmuxel-sidebar-links nil
  "Rails of links between agents to draw side by side, or nil for no links.
A link is drawn to the right of the agents, from one's row to the
other's; those that need more rails than this are left out.  What links
there are is up to `tmuxel-sidebar-link-functions'."
  :type '(choice (const :tag "No links" nil) natnum))

(defcustom tmuxel-sidebar-link-functions '(tmuxel-sidebar-published-links)
  "Functions that return the links between agents.
Each is called with the list of agent panes and returns a list of
\(FROM TO KIND), pane ids and a symbol of `tmuxel-sidebar-link-kinds'."
  :type '(repeat function))

(defcustom tmuxel-sidebar-link-kinds
  '((waits :face tmuxel-sidebar-link-waits :heavy t :arrow t)
    (message :face tmuxel-sidebar-link-message :arrow t :relatives nil)
    (files :face tmuxel-sidebar-link-files))
  "How to draw each kind of link: (KIND . PLIST), the most telling first.
:face is its face, :heavy non-nil draws it with heavy lines, and :arrow
non-nil points at the agent it leads to; a string is the arrow to use,
for a sidebar whose font is not the frame's.  With :relatives nil it is not
drawn between an agent and one it started, which the tree connects.
Where rails cross or run short, kinds that come first win.  A kind not
listed is not drawn."
  :type '(alist :key-type symbol :value-type plist))

;; The frames are shown by overlays: text properties would make every
;; frame a change of the buffer, and the next redraw a change too.

(defcustom tmuxel-sidebar-spinner nil
  "Frames of a spinner in place of the icon of whatever is working, or nil.
A list of strings, shown in turn, `tmuxel-sidebar-spinner-interval'
seconds each.  They should be as wide and as high as the icon, or rows
will shift: check that the font of the sidebar has them."
  :type '(choice (const :tag "No spinner" nil)
                 (const :tag "Half circle" ("◐" "◓" "◑" "◒"))
                 (const :tag "Line" ("|" "/" "-" "\\"))
                 (repeat :tag "Frames" string)))

(defcustom tmuxel-sidebar-spinner-interval 0.25
  "Seconds each frame of `tmuxel-sidebar-spinner' shows.
Every frame has Emacs redisplay the sidebar, however many spinners
there are, so a small value costs the most."
  :type 'number)

(defvar tmuxel-sidebar--reserved 0
  "Columns kept free at the right edge while rendering, for links.")

(defvar tmuxel-sidebar--cost-width 6
  "Columns of the widest cost while the agents are drawn.
See `tmuxel-sidebar-columns'.")

(defvar tmuxel-sidebar--one-session nil
  "Non-nil while agents that are all in one tmux session are drawn.
See `tmuxel-sidebar-short-location'.")

(defvar tmuxel-sidebar--width nil
  "Width of the window being rendered for, while rendering.")

(defvar tmuxel-sidebar--shown nil
  "While rendering, a table of session and window ids Emacs shows.
The value is `selected' for the window you are in and its session,
`shown' for any other on screen.")

(defvar tmuxel-sidebar--companions nil
  "While rendering, a table of the targets whose companion is on screen.
Nil without `tmuxel-sidebar-companion-function'.")

(defvar tmuxel-sidebar--path nil
  "While rendering a session, the directory its own row shows.
Rows under it leave that one out.")

(defvar tmuxel-sidebar--owner nil
  "While rendering an agent's tasks, the target of the agent.
They get its companion bar, as they get its other one.")

(defvar tmuxel-sidebar--marked nil
  "Targets of the rows you marked, in the order you marked them.")

(defvar tmuxel-sidebar--held nil
  "Targets you picked up, to drop with `tmuxel-sidebar-drop'.")

(defvar tmuxel-sidebar--task-cache (make-hash-table :test #'equal)
  "Task files read so far: path to (MTIME SIZE . TASKS).")

(defvar tmuxel-sidebar--transcript-cache (make-hash-table :test #'equal)
  "Subagent transcripts read so far: path to (OFFSET . STATS).
OFFSET is how far the file has been read; STATS is the plist of
`tmuxel-sidebar--transcript-stats'.")

;;;; Status kinds

(defconst tmuxel-sidebar-kinds
  '((blocked tmuxel-agent-blocked)
    (failed tmuxel-sidebar-failed)
    (done tmuxel-agent-done)
    (bell tmuxel-sidebar-bell)
    (working tmuxel-agent-working)
    (running tmuxel-sidebar-running)
    (agent tmuxel-sidebar-running)
    (serving tmuxel-sidebar-serving)
    (activity tmuxel-sidebar-activity)
    (ok tmuxel-sidebar-ok)
    (idle tmuxel-sidebar-idle))
  "Status kinds, most urgent first: (KIND FACE).
Their icons are `tmuxel-icon's.")

(defun tmuxel-sidebar--rank (kind)
  "Return the urgency rank of KIND, 0 most urgent."
  (or (cl-position kind tmuxel-sidebar-kinds :key #'car)
      (length tmuxel-sidebar-kinds)))

(defun tmuxel-sidebar--most-urgent (kinds)
  "Return the most urgent of KINDS, or `idle' when there are none."
  (or (car (seq-sort-by #'tmuxel-sidebar--rank #'< (delq nil kinds))) 'idle))

(defun tmuxel-sidebar--face (kind)
  "Return the face of status KIND."
  (nth 1 (assq kind tmuxel-sidebar-kinds)))

(defun tmuxel-sidebar--glyph (kind)
  "Return the icon of status KIND, in its face.
The face goes first, so its colour wins over an icon's own while an
icon font's family still applies."
  (let ((icon (or (tmuxel-icon kind) (tmuxel-icon 'idle) " ")))
    (add-face-text-property 0 (length icon)
                            (or (tmuxel-sidebar--face kind) 'tmuxel-sidebar-idle)
                            nil icon)
    (if (eq kind 'working)
        (propertize icon 'tmuxel-spinner t)
      icon)))

;;;; Spinner

(defvar tmuxel-sidebar--spinner-timer nil
  "Timer of the spinner's next frame, or nil while nothing spins.")

(defvar tmuxel-sidebar--spinner-frame 0
  "How many frames the spinner has shown.")

(defvar-local tmuxel-sidebar--spinners nil
  "Overlays showing the spinner, one for each working row.")

(defun tmuxel-sidebar--spinner-string ()
  "Return the frame of the spinner to show now."
  (nth (mod tmuxel-sidebar--spinner-frame (length tmuxel-sidebar-spinner))
       tmuxel-sidebar-spinner))

(defun tmuxel-sidebar--spin-stop ()
  "Stop the spinner's timer."
  (when (timerp tmuxel-sidebar--spinner-timer)
    (cancel-timer tmuxel-sidebar--spinner-timer))
  (setq tmuxel-sidebar--spinner-timer nil))

(defun tmuxel-sidebar--spin-place ()
  "Put the spinner on every working row of the current buffer.
For after its text was replaced."
  (mapc #'delete-overlay tmuxel-sidebar--spinners)
  (setq tmuxel-sidebar--spinners nil)
  (when tmuxel-sidebar-spinner
    (let ((pos (point-min)))
      (while (setq pos (text-property-any pos (point-max) 'tmuxel-spinner t))
        (let* ((end (next-single-property-change pos 'tmuxel-spinner nil (point-max)))
               (ov (make-overlay pos end nil t)))
          (overlay-put ov 'display (tmuxel-sidebar--spinner-string))
          (push ov tmuxel-sidebar--spinners)
          (setq pos end))))))

(defun tmuxel-sidebar--spin-start ()
  "Start the spinner's timer if a spinner is to be seen and it is not running."
  ;; The option was turned on or off since the text last changed.
  (unless (eq (null tmuxel-sidebar-spinner) (null tmuxel-sidebar--spinners))
    (tmuxel-sidebar--spin-place))
  (when (and tmuxel-sidebar-spinner
             tmuxel-sidebar--spinners
             (not tmuxel-sidebar--spinner-timer)
             (get-buffer-window nil 'visible))
    (setq tmuxel-sidebar--spinner-timer
          (run-with-timer tmuxel-sidebar-spinner-interval
                          tmuxel-sidebar-spinner-interval
                          #'tmuxel-sidebar--spin))))

(defun tmuxel-sidebar--spin ()
  "Show the next frame of the spinner, or stop when there is none to see.
The next redraw of a visible sidebar starts it again."
  (let ((buffer (get-buffer tmuxel-sidebar-buffer-name)))
    (if (not (and tmuxel-sidebar-spinner
                  buffer
                  (buffer-local-value 'tmuxel-sidebar--spinners buffer)
                  (get-buffer-window buffer 'visible)))
        (tmuxel-sidebar--spin-stop)
      ;; Hold still while a minibuffer is in use.
      (unless (active-minibuffer-window)
        (setq tmuxel-sidebar--spinner-frame (1+ tmuxel-sidebar--spinner-frame))
        (let ((frame (tmuxel-sidebar--spinner-string)))
          (dolist (ov (buffer-local-value 'tmuxel-sidebar--spinners buffer))
            (overlay-put ov 'display frame)))))))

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

(defun tmuxel-sidebar--session-name (pane)
  "Return the name of agent PANE's own session, whole if possible.
An agent may publish it cut short with an ellipsis while the title it
gives its pane has all of it."
  (when-let* ((name (tmuxel-pane-agent-session pane)))
    (if-let* (((string-suffix-p "…" name))
              (title (tmuxel-pane-title pane))
              (start (string-search (string-remove-suffix "…" name) title)))
        (string-trim (substring title start))
      name)))

(defun tmuxel-sidebar--agent-label (pane)
  "Return the label of agent PANE.
The name the agent that opened it gave it, its own session name, its
title or its window's name."
  (or (tmuxel-pane-spawned-name pane)
      (tmuxel-sidebar--session-name pane)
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
  (if (string-empty-p right)
      (tmuxel-sidebar--clip left 1)
    (tmuxel-sidebar--fit-both left right)))

(defun tmuxel-sidebar--fit-both (left right)
  "Do the work of `tmuxel-sidebar--fit' for LEFT and a RIGHT with text."
  (let* ((width (or tmuxel-sidebar--width tmuxel-sidebar-width))
         (room (- width (string-width right) 2))
         (left (if (> (string-width left) room)
                   (truncate-string-to-width left (max 8 room) nil nil "…")
                 left)))
    (concat left
            (propertize " " 'display `(space :align-to
                                             ;; In columns of this buffer's
                                             ;; font, not of the frame's.
                                             (- right (,(+ 1 tmuxel-sidebar--reserved
                                                            (string-width right))
                                                       . width))))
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

(defun tmuxel-sidebar--mark (id)
  "Return the mark of session or window ID: `selected', `shown' or nil.
See `tmuxel-sidebar--shown'."
  (and id tmuxel-sidebar--shown (gethash id tmuxel-sidebar--shown)))

(defun tmuxel-sidebar--shown-table ()
  "Return the table of session and window ids that Emacs windows show.
See `tmuxel-sidebar--shown'."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (buffer (tmuxel-buffers))
      (when-let* (((get-buffer-window buffer 'visible))
                  (home (buffer-local-value 'tmuxel--home buffer)))
        (puthash (car home) 'shown table)
        (puthash (cdr home) 'shown table)))
    (when-let* ((home (tmuxel-sidebar--current-home)))
      (puthash (car home) 'selected table)
      (puthash (cdr home) 'selected table))
    table))

(defun tmuxel-sidebar--companion-table (snap)
  "Return the table of SNAP's targets whose companion is on screen.
See `tmuxel-sidebar-companion-function'; nil when that is nil."
  (when tmuxel-sidebar-companion-function
    (let ((table (make-hash-table :test #'equal)))
      (dolist (pane (tmuxel-sidebar--real-panes snap))
        (when (ignore-errors (funcall tmuxel-sidebar-companion-function pane))
          (let ((sid (tmuxel-pane-session-id pane)))
            (puthash (tmuxel-pane-id pane) t table)
            (puthash (concat sid ":" (tmuxel-pane-window-id pane)) t table)
            (puthash sid t table))))
      table)))

(defun tmuxel-sidebar--companion-p (target)
  "Return non-nil when the companion of the row of TARGET is on screen."
  (and tmuxel-sidebar--companions
       (gethash (or tmuxel-sidebar--owner target) tmuxel-sidebar--companions)))

(defun tmuxel-sidebar--gutter (target)
  "Return the companion column for the row of TARGET, \"\" without one."
  (cond ((not (and tmuxel-sidebar-bars tmuxel-sidebar--companions)) "")
        ((tmuxel-sidebar--companion-p target)
         (propertize (tmuxel--glyph "▌" "|") 'face 'tmuxel-sidebar-companion))
        (t " ")))

(defconst tmuxel-sidebar--help-echo "RET: open  TAB: fold  ?: keys"
  "What the mouse says over a row.")

(defun tmuxel-sidebar--row (target mark lines &rest props)
  "Insert LINES as one row opening TARGET.
MARK, from `tmuxel-sidebar--mark', draws a bar in the first column of
each line; the companion bar, when there is a column for it, comes
second.  See `tmuxel-sidebar-bars' for how to have neither.  PROPS are
more text properties for the whole row."
  (let ((start (point))
        (gutter (tmuxel-sidebar--gutter target))
        (bar (pcase (and tmuxel-sidebar-bars mark)
               ('selected (propertize (tmuxel--glyph "▌" "|") 'face 'tmuxel-sidebar-shown))
               ('shown (propertize (tmuxel--glyph "▎" "|") 'face 'tmuxel-sidebar-shown)))))
    (dolist (line lines)
      (insert (if (string-prefix-p " " line)
                  (concat (or bar " ") gutter (substring line 1))
                line)
              "\n"))
    ;; A list of the row's own: Emacs lights up all text around the mouse
    ;; whose `mouse-face' is the same object, so one symbol for every row
    ;; would light up the whole section.
    (add-text-properties start (point)
                         `(tmuxel-target ,target mouse-face ,(list 'highlight)
                           help-echo ,tmuxel-sidebar--help-echo ,@props))
    (when mark
      (put-text-property start (point) 'tmuxel-shown mark))
    (when (tmuxel-sidebar--companion-p target)
      (put-text-property start (point) 'tmuxel-companion t))
    (when-let* ((face (cond ((member target tmuxel-sidebar--held) 'tmuxel-sidebar-held)
                            ((member target tmuxel-sidebar--marked) 'tmuxel-sidebar-marked))))
      (add-face-text-property start (save-excursion (goto-char start) (line-end-position))
                              face))))

(defun tmuxel-sidebar--folded-p (type id)
  "Return non-nil when the node ID of TYPE is folded.
TYPE is as in `tmuxel-sidebar-initially-folded'."
  (pcase (gethash id tmuxel-sidebar--folded)
    ('folded t)
    ('open nil)
    (_ (cond ((eq type 'done) t)
             ((functionp tmuxel-sidebar-initially-folded)
              (funcall tmuxel-sidebar-initially-folded type id))
             (t (memq type tmuxel-sidebar-initially-folded))))))

(defun tmuxel-sidebar--fold-glyph (type id)
  "Return the fold marker of the node ID of TYPE."
  (let ((icon (or (tmuxel-icon (if (tmuxel-sidebar--folded-p type id) 'fold-closed 'fold-open))
                  " ")))
    (add-face-text-property 0 (length icon) 'tmuxel-sidebar-fold nil icon)
    icon))

(defun tmuxel-sidebar--status-text (status)
  "Return the LABEL · DETAIL of STATUS, LABEL in its kind's face."
  (pcase-let ((`(,kind ,label ,detail) status))
    (let ((label (if (and (eq kind 'idle) tmuxel-sidebar--path
                          (equal label tmuxel-sidebar--path))
                     ""
                   (or label ""))))
      (concat (propertize label 'face (tmuxel-sidebar--face kind))
              (if (and detail (not (string-empty-p detail)))
                  (propertize (concat (if (string-empty-p label) "" " · ") detail)
                              'face 'tmuxel-sidebar-detail)
                "")))))

;;;; Agent tasks: subagents and background commands

(defun tmuxel-sidebar--merge (old new)
  "Return plist OLD with the non-nil values of plist NEW put in."
  (let ((merged (copy-sequence old)))
    (cl-loop for (key value) on new by #'cddr
             when value do (setq merged (plist-put merged key value)))
    merged))

(defun tmuxel-sidebar--read-tasks (file)
  "Return the tasks recorded in FILE, a JSON-lines log, oldest first.
Each line is an object with at least `id' and `kind' (agent, bash or
monitor); a later line with the same id updates the task."
  (let (order (table (make-hash-table :test #'equal)))
    (with-temp-buffer
      (insert-file-contents file)
      (dolist (line (split-string (buffer-string) "\n" t))
        (when-let* ((task (ignore-errors
                            (json-parse-string line :object-type 'plist
                                               :null-object nil :false-object nil)))
                    (id (plist-get task :id)))
          (unless (gethash id table) (push id order))
          (puthash id (tmuxel-sidebar--merge (gethash id table) task) table))))
    (mapcar (lambda (id) (gethash id table)) (nreverse order))))

(defun tmuxel-sidebar--exit-code (task)
  "Return the exit code a finished background command TASK wrote, or nil.
Claude Code ends a background command's output file with
\"[exited with code N]\"."
  (when-let* ((path (plist-get task :path))
              (size (file-attribute-size (file-attributes path))))
    (with-temp-buffer
      (insert-file-contents path nil (max 0 (- size 160)) size)
      (goto-char (point-max))
      (when (re-search-backward "\\[exited with code \\([0-9]+\\)\\]" nil t)
        (string-to-number (match-string 1))))))

(defun tmuxel-sidebar--mtime (path)
  "Return when PATH was last written, in epoch seconds, or nil."
  (when-let* ((attrs (and path (file-attributes path))))
    (truncate (float-time (file-attribute-modification-time attrs)))))

(defun tmuxel-sidebar--agent-meta (task)
  "Return the metadata beside subagent TASK's transcript, or nil.
A plist from agent-ID.meta.json: :description, :agentType, :finished."
  (when-let* ((path (plist-get task :path))
              (meta (concat (file-name-sans-extension path) ".meta.json"))
              ((file-readable-p meta)))
    (ignore-errors
      (with-temp-buffer
        (insert-file-contents meta)
        (json-parse-buffer :object-type 'plist :null-object nil :false-object nil)))))

(defun tmuxel-sidebar--agent-path (task)
  "Return where subagent TASK's transcript is, or its recorded path.
A hook can only guess the path when a subagent starts, as
subagents/agent-ID.jsonl; a workflow's agents write theirs a level
down, in subagents/workflows/RUN/, so look there when the guess is
not on disk."
  (let ((path (plist-get task :path)))
    (if (or (null path) (file-exists-p path))
        path
      (or (car (file-expand-wildcards
                (expand-file-name (concat "workflows/*/" (file-name-nondirectory path))
                                  (file-name-directory path))))
          path))))

(defun tmuxel-sidebar--settle (task)
  "Return TASK brought up to date from the files it names.
A background command has ended when its output file says so; a
subagent's description and whether it finished are in its metadata."
  (when (equal (plist-get task :kind) "agent")
    (setq task (plist-put (copy-sequence task) :path (tmuxel-sidebar--agent-path task))))
  (let ((running (equal (plist-get task :status) "running")))
    (pcase (plist-get task :kind)
      ((and "agent" (let meta (tmuxel-sidebar--agent-meta task)) (guard meta))
       (append (list :desc (or (plist-get task :desc) (plist-get meta :description))
                     :type (or (plist-get meta :workflowPhase)
                               (plist-get task :type) (plist-get meta :agentType)))
               (when (and running (plist-get meta :finished))
                 (list :status "done" :end (tmuxel-sidebar--mtime (plist-get task :path))))
               task))
      ((and (or "bash" "monitor") (guard running)
            (let code (tmuxel-sidebar--exit-code task)) (guard code))
       (append (list :status (if (= code 0) "done" "failed") :code code
                     :end (tmuxel-sidebar--mtime (plist-get task :path)))
               task))
      (_ task))))

(defun tmuxel-sidebar-tasks (pane)
  "Return the subagents and background commands of agent PANE.
They come from the file named by its @agent_tasks option: those of the
prompt you last sent it (@agent_prompt_at) and any still running from
before, oldest first.  An agent that does not publish its prompt time
keeps a finished task `tmuxel-sidebar-task-linger' seconds.  With
`tmuxel-sidebar-task-limit', only that many of the newest."
  (when-let* ((file (tmuxel-pane-agent-tasks pane))
              (attrs (file-attributes file)))
    (let* ((key (list (file-attribute-modification-time attrs) (file-attribute-size attrs)))
           (cached (gethash file tmuxel-sidebar--task-cache))
           (tasks (if (equal (car cached) key) (cdr cached)
                    (let ((tasks (tmuxel-sidebar--read-tasks file)))
                      (puthash file (cons key tasks) tmuxel-sidebar--task-cache)
                      tasks)))
           (since (or (tmuxel-pane-agent-prompt-at pane)
                      (- (float-time) tmuxel-sidebar-task-linger)))
           (live (seq-filter
                  (lambda (task)
                    ;; An ending or a stop of a task never logged has no kind.
                    ;; Nor has an agent's only a time and a kind to show.
                    (and (plist-get task :kind)
                         (seq-some (lambda (key) (not (member (plist-get task key) '(nil ""))))
                                   '(:at :desc :cmd :type))
                         (or (equal (plist-get task :status) "running")
                             (>= (max (or (plist-get task :at) 0) (or (plist-get task :end) 0))
                                 since))))
                  (mapcar #'tmuxel-sidebar--settle tasks))))
      (if tmuxel-sidebar-task-limit (last live tmuxel-sidebar-task-limit) live))))

;;;; Subagent transcripts

(defun tmuxel-sidebar--model-name (id)
  "Return model ID shortly: claude-opus-5-5 is Opus 5.5."
  (cond ((null id) nil)
        ((string-match "\\`claude-\\([a-z]+\\)-\\([0-9]+\\)-\\([0-9]\\)\\(?:-\\|\\'\\)" id)
         (format "%s %s.%s" (capitalize (match-string 1 id))
                 (match-string 2 id) (match-string 3 id)))
        ((string-match "\\`claude-\\([a-z]+\\)-\\([0-9]+\\)\\(?:-\\|\\'\\)" id)
         (format "%s %s" (capitalize (match-string 1 id)) (match-string 2 id)))
        (t id)))

(defun tmuxel-sidebar--add-entry (stats entry)
  "Return STATS, a plist, with transcript ENTRY counted in.
STATS has :model, :effort, :tools (calls made), :tokens (input,
cache and output), :doing (the last call, as text) and :last (when
the last message was written)."
  (when (equal (plist-get entry :type) "assistant")
    (let* ((message (plist-get entry :message))
           (usage (plist-get message :usage))
           (content (plist-get message :content)))
      (when-let* ((model (plist-get message :model)))
        (unless (string-prefix-p "<" model)
          (setq stats (plist-put stats :model model))))
      (when-let* ((effort (plist-get entry :effort)))
        (setq stats (plist-put stats :effort effort)))
      (when usage
        (setq stats (plist-put stats :tokens
                               (+ (or (plist-get stats :tokens) 0)
                                  (or (plist-get usage :input_tokens) 0)
                                  (or (plist-get usage :cache_creation_input_tokens) 0)
                                  (or (plist-get usage :cache_read_input_tokens) 0)
                                  (or (plist-get usage :output_tokens) 0)))))
      (dolist (block (if (listp content) content nil))
        (when (equal (plist-get block :type) "tool_use")
          (setq stats (plist-put stats :tools (1+ (or (plist-get stats :tools) 0))))
          (setq stats (plist-put stats :doing
                                 (string-trim
                                  (concat (plist-get block :name) " "
                                          (tmuxel-transcript--tool-summary
                                           (plist-get block :input)))))))))
    (setq stats (plist-put stats :last (plist-get entry :timestamp))))
  stats)

(defun tmuxel-sidebar--transcript-stats (path)
  "Return the model, effort and use recorded in subagent transcript PATH.
A plist; see `tmuxel-sidebar--add-entry'.  Only what was written since
the last call is read."
  (when-let* ((attrs (and path (file-attributes path))))
    (let* ((size (file-attribute-size attrs))
           (cached (gethash path tmuxel-sidebar--transcript-cache))
           (fresh (not (and cached (<= (car cached) size))))
           (offset (if fresh 0 (car cached)))
           (stats (if fresh nil (cdr cached))))
      (when (> size offset)
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert-file-contents-literally path nil offset size)
          ;; Up to the last complete line; the rest waits for next time.
          (goto-char (point-max))
          (when (search-backward "\n" nil t)
            (let ((complete (1- (point))))
              (setq offset (+ offset complete 1))
              (delete-region (1+ (point)) (point-max))
              (decode-coding-region (point-min) (point-max) 'utf-8)
              (dolist (line (split-string (buffer-string) "\n" t))
                (when-let* ((entry (ignore-errors
                                     (json-parse-string line :object-type 'plist
                                                        :array-type 'list
                                                        :null-object nil
                                                        :false-object nil))))
                  (setq stats (tmuxel-sidebar--add-entry stats entry)))))))
        (puthash path (cons offset stats) tmuxel-sidebar--transcript-cache))
      stats)))

(defun tmuxel-sidebar--tokens (n)
  "Return N tokens compactly: 812, 48k, 1.2M."
  (cond ((< n 1000) (format "%d" n))
        ((< n 1000000) (format "%dk" (/ n 1000)))
        (t (format "%.1fM" (/ n 1e6)))))

(defun tmuxel-sidebar--task-kind (task)
  "Return the status kind of TASK."
  (pcase (plist-get task :status)
    ("running" 'working)
    ("done" 'done)
    ("failed" 'failed)
    (_ 'idle)))

(defun tmuxel-sidebar--task-label (task)
  "Return what TASK is, for its row."
  (let ((text (or (plist-get task :desc) (plist-get task :cmd) (plist-get task :type) "")))
    (pcase (plist-get task :kind)
      ("agent" (concat (propertize (let ((type (plist-get task :type)))
                                     ;; A workflow's agent without a phase.
                                     (if (member type '(nil "workflow-subagent")) "agent" type))
                                   'face 'tmuxel-sidebar-detail)
                       " " (propertize text 'face 'tmuxel-sidebar-subagent)))
      (kind (concat (propertize (if (equal kind "monitor") "monitor" "$")
                                'face 'tmuxel-sidebar-detail)
                    " " (propertize text 'face 'tmuxel-sidebar-command))))))

(defun tmuxel-sidebar--task-detail (task)
  "Return how TASK is doing and for how long, for its row.
Its icon already says that it runs or is done."
  (let ((status (plist-get task :status)))
    (propertize
     (tmuxel-sidebar--join
      (pcase status
        ("failed" (if-let* ((code (plist-get task :code))) (format "exit %d" code) "failed"))
        ((or "running" "done") nil)
        (_ status))
      (if (equal status "running")
          (tmuxel-sidebar--age (plist-get task :at))
        (tmuxel-sidebar--age (or (plist-get task :end) (plist-get task :at)))))
     'face 'tmuxel-sidebar-number)))

(defun tmuxel-sidebar--subagent-lines (task pad)
  "Return the detail lines of subagent TASK, each starting with PAD.
Its model, effort, tool calls and tokens; while it runs, what it is
doing."
  (when-let* ((stats (tmuxel-sidebar--transcript-stats (plist-get task :path))))
    (let* ((sep (propertize " · " 'face 'tmuxel-sidebar-detail))
           (model (tmuxel-sidebar--model-name (plist-get stats :model)))
           (effort (plist-get stats :effort))
           (tools (plist-get stats :tools))
           (tokens (plist-get stats :tokens))
           (parts (delq nil
                        (list (and model
                                   (concat (propertize model 'face 'tmuxel-sidebar-model)
                                           (if effort
                                               (propertize (concat " " effort)
                                                           'face 'tmuxel-sidebar-detail)
                                             "")))
                              (and tools (propertize (tmuxel--count tools "tool")
                                                     'face 'tmuxel-sidebar-number))
                              (and tokens (propertize (concat (tmuxel-sidebar--tokens tokens)
                                                              " tok")
                                                      'face 'tmuxel-sidebar-number)))))
           (doing (and (equal (plist-get task :status) "running")
                       (plist-get stats :doing))))
      (delq nil
            (list (and parts (tmuxel-sidebar--clip
                              (concat pad (mapconcat #'identity parts sep)) 0))
                  (and doing (tmuxel-sidebar--clip
                              (concat pad (propertize
                                           (concat (tmuxel--glyph "⚙" "*") " " doing)
                                           'face 'tmuxel-sidebar-detail))
                              0)))))))

;;;; The tree
;;
;; A row under another starts with a branch from the column of that
;; one's fold marker.  TRUNK is what its ancestors draw to the left of
;; it: a bar for each that has more rows to come, blank for the others.

(defun tmuxel-sidebar--tree (kind)
  "Return the piece of the tree KIND, one of `tmuxel-icons' tree kinds."
  (propertize (or (tmuxel-icon kind) " ") 'face 'tmuxel-sidebar-tree))

(defun tmuxel-sidebar--branch (trunk last &optional fold)
  "Return the start of a row under another, to its text.
TRUNK is its ancestors', LAST non-nil for the last of its siblings and
FOLD its fold marker, if any."
  (concat " " trunk (tmuxel-sidebar--tree (if last 'tree-end 'tree-tee))
          (or fold (tmuxel-sidebar--tree 'tree-dash)) " "))

(defun tmuxel-sidebar--trunk (trunk last)
  "Return the trunk of the rows under a row with TRUNK.
LAST is non-nil for the last of its siblings."
  (concat trunk (if last "  " (concat (tmuxel-sidebar--tree 'tree-bar) " "))))

(defun tmuxel-sidebar--pad (trunk open)
  "Return the start of the detail lines of a row whose children have TRUNK.
OPEN is non-nil when there are children below them."
  (concat " " trunk (if open (tmuxel-sidebar--tree 'tree-bar) " ") "   "))

(defun tmuxel-sidebar--insert-tasks (tasks pid depth mark trunk)
  "Insert the rows of TASKS of the agent in pane PID, at DEPTH.
Enough finished ones share a row; see `tmuxel-sidebar-group-done'.
For MARK and TRUNK see `tmuxel-sidebar--insert-task'."
  (let* ((finished (lambda (task) (equal (plist-get task :status) "done")))
         (done (and tmuxel-sidebar-group-done (seq-filter finished tasks)))
         (group (and done (>= (length done) tmuxel-sidebar-group-done)))
         (tasks (if group (seq-remove finished tasks) tasks)))
    (cl-loop for (task . more) on tasks
             do (tmuxel-sidebar--insert-task task depth mark trunk
                                             (not (or more group))))
    (when group
      (let ((id (concat "done:" pid)))
        (tmuxel-sidebar--row
         id mark
         (list (tmuxel-sidebar--fit
                (concat (tmuxel-sidebar--branch trunk t (tmuxel-sidebar--fold-glyph 'done id))
                        (tmuxel-sidebar--glyph 'done) " "
                        (propertize (format "%d done" (length done))
                                    'face 'tmuxel-sidebar-detail))
                ;; Since the last of them.
                (propertize (tmuxel-sidebar--age
                             (seq-max (mapcar (lambda (task)
                                                (or (plist-get task :end)
                                                    (plist-get task :at) 0))
                                              done)))
                            'face 'tmuxel-sidebar-number)))
         'tmuxel-depth depth 'tmuxel-task '(:kind "group")
         'tmuxel-fold id 'tmuxel-fold-type 'done)
        (unless (tmuxel-sidebar--folded-p 'done id)
          (cl-loop for (task . more) on done
                   do (tmuxel-sidebar--insert-task
                       task (1+ depth) mark (tmuxel-sidebar--trunk trunk t) (not more))))))))

(defun tmuxel-sidebar--insert-task (task depth mark trunk last)
  "Insert the row of TASK, a subagent or background command, at DEPTH.
A subagent gets lines for its model and use and, while it runs, what it
is doing.  MARK is its agent's (see `tmuxel-sidebar--mark').  For TRUNK
and LAST see `tmuxel-sidebar--branch'."
  (tmuxel-sidebar--row
     (concat "task:" (plist-get task :id)) mark
     (cons (tmuxel-sidebar--fit
            (concat (tmuxel-sidebar--branch trunk last)
                    (tmuxel-sidebar--glyph (tmuxel-sidebar--task-kind task)) " "
                    (tmuxel--icon-prefix 'task task)
                    (tmuxel-sidebar--task-label task))
            (tmuxel-sidebar--task-detail task))
           (and (equal (plist-get task :kind) "agent")
                (tmuxel-sidebar--subagent-lines
                 task (tmuxel-sidebar--pad (tmuxel-sidebar--trunk trunk last) nil))))
     'tmuxel-depth depth 'tmuxel-task task))

;;;; Agents

(defun tmuxel-sidebar--model (pane)
  "Return agent PANE's model and effort level, or nil."
  (when-let* ((model (tmuxel-pane-agent-model pane)))
    (concat (propertize (replace-regexp-in-string " *(.*)\\'" "" model)
                        'face 'tmuxel-sidebar-model)
            (if-let* ((effort (tmuxel-pane-agent-effort pane)))
                (propertize (concat " " effort) 'face 'tmuxel-sidebar-detail)
              ""))))

(defun tmuxel-sidebar--join-faced (parts)
  "Join the non-empty strings among PARTS with a dim \" · \", or return nil."
  (let ((parts (seq-filter (lambda (s) (and (stringp s) (not (string-empty-p s)))) parts)))
    (and parts (mapconcat #'identity parts (propertize " · " 'face 'tmuxel-sidebar-detail)))))

(defun tmuxel-sidebar--context (percent)
  "Return an agent's context use PERCENT, with its gauge if there is one.
See `tmuxel-sidebar-gauge'."
  (let* ((face (cond ((>= percent 90) '(tmuxel-sidebar-full tmuxel-sidebar-number))
                     ((>= percent 75) '(tmuxel-sidebar-tight tmuxel-sidebar-number))
                     (t 'tmuxel-sidebar-number)))
         (cells (tmuxel-sidebar--gauge-cells))
         (steps (* 2 cells))
         ;; Any use at all shows, and only a full context fills it.
         (used (cond ((<= percent 0) 0)
                     ((>= percent 100) steps)
                     (t (max 1 (min (1- steps) (round (* steps percent) 100))))))
         (full (/ used 2))
         (half (% used 2))
         (bar (lambda (n kind) (mapconcat #'identity (make-list n (or (tmuxel-icon kind) "-")))))
         ;; In columns, two digits are the rule.
         (figure (format (if tmuxel-sidebar-columns "%2d%%" "%d%%") percent)))
    (if (zerop cells)
        (propertize (concat "ctx " figure) 'face face)
      (concat (propertize (concat (funcall bar full 'gauge-full) (funcall bar half 'gauge-half))
                          'face face)
              (propertize (funcall bar (- cells full half) 'gauge-rest)
                          'face 'tmuxel-sidebar-tree)
              (propertize (concat " " figure) 'face face)))))

(defun tmuxel-sidebar--gauge-cells ()
  "Return how many cells the gauge has in a sidebar this wide."
  (let ((width (or tmuxel-sidebar--width tmuxel-sidebar-width))
        (cells (or tmuxel-sidebar-gauge 0)))
    ;; 32 columns are for the rest of the line: the cost, the percentage
    ;; and a figure or two from `tmuxel-sidebar-agent-functions'.
    (min cells (max 4 (- width 32)))))

(defun tmuxel-sidebar--cost (pane)
  "Return agent PANE's session cost, or nil when nothing was spent yet."
  (when-let* ((cost (tmuxel-pane-agent-cost pane))
              (cost (string-to-number cost))
              ((>= cost 0.005)))
    (format "$%.2f" cost)))

(defun tmuxel-sidebar--usage (pane)
  "Return agent PANE's session cost and context use, or nil.
With `tmuxel-sidebar-columns', blanks take the place of one that is
missing."
  (let* ((cost (tmuxel-sidebar--cost pane))
         (ctx (tmuxel-pane-agent-ctx pane))
         ;; Nothing used yet is nothing to show.
         (ctx (and ctx (> ctx 0) ctx)))
    (if (not tmuxel-sidebar-columns)
        (tmuxel-sidebar--join-faced
         (list (and cost (propertize cost 'face 'tmuxel-sidebar-number))
               (and ctx (tmuxel-sidebar--context ctx))))
      (concat (propertize (string-pad (or cost "") tmuxel-sidebar--cost-width nil t)
                          'face 'tmuxel-sidebar-number)
              "  "
              (if ctx (tmuxel-sidebar--context ctx)
                (make-string (string-width (tmuxel-sidebar--context 10)) ?\s))))))

(defun tmuxel-sidebar--figures (parts)
  "Return the third line of an agent from PARTS, or nil when it is empty.
The first of them is `tmuxel-sidebar--usage'."
  (if (not tmuxel-sidebar-columns)
      (tmuxel-sidebar--join-faced parts)
    (let ((line (string-trim-right
                 (mapconcat #'identity
                            (seq-filter (lambda (s) (and (stringp s) (not (string-empty-p s))))
                                        parts)
                            "  "))))
      (and (not (string-empty-p line)) line))))

(defun tmuxel-sidebar--location (pane)
  "Return where agent PANE is, its session and the index of its window.
See `tmuxel-sidebar-short-location'."
  (if (and tmuxel-sidebar-short-location tmuxel-sidebar--one-session)
      (format "%s" (tmuxel-pane-window-index pane))
    (format "%s:%s" (tmuxel-pane-session-name pane) (tmuxel-pane-window-index pane))))

(defun tmuxel-sidebar--flatten (nodes)
  "Return the panes of NODES, a tree from `tmuxel-sidebar-agents'."
  (mapcan (lambda (node) (cons (car node) (tmuxel-sidebar--flatten (cdr node)))) nodes))

(defun tmuxel-sidebar--agent-face (pane)
  "Return the face of agent PANE's name; see `tmuxel-sidebar-fade'."
  (let* ((at (and (equal (tmuxel-pane-agent pane) "idle") (tmuxel-pane-agent-at pane)))
         (idle (and at (- (float-time) at)))
         (fade (and idle (cdar (last (seq-filter (lambda (step) (>= idle (car step)))
                                                 tmuxel-sidebar-fade))))))
    (if fade (list fade 'tmuxel-sidebar-agent) 'tmuxel-sidebar-agent)))

(defun tmuxel-sidebar--insert-agent (node depth &optional trunk last)
  "Insert agent NODE, a (PANE . CHILDREN), DEPTH levels into the tree.
For TRUNK and LAST see `tmuxel-sidebar--branch'.
Its first line names it, then comes your note, if there is one; the
next says its state, model and effort, the last its cost and context
use; its subagents and background
commands follow (see `tmuxel-sidebar-tasks')."
  (let* ((p (car node))
         (state (tmuxel-pane-agent p))
         (status (unless state (tmuxel-sidebar-pane-status p)))
         (mark (tmuxel-sidebar--mark (tmuxel-pane-window-id p)))
         (sep (propertize " · " 'face 'tmuxel-sidebar-detail))
         (state-text
          (if state
              (concat (tmuxel-agent-propertize state)
                      (if-let* ((at (tmuxel-pane-agent-at p)))
                          (propertize (concat " " (tmuxel-sidebar--age at))
                                      'face 'tmuxel-sidebar-number)
                        ""))
            ;; No hook: what is known is the program and its age.
            (propertize (tmuxel-sidebar--join "state unknown" (nth 2 status))
                        'face 'tmuxel-sidebar-detail)))
         (model (tmuxel-sidebar--model p))
         (pid (tmuxel-pane-id p))
         (note (tmuxel-pane-agent-note p))
         (tasks (tmuxel-sidebar-tasks p))
         (foldable (or (cdr node) tasks))
         (folded (and foldable (tmuxel-sidebar--folded-p 'agent pid)))
         (fold (and foldable (tmuxel-sidebar--fold-glyph 'agent pid)))
         (below (if (> depth 0) (tmuxel-sidebar--trunk trunk last) ""))
         (pad (tmuxel-sidebar--pad below (and foldable (not folded))))
         (usage (tmuxel-sidebar--figures
                 (append
                  (list (tmuxel-sidebar--usage p))
                  (mapcar (lambda (f) (ignore-errors (funcall f p)))
                          tmuxel-sidebar-agent-functions)
                  ;; What folding hides, counted.
                  (and folded
                       (list (propertize
                              (tmuxel-sidebar--join
                               (and tasks (tmuxel--count (length tasks) "task"))
                               (and (cdr node) (tmuxel--count (length (cdr node)) "agent")))
                              'face 'tmuxel-sidebar-detail)))))))
    (tmuxel-sidebar--row
     (tmuxel-pane-id p) mark
     (delq nil
           (list (tmuxel-sidebar--fit
                  (concat (if (> depth 0) (tmuxel-sidebar--branch trunk last fold)
                            ;; A blank where others have a fold marker,
                            ;; so names line up.
                            (concat " " (or fold " ") " "))
                          (tmuxel-sidebar--glyph (if state (intern state) 'agent)) " "
                          (if tmuxel-sidebar-agent-icons
                              (tmuxel--icon-prefix 'agent-pane p)
                            "")
                          (propertize (tmuxel-sidebar--agent-label p)
                                      'face (tmuxel-sidebar--agent-face p)))
                  (propertize (tmuxel-sidebar--location p) 'face 'tmuxel-sidebar-number))
                 (and note
                      (tmuxel-sidebar--clip
                       (concat pad (tmuxel--icon-prefix 'note p)
                               (propertize note 'face 'tmuxel-sidebar-note))
                       0))
                 (tmuxel-sidebar--clip
                  (concat pad state-text
                          (cond (model (concat sep model))
                                ((and state (tmuxel-pane-agent-name p))
                                 (propertize (concat " · " (tmuxel-pane-agent-name p))
                                             'face 'tmuxel-sidebar-detail))
                                (t "")))
                  0)
                 (and usage (tmuxel-sidebar--clip (concat pad usage) 0))))
     'tmuxel-depth depth 'tmuxel-fold (and foldable pid) 'tmuxel-fold-type 'agent
     ;; All of it, where the line was too short.
     'help-echo (concat (and note (concat note "\n")) tmuxel-sidebar--help-echo))
    (unless folded
      (cl-loop for (child . more) on (cdr node)
               do (tmuxel-sidebar--insert-agent child (1+ depth) below
                                                (not (or more tasks))))
      (let ((tmuxel-sidebar--owner pid))
        (tmuxel-sidebar--insert-tasks tasks pid (1+ depth) mark below)))))

;;;; Links between agents

(defun tmuxel-sidebar-published-links (panes)
  "Return the links that the agents in PANES publish.
See `tmuxel-agent-links-option'."
  (let ((now (float-time)))
    (mapcan (lambda (p)
              (delq nil
                    (mapcar (lambda (link)
                              (pcase (split-string link ":")
                                (`(,kind ,to . ,until)
                                 (when (or (null until)
                                           (< now (string-to-number (car until))))
                                   (list (tmuxel-pane-id p) to (intern kind))))))
                            (split-string (or (tmuxel-pane-agent-links p) "") " " t))))
            panes)))

(defun tmuxel-sidebar--links (agents)
  "Return the links to draw between AGENTS, a tree of agent panes.
Each is (FROM TO KIND), once, the most telling kinds first."
  (when tmuxel-sidebar-links
    (let* ((panes (tmuxel-sidebar--flatten agents))
           (parent (lambda (id)
                     (when-let* ((p (seq-find (lambda (p) (equal (tmuxel-pane-id p) id)) panes)))
                       (tmuxel-pane-spawned-by p))))
           (rank (lambda (link) (seq-position (mapcar #'car tmuxel-sidebar-link-kinds)
                                              (nth 2 link)))))
      (seq-sort-by
       rank #'<
       (seq-filter
        (pcase-lambda (`(,from ,to ,kind))
          (let ((style (alist-get kind tmuxel-sidebar-link-kinds)))
            (and style
                 (or (not (plist-member style :relatives)) (plist-get style :relatives)
                     (not (or (equal (funcall parent from) to)
                              (equal (funcall parent to) from)))))))
        (seq-uniq (mapcan (lambda (f) (copy-sequence (ignore-errors (funcall f panes))))
                          tmuxel-sidebar-link-functions)))))))

(defun tmuxel-sidebar--lanes (links lines)
  "Give each of LINKS a lane beside the rows it connects.
LINES is an alist from pane ids to line numbers.  Return a list of
\(LANE TOP BOTTOM LINK), lane 0 being next to the rows.  Links that would
need more lanes than `tmuxel-sidebar-links' are left out."
  (let (placed)
    (dolist (link links)
      (let ((a (cdr (assoc (nth 0 link) lines)))
            (b (cdr (assoc (nth 1 link) lines))))
        (when (and a b (/= a b))
          (let* ((top (min a b)) (bottom (max a b))
                 ;; Rails that only touch at a row would read as one.
                 (lane (seq-find (lambda (lane)
                                   (seq-every-p (pcase-lambda (`(,l ,i ,j ,_))
                                                  (or (/= l lane) (< j top) (< bottom i)))
                                                placed))
                                 (number-sequence 0 (1- tmuxel-sidebar-links)))))
            (when lane
              (push (list lane top bottom link) placed))))))
    (nreverse placed)))

(defconst tmuxel-sidebar--link-glyphs
  '(" │││─╯╮┤─╰╭├─┴┬┼" . " ┃┃┃━┛┓┫━┗┏┣━┻┳╋")
  "Light and heavy line glyphs, by the sides they touch.
The index is the sum of up 1, down 2, left 4 and right 8.")

(defconst tmuxel-sidebar--link-glyphs-ascii
  '(" |||-++|-++|-+++" . " |||=++|=++|=+++")
  "Like `tmuxel-sidebar--link-glyphs', where those cannot be shown.")

(defun tmuxel-sidebar--insert-linked (links insert)
  "Call INSERT to insert the agents, and draw LINKS beside them."
  (if (null links)
      (funcall insert)
    (let* ((start (point))
           (tmuxel-sidebar--reserved (1+ (min tmuxel-sidebar-links (length links))))
           (tmuxel-sidebar--width (- (or tmuxel-sidebar--width tmuxel-sidebar-width)
                                     tmuxel-sidebar--reserved)))
      (funcall insert)
      (tmuxel-sidebar--draw-links links start))))

(defun tmuxel-sidebar--agent-lines (links start)
  "Return an alist from the pane ids in LINKS to lines counted from START.
An agent in a folded row has the line of the row it is folded into."
  (let (lines (n 0))
    (save-excursion
      (goto-char start)
      (while (not (eobp))
        (let ((id (get-text-property (point) 'tmuxel-target)))
          (unless (or (null id) (get-text-property (point) 'tmuxel-task) (assoc id lines))
            (push (cons id n) lines)))
        (forward-line 1)
        (setq n (1+ n))))
    (let ((panes (and tmuxel-sidebar--snap (tmuxel-snapshot-panes tmuxel-sidebar--snap))))
      (dolist (id (seq-uniq (mapcan (lambda (l) (list (nth 0 l) (nth 1 l))) links)))
        (let ((up id) (hops 0))
          (while (and up (not (assoc up lines)) (< (setq hops (1+ hops)) 20))
            (setq up (when-let* ((p (seq-find (lambda (p) (equal (tmuxel-pane-id p) up)) panes)))
                       (tmuxel-pane-spawned-by p))))
          (when-let* ((line (and up (cdr (assoc up lines)))))
            (unless (assoc id lines) (push (cons id line) lines))))))
    lines))

(defun tmuxel-sidebar--draw-links (links start)
  "Draw LINKS beside the agents inserted from START to the end of the buffer."
  (let* ((lines (tmuxel-sidebar--agent-lines links start))
         (placed (tmuxel-sidebar--lanes links lines))
         (lanes (if placed (1+ (apply #'max (mapcar #'car placed))) 0))
         ;; (LINE . COLUMN) to (SIDES . STYLE), and LINE to the STYLE of
         ;; the link that touches it, and of the arrow that ends there.
         (cells (make-hash-table :test #'equal))
         (stubs (make-hash-table))
         (heads (make-hash-table))
         (glyphs (if (equal (tmuxel--glyph "┃" "|") "┃") tmuxel-sidebar--link-glyphs
                   tmuxel-sidebar--link-glyphs-ascii)))
    (pcase-dolist (`(,lane ,top ,bottom (,_ ,to ,kind)) placed)
      (let* ((style (alist-get kind tmuxel-sidebar-link-kinds))
             (add (lambda (line column sides)
                    ;; The first kind at a crossing gives it its looks.
                    (let ((cell (gethash (cons line column) cells)))
                      (puthash (cons line column)
                               (cons (logior (or (car cell) 0) sides) (or (cdr cell) style))
                               cells)))))
        (funcall add top lane 6)
        (funcall add bottom lane 5)
        (cl-loop for line from (1+ top) below bottom do (funcall add line lane 3))
        (dolist (line (list top bottom))
          (unless (gethash line stubs) (puthash line style stubs))
          (dotimes (column lane) (funcall add line column 12)))
        (when (plist-get style :arrow)
          (let ((line (cdr (assoc to lines))))
            (unless (gethash line heads) (puthash line style heads))))))
    (save-excursion
      (goto-char start)
      (let ((line 0))
        (while (and placed (not (eobp)))
          (let* ((stub (gethash line stubs))
                 (head (gethash line heads))
                 (draw (lambda (sides style)
                         (propertize (string (aref (if (plist-get style :heavy) (cdr glyphs)
                                                     (car glyphs))
                                                   sides))
                                     'face (plist-get style :face))))
                 (rails
                  (concat
                   ;; From the row to its first rail.
                   (cond (head (propertize (if (stringp (plist-get head :arrow)) (plist-get head :arrow)
                                             (tmuxel--glyph "◂" "<"))
                                           'face (plist-get head :face)))
                         (stub (funcall draw 12 stub))
                         (t " "))
                   (mapconcat (lambda (column)
                                (if-let* ((cell (gethash (cons line column) cells)))
                                    (funcall draw (car cell) (cdr cell))
                                  " "))
                              (number-sequence 0 (1- lanes)) "")))
                 (props (text-properties-at (point))))
            (end-of-line)
            (when (string-match-p "[^ ]" rails)
              (let ((from (point)))
                (insert (propertize " " 'display
                                    `(space :align-to (- right (,tmuxel-sidebar--reserved . width))))
                        rails)
                ;; The rails belong to the row they are on.
                (cl-loop for (prop value) on props by #'cddr
                         unless (memq prop '(face display))
                         do (put-text-property from (point) prop value)))))
          (forward-line 1)
          (setq line (1+ line)))))))

;;;; The tmux tree

(defun tmuxel-sidebar--insert-pane (pane digits trunk last)
  "Insert the row of PANE, its index DIGITS wide.
For TRUNK and LAST see `tmuxel-sidebar--branch'."
  (let ((status (tmuxel-sidebar-pane-status pane)))
    (tmuxel-sidebar--row
     (tmuxel-pane-id pane) (tmuxel-sidebar--mark (tmuxel-pane-window-id pane))
     (list (tmuxel-sidebar--clip
            (concat (tmuxel-sidebar--branch trunk last)
                    (tmuxel-sidebar--index (tmuxel-pane-index pane)
                                           (tmuxel-pane-active pane) digits)
                    " " (tmuxel-sidebar--glyph (car status)) " "
                    (tmuxel--icon-prefix 'pane pane)
                    (tmuxel-sidebar--status-text status))
            0))
     'tmuxel-depth 2)))

(defun tmuxel-sidebar--index (n active digits)
  "Return N, the index of a window or pane, ACTIVE or not, DIGITS wide."
  (propertize (string-pad (number-to-string n) digits nil t)
              'face (if active 'tmuxel-sidebar-name 'tmuxel-sidebar-number)))

(defun tmuxel-sidebar--digits (indexes)
  "Return how many digits the longest of INDEXES has."
  (length (number-to-string (apply #'max 0 indexes))))

(defun tmuxel-sidebar--unnamed-agent (window panes)
  "Return the agent that is all of WINDOW, by PANES, if the name is no help.
That is when tmux named the window after the program, with or without
an icon before it."
  (when-let* ((pane (and (length= panes 1) (car panes)))
              ((tmuxel-sidebar--agent-p pane))
              ((equal (replace-regexp-in-string "\\`[^[:alnum:]]+ +" ""
                                                (tmuxel-window-name window))
                      (tmuxel-pane-command pane))))
    pane))

(defun tmuxel-sidebar--window-status (window pane)
  "Return the text of how PANE, all there is in WINDOW, is doing.
An agent's name is left out where the row has it already, and its state
where `tmuxel-sidebar-repeat-agent-state' says so."
  (let* ((status (tmuxel-sidebar-pane-status pane))
         (agent (tmuxel-pane-agent pane))
         (stateless (and agent (not tmuxel-sidebar-repeat-agent-state)
                         (not (tmuxel-sidebar--folded-p 'agents 'agents)))))
    (if (and (tmuxel-sidebar--agent-p pane)
             (or (tmuxel-sidebar--unnamed-agent window (list pane))
                 (equal (nth 1 status) (tmuxel-window-name window))))
        (cond
         (stateless "")
         (agent
          (concat (tmuxel-agent-propertize agent)
                    (if-let* ((at (tmuxel-pane-agent-at pane)))
                        (propertize (concat " " (tmuxel-sidebar--age at))
                                    'face 'tmuxel-sidebar-number)
                      "")))
         (t (propertize (nth 2 status) 'face 'tmuxel-sidebar-detail)))
      (if stateless
          (propertize (nth 1 status) 'face 'tmuxel-sidebar-detail)
        (tmuxel-sidebar--status-text status)))))

(defun tmuxel-sidebar--window-name (window face)
  "Return the name of WINDOW in FACE.
An icon at its start is in `tmuxel-sidebar-name-icon' too."
  (let ((name (propertize (tmuxel-window-name window) 'face face)))
    ;; The private use areas, where icon fonts are.
    (when (string-match-p "\\`[\uE000-\uF8FF\U000F0000-\U0010FFFD] " name)
      (add-face-text-property 0 1 'tmuxel-sidebar-name-icon nil name))
    name))

(defun tmuxel-sidebar--insert-window (snap window digits last)
  "Insert the row of WINDOW of SNAP and, unfolded, its panes.
Its index is DIGITS wide.
LAST is non-nil for the last window of its session.
A one-pane window shows its pane's status on its own row instead of a
pane row."
  (let* ((panes (tmuxel-snapshot-window-panes snap (tmuxel-window-session-id window)
                                              (tmuxel-window-id window)))
         (single (<= (length panes) 1))
         (kind (tmuxel-sidebar--window-kind window panes))
         (wid (tmuxel-window-id window))
         (mark (tmuxel-sidebar--mark wid))
         (agent (tmuxel-sidebar--unnamed-agent window panes))
         (name (concat (tmuxel-sidebar--index (tmuxel-window-index window)
                                              (tmuxel-window-active window) digits)
                       " " (tmuxel-sidebar--glyph kind) " "
                       (cond (agent (tmuxel--icon-prefix 'agent-pane agent))
                             ((and single panes) (tmuxel--icon-prefix 'pane (car panes)))
                             (t (tmuxel--icon-prefix 'window window)))
                       (if agent
                           (propertize (tmuxel-sidebar--agent-label agent)
                                       'face (tmuxel-sidebar--agent-face agent))
                         (tmuxel-sidebar--window-name
                          window
                          ;; An agent is one whatever its window is called.
                          (cond ((and single panes (tmuxel-sidebar--agent-p (car panes)))
                                 (tmuxel-sidebar--agent-face (car panes)))
                                (mark '(tmuxel-sidebar-name tmuxel-sidebar-window))
                                (t 'tmuxel-sidebar-window)))))))
    (tmuxel-sidebar--row
     (tmuxel-window-target window) mark
     (if single
         (list (funcall (if agent #'tmuxel-sidebar--fit #'tmuxel-sidebar--fit-right)
                        (concat (tmuxel-sidebar--branch "" last) name)
                        (if panes (tmuxel-sidebar--window-status window (car panes)) "")))
       (list (tmuxel-sidebar--fit
              (concat (tmuxel-sidebar--branch "" last (tmuxel-sidebar--fold-glyph 'window wid))
                      name)
              (propertize (format "%d panes" (length panes)) 'face 'tmuxel-sidebar-number))))
     'tmuxel-depth 1 'tmuxel-fold (and (not single) wid) 'tmuxel-fold-type 'window)
    (unless (or single (tmuxel-sidebar--folded-p 'window wid))
      (cl-loop with trunk = (tmuxel-sidebar--trunk "" last)
               with digits = (tmuxel-sidebar--digits (mapcar #'tmuxel-pane-index panes))
               for (p . more) on panes
               do (tmuxel-sidebar--insert-pane p digits trunk (not more))))))

(defun tmuxel-sidebar--insert-session (snap s)
  "Insert session S of SNAP and, unfolded, its windows."
  (let* ((sid (tmuxel-session-id s))
         (windows (tmuxel-snapshot-session-windows snap sid))
         (kind (tmuxel-sidebar--most-urgent
                (mapcar (lambda (w)
                          (tmuxel-sidebar--window-kind
                           w (tmuxel-snapshot-window-panes snap sid (tmuxel-window-id w))))
                        windows)))
         (active (tmuxel-snapshot-active-window snap sid))
         (path (and active (tmuxel-window-path active)))
         (branch (tmuxel--git-branch path))
         (folded (tmuxel-sidebar--folded-p 'session sid))
         (count (tmuxel--count (length windows) "window"))
         (place (list (and path (abbreviate-file-name path))
                      (and (not (string-empty-p branch)) branch)))
         (name (concat " " (tmuxel-sidebar--fold-glyph 'session sid) " "
                       (tmuxel-sidebar--glyph kind) " "
                       (tmuxel--icon-prefix 'session s)
                       (propertize (tmuxel-session-name s) 'face 'tmuxel-sidebar-session))))
    (tmuxel-sidebar--row
     sid (tmuxel-sidebar--mark sid)
     (if tmuxel-sidebar-one-line-sessions
         (list (tmuxel-sidebar--fit-right
                name (propertize (apply #'tmuxel-sidebar--join
                                        (append place (and folded (list count))))
                                 'face 'tmuxel-sidebar-detail)))
       (list (tmuxel-sidebar--fit
              name
              (propertize (concat count (if (> (or (tmuxel-session-attached s) 0) 0)
                                            " · attached" ""))
                          'face 'tmuxel-sidebar-number))
             (tmuxel-sidebar--clip
              (concat (tmuxel-sidebar--pad "" (and windows (not folded)))
                      (propertize (apply #'tmuxel-sidebar--join place)
                                  'face 'tmuxel-sidebar-detail))
              0)))
     'tmuxel-depth 0 'tmuxel-fold sid 'tmuxel-fold-type 'session)
    (unless folded
      (cl-loop with tmuxel-sidebar--path = (and path (abbreviate-file-name path))
               with digits = (tmuxel-sidebar--digits (mapcar #'tmuxel-window-index windows))
               for (w . more) on windows
               do (tmuxel-sidebar--insert-window snap w digits (not more))))))

(defun tmuxel-sidebar--main-window ()
  "Return the window you were last in, leaving side windows out.
A side window beside the sidebar, a diff say, is not where a terminal
should open, even when you were last in it.  With no other window, the
one you were last in, whatever it is."
  (or (car (seq-sort-by #'window-use-time #'>
                        (seq-remove (lambda (w)
                                      (or (eq w (selected-window))
                                          (window-dedicated-p w)
                                          (window-parameter w 'window-side)))
                                    (window-list nil 'no-minibuffer))))
      (get-mru-window nil nil t)))

(defun tmuxel-sidebar--current-home ()
  "Return the home (SESSION-ID . WINDOW-ID) of the window you are in."
  (let* ((sidebar (get-buffer-window tmuxel-sidebar-buffer-name))
         (win (if (eq (selected-window) sidebar)
                  (tmuxel-sidebar--main-window)
                (selected-window))))
    (and (window-live-p win)
         (buffer-local-value 'tmuxel--home (window-buffer win)))))

(defun tmuxel-sidebar--heading (section title right)
  "Insert the heading of SECTION, TITLE, with RIGHT against the right edge.
SECTION, `agents' or `tmux', folds on it."
  (let ((start (point)))
    (insert (tmuxel-sidebar--fit
             (concat " " (tmuxel-sidebar--fold-glyph section section) " "
                     (propertize title 'face 'tmuxel-sidebar-heading))
             (or right ""))
            "\n")
    (add-face-text-property start (point) 'tmuxel-sidebar-heading-line t)
    (add-text-properties start (point) `(tmuxel-fold ,section tmuxel-fold-type ,section
                                         mouse-face ,(list 'highlight) help-echo "TAB: fold"))))

(defun tmuxel-sidebar--extent (snap)
  "Return how much there is in SNAP: \"4s 18w 25p\".
That is its sessions, windows and panes, with icons for the letters
when `tmuxel-icon-functions' has them; a window linked into several
sessions counts once.  The rows held or marked come before it."
  (let* ((panes (tmuxel-sidebar--real-panes snap))
         (count (lambda (kind n letter)
                  (if-let* ((icon (tmuxel-icon kind)))
                      (format "%s %d" icon n)
                    (format "%d%s" n letter)))))
    (tmuxel-sidebar--join
     (and tmuxel-sidebar--held
          (format "holding %d" (length tmuxel-sidebar--held)))
     (and tmuxel-sidebar--marked
          (format "%d marked" (length tmuxel-sidebar--marked)))
     (string-join
      (list (funcall count 'sessions (length (tmuxel-snapshot-sessions snap)) "s")
            (funcall count 'windows
                     (length (seq-uniq (mapcar #'tmuxel-pane-window-id panes))) "w")
            (funcall count 'panes (length panes) "p"))
      (if (tmuxel-icon 'sessions) "  " " ")))))

(defun tmuxel-sidebar--agent-counts ()
  "Return how many agents are in which state, for their heading.
See `tmuxel-sidebar-count-idle'."
  (let ((all (and tmuxel-sidebar-count-idle
                  (tmuxel-agent-summary t (propertize " · " 'face 'tmuxel-sidebar-detail)))))
    ;; Beside the title, its fold marker and a gap.
    (if (and all (< (+ 12 (string-width all)) (or tmuxel-sidebar--width tmuxel-sidebar-width)))
        all
      (or (tmuxel-agent-summary) (tmuxel-agent-summary t)))))

(defun tmuxel-sidebar--insert-agents (agents)
  "Insert the rows of AGENTS, a tree, and the links between them."
  (let* ((panes (tmuxel-sidebar--flatten agents))
         (tmuxel-sidebar--one-session
          (length= (seq-uniq (mapcar #'tmuxel-pane-session-id panes)) 1))
         (tmuxel-sidebar--cost-width
          (apply #'max 6 (mapcar (lambda (p) (length (tmuxel-sidebar--cost p))) panes))))
    (tmuxel-sidebar--insert-linked
     (tmuxel-sidebar--links agents)
     (lambda ()
       (dolist (node agents)
         (tmuxel-sidebar--insert-agent node 0))))))

(defun tmuxel-sidebar--render (snap)
  "Fill the current buffer with the sidebar of SNAP."
  (let* ((tmuxel-sidebar--shown (or tmuxel-sidebar--shown (tmuxel-sidebar--shown-table)))
         (tmuxel-sidebar--companions (tmuxel-sidebar--companion-table snap))
         ;; Its column comes out of every line's room.
         (tmuxel-sidebar--width (- (or tmuxel-sidebar--width tmuxel-sidebar-width)
                                   (if (and tmuxel-sidebar-bars tmuxel-sidebar--companions)
                                       1 0)))
         (tmuxel--extras (list :branches (make-hash-table :test #'equal)))
         (agents (tmuxel-sidebar-agents snap))
         (sessions (tmuxel--sort-sessions (tmuxel-snapshot-sessions snap))))
    (tmuxel-sidebar--heading 'agents "agents" (tmuxel-sidebar--agent-counts))
    (unless (tmuxel-sidebar--folded-p 'agents 'agents)
      (if agents
          (tmuxel-sidebar--insert-agents agents)
        (insert (propertize "   none" 'face 'tmuxel-sidebar-detail) "\n")))
    (insert "\n")
    (tmuxel-sidebar--heading
     'tmux "tmux" (propertize (tmuxel-sidebar--extent snap) 'face 'tmuxel-sidebar-number))
    (unless (tmuxel-sidebar--folded-p 'tmux 'tmux)
      (dolist (s sessions)
        (tmuxel-sidebar--insert-session snap s)))))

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

(defun tmuxel-sidebar--section (pos)
  "Return the section POS is in, `agents' or `tmux'."
  (let ((tmux (tmuxel-sidebar--fold-pos 'tmux)))
    (if (and tmux (>= pos tmux)) 'tmux 'agents)))

(defun tmuxel-sidebar--find (target &optional section)
  "Return the start of TARGET's row, or nil.
An agent's pane can have a row in both sections: SECTION, `agents' or
`tmux', says which one is meant, the first by default.
Not `text-property-any': it compares with `eq', and a target is a
string that a redraw makes anew."
  (seq-find (lambda (pos)
              (and (equal (get-text-property pos 'tmuxel-target) target)
                   (or (null section) (eq section (tmuxel-sidebar--section pos)))))
            (tmuxel-sidebar--row-starts)))

;; A cursor belongs to a row, not to a line: rows come and go above it.
;; When its own row goes, it does what deleting a line does in an editor:
;; the row below moves up to it, or it ends on the last one.

(defun tmuxel-sidebar--place (pos)
  "Return where POS is, for `tmuxel-sidebar--restore'.
A plist: the :target of its row, how many lines :into the row it is, its
:column, :line and :section, and the targets of the rows :after and
:before it in that section, nearest first, with those it is :under.  On
a heading, :heading is the section's."
  (save-excursion
    (goto-char pos)
    (let* ((target (get-text-property (point) 'tmuxel-target))
           (fold (get-text-property (point) 'tmuxel-fold))
           (column (current-column))
           (line (line-number-at-pos))
           (section (tmuxel-sidebar--section (line-beginning-position)))
           (starts (and target (tmuxel-sidebar--row-starts)))
           (start (and target
                       (seq-find (lambda (p) (<= p pos)) (reverse starts))))
           (rows (lambda (positions)
                   (seq-keep (lambda (p) (and (eq section (tmuxel-sidebar--section p))
                                              (get-text-property p 'tmuxel-target)))
                             positions)))
           (before (and target (reverse (seq-filter (lambda (p) (< p start)) starts)))))
      (list :target target
            :heading (and (null target) (memq fold '(agents tmux)) fold)
            :column column :line line :section section
            :into (if target (count-lines start (line-beginning-position)) 0)
            :after (and target (funcall rows (seq-filter (lambda (p) (> p start)) starts)))
            :before (funcall rows before)
            :under (let ((depth (and target (tmuxel-sidebar--depth start))) under)
                     (dolist (p before (funcall rows (nreverse under)))
                       (when (< (tmuxel-sidebar--depth p) depth)
                         (setq depth (tmuxel-sidebar--depth p))
                         (push p under))))))))

(defun tmuxel-sidebar--pane-window (target)
  "Return the target of the window pane TARGET is in now, or nil."
  (when-let* ((snap tmuxel-sidebar--snap)
              ((eq (tmuxel-target-kind target) 'pane))
              (p (seq-find (lambda (p) (equal (tmuxel-pane-id p) target))
                           (tmuxel-sidebar--real-panes snap))))
    (concat (tmuxel-pane-session-id p) ":" (tmuxel-pane-window-id p))))

(defun tmuxel-sidebar--restore (place)
  "Return the position of PLACE, from `tmuxel-sidebar--place', in the new text.
The same line and column of the same row, when it is still there.  When
it is folded away, the row it is folded into; when it is gone, the row
that was below it, or else above it, in the same section.  With none of
those, and off the rows, the same line number."
  (let* ((target (plist-get place :target))
         (section (plist-get place :section))
         (find (lambda (target) (and target (tmuxel-sidebar--find target section))))
         (same (funcall find target))
         (start
          (or same
              (and target
                   (or (seq-some (lambda (up)
                                   (when-let* ((pos (funcall find up))
                                               (fold (get-text-property pos 'tmuxel-fold))
                                               ((tmuxel-sidebar--folded-p
                                                 (get-text-property pos 'tmuxel-fold-type)
                                                 fold)))
                                     pos))
                                 (plist-get place :under))
                       ;; The last pane of a window has no row of its own.
                       (when-let* ((window (tmuxel-sidebar--pane-window target)))
                         (and (member window (plist-get place :under))
                              (funcall find window)))
                       (seq-some find (plist-get place :after))
                       (seq-some find (plist-get place :before))))
              (and (plist-get place :heading)
                   (tmuxel-sidebar--fold-pos (plist-get place :heading))))))
    (save-excursion
      (if (null start)
          (progn (goto-char (point-min))
                 (forward-line (1- (plist-get place :line))))
        (goto-char start)
        (when same
          (forward-line (plist-get place :into))
          (when (>= (point) (or (next-single-property-change start 'tmuxel-target)
                                (point-max)))
            (goto-char start))))
      (move-to-column (plist-get place :column))
      (point))))

(defun tmuxel-sidebar--prune (snap)
  "Forget the folds of tmux nodes SNAP no longer has.
An empty SNAP prunes nothing: tmux may just be between servers."
  (when (tmuxel-snapshot-sessions snap)
    (let ((live (make-hash-table :test #'equal)))
      (dolist (x (tmuxel-snapshot-sessions snap)) (puthash (tmuxel-session-id x) t live))
      (dolist (x (tmuxel-snapshot-windows snap)) (puthash (tmuxel-window-id x) t live))
      (dolist (x (tmuxel-snapshot-panes snap)) (puthash (tmuxel-pane-id x) t live))
      (maphash (lambda (id _)
                 (when (and (stringp id)
                            (not (gethash (string-remove-prefix "done:" id) live)))
                   (remhash id tmuxel-sidebar--folded)))
               tmuxel-sidebar--folded))))

(defun tmuxel-sidebar--redraw (&optional snap)
  "Redraw the sidebar buffer from SNAP, leaving every cursor where it was.
Nothing is touched when the text would not change."
  (when-let* ((buffer (get-buffer tmuxel-sidebar-buffer-name)))
    (let ((snap (or snap tmuxel-sidebar--snap (tmuxel-snapshot))))
      (setq tmuxel-sidebar--snap snap)
      (tmuxel-sidebar--prune snap)
      (unless tmuxel-agent-counts
        (setq tmuxel-agent-counts (tmuxel-agent--count snap)))
      (let* ((win (get-buffer-window buffer t))
             (text (let ((tmuxel-sidebar--width
                          (if win (window-max-chars-per-line win) tmuxel-sidebar-width))
                         (tmuxel--remapping
                          ;; The rest, hundreds with dimmer.el, has no say
                          ;; in the size of a glyph.
                          (when-let* ((default (assq 'default
                                                     (buffer-local-value
                                                      'face-remapping-alist buffer))))
                            (list default))))
                     (with-temp-buffer
                       (tmuxel-sidebar--render snap)
                       (buffer-string)))))
        (with-current-buffer buffer
          (unless (equal-including-properties text (buffer-string))
            (let* ((wins (get-buffer-window-list buffer nil t))
                   (places (mapcar (lambda (w)
                                     (list w (tmuxel-sidebar--place (window-point w))
                                           ;; By row too, or what is on
                                           ;; screen slides when rows above
                                           ;; it come and go.
                                           (and (> (window-start w) (point-min))
                                                (tmuxel-sidebar--place (window-start w)))))
                                   wins))
                   (here (tmuxel-sidebar--place (point)))
                   (inhibit-read-only t))
              (erase-buffer)
              (insert text)
              (goto-char (tmuxel-sidebar--restore here))
              (pcase-dolist (`(,w ,place ,start) places)
                (set-window-start w (if start
                                        (save-excursion
                                          (goto-char (tmuxel-sidebar--restore start))
                                          (line-beginning-position))
                                      (point-min))
                                  t)
                (set-window-point w (tmuxel-sidebar--restore place)))
              ;; Its overlay went with the text, and comes back only
              ;; after a command.
              (when (eq (window-buffer) buffer)
                (cond ((bound-and-true-p hl-line-mode) (hl-line-highlight))
                      ((bound-and-true-p global-hl-line-mode) (global-hl-line-highlight))))
              (tmuxel-sidebar--spin-place)
              (run-hooks 'tmuxel-sidebar-redraw-hook)))
          (tmuxel-sidebar--spin-start))))))

(defun tmuxel-sidebar--entry-range ()
  "Return the bounds of all lines of the row at point, for `hl-line-mode'.
A line that is no row, such as a heading, is by itself."
  (let ((target (get-text-property (line-beginning-position) 'tmuxel-target))
        (start (line-beginning-position))
        (end (line-beginning-position 2)))
    (when target
      (let ((in-row-p (lambda (pos)
                        (equal (get-text-property pos 'tmuxel-target) target))))
        (save-excursion
          (goto-char start)
          (while (and (not (bobp)) (funcall in-row-p (line-beginning-position 0)))
            (forward-line -1))
          (setq start (point))
          (goto-char end)
          (while (and (not (eobp)) (funcall in-row-p (point)))
            (forward-line 1))
          (setq end (point)))))
    (cons start end)))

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
  "Move the bars to the windows on screen and the one you are in."
  (when (and tmuxel-sidebar--snap (tmuxel-sidebar--visible-p))
    (ignore-errors (tmuxel-sidebar--redraw tmuxel-sidebar--snap))))

(defun tmuxel-sidebar--start ()
  "Start following tmux for the new sidebar."
  (add-hook 'tmuxel-reconcile-functions #'tmuxel-sidebar--on-reconcile)
  (add-hook 'window-selection-change-functions #'tmuxel-sidebar--on-selection)
  (add-hook 'window-buffer-change-functions #'tmuxel-sidebar--on-selection)
  (when (and tmuxel-sidebar-refresh-interval (not (timerp tmuxel-sidebar--timer)))
    (setq tmuxel-sidebar--timer
          (run-at-time tmuxel-sidebar-refresh-interval tmuxel-sidebar-refresh-interval
                       #'tmuxel-sidebar-refresh))))

(defun tmuxel-sidebar--stop ()
  "Stop following tmux; the sidebar is gone."
  (remove-hook 'tmuxel-reconcile-functions #'tmuxel-sidebar--on-reconcile)
  (remove-hook 'window-selection-change-functions #'tmuxel-sidebar--on-selection)
  (remove-hook 'window-buffer-change-functions #'tmuxel-sidebar--on-selection)
  (when (timerp tmuxel-sidebar--timer) (cancel-timer tmuxel-sidebar--timer))
  (tmuxel-sidebar--spin-stop)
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
        (task (get-text-property (point) 'tmuxel-task)))
    (if (equal (plist-get task :kind) "group")
        (tmuxel-sidebar-toggle)
      (tmuxel-sidebar--to-main-window)
      (if task
          (tmuxel-sidebar--open-task task)
        (tmuxel-open target)))))

(defun tmuxel-sidebar--to-main-window ()
  "Select the window you were last in before the sidebar."
  (let ((win (tmuxel-sidebar--main-window)))
    (when (and (window-live-p win)
               (not (eq (window-buffer win) (get-buffer tmuxel-sidebar-buffer-name))))
      (select-window win))))

(defun tmuxel-sidebar--open-task (task)
  "Show what subagent or background command TASK is doing.
A background command's output file is followed as it grows; a
subagent's transcript is shown readably (`tmuxel-transcript-show')."
  (let ((path (plist-get task :path)))
    (cond
     ((not (and path (file-readable-p path)))
      (user-error "%s: Claude Code wrote no output file for it (read-only row)"
                  (or (plist-get task :desc) (plist-get task :kind))))
     ((equal (plist-get task :kind) "agent")
      (tmuxel-transcript-show path (or (plist-get task :desc) (plist-get task :type))))
     (t
      (let ((buffer (find-file-noselect path t)))
        (pop-to-buffer-same-window buffer)
        (with-current-buffer buffer
          (view-mode 1)
          (auto-revert-tail-mode 1)
          (goto-char (point-max))))))))

(defun tmuxel-sidebar--fold-id ()
  "Return the session or window id to fold for the row at point."
  (or (get-text-property (point) 'tmuxel-fold)
      (let ((target (get-text-property (point) 'tmuxel-target)))
        (and target (string-prefix-p "%" target) tmuxel-sidebar--snap
             (when-let* ((p (seq-find (lambda (p) (equal (tmuxel-pane-id p) target))
                                      (tmuxel-snapshot-panes tmuxel-sidebar--snap))))
               (tmuxel-pane-window-id p))))))

(defun tmuxel-sidebar--fold-type (id)
  "Return the node type of fold ID; see `tmuxel-sidebar-initially-folded'."
  (cond ((symbolp id) id)
        ((string-prefix-p "$" id) 'session)
        ((string-prefix-p "@" id) 'window)
        ((string-prefix-p "done:" id) 'done)
        (t 'agent)))

(defun tmuxel-sidebar--fold-pos (id)
  "Return the start of the line that folds ID, or nil."
  (let ((pos (point-min)) found)
    (while (and (not found) pos (< pos (point-max)))
      (if (equal (get-text-property pos 'tmuxel-fold) id)
          (setq found pos)
        (setq pos (next-single-property-change pos 'tmuxel-fold))))
    found))

(defun tmuxel-sidebar-toggle ()
  "Fold or unfold the node at point: a section, session, window or agent.
On a pane, its window."
  (interactive)
  (let* ((id (or (tmuxel-sidebar--fold-id) (user-error "Nothing to fold on this line")))
         (type (or (get-text-property (point) 'tmuxel-fold-type)
                   (tmuxel-sidebar--fold-type id))))
    (puthash id (if (tmuxel-sidebar--folded-p type id) 'open 'folded)
             tmuxel-sidebar--folded)
    (tmuxel-sidebar--redraw)
    (when-let* ((pos (tmuxel-sidebar--fold-pos id)))
      (goto-char pos)
      (when-let* ((win (get-buffer-window (current-buffer))))
        (set-window-point win pos)))))

(defun tmuxel-sidebar--nodes ()
  "Return the foldable tmux and agent nodes, as (TYPE . ID)."
  (when-let* ((snap tmuxel-sidebar--snap))
    (append
     (mapcar (lambda (x) (cons 'session (tmuxel-session-id x))) (tmuxel-snapshot-sessions snap))
     (delq nil (mapcar (lambda (w) (and (> (or (tmuxel-window-panes w) 0) 1)
                                        (cons 'window (tmuxel-window-id w))))
                       (tmuxel-snapshot-windows snap)))
     (let (agents)
       (cl-labels ((walk (node)
                     (when (or (cdr node) (tmuxel-sidebar-tasks (car node)))
                       (push (cons 'agent (tmuxel-pane-id (car node))) agents))
                     (mapc #'walk (cdr node))))
         (mapc #'walk (tmuxel-sidebar-agents snap)))
       agents))))

(defconst tmuxel-sidebar--levels
  '((1 "sessions and agents" (session . folded) (agent . folded))
    (2 "windows" (session . open) (agent . open) (window . folded))
    (3 "everything" (session . open) (agent . open) (window . open)))
  "The fold levels: (LEVEL DESCRIPTION (TYPE . STATE)...).")

(defun tmuxel-sidebar--level ()
  "Return the fold level the sidebar is at, or nil when it is at none."
  (let ((nodes (tmuxel-sidebar--nodes)))
    (car (seq-find (lambda (level)
                     (seq-every-p (lambda (node)
                                    (let ((want (cdr (assq (car node) (cddr level)))))
                                      (or (null want)
                                          (eq (eq want 'folded)
                                              (and (tmuxel-sidebar--folded-p (car node) (cdr node)) t)))))
                                  nodes))
                   tmuxel-sidebar--levels))))

(defun tmuxel-sidebar-show-level (level)
  "Fold the tree to LEVEL: 1 sessions and agents, 2 windows, 3 everything.
Both sections open; point stays on its row, or the row that now holds it."
  (interactive "p")
  (let ((spec (or (assq level tmuxel-sidebar--levels) (user-error "No level %s" level)))
        (here (tmuxel-sidebar--place (point))))
    (pcase-dolist (`(,type . ,id) (tmuxel-sidebar--nodes))
      (when-let* ((state (cdr (assq type (cddr spec)))))
        (puthash id state tmuxel-sidebar--folded)))
    (puthash 'agents 'open tmuxel-sidebar--folded)
    (puthash 'tmux 'open tmuxel-sidebar--folded)
    (tmuxel-sidebar--redraw)
    (goto-char (tmuxel-sidebar--restore here))
    (message "Level %d: %s" level (nth 1 spec))))

(defun tmuxel-sidebar-show-level-1 ()
  "Fold the tree to its sessions and agents."
  (interactive)
  (tmuxel-sidebar-show-level 1))

(defun tmuxel-sidebar-show-level-2 ()
  "Fold the tree to its windows."
  (interactive)
  (tmuxel-sidebar-show-level 2))

(defun tmuxel-sidebar-show-level-3 ()
  "Unfold the whole tree."
  (interactive)
  (tmuxel-sidebar-show-level 3))

(defun tmuxel-sidebar-cycle-levels ()
  "Fold the tree to the next level: sessions, windows, everything."
  (interactive)
  (tmuxel-sidebar-show-level (pcase (tmuxel-sidebar--level) (1 2) (2 3) (_ 1))))

(defun tmuxel-sidebar--depth (pos)
  "Return how deep in the tree the row at POS is, 0 at the top."
  (or (get-text-property pos 'tmuxel-depth) 0))

(defun tmuxel-sidebar-up ()
  "Go to the row the row at point is under: its window, session or agent."
  (interactive)
  (let* ((starts (tmuxel-sidebar--row-starts))
         (here (or (seq-find (lambda (pos)
                               (equal (get-text-property pos 'tmuxel-target)
                                      (get-text-property (point) 'tmuxel-target)))
                             starts)
                   (user-error "Not on a row")))
         (depth (tmuxel-sidebar--depth here))
         (parent (seq-find (lambda (pos) (< (tmuxel-sidebar--depth pos) depth))
                           (reverse (seq-filter (lambda (pos) (< pos here)) starts)))))
    (if parent (goto-char parent) (user-error "At the top"))))

(defun tmuxel-sidebar--tmux-target ()
  "Return the tmux target of the row at point, or signal a `user-error'.
Subagent and background command rows have none: they are read-only."
  (when (get-text-property (point) 'tmuxel-task)
    (user-error "A subagent or background command: read-only, RET shows its output"))
  (tmuxel-sidebar--target))

(defun tmuxel-sidebar-act ()
  "Choose an action to run on the row at point."
  (interactive)
  (let ((target (tmuxel-sidebar--tmux-target)))
    (tmuxel-sidebar--to-main-window)
    (tmuxel-act target))
  (tmuxel-sidebar-refresh))

(defun tmuxel-sidebar--dispatch (clauses stay)
  "Run the action of CLAUSES for the row at point, then refresh.
CLAUSES is a list of (KINDS FUNCTION); FUNCTION runs on the row's
target when the row's kind is in KINDS.  It runs in the window you
were last in, so a buffer it opens does not replace the sidebar;
with STAY the sidebar is selected again afterwards."
  (let* ((target (tmuxel-sidebar--tmux-target))
         (kind (tmuxel-target-kind target))
         (fn (or (cadr (seq-find (lambda (c) (memq kind (car c))) clauses))
                 (user-error "Not for a %s" kind)))
         (sidebar (selected-window)))
    (tmuxel-sidebar--to-main-window)
    (unwind-protect (funcall fn target)
      (when (and stay (window-live-p sidebar)) (select-window sidebar)))
    (tmuxel-sidebar-refresh)))

(defmacro tmuxel-sidebar-define-action (name doc &rest clauses)
  "Define sidebar command NAME, documented by DOC, acting on the row at point.
CLAUSES are (KINDS FUNCTION): FUNCTION, from `tmuxel-actions', runs
on the row's target when its kind (session, window or pane) is in
the list KINDS.  A leading :open keeps you in the window it opened
instead of returning to the sidebar."
  (declare (indent 1) (doc-string 2))
  (let ((stay (not (eq (car clauses) :open))))
    (when (eq (car clauses) :open) (setq clauses (cdr clauses)))
    `(defun ,name ()
       ,doc
       (interactive)
       (tmuxel-sidebar--dispatch
        (list ,@(mapcar (lambda (c) `(list ',(car c) #',(cadr c))) clauses))
        ,stay))))

(tmuxel-sidebar-define-action tmuxel-sidebar-new-window
  "Create a window in the session at point and open it.
On a window or pane, the new window goes after its window."
  :open ((session window pane) tmuxel-action-new-window))

(defun tmuxel-sidebar-new-session ()
  "Create a tmux session and open it."
  (interactive)
  (tmuxel-sidebar--to-main-window)
  (tmuxel-action-new-session)
  (tmuxel-sidebar-refresh))

(tmuxel-sidebar-define-action tmuxel-sidebar-rename
  "Rename the session or window at point; on a pane, set its title."
  ((session) tmuxel-action-rename-session)
  ((window) tmuxel-action-rename-window)
  ((pane) tmuxel-action-title-pane))

(tmuxel-sidebar-define-action tmuxel-sidebar--kill-one
  "Kill the session, window or pane at point (asks first)."
  ((session) tmuxel-action-kill-session)
  ((window) tmuxel-action-kill-window)
  ((pane) tmuxel-action-kill-pane))

(defun tmuxel-sidebar-kill ()
  "Kill the marked rows, or the row at point (asks first)."
  (interactive)
  (if (not tmuxel-sidebar--marked)
      (tmuxel-sidebar--kill-one)
    (let ((targets (tmuxel-sidebar--selection)))
      (when (tmuxel--confirm "Kill %s? " (tmuxel-sidebar--describe targets))
        ;; Panes first, sessions last: a kill must not take a later
        ;; target with it.
        (let ((tmuxel-confirm-destructive nil))
          (dolist (kind '(pane window session))
            (dolist (target targets)
              (when (and (eq (tmuxel-target-kind target) kind) (tmuxel-resolve target))
                (pcase kind
                  ('pane (tmuxel-action-kill-pane target))
                  ('window (tmuxel-action-kill-window target))
                  ('session (tmuxel-action-kill-session target)))))))
        (setq tmuxel-sidebar--marked nil)
        (tmuxel-sidebar-refresh)))))

(tmuxel-sidebar-define-action tmuxel-sidebar-split-right
  "Split the window or pane at point side by side."
  ((window pane) tmuxel-action-split-horizontally))

(tmuxel-sidebar-define-action tmuxel-sidebar-split-below
  "Split the window or pane at point top and bottom."
  ((window pane) tmuxel-action-split-vertically))


(tmuxel-sidebar-define-action tmuxel-sidebar-swap
  "Swap the window or pane at point with another one."
  ((window) tmuxel-action-swap-window)
  ((pane) tmuxel-action-swap-pane))

(defun tmuxel-sidebar--session-up (target)
  "Move session TARGET one place earlier in the list."
  (tmuxel-arrange-shift-session target -1 tmuxel-sidebar--snap))

(defun tmuxel-sidebar--session-down (target)
  "Move session TARGET one place later in the list."
  (tmuxel-arrange-shift-session target 1 tmuxel-sidebar--snap))

(tmuxel-sidebar-define-action tmuxel-sidebar-move-up
  "Move the window at point one place earlier in its session.
On a session, move the session one place earlier in the list."
  ((session) tmuxel-sidebar--session-up)
  ((window) tmuxel-action-move-left))

(tmuxel-sidebar-define-action tmuxel-sidebar-move-down
  "Move the window at point one place later in its session.
On a session, move the session one place later in the list."
  ((session) tmuxel-sidebar--session-down)
  ((window) tmuxel-action-move-right))

(tmuxel-sidebar-define-action tmuxel-sidebar-break
  "Break the pane at point out into its own window."
  ((pane) tmuxel-action-break-pane))

(tmuxel-sidebar-define-action tmuxel-sidebar-zoom
  "Toggle zoom of the pane at point, or of the window's active pane."
  ((window pane) tmuxel-action-zoom))

(tmuxel-sidebar-define-action tmuxel-sidebar-send
  "Send a line of text to the window or pane at point."
  ((window pane) tmuxel-action-send-line))

(tmuxel-sidebar-define-action tmuxel-sidebar-note
  "Put a note of one line on the agent at point, or change it.
Say what the states cannot: whom or what you are waiting for.  An empty
note takes it away.  It is kept on the tmux pane, so it outlives Emacs."
  ((window pane) tmuxel-action-note))

(tmuxel-sidebar-define-action tmuxel-sidebar-capture
  "Show the scrollback of the window or pane at point."
  :open ((window pane) tmuxel-action-capture))

(tmuxel-sidebar-define-action tmuxel-sidebar-respawn
  "Respawn the window or pane at point (asks first)."
  ((window pane) tmuxel-action-respawn))

(tmuxel-sidebar-define-action tmuxel-sidebar-open-other-window
  "Open the row at point in another window."
  :open ((session window pane) tmuxel-action-open-other-window))

(defconst tmuxel-sidebar-key-help
  '(("RET" . "open") ("o" . "open other") ("TAB" . "fold") ("S-TAB" . "fold levels")
    ("1 2 3" . "level") ("^" . "up a row") ("N P" . "next, previous agent or session")
    ("c" . "new window")
    ("C" . "new session") ("r" . "rename") ("D" . "kill") ("m" . "mark")
    ("u" . "unmark") ("U" . "unmark all") ("w" . "pick up") ("y" . "drop after")
    ("Y" . "drop before") ("M" . "move to") ("<" . "up") (">" . "down")
    ("e" . "edit as text") ("|" . "split right") ("_" . "split below") ("s" . "swap")
    ("b" . "break pane") ("z" . "zoom") ("i" . "note") ("x" . "send") ("v" . "scrollback")
    ("R" . "respawn") ("." . "all actions") ("a" . "next agent") ("g" . "refresh"))
  "The sidebar's keys and what they do, for `tmuxel-sidebar-help'.")

(defun tmuxel-sidebar-help ()
  "Show the sidebar's keys in the echo area."
  (interactive)
  (message "%s"
           (mapconcat (lambda (k) (concat (propertize (car k) 'face 'help-key-binding)
                                          " " (cdr k)))
                      tmuxel-sidebar-key-help "  ")))

;;;; Rearranging: marks, pick up and drop

(defun tmuxel-sidebar--selection ()
  "Return the marked targets, else the row at point's, in list order."
  (if tmuxel-sidebar--marked
      (seq-sort-by (lambda (target) (or (tmuxel-sidebar--find target) most-positive-fixnum))
                   #'< tmuxel-sidebar--marked)
    (list (tmuxel-sidebar--tmux-target))))

(defun tmuxel-sidebar--one-kind (targets)
  "Return the kind TARGETS share, or signal a `user-error' when they mix."
  (let ((kinds (seq-uniq (mapcar #'tmuxel-target-kind targets))))
    (when (cdr kinds)
      (user-error "Marked rows mix %s: mark one kind at a time"
                  (mapconcat #'symbol-name kinds " and ")))
    (car kinds)))

(defun tmuxel-sidebar--describe (targets)
  "Describe TARGETS for a prompt or message."
  (if (cdr targets)
      (format "%d %ss" (length targets) (tmuxel-target-kind (car targets)))
    (ignore-errors (tmuxel--label (car targets)))))

(defun tmuxel-sidebar--set-mark (on)
  "Mark the row at point when ON, else unmark it; move to the next row."
  (let ((target (tmuxel-sidebar--tmux-target)))
    (setq tmuxel-sidebar--marked (delete target tmuxel-sidebar--marked))
    (when on
      (setq tmuxel-sidebar--marked (append tmuxel-sidebar--marked (list target)))))
  (tmuxel-sidebar--redraw)
  (tmuxel-sidebar--move 1))

(defun tmuxel-sidebar-mark ()
  "Mark the row at point and move to the next.
\\<tmuxel-sidebar-mode-map>\\[tmuxel-sidebar-pick-up], \\[tmuxel-sidebar-move-to] and \\[tmuxel-sidebar-kill] act on the marked rows."
  (interactive)
  (tmuxel-sidebar--set-mark t))

(defun tmuxel-sidebar-unmark ()
  "Unmark the row at point and move to the next."
  (interactive)
  (tmuxel-sidebar--set-mark nil))

(defun tmuxel-sidebar-unmark-all ()
  "Unmark every row, and put back what you picked up."
  (interactive)
  (setq tmuxel-sidebar--marked nil tmuxel-sidebar--held nil)
  (tmuxel-sidebar--redraw))

(defun tmuxel-sidebar--place-at (targets anchor before)
  "Put TARGETS, of one kind, next to the row target ANCHOR.
After it, or with BEFORE before it.  Windows land exactly there (on a
session row: at its end or start); panes join ANCHOR's window (on a
session row: become windows of their own there); sessions take that
place in the list (on a window or pane row: next to its session)."
  (pcase (tmuxel-sidebar--one-kind targets)
    ('session
     (tmuxel-arrange-place-sessions targets (tmuxel--session-target-of anchor) before
                                    tmuxel-sidebar--snap))
    ('window
     (tmuxel-arrange-place-windows
      targets (if (eq (tmuxel-target-kind anchor) 'session) anchor
                (tmuxel--window-target-of anchor))
      before))
    ('pane
     (if (eq (tmuxel-target-kind anchor) 'session)
         (tmuxel-arrange-break-panes targets anchor before)
       (tmuxel-arrange-join-panes targets anchor before)))))

(defun tmuxel-sidebar-pick-up ()
  "Pick up the marked rows, or the row at point, to drop elsewhere.
Move to where they go and drop them after that row with
\\<tmuxel-sidebar-mode-map>\\[tmuxel-sidebar-drop], before it with \\[tmuxel-sidebar-drop-before].
Picking up again while holding puts them back."
  (interactive)
  (if tmuxel-sidebar--held
      (progn (setq tmuxel-sidebar--held nil)
             (tmuxel-sidebar--redraw)
             (message "Put back"))
    (let ((targets (tmuxel-sidebar--selection)))
      (tmuxel-sidebar--one-kind targets)
      (setq tmuxel-sidebar--held targets tmuxel-sidebar--marked nil)
      (tmuxel-sidebar--redraw)
      (message (substitute-command-keys
                "Holding %s: \\<tmuxel-sidebar-mode-map>\\[tmuxel-sidebar-drop] drops it after a row, \\[tmuxel-sidebar-drop-before] before, \\[tmuxel-sidebar-pick-up] puts it back")
               (tmuxel-sidebar--describe targets)))))

(defun tmuxel-sidebar-drop (&optional before)
  "Drop what you picked up after the row at point; with BEFORE, before it.
See `tmuxel-sidebar--place-at' for where each kind lands."
  (interactive "P")
  (unless tmuxel-sidebar--held
    (user-error (substitute-command-keys
                 "Nothing held: \\<tmuxel-sidebar-mode-map>\\[tmuxel-sidebar-pick-up] picks up the row at point or the marked rows")))
  (let ((anchor (tmuxel-sidebar--tmux-target)))
    (tmuxel-sidebar--place-at tmuxel-sidebar--held anchor before)
    (setq tmuxel-sidebar--held nil)
    (tmuxel-sidebar-refresh)))

(defun tmuxel-sidebar-drop-before ()
  "Drop what you picked up before the row at point."
  (interactive)
  (tmuxel-sidebar-drop t))

(defun tmuxel-sidebar-move-to (&optional before)
  "Move the marked rows, or the row at point, next to one you name.
They go after it, or with BEFORE (a prefix argument) before it; see
`tmuxel-sidebar--place-at'.  Name a session to put windows at its end."
  (interactive "P")
  (let* ((targets (tmuxel-sidebar--selection))
         (kind (tmuxel-sidebar--one-kind targets))
         (anchor (tmuxel-read-target
                  (format "Move %s %s: " (tmuxel-sidebar--describe targets)
                          (if before "before" "after"))
                  (if (eq kind 'session) '(session) '(session window)))))
    (tmuxel-sidebar--place-at targets anchor before)
    (setq tmuxel-sidebar--marked nil)
    (tmuxel-sidebar-refresh)))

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

(defun tmuxel-sidebar--top-starts ()
  "Return where each section heading, and each row right under one, begins."
  (save-excursion
    (goto-char (point-min))
    (let (starts prev)
      (while (not (eobp))
        (let* ((target (get-text-property (point) 'tmuxel-target))
               (depth (get-text-property (point) 'tmuxel-depth)))
          (when (if target
                    (and (eql depth 0) (not (equal target prev)))
                  (memq (get-text-property (point) 'tmuxel-fold) '(agents tmux)))
            (push (point) starts))
          (setq prev target))
        (forward-line 1))
      (nreverse starts))))

(defun tmuxel-sidebar-next-top (n)
  "Move to the next agent, session or section heading; with N, the Nth.
What is under them, such as subagents, windows and panes, is skipped."
  (interactive "p")
  (let* ((bol (line-beginning-position))
         (starts (tmuxel-sidebar--top-starts))
         (ahead (if (> n 0)
                    (seq-filter (lambda (pos) (> pos bol)) starts)
                  (nreverse (seq-filter (lambda (pos) (< pos bol)) starts)))))
    (when (and ahead (/= n 0))
      (goto-char (nth (1- (min (abs n) (length ahead))) ahead)))))

(defun tmuxel-sidebar-previous-top (n)
  "Move to the previous agent, session or section heading; with N, the Nth.
From inside one, its own row is the first."
  (interactive "p")
  (tmuxel-sidebar-next-top (- n)))

(defvar-keymap tmuxel-sidebar-mode-map
  :doc "Keymap of `tmuxel-sidebar-mode'.
Evil's normal state shadows these keys; to use them there, bind them
in this map with `evil-define-key*' for the normal state."
  :parent special-mode-map
  "RET" #'tmuxel-sidebar-open
  "<mouse-1>" #'tmuxel-sidebar-open
  "TAB" #'tmuxel-sidebar-toggle
  "<backtab>" #'tmuxel-sidebar-cycle-levels
  "1" #'tmuxel-sidebar-show-level-1
  "2" #'tmuxel-sidebar-show-level-2
  "3" #'tmuxel-sidebar-show-level-3
  "^" #'tmuxel-sidebar-up
  "n" #'tmuxel-sidebar-next
  "p" #'tmuxel-sidebar-previous
  "N" #'tmuxel-sidebar-next-top
  "P" #'tmuxel-sidebar-previous-top
  "." #'tmuxel-sidebar-act
  "a" #'tmuxel-agent-next
  "g" #'tmuxel-sidebar-refresh
  "o" #'tmuxel-sidebar-open-other-window
  "c" #'tmuxel-sidebar-new-window
  "C" #'tmuxel-sidebar-new-session
  "r" #'tmuxel-sidebar-rename
  "D" #'tmuxel-sidebar-kill
  "|" #'tmuxel-sidebar-split-right
  "_" #'tmuxel-sidebar-split-below
  "m" #'tmuxel-sidebar-mark
  "u" #'tmuxel-sidebar-unmark
  "U" #'tmuxel-sidebar-unmark-all
  "w" #'tmuxel-sidebar-pick-up
  "y" #'tmuxel-sidebar-drop
  "Y" #'tmuxel-sidebar-drop-before
  "M" #'tmuxel-sidebar-move-to
  "e" #'tmuxel-edit
  "C-x C-q" #'tmuxel-edit
  "s" #'tmuxel-sidebar-swap
  "<" #'tmuxel-sidebar-move-up
  ">" #'tmuxel-sidebar-move-down
  "b" #'tmuxel-sidebar-break
  "z" #'tmuxel-sidebar-zoom
  "i" #'tmuxel-sidebar-note
  "x" #'tmuxel-sidebar-send
  "v" #'tmuxel-sidebar-capture
  "R" #'tmuxel-sidebar-respawn
  "?" #'tmuxel-sidebar-help)

(define-derived-mode tmuxel-sidebar-mode special-mode "tmuxel-sidebar"
  "Major mode of the tmuxel sidebar.

\\{tmuxel-sidebar-mode-map}"
  (setq-local truncate-lines t
              revert-buffer-function (lambda (&rest _) (tmuxel-sidebar-refresh)))
  (setq-local mode-line-format nil)
  (setq-local hl-line-range-function #'tmuxel-sidebar--entry-range)
  (face-remap-add-relative 'default 'tmuxel-sidebar)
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
