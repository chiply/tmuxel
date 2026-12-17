# tmuxel

A bridge between Emacs and tmux. tmux's `PREFIX w` tree lives in the
minibuffer: pick a window and it opens in a terminal buffer of its own
(ghostel when installed), named the way tmux names it, led by the pane's title when it has one:
`*tmux 0:2 nvim*`, `*deploy logs — tmux 0:3 zsh*`.
Pick it again and you are switched back to that buffer.

Around that core, tmuxel carries the rest of the traffic between the two:
send code from a buffer to a REPL in a pane, read a pane's output in an
Emacs buffer where `next-error` works, share the kill ring with tmux's
paste buffers, keep one tmux session per project, and watch every window
in a live table.

```
tmux:
──── 0  2 windows  (attached)  ● 1  12m ago ─────────────────────────────────
├─ 1: node             ●   activity    1 pane  npm run dev     ~/src/plan  main     8d ago
└─ 2: claude: "build"                  1 pane  claude          ~/src/plan  main    29m ago
──── emacs  1 window  24d ago ───────────────────────────────────────────────
└─ 1: emacs*               zoomed      2 panes zsh             ~                   24d ago
```

## Contents

- [How buffers map onto windows](#how-buffers-map-onto-windows)
- [Install](#install)
- [The tree](#the-tree)
- [Commands](#commands)
- [The sidebar](#the-sidebar)
- [Bridging Emacs and tmux](#bridging-emacs-and-tmux)
  - [Windows in `consult-buffer`](#windows-in-consult-buffer)
  - [Sending code to a pane](#sending-code-to-a-pane)
  - [Pane output as a buffer](#pane-output-as-a-buffer)
  - [tmux paste buffers and the kill ring](#tmux-paste-buffers-and-the-kill-ring)
  - [One session per project](#one-session-per-project)
  - [A live table of windows](#a-live-table-of-windows)
  - [Completing tmux targets in shells](#completing-tmux-targets-in-shells)
- [Actions](#actions)
- [What each VOMPECCC package adds](#what-each-vompeccc-package-adds)
- [Terminal backends](#terminal-backends)
- [Icons](#icons)
- [Customization](#customization)
- [Faces](#faces)
- [Development](#development)

## How buffers map onto windows

Every buffer belongs to one tmux window, its *home*. Inside the buffer
tmux works as usual. If you switch windows there with tmux keys, the
buffer drifts: the lighter shows `tmux→0:3 vim`. Choosing a window from
tmuxel always takes you to *that window's* buffer and points it back home.

Two buffers can show two windows of the same session side by side. Each
buffer attaches through a hidden grouped helper session (`_tmuxel_<s>_<w>`).
tmux's own `PREFIX w` collapses session groups, so helpers stay out of
sight there too. Helpers are killed with their buffer, and leftovers from
a crashed Emacs are cleaned up the next time a window is opened. See
[DESIGN.org](DESIGN.org).

A single control-mode client (`tmux -C`) listens for changes while any
tmuxel buffer exists: buffers follow window renames, notice drift, move
with a window moved to another session, and are killed when their window
closes (see `tmuxel-on-window-close`). It is event-driven, with no polling.

A buffer's `default-directory` follows the directory of the pane on
screen, as tmux reads it from the pane's process. So `find-file`,
`project.el`, compile and Magit start where you `cd`'d, in any shell or
program, with no shell setup. (Inside tmux the terminal never sees a
shell's OSC 7 directory report.) For a pane running ssh this is the
local directory ssh started in. Turn it off with `tmuxel-track-directory`.

## Install

Requires Emacs 29.1+ and tmux (tested on 3.6a; 3.4 does not work yet,
it shows no sessions). Everything else is optional. Only tmux on this
machine is supported; `DESIGN.org` has what remote servers would take.

```elisp
(use-package tmuxel
  :vc (:url "https://github.com/chiply/tmuxel")
  :bind-keymap ("C-c t" . tmuxel-command-map)
  :init
  ;; Optional: tmux windows in C-x b, and a session per project.
  (with-eval-after-load 'consult
    (require 'tmuxel-consult)
    (add-to-list 'consult-buffer-sources 'tmuxel-consult-source 'append))
  (with-eval-after-load 'project
    (add-to-list 'project-switch-commands '(tmuxel-project "tmux") t))
  :config
  (tmuxel-mode 1))
```

`tmuxel-mode` registers the Marginalia annotators, the Embark keymaps, the
Embark exporter and transformer. It does this whenever those packages
load, so load order does not matter. Turning it off removes them all and
stops the monitor.

tmuxel works when Emacs itself runs inside tmux: it unsets `$TMUX` for the
clients it starts, so tmux agrees to nest them.

## The tree

`tmuxel-switch` lists the windows of every session in tmux's order, one
section per session. A section's heading sums the session up: its window
count, whether a client is attached, how many of its windows are open in
Emacs (`●`), and its last activity. Sessions themselves are not
candidates; pick them with `tmuxel-switch-session`, act on them with
`tmuxel-act`.

Each window row carries these columns:

| column | shows |
|---|---|
| open | `●` when the window has a tmuxel buffer; `●→` when that buffer drifted to another window (the tooltip says which). Picking the row brings it home |
| state | what wants attention, most urgent first: `bell`, `exited N` (a failed exit), `activity`, `silent`, then modes that are easy to forget: `synced` (keystrokes go to every pane), `copy mode`, `zoomed`, and `last` (the window you were in before) |
| panes | the pane count |
| command | the full command line in the foreground, `npm run dev` rather than tmux's `node` (one `ps` run per prompt; see `tmuxel-annotate-full-command`) |
| directory | the active pane's working directory |
| branch | the Git branch of that directory, read from the repository's `HEAD` file with no process run; worktrees work, a detached HEAD shows its short hash |
| title | the pane title, for windows with several panes (a single pane's title is in the row already, as in `choose-tree`) |
| activity | how long since the window last saw output |

Pane rows (`tmuxel-switch-pane`) carry the active marker, state (`exited N`,
`copy mode`), command, directory, branch, title, size and pid.

**Preview.** With Consult, moving over a row previews it: the window's
own buffer when it is open in Emacs, else a capture of the window with
every pane laid out the way tmux draws it, borders included (a zoomed
window shows its zoomed pane). Previews are automatic; set
`tmuxel-preview` to nil to turn them off.

**Narrowing.** `e SPC` narrows to windows open in Emacs. Where a prompt
mixes kinds (sessions, windows and panes in `tmuxel-act` or
`tmuxel-switch-pane`), `s`, `w` and `p` narrow to one kind. Keys are only
offered when they can narrow something.

**Steady rows.** Symbols the frame's font lacks are drawn by a fallback
font, often a taller one, and the bold of the selected row can pick yet
another. tmuxel holds every row to the height of plain text: its own
glyphs (`■`, `●`, the tree lines) are checked against your font and fall
back to ASCII when needed, and fallback characters in tmux's text (icons
in window names, symbols in pane titles) are pinned to one font and
shrunk to fit. Moving through the list never makes rows jump.

## Commands

| key (`tmuxel-command-map`) | command | |
|---|---|---|
| `w` | `tmuxel-switch` | windows, like `PREFIX w`; `C-u` to act instead |
| `s` | `tmuxel-switch-session` | sessions, like `PREFIX s` |
| `p` | `tmuxel-switch-pane` | windows and their panes |
| `a` | `tmuxel-act` | action menu on a session or window (works without Embark) |
| `RET` | `tmuxel-terminal` | a new shell in this directory, at the end of a session (`tmuxel-terminal-session`, or the first) |
| `l` | `tmuxel-list` | live table of every window |
| `j` | `tmuxel-project` | this project's session, created in its root if missing |
| `x` | `tmuxel-send-dwim` | send the region, or the current line, to this buffer's pane |
| `X` | `tmuxel-send-string` | type text to send to a window |
| `t` | `tmuxel-send-set-target` | choose the pane this buffer (and project) sends to |
| `y` | `tmuxel-capture` | a pane's output in a searchable buffer |
| `o` | `tmuxel-to-org` | all of a window's text in an editable Org buffer, point where it was ([more](#a-windows-text-in-org)) |
| `P` | `tmuxel-yank` | yank one of tmux's paste buffers |
| `Y` | `tmuxel-copy-to-tmux` | copy the region (or latest kill) to tmux |
| `c` / `C` | `tmuxel-new-window` / `tmuxel-new-session` | |
| `r` / `R` | `tmuxel-rename-window` / `tmuxel-rename-session` | |
| `k` / `K` | `tmuxel-kill-window` / `tmuxel-kill-session` | |
| `m`, `<`, `>` | `tmuxel-move-window`, `-left`, `-right` | move to another session, or along the window list |
| `N` | `tmuxel-note` | a one-line note on the window's agent, shown in the sidebar |
| `g` | `tmuxel-reconcile` | resync buffers by hand |

In a tmuxel buffer, window and session commands act on that buffer's own
window. With `C-u`, they prompt instead.

Not on the map, for your own bindings: `tmuxel-send-region`,
`tmuxel-send-line`, `tmuxel-send-buffer`, `tmuxel-swap-window`,
`tmuxel-kill-ring-mode`.

### A window's text in Org

A terminal shows one screen of text, already wrapped and indented by the
program in it. `tmuxel-to-org` puts all of it in an ordinary Org buffer to
search, edit and copy from. Point lands on the text it was on in the
terminal, also when you had scrolled back. The same command there returns
to the terminal. The buffer visits no file; `C-x C-w` saves it in one.

For Claude Code the text comes from the session's transcript: what the
agent wrote, unwrapped, its Markdown turned into Org, from the very start.
Each prompt of yours is a heading, and tool calls are folded drawers
(`tmuxel-org-tool-lines`; 0 leaves them out). This needs the transcript's
path in a pane option, which a hook can set from the `transcript_path` it
is given:

    tmux set -p -t "$TMUX_PANE" @agent_transcript "$transcript_path"

Other windows give tmux's history, and the lines that tmux wrapped are
joined. An agent without a transcript wraps its own lines; those are joined
as well where that looks right, which is a guess.

## The sidebar

(To set it in fonts and colours of your own, see
[Styling the sidebar](#styling-the-sidebar).)

`M-x tmuxel-sidebar` toggles a side window with two sections. **agents**
lists every coding agent in a pane. **tmux** lists every session, window
and pane, each with a status, and its heading counts them, folded or
not: `4s 18w 25p` is 4 sessions, 18 windows and 25 panes. A bar in the first column marks the rows
Emacs shows: a heavy one for the window you are in, a light one for any
other tmuxel buffer on screen.

Each agent takes up to three lines: its name; its state, how long it
has been in that state, its model and effort level; its session cost
and how much of its context window it has used (amber past 75%, red
past 90%). Its subagents and background commands are nested under it
while they run, and for `tmuxel-sidebar-task-linger` seconds after.

The states use your theme's signal colours. `blocked` inherits `error`,
`done` inherits `success`, `working` inherits `warning` and `idle`
inherits `shadow`, so they read as red, green, yellow and grey on a
plain frame and as the theme's own hues elsewhere.

| key | does |
|---|---|
| `RET`, `o` | open the row (in another window with `o`); on a subagent, follow its transcript; on a background command, follow its output |
| `TAB` | fold or unfold the section, session, window or agent at point (on a pane, its window) |
| `S-TAB`, `1` `2` `3` | fold the whole tree to a level: sessions and agents, windows, everything |
| `^` | go to the row this one is under |
| `N` / `P` | next / previous agent, session or section heading, past what is under them |
| `c`, `C` | new window in the session at point (opened), new session |
| `r` | rename the session or window; set a pane's title |
| `D` | kill the session, window or pane, or every marked row (asks first) |
| `\|`, `_` | split the window or pane side by side, top and bottom |
| `m`, `u`, `U` | mark the row, unmark it, unmark everything |
| `w`, `y`, `Y` | pick up the marked rows or the row at point; drop them after the row at point, or before it |
| `M` | move the marked rows or the row at point next to a row you name (before it with `C-u`) |
| `<`, `>` | move the window earlier or later in its session; on a session, in the list |
| `e`, `C-x C-q` | edit the whole tree as text (`tmuxel-edit`) |
| `s` | swap the window or pane with another |
| `b`, `z` | break the pane out into its own window, toggle zoom |
| `i` | put a one-line note on the agent, such as whom you are waiting for; empty takes it away |
| `x`, `v`, `R` | send a line of text, show the scrollback, respawn |
| `.` | every action for the row (`tmuxel-actions`) |
| `a`, `g`, `?` | jump to the agent that wants you, refresh, list these keys |

Subagent and background command rows are read-only: tmux actions on
them say so.

### Folding

Both sections (agents and tmux), every session, every window with
more than one pane and every agent with subagents or background
commands fold. `TAB` folds the one at point; a folded row keeps its
most urgent state, and a folded agent counts what it hides
("2 tasks · 1 agent"). `S-TAB` steps the tree through three levels,
as Magit's do: 1 shows sessions and agents, 2 adds windows, 3 shows
everything; `1`, `2` and `3` go straight to one.

An agent that has sent off many subagents can have its finished ones
on one row, `8 done`: set `tmuxel-sidebar-group-done` to how many that
takes. `TAB` or `RET` unfolds it.

What starts folded is `tmuxel-sidebar-initially-folded`: a list of
`agents`, `tmux`, `session`, `window` and `agent`, or a function. To
keep the tmux tree closed until you open it:

```elisp
(setq tmuxel-sidebar-initially-folded '(tmux))
```

What you fold or unfold yourself stays that way, across refreshes,
until the session, window or pane goes away.

### Rearranging

The sidebar doubles as a structural editor. Pick up a row with `w`,
move to where it should go, and drop it with `y` (after that row) or
`Y` (before it):

- a **window** lands exactly there, in whichever session that row is
  in; dropped on a session row it goes at that session's end (or, with
  `Y`, its start);
- a **pane** joins the window of the row you drop it on; dropped on a
  session row it becomes a window of its own there;
- a **session** takes that place in the list.

Mark several rows of one kind with `m` first and `w` picks them all
up, keeping their order; `D` kills them all. `M` does the same as a
drop, with the destination named in the minibuffer instead.

tmux keeps no order of sessions, so tmuxel stores the one you give in
the global option `@tmuxel_session_order` and lists sessions in it
while `tmuxel-sort-order` is `index` (the default). Sessions it does not
know about yet come after, by id.

### Editing the tree as text

`e` (or `M-x tmuxel-edit`) turns the tree into indented lines of text,
the way `wdired` turns a directory listing into an editable buffer:

```
work  $3
  editor  @12  # nvim ~/src/app
  server  @14  # npm ~/src/app
    api  %31  # npm ~/src/app
    logs  %32  # tail ~/src/app
notes  $5
  journal  @20  # nvim ~/notes
```

Sessions sit at column 0, windows at 2, panes at 4; a window's panes
get lines only when it has more than one. The id at the end of a line
is how tmuxel tells lines apart, and the comment after it says what is
running. Then edit:

| to | do this |
|---|---|
| rename a session or window, or set a pane's title | change its name |
| reorder sessions, windows or panes | move lines (`M-<up>` and `M-<down>` take the lines under one along) |
| move a window to another session, or a pane to another window | move its line under the other one |
| kill a session, window or pane | delete its line |
| create a session, window or pane (a split) | add a line with no id |
| link a window into a second session | copy its line, id and all, under that session |

`C-c C-c` shows the plan, the tmux steps your edit amounts to, and
carries it out once you say yes; `C-c C-k` throws the edit away. A line
that does not make sense (a window above every session, a session or
window left with nothing in it) is refused before anything happens,
naming the line. If tmux changed while you were editing, you are asked
before anything is applied.

### What feeds the agents section

Pane user options carry everything, so any agent can publish them:

| option | set by | holds |
|---|---|---|
| `@agent_state` | a hook on each state change | `working`, `blocked`, `done`, `idle` |
| `@agent_state_at` | the same hook | epoch seconds of the change |
| `@agent_model`, `@agent_effort` | a status-line script | e.g. `Opus 5.5`, `xhigh` |
| `@agent_cost`, `@agent_ctx` | the status-line script | session cost in dollars, percent of the context window used |
| `@agent_links` | a script through which agents talk | its links to other agents (see `tmuxel-sidebar-links`) |
| `@agent_note` | you, with `i` in the sidebar or `tmuxel-note` | a line of your own, shown under the agent's name |
| `@agent_session` | the status-line script | the agent's own session name |
| `@agent_tasks`, `@agent_tasks_at` | a hook on subagent and tool events | a JSON-lines file of subagents and background commands, and when it changed |

Each line of the `@agent_tasks` file is an object with `id` and `kind`
(`agent`, `bash` or `monitor`) and any of `status` (`running`, `done`,
`failed`, `stopped`), `desc`, `type`, `cmd`, `path`, `at` and `end`; a
later line with the same `id` updates the task. For Claude Code, `path`
is the subagent's transcript, which has a `.meta.json` beside it, or the
background command's output file, which ends with
`[exited with code N]`. Agents in a known program
(`tmuxel-sidebar-agent-programs`) that publish nothing are still listed,
as "state unknown".

To show more on an agent's row, add a function to
`tmuxel-sidebar-agent-functions`. It is called with the agent's pane (a
`tmuxel-pane`) and returns a string, or nil. The string goes on the
row's third line, after the cost and context use. For example, to show
the agent's working directory:

```elisp
(add-hook 'tmuxel-sidebar-agent-functions
          (lambda (pane) (abbreviate-file-name (tmuxel-pane-path pane))))
```

A bar in the first column marks the rows whose terminal is on screen.
If you keep something else open beside a terminal, such as the diff of
what its agent changed, set `tmuxel-sidebar-companion-function` to a
function that takes a `tmuxel-pane` and returns non-nil when that
pane's companion is on screen. Its rows get a second bar, next to the
first: both bars on one row mean the terminal and the companion belong
together.

```elisp
;; Mark panes whose directory has a visible Magit status buffer.
(setq tmuxel-sidebar-companion-function
      (lambda (pane)
        (seq-some (lambda (w)
                    (with-current-buffer (window-buffer w)
                      (and (derived-mode-p 'magit-status-mode)
                           (file-in-directory-p (tmuxel-pane-path pane)
                                                default-directory))))
                  (window-list))))
```

To show this some other way, in the window margin for example, set
`tmuxel-sidebar-bars` to nil. The rows say what is on screen in text
properties: `tmuxel-shown` is `selected` for the terminal you are in and
`shown` for others on screen, and `tmuxel-companion` is t where the
companion is. `tmuxel-sidebar-redraw-hook` runs in the sidebar after
each redraw, to draw from them.

## Bridging Emacs and tmux

### Windows in `consult-buffer`

`tmuxel-consult-source` adds the tmux windows that have no buffer yet to
`consult-buffer` (`C-x b`); open ones are listed already, as buffers.
Choosing one opens it, moving over one previews it, `t SPC` narrows to
them, and Marginalia and Embark treat them as tmux windows. Add it as in
[Install](#install). The source is plain data, so the file loads without
Consult.

### Sending code to a pane

Edit in Emacs, run in tmux:

- `tmuxel-send-dwim` sends the region when it is active, else the current line.
- `tmuxel-send-region`, `tmuxel-send-line`, `tmuxel-send-buffer` do what
  they say. `tmuxel-send-line` moves to the next line afterwards, to step
  through a file (`tmuxel-send-advance`).

The first send asks which window or pane to send to. The buffer remembers
it, and so does its project: every other file of the project sends there
without asking. `C-u` picks another pane, and so does
`tmuxel-send-set-target`. A pane that has gone away is forgotten and the
next send asks again.

Text travels through a tmux paste buffer, so it arrives exactly as
written, whatever characters it holds. When the program in the pane asked
for bracketed paste (IPython, node, recent shells), a multi-line block
arrives as one input instead of line by line (`tmuxel-send-bracketed-paste`).
Trailing newlines are dropped and Enter is pressed once
(`tmuxel-send-press-enter`). The sent text flashes briefly.

### Pane output as a buffer

`tmuxel-capture` (or `C` on a row in Embark) shows a pane's whole
scrollback, colors kept, in a read-only `tmuxel-capture-mode` buffer, so
isearch, `occur` and `consult-line` work on it. With
`compilation-minor-mode` on, compiler and test errors in the output are
links: `next-error` visits each `file:line`, and the buffer's directory
is the pane's, so relative file names resolve. `g` captures again.

### tmux paste buffers and the kill ring

What tmux copy mode copies lands in tmux's paste buffers, out of Emacs's
reach. tmuxel bridges them:

- `tmuxel-yank` picks one of tmux's buffers, newest first, annotated with
  size and age, inserts it and adds it to the kill ring.
- `tmuxel-copy-to-tmux` puts the region, or the latest kill, in a new tmux
  buffer.
- `tmuxel-kill-ring-mode` joins the two for good: every kill also becomes
  a tmux buffer, and a newer tmux copy is what the next yank inserts, the
  way the system clipboard works. It calls the cut and paste functions set
  before it, so the system clipboard keeps working. Off by default, since
  it changes how every yank works.

### One session per project

`tmuxel-project` opens the tmux session of the current project, creating
it in the project's root the first time. The session is named after the
project (`project-name`), with `.` and `:` turned into `_` since tmux
reserves them; set `tmuxel-project-session-name-function` to name them
otherwise. Added to `project-switch-commands` (see [Install](#install)),
it becomes a choice when switching projects.

### A live table of windows

`tmuxel-list` shows every window in a table: session, index, name, open
marker, state, panes, command, directory, branch, activity. Columns sort
with a click or `S`. The keys are the Embark window actions (see
[Actions](#actions)), acting on the window at point: `RET` opens it, `r`
renames it, `k` kills it, and so on; `.` offers them all as a menu, `g`
refreshes.

The table keeps itself current while it is on screen: it is redrawn after
every change the monitor hears of, and every `tmuxel-list-refresh-interval`
seconds (default 3) for what tmux announces to no one, such as activity,
bells and the command a shell starts. The `ps` behind the command column
runs asynchronously, so refreshing never blocks Emacs. Hidden tables are
not refreshed.

`embark-export` from a tmuxel prompt opens the same table, limited to the
exported windows, in a buffer of its own.

### Completing tmux targets in shells

`tmuxel-capf` completes tmux targets (`session`, `session:index`,
`session:index.pane`) after a target flag such as `-t`, `-s` or `-c`, with
tmuxel's annotations. It is a standard completion-at-point function, so
Corfu shows it as a popup and Cape can merge it:

```elisp
(add-hook 'eshell-mode-hook
          (lambda () (add-hook 'completion-at-point-functions #'tmuxel-capf nil t)))
```

## Actions

Every action is in `tmuxel-actions`. The Embark keymaps, the fallback
menu (`tmuxel-act`) and the keys of `tmuxel-list` are all built from it,
so a new row shows up in all three (toggle `tmuxel-mode` after changing
it).

- **Any row**: `RET` open, `o` open in other window, `w` copy target,
  `i` info and options, `c` new window, `N` new session.
- **Session**: `r` rename, `k` kill (helpers too), `d` detach clients,
  `#` renumber windows.
- **Window**: `r` rename, `k` kill, `K` kill others, `m` move to session,
  `l` link, `u` unlink, `s` swap, `<` `>` move, `L` layout, `|` `-` split,
  `z` zoom, `y` synchronize-panes, `a` monitor-activity, `x` send text,
  `X` send keys, `C` capture, `R` respawn, `#` renumber.
- **Pane**: `k` kill, `b` break out, `j` join into window, `s` swap,
  `T` title, `M` mark, `|` `-` split, `z` zoom, `x` send text, `X` send
  keys, `C` capture, `R` respawn.

Killing and respawning ask first (`tmuxel-confirm-destructive`).

## What each VOMPECCC package adds

tmuxel works with any subset of these, and with none of them: a test
loads it in a bare Emacs and checks that nothing optional is loaded and
every feature works.

| package | with it | without it |
|---|---|---|
| Vertico | tree rows in one section per session | default completion UI (groups still work) |
| Orderless | `@`/`&` match annotations: command, directory, title | your completion styles |
| Marginalia | aligned columns, registered per category | the same fields via a builtin annotation function |
| Prescient | recency order when `tmuxel-sort-order` is `completion` | tmux order (the default anyway) |
| Embark | per-category actions on any row; `embark-export` to the live table | `C-u tmuxel-switch` / `tmuxel-act` menu |
| Consult | narrowing, live preview of every pane, history; windows in `consult-buffer` | plain `completing-read` |
| Corfu / Cape | `tmuxel-capf` popups for `-t TARGET` in shells | standard `completion-at-point` |

Inside tmuxel's prompts the annotations line up on the tree rows Vertico
shows, which are wider than the strings Marginalia measures, so
`marginalia-align` is not used there.

## Terminal backends

`tmuxel-terminal-backend` picks the terminal a buffer runs in; `auto`
takes the first installed of:

| backend | notes |
|---|---|
| ghostel 0.67+ | runs the tmux client directly through `ghostel-exec` |
| ghostel before 0.67 | runs it through a small wrapper script in `tmuxel-cache-directory`, since those releases can only start a shell |
| vterm | |
| eat | |
| term | built in, always available |

Each is covered by its own test (`make test-backends`).

## Icons

tmuxel draws its icons from `tmuxel-icons`: a few Unicode symbols, each
with an ASCII fallback. Only a symbol that keeps its line as high as
plain text is used, measured in your font, regular and bold, so rows
never jump.

For an icon font, put a function on `tmuxel-icon-functions`. It is
called with a KIND and an OBJECT and returns a string or nil; nil
leaves the kind to `tmuxel-icons`. Besides the status kinds and fold
markers, there are `session`, `window`, `pane`, `agent-pane` and
`task`, each with its record; the sidebar and tmuxel's own prompts
draw those, and with nothing on the hook they draw nothing. For
example, with [nerd-icons](https://github.com/rainstormstudio/nerd-icons.el):

```elisp
(defun my-tmuxel-icon (kind object)
  (pcase kind
    ('session (nerd-icons-codicon "nf-cod-terminal_tmux"))
    ('agent-pane (nerd-icons-mdicon "nf-md-robot"))
    ((or 'window 'pane)
     (pcase (if (tmuxel-window-p object) (tmuxel-window-command object)
              (tmuxel-pane-command object))
       ("nvim" (nerd-icons-devicon "nf-dev-vim"))
       ("python3" (nerd-icons-devicon "nf-dev-python"))))))

(add-hook 'tmuxel-icon-functions #'my-tmuxel-icon)
```

`sessions`, `windows` and `panes` stand before their numbers in the
sidebar's tmux heading (`4s 18w 25p` without them), and `tree-tee`,
`tree-end`, `tree-bar` and `tree-dash` draw its tree. `╰─` for
`tree-end` rounds the corners, for example.

A status icon takes its state's face, so an icon font's glyph keeps
the theme's colours. `tmuxel-candidate-icon` gives a candidate's icon
for completion UIs: icons stay out of the candidate's text, so they
never get in the way of matching. With Marginalia and
[nerd-icons-completion](https://github.com/rainstormstudio/nerd-icons-completion),
which also covers `consult-buffer`:

```elisp
(cl-defmethod nerd-icons-completion-get-icon (cand (_cat (eql 'tmuxel-window)))
  (concat (or (tmuxel-candidate-icon cand) "") " "))
;; and the same for `tmuxel-session' and `tmuxel-pane'
```

(with `all-the-icons-completion`, the method is
`all-the-icons-completion-get-icon`).


### Styling the sidebar

Everything a row can name has a face of its own:

| Face | For |
|---|---|
| `tmuxel-sidebar` | the whole buffer, under all the others |
| `tmuxel-sidebar-heading`, `-heading-line` | a section's title; its whole line |
| `tmuxel-sidebar-agent`, `-session` | names of agents, of tmux sessions |
| `tmuxel-sidebar-subagent`, `-command` | what a subagent was asked; a background command |
| `tmuxel-sidebar-window` | names of tmux windows |
| `tmuxel-sidebar-name-icon` | an icon-font glyph that a window's name starts with |
| `tmuxel-sidebar-number` | ages, costs, counts, indexes |
| `tmuxel-sidebar-model`, `-detail` | an agent's model; paths and other details |
| `tmuxel-sidebar-tree`, `-fold` | the lines of the tree; the fold markers |

So each can have a font too. Columns and line heights stay even as long
as the fonts share their metrics, as the five families of
[Monaspace](https://monaspace.githubnext.com) do. Give `tmuxel-sidebar`
one of them, so that the buffer's grid is theirs:

```elisp
(with-eval-after-load 'tmuxel-sidebar
  (set-face-attribute 'tmuxel-sidebar nil :family "Monaspace Neon")
  (set-face-attribute 'tmuxel-sidebar-heading nil :family "Monaspace Xenon")
  (set-face-attribute 'tmuxel-sidebar-agent nil :family "Monaspace Argon")
  (set-face-attribute 'tmuxel-sidebar-subagent nil :family "Monaspace Radon")
  (set-face-attribute 'tmuxel-sidebar-number nil :family "Monaspace Krypton")
  ;; A band across each heading.
  (set-face-attribute 'tmuxel-sidebar-heading-line nil
                      :background "gray90" :extend t))
```

Emacs picks the font of an icon from the fontset, whatever the face's
family. To have the sidebar's font draw them, give `tmuxel-sidebar` a
`:fontset` that maps the icons' ranges to it.

`tmuxel-sidebar-gauge`, a number of cells, draws an agent's context use
as a bar: `━━╾── 50%` in place of `ctx 50%`. It steps by half a cell, so
10 cells show 20 levels, and it is shorter where the sidebar is narrow.

The rows can say less, or line up better. All of these are off as tmuxel
comes:

```elisp
(setq tmuxel-sidebar-columns t              ; cost, context and changes in columns
      tmuxel-sidebar-agent-icons nil        ; names line up with the lines below them
      tmuxel-sidebar-short-location t       ; 3, not work:3, while that is enough
      tmuxel-sidebar-count-idle t           ; "1 working · 5 idle" in the heading
      tmuxel-sidebar-repeat-agent-state nil ; states of agents in one section only
      tmuxel-sidebar-one-line-sessions t)   ; the directory beside a session's name
```

```
 ▼ agents                       1 working · 1 idle
   ○ Parser rewrite                              1
     idle 17m · Opus 5.5 medium
     $34.03  ━━──────── 19%
   ● Release notes                               5
     working 2m · Opus 5.5 medium
      $1.71  ━━━━────── 38%  +3694 −184
```

`tmuxel-sidebar-spinner` animates the icon of whatever is working. It is
a list of frames, each as wide and high as an icon in the sidebar's font:

```elisp
(setq tmuxel-sidebar-spinner '("◐" "◓" "◑" "◒")
      tmuxel-sidebar-spinner-interval 0.25) ; seconds a frame
```

Its timer runs only while the sidebar is visible and something works.
Every frame is a redisplay, so a shorter interval costs more; the number
of spinners hardly matters.

`tmuxel-sidebar-links`, a number, shows how agents are connected beyond
who started whom, as that many rails at most beside their rows:

```
 ● planner   1:1 ━┓
 ● reviewer  1:2 ─╋╮
 ● worker    1:3 ◂┛│
 ● docs      1:4 ──╯
```

| kind | drawn | means |
|---|---|---|
| `waits` | heavy, arrow | waits for that agent |
| `message` | arrow | sent it a message; not drawn between an agent and one it started |
| `files` | no arrow | both edited the same files |

Agents publish links in the pane option `@agent_links`: `KIND:PANE`
words, each with an optional `:UNTIL` in epoch seconds, after which it is
no longer drawn. Links known otherwise, such as `files`, come from a
function of yours in `tmuxel-sidebar-link-functions`; nothing in tmuxel
looks for them. `tmuxel-sidebar-link-kinds` sets the looks, and takes
kinds of your own.

`tmuxel-sidebar-fade` lists faces for the names of agents idle for long,
so that the fresh ones stand out:

```elisp
(setq tmuxel-sidebar-fade '((3600 . tmuxel-sidebar-old)       ; an hour
                            (86400 . tmuxel-sidebar-older)))  ; a day
```

With `hl-line-mode` or `global-hl-line-mode`, the highlight covers every
line of the entry at point.

## Customization

**Talking to tmux**

- `tmuxel-tmux-program`: the tmux executable.
- `tmuxel-tmux-args`: arguments before every tmux command, to target
  another server: `("-L" "work")` or `("-S" "/path/to/socket")`.
- `tmuxel-helper-prefix`: name prefix of helper sessions (`_tmuxel_`).

**Buffers**

- `tmuxel-terminal-backend`: `auto`, `ghostel`, `vterm`, `eat` or `term`.
- `tmuxel-buffer-name-format`: default `"*%ttmux %s:%i %n*"`; `%s` session
  name, `%i` window index, `%n` window name, `%S` session id, `%I` window
  id, `%t` `TITLE — ` when the window's active pane has a title (else
  nothing). Buffers follow renames and title changes on the tmux side
  (titles need tmux 3.2+) unless you rename them yourself.
- `tmuxel-buffer-name-title-width`: longest title `%t` shows (40 columns).
- `tmuxel-display-buffer-action`: where buffers are shown.
- `tmuxel-settle-time`: a new terminal is shown once it is drawn, so that
  you do not see it come up in pieces; this is the most seconds to wait
  for that (0.8). With nil it is shown at once. If you open a terminal
  and then arrange windows around it, bind this to nil while you open it
  and call `tmuxel-settle` at the end.
- `tmuxel-kill-buffer-on-exit`: kill a buffer when its tmux client exits.
- `tmuxel-track-directory`: keep each buffer's `default-directory` on its
  pane's directory (on by default).
- `tmuxel-on-window-close`: `kill` or `keep` a buffer whose window closed.
- `tmuxel-monitor`: keep buffers in sync through the control client.
- `tmuxel-reconcile-delay`: seconds to batch a burst of tmux notifications.
- `tmuxel-cache-directory`: where tmuxel writes files.

**The tree**

- `tmuxel-sort-order`: `index` (tmux's default), `name`, `time`, or
  `completion` (leave it to your completion UI, e.g. Prescient).
- `tmuxel-show-panes`: list panes under their windows in `tmuxel-switch`.
- `tmuxel-preview`: live preview (on).
- `tmuxel-narrow-keys`: the narrowing keys and their labels.
- `tmuxel-annotate-full-command`: the foreground command line instead of
  tmux's command name (on; one `ps` run per prompt).
- `tmuxel-annotate-git-branch`: the branch column (on).

**Actions**

- `tmuxel-actions`: the action registry.
- `tmuxel-terminal-session`: the session `tmuxel-terminal` opens shells in,
  created when missing; nil for the first one.
- `tmuxel-confirm-destructive`: ask before killing or respawning.
- `tmuxel-layouts`: layouts offered by the layout action.

**Sending, capturing, projects, the table**

- `tmuxel-send-press-enter`, `tmuxel-send-bracketed-paste`,
  `tmuxel-send-advance`: see [Sending code to a pane](#sending-code-to-a-pane).
- `tmuxel-capture-history`: capture the whole history, not just the screen.
- `tmuxel-capture-errors`: `compilation-minor-mode` in capture buffers.
- `tmuxel-project-session-name-function`: a project's session name.
- `tmuxel-list-refresh-interval`: seconds between refreshes of a visible
  table, or nil for changes and `g` only.

**Hook**

- `tmuxel-reconcile-functions`: called with the snapshot after each
  reconcile, i.e. after every tmux change the monitor hears of.

## Faces

| face | used for |
|---|---|
| `tmuxel-annotation` | plain annotation fields |
| `tmuxel-annotation-flags` | the open marker, `activity`, `silent`, `synced` |
| `tmuxel-annotation-alert` | `bell` and a failed exit |
| `tmuxel-annotation-state` | `copy mode`, `zoomed`, `last`, a clean exit |
| `tmuxel-annotation-command` | the command column |
| `tmuxel-annotation-path` | working directories |
| `tmuxel-annotation-branch` | Git branches |
| `tmuxel-annotation-title` | pane titles |
| `tmuxel-preview-border` | pane borders in previews |
| `tmuxel-drift` | the lighter while a buffer has drifted |
| `tmuxel-agent-blocked`, `-done`, `-working`, `-idle` | agent states (inherit `error`, `success`, `warning`, `shadow`) |
| `tmuxel-sidebar-shown` | the sidebar's bar on rows Emacs shows |
| `tmuxel-sidebar-companion` | the second bar, on rows whose companion is on screen |
| `tmuxel-sidebar-marked`, `tmuxel-sidebar-held` | rows you marked, rows you picked up (inherit `match`, `region`) |
| `tmuxel-edit-id`, `tmuxel-edit-session` | ids and comments, and session names, in `tmuxel-edit` |
| `tmuxel-sidebar-model` | an agent's model in the sidebar |
| `tmuxel-sidebar-tight`, `tmuxel-sidebar-full` | context use past 75% and 90% |
| `tmuxel-transcript-prompt`, `-tool`, `-result`, `-error` | a followed subagent transcript |

## Development

Everything goes through the Makefile, and CI runs the same targets:

```sh
make compile            # byte-compile, warnings are errors
make test               # unit and feature tests in a bare emacs -Q
make test-degrade       # proves no optional package is needed
make deps               # Consult, Marginalia, Embark and linters into .deps/
make test-integration   # the tests with Consult, Marginalia and Embark present
make test-backends      # ghostel, vterm, eat and term (test/run-backend-tests.sh)
make lint               # package-lint, checkdoc, relint
```

`make test-backends` tests each terminal package whose directory is set
in `TMUXEL_GHOSTEL_DIR` (colon-separated, for a release before and after
0.67), `TMUXEL_VTERM_DIR` and `TMUXEL_EAT_DIR`; the built-in `term`
always runs. The CI workflow shows how to fetch each one.

The tests start their own tmux server (`-L tmuxel-test-<pid>`) and never
touch yours.
