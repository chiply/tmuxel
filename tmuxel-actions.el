;;; tmuxel-actions.el --- Actions on tmux sessions, windows and panes -*- lexical-binding: t; -*-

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

;; Every action is a plain function of one canonical target string
;; ("$0", "$0:@5", "%12").  Embark calls them with the `cdr' of the
;; candidate's `multi-category'; the fallback menu `tmuxel-act' calls
;; them the same way; `tmuxel-define-command' wraps the useful ones as
;; commands for M-x and key bindings.
;;
;; `tmuxel-actions' is the single registry: the Embark keymaps and the
;; fallback menu are both generated from it, so adding a row adds the
;; action everywhere.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'tmuxel-tmux)
(require 'tmuxel-terminal)
(require 'tmuxel-read)
(require 'tmuxel-capture)

(declare-function tmuxel-reconcile "tmuxel-monitor" (&optional snap))
(defvar tmuxel--monitor)

(defcustom tmuxel-confirm-destructive t
  "When non-nil, ask before killing or respawning anything."
  :group 'tmuxel
  :type 'boolean)

(defcustom tmuxel-layouts
  '("even-horizontal" "even-vertical" "main-horizontal" "main-vertical"
    "tiled")
  "Layouts offered by the select-layout action."
  :group 'tmuxel
  :type '(repeat string))

(declare-function ansi-color-apply "ansi-color" (string))

;;;; Plumbing

(defun tmuxel--record (target)
  "Return a fresh record for TARGET or signal a `user-error'."
  (or (tmuxel-resolve target)
      (user-error "Target %s no longer exists in tmux" target)))

(defun tmuxel--confirm (format-string &rest args)
  "Ask FORMAT-STRING with ARGS unless confirmations are off."
  (or (not tmuxel-confirm-destructive)
      (y-or-n-p (apply #'format format-string args))))

(defun tmuxel--changed ()
  "Bring buffers up to date after a structural change.
With the monitor running this happens on its own, from tmux's
notifications."
  (unless (and (boundp 'tmuxel--monitor) (process-live-p tmuxel--monitor))
    (when (fboundp 'tmuxel-reconcile)
      (tmuxel-reconcile))))

(defun tmuxel--run (&rest args)
  "Run tmux ARGS, then reconcile."
  (prog1 (apply #'tmuxel--call args)
    (tmuxel--changed)))

(defun tmuxel--label (target)
  "Return a human label for TARGET."
  (let ((r (tmuxel--record target)))
    (cond ((tmuxel-session-p r) (format "session %s" (tmuxel-session-name r)))
          ((tmuxel-window-p r) (format "window %s" (tmuxel--describe-window r)))
          ((tmuxel-pane-p r) (format "pane %s:%d.%d %s" (tmuxel-pane-session-name r)
                                     (tmuxel-pane-window-index r)
                                     (tmuxel-pane-index r) (tmuxel-pane-command r))))))

(defun tmuxel--window-target-of (target)
  "Return the window target that TARGET is or belongs to."
  (let ((r (tmuxel--record target)))
    (cond ((tmuxel-window-p r) target)
          ((tmuxel-pane-p r) (concat (tmuxel-pane-session-id r) ":"
                                     (tmuxel-pane-window-id r)))
          ((tmuxel-session-p r)
           (tmuxel-window-target
            (tmuxel-snapshot-active-window (tmuxel-snapshot) target))))))

(defun tmuxel--session-target-of (target)
  "Return the session id that TARGET is or belongs to."
  (let ((r (tmuxel--record target)))
    (cond ((tmuxel-session-p r) target)
          ((tmuxel-window-p r) (tmuxel-window-session-id r))
          ((tmuxel-pane-p r) (tmuxel-pane-session-id r)))))

(defun tmuxel--neighbour (target delta)
  "Return the window target DELTA places from window TARGET, or nil."
  (let* ((w (tmuxel--record target))
         (snap (tmuxel-snapshot))
         (windows (seq-sort-by #'tmuxel-window-index #'<
                               (seq-filter (lambda (x) (equal (tmuxel-window-session-id x)
                                                              (tmuxel-window-session-id w)))
                                           (tmuxel-snapshot-windows snap))))
         (pos (seq-position windows w (lambda (a b) (equal (tmuxel-window-id a)
                                                           (tmuxel-window-id b)))))
         (idx (and pos (+ pos delta)))
         (other (and idx (>= idx 0) (nth idx windows))))
    (and other (tmuxel-window-target other))))

;;;; Opening

(defun tmuxel-action-open (target)
  "Open TARGET in its tmuxel buffer."
  (tmuxel-open target))

(defun tmuxel-action-open-other-window (target)
  "Open TARGET in its tmuxel buffer, in another window."
  (tmuxel-open target '(display-buffer-pop-up-window
                        (inhibit-same-window . t))))

;;;; Shared

(defun tmuxel-action-copy (target)
  "Copy TARGET's human tmux target (session:index.pane) to the kill ring."
  (let* ((r (tmuxel--record target))
         (text (cond ((tmuxel-session-p r) (tmuxel-session-name r))
                     ((tmuxel-window-p r) (format "%s:%d" (tmuxel-window-session-name r)
                                                  (tmuxel-window-index r)))
                     ((tmuxel-pane-p r) (format "%s:%d.%d" (tmuxel-pane-session-name r)
                                                (tmuxel-pane-window-index r)
                                                (tmuxel-pane-index r))))))
    (kill-new text)
    (message "Copied %s" text)))

(defun tmuxel-action-info (target)
  "Describe TARGET: its record and its tmux options."
  (let* ((r (tmuxel--record target))
         (opts (ignore-errors
                 (cond ((tmuxel-session-p r) (tmuxel--call "show-options" "-t" target))
                       ((tmuxel-window-p r) (tmuxel--call "show-options" "-w" "-t" target))
                       ((tmuxel-pane-p r) (tmuxel--call "show-options" "-p" "-t" target))))))
    (with-help-window (format "*tmuxel %s*" (tmuxel--label target))
      (princ (format "%s  (%s)\n\n" (tmuxel--label target) target))
      (princ (pp-to-string r))
      (when (and opts (not (string-empty-p opts)))
        (princ "\nLocal options:\n")
        (princ opts)))))

(defun tmuxel-action-new-session (&optional _target)
  "Create a new session (name and directory prompted) and open it."
  (let* ((name (read-string "New session name: "))
         (dir (read-directory-name "Start directory: "))
         (args (append (list "new-session" "-d" "-P" "-F" "#{session_id}"
                             "-c" (expand-file-name dir))
                       (unless (string-empty-p name) (list "-s" name))))
         (sid (string-trim (apply #'tmuxel--call args))))
    (tmuxel-open sid)))

;;;; Sessions

(defun tmuxel-action-rename-session (target)
  "Rename session TARGET."
  (let* ((s (tmuxel--record target))
         (name (read-string (format "Rename session %s to: " (tmuxel-session-name s))
                            nil nil (tmuxel-session-name s))))
    (tmuxel--run "rename-session" "-t" target name)))

(defun tmuxel-action-kill-session (target)
  "Kill session TARGET and the helper sessions grouped with it."
  (when (tmuxel--confirm "Kill %s? " (tmuxel--label target))
    (let ((helpers (seq-filter
                    (lambda (h) (equal (car (tmuxel-helper-home (tmuxel-session-name h)))
                                       target))
                    (tmuxel-snapshot-helpers (tmuxel-snapshot)))))
      (tmuxel--call "kill-session" "-t" target)
      (dolist (h helpers)
        (ignore-errors (tmuxel--call "kill-session" "-t" (tmuxel-session-id h))))
      (tmuxel--changed))))

(defun tmuxel-action-new-window (target)
  "Create a window in TARGET's session (after TARGET if it is a window)."
  (let* ((name (read-string "New window name (empty for default): "))
         (r (tmuxel--record target))
         (place (if (tmuxel-session-p r)
                    (list "-t" (concat target ":"))
                  (list "-a" "-t" (tmuxel--window-target-of target))))
         (dir (cond ((tmuxel-window-p r) (tmuxel-window-path r))
                    ((tmuxel-pane-p r) (tmuxel-pane-path r))))
         (new (string-trim
               (apply #'tmuxel--call
                      (append (list "new-window" "-d" "-P" "-F"
                                    "#{session_id}:#{window_id}")
                              place
                              (and dir (list "-c" dir))
                              (unless (string-empty-p name) (list "-n" name)))))))
    (tmuxel-open new)))

(defun tmuxel-action-detach-session (target)
  "Detach every client attached to session TARGET."
  (tmuxel--run "detach-client" "-s" target))

(defun tmuxel-action-renumber-windows (target)
  "Renumber the windows of TARGET's session to close index gaps."
  (tmuxel--run "move-window" "-r" "-t" (tmuxel--session-target-of target)))

;;;; Windows

(defun tmuxel-action-rename-window (target)
  "Rename window TARGET."
  (let* ((w (tmuxel--record (tmuxel--window-target-of target)))
         (name (read-string (format "Rename window %s to: "
                                    (tmuxel--describe-window w))
                            nil nil (tmuxel-window-name w))))
    (tmuxel--run "rename-window" "-t" (tmuxel-window-target w) name)))

(defun tmuxel-action-kill-window (target)
  "Kill window TARGET."
  (let ((target (tmuxel--window-target-of target)))
    (when (tmuxel--confirm "Kill %s? " (tmuxel--label target))
      (tmuxel--run "kill-window" "-t" target))))

(defun tmuxel-action-kill-other-windows (target)
  "Kill every window in TARGET's session except TARGET."
  (let ((target (tmuxel--window-target-of target)))
    (when (tmuxel--confirm "Kill all windows but %s? " (tmuxel--label target))
      (tmuxel--run "kill-window" "-a" "-t" target))))

(defun tmuxel-action-move-window (target)
  "Move window TARGET to the end of another session."
  (let ((target (tmuxel--window-target-of target))
        (dest (tmuxel-read-target "Move window to session: " '(session))))
    (tmuxel--run "move-window" "-s" target "-t" (concat dest ":"))))

(defun tmuxel-action-link-window (target)
  "Link window TARGET into another session as well."
  (let ((target (tmuxel--window-target-of target))
        (dest (tmuxel-read-target "Link window into session: " '(session))))
    (tmuxel--run "link-window" "-s" target "-t" (concat dest ":"))))

(defun tmuxel-action-unlink-window (target)
  "Unlink window TARGET from its session (kept alive if linked elsewhere)."
  (tmuxel--run "unlink-window" "-t" (tmuxel--window-target-of target)))

(defun tmuxel-action-swap-window (target)
  "Swap window TARGET with another window."
  (let ((target (tmuxel--window-target-of target))
        (other (tmuxel-read-target "Swap with window: " '(window))))
    (tmuxel--run "swap-window" "-d" "-s" target "-t" other)))

(defun tmuxel-action-move-left (target)
  "Swap window TARGET with the window before it."
  (let ((target (tmuxel--window-target-of target)))
    (if-let* ((prev (tmuxel--neighbour target -1)))
        (tmuxel--run "swap-window" "-d" "-s" target "-t" prev)
      (user-error "Already the first window"))))

(defun tmuxel-action-move-right (target)
  "Swap window TARGET with the window after it."
  (let ((target (tmuxel--window-target-of target)))
    (if-let* ((next (tmuxel--neighbour target 1)))
        (tmuxel--run "swap-window" "-d" "-s" target "-t" next)
      (user-error "Already the last window"))))

(defun tmuxel-action-split-horizontally (target)
  "Split TARGET (window or pane) side by side."
  (tmuxel--run "split-window" "-h" "-t" target))

(defun tmuxel-action-split-vertically (target)
  "Split TARGET (window or pane) top and bottom."
  (tmuxel--run "split-window" "-v" "-t" target))

(defun tmuxel-action-select-layout (target)
  "Apply a layout to window TARGET."
  (let ((target (tmuxel--window-target-of target))
        (layout (completing-read "Layout: " tmuxel-layouts nil t)))
    (tmuxel--run "select-layout" "-t" target layout)))

(defun tmuxel-action-zoom (target)
  "Toggle zoom of TARGET (a pane, or a window's active pane)."
  (tmuxel--run "resize-pane" "-Z" "-t" target))

(defun tmuxel--toggle-window-option (target option)
  "Toggle boolean window OPTION of TARGET and report the result."
  (let ((target (tmuxel--window-target-of target)))
    (tmuxel--call "set-option" "-w" "-t" target option)
    (message "%s: %s %s" (tmuxel--label target) option
             (string-trim (tmuxel--call "show-options" "-w" "-v" "-t" target option)))))

(defun tmuxel-action-toggle-synchronize (target)
  "Toggle synchronize-panes for window TARGET."
  (tmuxel--toggle-window-option target "synchronize-panes"))

(defun tmuxel-action-toggle-monitor-activity (target)
  "Toggle monitor-activity for window TARGET."
  (tmuxel--toggle-window-option target "monitor-activity"))

(defun tmuxel-action-respawn (target)
  "Kill and restart the command of TARGET (window or pane)."
  (when (tmuxel--confirm "Respawn %s? " (tmuxel--label target))
    (tmuxel--run (if (eq (tmuxel-target-kind target) 'pane) "respawn-pane" "respawn-window")
                 "-k" "-t" target)))

;;;; Panes (most also take a window: its active pane)

(defun tmuxel-action-send-line (target)
  "Read a line of text and send it, then Enter, to TARGET."
  (let ((line (read-string (format "Send to %s: " (tmuxel--label target)))))
    (tmuxel--call "send-keys" "-t" target "-l" line)
    (tmuxel--call "send-keys" "-t" target "Enter")))

(defun tmuxel-action-send-keys (target)
  "Send tmux key names to TARGET, such as \"Up Enter\"."
  (let ((keys (split-string-and-unquote
               (read-string (format "Keys for %s: " (tmuxel--label target))))))
    (apply #'tmuxel--call "send-keys" "-t" target keys)))

(defun tmuxel-action-capture (target)
  "Show TARGET's scrollback in a searchable capture buffer.
See `tmuxel-capture-mode'."
  (tmuxel-capture-show target))

(defun tmuxel-action-kill-pane (target)
  "Kill pane TARGET."
  (when (tmuxel--confirm "Kill %s? " (tmuxel--label target))
    (tmuxel--run "kill-pane" "-t" target)))

(defun tmuxel-action-break-pane (target)
  "Break pane TARGET out into its own window."
  (tmuxel--run "break-pane" "-d" "-s" target))

(defun tmuxel-action-join-pane (target)
  "Move pane TARGET into another window."
  (let ((dest (tmuxel-read-target "Join pane into window: " '(window))))
    (tmuxel--run "join-pane" "-d" "-s" target "-t" dest)))

(defun tmuxel-action-swap-pane (target)
  "Swap pane TARGET with another pane."
  (let ((other (tmuxel-read-target "Swap with pane: " '(pane))))
    (tmuxel--run "swap-pane" "-d" "-s" target "-t" other)))

(defun tmuxel-action-note (target)
  "Put a note of one line on TARGET, a pane or a window's active pane.
An empty one takes the note away."
  (let* ((id (string-trim (tmuxel--call "display-message" "-p" "-t" target "#{pane_id}")))
         (pane (tmuxel--record id))
         (note (read-string
                (format "Note on %s (empty for none): "
                        (or (tmuxel-pane-agent-session pane) (tmuxel-pane-spawned-name pane)
                            (tmuxel--label id)))
                (tmuxel-pane-agent-note pane)))
         (note (string-trim (replace-regexp-in-string "[[:cntrl:][:space:]]+" " " note))))
    (if (string-empty-p note)
        (tmuxel--run "set-option" "-pu" "-t" id tmuxel-agent-note-option)
      (tmuxel--run "set-option" "-p" "-t" id "--" tmuxel-agent-note-option
                   ;; tmux takes a last `;' for the end of the command.
                   (replace-regexp-in-string ";\\'" "\\\\;" note)))))

(defun tmuxel-action-title-pane (target)
  "Set the title of pane TARGET."
  (tmuxel--run "select-pane" "-t" target "-T"
               (read-string (format "Title for %s: " (tmuxel--label target)))))

(defun tmuxel-action-mark-pane (target)
  "Toggle tmux's marked pane on TARGET (used by join/swap with no -s)."
  (tmuxel--run "select-pane" "-m" "-t" target))

;;;; Registry

(defcustom tmuxel-actions
  '((common  "RET" tmuxel-action-open                  "open in Emacs")
    (common  "o"   tmuxel-action-open-other-window     "open in other window")
    (common  "w"   tmuxel-action-copy                  "copy target")
    (common  "i"   tmuxel-action-info                  "info and options")
    (common  "N"   tmuxel-action-new-session           "new session")
    (common  "c"   tmuxel-action-new-window            "new window")
    (session "r"   tmuxel-action-rename-session        "rename session")
    (session "k"   tmuxel-action-kill-session          "kill session")
    (session "d"   tmuxel-action-detach-session        "detach clients")
    (session "#"   tmuxel-action-renumber-windows      "renumber windows")
    (window  "r"   tmuxel-action-rename-window         "rename window")
    (window  "k"   tmuxel-action-kill-window           "kill window")
    (window  "K"   tmuxel-action-kill-other-windows    "kill other windows")
    (window  "m"   tmuxel-action-move-window           "move to session")
    (window  "l"   tmuxel-action-link-window           "link into session")
    (window  "u"   tmuxel-action-unlink-window         "unlink")
    (window  "s"   tmuxel-action-swap-window           "swap with window")
    (window  "<"   tmuxel-action-move-left             "move left")
    (window  ">"   tmuxel-action-move-right            "move right")
    (window  "L"   tmuxel-action-select-layout         "select layout")
    (window  "y"   tmuxel-action-toggle-synchronize    "toggle synchronize-panes")
    (window  "a"   tmuxel-action-toggle-monitor-activity "toggle monitor-activity")
    (window  "#"   tmuxel-action-renumber-windows      "renumber windows")
    (window  "|"   tmuxel-action-split-horizontally    "split side by side")
    (window  "-"   tmuxel-action-split-vertically      "split top/bottom")
    (window  "z"   tmuxel-action-zoom                  "zoom active pane")
    (window  "n"   tmuxel-action-note                  "note")
    (window  "x"   tmuxel-action-send-line             "send text")
    (window  "X"   tmuxel-action-send-keys             "send keys")
    (window  "C"   tmuxel-action-capture               "capture scrollback")
    (window  "R"   tmuxel-action-respawn               "respawn")
    (pane    "k"   tmuxel-action-kill-pane             "kill pane")
    (pane    "b"   tmuxel-action-break-pane            "break into window")
    (pane    "j"   tmuxel-action-join-pane             "join into window")
    (pane    "s"   tmuxel-action-swap-pane             "swap with pane")
    (pane    "T"   tmuxel-action-title-pane            "set title")
    (pane    "M"   tmuxel-action-mark-pane             "toggle mark")
    (pane    "|"   tmuxel-action-split-horizontally    "split side by side")
    (pane    "-"   tmuxel-action-split-vertically      "split top/bottom")
    (pane    "z"   tmuxel-action-zoom                  "zoom")
    (pane    "n"   tmuxel-action-note                  "note")
    (pane    "x"   tmuxel-action-send-line             "send text")
    (pane    "X"   tmuxel-action-send-keys             "send keys")
    (pane    "C"   tmuxel-action-capture               "capture scrollback")
    (pane    "R"   tmuxel-action-respawn               "respawn"))
  "Actions on tmux candidates: (KIND KEY FUNCTION DESCRIPTION).
KIND is `session', `window', `pane' or `common'.  KEY is a `kbd' string.
FUNCTION takes one canonical target.  The Embark keymaps and the
`tmuxel-act' menu are built from this list; after changing it, toggle
`tmuxel-mode' to rebuild the keymaps."
  :group 'tmuxel
  :type '(repeat (list (choice (const common) (const session) (const window)
                               (const pane))
                       string function string)))

(defun tmuxel-actions-for (kind)
  "Return the registry rows for KIND, in registry order of their keys.
A row of KIND shadows a `common' row bound to the same key."
  (let (keys)
    (dolist (row tmuxel-actions)
      (when (memq (car row) (list kind 'common))
        (cl-pushnew (nth 1 row) keys :test #'equal)))
    (mapcar (lambda (key)
              (cl-flet ((row-of (k) (seq-find (lambda (r) (and (eq (car r) k)
                                                               (equal (nth 1 r) key)))
                                              tmuxel-actions)))
                (or (row-of kind) (row-of 'common))))
            (nreverse keys))))

(defun tmuxel-act (target)
  "Choose and run an action on canonical TARGET, without Embark."
  (interactive (list (tmuxel-read-target "Act on: " '(session window))))
  (let* ((rows (tmuxel-actions-for (tmuxel-target-kind target)))
         (choices (mapcar (lambda (row)
                            (cons (format "%-4s %s" (nth 1 row) (nth 3 row)) row))
                          rows))
         (choice (completing-read
                  (format "Action on %s: " (tmuxel--label target))
                  (lambda (s p a)
                    (if (eq a 'metadata)
                        '(metadata (display-sort-function . identity))
                      (complete-with-action a choices s p)))
                  nil t)))
    (funcall (nth 2 (cdr (assoc choice choices))) target)))

;;;; Commands

(defun tmuxel--command-target (kind prompt)
  "Return the target a command acts on, of KIND, prompting with PROMPT.
In a tmuxel buffer and without a prefix argument, act on that buffer's
own window (or its session); otherwise read one."
  (if (and tmuxel--home (not current-prefix-arg))
      (pcase kind
        ('session (car tmuxel--home))
        (_ (concat (car tmuxel--home) ":" (cdr tmuxel--home))))
    (tmuxel-read-target prompt (list kind))))

(defmacro tmuxel-define-command (name kind action prompt)
  "Define command NAME running ACTION on a KIND target read with PROMPT."
  `(defun ,name (target)
     ,(format "Run `%s' on a tmux %s.
In a tmuxel buffer this acts on the buffer's own %s; with a prefix
argument, or elsewhere, TARGET is read with completion."
              action kind kind)
     (interactive (list (tmuxel--command-target ',kind ,prompt)))
     (,action target)))

(tmuxel-define-command tmuxel-rename-window window tmuxel-action-rename-window "Rename window: ")
(tmuxel-define-command tmuxel-kill-window window tmuxel-action-kill-window "Kill window: ")
(tmuxel-define-command tmuxel-move-window window tmuxel-action-move-window "Move window: ")
(tmuxel-define-command tmuxel-swap-window window tmuxel-action-swap-window "Swap window: ")
(tmuxel-define-command tmuxel-move-window-left window tmuxel-action-move-left "Move window left: ")
(tmuxel-define-command tmuxel-move-window-right window tmuxel-action-move-right "Move window right: ")
(tmuxel-define-command tmuxel-new-window window tmuxel-action-new-window "New window after: ")
(tmuxel-define-command tmuxel-capture window tmuxel-action-capture "Capture window: ")
(tmuxel-define-command tmuxel-send-string window tmuxel-action-send-line "Send text to window: ")
;;;###autoload (autoload 'tmuxel-note "tmuxel-actions" nil t)
(tmuxel-define-command tmuxel-note window tmuxel-action-note "Note on window: ")
(tmuxel-define-command tmuxel-rename-session session tmuxel-action-rename-session "Rename session: ")
(tmuxel-define-command tmuxel-kill-session session tmuxel-action-kill-session "Kill session: ")

(defun tmuxel-new-session ()
  "Create a tmux session and open it."
  (interactive)
  (tmuxel-action-new-session))

;;;; A terminal, quickly

(defcustom tmuxel-terminal-session nil
  "Name of the tmux session `tmuxel-terminal' opens its windows in.
It is created when missing.  With nil, the first session there is."
  :type '(choice (const :tag "The first session" nil) string)
  :group 'tmuxel)

;;;###autoload
(defun tmuxel-terminal ()
  "Open a new shell, in a new window at the end of a tmux session.
The session is `tmuxel-terminal-session'.  The shell starts in this
buffer's directory, when that is a local one.  Return the buffer."
  (interactive)
  (let* ((sessions (tmuxel--sort-sessions (tmuxel-snapshot-sessions (tmuxel-snapshot))))
         (session (if tmuxel-terminal-session
                      (seq-find (lambda (s)
                                  (equal (tmuxel-session-name s) tmuxel-terminal-session))
                                sessions)
                    (car sessions)))
         (dir (and (not (file-remote-p default-directory))
                   (file-directory-p default-directory)
                   (list "-c" (expand-file-name default-directory)))))
    (tmuxel-open
     (string-trim
      (apply #'tmuxel--call
             (append (if session
                         ;; After the last one: a session alone as the
                         ;; target means its first free index.
                         (list "new-window" "-a" "-t"
                               (concat (tmuxel-session-id session) ":{end}"))
                       (append '("new-session")
                               (and tmuxel-terminal-session
                                    (list "-s" tmuxel-terminal-session))))
                     '("-d" "-P" "-F" "#{session_id}:#{window_id}")
                     dir))))))

(provide 'tmuxel-actions)

;;; tmuxel-actions.el ends here
