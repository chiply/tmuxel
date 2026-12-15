;;; tmuxel-terminal.el --- Terminal buffers for tmuxel -*- lexical-binding: t; -*-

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

;; One terminal buffer per tmux window.  Each buffer attaches through
;; its own grouped helper session (see DESIGN.org), so every buffer can
;; show a different window of the same session.  The buffer's home
;; window never changes; tmux-side navigation inside the buffer may make
;; it drift, which the lighter reports and `tmuxel-open' undoes.
;;
;; Backends: ghostel (the `ghostel-exec' API, or the `ghostel-shell'
;; path of older releases), vterm, eat, and the built-in term.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'format-spec)
(require 'tmuxel-tmux)

(declare-function ghostel "ghostel" (&optional arg))
(declare-function ghostel-mode "ghostel" ())
(declare-function ghostel-exec "ghostel" (buffer program &optional args identity))
(declare-function vterm-mode "vterm" ())
(declare-function eat-mode "eat" ())
(declare-function eat-exec "eat" (buffer name command startfile switches))
(declare-function tmuxel--monitor-sync "tmuxel-monitor" ())
(defvar ghostel-shell)
(defvar ghostel-shell-integration)
(defvar ghostel-buffer-name)
(defvar ghostel--process)
(defvar ghostel--pid)
(defvar vterm-shell)
(defvar vterm-buffer-name-string)
(defvar ghostel-enable-title-tracking)
(defvar ghostel-buffer-name-function)
(declare-function term-exec "term" (buffer name command startfile switches))
(declare-function term-char-mode "term" ())
(declare-function term-mode "term" ())

(defcustom tmuxel-terminal-backend 'auto
  "Terminal emulator that tmuxel buffers run in.
`auto' picks the first available of ghostel, vterm, eat and term."
  :group 'tmuxel
  :type '(choice (const :tag "First available" auto)
                 (const ghostel) (const vterm) (const eat) (const term)))

(defcustom tmuxel-buffer-name-format "*%ttmux %s:%i %n*"
  "Format of tmuxel buffer names, after `PREFIX w'.
%s session name, %i window index, %n window name, %S session id,
%I window id, %t the title of the window's active pane followed by
\" — \" when it has one (as `PREFIX w' shows it), else nothing.
Buffers follow renames and title changes on the tmux side unless you
rename them yourself."
  :group 'tmuxel
  :type 'string)

(defcustom tmuxel-display-buffer-action '(display-buffer-same-window)
  "The `display-buffer' action used to show tmuxel buffers."
  :group 'tmuxel
  :type 'sexp)

(defcustom tmuxel-settle-time 0.8
  "Most seconds to wait for a new terminal to be drawn before showing it.
A terminal comes up in pieces: empty, then tmux's status bar, then the
program at its old size, then at the new one.  Until its text has
stopped changing for a moment the frame keeps what it showed, so that
all you see is the finished screen.  It usually takes less than this;
a program that never stops drawing takes all of it.  What you type
meanwhile goes to the terminal.  With nil or 0 it is shown at once."
  :group 'tmuxel
  :type '(choice (const :tag "Show at once" nil) number))

(defcustom tmuxel-kill-buffer-on-exit t
  "When non-nil, kill a tmuxel buffer when its tmux client exits."
  :group 'tmuxel
  :type 'boolean)

(defcustom tmuxel-cache-directory (locate-user-emacs-file "tmuxel/")
  "Directory for files tmuxel writes, such as the legacy-ghostel wrapper."
  :group 'tmuxel
  :type 'directory)

(defface tmuxel-drift
  '((t :inherit mode-line-emphasis))
  "Face of the lighter while a buffer shows a window other than its own."
  :group 'tmuxel)

;;;; Buffer state

(defvar-local tmuxel--home nil
  "Home of this buffer: (SESSION-ID . WINDOW-ID).")
(put 'tmuxel--home 'permanent-local t)

(defvar-local tmuxel--helper nil
  "Name of the helper session this buffer's client attaches to.")
(put 'tmuxel--helper 'permanent-local t)

(defvar-local tmuxel--client nil
  "Name of the tmux client of this buffer, once identified.")
(put 'tmuxel--client 'permanent-local t)

(defvar-local tmuxel--managed-name nil
  "The name tmuxel last gave this buffer; a mismatch means a manual rename.")
(put 'tmuxel--managed-name 'permanent-local t)

(defvar-local tmuxel--drift nil
  "Description of the window shown instead of the home window, or nil.")
(put 'tmuxel--drift 'permanent-local t)

(defun tmuxel-buffers ()
  "Return the live tmuxel buffers."
  (seq-filter (lambda (b) (buffer-local-value 'tmuxel--home b)) (buffer-list)))

(defun tmuxel-buffer-for (session-id window-id)
  "Return the live tmuxel buffer whose home is SESSION-ID:WINDOW-ID."
  (seq-find (lambda (b) (equal (buffer-local-value 'tmuxel--home b)
                               (cons session-id window-id)))
            (tmuxel-buffers)))

(defun tmuxel-buffer-drift (&optional buffer)
  "Return the window BUFFER is on instead of its home window, or nil."
  (buffer-local-value 'tmuxel--drift (or buffer (current-buffer))))

(defun tmuxel--buffer-process (buffer)
  "Return the terminal process of BUFFER."
  (or (and (local-variable-p 'ghostel--process buffer)
           (buffer-local-value 'ghostel--process buffer))
      (get-buffer-process buffer)))

(defun tmuxel--buffer-pid (buffer)
  "Return the OS pid of BUFFER's tmux client, or nil.
ghostel's native PTY (0.67 and later) hands back an event pipe, which
has no pid or tty; ghostel records the child's pid in `ghostel--pid'."
  (or (and (local-variable-p 'ghostel--pid buffer)
           (buffer-local-value 'ghostel--pid buffer))
      (let ((proc (tmuxel--buffer-process buffer)))
        (and (processp proc) (process-id proc)))))

(defun tmuxel--buffer-live-p (buffer)
  "Return non-nil when BUFFER's terminal process is alive."
  (let ((proc (tmuxel--buffer-process buffer)))
    (and (processp proc) (process-live-p proc))))

(defun tmuxel--buffer-client (buffer snap)
  "Return the tmux client of BUFFER in SNAP, remembering its name."
  (with-current-buffer buffer
    (let* ((proc (tmuxel--buffer-process buffer))
           (tty (and (processp proc) (ignore-errors (process-tty-name proc))))
           (pid (tmuxel--buffer-pid buffer))
           (clients (tmuxel-snapshot-clients snap))
           (client
            (or (and tmuxel--client (tmuxel-snapshot-client snap tmuxel--client))
                (and tty (tmuxel-snapshot-client snap tty))
                (and pid (seq-find (lambda (c) (equal (tmuxel-client-pid c) pid))
                                   clients))
                ;; Last resort: the one non-control client on our helper.
                (let ((mine (seq-filter
                             (lambda (c)
                               (and (equal (tmuxel-client-session-name c)
                                           tmuxel--helper)
                                    (not (string-match-p
                                          "control-mode"
                                          (or (tmuxel-client-flags c) "")))))
                             clients)))
                  (and (= (length mine) 1) (car mine))))))
      (when client (setq tmuxel--client (tmuxel-client-name client)))
      client)))

;;;; Naming

(defcustom tmuxel-buffer-name-title-width 40
  "Longest pane title, in columns, that `%t' puts in a buffer name."
  :group 'tmuxel
  :type 'natnum)

(defun tmuxel--buffer-name-title (window)
  "Return the `%t' part of WINDOW's buffer name: \"TITLE — \" or \"\"."
  (let ((title (tmuxel--title (tmuxel-window-title window)
                              (tmuxel-window-host window))))
    (if (string-empty-p title)
        ""
      (concat (truncate-string-to-width
               (string-trim title) tmuxel-buffer-name-title-width nil nil "…")
              " — "))))

(defun tmuxel--buffer-name (window)
  "Return the buffer name for WINDOW record."
  (format-spec tmuxel-buffer-name-format
               `((?s . ,(tmuxel-window-session-name window))
                 (?i . ,(tmuxel-window-index window))
                 (?n . ,(tmuxel-window-name window))
                 (?S . ,(tmuxel-window-session-id window))
                 (?I . ,(tmuxel-window-id window))
                 (?t . ,(tmuxel--buffer-name-title window)))))

(defun tmuxel--rename (buffer window)
  "Rename BUFFER after WINDOW unless the user renamed it by hand."
  (with-current-buffer buffer
    (when (or (null tmuxel--managed-name)
              (equal (buffer-name) tmuxel--managed-name))
      (let ((name (tmuxel--buffer-name window)))
        (unless (equal (buffer-name) name)
          (rename-buffer name t))
        (setq tmuxel--managed-name (buffer-name))))))

(defvar-local tmuxel--agent nil
  "Most urgent agent state on this buffer's home window, or nil.
See `tmuxel-agent-option'.")
(put 'tmuxel--agent 'permanent-local t)

(defun tmuxel--describe-window (window)
  "Return \"session:index name\" for WINDOW record."
  (format "%s:%s %s" (tmuxel-window-session-name window)
          (tmuxel-window-index window) (tmuxel-window-name window)))

;;;; Minor mode and lighter

(declare-function tmuxel-agent-propertize "tmuxel-agent" (state))

(defun tmuxel--lighter ()
  "Return the mode-line lighter of a tmuxel buffer."
  (concat
   (if tmuxel--drift
       (concat " tmux→" (propertize tmuxel--drift 'face 'tmuxel-drift))
     " tmux")
   (when (and tmuxel--agent (fboundp 'tmuxel-agent-propertize))
     (concat " " (tmuxel-agent-propertize tmuxel--agent)))))

(define-minor-mode tmuxel-buffer-mode
  "Minor mode of terminal buffers attached to a tmux window by tmuxel."
  :lighter (:eval (tmuxel--lighter)))

;;;; Backends

(defun tmuxel--backend ()
  "Return the terminal backend to use."
  (if (not (eq tmuxel-terminal-backend 'auto))
      tmuxel-terminal-backend
    (cond ((locate-library "ghostel") 'ghostel)
          ((locate-library "vterm") 'vterm)
          ((locate-library "eat") 'eat)
          (t 'term))))

(defun tmuxel--environment ()
  "Return `process-environment' for a nested tmux client.
TMUX is unset so that tmux agrees to attach when Emacs itself runs
inside tmux."
  (append '("TMUX" "TMUX_PANE") process-environment))

(defconst tmuxel--wrapper-script
  "#!/bin/sh
# Written by tmuxel.  ghostel releases without `ghostel-exec' can only
# exec one program without arguments; this runs the command line tmuxel
# put in TMUXEL_EXEC instead.
unset TMUX TMUX_PANE
eval \"exec $TMUXEL_EXEC\"
"
  "Wrapper executed by the legacy ghostel backend.")

(defun tmuxel--wrapper ()
  "Return the path of the legacy-ghostel wrapper, writing it if needed."
  (let ((file (expand-file-name "tmuxel-attach.sh" tmuxel-cache-directory)))
    (unless (and (file-exists-p file)
                 (equal (with-temp-buffer
                          (insert-file-contents file)
                          (buffer-string))
                        tmuxel--wrapper-script))
      (make-directory tmuxel-cache-directory t)
      (with-temp-file file (insert tmuxel--wrapper-script))
      (set-file-modes file #o700))
    file))

(defun tmuxel--spawn (buffer argv identity)
  "Run ARGV as a terminal in BUFFER, which is already displayed.
IDENTITY is handed to ghostel's buffer identity.  Return the process."
  (let ((process-environment (tmuxel--environment))
        (program (car argv))
        (args (cdr argv)))
    (pcase (tmuxel--backend)
      ('ghostel
       (require 'ghostel)
       (if (fboundp 'ghostel-exec)
           (progn
             (with-current-buffer buffer
               (unless (derived-mode-p 'ghostel-mode) (ghostel-mode))
               (setq-local ghostel-buffer-name-function nil))
             (ghostel-exec buffer program args identity))
         ;; Older ghostel: run the wrapper as the "shell".
         (let ((ghostel-shell (tmuxel--wrapper))
               (ghostel-shell-integration nil)
               (ghostel-buffer-name (buffer-name buffer))
               (process-environment
                (cons (concat "TMUXEL_EXEC="
                              (mapconcat #'shell-quote-argument argv " "))
                      process-environment))
               (display-buffer-overriding-action
                '(display-buffer-same-window)))
           (with-current-buffer buffer
             (with-selected-window (or (get-buffer-window buffer) (selected-window))
               (ghostel)))
           (with-current-buffer buffer
             (setq-local ghostel-enable-title-tracking nil)
             ghostel--process))))
      ('vterm
       (require 'vterm)
       (with-current-buffer buffer
         (let ((vterm-shell (mapconcat #'shell-quote-argument argv " ")))
           (vterm-mode))
         (setq-local vterm-buffer-name-string nil)
         (get-buffer-process buffer)))
      ('eat
       (require 'eat)
       (with-current-buffer buffer
         (eat-mode)
         (eat-exec buffer (buffer-name buffer) program nil args)
         (get-buffer-process buffer)))
      (_
       (require 'term)
       (with-current-buffer buffer
         (term-mode)
         (term-exec buffer (buffer-name buffer) program nil args)
         (term-char-mode)
         (get-buffer-process buffer))))))

;;;; Helper sessions

(defun tmuxel--helper-exists-p (helper snap)
  "Return non-nil when session HELPER exists in SNAP."
  (seq-find (lambda (s) (equal (tmuxel-session-name s) helper))
            (tmuxel-snapshot-helpers snap)))

(defun tmuxel--ensure-helper (session-id window-id snap)
  "Make the helper for SESSION-ID:WINDOW-ID exist and show WINDOW-ID.
SNAP is the current snapshot.  Return the helper's name."
  (let* ((helper (tmuxel-helper-name session-id window-id))
         (select (list "select-window" "-t"
                       (concat (tmuxel-exact helper) ":" window-id))))
    (if (tmuxel--helper-exists-p helper snap)
        (tmuxel--call-chain select)
      (tmuxel--call-chain (list "new-session" "-d" "-t" session-id "-s" helper)
                          select))
    helper))

(defun tmuxel--attach-argv (helper)
  "Return the argv of a client that attaches to HELPER."
  (append (list tmuxel-tmux-program) tmuxel-tmux-args
          (list "attach-session" "-t" (tmuxel-exact helper))))

(defun tmuxel--collect-garbage (snap)
  "Kill helpers in SNAP with no client attached and no buffer here owning them.
A helper outlives its buffer only when Emacs dies without running
`kill-buffer-hook'.  tmux's `destroy-unattached' cannot cover that
case: set before a client attaches it destroys the session at once,
and tmux runs nothing chained after `attach-session'."
  (let ((mine (mapcar (lambda (b) (buffer-local-value 'tmuxel--helper b))
                      (tmuxel-buffers))))
    (dolist (h (tmuxel-snapshot-helpers snap))
      (unless (or (> (or (tmuxel-session-attached h) 0) 0)
                  (member (tmuxel-session-name h) mine))
        (ignore-errors
          (tmuxel--call "kill-session" "-t" (tmuxel-session-id h)))))))

(defun tmuxel--kill-helper ()
  "Kill the current buffer's helper session; for `kill-buffer-hook'."
  ;; Synchronous on purpose: fired asynchronously, the kill can land
  ;; after the same window is reopened and take the new helper with it.
  (when tmuxel--helper
    (ignore-errors (tmuxel--call "kill-session" "-t" (tmuxel-exact tmuxel--helper))))
  (run-at-time 0 nil #'tmuxel--sync-monitor))

(defun tmuxel--sentinel (proc _event)
  "Kill PROC's buffer after its tmux client exits."
  (let ((buf (process-buffer proc)))
    (when (and tmuxel-kill-buffer-on-exit
               (not (process-live-p proc))
               (buffer-live-p buf))
      (let ((kill-buffer-query-functions nil))
        (kill-buffer buf)))))

(defun tmuxel--sync-monitor ()
  "Start or stop the monitor to match the set of live buffers."
  (when (fboundp 'tmuxel--monitor-sync)
    (tmuxel--monitor-sync)))

;;;; Opening

(defconst tmuxel--settle-quiet 0.18
  "Seconds without a change after which a new terminal counts as drawn.
Programs wait a little before they redraw at a new size.")

(defun tmuxel--screen (buffer)
  "Return a digest of the text of terminal BUFFER, or nil.
Nil means that nothing is drawn yet."
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-min))
      (skip-chars-forward " \t\n")
      (and (not (eobp)) (buffer-hash)))))

(defun tmuxel-settle (buffer)
  "Wait until the terminal in BUFFER is drawn, showing nothing until then.
For at most `tmuxel-settle-time'.  Call it after arranging windows
around a new terminal, with `tmuxel-settle-time' bound to nil while you
open it, to have the whole arrangement appear at once."
  (when-let* ((limit tmuxel-settle-time)
              ((> limit 0))
              ((not noninteractive))
              (window (get-buffer-window buffer t)))
    (let* ((inhibit-redisplay t)
           (start (float-time))
           (changed start)
           (screen nil)
           ;; What Emacs would do as it draws the window: modes that go by
           ;; the window settle its look, the terminal gets its final size.
           (fit (lambda ()
                  (with-demoted-errors "tmuxel: window hook: %S"
                    (with-selected-window window
                      (run-hooks 'window-configuration-change-hook))))))
      (funcall fit)
      (while (and (buffer-live-p buffer)
                  (tmuxel--buffer-live-p buffer)
                  (let ((now (float-time))
                        (new (tmuxel--screen buffer)))
                    ;; Once more when it starts to draw: a backend may
                    ;; start its program with the size it had at first.
                    (when (and new (null screen) (window-live-p window))
                      (funcall fit))
                    (unless (equal new screen)
                      (setq screen new changed now))
                    (and (< (- now start) limit)
                         (or (null screen)
                             (< (- now changed) tmuxel--settle-quiet)))))
        (accept-process-output nil 0.01)))))

(defun tmuxel--create (window snap action)
  "Create the buffer for WINDOW record, displayed with ACTION.
SNAP is the current snapshot."
  (let* ((sid (tmuxel-window-session-id window))
         (wid (tmuxel-window-id window))
         (helper (tmuxel--ensure-helper sid wid snap))
         (buffer (generate-new-buffer (tmuxel--buffer-name window))))
    (condition-case err
        (progn
          (pop-to-buffer buffer action)
          (let ((proc (tmuxel--spawn
                       buffer (tmuxel--attach-argv helper)
                       `((kind . tmuxel) (session . ,sid) (window . ,wid)))))
            (with-current-buffer buffer
              (setq tmuxel--home (cons sid wid)
                    tmuxel--helper helper
                    tmuxel--client nil
                    tmuxel--drift nil
                    tmuxel--managed-name nil)
              (tmuxel--rename buffer window)
              (tmuxel-buffer-mode 1)
              (add-hook 'kill-buffer-hook #'tmuxel--kill-helper nil t))
            (when (processp proc)
              (add-function :after (process-sentinel proc) #'tmuxel--sentinel)))
          (tmuxel--sync-monitor)
          (tmuxel-settle buffer)
          buffer)
      ((error quit)
       (when (buffer-live-p buffer)
         (let ((kill-buffer-query-functions nil)) (kill-buffer buffer)))
       (ignore-errors (tmuxel--call "kill-session" "-t" (tmuxel-exact helper)))
       (signal (car err) (cdr err))))))

(defun tmuxel--restore (buffer snap)
  "Point BUFFER's client back at its home window.  SNAP is current."
  (with-current-buffer buffer
    (let* ((sid (car tmuxel--home))
           (wid (cdr tmuxel--home))
           (helper (tmuxel--ensure-helper sid wid snap))
           (client (tmuxel--buffer-client buffer snap)))
      (setq tmuxel--helper helper)
      (when (and client
                 (not (equal (tmuxel-client-session-name client) helper)))
        (tmuxel--call "switch-client" "-c" (tmuxel-client-name client)
                      "-t" (tmuxel-exact helper)))
      (setq tmuxel--drift nil)
      (force-mode-line-update))))

(defun tmuxel--window-of (target snap)
  "Return the window record and pane id TARGET resolves to in SNAP.
The value is (WINDOW . PANE-ID); PANE-ID is nil unless TARGET is a pane."
  (pcase (tmuxel-target-kind target)
    ('session (cons (tmuxel-snapshot-active-window snap target) nil))
    ('window (cons (tmuxel-resolve target snap) nil))
    ('pane (let ((pane (tmuxel-resolve target snap)))
             (and pane
                  (cons (tmuxel-snapshot-window
                         snap (tmuxel-pane-session-id pane)
                         (tmuxel-pane-window-id pane))
                        (tmuxel-pane-id pane)))))))

(defun tmuxel-open (target &optional action)
  "Show the buffer of canonical TARGET, creating it when needed.
TARGET is a session (its current window), a window, or a pane (its
window, with the pane made active).  An existing buffer that drifted
is pointed back at its window.  ACTION overrides
`tmuxel-display-buffer-action'.  Return the buffer."
  (let* ((action (or action tmuxel-display-buffer-action))
         (snap (tmuxel-snapshot))
         (_ (tmuxel--collect-garbage snap))
         (found (tmuxel--window-of target snap))
         (window (car found))
         (pane (cdr found)))
    (unless window
      (user-error "No tmux window for %s" target))
    (let* ((sid (tmuxel-window-session-id window))
           (wid (tmuxel-window-id window))
           (buffer (tmuxel-buffer-for sid wid)))
      (when (and buffer (not (tmuxel--buffer-live-p buffer)))
        (let ((kill-buffer-query-functions nil)) (kill-buffer buffer))
        (setq buffer nil snap (tmuxel-snapshot)))
      (if buffer
          (progn (tmuxel--restore buffer snap)
                 (tmuxel--rename buffer window)
                 (pop-to-buffer buffer action))
        (setq buffer (tmuxel--create window snap action)))
      (when pane (tmuxel--call "select-pane" "-t" pane))
      buffer)))

(provide 'tmuxel-terminal)

;;; tmuxel-terminal.el ends here
