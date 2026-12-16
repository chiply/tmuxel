;;; tmuxel-agent.el --- Coding-agent state on tmux panes -*- lexical-binding: t; -*-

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

;; Agent multiplexers such as herdr show every coding agent as working,
;; blocked or done at a glance.  They hear it through an escape
;; sequence, which tmux would swallow; here a hook of the agent sets a
;; pane user option instead (`tmuxel-agent-option'):
;;
;;   tmux set -p -t "$TMUX_PANE" @agent_state blocked
;;
;; tmuxel reads it with everything else it lists, hears changes
;; through the monitor's subscription, and shows the most urgent state
;; of a window in its annotation and in its buffer's lighter.  `done'
;; means finished while you were elsewhere: selecting the window's
;; buffer turns it into `idle'.  `tmuxel-agent-next' jumps to the agent
;; that wants you most.
;;
;; For Claude Code, wire a hook script that maps SessionStart to idle,
;; UserPromptSubmit and PostToolUse to working, permission Notifications
;; to blocked and Stop to done.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'tmuxel-tmux)
(require 'tmuxel-terminal)

(defvar tmuxel-reconcile-functions)

;;;; States

(defconst tmuxel-agent-states '("blocked" "done" "working" "idle")
  "Agent states, the one that wants you most first.")

;; Signal colours, borrowed from the theme: `error', `success' and
;; `warning' are the faces every theme gives its own red, green and
;; amber, so the states read as red, green and yellow on a plain light
;; or dark frame and in the theme's own hues anywhere else.
(defface tmuxel-agent-blocked '((t :inherit error :weight bold))
  "Face of an agent waiting for your answer."
  :group 'tmuxel)

(defface tmuxel-agent-done '((t :inherit success :weight bold))
  "Face of an agent that finished while you were elsewhere."
  :group 'tmuxel)

(defface tmuxel-agent-working '((t :inherit warning :weight normal))
  "Face of an agent at work."
  :group 'tmuxel)

(defface tmuxel-agent-idle '((t :inherit shadow))
  "Face of an agent whose result you have seen."
  :group 'tmuxel)

(defun tmuxel-agent--rank (state)
  "Return the urgency rank of STATE, 0 most urgent; unknown states last."
  (or (seq-position tmuxel-agent-states state) (length tmuxel-agent-states)))

(defun tmuxel-agent-most-urgent (states)
  "Return the most urgent of STATES, or nil when there are none."
  (car (seq-sort-by #'tmuxel-agent--rank #'< states)))

(defun tmuxel-agent-window-state (window)
  "Return the most urgent agent state on WINDOW's panes, or nil."
  (tmuxel-agent-most-urgent (tmuxel-window-agents window)))

(defun tmuxel-agent-word (state)
  "Return STATE as a (TEXT . FACE) state word, or nil."
  (when state
    (cons state (let ((face (intern-soft (concat "tmuxel-agent-" state))))
                  (if (facep face) face 'tmuxel-agent-working)))))

(defun tmuxel-agent-propertize (state)
  "Return STATE in its face, or nil."
  (when-let* ((word (tmuxel-agent-word state)))
    (propertize (car word) 'face (cdr word))))

;;;; Seen

(defun tmuxel-agent--window-panes (snap session-id window-id)
  "Return the pane records of SESSION-ID:WINDOW-ID in SNAP."
  (tmuxel-snapshot-window-panes snap session-id window-id))

(defun tmuxel-agent-mark-seen (session-id window-id &optional snap)
  "Turn `done' into `idle' on the panes of SESSION-ID:WINDOW-ID.
SNAP defaults to a fresh snapshot.  Return non-nil when any changed."
  (let* ((snap (or snap (tmuxel-snapshot)))
         (done (seq-filter (lambda (p) (equal (tmuxel-pane-agent p) "done"))
                           (tmuxel-agent--window-panes snap session-id window-id))))
    (when done
      (apply #'tmuxel--call-chain
             (mapcar (lambda (p)
                       (list "set-option" "-p" "-t" (tmuxel-pane-id p)
                             tmuxel-agent-option "idle"))
                     done))
      t)))

(defun tmuxel-agent--looking-at-p (buffer)
  "Return non-nil when BUFFER is in the selected window of a focused frame."
  (and (eq buffer (window-buffer (selected-window)))
       (frame-focus-state)))

(defun tmuxel-agent--see (buffer &optional snap)
  "Mark BUFFER's home window seen when its agent is `done'.
SNAP defaults to a fresh snapshot."
  (with-current-buffer buffer
    (when (and tmuxel--home (equal tmuxel--agent "done"))
      (ignore-errors
        (when (tmuxel-agent-mark-seen (car tmuxel--home) (cdr tmuxel--home) snap)
          (setq tmuxel--agent "idle")
          (force-mode-line-update))))))

(defun tmuxel-agent--on-selection (&rest _)
  "Mark the newly selected tmuxel buffer's agent seen."
  (let ((buffer (window-buffer (selected-window))))
    (when (buffer-local-value 'tmuxel--home buffer)
      (tmuxel-agent--see buffer))))

;;;; Reconcile

(defvar tmuxel-agent-counts nil
  "Alist of (STATE . COUNT) over every window, as of the last reconcile.")

(defvar tmuxel-agent-change-functions nil
  "Functions called with no arguments when `tmuxel-agent-counts' changes.")

(defun tmuxel-agent--real-windows (snap)
  "Return SNAP's windows outside tmuxel's helper sessions."
  (seq-remove (lambda (w) (tmuxel-helper-name-p (tmuxel-window-session-name w)))
              (tmuxel-snapshot-windows snap)))

(defun tmuxel-agent--count (snap)
  "Return (STATE . COUNT) of agent panes in SNAP, in urgency order.
A window linked into several sessions counts once."
  (let ((seen (make-hash-table :test #'equal)) states)
    (dolist (w (tmuxel-agent--real-windows snap))
      (unless (gethash (tmuxel-window-id w) seen)
        (puthash (tmuxel-window-id w) t seen)
        (setq states (append (tmuxel-window-agents w) states))))
    (delq nil (mapcar (lambda (s) (let ((n (seq-count (apply-partially #'equal s) states)))
                                    (and (> n 0) (cons s n))))
                      tmuxel-agent-states))))

(defun tmuxel-agent--on-reconcile (snap)
  "Bring buffer agent states and `tmuxel-agent-counts' in line with SNAP."
  (dolist (buffer (tmuxel-buffers))
    (with-current-buffer buffer
      (let* ((window (and tmuxel--home
                          (tmuxel-snapshot-window snap (car tmuxel--home)
                                                  (cdr tmuxel--home))))
             (state (and window (tmuxel-agent-window-state window))))
        (unless (equal state tmuxel--agent)
          (setq tmuxel--agent state)
          (force-mode-line-update))
        (when (and (equal state "done") (tmuxel-agent--looking-at-p buffer))
          (tmuxel-agent--see buffer snap)))))
  (let ((counts (tmuxel-agent--count snap)))
    (unless (equal counts tmuxel-agent-counts)
      (setq tmuxel-agent-counts counts)
      (run-hooks 'tmuxel-agent-change-functions))))

;;;; Summary and navigation

(defun tmuxel-agent-summary (&optional with-idle separator)
  "Return a summary of agent states, such as \"1 blocked 2 working\".
Idle agents are left out unless WITH-IDLE.  SEPARATOR goes between the
states, a space by default.  Return nil when there is nothing to say.
The counts are as of the last reconcile, which the monitor runs while
any tmuxel buffer is open."
  (let ((words (delq nil (mapcar (lambda (c)
                                   (unless (and (equal (car c) "idle") (not with-idle))
                                     (propertize (format "%d %s" (cdr c) (car c))
                                                 'face (cdr (tmuxel-agent-word (car c))))))
                                 tmuxel-agent-counts))))
    (and words (string-join words (or separator " ")))))

;;;###autoload
(defun tmuxel-agent-next ()
  "Open the window whose agent wants you most: blocked, then done.
Windows already shown in the selected window are skipped, so
repeating the command walks through every agent that needs you."
  (interactive)
  (let* ((snap (tmuxel-snapshot))
         (current (buffer-local-value 'tmuxel--home (window-buffer (selected-window))))
         (candidates
          (seq-sort-by
           (lambda (w) (tmuxel-agent--rank (tmuxel-agent-window-state w)))
           #'<
           (seq-filter
            (lambda (w)
              (and (member (tmuxel-agent-window-state w) '("blocked" "done"))
                   (not (equal (cdr current) (tmuxel-window-id w)))))
            (cl-remove-duplicates (tmuxel-agent--real-windows snap)
                                  :key #'tmuxel-window-id :test #'equal
                                  :from-end t)))))
    (if candidates
        (tmuxel-open (tmuxel-window-target (car candidates)))
      (let ((tmuxel-agent-counts (tmuxel-agent--count snap)))
        (message "No agent needs you%s"
                 (if-let* ((s (tmuxel-agent-summary)))
                     (concat " (" s ")") ""))))))

;;;; Setup

(defun tmuxel-agent--setup ()
  "Follow agent states and mark them seen on selection."
  (add-hook 'tmuxel-reconcile-functions #'tmuxel-agent--on-reconcile)
  (add-hook 'window-selection-change-functions #'tmuxel-agent--on-selection)
  (add-hook 'window-buffer-change-functions #'tmuxel-agent--on-selection))

(defun tmuxel-agent--teardown ()
  "Undo `tmuxel-agent--setup'."
  (remove-hook 'tmuxel-reconcile-functions #'tmuxel-agent--on-reconcile)
  (remove-hook 'window-selection-change-functions #'tmuxel-agent--on-selection)
  (remove-hook 'window-buffer-change-functions #'tmuxel-agent--on-selection))

(provide 'tmuxel-agent)

;;; tmuxel-agent.el ends here
