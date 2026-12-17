;;; tmuxel.el --- Instant access to tmux sessions and windows -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Charlie Holland

;; Author: Charlie Holland <mister.chiply@gmail.com>
;; Maintainer: Charlie Holland <mister.chiply@gmail.com>
;; URL: https://github.com/chiply/tmuxel
;; x-release-please-start-version
;; Version: 0.1.0
;; x-release-please-end
;; Package-Requires: ((emacs "29.1"))
;; Keywords: terminals, processes, convenience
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

;; tmuxel puts tmux's `PREFIX w' tree in the minibuffer.  Pick a window
;; and it opens in a terminal buffer of its own (ghostel when installed),
;; named the way tmux names it: *tmux 0:2 nvim*.  Pick it again and you
;; are switched to that buffer, pointed back at its window if you had
;; wandered off inside it with tmux keys.
;;
;; It is an ICR application on the VOMPECCC substrate and degrades
;; under any subset of it:
;;
;; - Consult: narrowing (s sessions, w windows, p panes, e open in
;;   Emacs), live preview of each window, input history.
;; - Marginalia: aligned annotation columns; `@'/`&' Orderless
;;   dispatchers match them (command, directory, pane title).
;; - Embark: per-category actions on sessions, windows and panes (rename,
;;   kill, move, swap, link, split, layouts, zoom, send-keys, capture…).
;;   Without Embark, `C-u M-x tmuxel-switch' or `tmuxel-act' offers the
;;   same actions through `completing-read'.
;; - Vertico renders the tree; Prescient sorts by recency when
;;   `tmuxel-sort-order' is `completion'; Corfu and Cape pick up
;;   `tmuxel-capf'.
;;
;; Beyond the tree, tmuxel bridges the two sides:
;;
;; - `tmuxel-send-dwim' and friends send code to a REPL in a pane;
;;   each buffer and project remembers its pane.
;; - `tmuxel-capture' turns a pane's scrollback into a searchable
;;   buffer whose errors `next-error' visits.
;; - `tmuxel-yank', `tmuxel-copy-to-tmux' and `tmuxel-kill-ring-mode'
;;   join tmux's paste buffers and the kill ring.
;; - `tmuxel-project' opens a project's own session.
;; - `tmuxel-list' is a live table of every window.
;; - `tmuxel-consult-source' lists windows in `consult-buffer'.
;; - Coding agents that publish their state on their pane (working,
;;   blocked, done) show it in the tree and their buffer's lighter;
;;   `tmuxel-agent-next' jumps to the one that wants you.
;; - `tmuxel-sidebar' lists sessions and agents in a side window.
;;
;; Quick start:
;;
;;   (tmuxel-mode 1)                  ; register with Marginalia/Embark
;;   (keymap-global-set "C-c w" #'tmuxel-switch)
;;
;; See DESIGN.org for how buffers map onto tmux windows.

;;; Code:

(require 'tmuxel-tmux)
(require 'tmuxel-terminal)
(require 'tmuxel-monitor)
(require 'tmuxel-agent)
(require 'tmuxel-annotate)
(require 'tmuxel-read)
(require 'tmuxel-actions)
(require 'tmuxel-arrange)
(require 'tmuxel-edit)
(require 'tmuxel-embark)
(require 'tmuxel-send)
(require 'tmuxel-capture)
(require 'tmuxel-org)
(require 'tmuxel-paste)
(require 'tmuxel-project)
(require 'tmuxel-list)
(require 'tmuxel-sidebar)
(require 'tmuxel-consult)

(defun tmuxel--check ()
  "Signal a `user-error' when tmux is missing."
  (unless (tmuxel-available-p)
    (user-error "Cannot find tmux (`tmuxel-tmux-program' is %S)"
                tmuxel-tmux-program)))

;;;###autoload
(defun tmuxel-switch (&optional act)
  "Pick a tmux window, like tmux's `PREFIX w', and open it.
The tree is listed in tmux's order, one section per session whose
heading summarizes it.  RET opens the choice in its own
terminal buffer, or switches to that buffer when it is already open.
With prefix argument ACT, choose an action to run on it instead."
  (interactive "P")
  (tmuxel--check)
  (let ((target (tmuxel-candidate-target (tmuxel-read "tmux: "))))
    (if act (tmuxel-act target) (tmuxel-open target))))

;;;###autoload
(defun tmuxel-switch-session (&optional act)
  "Pick a tmux session, like `PREFIX s', and open its current window.
With prefix argument ACT, choose an action to run on it instead."
  (interactive "P")
  (tmuxel--check)
  (let ((target (tmuxel-read-target "tmux session: " '(session))))
    (if act (tmuxel-act target) (tmuxel-open target))))

;;;###autoload
(defun tmuxel-switch-pane (&optional act)
  "Pick a tmux pane from the full tree and open its window there.
With prefix argument ACT, choose an action to run on it instead."
  (interactive "P")
  (tmuxel--check)
  (let ((target (tmuxel-read-target "tmux pane: " '(window pane))))
    (if act (tmuxel-act target) (tmuxel-open target))))

;;;###autoload (autoload 'tmuxel-command-map "tmuxel" nil t 'keymap)
(defvar-keymap tmuxel-command-map
  :doc "Prefix map of tmuxel commands; bind it to a key of your choice."
  :prefix 'tmuxel-command-map
  "w" #'tmuxel-switch
  "s" #'tmuxel-switch-session
  "p" #'tmuxel-switch-pane
  "a" #'tmuxel-act
  "RET" #'tmuxel-terminal
  "c" #'tmuxel-new-window
  "C" #'tmuxel-new-session
  "r" #'tmuxel-rename-window
  "R" #'tmuxel-rename-session
  "k" #'tmuxel-kill-window
  "K" #'tmuxel-kill-session
  "m" #'tmuxel-move-window
  "<" #'tmuxel-move-window-left
  ">" #'tmuxel-move-window-right
  "x" #'tmuxel-send-dwim
  "X" #'tmuxel-send-string
  "t" #'tmuxel-send-set-target
  "y" #'tmuxel-capture
  "o" #'tmuxel-to-org
  "P" #'tmuxel-yank
  "Y" #'tmuxel-copy-to-tmux
  "j" #'tmuxel-project
  "l" #'tmuxel-list
  "n" #'tmuxel-agent-next
  "N" #'tmuxel-note
  "b" #'tmuxel-sidebar
  "g" #'tmuxel-reconcile)

;;;###autoload
(define-minor-mode tmuxel-mode
  "Register tmuxel with Marginalia and Embark.
Each integration is wired once its package loads, so the order in
which packages load does not matter and a missing package is simply
skipped.  Disabling the mode removes the registrations and stops the
monitor."
  :global t
  :group 'tmuxel
  (if tmuxel-mode
      (progn
        (tmuxel--setup-marginalia)
        (tmuxel--setup-embark)
        (tmuxel-agent--setup)
        (tmuxel-list-rebuild-keymap))
    (tmuxel--teardown-marginalia)
    (tmuxel--teardown-embark)
    (tmuxel-agent--teardown)
    (tmuxel--monitor-stop)))

(provide 'tmuxel)

;;; tmuxel.el ends here
