;;; tmuxel-arrange.el --- Put sessions, windows and panes where you want them -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Charlie Holland

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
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

;; Exact placement, for the sidebar's pick up and drop and for
;; `tmuxel-edit': windows go before or after a given window, in any
;; session; panes join a given window; sessions take a place in the
;; order tmuxel lists them (tmux keeps none, so tmuxel stores it in the
;; global option `tmuxel-session-order-option').
;;
;; Targets are canonical: "$S" for a session, "$S:@W" for a window as
;; linked into a session, "%P" for a pane.  Window ids survive a move,
;; so a window moved into session $T is "$T:@W" afterwards.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'tmuxel-tmux)

(declare-function tmuxel--changed "tmuxel-actions" ())

(defun tmuxel-arrange--window-id (target)
  "Return the window id of window TARGET \"$S:@W\"."
  (cadr (split-string target ":")))

(defun tmuxel-arrange--session-id (target)
  "Return the session id of TARGET, a session or window target."
  (car (split-string target ":")))

(defun tmuxel-arrange-session-windows (session)
  "Return the window ids of SESSION in index order, fresh from tmux."
  (split-string (tmuxel--call "list-windows" "-t" session "-F" "#{window_id}")
                "\n" t))

(defun tmuxel-arrange-window-panes (window)
  "Return the pane ids of WINDOW (a window target) in index order."
  (split-string (tmuxel--call "list-panes" "-t" window "-F" "#{pane_id}")
                "\n" t))

;;;; Windows

(defun tmuxel-arrange-place-windows (windows anchor &optional before)
  "Move WINDOWS, window targets, next to ANCHOR, keeping their order.
ANCHOR is a window target: they go after it, or with BEFORE before it.
ANCHOR may be a session instead: they go at its end, or with BEFORE
at its start.  Return the windows' new targets."
  (let* ((session (tmuxel-arrange--session-id anchor))
         (ids (mapcar #'tmuxel-arrange--window-id windows))
         (anchor-id (and (string-match-p ":" anchor) (tmuxel-arrange--window-id anchor))))
    (when (member anchor-id ids)
      (user-error "Cannot put a window next to itself"))
    (unless anchor-id
      ;; A session: next to its first or last window that stays put.
      (let ((others (seq-remove (lambda (w) (member w ids))
                                (tmuxel-arrange-session-windows session))))
        (setq anchor-id (if before (car others) (car (last others))))))
    (let ((prev nil) placed)
      (dolist (w windows)
        (let ((id (tmuxel-arrange--window-id w)))
          (apply #'tmuxel--call
                 (append (list "move-window" "-d")
                         (cond (prev (list "-a" "-t" (concat session ":" prev)))
                               (anchor-id (list (if before "-b" "-a")
                                                "-t" (concat session ":" anchor-id)))
                               (t (list "-t" (concat session ":"))))
                         (list "-s" w)))
          (setq prev id)
          (push (concat session ":" id) placed)))
      (when (fboundp 'tmuxel--changed) (tmuxel--changed))
      (nreverse placed))))

(defun tmuxel-arrange-order-windows (session ids)
  "Put the windows IDS of SESSION in that order, first to last.
Windows of SESSION not in IDS keep their places after them."
  (let ((current (tmuxel-arrange-session-windows session)))
    (unless (equal (seq-take current (length ids)) ids)
      (let ((first (car ids)))
        (unless (equal (car current) first)
          (tmuxel--call "move-window" "-d" "-b" "-s" (concat session ":" first)
                        "-t" (concat session ":" (car current))))
        (let ((prev first))
          (dolist (id (cdr ids))
            (unless (equal (cadr (member prev (tmuxel-arrange-session-windows session))) id)
              (tmuxel--call "move-window" "-d" "-a" "-s" (concat session ":" id)
                            "-t" (concat session ":" prev)))
            (setq prev id)))))))

;;;; Panes

(defun tmuxel-arrange-join-panes (panes anchor &optional before)
  "Move PANES into the window of ANCHOR, keeping their order.
ANCHOR is a window target or a pane: they go after it, or with BEFORE
before it (next to a window's active pane)."
  (let ((prev nil))
    (dolist (p panes)
      (when (equal p anchor) (user-error "Cannot put a pane next to itself"))
      (apply #'tmuxel--call
             (append (list "join-pane" "-d")
                     (if prev (list "-t" prev)
                       (append (and before (list "-b")) (list "-t" anchor)))
                     (list "-s" p)))
      (setq prev p)))
  (when (fboundp 'tmuxel--changed) (tmuxel--changed)))

(defun tmuxel-arrange-break-panes (panes session &optional before)
  "Break PANES out into windows of their own in SESSION.
They go at its end, or with BEFORE at its start."
  (let ((windows
         (mapcar (lambda (p)
                   (string-trim
                    (tmuxel--call "break-pane" "-d" "-P" "-F" "#{session_id}:#{window_id}"
                                  "-s" p "-t" (concat session ":"))))
                 panes)))
    (when before (tmuxel-arrange-place-windows windows session t))
    (when (fboundp 'tmuxel--changed) (tmuxel--changed))))

(defun tmuxel-arrange-order-panes (window ids)
  "Put the panes IDS of WINDOW in that order, by swapping them."
  (let ((i 0))
    (dolist (id ids)
      (let ((at (nth i (tmuxel-arrange-window-panes window))))
        (unless (equal at id)
          (tmuxel--call "swap-pane" "-d" "-s" id "-t" at)))
      (setq i (1+ i)))))

;;;; Sessions

(defun tmuxel-arrange-session-ids (snap)
  "Return the session ids of SNAP in the order tmuxel lists them."
  (mapcar #'tmuxel-session-id (tmuxel--sort-sessions (tmuxel-snapshot-sessions snap))))

(defun tmuxel-arrange--check-order ()
  "Signal a `user-error' unless sessions are listed in the order you give."
  (unless (eq tmuxel-sort-order 'index)
    (user-error "Sessions are sorted by %s (`tmuxel-sort-order'), not in your order"
                tmuxel-sort-order)))

(defun tmuxel-arrange-place-sessions (sessions anchor &optional before snap)
  "Put SESSIONS, session ids, after session ANCHOR in the list.
With BEFORE before it; ANCHOR nil means the end, or with BEFORE the
start.  SNAP is the snapshot to take the current order from."
  (tmuxel-arrange--check-order)
  (when (member anchor sessions) (user-error "Cannot put a session next to itself"))
  (let* ((order (seq-remove (lambda (s) (member s sessions))
                            (tmuxel-arrange-session-ids (or snap (tmuxel-snapshot)))))
         (pos (if anchor
                  (+ (or (seq-position order anchor) (length order)) (if before 0 1))
                (if before 0 (length order)))))
    (tmuxel-set-session-order (append (seq-take order pos) sessions (seq-drop order pos)))))

(defun tmuxel-arrange-shift-session (session delta &optional snap)
  "Move SESSION DELTA places in the list (earlier when negative).
SNAP is the snapshot to take the current order from."
  (tmuxel-arrange--check-order)
  (let* ((order (tmuxel-arrange-session-ids (or snap (tmuxel-snapshot))))
         (pos (seq-position order session))
         (to (and pos (+ pos delta))))
    (unless (and to (>= to 0) (< to (length order)))
      (user-error (if (< delta 0) "Already the first session" "Already the last session")))
    (let ((rest (remove session order)))
      (tmuxel-set-session-order (append (seq-take rest to) (list session) (seq-drop rest to))))))

(provide 'tmuxel-arrange)

;;; tmuxel-arrange.el ends here
