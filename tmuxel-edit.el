;;; tmuxel-edit.el --- Edit the tmux tree as text, the way wdired edits a directory -*- lexical-binding: t; -*-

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

;; `tmuxel-edit' shows every session, window and pane as an indented
;; line of text: sessions at column 0, windows at 2, panes at 4 (a
;; window's panes are listed only when it has more than one).  Each
;; line ends with the item's id, which is how tmuxel knows which line
;; is which, and a comment saying what runs there:
;;
;;   work  $3
;;     editor  @12  # nvim ~/src/app
;;     server  @14  # npm ~/src/app
;;       api  %31  # npm ~/src/app
;;       logs  %32  # tail ~/src/app
;;
;; Edit it like any text, then \\[tmuxel-edit-apply] applies it:
;;
;; - change a name to rename the session or window (a pane's name is
;;   its title);
;; - move lines to reorder sessions, windows and panes, or to move a
;;   window into another session or a pane into another window
;;   (M-<up> and M-<down> move a line with the lines under it);
;; - delete a line to kill it;
;; - add a line with no id to create a session, a window or a pane
;;   (a split of the window above it);
;; - copy a window's line, id and all, under a second session to link
;;   the window into it as well.
;;
;; Nothing happens until you have read the plan, the tmux commands
;; the edit amounts to, and said yes.  \\[tmuxel-edit-abort] throws the
;; edit away.  Sessions keep the order you give only while
;; `tmuxel-sort-order' is `index'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'outline)
(require 'tmuxel-tmux)
(require 'tmuxel-arrange)
(require 'tmuxel-actions)

(declare-function tmuxel-sidebar-refresh "tmuxel-sidebar" ())

(defface tmuxel-edit-id '((t :inherit shadow))
  "Face of the ids and comments in `tmuxel-edit-mode'."
  :group 'tmuxel)

(defface tmuxel-edit-session '((t :weight bold))
  "Face of session names in `tmuxel-edit-mode'."
  :group 'tmuxel)

(defconst tmuxel-edit-header
  ";; Rename: edit names.  Reorder or move:
;; move lines (M-up, M-down take the lines
;; under one along).  Kill: delete a line.
;; Create: add a line with no id.
;; Indent: session 0, window 2, pane 4.
;; C-c C-c: see the plan, apply.
;; C-c C-k: cancel.
"
  "The comment at the top of the edit buffer.")

(cl-defstruct (tmuxel-edit-node (:constructor tmuxel-edit--node))
  "One line of the edit: a session, window or pane.
ID is nil on a line you added.  CHILDREN are a session's windows or
a window's panes.  LISTED, on a window, says whether its panes have
lines of their own (they do when it has more than one); LONE is the
id of the one pane of a window whose panes do not.  LINE is the
comment shown for it, or for a parsed line its number."
  kind id name line children listed lone)

;;;; State

(defvar-local tmuxel-edit--original nil
  "The tree as it was when the edit began, a list of session nodes.")

(defvar-local tmuxel-edit--text nil
  "The `tmuxel-edit--signature' of the tree when the edit began.")

(defvar-local tmuxel-edit--return nil
  "(WINDOW . BUFFER) to show again when the edit ends.")

;;;; From tmux

(defun tmuxel-edit--tree (snap)
  "Return the tree of SNAP as a list of session nodes.
Sessions are in the order tmuxel lists them, windows and panes in
index order."
  (mapcar
   (lambda (s)
     (let ((sid (tmuxel-session-id s)))
       (tmuxel-edit--node
        :kind 'session :id sid :name (tmuxel-session-name s)
        :children
        (mapcar
         (lambda (w)
           (let* ((wid (tmuxel-window-id w))
                  (panes (tmuxel-snapshot-window-panes snap sid wid))
                  (listed (cdr panes)))
             (tmuxel-edit--node
              :kind 'window :id wid :name (tmuxel-window-name w) :listed listed
              :lone (and (not listed) panes (tmuxel-pane-id (car panes)))
              :line (tmuxel-edit--about (car (or (seq-filter #'tmuxel-pane-active panes)
                                                 panes)))
              :children
              (and listed
                   (mapcar (lambda (p)
                             (tmuxel-edit--node :kind 'pane :id (tmuxel-pane-id p)
                                                :name (tmuxel-pane-title p)
                                                :line (tmuxel-edit--about p)))
                           panes)))))
         (seq-sort-by #'tmuxel-window-index #'<
                      (seq-filter (lambda (w) (equal (tmuxel-window-session-id w) sid))
                                  (tmuxel-snapshot-windows snap)))))))
   (tmuxel--sort-sessions (tmuxel-snapshot-sessions snap))))

(defun tmuxel-edit--about (pane)
  "Return the comment for PANE: its command and directory."
  (and pane
       (string-join (delq nil (list (tmuxel-pane-command pane)
                                    (and (tmuxel-pane-path pane)
                                         (abbreviate-file-name (tmuxel-pane-path pane)))))
                    " ")))

(defun tmuxel-edit--insert-line (indent node)
  "Insert the line of NODE at INDENT."
  (insert (make-string indent ?\s)
          (propertize (tmuxel-edit-node-name node)
                      'face (and (eq (tmuxel-edit-node-kind node) 'session)
                                 'tmuxel-edit-session))
          (propertize (concat "  " (tmuxel-edit-node-id node)
                              (if-let* ((about (tmuxel-edit-node-line node)))
                                  (concat "  # " about) ""))
                      'face 'tmuxel-edit-id)
          "\n"))

(defun tmuxel-edit--render (tree)
  "Insert the lines of TREE."
  (dolist (s tree)
    (tmuxel-edit--insert-line 0 s)
    (dolist (w (tmuxel-edit-node-children s))
      (tmuxel-edit--insert-line 2 w)
      (dolist (p (tmuxel-edit-node-children w))
        (tmuxel-edit--insert-line 4 p)))))

(defun tmuxel-edit--signature (tree)
  "Return what an edit of TREE depends on: ids, names and nesting.
Not the comments: the command running in a pane changes all the time."
  (mapcar (lambda (node)
            (list (tmuxel-edit-node-id node) (tmuxel-edit-node-name node)
                  (tmuxel-edit--signature (tmuxel-edit-node-children node))))
          tree))

;;;; From the text

(defconst tmuxel-edit--line-re
  "\\`\\( *\\)\\(.*?\\)\\(?: +\\([$@%][0-9]+\\)\\(?: +# .*\\)?\\)? *\\'"
  "A line: indent, name, then optionally id and comment.")

(defun tmuxel-edit--kind-of-id (id)
  "Return the kind of ID: `session', `window' or `pane'."
  (pcase (aref id 0) (?$ 'session) (?@ 'window) (?% 'pane)))

(defun tmuxel-edit--parse (text)
  "Parse the edit TEXT into a list of session nodes.
Signal a `user-error' naming the line of a mistake."
  (let ((n 0) sessions window seen)
    (dolist (line (split-string text "\n"))
      (setq n (1+ n))
      (unless (or (string-blank-p line) (string-prefix-p ";" (string-trim-left line)))
        (unless (string-match tmuxel-edit--line-re line)
          (user-error "Line %d: cannot read it" n))
        (let* ((indent (length (match-string 1 line)))
               (name (string-trim (match-string 2 line)))
               (id (match-string 3 line))
               (kind (cond ((= indent 0) 'session) ((< indent 4) 'window) (t 'pane)))
               (node (tmuxel-edit--node :kind kind :id id :name name :line n)))
          (when (and id (not (eq (tmuxel-edit--kind-of-id id) kind)))
            (user-error "Line %d: %s is a %s; indent it as one (session 0, window 2, pane 4)"
                        n id (tmuxel-edit--kind-of-id id)))
          (when id
            (when (and (member id seen) (not (eq kind 'window)))
              (user-error "Line %d: %s is on two lines; a session or pane can be in one place"
                          n id))
            (push id seen))
          (pcase kind
            ('session
             (when (string-empty-p name) (user-error "Line %d: a session needs a name" n))
             (push node sessions)
             (setq window nil))
            ('window
             (unless sessions (user-error "Line %d: a window must be under a session" n))
             (push node (tmuxel-edit-node-children (car sessions)))
             (setq window node))
            ('pane
             (unless window (user-error "Line %d: a pane must be under a window" n))
             (setf (tmuxel-edit-node-listed window) t)
             (push node (tmuxel-edit-node-children window)))))))
    (dolist (s sessions)
      (dolist (w (tmuxel-edit-node-children s))
        (setf (tmuxel-edit-node-children w) (nreverse (tmuxel-edit-node-children w))))
      (setf (tmuxel-edit-node-children s) (nreverse (tmuxel-edit-node-children s))))
    (nreverse sessions)))

;;;; The plan

(defun tmuxel-edit--step (desc fn)
  "Return a plan step: DESC describes it, FN carries it out."
  (cons desc fn))

(defun tmuxel-edit--all (tree kind)
  "Return every node of KIND in TREE, each as (NODE . PARENT)."
  (let (out)
    (dolist (s tree)
      (if (eq kind 'session) (push (cons s nil) out)
        (dolist (w (tmuxel-edit-node-children s))
          (if (eq kind 'window) (push (cons w s) out)
            (dolist (p (tmuxel-edit-node-children w))
              (push (cons p w) out))))))
    (nreverse out)))

(defun tmuxel-edit-plan (old new)
  "Return the plan to turn tree OLD into tree NEW.
Each step is (DESCRIPTION . FUNCTION).  Created sessions, windows and
panes get their ids as the steps run, so later steps find them."
  (let* ((ids (make-hash-table :test #'eq))      ; new node -> id it got
         (spare (make-hash-table :test #'eq))    ; new session -> its first window
         (id (lambda (node) (or (tmuxel-edit-node-id node) (gethash node ids))))
         (old-sessions (tmuxel-edit--all old 'session))
         (old-windows (tmuxel-edit--all old 'window))
         (old-panes (tmuxel-edit--all old 'pane))
         (new-sessions (tmuxel-edit--all new 'session))
         (new-windows (tmuxel-edit--all new 'window))
         (new-panes (tmuxel-edit--all new 'pane))
         (find-old (lambda (list id) (seq-find (lambda (e) (equal (tmuxel-edit-node-id (car e)) id))
                                                list)))
         (steps nil))
    (cl-flet ((add (desc fn) (push (tmuxel-edit--step desc fn) steps)))
      ;; Sessions that would be left with no window, which tmux closes.
      (pcase-dolist (`(,s . ,_) new-sessions)
        (when (and (tmuxel-edit-node-id s) (null (tmuxel-edit-node-children s)))
          (user-error "Line %d: session %s would have no windows, and tmux would close it; delete its line to kill it"
                      (tmuxel-edit-node-line s) (tmuxel-edit-node-name s))))
      ;; Windows that would be left with no pane, which tmux closes.
      (pcase-dolist (`(,w . ,_) new-windows)
        (when-let* ((wid (tmuxel-edit-node-id w))
                    (was (car (funcall find-old old-windows wid))))
          (when (if (tmuxel-edit-node-listed was)
                    (null (tmuxel-edit-node-children w))
                  (seq-find (lambda (e) (and (equal (tmuxel-edit-node-id (car e))
                                                    (tmuxel-edit-node-lone was))
                                             (not (eq (cdr e) w))))
                            new-panes))
            (user-error "Line %d: window %s would have no panes, and tmux would close it; delete its line to kill it"
                        (tmuxel-edit-node-line w) (tmuxel-edit-node-name w)))))
      ;; 1. New sessions.
      (pcase-dolist (`(,s . ,_) new-sessions)
        (unless (tmuxel-edit-node-id s)
          (add (format "create session %s" (tmuxel-edit-node-name s))
               (lambda ()
                 (pcase-let ((`(,sid ,wid)
                              (split-string (tmuxel--call "new-session" "-d" "-s" (tmuxel-edit-node-name s)
                                                          "-P" "-F" "#{session_id} #{window_id}"))))
                   (puthash s sid ids)
                   (puthash s wid spare))))))
      ;; 2. New windows: a new session's first window is the one tmux made.
      (pcase-dolist (`(,w . ,s) new-windows)
        (unless (tmuxel-edit-node-id w)
          (add (format "create window %s in %s" (tmuxel-edit-node-name w) (tmuxel-edit-node-name s))
               (lambda ()
                 (let ((name (tmuxel-edit-node-name w)))
                   (if-let* ((wid (gethash s spare)))
                       (progn (remhash s spare)
                              (unless (string-empty-p name)
                                (tmuxel--call "rename-window" "-t" wid name))
                              (puthash w wid ids))
                     (puthash w (string-trim
                                 (apply #'tmuxel--call
                                        (append (list "new-window" "-d" "-P" "-F" "#{window_id}"
                                                      "-t" (concat (funcall id s) ":"))
                                                (unless (string-empty-p name) (list "-n" name)))))
                              ids)))))))
      ;; 3. Windows that changed session: move, link or unlink.
      (let ((wids (seq-uniq (delq nil (mapcar (lambda (e) (tmuxel-edit-node-id (car e)))
                                              new-windows)))))
        (dolist (wid wids)
          (let* ((from (mapcar (lambda (e) (cdr e))
                               (seq-filter (lambda (e) (equal (tmuxel-edit-node-id (car e)) wid))
                                           old-windows)))
                 (to (mapcar #'cdr (seq-filter (lambda (e) (equal (tmuxel-edit-node-id (car e)) wid))
                                               new-windows)))
                 (key (lambda (s) (or (tmuxel-edit-node-id s) s)))
                 (from-keys (mapcar key from))
                 (to-keys (mapcar key to))
                 (added (seq-remove (lambda (s) (member (funcall key s) from-keys)) to))
                 (removed (seq-remove (lambda (s) (member (funcall key s) to-keys)) from))
                 (name (tmuxel-edit-node-name (car (car (seq-filter (lambda (e) (equal (tmuxel-edit-node-id (car e)) wid))
                                                                       new-windows))))))
            (unless from
              (user-error "Window %s (%s) is not in tmux any more" wid name))
            (while (and added removed)
              (let ((a (pop added)) (r (pop removed)))
                (add (format "move window %s from %s to %s" name (tmuxel-edit-node-name r)
                             (tmuxel-edit-node-name a))
                     (lambda ()
                       (tmuxel--call "move-window" "-d" "-s" (concat (funcall id r) ":" wid)
                                     "-t" (concat (funcall id a) ":"))))))
            (dolist (a added)
              (add (format "link window %s into %s" name (tmuxel-edit-node-name a))
                   (lambda ()
                     (tmuxel--call "link-window" "-d" "-s" wid "-t" (concat (funcall id a) ":")))))
            (dolist (r removed)
              (add (format "unlink window %s from %s" name (tmuxel-edit-node-name r))
                   (lambda ()
                     (tmuxel--call "unlink-window" "-t" (concat (funcall id r) ":" wid))))))))
      ;; 4. Panes that changed window, and new panes.
      (pcase-dolist (`(,p . ,w) new-panes)
        (let* ((pid (tmuxel-edit-node-id p))
               (was (and pid (funcall find-old old-panes pid))))
          (cond
           ((null pid)
            (add (format "split window %s for a new pane %s" (tmuxel-edit-node-name w)
                         (tmuxel-edit-node-name p))
                 (lambda ()
                   (let ((new (string-trim (tmuxel--call "split-window" "-d" "-P" "-F" "#{pane_id}"
                                                         "-t" (funcall id w)))))
                     (puthash p new ids)
                     (unless (string-empty-p (tmuxel-edit-node-name p))
                       (tmuxel--call "select-pane" "-t" new "-T" (tmuxel-edit-node-name p)))))))
           ((null was)
            ;; The one pane of a window, whose line you wrote by hand.
            (let ((home (seq-find (lambda (e) (equal (tmuxel-edit-node-lone (car e)) pid))
                                  old-windows)))
              (unless home (user-error "Line %d: there is no pane %s" (tmuxel-edit-node-line p) pid))
              (unless (equal (tmuxel-edit-node-id (car home)) (tmuxel-edit-node-id w))
                (add (format "move pane %s into window %s" pid (tmuxel-edit-node-name w))
                     (lambda ()
                       (tmuxel--call "join-pane" "-d" "-s" pid "-t" (funcall id w)))))))
           ((not (equal (tmuxel-edit-node-id (cdr was)) (tmuxel-edit-node-id w)))
            (add (format "move pane %s into window %s" (tmuxel-edit-node-name p)
                         (tmuxel-edit-node-name w))
                 (lambda ()
                   (tmuxel--call "join-pane" "-d" "-s" pid "-t" (funcall id w))))))))
      ;; 5. Renames.
      (pcase-dolist (`(,s . ,_) new-sessions)
        (when-let* ((sid (tmuxel-edit-node-id s))
                    (was (car (funcall find-old old-sessions sid))))
          (unless (equal (tmuxel-edit-node-name was) (tmuxel-edit-node-name s))
            (add (format "rename session %s to %s" (tmuxel-edit-node-name was) (tmuxel-edit-node-name s))
                 (lambda () (tmuxel--call "rename-session" "-t" sid (tmuxel-edit-node-name s)))))))
      (let (renamed)
        (pcase-dolist (`(,w . ,_) new-windows)
          (when-let* ((wid (tmuxel-edit-node-id w))
                      (was (car (funcall find-old old-windows wid))))
            (unless (or (member wid renamed)
                        (equal (tmuxel-edit-node-name was) (tmuxel-edit-node-name w)))
              (push wid renamed)
              (add (format "rename window %s to %s" (tmuxel-edit-node-name was) (tmuxel-edit-node-name w))
                   (lambda () (tmuxel--call "rename-window" "-t" wid (tmuxel-edit-node-name w))))))))
      (pcase-dolist (`(,p . ,_) new-panes)
        (when-let* ((pid (tmuxel-edit-node-id p))
                    (was (car (funcall find-old old-panes pid))))
          (unless (equal (tmuxel-edit-node-name was) (tmuxel-edit-node-name p))
            (add (format "retitle pane %s to %s" (tmuxel-edit-node-name was) (tmuxel-edit-node-name p))
                 (lambda () (tmuxel--call "select-pane" "-t" pid "-T" (tmuxel-edit-node-name p)))))))
      ;; 6. Kills: panes, then windows, then sessions.
      (let* ((new-ids (mapcar (lambda (e) (tmuxel-edit-node-id (car e)))
                              (append new-sessions new-windows new-panes)))
             (gone (lambda (node) (not (member (tmuxel-edit-node-id node) new-ids))))
             (dead-windows (seq-uniq (mapcar (lambda (e) (tmuxel-edit-node-id (car e)))
                                             (seq-filter (lambda (e) (funcall gone (car e))) old-windows)))))
        (pcase-dolist (`(,p . ,w) old-panes)
          (when (and (funcall gone p) (not (member (tmuxel-edit-node-id w) dead-windows)))
            (add (format "kill pane %s" (tmuxel-edit-node-name p))
                 (lambda () (tmuxel-edit--kill "kill-pane" (tmuxel-edit-node-id p))))))
        (let (done)
          (pcase-dolist (`(,w . ,_) old-windows)
            (when (and (funcall gone w) (not (member (tmuxel-edit-node-id w) done)))
              (push (tmuxel-edit-node-id w) done)
              (add (format "kill window %s" (tmuxel-edit-node-name w))
                   (lambda () (tmuxel-edit--kill "kill-window" (tmuxel-edit-node-id w)))))))
        (pcase-dolist (`(,s . ,_) old-sessions)
          (when (funcall gone s)
            (add (format "kill session %s" (tmuxel-edit-node-name s))
                 (lambda ()
                   (when (tmuxel-resolve (tmuxel-edit-node-id s))
                     (let ((tmuxel-confirm-destructive nil))
                       (tmuxel-action-kill-session (tmuxel-edit-node-id s)))))))))
      ;; A new session's own first window, when every window you gave
      ;; it came from elsewhere.
      (pcase-dolist (`(,s . ,_) new-sessions)
        (when (and (not (tmuxel-edit-node-id s)) (tmuxel-edit-node-children s)
                   (seq-every-p #'tmuxel-edit-node-id (tmuxel-edit-node-children s)))
          (add (format "close the first window tmux made in %s" (tmuxel-edit-node-name s))
               (lambda ()
                 (when-let* ((wid (gethash s spare)))
                   (tmuxel-edit--kill "kill-window" wid))))))
      ;; 7. Window order in each session.
      (pcase-dolist (`(,s . ,_) new-sessions)
        (let* ((was (and (tmuxel-edit-node-id s)
                         (car (funcall find-old old-sessions (tmuxel-edit-node-id s)))))
               (want (mapcar (lambda (w) (or (tmuxel-edit-node-id w) w)) (tmuxel-edit-node-children s)))
               (had (and was (mapcar #'tmuxel-edit-node-id (tmuxel-edit-node-children was)))))
          (when (and (cdr want)
                     (or (seq-remove (lambda (x) (member x had)) want)
                         (not (equal want (seq-filter (lambda (wid) (member wid want)) had)))))
            (add (format "order the windows of %s" (tmuxel-edit-node-name s))
                 (lambda ()
                   (tmuxel-arrange-order-windows
                    (funcall id s) (mapcar (lambda (w) (funcall id w)) (tmuxel-edit-node-children s))))))))
      ;; 8. Pane order in each window whose panes have lines.
      (pcase-dolist (`(,w . ,_) new-windows)
        (let* ((was (and (tmuxel-edit-node-id w)
                         (car (funcall find-old old-windows (tmuxel-edit-node-id w)))))
               (want (mapcar (lambda (p) (or (tmuxel-edit-node-id p) p)) (tmuxel-edit-node-children w)))
               (had (and was (mapcar #'tmuxel-edit-node-id (tmuxel-edit-node-children was)))))
          (when (and was (tmuxel-edit-node-listed was) (cdr want)
                     (or (seq-remove (lambda (x) (member x had)) want)
                         (not (equal want (seq-filter (lambda (pid) (member pid want)) had)))))
            (add (format "order the panes of %s" (tmuxel-edit-node-name w))
                 (lambda ()
                   (tmuxel-arrange-order-panes
                    (tmuxel-edit-node-id w)
                    (mapcar (lambda (p) (funcall id p)) (tmuxel-edit-node-children w))))))))
      ;; 9. Session order.
      (let ((want (mapcar (lambda (e) (or (tmuxel-edit-node-id (car e)) (car e))) new-sessions))
            (had (mapcar (lambda (e) (tmuxel-edit-node-id (car e))) old-sessions)))
        (unless (equal want (seq-filter (lambda (sid) (member sid want)) had))
          (if (eq tmuxel-sort-order 'index)
              (add "order the sessions"
                   (lambda ()
                     (tmuxel-set-session-order
                      (mapcar (lambda (e) (funcall id (car e))) new-sessions))))
            (message "Sessions are sorted by %s (`tmuxel-sort-order'): their order is not kept"
                     tmuxel-sort-order)))))
    (nreverse steps)))

(defun tmuxel-edit--kill (command target)
  "Run tmux COMMAND on TARGET, unless TARGET has gone already."
  (condition-case err
      (tmuxel--call command "-t" target)
    (tmuxel-error
     (unless (string-match-p "can't find\\|no such" (or (cadr err) ""))
       (signal (car err) (cdr err))))))

;;;; Commands

(defun tmuxel-edit--fill (snap)
  "Fill the current edit buffer from SNAP."
  (let ((inhibit-read-only t)
        (tree (tmuxel-edit--tree snap)))
    (erase-buffer)
    (insert (propertize tmuxel-edit-header 'face 'font-lock-comment-face))
    (tmuxel-edit--render tree)
    (setq tmuxel-edit--original tree
          tmuxel-edit--text (tmuxel-edit--signature tree))
    (set-buffer-modified-p nil)
    (goto-char (point-min))
    (forward-line (cl-count ?\n tmuxel-edit-header))))

;;;###autoload
(defun tmuxel-edit ()
  "Edit every tmux session, window and pane as lines of text.
See the commentary of tmuxel-edit.el, or the comment at the top of the
buffer; \\<tmuxel-edit-mode-map>\\[tmuxel-edit-apply] applies the edit and \\[tmuxel-edit-abort] cancels it."
  (interactive)
  (let ((buffer (get-buffer-create "*tmuxel-edit*"))
        (win (selected-window))
        (from (window-buffer)))
    (with-current-buffer buffer
      (tmuxel-edit-mode)
      (tmuxel-edit--fill (tmuxel-snapshot))
      (setq tmuxel-edit--return (cons win from)))
    ;; The sidebar's side window is dedicated: `switch-to-buffer' would
    ;; refuse it, `set-window-buffer' does not.
    (set-window-buffer win buffer)
    (select-window win)
    buffer))

(defun tmuxel-edit--leave ()
  "End the edit: show what was there before and kill the edit buffer."
  (let ((ret tmuxel-edit--return)
        (buffer (current-buffer)))
    (if (and ret (window-live-p (car ret)) (buffer-live-p (cdr ret)))
        (set-window-buffer (car ret) (cdr ret))
      (quit-window))
    (kill-buffer buffer)
    (when (fboundp 'tmuxel-sidebar-refresh) (tmuxel-sidebar-refresh))))

(defun tmuxel-edit-abort ()
  "Throw the edit away."
  (interactive)
  (when (or (not (buffer-modified-p)) (y-or-n-p "Throw away your edit? "))
    (tmuxel-edit--leave)
    (message "Edit thrown away")))

(defun tmuxel-edit--show-plan (plan)
  "Display PLAN in another window."
  (with-current-buffer (get-buffer-create "*tmuxel-edit-plan*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (let ((i 0))
        (dolist (step plan)
          (insert (format "%2d. %s\n" (setq i (1+ i)) (car step)))))
      (goto-char (point-min))
      (special-mode))
    (display-buffer (current-buffer) '(nil (inhibit-same-window . t)))))

(defun tmuxel-edit-apply ()
  "Apply the edit: show the plan and, once you agree, carry it out."
  (interactive)
  (let* ((new (tmuxel-edit--parse (buffer-substring-no-properties (point-min) (point-max))))
         (steps (tmuxel-edit-plan tmuxel-edit--original new)))
    (if (null steps)
        (progn (tmuxel-edit--leave) (message "No changes"))
      (unless (or (equal (tmuxel-edit--signature (tmuxel-edit--tree (tmuxel-snapshot)))
                         tmuxel-edit--text)
                  (yes-or-no-p "The tmux tree changed while you were editing; apply anyway? "))
        (user-error "Not applied: M-x revert-buffer starts again from what tmux has now"))
      (tmuxel-edit--show-plan steps)
      (let ((kills (seq-count (lambda (s) (string-prefix-p "kill" (car s))) steps)))
        (unless (tmuxel--confirm "Apply %d change%s%s? " (length steps)
                                 (if (cdr steps) "s" "")
                                 (if (> kills 0) (format " (%d kill%s)" kills (if (> kills 1) "s" "")) ""))
          (user-error "Not applied: keep editing, or C-c C-k to cancel")))
      (let ((done 0))
        (condition-case err
            (dolist (step steps)
              (funcall (cdr step))
              (setq done (1+ done)))
          (error
           (when-let* ((win (get-buffer-window "*tmuxel-edit-plan*"))) (quit-window nil win))
           (tmuxel-edit--leave)
           (user-error "Stopped at step %d, %s: %s (the steps before it were done)"
                       (1+ done) (car (nth done steps)) (error-message-string err))))
        (when-let* ((win (get-buffer-window "*tmuxel-edit-plan*"))) (quit-window nil win))
        (when (fboundp 'tmuxel--changed) (tmuxel--changed))
        (tmuxel-edit--leave)
        (message "Applied %d change%s" done (if (= done 1) "" "s"))))))

(defun tmuxel-edit--revert (&rest _)
  "Start the edit again from what tmux has now."
  (when (or (not (buffer-modified-p)) (y-or-n-p "Throw away your edit and start again? "))
    (tmuxel-edit--fill (tmuxel-snapshot))))

(defun tmuxel-edit--outline-level ()
  "Return the outline level of the line at point: its indent."
  (1+ (/ (- (match-end 0) (match-beginning 0) 1) 2)))

(defvar-keymap tmuxel-edit-mode-map
  :doc "Keymap of `tmuxel-edit-mode'."
  "C-c C-c" #'tmuxel-edit-apply
  "C-x C-s" #'tmuxel-edit-apply
  "C-c C-k" #'tmuxel-edit-abort
  "M-<up>" #'outline-move-subtree-up
  "M-<down>" #'outline-move-subtree-down)

(define-derived-mode tmuxel-edit-mode nil "tmuxel-edit"
  "Edit the tmux tree as text; see `tmuxel-edit'.

\\{tmuxel-edit-mode-map}"
  (setq-local truncate-lines t
              revert-buffer-function #'tmuxel-edit--revert
              comment-start ";; "
              outline-regexp " *[^ ;\n]"
              outline-level #'tmuxel-edit--outline-level)
  (outline-minor-mode 1))

(provide 'tmuxel-edit)

;;; tmuxel-edit.el ends here
