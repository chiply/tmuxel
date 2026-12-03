;;; tmuxel-list.el --- A live dashboard of tmux windows -*- lexical-binding: t; -*-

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

;; `tmuxel-list' shows every tmux window in a table with the columns of
;; the completion annotations (state, command line, directory, branch,
;; activity) and keeps it current while it is on screen: redrawn after
;; each change the monitor hears of, and every
;; `tmuxel-list-refresh-interval' seconds for what tmux announces to no
;; one (activity, bells, the command a shell runs).
;;
;; The keys are those of the Embark window actions (`tmuxel-actions'),
;; acting on the window at point: RET opens it, r renames it, k kills
;; it, and so on; `.' offers them all as a menu.  `embark-export' from a
;; tmuxel prompt lands here too, showing just the exported windows.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'tabulated-list)
(require 'tmuxel-tmux)
(require 'tmuxel-terminal)
(require 'tmuxel-annotate)
(require 'tmuxel-read)
(require 'tmuxel-actions)

(defvar tmuxel-reconcile-functions)

(defcustom tmuxel-list-refresh-interval 3
  "Seconds between refreshes of a visible `tmuxel-list' buffer, or nil.
tmux announces window renames and layout changes, but not activity,
bells or the command a shell starts; this interval catches those.
The `ps' run behind the command column is asynchronous."
  :group 'tmuxel
  :type '(choice (const :tag "Only on changes and \\[revert-buffer]" nil) number))

(defvar-local tmuxel-list--filter nil
  "Window targets this buffer is limited to, or nil for all.")

(defvar-local tmuxel-list--commands nil
  "Table of tty to foreground command line, from the last `ps' run.")

(defvar tmuxel-list--timer nil
  "Timer refreshing visible `tmuxel-list' buffers.")

(defvar tmuxel-list--ps nil
  "The running asynchronous `ps' process, or nil.")

;;;; Entries

(defun tmuxel-list--entry (cand)
  "Return the `tabulated-list-entries' row of window candidate CAND."
  (let* ((w (get-text-property 0 'tmuxel cand))
         (target (tmuxel-candidate-target cand))
         (face (lambda (s f) (propertize (or s "") 'face f))))
    (list target
          (vector (tmuxel-window-session-name w)
                  (number-to-string (tmuxel-window-index w))
                  (concat (tmuxel-window-name w) (tmuxel-window-flags w))
                  (tmuxel--open-field (tmuxel-window-session-id w) (tmuxel-window-id w))
                  (tmuxel--window-state w)
                  (funcall face (number-to-string (or (tmuxel-window-panes w) 0))
                           'tmuxel-annotation)
                  (funcall face (tmuxel--command (tmuxel-window-tty w)
                                                 (tmuxel-window-command w))
                           'tmuxel-annotation-command)
                  (funcall face (abbreviate-file-name (or (tmuxel-window-path w) ""))
                           'tmuxel-annotation-path)
                  (funcall face (tmuxel--git-branch (tmuxel-window-path w))
                           'tmuxel-annotation-branch)
                  (funcall face (tmuxel--age (tmuxel-window-activity w))
                           'tmuxel-annotation)))))

(defun tmuxel-list--entries (snap)
  "Return the table rows of SNAP, after this buffer's filter."
  (let ((tmuxel--extras (list :commands tmuxel-list--commands
                              :branches (make-hash-table :test #'equal))))
    (delq nil
          (mapcar (lambda (cand)
                    (when (or (null tmuxel-list--filter)
                              (member (tmuxel-candidate-target cand) tmuxel-list--filter))
                      (tmuxel-list--entry cand)))
                  (tmuxel-candidates snap '(window))))))

(defun tmuxel-list--refresh (&optional snap)
  "Redraw the current `tmuxel-list' buffer from SNAP or a fresh snapshot."
  (setq tabulated-list-entries
        (tmuxel-list--entries (or snap (tmuxel-snapshot))))
  (tabulated-list-print t t))

;;;; Keeping it current

(defun tmuxel-list--buffers (&optional visible)
  "Return the live `tmuxel-list' buffers; only VISIBLE ones if non-nil."
  (seq-filter (lambda (b)
                (and (eq (buffer-local-value 'major-mode b) 'tmuxel-list-mode)
                     (or (not visible) (get-buffer-window b 'visible))))
              (buffer-list)))

(defun tmuxel-list--redraw-all (&optional snap)
  "Redraw every visible `tmuxel-list' buffer from SNAP."
  (when-let* ((buffers (tmuxel-list--buffers t)))
    (let ((snap (or snap (tmuxel-snapshot))))
      (dolist (b buffers)
        (with-current-buffer b (tmuxel-list--refresh snap))))))

(defun tmuxel-list--ps-sentinel (proc _event)
  "Store the result of `ps' PROC in the list buffers and redraw them."
  (unless (process-live-p proc)
    (let ((out (process-buffer proc)))
      (setq tmuxel-list--ps nil)
      (when (and (eq (process-status proc) 'exit) (zerop (process-exit-status proc)))
        (let ((table (tmuxel--parse-ps
                      (with-current-buffer out (split-string (buffer-string) "\n" t)))))
          (dolist (b (tmuxel-list--buffers))
            (with-current-buffer b (setq tmuxel-list--commands table)))
          (tmuxel-list--redraw-all)))
      (kill-buffer out))))

(defun tmuxel-list--run-ps ()
  "Start an asynchronous `ps' for the command column, unless one is live."
  (when (and tmuxel-annotate-full-command (not (process-live-p tmuxel-list--ps)))
    (setq tmuxel-list--ps
          (ignore-errors
            (make-process :name "tmuxel-ps"
                          :buffer (generate-new-buffer " *tmuxel-ps*")
                          :command '("ps" "-A" "-o" "pid=,pgid=,tpgid=,tty=,args=")
                          :connection-type 'pipe
                          :noquery t
                          :sentinel #'tmuxel-list--ps-sentinel)))))

(defun tmuxel-list--tick ()
  "Refresh visible list buffers; stop when no list buffer is left."
  (if (null (tmuxel-list--buffers))
      (tmuxel-list--stop-timer)
    (when (tmuxel-list--buffers t)
      (ignore-errors (tmuxel-list--redraw-all))
      (tmuxel-list--run-ps))))

(defun tmuxel-list--start-timer ()
  "Start the refresh timer when `tmuxel-list-refresh-interval' is set."
  (when (and tmuxel-list-refresh-interval (not (timerp tmuxel-list--timer)))
    (setq tmuxel-list--timer
          (run-at-time tmuxel-list-refresh-interval tmuxel-list-refresh-interval
                       #'tmuxel-list--tick))))

(defun tmuxel-list--stop-timer ()
  "Stop the refresh timer."
  (when (timerp tmuxel-list--timer) (cancel-timer tmuxel-list--timer))
  (setq tmuxel-list--timer nil))

;;;; Commands

(defun tmuxel-list--target ()
  "Return the window target at point or signal a `user-error'."
  (or (tabulated-list-get-id) (user-error "No tmux window on this line")))

(defun tmuxel-list--command (action)
  "Return a command running ACTION on the window at point, then redrawing."
  (lambda ()
    (interactive)
    (funcall action (tmuxel-list--target))
    (when (derived-mode-p 'tmuxel-list-mode) (tmuxel-list--refresh))))

(defun tmuxel-list-act ()
  "Choose an action to run on the window at point."
  (interactive)
  (tmuxel-act (tmuxel-list--target))
  (when (derived-mode-p 'tmuxel-list-mode) (tmuxel-list--refresh)))

(defvar-keymap tmuxel-list-mode-map
  :doc "Keymap of `tmuxel-list-mode'; the action keys come from `tmuxel-actions'."
  :parent tabulated-list-mode-map
  "." #'tmuxel-list-act)

(defun tmuxel-list-rebuild-keymap ()
  "Bind the window actions of `tmuxel-actions' in `tmuxel-list-mode-map'."
  (dolist (row (tmuxel-actions-for 'window))
    (keymap-set tmuxel-list-mode-map (nth 1 row)
                (tmuxel-list--command (nth 2 row)))))

(tmuxel-list-rebuild-keymap)

(define-derived-mode tmuxel-list-mode tabulated-list-mode "tmuxel"
  "Major mode of the live table of tmux windows.
\\<tmuxel-list-mode-map>Window actions are bound as in Embark (see
`tmuxel-actions'); \\[tmuxel-list-act] offers them as a menu and
\\[revert-buffer] refreshes.

\\{tmuxel-list-mode-map}"
  (setq tabulated-list-format
        [("Session" 12 t) ("#" 3 nil :right-align t) ("Window" 18 t)
         ("" 2 nil) ("State" 16 nil) ("Panes" 5 nil :right-align t)
         ("Command" 28 t) ("Directory" 24 t) ("Branch" 14 t) ("Activity" 12 nil)])
  (setq tabulated-list-padding 1)
  (add-hook 'tabulated-list-revert-hook #'tmuxel-list--refresh nil t)
  (tabulated-list-init-header))

(defun tmuxel-list--on-reconcile (snap)
  "Redraw visible list buffers from SNAP after a reconcile."
  (ignore-errors (tmuxel-list--redraw-all snap)))

(add-hook 'tmuxel-reconcile-functions #'tmuxel-list--on-reconcile)

;;;###autoload
(defun tmuxel-list (&optional targets)
  "Show a live table of tmux windows; return its buffer.
With TARGETS, a list of canonical window targets, show only those,
in a buffer of their own (this is what `embark-export' does)."
  (interactive)
  (let ((buf (get-buffer-create (if targets "*tmuxel export*" "*tmuxel*"))))
    (with-current-buffer buf
      (unless (derived-mode-p 'tmuxel-list-mode) (tmuxel-list-mode))
      (setq tmuxel-list--filter targets)
      (unless tmuxel-list--commands
        (setq tmuxel-list--commands
              (and tmuxel-annotate-full-command (tmuxel--foreground-commands))))
      (tmuxel-list--refresh))
    (tmuxel-list--start-timer)
    (pop-to-buffer buf)
    buf))

(defun tmuxel-list-export (cands)
  "Show window candidates CANDS in a `tmuxel-list' buffer (Embark exporter)."
  (tmuxel-list (delq nil (mapcar #'tmuxel-candidate-target cands))))

(provide 'tmuxel-list)

;;; tmuxel-list.el ends here
