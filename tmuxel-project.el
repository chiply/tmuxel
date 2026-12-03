;;; tmuxel-project.el --- One tmux session per project -*- lexical-binding: t; -*-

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

;; `tmuxel-project' opens the tmux session of the current project,
;; creating it in the project's root the first time.  Added to
;; `project-switch-commands', it makes the session part of switching
;; projects:
;;
;;   (add-to-list 'project-switch-commands '(tmuxel-project "tmux") t)

;;; Code:

(require 'subr-x)
(require 'project)
(require 'tmuxel-tmux)
(require 'tmuxel-terminal)

(defcustom tmuxel-project-session-name-function #'tmuxel-project-session-name
  "Function of a project returning the name of its tmux session."
  :group 'tmuxel
  :type 'function)

(defun tmuxel-project-session-name (project)
  "Return the tmux session name of PROJECT: its name, made tmux-safe.
tmux reserves `.' and `:' in session names, so they become `_'."
  (replace-regexp-in-string
   "[.:]" "_"
   (if (fboundp 'project-name)
       (project-name project)
     (file-name-nondirectory (directory-file-name (project-root project))))))

(defun tmuxel-project-session (project)
  "Return the id of PROJECT's tmux session, creating it when missing."
  (let* ((name (funcall tmuxel-project-session-name-function project))
         (found (seq-find (lambda (s) (equal (tmuxel-session-name s) name))
                          (tmuxel-snapshot-sessions (tmuxel-snapshot)))))
    (if found
        (tmuxel-session-id found)
      (string-trim
       (tmuxel--call "new-session" "-d" "-P" "-F" "#{session_id}"
                     "-s" name "-c" (expand-file-name (project-root project)))))))

;;;###autoload
(defun tmuxel-project (&optional project)
  "Open the tmux session of PROJECT, creating it in its root if needed.
PROJECT defaults to the current project; outside one, it is read.
Return the buffer of the session's current window."
  (interactive)
  (tmuxel-open (tmuxel-project-session (or project (project-current t)))))

(provide 'tmuxel-project)

;;; tmuxel-project.el ends here
