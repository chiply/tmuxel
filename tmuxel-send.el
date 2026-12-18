;;; tmuxel-send.el --- Send text from Emacs to tmux panes -*- lexical-binding: t; -*-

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

;; Edit in Emacs, run in tmux: send the region, the current line or the
;; whole buffer to a REPL or shell in a tmux pane.
;;
;; Each buffer remembers the pane it sends to, and so does its project,
;; so every file of a project reaches the same REPL after the first
;; prompt.  A prefix argument picks another pane.  Text goes through a
;; tmux paste buffer, with bracketed paste when the program asked for
;; it, so a REPL takes a multi-line block as one input.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'tmuxel-tmux)
(require 'tmuxel-read)

(declare-function project-root "project" (project))
(declare-function pulse-momentary-highlight-region "pulse" (start end &optional face))

(defcustom tmuxel-send-press-enter t
  "When non-nil, press Enter after sending text.
Trailing newlines of the text are dropped first, so a block ends in
exactly one Enter."
  :group 'tmuxel
  :type 'boolean)

(defcustom tmuxel-send-bracketed-paste t
  "When non-nil, paste with bracketed paste if the program asked for it.
A REPL that supports it (IPython, recent shells, node) then takes a
multi-line block as one input instead of line by line."
  :group 'tmuxel
  :type 'boolean)

(defcustom tmuxel-send-advance t
  "When non-nil, `tmuxel-send-line' moves to the next line afterwards."
  :group 'tmuxel
  :type 'boolean)

(defvar-local tmuxel-send-target nil
  "Canonical tmux target this buffer sends to, or nil.")

(defvar tmuxel--send-project-targets nil
  "Alist of project root to the canonical target its buffers send to.")

(defconst tmuxel--send-buffer-name "tmuxel-send"
  "Name of the tmux paste buffer text is staged in.")

;;;; Targets

(defun tmuxel--send-project-root ()
  "Return the root of the current project, or nil."
  (when-let* (((require 'project nil t))
              (project (project-current)))
    (expand-file-name (project-root project))))

(defun tmuxel--send-alive-p (target)
  "Return non-nil when TARGET still names a pane in tmux."
  ;; Not display-message: it succeeds, printing nothing, for a pane
  ;; that is gone.
  (and target
       (ignore-errors
         (not (string-empty-p
               (tmuxel--call "list-panes" "-t" target "-F" "#{pane_id}"))))))

(defun tmuxel-send-set-target (target)
  "Make this buffer, and its project, send to TARGET.
Interactively, TARGET is read from the windows and panes of tmux."
  (interactive (list (tmuxel-read-target "Send to: " '(window pane))))
  (setq tmuxel-send-target target)
  (when-let* ((root (tmuxel--send-project-root)))
    (setf (alist-get root tmuxel--send-project-targets nil nil #'equal) target))
  (message "Sending to %s" (tmuxel--send-describe target))
  target)

(defun tmuxel--send-describe (target)
  "Return TARGET as tmux names it: session:window.pane."
  (or (ignore-errors
        (string-trim
         (tmuxel--call "display-message" "-p" "-t" target
                       "#{session_name}:#{window_index}.#{pane_index} #{window_name}")))
      target))

(defun tmuxel--send-target (&optional ask)
  "Return the target to send to, reading one when ASK or none is set.
The buffer's own target wins, then its project's; a target whose
pane is gone is forgotten."
  (let ((project (and (not ask)
                      (when-let* ((root (tmuxel--send-project-root)))
                        (alist-get root tmuxel--send-project-targets nil nil #'equal)))))
    (cond ((and (not ask) (tmuxel--send-alive-p tmuxel-send-target))
           tmuxel-send-target)
          ((tmuxel--send-alive-p project)
           (setq tmuxel-send-target project))
          (t (call-interactively #'tmuxel-send-set-target)))))

;;;; Sending

(defun tmuxel-send-string-to (target string)
  "Send STRING to TARGET, a canonical tmux target.
STRING goes through a tmux paste buffer, so it arrives as typed
input whatever it holds; see `tmuxel-send-press-enter' and
`tmuxel-send-bracketed-paste'."
  (let ((text (string-trim-right string "[\n\r]+")))
    ;; A pane in copy or view mode would take the Enter itself (copying
    ;; the selection): leave the mode first.
    (when (equal (string-trim (tmuxel--call "display-message" "-p" "-t" target
                                             "#{pane_in_mode}"))
                 "1")
      (tmuxel--call "send-keys" "-X" "-t" target "cancel"))
    (unless (string-empty-p text)
      (tmuxel--call-input text "load-buffer" "-b" tmuxel--send-buffer-name "-")
      (apply #'tmuxel--call
             `("paste-buffer" "-d"
               ,@(and tmuxel-send-bracketed-paste '("-p"))
               "-b" ,tmuxel--send-buffer-name "-t" ,target)))
    (when tmuxel-send-press-enter
      (tmuxel--call "send-keys" "-t" target "Enter"))))

(defun tmuxel--send-region (beg end ask)
  "Send the text from BEG to END; read the target when ASK."
  (let ((target (tmuxel--send-target ask)))
    (tmuxel-send-string-to target (buffer-substring-no-properties beg end))
    (when (and (< beg end) (require 'pulse nil t))
      (pulse-momentary-highlight-region beg end))
    target))

;;;###autoload
(defun tmuxel-send-region (beg end &optional ask)
  "Send the region from BEG to END to this buffer's tmux pane.
With prefix argument ASK, choose the pane first."
  (interactive "r\nP")
  (tmuxel--send-region beg end ask))

;;;###autoload
(defun tmuxel-send-line (&optional ask)
  "Send the current line to this buffer's tmux pane.
With prefix argument ASK, choose the pane first.  Point moves to the
next line when `tmuxel-send-advance' is set, to step through a file."
  (interactive "P")
  (tmuxel--send-region (line-beginning-position) (line-end-position) ask)
  (when tmuxel-send-advance (forward-line 1)))

;;;###autoload
(defun tmuxel-send-buffer (&optional ask)
  "Send the accessible part of the buffer to its tmux pane.
With prefix argument ASK, choose the pane first."
  (interactive "P")
  (tmuxel--send-region (point-min) (point-max) ask))

;;;###autoload
(defun tmuxel-send-dwim (&optional ask)
  "Send the region when it is active, else the current line.
With prefix argument ASK, choose the pane first."
  (interactive "P")
  (if (use-region-p)
      (tmuxel-send-region (region-beginning) (region-end) ask)
    (tmuxel-send-line ask)))

(provide 'tmuxel-send)

;;; tmuxel-send.el ends here
