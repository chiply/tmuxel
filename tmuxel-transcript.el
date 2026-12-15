;;; tmuxel-transcript.el --- Follow a Claude Code subagent's transcript -*- lexical-binding: t; -*-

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

;; A subagent of Claude Code has no pane of its own: it writes a
;; JSON-lines transcript under the session's directory instead.
;; `tmuxel-transcript-show' renders one readably -- the prompt, what the
;; agent says, each tool it calls and how the call came back -- and
;; keeps the view current while it is on screen.  The sidebar opens it
;; on RET on a subagent row.

;;; Code:

(require 'seq)
(require 'subr-x)

(defgroup tmuxel-transcript nil
  "Following a Claude Code subagent's transcript."
  :group 'tmuxel
  :prefix "tmuxel-transcript-")

(defcustom tmuxel-transcript-refresh-interval 2
  "Seconds between checks for new transcript lines while it is on screen."
  :type 'number)

(defface tmuxel-transcript-prompt '((t :inherit font-lock-string-face))
  "Face of the prompt the subagent was given."
  :group 'tmuxel-transcript)

(defface tmuxel-transcript-tool '((t :inherit font-lock-function-name-face :weight bold))
  "Face of a tool call's name."
  :group 'tmuxel-transcript)

(defface tmuxel-transcript-result '((t :inherit shadow))
  "Face of a tool call's result summary."
  :group 'tmuxel-transcript)

(defface tmuxel-transcript-error '((t :inherit error))
  "Face of a tool call that failed."
  :group 'tmuxel-transcript)

(defvar-local tmuxel-transcript--file nil
  "The transcript this buffer shows.")

(defvar-local tmuxel-transcript--size nil
  "Size of the transcript when it was last rendered.")

(defvar tmuxel-transcript--timer nil
  "Timer refreshing the transcript buffers on screen.")

(defun tmuxel-transcript--short (string limit)
  "Return STRING on one line, cut to LIMIT characters."
  (truncate-string-to-width
   (string-trim (replace-regexp-in-string "[\n\t ]+" " " (or string "")))
   limit nil nil "…"))

(defun tmuxel-transcript--tool-summary (input)
  "Return the gist of a tool call's INPUT, a plist."
  (let ((value (seq-some (lambda (key) (plist-get input key))
                         '(:description :command :file_path :pattern :url :query
                           :prompt :path :skill))))
    (if (stringp value) (tmuxel-transcript--short value 160) "")))

(defun tmuxel-transcript--result-text (content)
  "Return the text of a tool result's CONTENT, a string or blocks."
  (if (stringp content) content
    (mapconcat (lambda (block) (or (and (listp block) (plist-get block :text)) ""))
               content "\n")))

(defun tmuxel-transcript--insert-entry (entry)
  "Insert transcript ENTRY, a plist, if it is a message worth showing."
  (let* ((message (plist-get entry :message))
         (content (plist-get message :content)))
    (pcase (plist-get entry :type)
      ("user"
       (if (stringp content)
           (insert (propertize "▶ " 'face 'tmuxel-transcript-prompt)
                   (propertize (string-trim content) 'face 'tmuxel-transcript-prompt)
                   "\n\n")
         (dolist (block content)
           (when (equal (plist-get block :type) "tool_result")
             (let* ((text (tmuxel-transcript--result-text (plist-get block :content)))
                    (lines (length (split-string text "\n"))))
               (insert "    "
                       (if (plist-get block :is_error)
                           (propertize (concat "↳ error: " (tmuxel-transcript--short text 120))
                                       'face 'tmuxel-transcript-error)
                         (propertize (format "↳ %d line%s" lines (if (= lines 1) "" "s"))
                                     'face 'tmuxel-transcript-result))
                       "\n"))))))
      ("assistant"
       (dolist (block (if (listp content) content nil))
         (pcase (plist-get block :type)
           ("text"
            (insert (string-trim (plist-get block :text)) "\n\n"))
           ("tool_use"
            (insert (propertize (concat "⚙ " (plist-get block :name))
                                'face 'tmuxel-transcript-tool)
                    "  " (tmuxel-transcript--tool-summary (plist-get block :input))
                    "\n"))))))))

(defun tmuxel-transcript--render ()
  "Render this buffer's transcript, keeping point at the end if it was."
  (let* ((file tmuxel-transcript--file)
         (attrs (file-attributes file))
         (size (and attrs (file-attribute-size attrs))))
    (unless (equal size tmuxel-transcript--size)
      (setq tmuxel-transcript--size size)
      (let ((at-end (>= (point) (1- (point-max))))
            (line (line-number-at-pos))
            (inhibit-read-only t)
            (entries (with-temp-buffer
                       (when attrs (insert-file-contents file))
                       (delq nil
                             (mapcar (lambda (line)
                                       (ignore-errors
                                         (json-parse-string line :object-type 'plist
                                                            :array-type 'list
                                                            :null-object nil
                                                            :false-object nil)))
                                     (split-string (buffer-string) "\n" t))))))
        (erase-buffer)
        (dolist (entry entries)
          (tmuxel-transcript--insert-entry entry))
        (if at-end
            (goto-char (point-max))
          (goto-char (point-min))
          (forward-line (1- line)))))))

(defun tmuxel-transcript--tick ()
  "Refresh the transcript buffers on screen; stop when there are none."
  (let ((shown (seq-filter (lambda (b) (and (buffer-local-value 'tmuxel-transcript--file b)
                                            (get-buffer-window b 'visible)))
                           (buffer-list))))
    (if (null shown)
        (when (timerp tmuxel-transcript--timer)
          (cancel-timer tmuxel-transcript--timer)
          (setq tmuxel-transcript--timer nil))
      (dolist (buffer shown)
        (with-current-buffer buffer
          (let ((win (get-buffer-window buffer 'visible)))
            (tmuxel-transcript--render)
            (when (and win (= (point) (point-max)))
              (set-window-point win (point-max)))))))))

(defun tmuxel-transcript-refresh ()
  "Render the transcript again from its file."
  (interactive)
  (setq tmuxel-transcript--size nil)
  (tmuxel-transcript--render))

(define-derived-mode tmuxel-transcript-mode special-mode "Transcript"
  "Major mode following a Claude Code subagent's transcript.
It is read-only; g renders it again.  While the buffer is on screen it
follows the file as the subagent writes it."
  (setq-local revert-buffer-function (lambda (&rest _) (tmuxel-transcript-refresh)))
  (visual-line-mode 1))

;;;###autoload
(defun tmuxel-transcript-show (file &optional title)
  "Show the Claude Code transcript FILE readably, following it.
TITLE names the buffer."
  (let ((buffer (get-buffer-create (format "*transcript: %s*" (or title (file-name-base file))))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'tmuxel-transcript-mode) (tmuxel-transcript-mode))
      (setq tmuxel-transcript--file file)
      (tmuxel-transcript-refresh)
      (goto-char (point-max)))
    (pop-to-buffer-same-window buffer)
    (unless (timerp tmuxel-transcript--timer)
      (setq tmuxel-transcript--timer
            (run-at-time tmuxel-transcript-refresh-interval
                         tmuxel-transcript-refresh-interval
                         #'tmuxel-transcript--tick)))
    buffer))

(provide 'tmuxel-transcript)

;;; tmuxel-transcript.el ends here
