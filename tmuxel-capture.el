;;; tmuxel-capture.el --- tmux pane output as a searchable Emacs buffer -*- lexical-binding: t; -*-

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

;; A pane's scrollback, colors kept, in a read-only buffer where Emacs
;; tools work on it: isearch, `consult-line', `occur', and, through
;; `compilation-minor-mode', `next-error' over the compiler and test
;; failures it holds.  The buffer's directory is the pane's, so the
;; relative file names in those errors resolve.  `g' captures again.

;;; Code:

(require 'subr-x)
(require 'tmuxel-tmux)

(declare-function ansi-color-apply "ansi-color" (string))

(defcustom tmuxel-capture-history t
  "When non-nil, capture a pane's whole history, not only its screen."
  :group 'tmuxel
  :type 'boolean)

(defcustom tmuxel-capture-errors t
  "When non-nil, capture buffers find errors as `compilation-mode' does.
\\[next-error] then visits each file:line the output mentions."
  :group 'tmuxel
  :type 'boolean)

(defvar-local tmuxel--capture-target nil
  "Canonical target this capture buffer shows.")

(define-derived-mode tmuxel-capture-mode special-mode "tmux-capture"
  "Major mode of a tmux pane's captured output.
\\<tmuxel-capture-mode-map>\\[revert-buffer] captures again."
  (setq-local revert-buffer-function #'tmuxel--capture-revert)
  (setq truncate-lines nil))

(defun tmuxel--capture-info (target)
  "Return (LABEL . DIRECTORY) of TARGET's pane."
  (let ((fields (split-string
                 (string-trim-right
                  (tmuxel--call "display-message" "-p" "-t" target
                                (concat "#{session_name}:#{window_index}.#{pane_index}"
                                        tmuxel--sep "#{pane_current_path}")))
                 tmuxel--sep)))
    (cons (car fields) (cadr fields))))

(defun tmuxel--capture-text (target)
  "Return TARGET's output, colors applied, trailing blank lines dropped."
  (require 'ansi-color)
  (ansi-color-apply
   (string-trim-right
    (apply #'tmuxel--call
           `("capture-pane" "-p" "-e" "-J"
             ,@(and tmuxel-capture-history '("-S" "-"))
             "-t" ,target)))))

(defun tmuxel--capture-fill (target)
  "Fill the current buffer with TARGET's output."
  (let ((inhibit-read-only t)
        (info (tmuxel--capture-info target)))
    (erase-buffer)
    (insert (tmuxel--capture-text target) "\n")
    (when (and (cdr info) (file-directory-p (cdr info)))
      (setq default-directory (file-name-as-directory (cdr info))))
    (setq tmuxel--capture-target target)
    (goto-char (point-max))
    (forward-line -1)))

(defun tmuxel--capture-revert (&rest _)
  "Capture this buffer's pane again."
  (tmuxel--capture-fill tmuxel--capture-target))

;;;###autoload
(defun tmuxel-capture-show (target)
  "Show the output of canonical TARGET in a capture buffer; return it."
  (let* ((label (car (tmuxel--capture-info target)))
         (buf (get-buffer-create (format "*tmux capture %s*" label))))
    (with-current-buffer buf
      (unless (derived-mode-p 'tmuxel-capture-mode)
        (tmuxel-capture-mode)
        (when tmuxel-capture-errors (compilation-minor-mode 1)))
      (tmuxel--capture-fill target))
    (pop-to-buffer buf)
    buf))

(provide 'tmuxel-capture)

;;; tmuxel-capture.el ends here
