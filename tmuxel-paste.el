;;; tmuxel-paste.el --- tmux paste buffers and the Emacs kill ring -*- lexical-binding: t; -*-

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

;; What tmux copy mode copies lands in tmux's paste buffers, out of
;; Emacs's reach.  `tmuxel-yank' picks one and yanks it;
;; `tmuxel-copy-to-tmux' goes the other way.  `tmuxel-kill-ring-mode'
;; joins the two for good: every kill is also a tmux buffer, and a
;; fresh tmux copy is what the next yank inserts, the way the system
;; clipboard already works.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'tmuxel-tmux)

(declare-function tmuxel--age "tmuxel-annotate" (time))

(cl-defstruct (tmuxel-paste (:constructor tmuxel--make-paste) (:copier nil))
  "A tmux paste buffer."
  name size created sample)

(defun tmuxel-paste-buffers ()
  "Return tmux's paste buffers, newest first, or nil without a server."
  (let ((out (ignore-errors
               (tmuxel--call "list-buffers" "-F"
                             (tmuxel--format "B" 'buffer_name 'buffer_size
                                             'buffer_created 'buffer_sample)))))
    (delq nil
          (mapcar (lambda (line)
                    (pcase (split-string line tmuxel--sep)
                      (`("B" ,name ,size ,created . ,sample)
                       (tmuxel--make-paste
                        :name name :size (tmuxel--int size)
                        :created (tmuxel--int created)
                        ;; A sample may hold the separator itself.
                        :sample (string-join sample tmuxel--sep)))))
                  (and out (split-string out "\n" t))))))

(defun tmuxel-paste-contents (name)
  "Return the contents of tmux paste buffer NAME."
  (tmuxel--call "show-buffer" "-b" name))

(defun tmuxel--paste-candidates (pastes)
  "Return completion candidates for PASTES, each carrying its record."
  (mapcar (lambda (p)
            (propertize (format "%s  %s" (tmuxel-paste-name p)
                                (string-trim (replace-regexp-in-string
                                              "[\n\t]+" " " (tmuxel-paste-sample p))))
                        'tmuxel-paste p))
          pastes))

(defun tmuxel--paste-annotate (cand)
  "Annotate paste buffer candidate CAND with its size and age."
  (when-let* ((p (get-text-property 0 'tmuxel-paste cand)))
    (format "  %s  %s"
            (file-size-human-readable (or (tmuxel-paste-size p) 0))
            (if (fboundp 'tmuxel--age) (tmuxel--age (tmuxel-paste-created p)) ""))))

(defun tmuxel-read-paste (prompt)
  "Read a tmux paste buffer with PROMPT; return its name."
  (let* ((cands (or (tmuxel--paste-candidates (tmuxel-paste-buffers))
                    (user-error "No tmux paste buffers")))
         (choice (completing-read
                  prompt
                  (lambda (s p a)
                    (if (eq a 'metadata)
                        '(metadata (category . tmuxel-paste)
                                   (annotation-function . tmuxel--paste-annotate)
                                   (display-sort-function . identity))
                      (complete-with-action a cands s p)))
                  nil t)))
    (tmuxel-paste-name (get-text-property 0 'tmuxel-paste
                                          (car (member choice cands))))))

;;;###autoload
(defun tmuxel-yank (name)
  "Insert tmux paste buffer NAME at point and add it to the kill ring.
Interactively, choose among tmux's buffers, newest first."
  (interactive (list (tmuxel-read-paste "Yank tmux buffer: ")))
  (let ((text (tmuxel-paste-contents name)))
    (kill-new text)
    (insert-for-yank text)))

;;;###autoload
(defun tmuxel-copy-to-tmux (text)
  "Put TEXT in a new tmux paste buffer.
Interactively, TEXT is the region when it is active, else the latest kill."
  (interactive
   (list (if (use-region-p)
             (buffer-substring-no-properties (region-beginning) (region-end))
           (current-kill 0 t))))
  (tmuxel--call-input text "load-buffer" "-")
  (deactivate-mark)
  (message "Copied %d characters to tmux" (length text)))

;;;; Joined kill ring

(defvar tmuxel--orig-cut-function nil
  "`interprogram-cut-function' before `tmuxel-kill-ring-mode'.")

(defvar tmuxel--orig-paste-function nil
  "`interprogram-paste-function' before `tmuxel-kill-ring-mode'.")

(defvar tmuxel--paste-seen nil
  "(NAME . CREATED) of the newest tmux buffer the kill ring has seen.")

(defun tmuxel--paste-newest-id ()
  "Return (NAME . CREATED) of tmux's newest paste buffer, or nil."
  (when-let* ((p (car (tmuxel-paste-buffers))))
    (cons (tmuxel-paste-name p) (tmuxel-paste-created p))))

(defun tmuxel--kill-ring-cut (text)
  "Hand TEXT to the previous cut function, then to tmux."
  (when tmuxel--orig-cut-function (funcall tmuxel--orig-cut-function text))
  (when (ignore-errors (tmuxel--call-input text "load-buffer" "-") t)
    (setq tmuxel--paste-seen (tmuxel--paste-newest-id))))

(defun tmuxel--kill-ring-paste ()
  "Return a tmux copy newer than the kill ring, else ask the previous function."
  (let ((newest (tmuxel--paste-newest-id)))
    (if (and newest (not (equal newest tmuxel--paste-seen)))
        (progn (setq tmuxel--paste-seen newest)
               (ignore-errors (tmuxel-paste-contents (car newest))))
      (and tmuxel--orig-paste-function (funcall tmuxel--orig-paste-function)))))

;;;###autoload
(define-minor-mode tmuxel-kill-ring-mode
  "Share the kill ring with tmux's paste buffers.
Each kill also becomes a tmux buffer, and a newer tmux copy is what
the next yank inserts.  The system clipboard keeps working: tmuxel
calls the cut and paste functions that were set before."
  :global t
  :group 'tmuxel
  (if tmuxel-kill-ring-mode
      (progn
        (setq tmuxel--orig-cut-function interprogram-cut-function
              tmuxel--orig-paste-function interprogram-paste-function
              tmuxel--paste-seen (tmuxel--paste-newest-id)
              interprogram-cut-function #'tmuxel--kill-ring-cut
              interprogram-paste-function #'tmuxel--kill-ring-paste))
    (when (eq interprogram-cut-function #'tmuxel--kill-ring-cut)
      (setq interprogram-cut-function tmuxel--orig-cut-function))
    (when (eq interprogram-paste-function #'tmuxel--kill-ring-paste)
      (setq interprogram-paste-function tmuxel--orig-paste-function))))

(provide 'tmuxel-paste)

;;; tmuxel-paste.el ends here
