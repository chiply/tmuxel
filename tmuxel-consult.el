;;; tmuxel-consult.el --- tmux windows in consult-buffer -*- lexical-binding: t; -*-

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

;; `tmuxel-consult-source' lists the tmux windows that have no buffer
;; yet among the buffers of `consult-buffer' (the open ones are already
;; there, as buffers).  Choosing one opens it like `tmuxel-switch';
;; moving over one previews it; `t SPC' narrows to them.  Add it with:
;;
;;   (add-to-list 'consult-buffer-sources 'tmuxel-consult-source 'append)
;;
;; This file loads without Consult: the source is plain data.

;;; Code:

(require 'tmuxel-tmux)
(require 'tmuxel-terminal)
(require 'tmuxel-read)

(defun tmuxel-consult--items ()
  "Return the tmux windows not open in Emacs, as candidates.
Each carries the prompt's extras, so its annotation has the same
columns as in `tmuxel-switch'."
  (when (tmuxel-available-p)
    (let ((extras (tmuxel--extras-for-prompt)))
      (mapcar (lambda (cand)
                (put-text-property 0 (length cand) 'tmuxel-extras extras cand)
                cand)
              (seq-remove (lambda (cand)
                            (let ((w (get-text-property 0 'tmuxel cand)))
                              (tmuxel-buffer-for (tmuxel-window-session-id w)
                                                 (tmuxel-window-id w))))
                          (tmuxel-candidates (tmuxel-snapshot) '(window)))))))

(defun tmuxel-consult--open (cand)
  "Open the tmux window of candidate CAND."
  (when-let* ((target (tmuxel-candidate-target cand)))
    (tmuxel-open target)))

(defvar tmuxel-consult-source
  (list :name "tmux"
        :narrow ?t
        :category 'tmuxel-window
        :history 'tmuxel-history
        :items #'tmuxel-consult--items
        :action #'tmuxel-consult--open
        :state #'tmuxel--preview-state)
  "Source of tmux windows for `consult-buffer-sources'.")

(provide 'tmuxel-consult)

;;; tmuxel-consult.el ends here
