;;; tmuxel-embark.el --- Embark integration for tmuxel -*- lexical-binding: t; -*-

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

;; One keymap per category, generated from `tmuxel-actions'.  This file
;; does not require Embark: the keymaps are plain keymaps, and they are
;; parented to `embark-general-map' and registered in
;; `embark-keymap-alist' only once Embark loads.  The default action of
;; every category is opening it, because Embark's usual default (re-run
;; the prompting command with the target typed in) cannot match the
;; canonical targets tmuxel hands it.

;;; Code:

(require 'tmuxel-actions)
(require 'tmuxel-list)

(defvar embark-general-map)
(defvar embark-keymap-alist)
(defvar embark-default-action-overrides)
(defvar embark-transformer-alist)
(defvar embark-exporters-alist)

(defvar tmuxel-embark-session-map (make-sparse-keymap)
  "Embark actions on tmux sessions.")

(defvar tmuxel-embark-window-map (make-sparse-keymap)
  "Embark actions on tmux windows.")

(defvar tmuxel-embark-pane-map (make-sparse-keymap)
  "Embark actions on tmux panes.")

(defconst tmuxel--embark-maps
  '((tmuxel-session session tmuxel-embark-session-map)
    (tmuxel-window window tmuxel-embark-window-map)
    (tmuxel-pane pane tmuxel-embark-pane-map))
  "Category, action kind and keymap variable.")

(defun tmuxel-embark-rebuild-keymaps ()
  "Fill the tmuxel Embark keymaps from `tmuxel-actions'."
  (pcase-dolist (`(,_category ,kind ,var) tmuxel--embark-maps)
    (let ((map (symbol-value var)))
      (setcdr map nil)
      (dolist (row (tmuxel-actions-for kind))
        (keymap-set map (if (equal (nth 1 row) "RET") "RET" (nth 1 row))
                    (nth 2 row)))
      (when (boundp 'embark-general-map)
        (set-keymap-parent map embark-general-map)))))

(defun tmuxel-embark-canonical (type target)
  "Return (TYPE . canonical target) for TARGET, an Embark target.
A tmux window listed by another program (a `consult-buffer' source)
reaches Embark as its display string; its record names the target."
  (cons type (or (and (stringp target) (tmuxel-candidate-target target)) target)))

(defun tmuxel--setup-embark ()
  "Register tmuxel's keymaps and default actions with Embark."
  (tmuxel-embark-rebuild-keymaps)
  (with-eval-after-load 'embark
    (tmuxel-embark-rebuild-keymaps)
    (pcase-dolist (`(,category ,_kind ,var) tmuxel--embark-maps)
      (setf (alist-get category embark-keymap-alist) (list var))
      (setf (alist-get category embark-default-action-overrides)
            #'tmuxel-action-open)
      (setf (alist-get category embark-transformer-alist)
            #'tmuxel-embark-canonical))
    (setf (alist-get 'tmuxel-window embark-exporters-alist) #'tmuxel-list-export)))

(defun tmuxel--teardown-embark ()
  "Remove tmuxel's registrations from Embark."
  (when (boundp 'embark-keymap-alist)
    (pcase-dolist (`(,category . ,_) tmuxel--embark-maps)
      (setf (alist-get category embark-keymap-alist nil t) nil)
      (setf (alist-get category embark-default-action-overrides nil t) nil)
      (setf (alist-get category embark-transformer-alist nil t) nil))
    (setf (alist-get 'tmuxel-window embark-exporters-alist nil t) nil)))

(provide 'tmuxel-embark)

;;; tmuxel-embark.el ends here
