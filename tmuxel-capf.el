;;; tmuxel-capf.el --- Completion at point for tmux targets -*- lexical-binding: t; -*-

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

;; `tmuxel-capf' completes tmux targets (session, session:index,
;; session:index.pane) after a tmux target flag such as `-t' or `-s',
;; in shells, eshell, scripts or anywhere else.  It is a standard
;; completion-at-point function, so Corfu shows it as a popup with
;; tmuxel's annotations, and Cape can merge it with other sources:
;;
;;   (add-hook 'eshell-mode-hook
;;             (lambda () (add-hook 'completion-at-point-functions
;;                                  #'tmuxel-capf nil t)))

;;; Code:

(require 'tmuxel-tmux)
(require 'tmuxel-annotate)

(defvar tmuxel--capf-cache nil
  "(TIME . CANDIDATES) from the last capf snapshot.")

(defun tmuxel--capf-candidates ()
  "Return human tmux targets, cached for two seconds."
  (if (and tmuxel--capf-cache (< (- (float-time) (car tmuxel--capf-cache)) 2))
      (cdr tmuxel--capf-cache)
    (let* ((snap (tmuxel-snapshot))
           (cands
            (append
             (mapcar (lambda (s) (propertize (tmuxel-session-name s) 'tmuxel s))
                     (tmuxel-snapshot-sessions snap))
             (mapcan (lambda (s)
                       (mapcar (lambda (w)
                                 (propertize (format "%s:%d" (tmuxel-session-name s)
                                                     (tmuxel-window-index w))
                                             'tmuxel w))
                               (tmuxel-snapshot-session-windows
                                snap (tmuxel-session-id s))))
                     (tmuxel-snapshot-sessions snap)))))
      (setq tmuxel--capf-cache (cons (float-time) cands))
      cands)))

(defun tmuxel--capf-annotate (cand)
  "Annotate capf candidate CAND briefly."
  (when-let* ((r (get-text-property 0 'tmuxel cand)))
    (concat " " (cond ((tmuxel-session-p r)
                       (format "%d windows" (or (tmuxel-session-windows r) 0)))
                      ((tmuxel-window-p r)
                       (format "%s  %s" (tmuxel-window-name r)
                               (or (tmuxel-window-command r) "")))))))

;;;###autoload
(defun tmuxel-capf ()
  "Complete a tmux target after a target flag (-t, -s, -c) at point."
  (when (and (tmuxel-available-p)
             (save-excursion
               (skip-chars-backward "^ \t\n")
               (looking-back "\\(?:^\\|[ \t]\\)-[tsc][ \t]*" (line-beginning-position))))
    (let ((end (point))
          (beg (save-excursion (skip-chars-backward "^ \t\n") (point))))
      (list beg end
            (completion-table-dynamic (lambda (_) (tmuxel--capf-candidates)))
            :annotation-function #'tmuxel--capf-annotate
            :company-kind (lambda (c) (if (string-search ":" c) 'file 'folder))
            :exclusive 'no))))

(provide 'tmuxel-capf)

;;; tmuxel-capf.el ends here
