;;; tmuxel-read.el --- Completion over the tmux tree -*- lexical-binding: t; -*-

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

;; Candidates are strings that carry two properties, as in spot:
;;
;;   `multi-category'  (tmuxel-window . "$0:@5") — the protocol
;;                     Marginalia and Embark both dispatch on; the cdr is
;;                     a canonical tmux target that tmux itself accepts.
;;   `tmuxel'          the record the row was built from.
;;
;; The visible string ("0:2 nvim") is what you match against.  The
;; group function shows it as a tree under a heading per session, in
;; choose-tree's order.  With Consult the prompt gains narrowing keys,
;; live preview and input history; without it the same table goes
;; through `completing-read'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'tmuxel-tmux)
(require 'tmuxel-terminal)
(require 'tmuxel-annotate)

(defvar consult--narrow)
(defvar completion-lazy-hilit)          ; Emacs 30+
(declare-function consult--read "consult" (table &rest options))
(declare-function consult--buffer-preview "consult" ())
(declare-function consult--lookup-member "consult" (selected candidates &rest _))

(defcustom tmuxel-show-panes nil
  "When non-nil, `tmuxel-switch' lists panes under their windows."
  :group 'tmuxel
  :type 'boolean)

(defcustom tmuxel-preview t
  "When non-nil and Consult is available, preview the selected window."
  :group 'tmuxel
  :type 'boolean)

(defcustom tmuxel-narrow-keys
  '((?s . "Session") (?w . "Window") (?p . "Pane") (?e . "In Emacs"))
  "Consult narrowing keys: sessions, windows, panes, windows open in Emacs."
  :group 'tmuxel
  :type '(alist :key-type character :value-type string))

(defvar tmuxel-history nil
  "Input history of tmuxel prompts.")

(declare-function ansi-color-apply "ansi-color" (string))

;;;; Candidates

(defun tmuxel--window-title-suffix (w)
  "Return \\=`: \"TITLE\"' for single-pane window W with a title, else \"\"."
  (let ((title (tmuxel--title (tmuxel-window-title w) (tmuxel-window-host w))))
    (if (and (eql (tmuxel-window-panes w) 1) (not (string-empty-p title)))
        (format ": \"%s\"" title)
      "")))

(defun tmuxel--window-label (w)
  "Return choose-tree's label of window W: name, flags, single-pane title."
  (concat (tmuxel-window-name w) (tmuxel-window-flags w)
          (tmuxel--window-title-suffix w)))

(defun tmuxel--candidate (visible category target record display group)
  "Make a candidate.
VISIBLE is the matched string, CATEGORY and TARGET its multi-category,
RECORD the tmux record, DISPLAY the tree row and GROUP the heading."
  (propertize (tmuxel--steady visible)
              'multi-category (cons category (propertize target 'tmuxel record))
              'tmuxel record
              'tmuxel-display (tmuxel--steady display)
              'tmuxel-group group))

(defun tmuxel--session-heading (s &optional summary)
  "Return the group heading of session S.
With SUMMARY, follow the name with choose-tree's summary of the
session (windows, attached, open in Emacs, activity): the heading
then stands in for the session's own row, which is left out."
  (if (not summary)
      (tmuxel-session-name s)
    (tmuxel--steady
     (mapconcat #'identity
                (cons (tmuxel-session-name s)
                      (delq nil (mapcar (lambda (f)
                                          (and (not (string-empty-p (nth 0 f)))
                                               (propertize (nth 0 f) 'face (nth 2 f))))
                                        (tmuxel--session-fields s))))
                "  "))))

(defun tmuxel-candidates (snap &optional kinds)
  "Return the candidates of SNAP in choose-tree order.
KINDS is a list of `session', `window' and `pane'; it defaults to
windows, plus panes when `tmuxel-show-panes' is set.  Without
sessions among KINDS, each session's group heading carries its
summary instead."
  (let ((kinds (or kinds (cons 'window (and tmuxel-show-panes '(pane)))))
        (session-mark (tmuxel--glyph "▣ " "■ " "◆ " "+ "))
        (branch-mid (tmuxel--glyph "├─ " "|- "))
        (branch-end (tmuxel--glyph "└─ " "`- "))
        (stem-mid (tmuxel--glyph "│  " "|  "))
        cands)
    (dolist (s (tmuxel-snapshot-sessions snap))
      (let* ((sid (tmuxel-session-id s))
             (sname (tmuxel-session-name s))
             (heading (tmuxel--session-heading s (not (memq 'session kinds))))
             (windows (tmuxel-snapshot-session-windows snap sid)))
        (when (memq 'session kinds)
          (push (tmuxel--candidate sname 'tmuxel-session sid s
                                   (concat session-mark (tmuxel--icon-prefix 'session s) sname)
                                   heading)
                cands))
        (when (or (memq 'window kinds) (memq 'pane kinds))
          (cl-loop
           for (w . more) on windows
           for branch = (if more branch-mid branch-end)
           for stem = (if more stem-mid "   ")
           do
           (when (memq 'window kinds)
             (push (tmuxel--candidate
                    ;; The title is part of what is matched, and of
                    ;; what sources without the tree row (consult-buffer)
                    ;; show.
                    (format "%s:%d %s%s" sname (tmuxel-window-index w)
                            (tmuxel-window-name w) (tmuxel--window-title-suffix w))
                    'tmuxel-window (tmuxel-window-target w) w
                    (format "%s%d: %s%s" branch (tmuxel-window-index w)
                            (tmuxel--icon-prefix 'window w)
                            (tmuxel--window-label w))
                    heading)
                   cands))
           (when (memq 'pane kinds)
             (cl-loop
              for (p . pmore) on (tmuxel-snapshot-window-panes
                                  snap sid (tmuxel-window-id w))
              do (push (tmuxel--candidate
                        (let ((title (tmuxel--title (tmuxel-pane-title p)
                                                    (tmuxel-pane-host p))))
                          (format "%s:%d.%d %s%s" sname (tmuxel-window-index w)
                                  (tmuxel-pane-index p) (tmuxel-pane-command p)
                                  (if (string-empty-p title) ""
                                    (format ": \"%s\"" title))))
                        'tmuxel-pane (tmuxel-pane-target p) p
                        (format "%s%s%d: %s%s%s" stem (if pmore branch-mid branch-end)
                                (tmuxel-pane-index p) (tmuxel--icon-prefix 'pane p)
                                (tmuxel-pane-command p)
                                (if (tmuxel-pane-active p) "*" ""))
                        heading)
                 cands)))))))
    (nreverse cands)))

(defun tmuxel-candidate-icon (cand)
  "Return the icon of candidate CAND, or nil; see `tmuxel-icon'.
CAND is one of tmuxel's candidates, or the target of a
`multi-category' tmuxel set: both carry their tmux record.  Icons
are not part of a candidate's text, so they do not get in the way of
matching or history; this is for showing one beside a candidate, as
icon packages for completion do (see the README)."
  (let ((record (and (stringp cand) (> (length cand) 0)
                     (get-text-property 0 'tmuxel cand))))
    (cond ((tmuxel-session-p record) (tmuxel-icon 'session record))
          ((tmuxel-window-p record) (tmuxel-icon 'window record))
          ((tmuxel-pane-p record) (tmuxel-icon 'pane record)))))

(defun tmuxel-candidate-target (cand)
  "Return the canonical target of candidate CAND (with its record).
The target comes from the record CAND carries, so it holds for a
candidate whose `multi-category' another program set, such as a
`consult-buffer' source; then from the `multi-category' itself."
  (let ((record (get-text-property 0 'tmuxel cand)))
    (if-let* ((target (cond ((tmuxel-window-p record) (tmuxel-window-target record))
                            ((tmuxel-pane-p record) (tmuxel-pane-target record))
                            ((tmuxel-session-p record) (tmuxel-session-id record)))))
        (propertize target 'tmuxel record)
      (cdr (get-text-property 0 'multi-category cand)))))

(defun tmuxel-candidate-kind (cand)
  "Return the kind of candidate CAND: `session', `window' or `pane'."
  (pcase (car (get-text-property 0 'multi-category cand))
    ('tmuxel-session 'session) ('tmuxel-window 'window) ('tmuxel-pane 'pane)))

(declare-function orderless-highlight-matches "ext:orderless" (regexps strings))

(defun tmuxel--highlight-row (row)
  "Return ROW highlighted like a candidate matching the minibuffer input.
The completion UI highlights the candidate string, but shows the tree
ROW in its place, so the matches are found again in ROW: through
`completion-styles' when ROW matches the whole input, else (as when
the input names a session, which ROW leaves to its heading) through
Orderless for the parts of the input ROW does match."
  (let ((input (and (minibufferp) (minibuffer-contents-no-properties))))
    (if (or (null input) (string-empty-p input))
        row
      (or (let ((completion-lazy-hilit nil))
            (car-safe (ignore-errors
                        ;; A copy: some styles add their faces in place.
                        (completion-all-completions input (list (copy-sequence row))
                                                    nil (length input)))))
          (and (fboundp 'orderless-highlight-matches)
               (car (ignore-errors (orderless-highlight-matches input (list row)))))
          row))))

(defun tmuxel--group (cand transform)
  "Group function: CAND's session heading, or its tree row if TRANSFORM."
  (if transform
      (if-let* ((row (get-text-property 0 'tmuxel-display cand)))
          (tmuxel--highlight-row row)
        cand)
    (get-text-property 0 'tmuxel-group cand)))

(defun tmuxel--align-column-for (cands)
  "Return the column builtin annotations align to for CANDS."
  (+ 4 (cl-loop for c in cands
                maximize (string-width (tmuxel--group c t)))))

;;;; Narrowing and preview (Consult)

(defun tmuxel--narrow-predicate (cand)
  "Consult narrowing predicate for CAND."
  (let ((kind (tmuxel-candidate-kind (if (consp cand) (car cand) cand))))
    (pcase consult--narrow
      (?s (eq kind 'session))
      (?w (eq kind 'window))
      (?p (eq kind 'pane))
      (?e (and (eq kind 'window)
               (let ((w (get-text-property 0 'tmuxel cand)))
                 (tmuxel-buffer-for (tmuxel-window-session-id w)
                                    (tmuxel-window-id w)))))
      (_ t))))

(defvar tmuxel--preview-buffer-name " *tmuxel-preview*"
  "Buffer that previews windows not yet open in Emacs.")

(defface tmuxel-preview-border '((t :inherit shadow))
  "Face of the pane borders drawn in a window preview."
  :group 'tmuxel)

(defun tmuxel--capture (target)
  "Return the visible contents of TARGET's active pane, colors applied."
  (require 'ansi-color)
  (ansi-color-apply
   (condition-case nil
       (tmuxel--call "capture-pane" "-p" "-e" "-t" target)
     (tmuxel-error ""))))

(defun tmuxel--pane-layout (target)
  "Return the panes of TARGET's window as (ID LEFT TOP WIDTH HEIGHT).
Return nil when the window is zoomed, since only its active pane is
then on screen."
  (let (zoomed panes)
    (dolist (line (split-string
                   (tmuxel--call "list-panes" "-t" target "-F"
                                 (tmuxel--format "L" 'pane_id 'pane_left 'pane_top
                                                 'pane_width 'pane_height
                                                 'window_zoomed_flag))
                   "\n" t))
      (pcase-let ((`(,_ ,id ,left ,top ,width ,height ,zoom)
                   (split-string line tmuxel--sep)))
        (when (equal zoom "1") (setq zoomed t))
        (push (list id (string-to-number left) (string-to-number top)
                    (string-to-number width) (string-to-number height))
              panes)))
    (and (not zoomed) (nreverse panes))))

(defun tmuxel--border (n)
  "Return N columns of pane border: a vertical rule when N is 1."
  (propertize (if (= n 1) (tmuxel--glyph "│" "|")
                (apply #'concat (make-list n (tmuxel--glyph "─" "-"))))
              'face 'tmuxel-preview-border))

(defun tmuxel--composite (panes)
  "Lay out the captures of PANES, (ID LEFT TOP WIDTH HEIGHT) lists.
Return the window as tmux draws it: each pane at its place, the gaps
between them filled with borders."
  (let* ((lines (mapcar (lambda (p) (vconcat (split-string (tmuxel--capture (car p))
                                                           "\n")))
                        panes))
         (width (cl-loop for p in panes maximize (+ (nth 1 p) (nth 3 p))))
         (height (cl-loop for p in panes maximize (+ (nth 2 p) (nth 4 p))))
         rows)
    (dotimes (y height)
      (let ((pos 0) parts)
        (cl-loop
         for (p . text) in (cl-sort (cl-mapcar #'cons panes lines) #'<
                                    :key #'cadar)
         for (_ left top w h) = p
         when (and (<= top y) (< y (+ top h)))
         do (when (> left pos) (push (tmuxel--border (- left pos)) parts))
            (let ((row (- y top)))
              (push (truncate-string-to-width
                     (if (< row (length text)) (aref text row) "") w 0 ?\s)
                    parts))
            (setq pos (+ left w)))
        (when (< pos width) (push (tmuxel--border (- width pos)) parts))
        (push (apply #'concat (nreverse parts)) rows)))
    (mapconcat #'identity (nreverse rows) "\n")))

(defun tmuxel--capture-window (target)
  "Return the visible contents of TARGET's window, every pane in place.
TARGET may name a session (its current window) or a window."
  (let ((panes (condition-case nil (tmuxel--pane-layout target)
                 (tmuxel-error nil))))
    (if (cdr panes)
        (tmuxel--composite panes)
      (tmuxel--capture target))))

(defun tmuxel--preview-buffer (cand cache)
  "Return the name of a buffer previewing CAND, memoized in CACHE."
  (let* ((record (get-text-property 0 'tmuxel cand))
         (target (tmuxel-candidate-target cand))
         (window (cond ((tmuxel-window-p record) record)
                       ((tmuxel-pane-p record) nil)
                       (t nil)))
         (open (and window (tmuxel-buffer-for (tmuxel-window-session-id window)
                                               (tmuxel-window-id window)))))
    (if (and open (not (tmuxel-buffer-drift open)))
        (buffer-name open)
      (let ((text (or (gethash target cache)
                      (puthash target (if (tmuxel-pane-p record)
                                          (tmuxel--capture target)
                                        (tmuxel--capture-window target))
                               cache)))
            (buf (get-buffer-create tmuxel--preview-buffer-name)))
        (with-current-buffer buf
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert text)
            (goto-char (point-min))
            (setq-local mode-line-format
                        (list " tmux preview: " (substring-no-properties cand)))
            (setq buffer-read-only t)))
        (buffer-name buf)))))

(defun tmuxel--preview-state ()
  "Return a Consult state function that previews tmux candidates."
  (let ((preview (consult--buffer-preview))
        (cache (make-hash-table :test #'equal)))
    (lambda (action cand)
      (pcase action
        ('preview
         (funcall preview 'preview
                  (and cand (stringp cand) (tmuxel-candidate-target cand)
                       (tmuxel--preview-buffer cand cache))))
        ('exit
         (funcall preview 'exit nil)
         (when-let* ((buf (get-buffer tmuxel--preview-buffer-name)))
           (kill-buffer buf)))
        (_ (funcall preview action cand))))))

;;;; Reading

(defun tmuxel--narrow-keys-for (cands)
  "Return the entries of `tmuxel-narrow-keys' that can narrow CANDS.
A kind key is kept only when CANDS mix kinds and hold that kind; the
in-Emacs key whenever CANDS hold windows."
  (let ((kinds (delete-dups (mapcar #'tmuxel-candidate-kind cands))))
    (seq-filter (lambda (entry)
                  (pcase (car entry)
                    (?s (and (cdr kinds) (memq 'session kinds)))
                    (?w (and (cdr kinds) (memq 'window kinds)))
                    (?p (and (cdr kinds) (memq 'pane kinds)))
                    (?e (memq 'window kinds))
                    (_ t)))
                tmuxel-narrow-keys)))

(defun tmuxel--consult-p ()
  "Return non-nil when Consult can drive the prompt."
  (or (featurep 'consult) (require 'consult nil t)))

(defun tmuxel--table (cands)
  "Return a completion table over CANDS with tmuxel's metadata."
  (let ((sort (unless (eq tmuxel-sort-order 'completion) #'identity)))
    (lambda (string pred action)
      (if (eq action 'metadata)
          `(metadata (category . multi-category)
                     (group-function . tmuxel--group)
                     (annotation-function . tmuxel-annotate)
                     ,@(and sort `((display-sort-function . ,sort)
                                   (cycle-sort-function . ,sort))))
        (complete-with-action action cands string pred)))))

(cl-defun tmuxel-read (prompt &key kinds snap)
  "Read a tmux candidate with PROMPT; return it with its properties.
KINDS limits the candidates (see `tmuxel-candidates'); SNAP defaults
to a fresh snapshot."
  (let* ((snap (or snap (tmuxel-snapshot)))
         (cands (tmuxel-candidates snap kinds))
         (tmuxel--align-column (tmuxel--align-column-for cands))
         (tmuxel--extras (tmuxel--extras-for-prompt)))
    (unless cands
      (user-error (if (tmuxel-snapshot-sessions snap)
                      "Nothing to choose from"
                    "No tmux sessions (is the server running?)")))
    (if (tmuxel--consult-p)
        (consult--read
         cands
         :prompt prompt
         :category 'multi-category
         :sort (eq tmuxel-sort-order 'completion)
         :require-match t
         :group #'tmuxel--group
         :annotate #'tmuxel-annotate
         :lookup #'consult--lookup-member
         :narrow (list :predicate #'tmuxel--narrow-predicate
                       :keys (tmuxel--narrow-keys-for cands))
         :history 'tmuxel-history
         :state (and tmuxel-preview (tmuxel--preview-state)))
      (let ((choice (completing-read prompt (tmuxel--table cands) nil t nil
                                     'tmuxel-history)))
        (car (member choice cands))))))

(defun tmuxel-read-target (prompt &optional kinds)
  "Read a candidate with PROMPT among KINDS; return its canonical target."
  (tmuxel-candidate-target (tmuxel-read prompt :kinds kinds)))

(provide 'tmuxel-read)

;;; tmuxel-read.el ends here
