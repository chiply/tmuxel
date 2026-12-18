;;; tmuxel-annotate.el --- Candidate annotations for tmuxel -*- lexical-binding: t; -*-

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

;; Each candidate kind has a field spec: a list of (STRING WIDTH FACE).
;; With Marginalia loaded, fields render through Marginalia's own
;; truncation, separator and alignment, and the annotators are
;; registered in `marginalia-annotators' per category, so they look
;; like every other Marginalia column and `orderless-annotation' (the
;; `&' / `@' dispatcher) can match them.  Without Marginalia, the same
;; fields render through the builtin `annotation-function', aligned with
;; a :align-to space.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'tmuxel-tmux)
(require 'tmuxel-terminal)
(require 'tmuxel-agent)

(defvar marginalia-annotators)
(defvar marginalia-separator)
(declare-function marginalia--truncate "marginalia" (str width))
(declare-function marginalia--time "marginalia" (time))

(defface tmuxel-annotation '((t :inherit completions-annotations))
  "Face of plain annotation fields."
  :group 'tmuxel)

(defface tmuxel-annotation-flags '((t :inherit bold))
  "Face of window flags and the open-in-Emacs marker."
  :group 'tmuxel)

(defface tmuxel-annotation-command '((t :inherit font-lock-function-name-face))
  "Face of the running command."
  :group 'tmuxel)

(defface tmuxel-annotation-path '((t :inherit completions-annotations))
  "Face of working directories."
  :group 'tmuxel)

(defface tmuxel-annotation-title '((t :inherit font-lock-doc-face))
  "Face of pane titles."
  :group 'tmuxel)

(defface tmuxel-annotation-alert '((t :weight bold))
  "Face of alerts that want attention: a bell, a non-zero exit."
  :group 'tmuxel)

(defface tmuxel-annotation-state '((t :inherit completions-annotations))
  "Face of quiet window states: zoomed, copy mode, last window."
  :group 'tmuxel)

(defface tmuxel-annotation-branch '((t :inherit font-lock-constant-face))
  "Face of the Git branch of a working directory."
  :group 'tmuxel)

(defcustom tmuxel-annotate-full-command t
  "When non-nil, annotate with the foreground command line of a pane.
\\=`npm run dev' instead of tmux's \\=`node': one `ps' run per prompt.
When nil, or when `ps' fails, tmux's command name is shown."
  :group 'tmuxel
  :type 'boolean)

(defcustom tmuxel-annotate-git-branch t
  "When non-nil, annotate with the Git branch of a pane's directory.
The branch is read from the repository's HEAD file, no process run."
  :group 'tmuxel
  :type 'boolean)

(defvar tmuxel--align-column nil
  "Column builtin annotations align to; set while a prompt is open.")

(defvar tmuxel--extras nil
  "Per-prompt annotation data, or nil outside a tmuxel prompt.
A plist: :commands maps a tty to its foreground command line, and
:branches memoizes `tmuxel--git-branch' per directory.")

;;;; Field values

(defun tmuxel--count (n noun)
  "Return N NOUNs, pluralized."
  (let ((n (or n 0)))
    (format "%d %s%s" n noun (if (= n 1) "" "s"))))

(defun tmuxel--age (time)
  "Return epoch TIME as a short relative age."
  (cond ((null time) "")
        ((fboundp 'marginalia--time) (marginalia--time (seconds-to-time time)))
        (t (let ((secs (max 0 (- (float-time) time))))
             (cond ((< secs 60) "now")
                   ((< secs 3600) (format "%dm ago" (/ secs 60)))
                   ((< secs 86400) (format "%dh ago" (/ secs 3600)))
                   (t (format "%dd ago" (/ secs 86400))))))))

;;;; Icons

(defcustom tmuxel-icons
  '((fold-open "▼" "v") (fold-closed "▶" ">") (note "✎" "#")
    (tree-tee "├─" "|-") (tree-end "└─" "`-") (tree-bar "│" "|") (tree-dash "─" "-")
    (gauge-full "━" "=") (gauge-half "╾" "-") (gauge-rest "─" "-")
    (blocked "◆" "!") (failed "✗" "x") (done "✓" "+")
    (bell "⚑" "■" "!") (working "●" "*") (running "●" "*")
    (agent "◇" "∙" "?") (serving "◉" "♦" "@") (activity "•" ".")
    (ok "✓" "+") (idle "○" "-"))
  "The built-in icons: (KIND CANDIDATE...).
The first candidate that keeps its line as high as plain text is
used (see `tmuxel--glyph'); the last should be ASCII.  KIND is a
status kind (`blocked', `failed', `done', `bell', `working',
`running', `agent', `serving', `activity', `ok', `idle'), a fold
marker (`fold-open', `fold-closed'), a piece of the sidebar's tree
\(`tree-tee' and `tree-end', two columns wide, lead to a row with and
without another below it; `tree-bar' and `tree-dash' lengthen them) or
of its gauge (`gauge-full', `gauge-half', `gauge-rest').  Kinds without
an entry, such as `session', get no icon unless `tmuxel-icon-functions'
gives one."
  :type '(alist :key-type symbol :value-type (repeat string))
  :group 'tmuxel)

(defcustom tmuxel-icon-functions nil
  "Functions that give icons, tried in order before `tmuxel-icons'.
Each is called with KIND and OBJECT and returns a string or nil;
the first string is used.  KIND is one of `tmuxel-icons' kinds, with
OBJECT nil, or one of these, with OBJECT what it names:

  `session'  a `tmuxel-session'
  `window'   a `tmuxel-window' (its COMMAND is its active pane's)
  `pane'     a `tmuxel-pane'; also stands for a one-pane window
  `agent-pane' the `tmuxel-pane' a coding agent runs in
  `task'     a subagent or background command: a plist with :kind
             \"agent\" or \"bash\" (see `tmuxel-sidebar-tasks')
  `sessions', `windows', `panes' nil; stands before their number in
             the sidebar's tmux heading, which has letters without it

A function that knows nothing of KIND returns nil.  This is the place
for an icon font: with nothing here, tmuxel draws only `tmuxel-icons'.
An error in a function counts as nil."
  :type 'hook
  :group 'tmuxel)

(defun tmuxel-icon (kind &optional object)
  "Return the icon of KIND for OBJECT, a fresh string, or nil.
See `tmuxel-icon-functions' and `tmuxel-icons'."
  (when-let* ((icon (or (seq-some (lambda (f) (ignore-errors (funcall f kind object)))
                                  tmuxel-icon-functions)
                        (when-let* ((candidates (cdr (assq kind tmuxel-icons))))
                          (apply #'tmuxel--glyph candidates))))
              ((not (string-empty-p icon))))
    (tmuxel--steady (copy-sequence icon))))

(defun tmuxel--icon-prefix (kind object)
  "Return the icon of KIND for OBJECT and a space, or \"\" without one."
  (if-let* ((icon (tmuxel-icon kind object))) (concat icon " ") ""))

;;;; Glyphs

(defvar tmuxel--glyph-cache (make-hash-table :test #'equal)
  "Memo of `tmuxel--glyph', keyed on the default font and the candidates.")

(defvar tmuxel--remapping nil
  "The `face-remapping-alist' of the buffer glyphs are measured for.
A buffer can have a font and a size of its own.")

(defun tmuxel--font-key ()
  "Return what the measure of a glyph depends on, as a memo key."
  (list (face-font 'default) tmuxel--remapping
        (and tmuxel--remapping
             (mapcar (lambda (spec)
                       (and (symbolp spec) (facep spec)
                            (list (face-attribute spec :family nil t)
                                  (face-attribute spec :height nil t)
                                  (face-attribute spec :fontset nil t))))
                     (ensure-list (cdr (assq 'default tmuxel--remapping)))))))

(defun tmuxel--glyph-native-p (glyph)
  "Return non-nil if a line with GLYPH is no taller than plain text.
Measured, in the default and the bold face: the selected row of a
completion UI is usually bold, and a glyph the bold font lacks falls
back to another font whose taller line makes the row jump.  Asking
whether the default font draws GLYPH would turn down the many symbols
and icons a fallback font draws at the same height."
  (let ((line (tmuxel--line-height "a")))
    (cl-every (lambda (face)
                (<= (tmuxel--line-height (propertize glyph 'face face)) line))
              '(default bold))))

(defun tmuxel--glyph (&rest candidates)
  "Return the first of CANDIDATES the frame's own font draws.
Glyphs from fallback fonts change the line height of the row they
are on, so a list keeps a steady height only with native glyphs.
The last candidate should be plain ASCII.  On a text terminal,
where every row is one cell high, the first candidate is used."
  (if (not (display-graphic-p))
      (car candidates)
    (let ((key (cons (tmuxel--font-key) candidates)))
      (with-memoization (gethash key tmuxel--glyph-cache)
        (or (seq-find #'tmuxel--glyph-native-p candidates)
            (car (last candidates)))))))

(defvar tmuxel--steady-cache (make-hash-table :test #'equal)
  "Memo of `tmuxel--steady-face', keyed on the default font and a char.")

(defun tmuxel--line-height (string)
  "Return the pixel height of the line STRING lays out to."
  (with-temp-buffer
    (setq-local face-remapping-alist (copy-tree tmuxel--remapping))
    (insert string)
    (cdr (buffer-text-pixel-size nil (selected-window)))))

(defun tmuxel--steady-face (ch)
  "Return a face that stops CH from changing its row's height, or nil.
A char the frame's font lacks is drawn by a fallback font, and the
bold of the selected row can pick a different, taller fallback.  The
face pins CH's weight and slant to the default's, and shrinks it
when even that font is taller than a line of plain text."
  (let ((key (cons (tmuxel--font-key) ch)))
    (with-memoization (gethash key tmuxel--steady-cache)
      (unless (tmuxel--glyph-native-p (string ch))
        (let* ((line (tmuxel--line-height "a"))
               (face `(:weight ,(face-attribute 'default :weight)
                       :slant normal))
               (scale 1.0))
          (while (and (> scale 0.5)
                      (> (tmuxel--line-height
                          (propertize (string ch) 'face
                                      (list (if (< scale 1.0)
                                                `(:height ,scale ,@face)
                                              face)
                                            'bold)))
                         line))
            (setq scale (- scale 0.1)))
          (if (< scale 1.0) `(:height ,scale ,@face) face))))))

(defun tmuxel--steady (string)
  "Return STRING with every fallback-font char held to the line height.
Text from tmux (window names, pane titles, paths) can carry symbols
and icons the frame's font lacks; see `tmuxel--steady-face'."
  (when (and string (display-graphic-p)
             (string-match-p "[^[:ascii:]]" string))
    (dotimes (i (length string))
      (let ((ch (aref string i)))
        (when-let* (((>= ch 128))
                    (face (tmuxel--steady-face ch)))
          (add-face-text-property i (1+ i) face nil string)))))
  string)

(defun tmuxel--open-glyph ()
  "Return the marker of windows that have a tmuxel buffer."
  (tmuxel--glyph "●" "◆" "*"))

(defun tmuxel--tty-key (tty)
  "Return TTY as `ps' prints it: without the /dev/ prefix."
  (string-remove-prefix "/dev/" tty))

(defun tmuxel--parse-ps (lines)
  "Map each tty in `ps' LINES to its foreground command line.
LINES hold pid, pgid, tpgid, tty and args.  The foreground process
group of a tty is its tpgid; its leader (pid = pgid) names it, so a
pipeline shows as its first command."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (line lines)
      (when (string-match "\\` *\\([0-9]+\\) +\\([0-9]+\\) +\\(-?[0-9]+\\) +\\([^ ]+\\) +\\(.*?\\) *\\'"
                          line)
        (let ((pid (match-string 1 line)) (pgid (match-string 2 line))
              (tpgid (match-string 3 line)) (tty (match-string 4 line))
              (args (match-string 5 line)))
          (when (equal pgid tpgid)
            (if (equal pid pgid)
                (puthash tty args table)
              (unless (gethash tty table) (puthash tty args table)))))))
    table))

(defun tmuxel--foreground-commands ()
  "Return a table of tty to foreground command line, or nil."
  (when-let* ((lines (ignore-errors
                       (process-lines "ps" "-A" "-o" "pid=,pgid=,tpgid=,tty=,args="))))
    (tmuxel--parse-ps lines)))

(defun tmuxel--shorten-command (args)
  "Return command line ARGS with its program as a bare name.
A login shell's leading dash goes too: \\=`-/bin/zsh' is \\=`zsh'."
  (if (string-match "\\`-?\\([^ ]+\\)\\(.*\\)\\'" args)
      (concat (file-name-nondirectory (match-string 1 args)) (match-string 2 args))
    args))

(defun tmuxel--command (tty name)
  "Return the command line in the foreground on TTY, else NAME."
  (or (and tmuxel-annotate-full-command tty
           (when-let* ((table (plist-get tmuxel--extras :commands))
                       (args (gethash (tmuxel--tty-key tty) table)))
             (tmuxel--shorten-command args)))
      name ""))

(defun tmuxel--read-git-head (dir)
  "Return the branch checked out in the repository holding DIR, or nil.
A detached HEAD shows as its abbreviated commit."
  (when-let* ((root (locate-dominating-file dir ".git")))
    (let* ((dotgit (expand-file-name ".git" root))
           (gitdir (if (file-directory-p dotgit)
                       dotgit
                     ;; A worktree or submodule: .git names the real dir.
                     (with-temp-buffer
                       (insert-file-contents dotgit)
                       (and (re-search-forward "^gitdir: *\\(.+\\)$" nil t)
                            (expand-file-name (match-string 1) root)))))
           (head (and gitdir (expand-file-name "HEAD" gitdir))))
      (when (and head (file-readable-p head))
        (with-temp-buffer
          (insert-file-contents head)
          (cond ((looking-at "ref: refs/heads/\\(.+\\)$") (match-string 1))
                ((looking-at "\\([0-9a-f]\\{7\\}\\)") (match-string 1))))))))

(defun tmuxel--git-branch (dir)
  "Return the Git branch of DIR, memoized for the prompt, or \"\"."
  (or (and tmuxel-annotate-git-branch dir (not (string-empty-p dir))
           (let ((memo (plist-get tmuxel--extras :branches)))
             (if memo
                 (with-memoization (gethash dir memo)
                   (ignore-errors (tmuxel--read-git-head dir)))
               (ignore-errors (tmuxel--read-git-head dir)))))
      ""))

(defun tmuxel--extras-for-prompt ()
  "Return fresh `tmuxel--extras' for one prompt."
  (list :commands (and tmuxel-annotate-full-command (tmuxel--foreground-commands))
        :branches (make-hash-table :test #'equal)))

(defun tmuxel--words (words)
  "Join WORDS, (TEXT . FACE) pairs, into one propertized string."
  (mapconcat (lambda (w) (propertize (car w) 'face (cdr w))) words " "))

(defun tmuxel--exit-word (status)
  "Return the state word of a dead pane that exited with STATUS."
  (if (and status (/= status 0))
      (cons (format "exited %d" status) 'tmuxel-annotation-alert)
    (cons "exited" 'tmuxel-annotation-state)))

(defun tmuxel--window-state (w)
  "Return what wants attention in window W, then its quieter states.
The most urgent agent state of its panes first (see `tmuxel-agent'),
then alerts (bell, a failed exit), activity and silence, then the
modes that are easy to forget are on (synchronized panes, copy mode,
zoom), then whether W was the session's last window."
  (tmuxel--words
   (delq nil
         (list (tmuxel-agent-word (tmuxel-agent-window-state w))
               (and (tmuxel-window-bell w) '("bell" . tmuxel-annotation-alert))
               (and (tmuxel-window-dead w) (tmuxel--exit-word (tmuxel-window-dead-status w)))
               (and (tmuxel-window-activity-flag w) '("activity" . tmuxel-annotation-flags))
               (and (tmuxel-window-silence w) '("silent" . tmuxel-annotation-flags))
               (and (tmuxel-window-synced w) '("synced" . tmuxel-annotation-flags))
               (and (tmuxel-window-in-mode w)
                    (cons (tmuxel--mode-word (tmuxel-window-mode w)) 'tmuxel-annotation-state))
               (and (tmuxel-window-zoomed w) '("zoomed" . tmuxel-annotation-state))
               (and (tmuxel-window-last w) '("last" . tmuxel-annotation-state))))))

(defun tmuxel--pane-state (p)
  "Return the states of pane P.
Its agent, a dead pane's exit, its mode and whether it floats."
  (tmuxel--words
   (delq nil
         (list (tmuxel-agent-word (tmuxel-pane-agent p))
               (and (tmuxel-pane-dead p) (tmuxel--exit-word (tmuxel-pane-dead-status p)))
               (and (tmuxel-pane-in-mode p)
                    (cons (tmuxel--mode-word (tmuxel-pane-mode p)) 'tmuxel-annotation-state))
               (and (tmuxel-pane-floating p) '("floating" . tmuxel-annotation-state))))))

(defun tmuxel--mode-word (mode)
  "The word for a pane in tmux MODE (copy-mode, view-mode...)."
  (if (and mode (string-suffix-p "-mode" mode))
      (concat (substring mode 0 -5) " mode")
    "copy mode"))

(defun tmuxel--open-field (session-id window-id)
  "Return the open-in-Emacs field of SESSION-ID:WINDOW-ID.
A buffer that drifted to another window shows an arrow, and what it
shows instead as its tooltip: picking the row brings it back home."
  (let ((buf (tmuxel-buffer-for session-id window-id)))
    (cond ((null buf) "")
          ((tmuxel-buffer-drift buf)
           (propertize (concat (tmuxel--open-glyph) (tmuxel--glyph "→" ">"))
                       'help-echo (format "Shows %s; picking it brings it home"
                                          (tmuxel-buffer-drift buf))))
          (t (tmuxel--open-glyph)))))

(defun tmuxel--session-fields (s)
  "Return the field spec of session record S."
  (let ((open (seq-count (lambda (b) (equal (car (buffer-local-value
                                                    'tmuxel--home b))
                                              (tmuxel-session-id s)))
                         (tmuxel-buffers))))
    `((,(tmuxel--count (tmuxel-session-windows s) "window") 10 tmuxel-annotation)
      (,(if (> (or (tmuxel-session-attached s) 0) 0) "(attached)" "") 10
       tmuxel-annotation-flags)
      (,(if (> open 0) (format "%s %d" (tmuxel--open-glyph) open) "") 4 tmuxel-annotation-flags)
      (,(tmuxel--age (tmuxel-session-activity s)) 12 tmuxel-annotation))))

(defun tmuxel--window-fields (w)
  "Return the field spec of window record W."
  `((,(tmuxel--open-field (tmuxel-window-session-id w) (tmuxel-window-id w))
     2 tmuxel-annotation-flags)
    (,(tmuxel--window-state w) 14 nil)
    (,(tmuxel--count (tmuxel-window-panes w) "pane") 7 tmuxel-annotation)
    (,(tmuxel--command (tmuxel-window-tty w) (tmuxel-window-command w)) 24
     tmuxel-annotation-command)
    (,(abbreviate-file-name (or (tmuxel-window-path w) "")) 22 tmuxel-annotation-path)
    (,(tmuxel--git-branch (tmuxel-window-path w)) 14 tmuxel-annotation-branch)
    ;; A single pane's title is already in the row, as in choose-tree.
    (,(if (eql (tmuxel-window-panes w) 1) ""
        (tmuxel--title (tmuxel-window-title w) (tmuxel-window-host w)))
     18 tmuxel-annotation-title)
    (,(tmuxel--age (tmuxel-window-activity w)) 12 tmuxel-annotation)))

(defun tmuxel--pane-fields (p)
  "Return the field spec of pane record P."
  `((,(if (tmuxel-pane-active p) "*" "") 1 tmuxel-annotation-flags)
    (,(tmuxel--pane-state p) 12 nil)
    (,(tmuxel--command (tmuxel-pane-tty p) (tmuxel-pane-command p)) 24
     tmuxel-annotation-command)
    (,(abbreviate-file-name (or (tmuxel-pane-path p) "")) 22 tmuxel-annotation-path)
    (,(tmuxel--git-branch (tmuxel-pane-path p)) 14 tmuxel-annotation-branch)
    (,(tmuxel--title (tmuxel-pane-title p) (tmuxel-pane-host p)) 24
     tmuxel-annotation-title)
    (,(format "%sx%s" (tmuxel-pane-width p) (tmuxel-pane-height p)) 9
     tmuxel-annotation)
    (,(if (tmuxel-pane-pid p) (format "pid %d" (tmuxel-pane-pid p)) "") 10
     tmuxel-annotation)))

(defun tmuxel--fields (record)
  "Return the field spec of RECORD."
  (cond ((tmuxel-session-p record) (tmuxel--session-fields record))
        ((tmuxel-window-p record) (tmuxel--window-fields record))
        ((tmuxel-pane-p record) (tmuxel--pane-fields record))))

;;;; Rendering

(defun tmuxel--pad (str width)
  "Truncate or pad STR to WIDTH columns."
  (truncate-string-to-width str width 0 ?\s (tmuxel--glyph "…" "...")))

(defun tmuxel--face (str face)
  "Return STR in FACE, or STR unchanged when FACE is nil."
  (if face (propertize str 'face face) str))

(defun tmuxel--render (fields marginalia)
  "Render FIELDS, through Marginalia's helpers when MARGINALIA is non-nil."
  (tmuxel--steady
   (if marginalia
      (apply #'concat
             ;; Marginalia aligns on the widest candidate string, but the
             ;; rows on screen are the wider tree rows of the group
             ;; function: inside `tmuxel-read', align on those instead.
             (if tmuxel--align-column
                 (propertize " " 'display `(space :align-to (+ left ,tmuxel--align-column)))
               (propertize " " 'marginalia--align t))
             (mapcan (lambda (f)
                       (list marginalia-separator
                             (tmuxel--face (marginalia--truncate
                                            (tmuxel--pad (nth 0 f) (nth 1 f))
                                            (nth 1 f))
                                           (nth 2 f))))
                     fields))
    (concat (propertize " " 'display `(space :align-to ,(or tmuxel--align-column 40)))
            (mapconcat (lambda (f) (tmuxel--face (tmuxel--pad (nth 0 f) (nth 1 f))
                                                 (nth 2 f)))
                       fields "  ")))))

(defun tmuxel--record-of (cand)
  "Return the record carried by CAND or its multi-category target."
  (or (get-text-property 0 'tmuxel cand)
      (when-let* ((mc (get-text-property 0 'multi-category cand)))
        (get-text-property 0 'tmuxel (cdr mc)))))

(defun tmuxel--annotate (cand marginalia)
  "Annotate CAND, through Marginalia's helpers when MARGINALIA is non-nil.
Outside `tmuxel-read', such as in a `consult-buffer' source, the
prompt's extras (full command lines) come from CAND itself."
  (when-let* ((record (tmuxel--record-of cand)))
    (let ((tmuxel--extras (or tmuxel--extras
                              (get-text-property 0 'tmuxel-extras cand))))
      (tmuxel--render (tmuxel--fields record) marginalia))))

(defun tmuxel-annotate (cand)
  "Builtin annotation function: annotate CAND."
  (tmuxel--annotate cand nil))

(defun tmuxel-marginalia-annotate (cand)
  "Marginalia annotator for tmuxel categories: annotate CAND."
  (tmuxel--annotate cand t))

;;;; Marginalia registration

(defconst tmuxel--marginalia-entries
  '((tmuxel-session tmuxel-marginalia-annotate builtin none)
    (tmuxel-window tmuxel-marginalia-annotate builtin none)
    (tmuxel-pane tmuxel-marginalia-annotate builtin none))
  "Entries tmuxel adds to `marginalia-annotators'.")

(defun tmuxel--setup-marginalia ()
  "Register tmuxel annotators with Marginalia, once it is loaded."
  (with-eval-after-load 'marginalia
    (dolist (entry tmuxel--marginalia-entries)
      (add-to-list 'marginalia-annotators entry))))

(defun tmuxel--teardown-marginalia ()
  "Remove tmuxel annotators from Marginalia."
  (when (boundp 'marginalia-annotators)
    (dolist (entry tmuxel--marginalia-entries)
      (setq marginalia-annotators (delete entry marginalia-annotators)))))

(provide 'tmuxel-annotate)

;;; tmuxel-annotate.el ends here
