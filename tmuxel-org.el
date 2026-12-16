;;; tmuxel-org.el --- A pane's text in an Org buffer -*- lexical-binding: t; -*-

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

;; A terminal buffer shows one screen of text that its program has
;; already wrapped and indented.  `tmuxel-to-org' puts all of a pane's
;; text in an ordinary, editable Org buffer, with point where it was in
;; the terminal, however far back you had scrolled.  The same command
;; there goes back to the terminal.
;;
;; For a coding agent that publishes its transcript in the pane option
;; `@agent_transcript' (Claude Code's JSON lines), the text is what the
;; agent wrote, not what the terminal made of it: whole paragraphs, real
;; lists, tables and code blocks, all the way back to the start.  Each
;; prompt of yours is a heading; tool calls and their output are in
;; folded drawers.
;;
;; Any other pane gives its history, with the lines tmux wrapped joined.
;; An agent without a transcript wraps its own lines: those are joined
;; too where the next word would not have fitted.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'tmuxel-tmux)
(require 'tmuxel-terminal)
(require 'tmuxel-read)
(require 'tmuxel-sidebar)
(require 'tmuxel-transcript)

(defvar org-inhibit-startup)
(declare-function org-mode "org" ())
(declare-function org-escape-code-in-string "org-src" (s))
(declare-function org-fold-hide-drawer-all "org-fold" ())
(declare-function org-fold-show-context "org-fold" (&optional key))
(declare-function org-fold-show-set-visibility "org-fold" (detail))

(defgroup tmuxel-org nil
  "A pane's text in an Org buffer."
  :group 'tmuxel
  :prefix "tmuxel-org-")

(defcustom tmuxel-org-tool-lines 200
  "Longest tool call or output to show whole, in lines; nil for no limit.
Of a longer one the first lines are shown, and how many are left out.
With 0 tool calls are left out altogether."
  :type '(choice (const :tag "No limit" nil) natnum))

(defcustom tmuxel-org-display-action '((display-buffer-same-window))
  "Where the Org buffer is shown: an action for `display-buffer'."
  :type 'sexp)

(defconst tmuxel-agent-transcript-option "@agent_transcript"
  "The pane user option naming the transcript of the agent in the pane.
Claude Code's is the transcript_path that its hooks are given.")

(defvar-local tmuxel-org--target nil
  "Target of the tmux window this Org buffer was made from.")

;;;; Markdown to Org

(defun tmuxel-org--inline-code (markup)
  "Return MARKUP, Markdown's inline code, as Org's."
  (string-match "\\`\\(`+\\)\\(\\(?:.\\|\n\\)*\\)\\1\\'" markup)
  (let* ((code (match-string 2 markup))
         ;; `` `a` ``: the spaces only keep the backquotes apart.
         (code (if (string-match "\\` \\(.*[^ ].*\\) \\'" code) (match-string 1 code) code)))
    (cond ((not (string-search "~" code)) (concat "~" code "~"))
          ((not (string-search "=" code)) (concat "=" code "="))
          (t markup))))

(defun tmuxel-org--inline-link (markup)
  "Return MARKUP, a Markdown link or image, as Org's."
  (string-match "\\`!?\\[\\([^]]+\\)\\](<?\\([^> )]*\\)" markup)
  (let* ((text (match-string 1 markup))
         (url (match-string 2 markup))
         (url (if (string-match-p "\\`\\(?:[a-z][a-z0-9+.-]*:\\|#\\)" url) url
                (concat "file:" url))))
    (if (equal text url) (format "[[%s]]" url) (format "[[%s][%s]]" url text))))

(defun tmuxel-org--inline (line)
  "Return LINE of Markdown with its inline markup as Org's."
  (let ((kept nil))
    (cl-labels ((keep (text)
                  (push text kept)
                  (format "\0%d\0" (1- (length kept))))
                (swap (regexp function)
                  (setq line (replace-regexp-in-string
                              regexp (lambda (m) (save-match-data (funcall function m)))
                              line t t))))
      ;; Code first, then addresses: nothing in them is markup.
      (swap "\\(`+\\)[^`\n]\\(?:.*?[^`\n]\\)??\\1"
            (lambda (m) (keep (tmuxel-org--inline-code m))))
      (swap "!?\\[[^]\n]+\\](\\(?:<[^>\n]+>\\|[^) \n]+\\)\\(?: \"[^\"\n]*\"\\)?)"
            (lambda (m) (keep (tmuxel-org--inline-link m))))
      (swap "https?://[^][ \t\n<>()]+" #'keep)
      (swap "\\*\\*[^* \n]\\(?:.*?[^ \n]\\)??\\*\\*"
            (lambda (m) (concat (keep "*") (substring m 2 -2) (keep "*"))))
      (swap "~~[^~\n]+~~" (lambda (m) (concat "+" (substring m 2 -2) "+")))
      (setq line (replace-regexp-in-string
                  (concat "\\(^\\|[^*[:alnum:]]\\)\\*\\([^* \n]\\(?:[^*\n]*[^* \n]\\)?\\)"
                          "\\*\\([^*[:alnum:]]\\|$\\)")
                  "\\1/\\2/\\3" line))
      ;; What was kept can hold something kept before it.
      (let ((kept (vconcat (reverse kept))))
        (while (string-match "\0\\([0-9]+\\)\0" line)
          (setq line (replace-match
                      (aref kept (string-to-number (match-string 1 line))) t t line))))
      line)))

(defun tmuxel-org--from-markdown (text &optional level)
  "Return Markdown TEXT as Org, its headings below a heading of LEVEL."
  (let ((stars (make-string (or level 1) ?*)) fence quote out)
    (dolist (line (split-string text "\n"))
      (if fence
          (if (string-match-p (format "\\`[ \t]*%s+[ \t]*\\'" (regexp-quote (car fence))) line)
              (progn (push (cdr fence) out) (setq fence nil))
            (push (org-escape-code-in-string line) out))
        (when (and quote (not (string-prefix-p ">" line)))
          (push "#+end_quote" out)
          (setq quote nil))
        (push
         (cond
          ((string-match "\\`\\([ \t]*\\)\\(```+\\|~~~+\\)[ \t]*\\([^` \t]*\\)" line)
           (let ((pad (match-string 1 line)) (lang (match-string 3 line)))
             (setq fence (cons (match-string 2 line)
                               (concat pad (if (string-empty-p lang) "#+end_example"
                                             "#+end_src"))))
             (concat pad (if (string-empty-p lang) "#+begin_example"
                           (concat "#+begin_src " lang)))))
          ((string-match "\\`\\(#+\\)[ \t]+\\(.*?\\)[ \t#]*\\'" line)
           (let ((title (match-string 2 line))
                 (depth (- (match-end 1) (match-beginning 1))))
             (concat stars (make-string depth ?*) " " (tmuxel-org--inline title))))
          ((string-match-p "\\`[ \t]*|[ \t]*:?-[-:| \t]*\\'" line)
           (let ((cells (split-string (string-trim line "[ \t|]+" "[ \t|]+") "|")))
             (concat "|" (mapconcat (lambda (_) "---") cells "+") "|")))
          ((string-match-p "\\`[ \t]*\\(?:-[ \t]*\\)\\{3,\\}\\'\\|\\`\\(?:\\*[ \t]*\\)\\{3,\\}\\'" line)
           "-----")
          ((string-match "\\`>[ \t]?" line)
           (let ((body (tmuxel-org--inline (substring line (match-end 0)))))
             (if quote body
               (setq quote t)
               (concat "#+begin_quote\n" body))))
          ;; A star in the first column would be a heading.
          ((string-match "\\`\\([ \t]*\\)[*+]\\([ \t]+\\)" line)
           (concat (match-string 1 line) "-" (match-string 2 line)
                   (tmuxel-org--inline (substring line (match-end 0)))))
          (t (tmuxel-org--inline line)))
         out)))
    (when fence (push (cdr fence) out))
    (when quote (push "#+end_quote" out))
    (string-join (nreverse out) "\n")))

;;;; An agent's transcript

(defun tmuxel-org--transcript (pane)
  "Return the transcript file of the agent in PANE, an id, or nil."
  (let* ((option (lambda (name)
                   (tmuxel--nonempty
                    (string-trim (tmuxel--call "show-options" "-pqv" "-t" pane name)))))
         (file (funcall option tmuxel-agent-transcript-option)))
    (if (and file (file-readable-p file)) file
      ;; Claude Code names both its transcript and its hook's task log
      ;; after the session.
      (when-let* ((tasks (funcall option "@agent_tasks")))
        (car (file-expand-wildcards
              (expand-file-name (concat "projects/*/" (file-name-nondirectory tasks))
                                (or (getenv "CLAUDE_CONFIG_DIR") "~/.claude"))))))))

(defun tmuxel-org--entries (file)
  "Return the messages in transcript FILE, plists, oldest first."
  (with-temp-buffer
    (insert-file-contents file)
    (let (entries)
      (while (not (eobp))
        ;; Most of the file is something else, some of it very long.
        (when (save-excursion
                (re-search-forward "\"type\":\"\\(?:user\\|assistant\\)\"" (line-end-position) t))
          (let ((entry (ignore-errors
                         (json-parse-buffer :object-type 'plist :array-type 'list
                                            :null-object nil :false-object nil))))
            (when (and (member (plist-get entry :type) '("user" "assistant"))
                       (not (plist-get entry :isSidechain))
                       (not (plist-get entry :isMeta))
                       (not (plist-get entry :isCompactSummary)))
              (push entry entries))))
        (forward-line 1))
      (nreverse entries))))

(defun tmuxel-org--prompt (text)
  "Return what you typed in the prompt TEXT, or nil when it was not you."
  (let ((text (replace-regexp-in-string
               "<system-reminder>\\(?:.\\|\n\\)*?</system-reminder>" "" text)))
    (cond
     ((string-match "<command-name>\\([^<]*\\)</command-name>" text)
      (let ((name (match-string 1 text)))
        (string-trim (concat name " "
                             (if (string-match "<command-args>\\([^<]*\\)" text)
                                 (match-string 1 text)
                               "")))))
     ((string-match-p "\\`[ \t\n]*<\\(?:local-command\\|task-notification\\|bash-\\)" text) nil)
     (t (tmuxel--nonempty
         (string-trim (replace-regexp-in-string "</?pasted_content[^>]*>" "" text)))))))

(defun tmuxel-org--clip (text)
  "Return TEXT within `tmuxel-org-tool-lines'."
  (let* ((lines (split-string (string-trim-right text) "\n"))
         (more (- (length lines) (or tmuxel-org-tool-lines (length lines)))))
    (if (<= more 0) (string-join lines "\n")
      (concat (string-join (seq-take lines tmuxel-org-tool-lines) "\n")
              (format "\n… %d more lines" more)))))

(defun tmuxel-org--block (kind text)
  "Return TEXT in an Org block of KIND, such as \"src sh\"."
  (concat "#+begin_" kind "\n"
          ;; In a drawer, its end is something to escape as well.
          (replace-regexp-in-string "^\\([ \t]*\\)\\(:end:\\)" "\\1,\\2"
                                    (org-escape-code-in-string (tmuxel-org--clip text)))
          "\n#+end_" (car (split-string kind)) "\n"))

(defun tmuxel-org--tool (block results)
  "Return the drawer of tool call BLOCK, its output from the table RESULTS."
  (let* ((input (plist-get block :input))
         (command (plist-get input :command))
         (result (gethash (plist-get block :id) results)))
    (concat ":" (replace-regexp-in-string "[^[:alnum:]_-]" "_" (plist-get block :name)) ":\n"
            (if-let* ((desc (plist-get input :description))
                      ((stringp desc)))
                (concat desc "\n") "")
            (if (stringp command) (tmuxel-org--block "src sh" command)
              (tmuxel-org--block
               "example"
               (cl-loop for (key value) on input by #'cddr
                        unless (eq key :description)
                        concat (format "%s: %s\n" (substring (symbol-name key) 1) value))))
            (if (and result (not (string-blank-p result)))
                (tmuxel-org--block "example" result)
              "")
            ":END:")))

(defun tmuxel-org--insert-transcript (file)
  "Insert the conversation in transcript FILE."
  (let ((entries (tmuxel-org--entries file))
        (results (make-hash-table :test #'equal)))
    (dolist (entry entries)
      (let ((content (plist-get (plist-get entry :message) :content)))
        (when (consp content)
          (dolist (block content)
            (when (equal (plist-get block :type) "tool_result")
              (puthash (plist-get block :tool_use_id)
                       (tmuxel-transcript--result-text (plist-get block :content)) results))))))
    (dolist (entry entries)
      (let* ((content (plist-get (plist-get entry :message) :content))
             (blocks (if (stringp content) (list (list :type "text" :text content)) content))
             (you (equal (plist-get entry :type) "user")))
        (dolist (block blocks)
          (pcase (plist-get block :type)
            ("text"
             (when-let* ((text (if you (tmuxel-org--prompt (plist-get block :text))
                                 (tmuxel--nonempty (string-trim (plist-get block :text))))))
               (if (not you)
                   (insert (tmuxel-org--from-markdown text) "\n\n")
                 (let* ((lines (split-string text "\n"))
                        (short (truncate-string-to-width (string-trim (car lines))
                                                         72 nil nil "…")))
                   (insert "* " short "\n")
                   ;; All of it below, unless the heading is all of it.
                   (unless (equal short text)
                     (insert (tmuxel-org--from-markdown text) "\n"))
                   (insert "\n")))))
            ("tool_use"
             (unless (eql tmuxel-org-tool-lines 0)
               (insert (propertize (tmuxel-org--tool block results) 'tmuxel-org-tool t)
                       "\n\n")))))))))

;;;; Any other pane

(defun tmuxel-org--unwrap (lines width)
  "Return LINES joined where a program WIDTH columns wide had wrapped them.
That is where the first word of the next line would not have fitted.  A
list item, a blank line or another indentation starts a new line; the
indentation all share goes."
  (let* ((item "[ \t]*\\(?:[-*•⏺●◦❯>]\\|[0-9]+[.)]\\)[ \t]+")
         (indent (lambda (line) (string-match "[^ \t]\\|\\'" line)))
         (text-at (lambda (line) (if (string-match (concat "\\`" item) line) (match-end 0)
                                   (funcall indent line))))
         (shared (apply #'min 80 (mapcar indent (seq-remove #'string-blank-p lines))))
         out previous column)
    (dolist (line lines)
      (let ((line (string-trim-right line)))
        (if (and previous
                 (not (string-blank-p line))
                 (not (string-match-p (concat "\\`" item) line))
                 ;; Boxes and tables keep their lines.
                 (not (string-match-p "[│┃┌├└─|]" line))
                 (= column (funcall indent line))
                 (> (+ (string-width previous) 1
                       (string-width (car (split-string (string-trim-left line)))))
                    (- width 5)))
            (setcar out (concat (car out) " " (string-trim-left line)))
          (push line out)
          (setq column (funcall text-at line)))
        (setq previous (unless (string-blank-p line) line))))
    (mapcar (lambda (line) (substring line (min shared (funcall indent line))))
            (nreverse out))))

(defun tmuxel-org--insert-screen (pane width agent)
  "Insert the history of PANE, an id, WIDTH columns wide.
AGENT non-nil says that its program wraps lines itself."
  (let ((text (string-trim-right
               (tmuxel--call "capture-pane" "-p" "-J" "-S" "-" "-t" pane))))
    (if agent
        (insert (replace-regexp-in-string
                 ;; Not a heading.
                 "^\\*+ " ",\\&"
                 (string-join (tmuxel-org--unwrap (split-string text "\n") width) "\n"))
                "\n")
      (insert "#+begin_example\n"
              (org-escape-code-in-string
               ;; tmux pads the lines it joins.
               (replace-regexp-in-string "[ \t]+$" "" text))
              "\n#+end_example\n"))))

;;;; From a place on the screen to the same place in the text

(defun tmuxel-org--spot (pane)
  "Return where point is in the history of PANE, a plist, or nil.
:lines is that history and :line and :column the place in it; :row is the
line of the window that point is on."
  (when (and (bound-and-true-p tmuxel--home) (get-buffer-window))
    (pcase-let* ((`(,status ,position ,window-height ,top ,left ,height ,history ,scroll)
                  (split-string
                   (string-trim-right
                    (tmuxel--call "display-message" "-p" "-t" pane
                                  (string-join
                                   '("#{status}" "#{status-position}" "#{window_height}"
                                     "#{pane_top}" "#{pane_left}" "#{pane_height}"
                                     "#{history_size}" "#{scroll_position}")
                                   "\t")))
                   "\t"))
                 (status (pcase status ("off" 0) ("on" 1) (n (string-to-number n))))
                 (rows (+ status (string-to-number window-height)))
                 (above (max 0 (- (line-number-at-pos (point-max)) rows)))
                 (row (- (line-number-at-pos) 1 above
                         (if (equal position "top") status 0)
                         (string-to-number top)))
                 (row (max 0 (min row (1- (string-to-number height))))))
      (list :lines (split-string (tmuxel--call "capture-pane" "-p" "-S" "-" "-t" pane) "\n")
            :line (+ (string-to-number history) (- (string-to-number (or scroll "0"))) row)
            :column (max 0 (- (current-column) (string-to-number left)))
            :row (count-screen-lines (window-start) (line-beginning-position))))))

(defun tmuxel-org--letters (string)
  "Return the letters and digits of STRING, all that wrapping and markup keep."
  (replace-regexp-in-string "[^[:alnum:]]+" "" string))

(defun tmuxel-org--regexp (letters)
  "Return a regexp for LETTERS, whatever else is between them."
  (mapconcat (lambda (c) (regexp-quote (string c))) letters "[^[:alnum:]]*"))

(defun tmuxel-org--match (regexp below tools)
  "Return where REGEXP matches with as many matches after it as in BELOW.
BELOW is the lines under the one it came from.  Matches in the output of
tools count only with TOOLS non-nil."
  (let ((later (with-temp-buffer
                 (seq-doseq (line below) (insert line "\n"))
                 (how-many regexp (point-min) (point-max))))
        found)
    (save-excursion
      (goto-char (point-max))
      (while (and (>= later 0) (re-search-backward regexp nil t))
        (when (or tools (not (get-text-property (point) 'tmuxel-org-tool)))
          (setq found (point) later (1- later)))))
    found))

(defun tmuxel-org--find (lines line column)
  "Go to the text that is at LINE and COLUMN of LINES, as well as can be.
Where the same text is there more than once, the right one is found by
counting from the end; one quoted in a tool's output is the last choice.
Text that is not in this buffer, such as a
program's own decoration, gives way to the nearest above it that is."
  (let* ((lines (vconcat lines))
         (line (min line (1- (length lines))))
         (case-fold-search nil)
         (try line) found)
    (while (and (not found) (>= try 0) (> try (- line 400)))
      ;; Something to go by starts on this line.
      (unless (string-empty-p (tmuxel-org--letters (aref lines try)))
        (let ((letters (tmuxel-org--letters
                        (string-join (seq-subseq lines try (min (length lines) (+ try 4)))))))
          (setq found
                (cl-loop for (size . tools) in '((60) (30) (14) (60 . t) (30 . t) (14 . t))
                         thereis (and (>= (length letters) size)
                                      (tmuxel-org--match
                                       (tmuxel-org--regexp (substring letters 0 size))
                                       (seq-subseq lines (1+ try)) tools))))))
      (unless found (setq try (1- try))))
    (if (null found) (goto-char (point-max))
      (goto-char found)
      (when (= try line)
        (dotimes (_ (length (tmuxel-org--letters
                             (truncate-string-to-width (aref lines line) column))))
          (skip-chars-forward "^[:alnum:]")
          (unless (eobp) (forward-char 1)))
        (skip-chars-forward "^[:alnum:]\n")))
    (and found t)))

;;;; The command

(defun tmuxel-org--buffer (name)
  "Return a buffer NAME to fill: a new one, or one you have not edited."
  (let ((buffer (get-buffer name)))
    (if (and buffer (or (buffer-modified-p buffer) (buffer-file-name buffer)))
        (generate-new-buffer name)
      (get-buffer-create name))))

(defun tmuxel-org--fold ()
  "Fold the drawers of this buffer, but not around point."
  (if (fboundp 'org-fold-hide-drawer-all)
      (org-fold-hide-drawer-all)
    (when (fboundp 'org-hide-drawer-all) (org-hide-drawer-all)))
  (cond ((fboundp 'org-fold-show-set-visibility) (org-fold-show-set-visibility 'local))
        ((fboundp 'org-show-context) (org-show-context))))

(declare-function org-hide-drawer-all "org" ())
(declare-function org-show-context "org" (&optional key))

(defun tmuxel-org-show (target)
  "Show the text of tmux window TARGET in an Org buffer; return the buffer.
From TARGET's own buffer, point keeps its place in the text."
  (require 'org)
  (let* ((snap (tmuxel-snapshot))
         (found-in (or (tmuxel--window-of target snap)
                       (user-error "No tmux window for %s" target)))
         (window (car found-in))
         (panes (tmuxel-snapshot-window-panes
                 snap (tmuxel-window-session-id window) (tmuxel-window-id window)))
         (pane (or (seq-find (lambda (p) (equal (tmuxel-pane-id p) (cdr found-in))) panes)
                   (seq-find #'tmuxel-pane-active panes)
                   (car panes)))
         (id (tmuxel-pane-id pane))
         (agent (tmuxel-sidebar--agent-p pane))
         (file (and agent (tmuxel-org--transcript id)))
         (spot (and (equal (tmuxel-window-target window)
                           (and (bound-and-true-p tmuxel--home)
                                (concat (car tmuxel--home) ":" (cdr tmuxel--home))))
                    (tmuxel-org--spot id)))
         (label (if agent (tmuxel-sidebar--agent-label pane) (tmuxel-window-name window)))
         (buffer (tmuxel-org--buffer (format "*tmux org: %s*" label)))
         (found t))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (buffer-disable-undo)
        (if file (tmuxel-org--insert-transcript file)
          (tmuxel-org--insert-screen
           id (string-to-number (tmuxel--call "display-message" "-p" "-t" id "#{pane_width}"))
           agent)))
      ;; With the text in, so that Org sets itself up for it once.
      (let ((org-inhibit-startup t)) (org-mode))
      (buffer-enable-undo)
      (visual-line-mode 1)
      (setq tmuxel-org--target (tmuxel-window-target window))
      (when (file-directory-p (or (tmuxel-pane-path pane) ""))
        (setq default-directory (file-name-as-directory (tmuxel-pane-path pane))))
      (if spot
          (setq found (tmuxel-org--find (plist-get spot :lines) (plist-get spot :line)
                                        (plist-get spot :column)))
        (goto-char (point-max)))
      (tmuxel-org--fold)
      (set-buffer-modified-p nil))
    (let ((point (with-current-buffer buffer (point))))
      (pop-to-buffer buffer tmuxel-org-display-action)
      (goto-char point)
      (when spot (recenter (min (plist-get spot :row) (1- (window-body-height))))))
    (unless found (message "That place is not in the text: this is its end"))
    buffer))

;;;###autoload
(defun tmuxel-to-org (target)
  "Show all the text of a tmux window in an editable Org buffer.
In a tmuxel buffer that is the buffer's own window, and point keeps its
place in the text; with a prefix argument, or elsewhere, TARGET is read
with completion.  In such an Org buffer, go back to the terminal.

The text of a coding agent that publishes its transcript comes from
there: unwrapped, with its markup, and whole.  The buffer visits no file;
\\[write-file] saves it in one."
  (interactive
   (list (if (and tmuxel-org--target (not current-prefix-arg))
             tmuxel-org--target
           (tmuxel--command-target 'window "Text of window: "))))
  (if (equal target tmuxel-org--target)
      (tmuxel-open target)
    (tmuxel-org-show target)))

(provide 'tmuxel-org)

;;; tmuxel-org.el ends here
