;;; tmuxel-features-test.el --- Send, capture, paste, project, list, consult source -*- lexical-binding: t; -*-

;;; Commentary:

;; The bridge features, each against the private test server of
;; tmuxel-test.el.  Panes run fixed commands (`cat', `printf') so no
;; shell startup output races the assertions.

;;; Code:

(require 'ert)
(require 'tmuxel-test)
(require 'project)

(defun tmuxel-features--screen (target)
  "Return the visible text of TARGET."
  (tmuxel--call "capture-pane" "-p" "-t" target))

(defun tmuxel-features--run (target command)
  "Replace TARGET's program with shell COMMAND and wait for it."
  (tmuxel--call "respawn-pane" "-k" "-t" target command)
  (sleep-for 0.2))

;;;; Send

(ert-deftest tmuxel-features-send-region ()
  (tmuxel-test--with-server
    (let ((a2 (tmuxel-test--target "alpha" 1))
          (a3 (tmuxel-test--target "alpha" 2)))
      (tmuxel-features--run a2 "cat")
      (with-temp-buffer
        (insert "first line\nsecond line\n\nthird\n")
        (cl-letf (((symbol-function 'tmuxel--send-project-root) #'ignore)
                  ((symbol-function 'tmuxel-read-target) (lambda (&rest _) a2)))
          ;; No target yet: it is read, then remembered.
          (tmuxel-send-buffer)
          (should (equal tmuxel-send-target a2)))
        (should (tmuxel-test--wait
                 (lambda () (string-match-p "first line\nsecond line\n\nthird"
                                            (tmuxel-features--screen a2)))))
        ;; Lines step through the buffer.
        (goto-char (point-min))
        (tmuxel-send-line)
        (should (= (line-number-at-pos) 2))
        ;; A gone pane is forgotten and the target read again.
        (setq tmuxel-send-target "%999")
        (cl-letf (((symbol-function 'tmuxel--send-project-root) #'ignore)
                  ((symbol-function 'tmuxel-read-target) (lambda (&rest _) a3)))
          (tmuxel-features--run a3 "cat")
          (tmuxel-send-line)
          (should (equal tmuxel-send-target a3))
          (should (tmuxel-test--wait
                   (lambda () (string-match-p "second line"
                                              (tmuxel-features--screen a3))))))))))

(ert-deftest tmuxel-features-send-project-memory ()
  (tmuxel-test--with-server
    (let ((a2 (tmuxel-test--target "alpha" 1))
          (tmuxel--send-project-targets nil))
      (cl-letf (((symbol-function 'tmuxel--send-project-root) (lambda () "/proj/"))
                ((symbol-function 'tmuxel-read-target) (lambda (&rest _) a2)))
        (with-temp-buffer (tmuxel-send-set-target a2)))
      ;; Another buffer of the project sends there without asking.
      (cl-letf (((symbol-function 'tmuxel--send-project-root) (lambda () "/proj/"))
                ((symbol-function 'tmuxel-read-target)
                 (lambda (&rest _) (error "Should not ask"))))
        (with-temp-buffer
          (should (equal (tmuxel--send-target) a2))
          (should (equal tmuxel-send-target a2)))))))

;;;; Capture

(ert-deftest tmuxel-features-capture-errors ()
  (tmuxel-test--with-server
    (let* ((dir (file-name-as-directory (make-temp-file "tmuxel-cap" t)))
           (a2 (tmuxel-test--target "alpha" 1)))
      (unwind-protect
          (progn
            (with-temp-file (expand-file-name "foo.c" dir)
              (insert "one\ntwo\nthree\nfour\n"))
            (tmuxel--call "respawn-pane" "-k" "-c" dir "-t" a2
                          "printf 'building\\n\\033[31mfoo.c:3:1: error: boom\\033[0m\\n'; sleep 60")
            (tmuxel-test--wait (lambda () (string-match-p "boom" (tmuxel-features--screen a2))))
            (let ((buf (tmuxel-capture-show a2)))
              (with-current-buffer buf
                (should (derived-mode-p 'tmuxel-capture-mode))
                (should compilation-minor-mode)
                (should (equal (file-truename default-directory) (file-truename dir)))
                (should (string-match-p "foo.c:3:1: error: boom" (buffer-string)))
                ;; Colors survive as font-lock faces, escapes are gone.
                (should-not (string-match-p "\e" (buffer-string)))
                (goto-char (point-min))
                (search-forward "boom")
                (should (get-text-property (match-beginning 0) 'font-lock-face))
                ;; next-error visits the file at the line.
                (goto-char (point-min))
                (let ((display-buffer-overriding-action '(display-buffer-same-window)))
                  (compilation-next-error 1)
                  (compile-goto-error))
                (should (equal (file-name-nondirectory (buffer-file-name)) "foo.c"))
                (should (= (line-number-at-pos) 3))
                (kill-buffer))
              ;; g captures again.
              (with-current-buffer buf
                (tmuxel-features--run a2 "printf 'fresh\\n'; sleep 60")
                (revert-buffer)
                (should (string-match-p "fresh" (buffer-string)))
                (kill-buffer))))
        (delete-directory dir t)))))

;;;; Paste buffers

(ert-deftest tmuxel-features-paste ()
  (tmuxel-test--with-server
    (tmuxel-copy-to-tmux "from emacs")
    (let ((newest (car (tmuxel-paste-buffers))))
      (should (equal (tmuxel-paste-contents (tmuxel-paste-name newest)) "from emacs")))
    (tmuxel--call "set-buffer" "-b" "manual" "from tmux")
    (with-temp-buffer
      (let ((kill-ring nil))
        (tmuxel-yank "manual")
        (should (equal (buffer-string) "from tmux"))
        (should (equal (car kill-ring) "from tmux"))))
    ;; The joined kill ring, both ways.
    (let ((kill-ring nil) (kill-ring-yank-pointer nil)
          (interprogram-cut-function nil) (interprogram-paste-function nil))
      (tmuxel-kill-ring-mode 1)
      (unwind-protect
          (progn
            (kill-new "killed in emacs")
            (should (equal (tmuxel-paste-contents
                            (tmuxel-paste-name (car (tmuxel-paste-buffers))))
                           "killed in emacs"))
            ;; Our own kill is not handed back as a tmux copy.
            (should (equal (current-kill 0) "killed in emacs"))
            (sleep-for 1.1)             ; buffer_created has 1s resolution
            (tmuxel--call "set-buffer" "copied in tmux")
            (should (equal (current-kill 0) "copied in tmux"))
            ;; Seen once: the next yank does not repeat it.
            (kill-new "later")
            (should (equal (current-kill 0) "later")))
        (tmuxel-kill-ring-mode -1))
      (should-not interprogram-cut-function))))

;;;; Project

(ert-deftest tmuxel-features-project ()
  (skip-unless (executable-find "git"))
  (tmuxel-test--with-server
    (let* ((parent (make-temp-file "tmuxel-proj" t))
           ;; Keep `project-current' from writing ~/.emacs.d/projects.
           (project-list-file (expand-file-name "projects" parent))
           (project--list nil)
           (root (file-name-as-directory (expand-file-name "my.proj" parent))))
      (unwind-protect
          (progn
            (make-directory root)
            (call-process "git" nil nil nil "init" "-q" root)
            (let* ((default-directory root)
                   (project (project-current)))
              (should project)
              (should (equal (tmuxel-project-session-name project) "my_proj"))
              (let ((buf (tmuxel-project)))
                (should (buffer-live-p buf))
                (let ((s (seq-find (lambda (s) (equal (tmuxel-session-name s) "my_proj"))
                                   (tmuxel-snapshot-sessions (tmuxel-snapshot)))))
                  (should s)
                  (should (equal (file-truename
                                  (file-name-as-directory
                                   (string-trim
                                    (tmuxel--call "display-message" "-p" "-t"
                                                  (tmuxel-session-id s)
                                                  "#{session_path}"))))
                                 (file-truename root)))
                  ;; Again: the same session, not a second one.
                  (tmuxel-project)
                  (should (= 1 (seq-count (lambda (s) (equal (tmuxel-session-name s) "my_proj"))
                                          (tmuxel-snapshot-sessions (tmuxel-snapshot)))))))))
        (delete-directory parent t)))))

;;;; Consult source

(ert-deftest tmuxel-features-consult-source ()
  (tmuxel-test--with-server
    (let ((items (tmuxel-consult--items)))
      (should (= (length items) 4))
      ;; The display string carries its record, so its target is known
      ;; even when Consult sets `multi-category' to the string itself.
      (let ((a1 (seq-find (lambda (c) (string-match-p "alpha:0" c)) items)))
        (should (equal (tmuxel-candidate-target
                        (propertize (substring a1) 'multi-category (cons 'tmuxel-window a1)))
                       (tmuxel-test--target "alpha" 0)))
        ;; Annotated with the same columns as the tree: the full
        ;; command line needs the extras the item carries.
        (tmuxel--call "respawn-pane" "-k" "-t" (tmuxel-test--target "alpha" 0) "sleep 62")
        (should (tmuxel-test--wait
                 (lambda ()
                   (let ((a1 (seq-find (lambda (c) (string-match-p "alpha:0" c))
                                       (tmuxel-consult--items))))
                     (string-match-p "sleep 62" (tmuxel-annotate a1))))))
        (tmuxel-consult--open a1)
        ;; Open windows are buffers already: they leave the source.
        (should (= (length (tmuxel-consult--items)) 3))))
    (should (eq (plist-get tmuxel-consult-source :category) 'tmuxel-window))))

;;;; Dashboard

(ert-deftest tmuxel-features-list ()
  (tmuxel-test--with-server
    (let ((tmuxel-list-refresh-interval nil))
      (let ((buf (tmuxel-list)))
        (unwind-protect
            (with-current-buffer buf
              (should (= (length tabulated-list-entries) 4))
              (should (equal (mapcar #'car tabulated-list-entries)
                             (list (tmuxel-test--target "zeta" 0)
                                   (tmuxel-test--target "alpha" 0)
                                   (tmuxel-test--target "alpha" 1)
                                   (tmuxel-test--target "alpha" 2))))
              ;; Registry keys act on the row at point and redraw.
              (goto-char (point-min))
              (while (not (equal (tabulated-list-get-id) (tmuxel-test--target "alpha" 1)))
                (forward-line 1))
              (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "renamed")))
                (call-interactively (keymap-lookup tmuxel-list-mode-map "r")))
              (should (string-match-p "renamed" (buffer-string)))
              ;; Changes made elsewhere show after a refresh.
              (tmuxel--call "rename-window" "-t" (tmuxel-test--target "zeta" 0) "zz")
              (revert-buffer)
              (should (string-match-p "zz" (buffer-string))))
          (kill-buffer buf)))
      ;; Exported windows only.
      (let* ((cands (tmuxel-candidates (tmuxel-snapshot)))
             (buf (tmuxel-list-export (list (nth 1 cands) (nth 3 cands)))))
        (unwind-protect
            (with-current-buffer buf
              (should (equal (buffer-name) "*tmuxel export*"))
              (should (= (length tabulated-list-entries) 2)))
          (kill-buffer buf))))))

(ert-deftest tmuxel-test-org-markdown ()
  "Markdown becomes Org, and code is left alone."
  (pcase-dolist
      (`(,markdown ,org)
       '(("a **b `x*y`** *c* ~~d~~ a_b 2*3*4" "a *b ~x*y~* /c/ +d+ a_b 2*3*4")
         ("`a~b` `` `q` ``" "=a~b= ~`q`~")
         ("see [docs](https://e.com/a_b), [f](x.el)"
          "see [[https://e.com/a_b][docs]], [[file:x.el][f]]")
         ("https://e.com/*a*" "https://e.com/*a*")
         ("## T" "*** T")
         ("* a\n  + b" "- a\n  - b")
         ("> a\n> b\nc" "#+begin_quote\na\nb\n#+end_quote\nc")
         ("| a | b |\n|---|:-:|" "| a | b |\n|---+---|")
         ("```python\n* x\n# **y**\n```" "#+begin_src python\n,* x\n# **y**\n#+end_src")
         ("```\nopen" "#+begin_example\nopen\n#+end_example")))
    (should (equal (tmuxel-org--from-markdown markdown) org))))

(ert-deftest tmuxel-test-org-unwrap ()
  "Lines a program wrapped are joined, and no others."
  (should (equal (tmuxel-org--unwrap
                  '("  - one two three four" "    five" "  - six" "" "  short" "  line"
                    "  │ one two three four │" "  │ five               │")
                  26)
                 '("- one two three four five" "- six" "" "short" "line"
                   "│ one two three four │" "│ five               │"))))

(defun tmuxel-test--transcript (file &rest messages)
  "Write MESSAGES, lists of a type and content blocks, to transcript FILE."
  (with-temp-file file
    (insert "{\"type\":\"mode\",\"mode\":\"normal\"}\n")
    (pcase-dolist (`(,type . ,content) messages)
      (insert (json-serialize
               `(:type ,type :message (:role ,type :content ,(if (stringp (car content))
                                                                 (car content)
                                                               (vconcat content)))))
              "\n"))))

(ert-deftest tmuxel-test-org ()
  "A window's text in Org: an agent's from its transcript, point kept."
  (tmuxel-test--with-server
    (let* ((a2 (tmuxel-test--target "alpha" 1))
           (pane (string-trim (tmuxel-test--tmux "display-message" "-p" "-t" a2 "#{pane_id}")))
           (file (make-temp-file "tmuxel-transcript"))
           (said "The quick brown fox jumps over the lazy dog, and then it goes home to sleep."))
      (unwind-protect
          (progn
            ;; No agent: what is on the screen.
            (let ((buffer (tmuxel-org-show a2)))
              (with-current-buffer buffer
                (should (derived-mode-p 'org-mode))
                (should-not buffer-file-name)
                (should-not buffer-read-only)
                (should-not (buffer-modified-p))
                (should (string-prefix-p "#+begin_example" (buffer-string)))
                ;; Yours once you edit it: the next one is another.
                (insert "mine"))
              (let ((other (tmuxel-org-show a2)))
                (should-not (eq other buffer))
                (kill-buffer other))
              (with-current-buffer buffer (set-buffer-modified-p nil))
              (kill-buffer buffer))
            (tmuxel-test--transcript
             file
             '("user" "Tell me.\nAll of it.")
             `("assistant" (:type "text" :text ,(concat "**Well.** " said))
               (:type "tool_use" :id "t1" :name "Bash"
                      :input (:command "cat x" :description "Look")))
             `("user" (:type "tool_result" :tool_use_id "t1"
                             :content ,(concat said "\n* out\n:END:")))
             '("user" "<task-notification>no</task-notification>")
             '("assistant" (:type "text" :text "Done.")))
            (tmuxel-test--tmux "set-option" "-p" "-t" pane "@agent_state" "idle")
            (tmuxel-test--tmux "set-option" "-p" "-t" pane "@agent_transcript" file)
            (let ((buffer (tmuxel-org-show a2)))
              (with-current-buffer buffer
                (should (equal (buffer-substring-no-properties (point-min) (point-max))
                               (concat "* Tell me.\nTell me.\nAll of it.\n\n"
                                       "*Well.* " said "\n\n"
                                       ":Bash:\nLook\n#+begin_src sh\ncat x\n#+end_src\n"
                                       "#+begin_example\n" said "\n,* out\n,:END:\n"
                                       "#+end_example\n:END:\n\nDone.\n\n")))
                ;; From a wrapped, indented line of the screen, to the word;
                ;; not to its copy in the tool's output.
                (should (tmuxel-org--find
                         '("⏺ Well. The quick brown fox jumps over" "  the lazy dog, and then it"
                           "  goes home to sleep." "✻ Baked for 2s")
                         1 11))
                (should (looking-at-p "dog, and"))
                (should (< (point) (save-excursion (goto-char (point-min))
                                                   (search-forward ":Bash:"))))
                ;; Decoration: the text above it.
                (should (tmuxel-org--find '("  goes home to sleep." "✻ Baked for 2s") 1 3))
                (should (looking-at-p "goes home"))
                ;; The same command goes back.
                (should (equal (car (eval (cadr (interactive-form 'tmuxel-to-org)) t)) a2)))
              (kill-buffer buffer)))
        (delete-file file)))))

(provide 'tmuxel-features-test)

;;; tmuxel-features-test.el ends here
