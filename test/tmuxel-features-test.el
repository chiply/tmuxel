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

(provide 'tmuxel-features-test)

;;; tmuxel-features-test.el ends here
