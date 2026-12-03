;;; tmuxel-test.el --- Tests for tmuxel -*- lexical-binding: t; -*-

;;; Commentary:

;; Every test runs against a private tmux server (-L tmuxel-test-PID,
;; no config file) and the built-in `term' backend, so the suite never
;; touches the user's tmux and needs no terminal package.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'tmuxel)
(require 'tmuxel-capf)

(defvar tmuxel-test--socket (format "tmuxel-test-%d" (emacs-pid)))

(defun tmuxel-test--tmux (&rest args)
  "Run tmux ARGS on the test server; return trimmed stdout."
  (string-trim (apply #'tmuxel--call args)))

(defun tmuxel-test--wait (pred &optional timeout)
  "Spin the event loop until PRED is non-nil or TIMEOUT seconds pass."
  (let ((deadline (+ (float-time) (or timeout 5))))
    (while (and (not (funcall pred)) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (funcall pred)))

(defmacro tmuxel-test--with-server (&rest body)
  "Run BODY against a fresh test server with sessions zeta and alpha.
zeta ($0) has window z1; alpha ($1) has windows a1 a2 a3."
  (declare (indent 0))
  `(let ((tmuxel-tmux-args (list "-L" tmuxel-test--socket "-f" "/dev/null"))
         (tmuxel-terminal-backend 'term)
         (tmuxel-confirm-destructive nil)
         (tmuxel-sort-order 'index)
         (tmuxel-reconcile-delay 0.05)
         (process-environment (append '("TMUX" "TMUX_PANE") process-environment)))
     (ignore-errors (tmuxel--call "kill-server"))
     (unwind-protect
         (progn
           (tmuxel--call-chain
            '("new-session" "-d" "-s" "zeta" "-n" "z1" "-x" "80" "-y" "24")
            '("new-session" "-d" "-s" "alpha" "-n" "a1" "-x" "80" "-y" "24")
            '("new-window" "-d" "-t" "alpha:" "-n" "a2")
            '("new-window" "-d" "-t" "alpha:" "-n" "a3"))
           ,@body)
       (dolist (b (tmuxel-buffers))
         (let ((kill-buffer-query-functions nil)) (kill-buffer b)))
       (tmuxel--monitor-stop)
       (ignore-errors (tmuxel--call "kill-server"))
       ;; tmux leaves the socket file of a killed server behind.
       (ignore-errors
         (delete-file (expand-file-name
                       tmuxel-test--socket
                       (format "%s/tmux-%d"
                               (directory-file-name (or (getenv "TMUX_TMPDIR") "/tmp"))
                               (user-uid))))))))

(defun tmuxel-test--window-id (session index)
  "Return the window id at SESSION:INDEX."
  (car (seq-keep (lambda (l) (pcase (split-string l " ")
                               (`(,i ,id) (and (equal i (number-to-string index)) id))))
                 (split-string (tmuxel-test--tmux "list-windows" "-t" (concat "=" session)
                                                  "-F" "#{window_index} #{window_id}")
                               "\n" t))))

(defun tmuxel-test--session-id (name)
  "Return the id of session NAME, or nil."
  (car (seq-keep (lambda (l) (pcase (split-string l " ")
                               (`(,n ,id) (and (equal n name) id))))
                 (split-string (tmuxel-test--tmux "list-sessions"
                                                  "-F" "#{session_name} #{session_id}")
                               "\n" t))))

(defun tmuxel-test--pane-tty (target)
  "Return the tty of TARGET's active pane."
  (string-trim (tmuxel--call "display-message" "-p" "-t" target "#{pane_tty}")))

(defun tmuxel-test--target (session index)
  "Return the canonical target of SESSION:INDEX."
  (concat (tmuxel-test--session-id session) ":"
          (tmuxel-test--window-id session index)))

(defun tmuxel-test--client-of (buffer)
  "Return BUFFER's tmux client record, once it is attached."
  (let (client)
    (tmuxel-test--wait
     (lambda () (setq client (tmuxel--buffer-client buffer (tmuxel-snapshot)))))
    client))

;;;; Pure functions

(ert-deftest tmuxel-test-helper-names ()
  (should (equal (tmuxel-helper-name "$3" "@12") "_tmuxel_3_12"))
  (should (tmuxel-helper-name-p "_tmuxel_3_12"))
  (should-not (tmuxel-helper-name-p "work"))
  (should (equal (tmuxel-helper-home "_tmuxel_3_12") '("$3" . "@12")))
  (should-not (tmuxel-helper-home "_tmuxel_x")))

(ert-deftest tmuxel-test-target-kinds ()
  (should (eq (tmuxel-target-kind "$0") 'session))
  (should (eq (tmuxel-target-kind "$0:@5") 'window))
  (should (eq (tmuxel-target-kind "%7") 'pane))
  (should-not (tmuxel-target-kind "alpha")))

(ert-deftest tmuxel-test-chain ()
  (should (equal (tmuxel--chain '(("a" "b") ("c")))
                 '("a" "b" ";" "c"))))

(ert-deftest tmuxel-test-tmux-quote ()
  (should (equal (tmuxel--tmux-quote "it's") "'it'\\''s'")))

(ert-deftest tmuxel-test-monitor-framing ()
  "Replies are matched to requests; foreign blocks and events are not."
  (let (got events tmuxel--monitor-queue tmuxel--monitor-block
            tmuxel--monitor-reading tmuxel--monitor-own-block)
    (cl-letf (((symbol-function 'tmuxel--schedule-reconcile)
               (lambda () (push 'reconcile events))))
      (setq tmuxel--monitor-queue
            (list (list 2 (lambda (lines err) (setq got (list lines err))) nil nil)))
      (dolist (line '("%begin 1 1 0" "%end 1 1 0"   ; the attach's own block
                      "%session-window-changed $1 @2"
                      "%begin 1 2 1" "S\x1fx" "%end 1 2 1"
                      "%output %1 hello"
                      "%begin 1 3 1" "oops" "%error 1 3 1"))
        (tmuxel--monitor-line line))
      (should (equal got '(("S\x1fx" "oops") t)))
      (should (equal events '(reconcile)))
      (should-not tmuxel--monitor-queue))))

(ert-deftest tmuxel-test-actions-for ()
  (let ((rows (tmuxel-actions-for 'session)))
    (should (eq (nth 2 (assoc-default "r" (mapcar (lambda (r) (cons (nth 1 r) r)) rows)))
                'tmuxel-action-rename-session))
    (should (seq-find (lambda (r) (equal (nth 1 r) "RET")) rows))
    (should-not (seq-find (lambda (r) (eq (nth 2 r) 'tmuxel-action-break-pane)) rows))))

(ert-deftest tmuxel-test-embark-keymaps ()
  (tmuxel-embark-rebuild-keymaps)
  (should (eq (keymap-lookup tmuxel-embark-window-map "r") 'tmuxel-action-rename-window))
  (should (eq (keymap-lookup tmuxel-embark-session-map "r") 'tmuxel-action-rename-session))
  (should (eq (keymap-lookup tmuxel-embark-pane-map "b") 'tmuxel-action-break-pane))
  (should (eq (keymap-lookup tmuxel-embark-window-map "RET") 'tmuxel-action-open)))

(ert-deftest tmuxel-test-wrapper-script ()
  (let* ((tmuxel-cache-directory (make-temp-file "tmuxel-cache" t))
         (file (tmuxel--wrapper))
         (process-environment
          (cons (concat "TMUXEL_EXEC="
                        (mapconcat #'shell-quote-argument
                                   '("printf" "%s|%s" "a b" "it's") " "))
                process-environment)))
    (unwind-protect
        (progn
          (should (file-executable-p file))
          (should (equal (shell-command-to-string file) "a b|it's")))
      (delete-directory tmuxel-cache-directory t))))

;;;; Against a server

(ert-deftest tmuxel-test-snapshot-order ()
  (tmuxel-test--with-server
    (let ((snap (tmuxel-snapshot)))
      ;; choose-tree's default: sessions by id, so zeta ($0) before alpha.
      (should (equal (mapcar #'tmuxel-session-name (tmuxel-snapshot-sessions snap))
                     '("zeta" "alpha")))
      (should (equal (mapcar #'tmuxel-window-name
                             (tmuxel-snapshot-session-windows
                              snap (tmuxel-test--session-id "alpha")))
                     '("a1" "a2" "a3"))))
    (let* ((tmuxel-sort-order 'name)
           (snap (tmuxel-snapshot)))
      (should (equal (mapcar #'tmuxel-session-name (tmuxel-snapshot-sessions snap))
                     '("alpha" "zeta"))))))

(ert-deftest tmuxel-test-candidates ()
  (tmuxel-test--with-server
    (let* ((cands (tmuxel-candidates (tmuxel-snapshot)))
           (visible (mapcar #'substring-no-properties cands)))
      ;; Windows only; each session is a section whose heading sums it up.
      (should (equal visible '("zeta:0 z1" "alpha:0 a1" "alpha:1 a2" "alpha:2 a3")))
      ;; A single pane's title is in the matched string, as in the row.
      (tmuxel--call "select-pane" "-t" (tmuxel-test--target "alpha" 1) "-T" "deploy logs")
      (let ((a2 (nth 2 (tmuxel-candidates (tmuxel-snapshot)))))
        (should (equal (substring-no-properties a2) "alpha:1 a2: \"deploy logs\""))
        (let ((completion-styles '(substring)))
          (should (completion-all-completions "deploy" (list a2) nil 6))))
      (should (string-match-p "\\`alpha  3 windows  [^ ]"
                              (tmuxel--group (nth 1 cands) nil)))
      (let ((a2 (nth 2 cands)))
        (should (equal (tmuxel-candidate-target a2) (tmuxel-test--target "alpha" 1)))
        (should (eq (car (get-text-property 0 'multi-category a2)) 'tmuxel-window))
        (should (string-prefix-p "├─ 1: a2" (tmuxel--group a2 t)))
        (should (string-prefix-p "alpha" (tmuxel--group a2 nil)))
        (should (string-prefix-p "└─ 2: a3" (tmuxel--group (nth 3 cands) t)))
        ;; Builtin annotation works without Marginalia.
        (let ((tmuxel--align-column 30))
          (should (string-match-p "1 pane " (tmuxel-annotate a2))))))
    (let ((panes (seq-filter (lambda (c) (eq (tmuxel-candidate-kind c) 'pane))
                             (tmuxel-candidates (tmuxel-snapshot)
                                                '(session window pane)))))
      (should (= (length panes) 4)))
    ;; With session rows, the heading is the bare name.
    (let ((cands (tmuxel-candidates (tmuxel-snapshot) '(session window))))
      (should (equal (substring-no-properties (car cands)) "zeta"))
      (should (equal (tmuxel--group (car cands) nil) "zeta")))
    ;; Narrowing keys only for kinds that are there to tell apart.
    (should (equal (mapcar #'car (tmuxel--narrow-keys-for
                                  (tmuxel-candidates (tmuxel-snapshot))))
                   '(?e)))
    (should (equal (mapcar #'car (tmuxel--narrow-keys-for
                                  (tmuxel-candidates (tmuxel-snapshot)
                                                     '(window pane))))
                   '(?w ?p ?e)))))

(ert-deftest tmuxel-test-completing-read-fallback ()
  "Without Consult the prompt is a plain table with tmuxel metadata."
  (tmuxel-test--with-server
    (cl-letf (((symbol-function 'tmuxel--consult-p) #'ignore)
              ((symbol-function 'completing-read)
               (lambda (_prompt table &rest _)
                 (let ((md (funcall table "" nil 'metadata)))
                   (should (eq (alist-get 'category (cdr md)) 'multi-category))
                   (should (eq (alist-get 'display-sort-function (cdr md)) #'identity)))
                 "alpha:1 a2")))
      (should (equal (tmuxel-candidate-target (tmuxel-read "x: "))
                     (tmuxel-test--target "alpha" 1))))))

(ert-deftest tmuxel-test-open-switch-and-name ()
  (tmuxel-test--with-server
    (let* ((target (tmuxel-test--target "alpha" 1))
           (buf (tmuxel-open target)))
      (should (buffer-live-p buf))
      (should (equal (buffer-name buf) "*tmux alpha:1 a2*"))
      (should (tmuxel-test--client-of buf))
      ;; The helper is hidden and shows the home window.
      (let* ((snap (tmuxel-snapshot))
             (helper (buffer-local-value 'tmuxel--helper buf)))
        (should-not (member helper (mapcar #'tmuxel-session-name
                                           (tmuxel-snapshot-sessions snap))))
        (should (equal (tmuxel-client-window-id (tmuxel--buffer-client buf snap))
                       (tmuxel-test--window-id "alpha" 1))))
      ;; Opening again switches to the same buffer.
      (should (eq (tmuxel-open target) buf))
      ;; A second window of the same session gets its own buffer and
      ;; does not disturb the first.
      (let ((buf2 (tmuxel-open (tmuxel-test--target "alpha" 2))))
        (should-not (eq buf2 buf))
        (tmuxel-test--client-of buf2)
        (let ((snap (tmuxel-snapshot)))
          (should (equal (tmuxel-client-window-id (tmuxel--buffer-client buf snap))
                         (tmuxel-test--window-id "alpha" 1)))
          (should (equal (tmuxel-client-window-id (tmuxel--buffer-client buf2 snap))
                         (tmuxel-test--window-id "alpha" 2))))))))

(ert-deftest tmuxel-test-drift-and-restore ()
  (tmuxel-test--with-server
    (let* ((target (tmuxel-test--target "alpha" 1))
           (buf (tmuxel-open target))
           (helper (buffer-local-value 'tmuxel--helper buf))
           (tmuxel-monitor nil))
      (tmuxel--monitor-stop)
      (tmuxel-test--client-of buf)
      ;; Navigate inside the buffer with tmux: allowed, recorded as drift.
      (tmuxel-test--tmux "select-window" "-t" (concat "=" helper ":2"))
      (tmuxel-reconcile)
      (should (equal (tmuxel-buffer-drift buf) "alpha:2 a3"))
      ;; Picking the window from the UI snaps the buffer back.
      (should (eq (tmuxel-open target) buf))
      (should-not (tmuxel-buffer-drift buf))
      (should (equal (tmuxel-client-window-id (tmuxel--buffer-client buf (tmuxel-snapshot)))
                     (tmuxel-test--window-id "alpha" 1)))
      ;; Switching the client to another session entirely, too.
      (let ((client (tmuxel--buffer-client buf (tmuxel-snapshot))))
        (tmuxel-test--tmux "switch-client" "-c" (tmuxel-client-name client)
                           "-t" "=zeta"))
      (tmuxel-reconcile)
      (should (equal (tmuxel-buffer-drift buf) "zeta:0 z1"))
      (tmuxel-open target)
      (let ((client (tmuxel--buffer-client buf (tmuxel-snapshot))))
        (should (equal (tmuxel-client-session-name client) helper))
        (should (equal (tmuxel-client-window-id client)
                       (tmuxel-test--window-id "alpha" 1)))))))

(ert-deftest tmuxel-test-monitor-follows-tmux ()
  (tmuxel-test--with-server
    (let* ((tmuxel-monitor t)
           (buf (tmuxel-open (tmuxel-test--target "alpha" 1))))
      (tmuxel-test--client-of buf)
      (should (tmuxel-test--wait (lambda () (process-live-p tmuxel--monitor))))
      ;; Rename on the tmux side: the buffer follows, no polling.
      (tmuxel-test--tmux "rename-window" "-t" "=alpha:1" "editor")
      (should (tmuxel-test--wait (lambda () (equal (buffer-name buf)
                                                   "*tmux alpha:1 editor*"))))
      (tmuxel-test--tmux "rename-session" "-t" "=alpha" "work")
      (should (tmuxel-test--wait (lambda () (equal (buffer-name buf)
                                                   "*tmux work:1 editor*"))))
      ;; A pane title arrives through the subscription, and long
      ;; titles are cut short.
      (tmuxel-test--tmux "select-pane" "-t" "=work:1" "-T" "deploy logs")
      (should (tmuxel-test--wait (lambda () (equal (buffer-name buf)
                                                   "*tmux work:1 editor: \"deploy logs\"*"))))
      (let ((tmuxel-buffer-name-title-width 6))
        (tmuxel-test--tmux "select-pane" "-t" "=work:1" "-T" "tail -f app.log")
        (should (tmuxel-test--wait (lambda () (equal (buffer-name buf)
                                                     "*tmux work:1 editor: \"tail …\"*")))))
      ;; Drift is noticed from notifications alone.
      (tmuxel-test--tmux "select-window" "-t"
                         (concat "=" (buffer-local-value 'tmuxel--helper buf) ":0"))
      (should (tmuxel-test--wait (lambda () (equal (tmuxel-buffer-drift buf)
                                                   "work:0 a1"))))
      ;; Moving the window to another session re-homes the buffer.
      (let ((home (buffer-local-value 'tmuxel--home buf)))
        (tmuxel-open (concat (car home) ":" (cdr home))))
      (should-not (tmuxel-buffer-drift buf))
      (let ((wid (cdr (buffer-local-value 'tmuxel--home buf))))
        (tmuxel-test--tmux "move-window" "-s" (concat "=work:" wid) "-t" "=zeta:")
        (should (tmuxel-test--wait
                 (lambda () (equal (car (buffer-local-value 'tmuxel--home buf))
                                   (tmuxel-test--session-id "zeta")))))
        (should (tmuxel-test--wait
                 (lambda () (string-prefix-p "*tmux zeta:" (buffer-name buf)))))
        ;; Killing the window kills the buffer and, with it, the helper.
        (tmuxel-test--tmux "kill-window" "-t" wid)
        (should (tmuxel-test--wait (lambda () (not (buffer-live-p buf)))))
        (should (tmuxel-test--wait
                 (lambda () (null (tmuxel-snapshot-helpers (tmuxel-snapshot))))))
        (should (tmuxel-test--wait (lambda () (not (process-live-p tmuxel--monitor)))))))))

(ert-deftest tmuxel-test-garbage-helpers ()
  "Unattached helpers nobody owns are collected; owned ones are not."
  (tmuxel-test--with-server
    (let* ((buf (tmuxel-open (tmuxel-test--target "zeta" 0)))
           (mine (buffer-local-value 'tmuxel--helper buf)))
      (tmuxel-test--client-of buf)
      (tmuxel--call "new-session" "-d" "-t" "=alpha" "-s" "_tmuxel_1_9")
      (tmuxel-open (tmuxel-test--target "alpha" 0))
      (let ((names (mapcar #'tmuxel-session-name
                           (tmuxel-snapshot-helpers (tmuxel-snapshot)))))
        (should (member mine names))
        (should-not (member "_tmuxel_1_9" names))))))

(ert-deftest tmuxel-test-kill-buffer-kills-helper ()
  (tmuxel-test--with-server
    (let* ((buf (tmuxel-open (tmuxel-test--target "zeta" 0)))
           (helper (buffer-local-value 'tmuxel--helper buf)))
      (tmuxel-test--client-of buf)
      (let ((kill-buffer-query-functions nil)) (kill-buffer buf))
      (should (tmuxel-test--wait
               (lambda () (not (member helper
                                       (mapcar #'tmuxel-session-name
                                               (tmuxel-snapshot-helpers
                                                (tmuxel-snapshot))))))))
      ;; The real session is untouched.
      (should (tmuxel-test--session-id "zeta")))))

(ert-deftest tmuxel-test-actions ()
  (tmuxel-test--with-server
    (let ((tmuxel-monitor nil)
          (a2 (tmuxel-test--target "alpha" 1)))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "renamed")))
        (tmuxel-action-rename-window a2)
        (should (equal (tmuxel-window-name (tmuxel-resolve a2)) "renamed"))
        (tmuxel-action-rename-session (tmuxel-test--session-id "zeta"))
        (should (tmuxel-test--session-id "renamed")))
      (tmuxel-action-move-left a2)
      (should (equal (tmuxel-window-index (tmuxel-resolve a2)) 0))
      (should-error (tmuxel-action-move-left a2) :type 'user-error)
      (tmuxel-action-move-right a2)
      (should (equal (tmuxel-window-index (tmuxel-resolve a2)) 1))
      (tmuxel-action-split-horizontally a2)
      (should (= (tmuxel-window-panes (tmuxel-resolve a2)) 2))
      ;; New window opens in a buffer of its own.
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "fresh")))
        (let ((buf (tmuxel-action-new-window a2)))
          (should (string-match-p "alpha:2 fresh" (buffer-name buf)))))
      ;; Killing a session also kills the helpers grouped with it.
      (let ((alpha (tmuxel-test--session-id "alpha")))
        (tmuxel-test--client-of (car (tmuxel-buffers)))
        (tmuxel-action-kill-session alpha)
        (let ((snap (tmuxel-snapshot)))
          (should-not (tmuxel-snapshot-session snap alpha))
          (should-not (tmuxel-snapshot-helpers snap)))))))

(ert-deftest tmuxel-test-act-fallback-menu ()
  (tmuxel-test--with-server
    (let ((a1 (tmuxel-test--target "alpha" 0)) ran)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_p table &rest _)
                   (seq-find (lambda (c) (string-match-p "rename window" c))
                             (all-completions "" table))))
                ((symbol-function 'tmuxel-action-rename-window)
                 (lambda (target) (setq ran target))))
        (tmuxel-act a1)
        (should (equal ran a1))))))

(ert-deftest tmuxel-test-preview-composites-panes ()
  (tmuxel-test--with-server
    (let ((target (tmuxel-test--target "alpha" 2)))
      ;; Left | right, then the right half split top / bottom.
      (tmuxel--call "split-window" "-h" "-d" "-t" target)
      (tmuxel--call "split-window" "-v" "-d" "-t" (concat target ".1"))
      (let ((panes (tmuxel--pane-layout target)))
        (should (= (length panes) 3))
        ;; Fixed commands, so no shell banner races the markers.
        (cl-loop for (id) in panes for i from 0
                 do (tmuxel--call "respawn-pane" "-k" "-t" id
                                  (format "printf 'pane-marker-%d\\n'; sleep 60" i)))
        (tmuxel-test--wait
         (lambda () (string-match-p "pane-marker-2"
                                    (tmuxel--capture (car (nth 2 panes))))))
        (let* ((text (tmuxel--capture-window target))
               (rows (split-string text "\n")))
          (dotimes (i 3)
            (should (string-match-p (format "pane-marker-%d" i) text)))
          ;; One row per screen line, each the window's width, with the
          ;; border at the left pane's edge (the right half's split row
          ;; crosses it as a horizontal rule).
          (should (= (length rows) 24))
          (should (cl-every (lambda (r) (= (string-width r) 80)) rows))
          (let ((edge (nth 3 (car panes))))
            (should (cl-every (lambda (r) (memq (aref r edge) '(?│ ?| ?─ ?-)))
                              rows))
            (should (= 1 (cl-count-if (lambda (r) (eq (aref r edge) ?─)) rows))))))
      ;; A zoomed window shows its active pane alone.
      (tmuxel--call "resize-pane" "-Z" "-t" target)
      (should-not (tmuxel--pane-layout target))
      (should-not (string-match-p "[│─]" (tmuxel--capture-window target))))))

(ert-deftest tmuxel-test-glyph ()
  ;; Batch is a text terminal: rows are one cell, the first glyph wins.
  (should (equal (tmuxel--glyph "▣ " "+ ") "▣ "))
  (should (tmuxel--glyph-native-p "abc")))

(ert-deftest tmuxel-test-parse-ps ()
  (let ((table (tmuxel--parse-ps
                '("  100   100   300 ttys001  -/bin/zsh"
                  "  300   300   300 ttys001  npm run dev   "
                  "  301   300   300 ttys001  node server.js"
                  "  400   400   400 ttys002  -zsh"
                  "  500   500   600 pts/3    bash"
                  "  601   600   600 pts/3    grep foo"
                  "    1     1     0 ??       /sbin/launchd"))))
    ;; The foreground group's leader names the tty.
    (should (equal (gethash "ttys001" table) "npm run dev"))
    (should (equal (gethash "ttys002" table) "-zsh"))
    ;; Leader gone (pgid 600 has no pid 600): first member stands in.
    (should (equal (gethash "pts/3" table) "grep foo"))
    (should-not (gethash "??" table)))
  (should (equal (tmuxel--shorten-command "-/bin/zsh") "zsh"))
  (should (equal (tmuxel--shorten-command "/usr/bin/python3 train.py --lr 3")
                 "python3 train.py --lr 3"))
  (should (equal (tmuxel--tty-key "/dev/ttys004") "ttys004"))
  (should (equal (tmuxel--tty-key "/dev/pts/3") "pts/3")))

(ert-deftest tmuxel-test-git-branch ()
  (let* ((root (make-temp-file "tmuxel-git" t))
         (sub (expand-file-name "a/b" root))
         (wt (make-temp-file "tmuxel-wt" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name ".git" root))
          (make-directory sub t)
          (with-temp-file (expand-file-name ".git/HEAD" root)
            (insert "ref: refs/heads/feature/x\n"))
          (should (equal (tmuxel--git-branch sub) "feature/x"))
          ;; A worktree's .git file points at its own gitdir.
          (make-directory (expand-file-name "gd" root))
          (with-temp-file (expand-file-name "gd/HEAD" root)
            (insert "0123456789abcdef0123456789abcdef01234567\n"))
          (with-temp-file (expand-file-name ".git" wt)
            (insert "gitdir: " (expand-file-name "gd" root) "\n"))
          (should (equal (tmuxel--git-branch wt) "0123456"))
          (let ((tmuxel-annotate-git-branch nil))
            (should (equal (tmuxel--git-branch sub) "")))
          (should (equal (tmuxel--git-branch temporary-file-directory)
                         (or (ignore-errors
                               (tmuxel--read-git-head temporary-file-directory))
                             ""))))
      (delete-directory root t)
      (delete-directory wt t))))

(ert-deftest tmuxel-test-window-state ()
  (tmuxel-test--with-server
    (let ((a1 (tmuxel-test--target "alpha" 0))
          (a2 (tmuxel-test--target "alpha" 1))
          (a3 (tmuxel-test--target "alpha" 2))
          (state (lambda (session index)
                   (substring-no-properties
                    (tmuxel--window-state
                     (seq-find (lambda (w) (and (equal (tmuxel-window-session-name w) session)
                                                (eql (tmuxel-window-index w) index)))
                               (tmuxel-snapshot-windows (tmuxel-snapshot))))))))
      (should (equal (funcall state "alpha" 1) ""))
      ;; a2 then a1 selected: a2 is the last window.
      (tmuxel--call "select-window" "-t" a2)
      (tmuxel--call "select-window" "-t" a1)
      (should (equal (funcall state "alpha" 1) "last"))
      ;; Split, synchronize and zoom a1; copy mode on its active pane.
      (tmuxel--call "split-window" "-d" "-t" a1)
      (tmuxel--call "set-window-option" "-t" a1 "synchronize-panes" "on")
      (tmuxel--call "resize-pane" "-Z" "-t" a1)
      (tmuxel--call "copy-mode" "-t" a1)
      (should (equal (funcall state "alpha" 0) "synced copy mode zoomed"))
      ;; A pane that exited non-zero is an alert, ahead of the rest.
      (tmuxel--call "set-window-option" "-t" a3 "remain-on-exit" "on")
      (tmuxel--call "respawn-pane" "-k" "-t" a3 "exit 3")
      (tmuxel-test--wait (lambda () (string-prefix-p "exited" (funcall state "alpha" 2))))
      (let ((w (seq-find (lambda (w) (equal (tmuxel-window-target w) a3))
                         (tmuxel-snapshot-windows (tmuxel-snapshot)))))
        (should (equal (substring-no-properties (tmuxel--window-state w)) "exited 3"))
        (should (eq (get-text-property 0 'face (tmuxel--window-state w))
                    'tmuxel-annotation-alert))))))

(ert-deftest tmuxel-test-row-highlight ()
  ;; The tree row shown in place of the candidate carries the matches
  ;; of the minibuffer input, and the stored row is left untouched.
  (let ((row "├─ 1: a2: \"deploy logs\"")
        (completion-styles '(basic substring)))
    (with-temp-buffer
      (cl-letf (((symbol-function 'minibufferp) #'always)
                ((symbol-function 'minibuffer-contents-no-properties)
                 (lambda () "deploy")))
        (let ((hl (tmuxel--highlight-row row)))
          (should (equal (substring-no-properties hl) row))
          (should (text-property-not-all 0 (length hl) 'face nil hl))
          (should-not (text-property-not-all 0 (length row) 'face nil row)))))))

(ert-deftest tmuxel-test-full-command ()
  (tmuxel-test--with-server
    (let ((a2 (tmuxel-test--target "alpha" 1)))
      (tmuxel--call "respawn-pane" "-k" "-t" a2 "sleep 61")
      ;; Until it execs, the respawned child still carries the server's
      ;; argv, so wait for ps to show the new command.
      (should (tmuxel-test--wait
               (lambda ()
                 (let ((tmuxel--extras (tmuxel--extras-for-prompt)))
                   (equal (tmuxel--command
                           (tmuxel-test--pane-tty a2) "sleep")
                          "sleep 61")))))
      (let* ((w (seq-find (lambda (w) (equal (tmuxel-window-target w) a2))
                          (tmuxel-snapshot-windows (tmuxel-snapshot))))
             (tmuxel--align-column 30))
        ;; Outside a prompt: tmux's own command name.
        (should (equal (tmuxel--command (tmuxel-window-tty w) "sleep") "sleep"))
        (let ((tmuxel--extras (tmuxel--extras-for-prompt)))
          (should (equal (tmuxel--command (tmuxel-window-tty w) "sleep") "sleep 61"))
          (should (string-match-p "sleep 61" (tmuxel-annotate
                                              (nth 2 (tmuxel-candidates (tmuxel-snapshot))))))
          (let ((tmuxel-annotate-full-command nil))
            (should (equal (tmuxel--command (tmuxel-window-tty w) "sleep") "sleep"))))))))

(ert-deftest tmuxel-test-capf ()
  (tmuxel-test--with-server
    (with-temp-buffer
      (insert "tmux attach -t al")
      (setq tmuxel--capf-cache nil)
      (let ((res (tmuxel-capf)))
        (should res)
        (should (equal (buffer-substring (nth 0 res) (nth 1 res)) "al"))
        (should (member "alpha" (all-completions "al" (nth 2 res))))
        (should (member "alpha:2" (all-completions "alpha:" (nth 2 res))))))
    (with-temp-buffer
      (insert "echo hello")
      (should-not (tmuxel-capf)))))

(provide 'tmuxel-test)

;;; tmuxel-test.el ends here
