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
         ;; A plain shell: the user's startup files would run commands in
         ;; every pane (and set pane options) while a test looks at them.
         ;; dash (Linux's sh) does not exec a lone command: tests say exec.
         (process-environment (append '("TMUX" "TMUX_PANE" "SHELL=/bin/sh" "ENV")
                                      process-environment)))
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

(ert-deftest tmuxel-test-directory-tracking ()
  (tmuxel-test--with-server
    (let* ((tmuxel-monitor t)
           (here (file-name-as-directory (file-truename (make-temp-file "tmuxel-cd" t))))
           (there (file-name-as-directory (file-truename (make-temp-file "tmuxel-cd" t))))
           (buf (tmuxel-open (tmuxel-test--target "alpha" 1))))
      (unwind-protect
          (progn
            (tmuxel-test--client-of buf)
            (should (tmuxel-test--wait (lambda () (process-live-p tmuxel--monitor))))
            ;; A pane changing directory reaches the buffer through the
            ;; subscription.  (Respawning stands in for a cd: a shell in
            ;; batch may not be reading keys yet.)
            (tmuxel-test--tmux "respawn-pane" "-k" "-t" "=alpha:1" "-c" here "exec sleep 600")
            (should (tmuxel-test--wait
                     (lambda () (equal (buffer-local-value 'default-directory buf) here))))
            ;; It follows the window the client shows, not the home window.
            (tmuxel-test--tmux "respawn-pane" "-k" "-t" "=alpha:2" "-c" there "exec sleep 600")
            (tmuxel-test--tmux "select-window" "-t"
                               (concat "=" (buffer-local-value 'tmuxel--helper buf) ":2"))
            (should (tmuxel-test--wait
                     (lambda () (equal (buffer-local-value 'default-directory buf) there))))
            ;; Turned off, the buffer keeps what it has.
            (let ((tmuxel-track-directory nil))
              (tmuxel-test--tmux "select-window" "-t"
                                 (concat "=" (buffer-local-value 'tmuxel--helper buf) ":1"))
              (tmuxel-reconcile)
              (should (equal (buffer-local-value 'default-directory buf) there))))
        (delete-directory here)
        (delete-directory there)))))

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
                                                   "*deploy logs — tmux work:1 editor*"))))
      (let ((tmuxel-buffer-name-title-width 6))
        (tmuxel-test--tmux "select-pane" "-t" "=work:1" "-T" "tail -f app.log")
        (should (tmuxel-test--wait (lambda () (equal (buffer-name buf)
                                                     "*tail … — tmux work:1 editor*")))))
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
                 (lambda () (string-match-p "tmux zeta:" (buffer-name buf)))))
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

(ert-deftest tmuxel-test-modes-and-floating ()
  "A pane says which mode it is in; a floating chooser is left out;
sending leaves copy mode first, so Enter reaches the program."
  (tmuxel-test--with-server
    (let* ((z1 (tmuxel-test--target "zeta" 0))
           (pane (lambda ()
                   (seq-find (lambda (p) (equal (tmuxel-pane-session-name p) "zeta"))
                             (tmuxel-snapshot-panes (tmuxel-snapshot))))))
      (tmuxel--call "copy-mode" "-t" z1)
      (should (equal (tmuxel-pane-mode (funcall pane)) "copy-mode"))
      (should (equal (substring-no-properties (tmuxel--pane-state (funcall pane)))
                     "copy mode"))
      (tmuxel--call "kill-pane" "-t" z1 "-a")
      ;; cat says a line again once Enter reaches it, whatever the shell.
      (tmuxel--call "respawn-pane" "-k" "-t" z1 "exec cat")
      (tmuxel--call "copy-mode" "-t" z1)
      (tmuxel-send-string-to z1 "sent-line")
      (should (tmuxel-test--wait
               (lambda () (string-match-p "sent-line\nsent-line"
                                          (tmuxel--call "capture-pane" "-p" "-t" z1)))))
      (should-not (tmuxel-pane-in-mode (funcall pane)))
      (when (version<= "3.8" (car (last (split-string (tmuxel--call "-V")))))
        (tmuxel--call "new-pane" "-d" "-t" z1 "-x" "20" "-y" "5")
        (let* ((ids (lambda () (mapcar #'tmuxel-pane-id
                                       (seq-filter (lambda (p) (equal (tmuxel-pane-session-name p) "zeta"))
                                                   (tmuxel-snapshot-panes (tmuxel-snapshot))))))
               (floating (car (last (split-string
                                     (tmuxel--call "list-panes" "-t" z1 "-F" "#{pane_id}"))))))
          ;; A floating shell is shown, and says so ...
          (should (member floating (funcall ids)))
          (should (string-match-p "floating"
                                  (substring-no-properties
                                   (tmuxel--pane-state
                                    (seq-find (lambda (p) (equal (tmuxel-pane-id p) floating))
                                              (tmuxel-snapshot-panes (tmuxel-snapshot)))))))
          ;; ... a floating tree chooser is not.
          (tmuxel--call "choose-tree" "-t" floating)
          (should-not (member floating (funcall ids))))))))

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

;;;; Agent state

(ert-deftest tmuxel-test-agent-urgency ()
  (should (equal (tmuxel-agent-most-urgent '("idle" "working" "done")) "done"))
  (should (equal (tmuxel-agent-most-urgent '("working" "blocked")) "blocked"))
  (should (equal (tmuxel-agent-most-urgent '("mystery" "idle")) "idle"))
  (should-not (tmuxel-agent-most-urgent nil))
  (should (eq (cdr (tmuxel-agent-word "blocked")) 'tmuxel-agent-blocked))
  (should (eq (cdr (tmuxel-agent-word "mystery")) 'tmuxel-agent-working))
  (should-not (tmuxel-agent-word nil)))

(defun tmuxel-test--set-agent (target state)
  "Publish agent STATE on TARGET's active pane, as a hook would."
  (tmuxel-test--tmux "set-option" "-p" "-t" target tmuxel-agent-option state))

(defun tmuxel-test--agent-of (target)
  "Return the agent state published on TARGET's active pane."
  (tmuxel-test--tmux "show-options" "-pqv" "-t" target tmuxel-agent-option))

(ert-deftest tmuxel-test-agent-snapshot ()
  (tmuxel-test--with-server
    (let* ((a1 (tmuxel-test--target "alpha" 0))
           (a2 (tmuxel-test--target "alpha" 1))
           (window (lambda (target)
                     (seq-find (lambda (w) (equal (tmuxel-window-target w) target))
                               (tmuxel-snapshot-windows (tmuxel-snapshot))))))
      (should-not (tmuxel-window-agents (funcall window a1)))
      ;; Two agents in a1, the busy one in the inactive pane: the window
      ;; still shows the one that wants you.
      (tmuxel-test--set-agent a1 "working")
      (tmuxel--call "split-window" "-d" "-t" a1)
      (let ((other (car (seq-remove #'tmuxel-pane-active
                                    (tmuxel-snapshot-window-panes
                                     (tmuxel-snapshot) (car (split-string a1 ":"))
                                     (cadr (split-string a1 ":")))))))
        (tmuxel-test--tmux "set-option" "-p" "-t" (tmuxel-pane-id other)
                           tmuxel-agent-option "blocked"))
      (should (equal (sort (copy-sequence (tmuxel-window-agents (funcall window a1)))
                           #'string<)
                     '("blocked" "working")))
      (should (equal (tmuxel-agent-window-state (funcall window a1)) "blocked"))
      (should (equal (substring-no-properties (tmuxel--window-state (funcall window a1)))
                     "blocked"))
      ;; Panes carry their own state; a pane without one has none.
      (should (equal (sort (delq nil (mapcar #'tmuxel-pane-agent
                                             (tmuxel-snapshot-panes (tmuxel-snapshot))))
                           #'string<)
                     '("blocked" "working")))
      ;; A window linked into a second session counts once.
      (tmuxel-test--set-agent a2 "done")
      (tmuxel-test--tmux "link-window" "-s" a2 "-t" "=zeta:")
      (should (equal (tmuxel-agent--count (tmuxel-snapshot))
                     '(("blocked" . 1) ("done" . 1) ("working" . 1))))
      (let ((tmuxel-agent-counts (tmuxel-agent--count (tmuxel-snapshot))))
        (should (equal (substring-no-properties (tmuxel-agent-summary))
                       "1 blocked 1 done 1 working"))))))

(ert-deftest tmuxel-test-agent-buffer ()
  (tmuxel-test--with-server
    (tmuxel-agent--setup)
    (unwind-protect
        (let* ((tmuxel-monitor t)
               (a2 (tmuxel-test--target "alpha" 1))
               (buf (tmuxel-open a2)))
          (tmuxel-test--client-of buf)
          (should (tmuxel-test--wait (lambda () (process-live-p tmuxel--monitor))))
          ;; A state change arrives through the subscription alone.
          (tmuxel-test--set-agent a2 "working")
          (should (tmuxel-test--wait
                   (lambda () (equal (buffer-local-value 'tmuxel--agent buf) "working"))))
          (should (string-match-p "working" (with-current-buffer buf (tmuxel--lighter))))
          ;; Finished while you look elsewhere: stays done.
          (switch-to-buffer (get-buffer-create "*tmuxel-test-elsewhere*"))
          (tmuxel-test--set-agent a2 "done")
          (should (tmuxel-test--wait
                   (lambda () (equal (buffer-local-value 'tmuxel--agent buf) "done"))))
          (should (equal (tmuxel-test--agent-of a2) "done"))
          ;; `tmuxel-agent-next' goes to it; selecting it marks it seen.
          (tmuxel-agent-next)
          (should (eq (window-buffer (selected-window)) buf))
          (tmuxel-agent--on-selection)
          (should (equal (tmuxel-test--agent-of a2) "idle"))
          (should (equal (buffer-local-value 'tmuxel--agent buf) "idle"))
          ;; Blocked comes before done, and the window on show is skipped.
          (let ((a3 (tmuxel-test--target "alpha" 2)))
            (tmuxel-test--set-agent a3 "done")
            (tmuxel-test--set-agent (tmuxel-test--target "zeta" 0) "blocked")
            (tmuxel-agent-next)
            (should (equal (cdr (buffer-local-value 'tmuxel--home
                                                    (window-buffer (selected-window))))
                           (tmuxel-test--window-id "zeta" 0)))
            (tmuxel-agent-next)
            (should (equal (cdr (buffer-local-value 'tmuxel--home
                                                    (window-buffer (selected-window))))
                           (tmuxel-test--window-id "alpha" 2)))))
      (tmuxel-agent--teardown)
      (when (get-buffer "*tmuxel-test-elsewhere*")
        (kill-buffer "*tmuxel-test-elsewhere*")))))

;;;; Sidebar

(defun tmuxel-test--pane-of (target)
  "Return the id of TARGET's active pane."
  (tmuxel-test--tmux "display-message" "-p" "-t" target "#{pane_id}"))

(ert-deftest tmuxel-test-sidebar-probe ()
  (should (= (tmuxel-sidebar--etime "05:03") 303))
  (should (= (tmuxel-sidebar--etime "02:00:01") 7201))
  (should (= (tmuxel-sidebar--etime "3-00:00:10") 259210))
  (let* ((probe (tmuxel-sidebar--parse-probe
                 (concat "  100   100   100    01:00 ttys001 -zsh\n"
                         "  200   200   200    05:00 ttys002 node /usr/bin/vite --port 5173\n"
                         "  201   200   200    04:59 ttys002 esbuild --service\n"
                         "  300   300     0 1-00:00:00 ??   /sbin/launchd\n"
                         "@@lsof@@\n"
                         "p201\nf10\nn*:24678\n"
                         "p200\nf12\nn127.0.0.1:5173\nf13\nn[::1]:5173\n"
                         "p300\nf3\nn*:22\n")))
         (fg (plist-get probe :fg))
         (ports (plist-get probe :ports)))
    (should (equal (gethash "ttys001" fg) '("-zsh" . 60)))
    ;; The group leader names the foreground job, not its children.
    (should (equal (gethash "ttys002" fg) '("node /usr/bin/vite --port 5173" . 300)))
    ;; Ports are joined to a tty through their process, each port once;
    ;; daemons without a tty are left out.
    (should (equal (gethash "ttys002" ports) '(":24678" ":5173")))
    (should-not (gethash "??" ports))))

(defun tmuxel-test--pane (&rest props)
  "Return a pane record on ttys009 with PROPS.
The defaults come last: of repeated keywords the first one counts."
  (apply #'tmuxel--make-pane
         (append props '(:id "%9" :index 0 :tty "/dev/ttys009"
                         :path "/tmp" :command "zsh"))))

(ert-deftest tmuxel-test-sidebar-pane-status ()
  (let* ((now (truncate (float-time)))
         (probe (lambda (args secs &optional ports)
                  (let ((fg (make-hash-table :test #'equal))
                        (pt (make-hash-table :test #'equal)))
                    (when args (puthash "ttys009" (cons args secs) fg))
                    (when ports (puthash "ttys009" ports pt))
                    (list :fg fg :ports pt))))
         (status (lambda (pane &optional probe)
                   (let ((tmuxel-sidebar--probe probe))
                     (car (tmuxel-sidebar-pane-status pane))))))
    ;; Most urgent first: the agent beats everything.
    (should (eq (funcall status (tmuxel-test--pane :agent "blocked" :cmd-state "failed"))
                'blocked))
    (should (eq (funcall status (tmuxel-test--pane :dead t :dead-status 2)) 'failed))
    (should (eq (funcall status (tmuxel-test--pane :dead t :dead-status 0)) 'ok))
    ;; A listening process makes it serving, even behind the shell.
    (let ((st (let ((tmuxel-sidebar--probe (funcall probe "zsh" 10 '(":8080"))))
                (tmuxel-sidebar-pane-status
                 (tmuxel-test--pane :cmd "python -m http.server 8080 &" :cmd-state "ok")))))
      (should (equal st '(serving "python -m http.server 8080 &" ":8080"))))
    (let ((st (let ((tmuxel-sidebar--probe (funcall probe "node vite" 300 '(":5173"))))
                (tmuxel-sidebar-pane-status (tmuxel-test--pane :command "node")))))
      (should (equal st '(serving "node vite" ":5173 · 5m"))))
    ;; A foreground command: running, timed by the shell hook when it
    ;; published one, else by ps.
    (let ((st (let ((tmuxel-sidebar--probe (funcall probe "make test" 30)))
                (tmuxel-sidebar-pane-status
                 (tmuxel-test--pane :command "make" :cmd "make test" :cmd-state "running"
                                    :cmd-started (- now 600))))))
      (should (equal st '(running "make test" "10m"))))
    (should (equal (let ((tmuxel-sidebar--probe nil))
                     (tmuxel-sidebar-pane-status (tmuxel-test--pane :command "htop")))
                   '(running "htop" "")))
    ;; At the prompt: the last command's result, else idle.
    (should (equal (let ((tmuxel-sidebar--probe (funcall probe "-zsh" 9)))
                     (tmuxel-sidebar-pane-status
                      (tmuxel-test--pane :cmd "make test" :cmd-state "failed" :cmd-status 2
                                         :cmd-finished (- now 120))))
                   '(failed "make test" "exit 2 · 2m")))
    (should (eq (funcall status (tmuxel-test--pane :cmd "ls" :cmd-state "ok")) 'ok))
    (should (equal (funcall status (tmuxel-test--pane)) 'idle))
    ;; A coding agent without the hook: an agent, whatever ports it holds.
    (let ((st (let ((tmuxel-sidebar--probe
                     (funcall probe "/opt/bin/claude.exe --resume" 7200 '(":49486"))))
                (tmuxel-sidebar-pane-status
                 (tmuxel-test--pane :command "claude.exe" :title "✳ Fix the parser"
                                    :host "box")))))
      (should (equal st '(agent "✳ Fix the parser" "claude · 2h")))
      ;; ...and is listed with the agents, its state unknown.
      (let* ((tmuxel-sidebar--probe (funcall probe "claude --resume" 7200))
             (pane (tmuxel-test--pane :command "claude.exe" :title "✳ Fix the parser"
                                      :host "box" :session-id "$0" :session-name "s"
                                      :window-id "@1" :window-index 1 :window-name "w"))
             (snap (tmuxel--make-snapshot
                    :sessions (list (tmuxel--make-session :id "$0" :name "s"))
                    :panes (list pane)))
             (tmuxel-agent-counts nil))
        (should (equal (mapcar (lambda (n) (tmuxel-pane-id (car n)))
                               (tmuxel-sidebar-agents snap))
                       '("%9")))
        (with-temp-buffer
          (tmuxel-sidebar--insert-agent (car (tmuxel-sidebar-agents snap)) 0)
          (should (string-match-p "^   [◇∙?] ✳ Fix the parser +s:1\n     state unknown · claude · 2h\n\\'"
                                  (buffer-substring-no-properties (point-min) (point-max)))))))
    ;; Window and session roll-ups.
    (should (eq (tmuxel-sidebar--most-urgent '(idle serving failed running)) 'failed))
    (should (eq (tmuxel-sidebar--most-urgent '(idle done working)) 'done))
    (should (eq (tmuxel-sidebar--most-urgent nil) 'idle))))

(ert-deftest tmuxel-test-sidebar ()
  (tmuxel-test--with-server
    (let* ((a1 (tmuxel-test--target "alpha" 0))
           (a2 (tmuxel-test--target "alpha" 1))
           (z1 (tmuxel-test--target "zeta" 0))
           (parent (tmuxel-test--pane-of a1))
           (child (tmuxel-test--pane-of a2))
           (tmuxel-sidebar--probe nil)
           (tmuxel-sidebar--folded (make-hash-table :test #'equal)))
      ;; a1 runs an agent that opened a2's agent; z1 runs one of its own.
      (tmuxel-test--tmux "set-option" "-p" "-t" parent tmuxel-agent-option "working")
      (tmuxel-test--tmux "set-option" "-p" "-t" parent tmuxel-agent-name-option "claude")
      (tmuxel-test--tmux "set-option" "-p" "-t" parent tmuxel-agent-time-option
                         (number-to-string (- (truncate (float-time)) 120)))
      (tmuxel-test--tmux "set-option" "-p" "-t" child tmuxel-agent-option "blocked")
      (tmuxel-test--tmux "set-option" "-p" "-t" child "@spawned_by" parent)
      (tmuxel-test--tmux "set-option" "-p" "-t" child "@spawned_name" "reviewer")
      (tmuxel-test--set-agent z1 "done")
      ;; a3 gets a second pane running a long command.
      (let ((pane (tmuxel-test--tmux "split-window" "-d" "-P" "-F" "#{pane_id}"
                                     "-t" (tmuxel-test--target "alpha" 2) "exec sleep 300")))
        ;; It starts through sh -c, a shell, for a moment.
        (should (tmuxel-test--wait
                 (lambda () (equal (tmuxel-test--tmux "display-message" "-p" "-t" pane
                                                      "#{pane_current_command}")
                                   "sleep")))))
      (let* ((snap (tmuxel-snapshot))
             (tree (tmuxel-sidebar-agents snap)))
        ;; Session order (zeta $0 first), the child nested under its parent.
        (should (equal (mapcar (lambda (n) (tmuxel-pane-agent (car n))) tree)
                       '("done" "working")))
        (should (equal (mapcar (lambda (n) (tmuxel-pane-id (car n)))
                               (cdr (nth 1 tree)))
                       (list child)))
        (with-temp-buffer
          (let ((tmuxel-agent-counts (tmuxel-agent--count snap)))
            (tmuxel-sidebar--render snap))
          (let ((text (buffer-substring-no-properties (point-min) (point-max))))
            (should (string-match-p "^ ▼ agents +1 blocked 1 done 1 working$" text))
            (should (string-match-p "^   ✓ z1 +zeta:0$" text))
            (should (string-match-p "^ ▼ ● a1 +alpha:0$" text))
            (should (string-match-p "^ │   working 2m · claude$" text))
            (should (string-match-p "^ └── ◆ reviewer +alpha:1$" text))
            (should (string-match-p "^ ▼ tmux +2s 4w [0-9]+p$" text))
            ;; Sessions roll up their most urgent window.
            (should (string-match-p "^ ▼ ✓ zeta +1 window$" text))
            (should (string-match-p "^ ▼ ◆ alpha +3 windows$" text))
            ;; One-pane windows are one row; the agent's state is theirs.
            (should (string-match-p "^ └── 0 ✓ z1 +done$" text))
            (should (string-match-p "^ ├── 1 ◆ a2 +reviewer · blocked$" text))
            ;; A window with panes folds out into them.
            (should (string-match-p "^ └─▼ 2 ● a3 +2 panes$" text))
            ;; Without the probe, the command is tmux's pane_current_command.
            (should (string-match-p "^ +└── 1 ● sleep$" text)))
          ;; Rows: agents first, then sessions, windows and panes.
          (let ((targets (mapcar (lambda (pos) (get-text-property pos 'tmuxel-target))
                                 (tmuxel-sidebar--row-starts))))
            (should (equal (seq-take targets 3) (list (tmuxel-test--pane-of z1) parent child)))
            (should (member (tmuxel-test--session-id "alpha") targets))
            (should (member a2 targets)))
          ;; n/p walk rows; TAB on a pane folds its window.
          (goto-char (point-min))
          (tmuxel-sidebar--move 1)
          (should (equal (get-text-property (point) 'tmuxel-target) (tmuxel-test--pane-of z1)))
          (let ((tmuxel-sidebar--snap snap)
                (a3-wid (tmuxel-test--window-id "alpha" 2)))
            (goto-char (point-min))
            (re-search-forward "● sleep$")
            (should (equal (tmuxel-sidebar--fold-id) a3-wid))
            (puthash a3-wid 'folded tmuxel-sidebar--folded)
            (erase-buffer)
            (tmuxel-sidebar--render snap)
            (should (string-match-p "^ └─▶ 2 ● a3 +2 panes$" (buffer-string)))
            (should-not (string-match-p "● sleep$" (buffer-string)))
            ;; Folding a session hides its windows.
            (puthash (tmuxel-test--session-id "alpha") 'folded tmuxel-sidebar--folded)
            (erase-buffer)
            (tmuxel-sidebar--render snap)
            (should (string-match-p "^ ▶ ◆ alpha" (buffer-string)))
            (should-not (string-match-p "1 ◆ a2" (buffer-string)))
            (clrhash tmuxel-sidebar--folded)
            (erase-buffer)
            (tmuxel-sidebar--render snap))
          ;; RET on an agent opens its window, with its pane selected.
          (goto-char (tmuxel-sidebar--find parent))
          (let ((buf (tmuxel-sidebar-open)))
            (should (equal (buffer-local-value 'tmuxel--home buf)
                           (cons (tmuxel-test--session-id "alpha")
                                 (tmuxel-test--window-id "alpha" 0))))))))))

(ert-deftest tmuxel-test-sidebar-extent ()
  "The tmux heading's counts: each window once, helpers left out."
  (let* ((pane (lambda (session window id)
                 (tmuxel--make-pane :id id :window-id window :session-name session)))
         (snap (tmuxel--make-snapshot
                :sessions (list (tmuxel--make-session :id "$0" :name "a")
                                (tmuxel--make-session :id "$1" :name "b"))
                :panes (list (funcall pane "a" "@0" "%0") (funcall pane "a" "@0" "%1")
                             (funcall pane "a" "@1" "%2")
                             ;; @1 is linked into b too.
                             (funcall pane "b" "@1" "%2")
                             (funcall pane (concat tmuxel-helper-prefix "x") "@0" "%0"))))
         (tmuxel-sidebar--held nil) (tmuxel-sidebar--marked nil))
    (should (equal (tmuxel-sidebar--extent snap) "2s 2w 3p"))
    (let ((tmuxel-sidebar--marked '("%0")))
      (should (equal (tmuxel-sidebar--extent snap) "1 marked · 2s 2w 3p")))
    ;; Icons, where there are any, for the letters.
    (let ((tmuxel-icon-functions
           (list (lambda (kind _) (cdr (assq kind '((sessions . "S") (windows . "W")
                                                    (panes . "P"))))))))
      (should (equal (tmuxel-sidebar--extent snap) "S 2  W 2  P 3")))))

(ert-deftest tmuxel-test-sidebar-companion ()
  "The second bar marks a pane's row, its window's and its session's."
  (tmuxel-test--with-server
    (let* ((a1 (tmuxel-test--target "alpha" 0))
           (pane (tmuxel-test--pane-of a1))
           (tmuxel-sidebar--probe nil)
           (tmuxel-sidebar--folded (make-hash-table :test #'equal))
           (tmuxel-sidebar--shown (make-hash-table :test #'equal))
           (lines (lambda ()
                    (with-temp-buffer
                      (tmuxel-sidebar--render (tmuxel-snapshot))
                      (let (out)
                        (dolist (pos (tmuxel-sidebar--row-starts) (nreverse out))
                          (goto-char pos)
                          (push (cons (get-text-property pos 'tmuxel-target)
                                      (buffer-substring-no-properties pos (+ pos 2)))
                                out)))))))
      (tmuxel-test--set-agent a1 "working")
      (puthash (tmuxel-test--window-id "alpha" 0) 'selected tmuxel-sidebar--shown)
      ;; Without the function there is no column for it.
      (let ((tmuxel-sidebar-companion-function nil))
        (should (equal (cdr (assoc pane (funcall lines))) "▌ ")))
      (let* ((tmuxel-sidebar-companion-function
              (lambda (p) (equal (tmuxel-pane-id p) pane)))
             (rows (funcall lines)))
        (should (equal (cdr (assoc pane rows)) "▌▌"))
        (should (equal (cdr (assoc a1 rows)) "▌▌"))
        (should (equal (cdr (assoc (tmuxel-test--session-id "alpha") rows)) " ▌"))
        (should (equal (cdr (assoc (tmuxel-test--target "alpha" 1) rows)) "  "))
        (should (equal (cdr (assoc (tmuxel-test--session-id "zeta") rows)) "  ")))
      ;; Bars off: no columns, and the rows still say what is on screen.
      (let* ((tmuxel-sidebar-bars nil)
             (tmuxel-sidebar-companion-function
              (lambda (p) (equal (tmuxel-pane-id p) pane)))
             (rows (funcall lines)))
        (should (equal (cdr (assoc pane rows)) "  "))
        (with-temp-buffer
          (tmuxel-sidebar--render (tmuxel-snapshot))
          (goto-char (tmuxel-sidebar--find a1))
          (should (eq (get-text-property (point) 'tmuxel-shown) 'selected))
          (should (get-text-property (point) 'tmuxel-companion))
          (goto-char (tmuxel-sidebar--find (tmuxel-test--target "alpha" 1)))
          (should-not (get-text-property (point) 'tmuxel-shown))
          (should-not (get-text-property (point) 'tmuxel-companion))))
      ;; The bar is not indentation: ^ on the window finds its session.
      (let ((tmuxel-sidebar-companion-function
             (lambda (p) (equal (tmuxel-pane-id p) pane))))
        (with-temp-buffer
          (tmuxel-sidebar--render (tmuxel-snapshot))
          (goto-char (tmuxel-sidebar--find a1))
          (tmuxel-sidebar-up)
          (should (equal (get-text-property (point) 'tmuxel-target)
                         (tmuxel-test--session-id "alpha")))))
      ;; An error in it costs the bar, not the sidebar.
      (let ((tmuxel-sidebar-companion-function (lambda (_) (error "No"))))
        (should (equal (cdr (assoc pane (funcall lines))) "▌ "))))))

(ert-deftest tmuxel-test-settle ()
  "A new terminal is waited for until it stops changing, up to a limit."
  (let* ((noninteractive nil)
         (settle (lambda (script)
                   (let ((buffer (generate-new-buffer " *tmuxel-test-settle*"))
                         (start (float-time)))
                     (save-window-excursion
                       (switch-to-buffer buffer)
                       (let ((proc (start-process "settle" buffer "sh" "-c" script)))
                         (set-process-query-on-exit-flag proc nil)
                         (unwind-protect
                             (progn (tmuxel-settle buffer)
                                    (cons (- (float-time) start) (buffer-string)))
                           (delete-process proc)
                           (kill-buffer buffer))))))))
    ;; Pieces that follow closely are waited for, silence is not.
    (let* ((tmuxel-settle-time 5)
           (result (funcall settle "sleep 0.2; echo bar; sleep 0.03; echo text; sleep 30")))
      (should (equal (cdr result) "bar\ntext\n"))
      (should (< (car result) 3)))
    ;; One that never stops takes the limit.
    (let* ((tmuxel-settle-time 0.4)
           (result (funcall settle "while :; do echo x; sleep 0.02; done")))
      (should (<= 0.4 (car result) 2)))
    (let ((tmuxel-settle-time nil))
      (should (equal (cdr (funcall settle "sleep 0.2; echo bar; sleep 30")) "")))))

(ert-deftest tmuxel-test-sidebar-redraw-hook ()
  "The hook runs in the sidebar after a redraw, when the text changed."
  (tmuxel-test--with-server
    (let ((tmuxel-sidebar-buffer-name " *tmuxel-test-hook*")
          (tmuxel-sidebar--probe nil)
          (tmuxel-sidebar--folded (make-hash-table :test #'equal))
          (runs nil))
      (with-current-buffer (get-buffer-create tmuxel-sidebar-buffer-name)
        (unwind-protect
            (let ((tmuxel-sidebar-redraw-hook
                   (list (lambda () (push (cons (current-buffer) (buffer-size)) runs))))
                  (snap (tmuxel-snapshot)))
              (tmuxel-sidebar--redraw snap)
              (should (equal runs (list (cons (current-buffer) (buffer-size)))))
              (should (> (buffer-size) 0))
              (tmuxel-sidebar--redraw snap)
              (should (length= runs 1)))
          (kill-buffer))))))

(ert-deftest tmuxel-test-sidebar-main-window ()
  "Rows open in the last ordinary window, not in a side window."
  (save-window-excursion
    (delete-other-windows)
    (let* ((main (selected-window))
           (side (display-buffer-in-side-window
                  (get-buffer-create " *tmuxel-side*") '((side . right))))
           (bar (display-buffer-in-side-window
                 (get-buffer-create " *tmuxel-bar*") '((side . left)))))
      ;; As a restored layout leaves it: a side window, not dedicated.
      (set-window-dedicated-p side nil)
      (select-window main)
      (select-window side)
      (select-window bar)
      (should (eq (tmuxel-sidebar--main-window) main)))))

(ert-deftest tmuxel-test-sidebar-folding-and-icons ()
  (tmuxel-test--with-server
    (let* ((a1 (tmuxel-test--target "alpha" 0))
           (a2 (tmuxel-test--target "alpha" 1))
           (parent (tmuxel-test--pane-of a1))
           (child (tmuxel-test--pane-of a2))
           (tmuxel-sidebar--probe nil)
           (tmuxel-sidebar--folded (make-hash-table :test #'equal))
           (tmuxel-sidebar-initially-folded nil)
           (tmuxel-icon-functions nil))
      (tmuxel-test--tmux "set-option" "-p" "-t" parent tmuxel-agent-option "working")
      (tmuxel-test--tmux "set-option" "-p" "-t" child tmuxel-agent-option "blocked")
      (tmuxel-test--tmux "set-option" "-p" "-t" child "@spawned_by" parent)
      (let ((pane (tmuxel-test--tmux "split-window" "-d" "-P" "-F" "#{pane_id}"
                                     "-t" (tmuxel-test--target "alpha" 2) "exec sleep 300")))
        (should (tmuxel-test--wait
                 (lambda () (equal (tmuxel-test--tmux "display-message" "-p" "-t" pane
                                                      "#{pane_current_command}")
                                   "sleep")))))
      (let* ((snap (tmuxel-snapshot))
             (tmuxel-agent-counts (tmuxel-agent--count snap))
             (render (lambda ()
                       (with-temp-buffer
                         (tmuxel-sidebar--render snap)
                         (buffer-substring-no-properties (point-min) (point-max))))))
        ;; What starts folded: the tmux section, and an agent's tasks.
        (let ((tmuxel-sidebar-initially-folded '(tmux agent)))
          (let ((text (funcall render)))
            (should (string-match-p "^ ▶ tmux +[0-9]+s [0-9]+w [0-9]+p$" text))
            (should-not (string-match-p "alpha" (replace-regexp-in-string "alpha:[0-9]" "" text)))
            ;; The folded agent counts what it hides; its child is hidden.
            (should (string-match-p "^ ▶ ● a1 +alpha:0$" text))
            (should (string-match-p "^     1 agent$" text))
            (should-not (string-match-p "blocked$" text)))
          ;; Unfolding by hand wins over the default.
          (puthash 'tmux 'open tmuxel-sidebar--folded)
          (should (string-match-p "^ ▼ tmux" (funcall render)))
          (clrhash tmuxel-sidebar--folded))
        ;; Icons from `tmuxel-icon-functions', in the status face's colour.
        (let ((tmuxel-icon-functions
               (list (lambda (kind object)
                       (pcase kind
                         ('session (concat "S" (tmuxel-session-name object)))
                         ('window "W")
                         ('pane "P"))))))
          (should (string-match-p "^ ▼ ◆ Salpha alpha +3 windows$" (funcall render)))
          (should (string-match-p "^ ├── 1 ◆ P a2 " (funcall render)))
          (should (string-match-p "^ └─▼ 2 ● W a3 +2 panes$" (funcall render)))
          (let ((cands (tmuxel-candidates snap '(window pane))))
            (should (equal (tmuxel-candidate-icon (car cands)) "W"))
            (should (equal (tmuxel-candidate-icon
                            (cdr (get-text-property 0 'multi-category (car cands))))
                           "W"))
            (should (string-match-p "P " (get-text-property
                                          0 'tmuxel-display
                                          (seq-find (lambda (c) (eq (car (get-text-property 0 'multi-category c))
                                                                    'tmuxel-pane))
                                                    cands))))))
        (should-not (tmuxel-candidate-icon (car (tmuxel-candidates snap '(window)))))
        ;; Levels, in the sidebar buffer itself.
        (let ((buffer (get-buffer-create tmuxel-sidebar-buffer-name)))
          (unwind-protect
              (with-current-buffer buffer
                (setq tmuxel-sidebar--snap snap)
                (puthash "$999" 'folded tmuxel-sidebar--folded)
                (tmuxel-sidebar--redraw snap)
                ;; A node tmux no longer has is forgotten.
                (should-not (gethash "$999" tmuxel-sidebar--folded))
                (should (= (tmuxel-sidebar--level) 3))
                (tmuxel-sidebar-cycle-levels)
                (should (= (tmuxel-sidebar--level) 1))
                (should (string-match-p "^ ▶ ◆ alpha" (buffer-string)))
                (should (string-match-p "^ ▶ ● a1" (buffer-string)))
                (tmuxel-sidebar-cycle-levels)
                (should (= (tmuxel-sidebar--level) 2))
                (should (string-match-p "^ └─▶ 2 ● a3 +2 panes$" (buffer-string)))
                (should-not (string-match-p "● sleep$" (buffer-string)))
                (tmuxel-sidebar-show-level 3)
                (should (string-match-p "● sleep$" (buffer-string)))
                ;; ^ climbs from a pane to its window, then its session.
                (goto-char (point-min))
                (re-search-forward "● sleep$")
                (tmuxel-sidebar-up)
                (should (looking-at " └─▼ 2 "))
                (tmuxel-sidebar-up)
                (should (looking-at " ▼ ◆ alpha"))
                ;; N and P stop at headings, agents and sessions only.
                (goto-char (point-min))
                (let ((stops (list (point))))
                  (while (progn (tmuxel-sidebar-next-top 1) (/= (point) (car stops)))
                    (push (point) stops))
                  (dolist (pos stops)
                    (goto-char pos)
                    (should (looking-at "\\(?: [▼▶]\\|  \\) ?[^ ├└│]")))
                  (should (= (length (seq-filter
                                      (lambda (pos) (goto-char pos)
                                        (looking-at " [▼▶] \\(agents\\|tmux\\)"))
                                      stops))
                             2))
                  ;; Back over the same stops.
                  (goto-char (car stops))
                  (dolist (pos (cdr stops))
                    (tmuxel-sidebar-previous-top 1)
                    (should (= (point) pos)))
                  ;; From inside alpha, its own row comes first.
                  (re-search-forward "● sleep$")
                  (tmuxel-sidebar-previous-top 1)
                  (should (looking-at " ▼ ◆ alpha")))
                ;; TAB on a section heading folds it.
                (goto-char (point-min))
                (search-forward "tmux")
                (tmuxel-sidebar-toggle)
                (should (looking-at " ▶ tmux"))
                (should-not (string-match-p "● sleep$" (buffer-string))))
            (kill-buffer buffer)))))))

(ert-deftest tmuxel-test-sidebar-redraw ()
  (tmuxel-test--with-server
    (let ((a2 (tmuxel-test--target "alpha" 1))
          (buf (get-buffer-create tmuxel-sidebar-buffer-name))
          (tmuxel-sidebar--probe nil)
          (tmuxel-sidebar--folded (make-hash-table :test #'equal)))
      (unwind-protect
          (let ((side (split-window)))
            (with-current-buffer buf (tmuxel-sidebar-mode))
            (set-window-buffer side buf)
            ;; Until the tree settles: a new pane runs sh -c, then its shell.
            (let ((tick -1) (n 0))
              (while (and (< n 50) (/= tick (buffer-modified-tick buf)))
                (setq tick (buffer-modified-tick buf) n (1+ n))
                (sleep-for 0.1)
                (tmuxel-sidebar--redraw (tmuxel-snapshot))))
            ;; The cursor on window a2's row, a few columns in.
            (with-current-buffer buf
              (goto-char (tmuxel-sidebar--find a2))
              (move-to-column 6)
              (set-window-point side (point)))
            (let ((line (with-current-buffer buf (line-number-at-pos (window-point side))))
                  (tick (buffer-modified-tick buf))
                  (on-a2 (lambda ()
                           (with-current-buffer buf
                             (save-excursion
                               (goto-char (window-point side))
                               (list (get-text-property (point) 'tmuxel-target)
                                     (line-number-at-pos) (current-column)))))))
              ;; Nothing changed: the buffer is left alone.
              (tmuxel-sidebar--redraw (tmuxel-snapshot))
              (should (= tick (buffer-modified-tick buf)))
              ;; An agent appears above ("none" becomes its two lines):
              ;; the cursor rides along on the same row and column.
              (tmuxel-test--set-agent (tmuxel-test--target "zeta" 0) "working")
              (tmuxel-sidebar--redraw (tmuxel-snapshot))
              (should (equal (funcall on-a2) (list a2 (1+ line) 6)))
              ;; A new session appears, below: nothing moves.
              (tmuxel-test--tmux "new-session" "-d" "-s" "beta")
              (tmuxel-sidebar--redraw (tmuxel-snapshot))
              (should (string-match-p "^ ▼ . beta" (with-current-buffer buf (buffer-string))))
              (should (equal (funcall on-a2) (list a2 (1+ line) 6))))
            ;; On a heading, which belongs to no row: the same line.
            (with-current-buffer buf (set-window-point side (point-min)))
            (tmuxel-test--set-agent (tmuxel-test--target "alpha" 0) "blocked")
            (tmuxel-sidebar--redraw (tmuxel-snapshot))
            (should (= (window-point side) (point-min)))
            (delete-window side))
        (kill-buffer buf)))))

(defun tmuxel-test--cursor (from column windows &optional before after section)
  "Return where the cursor ends up when the tree changes under it.
WINDOWS are the trees before and after: lists of (SESSION WINDOW PANE...),
numbers; an agent runs in every pane.  The cursor is at COLUMN of the row
of target FROM in SECTION; BEFORE and AFTER run before each is drawn.
The result is (TARGET SECTION COLUMN)."
  (let ((tmuxel-sidebar--folded (make-hash-table :test #'equal))
        (tmuxel-sidebar--probe nil) (tmuxel-sidebar--shown nil)
        (tmuxel-icon-functions nil) (tmuxel-sidebar--width 60)
        (tmuxel-sidebar--snap nil) place
        (snap
         (lambda (rows)
           (tmuxel--make-snapshot
            :sessions (mapcar (lambda (n) (tmuxel--make-session
                                           :id (format "$%d" n) :name (format "s%d" n)))
                              (seq-uniq (mapcar #'car rows)))
            :windows (mapcar (pcase-lambda (`(,s ,w . ,panes))
                               (tmuxel--make-window
                                :id (format "@%d" w) :index w :name (format "w%d" w)
                                :session-id (format "$%d" s) :session-name (format "s%d" s)
                                :panes (length panes)))
                             rows)
            :panes (mapcan (pcase-lambda (`(,s ,w . ,panes))
                             (mapcar (lambda (p)
                                       (tmuxel-test--pane
                                        :id (format "%%%d" p) :index p :agent "idle"
                                        :session-id (format "$%d" s)
                                        :session-name (format "s%d" s)
                                        :window-id (format "@%d" w) :window-index w
                                        :window-name (format "w%d" w)))
                                     panes))
                           rows)))))
    (with-temp-buffer
      (when before (funcall before))
      (tmuxel-sidebar--render (setq tmuxel-sidebar--snap (funcall snap (car windows))))
      (goto-char (tmuxel-sidebar--find from section))
      (move-to-column column)
      (setq place (tmuxel-sidebar--place (point)))
      (erase-buffer)
      (when after (funcall after))
      (tmuxel-sidebar--render (setq tmuxel-sidebar--snap (funcall snap (cadr windows))))
      (goto-char (tmuxel-sidebar--restore place))
      (list (get-text-property (point) 'tmuxel-target) (tmuxel-sidebar--section (point))
            (current-column)))))

(ert-deftest tmuxel-test-sidebar-cursor ()
  "When its row goes, the cursor does as after deleting a line."
  (let ((all '((1 1 1) (1 2 2) (1 3 3) (2 4 4))))
    (pcase-dolist
        (`(,from ,section ,now ,to)
         '(;; The row below, though its agent's rows above went as well.
           ("$1:@2" tmux ((1 1 1) (1 3 3) (2 4 4)) "$1:@3")
           ("$1:@3" tmux ((1 1 1) (1 2 2) (2 4 4)) "$2")
           ;; Nothing below: the row above.
           ("$2:@4" tmux ((1 1 1) (1 2 2) (1 3 3)) "$1:@3")
           ("$2" tmux ((1 1 1) (1 2 2) (1 3 3)) "$1:@3")
           ;; A session goes with all that is under it.
           ("$1" tmux ((2 4 4)) "$2")
           ;; Agents, without leaving their section.
           ("%2" agents ((1 1 1) (1 3 3) (2 4 4)) "%3")
           ("%4" agents ((1 1 1) (1 2 2) (1 3 3)) "%3")
           ;; A window that moved is not followed.
           ("$1:@2" tmux ((1 1 1) (1 3 3) (2 4 4) (2 2 2)) "$1:@3")
           ;; Still there.
           ("$2:@4" tmux ((1 3 3) (2 4 4)) "$2:@4")))
      (should (equal (tmuxel-test--cursor from 6 (list all now) nil nil section)
                     (list to section 6)))))
  ;; An agent's pane is in both sections: the cursor stays in its own.
  (dolist (section '(agents tmux))
    (should (equal (tmuxel-test--cursor "%2" 4 '(((1 1 1 2)) ((1 1 1 2) (1 2 3))) nil nil section)
                   (list "%2" section 4))))
  ;; A pane that goes; the window, when it was the last but one.
  (should (equal (tmuxel-test--cursor "%2" 4 '(((1 1 1 2 3)) ((1 1 1 3))) nil nil 'tmux)
                 '("%3" tmux 4)))
  (should (equal (tmuxel-test--cursor "%1" 4 '(((1 1 1 2)) ((1 1 1))) nil nil 'tmux)
                 '("$1:@1" tmux 4)))
  ;; Folded away: the row that holds it.
  (should (equal (tmuxel-test--cursor "%2" 4 '(((1 1 1 2) (2 3 3)) ((1 1 1 2) (2 3 3))) nil
                                      (lambda () (puthash "$1" 'folded tmuxel-sidebar--folded))
                                      'tmux)
                 '("$1" tmux 4))))

(ert-deftest tmuxel-test-sidebar-cursor-heading ()
  "The cursor on a heading stays on it when rows above go."
  (with-temp-buffer
    (let ((tmuxel-sidebar--folded (make-hash-table :test #'equal))
          (tmuxel-sidebar--probe nil) (tmuxel-sidebar--shown nil)
          (pane (tmuxel-test--pane :id "%1" :agent "idle" :session-id "$1" :session-name "s"
                                   :window-id "@1" :window-index 1 :window-name "w"))
          place)
      (tmuxel-sidebar--render (tmuxel--make-snapshot :panes (list pane)))
      (goto-char (tmuxel-sidebar--fold-pos 'tmux))
      (setq place (tmuxel-sidebar--place (point)))
      (erase-buffer)
      (tmuxel-sidebar--render (tmuxel--make-snapshot))
      (goto-char (tmuxel-sidebar--restore place))
      (should (eq (get-text-property (point) 'tmuxel-fold) 'tmux)))))

(ert-deftest tmuxel-test-terminal ()
  "A new shell goes last in its session, whatever indexes are free."
  (tmuxel-test--with-server
    (let ((names (lambda (session)
                   (split-string (tmuxel-test--tmux "list-windows" "-t" (concat "=" session)
                                                    "-F" "#{window_index}")
                                 "\n" t)))
          (home (lambda (buffer) (car (buffer-local-value 'tmuxel--home buffer))))
          (default-directory (file-name-as-directory (file-truename temporary-file-directory))))
      ;; A gap in alpha, 0 _ 2.
      (tmuxel--call "kill-window" "-t" (tmuxel-test--target "alpha" 1))
      (let* ((tmuxel-terminal-session "alpha")
             (buffer (tmuxel-terminal)))
        (should (equal (funcall home buffer) (tmuxel-test--session-id "alpha")))
        (should (equal (funcall names "alpha") '("0" "2" "3")))
        (should (equal (cdr (buffer-local-value 'tmuxel--home buffer))
                       (tmuxel-test--window-id "alpha" 3)))
        (should (tmuxel-test--wait
                 (lambda ()
                   (equal (file-name-as-directory
                           (tmuxel-test--tmux "display-message" "-p" "-t"
                                              (tmuxel-test--target "alpha" 3)
                                              "#{pane_current_path}"))
                          default-directory)))))
      ;; By default the first session; a remote directory is left out.
      (let ((tmuxel-terminal-session nil) (default-directory "/ssh:nowhere.invalid:/tmp/"))
        (should (equal (funcall home (tmuxel-terminal)) (tmuxel-test--session-id "zeta"))))
      ;; Named, but not there yet.
      (let* ((tmuxel-terminal-session "scratch") (buffer (tmuxel-terminal)))
        (should (equal (funcall home buffer) (tmuxel-test--session-id "scratch")))
        (should (length= (funcall names "scratch") 1))))))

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
      (tmuxel--call "respawn-pane" "-k" "-t" a2 "exec sleep 61")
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

;;;; Sidebar: agent details, tasks, marks, actions

(ert-deftest tmuxel-test-sidebar-note ()
  "A note has a line under the agent's name, and all of it in the tooltip."
  (let ((tmuxel-sidebar--shown nil)
        (tmuxel-icon-functions nil)
        (note (concat "waiting for Sam " (make-string 80 ?x))))
    (dolist (n (list nil note))
      (with-temp-buffer
        (tmuxel-sidebar--insert-agent
         (list (tmuxel-test--pane :agent "idle" :agent-session "parser" :agent-note n
                                  :session-id "$0" :session-name "s" :window-id "@1"
                                  :window-index 1 :window-name "w"))
         0)
        (let ((lines (split-string (buffer-string) "\n" t)))
          (should (= (length lines) (if n 3 2)))
          (should (string-match-p "parser" (car lines)))
          (should (string-match-p "idle" (car (last lines))))
          (when n
            (should (string-match-p "\\`     [✎#] waiting for Sam x+…\\'" (nth 1 lines)))
            (should (string-prefix-p note (get-text-property 1 'help-echo)))))))))

(ert-deftest tmuxel-test-note ()
  "A note is one line on the pane, whatever is in it; an empty one goes."
  (tmuxel-test--with-server
    (let* ((target (tmuxel-test--target "alpha" 1))
           (id (tmuxel-test--pane-of target))
           (ask (lambda (answer)
                  (cl-letf (((symbol-function 'read-string) (lambda (&rest _) answer)))
                    (tmuxel-action-note target))
                  (tmuxel-pane-agent-note
                   (seq-find (lambda (p) (equal (tmuxel-pane-id p) id))
                             (tmuxel-snapshot-panes (tmuxel-snapshot)))))))
      (should (equal (funcall ask "  waiting for Sam\n on #{pane_id}  ") "waiting for Sam on #{pane_id}"))
      (should (equal (funcall ask "- 50% #[bold] \"é\" 'ok' $HOME;") "- 50% #[bold] \"é\" 'ok' $HOME;"))
      (should-not (funcall ask " ")))))

(ert-deftest tmuxel-test-sidebar-agent-details ()
  (let* ((now (truncate (float-time)))
         (pane (tmuxel-test--pane :agent "working" :agent-name "claude" :agent-at (- now 180)
                                  :agent-model "Opus 5.5 (1M context)" :agent-effort "xhigh"
                                  :agent-cost "4.1234" :agent-ctx 92
                                  :agent-session "parser-fix" :title "✳ Something"
                                  :session-id "$0" :session-name "s"
                                  :window-id "@1" :window-index 1 :window-name "w"))
         (tmuxel-sidebar--shown nil))
    (with-temp-buffer
      (tmuxel-sidebar--insert-agent (list pane) 0)
      (let ((text (buffer-substring-no-properties (point-min) (point-max))))
        ;; The agent's own session name labels it; the model loses its
        ;; parenthetical; cost and context use get a line of their own.
        (should (string-match-p "^   ● parser-fix +s:1\n" text))
        (should (string-match-p "^     working 3m · Opus 5\\.5 xhigh\n" text))
        (should (string-match-p "^     \\$4\\.12 · ctx 92%\n\\'" text)))
      (goto-char (point-min))
      (search-forward "ctx 92%")
      (should (memq 'tmuxel-sidebar-full (get-text-property (1- (point)) 'face))))
    ;; A gauge takes the place of "ctx"; any use shows, part use never fills it.
    (let ((tmuxel-sidebar-gauge 5) (tmuxel-icon-functions nil))
      (should (equal (substring-no-properties (tmuxel-sidebar--context 1)) "╾──── 1%"))
      (should (equal (substring-no-properties (tmuxel-sidebar--context 0)) "───── 0%"))
      (should (equal (substring-no-properties (tmuxel-sidebar--context 57)) "━━━── 57%"))
      (should (equal (substring-no-properties (tmuxel-sidebar--context 95)) "━━━━╾ 95%"))
      (should (equal (substring-no-properties (tmuxel-sidebar--context 100)) "━━━━━ 100%")))))

(ert-deftest tmuxel-test-sidebar-gauge-width ()
  "A gauge is shorter in a narrow sidebar, whatever it shows."
  (let ((tmuxel-sidebar-gauge 10))
    (pcase-dolist (`(,width ,cells) '((60 10) (42 10) (38 6) (36 4) (20 4)))
      (let ((tmuxel-sidebar--width width))
        (should (= (tmuxel-sidebar--gauge-cells) cells))
        (dolist (percent '(0 1 50 99 100))
          (should (= (string-width (tmuxel-sidebar--context percent))
                     (+ cells 1 (length (format "%d%%" percent)))))))))
  (let ((tmuxel-sidebar-gauge 3) (tmuxel-sidebar--width 60))
    (should (= (tmuxel-sidebar--gauge-cells) 3)))
  (let ((tmuxel-sidebar-gauge nil))
    (should (= (tmuxel-sidebar--gauge-cells) 0))))

(defun tmuxel-test--agents-text (&rest panes)
  "Return the agents section's rows for PANES, plists for `tmuxel-test--pane'."
  (let ((tmuxel-sidebar--probe nil) (tmuxel-icon-functions
                                     (list (lambda (kind _) (and (eq kind 'agent-pane) "R"))))
        (tmuxel-sidebar--shown nil) (tmuxel-sidebar--width 50)
        (tmuxel-sidebar-agent-functions
         (list (lambda (pane) (and (equal (tmuxel-pane-id pane) "%2") "+1")))))
    (with-temp-buffer
      (tmuxel-sidebar--insert-agents
       (mapcar (lambda (p) (list (apply #'tmuxel-test--pane (append p '(:window-name "w")))))
               panes))
      (split-string (buffer-substring-no-properties (point-min) (point-max)) "\n" t))))

(ert-deftest tmuxel-test-sidebar-columns ()
  "With `tmuxel-sidebar-columns' figures are in columns, gaps kept."
  (let ((one '(:id "%1" :session-id "$0" :agent "idle" :agent-cost "4.1" :agent-ctx 7))
        (two '(:id "%2" :session-id "$0" :agent "idle" :agent-cost "123.4" :agent-ctx 0))
        (none '(:id "%3" :session-id "$0" :agent "idle"))
        (third (lambda (lines) (seq-filter (lambda (l) (string-match-p "[$+]" l)) lines))))
    (should (equal (funcall third (tmuxel-test--agents-text one two none))
                   '("     $4.10 · ctx 7%" "     $123.40 · +1")))
    (let ((tmuxel-sidebar-columns t))
      (should (equal (funcall third (tmuxel-test--agents-text one two none))
                     '("       $4.10  ctx  7%" "     $123.40           +1")))
      ;; An agent with nothing to show has no third line.
      (should (length= (tmuxel-test--agents-text none) 2)))))

(ert-deftest tmuxel-test-sidebar-agent-icons ()
  (let ((pane '(:id "%1" :session-id "$0" :agent "idle" :spawned-name "me")))
    (should (string-match-p "^   ○ R me" (car (tmuxel-test--agents-text pane))))
    (let ((tmuxel-sidebar-agent-icons nil))
      (should (string-match-p "^   ○ me" (car (tmuxel-test--agents-text pane)))))))

(ert-deftest tmuxel-test-sidebar-short-location ()
  "The session is left out only while all agents are in one."
  (let ((a '(:id "%1" :session-id "$0" :session-name "s" :window-index 3 :agent "idle"))
        (b '(:id "%2" :session-id "$0" :session-name "s" :window-index 4 :agent "idle"))
        (c '(:id "%3" :session-id "$1" :session-name "t" :window-index 5 :agent "idle"))
        (ends (lambda (end lines) (string-suffix-p end (car lines)))))
    (should (funcall ends " s:3" (tmuxel-test--agents-text a b)))
    (let ((tmuxel-sidebar-short-location t))
      (should (funcall ends " 3" (tmuxel-test--agents-text a b)))
      (should (funcall ends " s:3" (tmuxel-test--agents-text a c))))))

(ert-deftest tmuxel-test-sidebar-count-idle ()
  (let ((tmuxel-agent-counts '(("working" . 1) ("idle" . 5)))
        (tmuxel-sidebar--width 40))
    (should (equal (substring-no-properties (tmuxel-sidebar--agent-counts)) "1 working"))
    (let ((tmuxel-sidebar-count-idle t))
      (should (equal (substring-no-properties (tmuxel-sidebar--agent-counts))
                     "1 working · 5 idle"))
      ;; No room.
      (let ((tmuxel-sidebar--width 28))
        (should (equal (substring-no-properties (tmuxel-sidebar--agent-counts))
                       "1 working"))))))

(ert-deftest tmuxel-test-sidebar-tmux-rows ()
  "Windows of agents and sessions in the tmux section."
  (let* ((window (lambda (id index name)
                   (tmuxel--make-window :id id :index index :name name
                                        :session-id "$0" :session-name "s")))
         (w1 (funcall window "@1" 1 "claude"))
         (w2 (funcall window "@2" 2 "reviewer"))
         (w3 (funcall window "@3" 3 "\uf2db shell"))
         (snap (tmuxel--make-snapshot
                :sessions (list (tmuxel--make-session :id "$0" :name "s" :attached 1))
                :windows (list w1 w2 w3)
                :panes (list (tmuxel-test--pane :id "%1" :session-id "$0" :window-id "@1"
                                                :agent "idle" :command "claude"
                                                :spawned-name "parser")
                             (tmuxel-test--pane :id "%2" :session-id "$0" :window-id "@2"
                                                :agent "idle" :command "claude"
                                                :spawned-name "reviewer")
                             (tmuxel-test--pane :id "%3" :session-id "$0" :window-id "@3"
                                                :command "zsh"))))
         (tmuxel-icon-functions nil) (tmuxel-sidebar--probe nil)
         (tmuxel-sidebar--shown nil) (tmuxel-sidebar--width 60)
         (tmuxel-sidebar--folded (make-hash-table :test #'equal))
         (text (lambda ()
                 (with-temp-buffer
                   (tmuxel-sidebar--insert-session snap (car (tmuxel-snapshot-sessions snap)))
                   (buffer-string))))
         (face (lambda (string name)
                 (get-text-property (string-search name string) 'face string))))
    (let ((s (funcall text)))
      ;; An agent looks like one whatever its window is called.
      (should (eq (funcall face s "parser") 'tmuxel-sidebar-agent))
      (should (eq (funcall face s "reviewer") 'tmuxel-sidebar-agent))
      (should (eq (funcall face s "shell") 'tmuxel-sidebar-window))
      ;; The icon in a window's name has a face of its own.
      (should (memq 'tmuxel-sidebar-name-icon (funcall face s "\uf2db")))
      (should (string-match-p "reviewer +idle$" s))
      (should (string-match-p "s +3 windows · attached\n" s)))
    (let ((tmuxel-sidebar-repeat-agent-state nil))
      (should (string-match-p "reviewer$" (funcall text)))
      ;; Nothing else says it while the agents are folded.
      (puthash 'agents 'folded tmuxel-sidebar--folded)
      (should (string-match-p "reviewer +idle$" (funcall text)))
      (remhash 'agents tmuxel-sidebar--folded))
    (let ((tmuxel-sidebar-one-line-sessions t))
      (should (length= (split-string (funcall text) "\n" t) 4))
      (should-not (string-match-p "windows" (funcall text)))
      (puthash "$0" 'folded tmuxel-sidebar--folded)
      (should (string-match-p "\\`[^\n]*s +3 windows\n\\'" (funcall text))))))

(defun tmuxel-test--linked (links &optional max)
  "Return the sidebar's agents section for five agents with LINKS.
The agents are %1 to %5, %5 started by %4.  MAX is `tmuxel-sidebar-links'."
  (let* ((panes (mapcar (lambda (n)
                          (tmuxel-test--pane :id (format "%%%d" n) :session-id "$1"
                                             :session-name "s" :window-id (format "@%d" n)
                                             :window-index n :agent "idle"
                                             :spawned-name (format "agent%d" n)
                                             :spawned-by (and (= n 5) "%4")))
                        '(1 2 3 4 5)))
         (tmuxel-sidebar--snap (tmuxel--make-snapshot :panes panes))
         (tmuxel-sidebar-links (or max 3))
         (tmuxel-sidebar-link-functions (list (lambda (_) links)))
         (tmuxel-icon-functions nil)
         (tmuxel-sidebar--probe nil)
         (tmuxel-sidebar--width 40)
         (agents (append (mapcar #'list (seq-take panes 3)) (list (list (nth 3 panes) (list (nth 4 panes)))))))
    (with-temp-buffer
      (tmuxel-sidebar--insert-linked
       (tmuxel-sidebar--links agents)
       (lambda () (dolist (node agents) (tmuxel-sidebar--insert-agent node 0))))
      ;; The first line of each agent, from its name on.
      (let (rows)
        (goto-char (point-min))
        (while (re-search-forward "agent\\([0-9]\\) +s:[0-9]\\(.*\\)$" nil t)
          (push (string-trim-right (match-string-no-properties 2)) rows)
          (should (equal (get-text-property (1- (point)) 'tmuxel-target)
                         (concat "%" (match-string 1)))))
        (nreverse rows)))))

(ert-deftest tmuxel-test-sidebar-links ()
  "Links are rails beside the agents, whatever graph they form."
  (should (equal (tmuxel-test--linked nil) '("" "" "" "" "")))
  (should (equal (tmuxel-test--linked '(("%1" "%3" waits))) '(" ━┓" "  ┃" " ◂┛" "" "")))
  ;; No direction, no arrow.
  (should (equal (tmuxel-test--linked '(("%1" "%2" files))) '(" ─╮" " ─╯" "" "" "")))
  ;; A loop; rails that meet at a row do not share a lane.
  (should (equal (tmuxel-test--linked '(("%1" "%2" message) ("%2" "%3" message) ("%3" "%1" message)))
                 '(" ◂┬─╮" " ◂┴╮│" " ◂─┴╯" "" "")))
  ;; The tree shows an agent and one it started, but not who waits.
  (should (equal (tmuxel-test--linked '(("%4" "%5" message))) '("" "" "" "" "")))
  (should (equal (tmuxel-test--linked '(("%4" "%5" waits))) '("" "" "" " ━┓" " ◂┛")))
  ;; Gone agents, unknown kinds and links to itself.
  (should (equal (tmuxel-test--linked '(("%1" "%9" waits) ("%1" "%2" odd) ("%1" "%1" waits)))
                 '("" "" "" "" "")))
  ;; Two kinds crossing.
  (should (equal (tmuxel-test--linked '(("%2" "%4" files) ("%1" "%3" waits)))
                 '(" ━┓" " ─╋╮" " ◂┛│" " ──╯" "")))
  ;; Too many for the room: the kinds listed first stay.
  (should (equal (tmuxel-test--linked '(("%1" "%2" files) ("%1" "%2" waits)) 1)
                 '(" ━┓" " ◂┛" "" "" ""))))

(ert-deftest tmuxel-test-sidebar-links-folded ()
  "A link to an agent in a folded row leads to that row."
  (cl-letf (((symbol-function 'tmuxel-sidebar--folded-p)
             (lambda (_ id) (equal id "%4"))))
    (should (equal (tmuxel-test--linked '(("%1" "%5" waits))) '(" ━┓" "  ┃" "  ┃" " ◂┛")))))

(ert-deftest tmuxel-test-sidebar-published-links ()
  (let ((links (lambda (s) (tmuxel-sidebar-published-links
                            (list (tmuxel-test--pane :id "%1" :agent-links s))))))
    (should-not (funcall links nil))
    (should (equal (funcall links "waits:%2 message:%3:99999999999")
                   '(("%1" "%2" waits) ("%1" "%3" message))))
    ;; Past its time, or not a link.
    (should-not (funcall links "message:%3:1000 nonsense"))))

(ert-deftest tmuxel-test-sidebar-spinner ()
  "The spinner covers working icons only, and stops when there is none to see."
  (let ((tmuxel-sidebar-buffer-name " *tmuxel-test-spinner*")
        (tmuxel-sidebar-spinner '("a" "b"))
        (tmuxel-sidebar--spinner-frame 0)
        (tmuxel-sidebar--spinner-timer nil)
        (visible t))
    (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) visible)))
      (with-current-buffer (get-buffer-create tmuxel-sidebar-buffer-name)
        (unwind-protect
            (let ((shown (lambda ()
                           (mapcar (lambda (ov) (overlay-get ov 'display))
                                   tmuxel-sidebar--spinners))))
              (insert (tmuxel-sidebar--glyph 'working) " one\n"
                      (tmuxel-sidebar--glyph 'done) " two\n"
                      (tmuxel-sidebar--glyph 'working) " three\n")
              (tmuxel-sidebar--spin-place)
              (should (equal (funcall shown) '("a" "a")))
              (tmuxel-sidebar--spin-start)
              (should (timerp tmuxel-sidebar--spinner-timer))
              (set-buffer-modified-p nil)
              (tmuxel-sidebar--spin)
              (should (equal (funcall shown) '("b" "b")))
              (should-not (buffer-modified-p))
              ;; Out of sight: the timer ends, and a redraw starts it again.
              (setq visible nil)
              (tmuxel-sidebar--spin)
              (should-not tmuxel-sidebar--spinner-timer)
              (tmuxel-sidebar--spin-start)
              (should-not tmuxel-sidebar--spinner-timer)
              (setq visible t)
              (tmuxel-sidebar--spin-start)
              (should tmuxel-sidebar--spinner-timer)
              ;; Turned off: the icons are back.
              (setq tmuxel-sidebar-spinner nil)
              (tmuxel-sidebar--spin-start)
              (should-not tmuxel-sidebar--spinners)
              (tmuxel-sidebar--spin)
              (should-not tmuxel-sidebar--spinner-timer))
          (tmuxel-sidebar--spin-stop)
          (kill-buffer tmuxel-sidebar-buffer-name))))))

(ert-deftest tmuxel-test-sidebar-agent-name ()
  "A session name published cut short comes whole from the title."
  (let ((label (lambda (session title)
                 (tmuxel-sidebar--agent-label
                  (tmuxel-test--pane :agent-session session :title title)))))
    (should (equal (funcall label "Herdr and Rex t…" "✳ Herdr and Rex terminals")
                   "Herdr and Rex terminals"))
    (should (equal (funcall label "Herdr and Rex t…" "✳ Something else") "Herdr and Rex t…"))
    (should (equal (funcall label "parser-fix" "✳ parser-fix and more") "parser-fix"))))

(ert-deftest tmuxel-test-sidebar-nameless-task ()
  "An agent of which only the end was logged has no row."
  (let* ((now (truncate (float-time)))
         (file (make-temp-file "tmuxel-tasks"))
         (tmuxel-sidebar--task-cache (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert (format "{\"id\":\"a\",\"kind\":\"agent\",\"type\":\"\",\"path\":\"/no/such.jsonl\",\"status\":\"done\",\"end\":%d}\n" now)
                    (format "{\"id\":\"b\",\"kind\":\"agent\",\"desc\":\"Map\",\"status\":\"running\",\"at\":%d}\n"
                            now)))
          (should (equal (mapcar (lambda (task) (plist-get task :id))
                                 (tmuxel-sidebar-tasks (tmuxel-test--pane :agent-tasks file)))
                         '("b"))))
      (delete-file file))))

(ert-deftest tmuxel-test-sidebar-group-done ()
  "Finished tasks share a row that folds; the others keep theirs."
  (let* ((now (truncate (float-time)))
         (tmuxel-sidebar--folded (make-hash-table :test #'equal))
         (tmuxel-sidebar--shown nil)
         (task (lambda (id status end)
                 (list :id id :kind "bash" :cmd id :status status :at (- now 9000) :end end)))
         (tasks (list (funcall task "one" "done" (- now 7200))
                      (funcall task "two" "failed" now)
                      (funcall task "three" "done" (- now 3600))))
         (text (lambda ()
                 (with-temp-buffer
                   (tmuxel-sidebar--insert-tasks tasks "%1" 1 nil "")
                   (buffer-substring-no-properties (point-min) (point-max))))))
    (should-not (string-match-p "2 done" (funcall text)))
    (let ((tmuxel-sidebar-group-done 3))
      (should-not (string-match-p "2 done" (funcall text))))
    (let ((tmuxel-sidebar-group-done 2))
      ;; Folded to begin with, after the rest, as old as the latest.
      (should (string-match-p "\\` ├── ✗ \\$ two .*\n └─▶ ✓ 2 done +1h\n\\'" (funcall text)))
      (puthash "done:%1" 'open tmuxel-sidebar--folded)
      (should (string-match-p
               "└─▼ ✓ 2 done +1h\n   ├── ✓ \\$ one +2h\n   └── ✓ \\$ three +1h\n\\'"
               (funcall text)))
      ;; RET on it folds; tmux actions refuse it.
      (with-temp-buffer
        (tmuxel-sidebar--insert-tasks tasks "%1" 1 nil "")
        (goto-char (point-min))
        (search-forward "2 done")
        (should-error (tmuxel-sidebar--tmux-target) :type 'user-error)
        (tmuxel-sidebar-open)
        (should (eq (gethash "done:%1" tmuxel-sidebar--folded) 'folded))))))

(ert-deftest tmuxel-test-sidebar-fade ()
  "Only agents idle for long enough fade."
  (let ((tmuxel-sidebar-fade '((3600 . tmuxel-sidebar-old) (86400 . tmuxel-sidebar-older)))
        (face (lambda (state ago)
                (tmuxel-sidebar--agent-face
                 (tmuxel-test--pane :agent state
                                    :agent-at (- (truncate (float-time)) ago))))))
    (should (eq (funcall face "idle" 60) 'tmuxel-sidebar-agent))
    (should (equal (funcall face "idle" 7200) '(tmuxel-sidebar-old tmuxel-sidebar-agent)))
    (should (equal (funcall face "idle" 90000) '(tmuxel-sidebar-older tmuxel-sidebar-agent)))
    (should (eq (funcall face "blocked" 90000) 'tmuxel-sidebar-agent))
    (let ((tmuxel-sidebar-fade nil))
      (should (eq (funcall face "idle" 90000) 'tmuxel-sidebar-agent)))))

(ert-deftest tmuxel-test-sidebar-quiet-rows ()
  "Nothing spent or used shows nothing; nor does the session's own path."
  (should-not (tmuxel-sidebar--usage (tmuxel-test--pane :agent-cost "0" :agent-ctx 0)))
  (should (equal (substring-no-properties
                  (tmuxel-sidebar--usage (tmuxel-test--pane :agent-cost "2" :agent-ctx 0)))
                 "$2.00"))
  (let ((tmuxel-sidebar--path "~/a"))
    (should (equal (substring-no-properties
                    (tmuxel-sidebar--status-text '(idle "~/a" "zsh")))
                   "zsh"))
    (should (equal (substring-no-properties
                    (tmuxel-sidebar--status-text '(idle "~/b" "zsh")))
                   "~/b · zsh")))
  ;; Indexes line up on the right.
  (should (= (tmuxel-sidebar--digits '(1 2 10)) 2))
  (should (equal (substring-no-properties (tmuxel-sidebar--index 3 nil 2)) " 3")))

(ert-deftest tmuxel-test-sidebar-unnamed-agent ()
  "A window named after its agent's program is known by the agent."
  (let ((pane (tmuxel-test--pane :agent "idle" :command "claude.exe"))
        (window (lambda (name) (tmuxel--make-window :name name))))
    (should (tmuxel-sidebar--unnamed-agent (funcall window "claude.exe") (list pane)))
    (should (tmuxel-sidebar--unnamed-agent (funcall window "\uf2db claude.exe") (list pane)))
    (should-not (tmuxel-sidebar--unnamed-agent (funcall window "reviewer") (list pane)))
    (should-not (tmuxel-sidebar--unnamed-agent (funcall window "claude.exe")
                                               (list pane pane)))))

;; Emacs lights up the text around the mouse whose `mouse-face' is eq.
(ert-deftest tmuxel-test-sidebar-mouse-face ()
  "The mouse lights up one row, all of it, and not its neighbours."
  (with-temp-buffer
    (tmuxel-sidebar--row "%1" nil '(" a1" " a2"))
    (tmuxel-sidebar--row "%2" nil '(" b1"))
    (should (= (next-single-property-change 1 'mouse-face) 9))
    (should (eq (get-text-property 1 'tmuxel-target) (get-text-property 8 'tmuxel-target)))
    (should (get-text-property 9 'mouse-face))))

(ert-deftest tmuxel-test-sidebar-entry-range ()
  "The entry at point is all its lines, and a heading's is its own."
  (with-temp-buffer
    (insert "head\n"
            (propertize "a1\na2\na3\n" 'tmuxel-target "%1")
            (propertize "b1\n" 'tmuxel-target "%2"))
    (goto-char (point-min))
    (should (equal (tmuxel-sidebar--entry-range) '(1 . 6)))
    (search-forward "a2")
    (should (equal (tmuxel-sidebar--entry-range) '(6 . 15)))
    (search-forward "b1")
    (should (equal (tmuxel-sidebar--entry-range) '(15 . 18)))))

(ert-deftest tmuxel-test-sidebar-agent-functions ()
  (let* ((pane (tmuxel-test--pane :id "%7" :agent "working" :agent-name "claude"
                                  :agent-cost "1" :session-id "$0" :session-name "s"
                                  :window-id "@1" :window-index 1 :window-name "w"))
         (tmuxel-sidebar--shown nil)
         (tmuxel-sidebar-agent-functions
          (list (lambda (p) (concat "+3 −1 in " (tmuxel-pane-id p)))
                #'ignore
                (lambda (_) (error "Broken"))
                (lambda (_) ""))))
    (with-temp-buffer
      (tmuxel-sidebar--insert-agent (list pane) 0)
      ;; Added after the cost; nil, "" and errors add nothing.
      (should (string-match-p "^     \\$1\\.00 · \\+3 −1 in %7\n\\'"
                              (buffer-substring-no-properties (point-min) (point-max)))))
    ;; No cost or context: the line is theirs alone.
    (setf (tmuxel-pane-agent-cost pane) nil)
    (with-temp-buffer
      (tmuxel-sidebar--insert-agent (list pane) 0)
      (should (string-match-p "^     \\+3 −1 in %7\n\\'"
                              (buffer-substring-no-properties (point-min) (point-max)))))))

(ert-deftest tmuxel-test-sidebar-tasks ()
  (let* ((dir (make-temp-file "tmuxel-tasks" t))
         (now (truncate (float-time)))
         (tasks (expand-file-name "s.jsonl" dir))
         (out-ok (expand-file-name "b1.output" dir))
         (out-bad (expand-file-name "b2.output" dir))
         (out-run (expand-file-name "b3.output" dir))
         (agent (expand-file-name "agent-a1.jsonl" dir))
         (tmuxel-sidebar--task-cache (make-hash-table :test #'equal))
         (tmuxel-sidebar--shown nil))
    (unwind-protect
        (progn
          (with-temp-file out-ok (insert "built\n[exited with code 0]\n"))
          (with-temp-file out-bad (insert "boom\n[exited with code 2]\n"))
          (with-temp-file out-run (insert "still going\n"))
          (with-temp-file agent (insert "{}\n"))
          (with-temp-file (expand-file-name "agent-a1.meta.json" dir)
            (insert "{\"agentType\":\"Explore\",\"description\":\"Map the parser\",\"finished\":false}"))
          (with-temp-file tasks
            (dolist (task `((:kind "agent" :id "a1" :status "running" :at ,(- now 60) :path ,agent)
                            (:kind "bash" :id "b1" :desc "make" :status "running" :at ,now :path ,out-ok)
                            (:kind "bash" :id "b2" :cmd "make test" :status "running" :at ,now :path ,out-bad)
                            (:kind "bash" :id "b3" :desc "serve" :status "running" :at ,now :path ,out-run)
                            (:kind "monitor" :id "m1" :desc "old" :status "stopped" :at ,(- now 9000) :end ,(- now 8000))
                            (:kind "bash" :id "b3" :desc "dev server")))
              (insert (json-serialize task) "\n")))
          (let* ((pane (tmuxel-test--pane :agent "working" :agent-tasks tasks
                                          :session-id "$0" :session-name "s"
                                          :window-id "@1" :window-index 1 :window-name "w"))
                 (found (tmuxel-sidebar-tasks pane)))
            ;; Later lines update a task; long-finished ones drop out.
            (should (equal (mapcar (lambda (task) (plist-get task :id)) found)
                           '("a1" "b1" "b2" "b3")))
            (should (equal (plist-get (nth 3 found) :desc) "dev server"))
            ;; The subagent's metadata names it; the output files settle
            ;; the background commands.
            (should (equal (plist-get (nth 0 found) :desc) "Map the parser"))
            (should (equal (plist-get (nth 0 found) :status) "running"))
            (should (equal (plist-get (nth 1 found) :status) "done"))
            (should (equal (plist-get (nth 2 found) :status) "failed"))
            (should (equal (plist-get (nth 2 found) :code) 2))
            (should (equal (plist-get (nth 3 found) :status) "running"))
            (with-temp-buffer
              (tmuxel-sidebar--insert-agent (list pane) 0)
              (let ((text (buffer-substring-no-properties (point-min) (point-max))))
                (should (string-match-p "^ ├── ● Explore Map the parser +1m$" text))
                (should (string-match-p "^ ├── ✓ \\$ make +<1m$" text))
                (should (string-match-p "^ ├── ✗ \\$ make test +exit 2 · <1m$" text)))
              ;; Task rows are read-only: no tmux action runs on them.
              (goto-char (point-min))
              (search-forward "make test")
              (should (get-text-property (point) 'tmuxel-task))
              (should-error (tmuxel-sidebar--tmux-target) :type 'user-error)))
          ;; With the agent's prompt time, the tasks of that prompt stay
          ;; and earlier finished ones go, however recent; running ones
          ;; always stay.
          (with-temp-file tasks
            (dolist (task `((:kind "bash" :id "old" :status "done" :at ,(- now 100) :end ,(- now 50))
                            (:kind "bash" :id "long" :status "running" :at ,(- now 100) :path ,out-run)
                            (:kind "bash" :id "new" :status "running" :at ,(- now 10) :path ,out-ok)))
              (insert (json-serialize task) "\n")))
          (cl-flet ((ids (pane) (mapcar (lambda (task) (plist-get task :id))
                                        (tmuxel-sidebar-tasks pane))))
            (should (equal (ids (tmuxel-test--pane :agent "working" :agent-tasks tasks
                                                   :agent-prompt-at (- now 30)))
                           '("long" "new")))
            ;; Without it, finished tasks linger.
            (should (equal (ids (tmuxel-test--pane :agent "working" :agent-tasks tasks))
                           '("old" "long" "new")))
            ;; No limit by default; with one, the newest.
            (let ((tmuxel-sidebar-task-limit 1))
              (should (equal (ids (tmuxel-test--pane :agent "working" :agent-tasks tasks))
                             '("new")))))
          ;; A workflow's agent writes its transcript a level down; the
          ;; guessed path is found there.
          (let ((run (expand-file-name "workflows/wf_1" dir)))
            (make-directory run t)
            (with-temp-file (expand-file-name "agent-w1.jsonl" run) (insert "{}\n"))
            (with-temp-file (expand-file-name "agent-w1.meta.json" run)
              (insert "{\"agentType\":\"workflow-subagent\",\"description\":\"judge 1\"}"))
            (let ((task (tmuxel-sidebar--settle
                         (list :kind "agent" :id "w1" :status "running"
                               :path (expand-file-name "agent-w1.jsonl" dir)))))
              (should (equal (plist-get task :path) (expand-file-name "agent-w1.jsonl" run)))
              (should (equal (plist-get task :desc) "judge 1"))))
          ;; A finished subagent is done.
          (with-temp-file (expand-file-name "agent-a1.meta.json" dir)
            (insert "{\"agentType\":\"Explore\",\"description\":\"Map the parser\",\"finished\":true}"))
          (should (equal (plist-get (tmuxel-sidebar--settle
                                     (list :kind "agent" :id "a1" :status "running" :path agent))
                                    :status)
                         "done")))
      (delete-directory dir t))))

(ert-deftest tmuxel-test-sidebar-subagent-stats ()
  (should (equal (tmuxel-sidebar--model-name "claude-opus-5-5") "Opus 5.5"))
  (should (equal (tmuxel-sidebar--model-name "claude-haiku-4-5-20251001") "Haiku 4.5"))
  (should (equal (tmuxel-sidebar--model-name "claude-sonnet-4-20250514") "Sonnet 4"))
  (should (equal (tmuxel-sidebar--tokens 812) "812"))
  (should (equal (tmuxel-sidebar--tokens 48213) "48k"))
  (let* ((file (make-temp-file "tmuxel-agent" nil ".jsonl"))
         (tmuxel-sidebar--transcript-cache (make-hash-table :test #'equal))
         (turn (lambda (tool input tokens)
                 (json-serialize
                  `(:type "assistant" :effort "medium" :timestamp "t"
                    :message (:model "claude-opus-5-5"
                              :usage (:input_tokens ,tokens :output_tokens 10
                                      :cache_read_input_tokens 0
                                      :cache_creation_input_tokens 0)
                              :content [(:type "text" :text "ok")
                                        (:type "tool_use" :name ,tool :input ,input)]))))))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert (json-serialize '(:type "user" :message (:role "user" :content "Go"))) "\n"
                    (funcall turn "Grep" '(:pattern "defun parse") 990) "\n"))
          (let ((stats (tmuxel-sidebar--transcript-stats file)))
            (should (equal (plist-get stats :model) "claude-opus-5-5"))
            (should (equal (plist-get stats :effort) "medium"))
            (should (= (plist-get stats :tools) 1))
            (should (= (plist-get stats :tokens) 1000))
            (should (equal (plist-get stats :doing) "Grep defun parse")))
          ;; Appended lines are counted on top; a partial last line waits.
          (with-temp-buffer
            (insert (funcall turn "Read" '(:file_path "/src/parse.el") 1990) "\n"
                    "{\"type\":\"assist")
            (append-to-file (point-min) (point-max) file))
          (let ((stats (tmuxel-sidebar--transcript-stats file)))
            (should (= (plist-get stats :tools) 2))
            (should (= (plist-get stats :tokens) 3000))
            (should (equal (plist-get stats :doing) "Read /src/parse.el")))
          ;; The rows: model and use, and while it runs what it is doing.
          (let ((tmuxel-sidebar--shown nil))
            (with-temp-buffer
              (tmuxel-sidebar--insert-task
               (list :kind "agent" :id "a1" :type "Explore" :desc "Map it"
                     :status "running" :at (truncate (float-time)) :path file)
               1 nil "" t)
              (should (string-match-p
                       (concat "\\` └── ● Explore Map it +<1m\n"
                               "       Opus 5\\.5 medium · 2 tools · 3k tok\n"
                               "       ⚙ Read /src/parse\\.el\n\\'")
                       (buffer-substring-no-properties (point-min) (point-max)))))))
      (delete-file file))))

(ert-deftest tmuxel-test-sidebar-marks ()
  (let ((tmuxel-sidebar--shown (make-hash-table :test #'equal)))
    (puthash "@1" 'selected tmuxel-sidebar--shown)
    (puthash "@2" 'shown tmuxel-sidebar--shown)
    (with-temp-buffer
      (tmuxel-sidebar--row "t1" (tmuxel-sidebar--mark "@1") '(" one" " two"))
      (tmuxel-sidebar--row "t2" (tmuxel-sidebar--mark "@2") '(" three"))
      (tmuxel-sidebar--row "t3" (tmuxel-sidebar--mark "@3") '(" four"))
      ;; A bar replaces the first column; nothing else changes, and no
      ;; face is laid over the row.
      (should (equal (buffer-substring-no-properties (point-min) (point-max))
                     "▌one\n▌two\n▎three\n four\n"))
      (should (eq (get-text-property 1 'face) 'tmuxel-sidebar-shown))
      (should-not (get-text-property (- (point-max) 3) 'face)))))

(ert-deftest tmuxel-test-transcript ()
  (let ((file (make-temp-file "tmuxel-transcript" nil ".jsonl")))
    (unwind-protect
        (progn
          (with-temp-file file
            (dolist (entry '((:type "user" :message (:role "user" :content "Find the parser"))
                             (:type "assistant"
                              :message (:role "assistant"
                                        :content [(:type "thinking" :thinking "hmm")
                                                  (:type "text" :text "Looking.")
                                                  (:type "tool_use" :name "Grep"
                                                   :input (:pattern "defun parse"))]))
                             (:type "user"
                              :message (:role "user"
                                        :content [(:type "tool_result" :content "a\nb\nc")]))
                             (:type "user"
                              :message (:role "user"
                                        :content [(:type "tool_result" :is_error t
                                                   :content "No such file")]))
                             (:type "attachment")))
              (insert (json-serialize entry) "\n")))
          (let ((buffer (tmuxel-transcript-show file "test")))
            (unwind-protect
                (with-current-buffer buffer
                  (should (equal (buffer-substring-no-properties (point-min) (point-max))
                                 (concat "▶ Find the parser\n\n"
                                         "Looking.\n\n"
                                         "⚙ Grep  defun parse\n"
                                         "    ↳ 3 lines\n"
                                         "    ↳ error: No such file\n"))))
              (kill-buffer buffer))))
      (delete-file file)
      (when (timerp tmuxel-transcript--timer)
        (cancel-timer tmuxel-transcript--timer)
        (setq tmuxel-transcript--timer nil)))))

(ert-deftest tmuxel-test-sidebar-actions ()
  (tmuxel-test--with-server
    (let ((sid (tmuxel-test--session-id "alpha"))
          (a1 (tmuxel-test--target "alpha" 0))
          (tmuxel-confirm-destructive nil))
      (with-temp-buffer
        (let ((rows (current-buffer)))
          (tmuxel-sidebar--row sid nil '(" alpha"))
          (tmuxel-sidebar--row a1 nil '(" a1"))
          ;; An action runs in the window you were last in, so each
          ;; step starts from the rows buffer again.
          (cl-flet ((on-row (n command)
                      (with-current-buffer rows
                        (goto-char (point-min))
                        (forward-line n)
                        (funcall command))))
            ;; r on a session renames it, on a window renames the window.
            (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "renamed")))
              (on-row 0 #'tmuxel-sidebar-rename))
            (should (equal (tmuxel-test--tmux "display-message" "-p" "-t" sid "#{session_name}")
                           "renamed"))
            (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "win")))
              (on-row 1 #'tmuxel-sidebar-rename))
            (should (equal (tmuxel-test--tmux "display-message" "-p" "-t" a1 "#{window_name}")
                           "win"))
            ;; | splits the window; break is refused on a window.
            (on-row 1 #'tmuxel-sidebar-split-right)
            (should (equal (tmuxel-test--tmux "display-message" "-p" "-t" a1 "#{window_panes}")
                           "2"))
            (should-error (on-row 1 #'tmuxel-sidebar-break) :type 'user-error)))))))

;;;; Rearranging

(defun tmuxel-test--names (session)
  "Return the window names of SESSION in index order."
  (split-string (tmuxel-test--tmux "list-windows" "-t" (concat "=" session) "-F" "#{window_name}")
                "\n" t))

(defun tmuxel-test--session-names ()
  "Return the session names in the order tmuxel lists them."
  (mapcar #'tmuxel-session-name (tmuxel-snapshot-sessions (tmuxel-snapshot))))

(ert-deftest tmuxel-test-arrange-windows ()
  (tmuxel-test--with-server
    (let ((a1 (tmuxel-test--target "alpha" 0))
          (a3 (tmuxel-test--target "alpha" 2))
          (z1 (tmuxel-test--target "zeta" 0))
          (alpha (tmuxel-test--session-id "alpha")))
      ;; Before a window, in the same session.
      (tmuxel-arrange-place-windows (list a3) a1 t)
      (should (equal (tmuxel-test--names "alpha") '("a3" "a1" "a2")))
      ;; After a window in another session; zeta keeps a window.
      (tmuxel-test--tmux "new-window" "-d" "-t" "zeta:" "-n" "z2")
      (tmuxel-arrange-place-windows (list z1) (concat alpha ":" (cadr (split-string a1 ":"))))
      (should (equal (tmuxel-test--names "alpha") '("a3" "a1" "z1" "a2")))
      ;; A session as the anchor: its start, then its end, several at once.
      (let ((ids (mapcar (lambda (i) (tmuxel-test--target "alpha" i)) '(2 3))))
        (tmuxel-arrange-place-windows ids alpha t)
        (should (equal (tmuxel-test--names "alpha") '("z1" "a2" "a3" "a1"))))
      (tmuxel-arrange-place-windows (list (tmuxel-test--target "alpha" 0)) alpha)
      (should (equal (tmuxel-test--names "alpha") '("a2" "a3" "a1" "z1")))
      (should-error (tmuxel-arrange-place-windows (list a1) a1) :type 'user-error)
      ;; An exact order.
      (tmuxel-arrange-order-windows
       alpha (mapcar (lambda (n) (tmuxel-test--tmux "display-message" "-p" "-t" (concat "alpha:" n)
                                                    "#{window_id}"))
                     '("a1" "z1" "a2" "a3")))
      (should (equal (tmuxel-test--names "alpha") '("a1" "z1" "a2" "a3"))))))

(ert-deftest tmuxel-test-arrange-panes ()
  (tmuxel-test--with-server
    (let* ((a1 (tmuxel-test--target "alpha" 0))
           (a2 (tmuxel-test--target "alpha" 1))
           (p2 (tmuxel-test--tmux "display-message" "-p" "-t" a2 "#{pane_id}"))
           (zeta (tmuxel-test--session-id "zeta")))
      (tmuxel-arrange-join-panes (list p2) a1)
      (should (equal (tmuxel-test--tmux "display-message" "-p" "-t" a1 "#{window_panes}") "2"))
      (should (equal (tmuxel-test--names "alpha") '("a1" "a3")))
      ;; Out again, into a window of its own at the start of zeta.
      (tmuxel-arrange-break-panes (list p2) zeta t)
      (should (equal (tmuxel-test--tmux "display-message" "-p" "-t" "zeta:^" "#{pane_id}") p2))
      ;; Pane order by swapping.
      (let* ((w (tmuxel-test--tmux "display-message" "-p" "-t" a1 "#{window_id}"))
             (_ (tmuxel-test--tmux "split-window" "-d" "-t" a1))
             (panes (tmuxel-arrange-window-panes w)))
        (tmuxel-arrange-order-panes w (reverse panes))
        (should (equal (tmuxel-arrange-window-panes w) (reverse panes)))))))

(ert-deftest tmuxel-test-session-order ()
  (tmuxel-test--with-server
    (tmuxel-test--tmux "new-session" "-d" "-s" "mid")
    (should (equal (tmuxel-test--session-names) '("zeta" "alpha" "mid")))
    (let ((zeta (tmuxel-test--session-id "zeta"))
          (mid (tmuxel-test--session-id "mid")))
      (tmuxel-arrange-place-sessions (list mid) zeta t)
      (should (equal (tmuxel-test--session-names) '("mid" "zeta" "alpha")))
      (tmuxel-arrange-shift-session mid 2)
      (should (equal (tmuxel-test--session-names) '("zeta" "alpha" "mid")))
      (should-error (tmuxel-arrange-shift-session mid 1) :type 'user-error)
      ;; A session tmux made after the order was set goes last.
      (tmuxel-test--tmux "new-session" "-d" "-s" "late")
      (should (equal (car (last (tmuxel-test--session-names))) "late"))
      (let ((tmuxel-sort-order 'name))
        (should-error (tmuxel-arrange-shift-session mid -1) :type 'user-error)))))

(ert-deftest tmuxel-test-sidebar-pick-up-and-drop ()
  (tmuxel-test--with-server
    (let ((alpha (tmuxel-test--session-id "alpha"))
          (zeta (tmuxel-test--session-id "zeta"))
          (a1 (tmuxel-test--target "alpha" 0))
          (a2 (tmuxel-test--target "alpha" 1))
          (a3 (tmuxel-test--target "alpha" 2))
          (z1 (tmuxel-test--target "zeta" 0))
          (tmuxel-sidebar--marked nil)
          (tmuxel-sidebar--held nil))
      (with-temp-buffer
        (let ((rows (current-buffer)))
          (dolist (row (list (list zeta " zeta") (list z1 " z1") (list alpha " alpha")
                             (list a1 " a1") (list a2 " a2") (list a3 " a3")))
            (tmuxel-sidebar--row (car row) nil (cdr row)))
          (cl-flet ((on-row (n command &rest args)
                      (with-current-buffer rows
                        (goto-char (point-min))
                        (forward-line n)
                        (apply command args))))
            ;; Mark a2 and a3, pick them up, drop them after z1.
            (on-row 4 #'tmuxel-sidebar-mark)
            (on-row 5 #'tmuxel-sidebar-mark)
            (should (equal tmuxel-sidebar--marked (list a2 a3)))
            (on-row 0 #'tmuxel-sidebar-pick-up)
            (should (equal tmuxel-sidebar--held (list a2 a3)))
            (should-not tmuxel-sidebar--marked)
            (on-row 1 #'tmuxel-sidebar-drop)
            (should-not tmuxel-sidebar--held)
            (should (equal (tmuxel-test--names "zeta") '("z1" "a2" "a3")))
            (should (equal (tmuxel-test--names "alpha") '("a1")))
            ;; Mixed kinds cannot be held together.
            (on-row 0 #'tmuxel-sidebar-mark)
            (on-row 3 #'tmuxel-sidebar-mark)
            (should-error (on-row 0 #'tmuxel-sidebar-pick-up) :type 'user-error)
            (on-row 0 #'tmuxel-sidebar-unmark-all)
            ;; A session dropped before another reorders the list.
            (on-row 2 #'tmuxel-sidebar-pick-up)
            (on-row 0 #'tmuxel-sidebar-drop-before)
            (should (equal (tmuxel-test--session-names) '("alpha" "zeta")))
            ;; M names the destination instead: a1 before zeta's first window.
            (cl-letf (((symbol-function 'tmuxel-read-target) (lambda (&rest _) z1)))
              (on-row 3 #'tmuxel-sidebar-move-to t))
            (should (equal (tmuxel-test--names "zeta") '("a1" "z1" "a2" "a3")))
            (should-not (tmuxel-test--session-id "alpha"))))))))

(ert-deftest tmuxel-test-sidebar-kill-marked ()
  (tmuxel-test--with-server
    (let ((a2 (tmuxel-test--target "alpha" 1))
          (a3 (tmuxel-test--target "alpha" 2))
          (tmuxel-sidebar--marked nil))
      (with-temp-buffer
        (tmuxel-sidebar--row a2 nil '(" a2"))
        (tmuxel-sidebar--row a3 nil '(" a3"))
        (goto-char (point-min))
        (tmuxel-sidebar-mark)
        (tmuxel-sidebar-mark)
        (tmuxel-sidebar-kill)
        (should (equal (tmuxel-test--names "alpha") '("a1")))
        (should-not tmuxel-sidebar--marked)))))

(ert-deftest tmuxel-test-sidebar-marked-face ()
  (let ((tmuxel-sidebar--marked '("$1:@2"))
        (tmuxel-sidebar--held '("$1:@3")))
    (with-temp-buffer
      (tmuxel-sidebar--row "$1:@2" nil '(" a"))
      (tmuxel-sidebar--row "$1:@3" nil '(" b"))
      (tmuxel-sidebar--row "$1:@4" nil '(" c"))
      (should (memq 'tmuxel-sidebar-marked (ensure-list (get-text-property 1 'face))))
      (should (memq 'tmuxel-sidebar-held (ensure-list (get-text-property 4 'face))))
      (should-not (get-text-property 7 'face)))))

;;;; Editing the tree as text

(defun tmuxel-test--edit-text ()
  "Return the edit text of the test server's tree, without comments."
  (replace-regexp-in-string
   "  # .*" "" (with-temp-buffer
                 (tmuxel-edit--render (tmuxel-edit--tree (tmuxel-snapshot)))
                 (buffer-substring-no-properties (point-min) (point-max)))))

(defun tmuxel-test--apply-edit (text)
  "Apply edit TEXT to the test server's tree."
  (let ((steps (tmuxel-edit-plan (tmuxel-edit--tree (tmuxel-snapshot))
                                 (tmuxel-edit--parse text))))
    (dolist (step steps) (funcall (cdr step)))
    (mapcar #'car steps)))

(ert-deftest tmuxel-test-edit-parse ()
  (let ((tree (tmuxel-edit--parse
               ";; a comment\nwork  $3\n  editor  @12  # nvim ~/src\n  logs  @14\n    api  %31  # npm\n    new pane\n\nfresh\n  shell\n")))
    (should (equal (mapcar #'tmuxel-edit-node-name tree) '("work" "fresh")))
    (should (equal (mapcar #'tmuxel-edit-node-id (tmuxel-edit-node-children (car tree)))
                   '("@12" "@14")))
    (let ((logs (cadr (tmuxel-edit-node-children (car tree)))))
      (should (tmuxel-edit-node-listed logs))
      (should (equal (mapcar #'tmuxel-edit-node-id (tmuxel-edit-node-children logs)) '("%31" nil))))
    (should-not (tmuxel-edit-node-id (cadr tree))))
  ;; Mistakes name their line.
  (should-error (tmuxel-edit--parse "  orphan  @1\n") :type 'user-error)
  (should-error (tmuxel-edit--parse "work  @12\n") :type 'user-error)
  (should-error (tmuxel-edit--parse "a  $1\n  w  @1\nb  $1\n  v  @2\n") :type 'user-error)
  (should (equal (condition-case err (tmuxel-edit--parse "a  $1\n    p  @1\n")
                   (user-error (cadr err)))
                 "Line 2: @1 is a window; indent it as one (session 0, window 2, pane 4)")))

(ert-deftest tmuxel-test-edit-apply ()
  (tmuxel-test--with-server
    (should (equal (tmuxel-test--apply-edit (tmuxel-test--edit-text)) nil))
    (let* ((text (tmuxel-test--edit-text))
           (ids (mapcar (lambda (n) (tmuxel-test--tmux "display-message" "-p" "-t" (concat "alpha:" n)
                                                       "#{window_id}"))
                        '("a1" "a2" "a3")))
           (zeta (tmuxel-test--session-id "zeta"))
           (alpha (tmuxel-test--session-id "alpha"))
           (z1 (tmuxel-test--tmux "display-message" "-p" "-t" "zeta:z1" "#{window_id}")))
      (should (equal text (format "zeta  %s\n  z1  %s\nalpha  %s\n  a1  %s\n  a2  %s\n  a3  %s\n"
                                  zeta z1 alpha (nth 0 ids) (nth 1 ids) (nth 2 ids))))
      ;; Rename alpha, reorder its windows, move a2 to zeta, kill nothing,
      ;; add a window, and put alpha first.
      (tmuxel-test--apply-edit
       (format "beta  %s\n  a3  %s\n  first  %s\n  extra\nzeta  %s\n  z1  %s\n  a2  %s\n"
               alpha (nth 2 ids) (nth 0 ids) zeta z1 (nth 1 ids)))
      (should (equal (tmuxel-test--session-names) '("beta" "zeta")))
      (should (equal (tmuxel-test--names "beta") '("a3" "first" "extra")))
      (should (equal (tmuxel-test--names "zeta") '("z1" "a2")))
      ;; Kill a window; a new session made of moved windows keeps none of its own.
      (tmuxel-test--apply-edit
       (format "beta  %s\n  a3  %s\nzeta  %s\n  z1  %s\nnew\n  first  %s\n  a2  %s\n"
               alpha (nth 2 ids) zeta z1 (nth 0 ids) (nth 1 ids)))
      (should (equal (tmuxel-test--session-names) '("beta" "zeta" "new")))
      (should (equal (tmuxel-test--names "new") '("first" "a2")))
      (should (equal (tmuxel-test--names "beta") '("a3")))
      ;; Deleting a session's line kills it.
      (tmuxel-test--apply-edit
       (format "beta  %s\n  a3  %s\nzeta  %s\n  z1  %s\n" alpha (nth 2 ids) zeta z1))
      (should (equal (tmuxel-test--session-names) '("beta" "zeta")))
      ;; A session left with no window is refused, and nothing happens.
      (should-error (tmuxel-test--apply-edit (format "beta  %s\nzeta  %s\n  z1  %s\n  a3  %s\n"
                                                     alpha zeta z1 (nth 2 ids)))
                    :type 'user-error)
      (should (equal (tmuxel-test--names "beta") '("a3"))))))

(ert-deftest tmuxel-test-edit-panes ()
  (tmuxel-test--with-server
    (tmuxel-test--tmux "split-window" "-d" "-t" "alpha:a1")
    (tmuxel-test--tmux "split-window" "-d" "-t" "alpha:a1")
    (let* ((w (tmuxel-test--tmux "display-message" "-p" "-t" "alpha:a1" "#{window_id}"))
           (panes (tmuxel-arrange-window-panes w))
           (a2 (tmuxel-test--tmux "display-message" "-p" "-t" "alpha:a2" "#{window_id}"))
           (a2-pane (tmuxel-test--tmux "display-message" "-p" "-t" "alpha:a2" "#{pane_id}"))
           (line (lambda (id)
                   (format "    %s  %s\n"
                           (tmuxel-test--tmux "display-message" "-p" "-t" id "#{pane_title}") id)))
           (text (tmuxel-test--edit-text)))
      ;; a1's three panes have lines; a2's one pane does not.
      (should (string-search (funcall line (car panes)) text))
      (should-not (string-search a2-pane text))
      ;; Swap a1's first two panes and title one, move the third to a2,
      ;; and add a new pane to a2.
      (let ((edited (string-replace
                     (format "  a2  %s\n" a2)
                     (format "  a2  %s\n    moved  %s\n    added\n" a2 (nth 2 panes))
                     (string-replace
                      (concat (funcall line (nth 0 panes)) (funcall line (nth 1 panes))
                              (funcall line (nth 2 panes)))
                      (concat (format "    top  %s\n" (nth 1 panes)) (funcall line (nth 0 panes)))
                      text))))
        (tmuxel-test--apply-edit edited))
      (should (equal (tmuxel-arrange-window-panes w) (list (nth 1 panes) (nth 0 panes))))
      (should (equal (tmuxel-test--tmux "display-message" "-p" "-t" (nth 1 panes) "#{pane_title}")
                     "top"))
      (let ((a2-panes (tmuxel-arrange-window-panes a2)))
        (should (= (length a2-panes) 3))
        (should (member (nth 2 panes) a2-panes))
        (should (member a2-pane a2-panes))
        (should (equal (tmuxel-test--tmux "display-message" "-p" "-t" (nth 2 panes) "#{pane_title}")
                       "moved")))
      ;; Emptying a window of its pane lines is refused.
      (should-error
       (tmuxel-test--apply-edit (replace-regexp-in-string "^    .*\n" "" (tmuxel-test--edit-text)))
       :type 'user-error))))

(ert-deftest tmuxel-test-edit-command ()
  (tmuxel-test--with-server
    (let ((before (window-buffer (selected-window))))
      (with-current-buffer (tmuxel-edit)
        (should (derived-mode-p 'tmuxel-edit-mode))
        (should (eq (window-buffer (selected-window)) (current-buffer)))
        (goto-char (point-min))
        (re-search-forward "^alpha")
        (replace-match "omega")
        (tmuxel-edit-apply))
      (should-not (get-buffer "*tmuxel-edit*"))
      (should (eq (window-buffer (selected-window)) before))
      (should (equal (tmuxel-test--session-names) '("zeta" "omega")))
      ;; Nothing changed: it just ends.
      (with-current-buffer (tmuxel-edit) (tmuxel-edit-apply))
      (should-not (get-buffer "*tmuxel-edit*")))))

(provide 'tmuxel-test)

;;; tmuxel-test.el ends here
