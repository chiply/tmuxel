;;; tmuxel-backend-test.el --- Terminal backend tests for tmuxel -*- lexical-binding: t; -*-

;;; Commentary:

;; One test per terminal backend: ghostel through `ghostel-exec'
;; (ghostel >= 0.67), ghostel through the legacy `ghostel-shell'
;; wrapper (older releases), vterm, eat and the built-in term.  Each
;; opens a tmux window with `tmuxel-open' on the private test server of
;; tmuxel-test.el and checks the whole life of the buffer: its name, a
;; live process, a tmux client attached to the helper session, tmux
;; output reaching the Emacs buffer, and the helper dying with the
;; buffer.
;;
;; A backend whose package is not on `load-path' is skipped.  Only one
;; ghostel can be loaded per Emacs, so a run exercises either the
;; `ghostel-exec' test or the legacy one; test/run-backend-tests.sh
;; runs one Emacs per package path.

;;; Code:

(require 'ert)
(require 'tmuxel-test)

(defvar ghostel--term)
(defvar ghostel-buffer-name-function)
(defvar vterm-buffer-name-string)

(defun tmuxel-backend-test--loadable-p (feature)
  "Return non-nil when FEATURE can be loaded (and load it)."
  (and (locate-library (symbol-name feature))
       (condition-case err (progn (require feature) t)
         (error (message "Cannot load %s: %S" feature err) nil))))

(defun tmuxel-backend-test--ghostel-p (exec)
  "Return non-nil when a ghostel is loadable whose `ghostel-exec' is EXEC.
EXEC non-nil asks for a ghostel with `ghostel-exec', nil for one without.
The native module must load too, so the test fails on tmuxel, not on
a missing module."
  (and (tmuxel-backend-test--loadable-p 'ghostel)
       (eq (and (fboundp 'ghostel-exec) t) (and exec t))
       ;; Never let ghostel offer to download or build it: in batch the
       ;; prompt would read stdin.
       (let ((mod (concat "ghostel-module" module-file-suffix)))
         (seq-some (lambda (dir) (file-exists-p (expand-file-name mod dir)))
                   (list (file-name-directory (locate-library "ghostel"))
                         (expand-file-name
                          ".." (file-name-directory (locate-library "ghostel"))))))))

(defun tmuxel-backend-test--helper-clients (helper)
  "Return the non-control tmux clients attached to session HELPER."
  (seq-filter
   (lambda (line)
     (pcase (split-string line "\t")
       (`(,session ,flags . ,_)
        (and (equal session helper)
             (not (string-match-p "control-mode" flags))))))
   (split-string (tmuxel-test--tmux "list-clients"
                                    "-F" "#{client_session}\t#{client_flags}")
                 "\n" t)))

(defun tmuxel-backend-test--helpers ()
  "Return the names of the helper sessions on the test server."
  (mapcar #'tmuxel-session-name (tmuxel-snapshot-helpers (tmuxel-snapshot))))

(defun tmuxel-backend-test--buffer-text (buffer)
  "Return the text of BUFFER, letting its terminal redraw first."
  (with-current-buffer buffer
    ;; ghostel draws on a timer; force the pending frame out.
    (when (and (boundp 'ghostel--term) ghostel--term)
      (cond ((fboundp 'ghostel--redraw-now)
             (ignore-errors (ghostel--redraw-now buffer t)))
            ((fboundp 'ghostel--delayed-redraw)
             (ignore-errors (ghostel--delayed-redraw buffer)))))
    (buffer-substring-no-properties (point-min) (point-max))))

(defun tmuxel-backend-test--exercise (backend)
  "Open a tmux window with BACKEND and check its whole life."
  (tmuxel-test--with-server
    (let* ((tmuxel-terminal-backend backend)
           ;; Users who name terminal buffers after their title must not
           ;; break tmuxel's names.
           (ghostel-buffer-name-function (lambda (_) "*hijacked*"))
           (vterm-buffer-name-string "*hijacked %s*")
           (tmuxel-monitor nil)
           (tmuxel-cache-directory (make-temp-file "tmuxel-cache" t))
           (target (tmuxel-test--target "alpha" 1))
           (wid (tmuxel-test--window-id "alpha" 1))
           (marker (format "tmuxel-%s-%d" backend (random 1000000)))
           ;; As if Emacs ran inside tmux: the client must still attach.
           ;; tmux 3.6a judges nesting by the client's tty, not by $TMUX,
           ;; so this only bites on tmux versions that read $TMUX.
           (buf (let ((process-environment
                       (append '("TMUX=/nonexistent/tmuxel,1,0" "TMUX_PANE=%99")
                               process-environment)))
                  (tmuxel-open target)))
           (helper (buffer-local-value 'tmuxel--helper buf)))
      (unwind-protect
          (progn
            ;; Name and process.
            (should (buffer-live-p buf))
            (should (equal (buffer-name buf) "*tmux alpha:1 a2*"))
            (should (buffer-local-value 'tmuxel-buffer-mode buf))
            (should (tmuxel-test--wait (lambda () (tmuxel--buffer-live-p buf)) 10))
            ;; A client is attached to the helper, which shows the home window.
            (should (tmuxel-test--wait
                     (lambda () (tmuxel-backend-test--helper-clients helper)) 10))
            (let ((client (tmuxel-test--client-of buf)))
              (should client)
              (should (equal (tmuxel-client-session-name client) helper))
              (should (equal (tmuxel-client-window-id client) wid))
              ;; Found by its own pid, not by being the only client.
              (should (equal (tmuxel-client-pid client) (tmuxel--buffer-pid buf))))
            ;; Output from tmux reaches the buffer.  A fixed command, not
            ;; typing into the user's shell, so a shell banner cannot
            ;; interfere.  tmux forwards the title to the client terminal,
            ;; which must not rename the buffer behind tmuxel's back.
            (tmuxel-test--tmux "set-option" "-g" "set-titles" "on")
            (tmuxel-test--tmux "set-option" "-g" "set-titles-string" "hijack #T")
            (tmuxel-test--tmux "respawn-pane" "-k" "-t" wid
                               (format "printf '\\033]2;%%s\\033\\\\%%s-%%s\\n' title %s ok; exec sleep 600"
                                       marker))
            (should (tmuxel-test--wait
                     (lambda () (string-match-p
                                 (regexp-quote (concat marker "-ok"))
                                 (tmuxel-backend-test--buffer-text buf)))
                     15))
            (tmuxel-test--wait (lambda () nil) 0.5)
            (should (equal (buffer-name buf) "*tmux alpha:1 a2*"))
            ;; Drift: the client is switched away on the tmux side, and
            ;; `tmuxel-open' brings it home, which needs the client's name.
            (let ((client (tmuxel-test--client-of buf)))
              (tmuxel-test--tmux "switch-client" "-c" (tmuxel-client-name client)
                                 "-t" "=zeta")
              ;; Forget the client, as if it drifted before tmuxel ever
              ;; looked: it must be found again by tty or pid.
              (with-current-buffer buf (setq tmuxel--client nil))
              (should (tmuxel-test--wait
                       (lambda () (null (tmuxel-backend-test--helper-clients helper)))))
              (should (eq (tmuxel-open target) buf))
              (should (tmuxel-test--wait
                       (lambda () (tmuxel-backend-test--helper-clients helper)))))
            ;; The client exiting on the tmux side kills the buffer.
            (let* ((buf2 (tmuxel-open (tmuxel-test--target "alpha" 2)))
                   (helper2 (buffer-local-value 'tmuxel--helper buf2)))
              (should (tmuxel-test--wait
                       (lambda () (tmuxel-backend-test--helper-clients helper2)) 10))
              (tmuxel-test--tmux "kill-session" "-t" (concat "=" helper2))
              (should (tmuxel-test--wait (lambda () (not (buffer-live-p buf2))) 10)))
            ;; Killing the buffer kills the helper and only the helper.
            (let ((kill-buffer-query-functions nil)) (kill-buffer buf))
            (should (tmuxel-test--wait
                     (lambda () (not (member helper (tmuxel-backend-test--helpers))))
                     10))
            (should (tmuxel-test--session-id "alpha")))
        (when (buffer-live-p buf)
          (let ((kill-buffer-query-functions nil)) (kill-buffer buf)))
        (delete-directory tmuxel-cache-directory t)))))

(ert-deftest tmuxel-backend-test-ghostel-exec ()
  "ghostel >= 0.67: `ghostel-exec' runs tmux directly."
  (skip-unless (tmuxel-backend-test--ghostel-p t))
  (tmuxel-backend-test--exercise 'ghostel))

(ert-deftest tmuxel-backend-test-ghostel-legacy ()
  "ghostel without `ghostel-exec': the wrapper script is the shell."
  (skip-unless (tmuxel-backend-test--ghostel-p nil))
  (tmuxel-backend-test--exercise 'ghostel))

(ert-deftest tmuxel-backend-test-vterm ()
  (skip-unless (tmuxel-backend-test--loadable-p 'vterm))
  (tmuxel-backend-test--exercise 'vterm))

(ert-deftest tmuxel-backend-test-eat ()
  (skip-unless (tmuxel-backend-test--loadable-p 'eat))
  (tmuxel-backend-test--exercise 'eat))

(ert-deftest tmuxel-backend-test-term ()
  (tmuxel-backend-test--exercise 'term))

(provide 'tmuxel-backend-test)

;;; tmuxel-backend-test.el ends here
