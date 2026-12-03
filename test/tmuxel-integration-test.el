;;; tmuxel-integration-test.el --- tmuxel with VOMPECCC loaded -*- lexical-binding: t; -*-

;;; Commentary:

;; The same server fixture as tmuxel-test.el, with Consult, Marginalia
;; and Embark on the load path.  Each test is skipped when its package
;; is missing.  The minibuffer itself is not driven (a batch minibuffer
;; reads stdin); the pieces tmuxel hands to each package are.

;;; Code:

(require 'ert)
(require 'tmuxel-test)

(ert-deftest tmuxel-integration-marginalia ()
  (skip-unless (require 'marginalia nil t))
  (tmuxel-test--with-server
    (let ((marginalia-annotators (copy-tree marginalia-annotators)))
      (tmuxel-mode 1)
      (unwind-protect
          (let* ((cand (nth 2 (tmuxel-candidates (tmuxel-snapshot))))
                 (target (tmuxel-candidate-target cand)))
            (should (assq 'tmuxel-window marginalia-annotators))
            ;; Marginalia's multi-category dispatcher hands us the cdr.
            (let ((ann (marginalia-annotate-multi-category cand)))
              (should (string-match-p "1 pane " ann))
              (should (get-text-property 0 'marginalia--align ann)))
            (should (equal (tmuxel-marginalia-annotate target)
                           (marginalia-annotate-multi-category cand)))
            ;; Inside a tmuxel prompt the rows on screen are the tree rows,
            ;; wider than the candidate strings Marginalia measures: the
            ;; annotation aligns on them itself.
            (let* ((tmuxel--align-column 42)
                   (ann (tmuxel-marginalia-annotate target)))
              (should-not (text-property-any 0 (length ann) 'marginalia--align t ann))
              (should (equal (get-text-property 0 'display ann)
                             '(space :align-to (+ left 42))))))
        (tmuxel-mode -1)
        (should-not (assq 'tmuxel-window marginalia-annotators))))))

(ert-deftest tmuxel-integration-embark ()
  (skip-unless (require 'embark nil t))
  (tmuxel-test--with-server
    (let ((embark-keymap-alist (copy-tree embark-keymap-alist))
          (embark-default-action-overrides (copy-tree embark-default-action-overrides)))
      (tmuxel-mode 1)
      (unwind-protect
          (let* ((cand (nth 2 (tmuxel-candidates (tmuxel-snapshot))))
                 (refined (embark--refine-multi-category 'multi-category cand)))
            ;; Embark sees the real category and the canonical target.
            (should (eq (car refined) 'tmuxel-window))
            (should (equal (cdr refined) (tmuxel-candidate-target cand)))
            (should (equal (alist-get 'tmuxel-window embark-keymap-alist)
                           '(tmuxel-embark-window-map)))
            (should (eq (keymap-parent tmuxel-embark-window-map) embark-general-map))
            (should (eq (alist-get 'tmuxel-window embark-default-action-overrides)
                        #'tmuxel-action-open))
            ;; Running the bound action on the refined target works.
            (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "via-embark")))
              (funcall (keymap-lookup tmuxel-embark-window-map "r") (cdr refined)))
            (should (equal (tmuxel-window-name (tmuxel-resolve (cdr refined)))
                           "via-embark")))
        (tmuxel-mode -1)
        (should-not (alist-get 'tmuxel-window embark-keymap-alist))))))

(ert-deftest tmuxel-integration-embark-export-and-transform ()
  (skip-unless (require 'embark nil t))
  (tmuxel-test--with-server
    (let ((embark-keymap-alist (copy-tree embark-keymap-alist))
          (embark-transformer-alist (copy-tree embark-transformer-alist))
          (embark-exporters-alist (copy-tree embark-exporters-alist))
          (embark-default-action-overrides (copy-tree embark-default-action-overrides)))
      (tmuxel-mode 1)
      (unwind-protect
          (progn
            (should (eq (alist-get 'tmuxel-window embark-exporters-alist)
                        #'tmuxel-list-export))
            ;; A consult-buffer item reaches Embark as its display string.
            (let* ((item (car (tmuxel-consult--items)))
                   (out (funcall (alist-get 'tmuxel-window embark-transformer-alist)
                                 'tmuxel-window item)))
              (should (equal out (cons 'tmuxel-window (tmuxel-test--target "zeta" 0))))))
        (tmuxel-mode -1)
        (should-not (alist-get 'tmuxel-window embark-exporters-alist))
        (should-not (alist-get 'tmuxel-window embark-transformer-alist))))))

(ert-deftest tmuxel-integration-consult-narrow ()
  (skip-unless (require 'consult nil t))
  (tmuxel-test--with-server
    (let* ((cands (tmuxel-candidates (tmuxel-snapshot) '(session window pane)))
           (count (lambda (key)
                    (let ((consult--narrow key))
                      (seq-count #'tmuxel--narrow-predicate cands)))))
      (should (= (funcall count ?s) 2))
      (should (= (funcall count ?w) 4))
      (should (= (funcall count ?p) 4))
      (should (= (funcall count ?e) 0))
      (tmuxel-open (tmuxel-test--target "alpha" 1))
      (should (= (funcall count ?e) 1)))))

(ert-deftest tmuxel-integration-consult-preview ()
  (skip-unless (require 'consult nil t))
  (tmuxel-test--with-server
    (tmuxel--call "send-keys" "-t" "=alpha:2" "-l" "echo preview-marker")
    (tmuxel--call "send-keys" "-t" "=alpha:2" "Enter")
    (sleep-for 0.3)
    (let* ((cands (tmuxel-candidates (tmuxel-snapshot)))
           (a3 (nth 3 cands))
           (cache (make-hash-table :test #'equal))
           (name (tmuxel--preview-buffer a3 cache)))
      (should (string-match-p "preview-marker"
                              (with-current-buffer name (buffer-string))))
      ;; A window already open in Emacs previews as its own buffer.
      (let ((buf (tmuxel-open (tmuxel-candidate-target a3))))
        (should (equal (tmuxel--preview-buffer a3 cache) (buffer-name buf)))))))

(provide 'tmuxel-integration-test)

;;; tmuxel-integration-test.el ends here
