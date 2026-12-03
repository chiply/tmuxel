;;; tmuxel-degrade-test.el --- tmuxel with none of its optional packages -*- lexical-binding: t; -*-

;;; Commentary:

;; Run in `emacs -Q' with only tmuxel on the load path: every feature
;; must load and work without Consult, Marginalia, Embark, Orderless or
;; a terminal package beyond `term'.  Skipped when any of them can be
;; found, so the CI job that runs it installs nothing.

;;; Code:

(require 'ert)
(require 'tmuxel-test)
(require 'tmuxel)

(defconst tmuxel-degrade--optional
  '(consult marginalia embark orderless vertico ghostel vterm eat)
  "Packages tmuxel may use but must not need.")

(defun tmuxel-degrade--bare-p ()
  "Return non-nil when no optional package can be loaded."
  (not (seq-some (lambda (f) (locate-library (symbol-name f)))
                 tmuxel-degrade--optional)))

(ert-deftest tmuxel-degrade-nothing-optional-loaded ()
  (skip-unless (tmuxel-degrade--bare-p))
  (tmuxel-mode 1)
  (unwind-protect
      (dolist (f tmuxel-degrade--optional)
        (should-not (featurep f)))
    (tmuxel-mode -1)))

(ert-deftest tmuxel-degrade-everything-works-bare ()
  (skip-unless (tmuxel-degrade--bare-p))
  (tmuxel-test--with-server
    (tmuxel-mode 1)
    (unwind-protect
        (let ((a2 (tmuxel-test--target "alpha" 1)))
          (should (eq (tmuxel--backend) 'term))
          ;; The tree through plain completing-read.
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (_p table &rest _)
                       (should (eq (alist-get 'annotation-function
                                              (cdr (funcall table "" nil 'metadata)))
                                   #'tmuxel-annotate))
                       "alpha:1 a2")))
            (should (equal (tmuxel-candidate-target (tmuxel-read "x: ")) a2)))
          ;; Open, act through the fallback menu, capture, list, send.
          (should (buffer-live-p (tmuxel-open a2)))
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (_p table &rest _)
                       (seq-find (lambda (c) (string-match-p "rename window" c))
                                 (all-completions "" table))))
                    ((symbol-function 'read-string) (lambda (&rest _) "bare")))
            (tmuxel-act a2))
          (should (equal (tmuxel-window-name (tmuxel-resolve a2)) "bare"))
          (kill-buffer (tmuxel-capture-show a2))
          (let ((tmuxel-list-refresh-interval nil))
            (kill-buffer (tmuxel-list)))
          (tmuxel-send-string-to a2 "echo bare")
          ;; The consult source is plain data and needs no Consult.
          (should (= (length (tmuxel-consult--items)) 3)))
      (tmuxel-mode -1))))

(provide 'tmuxel-degrade-test)

;;; tmuxel-degrade-test.el ends here
