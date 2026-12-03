;;; install-deps.el --- Install test dependencies into .deps/ -*- lexical-binding: t; -*-

;;; Commentary:

;; emacs -Q --batch -l test/install-deps.el PACKAGE...
;;
;; Installs each PACKAGE from GNU ELPA / MELPA into .deps/ (package.el
;; format), for the CI jobs and `make' targets that test tmuxel with
;; optional packages present.  The degradation job installs nothing.

;;; Code:

(require 'package)

(setq package-user-dir (expand-file-name ".deps" default-directory)
      package-archives '(("gnu" . "https://elpa.gnu.org/packages/")
                         ("nongnu" . "https://elpa.nongnu.org/nongnu/")
                         ("melpa" . "https://melpa.org/packages/")))
(package-initialize)
(package-refresh-contents)
(dolist (name command-line-args-left)
  (let ((pkg (intern name)))
    (unless (package-installed-p pkg)
      (package-install pkg))))
(setq command-line-args-left nil)

;;; install-deps.el ends here
