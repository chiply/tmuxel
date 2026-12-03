; -*- lexical-binding: t -*-

(package "tmuxel"
; x-release-please-start-version
         "0.1.0"
; x-release-please-end
         "Instant access to tmux sessions and windows")

(website-url "https://github.com/chiply/tmuxel")
(keywords "terminals" "processes" "convenience")

(package-file "tmuxel.el")
(files "tmuxel*.el")

(script "test" "make test")

(source "gnu")
(source "melpa")

(depends-on "emacs" "29.1")

(development
 (depends-on "consult")
 (depends-on "marginalia")
 (depends-on "embark")
 (depends-on "package-lint")
 (depends-on "elisp-lint")
 (depends-on "relint"))
