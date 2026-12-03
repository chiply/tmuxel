# tmuxel: build, test and lint.  CI runs these same targets.
#
#   make compile           byte-compile, warnings are errors
#   make test              unit + feature tests, no optional packages
#   make test-degrade      prove nothing optional is needed (bare Emacs)
#   make deps              install Consult/Marginalia/Embark + linters to .deps/
#   make test-integration  tests with Consult/Marginalia/Embark present
#   make test-backends     terminal backends (see test/run-backend-tests.sh)
#   make lint              package-lint, checkdoc, relint

EMACS ?= emacs
BATCH = $(EMACS) -Q --batch --eval '(setq load-prefer-newer t)' -L . -L test
WITH_DEPS = --eval "(progn (require 'package) \
  (setq package-user-dir (expand-file-name \".deps\")) (package-initialize))"
SRCS = $(filter-out %-autoloads.el %-pkg.el,$(wildcard tmuxel*.el))
OPTIONAL = consult marginalia embark
LINTERS = package-lint relint

.PHONY: all compile test test-degrade deps test-integration test-backends lint clean

all: compile test

compile:
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile $(SRCS)

test:
	$(BATCH) -l test/tmuxel-test.el -l test/tmuxel-features-test.el \
	  -f ert-run-tests-batch-and-exit

test-degrade:
	$(BATCH) -l test/tmuxel-degrade-test.el --eval \
	  "(unless (tmuxel-degrade--bare-p) (error \"Optional packages are on the load path\"))" \
	  -f ert-run-tests-batch-and-exit

deps:
	$(EMACS) -Q --batch -l test/install-deps.el $(OPTIONAL) $(LINTERS)

test-integration:
	$(BATCH) $(WITH_DEPS) -l test/tmuxel-integration-test.el \
	  -l test/tmuxel-features-test.el -f ert-run-tests-batch-and-exit

test-backends:
	sh test/run-backend-tests.sh

# checkdoc's verb check is on by default before Emacs 31; turn it on so
# a newer local Emacs agrees with CI.
#
# package-lint warns about the two `with-eval-after-load' calls that
# register with Marginalia and Embark whenever they load; they run inside
# `tmuxel-mode', not at load time, so warnings are shown but not fatal.
lint:
	$(BATCH) $(WITH_DEPS) --eval "(progn (require 'package-lint) \
	  (setq package-lint-main-file \"tmuxel.el\" \
	        package-lint-batch-fail-on-warnings nil))" \
	  -f package-lint-batch-and-exit $(SRCS)
	@for f in $(SRCS); do \
	  out=$$($(BATCH) --eval "(progn (require 'checkdoc) \
	    (setq checkdoc-verb-check-experimental-flag t) \
	    (checkdoc-file \"$$f\"))" 2>&1); \
	  if echo "$$out" | grep -q "^$$f:[0-9]*:"; then echo "$$out"; exit 1; fi; \
	done; echo "checkdoc: clean"
	$(BATCH) $(WITH_DEPS) -l relint -f relint-batch $(SRCS) test/*.el

clean:
	rm -f *.elc test/*.elc
