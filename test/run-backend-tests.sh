#!/bin/sh
# Run tmuxel's terminal backend tests, one Emacs per terminal package.
#
#   TMUXEL_GHOSTEL_DIR  dirs holding ghostel.el (+ its native module),
#                       colon-separated: one with ghostel-exec (>= 0.67),
#                       one without, or both
#   TMUXEL_VTERM_DIR    dir holding vterm.el and vterm-module.so
#   TMUXEL_EAT_DIR      dir holding eat.el
#   TMUXEL_LOAD_PATH    colon-separated dirs every run gets, for the
#                       packages' own dependencies (compat on Emacs 29)
#   EMACS               Emacs to run (default: emacs)
#   TMUXEL_TIMEOUT      seconds per Emacs run (default: 180)
#
# The built-in term backend always runs.  A package dir that is set but
# makes its test skip counts as a failure, so CI notices a broken setup.
# Run from anywhere; exits non-zero when any run fails.

set -u
here=$(cd "$(dirname "$0")/.." && pwd)
emacs=${EMACS:-emacs}
limit=${TMUXEL_TIMEOUT:-180}
status=0

if [ -n "${TMUXEL_LOAD_PATH:-}" ]; then
  # The trailing colon keeps Emacs's own load-path after these dirs.
  EMACSLOADPATH="$TMUXEL_LOAD_PATH:${EMACSLOADPATH:-}"
  export EMACSLOADPATH
fi

if command -v timeout >/dev/null 2>&1; then to="timeout $limit"
elif command -v gtimeout >/dev/null 2>&1; then to="gtimeout $limit"
else to=""
fi

# run TEST [DIR]: run ert test TEST with DIR on load-path.
run() {
  test=$1 dir=${2:-}
  echo "=== $test${dir:+ ($dir)}"
  out=$($to "$emacs" -Q --batch --eval '(setq load-prefer-newer t)' \
          -L "$here" -L "$here/test" ${dir:+-L "$dir"} \
          -l "$here/test/tmuxel-backend-test.el" \
          --eval "(ert-run-tests-batch-and-exit '$test)" 2>&1)
  rc=$?
  echo "$out" | grep -E '^ *(passed|FAILED|skipped) |^Cannot load ' || true
  if [ $rc -ne 0 ]; then
    echo "$out" | sed -n '/condition:/,/FAILED/p'
    [ $rc -eq 124 ] && echo "timed out after ${limit}s"
    echo "FAIL $test"; status=1
  elif echo "$out" | grep -q '^ *skipped '; then
    echo "FAIL $test: skipped although its package dir was given"; status=1
  fi
}

run tmuxel-backend-test-term

if [ -n "${TMUXEL_GHOSTEL_DIR:-}" ]; then
  old_ifs=$IFS; IFS=:
  for dir in $TMUXEL_GHOSTEL_DIR; do
    IFS=$old_ifs
    if grep -qs '(defun ghostel-exec ' "$dir/ghostel.el"; then
      run tmuxel-backend-test-ghostel-exec "$dir"
    else
      run tmuxel-backend-test-ghostel-legacy "$dir"
    fi
  done
  IFS=$old_ifs
fi
[ -n "${TMUXEL_VTERM_DIR:-}" ] && run tmuxel-backend-test-vterm "$TMUXEL_VTERM_DIR"
[ -n "${TMUXEL_EAT_DIR:-}" ] && run tmuxel-backend-test-eat "$TMUXEL_EAT_DIR"

exit $status
