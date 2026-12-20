#!/bin/sh
# Run in an empty temporary directory supplied by the caller. Needs only a POSIX shell.
set -eu
exe=$1
test -x "$exe"
mkdir -m 700 lab
cd lab
export HOME="$PWD" XDG_RUNTIME_DIR="$PWD" XDG_CONFIG_HOME="$PWD/config" XDG_STATE_HOME="$PWD/state"
export SHELL=/bin/sh TERM=xterm-256color LANG=C.UTF-8
mkdir -p config/atty
echo '(configure :check-for-updates nil :restore-programs :typed)' > config/atty/init.lisp
atty() { "$exe" -L recovery "$@"; }
trap 'atty stop-server >/dev/null 2>&1 || true' EXIT
atty version
atty agent spawn deploy --name console -- /bin/sh
atty send-keys console 'echo $$ > old.pid; echo saved-$((17+25))' RET
wait_file() {
    n=0
    until test -s "$1"; do
        n=$((n+1))
        test "$n" -le 80 || { atty read-pane console; exit 1; }
        sleep 0.1
    done
}
wait_file old.pid
# Separate client threads must not share a temporary pane or tree file.
atty save & first=$!
atty save & second=$!
atty save & third=$!
atty save
wait "$first"
wait "$second"
wait "$third"
# Block atomic replacement of one pane in this disposable fixture.
# A failed checkpoint must never close the PTY or acknowledge success.
pane="$XDG_STATE_HOME/atty/recovery/panes/1.sexp"
test -s "$pane"
mv "$pane" "$pane.previous"
mkdir "$pane"
for action in save restart-server stop-server; do
    if atty "$action" > result 2>&1; then cat result; exit 1; fi
    grep -i 'save incomplete' result
done
mv "$pane" "$pane.blocked"
mv "$pane.previous" "$pane"
atty send-keys console 'echo $$ > kept.pid' RET
wait_file kept.pid
test "$(cat kept.pid)" = "$(cat old.pid)"
atty save
atty restart-server
atty send-keys console 'echo $$ > live.pid' RET
wait_file live.pid
test "$(cat live.pid)" = "$(cat old.pid)"
test -f "$XDG_STATE_HOME/atty/recovery/pid.sexp"
atty stop-server
test ! -e "$XDG_STATE_HOME/atty/recovery/pid.sexp"
atty list | grep deploy
atty start
atty read-pane console | grep saved-42
atty agent list --json | grep -q '"origin":"disk"'
atty send-keys console 'echo $$ > restored.pid' RET
wait_file restored.pid
test "$(cat restored.pid)" != "$(cat old.pid)"
echo 'Live shell PID preserved. Disk restore recovered the session, named pane and output in a new shell.'
