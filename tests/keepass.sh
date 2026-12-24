#!/bin/sh
# A disposable KDBX, an isolated consumer and an ordinary control client.
set -eu
umask 077
exe=$1
lab=$(mktemp -d /tmp/atty-kp.XXXXXXXX)
cd "$lab"
export HOME="$lab" XDG_RUNTIME_DIR="$lab" XDG_CONFIG_HOME="$lab/config" XDG_STATE_HOME="$lab/state"
export SHELL=/bin/sh TERM=xterm-256color LANG=C.UTF-8
export PATH="$(dirname "$exe"):$PATH"
unset ATTY_SOCKET ATTY_SERVER ATTY_PANE ATTY_PANE_ID ATTY_SECRET_SOCKET
atty_admin() { "$exe" -L vault "$@"; }
trap 'atty_admin stop-server >/dev/null 2>&1 || true; rm -rf -- "$lab"' EXIT
mkdir -p config/atty
export ATTY_KEEPASS_DB="$lab/work space.kdbx" ATTY_KEEPASS_KEY_FILE="$lab/work.key"
keepassxc-cli db-create -q --set-key-file "$ATTY_KEEPASS_KEY_FILE" "$ATTY_KEEPASS_DB"
reject() {
    if "$@" >out 2>err; then echo "Unexpected success" >&2; exit 1; fi
    test ! -s out
}
reject "$exe" secret get -q
reject "$exe" secret get missing
reject "$exe" secret add registry -- sh -c 'echo partial; exit 23'
reject "$exe" secret get registry
reject "$exe" secret add registry </dev/null
printf 'invalid\nsecond\n' | reject "$exe" secret add registry
"$exe" secret add separate -- printf '%s' --fresh
test "$("$exe" secret get separate)" = --fresh
ATTY_KEEPASS_KEY_FILE="$lab/wrong.key" reject "$exe" secret get separate
test ! -e "$lab/atty/vault"
isolate=t
if test "$(uname -s)" != Linux; then isolate=nil; fi
cat >config/atty/init.lisp <<EOF_INIT
(configure :check-for-updates nil :desk t)
(defserver vault
  :vault (keepass-vault :database "$lab/work space.kdbx" :key-file "$lab/work.key"
                        :entries '(("stage/token" "registry") ("prod/token" "separate")))
  (session "app" (window "test"
    (columns (pane "/bin/sh" :name "producer"
                   :secrets '((:write "stage/*") (:read "stage/*") (:remove "stage/*")))
             (pane "/bin/sh" :name "consumer" :isolate $isolate :secrets '((:request "stage/token")))
             (pane "/bin/sh" :name "other" :isolate $isolate)))))
EOF_INIT

send() { atty_admin send-keys "$1" "$2" RET; }
expect() {
    count=0
    until atty_admin read-pane "$1" 80 | grep -Fxq "$2"; do
        count=$((count+1))
        if test "$count" -gt 120; then echo "Timed out waiting for $1 $2" >&2; atty_admin secret audit >&2; atty_admin read-pane "$1" 8 >&2; exit 1; fi
        sleep .1
    done
}
ticket() {
    atty_admin secret requests | awk 'NR==1 {print $1}'
}
request_access() {
    send consumer 'atty secret request stage/token'
    for i in $(seq 1 100); do
        id=$(ticket)
        if test -n "$id"; then return; fi
        sleep .1
    done
    echo "No request" >&2; exit 1
}
atty_admin start
send producer 'test -z "$ATTY_KEEPASS_KEY_FILE" && atty secret add stage/token -- printf "sample-%s" "42-value" && echo stored'
expect producer stored
send producer 'test "$(atty secret list)" = stage/token && echo scoped'
expect producer scoped
send consumer 'if ! atty secret get stage/token >/dev/null; then echo refused; fi'
expect consumer refused
if test "$isolate" = t; then
    send other "test ! -e '$lab/work.key' && test ! -e '$lab/atty/vault' && test ! -e '$lab/config/atty/init.lisp' && echo isolated"
    expect other isolated
fi
send other 'if ! ATTY_PANE_ID=1 ATTY_PANE=producer atty secret get stage/token >/dev/null; then echo denied; fi'
expect other denied
send consumer 'if ! atty secret request prod/token; then echo private; fi'
expect consumer private
request_access
atty_admin agent list --blocked --json >pending
grep -Fq "$id" pending
grep -Fq 'Read secret stage/token?' pending
send producer "if ! atty -L vault secret approve $id; then echo no-self-approval; fi"
expect producer no-self-approval
atty_admin secret deny "$id"
test "$(atty_admin agent list --blocked --json)" = '[]'
reject atty_admin secret approve "$id"
request_access
atty_admin secret approve "$id"
reject atty_admin secret approve "$id"
send consumer 'v=$(atty secret get stage/token) && case "$v" in sample-4[2]-value) echo received;; esac; unset v'
expect consumer received
send consumer 'if ! atty secret get stage/token >/dev/null; then echo spent; fi'
expect consumer spent
atty_admin secret grant stage/token consumer 15m
send producer 'printf "rotated-%s" "ü!" | atty secret update stage/token && echo rotated'
expect producer rotated
send consumer 'v=$(atty secret get stage/token) && case "$v" in rotated-*) echo latest;; esac; unset v'
expect consumer latest
atty_admin secret revoke stage/token consumer
send consumer 'if ! atty secret get stage/token >/dev/null; then echo revoked; fi'
expect consumer revoked
atty_admin secret grant stage/token consumer pane
atty_admin secret audit >audit
grep -q 'consumer .* get stage/token denied' audit
atty_admin restart-server
send consumer 'if ! atty secret get stage/token >/dev/null; then echo reset; fi'
expect consumer reset
send producer 'atty secret get stage/token >/dev/null && echo persistent'
expect producer persistent
request_access
atty_admin reload-init
reject atty_admin secret approve "$id"
atty_admin secret grant stage/token consumer pane
request_access
send producer 'atty secret remove stage/token && echo removed'
expect producer removed
reject "$exe" secret get registry
reject atty_admin secret approve "$id"
send producer 'atty secret add stage/token -- printf "replacement-%s" "value" && echo replaced'
expect producer replaced
send consumer 'if ! atty secret get stage/token >/dev/null; then echo forgotten; fi'
expect consumer forgotten
atty_admin save
atty_admin agent list --json >inventory
for p in producer consumer other; do atty_admin read-pane "$p" 300 >"$p.txt"; done
atty_admin stop-server
if grep -aFrq -e 'sample-42-value' -e 'rotated-ü!' -e 'replacement-value' state ./*.txt audit pending inventory atty/vault.log "$ATTY_KEEPASS_DB"; then
    echo 'Found a fixture secret in the UI, logs, inventory or saved data.' >&2; exit 1
fi
echo 'PASS KeePass, pane identity, approval, isolation, revocation, rotation, restart, reload and non-disclosure'
