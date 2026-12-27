#!/bin/sh
# A disposable KDBX, a consumer and an ordinary control client.
set -eu
umask 077
exe=$1
lab=$(mktemp -d /tmp/atty-kp.XXXXXXXX)
cd "$lab"
export HOME="$lab" XDG_RUNTIME_DIR="$lab" XDG_CONFIG_HOME="$lab/config" XDG_STATE_HOME="$lab/state"
export SHELL=/bin/sh TERM=xterm-256color LANG=C.UTF-8
export PATH="$(dirname "$exe"):$PATH"
unset ATTY_SOCKET ATTY_SERVER ATTY_PANE ATTY_PANE_ID ATTY_SECRET_SOCKET
server=vault
atty_admin() { "$exe" -L "$server" "$@"; }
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
cat >config/atty/init.lisp <<EOF_INIT
(configure :check-for-updates nil :desk t)
(defserver vault
  :vault (keepass-vault :database "$lab/work space.kdbx" :key-file "$lab/work.key"
                        :entries '(("stage/token" "registry") ("prod/token" "separate")))
  (session "app" (window "test"
    (columns (pane "/bin/sh" :name "producer"
                   :secrets '((:write "stage/*") (:read "stage/*") (:remove "stage/*")))
             (pane "/bin/sh" :name "consumer" :secrets '((:request "stage/token")))
             (pane "/bin/sh" :name "other")
             (pane "/bin/sh" :name "private" :privacy t)))))
EOF_INIT

private_command() {
    if atty_admin "$@" >out 2>&1; then echo "Private pane allowed $1" >&2; exit 1; fi
    grep -Fiq "private pane" out || { cat out >&2; exit 1; }
}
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
    attempt=0
    while test "$attempt" -lt 100; do
        attempt=$((attempt+1))
        id=$(ticket)
        if test -n "$id"; then return; fi
        sleep .1
    done
    echo "No request" >&2; exit 1
}
# No defserver, no role, two ordinary shells. The creator owns the new
# entry. The other shell must ask explicitly, even when it knows the name.
server=adhoc
atty_admin start
atty_admin agent spawn live --name maker -- /bin/sh
atty_admin agent spawn live --name consumer -- /bin/sh
atty_admin secret status | grep -q Memory
send maker 'unset ATTY_SECRET_SOCKET; atty secret status | grep -q Memory && echo inherited'
expect maker inherited
send maker 'atty secret add stage/token -- printf "in-memory-%s" "data" && echo created'
expect maker created
send consumer 'test -z "$(atty secret list)" && ! atty secret get stage/token >/dev/null && echo private'
expect consumer private
send consumer 'if ! atty secret update stage/token -- printf invalid; then echo protected; fi'
expect consumer protected
request_access
atty_admin secret approve "$id"
send consumer 'test -n "$(atty secret get stage/token)" && ! atty secret get stage/token >/dev/null && echo once'
expect consumer once
atty_admin stop-server

# Attach a password-only KDBX to a running server from an outside terminal.
server=password
password() { printf 'fixture-%s\n' master; }
{ password; password; } | keepassxc-cli db-create -q -p "$lab/locked.kdbx"
atty_admin start
atty_admin agent spawn live --name maker -- /bin/sh
atty_admin agent spawn live --name consumer -- /bin/sh
printf 'wrong\n' | reject "$exe" -L "$server" secret unlock "$lab/locked.kdbx"
password | atty_admin secret unlock "$lab/locked.kdbx"
atty_admin secret status | grep -q unlocked
send maker 'atty secret add token -- printf "password-only-%s" "data" && echo stored'
expect maker stored
send maker 'atty secret update token -- printf "changed-%s" "data" && echo updated'
expect maker updated
atty_admin secret grant token consumer pane
send consumer 'v=$(atty secret get token) && case "$v" in changed-*) echo received;; esac; unset v'
expect consumer received
atty_admin secret lock
send maker 'atty secret status | grep -q "· locked" && ! atty secret get token >/dev/null && echo locked'
expect maker locked
# A synthetic fixture password lets us distinguish rejection by identity
# from rejection by the database. Drop both hints for this subprocess only.
send consumer '(unset ATTY_SECRET_SOCKET ATTY_SOCKET; if ! printf "fixture-%s\\n" master | atty -L password secret unlock; then echo rejected; fi)'
expect consumer rejected
atty_admin secret status | grep -q '· locked'
password | atty_admin secret unlock
send consumer 'if ! atty secret get token >/dev/null; then echo expired; fi'
expect consumer expired
send maker 'atty secret get token >/dev/null && echo reopened'
expect maker reopened
atty_admin secret audit >password.audit
atty_admin restart-server
atty_admin secret status | grep -q '· locked'
send maker 'if ! atty secret get token >/dev/null; then echo locked-again; fi'
expect maker locked-again
password | atty_admin secret unlock
# No temporary grant or creator permission survived the restart.
send maker 'if ! atty secret get token >/dev/null; then echo needs-grant; fi'
expect maker needs-grant
atty_admin secret grant token maker once
send maker 'atty secret get token >/dev/null && echo persisted'
expect maker persisted
atty_admin stop-server

server=vault
atty_admin start
private_command read-pane private
private_command agent snapshot private --no-redact
private_command agent observe private
send producer 'test -z "$ATTY_KEEPASS_KEY_FILE" && atty secret add stage/token -- printf "sample-%s" "42-value" && echo stored'
expect producer stored
send producer 'test "$(atty secret list)" = stage/token && echo scoped'
expect producer scoped
send consumer 'if ! atty secret get stage/token >/dev/null; then echo refused; fi'
expect consumer refused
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
# macOS sh 3.2 can interpret a trailing ! in double quotes as history
# syntax. Have printf produce the UTF-8 bytes and ! after shell parsing.
send producer 'printf "rotated-\303\274\041" | atty secret update stage/token && echo rotated'
expect producer rotated
# A process can consume the real value. Printing it through a PTY must
# leave only masks, even in an explicitly unredacted screen capture.
send producer 'atty secret get stage/token | cat && echo printed'
expect producer printed
atty_admin read-pane producer 100 | grep -Fq '••••••••••'
atty_admin agent snapshot producer --no-redact >capture.txt
atty_admin agent list --blocked --json >incident.txt
grep -Fq 'Masked secret stage/token' incident.txt
grep -Fq 'Revoke pane read access' incident.txt
send consumer 'v=$(atty secret get stage/token) && test "$v" = "$(printf "rotated-\303\274\041")" && echo latest; unset v'
expect consumer latest
atty_admin secret revoke stage/token consumer
send consumer 'if ! atty secret get stage/token >/dev/null; then echo revoked; fi'
expect consumer revoked
atty_admin secret grant stage/token consumer pane
atty_admin secret audit >audit
grep -q 'consumer .* get stage/token denied' audit
atty_admin restart-server
private_command read-pane private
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
if grep -aFrq -e 'sample-42-value' -e 'rotated-ü!' -e 'replacement-value' \
    -e 'in-memory-data' -e 'fixture-master' -e 'password-only-data' -e 'changed-data' \
    state password.audit atty/*.log ./*.txt audit pending inventory atty/vault.log "$ATTY_KEEPASS_DB"; then
    echo 'Found a fixture secret in the UI, logs, inventory or saved data.' >&2; exit 1
fi
echo 'PASS ad hoc sharing, password lock/unlock, KeePass, pane identity, approval, revocation, rotation, restart, reload and non-disclosure'
