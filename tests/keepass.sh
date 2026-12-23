#!/bin/sh
# Private server and throwaway, key-file-only database. No personal vault needed.
set -eu
umask 077
exe=$1
lab=$(mktemp -d /tmp/atty-kp.XXXXXXXX)
cd "$lab"
export HOME="$lab" XDG_RUNTIME_DIR="$lab" XDG_CONFIG_HOME="$lab/config" XDG_STATE_HOME="$lab/state"
export SHELL=/bin/sh TERM=xterm-256color LANG=C.UTF-8
export ATTY_KEEPASS_DB="$lab/work space.kdbx" ATTY_KEEPASS_KEY_FILE="$lab/work.key"
export ATTY_TEST_EXE="$exe"
unset ATTY_SOCKET ATTY_PANE ATTY_PANE_ID
trap '"$exe" -L vault stop-server >/dev/null 2>&1 || true; rm -rf -- "$lab"' EXIT
mkdir -p config/atty
echo '(configure :check-for-updates nil)' > config/atty/init.lisp
keepassxc-cli db-create -q --set-key-file "$ATTY_KEEPASS_KEY_FILE" "$ATTY_KEEPASS_DB"

reject() {
    if "$@" >out 2>err; then echo "Unexpected success" >&2; exit 1; fi
    test ! -e unexpected
}
reject "$exe" secret run missing -- touch unexpected
reject "$exe" secret run -q -- touch unexpected
reject "$exe" -L other secret run example -- touch unexpected
test ! -e "$lab/atty/vault"
atty() { "$exe" -L vault "$@"; }
ready() {
    count=0
    until test -f "$1"; do
        count=$((count+1))
        if test "$count" -gt 150; then echo "Timed out waiting for $1" >&2; exit 1; fi
        sleep 0.1
    done
}
atty agent spawn project --name producer -- /bin/sh
atty agent spawn project --name consumer -- /bin/sh
# The full marker never appears in either command line.
atty send-keys producer 'printf "sample-%s\\n" "42-value" | "$ATTY_TEST_EXE" secret add registry && touch stored' RET
ready stored
atty send-keys consumer '"$ATTY_TEST_EXE" secret run registry -- grep -qx "sample-4[2]-value" && touch received' RET
ready received
atty read-pane producer >producer.txt
atty read-pane consumer >consumer.txt
atty save
atty stop-server
if grep -rFq 'sample-42-value' state producer.txt consumer.txt "$ATTY_KEEPASS_DB"; then
    echo 'Found the test secret in saved or displayed data.' >&2; exit 1
fi
printf '%s\n' 'next-ü-value$!' | "$exe" secret edit registry
"$exe" secret run registry -- grep -Fxq 'next-ü-value$!'
"$exe" secret run registry -- sh -c 'test "$1" = --fresh' sh --fresh
reject "$exe" secret edit registry </dev/null
printf 'invalid\nsecond\n' | reject "$exe" secret edit registry
"$exe" secret run registry -- grep -Fxq 'next-ü-value$!'
result=0
"$exe" secret run registry -- sh -c 'read -r value; exit 23' || result=$?
test "$result" = 23
ATTY_KEEPASS_KEY_FILE="$lab/wrong.key" reject "$exe" secret run registry -- touch unexpected
unset ATTY_KEEPASS_KEY_FILE
reject "$exe" secret run registry -- touch unexpected </dev/null
echo 'PASS KeePass storage, sharing between live panes, saved state, rotation and failed lookups'
