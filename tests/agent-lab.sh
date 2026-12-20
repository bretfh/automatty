#!/bin/sh
# The CLIs see only the container and read-only programs. No host credentials.
set -eu
atty=$(realpath "$1")
packages=$(realpath "$2")
cursor=$(realpath "$3")
export PROBE_NODE=$(realpath "$(command -v node)")
export PROBE_QWEN=$(realpath "$(command -v qwen)")
export PROBE_PY=$(realpath "$(command -v python3)")
cxx=${CXX_LIB:-$(guix build gcc:lib --no-grafts)/lib}
here=$(realpath "$(dirname "$0")")
# Do not share the checkout or the caller's current directory with the CLIs.
guix shell --no-grafts --container --no-cwd --emulate-fhs --preserve='^PROBE_(NODE|QWEN|PY)$' \
    --expose=/gnu/store --expose="$cxx"=/cxx --expose="$atty"=/atty \
    --expose="$here/loopback.py"=/loopback.py --expose="$cursor"=/cursor-agent \
    --expose="$packages/google-gemini-cli-0.74.1"=/google-gemini-cli-0.74.1/gemini-cli \
    --expose="$packages/opencode-linux-x64-1.19.6"=/opencode-linux-x64-1.19.6 \
    bash coreutils -- "$PROBE_PY" -B /loopback.py cursor qwen opencode gemini
