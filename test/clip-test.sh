#!/usr/bin/env bash
# clip-test.sh — scripts/clip's tmux paste and usage, against an isolated tmux server.
#
# Run: bash test/clip-test.sh   (needs tmux)

set -u
here=$(cd "$(dirname "$0")/.." && pwd)
clip=$here/scripts/clip
fails=0

ok()   { echo "  ok    $1"; }
fail() { echo "  FAIL  $1${2:+: $2}"; fails=$((fails + 1)); }

if ! command -v tmux >/dev/null; then
  echo "clip-test: tmux not installed" >&2
  exit 1
fi

tmpdir=$(mktemp -d)
sock=$tmpdir/tmux.sock
trap 'tmux -S "$sock" kill-server 2>/dev/null; rm -rf "$tmpdir"' EXIT

# A pane running cat, so pasted text echoes back and can be read off the screen.
tmux -S "$sock" -f /dev/null new-session -d -x 80 -y 10 cat
pane=$(tmux -S "$sock" display-message -p '#{pane_id}')

screen() { tmux -S "$sock" capture-pane -p -t "$pane" | sed '/^$/d'; }
buffers() { tmux -S "$sock" list-buffers -F '#{buffer_name}' 2>/dev/null; }
reset() { tmux -S "$sock" respawn-pane -k -t "$pane" cat; tmux -S "$sock" clear-history -t "$pane"
          for b in $(buffers); do tmux -S "$sock" delete-buffer -b "$b"; done; sleep 0.1; }

# A clipboard tool that always fails, standing in for a failed read on any host.
mkdir "$tmpdir/bin"
printf '#!/bin/sh\nexit 1\n' > "$tmpdir/bin/xclip"
chmod +x "$tmpdir/bin/xclip"

echo "clip paste-tmux:"

# Usage errors exit 64 with a message, instead of failing silently.
out=$("$clip" paste-tmux "$sock" 2>&1); rc=$?
if [ "$rc" -eq 64 ] && [[ $out == usage:* ]]; then ok "wrong argument count prints usage"
else fail "wrong argument count prints usage" "rc=$rc out=$out"; fi

out=$("$clip" bogus 2>&1); rc=$?
if [ "$rc" -eq 64 ] && [[ $out == usage:* ]]; then ok "unknown command prints usage"
else fail "unknown command prints usage" "rc=$rc out=$out"; fi

# Remote host: the clipboard is the tmux buffer; it is pasted, and no buffer of ours is left.
reset
tmux -S "$sock" set-buffer "hello-remote"   # as `clip copy` leaves it: an automatic buffer
CLIP_BACKEND=remote "$clip" paste-tmux "$sock" "$pane"; rc=$?
sleep 0.2
if [ "$rc" -eq 0 ] && screen | grep -q hello-remote; then ok "remote paste reaches the pane"
else fail "remote paste reaches the pane" "rc=$rc screen=$(screen)"; fi
if ! buffers | grep -q '^clip-paste'; then ok "no paste buffer left behind"
else fail "no paste buffer left behind" "$(buffers)"; fi

# A failed clipboard read pastes nothing, even with a stale paste buffer around.
reset
tmux -S "$sock" set-buffer -b clip-paste "STALE"
CLIP_BACKEND=xclip PATH="$tmpdir/bin:$PATH" "$clip" paste-tmux "$sock" "$pane" 2>/dev/null; rc=$?
sleep 0.2
if [ "$rc" -eq 2 ] && ! screen | grep -q STALE; then ok "failed read pastes nothing"
else fail "failed read pastes nothing" "rc=$rc screen=$(screen)"; fi

# Remote host with no tmux buffer: nothing to paste, exit 2.
reset
CLIP_BACKEND=remote "$clip" paste-tmux "$sock" "$pane"; rc=$?
if [ "$rc" -eq 2 ]; then ok "empty remote clipboard exits 2"
else fail "empty remote clipboard exits 2" "rc=$rc"; fi

[ "$fails" -eq 0 ] && echo "all passed" || { echo "$fails failed"; exit 1; }
