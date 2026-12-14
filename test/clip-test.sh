#!/usr/bin/env bash
# clip-test.sh — scripts/clip's tmux paste, its SSH forward (clip serve), and
# usage, against an isolated tmux server and a stub clipboard.
#
# Run: bash test/clip-test.sh   (needs tmux and perl)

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
server_pid=
trap 'tmux -S "$sock" kill-server 2>/dev/null; [ -n "$server_pid" ] && kill "$server_pid" 2>/dev/null; rm -rf "$tmpdir"' EXIT

# Nothing on the machine running the tests may answer as a clip forward.
export CLIP_FORWARD_PORT=1 HOME=$tmpdir/home
# Token and log paths follow HOME only (CI runners set XDG_CONFIG_HOME).
unset XDG_CONFIG_HOME XDG_STATE_HOME CLIP_TOKEN_FILE CLIP_SERVE_PORT
mkdir -p "$HOME"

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

echo "clip over an SSH forward (clip serve):"

free_port() { perl -MIO::Socket::INET -e 'print IO::Socket::INET->new(Listen => 1, LocalAddr => "127.0.0.1", LocalPort => 0)->sockport'; }
port=$(free_port)

# The machine you sit at: a stub clipboard in a file, served on $port.
here=$tmpdir/here
mkdir -p "$here/bin"
cat > "$here/bin/xclip" <<STUB
#!/bin/sh
case "\$*" in *-o*) cat "$here/store" ;; *) cat > "$here/store" ;; esac
STUB
chmod +x "$here/bin/xclip"
: > "$here/store"
HOME=$here CLIP_BACKEND=xclip PATH="$here/bin:$PATH" CLIP_SERVE_PORT=$port \
  "$clip" serve 2> "$here/serve.log" &
server_pid=$!
for _ in 1 2 3 4 5 6 7 8 9 10; do
  perl -MIO::Socket::IP -e 'exit !IO::Socket::IP->new(PeerHost => "127.0.0.1", PeerPort => $ARGV[0])' "$port" 2>/dev/null && break; sleep 0.2
done

# The remote host: no clipboard of its own, the server's token, and the forward
# (here the forward port is the server's port itself; ssh would sit between).
mkdir -p "$HOME/.config/clip"
HOME=$here "$clip" token > "$HOME/.config/clip/token"
# Over SSH (outside tmux): the forward is the clipboard of the machine you sit at.
ssh_conn="203.0.113.7 50000 198.51.100.1 22"
remote() { TMUX= SSH_CONNECTION=$ssh_conn CLIP_BACKEND=remote CLIP_FORWARD_PORT=$port "$clip" "$@"; }

text=$(printf 'na\303\257ve \342\200\224 \344\270\255\346\226\207\nline2\n\nx'; echo .)
text=${text%.}
printf '%s' "$text" | remote copy; rc=$?
if [ "$rc" -eq 0 ] && [ "$(cat "$here/store"; echo .)" = "$text." ]; then ok "remote copy lands on the served clipboard, byte for byte"
else fail "remote copy lands on the served clipboard, byte for byte" "rc=$rc"; fi

printf 'from-here\n\n' > "$here/store"
out=$(remote paste; echo .)
if [ "$out" = "$(printf 'from-here\n\n.')" ]; then ok "remote paste reads the served clipboard, trailing newlines kept"
else fail "remote paste reads the served clipboard, trailing newlines kept" "got=$out"; fi

reset
TMUX= SSH_CONNECTION=$ssh_conn CLIP_BACKEND=remote CLIP_FORWARD_PORT=$port "$clip" paste-tmux "$sock" "$pane"; rc=$?
sleep 0.2
if [ "$rc" -eq 0 ] && screen | grep -q from-here; then ok "tmux C-v on the remote host pastes the served clipboard"
else fail "tmux C-v on the remote host pastes the served clipboard" "rc=$rc screen=$(screen)"; fi

out=$(remote backend)
[ "$out" = forward ] && ok "clip backend reports a working forward" || fail "clip backend reports a working forward" "$out"

# A wrong token is refused, and the remote host falls back to its own clipboard.
cp "$HOME/.config/clip/token" "$tmpdir/token.good"
echo wrong > "$HOME/.config/clip/token"
printf 'before\n' > "$here/store"
printf 'intruder' | remote copy 2>/dev/null
out=$(remote paste 2>/dev/null); rc=$?
if [ "$(cat "$here/store")" = before ] && [ "$out" != before ]; then ok "a wrong token can neither copy nor paste"
else fail "a wrong token can neither copy nor paste" "store=$(cat "$here/store") out=$out"; fi
grep -q "bad token" "$here/serve.log" && ok "the refusal is logged" || fail "the refusal is logged"
out=$(remote backend)
[ "$out" = remote ] && ok "clip backend with a wrong token reports the local backend" || fail "clip backend with a wrong token reports the local backend" "$out"
cp "$tmpdir/token.good" "$HOME/.config/clip/token"

# At the host's own keyboard (no SSH), a forward another session left open is
# not the clipboard you use: copy stays on the host's own clipboard.
printf 'before\n' > "$here/store"
printf 'at-keyboard' | TMUX= SSH_CONNECTION= SSH_TTY= CLIP_BACKEND=remote CLIP_FORWARD_PORT=$port "$clip" copy 2>/dev/null
out=$(TMUX= SSH_CONNECTION= SSH_TTY= CLIP_BACKEND=remote CLIP_FORWARD_PORT=$port "$clip" backend)
if [ "$(cat "$here/store")" = before ] && [ "$out" = remote ]; then ok "without SSH, a live forward is ignored"
else fail "without SSH, a live forward is ignored" "store=$(cat "$here/store") backend=$out"; fi

# Inside tmux the session's SSH_CONNECTION (the client that attached last) decides,
# whatever the calling process inherited.
tmux -S "$sock" set-environment SSH_CONNECTION "$ssh_conn"
out=$(TMUX=$sock,0,0 SSH_CONNECTION= SSH_TTY= CLIP_BACKEND=remote CLIP_FORWARD_PORT=$port "$clip" backend)
[ "$out" = forward ] && ok "tmux attached over SSH uses the forward" || fail "tmux attached over SSH uses the forward" "$out"
tmux -S "$sock" set-environment -r SSH_CONNECTION
out=$(TMUX=$sock,0,0 SSH_CONNECTION=$ssh_conn CLIP_BACKEND=remote CLIP_FORWARD_PORT=$port "$clip" backend)
[ "$out" = remote ] && ok "tmux attached at the keyboard ignores the forward" || fail "tmux attached at the keyboard ignores the forward" "$out"

# No forward: the remote host uses its own clipboard (here, the tmux buffer).
printf 'tmux-only' | TMUX=$sock,0,0 CLIP_BACKEND=remote CLIP_FORWARD_PORT=1 "$clip" copy; rc=$?
if [ "$rc" -eq 0 ] && [ "$(tmux -S "$sock" save-buffer -)" = tmux-only ] && [ "$(cat "$here/store")" = before ]; then
  ok "no forward: copy falls back to the host's own clipboard"
else fail "no forward: copy falls back to the host's own clipboard" "rc=$rc"; fi

# Only a host with a clipboard of its own serves one.
out=$(CLIP_BACKEND=remote CLIP_SERVE_PORT=$(free_port) "$clip" serve 2>&1); rc=$?
if [ "$rc" -eq 2 ] && [[ $out == *"no clipboard"* ]]; then ok "a host without a clipboard refuses to serve"
else fail "a host without a clipboard refuses to serve" "rc=$rc out=$out"; fi

# --background is a no-op while a server is up.
HOME=$here CLIP_BACKEND=xclip PATH="$here/bin:$PATH" CLIP_SERVE_PORT=$port "$clip" serve --background; rc=$?
sleep 0.3
if [ "$rc" -eq 0 ] && [ "$(grep -c listening "$here/serve.log")" -eq 1 ] \
   && ! grep -q "cannot listen" "$here/.local/state/clip/serve.log" 2>/dev/null; then
  ok "serve --background leaves a running server alone"
else fail "serve --background leaves a running server alone" "rc=$rc"; fi

# The remote host never makes a token of its own.
out=$(HOME=$tmpdir/fresh CLIP_BACKEND=remote "$clip" token 2>&1); rc=$?
if [ "$rc" -eq 2 ] && [ ! -e "$tmpdir/fresh/.config/clip/token" ]; then ok "clip token on a remote host does not invent one"
else fail "clip token on a remote host does not invent one" "rc=$rc out=$out"; fi

[ "$fails" -eq 0 ] && echo "all passed" || { echo "$fails failed"; exit 1; }
