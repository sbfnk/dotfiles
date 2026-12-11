#!/bin/bash
# The queue lock must not outlive the run that took it: a flush told to stop
# exits and releases it, and a lock left by a killed run is cleared.
# Runs against a throwaway queue with a stand-in for msmtp.
set -u
BIN="$(cd "$(dirname "$0")/../bin" && pwd)"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

export MSMTPQ_Q="$TMP/queue" XDG_CACHE_HOME="$TMP/cache" MSMTPQ_LOG="$TMP/log"
export MSMTP="$TMP/send" EMAIL_CONN_TEST=x
LOCK="$MSMTPQ_Q/.lock"
FAILED=0

check() {  # <description> <command...>
  local what="$1"; shift
  if "$@"; then echo "ok   $what"; else echo "FAIL $what"; FAILED=1; fi
}
gone() { ! kill -0 "$1" 2>/dev/null; }
queue_mail() {
  mkdir -p "$MSMTPQ_Q"
  local id
  for id in one two; do
    echo "-- someone@example.org" > "$MSMTPQ_Q/$id.msmtp"
    echo "Subject: test" > "$MSMTPQ_Q/$id.mail"
  done
}
stand_in() {  # <seconds the send takes>
  # msmtpq probes the binary with --version before it touches the queue.
  printf '#!/bin/sh\n[ "$1" = --version ] && exit 0\ncat >/dev/null\nsleep %s\ntouch "%s/sent"\n' \
    "$1" "$TMP" > "$MSMTP"
  chmod +x "$MSMTP"
  rm -f "$TMP/sent"
}

# Waiting for a lock another run holds, then told to stop.
queue_mail; stand_in 0; mkdir "$LOCK"
"$BIN/msmtp-queue" -r >/dev/null 2>&1 & PID=$!
sleep 2; kill -TERM "$PID"; sleep 3
check "a waiting flush exits on TERM" gone "$PID"
check "and leaves the other run's lock" test -d "$LOCK"
kill -KILL "$PID" 2>/dev/null; rmdir "$LOCK"

# Holding the lock mid-send, then told to stop.
queue_mail; stand_in 2
"$BIN/msmtp-queue" -r >/dev/null 2>&1 & PID=$!
sleep 1; kill -TERM "$PID"; sleep 5
check "a sending flush exits on TERM" gone "$PID"
check "after the mail in hand is sent and purged" test ! -e "$MSMTPQ_Q/one.mail"
check "and before the rest of the queue" test -e "$MSMTPQ_Q/two.mail"
check "and releases its lock" test ! -d "$LOCK"
kill -KILL "$PID" 2>/dev/null; rmdir "$LOCK" 2>/dev/null

# A lock left by a run that was killed outright.
queue_mail; stand_in 0; mkdir "$LOCK"; touch -t 202001010000 "$LOCK"
"$BIN/msmtp-queue" -r >/dev/null 2>&1 & PID=$!
sleep 4
check "a flush clears a stale lock and sends" test -e "$TMP/sent"
kill -KILL "$PID" 2>/dev/null

# An old lock held by a run that is still working through the queue, here a
# stand-in with the path of the patched script on its command line.
queue_mail; stand_in 0; mkdir "$LOCK"; touch -t 202001010000 "$LOCK"
bash -c 'sleep 8; :' "$XDG_CACHE_HOME/msmtpq/msmtpq-patched" & HOLDER=$!
"$BIN/msmtp-queue" -r >/dev/null 2>&1 & PID=$!
sleep 4
check "a flush leaves an old lock whose holder is alive" test -d "$LOCK"
check "and does not send" test ! -e "$TMP/sent"
kill -KILL "$PID" "$HOLDER" 2>/dev/null

exit "$FAILED"
