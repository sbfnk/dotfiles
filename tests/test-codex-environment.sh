#!/bin/bash
# codex-environment writes the given variables into the Codex config's
# [shell_environment_policy.set] table and leaves the rest of the file alone.
set -u
BIN="$(cd "$(dirname "$0")/../bin" && pwd)"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT
FAILED=0

check() {  # <description> <command...>
  local what="$1"; shift
  if "$@"; then echo "ok   $what"; else echo "FAIL $what"; FAILED=1; fi
}
same() { diff -u "$1" "$2"; }

printf '# who commits\nNAME=some bot\n\nEMAIL=bot@example.org\n' > "$TMP/env"

# A config with the table already there, holding a stale value and a key of
# Codex's own, between two other tables.
cat > "$TMP/config.toml" <<'TOML'
model = "m"

[features]
hooks = true

[shell_environment_policy.set]
OTHER = "kept"
NAME = "stale"

[desktop]
NAME = "not ours"
TOML
cat > "$TMP/want.toml" <<'TOML'
model = "m"

[features]
hooks = true

[shell_environment_policy.set]
NAME = "some bot"
EMAIL = "bot@example.org"
OTHER = "kept"

[desktop]
NAME = "not ours"
TOML
"$BIN/codex-environment" "$TMP/config.toml" "$TMP/env"
check "values replace stale ones inside the table only" same "$TMP/want.toml" "$TMP/config.toml"
"$BIN/codex-environment" "$TMP/config.toml" "$TMP/env"
check "a second run changes nothing" same "$TMP/want.toml" "$TMP/config.toml"

# A config without the table.
printf 'model = "m"\n' > "$TMP/config.toml"
printf 'model = "m"\n\n[shell_environment_policy.set]\nNAME = "some bot"\nEMAIL = "bot@example.org"\n' > "$TMP/want.toml"
"$BIN/codex-environment" "$TMP/config.toml" "$TMP/env"
check "the table is added when missing" same "$TMP/want.toml" "$TMP/config.toml"

# No config at all.
printf '[shell_environment_policy.set]\nNAME = "some bot"\nEMAIL = "bot@example.org"\n' > "$TMP/want.toml"
"$BIN/codex-environment" "$TMP/new/config.toml" "$TMP/env"
check "the config is created when missing" same "$TMP/want.toml" "$TMP/new/config.toml"

# Quotes and backslashes survive as TOML strings.
printf 'Q=a "b" c\\d\n' > "$TMP/quoted"
printf '[shell_environment_policy.set]\nQ = "a \\"b\\" c\\\\d"\n' > "$TMP/want.toml"
rm -f "$TMP/config.toml"
"$BIN/codex-environment" "$TMP/config.toml" "$TMP/quoted"
check "quotes and backslashes are escaped" same "$TMP/want.toml" "$TMP/config.toml"

# A malformed line stops the run and leaves the config as it was.
printf 'model = "m"\n' > "$TMP/config.toml"
cp "$TMP/config.toml" "$TMP/want.toml"
printf 'no equals sign\n' > "$TMP/broken"
refused() { ! "$BIN/codex-environment" "$TMP/config.toml" "$TMP/broken" 2>/dev/null; }
check "a line that is not KEY=VALUE is refused" refused
check "and the config is untouched" same "$TMP/want.toml" "$TMP/config.toml"

exit $FAILED
