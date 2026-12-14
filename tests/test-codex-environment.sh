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

# A config that sets the table in a form the helper does not edit (inline,
# dotted, or with quoted keys) is refused too: adding the table beside it
# would define it twice.
unsupported() {  # <description> <config text>
  printf '%s\n' "$2" > "$TMP/config.toml"
  cp "$TMP/config.toml" "$TMP/want.toml"
  refused() { ! "$BIN/codex-environment" "$TMP/config.toml" "$TMP/env" 2>/dev/null; }
  check "$1 is refused" refused
  check "and the config is untouched" same "$TMP/want.toml" "$TMP/config.toml"
}
unsupported "an inline set table" '[shell_environment_policy]
inherit = "core"
set = { CI = "1" }'
unsupported "a dotted set key" '[shell_environment_policy]
set.NAME = "old"'
unsupported "a top-level dotted key" 'shell_environment_policy.set.NAME = "old"'
unsupported "a top-level inline table" 'shell_environment_policy = { set = { NAME = "old" } }'
unsupported "a quoted key in the table" '[shell_environment_policy.set]
"NAME" = "old"'
unsupported "a quoted parent with an inline set table" '["shell_environment_policy"]
set = { NAME = "old" }'
unsupported "a spaced top-level dotted key" 'shell_environment_policy . set . NAME = "old"'

# The header of the table may be quoted or spaced; it is the same table.
for header in '["shell_environment_policy".set]' '[shell_environment_policy."set"]' \
    '[ shell_environment_policy . set ]'; do
  printf '%s\nNAME = "old"\n' "$header" > "$TMP/config.toml"
  printf '%s\nNAME = "some bot"\nEMAIL = "bot@example.org"\n' "$header" > "$TMP/want.toml"
  "$BIN/codex-environment" "$TMP/config.toml" "$TMP/env"
  check "the table under $header is edited in place" same "$TMP/want.toml" "$TMP/config.toml"
done

# A parent table without a set key is fine.
printf '[shell_environment_policy]\ninherit = "core"\n' > "$TMP/config.toml"
printf '[shell_environment_policy]\ninherit = "core"\n\n[shell_environment_policy.set]\nNAME = "some bot"\nEMAIL = "bot@example.org"\n' > "$TMP/want.toml"
"$BIN/codex-environment" "$TMP/config.toml" "$TMP/env"
check "a parent table without set gets the table added" same "$TMP/want.toml" "$TMP/config.toml"

exit $FAILED
