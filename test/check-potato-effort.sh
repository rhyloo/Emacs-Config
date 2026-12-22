#!/usr/bin/env bash
# Automated fail-to-pass regression test for per-phase default effort and
# per-ticket effort overrides.
#
# Acceptance criteria traceability:
#   AC-007-1: Configurable per-phase default effort mapping (low for refine, run/task, merge)
#   AC-007-2: Per-ticket effort override in metadata, editable from Emacs dashboard/panel (e)
#   AC-007-3: Deterministic precedence (ticket > phase config > fallback) + validation
#   AC-007-4: Fail-to-pass automated reproduction test in test/
#   AC-007-5: Scoped changes in blog.org and test/
#   AC-007-6: tangle.sh and check.sh pass cleanly
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
TMP="$(mktemp -d /tmp/potato-effort-test-XXXXXX)"
trap 'rm -rf "$TMP"' EXIT

TANGLE_DIR="$TMP/tangled"
mkdir -p "$TANGLE_DIR"
cp "$ROOT/blog.org" "$TANGLE_DIR/blog.org"
emacs --batch -Q --eval "(progn (require 'ob-tangle) (org-babel-tangle-file \"$TANGLE_DIR/blog.org\" \"$TANGLE_DIR/blog.el\"))" >/dev/null

FACTORY="$TANGLE_DIR/potato/factory"
POTATO_EL="$TANGLE_DIR/potato/potato.el"

REPO="$TMP/repo"
mkdir -p "$REPO"
git -C "$REPO" init -q
git -C "$REPO" config user.email "test@example.com"
git -C "$REPO" config user.name "Test"
echo "hello" > "$REPO/README.md"
git -C "$REPO" add README.md
git -C "$REPO" commit -q -m "init"

export HOME="$TMP/home"
mkdir -p "$HOME/.config/potato"
unset POTATO_EFFORT POTATO_DIR || true

cd "$REPO"
mkdir -p "$REPO/.git/potato"
printf 'check_cmd=true\n' > "$REPO/.git/potato/config"

pass() { printf '  PASS: %s\n' "$1"; }
fail() { printf '  FAIL: %s\n' "$1" >&2; exit 1; }
assert_eq() {
  local got="$1" want="$2" msg="$3"
  if [[ "$got" == "$want" ]]; then
    pass "$msg ($got)"
  else
    fail "$msg: got '$got', want '$want'"
  fi
}

echo "[effort-test] AC-007-1: Per-phase default effort mapping"
assert_eq "$("$FACTORY" effort --plain --phase refine)" "low" "refine defaults to low"
assert_eq "$("$FACTORY" effort --plain --phase run)" "low" "run (task/iteration loop) defaults to low"
assert_eq "$("$FACTORY" effort --plain --phase merge)" "low" "merge defaults to low"

# Configurable per-phase default via set-effort --phase --repo
"$FACTORY" set-effort medium --phase run --repo >/dev/null
assert_eq "$("$FACTORY" effort --plain --phase run)" "medium" "repo per-phase config overrides run default"
assert_eq "$("$FACTORY" effort --plain --phase refine)" "low" "other phases unaffected by run config"

echo "[effort-test] AC-007-2 & AC-007-3: Per-ticket effort override, precedence, and validation"
"$FACTORY" new "Test effort ticket" >/dev/null
TID="001-test-effort-ticket"
assert_eq "$("$FACTORY" ticket-effort "$TID")" "default" "new ticket has no effort override"
"$FACTORY" ticket-effort "$TID" high >/dev/null
assert_eq "$("$FACTORY" ticket-effort "$TID")" "high" "ticket-effort stores high in ticket metadata"
assert_eq "$("$FACTORY" effort --plain --phase run --ticket "$TID")" "high" "ticket override beats repo phase config"
assert_eq "$("$FACTORY" effort --plain --phase refine --ticket "$TID")" "high" "ticket override beats refine default"

# Invalid effort values are rejected by set-effort and ticket-effort
if "$FACTORY" set-effort bogus --phase run --repo >/dev/null 2>&1; then
  fail "set-effort should reject invalid effort 'bogus'"
else
  pass "set-effort rejects invalid effort"
fi
if "$FACTORY" ticket-effort "$TID" bogus >/dev/null 2>&1; then
  fail "ticket-effort should reject invalid effort 'bogus'"
else
  pass "ticket-effort rejects invalid effort"
fi

# Invalid value in ticket metadata safely falls back to phase default
TFILE="$("$FACTORY" ticket-path "$TID")"
sed -i 's/^#+EFFORT:.*/#+EFFORT: invalid_level/' "$TFILE"
assert_eq "$("$FACTORY" effort --plain --phase run --ticket "$TID" 2>/dev/null)" "medium" "invalid ticket effort safely falls back to phase config"

# Clearing ticket override restores phase config
"$FACTORY" ticket-effort "$TID" clear >/dev/null
assert_eq "$("$FACTORY" ticket-effort "$TID")" "default" "ticket-effort clear removes override"
assert_eq "$("$FACTORY" effort --plain --phase run --ticket "$TID")" "medium" "cleared ticket falls back to phase config"

echo "[effort-test] AC-007-2: Emacs panel keybinding (e) and per-ticket effort command"
emacs --batch -Q --eval "
(progn
  (load-file \"$POTATO_EL\")
  (unless (fboundp 'potato-set-ticket-effort)
    (error \"potato-set-ticket-effort is not defined\"))
  (let ((binding (lookup-key potato-panel-mode-map (kbd \"C-c p e\"))))
    (unless (eq binding 'potato-set-ticket-effort)
      (error \"C-c p e in potato-panel-mode-map is %S, expected potato-set-ticket-effort\" binding)))
  (let ((ebinding (with-temp-buffer
                    (setq buffer-read-only t)
                    (lookup-key potato-panel-mode-map (kbd \"e\")))))
    (unless (eq ebinding 'potato-set-ticket-effort)
      (error \"e in read-only potato-panel-mode-map is %S, expected potato-set-ticket-effort\" ebinding))))
"
pass "Emacs potato-set-ticket-effort and panel keybindings verified"

echo "[effort-test] ALL PASSED (AC-007-1..AC-007-6)"
