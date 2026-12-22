#!/usr/bin/env bash
# Automated offline verification tests for ticket 011:
# - AC-011-1: factory new, factory fix, spec-to-tickets.py use * Task & * User Criteria and omit * Notes
# - AC-011-2: factory refine populates * Task understood, * Next steps, * LLM criteria idempotently
# - AC-011-3: agent-text.py preserves single criterion line with inline '- [ ]' in backticks/quotes
# - AC-011-4: legacy tickets (* My criteria, * Acceptance criteria, * Notes) & checklist-only output work; refine-regression.sh passes
# - AC-011-5: compute_criteria_hash, has_refined_criteria, status-tsv.py, build_run_prompt support * LLM criteria & * Next steps injection
# - AC-011-6: offline test covers 3-section refine, inline backtick parsing, legacy fallback, * Next steps injection
# - AC-011-7: tangle.sh updates potato/factory, agent-text.py, status-tsv.py, spec-to-tickets.py cleanly
#
# Usage: test/check-potato-refine-sections.sh
set -euo pipefail

config_dir="$(cd "$(dirname "$0")/.." && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT

fail() { echo "FAIL: $*" >&2; exit 1; }

# ----------------------------------------------------------------------------
# AC-011-7: Tangle blog.org and validate generated files
# ----------------------------------------------------------------------------
cp "$config_dir/blog.org" "$work/blog.org"
emacs --batch -Q --eval "(progn (require 'ob-tangle) (org-babel-tangle-file \"$work/blog.org\" \"$work/blog.el\"))" >/dev/null 2>&1

F="$work/potato/factory"
AGENT_TEXT="$work/potato/bin/agent-text.py"
STATUS_TSV="$work/potato/bin/status-tsv.py"
SPEC_TO_TICKETS="$work/potato/bin/spec-to-tickets.py"

for f in "$F" "$AGENT_TEXT" "$STATUS_TSV" "$SPEC_TO_TICKETS" "$work/potato/tests/refine-regression.sh"; do
  [[ -f "$f" ]] || fail "AC-011-7 missing tangled file: $f"
done

bash -n "$F" || fail "AC-011-7 bash -n potato/factory failed"
python3 -m py_compile "$AGENT_TEXT" "$STATUS_TSV" "$SPEC_TO_TICKETS" || fail "AC-011-7 py_compile failed"

# ----------------------------------------------------------------------------
# AC-011-3: agent-text.py inline '- [ ]' inside backticks/quotes
# ----------------------------------------------------------------------------
inline_out="$(python3 "$AGENT_TEXT" plain --checklist <<'EOF'
- [ ] [AC-1] Parser preserves inline `- [ ]` inside backticks
- [ ] [AC-2] Error message says "no '- [ ]' checklist items"
- [ ] [AC-3] Agent's output with '- [ ]' in single quotes stays intact
Preamble - [ ] [AC-4] First glued item - [ ] [AC-5] Second glued item
EOF
)"
inline_count="$(printf '%s\n' "$inline_out" | wc -l)"
[[ "$inline_count" -eq 5 ]] || fail "AC-011-3 expected 5 checklist lines, got $inline_count:\n$inline_out"
printf '%s\n' "$inline_out" | grep -Fq 'Parser preserves inline `- [ ]` inside backticks' || fail "AC-011-3 backtick line mangled"
printf '%s\n' "$inline_out" | grep -Fq 'Error message says "no '\''- [ ]'\'' checklist items"' || fail "AC-011-3 double-quote line mangled"
printf '%s\n' "$inline_out" | grep -Fq "Agent's output with '- [ ]' in single quotes stays intact" || fail "AC-011-3 single-quote/apostrophe line mangled"

# ----------------------------------------------------------------------------
# Set up isolated git repo and mock agents for AC-011-1, AC-011-2, AC-011-4, AC-011-5, AC-011-6
# ----------------------------------------------------------------------------
export XDG_CONFIG_HOME="$work/cfg"
unset POTATO_AGENT FACTORY_DEFAULT_AGENT || true
mkdir -p "$XDG_CONFIG_HOME/potato"

cat > "$work/mock-3sec.sh" <<'EOF'
#!/usr/bin/env bash
cat <<'OUT'
* Task understood
- Extend refine output to include understanding, next steps, and criteria.
- Touch blog.org and verify tangled scripts.
- Out of scope: UI redesign.

* Next steps
1. Update ticket templates in blog.org.
2. Update refine prompt and agent-text.py parser.
3. Add offline tests and run verification gate.

* LLM criteria
- [ ] [AC-001-1] Templates include `* Task` and `* User Criteria`
- [ ] [AC-001-2] Inline `- [ ]` inside backticks does not split
- [ ] [AC-001-3] Verification gate exits 0 [added]
OUT
EOF

cat > "$work/mock-3sec-v2.sh" <<'EOF'
#!/usr/bin/env bash
cat <<'OUT'
* Task understood
- Second pass understanding bullet one.
- Second pass understanding bullet two.

* Next steps
1. Step one v2.
2. Step two v2.
3. Step three v2.

* LLM criteria
- [ ] [AC-001-1] Updated criterion one
- [ ] [AC-001-2] Updated criterion two
- [ ] [AC-001-3] Updated criterion three [added]
OUT
EOF

cat > "$work/mock-legacy.sh" <<'EOF'
#!/usr/bin/env bash
cat <<'OUT'
- [ ] [AC-002-1] Legacy checklist item one
- [ ] [AC-002-2] Legacy checklist item two
OUT
EOF

chmod +x "$work/mock-3sec.sh" "$work/mock-3sec-v2.sh" "$work/mock-legacy.sh"

cat > "$XDG_CONFIG_HOME/potato/agents.conf" <<EOF
three_sec    | "$work/mock-3sec.sh"
three_sec_v2 | "$work/mock-3sec-v2.sh"
legacy_only  | "$work/mock-legacy.sh"
EOF

cat > "$XDG_CONFIG_HOME/potato/profiles.conf" <<'EOF'
three_sec    | generic | - | - | plain | -
three_sec_v2 | generic | - | - | plain | -
legacy_only  | generic | - | - | plain | -
EOF

repo="$work/repo"
git init -q -b master "$repo"
cd "$repo"
git config user.name "Test"
git config user.email "test@example.com"
printf 'print("hi")\n' > core.py
git add core.py
git commit -q -m "init"

"$F" adopt . >/dev/null 2>&1

# ----------------------------------------------------------------------------
# AC-011-1: factory new, factory fix, spec-to-tickets.py
# ----------------------------------------------------------------------------
"$F" new "Add feature X" >/dev/null
id_feat="$("$F" status --tsv | cut -f1 | head -n1)"
tf_feat="$("$F" ticket-path "$id_feat")"

grep -qx '\* Task' "$tf_feat" || fail "AC-011-1 factory new missing * Task"
grep -qx '\* User Criteria' "$tf_feat" || fail "AC-011-1 factory new missing * User Criteria"
grep -qx '\* Notes' "$tf_feat" && fail "AC-011-1 factory new must omit * Notes"

"$F" fix "Fix crash Y" >/dev/null
id_fix="$("$F" status --tsv | awk '$1 ~ /^002-/{print $1}')"
tf_fix="$("$F" ticket-path "$id_fix")"

grep -qx '\* Task' "$tf_fix" || fail "AC-011-1 factory fix missing * Task"
grep -qx '\* User Criteria' "$tf_fix" || fail "AC-011-1 factory fix missing * User Criteria"
grep -qx '\* Notes' "$tf_fix" && fail "AC-011-1 factory fix must omit * Notes"

mkdir -p "$repo/specs/001-demo"
cat > "$repo/specs/001-demo/tasks.md" <<'EOF'
## Phase 1
- [ ] T001 Implement demo widget
EOF
spec_id="$(python3 "$SPEC_TO_TICKETS" "$repo" "$(git rev-parse --git-common-dir)/potato" "001-demo")"
tf_spec="$("$F" ticket-path "$spec_id")"
grep -qx '\* Task' "$tf_spec" || fail "AC-011-1 spec-to-tickets.py missing * Task"
grep -qx '\* User Criteria' "$tf_spec" || fail "AC-011-1 spec-to-tickets.py missing * User Criteria"
grep -qx '\* Notes' "$tf_spec" && fail "AC-011-1 spec-to-tickets.py must omit * Notes"

# ----------------------------------------------------------------------------
# AC-011-2: factory refine 3-section output and idempotency
# ----------------------------------------------------------------------------
printf '\n- Custom user criterion A\n' >> "$tf_feat"
"$F" refine "$id_feat" --agent three_sec >/dev/null 2>&1 || fail "AC-011-2 first refine failed"

[[ "$(grep -cx '\* Task understood' "$tf_feat")" -eq 1 ]] || fail "AC-011-2 missing * Task understood"
[[ "$(grep -cx '\* Next steps' "$tf_feat")" -eq 1 ]] || fail "AC-011-2 missing * Next steps"
[[ "$(grep -cx '\* LLM criteria' "$tf_feat")" -eq 1 ]] || fail "AC-011-2 missing * LLM criteria"
grep -Fq 'Custom user criterion A' "$tf_feat" || fail "AC-011-2 modified * User Criteria"
grep -Fq 'Inline `- [ ]` inside backticks does not split' "$tf_feat" || fail "AC-011-3/AC-011-2 inline backtick criterion lost in refine"

# Re-run refine to verify idempotency
"$F" refine "$id_feat" --agent three_sec_v2 >/dev/null 2>&1 || fail "AC-011-2 second refine failed"
[[ "$(grep -cx '\* Task understood' "$tf_feat")" -eq 1 ]] || fail "AC-011-2 duplicated * Task understood"
[[ "$(grep -cx '\* Next steps' "$tf_feat")" -eq 1 ]] || fail "AC-011-2 duplicated * Next steps"
[[ "$(grep -cx '\* LLM criteria' "$tf_feat")" -eq 1 ]] || fail "AC-011-2 duplicated * LLM criteria"
grep -Fq 'Second pass understanding bullet one.' "$tf_feat" || fail "AC-011-2 did not replace * Task understood"
grep -Fq 'Step one v2.' "$tf_feat" || fail "AC-011-2 did not replace * Next steps"
grep -Fq 'Updated criterion one' "$tf_feat" || fail "AC-011-2 did not replace * LLM criteria"
grep -Fq 'Custom user criterion A' "$tf_feat" || fail "AC-011-2 modified * User Criteria on re-run"

# ----------------------------------------------------------------------------
# AC-011-5: approval hashing, status-tsv.py, and build_run_prompt * Next steps injection
# ----------------------------------------------------------------------------
st_before="$("$F" status --tsv | awk -v id="$id_feat" '$1==id{print $3}')"
[[ "$st_before" == "no" ]] || fail "AC-011-5 expected approved=no before approve, got '$st_before'"

"$F" approve "$id_feat" >/dev/null 2>&1 || fail "AC-011-5 factory approve failed on * LLM criteria"
st_after="$("$F" status --tsv | awk -v id="$id_feat" '$1==id{print $3}')"
[[ "$st_after" == "yes" ]] || fail "AC-011-5 expected approved=yes after approve, got '$st_after'"

# Edit * Next steps and verify build_run_prompt injects it
sed -i 's/Step one v2\./User-edited step one!/' "$tf_feat"
run_prompt="$work/run-prompt.txt"
sed '/^main "\$@"/d' "$F" > "$work/potato/factory-lib.sh"
bash -c "
  set -euo pipefail
  source \"$work/potato/factory-lib.sh\"
  REPO_ROOT=\"$repo\"
  REPO_CHECK_CMD='true'
  FACTORY_HOME=\"$work/potato\"
  build_run_prompt \"$tf_feat\" 1 /dev/null \"$run_prompt\"
"
grep -Fq '* Next steps' "$run_prompt" || fail "AC-011-5 build_run_prompt did not inject * Next steps heading"
grep -Fq 'User-edited step one!' "$run_prompt" || fail "AC-011-5 build_run_prompt did not inject user-edited * Next steps body"
grep -Fq 'Updated criterion one' "$run_prompt" || fail "AC-011-5 build_run_prompt missing * LLM criteria"

# ----------------------------------------------------------------------------
# AC-011-4: legacy ticket & checklist-only agent output + refine-regression.sh
# ----------------------------------------------------------------------------
legacy_tf="$(git rev-parse --git-common-dir)/potato/tickets/099-legacy-ticket.org"
cat > "$legacy_tf" <<'EOF'
#+TITLE: Legacy ticket
#+TICKET_ID: 099-legacy-ticket
#+KIND: feat
#+CRITERIA_APPROVED: no
#+CRITERIA_HASH:

* Task
Legacy task description.

* My criteria
- Legacy user bullet

* Notes
Keep these notes.
EOF

"$F" refine 099-legacy-ticket --agent legacy_only >/dev/null 2>&1 || fail "AC-011-4 legacy refine failed"
grep -qx '\* Acceptance criteria (proposed)' "$legacy_tf" || fail "AC-011-4 legacy checklist-only did not write * Acceptance criteria (proposed)"
grep -qx '\* Notes' "$legacy_tf" || fail "AC-011-4 legacy * Notes lost"
grep -Fq 'Keep these notes.' "$legacy_tf" || fail "AC-011-4 legacy * Notes content lost"

"$F" approve 099-legacy-ticket >/dev/null 2>&1 || fail "AC-011-4 approve failed on legacy ticket"
st_legacy="$("$F" status --tsv | awk '$1=="099-legacy-ticket"{print $3}')"
[[ "$st_legacy" == "yes" ]] || fail "AC-011-4 status-tsv.py expected approved=yes for legacy ticket, got '$st_legacy'"

bash "$work/potato/tests/refine-regression.sh" >/dev/null || fail "AC-011-4 refine-regression.sh failed"

echo "PASS check-potato-refine-sections (AC-011-1..AC-011-7)"
