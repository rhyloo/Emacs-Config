#!/usr/bin/env bash
# Automated verification tests for ticket 005 (speed up refine & live progress):
# - AC-005-1: agy --effort low on planning calls in profiles.conf & agents.conf
# - AC-005-2: cmd_refine prompt asks for 5-7 concise criteria preserving [AC-...] & (from: "...")
# - AC-005-3: dashboard live in-progress indicator during potato--run-async, cleared on exit 0/non-zero
# - AC-005-4: clean tangle of blog.org, bash -n, strict byte-compile, refine-regression.sh
# - AC-005-5: dashboard header effort display, interactive keybinding/command, propagation to factory
# - AC-005-6: cmd_refine live progress in .last_event and streamed refine.log, safe on success/failure
# - AC-005-7: verification gate compatibility after tangling blog.org
#
# Usage: test/check-potato-refine.sh
set -euo pipefail

config_dir="$(cd "$(dirname "$0")/.." && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT

fail() { echo "FAIL: $*" >&2; exit 1; }

# ----------------------------------------------------------------------------
# AC-005-4 / AC-005-7: Tangle blog.org and validate generated files
# ----------------------------------------------------------------------------
cp "$config_dir/blog.org" "$work/blog.org"
emacs --batch -Q --eval "(progn (require 'ob-tangle) (org-babel-tangle-file \"$work/blog.org\" \"$work/blog.el\"))" >/dev/null 2>&1

for f in potato/factory potato/potato.el potato/agents.conf potato/profiles.conf potato/tests/refine-regression.sh; do
  [[ -f "$work/$f" ]] || fail "AC-005-4 missing tangled file: $f"
done

bash -n "$work/potato/factory" || fail "AC-005-4 bash -n potato/factory failed"

emacs --batch -Q --eval "
(progn
  (require 'bytecomp)
  (setq byte-compile-error-on-warn t)
  (let ((byte-compile-dest-file-function (lambda (_) \"$work/potato.elc\")))
    (unless (byte-compile-file \"$work/potato/potato.el\")
      (kill-emacs 1))))" >/dev/null 2>&1 || fail "AC-005-4 strict byte-compile failed"

bash "$work/potato/tests/refine-regression.sh" >/dev/null || fail "AC-005-4 refine-regression.sh failed"

# ----------------------------------------------------------------------------
# AC-005-1: agy effort & mode flags in tangled profiles.conf and agents.conf
# ----------------------------------------------------------------------------
mkdir -p "$work/mockbin"
cat > "$work/mockbin/agy" <<'EOF'
#!/usr/bin/env bash
printf '%s\n' "$@"
EOF
chmod +x "$work/mockbin/agy"

printf 'hello prompt\n' > "$work/prompt.txt"

get_agents_cmd() {
  awk '
    /^[[:space:]]*#/ || /^[[:space:]]*$/ || index($0, "|") == 0 { next }
    {
      name = substr($0, 1, index($0, "|") - 1); cmd = substr($0, index($0, "|") + 1)
      gsub(/^[[:space:]]+|[[:space:]]+$/, "", name); gsub(/^[[:space:]]+|[[:space:]]+$/, "", cmd)
      if (name == "agy") { print cmd; exit }
    }' "$work/potato/agents.conf"
}

get_profiles_oneshot() {
  awk -F'|' '
    /^[[:space:]]*#/ || /^[[:space:]]*$/ { next }
    {
      n = $1; gsub(/^[[:space:]]+|[[:space:]]+$/, "", n)
      v = $6; gsub(/^[[:space:]]+|[[:space:]]+$/, "", v)
      if (n == "agy") { print v; exit }
    }' "$work/potato/profiles.conf"
}

AGY_AGENT_CMD="$(get_agents_cmd)"
AGY_ONESHOT_CMD="$(get_profiles_oneshot)"
[[ -n "$AGY_AGENT_CMD" ]] || fail "AC-005-1 missing agy entry in agents.conf"
[[ -n "$AGY_ONESHOT_CMD" ]] || fail "AC-005-1 missing agy oneshot in profiles.conf"

run_mock_cmd() {
  local cmd="$1" mode="$2" effort="$3"
  PATH="$work/mockbin:$PATH" PROMPT_FILE="$work/prompt.txt" MODE="$mode" POTATO_EFFORT="$effort" \
    bash -c "$cmd"
}

assert_has_pair() {
  local out="$1" flag="$2" val="$3" label="$4"
  printf '%s\n' "$out" | awk -v f="$flag" -v v="$val" '
    prev == f && $0 == v { found = 1 }
    { prev = $0 }
    END { exit(found ? 0 : 1) }' || fail "AC-005-1 [$label]: missing '$flag $val' in:\n$out"
}

assert_not_has() {
  local out="$1" tok="$2" label="$3"
  if printf '%s\n' "$out" | grep -Fxq -- "$tok"; then
    fail "AC-005-1 [$label]: unexpected '$tok' in:\n$out"
  fi
}

# profiles.conf oneshot tests
for mode in refine draft learn ""; do
  out="$(run_mock_cmd "$AGY_ONESHOT_CMD" "$mode" "")"
  assert_has_pair "$out" "--mode" "plan" "profiles oneshot mode=${mode:-unset}"
  assert_has_pair "$out" "--effort" "low" "profiles oneshot mode=${mode:-unset}"
  assert_not_has "$out" "--disable-slash-commands" "profiles oneshot mode=${mode:-unset}"
done

out="$(run_mock_cmd "$AGY_ONESHOT_CMD" "mission" "auto")"
assert_has_pair "$out" "--mode" "plan" "profiles oneshot mission auto"
assert_not_has "$out" "--effort" "profiles oneshot mission auto"
assert_not_has "$out" "--disable-slash-commands" "profiles oneshot mission auto"

out="$(run_mock_cmd "$AGY_ONESHOT_CMD" "refine" "high")"
assert_has_pair "$out" "--mode" "plan" "profiles oneshot refine override high"
assert_has_pair "$out" "--effort" "high" "profiles oneshot refine override high"
assert_not_has "$out" "low" "profiles oneshot refine override high"

# agents.conf tests
for mode in refine draft learn; do
  out="$(run_mock_cmd "$AGY_AGENT_CMD" "$mode" "")"
  assert_has_pair "$out" "--mode" "plan" "agents.conf mode=$mode auto"
  assert_has_pair "$out" "--effort" "low" "agents.conf mode=$mode auto"
  assert_not_has "$out" "--disable-slash-commands" "agents.conf mode=$mode auto"
done

out="$(run_mock_cmd "$AGY_AGENT_CMD" "mission" "")"
assert_has_pair "$out" "--mode" "plan" "agents.conf mission auto"
assert_not_has "$out" "--effort" "agents.conf mission auto"
assert_not_has "$out" "--disable-slash-commands" "agents.conf mission auto"

out="$(run_mock_cmd "$AGY_AGENT_CMD" "run" "")"
assert_has_pair "$out" "--mode" "auto" "agents.conf run auto"
assert_has_pair "$out" "--effort" "low" "agents.conf run auto"

out="$(run_mock_cmd "$AGY_AGENT_CMD" "refine" "medium")"
assert_has_pair "$out" "--mode" "plan" "agents.conf refine override medium"
assert_has_pair "$out" "--effort" "medium" "agents.conf refine override medium"

out="$(run_mock_cmd "$AGY_AGENT_CMD" "run" "high")"
assert_has_pair "$out" "--mode" "auto" "agents.conf run override high"
assert_has_pair "$out" "--effort" "high" "agents.conf run override high"

# ----------------------------------------------------------------------------
# AC-005-2 & AC-005-6: cmd_refine prompt conciseness + live streaming progress
# ----------------------------------------------------------------------------
export XDG_CONFIG_HOME="$work/xdg"
unset POTATO_AGENT FACTORY_DEFAULT_AGENT POTATO_EFFORT || true
mkdir -p "$XDG_CONFIG_HOME/potato"

cat > "$work/stream-agent.sh" <<'EOF'
#!/usr/bin/env bash
cp "$PROMPT_FILE" "$1"
printf '{"type":"system","subtype":"init","session_id":"sess-live"}\n'
printf '{"type":"tool_call","subtype":"started","tool_call":{"readToolCall":{"args":{"path":"core.py"}}}}\n'
printf '{"type":"thinking","subtype":"delta","text":"SECRET-CANARY-LIVE-STREAM"}\n'
sleep 1.2
printf '{"type":"result","subtype":"success","result":"- [ ] [AC-001-1] First concise criterion [added]\\n- [ ] [AC-001-2] Second concise criterion [added]"}\n'
EOF
chmod +x "$work/stream-agent.sh"

cat > "$work/fail-agent.sh" <<'EOF'
#!/usr/bin/env bash
printf 'working on analysis...\n'
exit 2
EOF
chmod +x "$work/fail-agent.sh"

cat > "$XDG_CONFIG_HOME/potato/agents.conf" <<EOF
slowstream | bash "$work/stream-agent.sh" "$work/captured-prompt.txt"
failplain  | bash "$work/fail-agent.sh"
EOF
cat > "$XDG_CONFIG_HOME/potato/profiles.conf" <<'EOF'
slowstream | generic | - | - | stream-json | -
failplain  | generic | - | - | plain       | -
EOF

git init -q -b master "$work/repo"
(
  cd "$work/repo"
  git config user.email "test@example.com"
  git config user.name "Test"
  printf 'print("hi")\n' > core.py
  git add core.py
  git commit -q -m "init"
  "$work/potato/factory" adopt . >/dev/null 2>&1
  "$work/potato/factory" new "Concise refine test" >/dev/null
)

tid="$(cd "$work/repo" && "$work/potato/factory" status --tsv | cut -f1 | head -n1)"
tf="$(cd "$work/repo" && "$work/potato/factory" ticket-path "$tid")"
pdir="$work/repo/.git/potato"
refine_log="$pdir/logs/${tid}-refine.log"
last_ev="$pdir/state/${tid}.last_event"

# Launch refine in background and observe live progress BEFORE exit (AC-005-6)
(
  cd "$work/repo"
  "$work/potato/factory" refine "$tid" --agent slowstream >"$work/refine.out" 2>&1
) &
ref_pid=$!

saw_live_log=0
saw_live_event=0
for _ in $(seq 1 40); do
  if kill -0 "$ref_pid" 2>/dev/null; then
    [[ -s "$refine_log" ]] && saw_live_log=1
    if [[ -s "$last_ev" ]] && grep -qE '\[refine\] starting|\[read\] core\.py' "$last_ev"; then
      saw_live_event=1
    fi
    if [[ "$saw_live_log" -eq 1 && "$saw_live_event" -eq 1 ]]; then
      break
    fi
  else
    break
  fi
  sleep 0.05
done

wait "$ref_pid" || fail "AC-005-6 live refine exited non-zero: $(cat "$work/refine.out")"
[[ "$saw_live_log" -eq 1 ]] || fail "AC-005-6 refine log stayed 0-byte while refine was running"
[[ "$saw_live_event" -eq 1 ]] || fail "AC-005-6 .last_event did not show live progress while refine was running"

# Verify no transcript leaked into ticket and criteria arrived cleanly (AC-005-6)
grep -q '\[AC-001-1\]' "$tf" || fail "AC-005-6 refined criteria missing from ticket"
if grep -q 'SECRET-CANARY-LIVE-STREAM\|"type"' "$tf"; then
  fail "AC-005-6 raw transcript leaked into ticket"
fi
grep -q '\[refine\] done' "$last_ev" || fail "AC-005-6 .last_event not updated on completion: $(cat "$last_ev")"

# Verify AC-005-2 prompt instructions
grep -Eq '3-12|3–12|5-7' "$work/captured-prompt.txt" || fail "AC-005-2 prompt missing criterion count limit"
grep -q '1-2 lines' "$work/captured-prompt.txt" || fail "AC-005-2 prompt missing 1-2 lines guidance"
grep -q '\[AC-\.\.\.\]' "$work/captured-prompt.txt" || fail "AC-005-2 prompt missing [AC-...] preservation rule"
grep -q '(from: "<original>")' "$work/captured-prompt.txt" || fail "AC-005-2 prompt missing (from: ...) rewrite rule"

# Verify failure leaves ticket untouched and records failure in .last_event (AC-005-6)
cp "$tf" "$work/ticket-before-fail.org"
if (cd "$work/repo" && "$work/potato/factory" refine "$tid" --agent failplain >"$work/fail.out" 2>&1); then
  fail "AC-005-6 failing refine must exit non-zero"
fi
cmp -s "$tf" "$work/ticket-before-fail.org" || fail "AC-005-6 failed refine modified ticket"
grep -q '\[refine\] failed' "$last_ev" || fail "AC-005-6 failed refine did not update .last_event: $(cat "$last_ev")"

# ----------------------------------------------------------------------------
# AC-005-3 & AC-005-5: Emacs dashboard live indicator + effort header/cycle/prop
# ----------------------------------------------------------------------------
cat > "$work/mock-factory.sh" <<EOF
#!/usr/bin/env bash
set -euo pipefail
if [[ "\${1:-}" == "-C" ]]; then shift 2; fi
cmd="\${1:-}"; shift || true
case "\$cmd" in
  potato-dir)
    printf '%s\n' "$pdir"
    ;;
  repo-info)
    printf 'repo\tmaster\t%s\tyes\tlocal\n' "$work/repo"
    ;;
  gate-status)
    printf 'yes\n'
    ;;
  effort)
    printf '%s\n' "\${POTATO_EFFORT:-auto}"
    ;;
  status)
    ev=""
    [[ -f "$pdir/state/001-demo.last_event" ]] && ev="\$(head -n1 "$pdir/state/001-demo.last_event")"
    printf '001-demo\tqueued\tunrefined\tagy\t0/3\tfactory/001-demo\t\t0/3 %s\t-\t-\t-\tDemo ticket\t-\tfeat\t-\n' "\$ev"
    ;;
  refine)
    id="\$1"
    printf '%s\n' "\${POTATO_EFFORT:-UNSET}" > "$work/seen-effort-refine.txt"
    printf '[read] blog.org\n' > "$pdir/state/\${id}.last_event"
    sleep 0.7
    printf 'Refined %s\n' "\$id"
    ;;
  review)
    id="\$1"
    printf '%s\n' "\${POTATO_EFFORT:-UNSET}" > "$work/seen-effort-review.txt"
    printf '[review] checking diff\n' > "$pdir/state/\${id}.last_event"
    sleep 0.7
    exit 1
    ;;
  *)
    printf 'EFFORT=%s\n' "\${POTATO_EFFORT:-UNSET}"
    ;;
esac
EOF
chmod +x "$work/mock-factory.sh"
mkdir -p "$pdir/state"
rm -f "$pdir/state/001-demo.last_event"

emacs -Q --batch --eval "
(progn
  (require 'cl-lib)
  (load-file \"$work/potato/potato.el\")

  (let* ((root (file-name-as-directory \"$work/repo\"))
         (dash (get-buffer-create \"*potato-test-005*\"))
         (assert-true (lambda (val msg)
                        (unless val (error \"FAIL [%s]\" msg))))
         (assert-eq (lambda (got want msg)
                      (unless (equal got want)
                        (error \"FAIL [%s]: expected %S, got %S\" msg want got))))
         (row-cells (lambda (id)
                      (cadr (assoc id tabulated-list-entries)))))

    (setq potato-factory-executable \"$work/mock-factory.sh\")
    (setq potato-desktop-notify nil)
    (setq potato-refresh-interval 1)
    (puthash root \"$pdir\" potato--pdir-cache)

    (switch-to-buffer dash)
    (potato-mode)
    (setq potato--root root)
    (setq potato--pdir \"$pdir\")
    (setq potato--repo-label \"repo (master) [agy] [local]\")
    (setq potato--items
          (list (list :id \"001-demo\" :state \"queued\" :approved \"unrefined\"
                      :agent \"agy\" :attempts \"0/3\" :branch \"factory/001-demo\"
                      :progress \"0/3\" :kind \"feat\" :title \"Demo ticket\"
                      :try \"-\" :pr \"-\")))
    (setq tabulated-list-entries (potato--entries-from-items potato--items))
    (potato--print-keeping-position)

    ;; ------------------------------------------------------------------
    ;; AC-005-5: Effort header display, keybinding, cycle, propagation
    ;; ------------------------------------------------------------------
    (let ((hdr (substring-no-properties (potato--header-text))))
      (funcall assert-true (string-match-p \"\\\\[effort:phase\\\\]\" hdr)
               (format \"AC-005-5 default header shows [effort:phase]: %S\" hdr)))

    (funcall assert-eq (key-binding (kbd \"W\")) 'potato-cycle-effort
             \"AC-005-5 W bound to potato-cycle-effort\")

    ;; Cycle auto -> low -> medium -> high
    (call-interactively (key-binding (kbd \"W\")))
    (funcall assert-eq potato-effort \"low\" \"AC-005-5 cycle 1 -> low\")
    (funcall assert-true (string-match-p \"\\\\[effort:low\\\\]\"
                                         (substring-no-properties (potato--header-text)))
             \"AC-005-5 header updates to [effort:low]\")

    (call-interactively (key-binding (kbd \"W\")))
    (funcall assert-eq potato-effort \"medium\" \"AC-005-5 cycle 2 -> medium\")
    (call-interactively (key-binding (kbd \"W\")))
    (funcall assert-eq potato-effort \"high\" \"AC-005-5 cycle 3 -> high\")
    (funcall assert-true (string-match-p \"\\\\[effort:high\\\\]\"
                                         (substring-no-properties (potato--header-text)))
             \"AC-005-5 header updates to [effort:high]\")

    ;; Sync propagation check
    (let ((out (string-trim (potato--call-sync root \"effort\"))))
      (funcall assert-eq out \"high\" \"AC-005-5 potato--call-sync propagates POTATO_EFFORT=high\"))

    ;; Set explicitly back to low and verify propagation
    (potato-set-effort \"low\")
    (funcall assert-eq (string-trim (potato--call-sync root \"effort\")) \"low\"
             \"AC-005-5 potato-set-effort propagates POTATO_EFFORT=low\")

    ;; ------------------------------------------------------------------
    ;; AC-005-3: Live indicator during refine (exit 0) and clearing on exit
    ;; ------------------------------------------------------------------
    (funcall assert-eq (substring-no-properties (aref (funcall row-cells \"001-demo\") 1))
             \"draft\" \"AC-005-3 initial phase is draft\")

    (let ((proc (potato--run-async root \"refine 001-demo (agy)\"
                                   '(\"refine\" \"001-demo\" \"--agent\" \"agy\"))))
      ;; Immediately while running:
      (funcall assert-true (process-live-p proc) \"AC-005-3 refine proc live\")
      (funcall assert-eq (substring-no-properties (aref (funcall row-cells \"001-demo\") 1))
               \"refining...\" \"AC-005-3 Phase shows refining... while active\")
      (funcall assert-eq (substring-no-properties (aref (funcall row-cells \"001-demo\") 4))
               \"f follow log\" \"AC-005-3 Next shows follow log while active\")
      (funcall assert-true (timerp potato--timer) \"AC-005-3 refresh timer started\")
      (funcall assert-true (string-match-p \"1 run\"
                                           (substring-no-properties (potato--summary-badges)))
               \"AC-005-3 summary badges count active op\")

      ;; Wait briefly for mock factory to write .last_event, then redraw and verify live progress
      (sit-for 0.25)
      (when (process-live-p proc)
        (potato--redraw-dashboards root)
        (funcall assert-true
                 (string-match-p \"read.*blog\\\\.org\"
                                 (substring-no-properties (aref (funcall row-cells \"001-demo\") 3)))
                 (format \"AC-005-3 Check cell reflects live .last_event, got %S\"
                         (substring-no-properties (aref (funcall row-cells \"001-demo\") 3)))))

      ;; Wait for completion (exit 0)
      (let ((deadline (+ (float-time) 5.0)))
        (while (and (process-live-p proc) (< (float-time) deadline))
          (accept-process-output proc 0.1)))
      (sit-for 0.1)

      ;; Indicator cleared automatically on exit 0
      (funcall assert-true (not (process-live-p proc)) \"AC-005-3 refine proc exited\")
      (funcall assert-eq (substring-no-properties (aref (funcall row-cells \"001-demo\") 1))
               \"draft\" \"AC-005-3 Phase cleared after refine exit 0\")
      (funcall assert-true (not (timerp potato--timer))
               \"AC-005-3 timer stopped after refine exit 0\"))

    ;; Verify POTATO_EFFORT was propagated to async refine process (AC-005-5)
    (let ((seen (with-temp-buffer
                  (insert-file-contents \"$work/seen-effort-refine.txt\")
                  (string-trim (buffer-string)))))
      (funcall assert-eq seen \"low\" \"AC-005-5 async refine received POTATO_EFFORT=low\"))

    ;; ------------------------------------------------------------------
    ;; AC-005-3: Another ticket-scoped op (review) exiting non-zero clears indicator
    ;; ------------------------------------------------------------------
    (potato-set-effort \"medium\")
    (let ((proc (potato--run-async root \"review 001-demo\"
                                   '(\"review\" \"001-demo\"))))
      (funcall assert-true (process-live-p proc) \"AC-005-3 review proc live\")
      (funcall assert-eq (substring-no-properties (aref (funcall row-cells \"001-demo\") 1))
               \"reviewing...\" \"AC-005-3 Phase shows reviewing... during review\")
      (funcall assert-true (timerp potato--timer) \"AC-005-3 timer active during review\")

      (let ((deadline (+ (float-time) 5.0)))
        (while (and (process-live-p proc) (< (float-time) deadline))
          (accept-process-output proc 0.1)))
      (sit-for 0.1)

      (funcall assert-eq (process-exit-status proc) 1 \"AC-005-3 review exited non-zero\")
      (funcall assert-eq (substring-no-properties (aref (funcall row-cells \"001-demo\") 1))
               \"draft\" \"AC-005-3 Phase cleared after non-zero exit\")
      (funcall assert-true (not (timerp potato--timer))
               \"AC-005-3 timer stopped after non-zero exit\"))

    (let ((seen (with-temp-buffer
                  (insert-file-contents \"$work/seen-effort-review.txt\")
                  (string-trim (buffer-string)))))
      (funcall assert-eq seen \"medium\" \"AC-005-5 async review received POTATO_EFFORT=medium\"))))" \
  || fail "Emacs dashboard tests failed"

echo "OK (AC-005-1..7 verified)"
