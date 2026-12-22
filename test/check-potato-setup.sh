#!/usr/bin/env bash
# Automated offline test for autonomous provider-agnostic repo setup:
# - AC-006-1: factory setup [--agent X] uses portable prompt I/O across agents.conf adapters (no --json-schema)
# - AC-006-2: detect-gate.sh deterministically detects check_cmd, build_cmd, and try_cmd for Python, Node, Rust, Go, C/Make, Emacs/Org
# - AC-006-3: Custom/unknown repo falls back to active agent, parses fenced check.sh/try.sh/system.md, checks bash -n, retries up to 2x with stderr feedback
# - AC-006-4: Never modifies tracked files (git status --porcelain unchanged), stores files under .git/potato/, leaves gate_approved=no
# - AC-006-5: Offline end-to-end test using fake adapter succeeds cleanly
# - AC-006-6: potato-setup-repo in potato/potato.el runs 1-step auto-setup and opens .git/potato/check.sh for review/approval (G)
# - AC-006-7: Persistent check.sh failure or unparseable agent output exits non-zero with clear error and leaves gate_approved=no
# - AC-006-8: parse-setup.py recovers exact contents regardless of prose and rejects missing/malformed blocks without writing broken scripts
set -euo pipefail

config_dir="$(cd "$(dirname "$0")/.." && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT

# Tangle required potato assets from blog.org into $work
emacs -Q --batch --eval "
(progn
  (require 'org)
  (require 'ob-core)
  (let ((blog (expand-file-name \"blog.org\" \"$config_dir\"))
        (out-root \"$work\")
        (targets '(\"potato/potato.el\"
                   \"potato/factory\"
                   \"potato/bin/detect-gate.sh\"
                   \"potato/bin/detect-try.sh\"
                   \"potato/bin/parse-setup.py\"
                   \"potato/bin/fake-agent.sh\"
                   \"potato/bin/agent-text.py\"
                   \"potato/bin/status-tsv.py\"
                   \"potato/agents.conf\"
                   \"potato/profiles.conf\")))
    (with-temp-buffer
      (insert-file-contents blog)
      (org-mode)
      (dolist (rel targets)
        (goto-char (point-min))
        (unless (search-forward (concat \":tangle \" rel) nil t)
          (error \"FAIL: could not find :tangle %s block in blog.org\" rel))
        (let* ((code (nth 1 (org-babel-get-src-block-info t)))
               (dst (expand-file-name rel out-root)))
          (make-directory (file-name-directory dst) t)
          (with-temp-file dst
            (insert code)))))))" \
  || { echo "FAIL: could not tangle potato files from blog.org"; exit 1; }

chmod +x "$work/potato/factory" \
  "$work/potato/bin/detect-gate.sh" \
  "$work/potato/bin/detect-try.sh" \
  "$work/potato/bin/parse-setup.py" \
  "$work/potato/bin/fake-agent.sh" \
  "$work/potato/bin/agent-text.py" \
  "$work/potato/bin/status-tsv.py"

factory="$work/potato/factory"
detect_gate="$work/potato/bin/detect-gate.sh"
parse_setup="$work/potato/bin/parse-setup.py"

init_git_repo() {
  local dir="$1"
  mkdir -p "$dir"
  git -C "$dir" init -b main >/dev/null 2>&1 || git -C "$dir" init >/dev/null 2>&1
  git -C "$dir" config user.name "Test User"
  git -C "$dir" config user.email "test@example.com"
}

commit_all() {
  local dir="$1"
  git -C "$dir" add -A
  git -C "$dir" commit -m "init" >/dev/null
}

# --- AC-006-1: Portable adapter config (no provider-specific --json-schema) ---
for adapter in agy claude grok codex gemini fake; do
  if ! grep -Eq "^${adapter}[[:space:]]*\|" "$work/potato/agents.conf"; then
    echo "FAIL [AC-006-1]: missing adapter '$adapter' in agents.conf"
    exit 1
  fi
done
if grep -q -- '--json-schema' "$work/potato/factory" "$work/potato/agents.conf"; then
  echo "FAIL [AC-006-1]: provider-specific --json-schema flag found"
  exit 1
fi
echo "PASS [AC-006-1]: agents.conf adapters and portable prompt I/O verified"

# --- AC-006-8: Parser invariant tests ---
parser_ok_dir="$work/parser-ok"
python3 "$parse_setup" --out "$parser_ok_dir" <<'EOF'
Sure! Here is a complete setup with prose before and after.

```bash check.sh
#!/usr/bin/env bash
set -euo pipefail
echo "exact-check-line"
```

Some explanation between blocks.

```bash try.sh
#!/usr/bin/env bash
echo "exact-try-line"
```

And finally the system notes:

```markdown system.md
# System Notes
Exact system content.
```

Hope this helps!
EOF

grep -qx 'echo "exact-check-line"' "$parser_ok_dir/check.sh" || { echo "FAIL [AC-006-8]: check.sh content mismatch"; exit 1; }
grep -qx 'echo "exact-try-line"' "$parser_ok_dir/try.sh" || { echo "FAIL [AC-006-8]: try.sh content mismatch"; exit 1; }
grep -qx 'Exact system content.' "$parser_ok_dir/system.md" || { echo "FAIL [AC-006-8]: system.md content mismatch"; exit 1; }
[[ -x "$parser_ok_dir/check.sh" && -x "$parser_ok_dir/try.sh" ]] || { echo "FAIL [AC-006-8]: scripts not executable"; exit 1; }

# Reject missing required block without writing anything
parser_missing_dir="$work/parser-missing"
if python3 "$parse_setup" --out "$parser_missing_dir" >/dev/null 2>&1 <<'EOF'
```bash check.sh
#!/usr/bin/env bash
echo ok
```
EOF
then
  echo "FAIL [AC-006-8]: parser accepted missing try.sh/system.md"
  exit 1
fi
if [[ -e "$parser_missing_dir/check.sh" ]]; then
  echo "FAIL [AC-006-8]: parser wrote partial files on missing block"
  exit 1
fi

# Reject unclosed fence without writing anything
parser_unclosed_dir="$work/parser-unclosed"
if python3 "$parse_setup" --out "$parser_unclosed_dir" >/dev/null 2>&1 <<'EOF'
```bash check.sh
#!/usr/bin/env bash
echo unclosed
EOF
then
  echo "FAIL [AC-006-8]: parser accepted unclosed fence"
  exit 1
fi
if [[ -e "$parser_unclosed_dir/check.sh" ]]; then
  echo "FAIL [AC-006-8]: parser wrote partial files on unclosed fence"
  exit 1
fi
echo "PASS [AC-006-8]: parse-setup.py invariants verified"

# --- AC-006-2: Deterministic detection for Python, Node, Rust, Go, C/Make, Emacs/Org ---
# Python
py_repo="$work/repo-python"
init_git_repo "$py_repo"
printf '[project]\nname = "demo"\n' > "$py_repo/pyproject.toml"
printf 'print("hello")\n' > "$py_repo/main.py"
commit_all "$py_repo"
py_list="$("$detect_gate" --list "$py_repo")"
grep -q 'python:\.' <<< "$py_list" && grep -q 'Detected try components:' <<< "$py_list" \
  || { echo "FAIL [AC-006-2]: Python detection failed: $py_list"; exit 1; }

# Node
node_repo="$work/repo-node"
init_git_repo "$node_repo"
printf '{"name":"demo","scripts":{"test":"echo ok","build":"echo build","dev":"echo dev"}}\n' > "$node_repo/package.json"
commit_all "$node_repo"
node_list="$("$detect_gate" --list "$node_repo")"
grep -q 'node:\.' <<< "$node_list" && grep -q 'Detected build components:' <<< "$node_list" && grep -q 'Detected try components:' <<< "$node_list" \
  || { echo "FAIL [AC-006-2]: Node detection failed: $node_list"; exit 1; }

# Rust
rust_repo="$work/repo-rust"
init_git_repo "$rust_repo"
printf '[package]\nname = "demo"\nversion = "0.1.0"\n' > "$rust_repo/Cargo.toml"
commit_all "$rust_repo"
rust_list="$("$detect_gate" --list "$rust_repo")"
grep -q 'rust:\.' <<< "$rust_list" && grep -q 'cargo build' <<< "$rust_list" && grep -q 'cargo run' <<< "$rust_list" \
  || { echo "FAIL [AC-006-2]: Rust detection failed: $rust_list"; exit 1; }

# Go
go_repo="$work/repo-go"
init_git_repo "$go_repo"
printf 'module example.com/demo\n\ngo 1.22\n' > "$go_repo/go.mod"
commit_all "$go_repo"
go_list="$("$detect_gate" --list "$go_repo")"
grep -q 'go:\.' <<< "$go_list" && grep -q 'go build' <<< "$go_list" && grep -q 'go run' <<< "$go_list" \
  || { echo "FAIL [AC-006-2]: Go detection failed: $go_list"; exit 1; }

# C/Make
make_repo="$work/repo-make"
init_git_repo "$make_repo"
printf 'all:\n\t@echo build\ncheck:\n\t@echo check\nrun:\n\t@echo run\n' > "$make_repo/Makefile"
commit_all "$make_repo"
make_list="$("$detect_gate" --list "$make_repo")"
grep -q 'make:\.' <<< "$make_list" && grep -q 'make all' <<< "$make_list" && grep -q 'make run' <<< "$make_list" \
  || { echo "FAIL [AC-006-2]: C/Make detection failed: $make_list"; exit 1; }

# Emacs/Org
el_repo="$work/repo-emacs"
init_git_repo "$el_repo"
printf ';;; init.el --- demo -*- lexical-binding: t; -*-\n(provide (quote init))\n' > "$el_repo/init.el"
printf '#+begin_src emacs-lisp :tangle init.el\n(provide (quote init))\n#+end_src\n' > "$el_repo/config.org"
commit_all "$el_repo"
el_list="$("$detect_gate" --list "$el_repo")"
grep -q 'emacs:\.' <<< "$el_list" && grep -q 'Detected build components:' <<< "$el_list" && grep -q 'emacs -Q -l init.el' <<< "$el_list" \
  || { echo "FAIL [AC-006-2]: Emacs/Org detection failed: $el_list"; exit 1; }

# Deterministic factory setup on Python repo without any LLM call (even with bogus agent)
"$factory" setup "$py_repo" --agent nonexistent-agent-should-not-run >/dev/null
[[ -x "$py_repo/.git/potato/check.sh" && -x "$py_repo/.git/potato/try.sh" ]] \
  || { echo "FAIL [AC-006-2]: deterministic factory setup did not generate check.sh & try.sh"; exit 1; }
[[ -z "$(git -C "$py_repo" status --porcelain)" ]] \
  || { echo "FAIL [AC-006-4]: deterministic setup dirtied working tree"; exit 1; }
grep -qx 'gate_approved=no' "$py_repo/.git/potato/config" \
  || { echo "FAIL [AC-006-4]: deterministic setup did not leave gate_approved=no"; exit 1; }
echo "PASS [AC-006-2]: deterministic detection and zero-LLM setup verified"

# --- AC-006-3, AC-006-4, AC-006-5: Custom repo fallback + retry with stderr feedback ---
custom_repo="$work/repo-custom"
init_git_repo "$custom_repo"
printf 'custom firmware project\n' > "$custom_repo/README.custom"
commit_all "$custom_repo"

FAKE_SETUP_FAIL_ONCE=1 "$factory" setup "$custom_repo" --agent fake >/dev/null
[[ -x "$custom_repo/.git/potato/check.sh" ]] || { echo "FAIL [AC-006-3]: missing check.sh"; exit 1; }
[[ -x "$custom_repo/.git/potato/try.sh" ]] || { echo "FAIL [AC-006-3]: missing try.sh"; exit 1; }
[[ -f "$custom_repo/.git/potato/system.md" ]] || { echo "FAIL [AC-006-3]: missing system.md"; exit 1; }
# Verify attempt 2 prompt received stderr feedback from attempt 1
grep -q 'first-attempt-error' "$custom_repo/.git/potato/prompts/setup-fake-attempt2.txt" \
  || { echo "FAIL [AC-006-3]: retry prompt missing stderr feedback from attempt 1"; exit 1; }
[[ -z "$(git -C "$custom_repo" status --porcelain)" ]] \
  || { echo "FAIL [AC-006-4]: agent setup modified tracked files"; exit 1; }
grep -qx 'gate_approved=no' "$custom_repo/.git/potato/config" \
  || { echo "FAIL [AC-006-4]: agent setup did not leave gate_approved=no"; exit 1; }
echo "PASS [AC-006-3, AC-006-4, AC-006-5]: fake-agent setup + retry + clean git status verified"

# --- AC-006-7: Failure modes exit non-zero and leave gate_approved=no ---
fail_repo="$work/repo-fail"
init_git_repo "$fail_repo"
printf 'custom\n' > "$fail_repo/README.custom"
commit_all "$fail_repo"
if FAKE_SETUP_ALWAYS_FAIL=1 "$factory" setup "$fail_repo" --agent fake >"$work/fail.out" 2>&1; then
  echo "FAIL [AC-006-7]: expected non-zero exit when check.sh always fails"
  exit 1
fi
grep -qi 'setup failed' "$work/fail.out" || { echo "FAIL [AC-006-7]: missing clear error message"; exit 1; }
grep -qx 'gate_approved=no' "$fail_repo/.git/potato/config" || { echo "FAIL [AC-006-7]: gate_approved not 'no' after failure"; exit 1; }

badparse_repo="$work/repo-badparse"
init_git_repo "$badparse_repo"
printf 'custom\n' > "$badparse_repo/README.custom"
commit_all "$badparse_repo"
if FAKE_SETUP_BAD_PARSE=1 "$factory" setup "$badparse_repo" --agent fake >"$work/badparse.out" 2>&1; then
  echo "FAIL [AC-006-7]: expected non-zero exit when agent output cannot be parsed"
  exit 1
fi
grep -qi 'Parse error' "$work/badparse.out" || { echo "FAIL [AC-006-7]: missing clear parse error message"; exit 1; }
grep -qx 'gate_approved=no' "$badparse_repo/.git/potato/config" || { echo "FAIL [AC-006-7]: gate_approved not 'no' after parse failure"; exit 1; }
echo "PASS [AC-006-7]: failure modes exit non-zero with clear errors and gate_approved=no"

# --- AC-006-6: potato-setup-repo in Emacs ---
elisp_repo="$work/repo-elisp-setup"
init_git_repo "$elisp_repo"
printf '[project]\nname = "elisp-demo"\n' > "$elisp_repo/pyproject.toml"
printf 'print("ok")\n' > "$elisp_repo/main.py"
commit_all "$elisp_repo"

emacs -Q --batch -L "$work/potato" --eval "
(progn
  (require 'potato)
  (setq potato-factory-bin \"$factory\")
  (potato-setup-repo \"$elisp_repo\")
  (let* ((check-path (expand-file-name \".git/potato/check.sh\" \"$elisp_repo\"))
         (buf (get-file-buffer check-path)))
    (unless (file-exists-p check-path)
      (error \"FAIL [AC-006-6]: check.sh not created by potato-setup-repo\"))
    (unless buf
      (error \"FAIL [AC-006-6]: potato-setup-repo did not open check.sh buffer\"))
    (unless (eq (lookup-key potato-mode-map (kbd \"G\")) #'potato-toggle-approve-gate)
      (error \"FAIL [AC-006-6]: G is not bound to potato-toggle-approve-gate\"))))" \
  || { echo "FAIL [AC-006-6]: Emacs potato-setup-repo test failed"; exit 1; }
echo "PASS [AC-006-6]: potato-setup-repo opened .git/potato/check.sh in Emacs"

echo "ALL CHECKS PASSED (test/check-potato-setup.sh)"
