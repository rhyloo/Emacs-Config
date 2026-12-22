#!/usr/bin/env bash
# Automated batch test for potato repository adoption indicator in blog.org
# (:tangle potato/factory and :tangle potato/potato.el):
# - AC-004-1: Tangles potato/potato.el and potato/factory into a temp dir and tests potato-dashboard on an unadopted repo
# - AC-004-2: Scoped to potato/factory and potato/potato.el blocks in blog.org
# - AC-004-3: Runs cleanly with bash -n and shellcheck alongside the full gate
# - AC-004-4: Styled warning face header label instructing potato-adopt-repo / A, cleared once adopted
# - AC-004-5: Adoption detected via .git/potato/config or legacy factory.conf (not .git/potato/ dir existence)
# - AC-004-6: Sync (potato-refresh) & async (potato--apply-refresh) propagation, legacy/short repo-info tolerance, factory adopt & potato-adopt-repo
# - AC-004-7: Unadopted repo with no commits yet and narrow dashboard window widths
# Usage: test/check-potato-adoption.sh
set -euo pipefail

config_dir="$(cd "$(dirname "$0")/.." && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT

# AC-004-1: Tangle potato/potato.el, potato/factory, and helper assets from blog.org into $work.
emacs -Q --batch --eval "
(progn
  (require 'org)
  (require 'ob-core)
  (let ((blog (expand-file-name \"blog.org\" \"$config_dir\"))
        (out-root \"$work\")
        (targets '(\"potato/potato.el\"
                   \"potato/factory\"
                   \"potato/bin/status-tsv.py\"
                   \"potato/bin/detect-gate.sh\"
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

chmod +x "$work/potato/factory" "$work/potato/bin/status-tsv.py" "$work/potato/bin/detect-gate.sh"
factory="$work/potato/factory"

# Create test git repositories in $work:
# 1) unadopted-committed: regular git repo with one commit, not adopted
mkdir -p "$work/unadopted-committed"
git -C "$work/unadopted-committed" init -b main >/dev/null 2>&1 || git -C "$work/unadopted-committed" init >/dev/null 2>&1
git -C "$work/unadopted-committed" config user.name "Test User"
git -C "$work/unadopted-committed" config user.email "test@example.com"
printf 'hello\n' > "$work/unadopted-committed/README.md"
git -C "$work/unadopted-committed" add README.md
git -C "$work/unadopted-committed" commit -m "Initial commit" >/dev/null

# 2) unadopted-nocommits: git repo with zero commits and a long directory name (AC-004-7)
mkdir -p "$work/very-long-unadopted-no-commits-repository"
git -C "$work/very-long-unadopted-no-commits-repository" init -b main >/dev/null 2>&1 || git -C "$work/very-long-unadopted-no-commits-repository" init >/dev/null 2>&1

# 3) legacy-adopted: git repo with legacy factory.conf and no .git/potato/config (AC-004-5)
mkdir -p "$work/legacy-adopted"
git -C "$work/legacy-adopted" init -b main >/dev/null 2>&1 || git -C "$work/legacy-adopted" init >/dev/null 2>&1
git -C "$work/legacy-adopted" config user.name "Test User"
git -C "$work/legacy-adopted" config user.email "test@example.com"
printf 'language=generic\ncheck_cmd=true\ngate_approved=yes\n' > "$work/legacy-adopted/factory.conf"
git -C "$work/legacy-adopted" add factory.conf
git -C "$work/legacy-adopted" commit -m "Add legacy factory.conf" >/dev/null

# 4) adopt-via-elisp: second unadopted repo for testing interactive potato-adopt-repo (AC-004-6)
mkdir -p "$work/adopt-via-elisp"
git -C "$work/adopt-via-elisp" init -b main >/dev/null 2>&1 || git -C "$work/adopt-via-elisp" init >/dev/null 2>&1
git -C "$work/adopt-via-elisp" config user.name "Test User"
git -C "$work/adopt-via-elisp" config user.email "test@example.com"
printf 'x\n' > "$work/adopt-via-elisp/README.md"
git -C "$work/adopt-via-elisp" add README.md
git -C "$work/adopt-via-elisp" commit -m "Initial commit" >/dev/null

# AC-004-5: Verify CLI repo-info reports adoption status from config/factory.conf,
# NOT from mere existence of .git/potato/ directory.
info1="$("$factory" -C "$work/unadopted-committed" repo-info)"
"$factory" -C "$work/unadopted-committed" status --tsv >/dev/null
# Running status/repo-info creates .git/potato/ subdirectories, but NOT .git/potato/config.
if [[ ! -d "$work/unadopted-committed/.git/potato" ]]; then
  echo "FAIL [AC-004-5]: expected .git/potato/ directory to exist after factory status"
  exit 1
fi
if [[ -f "$work/unadopted-committed/.git/potato/config" ]]; then
  echo "FAIL [AC-004-5]: factory status/repo-info must not create .git/potato/config"
  exit 1
fi
info2="$("$factory" -C "$work/unadopted-committed" repo-info)"
adopted1="$(printf '%s\n' "$info1" | awk -F'\t' '{print $6}')"
adopted2="$(printf '%s\n' "$info2" | awk -F'\t' '{print $6}')"
if [[ "$adopted1" != "no" || "$adopted2" != "no" ]]; then
  echo "FAIL [AC-004-5]: expected repo-info field 6 to be 'no' on unadopted repo (got '$adopted1' and '$adopted2'; raw='$info2')"
  exit 1
fi

legacy_info="$("$factory" -C "$work/legacy-adopted" repo-info)"
legacy_adopted="$(printf '%s\n' "$legacy_info" | awk -F'\t' '{print $6}')"
if [[ "$legacy_adopted" != "yes" ]]; then
  echo "FAIL [AC-004-5]: expected repo-info field 6 to be 'yes' for legacy factory.conf (got '$legacy_adopted'; raw='$legacy_info')"
  exit 1
fi

# Run batch Emacs assertions covering AC-004-1, AC-004-2, AC-004-3, AC-004-4, AC-004-5, AC-004-6, AC-004-7.
emacs -Q --batch --eval "
(progn
  (require 'cl-lib)
  (require 'subr-x)
  (load-file (expand-file-name \"potato/potato.el\" \"$work\"))

  (let* ((potato-factory-executable (expand-file-name \"potato/factory\" \"$work\"))
         (repo-unadopted (expand-file-name \"unadopted-committed\" \"$work\"))
         (repo-nocommits (expand-file-name \"very-long-unadopted-no-commits-repository\" \"$work\"))
         (repo-legacy (expand-file-name \"legacy-adopted\" \"$work\"))
         (repo-elisp-adopt (expand-file-name \"adopt-via-elisp\" \"$work\"))
         (assert-true (lambda (cond-val label)
                        (unless cond-val
                          (error \"FAIL [%s]: condition was nil\" label))))
         (assert-warning-present
          (lambda (hdr ctx)
            (let ((plain (substring-no-properties hdr)))
              (funcall assert-true
                       (string-match-p \"potato-adopt-repo\" plain)
                       (format \"%s: header must mention potato-adopt-repo, got %S\" ctx plain))
              (funcall assert-true
                       (string-match-p \"\\\\bA\\\\b\\\\|(A)\" plain)
                       (format \"%s: header must mention key A, got %S\" ctx plain))
              (let ((pos (string-match \"potato-adopt-repo\" hdr)))
                (funcall assert-true
                         (eq (get-text-property pos 'face hdr) 'warning)
                         (format \"%s: warning text must have warning face, got %S\"
                                 ctx (get-text-property pos 'face hdr)))))))
         (assert-warning-absent
          (lambda (hdr ctx)
            (let ((plain (substring-no-properties hdr)))
              (funcall assert-true
                       (not (string-match-p \"potato-adopt-repo\" plain))
                       (format \"%s: adopted header must not show unadopted warning, got %S\" ctx plain))))))

    ;; ------------------------------------------------------------------
    ;; 1. AC-004-1 & AC-004-4 & AC-004-5: Open potato-dashboard on unadopted repo
    ;;    (even after .git/potato/ directory already exists).
    ;; ------------------------------------------------------------------
    (potato-dashboard repo-unadopted)
    (let ((buf (current-buffer)))
      (funcall assert-true (derived-mode-p 'potato-mode) \"AC-004-1 dashboard in potato-mode\")
      (funcall assert-true (not potato--adopted) \"AC-004-5 potato--adopted is nil for unadopted repo\")
      (let ((hdr (potato--header-text)))
        (funcall assert-warning-present hdr \"AC-004-4 unadopted dashboard header\"))

      ;; Re-running synchronous potato-refresh on unadopted repo must keep warning visible (AC-004-5, AC-004-6).
      (potato-refresh)
      (funcall assert-true (not potato--adopted) \"AC-004-5 still unadopted after second refresh\")
      (funcall assert-warning-present (potato--header-text) \"AC-004-6 sync refresh keeps warning\")

      ;; ------------------------------------------------------------------
      ;; 2. AC-004-6: Async refresh (potato--apply-refresh) propagation & legacy/short repo-info tolerance
      ;; ------------------------------------------------------------------
      ;; Legacy 5-column repo-info (no adopted column) -> tolerated without error, no spurious unadopted warning.
      (potato--apply-refresh
       buf
       (concat \"@@POTATO@@\n\"
               \"unadopted-committed\tmain\t\" repo-unadopted \"\tyes\tlocal\n\"
               \"@@POTATO@@\nyes\n\"))
      (funcall assert-true potato--adopted \"AC-004-6 legacy 5-col repo-info defaults to adopted\")
      (funcall assert-warning-absent (potato--header-text) \"AC-004-6 legacy 5-col no spurious warning\")

      ;; Short 3-column repo-info -> tolerated without error.
      (potato--apply-refresh
       buf
       (concat \"@@POTATO@@\n\"
               \"unadopted-committed\tmain\t\" repo-unadopted \"\n\"
               \"@@POTATO@@\nyes\n\"))
      (funcall assert-true potato--adopted \"AC-004-6 short 3-col repo-info tolerated\")

      ;; Empty/missing repo-info in async raw output & direct nil to potato--apply-repo-info -> tolerated without error.
      (potato--apply-refresh buf \"\")
      (funcall assert-true potato--adopted \"AC-004-6 empty async raw tolerated\")
      (potato--apply-repo-info nil)
      (funcall assert-true potato--adopted \"AC-004-6 nil repo-info tolerated\")

      ;; Async refresh with explicit unadopted 6th column 'no' -> shows warning.
      (potato--apply-refresh
       buf
       (concat \"@@POTATO@@\n\"
               \"unadopted-committed\tmain\t\" repo-unadopted \"\tyes\tlocal\tno\n\"
               \"@@POTATO@@\nyes\n\"))
      (funcall assert-true (not potato--adopted) \"AC-004-6 async refresh sets unadopted\")
      (funcall assert-warning-present (potato--header-text) \"AC-004-6 async refresh shows warning\")

      ;; Async refresh with explicit adopted 6th column 'yes' -> clears warning.
      (potato--apply-refresh
       buf
       (concat \"@@POTATO@@\n\"
               \"unadopted-committed\tmain\t\" repo-unadopted \"\tyes\tlocal\tyes\n\"
               \"@@POTATO@@\nyes\n\"))
      (funcall assert-true potato--adopted \"AC-004-6 async refresh sets adopted\")
      (funcall assert-warning-absent (potato--header-text) \"AC-004-6 async refresh clears warning\")

      ;; Back to real unadopted state via sync refresh, then adopt via CLI 'factory adopt'.
      (potato-refresh)
      (funcall assert-warning-present (potato--header-text) \"AC-004-6 pre-adopt CLI check\")
      (potato--call-sync nil \"adopt\" repo-unadopted \"--check\" \"true\")
      (potato-refresh)
      (funcall assert-true potato--adopted \"AC-004-6 adopted after factory adopt CLI\")
      (funcall assert-warning-absent (potato--header-text) \"AC-004-4/6 warning cleared after factory adopt\"))

    ;; ------------------------------------------------------------------
    ;; 3. AC-004-5: Legacy factory.conf repo is recognized as adopted
    ;; ------------------------------------------------------------------
    (potato-dashboard repo-legacy)
    (funcall assert-true potato--adopted \"AC-004-5 legacy factory.conf recognized as adopted\")
    (funcall assert-warning-absent (potato--header-text) \"AC-004-5 legacy factory.conf has no unadopted warning\")

    ;; ------------------------------------------------------------------
    ;; 4. AC-004-6: Interactive potato-adopt-repo clears warning immediately
    ;; ------------------------------------------------------------------
    (potato-dashboard repo-elisp-adopt)
    (let ((dash-buf (current-buffer)))
      (funcall assert-true (not potato--adopted) \"AC-004-6 pre potato-adopt-repo unadopted\")
      (funcall assert-warning-present (potato--header-text) \"AC-004-6 pre potato-adopt-repo warning\")
      (cl-letf (((symbol-function 'read-directory-name)
                 (lambda (&rest _args) repo-elisp-adopt)))
        (call-interactively #'potato-adopt-repo))
      (with-current-buffer dash-buf
        (funcall assert-true potato--adopted \"AC-004-6 post potato-adopt-repo adopted immediately\")
        (funcall assert-warning-absent (potato--header-text) \"AC-004-6 post potato-adopt-repo warning cleared\")))

    ;; ------------------------------------------------------------------
    ;; 5. AC-004-7: Unadopted repo with no commits yet & narrow window widths
    ;; ------------------------------------------------------------------
    (potato-dashboard repo-nocommits)
    (funcall assert-true (not potato--adopted) \"AC-004-7 no-commits repo is unadopted\")
    (funcall assert-true potato--no-commits \"AC-004-7 no-commits flag is set\")
    (dolist (w '(120 80 60 48 44))
      (cl-letf (((symbol-function 'window-width) (lambda (&optional _w _p) w)))
        (let ((hdr (potato--header-text)))
          (funcall assert-true (stringp hdr) (format \"AC-004-7 header renders at width %d\" w))
          (funcall assert-warning-present hdr (format \"AC-004-7 warning visible at width %d\" w)))))
    ;; Even at extreme narrow width (20), must render without error and start with warning face.
    (cl-letf (((symbol-function 'window-width) (lambda (&optional _w _p) 20)))
      (let ((hdr (potato--header-text)))
        (funcall assert-true (and (stringp hdr) (> (length hdr) 0))
                 \"AC-004-7 extreme narrow width renders non-empty string\")
        (funcall assert-true (eq (get-text-property 0 'face hdr) 'warning)
                 \"AC-004-7 extreme narrow width preserves warning face at start\")))))" \
  || { echo "FAIL: potato adoption check"; exit 1; }

echo "OK"
