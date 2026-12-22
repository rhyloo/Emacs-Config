#!/usr/bin/env bash
# Headless batch test suite for the potato-phy Emacs dashboard (potato/potato.el).
# Covers AC-003-improve-dashboard-1 through AC-003-improve-dashboard-14.
# Usage: test/check-potato-dashboard.sh
set -euo pipefail

config_dir="$(cd "$(dirname "$0")/.." && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT

# ---------------------------------------------------------------------------
# AC-003-improve-dashboard-9 & AC-003-improve-dashboard-2(d):
# Tangle blog.org cleanly into isolated copy and verify zero byte-compile warnings.
# ---------------------------------------------------------------------------
echo "[dashboard-test] 1/5 Tangling blog.org and strict byte-compiling potato.el..."
cp "$config_dir/blog.org" "$work/blog.org"
emacs -Q --batch --eval "
(progn
  (require 'ob-tangle)
  (org-babel-tangle-file \"$work/blog.org\" \"$work/blog.el\"))" >/dev/null 2>&1

[[ -f "$work/potato/potato.el" ]] || { echo "FAIL: potato/potato.el not tangled"; exit 1; }
[[ -f "$work/potato/factory" ]]   || { echo "FAIL: potato/factory not tangled"; exit 1; }
[[ -f "$work/potato/bin/status-tsv.py" ]] || { echo "FAIL: potato/bin/status-tsv.py not tangled"; exit 1; }
chmod +x "$work/potato/factory" "$work/potato/bin/status-tsv.py"

# AC-003-improve-dashboard-9: verify bash -n and Python syntax on tangled factory & status-tsv.py
bash -n "$work/potato/factory"
python3 -m py_compile "$work/potato/bin/status-tsv.py"

# Check Lisp readability and strict byte-compilation (both batch-byte-compile and error-on-warn).
emacs -Q --batch --eval "
(progn
  (require 'bytecomp)
  (setq byte-compile-error-on-warn t)
  (let ((byte-compile-dest-file-function (lambda (_) \"$work/potato.elc\")))
    (unless (byte-compile-file \"$work/potato/potato.el\")
      (kill-emacs 1))))"
rm -f "$work/potato.elc"

# Also run standard batch-byte-compile (AC-003-improve-dashboard-2d) and verify zero warning output.
bc_out="$(emacs -Q --batch -f batch-byte-compile "$work/potato/potato.el" 2>&1)"
rm -f "$work/potato/potato.elc"
if printf '%s' "$bc_out" | grep -qiE 'warning|error'; then
  echo "FAIL: batch-byte-compile emitted warnings/errors:"
  printf '%s\n' "$bc_out"
  exit 1
fi

# ---------------------------------------------------------------------------
# AC-003-improve-dashboard-1: English-only UI audit on tangled potato.el & blog.org prose
# ---------------------------------------------------------------------------
echo "[dashboard-test] 2/5 Auditing English-only UI strings..."
if grep -nP '[áéíóúñÁÉÍÓÚÑ¿¡]' "$work/potato/potato.el"; then
  echo "FAIL: Spanish accented characters or inverted punctuation found in potato.el"
  exit 1
fi
if grep -niE '\b(tipo|fase|título|siguiente|misión|avanzar|aprender|filtrar|filtro|listo|fallo|cola|ocultos|cerrados|volver|cerrar|ejecutar|sondeando|fusionado|cerrado|conflicto|investigando|resuelta|experimento|borrador|aprobado|refinar|aprobar|probar|promover|nueva|nuevo|arreglo|síntoma|borrar|cambiar|abrir|revisar|crear|entregar|importar|añadir|migrar|adoptar|refrescar|ciclar)\b' "$work/potato/potato.el"; then
  echo "FAIL: Spanish UI words found in potato.el"
  exit 1
fi
# Also verify *** Emacs dashboard prose in blog.org uses matching English column names
awk '/^\*\*\* Emacs dashboard/,/^#\+begin_src emacs-lisp/' "$config_dir/blog.org" > "$work/dash-prose.txt"
for col in "=Type=" "=Phase=" "=Title=" "=Check=" "=Next="; do
  if ! grep -Fq "$col" "$work/dash-prose.txt"; then
    echo "FAIL [AC-003-improve-dashboard-1]: blog.org dashboard prose missing English column $col"
    exit 1
  fi
done
if grep -qE '=(Tipo|Fase|Título|Siguiente)=' "$work/dash-prose.txt"; then
  echo "FAIL [AC-003-improve-dashboard-1]: Spanish column names found in blog.org dashboard prose"
  exit 1
fi

# ---------------------------------------------------------------------------
# AC-003-improve-dashboard-3: Deferred startup & lazy built-in requires
# ---------------------------------------------------------------------------
echo "[dashboard-test] 3/5 Checking deferred startup and lazy built-ins..."
for lite_val in 0 1; do
  EMACS_LITE="$lite_val" emacs -Q --batch --eval "
(progn
  ;; AC-003-improve-dashboard-3: verify use-package potato block stays deferred
  ;; with (featurep 'potato) = nil and zero factory processes spawned.
  (require 'use-package)
  (let ((factory-calls 0))
    (advice-add 'call-process :before
                (lambda (program &rest args)
                  (when (or (string-match-p \"factory\" (or program \"\"))
                            (seq-some (lambda (a) (and (stringp a) (string-match-p \"factory\" a))) args))
                    (setq factory-calls (1+ factory-calls)))))
    (advice-add 'make-process :before
                (lambda (&rest plist)
                  (let ((cmd (plist-get plist :command)))
                    (when (seq-some (lambda (a) (and (stringp a) (string-match-p \"factory\" a))) cmd)
                      (setq factory-calls (1+ factory-calls))))))
    (let ((user-emacs-directory \"$work/\"))
      (with-temp-buffer
        (insert-file-contents \"$work/blog.el\")
        (goto-char (point-min))
        (cl-assert (re-search-forward \"^(use-package potato\\\\b\" nil t))
        (goto-char (match-beginning 0))
        (let ((form (read (current-buffer))))
          (eval form t))))
    (cl-assert (null (featurep 'potato)))
    (cl-assert (= factory-calls 0))
    (cl-assert (eq (key-binding (kbd \"C-c p f\")) 'potato-dashboard))
    (cl-assert (eq (key-binding (kbd \"C-c p q\")) 'potato-close-panel))))"
done

emacs -Q --batch -L "$work/potato" --eval "
(progn
  ;; AC-003-improve-dashboard-3: non-essential built-ins must stay unloaded on require
  (require 'potato)
  (cl-assert (featurep 'potato))
  (cl-assert (null (featurep 'diff-mode)))
  (cl-assert (null (featurep 'term)))
  (cl-assert (null (featurep 'comint)))
  (cl-assert (null (featurep 'autorevert))))"

# ---------------------------------------------------------------------------
# Prepare a real temp git repository adopted by potato/factory for live tests
# ---------------------------------------------------------------------------
echo "[dashboard-test] 4/5 Running full dashboard behavioral & invariant tests..."
repo="$work/demo-repo"
mkdir -p "$repo"
git -C "$repo" init -q -b main
git -C "$repo" config user.email "test@example.com"
git -C "$repo" config user.name "Test User"
printf 'hello\n' > "$repo/README.txt"
git -C "$repo" add README.txt
git -C "$repo" commit -q -m "initial commit"
"$work/potato/factory" adopt "$repo" >/dev/null 2>&1

# Create a controlled mock factory script for subprocess counting, async op testing, etc.
mock_factory="$work/mock-factory"
cat > "$mock_factory" <<'MOCK'
#!/usr/bin/env bash
set -euo pipefail
REPO=""
if [[ "${1:-}" == "-C" ]]; then
  REPO="$2"
  shift 2
fi
CMD="${1:-}"
shift || true
STATE_FILE="${MOCK_STATE_FILE:-}"
case "$CMD" in
  status)
    if [[ -n "$STATE_FILE" && -f "$STATE_FILE" ]]; then
      cat "$STATE_FILE"
    fi
    ;;
  repo-info)
    printf 'mock-repo\tmain\t%s\t%s\t%s\n' "${REPO:-/tmp}" "${MOCK_HAS_COMMITS:-yes}" "${MOCK_DELIVERY:-local}"
    ;;
  gate-status)
    printf '%s\n' "${MOCK_GATE_APPROVED:-yes}"
    ;;
  agent)
    printf 'mock-agent\n'
    ;;
  usage)
    if [[ -n "${MOCK_USAGE_SLEEP:-}" ]]; then
      sleep "$MOCK_USAGE_SLEEP"
    fi
    if [[ -n "${MOCK_USAGE_FILE:-}" && -f "$MOCK_USAGE_FILE" ]]; then
      cat "$MOCK_USAGE_FILE"
    elif [[ -n "${MOCK_USAGE_OUT:-}" ]]; then
      printf '%s\n' "$MOCK_USAGE_OUT"
    fi
    ;;
  potato-dir)
    mkdir -p "${REPO:-/tmp}/.git/potato/tickets" "${REPO:-/tmp}/.git/potato/logs"
    printf '%s/.git/potato\n' "${REPO:-/tmp}"
    ;;
  refine|review|merge|pr|learn|gate-draft|mutate|verify-runtime)
    sleep "${MOCK_ASYNC_SLEEP:-0.4}"
    printf 'done %s\n' "$CMD"
    ;;
  diff)
    printf 'diff --git a/a.txt b/a.txt\n+hi\n'
    ;;
  *)
    printf 'ok %s\n' "$CMD"
    ;;
esac
MOCK
chmod +x "$mock_factory"

mock_repo="$work/mock-repo"
mkdir -p "$mock_repo/.git/potato/tickets" "$mock_repo/.git/potato/logs"

cat > "$work/run-tests.el" <<'EOF'
;;; run-tests.el --- Headless tests for potato/potato.el -*- lexical-binding: t; -*-
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'potato)

(defvar test-real-repo (getenv "TEST_REAL_REPO"))
(defvar test-real-factory (getenv "TEST_REAL_FACTORY"))
(defvar test-mock-repo (getenv "TEST_MOCK_REPO"))
(defvar test-mock-factory (getenv "TEST_MOCK_FACTORY"))
(defvar test-work-dir (getenv "TEST_WORK_DIR"))

(defun test-assert (cond msg &rest args)
  (unless cond
    (error "ASSERTION FAILED: %s" (apply #'format msg args))))

;; ---------------------------------------------------------------------------
;; AC-003-improve-dashboard-1: English-only UI verification
;; ---------------------------------------------------------------------------
(defun test-ac-1-english-ui ()
  (with-temp-buffer
    (potato-mode)
    (let ((headers (mapcar #'car (append tabulated-list-format nil))))
      (test-assert (equal headers '("Type" "Phase" "Title" "Check" "Next"))
                   "AC-1: unexpected headers %S" headers))
    (test-assert (string-match-p "mission" potato--key-hint) "AC-1: key-hint English")
    (test-assert (not (string-match-p "misión\\|avanzar\\|filtrar" potato--key-hint))
                 "AC-1: no Spanish in key-hint")
    ;; Check all states and kinds in phase/check/next/summary
    (setq potato--items
          (list
           (list :id "001" :kind "feat" :state "queued" :approved "unrefined" :title "t1")
           (list :id "002" :kind "feat" :state "queued" :approved "no" :title "t2")
           (list :id "003" :kind "feat" :state "queued" :approved "yes" :title "t3")
           (list :id "004" :kind "fix" :state "running" :approved "yes" :progress "" :title "t4")
           (list :id "005" :kind "feat" :state "ready" :approved "yes" :try "need" :title "t5")
           (list :id "006" :kind "spike" :state "ready" :approved "yes" :try "ok" :title "t6")
           (list :id "007" :kind "fix" :state "gate-failed" :approved "yes" :attempts "1/3" :title "t7")
           (list :id "008" :kind "feat" :state "conflict" :approved "yes" :title "t8")
           (list :id "009" :kind "mission" :state "investigating" :approved "yes" :progress "" :title "t9")
           (list :id "010" :kind "mission" :state "resolved" :approved "yes" :title "t10")
           (list :id "011" :kind "feat" :state "merged" :approved "yes" :pr "#42" :title "t11")
           (list :id "012" :kind "mission" :state "closed" :approved "yes" :title "t12")))
    (let ((badges (potato--summary-badges)))
      (test-assert (string-match-p "ready" badges) "AC-1: ready badge")
      (test-assert (string-match-p "failed" badges) "AC-1: failed badge")
      (test-assert (string-match-p "queued" badges) "AC-1: queued badge")
      (test-assert (string-match-p "hidden" badges) "AC-1: hidden badge"))
    (dolist (it potato--items)
      (dolist (s (list (potato--phase-cell it)
                       (potato--check-cell it)
                       (potato--next-cell it)))
        (test-assert (not (string-match-p "[áéíóúñ¿¡]" s))
                     "AC-1: Spanish char in cell %S" s)))
    ;; Format done message
    (dolist (st '("ready" "gate-failed" "investigating" "resolved" "closed" "conflict" "merged"))
      (let ((m (potato--format-done-message "001" "run" 0 "run 001" "" st)))
        (test-assert (not (string-match-p "hipótesis\\|causa raíz\\|cerrado" m))
                     "AC-1: Spanish in done message: %s" m)))
    ;; Interactive prompts
    (test-assert (string-match-p "New feature" (cadr (interactive-form 'potato-new-ticket)))
                 "AC-1: potato-new-ticket prompt")
    (test-assert (string-match-p "Bug or fix" (cadr (interactive-form 'potato-new-fix)))
                 "AC-1: potato-new-fix prompt")
    (test-assert (string-match-p "Symptom" (cadr (interactive-form 'potato-new-mission)))
                 "AC-1: potato-new-mission prompt")
    (test-assert (string-match-p "GitHub" (cadr (interactive-form 'potato-gh-import)))
                 "AC-1: potato-gh-import prompt")
    ;; Filter cycle echo
    (let ((last-msg nil))
      (cl-letf (((symbol-function 'message) (lambda (fmt &rest args)
                                              (setq last-msg (apply #'format fmt args)))))
        (potato-cycle-filter)
        (test-assert (string-match-p "\\`potato: filter = review\\'" last-msg)
                     "AC-1: filter echo %S" last-msg))))
  (princ "PASS AC-003-improve-dashboard-1 (English-only UI)\n"))

;; ---------------------------------------------------------------------------
;; AC-003-improve-dashboard-2 & AC-003-improve-dashboard-3:
;; Single batched refresh, skip identical redraws, hidden buffer stale marking
;; ---------------------------------------------------------------------------
(defun test-ac-2-and-3-batching-and-runtime-efficiency ()
  (let* ((potato-factory-executable test-mock-factory)
         (state-file (expand-file-name "mock-status.tsv" test-work-dir))
         (process-environment (cons (concat "MOCK_STATE_FILE=" state-file) process-environment))
         (sync-calls 0)
         (print-calls 0)
         (async-spawns 0))
    (with-temp-file state-file
      (insert "001-demo\tqueued\tyes\tmock-agent\t0/3\tfactory/001-demo\t\t\t-\t3/3\t-\tDemo ticket\t-\tfeat\t-\n"))
    (clrhash potato--pdir-cache)
    (cl-letf* ((orig-call-process (symbol-function 'call-process))
               (orig-print (symbol-function 'tabulated-list-print))
               (orig-make-proc (symbol-function 'make-process))
               ((symbol-function 'call-process)
                (lambda (&rest args)
                  (setq sync-calls (1+ sync-calls))
                  (apply orig-call-process args)))
               ((symbol-function 'tabulated-list-print)
                (lambda (&rest args)
                  (setq print-calls (1+ print-calls))
                  (apply orig-print args)))
               ((symbol-function 'make-process)
                (lambda (&rest args)
                  (setq async-spawns (1+ async-spawns))
                  (apply orig-make-proc args))))
      (potato-dashboard test-mock-repo)
      (test-assert (= sync-calls 1)
                   "AC-2a: potato-dashboard should batch into 1 subprocess call, got %d" sync-calls)
      (test-assert (= print-calls 1)
                   "AC-3: initial dashboard should print once, got %d" print-calls)
      ;; Refresh again with identical payload: 1 batched call, 0 additional tabulated-list-print!
      (setq sync-calls 0 print-calls 0)
      (potato-refresh)
      (test-assert (= sync-calls 1)
                   "AC-2a: potato-refresh should batch into 1 subprocess call, got %d" sync-calls)
      (test-assert (= print-calls 0)
                   "AC-3: identical refresh payload must skip tabulated-list-print, got %d" print-calls)
      ;; Hidden buffer: switch window to *scratch* so dashboard is hidden; async-refresh marks stale with 0 spawns
      (let ((dash-buf (current-buffer)))
        (switch-to-buffer (get-buffer-create "*scratch*"))
        (setq async-spawns 0)
        (potato--async-refresh dash-buf)
        (test-assert (= async-spawns 0)
                     "AC-3: hidden dashboard must spawn 0 subprocesses, got %d" async-spawns)
        (test-assert (buffer-local-value 'potato--stale dash-buf)
                     "AC-3: hidden dashboard must mark itself stale")
        (kill-buffer dash-buf))))
  (princ "PASS AC-003-improve-dashboard-2 & AC-003-improve-dashboard-3 (batched refresh, skip redraw, hidden stale)\n"))

;; ---------------------------------------------------------------------------
;; AC-003-improve-dashboard-4: Auto-focus panel after FEAT, FIX, MISSION, promote
;; ---------------------------------------------------------------------------
(defun test-ac-4-auto-focus-created-tickets ()
  (let ((potato-factory-executable test-real-factory))
    (delete-other-windows)
    (potato-dashboard test-real-repo)
    (let ((dash-buf (current-buffer))
          (root (potato--resolve-root test-real-repo)))
      ;; 1. FEAT (potato-new-ticket)
      (potato-new-ticket "Add status color badges")
      (let* ((pw (potato--panel-window))
             (panel-id (nth 1 potato--panel)))
        (test-assert (window-live-p pw) "AC-4 FEAT: panel window must be live")
        (test-assert (eq (selected-window) pw) "AC-4 FEAT: selected-window must move to panel")
        (test-assert (equal potato--panel (list root panel-id 'ticket))
                     "AC-4 FEAT: potato--panel=%S" potato--panel)
        (test-assert (not buffer-read-only) "AC-4 FEAT: ticket buffer must be editable")
        (test-assert (string-suffix-p ".org" (or (buffer-file-name) ""))
                     "AC-4 FEAT: panel must show ticket .org file")
        (with-current-buffer dash-buf
          (test-assert (potato--find-item panel-id)
                       "AC-4 FEAT: dashboard must refresh and include %s" panel-id)))
      ;; 2. FIX (potato-new-fix)
      (potato-panel-to-dashboard)
      (potato-new-fix "Fix empty table crash")
      (let* ((pw (potato--panel-window))
             (panel-id (nth 1 potato--panel)))
        (test-assert (eq (selected-window) pw) "AC-4 FIX: selected-window must move to panel")
        (test-assert (equal potato--panel (list root panel-id 'ticket))
                     "AC-4 FIX: potato--panel=%S" potato--panel)
        (test-assert (not buffer-read-only) "AC-4 FIX: ticket buffer must be editable")
        (with-current-buffer dash-buf
          (test-assert (equal (plist-get (potato--find-item panel-id) :kind) "fix")
                       "AC-4 FIX: dashboard must show new FIX ticket")))
      ;; 3. MISSION (potato-new-mission)
      (potato-panel-to-dashboard)
      (potato-new-mission "High idle CPU usage")
      (let* ((pw (potato--panel-window))
             (mission-id (nth 1 potato--panel)))
        (test-assert (eq (selected-window) pw) "AC-4 MISSION: selected-window must move to panel")
        (test-assert (equal potato--panel (list root mission-id 'ticket))
                     "AC-4 MISSION: potato--panel=%S" potato--panel)
        (test-assert (not buffer-read-only) "AC-4 MISSION: ticket buffer must be editable")
        (with-current-buffer dash-buf
          (test-assert (equal (plist-get (potato--find-item mission-id) :kind) "mission")
                       "AC-4 MISSION: dashboard must show new MISSION ticket"))
        ;; 4. Promote MISSION -> FIX (potato-promote-ticket)
        (potato-panel-to-dashboard)
        (test-assert (potato--goto-ticket mission-id) "AC-4 PROMOTE: locate mission in table")
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "fix")))
          (potato-promote-ticket))
        (let* ((pw2 (potato--panel-window))
               (promoted-id (nth 1 potato--panel)))
          (test-assert (not (equal promoted-id mission-id))
                       "AC-4 PROMOTE: must open new promoted ticket")
          (test-assert (eq (selected-window) pw2)
                       "AC-4 PROMOTE: selected-window must move to panel")
          (test-assert (equal potato--panel (list root promoted-id 'ticket))
                       "AC-4 PROMOTE: potato--panel=%S" potato--panel)
          (test-assert (not buffer-read-only)
                       "AC-4 PROMOTE: promoted ticket buffer must be editable")
          (with-current-buffer dash-buf
            (test-assert (potato--find-item promoted-id)
                         "AC-4 PROMOTE: dashboard must refresh with promoted ticket"))))
      (potato-close-panel)
      (kill-buffer dash-buf)))
  (princ "PASS AC-003-improve-dashboard-4 (auto-focus after FEAT, FIX, MISSION, promote)\n"))

;; ---------------------------------------------------------------------------
;; AC-003-improve-dashboard-5: hl-line-mode & semantic faces
;; ---------------------------------------------------------------------------
(defun test-ac-5-hl-line-and-faces ()
  (with-temp-buffer
    (potato-mode)
    (test-assert (bound-and-true-p hl-line-mode)
                 "AC-5: buffer-local hl-line-mode must be enabled in potato-mode")
    (test-assert (not (bound-and-true-p global-hl-line-mode))
                 "AC-5: global-hl-line-mode must stay nil"))
  (dolist (f '(potato-kind-mission potato-kind-spike potato-kind-feat potato-kind-fix
               potato-state-queued potato-state-running potato-state-investigating
               potato-state-resolved potato-state-ready potato-state-gate-failed
               potato-state-conflict potato-state-merged potato-state-closed
               potato-approved-yes potato-approved-no potato-approved-unrefined
               potato-check-ok potato-check-warn potato-check-fail
               potato-check-progress potato-check-muted
               potato-next-action potato-next-ready potato-next-warn potato-next-muted
               potato-header-repo potato-header-meta potato-header-separator
               potato-header-filter potato-header-warning potato-header-active-op
               potato-key-hint
               potato-counter-running potato-counter-ready potato-counter-failed
               potato-counter-probing potato-counter-queued potato-counter-done
               potato-tab-active potato-tab-inactive
               potato-empty-title potato-empty-hint potato-empty-key
               potato-history-header))
    (test-assert (facep f) "AC-5: face %S must be defined" f)
    (test-assert (get f 'face-defface-spec) "AC-5: face %S must have defface spec" f))
  (princ "PASS AC-003-improve-dashboard-5 (hl-line-mode and semantic faces)\n"))

;; ---------------------------------------------------------------------------
;; AC-003-improve-dashboard-6: Headers, location, tabs, adaptive key hints
;; ---------------------------------------------------------------------------
(defun test-ac-6-headers-and-adaptive-hints ()
  (let* ((potato-factory-executable test-mock-factory)
         (state-file (expand-file-name "mock-ac6.tsv" test-work-dir))
         (process-environment (append (list (concat "MOCK_STATE_FILE=" state-file)
                                            "MOCK_HAS_COMMITS=no"
                                            "MOCK_GATE_APPROVED=no")
                                      process-environment)))
    (with-temp-file state-file
      (insert "001-demo\tready\tyes\tmock-agent\t1/3\tfactory/001-demo\t\t\t-\t3/3\t85%\tDemo\tok\tfeat\t#9\n"))
    (with-temp-file (expand-file-name ".git/potato/tickets/001-demo.org" test-mock-repo)
      (insert "#+TITLE: Demo\n* Task\nhello\n"))
    (delete-other-windows)
    (potato-dashboard test-mock-repo)
    (let ((dash-buf (current-buffer)))
      ;; Dashboard header at wide width
      (cl-letf (((symbol-function 'window-width) (lambda (&rest _) 180)))
        (let ((hdr (potato--header-text)))
          (test-assert (string-match-p "mock-repo" hdr) "AC-6: repo in header")
          (test-assert (string-match-p "(main)" hdr) "AC-6: branch in header")
          (test-assert (string-match-p "mock-agent" hdr) "AC-6: agent in header")
          (test-assert (string-match-p "local" hdr) "AC-6: delivery in header")
          (test-assert (string-match-p "NO COMMITS" hdr) "AC-6: no commits warning")
          (test-assert (string-match-p "GATE UNAPPROVED" hdr) "AC-6: gate warning")
          (test-assert (string-match-p "1 ready" hdr) "AC-6: counter in header")))
      ;; Filter indicator
      (potato-cycle-filter)
      (cl-letf (((symbol-function 'window-width) (lambda (&rest _) 180)))
        (test-assert (string-match-p "\\[filter:review\\]" (potato--header-text))
                     "AC-6: filter indicator in header"))
      ;; Narrow width preserves critical repo + warning context and truncates cleanly
      (cl-letf (((symbol-function 'window-width) (lambda (&rest _) 55)))
        (let ((hdr (potato--header-text)))
          (test-assert (<= (string-width hdr) 54) "AC-6: narrow truncation")
          (test-assert (string-match-p "mock-repo" hdr) "AC-6: repo kept at narrow width")))
      ;; Open editable Ticket tab -> C-c p hints + distinct active/inactive tab faces
      (potato-open-ticket "001-demo")
      (cl-letf (((symbol-function 'window-width) (lambda (&rest _) 160)))
        (let ((ph (potato--panel-header)))
          (test-assert (string-match-p "FEAT" ph) "AC-6: kind badge in panel header")
          (test-assert (string-match-p "001-demo" ph) "AC-6: ID in panel header")
          (test-assert (string-match-p "factory/001-demo" ph) "AC-6: metadata in panel header")
          (test-assert (string-match-p "C-c p 1-5/n/p tabs" ph)
                       "AC-6: editable buffer uses C-c p 1-5/n/p tabs hint")
          (test-assert (string-match-p "C-c p d" ph) "AC-6: editable buffer uses C-c p d hint")
          (test-assert (string-match-p "C-c p q" ph) "AC-6: editable buffer uses C-c p q hint")
          (test-assert (string-match-p "C-c p 1-5" ph) "AC-6: editable buffer uses C-c p 1-5 hint")
          (let ((pos-t (string-match "\\[Ticket\\]" ph))
                (pos-l (string-match "\\[Log\\]" ph)))
            (test-assert (eq (get-text-property pos-t 'face ph) 'potato-tab-active)
                         "AC-6: active Ticket tab must use potato-tab-active")
            (test-assert (eq (get-text-property pos-l 'face ph) 'potato-tab-inactive)
                         "AC-6: inactive Log tab must use potato-tab-inactive"))))
      ;; Switch to read-only Diff tab -> q/Q/TAB/1-5 hints
      (potato-panel-diff)
      (cl-letf (((symbol-function 'window-width) (lambda (&rest _) 160)))
        (let ((ph (potato--panel-header)))
          (test-assert (string-match-p "TAB/1-5" ph) "AC-6: read-only tab uses TAB/1-5 hint")
          (test-assert (string-match-p "q dashboard" ph) "AC-6: read-only tab uses q hint")
          (test-assert (string-match-p "Q close" ph) "AC-6: read-only tab uses Q hint")
          (let ((pos-d (string-match "\\[Diff\\]" ph))
                (pos-t (string-match "\\[Ticket\\]" ph)))
            (test-assert (eq (get-text-property pos-d 'face ph) 'potato-tab-active)
                         "AC-6: active Diff tab must use potato-tab-active")
            (test-assert (eq (get-text-property pos-t 'face ph) 'potato-tab-inactive)
                         "AC-6: inactive Ticket tab must use potato-tab-inactive"))))
      ;; Interactive comint buffer -> C-c p hints even if buffer-read-only is toggled
      (require 'comint)
      (let ((cbuf (get-buffer-create "*potato-try: 001-demo*")))
        (with-current-buffer cbuf
          (comint-mode)
          (setq buffer-read-only t))
        (potato-panel-try)
        (cl-letf (((symbol-function 'window-width) (lambda (&rest _) 160)))
          (let ((ph (potato--panel-header)))
            (test-assert (string-match-p "C-c p 1-5" ph) "AC-6: comint buffer uses C-c p 1-5 hint")
            (test-assert (string-match-p "C-c p d" ph) "AC-6: comint buffer uses C-c p d hint")
            (test-assert (string-match-p "C-c p q" ph) "AC-6: comint buffer uses C-c p q hint")))
        (potato-close-panel)
        (kill-buffer cbuf))
      (kill-buffer dash-buf)))
  (princ "PASS AC-003-improve-dashboard-6 (headers, tabs, adaptive hints)\n"))

;; ---------------------------------------------------------------------------
;; AC-003-improve-dashboard-7: Live async operation indicators & timer sync
;; ---------------------------------------------------------------------------
(defun test-ac-7-live-async-ops ()
  (let* ((potato-factory-executable test-mock-factory)
         (state-file (expand-file-name "mock-ac7.tsv" test-work-dir))
         (process-environment (append (list (concat "MOCK_STATE_FILE=" state-file)
                                            "MOCK_ASYNC_SLEEP=0.4")
                                      process-environment)))
    (with-temp-file state-file
      (insert "001-demo\tqueued\tunrefined\tmock-agent\t0/3\tfactory/001-demo\t\t\t-\t-\t-\tDemo\t-\tfeat\t-\n"))
    (delete-other-windows)
    (potato-dashboard test-mock-repo)
    (let ((dash-buf (current-buffer))
          (root (potato--resolve-root test-mock-repo)))
      (test-assert (null potato--timer) "AC-3/7: idle dashboard must have no timer")
      ;; Ticket-scoped async op (refine) while status --tsv still reports queued
      (let ((proc (potato--run-async root "refine 001-demo" '("refine" "001-demo"))))
        (with-current-buffer dash-buf
          (cl-letf (((symbol-function 'window-width) (lambda (&rest _) 160)))
            (test-assert (not (string-match-p "\\[active:" (potato--header-text)))
                         "AC-015-3: header must not show active-op badge, got: %s" (potato--header-text)))
          (test-assert (string-match-p "refining" (buffer-string))
                       "AC-7: ticket row must show refining indicator")
          (test-assert (timerp potato--timer)
                       "AC-3/7: timer must be active while async op is live"))
        ;; Wait for completion
        (while (process-live-p proc)
          (accept-process-output proc 0.05))
        (sleep-for 0.1)
        (with-current-buffer dash-buf
          (cl-letf (((symbol-function 'window-width) (lambda (&rest _) 160)))
            (test-assert (not (string-match-p "\\[active:" (potato--header-text)))
                         "AC-7: header active indicator must clear on exit"))
          (test-assert (not (string-match-p "refining" (buffer-string)))
                       "AC-7: row indicator must clear on exit")
          (test-assert (null potato--timer)
                       "AC-3/7: timer must stop after async op exits")))
      ;; Repo-scoped async op (gate-draft)
      (let ((proc (potato--run-async root "gate-draft" '("gate-draft"))))
        (with-current-buffer dash-buf
          (cl-letf (((symbol-function 'window-width) (lambda (&rest _) 160)))
            (test-assert (not (string-match-p "\\[active:" (potato--header-text)))
                         "AC-015-3: header must not show active gate-draft badge"))
          (test-assert (potato--live-ops-for-root root)
                       "AC-7: live gate-draft op must be tracked"))
        (while (process-live-p proc)
          (accept-process-output proc 0.05))
        (sleep-for 0.1)
        (with-current-buffer dash-buf
          (test-assert (null (potato--live-ops-for-root root))
                       "AC-7: gate-draft live op must clear on exit")))
      (kill-buffer dash-buf)))
  (princ "PASS AC-003-improve-dashboard-7 (live async operation indicators)\n"))

;; ---------------------------------------------------------------------------
;; AC-003-improve-dashboard-8: Empty state & safe ticket commands
;; ---------------------------------------------------------------------------
(defun test-ac-8-empty-state ()
  (let* ((potato-factory-executable test-mock-factory)
         (state-file (expand-file-name "mock-ac8.tsv" test-work-dir))
         (process-environment (cons (concat "MOCK_STATE_FILE=" state-file) process-environment)))
    ;; 1. Zero tickets in repo
    (with-temp-file state-file (insert ""))
    (delete-other-windows)
    (potato-dashboard test-mock-repo)
    (let ((dash-buf (current-buffer))
          (win-before (selected-window))
          (count-before (length (window-list))))
      (test-assert (string-match-p "No tickets in this repository" (buffer-string))
                   "AC-8: empty repo must show empty-state message")
      (test-assert (string-match-p "New FEAT" (buffer-string)) "AC-8: show n FEAT hint")
      (test-assert (string-match-p "New FIX" (buffer-string)) "AC-8: show b FIX hint")
      (test-assert (string-match-p "New MISSION" (buffer-string)) "AC-8: show i MISSION hint")
      (test-assert (string-match-p "New SPIKE" (buffer-string)) "AC-8: show p SPIKE hint")
      ;; Invoking ticket-scoped commands must signal user-error cleanly
      (dolist (fn '(potato-open-ticket potato-next-step potato-run-ticket
                    potato-refine-ticket potato-toggle-approve potato-merge-ticket
                    potato-open-diff potato-open-log potato-delete-ticket
                    potato-try-ticket potato-review-ticket))
        (let ((signaled (condition-case nil
                            (progn (funcall fn) nil)
                          (user-error t))))
          (test-assert signaled "AC-8: %S on empty table must signal user-error" fn)))
      (test-assert (eq (selected-window) win-before) "AC-8: selected-window unchanged")
      (test-assert (= (length (window-list)) count-before) "AC-8: window layout unbroken")
      (test-assert (null potato--panel) "AC-8: no stale panel state")
      ;; 2. Filter matches zero tickets
      (with-temp-file state-file
        (insert "001-feat\tqueued\tyes\tmock-agent\t0/3\tfactory/001-feat\t\t\t-\t-\t-\tA feat\t-\tfeat\t-\n"))
      (potato-refresh)
      (setq potato--filter 'active)
      ;; Cycle active -> review -> mission (0 missions!)
      (potato-cycle-filter) ; review
      (potato-cycle-filter) ; mission
      (test-assert (string-match-p "No tickets match filter" (buffer-string))
                   "AC-8: empty filter must show filter empty-state")
      (test-assert (string-match-p "/" (buffer-string))
                   "AC-8: empty filter must mention / to cycle filter")
      (let ((signaled (condition-case nil
                          (progn (potato-open-ticket) nil)
                        (user-error t))))
        (test-assert signaled "AC-8: RET on empty filtered table must signal user-error"))
      (kill-buffer dash-buf)))
  (princ "PASS AC-003-improve-dashboard-8 (empty state and safe empty commands)\n"))

;; ---------------------------------------------------------------------------
;; AC-003-improve-dashboard-10: Invariants (parsing, fitting, filtering)
;; ---------------------------------------------------------------------------
(defun test-ac-10-invariants ()
  (let* ((states '("queued" "running" "investigating" "resolved" "ready"
                   "gate-failed" "conflict" "merged" "closed" "custom"))
         (kinds '("mission" "spike" "feat" "fix" "FEAT" " Fix " "" "invalid" "bug"))
         (apprs '("yes" "no" "unrefined"))
         (tsv-lines nil))
    (dotimes (i 120)
      (let ((id (format "%03d-item-%d" i i))
            (st (nth (mod i (length states)) states))
            (ap (nth (mod i (length apprs)) apprs))
            (kd (nth (mod i (length kinds)) kinds))
            (title (concat (make-string (+ 5 (mod (* i 7) 70)) ?x) " ✓ título")))
        (if (zerop (mod i 3))
            ;; 9-column legacy format
            (push (format "%s\t%s\t%s\tagent\t0/3\tbr/%s\t\t0/3\t%s" id st ap id title)
                  tsv-lines)
          ;; 12-to-15 column format
          (if (zerop (mod i 5))
              ;; exactly 12 columns
              (push (format "%s\t%s\t%s\tagent\t1/3\tbr/%s\tsid\tprog\t-\t3/3\t80%%\t%s"
                            id st ap id title)
                    tsv-lines)
            ;; 15 columns with arbitrary kind & pr
            (push (format "%s\t%s\t%s\tagent\t1/3\tbr/%s\tsid\tprog\t-\t3/3\t80%%\t%s\tneed\t%s\t#%d"
                          id st ap id title kd i)
                  tsv-lines)))))
    (let ((items (potato-parse-status (string-join (nreverse tsv-lines) "\n"))))
      (test-assert (= (length items) 120) "AC-10: parsed all 120 rows")
      ;; Invariant 1: :kind always in ("mission" "spike" "feat" "fix")
      (dolist (it items)
        (test-assert (member (plist-get it :kind) '("mission" "spike" "feat" "fix"))
                     "AC-10: invalid kind %S" (plist-get it :kind)))
      ;; Invariant 2: potato--fit-row caps every non-final column width & preserves face
      (with-temp-buffer
        (potato-mode)
        (dolist (widths '((7 14 44 20 0) (1 2 5 3 0) (4 6 10 8 0)))
          (setq tabulated-list-format
                (vector (list "Type" (nth 0 widths) t)
                        (list "Phase" (nth 1 widths) t)
                        (list "Title" (nth 2 widths) t)
                        (list "Check" (nth 3 widths) nil)
                        (list "Next" (nth 4 widths) nil)))
          (dolist (it (seq-take items 30))
            (let* ((row (vector (potato--kind-badge (plist-get it :kind))
                                (potato--phase-cell it)
                                (propertize (plist-get it :title) 'face 'bold)
                                (potato--check-cell it)
                                (potato--next-cell it)))
                   (orig-faces (list (get-text-property 0 'face (aref row 0))
                                     (get-text-property 0 'face (aref row 1))
                                     (get-text-property 0 'face (aref row 2))
                                     (get-text-property 0 'face (aref row 3))))
                   (fitted (potato--fit-row row)))
              (dotimes (c 4)
                (let ((w (nth 1 (aref tabulated-list-format c)))
                      (cell (aref fitted c)))
                  (test-assert (<= (string-width cell) w)
                               "AC-10: col %d width %d > %d (%S)" c (string-width cell) w cell)
                  (when (> (length cell) 0)
                    (test-assert (equal (get-text-property 0 'face cell) (nth c orig-faces))
                                 "AC-10: col %d lost face property" c))))))))
      ;; Invariant 3: filter superset & exact disjoint kind partition
      (with-temp-buffer
        (potato-mode)
        (let* ((f-all (let ((potato--filter 'all)) (potato--filtered-items items)))
               (f-active (let ((potato--filter 'active)) (potato--filtered-items items)))
               (f-review (let ((potato--filter 'review)) (potato--filtered-items items)))
               (f-m (let ((potato--filter 'mission)) (potato--filtered-items items)))
               (f-s (let ((potato--filter 'spike)) (potato--filtered-items items)))
               (f-fe (let ((potato--filter 'feat)) (potato--filtered-items items)))
               (f-fi (let ((potato--filter 'fix)) (potato--filtered-items items)))
               (ids (lambda (xs) (mapcar (lambda (x) (plist-get x :id)) xs)))
               (all-ids (funcall ids f-all)))
          (dolist (sub (list f-active f-review f-m f-s f-fe f-fi))
            (dolist (id (funcall ids sub))
              (test-assert (member id all-ids) "AC-10: 'all must be superset")))
          ;; Pairwise disjoint
          (let ((parts (list f-m f-s f-fe f-fi)))
            (dotimes (a 4)
              (dotimes (b 4)
                (when (< a b)
                  (test-assert (null (seq-intersection (funcall ids (nth a parts))
                                                       (funcall ids (nth b parts))))
                               "AC-10: kind filters must be disjoint"))))
            ;; Exact union equals 'all
            (let ((union-ids (apply #'append (mapcar ids parts))))
              (test-assert (= (length union-ids) (length all-ids))
                           "AC-10: kind partition total %d != all %d"
                           (length union-ids) (length all-ids))
              (test-assert (equal (sort (copy-sequence union-ids) #'string<)
                                  (sort (copy-sequence all-ids) #'string<))
                           "AC-10: kind partition must exactly equal 'all"))))
        ;; Invariant 4: in default 'active view, active rows and closed/merged history
        ;; rows form a disjoint exact partition of all tickets; 0 history rows when
        ;; collapsed, and every history ticket shown exactly once when expanded.
        (let* ((potato--filter 'active)
               (potato--history-expanded nil)
               (entries-collapsed (potato--entries-from-items items))
               (ids-collapsed (cl-remove-if-not #'stringp (mapcar #'car entries-collapsed)))
               (hist-items (potato--history-items items))
               (hist-ids (mapcar (lambda (x) (plist-get x :id)) hist-items))
               (active-items (potato--filtered-items items))
               (active-ids (mapcar (lambda (x) (plist-get x :id)) active-items)))
          (test-assert (null (seq-intersection active-ids hist-ids))
                       "AC-10: active and history subsets must be disjoint")
          (test-assert (equal (sort (append (copy-sequence active-ids) (copy-sequence hist-ids)) #'string<)
                              (sort (mapcar (lambda (x) (plist-get x :id)) items) #'string<))
                       "AC-10: active + history must exactly partition all tickets")
          (test-assert (null (seq-intersection ids-collapsed hist-ids))
                       "AC-10: collapsed active view must show 0 merged/closed rows")
          (test-assert (memq potato--history-row-id (mapcar #'car entries-collapsed))
                       "AC-10: collapsed active view must include history header row")
          (let* ((potato--history-expanded t)
                 (entries-expanded (potato--entries-from-items items))
                 (ids-expanded (cl-remove-if-not #'stringp (mapcar #'car entries-expanded))))
            (test-assert (= (length ids-expanded) (length items))
                         "AC-10: expanded active view must show every ticket exactly once")
            (test-assert (equal (sort (copy-sequence ids-expanded) #'string<)
                                (sort (mapcar (lambda (x) (plist-get x :id)) items) #'string<))
                         "AC-10: expanded active view ticket IDs must match all tickets"))))))
  (princ "PASS AC-003-improve-dashboard-10 (parsing, column fitting, filtering & history invariants)\n"))

;; ---------------------------------------------------------------------------
;; AC-003-improve-dashboard-11: Header cache consistency & non-intrusive refresh
;; ---------------------------------------------------------------------------
(defun test-ac-11-header-cache-and-non-intrusive-refresh ()
  (let* ((potato-factory-executable test-mock-factory)
         (state-file (expand-file-name "mock-ac11.tsv" test-work-dir))
         (process-environment (append (list (concat "MOCK_STATE_FILE=" state-file)
                                            "MOCK_ASYNC_SLEEP=0.25")
                                      process-environment)))
    (with-temp-file state-file
      (insert "001-demo\tqueued\tyes\tmock-agent\t0/3\tfactory/001-demo\t\t\t-\t2/2\t-\tDemo\t-\tfeat\t-\n"))
    (with-temp-file (expand-file-name ".git/potato/tickets/001-demo.org" test-mock-repo)
      (insert "#+TITLE: Demo\n"))
    (delete-other-windows)
    (potato-dashboard test-mock-repo)
    (let ((dash-buf (current-buffer))
          (root (potato--resolve-root test-mock-repo)))
      (cl-flet ((check-dash-header (w label)
                  (with-current-buffer dash-buf
                    (cl-letf (((symbol-function 'window-width) (lambda (&rest _) w)))
                      (let* ((cached (potato--header-text))
                             (fresh (potato--render-header-text w))
                             (render-calls 0)
                             (orig-render (symbol-function 'potato--render-header-text)))
                        (test-assert (equal-including-properties cached fresh)
                                     "AC-11 dash cache mismatch (%s w=%d)" label w)
                        (test-assert (<= (string-width cached) (max 10 (1- w)))
                                     "AC-11 dash width exceeded (%s w=%d)" label w)
                        ;; Second call must hit cache (0 render calls)
                        (cl-letf (((symbol-function 'potato--render-header-text)
                                   (lambda (&rest args)
                                     (setq render-calls (1+ render-calls))
                                     (apply orig-render args))))
                          (test-assert (eq (potato--header-text) cached)
                                       "AC-11 dash cache must return eq string on hit")
                          (test-assert (= render-calls 0)
                                       "AC-11 dash cache hit must not call render"))))))
                (check-panel-header (w label)
                  (cl-letf (((symbol-function 'window-width) (lambda (&rest _) w)))
                    (let* ((cached (potato--panel-header))
                           (fresh (potato--render-panel-header w))
                           (render-calls 0)
                           (orig-render (symbol-function 'potato--render-panel-header)))
                      (test-assert (equal-including-properties cached fresh)
                                   "AC-11 panel cache mismatch (%s w=%d)" label w)
                      (test-assert (<= (string-width cached) (max 10 (1- w)))
                                   "AC-11 panel width exceeded (%s w=%d)" label w)
                      (cl-letf (((symbol-function 'potato--render-panel-header)
                                 (lambda (&rest args)
                                   (setq render-calls (1+ render-calls))
                                   (apply orig-render args))))
                        (test-assert (eq (potato--panel-header) cached)
                                     "AC-11 panel cache must return eq string on hit")
                        (test-assert (= render-calls 0)
                                     "AC-11 panel cache hit must not call render"))))))
        ;; Sequence of dashboard transitions across widths
        (dolist (w '(30 60 80 140))
          (check-dash-header w "initial"))
        (with-current-buffer dash-buf (potato-cycle-filter))
        (dolist (w '(40 80 140))
          (check-dash-header w "after-filter"))
        ;; Adoption change & collapsed-history toggle transitions
        (with-current-buffer dash-buf
          (setq potato--filter 'active)
          (setq potato--adopted nil)
          (dolist (w '(44 80 140))
            (check-dash-header w "after-unadopted"))
          (setq potato--adopted t)
          (setq potato--history-expanded t)
          (dolist (w '(40 80 140))
            (check-dash-header w "after-history-expand"))
          (setq potato--history-expanded nil)
          (check-dash-header 140 "after-history-collapse"))
        ;; Panel transitions: open ticket, toggle read-only, switch tabs, widths
        (with-current-buffer dash-buf (potato-open-ticket "001-demo"))
        (dolist (w '(35 80 150))
          (check-panel-header w "ticket-editable"))
        (setq buffer-read-only t)
        (dolist (w '(35 80 150))
          (check-panel-header w "ticket-readonly-toggle"))
        (setq buffer-read-only nil)
        (check-panel-header 120 "ticket-editable-again")
        (dolist (tab-fn '(potato-panel-log potato-panel-diff potato-panel-try potato-panel-review potato-panel-ticket))
          (funcall tab-fn)
          (dolist (w '(40 80 150))
            (check-panel-header w (format "tab-%S" tab-fn))))
        ;; Async process start & exit transition
        (let ((proc (potato--run-async root "review 001-demo" '("review" "001-demo"))))
          (check-dash-header 140 "async-start")
          (check-panel-header 140 "async-start-panel")
          (while (process-live-p proc)
            (accept-process-output proc 0.05))
          (sleep-for 0.1)
          (check-dash-header 140 "async-exit")
          (check-panel-header 140 "async-exit-panel"))
        ;; Non-intrusive background refresh: focus stays on panel window AND on user buffer
        (let ((panel-w (selected-window))
              (panel-b (window-buffer (selected-window))))
          (with-temp-file state-file
            (insert "001-demo\tready\tyes\tmock-agent\t1/3\tfactory/001-demo\t\t\t-\t2/2\t-\tDemo updated\tok\tfeat\t-\n"))
          (potato--async-refresh dash-buf)
          (let ((rproc (buffer-local-value 'potato--refresh-proc dash-buf)))
            (when (processp rproc)
              (while (process-live-p rproc)
                (accept-process-output rproc 0.05))))
          (sleep-for 0.05)
          (test-assert (eq (selected-window) panel-w)
                       "AC-11: async refresh must not steal focus from panel window")
          (test-assert (eq (window-buffer (selected-window)) panel-b)
                       "AC-11: async refresh must not change selected buffer")
          ;; Also test direct potato--apply-refresh with new payload while focused in a user buffer
          (let* ((user-buf (get-buffer-create "*user-work*"))
                 (user-w (selected-window)))
            (set-window-buffer user-w user-buf)
            (potato--apply-refresh
             dash-buf
             "001-demo\tmerged\tyes\tmock-agent\t1/3\tfactory/001-demo\t\t\t-\t2/2\t-\tDemo merged\tok\tfeat\t#1\n@@POTATO@@\nmock-repo\tmain\t/tmp\tyes\tlocal\n@@POTATO@@\nyes\n@@POTATO@@\nmock-agent\n")
            (test-assert (eq (selected-window) user-w)
                         "AC-11: apply-refresh must never change selected-window")
            (test-assert (eq (window-buffer (selected-window)) user-buf)
                         "AC-11: apply-refresh must never steal user buffer")
            (kill-buffer user-buf))))
      (potato-close-panel)
      (kill-buffer dash-buf)))
  (princ "PASS AC-003-improve-dashboard-11 (header cache consistency & non-intrusive refresh)\n"))

;; ---------------------------------------------------------------------------
;; AC-003-improve-dashboard-2(c) & AC-003-improve-dashboard-12:
;; Cleanup of timers and window-buffer-change-functions on kill-buffer
;; ---------------------------------------------------------------------------
(defun test-ac-2c-and-12-kill-buffer-cleanup ()
  (let ((b1 (generate-new-buffer "*potato: cleanup-1*"))
        (b2 (generate-new-buffer "*potato: cleanup-2*"))
        t1 t2 tf)
    (with-current-buffer b1
      (potato-mode)
      (setq t1 (run-with-timer 60 60 #'ignore))
      (setq potato--timer t1))
    (with-current-buffer b2
      (potato-mode)
      (setq t2 (run-with-timer 60 60 #'ignore))
      (setq potato--timer t2))
    (setq tf (run-with-idle-timer 60 nil #'ignore))
    (setq potato--follow-timer tf)
    (test-assert (memq #'potato--on-window-change window-buffer-change-functions)
                 "AC-2c: hook must be registered while dashboards exist")
    ;; Kill first buffer: its timer and follow-timer cancelled, hook stays for b2
    (kill-buffer b1)
    (test-assert (not (memq t1 timer-list)) "AC-2c: b1 potato--timer must be cancelled")
    (test-assert (null potato--follow-timer) "AC-2c: potato--follow-timer must be cleared")
    (test-assert (not (memq tf timer-idle-list)) "AC-2c: follow timer must be cancelled")
    (test-assert (memq #'potato--on-window-change window-buffer-change-functions)
                 "AC-2c: hook must stay while b2 is still alive")
    ;; Kill last dashboard buffer: t2 cancelled AND global hook removed!
    (kill-buffer b2)
    (test-assert (not (memq t2 timer-list)) "AC-2c: b2 potato--timer must be cancelled")
    (test-assert (not (memq #'potato--on-window-change window-buffer-change-functions))
                 "AC-2c: hook must be removed when last potato-mode buffer is killed"))
  (princ "PASS AC-003-improve-dashboard-2c & AC-003-improve-dashboard-12 (hook & timer cleanup)\n"))

;; ---------------------------------------------------------------------------
;; AC-003-improve-dashboard-13: Collapsible closed/merged history section
;; ---------------------------------------------------------------------------
(defun test-ac-13-collapsible-history ()
  (let* ((potato-factory-executable test-mock-factory)
         (state-file (expand-file-name "mock-ac13.tsv" test-work-dir))
         (process-environment (cons (concat "MOCK_STATE_FILE=" state-file) process-environment)))
    (with-temp-file state-file
      (insert
       "001-active\tqueued\tyes\tmock-agent\t0/3\tfactory/001-active\t\t\t-\t-\t-\tActive feat\t-\tfeat\t-\n"
       "002-merged\tmerged\tyes\tmock-agent\t1/3\tfactory/002-merged\t\t\t-\t2/2\t-\tOld merged feat\t-\tfeat\t#12\n"
       "003-closed\tclosed\tno\tmock-agent\t1/3\tfactory/003-closed\t\t\t-\t-\t-\tOld closed mission\t-\tmission\t-\n"))
    (with-temp-file (expand-file-name ".git/potato/tickets/001-active.org" test-mock-repo)
      (insert "#+TITLE: Active feat\n* Task\nActive.\n"))
    (delete-other-windows)
    (potato-dashboard test-mock-repo)
    (let ((dash-buf (current-buffer)))
      ;; Collapsed by default
      (test-assert (eq potato--filter 'active) "AC-13: default filter is active")
      (test-assert (null potato--history-expanded) "AC-13: history collapsed by default")
      (let ((row-ids (mapcar #'car tabulated-list-entries)))
        (test-assert (member "001-active" row-ids) "AC-13: active ticket visible")
        (test-assert (memq potato--history-row-id row-ids) "AC-13: history header row present")
        (test-assert (not (member "002-merged" row-ids)) "AC-13: merged hidden when collapsed")
        (test-assert (not (member "003-closed" row-ids)) "AC-13: closed hidden when collapsed"))
      ;; Header row text has count (2), ▸ glyph, and potato-history-header face
      (let ((hdr-entry (assq potato--history-row-id tabulated-list-entries)))
        (test-assert (string-match-p "▸" (aref (cadr hdr-entry) 0)) "AC-13: collapsed glyph ▸")
        (test-assert (string-match-p "(2)" (aref (cadr hdr-entry) 2)) "AC-13: count (2) shown")
        (test-assert (eq (get-text-property 0 'face (aref (cadr hdr-entry) 2))
                         'potato-history-header)
                     "AC-13: header row uses potato-history-header face"))
      ;; Move point to the history header row
      (test-assert (potato--goto-ticket potato--history-row-id) "AC-13: navigate to header row")
      ;; Toggle via RET (potato-open-ticket) -> expands in place, keeps point on header row
      (potato-open-ticket)
      (test-assert potato--history-expanded "AC-13: RET expands history")
      (test-assert (eq (tabulated-list-get-id) potato--history-row-id)
                   "AC-13: point stays on header row after RET expand")
      (let ((row-ids (mapcar #'car tabulated-list-entries))
            (hdr-entry (assq potato--history-row-id tabulated-list-entries)))
        (test-assert (member "002-merged" row-ids) "AC-13: merged visible when expanded")
        (test-assert (member "003-closed" row-ids) "AC-13: closed visible when expanded")
        (test-assert (string-match-p "▾" (aref (cadr hdr-entry) 0)) "AC-13: expanded glyph ▾"))
      ;; State preserved across potato-refresh and potato--async-refresh
      (with-temp-file state-file
        (insert
         "001-active\tready\tyes\tmock-agent\t1/3\tfactory/001-active\t\t\t-\t-\t-\tActive feat\t-\tfeat\t-\n"
         "002-merged\tmerged\tyes\tmock-agent\t1/3\tfactory/002-merged\t\t\t-\t2/2\t-\tOld merged feat\t-\tfeat\t#12\n"
         "003-closed\tclosed\tno\tmock-agent\t1/3\tfactory/003-closed\t\t\t-\t-\t-\tOld closed mission\t-\tmission\t-\n"))
      (potato-refresh)
      (test-assert potato--history-expanded "AC-13: expanded preserved across potato-refresh")
      (test-assert (member "002-merged" (mapcar #'car tabulated-list-entries))
                   "AC-13: expanded rows remain after potato-refresh")
      (test-assert (eq (tabulated-list-get-id) potato--history-row-id)
                   "AC-13: point stays on header row after refresh")
      (potato--async-refresh dash-buf)
      (let ((rproc (buffer-local-value 'potato--refresh-proc dash-buf)))
        (when (processp rproc)
          (while (process-live-p rproc) (accept-process-output rproc 0.05))))
      (test-assert potato--history-expanded "AC-13: expanded preserved across async refresh")
      ;; Toggle via TAB (potato-toggle-history) -> collapses, then SPC (potato-next-step) -> expands
      (potato-toggle-history)
      (test-assert (not potato--history-expanded) "AC-13: TAB collapses history")
      (test-assert (eq (tabulated-list-get-id) potato--history-row-id)
                   "AC-13: point stays on header row after TAB collapse")
      (potato-next-step)
      (test-assert potato--history-expanded "AC-13: SPC expands history")
      (test-assert (eq (tabulated-list-get-id) potato--history-row-id)
                   "AC-13: point stays on header row after SPC expand")
      ;; Follow mode landing on header row must NEVER load a fake ticket into panel
      (potato-open-ticket "001-active")
      (potato-panel-to-dashboard)
      (let ((panel-before (copy-sequence potato--panel)))
        (test-assert (potato--goto-ticket potato--history-row-id) "AC-13: move to header for follow test")
        (let ((potato-follow-point t))
          (potato--follow-post-command)
          (potato--follow-apply dash-buf))
        (test-assert (equal potato--panel panel-before)
                     "AC-13: follow-point on header row must not alter panel"))
      ;; Ticket-only actions on header row must signal clean user-error
      (test-assert (potato--goto-ticket potato--history-row-id) "AC-13: ensure on header row")
      (dolist (fn '(potato-run-ticket potato-refine-ticket potato-toggle-approve
                    potato-merge-ticket potato-open-diff potato-open-log
                    potato-delete-ticket potato-try-ticket potato-review-ticket
                    potato-promote-ticket potato-close-ticket potato-learn-from-ticket))
        (let ((signaled (condition-case nil
                            (progn (funcall fn) nil)
                          (user-error t))))
          (test-assert signaled "AC-13: %S on history header row must signal user-error" fn)))
      (potato-close-panel)
      (kill-buffer dash-buf)))
  (princ "PASS AC-003-improve-dashboard-13 (collapsible closed/merged history section)\n"))

;; ---------------------------------------------------------------------------
;; AC-003-improve-dashboard-14: Edit and re-execute actions on merged/closed tickets
;; ---------------------------------------------------------------------------
(defun test-ac-14-edit-and-rerun-history ()
  (let* ((rerun-repo (expand-file-name "rerun-repo" test-work-dir))
         (fake-agent (expand-file-name "rerun-agent.sh" test-work-dir))
         (potato-factory-executable test-real-factory)
         (potato-agent "testagent"))
    ;; Create a tiny mock agent handling refine, run, review, and learn
    (with-temp-file fake-agent
      (insert "#!/usr/bin/env bash\n"
              "set -euo pipefail\n"
              "case \"${MODE:-run}\" in\n"
              "  refine)\n"
              "    printf -- '- [ ] [AC-RERUN-1] Ensure marker.txt exists and passes gate\\n'\n"
              "    ;;\n"
              "  review)\n"
              "    printf '# Review\\nVerdict: PASS\\n'\n"
              "    ;;\n"
              "  learn)\n"
              "    printf '#!/usr/bin/env bash\\nexit 0\\n'\n"
              "    ;;\n"
              "  *)\n"
              "    mkdir -p \"$WORKTREE/test\"\n"
              "    printf '# AC-RERUN-1 AC-RERUN-2\\necho ok\\n' > \"$WORKTREE/test/test_marker.sh\"\n"
              "    printf 'updated-%s\\n' \"$(date +%s%N)\" >> \"$WORKTREE/marker.txt\"\n"
              "    git -C \"$WORKTREE\" add marker.txt test/test_marker.sh\n"
              "    git -C \"$WORKTREE\" commit -q -m \"agent update $TICKET_ID\"\n"
              "    ;;\n"
              "esac\n"))
    (set-file-modes fake-agent #o755)
    ;; Initialize an isolated git repo with simple passing gate and mock agent
    (make-directory rerun-repo t)
    (call-process "git" nil nil nil "-C" rerun-repo "init" "-q" "-b" "main")
    (call-process "git" nil nil nil "-C" rerun-repo "config" "user.email" "test@example.com")
    (call-process "git" nil nil nil "-C" rerun-repo "config" "user.name" "Test User")
    (with-temp-file (expand-file-name "README.md" rerun-repo)
      (insert "init\n"))
    (call-process "git" nil nil nil "-C" rerun-repo "add" "README.md")
    (call-process "git" nil nil nil "-C" rerun-repo "commit" "-q" "-m" "initial")
    (potato--call-sync nil "adopt" rerun-repo "--check" "true")
    (let ((pdir (string-trim (potato--call-sync rerun-repo "potato-dir"))))
      (with-temp-file (expand-file-name "agents.conf" pdir)
        (insert (format "testagent|%s\n" fake-agent)))
      (with-temp-file (expand-file-name "profiles.conf" pdir)
        (insert "testagent|generic|.agent/skills|-|plain|-\n"))
      (potato--call-sync rerun-repo "approve-gate")
      ;; Create FEAT ticket 001, refine/approve, run, and merge it so state=merged
      (let* ((out1 (string-trim (potato--call-sync rerun-repo "new" "--kind" "feat" "First feature")))
             (tf1 (car (last (split-string out1 "\n" t))))
             (id1 (file-name-base tf1))
             (out2 (string-trim (potato--call-sync rerun-repo "new" "--kind" "feat" "Closed feature")))
             (tf2 (car (last (split-string out2 "\n" t))))
             (id2 (file-name-base tf2)))
        (with-temp-buffer
          (insert-file-contents tf1)
          (goto-char (point-max))
          (insert "\n* Acceptance criteria\n- [ ] [AC-RERUN-1] Initial criterion\n")
          (write-region (point-min) (point-max) tf1 nil 'silent))
        (potato--call-sync rerun-repo "approve" id1)
        (potato--call-sync rerun-repo "run" id1 "--agent" "testagent")
        (potato--call-sync rerun-repo "merge" id1 "--untried")
        ;; Prepare and close ticket 002
        (with-temp-buffer
          (insert-file-contents tf2)
          (goto-char (point-max))
          (insert "\n* Acceptance criteria\n- [ ] [AC-RERUN-2] Closed criterion\n")
          (write-region (point-min) (point-max) tf2 nil 'silent))
        (potato--call-sync rerun-repo "approve" id2)
        (potato--call-sync rerun-repo "close" id2)

        ;; Open dashboard, expand history, open merged ticket with RET (editable & focused)
        (delete-other-windows)
        (potato-dashboard rerun-repo)
        (let ((dash-buf (current-buffer)))
          (test-assert (potato--goto-ticket potato--history-row-id) "AC-14: find history header")
          (potato-toggle-history)
          (test-assert (potato--goto-ticket id1) "AC-14: locate merged ticket in expanded history")
          (potato-open-ticket)
          (let ((pw (potato--panel-window)))
            (test-assert (eq (selected-window) pw) "AC-14: RET focuses editable merged ticket")
            (test-assert (not buffer-read-only) "AC-14: merged ticket buffer is editable")
            ;; Edit acceptance criteria on the merged ticket!
            (goto-char (point-max))
            (insert "- [ ] [AC-RERUN-1B] Fix flawed loop edge case\n")
            (save-buffer))

          ;; Verify BOTH status-tsv.py AND bash fallback (POTATO_SLOW_STATUS=1) report approved="no"!
          (let* ((fast-raw (potato--call-sync rerun-repo "status" "--tsv"))
                 (fast-item (seq-find (lambda (it) (equal (plist-get it :id) id1))
                                      (potato-parse-status fast-raw)))
                 (slow-raw (let ((process-environment (cons "POTATO_SLOW_STATUS=1" process-environment)))
                             (potato--call-sync rerun-repo "status" "--tsv")))
                 (slow-item (seq-find (lambda (it) (equal (plist-get it :id) id1))
                                      (potato-parse-status slow-raw))))
            (test-assert (equal (plist-get fast-item :state) "merged") "AC-14: state still merged")
            (test-assert (equal (plist-get fast-item :approved) "no")
                         "AC-14: status-tsv.py must report approved=no after editing merged ticket, got %S"
                         (plist-get fast-item :approved))
            (test-assert (equal (plist-get slow-item :approved) "no")
                         "AC-14: bash status fallback must report approved=no after editing merged ticket, got %S"
                         (plist-get slow-item :approved)))

          ;; Return to dashboard, test d (diff), l (log), v (review), L (learn), c (refine), a (approve)
          (potato-panel-to-dashboard)
          (potato-refresh)
          (test-assert (potato--goto-ticket id1) "AC-14: point on merged ticket")
          ;; d: diff on merged ticket shows merge commit diff
          (potato-open-diff)
          (test-assert (eq (nth 2 potato--panel) 'diff) "AC-14: d opens Diff tab on merged ticket")
          ;; l: log on merged ticket opens Log tab
          (potato-open-log)
          (test-assert (eq (nth 2 potato--panel) 'log) "AC-14: l opens Log tab on merged ticket")
          ;; v: review on merged ticket (uses merge commit even after branch deletion!)
          (let ((rproc (potato-review-ticket)))
            (when (processp rproc)
              (while (process-live-p rproc) (accept-process-output rproc 0.05)))
            (sleep-for 0.1))
          (test-assert (file-exists-p (expand-file-name (format "reviews/%s-testagent.md" id1) pdir))
                       "AC-14: v creates review report on merged ticket")
          ;; L: learn on merged ticket
          (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "forbid bad pattern"))
                    ((symbol-function 'completing-read) (lambda (&rest _) "rule")))
            (let ((lproc (potato-learn-from-ticket)))
              (when (processp lproc)
                (while (process-live-p lproc) (accept-process-output lproc 0.05)))
              (sleep-for 0.1)))
          ;; c: refine on merged ticket updates proposed criteria and sets approved=no
          (let ((cproc (potato-refine-ticket id1)))
            (when (processp cproc)
              (while (process-live-p cproc) (accept-process-output cproc 0.05)))
            (sleep-for 0.1))
          (potato-refresh)
          (test-assert (equal (plist-get (potato--find-item id1) :approved) "no")
                       "AC-14: refine on merged ticket sets approved=no")
          ;; a: approve on merged ticket sets approved=yes (decline immediate run)
          (test-assert (potato--goto-ticket id1) "AC-14: point on merged ticket for approve")
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
            (potato-toggle-approve))
          (test-assert (equal (plist-get (potato--find-item id1) :approved) "yes")
                       "AC-14: a approves merged ticket criteria")

          ;; r: declining confirmation cancels cleanly without running
          (test-assert (potato--goto-ticket id1) "AC-14: point on merged ticket for declined rerun")
          (let ((cancelled (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
                             (condition-case nil
                                 (progn (potato-run-ticket) nil)
                               (user-error t)))))
            (test-assert cancelled "AC-14: declining rerun confirmation aborts cleanly")
            (test-assert (equal (plist-get (potato--find-item id1) :state) "merged")
                         "AC-14: state remains merged when rerun declined"))

          ;; r: confirming rerun creates fresh worktree from HEAD and transitions merged -> ready
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
            (potato-run-ticket))
          (let ((proc (potato--ticket-process rerun-repo id1)))
            (when (processp proc)
              (while (process-live-p proc) (accept-process-output proc 0.05)))
            (sleep-for 0.1))
          (potato-refresh)
          (test-assert (equal (plist-get (potato--find-item id1) :state) "ready")
                       "AC-14: re-running merged ticket transitions to ready, got %S"
                       (plist-get (potato--find-item id1) :state))
          (test-assert (file-directory-p (expand-file-name (format "worktrees/%s" id1) pdir))
                       "AC-14: fresh worktree created for re-run merged ticket")

          ;; r on closed ticket: confirming rerun transitions closed -> ready
          (test-assert (potato--goto-ticket id2) "AC-14: point on closed ticket for rerun")
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
            (potato-run-ticket))
          (let ((proc (potato--ticket-process rerun-repo id2)))
            (when (processp proc)
              (while (process-live-p proc) (accept-process-output proc 0.05)))
            (sleep-for 0.1))
          (potato-refresh)
          (test-assert (equal (plist-get (potato--find-item id2) :state) "ready")
                       "AC-14: re-running closed ticket transitions to ready, got %S"
                       (plist-get (potato--find-item id2) :state))
          (potato-close-panel)
          (kill-buffer dash-buf)))))
  (princ "PASS AC-003-improve-dashboard-14 (edit & re-run merged/closed tickets)\n"))

;; ---------------------------------------------------------------------------
;; AC-012-dsahboard-improve-1..8:
;; State-grouped dashboard sections, divider rules, OLD section split,
;; TAB/S-TAB section navigation without uncollapsing OLD, safe divider actions.
;; ---------------------------------------------------------------------------
(defun test-ac-012-state-sections-and-tab-nav ()
  ;; AC-012-dsahboard-improve-1 & AC-012-dsahboard-improve-8:
  ;; Verify new section faces are defined with defface specs.
  (dolist (f '(potato-section-header potato-section-rule potato-history-header))
    (test-assert (facep f) "AC-012-dsahboard-improve-1: face %S must be defined" f)
    (test-assert (get f 'face-defface-spec)
                 "AC-012-dsahboard-improve-1: face %S must have defface spec" f))
  (let* ((potato-factory-executable test-mock-factory)
         (state-file (expand-file-name "mock-ac012.tsv" test-work-dir))
         (process-environment (cons (concat "MOCK_STATE_FILE=" state-file) process-environment)))
    ;; Mix tickets in intentionally scrambled order across all 4 active groups + OLD
    (with-temp-file state-file
      (insert
       "010-merged\tmerged\tyes\tmock-agent\t1/3\tfactory/010-merged\t\t\t-\t2/2\t-\tMerged old\t-\tfeat\t#10\n"
       "004-queued-ok\tqueued\tyes\tmock-agent\t0/3\tfactory/004-queued-ok\t\t\t-\t-\t-\tQueued approved\t-\tfeat\t-\n"
       "003-ready\tready\tyes\tmock-agent\t1/3\tfactory/003-ready\t\t\t-\t3/3\t-\tReady to merge\tok\tfeat\t-\n"
       "002-running\trunning\tyes\tmock-agent\t1/3\tfactory/002-running\t\t\t-\t-\t-\tRunning now\t-\tfix\t-\n"
       "001-check\tqueued\tno\tmock-agent\t0/3\tfactory/001-check\t\t\t-\t-\t-\tNeeds criteria check\t-\tfeat\t-\n"
       "005-failed\tgate-failed\tyes\tmock-agent\t1/3\tfactory/005-failed\t\t\t-\t1/3\t-\tGate failed\t-\tfix\t-\n"
       "006-invest\tinvestigating\tyes\tmock-agent\t0/3\tfactory/006-invest\t\t\t-\t-\t-\tInvestigating bug\t-\tmission\t-\n"
       "007-resolved\tresolved\tyes\tmock-agent\t1/3\tfactory/007-resolved\t\t\t-\t-\t-\tResolved mission\t-\tmission\t-\n"
       "011-closed\tclosed\tyes\tmock-agent\t0/3\tfactory/011-closed\t\t\t-\t-\t-\tClosed old\t-\tmission\t-\n"))
    (delete-other-windows)
    (potato-dashboard test-mock-repo)
    (let ((dash-buf (current-buffer)))
      ;; AC-012-dsahboard-improve-2: deterministic ordering:
      ;; attention -> running -> ready -> other -> OLD
      (let ((row-ids (mapcar #'car tabulated-list-entries)))
        (test-assert (equal row-ids
                            '(potato--section-attention "001-check" "005-failed"
                              potato--section-running   "002-running" "006-invest"
                              potato--section-ready     "003-ready"
                              potato--section-other     "004-queued-ok" "007-resolved"
                              potato--history-section))
                     "AC-012-dsahboard-improve-2: unexpected grouped row order: %S" row-ids))
      ;; AC-012-dsahboard-improve-1: clean section headers without ASCII/box-drawing dash clutter,
      ;; styled with full-width section faces & distinct OLD header bar.
      (let ((att-entry (assq 'potato--section-attention tabulated-list-entries))
            (old-entry (assq potato--history-row-id tabulated-list-entries)))
        (dotimes (i (length (cadr att-entry)))
          (test-assert (not (string-match-p "[─═]" (aref (cadr att-entry) i)))
                       "AC-012-dsahboard-improve-1: active section col %d must not contain dash rules" i))
        (dotimes (i (length (cadr old-entry)))
          (test-assert (not (string-match-p "[─═]" (aref (cadr old-entry) i)))
                       "AC-012-dsahboard-improve-1: OLD section col %d must not contain dash rules" i))
        (test-assert (eq (get-text-property 0 'face (aref (cadr att-entry) 0))
                         'potato-section-header)
                     "AC-012-dsahboard-improve-1: active section uses potato-section-header")
        (test-assert (eq (get-text-property 0 'face (aref (cadr old-entry) 0))
                         'potato-history-header)
                     "AC-012-dsahboard-improve-1: OLD section uses potato-history-header")
        (test-assert (potato--goto-ticket 'potato--section-attention)
                     "AC-012-dsahboard-improve-1: goto attention header")
        (test-assert (let ((f (get-text-property (line-end-position) 'face)))
                       (or (eq f 'potato-section-rule)
                           (and (listp f) (memq 'potato-section-rule f))))
                     "AC-012-dsahboard-improve-1: active section row styled full-width")
        (test-assert (potato--goto-ticket potato--history-row-id)
                     "AC-012-dsahboard-improve-1: goto OLD header")
        (test-assert (let ((f (get-text-property (line-end-position) 'face)))
                       (or (eq f 'potato-history-header)
                           (and (listp f) (memq 'potato-history-header f))))
                     "AC-012-dsahboard-improve-1: OLD section row styled full-width"))
      ;; AC-012-dsahboard-improve-4 & AC-012-dsahboard-improve-5:
      ;; Keymap binds TAB/<tab> to potato-next-section, <backtab>/S-TAB to potato-prev-section,
      ;; O to potato-toggle-history. TAB navigates sections without uncollapsing OLD!
      (test-assert (eq (lookup-key potato-mode-map (kbd "TAB")) #'potato-next-section)
                   "AC-012-dsahboard-improve-4: TAB bound to potato-next-section")
      (test-assert (eq (lookup-key potato-mode-map (kbd "<tab>")) #'potato-next-section)
                   "AC-012-dsahboard-improve-4: <tab> bound to potato-next-section")
      (test-assert (eq (lookup-key potato-mode-map (kbd "<backtab>")) #'potato-prev-section)
                   "AC-012-dsahboard-improve-4: <backtab> bound to potato-prev-section")
      (test-assert (eq (lookup-key potato-mode-map (kbd "S-TAB")) #'potato-prev-section)
                   "AC-012-dsahboard-improve-4: S-TAB bound to potato-prev-section")
      (test-assert (eq (lookup-key potato-mode-map (kbd "O")) #'potato-toggle-history)
                   "AC-012-dsahboard-improve-5: O bound to potato-toggle-history")
      (test-assert (null potato--history-expanded)
                   "AC-012-dsahboard-improve-5: OLD collapsed by default")
      ;; Navigate forward through every section and wrap around
      (test-assert (potato--goto-ticket 'potato--section-attention)
                   "AC-012-dsahboard-improve-4: starts at first section")
      (let ((expected-fwd '(potato--section-running
                            potato--section-ready
                            potato--section-other
                            potato--history-section
                            potato--section-attention)))
        (dolist (exp expected-fwd)
          (potato-next-section)
          (test-assert (eq (tabulated-list-get-id) exp)
                       "AC-012-dsahboard-improve-4: TAB expected %S, got %S"
                       exp (tabulated-list-get-id))
          (test-assert (null potato--history-expanded)
                       "AC-012-dsahboard-improve-4: TAB must never uncollapse OLD")))
      ;; Navigate backward with potato-prev-section (wraps to OLD, then other, ...)
      (potato-prev-section)
      (test-assert (eq (tabulated-list-get-id) potato--history-row-id)
                   "AC-012-dsahboard-improve-4: S-TAB wraps to OLD")
      (test-assert (null potato--history-expanded)
                   "AC-012-dsahboard-improve-4: S-TAB must never uncollapse OLD")
      (potato-prev-section)
      (test-assert (eq (tabulated-list-get-id) 'potato--section-other)
                   "AC-012-dsahboard-improve-4: S-TAB moves to previous section")
      ;; Cursor position on a section divider is preserved across refresh
      (potato-refresh)
      (test-assert (eq (tabulated-list-get-id) 'potato--section-other)
                   "AC-012-dsahboard-improve-4: cursor preserved on section divider after refresh")
      ;; AC-012-dsahboard-improve-5: explicit RET on OLD header still expands/collapses
      (test-assert (potato--goto-ticket potato--history-row-id) "AC-012-dsahboard-improve-5: goto OLD")
      (potato-open-ticket)
      (test-assert potato--history-expanded "AC-012-dsahboard-improve-5: RET expands OLD")
      (potato-open-ticket)
      (test-assert (null potato--history-expanded) "AC-012-dsahboard-improve-5: RET collapses OLD")
      ;; AC-012-dsahboard-improve-6: ticket-specific actions on active section divider rows
      ;; signal clean user-error without crashing or corrupting state.
      (test-assert (potato--goto-ticket 'potato--section-attention)
                   "AC-012-dsahboard-improve-6: move to active section divider")
      (let ((panel-before potato--panel))
        (dolist (fn '(potato-open-ticket potato-next-step potato-run-ticket
                      potato-refine-ticket potato-toggle-approve potato-merge-ticket
                      potato-open-diff potato-open-log potato-delete-ticket
                      potato-try-ticket potato-review-ticket))
          (let ((signaled (condition-case nil
                              (progn (funcall fn) nil)
                            (user-error t))))
            (test-assert signaled
                         "AC-012-dsahboard-improve-6: %S on section divider must signal user-error" fn)))
        (test-assert (equal potato--panel panel-before)
                     "AC-012-dsahboard-improve-6: panel state unchanged after divider actions"))
      ;; AC-012-dsahboard-improve-3: empty active groups must NOT render divider rows
      (with-temp-file state-file
        (insert
         "003-ready\tready\tyes\tmock-agent\t1/3\tfactory/003-ready\t\t\t-\t3/3\t-\tOnly ready\tok\tfeat\t-\n"))
      (potato-refresh)
      (let ((row-ids (mapcar #'car tabulated-list-entries)))
        (test-assert (equal row-ids '(potato--section-ready "003-ready"))
                     "AC-012-dsahboard-improve-3: only non-empty group rendered, got %S" row-ids))
      ;; Single-group TAB stays cleanly on that section without error
      (goto-char (point-min))
      (potato-next-section)
      (test-assert (eq (tabulated-list-get-id) 'potato--section-ready)
                   "AC-012-dsahboard-improve-3: TAB on single section stays cleanly")
      ;; AC-012-dsahboard-improve-7: filter cycling (/) remains intact and flat in non-active views
      (potato-cycle-filter) ; review
      (test-assert (eq potato--filter 'review) "AC-012-dsahboard-improve-7: filter cycled to review")
      (test-assert (equal (mapcar #'car tabulated-list-entries) '("003-ready"))
                   "AC-012-dsahboard-improve-7: non-active filter shows flat ticket list")
      (kill-buffer dash-buf)))
  (princ "PASS AC-012-dsahboard-improve-1..8 (state sections, dividers, OLD rule, TAB nav)\n"))

;; ---------------------------------------------------------------------------
;; AC-013-1, AC-013-2, AC-013-3, AC-013-4, AC-013-5, AC-013-6:
;; Suppress desktop notifications in batch/noninteractive mode while keeping
;; echo-area messages and interactive unfocused desktop notifications intact.
;; ---------------------------------------------------------------------------
(defun test-ac-013-no-batch-desktop-notifications ()
  (require 'notifications nil t)
  (let ((notify-calls nil)
        (messages nil))
    (cl-letf (((symbol-function 'dbus-ping)
               (lambda (&rest _) t))
              ((symbol-function 'notifications-notify)
               (lambda (&rest args) (push args notify-calls)))
              ((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
      ;; AC-013-1, AC-013-2, AC-013-4, AC-013-6:
      ;; In emacs --batch (noninteractive = t) with potato-desktop-notify = t,
      ;; potato--notify must NOT send a desktop notification, but MUST log via message.
      (test-assert noninteractive "AC-013-1: test must run in batch mode (noninteractive = t)")
      (let ((potato-desktop-notify t))
        (potato--notify "potato: 001 - done"))
      (test-assert (null notify-calls)
                   "AC-013-1/AC-013-6: batch mode must not invoke notifications-notify, got %S"
                   notify-calls)
      (test-assert (equal messages '("potato: 001 - done"))
                   "AC-013-4: potato--notify must still log via message in batch mode, got %S"
                   messages)
      ;; AC-013-5:
      ;; When noninteractive is nil, potato-desktop-notify is t, and frame is unfocused,
      ;; potato--notify MUST still invoke notifications-notify with :title "potato" and :body msg.
      (setq notify-calls nil
            messages nil)
      (cl-letf (((symbol-function 'potato--frame-focused-p) (lambda () nil)))
        (let ((noninteractive nil)
              (potato-desktop-notify t))
          (potato--notify "potato: 002 - done")))
      (test-assert (= (length notify-calls) 1)
                   "AC-013-5: interactive unfocused mode must invoke notifications-notify once, got %S"
                   notify-calls)
      (test-assert (equal (car notify-calls) '(:title "potato" :body "potato: 002 - done"))
                   "AC-013-5: notifications-notify args mismatch: %S"
                   (car notify-calls))
      (test-assert (equal messages '("potato: 002 - done"))
                   "AC-013-5: interactive mode must also log via message, got %S"
                   messages)))
  (princ "PASS AC-013-1..6 (batch desktop notification suppression & interactive notification)\n"))

;; ---------------------------------------------------------------------------
;; AC-014-investigate-we-can-show-token-usage-reim-3..8:
;; AC-014-investigate-we-can-show-token-usage-reim-8 (tangle, zero-warning byte-compile, tests)
;; Async quota badge, TTL cache, deduplication, countdown & TSV invariants
;; ---------------------------------------------------------------------------
(defun test-ac-014-quota-and-countdown ()
  ;; AC-014-investigate-we-can-show-token-usage-reim-6:
  ;; Local countdown formatting: monotonic, clamps past/zero to 0m, compact, 0 subprocesses.
  (let ((subproc-calls 0)
        (base (potato--parse-iso8601-utc "2026-12-23T00:00:00Z")))
    (test-assert (numberp base) "AC-014-6: parse ISO-8601 UTC")
    (cl-letf (((symbol-function 'call-process)
               (lambda (&rest _) (setq subproc-calls (1+ subproc-calls)) 0))
              ((symbol-function 'make-process)
               (lambda (&rest _) (setq subproc-calls (1+ subproc-calls)) nil)))
      ;; Past & zero deltas clamp to 0m
      (test-assert (equal (potato--format-countdown "2026-12-22T23:00:00Z" base) "0m")
                   "AC-014-6: past delta clamps to 0m")
      (test-assert (equal (potato--format-countdown "2026-12-23T00:00:00Z" base) "0m")
                   "AC-014-6: zero delta clamps to 0m")
      ;; Minutes, hours, days formats
      (test-assert (equal (potato--format-countdown "2026-12-23T00:45:00Z" base) "45m")
                   "AC-014-6: <M>m format")
      (test-assert (equal (potato--format-countdown "2026-12-23T04:38:00Z" base) "4h38m")
                   "AC-014-6: <N>h<M>m format")
      (test-assert (equal (potato--format-countdown "2026-12-29T13:00:00Z" base) "6d13h")
                   "AC-014-6: <N>d<M>h format")
      ;; Monotonicity check across increasing timestamps
      (let* ((t1 (potato--parse-iso8601-utc "2026-12-23T00:10:00Z"))
             (t2 (potato--parse-iso8601-utc "2026-12-23T01:10:00Z"))
             (t3 (potato--parse-iso8601-utc "2026-12-24T01:10:00Z")))
        (test-assert (< (- t1 base) (- t2 base) (- t3 base)) "AC-014-6: ordered deltas")
        (test-assert (equal (potato--format-countdown "2026-12-23T00:10:00Z" base) "10m") "AC-014-6: t1")
        (test-assert (equal (potato--format-countdown "2026-12-23T01:10:00Z" base) "1h10m") "AC-014-6: t2")
        (test-assert (equal (potato--format-countdown "2026-12-24T01:10:00Z" base) "1d1h") "AC-014-6: t3"))
      ;; Invalid timestamp returns empty string without error
      (test-assert (equal (potato--format-countdown "not-a-date" base) "")
                   "AC-014-6: invalid timestamp returns empty string")
      (test-assert (= subproc-calls 0)
                   "AC-014-6: countdown formatting must spawn 0 subprocesses, got %d" subproc-calls)))

  ;; AC-014-investigate-we-can-show-token-usage-reim-7:
  ;; TSV parsing clamps [0,100] and rejects malformed lines without error or state corruption.
  (let ((ok (potato--parse-quota-tsv "93\t2026-12-23T03:24:38Z\t59\t2026-12-29T12:24:38Z")))
    (test-assert (equal (plist-get ok :5h-pct) 93) "AC-014-7: 5h pct")
    (test-assert (equal (plist-get ok :wk-pct) 59) "AC-014-7: wk pct"))
  (let ((clamped (potato--parse-quota-tsv "150\t2026-12-23T03:24:38Z\t0\t2026-12-29T12:24:38Z")))
    (test-assert (equal (plist-get clamped :5h-pct) 100) "AC-014-7: clamp >100 to 100")
    (test-assert (equal (plist-get clamped :wk-pct) 0) "AC-014-7: 0 stays 0"))
  (dolist (bad '("" "   " "bad" "93\t2026-12-23T03:24:38Z" "-5\t2026-12-23T03:24:38Z\t50\t2026-12-29T12:24:38Z"
                 "abc\t2026-12-23T03:24:38Z\t50\t2026-12-29T12:24:38Z"
                 "93\tbad-date\t50\t2026-12-29T12:24:38Z"))
    (test-assert (null (potato--parse-quota-tsv bad))
                 "AC-014-7: malformed TSV %S must return nil" bad))

  ;; AC-014-investigate-we-can-show-token-usage-reim-3:
  ;; potato--refresh-script does not invoke factory usage; potato-refresh spawns 0 extra sync subprocesses.
  (let ((script (potato--refresh-script test-mock-repo t)))
    (test-assert (not (string-match-p "\\busage\\b" script))
                 "AC-014-3: potato--refresh-script must not invoke usage: %s" script))

  ;; AC-014-investigate-we-can-show-token-usage-reim-4 & AC-014-investigate-we-can-show-token-usage-reim-5:
  ;; Async fetch on dedicated handle, deduplication, TTL cache, invalidation, header badge & cache.
  (let* ((potato-factory-executable test-mock-factory)
         (state-file (expand-file-name "mock-status-quota.tsv" test-work-dir))
         (usage-file (expand-file-name "mock-usage.tsv" test-work-dir))
         (process-environment (append (list (concat "MOCK_STATE_FILE=" state-file)
                                            (concat "MOCK_USAGE_FILE=" usage-file))
                                      process-environment))
         (sync-calls 0)
         (quota-spawns 0))
    (with-temp-file state-file
      (insert "001-demo\tqueued\tyes\tagy\t0/3\tfactory/001-demo\t\t\t-\t3/3\t-\tDemo\t-\tfeat\t-\n"))
    (with-temp-file usage-file
      (insert "93\t2099-12-23T03:24:38Z\t59\t2099-12-29T12:24:38Z\n"))
    (clrhash potato--pdir-cache)
    (cl-letf* ((orig-call-process (symbol-function 'call-process))
               (orig-make-process (symbol-function 'make-process))
               ((symbol-function 'call-process)
                (lambda (&rest args)
                  (setq sync-calls (1+ sync-calls))
                  (apply orig-call-process args)))
               ((symbol-function 'make-process)
                (lambda (&rest plist)
                  (when (equal (plist-get plist :name) "potato-quota")
                    (setq quota-spawns (1+ quota-spawns)))
                  (apply orig-make-process plist))))
      (potato-dashboard test-mock-repo)
      (let ((dash-buf (current-buffer)))
        (test-assert (= sync-calls 1) "AC-014-3: 1 sync call on dashboard open, got %d" sync-calls)
        (test-assert (= quota-spawns 1) "AC-014-4: 1 async quota spawn on open, got %d" quota-spawns)
        ;; Deduplicate while in flight
        (when (process-live-p potato--quota-proc)
          (potato--maybe-fetch-quota dash-buf t)
          (test-assert (= quota-spawns 1) "AC-014-4: must deduplicate in-flight quota fetch"))
        ;; Wait for quota process to finish
        (let ((deadline (+ (float-time) 3.0)))
          (while (and (process-live-p potato--quota-proc) (< (float-time) deadline))
            (accept-process-output nil 0.05)))
        (test-assert (equal (plist-get potato--quota :5h-pct) 93)
                     "AC-014-4: quota populated asynchronously: %S" potato--quota)
        ;; TTL cache hit: non-forced call within 120s must not spawn
        (potato--maybe-fetch-quota dash-buf nil)
        (test-assert (= quota-spawns 1) "AC-014-4: TTL cache must prevent refetch within 120s")
        ;; Header badge rendered with ok face
        (let ((hdr (potato--render-header-text 200)))
          (test-assert (string-match-p "\\[quota 93%% (.*) · wk 59%%\\]" hdr)
                       "AC-014-5: header must show quota badge, got: %s" hdr))
        ;; Low quota face check
        (let ((potato--quota '(:5h-pct 15 :5h-reset "2099-12-23T03:24:38Z"
                               :wk-pct 40 :wk-reset "2099-12-29T12:24:38Z")))
          (let ((badge (potato--format-quota-badge)))
            (test-assert (eq (get-text-property 0 'face badge) 'potato-header-quota-low)
                         "AC-014-5: low quota must use potato-header-quota-low face")))
        ;; Absent quota omits badge cleanly
        (let ((potato--quota nil))
          (test-assert (equal (potato--format-quota-badge) "") "AC-014-5: nil quota -> empty badge")
          (test-assert (not (string-match-p "\\[quota " (potato--render-header-text 200)))
                       "AC-014-5: header omits badge when quota is nil"))
        ;; Header cache invalidates when quota values change
        (let ((h1 (potato--header-text)))
          (setq potato--quota '(:5h-pct 42 :5h-reset "2099-12-23T03:24:38Z"
                                :wk-pct 59 :wk-reset "2099-12-29T12:24:38Z"))
          (let ((h2 (potato--header-text)))
            (test-assert (not (equal h1 h2))
                         "AC-014-5: header cache must invalidate when quota changes")))
        ;; Malformed TSV response must NOT corrupt existing potato--quota (AC-014-7)
        (with-temp-file usage-file
          (insert "corrupted-line-without-tabs\n"))
        (potato--invalidate-quota dash-buf)
        (potato--maybe-fetch-quota dash-buf t)
        (let ((deadline (+ (float-time) 3.0)))
          (while (and (process-live-p potato--quota-proc) (< (float-time) deadline))
            (accept-process-output nil 0.05)))
        (test-assert (equal (plist-get potato--quota :5h-pct) 42)
                     "AC-014-7: malformed TSV must not corrupt existing quota: %S" potato--quota)
        ;; Interactive manual refresh invalidates TTL and triggers async quota fetch (still 1 sync call)
        (setq sync-calls 0)
        (let ((prev-spawns quota-spawns))
          (call-interactively #'potato-refresh)
          (test-assert (= sync-calls 1) "AC-014-3: interactive potato-refresh uses 1 sync call")
          (test-assert (= quota-spawns (1+ prev-spawns))
                       "AC-014-4: interactive potato-refresh invalidates TTL and refetches quota"))
        (let ((deadline (+ (float-time) 3.0)))
          (while (and (process-live-p potato--quota-proc) (< (float-time) deadline))
            (accept-process-output nil 0.05)))
        (kill-buffer dash-buf))))
  (princ "PASS AC-014-investigate-we-can-show-token-usage-reim-3..8 (async quota, TTL, badge, countdown, invariants)\n"))

;; ---------------------------------------------------------------------------
;; AC-015-1..6: Readable quota formatting (escaped %%) & no active-op header badge
;; ---------------------------------------------------------------------------
(defun test-ac-015-quota-format-and-no-active-header ()
  ;; AC-015-1 & AC-015-2: literal %% escaping for header-line-format and readable text
  (let* ((now (float-time (encode-time 0 0 0 23 12 2026 t)))
         ;; 4h25m after now = 2026-12-23T04:25:00Z
         (potato--quota '(:5h-pct 87 :5h-reset "2026-12-23T04:25:00Z"
                          :wk-pct 59 :wk-reset "2026-12-29T12:24:38Z"))
         (badge (potato--format-quota-badge now))
         (ml (format-mode-line badge))
         (rendered (if (string-empty-p ml)
                       (replace-regexp-in-string "%%" "%" badge)
                     ml)))
    ;; AC-015-1: literal %% in raw badge (no unescaped % constructs), literal % when rendered
    (test-assert (equal (substring-no-properties badge) "[quota 87%% (4h25m) · wk 59%%]")
                 "AC-015-1: raw quota badge must escape %% for header-line-format, got: %s" badge)
    (test-assert (not (string-match-p "\\(?:\\`\\|[^%]\\)%\\(?:[^%]\\|\\'\\)" badge))
                 "AC-015-1: raw quota badge must not contain unescaped %%, got: %s" badge)
    (test-assert (equal rendered "[quota 87% (4h25m) · wk 59%]")
                 "AC-015-1/AC-015-2: rendered quota must be readable without gluing, got: %s" rendered)
    (test-assert (not (string-match-p "874h25m" rendered))
                 "AC-015-1: percentage must never glue to reset duration, got: %s" rendered)
    ;; AC-015-5: ok face when min(87, 59) >= 50
    (test-assert (eq (get-text-property 0 'face badge) 'potato-header-quota-ok)
                 "AC-015-5: >=50%% quota must use potato-header-quota-ok"))
  ;; AC-015-2: empty countdown omits reset parenthetical
  (let* ((now (float-time (encode-time 0 0 10 23 12 2026 t)))
         ;; Missing/empty reset time -> empty countdown
         (potato--quota '(:5h-pct 87 :5h-reset ""
                          :wk-pct 35 :wk-reset "2026-12-29T12:24:38Z"))
         (badge (potato--format-quota-badge now))
         (ml (format-mode-line badge))
         (rendered (if (string-empty-p ml)
                       (replace-regexp-in-string "%%" "%" badge)
                     ml)))
    (test-assert (equal (substring-no-properties badge) "[quota 87%% · wk 35%%]")
                 "AC-015-2: empty countdown raw badge must omit reset parenthetical, got: %s" badge)
    (test-assert (equal rendered "[quota 87% · wk 35%]")
                 "AC-015-2: empty countdown must omit reset parenthetical, got: %s" rendered)
    ;; AC-015-5: warn face when 20 <= min(87, 35) < 50
    (test-assert (eq (get-text-property 0 'face badge) 'potato-header-quota-warn)
                 "AC-015-5: 20..49%% quota must use potato-header-quota-warn"))
  ;; AC-015-5: low face and nil-quota omission
  (let* ((potato--quota '(:5h-pct 15 :5h-reset "2099-12-23T04:25:00Z"
                          :wk-pct 60 :wk-reset "2099-12-29T12:24:38Z"))
         (badge (potato--format-quota-badge)))
    (test-assert (eq (get-text-property 0 'face badge) 'potato-header-quota-low)
                 "AC-015-5: <20%% quota must use potato-header-quota-low"))
  (let ((potato--quota nil))
    (test-assert (equal (potato--format-quota-badge) "")
                 "AC-015-5: nil quota must return empty string"))
  ;; AC-015-3: dashboard header omits [active: ...] / potato-header-active-op while table rows keep live progress
  (let* ((potato-factory-executable test-mock-factory)
         (state-file (expand-file-name "mock-ac015.tsv" test-work-dir))
         (process-environment (append (list (concat "MOCK_STATE_FILE=" state-file)
                                            "MOCK_ASYNC_SLEEP=0.4")
                                      process-environment)))
    (with-temp-file state-file
      (insert "001-demo\tqueued\tunrefined\tmock-agent\t0/3\tfactory/001-demo\t\t\t-\t-\t-\tDemo\t-\tfeat\t-\n"))
    (delete-other-windows)
    (potato-dashboard test-mock-repo)
    (let ((dash-buf (current-buffer))
          (root (potato--resolve-root test-mock-repo)))
      (let ((proc (potato--run-async root "refine 001-demo" '("refine" "001-demo"))))
        (with-current-buffer dash-buf
          (let ((hdr (potato--render-header-text 200)))
            (test-assert (not (string-match-p "\\[active:" hdr))
                         "AC-015-3: header must NOT contain [active: ...], got: %s" hdr)
            (let ((pos 0)
                  (found-face nil))
              (while (< pos (length hdr))
                (when (eq (get-text-property pos 'face hdr) 'potato-header-active-op)
                  (setq found-face t))
                (setq pos (1+ pos)))
              (test-assert (not found-face)
                           "AC-015-3: header must NOT use potato-header-active-op face")))
          (test-assert (string-match-p "refining" (buffer-string))
                       "AC-015-3: table row must still show live refining progress"))
        (while (process-live-p proc)
          (accept-process-output proc 0.05))
        (sleep-for 0.1))
      (kill-buffer dash-buf)))
  ;; AC-015-4 & AC-015-6: verified by tangle.sh + byte-compile + checkdoc + full check.sh gate
  (princ "PASS AC-015-1..6 (readable quota escaping & no active-op header badge)\n"))

(test-ac-1-english-ui)
(test-ac-2-and-3-batching-and-runtime-efficiency)
(test-ac-4-auto-focus-created-tickets)
(test-ac-5-hl-line-and-faces)
(test-ac-6-headers-and-adaptive-hints)
(test-ac-7-live-async-ops)
(test-ac-8-empty-state)
(test-ac-10-invariants)
(test-ac-11-header-cache-and-non-intrusive-refresh)
(test-ac-2c-and-12-kill-buffer-cleanup)
(test-ac-13-collapsible-history)
(test-ac-14-edit-and-rerun-history)
(test-ac-012-state-sections-and-tab-nav)
(test-ac-013-no-batch-desktop-notifications)
(test-ac-014-quota-and-countdown)
(test-ac-015-quota-format-and-no-active-header)
(princ "ALL DASHBOARD TESTS PASSED\n")
EOF

TEST_REAL_REPO="$repo" \
TEST_REAL_FACTORY="$work/potato/factory" \
TEST_MOCK_REPO="$mock_repo" \
TEST_MOCK_FACTORY="$mock_factory" \
TEST_WORK_DIR="$work" \
  emacs -Q --batch -L "$work/potato" -l "$work/run-tests.el"

# ---------------------------------------------------------------------------
# AC-014-investigate-we-can-show-token-usage-reim-1 & AC-014-investigate-we-can-show-token-usage-reim-2:
# Test `factory usage --tsv` CLI behavior with mocked `agy` binary.
# ---------------------------------------------------------------------------
echo "[dashboard-test] 5/5 Testing factory usage --tsv (AC-014-1 & AC-014-2)..."
fake_bin="$work/fake-bin"
mkdir -p "$fake_bin"
cat > "$fake_bin/agy" <<'FAKEAGY'
#!/usr/bin/env bash
case "${FAKE_AGY_MODE:-ok}" in
  ok)
    cat <<'JSON'
{"command":{"name":"usage","data":{"groups":[
  {"name":"Gemini Models","buckets":[
    {"id":"gemini-weekly","window":"weekly","remaining_fraction":0.586,"reset_time":"2026-12-29T12:24:38Z"},
    {"id":"gemini-5h","window":"5h","remaining_fraction":0.934,"reset_time":"2026-12-23T03:24:38Z"}
  ]},
  {"name":"Claude and GPT models","buckets":[
    {"id":"3p-weekly","window":"weekly","remaining_fraction":1.2,"reset_time":"2026-12-29T21:02:31Z"},
    {"id":"3p-5h","window":"5h","remaining_fraction":-0.1,"reset_time":"2026-12-23T02:02:31Z"}
  ]}
]}}}
JSON
    ;;
  badjson)
    printf '{not valid json\n'
    ;;
  fail)
    exit 1
    ;;
esac
FAKEAGY
chmod +x "$fake_bin/agy"

# AC-014-1: gemini family
out_gem="$(PATH="$fake_bin:$PATH" POTATO_USAGE_FAMILY=gemini "$work/potato/factory" -C "$repo" usage --tsv --agent agy)"
[[ "$out_gem" == $'93\t2026-12-23T03:24:38Z\t59\t2026-12-29T12:24:38Z' ]] || {
  echo "FAIL [AC-014-investigate-we-can-show-token-usage-reim-1]: unexpected gemini TSV: $out_gem"
  exit 1
}

# AC-014-1 & AC-014-7: 3p family with clamped fractions (-0.1 -> 0, 1.2 -> 100)
out_3p="$(PATH="$fake_bin:$PATH" POTATO_USAGE_FAMILY=3p "$work/potato/factory" -C "$repo" usage --tsv --agent agy)"
[[ "$out_3p" == $'0\t2026-12-23T02:02:31Z\t100\t2026-12-29T21:02:31Z' ]] || {
  echo "FAIL [AC-014-investigate-we-can-show-token-usage-reim-1]: unexpected 3p TSV: $out_3p"
  exit 1
}

# AC-014-2: non-agy agent -> exit 0, empty stdout
out_non_agy="$(PATH="$fake_bin:$PATH" "$work/potato/factory" -C "$repo" usage --tsv --agent claude)"
[[ -z "$out_non_agy" ]] || {
  echo "FAIL [AC-014-investigate-we-can-show-token-usage-reim-2]: non-agy must emit empty stdout, got: $out_non_agy"
  exit 1
}

# AC-014-2: malformed JSON -> exit 0, empty stdout
out_bad="$(PATH="$fake_bin:$PATH" FAKE_AGY_MODE=badjson "$work/potato/factory" -C "$repo" usage --tsv --agent agy)"
[[ -z "$out_bad" ]] || {
  echo "FAIL [AC-014-investigate-we-can-show-token-usage-reim-2]: bad JSON must emit empty stdout, got: $out_bad"
  exit 1
}

# AC-014-2: agy exits non-zero -> exit 0, empty stdout
out_fail="$(PATH="$fake_bin:$PATH" FAKE_AGY_MODE=fail "$work/potato/factory" -C "$repo" usage --tsv --agent agy)"
[[ -z "$out_fail" ]] || {
  echo "FAIL [AC-014-investigate-we-can-show-token-usage-reim-2]: failing agy must emit empty stdout, got: $out_fail"
  exit 1
}

echo "[dashboard-test] Done — OK"
