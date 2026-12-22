#!/usr/bin/env bash
# Headless batch test suite for the potato-phy Emacs dashboard (potato/potato.el).
# Covers AC-003-improve-dashboard-1 through AC-003-improve-dashboard-12.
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
chmod +x "$work/potato/factory"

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
               potato-empty-title potato-empty-hint potato-empty-key))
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
            (test-assert (string-match-p "\\[active: refine 001-demo\\]" (potato--header-text))
                         "AC-7: header must show active refine op, got: %s" (potato--header-text)))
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
            (test-assert (string-match-p "\\[active: gate-draft\\]" (potato--header-text))
                         "AC-7: header must show active gate-draft op")))
        (while (process-live-p proc)
          (accept-process-output proc 0.05))
        (sleep-for 0.1)
        (with-current-buffer dash-buf
          (cl-letf (((symbol-function 'window-width) (lambda (&rest _) 160)))
            (test-assert (not (string-match-p "\\[active:" (potato--header-text)))
                         "AC-7: gate-draft indicator must clear on exit"))))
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
                    potato-open-diff potato-open-log potato-delete-ticket))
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
                           "AC-10: kind partition must exactly equal 'all")))))))
  (princ "PASS AC-003-improve-dashboard-10 (parsing, column fitting, filtering invariants)\n"))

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
(princ "ALL DASHBOARD TESTS PASSED\n")
EOF

TEST_REAL_REPO="$repo" \
TEST_REAL_FACTORY="$work/potato/factory" \
TEST_MOCK_REPO="$mock_repo" \
TEST_MOCK_FACTORY="$mock_factory" \
TEST_WORK_DIR="$work" \
  emacs -Q --batch -L "$work/potato" -l "$work/run-tests.el"

echo "[dashboard-test] 5/5 Done — OK"
