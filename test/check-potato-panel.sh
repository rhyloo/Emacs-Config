#!/usr/bin/env bash
# Test for potato detail panel keybindings and header hints in blog.org
# (:tangle potato/potato.el):
# - AC-002-some-keybindings-doesnt-work-into-org-fi-1
# - AC-002-some-keybindings-doesnt-work-into-org-fi-2
# - AC-002-some-keybindings-doesnt-work-into-org-fi-3
# - AC-002-some-keybindings-doesnt-work-into-org-fi-4
# - AC-002-some-keybindings-doesnt-work-into-org-fi-5
# - AC-002-some-keybindings-doesnt-work-into-org-fi-6
# - AC-002-some-keybindings-doesnt-work-into-org-fi-7
# - AC-002-some-keybindings-doesnt-work-into-org-fi-8
# - AC-002-some-keybindings-doesnt-work-into-org-fi-9
# - AC-002-some-keybindings-doesnt-work-into-org-fi-10
# Usage: test/check-potato-panel.sh
set -euo pipefail
config_dir="$(cd "$(dirname "$0")/.." && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT

mkdir -p "$work/repo/.git/potato/tickets" "$work/repo/.git/potato/logs" "$work/repo/.git/potato/reviews"
cat > "$work/repo/.git/potato/tickets/002-sample.org" <<'EOF'
#+title: Sample ticket
* Task
Edit me freely.
EOF
printf 'sample log output\n' > "$work/repo/.git/potato/logs/002-sample.log"
printf '# Review\nLooks good.\n' > "$work/repo/.git/potato/reviews/002-sample-20260101.md"
cat > "$work/repo/.git/potato/tickets/003-new.org" <<'EOF'
#+title: Newly created ticket
* Task
Opened outside ticket view.
EOF

emacs -Q --batch --eval "
(progn
  (require 'cl-lib)
  (require 'org)
  (require 'ob-emacs-lisp)

  ;; AC-002-some-keybindings-doesnt-work-into-org-fi-1
  ;; AC-002-some-keybindings-doesnt-work-into-org-fi-2
  ;; AC-002-some-keybindings-doesnt-work-into-org-fi-3
  ;; Extract and load the :tangle potato/potato.el block from blog.org.
  (let* ((blog (expand-file-name \"blog.org\" \"$config_dir\"))
         (tmp-el (expand-file-name \"potato.el\" \"$work\")))
    (with-temp-buffer
      (insert-file-contents blog)
      (org-mode)
      (goto-char (point-min))
      (search-forward \":tangle potato/potato.el\")
      (let ((code (nth 1 (org-babel-get-src-block-info t))))
        (with-temp-file tmp-el
          (insert code))))
    (load-file tmp-el))

  (let* ((root (file-name-as-directory (expand-file-name \"repo\" \"$work\")))
         (pdir (expand-file-name \".git/potato\" root))
         (ticket-id \"002-sample\")
         (other-org (expand-file-name \"tickets/003-new.org\" pdir))
         (dash-buf (get-buffer-create \"*potato-test-dashboard*\"))
         (assert-eq (lambda (actual expected label)
                      (unless (equal actual expected)
                        (error \"FAIL [%s]: expected %S, got %S\" label expected actual))))
         (assert-true (lambda (cond-val label)
                        (unless cond-val
                          (error \"FAIL [%s]: condition was nil\" label))))
         (header-hint-part
          (lambda (hdr ticket-view)
            (if ticket-view
                (if (string-match \"\\\\[Review\\\\]\\\\s-+\\\\(.*\\\\)\\\\'\" hdr)
                    (match-string 1 hdr)
                  (error \"FAIL: ticket header missing [Review] tab: %S\" hdr))
              (if (string-match \"potato panel\\\\s-+\\\\(.*\\\\)\\\\'\" hdr)
                  (match-string 1 hdr)
                (error \"FAIL: non-ticket header missing 'potato panel': %S\" hdr)))))
         (parse-advertised-keys
          (lambda (hint)
            ;; Parse every advertised keybinding from HINT into concrete kbd strings.
            (let ((keys nil)
                  (rest hint))
              ;; 1. Match prefix tab ranges like \"C-c p 1-5/n/p\" or \"C-c p 1-5\"
              (while (string-match \"C-c p 1-5\\\\(?:/n/p\\\\)?\" rest)
                (let ((m (match-string 0 rest)))
                  (dolist (k '(\"C-c p 1\" \"C-c p 2\" \"C-c p 3\" \"C-c p 4\" \"C-c p 5\"))
                    (push k keys))
                  (when (string-match-p \"/n/p\" m)
                    (push \"C-c p n\" keys)
                    (push \"C-c p p\" keys))
                  (setq rest (replace-match \" \" t t rest))))
              ;; 2. Match remaining C-c p <key> bindings
              (while (string-match \"C-c p \\\\([a-zA-Z0-9]\\\\)\" rest)
                (push (concat \"C-c p \" (match-string 1 rest)) keys)
                (setq rest (replace-match \" \" t t rest)))
              ;; 3. Match TAB/1-5 (and optional S-TAB)
              (while (string-match \"\\\\bTAB\\\\(?:/S-TAB\\\\)?/1-5\\\\b\" rest)
                (let ((m (match-string 0 rest)))
                  (push \"TAB\" keys)
                  (when (string-match-p \"S-TAB\" m)
                    (push \"<backtab>\" keys))
                  (dolist (k '(\"1\" \"2\" \"3\" \"4\" \"5\"))
                    (push k keys))
                  (setq rest (replace-match \" \" t t rest))))
              ;; 4. Match standalone single-key tokens (q, Q, TAB, 1..5)
              (let ((case-fold-search nil))
                (dolist (tok (split-string rest \"[[:space:]/,]+\" t))
                  (when (member tok '(\"q\" \"Q\" \"TAB\" \"1\" \"2\" \"3\" \"4\" \"5\" \"1-5\"))
                    (if (equal tok \"1-5\")
                        (dolist (k '(\"1\" \"2\" \"3\" \"4\" \"5\")) (push k keys))
                      (push tok keys)))))
              (nreverse keys))))
         (check-english-header
          ;; AC-002-some-keybindings-doesnt-work-into-org-fi-4
          (lambda (hdr ticket-view ctx)
            (let ((case-fold-search t))
              (funcall assert-true (not (string-match-p \"\\\\bvolver\\\\b\" hdr))
                       (format \"AC-4 no Spanish 'volver' (%s): %S\" ctx hdr))
              (funcall assert-true (not (string-match-p \"\\\\bcerrar\\\\b\" hdr))
                       (format \"AC-4 no Spanish 'cerrar' (%s): %S\" ctx hdr))
              (funcall assert-true (string-match-p \"\\\\b\\\\(back\\\\|dashboard\\\\)\\\\b\" hdr)
                       (format \"AC-4 English back/dashboard label (%s): %S\" ctx hdr))
              (funcall assert-true (string-match-p \"\\\\bclose\\\\b\" hdr)
                       (format \"AC-4 English close label (%s): %S\" ctx hdr))
              (when ticket-view
                (funcall assert-true (string-match-p \"\\\\btabs\\\\b\" hdr)
                         (format \"AC-4 English tabs label (%s): %S\" ctx hdr))))))
         (check-header-invariant
          ;; AC-002-some-keybindings-doesnt-work-into-org-fi-10
          (lambda (ticket-view read-only ctx)
            (let* ((hdr (substring-no-properties (potato--panel-header)))
                   (hint (funcall header-hint-part hdr ticket-view))
                   (advertised (funcall parse-advertised-keys hint)))
              (funcall check-english-header hdr ticket-view ctx)
              (funcall assert-true (>= (length advertised) 2)
                       (format \"AC-10 at least 2 advertised keys (%s): hint=%S parsed=%S\" ctx hint advertised))
              ;; Every advertised key must resolve to an active potato-panel-* or potato-close-panel command.
              (dolist (k advertised)
                (let ((cmd (key-binding (kbd k))))
                  (funcall assert-true
                           (and (symbolp cmd)
                                (or (eq cmd 'potato-close-panel)
                                    (string-prefix-p \"potato-panel-\" (symbol-name cmd))))
                           (format \"AC-10 advertised key %S must bind to active potato command (%s), got %S (hdr=%S)\"
                                   k ctx cmd hdr))))
              ;; No inactive keybindings may appear in the header.
              (if read-only
                  (progn
                    (funcall assert-true (member \"q\" advertised)
                             (format \"AC-10 read-only header advertises q (%s): %S\" ctx hdr))
                    (funcall assert-true (member \"Q\" advertised)
                             (format \"AC-10 read-only header advertises Q (%s): %S\" ctx hdr)))
                (dolist (inactive '(\"q\" \"Q\" \"TAB\" \"1\" \"2\" \"3\" \"4\" \"5\"))
                  (funcall assert-true (not (member inactive advertised))
                           (format \"AC-10 editable header must not advertise inactive key %S (%s): %S\"
                                   inactive ctx hdr))))
              (unless ticket-view
                (dolist (tab-key '(\"TAB\" \"1\" \"2\" \"3\" \"4\" \"5\"
                                   \"C-c p 1\" \"C-c p 2\" \"C-c p 3\" \"C-c p 4\" \"C-c p 5\"
                                   \"C-c p n\" \"C-c p p\"))
                  (funcall assert-true (not (member tab-key advertised))
                           (format \"AC-10 non-ticket header must not advertise tab key %S (%s): %S\"
                                   tab-key ctx hdr)))
                (funcall assert-true (not (string-match-p \"\\\\btabs\\\\b\" hint))
                         (format \"AC-10 non-ticket header must not mention tabs (%s): %S\" ctx hdr)))))))

    ;; Pre-populate potato--pdir-cache so tests run cleanly without external factory CLI.
    (puthash root pdir potato--pdir-cache)

    ;; Set up dashboard window in potato-mode.
    (switch-to-buffer dash-buf)
    (potato-mode)
    (setq potato--root root)
    (setq potato--items
          (list (list :id ticket-id :kind \"fix\" :branch \"fix/002-sample\"
                      :func-cov \"100%\" :struct-cov \"-\" :pr \"-\")))

    ;; ------------------------------------------------------------------
    ;; 1. Editable .org ticket buffer in ticket view (AC-1, AC-4, AC-5, AC-7, AC-10)
    ;; ------------------------------------------------------------------
    (potato--panel-show root ticket-id 'ticket t)
    (let* ((pw (potato--panel-window))
           (org-buf (window-buffer pw)))
      (funcall assert-true (window-live-p pw) \"panel window live for ticket view\")
      (with-current-buffer org-buf
        (funcall assert-true (derived-mode-p 'org-mode) \"ticket buffer is org-mode\")
        (funcall assert-true (bound-and-true-p potato-panel-mode) \"potato-panel-mode enabled\")
        (funcall assert-true (not buffer-read-only) \"ticket .org buffer is editable\")

        ;; AC-002-some-keybindings-doesnt-work-into-org-fi-5
        (let ((hdr (substring-no-properties (potato--panel-header))))
          (funcall assert-true (string-match-p \"C-c p d\" hdr)
                   (format \"AC-5 header advertises C-c p d: %S\" hdr))
          (funcall assert-true (string-match-p \"C-c p q\" hdr)
                   (format \"AC-5 header advertises C-c p q: %S\" hdr))
          (funcall assert-true (string-match-p \"C-c p 1-5\" hdr)
                   (format \"AC-5 header advertises C-c p 1-5: %S\" hdr)))
        (funcall assert-eq (key-binding (kbd \"C-c p d\")) 'potato-panel-to-dashboard \"AC-5 C-c p d\")
        (funcall assert-eq (key-binding (kbd \"C-c p q\")) 'potato-close-panel \"AC-5 C-c p q\")
        (funcall assert-eq (key-binding (kbd \"C-c p n\")) 'potato-panel-next-tab \"AC-5 C-c p n\")
        (funcall assert-eq (key-binding (kbd \"C-c p p\")) 'potato-panel-prev-tab \"AC-5 C-c p p\")
        (funcall assert-eq (key-binding (kbd \"C-c p 1\")) 'potato-panel-ticket \"AC-5 C-c p 1\")
        (funcall assert-eq (key-binding (kbd \"C-c p 2\")) 'potato-panel-log \"AC-5 C-c p 2\")
        (funcall assert-eq (key-binding (kbd \"C-c p 3\")) 'potato-panel-diff \"AC-5 C-c p 3\")
        (funcall assert-eq (key-binding (kbd \"C-c p 4\")) 'potato-panel-try \"AC-5 C-c p 4\")
        (funcall assert-eq (key-binding (kbd \"C-c p 5\")) 'potato-panel-review \"AC-5 C-c p 5\")

        ;; AC-002-some-keybindings-doesnt-work-into-org-fi-7
        (dolist (k '(\"q\" \"Q\" \"1\" \"2\" \"3\" \"4\" \"5\"))
          (funcall assert-eq (key-binding (kbd k)) 'org-self-insert-command
                   (format \"AC-7 editable org key %s\" k)))
        (funcall assert-eq (key-binding (kbd \"TAB\")) 'org-cycle \"AC-7 editable org TAB\")
        ;; Confirm typing and saving works without interference.
        (goto-char (point-max))
        (insert \"qQ12345\\n\")
        (save-buffer)

        ;; AC-002-some-keybindings-doesnt-work-into-org-fi-10 (ticket + editable)
        (funcall check-header-invariant t nil \"ticket-editable\")

        ;; ------------------------------------------------------------------
        ;; 2. Toggling read-only-mode on .org ticket buffer (AC-8, AC-10)
        ;; ------------------------------------------------------------------
        ;; AC-002-some-keybindings-doesnt-work-into-org-fi-8
        (read-only-mode 1)
        (funcall assert-true buffer-read-only \"AC-8 read-only-mode enabled\")
        (funcall assert-eq (key-binding (kbd \"q\")) 'potato-panel-to-dashboard \"AC-8 ro q\")
        (funcall assert-eq (key-binding (kbd \"Q\")) 'potato-close-panel \"AC-8 ro Q\")
        (funcall assert-eq (key-binding (kbd \"TAB\")) 'potato-panel-next-tab \"AC-8 ro TAB\")
        (funcall assert-eq (key-binding (kbd \"<backtab>\")) 'potato-panel-prev-tab \"AC-8 ro <backtab>\")
        (funcall assert-eq (key-binding (kbd \"1\")) 'potato-panel-ticket \"AC-8 ro 1\")
        (funcall assert-eq (key-binding (kbd \"2\")) 'potato-panel-log \"AC-8 ro 2\")
        (funcall assert-eq (key-binding (kbd \"3\")) 'potato-panel-diff \"AC-8 ro 3\")
        (funcall assert-eq (key-binding (kbd \"4\")) 'potato-panel-try \"AC-8 ro 4\")
        (funcall assert-eq (key-binding (kbd \"5\")) 'potato-panel-review \"AC-8 ro 5\")
        (funcall check-header-invariant t t \"ticket-readonly-org\")

        ;; Toggle read-only-mode back off and verify header updates dynamically.
        (read-only-mode -1)
        (funcall assert-true (not buffer-read-only) \"AC-8 read-only-mode disabled\")
        (funcall check-header-invariant t nil \"ticket-editable-after-toggle\")))

    ;; ------------------------------------------------------------------
    ;; 3. Read-only Log and Review tabs in ticket view (AC-8, AC-10)
    ;; ------------------------------------------------------------------
    (dolist (tab '(log review))
      (potato--panel-show root ticket-id tab t)
      (with-current-buffer (window-buffer (potato--panel-window))
        (funcall assert-true buffer-read-only (format \"AC-8 %s tab is read-only\" tab))
        (funcall assert-eq (key-binding (kbd \"q\")) 'potato-panel-to-dashboard (format \"AC-8 %s q\" tab))
        (funcall assert-eq (key-binding (kbd \"Q\")) 'potato-close-panel (format \"AC-8 %s Q\" tab))
        (funcall assert-eq (key-binding (kbd \"TAB\")) 'potato-panel-next-tab (format \"AC-8 %s TAB\" tab))
        (funcall assert-eq (key-binding (kbd \"<backtab>\")) 'potato-panel-prev-tab (format \"AC-8 %s <backtab>\" tab))
        (funcall check-header-invariant t t (format \"ticket-readonly-%s\" tab))))

    ;; ------------------------------------------------------------------
    ;; 4. Non-ticket view via potato--show-other: editable and read-only (AC-6, AC-8, AC-10)
    ;; ------------------------------------------------------------------
    ;; AC-002-some-keybindings-doesnt-work-into-org-fi-6
    (let ((other-buf (potato--file-buffer other-org)))
      (potato--show-other other-buf t)
      (with-current-buffer other-buf
        (funcall assert-true (derived-mode-p 'org-mode) \"AC-6 other buffer is org-mode\")
        (funcall assert-true (not potato--panel) \"AC-6 potato--panel is nil\")
        (funcall assert-true (not buffer-read-only) \"AC-6 other buffer is editable\")
        (let ((hdr (substring-no-properties (potato--panel-header))))
          (funcall assert-true (string-match-p \"C-c p d\" hdr)
                   (format \"AC-6 non-ticket editable header advertises C-c p d: %S\" hdr))
          (funcall assert-true (string-match-p \"C-c p q\" hdr)
                   (format \"AC-6 non-ticket editable header advertises C-c p q: %S\" hdr)))
        (funcall assert-eq (key-binding (kbd \"C-c p d\")) 'potato-panel-to-dashboard \"AC-6 C-c p d\")
        (funcall assert-eq (key-binding (kbd \"C-c p q\")) 'potato-close-panel \"AC-6 C-c p q\")
        (funcall check-header-invariant nil nil \"non-ticket-editable\")

        ;; Non-ticket view read-only (AC-8, AC-10)
        (read-only-mode 1)
        (funcall assert-eq (key-binding (kbd \"q\")) 'potato-panel-to-dashboard \"AC-8 non-ticket ro q\")
        (funcall assert-eq (key-binding (kbd \"Q\")) 'potato-close-panel \"AC-8 non-ticket ro Q\")
        (funcall assert-true (not (eq (key-binding (kbd \"TAB\")) 'potato-panel-next-tab))
                 \"AC-8 non-ticket ro TAB is not tab-switch\")
        (funcall check-header-invariant nil t \"non-ticket-readonly\")
        (read-only-mode -1)))

    ;; ------------------------------------------------------------------
    ;; 5. End-to-end invocation of dashboard return and panel close (AC-9)
    ;; ------------------------------------------------------------------
    ;; AC-002-some-keybindings-doesnt-work-into-org-fi-9
    ;; 5a. Editable .org buffer via C-c p d and C-c p q
    (potato--panel-show root ticket-id 'ticket t)
    (let* ((pw (potato--panel-window))
           (dw (potato--dashboard-window))
           (org-buf (window-buffer pw)))
      (funcall assert-eq (selected-window) pw \"AC-9 editable starts in panel\")
      (call-interactively (key-binding (kbd \"C-c p d\")))
      (funcall assert-eq (selected-window) dw \"AC-9 C-c p d focuses dashboard\")
      (funcall assert-true (window-live-p (potato--panel-window)) \"AC-9 C-c p d keeps panel open\")
      ;; Re-select panel and close with C-c p q
      (select-window (potato--panel-window))
      (call-interactively (key-binding (kbd \"C-c p q\")))
      (funcall assert-true (not (potato--panel-window)) \"AC-9 C-c p q deletes panel window\")
      (funcall assert-true (not potato--panel) \"AC-9 C-c p q clears potato--panel\")
      (funcall assert-eq (selected-window) dw \"AC-9 C-c p q focuses dashboard\")
      (funcall assert-true (buffer-live-p org-buf) \"AC-9 .org buffer kept alive without C-x k\")
      (funcall assert-true (not (buffer-local-value 'potato-panel-mode org-buf))
               \"AC-9 C-c p q disables potato-panel-mode\")
      (funcall assert-true (not (local-variable-p 'header-line-format org-buf))
               \"AC-9 C-c p q clears local header-line-format\"))

    ;; 5b. Read-only .org buffer via q and Q
    (potato--panel-show root ticket-id 'ticket t)
    (let* ((pw (potato--panel-window))
           (dw (potato--dashboard-window))
           (org-buf (window-buffer pw)))
      (with-current-buffer org-buf (read-only-mode 1))
      (funcall assert-eq (selected-window) pw \"AC-9 read-only starts in panel\")
      (call-interactively (key-binding (kbd \"q\")))
      (funcall assert-eq (selected-window) dw \"AC-9 q focuses dashboard\")
      (funcall assert-true (window-live-p (potato--panel-window)) \"AC-9 q keeps panel open\")
      ;; Re-select panel and close with Q
      (select-window (potato--panel-window))
      (call-interactively (key-binding (kbd \"Q\")))
      (funcall assert-true (not (potato--panel-window)) \"AC-9 Q deletes panel window\")
      (funcall assert-true (not potato--panel) \"AC-9 Q clears potato--panel\")
      (funcall assert-eq (selected-window) dw \"AC-9 Q focuses dashboard\")
      (funcall assert-true (buffer-live-p org-buf) \"AC-9 .org buffer kept alive\")
      (funcall assert-true (not (buffer-local-value 'potato-panel-mode org-buf))
               \"AC-9 Q disables potato-panel-mode\")
      (funcall assert-true (not (local-variable-p 'header-line-format org-buf))
               \"AC-9 Q clears local header-line-format\"))))" \
  || { echo "FAIL: potato panel check"; exit 1; }
echo OK
