#!/usr/bin/env bash
# Smoke test for light mode (my/lite-p, early-init.el): start the configuration
# with EMACS_LITE=1 in a hidden terminal (tmux) and check that the heavy
# packages are left out while the writing ones still load.
# Usage: test/check-lite.sh
set -euo pipefail
config_dir="$(cd "$(dirname "$0")/.." && pwd)"
work="$(mktemp -d)"
trap 'tmux kill-session -t check-lite 2>/dev/null || true; rm -rf "$work"' EXIT
printf '* prueba\n' > "$work/p.org"
cat > "$work/probe.el" <<EOF
(require 'cl-lib)
;; Same wait as check-config.el: until every Elpaca order is done.
(run-with-timer 1 0.5
          (lambda ()
           (when (cl-every (lambda (c)
                             (let ((e (if (consp c) (cdr c) c)))
                               (memq (if (fboundp 'elpaca--status) (elpaca--status e) (elpaca<-status e))
                                     '(finished failed))))
                           (elpaca--queued))
            (with-temp-file "$work/report.txt"
              (insert (format "lite=%s lsp=%s claude=%s ellama=%s preview=%s forge=%s org=%s olivetti=%s magit=%s gcmh-high=%s org-open=%s img=%s vscroll=%s hl=%s company=%s diff-hl=%s which-func=%s keys=%s ivy-rich=%s undo-save=%s"
                              my/lite-p (fboundp 'lsp) (fboundp 'claude-code-ide-menu)
                              (fboundp 'ellama-chat) (and (locate-library "markdown-preview-mode") t)  ; markdown-mode's :bind leaves an autoload stub
                              (fboundp 'forge-dispatch) (fboundp 'org-mode)
                              (fboundp 'olivetti-mode) (fboundp 'magit-status)
                              (bound-and-true-p gcmh-high-cons-threshold)
                              ;; Opening and killing a .org file must work (an Org snapshot broke both).
                              (condition-case err
                                  (let* ((b (find-file-noselect "$work/p.org")) (m (buffer-local-value (quote major-mode) b))) (kill-buffer b) m)
                                (error err))
                              ;; Netbook redisplay: small images, cheap scrolling (read after Org loads).
                              (bound-and-true-p org-image-actual-width) auto-window-vscroll
                              (bound-and-true-p global-hl-line-mode)
                              (bound-and-true-p global-company-mode) (bound-and-true-p global-diff-hl-mode)
                              (bound-and-true-p which-function-mode)
                              (mapconcat (lambda (k) (format "%s" (key-binding (kbd k))))
                                         '("C-c m t" "C-c m T" "C-c m s" "C-c m w o" "C-c m w s" "C-c m w d" "C-c m c" "C-c m f") ",")
                              (bound-and-true-p ivy-rich-mode)
                              (progn (require 'undo-tree) undo-tree-auto-save-history))))
            (kill-emacs 0))))
EOF
tmux new-session -d -s check-lite -x 200 -y 50 \
  "EMACS_LITE=1 ${EMACS:-emacs} -nw --init-directory $config_dir -l $work/probe.el"
for _ in $(seq 1 300); do [ -f "$work/report.txt" ] && break; sleep 1; done
[ -f "$work/report.txt" ] || { echo "FAIL: no report after 300 s"; exit 1; }
cat "$work/report.txt"; echo
grep -q "^lite=t lsp=nil claude=nil ellama=nil preview=nil forge=nil org=t olivetti=t magit=t gcmh-high=16777216 org-open=org-mode img=400 vscroll=nil hl=nil company=nil diff-hl=nil which-func=nil keys=my/shell-here,my/shell-remote,my/switch-shell,my/web-open,my/web-push,org-toggle-inline-images,my/find-emacs-configuration,my/files-side ivy-rich=nil undo-save=nil$" "$work/report.txt" \
  || { echo "FAIL"; exit 1; }
echo "OK"
