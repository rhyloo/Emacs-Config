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
mkdir -p "$work/proj"
git -C "$work/proj" init -q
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
            ;; AC-009-1, AC-009-2, AC-009-3, AC-009-4, AC-009-5, AC-009-6
            (let* ((proj-dir (file-name-as-directory (file-truename "$work/proj")))
                   (shell-ok (save-window-excursion
                               (condition-case nil
                                   (let* ((default-directory proj-dir)
                                          (buf (call-interactively #'my/shell-here))
                                          (ok (and (bufferp buf)
                                                   (equal (file-truename (buffer-local-value 'default-directory buf)) proj-dir))))
                                     (let ((kill-buffer-query-functions nil)) (when (buffer-live-p buf) (kill-buffer buf)))
                                     ok)
                                 (error nil))))
                   (potato-ok (save-window-excursion
                                (condition-case nil
                                    (let* ((default-directory proj-dir)
                                           (_ (require 'potato))
                                           (_ (call-interactively #'potato-dashboard))
                                           (ok (and (derived-mode-p 'potato-mode)
                                                    (equal (file-truename potato--root) proj-dir))))
                                      (kill-buffer (current-buffer))
                                      ok)
                                  (error nil)))))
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
                                (progn (require 'undo-tree) undo-tree-auto-save-history)))
                (insert (format "\nnav-lite: winner=%s undo=%s redo=%s wgrep-loaded=%s rg-key=%s eglot-loaded=%s eglot-hooked=%s proj-keys=%s shell-ok=%s potato-ok=%s"
                                (bound-and-true-p winner-mode)
                                (key-binding (kbd "C-c <left>"))
                                (key-binding (kbd "C-c <right>"))
                                (featurep 'wgrep)
                                (key-binding (kbd "C-c g"))
                                (featurep 'eglot)
                                (and (or (memq 'eglot-ensure (bound-and-true-p c-mode-hook))
                                         (memq 'eglot-ensure (bound-and-true-p c++-mode-hook))
                                         (memq 'eglot-ensure (bound-and-true-p python-mode-hook)))
                                     t)
                                (progn (require 'project)
                                       (mapconcat (lambda (e) (format "%c:%s" (nth 2 e) (nth 0 e)))
                                                  project-switch-commands ","))
                                shell-ok
                                potato-ok))))
            (kill-emacs 0))))
EOF
tmux new-session -d -s check-lite -x 200 -y 50 \
  "EMACS_LITE=1 ${EMACS:-emacs} -nw --init-directory $config_dir -l $work/probe.el"
for _ in $(seq 1 300); do [ -f "$work/report.txt" ] && break; sleep 1; done
[ -f "$work/report.txt" ] || { echo "FAIL: no report after 300 s"; exit 1; }
cat "$work/report.txt"; echo
grep -q "^lite=t lsp=nil claude=nil ellama=nil preview=nil forge=nil org=t olivetti=t magit=t gcmh-high=16777216 org-open=org-mode img=400 vscroll=nil hl=nil company=nil diff-hl=nil which-func=nil keys=my/shell-here,my/shell-remote,my/switch-shell,my/web-open,my/web-push,org-toggle-inline-images,my/find-emacs-configuration,my/files-side ivy-rich=nil undo-save=nil$" "$work/report.txt" \
  || { echo "FAIL"; exit 1; }
grep -q "^nav-lite: winner=t undo=winner-undo redo=winner-redo wgrep-loaded=nil rg-key=counsel-rg eglot-loaded=nil eglot-hooked=nil proj-keys=f:project-find-file,g:project-find-regexp,m:magit-status,t:my/shell-here,P:potato-dashboard shell-ok=t potato-ok=t$" "$work/report.txt" \
  || { echo "FAIL: nav-lite"; exit 1; }
echo "OK"
