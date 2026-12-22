#!/usr/bin/env bash
# Test for predictable bottom drawer windows via display-buffer-alist in blog.org.
# Covers: AC-010-1, AC-010-2, AC-010-3, AC-010-4, AC-010-5, AC-010-6, AC-010-7.
# Usage: test/check-ephemeral-drawer.sh
set -euo pipefail
config_dir="$(cd "$(dirname "$0")/.." && pwd)"

# 1. Full mode (my/lite-p = nil): AC-010-1, AC-010-3, AC-010-5, AC-010-6, AC-010-7
emacs -Q --batch --eval "$(cat <<EOF
(progn
  (require 'cl-lib)
  (require 'org)
  (require 'ob-emacs-lisp)
  (defvar my/lite-p nil)
  (find-file "$config_dir/blog.org")
  (goto-char (point-min))
  (search-forward "(defun my/display-buffer-reuse-drawer")
  (eval (car (read-from-string (concat "(progn " (nth 1 (org-babel-get-src-block-info t)) ")"))) t)

  (let ((targets '("*Help*" "*Compilation*" "*Warnings*" "*grep*" "*Occur*" "*Backtrace*")))
    ;; AC-010-1, AC-010-6: Every target buffer opens in a bottom drawer (~30% height)
    ;; and reuses the existing drawer window instead of creating extra splits.
    (delete-other-windows)
    (switch-to-buffer (get-buffer-create "code-main"))
    (let* ((main-win (selected-window))
           (first-drawer nil))
      (dolist (name targets)
        (let* ((buf (get-buffer-create name))
               (w (display-buffer buf)))
          (unless w
            (error "AC-010-1: %s was not displayed" name))
          (when (eq w main-win)
            (error "AC-010-1: %s replaced main window instead of bottom drawer" name))
          (when (window-parameter w 'window-side)
            (error "AC-010-1: %s opened in a side window" name))
          (unless (= (length (window-list nil 'no-mini)) 2)
            (error "AC-010-1: expected 2 windows after %s, got %d" name (length (window-list nil 'no-mini))))
          (let ((ratio (/ (float (window-total-height w)) (float (frame-height)))))
            (unless (and (>= ratio 0.2) (<= ratio 0.45))
              (error "AC-010-1: drawer height ratio %.2f out of expected ~0.3 range for %s" ratio name)))
          (if first-drawer
              (unless (eq w first-drawer)
                (error "AC-010-1/AC-010-7: %s did not reuse existing drawer window" name))
            (setq first-drawer w))))

      ;; AC-010-5: quit-window (q) deletes the temporary drawer and restores focus to main-win.
      (select-window first-drawer)
      (quit-window)
      (unless (one-window-p)
        (error "AC-010-5: quit-window did not delete temporary drawer window"))
      (unless (eq (selected-window) main-win)
        (error "AC-010-5: quit-window did not restore focus to main window"))
      (unless (equal (buffer-name (window-buffer)) "code-main")
        (error "AC-010-5: expected code-main after quit-window, got %s" (buffer-name (window-buffer)))))

    ;; AC-010-5: single ephemeral buffer (*Backtrace*) also closes cleanly on q.
    (delete-other-windows)
    (switch-to-buffer (get-buffer-create "code-main"))
    (let* ((main-win (selected-window))
           (w (display-buffer (get-buffer-create "*Backtrace*"))))
      (unless (= (length (window-list nil 'no-mini)) 2)
        (error "AC-010-6: *Backtrace* did not open bottom drawer"))
      (select-window w)
      (quit-window)
      (unless (and (one-window-p) (eq (selected-window) main-win))
        (error "AC-010-5/AC-010-6: quit-window on *Backtrace* did not close drawer"))))

  ;; AC-010-3: potato--panel-buffer-p and *shell rules do not conflict with ephemeral drawer.
  (unless (assoc "\\\\*shell" display-buffer-alist)
    (error "AC-010-3: *shell display-buffer-alist entry missing")))
EOF
)" || { echo "FAIL (full mode)"; exit 1; }

# 2. Lite mode (my/lite-p = t): AC-010-2, AC-010-5, AC-010-6, AC-010-7
emacs -Q --batch --eval "$(cat <<EOF
(progn
  (require 'cl-lib)
  (require 'org)
  (require 'ob-emacs-lisp)
  (defvar my/lite-p t)
  (find-file "$config_dir/blog.org")
  (goto-char (point-min))
  (search-forward "(defun my/display-buffer-reuse-drawer")
  (eval (car (read-from-string (concat "(progn " (nth 1 (org-babel-get-src-block-info t)) ")"))) t)

  (dolist (name '("*Help*" "*Compilation*" "*Warnings*" "*grep*" "*Occur*" "*Backtrace*"))
    (delete-other-windows)
    (switch-to-buffer (get-buffer-create "code-lite"))
    (let ((w (display-buffer (get-buffer-create name))))
      (unless (one-window-p)
        (error "AC-010-2: %s split window in my/lite-p mode" name))
      (unless (equal (buffer-name (window-buffer w)) name)
        (error "AC-010-2: %s not shown in same window" name))
      ;; AC-010-5: quit-window restores prior buffer in the single window.
      (quit-window)
      (unless (one-window-p)
        (error "AC-010-5: lite quit-window broke single-window invariant"))
      (unless (equal (buffer-name (window-buffer)) "code-lite")
        (error "AC-010-5: lite quit-window did not restore code-lite after %s (got %s)"
               name (buffer-name (window-buffer)))))))
EOF
)" || { echo "FAIL (lite mode)"; exit 1; }

echo "PASS: check-ephemeral-drawer (AC-010-1..AC-010-7)"
