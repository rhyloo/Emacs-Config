#!/usr/bin/env bash
# Test for the shell window rule of blog.org. On the PC, C-c m t opens the
# shell in an ordinary window below (not a locked side window), so C-x 1 works
# on it; on the netbook (my/lite-p) it takes the current window. Ending the
# shell kills its buffer and closes the window it opened (the netbook's
# window stays and shows the text again).
# Usage: test/check-shell-window.sh
set -euo pipefail
config_dir="$(cd "$(dirname "$0")/.." && pwd)"
for lite in nil t; do
emacs -Q --batch --eval "
(progn
  (defvar my/lite-p $lite)
  (require 'org) (require 'ob-emacs-lisp)
  (find-file \"$config_dir/blog.org\")
  (goto-char (point-min))
  (search-forward \"(display-buffer-reuse-window display-buffer-at-bottom)\")
  (eval (car (read-from-string (concat \"(progn \" (nth 1 (org-babel-get-src-block-info t)) \")\"))) t)
  (switch-to-buffer \"texto\")
  (my/shell-here temporary-file-directory)
  (let ((w (get-buffer-window (seq-find (lambda (b) (string-prefix-p \"*shell\" (buffer-name b))) (buffer-list)))))
    (unless w (error \"shell not shown\"))
    (when (window-parameter w 'window-side) (error \"shell is in a side window\"))
    (unless (eq my/lite-p (one-window-p)) (error \"lite=%s but windows=%d\" my/lite-p (length (window-list))))
    (select-window w) (delete-other-windows)
    (unless (one-window-p) (error \"C-x 1 failed\")))
  ;; Ending the shell kills its buffer and closes the window it opened.
  (switch-to-buffer \"texto\")
  (let* ((buf (my/shell-here (expand-file-name \"..\" temporary-file-directory)))
         (proc (get-buffer-process buf)))
    (process-send-string proc \"exit\\n\")
    (while (process-live-p proc) (accept-process-output proc 0.1))
    (accept-process-output nil 0.2)
    (when (buffer-live-p buf) (error \"shell buffer still alive\"))
    (unless (one-window-p) (error \"shell window still open\"))
    (unless (equal (buffer-name (window-buffer)) \"texto\") (error \"text not shown again\"))))" \
  || { echo "FAIL (lite=$lite)"; exit 1; }
done
echo OK
