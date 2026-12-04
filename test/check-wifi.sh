#!/usr/bin/env bash
# Test for my/wifi-toggle (blog.org, C-c m i on the netbook): with stub "wifi"
# and "sudo" commands, it turns the wifi on when it is off and off when on.
# Usage: test/check-wifi.sh
set -euo pipefail
config_dir="$(cd "$(dirname "$0")/.." && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
printf '#!/bin/sh\ncat "%s/state"\n' "$work" > "$work/wifi"
printf '#!/bin/sh\nprintf "%%s\\n" "$*" > "%s/sudo-args"\n' "$work" > "$work/sudo"
chmod +x "$work/wifi" "$work/sudo"
for state in off on; do
  echo "$state" > "$work/state"
  PATH="$work:$PATH" emacs -Q --batch --eval "
(progn
  (require 'org) (require 'ob-emacs-lisp)
  (find-file \"$config_dir/blog.org\")
  (goto-char (point-min))
  (search-forward \"(defun my/wifi-toggle\")
  (let ((code (nth 1 (org-babel-get-src-block-info t))))
    (with-temp-buffer
      (insert code) (goto-char (point-min))
      (search-forward \"(defun my/wifi-toggle\") (goto-char (match-beginning 0))
      (eval (read (current-buffer)) t)))
  (my/wifi-toggle))" 2>/dev/null
  expected=$([ "$state" = off ] && echo "-n wifi on" || echo "-n wifi off")
  [ "$(cat "$work/sudo-args")" = "$expected" ] || { echo "FAIL: wifi $state -> sudo $(cat "$work/sudo-args")"; exit 1; }
done
echo OK
