#!/usr/bin/env bash
# Test for the "web-sync" block of blog.org (C-c m w s): against a throwaway
# remote, your edits are committed and pushed, but files the server rewrites
# (movies.org, music.org, scripts/*_data.json) never are.
# Usage: test/check-web.sh
set -euo pipefail
config_dir="$(cd "$(dirname "$0")/.." && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
git init -q --bare -b main "$work/remote.git"
git clone -q "$work/remote.git" "$work/web" 2>/dev/null
cd "$work/web"
git config user.name test; git config user.email test@example.com
mkdir scripts; echo a > post.org; echo m > movies.org; echo m > music.org; echo '{}' > scripts/music_data.json
git add -A; git commit -qm init; git push -q origin main
echo b >> post.org; echo nuevo > nuevo.org; echo cambio >> movies.org; echo cambio >> scripts/music_data.json
emacs -Q --batch --eval "
(progn
  (require 'org) (require 'ob-emacs-lisp)
  (find-file \"$config_dir/blog.org\")
  (org-babel-goto-named-src-block \"web-sync\")
  (eval (car (read-from-string (concat \"(progn \" (nth 1 (org-babel-get-src-block-info t)) \")\"))) t)
  (setq my/web-dir \"$work/web/\")
  (my/web-push)
  (let ((proc (get-buffer-process \"*compilation*\")))
    (while (process-live-p proc) (accept-process-output proc 0.1))
    (with-current-buffer \"*compilation*\" (goto-char (point-min)) (unless (search-forward \"finished\" nil t) (error \"push failed: %s\" (buffer-string))))))" \
  || { echo "FAIL: my/web-push did not finish"; exit 1; }
pushed=$(git --git-dir="$work/remote.git" show --name-only --format= main | sort | tr '\n' ' ')
echo "pushed: $pushed"
[ "$pushed" = "nuevo.org post.org " ] || { echo "FAIL: expected only nuevo.org and post.org"; exit 1; }
git status --porcelain | grep -q "movies.org" || { echo "FAIL: local movies.org change lost"; exit 1; }
echo OK
