#!/usr/bin/env bash
# Test for my/web-new-post (C-c m w n, "web-sync" block of blog.org): the
# draft gets every header, the cover is copied next to it, and an existing
# post is never overwritten.
# Usage: test/check-new-post.sh
set -euo pipefail
config_dir="$(cd "$(dirname "$0")/.." && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
mkdir -p "$work/web/blog"; echo jpg > "$work/foto.jpg"
emacs -Q --batch --eval "
(progn
  (require 'org) (require 'ob-emacs-lisp)
  (find-file \"$config_dir/blog.org\")
  (org-babel-goto-named-src-block \"web-sync\")
  (eval (car (read-from-string (concat \"(progn \" (nth 1 (org-babel-get-src-block-info t)) \")\"))) t)
  (setq my/web-dir \"$work/web/\")
  (cl-assert (equal (my/web--slug \"  ¿Cómo hago mi CV?  \") \"como-hago-mi-cv\"))
  (my/web-new-post \"Mi post\" \"Una prueba\" \"mi-post\" \"$work/foto.jpg\")
  (my/web-new-post \"Sin portada\" \"Otra\" \"sin-portada\" \"\")
  (cl-assert (condition-case nil (progn (my/web-new-post \"Mi post\" \"x\" \"mi-post\" \"\") nil) (user-error t))))" \
  || { echo "FAIL: emacs"; exit 1; }
post="$work/web/blog/mi-post-draft.org"
for h in '#+title: Mi post' '#+author: Rhyloo' '#+cover_image: files/mi-post/foto.jpg' '#+description: Una prueba' '#+OPTIONS: broken-links:t htmlize-source:t ^:nil num:nil toc:nil \n:t'; do
  grep -qxF "$h" "$post" || { echo "FAIL: missing '$h'"; cat "$post"; exit 1; }
done
grep -qE '^#\+date: <[0-9]{4}-[0-9]{2}-[0-9]{2} .+>$' "$post" || { echo "FAIL: date"; exit 1; }
grep -qE '^#\+last_modified: [0-9-]+ [0-9:]+$' "$post" || { echo "FAIL: last_modified"; exit 1; }
cmp -s "$work/foto.jpg" "$work/web/blog/files/mi-post/foto.jpg" || { echo "FAIL: cover not copied"; exit 1; }
! grep -q cover_image "$work/web/blog/sin-portada-draft.org" || { echo "FAIL: cover without image"; exit 1; }
echo OK
