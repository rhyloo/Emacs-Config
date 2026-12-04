#!/usr/bin/env bash
# Test for the "org-image-cursor" block of blog.org: the cursor hides while
# point is on an Org inline image (the big white box) and comes back off it.
# Usage: test/check-org-image-cursor.sh
set -euo pipefail
config_dir="$(cd "$(dirname "$0")/.." && pwd)"
emacs -Q --batch --eval "
(progn
  (require 'org) (require 'ob-emacs-lisp)
  (find-file \"$config_dir/blog.org\")
  (org-babel-goto-named-src-block \"org-image-cursor\")
  (eval (car (read-from-string (concat \"(progn \" (nth 1 (org-babel-get-src-block-info t)) \")\"))) t)
  (with-temp-buffer
    (insert \"texto\n[[file:a.png]]\n\")
    (org-mode)
    (unless (memq #'my/org-hide-cursor-on-image post-command-hook) (error \"hook not added\"))
    ;; An inline image is an overlay with an image display spec.
    (overlay-put (make-overlay 7 21) 'display '(image :type png :file \"a.png\"))
    (goto-char 8) (run-hooks 'post-command-hook)
    (unless (null cursor-type) (error \"cursor shown on image: %S\" cursor-type))
    (goto-char 2) (run-hooks 'post-command-hook)
    (when (local-variable-p 'cursor-type) (error \"cursor still hidden off the image\"))))" \
  || { echo FAIL; exit 1; }
echo OK
