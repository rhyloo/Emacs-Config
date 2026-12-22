#!/usr/bin/env bash
# Test for the terminal/shell/agy window rules and commands of blog.org.
# Covers: AC-008-1, AC-008-2, AC-008-3, AC-008-4, AC-008-5, AC-008-6, AC-008-7, AC-008-8.
# Usage: test/check-shell-window.sh
set -euo pipefail
config_dir="$(cd "$(dirname "$0")/.." && pwd)"

# 1. Lite mode (my/lite-p = t) and fallback without ghostel: AC-008-1, AC-008-4, AC-008-7, AC-008-8
for lite in nil t; do
emacs -Q --batch --eval "
(progn
  (require 'cl-lib)
  (defvar my/lite-p $lite)
  (require 'org) (require 'ob-emacs-lisp)
  (find-file \"$config_dir/blog.org\")
  (goto-char (point-min))
  (search-forward \"(display-buffer-reuse-window display-buffer-at-bottom)\")
  (eval (car (read-from-string (concat \"(progn \" (nth 1 (org-babel-get-src-block-info t)) \")\"))) t)
  ;; Without ghostel on load-path, both lite=t and lite=nil fall back to shell-mode.
  (switch-to-buffer \"texto\")
  (my/shell-here temporary-file-directory)
  (let ((w (get-buffer-window (seq-find (lambda (b) (string-prefix-p \"*shell\" (buffer-name b))) (buffer-list)))))
    (unless w (error \"shell not shown (lite=%s)\" my/lite-p))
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
    (unless (equal (buffer-name (window-buffer)) \"texto\") (error \"text not shown again\")))
  ;; AC-008-7: my/agy-here signals user-error in lite mode or when ghostel is unavailable.
  (let ((err-signaled nil))
    (condition-case nil
        (my/agy-here temporary-file-directory)
      (user-error (setq err-signaled t)))
    (unless err-signaled (error \"AC-008-7: my/agy-here did not signal user-error (lite=%s)\" my/lite-p)))
  ;; AC-008-7: in lite mode, my/shell-remote falls back to TRAMP shell-mode.
  (when my/lite-p
    (let ((captured nil))
      (cl-letf (((symbol-function 'read-string) (lambda (_prompt default) default))
                ((symbol-function 'my/shell-here) (lambda (dir) (setq captured dir))))
        (my/shell-remote \"myhost\")
        (unless (equal captured \"/ssh:myhost:~/\")
          (error \"AC-008-7: expected TRAMP fallback path, got %S\" captured))))))" \
  || { echo "FAIL (fallback lite=$lite)"; exit 1; }
done

# 2. Full mode (my/lite-p = nil) with ghostel available: AC-008-1, AC-008-2, AC-008-3, AC-008-4, AC-008-6, AC-008-7, AC-008-8
emacs -Q --batch --eval "
(progn
  (require 'cl-lib)
  (defvar my/lite-p nil)
  (defvar test--exec-log nil)
  ;; Minimal ghostel stub matching ghostel-create / ghostel-exec / ghostel-mode-hook / kill-on-exit
  (define-derived-mode ghostel-mode fundamental-mode \"Ghostel\")
  (defun ghostel--spawn-stub (buf cmd args)
    (with-current-buffer buf
      (ghostel-mode)
      (let ((proc (make-process
                   :name (buffer-name buf)
                   :buffer buf
                   :command (list \"/bin/sh\" \"-c\" \"read _\")
                   :sentinel (lambda (p _ev)
                               (when (and (memq (process-status p) '(exit signal))
                                          (buffer-live-p (process-buffer p)))
                                 (kill-buffer (process-buffer p)))))))
        (set-process-query-on-exit-flag proc nil)
        (push (list (buffer-name buf) cmd args default-directory) test--exec-log)
        proc)))
  (defun ghostel-create (&optional name _display _identity)
    (let ((buf (generate-new-buffer (or name \"*ghostel*\"))))
      (ghostel--spawn-stub buf \"shell\" nil)
      buf))
  (defun ghostel-exec (buffer program &optional args _identity)
    (ghostel--spawn-stub buffer program args))
  (provide 'ghostel)

  (require 'org) (require 'ob-emacs-lisp)
  (find-file \"$config_dir/blog.org\")
  (goto-char (point-min))
  (search-forward \"(display-buffer-reuse-window display-buffer-at-bottom)\")
  (eval (car (read-from-string (concat \"(progn \" (nth 1 (org-babel-get-src-block-info t)) \")\"))) t)

  ;; AC-008-1: my/shell-here opens *term:local:<dir>* in a bottom non-side window
  (delete-other-windows)
  (switch-to-buffer \"texto\")
  (let* ((buf (my/shell-here temporary-file-directory))
         (w (get-buffer-window buf)))
    (unless (equal (buffer-name buf)
                   (format \"*term:local:%s*\" (file-name-nondirectory (directory-file-name temporary-file-directory))))
      (error \"AC-008-1: unexpected buffer name %s\" (buffer-name buf)))
    (unless w (error \"AC-008-1: term window not shown\"))
    (when (window-parameter w 'window-side) (error \"AC-008-1: term is in a side window\"))
    (when (one-window-p) (error \"AC-008-1: expected split bottom window\"))
    ;; AC-008-6: exiting ghostel process kills buffer and closes its own window
    (process-send-string (get-buffer-process buf) \"\\n\")
    (while (and (buffer-live-p buf) (get-buffer-process buf) (process-live-p (get-buffer-process buf)))
      (accept-process-output nil 0.05))
    (accept-process-output nil 0.1)
    (when (buffer-live-p buf) (error \"AC-008-6: *term:* buffer still alive after exit\"))
    (unless (one-window-p) (error \"AC-008-6: *term:* window still open after exit\")))

  ;; AC-008-2: my/shell-remote launches native ssh <host> in *term:<host>* without TRAMP
  (setq test--exec-log nil)
  (let* ((buf (my/shell-remote \"prodbox\"))
         (entry (car test--exec-log)))
    (unless (equal (buffer-name buf) \"*term:prodbox*\")
      (error \"AC-008-2: unexpected remote buffer %s\" (buffer-name buf)))
    (unless (and (equal (nth 1 entry) \"ssh\") (equal (nth 2 entry) '(\"prodbox\")))
      (error \"AC-008-2: expected native ssh prodbox, got %S\" entry))
    (kill-buffer buf))

  ;; AC-008-7: my/agy-here signals user-error when agy is not in PATH
  (cl-letf (((symbol-function 'executable-find) (lambda (_) nil)))
    (let ((err-signaled nil))
      (condition-case nil
          (my/agy-here temporary-file-directory)
        (user-error (setq err-signaled t)))
      (unless err-signaled (error \"AC-008-7: my/agy-here did not signal user-error when agy missing\"))))

  ;; AC-008-3 & AC-008-6: my/agy-here opens *agy:<project>* in a right-side window and cleans up on exit
  (delete-other-windows)
  (switch-to-buffer \"texto\")
  (cl-letf (((symbol-function 'executable-find) (lambda (cmd) (when (equal cmd \"agy\") \"/usr/bin/agy\"))))
    (let* ((buf (my/agy-here temporary-file-directory))
           (w (get-buffer-window buf))
           (entry (car test--exec-log)))
      (unless (equal (buffer-name buf)
                     (format \"*agy:%s*\" (file-name-nondirectory (directory-file-name temporary-file-directory))))
        (error \"AC-008-3: unexpected agy buffer %s\" (buffer-name buf)))
      (unless (equal (nth 1 entry) \"agy\")
        (error \"AC-008-3: expected agy exec, got %S\" entry))
      (unless w (error \"AC-008-3: agy window not shown\"))
      (when (one-window-p) (error \"AC-008-3: expected right-side split window\"))
      (process-send-string (get-buffer-process buf) \"\\n\")
      (while (and (buffer-live-p buf) (get-buffer-process buf) (process-live-p (get-buffer-process buf)))
        (accept-process-output nil 0.05))
      (accept-process-output nil 0.1)
      (when (buffer-live-p buf) (error \"AC-008-6: *agy:* buffer still alive after exit\"))
      (unless (one-window-p) (error \"AC-008-6: *agy:* window still open after exit\"))))

  ;; AC-008-4: my/switch-shell lists *term:*, *agy:*, and *shell* buffers with live default-directory
  (let ((b1 (get-buffer-create \"*term:local:alpha*\"))
        (b2 (get-buffer-create \"*agy:beta*\"))
        (b3 (get-buffer-create \"*shell:local:gamma*\"))
        (seen nil))
    (with-current-buffer b1 (setq default-directory \"/tmp/alpha/\"))
    (with-current-buffer b2 (setq default-directory \"/tmp/beta/\"))
    (with-current-buffer b3 (setq default-directory \"/tmp/gamma/\"))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt collection &rest _)
                 (setq seen (mapcar #'car collection))
                 (car seen))))
      (my/switch-shell))
    (unless (and (cl-some (lambda (s) (and (string-match-p \"\\\\*term:local:alpha\\\\*\" s) (string-match-p \"/tmp/alpha/\" s))) seen)
                 (cl-some (lambda (s) (and (string-match-p \"\\\\*agy:beta\\\\*\" s) (string-match-p \"/tmp/beta/\" s))) seen)
                 (cl-some (lambda (s) (and (string-match-p \"\\\\*shell:local:gamma\\\\*\" s) (string-match-p \"/tmp/gamma/\" s))) seen))
      (error \"AC-008-4: my/switch-shell missing expected buffers: %S\" seen))
    (kill-buffer b1) (kill-buffer b2) (kill-buffer b3))
  ;; AC-008-4: my/switch-shell falls back to my/shell-here when no shell/term/agy buffers exist
  (let ((called nil))
    (cl-letf (((symbol-function 'my/shell-here) (lambda (&rest _) (interactive) (setq called t))))
      (my/switch-shell))
    (unless called (error \"AC-008-4: my/switch-shell did not fall back to my/shell-here\"))))" \
  || { echo "FAIL (full mode)"; exit 1; }

echo OK
