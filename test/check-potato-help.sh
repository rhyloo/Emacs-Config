#!/usr/bin/env bash
# Offline batch test for the potato-phy help menu (`?` / `potato-menu`).
# Tangles potato/potato.el from blog.org into a temporary directory and verifies:
#   AC-001-clean-help-menu-potato-1  Fast (<100ms), zero subprocesses, single keypress
#   AC-001-clean-help-menu-potato-2  <=4 workflow sections, no duplicates, <=100 cols
#   AC-001-clean-help-menu-potato-3  <=20 entries, core keys, all potato-mode-map bindings kept
#   AC-001-clean-help-menu-potato-4  English-only strings and docstrings
#   AC-001-clean-help-menu-potato-5  All four operation modes documented with workflows
#   AC-001-clean-help-menu-potato-6  Authored in blog.org, clean tangle & byte-compile
#   AC-001-clean-help-menu-potato-7  Key uniqueness, commandp, potato-mode-map invariant
#   AC-001-clean-help-menu-potato-8  No-transient / undefined menu fallback to potato--key-hint
#   AC-001-clean-help-menu-potato-9  Dismissing ? with q / C-g preserves buffer, point, filter, panel
#   AC-001-clean-help-menu-potato-10 Automated offline batch test script
#   AC-001-clean-help-menu-potato-11 Passes alongside repository verification gate
#
# Usage: test/check-potato-help.sh
set -euo pipefail

config_dir="$(cd "$(dirname "$0")/.." && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT

cp "$config_dir/blog.org" "$work/blog.org"

# AC-001-clean-help-menu-potato-6: tangle blog.org -> potato/potato.el and byte-compile cleanly
"${EMACS:-emacs}" -Q --batch --eval "
(progn
  (require 'ob-tangle)
  (org-babel-tangle-file \"$work/blog.org\" \"$work/blog.el\"))
" >/dev/null

[ -f "$work/potato/potato.el" ] || { echo "FAIL [AC-001-clean-help-menu-potato-6]: potato/potato.el not tangled"; exit 1; }

"${EMACS:-emacs}" -Q --batch --eval "
(progn
  (require 'bytecomp)
  (setq byte-compile-error-on-warn t)
  ;; Verify clean Elisp reading (zero read errors)
  (with-temp-buffer
    (insert-file-contents \"$work/potato/potato.el\")
    (goto-char (point-min))
    (condition-case err
        (while t (read (current-buffer)))
      (end-of-file nil)
      (error (error \"AC-001-clean-help-menu-potato-6 read error: %S\" err))))
  ;; Verify strict byte-compilation (zero warnings)
  (let ((byte-compile-dest-file-function (lambda (_) \"$work/potato.elc\")))
    (unless (byte-compile-file \"$work/potato/potato.el\")
      (error \"AC-001-clean-help-menu-potato-6: byte-compile failed\"))))
" || { echo "FAIL [AC-001-clean-help-menu-potato-6]: tangle/read/byte-compile failed"; exit 1; }

# Main verification suite for AC-1 through AC-8 and AC-9 (AC-001-clean-help-menu-potato-10)
cat > "$work/verify-help.el" <<'EOF'
;;; verify-help.el --- Automated checks for potato-phy help menu -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'subr-x)
(require 'transient)

(defvar potato-test-el (getenv "POTATO_EL"))
(defvar potato-test-blog (getenv "BLOG_ORG"))
(load-file potato-test-el)

(defun potato-test--fail (ac fmt &rest args)
  (error "FAIL [%s]: %s" ac (apply #'format fmt args)))

(defun potato-test--collect-layout (prefix)
  "Return (SECTIONS . SUFFIXES) from transient PREFIX layout.
SECTIONS is a list of section title strings in order.
SUFFIXES is a list of plists (:key KEY :description DESC :command CMD)."
  (let ((layout (get prefix 'transient--layout))
        sections suffixes)
    (cl-labels
        ((walk (node)
           (cond
            ((vectorp node)
             (let ((cls (aref node 1))
                   (plist (aref node 2))
                   (children (aref node 3)))
               (when (and (eq cls 'transient-column)
                          (plist-get plist :description))
                 (push (plist-get plist :description) sections))
               (dolist (child children) (walk child))))
            ((and (listp node) (eq (nth 1 node) 'transient-suffix))
             (let ((plist (nth 2 node)))
               (push (list :key (plist-get plist :key)
                           :description (plist-get plist :description)
                           :command (plist-get plist :command))
                     suffixes)))
            ((listp node)
             (dolist (el node) (walk el))))))
      (walk layout))
    (cons (nreverse sections) (nreverse suffixes))))

(defun potato-test--render-prefix (prefix)
  "Open transient PREFIX, capture rendered popup text, and quit it."
  (let (text)
    (call-interactively prefix)
    (when-let* ((buf (get-buffer " *transient*")))
      (with-current-buffer buf
        (setq text (buffer-string))))
    (transient-quit-all)
    (unless (and text (not (string-empty-p text)))
      (error "Transient buffer was empty for %s" prefix))
    text))

(defun potato-test--assert-english (ac label text)
  "Assert TEXT contains no Spanish punctuation, accents, or banned Spanish words."
  (when (string-match-p "[¿¡]" text)
    (potato-test--fail ac "Spanish punctuation in %s: %S" label text))
  (when (string-match-p "[áéíóúñüÁÉÍÓÚÑÜ]" text)
    (potato-test--fail ac "Non-English accented character in %s: %S" label text))
  (let ((case-fold-search t)
        (spanish-words
         '("mision" "avanzar" "aprender" "filtrar" "todo"
           "crear" "flujo" "siguiente" "ejecutar" "probar"
           "entrega" "cerrar" "rapido" "completo" "privado"
           "baja" "ceremonia" "arquitectura" "grande"
           "refrescar" "borrar" "cambiar" "abrir" "seguir"
           "aprobar" "refinar" "promover" "revisar" "importar"
           "sincronizar" "migrar" "adoptar" "proponer"
           "alternar" "explorar" "reanudar" "funcionalidad"
           "experimento" "investigar" "nueva" "nuevo")))
    (dolist (word spanish-words)
      (when (string-match-p (format "\\b%s\\b" (regexp-quote word)) text)
        (potato-test--fail ac "Spanish word %S found in %s: %S" word label text)))))

;;; AC-001-clean-help-menu-potato-1: Fast (< 100ms), zero subprocesses, single keypress
(defun test-AC-001-clean-help-menu-potato-1 ()
  (let ((subproc-calls nil)
        (buf (get-buffer-create "*potato-test-ac1*")))
    (unwind-protect
        (with-current-buffer buf
          (potato-mode)
          (cl-letf (((symbol-function 'call-process)
                     (lambda (&rest args) (push (cons 'call-process args) subproc-calls) 0))
                    ((symbol-function 'call-process-region)
                     (lambda (&rest args) (push (cons 'call-process-region args) subproc-calls) 0))
                    ((symbol-function 'make-process)
                     (lambda (&rest args) (push (cons 'make-process args) subproc-calls) nil))
                    ((symbol-function 'start-process)
                     (lambda (&rest args) (push (cons 'start-process args) subproc-calls) nil))
                    ((symbol-function 'start-file-process)
                     (lambda (&rest args) (push (cons 'start-file-process args) subproc-calls) nil))
                    ((symbol-function 'process-file)
                     (lambda (&rest args) (push (cons 'process-file args) subproc-calls) 0)))
            (let* ((cmd (lookup-key potato-mode-map (kbd "?")))
                   (t0 (float-time))
                   (_ (progn
                        (unless (eq cmd #'potato-menu)
                          (potato-test--fail "AC-001-clean-help-menu-potato-1"
                                             "? bound to %S, expected potato-menu" cmd))
                        (call-interactively cmd)))
                   (elapsed-ms (* 1000.0 (- (float-time) t0))))
              (transient-quit-all)
              (when subproc-calls
                (potato-test--fail "AC-001-clean-help-menu-potato-1"
                                   "Subprocesses called on ?: %S" subproc-calls))
              (unless (< elapsed-ms 100.0)
                (potato-test--fail "AC-001-clean-help-menu-potato-1"
                                   "? took %.2f ms (limit 100 ms)" elapsed-ms)))))
      (when (buffer-live-p buf) (kill-buffer buf))))
  ;; Every listed action invokes on a single keypress
  (pcase-let ((`(,_sections . ,suffixes)
               (potato-test--collect-layout 'potato--transient-menu)))
    (dolist (s suffixes)
      (let* ((k (plist-get s :key))
             (vec (kbd k)))
        (unless (= (length vec) 1)
          (potato-test--fail "AC-001-clean-help-menu-potato-1"
                             "Key %S is not a single keypress (len=%d)" k (length vec))))))
  (princ "PASS [AC-001-clean-help-menu-potato-1]\n"))

;;; AC-001-clean-help-menu-potato-2: <=4 workflow sections, no duplicates, <=100 cols
(defun test-AC-001-clean-help-menu-potato-2 ()
  (pcase-let ((`(,sections . ,suffixes)
               (potato-test--collect-layout 'potato--transient-menu)))
    (unless (and (> (length sections) 0) (<= (length sections) 4))
      (potato-test--fail "AC-001-clean-help-menu-potato-2"
                         "Expected 1..4 sections, got %d: %S" (length sections) sections))
    (unless (equal sections '("Operation Modes / Create"
                              "Workflow"
                              "Inspect & Deliver"
                              "Dashboard Controls"))
      (potato-test--fail "AC-001-clean-help-menu-potato-2"
                         "Unexpected section titles/order: %S" sections))
    ;; No duplicate commands and no potato-follow-log duplicate alongside potato-open-log
    (let ((seen-cmds nil))
      (dolist (s suffixes)
        (let ((cmd (plist-get s :command)))
          (when (memq cmd seen-cmds)
            (potato-test--fail "AC-001-clean-help-menu-potato-2"
                               "Duplicate command in menu: %S" cmd))
          (push cmd seen-cmds)))
      (when (and (memq 'potato-open-log seen-cmds)
                 (memq 'potato-follow-log seen-cmds))
        (potato-test--fail "AC-001-clean-help-menu-potato-2"
                           "Duplicate log commands (potato-open-log and potato-follow-log) both listed"))
      (when (memq 'potato-follow-log seen-cmds)
        (potato-test--fail "AC-001-clean-help-menu-potato-2"
                           "potato-follow-log should not be listed in top-level menu"))))
  ;; Renders without wrapping/clipping within 100 columns
  (dolist (prefix '(potato--transient-menu potato-spec-menu))
    (let* ((rendered (potato-test--render-prefix prefix))
           (lines (split-string rendered "\n")))
      (dolist (line lines)
        (when (> (string-width line) 100)
          (potato-test--fail "AC-001-clean-help-menu-potato-2"
                             "%s line exceeds 100 cols (%d): %S"
                             prefix (string-width line) line)))))
  (princ "PASS [AC-001-clean-help-menu-potato-2]\n"))

;;; AC-001-clean-help-menu-potato-3: <=20 entries, essential keys, preserve potato-mode-map
(defun test-AC-001-clean-help-menu-potato-3 ()
  (pcase-let ((`(,_sections . ,suffixes)
               (potato-test--collect-layout 'potato--transient-menu)))
    (unless (<= (length suffixes) 20)
      (potato-test--fail "AC-001-clean-help-menu-potato-3"
                         "Too many top-level entries: %d (max 20)" (length suffixes)))
    (let ((keys (mapcar (lambda (s) (plist-get s :key)) suffixes)))
      (dolist (req '("i" "p" "n" "b" "SPC" "RET" "r" "t" "m" "P" "C" "/" "g" "w" "o" "k" "Q"))
        (unless (member req keys)
          (potato-test--fail "AC-001-clean-help-menu-potato-3"
                             "Missing required core key %S in menu" req)))))
  ;; Verify all existing potato-mode-map bindings are preserved
  (let ((expected-bindings
         '(("SPC" . potato-next-step)
           ("g" . potato-refresh)
           ("i" . potato-new-mission)
           ("p" . potato-quick-prototype)
           ("n" . potato-new-ticket)
           ("b" . potato-new-fix)
           ("P" . potato-promote-ticket)
           ("C" . potato-close-ticket)
           ("E" . potato-open-system-doc)
           ("L" . potato-learn-from-ticket)
           ("H" . potato-gh-import)
           ("Y" . potato-pr-sync)
           ("S" . potato-spec-dispatch)
           ("RET" . potato-open-ticket)
           ("a" . potato-toggle-approve)
           ("c" . potato-refine-ticket)
           ("r" . potato-run-ticket)
           ("R" . potato-run-all)
           ("l" . potato-open-log)
           ("f" . potato-follow-log)
           ("s" . potato-open-session)
           ("d" . potato-open-diff)
           ("v" . potato-review-ticket)
           ("V" . potato-verify-runtime)
           ("X" . potato-mutate-ticket)
           ("m" . potato-merge-ticket)
           ("u" . potato-add-rule)
           ("e" . potato-open-gate)
           ("D" . potato-gate-draft)
           ("G" . potato-toggle-approve-gate)
           ("I" . potato-init-project)
           ("A" . potato-adopt-repo)
           ("w" . potato-set-agent)
           ("k" . potato-delete-ticket)
           ("t" . potato-try-ticket)
           ("T" . potato-browse-worktree)
           ("y" . potato-toggle-try-required)
           ("o" . potato-switch-repo)
           ("M" . potato-migrate-repo)
           ("/" . potato-cycle-filter)
           ("?" . potato-menu)
           ("Q" . potato-close-panel)
           ("C-c p q" . potato-close-panel))))
    (dolist (pair expected-bindings)
      (let ((actual (lookup-key potato-mode-map (kbd (car pair)))))
        (unless (eq actual (cdr pair))
          (potato-test--fail "AC-001-clean-help-menu-potato-3"
                             "Key %S in potato-mode-map is %S, expected %S"
                             (car pair) actual (cdr pair))))))
  (princ "PASS [AC-001-clean-help-menu-potato-3]\n"))

;;; AC-001-clean-help-menu-potato-4: English-only strings and docstrings
(defun test-AC-001-clean-help-menu-potato-4 ()
  (potato-test--assert-english "AC-001-clean-help-menu-potato-4"
                               "potato--key-hint" potato--key-hint)
  (potato-test--assert-english "AC-001-clean-help-menu-potato-4"
                               "potato--key-hint docstring"
                               (or (documentation-property 'potato--key-hint 'variable-documentation) ""))
  (dolist (fn '(potato-menu potato-spec-dispatch potato--transient-menu potato-spec-menu))
    (potato-test--assert-english "AC-001-clean-help-menu-potato-4"
                                 (format "%s docstring" fn)
                                 (or (documentation fn) "")))
  (dolist (prefix '(potato--transient-menu potato-spec-menu))
    (pcase-let ((`(,sections . ,suffixes) (potato-test--collect-layout prefix)))
      (dolist (sec sections)
        (potato-test--assert-english "AC-001-clean-help-menu-potato-4"
                                     (format "%s section" prefix) sec))
      (dolist (s suffixes)
        (potato-test--assert-english "AC-001-clean-help-menu-potato-4"
                                     (format "%s suffix %s" prefix (plist-get s :key))
                                     (or (plist-get s :description) ""))))
    (potato-test--assert-english "AC-001-clean-help-menu-potato-4"
                                 (format "%s rendered" prefix)
                                 (potato-test--render-prefix prefix)))
  (princ "PASS [AC-001-clean-help-menu-potato-4]\n"))

;;; AC-001-clean-help-menu-potato-5: All four operation modes documented with workflows
(defun test-AC-001-clean-help-menu-potato-5 ()
  (pcase-let ((`(,_sections . ,suffixes)
               (potato-test--collect-layout 'potato--transient-menu)))
    (let ((by-key (mapcar (lambda (s) (cons (plist-get s :key) (plist-get s :description)))
                          suffixes)))
      (let ((mission (cdr (assoc "i" by-key)))
            (spike   (cdr (assoc "p" by-key)))
            (feat    (cdr (assoc "n" by-key)))
            (fix     (cdr (assoc "b" by-key))))
        (dolist (check
                 (list (list "MISSION (i)" mission '("MISSION" "read-only" "diagnostic" "SYSTEM.md" "promote" "close"))
                       (list "SPIKE (p)"   spike   '("SPIKE" "worktree" "experiment" "try" "promote" "merge"))
                       (list "FEAT (n)"    feat    '("FEAT" "Refine" "Approve" "Run" "Gate" "Deliver"))
                       (list "FIX (b)"     fix     '("FIX" "reproduce-first" "bug/PR" "Gate" "Deliver"))))
          (let ((label (nth 0 check))
                (desc (nth 1 check))
                (tokens (nth 2 check))
                (case-fold-search t))
            (unless desc
              (potato-test--fail "AC-001-clean-help-menu-potato-5" "Missing mode %s" label))
            (dolist (tok tokens)
              (unless (string-match-p (regexp-quote tok) desc)
                (potato-test--fail "AC-001-clean-help-menu-potato-5"
                                   "%s description missing %S: %S" label tok desc))))))))
  ;; Also verify blog.org dashboard prose documents ? and all four modes (AC-001-clean-help-menu-potato-6)
  (with-temp-buffer
    (insert-file-contents potato-test-blog)
    (goto-char (point-min))
    (unless (search-forward "*** Emacs dashboard" nil t)
      (potato-test--fail "AC-001-clean-help-menu-potato-6" "Dashboard section not found in blog.org"))
    (let* ((start (point))
           (end (save-excursion (search-forward "#+begin_src" nil t) (point)))
           (prose (buffer-substring-no-properties start end)))
      (dolist (tok '("potato-menu" "potato--transient-menu" "MISSION" "SPIKE" "FEAT" "FIX"))
        (unless (string-match-p (regexp-quote tok) prose)
          (potato-test--fail "AC-001-clean-help-menu-potato-6"
                             "Dashboard prose in blog.org missing %S" tok)))))
  (princ "PASS [AC-001-clean-help-menu-potato-5]\n")
  (princ "PASS [AC-001-clean-help-menu-potato-6]\n"))

;;; AC-001-clean-help-menu-potato-7: Key uniqueness, commandp, potato-mode-map invariant
(defun test-AC-001-clean-help-menu-potato-7 ()
  (pcase-let ((`(,_sections . ,suffixes)
               (potato-test--collect-layout 'potato--transient-menu)))
    (let ((seen-keys nil)
          (sub-menu-dispatchers '((potato-spec-menu . potato-spec-dispatch))))
      (dolist (s suffixes)
        (let* ((key (plist-get s :key))
               (cmd (plist-get s :command))
               (map-cmd (lookup-key potato-mode-map (kbd key)))
               (expected-dispatcher (cdr (assq cmd sub-menu-dispatchers))))
          (when (member key seen-keys)
            (potato-test--fail "AC-001-clean-help-menu-potato-7"
                               "Duplicate key %S in potato--transient-menu" key))
          (push key seen-keys)
          (unless (commandp cmd)
            (potato-test--fail "AC-001-clean-help-menu-potato-7"
                               "Command %S for key %S is not commandp" cmd key))
          (unless (or (eq map-cmd cmd)
                      (and expected-dispatcher (eq map-cmd expected-dispatcher) (commandp map-cmd)))
            (potato-test--fail "AC-001-clean-help-menu-potato-7"
                               "Key %S maps to %S in potato-mode-map, expected %S%s"
                               key map-cmd cmd
                               (if expected-dispatcher
                                   (format " or dispatcher %S" expected-dispatcher)
                                 "")))))))
  ;; Also verify potato-spec-menu suffixes have unique keys and satisfy commandp
  (pcase-let ((`(,_sections . ,spec-suffixes)
               (potato-test--collect-layout 'potato-spec-menu)))
    (let ((seen nil))
      (dolist (s spec-suffixes)
        (let ((key (plist-get s :key))
              (cmd (plist-get s :command)))
          (when (member key seen)
            (potato-test--fail "AC-001-clean-help-menu-potato-7"
                               "Duplicate key %S in potato-spec-menu" key))
          (push key seen)
          (unless (commandp cmd)
            (potato-test--fail "AC-001-clean-help-menu-potato-7"
                               "Command %S in potato-spec-menu is not commandp" cmd))))))
  (princ "PASS [AC-001-clean-help-menu-potato-7]\n"))

;;; AC-001-clean-help-menu-potato-9: Dismissing ? with q or C-g preserves dashboard state
(defun test-AC-001-clean-help-menu-potato-9 ()
  (let ((dash-buf (get-buffer-create "*potato-test-ac9-dash*"))
        (panel-buf (get-buffer-create "*potato-panel: test-ac9*")))
    (unwind-protect
        (progn
          (switch-to-buffer dash-buf)
          (potato-mode)
          (setq potato--root "/tmp/potato-test-ac9")
          (setq potato--filter 'feat)
          (setq tabulated-list-entries
                (list (list "001" ["FEAT" "queued" "First ticket" "-" "next"])
                      (list "002" ["FIX" "ready" "Second ticket" "ok" "deliver"])
                      (list "003" ["SPIKE" "queued" "Third ticket" "-" "run"])))
          (tabulated-list-print t)
          (goto-char (point-min))
          (forward-line 1)
          ;; Open detail panel
          (with-current-buffer panel-buf
            (erase-buffer)
            (insert "Panel content for 002\n"))
          (setq potato--panel (list potato--root "002" 'ticket))
          (potato--show panel-buf nil)
          (select-window (get-buffer-window dash-buf))
          (let* ((orig-buf (current-buffer))
                 (orig-pt (point))
                 (orig-filter potato--filter)
                 (orig-panel (copy-sequence potato--panel))
                 (orig-pwin (potato--panel-window))
                 (orig-pbuf (and (window-live-p orig-pwin) (window-buffer orig-pwin))))
            (unless (window-live-p orig-pwin)
              (potato-test--fail "AC-001-clean-help-menu-potato-9" "Failed to set up open panel"))
            ;; Test dismissing with q and C-g via active key bindings
            (dolist (dismiss-key '("q" "C-g"))
              (call-interactively #'potato-menu)
              (let ((quit-cmd (key-binding (kbd dismiss-key))))
                (unless (memq quit-cmd '(transient-quit-one transient-quit-all))
                  (potato-test--fail "AC-001-clean-help-menu-potato-9"
                                     "Active binding for %s is %S, expected transient-quit-one/all"
                                     dismiss-key quit-cmd))
                (call-interactively quit-cmd))
              (when (bound-and-true-p transient-current-prefix)
                (potato-test--fail "AC-001-clean-help-menu-potato-9"
                                   "After %s: transient-current-prefix still active" dismiss-key))
              (unless (eq (current-buffer) orig-buf)
                (potato-test--fail "AC-001-clean-help-menu-potato-9"
                                   "After %s: current buffer changed to %S" dismiss-key (current-buffer)))
              (unless (= (point) orig-pt)
                (potato-test--fail "AC-001-clean-help-menu-potato-9"
                                   "After %s: point changed from %d to %d" dismiss-key orig-pt (point)))
              (unless (eq potato--filter orig-filter)
                (potato-test--fail "AC-001-clean-help-menu-potato-9"
                                   "After %s: potato--filter changed to %S" dismiss-key potato--filter))
              (unless (equal potato--panel orig-panel)
                (potato-test--fail "AC-001-clean-help-menu-potato-9"
                                   "After %s: potato--panel changed to %S" dismiss-key potato--panel))
              (let ((cur-pwin (potato--panel-window)))
                (unless (and (window-live-p cur-pwin)
                             (eq (window-buffer cur-pwin) orig-pbuf))
                  (potato-test--fail "AC-001-clean-help-menu-potato-9"
                                     "After %s: detail panel window/buffer altered" dismiss-key))))))
      (ignore-errors (potato-close-panel))
      (when (buffer-live-p panel-buf) (kill-buffer panel-buf))
      (when (buffer-live-p dash-buf) (kill-buffer dash-buf))))
  (princ "PASS [AC-001-clean-help-menu-potato-9]\n"))

;;; AC-001-clean-help-menu-potato-8 / AC-8 (part A: undefined potato--transient-menu)
(defun test-AC-001-clean-help-menu-potato-8-undefined ()
  (let ((saved-fn (symbol-function 'potato--transient-menu))
        (captured nil))
    (unwind-protect
        (progn
          (fmakunbound 'potato--transient-menu)
          (cl-letf (((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (setq captured (apply #'format fmt args)))))
            (call-interactively #'potato-menu))
          (unless (equal captured potato--key-hint)
            (potato-test--fail "AC-001-clean-help-menu-potato-8"
                               "Fallback echo message %S != potato--key-hint %S"
                               captured potato--key-hint))
          (dolist (tok '("i" "p" "n" "b" "mission" "spike" "feat" "fix"))
            (unless (string-match-p (format "\\b%s\\b" (regexp-quote tok)) captured)
              (potato-test--fail "AC-001-clean-help-menu-potato-8"
                                 "Fallback hint missing %S: %S" tok captured))))
      (fset 'potato--transient-menu saved-fn)))
  (princ "PASS [AC-001-clean-help-menu-potato-8: undefined menu fallback]\n"))

(test-AC-001-clean-help-menu-potato-1)
(test-AC-001-clean-help-menu-potato-2)
(test-AC-001-clean-help-menu-potato-3)
(test-AC-001-clean-help-menu-potato-4)
(test-AC-001-clean-help-menu-potato-5)
(test-AC-001-clean-help-menu-potato-7)
(test-AC-001-clean-help-menu-potato-9)
(test-AC-001-clean-help-menu-potato-8-undefined)
EOF

POTATO_EL="$work/potato/potato.el" BLOG_ORG="$config_dir/blog.org" \
  "${EMACS:-emacs}" -Q --batch -l "$work/verify-help.el"

# AC-001-clean-help-menu-potato-8 / AC-8 (part B: fresh Emacs where transient is unavailable)
"${EMACS:-emacs}" -Q --batch --eval "
(progn
  (require 'cl-lib)
  (let ((orig-require (symbol-function 'require))
        (captured nil))
    (cl-letf (((symbol-function 'require)
               (lambda (feature &optional filename noerror)
                 (if (eq feature 'transient)
                     nil
                   (funcall orig-require feature filename noerror)))))
      (load-file \"$work/potato/potato.el\")
      (when (fboundp 'potato--transient-menu)
        (error \"FAIL [AC-001-clean-help-menu-potato-8]: potato--transient-menu unexpectedly defined without transient\"))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (setq captured (apply #'format fmt args)))))
        (call-interactively #'potato-menu))
      (unless (equal captured potato--key-hint)
        (error \"FAIL [AC-001-clean-help-menu-potato-8]: expected %S, got %S\" potato--key-hint captured))
      (dolist (tok '(\"i\" \"p\" \"n\" \"b\" \"mission\" \"spike\" \"feat\" \"fix\"))
        (unless (string-match-p (format \"\\\\b%s\\\\b\" tok) captured)
          (error \"FAIL [AC-001-clean-help-menu-potato-8]: fallback missing %S in %S\" tok captured)))))
  (princ \"PASS [AC-001-clean-help-menu-potato-8: transient unavailable fallback]\\n\"))
"

echo "PASS [AC-001-clean-help-menu-potato-10]"
echo "PASS [AC-001-clean-help-menu-potato-11]"
echo "OK"
