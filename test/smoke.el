;;; test/smoke.el --- Hermetic Elpaca bootstrap smoke test  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Nicholas Vollmer

;; Author: Nicholas Vollmer

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Run as:  EMACS -Q --batch -L <repo-root> -l <repo-root>/test/smoke.el
;;
;; Stages a copy of the working tree (including uncommitted changes),
;; bootstraps Elpaca from it in a fresh user-emacs-directory, installs a
;; fixture package from a local git repo, and asserts the fixture is built
;; and callable.  No network access.  Exit 0 and print SMOKE PASS on
;; success; exit 1 with the child Emacs's output dumped to stderr on
;; failure.  The temp environment is deleted after the run unless
;; ELPACA_SMOKE_KEEP is set, on success and on failure alike.
;;
;; Environment:
;;   ELPACA_SMOKE_FAIL_FIXTURE=1  point the fixture recipe at a nonexistent
;;                                repo; used to verify the failure path.
;;   ELPACA_SMOKE_KEEP=1          don't delete the temp environment.

;;; Code:

(defconst smoke--repo-root
  (file-name-directory
   (directory-file-name (file-name-directory load-file-name)))
  "Elpaca repo root containing this file.")

(add-to-list 'load-path smoke--repo-root)
(require 'elpaca-test)

(defvar smoke--child-buffer nil
  "Buffer holding the child Emacs's output, for failure dumps.")

(defvar smoke--tmp-root nil
  "Temp root of the current run, deleted on success AND failure
unless `ELPACA_SMOKE_KEEP' is set.")

(defun smoke--fail (reason &optional buf)
  "Dump BUFFER (default: child buffer) and REASON to stderr, then exit 1.

Batch Emacs `message' writes to stderr, which is where the smoke
contract puts failure output.  The temp environment is deleted
first unless `ELPACA_SMOKE_KEEP' is set; use that to keep the
artifacts of a failing run."
  (let ((buf (or buf smoke--child-buffer)))
    (when (and buf (buffer-live-p buf))
      (with-current-buffer buf
        (message "%s"
                 (buffer-substring-no-properties (point-min) (point-max)))))
    (message "SMOKE FAIL: %s" reason)
    (unless (getenv "ELPACA_SMOKE_KEEP")
      (when (and smoke--tmp-root (file-directory-p smoke--tmp-root))
        (delete-directory smoke--tmp-root 'recursive)))
    (kill-emacs 1)))

(defun smoke--setup-git-identity (dir)
  "Supply a git identity when git has none configured.

Runs `git config user.email' in DIR, outside any repository, so the
result reflects the global/system config that the fresh checkout and
fixture repos will inherit.  When no identity is configured, set the
Elpaca smoke identity env vars, which every git subprocess inherits;
this is what makes the driver work in fresh containers and CI
runners."
  (let ((default-directory dir))
    (unless (zerop (call-process "git" nil nil nil "config" "user.email"))
      (setenv "GIT_AUTHOR_NAME" "Elpaca Smoke")
      (setenv "GIT_AUTHOR_EMAIL" "smoke@elpaca.invalid")
      (setenv "GIT_COMMITTER_NAME" "Elpaca Smoke")
      (setenv "GIT_COMMITTER_EMAIL" "smoke@elpaca.invalid"))))

(defun smoke--git (dir &rest args)
  "Run git in DIR with ARGS, signalling with captured output on failure.

DIR is bound explicitly inside the output buffer because
`default-directory' is buffer-local in Emacs: a shared buffer would
otherwise run every git command in the directory that buffer
happened to be created in."
  (let ((buf (get-buffer-create " *smoke-git*")))
    (with-current-buffer buf
      (let ((default-directory dir))
        (erase-buffer)
        (unless (zerop (apply #'call-process "git" nil t nil args))
          (error "git %S in %S failed: %s" args dir (buffer-string)))))))

(defun smoke--subst (template pairs)
  "Replace each (TOKEN . VALUE) pair in TEMPLATE, literally.

Token matching is case-sensitive, so a token like FIXTURE cannot
collide with the lowercase word fixture elsewhere in the template."
  (dolist (pair pairs)
    (setq template
          (with-temp-buffer
            (insert template)
            (goto-char (point-min))
            (let ((case-fold-search nil))
              (while (search-forward (car pair) nil t)
                (delete-region (match-beginning 0) (match-end 0))
                (insert (cdr pair))))
            (buffer-string))))
  template)

(defun smoke--main ()
  "Run the smoke test."
  (let* ((tmp-root (make-temp-file "elpaca-smoke-" t))
         (checkout (expand-file-name "checkout" tmp-root))
         (fixture (expand-file-name "fixture" tmp-root))
         (emacs-home (expand-file-name "emacs-home" tmp-root))
         (child-buf (get-buffer-create " *elpaca-smoke-child*")))
    (setq smoke--child-buffer child-buf
          smoke--tmp-root tmp-root)
    (message "elpaca smoke: Emacs %s" emacs-version)
    (message "elpaca smoke: temp dir %s" tmp-root)
    ;; Git identity before any git command runs.
    (smoke--setup-git-identity tmp-root)
    ;; Stage the working tree: uncommitted changes included (dirty-tree
    ;; safe); .git and stale *.elc excluded (issue #588).
    (make-directory checkout)
    (let ((default-directory smoke--repo-root))
      (unless (zerop (call-process-shell-command
                      (format "tar --exclude=./.git --exclude='*.elc' -cf - . | tar -C %s -xf -"
                              (shell-quote-argument checkout))))
        (error "failed to stage working tree copy")))
    (smoke--git checkout "init" "-q")
    (smoke--git checkout "add" "-A")
    (smoke--git checkout "commit" "-qm" "smoke snapshot")
    ;; Fixture package repo.
    (make-directory fixture)
    (with-temp-file (expand-file-name "elpaca-smoke-fixture.el" fixture)
      (insert ";;; elpaca-smoke-fixture.el --- Elpaca smoke test fixture  -*- lexical-binding: t; -*-\n"
              "\n"
              ";;;###autoload\n"
              "(defun elpaca-smoke-fixture ()\n"
              "  \"Return t if the Elpaca smoke test fixture works.\"\n"
              "  t)\n"
              "\n"
              "(provide 'elpaca-smoke-fixture)\n"
              "\n"
              ";;; elpaca-smoke-fixture.el ends here\n"))
    (smoke--git fixture "init" "-q")
    (smoke--git fixture "add" "-A")
    (smoke--git fixture "commit" "-qm" "fixture")
    ;; Child Emacs home: early-init from the repo, init from the pinned
    ;; template (doc/init.el's bootstrap with a local :repo, plus the
    ;; fixture).
    (make-directory emacs-home)
    (copy-file (expand-file-name "doc/early-init.el" smoke--repo-root)
               (expand-file-name "early-init.el" emacs-home) t)
    (let ((template
           (with-temp-buffer
             (insert-file-contents
              (expand-file-name "test/smoke-init-template.el.in" smoke--repo-root))
             (buffer-string)))
          (fixture-repo
           (if (getenv "ELPACA_SMOKE_FAIL_FIXTURE")
               "/nonexistent/elpaca-smoke-fixture"
             fixture)))
      (with-temp-file (expand-file-name "init.el" emacs-home)
        (insert (smoke--subst template
                              (list (cons "STAGED" checkout)
                                    (cons "FIXTURE" fixture-repo))))))
    ;; Spawn the child.  elpaca-test--command approximates startup.el's
    ;; sequence with our user-emacs-directory and init file, and arms a
    ;; 300s fail-pending-orders timeout inside the child; the parent keeps
    ;; a harder 360s deadline in case that one does not fire.
    (let* ((cmd (let ((default-directory emacs-home))
                  (elpaca-test--command nil t 300 t)))
           (proc (let ((default-directory emacs-home))
                   (make-process :name "elpaca-smoke-child"
                                 :buffer child-buf
                                 :command cmd))))
      (message "elpaca smoke: child spawned, waiting (360s hard deadline)")
      (let ((start (float-time)))
        (while (process-live-p proc)
          (accept-process-output proc 1)
          (when (> (- (float-time) start) 360)
            (delete-process proc)
            (smoke--fail "hard timeout waiting for child Emacs"))))
      (unless (eq (process-status proc) 'exit)
        (smoke--fail (format "child Emacs did not exit cleanly (status %S)"
                             (process-status proc))))
      (unless (zerop (process-exit-status proc))
        (smoke--fail (format "child Emacs exited with status %d"
                             (process-exit-status proc)))))
    ;; Assert the fixture is built and callable.  The build dir only exists
    ;; if Elpaca cloned, built, and placed the fixture; this also catches a
    ;; child that exits 0 despite a failed order.
    (let ((build-dir (expand-file-name "elpaca/builds/elpaca-smoke-fixture" emacs-home))
          (emacs-bin (concat invocation-directory invocation-name))
          (assert-buf (get-buffer-create " *elpaca-smoke-assert*")))
      (unless (file-directory-p build-dir)
        (smoke--fail (format "fixture build dir missing: %s" build-dir)))
      (with-current-buffer assert-buf
        (erase-buffer)
        (unless (zerop (call-process emacs-bin nil t nil
                                     "-Q" "--batch" "-L" build-dir
                                     "--eval"
                                     "(progn (require 'elpaca-smoke-fixture) (unless (elpaca-smoke-fixture) (error \"elpaca-smoke-fixture returned nil\")))"))
          (smoke--fail (format "fixture assertion failed: %s"
                               (buffer-string))))))
    (princ "SMOKE PASS\n")
    (message "elpaca smoke: PASS")
    (unless (getenv "ELPACA_SMOKE_KEEP")
      (delete-directory tmp-root 'recursive))
    (kill-emacs 0)))

(condition-case err
    (smoke--main)
  (error
   (smoke--fail (format "driver error: %S" err))))

;;; test/smoke.el ends here