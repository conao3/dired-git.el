;;; dired-git-tests.el --- Test definitions for dired-git  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; URL: https://github.com/conao3/dired-git.el

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Test definitions for `dired-git'.


;;; Code:

(require 'ert)
(require 'dired-aux)
(require 'dired-git)

(defun dired-git-test--git (directory &rest args)
  "Run Git with ARGS in DIRECTORY, returning output or failing."
  (let ((default-directory (file-name-as-directory directory)))
    (with-temp-buffer
      (unless (zerop (apply #'process-file "git" nil '(t t) nil args))
        (error "Git %S failed: %s" args (buffer-string)))
      (buffer-string))))

(defun dired-git-test--write (directory file contents)
  "Write CONTENTS to FILE inside DIRECTORY."
  (write-region contents nil (expand-file-name file directory) nil 'silent))

(defun dired-git-test--repository (root name &optional unborn)
  "Create repository NAME under ROOT, leaving it UNBORN if non-nil."
  (let ((directory (expand-file-name name root)))
    (make-directory (expand-file-name "subdir" directory) t)
    (dired-git-test--git directory "init" "-q" "--template=")
    (dired-git-test--git directory "symbolic-ref" "HEAD" "refs/heads/main")
    (dired-git-test--git directory "config" "core.hooksPath" null-device)
    (dired-git-test--git directory "config" "user.name" "Fixture")
    (dired-git-test--git directory "config" "user.email" "fixture@example.com")
    (unless unborn
      (dired-git-test--write directory "subdir/tracked" "base")
      (dired-git-test--git directory "add" ".")
      (dired-git-test--git directory "commit" "-qm" "base")
      (dired-git-test--git directory "branch" "base")
      (dired-git-test--git directory "branch" "-q" "--set-upstream-to=base"))
    directory))

(defmacro dired-git-test--with-directory (&rest body)
  "Run BODY with an isolated temporary Dired fixture named ROOT."
  (declare (indent 0))
  `(let ((root (make-temp-file "dired-git-test-" t))
         (process-environment (copy-sequence process-environment))
         (dired-git-disable-dirs nil)
         (dired-mode-hook nil))
     (setenv "GIT_CONFIG_GLOBAL" null-device)
     (setenv "GIT_CONFIG_NOSYSTEM" "1")
     (dolist (var '("GIT_DIR" "GIT_WORK_TREE" "GIT_INDEX_FILE" "GIT_COMMON_DIR"
                    "GIT_CONFIG_COUNT" "GIT_CONFIG_PARAMETERS"))
       (setenv var nil))
     (unwind-protect
         (progn ,@body)
       (dolist (buffer (buffer-list))
         (with-current-buffer buffer
           (when (string-prefix-p (file-name-as-directory root) default-directory)
             (kill-buffer buffer))))
       (delete-directory root t))))


(defun dired-git-test--wait (predicate)
  "Wait for PREDICATE while processing subprocess events."
  (let ((deadline (+ (float-time) 10)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (should (funcall predicate))))

(defun dired-git-test--annotations ()
  "Return the displayed file names and their Git annotations."
  (sort
   (save-excursion
     (delq nil
           (mapcar (lambda (overlay)
                     (when (overlay-get overlay 'dired-git-overlay)
                       (goto-char (overlay-start overlay))
                       (cons (dired-get-filename 'no-dir)
                             (substring-no-properties
                              (overlay-get overlay 'after-string)))))
                   (overlays-in (point-min) (point-max)))))
   (lambda (a b) (string< (car a) (car b)))))

(ert-deftest dired-git-parse-porcelain ()
  (should
   (equal (dired-git--parse-status
           (concat "# branch.oid abcdef123456\0# branch.head (detached)\0"
                   "2 rename record\0? rename source\0"))
          '(:branch "HEAD abcdef1" :ahead nil :behind nil :changed t
            :untracked nil :unborn nil)))
  (should
   (equal (dired-git--parse-status
           (concat "# branch.oid (initial)\0# branch.head main\0"
                   "? new\nfilename\0"))
          '(:branch "main" :ahead nil :behind nil :changed nil
            :untracked t :unborn t)))
  (should-not (dired-git--parse-status "")))

(ert-deftest dired-git-literal-detached-branch ()
  (dired-git-test--with-directory
    (let ((repo (dired-git-test--repository root "repo"))
          (empty (dired-git-test--repository root "empty" t)))
      (dired-git-test--git empty "symbolic-ref" "HEAD" "refs/heads/(detached)")
      (dired-git-test--git repo "checkout" "-qb" "(detached)")
      (with-current-buffer (dired-noselect root)
        (dired-git-mode 1)
        (cl-flet ((check (label)
                    (dired-git-test--wait (lambda () (not dired-git--request)))
                    (should (equal (dired-git-test--annotations)
                                   (list '("empty" . " (detached)  no upstream  no commits  clean")
                                         (cons "repo" label))))))
          (check " (detached)  no upstream  clean")
          (dired-git-test--git repo "branch" "--set-upstream-to=base")
          (dired-git-refresh)
          (check " (detached)  +0 -0  clean")
          (dired-git-test--git repo "checkout" "-q" "--detach")
          (dired-git-refresh)
          (check (format " HEAD %s  no upstream  clean"
                         (substring (dired-git-test--git repo "rev-parse" "HEAD") 0 7))))))))

(ert-deftest dired-git-empty-cache-clears-overlays-without-scanning ()
  (dired-git-test--with-directory
    (with-current-buffer (dired-noselect root)
      (dired-git-mode 1)
      (should (zerop (hash-table-count dired-git--cache)))
      (let ((overlay (make-overlay 1 2))
            (request (list 'pending)))
        (overlay-put overlay 'dired-git-overlay t)
        (setq dired-git--request request)
        (cl-letf (((symbol-function 'dired-git--map-entries)
                   (lambda (_) (ert-fail "Unexpected alignment scan"))))
          (dired-git-refresh-using-cache))
        (should-not (overlay-buffer overlay))
        (should (eq request dired-git--request))))))

(ert-deftest dired-git-refresh-and-revert ()
  (dired-git-test--with-directory
    (let ((ahead (dired-git-test--repository root "ahead"))
          (clean (dired-git-test--repository root "clean's [repo]"))
          (dirty (dired-git-test--repository root "dirty"))
          (dired-git-parallel 2))
      (make-directory (expand-file-name "non-git" root))
      (make-directory (expand-file-name "broken/.git" root) t)
      (dired-git-test--write ahead "subdir/tracked" "ahead")
      (dired-git-test--git ahead "commit" "-qam" "ahead")
      (dired-git-test--write dirty "new" "untracked")
      (with-current-buffer (dired-noselect root)
        (dired-git-mode 1)
        (dired-git-test--wait (lambda () dired-git--cache))
        (should
         (equal (dired-git-test--annotations)
                '(("ahead" . " main  +1 -0  clean")
                  ("clean's [repo]" . " main  +0 -0  clean")
                  ("dirty" . " main  +0 -0  untracked"))))
        (dired-git-test--write clean "subdir/tracked" "changed")
        (rename-file dirty (expand-file-name "renamed" root))
        (revert-buffer)
        (dired-git-test--wait (lambda () (not dired-git--request)))
        (should
         (equal (dired-git-test--annotations)
                '(("ahead" . " main  +1 -0  clean")
                  ("clean's [repo]" . " main  +0 -0  modified")
                  ("renamed" . " main  +0 -0  untracked"))))))))

(ert-deftest dired-git-ignores-non-root-directories ()
  (dired-git-test--with-directory
    (let ((repository (dired-git-test--repository root "repo")))
      ;; A bogus nested marker must not resolve to the enclosing worktree.
      (make-directory (expand-file-name "broken/.git" repository) t)
      (with-current-buffer (dired-noselect repository)
        (dired-git-mode 1)
        (dired-git-test--wait (lambda () dired-git--cache))
        (should-not (dired-git-test--annotations))))))

(ert-deftest dired-git-refresh-does-not-run-repository-fsmonitor ()
  (dired-git-test--with-directory
    (let ((repository (dired-git-test--repository root "repo"))
          (marker (expand-file-name "executed" root)))
      (dired-git-test--git repository "config" "core.fsmonitor"
                           (format "touch %s; false" (shell-quote-argument marker)))
      ;; Confirm that this fixture is a working monitor command.
      (dired-git-test--git repository "status")
      (should (file-exists-p marker))
      (delete-file marker)
      (with-current-buffer (dired-noselect root)
        (dired-git-mode 1)
        (dired-git-test--wait (lambda () dired-git--cache))
        (should (equal (dired-git-test--annotations)
                       '(("repo" . " main  +0 -0  clean"))))
        (should-not (file-exists-p marker))))))

(ert-deftest dired-git-respects-repository-ownership ()
  (skip-unless (and (eq (user-uid) 0) (executable-find "chown")))
  (dired-git-test--with-directory
    (setenv "SUDO_UID" nil)
    (let ((foreign (dired-git-test--repository root "foreign")))
      (dired-git-test--repository root "own")
      (should (zerop (call-process "chown" nil nil nil "-R" "65534" foreign)))
      (should-error (dired-git-test--git foreign "status"))
      (with-current-buffer (dired-noselect root)
        (dired-git-mode 1)
        (dired-git-test--wait (lambda () dired-git--cache))
        (should (equal (dired-git-test--annotations)
                       '(("own" . " main  +0 -0  clean"))))))))

(ert-deftest dired-git-commands-stay-in-the-listed-directory ()
  (skip-unless (not (eq system-type 'windows-nt)))
  (dired-git-test--with-directory
    (dolist (name '("plain" "with:separator"))
      (let* ((repository (dired-git-test--repository root name))
             (broken (expand-file-name "broken" repository))
             (link (expand-file-name (concat name "-link") root))
             (process-environment (copy-sequence process-environment)))
        (make-directory (expand-file-name ".git" broken) t)
        (make-symbolic-link broken link)
        (setenv "GIT_DIR" (expand-file-name ".git" repository))
        (setenv "GIT_CEILING_DIRECTORIES" "/nonexistent")
        (dolist (case `((,repository . t) (,broken . nil) (,link . nil)))
          (let ((result 'pending))
            (dired-git--start (car case) '("rev-parse" "--git-dir")
                              (lambda (success _output) (setq result success)))
            (dired-git-test--wait (lambda () (not (eq result 'pending))))
            (should (eq result (cdr case)))))))))

(ert-deftest dired-git-annotates-unborn-and-linked-worktrees ()
  (dired-git-test--with-directory
    (dired-git-test--repository root "empty" t)
    (let ((repository (dired-git-test--repository root "source"))
          (linked (expand-file-name "linked [worktree]" root)))
      (dired-git-test--git repository "worktree" "add" "-q" "-b" "linked" linked)
      (should (file-regular-p (expand-file-name ".git" linked)))
      (with-current-buffer (dired-noselect root)
        (dired-git-mode 1)
        (dired-git-test--wait (lambda () dired-git--cache))
        (should
         (equal (dired-git-test--annotations)
                '(("empty" . " main  no upstream  no commits  clean")
                  ("linked [worktree]" . " linked  no upstream  clean")
                  ("source" . " main  +0 -0  clean"))))))))

(ert-deftest dired-git-insert-subdirectory ()
  (dired-git-test--with-directory
    (let ((container (expand-file-name "container" root)))
      (dired-git-test--repository container "repo")
      (with-current-buffer (dired-noselect root)
        (dired-git-mode 1)
        (dired-insert-subdir container)
        (dired-git-test--wait (lambda () (not dired-git--request)))
        (should
         (equal (dired-git-test--annotations) '(("repo" . " main  +0 -0  clean"))))))))

(ert-deftest dired-git-newest-request-wins-and-disable-clears ()
  (dired-git-test--with-directory
    (dired-git-test--repository root "repo")
    (with-current-buffer (dired-noselect root)
      (dired-git-mode 1)
      (dired-git-test--wait (lambda () dired-git--cache))
      (let (callbacks)
        (cl-letf (((symbol-function 'dired-git--start)
                   (lambda (_directory _args callback &optional _quiet)
                     (push callback callbacks))))
          (dired-git-refresh)
          (dired-git-refresh)
          (dired-git-refresh-using-cache)
          (should (= (length callbacks) 2))
          (funcall (nth 0 callbacks) t "# branch.head newest\0")
          (funcall (nth 1 callbacks) t "# branch.head stale\0")
          (should (equal (dired-git-test--annotations)
                         '(("repo" . " newest  no upstream  clean"))))
          (dired-git-refresh)
          (narrow-to-region (point-min) (point-min))
          (dired-git-mode -1)
          (funcall (car callbacks) t "# branch.head stale\0")
          (widen)
          (should-not (dired-git-test--annotations))
          (should-not dired-git--cache))))))

(ert-deftest dired-git-run-parses-literal-arguments ()
  (should
   (equal (dired-git--split-arguments
           "  git log --format=\"%h %s\" 'a b' c\\ d \"\" '$HOME' ; ")
          '("git" "log" "--format=%h %s" "a b" "c d" "" "$HOME" ";")))
  (should-error (dired-git--split-arguments "git log 'oops") :type 'user-error)
  (should-error (dired-git--split-arguments "git log \\") :type 'user-error)
  (should-error (dired-git--ref-argument "--help") :type 'user-error))

(ert-deftest dired-git-batch-results-and-automatic-refresh ()
  (dired-git-test--with-directory
    (let* ((repository (dired-git-test--repository root "repo [with spaces]"))
           (ordinary (expand-file-name "ordinary" root))
           (broken (expand-file-name "broken" root))
           (file "name with spaces")
           (message-text "Fix \"literal\" quotes and keep $HOME")
           results)
      (make-directory ordinary)
      (make-directory (expand-file-name ".git" broken) t)
      (dired-git-test--write repository file "stage me")
      (unwind-protect
          (save-window-excursion
            (with-current-buffer (dired-noselect root)
              (dired-git-mode 1)
              (dired-git-test--wait (lambda () dired-git--cache))
              (dolist (directory (list ordinary broken repository))
                (should (dired-goto-file directory))
                (dired-mark 1))
              (setq results (dired-git-run "git add -- 'name with spaces'"))
              (dired-git-test--wait
               (lambda () (and (with-current-buffer results (derived-mode-p 'special-mode))
                               (not dired-git--request))))
              (with-current-buffer results
                (should (string-match-p (regexp-quote (concat repository " [ok]"))
                                        (buffer-string)))
                (should (string-match-p (regexp-quote (concat broken " [failed]"))
                                        (buffer-string)))
                (should (string-match-p (regexp-quote (concat ordinary " [skipped:"))
                                        (buffer-string))))
              (should (equal (dired-git-test--annotations)
                             '(("repo [with spaces]" . " main  +0 -0  modified"))))
              (kill-buffer results)
              (setq results (dired-git-commit message-text))
              (dired-git-test--wait
               (lambda () (and (with-current-buffer results (derived-mode-p 'special-mode))
                               (not dired-git--request))))
              (should (equal (string-trim
                              (dired-git-test--git repository "log" "-1" "--format=%s"))
                             message-text))
              (should (equal (dired-git-test--annotations)
                             '(("repo [with spaces]" . " main  +1 -0  clean"))))))
        (when (buffer-live-p results) (kill-buffer results))))))

;;; dired-git-tests.el ends here
