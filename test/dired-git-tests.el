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

(require 'cort)
(require 'dired-aux)
(require 'dired-git)

(defun dired-git-test--git (directory &rest args)
  "Run Git with ARGS in DIRECTORY, failing with its output on error."
  (let ((default-directory (file-name-as-directory directory)))
    (with-temp-buffer
      (unless (zerop (apply #'process-file "git" nil '(t t) nil args))
        (error "Git %S failed: %s" args (buffer-string))))))

(defun dired-git-test--write (directory file contents)
  "Write CONTENTS to FILE inside DIRECTORY."
  (write-region contents nil (expand-file-name file directory) nil 'silent))

(defun dired-git-test--repository (root name)
  "Create a test repository called NAME under ROOT."
  (let ((directory (expand-file-name name root)))
    (make-directory (expand-file-name "subdir" directory) t)
    (dired-git-test--git directory "init" "-q" "--template=")
    (dired-git-test--git directory "symbolic-ref" "HEAD" "refs/heads/main")
    (dired-git-test--git directory "config" "user.name" "Fixture")
    (dired-git-test--git directory "config" "user.email" "fixture@example.com")
    (dired-git-test--write directory "subdir/tracked" "base")
    (dired-git-test--git directory "add" ".")
    (dired-git-test--git directory "commit" "-qm" "base")
    (dired-git-test--git directory "branch" "base")
    (dired-git-test--git directory "branch" "-q" "--set-upstream-to=base")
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
     (unwind-protect
         (progn ,@body)
       (dolist (buffer (buffer-list))
         (with-current-buffer buffer
           (when (string-prefix-p (file-name-as-directory root) default-directory)
             (kill-buffer buffer))))
       (delete-directory root t))))

(defun dired-git-test--wait (predicate)
  "Wait for PREDICATE while processing subprocess and promise events."
  (let ((deadline (+ (float-time) 10)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (unless (funcall predicate)
      (error "Dired Git did not finish updating"))))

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

(cort-deftest dired-git-parse-porcelain
  '((:equal
     (dired-git--parse-status
      (concat "# branch.oid abcdef123456\0# branch.head (detached)\0"
              "2 rename record\0? rename source\0"))
     '(:branch "HEAD abcdef1" :ahead nil :behind nil :changed t :untracked nil))
    (:equal
     (dired-git--parse-status
      (concat "# branch.oid (initial)\0# branch.head main\0"
              "# branch.ab +12 -3\0? newly added\0"))
     '(:branch "main" :ahead 12 :behind 3 :changed nil :untracked t))))

(cort-deftest dired-git-refresh-and-revert
  '((:equal
     (dired-git-test--with-directory
       (let ((ahead (dired-git-test--repository root "ahead"))
             (clean (dired-git-test--repository root "clean's repo"))
             (dirty (dired-git-test--repository root "dirty")))
         (make-directory (expand-file-name "non-git" root))
         (make-directory (expand-file-name "broken/.git" root) t)
         (dired-git-test--write ahead "subdir/tracked" "ahead")
         (dired-git-test--git ahead "commit" "-qam" "ahead")
         (dired-git-test--write dirty "new" "untracked")
         (with-current-buffer (dired-noselect root)
           (dired-git-mode 1)
           (dired-git-test--wait (lambda () dired-git--cache))
           (let ((first (dired-git-test--annotations)))
             (dired-git-test--write clean "subdir/tracked" "changed")
             (revert-buffer)
             (dired-git-test--wait (lambda () (not dired-git--request)))
             (list first (dired-git-test--annotations))))))
     '((("ahead" . " main  +1 -0  clean")
        ("clean's repo" . " main  +0 -0  clean")
        ("dirty" . " main  +0 -0  untracked"))
       (("ahead" . " main  +1 -0  clean")
        ("clean's repo" . " main  +0 -0  modified")
        ("dirty" . " main  +0 -0  untracked"))))))

(cort-deftest dired-git-ignores-non-root-directories
  '((:equal
     (dired-git-test--with-directory
       (let ((repository (dired-git-test--repository root "repo")))
         (with-current-buffer (dired-noselect repository)
           (dired-git-mode 1)
           (dired-git-test--wait (lambda () dired-git--cache))
           (dired-git-test--annotations))))
     nil)))

(cort-deftest dired-git-insert-subdirectory
  '((:equal
     (dired-git-test--with-directory
       (let ((container (expand-file-name "container" root)))
         (dired-git-test--repository container "repo")
         (with-current-buffer (dired-noselect root)
           (dired-git-mode 1)
           (dired-git-test--wait (lambda () (not dired-git--request)))
           (dired-insert-subdir container)
           (dired-git-test--wait (lambda () (not dired-git--request)))
           (dired-git-test--annotations))))
     '(("repo" . " main  +0 -0  clean")))))

(cort-deftest dired-git-disable-during-refresh
  '((:equal
     (dired-git-test--with-directory
       (dired-git-test--repository root "repo")
       (with-current-buffer (dired-noselect root)
         (dired-git-mode 1)
         (dired-git-test--wait (lambda () dired-git--cache))
         (let ((before (dired-git-test--annotations))
               resolve refresh)
           (cl-letf (((symbol-function 'dired-git--status)
                      (lambda (_directory)
                        (promise-new (lambda (done _reject)
                                       (setq resolve done))))))
             (setq refresh (dired-git-refresh)))
           (dired-git-test--wait (lambda () resolve))
           (dired-git-mode -1)
           (funcall resolve '(:branch "stale"))
           (promise-wait-value (promise-wait 5 refresh))
           (list before (dired-git-test--annotations) dired-git--cache))))
     '((("repo" . " main  +0 -0  clean")) nil nil))))

;;; dired-git-tests.el ends here
