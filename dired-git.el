;;; dired-git.el --- Git integration for Dired  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Version: 0.0.1
;; Keywords: tools
;; Package-Requires: ((emacs "26.1") (async-await "1.0") (promise "1.1") (async "1.9.4") (all-the-icons "2.2.0") (ppp "1.0.0"))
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

;; Git integration for Dired.

;; To use this package, simply add this to your init.el:
;;   (add-hook 'dired-mode-hook 'dired-git-mode)


;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'dired)
(require 'async-await)
(require 'promise)
(require 'all-the-icons)
(require 'ppp)

(defgroup dired-git nil
  "Git integration for Dired."
  :prefix "dired-git-"
  :group 'tools
  :link '(url-link :tag "Github" "https://github.com/conao3/dired-git.el"))

(defcustom dired-git-disable-dirs '("~/")
  "List of directories where `dired-git-mode' skips annotations."
  :type '(repeat directory))

(defcustom dired-git-parallel 4
  "Maximum number of Git processes to run in parallel."
  :type '(integer :match (lambda (_ value)
                           (and (integerp value) (> value 0)))))

(defface dired-git-branch-master
  '((t (:inherit success :weight bold)))
  "Face for the master or main branch.")

(defface dired-git-branch-else
  '((t (:inherit font-lock-keyword-face :weight bold)))
  "Face for other branch names.")

(defvar dired-git-mode)

(defvar-local dired-git--request nil
  "Identity of the current annotation request, or nil.")

(defvar-local dired-git--cache nil
  "Most recently collected Git information for this buffer.")

(defun dired-git--remove-overlays ()
  "Remove the Git annotations from the current buffer."
  (remove-overlays nil nil 'dired-git-overlay t))

(defun dired-git--map-entries (function)
  "Call FUNCTION with the file name of each Dired entry at its line end."
  (save-excursion
    (goto-char (point-min))
    (while (not (eobp))
      (let ((file (dired-get-filename nil 'noerror)))
        (when file
          (end-of-line)
          (funcall function file)))
      (forward-line 1))))

(defun dired-git--repositories ()
  "Return the Git working tree roots listed in this Dired buffer."
  (let (directories)
    (dired-git--map-entries
     (lambda (file)
       (unless (member (file-name-nondirectory file) '("." ".."))
         (let ((marker (expand-file-name ".git" (file-name-as-directory file))))
           (when (or (file-directory-p marker) (file-regular-p marker))
             (push file directories))))))
    (delete-dups (nreverse directories))))

(defun dired-git--parse-status (output)
  "Read Git porcelain v2 status OUTPUT into an annotation plist."
  (let ((records (split-string output "\0" t))
        branch oid ahead behind changed untracked)
    (while records
      (let ((record (pop records)))
        (cond
         ((string-prefix-p "# branch.head " record)
          (setq branch (substring record 14)))
         ((string-prefix-p "# branch.oid " record)
          (setq oid (substring record 13)))
         ((string-match "\\`# branch\\.ab +[+]\\([0-9]+\\) -\\([0-9]+\\)\\'" record)
          (setq ahead (string-to-number (match-string 1 record))
                behind (string-to-number (match-string 2 record))))
         ((string-prefix-p "? " record)
          (setq untracked t))
         ((string-prefix-p "2 " record)
          ;; A rename or copy has an extra NUL-delimited source path.
          (setq changed t)
          (pop records))
         ((or (string-prefix-p "1 " record) (string-prefix-p "u " record))
          (setq changed t)))))
    (when branch
      (list :branch (if (and (equal branch "(detached)") oid)
                        (concat "HEAD " (substring oid 0 (min 7 (length oid))))
                      branch)
            :ahead ahead :behind behind :changed changed :untracked untracked))))

(defun dired-git--status (directory)
  "Return a promise for Git status in DIRECTORY."
  (let ((default-directory (file-name-as-directory directory)))
    (promise-then
     (promise:make-process
      '("git" "--no-optional-locks" "status" "--porcelain=v2" "-z"
        "--branch" "--ahead-behind" "--untracked-files=normal"))
     (lambda (output)
       (dired-git--parse-status (car output)))
     ;; One failed repository must not hide the others.
     (lambda (_reason) nil))))

(defun dired-git--current-request-p (buffer request)
  "Return non-nil when REQUEST can still update BUFFER."
  (and (buffer-live-p buffer)
       (with-current-buffer buffer
         (and dired-git-mode (eq dired-git--request request)))))

(async-defun dired-git--collect (buffer request directories)
  "Collect Git status for DIRECTORIES while REQUEST is current in BUFFER."
  (let ((table (make-hash-table :test #'equal))
        (parallel (max 1 dired-git-parallel)))
    (while (and directories (dired-git--current-request-p buffer request))
      (let* ((batch (seq-take directories parallel))
             (statuses (await (promise-all (mapcar #'dired-git--status batch)))))
        (cl-mapc (lambda (directory status)
                   (when status (puthash directory status table)))
                 batch statuses))
      (setq directories (seq-drop directories parallel)))
    table))

(defun dired-git--annotation (status)
  "Format the Git annotation for STATUS."
  (let ((branch (plist-get status :branch))
        (ahead (plist-get status :ahead))
        (behind (plist-get status :behind))
        (changed (plist-get status :changed))
        (untracked (plist-get status :untracked)))
    (concat
     (when (and (display-graphic-p)
                (find-font (font-spec :family "github-octicons")))
       (concat (all-the-icons-octicon "git-branch") " "))
     (propertize branch 'face (if (member branch '("main" "master"))
                                  'dired-git-branch-master
                                'dired-git-branch-else))
     (if (and ahead behind)
         (format "  +%d -%d" ahead behind)
       "  no upstream")
     (if (or changed untracked)
         (concat (when changed "  modified") (when untracked "  untracked"))
       "  clean"))))

(defun dired-git--render (table)
  "Replace Git overlays with annotations from TABLE."
  (dired-git--remove-overlays)
  (let ((column 0)
        entries)
    (dired-git--map-entries
     (lambda (file)
       (setq column (max column (current-column)))
       (let ((status (gethash file table)))
         (when status (push (cons (point) status) entries)))))
    (pcase-dolist (`(,pos . ,status) entries)
      (let ((overlay (make-overlay (1- pos) pos)))
        (overlay-put overlay 'dired-git-overlay t)
        (overlay-put overlay 'evaporate t)
        (overlay-put overlay 'after-string
                     (concat (propertize " " 'display
                                         `(space :align-to ,(+ column 2)))
                             (dired-git--annotation status)))))))

;;;###autoload
(defun dired-git-refresh (&optional buffer cachep)
  "Refresh Git annotations for BUFFER, defaulting to the current buffer.
If CACHEP is non-nil, reuse the last completed Git query when available."
  (interactive)
  (let ((buffer (or buffer (current-buffer))))
    (with-current-buffer buffer
      (save-restriction
        (widen)
        (setq dired-git--request nil)
        (cond
         ((or (not dired-git-mode)
              (file-remote-p default-directory)
              (member (directory-file-name (expand-file-name default-directory))
                      (mapcar (lambda (dir)
                                (directory-file-name (expand-file-name dir)))
                              dired-git-disable-dirs)))
          (setq dired-git--cache nil)
          (dired-git--remove-overlays))
         ((and cachep dired-git--cache)
          (dired-git--render dired-git--cache))
         (t
          (let ((request (list 'dired-git))
                (directories (dired-git--repositories)))
            (setq dired-git--request request)
            (promise-then
             (if directories
                 (dired-git--collect buffer request directories)
               (promise-resolve (make-hash-table :test #'equal)))
             (lambda (table)
               (when (dired-git--current-request-p buffer request)
                 (with-current-buffer buffer
                   (save-restriction
                     (widen)
                     (setq dired-git--request nil
                           dired-git--cache table)
                     (dired-git--render table)))))
             (lambda (reason)
               (when (dired-git--current-request-p buffer request)
                 (with-current-buffer buffer
                   (setq dired-git--request nil))
                 (message "Dired Git refresh failed: %S" reason)))))))))))

;;;###autoload
(defun dired-git-refresh-using-cache ()
  "Refresh git overlays using cache."
  (interactive)
  (dired-git-refresh nil 'cache))

(defun dired-git--promise-shell-command (command dir)
  "Return promise to do COMMAND in DIR."
  (let ((default-directory dir))
    (promise:make-process (list shell-file-name shell-command-switch command))))

(async-defun dired-git--shell-command-in-dirs (command dirs)
  "Do COMMAND in DIRS.
COMMAND is invoked in parallel number of `dired-git-parallel'."
  (let ((files (cl-remove-if     #'file-directory-p dirs))
        (dirs* (cl-remove-if-not #'file-directory-p dirs)))
    (when files
      (user-error "Directory is needed, filtered: %s" (string-join files ", ")))
    (while dirs*
      (let (pick)
        (dotimes (_ (max 1 dired-git-parallel))
          (push (pop dirs*) pick))
        (ppp-debug 'dired-git
          "Invoke command for dirs\n%s"
          (ppp-plist-to-string
           (list :command command :dirs pick)))
        (let ((info
               (mapcar
                (lambda (elm)
                  (when elm
                    `(,elm ,(dired-git--promise-shell-command command elm))))
                pick)))
          (dolist (elm info)
            (when elm
              (seq-let (dir promise) elm
                (condition-case _err
                    (seq-let (stdout stderr) (await promise)
                      (if (not (string-empty-p stderr))
                          (ppp-debug :level :error 'dired-git
                            "stderr is non-nil:\n%s"
                            (ppp-plist-to-string
                             (list :dir dir :command command :stdout stdout :stderr stderr)))
                        (ppp-debug 'dired-git
                          "Command exit normally\n%s"
                          (ppp-plist-to-string
                           (list :dir dir :command command :stdout stdout)))))
                  (error
                   (ppp-debug :level :error 'dired-git
                     "Unknown error:\n%s"
                     (ppp-plist-to-string
                      (list :dir dir :command command)))))))))))))

(defun dired-git--shell-command-in-marked-dirs (command)
  "Run COMMAND in the marked Dired directories."
  (dired-git--shell-command-in-dirs command (dired-get-marked-files)))

;;;###autoload
(defun dired-git-status ()
  "Show Git status for the marked Dired directories."
  (interactive)
  (dired-git--shell-command-in-marked-dirs "git status"))

;;;###autoload
(defun dired-git-commit (msg)
  "Commit with MSG for marked directories in Dired buffer."
  (interactive (list (read-string "Commit message: ")))
  (dired-git--shell-command-in-marked-dirs
   (format "git commit -am %s" (shell-quote-argument msg))))

;;;###autoload
(defun dired-git-stage ()
  "Stage all for marked directories in Dired buffer."
  (interactive)
  (dired-git--shell-command-in-marked-dirs "git add -A"))

;;;###autoload
(defun dired-git-unstage ()
  "Unstage all for marked directories in Dired buffer."
  (interactive)
  (dired-git--shell-command-in-marked-dirs "git reset --mixed"))

;;;###autoload
(defun dired-git-stash ()
  "Stash all for marked directories in Dired buffer."
  (interactive)
  (dired-git--shell-command-in-marked-dirs "git stash"))

;;;###autoload
(defun dired-git-stash-pop ()
  "Stash pop all for marked directories in Dired buffer."
  (interactive)
  (dired-git--shell-command-in-marked-dirs "git stash pop"))

;;;###autoload
(defun dired-git-reset-hard ()
  "Reset --hard all for marked directories in Dired buffer."
  (interactive)
  (dired-git--shell-command-in-marked-dirs "git reset --hard"))

;;;###autoload
(defun dired-git-branch (branch)
  "Checkout to BRANCH all for marked directories in Dired buffer."
  (interactive (list (read-string "Branch name: ")))
  (dired-git--shell-command-in-marked-dirs
   (format "git checkout %s" (shell-quote-argument branch))))

;;;###autoload
(defun dired-git-tag (tag)
  "Tag current HEAD to TAG all for marked directories in Dired buffer."
  (interactive (list (read-string "Tag name: ")))
  (dired-git--shell-command-in-marked-dirs
   (format "git tag %s" (shell-quote-argument tag))))

;;;###autoload
(defun dired-git-fetch ()
  "Fetch all for marked directories in Dired buffer."
  (interactive)
  (dired-git--shell-command-in-marked-dirs "git fetch --all"))

;;;###autoload
(defun dired-git-pull ()
  "Pull for marked directories in Dired buffer."
  (interactive)
  (dired-git--shell-command-in-marked-dirs "git pull"))

;;;###autoload
(defun dired-git-merge (branch)
  "Merge BRANCH for marked directories in Dired buffer."
  (interactive (list (read-string "Branch name: ")))
  (dired-git--shell-command-in-marked-dirs
   (format "git merge %s" (shell-quote-argument branch))))

;;;###autoload
(defun dired-git-push ()
  "Push for marked directories in Dired buffer."
  (interactive)
  (dired-git--shell-command-in-marked-dirs "git push"))

;;;###autoload
(defun dired-git-run (command)
  "Invoke COMMAND for marked directories in Dired buffer."
  (interactive (list (read-string "Command: " "git ")))
  (dired-git--shell-command-in-marked-dirs
   (mapconcat #'shell-quote-argument (split-string command " ") " ")))

(defun dired-git-dispatch ()
  "Choose a Git command for the marked directories."
  (interactive)
  (let* ((commands '("status" "stage" "unstage" "commit" "stash" "stash-pop"
                     "branch" "tag" "fetch" "pull" "merge" "push" "reset-hard"
                     "run"))
         (choice (completing-read "Dired Git command: " commands nil t nil nil "status")))
    (call-interactively (intern (concat "dired-git-" choice)))))


;;; Minor mode management

(defun dired-git--teardown ()
  "Stop updating annotations and remove existing overlays."
  (remove-hook 'dired-after-readin-hook #'dired-git-refresh t)
  (remove-hook 'change-major-mode-hook #'dired-git--teardown t)
  (setq dired-git--cache nil
        dired-git--request nil)
  (save-restriction
    (widen)
    (dired-git--remove-overlays)))

;;;###autoload
(define-minor-mode dired-git-mode
  "Display Git information alongside repositories listed in Dired."
  :lighter " Dired-git"
  :group 'dired-git
  :keymap `((,(kbd "=") . dired-git-dispatch))
  (cond
   ((not dired-git-mode)
    (dired-git--teardown))
   ((derived-mode-p 'dired-mode)
    (add-hook 'dired-after-readin-hook #'dired-git-refresh nil t)
    (add-hook 'change-major-mode-hook #'dired-git--teardown nil t)
    (dired-git-refresh))
   (t
    (setq dired-git-mode nil)
    (user-error "Dired Git mode requires Dired"))))

(provide 'dired-git)

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; dired-git.el ends here
