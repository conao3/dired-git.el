;;; dired-git.el --- Git integration for Dired  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Version: 0.0.1
;; Keywords: tools
;; Package-Requires: ((emacs "26.1"))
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
(require 'subr-x)
(require 'dired)

(declare-function all-the-icons-octicon "ext:all-the-icons" (icon &rest args))

(defgroup dired-git nil
  "Git integration for Dired."
  :prefix "dired-git-"
  :group 'tools
  :link '(url-link :tag "GitHub" "https://github.com/conao3/dired-git.el"))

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

(defun dired-git--root-candidate-p (directory)
  "Return non-nil when local DIRECTORY has a Git worktree marker."
  (and (not (file-remote-p directory))
       (file-directory-p directory)
       (let ((marker (expand-file-name ".git" (file-name-as-directory directory))))
         (or (file-directory-p marker) (file-regular-p marker)))))

(defun dired-git--repositories ()
  "Return the Git working tree roots listed in this Dired buffer."
  (let (directories)
    (dired-git--map-entries
     (lambda (file)
       (when (and (not (member (file-name-nondirectory (directory-file-name file))
                               '("." "..")))
                  (dired-git--root-candidate-p file))
         (push file directories))))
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
      (list :branch (if (and (equal branch "(detached)") oid
                             (not (equal oid "(initial)")))
                        (concat "HEAD " (substring oid 0 (min 7 (length oid))))
                      branch)
            :ahead ahead :behind behind :changed changed :untracked untracked
            :unborn (equal oid "(initial)")))))

(defun dired-git--start (directory args callback &optional quiet)
  "Run Git with ARGS in DIRECTORY, calling CALLBACK with success and output.
When QUIET is non-nil, keep stderr out of the output."
  (let* ((default-directory (file-name-as-directory directory))
         (process-environment (copy-sequence process-environment))
         (parent (file-name-directory
                  (directory-file-name (file-truename default-directory))))
         (git-dir (when (string-match-p (regexp-quote path-separator) parent)
                    ;; Git cannot represent this parent as a discovery ceiling.
                    '("--git-dir=.git")))
         (output (generate-new-buffer " *dired-git output*"))
         (stderr (when quiet (generate-new-buffer " *dired-git stderr*"))))
    (setenv "GIT_TERMINAL_PROMPT" "0")
    ;; Let Git discover .git so that it checks the repository's ownership, but
    ;; keep it from falling back to an enclosing repository.
    (setenv "GIT_DIR" nil)
    (setenv "GIT_CEILING_DIRECTORIES"
            (concat parent path-separator (getenv "GIT_CEILING_DIRECTORIES")))
    (let ((process
           (condition-case err
               (make-process
                :name "dired-git" :buffer output :stderr stderr
                :command (append '("git") git-dir '("--work-tree=.") args)
                :connection-type 'pipe :noquery t
                :sentinel
                (lambda (process _event)
                  (when (memq (process-status process) '(exit signal failed))
                    (let ((success (and (eq (process-status process) 'exit)
                                        (zerop (process-exit-status process))))
                          (contents (with-current-buffer output (buffer-string))))
                      (when stderr
                        (let ((pipe (get-buffer-process stderr)))
                          (when pipe (set-process-query-on-exit-flag pipe nil)))
                        (kill-buffer stderr))
                      (kill-buffer output)
                      (funcall callback success contents)))))
             (file-error
              (when stderr (kill-buffer stderr))
              (kill-buffer output)
              (run-at-time 0 nil callback nil (error-message-string err))
              nil))))
      ;; These are noninteractive commands; a reader must see EOF.
      (when (and process (process-live-p process))
        (ignore-errors (process-send-eof process))))))

(defun dired-git--run-queue (directories args receive finish &optional active-p quiet)
  "Run Git ARGS in DIRECTORIES, calling RECEIVE with each result.
Call FINISH when done.  Stop launching work when ACTIVE-P returns nil.
Pass QUIET to the subprocess runner to omit stderr."
  (let ((running 0)
        (limit (max 1 dired-git-parallel)))
    (cl-labels
        ((active () (and directories (or (not active-p) (funcall active-p))))
         (next ()
           (while (and (< running limit) (active))
             (let ((directory (pop directories)))
               (cl-incf running)
               (dired-git--start
                directory args
                (lambda (success output)
                  (cl-decf running)
                  (unwind-protect
                      (funcall receive directory success output)
                    (next)))
                quiet)))
           (when (zerop running) (funcall finish))))
      (next))))

(defun dired-git--current-request-p (buffer request)
  "Return non-nil when REQUEST can still update BUFFER."
  (and (buffer-live-p buffer)
       (with-current-buffer buffer
         (and dired-git-mode (eq dired-git--request request)))))

(defun dired-git--collect (buffer request directories)
  "Collect Git status for DIRECTORIES while REQUEST is current in BUFFER."
  (let ((table (make-hash-table :test #'equal))
        (active (lambda () (dired-git--current-request-p buffer request)))
        ambiguous)
    (dired-git--run-queue
     directories
     ;; An empty value keeps the repository's monitor command from running.
     '("-c" "core.fsmonitor=" "--no-optional-locks" "status" "--porcelain=v2" "-z"
       "--branch" "--ahead-behind" "--untracked-files=normal")
     (lambda (directory success output)
       (when success
         (let ((status (dired-git--parse-status output)))
           (when status
             (puthash directory status table)
             ;; Only a generated HEAD label can contain a space.  Git also
             ;; reports "(detached)" for a branch literally named that.
             (when (string-prefix-p "HEAD " (plist-get status :branch))
               (push directory ambiguous))))))
     (lambda ()
       (dired-git--run-queue
        ambiguous '("symbolic-ref" "-q" "HEAD")
        (lambda (directory success output)
          (when (and success (equal (string-trim-right output)
                                    "refs/heads/(detached)"))
            (plist-put (gethash directory table) :branch "(detached)")))
        (lambda ()
          (when (funcall active)
            (with-current-buffer buffer
              (save-restriction
                (widen)
                (setq dired-git--request nil
                      dired-git--cache table)
                (dired-git--render table)))))
        active t))
     active t)))

(defun dired-git--annotation (status)
  "Format the Git annotation for STATUS."
  (let ((branch (plist-get status :branch))
        (ahead (plist-get status :ahead))
        (behind (plist-get status :behind))
        (changed (plist-get status :changed))
        (untracked (plist-get status :untracked)))
    (concat
     (when (and (display-graphic-p)
                (find-font (font-spec :family "github-octicons"))
                (require 'all-the-icons nil t))
       (concat (all-the-icons-octicon "git-branch") " "))
     (propertize branch 'face (if (member branch '("main" "master"))
                                  'dired-git-branch-master
                                'dired-git-branch-else))
     (if (and ahead behind)
         (format "  +%d -%d" ahead behind)
       "  no upstream")
     (when (plist-get status :unborn) "  no commits")
     (if (or changed untracked)
         (concat (when changed "  modified") (when untracked "  untracked"))
       "  clean"))))

(defun dired-git--render (table)
  "Replace Git overlays with annotations from TABLE."
  (dired-git--remove-overlays)
  (unless (zerop (hash-table-count table))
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
                               (dired-git--annotation status))))))))

;;;###autoload
(defun dired-git-refresh (&optional buffer cachep)
  "Refresh Git annotations for BUFFER, defaulting to the current buffer.
If CACHEP is non-nil, reuse the last completed Git query when available."
  (interactive)
  (with-current-buffer (or buffer (current-buffer))
    (save-restriction
      (widen)
      (cond
       ((or (not dired-git-mode)
            (file-remote-p default-directory)
            (not (executable-find "git"))
            (member (directory-file-name (expand-file-name default-directory))
                    (mapcar (lambda (dir)
                              (directory-file-name (expand-file-name dir)))
                            dired-git-disable-dirs)))
        (setq dired-git--request nil
              dired-git--cache nil)
        (dired-git--remove-overlays))
       ((and cachep dired-git--cache)
        (dired-git--render dired-git--cache))
       ((and cachep dired-git--request))
       (t
        (let ((request (list 'dired-git)))
          (setq dired-git--request request)
          (dired-git--collect (current-buffer) request (dired-git--repositories))))))))

;;;###autoload
(defun dired-git-refresh-using-cache ()
  "Redraw Git overlays from the cache, querying Git if needed."
  (interactive)
  (dired-git-refresh nil 'cache))

(defun dired-git--record-result (buffer directory success output)
  "In BUFFER, record DIRECTORY Git command SUCCESS and OUTPUT."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (goto-char (point-max))
      (insert (format "\n%s [%s]\n" directory (if success "ok" "failed")))
      (unless (string-empty-p output)
        (insert output)
        (unless (bolp) (insert "\n"))))))

(defun dired-git--command-in-marked-dirs (args)
  "Run Git ARGS in marked Dired worktrees and return a results buffer."
  (unless (executable-find "git")
    (user-error "Cannot find Git"))
  (let* ((source (current-buffer))
         (marked (dired-get-marked-files))
         (directories (cl-remove-if-not #'dired-git--root-candidate-p marked))
         (skipped (cl-set-difference marked directories :test #'equal))
         (failed 0))
    (unless directories
      (user-error "Select at least one local Git working tree root"))
    (let ((results (generate-new-buffer "*Dired Git*")))
      (with-current-buffer results
        (insert (format "Git command: %S\n" args))
        (dolist (directory skipped)
          (insert (format "\n%s [skipped: not a local Git worktree root]\n" directory))))
      (dired-git--run-queue
       directories args
       (lambda (directory success output)
         (unless success (cl-incf failed))
         (dired-git--record-result results directory success output))
       (lambda ()
         (when (buffer-live-p results)
           (with-current-buffer results
             (goto-char (point-min))
             (special-mode))
           (display-buffer results))
         (message "Dired Git: %d succeeded, %d failed, %d skipped"
                  (- (length directories) failed) failed (length skipped))
         (when (buffer-live-p source)
           (with-current-buffer source
             (when dired-git-mode (dired-git-refresh))))))
      results)))

(defun dired-git--ref-argument (name)
  "Return NAME unless it is empty or would be parsed as an option."
  (when (or (string-empty-p name) (string-prefix-p "-" name))
    (user-error "Enter a nonempty Git name that does not start with '-'"))
  name)

;;;###autoload
(defun dired-git-status ()
  "Show Git status for the marked Dired directories."
  (interactive)
  (dired-git--command-in-marked-dirs '("status")))

;;;###autoload
(defun dired-git-commit (msg)
  "Commit with MSG for marked directories in Dired buffer."
  (interactive (list (read-string "Commit message: ")))
  (dired-git--command-in-marked-dirs
   (list "commit" "-a" "-m" msg)))

;;;###autoload
(defun dired-git-stage ()
  "Stage all for marked directories in Dired buffer."
  (interactive)
  (dired-git--command-in-marked-dirs '("add" "-A")))

;;;###autoload
(defun dired-git-unstage ()
  "Unstage all for marked directories in Dired buffer."
  (interactive)
  (dired-git--command-in-marked-dirs '("reset" "--mixed")))

;;;###autoload
(defun dired-git-stash ()
  "Stash all for marked directories in Dired buffer."
  (interactive)
  (dired-git--command-in-marked-dirs '("stash")))

;;;###autoload
(defun dired-git-stash-pop ()
  "Stash pop all for marked directories in Dired buffer."
  (interactive)
  (dired-git--command-in-marked-dirs '("stash" "pop")))

;;;###autoload
(defun dired-git-reset-hard ()
  "Reset --hard all for marked directories in Dired buffer."
  (interactive)
  (dired-git--command-in-marked-dirs '("reset" "--hard")))

;;;###autoload
(defun dired-git-branch (branch)
  "Checkout to BRANCH all for marked directories in Dired buffer."
  (interactive (list (read-string "Branch name: ")))
  (dired-git--command-in-marked-dirs
   (list "checkout" (dired-git--ref-argument branch) "--")))

;;;###autoload
(defun dired-git-tag (tag)
  "Tag current HEAD to TAG all for marked directories in Dired buffer."
  (interactive (list (read-string "Tag name: ")))
  (dired-git--command-in-marked-dirs
   (list "tag" "--" (dired-git--ref-argument tag))))

;;;###autoload
(defun dired-git-fetch ()
  "Fetch all for marked directories in Dired buffer."
  (interactive)
  (dired-git--command-in-marked-dirs '("fetch" "--all")))

;;;###autoload
(defun dired-git-pull ()
  "Pull for marked directories in Dired buffer."
  (interactive)
  (dired-git--command-in-marked-dirs '("pull")))

;;;###autoload
(defun dired-git-merge (branch)
  "Merge BRANCH for marked directories in Dired buffer."
  (interactive (list (read-string "Branch name: ")))
  (dired-git--command-in-marked-dirs
   (list "merge" "--" (dired-git--ref-argument branch))))

;;;###autoload
(defun dired-git-push ()
  "Push for marked directories in Dired buffer."
  (interactive)
  (dired-git--command-in-marked-dirs '("push")))

(defun dired-git--split-arguments (command)
  "Split COMMAND into arguments without shell expansion or execution."
  (let ((index 0)
        (length (length command))
        token quote started arguments)
    (while (< index length)
      (let ((character (aref command index)))
        (cond
         ((and (not quote) (memq character '(?\s ?\t ?\n ?\r)))
          (when started
            (push (concat (nreverse token)) arguments)
            (setq token nil started nil)))
         ((eq character quote)
          (setq quote nil))
         ((and (not quote) (memq character '(?\" ?\')))
          (setq quote character started t))
         ((and (eq character ?\\) (not (eq quote ?\')))
          (cl-incf index)
          (when (= index length) (user-error "Incomplete escape in Git command"))
          (push (aref command index) token)
          (setq started t))
         (t (push character token) (setq started t))))
      (cl-incf index))
    (when quote (user-error "Unclosed quote in Git command"))
    (when started (push (concat (nreverse token)) arguments))
    (nreverse arguments)))

;;;###autoload
(defun dired-git-run (command)
  "Run Git COMMAND for marked Dired worktrees.
COMMAND may start with \"git \".  Quotes and backslashes group arguments;
shell operators and expansions are not interpreted."
  (interactive (list (read-string "Command: " "git ")))
  (let ((args (dired-git--split-arguments command)))
    (when (equal (car args) "git") (pop args))
    (unless args (user-error "Enter a Git command"))
    (dired-git--command-in-marked-dirs args)))

(defun dired-git-dispatch ()
  "Choose a Git command for the marked directories."
  (interactive)
  (let* ((commands '("status" "stage" "unstage" "commit" "stash" "stash-pop"
                     "branch" "tag" "fetch" "pull" "merge" "push" "reset-hard"
                     "run" "refresh"))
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
