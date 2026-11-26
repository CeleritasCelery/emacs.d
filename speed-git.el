;;; -*- lexical-binding: t; -*-

(require 'xterm-color)

(defgroup speed-git nil
  "Quick git status buffer."
  :group 'tools)

(defvar speed-git-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "s") 'speed-git-stage-file-at-point)
    (define-key map (kbd "u") 'speed-git-unstage-file-at-point)
    (define-key map (kbd "d") 'speed-git-diff-file-at-point)
    (define-key map (kbd "D") 'speed-git-diff-section-at-point)
    (define-key map (kbd "g") 'speed-git-refresh)
    (define-key map (kbd "q") 'kill-current-buffer)
    (define-key map (kbd "x") 'speed-git-restore-and-clean)
    map)
  "Keymap for speed-git-mode.")

(define-prefix-command 'speed-git-commit-prefix)
(define-key speed-git-commit-prefix (kbd "c") #'speed-git-commit)
(define-key speed-git-mode-map (kbd "c") #'speed-git-commit-prefix)

(defvar speed-git-commit-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'speed-git-commit-finish)
    (define-key map (kbd "C-c C-k") #'speed-git-commit-abort)
    map)
  "Keymap for `speed-git-commit-mode'.")

(with-eval-after-load 'evil
  (add-hook 'speed-git-mode-hook (lambda () (evil-surround-mode -1)))
  (evil-set-initial-state 'speed-git-commit-mode 'insert)
  (general-def '(normal visual motion) speed-git-mode-map
    "s" #'speed-git-stage-file-at-point
    "u" #'speed-git-unstage-file-at-point
    "gr" #'speed-git-refresh
    "q" #'kill-current-buffer
    "d" #'speed-git-diff-file-at-point
    "D" #'speed-git-diff-section-at-point
    "x" #'speed-git-restore-and-clean
    "c" #'speed-git-commit-prefix))


(define-derived-mode speed-git-mode fundamental-mode "SpeedGit"
  "A major mode for quickly staging and unstaging git files."
  (setq major-mode 'speed-git-mode)
  (setq mode-name "SpeedGit")
  (use-local-map speed-git-mode-map)
  (setq-local buffer-read-only t))

(defvar-local speed-git-commit-status-buffer nil
  "Speed-git status buffer from which this commit was started.")

(defvar-local speed-git-commit-window nil
  "Window displaying the current speed-git commit message.")

(defvar-local speed-git-commit-delete-window nil
  "Non-nil when finishing the commit should delete its window.")

(define-derived-mode speed-git-commit-mode text-mode "SpeedGit-Commit"
  "Major mode for writing a speed-git commit message."
  (setq-local header-line-format
              "Finish with C-c C-c; abort with C-c C-k"))

(defun speed-git-commit ()
  "Open a buffer in which to write a Git commit message."
  (interactive)
  (let ((status-buffer (current-buffer))
        (directory default-directory)
        (windows-before (window-list))
        (commit-buffer (get-buffer-create "*speed-git-commit*")))
    (with-current-buffer commit-buffer
      (unless (derived-mode-p 'speed-git-commit-mode)
        (speed-git-commit-mode))
      (setq default-directory directory)
      (setq speed-git-commit-status-buffer status-buffer))
    (pop-to-buffer commit-buffer)
    (setq speed-git-commit-window (selected-window))
    (setq speed-git-commit-delete-window
          (not (memq speed-git-commit-window windows-before)))
    (goto-char (point-max))))

(defun speed-git--close-commit-buffer (status-buffer)
  "Close the commit buffer and return to STATUS-BUFFER.
Delete the commit window if `speed-git-commit' created it."
  (let ((commit-buffer (current-buffer))
        (commit-window speed-git-commit-window)
        (delete-window-p speed-git-commit-delete-window))
    (set-buffer-modified-p nil)
    (kill-buffer commit-buffer)
    (cond
     ((and delete-window-p (window-live-p commit-window))
      (delete-window commit-window))
     ((buffer-live-p status-buffer)
      (pop-to-buffer status-buffer)))))

(defun speed-git-commit-finish ()
  "Commit staged changes using the current buffer as the message."
  (interactive)
  (unless (string-match-p "[^[:space:]]"
                          (buffer-substring-no-properties
                           (point-min) (point-max)))
    (user-error "Commit message cannot be empty"))
  (let ((status-buffer speed-git-commit-status-buffer)
        (output-buffer (get-buffer-create "*speed-git-commit-output*")))
    (with-current-buffer output-buffer
      (erase-buffer))
    (let ((exit-code
           (process-file
            "git" nil output-buffer nil
            "commit" "-m"
            (buffer-substring-no-properties (point-min) (point-max)))))
      (if (zerop exit-code)
          (progn
            (when (buffer-live-p status-buffer)
              (with-current-buffer status-buffer
                (speed-git-refresh)))
            (speed-git--close-commit-buffer status-buffer)
            (kill-buffer output-buffer)
            (message "Git commit created"))
        (display-buffer output-buffer)
        (user-error "Git commit failed; see %s"
                    (buffer-name output-buffer))))))

(defun speed-git-commit-abort ()
  "Abort editing the current speed-git commit message."
  (interactive)
  (speed-git--close-commit-buffer speed-git-commit-status-buffer)
  (message "Git commit aborted"))

(defun speed-git-get-filename-at-point ()
  "Extracts the status and filename from the current line in a git status buffer.
Returns a list (STATUS FILENAME), or raises an error if no file is found.
STATUS is a string like \"deleted:\", \"modified:\", etc., or \"untracked\" for untracked files."
  (save-excursion
    (beginning-of-line)
    (cond
     ;; Matches lines like "deleted: path/to/file", "modified: path/to/file"
     ((re-search-forward "^\t\\(both modified:\\|modified:\\|new file:\\|deleted:\\|renamed:\\|copied:\\) +\\(.*\\)$" (line-end-position) t)
      (list (match-string 1) (match-string 2)))
     ;; Matches lines for porcelain format
     ((re-search-forward "^\t\\(UU\\|AA\\|DD\\|AU\\|UA\\|DU\\|UD\\|\\?\\?\\| M\\| A\\| D\\) \\(.*\\)$" (line-end-position) t) ; for --porcelain=v1
      (list (match-string 1) (match-string 2)))
     ;; Matches lines that are just filenames (typically untracked files)
     ((re-search-forward "^\t\\([^ ]+\\)" (line-end-position) t)
      (list "untracked" (match-string 1)))
     (t
      (user-error "no file at point found")))))

(defun speed-git-run-git-command (command args)
  "Run git COMMAND with ARGS."
  (let ((git-command
         (mapconcat #'shell-quote-argument
                    (cons "git" (cons command args))
                    " ")))
    (unless default-directory
      (error "Not in a git repository"))
    (shell-command git-command)))

(defun speed-git-get-file-infos-in-selection ()
  "Returns a list of (STATUS . FILENAME) for files in the active region,
or for the file at point if no region is active.
Ignores lines where no file is found and returns an empty list in such cases for regions,
or prints a message and returns an empty list for the point case."
  (let ((file-infos '()))
    (if (use-region-p)
        (let ((beg (region-beginning))
              (end (region-end)))
          (when (< end beg)
            (setq end beg)
            (setq beg (region-end)))
          (save-excursion
           (goto-char beg)
           (while (< (point) end)
             (condition-case nil
                 (let ((file-info (speed-git-get-filename-at-point)))
                   (when file-info (push file-info file-infos)))
               (user-error nil))        ; Ignore lines in region where no file is found
             (forward-line 1))))
      ;; No region, try to get file at point
      (condition-case nil
          (let ((file-info (speed-git-get-filename-at-point)))
            (when file-info (push file-info file-infos)))
        (user-error (message "No file at point found")))) ; Message if no file at point
    (nreverse file-infos)))

(defun speed-git-stage-file-at-point ()
  "Stages the file(s) at the current point or in the active region.
Uses 'git rm' for deleted files."
  (interactive)
  (let ((file-infos (speed-git-get-file-infos-in-selection))
        (had-region (use-region-p)))
    (if file-infos
        (progn
          (dolist (file-info file-infos)
            (let ((status (car file-info))
                  (filename (cadr file-info)))
              (message "Processing %s (status: %s)..." filename status)
              (if (or (string= status "deleted:")
                      ;; Handle porcelain status for deleted files:
                      ;; " D" -> deleted in worktree
                      ;; "DD" -> unmerged, both deleted
                      (string= status " D")
                      (string= status "DD"))
                  (speed-git-run-git-command "rm" (list filename))
                (speed-git-run-git-command "add" (list filename)))
              (message "Processed %s." filename)))
          (when had-region (deactivate-mark)))
      (message "No files found at point or in region."))))

(defun speed-git-refresh ()
  "Refresh the speed git buffer"
  (interactive)
  (let ((inhibit-read-only t))
    (let* ((output-buffer (get-buffer-create "*speed-git-status*"))
           (status-output (shell-command-to-string "git status"))
           (line (line-number-at-pos)))
      (erase-buffer)
      (insert status-output)
      (goto-line line))))

(defun speed-git-unstage-file-at-point ()
  "Unstages the file(s) at the current point or in the active region (git restore --staged)."
  (interactive)
  (let ((file-infos (speed-git-get-file-infos-in-selection))
        (had-region (use-region-p)))
    (if file-infos
        (progn
          (dolist (file-info file-infos)
            (let* ((filename (cadr file-info))) ;; Status not strictly needed for unstage
              (message "Unstaging %s..." filename)
              (speed-git-run-git-command "restore" (list "--staged" filename))
              (message "Unstaged %s." filename)))
          (when had-region (deactivate-mark)))
      (message "No files found at point or in region."))))

(defcustom speed-git-use-difftastic t
  "When non-nil, render diffs with difftastic if its binary can be found.
Falls back to plain `git diff' output in `diff-mode' otherwise."
  :type 'boolean
  :group 'speed-git)

(defcustom speed-git-difftastic-executable "difft"
  "Name or absolute path of the difftastic binary.
Resolved on the remote host when the repository is remote, where the
non-interactive PATH is often thin; set an absolute path per host with
connection-local variables if the bare name is not found."
  :type 'string
  :group 'speed-git)

(define-derived-mode speed-git-diff-mode special-mode "SpeedGit-Diff"
  "Major mode for difftastic output in speed-git.")

(defun speed-git--difftastic-executable ()
  "Return difftastic's path as seen from `default-directory', or nil."
  (when speed-git-use-difftastic
    (let ((found (executable-find speed-git-difftastic-executable
                                  (file-remote-p default-directory))))
      (and found (file-local-name found)))))

(defun speed-git--diff-width ()
  "Column width to request from difftastic."
  (max 80 (- (frame-width) 2)))

(defun speed-git--diff-buffer (filename)
  "Return a buffer showing the diff of FILENAME against HEAD."
  (let* ((dir default-directory)
         (difft (speed-git--difftastic-executable))
         (process-environment
          (if difft
              (cons (format "GIT_EXTERNAL_DIFF=%s --color always --width %d"
                            (shell-quote-argument difft)
                            (speed-git--diff-width))
                    process-environment)
            process-environment))
         (buffer (get-buffer-create "*speed-git-diff*")))
    (with-current-buffer buffer
      (let ((inhibit-read-only t)
            (default-directory dir))
        (erase-buffer)
        (process-file "git" nil t nil "diff" "HEAD" "--" filename)
        (if difft
            (progn
              (let ((buffer-read-only nil))
                (xterm-color-colorize-buffer))
              (speed-git-diff-mode))
          (diff-mode)))
      (setq default-directory dir)
      (goto-char (point-min)))
    buffer))

(defun speed-git-toggle-difftastic ()
  "Toggle difftastic rendering of speed-git diffs."
  (interactive)
  (setq speed-git-use-difftastic (not speed-git-use-difftastic))
  (message "speed-git difftastic %s"
           (if speed-git-use-difftastic "enabled" "disabled")))

(defun speed-git--section-at-point ()
  "Return the git status section containing point.
Returns one of `staged', `unstaged', `untracked', or nil."
  (save-excursion
    (let ((section nil))
      (while (and (not section) (not (bobp)))
        (beginning-of-line)
        (cond
         ((looking-at "Changes to be committed:")
          (setq section 'staged))
         ((looking-at "Changes not staged for commit:")
          (setq section 'unstaged))
         ((looking-at "Untracked files:")
          (setq section 'untracked)))
        (unless section
          (forward-line -1)))
      section)))

(defun speed-git--diff-section-buffer (section)
  "Return a buffer with a diff of all files in SECTION.
SECTION should be `staged' or `unstaged'."
  (let* ((dir default-directory)
         (difft (speed-git--difftastic-executable))
         (process-environment
          (if difft
              (cons (format "GIT_EXTERNAL_DIFF=%s --color always --width %d"
                            (shell-quote-argument difft)
                            (speed-git--diff-width))
                    process-environment)
            process-environment))
         (args (pcase section
                 ('staged   '("diff" "--staged"))
                 ('unstaged '("diff"))))
         (buffer (get-buffer-create "*speed-git-diff*")))
    (with-current-buffer buffer
      (let ((inhibit-read-only t)
            (default-directory dir))
        (erase-buffer)
        (apply #'process-file "git" nil t nil args)
        (if difft
            (progn
              (let ((buffer-read-only nil))
                (xterm-color-colorize-buffer))
              (speed-git-diff-mode))
          (diff-mode)))
      (setq default-directory dir)
      (goto-char (point-min)))
    buffer))

(defun speed-git-diff-section-at-point ()
  "Show a difftastic diff of all files in the section at point.
Uses `git diff --staged' for the staged section and `git diff' for unstaged."
  (interactive)
  (let ((section (speed-git--section-at-point)))
    (pcase section
      ((or 'staged 'unstaged)
       (pop-to-buffer (speed-git--diff-section-buffer section)))
      ('untracked
       (user-error "No diff available for untracked files"))
      (_ (user-error "Not in a staged or unstaged section")))))

(defun speed-git-diff-file-at-point ()
  "Show staged and unstaged changes for the file at point.
Untracked files have no diff, so visit them instead."
  (interactive)
  (let ((file-infos (speed-git-get-file-infos-in-selection))
        (had-region (use-region-p)))
    (if file-infos
        (progn
          (dolist (file-info file-infos)
            (let ((status (car file-info))
                  (filename (cadr file-info)))
             (if (or (string= status "untracked")
                     (string= status "??"))
                 (progn
                   (message "Opening untracked file %s..." filename)
                   (pop-to-buffer (find-file-noselect (expand-file-name filename))))
              (message "Displaying git diff for %s..." filename)
              (pop-to-buffer (speed-git--diff-buffer filename)))))
          (when had-region (deactivate-mark)))
      (message "No files found at point or in region."))))

(defun speed-git-restore-and-clean ()
  "Discard tracked changes and delete untracked files at point or in region.
For tracked files, restore both staged and unstaged changes from HEAD."
  (interactive)
  (let ((file-infos (speed-git-get-file-infos-in-selection))
        (had-region (use-region-p)))
    (if file-infos
        (progn
          (dolist (file-info file-infos)
            (let ((status (car file-info))
                  (filename (cadr file-info)))
              (cond
               ;; Untracked files - delete them
               ((or (string= status "untracked")
                    (string= status "??"))
                (message "Deleting untracked file %s..." filename)
                (if (file-directory-p filename)
                    (delete-directory filename t)
                  (delete-file filename))
                (message "Deleted %s." filename))
               ;; Restore tracked files in both the index and working tree.
               (t
                (message "Restoring tracked file %s..." filename)
                (speed-git-run-git-command
                 "restore"
                 (list "--source=HEAD" "--staged" "--worktree" "--" filename))
                (message "Restored %s." filename)))))
          (when had-region (deactivate-mark))
          (speed-git-refresh))
      (message "No files found at point or in region."))))

(defun speed-git-status ()
  "Runs git status and displays the output in a new buffer with speed-git-mode."
  (interactive)
  (let ((default-directory (magit-toplevel))
        (output-buffer (get-buffer "*speed-git-status*"))
        (inhibit-read-only t))
    (unless default-directory
      (error "Not in a git repository"))
    (if (not (null output-buffer))
        (kill-buffer output-buffer))
    (let ((output-buffer (get-buffer-create "*speed-git-status*"))
          (status-output (shell-command-to-string "git status")))
      (with-current-buffer output-buffer
        (erase-buffer)
        (insert status-output)
        (speed-git-mode))
      (switch-to-buffer output-buffer))))

;; Example usage:
;; M-x speed-git-status
