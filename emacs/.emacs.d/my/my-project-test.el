;;; my-project-test.el --- Worktree command tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Exercise the worktree commands without touching the user's projects.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'ert-x)
(require 'projectile)
(require 'subr-x)

;; Global mode installs hooks that write the user's project history on exit.
(eval-and-compile
  (cl-letf (((symbol-function 'projectile-mode) #'ignore))
    (require 'my-project)))

(defun dotfiles--project-test-selection-error (selection)
  "Return the error for SELECTION without resolving it or contacting a host."
  (cl-letf (((symbol-function 'projectile-project-root) #'ignore)
            ((symbol-function 'projectile-known-projects) #'ignore)
            ((symbol-function 'projectile-completing-read)
             (lambda (prompt _choices &rest _)
               (should (equal prompt "Remove worktree: "))
               selection))
            ((symbol-function 'file-truename) #'ert-fail)
            ((symbol-function 'shell-command) #'ert-fail))
    (cadr (should-error (kill-buffers-rm-worktree nil) :type 'user-error))))

(ert-deftest dotfiles--rm-worktree-remote-test ()
  "Reject a remote selection before resolving its truename."
  (let ((root "/ssh:example.invalid:/repo/"))
    (should (equal (dotfiles--project-test-selection-error root)
                   (concat "Removing a remote worktree is not supported: "
                           root)))))

(ert-deftest dotfiles--rm-worktree-relative-remote-test ()
  "Joining the selection to its base can produce a remote path."
  (let ((default-directory "/")
        (root "ssh:example.invalid:/repo/"))
    (should (equal (dotfiles--project-test-selection-error root)
                   (concat "Removing a remote worktree is not supported: "
                           root)))))

(ert-deftest dotfiles--rm-worktree-empty-selection-test ()
  "An empty reply must not expand to the caller's directory."
  (should (equal (dotfiles--project-test-selection-error "")
                 "No worktree selected")))

(ert-deftest dotfiles--rm-worktree-parent-after-symlink-test ()
  "Follow a symlink before resolving a parent component."
  (ert-with-temp-directory directory
    (let* ((base (file-truename directory))
           (parent (expand-file-name "other/" base))
           (child (expand-file-name "sub/" parent))
           (root (expand-file-name "topic/" parent))
           (selection (concat base "link/../topic/"))
           calls)
      (make-directory child t)
      (make-directory root)
      (make-directory (expand-file-name "topic/" base))
      (make-symbolic-link child (expand-file-name "link" base))
      (cl-letf (((symbol-function 'projectile-project-root)
                 (lambda () selection))
                ((symbol-function 'yes-or-no-p) #'ignore)
                ((symbol-function 'shell-command)
                 (lambda (command)
                   (push (list default-directory command) calls)
                   0)))
        (should-error (kill-buffers-rm-worktree nil) :type 'user-error)
        (should (equal calls
                       (list (list parent
                                   (concat "gitrmworktree --check "
                                           (shell-quote-argument root))))))))))

(ert-deftest dotfiles--rm-worktree-check-failure-test ()
  "A failed check leaves the caller alive without even asking to kill it."
  (ert-with-temp-directory directory
    (let* ((parent (file-truename directory))
           (root (expand-file-name "topic 'a & b'/" parent))
           (check (concat "gitrmworktree --check --force --require-root "
                          (shell-quote-argument root)))
           calls)
      (make-directory root)
      (with-temp-buffer
        (rename-buffer "topic" t)
        (setq default-directory root)
        (let ((caller (current-buffer)))
          (cl-letf (((symbol-function 'projectile-project-root)
                     (lambda () root))
                    ((symbol-function 'yes-or-no-p) #'ert-fail)
                    ((symbol-function 'shell-command)
                     (lambda (command)
                       (push (list default-directory command) calls)
                       2)))
            (should-error (kill-buffers-rm-worktree t) :type 'user-error)
            (should (buffer-live-p caller))
            (should (equal default-directory root))
            (should (equal calls (list (list parent check))))))))))

(ert-deftest dotfiles--rm-worktree-cancel-test ()
  "Declining after validation must stop callers and preserve buffers."
  (ert-with-temp-directory directory
    (with-temp-buffer
      (rename-buffer "worktree file" t)
      (setq default-directory (file-truename directory))
      (let ((caller (current-buffer))
            (root default-directory)
            calls)
        (cl-letf (((symbol-function 'projectile-project-root) (lambda () root))
                  ((symbol-function 'yes-or-no-p) #'ignore)
                  ((symbol-function 'shell-command)
                   (lambda (command) (push command calls) 0)))
          (should (equal (cadr (should-error (kill-buffers-rm-worktree nil)
                                             :type 'user-error))
                         (concat "Cancelled removal of " root)))
          (should (buffer-live-p caller))
          (should (equal calls
                         (list (concat "gitrmworktree --check "
                                       (shell-quote-argument root))))))))))

(ert-deftest dotfiles--rm-worktree-kill-veto-test ()
  "A buffer can still veto its own kill after the user confirms."
  (ert-with-temp-directory directory
    (let ((root (file-truename directory))
          (buffer (generate-new-buffer "worktree file"))
          queried calls)
      (unwind-protect
          (with-current-buffer buffer
            (setq default-directory root)
            (cl-letf (((symbol-function 'projectile-project-root)
                       (lambda () root))
                      ((symbol-function 'yes-or-no-p) #'always)
                      ((symbol-function 'shell-command)
                       (lambda (command) (push command calls) 0)))
              (let ((kill-buffer-query-functions
                     (list (lambda () (push (current-buffer) queried) nil))))
                (should (equal (cadr (should-error
                                      (kill-buffers-rm-worktree nil)
                                      :type 'user-error))
                               (concat "Not removing " root
                                       ", buffers still open: "
                                       (buffer-name buffer)))))
              (should (equal queried (list buffer)))
              (should (buffer-live-p buffer))
              (should (equal calls
                             (list (concat "gitrmworktree --check "
                                           (shell-quote-argument root)))))))
        (kill-buffer buffer)))))

(ert-deftest dotfiles--rm-worktree-refusal-test ()
  "A refusal on the second run must leave project state intact."
  (ert-with-temp-directory root
    (let ((key (file-truename root))
          (projectile-known-projects (list root))
          (projectile-projects-cache (make-hash-table :test 'equal))
          (nested (expand-file-name "nested/" root))
          (calls 0))
      (make-directory nested)
      (puthash key '("file") projectile-projects-cache)
      (with-temp-buffer
        (setq default-directory nested)
        (cl-letf (((symbol-function 'projectile-project-root) (lambda () root))
                  ((symbol-function 'yes-or-no-p) #'always)
                  ((symbol-function 'projectile-remove-known-project)
                   #'ert-fail)
                  ((symbol-function 'lsp-workspace-folders-remove) #'ert-fail)
                  ((symbol-function 'shell-command)
                   (lambda (_command) (if (= (cl-incf calls) 1) 0 2))))
          (let ((err (should-error (kill-buffers-rm-worktree nil)
                                   :type 'user-error)))
            (should (string-match-p "failed (2)" (cadr err)))
            (should-not (string-match-p "Worktree removed" (cadr err))))
          (should (= calls 2))
          (should (equal default-directory nested))
          (should (equal projectile-known-projects (list root)))
          (should (equal (gethash key projectile-projects-cache)
                         '("file"))))))))

(ert-deftest dotfiles--rm-worktree-late-failure-test ()
  "Report a late Git failure after clearing the deleted project's state."
  (ert-with-temp-directory directory
    (let* ((parent (file-truename directory))
           (root (expand-file-name "work tree/" parent))
           (alias (expand-file-name "self/" root))
           (external (expand-file-name "external/" parent))
           (build (expand-file-name "build/" parent))
           (nested (expand-file-name "link/" alias))
           (projectile-known-projects
            (mapcar #'abbreviate-file-name (list root alias)))
           (projectile-projects-cache (make-hash-table :test 'equal))
           (args (concat "--force --require-root "
                         (shell-quote-argument root)))
           commands removed err)
      (make-directory root)
      (make-directory build)
      (make-symbolic-link "." (directory-file-name alias))
      (make-symbolic-link root (directory-file-name external))
      (make-symbolic-link build (directory-file-name nested))
      (puthash root '("file") projectile-projects-cache)
      (with-temp-buffer
        (setq default-directory nested)
        (cl-letf (((symbol-function 'projectile-project-root) (lambda () alias))
                  ((symbol-function 'yes-or-no-p) #'always)
                  ((symbol-function 'projectile-merge-known-projects) #'ignore)
                  ((symbol-function 'lsp-workspace-folders-remove)
                   (lambda (path) (push path removed)))
                  ((symbol-function 'shell-command)
                   (lambda (command)
                     (push command commands)
                     (if (cdr commands)
                         (progn (delete-directory root t) 1)
                       0))))
          (with-temp-buffer
            (setq default-directory (expand-file-name "link/" external))
            (let ((caller (current-buffer)))
              (with-temp-buffer
                (setq default-directory (expand-file-name "gone/" root))
                (with-current-buffer caller
                  (setq err (should-error (kill-buffers-rm-worktree t)
                                          :type 'user-error)))
                (should (equal default-directory parent))))
            (should (equal default-directory parent)))
          (should (equal
                   (reverse commands)
                   (list (concat "gitrmworktree --check " args)
                         (concat "gitrmworktree " args))))
          (should (equal default-directory parent))
          (should (file-directory-p build))
          (should-not projectile-known-projects)
          (should (equal removed (list root alias)))
          (should-not (gethash root projectile-projects-cache))
          (should (string-match-p "Worktree removed" (cadr err))))))))

(ert-deftest dotfiles--rm-worktree-abbreviated-cache-test ()
  "Discard abbreviated and resolved keys without evicting sibling projects."
  (ert-with-temp-directory home
    (with-environment-variables (("HOME" home))
      (let ((root (expand-file-name "~/topic/"))
            (abbreviated-home-dir nil)
            (projectile-project-root "~/topic/")
            (projectile-project-root-cache (make-hash-table :test 'equal))
            (projectile-project-type-cache (make-hash-table :test 'equal))
            (projectile-projects-cache (make-hash-table :test 'equal)))
        (make-directory root)
        (puthash "~/topic-other/" 'git projectile-project-type-cache)
        (dolist (key (list "~/topic/" (file-truename root)))
          (puthash key '("file") projectile-projects-cache))
        (cl-letf (((get 'abbreviated-home-dir 'home) nil)
                  ((symbol-function 'yes-or-no-p) #'always)
                  ((symbol-function 'projectile-remove-known-project) #'ignore)
                  ((symbol-function 'lsp-workspace-folders-remove) #'ignore)
                  ((symbol-function 'shell-command)
                   (lambda (command)
                     (unless (string-match-p "--check" command)
                       (delete-directory root))
                     0)))
          (kill-buffers-rm-worktree nil)
          (should (eq (gethash "~/topic-other/" projectile-project-type-cache)
                      'git))
          (should (= 0 (hash-table-count projectile-projects-cache))))))))

(ert-deftest dotfiles--forget-worktree-mixed-spelling-test ()
  "Unregister both roots when only one is under the home directory."
  (with-environment-variables (("HOME" "/nonexistent/home"))
    (let ((abbreviated-home-dir nil)
          (projectile-known-projects '("~/link/" "/nonexistent/topic/")))
      (cl-letf (((get 'abbreviated-home-dir 'home) nil)
                ;; It writes the user's known projects file.
                ((symbol-function 'projectile-merge-known-projects) #'ignore)
                ((symbol-function 'lsp-workspace-folders-remove) #'ignore))
        (dotfiles--forget-worktree
         '("/nonexistent/home/link/" "/nonexistent/topic/"))
        (should-not projectile-known-projects)))))

(defun dotfiles--project-test-git (&rest args)
  "Run Git with ARGS and return its trimmed output, failing on an error."
  (with-temp-buffer
    (let ((status (apply #'call-process "git" nil t nil args)))
      (should (equal (list args status (buffer-string))
                     (list args 0 (buffer-string)))))
    (string-trim (buffer-string))))

(defun dotfiles--project-test-create-worktree (setup names)
  "Run SETUP in a new repository, then create a worktree from its subdirectory.
Enter the subdirectory through a symlink to the repository.  Answer the branch
prompts with NAMES.  Return a list of the parent directory, the registered
project paths, the error message or `quit', and the local branches."
  (ert-with-temp-directory directory
    (let* ((process-environment
            (append '("GIT_CONFIG_NOSYSTEM=1" "GIT_CONFIG_GLOBAL=/dev/null"
                      "GIT_AUTHOR_NAME=Test" "GIT_COMMITTER_NAME=Test"
                      "GIT_AUTHOR_EMAIL=test@example.invalid"
                      "GIT_COMMITTER_EMAIL=test@example.invalid")
                    (seq-remove (lambda (var) (string-prefix-p "GIT_" var))
                                process-environment)))
           (parent (file-truename directory))
           (default-directory (expand-file-name "repo/" parent))
           registered message)
      (make-directory (expand-file-name "sub/" default-directory) t)
      ;; In PARENT, a sibling of the link would also be one of the repository.
      (make-directory (expand-file-name "links/" parent))
      (make-symbolic-link "../repo" (expand-file-name "links/repo" parent))
      (dotfiles--project-test-git "init" "--initial-branch=main")
      (dotfiles--project-test-git "commit" "--allow-empty" "--message=base")
      (funcall setup)
      (cl-letf (((symbol-function 'org-autotask-require-org-clock) #'ignore)
                ((symbol-function 'magit-read-string-ns)
                 (lambda (&rest _) (pop names)))
                ((symbol-function 'magit-diff-visit-directory) #'ignore)
                ((symbol-function 'projectile-add-known-project)
                 (lambda (path) (push path registered))))
        (let ((default-directory (expand-file-name "links/repo/sub/" parent)))
          (condition-case err
              (my-magit-worktree-branch)
            (user-error (setq message (cadr err)))
            (quit (setq message 'quit)))))
      (should-not names)
      (list parent registered message
            (split-string (dotfiles--project-test-git
                           "for-each-ref" "--format=%(refname:short)"
                           "refs/heads/"))))))

(ert-deftest dotfiles--create-worktree-after-collision-test ()
  "Use the replacement name for a sibling of the root, not of a subdirectory."
  (pcase-let ((`(,parent ,registered ,message ,branches)
               (dotfiles--project-test-create-worktree
                (lambda ()
                  (dotfiles--project-test-git "branch" "taken")
                  ;; Must not make the unused name `fresh' look taken.
                  (dotfiles--project-test-git "branch" "other/fresh"))
                '("taken" "fresh"))))
    (should-not message)
    (should (equal registered (list (expand-file-name "fresh" parent))))
    (should (equal branches '("fresh" "main" "other/fresh" "taken")))))

(ert-deftest dotfiles--create-worktree-failing-hook-test ()
  "Register a worktree that Git created before its hook failed."
  (pcase-let ((`(,parent ,registered ,message ,branches)
               (dotfiles--project-test-create-worktree
                (lambda ()
                  (let ((hook (expand-file-name ".git/hooks/post-checkout")))
                    (make-directory (file-name-directory hook) t)
                    (write-region "#!/bin/sh\nexit 1\n" nil hook)
                    (set-file-modes hook #o755)))
                '("topic"))))
    (should-not message)
    (should (equal registered (list (expand-file-name "topic" parent))))
    (should (equal branches '("main" "topic")))))

(ert-deftest dotfiles--create-worktree-failure-test ()
  "Leave neither a branch nor a project behind when Git rejects the path."
  (pcase-let ((`(,parent ,registered ,message ,branches)
               (dotfiles--project-test-create-worktree
                (lambda ()
                  ;; Git still has the deleted worktree registered.
                  (dotfiles--project-test-git
                   "worktree" "add" "-b" "other" "../topic")
                  (delete-directory "../topic" t))
                '("topic"))))
    (should (equal message
                   (format "Could not create worktree %s. %s"
                           (expand-file-name "topic" parent)
                           "See the Magit process buffer")))
    (should-not registered)
    (should (equal branches '("main" "other")))))

(ert-deftest dotfiles--create-worktree-occupied-test ()
  "Refuse an empty directory, which Git would accept, and a dangling link."
  (dolist (occupy (list (lambda () (make-directory "../topic"))
                        (lambda () (make-symbolic-link "gone" "../topic"))))
    (pcase-let ((`(,parent ,registered ,message ,branches)
                 (dotfiles--project-test-create-worktree occupy '("topic"))))
      (should (equal message
                     (format "Worktree directory %s already exists"
                             (expand-file-name "topic" parent))))
      (should-not registered)
      (should (equal branches '("main"))))))

(ert-deftest dotfiles--create-worktree-quit-test ()
  "Delete the branch that an interrupted Git leaves without a worktree."
  (cl-letf (((symbol-function 'magit-worktree-branch)
             (lambda (_path name _start)
               ;; On SIGINT, Git removes the worktree but keeps the branch.
               (dotfiles--project-test-git "branch" name)
               (signal 'quit nil))))
    (pcase-let ((`(,_ ,registered ,message ,branches)
                 (dotfiles--project-test-create-worktree #'ignore '("topic"))))
      (should (eq message 'quit))
      (should-not registered)
      (should (equal branches '("main"))))))

(ert-deftest dotfiles--create-worktree-late-quit-test ()
  "Register a worktree that Git finished before the user quit."
  (let ((create (symbol-function 'magit-worktree-branch)))
    (cl-letf (((symbol-function 'magit-worktree-branch)
               (lambda (&rest args)
                 (apply create args)
                 (signal 'quit nil))))
      (pcase-let ((`(,parent ,registered ,message ,branches)
                   (dotfiles--project-test-create-worktree
                    #'ignore '("topic"))))
        (should (eq message 'quit))
        (should (equal registered (list (expand-file-name "topic" parent))))
        (should (equal branches '("main" "topic")))))))

(ert-deftest dotfiles--create-worktree-slash-name-test ()
  "Accept a name whose leading directory does not exist yet."
  (pcase-let ((`(,parent ,registered ,message ,branches)
               (dotfiles--project-test-create-worktree
                #'ignore '("feature/topic"))))
    (should-not message)
    (should (equal registered
                   (list (expand-file-name "feature/topic" parent))))
    (should (equal branches '("feature/topic" "main")))))

(ert-deftest dotfiles--create-worktree-nested-test ()
  "Refuse a path inside the current worktree, even through a symlink."
  (pcase-dolist (`(,setup ,name ,nested)
                 (list (list #'ignore "repo/topic" "repo/topic")
                       (list #'ignore "repo/new/topic" "repo/new/topic")
                       (list (lambda ()
                               (make-symbolic-link "repo/sub" "../link"))
                             "link/topic" "repo/sub/topic")))
    (pcase-let ((`(,parent ,registered ,message ,branches)
                 (dotfiles--project-test-create-worktree setup (list name))))
      (should (equal message
                     (format "Cannot create %s inside an existing worktree"
                             (expand-file-name nested parent))))
      (should-not registered)
      (should (equal branches '("main"))))))

(ert-deftest dotfiles--create-worktree-nested-in-main-test ()
  "Refuse a path from a linked worktree into the main one."
  (pcase-let ((`(,parent ,registered ,message ,branches)
               (dotfiles--project-test-create-worktree
                (lambda ()
                  (dotfiles--project-test-git
                   "worktree" "add" "-b" "other" "../linked")
                  (make-directory "../linked/sub")
                  (make-symbolic-link "../linked" "../links/repo" t))
                '("repo/topic"))))
    (should (equal message
                   (format "Cannot create %s inside an existing worktree"
                           (expand-file-name "repo/topic" parent))))
    (should-not registered)
    (should (equal branches '("main" "other")))))

(provide 'my-project-test)
;;; my-project-test.el ends here
