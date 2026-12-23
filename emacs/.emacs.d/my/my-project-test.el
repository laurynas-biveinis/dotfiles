;;; my-project-test.el --- Worktree removal tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Exercise the Projectile command without touching the user's projects.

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
           (projectile-known-projects (list root alias))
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

(provide 'my-project-test)
;;; my-project-test.el ends here
