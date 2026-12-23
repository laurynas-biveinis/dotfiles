;;; my-project.el --- Project work support.  -*- lexical-binding: t; -*-

;;; Commentary:

;; Configure everything related to projects. The core package is `projectile',
;; which is also integrated with `lsp-mode' and with my dotfiles
;; "gitrmworktree" utility.
;;
;; jscpd:ignore-start
;; Like in the rest of my personal configuration, all features (packages and
;; external tools) are assumed to exist, because this is a part of my dotfiles
;; repo where the needed packages are committed too. Thus, no error handling,
;; and no need to ensure compatibility with different Emacs or package versions.
;; jscpd:ignore-end
;;
;; Custom keybindings:
;; s-p    - Projectile command map
;; s-p y  - Kill project buffers; if none remain, remove worktree and branch

;;; Code:

;;; `projectile'

(require 'projectile)

(setq projectile-use-git-grep t
      projectile-enable-cmake-presets t
      ;; Separate compile/test/run buffers so one doesn't clobber another
      projectile-per-command-compilation-buffer t
      projectile-mode-line-prefix " "  ;; Save mode line space
      ;; Browsing project files without caching is prohibitively slow on large
      ;; projects such as MySQL.
      projectile-enable-caching 'persistent
      projectile-switch-project-action 'projectile-vc
      projectile-completion-system 'default
      projectile-auto-cleanup-known-projects t)

;; Exclude some more modes from projectile
(add-to-list 'projectile-globally-ignored-modes "lisp-interaction-mode")
(add-to-list 'projectile-globally-ignored-modes "org-agenda-mode")
(add-to-list 'projectile-globally-ignored-modes "org-mode")
(add-to-list 'projectile-globally-ignored-modes "package-menu-mode")

;; For the global binding of Projectile command map, steal s-p from
;; `ns-print-buffer'. I never print buffers.
(define-key projectile-mode-map (kbd "s-p") 'projectile-command-map)

(defun dotfiles--projectile-mode-line ()
  "Report `projectile' project name and, if needed, type in the modeline.
The type is not displayed if it is generic or rust-cargo. This function is meant
to be set as the value of `projectile-mode-line-function' to replace the default
behavior."
  (declare (ftype (function () string))
           (important-return-value t))
  (let ((project-name (projectile-project-name)))
    (if (string= project-name "-")
        ""
      (let ((project-type (projectile-project-type)))
        (concat projectile-mode-line-prefix "["
                project-name
                (unless (memq project-type '(generic rust-cargo))
                  (concat ":" (symbol-name project-type)))
                "]")))))
(setq projectile-mode-line-function #'dotfiles--projectile-mode-line)

(projectile-mode +1)

(defun dotfiles--projectile-set-build-dir-and-command ()
  "Discover the build dir and command for a `projectile' project if not set.

The current implementation tries to discover the build directory looking for a
symlink to a compilation database ('compile_commands.json') in the project root.
If found, it assumes the symlink points to the actual build directory. If,
additionally, 'CMakePresets.json' is absent, indicating that CMake presets are
not used for this project, this function configures the build and test commands
for the project to use Ninja and CTest, respectively. For the the latter, the
'MAKE_J' environment variable is used for setting the CTest parallelism level,
defaulting to 1 if not set.

This function is meant to be used as before-advice for
`projectile-compilation-dir', handling the case if the CDB symlink exists,
leaving other cases for that function."
  (let* ((project-root (projectile-project-root))
         (cmake-presets-path (expand-file-name "CMakePresets.json" project-root))
         (cdb-path (expand-file-name "compile_commands.json" project-root)))
    (when (and (file-symlink-p cdb-path)
               (not (file-exists-p cmake-presets-path)))
      (let ((resolved-cdb-path (file-truename cdb-path)))
        (when (file-exists-p resolved-cdb-path)
          (let ((resolved-cdb-dir (file-name-directory resolved-cdb-path))
                (make_j (or (getenv "MAKE_J") "1")))
            (setq-local projectile-project-compilation-dir
                        (file-relative-name resolved-cdb-dir project-root))
            (setq-local projectile-project-compilation-cmd "ninja")
            (setq-local projectile-project-test-cmd
                        (format "ctest -j%s" make_j))))))))

(advice-add 'projectile-compilation-dir :before
            #'dotfiles--projectile-set-build-dir-and-command)

;; Workaround the lack of a dynamic mode line on remote projects: upstream's
;; `projectile-find-file-hook-function' deliberately skips the mode-line update
;; for remote buffers (probing project-type markers is slow on a cold TRAMP
;; cache), but per https://github.com/bbatsov/projectile/pull/1096 there is no
;; reason not to enable it.
(defun dotfiles--projectile-find-file-hook-function ()
  "Update the Projectile mode line for remote files.
Upstream's `find-file-hook' handler skips the mode-line update for remote
buffers."
  (when (and (file-remote-p default-directory)
             projectile-dynamic-mode-line)
    (projectile-update-mode-line)))
(advice-add #'projectile-find-file-hook-function :after
            #'dotfiles--projectile-find-file-hook-function)

;; Integrate `projectile' and `lsp-mode' with my gitrmworktree
(require 'lsp-mode)

(defun dotfiles--worktree-root ()
  "Return the current project root or prompt for a local worktree."
  (let ((root (or (projectile-project-root)
                  (projectile-completing-read
                   "Remove worktree: " (projectile-known-projects)
                   :category 'projectile-project))))
    (when (string-empty-p root)
      (user-error "No worktree selected"))
    (when (or (file-remote-p root)
              (and (not (file-name-absolute-p root))
                   (file-remote-p default-directory))
              (file-remote-p (expand-file-name root)))
      (user-error "Removing a remote worktree is not supported: %s" root))
    root))

(defun dotfiles--gitrmworktree (root parent force &optional check)
  "Run gitrmworktree on ROOT from PARENT with optional FORCE and CHECK."
  ;; Bind only for the command.  The caller may be killed between runs,
  ;; and the shell output buffer inherits this directory.
  (let* ((default-directory parent)
         (command (concat "gitrmworktree " (when check "--check ")
                          (when force "--force --require-root ")
                          (shell-quote-argument root)))
         (status (shell-command command)))
    (unless (equal status 0)
      (user-error "%s'%s' failed (%s), see %s"
                  (if (or check (file-directory-p root))
                      ""
                    "Worktree removed, but ")
                  command status shell-command-buffer-name))))

(defun dotfiles--relocate-worktree-buffers (root parent)
  "Move buffers whose directory was deleted with ROOT to PARENT."
  ;; A path can follow one link into the worktree and another out.
  ;; Resolve it after removal, when the second link is gone and the
  ;; first still points into ROOT.
  (dolist (buffer (buffer-list))
    (when-let* ((dir (buffer-local-value 'default-directory buffer))
                ((not (file-remote-p dir)))
                ((not (file-directory-p dir)))
                ((string-prefix-p root (projectile--directory-key dir))))
      (with-current-buffer buffer
        (setq default-directory parent)))))

(defun dotfiles--forget-worktree (paths)
  "Clear registrations and caches for the worktree's directory PATHS."
  ;; Both registries compare paths without resolving symlinks.  Projectile
  ;; can also cache files under an abbreviated root picked at a prompt.
  (let ((known (mapcar #'projectile--known-project-root paths)))
    (mapc #'projectile-remove-known-project known)
    (mapc #'lsp-workspace-folders-remove paths)
    ;; TODO(laurynas): Map the worktree to its Treemacs workspace and remove it.
    (mapc #'projectile--invalidate-project-cache
          (seq-uniq (append paths known)))))

(defun kill-buffers-rm-worktree (force)
  "Kill project buffers and, if none remain, remove the local Git worktree.
Outside a project, prompt for the worktree.  Check that it can be removed
before asking for confirmation.  This can pull and fetch.  gitrmworktree
also deletes the worktree's branch locally and, when configured, on its
external remote.  By default,
it requires a clean linked worktree with local and selected remote branches
merged into master.  It honors locks and protects private commits and
stashes in populated submodules and in repositories retained after
deinitialization or removal, including those inside embedded submodules.
Each submodule commit must be reachable from a branch or tag currently
advertised by an external remote.  This includes commits kept only by a
reflog, such as detached commits left behind by git submodule update.
If an upstream branch has advanced, fetch all remotes in the submodule
and retry.
Per-worktree refs (refs/worktree/, refs/bisect/, refs/rewritten/) also
block removal.
The prefix argument FORCE passes --force, skipping the safety checks and
pull/fetch.  The selection must still be a linked worktree root.  This can
discard local and remote work.
Forced detached removal skips branch deletion.  Git operation failures
are still reported; forced local cleanup continues if remote deletion fails.
Forced remote deletion runs first, so a later local failure may leave the
remote branch already deleted."
  (interactive "P")
  (let* ((selected (dotfiles--worktree-root))
         ;; A symlink and even its parent can disappear with the worktree.
         (root (projectile--directory-key selected))
         ;; Expansion collapses link/.. before following the symlink.
         ;; Only forget the expanded spelling if it names this worktree.
         (expanded (file-name-as-directory (expand-file-name selected)))
         (paths (if (and (not (equal expanded root))
                         (file-equal-p expanded root))
                    (list expanded root)
                  (list root)))
         (parent (file-name-directory (directory-file-name root)))
         ;; Org buffers are hidden from Projectile above, but they visit files
         ;; that gitrmworktree deletes.
         (projectile-globally-ignored-modes
          (remove "org-mode" projectile-globally-ignored-modes)))
    (dotfiles--gitrmworktree root parent force t)
    (let ((buffers (projectile-project-buffers root)))
      (unless (yes-or-no-p
               (format "Kill %d buffers, remove worktree %s and its branch%s? "
                       (length buffers) root
                       (if force ", bypassing safety checks" "")))
        (user-error "Cancelled removal of %s" root))
      (dolist (buffer buffers)
        ;; Killing a base buffer kills its indirect buffers.
        (unless (buffer-base-buffer buffer)
          (kill-buffer buffer))))
    (when-let* ((remaining (projectile-project-buffers root)))
      (user-error "Not removing %s, buffers still open: %s" root
                  (mapconcat #'buffer-name remaining ", ")))
    (unwind-protect
        (dotfiles--gitrmworktree root parent force)
      ;; Branch deletion or the final fetch can fail after removal.
      (unless (file-directory-p root)
        (dotfiles--relocate-worktree-buffers root parent)
        (dotfiles--forget-worktree paths)))))

(define-key projectile-command-map "y" #'kill-buffers-rm-worktree)

;;; Sibling worktree creation, bound in `magit-worktree'

(require 'magit)
(require 'org-autotask)

(defun dotfiles--read-non-existing-branch-name (prompt)
  "Read an unused local branch name with PROMPT."
  (let ((branch (magit-read-string-ns (concat prompt " named"))))
    (while (magit-ref-exists-p (concat "refs/heads/" branch))
      (setq branch (magit-read-string-ns
                    (format "Branch `%s' already exists. Pick another name"
                            branch))))
    branch))

(defun dotfiles--magit-worktree-branch ()
  "Create a branch in a sibling worktree and register it with Projectile."
  (let* ((root (or (magit-toplevel) (user-error "Not in a Git repository")))
         (name (dotfiles--read-non-existing-branch-name
                "Create branch and worktree"))
         (parent (expand-file-name "../" (file-truename root)))
         (path (concat parent name))
         git-file)
    ;; Git accepts an empty directory, and `file-exists-p' misses a dangling
    ;; symlink.
    (when (file-attributes path)
      (user-error "Worktree directory %s already exists" path))
    (setq path (file-truename path)
          git-file (expand-file-name ".git" path))
    ;; A name with a slash can lead into this or another worktree.
    (unless (equal (magit-toplevel (file-name-directory path))
                   (magit-toplevel parent))
      (user-error "Cannot create %s inside an existing worktree" path))
    (unwind-protect
        (magit-worktree-branch path name (magit-get-current-branch))
      ;; `C-g' can also arrive after Git has finished the worktree.
      (if (file-exists-p git-file)
          (projectile-add-known-project path)
        ;; Git creates the branch first and keeps it on failure or `C-g'.
        (when (magit-ref-exists-p (concat "refs/heads/" name))
          (magit-run-git "branch" "-d" name))))
    ;; Git also fails if a hook does after the worktree has been created.
    (unless (file-exists-p git-file)
      (user-error "Could not create worktree %s. See the Magit process buffer"
                  path))))

(defun my-magit-worktree-branch ()
  "Create a local branch in a sibling worktree and register it with Projectile.
The worktree path must be unused."
  (interactive)
  (org-autotask-require-org-clock)
  (dotfiles--magit-worktree-branch)
  ;; TODO(laurynas): make `projectile' initialize its file cache. My previous
  ;; attempt by (projectile-project-files path) initialized the cache, but the
  ;; next access would initialize it again.
  ;; TODO(laurynas): install https://github.com/magit/orgit, add a property
  ;; with link to the magit-status buffer of this project to the currently
  ;; clocked-in task. Set up that clocking-in with this property existing goes
  ;; to that link, similar to existing =URL= handling.
  )

(require 'wgrep)
(setq wgrep-auto-save-buffer t)

(provide 'my-project)
;;; my-project.el ends here
