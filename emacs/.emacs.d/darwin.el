;;; darwin.el --- Darwin-specific Emacs init.  -*- lexical-binding: t; -*-

;;; Commentary:

;; This file contains Emacs initialization settings that are specific to
;; the Darwin operating system (macOS).

;;; Code:

(defconst my-frame-font
  "-*-SFMono Nerd Font-normal-normal-normal-*-12-*-*-*-p-0-iso10646-1"
  "My default frame font on Darwin.")

;; The byte compiler scopes the nested `defconst's below to their `let'.
(defvar dotfiles--homebrew-root)
(defvar dotfiles--homebrew-root-usable-p)

(without-remote-files
  (with-temp-buffer
    ;; Keep stdout only: stderr from the shell's startup files, which run
    ;; before any `2>/dev/null' here, and from brew would precede the prefix.
    (let* ((status (call-process-shell-command "brew --prefix" nil '(t nil)))
           (output (string-trim-right (buffer-string))))
      (defconst dotfiles--homebrew-root (file-name-as-directory output)
        "Homebrew prefix, valid only if `dotfiles--homebrew-root-usable-p'.")
      ;; `file-name-as-directory' turns empty or blank output into "./",
      ;; which `file-directory-p' accepts but `file-name-absolute-p' rejects.
      (defconst dotfiles--homebrew-root-usable-p
        (and (file-name-absolute-p dotfiles--homebrew-root)
             (file-directory-p dotfiles--homebrew-root))
        "Non-nil when the Homebrew prefix is an existing absolute directory.")
      (unless dotfiles--homebrew-root-usable-p
        (display-warning
         'dotfiles
         (format "Unusable Homebrew prefix %S from brew --prefix (exit %s)"
                 output status)
         :warning)))))

(require 'my-lib)

(dotfiles--ensure-optional-packages '(exec-path-from-shell grab-mac-link))

(require 'grab-mac-link)
(setq grab-mac-link-dwim-favourite-app 'safari)

;; The right option modifier is used by the keyboard layout third level instead.
(setq mac-right-option-modifier nil)
(setq mac-command-modifier 'super)
(setq mac-option-modifier 'meta)

;; s-t binding is very annoying: a popular combination in other apps which opens
;; a font panel popup in macOS Emacs, which I never use.
(global-unset-key (kbd "s-t"))

(require 'exec-path-from-shell)
(add-to-list 'exec-path-from-shell-variables "LANG")
(exec-path-from-shell-initialize)

;;; woman
(require 'woman)

(with-temp-buffer
  (let ((status (call-process "/usr/bin/manpath" nil '(t nil) nil "-q")))
    (if-let* (((equal status 0))
              (paths (split-string (string-remove-suffix "\n" (buffer-string))
                                   path-separator t)))
        ;; WoMan treats the double slash in gnubin//man as a fresh path root.
        (setq woman-manpath
              (seq-uniq (append (woman-manpath-add-locales
                                 (mapcar #'expand-file-name paths))
                                woman-manpath)))
      (display-warning
       'dotfiles (format "No manual path from manpath -q (exit %s)" status)))))

;; macOS manpath splits Xcode directory names containing spaces.
(defun dotfiles--get-xcode-man-paths ()
  "Return the list of existing Xcode-managed man directories."
  (let* ((lines (process-lines-ignore-status "xcode-select" "--show-manpaths"))
         (paths (seq-filter #'file-directory-p lines)))
    (unless paths
      (display-warning
       'dotfiles
       (format "No existing Xcode man directories in xcode-select output %S"
               lines)
       :warning))
    paths))

(dolist (path (dotfiles--get-xcode-man-paths))
  (add-to-list 'woman-manpath path))

;; Fix native compilation warnings: "Warning (comp): ld: warning: -undefined
;; dynamic_lookup may not work with chained fixups"
(add-to-list 'native-comp-driver-options "-Wl,-w")

;;; plantuml
(require 'ob-plantuml)
(when dotfiles--homebrew-root-usable-p
  (setq org-plantuml-jar-path
        (concat dotfiles--homebrew-root "opt/plantuml/libexec/plantuml.jar")))

(provide 'darwin)
;;; darwin.el ends here
