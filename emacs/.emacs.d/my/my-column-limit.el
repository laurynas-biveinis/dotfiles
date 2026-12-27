;;; my-column-limit.el --- fill column and co.  -*- lexical-binding: t; -*-

;;; Commentary:

;; The fill column indicator and long-line highlighting follow each buffer's
;; `fill-column'.  Highlighting starts at the first character beyond it.
;;
;; This is a part of my personal configuration. No need to ensure compatibility
;; with different Emacs or package versions.

;;; Code:
(require 'whitespace)
(require 'display-fill-column-indicator)

(setq-default fill-column 80)

;;; `whitespace-mode', whose main configuration is elsewhere. Here we only add
;;; too-long line stuff.
(setq whitespace-line-column nil)
(add-to-list 'whitespace-style 'face)
(add-to-list 'whitespace-style 'lines-tail)

(global-display-fill-column-indicator-mode 1)

;; 28.1 introduces `global-display-fill-column-indicator-modes' but being purely
;; mode-based it cannot replace buffer name checking.
(defun dotfiles--maybe-disable-fci ()
  "Selectively disable `display-fill-column-indicator' in some buffers."
  (let ((buf-name (buffer-name)))
    (when (or buffer-read-only (derived-mode-p 'org-agenda-mode)
              (equal " *Agenda Commands*" buf-name)
              (equal " *Org Select*" buf-name))
      (setq-local display-fill-column-indicator nil))))

(add-hook 'display-fill-column-indicator-mode-hook
          #'dotfiles--maybe-disable-fci)

(add-hook 'prog-mode-hook #'turn-on-auto-fill)
(add-hook 'text-mode-hook #'turn-on-auto-fill)

(provide 'my-column-limit)
;;; my-column-limit.el ends here
