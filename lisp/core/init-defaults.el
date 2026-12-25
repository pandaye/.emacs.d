;;; init-defaults.el --- Startup defaults -*- lexical-binding: t; -*-

;;; Commentary:
;; Owns package-independent defaults as they are migrated from legacy files.

;;; Code:

(defvar pandaye/defaults-gc-cons-threshold (* 64 1024 1024)
  "Normal `gc-cons-threshold' used outside minibuffer sessions.")

(defvar pandaye/defaults-minibuffer-gc-cons-threshold (* 256 1024 1024)
  "Elevated `gc-cons-threshold' while the minibuffer is active.")

(defun pandaye/defaults--minibuffer-gc-setup ()
  "Raise `gc-cons-threshold' to avoid GC stalls during minibuffer completion."
  (setq gc-cons-threshold
        (max gc-cons-threshold pandaye/defaults-minibuffer-gc-cons-threshold)))

(defun pandaye/defaults--minibuffer-gc-restore ()
  "Restore `gc-cons-threshold' when leaving the top-level minibuffer."
  (when (<= (minibuffer-depth) 1)
    (setq gc-cons-threshold pandaye/defaults-gc-cons-threshold)))

(setq gc-cons-threshold pandaye/defaults-gc-cons-threshold
      gc-cons-percentage 0.2)

(add-hook 'minibuffer-setup-hook #'pandaye/defaults--minibuffer-gc-setup)
(add-hook 'minibuffer-exit-hook #'pandaye/defaults--minibuffer-gc-restore)

(provide 'init-defaults)
;;; init-defaults.el ends here
