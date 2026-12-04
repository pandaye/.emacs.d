;;; init-agy.el --- Antigravity CLI (agy) ACP client -*- lexical-binding: t; -*-

;;; Commentary:
;; agy-emash 是 Antigravity CLI (`agy') 的 TUI-first Emacs 客户端（通过
;; `agy acp --stdio' 通信）。用 `:vc' 从 GitHub 安装，按需加载；更新用
;; `M-x package-vc-upgrade-all'。

;;; Code:

(defvar corfu-auto-prefix)
(defvar corfu-auto-delay)
(defvar corfu-auto-trigger)
(defvar corfu-quit-no-match)

(defun pandaye/agy-completion-setup ()
  "Enable Corfu auto-completion in `agy-emash-mode' without `lsp-bridge'."
  (when (and (fboundp 'lsp-bridge-mode)
             (bound-and-true-p lsp-bridge-mode))
    (lsp-bridge-mode -1))
  (setq-local corfu-auto-prefix 1
              corfu-auto-delay 0.05
              corfu-auto-trigger "/@"
              corfu-quit-no-match 'separator)
  (when (fboundp 'corfu-mode)
    (corfu-mode 1)))

(use-package agy-emash
  :vc (:url "https://github.com/pandaye/agy-emash.git" :branch "main" :rev "main")
  :ensure nil
  :commands (agy-emash
             agy-emash-new-session
             agy-emash-open-session
             agy-emash-usage
             agy-emash-answer-permission
             agy-emash-reload
             agy-emash-disconnect)
  :hook (agy-emash-mode . pandaye/agy-completion-setup))

(provide 'init-agy)
;;; init-agy.el ends here
