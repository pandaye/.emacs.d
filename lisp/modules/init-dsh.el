;;; init-dsh.el --- DeepSeek Harness (dsh) client -*- lexical-binding: t; -*-

;;; Commentary:
;; dsh-emash 是 dsh（DeepSeek Harness）的 TUI-first Emacs 客户端。
;; 用 `:vc' 从 GitHub 安装，按需加载；更新用 `M-x package-vc-upgrade-all'。

;;; Code:

(defvar corfu-auto-prefix)
(defvar corfu-auto-delay)
(defvar corfu-auto-trigger)
(defvar corfu-quit-no-match)

(defun pandaye/dsh-completion-setup ()
  "Enable Corfu auto-completion in `dsh-emash-mode' without `lsp-bridge'."
  (when (and (fboundp 'lsp-bridge-mode)
             (bound-and-true-p lsp-bridge-mode))
    (lsp-bridge-mode -1))
  (setq-local corfu-auto-prefix 1
              corfu-auto-delay 0.05
              corfu-auto-trigger "/@"
              corfu-quit-no-match 'separator)
  (when (fboundp 'corfu-mode)
    (corfu-mode 1)))

(use-package dsh-emash
  :vc (:url "https://github.com/pandaye/dsh-emash.git" :branch "main" :rev "main")
  :ensure nil
  :commands (dsh-emash
             dsh-emash-new-session
             dsh-emash-open-session
             dsh-emash-answer-permission
             dsh-emash-open-web
             dsh-emash-reload
             dsh-emash-disconnect)
  :hook (dsh-emash-mode . pandaye/dsh-completion-setup)
  :custom
  ;; 新会话默认 agent preset：`terse' 是 dsh profile 里自定义的"极简回答风格"
  ;; preset；服务端没有该 preset 时可设回 nil 交给 host 默认值。
  (dsh-emash-default-agent-preset "terse"))

(provide 'init-dsh)
;;; init-dsh.el ends here
