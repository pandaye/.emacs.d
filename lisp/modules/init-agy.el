;;; init-agy.el --- Antigravity CLI (agy) ACP client -*- lexical-binding: t; -*-

;;; Commentary:
;; agy-emash 是 Antigravity CLI (`agy') 的 TUI-first Emacs 客户端（通过
;; `agy acp --stdio' 通信）。用 `:vc' 从 GitHub 安装，按需加载；更新用
;; `M-x package-vc-upgrade-all'。

;;; Code:

(use-package agy-emash
  :vc (:url "https://github.com/pandaye/agy-emash.git" :branch "main" :rev "main")
  :ensure nil
  :commands (agy-emash
             agy-emash-new-session
             agy-emash-open-session
             agy-emash-usage
             agy-emash-answer-permission
             agy-emash-reload
             agy-emash-disconnect))

(provide 'init-agy)
;;; init-agy.el ends here
