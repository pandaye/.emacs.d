;;; init-aiagent.el --- AI agent TUI clients via emash-core -*- lexical-binding: t; -*-

;;; Commentary:
;; 统一 AI Agent TUI 客户端配置（基于拆仓后的 `emash-core' 共享框架）：
;;   - `emash-core'：共享 UI / Markdown / 折叠卡片 / 输入框 / 会话列表框架
;;   - `dsh-emash' ：DeepSeek Harness (`dsh web') 客户端
;;   - `agy-emash' ：Antigravity CLI (`agy acp --stdio') 客户端
;;   - `codebuddy-emash'：CodeBuddy CLI (`codebuddy --acp') 客户端
;;   - `codex-emash'：Codex CLI (`codex app-server') 客户端
;;
;; 按需添加/注释对应 `use-package' 即可增减 Agent 后端；更新用
;; `M-x package-vc-upgrade-all'。

;;; Code:

(defvar corfu-auto-prefix)
(defvar corfu-auto-delay)
(defvar corfu-auto-trigger)
(defvar corfu-quit-no-match)

(defun pandaye/aiagent-completion-setup ()
  "Enable Corfu `/@' completion in `emash-mode' buffers without `lsp-bridge'."
  (when (and (fboundp 'lsp-bridge-mode)
             (bound-and-true-p lsp-bridge-mode))
    (lsp-bridge-mode -1))
  (remove-hook 'completion-at-point-functions #'ispell-completion-at-point t)
  (setq-local corfu-auto-prefix 1
              corfu-auto-delay 0.05
              corfu-auto-trigger "/@"
              corfu-quit-no-match 'separator)
  (when (fboundp 'corfu-mode)
    (corfu-mode 1)))

(use-package emash-core
  :vc (:url "https://github.com/pandaye/emash-core.git" :branch "main" :rev "main")
  :commands (emash-core-reload emash-mode emash-session-list-mode
             emash-mcp-start emash-mcp-stop)
  ;; :config
  ;; 可选双向委派。填写实际目录和两端模型目录中的 ID 后启用。
  ;; (setq emash-agent-allowed-roots '("/absolute/project")
  ;;       emash-agent-profiles
  ;;       '(("codex-reviewer" :backend codex :access read-only
  ;;          :description "只读评审" :model "<codex-model>" :effort "high")
  ;;         ("dsh-worker" :backend dsh :access workspace-write
  ;;          :description "实现与修订" :provider "<provider>"
  ;;          :model "<dsh-model>" :effort "high")))
  :hook (emash-mode . pandaye/aiagent-completion-setup))

(use-package dsh-emash
  :vc (:url "https://github.com/pandaye/dsh-emash.git" :branch "main" :rev "main")
  :after emash-core
  :commands (dsh-emash
             dsh-emash-new-session
             dsh-emash-open-session
             dsh-emash-answer-permission
             dsh-emash-open-web
             dsh-emash-reload
             dsh-emash-disconnect)
  :custom
  ;; 新会话默认 agent preset：`terse' 是 dsh profile 里自定义的"极简回答风格"
  ;; preset；服务端没有该 preset 时可设回 nil 交给 host 默认值。
  (dsh-emash-default-agent-preset "terse"))

(use-package agy-emash
  :vc (:url "https://github.com/pandaye/agy-emash.git" :branch "main" :rev "main")
  :after emash-core
  :commands (agy-emash
             agy-emash-new-session
             agy-emash-open-session
             agy-emash-usage
             agy-emash-answer-permission
             agy-emash-reload
             agy-emash-disconnect))

(use-package codebuddy-emash
  :vc (:url "https://github.com/pandaye/codebuddy-emash.git" :branch "main" :rev "main")
  :after emash-core
  :commands (codebuddy-emash
             codebuddy-emash-new-session
             codebuddy-emash-open-session
             codebuddy-emash-answer-permission
             codebuddy-emash-reload
             codebuddy-emash-disconnect))

(use-package codex-emash
  :vc (:url "https://github.com/pandaye/codex-emash.git" :branch "main" :rev "main")
  :after emash-core
  :commands (codex-emash
             codex-emash-new-session
             codex-emash-open-session
             codex-emash-usage
             codex-emash-reload
             codex-emash-disconnect))

(provide 'init-aiagent)
;;; init-aiagent.el ends here
