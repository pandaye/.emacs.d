;; -*- lexical-binding: t; -*-
;;; init-lsp.el --- LSP Bridge configuration

;;; Commentary:
;; LSP Bridge 在配置启动阶段加载，并为编程模式提供全局 LSP 支持。
;;
;; lsp-bridge 没有 autoload cookies，但 `:vc' 仍可负责安装与升级
;; （package-vc 生成的 autoloads 为空，`:demand t' 会在安装后直接 require）。

;;; Code:

(defun pandaye/development-lsp-bridge-not-common-lisp-buffer ()
  "Return nil in Common Lisp buffers handled by Corfu."
  (not (memq major-mode '(lisp-mode slime-repl-mode))))

(defun pandaye/development-lsp-bridge-not-agy-buffer ()
  "Return nil in `emash-mode' (`agy-emash-mode' / `dsh-emash-mode') buffers."
  (not (derived-mode-p 'emash-mode 'agy-emash-mode 'dsh-emash-mode)))

(defvar-local pandaye/development-acm-candidate-selected nil)

(defun pandaye/development-acm-mark-candidate-selected (&rest _)
  "Remember that the user explicitly selected an ACM candidate."
  (setq-local pandaye/development-acm-candidate-selected t))

(defun pandaye/development-acm-reset-candidate-selection (&rest _)
  "Reset explicit ACM selection state."
  (setq-local pandaye/development-acm-candidate-selected nil))

(defun pandaye/development-acm-unselect-candidate-after-update (&rest _)
  "Keep ACM prompt unselected until the user explicitly selects a candidate."
  (when (and (not pandaye/development-acm-candidate-selected)
             (boundp 'acm-menu-index)
             (>= acm-menu-index 0))
    (setq-local acm-menu-index -1)
    (when (overlayp acm-preview-overlay)
      (delete-overlay acm-preview-overlay)
      (setq acm-preview-overlay nil))
    (when (and (boundp 'acm-menu-candidates)
               acm-menu-candidates
               (fboundp 'acm-menu-render))
      (acm-menu-render (cons acm-menu-max-length-cache acm-menu-number-cache)))))

(defun pandaye/development-acm-return-or-newline ()
  "Complete selected ACM candidate, or insert newline if none is selected."
  (interactive)
  (if (and (boundp 'acm-menu-index)
           (>= acm-menu-index 0))
      (acm-complete)
    (acm-hide)
    (if (minibufferp)
        (exit-minibuffer)
      (newline))))

(defun pandaye/development-acm-tab-complete-first ()
  "Complete selected ACM candidate, selecting the first candidate if needed."
  (interactive)
  (pandaye/development-acm-mark-candidate-selected)
  (when (and (boundp 'acm-menu-index)
             (< acm-menu-index 0))
    (setq-local acm-menu-index 0))
  (acm-complete))

(use-package lsp-bridge
  ;; 同 meow：`:rev' 不写时 use-package 会优先装最后一个 release，
  ;; 这里明确跟 master，和 `package-vc-upgrade-all' 的 vc-pull 对齐。
  :vc (:url "https://github.com/manateelazycat/lsp-bridge"
            :branch "master" :rev "master")
  :ensure nil
  :demand t
  :custom
  (acm-enable-copilot t)
  (tty-child-frames t)
  (acm-enable-icon nil)
  (c-basic-offset 4)
  (lsp-bridge-user-langserver-dir (expand-file-name "lsp-bridge-langserver" user-emacs-directory))
  :config
  ;; 语言服务器（例如 cargo 安装的）常位于 PATH 之外；lsp-bridge 启动服务器
  ;; 前会把 `exec-path' 合并进子进程的 PATH，所以这里补一条即可。
  (add-to-list 'exec-path (expand-file-name "~/.cargo/bin"))

  ;; lsp-bridge 的 Python 依赖装在 ~/.emacs.d/.venv，与 elpa 包目录解耦，
  ;; 升级 lsp-bridge 不会把它删掉。依赖需要更新时，在包目录执行：
  ;;   UV_PROJECT_ENVIRONMENT=~/.emacs.d/.venv uv sync
  (setq lsp-bridge-python-command
        (expand-file-name ".venv/bin/python" user-emacs-directory))

  (setq lsp-bridge-get-project-path-by-filepath
        (lambda (filename)
          "对 Go 文件优先查找 go.mod，其他文件使用默认行为"
          (if (string-match-p "\\.go\\'" filename)
              (or (when-let* ((go-mod-dir (locate-dominating-file filename "go.mod")))
                    (expand-file-name go-mod-dir))
                (when-let* ((git-dir (locate-dominating-file filename ".git")))
                  (expand-file-name git-dir)))
            (let* ((result (dir-locals-find-file filename))
                   (dir (if (consp result) (car result) result))
                   ;; Emacs 31 起 `dir-locals-find-file' 在没有 .dir-locals.el
                   ;; 时返回 nil，此时用项目标记文件兜底，避免退化到 git 根目录。
                   (marker (or (locate-dominating-file filename ".lsp-bridge.json")
                               (locate-dominating-file filename ".projectile"))))
              ;; `locate-dominating-file' 返回缩写路径（~/...），必须展开。
              (cond (dir (directory-file-name (expand-file-name dir)))
                    (marker (directory-file-name (expand-file-name marker))))))))

  (setq lsp-bridge-get-single-lang-server-by-project
        (lambda (project-path filepath)
          ;; 存在项目根目录下的 .lsp-bridge.json 则使用该配置文件
          (let ((custom-config (expand-file-name ".lsp-bridge.json" project-path)))
            (when (file-exists-p custom-config)
              custom-config))))

  (add-to-list 'lsp-bridge-enable-predicates
               #'pandaye/development-lsp-bridge-not-common-lisp-buffer)
  (add-to-list 'lsp-bridge-enable-predicates
               #'pandaye/development-lsp-bridge-not-agy-buffer)

  (with-eval-after-load 'acm
    (add-to-list 'acm-continue-commands #'pandaye/development-acm-return-or-newline)
    (add-to-list 'acm-continue-commands #'pandaye/development-acm-tab-complete-first)
    (define-key acm-mode-map (kbd "RET") #'pandaye/development-acm-return-or-newline)
    (define-key acm-mode-map (kbd "<return>") #'pandaye/development-acm-return-or-newline)
    (define-key acm-mode-map "\C-m" #'pandaye/development-acm-return-or-newline)
    (define-key acm-mode-map "\n" #'pandaye/development-acm-return-or-newline)
    (define-key acm-mode-map (kbd "TAB") #'pandaye/development-acm-tab-complete-first)
    (define-key acm-mode-map "\t" #'pandaye/development-acm-tab-complete-first)
    (advice-add 'acm-update :after #'pandaye/development-acm-unselect-candidate-after-update)
    (advice-add 'acm-hide :after #'pandaye/development-acm-reset-candidate-selection)
    (dolist (command '(acm-select-first acm-select-last acm-select-next acm-select-prev
                       acm-select-next-page acm-select-prev-page))
      (advice-add command :before #'pandaye/development-acm-mark-candidate-selected)))

  ;; 修复补全弹窗错位：上游 acm-frame-get-popup-position 混用
  ;; window-pixel-edges（含行号列）与 posn-at-point（文本区域相对），
  ;; 导致开启 display-line-numbers-mode 时弹窗向右偏移行号列宽度。
  ;; 改用 window-body-pixel-edges 统一坐标系。
  (define-advice acm-frame-get-popup-position
      (:override (frame-popup-point &optional line-bias)
                 fix-line-number-offset)
    "Use body-pixel-edges to align popup with text area coordinates."
    (let* ((edges (window-body-pixel-edges))
           (window-left
            (+ (nth 0 edges)
               ;; Icon fine-tuning: shift left when icons disabled.
               (if (bound-and-true-p acm-enable-icon)
                   0
                 (* (frame-char-width)
                    (1- (or (bound-and-true-p acm-icon-width) 0))))
               ;; Quick-access index fine-tuning.
               (if (bound-and-true-p acm-enable-quick-access)
                   (- (* (frame-char-width) 3))
                 0)))
           (window-top (nth 1 edges))
           (pos (posn-x-y (posn-at-point frame-popup-point)))
           (x (car pos))
           (y (+ (cdr pos) (* (or line-bias 0) (line-pixel-height))))
           (offset-y
            (+ (window-tab-line-height)
               (window-header-line-height))))
      (cons (+ x window-left)
            (+ y window-top offset-y))))

  (global-lsp-bridge-mode))

(provide 'init-lsp)
;;; init-lsp.el ends here
