;; -*- lexical-binding: t; -*-
;; 编程相关的所有配置

;; 将文件模式和文件后缀关联起来
(setq auto-mode-alist
      (append '(("\\.py\\'" . python-mode)
                ("\\.css\\'" . css-mode)
                ("\\.c\\'" . c-mode)
                ("\\.h\\'" . c-mode)
                ("\\.cpp\\'" . c++-mode)
                ("\\.el\\'" . emacs-lisp-mode))
              auto-mode-alist))



;; treesit 安装源
;; M-x treesit-install-language-grammar 安装
(setq treesit-language-source-alist
   '((bash "https://github.com/tree-sitter/tree-sitter-bash")
     (cmake "https://github.com/uyha/tree-sitter-cmake")
     (css "https://github.com/tree-sitter/tree-sitter-css")
     (elisp "https://github.com/Wilfred/tree-sitter-elisp")
     (go "https://github.com/tree-sitter/tree-sitter-go")
     (html "https://github.com/tree-sitter/tree-sitter-html")
     (javascript "https://github.com/tree-sitter/tree-sitter-javascript" "master" "src")
     (json "https://github.com/tree-sitter/tree-sitter-json")
     (make "https://github.com/alemuller/tree-sitter-make")
     (markdown "https://github.com/tree-sitter-grammars/tree-sitter-markdown")
     (python "https://github.com/tree-sitter/tree-sitter-python")
     (toml "https://github.com/tree-sitter/tree-sitter-toml")
     (yaml "https://github.com/ikatyang/tree-sitter-yaml")))

;; 映射到treesit
(setq major-mode-remap-alist
      '(;; C / C++ 映射
        (c-mode . c-ts-mode)
        (c++-mode . c++-ts-mode)
        (c-or-c++-mode . c-or-c++-ts-mode)

        ;; Python 映射
        (python-mode . python-ts-mode)

        ;; 其他常见编程语言映射（按需使用）
        (js-mode . js-ts-mode)
        (typescript-mode . typescript-ts-mode)
        (json-mode . json-ts-mode)
        (css-mode . css-ts-mode)
        (bash-mode . bash-ts-mode)
        (yaml-mode . yaml-ts-mode)
        (cmake-mode . cmake-ts-mode)))


;;自动补全括号
;;输入左边的括号，就会自动补全右边的部分.包括(), "", [] , {} , 等等。
(defun my-mode-auto-pair-setup ()
  (interactive)
  (make-local-variable 'skeleton-pair-alist)
  (message "my-mode-auto-pair run")  
  (setq skeleton-pair-alist '(
                              '((?\( _ ?\))
				                (?\[ _ ?\])
				                (?{ _ ?})
				                (?< _ ?>)
				                (?' _ ?')
                                (?\" _ ?\"))))
  (setq skeleton-pair t)
  (local-set-key (kbd "(") 'skeleton-pair-insert-maybe)
  (local-set-key (kbd "{") 'skeleton-pair-insert-maybe)
  (local-set-key (kbd "'") 'skeleton-pair-insert-maybe)
  (local-set-key (kbd "[") 'skeleton-pair-insert-maybe)
  (local-set-key (kbd "\"") 'skeleton-pair-insert-maybe)
  (local-set-key (kbd "<") 'skeleton-pair-insert-maybe)
  )
(add-hook 'c-ts-mode-hook 'my-mode-auto-pair-setup)
(add-hook 'c++-ts-mode-hook 'my-mode-auto-pair-setup)
(add-hook 'python-ts-mode-hook 'my-mode-auto-pair-setup)
(add-hook 'emacs-lisp-mode-hook 'my-mode-auto-pair-setup)

;;设置各种语言的编码风格

(defun my-code-style-setup ()
  (message "my-code-style run")
  (display-line-numbers-mode)
  (line-number-mode)
  (column-number-mode)
  (whitespace-mode -1)
  (setq c-ts-mode-indent-style 'k&r)
  (setq c-ts-mode-indent-offset 4)
  (setq tab-width 4)
  (indent-tabs-mode -1)
  (turn-off-auto-fill)
  (xclip-mode 1)
  (setq backward-delete-char-untabify-method nil))
(add-hook 'c-ts-mode-hook 'my-code-style-setup)
(add-hook 'c++-ts-mode-hook 'my-code-style-setup)

(defun my-elisp-code-style-setup ()
  (message "my-elist-code-style run")
  (display-line-numbers-mode)
  (line-number-mode)
  (column-number-mode)
  (whitespace-mode -1)
  (setq c-basic-offset 4)
  (setq tab-width 4)
  (indent-tabs-mode -1)
  (turn-off-auto-fill)
  (xclip-mode 1)
  (setq backward-delete-char-untabify-method nil))
(add-hook 'emacs-lisp-mode-hook 'my-elisp-code-style-setup)


(defun my-python-code-style-setup ()
  (message "my-python-code-style run")
  (progn
    (display-line-numbers-mode)
    (line-number-mode)
    (column-number-mode)
    (whitespace-mode -1)
    (setq tab-width 4)
    (indent-tabs-mode -1)
    (turn-off-auto-fill)
    (xclip-mode 1)
    (setq backward-delete-char-untabify-method nil)))
(add-hook 'python-ts-mode-hook 'my-python-code-style-setup)


;; 代码补全
(require 'eglot)
(setq eglot-server-programs
      '(
        ((c-ts-mode c++-ts-mode) .
         ("clangd"
          "--background-index"      ; 后台建立索引
          "--clang-tidy"            ; 启用 clang-tidy 代码检查
          "--header-insertion=never"; 禁用自动插入头文件（防止乱加东西）
          "-j=4"))                  ; 使用4个线程
        ((python-mode python-ts-mode) .
         ("pylsp"))
        ))

(setq company-backends '(company-capf company-files))

(defun my-company-mode-hook ()
  (message "my-company-mode-hook")
  (define-key company-active-map (kbd "TAB") #'company-complete-selection))

(add-hook 'company-mode-hook #'my-company-mode-hook)

(defun my-eglot-shutdown-if-no-buffers (buffer)
  "当没有 buffer 与当前 Eglot 管理的进程关联时，自动关闭该 LSP 进程。"
  ;; 确保 Eglot 已经完全加载，避免函数定义未找到
  (require 'eglot nil t)
  (when-let* ((server (with-current-buffer buffer (eglot-current-server))))
    ;; 延迟执行，确保当前 buffer 已经彻底从列表中移除
    (run-with-timer
     0.5 nil
     (lambda (srv)
       ;; 检查当前存活的 buffer 中是否还有属于该 server 管理的
       (let ((still-managed nil))
         (dolist (b (buffer-list))
           (when (buffer-live-p b)
             (with-current-buffer b
               (when (and (eglot-managed-p)
                          (eq (eglot-current-server) srv))
                 (setq still-managed t)))))
         ;; 如果没有任何一个 buffer 在使用这个进程，则关闭它
         (unless still-managed
           (eglot-shutdown srv))))
     server)))


(defun my-complete-c-setup ()
  (company-mode)
  (eglot-ensure)
  (add-hook 'kill-buffer-hook
          (lambda () (my-eglot-shutdown-if-no-buffers (current-buffer))) 1 t))

(defun my-complete-python-setup ()
  (company-mode)
  (eglot-ensure)
  (add-hook 'kill-buffer-hook
          (lambda () (my-eglot-shutdown-if-no-buffers (current-buffer))) 1 t))

(defun my-complete-elisp-setup ()
  (company-mode))

(add-hook 'c-ts-mode-hook 'my-complete-c-setup)
(add-hook 'c++-ts-mode-hook 'my-complete-c-setup)
(add-hook 'python-ts-mode-hook 'my-complete-python-setup)
(add-hook 'emacs-lisp-mode-hook 'my-complete-elisp-setup)

;;;;;;;;;;;;;;;;;;;;;;;;其他一些杂项功能;;;;;;;;;;;;;;;;;;;;;
;; 一键格式化
(defun indent-whole ()
  (interactive)
  (indent-region (point-min) (point-max))
  (message "format successfully"))
;; 绑定到F4键
(global-set-key (kbd "<f5>") 'indent-whole)

;; run-python C-d可以退出，并且进程推出后自动关闭buffer
(defun kill-inferior-python ()
  (interactive)
  (let ((kill-buffer-query-functions nil))
    (kill-buffer)))

(defun inferior-python-quit-function (process event)
  (message "%s quit" process)
  (let ((buffer (process-buffer process)) )
    (when buffer
      (kill-buffer buffer))))

;; run-python
(defun my-inferior-python-mode-fun ()
  (local-set-key (kbd "C-d") 'kill-inferior-python)
  (local-set-key (kbd "<up>") 'comint-previous-input)
  (local-set-key (kbd "<down>") 'comint-next-input)
  (let ((process (get-buffer-process (current-buffer))))
    (when process
      (set-process-sentinel process 'inferior-python-quit-function))))

(add-hook 'inferior-python-mode-hook 'my-inferior-python-mode-fun)

;; 在窗口底部弹一个小窗，运行交互式程序
;; 反复按可以打开－关闭－打开
(defun toggle-mini-shell (cmd buffer-name)
  (let ((real-buffer-name (format "*%s*" buffer-name)))
    (save-current-buffer
      (unless (get-buffer real-buffer-name)
        (term-run-command cmd buffer-name))
      (if (get-buffer-window real-buffer-name)
          (delete-window (get-buffer-window real-buffer-name))
        (progn
          (display-buffer-in-side-window (get-buffer real-buffer-name) '((side . bottom)))
          (select-window (get-buffer-window real-buffer-name) 'visible))))))

;; python在toggle-mini-shell由于TERMINFO的问题，不能自动补全，我们特殊处理
(require 'python)
(defun toggle-mini-shell-python (cmd buffer-name)
  (let ((real-buffer-name (format "*%s*" buffer-name)))
    (save-current-buffer
      (unless (get-buffer real-buffer-name)
        (python-shell-make-comint cmd buffer-name))
      (if (get-buffer-window real-buffer-name)
          (delete-window (get-buffer-window real-buffer-name))
        (progn
          (display-buffer-in-side-window (get-buffer real-buffer-name) '((side . bottom)))
          (select-window (get-buffer-window real-buffer-name) 'visible))))))


;; Python 小窗
;; 可以替代计算器
(defun toggle-python-mini-shell ()
  (interactive)
  (toggle-mini-shell-python "python" "python-mini-shell"))
(global-set-key  (kbd "<f1>") 'toggle-python-mini-shell)

;; CLisp 小窗 
(defun toggle-clisp-mini-shell ()
  (interactive)
  (toggle-mini-shell "clisp" "clisp-mini-shell"))
(global-set-key  (kbd "<f4>") 'toggle-clisp-mini-shell)


;; Bash小窗
;; 可以写程序，然后快速切换到shell，编译，再切换回代码
(defun toggle-bash-mini-shell ()
  (interactive)
  (toggle-mini-shell "bash -i" "bash-mini-shell"))
(global-set-key  (kbd "<f3>") 'toggle-bash-mini-shell)

(require 'ielm)
;; elisp 小窗
(defun toggle-elisp-mini-shell ()
  (interactive)
  (let ((buffer-name "*elisp-mini-shell*"))
    (save-current-buffer
      (unless (get-buffer buffer-name)
        (set-buffer (get-buffer-create buffer-name))
        (inferior-emacs-lisp-mode))
      (if (get-buffer-window buffer-name)
          (delete-window (get-buffer-window buffer-name))
        (progn
          (display-buffer-in-side-window (get-buffer buffer-name) '((side . bottom)))
          (select-window (get-buffer-window buffer-name) 'visible))))))

(defun inferior-emacs-lisp-quit-function (process event)
  (message "%s quit" process)
  (let ((buffer (process-buffer process)) )
    (when buffer
      (kill-buffer buffer))))

(defun my-inferior-emacs-lisp-mode-fun ()
  (local-set-key (kbd "<up>") 'comint-previous-input)
  (local-set-key (kbd "<down>") 'comint-next-input)
  (let ((process (get-buffer-process (current-buffer))))
    (when process
      (set-process-sentinel process 'inferior-emacs-lisp-quit-function))))

(add-hook 'inferior-emacs-lisp-mode-hook 'my-inferior-emacs-lisp-mode-fun)
(global-set-key  (kbd "<f2>") 'toggle-elisp-mini-shell)

;; 设置display-buffer-alist 确保小窗始终是小窗
(defun my-mini-shell-buffer-p (buffer-name _action)
  (or
   (string= "*bash-mini-shell*" buffer-name)
   (string= "*elisp-mini-shell*" buffer-name)
   (string= "*python-mini-shell*" buffer-name)
   (string= "*clisp-mini-shell*" buffer-name)))

(add-to-list 'display-buffer-alist
             '(my-mini-shell-buffer-p
               (display-buffer-in-side-window)
               (side . bottom)
               (window-height . 15)
               (slot . 0)))

;; 快速打开*scratch* 和 *Message*
(global-set-key  (kbd "<f6>") 'scratch-buffer) 

(defun create-message-buffer ()
  (interactive)
  (switch-to-buffer (messages-buffer)))

(global-set-key  (kbd "<f7>") 'create-message-buffer) 


(provide 'config-programing)
