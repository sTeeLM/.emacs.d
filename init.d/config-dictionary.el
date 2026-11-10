;; -*- lexical-binding: t; -*-
;; 词典配置

(require 'dictionary)

;; 查找本地服务器
(setq dictionary-server "server.madcat.cc")

(require 'posframe)
(require 'dictionary)

;; 10秒自动关闭查询结果
(setq my-dictionary-result-timeo 10)
(defun my-dictionary-look-up ()
  "获取光标处的单词，使用内置 dictionary-default-dictionary 查找，并通过 posframe 弹窗显示结果。"
  (interactive)
  (let* ((word (thing-at-point 'word t))
         (buf-name " *my-dictionary-posframe-buffer*"))
    (if (not word)
        (message "光标处没有找到有效的单词。")
      ;; 1. 准备用于展示结果的 buffer
      (with-current-buffer (get-buffer-create buf-name)
        (read-only-mode -1)
        (erase-buffer)
        
        ;; 2. 正确调用 dictionary-do-search
        ;; 传入 dictionary-display-search-result 作为回调函数，它负责格式化并在当前 buffer 渲染结果
        (setq dictionary-marker (point-marker))
        (condition-case err
            (dictionary-do-search word dictionary-default-dictionary 'dictionary-display-search-result)
          (error (insert (format "查询失败: %s" (error-message-string err)))))
        
        ;; 让弹窗支持按 'q' 退出
        (local-set-key (kbd "q") (lambda () (interactive) (posframe-delete buf-name)))
        (read-only-mode 1))
      
      ;; 3. 使用 posframe 弹窗显示结果
        (if (posframe-workable-p)
          (let ((frame (posframe-show buf-name
                                      :position (point)
                                      :left-fringe 1
                                      :right-fringe 1
                                      :internal-border-width 3
                                      :internal-border-color "SkyBlue3"
                                      :background-color (face-attribute 'tooltip :background)
                                      :foreground-color (face-attribute 'tooltip :foreground)
                                      :width 70
                                      :height 15
                                      :accept-focus t
                                      :timeout my-dictionary-result-timeo))) ; <-- 允许该子窗口接收焦点
            ;; 4. 将输入焦点强制移动到弹出的 posframe 窗口上
            (when (frame-live-p frame)
              (select-frame-set-input-focus frame)))
        (message "当前环境不支持 posframe。")))))

;; C-c l 查找单词
;; (global-set-key (kbd "C-c l") #'dictionary-lookup-definition)
(global-set-key (kbd "C-c l") #'my-dictionary-look-up)

;; 默认查找中文词典
(setq dictionary-default-dictionary "ecdict")

;; ipsell设置
(setq ispell-program-name "ispell")


(provide 'config-dictionary) 
