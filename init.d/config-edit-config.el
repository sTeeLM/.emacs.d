;; 配置文件编辑器  -*- lexical-binding: t; -*-

;; 配置文件目录
(defvar my-config-dir "~/.emacs.d/init.d/"
  "自定义文件选择命令的默认搜索目录。")

;; 2. 核心命令
(defun my-choose-config-file-menu ()
  "生成配置文件选择菜单"
  (interactive)
  (let* ((dir (expand-file-name my-config-dir))
         (files (if (file-directory-p dir)
                    (directory-files-recursively dir "^[^.]")
                  nil))
         ;; 生成快捷键字符表 (a-z 和 A-Z)
         (keys (append (number-sequence ?a ?z) (number-sequence ?A ?Z)))
         (count 0)
         (menu-items nil))

    (push (expand-file-name "~/.emacs.d/init.el") files)
    (push (expand-file-name "~/.emacs.d/early-init.el") files)

    (if (null files)
        (message "错误：目录为空或不存在！路径: %s" dir)
      
      ;; 文件按字母排序
      (setq files (sort files #'string<))
      
      ;; 构建菜单数据映射
      (dolist (file files)
        (when (< count (length keys))
          (let* ((rel-path (file-relative-name file dir))
                 (key-char (nth count keys)))
            (push (list key-char rel-path file) menu-items)
            (setq count (1+ count)))))
      (setq menu-items (nreverse menu-items))
      
      ;; 在临时的 Buffer 中渲染高颜值的多列网格菜单
      (let ((menu-buffer (get-buffer-create " *File Menu*"))
            (max-len 0)
            (col-width 0)
            (chosen-file nil))
        
        ;; 计算最长文件名的长度，用以对齐网格列
        (dolist (item menu-items)
          (setq max-len (max max-len (length (nth 1 item)))))
        (setq col-width (+ max-len 8)) ;; 加上快捷键标签后的列宽
        
        (with-current-buffer menu-buffer
          (read-only-mode -1)
          (erase-buffer)
          ;; 设置干净美观的字体颜色
          (insert (propertize "==== 选择并打开配置文件 ====\n\n" 'face 'bold))
          
          (let ((i 0))
            (dolist (item menu-items)
              (let* ((key-str (char-to-string (car item)))
                     (rel-path (nth 1 item))
                     ;; 将快捷键渲染为亮眼的高亮蓝色，文件名常规显示
                     (entry-str (concat (propertize (format " [%s] " key-str) 'face '(:foreground "#00bcff" :bold t))
                                        rel-path)))
                (insert entry-str)
                (setq i (1+ i))
                ;; 每 3 个文件自动换行，形成完美的 3 列矩阵
                (if (= (mod i 3) 0)
                    (insert "\n")
                  ;; 否则，用空格精确补齐宽度确保对齐
                  (insert (make-string (- col-width (length rel-path)) ?\s))))))
          (insert "\n\n" (propertize " [C-g] " 'face '(:foreground "#ff5f5f" :bold t)) "取消并退出")
          (read-only-mode 1))
        
        ;; 4. 弹出并等待用户按下单个按键
        (save-window-excursion
          (let ((window (display-buffer-in-side-window menu-buffer '((side . bottom) (window-height . 0.35)))))
            (select-window window)
            (set-window-dedicated-p window t)
            (unwind-protect
                (let* ((allowed-chars (mapcar #'car menu-items))
                       (input-char (read-char-choice "按下对应的字母打开文件: " allowed-chars)))
                  (setq chosen-file (nth 2 (assoc input-char menu-items))))
              ;; 用户按下任意键或 C-g 退出后，自动销毁弹出的菜单窗口，不留痕迹
              (kill-buffer menu-buffer))))
        
        ;; 5. 最终打开选中的文件
        (when chosen-file
          (find-file chosen-file))))))

;; 3. 绑定全局快捷键 C-c f
(global-set-key (kbd "C-c C-c f") #'my-choose-config-file-menu)

(provide 'config-edit-config)
