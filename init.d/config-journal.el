;; -*- lexical-binding: t; -*-
;; journel 配置

(require 'org)
(require 'org-roam)
(require 'org-download)
(require 'org-preview-html)
(require 'org-roam-export)

(define-error 'prepare-org-archive-error "can not prepare org archive")

;; Org 的基础目录
(setq org-roam-directory (file-truename "/Volumes/Org/"))

;; 展示内联图片
(setq org-startup-with-inline-images t)

;; Shift+方向键可以选择
(setq org-support-shift-select t)

;; 打开自动同步
;; (org-roam-db-autosync-mode)

;; 打开Org 时最长等待次数
(defvar my-org-max-wait-cnt 10)


(defun my-org-prepare-archive (diary-root)
  "准备org-roam-directory, 如果不可读"
  (message "org-roam-directory is %s" org-roam-directory)
  (unless (file-accessible-directory-p org-roam-directory)
    (let ((my-org-pass))
      (setq my-org-pass (read-passwd "Enter org archive pass: "))
      (call-process "/usr/bin/open" nil "*Org-Messages*" nil "-g" (format "smb://michael:%s@share/Org" my-org-pass))))
  (let ((cnt 0) (ready nil))
    (while (and ( < cnt 10) (not ready))
      (progn
        (sit-for 1)
        (if (and (file-accessible-directory-p org-roam-directory)
                 (file-writable-p org-roam-directory))
            (setq ready t)
          (progn
            (message "wait for %s ready %d" org-roam-directory cnt)
            (setq cnt (+ cnt 1))))))
    (when (>= cnt my-org-max-wait-cnt)
      (signal 'prepare-org-archive-error t))
    ready))


;; 填充weather和date
(defvar my-city-weather-str "未知天气")
(defvar my-date-str "未知星期")
(cl-defmethod org-roam-node-weather
  ((node org-roam-node)) my-city-weather-str)
(cl-defmethod org-roam-node-date
  ((node org-roam-node)) my-date-str)

;;节点配置
(setq org-roam-capture-templates
      '(
        ;; 日志
        ("j" "journal" plain "%?"
         :target (file+head "%<journal/%Y/%m/%d/journal-%Y-%m-%d>.org"
                            "#+title: ${title}\n#+date: ${date}\n#+weather: ${weather}\n#+filetags: :journal:\n\n* 日常笔记\n\n* 新闻阅读\n\n* 读书笔记\n")
         :unnarrowed t)
        
        ;; 项目
        ("p" "project" plain "%?"
         :target (file+head "projects/%<%Y%m%d>_${title}/index.org"
                            "#+title: %<%Y-%m-%d>-${title}\n#+filetags: :project:\n")
         :unnarrowed t)
        ;; 新闻
        ("n" "news" plain "%?"
         :target (file+head "news/%<%Y/%m/%d/news-%Y-%m-%d>.org" 
                            "#+title: ${title}\n#+filetags: :news:\n#+startup: content\n\n* 笔记\n\n* 生词表\n\n* 新闻\n\n** WSJ\n\n** BBC\n\n** Bloomberg\n")
         :unnarrowed t)
        ;; 读书笔记
        ("r" "reading-note" plain "%?"
         :target (file+head "reading_notes/%<%Y%m%d>_${title}/index.org"
                            "#+title: %<%Y-%m-%d>-${title}\n#+filetags: :reading-notes:\n")
         :unnarrowed t)        
        ))

;; 一系列帮助函数
(defun my-org-roam-insert-node-by-key-title(key title)
  "根据key查找模板，创建或者访问节点并插入"
  (let* ((target-template (assoc key org-roam-capture-templates))
         (target-node (cl-find-if
                       (lambda (node) (string= (org-roam-node-title node) title))
                       (org-roam-node-list))))
    (if (not target-template)
        (message "错误：未在 org-roam-capture-templates 中找到键为 \"%s\" 的模板！" key)

      (if (and target-node (org-roam-node-file target-node))
          ;; 如果节点已存在，直接插入链接
          (insert (org-link-make-string
                   (concat "id:" (org-roam-node-id target-node)) title))
        ;; 否则创建节点并插入
        (org-roam-capture-
             :node (org-roam-node-create :title title) 
             :templates (list target-template)
             :props (list :link-description title
                          :finalize 'insert-link))))))

(defun my-org-roam-visit-node-by-key-title (key title)
  "根据key查找模板，创建或者访问节点"
  (let* ((target-template (assoc key org-roam-capture-templates))
         (target-node (cl-find-if
                       (lambda (node) (string= (org-roam-node-title node) title))
                       (org-roam-node-list))))

    (if (not target-template)
        (message "错误：未在 org-roam-capture-templates 中找到键为 \"%s\" 的模板！" key)
      
      (if (and target-node (org-roam-node-file target-node))
          (progn
            (message "found %s" title)
            (org-roam-node-visit target-node t))
        
        (org-roam-capture-
         :node (org-roam-node-create :title title)
         :templates (list target-template)
         :props (list :finalize 'find-file))))))


(defun my-org-roam-insert-news-today ()
  "在当前光标处直接插入今日新闻链接。如果节点不存在，则创建。"
  (interactive)
  (when (my-org-prepare-archive org-roam-directory)
    (let* ((title (format-time-string "%Y-%m-%d-新闻阅读")))
      (my-org-roam-insert-node-by-key-title "n" title))))


(defun my-generate-journal-title-string (&optional time)
  "根据传入的 time（默认当前时间）动态生成包含日期、星期的纯字符串。"
  (let* ((target-time (or time (current-time)))
         (date-str (format-time-string "%Y-%m-%d" target-time)))
    (concat date-str "-日志")))

(defun my-org-roam-view-journal-by-date (date-list)
  "传入一个 (月 日 年) 形式的列表(如 '(10 30 2026))，创建或打开对应日期的日记。"
 (when (my-org-prepare-archive org-roam-directory)
   (let* ((month (nth 0 date-list))
          (day   (nth 1 date-list))
          (year  (nth 2 date-list))
          (decoded-time (list 0 0 0 day month year nil nil nil))
          (time-object (encode-time decoded-time))
          ;; 需要设置这两个变量，让 {weather} 和{date} 生效
          (my-city-weather-str (get-city-weather-string "Beijing"))
          (my-date-str (format-time-string "%Y-%m-%d %A" time-object))
          ;; 计算目标日期的头部字符串
          (title (my-generate-journal-title-string time-object)))
     (cl-letf (((symbol-function 'current-time) (lambda () time-object)))
       (my-org-roam-visit-node-by-key-title "j" title)))))

(defun my-news-vocabulary-table ()
  "查找当前文档中所有被标记下划线的单词，去重后以表格形式插入到当前光标位置。"
  (interactive)
  (let ((vocab-list '())
        (seen-table (make-hash-table :test 'equal))
        table-string)    
    ;; 1. 遍历整个文档查找 _xx_ 格式的单词
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "\\(?:\\_<\\|[^a-zA-Z0-9_]\\)_\\([^_\n]+\\)_\\(?:\\_>\\|[^a-zA-Z0-9_]\\)" nil t)
        (let ((word (string-trim (match-string-no-properties 1))))
          ;; 2. 自动去重：如果哈希表中没有该单词，且单词不为空，则加入列表
          (when (and (not (string-empty-p word))
                     (not (gethash word seen-table)))
            (puthash word t seen-table)
            (push word vocab-list)))))
    ;; 3. 如果找到了生词，构建 Markdown 表格字符串
    (if vocab-list
        (progn
          ;; 将列表反转，以保持单词在文档中出现的先后顺序
          (setq vocab-list (nreverse vocab-list))
          ;; 构建表头和对齐线
          (setq table-string "| 生词 | 含义 | 读音 | 词性 | 例句 |\n|-----|-----|-----|----|-----|\n")
          ;; 遍历单词列表，生成表格行
          (dolist (word vocab-list)
            (setq table-string (concat table-string (format "| %s |  |  |  |  |\n" word))))
          ;; 4. 在当前光标位置插入生成的表格
          (insert table-string)
          (forward-line -1)
          (org-table-align)
          (message "成功提取 %d 个生词并生成表格！" (length vocab-list)))
      ;; 如果没找到，给出提示
      (message "未在文档中找到下划线标记的生词"))))


;; org-download 配置
(setq-default org-download-method 'directory)

;; 设置文件下载目录为assets
(setq-default org-download-image-dir "./assets")

;; 不包含headline
(setq-default org-download-heading-lvl nil)

;; 优化图片在 Org-mode 中的物理显示文件名
;; 让复制过来的图片以 "年-月-日_时分秒.xxx" 命名，防止重名覆盖
(setq org-download-timestamp "%Y%m%d_%H%M%S_")

;; 开启行内图片自动显示
(setq org-download-display-inline-images t)

(defun my-org-insert-local-image ()
  "从本地文件插入某一个图片"
  (interactive)
  (let (chosen-path)
    (cond
     ;; macOS 系统：调用原生 AppleScript 媒体选择面板
     ((eq system-type 'darwin)
      (let* ((script "tell application (path to frontmost application as text) to posix path of (choose file of type {\"public.image\"} with prompt \"请选择照片:\")")
             (cmd (format "osascript -e '%s'" script))
             ;; exit-code 为 0 表示成功，非 0（通常是 1）表示用户取消或出错
             (exit-status (call-command-get-std cmd)))
        (when (equal (car exit-status) 0)
          (setq chosen-path (string-trim-right (cadr exit-status))))))
     ;; 其他系统：通过 Minibuffer (Minibar) 交互式选择图片
     (t
      (let ((file (read-file-name "选择图片文件: " nil nil t nil
                                  (lambda (name)
                                    (or (file-directory-p name)
                                        (string-match-p (image-file-name-regexp) name))))))
        (when (and file (file-exists-p file) (not (file-directory-p file)))
          (setq chosen-path (expand-file-name file))))))

    ;; 统一处理结果：如果成功获取到路径，则插入到光标处
    (if (and chosen-path (not (string-empty-p chosen-path)))
        (progn
          (org-download-image (format "file://%s" (expand-file-name chosen-path)))
          (message "已插入图片路径: %s" chosen-path))
      (message "已取消选择"))))


;; 让下面的设定图片大小可以生效
(setq org-image-actual-width nil)

;; 设定图片大小
(setq org-download-annotate-function
      (lambda (link)
        (concat (org-download-annotate-default link)
                (format "#+ATTR_ORG: :width 600\n#+ATTR_HTML: :width 600px\n#+ATTR_LATEX: :width 0.6\\textwidth\n"))))

;; 使用外部命令curl下载，忽略ssl证书的合法性检查
(setq org-download-backend "curl -skLS \"%s\" -o \"%s\" --connect-timeout 30")

;; 本地存储解码后文件名
(defun my-org-download-file-format (filename)
  "下载中文URL, 本地存储解码后文件名"
  (let ((decoded (decode-coding-string (url-unhex-string filename) 'utf-8)))
    (org-download-file-format-default decoded)))

(setq org-download-file-format-function #'my-org-download-file-format)


;; 设置preview, 在保存的时候刷新
(setq org-preview-html-refresh 'save)

;; 禁用导出底部的作者和时间信息 (Created / Author)
(setq org-html-postamble nil)

;; 禁用验证链接 (Validate HTML)
(setq org-html-validation-link nil)

;; 关闭底部的 Org 创造者声明（"Generated by Org..."，可选）
(setq org-export-with-creator nil)

;; 全局禁用所有 Org 文件导出时的目录（TOC）
(setq org-export-with-toc nil)

; 添加 xelatex + dvisvgm 预览流程
(add-to-list 'org-preview-latex-process-alist
             '(xelatex-dvisvgm
               :programs ("xelatex" "dvisvgm")
               :description "xdv > svg"
               :message "you need to install the programs: xelatex and dvisvgm."
               :image-input-type "xdv"
               :image-output-type "svg"
               :image-size-adjust (1.7 . 1.5)
               :latex-compiler ("xelatex -no-pdf -interaction nonstopmode -output-directory %o %f")
               :image-converter ("dvisvgm %f --no-fonts --exact-bbox --scale=%S --output=%O")))

;; 将默认预览流程切换为刚刚定义的 xelatex-dvisvgm
(setq org-preview-latex-default-process 'xelatex-dvisvgm)


;; 设置预览Latex 时的图片大小（C-c C-x C-l）
;;将 1.5 改为你觉得合适的大小，例如 2.0 或 2.5
(setq org-format-latex-options (plist-put org-format-latex-options :scale 1.5))

;; 允许执行嵌入式代码
(require 'ob-python)
(require 'ob-shell)
(require 'ob-emacs-lisp)
(org-babel-do-load-languages
   'org-load-languages
   '((python . t)   ; 启用 Python 支持
     (shell . t)    ; 启用 Shell 支持（可选，方便运行命令行）
     (emacs-lisp)))

;; sudo port install texlive-xetex texlive-lang-chinese texlive-latex-extra
(setq org-latex-compiler "xelatex")
(setq org-latex-pdf-process
      '("xelatex -interaction nonstopmode -output-directory %o %f"
        "xelatex -interaction nonstopmode -output-directory %o %f"))

;; 使用 ctexart 作为默认文章类，原生支持中文排版
(add-to-list 'org-latex-classes
             '("ctexart"
               "\\documentclass[11pt,a4paper]{ctexart}"
               ("\\section{%s}" . "\\section*{%s}")
               ("\\subsection{%s}" . "\\subsection*{%s}")
               ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
               ("\\paragraph{%s}" . "\\paragraph*{%s}")
               ("\\subparagraph{%s}" . "\\subparagraph*{%s}")))

;; 将 ctexart 设为全局默认导出的文档类
(setq org-latex-default-class "ctexart")

;; 修改heading的文字大小
(setq my-org-face-settings
      '((org-document-title :height 1.4 :weight bold)
        (org-level-1        :height 1.2 :weight bold)
        (org-level-2        :height 1.0 :weight semibold)
        (org-level-3        :height 1.0 :weight normal)
        (org-level-4        :height 1.0 :weight normal)
        (org-level-5        :height 1.0 :weight normal)
        (org-level-6        :height 1.0 :weight normal)
        (org-level-7        :height 1.0 :weight normal)
        (org-level-8        :height 1.0 :weight normal)))

(define-key org-mode-map (kbd "C-c i m") #'my-org-insert-local-image)
(define-key org-mode-map (kbd "C-c n i") #'org-roam-node-insert)
(define-key org-mode-map (kbd "C-c n f") #'org-roam-node-find)
(define-key org-mode-map (kbd "C-c n n") #'my-org-roam-insert-news-today)
(define-key org-mode-map (kbd "C-c c l") #'org-preview-html-mode)

(defun my-org-mode-hook ()
  (dolist (setting my-org-face-settings)
    (let ((face (car setting))          ; 获取 Face 名称，例如 'org-level-1
          (attrs (cdr setting)))        ; 获取后面的所有属性列表，例如 '(:height 1.4 :weight bold)
      ;; 使用 apply 将属性列表解包传给 set-face-attribute
      (apply #'set-face-attribute face nil attrs)))
  (valign-mode) ;; 即使表格中有国际音标，也强制对齐
  (visual-line-mode))

(add-hook 'org-mode-hook #'my-org-mode-hook)

(provide 'config-journal)
