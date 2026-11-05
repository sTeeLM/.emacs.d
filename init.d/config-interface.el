;; -*- lexical-binding: t; -*-
;; 界面配置
;; 自定义theme
(add-to-list 'custom-theme-load-path "~/.emacs.d/themes/solaris-theme-emacs/")
(add-to-list 'load-path "~/.emacs.d/themes/solaris-theme-emacs/")

;; 先装载一个基本的
(load-theme 'classic t)

(defun my-apply-theme (frame)
  ;; 先禁用之前的所有主题，防止色彩叠加污染
  (mapc #'disable-theme custom-enabled-themes)
  ;; 换成你喜欢的 GUI 主题，例如 doom-one 或 elegant
  (load-theme 'solaris-dark-high-contrast t))


;; 确保在新建 Frame（包括使用 emacsclient）时自动切换主题
(add-hook 'after-make-frame-functions #'my-apply-theme)

;; 确保在 Emacs 刚启动（非 daemon 模式直接启动）时也能正确应用
(my-apply-theme (selected-frame))

(with-eval-after-load 'custom
  (custom-set-faces
   ;; 自定义选择区域的背景色和字体颜色
   ;; '(region ((t (:background "#FF69B4"))))
   ;; 窗口的状态栏
   '(mode-line ((t (
                    :background "#FF69B4"          ; 背景色：粉色
                    :foreground "#FFFFFF"          ; 字体色：白色
                    :box (:line-width 1 :color "#4A4A4A") ; 边框：制造一点立体感或间距
                    :weight bold))))               ; 字体粗细
   
   ;; 未激活（后台）窗口的状态栏
   '(mode-line-inactive ((t (
                    :background "#36524d" ; 背景色：暗灰色
                    :foreground "#A0A0A0" ; 字体色：浅灰色
                    :box (:line-width 1 :color "#4A4A4A")
                    :weight normal))))

   '(mode-line-buffer-id  ((t (:background "#DAA520"          ; 背景色：金黄
                    :foreground "#000000"
                    :box (:line-width 1 :color "#FF00FF")
                    :weight bold))))
   ))

;; 设置另外一些颜色：语法高亮显示的背景和主题，区域选择的背景和主题，二次选择的背景和选择
;; (set-face-foreground 'highlight "white")
;; (set-face-background 'highlight "blue")
;; (set-face-foreground 'region "cyan")
;; (set-face-background 'region "blue")
;; (set-face-foreground 'secondary-selection "skyblue")
;; (set-face-background 'secondary-selection "darkblue")
;; (set-face-background 'mode-line "cyan")


(display-time-mode 1);;启用时间显示设置，在minibuffer上面的那个杠上
(setq display-time-24hr-format t);;时间使用24小时制
(setq display-time-day-and-date t);;时间显示包括日期和具体时间
(setq display-time-use-mail-icon t);;时间栏旁边启用邮件设置
(setq display-time-interval 10);;时间的变化频率，单位是秒？

;;显示格式CST 2025/06/22 星期日 20:26:40
(setq display-time-format "%Z %Y/%m/%d %A %H:%M")

(setq font-lock-maximum-decoration t)
(setq font-lock-global-modes '(not shell-mode text-mode))
(setq font-lock-verbose t)
(setq font-lock-maximum-size '((t . 1048576) (vm-mode . 5250000)))
;; 语法高亮。除 shell-mode 和 text-mode 之外的模式中使用语法高亮。

;;显示行列号
(setq mouse-yank-at-point nil)

;;光标靠近鼠标指针时，让鼠标指针自动让开，别挡住视线。
(mouse-avoidance-mode 'animate)

;;在标题栏显示buffer的名字，而不是 emacs@wangyin.com 这样没用的提示。
(setq frame-title-format "emacs@%b")

;;进行语法加亮。
(setq global-font-lock-mode t)

;;修改scratch窗口消息
(setq initial-scratch-message
      ";; This buffer is for text that is not saved, and for Lisp evaluation. \n\
;; To create a file, visit it with `\\[find-file]' and enter text in its buffer.\n\
;; 使用`\\[mew]'打开邮件，使用`\\[cal]'打开日历，使用`\\[dmp]'打开音乐\n\
;; 祝你有一个好心情！\n\
")

(provide 'config-interface)
