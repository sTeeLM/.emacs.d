;; -*- lexical-binding: t; -*-
;; CJK字体的设置

;; 中文字体的自动对齐
;; (require 'cnfonts)
;; 让 cnfonts 在 Emacs 启动时自动生效。
;;(cnfonts-mode 1)
;; 添加两个字号增大缩小的快捷键
;;(define-key cnfonts-mode-map (kbd "C--") #'cnfonts-decrease-fontsize)
;;(define-key cnfonts-mode-map (kbd "C-=") #'cnfonts-increase-fontsize)
;; 显示所有可用的字体
;;(cl-prettyprint (font-family-list))

;; 自定义字体变量
;;(setq cnfonts-personal-fontnames
       ;; '(
       ;;   ;; 英文字体
       ;;   ("Ubuntu Mono")
       ;;   ;; 中文字体
       ;;   ("Maple Mono NF CN")
       ;;   ;; EXT-B
       ;;   ()
       ;;   ;; Symbol 字符字体
       ;;   ()
       ;;   ))



;;;;;;;;;;;;;;;;; 使用自定义的字体函数
;; aaaaaaaaaaaaaaaaaaaaaaaaaaaa
;; 这行中文应该和上面的英文对齐
;; aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa
;; この日本語の行は、上の英語と揃えてください
;; aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa
;; 이 한국어 텍스트는 위의 영어 텍스트와 정렬되어야 합니다

(defun my-setup-fonts-cjk (frame)
  "设置CJK字体"
  (set-fontset-font t 'han (font-spec :family "Maple Mono NF CN") frame)
  (set-fontset-font t 'kana (font-spec :family "Maple Mono NF JP") frame)
  (set-fontset-font t 'hangul (font-spec :family "Maple Mono NF KR") frame)
  (set-fontset-font t 'symbol (font-spec :family "Maple Mono NF") frame)
  (set-fontset-font t 'cjk-misc (font-spec :family "Maple Mono NF") frame)
  (setq face-font-rescale-alist '(("Maple Mono NF CN" . 1.0)
                                  ("Maple Mono NF JP" . 1.0)
                                  ("Maple Mono NF KR" . 1.0)
                                  ("Maple Mono NF" . 1.0))))

(defun my-setup-fonts (frame)
;;   "在指定的 FRAME 激活时，设置中英文字体。"
  (with-selected-frame frame
    (when (display-graphic-p frame) ; 确保只在图形界面（GUI）下设置，不影响终端（TUI）
      ;; 1. 设置英文字体及大小
      (set-face-attribute 'default frame :font "OpenMono" :height 130)
      ;; 设置eww的字体
      (set-face-attribute 'variable-pitch nil  :font "OpenMono"   ; 替换为你系统中安装的字体名和字号
                          :weight 'normal)
      ;; 2. 设置CJK字体
      (my-setup-fonts-cjk frame))))


;; 核心：将函数挂载到 Frame 创建的钩子上
(add-hook 'after-make-frame-functions #'my-setup-fonts)

;; 触发机制：确保启动时的第一个主 Frame 也能正确加载字体
(my-setup-fonts (selected-frame))

;; 1. 手动：设置英文字体及大小
;;(set-face-attribute 'default nil :font "OpenMono" :height 130)

;; 2. 手动：设置CJK字体
;;(my-setup-fonts-cjk nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 浏览器默认用等宽字体，在EWW下F切换字体
(setq shr-use-fonts nil)

(provide 'config-font)
