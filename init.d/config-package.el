;; -*- lexical-binding: t; -*-
;; 包安装源设置
(require 'package)

;; 使用官方原版海外源（无镜像）
;;(setq package-archives '(("gnu"    . "https://gnu.org")
;;                         ("nongnu" . "https://nongnu.org")
;;                         ("melpa"  . "https://melpa.org/packages/")))

(setq package-archives '(("gnu"    . "https://elpa.gnu.org/packages/")
                         ("nongnu" . "https://elpa.nongnu.org/nongnu/")
                         ("melpa"  . "https://melpa.org/packages/")))


;; 配置国内镜像源（推荐）
;;(setq package-archives '(("gnu"   . "https://tsinghua.edu.cn")
;;                         ("melpa" . "https://tsinghua.edu.cn")
;;                         ("nongnu" . "https://tsinghua.edu.cn")))

(package-initialize)

;;;;;;;;;;;;;;; 所有需要的package
;; (use-package company
;;   :ensure t                 ; 确保自动从 ELPA/MELPA 下载安装
;;   :defer 3                  ; 延迟 3 秒加载
;;   :bind (("C-n" . company-select-next)
;;          ("C-p" . company-select-previous))
;;   :init
;;   ;; 在包加载 *之前* 执行的代码
;;   :config
;;   ;; 在包加载 *之后* 执行的代码
;;   (setq company-idle-delay 0.3)
;;   (global-company-mode t))
;; • :ensure t：未安装时自动联网下载。
;; • :defer t / :defer N：延迟加载包。
;; • :demand t：强制不延迟立刻加载。
;; • :bind：按需触发绑定的快捷键时加载。
;; • :init / :config：分别在包加载前和加载后执行。


(provide 'config-package)
