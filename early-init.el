;; -*- lexical-binding: t; -*-
;; 早期启动配置

;; 启动时将垃圾回收阈值设为 100MB，大幅减少启动时的 GC 次数
(setq gc-cons-threshold (* 100 1024 1024))

;; 启动完成后，恢复到一个合理的常规值（如 8MB），避免平时内存占用过高
(add-hook 'emacs-startup-hook
          (lambda ()
            (setq gc-cons-threshold (* 8 1024 1024))))

;; 这些配置放在early-init.el 中，避免启动闪烁
(push '(menu-bar-lines . 0) default-frame-alist)   ; 隐藏菜单栏
(push '(tool-bar-lines . 0) default-frame-alist)   ; 隐藏工具栏
(push '(vertical-scroll-bars) default-frame-alist) ; 隐藏滚动条
(push '(fullscreen . maximized) default-frame-alist) ; 启动自动最大

;;禁用传统的内置包管理器自动初始化，在config-package.el中手工初始化
(setq package-enable-at-startup nil) 

;; 默认打开debug-on-error
(setq debug-on-error t)
