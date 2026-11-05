;; -*- lexical-binding: t; -*-

;;配置文件装载路径
(add-to-list 'load-path "~/.emacs.d/init.d/")

(require 'server)

(if (server-running-p)
    (progn
      (message "server already running QUIT!")
      (save-buffers-kill-terminal)))

(setq default-directory "~/")

;;安装源
(require 'config-package)

;;库
(require 'config-lib)

;;系统设置
(require 'config-system)

;;语言设置
(require 'config-lang)

;;窗口界面设置
(require 'config-interface)

;;字体设置
(require 'config-font) 

;;天气设置
(require 'config-weather)

;;音乐设置
(require 'config-music)

;;编程设置
(require 'config-programing)

;;邮件设置
(require 'config-mail)

;;vterm设置
(require 'config-vterm)

;;字典设置
(require 'config-dictionary)

;;阅读器设置
(require 'config-spell)

;;Markdown设置
(require 'config-markdown)

;;Journals设置
(require 'config-journal)

;;日历设置
(require 'config-calendar)

;;配置文件编辑
(require 'config-edit-config)
