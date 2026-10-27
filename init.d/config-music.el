;;音乐播放  -*- lexical-binding: t; -*-

;; 使用自研的DMP
(add-to-list 'load-path "~/.emacs.d/plugin.d/dmp")

(require 'dmp)

;; 设置配置文件路径
(setq dmp-config-filename "~/.emacs.d/dmp/dmp-conf.el")

;; 设置媒体库文件路径
(setq dmp-playlist-filename "~/.emacs.d/dmp/playlist.el")

(defun dmp ()
  "播放音乐"
  (interactive)
  (dmp-table-open-buffer))

(provide 'config-music)
