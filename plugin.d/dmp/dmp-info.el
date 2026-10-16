;; -*- lexical-binding: t; -*-
;; DMP 歌曲元数据更新模块

(defun dmp-info-init()
  "info模块初始化"
  nil)

(defun dmp-info-cancel-all ()
  "杀死所有更新info的进程"
  nil)

(defun dmp-info-start-batch(&optional force)
  "启动批量更新，如果force为true 的时候，对于元数据有效的条目，跳过"
  nil)

(defun dmp-info-start-oneshot (id)
  "启动单次更新，总是强制更新"
  nil)

(provide 'dmp-info)
