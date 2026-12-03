;; -*- lexical-binding: t; -*-
;; dummy 音乐播放器
;; 以一个m3u格式的文件为媒体库的
;; 及其简单的表格界面的音乐播放器

(require 'vtable)

(require 'dmp-lisp)
(require 'dmp-msg)
(require 'dmp-player)
(require 'dmp-info)

(defconst dmp-table-buffer-name "*DMP Music*")

(defface dmp-normal-face
  '((t (:inherit normal)))
  "正常条目使用的face"
  :group 'faces)

(defface dmp-*-face
  '((t (:inherit normal :foreground "cyan")))
  "* 条目使用的face"
  :group 'faces)

(defface dmp-P-face
  '((t (:inherit normal :foreground "#A5D6A7")))
  "P 条目使用的face"
  :group 'faces)

(defface dmp-U-face
  '((t (:inherit normal :foreground "#FEF08A")))
  "U 条目使用的face"
  :group 'faces)

(defface dmp-u-face
  '((t (:inherit normal :foreground "#D97706")))
  "u 条目使用的face"
  :group 'faces)

(defface dmp-D-face
  '((t (:inherit normal :foreground "red")))
  "D 条目使用的face"
  :group 'faces)

(defface dmp-B-face
  '((t (:inherit normal :foreground "#FF3456")))
  "B 条目使用的face"
  :group 'faces)


;; 硬盘元数据格式
;; 以媒体文件的绝对路径为key的alist
;; (("abs-file-path" . [xxx]) .. .. )
;; P     : in the player's job list
;; I     : 元数据 信息有效
;; G     : 文件完好
;; type  : 文件类型 MP3 OGG FLAC M4A
;; title : 歌曲标题
;; author: 歌曲作者
;; album : 专辑
;; disc  : CD 编号
;; track : 歌曲序号
;; year  : 年代
;; genre : 类型
;; duration: 时长

;; 内存元数据格式，这部分数据和保存在硬盘上的元数据不完全相同
;; play-flag, mark 不保存
;; 以媒体文件的绝对路径为key的alist
;; (("abs-file-path"  [xxx]) .. .. )
;; play-flag :  "" or "=>"
;; mark : *|P|D|U|B 标记|待播放|待删除|更新中|文件损坏
;; type  : 文件类型 MP3 WAV OGG
;; title : 歌曲标题
;; author: 歌曲作者
;; album : 专辑
;; disc  : CD 编号
;; track : 歌曲序号
;; year  : 年代
;; genre : 类型
;; duration: 时长
;; info_good: 元数据有效
(defvar dmp-table-entries-alist nil
  "界面元数据")

(defvar dmp-table-entries-mutex nil
  "保护界面元数据的锁：dmp-table-entries-alist")

(defvar dmp-vtable-instance nil
  "vtable 表格")

(defvar dmp-playlist-filename "~/Downloads/playlist.el"
  "播放列表的位置")

(defvar dmp-config-filename "~/Downloads/dmp-conf.el"
  "配置文件位置")

(defvar dmp-config-alist
  '(
    (table-list-sort-key . ((2 . ascend) (3 . ascent)))
    )
  "配置")

(defun dmp-table-save ()
  "保存播放列表"
  (interactive)
  (with-mutex dmp-table-entries-mutex
    (dmp-table-save-entries)))

(defun dmp-table-refresh()
  "刷新界面"
  (interactive)
  (with-mutex dmp-table-entries-mutex
    (vtable-revert-command dmp-vtable-instance)))

(defun dmp-table-rebuild-all-info ()
  "批量更新一遍所有元数据还未更新的条目"
  (interactive)
  (let ((update-list))
    (with-mutex dmp-table-entries-mutex
      (setq update-list (seq-keep 'dmp-table-set-entry-u-mark-if-not-valid
                                  dmp-table-entries-alist)))
    (message "Send %d item to update list" (length update-list))
    (dmp-table-update-objects update-list))
  (dmp-info-start-update-process))


  
(defun dmp-table-rebuild-all-info-force ()
  "批量更新一遍所有元数据，无论是否更新"
  (interactive)
  (let ((update-list))
    (with-mutex dmp-table-entries-mutex
      (setq update-list (seq-keep 'dmp-table-set-entry-u-mark
                                  dmp-table-entries-alist)))
    (message "Send %d item to update list" (length update-list))
    (dmp-table-update-objects update-list))
  (dmp-info-start-update-process))


(defun dmp-table-rebuild-info ()
  "重新更新所在条目元数据"
  (interactive)
  (let ((id (car (vtable-current-object))))
    (when id
      (dmp-info-start-oneshot id))))

(defun dmp-table-cancel-rebuild-info ()
  "终止批量更新进程"
  (interactive)
  (let ((update-list))
    (dmp-info-stop-update-process)
    (with-mutex dmp-table-entries-mutex
      (setq update-list
            (seq-uniq
             (append
              (seq-keep 'dmp-table-trans-entry-u-U-mark dmp-table-entries-alist)
              (seq-keep 'dmp-table-clear-entry-U-mark dmp-table-entries-alist))))
      (dmp-table-update-objects update-list))))


(defun dmp-table-add-file(file)
  "从单个文件添加歌曲"
  (interactive "fselect media file: ")
  (with-mutex dmp-table-entries-mutex
    (let ((update-list))
      (setq update-list (dmp-table-append-file file))
      (dmp-table-add-objects update-list))))


(defun dmp-table-add-directory(directory)
  "从目录添加歌曲"
  (interactive "Dselect directory: ")
  (with-mutex dmp-table-entries-mutex
    (let ((update-list))
      (setq update-list (dmp-table-append-directory directory))
      (dmp-table-add-objects update-list))))

(defun dmp-table-play-pause ()
  "播放/暂停当前歌单(P条目)"
  (interactive)
  (dmp-player-play-pause))

(defun dmp-table-stop ()
  "停止播放当前曲目/歌单"
  (interactive)
  (dmp-player-stop))

(defun dmp-table-play-current ()
  "播放当前选中歌曲，但是不加入歌单"
  (interactive)
  (let ((id (car (vtable-current-object))))
    (when id
      (dmp-player-play-oneshot id))))

(defun dmp-table-goto-player-current ()
  "跳到歌单中正在播放的歌曲"
  (interactive)
  (let ((current-song (dmp-player-current-song)))
    (when current-song
      (message "%s" (aref (car (alist-get current-song dmp-table-entries-alist)) 3))
      (dmp-table-goto-object current-song))))

(defun dmp-table-toggle-loop-style ()
  "切换播放方式：单次顺序/单次随机/循环顺序/循环随机"
  (interactive)
  (let ((player-list))
    (dmp-player-toggle-loop-style)
    (with-mutex dmp-table-entries-mutex
      (setq player-list (seq-filter 'dmp-table-entry-filter-P-mark dmp-table-entries-alist)))
    (dmp-player-set-playlist (dmp-table-sort-by player-list))))

(defun dmp-table-volume-up()
  "声音增大"
  (interactive)
  (dmp-player-volume-up))

(defun dmp-table-volume-down()
  "声音减少"
  (interactive)
  (dmp-player-volume-down))

(defun dmp-table-track-next ()
  "下一首歌曲"
  (interactive)
  (dmp-player-track-next))

(defun dmp-table-track-prev ()
  "上一首歌曲"
  (interactive)
  (dmp-player-track-prev))

(defun dmp-table-seek-forward ()
  "快进"
  (interactive)
  (dmp-player-seek-forward))

(defun dmp-table-seek-backward ()
  "后退"
  (interactive)
  (dmp-player-seek-backward))  

(defun dmp-table-toggle-in-player ()
  "toggle是否在player中 P => ' ' or ' ' => P"
  (interactive)
  (let ((player-list)
        (id (car (vtable-current-object))))
    (with-mutex dmp-table-entries-mutex
      (dmp-table-toggle-entry-P-mark (assoc id dmp-table-entries-alist 'string=))
      (dmp-table-update-objects (list id))
      (setq player-list (seq-filter 'dmp-table-entry-filter-P-mark dmp-table-entries-alist)))
    (dmp-player-set-playlist (dmp-table-sort-by player-list))))

(defun dmp-table-mark ()
  "设置标记 *"
  (interactive)
  (let ((id (car (vtable-current-object))))
    (when id
      (with-mutex dmp-table-entries-mutex
        (when (dmp-table-set-entry-*-mark (assoc id dmp-table-entries-alist 'string=))
          (dmp-table-update-objects (list id)))
        (forward-line)))))

(defun dmp-table-mark-all ()
  "全部设置标记 *"
  (interactive)
  (let ((update-list))
    (with-mutex dmp-table-entries-mutex
      (setq update-list (seq-keep 'dmp-table-set-entry-*-mark dmp-table-entries-alist))
      (dmp-table-update-objects update-list))))


(defun dmp-table-match-album-and-mark (regexp)
  "设置*，根据专辑"
  (interactive "MMark Album: ")
  (let ((update-list))
    (with-mutex dmp-table-entries-mutex
      (setq update-list (dmp-table-mark-by t 5 regexp dmp-table-entries-alist))
      (message "Mark %d items" (length update-list))
      (dmp-table-update-objects update-list))))

  
(defun dmp-table-match-album-and-unmark (regexp)
  "删除*，根据专辑"
  (interactive "MUnmark Album: ")
  (let ((update-list))
    (with-mutex dmp-table-entries-mutex
      (setq update-list (dmp-table-mark-by nil 5 regexp dmp-table-entries-alist))
      (message "Unmark %d items" (length update-list))
      (dmp-table-update-objects update-list))))


(defun dmp-table-match-title-and-mark (regexp)
  "设置*，根据标题"
  (interactive "MMark Title: ")
  (let ((update-list))
    (with-mutex dmp-table-entries-mutex
      (setq update-list (dmp-table-mark-by t 3 regexp dmp-table-entries-alist))
      (message "Mark %d items" (length update-list))
      (dmp-table-update-objects update-list))))

0000(defun dmp-table-match-title-and-unmark (regexp)
  "删除*，根据标题"
  (interactive "MUnmark Title: ")
  (let ((update-list))
    (with-mutex dmp-table-entries-mutex
      (setq update-list (dmp-table-mark-by nil 3 regexp dmp-table-entries-alist))
      (message "Unmark %d items" (length update-list))
      (dmp-table-update-objects update-list))))


(defun dmp-table-match-author-and-mark (regexp)
  "设置*，根据作者"
  (interactive "MMark Author: ")
  (let ((update-list))
    (with-mutex dmp-table-entries-mutex
      (setq update-list (dmp-table-mark-by t 4 regexp dmp-table-entries-alist))
      (message "Mark %d items" (length update-list))
      (dmp-table-update-objects update-list))))

(defun dmp-table-match-author-and-unmark (regexp)
   "删除*，根据作者"
  (interactive "MUnmark Author: ")
  (let ((update-list))
    (with-mutex dmp-table-entries-mutex
      (setq update-list (dmp-table-mark-by nil 4 regexp dmp-table-entries-alist))
      (message "Mark %d items" (length update-list))
      (dmp-table-update-objects update-list))))


(defun dmp-table-unmark ()
  "清除标记 * D"
  (interactive)
  (let ((id (car (vtable-current-object))))
    (when id
      (with-mutex dmp-table-entries-mutex
        (when (or (dmp-table-clear-entry-*-mark (assoc id dmp-table-entries-alist 'string=))
                  (dmp-table-clear-entry-D-mark (assoc id dmp-table-entries-alist 'string=)))
          (dmp-table-update-objects (list id)))
        (forward-line)))))

(defun dmp-table-unmark-all ()
  "清除所有标记 * D"
  (interactive)
  (with-mutex dmp-table-entries-mutex
    (let ((update-list))
      (setq update-list (seq-keep 'dmp-table-clear-entry-*-mark dmp-table-entries-alist))
      (setq update-list
            (seq-uniq
             (append update-list (seq-keep 'dmp-table-clear-entry-D-mark dmp-table-entries-alist))))
      (dmp-table-update-objects update-list))))

(defun dmp-table-mark-to-delete ()
  "* => D"
  (interactive)
  (with-mutex dmp-table-entries-mutex
    (let ((update-list))
      (setq update-list (seq-keep 'dmp-table-trans-entry-*-D-mark dmp-table-entries-alist))
      (dmp-table-update-objects update-list))))

(defun dmp-table-mark-to-update ()
  "* => u"
  (interactive)
  (let ((update-list))
    (with-mutex dmp-table-entries-mutex
      (setq update-list (seq-keep 'dmp-table-trans-entry-*-u-mark dmp-table-entries-alist))
      (dmp-table-update-objects update-list))
    (when update-list
      (dmp-info-start-update-process))))

(defun dmp-table-mark-remove-delete ()
  "* D => ' '"
  (interactive)
  (with-mutex dmp-table-entries-mutex
    (let ((update-list))
    (setq update-list (seq-keep 'dmp-table-trans-entry-*-uD-mark dmp-table-entries-alist))
    (dmp-table-update-objects update-list))))

(defun dmp-table-mark-delete()
  "' ' => D"
  (interactive)
  (let ((id (car (vtable-current-object))))
    (when id
      (with-mutex dmp-table-entries-mutex
        (when (dmp-table-set-entry-D-mark (assoc id dmp-table-entries-alist 'string=))
          (dmp-table-update-objects (list id)))
        (forward-line)))))

(defun dmp-table-mark-to-add-player ()
  "* => P"
  (interactive)
  (let ((player-list) (update-list))
    (with-mutex dmp-table-entries-mutex
      (setq update-list (seq-keep 'dmp-table-trans-entry-*-P-mark dmp-table-entries-alist))
      (setq player-list (seq-filter 'dmp-table-entry-filter-P-mark dmp-table-entries-alist))
      (dmp-table-update-objects update-list))
    (dmp-player-set-playlist (dmp-table-sort-by player-list))))


(defun dmp-table-mark-remove-player ()
  "* P => ' '"
  (interactive)
  (let ((player-list) (update-list))
    (with-mutex dmp-table-entries-mutex
      (setq update-list (seq-keep 'dmp-table-trans-entry-*-uP-mark dmp-table-entries-alist))
      (setq player-list (seq-filter 'dmp-table-entry-filter-P-mark dmp-table-entries-alist))
      (dmp-table-update-objects update-list))
    (dmp-player-set-playlist (dmp-table-sort-by player-list))))

(defun dmp-table-excute-delete ()
  "D => delete"
  (interactive)
  (let ((delete-list)(player-list))
    (with-mutex dmp-table-entries-mutex
      (setq delete-list (seq-filter 'dmp-table-entry-filter-D-mark dmp-table-entries-alist))
      (setq player-list (seq-filter 'dmp-table-entry-filter-P-mark dmp-table-entries-alist))
      (dmp-table-remove-entries (mapcar 'car delete-list))
      (dmp-player-set-playlist (dmp-table-sort-by player-list))
      (dmp-table-remove-objects (mapcar 'car delete-list)))))

;;;;;;;;;;;;;私有函数

(defun dmp-table-init()
  (unless dmp-table-entries-mutex
    (setq dmp-table-entries-mutex (make-mutex "dmp-table-entries-mutex")))
  (add-hook 'window-state-change-functions #'dmp-window-state-change-monitor))

(defun dmp-table-sort-by (entry-list)
  "根据vtable的 sort-by, 对entry-list进行排序并返回，
   假定entry-list是dmp-table-entries-alist 或其中一个子集"
  (let ((ret-list entry-list))
    (dolist (key (vtable-sort-by dmp-vtable-instance))
      (setq ret-list (seq-sort 
                      (lambda (e1 e2)
                        (let* ((data1 (cadr e1))
                               (data2 (cadr e2))
                               (index (car key))
                               (value1 (aref data1 index))
                               (value2 (aref data2 index)))
                          (if (equal index 7)
                              ;;曲目输出数字
                              (if (eq (cdr key) 'ascend)
                                  (< (string-to-number value1) (string-to-number value2))
                                (< (string-to-number value1) (string-to-number value2)))
                            (if (eq (cdr key) 'ascend)
                                (string< value1 value2)
                              (string< value1 value2))))) ret-list)))
    ret-list))

(defun dmp-table-mark-by (mark column regexp alist)
  "根据column 选择特定列，根据regexp 正则匹配，根据 mark 决定添加*还是删除*"
  (if mark
      (seq-keep 'dmp-table-set-entry-*-mark
                (seq-keep (lambda (entry)
                            (when (string-match-p regexp (aref (cadr entry) column))
                              entry)) alist))
      (seq-keep 'dmp-table-clear-entry-*-mark
                (seq-keep (lambda (entry)
                            (when (string-match-p regexp (aref (cadr entry) column))
                              entry)) alist))))
    

;;;;;; mark: *|P|D|U|B
(defun dmp-table-set-entry-*-mark (entry)
  "设置某一个条目的 * mark"
  (let ((mark (aref (cadr entry) 1 )))
    (when (equal (aref mark 0) ?\s)
      (setf (aref mark 0) ?* )
      (car entry))))

(defun dmp-table-clear-entry-*-mark (entry)
  "清除某一个条目的 * mark"
  (let ((mark (aref (cadr entry) 1 )))
    (when (equal (aref mark 0) ?*)
      (setf (aref mark 0) ?\s )
      (car entry))))

(defun dmp-table-set-entry-D-mark (entry)
  "设置某一个条目的 D mark"
  (let ((mark (aref (cadr entry) 1 )))
    (when (equal (aref mark 2) ?\s)
      (setf (aref mark 2) ?D )
      (car entry))))

(defun dmp-table-clear-entry-D-mark (entry)
  "清除某一个条目的 D mark"
  (let ((mark (aref (cadr entry) 1 )))
    (when (equal (aref mark 2) ?D)
      (setf (aref mark 2) ?\s )
      (car entry))))

(defun dmp-table-set-entry-P-mark (entry)
  "设置某一个条目的 P mark"
  (setf (aref (aref (cadr entry) 1 ) 1) ?P )
  (car entry))

(defun dmp-table-clear-entry-P-mark (entry)
  "清除某一个条目的 P mark"
  (setf (aref (aref (cadr entry) 1 ) 1) ?\s )
  (car entry))

(defun dmp-table-toggle-entry-P-mark (entry)
  "toggle 一个条目的 P mark"
  (if (dmp-table-entry-filter-P-mark entry)
      (dmp-table-clear-entry-P-mark entry)
    (dmp-table-set-entry-P-mark entry))
  (car entry))

(defun dmp-table-set-entry-u-mark (entry)
  "设置某一个条目的 u mark, 无论元数据是否有效"
  (let ((mark (aref (cadr entry) 1 )))
    (when (equal (aref mark 3) ?\s)
      (setf (aref mark 3) ?u )
      (car entry))))

(defun dmp-table-clear-entry-u-mark (entry)
  "清除某一个条目的 u mark"
  (let ((mark (aref (cadr entry) 1 )))
    (when (equal (aref mark 3) ?u)
      (setf (aref mark 3) ?\s )
      (car entry))))

(defun dmp-table-set-entry-u-mark-if-not-valid (entry)
  "设置某一个条目的 u mark, 如果元数据无效"
  (let ((mark (aref (cadr entry) 1 )) (info-good (aref (cadr entry) 11)))
    (when (and (equal (aref mark 3) ?\s) (not info-good))
      (setf (aref mark 3) ?u )
      (car entry))))

(defun dmp-table-trans-entry-u-U-mark (entry)
  "将某个条目的u=>U"
  (let ((mark (aref (cadr entry) 1 )))
    (when (equal (aref mark 3) ?u)
      (setf (aref mark 3) ?U)
      (car entry))))

(defun dmp-table-trans-entry-U-B-mark (entry)
  "将某个条目的u=>B"
  (let ((mark (aref (cadr entry) 1 )))
    (when (equal (aref mark 3) ?U)
      (setf (aref mark 3) ?\s)
      (setf (aref mark 4) ?\B)
      (car entry))))

(defun dmp-table-clear-entry-U-mark (entry)
  "清除某一个条目的 u mark"
  (let ((mark (aref (cadr entry) 1 )))
    (when (equal (aref mark 3) ?U)
      (setf (aref mark 3) ?\s )
      (car entry))))

(defun dmp-table-trans-entry-*-D-mark (entry)
  "将某个条目的*=>D"
  (let ((mark (aref (cadr entry) 1 )))
    (when (equal (aref mark 0) ?*)
      (setf (aref mark 0) ?\s)
      (setf (aref mark 2) ?D)
      (car entry))))
  
(defun dmp-table-trans-entry-*-uD-mark (entry)
  "将某个条目的*D=> "
  (let ((mark (aref (cadr entry) 1 )))
    (when (and (equal (aref mark 0) ?*) (equal (aref mark 2) ?D))
      (setf (aref mark 0) ?\s)
      (setf (aref mark 2) ?\s)
      (car entry))))

(defun dmp-table-trans-entry-*-P-mark (entry)
  "将某个条目的*=>P"
  (let ((mark (aref (cadr entry) 1 )))
    (when (equal (aref mark 0) ?*)
      (setf (aref mark 0) ?\s)
      (setf (aref mark 1) ?P)
      (car entry))))

(defun dmp-table-trans-entry-*-uP-mark (entry)
  "将某个条目的*P=> "
  (let ((mark (aref (cadr entry) 1 )))
    (when (and (equal (aref mark 0) ?*) (equal (aref mark 1) ?P))
      (setf (aref mark 0) ?\s)
      (setf (aref mark 1) ?\s)
      (car entry))))

(defun dmp-table-trans-entry-*-u-mark (entry)
  "将某个条目的*=>u"
  (let ((mark (aref (cadr entry) 1 )))
    (when (equal (aref mark 0) ?*)
      (setf (aref mark 0) ?\s)
      (setf (aref mark 3) ?u)
      (car entry))))

(defun dmp-table-clear-entry-B-mark (entry)
  "清除某一个条目的 B mark"
  (let ((mark (aref (cadr entry) 1 )))
    (when (equal (aref mark 4) ?\B)
      (setf (aref mark 4) ?\s)
      (car entry))))

(defun dmp-table-set-entry-play-flag (entry)
  "设置一个enntry的play-flag"
  (setf (aref (cadr entry) 0 ) "=>")
  (car entry))

(defun dmp-table-clear-entry-play-flag (entry)
  "设置一个enntry的play-flag"
  (setf (aref (cadr entry) 0 ) "  ")
  (car entry))

(defun dmp-table-entry-filter-*-mark (entry)
  "如果某个条目有* mark 返回，否则返回nil"
  (when (equal (aref (aref (cadr entry) 1 ) 0) ?*) entry))

(defun dmp-table-entry-filter-P-mark (entry)
  "如果某个条目有P mark 返回，否则返回nil"
  (when (equal (aref (aref (cadr entry) 1 ) 1) ?P) entry))

(defun dmp-table-entry-filter-D-mark (entry)
  "如果某个条目有D mark 返回，否则返回nil"
   (when (equal (aref (aref (cadr entry) 1 ) 2) ?D) entry))

(defun dmp-table-entry-filter-U-mark (entry)
  "如果某个条目有U mark 返回，否则返回nil"
  (when (equal (aref (aref (cadr entry) 1 ) 3) ?U) entry))

(defun dmp-table-entry-filter-u-mark (entry)
  "如果某个条目有u mark 返回，否则返回nil"
  (when (equal (aref (aref (cadr entry) 1 ) 3) ?u) entry))

(defun dmp-table-entry-filter-B-mark (entry)
  "如果某个条目有B mark 返回，否则返回nil"
  (when (equal (aref (aref (cadr entry) 1 ) 4) ?B) entry))

;;;;;;;;;;;;;;;

(defun dmp-table-reload()
  "重新从硬盘装载元数据，并刷新界面"
  (dmp-player-stop)
  (dmp-table-cancel-rebuild-info)
  (with-mutex dmp-table-entries-mutex
    (dmp-table-load-entries)
    (dmp-table-recreate-table)
    (vtable-revert-command dmp-vtable-instance)))


(defun dmp-table-trans-table-entry-from-disk (entry)
  "转换硬盘元数据到内存元数据"
  (let* ((id (car entry))
        (data (cdr entry))
        (play-flag "  ")
        (in-player (aref data 0))
        (info-good (aref data 1))
        (file-good (aref data 2))
        (mark
         (if file-good
             (format " %s   " (if in-player "P" " "))
           (copy-sequence "    B")))
        (type (if info-good (aref data 3) "???"))
        (title (aref data 4))
        (author (if info-good (aref data 5) "???"))
        (album (if info-good (aref data 6) "???"))
        (disc (if info-good (aref data 7) "???"))
        (track (if info-good (aref data 8) "???"))
        (year (if info-good (aref data 9) "???"))
        (genre (if info-good (aref data 10) "???"))
        (duration (if info-good (aref data 11) "???")))
    (list id (vector play-flag mark type title author album disc track year genre duration info-good))))

(defun dmp-table-trans-table-entry-to-disk (entry)
  "转换内存元数据到硬盘元数据"
  (let* ((id (car entry))
         (data (cadr entry))
         (mark (aref data 1))
         (P (equal (aref mark 1) ?P))
         (I (aref data 11))
         (G (equal (aref mark 4) ?\s))
         (type (if I (aref data 2) nil))
         (title (aref data 3))
         (author (if I (aref data 4) nil))
         (album (if I (aref data 5) nil))
         (disc (if I (aref data 6) nil))
         (track (if I (aref data 7) nil))
         (year (if I (aref data 8) nil))
         (genre (if I (aref data 9)))
         (duration (if I (aref data 10) nil)))
    (cons id (vector P I G type title author album disc track year genre duration))))
  
(defun dmp-table-save-entries()
  "保存元数据到硬盘"
   (condition-case err
       (let ((dmp-list))
         (setq dmp-list (mapcar 'dmp-table-trans-table-entry-to-disk dmp-table-entries-alist))
         (dmp-lisp-save dmp-playlist-filename dmp-list t t)
         (message "Playlist %s (%d entries) saved!" dmp-playlist-filename (length dmp-table-entries-alist)))
     (dmp-log-error "dmp-table-save-entries failed %s" (error-message-string err))))


(defun dmp-table-load-entries()
  "装载元数据到硬盘"
  (condition-case err
      (progn
       (setq dmp-playlist-alist (dmp-lisp-load dmp-playlist-filename))
       (setq dmp-table-entries-alist (mapcar 'dmp-table-trans-table-entry-from-disk dmp-playlist-alist))
       (message "Playlist %s (%d entries) loaded!" dmp-playlist-filename (length dmp-table-entries-alist)))
    (error 
     (dmp-log-error "dmp-table-load-entries failed %s" (error-message-string err)))))


(defun dmp-table-append-file-internal (file)
  "向列表中追加单个文件，无锁"
  (dmp-log-debug "adding file %s" file)
  (if (not (assoc file dmp-table-entries-alist))
      (progn
        (setq dmp-table-entries-alist
              (append (list (list file (vector
                                        "  "    ;play-flag
                                        (copy-sequence "     ")  ;mark
                                        "???"    ;type
                                        (file-name-nondirectory file)    ;title
                                        "???"    ;author
                                        "???"    ;album
                                        "???"    ;disc
                                        "???"    ;track
                                        "???"    ;year
                                        "???"    ;genre
                                        "???"    ;duration
                                        nil      ;info_good
                                        )))
                      dmp-table-entries-alist))
        (list file))
    (progn
      (dmp-log-warn "file %s already exist" file)
      nil)))

(defun dmp-table-match-file-extensions (ext-list)
  "根据 EXT-LIST 生成匹配多个扩展名的正则表达式。"
  (concat "\\." (regexp-opt ext-list t) "\\'"))

(defun dmp-table-append-file (file)
  "添加文件，形成新条目"
  (if (and (file-regular-p file) (file-readable-p file))
      (dmp-table-append-file-internal file)
    (progn (message "File %s not readable" file) nil)))
 

(defun dmp-table-append-directory (directory)
  "添加目录，形成新条目"
  (let ((ret-ids))
    (if (file-directory-p directory)
        (let ((files
               (directory-files-recursively
                (expand-file-name directory)
                (dmp-table-match-file-extensions '("mp3" "flac" "m4a" "ogg")))))
          (dolist-with-progress-reporter (f files) "添加文件..."
            (when (dmp-table-append-file-internal f)
              (setq ret-ids (append (list f) ret-ids))
              )))
      (message "Directory %s not readable or not exist" directory))
    ret-ids))


(defun dmp-table-remove-entries (delete-list)
  "从dmp-table-entries-alist删除delete-list"
  (dolist (key delete-list)
    (setq dmp-table-entries-alist (assoc-delete-all key dmp-table-entries-alist))))




(defun dmp-table-add-objects (ids)
  "根据ids添加表格objects, 此时(vtable-objects)中没有而 dmp-table-entries-alist有"
  (when ids
    (let ((new-objects (dmp-table-generate-objects ids)))
      (dolist (object new-objects)
        (vtable-insert-object dmp-vtable-instance object nil 'before)))))

(defun my-vtable-insert-object (orig-fun table object &optional location before)
  "对vtable-insert-object 的补丁函数，原始函数在空table时，有bug"
  (if (null (vtable-objects table))
      (progn
        (setf (vtable-objects table) (list object))
        (vtable--recompute-numerical table (vtable--compute-cached-line table object))
        (with-current-buffer (vtable-buffer table)
          (vtable-goto-table table)
          (vtable-revert-command table))) ;;就是这个地方
    (funcall orig-fun table object location before)))

(advice-add 'vtable-insert-object :around #'my-vtable-insert-object)

(defun dmp-table-remove-objects (ids)
  "根据ids删除表格objects, 此时(vtable-objects)中有而 dmp-table-entries-alist没有"
  (let ((old-object))
    (dolist (id ids)
      (setq old-object (assoc id (vtable-objects dmp-vtable-instance) 'string=))
      (vtable-remove-object dmp-vtable-instance old-object))))


(defun dmp-table-update-objects (ids)
  "根据id更新表格objects, 此时(vtable-objects)中有而 dmp-table-entries-alist有"
  (when ids
    (let ((new-objects (dmp-table-generate-objects ids))
          (old-object) (new-object))
      (dolist (id ids)
        (setq old-object (assoc id (vtable-objects  dmp-vtable-instance) 'string=))
        (setq new-object (assoc id new-objects 'string=))
        (vtable-update-object dmp-vtable-instance new-object old-object)))))

(defun dmp-table-goto-object (id)
  "跳转到特定的id"
  (let ((target (assoc id (vtable-objects dmp-vtable-instance) 'string=)))
    (when target
      (with-current-buffer (get-buffer dmp-table-buffer-name)
        (vtable-goto-table dmp-vtable-instance)
        (vtable-goto-object target)))))

(defun dmp-table-set-object-face (entry face-to-set)
  "将条目设置特定的face"
  (let* ((id (car entry))
         (data (cadr entry))
         (play-flag (aref data 0))
         (mark (propertize (aref data 1) 'face face-to-set))
         (type (propertize (aref data 2) 'face face-to-set))
         (title (propertize (aref data 3) 'face face-to-set 'help-echo  (aref data 3)))
         (author (propertize (aref data 4) 'face face-to-set 'help-echo  (aref data 4)))
         (album (propertize (aref data 5) 'face face-to-set 'help-echo  (aref data 5)))
         (disc (propertize (aref data 6) 'face face-to-set  'help-echo  (aref data 6)))
         (track (propertize (aref data 7) 'face face-to-set 'help-echo  (aref data 7)))
         (year (propertize (aref data 8) 'face face-to-set  'help-echo  (aref data 8)))
         (genre (propertize (aref data 9) 'face face-to-set 'help-echo  (aref data 9)))
         (duration  (propertize (aref data 10) 'face face-to-set 'help-echo  (aref data 10))))
    (list id (vector play-flag mark type title author album disc track year genre duration))))


(defun dmp-table-generate-objects (&optional ids)
  "添加face, 过滤并生成主界面的objects，根据ids选取dmp-table-entries-alist, 如果ids 为空，返回全部"
  (let ((todo-list) (ret-list))
    (if ids
        (setq todo-list (seq-filter (lambda (x) (member (car x) ids) ) dmp-table-entries-alist))
      (setq todo-list dmp-table-entries-alist));; 这里必须复制一个列表
    (dolist (entry todo-list)
      (setq ret-list
            (append (list
                     (cond
                      ((dmp-table-entry-filter-*-mark entry)
                       (dmp-table-set-object-face entry 'dmp-*-face))
                      ((dmp-table-entry-filter-U-mark entry)
                       (dmp-table-set-object-face entry 'dmp-U-face))
                      ((dmp-table-entry-filter-u-mark entry)
                       (dmp-table-set-object-face entry 'dmp-u-face))
                      ((dmp-table-entry-filter-D-mark entry)
                       (dmp-table-set-object-face entry 'dmp-D-face))
                      ((dmp-table-entry-filter-B-mark entry)
                       (dmp-table-set-object-face entry 'dmp-B-face))
                      ((dmp-table-entry-filter-P-mark entry)
                       (dmp-table-set-object-face entry 'dmp-P-face))
                      (t (dmp-table-set-object-face entry 'dmp-normal-face)))) ret-list)))
    ret-list))
        

      
(defun dmp-table-recreate-table ()
  "DMP界面定义"
  (setq dmp-vtable-instance
        (make-vtable
         ;; 定义列：支持通过 alist 详细配置每列的宽度、对齐和排序规则
         :columns '((:name "播放" :width 5)
                    (:name "标志" :width 5)
                    (:name "类型" :width 5)
                    (:name "标题" :width 40)
                    (:name "歌者" :width 40)
                    (:name "专辑" :width 40)
                    (:name "CD#"  :width 5)
                    (:name "曲目" :width 5)
                    (:name "年代" :width 10)
                    (:name "类型" :width 10)
                    (:name "时长" :width 15))

         :objects-function #'dmp-table-generate-objects
         ;;:objects dmp-table-entries-alist
         
         :getter (lambda (object index table)
                   (if (equal 7 index) ;;曲目输出数字
                       (let ((old-str (aref (cadr object) index)) (new-str))
                         (setq new-str  (format "%5d" (string-to-number old-str)))
                         (add-text-properties 0 (length new-str)
                                              (text-properties-at 0 old-str) new-str)
                         new-str)
                     (aref (cadr object) index)))
         
         :separator-width 1

         :sort-by (alist-get 'table-list-sort-key dmp-config-alist)
         ))
  (vtable-insert dmp-vtable-instance))

;;;;;;;;;配置文件
(defun dmp-load-config ()
  "装载配置文件"
  (condition-case err
      (when (and (file-regular-p dmp-config-filename) (file-readable-p dmp-config-filename))
        (setq dmp-config-alist (dmp-lisp-load dmp-config-filename))
        (message "Config file %s loaded!" dmp-config-filename))
    (dmp-log-error "dmp-load-config failed %s" (error-message-string err))))

(defun dmp-save-config ()
  "保存配置文件"
  (setf (alist-get 'table-list-sort-key dmp-config-alist) (vtable-sort-by dmp-vtable-instance))
  (setf (alist-get 'player-volume dmp-config-alist) (dmp-player-get-volume))
  (setf (alist-get 'player-last-song dmp-config-alist) (dmp-player-current-song))
  (setf (alist-get 'player-loop-style dmp-config-alist) (dmp-player-get-loop-style))
  (condition-case err
      (progn
        (dmp-lisp-save dmp-config-filename dmp-config-alist t t)
        (message "Config file %s saved!" dmp-config-filename))
    (dmp-log-error "dmp-save-config failed %s" (error-message-string err))))

(defun dmp-table-open-buffer ()
  "打开DMP的主界面"
  (interactive)
  (dmp-log-debug "dmp-open-buffer called")
  (let* ((buffer-name dmp-table-buffer-name)
         (buffer (get-buffer buffer-name)))
    (unless buffer
      (setq buffer (generate-new-buffer buffer-name))
      (with-current-buffer buffer
        (let ((player-list))
          (dmp-table-mode)
          (with-mutex dmp-table-entries-mutex
            (setq player-list (seq-filter
                               'dmp-table-entry-filter-P-mark dmp-table-entries-alist)))
          (dmp-player-set-playlist (dmp-table-sort-by player-list)))))
    (pop-to-buffer buffer)))


(defun dmp-table-clean ()
  "清理函数"
  (dmp-table-save)
  (dmp-save-config)
  (dmp-player-cleanup)
  (dmp-info-cleanup)
  (setq dmp-table-entries-mutex nil)
  (setq dmp-table-entries-alist nil)
  (setq dmp-vtable-instance nil)
  (remove-hook 'window-state-change-functions 'dmp-window-state-change-moniton))

(defun dmp-table-configuration-change ()
  "让全局只有一个*DMP Music*窗口"
  (let ((table-buffer (get-buffer dmp-table-buffer-name)))
       (when (and table-buffer (buffer-live-p table-buffer))
         ;; 只有一个*DMP Music*窗口
         (let ((table-wins (get-buffer-window-list table-buffer nil t)))
           (when (> (length table-wins) 1)
             (dolist (win table-wins)
               (unless (eq win (selected-window))
                 (set-window-buffer win (other-buffer table-buffer)))))))))

(defun dmp-window-state-change-monitor (window)
  "当*DMP Music*窗口显示的时候，也显示播放器窗口
   当*DMP Music*窗口隐藏的时候，也隐藏播放器窗口"
  (let ((table-buffer (get-buffer dmp-table-buffer-name))
        (player-buffer (get-buffer dmp-player-buffer-name)))

    ;; 如果*DMP Music*窗口看不见，显示播放器
    (when (and table-buffer (buffer-live-p table-buffer))
      (if (get-buffer-window table-buffer 'visible)
          (when player-buffer
            (let ((player-win (get-buffer-window player-buffer 'visible )))
              (when (and player-buffer (not player-win))
                (display-buffer player-buffer))))
       ;; 如果*DMP Music*窗口看不见，隐藏播放器窗口
        (when player-buffer
          (let ((player-win (get-buffer-window player-buffer 'visible)))
            (when player-win
              (quit-window nil player-win))))))))

(define-derived-mode dmp-table-mode special-mode "DMP Music Mode"
  "DMP table interface major mode"
  (buffer-disable-undo)
  ;; 播放器相关
  (define-key dmp-table-mode-map  "p" 'dmp-table-play-pause)
  (define-key dmp-table-mode-map  "q"  'dmp-table-stop)
  (define-key dmp-table-mode-map  "t"  'dmp-table-toggle-loop-style)
  (define-key dmp-table-mode-map  "+"  'dmp-table-volume-up)
  (define-key dmp-table-mode-map  "-"  'dmp-table-volume-down)
  (define-key dmp-table-mode-map  "n"  'dmp-table-track-next)
  (define-key dmp-table-mode-map  (kbd "M-n")  'dmp-table-track-prev)
  (define-key dmp-table-mode-map  ">"  'dmp-table-seek-forward)
  (define-key dmp-table-mode-map  "<"  'dmp-table-seek-backward)  
  (define-key dmp-table-mode-map  (kbd "RET") 'dmp-table-play-current)
  (define-key dmp-table-mode-map  "P"  'dmp-table-toggle-in-player)
  (define-key dmp-table-mode-map  (kbd "SPC")  'dmp-table-goto-player-current)
  
  ;; 选择歌单
  (define-key dmp-table-mode-map  "*"  'dmp-table-mark)
  (define-key dmp-table-mode-map  "ma" 'dmp-table-match-album-and-mark)
  (define-key dmp-table-mode-map  "mt" 'dmp-table-match-title-and-mark)
  (define-key dmp-table-mode-map  "mu" 'dmp-table-match-author-and-mark)
  (define-key dmp-table-mode-map  (kbd "C-u ma") 'dmp-table-match-album-and-unmark)
  (define-key dmp-table-mode-map  (kbd "C-u mt") 'dmp-table-match-title-and-unmark)
  (define-key dmp-table-mode-map  (kbd "C-u mu") 'dmp-table-match-author-and-unmark)
  (define-key dmp-table-mode-map  "mA" 'dmp-table-mark-all)
  (define-key dmp-table-mode-map  "mD" 'dmp-table-mark-to-delete)
  (define-key dmp-table-mode-map  "mG" 'dmp-table-mark-to-update)
  (define-key dmp-table-mode-map  (kbd "C-u md") 'dmp-table-mark-remove-delete)
  (define-key dmp-table-mode-map  "mp" 'dmp-table-mark-to-add-player)
  (define-key dmp-table-mode-map  (kbd "C-u mp") 'dmp-table-mark-remove-player)
  (define-key dmp-table-mode-map  "u"  'dmp-table-unmark)
  (define-key dmp-table-mode-map  "U"  'dmp-table-unmark-all)
  (define-key dmp-table-mode-map  "d"  'dmp-table-mark-delete)
  (define-key dmp-table-mode-map  "x"  'dmp-table-excute-delete)
  (define-key dmp-table-mode-map  "g"  'dmp-table-refresh)
  (define-key dmp-table-mode-map  "af"  'dmp-table-add-file)
  (define-key dmp-table-mode-map  "ad"  'dmp-table-add-directory)

  ;; 元数据升级
  (define-key dmp-table-mode-map  (kbd "C-x G") 'dmp-table-rebuild-all-info)
  (define-key dmp-table-mode-map  (kbd "C-u C-x G") 'dmp-table-rebuild-all-info-force)
  (define-key dmp-table-mode-map  (kbd "C-x C") 'dmp-table-cancel-rebuild-info)
  (define-key dmp-table-mode-map  "G"  'dmp-table-rebuild-info)
  (define-key dmp-table-mode-map  (kbd "C-x S") 'dmp-table-save)

  (setq  dmp-table-entries-alist nil)
  (dmp-load-config)
  (dmp-table-init)
  (dmp-info-init)
  (dmp-player-init)
  (dmp-table-reload)
  (add-hook 'kill-buffer-hook #'dmp-table-clean nil t)
  (add-hook 'window-configuration-change-hook #'dmp-table-configuration-change nil t))
 
(provide 'dmp)
