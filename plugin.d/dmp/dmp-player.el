;; -*- lexical-binding: t; -*-
;; DMP播放器模块

(defconst dmp-player-buffer-name "*DMP Player*"
  "播放器buffer名称")

(defvar dmp-player-program-path "~/.emacs.d/plugin.d/dmp/bin/dmp-play"
  "dmp-player的路径")

(defvar dmp-player-vector nil
  "待播放的歌曲列表")

(defvar dmp-player-current nil
  "当前播放dmp-player-vector中的歌曲的index")

(defvar dmp-player-status 'stopped
  "播放器状态: playering stopped paused")

(defvar dmp-player-last-song nil
  "在播放器关闭前保存下来的歌曲名")

;; 单次顺序/Play in Order       '(once order)
;; 单次随机/Shuffle Once        '(once shuffle)
;; 循环顺序/Repeat All in Order '(repeat order)
;; 循环随机/Repeat Shuffle      '(repeat shuffle)
(defvar dmp-player-loop-style-index 0 
  "播放方式")

(defconst dmp-player-loop-style  '[(once order "单次顺序")
                                   (once shuffle "单次随机")
                                   (repeat order "循环顺序")
                                   (repeat shuffle "循环随机")])

(defvar dmp-player-continue-after-process-quit nil
  "如果为t, 在进程退出之后，重新启动一个播放器")

(defvar dmp-player-toggle-loop-status "单次顺序"
  "mode-line 展示的状态")

(defvar dmp-player-mode-line-song-name "-DMP-STOPPED-"
  "在所有mode-line中展示的歌曲元数据")

(put 'dmp-player-mode-line-song-name 'risky-local-variable t)

(defvar dmp-player-process nil
  "播放器进程")

(defvar dmp-player-mutex nil
  "保护播放器相关元数据的mutex, 注意：先hold dmp-player-mutex 再hold dmp-table-entries-mutex")

(defvar dmp-player-volume 50
  "播放器音量")  


(require 'vterm)

(define-derived-mode dmp-player-mode vterm-mode "DMP Player"
  "DMP 音乐播放器专属的只读终端主模式，继承自 vterm-mode。"
  
  ;; 强行隐藏光标和行号，让 Buffer 看起来像一个纯粹的 GUI 播放器面板
  (setq-local cursor-type nil)
  (when (fboundp 'display-line-numbers-mode)
    (display-line-numbers-mode -1))

  ;; 这些key绑定需要和播放器完全一致
  (define-key dmp-player-mode-map  "+"  'dmp-table-volume-up)
  (define-key dmp-player-mode-map  "-"  'dmp-table-volume-down)
  (define-key dmp-player-mode-map  ">"  'dmp-table-seek-forward)
  (define-key dmp-player-mode-map  "<"  'dmp-table-seek-backward)
  (define-key dmp-player-mode-map  "n"  'dmp-table-track-next)
  (define-key dmp-player-mode-map  (kbd "M-n")  'dmp-table-track-prev)
  (define-key dmp-player-mode-map  "q"  'dmp-table-stop)
  (define-key dmp-player-mode-map  "p"  'dmp-table-play-pause)
  
  (define-key dmp-player-mode-map  "t"  'dmp-table-toggle-loop-style)
  
  ;; 拦截任何来自 Emacs 的普通文本输入，防止键盘误触打乱 Python 的 ncurses 画布
  (setq-local vterm-keymap-exception-list nil)

  (setq mode-name '("DMP Player" (:eval (format " [%s]" dmp-player-mode-line-loop-status)))))


(defun dmp-player-play-pause ()
  "播放、暂停当前歌单，如果播放器没有启动，则启动之，否则暂停"
  (if dmp-player-process
      (progn
        (if (eq dmp-player-status 'playing)
            (progn
              (setq dmp-player-status 'paused)
              (dmp-player-update-mode-line 'paused nil))
          (progn
            (setq dmp-player-status 'playing)
            (dmp-player-update-mode-line 'playing (dmp-player-current-song))))
        (process-send-string dmp-player-process "p"))
    (let ((id (dmp-player-current-song)))
      (when id
        (setq dmp-player-status 'playing)
        (setq dmp-player-continue-after-process-quit t)
        (setq dmp-player-process (dmp-player-process-spawn id dmp-player-volume))))
    ))

(defun dmp-player-stop ()
  "停止播放，发送Q命令"
  (with-mutex dmp-player-mutex
    (when dmp-player-process
      (setq dmp-player-continue-after-process-quit nil)
      (process-send-string dmp-player-process "q")))
    ;；等待完全退出
  (let ((buffer (get-buffer dmp-player-buffer-name)))
    (when buffer
      (while (buffer-live-p buffer)
        (sit-for 0.05)))))
 

(defun dmp-player-toggle-loop-style ()
  "切换循环方式"
  (setq dmp-player-loop-style-index
        (% (+ 1 dmp-player-loop-style-index)
           (length dmp-player-loop-style)))
  (setq dmp-player-mode-line-loop-status
        (nth 2 (aref dmp-player-loop-style dmp-player-loop-style-index)))
  (dmp-log-debug "loop style: %s" dmp-player-mode-line-loop-status)
  (force-mode-line-update))

(defun dmp-player-volume-up ()
  "提高音量，发送+命令"
  (when dmp-player-process
    (setq dmp-player-volume (+ dmp-player-volume 5))
    (when (>= dmp-player-volume 100 )
      (setq dmp-player-volume 100))
    (process-send-string dmp-player-process "+")))

(defun dmp-player-volume-down ()
  "降低音量，发送-命令"
  (when dmp-player-process
    (setq dmp-player-volume (- dmp-player-volume 5))
    (when (<= dmp-player-volume 0 )
      (setq dmp-player-volume 0))    
    (process-send-string dmp-player-process "-")))


(defun dmp-player-track-prev()
  "上一首歌"
  (dmp-player-stop)
  (let ((prev-song (dmp-player-prev-song)))
    (dmp-log-debug "prev-song %s" prev-song)
    (if prev-song
        (dmp-player-play-pause)
      (message "Already first song!"))))

(defun dmp-player-track-next()
  "下一首歌"
  (dmp-player-stop)
  (let ((next-song (dmp-player-next-song)))
    (dmp-log-debug "next-song %s" next-song)
    (if next-song
        (dmp-player-play-pause)
      (message "Already last song!"))))


(defun dmp-player-seek-forward ()
  "快进"
  (with-mutex dmp-player-mutex
    (when dmp-player-process
      (process-send-string dmp-player-process ">"))))


(defun dmp-player-seek-backward ()
  "回退"
  (with-mutex dmp-player-mutex
    (when dmp-player-process
      (process-send-string dmp-player-process "<"))))


(defun dmp-player-mark-play (id &optional set-mark)
  "设置或者清除=>标记"
  (let ((entry (assoc id dmp-table-entries-alist)))
    (when entry
      (if set-mark
          (dmp-table-set-entry-play-flag entry)
        (dmp-table-clear-entry-play-flag entry))
      (dmp-table-update-objects (list id))
      (when set-mark
        (dmp-table-goto-object id)))))

(defun dmp-player-update-mode-line (status target)
  "更新mode-line上的歌曲信息, 注意会影响到所有buffer"
  (cond
   ((eq status 'stopped)
    (setq dmp-player-mode-line-song-name "--DMP-STOPPED--"))
   ((eq status 'paused)
    (setq dmp-player-mode-line-song-name "--DMP-PAUSED--"))
   ((eq status 'playing)
    (when target
        (let* ((entry (assoc target dmp-table-entries-alist)))
          (if entry
              (let* ((data (cadr entry))
                     (info_good (aref data 11))
                     (title (aref data 3))
                     (author (aref data 4))
                     (album (aref data 5)))
                (if info_good
                    (setq dmp-player-mode-line-song-name (format "--DMP-PLAYING [%s][%s][%s]--" title author album))
                  (setq dmp-player-mode-line-song-name "--DMP-PLAYING [??][??][??]--")))
            (setq dmp-player-mode-line-song-name "--DMP-PLAYING [??][??][??]--"))))))
  (force-mode-line-update t))

(defun dmp-player-process-quit (process event)
  "播放器进程退出"
  (let* ((player-buffer (process-buffer process))
         (win (get-buffer-window player-buffer))
         (target (dmp-process-get process "target"))
         (exit-status (process-status process))
         (exit-code (process-exit-status process)))
    (with-mutex dmp-player-mutex
      (with-mutex dmp-table-entries-mutex
        (dmp-log-info "player process quit reason '%s' of code %d"
                      exit-status
                      exit-code)

        (dmp-player-mark-play target)
        (setq dmp-player-status 'stopped)
        (dmp-player-update-mode-line 'stopped nil)
        
        (when win
          ;; 如果窗口正显示在底边栏，安全地将其销毁，顶端窗口绝对不会受影响
          (quit-window nil win))
        (kill-buffer player-buffer))
      
      (setq dmp-player-process nil))
    (if (and dmp-player-continue-after-process-quit (eq 'exit exit-status) (equal 0 exit-code))
      (let ((next-song (dmp-player-next-song)))
        (when next-song
          (setq dmp-player-process (dmp-player-process-spawn next-song dmp-player-volume))))
      (progn
        (when (eq 'signal exit-status)
          (dmp-log-warn "player killed by signal %d" exit-code))
        (when  (and (eq 'exit exit-status) (not (equal 0 exit-code)))
          (dmp-log-warn "player exit abnormal %d" exit-code))))))

(defun dmp-player-process-spawn (song-path &optional volume)
  "在专属的 dmp-player-mode 缓冲区中启动紧凑型 ncurses 播放器。"
  (let* ((vol (or volume 50))
         (player-buffer (get-buffer-create dmp-player-buffer-name))
         (vterm-shell (format "%s play -w -v %d  %s  %s" ;; 覆盖vterm-shell 的定义
                              (expand-file-name dmp-info-program-path)
                              vol
                              (if dmp-info-cache-directory
                                  (format " -c %s "  (shell-quote-argument (expand-file-name dmp-info-cache-directory)))
                                "")
                              (shell-quote-argument (expand-file-name song-path))))
         (vterm-kill-buffer-on-exit nil)
         (process (get-buffer-process player-buffer)))

    (with-current-buffer player-buffer
      (unless (eq major-mode 'dmp-player-mode)
        (dmp-player-mode)
        (setq process (get-buffer-process player-buffer))
        (set-process-sentinel process 'dmp-player-process-quit)
        (setq-local kill-buffer-hook nil)
        (with-mutex dmp-table-entries-mutex ;; 设置=>标记
          (dmp-player-mark-play song-path t)
          (setq dmp-player-status 'playing)
          (dmp-player-update-mode-line 'playing song-path))
        (dmp-process-set process "target" song-path)
        (process-send-string process "START\n")
        ;; 只有当主窗口可见的时候，才跳出播放器窗口
        (when (get-buffer-window dmp-table-buffer-name 'visible)
          (display-buffer-in-side-window player-buffer '((side . bottom) (window-height . 15) (slot . 0))))))
    process))

(defun dmp-player-init ()
  "player初始化"
  (unless dmp-player-mutex
    (setq dmp-player-mutex (make-mutex "dmp-player-mutex")))
  (setq dmp-player-process nil)
  (setq dmp-player-current 0)
  (setq dmp-player-last-song (alist-get 'player-last-song dmp-config-alist))
  (setq dmp-player-volume (alist-get 'player-volume dmp-config-alist))
  (setq dmp-player-loop-style-index (alist-get 'player-loop-style dmp-config-alist))
  (setq dmp-player-mode-line-loop-status
        (nth 2 (aref dmp-player-loop-style dmp-player-loop-style-index)))
  (setq dmp-player-continue-after-process-quit nil)
  ;; 保证始终是小窗
  (add-to-list 'display-buffer-alist
             '((major-mode . dmp-player-mode)
               (display-buffer-in-side-window)
               (side . bottom)
               (window-height . 15)
               (slot . 0)))
  ;; 给所有buffer添加mode-line
  (setq-default mode-line-format
                (append mode-line-format '(dmp-player-mode-line-song-name)))
  (force-mode-line-update t))


(defun dmp-player-cleanup ()
  "player清除"
  (dmp-player-stop)
  (setq dmp-player-current 0)
  (setq dmp-player-process nil)
  (setq dmp-player-continue-after-process-quit nil)
  (setq dmp-player-vector nil)
  (setq dmp-player-mutex nil)
  (setq display-buffer-alist (delete '((major-mode . dmp-player-mode)
                                       (display-buffer-in-side-window)
                                       (side . bottom)
                                       (window-height . 15)
                                       (slot . 0))
                                     display-buffer-alist))
  (setq-default mode-line-format
        (remove 'dmp-player-mode-line-song-name mode-line-format))
  (force-mode-line-update))

(defun dmp-player-set-playlist (play-list)
  "设置歌单"
  (when play-list
    (with-mutex dmp-player-mutex
      (let ((is-order (cadr (aref dmp-player-loop-style dmp-player-loop-style-index)) )
            (current-song (or dmp-player-last-song  (dmp-player-current-song))))
        (when dmp-player-last-song
          (setq dmp-player-last-song nil))
        (setq dmp-player-vector (vconcat  (mapcar 'car play-list)))
        (when (eq is-order 'shuffle)
          (setq dmp-player-vector (sort (copy-sequence dmp-player-vector)
                                        (lambda (_a _b) (zerop (random 2))))))
        ;; 让歌曲播放顺序符合直觉：在歌单前增加歌曲，不应改变当前的播放顺序
        (setq dmp-player-current (dmp-player-song-to-index current-song))
        (dmp-log-info "dmp-player-set-playlist [%d/%d] %s current song %s"
                      dmp-player-current (length dmp-player-vector) dmp-player-vector current-song)))))

  
(defun dmp-player-play-oneshot (id)
  "停止歌单，播放特定乐曲，如果在P项目上单次播放，就把所在P项目设为当前song, 实现了快速回绕歌单"
  (dmp-log-info "dmp-player-play-oneshot %s" id)
  (dmp-player-stop)
  (with-mutex dmp-player-mutex
    ;; 如果在P项目上单次播放，就把所在P项目设为当前song, 实现了快速回绕歌单
    (when (seq-position dmp-player-vector id)
      (setq dmp-player-current (dmp-player-song-to-index id)))
    (setq dmp-player-process (dmp-player-process-spawn id dmp-player-volume))))

(defun dmp-player-get-volume ()
  "返回volume"
  dmp-player-volume)

(defun dmp-player-current-song ()
  "返回当前歌单的当前歌曲，歌单为空则返回nil"
  (when (and (> (length dmp-player-vector) 0)
           (< dmp-player-current (length dmp-player-vector)))
      (aref dmp-player-vector dmp-player-current)))

(defun dmp-player-prev-song ()
  "返回当前歌单上一首歌曲，歌单为空，或者在非循环模式下到了头，则返回nil
   该函数同时设置dmp-player-current"
  (when (> (length dmp-player-vector) 0)
    (let ((is-repeat  (car (aref dmp-player-loop-style dmp-player-loop-style-index)) ))
      (if (eq 'repeat is-repeat)
          (progn
            (setq dmp-player-current
                  (% (+ (- (length  dmp-player-vector) 1) dmp-player-current)
                     (length dmp-player-vector)))
            (aref dmp-player-vector dmp-player-current))
        (when (>= dmp-player-current 1)
          (setq dmp-player-current (- dmp-player-current 1))
          (aref dmp-player-vector dmp-player-current))))))

(defun dmp-player-next-song ()
  "返回当前歌单下一首歌曲，歌单为空，或者在非循环模式下到了结尾，则返回nil
   该函数同时设置dmp-player-current"
  (when (> (length dmp-player-vector) 0)
    (let ((is-repeat  (car (aref dmp-player-loop-style dmp-player-loop-style-index)) ))
      (if (eq 'repeat is-repeat)
          (progn
            (setq dmp-player-current
                  (% (+ 1 dmp-player-current) (length dmp-player-vector)))
            (aref dmp-player-vector dmp-player-current))
        (when (< dmp-player-current (- (length dmp-player-vector) 1))
          (setq dmp-player-current (+ dmp-player-current 1))
          (aref dmp-player-vector dmp-player-current))))))

(defun dmp-player-song-to-index (song)
  "返回song 在歌单中的下标，如果歌单为空，找不到，则返回0"
  (let ((ret))
    (setq ret (seq-position dmp-player-vector song))
    (unless ret
      (setq ret 0))
    ret))

(defun dmp-player-get-loop-style ()
  "获取循环模式"
  dmp-player-loop-style-index)

(provide 'dmp-player)
