;; -*- lexical-binding: t; -*-
;; DMP 歌曲元数据更新模块

(require 'dmp-msg)
(require 'dmp-lisp)
(require 'cl-lib)

(defvar dmp-info-program-path "~/.emacs.d/plugin.d/dmp/bin/dmp-play"
  "dmp-info的路径")

(defvar dmp-info-delay-sec 1
  "更新间隔时间，防止占用太多CPU")

(defvar dmp-info-max-proc-cnt 5
  "更新的最大并发")

(defvar dmp-info-update-process-alist nil
  "更新进程的列表")

(defvar dmp-info-update-process-mutex nil
  "保护dmp-info-update-process-alist的mutex")

(defvar dmp-info-cache-directory "~/.emacs.d/dmp/cache"
  "频谱数据cache，如果设置为nil, 则更新元数据时不预先生成频谱cache, 同时播放器也不会预先加载")

(defun dmp-info-init()
  "info模块初始化"
  (unless dmp-info-update-process-mutex
    (setq dmp-info-update-process-mutex (make-mutex "dmp-info-update-process-mutex"))))

(defun dmp-info-cleanup()
  "info模块清除"
  (dmp-info-cancel-all)
  (setq  dmp-info-update-process-mutex nil))

(defun dmp-info-set-target-info (target parsed-object)
  (let ((data (cadr target)))
    (setf (aref data 2) (alist-get 'type parsed-object))
    (setf (aref data 3) (alist-get 'title parsed-object))
    (setf (aref data 4) (alist-get 'author parsed-object))
    (setf (aref data 5) (alist-get 'album parsed-object))
    (setf (aref data 6) (alist-get 'disc parsed-object))
    (setf (aref data 7) (alist-get 'track parsed-object))
    (setf (aref data 8) (alist-get 'year parsed-object))
    (setf (aref data 9) (alist-get 'genre parsed-object))
    (setf (aref data 10) (alist-get 'duration parsed-object))
    (setf (aref data 11) t) ;; info-good
    )
  (dmp-table-clear-entry-B-mark target))


(defun dmp-info-update-target (status target &optional output)
  "更新target状态：canceled:清除U, failed: U->B, success: 更新元数据并清除U
   注意：该函数无锁调用"
  (let* ((id (car target)) (data (cadr target))
         (parsed-object))
    (if (assoc id dmp-table-entries-alist 'string=)
        (progn
          (when (eq status 'success)
            (condition-case err
                (setq parsed-object (json-parse-string output :object-type 'alist))
              (error (dmp-log-warn "parse output failed %s %s" output (error-message-string err)))))
          (cond
           ((eq status 'canceled)
            (dmp-table-clear-entry-U-mark target))
           ((or (eq status 'failed) (not parsed-object))
            (dmp-table-trans-entry-U-B-mark target))
           ((and (eq status 'success) parsed-object)
            (dmp-table-clear-entry-U-mark target)
            (dmp-info-set-target-info target parsed-object)
            ))
          (dmp-table-update-objects (list id)))
      (dmp-log-warn "target already deleted %s" id))))
  

(defun dmp-info-process-sentinel (proc event)
  "更新进程的sentinel"
  (let  ((proc-quit t)(proc-restart nil)
         (proc-status (process-status proc))
         (proc-exit-code (process-exit-status proc))
         (proc-output (dmp-process-get proc "output"))
         (target  (dmp-process-get proc "target"))
         (stderr-buffer (dmp-process-get proc "stderr"))
         (stderr-string))
    (with-mutex dmp-table-entries-mutex
      (with-mutex dmp-info-update-process-mutex
        (cond
         ((or (eq proc-status 'run) (eq proc-status 'stop))
          (dmp-log-warn "info process still running or stopped")
          (setq proc-quit nil))
         ((eq proc-status 'signal)
          (dmp-log-warn "info process killed with %d" proc-exit-code)
          (dmp-info-update-target 'canceled target))
         ((eq proc-status 'exit)
          (dmp-log-info "info process exited with %d stdout:\n%s" proc-exit-code proc-output)
          (if (= 0 proc-exit-code)
              (dmp-info-update-target 'success target proc-output)
            (dmp-info-update-target 'failed target proc-output))
          (setq proc-restart t)))
        (when proc-quit ;; 从进程列表中删除
          (when (buffer-live-p stderr-buffer)
            (with-current-buffer stderr-buffer
              (setq stderr-string (buffer-string)))
            ;; 这个时候可能报告：
            ;; Buffer " *dmp-info-stderr*-343571" has a running process; kill it? (y or n)
            ;; 用这种恶心方法规避
            (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                      ((symbol-function 'y-or-no-p) (lambda (&rest _) t)))
              (kill-buffer stderr-buffer))
            (when (> (length stderr-string) 0)
              (dmp-log-warn "stderr on target %s:\n%s" (car target) stderr-string)))
          (setq dmp-info-update-process-alist
                (assoc-delete-all proc dmp-info-update-process-alist)))))
  ;; 尝试再次启动进程
    (when proc-restart
      (dmp-info-start-update-process))))
               

(defun dmp-info-process-filter (proc string)
  "更新进程的output"
  (let ((proc-output (dmp-process-get proc "output")))
    (setq proc-output (concat proc-output string))
    (dmp-process-set proc "output" proc-output)))


(defun dmp-info-start-update-process-internal (target)
  "启动更新进程，如果成功返回process ，失败返回nil
   查找u标记的条目"
  (let ((process)
        (stderr-buffer (generate-new-buffer " *dmp-info-stderr*")))
    (condition-case err
        (progn
          (setq process (make-process
                         :name "dmp-info"
                         :buffer nil
                         :stderr stderr-buffer
                         :command
                         (append
                          (append
                           (list
                            (expand-file-name dmp-info-program-path)
                            "info"
                            "-w"
                            "-n"
                            (format "%d" dmp-info-delay-sec))
                           (when dmp-info-cache-directory
                             (list "-c" (expand-file-name dmp-info-cache-directory))))
                              (list
                               (expand-file-name (car target))))
                         :connection-type 'pipe
                         :sentinel 'dmp-info-process-sentinel
                         :filter   'dmp-info-process-filter))
          (when process
            (dmp-process-set process "target" target)
            (dmp-process-set process "output" nil)
            (dmp-process-set process "stderr" stderr-buffer)
            (process-send-string process "START\n")
            (process-send-eof process)))
      (error (progn
               (setq process nil)
               (kill-buffer stderr-buffer)
               (dmp-log-warn "start info process on %s failed %s"
                             (car target) (error-message-string err)))))
    process))


(defun dmp-info-start-update-process()
  "尝试启动更新进程：尝试启动多个进程直到到达最大并发，
   并加入dmp-info-update-process-alist, 如果超过最大并发数，则直接返回
   启动失败则标记为B
   持有mutex的顺序：先dmp-table-entries-mutex后dmp-info-update-process-mutex"
  (let ((process) (target))
    (with-mutex dmp-table-entries-mutex
      (with-mutex dmp-info-update-process-mutex
        ;; 计算需要启动多少个进程
        (dotimes (i (- dmp-info-max-proc-cnt (length dmp-info-update-process-alist)))
          ;;找到一个u标记的条目
          (setq target (seq-find #'dmp-table-entry-filter-u-mark dmp-table-entries-alist))
          (if target
              (progn
                ;; 启动进程
                (setq process (dmp-info-start-update-process-internal target))
                ;; 标记条目为U
                (dmp-table-trans-entry-u-U-mark target)
                (dmp-table-update-objects (list (car target)))
                (if process
                    (progn
                      (dmp-log-info "start info process on %s ok" (car target))
                      (setq dmp-info-update-process-alist (append ;;添加进程列表
                                                           dmp-info-update-process-alist
                                                           (list (cons process (car target))))))                
                  (progn
                    (dmp-log-warn "skip %s due failed of starting process" (car target))
                    (dmp-info-update-target 'failed target))))
            (progn
              (message "All entries have been updated!")
              (dmp-log-info "batch update job done"))))))))

(defun dmp-info-stop-update-process()
  "杀死更新进程"
  (with-mutex dmp-info-update-process-mutex
    (dolist (item dmp-info-update-process-alist)
      (message "will kill process %s" (car item))
      (kill-process (car item))))
  ;; 等待所有进程退出
  (let ((wait-cnt 0))
    (while (and dmp-info-update-process-alist (< wait-cnt 5))
      (sit-for 0.05)
      (setq wait-cnt (1+ wait-cnt)))))

(defun dmp-info-cancel-all ()
  "杀死所有更新info的进程，等待所有进程退出，取消所有u/U标记"
  (let ((update-list))
    (dmp-info-stop-update-process)
    (with-mutex dmp-table-entries-mutex
      (setq update-list
            (seq-uniq
             (append
              (seq-keep 'dmp-table-trans-entry-u-U-mark dmp-table-entries-alist)
              (seq-keep 'dmp-table-clear-entry-U-mark dmp-table-entries-alist))))
      (dmp-table-update-objects update-list))))


(defun dmp-info-start-batch(&optional force)
  "对待更新条目做u标记，启动批量更新，如果force为nil，对于元数据有效的条目，跳过"
  (dmp-log-info "dmp-info-start-batch force = %s" force)
  ;; 标注U
  (let ((update-list))
    (with-mutex dmp-table-entries-mutex
      (if force
          (setq update-list (seq-keep 'dmp-table-set-entry-u-mark
                                      dmp-table-entries-alist))
        (setq update-list (seq-keep 'dmp-table-set-entry-u-mark-if-not-valid
                                    dmp-table-entries-alist)))
      (message "Send %d item to update list" (length update-list))
      (dmp-table-update-objects update-list))
    (dmp-info-start-update-process)))

(defun dmp-info-call-process (target)
  "同步执行进程，立刻将 stdout 和 stderr 捕获到不同的变量中。"
  (let ((stdout-buffer (generate-new-buffer " *dmp-info-stdout*"))
        (stderr-temp-file (make-temp-file "/tmp/dmp-info-stderr-"))
        (final-stdout nil)
        (final-stderr nil)
        (exit-code)
        (cmd-args))

    (if dmp-info-cache-directory
        (setq cmd-args (list "info" "-c" (expand-file-name dmp-info-cache-directory) (expand-file-name target)))
      (setq cmd-args (list "info" (expand-file-name target))))

    (setq exit-code (apply #'call-process 
         (expand-file-name dmp-info-program-path) 
         nil 
         (list stdout-buffer stderr-temp-file) 
         nil 
         cmd-args))
    
    ;; 立刻从两个隐藏 buffer 中提取文本到变量
    (with-current-buffer stdout-buffer
      (setq final-stdout (buffer-string)))

    ;; 顺手清理干净 buffer
    (kill-buffer stdout-buffer)

    (when (file-exists-p stderr-temp-file)
    (setq final-stderr
          (with-temp-buffer
            (insert-file-contents stderr-temp-file)
            (buffer-string)))
    ;; 处理完后立刻彻底将临时物理文件抹除，不留任何磁盘垃圾
    (delete-file stderr-temp-file))    
    
    
    ;; 返回一个包含两者的列表或关联列表
    (list exit-code final-stdout final-stderr)))

(defun dmp-info-start-oneshot (id)
  "启动单次更新，总是强制更新"
  (let ((output) (target))
    (with-mutex dmp-table-entries-mutex
      (setq target (assoc id dmp-table-entries-alist 'string=))
      (if (or (not target) (dmp-table-entry-filter-U-mark target)
              (dmp-table-entry-filter-u-mark target))
          (dmp-log-warn "can not update %s, deleted or in update list" id)
        (progn
          (dmp-table-set-entry-u-mark target)
          (dmp-table-trans-entry-u-U-mark target)
          (condition-case err
              (setq output (dmp-info-call-process id))
            (error (dmp-log-warn "start info process on %s failed %s"
                                 id (error-message-string err))))
          (dmp-log-info "info process exited with %d stdout:\n%s" (car output) (nth 1 output))
          (when (> (length (nth 2 output) ) 0)
            (dmp-log-warn "stderr on target %s:\n%s" id (nth 2 output))
          (if (equal 0 (car output))
              (dmp-info-update-target 'success target (nth 1 output))
            (dmp-info-update-target 'failed target))))))))

(provide 'dmp-info)


