;; -*- lexical-binding: t; -*-
;; DMP 歌曲元数据更新模块

(require 'dmp-msg)
(require 'dmp-lisp)

(defvar dmp-info-program-path "~/.emacs.d/plugin.d/dmp/bin/dmp-info"
  "dmp-info的路径")

(defvar dmp-info-delay-sec 1
  "更新间隔时间，防止占用太多CPU")

(defvar dmp-info-max-proc-cnt 5
  "更新的最大并发")

(defvar dmp-info-update-process-alist nil
  "更新进程的列表")

(defvar dmp-info-update-process-mutex nil
  "保护dmp-info-update-process-alist的mutex")

(defun dmp-info-init()
  "info模块初始化"
  (unless dmp-info-update-process-mutex
    (setq dmp-info-update-process-mutex (make-mutex "dmp-info-update-process-mutex"))))

(defun dmp-info-cleanup()
  "info模块清除"
  (dmp-info-cancel-all)
  (setq  dmp-info-update-process-mutex nil))

(defun dmp-info-set-target-info (target parsed-object)
  (let (data (cadr target))
    (setf (aref data 2) (assoc 'type parsed-object))
    (setf (aref data 3) (assoc 'title parsed-object))
    (setf (aref data 4) (assoc 'author parsed-object))
    (setf (aref data 5) (assoc 'album parsed-object))
    (setf (aref data 6) (assoc 'disc parsed-object))
    (setf (aref data 7) (assoc 'track parsed-object))
    (setf (aref data 8) (assoc 'year parsed-object))
    (setf (aref data 9) (assoc 'genre parsed-object))
    (setf (aref data 10) (assoc 'duration parsed-object))
    (setf (aref data 11) t) ;; info-good
    ))

(defun dmp-info-update-target (status target &optional output)
  "更新target状态：canceled:清除U, failed: U->B, success: 更新元数据并清除U
   注意：该函数无锁调用"
  (let* ((id (car target)) (data (cadr target))
         (parsed-object))
    (if (assoc id dmp-table-entries-alist 'string=)
        (progn
          (condition-case err
              (setq parsed-object (json-parse-string output :object-type 'alist))
            (error (dmp-log-warn "parse output failed %s %s" output (error-message-string err))))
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
  (with-mutex dmp-table-entries-mutex
    (with-mutex dmp-info-update-process-mutex
      (let  ((proc-quit t)(proc-restart nil)
             (proc-status (process-status proc))
             (proc-exit-code (process-exit-status proc))
             (proc-output (dmp-process-get proc 'output))
             (target  (dmp-process-get proc 'target)))

        (cond
         ((or (eq proc-status 'run) (eq proc-status 'stop))
          (dmp-log-warn "info process still running or stopped")
          (setq proc-quit nil))
         ((eq proc-status 'signal)
          (dmp-log-warn "info process killed with %d" proc-exit-code)
          (dmp-info-update-target 'canceled target))
         ((eq proc-status 'exit)
          (dmp-log-info "info process exited with %d output %s" proc-exit-code proc-output)
          (if (= 0 proc-exit-code)
              (dmp-info-update-target 'success target proc-output)
            (dmp-info-update-target 'failed target proc-output))))
        (when proc-quit ;; 从进程列表中删除
          (setq dmp-info-update-process-alist
                (assoc-delete-all proc dmp-info-update-process-alist))))))
  ;; 尝试再次启动进程
  (dmp-info-start-update-process))
               

(defun dmp-info-process-filter (proc string)
  "更新进程的output"
  (let ((proc-output (dmp-process-get proc 'output)))
    (setq proc-output (concat proc-output string))
    (dmp-process-set proc 'output proc-output)))


(defun dmp-info-start-update-process-internal (target)
  "启动更新进程，如果成功返回process ，失败返回nil
   查找u标记的条目"
  (let ((process))
    (condition-case err
        (progn
          (setq process (make-process
                         :name "dmp-info"
                         :buffer nil
                         :command (format "%s -w -n %d %s"
                                          dmp-info-program-path
                                          dmp-info-delay-sec
                                          (car target))
                         :connection-type 'pipe
                         :sentinel 'dmp-info-process-sentinel
                         :filter   'dmp-info-process-filter))
          (when process
            (dmp-process-set process 'target target)
            (process-send-string process "START\n")
            (process-send-eof process)))
      (error (progn
           (setq process nil)
           (dmp-log-warn "start info process on %s failed %s"
                         (car target) (error-message-string err))))))
  process)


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
          (catch 'break-tag
            (dolist (entry dmp-table-entries-alist)
              (when (dmp-table-entry-filter-u-mark entry)
                (setq target entry)
                (throw 'break-tag 0))))
          ;; 启动进程
          (setq process (dmp-info-start-update-process-internal target))
          ;; 标记条目为U
          (dmp-table-trans-entry-u-U-mark target)
          (dmp-table-update-object (list car target))
          (if process
              (progn
                (dmp-log-info "start info process on %s ok" (car target))
                (setq dmp-info-update-process-alist (append ;;添加进程列表
                                                     dmp-info-update-process-alist
                                                     (list (cons process (car target))))))                
            (progn
              (dmp-log-warn "skip %s due failed of starting process" (car target))
              (dmp-info-update-target 'failed target))))))))

(defun dmp-info-stop-update-process()
  "杀死更新进程"
  nil)

(defun dmp-info-cancel-all ()
  "杀死所有更新info的进程，等待所有进程退出，取消所有u/U标记"
  nil)

(defun dmp-info-start-batch(&optional force)
  "对待更新条目做u标记，启动批量更新，如果force为nil，对于元数据有效的条目，跳过"
  ;; 标注U
  (let ((update-list))
    (with-mutex dmp-table-entries-mutex
      (if force
          (setq update-list (seq-keep 'dmp-table-set-entry-u-mark
                                      dmp-table-entries-alist))
        (setq update-list (seq-keep 'dmp-table-set-entry-u-mark-if-not-valid
                                    dmp-table-entries-alist)))
      (dmp-table-update-objects update-list))
    (dmp-info-start-update-process)))

(defun dmp-info-start-oneshot (id)
  "启动单次更新，总是强制更新"
  (let ((output) (target))
    (with-mutex dmp-table-entries-mutex
      (setq target (assoc id dmp-table-entries-alist 'string))
      (if (or (not target) (dmp-table-entry-filter-U-mark target)
              (dmp-table-entry-filter-u-mark target))
          (dmp-log-warn "can not update %s, deleted or in update list" id)
        (progn
          (dmp-table-set-entry-u-mark target)
          (dmp-table-trans-entry-u-U-mark target)
          (condition-case err
              (setq output (shell-command-to-string (format "%s %s" dmp-info-program-path id)))
            (error (dmp-log-warn "start info process on %s failed %s"
                                 id (error-message-string err))))
          (if output
              (dmp-info-update-target 'success target output)
            (dmp-info-update-target 'failed  target)))))))

(provide 'dmp-info)
