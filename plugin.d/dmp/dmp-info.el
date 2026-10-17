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

(defun dmp-info-update-target (success target &optional jason)
  (with-mutex dmp-table-entries-mutex
    (if success
        (progn ;; 根据jason 更新元数据
          
          )
      (progn ;; 标记为坏状态
        (dmp-table-clear-entry-U-mark target)
        (dmp-table-set-entry-B-mark target)))
    ;; 有可能已经被删掉了
    (when (assoc (car target) dmp-table-entries-alist 'string=)
      (dmp-table-update-objects (list (car target))))))


(defun dmp-info-process-sentinel (proc event)
  "更新进程的sentinel"
  (let  ((proc-status (process-status proc))
         (proc-exit-code (process-exit-status proc))
         (proc-output (dmp-process-get proc 'output))
         (target  (dmp-process-get proc 'target)))

    (cond
     ((or (eq proc-status 'run) (eq proc-status 'stop))
      (dmp-log-warn "info process still running or stopped, kill it")
      (kill-process proc)
      (dmp-info-update-target nil target)
     ((eq proc-status 'signal)
      (dmp-log-warn "info process killed with %d" proc-exit-code)
      (dmp-info-update-target nil target)
     ((eq proc-status 'exit)
      (dmp-log-debug "info process exited with %d" proc-exit-code)
      (if (= 0 proc-exit-code)
          (progn
            (setq dmp-info-update-proces nil)
            (dmp-info-update-target t target proc-output)
            (dmp-info-start-update-process)))))))

(defun dmp-info-process-filter (proc string)
  "更新进程的filter"
  (let ((proc-output (dmp-process-get proc 'output)))
    (setq proc-output (concat proc-output string))
    (dmp-process-set proc 'output proc-output)))


(defun dmp-info-start-update-process-internal (target)
  "启动更新进程，如果成功返回process ，失败返回nil"
  nil)

(defun dmp-info-start-update-process()
  "尝试启动更新进程：尝试启动多个进程直到到达最大并发，
   并加入dmp-info-update-process-alist, 如果超过最大并发数，则直接返回
   如果成功启动进程，将对应的条目标记为U, 启动失败则直接跳过
   持有mutex的顺序：先dmp-table-entries-mutex后dmp-info-update-process-mutex"
  (let ((process) (target))
    (with-mutex dmp-table-entries-mutex
      (catch 'break-tag
        (dolist (entry dmp-table-entries-alist)
          (when (dmp-table-entry-filter-u-mark entry)
            (setq target entry)
            (throw 'break-tag 0)))))
    (condition-case err
        (if target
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
                (dmp-log-info "start info process on %s ok" (car target))
                (dmp-process-set process 'target target)
                (setq dmp-info-update-proces process)
                (process-send-string process "START\n")
                (process-send-eof process)))
          (progn (dmp-log-info "update complete!")
                 (setq dmp-info-update-output nil)
                 (setq dmp-info-update-process nil)))
      (t (progn
           (dmp-log-warn "start info process on %s failed %s"
                         (car target) (error-message-string err))
           (dmp-info-update-target nil target))))))
             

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
      (dmp-table-update-objects udpate-list))
    (dmp-info-start-update-process)))

(defun dmp-info-start-oneshot (id)
  "启动单次更新，总是强制更新"
  nil)

(provide 'dmp-info)
