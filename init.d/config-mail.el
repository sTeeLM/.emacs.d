;; -*- lexical-binding: t; -*-
;; 设置 Mew
(autoload 'mew "mew" nil t)
(autoload 'mew-send "mew" nil t)

;; 添加可执行文件路径（mewdecode等等）
(add-to-list 'exec-path "~/.emacs.d/plugin.d/mew-bin")

(add-to-list 'load-path "~/.emacs.d/plugin.d/mew-mbox")
(require 'mew-mbox)
(setq mew-mbox-max-level 3)
(setq mew-mbox-imap-update-interval 300) 
(setq mew-mbox-imap-checker-proc "~/.emacs.d/plugin.d/mew-mbox/bin/imapcheck")

;; 这些可以用f键隐藏
(setq mew-mbox-filter-regex-list ;;这几个mbox一般不需要看
      '("^%inbox$" "^%Trash$" "^%Sent$" "^%Drafts$" "^%Junk$"))
(setq mew-mbox-filter-name-do t)
(setq mew-mbox-filter-zero-do t)

;; 这些永远不显示在邮箱列表里，也不去探测
(setq mew-mbox-imap-exclude-list
      '(
        "^%queue"
        "^%Notes"  ;; 备忘录
        "^%External/$" ;; 这个是空目录
        "^%MailList/$" ;; 空目录
        "^%Archive"    ;; 归档目录
        ))

;; 邮件到来的时候播放声音
;;(defun play-new-mail-sound ()
;;  (make-process :name "play-new-mail-sound"
;;                :command (list "/bin/sh" "-c" "afplay ~/.emacs.d/plugin.d/mew-mbox/etc/newmail.wav")))

(defun play-new-mail-sound ()
  (message "New mail sound!"))

(setq mew-mbox-biff-new-mail-sound-fun 'play-new-mail-sound)

;;让mew执行之后打开mew-mbox提供的邮箱列表
(defun mew-after-hook (x)
  (message "Opening Mew Mail Box...")
  (mew-mbox-open-buffer))

(advice-add 'mew :after #'mew-after-hook)


;; Optional setup (Read Mail menu for Emacs 21):
(if (boundp 'read-mail-command)
    (setq read-mail-command 'mew))

;; Optional setup (e.g. C-xm for sending a message):
(autoload 'mew-user-agent-compose "mew" nil t)
(if (boundp 'mail-user-agent)
    (setq mail-user-agent 'mew-user-agent))
(if (fboundp 'define-mail-user-agent)
    (define-mail-user-agent
      'mew-user-agent
      'mew-user-agent-compose
      'mew-draft-send-message
      'mew-draft-kill
      'mew-send-hook))

;; 下面的图标路径和安装路径有关，具体请看Mew的安装过程
(setq mew-icon-directory (mew-which-mew-etc))

;; 不用频繁输入密码
(setq mew-use-cached-passwd t)
(setq mew-passwd-timer-unit (* 24 60)) ; 这个单位是分钟，1天
(setq mew-passwd-lifetime 100) ; 100天
(setq mew-passwd-reset-timer t)

;; 支持multi-part 邮件
(setq mew-use-alternative t)

;; 邮件大小限制，超过这个大小不自动分析
;; 需要‘.’才正确显示
(setq mew-file-max-size 1000000)

;; 邮件头最大长度
(setq mew-header-max-length 200)

;; 未读标记
(setq mew-use-unread-mark t)
;; 在所有邮箱中打开未读标记
(setq mew-unread-mark-list '((t t)))

;; Mew 默认展示邮件发送的当地时间
;; 我们需要知道对应的本地时间
;; 因为我订阅了一大堆新闻，我需要知道这些
;; 邮件发出的时候，我的本地时间是什么时候

(defun mew-summary-form-local-clock ()
  "A function to return a message local-clock"
  (let ((s (MEW-DATE)))
    (if (or (string= s "")
	    (not (string-match mew-time-rfc-regex s)))
	(setq s (mew-time-ctz-to-rfc
		 (mew-file-get-time (mew-expand-msg (MEW-FLD) (MEW-NUM))))))
    (if (string-match mew-time-rfc-regex s)
        (format-time-string "(%z) %Y/%m/%d %H:%M:%S"
                            (encode-time
                             (parse-time-string s)))
      "UNKNOWN")))
(defun mew-summary-form-remote-clock ()
  "A function to return a message remote-clock"
  (let ((s (MEW-DATE)))
    (if (or (string= s "")
	    (not (string-match mew-time-rfc-regex s)))
	(setq s (mew-time-ctz-to-rfc
		 (mew-file-get-time (mew-expand-msg (MEW-FLD) (MEW-NUM))))))
    (if (string-match mew-time-rfc-regex s)
        (let ((year) (mon) (day) (hour) (min) (sec) (tz))
          (setq year (mew-time-rfc-year))
          (cond
           ((< year 50)
	        (setq year (+ year 2000)))
           ((< year 100)
	        (setq year (+ year 1900))))
          (setq mon (mew-time-mon-str-to-int (mew-time-rfc-mon)))
          (setq day (mew-time-rfc-day))
          (setq hour (mew-time-rfc-hour))
          (setq min (mew-time-rfc-min))
          (setq sec (mew-time-rfc-sec))
          (setq tz
                (if (match-beginning 9)
                    (substring s (match-beginning 9) (match-end 9))
                  "-----"))
          (format "(%s) %04d/%02d/%02d %02d:%02d:%02d"
                         tz year mon day hour min sec)
          )
      "UNKNOWN")))
        
;; 外观
(setq mew-summary-form
      '(type "|" (27 remote-clock) "|" (27 local-clock) "|" (80 from) "|" t (0 subj)))


(setq mew-sort-default-key "date")
(setq mew-window-use-full t)
(setq mew-underline-lines-use t)
(setq mew-use-fancy-thread t)
(setq mew-use-fancy-highlight-body t)
(setq mew-fancy-highlight-body-prefix-width 10)
(setq mew-highlight-body-regex-comment "^[;#?%]+.*")
(setq mew-prog-imls-arg-list '("--thread=yes" "--indent=2"))

;; 邮箱设置
(setq mew-proto "%")
(setq mew-use-unread-mark t)

;; 默认发件人设置
(setq mew-name "sTeeLM")
(setq mew-user "steelm")
(setq mew-mail-domain "madcat.cc")                                                                

(setq mew-ssl-verify-level 0)
;(setq mew-ssl-cert-directory "")
      
;; SMTP设置
(setq mew-smtp-user "steelm@madcat.cc")                                                             
(setq mew-smtp-server "smtp.madcat.cc")
(setq mew-smtp-ssl t)
(setq mew-smtp-ssl-port 465)
(setq mew-smtp-auth-list '("PLAIN" "LOGIN" "CRAM-MD5"))

;; IMAP设置
(setq mew-mailbox-type 'imap)
(setq mew-imap-size 0)
(setq mew-imap-delete nil) 
(setq mew-imap-user "steelm@madcat.cc")
(setq mew-imap-server "imap.madcat.cc")
(setq mew-imap-ssl t)
(setq mew-imap-ssl-port 993)
(setq mew-imap-auth nil)
(setq mew-imap-auth-list '("PLAIN" "CRAM-MD5"  "LOGIN"))
(setq mew-imap-header-only nil)
(setq mew-draft-folder "%Drafts")
(setq mew-imap-trash-folder "%Trash")
(setq mew-imap-trash-folder-list '("%Trash" "已删除邮件"))
(setq mew-fcc "%Sent")


;; 可以阅读html邮件
(require 'mime-w3m)
;; 告诉 Mew 开启 HTML 支持
(setq mew-use-text/html t)
;; 永远优先看HTML
(setq mew-mime-multipart-alternative-list '("text/html" "text/plain" ".*"))
(setq mew-prog-html '(mew-mime-text/html mew-mime-text/html-ext))
;; 允许 Mew 自动在 Message 缓冲区中内联渲染图片
(setq mew-mime-image-inline t)
;; 如果收到的是 HTML 邮件（包含外链图片或内嵌图片），默认优先显示 HTML 部分
(setq mew-mime-text/html-inline t)
;; 告诉渲染器在显示 HTML 内容时顺便载入图片
(setq shr-inhibit-images nil)

;;;; HTML阅读器配置
;; (1) 使用内置的shr阅读HTML邮件，且不显示背景色
;;(setq shr-use-colors t)
;;(setq shr-use-fonts t)

;; (2) 使用w3m阅读html邮件
(require 'w3m-load)
(require 'mew-w3m)

;; 决定在显示 HTML 邮件的 Message 缓存区中，是否启用 w3m-minor-mode
;; 例如，是否在展示html邮件的时候，让光标随方向键跟踪url
(setq mew-use-w3m-minor-mode nil)
(setq mew-w3m-auto-insert-image t)
(add-hook 'mew-message-hook 'mew-w3m-minor-mode-setter)
(setq mew-prog-text/html 'mew-mime-text/html-w3m)
(setq mew-prog-text/html-ext 'mew-mime-text/html-w3m)
(define-key mew-summary-mode-map "T" 'my-mew-w3m-view-inline-image)

;；不要每次展示图片都得C-u T, 直接T 就好
(defun my-mew-w3m-view-inline-image()
  (interactive)
  (mew-w3m-view-inline-image t))

;; mew 使用w3m 展示图片都太大了，强制缩放一下
(setq my-mew-max-image-width 600)  ; 在这里设定你希望默认显示的最大宽度（像素）
(setq my-mew-max-image-height 480) ; 在这里设定你希望默认显示的最大高度（像素）
(defun my-w3m-create-image-scaling-advice (orig-fun &rest args)
    "强行拦截 w3m 图片创建，限制最大高度和宽度，防止撑爆排版。"
    (let ((img (apply orig-fun args))
          (max-width my-mew-max-image-width)   
          (max-height my-mew-max-image-height)) 
      (if (and (consp img) (eq (car img) 'image))
          ;; 如果成功生成了标准的 Emacs Image 对象，强行追加最大宽高限制属性
          (pcase-let* ((plist (cdr img))
                       (new-plist (plist-put (plist-put plist :max-width max-width)
                                             :max-height max-height)))
            (cons 'image new-plist))
        ;; 如果不是标准图片对象，直接放行
        img)))

(defun my-w3m-insert-image-scaling-advice (orig-fun beg end image &rest _arg)
  "强行拦截 w3m 图片插入，限制最大高度和宽度，防止撑爆排版。"
  (let ((max-width my-mew-max-image-width) (max-height my-mew-max-image-height))
    (when (and (consp image) (eq (car image) 'image))
      (pcase-let* ((plist (cdr image))
                   (new-plist (plist-put (plist-put plist :max-width max-width)
                                         :max-height max-height)))
      (cons 'image new-plist))))

  (funcall orig-fun beg end image _arg))


(add-hook 'mew-init-hook (lambda()
                            (advice-add
                             'w3m-create-image
                             :around
                             #'my-w3m-create-image-scaling-advice)
                            (advice-add
                             'w3m-insert-image
                             :around
                             #'my-w3m-insert-image-scaling-advice)))
(add-hook 'mew-quit-hook (lambda()
                           (advice-remove
                            'w3m-create-image
                            #'my-w3m-create-image-scaling-advice)
                            (advice-remove
                             'w3m-insert-image
                             #'my-w3m-insert-image-scaling-advice)))

;;mew启动时不自动获取邮件
(setq mew-auto-get nil)

;;;;;;;;;;;;;我们不使用mew的biff机制
;; 设置使用Biff检查邮箱是否有新邮件，默认为5分钟。如果有新邮件，
;; 则在emacs的状态栏显示Mail(n)的提示—n表示新邮件数目。
;;(setq mew-use-biff t)

;; 设置嘟嘟声通知有新邮件
;;(setq mew-use-biff-bell t)

;; 设置自动检查新邮件的时间间隔，单位：分钟
;;(setq mew-biff-interval 5)

;; 使用mew-mbox带的biff机制
(setq mew-mbox-use-biff t)

;; 回复和签名档设置
(setq mew-signature-file "~/.emacs.d/signature")
(setq mew-cite-fields '("Date:"  "From:"))
(setq mew-cite-format "On %s %s wrote:\n\n")
(setq mew-signature-as-lastpart t)
(setq mew-signature-insert-last t)
(add-hook 'mew-before-cite-hook 'mew-header-goto-body)
(add-hook 'mew-draft-mode-newdraft-hook 'mew-draft-insert-signature)

;; 加密和签名
;;(setq mew-pgp-ascii-suffix "84599A3C")
;;(setq mew-draft-privacy-method 'smime)
;;(setq mew-protect-privacy-always t)
;;(setq mew-protect-privacy-always-type 'smime-signature)


(provide 'config-mail)
