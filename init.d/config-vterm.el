;; -*- lexical-binding: t; -*-
;; VTERM 相关配置
(require 'vterm)
(require 'vterm-toggle)

;; 显示完整路径
(setq vterm-buffer-name-string "vterm %s")

;; 使用bash
(setq vterm-shell "/opt/local/bin/bash")

(defun vterm-batch-find-files (&rest files)
    "批量打开传入的文件列表。"
    (dolist (file files)
      (when (and file (not (string-empty-p file)))
        (find-file file))))


(defun my-vterm-mode-fun ()
  (turn-off-auto-fill)
  (setq vterm-timer-delay nil)
  (define-key vterm-mode-map (kbd "C-c C-SPC") #'toggle-input-method))

(add-hook 'vterm-mode-hook #'my-vterm-mode-fun)

(add-to-list 'vterm-eval-cmds '("scratch" scratch-buffer))

(add-to-list 'vterm-eval-cmds '("find-files" vterm-batch-find-files))

;; vterm-toggle避开Music Player，因为这个buffer也是从vterm-mode派生而来
(defun my-vterm-toggle-togglable-buffer-test (buffer)
  (not (equal dmp-player-buffer-name (buffer-name buffer))))

(add-to-list 'vterm-toggle-togglable-buffer-functions
             #'my-vterm-toggle-togglable-buffer-test)

;; 快速打开vterm
(global-set-key  (kbd "<f19>") #'vterm-toggle) 

(provide 'config-vterm)

