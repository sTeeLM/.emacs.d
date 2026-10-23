;; -*- lexical-binding: t; -*-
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
  (define-key vterm-mode-map (kbd "C-c C-SPC") #'toggle-input-method)
  (message "USE VTERM!"))

(add-hook 'vterm-mode-hook 'my-vterm-mode-fun)

                                        ;
;;(lambda ()
;      ;; C-x is the prefix command, rather than C-c
;      (term-set-escape-char ?\C-x)
;      (define-key term-raw-map "\M-y" 'yank-pop)
;      (define-key term-raw-map "\M-w" 'kill-ring-save)))


(add-to-list 'vterm-eval-cmds '("scratch" scratch-buffer))

(add-to-list 'vterm-eval-cmds '("find-files" vterm-batch-find-files))

;; 快速打开vterm
(global-set-key  (kbd "<f19>") 'vterm-toggle) 

(provide 'config-vterm)

