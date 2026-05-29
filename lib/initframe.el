;;; lib/initframe.el -*- lexical-binding: t; -*-

(defun initframe-get-parent-directory-name ()
  "获取当前编辑 buffer 的父目录名"
  (format "%s" (file-name-nondirectory (directory-file-name default-directory))))
;;;###autoload
(defun initframe-title-style (name)
  "`name' tilte 的前缀，优先使用项目名作为结尾，如果项目名不可用将使用父目录结尾"
  (let ((prj-name (and (fboundp 'projectile-project-name)
                      (projectile-project-name))))
    (concat name "- %b"
            (if (and prj-name (not (string= "-" prj-name)))
                (format " - [P:%s]" prj-name)
              (format " - [D:%s]" (initframe-get-parent-directory-name))))))


;;;###autoload
(defun initframe-get-display-info (&optional name)
  "获取 emacs 所在显示器大小，当 `NAME' 为 width 表示获取 width，
为 `height' 获取 height。 默认获取 width 和 height"
  (let ((infos (assq 'geometry (frame-monitor-attributes))))
    (cond ((eq name 'width) (nth 3 infos))
          ((eq name 'height) (nth 4 infos))
          (t (last infos 2)))))

;;;###autoload
(defun initframe-init-default-frame (&optional frame wratio hratio)
  "根据比例设置窗口 size，`WRATIO' 表示窗口宽度占显示器的比例，
`HRATIO' 表示窗口高度占显示器的高度比例。
`FRAME'是否指定窗口，默认为当期聚焦窗口."
  (interactive)
  (let* ((display-size (initframe-get-display-info))
         (x-width (if wratio
                       (truncate (- (* (car display-size) wratio) 20))
                     (or (alist-get 'width default-frame-alist)
                         (truncate (- (* (car display-size) 0.5) 20)))))
         (y-height (if hratio
                       (truncate (- (* (cadr display-size) hratio)))
                     (or (alist-get 'height default-frame-alist)
                         (truncate (- (* (cadr display-size) 0.5)))))))
    (set-frame-size (or frame (selected-frame)) x-width y-height (>= width 200))))


;; EmacsClient 配置
(defvar initframe-client-frame nil "Store the generated EmacsClient frame")
(defconst initframe-client-frame-prefix-name "EmacsClient" "指定emacs client 名称。")
(defconst initframe-client-param 'my-client "指定属性名称")


(defvar initframe-client-frame-parameters
  `((name . ,initframe-client-frame-prefix-name)
    (width . 88)
    (height . 27)
    (transient . t)
    ,@(when IS-MAC `((window-system . ns)
                     (menu-bar-lines . 1)))
    ,@(when IS-LINUX
        `((window-system . ,(if (boundp 'pgtk-initialized) 'pgtk 'x))
          (display . ,(or (getenv "WAYLAND_DISPLAY")
                          (getenv "DISPLAY")
                          ":0")))))
  "emacs client 默认 frame 参数")

(defun initframe-make-client-frame (&optional params)
  "构建一个有 my-client 属性的 frame。`Params' frame 的额外属性。"
  (make-frame (append `((,initframe-client-param . t)) params)))




(defun initframe-frame-client-p-by-param (&optional frame)
  "优先用 my-client 参数判断是否 client frame。"
  (frame-parameter (or frame (selected-frame)) initframe-client-param))

(defun initframe-frame-name-prefix (&optional frame)
  "提取 frame name 前缀（'-' 前部分），用于回写。"
  (let* ((f (or frame (selected-frame)))
         (name (frame-parameter f 'name)))
    (when (and (stringp name) (> (length name) 0))
      (car (split-string name " - " t)))))

(defun initframe-restore-frame-name (frame &optional backup-prefix)
  "根据 my-title-style + 备份前缀恢复 frame name。"
  (with-selected-frame frame
    (let* ((prefix (or backup-prefix
                       (when (initframe-frame-client-p-by-param frame) "EmacsClient")
                       "DoomEmacs"))
           (new-title (initframe-title-style prefix)))
      (set-frame-parameter frame 'name new-title))))

(defun initframe-client-frame-is-live-p ()
  "判断是否存在 client frame 存活。优先 my-client，其次 name 前缀。"
  (if (and initframe-client-frame (frame-live-p initframe-client-frame))
      initframe-client-frame
    (setq initframe-client-frame
          (cl-find-if
           (lambda (f)
             (or (initframe-frame-client-p-by-param f)
                 (let ((n (frame-parameter f 'name)))
                   (and (stringp n)
                        (string-prefix-p initframe-client-frame-prefix-name n)))))
           (frame-list)))
    initframe-client-frame))

;;;###autoload
(defun initframe-open-client-frame (&optional $file)
  "打开或聚焦到 client-frame。如果存在路径，则打开该文件。"
  (let ((frame (or (initframe-client-frame-is-live-p)
                   (initframe-make-client-frame initframe-client-frame-parameters))))
    (if frame
        (progn
          (select-frame-set-input-focus frame)
          ;; 备份当前 name 前缀
          ;; (let ((prefix-backup (initframe-frame-name-prefix frame)))
          ;;   ;; 你的原逻辑：先清空（如果你确实需要）
          ;;   (with-selected-frame frame
          ;;     (set-frame-parameter frame 'name nil))
          ;;      ;; 根据 my-title-style + 备份前缀恢复
          ;;   (initframe-restore-frame-name frame prefix-backup))
          (when (and $file (file-exist-p $file))
            (with-selected-frame frame (find-file $file)))
          t)
      nil)))

(provide 'initframe)
