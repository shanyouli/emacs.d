;;; lib/initframe.el --- frame 初始化与 emacsclient frame 管理 -*- lexical-binding: t; -*-

;;; Commentary:
;; 本文件处理 Emacs 启动/新建 frame 时的尺寸初始化，并维护一个专用的
;; emacsclient frame（带 `my-client' 参数，便于 `frame-title-format' 区分标题）。
;;
;; 主要入口：
;;   `initframe-title-style'        构造 frame 标题模板（供 `frame-title-format' 的 :eval 使用）
;;   `initframe-init-default-frame' 按显示器比例设置 frame 尺寸（像素单位）
;;   `initframe-open-client-frame'  打开/聚焦 client frame，可选打开指定文件
;;
;; 用法示例（见 config.org 的 initframe 章节）：
;;   emacsclient -e "(initframe-open-client-frame)"
;;
;; 注意：`initframe-title-style' 运行在 redisplay 路径上，项目名查找做了
;; 单槽记忆化；`initframe-get-display-info' 的 `frame-monitor-attributes'
;; 结果按 frame 缓存，frame 删除时自动清理。

;;; Code:

(require 'seq)

(declare-function project-current "project" (&optional maybe-prompt directory))
(declare-function project-name "project" (project))

(defgroup initframe nil
  "frame 初始化与 emacsclient frame 管理。"
  :group 'frames
  :prefix "initframe-")

(defcustom initframe-frame-margin 20
  "按比例设置 frame 尺寸时预留的像素边距。
仅在 `initframe-init-default-frame' 使用 pixelwise 模式时生效。"
  :type 'natnum
  :group 'initframe)


;;; 标题

(defvar initframe--title-cache-dir nil
  "标题后缀缓存对应的 `default-directory'。")

(defvar initframe--title-cache-suffix nil
  "与 `initframe--title-cache-dir' 对应的标题后缀。")

(defun initframe-clear-title-cache ()
  "清空标题后缀缓存。"
  (setq initframe--title-cache-dir nil
        initframe--title-cache-suffix nil))

(defun initframe-get-parent-directory-name ()
  "获取当前编辑 buffer 的父目录名。"
  (file-name-nondirectory (directory-file-name default-directory)))

(defun initframe--project-name (dir)
  "返回 DIR 所属项目名；DIR 为远端路径或不属于任何项目时返回 nil。"
  ;; 远端路径下 `project-current' 会真的去连远端，必须先短路。
  (and (not (file-remote-p dir))
       (require 'project nil t)
       (ignore-errors
         (when-let* ((prj (project-current nil dir)))
           (project-name prj)))))

(defun initframe-title-suffix ()
  "返回标题后缀，按 `default-directory' 单槽记忆化。
项目内为 \" - [P:项目名]\"，否则为 \" - [D:父目录名]\"。"
  (let ((dir default-directory))
    (if (equal dir initframe--title-cache-dir)
        initframe--title-cache-suffix
      (setq initframe--title-cache-dir dir
            initframe--title-cache-suffix
            (let ((prj (initframe--project-name dir)))
              (if (and prj (not (string= "-" prj)))
                  (format " - [P:%s]" prj)
                (format " - [D:%s]" (initframe-get-parent-directory-name))))))))

;;;###autoload
(defun initframe-title-style (name)
  "构造 frame 标题模板：NAME 前缀 + buffer 名 + 项目/目录后缀。
返回值含 `%b' 占位符，只有作为 `frame-title-format' 的值时才会被展开。"
  (concat name " - %b" (initframe-title-suffix)))


;;; 显示器尺寸

(defvar initframe--monitor-cache (make-hash-table :test #'eq)
  "FRAME -> `frame-monitor-attributes' 结果，避免反复遍历显示器列表。")

(defvar initframe-client-frame nil
  "缓存的 client frame 对象。")

(defun initframe-clear-monitor-cache (&optional frame)
  "清除 FRAME 的显示器缓存；FRAME 为 nil 时清空全部。"
  (if frame
      (remhash frame initframe--monitor-cache)
    (setq initframe--monitor-cache (make-hash-table :test #'eq))))

;;;###autoload
(defun initframe-get-display-info (&optional name frame)
  "获取 FRAME 所在显示器尺寸（像素单位）。
NAME 为 `width' 时返回宽度，为 `height' 时返回高度，否则返回 (WIDTH HEIGHT)。
FRAME 默认为当前选中的 frame。"
  (let* ((frame (or frame (selected-frame)))
         (geom (assq 'geometry
                     (or (gethash frame initframe--monitor-cache)
                         (puthash frame (frame-monitor-attributes frame)
                                  initframe--monitor-cache)))))
    (pcase name
      ('width  (nth 3 geom))
      ('height (nth 4 geom))
      (_       (list (nth 3 geom) (nth 4 geom))))))

(defun initframe--forget-frame (frame)
  "FRAME 被删除时清理与其相关的缓存。"
  (initframe-clear-monitor-cache frame)
  (when (eq frame initframe-client-frame)
    (setq initframe-client-frame nil)))

(add-hook 'delete-frame-functions #'initframe--forget-frame)

(defun initframe--set-outer-size (frame width height)
  "把 FRAME 的外框像素尺寸设为 WIDTH x HEIGHT。
`set-frame-size' 的 PIXELWISE 参数指定的是文本区尺寸，而外框与文本区的
差值会被字体度量、滚动条量化，无法直接反推。所以这里做反馈修正：
记录请求值，按“目标 - 实际外框”逐轮调整，通常 2-3 轮内精确收敛。"
  (let ((req-w (frame-inner-width frame))
        (req-h (frame-inner-height frame)))
    (dotimes (_ 4)
      (let ((dw (- width (frame-pixel-width frame)))
            (dh (- height (frame-pixel-height frame))))
        (unless (and (= dw 0) (= dh 0))
          (setq req-w (max 1 (+ req-w dw))
                req-h (max 1 (+ req-h dh)))
          (set-frame-size frame req-w req-h t))))))

;;;###autoload
(defun initframe-init-default-frame (&optional frame wratio hratio)
  "按显示器比例设置 FRAME 外框尺寸。
WRATIO 为宽度占显示器宽度的比例，HRATIO 为高度占比，默认均为 0.5。
FRAME 默认为当前选中的 frame。尺寸以像素为单位计算，并扣减
`initframe-frame-margin' 作为边距。非图形 frame 直接跳过。"
  (interactive (list nil
                     (when current-prefix-arg 0.618)
                     (when current-prefix-arg 0.618)))
  (let* ((frame (or frame (selected-frame)))
         (display-size (and (display-graphic-p frame)
                            (initframe-get-display-info nil frame)))
         (pw (car display-size))
         (ph (cadr display-size)))
    ;; 非图形 frame（tty / daemon 初始 frame）的 geometry 是字符单位，
    ;; 不能当像素用，直接跳过。
    (when (and (numberp pw) (numberp ph) (> pw 0) (> ph 0))
      (initframe--set-outer-size
       frame
       (max 1 (- (truncate (* pw (or wratio 0.5))) initframe-frame-margin))
       (max 1 (- (truncate (* ph (or hratio 0.5))) initframe-frame-margin))))))


;;; EmacsClient frame

(defconst initframe-client-frame-prefix-name "EmacsClient"
  "emacsclient frame 的标题前缀，用于兜底识别。")

(defconst initframe-client-param 'my-client
  "标识 emacsclient frame 的 frame 参数名。")

(defun initframe--system-p (system)
  "判断当前系统是否为 SYSTEM（`macos' 或 `linux'）。
优先用 Doom 的 `featurep :system'，Doom 未加载时回退到 `system-type'。"
  (if (featurep :system)
      (featurep :system system)
    (pcase system
      ('macos (eq system-type 'darwin))
      ('linux (eq system-type 'gnu/linux)))))

(defun initframe-client-frame-parameters ()
  "返回 emacsclient frame 的默认参数 alist。
不设置 `name' 参数：显式 name 会置 `explicit-name' 为 t，从而永久压制
`frame-title-format' 的动态标题。"
  (append
   '((width . 88)
     (height . 27))
   (cond ((initframe--system-p 'macos)
          '((window-system . ns)
            (menu-bar-lines . 1)))
         ((initframe--system-p 'linux)
          `((window-system . ,(if (featurep 'pgtk) 'pgtk 'x))
            (display . ,(or (getenv "WAYLAND_DISPLAY")
                            (getenv "DISPLAY")
                            ":0")))))))

(defun initframe-make-client-frame (&optional params)
  "构建一个带 `my-client' 参数的 frame。PARAMS 为额外的 frame 参数。"
  (make-frame (append `((,initframe-client-param . t)) params)))

(defun initframe-client-frame-is-live-p ()
  "返回存活的 client frame；不存在时扫描 `frame-list' 并缓存结果。
优先用 `my-client' 参数判断，其次用标题前缀兜底。"
  (if (frame-live-p initframe-client-frame)
      initframe-client-frame
    (setq initframe-client-frame
          (seq-find
           (lambda (f)
             (or (frame-parameter f initframe-client-param)
                 (let ((n (frame-parameter f 'name)))
                   (and (stringp n)
                        (string-prefix-p initframe-client-frame-prefix-name n)))))
           (frame-list)))))

;;;###autoload
(defun initframe-open-client-frame (&optional file)
  "打开或聚焦到 client frame；FILE 非空时在该 frame 中打开该文件。"
  (let ((frame (or (initframe-client-frame-is-live-p)
                   (initframe-make-client-frame
                    (initframe-client-frame-parameters)))))
    (when frame
      (select-frame-set-input-focus frame)
      (when (and file (file-exists-p file))
        (with-selected-frame frame (find-file file)))
      t)))

(provide 'initframe)

;;; initframe.el ends here
