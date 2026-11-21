;;; test-initfont.el --- Maple 独立 fontset 测试 -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(load (expand-file-name "lisp/doom-lib.el"
                        (or (getenv "DOOM_EMACSDIR") "~/.config/emacs/")) nil t)

;; 独立 -Q 进程只加载 Doom 宏，不运行用户的初始化配置。
(defmacro modulep! (&rest _) nil)
(defvar doom-font nil)
(defun doom-font-exists-p (font)
  "返回 FONT 是否能在当前 frame 上找到。"
  (find-font (if (stringp font) (font-spec :family font) font)))
(defun doom-init-fonts-h ()
  "提供独立测试的字体初始化入口，返回当前主字体。"
  doom-font)
(load (expand-file-name "../autoload/initfont.el"
                        (file-name-directory (or load-file-name buffer-file-name))) nil t)

(defun maple-test-global-mappings ()
  "返回默认 fontset 的候选名称表，忽略已打开字体的显示缓存。"
  (let ((table (fontset-info t)))
    (map-char-table (lambda (range fonts)
                      (set-char-table-range table range (mapcar #'car fonts))) table)
    (set-char-table-range table nil (mapcar #'car (char-table-range table nil)))
    table))

(defmacro maple-test-with-frame (&rest body)
  "在调用 frame 执行 BODY，结束时恢复其原 fontset 并清理保存状态。"
  (declare (indent 0))
  `(let* ((frame (selected-frame))
          (original (face-attribute 'default :fontset frame))
          (old-state (frame-parameter frame 'my-maple-fontset-state))
          (doom-font (font-spec :family "Maple Mono NFM CN" :size 13)))
     (set-frame-parameter frame 'my-maple-fontset-state nil)
     (unwind-protect (progn ,@body)
       (modify-frame-parameters frame `((font . ,original)))
       (set-frame-parameter frame 'my-maple-fontset-state old-state))))

(ert-deftest maple-font-functions-are-not-commands ()
  (dolist (fn '(my/maple-fontset-create my/maple-fontset-apply my/maple-fontset-restore))
    (should (fboundp fn))
    (should-not (commandp fn))))

(ert-deftest maple-font-creation-is-isolated-and-reusable ()
  (maple-test-with-frame
    (let* ((before (maple-test-global-mappings))
           (profile (my/maple-fontset-create))
           (table (fontset-info profile)))
      (should (equal profile (my/maple-fontset-create)))
      (should (equal original (face-attribute 'default :fontset frame)))
      (should (equal before (maple-test-global-mappings)))
      (dolist (char '(?中 ?α ?あ ?。 ?， #xf015 #xf1321))
        (should (= (length (aref table char)) 1))
        (should (string-equal
                 (font-get (font-spec :name (caar (aref table char))) :family)
                 "Maple Mono NFM CN")))
      (dolist (char '(?가 #x20087 #x262f))
        (should-not (aref table char)))
      (should-not (char-table-range table nil)))))

(ert-deftest maple-font-apply-and-restore-original-binding ()
  (maple-test-with-frame
    (let ((before (maple-test-global-mappings))
          (old-font (frame-parameter frame 'font))
          (old-height (face-attribute 'default :height frame))
          (chosen doom-font))
      (should-not (my/maple-fontset-restore))
      (let ((profile (my/maple-fontset-apply)))
        (should (equal profile (face-attribute 'default :fontset frame)))
        (should (equal profile (my/maple-fontset-apply)))
        (should (my/maple-fontset-restore))
        (should (query-fontset profile)))
      (should (equal original (face-attribute 'default :fontset frame)))
      (should (equal old-font (frame-parameter frame 'font)))
      (should (equal old-height (face-attribute 'default :height frame)))
      (should (eq doom-font chosen))
      (should-not (frame-parameter frame 'my-maple-fontset-state))
      (should-not (my/maple-fontset-restore))
      (should (equal before (maple-test-global-mappings))))))

(ert-deftest maple-font-restore-preserves-newer-external-settings ()
  (maple-test-with-frame
    (my/maple-fontset-apply)
    (set-frame-font "Menlo-15")
    (let ((new-font (frame-parameter frame 'font))
          (new-fontset (face-attribute 'default :fontset frame)))
      (should-not (my/maple-fontset-restore))
      (should (equal new-font (frame-parameter frame 'font)))
      (should (equal new-fontset (face-attribute 'default :fontset frame)))
      (should-not (frame-parameter frame 'my-maple-fontset-state)))))

(ert-deftest maple-font-profile-preserves-size-and-style ()
  (maple-test-with-frame
    (let* ((small (my/maple-fontset-create
                   (font-spec :family "Maple Mono NFM CN" :size 13)))
           (font (font-spec :family "Maple Mono NFM CN" :size 17 :weight 'bold))
           (large (my/maple-fontset-create font)))
      (let ()
        (should-not (equal small large))
        (should (equal large (my/maple-fontset-create font)))
        (my/maple-fontset-apply font)
        (should (= (face-attribute 'default :height frame) 170))
        (should (eq (face-attribute 'default :weight frame) 'bold))
        (my/maple-fontset-restore)))))

(ert-deftest maple-font-reapply-after-external-change-restores-new-origin ()
  (maple-test-with-frame
    (my/maple-fontset-apply)
    (set-frame-font "Menlo-15")
    (let ((new-font (frame-parameter frame 'font))
          (new-fontset (face-attribute 'default :fontset frame)))
      (my/maple-fontset-apply)
      (should (my/maple-fontset-restore))
      (should (equal new-font (frame-parameter frame 'font)))
      (should (equal new-fontset (face-attribute 'default :fontset frame))))))

(ert-deftest maple-font-does-not-affect-another-frame ()
  (maple-test-with-frame
    (let ((other (make-frame '((visibility . nil)))))
      (unwind-protect
          (let ((before-font (frame-parameter other 'font))
                (before-set (face-attribute 'default :fontset other)))
            (select-frame frame)
            (my/maple-fontset-apply)
            (should (equal before-font (frame-parameter other 'font)))
            (should (equal before-set (face-attribute 'default :fontset other)))
            (my/maple-fontset-restore)
            (should (equal before-set (face-attribute 'default :fontset other))))
        (delete-frame other)))))

(ert-deftest maple-font-creation-does-not-depend-on-doom-font ()
  (maple-test-with-frame
    (let ((before (maple-test-global-mappings))
          (profile (my/maple-fontset-create)))
      (dolist (configured (list nil "Menlo-15"
                                (font-spec :family "Menlo" :size 15)))
        (let ((doom-font configured))
          (should (equal profile (my/maple-fontset-create)))
          (should (equal profile (my/maple-fontset-apply)))
          (should (eq doom-font configured))
          (should (my/maple-fontset-restore))))
      (let ((doom-font doom-font))
        (makunbound 'doom-font)
        (should (equal profile (my/maple-fontset-create)))
        (should (equal profile (my/maple-fontset-apply)))
        (should-not (boundp 'doom-font))
        (should (my/maple-fontset-restore)))
      (should (equal original (face-attribute 'default :fontset frame)))
      (should (equal before (maple-test-global-mappings))))))

(ert-deftest maple-font-missing-maple-has-no-side-effects ()
  (maple-test-with-frame
    (let ((before (maple-test-global-mappings)))
      (cl-letf (((symbol-function 'find-font) (lambda (&rest _) nil)))
        (should-error (my/maple-fontset-apply) :type 'user-error))
      (should-not (frame-parameter frame 'my-maple-fontset-state))
      (should (equal original (face-attribute 'default :fontset frame)))
      (should (equal before (maple-test-global-mappings))))))

(ert-deftest maple-font-cmap-contains-only-verified-glyphs ()
  (let ((font (open-font (find-font (font-spec :family "Maple Mono NFM CN"))))
        (previous -1))
    (dolist (range my/maple-cjk-font-supported-ranges)
      (should (> (car range) previous))
      (should (<= (car range) (cdr range)))
      (cl-loop for ch from (car range) to (cdr range)
               do (should (font-has-char-p font ch)))
      (setq previous (cdr range)))))

(ert-deftest maple-font-renders-and-restores-without-global-mutation ()
  (maple-test-with-frame
    (let ((buffer (generate-new-buffer " *maple-render*"))
          (old-buffer (window-buffer))
          (before (maple-test-global-mappings))
          (chars '(?A ?中 ?α ?。 ?， ?가 #x20087 #xf015)))
      (unwind-protect
          (progn
            (switch-to-buffer buffer)
            (apply #'insert chars)
            (redisplay t)
            (let ((families (cl-loop for pos from 1 to (length chars)
                                     collect (font-get (font-at pos) :family))))
              (my/maple-fontset-apply)
              (redisplay t)
              (cl-loop for ch in chars for pos from 1
                       for baseline in families
                       for family = (font-get (font-at pos) :family)
                       do (if (memq ch '(?가 #x20087))
                              (should (equal baseline family))
                            (should (string-equal family "Maple Mono NFM CN"))))
              (my/maple-fontset-restore)
              (redisplay t)
              (should (equal families (cl-loop for pos from 1 to (length chars)
                                               collect (font-get (font-at pos) :family)))))
            (should (equal before (maple-test-global-mappings))))
        (switch-to-buffer old-buffer)
        (kill-buffer buffer)))))

;;; test-initfont.el ends here
