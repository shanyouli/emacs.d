# 包开发要素

## 1. defcustom

用户可自定义的变量。必须带 `:type`，通常带 `:group`。

```elisp
(defgroup foo nil
  "Foo 包的可自定义选项。"
  :group 'tools
  :prefix "foo-"
  :link '(url-link "https://example.com/foo"))

(defcustom foo-backend 'native
  "Backend used by `foo-run'.
NATIVE is fast but requires Emacs 29+."
  :type '(choice (const :tag "Native" native)
                 (const :tag "Legacy" legacy)
                 (string :tag "Custom command"))
  :group 'foo)

(defcustom foo-ignored-files '("^\\.#" "~$")
  "List of regexps matching files `foo-scan' should skip."
  :type '(repeat regexp)
  :group 'foo)
```

### 1.1 常用 `:type`

| 值形态 | `:type` |
|---|---|
| 布尔 | `'boolean` |
| 整数 / 浮点 | `'integer` / `'number` / `'float` |
| 字符串 | `'string` |
| 正则 | `'regexp` |
| 文件名 | `'file` / `'directory` |
| 符号 | `'symbol` |
| 列表（同质） | `'(repeat <type>)` |
| 固定结构 | `'(list string integer)` |
| 多选一 | `'(choice (const a) (const b) string)` |
| 关联表 | `'(alist :key-type symbol :value-type string)` |
| 可空 | `'(choice (const nil) string)` |

### 1.2 `:safe` 与 `:risky`

文件局部变量（`-*- foo-backend: native -*-`）会提示用户确认。声明安全性可免提示：

```elisp
(defcustom foo-backend 'native
  "..."
  :type 'symbol
  :safe #'symbolp)          ; 该值对任意 symbol 都安全

(defcustom foo-hook nil
  "..."
  :type 'hook
  :risky t)                 ; 明确标记为危险（会提示）
```

### 1.3 `:set`

值变化时触发副作用（如刷新缓存）：

```elisp
(defcustom foo-theme 'light
  "Current theme."
  :type '(choice (const light) (const dark))
  :set (lambda (sym val)
         (set-default sym val)
         (foo--refresh-faces)))
```

## 2. interactive 与交互命令

### 2.1 参数代码

| 代码 | 效果 |
|---|---|
| `"p"` | 前缀参数（数字） |
| `"P"` | 原始前缀（`nil` 或 list） |
| `"s"` | 读字符串（minibuffer） |
| `"S"` | 读符号 |
| `"n"` | 读数字 |
| `"f"` | 读已存在文件名 |
| `"F"` | 读文件名（可不存在） |
| `"D"` | 读目录 |
| `"b"` | 读 buffer 名（存在） |
| `"B"` | 读 buffer 名（可不存在） |
| `"r"` | 区域起止（point 与 mark） |
| `"d"` | 读 point |
| `"m"` | 读 mark |
| `"c"` | 读字符 |
| `"k"` | 读键序列 |
| `"C"` | 读命令名 |
| `"v"` | 读变量名 |
| `"x"` | 读表达式（不求值） |
| `"X"` | 读并求值表达式 |
| `"i"` | 忽略（占位） |

```elisp
(defun foo-greet (name &optional loudly)
  "Greet NAME.  With LOUDLY, shout it."
  (interactive
   (list (read-string "Name: ")
         current-prefix-arg))
  (message (if loudly (upcase name) name)))
```

多个参数时用 `(interactive (list ...))` 显式求值，而非拼接代码字符。

### 2.2 让命令可被 `M-x` 找到

`(interactive)` 是必要条件。autoload cookie 让 `M-x` 在不加载包时也能找到：

```elisp
;;;###autoload
(defun foo-do-thing ()
  "Do the thing."
  (interactive)
  ...)
```

## 3. keymap

```elisp
(defvar foo-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c f d") #'foo-do-thing)
    (define-key map (kbd "RET") #'foo-open)
    map)
  "Keymap for `foo-mode'.")

;; 独立命令前缀（推荐用于全局绑定）
(defvar foo-command-map
  (let ((map (make-sparse-keymap)))
    (define-key map "d" #'foo-do-thing)
    map))
(define-key global-map (kbd "C-c f") foo-command-map)
```

### 3.1 键位写法

- `(kbd "C-c f")` —— 可读，推荐
- `[?\C-c ?f]` —— 向量形式，等价
- 避免 `(kbd "C-c <letter>")` 之外占用保留键位

**保留给用户**：`C-c` + 单字母（除 `C-c C-*`）。包应使用 `C-c` + 双字母或专属前缀。

### 3.2 模式内绑定 vs 全局

优先绑到 mode-map；全局绑定只用于真正全局的功能。

### 3.3 多键与菜单

```elisp
(define-key map [menu-bar foo]
  (cons "Foo" (make-sparse-keymap "Foo")))
```

## 4. hooks

```elisp
;; 定义
(defvar foo-mode-hook nil
  "Hook run after `foo-mode' is enabled.")

;; 在 mode 定义中运行
(define-derived-mode foo-mode prog-mode "Foo"
  "..."
  (setq-local foo--state nil))

;; 用户侧使用
(add-hook 'foo-mode-hook #'my-foo-setup)

;; 只在本 buffer 生效
(add-hook 'foo-mode-hook #'my-foo-setup nil t)
```

**要点**：
- hook 变量用 `defvar`，docstring 说明运行时机
- 用 `#'` 引用函数（便于 `add-hook` 去重与 `remove-hook`）
- 匿名 lambda 加 hook 后无法移除，除非存下引用
- `add-hook` 的 `LOCAL` 参数（第三个）设为 `t` 表示 buffer-local
- `run-hooks` / `run-mode-hooks` 区别：后者按 `:after-hook` 顺序并处理 `delayed-mode-hooks`

## 5. 定义 mode

### 5.1 minor mode

```elisp
;;;###autoload
(define-minor-mode foo-mode
  "Toggle Foo mode in the current buffer.

When Foo mode is enabled, ..."
  :lighter " Foo"
  :keymap foo-mode-map
  :group 'foo
  (if foo-mode
      (foo--enable)
    (foo--disable)))
```

`define-minor-mode` 自动生成：
- 变量 `foo-mode`
- 命令 `foo-mode`（可 `M-x` 调用，切换）
- `foo-mode-hook`
- `foo-mode-map`（若未自行定义）

**要点**：
- `:lighter` 是 modeline 上的指示；用 `(:eval ...)` 可动态
- `:global t` 表示全局 minor mode
- 用 `:initialize` 或 `:after-hook` 处理额外时机
- **不要**在 body 里手写 `(setq foo-mode ...)`，`define-minor-mode` 已处理

### 5.2 major mode

```elisp
;;;###autoload
(define-derived-mode foo-mode prog-mode "Foo"
  "Major mode for editing Foo files.

\\{foo-mode-map}"
  :group 'foo
  (setq-local comment-start "# ")
  (setq-local comment-end "")
  (setq-local font-lock-defaults '(foo-font-lock-keywords))
  (add-hook 'after-change-functions #'foo--after-change nil t))
```

**要点**：
- 优先 `define-derived-mode`，它自动处理 keymap、syntax table、abbrev table、
  `foo-mode-hook` 与 parent 的继承
- docstring 里 `\\{foo-mode-map}` 会展开为完整键位表
- 用 `setq-local` 而非 `setq` 设置 buffer 局部变量
- 文件关联：

```elisp
;;;###autoload
(add-to-list 'auto-mode-alist '("\\.foo\\'" . foo-mode))
```

## 6. autoload

### 6.1 autoload cookie

```elisp
;;;###autoload
(defun foo-entry-point ()
  "Entry point, loaded on demand."
  (interactive)
  ...)
```

`;;;###autoload` 后紧跟的 form 会被收进 autoload 文件，首次调用时才加载整个包。

### 6.2 显式 autoload

```elisp
(autoload 'foo-func "foo" "Do something." t)
```

### 6.3 何时用

- `M-x` 可见的命令、`auto-mode-alist` 条目、hook 里要调的函数
- **不要**给内部辅助函数加，会膨胀 autoload 文件

## 7. 错误处理与自定义错误

```elisp
(define-error 'foo-error "Foo error")
(define-error 'foo-parse-error "Foo parse failure" 'foo-error)

(defun foo-parse (str)
  "Parse STR into a list.
Signal `foo-parse-error' if STR is malformed."
  (unless (stringp str)
    (signal 'wrong-type-argument (list 'stringp str)))
  (condition-case err
      (read str)
    (error
     (signal 'foo-parse-error (list str (error-message-string err))))))
```

**要点**：
- `signal` 抛错误，`condition-case` 捕获
- 自定义错误用 `define-error`，可建继承层次
- 错误数据用 list，便于 `error-message-string` 格式化
- 面向用户的错误用 `user-error`（不打印 backtrace）

```elisp
(user-error "No file at %s" path)
```

## 8. 宏

```elisp
(defmacro foo-with-current-buffer (buffer &rest body)
  "Eval BODY in BUFFER, restoring the current buffer afterwards."
  (declare (indent 1) (debug t))
  `(with-current-buffer ,buffer
     ,@body))
```

**要点**：
- `(declare (indent N) (debug FORM))` —— `indent` 控制缩进（`0` 表示 body 不额外缩进），
  `debug` 用 `t` 或 `&rest` 形式描述 edebug 如何插桩
- 生成临时符号用 `(gensym)` 或 `make-symbol`，避免变量捕获
- 需要多次求值参数时先 `let` 绑定
- 简单逻辑优先写函数；宏仅在需要控制求值时用

## 9. 面向对象的替代（cl-lib）

Emacs 无内建类系统（`EIEIO` 是可选包）。多数场景用 `cl-defstruct`：

```elisp
(require 'cl-lib)

(cl-defstruct foo-item
  (name "" :type string)
  (size 0 :type integer)
  (data nil))

(let ((it (make-foo-item :name "a" :size 3)))
  (foo-item-name it))         ; => "a"
```

配套 `cl-defgeneric` / `cl-defmethod` 可做多态：

```elisp
(cl-defgeneric foo-render (item)
  "Render ITEM to a string.")

(cl-defmethod foo-render ((item foo-item))
  (format "%s (%d)" (foo-item-name item) (foo-item-size item)))
```

## 10. 包的元数据与打包

```elisp
;;; foo.el --- Do foo things  -*- lexical-binding: t; -*-

;; Author: Your Name <you@example.com>
;; Maintainer: Your Name <you@example.com>
;; Version: 1.0.0
;; Package-Requires: ((emacs "27.1") (seq "2.20"))
;; Keywords: tools convenience
;; URL: https://github.com/you/foo
```

- `Package-Requires` 必须列出**所有**非内置依赖
- `Keywords` 从标准列表选（`convenience`、`tools`、`languages`、`faces` 等）
- 单文件包直接提交 `.el`；多文件包用 `foo-pkg.el` 描述
- 末行 `(provide 'foo)`
