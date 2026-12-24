# Emacs Lisp 编码规范

参考社区规范（Bozhidar Batsov 的 Emacs Lisp Style Guide）与 GNU Emacs 自身约定。
面向"写得像 Emacs 核心代码"。

## 1. 文件结构

```elisp
;;; foo.el --- 一句话简介  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Your Name

;; Author: Your Name <you@example.com>
;; Version: 1.0.0
;; Package-Requires: ((emacs "27.1"))
;; Keywords: convenience

;;; Commentary:

;; 较长的说明，包括用法示例。
;;
;;     (require 'foo)
;;     (foo-do-something)

;;; Code:

(defgroup foo nil
  "Foo 相关设置。"
  :group 'convenience
  :prefix "foo-")

;; ... 实现 ...

(provide 'foo)
;;; foo.el ends here
```

**要点**：
- 第一行必须含 `-*- lexical-binding: t; -*-`（除极老代码兼容场景）
- 末行 `;;; foo.el ends here`
- `;;; Commentary:` 与 `;;; Code:` 是分隔标记，便于 outline 折叠
- `Package-Requires` 的 Emacs 版本要真实

## 2. 命名与前缀

| 对象 | 规则 | 示例 |
|---|---|---|
| 内部函数 | `包名-动作` | `foo-do-thing` |
| 私有函数 | 双连字符 | `foo--internal-helper` |
| 用户命令 | `包名-动词`，可加 `/` | `foo/insert-thing` |
| 变量 | `包名-名词` | `foo-max-size` |
| 常量 | `包名-名词` | `foo-default-name` |
| 面部 | `包名-用途-face` | `foo-heading-face` |
| 键位映射 | `包名-mode-map` | `foo-mode-map` |
| hook | `包名-mode-hook` | `foo-mode-hook` |
| minor-mode | `包名-mode` | `foo-mode` |

**禁止**：无前缀的全局函数/变量（会污染命名空间）、把函数塞进别人的前缀。

**保留前缀**：`my-` 属个人配置；写可分发包时用自己的包名前缀。

## 3. Docstring 规范

### 3.1 基本要求

- 每个 `defun`、`defmacro`、`defvar`、`defcustom`、`defmacro` 都要有 docstring
- 用**完整句子**，首字母大写，句号结尾
- 用**祈使语气**：写 "Return the ..." 而非 "Returns the ..."
- 参数用 **UPCASE** 提及，按实际使用顺序排列
- **不要**缩进后续行（`C-h f` 显示会变形）
- 首行应能独立说明函数作用（`C-h f` 列表里显示首行）

```elisp
;; 好
(defun foo-add (A B)
  "Add A and B, returning the sum as an integer.
Signals an error if either argument is not a number."
  (+ A B))

;; 差：无 docstring、语法含混、参数未提及
(defun foo-add (a b) (+ a b))
```

### 3.2 变量 docstring

`defvar` / `defcustom` 的 docstring 用**陈述语气**（因为它描述的是一个事实状态）：

```elisp
(defcustom foo-max-size 100
  "Maximum size, in bytes, of buffers that `foo-process' will handle.
Larger buffers are skipped."
  :type 'integer)
```

### 3.3 特殊标记

- 反引号引用符号：`` `foo-function' ``
- 大段引用代码用缩进，不要用 `;;`
- 命令行参数、文件名等可 `\n` 换行展示

## 4. 代码布局

### 4.1 缩进

交给 Emacs 的 `emacs-lisp-mode` 自动缩进（`indent-region` / `C-M-\`）。
不要手写空格去对齐。

### 4.2 行长

目标 ≤ 80 列，允许到 100。超长表达式换行。

### 4.3 括号

**不要**把闭括号堆到单独一行（与 C 风格不同）：

```elisp
;; 好
(when condition
  (do-something)
  (do-other))

;; 差
(when condition
  (do-something)
  (do-other)
  )
```

### 4.4 空行

- 顶层 form 之间空一行
- 相关的小函数可紧邻

## 5. 函数定义

### 5.1 交互函数

```elisp
(defun foo-insert-date (&optional arg)
  "Insert the current date at point.
With ARG, insert the date and time."
  (interactive "P")
  (insert (format-time-string
           (if arg "%Y-%m-%d %H:%M:%S" "%Y-%m-%d"))))
```

- `(interactive)` 紧跟 docstring，位于函数体最前
- `(interactive "P")` 取 `C-u` 前缀
- docstring 里说明交互行为

### 5.2 参数顺序

按重要性递减：必选参数在前，`&optional` 次之，`&rest` 最后。

### 5.3 返回值

docstring 说明返回什么。谓词函数返回 `t` / `nil`（不要返回非 nil 的其他值）。

## 6. 变量定义

```elisp
;; 可配置项：用 defcustom，带 type 和 group
(defcustom foo-delay 0.5
  "Seconds to wait before `foo-activate' runs.
A value of 0 disables the delay."
  :type 'number
  :group 'foo)

;; 内部状态：用 defvar，不要 defcustom
(defvar foo--cache nil
  "Internal cache of processed items.  Do not set directly.")
```

| 场景 | 用 |
|---|---|
| 用户应能自定义 | `defcustom`（带 `:type`、`:group`） |
| 内部状态 | `defvar` |
| 常量 | `defconst` |
| 缓冲局部 | `defvar-local`（或 `make-local-variable`） |
| 可安全设为文件变量 | `:safe` 属性 |

## 7. 宏

```elisp
(defmacro foo-with-timer (&rest body)
  "Run BODY and return the elapsed time in seconds."
  (declare (indent 0) (debug t))
  `(let ((start (float-time)))
     ,@body
     (- (float-time) start)))
```

- 用 `declare` 标注 `indent` 和 `debug`，否则 `edebug` 与缩进会出错
- 生成的符号用 `gensym` 或 `foo--name` 避免捕获
- 简单场景优先用函数而非宏

## 8. 错误处理

```elisp
(condition-case err
    (foo-risky-operation)
  (file-error
   (message "Cannot read file: %s" (error-message-string err))
   nil)
  (error
   (message "Unexpected failure: %s" (error-message-string err))
   nil))
```

- 从**最具体**的 error 类型开始，`error` 放最后
- `err` 是 `(SYMBOL . DATA)`，用 `error-message-string` 取可读文本
- 不要 `(condition-case nil ... (error nil))` 吞掉所有错误 —— 会掩盖 bug
- 自定义错误类型用 `define-error`

## 9. 兼容性

- 用 `(require 'x)` 而非 `(load "x")`
- 检查函数存在：`(fboundp 'new-function)`；检查变量：`(boundp 'new-var)`
- 检查版本：`(when (version< emacs-version "28.1") ...)`
- 提供 fallback 实现而非直接报错

## 10. 反模式速查

| 反模式 | 问题 | 改法 |
|---|---|---|
| `(lambda ...)` 硬引用 | 阻碍字节编译 | 用 `#'(lambda ...)` 或具名函数 |
| 无前缀全局符号 | 命名空间污染 | 加包名前缀 |
| 无 docstring | `C-h f` 无信息 | 补 docstring |
| `(condition-case nil ... (error nil))` | 掩盖错误 | 指定具体错误类型 |
| `(setq` 用于定义新变量 | 作用域不清 | 用 `defvar` |
| `(if (not x) a b)` | 冗余 | `(if x b a)` |
| `(when x (progn ...))` 里单表达式 | 冗余 | 直接 `(when x ...)` |
| 手写字符串拼接路径 | 跨平台出错 | `expand-file-name` / `file-name-concat` |
| `(car (cdr x))` | 冗余 | `(cadr x)` 或 `(nth 1 x)` |
| `(concat a "")` | 冗余 | `a` |
| 用 `message` 做用户可见输出 | 会进 `*Messages*` | 考虑 `display-warning` 或返回字符串 |
