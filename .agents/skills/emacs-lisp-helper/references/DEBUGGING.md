# 调试与排错

## 1. 快速定位顺序

按成本递增，多数问题在前两步解决：

1. **括号平衡** → `check-parens`
2. **字节编译警告** → `byte-compile-file`
3. **运行时错误** → `toggle-debug-on-error` + 复现
4. **单步跟踪** → `edebug`
5. **行为异常（无报错）** → `debug-on-entry` / `trace-function`

## 2. 语法与括号

### 2.1 check-parens

```elisp
;; 交互式
M-x check-parens

;; 批处理
emacs --batch --eval '(progn (find-file "foo.el") (check-parens))'
```

无输出 = 通过；有错会跳到不匹配处。**先跑这个**，多数"莫名报错"是括号问题。

### 2.2 常见括号陷阱

| 陷阱 | 表现 |
|---|---|
| 字符串里的未转义 `"` | 后续全被当字符串，报 "End of file during parsing" |
| 注释里的 `(` | 不影响；但 `#|...|#` 块注释里的会影响 |
| 字符字面量 `?(` | 正常；`?( ` 后面多空格可能被误读 |
| docstring 里未转义的 `\` | `"\d"` 之类会吞字符，报 invalid-read-syntax |
| 半角/全角括号混用 | 全角 `（）` 不被识别为括号 |

### 2.3 定位不匹配

```elisp
;; 跳到 sexp 结尾
M-x forward-sexp        ; C-M-f
M-x backward-sexp       ; C-M-b

;; 查看当前 sexp
M-x eval-last-sexp      ; C-x C-e（在 sexp 末尾）
```

## 3. 字节编译

### 3.1 编译并看警告

```elisp
M-x byte-compile-file          ; 编译当前文件
M-x byte-recompile-directory   ; 编译整个目录
```

批处理：

```bash
emacs --batch -f batch-byte-compile foo.el
```

### 3.2 常见警告及含义

| 警告 | 含义 | 处理 |
|---|---|---|
| `reference to free variable 'foo'` | 用了未 `defvar` 的变量 | 加 `defvar`，或确认拼写 |
| `assignment to free variable` | 给未声明变量赋值 | 加 `defvar`（`setq` 新变量） |
| `the function 'foo' is not known to be defined` | 函数未声明 | `declare-function` 或 `require` |
| `function 'foo' defined multiple times` | 重复定义 | 删掉多余定义 |
| `Unused lexical variable 'x'` | 参数/let 变量未用 | 加 `_` 前缀或删除 |
| `Unused lexical argument 'x'` | 参数未用 | 改名 `_x` |
| `Lexical argument shadows the dynamic variable x` | 参数名撞上动态变量 | 重命名参数 |
| `docstring has wrong usage of unescaped single quotes` | docstring 里有裸 `'` | 用 `` `foo' `` 或转义 |
| `add-to-list should be called with quoted symbol` | `add-to-list` 参数错 | 见下 |
| `Use 'string-match-p' instead of ...` | 建议用无副作用版本 | 采纳 |
| `obsolete function` | 用了过时函数 | 换新函数 |
| `Warning: defvar ignored because foo is let-bound` | 作用域冲突 | 调整结构 |

### 3.3 `Unused lexical argument` 的处理

```elisp
;; 报 warning
(defun foo-handler (event arg)
  (message "got %s" event))

;; 改法一：下划线前缀
(defun foo-handler (event _arg)
  (message "got %s" event))

;; 改法二：declare ignore
(defun foo-handler (event arg)
  (declare (ignore arg))
  (message "got %s" event))
```

### 3.4 `declare-function` 消除未定义警告

```elisp
(declare-function foo-func "foo" (arg))
```

第三个参数是签名，用于 `check-declare` 校验。

### 3.5 `eval-when-compile` 与 `require`

```elisp
(eval-when-compile (require 'cl-lib))   ; 仅编译期需要
(require 'seq)                          ; 运行期也需要
```

宏定义所在的包必须 `require`（编译期展开需要），否则报宏未定义。

## 4. 运行时调试

### 4.1 打开错误回溯

```elisp
M-x toggle-debug-on-error       ; 或 (setq debug-on-error t)
```

出错时弹出 `*Backtrace*`，含调用栈与参数值。

**从下往上读**：最底部是触发点，往上是被调用链。

### 4.2 调试特定错误

```elisp
;; 只在特定错误类型时进入调试器
(setq debug-on-error '(foo-error))

;; 只对特定信号调试
(setq debug-on-signal t)
```

### 4.3 debug-on-entry

函数一被调用就进入调试器，不管是否出错：

```elisp
M-x debug-on-entry RET foo-function RET
M-x cancel-debug-on-entry RET foo-function RET
```

适合"函数被调用了但结果不对"。

### 4.4 debug-on-message

```elisp
(setq debug-on-message "特定消息正则")
```

某条 message 出现时中断，用于定位"谁打印了这条消息"。

## 5. edebug 单步调试

### 5.1 使用

1. 打开函数定义所在文件
2. 光标移到 `defun` 上，`M-x edebug-defun`（或 `C-u C-M-x`）
3. 调用该函数，自动进入单步界面

### 5.2 常用按键（`edebug-mode`）

| 键 | 作用 |
|---|---|
| `SPC` | 下一步（进入函数调用） |
| `n` | 下一步（跳过函数调用） |
| `f` | 前进（跳到更深层） |
| `c` | 继续执行到断点/结束 |
| `i` | 进入当前 sexp 内部 |
| `o` | 跳出当前 sexp |
| `e` | 求值表达式（minibuffer） |
| `E` | 求值表达式（结果插到 buffer） |
| `p` | 求值并打印 |
| `b` | 设置断点 |
| `u` | 取消断点 |
| `d` | 跳入（不计步） |
| `h` | 跳到当前位置 |
| `q` | 退出 |
| `T` | 显示 trace（调用历史） |

### 5.3 添加观察点

```elisp
(defun foo-process (x)
  (edebug "x=%S" x)     ; 只在 edebug 下生效的打印
  (* x 2))
```

### 5.4 让宏可被 edebug

宏必须有 `(declare (debug ...))`，否则 edebug 无法插桩：

```elisp
(defmacro foo-when (cond &rest body)
  (declare (debug t))
  `(when ,cond ,@body))
```

## 6. 性能与热点

### 6.1 基准测试

```elisp
(benchmark-run 1000
  (foo-expensive-operation))
;; => (耗时秒数 GC次数 GC总耗时)

(benchmark-run-compiled 1000 ...)
```

### 6.2 profiler

```elisp
M-x profiler-start RET cpu RET
;; 操作
M-x profiler-report
M-x profiler-stop
```

报告可排序（`C-c C-c`）与展开。

### 6.3 定位卡顿

```elisp
;; 记录长耗时操作
(setq warning-minimum-level :debug)
(with-timeout ...)
```

### 6.4 常见性能陷阱

| 陷阱 | 改法 |
|---|---|
| 循环里 `(setq s (concat s x))` | 收集到 list 后 `apply #'concat` |
| 循环里 `re-search-forward` 每次重建 regexp | 把 regexp 提到循环外 |
| 频繁 `(buffer-string)` | 用 `buffer-substring-no-properties` 并限制范围 |
| `(add-to-list 'x v)` 在热路径 | 用 `push` + `delete-dups` |
| font-lock 里做重活 | 用 `save-match-data`、限制范围、`lazy-highlight` |
| 用 `seq-filter` + `seq-map` 多趟 | 用 `seq-reduce` 或单趟 `dolist` |

## 7. 交互式排查

### 7.1 查看变量/函数

```elisp
M-x describe-variable RET foo-var RET   ; C-h v
M-x describe-function RET foo-func RET  ; C-h f
M-x describe-key RET C-c f RET          ; C-h k —— 看键位绑到哪
M-x where-is RET foo-func RET           ; 反向查键位
```

### 7.2 在运行中的 Emacs 里求值

```elisp
M-x eval-expression RET (+ 1 2) RET      ; M-:
M-x eval-buffer                          ; 重新加载当前文件
M-x eval-region                          ; 求值选中区域
```

`*scratch*` buffer 里 `C-j`（`eval-print-last-sexp`）可直接看结果。

### 7.3 从命令行连到运行中的 Emacs

```bash
emacsclient --eval '(message "hello")'
emacsclient --eval '(buffer-name)'
emacsclient -e '(foo-function)'
```

需要 Emacs 里 `M-x server-start`（或用 `--daemon` 启动）。

**注意**：这会真实修改运行中的会话状态，调试前想清楚副作用。

### 7.4 查看加载状态

```elisp
(featurep 'foo)          ; 包是否已加载
(locate-library "foo")   ; 实际加载的是哪个文件
(load-history)           ; 加载历史（谁定义了某函数）
```

## 8. 常见陷阱

### 8.1 动态 vs 词法绑定

```elisp
;; 无 lexical-binding 时，闭包捕获的是变量名而非值
(defun make-adders ()
  (let ((fns nil))
    (dolist (i '(1 2 3))
      (push (lambda () i) fns))   ; 动态绑定下全返回 3
    (nreverse fns)))

;; 加文件头 -*- lexical-binding: t; -*- 后正确返回 (1 2 3)
```

**结论**：所有新文件都该加 `lexical-binding: t`。

### 8.2 求值顺序与副作用

```elisp
;; 参数求值顺序未定义（实际左到右，但不要依赖）
(foo (bar) (baz))
```

### 8.3 `setq` vs `setq-default`

- `setq` 修改当前 buffer 的局部值（若无则改全局）
- `setq-default` 只改全局默认值，不影响已有 buffer-local 值
- 对已有 buffer-local 的变量用 `setq` 才生效

### 8.4 `add-hook` 与 lambda

```elisp
;; 无法移除
(add-hook 'foo-hook (lambda () ...))

;; 可移除
(defun my-foo-handler () ...)
(add-hook 'foo-hook #'my-foo-handler)
(remove-hook 'foo-hook #'my-foo-handler)
```

### 8.5 `add-to-list` 需要引号

```elisp
(add-to-list 'auto-mode-alist '("\\.foo\\'" . foo-mode))   ; 对
(add-to-list auto-mode-alist ...)                          ; 错
```

### 8.6 字符串里的正则

elisp 正则里 `\\` 才是字面反斜杠：

```elisp
(string-match "\\." "a.b")     ; 匹配字面点
(string-match "." "a.b")       ; 匹配任意字符（包括点）
```

推荐用 `rx` 避免转义地狱：

```elisp
(string-match (rx ".") "a.b")
```

### 8.7 `message` 与 `%` 格式

```elisp
(message "value: %s" x)     ; 对
(message "value: " x)       ; 错，会报错或输出怪结果
(message x)                 ; 可行但会把 % 当格式符
```

### 8.8 缓冲区只读

```elisp
(let ((inhibit-read-only t))
  (erase-buffer))
```

### 8.9 修改 buffer 时移动 point

```elisp
(save-excursion
  (goto-char (point-min))
  (insert "prefix"))
```

修改 buffer 会使 `save-excursion` 保存的 marker 自动调整，但手工存的整数位置不会。

### 8.10 循环中修改正在遍历的列表

```elisp
;; 危险
(dolist (x list) (setq list (delete x list)))

;; 安全：先拷贝或收集后再改
(dolist (x (copy-sequence list)) ...)
```

## 9. 报错信息解读

| 报错 | 常见原因 |
|---|---|
| `End of file during parsing` | 括号不匹配、字符串未闭合 |
| `Invalid read syntax: ")"` | 多余的闭括号 |
| `void-function foo` | 未 `require` 或拼错 |
| `void-variable foo` | 未 `defvar` 或拼错 |
| `wrong-type-argument stringp nil` | 传了 `nil` 给期望字符串的函数 |
| `args-out-of-range` | 索引/位置越界 |
| `Symbol's function definition is void` | 同 `void-function` |
| `Lisp nesting exceeds max-lisp-eval-depth` | 无限递归 |
| `(error "..." ...)` 无上下文 | 打开 `debug-on-error` 看栈 |
| `Autoloading file ... failed to define function` | autoload cookie 位置不对 |

## 10. 排查清单

遇到"不生效/报错"时依次确认：

- [ ] `check-parens` 通过
- [ ] `byte-compile-file` 无新警告
- [ ] 文件确实被加载（`(featurep 'foo)` / `(locate-library "foo")`）
- [ ] 函数/变量确实定义（`fboundp` / `boundp`）
- [ ] 顺序正确（hook 加在 mode 定义前？`require` 在宏使用前？）
- [ ] 值确实被设置（`C-h v` 看当前值 vs 默认值）
- [ ] 没有别的包覆盖（`(symbol-function 'foo)` 看是否被 advice）
- [ ] 版本满足（`emacs-version`、`Package-Requires`）
