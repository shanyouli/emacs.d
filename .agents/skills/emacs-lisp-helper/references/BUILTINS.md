# 内置库速查

优先用内置，避免重复造轮子。表中标注最低 Emacs 版本（不确定的已注明）。

## 1. 列表与序列：seq.el（25.1+）

统一处理 list / vector / string。

```elisp
(seq-filter #'cl-evenp '(1 2 3 4))        ; => (2 4)
(seq-remove #'cl-evenp '(1 2 3 4))        ; => (1 3)
(seq-map #'1+ '(1 2 3))                   ; => (2 3 4)
(seq-mapcat (lambda (x) (list x x)) '(1 2)) ; => (1 1 2 2)
(seq-reduce #'+ '(1 2 3) 0)               ; => 6
(seq-find #'cl-oddp '(2 4 5 6))           ; => 5
(seq-position '(a b c) 'b)                ; => 1
(seq-contains-p '(a b c) 'b)              ; => t
(seq-some #'cl-evenp '(1 3 4))            ; => t（返回第一个真值）
(seq-every-p #'cl-evenp '(2 4))           ; => t
(seq-sort #'< '(3 1 2))                   ; => (1 2 3)
(seq-uniq '(1 2 1 3))                     ; => (1 2 3)
(seq-take '(1 2 3 4) 2)                   ; => (1 2)
(seq-drop '(1 2 3 4) 2)                   ; => (3 4)
(seq-take-while #'cl-oddp '(1 3 2))       ; => (1 3)
(seq-drop-while #'cl-oddp '(1 3 2))       ; => (2)
(seq-group-by #'cl-evenp '(1 2 3 4))      ; => ((t 2 4) (nil 1 3))
(seq-partition '(1 2 3 4 5) 2)            ; => ((1 2) (3 4) (5))
(seq-into '(1 2 3) 'vector)               ; => [1 2 3]
(seq-empty-p nil)                         ; => t
(seq-length '(1 2 3))                     ; => 3
(seq-max '(1 5 3))                        ; => 5
(seq-min '(1 5 3))                        ; => 1
(seq-concatenate 'list '(1 2) '(3 4))     ; => (1 2 3 4)
```

**变体后缀**：`seq-filter` 有 `seq-filter!`（破坏性，慎用）。

## 2. Common Lisp 兼容：cl-lib.el

需 `(require 'cl-lib)`。前缀 `cl-`，与老 `cl.el` 区分。

### 2.1 判断与算术

```elisp
(cl-evenp 4)          (cl-oddp 3)
(cl-plusp 1)          (cl-minusp -1)
(cl-signum -5)        ; => -1
(cl-gcd 12 18)        ; => 6
(cl-lcm 4 6)          ; => 12
(cl-abs -3)           ; => 3
(cl-floor 7 2)        ; => 3
(cl-ceiling 7 2)      ; => 4
(cl-round 2.5)        ; => 2（银行家舍入）
(cl-truncate 2.7)     ; => 2
(cl-incf x 2)         (cl-decf x 2)     ; 可原地修改
(cl-letf (((car place) val)) ...)       ; 可设 place
```

### 2.2 列表

```elisp
(cl-first '(1 2 3))       ; => 1
(cl-second '(1 2 3))      ; => 2
(cl-rest '(1 2 3))        ; => (2 3)
(cl-last '(1 2 3))        ; => (3)（注意：返回 list）
(cl-butlast '(1 2 3))     ; => (1 2)
(cl-nth 1 '(a b c))       ; => b
(cl-subseq '(1 2 3 4) 1 3) ; => (2 3)
(cl-remove 2 '(1 2 3 2))  ; => (1 3)
(cl-remove-if #'cl-evenp '(1 2 3 4)) ; => (1 3)
(cl-remove-duplicates '(1 2 1))      ; => (1 2)
(cl-delete-duplicates '(1 2 1))      ; => (1 2)，破坏性
(cl-find 3 '(1 2 3))      ; => 3
(cl-find-if #'cl-evenp '(1 2 3))     ; => 2
(cl-position 2 '(1 2 3))  ; => 1
(cl-count 2 '(1 2 2))     ; => 2
(cl-sort '(3 1 2) #'<)    ; 破坏性排序
(cl-stable-sort '(3 1 2) #'<)
(cl-merge 'list '(1 3) '(2 4) #'<)   ; => (1 2 3 4)
(cl-union '(1 2) '(2 3))  ; => (1 2 3)
(cl-intersection '(1 2) '(2 3))      ; => (2)
(cl-set-difference '(1 2 3) '(2))    ; => (1 3)
(cl-adjoin 1 '(2 3))      ; => (1 2 3)
(cl-pushnew x place)      ; 不存在才 push
(cl-mapcar #'1+ '(1 2 3))
(cl-mapc (lambda (x) (message "%s" x)) '(1 2))
(cl-reduce #'+ '(1 2 3))
(cl-some #'cl-evenp '(1 3 4))   ; => t
(cl-every #'cl-evenp '(2 4))    ; => t
(cl-loop for i from 1 to 3 collect i)  ; => (1 2 3)
(cl-loop for x in '(1 2 3) sum x)      ; => 6
(cl-loop while (foo) collect (bar))
(cl-loop repeat 3 collect 'x)          ; => (x x x)
(cl-loop for (k . v) in alist collect k)
```

**注意**：`cl-last` 返回 list 不是元素，取最后一个元素用 `(car (last x))` 或 `seq-elt`。

### 2.3 字符串

```elisp
(cl-substitute ?b ?a "banana")   ; => "bbnbnb"（字符替换）
(cl-remove ?a "banana")          ; => "bnn"
(cl-remove-duplicates "aabb" :test #'char-equal)
(cl-strings-concat "a" "b")      ; 老式；新代码用 string-join
```

### 2.4 结构体与泛型

```elisp
(cl-defstruct point x y)
(cl-defgeneric draw (shape))
(cl-defmethod draw ((s point)) ...)
```

### 2.5 其他

```elisp
(cl-assert (> x 0) nil "x must be positive: %s" x)
(cl-print-circle)      ; 循环结构打印
(cl-values / cl-multiple-value-bind)   ; 多返回值
```

## 3. 映射表：map.el

统一处理 alist / plist / hash-table。

```elisp
(map-elt '((a . 1)) 'a)              ; => 1
(map-elt '(:a 1) 'a)                 ; => 1
(map-elt (make-hash-table) 'a)       ; => nil

(map-keys '((a . 1) (b . 2)))        ; => (a b)
(map-values '((a . 1) (b . 2)))      ; => (1 2)
(map-apply #'cons '((a . 1)))        ; => ((a . 1))
(map-insert (make-hash-table) 'a 1)  ; 返回更新后的 map
(map-delete '((a . 1)) 'a)           ; 返回新 map
(map-contains-key '((a . 1)) 'a)     ; => t
(map-length '((a . 1)))              ; => 1
(map-empty-p nil)                    ; => t
(map-merge 'list '((a . 1)) '((b . 2)))
(map-nested-elt '((a (b . 1))) '(a b))  ; => 1
(map-do (lambda (k v) ...) '((a . 1)))
(mapcan (lambda (x) (list x x)) '(1 2))
```

**要点**：`map-*` 是非破坏性的，返回新对象；`map-into` 才写入原对象。

## 4. 字符串：subr-x / 内建

`subr-x` 多数函数已内建，无需显式 require（新版 Emacs）。

```elisp
(string-empty-p "")                  ; => t
(string-blank-p "  ")                ; => t
(string-trim "  x  ")                ; => "x"
(string-trim-left "  x")             (string-trim-right "x  ")
(string-remove-prefix "foo-" "foo-bar")  ; => "bar"
(string-remove-suffix ".el" "foo.el")    ; => "foo"
(string-join '("a" "b") "-")         ; => "a-b"
(string-pad "x" 3)                   ; => "  x"
(string-pad-right "x" 3)             ; => "x  "
(string-chop-newline "a\n")          ; => "a"
(string-lines "a\nb\n")              ; => ("a" "b")
(string-replace "a" "b" "aa")        ; => "bb"
(string-split "a,b" ",")             ; => ("a" "b")
(split-string "a,b" ",")             ; 同上（老写法）
(string-prefix-p "ab" "abc")         ; => t
(string-suffix-p "bc" "abc")         ; => t
(string-match-p "a" "abc")           ; => t（无副作用，推荐）
(string-trim (shell-command-to-string "ls"))
(format "%s-%d" "a" 1)               ; => "a-1"
(number-to-string 42)
(string-to-number "42")
(upcase "abc")  (downcase "ABC")  (capitalize "abc")
(concat "a" "b")                     ; => "ab"
(substring "hello" 1 3)              ; => "el"
(truncate-string-to-width "hello" 3) ; => "hel"（按显示宽度）
(string-width "中文")                ; => 4（显示列数）
```

**注意**：`string-width` 与 `length` 不同，中文算 2 列。

## 5. 正则：rx.el

用 s-expression 写正则，避免转义地狱。

```elisp
(rx bol (group (+ (any "0-9"))) eol)     ; => "^\\([0-9]+\\)$"
(rx (or "cat" "dog"))                    ; => "\\(?:cat\\|dog\\)"
(rx line-start (zero-or-more nonl) line-end)
(rx (seq "foo" (optional "-" (+ digit))))
(rx (repeat 2 4 (any "a-z")))
(rx word-start (+ word) word-end)
(rx (group-n 1 (+ digit)) "." (group-n 2 (+ digit)))
(rx (syntax whitespace))
(rx (not (any " \t")))
(rx (minimal-match (+ nonl)))            ; 非贪婪
```

### 常用变量

| 变量 | 匹配 |
|---|---|
| `digit` / `nonl` / `nonascii` | 数字 / 非换行 / 非 ASCII |
| `any` / `not` / `or` / `seq` | 字符集 / 取反 / 或 / 连接 |
| `+` `*` `?` `=` | 1+ / 0+ / 0-1 / 恰好（配 `repeat`） |
| `group` / `group-n` / `backref` | 捕获组 |
| `line-start` / `line-end` / `bol` / `eol` | 行首尾 / 串首尾 |
| `word-start` / `word-end` / `word-boundary` | 词边界 |
| `string-start` / `string-end` | 字符串首尾 |
| `minimal-match` / `maximal-match` | 贪婪控制 |
| `syntax` | 语法类（whitespace/word/punctuation/…） |

### 编译与使用

```elisp
(let ((re (rx bol (+ digit) eol)))
  (string-match-p re "123"))    ; => t

;; 预编译（热路径）
(defconst my-number-re (rx bol (+ digit) eol))
```

**优点**：`rx` 编译期就能发现语法错误，比字符串正则安全。

## 6. 缓冲区与文本属性

```elisp
(buffer-substring-no-properties beg end)   ; 取文本不带属性
(buffer-substring beg end)                 ; 带属性
(get-text-property pos 'face)              ; 查属性
(put-text-property beg end 'face 'bold)    ; 设属性
(add-text-properties beg end '(face bold)) ; 批量设
(remove-text-properties beg end '(face nil))
(next-single-property-change pos 'face)
(text-property-any beg end 'face 'bold)
(with-silent-modifications ...)            ; 改 buffer 不标为已修改
(save-restriction (narrow-to-region beg end) ...)
```

## 7. 位置与搜索

```elisp
(save-excursion (goto-char (point-min)) ...)
(save-restriction ...)
(point)  (point-min)  (point-max)
(line-beginning-position)  (line-end-position)
(forward-line 1)  (beginning-of-line)  (end-of-line)
(skip-chars-forward " \t")  (skip-chars-backward " \t")
(search-forward "x" nil t)              ; t = 不报错
(re-search-forward rx nil t)
(search-backward "x" nil t)
(re-search-backward rx nil t)
(save-match-data ...)                   ; 保护 match data
(match-string 1)  (match-beginning 0)  (match-end 0)
(thing-at-point 'symbol)  (thing-at-point 'word)  (thing-at-point 'sexp)
(thing-at-point 'url)  (thing-at-point 'filename)
(bounds-of-thing-at-point 'symbol)
```

**要点**：`re-search-forward` 会改 `match-data`；在 hook 或 timer 里务必 `save-match-data`。

## 8. 文件与路径

```elisp
(expand-file-name "foo" dir)            ; 展开相对路径
(file-name-concat "a" "b")              ; 28.1+，安全拼接
(file-name-directory "/a/b/c")          ; => "/a/b/"
(file-name-nondirectory "/a/b/c")       ; => "c"
(file-name-extension "a.el")            ; => "el"
(file-name-base "a.el")                 ; => "a"
(file-name-absolute-p "/a")             ; => t
(file-exists-p "/a")  (file-directory-p "/a")
(file-regular-p "/a")  (file-readable-p "/a")
(file-truename "/a")                    ; 解析符号链接
(directory-files dir nil "\\.el\\'")    ; 列目录
(directory-files-recursively dir "\\.el\\'")  ; 递归（25.1+）
(make-directory dir t)                  ; t = 递归创建
(delete-directory dir t)                ; t = 递归删除（危险）
(copy-file src dst t)                   ; t = 覆盖
(rename-file src dst t)
(insert-file-contents file)             ; 插到当前 buffer
(with-temp-file f (insert "x"))         ; 原子写
(make-temp-file "prefix")
(file-relative-name "/a/b" "/a")        ; => "b"
(locate-library "foo")                  ; 找库文件
(executable-find "git")                 ; 找可执行文件
```

**要点**：用 `expand-file-name` 而非手工 `concat`；`with-temp-file` 保证原子写入。

## 9. 进程

```elisp
(make-process :name "p" :buffer "*out*" :command '("ls" "-l"))
(start-process "p" "*out*" "ls" "-l")
(call-process "ls" nil t nil "-l")       ; 同步，输出到当前 buffer
(shell-command-to-string "ls -l")        ; 同步，返回字符串
(process-live-p proc)
(process-status proc)                    ; run/exit/signal/stop
(delete-process proc)
(set-process-sentinel proc (lambda (p e) ...))
(set-process-filter proc (lambda (p s) ...))
(accept-process-output proc 1)           ; 等待输出，秒
```

`call-process` 参数顺序：`(PROGRAM &optional INFILE DESTINATION DISPLAY &rest ARGS)`。
`DESTINATION` 为 `t` 表示当前 buffer，`0` 表示丢弃，字符串表示文件名。

## 10. 杂项常用

```elisp
;; 时间
(format-time-string "%Y-%m-%d %H:%M:%S")
(float-time)                       ; 秒（浮点）
(current-time)  (time-to-seconds (current-time))
(time-add t1 t2)  (time-subtract t1 t2)  ; 27.1+
(seconds-to-time 60)

;; 数值
(random 100)  (float (random 100))
(round 2.5)  (floor 2.9)  (ceiling 2.1)  (truncate 2.9)
(abs -3)  (mod 7 3)  (expt 2 10)  (sqrt 16)

;; 符号
(intern "foo")  (symbol-name 'foo)  (make-symbol "foo")
(fboundp 'foo)  (boundp 'foo)  (functionp 'foo)
(indirect-function 'foo)           ; 解析别名

;; 哈希表
(make-hash-table :test 'equal)
(puthash k v tbl)  (gethash k tbl)  (remhash k tbl)
(maphash (lambda (k v) ...) tbl)
(hash-table-keys tbl)  (hash-table-values tbl)  ; 25.1+

;; 显示与消息
(message "x=%s" x)
(display-warning 'foo "msg" :warning)
(user-error "Bad input: %s" x)
(princ "x")  (prin1 x)  (pp x)     ; pp 需 (require 'pp)
(format "%S" x)                     ; 可读表示

;; 随机与集合
(cl-random 10)
(seq-random-elt '(1 2 3))           ; 26.1+
```

## 11. 版本标注速查

| 特性 | 最低版本 |
|---|---|
| `seq.el` | 25.1 |
| `map.el` | 25.1 |
| `directory-files-recursively` | 25.1 |
| `hash-table-keys` | 25.1 |
| `string-trim` 等 subr-x | 24.4 |
| `file-name-concat` | 28.1 |
| `time-add` / `time-subtract` | 27.1 |
| `treesit` | 29.1 |
| `seq-random-elt` | 26.1 |
| `string-replace` | 24.4 |
| `thread-first` / `thread-last` | 25.1 |
| `if-let` / `when-let` | 25.1（`when-let*` 26.1） |
| `setopt` | 29.1 |

**注**：`thread-first` / `thread-let` 需 `(require 'subr-x)`（老版本）。
