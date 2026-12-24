# config.org 清单与索引

用于快速定位配置章节。`config.org` 当前 5,579 行；行数会随编辑变化，本索引优先使用标题文本，具体位置请按当前文件搜索校准。

## 1. 顶层章节

| 章节 | 主题 |
|---|---|
| `* doom 配置` | `init.el` 源块、Doom 模块开关 |
| `* doom 包` | `packages.el` 加载结构与包管理说明 |
| `* 私有库` | `lib/`、`autoload/` 与 CLI 扩展 |
| `* 基础配置` | 基础选项、autoload、默认值、日历 |
| `* UI` | 字体、主题、modeline、tab-bar |
| `* 编辑` | 编辑增强、结构化编辑与 Evil |
| `* 中文输入与编辑` | 输入法、拼音和相关编辑功能 |
| `* 文件管理` | Dired、easy-hugo |
| `* 搜索与补全` | color-rg、Vertico 与大文件搜索 |
| `* AI` | agent-shell、pi 前端 |
| `* 工具` | 终端、阅读、翻译、媒体等 |
| `* 窗口管理` | 窗口相关配置 |
| `* 编程语言配置` | 语言 mode、格式化与 LSP |
| `* Org Mode` | Org 配置、美化、agenda、capture |
| `* Footnotes` | 脚注 |

## 2. 关键章节定位

行号不作为契约；按标题或功能名搜索。

### 2.1 doom 模块与包

- `doom!` 源块、`** 文学编程配置`、`** 接口`、`** 编程语言支持`
- `* doom 包` 下的 `** 加载结构` 和 `** 辅助宏`

### 2.2 基础配置

- `** 使用 elog 记录所有 log 日志`
- `** base 选项配置`
- `** autoload 函数`
- `** 设置一些常用的默认值`
- `** 日历配置` 与 `** 杂项`

### 2.3 UI、编辑与文件管理

- `* UI` 下的 `** 基本配置`、`** 字体配置`、`** 主题的基本配置`、`** modeline`、`** tab-bar`
- `* 编辑` 下的 `** evil`、`** 括号与结构化编辑`
- `* 中文输入与编辑`
- `* 文件管理` 下的 `** Dired`、`** easy-hugo`

### 2.4 搜索、AI 与工具

- `* 搜索与补全` 下的 `** color-rg`、`** Vertico`、`*** 大文件搜索`
- `* AI` 下的 `** agent-shell`、`** pi`
- `* 工具` 下的 `** term 工具`、`** 阅读工具`、`** dwim-shell-command`、`** 字典`、`** 音乐播放`、`** atomic-chrome`
- 未实现占位：`** TODO 截图工具`、`** TODO gif 工具`

### 2.5 编程语言与 Org Mode

- `* 编程语言配置` 下的 `** 纯文本`、`** emacs-lisp`、`** sh`、`** nushell`、`** LSP`
- 语言占位：`** TODO python`、`** TODO nix`
- `* Org Mode` 下的 `** 基本配置`、`** 美化配置`、`** org 图片处理`、`** agenda`、`** org-capture`
- `** TODO 加密块` 当前未启用；Pandoc 导入章节已标记废弃。

## 3. Doom 模块启用清单

模块定义在 `config.org` 的 `doom!` 源块。模块可能随本地 Doom 安装变化；以源块及当前安装为准，不在此复制易过期的完整列表。

## 4. 自定义符号索引

前缀约定：`my-` 为内部符号，`my/` 多用于交互命令。该索引是辅助入口，不保证穷尽或实时；以当前源码中的符号定义与调用点为准。

### 4.1 auto-space（lib/auto-space.el）

| 符号 | 类型 |
|---|---|
| `my-auto-space-mode` | minor-mode |
| `my-auto-space-inhibited-p` | defun |
| `my-auto-space-inhibit-major-modes` | defcustom |
| `my-add-space-between-chinese-and-english` | defun |
| `my-delayed-add-space-between-chinese-and-english` | defun |
| `my-is-chinese-character` | defun |
| `my-is-halfwidth-character` | defun |
| `my-normal-word-before-point-p` | defun |
| `my-space-char` | defvar |

### 4.2 cursor / IME（`config.org`）

| 符号 | 类型 |
|---|---|
| `my-apply-cursor-style` | defun |
| `my-refresh-cursor-color-cache` | defun |
| `my-ime-active-color` | defcustom |
| `my-ime-active-fallback-color` | defcustom |
| `my-ime-face-near-same-color-threshold` | defcustom |
| `my-theme-computed-ime-cursor` | defvar |
| `my-theme-original-cursor` | defvar |

### 4.3 字体 / frame（lib/initframe.el、autoload/initfont.el）

| 符号 | 类型 |
|---|---|
| `my-display-width` / `my-display-height` | defun |
| `my-get-all-display-frame` | defun |
| `my/init-default-frame` | defun |
| `my-init-font` | defun |
| `my-create-fontset-m` | defmacro |
| `my/use-default-font-a` | advice |

### 4.4 LSP 后端切换（`config.org`）

| 符号 | 类型 |
|---|---|
| `my-lsp-default-backend` | defcustom |
| `my-lsp-switch-interactive` | defun（交互） |
| `my-lsp-switch-to-bridge` | defun |
| `my/lsp--backend-available` | defun |
| `my/lsp--current-backend` | defun |
| `my/lsp--eglot-active-p` | defun |
| `my/lsp--lsp-mode-active-p` | defun |
| `my/lsp--start-backend` | defun |
| `my/lsp--stop-all-backends` | defun |
| `my/lsp--switch-backend` | defun |

### 4.5 主题切换（`config.org`）

| 符号 | 类型 |
|---|---|
| `my-dark-themes` / `my-light-themes` | defvar |
| `my--load-theme` | defun |
| `my/random-theme` | defun |
| `my--random-theme-f` | defun |
| `my--pickup-random-color-theme` | defun |

### 4.6 mini-echo / pi 活动（`config.org`）

| 符号 | 类型 |
|---|---|
| `my-pi-echo-phase` | defvar |
| `my-pi-echo-phase-alist` | defvar |
| `my-pi-echo-set-phase` | defun |
| `my-mini-echo-persistent-detect` | defun |

### 4.7 AI（`config.org`）

| 符号 | 类型 |
|---|---|
| `my/ai-shell-command` | defun（交互，调 `pi` CLI） |
| `my/ai-process-sentinel` | defun |

### 4.8 拼音搜索（`config.org`）

| 符号 | 类型 |
|---|---|
| `my-pinyin-search-prefix-char` | defcustom |
| `my-ivy-pinyin-regexp-helper` | defun |
| `my-ivy-pinyin-regexp-string` | defun |
| `my-ivy-pinyin-to-utf8` | defun |
| `my-ivy-re-builder-pinyin` | defun |
| `my-orderless-pinyin-regexp` | defun |

### 4.9 scratch（lib/scratch.el）

| 符号 | 类型 |
|---|---|
| `my-scratch-root-dir` | defvar |
| `my-scratch-language-configs` | defvar |
| `my-scratch-set-language-config` | defun |
| `my-scratch-create-new-entry` | defun |
| `my-scratch-exec-first-available` | defun |
| `my-open-scratch-workspace` | defun |

### 4.10 文件/路径工具（`config.org`）

| 符号 | 类型 |
|---|---|
| `my/browse-this-file` | defun |
| `my/delete-this-file` | defun |
| `my/rename-this-file` | defun |
| `my/revert-this-buffer` | defun |
| `my/consult-ripgrep-current-file` | defun |
| `my-path-expand` / `my-path-join` / `my-path-relative-p` | defun |
| `my-project-ignored-p` | defun |
| `my-set-readonly-for-specific-path` | defun |

### 4.11 treesit（`config.org`）

| 符号 | 类型 |
|---|---|
| `my-use-ts-mode-p` | defun |
| `my-use-treesite-p` | defun |
| `my-treesit-get-recipe` | defun |
| `my-treesit-language-available-p` | defun |
| `my--treesit-load-language` | defun |
| `my/load-treesit` | defun |

### 4.12 Org（`config.org`）

| 符号 | 类型 |
|---|---|
| `my/org-insert-clipboard-image` | defun |
| `my/org-get-week-day-string` | defun |
| `my-org-modern-checkbox-type` | defvar |
| `my/org-roam-filter-by-tag` | defun |
| `my/org-roam-list-notes-by-tag` | defun |
| `my/org-roam-to-html` | defun |
| `my-nov-content-unique-identifier` / `my-nov-setup` | defun |

### 4.13 其他

| 符号 | 类型 |
|---|---|
| `my/forward-word` / `my/backward-word` / `my/forward-block` / `my/backward-block` | defun |
| `my/forward-delete-word` / `my/backward-delete-word` | defun |
| `my/kill-line` / `my/backward-delete-word` | defun |
| `my/bob-error` / `my/eob-error` | defun |
| `my/electric-pair-inhibit` / `my-electric-pair-open-newline-between-pairs-psif-hack` | defun |
| `my-lisp-indent-function` | defun |
| `my-elisp-config-flymake-byte-compile` / `my-elisp-flymake-hook` | defun |
| `my/dwim-shell-commands-zip` / `my/dwim-shell-commands-unzip` | defun |
| `my/dwim-rsync-copy-to-dir` / `my/dwim-rsync-move-to-dir` | defun |
| `my/ghostel-send-C-k-and-kill` | defun |
| `my/acm-toggle-tabnine` | defun |
| `my/change-insert-translate-engine` | defun |
| `my-func/open-and-play-gif-image` | defun |
| `my/puni-backspace` | defun |
| `my/def-jump-go` / `my/def-jump-back` | defun |
| `my-ligatures-init-h` / `my-ligatures-init-buffer-h` | defun |
| `my-evil-temp-status-is-edit-p` | defvar |
| `my-loaded-part-el-list` | defvar |
| `my--user-login-name-v` | defvar |
| `my-n-format` | defvar |
| `my-log` | defun（elog 安全封装，config.org `** 使用 elog 记录所有 log 日志`） |
| `my-log-level` | defvar（默认 `info`，可调 `debug`） |
| `my-log-file` | defvar（`$DOOMDATA/elog.log`） |
| `my-log-enable-file` / `my-log-disable-file` | defun（交互，切换文件持久化） |
| `my-log-view` | defun（交互，打开 `*elog*`） |
| `my-logger` | defvar（elog） |

## 5. 常用检索命令

```bash
cd ~/.config/doom

# 查日志插桩分布（INFO=章节进入，DEBUG=高风险点，ERROR=失败路径）
grep -n "my-log '" config.org | head -40

# 找某功能配在哪
grep -n "功能关键词" config.org

# 找某函数的定义与出处
grep -n "my-xxx" config.org lib/*.el autoload/*.el

# 列出某章节完整内容（行号来自本文件）
sed -n '2222,2300p' config.org

# 统计 tangle 目标分布
grep -o ':tangle [^ ]*' config.org | sort | uniq -c | sort -rn

# 查某生成物来自哪个源块
grep -n 'tangle "config.el"' config.org
```
