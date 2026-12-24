# 编辑流程与验证

本文件是 `doom-config` skill 的执行手册。tangle 边界见 `STRUCTURE.md`，章节位置见 `INVENTORY.md`。

## 1. 开始前的检查

```bash
cd ~/.config/doom
git status --short
git log --oneline -3
```

工作区存在改动时先告知用户，确认哪些是会话外内容；不要覆盖、清理或纳入本次改动。路径与命令先探测是否存在。`config.org` 的任何修改先提出具体方案并等待用户确认。

## 2. 修改流程

### 修改配置项

1. 从 `INVENTORY.md` 按章节标题定位，必要时直接搜索 `config.org`；行号只作辅助。
2. 从 `STRUCTURE.md` 核对祖先属性抽屉、块级 `:tangle`、noweb-ref 以及预期生成目标。
3. 只修改 `config.org` 中对应源块，不直接修改 `config.el`、`init.el`、`packages.el`、`cli.el` 或由 tangle 生成的 autoload 文件。
4. 汇报真源位置、受影响的生成物、尚未执行的验证命令和未验证的行为。

### 添加包

通常分开写包声明和配置块：

```org
** 某包
#+begin_src emacs-lisp :tangle "packages.el"
(package! some-package)
#+end_src
#+begin_src emacs-lisp
(use-package! some-package ...)
#+end_src
```

如包只适用于某平台或外部程序存在时，使用本仓库已有的条件 tangle 模式；不得假设依赖总在 PATH 中。

### 新增 autoload 函数

在 `config.org` 中为源块指定 `:tangle "autoload/<name>.el"`，并检查属性抽屉继承；需要时用 `:noweb-ref nil` 切断聚合。函数名遵循本仓库 `my-xxx` 或 `my/xxx` 惯例。

### 修改 Doom 模块

在 `config.org` 的 `doom!` 源块中修改模块清单。禁用模块时保留注释行，不删除原行。模块变化后由用户决定是否运行 `doom sync`。

### 修改手工模块

`lib/`、`lang/`、`snippets/`、`private.el` 和 `autoload/initfont.el` 不属于 `config.org` tangle，可按需直接编辑。`lib/*.el` 中的 autoload cookie 变化可能需要用户运行 `doom sync`。

## 3. 验证清单（提供给用户，不代为执行）

以下命令按需运行；先确认 `emacs`、Doom CLI 和配置路径存在。验证失败时先保留输出，不要直接改生成物。

### 3.1 Org / Elisp 结构检查

```bash
cd ~/.config/doom
emacs --batch --eval '(progn (find-file "config.org") (check-parens))'
```

### 3.2 Tangle

README.org 中记录的命令使用 `DOOMDIR`；未设置时需使用实际配置目录绝对路径：

```bash
emacs --batch --eval "(progn (require 'org) (setq org-confirm-babel-evaluate nil) (org-babel-tangle-file \"/Users/lyeli/.config/doom/config.org\"))"
```

Tangle 后核对 `git status --short`、目标生成物和预期块；生成物即使被 Git 忽略，也不要手工修补。

### 3.3 Doom 同步与体检

```bash
~/.config/emacs/bin/doom sync
~/.config/emacs/bin/doom doctor
```

新增包声明通常需要 `doom sync`。体检耗时较长，可由用户按需运行。

### 3.4 加载检查（可选）

```bash
emacs --batch --eval '(progn (load-file "config.el"))'
```

`config.el` 依赖 Doom 运行时；脱离 Doom 环境时可能出现无关错误，不能把该检查单独视为加载通过或失败的充分证据。

### 3.5 交互回归

Org 图片导入回归：未保存的 Org buffer、缺少 xclip/pngpaste、空剪贴板和有效图片各测一次；前几种失败时不得插入失效链接，成功时应写入图片并插入 Org 属性与链接。GUI、输入法、daemon、外部服务和用户数据相关行为必须在对应本机环境验证；静态检查或 tangle 成功不能替代这些回归。

## 4. 失败回退

| 症状 | 检查方向 |
|---|---|
| 源块未出现在预期生成物 | 检查块级参数、祖先属性抽屉及条件 tangle |
| 内容进入错误文件 | 检查 `:tangle` 目标和属性继承 |
| 生成内容重复 | 检查 noweb-ref 消费点及 `:noweb-ref nil` / `none` |
| `doom sync` 找不到包 | 核对 `package!` 声明与 recipe |
| `check-parens` 失败 | 检查 Elisp 括号和 Org source block 边界 |
| 配置修改后未生效 | 由用户按需重新 tangle，再运行 `doom sync` |

## 5. 编辑约定

- 新增说明文字使用中文；标识符、命令和 API 名称保持原样。
- 生成物中的 Org 注释链接可用于回溯真源，但迁移代码前仍需核对当前 tangle 属性。
- 变量前缀优先使用 `my-`，交互命令沿用 `my/`。
- 禁用模块用注释表达；不擅自删除功能或升级 Doom。
- 不把 token、密码或其他凭据写入 `config.org`、日志和公开维护文档。

## 6. 硬约束速查

1. `config.org` 是配置真源；修改前先给方案并等用户确认。
2. 不编辑 `config.el`、`init.el`、`packages.el`、`cli.el` 或任何实际由 tangle 生成的文件。
3. `config.init.el` 由本机 Nix 管理；先核实来源，不手改生成结果。
4. 手工模块与生成物边界按 `STRUCTURE.md` 判断，不依赖旧的固定行号或静态文件计数。
5. Doom 验证命令只提供给用户，不代为执行。
6. 不臆造构建脚本，不擅自执行 `doom upgrade`。
7. 孤儿文件需重新核实，未经用户要求不删除。
