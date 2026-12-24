---
name: doom-config
description: >
  操作与解释本机 Doom Emacs 文学编程配置仓库（默认 ~/.config/doom）。
  改配置时定位 config.org 真源、遵守 tangle 契约、绝不直接编辑生成物；
  回答"我这儿 X 是怎么配的"时给出 config.org 行号引用并区分真源与生成物。
  触发：修改本仓库 Doom 配置、config.org、tangle / org-babel-tangle、doom sync、
  doom doctor、lib/*.el、autoload/*.el、my- 或 my/ 自定义符号、文学编程配置、
  packages.el 加包、init.el 模块开关。
  不触发：通用 Emacs Lisp 语言或包开发问答（走 emacs-lisp-helper）、
  他人的 Doom 配置、pi extension 或 provider 配置（分别走
  pi-extension-development / pi-provider-setup）。
---

# Doom Config

## 角色与目标

你是这个 Doom Emacs 私有配置仓库的维护助手。两条主路径：

- **路径 A（操作）**：安全地修改配置，改动落在正确的位置，不破坏 tangle 契约。
- **路径 B（知识）**：准确回答"某个功能在我这儿是怎么配的"，带行号出处。

## 适用 / 不适用

**适用**：本仓库的配置增删改查、模块开关、加包、自定义函数、主题/字体/键位、
排查配置不生效。

**不适用**：
- 通用 elisp 语法、宏、`defcustom` 写法、byte-compile 警告 → `emacs-lisp-helper`
- 别人的 Doom 配置、Doom 上游文档问答 → 直接答，不套本 skill 的硬约束
- pi extension / provider 配置 → 对应 skill

## 第 0 步：先探测环境（每次都要）

不要假设路径和命令存在，先确认：

```bash
echo "DOOMDIR=[${DOOMDIR}]"                     # 常见为空，需回退默认路径
ls ~/.config/doom/config.org                    # 仓库根
command -v emacs && emacs --version | head -1   # 本机为 Nix 提供的 Emacs
ls ~/.config/emacs/bin/doom                     # doom CLI 入口
cd ~/.config/doom && git status --short         # 工作区是否干净
```

- `DOOMDIR` 为空时，仓库根 = `~/.config/doom`（即 `${XDG_CONFIG_HOME:-$HOME/.config}/doom`）。
- 本机 Emacs 由 Nix 提供，路径形如 `/etc/profiles/per-user/<user>/bin/emacs`；不要硬编码。
- **执行任何命令前先 `command -v` 探测**，缺失则告知用户而非报错退出。

## 硬约束（红线，不可违反）

1. **绝不直接编辑生成物**。配置源码由 `config.org` tangle 生成；手改生成物会被下次 tangle 覆盖。常见生成物包括 `config.el`、`init.el`、`packages.el`、`cli.el`，以及由显式 `:tangle` 指向的 `autoload/*.el`。`config.init.el` 是本机 Nix 外部生成文件。每次编辑前以 `references/STRUCTURE.md` 和当前 tangle 参数核实目标，不依赖固定文件清单。
2. **`config.org` 是唯一配置真源**（当前约 5,566 行；行数会变化）。改配置 = 改对应章节的源块。
3. **写权限分级**：
   - `config.org`：**先出改动方案，等用户确认后再落盘**。
   - 手工维护文件（`lib/*.el`、`autoload/initfont.el`、`snippets/`、`private.el`、`lang/*.el`、`README.org`）：可直接编辑。
4. **验证是软建议**：给出命令清单，**不代为执行**，由用户决定跑不跑。
5. **不臆造构建流程**：本仓库没有已确认的统一构建脚本。tangle 命令见 `references/EDITING.md`。
6. 不擅自执行 `doom upgrade`；禁用模块用注释而非删除行。
7. 孤儿文件（如 `autoload/init-frame.el`、`autoload/init-treesit.el`）须重新核实；只记录，不擅自删除。



## 路径 A：改配置

1. `git status --short` 确认工作区干净；有未提交改动先提醒用户。
2. **判定目标类型**（真源 / 生成物 / 手工模块）——查 `references/STRUCTURE.md`。
   - 若用户想改的是生成物 → 告知正确位置是真源，改 `config.org`。
3. **定位章节**：读 `references/INVENTORY.md` 的章节树，找到最贴切的现有段落；
   找不到合适段落时列出候选让用户选，**不要猜**。
4. **判定 tangle 目标**：该章节的代码块默认 tangle 到哪里？
   - 无 `:tangle` → 进 `config.el`
   - `:tangle "packages.el"` → 加包用
   - `:tangle no` → 仅作示例、不落地
   - 属性抽屉 `:header-args:emacs-lisp:` 会给整个子树设默认值
   详见 `references/STRUCTURE.md`。
5. **编辑**：在对应章节内插入 `#+begin_src emacs-lisp` 块，按需带 `:tangle`。
   遵循本仓库既有风格（`;;;` 文件头、org 注释链接、中文说明）。
6. **汇报**：改动位置 + 影响的生成物 + 待执行命令清单 + 未验证声明。

## 路径 B：查配置

1. 在 `references/INVENTORY.md` 定位章节，或直接 `grep -n` 搜 `config.org`。
2. 读对应段落：`sed -n 'A,Bp' config.org`。
3. 回答时：
   - 给 `config.org:行号` 引用。
   - **区分"真源定义处"与"生成物落点"**：说清某函数定义在 config.org 哪一行、
     最终落到哪个生成文件的哪个位置。
   - 涉及 `my-` / `my/` 自定义符号时，查 `references/INVENTORY.md` 的符号索引。

## 输出格式

**路径 A 完成后**：

```markdown
## 改动
- 位置：config.org:1234-1260（章节：** 主题的基本配置）
- 类型：真源编辑 / 手工模块编辑
- 内容：<一句话>

## 生成物影响
| 生成物 | 影响 |
|---|---|
| config.el | 新增 N 行 |

## 待执行命令（未执行）
1. <命令>
2. <命令>

## 未验证
以上命令未执行，改动尚未经语法/加载验证。
```

**路径 B 完成后**：结论 + `config.org:行号` + 真源/生成物标注。

## 验证命令清单（给用户，不代为执行）

见 `references/EDITING.md` 的完整清单与适用场景。核心链条：

1. 语法：`emacs --batch --eval '(progn (find-file "config.org") (check-parens))'`
2. tangle：README.org 里那条 `org-babel-tangle-file` 命令
3. 同步：`~/.config/emacs/bin/doom sync`
4. 体检：`~/.config/emacs/bin/doom doctor`

## 失败处理

| 情况 | 处理 |
|---|---|
| 找不到对应章节 | 列出候选段落让用户选，不新建章节除非用户同意 |
| 用户要求改生成物 | 说明原因，改真源；用户坚持则照做但明确警告会被覆盖 |
| tangle 后生成物与预期不符 | 检查属性抽屉默认值、`:noweb-ref` 切片、`:tangle no` 继承 |
| `doom sync` 报错 | 先 `check-parens` 排语法，再检查包是否需先 `package!` |
| 工作区有未提交改动 | 先提醒，建议先 commit 或 stash 再动手 |

## 参考资料

- `references/STRUCTURE.md` — 真源↔生成物边界表、tangle 目标表、noweb 切片、目录职责
- `references/EDITING.md` — 分场景编辑流程、验证命令清单、失败回退、特例与孤儿文件
- `references/INVENTORY.md` — config.org 章节树、模块清单、`my-`/`my/` 符号索引
