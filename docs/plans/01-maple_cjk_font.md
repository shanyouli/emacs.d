---
title: Maple Mono NFM CN 中文字体优先与撤销
created: 2026-11-21
type: feat
execution: code
---

# 01 Maple 中文字体优先与撤销

## 背景

用户希望在 `doom-font` 选择 `Maple Mono NFM CN` 时，中文字符也能优先使用该字体；字体未收录的字继续使用原有 fallback，并能取消这次设置的影响。
用户已经确认这一方向，本轮只创建计划，不修改配置源码。

现有事实：

- `config.org:1687` 当前选择 `Pragma Sevka NF CN`；`config.org:1688` 保留了 Maple 的注释示例。本次不切换字体。
- `autoload/initfont.el:14` 的 `my/use-chinese-font-a` 在 `doom-init-fonts-h` 之后为 `kana`、`han`、`cjk-misc`、`bopomofo` 设置中文字体；第 21 行没有使用追加参数。
- `config.org:1689` 只有默认字体不存在时才调用 `my-init-font`；`autoload/initfont.el:74` 定义了该 autoload 入口。因此不能假设 Maple 已安装时该文件已经加载。
- `.agents/skills/doom-config/references/STRUCTURE.md` 明确 `autoload/initfont.el` 是手工维护文件，不参与 tangle。
- 计划创建前已有 `.gitignore`、`config.org` 的未提交修改，实施时保留。
- 仓库尚无 `docs/brain/`，没有可引用的相关历史经验。

GNU Emacs 的 [Fontsets 文档](https://www.gnu.org/software/emacs/manual/html_node/elisp/Fontsets.html) 明确说明：`set-fontset-font` 的 `add` 参数为 `prepend` 时保留原有候选并将新字体放在前面；默认行为是覆盖。字体参数为 `nil` 表示显式无字体，不能拿它充当通用恢复操作。
以上 API 语义依据单一权威来源；尚未在本机图形 Emacs 中验证缺字回退和撤销效果。

## 约定与边界

- 新功能落在 `autoload/initfont.el`，新增可通过 `M-x` 调用的启用、撤销函数，沿用 `my/` 命名惯例并提供 autoload 标记。
- 只在 `doom-font` 的 family 为 `Maple Mono NFM CN` 且字体可用、当前具有图形显示环境时应用。
- 优先处理现有模块涉及的中文相关字符集；核对中文标点的实际归属，避免遗漏。其他字符仍按 `doom-font` 及现有字体配置显示；不承诺覆盖所有 Unicode 脚本。
- 提供显式启用入口。本轮不增加启动自动启用、常驻 minor mode 或全量 Unicode 扫描。
- 保留原有中文候选、Unifont 特殊符号映射和图标字体设置。
- 不改 `config.org`、生成文件或当前选择的 `doom-font`；不 tangle，不提交代码。
- 撤销目标是恢复本功能修改前的受影响映射，不是重新运行全部字体初始化，也不是清空映射。

## 任务清单

### X1（P0）核实可逆映射并实现启用入口

**事实**：现有中文映射位于 `autoload/initfont.el:14`；模块加载受 `config.org:1689` 的条件影响。GNU 文档确认可以使用 `prepend`，但本计划尚未确认本机用于无损读取、恢复映射的 API。

**待办**：

- [ ] 在 `autoload/initfont.el` 新增交互式启用函数，建议命名 `my/maple-cjk-font-enable`，提供 autoload 标记。
- [ ] 实施前先核实本机 Emacs 的字体映射读取、恢复接口，区分显式映射、继承映射、候选顺序及字符区间；不得用单个汉字的最终显示字体代替完整快照。
- [ ] 在首次修改之前保存必要状态。只有能够恢复受影响的映射后，才允许实际修改 fontset；无法满足时停止实现并报告具体限制，不能把“撤销会清空映射”作为替代实现。
- [ ] 检查字体 family、字体可用性及图形环境；条件不满足时不给 fontset 留下修改。
- [ ] 在受影响映射中优先加入 Maple，并保留原候选供缺字回退；不覆盖无关的逐字符映射。
- [ ] 重复启用不重复插入候选、不覆盖第一次启用前的恢复状态。
- [ ] 函数可由 autoload 单独触发，不依赖默认字体不存在时的 `my-init-font` 分支。

**验证**：由用户在图形 Emacs 中设置 Maple 为 `doom-font` 后调用启用命令；使用 `describe-char` 或 `font-at` 检查已确认被 Maple 收录的汉字，并与启用前比较实际字体。重复启用后候选顺序和恢复状态保持一致。字体不匹配、未安装、终端环境均不修改映射。

**收益/成本**：收益高；成本中，主要在映射快照的准确性。

### X2（P1）实现撤销与字体重初始化的边界

**依赖**：X1 确定可逆映射机制后开展。

**事实**：`autoload/initfont.el:14` 的 advice 会在字体重初始化时再次改写中文映射；第 23–25 行还对部分符号单独设置 Unifont。因此撤销不能通过重跑整个初始化函数模拟。

**待办**：

- [ ] 在同一文件新增交互式撤销函数，建议命名 `my/maple-cjk-font-disable`，提供 autoload 标记。
- [ ] 只恢复本功能保存和修改的映射；不改 `doom-font` 或其他字体规则。
- [ ] 未启用时撤销、重复撤销都安全；一次撤销完成后释放本轮恢复状态，允许重新启用。
- [ ] 核对启用期间执行 `doom-init-fonts-h` 或其他字体设置后的行为；如果映射已被后续设置改写，撤销不得用旧快照覆盖这些新设置，应明确反馈无法原样恢复的部分。
- [ ] 为函数写清使用方式、默认 fontset 的影响范围及后续字体改动可能使恢复状态失效的限制。

**验证**：保存启用前映射，执行启用、重复启用、撤销、重复撤销、再次启用；比较候选和映射语义。另测启用后重初始化字体，再撤销，确保后续设置不被旧状态覆盖。

**收益/成本**：收益高；成本中。

### X3（P1）交付使用说明和验证结果

**依赖**：X1、X2。

**事实**：本仓库的验证约定见 `.agents/skills/doom-config/SKILL.md` 与其 `references/EDITING.md`：提供验证命令，由用户决定执行；`autoload/initfont.el` 无需 tangle，新增 autoload 需要更新 Doom 的 autoload 信息。

**待办**：

- [ ] 提供函数调用、撤销方式和按需执行的 `doom sync` 命令；说明本功能不代替设置 `doom-font`。
- [ ] 准备一组经本机字体实际覆盖情况确认的样例：已收录汉字、未收录但原 fallback 能显示的汉字、中文标点，以及现有 Unifont 和 Nerd Font 图标。
- [ ] 提供 `check-parens` 命令及下列人工验收清单，不代跑验证。
- [ ] 汇报静态检查与用户实测的区别；未执行的检查明确标注，不能把计划审阅算作功能测试通过。

**验证**：根据下节核对启用、缺字回退、撤销和加载入口；没有验证结果时报告“源码已完成，运行效果待用户验证”。本次不新增测试框架，图形字体选择采用人工验收。

**收益/成本**：收益中；成本低。

## 验证要求

实施完成后提供以下命令，由用户选择执行：

```bash
cd /Users/lyeli/.config/doom
emacs --batch --eval '(progn (find-file "autoload/initfont.el") (emacs-lisp-mode) (check-parens))'
/Users/lyeli/.config/emacs/bin/doom sync
```

人工验收应在图形 Emacs 中进行：

| 场景 | 预期结果 |
|---|---|
| Maple 为 `doom-font`，启用函数 | Maple 已收录的中文样例优先使用 Maple |
| Maple 未收录、原 fallback 能显示的字 | 保持可显示，实际字体来自 fallback |
| 重复启用后撤销 | 恢复首次启用前映射，候选不累积 |
| 未启用时撤销或重复撤销 | 无副作用 |
| 主字体不是 Maple、Maple 不可用或只有终端 | 不留下新的 fontset 修改 |
| 启用后修改字体设置，再撤销 | 不覆盖后续设置；存在冲突时明确反馈 |
| Unifont 符号和 Nerd Font 图标 | 仍使用各自既有映射 |
| Maple 已安装，从尚未加载模块的会话调用命令 | autoload 可找到命令，不依赖字体缺失分支 |

完成标准：启用和撤销函数可调用，已有候选保留，恢复机制有证据支持，无关映射未被修改；每项运行验收均记录“通过”或“未执行”，不以静态检查替代实际显示效果。
