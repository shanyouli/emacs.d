---
title: Maple Mono NFM CN 中文字体应用
created: 2026-11-21
type: feat
execution: code
---

# 01 Maple 中文字体应用

本计划的全局 fontset 实现方向已由 [02-isolated-maple-fontset.md](02-isolated-maple-fontset.md) 取代。后续创建、应用和恢复均以新计划为准，不再调用旧版全局映射函数。

## 背景

当 `doom-font` 为 `Maple Mono NFM CN` 时，用户希望中文也优先使用该字体，未收录的字保留原有 fallback。
用户在无损撤销实验失败后明确接受只提供应用函数，本计划据此取代此前的启用／撤销范围。

现有中文字体 advice 位于 `autoload/initfont.el:14`，模块入口位于该文件末尾；`config.org:1689` 只在默认字体缺失时调用模块入口。
该文件是手工维护模块，不参与 tangle。
`set-fontset-font` 的 `prepend` 参数保留原候选，默认参数会覆盖；见 [GNU Fontsets 文档](https://www.gnu.org/software/emacs/manual/html_node/elisp/Fontsets.html)。

## 约定与边界

- 在 `autoload/initfont.el` 提供有 autoload 标记的普通函数 `my/maple-cjk-font-enable`，不作为交互命令。
- 仅在图形环境、`doom-font` family 为 Maple 且该字体已安装时修改默认 fontset；条件不满足时报清晰错误，不改映射。
- 仅在本机 Maple Mono NFM CN Version 8.003 cmap 列出的确切非 Latin 码点区间设置 Maple；不支持的字符及其他范围保留原映射。
- 目标范围原有显式映射会被替换；不提供撤销函数、自动启用 hook 或 minor mode。不改 `config.org` 或生成物，不执行 tangle。
- 用户本轮执行流程授权必要验证、隔离工作区提交、squash 回收和本地合并；不推远端。

## 任务清单

### X1（P0）实现保留 fallback 的应用函数

**事实**：Maple cmap 以 233 个连续区间列出当前 40,785 个非 Latin 码点。覆盖表由本机字体文件生成，并对每个码点使用已打开的 Maple 字体对象调用 `font-has-char-p` 验证；40,785 个码点全部有字形。该检查仅用于验证，应用函数运行时直接使用范围表。

**待办**：

- [ ] 加载由 Version 8.003 cmap 生成的 233 个精确码点区间，只对表中范围设置 Maple；不扫描或映射表外码点。
- [ ] 字体 cmap 版本变化时，重新生成范围表并更新版本及覆盖测试。
- [ ] 保护模块加载后的既有有效 `doom-font`，不改不相关初始化行为。

**验证**：新增 `tests/test-initfont.el`，在独立图形 `emacs -Q` 实例中验证 cmap 表内 Greek/CJK/假名/私用区字符映射为 Maple；Hangul 和 cmap 缺字区间不被写入且旧映射保持不变，并通过真实渲染确认预期字体。

**收益/成本**：收益高；成本中。

### X2（P1）提供使用说明和实际字体验证

**依赖**：X1。

**待办**：

- [ ] 在 `readme.org` 说明设置 Maple 后调用普通函数的 Lisp 表达式、autoload 更新方式及无撤销限制。
- [ ] 验证真实 Maple 收录汉字、中文标点，以及 Maple 缺失但 fallback 可显示的字符实际使用的字体。
- [ ] 验证原默认字体 advice 不覆盖已存在的有效 Maple 配置。
- [ ] 执行括号检查和针对性测试；不将静态检查当作显示效果验证。

**验证**：在 `emacs -Q` 图形进程里加载测试，记录 ERT 结果；运行字体选择冒烟实验并记录 `font-at` 的 family。重新生成 autoload 的命令仅交付给用户，不改动其当前运行中的 Emacs。

**收益/成本**：收益中；成本低。

## 验证要求

- 源码通过 `check-parens`；新增 ERT 测试在独立图形 Emacs 中通过。
- Maple cmap 表覆盖的非 Latin 字符及 Nerd Font 图标使用 Maple；Hangul 和未列入表的码点不被映射。
- 覆盖表绑定 Maple Version 8.003；其他范围及未支持字符的既有映射不变。
- 配置主字体不是 Maple、字体缺失、终端环境均不修改 fontset。
- 新函数通过 autoload 可加载，主字体重新初始化不会改掉有效的 `doom-font`。
- 不承诺即时刷新已经缓存的复杂组合字形；必要时重启 Emacs 后应用。
