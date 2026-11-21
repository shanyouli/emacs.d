---
title: 隔离 Maple Fontset 并可恢复应用
created: 2026-11-21
type: feat
execution: code
---

# 02 隔离 Maple Fontset 并可恢复应用

## 目标

Maple 的精确 cmap 字符范围应用在一个独立命名 fontset 中。启用时通过当前 frame 的 `font` 参数绑定；撤销时切回启用前记录的 fontset 和字体，不改全局默认 fontset。ASCII 基底由可选字体参数提供，省略时使用 Maple 并由 Emacs 选择字号与样式；创建和应用均不读取 `doom-font`，GUI 由使用场景保证而不额外检测。未支持字符继续从全局默认 fontset 回退，取消后恢复原绑定。

本计划取代 `01-maple_cjk_font.md` 中直接改默认 fontset 的实现方向。现有版本化 cmap 数据并入 `autoload/initfont.el` 的 `my/maple-cjk-font-supported-ranges`，不再保留独立数据文件，不重新扫描或扩大码点范围。

## 任务

### X1（P0）创建并缓存隔离 fontset

**事实**：`autoload/initfont.el` 是手工维护模块，精确 cmap 数据已内置其中。独立图形实验确认：本机 Emacs 31.1/macOS 后端直接设置 frame 的 `font` 参数会保留命名 fontset，而 `set-frame-font` 会改用自动 fontset；因此本计划选用前者。创建后清除创建器推断的非 ASCII 映射，只保留 ASCII 和已验证 cmap 的映射。

**待办**：

- [ ] 在手工维护的 `autoload/initfont.el` 中依据可选字体参数的 family、字号、weight 和 slant 创建稳定、无冲突的专用 fontset；不检查 GUI，也不依赖 `doom-font` 的存在或取值。
- [ ] 以传入的 ASCII 基底字体（省略时为 Maple）构建基础 font pattern，并仅将 `my/maple-cjk-font-supported-ranges` 中的区间显式映射到 Maple。
- [ ] 不调用 `set-fontset-font` 修改 `t`（`fontset-default`）；内置 cmap 数据内容维持原样。
- [ ] 对同一字体样式重复初始化复用现有命名 fontset，避免重复创建。

**验证**：检查独立 fontset 的支持字符映射到 Maple、Hangul 与 cmap 空洞未显式映射；全局 default fontset 映射与创建前一致。

**收益/成本**：收益高；成本中。

### X2（P0）提供当前 frame 的绑定与恢复函数

**依赖**：X1。

**待办**：

- [ ] 提供普通 Lisp 函数 `my/maple-fontset-apply` 和 `my/maple-fontset-restore`，均可 autoload，但不含 `(interactive)`。
- [ ] apply 前记录当前 frame 原 fontset、字体及应用后的实际绑定；用 `modify-frame-parameters` 设置该 frame 的 `font` 为命名 fontset，不改变其他 frame 或 `doom-font`。
- [ ] restore 只在当前绑定仍为本函数设置的 fontset/字体时切回原 fontset，避免后端重建自动 fontset 丢失原映射；未启用时调用无副作用。
- [ ] 若 apply 后 Doom/用户已另行改变该 face，restore 不覆盖较新的设置；清除本函数的保存状态并保留较新值。
- [ ] 使用 frame-local 状态，避免多个 frame 的原始字体互相覆盖。

**验证**：独立图形 Emacs 中验证原始 face font -> apply 后 Maple 使用 -> restore 后原字体恢复；重复 apply/restore 安全；第二个 frame、全局 default fontset、Hangul 和 cmap 外码点映射均不变；ASCII 使用选中的 Maple 主字体；apply 后外部修改 face 再 restore 不会被旧状态覆盖。

**收益/成本**：收益高；成本中。

### X3（P1）更新说明与集成测试

**依赖**：X1、X2。

**待办**：

- [ ] 在 `tests/test-initfont.el` 加入独立 fontset、绑定／恢复及多 frame 隔离测试。
- [ ] 在 `readme.org` 说明创建函数、apply/restore 两个普通函数的调用、撤销、frame 范围和 cmap 版本绑定。
- [ ] 修订旧计划，标明其默认 fontset 方案已被本计划取代。

**验证**：独立图形 Emacs 的 ERT 全部通过；`check-parens` 和 `git diff --check` 通过；人工确认支持 CJK/Greek/图标使用 Maple，Hangul 与未支持码点维持原字体行为。

**收益/成本**：收益高；成本低。

## 完成标准

本功能的 Maple 字符映射只写入独立命名 fontset；应用/恢复局限在调用 frame；恢复后原 fontset 绑定、字体和全局 fontset 映射与启用前一致。当前工作区尚有本会话先前创建的未提交改动，实施时一并保留并纳入验证。
