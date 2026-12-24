# 仓库结构：真源 ↔ 生成物边界

本文件记录本机 `~/.config/doom` 的维护边界。目录和 tangle 细节可能随配置演进；遇到冲突时以 `config.org` 当前属性与源块为准，并先更新本参考。

## 1. 文件职责

| 层 | 文件 | 可否手改 | 说明 |
|---|---|---|---|
| 真源 | `config.org` | 可改（先出方案并获用户确认） | 唯一配置真源；当前约 5,566 行，行号会漂移 |
| 生成物 | `config.el`、`init.el`、`packages.el`、`cli.el`、tangle 到 `autoload/*.el` 的文件 | 禁止 | 由 Org Babel tangle 生成 |
| 外部生成物 | `config.init.el` | 禁止直接编辑 | 本机 Nix 生成，不属于 Org tangle |
| 手工模块 | `lib/*.el`、`autoload/initfont.el`、`snippets/`、`private.el`、`lang/*.el` | 可直接改 | 不参与 `config.org` tangle |

不得仅凭生成物文件头注释认定仍有源块；先在 `config.org` 搜索目标路径，再核对 tangle 参数与 Git 状态。过去记录过的 `autoload/vulpea-agenda.el` 不应再假定仍有活动源块或特殊生成状态。

## 2. Tangle 判定规则

### 2.1 默认目标

`config.org` 文件头设置了 Emacs Lisp 默认参数：

```org
#+property: header-args:emacs-lisp :tangle yes :comments link
```

没有局部覆盖的 Emacs Lisp 块默认写入 `config.el`，并带 Org 来源注释。判断实际目标时，按以下优先顺序检查：块级参数、祖先属性抽屉、文件级默认值；还要考虑 noweb 引用和条件表达式。

### 2.2 常见目标

- `:tangle "packages.el"`：写入包声明文件。
- `:tangle "init.el"`：写入 Doom 模块配置文件。
- `:tangle "autoload/name.el"`：写入对应 autoload 文件。
- `:tangle no`：不生成。
- 条件 `:tangle` 表达式：按系统或可执行程序条件选择目标。
- `:noweb-ref nil` 或 `none`：局部切断继承的 noweb-ref。

### 2.3 关键属性抽屉

行号会漂移，按标题搜索。当前配置中可见的主要范围如下：

| 章节 | 属性 | 影响 |
|---|---|---|
| `* doom 配置` | `:tangle no` | 章节代码块默认不写入 `config.el`；显式块参数可另行指定目标 |
| `** 加载结构` | `:tangle no` | 包管理说明及单独指定的 `packages.el` 块 |
| `** 未分类`（私有库 / autoload） | `:tangle no :noweb-ref init-common` | 聚合到 `autoload/init-common.el` 的配置片段 |
| `** cli.el` | `:tangle cli.el :comments no` | Doom CLI 扩展 |
| `** emacs-lisp`（编程语言配置） | `:tangle no :noweb-ref elisp-conf` | Emacs Lisp 配置聚合片段 |
| `* Org Mode` | `:tangle no :noweb-ref org-conf` | Org 配置聚合片段 |

配置块迁移时要连同属性抽屉一起核对。章节位置改变可能改变 `config.el` 表单顺序；noweb-ref 名称和消费者也必须保持一致。

## 3. noweb 关系

`init.el` 通过 `<<doom-input>>`、`<<doom-completion>>`、`<<doom-ui>>`、`<<doom-editor>>`、`<<doom-emacs>>`、`<<doom-term>>`、`<<doom-checkers>>`、`<<doom-tools>>`、`<<doom-os>>`、`<<doom-lang>>`、`<<doom-email>>`、`<<doom-app>>` 与 `<<doom-config>>` 等引用拼装。其他聚合引用包括 `init-common`、`elisp-conf` 和 `org-conf`。引用块与消费者的章节位置可以不同，判断应以 ref 名和 tangle 结果为准。

## 4. 维护文件

- `lib/`：自写独立模块，如 auto-space、empv、initframe、scratch、tsort-tab。
- `autoload/`：混合目录；大部分 `init-*.el` 可能由 Org 生成，`initfont.el` 手工维护。编辑前逐个核实。
- `lang/`：手工维护的语言 formatter 定义。
- `private.el`：私密配置，通常被 Git 忽略；不得把凭据复制到文档或日志。
- `snippets/`：yasnippet 片段。
- `.agents/skills/doom-config/`：本仓库 Doom 配置维护规范。

## 5. 环境与验证约束

Emacs、Doom、路径和外部程序版本会变化；执行前按 `.agents/skills/doom-config/SKILL.md` 探测，不把某次版本写成长期事实。本仓库没有已确认的统一构建脚本。`config.org` tangle、`doom sync` 与 `doom doctor` 的命令按 `EDITING.md` 提供给用户，由用户决定是否执行。

## 6. 孤儿文件

历史残留文件（例如 `autoload/init-frame.el`、`autoload/init-treesit.el`）的状态可能变化。删除前重新搜索 `config.org` 源块、`load`/`require` 引用和 Git 跟踪状态；未经用户明确要求不删除。
