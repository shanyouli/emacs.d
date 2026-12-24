# use-package 配置 Skill 使用说明

这个 skill 是本 Doom 配置仓库的项目级 skill。它讲解通用 `use-package` / `use-package!` 语义，但修改建议以本仓库 `config.org` 和 `~/.config/emacs/sources/doom+/` 中的实际范例为准。

## 适用场景

- 在本仓库添加或重构 `use-package` / `use-package!`。
- 处理 `:commands`、`:config`、`:init`、`:preface`、`:autoload`、`:bind`、`:bind-keymap`、`:hook`、`:defer`、`:demand`、`:after` 或 `:custom`。
- 排查 `void-function`、`void-variable`、lexical/dynamic variable 冲突或包初始化顺序错误。
- 让自定义命令触发包的懒加载。

纯 Emacs Lisp 语法问题交由 `emacs-lisp-helper`；其他仓库的通用 use-package 配置不默认加载此项目 skill，除非用户明确要求参考本仓库习惯。

## 主要规则

- `:commands` 已经提供命令触发和延迟加载，通常不需要再写 `:defer t`。
- `:config` 在包加载后执行；包变量和依赖包函数通常应在这里使用。
- `:init` 在包加载前执行，只放安全的预配置。
- `:preface` 适合放必须在包加载前存在的声明或辅助定义。
- `:autoload` 用于非交互函数或明确的 autoload 入口。
- `:bind-keymap` 用于包提供的 prefix keymap，不等同于普通函数绑定。
- `config.org:3032–3047` 的 `my/consult-ripgrep-current-file` 是自定义命令与 `:commands` / `:config` 配合的本地范例。

## Doom 配置注意事项

修改 Doom 配置时编辑 `config.org`，不要直接修改生成的 `config.el`、`init.el` 或 `packages.el`。修改后重新 tangle，并检查生成的 Elisp。

Skill 会检查：是否有重复延迟声明、是否过早读取包的 `defcustom` 变量、自定义命令是否遵循本地范例，以及 Doom 生成文件是否被误当成真源。

## 典型结构

```elisp
(use-package! some-package
  :commands (my/custom-command)
  :bind-keymap ("C-c p" . some-prefix-map)
  :custom
  (some-option 'value)
  :config
  (defun my/custom-command ()
    (interactive)
    (some-package-command)))
```

如果 `:commands`、`:bind`、`:bind-keymap` 或 `:hook` 已提供懒加载触发，通常不需要再添加 `:defer t`。
