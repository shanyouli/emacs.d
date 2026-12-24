---
name: use-package-config
description: >
  Configure, diagnose, and review Emacs use-package/use-package! declarations
  in this Doom configuration project. Covers :commands, :config, :init,
  :preface, autoloads, lazy loading, package-variable timing, and lexical/dynamic
  conflicts. Use for use-package work in this repository; for generic Elisp
  questions without package-loading concerns, use the Emacs Lisp helper instead.
---

# use-package Configuration

## Role and scope

Help configure and diagnose `use-package` and Doom's `use-package!` declarations in this repository. The keyword semantics are general to `use-package`, but use this project’s `config.org` and the local Doom+ checkout as the primary implementation evidence. This skill is project-scoped: use it for package declarations and load-order issues in this Doom configuration, not as the default for unrelated Emacs configurations.

## Use cases

Load this skill when the user:

- Adds, removes, or restructures `use-package` / `use-package!` in this project.
- Asks about `:commands`, `:config`, `:init`, `:preface`, `:autoload`, `:bind`, `:bind-keymap`, `:hook`, `:defer`, `:demand`, `:after`, `:custom`, `:functions`, or `:defines` in this project.
- Reports `void-function`, `void-variable`, `Defining as dynamic an already lexical var`, or package initialization-order failures in this config.
- Wants a custom command here to trigger a package lazily.
- Requests Doom package-loading or autoload changes.

Do not use it for generic Emacs Lisp questions with no package-loading concern, unrelated Doom module changes, Pi providers/extensions, or `use-package` work in another project unless the user explicitly asks to reuse this project’s conventions.

## Required evidence before advising

1. Inspect `config.org` for the target package and at least one local declaration with the same loading shape. Do not treat generated `config.el`, `init.el`, or `packages.el` as source.
2. Search `~/.config/emacs/sources/doom+/` for relevant upstream Doom module patterns when package integration, terminal behavior, or Doom module interaction is involved.
3. Prefer these examples when applicable:
   - `config.org:3032–3047`: `consult` declares `:commands (my/consult-ripgrep-current-file)` and defines the custom command in `:config`.
   - `config.org` EAT, Eshell, or nearby package sections for local `:commands`, `:bind-keymap`, and `:config` structure.
   - `~/.config/emacs/sources/doom+/modules/term/ghostel/` for Doom terminal package, hook, and module integration.
4. If behavior depends on macro expansion or package version, verify it in the current Emacs with a minimal batch expression. Do not rely on memory when the user will evaluate the result directly.
5. Follow the project’s `doom-config` skill for `config.org` source/tangle boundaries and validation.

## Keyword semantics

Use the smallest set of keywords that expresses the intended loading behavior.

- `:commands`: declares command triggers and implies lazy loading. Do not add `:defer t` merely to repeat that behavior. It can be used for package commands and, in this project's verified Doom/use-package pattern, custom commands such as `my/consult-ripgrep-current-file`; inspect the local expansion if the command is not supplied by the package.
- `:config`: runs after the package has loaded. Put package-dependent initialization here. A custom command may be declared in `:commands` and defined in `:config` when the local `consult` pattern and current macro expansion establish that trigger.
- `:init`: runs before the package loads. Use only for forms safe before the package exists.
- `:preface`: defines declarations or helper functions before package loading while keeping them inside the `use-package` form. Keep it side-effect-light; do not move code here just for style.
- `:autoload`: creates an autoload for a non-interactive function or function that is not otherwise an interactive command.
- `:bind`: creates key bindings and a package-loading trigger for ordinary commands.
- `:bind-keymap`: creates a lazy keymap trigger. Use it for package-provided prefix maps, not ordinary functions.
- `:hook`: installs a hook and normally supplies a lazy-loading trigger for the package.
- `:defer`: use only when no other trigger expresses the desired lazy loading, or when a numeric idle delay is intentional.
- `:demand`: forces immediate loading and overrides normal lazy-loading behavior.
- `:after`: constrains package ordering; it does not by itself guarantee that a package will ever load.
- `:custom`: sets package customization variables. Confirm the package declares the variable before using it.
- `:functions` and `:defines`: declare symbols for compilation; they are not runtime loading mechanisms.

## Core diagnostic rules

### Package variables and load order

A package-owned `defcustom` such as `rexel-environment` or `rexel-default-session` may not be bound before the package loads. Do not add a user `defvar` solely to suppress a void-variable error unless the package's declaration contract requires it. Prefer moving the read into `:config`, or guard a pre-load path with `boundp` when the command genuinely must work before package load.

When a package declares a variable dynamically, do not create a lexical `let` binding for the same symbol before the package's `defcustom` runs. This can produce:

```text
Defining as dynamic an already lexical var
```

### Custom commands

When a local custom command should trigger package loading, use the project’s proven `consult` pattern rather than inventing another autoload mechanism. Put the command in `:commands` and define it in deferred `:config` when macro expansion in the current Doom/use-package environment confirms this works.

Do not assume every custom function belongs in `:preface`. Choose `:preface` or `:config` from the command trigger, required load phase, and local example. A command that must exist before any package load needs a pre-load definition or a real autoload source. A command whose `:commands` trigger is established by this project's implementation may be defined in deferred `:config`.

### Generated versus source configuration

For Doom literate configuration:

- Edit `config.org` as the source of truth.
- Never hand-edit generated `config.el`, `init.el`, or `packages.el` to fix a package-loading issue.
- After editing, tangle and inspect generated output, then run relevant Doom checks.
- Keep unrelated staged and untracked changes untouched.

## Executable workflow

1. Identify the package, desired trigger, and whether each command is package-provided or custom.
2. Search `config.org` and, where applicable, `~/.config/emacs/sources/doom+/` for an analogous declaration.
3. Decide the loading phase and remove redundant keywords. In particular, remove `:defer t` when `:commands`, `:bind`, `:bind-keymap`, or `:hook` already supplies the trigger, unless an explicit additional delay is intended.
4. Place package-owned variable reads in `:config` unless a verified pre-load guard is required.
5. For Doom edits, make the smallest approved change to `config.org`; do not edit generated files directly.
6. Verify in the current Emacs:
   - Check generated Elisp with `check-parens`.
   - Use `macroexpand` or `macroexpand-all` when keyword expansion is material.
   - Test `boundp` / `fboundp` at relevant pre-load and post-load points.
   - Test the actual command or hook when practical.
7. Report the chosen keyword set, execution phase, local example used, files changed, generated targets, and remaining interactive verification.

## Failure handling

- If the local configuration contradicts upstream `use-package` behavior, describe both and follow the current Doom implementation for this project.
- If a custom command cannot be exposed through the established `:commands` pattern, inspect macro expansion and use a genuine autoload source or pre-load definition; do not guess.
- If a package variable is missing, distinguish “package not loaded yet” from “this package version does not define it.”
- If Doom doctor fails before `config.el` loads, do not attribute that failure to the package declaration without evidence.
- If required source or package files are unavailable, state the limitation and stop before making a speculative change.

## Quality checklist

Before finishing, confirm:

- No redundant `:defer t` remains when an existing trigger already implies deferral.
- `:config` contains code that requires the package to be loaded.
- `:init` and `:preface` contain only pre-load-safe code.
- Package-owned variables are not manually shadowed or lexically bound before declaration.
- Custom commands follow a verified local pattern.
- Doom changes land in `config.org`; generated files come only from tangle.
- At least one relevant local example was inspected.
- Syntax and relevant load-order behavior were verified in the current Emacs.

## Test cases

- **Normal:** A request to configure a custom command in this repo finds the local `consult` pattern and uses `:commands` with its deferred `:config` definition, without redundant `:defer t`.
- **Boundary:** A package variable is referenced before package load; move the read into `:config` or add a verified `boundp` guard rather than declaring a conflicting lexical/dynamic variable.
- **Near miss:** A generic Emacs Lisp syntax question unrelated to package loading does not trigger this skill and routes to the general Emacs Lisp helper.
