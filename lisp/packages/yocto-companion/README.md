# yocto-companion

An Emacs package for working in a Yocto build tree that lives behind TRAMP — a
podman or docker container, an ssh host, or both. Only Emacs runs locally;
bitbake, the cross binutils and dtc run on the far side.

It learns where things are from bitbake once, caches that locally, and uses it
to move between the pieces of a build: recipes and bbappends, work directories
and task logs, kernel config and the fragments that set it, device trees and
the drivers that bind to them, modules and their symbols, and from machine code
or a stack trace back to source.

## Requirements

- Emacs 29.1 or newer (built-in TRAMP container methods, transient, eglot).
- On the remote side: a Yocto build in which the kernel has been built.
- Optional on the remote side: `clangd` (eglot), `pahole` (struct layouts),
  `gdb` (gdb list).
- Optional locally: Embark. Vertico and Marginalia show the annotations the
  pickers provide, but plain `completing-read` works.

## Setup

```elisp
(use-package yocto-companion
  :ensure nil
  :load-path "lisp/packages/yocto-companion/"
  :commands (yc-menu yc-guide yc-project-add)
  :bind-keymap ("C-c K" . yc-command-map))
```

Nothing is bound globally by the package itself; `yc-command-map` is the one
prefix map, and the key it goes on is yours to choose.

## Projects

A project is a Yocto build directory (the one with `conf/local.conf`), given as
a TRAMP path. There are two ways to define one:

- `M-x yc-project-add` — saved per machine in `yc-cache-directory`
  (`~/.emacs.d/yocto-companion/` by default), so container names and paths stay
  out of your config.
- `yc-projects` — declared in the `use-package` block:

```elisp
  :custom
  (yc-projects
   '(("rpi" :root "/podman:my-builder:/workdir/build/")
     ("imx" :root "/ssh:buildhost|podman:yocto:/work/build/"
            :init ". ../poky/oe-init-build-env ."
            :kernel-recipe "linux-imx")))
```

| Key               | Purpose                                                           |
|-------------------|-------------------------------------------------------------------|
| `:root`           | TRAMP path of the build directory.                                |
| `:init`           | Command that sets up the bitbake environment (default: detected). |
| `:kernel-recipe`  | Recipe to query (default `virtual/kernel`).                       |
| `:vars`           | Override anything discovered, e.g. `(("OBJDUMP" . "/opt/x-objdump"))`. |
| `:module-dirs`    | Extra remote directories to search for `.ko` files.               |

The first use of a project runs `bitbake -e` once and indexes the build; after
that, lookups are answered from the local cache. Run `yc-refresh` (`r`) after
a rebuild.

## Usage

Start with `C-c K K` (`M-x yc-menu`): a menu of every command, grouped by task,
showing the current project and whatever is under point. `C-c K ?`
(`M-x yc-guide`) opens a setup checklist and short walkthroughs with a button
for each step.

The same keys work directly under the prefix:

| Key            | Command                                                         |
|----------------|-----------------------------------------------------------------|
| `K` `?`        | Menu of everything; setup checklist and guide.                  |
| `p` `P` `i` `r`| Switch project, add project, show what was resolved, refresh.   |
| `F` `E`        | Visit any recipe / its bbappends.                               |
| `W` `L`        | A built recipe's work directory in Dired / one of its task logs. |
| `R` `A` `l`    | Recipe, bbappends and compile log of a kernel module.           |
| `S`            | Browse the kernel source tree in Dired.                         |
| `c` `k` `f`    | Kernel config: built value, Kconfig entry, layer file that sets it. |
| `t` `b` `B`    | Decompile a `.dtb`; compatible string → driver; driver → nodes. |
| `s` `.` `n`    | Exporting module of a symbol, its definition, module info.      |
| `d` `a`        | Disassemble a function; disassemble the C line at point.        |
| `m` `o` `D` `O`| Oops mode, frame → source, frame → asm, decode a pasted trace.  |
| `v`            | Check a built module against the target's `srcversion`.         |
| `e`            | Write `compile_commands.json` + `.clangd` for eglot.            |
| `h` `g` `y`    | `pahole` struct layout, `gdb` list, dyndbg command.             |

In the buffers the package creates:

- **Disassembly:** `RET` on a `file:line` visits the source, `g` disassembles
  again, `n` moves to the next highlighted block, `q` closes.
- **Task logs:** compiler messages are links; `C-c C-s` opens the `run.do_*`
  script that produced the log.
- **Decompiled device tree:** `RET` on a compatible string visits the driver.
- **Oops mode** (any buffer): `RET` on a frame visits the source line, `M-RET`
  shows the disassembly with the instruction highlighted.

### Debug info

Source-line features (oops frame → line, source ↔ asm, struct layouts) need a
kernel built with debug info. Without it you still get symbols and
disassembly, and the package says so rather than failing. To enable it, add a
kernel config fragment and rebuild:

```
CONFIG_DEBUG_INFO=y
CONFIG_DEBUG_INFO_DWARF_TOOLCHAIN_DEFAULT=y
# CONFIG_DEBUG_INFO_NONE is not set
```

### Embark

When Embark is loaded, `embark-act` on a stack frame, a `CONFIG_` name, a
compatible string or a module name offers the matching actions, and
`embark-dwim` does the obvious one. C identifiers gain `D` (disassemble), `X`
(exporting module), `G` (definition) and `T` (struct layout). The pickers tag
their candidates, so the same actions work in the minibuffer.

## Files

| File                  | Contents                                                  |
|-----------------------|-----------------------------------------------------------|
| `yocto-companion.el`  | Project registry, discovery, local cache, process helpers. |
| `yc-nav.el`           | Recipes, work directories, logs, config, symbols, device tree. |
| `yc-disasm.el`        | Disassembly and source ↔ asm.                             |
| `yc-oops.el`          | Stack trace decoding and the oops minor mode.             |
| `yc-clangd.el`        | `compile_commands.json` and `.clangd` for eglot.          |
| `yc-menu.el`          | The transient menu and the guide.                         |
| `yc-embark.el`        | Embark targets and actions.                               |
| `test/`               | ERT tests and fixtures captured from a real build.        |

## Tests

The tests cover the parsers and local logic and need no remote:

```sh
cd lisp/packages/yocto-companion
emacs --batch -Q -L . -l test/yc-test.el -f ert-run-tests-batch-and-exit
```
