# yocto-companion

An Emacs package for working in a Yocto build tree over TRAMP: a podman or
docker container, an ssh host, or both. Only Emacs runs locally; bitbake, the
cross binutils and dtc run on the remote.

It asks bitbake once where things are, caches the answer locally, and uses it
to jump between related parts of a build: recipes and bbappends, work
directories and task logs, kernel config and the fragments that set it, device
trees and their drivers, modules and their symbols, and machine code or a
stack trace and its source.

It also traces things on the target back to the layers: which package and
recipe put a file in the image, why a package is installed, whether a service
is enabled and what changes it, where a variable gets its value, and which
bbappend added a line to `do_install`.

## Requirements

- Emacs 29.1 or newer (built-in TRAMP container methods, transient, eglot).
- On the remote side: a Yocto build in which the kernel has been built.
- Optional on the remote side: `clangd` (eglot), `pahole` (struct layouts),
  `gdb` (gdb list).
- Optional locally: Embark and Consult. Vertico and Marginalia show the
  annotations the pickers provide, but plain `completing-read` works. With
  Consult, `yc-layers-grep` is a live `consult-grep` and xref results are
  previewed if `consult-xref` is your `xref-show-xrefs-function`.

## Setup

```elisp
(use-package yocto-companion
  :ensure nil
  :load-path "lisp/packages/yocto-companion/"
  :commands (yc-menu yc-guide yc-project-add)
  :hook (bb-mode . yc-bb-mode)          ; or whichever mode you use for recipes
  :bind-keymap ("C-c K" . yc-command-map))
```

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
| `I` `V` `T` `N`| A recipe as bitbake sees it: overview, a variable and its history, the pieces of a task, the whole environment. |
| `w` `M` `u`    | The image: where a file comes from, why a package is installed, a systemd unit. |
| `G` `Y`        | Search the layers; list layers, priorities and shadowed recipes. |
| `X`            | Why a task ran again (`bitbake-diffsigs`).                      |
| `F` `E`        | Visit any recipe / its bbappends.                               |
| `W` `L`        | A built recipe's work directory in Dired / one of its task logs. |
| `R` `A` `l`    | Recipe, bbappends and compile log of a kernel module.           |
| `S`            | Browse the kernel source tree in Dired.                         |
| `c` `k` `f`    | Kernel config: built value, Kconfig entry, layer file that sets it. |
| `t` `b`        | Decompile a `.dtb`; compatible string → driver.                 |
| `s` `.` `n`    | Exporting module of a symbol, its definition, module info.      |
| `x` `U`        | Symbol table of a module or vmlinux (`nm`); the symbols a module uses, with who exports each and whether the export is GPL-only. |
| `d` `a`        | Disassemble a function; disassemble the C line at point.        |
| `m` `o` `D` `O`| Oops mode, frame → source, frame → asm, decode a pasted trace.  |
| `v`            | Check a built module against the target's `srcversion`.         |
| `e`            | Write `compile_commands.json` + `.clangd` for eglot.            |
| `h` `g` `y`    | `pahole` struct layout, `gdb` list, dyndbg command.             |

In the buffers the package creates:

- **Views** (recipe, variable, task, package, unit, file): underlined text is a
  link. `RET` follows it, `TAB` moves to the next, `g` (`gr` under evil)
  fetches the data again.
- **Disassembly:** `RET` on a `file:line` visits the source, `g` disassembles
  again, `n` moves to the next highlighted block, `q` closes.
- **Symbol table:** `RET` disassembles a function or names the exporter of an
  undefined symbol, `d` disassembles, `x` names the exporter, `S` sorts by the
  column at point (on Size, the largest symbols), `f` limits the list to names
  matching a regexp, `u` lists what the module uses, `g` reads the table
  again. With a prefix argument `x` asks for the regexp first; for vmlinux it
  always does.
- **Symbols a module uses:** each undefined symbol of the module with its
  export type and exporter from `Module.symvers`. A GPL-only symbol is shown
  in red when the module's `MODULE_LICENSE` may not use it; a symbol
  `Module.symvers` does not list reads `not exported`. `RET` visits the
  definition, `d` disassembles it, `S` sorts by the column at point.
- **Task logs:** compiler messages are links; `C-c C-s` opens the `run.do_*`
  script that produced the log.
- **Decompiled device tree:** `RET` on a compatible string visits the driver.
- **Oops mode** (any buffer): `RET` on a frame visits the source line, `M-RET`
  shows the disassembly with the instruction highlighted.

### Tracking something down

These commands start from something on the target and lead back to the line
that causes it. Example: a service that does not start.

1. `C-c K u` and pick the unit. The view shows the unit file and the package and
   recipe that ship it; whether it is enabled, through which symlink and preset,
   or masked; the drop-ins that change it, with their contents and who ships
   each; the units that refer to it; and every line of the recipe and its
   bbappends that mentions the file.
2. From there, `SYSTEMD_AUTO_ENABLE` or `SYSTEMD_SERVICE:<pkg>` opens the history
   of that variable: every `set`, `:append`, `:remove` and override, oldest
   first, each a link to its file and line, with the layer it is in. An
   operation conditional on an override that is not active for the recipe is
   marked `NOT ACTIVE`; it has no effect for this recipe.
3. `do_install` shows the pieces of the task: the definition, each `:append` and
   `:prepend`, the task's flags, and below them the script as it runs with
   variables expanded, plus the `run.do_install` and log of its last run.

The same commands work on their own:

| Command            | Question it answers                                         |
|--------------------|-------------------------------------------------------------|
| `yc-whence`        | Which package, recipe and layer put this file in the image? Works for files no package ships (it names the postinst that made them) and for files that are not in the image at all (it searches every package that was built). |
| `yc-package-info`  | Why is this package installed? The chains of dependencies from what the image asks for down to the package, with a link to the variable that names the last one. Also its files and postinst. |
| `yc-unit`          | Is this service enabled, by what, and what modifies it?     |
| `yc-recipe-var`    | What is this variable for this recipe, and who set it?      |
| `yc-recipe-task`   | What does this task run, and which file added which part?   |
| `yc-recipe-sources`| Where is each `file://` entry really taken from, and which copies does it shadow? A bbappend that extends `FILESEXTRAPATHS` replaces files this way. |
| `yc-recipe-info`   | All of it on one page: bbappends in the order they apply, classes, key variables, tasks the recipe changes, sources, packages, logs. |
| `yc-layers-grep`   | Where else is this mentioned? `consult-grep` across the layers, limited to recipes, classes and configuration (prefix argument: every file). |
| `yc-layers-show`   | Which layer wins? Priorities, and recipes that shadow a copy in another layer. |

Where the data comes from:

- The recipe commands run `bitbake -e RECIPE` once per recipe (a few seconds)
  and cache the output locally. The views show the recipe as it was at that
  time. After editing a layer, `g` in a view fetches it again, and `yc-refresh`
  drops every cached recipe.
- bitbake records a history for variables but not for functions. The pieces of
  a task are found by searching the files bitbake read for the recipe, so they
  are listed in the order read, which is the order appends apply.
- The image commands read the image manifest, the packaging data
  (`pkgdata`) of the installed packages and a listing of the `rootfs` directory
  in the image's work directory. That is one remote command, no bitbake. They
  need the image to have been built here, with its work directory still there
  (no `rm_work` for the image recipe).
- Dependencies that packaging adds automatically (shared libraries) appear in
  the chains but are not named in any recipe, so the "where" link shows a
  variable that does not mention them.

In a recipe file, `yc-bb-mode` makes the xref commands work on bitbake.
`M-.` on:

| At point                        | Goes to                                         |
|---------------------------------|-------------------------------------------------|
| a class after `inherit`         | the `.bbclass` file                             |
| a `require` or `include` line   | the file it names                               |
| a `file://` entry               | the copy bitbake unpacks, then the ones it shadows |
| a variable                      | every place that sets it for this recipe, in order |
| a task or function              | every piece of it                               |
| a recipe or package name        | the recipe and its bbappends                    |

`M-?` searches the layers. With `consult-xref` as the xref front end the results
come with preview. Eldoc shows the value of the variable at point once the
recipe's environment has been fetched; eldoc itself never contacts the remote.
`C-c C-v`, `C-c C-t`, `C-c C-i` and `C-c C-s` there are variable, task,
overview and sources for the recipe in the buffer.

In a recipe file, a bbappend, a work directory or one of the views, the recipe
commands act on that recipe without asking; a prefix argument asks.

### Debug info

Source-line features (oops frame → line, source ↔ asm, struct layouts) need a
kernel built with debug info. Without it you still get symbols and
disassembly, and the package reports that debug info is missing. To enable it,
add a kernel config fragment and rebuild:

```
CONFIG_DEBUG_INFO=y
CONFIG_DEBUG_INFO_DWARF_TOOLCHAIN_DEFAULT=y
# CONFIG_DEBUG_INFO_NONE is not set
```

### Embark

When Embark is loaded, `embark-act` on a stack frame, a `CONFIG_` name, a
compatible string, a module name, a systemd unit name, a bitbake variable, a
path that is a file of the image or the name of an installed package offers the
matching actions, and `embark-dwim` runs the default one. Recipes, variables,
tasks, packages, image files and units are tagged in the pickers too, so from
the recipe prompt `embark-act` reaches the overview, a variable, a task, the
work directory or a log. C identifiers gain `D` (disassemble), `X`
(exporting module), `G` (definition) and `T` (struct layout). The pickers tag
their candidates, so the same actions work in the minibuffer.

## Files

| File                  | Contents                                                  |
|-----------------------|-----------------------------------------------------------|
| `yocto-companion.el`  | Loads the base files; refresh, project summary, command map. |
| `yc-core.el`          | Project registry, remote commands, local cache, discovery. |
| `yc-kernel.el`        | Kernel indexes (modules, config, symbols) and debug-info paths. |
| `yc-layers.el`        | The layers and the recipes in them.                       |
| `yc-view.el`          | `yc-view-mode`, the read-only buffers of links.           |
| `yc-nav.el`           | Recipes, work directories, logs, config, symbols, device tree. |
| `yc-recipe.el`        | A recipe as bitbake sees it: variable history, tasks, sources, overview; layers; task signatures. |
| `yc-image.el`         | The image index: file provenance, why a package is installed, systemd units. |
| `yc-bb.el`            | `yc-bb-mode`: xref and eldoc in recipe files.             |
| `yc-disasm.el`        | Disassembly and source ↔ asm.                             |
| `yc-nm.el`            | Symbol tables (`nm`) and the symbols a module uses.       |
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
