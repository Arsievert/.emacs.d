# .emacs.d

[![License: GPL v3](https://img.shields.io/badge/License-GPLv3-blue.svg)](https://www.gnu.org/licenses/gpl-3.0)

A modular Emacs configuration built around [Elpaca](https://github.com/progfolio/elpaca)
and `use-package`. Evil keybindings, a modern completion stack, LSP via Eglot,
and a single file of knobs for the things that are commonly changed.

## Layout

| Path                 | Purpose                                            |
|----------------------|----------------------------------------------------|
| `init.el`            | Loads everything below, in order.                  |
| `config.el`          | User-facing settings — start here.                 |
| `lisp/bootstrap.el`  | Elpaca installer/bootstrap.                        |
| `lisp/packages.el`   | Core package declarations.                         |
| `lisp/languages.el`  | Language modes and per-language tweaks.            |
| `lisp/debugging.el`  | Debugger (dape) configs, buttons and panels.       |
| `lisp/ui.el`         | Theme, fonts, modeline, icons.                     |
| `lisp/behavior.el`   | Editing behavior and defaults.                     |
| `lisp/qol.el`        | Quality-of-life helper functions.                  |
| `lisp/packages/`     | Local packages (`bb-mode`, [`yocto-companion`](lisp/packages/yocto-companion/README.md)). |
| `snippets/`          | Yasnippet snippets by major mode.                  |
| `sh/build-emacs`     | Script to build Emacs itself from source.          |

## Configuration

All tunables live in `config.el` as `defcustom`s in the `my/config` group.
Override any of them by adding a `setopt` after its `defcustom` block:

```elisp
(setopt my/terminal-mouse 1)
```

| Setting                            | Default        | What it does                                   |
|------------------------------------|----------------|------------------------------------------------|
| `my/gui-theme`                     | `doom-gruvbox` | Theme for GUI Emacs.                           |
| `my/terminal-theme`                | `doom-gruvbox` | Theme for terminal Emacs.                      |
| `my/terminal-use-theme-background` | `nil`          | Theme background vs. terminal background.      |
| `my/font`                          | Berkeley Mono  | GUI font family.                               |
| `my/font-height` / `my/font-weight`| `160` / `light`| GUI font size and weight.                      |
| `my/ligatures`                     | `t`            | Font ligatures (needs a font that has them).   |
| `my/terminal-mouse`                | `0`            | xterm mouse support in the terminal.           |
| `my/whitespace-cleanup`            | `t`            | Strip trailing whitespace on save.             |
| `my/c-profile`                     | `default`      | C/C++ formatting profile (see below).          |
| `my/debug-projects`                | `nil`          | Per-project debug sessions (see Debugging).    |
| `my/custom-modules`                | `""`           | Extra elisp to load (wildcards supported).     |

### C/C++ profiles

`my/c-profile` picks a named bundle of cc-mode style, indent width and
tabs-vs-spaces from `my/c-profiles` in `lisp/languages.el`:

| Profile   | Style   | Indent | Tabs |
|-----------|---------|--------|------|
| `default` | `linux` | 4      | no   |
| `kernel`  | `linux` | 8      | yes  |
| `allman`  | `bsd`   | 4      | no   |
| `gnu`     | `gnu`   | 2      | no   |

Add new profiles to that alist and select one in `config.el`:

```elisp
(setopt my/c-profile 'allman)
```

### Private / machine-local config

Point `my/custom-modules` at a file or glob and those files are loaded last,
after everything else:

```elisp
(setopt my/custom-modules "~/work/emacs/*.el")
```

## Debugging

`C-x C-a d` starts a [dape](https://github.com/svaante/dape) session. For
C/C++/Rust the `native` config finds the nearest Makefile, `CMakeLists.txt`
or `Cargo.toml`, builds there, and offers the newest binary it finds.

When a project needs something else, list it in `my/debug-projects` in
`config.el`. Each entry is a directory followed by what to start for files
under it; the deepest matching directory wins:

```elisp
(setopt my/debug-projects
        '(("~/src/app/" native :program "build/app"
                               :args ["--verbose"]
                               :cwd "build"
                               compile "make debug")))
```

| Key        | What it sets                                             |
|------------|----------------------------------------------------------|
| `:program` | Binary to debug.                                         |
| `:args`    | Arguments for it, as a vector of strings.                |
| `:cwd`     | Directory the program runs in.                           |
| `compile`  | Build command run before each start and restart.         |

Leave out any key to keep the guessed value. Paths are relative to the
directory holding the build file.

## Installation

Clone into your home directory and launch — Elpaca bootstraps itself and
installs everything on first run:

```sh
git clone https://github.com/Arsievert/.emacs.d ~/.emacs.d
emacs
```

### Fonts

The default font is Berkeley Mono.
Icons come from nerd-icons — run `M-x nerd-icons-install-fonts` if glyphs look wrong.

### macOS

```sh
brew tap d12frosted/emacs-plus
brew install emacs-plus@31
brew install basictex texlive   # org export
brew install ispell             # spell checking
```

### Building Emacs from source

`sh/build-emacs` clones Emacs from savannah and builds it with native
compilation. Run it again later to pull, rebuild, and reinstall.

## License

GPL v3 — see [LICENSE](LICENSE).
