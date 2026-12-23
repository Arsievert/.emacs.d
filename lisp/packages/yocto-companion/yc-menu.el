;;; yc-menu.el --- Menu and guide for yocto-companion  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Austin Sievert

;; Author: Austin Sievert <Arsievert1@gmail.com>
;; URL: https://github.com/Arsievert/.emacs.d

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; The menu and the guide: two ways to see what yocto-companion can do.
;;
;; `yc-menu' is a transient menu of every command, grouped by what you
;; are trying to do.  Its header shows the current project and whatever
;; is under point that a command could act on.  The keys are the same
;; as in `yc-command-map', so the menu also works as a key reference.
;;
;; `yc-guide' is a buffer with a setup checklist (is there a project, is
;; its container up, has it been indexed, which tools are missing) and
;; short walkthroughs of the common tasks, with a button for each step.
;;
;; Neither contacts the remote: both read the local cache, so they open
;; quickly even when the build host is down.

;;; Code:

(require 'yocto-companion)
(require 'yc-oops)
(require 'yc-nav)
(require 'yc-recipe)
(require 'yc-image)
(require 'transient)

;;;; State, read from the cache only

(defun yc-menu--vars (project)
  "Cached discovery data for PROJECT, or nil.  Never discovers."
  (and project (yc--cache-get project 'vars)))

(defun yc-menu--var (project name)
  (or (cdr (assoc name (yc--prop project :vars)))
      (cdr (assoc name (plist-get (yc-menu--vars project) :vars)))))

(defun yc-menu--tool-p (project tool)
  "Non-nil if TOOL is known to exist for PROJECT, or nothing is known yet."
  (let ((data (yc-menu--vars project)))
    (or (null data)
        (cdr (assoc (upcase tool) (yc--prop project :vars)))
        (cdr (assoc tool (plist-get data :tools))))))

(defun yc-menu--debug-info (project)
  "Return `yes', `no' or nil (unknown) for PROJECT's kernel debug info."
  (let ((config (and project (yc--cache-get project 'config))))
    (cond ((null config) nil)
          ((and (equal (cdr (assoc "CONFIG_DEBUG_INFO" config)) "y")
                (not (equal (cdr (assoc "CONFIG_DEBUG_INFO_NONE" config)) "y")))
           'yes)
          (t 'no))))

(defun yc-menu--at-point ()
  "Describe what is under point that a command could use, or nil."
  (let ((frame (ignore-errors (yc-oops-frame-at-point)))
        (config (ignore-errors (yc-config-at-point)))
        (compatible (ignore-errors (yc-compatible-at-point))))
    (cond (frame (cons "stack frame" (plist-get frame :text)))
          (config (cons "config option" config))
          (compatible (cons "compatible string" compatible))
          ((ignore-errors (yc-unit-at-point))
           (cons "systemd unit" (yc-unit-at-point)))
          ((and (derived-mode-p 'bb-mode) (yc-variable-at-point))
           (cons "variable" (yc-variable-at-point)))
          ((and (derived-mode-p 'c-mode 'c-ts-mode) (thing-at-point 'symbol t))
           (cons "symbol" (thing-at-point 'symbol t))))))

(defvar yc-menu--project nil
  "Project the menu was opened for.")

(defvar yc-menu--at-point nil
  "What was under point when the menu was opened.")

(defun yc-menu--header ()
  "Header of `yc-menu': the project and the thing at point."
  (let* ((project yc-menu--project)
         (data (yc-menu--vars project))
         (indexed (and project (yc--cache-p project 'modules)))
         (modules (and indexed (yc--cache-get project 'modules)))
         (at-point yc-menu--at-point)
         (dim (lambda (s) (propertize s 'face 'transient-inactive-value)))
         (heading (lambda (s) (propertize s 'face 'transient-heading))))
    (concat
     (funcall heading "Yocto companion")
     (cond
      ((null project)
       (concat "\n" (propertize "No project yet." 'face 'warning)
               "  Press P to add a Yocto build directory, or ? for the guide."))
      ((null data)
       (concat "  " (propertize project 'face 'transient-value)
               "  " (funcall dim (yc-project-root project))
               "\n" (propertize "Not discovered yet." 'face 'warning)
               "  Press i to look the build up (runs bitbake -e once)."))
      (t
       (concat
        "  " (propertize project 'face 'transient-value)
        "  " (funcall dim (yc-project-root project))
        "\n"
        (string-join
         (delq nil
               (list (yc-menu--var project "MACHINE")
                     (format "%s %s"
                             (or (yc-menu--var project "PN") "kernel")
                             (or (yc-menu--var project "KERNEL_VERSION") "?"))
                     (and indexed (format "%d modules" (length modules)))
                     (pcase (yc-menu--debug-info project)
                       ('yes "debug info")
                       ('no (propertize "no debug info" 'face 'warning)))
                     (funcall dim (concat "cached " (plist-get data :time)))))
         "  |  "))))
     (when at-point
       (format "\nAt point: %s %s" (car at-point)
               (propertize (cdr at-point) 'face 'transient-value)))
     "\n\n"
     (funcall heading "Project"))))

(defun yc-menu--missing (tool &rest alternatives)
  "Non-nil if none of TOOL and ALTERNATIVES exist on the remote side."
  (let ((project yc-menu--project))
    (and project
         (not (cl-some (lambda (tl) (yc-menu--tool-p project tl))
                       (cons tool alternatives))))))

(defun yc-menu--describe (text tool &rest alternatives)
  "Return TEXT, noting when TOOL is not installed on the remote."
  (if (apply #'yc-menu--missing tool alternatives)
      (format "%s (no %s on remote)" text tool)
    text))

;;;; The menu

;;;###autoload (autoload 'yc-menu "yc-menu" nil t)
(transient-define-prefix yc-menu ()
  "Show every yocto-companion command, grouped by task."
  [:description
   yc-menu--header
   :class transient-row
   ("p" "Switch" yc-project-switch)
   ("P" "Add" yc-project-add)
   ("i" "Info" yc-project-info)
   ("r" "Refresh cache" yc-refresh)
   ("?" "Guide" yc-guide)]
  [["Recipe"
    ("I" "Overview" yc-recipe-info)
    ("V" "Variable" yc-recipe-var)
    ("T" "Task" yc-recipe-task)
    ("N" "Environment" yc-recipe-env)
    ("X" "Why a task ran again" yc-bitbake-diffsigs)]
   ["Image"
    ("w" "File -> package, recipe" yc-whence)
    ("M" "Package" yc-package-info)
    ("u" "systemd unit" yc-unit)]
   ["Layers"
    ("G" "Search" yc-layers-grep)
    ("Y" "Show" yc-layers-show)]]
  [["Recipe files"
    ("F" "Visit" yc-recipe-visit)
    ("E" "bbappends" yc-recipe-bbappends)
    ("W" "Work directory" yc-recipe-workdir)
    ("L" "Task log" yc-recipe-log)
    ("R" "Recipe of a module" yc-module-recipe)
    ("A" "bbappends of a module" yc-module-bbappends)
    ("l" "Compile log of a module" yc-module-compile-log)]
   ["Kernel"
    ("S" "Source" yc-kernel-source-dired)
    ("c" "Config: built value" yc-config-show)
    ("k" "Config: Kconfig entry" yc-config-kconfig)
    ("f" "Config: layer that sets it" yc-config-fragment)]
   ["Device tree"
    ("t" "Decompile .dtb" yc-dtb-decompile)
    ("b" "Compatible -> driver" yc-compatible-driver)]]
  [["Symbols and modules"
    ("s" "Who exports symbol" yc-symbol-owner)
    ("." "Definition of export" yc-symbol-definition)
    ("n" "Module info" yc-module-info)
    ("x" "Symbol table (nm)" yc-nm)
    ("U" "Symbols a module uses" yc-module-imports)
    ("v" "Built module vs. target" yc-module-check-build)]
   ["Stack traces"
    ("O" "Decode region or buffer" yc-oops-decode-region)
    ("o" "Frame -> source line" yc-oops-goto-source)
    ("D" "Frame -> disassembly" yc-oops-disassemble)
    ("m" "Toggle clickable frames" yc-oops-mode)]
   ["Machine code"
    ("d" "Disassemble a function" yc-disassemble)
    ("a" "Disassemble line at point" yc-disassemble-at-point)
    ("y" "Copy dyndbg command" yc-dyndbg)]]
  ["Tools"
   ("e" yc-clangd-setup
    :description (lambda ()
                   (yc-menu--describe "Set up clangd/eglot" "clangd")))
   ("h" yc-struct-layout
    :description (lambda () (yc-menu--describe "Struct layout" "pahole"))
    :inapt-if (lambda () (yc-menu--missing "pahole")))
   ("g" yc-gdb-list
    :description (lambda ()
                   (yc-menu--describe "gdb list" "gdb" "gdb-multiarch"))
    :inapt-if (lambda () (yc-menu--missing "gdb" "gdb-multiarch")))]
  (interactive)
  ;; Descriptions are computed in transient's own buffer, so record the
  ;; project and the thing at point while still in the user's buffer.
  (setq yc-menu--project (yc-current-project t)
        yc-menu--at-point (yc-menu--at-point))
  (transient-setup 'yc-menu))

;;;; The guide

(defun yc-menu--prefix-key ()
  "Key `yc-command-map' is bound to, as a string, or nil."
  (let ((key (or (where-is-internal 'yc-command-map nil t)
                 ;; use-package's :bind-keymap binds the keymap itself.
                 (where-is-internal yc-command-map nil t))))
    (if key
        (key-description key)
      ;; Until its first use, a :bind-keymap key runs a stub that loads
      ;; the package.  Only bind-key's record shows which key that is.
      (let ((entry (cl-find-if
                    (lambda (b)
                      (let ((def (car-safe (cdr-safe b))))
                        (and (functionp def) (not (symbolp def))
                             ;; Skip lambdas from other packages that
                             ;; cannot be printed.
                             (ignore-errors
                               (string-search "yc-command-map"
                                              (prin1-to-string def))))))
                    (bound-and-true-p personal-keybindings))))
        (and (stringp (car-safe (car-safe entry))) (caar entry))))))

(defvar yc-menu--prefix 'unknown
  "The prefix key while a guide is drawn, or `unknown' to look it up.
Looking it up scans every keymap, which is too slow to do per key.")

(defun yc-menu--key (key)
  "Describe how to reach KEY of the command map."
  (let ((prefix (if (eq yc-menu--prefix 'unknown)
                    (yc-menu--prefix-key)
                  yc-menu--prefix)))
    (propertize (if prefix (concat prefix " " key) (concat "menu " key))
                'face 'help-key-binding)))

(defun yc-menu--button (label command)
  "Insert a button LABEL that calls COMMAND from the previous window."
  (insert-text-button
   label
   'follow-link t
   'help-echo (format "Run `%s'" command)
   'action (lambda (_)
             (let ((window (get-mru-window nil nil t)))
               (when window (select-window window)))
             (call-interactively command))))

(defun yc-menu--check (state text &optional hint)
  "Insert a checklist line: STATE is `ok', `no' or `unknown'."
  (insert (pcase state
            ('ok (propertize "  [ok] " 'face 'success))
            ('no (propertize "  [--] " 'face 'warning))
            (_   (propertize "  [ ?] " 'face 'shadow)))
          text "\n")
  (when (and hint (not (eq state 'ok)))
    (insert (propertize (concat "       " hint "\n") 'face 'shadow))))

(defun yc-menu--step (key command text)
  "Insert a walkthrough step: KEY, a button for COMMAND, then TEXT."
  (insert "    " (yc-menu--key key) "  ")
  (yc-menu--button (symbol-name command) command)
  (insert "\n        " text "\n"))

(defun yc-menu--insert-checklist (project)
  (let* ((data (yc-menu--vars project))
         (container (and project (ignore-errors (yc--container project))))
         (indexed (and project (yc--cache-p project 'modules)))
         (modules (and indexed (yc--cache-get project 'modules)))
         (debug (yc-menu--debug-info project))
         (warning (and project (ignore-errors (yc--ssh-sharing-warning project)))))
    (insert (propertize "Setup\n" 'face 'bold))
    (yc-menu--check (if project 'ok 'no)
                    (if project
                        (format "Project %s  (%s)" project
                                (yc-project-root project))
                      "No project")
                    (format "Add the build directory (the one with \
conf/local.conf) with %s." (yc-menu--key "P")))
    (when container
      (yc-menu--check (if (and (car container)
                               (yc--container-running-p container))
                          'ok 'no)
                      (format "Container %s is running" (cdr container))
                      (format "Not running, or %s is not reachable.  Try: \
%s start %s"
                              (or (car container) "podman")
                              (or (car container) "podman") (cdr container))))
    (when warning (yc-menu--check 'no "ssh connection sharing" warning))
    (when project
      (yc-menu--check (if data 'ok 'no)
                      (if data
                          (format "Build discovered via %s on %s"
                                  (plist-get data :source) (plist-get data :time))
                        "Build not discovered yet")
                      (format "%s runs bitbake -e once and caches the result."
                              (yc-menu--key "i")))
      (yc-menu--check (cond (indexed 'ok) (data 'no) (t 'unknown))
                      (if indexed
                          (format "%d kernel modules indexed" (length modules))
                        "Modules, config and symbols not indexed yet")
                      "Happens by itself the first time a command needs it.")
      (yc-menu--check (pcase debug ('yes 'ok) ('no 'no) (_ 'unknown))
                      "Kernel built with debug info"
                      (if (eq debug 'no)
                          "Without it you get symbols and disassembly but no \
source lines.\n       Add CONFIG_DEBUG_INFO_DWARF_TOOLCHAIN_DEFAULT=y in a \
.cfg fragment and rebuild."
                        "Known once the build is indexed."))
      (when data
        (dolist (tool '(("clangd" . "needed for eglot in the kernel source")
                        ("pahole" . "needed for struct layouts")
                        ("gdb" . "needed for gdb list")))
          (yc-menu--check
           (if (or (yc-menu--tool-p project (car tool))
                   (and (equal (car tool) "gdb")
                        (yc-menu--tool-p project "gdb-multiarch")))
               'ok 'no)
           (format "%s on the remote side" (car tool))
           (format "Optional; %s.  Install it there, then refresh with %s."
                   (cdr tool) (yc-menu--key "r"))))))
    (insert "\n")))

(defun yc-menu--insert-walkthroughs ()
  (insert (propertize "Track something down\n" 'face 'bold))
  (insert "    Start from what you see on the target and work back to the \
line that causes it.\n")
  (yc-menu--step "u" 'yc-unit
                 "A systemd unit: who ships it, whether and why it is \
enabled, the drop-ins\n        that change it, the units that refer to it, \
and where its recipe gets it from.")
  (yc-menu--step "w" 'yc-whence
                 "Any file of the image: the package and recipe behind it, \
its bbappends, and\n        every line of them that mentions it.")
  (yc-menu--step "M" 'yc-package-info
                 "A package: the chain of dependencies that pulled it into \
the image.")
  (yc-menu--step "V" 'yc-recipe-var
                 "A variable of a recipe: its value and every file:line that \
set, appended to\n        or removed from it, in order.  Runs bitbake -e \
once per recipe.")
  (yc-menu--step "T" 'yc-recipe-task
                 "A task: its definition and every :append and :prepend, \
with the script that results.")
  (yc-menu--step "I" 'yc-recipe-info
                 "A recipe on one page: bbappends in order, classes, key \
variables, sources, packages, logs.")
  (yc-menu--step "G" 'yc-layers-grep
                 "Search the recipes, classes and configuration of every \
layer.")
  (insert "    In a recipe file, M-. follows what is at point: a class, a \
required file, a file:// entry,\n    a variable (to every place that sets \
it), a task (to every piece of it).\n")
  (insert "\n" (propertize "Find your way around a build\n" 'face 'bold))
  (yc-menu--step "F" 'yc-recipe-visit
                 "Open any recipe by name; E opens its bbappends.")
  (yc-menu--step "W" 'yc-recipe-workdir
                 "Browse a built recipe's work directory: source, build \
output, packaging trees.")
  (yc-menu--step "L" 'yc-recipe-log
                 "Open one of its task logs, newest first.  Compiler \
messages are links;\n        C-c C-s there opens the run script bitbake \
executed.")
  (yc-menu--step "S" 'yc-kernel-source-dired
                 "Browse the kernel source tree this build uses, in Dired.")
  (yc-menu--step "c" 'yc-config-show
                 "With point on a CONFIG_ name: its value in the built \
.config.\n        k jumps to the Kconfig entry, f to the layer file that sets it.")
  (yc-menu--step "t" 'yc-dtb-decompile
                 "Decompile the built device tree.  RET on a compatible \
string\n        there visits the driver.")
  (yc-menu--step "s" 'yc-symbol-owner
                 "Which module exports the symbol at point; . visits its \
definition.")
  (insert "\n" (propertize "Decode a crash\n" 'face 'bold))
  (insert "    Paste the oops into any buffer, or stay in the serial/vterm \
buffer it arrived in.\n")
  (yc-menu--step "O" 'yc-oops-decode-region
                 "Annotate every frame in the region (or buffer) with its \
source line,\n        and warn if the trace is from a different kernel than \
this build.")
  (yc-menu--step "m" 'yc-oops-mode
                 "Make frames clickable in place: RET for the source line, \
M-RET for the\n        disassembly with the faulting instruction highlighted.")
  (yc-menu--step "v" 'yc-module-check-build
                 "Compare a built module with the srcversion the board \
reports.")
  (insert "\n" (propertize "Look at machine code\n" 'face 'bold))
  (yc-menu--step "d" 'yc-disassemble
                 "Pick a module (or vmlinux) and a function.  In the result, \
RET on a\n        file:line goes to the source, g disassembles again.")
  (yc-menu--step "a" 'yc-disassemble-at-point
                 "From a C file: the function around point, with this line's \
instructions\n        highlighted.")
  (insert "\n" (propertize "Work on a module\n" 'face 'bold))
  (yc-menu--step "R" 'yc-module-recipe
                 "The recipe that builds a module; A its bbappends, l its \
compile log.")
  (yc-menu--step "e" 'yc-clangd-setup
                 "Write compile_commands.json and .clangd so eglot works in \
the kernel\n        source and in out-of-tree modules.")
  (yc-menu--step "y" 'yc-dyndbg
                 "Copy a dynamic debug command for the function at point.")
  (insert "\n" (propertize "After a rebuild\n" 'face 'bold))
  (yc-menu--step "r" 'yc-refresh
                 "Rebuild the local cache in the background.  Everything \
above is answered\n        from that cache, so a stale one gives stale answers.")
  (insert "\n"))

(defun yc-menu--setting (name text &optional option)
  "Insert a settings line: NAME, then TEXT.
With OPTION, a user option, NAME is a button that customizes it."
  (insert "    ")
  (if option
      (insert-text-button name
                          'follow-link t
                          'help-echo (format "Customize `%s'" option)
                          'action (lambda (_) (customize-option option)))
    (insert (propertize name 'face 'font-lock-constant-face)))
  (insert (make-string (max 2 (- 26 (length name))) ?\s) text "\n"))

(defun yc-menu--insert-settings ()
  (insert (propertize "Change how the build is found\n" 'face 'bold))
  (insert "    A project is an entry (NAME . PLIST) of ")
  (insert-text-button "yc-projects"
                      'follow-link t
                      'action (lambda (_) (customize-option 'yc-projects)))
  (insert ".  A project added with "
          (yc-menu--key "P")
          " has only :root;\n    declare it there to give it the other keys.  \
Refresh with "
          (yc-menu--key "r")
          " after a change.\n")
  (yc-menu--setting ":root"
                    "The build directory, the one with conf/local.conf.")
  (yc-menu--setting ":init"
                    "Shell command that sets up the bitbake environment, \
run from :root.\n                              Replaces the search for \
init-build-env and oe-init-build-env.")
  (yc-menu--setting ":kernel-recipe"
                    "Recipe asked for the kernel's locations.")
  (yc-menu--setting ":module-dirs"
                    "More directories to search for .ko files, added to the \
work directories.")
  (yc-menu--setting ":vars"
                    "Alist of (\"NAME\" . \"VALUE\").  Each entry replaces \
what was discovered\n                              for that name; the other \
names keep their discovered values.")
  (insert "\n    Names :vars takes\n")
  (yc-menu--setting "  locations"
                    "TMPDIR  TOPDIR  WORKDIR  B  S  STAGING_KERNEL_DIR  \
STAGING_KERNEL_BUILDDIR\n                              DEPLOY_DIR_IMAGE  \
PKGDATA_DIR  STAGING_BINDIR_TOOLCHAIN")
  (yc-menu--setting "  kernel and machine"
                    "MACHINE  ARCH  PN  PV  FILE  KERNEL_VERSION  \
KERNEL_DEVICETREE\n                              TARGET_PREFIX  \
MULTIMACH_TARGET_SYS")
  (yc-menu--setting "  layers"
                    "BBLAYERS, the whole list, for the search for what sets \
a CONFIG_ option.")
  (yc-menu--setting "  debug info paths"
                    "KERNEL_CC  DEBUG_PREFIX_MAP  TARGET_DBGSRC_DIR  \
KERNEL_SRC_PATH")
  (yc-menu--setting "  tools"
                    "OBJDUMP  NM  ADDR2LINE  READELF  DTC  PAHOLE  GDB  \
CLANGD, as absolute\n                              paths on the remote side.")
  (insert "\n    Options for every project\n")
  (yc-menu--setting "yc-init-command"
                    "The default for :init." 'yc-init-command)
  (yc-menu--setting "yc-kernel-recipe"
                    "The default for :kernel-recipe." 'yc-kernel-recipe)
  (yc-menu--setting "yc-remote-shell"
                    "Shell that runs every remote script." 'yc-remote-shell)
  (yc-menu--setting "yc-default-project"
                    "Project used when none is selected." 'yc-default-project)
  (yc-menu--setting "yc-cache-directory"
                    "Where the local cache is kept." 'yc-cache-directory)
  (yc-menu--setting "yc-clangd-remove-flags"
                    "The whole list of GCC flags the .clangd file removes."
                    'yc-clangd-remove-flags)
  (yc-menu--setting "yc-disasm-show-source"
                    "Source lines between instructions in a disassembly."
                    'yc-disasm-show-source)
  (insert "\n"))

(defvar-keymap yc-guide-mode-map
  :doc "Keymap for `yc-guide-mode'."
  "m" #'yc-menu
  "g" #'yc-guide)

(define-derived-mode yc-guide-mode special-mode "yc-Guide"
  "Major mode for the yocto-companion guide.
\\<yc-guide-mode-map>\\[yc-menu] opens the menu, \\[yc-guide] redraws.")

(with-eval-after-load 'evil
  (when (fboundp 'evil-set-initial-state)
    (evil-set-initial-state 'yc-guide-mode 'motion)))

;;;###autoload
(defun yc-guide ()
  "Show a setup checklist and walkthroughs for yocto-companion."
  (interactive)
  (let* ((project (yc-current-project t))
         (prefix (yc-menu--prefix-key))
         (yc-menu--prefix prefix))
    (with-current-buffer (get-buffer-create "*yc-guide*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (yc-guide-mode)
        (insert (propertize "Yocto companion\n" 'face 'info-title-1)
                "Work in a Yocto build tree that lives in a container or \
on a build host.\nOnly Emacs runs here; bitbake and the cross tools run over \
TRAMP.\n\n"
                (if prefix
                    (format "Commands are under %s; %s shows them all as a \
menu.  Here, m opens the menu and g redraws.\n\n"
                            (propertize prefix 'face 'help-key-binding)
                            (yc-menu--key "K"))
                  "No prefix key is bound: use M-x yc-menu (m here) and the \
keys shown in it, or\nbind `yc-command-map' to a key.\n\n"))
        (yc-menu--insert-checklist project)
        (yc-menu--insert-walkthroughs)
        (yc-menu--insert-settings)
        (insert (propertize "With Embark\n" 'face 'bold)
                "    embark-act on a stack frame, a CONFIG_ name, a \
compatible string, a module name,\n    a unit name, a bitbake variable or a \
path of the image offers the matching actions;\n    embark-dwim does the \
obvious one.  The same works on candidates in the minibuffer.\n")
        (goto-char (point-min)))
      (pop-to-buffer-same-window (current-buffer)))))

(provide 'yc-menu)
;;; yc-menu.el ends here
