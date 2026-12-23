;;; yocto-companion.el --- Work in a remote Yocto build tree  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Austin Sievert

;; Author: Austin Sievert <Arsievert1@gmail.com>
;; URL: https://github.com/Arsievert/.emacs.d
;; Version: 0.1
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, c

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

;; Tools for working in a Yocto build tree over TRAMP (ssh, podman,
;; docker, or several hops).  Only Emacs runs locally; bitbake, the
;; cross binutils and dtc run on the remote.
;;
;; It asks bitbake once where things are, caches the answer locally,
;; and uses it to jump between related parts of a build: recipes and
;; bbappends, task logs, kernel config and the fragments that set it,
;; device trees and their drivers, modules and their symbols, and
;; machine code or a stack trace and its source.
;;
;; This file loads the base files and holds what spans them: refreshing
;; a project, the summary of what was resolved for it, and the command
;; map.
;;
;;   yc-core.el     projects, remote commands, the local cache, and
;;                  discovery of the build's layout and toolchain
;;   yc-kernel.el   the kernel's modules, config and symbols; debug-info
;;                  paths
;;   yc-layers.el   the layers and the recipes in them
;;   yc-view.el     `yc-view-mode', the read-only buffers of links
;;
;;   yc-nav.el      recipes, kernel config, symbols, device tree
;;   yc-recipe.el   a recipe as bitbake sees it: variable history,
;;                  task pieces, sources, overview; task signatures
;;   yc-image.el    the built image: which package ships a file, why a
;;                  package is installed, systemd units
;;   yc-bb.el       `yc-bb-mode': xref and eldoc in recipe files
;;   yc-disasm.el   disassembly and source <-> asm
;;   yc-nm.el       symbol tables, and the symbols a module uses
;;   yc-oops.el     stack trace decoding
;;   yc-clangd.el   compile_commands.json and eglot
;;   yc-menu.el     `yc-menu', a transient menu of every command, and
;;                  `yc-guide', a setup checklist and walkthrough
;;   yc-embark.el   embark targets and actions (loaded if embark is)
;;
;; A project is a TRAMP directory that holds a Yocto build (the one with
;; conf/local.conf), for example
;;
;;   /podman:my-builder:/workdir/build/
;;   /ssh:buildhost|podman:my-builder:/workdir/build/
;;
;; Declare projects in `yc-projects' or add them with `yc-project-add'.
;; Bind `yc-command-map' to a prefix key; nothing is bound globally.
;; Start with `M-x yc-menu', which shows every command.  `M-x yc-guide'
;; covers setup.

;;; Code:

(require 'yc-core)
(require 'yc-kernel)
(require 'yc-layers)
(require 'yc-view)

;;;; Refresh and info

;;;###autoload
(defun yc-refresh (project)
  "Rebuild every index for PROJECT in the background.
Run this after a rebuild."
  (interactive (list (yc-current-project)))
  (yc--forget project)
  ;; Recipe environments and the image index are fetched again on
  ;; next use.
  (let ((dir (yc--cache-dir project)))
    (when (file-directory-p (expand-file-name "env" dir))
      (delete-directory (expand-file-name "env" dir) t))
    (dolist (file (and (file-directory-p dir)
                       (directory-files dir t "\\`image-.*\\.eld\\'")))
      (delete-file file)))
  (run-hook-with-args 'yc-refresh-functions project)
  (message "yocto-companion: refreshing %s in the background..." project)
  (let ((step (lambda (function)
                ;; A step that fails reports which refresh stopped, and
                ;; why.
                (lambda (_rc out)
                  (condition-case-unless-debug err
                      (funcall function out)
                    (error
                     (message "yocto-companion: refreshing %s stopped: %s"
                              project (error-message-string err))))))))
    (yc--async
     project (yc--discovery-script project)
     (funcall
      step
      (lambda (out)
        (yc--discovery-ingest project out)
        (yc--async
         project (yc--index-script project)
         (funcall
          step
          (lambda (out)
            (yc--index-ingest project out)
            (message "yocto-companion: %s refreshed (%d modules); recipes..."
                     project (length (yc--cache-get project 'modules)))
            (yc--async
             project (yc--recipes-script project)
             (funcall
              step
              (lambda (out)
                (yc--recipes-ingest project out)
                (message "yocto-companion: %s fully refreshed"
                         project))))))))))))

;;;###autoload
(defun yc-project-info (project)
  "Show what was resolved for PROJECT."
  (interactive (list (yc-current-project)))
  (let* ((data (yc--discovery project))
         (indexed (yc--cache-p project 'modules))
         (modules (yc--cache-get project 'modules))
         (config (yc--cache-get project 'config))
         (warning (yc--ssh-sharing-warning project)))
    (with-current-buffer (get-buffer-create "*yc-project*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Project        %s\nRoot           %s\n"
                        project (yc-project-root project))
                (format "Discovered     %s via %s\nCache          %s\n\n"
                        (plist-get data :time) (plist-get data :source)
                        (abbreviate-file-name (yc--cache-dir project))))
        (dolist (row '(("Machine" . "MACHINE") ("Kernel recipe" . "PN")
                       ("Kernel version" . "KERNEL_VERSION")
                       ("Arch" . "ARCH") ("Tool prefix" . "TARGET_PREFIX")
                       ("Kernel source" . "STAGING_KERNEL_DIR")
                       ("Kernel build" . "B")
                       ("Build artifacts" . "STAGING_KERNEL_BUILDDIR")
                       ("Deploy dir" . "DEPLOY_DIR_IMAGE")))
          (insert (format "%-14s %s\n" (car row)
                          (or (yc-var project (cdr row)) "(unknown)"))))
        (insert "\n")
        (dolist (tool (append yc--cross-tools '("dtc") yc--host-tools))
          (insert (format "%-14s %s\n" tool
                          (or (yc-tool project tool t) "(not found)"))))
        (insert "\n"
                (if indexed
                    (format "Modules        %d indexed (%d out-of-tree)\n"
                            (length modules)
                            (cl-count 'out-of-tree modules
                                      :key (lambda (e) (plist-get e :origin))))
                  "Modules        not indexed yet\n"))
        (when config
          (insert (format "Debug info     %s\n"
                          (if (yc--debug-info-configured-p project)
                              "enabled"
                            "DISABLED (CONFIG_DEBUG_INFO_NONE): no source \
lines, only symbols and disassembly"))))
        (when warning (insert "\nWarning: " warning "\n"))
        (goto-char (point-min))
        (special-mode))
      (pop-to-buffer-same-window (current-buffer)))))

;;;; Command map

(defvar-keymap yc-command-map
  :doc "Prefix map for yocto-companion.  Bind it to a key of your choice."
  "p" #'yc-project-switch
  "P" #'yc-project-add
  "i" #'yc-project-info
  "r" #'yc-refresh
  "d" 'yc-disassemble
  "a" 'yc-disassemble-at-point
  "o" 'yc-oops-goto-source
  "D" 'yc-oops-disassemble
  "O" 'yc-oops-decode-region
  "m" 'yc-oops-mode
  "v" 'yc-module-check-build
  "S" 'yc-kernel-source-dired
  "c" 'yc-config-show
  "k" 'yc-config-kconfig
  "f" 'yc-config-fragment
  "s" 'yc-symbol-owner
  "." 'yc-symbol-definition
  "n" 'yc-module-info
  "x" 'yc-nm
  "U" 'yc-module-imports
  "t" 'yc-dtb-decompile
  "b" 'yc-compatible-driver
  "R" 'yc-module-recipe
  "A" 'yc-module-bbappends
  "l" 'yc-module-compile-log
  "F" 'yc-recipe-visit
  "W" 'yc-recipe-workdir
  "L" 'yc-recipe-log
  "E" 'yc-recipe-bbappends
  "e" 'yc-clangd-setup
  "h" 'yc-struct-layout
  "g" 'yc-gdb-list
  "y" 'yc-dyndbg
  "I" 'yc-recipe-info
  "V" 'yc-recipe-var
  "T" 'yc-recipe-task
  "N" 'yc-recipe-env
  "w" 'yc-whence
  "u" 'yc-unit
  "M" 'yc-package-info
  "G" 'yc-layers-grep
  "Y" 'yc-layers-show
  "X" 'yc-bitbake-diffsigs
  "K" 'yc-menu
  "?" 'yc-guide)
(fset 'yc-command-map yc-command-map)

(autoload 'yc-disassemble "yc-disasm" nil t)
(autoload 'yc-disassemble-at-point "yc-disasm" nil t)
(autoload 'yc-oops-goto-source "yc-oops" nil t)
(autoload 'yc-oops-disassemble "yc-oops" nil t)
(autoload 'yc-oops-decode-region "yc-oops" nil t)
(autoload 'yc-oops-mode "yc-oops" nil t)
(autoload 'yc-module-check-build "yc-oops" nil t)
(autoload 'yc-kernel-source-dired "yc-nav" nil t)
(autoload 'yc-config-show "yc-nav" nil t)
(autoload 'yc-config-kconfig "yc-nav" nil t)
(autoload 'yc-config-fragment "yc-nav" nil t)
(autoload 'yc-symbol-owner "yc-nav" nil t)
(autoload 'yc-symbol-definition "yc-nav" nil t)
(autoload 'yc-module-info "yc-nav" nil t)
(autoload 'yc-dtb-decompile "yc-nav" nil t)
(autoload 'yc-compatible-driver "yc-nav" nil t)
(autoload 'yc-module-recipe "yc-nav" nil t)
(autoload 'yc-module-bbappends "yc-nav" nil t)
(autoload 'yc-module-compile-log "yc-nav" nil t)
(autoload 'yc-recipe-visit "yc-nav" nil t)
(autoload 'yc-recipe-workdir "yc-nav" nil t)
(autoload 'yc-recipe-log "yc-nav" nil t)
(autoload 'yc-recipe-bbappends "yc-nav" nil t)
(autoload 'yc-disassemble-module "yc-disasm" nil t)
(autoload 'yc-disassemble-symbol "yc-disasm" nil t)
(autoload 'yc-nm "yc-nm" nil t)
(autoload 'yc-module-imports "yc-nm" nil t)
(autoload 'yc-struct-layout "yc-nav" nil t)
(autoload 'yc-gdb-list "yc-nav" nil t)
(autoload 'yc-dyndbg "yc-nav" nil t)
(autoload 'yc-clangd-setup "yc-clangd" nil t)
(autoload 'yc-recipe-info "yc-recipe" nil t)
(autoload 'yc-recipe-var "yc-recipe" nil t)
(autoload 'yc-recipe-task "yc-recipe" nil t)
(autoload 'yc-recipe-env "yc-recipe" nil t)
(autoload 'yc-recipe-sources "yc-recipe" nil t)
(autoload 'yc-layers-grep "yc-recipe" nil t)
(autoload 'yc-layers-show "yc-recipe" nil t)
(autoload 'yc-bitbake-diffsigs "yc-recipe" nil t)
(autoload 'yc-whence "yc-image" nil t)
(autoload 'yc-unit "yc-image" nil t)
(autoload 'yc-package-info "yc-image" nil t)
(autoload 'yc-image-select "yc-image" nil t)
(autoload 'yc-image-rootfs-dired "yc-image" nil t)
(autoload 'yc-bb-mode "yc-bb" nil t)
(autoload 'yc-menu "yc-menu" nil t)
(autoload 'yc-guide "yc-menu" nil t)

;; Functions the files call in one another.
(autoload 'yc-oops-frame-at-point "yc-oops")
(autoload 'yc-disasm--run "yc-disasm")
(autoload 'yc-disasm--function-at-point "yc-disasm")
(autoload 'yc-image-installed-p "yc-image")
(autoload 'yc-image--pkgdata-recipe "yc-image")

(with-eval-after-load 'embark
  (require 'yc-embark nil t))

(provide 'yocto-companion)
;;; yocto-companion.el ends here
