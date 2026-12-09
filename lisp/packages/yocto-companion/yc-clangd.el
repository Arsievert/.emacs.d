;;; yc-clangd.el --- Compile commands and eglot for yocto-companion  -*- lexical-binding: t -*-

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

;; `yc-clangd-setup' prepares the kernel source (and each out-of-tree
;; module) for clangd: it runs the kernel's own
;; scripts/clang-tools/gen_compile_commands.py against the build
;; directory and writes a .clangd file that drops the GCC-only flags
;; clangd rejects.  Eglot then starts clangd on the remote by itself when
;; you visit a file over TRAMP.
;;
;; The two things that usually go wrong are reported instead of failing
;; silently: clangd missing on the remote, and a build directory with no
;; .cmd files (rm_work, or a kernel restored from sstate).

;;; Code:

(require 'yocto-companion)

(defcustom yc-clangd-remove-flags
  '("-mabi=lp64" "-mno-fdpic" "-fconserve-stack" "-fno-allow-store-data-races"
    "-fno-var-tracking-assignments" "-fno-ipa-sra" "-fno-ipa-cp-clone"
    "-fno-partial-inlining" "-femit-struct-debug-baseonly"
    "-fmin-function-alignment=*" "-fzero-init-padding-bits=*"
    "-fno-sched-pressure" "-fsched-pressure" "-fno-tree-loop-im"
    "-fno-section-anchors" "-fno-gcse" "-fno-caller-saves"
    "-fplugin=*" "-fplugin-arg-*" "-mindirect-branch=*"
    "-mindirect-branch-register" "-mfunction-return=*" "-mrecord-mcount"
    "-mstack-protector-guard=*" "-mstack-protector-guard-reg=*"
    "-mstack-protector-guard-offset=*" "-mgeneral-regs-only"
    "-mpreferred-stack-boundary=*" "-mskip-rax-setup" "-mno-thumb-interwork"
    "-mapcs" "-mno-sched-prolog" "-mtp=*" "-mstack-protector-guard-symbol=*"
    "-fcanon-prefix-map" "-fuse-ld=*" "-Wa,*" "--param=*" "--param"
    "-Wno-maybe-uninitialized" "-Wno-alloc-size-larger-than"
    "-Wimplicit-fallthrough=*" "-Wno-stringop-overflow"
    "-Wno-stringop-truncation" "-Wno-format-truncation"
    "-Wno-format-overflow" "-Wno-restrict" "-Wno-packed-not-aligned"
    "-Wno-dangling-pointer" "-Wno-unused-but-set-variable")
  "GCC flags to strip from compile commands, as clangd `Remove' globs."
  :type '(repeat string)
  :group 'yocto-companion)

(defun yc-clangd--config ()
  "Contents of the .clangd file."
  (concat "# Written by yocto-companion (yc-clangd-setup).\n"
          "CompileFlags:\n"
          "  Remove:\n"
          (mapconcat (lambda (f) (format "    - \"%s\"\n" f))
                     yc-clangd-remove-flags "")
          "Diagnostics:\n"
          "  Suppress: [unknown-warning-option, unused-command-line-argument]\n"))

(defun yc-clangd--module-dirs (project)
  "Source directories of the out-of-tree modules of PROJECT."
  (delete-dups
   (mapcar (lambda (e)
             (directory-file-name (file-name-directory (plist-get e :path))))
           (cl-remove-if-not (lambda (e) (eq (plist-get e :origin) 'out-of-tree))
                             (yc-modules project)))))

(defun yc-clangd--script (project)
  (let ((dirs (yc-clangd--module-dirs project)))
    (concat
     (yc--script-head project)
     (format "KSRC=%s\nKB=%s\nPY=%s\nCFG=%s\n"
             (yc--q (yc-kernel-source project)) (yc--q (yc-kernel-build project))
             (yc--q (or (yc-tool project "python3" t) "python3"))
             (yc--q (yc-clangd--config)))
     "GEN=\"$KSRC/scripts/clang-tools/gen_compile_commands.py\"
[ -f \"$GEN\" ] || { echo \"@@yc-error $GEN is missing (kernel older than 5.9?)\"; exit 0; }
if [ -z \"$(find \"$KB\" -maxdepth 3 -name '.*.o.cmd' -print -quit 2>/dev/null)\" ]; then
  echo '@@yc-nocmd'; exit 0
fi
gen() {  # OUTPUT-DIR PATHS...
  out=$1; shift
  \"$PY\" \"$GEN\" -d \"$KB\" -o \"$out/compile_commands.json\" \"$@\" 2>&1 \\
    && printf '%s' \"$CFG\" > \"$out/.clangd\" \\
    && echo \"@@yc-wrote $out $(grep -c '\"file\"' \"$out/compile_commands.json\")\"
}
gen \"$KSRC\" \"$KB\"
"
     (mapconcat (lambda (d) (format "gen %s %s\n" (yc--q d) (yc--q d)))
                dirs "")
     "echo '@@yc-done'\n")))

(defun yc-clangd--force-compile (project)
  "Recompile the kernel of PROJECT so that its .cmd files exist again."
  (let ((default-directory (yc-project-root project))
        (compilation-buffer-name-function (lambda (_) "*yc-bitbake*")))
    (compile
     (format "%s -c %s"
             yc-remote-shell
             (yc--q (concat (yc--script-head project)
                            (yc--env-function project)
                            "yc_env >/dev/null && cd \"$YC_ROOT\" && "
                            (format "bitbake -c compile -f %s"
                                    (yc--q (or (yc--prop project :kernel-recipe)
                                               yc-kernel-recipe)))))))))

;;;###autoload
(defun yc-clangd-setup (project)
  "Generate compile_commands.json and .clangd for PROJECT's kernel.
Out-of-tree modules get their own pair next to their sources.  Run it
again after a rebuild that adds or removes source files."
  (interactive (list (yc-current-project)))
  (unless (yc-tool project "clangd" t)
    (message "Note: clangd is not installed on the remote side of %s; the \
compile database will be written, but eglot cannot start until it is"
             project)
    (sit-for 2))
  (message "Generating compile commands for %s..." project)
  (yc--async
   project (yc-clangd--script project)
   (lambda (_rc output)
     (let ((error-text (yc--marker output "error"))
           (wrote nil) (start 0))
       (while (string-match "^@@yc-wrote \\(.+\\) \\([0-9]+\\)$" output start)
         (setq start (match-end 0))
         (push (format "%s (%s files)" (match-string 1 output)
                       (match-string 2 output))
               wrote))
       (cond
        (error-text (message "yocto-companion: %s" error-text))
        ((yc--marker output "nocmd")
         (if (y-or-n-p "The kernel build directory has no .cmd files \
(rm_work, or restored from sstate).  Force a kernel compile? ")
             (yc-clangd--force-compile project)
           (message "Run `bitbake -c compile -f %s' and try again"
                    (or (yc--prop project :kernel-recipe) yc-kernel-recipe))))
        ((not wrote)
         (message "gen_compile_commands.py failed: %s" (string-trim output)))
        (t
         (message "Wrote compile_commands.json and .clangd in %s.%s"
                  (string-join (nreverse wrote) ", ")
                  (if (yc-tool project "clangd" t)
                      "  Visit a source file and run M-x eglot; clangd \
indexes in the background on the remote."
                    "  Install clangd on the remote, then `yc-refresh' and \
M-x eglot."))))))))

(provide 'yc-clangd)
;;; yc-clangd.el ends here
