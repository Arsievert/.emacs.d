;;; yc-kernel.el --- Kernel indexes for yocto-companion  -*- lexical-binding: t -*-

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

;; What is known about the kernel a project builds:
;;
;;   indexes      modules, the .config, Module.symvers and module
;;                aliases, built with one remote command and cached
;;   debug info   the path rewrites that lead from a path in DWARF to
;;                the file in the build tree
;;   preamble     shell text shared by the scripts that inspect objects

;;; Code:

(require 'yc-core)

;;;; Kernel locations

(defun yc-kernel-source (project) (yc--need-var project "STAGING_KERNEL_DIR"))
(defun yc-kernel-build (project) (yc--need-var project "B"))

;;;; Indexes: modules, config, symvers, aliases

(defun yc--work-base (project)
  "Directory holding the machine-specific recipe workdirs."
  (directory-file-name
   (file-name-directory
    (directory-file-name
     (file-name-directory (yc--need-var project "WORKDIR"))))))

(defun yc--index-script (project)
  (let ((kbuild (yc-kernel-build project)))
    (concat
     (yc--script-head project)
     (format "KB=%s\nWB=%s\nEXTRA=%s\n"
             (yc--q kbuild) (yc--q (yc--work-base project))
             (yc--q (string-join (yc--prop project :module-dirs) " ")))
     "echo '@@yc-section modules'
kos=$(find \"$WB\" $EXTRA \\( -type d \\( -name image -o -name package \
-o -name sysroot-destdir -o -name 'recipe-sysroot*' -o -name rootfs \
-o -name 'pkgdata*' -o -name 'deploy-*' -o -name temp -o -name .git \\) -prune \\) \
-o \\( -path '*/packages-split/*' ! -path '*/packages-split/*-dbg*' -prune \\) \
-o -name '*.ko' -type f -print 2>/dev/null)
printf '%s\\n' \"$kos\"
dirs=$(printf '%s\\n' \"$kos\" | grep -v \"^$KB/\" | sed 's,/[^/]*$,,' | sort -u)
echo '@@yc-section config'
cat \"$KB/.config\" 2>/dev/null
echo '@@yc-section symvers'
for f in \"$KB/Module.symvers\" $(for d in $dirs; do echo \"$d/Module.symvers\"; done); do
  [ -f \"$f\" ] && awk -F'\\t' '{print $2 \"\\t\" $3 \"\\t\" $4}' \"$f\"
done
echo '@@yc-section aliases'
grep -r --include='*.mod.c' '^MODULE_ALIAS(' \"$KB\" $dirs 2>/dev/null \
| sed 's,^.*/\\([^/]*\\)\\.mod\\.c:MODULE_ALIAS(\"\\(.*\\)\");.*$,\\1 \\2,'
echo '@@yc-section end'
")))

(defun yc--module-name (name)
  "Normalise module NAME the way the kernel does (dashes are underscores)."
  (replace-regexp-in-string "-" "_" name))

(defun yc--parse-modules (text kbuild)
  "Build module index entries from the find output TEXT.
KBUILD is the kernel build directory; modules under it are in-tree."
  (let ((table (make-hash-table :test #'equal)) result)
    (dolist (path (split-string text "\n" t))
      (let* ((name (yc--module-name (file-name-base path)))
             (dbg (string-match-p "/packages-split/" path))
             (in-tree (string-prefix-p (file-name-as-directory kbuild) path))
             (recipe (if (string-match "/work/[^/]+/\\([^/]+\\)/[^/]+/" path)
                         (match-string 1 path)
                       "?"))
             (entry (list :name name :path path :recipe recipe
                          :origin (cond (dbg 'dbg-package)
                                        (in-tree 'in-tree)
                                        (t 'out-of-tree))))
             (old (gethash name table)))
        ;; A build-tree copy beats a -dbg package copy of the same module.
        (when (or (null old) (eq (plist-get old :origin) 'dbg-package))
          (puthash name entry table))))
    (maphash (lambda (_ e) (push e result)) table)
    (sort result (lambda (a b) (string< (plist-get a :name)
                                        (plist-get b :name))))))

(defun yc--parse-config (text)
  "Parse kernel .config TEXT into an alist of (\"CONFIG_X\" . VALUE).
Options that are explicitly \"is not set\" get the value \"n\"."
  (let (result)
    (dolist (line (split-string text "\n" t))
      (cond ((string-match "\\`\\(CONFIG_[A-Za-z0-9_]+\\)=\\(.*\\)\\'" line)
             (push (cons (match-string 1 line) (match-string 2 line)) result))
            ((string-match "\\`# \\(CONFIG_[A-Za-z0-9_]+\\) is not set" line)
             (push (cons (match-string 1 line) "n") result))))
    (nreverse result)))

(defun yc--parse-symvers (text)
  "Parse reduced Module.symvers TEXT into a list of (SYMBOL MODULE TYPE)."
  (let (result)
    (dolist (line (split-string text "\n" t))
      (let ((f (split-string line "\t")))
        (when (and (nth 1 f) (not (string-empty-p (car f))))
          (push (list (nth 0 f) (nth 1 f) (or (nth 2 f) "")) result))))
    (nreverse result)))

(defun yc--parse-aliases (text)
  "Parse \"MODULE ALIAS\" lines in TEXT into a list of (ALIAS . MODULE)."
  (let (result)
    (dolist (line (split-string text "\n" t))
      (when (string-match "\\`\\([^ ]+\\) \\(.+\\)\\'" line)
        (push (cons (match-string 2 line)
                    (yc--module-name (match-string 1 line)))
              result)))
    (nreverse result)))

(defun yc--parse-modules-alias (text)
  "Parse a depmod modules.alias file TEXT into a list of (ALIAS . MODULE)."
  (let (result)
    (dolist (line (split-string text "\n" t))
      (when (string-match "\\`alias \\([^ ]+\\) \\([^ ]+\\)\\'" line)
        (push (cons (match-string 1 line)
                    (yc--module-name (match-string 2 line)))
              result)))
    (nreverse result)))

(defun yc--index-ingest (project output)
  (let* ((sections (yc--sections output))
         (config (yc--parse-config (cdr (assoc "config" sections))))
         ;; No .config means the kernel is not built yet.  Do not save
         ;; the empty indexes: a saved index is trusted even when empty.
         (unbuilt (null config)))
    (unless (assoc "end" sections)
      (error "yocto-companion: indexing %s failed: %s" project
             (substring output 0 (min 300 (length output)))))
    (when unbuilt
      (message "yocto-companion: no kernel .config in %s; index of %s kept \
for this session only" (yc-kernel-build project) project))
    (yc--cache-put project 'modules
                   (yc--parse-modules (cdr (assoc "modules" sections))
                                      (yc-kernel-build project))
                   unbuilt)
    (yc--cache-put project 'config config unbuilt)
    (yc--cache-put project 'symvers
                   (yc--parse-symvers (cdr (assoc "symvers" sections)))
                   unbuilt)
    (yc--cache-put project 'aliases
                   (yc--parse-aliases (cdr (assoc "aliases" sections)))
                   unbuilt)
    ;; Hash tables derived from the lists above are rebuilt on demand.
    (dolist (kind '(config-table symvers-table))
      (remhash (cons (yc-project-root project) kind) yc--memory))))

(defun yc--index (project kind)
  "Return index KIND for PROJECT, building all indexes if it is missing."
  (let ((data (yc--cache-get project kind 'yc--none)))
    (if (not (eq data 'yc--none))
        data
      (yc--discovery project)
      (message "yocto-companion: indexing %s..." project)
      (yc--index-ingest project
                        (cdr (yc--call project (yc--index-script project))))
      (message "yocto-companion: indexing %s...done" project)
      (yc--cache-get project kind))))

(defun yc-modules (project) (yc--index project 'modules))

(defun yc--table (project kind source key-fn)
  "Return a hash table over index SOURCE, cached in memory as KIND."
  (let ((key (cons (yc-project-root project) kind)))
    (or (gethash key yc--memory)
        (let ((table (make-hash-table :test #'equal)))
          (dolist (item (yc--index project source))
            (puthash (funcall key-fn item) item table))
          (puthash key table yc--memory)))))

(defun yc-module (project name)
  "Return the index entry for module NAME in PROJECT.
The pseudo-module \"vmlinux\" stands for the kernel image itself."
  (if (equal name "vmlinux")
      (list :name "vmlinux" :recipe (yc-var project "PN") :origin 'vmlinux
            :path (concat (yc-kernel-build project) "/vmlinux"))
    (or (cl-find (yc--module-name name) (yc-modules project)
                 :key (lambda (e) (plist-get e :name)) :test #'equal)
        (user-error "No unstripped %s.ko in the index for %s (try `yc-refresh')"
                    name project))))

(defvar yc-module-history nil)

(defun yc--module-annotation (project)
  (lambda (name)
    (if (equal name "vmlinux")
        "  kernel image"
      (let ((e (ignore-errors (yc-module project name))))
        (when e
          (format "  %-24s %s" (plist-get e :recipe) (plist-get e :origin)))))))

(defun yc-read-module (project &optional prompt with-vmlinux default)
  "Read a module name of PROJECT with completion.
PROMPT defaults to \"Module: \".  WITH-VMLINUX adds the kernel image as
a candidate.  DEFAULT is offered if it names a module."
  (let* ((names (mapcar (lambda (e) (plist-get e :name)) (yc-modules project)))
         (names (if with-vmlinux (cons "vmlinux" names) names))
         (default (and default (car (member (yc--module-name default) names))))
         (annotate (yc--module-annotation project)))
    (completing-read
     (format-prompt (or prompt "Module") default)
     (yc--completion-table
      names
      'category 'yc-module
      'annotation-function annotate
      'group-function
      (lambda (name transform)
        (if transform name
          (let ((e (ignore-errors (yc-module project name))))
            (format "%s" (plist-get e :origin))))))
     nil t nil 'yc-module-history default)))

(defun yc-module-modinfo (project module)
  "Return the .modinfo of MODULE (an index entry) as an alist.
Keys can repeat (alias, depends...).  Fetched once per session."
  (let ((key (list (yc-project-root project) 'modinfo (plist-get module :path))))
    (or (gethash key yc--memory)
        (let ((out (cdr (yc--call
                         project
                         (format "%s -p .modinfo %s 2>/dev/null"
                                 (yc--q (yc-tool project "readelf"))
                                 (yc--q (plist-get module :path))))))
              result)
          (dolist (line (split-string out "\n" t))
            (when (string-match "\\] +\\([a-z_]+\\)=\\(.*\\)\\'" line)
              (push (cons (match-string 1 line) (match-string 2 line)) result)))
          (puthash key (nreverse result) yc--memory)))))

;;;; Lookups in the indexes

(defun yc--config-table (project)
  (yc--table project 'config-table 'config #'car))

(defun yc-config-value (project name)
  "Value of config option NAME in PROJECT's built .config.
\"n\" means the file says \"is not set\"; nil means it does not mention
the option at all."
  (cdr (gethash name (yc--config-table project))))

(defun yc--symvers-table (project)
  (yc--table project 'symvers-table 'symvers #'car))

(defun yc-symbol-module (project symbol)
  "Module that exports SYMBOL according to Module.symvers.
Returns \"vmlinux\", a module path such as \"drivers/usb/dwc2/dwc2\", or
nil if SYMBOL is not exported."
  (nth 1 (gethash symbol (yc--symvers-table project))))

;;;; Debug info

(defun yc--prefix-maps (project &optional module)
  "Debug-info path rewrites for PROJECT as a list of (TO . FROM).
TO is what the compiler wrote, FROM the real remote directory.  MODULE,
a module index entry, adds guesses for an out-of-tree module."
  (let ((ksrc (yc-kernel-source project))
        (kbuild (yc-kernel-build project))
        maps)
    (dolist (flags (list (yc-var project "KERNEL_CC")
                         (yc-var project "DEBUG_PREFIX_MAP")))
      (let ((start 0))
        (while (and flags
                    (string-match
                     "-f\\(?:file\\|debug\\)-prefix-map=\\([^= ]+\\)=\\([^ ]+\\)"
                     flags start))
          (setq start (match-end 0))
          (cl-pushnew (cons (match-string 2 flags) (match-string 1 flags))
                      maps :test #'equal))))
    (setq maps (nreverse maps))
    (let ((dbg (or (yc-var project "TARGET_DBGSRC_DIR")
                   (format "/usr/src/debug/%s/%s"
                           (yc-var project "PN") (yc-var project "PV")))))
      (dolist (m `((,dbg . ,ksrc) (,dbg . ,kbuild)
                   ("/usr/src/kernel" . ,ksrc)))
        (cl-pushnew m maps :test #'equal)))
    (when (and module (eq (plist-get module :origin) 'out-of-tree)
               (string-match "/work/[^/]+/\\([^/]+\\)/\\([^/]+\\)/"
                             (plist-get module :path)))
      (let* ((path (plist-get module :path))
             (to (format "/usr/src/debug/%s/%s"
                         (match-string 1 path) (match-string 2 path)))
             (stop (substring path 0 (1- (match-end 0))))
             (dir (directory-file-name (file-name-directory path)))
             extra)
        (while (and (string-prefix-p stop dir) (< (length extra) 6))
          (push (cons to dir) extra)
          (setq dir (directory-file-name (file-name-directory dir))))
        (setq maps (append (nreverse extra) maps))))
    maps))

(defun yc--debug-info-p (config)
  "Non-nil if CONFIG, a parsed kernel .config, has debug info turned on."
  (and (not (equal (cdr (assoc "CONFIG_DEBUG_INFO_NONE" config)) "y"))
       (equal (cdr (assoc "CONFIG_DEBUG_INFO" config)) "y")))

(defun yc--debug-info-configured-p (project)
  "Non-nil if the indexed kernel .config of PROJECT has debug info turned on."
  (yc--debug-info-p (yc--index project 'config)))

(defun yc--no-debug-info-message (project what)
  (format "%s has no debug info%s" what
          (if (yc--debug-info-configured-p project)
              ""
            ": the kernel is configured with CONFIG_DEBUG_INFO_NONE.  Enable \
CONFIG_DEBUG_INFO_DWARF_TOOLCHAIN_DEFAULT (a .cfg fragment) and rebuild")))

;;;; Shell preamble shared by everything that inspects objects

(defun yc--object-preamble (project &optional module)
  "Shell text setting up the cross tools and helper functions.
MODULE, a module index entry, extends the debug path rewrites."
  (concat
   (yc--script-head project)
   (format "OBJDUMP=%s\nREADELF=%s\nADDR2LINE=%s\nNM=%s\nKSRC=%s\nKB=%s\nYC_MAPS=%s\n"
           (yc--q (yc-tool project "objdump"))
           (yc--q (yc-tool project "readelf"))
           (yc--q (yc-tool project "addr2line"))
           (yc--q (yc-tool project "nm"))
           (yc--q (yc-kernel-source project))
           (yc--q (yc-kernel-build project))
           (yc--q (mapconcat (lambda (m) (concat (car m) "=" (cdr m)))
                             (yc--prefix-maps project module) "\n")))
   ;; yc_syms OBJ NAME FUZZY: print "ADDR SECTION SIZE NAME" per function
   ;; symbol called NAME (or NAME.suffix when FUZZY is 1).
   "yc_syms() {
  \"$OBJDUMP\" -t \"$1\" 2>/dev/null | awk -v n=\"$2\" -v fz=\"$3\" '
    { f = 0; for (i = 2; i < NF; i++) if ($i == \"F\") { f = i; break } }
    f && ($NF == n || (fz == 1 && index($NF, n \".\") == 1)) \\
      { print $1, $(f+1), $(f+2), $NF }'
}
yc_rel() { \"$READELF\" -h \"$1\" 2>/dev/null | grep -q 'REL (Reloc'; }
yc_debug() { \"$READELF\" -S \"$1\" 2>/dev/null | grep -q '\\.debug_line'; }
"
   ;; yc_pfx PATH: set YC_PFX to objdump options that make -S find the
   ;; source for debug-info PATH, by trying each rewrite in YC_MAPS.
   "yc_pfx() {
  YC_PFX=
  while IFS='=' read -r to from; do
    case \"$1\" in
      \"$to\"/*)
        if [ -e \"$from${1#\"$to\"}\" ]; then
          n=$(printf %s \"$to\" | tr -cd / | wc -c)
          YC_PFX=\"--prefix=$from --prefix-strip=$((n))\"
          return
        fi ;;
    esac
  done <<EOF
$YC_MAPS
EOF
}
"))

;;;; Locating source files named in debug info

(defun yc--source-candidates (project path &optional module)
  "Remote paths where debug-info PATH might really live."
  (let ((maps (yc--prefix-maps project module))
        result)
    (if (file-name-absolute-p path)
        (progn
          (dolist (m maps)
            (when (string-prefix-p (concat (car m) "/") path)
              (push (concat (cdr m) (substring path (length (car m)))) result)))
          (push path result)
          ;; objdump --prefix is added to every path, including paths
          ;; that belong to a different rewrite.  Undo that.
          (dolist (m maps)
            (when (string-prefix-p (concat (cdr m) "/") path)
              (let ((rest (substring path (length (cdr m)))))
                (dolist (other maps)
                  (push (concat (cdr other) rest) result))))))
      (push (concat (yc-kernel-source project) "/" path) result)
      (push (concat (yc-kernel-build project) "/" path) result)
      (when module
        (push (concat (file-name-directory (plist-get module :path)) path)
              result)))
    (delete-dups (nreverse result))))

(defun yc--locate-source (project path &optional module)
  "Return the visitable file name for debug-info PATH, or nil.
Costs one remote command the first time a file is asked for."
  (let* ((key (list (yc-project-root project) 'source path
                    (plist-get module :name)))
         (hit (gethash key yc--memory 'none)))
    (if (not (eq hit 'none))
        hit
      (let* ((cands (yc--source-candidates project path module))
             (out (cdr (yc--call
                        project
                        (format "for f in %s; do [ -e \"$f\" ] && \
{ echo \"@@yc-found $f\"; break; }; done"
                                (mapconcat #'yc--q cands " ")))))
             (found (yc--marker out "found")))
        (puthash key (and found (yc--remote project found)) yc--memory)))))

(defun yc-visit (project path line &optional module other-window)
  "Visit debug-info PATH at LINE for PROJECT.
MODULE is the module index entry the path came from, if any."
  (let ((file (yc--locate-source project path module)))
    (unless file
      (user-error "Cannot find %s in the build tree" path))
    (funcall (if other-window #'find-file-other-window #'find-file) file)
    (when line
      (goto-char (point-min))
      (forward-line (1- line)))
    (when (fboundp 'pulse-momentary-highlight-one-line)
      (pulse-momentary-highlight-one-line (point)))
    file))

(provide 'yc-kernel)
;;; yc-kernel.el ends here
