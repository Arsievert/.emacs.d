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
;; This file holds the core: the project registry, discovery of the
;; build's layout and toolchain, the local index cache, and the process
;; helpers used by the other files.
;;
;;   yc-nav.el      recipes, kernel config, symbols, device tree
;;   yc-recipe.el   a recipe as bitbake sees it: variable history,
;;                  task pieces, sources, overview; task signatures
;;   yc-image.el    the built image: which package ships a file, why a
;;                  package is installed, systemd units
;;   yc-bb.el       `yc-bb-mode': xref and eldoc in recipe files
;;   yc-disasm.el   disassembly and source <-> asm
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

(require 'cl-lib)
(require 'subr-x)

(defgroup yocto-companion nil
  "Work in a Yocto build tree over TRAMP."
  :group 'tools
  :prefix "yc-")

(defcustom yc-projects nil
  "Declared projects, as an alist of (NAME . PLIST).

PLIST keys:
  :root            TRAMP (or local) path of the Yocto build directory.
  :init            Shell command that sets up the bitbake environment,
                   run from :root.  Default: `yc-init-command'.
  :kernel-recipe   Recipe to query.  Default: `yc-kernel-recipe'.
  :vars            Alist of (\"NAME\" . \"VALUE\") overriding anything
                   discovery found.  Besides the bitbake variables this
                   takes OBJDUMP, NM, ADDR2LINE, READELF, DTC, PAHOLE,
                   GDB and CLANGD as absolute remote paths.
  :module-dirs     Extra remote directories to search for .ko files.

Projects added interactively with `yc-project-add' are kept separately
in `yc-cache-directory' and merged with this list."
  :type '(alist :key-type string :value-type plist))

(defcustom yc-default-project nil
  "Name of the project to use when none has been selected yet."
  :type '(choice (const nil) string))

(defcustom yc-cache-directory (locate-user-emacs-file "yocto-companion/")
  "Local directory for the project registry and per-project indexes."
  :type 'directory)

(defcustom yc-remote-shell "bash"
  "Shell used to run scripts on the remote.
The bitbake environment scripts need bash."
  :type 'string)

(defcustom yc-init-command nil
  "Shell command that sets up the bitbake environment, run from the root.
When nil it is worked out on the remote: `./init-build-env' if the build
directory has one (bitbake-setup), otherwise the `oe-init-build-env'
found next to a layer listed in conf/bblayers.conf."
  :type '(choice (const :tag "Detect" nil) string))

(defcustom yc-kernel-recipe "virtual/kernel"
  "Recipe passed to `bitbake -e' to discover the kernel locations."
  :type 'string)

(defface yc-highlight '((t :inherit highlight))
  "Face for the instructions or frame a command points at.")

(defface yc-source-link '((t :inherit link))
  "Face for file:line references that can be visited.")

;;;; Registry

(defvar yc--registry 'unread
  "Persisted state: a plist (:current NAME :projects ALIST).")

(defvar yc-project-history nil)

(defun yc--registry-file ()
  (expand-file-name "projects.eld" yc-cache-directory))

(defun yc--read-file (file &optional default)
  "Return the Lisp object stored in FILE.
Return DEFAULT if FILE is missing or incomplete, for example after an
interrupted write."
  (if (not (file-readable-p file))
      default
    (with-temp-buffer
      (insert-file-contents file)
      (condition-case nil
          (read (current-buffer))
        (error default)))))

(defun yc--write-file (file object)
  "Write OBJECT readably to FILE.
The file is replaced atomically, so a crash cannot leave it half written."
  (make-directory (file-name-directory file) t)
  (let ((coding-system-for-write 'utf-8)
        (print-length nil)
        (print-level nil)
        (temp (make-temp-file (concat file ".tmp"))))
    (condition-case err
        (progn
          (with-temp-file temp
            (prin1 object (current-buffer)))
          (rename-file temp file t))
      (error (ignore-errors (delete-file temp))
             (signal (car err) (cdr err))))))

(defun yc--registry ()
  (when (eq yc--registry 'unread)
    (setq yc--registry (yc--read-file (yc--registry-file))))
  yc--registry)

(defun yc--registry-put (key value)
  (setq yc--registry (plist-put (copy-sequence (yc--registry)) key value))
  (yc--write-file (yc--registry-file) yc--registry))

(defun yc--projects ()
  "All known projects: declared ones first, then the saved ones."
  (append yc-projects
          (cl-remove-if (lambda (p) (assoc (car p) yc-projects))
                        (plist-get (yc--registry) :projects))))

(defun yc--prop (project key)
  (plist-get (cdr (assoc project (yc--projects))) key))

(defun yc-project-root (project)
  "Root directory of PROJECT, as a TRAMP directory name."
  (let ((root (yc--prop project :root)))
    (unless root (user-error "Unknown yocto-companion project: %s" project))
    (file-name-as-directory root)))

(defun yc--buffer-project ()
  "Project the current buffer belongs to, if any.
That is the project whose build directory contains the buffer's file,
or else one whose layers do.  Layers are read from the cache, so this
never contacts the remote."
  (let ((dir (expand-file-name default-directory))
        (all (yc--projects)))
    (car (or (cl-find-if (lambda (p)
                           (let ((root (plist-get (cdr p) :root)))
                             (and root (string-prefix-p
                                        (file-name-as-directory root) dir))))
                         all)
             (cl-find-if
              (lambda (p)
                (and (plist-get (cdr p) :root)
                     (equal (file-remote-p dir)
                            (file-remote-p (plist-get (cdr p) :root)))
                     (let ((local (file-local-name dir)))
                       (cl-some (lambda (layer)
                                  (string-prefix-p
                                   (file-name-as-directory layer) local))
                                (yc--cached-layer-dirs (car p))))))
              all)))))

(defvar yc-disasm--context)
(defvar yc-dts--project)

(defun yc--own-project ()
  "Project the current buffer was drawn for, if it is one of ours.
A view, a disassembly or a decompiled device tree belongs to the project
it was made from."
  (let ((project (or (bound-and-true-p yc-view-project)
                     (plist-get (bound-and-true-p yc-disasm--context) :project)
                     (bound-and-true-p yc-dts--project))))
    (and project (assoc project (yc--projects)) project)))

(defun yc-current-project (&optional no-prompt)
  "Return the current project's name, asking if there is no obvious one.
A buffer yocto-companion drew for a project answers with that project.
With NO-PROMPT, return nil instead of asking or signalling an error."
  (let ((current (plist-get (yc--registry) :current))
        (all (yc--projects)))
    (or (yc--own-project)
        (yc--buffer-project)
        (and (assoc current all) current)
        (and (assoc yc-default-project all) yc-default-project)
        (and all (null (cdr all)) (caar all))
        (cond (no-prompt nil)
              (all (yc-project-switch (yc--read-project "Project: ")))
              (t (user-error "No projects.  Add one with `yc-project-add'"))))))

(defun yc--read-project (prompt)
  (let ((all (yc--projects)))
    (completing-read
     prompt
     (lambda (string pred action)
       (if (eq action 'metadata)
           `(metadata
             (category . yc-project)
             (annotation-function
              . ,(lambda (name)
                   (concat "  " (plist-get (cdr (assoc name all)) :root)))))
         (complete-with-action action all string pred)))
     nil t nil 'yc-project-history)))

;;;###autoload
(defun yc-project-switch (project)
  "Make PROJECT the current project."
  (interactive (list (yc--read-project "Switch to project: ")))
  (yc--registry-put :current project)
  (message "yocto-companion: current project is %s" project)
  project)

;;;###autoload
(defun yc-project-add (name root)
  "Add a project called NAME for the Yocto build directory ROOT.
ROOT is normally a TRAMP directory.  The project is saved locally and
becomes the current one."
  (interactive
   (let* ((root (read-directory-name "Yocto build directory (TRAMP): "))
          (default (file-name-nondirectory (directory-file-name root))))
     (list (read-string (format "Project name (default %s): " default)
                        nil nil default)
           root)))
  (when (assoc name yc-projects)
    (user-error "%s is already declared in `yc-projects'" name))
  (let ((saved (cl-remove name (plist-get (yc--registry) :projects)
                          :key #'car :test #'equal)))
    (yc--registry-put
     :projects (append saved
                       (list (list name :root (file-name-as-directory root))))))
  (yc-project-switch name))

(defun yc-project-remove (project)
  "Forget the saved PROJECT and delete its local cache."
  (interactive (list (yc--read-project "Remove project: ")))
  (when (assoc project yc-projects)
    (user-error "%s is declared in `yc-projects'; remove it there" project))
  (let ((dir (yc--cache-dir project)))
    (when (file-directory-p dir) (delete-directory dir t)))
  (yc--forget project)
  (yc--registry-put :projects (cl-remove project
                                         (plist-get (yc--registry) :projects)
                                         :key #'car :test #'equal)))

;;;; Remote paths and reachability

(defun yc--prefix (project)
  "TRAMP prefix of PROJECT, or the empty string for a local build."
  (or (file-remote-p (yc-project-root project)) ""))

(defun yc--remote (project path)
  "Turn remote-side PATH into a name Emacs can visit for PROJECT."
  (concat (yc--prefix project) path))

(defun yc--local (file)
  "The remote-side path of FILE."
  (file-local-name (expand-file-name file)))

(defvar yc--reachable (make-hash-table :test #'equal)
  "Root -> time the container behind it was last seen running.")

(declare-function tramp-dissect-file-name "tramp")
(declare-function tramp-file-name-method "tramp")
(declare-function tramp-file-name-host "tramp")
(declare-function tramp-file-name-hop "tramp")
(defvar tramp-podman-program)
(defvar tramp-docker-program)
(defvar tramp-use-connection-share)

(defun yc--container (project)
  "Return (PROGRAM . NAME) if PROJECT is a container reached directly."
  (let ((root (yc-project-root project)))
    (when (file-remote-p root)
      (require 'tramp)
      (require 'tramp-container nil t)
      (let* ((vec (tramp-dissect-file-name root))
             (method (tramp-file-name-method vec)))
        (when (and (member method '("podman" "docker"))
                   (not (tramp-file-name-hop vec)))
          (cons (if (equal method "podman")
                    (bound-and-true-p tramp-podman-program)
                  (bound-and-true-p tramp-docker-program))
                (tramp-file-name-host vec)))))))

(defun yc--container-running-p (container)
  (let ((default-directory temporary-file-directory))
    (with-temp-buffer
      (and (eql 0 (ignore-errors
                    (process-file (car container) nil t nil "inspect"
                                  "--format" "{{.State.Running}}"
                                  (cdr container))))
           (string-match-p "true" (buffer-string))))))

(defun yc--ensure-reachable (project)
  "Fail fast, without entering TRAMP, if PROJECT's container is down."
  (let ((root (yc-project-root project))
        (container (yc--container project)))
    (when (and container
               (car container)
               (> (- (float-time) (gethash root yc--reachable 0)) 30))
      (unless (executable-find (car container))
        (user-error "Cannot find `%s' locally" (car container)))
      (unless (yc--container-running-p container)
        (user-error "Cannot reach %s: container %s is not running"
                    (file-remote-p root) (cdr container)))
      (puthash root (float-time) yc--reachable))))

(defun yc--ssh-sharing-warning (project)
  "Return a warning string if PROJECT uses ssh without connection sharing."
  (let ((root (yc-project-root project)))
    (when (and (file-remote-p root)
               (string-match "\\(?:ssh\\|scp\\)x?:\\(?:[^@:|]*@\\)?\\([^:|#]+\\)"
                             (file-remote-p root))
               (require 'tramp nil t)
               (memq (bound-and-true-p tramp-use-connection-share)
                     '(nil suppress)))
      (let ((host (match-string 1 (file-remote-p root)))
            (default-directory temporary-file-directory))
        (unless (with-temp-buffer
                  (ignore-errors (process-file "ssh" nil t nil "-G" host))
                  (goto-char (point-min))
                  (re-search-forward "^controlmaster \\(auto\\|yes\\)" nil t))
          (format "ssh to %s has no connection sharing; every command pays \
for a new login.  Set ControlMaster/ControlPath/ControlPersist for it in \
~/.ssh/config, or leave `tramp-use-connection-share' at t." host))))))

;;;; Running things on the remote

(defun yc--q (string) (shell-quote-argument string))

(defun yc--q-lines (strings)
  "Quote STRINGS for the shell, one per line of a continued command.
TRAMP sends commands through a terminal, which stalls on lines longer
than a few thousand characters.  A list of paths can be that long."
  (mapconcat #'yc--q strings " \\\n"))

(defun yc--call (project script)
  "Run shell SCRIPT in PROJECT's root.  Return (EXIT-CODE . OUTPUT)."
  (yc--ensure-reachable project)
  (with-temp-buffer
    (let* ((default-directory (yc-project-root project))
           (process-connection-type nil)
           (rc (process-file yc-remote-shell nil t nil "-c" script)))
      (cons rc (buffer-string)))))

(defun yc--async (project script callback)
  "Run shell SCRIPT in PROJECT's root without blocking.
CALLBACK is called with the exit code and the output."
  (yc--ensure-reachable project)
  (let* ((default-directory (yc-project-root project))
         (process-connection-type nil)
         (buffer (generate-new-buffer " *yc-process*"))
         (proc (start-file-process "yc" buffer yc-remote-shell "-c" script)))
    (set-process-query-on-exit-flag proc nil)
    (set-process-sentinel
     proc
     (lambda (p _event)
       (unless (process-live-p p)
         (let ((out (if (buffer-live-p buffer)
                        (with-current-buffer buffer (buffer-string))
                      ""))
               (rc (process-exit-status p)))
           (when (buffer-live-p buffer) (kill-buffer buffer))
           ;; An error in CALLBACK is shown as a message.
           (condition-case-unless-debug err
               (funcall callback rc out)
             (error (message "%s" (error-message-string err))))))))
    proc))

(defun yc--sections (output)
  "Split OUTPUT on `@@yc-section NAME' lines into an alist."
  (let (result (start 0) name)
    (while (string-match "^@@yc-section \\([a-z-]+\\)\n" output start)
      (when name
        (push (cons name (substring output start (match-beginning 0))) result))
      (setq name (match-string 1 output)
            start (match-end 0)))
    (when name (push (cons name (substring output start)) result))
    (nreverse result)))

(defun yc--log (format-string &rest args)
  "Append a timestamped line to the buffer *yc-log*.
FORMAT-STRING and ARGS are as for `format'."
  (with-current-buffer (get-buffer-create "*yc-log*")
    (save-excursion
      (goto-char (point-max))
      (insert (format-time-string "%T ")
              (apply #'format format-string args) "\n"))))

(defun yc--log-layers (label layers)
  "Log LAYERS, a list of (NAME PATH PRIORITY REALPATH), under LABEL."
  (yc--log "%s: %d layer(s)" label (length layers))
  (dolist (layer layers)
    (yc--log "    %-28s %4s  %s%s" (nth 0 layer) (nth 2 layer) (nth 1 layer)
             (if (nth 3 layer) (format "  -> %s" (nth 3 layer)) ""))))

(defun yc--marker (output tag)
  "Return the text after the first `@@yc-TAG ' line in OUTPUT, or nil."
  (when (string-match (format "^@@yc-%s\\(?: \\(.*\\)\\)?$" (regexp-quote tag))
                      output)
    (or (match-string 1 output) "")))

;;;; Local cache

(defvar yc--memory (make-hash-table :test #'equal)
  "In-memory indexes, keyed by (ROOT . KIND).")

(defun yc--cache-dir (project)
  (let ((root (yc-project-root project)))
    (expand-file-name
     (format "%s-%s/"
             (replace-regexp-in-string "[^A-Za-z0-9_.-]" "_" project)
             (substring (secure-hash 'sha1 root) 0 10))
     yc-cache-directory)))

(defun yc--cache-file (project kind)
  (expand-file-name (format "%s.eld" kind) (yc--cache-dir project)))

(defun yc--cache-get (project kind &optional default)
  "Return index KIND for PROJECT from memory or disk.
Return DEFAULT if it was never stored or its file is damaged.  An index
can be empty (a kernel without modules), so callers that build a missing
index pass a DEFAULT other than nil."
  (let* ((key (cons (yc-project-root project) kind))
         (hit (gethash key yc--memory 'yc--none)))
    (if (not (eq hit 'yc--none))
        hit
      (let ((data (yc--read-file (yc--cache-file project kind) 'yc--none)))
        (if (eq data 'yc--none)
            default
          (puthash key data yc--memory))))))

(defun yc--cache-p (project kind)
  "Non-nil if index KIND for PROJECT has been stored, even if empty."
  (not (eq (yc--cache-get project kind 'yc--none) 'yc--none)))

(defun yc--cache-put (project kind data &optional transient)
  "Store DATA as index KIND for PROJECT and return it.
With TRANSIENT, keep it for this session only and drop any saved copy,
so that the next session builds it again."
  (puthash (cons (yc-project-root project) kind) data yc--memory)
  (let ((file (yc--cache-file project kind)))
    (if (not transient)
        (yc--write-file file data)
      (when (file-exists-p file) (delete-file file))))
  data)

(defun yc--forget (project)
  "Drop everything held in memory for PROJECT."
  (let ((root (yc-project-root project)))
    (maphash (lambda (key _)
               (when (equal (car-safe key) root) (remhash key yc--memory)))
             yc--memory)))

(defun yc--cache-drop (project kind)
  "Forget index KIND of PROJECT, in memory and on disk."
  (remhash (cons (yc-project-root project) kind) yc--memory)
  (let ((file (yc--cache-file project kind)))
    (when (file-exists-p file) (delete-file file))))

;;;; Discovery

(defconst yc--variables
  '("STAGING_KERNEL_DIR" "STAGING_KERNEL_BUILDDIR" "B" "S" "TARGET_PREFIX"
    "TMPDIR" "WORKDIR" "TOPDIR" "MACHINE" "DEPLOY_DIR_IMAGE"
    "KERNEL_DEVICETREE" "STAGING_BINDIR_TOOLCHAIN" "ARCH" "KERNEL_VERSION"
    "PN" "PV" "FILE" "BBLAYERS" "KERNEL_CC" "DEBUG_PREFIX_MAP"
    "TARGET_DBGSRC_DIR" "KERNEL_SRC_PATH" "MULTIMACH_TARGET_SYS"
    "PKGDATA_DIR")
  "Variables read from `bitbake -e'.")

(defconst yc--cross-tools '("objdump" "nm" "addr2line" "readelf"))

(defconst yc--host-tools '("clangd" "pahole" "gdb" "gdb-multiarch" "python3"))

(defun yc--env-function (project)
  "Shell text defining yc_env, which sets up the bitbake environment.
The setup command runs with the root as its first positional parameter,
which is the build directory `oe-init-build-env' takes when it is
sourced without arguments.  Afterwards the environment is pinned to the
root: BUILDDIR and its entry in BBPATH name the root, and so does the
working directory."
  (let ((init (or (yc--prop project :init) yc-init-command)))
    (concat
     "yc_env() {
  yc_init \"$YC_ROOT\" || return
  if [ -n \"$BUILDDIR\" ] && [ ! \"$BUILDDIR\" -ef \"$YC_ROOT\" ]; then
    if [ -n \"$BBPATH\" ]; then
      BBPATH=$(printf '%s' \":$BBPATH:\" \\
               | sed \"s|:$BUILDDIR:|:$YC_ROOT:|g;s|^:||;s|:\\$||\")
    fi
    BUILDDIR=$YC_ROOT
  fi
  cd \"$YC_ROOT\"
}
yc_init() {\n"
     (if init
         (format "  eval %s\n" (yc--q init))
       "  if [ -f ./init-build-env ]; then . ./init-build-env; return; fi
  for l in $(sed \"s|\\${TOPDIR}|$YC_ROOT|g\" conf/bblayers.conf 2>/dev/null \\
             | grep -o '/[^\" \\\\]*'); do
    d=$l
    while [ -n \"$d\" ] && [ \"$d\" != / ]; do
      if [ -f \"$d/oe-init-build-env\" ]; then
        . \"$d/oe-init-build-env\" \"$YC_ROOT\"; return
      fi
      d=$(dirname \"$d\")
    done
  done
  return 1\n")
     "}\n")))

(defun yc--script-head (project)
  (let ((root (directory-file-name (yc--local (yc-project-root project)))))
    (format "YC_ROOT=%s\ncd \"$YC_ROOT\" || exit 96\n" (yc--q root))))

(defun yc--discovery-script (project)
  (concat
   (yc--script-head project)
   (yc--env-function project)
   (format "RECIPE=%s\nVARS=%s\n"
           (yc--q (or (yc--prop project :kernel-recipe) yc-kernel-recipe))
           (yc--q (string-join yc--variables "|")))
   "out=$( (yc_env >/dev/null 2>&1 && cd \"$YC_ROOT\" && \
bitbake -e \"$RECIPE\" 2>/dev/null) | grep -E \"^(export )?($VARS)=\" )
get() { printf '%s\\n' \"$out\" | sed -n \"s/^\\(export \\)\\{0,1\\}$1=\\\"\\(.*\\)\\\"\\$/\\2/p\" | head -1; }
if [ -n \"$(get STAGING_KERNEL_DIR)\" ]; then
  echo '@@yc-source bitbake'
else
  echo '@@yc-source fallback'
  T=$(ls -d \"$YC_ROOT\"/tmp \"$YC_ROOT\"/tmp-* 2>/dev/null | head -1)
  S=$(ls -d \"$T\"/work-shared/*/kernel-source 2>/dev/null | head -1)
  A=$(dirname \"$S\")/kernel-build-artifacts
  V=$(ls -d \"$T\"/work/*/*/*/*/vmlinux 2>/dev/null | head -1)
  B=$(dirname \"$V\"); W=$(dirname \"$B\")
  O=$(ls \"$W\"/recipe-sysroot-native/usr/bin/*/*-objdump \
\"$T\"/sysroots-components/*/binutils-cross-*/usr/bin/*/*-objdump 2>/dev/null | head -1)
  P=$(basename \"$O\"); P=${P%objdump}
  out=\"STAGING_KERNEL_DIR=\\\"$S\\\"
S=\\\"$S\\\"
STAGING_KERNEL_BUILDDIR=\\\"$A\\\"
B=\\\"$B\\\"
WORKDIR=\\\"$W\\\"
TMPDIR=\\\"$T\\\"
TOPDIR=\\\"$YC_ROOT\\\"
MACHINE=\\\"$(basename \"$(dirname \"$S\")\")\\\"
PV=\\\"$(basename \"$W\")\\\"
PN=\\\"$(basename \"$(dirname \"$W\")\")\\\"
MULTIMACH_TARGET_SYS=\\\"$(basename \"$(dirname \"$(dirname \"$W\")\")\")\\\"
TARGET_PREFIX=\\\"$P\\\"
STAGING_BINDIR_TOOLCHAIN=\\\"$(dirname \"$O\")\\\"
DEPLOY_DIR_IMAGE=\\\"$(ls -d \"$T\"/deploy/images/* 2>/dev/null | head -1)\\\"
KERNEL_VERSION=\\\"$(cat \"$A\"/kernel-abiversion 2>/dev/null)\\\"
ARCH=\\\"$(sed -n 's,^# Linux/\\([a-z0-9_]*\\) .*,\\1,p' \"$B\"/.config 2>/dev/null | head -1)\\\"\"
fi
printf '%s\\n' \"$out\"
tc=$(get STAGING_BINDIR_TOOLCHAIN); pre=$(get TARGET_PREFIX); tmp=$(get TMPDIR)
for t in " (string-join yc--cross-tools " ") "; do
  for c in \"$tc/$pre$t\" \"$tmp\"/sysroots-components/*/binutils-cross-*/usr/bin/*/\"$pre$t\"; do
    if [ -x \"$c\" ]; then echo \"@@yc-tool $t $c\"; break; fi
  done
done
b=$(get B)
[ -x \"$b/scripts/dtc/dtc\" ] && echo \"@@yc-tool dtc $b/scripts/dtc/dtc\"
for t in " (string-join yc--host-tools " ") "; do
  p=$(command -v $t 2>/dev/null) && echo \"@@yc-tool $t $p\"
done
echo \"@@yc-stamp $(stat -c %Y conf/local.conf 2>/dev/null)\"
"))

(defun yc--parse-variables (output)
  "Parse `bitbake -e' style NAME=\"VALUE\" lines in OUTPUT into an alist."
  (let (vars (start 0))
    (while (string-match
            "^\\(?:export \\)?\\([A-Za-z0-9_]+\\)=\"\\(.*\\)\"$" output start)
      (setq start (match-end 0))
      (let ((name (match-string 1 output))
            (value (string-trim (match-string 2 output))))
        (unless (or (assoc name vars) (string-empty-p value))
          (push (cons name value) vars))))
    (nreverse vars)))

(defun yc--parse-discovery (output)
  "Turn discovery script OUTPUT into the plist stored as the vars index."
  (let (tools (start 0))
    (while (string-match "^@@yc-tool \\([^ \n]+\\) \\(.+\\)$" output start)
      (setq start (match-end 0))
      (unless (assoc (match-string 1 output) tools)
        (push (cons (match-string 1 output) (match-string 2 output)) tools)))
    (list :vars (yc--parse-variables output)
          :tools (nreverse tools)
          :source (yc--marker output "source")
          :stamp (yc--marker output "stamp")
          :time (format-time-string "%F %R"))))

(defun yc--discovery-ingest (project output)
  (let ((data (yc--parse-discovery output)))
    (unless (assoc "STAGING_KERNEL_DIR" (plist-get data :vars))
      (error "yocto-companion: could not find a kernel under %s.  Has the \
kernel been built?  Output:\n%s"
             (yc-project-root project)
             (substring output 0 (min 400 (length output)))))
    (puthash (cons (yc-project-root project) 'stamp-checked) t yc--memory)
    (yc--cache-put project 'vars data)))

(defun yc--discover (project)
  "Run discovery for PROJECT now and return the vars index."
  (message "yocto-companion: discovering %s (bitbake -e, cached afterwards)..."
           project)
  (prog1 (yc--discovery-ingest
          project (cdr (yc--call project (yc--discovery-script project))))
    (message "yocto-companion: discovering %s...done" project)))

(defun yc--conf-stamp (project name)
  "Modification time of conf/NAME in PROJECT, in seconds, as a string.
Return nil if the file cannot be read."
  (let ((mtime (ignore-errors
                 (yc--ensure-reachable project)
                 (file-attribute-modification-time
                  (file-attributes
                   (expand-file-name (concat "conf/" name)
                                     (yc-project-root project)))))))
    (and mtime (format-time-string "%s" mtime))))

(defun yc--stale-p (project data)
  "Check, once per session, whether conf/local.conf changed since DATA."
  (let ((key (cons (yc-project-root project) 'stamp-checked)))
    (unless (gethash key yc--memory)
      (puthash key t yc--memory)
      (let ((stamp (yc--conf-stamp project "local.conf")))
        (and stamp (not (equal stamp (plist-get data :stamp))))))))

(defun yc--discovery (project)
  "Return the vars index for PROJECT, discovering if needed."
  (let ((data (yc--cache-get project 'vars)))
    (cond ((null data) (yc--discover project))
          ((yc--stale-p project data)
           (message "yocto-companion: conf/local.conf changed, rediscovering")
           (yc--discover project))
          (t data))))

(defun yc-var (project name)
  "Value of variable NAME for PROJECT.
An override from :vars wins over what discovery found."
  (or (cdr (assoc name (yc--prop project :vars)))
      (cdr (assoc name (plist-get (yc--discovery project) :vars)))))

(defun yc--need-var (project name)
  (or (yc-var project name)
      (user-error "%s is unknown for project %s (set it in :vars)"
                  name project)))

(defun yc-tool (project tool &optional noerror)
  "Absolute remote path of TOOL (\"objdump\", \"dtc\", \"clangd\"...)."
  (or (cdr (assoc (upcase tool) (yc--prop project :vars)))
      (cdr (assoc tool (plist-get (yc--discovery project) :tools)))
      (unless noerror
        (user-error
         (if (member tool yc--cross-tools)
             "No cross %s found for %s.  Set %s in the project's :vars"
           "%s is not installed on the remote side of %s (or set %s in :vars)")
         tool project (upcase tool)))))

(defun yc-kernel-source (project) (yc--need-var project "STAGING_KERNEL_DIR"))
(defun yc-kernel-build (project) (yc--need-var project "B"))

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
     (lambda (string pred action)
       (if (eq action 'metadata)
           `(metadata
             (category . yc-module)
             (annotation-function . ,annotate)
             (group-function
              . ,(lambda (name transform)
                   (if transform name
                     (let ((e (ignore-errors (yc-module project name))))
                       (format "%s" (plist-get e :origin)))))))
         (complete-with-action action names string pred)))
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

(defun yc-visit-remote (project path &optional line)
  "Visit real remote PATH for PROJECT, optionally at LINE."
  (find-file (yc--remote project path))
  (when line
    (goto-char (point-min))
    (forward-line (1- line))))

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
  (dolist (buffer (buffer-list))
    (when (or (and (string-prefix-p " *yc-env " (buffer-name buffer))
                   (equal (buffer-local-value 'yc-view-project buffer) project))
              ;; Device trees are decompiled again on next use.
              (and (string-prefix-p "*yc-dts: " (buffer-name buffer))
                   (boundp 'yc-dts--project)
                   (equal (buffer-local-value 'yc-dts--project buffer)
                          project)))
      (kill-buffer buffer)))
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

(defun yc--layers-script-head (project)
  "Shell text that enters PROJECT's bitbake environment and lists its layers.
The list is what `bitbake-layers show-layers' prints, followed by the
real path of each layer and by a layers-log section: the exit status
and standard error of show-layers and the environment it ran in."
  (concat
   (yc--script-head project)
   (yc--env-function project)
   "yc_env >/dev/null 2>&1 || { echo '@@yc-error no bitbake environment'; exit 0; }
cd \"$YC_ROOT\"
echo '@@yc-section layers'
yc_err=$(mktemp 2>/dev/null || echo \"/tmp/yc-layers-err.$$\")
layers=$(bitbake-layers show-layers 2>\"$yc_err\")
yc_rc=$?
printf '%s\\n' \"$layers\"
echo '@@yc-section realpaths'
printf '%s\\n' \"$layers\" | awk '$2 ~ /^\\// { print $2 }' | while read -r p; do
  echo \"$p $(readlink -f \"$p\" 2>/dev/null)\"
done
echo '@@yc-section layers-log'
echo \"show-layers exit status: $yc_rc\"
echo \"bitbake-layers: $(command -v bitbake-layers)\"
echo \"pwd: $(pwd)\"
echo \"BUILDDIR: $BUILDDIR\"
echo \"BBPATH: $BBPATH\"
echo \"show-layers stderr:\"
cat \"$yc_err\" 2>/dev/null
rm -f \"$yc_err\"
"))

(defun yc--layers-script (project)
  (concat (yc--layers-script-head project) "echo '@@yc-section end'\n"))

(defun yc--recipes-script (project)
  (concat
   (yc--layers-script-head project)
   "echo '@@yc-section recipes'
out=$(bitbake-layers show-recipes -f 2>/dev/null) \\
  || { echo '@@yc-error bitbake-layers failed'; exit 0; }
printf '%s\\n' \"$out\" | grep '\\.bb'
echo '@@yc-section appends'
bitbake-layers show-appends 2>/dev/null
echo '@@yc-section overlayed'
bitbake-layers show-overlayed 2>/dev/null
echo '@@yc-section end'
"))

(defun yc--clean-path (path)
  "Absolute remote PATH without \"..\" components or a trailing slash.
This is the form the path has in the name of a visited file."
  (directory-file-name (expand-file-name path "/")))

(defun yc--parse-layers (text &optional realpaths)
  "Parse `bitbake-layers show-layers' TEXT.
Return a list of (NAME PATH PRIORITY REALPATH).  REALPATHS is text with
a \"PATH REALPATH\" line per layer; REALPATH is nil for a layer whose
path is not a symlink.  PATH has its \"..\" components removed."
  (let (result real)
    (dolist (line (split-string (or realpaths "") "\n" t))
      (when (string-match "\\`\\(/[^ ]*\\) \\(/[^ ]*\\)\\'" line)
        (push (cons (directory-file-name (match-string 1 line))
                    (directory-file-name (match-string 2 line)))
              real)))
    (dolist (line (split-string text "\n" t))
      (if (not (string-match
                "\\`\\([^ /=]+\\) +\\(/[^ ]*\\) +\\([0-9]+\\) *\\'" line))
          (yc--log "show-layers line is not a layer: %S" line)
        (let* ((name (match-string 1 line))
               (priority (string-to-number (match-string 3 line)))
               (listed (directory-file-name (match-string 2 line)))
               (true (cdr (assoc listed real)))
               (path (yc--clean-path listed)))
          (push (list name path priority
                      (and true (not (equal true path)) true))
                result))))
    (nreverse result)))

(defun yc--parse-overlayed (text)
  "Parse `bitbake-layers show-overlayed' TEXT.
Return a list of (PN (LAYER VERSION)...): the first layer is the one
whose recipe is used, the others are shadowed by it."
  (let (result current (seen nil))
    (dolist (line (split-string text "\n" t))
      (cond ((string-match-p "\\`=== Overlayed recipes" line) (setq seen t))
            ((not seen))
            ((string-match "\\`\\([^ :]+\\):\\'" line)
             (setq current (list (match-string 1 line)))
             (push current result))
            ((and current
                  (string-match "\\`  \\([^ ]+\\) +\\([^ ]+\\)" line))
             (nconc current (list (list (match-string 1 line)
                                        (match-string 2 line)))))))
    (nreverse result)))

(defun yc--parse-recipes (recipes appends)
  "Build the recipe index from bitbake-layers output.
RECIPES is `show-recipes -f' output, APPENDS `show-appends' output.
Return an alist of (PN . ((FILE . APPEND-FILES)...)), with the preferred
version of each recipe first."
  (let ((by-file (make-hash-table :test #'equal))
        current result)
    (dolist (line (split-string appends "\n" t))
      (cond ((string-match "\\`\\([^ /]+\\.bb\\):\\'" line)
             (setq current (match-string 1 line)))
            ((and current (string-match "\\`  \\(/.*\\.bbappend\\)" line))
             (push (match-string 1 line) (gethash current by-file)))))
    (dolist (line (split-string recipes "\n" t))
      (when (string-match "\\` *\\(/[^ ]*/\\([^/ ]+\\.bb\\)\\)" line)
        (let* ((file (match-string 1 line))
               (base (match-string 2 line))
               (pn (car (split-string (file-name-sans-extension base) "_")))
               (cell (or (assoc pn result)
                         (car (push (list pn) result)))))
          (setcdr cell (append (cdr cell)
                               (list (cons file (reverse
                                                 (gethash base by-file)))))))))
    (nreverse result)))

(defun yc--sections-layers (sections)
  "The layers in SECTIONS, the parsed output of a layers or recipes script."
  (yc--log "sections in the output: %s"
           (mapconcat #'car sections " "))
  (dolist (line (split-string (or (cdr (assoc "layers-log" sections)) "")
                              "\n" t))
    (yc--log "  remote| %s" line))
  (let ((layers (yc--parse-layers (or (cdr (assoc "layers" sections)) "")
                                  (cdr (assoc "realpaths" sections)))))
    (yc--log-layers "parsed from show-layers" layers)
    layers))

(defun yc--recipes-ingest (project output)
  (yc--log "ingesting the recipes script output of %s (%d characters)"
           project (length output))
  (let ((err (yc--marker output "error")))
    (when err (yc--log "the script reported an error: %s" err)))
  (let* ((sections (yc--sections output))
         (layers (yc--sections-layers sections))
         (recipes (and (assoc "end" sections)
                       (yc--parse-recipes (cdr (assoc "recipes" sections))
                                          (cdr (assoc "appends" sections))))))
    ;; An empty list means bitbake-layers failed.  Do not save it, or
    ;; no recipe would be found until a refresh.
    (if (not layers)
        (yc--log "no layers parsed; the saved layers are kept")
      (puthash (cons (yc-project-root project) 'layers-checked) t yc--memory)
      (yc--cache-put project 'layers layers)
      (yc--log "saved %d layer(s)" (length layers)))
    (yc--log "recipes: %s"
             (cond (recipes (format "%d parsed" (length recipes)))
                   ((assoc "end" sections) "none parsed")
                   (t "the script stopped before its end section")))
    (if recipes
        (progn
          (yc--cache-put project 'overlayed
                         (yc--parse-overlayed
                          (or (cdr (assoc "overlayed" sections)) "")))
          (yc--cache-put project 'recipes recipes))
      (message "yocto-companion: could not run bitbake-layers for %s" project)
      nil)))

(defun yc--layers-changed-p (project)
  "Check, once per session, whether the saved layers are still the layers.
`bitbake-layers show-layers' is asked, and its answer is saved when it
differs from the saved one."
  (let ((key (cons (yc-project-root project) 'layers-checked)))
    (if (gethash key yc--memory)
        (progn (yc--log "layers of %s were checked earlier in this session"
                        project)
               nil)
      (puthash key t yc--memory)
      (message "yocto-companion: checking the layers of %s (bitbake-layers \
show-layers)..." project)
      (yc--log "checking the layers of %s with show-layers" project)
      (let* ((saved (yc--cache-get project 'layers))
             (layers (condition-case err
                         (let ((result (yc--call
                                        project (yc--layers-script project))))
                           (yc--log "layers script exit status: %s"
                                    (car result))
                           (let ((marker (yc--marker (cdr result) "error")))
                             (when marker
                               (yc--log "the script reported an error: %s"
                                        marker)))
                           (yc--sections-layers (yc--sections (cdr result))))
                       (error
                        (yc--log "the layers check failed: %s"
                                 (error-message-string err))
                        nil))))
        (message nil)
        (yc--log-layers "saved layers" saved)
        (yc--log "show-layers %s"
                 (cond ((not layers) "gave no layers; the saved ones are kept")
                       ((equal layers saved) "matches the saved layers")
                       (t "differs from the saved layers; rebuilding")))
        (and layers
             (not (equal layers saved))
             (yc--cache-put project 'layers layers))))))

(defun yc-recipes (project)
  "Return the recipe index for PROJECT, running bitbake-layers if needed.
It is needed the first time, and when `bitbake-layers show-layers'
lists other layers than the saved ones.  If bitbake-layers fails the
saved index stays in use."
  (let ((data (yc--cache-get project 'recipes 'yc--none)))
    (when (eq data 'yc--none)
      (yc--log "no saved recipe index for %s" project))
    (if (not (or (eq data 'yc--none) (yc--layers-changed-p project)))
        data
      (yc--log "running the recipes script for %s" project)
      (message "yocto-companion: listing recipes (bitbake-layers, cached \
afterwards)...")
      (when (yc--recipes-ingest
             project (cdr (yc--call project (yc--recipes-script project))))
        (message nil))
      (yc--cache-get project 'recipes))))

(defun yc-layers (project)
  "Layers of PROJECT as a list of (NAME PATH PRIORITY), in BBLAYERS order.
They are the layers `bitbake-layers show-layers' lists, asked the first
time and once in each later session."
  (unless (yc--cache-p project 'layers)
    ;; The saved index is from before layers were recorded.  Rebuild it.
    (yc--cache-drop project 'recipes))
  (yc-recipes project)
  (yc--cache-get project 'layers))

(defun yc--cached-layer-dirs (project)
  "Layer directories of PROJECT known without asking the remote."
  (ignore-errors
    (or (cl-loop for layer in (yc--cache-get project 'layers)
                 collect (nth 1 layer)
                 when (nth 3 layer) collect (nth 3 layer))
        (mapcar #'yc--clean-path
                (split-string
                 (or (cdr (assoc "BBLAYERS"
                                 (plist-get (yc--cache-get project 'vars)
                                            :vars)))
                     "")
                 " " t)))))

(defun yc--layer-prefix (layer path)
  "The directory of LAYER that remote PATH is under, or nil.
A symlinked layer also matches by its real path, which is the path a
file gets when Emacs follows the link."
  (cl-find-if (lambda (dir)
                (and dir (string-prefix-p (file-name-as-directory dir) path)))
              (list (nth 1 layer) (nth 3 layer))))

(defun yc-layer-of (project path)
  "The layer of PROJECT that remote PATH is in.
Return (NAME PATH PRIORITY REALPATH) from the cache, or nil if PATH is
in no known layer."
  (let ((path (yc--clean-path path))
        best (best-length -1))
    (dolist (layer (ignore-errors (yc--cache-get project 'layers)))
      (let ((prefix (yc--layer-prefix layer path)))
        (when (and prefix (> (length prefix) best-length))
          (setq best layer best-length (length prefix)))))
    best))

(defun yc-short-path (project path)
  "Remote PATH shortened for display: relative to its layer or the build."
  (let* ((path (yc--clean-path path))
         (layer (yc-layer-of project path))
         (root (yc--local (yc-project-root project))))
    (cond (layer (substring path
                            (1+ (length (yc--layer-prefix layer path)))))
          ((string-prefix-p root path) (substring path (length root)))
          (t path))))

;;;; Views: read-only buffers of links

(defvar-local yc-view-project nil
  "Project the view in this buffer is about.")

(defvar-local yc-view-recipe nil
  "Recipe the view in this buffer is about, if any.")

(defvar-local yc-view-redraw nil
  "Function of one argument that draws this view again.
The argument is non-nil when the data should be fetched again too.")

(defvar-keymap yc-view-mode-map
  :doc "Keymap for `yc-view-mode'."
  :parent (make-composed-keymap button-buffer-map special-mode-map)
  "g" #'yc-view-refresh
  "n" #'forward-button
  "p" #'backward-button)

(define-derived-mode yc-view-mode special-mode "yc-View"
  "Major mode for the buffers yocto-companion draws.
Underlined text is a link: RET or a click follows it, TAB moves to the
next one.  \\<yc-view-mode-map>\\[yc-view-refresh] fetches the data \
again and redraws."
  (setq truncate-lines t))

(defun yc-view-refresh ()
  "Fetch what this view shows again and redraw it."
  (interactive)
  (if yc-view-redraw
      (funcall yc-view-redraw t)
    (user-error "This buffer cannot be refreshed")))

(with-eval-after-load 'evil
  (when (fboundp 'evil-set-initial-state)
    (evil-set-initial-state 'yc-view-mode 'motion))
  ;; Under evil, g keeps its meaning (gg) and refresh is gr, as in the
  ;; disassembly buffers.
  (when (fboundp 'evil-define-key*)
    (evil-define-key* '(motion normal) yc-view-mode-map
      (kbd "TAB") #'forward-button
      (kbd "<backtab>") #'backward-button
      "gr" #'yc-view-refresh
      "q" #'quit-window)))

(defmacro yc-with-view (name project &rest body)
  "Draw BODY into the view buffer NAME for PROJECT and show it.
BODY runs with the buffer current, empty and writable, in
`yc-view-mode' or a mode derived from it if the buffer already is."
  (declare (indent 2))
  (let ((buffer (make-symbol "buffer")) (proj (make-symbol "project")))
    `(let ((,buffer (get-buffer-create ,name)) (,proj ,project))
       (with-current-buffer ,buffer
         (unless (derived-mode-p 'yc-view-mode) (yc-view-mode))
         (setq yc-view-project ,proj)
         (let ((inhibit-read-only t))
           (erase-buffer)
           ,@body)
         (goto-char (point-min)))
       (pop-to-buffer-same-window ,buffer)
       ,buffer)))

(defun yc-insert-heading (text)
  "Insert TEXT as a section heading."
  (insert (propertize text 'face 'bold) "\n"))

(defun yc-insert-button (label action &optional help)
  "Insert LABEL as a button that calls ACTION with no arguments."
  (insert-text-button label 'follow-link t 'help-echo help
                      'action (lambda (_) (funcall action))))

(defun yc-insert-file-link (project path &optional line label)
  "Insert a link to remote PATH of PROJECT, optionally at LINE.
LABEL defaults to PATH shortened by `yc-short-path', with the line."
  (insert-text-button
   (or label (concat (yc-short-path project path)
                     (if line (format ":%d" line) "")))
   'follow-link t
   'face 'yc-source-link
   'help-echo path
   'yc-file path
   'action (lambda (_) (yc-visit-remote project path line))))

(defun yc-layer-tag (project path)
  "The name of the layer PATH is in, formatted for display, or \"\"."
  (let ((layer (yc-layer-of project path)))
    (if layer (propertize (car layer) 'face 'font-lock-type-face) "")))

(declare-function xref-make "xref")
(declare-function xref-make-file-location "xref")
(declare-function xref-show-xrefs "xref")

(defun yc-xref-items (project hits)
  "Turn HITS, lists of (FILE LINE TEXT) with remote paths, into xref items."
  (require 'xref)
  (mapcar (lambda (h)
            (xref-make (nth 2 h)
                       (xref-make-file-location
                        (yc--remote project (nth 0 h)) (nth 1 h) 0)))
          hits))

(defun yc-show-hits (project hits)
  "Show HITS, lists of (FILE LINE TEXT), through xref.
A single hit is visited directly.  With `consult-xref' as
`xref-show-xrefs-function' the hits are shown in a picker with preview."
  (if (cdr hits)
      (let ((items (yc-xref-items project hits)))
        (xref-show-xrefs (lambda () items) nil))
    (yc-visit-remote project (nth 0 (car hits)) (nth 1 (car hits)))))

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

(defun yc--debug-info-configured-p (project)
  "Non-nil unless the indexed kernel .config has debug info turned off."
  (let ((config (yc--index project 'config)))
    (and (not (equal (cdr (assoc "CONFIG_DEBUG_INFO_NONE" config)) "y"))
         (equal (cdr (assoc "CONFIG_DEBUG_INFO" config)) "y"))))

(defun yc--no-debug-info-message (project what)
  (format "%s has no debug info%s" what
          (if (yc--debug-info-configured-p project)
              ""
            ": the kernel is configured with CONFIG_DEBUG_INFO_NONE.  Enable \
CONFIG_DEBUG_INFO_DWARF_TOOLCHAIN_DEFAULT (a .cfg fragment) and rebuild")))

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
(autoload 'yc-symbol-module "yc-nav")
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
(autoload 'yc-recipe--fontify "yc-recipe")
(autoload 'yc-image-installed-p "yc-image")
(autoload 'yc-image--pkgdata-recipe "yc-image")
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

(with-eval-after-load 'embark
  (require 'yc-embark nil t))

(provide 'yocto-companion)
;;; yocto-companion.el ends here
