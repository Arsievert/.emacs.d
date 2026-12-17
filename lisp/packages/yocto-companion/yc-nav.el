;;; yc-nav.el --- Navigation for yocto-companion  -*- lexical-binding: t -*-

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

;; Navigation between related parts of a Yocto build:
;;
;;   recipes       a recipe, its bbappends, its work directory and task logs
;;   kernel config value in the built .config, Kconfig entry, and the
;;                 layer file (.cfg fragment or recipe) that sets it
;;   symbols       which module exports a symbol, and where
;;   device tree   decompiled .dtb, compatible string <-> driver
;;
;; Also a few small helpers (struct layout, gdb list, dyndbg strings).
;; Lookups use the local index where possible; a search of the tree is
;; one remote grep.

;;; Code:

(require 'yocto-companion)

;;;; Grep helper

(defun yc-nav--parse-grep (output)
  "Parse grep -n style OUTPUT into a list of (FILE LINE TEXT).
Only lines with an absolute path count."
  (let (hits)
    (dolist (line (split-string output "\n" t))
      (when (string-match "\\`\\(/[^:\n]+\\):\\([0-9]+\\):\\(.*\\)\\'" line)
        (push (list (match-string 1 line)
                    (string-to-number (match-string 2 line))
                    (string-trim (match-string 3 line)))
              hits)))
    (nreverse hits)))

(defun yc-nav--grep (project script)
  "Run SCRIPT for PROJECT and return its hits as a list of (FILE LINE TEXT).
SCRIPT must print grep -n style lines with absolute remote paths."
  (yc-nav--parse-grep (cdr (yc--call project script))))

(defun yc-nav--choose (project hits prompt)
  "Visit one of HITS, lists of (FILE LINE TEXT), asking with PROMPT if many."
  (let* ((hit (if (cdr hits)
                  (let* ((alist (mapcar
                                 (lambda (h)
                                   (cons (format "%s:%d  %s" (nth 0 h)
                                                 (nth 1 h) (nth 2 h))
                                         h))
                                 hits)))
                    (cdr (assoc (completing-read prompt alist nil t) alist)))
                (car hits))))
    (yc-visit-remote project (nth 0 hit) (nth 1 hit))
    hit))

;;;; Kernel source

;;;###autoload
(defun yc-kernel-source-dired (project)
  "Browse the kernel source tree of PROJECT in Dired."
  (interactive (list (yc-current-project)))
  (yc--ensure-reachable project)
  (dired (yc--remote project (file-name-as-directory
                              (yc-kernel-source project)))))

;;;; Kernel config

(defvar yc-config-history nil)

(defun yc--config-table (project)
  (yc--table project 'config-table 'config #'car))

(defun yc-config-at-point ()
  "Return the CONFIG_ name at point, or nil."
  (let ((symbol (thing-at-point 'symbol t)))
    (when (and symbol (string-match "CONFIG_[A-Za-z0-9_]+" symbol))
      (match-string 0 symbol))))

(defun yc-config-value (project name)
  "Value of config option NAME in PROJECT's built .config.
\"n\" means the file says \"is not set\"; nil means it does not mention
the option at all."
  (cdr (gethash name (yc--config-table project))))

(defun yc-read-config (project &optional prompt)
  "Read a CONFIG_ name for PROJECT, defaulting to the one at point."
  (let* ((table (yc--config-table project))
         (default (yc-config-at-point)))
    (completing-read
     (format-prompt (or prompt "Config option") default)
     (lambda (string pred action)
       (if (eq action 'metadata)
           `(metadata
             (category . yc-config)
             (annotation-function
              . ,(lambda (name)
                   (let ((v (cdr (gethash name table))))
                     (and v (concat "  " v))))))
         (complete-with-action action table string pred)))
     nil nil nil 'yc-config-history default)))

(defun yc-nav--config-name (name)
  (if (string-prefix-p "CONFIG_" name) name (concat "CONFIG_" name)))

;;;###autoload
(defun yc-config-show (name)
  "Show the value of kernel config option NAME in the built .config."
  (interactive (list (yc-read-config (yc-current-project))))
  (let* ((project (yc-current-project))
         (name (yc-nav--config-name name))
         (value (yc-config-value project name)))
    (message "%s %s"
             name
             (pcase value
               ('nil "is not in .config (no such option for this arch, or \
its dependencies are unmet)")
               ("n" "is not set")
               ("y" "=y (built in)")
               ("m" "=m (module)")
               (_ (concat "=" value))))))

;;;###autoload
(defun yc-config-kconfig (name)
  "Visit the Kconfig entry that defines config option NAME."
  (interactive (list (yc-read-config (yc-current-project) "Kconfig entry for")))
  (let* ((project (yc-current-project))
         (bare (string-remove-prefix "CONFIG_" name))
         (hits (yc-nav--grep
                project
                (format "grep -rnE --include='Kconfig*' %s %s 2>/dev/null"
                        (yc--q (format "^[[:space:]]*(menu)?config[[:space:]]+%s[[:space:]]*$"
                                       bare))
                        (yc--q (yc-kernel-source project))))))
    (unless hits (user-error "No Kconfig entry for %s" bare))
    (yc-nav--choose project hits "Kconfig entry: ")))

;;;###autoload
(defun yc-config-fragment (name)
  "Find the layer files that set kernel config option NAME.
Searches .cfg fragments, defconfigs and recipes in every layer."
  (interactive (list (yc-read-config (yc-current-project) "Who sets")))
  (let* ((project (yc-current-project))
         (bare (string-remove-prefix "CONFIG_" name))
         (layers (or (split-string
                      (or (cdr (assoc "BBLAYERS" (yc--prop project :vars))) "")
                      " " t)
                     (mapcar #'cadr (yc-layers project))
                     (split-string (or (yc-var project "BBLAYERS") "") " " t)))
         (hits (progn
                 (unless layers
                   (user-error "The layers are unknown (bitbake-layers \
failed); set BBLAYERS in the project's :vars"))
                 (yc-nav--grep
                  project
                  (format "grep -rnE --include='*.cfg' --include='*defconfig*' \
--include='*.bb' --include='*.bbappend' --include='*.inc' --include='*.scc' %s %s 2>/dev/null"
                          (yc--q (format "(CONFIG_|kernel_configure_variable[[:space:]]+)%s([^A-Za-z0-9_]|$)"
                                         bare))
                          (mapconcat #'yc--q layers " "))))))
    (unless hits
      (user-error "No layer sets %s; it comes from the kernel's defconfig \
or Kconfig defaults" bare))
    (yc-nav--choose project hits (format "%s is set in: " bare))))

;;;; Symbols

(defun yc--symvers-table (project)
  (yc--table project 'symvers-table 'symvers #'car))

(defun yc-symbol-module (project symbol)
  "Module that exports SYMBOL according to Module.symvers.
Returns \"vmlinux\", a module path such as \"drivers/usb/dwc2/dwc2\", or
nil if SYMBOL is not exported."
  (nth 1 (gethash symbol (yc--symvers-table project))))

(defun yc-nav--read-symbol (prompt)
  (let ((default (thing-at-point 'symbol t)))
    (read-string (format-prompt prompt default) nil nil default)))

;;;###autoload
(defun yc-symbol-owner (symbol)
  "Say which module exports SYMBOL and how."
  (interactive (list (yc-nav--read-symbol "Exported symbol")))
  (let* ((project (yc-current-project))
         (entry (gethash symbol (yc--symvers-table project))))
    (if entry
        (message "%s is exported by %s (%s)" symbol (nth 1 entry) (nth 2 entry))
      (message "%s is not an exported symbol in this build" symbol))))

;;;###autoload
(defun yc-symbol-definition (symbol)
  "Visit the definition of exported SYMBOL without clangd.
Finds the EXPORT_SYMBOL line through Module.symvers and then the
definition above it."
  (interactive (list (yc-nav--read-symbol "Definition of exported symbol")))
  (let* ((project (yc-current-project))
         (owner (or (yc-symbol-module project symbol)
                    (user-error "%s is not exported; nothing to go on" symbol)))
         (ksrc (yc-kernel-source project))
         (dir (cond ((equal owner "vmlinux") ksrc)
                    ((file-name-absolute-p owner) (file-name-directory owner))
                    (t (concat ksrc "/" (file-name-directory owner)))))
         (hits (yc-nav--grep
                project
                (format "grep -rnE --include='*.c' --include='*.S' \
--exclude-dir=Documentation --exclude-dir=tools --exclude-dir=samples %s %s 2>/dev/null"
                        (yc--q (format "EXPORT_SYMBOL[A-Z_]*\\(%s[,)]" symbol))
                        (yc--q (directory-file-name dir))))))
    (unless hits (user-error "Cannot find where %s is exported" symbol))
    (yc-nav--choose project hits "Exported in: ")
    ;; The definition is the nearest earlier line at column 0 that names it.
    (when (re-search-backward
           (format "^[A-Za-z_].*\\_<%s\\_>[ \t]*\\((\\|=\\|\\[\\|;\\)"
                   (regexp-quote symbol))
           nil t)
      (goto-char (match-beginning 0)))))

;;;###autoload
(defun yc-module-info (module)
  "Show what is known about MODULE: recipe, dependencies, exports."
  (interactive (list (yc-read-module (yc-current-project))))
  (let* ((project (yc-current-project))
         (entry (yc-module project module))
         (info (yc-module-modinfo project entry))
         (get (lambda (k) (cdr (assoc k info))))
         (name (plist-get entry :name))
         (exports (cl-remove-if-not
                   (lambda (e) (equal (yc--module-name
                                       (file-name-nondirectory (nth 1 e)))
                                      name))
                   (yc--index project 'symvers))))
    (with-current-buffer (get-buffer-create "*yc-module*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Module       %s\nRecipe       %s (%s)\nObject       %s\n"
                        name (plist-get entry :recipe) (plist-get entry :origin)
                        (plist-get entry :path))
                (format "Description  %s\nLicense      %s\nDepends      %s\n"
                        (or (funcall get "description") "")
                        (or (funcall get "license") "")
                        (let ((d (funcall get "depends")))
                          (if (or (null d) (string-empty-p d)) "(none)" d)))
                (format "Vermagic     %s\nSrcversion   %s\n"
                        (or (funcall get "vermagic") "")
                        (or (funcall get "srcversion") ""))
                (format "\nExports (%d)\n" (length exports)))
        (dolist (e exports)
          (insert (format "  %-40s %s\n" (nth 0 e) (nth 2 e))))
        (goto-char (point-min))
        (special-mode))
      (pop-to-buffer-same-window (current-buffer)))))

;;;; Device tree

(defvar-local yc-dts--project nil)

(defvar-keymap yc-dts-mode-map
  :doc "Keymap for `yc-dts-mode'."
  "RET" #'yc-compatible-driver
  "q"   #'quit-window)

(define-derived-mode yc-dts-mode prog-mode "yc-DTS"
  "Major mode for a device tree decompiled by yocto-companion.
RET on a compatible string visits the driver that binds to it."
  (setq-local comment-start "// ")
  (modify-syntax-entry ?/ ". 124b" (syntax-table))
  (modify-syntax-entry ?* ". 23" (syntax-table))
  (modify-syntax-entry ?\n "> b" (syntax-table))
  (modify-syntax-entry ?- "_" (syntax-table))
  (modify-syntax-entry ?, "_" (syntax-table))
  (setq font-lock-defaults
        '((("^\\s-*\\(?:\\([A-Za-z0-9_]+\\):\\s-*\\)?\\([A-Za-z0-9,._+@-]+\\)\\s-*{"
            (1 font-lock-constant-face nil t)
            (2 font-lock-function-name-face))
           ("^\\s-*\\([#A-Za-z0-9,._+-]+\\)\\s-*[=;]"
            1 font-lock-variable-name-face))))
  (setq buffer-read-only t))

(with-eval-after-load 'evil
  (when (fboundp 'evil-set-initial-state)
    (evil-set-initial-state 'yc-dts-mode 'motion)))

(defun yc-dtbs (project)
  "Built device tree blobs for PROJECT, as an alist of (NAME . PATH)."
  (let ((dir (format "%s/arch/%s/boot/dts/" (yc-kernel-build project)
                     (or (yc-var project "ARCH") "arm64"))))
    (mapcar (lambda (name) (cons name (concat dir name)))
            (split-string (or (yc-var project "KERNEL_DEVICETREE") "") " " t))))

(defun yc-nav--read-dtb (project)
  (let* ((dtbs (or (yc-dtbs project)
                   (user-error "KERNEL_DEVICETREE is empty for %s" project)))
         (default (car (cl-find-if (lambda (d) (string-suffix-p ".dtb" (car d)))
                                   dtbs))))
    (if (and default
             (= 1 (cl-count-if (lambda (d) (string-suffix-p ".dtb" (car d)))
                               dtbs))
             (not current-prefix-arg))
        default
      (completing-read (format-prompt "Device tree" default)
                       dtbs nil t nil nil default))))

(defun yc-nav--decompile (project dtb callback)
  "Decompile DTB (a name from `yc-dtbs') and call CALLBACK in its buffer."
  (let ((path (or (cdr (assoc dtb (yc-dtbs project))) dtb))
        (buffer (get-buffer-create (format "*yc-dts: %s*" dtb))))
    (if (> (buffer-size buffer) 0)
        (with-current-buffer buffer (funcall callback))
      (message "Decompiling %s..." dtb)
      (yc--async
       project
       (format "%s -I dtb -O dts -q %s 2>&1"
               (yc--q (yc-tool project "dtc")) (yc--q path))
       (lambda (rc output)
         (if (not (eql rc 0))
             (progn (when (buffer-live-p buffer) (kill-buffer buffer))
                    (message "dtc failed on %s: %s" path (string-trim output)))
           (with-current-buffer buffer
             ;; The buffer holds the output of one dtc run.
             (let ((inhibit-read-only t))
               (erase-buffer)
               (insert output))
             (yc-dts-mode)
             (setq yc-dts--project project)
             (goto-char (point-min))
             (message nil)
             (funcall callback))))))))

;;;###autoload
(defun yc-dtb-decompile (dtb)
  "Decompile built device tree DTB with the kernel's own dtc.
With a prefix argument, always ask which one."
  (interactive (list (yc-nav--read-dtb (yc-current-project))))
  (yc-nav--decompile (yc-current-project) dtb
                     (lambda () (pop-to-buffer-same-window (current-buffer)))))

(defconst yc-compatible-regexp
  "\\`[A-Za-z0-9][A-Za-z0-9_.+-]*,[A-Za-z0-9_.+,-]+\\'"
  "What a device tree compatible string looks like: vendor,device.")

(defun yc-compatible-at-point ()
  "Return the compatible string at point, or nil."
  (let ((ppss (syntax-ppss)))
    (when (nth 3 ppss)
      (save-excursion
        (goto-char (nth 8 ppss))
        (when (looking-at "\"\\([^\"\n]+\\)\"")
          (let ((string (match-string-no-properties 1)))
            (and (string-match-p yc-compatible-regexp string) string)))))))

(defun yc--compatible-tables (project)
  "Return (BY-COMPATIBLE . BY-MODULE) hash tables built from the aliases."
  (let ((key (cons (yc-project-root project) 'compatible-tables)))
    (or (gethash key yc--memory)
        (let ((by-compat (make-hash-table :test #'equal))
              (by-module (make-hash-table :test #'equal)))
          (dolist (a (yc--index project 'aliases))
            (when (string-match "\\`of:N\\*T\\*C\\([^*]+\\)\\'" (car a))
              (let ((compat (match-string 1 (car a))))
                (cl-pushnew (cdr a) (gethash compat by-compat) :test #'equal)
                (cl-pushnew compat (gethash (cdr a) by-module) :test #'equal))))
          (puthash key (cons by-compat by-module) yc--memory)))))

(defun yc-compatible-modules (project compatible)
  "Modules whose device table matches COMPATIBLE exactly."
  (gethash compatible (car (yc--compatible-tables project))))

(defun yc-nav--read-compatible (project)
  (let ((default (yc-compatible-at-point)))
    (completing-read
     (format-prompt "Compatible" default)
     (lambda (string pred action)
       (if (eq action 'metadata)
           '(metadata (category . yc-compatible))
         (complete-with-action action (car (yc--compatible-tables project))
                               string pred)))
     nil nil nil nil default)))

;;;###autoload
(defun yc-compatible-driver (compatible)
  "Visit the driver that binds to device tree COMPATIBLE string.
Only drivers that were actually compiled in this build are offered."
  (interactive (list (yc-nav--read-compatible
                      (or (bound-and-true-p yc-dts--project)
                          (yc-current-project)))))
  (let* ((project (or (bound-and-true-p yc-dts--project) (yc-current-project)))
         (modules (yc-compatible-modules project compatible))
         (ksrc (yc-kernel-source project))
         (kbuild (yc-kernel-build project))
         ;; A known module narrows the search to its directory; a built-in
         ;; driver could be anywhere.
         (dirs (or (delete-dups
                    (delq nil
                          (mapcar
                           (lambda (m)
                             (let ((path (plist-get
                                          (ignore-errors (yc-module project m))
                                          :path)))
                               (when path
                                 (if (string-prefix-p kbuild path)
                                     (concat ksrc (file-name-directory
                                                   (substring path
                                                              (length kbuild))))
                                   (file-name-directory path)))))
                           modules)))
                   (list ksrc)))
         (hits (progn
                 (message "Searching for \"%s\"..." compatible)
                 (yc-nav--grep
                  project
                  (format "KSRC=%s; KB=%s
grep -rnF --include='*.c' %s %s 2>/dev/null | while IFS=: read -r f l rest; do
  case \"$f\" in
    \"$KSRC\"/*) o=\"$KB${f#\"$KSRC\"}\"; o=\"${o%%.c}.o\" ;;
    *) o=\"${f%%.c}.o\" ;;
  esac
  [ -e \"$o\" ] && echo \"$f:$l:$rest\"
done"
                          (yc--q ksrc) (yc--q kbuild)
                          (yc--q (format "\"%s\"" compatible))
                          (mapconcat (lambda (d) (yc--q (directory-file-name d)))
                                     dirs " "))))))
    (unless hits
      (user-error "No driver compiled in this build matches \"%s\"" compatible))
    (yc-nav--choose project hits "Driver: ")
    (message "\"%s\" binds to %s" compatible
             (if modules
                 (concat "module " (string-join modules ", "))
               "a built-in driver"))))

;;;; Recipes

(defvar yc-recipe-history nil)

(defun yc-nav--recipe-versions (project pn)
  (or (cdr (assoc pn (yc-recipes project)))
      (user-error "No recipe called %s in the configured layers" pn)))

(defun yc-nav--recipe (project pn &optional version)
  "Return (FILE . APPENDS) for recipe PN, preferring VERSION."
  (let* ((versions (yc-nav--recipe-versions project pn))
         (kernel-file (and (equal pn (yc-var project "PN"))
                           (yc-var project "FILE"))))
    (or (and kernel-file (assoc kernel-file versions))
        (and version (yc-nav--version-match versions version))
        ;; bitbake-layers lists the preferred version first.
        (car versions))))

(defun yc-nav--version-match (versions version)
  "Return the entry of VERSIONS whose recipe file builds VERSION, or nil.
VERSIONS is a list of (FILE . APPENDS)."
  (let (best (best-length -1))
    (dolist (v versions)
      (let* ((file-version (cadr (split-string (file-name-base (car v)) "_")))
             (stem (and file-version
                        (replace-regexp-in-string "[+%].*" "" file-version))))
        ;; foo_6.1.bb builds 6.1.38, but foo_1.1.bb builds neither 1.10
        ;; nor 1.1a.  If foo_6.1.38.bb exists too, the longer match wins.
        (when (and stem
                   (string-prefix-p stem version)
                   (not (string-match-p
                         "\\`[0-9A-Za-z]" (substring version (length stem))))
                   (> (length stem) best-length))
          (setq best v best-length (length stem)))))
    best))

(defun yc-nav--module-recipe (project module)
  (let* ((entry (yc-module project module))
         (path (plist-get entry :path))
         (version (and (string-match "/work/[^/]+/[^/]+/\\([^/]+\\)/" path)
                       (match-string 1 path))))
    (yc-nav--recipe project (plist-get entry :recipe) version)))

(defvar yc-last-recipe nil
  "The recipe most recently named in a command, as (PROJECT . PN).
Used as the default when the buffer does not suggest a recipe.")

(defun yc-context-recipe (&optional project)
  "The recipe the current buffer suggests, else the last one used.
A recipe file or bbappend suggests its own recipe, a file in a work
directory the recipe built there, and a yocto-companion view the recipe
it shows.  PROJECT limits the fallback to a recipe of that project."
  (or (bound-and-true-p yc-view-recipe)
      (yc-nav--context-recipe)
      (and (or (null project) (equal (car yc-last-recipe) project))
           (cdr yc-last-recipe))))

(defun yc-nav--recipe-annotation (project)
  "Annotation function for recipe names of PROJECT: layer, version, appends."
  (let ((recipes (yc-recipes project)))
    (lambda (pn)
      (let* ((versions (cdr (assoc pn recipes)))
             (file (car (car versions)))
             (appends (cdr (car versions))))
        (when file
          (format "  %-24s %-14s %s"
                  (or (car (yc-layer-of project file)) "")
                  (or (cadr (split-string (file-name-base file) "_")) "")
                  (pcase (length appends)
                    (0 "")
                    (1 "1 bbappend")
                    (n (format "%d bbappends" n)))))))))

(defun yc-read-recipe (project &optional prompt any)
  "Read a recipe name of PROJECT with completion.
PROMPT defaults to \"Recipe\".  The default is `yc-context-recipe'.
With ANY, a name that is not in the layers is accepted too: variants
such as foo-native have no recipe file of their own."
  (let* ((recipes (yc-recipes project))
         (context (yc-context-recipe project))
         (default (and context (or any (assoc context recipes)) context))
         (annotate (yc-nav--recipe-annotation project))
         (pn (completing-read
              (format-prompt (or prompt "Recipe") default)
              (lambda (string pred action)
                (if (eq action 'metadata)
                    `(metadata (category . yc-recipe)
                               (annotation-function . ,annotate))
                  (complete-with-action action recipes string pred)))
              nil (not any) nil 'yc-recipe-history default)))
    (setq yc-last-recipe (cons project pn))
    pn))

;;;###autoload
(defun yc-recipe-visit (pn)
  "Visit the recipe file for PN."
  (interactive (list (yc-read-recipe (yc-current-project))))
  (let ((project (yc-current-project)))
    (yc-visit-remote project (car (yc-nav--recipe project pn)))))

(defun yc-nav--visit-appends (project recipe)
  (let ((appends (cdr recipe)))
    (pcase (length appends)
      (0 (message "%s has no bbappends" (file-name-nondirectory (car recipe))))
      (1 (yc-visit-remote project (car appends)))
      (_ (yc-visit-remote
          project
          (completing-read
           "bbappend (in the order they apply): "
           (lambda (string pred action)
             (if (eq action 'metadata)
                 `(metadata
                   (display-sort-function . identity)
                   (cycle-sort-function . identity)
                   (annotation-function
                    . ,(lambda (file)
                         (let ((layer (yc-layer-of project file)))
                           (and layer (format "  %s (priority %d)"
                                              (nth 0 layer) (nth 2 layer)))))))
               (complete-with-action action appends string pred)))
           nil t))))))

;;;###autoload
(defun yc-recipe-bbappends (pn)
  "Visit a bbappend of recipe PN."
  (interactive (list (yc-read-recipe (yc-current-project)
                                     "bbappends of recipe")))
  (let ((project (yc-current-project)))
    (yc-nav--visit-appends project (yc-nav--recipe project pn))))

;;;###autoload
(defun yc-module-recipe (module)
  "Visit the recipe that builds MODULE."
  (interactive (list (yc-read-module (yc-current-project) "Recipe of module")))
  (let ((project (yc-current-project)))
    (yc-visit-remote project (car (yc-nav--module-recipe project module)))))

;;;###autoload
(defun yc-module-bbappends (module)
  "Visit a bbappend of the recipe that builds MODULE."
  (interactive (list (yc-read-module (yc-current-project)
                                     "bbappends for module")))
  (let ((project (yc-current-project)))
    (yc-nav--visit-appends project (yc-nav--module-recipe project module))))

;;;###autoload
(defun yc-module-compile-log (module)
  "Visit the compile log of the recipe that builds MODULE."
  (interactive (list (yc-read-module (yc-current-project)
                                     "Compile log for module")))
  (let* ((project (yc-current-project))
         (entry (yc-module project module))
         (path (plist-get entry :path))
         (workdir (and (string-match "\\`\\(.*/work/[^/]+/[^/]+/[^/]+\\)/" path)
                       (match-string 1 path)))
         (logs (if (eq (plist-get entry :origin) 'in-tree)
                   '("log.do_compile_kernelmodules" "log.do_compile")
                 '("log.do_compile")))
         (log (and workdir
                   (cl-find-if (lambda (l)
                                 (file-exists-p (yc--remote project l)))
                               (mapcar (lambda (l) (concat workdir "/temp/" l))
                                       logs)))))
    (unless log
      (user-error "No compile log for %s (restored from sstate, or rm_work \
removed it)" module))
    (yc-nav--open-log project log
                      (if (eq (plist-get entry :origin) 'in-tree)
                          (list (yc-kernel-source project))
                        (list (directory-file-name
                               (file-name-directory path)))))))

;;;; Work directories and task logs

(defun yc--parse-workdirs (text)
  "Parse a listing of TMPDIR/work/ARCH/PN/PV/ directories in TEXT.
Return an alist of (PN . DIRECTORIES)."
  (let (result)
    (dolist (line (split-string text "\n" t))
      (when (string-match "/work/[^/]+/\\([^/]+\\)/[^/]+/?\\'" line)
        (let* ((pn (match-string 1 line))
               (dir (directory-file-name line))
               (cell (or (assoc pn result) (car (push (list pn) result)))))
          (setcdr cell (append (cdr cell) (list dir))))))
    (sort result (lambda (a b) (string< (car a) (car b))))))

(defun yc-workdirs (project)
  "Recipe work directories that exist in PROJECT's build, as an alist.
Each element is (PN . DIRECTORIES).  One remote command per session;
`yc-refresh' makes it look again."
  (let ((key (cons (yc-project-root project) 'workdirs)))
    (or (gethash key yc--memory)
        (let ((out (cdr (yc--call
                         project
                         (format "ls -d %s/work/*/*/*/ 2>/dev/null"
                                 (yc--q (yc--need-var project "TMPDIR")))))))
          (puthash key (yc--parse-workdirs out) yc--memory)))))

(defun yc-nav--work-roots ()
  "The TMPDIR/work/ directories of every project, from the cache alone."
  (delq nil
        (mapcar
         (lambda (p)
           (let ((tmp (or (cdr (assoc "TMPDIR" (plist-get (cdr p) :vars)))
                          (cdr (assoc "TMPDIR"
                                      (plist-get
                                       (ignore-errors
                                         (yc--cache-get (car p) 'vars))
                                       :vars))))))
             (and tmp (concat (directory-file-name tmp) "/work/"))))
         (yc--projects))))

(defun yc-nav--work-recipe (file)
  "The recipe whose work directory FILE is in, or nil.
A work directory is PN/PV/ under a project's TMPDIR/work/ARCH/, or
under any tmp*/work/ARCH/ for a build that is not discovered yet."
  (let ((local (file-local-name file))
        (rest "\\`[^/]+/\\([^/]+\\)/[^/]+/"))
    (cond ((string-match "/tmp[^/]*/work/[^/]+/\\([^/]+\\)/[^/]+/" local)
           (match-string 1 local))
          ((cl-some (lambda (root)
                      (and (string-prefix-p root local)
                           (string-match rest (substring local (length root)))
                           (match-string 1 (substring local (length root)))))
                    (yc-nav--work-roots))))))

(defun yc-nav--context-recipe ()
  "Guess the recipe the current buffer belongs to, or nil.
Works in recipe files and in anything under a recipe's work directory."
  (let ((file (or buffer-file-name default-directory)))
    (cond ((string-match "/\\([^/_]+\\)\\(?:_[^/]*\\)?\\.bb\\(?:append\\)?\\'"
                         file)
           (match-string 1 file))
          ((yc-nav--work-recipe file)))))

(defun yc-nav--read-workdir (project prompt)
  "Read a built recipe of PROJECT with PROMPT; return its work directory."
  (let* ((workdirs (or (yc-workdirs project)
                       (user-error "No recipe work directories under %s"
                                   (yc-var project "TMPDIR"))))
         (default (car (assoc (yc-context-recipe project) workdirs)))
         (describe (lambda (dir)
                     ;; ARCH/PV distinguishes copies of a recipe.
                     (format "%s/%s"
                             (file-name-nondirectory
                              (directory-file-name
                               (file-name-directory
                                (directory-file-name
                                 (file-name-directory dir)))))
                             (file-name-nondirectory dir))))
         (pn (completing-read
              (format-prompt prompt default)
              (lambda (string pred action)
                (if (eq action 'metadata)
                    `(metadata
                      (category . yc-recipe)
                      (annotation-function
                       . ,(lambda (name)
                            (concat "  "
                                    (mapconcat describe
                                               (cdr (assoc name workdirs))
                                               ", ")))))
                  (complete-with-action action workdirs string pred)))
              nil t nil 'yc-recipe-history default))
         (dirs (cdr (assoc pn workdirs))))
    (if (cdr dirs)
        (let ((alist (mapcar (lambda (d) (cons (funcall describe d) d)) dirs)))
          (cdr (assoc (completing-read (format "%s built as: " pn) alist nil t)
                      alist)))
      (car dirs))))

;;;###autoload
(defun yc-recipe-workdir (workdir)
  "Browse recipe work directory WORKDIR in Dired.
Interactively, pick from the recipes that have been built.  The work
directory holds the unpacked source, build output, packaging trees and
task logs (temp/) of a recipe."
  (interactive (list (yc-nav--read-workdir (yc-current-project)
                                           "Work directory of")))
  (dired (yc--remote (yc-current-project) (file-name-as-directory workdir))))

(defun yc-nav--log-filename (name)
  "Make absolute remote-side file NAME from a build log visitable."
  (let ((prefix (file-remote-p default-directory)))
    (if (and prefix (file-name-absolute-p name) (not (file-remote-p name)))
        (concat prefix name)
      name)))

(defvar compilation-parse-errors-filename-function)
(defvar compilation-search-path)

(defvar-keymap yc-log-mode-map
  :doc "Keymap for `yc-log-mode'."
  "C-c C-s" #'yc-log-run-script)

(define-minor-mode yc-log-mode
  "Minor mode for bitbake task logs opened by yocto-companion.
Compiler messages become links that open the file on the remote, and
\\<yc-log-mode-map>\\[yc-log-run-script] visits the run.do_TASK script \
that produced the log."
  :lighter " yc-log"
  (if yc-log-mode
      (progn
        (setq-local compilation-parse-errors-filename-function
                    #'yc-nav--log-filename)
        (compilation-minor-mode 1)
        (setq buffer-read-only t))
    (compilation-minor-mode -1)))

(defun yc-log-run-script ()
  "Visit the run.do_TASK script that produced the task log in this buffer.
It is the shell (or Python) script bitbake ran."
  (interactive)
  (let* ((log (or buffer-file-name (user-error "Not visiting a task log")))
         (name (file-name-nondirectory log))
         (script (and (string-prefix-p "log." name)
                      (expand-file-name (concat "run." (substring name 4))
                                        (file-name-directory log)))))
    (cond ((null script) (user-error "%s is not a task log" name))
          ((file-exists-p script) (find-file script))
          (t (user-error "%s does not exist"
                         (file-name-nondirectory script))))))

(defun yc-nav--open-log (project file &optional search-dirs)
  "Visit task log FILE (a remote path) of PROJECT with `yc-log-mode'.
SEARCH-DIRS are remote directories that relative names in it may refer to."
  (find-file (yc--remote project file))
  (setq-local compilation-search-path
              (mapcar (lambda (d) (yc--remote project d)) search-dirs))
  (yc-log-mode 1)
  (goto-char (point-max))
  (message "%s"
           (substitute-command-keys
            "RET on a compiler message visits it; \
\\<yc-log-mode-map>\\[yc-log-run-script] opens the run script")))

(defun yc-nav--parse-task-logs (output)
  "Return (LOGS . SOURCE-DIRS) from the task log listing OUTPUT, or nil."
  (let ((sections (yc--sections output)))
    (when (assoc "end" sections)
      (cons (split-string (cdr (assoc "logs" sections)) "\n" t)
            (mapcar #'directory-file-name
                    (split-string (cdr (assoc "dirs" sections)) "\n" t))))))

;;;###autoload
(defun yc-recipe-log (workdir)
  "Visit a task log of the recipe built in WORKDIR, newest first.
Interactively, pick the recipe and then the task."
  (interactive (list (yc-nav--read-workdir (yc-current-project)
                                           "Task log of")))
  (let* ((project (yc-current-project))
         (parsed (yc-nav--parse-task-logs
                  (cdr (yc--call
                        project
                        (format "W=%s
cd \"$W/temp\" 2>/dev/null || exit 0
echo '@@yc-section logs'
ls -tL 2>/dev/null | grep -E '^log\\.do_[A-Za-z0-9_]+$'
echo '@@yc-section dirs'
ls -d \"$W\"/sources/*/ \"$W\"/*build*/ \"$W\"/git/ 2>/dev/null
echo '@@yc-section end'"
                                (yc--q workdir))))))
         (logs (car parsed))
         (pn (file-name-nondirectory
              (directory-file-name (file-name-directory workdir)))))
    (unless logs
      (user-error "%s has no task logs (never built here, or rm_work \
removed them)" pn))
    (let ((log (completing-read
                (format "%s task log (newest first): " pn)
                (lambda (string pred action)
                  (if (eq action 'metadata)
                      '(metadata (display-sort-function . identity)
                                 (cycle-sort-function . identity))
                    (complete-with-action action logs string pred)))
                nil t)))
      (yc-nav--open-log
       project (concat workdir "/temp/" log)
       (append (cdr parsed)
               (and (equal pn (yc-var project "PN"))
                    (list (yc-kernel-source project))))))))

;;;; Small helpers

(defun yc-nav--debug-guard (project module sections)
  "Shell text that stops early unless MODULE has one of SECTIONS.
MODULE is a module index entry; SECTIONS is a grep -E pattern.
Without debug info the tools fail with unclear errors."
  (format "%s -S %s 2>/dev/null | grep -qE %s || { echo '@@yc-nodebug'; exit 0; }\n"
          (yc--q (yc-tool project "readelf"))
          (yc--q (plist-get module :path))
          (yc--q sections)))

(defun yc-nav--output-buffer (project name script what &optional mode)
  "Run SCRIPT for PROJECT and show its output in buffer NAME using MODE.
WHAT names the object being inspected, for the messages shown when it
has no debug info or the tool printed nothing."
  (yc--async
   project script
   (lambda (_rc output)
     (cond
      ((yc--marker output "nodebug")
       (message "%s" (yc--no-debug-info-message project what)))
      ((string-blank-p output)
       (message "Nothing found in %s" what))
      (t
       (with-current-buffer (get-buffer-create name)
         (let ((inhibit-read-only t))
           (erase-buffer)
           (insert output)
           (goto-char (point-min)))
         (when mode (funcall mode))
         (view-mode 1)
         (pop-to-buffer-same-window (current-buffer))))))))

;;;###autoload
(defun yc-struct-layout (type module)
  "Show the layout of struct TYPE with pahole, reading MODULE's debug info.
The object must carry DWARF or BTF, so the kernel has to be built with
debug info."
  (interactive
   (let ((project (yc-current-project)))
     (list (yc-nav--read-symbol "Struct")
           (yc-read-module project "Debug info from" t "vmlinux"))))
  (let* ((project (yc-current-project))
         (entry (yc-module project module))
         (pahole (yc-tool project "pahole")))
    (yc-nav--output-buffer
     project (format "*yc-struct: %s*" type)
     (concat (yc-nav--debug-guard project entry "\\.debug_info|\\.BTF")
             (format "%s -C %s %s 2>&1"
                     (yc--q pahole)
                     (yc--q (string-remove-prefix "struct " type))
                     (yc--q (plist-get entry :path))))
     (plist-get entry :name)
     #'c-mode)))

(autoload 'yc-oops-frame-at-point "yc-oops")
(autoload 'yc-oops-parse-frame "yc-oops")

;;;###autoload
(defun yc-gdb-list (location module)
  "Run gdb in batch mode to list source at LOCATION in MODULE.
LOCATION is anything gdb's list accepts, typically `*(func+0x4c)'."
  (interactive
   (let* ((project (yc-current-project))
          (frame (yc-oops-frame-at-point))
          (default (and frame (format "*(%s+0x%x)" (plist-get frame :symbol)
                                      (plist-get frame :offset)))))
     (list (read-string (format-prompt "gdb list" default) nil nil default)
           (yc-read-module project "In" t
                           (or (plist-get frame :module) "vmlinux")))))
  (let* ((project (yc-current-project))
         (entry (yc-module project module))
         (gdb (or (yc-tool project "gdb" t)
                  (yc-tool project "gdb-multiarch"))))
    (yc-nav--output-buffer
     project "*yc-gdb*"
     (concat (yc-nav--debug-guard project entry "\\.debug_line")
             (format "%s -batch -ex %s %s 2>&1"
                     (yc--q gdb) (yc--q (concat "list " location))
                     (yc--q (plist-get entry :path))))
     (plist-get entry :name))))

(autoload 'yc-disasm--function-at-point "yc-disasm")

;;;###autoload
(defun yc-dyndbg (scope)
  "Copy a dynamic debug control command for the code at point.
SCOPE is `func' (the default), `file' (with one prefix argument) or
`module' (with two)."
  (interactive (list (pcase current-prefix-arg
                       ('nil 'func) ('(4) 'file) (_ 'module))))
  (let* ((query
          (pcase scope
            ('func (format "func %s" (or (yc-disasm--function-at-point)
                                         (thing-at-point 'symbol t)
                                         (user-error "No function at point"))))
            ('file (format "file %s" (file-name-nondirectory
                                      (or buffer-file-name
                                          (user-error "Not visiting a file")))))
            (_ (format "module %s"
                       (yc-read-module (yc-current-project))))))
         (command (format "echo '%s +p' > /sys/kernel/debug/dynamic_debug/control"
                          query)))
    (kill-new command)
    (message "Copied: %s    (boot parameter: dyndbg=\"%s +p\")" command query)))

(provide 'yc-nav)
;;; yc-nav.el ends here
