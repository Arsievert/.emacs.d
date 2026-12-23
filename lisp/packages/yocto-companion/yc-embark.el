;;; yc-embark.el --- Embark integration for yocto-companion  -*- lexical-binding: t -*-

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

;; Embark targets and actions for stack frames, CONFIG_ names, device
;; tree compatible strings, module names, recipes, variables, tasks,
;; packages, files of the image and systemd units.  Each gets a target
;; finder (ahead of embark's generic identifier finder), an action
;; keymap and a default action for `embark-dwim'.  The completion
;; commands tag their candidates with the same categories, so the
;; actions also work in the minibuffer and `embark-export' on modules
;; gives a list buffer.
;;
;; This file is loaded by yocto-companion.el once embark is loaded, and
;; compiles without embark installed.

;;; Code:

(require 'yocto-companion)
(require 'yc-disasm)
(require 'yc-oops)
(require 'yc-nav)
(require 'yc-recipe)
(require 'yc-image)

(defvar embark-target-finders)
(defvar embark-keymap-alist)
(defvar embark-default-action-overrides)
(defvar embark-exporters-alist)
(defvar embark-identifier-map)
(defvar embark-general-map)

;;;; Targets

(defun yc-embark-target-frame ()
  "Embark target finder for a kernel stack frame at point."
  (when-let* ((bounds (yc-oops-frame-bounds)))
    `(yc-frame ,(buffer-substring-no-properties (car bounds) (cdr bounds))
               . ,bounds)))

(defun yc-embark-target-config ()
  "Embark target finder for a CONFIG_ name at point."
  (when-let* ((name (yc-config-at-point))
              (bounds (bounds-of-thing-at-point 'symbol)))
    `(yc-config ,name . ,bounds)))

(defun yc-embark-target-compatible ()
  "Embark target finder for a device tree compatible string at point."
  (when-let* ((compatible (yc-compatible-at-point))
              (start (nth 8 (syntax-ppss))))
    `(yc-compatible ,compatible
                    ,(1+ start) . ,(+ 1 start (length compatible)))))

(defun yc-embark-target-module ()
  "Embark target finder for a module name in an oops or module list."
  (when-let* ((bounds (bounds-of-thing-at-point 'symbol))
              (name (buffer-substring-no-properties (car bounds) (cdr bounds))))
    (when (or (derived-mode-p 'yc-module-list-mode)
              ;; "[dwc2]" in a trace.  Brackets alone are not enough: they
              ;; would also match arr[idx] in a C buffer and the "[T123]"
              ;; caller id dmesg prints.  Require the module of a frame.
              (and (eq (char-before (car bounds)) ?\[)
                   (save-excursion
                     (let ((eol (line-end-position)) found)
                       (beginning-of-line)
                       (while (and (not found)
                                   (re-search-forward yc-oops-frame-regexp
                                                      eol t))
                         (setq found (eql (match-beginning 4) (car bounds))))
                       found)))
              ;; A name on a "Modules linked in:" line.
              (save-excursion
                (beginning-of-line)
                (looking-at-p ".*Modules linked in:")))
      `(yc-module ,name . ,bounds))))

(defun yc-embark--bitbake-buffer-p ()
  "Non-nil if this buffer is one where bitbake names appear."
  (or (bound-and-true-p yc-bb-mode)
      (derived-mode-p 'bb-mode 'yc-view-mode)))

(defun yc-embark-target-variable ()
  "Embark target finder for a bitbake variable at point."
  (when (yc-embark--bitbake-buffer-p)
    (when-let* ((name (yc-variable-at-point))
                (bounds (save-excursion
                          (skip-chars-backward "A-Za-z0-9_")
                          (cons (point) (+ (point) (length name))))))
      `(yc-variable ,name . ,bounds))))

(defun yc-embark-target-unit ()
  "Embark target finder for the name of a systemd unit at point."
  (when-let* ((name (yc-unit-at-point))
              (start (save-excursion
                       (skip-chars-backward "A-Za-z0-9@_.:\\\\-")
                       (point))))
    `(yc-unit ,name ,start . ,(+ start (length name)))))

(defun yc-embark--index ()
  "The saved index of the current project's image, or nil.  Never fetches."
  (when-let* ((project (ignore-errors (yc-current-project t))))
    (ignore-errors (yc-image-cached-index project))))

(defun yc-embark-target-image-file ()
  "Embark target finder for a path at point that is a file of the image."
  (when-let* ((path (yc-image--path-at-point))
              (index (yc-embark--index))
              (bounds (bounds-of-thing-at-point 'filename)))
    (when (assoc path (plist-get index :rootfs))
      `(yc-image-file ,path ,(car bounds) . ,(+ (car bounds) (length path))))))

(defun yc-embark-target-package ()
  "Embark target finder for an installed package named at point."
  (when (yc-embark--bitbake-buffer-p)
    (when-let* ((bounds (bounds-of-thing-at-point 'symbol))
                (name (buffer-substring-no-properties (car bounds) (cdr bounds)))
                (index (yc-embark--index)))
      (when (assoc name (plist-get index :packages))
        `(yc-package ,name . ,bounds)))))

;;;; Actions that take the target as a string

;; Embark passes its target as the answer to a command's first prompt,
;; but the recipe commands do not prompt when the buffer already
;; suggests a recipe.  These wrappers always prompt, so they act on the
;; target.

(defun yc-embark-recipe-info (recipe)
  "Show the overview of RECIPE."
  (interactive "sRecipe: ")
  (yc-recipe-info recipe))

(defun yc-embark-recipe-var (recipe)
  "Show the history of a variable of RECIPE."
  (interactive "sRecipe: ")
  (yc-recipe-var recipe (yc-read-variable (yc-current-project) recipe)))

(defun yc-embark-recipe-task (recipe)
  "Show the pieces of a task of RECIPE."
  (interactive "sRecipe: ")
  (yc-recipe-task recipe (yc-read-task (yc-current-project) recipe)))

(defun yc-embark-recipe-sources (recipe)
  "Show where the sources of RECIPE come from."
  (interactive "sRecipe: ")
  (yc-recipe-sources recipe))

(defun yc-embark-recipe-env (recipe)
  "Show the whole environment of RECIPE."
  (interactive "sRecipe: ")
  (yc-recipe-env recipe))

(defun yc-embark--recipe ()
  "The recipe a variable or task target belongs to."
  (let ((project (yc-current-project)))
    (or (yc-context-recipe project)
        (yc-read-recipe project "In recipe" t))))

(defun yc-embark-variable-history (variable)
  "Show the history of VARIABLE in the current recipe."
  (interactive "sVariable: ")
  (yc-recipe-var (yc-embark--recipe) variable))

(defun yc-embark-variable-env (variable)
  "Show VARIABLE in the whole environment of the current recipe."
  (interactive "sVariable: ")
  (yc-recipe-env (yc-embark--recipe) variable))

(defun yc-embark-task-pieces (task)
  "Show the pieces of TASK in the current recipe."
  (interactive "sTask: ")
  (yc-recipe-task (yc-embark--recipe) task))

(defun yc-embark-layers-grep (string)
  "Search the layers for STRING."
  (interactive "sSearch the layers for: ")
  (yc-layers-grep string))

(defun yc-embark-package-recipe (package)
  "Show the overview of the recipe that builds PACKAGE."
  (interactive "sPackage: ")
  (let* ((project (yc-current-project))
         (index (yc-image-index project))
         (tables (yc-image--tables project index))
         (name (gethash package (plist-get tables :resolve))))
    (yc-recipe-info (or (and name (yc-image--package-recipe tables name))
                        (yc-image--pkgdata-recipe project package)
                        (user-error "No recipe has built %s" package)))))

(defun yc-embark-image-file-visit (path)
  "Visit PATH in the root filesystem of the image."
  (interactive "sFile in the image: ")
  (let ((project (yc-current-project)))
    (yc-visit-remote project
                     (yc-image--rootfs (yc-image-index project) path))))

(defun yc-embark-frame-source (frame)
  "Visit the source line of stack FRAME (a string)."
  (interactive "sFrame: ")
  (yc-oops-goto-source (or (yc-oops-parse-frame frame)
                           (user-error "Not a stack frame: %s" frame))))

(defun yc-embark-frame-disassemble (frame)
  "Disassemble around stack FRAME (a string)."
  (interactive "sFrame: ")
  (yc-oops-disassemble (or (yc-oops-parse-frame frame)
                           (user-error "Not a stack frame: %s" frame))))

(defun yc-embark-frame-decode-region (_frame)
  "Decode every frame in the region, or in the whole buffer."
  (interactive "sFrame: ")
  (call-interactively #'yc-oops-decode-region))

(defun yc-embark-struct-layout (type)
  "Show the layout of struct TYPE from vmlinux."
  (interactive "sStruct: ")
  (yc-struct-layout type "vmlinux"))

;;;; Keymaps

(defvar-keymap yc-embark-frame-map
  :doc "Embark actions for a kernel stack frame."
  "RET" #'yc-embark-frame-source
  "s"   #'yc-embark-frame-source
  "d"   #'yc-embark-frame-disassemble
  "r"   #'yc-embark-frame-decode-region)

(defvar-keymap yc-embark-config-map
  :doc "Embark actions for a CONFIG_ name."
  "RET" #'yc-config-show
  "v"   #'yc-config-show
  "k"   #'yc-config-kconfig
  "f"   #'yc-config-fragment)

(defvar-keymap yc-embark-compatible-map
  :doc "Embark actions for a device tree compatible string."
  "RET" #'yc-compatible-driver
  "d"   #'yc-compatible-driver)

(defvar-keymap yc-embark-recipe-map
  :doc "Embark actions for a recipe."
  "RET" #'yc-recipe-visit
  "f"   #'yc-recipe-visit
  "a"   #'yc-recipe-bbappends
  "i"   #'yc-embark-recipe-info
  "v"   #'yc-embark-recipe-var
  "t"   #'yc-embark-recipe-task
  "s"   #'yc-embark-recipe-sources
  "e"   #'yc-embark-recipe-env
  "d"   #'yc-recipe-workdir
  "l"   #'yc-recipe-log)

(defvar-keymap yc-embark-variable-map
  :doc "Embark actions for a bitbake variable."
  "RET" #'yc-embark-variable-history
  "h"   #'yc-embark-variable-history
  "e"   #'yc-embark-variable-env
  "g"   #'yc-embark-layers-grep)

(defvar-keymap yc-embark-task-map
  :doc "Embark actions for a bitbake task or function."
  "RET" #'yc-embark-task-pieces
  "g"   #'yc-embark-layers-grep)

(defvar-keymap yc-embark-package-map
  :doc "Embark actions for a package of the image."
  "RET" #'yc-package-info
  "y"   #'yc-package-info
  "r"   #'yc-embark-package-recipe
  "g"   #'yc-embark-layers-grep)

(defvar-keymap yc-embark-image-file-map
  :doc "Embark actions for a file of the image."
  "RET" #'yc-whence
  "f"   #'yc-embark-image-file-visit
  "g"   #'yc-embark-layers-grep)

(defvar-keymap yc-embark-unit-map
  :doc "Embark actions for a systemd unit of the image."
  "RET" #'yc-unit
  "g"   #'yc-embark-layers-grep)

(defvar-keymap yc-embark-module-map
  :doc "Embark actions for a kernel module name."
  "RET" #'yc-disassemble-module
  "d"   #'yc-disassemble-module
  "n"   #'yc-module-info
  "s"   #'yc-nm
  "u"   #'yc-module-imports
  "r"   #'yc-module-recipe
  "a"   #'yc-module-bbappends
  "l"   #'yc-module-compile-log
  "v"   #'yc-module-check-build)

;;;; Export

(define-derived-mode yc-module-list-mode tabulated-list-mode "yc-Modules"
  "Major mode for a list of kernel modules exported from embark."
  (setq tabulated-list-format [("Module" 28 t) ("Recipe" 24 t)
                               ("Origin" 12 t) ("Object" 0 nil)])
  (tabulated-list-init-header))

(defun yc-embark-export-modules (modules)
  "Show MODULES (a list of names) in a `yc-module-list-mode' buffer."
  (let ((project (yc-current-project))
        (buffer (generate-new-buffer "*Embark Export Modules*")))
    (with-current-buffer buffer
      (yc-module-list-mode)
      (setq tabulated-list-entries
            (mapcar
             (lambda (name)
               (let ((e (yc-module project name)))
                 (list name
                       (vector name
                               (or (plist-get e :recipe) "")
                               (format "%s" (plist-get e :origin))
                               (plist-get e :path)))))
             modules))
      (tabulated-list-print))
    (pop-to-buffer-same-window buffer)))

;;;; Registration

(defun yc-embark--install ()
  "Register targets, keymaps and default actions with embark."
  ;; Ahead of the generic finders, so the more specific target wins.
  (let ((ours '(yc-embark-target-frame yc-embark-target-config
                yc-embark-target-compatible yc-embark-target-module
                yc-embark-target-unit yc-embark-target-image-file
                yc-embark-target-variable yc-embark-target-package)))
    (setq embark-target-finders
          (let ((rest (cl-set-difference embark-target-finders ours))
                head)
            ;; Keep the minibuffer and region finders in front of ours.
            (while (and rest (memq (car rest)
                                   '(embark-target-completion-list-candidate
                                     embark-target-top-minibuffer-candidate
                                     embark-target-active-region
                                     embark-target-collect-candidate)))
              (push (pop rest) head))
            (append (nreverse head) ours rest))))
  (dolist (map (list yc-embark-frame-map yc-embark-config-map
                     yc-embark-compatible-map yc-embark-module-map
                     yc-embark-recipe-map yc-embark-variable-map
                     yc-embark-task-map yc-embark-package-map
                     yc-embark-image-file-map yc-embark-unit-map))
    (set-keymap-parent map embark-general-map))
  (dolist (pair '((yc-frame . yc-embark-frame-map)
                  (yc-config . yc-embark-config-map)
                  (yc-compatible . yc-embark-compatible-map)
                  (yc-module . yc-embark-module-map)
                  (yc-recipe . yc-embark-recipe-map)
                  (yc-variable . yc-embark-variable-map)
                  (yc-task . yc-embark-task-map)
                  (yc-package . yc-embark-package-map)
                  (yc-image-file . yc-embark-image-file-map)
                  (yc-unit . yc-embark-unit-map)))
    (setf (alist-get (car pair) embark-keymap-alist) (cdr pair)))
  (dolist (pair '((yc-frame . yc-embark-frame-source)
                  (yc-config . yc-config-show)
                  (yc-compatible . yc-compatible-driver)
                  (yc-module . yc-disassemble-module)
                  (yc-recipe . yc-recipe-visit)
                  (yc-variable . yc-embark-variable-history)
                  (yc-task . yc-embark-task-pieces)
                  (yc-package . yc-package-info)
                  (yc-image-file . yc-whence)
                  (yc-unit . yc-unit)))
    (setf (alist-get (car pair) embark-default-action-overrides) (cdr pair)))
  (setf (alist-get 'yc-module embark-exporters-alist)
        #'yc-embark-export-modules)
  ;; Extra actions on C identifiers; embark's own bindings are untouched.
  (keymap-set embark-identifier-map "D" #'yc-disassemble-symbol)
  (keymap-set embark-identifier-map "X" #'yc-symbol-owner)
  (keymap-set embark-identifier-map "G" #'yc-symbol-definition)
  (keymap-set embark-identifier-map "T" #'yc-embark-struct-layout))

(when (boundp 'embark-target-finders)
  (yc-embark--install))

(provide 'yc-embark)
;;; yc-embark.el ends here
