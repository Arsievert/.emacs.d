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

;; Teaches embark about the things yocto-companion understands: stack
;; frames, CONFIG_ names, device tree compatible strings and module
;; names.  Each gets a target finder (ahead of embark's generic
;; identifier finder), an action keymap and a default action for
;; `embark-dwim'.  The completion commands tag their candidates with the
;; same categories, so the actions also work in the minibuffer and
;; `embark-export' on modules gives a list buffer.
;;
;; This file is loaded by yocto-companion.el once embark is, and
;; compiles without embark installed.

;;; Code:

(require 'yocto-companion)
(require 'yc-disasm)
(require 'yc-oops)
(require 'yc-nav)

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
              ;; "[dwc2]" in a trace.  Brackets alone are not enough: that
              ;; would claim the index of every arr[idx] in a C buffer and
              ;; the "[T123]" caller id dmesg prints.  It has to be the
              ;; module of a frame.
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

;;;; Actions that take the target as a string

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

(defun yc-embark-compatible-nodes (compatible)
  "List device tree nodes using COMPATIBLE."
  (interactive "sCompatible: ")
  (yc-driver-nodes (list compatible)
                   (yc-nav--read-dtb (yc-current-project))))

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
  "d"   #'yc-compatible-driver
  "n"   #'yc-embark-compatible-nodes)

(defvar-keymap yc-embark-module-map
  :doc "Embark actions for a kernel module name."
  "RET" #'yc-disassemble-module
  "d"   #'yc-disassemble-module
  "n"   #'yc-module-info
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
  ;; Ahead of the generic finders, so the specific reading of point wins.
  (let ((ours '(yc-embark-target-frame yc-embark-target-config
                yc-embark-target-compatible yc-embark-target-module)))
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
                     yc-embark-compatible-map yc-embark-module-map))
    (set-keymap-parent map embark-general-map))
  (dolist (pair '((yc-frame . yc-embark-frame-map)
                  (yc-config . yc-embark-config-map)
                  (yc-compatible . yc-embark-compatible-map)
                  (yc-module . yc-embark-module-map)))
    (setf (alist-get (car pair) embark-keymap-alist) (cdr pair)))
  (dolist (pair '((yc-frame . yc-embark-frame-source)
                  (yc-config . yc-config-show)
                  (yc-compatible . yc-compatible-driver)
                  (yc-module . yc-disassemble-module)))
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
