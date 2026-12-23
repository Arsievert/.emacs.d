;;; yc-nm.el --- Symbol tables for yocto-companion  -*- lexical-binding: t -*-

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

;; Runs the cross `nm -n -S' on a module or vmlinux and lists the
;; symbols in a table: address, size, type letter and name.  The table
;; sorts by any column, so the largest functions and objects are one
;; key away.  From a row, a function goes to its disassembly and an
;; undefined symbol to the module that exports it.
;;
;; A regexp limits the list to matching names.  It is applied on the
;; remote side, so only the matching lines of vmlinux's table are
;; transferred.
;;
;; `yc-module-imports' lists the symbols a module uses: its undefined
;; symbols, each looked up in the index of Module.symvers for the
;; object that exports it and the kind of export (EXPORT_SYMBOL or
;; EXPORT_SYMBOL_GPL).  GPL-only symbols are marked when the module's
;; own license does not allow it to use them.

;;; Code:

(require 'yocto-companion)
(require 'yc-nav)

(declare-function yc-disassemble "yc-disasm")
(declare-function yc-disassemble-symbol "yc-disasm")

(defvar-local yc-nm--context nil
  "Plist describing what this symbol table shows.
Its keys are :project, :module (a name) and :regexp.")

(defvar yc-nm-regexp-history nil)

;;;; Parsing

(defconst yc-nm--line-regexp
  "\\`\\(?:\\([0-9a-f]+\\)\\(?: \\([0-9a-f]\\{8,\\}\\)\\)?\\)? +\
\\([A-Za-z?]\\) \\([^ \t]+\\)\\'"
  "A line of nm -S output: address, size, type letter and name.
An undefined symbol has no address; a symbol without a size has none.")

(defun yc-nm--parse (output)
  "Return the symbols in nm -S OUTPUT, in order.
Each is (NAME TYPE ADDRESS SIZE): TYPE is the type letter as a string,
ADDRESS and SIZE are numbers, or nil where nm prints none."
  (let (result)
    (dolist (line (split-string output "\n" t))
      (when (string-match yc-nm--line-regexp line)
        (let ((address (match-string 1 line))
              (size (match-string 2 line)))
          (push (list (match-string 4 line)
                      (match-string 3 line)
                      (and address (string-to-number address 16))
                      (and size (string-to-number size 16)))
                result))))
    (nreverse result)))

(defconst yc-nm--types
  '((?a . "absolute value")
    (?b . "uninitialised data (.bss)")
    (?c . "common")
    (?d . "initialised data")
    (?g . "initialised data for small objects")
    (?i . "indirect function")
    (?n . "read-only, neither code nor data")
    (?p . "stack unwind section")
    (?r . "read-only data")
    (?s . "uninitialised data for small objects")
    (?t . "code (.text)")
    (?v . "weak object")
    (?w . "weak"))
  "Meaning of each nm type letter, keyed by the lower-case letter.")

(defun yc-nm--describe-type (type)
  "Describe nm TYPE, a one-letter string."
  (let* ((char (aref type 0))
         (text (cdr (assq (downcase char) yc-nm--types))))
    (cond ((eq char ?U) "undefined: defined in another object")
          ((eq char ?u) "unique global")
          ((eq char ?N) "debugging symbol")
          ((null text) "unknown type")
          ((memq (downcase char) '(?v ?w)) text)
          ((eq char (upcase char)) (concat text ", global"))
          (t (concat text ", local")))))

(defun yc-nm--function-p (symbol)
  "Non-nil if SYMBOL, an element of `yc-nm--parse', is code."
  (member (nth 1 symbol) '("t" "T" "w" "W")))

;;;; The table

(defun yc-nm--by-address (a b)
  (< (or (nth 2 (car a)) -1) (or (nth 2 (car b)) -1)))

(defun yc-nm--by-size (a b)
  (< (or (nth 3 (car a)) -1) (or (nth 3 (car b)) -1)))

(defvar-keymap yc-nm-mode-map
  :doc "Keymap for `yc-nm-mode'."
  "RET" #'yc-nm-visit
  "d"   #'yc-nm-disassemble
  "x"   #'yc-nm-owner
  "u"   #'yc-nm-imports
  "f"   #'yc-nm-filter
  "g"   #'yc-nm-refresh)

(define-derived-mode yc-nm-mode tabulated-list-mode "yc-nm"
  "Major mode for a symbol table produced by yocto-companion.
\\{yc-nm-mode-map}"
  (setq tabulated-list-format
        [("Address" 16 yc-nm--by-address)
         ("Size" 10 yc-nm--by-size :right-align t)
         ("T" 1 t)
         ("Symbol" 0 t)]
        tabulated-list-padding 1)
  (tabulated-list-init-header))

(with-eval-after-load 'evil
  (when (fboundp 'evil-set-initial-state)
    (evil-set-initial-state 'yc-nm-mode 'motion))
  ;; Evil's keys take priority over the mode's, so bind the mode's keys
  ;; in evil too.  g keeps its evil meaning (gg): refresh is gr.
  (when (fboundp 'evil-define-key*)
    (evil-define-key* '(motion normal) yc-nm-mode-map
      (kbd "RET") #'yc-nm-visit
      "d" #'yc-nm-disassemble
      "x" #'yc-nm-owner
      "u" #'yc-nm-imports
      "f" #'yc-nm-filter
      "gr" #'yc-nm-refresh
      "q" #'quit-window)))

(defun yc-nm--entry (symbol width)
  "Return the table entry for SYMBOL, with addresses WIDTH digits wide."
  (pcase-let ((`(,name ,type ,address ,size) symbol))
    (list symbol
          (vector (if address (format (format "%%0%dx" width) address) "")
                  (if size (format "0x%x" size) "")
                  (propertize type 'help-echo (yc-nm--describe-type type))
                  (cond ((equal type "U") (propertize name 'face 'shadow))
                        ((yc-nm--function-p symbol)
                         (propertize name 'face 'font-lock-function-name-face))
                        (t name))))))

(defun yc-nm--script (project module regexp)
  "Shell text that prints the symbol table of MODULE, an index entry.
REGEXP, if non-nil, keeps the symbols whose name matches it."
  (let ((nm (format "%s -n -S %s"
                    (yc--q (yc-tool project "nm"))
                    (yc--q (plist-get module :path)))))
    (if regexp
        ;; What nm reports on stderr goes around the filter.
        (format "{ %s 2>&3 | YC_RE=%s awk '$NF ~ ENVIRON[\"YC_RE\"]'; } 3>&1"
                nm (yc--q regexp))
      (concat nm " 2>&1"))))

(defun yc-nm--render (project module regexp output)
  "Show nm OUTPUT for MODULE, an index entry, limited to REGEXP."
  (let ((symbols (yc-nm--parse output))
        (name (plist-get module :name)))
    (unless symbols
      (user-error "%s"
                  (cond ((not (string-blank-p output)) (string-trim output))
                        (regexp (format "No symbol of %s matches %s"
                                        name regexp))
                        (t (format "No symbols in %s" name)))))
    (let ((buffer (get-buffer-create (format "*yc-nm %s*" name)))
          (width (if (cl-some (lambda (s) (> (or (nth 2 s) 0) #xffffffff))
                              symbols)
                     16 8)))
      (with-current-buffer buffer
        (yc-nm-mode)
        (setq yc-nm--context
              (list :project project :module name :regexp regexp))
        (setq mode-line-process
              (concat " " name (and regexp (format " /%s/" regexp))))
        (setq tabulated-list-entries
              (mapcar (lambda (s) (yc-nm--entry s width)) symbols))
        (tabulated-list-print))
      (pop-to-buffer-same-window buffer)
      (message "%d symbols" (length symbols))
      buffer)))

(defun yc-nm--run (project module regexp)
  "List the symbols of MODULE, an index entry, asynchronously."
  (message "Reading the symbols of %s..." (plist-get module :name))
  (yc--async
   project
   (yc-nm--script project module regexp)
   (lambda (_rc output)
     (message nil)
     (yc-nm--render project module regexp output))))

(defun yc-nm--read-regexp (module &optional default)
  "Read a regexp for the symbol names of MODULE, a name.
Return nil for an empty answer, which stands for every symbol."
  (let ((regexp (read-string
                 (format-prompt "Symbols of %s matching (awk regexp)" default
                                module)
                 nil 'yc-nm-regexp-history default)))
    (cond ((not (string-empty-p regexp)) regexp)
          ((equal module "vmlinux")
           (user-error "The whole table of vmlinux is too large to list; \
give a regexp"))
          (t nil))))

;;;; Commands

;;;###autoload
(defun yc-nm (module &optional regexp project)
  "List the symbols of MODULE (a name, or \"vmlinux\") with nm.
REGEXP, in awk syntax, keeps the symbols whose name matches it.
Interactively it is read with a prefix argument, and always for
vmlinux."
  (interactive
   (let* ((project (yc-current-project))
          (name (yc-read-module project "Symbols of" t)))
     (list name
           (and (or current-prefix-arg (equal name "vmlinux"))
                (yc-nm--read-regexp name))
           project)))
  (let ((project (or project (yc-current-project))))
    (when (and (equal module "vmlinux") (not regexp))
      (setq regexp (yc-nm--read-regexp module)))
    (yc-nm--run project (yc-module project module) regexp)))

(defun yc-nm--symbol-at-point ()
  (or (tabulated-list-get-id)
      (user-error "No symbol on this line")))

(defun yc-nm-disassemble ()
  "Disassemble the function on this line."
  (interactive)
  (let ((symbol (yc-nm--symbol-at-point)))
    (unless (yc-nm--function-p symbol)
      (user-error "%s is not a function: %s" (car symbol)
                  (yc-nm--describe-type (nth 1 symbol))))
    (yc-disassemble (plist-get yc-nm--context :module) (car symbol)
                    (plist-get yc-nm--context :project))))

(defun yc-nm-owner ()
  "Say which module exports the symbol on this line."
  (interactive)
  (yc-symbol-owner (car (yc-nm--symbol-at-point))))

(defun yc-nm-visit ()
  "Act on the symbol on this line.
Disassemble a function, name the exporter of an undefined symbol, and
describe the type of anything else."
  (interactive)
  (let ((symbol (yc-nm--symbol-at-point)))
    (cond ((yc-nm--function-p symbol) (yc-nm-disassemble))
          ((equal (nth 1 symbol) "U") (yc-nm-owner))
          (t (message "%s: %s" (car symbol)
                      (yc-nm--describe-type (nth 1 symbol)))))))

(defun yc-nm-filter (regexp)
  "List the symbols again, limited to names matching REGEXP.
An empty REGEXP lists every symbol."
  (interactive
   (list (yc-nm--read-regexp (plist-get yc-nm--context :module))))
  (let ((ctx yc-nm--context))
    (yc-nm (plist-get ctx :module) regexp (plist-get ctx :project))))

(defun yc-nm-refresh ()
  "Read the symbols again, for example after a rebuild."
  (interactive)
  (let ((ctx yc-nm--context))
    (yc-nm (plist-get ctx :module) (plist-get ctx :regexp)
           (plist-get ctx :project))))

(defun yc-nm-imports ()
  "List the symbols this table's module uses and how each is exported."
  (interactive)
  (yc-module-imports (plist-get yc-nm--context :module)
                     (plist-get yc-nm--context :project)))

;;;; Imports: the symbols a module uses

(defvar-local yc-imports--context nil
  "Plist describing what this list of imports shows.
Its keys are :project and :module (a name).")

(defconst yc-imports--gpl-licenses
  '("GPL" "GPL v2" "GPL and additional rights"
    "Dual BSD/GPL" "Dual MIT/GPL" "Dual MPL/GPL")
  "MODULE_LICENSE values the kernel lets use EXPORT_SYMBOL_GPL symbols.")

(defun yc-imports--resolve (symbols table)
  "Return the undefined SYMBOLS with their exports looked up in TABLE.
SYMBOLS is the result of `yc-nm--parse'.  TABLE maps a symbol name to
its Module.symvers entry (NAME OWNER EXPORT).  Each element returned is
(NAME EXPORT OWNER); EXPORT and OWNER are nil for a symbol that
Module.symvers does not list."
  (let (result)
    (dolist (symbol symbols)
      (unless (nth 2 symbol)
        (let ((entry (gethash (car symbol) table)))
          (push (list (car symbol) (nth 2 entry) (nth 1 entry)) result))))
    (nreverse result)))

(defun yc-imports--gpl-only-p (export)
  "Non-nil if EXPORT, a Module.symvers export type, is GPL-only."
  (and export (string-match-p "_GPL" export)))

(defun yc-imports--summary (name license imports)
  "Describe IMPORTS of module NAME, which declares LICENSE, in one line."
  (let (counts)
    (dolist (import imports)
      (cl-incf (alist-get (or (nth 1 import) "not exported") counts
                          0 nil #'equal)))
    (format "%s (license %s) uses %d symbols: %s"
            name (or license "unknown") (length imports)
            (mapconcat (lambda (c) (format "%d %s" (cdr c) (car c)))
                       (sort counts (lambda (a b) (string< (car a) (car b))))
                       ", "))))

(defvar-keymap yc-imports-mode-map
  :doc "Keymap for `yc-imports-mode'."
  "RET" #'yc-imports-definition
  "d"   #'yc-imports-disassemble
  "g"   #'yc-imports-refresh)

(define-derived-mode yc-imports-mode tabulated-list-mode "yc-Imports"
  "Major mode for the list of symbols a module uses.
\\{yc-imports-mode-map}"
  (setq tabulated-list-format
        [("Symbol" 36 t)
         ("Export" 20 t)
         ("Exported by" 0 t)]
        tabulated-list-padding 1)
  (tabulated-list-init-header))

(with-eval-after-load 'evil
  (when (fboundp 'evil-set-initial-state)
    (evil-set-initial-state 'yc-imports-mode 'motion))
  (when (fboundp 'evil-define-key*)
    (evil-define-key* '(motion normal) yc-imports-mode-map
      (kbd "RET") #'yc-imports-definition
      "d" #'yc-imports-disassemble
      "gr" #'yc-imports-refresh
      "q" #'quit-window)))

(defun yc-imports--render (project module license output)
  "Show the imports in nm -u OUTPUT of MODULE, an index entry.
LICENSE is the module's MODULE_LICENSE, or nil if it declares none."
  (let* ((name (plist-get module :name))
         (symbols (yc-nm--parse output))
         (imports (yc-imports--resolve symbols (yc--symvers-table project)))
         (restricted (not (member license yc-imports--gpl-licenses))))
    (unless imports
      (user-error "%s" (if (or symbols (string-blank-p output))
                           (format "%s uses no symbol of another object" name)
                         (string-trim output))))
    (let ((buffer (get-buffer-create (format "*yc-imports %s*" name))))
      (with-current-buffer buffer
        (yc-imports-mode)
        (setq yc-imports--context (list :project project :module name))
        (setq mode-line-process
              (format " %s (%s)" name (or license "no license")))
        (setq tabulated-list-entries
              (mapcar
               (pcase-lambda ((and import `(,symbol ,export ,owner)))
                 (list import
                       (vector
                        symbol
                        (cond ((null export)
                               (propertize "not exported" 'face 'warning))
                              ((and restricted
                                    (yc-imports--gpl-only-p export))
                               (propertize
                                export 'face 'error
                                'help-echo
                                (format "License \"%s\" may not use a \
GPL-only symbol" (or license "unknown"))))
                              (t export))
                        (or owner ""))))
               imports))
        (tabulated-list-print))
      (pop-to-buffer-same-window buffer)
      (message "%s" (yc-imports--summary name license imports))
      buffer)))

;;;###autoload
(defun yc-module-imports (module &optional project)
  "List the symbols MODULE uses from the kernel and from other modules.
Each undefined symbol of the module is shown with the kind of export
\(EXPORT_SYMBOL, EXPORT_SYMBOL_GPL) and the object that exports it,
both taken from Module.symvers."
  (interactive
   (let ((project (yc-current-project)))
     (list (yc-read-module project "Symbols used by") project)))
  (let* ((project (or project (yc-current-project)))
         (entry (yc-module project module)))
    (message "Reading the symbols %s uses..." (plist-get entry :name))
    (yc--async
     project
     (format "%s -u %s 2>&1"
             (yc--q (yc-tool project "nm"))
             (yc--q (plist-get entry :path)))
     (lambda (_rc output)
       (yc-imports--render
        project entry
        (cdr (assoc "license" (yc-module-modinfo project entry)))
        output)))))

(defun yc-imports--symbol-at-point ()
  (or (car (tabulated-list-get-id))
      (user-error "No symbol on this line")))

(defun yc-imports-definition ()
  "Visit the definition of the symbol on this line."
  (interactive)
  (yc-symbol-definition (yc-imports--symbol-at-point)))

(defun yc-imports-disassemble ()
  "Disassemble the symbol on this line in the object that exports it."
  (interactive)
  (yc-disassemble-symbol (yc-imports--symbol-at-point)))

(defun yc-imports-refresh ()
  "Read the imports again, for example after a rebuild."
  (interactive)
  (yc-module-imports (plist-get yc-imports--context :module)
                     (plist-get yc-imports--context :project)))

(provide 'yc-nm)
;;; yc-nm.el ends here
