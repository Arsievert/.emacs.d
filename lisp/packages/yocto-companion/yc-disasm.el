;;; yc-disasm.el --- Disassembly for yocto-companion  -*- lexical-binding: t -*-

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

;; `objdump -dSlr' on one function of a module, an object file or
;; vmlinux, shown in an `asm-mode' buffer whose file:line annotations
;; lead back to the source.  `yc-disassemble-at-point' goes the other
;; way, from a C line to its instructions.
;;
;; Functions are selected by address range rather than
;; --disassemble=NAME: a module's init function is aliased to
;; init_module, static functions can share a name, and GCC renames
;; clones to NAME.constprop.0, all of which the symbol table handles and
;; the name match does not.

;;; Code:

(require 'yocto-companion)
(require 'asm-mode)

(defvar-local yc-disasm--context nil
  "Plist describing what this disassembly buffer shows.")

(defvar-keymap yc-disasm-mode-map
  :doc "Keymap for `yc-disasm-mode'."
  "RET" #'yc-disasm-goto-source
  "s"   #'yc-disasm-goto-source
  "o"   #'yc-disasm-goto-source-other-window
  "g"   #'yc-disasm-refresh
  "n"   #'yc-disasm-next-highlight
  "q"   #'quit-window)

(define-derived-mode yc-disasm-mode asm-mode "yc-Disasm"
  "Major mode for disassembly produced by yocto-companion.
\\{yc-disasm-mode-map}"
  (setq buffer-read-only t
        truncate-lines t)
  (setq-local tab-width 8))

(with-eval-after-load 'evil
  (when (fboundp 'evil-set-initial-state)
    (evil-set-initial-state 'yc-disasm-mode 'motion)))

(defconst yc-disasm--line-regexp
  "^\\(/?[^ \t\n:;<]+\\.[A-Za-z]+\\):\\([0-9]+\\)\\(?: (discriminator [0-9]+)\\)?$"
  "An objdump -l source annotation line.")

(defconst yc-disasm--insn-regexp "^ *\\([0-9a-f]+\\):\t"
  "An instruction line; group 1 is its address.")

(defun yc-disasm--script (project module symbol fuzzy whole)
  "Shell script that disassembles SYMBOL of MODULE (an index entry).
FUZZY also takes NAME.suffix clones.  WHOLE dumps the whole object when
no symbol matches."
  (concat
   (yc--object-preamble project module)
   (format "obj=%s\nsym=%s\nfz=%d\nwhole=%d\n"
           (yc--q (plist-get module :path)) (yc--q symbol)
           (if fuzzy 1 0) (if whole 1 0))
   "[ -f \"$obj\" ] || { echo \"@@yc-error no such file: $obj\"; exit 0; }
yc_debug \"$obj\" || echo '@@yc-nodebug'
J=; yc_rel \"$obj\" && J=1
syms=$(yc_syms \"$obj\" \"$sym\" $fz)
dump() {
  \"$OBJDUMP\" -dSlr $YC_PFX \"$@\" \"$obj\" 2>/dev/null | sed '1,/^Disassembly of section/d'
}
sample() {
  p=$(\"$ADDR2LINE\" -e \"$obj\" \"$@\" 2>/dev/null | head -1)
  yc_pfx \"${p%:*}\"
}
if [ -z \"$syms\" ]; then
  echo '@@yc-nosym'
  if [ $whole = 1 ]; then
    p=$(\"$OBJDUMP\" -dl \"$obj\" 2>/dev/null | grep -m1 '^/.*:[0-9]')
    yc_pfx \"${p%:*}\"
    echo '@@yc-whole'
    dump
  fi
  exit 0
fi
printf '%s\\n' \"$syms\" | while read -r a sec sz name; do
  echo \"@@yc-sym $name $a $sec $sz\"
  if [ $((0x$sz)) -eq 0 ]; then
    YC_PFX=; dump --disassemble=\"$name\"
  else
    end=$(printf '%x' $((0x$a + 0x$sz)))
    if [ -n \"$J\" ]; then sample -j \"$sec\" 0x$a; else sample 0x$a; fi
    dump -j \"$sec\" --start-address=0x$a --stop-address=0x$end
  fi
done
"))

(defun yc-disasm--buttonize ()
  "Make the file:line annotations in the current buffer clickable."
  (goto-char (point-min))
  (while (re-search-forward yc-disasm--line-regexp nil t)
    (make-text-button (match-beginning 1) (match-end 2)
                      'face 'yc-source-link
                      'follow-link t
                      'help-echo "RET: visit this source line"
                      'action (lambda (_) (yc-disasm-goto-source)))))

(defun yc-disasm--highlight-lines (beg end)
  (let ((ov (make-overlay beg end)))
    (overlay-put ov 'face 'yc-highlight)
    (overlay-put ov 'yc-highlight t)))

(defun yc-disasm--highlight-address (address)
  "Highlight the instruction at ADDRESS (an integer).  Return its position."
  (goto-char (point-min))
  (let (found)
    (while (and (not found) (re-search-forward yc-disasm--insn-regexp nil t))
      (when (= (string-to-number (match-string 1) 16) address)
        (setq found (line-beginning-position))
        (yc-disasm--highlight-lines found (1+ (line-end-position)))))
    found))

(defun yc-disasm--highlight-source (suffix line)
  "Highlight instructions annotated as SUFFIX:LINE.  Return first position.
SUFFIX is matched against the end of the annotated path."
  (goto-char (point-min))
  (let (first)
    (while (re-search-forward yc-disasm--line-regexp nil t)
      (when (and (= (string-to-number (match-string 2)) line)
                 (string-suffix-p suffix (match-string 1)))
        (forward-line 1)
        (let ((beg (point)))
          ;; The block runs until the next annotation or function label.
          (while (and (not (eobp))
                      (not (looking-at yc-disasm--line-regexp))
                      (not (looking-at "^[0-9a-f]+ <.*>:$\\|^@@\\|^$")))
            (forward-line 1))
          (when (> (point) beg)
            (unless first (setq first beg))
            (yc-disasm--highlight-lines beg (point))))))
    first))

(defun yc-disasm--render (project module symbol output context)
  "Show disassembly OUTPUT for SYMBOL of MODULE and apply CONTEXT."
  (let* ((error-text (yc--marker output "error"))
         (nodebug (yc--marker output "nodebug"))
         (nosym (yc--marker output "nosym"))
         (whole (yc--marker output "whole"))
         (name (plist-get module :name))
         (buffer (get-buffer-create (format "*yc-disasm: %s:%s*" name symbol)))
         symbols position)
    (when error-text (user-error "yocto-companion: %s" error-text))
    (when (and nosym (not whole))
      (user-error "No function %s in %s" symbol name))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (remove-overlays)
        (erase-buffer)
        (insert output)
        ;; Turn the script's markers into asm comments.
        (goto-char (point-min))
        (while (re-search-forward "^@@yc-\\([a-z]+\\)\\(?: \\(.*\\)\\)?\n" nil t)
          (let ((tag (match-string 1)) (rest (match-string 2)))
            (replace-match
             (save-match-data
               (pcase tag
                 ("sym"
                  (let ((f (split-string rest " ")))
                    (push (cons (nth 0 f) (string-to-number (nth 1 f) 16))
                          symbols)
                    (format "\n; %s  [%s, 0x%x bytes]\n" (nth 0 f) (nth 2 f)
                            (string-to-number (nth 3 f) 16))))
                 (_ "")))
             t t)))
        (goto-char (point-min))
        (insert (format "; %s  %s  (%s)\n; %s\n"
                        name symbol project (plist-get module :path))
                (if nodebug
                    (concat "; " (yc--no-debug-info-message project name) "\n")
                  "")
                (if whole
                    (format "; no symbol for %s (inlined?): whole object shown\n"
                            symbol)
                  ""))
        (yc-disasm-mode)
        (setq yc-disasm--context
              (append (list :project project :module module :symbol symbol)
                      context))
        (yc-disasm--buttonize)
        (let ((offset (plist-get context :offset))
              (src (plist-get context :source)))
          (cond (offset
                 ;; Pick the clone whose range holds the offset; the first
                 ;; one is right in all but pathological cases.
                 (dolist (s (reverse symbols))
                   (unless position
                     (setq position
                           (yc-disasm--highlight-address (+ (cdr s) offset))))))
                (src
                 (setq position
                       (yc-disasm--highlight-source (car src) (cdr src))))))
        (goto-char (or position (point-min)))
        (set-buffer-modified-p nil)))
    (pop-to-buffer buffer)
    (when position
      (goto-char position)
      (recenter))
    (cond ((and (plist-get context :source) nodebug)
           (message "%s" (yc--no-debug-info-message project name)))
          ((and (plist-get context :source) (not position))
           (message "No instructions are attributed to that line \
(optimised away or folded into another line)"))
          ((and (plist-get context :offset) (not position))
           (message "Offset +0x%x is outside %s" (plist-get context :offset)
                    symbol)))
    buffer))

(defun yc-disasm--run (project module symbol &rest context)
  "Disassemble SYMBOL of MODULE asynchronously and show the result.
CONTEXT is a plist: :offset N highlights the instruction at SYMBOL+N,
:source (SUFFIX . LINE) the instructions for a source line, :fuzzy also
takes NAME.suffix clones, :whole falls back to the whole object."
  (message "Disassembling %s in %s..." symbol (plist-get module :name))
  (yc--async
   project
   (yc-disasm--script project module symbol
                      (plist-get context :fuzzy) (plist-get context :whole))
   (lambda (_rc output)
     (message nil)
     (yc-disasm--render project module symbol output context))))

;;;; Symbol picker

(defvar yc-symbol-history nil)

(defun yc-disasm--symbols (project module)
  "Function symbols of MODULE, fetched with nm once per session."
  (let ((key (list (yc-project-root project) 'nm (plist-get module :path))))
    (or (gethash key yc--memory)
        (let* ((out (cdr (yc--call
                          project
                          (format "%s --defined-only %s 2>/dev/null"
                                  (yc--q (yc-tool project "nm"))
                                  (yc--q (plist-get module :path))))))
               (symbols (yc--parse-nm out)))
          (puthash key symbols yc--memory)))))

(defun yc--parse-nm (output)
  "Return the text (function) symbol names in nm OUTPUT."
  (let (result)
    (dolist (line (split-string output "\n" t))
      (when (string-match "\\`[0-9a-f]+ [tTwW] \\([^ $]+\\)\\'" line)
        (push (match-string 1 line) result)))
    (delete-dups (nreverse result))))

(defun yc-read-symbol (project module &optional default)
  "Read a function symbol of MODULE (an index entry) for PROJECT."
  (if (eq (plist-get module :origin) 'vmlinux)
      ;; vmlinux has six figures of symbols; do not ship them over.
      (read-string (format-prompt "Kernel function" default)
                   nil 'yc-symbol-history default)
    (let ((symbols (yc-disasm--symbols project module)))
      (unless symbols
        (user-error "No function symbols in %s" (plist-get module :name)))
      (completing-read
       (format-prompt "Function" (and (member default symbols) default))
       symbols nil t nil 'yc-symbol-history
       (and (member default symbols) default)))))

;;;; Commands

;;;###autoload
(defun yc-disassemble (module symbol &optional project)
  "Disassemble function SYMBOL of MODULE (a name, or \"vmlinux\")."
  (interactive
   (let* ((project (yc-current-project))
          (name (yc-read-module project "Disassemble in" t))
          (entry (yc-module project name)))
     (list name (yc-read-symbol project entry (thing-at-point 'symbol t))
           project)))
  (let ((project (or project (yc-current-project))))
    (yc-disasm--run project (yc-module project module) symbol)))

;;;###autoload
(defun yc-disassemble-module (module)
  "Pick a function of MODULE and disassemble it."
  (interactive (list (yc-read-module (yc-current-project) "Disassemble in" t)))
  (let ((project (yc-current-project)))
    (yc-disassemble module
                    (yc-read-symbol project (yc-module project module))
                    project)))

(defun yc-disasm--object-for (project file)
  "Return a pseudo module entry for the object built from source FILE."
  (let* ((path (yc--local file))
         (ksrc (file-name-as-directory (yc-kernel-source project)))
         (object (concat (file-name-sans-extension path) ".o")))
    (if (string-prefix-p ksrc path)
        (list :name (file-name-nondirectory object) :origin 'in-tree
              :path (concat (file-name-as-directory (yc-kernel-build project))
                            (substring object (length ksrc))))
      ;; Out-of-tree: kbuild puts the object next to the source.  Borrow
      ;; the owning module's entry so its path rewrites apply.
      (let ((owner (cl-find-if
                    (lambda (e)
                      (and (eq (plist-get e :origin) 'out-of-tree)
                           (string-prefix-p
                            (file-name-directory (plist-get e :path)) path)))
                    (yc-modules project))))
        (list :name (file-name-nondirectory object) :origin 'out-of-tree
              :recipe (plist-get owner :recipe)
              :path object)))))

(defun yc-disasm--function-at-point ()
  "Name of the C function around point, assuming kernel brace style.
cc-mode's own guess trips over macros such as noinline and __init."
  (save-excursion
    (let ((pos (point)) brace start names)
      (end-of-line)
      (when (and (re-search-backward "^{" nil t)
                 (setq brace (point))
                 (ignore-errors (forward-sexp) (>= (point) pos)))
        (goto-char brace)
        (setq start (if (re-search-backward "^[ \t]*$\\|[;}]" nil t)
                        (match-end 0)
                      (point-min)))
        (goto-char start)
        (while (re-search-forward "\\_<\\([A-Za-z_][A-Za-z0-9_]*\\)[ \t\n]*("
                                  brace t)
          (when (zerop (car (save-excursion
                              (save-match-data
                                (parse-partial-sexp start
                                                    (match-beginning 0))))))
            (push (match-string-no-properties 1) names)))
        ;; The last name outside parentheses is the function, unless it
        ;; is a trailing annotation such as __releases(lock).
        (or (cl-find-if-not (lambda (n) (string-prefix-p "__" n)) names)
            (car names))))))

;;;###autoload
(defun yc-disassemble-at-point ()
  "Show the disassembly of the function at point, highlighting this line."
  (interactive)
  (unless buffer-file-name
    (user-error "This buffer is not visiting a source file"))
  (let* ((project (yc-current-project))
         (function (or (yc-disasm--function-at-point)
                       (add-log-current-defun)
                       (user-error "Point is not inside a function")))
         (module (yc-disasm--object-for project buffer-file-name))
         (ksrc (file-name-as-directory (yc-kernel-source project)))
         (path (yc--local buffer-file-name))
         (suffix (if (string-prefix-p ksrc path)
                     (concat "/" (substring path (length ksrc)))
                   (concat "/" (file-name-nondirectory path)))))
    (yc-disasm--run project module function
                    :fuzzy t :whole t
                    :source (cons suffix (line-number-at-pos nil t)))))

;;;###autoload
(defun yc-disassemble-symbol (symbol)
  "Disassemble SYMBOL in whichever module exports it, or in vmlinux."
  (interactive (list (or (thing-at-point 'symbol t)
                         (read-string "Function: "))))
  (let* ((project (yc-current-project))
         (owner (and (fboundp 'yc-symbol-module)
                     (yc-symbol-module project symbol)))
         (module (if (and owner (not (equal owner "vmlinux")))
                     (file-name-nondirectory owner)
                   "vmlinux")))
    (yc-disassemble module symbol project)))

(defun yc-disasm--annotation-before-point ()
  "Return (PATH . LINE) of the annotation governing point."
  (save-excursion
    (end-of-line)
    (when (re-search-backward yc-disasm--line-regexp nil t)
      (cons (match-string-no-properties 1)
            (string-to-number (match-string 2))))))

(defun yc-disasm-goto-source (&optional other-window)
  "Visit the source line for the instruction at point.
With OTHER-WINDOW, use another window."
  (interactive "P")
  (let ((where (yc-disasm--annotation-before-point))
        (ctx yc-disasm--context))
    (unless where
      (user-error "%s" (yc--no-debug-info-message
                        (plist-get ctx :project) "This code")))
    (yc-visit (plist-get ctx :project) (car where) (cdr where)
              (plist-get ctx :module) other-window)))

(defun yc-disasm-goto-source-other-window ()
  "Visit the source line for the instruction at point in another window."
  (interactive)
  (yc-disasm-goto-source t))

(defun yc-disasm-refresh ()
  "Disassemble again, for example after a rebuild."
  (interactive)
  (let ((ctx yc-disasm--context))
    (apply #'yc-disasm--run (plist-get ctx :project) (plist-get ctx :module)
           (plist-get ctx :symbol)
           (cl-loop for (k v) on ctx by #'cddr
                    unless (memq k '(:project :module :symbol))
                    append (list k v)))))

(defun yc-disasm-next-highlight ()
  "Move to the next highlighted block."
  (interactive)
  (let ((pos (cl-loop for ov in (overlays-in (1+ (line-end-position))
                                             (point-max))
                      when (overlay-get ov 'yc-highlight)
                      minimize (overlay-start ov))))
    (if pos (goto-char pos) (message "No more highlighted instructions"))))

(provide 'yc-disasm)
;;; yc-disasm.el ends here
