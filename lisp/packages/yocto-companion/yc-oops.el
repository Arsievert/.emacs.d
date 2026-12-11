;;; yc-oops.el --- Oops and stack trace decoding for yocto-companion  -*- lexical-binding: t -*-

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

;; Resolve stack frames of the form `func+0x4c/0x120 [mod]' against the
;; unstripped objects of the current project.  `yc-oops-mode' makes the
;; frames in any buffer (serial console, vterm, a pasted log) actionable,
;; and `yc-oops-decode-region' annotates a whole backtrace.
;;
;; The resolver looks the symbol up in the object's own symbol table and
;; hands symbol address + offset to addr2line, which is what the
;; kernel's scripts/faddr2line does, minus its bash and awk dependencies
;; and with the address kept so the instruction can be highlighted.

;;; Code:

(require 'yocto-companion)

(defconst yc-oops-frame-regexp
  (concat "\\_<\\([A-Za-z_][A-Za-z0-9_.$]*\\)"
          "\\+\\(0x[0-9a-fA-F]+\\)"
          "/\\(0x[0-9a-fA-F]+\\)"
          "\\(?: \\[\\([A-Za-z0-9_-]+\\)\\(?: [^]\n]*\\)?\\]\\)?")
  "Matches `symbol+0xOFFSET/0xLENGTH [module]'; the module is optional.")

(defun yc-oops--frame-from-match (&optional string)
  (list :symbol (match-string-no-properties 1 string)
        :offset (string-to-number (substring (match-string 2 string) 2) 16)
        :length (string-to-number (substring (match-string 3 string) 2) 16)
        :module (match-string-no-properties 4 string)
        :text (match-string-no-properties 0 string)))

(defun yc-oops-parse-frame (string)
  "Parse the first stack frame in STRING, or return nil."
  (when (string-match yc-oops-frame-regexp string)
    (yc-oops--frame-from-match string)))

(defun yc-oops-frame-bounds ()
  "Return (BEG . END) of the stack frame at point, or nil."
  (save-excursion
    (let ((pos (point))
          (eol (line-end-position))
          found)
      (beginning-of-line)
      (while (and (not found) (re-search-forward yc-oops-frame-regexp eol t))
        (when (<= (match-beginning 0) pos (match-end 0))
          (setq found (cons (match-beginning 0) (match-end 0)))))
      found)))

(defun yc-oops-frame-at-point ()
  "Return the stack frame at point as a plist, or nil."
  (let ((bounds (yc-oops-frame-bounds)))
    (when bounds
      (yc-oops-parse-frame
       (buffer-substring-no-properties (car bounds) (cdr bounds))))))

(defun yc-oops--read-frame ()
  (or (yc-oops-frame-at-point)
      (yc-oops-parse-frame (read-string "Frame (func+0xOFF/0xLEN [mod]): "))
      (user-error "Not a stack frame")))

(defun yc-oops--frame-module (project frame)
  "Module index entry FRAME refers to; vmlinux when it names no module."
  (yc-module project (or (plist-get frame :module) "vmlinux")))

;;;; Resolver

(defun yc-oops--script (project frames)
  "Shell script resolving FRAMES, a list of (FRAME . MODULE-ENTRY)."
  (concat
   (yc--object-preamble project)
   ;; yc_frame IDX OBJ SYMBOL OFFSET LENGTH MODINFO
   "yc_frame() {
  if [ ! -f \"$2\" ]; then echo \"@@yc-frame $1 noobj\"; return; fi
  pick=
  while read -r a sec sz name; do
    [ -z \"$a\" ] && continue
    [ -z \"$pick\" ] && pick=\"$a $sec $sz $name\"
    if [ $((0x$sz)) -eq $(($5)) ]; then pick=\"$a $sec $sz $name\"; break; fi
  done <<EOF
$(yc_syms \"$2\" \"$3\" 0)
EOF
  if [ -z \"$pick\" ]; then echo \"@@yc-frame $1 nosym\"; return; fi
  set -- \"$1\" \"$2\" \"$3\" \"$4\" \"$5\" \"$6\" $pick
  tgt=$(printf '%x' $((0x$7 + $4)))
  echo \"@@yc-frame $1 ok ${10} $7 $8 $9 $tgt\"
  yc_debug \"$2\" || echo \"@@yc-nodebug $1\"
  if yc_rel \"$2\"; then
    \"$ADDR2LINE\" -fipe \"$2\" -j \"$8\" 0x$tgt 2>/dev/null
  else
    \"$ADDR2LINE\" -fipe \"$2\" 0x$tgt 2>/dev/null
  fi | sed \"s/^/@@yc-loc $1 /\"
  if [ \"$6\" = 1 ]; then
    \"$READELF\" -p .modinfo \"$2\" 2>/dev/null \
      | sed -n \"s/^.*\\] *\\(vermagic\\|srcversion\\)=/@@yc-modinfo $1 \\1=/p\"
  fi
}
"
   (let ((i -1) seen)
     (mapconcat
      (lambda (pair)
        (let* ((frame (car pair))
               (module (cdr pair))
               (path (plist-get module :path))
               ;; .modinfo is only worth fetching once per module.
               (modinfo (and (not (eq (plist-get module :origin) 'vmlinux))
                             (not (member path seen)))))
          (push path seen)
          (format "yc_frame %d %s %s %d %d %d\n"
                  (cl-incf i) (yc--q path) (yc--q (plist-get frame :symbol))
                  (plist-get frame :offset) (plist-get frame :length)
                  (if modinfo 1 0))))
      frames ""))))

(defun yc-oops--parse-locations (lines)
  "Parse addr2line -fip LINES into a list of (FUNCTION FILE LINE)."
  (let (result)
    (dolist (line lines)
      (when (string-match
             "\\`\\(?: *(inlined by) \\)?\\(.+?\\) at \\(.+?\\):\\([0-9?]+\\)"
             line)
        (let ((file (match-string 2 line))
              (n (string-to-number (match-string 3 line))))
          (unless (or (string-prefix-p "?" file) (zerop n))
            (push (list (match-string 1 line) file n) result)))))
    (nreverse result)))

(defun yc-oops--parse-output (output count)
  "Parse resolver OUTPUT for COUNT frames into a vector of plists."
  (let ((results (make-vector count nil)))
    (dolist (line (split-string output "\n" t))
      (when (string-match "\\`@@yc-\\([a-z]+\\) \\([0-9]+\\)\\(?: \\(.*\\)\\)?\\'"
                          line)
        (let* ((tag (match-string 1 line))
               (i (string-to-number (match-string 2 line)))
               (rest (or (match-string 3 line) ""))
               (r (and (< i count) (aref results i))))
          (when (< i count)
            (pcase tag
              ("frame"
               (let ((f (split-string rest " ")))
                 (setq r (if (equal (car f) "ok")
                             (list :status 'ok
                                   :symbol (nth 1 f)
                                   :start (string-to-number (nth 2 f) 16)
                                   :section (nth 3 f)
                                   :size (string-to-number (nth 4 f) 16)
                                   :address (string-to-number (nth 5 f) 16))
                           (list :status (intern (car f)))))))
              ("nodebug" (setq r (plist-put r :nodebug t)))
              ("loc" (setq r (plist-put r :raw (append (plist-get r :raw)
                                                       (list rest)))))
              ("modinfo"
               (when (string-match "\\`\\([a-z]+\\)=\\(.*\\)\\'" rest)
                 (setq r (plist-put r (intern (concat ":" (match-string 1 rest)))
                                    (string-trim (match-string 2 rest)))))))
            (aset results i r)))))
    (dotimes (i count)
      (let ((r (aref results i)))
        (when r
          (aset results i
                (plist-put r :locations
                           (yc-oops--parse-locations (plist-get r :raw)))))))
    results))

(defun yc-oops-resolve (project frame)
  "Resolve FRAME against PROJECT with one remote command.
Return a plist with :status, :address, :locations ((FUNC FILE LINE)...),
:nodebug, and for modules :vermagic and :srcversion."
  (let* ((module (yc-oops--frame-module project frame))
         (out (cdr (yc--call project
                             (yc-oops--script project
                                              (list (cons frame module))))))
         (result (aref (yc-oops--parse-output out 1) 0)))
    (pcase (plist-get result :status)
      ('ok (plist-put result :module module))
      ('noobj (user-error "%s is missing; rebuild or `yc-refresh'"
                          (plist-get module :path)))
      ('nosym (user-error "No function %s in %s: the build does not match \
this trace" (plist-get frame :symbol) (plist-get module :name)))
      (_ (error "yocto-companion: unexpected resolver output: %s" out)))))

;;;; Build match

(defun yc-oops-kernel-release (text)
  "Extract the running kernel release from oops TEXT, or nil."
  (when (string-match
         "\\(?:Not tainted\\|Tainted:[^\n]*?\\) \\([0-9]+\\.[0-9]+\\.[0-9]+[^ \n]*\\)"
         text)
    (match-string 1 text)))

(defun yc-oops--mismatch (project release result)
  "Return a warning if RELEASE does not match what RESULT was built for."
  (when release
    (let* ((module (plist-get result :module))
           (vermagic (plist-get result :vermagic))
           (built (if vermagic
                      (car (split-string vermagic " "))
                    (yc-var project "KERNEL_VERSION"))))
      (when (and built (not (equal built release)))
        (format "%s was built for %s but the trace is from %s: decoded lines \
may be wrong"
                (if vermagic (plist-get module :name) "The kernel build")
                built release)))))

;;;###autoload
(defun yc-module-check-build (module target)
  "Compare the built MODULE with what the target reports.
TARGET is the output of `cat /sys/module/MODULE/srcversion' or of
`uname -r' on the board."
  (interactive
   (let ((project (yc-current-project)))
     (list (yc-read-module project "Check module")
           (string-trim
            (read-string "Target srcversion (or uname -r): ")))))
  (let* ((project (yc-current-project))
         (info (yc-module-modinfo project (yc-module project module)))
         (srcversion (cdr (assoc "srcversion" info)))
         (vermagic (cdr (assoc "vermagic" info)))
         (release (car (split-string (or vermagic "") " "))))
    (cond ((member target (list srcversion release))
           (message "%s matches the target (%s)" module target))
          ((string-match-p "\\`[0-9A-F]\\{20,\\}\\'" target)
           (message "MISMATCH: built %s has srcversion %s, target has %s"
                    module (or srcversion "none") target))
          (t
           (message "MISMATCH: built %s is for %s, target runs %s"
                    module release target)))))

;;;; Frame commands

(autoload 'yc-disasm--run "yc-disasm")

;;;###autoload
(defun yc-oops-goto-source (frame)
  "Visit the source line of stack FRAME (the one at point)."
  (interactive (list (yc-oops--read-frame)))
  (let* ((project (yc-current-project))
         (result (yc-oops-resolve project frame))
         (module (plist-get result :module))
         (loc (car (plist-get result :locations)))
         (warning (yc-oops--mismatch
                   project (yc-oops-kernel-release (buffer-string)) result)))
    (cond (loc
           (yc-visit project (nth 1 loc) (nth 2 loc) module t)
           (message "%s%s"
                    (if warning (concat "WARNING: " warning ".  ") "")
                    (mapconcat (lambda (l)
                                 (format "%s (%s:%d)" (nth 0 l)
                                         (file-name-nondirectory (nth 1 l))
                                         (nth 2 l)))
                               (plist-get result :locations)
                               " <- inlined by ")))
          ((plist-get result :nodebug)
           (message "%s; showing disassembly instead"
                    (yc--no-debug-info-message project
                                               (plist-get module :name)))
           (yc-oops-disassemble frame))
          (t (user-error "No line information for %s" (plist-get frame :text))))))

;;;###autoload
(defun yc-oops-disassemble (frame)
  "Disassemble the function of stack FRAME, highlighting its instruction."
  (interactive (list (yc-oops--read-frame)))
  (let ((project (yc-current-project)))
    (yc-disasm--run project (yc-oops--frame-module project frame)
                    (plist-get frame :symbol)
                    :offset (plist-get frame :offset))))

;;;; Region decode

(defun yc-oops--collect (beg end)
  "Return the frames between BEG and END as a list of (POSITION . FRAME)."
  (save-excursion
    (goto-char beg)
    (let (frames)
      (while (re-search-forward yc-oops-frame-regexp end t)
        (push (cons (match-beginning 0) (yc-oops--frame-from-match)) frames))
      (nreverse frames))))

(defun yc-oops--insert-decoded (project text frames results release)
  "Fill the current buffer with TEXT annotated by RESULTS for FRAMES."
  (let ((warnings nil)
        (offset 0))
    (insert text)
    (cl-loop
     for (pos . frame) in frames
     for i from 0
     for r = (aref results i)
     do (let ((module (ignore-errors (yc-oops--frame-module project frame))))
          (when r (setq r (plist-put r :module module)))
          (when-let* ((w (and r (eq (plist-get r :status) 'ok)
                              (yc-oops--mismatch project release r))))
            (cl-pushnew w warnings :test #'equal))
          (goto-char (+ pos offset))
          (end-of-line)
          (let ((start (point)))
            (pcase (plist-get r :status)
              ('ok
               (if (plist-get r :locations)
                   (dolist (loc (plist-get r :locations))
                     (insert "\n      -> ")
                     (insert-text-button
                      (format "%s:%d" (nth 1 loc) (nth 2 loc))
                      'face 'yc-source-link 'follow-link t
                      'action (let ((loc loc) (module module))
                                (lambda (_)
                                  (yc-visit project (nth 1 loc) (nth 2 loc)
                                            module t))))
                     (insert "  " (nth 0 loc)))
                 (insert (format "\n      -> %s+0x%x at 0x%x in %s (no %s)"
                                 (plist-get r :symbol) (plist-get frame :offset)
                                 (plist-get r :address)
                                 (plist-get r :section)
                                 (if (plist-get r :nodebug)
                                     "debug info" "line info")))))
              ('nosym (insert "\n      -> symbol not in the built "
                              (or (plist-get frame :module) "vmlinux")))
              ('noobj (insert "\n      -> object file missing"))
              (_ (insert "\n      -> no unstripped build of "
                         (or (plist-get frame :module) "vmlinux"))))
            (cl-incf offset (- (point) start)))))
    (goto-char (point-min))
    (insert (format "Decoded against project %s (kernel %s)\n"
                    project (yc-var project "KERNEL_VERSION")))
    (dolist (w (nreverse warnings))
      (insert (propertize (concat "WARNING: " w "\n") 'face 'warning)))
    (insert "\n")))

;;;###autoload
(defun yc-oops-decode-region (beg end)
  "Decode every stack frame between BEG and END into a new buffer."
  (interactive
   (if (use-region-p)
       (list (region-beginning) (region-end))
     (list (point-min) (point-max))))
  (let* ((project (yc-current-project))
         (text (buffer-substring-no-properties beg end))
         (frames (with-temp-buffer
                   (insert text)
                   (yc-oops--collect (point-min) (point-max))))
         (release (yc-oops-kernel-release text))
         (pairs (delq nil
                      (mapcar (lambda (f)
                                (let ((m (ignore-errors
                                           (yc-oops--frame-module
                                            project (cdr f)))))
                                  (and m (cons (cdr f) m))))
                              frames)))
         ;; Frames whose module is not indexed keep their slot empty.
         (slots (let ((n -1))
                  (mapcar (lambda (f)
                            (and (ignore-errors
                                   (yc-oops--frame-module project (cdr f)))
                                 (cl-incf n)))
                          frames))))
    (unless frames (user-error "No stack frames in the region"))
    (message "Decoding %d frames..." (length frames))
    (yc--async
     project (yc-oops--script project pairs)
     (lambda (_rc output)
       (let* ((resolved (yc-oops--parse-output output (length pairs)))
              (results (vconcat (mapcar (lambda (s) (and s (aref resolved s)))
                                        slots)))
              (buffer (get-buffer-create "*yc-oops*")))
         (with-current-buffer buffer
           (let ((inhibit-read-only t))
             (erase-buffer)
             (yc-oops--insert-decoded project text frames results release)
             (goto-char (point-min)))
           (special-mode)
           (yc-oops-mode 1))
         (message nil)
         (pop-to-buffer-same-window buffer))))))

;;;; Minor mode

(defvar-keymap yc-oops-frame-map
  :doc "Keymap active on stack frames in `yc-oops-mode'."
  "RET"       #'yc-oops-goto-source
  "<mouse-2>" #'yc-oops-goto-source
  "M-RET"     #'yc-oops-disassemble)

(defun yc-oops--fontify (beg end)
  "Put overlays on the stack frames between BEG and END."
  (save-excursion
    (goto-char beg)
    (setq beg (line-beginning-position))
    (goto-char end)
    (setq end (line-end-position))
    (remove-overlays beg end 'yc-oops t)
    (goto-char beg)
    (while (re-search-forward yc-oops-frame-regexp end t)
      (let ((ov (make-overlay (match-beginning 0) (match-end 0))))
        (overlay-put ov 'yc-oops t)
        (overlay-put ov 'evaporate t)
        (overlay-put ov 'face 'yc-source-link)
        (overlay-put ov 'mouse-face 'highlight)
        (overlay-put ov 'keymap yc-oops-frame-map)
        (overlay-put ov 'help-echo
                     "RET: source line, M-RET: disassembly")))))

;;;###autoload
(define-minor-mode yc-oops-mode
  "Make kernel stack frames in this buffer actionable.
On a frame such as `func+0x4c/0x120 [mod]', RET visits the source line
and M-RET shows the disassembly with the instruction highlighted."
  :lighter " yc-oops"
  (if yc-oops-mode
      (jit-lock-register #'yc-oops--fontify)
    (jit-lock-unregister #'yc-oops--fontify)
    (remove-overlays (point-min) (point-max) 'yc-oops t))
  (when (fboundp 'jit-lock-refontify) (jit-lock-refontify)))

(provide 'yc-oops)
;;; yc-oops.el ends here
