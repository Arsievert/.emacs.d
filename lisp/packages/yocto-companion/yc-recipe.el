;;; yc-recipe.el --- What bitbake makes of a recipe  -*- lexical-binding: t -*-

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

;; Classes, includes, bbappends and the configuration all change what a
;; recipe builds.  This file runs `bitbake -e RECIPE' to get the recipe
;; with all of that applied (once per recipe, cached locally) and shows
;; the result:
;;
;;   `yc-recipe-var'      the value of a variable and every file:line
;;                        that set, appended to or removed from it
;;   `yc-recipe-task'     the pieces a task is built from, and the
;;                        resulting script
;;   `yc-recipe-sources'  where each file:// entry of SRC_URI is really
;;                        taken from, and which copies it shadows
;;   `yc-recipe-info'     all of the above on one page
;;   `yc-recipe-env'      the raw environment, to search
;;
;; Also commands for the layers as a whole (`yc-layers-grep',
;; `yc-layers-show') and for asking why a task ran again
;; (`yc-bitbake-diffsigs').

;;; Code:

(require 'yocto-companion)
(require 'yc-nav)
(require 'compile)
(require 'ansi-color)

(declare-function yc-image-installed-p "yc-image")
(declare-function yc-package-info "yc-image")
(declare-function consult-grep "ext:consult")
(defvar consult-grep-args)

;;;; The environment of a recipe

(defvar-local yc-recipe--env-time nil
  "When the environment in this buffer was fetched.")

(defvar-local yc-recipe--env-index nil
  "Hash table: variable name -> position of its history in this buffer.")

(defun yc-recipe--env-file (project recipe)
  (expand-file-name
   (concat "env/" (replace-regexp-in-string "[^A-Za-z0-9_.+-]" "_" recipe)
           ".txt")
   (yc--cache-dir project)))

(defun yc-recipe--env-script (project recipe)
  (concat
   (yc--script-head project)
   (yc--env-function project)
   "yc_env >/dev/null 2>&1 || { echo '@@yc-error no bitbake environment'; exit 0; }
cd \"$YC_ROOT\"
bitbake -e " (yc--q recipe) " 2>&1\n"))

(defun yc-recipe--env-clean (output recipe)
  "Return the environment in the `bitbake -e RECIPE' OUTPUT.
If there is none, signal a `user-error' with bitbake's message."
  (cond
   ((yc--marker output "error")
    (user-error "Cannot run bitbake: %s" (yc--marker output "error")))
   ((string-match "^#\n# INCLUDE HISTORY:" output)
    (substring output (match-beginning 0)))
   (t
    (let (errors (start 0))
      (while (string-match "^ERROR: \\(.*\\)$" output start)
        (setq start (match-end 0))
        (push (match-string 1 output) errors))
      (user-error "bitbake -e %s failed: %s" recipe
                  (if errors
                      (string-join (nreverse errors) "; ")
                    (string-trim
                     (substring output (max 0 (- (length output) 300))))))))))

(defun yc-recipe--env-index ()
  "Index the variable histories of the environment in the current buffer."
  (let ((index (make-hash-table :test #'equal)))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward
              "^# \\$\\([^ \n]+\\)\\(?: \\[[0-9]+ operations?\\]\\)?$" nil t)
        (unless (gethash (match-string 1) index)
          (puthash (match-string 1) (match-beginning 0) index))))
    (setq yc-recipe--env-index index)))

(defun yc-recipe--env-load (project recipe file)
  (with-current-buffer (get-buffer-create
                        (format " *yc-env %s %s*" project recipe))
    (buffer-disable-undo)
    (erase-buffer)
    (let ((coding-system-for-read 'utf-8))
      (insert-file-contents file))
    (setq yc-view-project project
          yc-view-recipe recipe
          yc-recipe--env-time (file-attribute-modification-time
                               (file-attributes file)))
    (yc-recipe--env-index)
    (current-buffer)))

(defun yc-recipe-env-buffer (project recipe &optional refresh cached-only)
  "Return a buffer holding the output of `bitbake -e RECIPE' for PROJECT.
It is fetched once and then kept in `yc-cache-directory'; REFRESH
fetches it again.  With CACHED-ONLY, return nil rather than run bitbake."
  (let ((buffer (get-buffer (format " *yc-env %s %s*" project recipe)))
        (file (yc-recipe--env-file project recipe)))
    (when (and refresh buffer)
      (kill-buffer buffer)
      (setq buffer nil))
    (cond
     (buffer buffer)
     ((and (not refresh) (file-readable-p file))
      (yc-recipe--env-load project recipe file))
     (cached-only nil)
     (t
      (message "yocto-companion: bitbake -e %s (kept afterwards)..." recipe)
      (let ((text (yc-recipe--env-clean
                   (cdr (yc--call project
                                  (yc-recipe--env-script project recipe)))
                   recipe))
            (coding-system-for-write 'utf-8))
        (make-directory (file-name-directory file) t)
        (write-region text nil file nil 'silent)
        (message nil)
        (yc-recipe--env-load project recipe file))))))

(defun yc-recipe--block-end (pos)
  "Return the end of the comment block that starts at POS."
  (save-excursion
    (goto-char pos)
    (while (and (not (eobp)) (eq (char-after) ?#))
      (forward-line 1))
    (point)))

(defun yc-recipe--value-at (pos)
  "Return the value assigned on the line at POS, or nil if it is not one.
bitbake writes a value that has newlines in it over several lines, each
but the last ending in a backslash."
  (save-excursion
    (goto-char pos)
    (when (looking-at "\\(?:export \\)?[^=\n\"]+=\"")
      (let ((start (match-end 0)))
        (end-of-line)
        (while (and (eq (char-before) ?\\) (not (eobp)))
          (forward-line 1)
          (end-of-line))
        (when (eq (char-before) ?\")
          (replace-regexp-in-string
           "\\\\\"" "\""
           (replace-regexp-in-string
            " \\\\\n" "\n"
            (buffer-substring-no-properties start (1- (point)))
            t t)
           t t))))))

(defun yc-recipe--get (buffer variable)
  "Final value of VARIABLE in environment BUFFER, or nil if it has none."
  (with-current-buffer buffer
    (let ((pos (gethash variable yc-recipe--env-index)))
      (when pos
        (let ((value (yc-recipe--value-at (yc-recipe--block-end pos))))
          ;; The line after a history is the assignment of that same
          ;; variable, unless the variable ended up unset.
          (and value
               (save-excursion
                 (goto-char (yc-recipe--block-end pos))
                 (looking-at (concat "\\(?:export \\)?"
                                     (regexp-quote variable) "=")))
               value))))))

(defun yc-recipe-value (project recipe variable)
  "Final value of VARIABLE for RECIPE of PROJECT, or nil.
Runs `bitbake -e RECIPE' if that has not been done yet."
  (yc-recipe--get (yc-recipe-env-buffer project recipe) variable))

(defun yc-recipe--history (buffer variable)
  "Parse the history of VARIABLE in environment BUFFER.
Return a plist (:ops OPS :pre STRING), or nil if VARIABLE is unknown.
Each of OPS is a plist (:op :file :line :func :flag :value), oldest
first.  :pre is the value before ${...} expansion."
  (with-current-buffer buffer
    (let ((pos (gethash variable yc-recipe--env-index))
          ops pre)
      (when pos
        (save-excursion
          (goto-char pos)
          (forward-line 1)
          (let ((end (yc-recipe--block-end pos)) op in-pre)
            (while (< (point) end)
              (cond
               ((looking-at "^# pre-expansion value:")
                (setq in-pre t op nil))
               (in-pre
                (when (looking-at "^#   \\(.*\\)$")
                  (setq pre (concat pre (and pre "\n") (match-string 1)))))
               ;; A value line, or the continuation of one.
               ((looking-at "^#     \\(.*\\)$")
                (when op
                  (let ((text (match-string-no-properties 1)))
                    (if (plist-get op :value)
                        (plist-put op :value
                                   (concat (plist-get op :value) "\n" text))
                      (when (string-match "\\`\\[\\([^]]+\\)\\] " text)
                        (plist-put op :flag (match-string 1 text))
                        (setq text (substring text (match-end 0))))
                      (plist-put op :value text)))))
               ((looking-at
                 "^#   \\(.*?\\) \\([^ \n]+\\):\\([0-9]+\\)\\(?: \\[\\(.*\\)\\]\\)?$")
                (setq op (list :op (match-string-no-properties 1)
                               :file (match-string-no-properties 2)
                               :line (string-to-number (match-string 3))
                               :func (match-string-no-properties 4)
                               :flag nil :value nil))
                (push op ops))
               ((looking-at "^#   \\(.+\\)$")
                (setq op (list :op (match-string-no-properties 1)
                               :file nil :line nil :func nil
                               :flag nil :value nil))
                (push op ops)))
              (forward-line 1))))
        (list :ops (mapcar (lambda (o)
                             (plist-put o :value
                                        (yc-recipe--unquote
                                         (plist-get o :value))))
                           (nreverse ops))
              :pre (yc-recipe--unquote pre))))))

(defun yc-recipe--unquote (string)
  "Strip the double quotes bitbake puts around a value in a history."
  (cond ((null string) nil)
        ((string-match "\\`\"\\(\\(?:.\\|\n\\)*\\)\"\\'" string)
         (match-string 1 string))
        (t string)))

(defun yc-recipe--overrides (buffer)
  "The active overrides in environment BUFFER, as a list."
  (split-string (or (yc-recipe--get buffer "OVERRIDES") "") ":" t))

(defun yc-recipe--override-note (override overrides packages)
  "Say what naming OVERRIDE means given active OVERRIDES and PACKAGES.
Return nil if it is simply an active override."
  (cond ((member override overrides) nil)
        ((member override packages) "package-specific")
        (t (format "NOT ACTIVE: %s is not in OVERRIDES" override))))

(defun yc-recipe--functions (buffer)
  "Functions in environment BUFFER, as a list of (NAME POSITION PYTHON)."
  (with-current-buffer buffer
    (let (result)
      (save-excursion
        (goto-char (point-min))
        (while (re-search-forward
                "^\\(python \\)?\\([A-Za-z_][A-Za-z0-9_+.-]*\\) *() {$" nil t)
          (push (list (match-string-no-properties 2) (match-beginning 0)
                      (and (match-beginning 1) t))
                result)))
      (nreverse result))))

(defun yc-recipe--function-body (buffer name)
  "Return (TEXT PYTHON ORIGIN) for function NAME in environment BUFFER.
ORIGIN is (FILE . LINE) where bitbake says the function was defined, if
it says so, and nil otherwise."
  (let ((entry (assoc name (yc-recipe--functions buffer))))
    (when entry
      (with-current-buffer buffer
        (save-excursion
          (goto-char (nth 1 entry))
          (let ((start (point))
                (origin (save-excursion
                          (and (zerop (forward-line -1))
                               (looking-at
                                "^# line: \\([0-9]+\\), file: \\(/.*\\)$")
                               (cons (match-string-no-properties 2)
                                     (string-to-number (match-string 1)))))))
            (list (buffer-substring-no-properties
                   start (if (re-search-forward "^}$" nil t) (point) start))
                  (nth 2 entry)
                  origin)))))))

;;;; Reading recipes, variables and tasks

(defvar yc-variable-history nil)
(defvar yc-task-history nil)

(defun yc-recipe--read (project &optional prompt)
  "Return the recipe a command should act on.
In a recipe file, a bbappend, a work directory or a view of a recipe,
that is this recipe, unless a prefix argument is given.  Anywhere else,
ask with PROMPT."
  (let ((here (or (bound-and-true-p yc-view-recipe)
                  (yc-nav--context-recipe))))
    (if (and here (not current-prefix-arg))
        (progn (setq yc-last-recipe (cons project here)) here)
      (yc-read-recipe project prompt t))))

(defun yc-variable-at-point ()
  "Return the bitbake variable name at point, or nil.
In `${PN}' that is PN; a trailing :override is not part of it."
  (save-excursion
    (skip-chars-backward "A-Za-z0-9_")
    (when (looking-at "[A-Za-z_][A-Za-z0-9_]*")
      (let ((name (match-string-no-properties 0))
            (case-fold-search nil))
        (and (string-match-p "[A-Z]" name)
             (not (string-match-p "[a-z]" name))
             name)))))

(defun yc-recipe--one-line (string width)
  "STRING with runs of whitespace collapsed, cut to WIDTH columns."
  (truncate-string-to-width
   (string-trim (replace-regexp-in-string "[ \t\n]+" " " string))
   width nil nil t))

(defun yc-read-variable (project recipe &optional prompt)
  "Read the name of a variable of RECIPE in PROJECT with completion.
The candidates are annotated with their values."
  (let* ((buffer (yc-recipe-env-buffer project recipe))
         (index (buffer-local-value 'yc-recipe--env-index buffer))
         (at-point (yc-variable-at-point))
         (default (and at-point (gethash at-point index) at-point)))
    (completing-read
     (format-prompt (or prompt (format "Variable of %s" recipe)) default)
     (lambda (string pred action)
       (if (eq action 'metadata)
           `(metadata
             (category . yc-variable)
             (annotation-function
              . ,(lambda (name)
                   (let ((value (yc-recipe--get buffer name)))
                     (and value
                          (concat "  " (yc-recipe--one-line value 90)))))))
         (complete-with-action action index string pred)))
     nil t nil 'yc-variable-history default)))

(defun yc-read-task (project recipe &optional prompt)
  "Read the name of a task or function of RECIPE in PROJECT."
  (let* ((buffer (yc-recipe-env-buffer project recipe))
         (names (mapcar #'car (yc-recipe--functions buffer)))
         (symbol (thing-at-point 'symbol t))
         (default (car (member (and symbol
                                    (car (split-string symbol ":")))
                               names))))
    (completing-read
     (format-prompt (or prompt (format "Task or function of %s" recipe))
                    default)
     (lambda (string pred action)
       (if (eq action 'metadata)
           `(metadata
             (category . yc-task)
             (group-function
              . ,(lambda (name transform)
                   (cond (transform name)
                         ((string-prefix-p "do_" name) "Tasks")
                         (t "Functions")))))
         (complete-with-action action names string pred)))
     nil t nil 'yc-task-history default)))

;;;; Drawing

(defun yc-recipe--insert-actions (project recipe)
  "Insert the row of buttons that lead from RECIPE to its other views."
  (let ((first t))
    (pcase-dolist (`(,label ,action ,help)
                   `(("Overview" ,(lambda () (yc-recipe-info recipe))
                      "Everything about the recipe on one page")
                     ("Variable" ,(lambda ()
                                    (yc-recipe-var
                                     recipe (yc-read-variable project recipe)))
                      "History of a variable")
                     ("Task" ,(lambda ()
                                (yc-recipe-task
                                 recipe (yc-read-task project recipe)))
                      "The pieces of a task")
                     ("Sources" ,(lambda () (yc-recipe-sources recipe))
                      "Where SRC_URI entries come from")
                     ("Environment" ,(lambda () (yc-recipe-env recipe))
                      "The whole of bitbake -e")))
      (insert (if first "  " "  |  "))
      (setq first nil)
      (yc-insert-button label action help))
    (insert "\n\n")))

(defun yc-recipe--insert-title (buffer what recipe)
  "Insert the first lines of a view: WHAT about RECIPE, and how old."
  (insert (propertize what 'face 'info-title-2)
          "  in " (propertize recipe 'face 'font-lock-function-name-face)
          (propertize
           (format "    bitbake -e from %s"
                   (format-time-string
                    "%F %R" (buffer-local-value 'yc-recipe--env-time buffer)))
           'face 'shadow)
          "\n"))

(defun yc-recipe--insert-value (value)
  "Insert VALUE indented, one item of a list-like value per line."
  (let ((text (string-trim value)))
    (cond ((string-empty-p text)
           (insert (propertize "    (empty)\n" 'face 'shadow)))
          ((string-search "\n" text)
           (dolist (line (split-string text "\n"))
             (insert "    " line "\n")))
          ((> (length text) 90)
           ;; Most long values are lists; show them as such.
           (dolist (item (split-string text "[ \t]+" t))
             (insert "    " item "\n")))
          (t (insert "    " text "\n")))))

;;;; Variable history

(defun yc-recipe--draw-var (project recipe variable &optional refresh)
  (let* ((buffer (yc-recipe-env-buffer project recipe refresh))
         (history (or (yc-recipe--history buffer variable)
                      (user-error "%s is not a variable of %s"
                                  variable recipe)))
         (value (yc-recipe--get buffer variable))
         (overrides (yc-recipe--overrides buffer))
         (packages (split-string (or (yc-recipe--get buffer "PACKAGES") "")))
         (related (let (names)
                    (maphash
                     (lambda (name _)
                       (when (and (not (equal name variable))
                                  (or (string-prefix-p (concat variable ":")
                                                       name)
                                      (string-prefix-p
                                       (concat (car (split-string variable ":"))
                                               ":")
                                       name)
                                      (equal name
                                             (car (split-string variable ":")))))
                         (push name names)))
                     (buffer-local-value 'yc-recipe--env-index buffer))
                    (sort names #'string<))))
    (yc-with-view "*yc-var*" project
      (setq yc-view-recipe recipe
            yc-view-redraw (lambda (again)
                             (yc-recipe--draw-var project recipe variable
                                                  again)))
      (yc-recipe--insert-title buffer variable recipe)
      (yc-recipe--insert-actions project recipe)
      (yc-insert-heading "Value")
      (if value
          (yc-recipe--insert-value value)
        (insert (propertize "    (unset)\n" 'face 'shadow)))
      (when (and (plist-get history :pre)
                 (not (equal (string-trim (plist-get history :pre))
                             (string-trim (or value "")))))
        (insert "\n")
        (yc-insert-heading "Before expansion")
        (yc-recipe--insert-value (plist-get history :pre)))
      (insert "\n")
      (yc-insert-heading
       (format "History, oldest first (%d)" (length (plist-get history :ops))))
      (dolist (op (plist-get history :ops))
        (let* ((text (plist-get op :op))
               (file (plist-get op :file))
               (flag (plist-get op :flag))
               (note (and (string-match "\\[\\([^]]+\\)\\]" text)
                          (yc-recipe--override-note (match-string 1 text)
                                                    overrides packages))))
          (insert "  "
                  (propertize (format "%-28s" text)
                              'face (cond ((or flag
                                               ;; bitbake's own bookkeeping
                                               (not (and file
                                                         (file-name-absolute-p
                                                          file))))
                                           'shadow)
                                          ((and note
                                                (string-prefix-p "NOT" note))
                                           'shadow)
                                          (t 'font-lock-keyword-face)))
                  " ")
          (cond ((and file (file-name-absolute-p file))
                 (yc-insert-file-link project file (plist-get op :line))
                 (insert "  " (yc-layer-tag project file)))
                (file (insert (format "%s:%d" file (plist-get op :line)))))
          (when (plist-get op :func)
            (insert (propertize (format "  [%s]" (plist-get op :func))
                                'face 'shadow)))
          (when note
            (insert "  " (propertize (concat "(" note ")")
                                     'face (if (string-prefix-p "NOT" note)
                                               'warning 'shadow))))
          (insert "\n")
          (when (plist-get op :value)
            (insert (propertize
                     (concat "      "
                             (if flag (format "[%s] " flag) "")
                             (yc-recipe--one-line (plist-get op :value) 150)
                             "\n")
                     'face (and flag 'shadow))))))
      (insert "\n")
      (yc-insert-heading "Overrides in effect, lowest priority first")
      (insert "    " (string-join overrides ":") "\n")
      (when related
        (insert "\n")
        (yc-insert-heading "Related variables")
        (dolist (name related)
          (insert "    ")
          (yc-insert-button name (lambda () (yc-recipe-var recipe name)))
          (let ((v (yc-recipe--get buffer name)))
            (when v
              (insert (propertize (concat "  " (yc-recipe--one-line v 80))
                                  'face 'shadow))))
          (insert "\n"))))))

;;;###autoload
(defun yc-recipe-var (recipe variable)
  "Show the value of VARIABLE for RECIPE and everything that set it.
Each history line names the operation (set, append, override, removal)
and links to its file and line, in the order bitbake applied them.
Operations on an override that is not active for this recipe are
marked; they have no effect here.

In a recipe file or one of its bbappends, that recipe is used; a prefix
argument asks.  The first use for a recipe runs `bitbake -e'."
  (interactive
   (let* ((project (yc-current-project))
          (recipe (yc-recipe--read project "Variable of recipe")))
     (list recipe (yc-read-variable project recipe))))
  (yc-recipe--draw-var (yc-current-project) recipe variable))

(defun yc-recipe-var-locations (project recipe variable)
  "Return where VARIABLE of RECIPE is set, as a list of (FILE LINE TEXT)."
  (let ((buffer (yc-recipe-env-buffer project recipe)) hits)
    (dolist (op (plist-get (yc-recipe--history buffer variable) :ops))
      (let ((file (plist-get op :file)))
        (when (and file (file-name-absolute-p file))
          (push (list file (plist-get op :line)
                      (format "%s%s  %s" (plist-get op :op)
                              (if (plist-get op :flag)
                                  (format " [%s]" (plist-get op :flag))
                                "")
                              (yc-recipe--one-line (or (plist-get op :value) "")
                                                   100)))
                hits))))
    (nreverse hits)))

;;;; Tasks

(defvar-local yc-recipe--env-files nil
  "The files bitbake read for the recipe of this environment buffer.")

(defun yc-recipe--existing (project files)
  "Return those of remote FILES that exist, in order."
  (let (found)
    (dolist (batch (seq-partition files 300))
      (setq found
            (nconc found
                   (split-string
                    (cdr (yc--call
                          project
                          (format "for f in \\\n%s\ndo [ -f \"$f\" ] && \
echo \"$f\"; done"
                                  (yc--q-lines batch))))
                    "\n" t))))
    found))

(defun yc-recipe--included (project buffer)
  "Every file bitbake read for the recipe of environment BUFFER, in order.
BBINCLUDED also lists paths bitbake tried that do not exist.  One
remote command per session filters those out."
  (with-current-buffer buffer
    (or yc-recipe--env-files
        (setq yc-recipe--env-files
              (yc-recipe--existing
               project
               (delete-dups
                (split-string (or (yc-recipe--get buffer "BBINCLUDED")
                                  ""))))))))

(defun yc-recipe--grep-files (project files regexp)
  "Search remote FILES for extended REGEXP.
Return the hits as lists of (FILE LINE TEXT), in the order of FILES."
  (let (hits)
    (dolist (batch (seq-partition files 300))
      (setq hits
            (nconc hits
                   (yc-nav--grep
                    project
                    (format "grep -nHE -- %s \\\n%s 2>/dev/null"
                            (yc--q regexp) (yc--q-lines batch))))))
    hits))

(defun yc-recipe--task-regexp (name)
  "Extended regexp matching the lines that define or change function NAME."
  (let ((n (regexp-quote name))
        (short (regexp-quote (string-remove-prefix "do_" name))))
    (concat "^("
            "(fakeroot +)?(python +)?([A-Za-z0-9_-]+_)?" n
            "(:[^ (]+)* *\\( *\\)"
            "|" n "\\["
            "|(addtask|deltask) +(do_)?" short "( |$)"
            "|EXPORT_FUNCTIONS( .*)? " n "( |$)"
            ")")))

(defun yc-recipe--piece (text name)
  "Describe TEXT, a line that defines or changes function NAME.
Return (KIND . OVERRIDES): what the line does, and the overrides it is
conditional on."
  (cond
   ((string-match "\\`\\(addtask\\|deltask\\)" text)
    (list (match-string 1 text)))
   ((string-prefix-p "EXPORT_FUNCTIONS" text) (list "export"))
   ((string-match (concat "\\`" (regexp-quote name) "\\[\\([^]]+\\)\\]") text)
    (list (format "flag [%s]" (match-string 1 text))))
   ((string-match (concat "\\(?:\\`\\|[ \t]\\)\\([A-Za-z0-9_-]+_\\)?"
                          (regexp-quote name)
                          "\\(\\(?::[^ (]+\\)*\\) *(")
                  text)
    (let* ((class (match-string 1 text))
           (parts (split-string (match-string 2 text) ":" t))
           (ops (cl-remove-if-not
                 (lambda (p) (member p '("append" "prepend" "remove"))) parts))
           (overrides (cl-set-difference parts ops :test #'equal)))
      (cons (cond (class (format "%s class" (substring class 0 -1)))
                  (ops (string-join ops " "))
                  (overrides "override")
                  (t "definition"))
            overrides)))
   (t (list "mention"))))

(defun yc-recipe--fontify (text mode)
  "Return TEXT with the faces MODE would give it."
  (with-temp-buffer
    (insert text)
    ;; Silence `sh-mode's message about its indentation setup.
    (let ((inhibit-message t)
          (message-log-max nil))
      (delay-mode-hooks (funcall mode))
      (font-lock-ensure))
    (buffer-string)))

(defun yc-recipe--draw-task (project recipe task &optional refresh)
  (let* ((buffer (yc-recipe-env-buffer project recipe refresh))
         (body (yc-recipe--function-body buffer task))
         (overrides (yc-recipe--overrides buffer))
         (temp (yc-recipe--get buffer "T"))
         (hits (progn
                 (message "Searching the files of %s for %s..." recipe task)
                 (yc-recipe--grep-files project
                                        (yc-recipe--included project buffer)
                                        (yc-recipe--task-regexp task))))
         (scripts (and temp
                       (split-string
                        (cdr (yc--call
                              project
                              (format "ls %s %s 2>/dev/null"
                                      (yc--q (format "%s/run.%s" temp task))
                                      (yc--q (format "%s/log.%s" temp task)))))
                        "\n" t))))
    (message nil)
    (unless (or body hits)
      (user-error "%s has no task or function called %s" recipe task))
    (yc-with-view "*yc-task*" project
      (setq yc-view-recipe recipe
            yc-view-redraw (lambda (again)
                             (yc-recipe--draw-task project recipe task again)))
      (yc-recipe--insert-title buffer task recipe)
      (yc-recipe--insert-actions project recipe)
      (yc-insert-heading "Pieces, in the order bitbake read them")
      (if (null hits)
          (insert (propertize "    (none found in the files of this recipe)\n"
                              'face 'shadow))
        (dolist (hit hits)
          (let* ((piece (yc-recipe--piece (nth 2 hit) task))
                 (inactive (cl-remove-if (lambda (o) (member o overrides))
                                         (cdr piece))))
            (insert "  "
                    (propertize (format "%-18s" (car piece))
                                'face (if inactive 'shadow
                                        'font-lock-keyword-face))
                    " ")
            (yc-insert-file-link project (nth 0 hit) (nth 1 hit))
            (insert "  " (yc-layer-tag project (nth 0 hit)))
            (when inactive
              (insert "  "
                      (propertize
                       (format "(NOT ACTIVE: %s is not in OVERRIDES)"
                               (string-join inactive ", "))
                       'face 'warning)))
            (insert "\n      "
                    (propertize (yc-recipe--one-line (nth 2 hit) 120)
                                'face 'shadow)
                    "\n"))))
      (when scripts
        (insert "\n")
        (yc-insert-heading "Last run in the work directory")
        (dolist (file scripts)
          (insert "    ")
          (if (string-match-p "/log\\.[^/]*\\'" file)
              (yc-insert-button (yc-short-path project file)
                                (lambda () (yc-nav--open-log project file)))
            (yc-insert-file-link project file))
          (insert "\n")))
      (when body
        (insert "\n")
        (yc-insert-heading "What runs, with variables expanded")
        (when (nth 2 body)
          (insert "    base definition: ")
          (yc-insert-file-link project (car (nth 2 body)) (cdr (nth 2 body)))
          (insert "\n"))
        (insert "\n"
                (yc-recipe--fontify (car body)
                                    (if (nth 1 body) #'python-mode #'sh-mode))
                "\n")))))

;;;###autoload
(defun yc-recipe-task (recipe task)
  "Show how TASK (or any function) of RECIPE is put together.
bitbake keeps no history for functions, so this searches every file it
read for the recipe.  It lists the definition, each :append and :prepend
with its overrides, the task's flags, and addtask lines.  Below that is
the function as it runs, with variables expanded, and links to the run
script and log of its last run."
  (interactive
   (let* ((project (yc-current-project))
          (recipe (yc-recipe--read project "Task of recipe")))
     (list recipe (yc-read-task project recipe))))
  (yc-recipe--draw-task (yc-current-project) recipe task))

(defun yc-recipe-task-locations (project recipe task)
  "Return the lines that define or change TASK of RECIPE."
  (yc-recipe--grep-files
   project
   (yc-recipe--included project (yc-recipe-env-buffer project recipe))
   (yc-recipe--task-regexp task)))

;;;; Sources

(defun yc-recipe--src-uri (value)
  "Split SRC_URI VALUE into a list of (URI NAME).
NAME is the path of a file:// entry, without parameters, and nil for
anything fetched from elsewhere."
  (mapcar (lambda (uri)
            (list uri
                  (and (string-match "\\`file://\\([^;]+\\)" uri)
                       (match-string 1 uri))))
          (split-string (or value "") "[ \t\n]+" t)))

(defun yc-recipe--sources-script (names filespath)
  "Shell text printing NAME<TAB>PATH for every copy of NAMES in FILESPATH."
  (concat
   "FP=\n"
   ;; FP is the directories of FILESPATH joined by colons.
   (mapconcat (lambda (dir) (format "FP=\"${FP:+$FP:}\"%s\n" (yc--q dir)))
              (split-string (or filespath "") ":" t) "")
   (if names
       (format "for n in \\\n%s\ndo
  ( IFS=:; for d in $FP; do
      [ -n \"$d\" ] && [ -e \"$d/$n\" ] && printf '%%s\\t%%s\\n' \"$n\" \"${d%%/}/$n\"
    done )
done\n"
               (yc--q-lines names))
     "")))

(defun yc-recipe--parse-sources (text)
  "Parse NAME<TAB>PATH lines in TEXT into an alist of (NAME . PATHS)."
  (let (result)
    (dolist (line (split-string text "\n" t))
      (when (string-match "\\`\\([^\t]+\\)\t\\(/.*\\)\\'" line)
        (let* ((name (match-string 1 line))
               (path (match-string 2 line))
               (cell (or (assoc name result)
                         (car (push (list name) result)))))
          (unless (member path (cdr cell))
            (setcdr cell (append (cdr cell) (list path)))))))
    (nreverse result)))

(defun yc-recipe-source-file (project recipe name)
  "Return the remote paths that file://NAME of RECIPE could be, best first.
The first is the one bitbake unpacks; the others are shadowed by it."
  (let ((buffer (yc-recipe-env-buffer project recipe)))
    (cdr (assoc name
                (yc-recipe--parse-sources
                 (cdr (yc--call
                       project
                       (yc-recipe--sources-script
                        (list name)
                        (yc-recipe--get buffer "FILESPATH")))))))))

(defun yc-recipe--insert-sources (project entries found)
  "Insert SRC_URI ENTRIES; FOUND maps file:// names to their copies."
  (dolist (entry entries)
    (let* ((name (nth 1 entry))
           (paths (cdr (assoc name found))))
      (cond
       ((null name)
        (insert "    " (car entry) "\n"))
       ((null paths)
        (insert "    " (car entry) "  "
                (propertize "(not found in FILESPATH)" 'face 'warning) "\n"))
       (t
        (insert "    " (format "%-34s " (concat "file://" name)))
        (yc-insert-file-link project (car paths))
        (insert "  " (yc-layer-tag project (car paths)) "\n")
        (dolist (other (cdr paths))
          (insert (propertize (format "    %-34s " "  shadows") 'face 'warning))
          (yc-insert-file-link project other)
          (insert "  " (yc-layer-tag project other) "\n")))))))

;;;###autoload
(defun yc-recipe-sources (recipe)
  "Show where each entry of RECIPE's SRC_URI comes from.
A file:// entry is looked up along FILESPATH as bitbake does, so the
link goes to the copy that is unpacked.  Later copies on the path are
listed as shadowed.  A bbappend that extends FILESEXTRAPATHS replaces a
file this way."
  (interactive (list (yc-recipe--read (yc-current-project)
                                      "Sources of recipe")))
  (let* ((project (yc-current-project))
         (buffer (yc-recipe-env-buffer project recipe))
         (entries (yc-recipe--src-uri (yc-recipe--get buffer "SRC_URI")))
         (found (yc-recipe--parse-sources
                 (cdr (yc--call
                       project
                       (yc-recipe--sources-script
                        (delq nil (mapcar #'cadr entries))
                        (yc-recipe--get buffer "FILESPATH")))))))
    (yc-with-view "*yc-sources*" project
      (setq yc-view-recipe recipe
            yc-view-redraw (lambda (_) (yc-recipe-sources recipe)))
      (yc-recipe--insert-title buffer "SRC_URI" recipe)
      (yc-recipe--insert-actions project recipe)
      (yc-insert-heading "Entries, in order")
      (if entries
          (yc-recipe--insert-sources project entries found)
        (insert (propertize "    (empty)\n" 'face 'shadow)))
      (insert "\n    ")
      (yc-insert-button "History of SRC_URI"
                        (lambda () (yc-recipe-var recipe "SRC_URI")))
      (insert "   ")
      (yc-insert-button "History of FILESEXTRAPATHS"
                        (lambda () (yc-recipe-var recipe "FILESEXTRAPATHS")))
      (insert "\n"))))

;;;; Overview

(defconst yc-recipe--key-variables
  '("SUMMARY" "LICENSE" "SRCREV" "DEPENDS" "RDEPENDS:%s" "RRECOMMENDS:%s"
    "PROVIDES" "RPROVIDES:%s" "PACKAGECONFIG" "EXTRA_OECONF" "EXTRA_OEMAKE"
    "EXTRA_OECMAKE" "EXTRA_OEMESON" "FILES:%s" "CONFFILES:%s"
    "SYSTEMD_PACKAGES" "SYSTEMD_SERVICE:%s" "SYSTEMD_AUTO_ENABLE"
    "INITSCRIPT_NAME" "USERADD_PARAM:%s" "COMPATIBLE_MACHINE"
    "PACKAGE_ARCH" "IMAGE_INSTALL" "IMAGE_FEATURES" "IMAGE_FSTYPES"
    "ROOTFS_POSTPROCESS_COMMAND")
  "Variables worth a line in the overview; %s stands for the recipe name.")

(defun yc-recipe--config-files (buffer)
  "Files named in the include history at the top of environment BUFFER.
Those are the configuration and the classes every recipe gets."
  (with-current-buffer buffer
    (let ((table (make-hash-table :test #'equal)))
      (save-excursion
        (goto-char (point-min))
        (forward-line 3)
        (while (looking-at "^#[ \t]+\\([^ \t\n]+\\)\\(?: includes:\\)?$")
          (puthash (match-string-no-properties 1) t table)
          (forward-line 1)))
      table)))

(defun yc-recipe--own-files (project buffer)
  "Files bitbake read for this recipe only, in order.
The configuration and the global classes are left out."
  (let ((config (yc-recipe--config-files buffer)))
    (cl-remove-if (lambda (file)
                    (or (gethash file config)
                        (string-suffix-p ".conf" file)
                        (string-match-p "/conf/" file)))
                  (yc-recipe--included project buffer))))

(defun yc-recipe--info-script (buffer recipe own)
  "Shell text gathering what the overview of RECIPE shows beyond BUFFER.
OWN is the list of files that may belong to the recipe."
  (let ((get (lambda (name) (or (yc-recipe--get buffer name) ""))))
    (concat
     (format "T=%s\nPKGDATA=%s\nPN=%s\n"
             (yc--q (funcall get "T")) (yc--q (funcall get "PKGDATA_DIR"))
             (yc--q (or (yc-recipe--get buffer "PN") recipe)))
     "echo '@@yc-section tasks'\n"
     (let ((files (cl-remove-if (lambda (f) (string-suffix-p ".bbclass" f))
                                own)))
       (if files
           (format "grep -nHE \\
'^(fakeroot +)?(python +)?[A-Za-z_][A-Za-z0-9_+-]*(:[^ (]+)* *\\( *\\) *\\{' \\\n%s 2>/dev/null\n"
                   (yc--q-lines files))
         ""))
     "echo '@@yc-section sources'\n"
     (yc-recipe--sources-script
      (delq nil (mapcar #'cadr (yc-recipe--src-uri (funcall get "SRC_URI"))))
      (funcall get "FILESPATH"))
     "echo '@@yc-section packages'
sed -n 's/^PACKAGES: //p' \"$PKGDATA/$PN\" 2>/dev/null
echo '@@yc-section logs'
ls -t \"$T\" 2>/dev/null | grep -E '^log\\.do_[A-Za-z0-9_]+$'
echo '@@yc-section end'\n")))

(defun yc-recipe--draw-info (project recipe &optional refresh)
  (let* ((buffer (yc-recipe-env-buffer project recipe refresh))
         (get (lambda (name) (yc-recipe--get buffer name)))
         (pn (or (funcall get "PN") recipe))
         (file (funcall get "FILE"))
         (files (yc-recipe--own-files project buffer))
         (sections (yc--sections
                    (cdr (yc--call project
                                   (yc-recipe--info-script
                                    buffer recipe files)))))
         (section (lambda (name)
                    (split-string (or (cdr (assoc name sections)) "") "\n" t)))
         (kind (lambda (ext)
                 (cl-remove-if-not (lambda (f) (string-suffix-p ext f)) files)))
         (appends (funcall kind ".bbappend"))
         (classes (funcall kind ".bbclass"))
         (includes (cl-remove-if
                    (lambda (f) (or (equal f file) (member f appends)
                                    (member f classes)))
                    files))
         (overrides (yc-recipe--overrides buffer))
         (workdir (funcall get "WORKDIR"))
         (temp (funcall get "T")))
    (yc-with-view (format "*yc-recipe: %s*" recipe) project
      (setq yc-view-recipe recipe
            yc-view-redraw (lambda (again)
                             (yc-recipe--draw-info project recipe again)))
      (yc-recipe--insert-title
       buffer (format "%s %s" pn (or (funcall get "PV") "")) recipe)
      (yc-recipe--insert-actions project recipe)

      (yc-insert-heading "Recipe")
      (when file
        (insert "    ")
        (yc-insert-file-link project file)
        (let ((layer (yc-layer-of project file)))
          (when layer
            (insert (format "  %s (priority %d)"
                            (yc-layer-tag project file) (nth 2 layer)))))
        (insert "\n"))
      (pcase-dolist (`(,title ,list)
                     `(("bbappends, in the order they apply" ,appends)
                       ("Included files" ,includes)
                       ("Classes inherited" ,classes)))
        (when list
          (insert "\n")
          (yc-insert-heading title)
          (dolist (f list)
            (insert "    ")
            (yc-insert-file-link project f)
            (let ((layer (yc-layer-of project f)))
              (when layer
                (insert (format "  %s (priority %d)"
                                (yc-layer-tag project f) (nth 2 layer)))))
            (insert "\n"))))
      (when (and file (null appends))
        (insert (propertize "\n    No bbappends apply to this recipe.\n"
                            'face 'shadow)))

      (insert "\n")
      (yc-insert-heading "Variables")
      (let (shown)
        (dolist (template yc-recipe--key-variables)
          (let* ((name (format template pn))
                 (value (funcall get name)))
            (when (and value (not (string-blank-p value))
                       (not (equal value "INVALID"))
                       ;; Every recipe has the image variables; only an
                       ;; image uses them.
                       (or (not (string-match-p "\\`\\(?:IMAGE\\|ROOTFS\\)_" name))
                           (cl-some (lambda (f)
                                      (string-suffix-p "/image.bbclass" f))
                                    classes))
                       (not (member name shown)))
              (push name shown)
              (insert "    ")
              (yc-insert-button name (lambda () (yc-recipe-var recipe name))
                                "Show the history of this variable")
              (insert (make-string (max 1 (- 26 (length name))) ?\s)
                      (yc-recipe--one-line value 100) "\n")))))

      (let ((tasks (yc-nav--parse-grep
                    (or (cdr (assoc "tasks" sections)) ""))))
        (when tasks
          (insert "\n")
          (yc-insert-heading "Tasks and functions this recipe defines or changes")
          (dolist (hit tasks)
            (let* ((text (nth 2 hit))
                   (name (and (string-match
                               "\\([A-Za-z_][A-Za-z0-9_+-]*\\)\\(\\(?::[^ (]+\\)*\\) *("
                               text)
                              (match-string 1 text)))
                   (suffix (and name (match-string 2 text)))
                   (inactive (cl-remove-if
                              (lambda (o)
                                (or (member o '("append" "prepend" "remove"))
                                    (member o overrides)))
                              (split-string (or suffix "") ":" t))))
              (when name
                (insert "    ")
                (yc-insert-button (concat name suffix)
                                  (lambda () (yc-recipe-task recipe name))
                                  "Show every piece of this function")
                (insert (make-string (max 1 (- 30 (length name)
                                             (length suffix)))
                                     ?\s))
                (yc-insert-file-link project (nth 0 hit) (nth 1 hit))
                (insert "  " (yc-layer-tag project (nth 0 hit)))
                (when inactive
                  (insert "  " (propertize
                                (format "(NOT ACTIVE: %s)"
                                        (string-join inactive ", "))
                                'face 'warning)))
                (insert "\n"))))))

      (let ((entries (yc-recipe--src-uri (funcall get "SRC_URI"))))
        (when entries
          (insert "\n")
          (yc-insert-heading "Sources")
          (yc-recipe--insert-sources
           project entries
           (yc-recipe--parse-sources (or (cdr (assoc "sources" sections))
                                         "")))))

      (let ((packages (split-string
                       (string-join (funcall section "packages") " ")
                       " " t)))
        (when packages
          (insert "\n")
          (yc-insert-heading "Packages")
          (let ((installed (cl-remove-if-not
                            (lambda (p) (yc-image-installed-p project p))
                            packages)))
            (dolist (p installed)
              (insert "    ")
              (yc-insert-button p (lambda () (yc-package-info p))
                                "Show the package and why it is installed")
              (insert (propertize "  in the image\n" 'face 'success)))
            (let ((rest (cl-set-difference packages installed :test #'equal)))
              (when rest
                (insert (propertize
                         (concat "    "
                                 (if installed "also built: " "")
                                 (yc-recipe--one-line (string-join rest " ")
                                                      110)
                                 "\n")
                         'face 'shadow)))))))

      (insert "\n")
      (yc-insert-heading "Build")
      (when workdir
        (insert "    work directory  ")
        (yc-insert-button (yc-short-path project workdir)
                          (lambda ()
                            (dired (yc--remote
                                    project
                                    (file-name-as-directory workdir)))))
        (insert "\n"))
      (let ((logs (funcall section "logs")))
        (if (null logs)
            (insert (propertize "    no task logs: not built here, restored \
from sstate, or removed by rm_work\n"
                                'face 'shadow))
          (insert "    task logs, newest first\n")
          (dolist (log logs)
            (insert "      ")
            (yc-insert-button
             log (lambda ()
                   (yc-nav--open-log project (concat temp "/" log))))
            (insert "\n")))))))

;;;###autoload
(defun yc-recipe-info (recipe)
  "Show an overview of RECIPE as bitbake sees it.
Shows the recipe file and its layer, the bbappends in the order they
apply, included files and inherited classes, key variables with links
to their histories, the tasks the recipe defines or changes, where its
sources come from, the packages it produces and its task logs."
  (interactive (list (yc-recipe--read (yc-current-project)
                                      "Overview of recipe")))
  (yc-recipe--draw-info (yc-current-project) recipe))

;;;###autoload
(defun yc-recipe-env (recipe &optional variable)
  "Show the whole of `bitbake -e RECIPE', at VARIABLE if given.
The buffer lists every variable with its history, then every function."
  (interactive (list (yc-recipe--read (yc-current-project)
                                      "Environment of recipe")))
  (let* ((project (yc-current-project))
         (source (yc-recipe-env-buffer project recipe))
         (pos (and variable
                   (gethash variable (buffer-local-value 'yc-recipe--env-index
                                                         source))))
         (buffer (get-buffer-create (format "*yc-env: %s*" recipe))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert-buffer-substring source))
      (let ((inhibit-message t)
            (message-log-max nil))
        (delay-mode-hooks (sh-mode)))
      (setq buffer-read-only t
            yc-view-project project
            yc-view-recipe recipe)
      (goto-char (or pos (point-min))))
    (pop-to-buffer-same-window buffer)))

;;;; Layers

;;;###autoload
(defun yc-layers-show (project)
  "List the layers of PROJECT with their priorities, and shadowed recipes.
A recipe that exists in two layers is built from the layer with the
higher priority; the other copy is silently ignored."
  (interactive (list (yc-current-project)))
  (let ((layers (yc-layers project))
        (overlayed (yc--cache-get project 'overlayed)))
    (yc-with-view "*yc-layers*" project
      (setq yc-view-redraw (lambda (again)
                             (when again (yc--cache-drop project 'layers))
                             (yc-layers-show project)))
      (insert (propertize "Layers" 'face 'info-title-2)
              "  of " project "\n\n")
      (yc-insert-heading (format "    %-28s %8s  %s" "Layer" "Priority" "Path"))
      (dolist (layer layers)
        (insert (format "    %-28s %8d  " (nth 0 layer) (nth 2 layer)))
        (yc-insert-button (nth 1 layer)
                          (lambda ()
                            (dired (yc--remote
                                    project
                                    (file-name-as-directory (nth 1 layer))))))
        (insert "\n"))
      (insert "\n")
      (yc-insert-heading "Recipes that shadow a copy in another layer")
      (if (null overlayed)
          (insert (propertize "    (none)\n" 'face 'shadow))
        (dolist (entry overlayed)
          (insert "    ")
          (yc-insert-button (car entry)
                            (lambda () (yc-recipe-visit (car entry))))
          (insert "  used from "
                  (propertize (car (cadr entry)) 'face 'font-lock-type-face)
                  (format " (%s)" (cadr (cadr entry))))
          (dolist (other (cddr entry))
            (insert ", ignoring "
                    (propertize (car other) 'face 'warning)
                    (format " (%s)" (cadr other))))
          (insert "\n"))))))

(defconst yc-layers--globs
  '("*.bb" "*.bbappend" "*.bbclass" "*.inc" "*.conf" "*.cfg" "*.scc" "*.wks"
    "*.wks.in")
  "The files in a layer that are metadata rather than payload.")

;;;###autoload
(defun yc-layers-grep (pattern &optional everything)
  "Search the metadata of every layer for PATTERN.
With consult this is `consult-grep' across the layers, limited to
recipes, bbappends, classes, includes and configuration; without it,
PATTERN is an extended regexp and the hits are shown through xref.  With
a prefix argument (EVERYTHING) all files are searched, not only
metadata: scripts, unit files and patches too."
  (interactive
   (list (let ((default (or (and (use-region-p)
                                 (buffer-substring-no-properties
                                  (region-beginning) (region-end)))
                            (thing-at-point 'symbol t))))
           (if (fboundp 'consult-grep)
               default
             (read-string (format-prompt "Search the layers for" default)
                          nil nil default)))
         current-prefix-arg))
  (let* ((project (yc-current-project))
         (layers (or (mapcar #'cadr (yc-layers project))
                     (user-error "No layers known for %s" project)))
         (includes (unless everything
                     (mapcar (lambda (g) (concat "--include=" g))
                             yc-layers--globs))))
    (yc--ensure-reachable project)
    ;; `consult-grep' may only be an autoload; its variables are not
    ;; bound until consult itself is loaded.
    (if (and (fboundp 'consult-grep) (require 'consult nil t))
        ;; grep prints the paths it was given and consult opens them
        ;; relative to `default-directory'.  An absolute path would
        ;; name a file on this machine, so search from the directory
        ;; the layers share, with paths relative to it.
        (let* ((parent (or (file-name-directory (try-completion "" layers))
                           "/"))
               (default-directory
                (concat (file-remote-p (yc-project-root project)) parent))
               (consult-grep-args
                (append (ensure-list consult-grep-args)
                        '("-R" "--exclude-dir=.git")
                        includes)))
          (consult-grep (mapcar (lambda (layer)
                                  (file-relative-name layer parent))
                                layers)
                        pattern))
      (let ((hits (yc-nav--grep
                   project
                   (format "grep -RnE --exclude-dir=.git %s -- %s %s 2>/dev/null"
                           (mapconcat #'yc--q includes " ")
                           (yc--q pattern)
                           (concat "\\\n" (yc--q-lines layers))))))
        (unless hits (user-error "Nothing in the layers matches %s" pattern))
        (yc-show-hits project hits)))))

;;;; Task signatures

(defvar yc-bitbake-task-history nil)

(defconst yc-bitbake--tasks
  '("build" "fetch" "unpack" "patch" "configure" "compile" "install"
    "package" "deploy" "listtasks" "clean" "cleansstate")
  "Tasks offered when the recipe's own are not known.")

(defun yc-bitbake--script (project arguments)
  "Shell text that runs bitbake with ARGUMENTS in PROJECT's environment."
  (concat (yc--script-head project)
          (yc--env-function project)
          "yc_env >/dev/null 2>&1 || { echo 'ERROR: cannot set up the \
bitbake environment'; exit 1; }
cd \"$YC_ROOT\"\n"
          arguments "\n"))

(defun yc-bitbake--tasks (project recipe)
  "Task names to offer for RECIPE, without the do_ prefix."
  (let ((buffer (yc-recipe-env-buffer project recipe nil t)))
    (if buffer
        (delete-dups
         (append '("build")
                 (delq nil
                       (mapcar (lambda (f)
                                 (and (string-prefix-p "do_" (car f))
                                      (not (string-suffix-p "_setscene"
                                                            (car f)))
                                      (substring (car f) 3)))
                               (yc-recipe--functions buffer)))))
      yc-bitbake--tasks)))

;;;###autoload
(defun yc-bitbake-diffsigs (recipe task)
  "Show why TASK of RECIPE ran again, with `bitbake-diffsigs'.
It compares the two most recent signatures of the task and lists the
variables and dependencies that differ between them."
  (interactive
   (let* ((project (yc-current-project))
          (recipe (yc-recipe--read project "Signatures of recipe")))
     (list recipe
           (completing-read (format-prompt "Task" "compile")
                            (yc-bitbake--tasks project recipe)
                            nil nil nil 'yc-bitbake-task-history "compile"))))
  (let ((project (yc-current-project))
        (task (string-remove-prefix "do_" task)))
    (message "bitbake-diffsigs -t %s %s..." recipe task)
    (yc--async
     project
     (yc-bitbake--script project
                         (format "bitbake-diffsigs -t %s %s 2>/dev/null"
                                 (yc--q recipe) (yc--q task)))
     (lambda (_rc output)
       (message nil)
       ;; Drop messages about connecting to the bitbake server.
       (setq output (replace-regexp-in-string
                     "^NOTE: \\(?:Reconnecting\\|Retrying\\|Starting\\) .*\n" ""
                     (ansi-color-apply output)))
       (yc-with-view "*yc-diffsigs*" project
         (setq yc-view-recipe recipe
               yc-view-redraw (lambda (_) (yc-bitbake-diffsigs recipe task)))
         (insert (propertize (format "do_%s" task) 'face 'info-title-2)
                 "  in " recipe "    "
                 (propertize "bitbake-diffsigs, two latest signatures\n\n"
                             'face 'shadow)
                 (if (string-blank-p output)
                     "Nothing to show: the task has not run twice with \
different signatures here.\n"
                   output)))))))

(provide 'yc-recipe)
;;; yc-recipe.el ends here
