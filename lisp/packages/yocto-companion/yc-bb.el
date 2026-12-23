;;; yc-bb.el --- Find your way from a recipe file  -*- lexical-binding: t -*-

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

;; `yc-bb-mode' is a minor mode for recipes, bbappends, classes and
;; includes that belong to a yocto-companion project.  It makes the
;; xref commands work in bitbake files.  `xref-find-definitions' goes:
;;
;;   on a class after `inherit'      the .bbclass file
;;   on a `require' or `include'     the file it names
;;   on a file:// entry              the copy bitbake unpacks (and the
;;                                   copies it shadows)
;;   on a variable                   every place that sets it for this
;;                                   recipe, in the order applied
;;   on a task or function           every piece of it
;;   on a recipe or package name     the recipe
;;
;; `xref-find-references' searches the layers.  With `consult-xref' as
;; the xref front end the results come with preview, and `embark-export'
;; turns them into a grep buffer.
;;
;; Eldoc shows the value of the variable at point once another command
;; has run `bitbake -e' for the recipe.  Eldoc itself never contacts the
;; remote.

;;; Code:

(require 'yocto-companion)
(require 'yc-nav)
(require 'yc-recipe)
(require 'xref)

(declare-function yc-image--pkgdata-recipe "yc-image")

;;;; What is at point

(defun yc-bb--token ()
  "The run of non-blank, non-quote characters around point."
  (save-excursion
    (let ((start (progn (skip-chars-backward "^ \t\n\"'") (point))))
      (skip-chars-forward "^ \t\n\"'")
      (buffer-substring-no-properties start (point)))))

(defun yc-bb--thing-at-point ()
  "Classify what is at point in a bitbake file.
Return (KIND . NAME), where KIND is one of `source', `class', `file',
`variable', `task' and `name', or nil."
  (let ((line (buffer-substring-no-properties (line-beginning-position)
                                              (line-end-position)))
        (token (yc-bb--token))
        (symbol (thing-at-point 'symbol t))
        (variable (yc-variable-at-point)))
    (cond
     ((string-match "\\`file://\\([^;]+\\)" token)
      (cons 'source (match-string 1 token)))
     ((string-match "\\`[ \t]*\\(?:require\\|include\\|include_all\\)[ \t]+\\(.+?\\)[ \t]*\\'"
                    line)
      (cons 'file (match-string 1 line)))
     ((and (string-match-p "\\`[ \t]*\\(?:inherit\\(?:_defer\\)?[ \t]\\|INHERIT[ \t]*[+:.?]*=\\)"
                           line)
           (not (member token '("inherit" "inherit_defer" "INHERIT" "")))
           (string-match-p "\\`[A-Za-z0-9_+.-]+\\'" token))
      (cons 'class token))
     (variable (cons 'variable variable))
     ((null symbol) nil)
     ((or (string-match-p "\\`do_[A-Za-z0-9_]+" symbol)
          (save-excursion
            (skip-chars-forward "A-Za-z0-9_.+:-")
            (looking-at-p "[ \t]*([ \t]*)")))
      (cons 'task (car (split-string symbol ":"))))
     (t (cons 'name symbol)))))

;;;; Finding things

(defun yc-bb--project ()
  (or (yc--buffer-project)
      (user-error "This file is not in the layers of a yocto-companion project")))

(defun yc-bb--existing (project patterns)
  "Return the remote files that match shell PATTERNS, in order.
PATTERNS are already quoted for the shell where they need to be."
  (split-string
   (cdr (yc--call project
                  (format "for f in \\\n%s\ndo [ -f \"$f\" ] && echo \"$f\"; done"
                          (string-join patterns " \\\n"))))
   "\n" t))

(defun yc-bb--glob (path)
  "Quote PATH for the shell, turning each ${...} into a wildcard."
  (mapconcat #'yc--q (split-string path "\\${[^}]*}") "*"))

(defun yc-bb--class (project name)
  "Locate class NAME in the layers of PROJECT, as hits."
  (mapcar (lambda (file) (list file 1 (format "class %s" name)))
          (yc-bb--existing
           project
           (cl-loop for layer in (mapcar #'cadr (yc-layers project))
                    nconc (cl-loop for dir in '("classes-recipe"
                                                "classes-global" "classes")
                                   collect (yc--q (format "%s/%s/%s.bbclass"
                                                          layer dir name)))))))

(defun yc-bb--include (project path)
  "Locate the file a require or include line names with PATH, as hits.
bitbake looks next to the including file and then along BBPATH."
  (let* ((path (string-trim path "[\"' \t]+" "[\"' \t]+"))
         (here (and buffer-file-name
                    (file-name-directory (yc--local buffer-file-name))))
         (bases (if (file-name-absolute-p path)
                    '("")
                  (append (and here (list here))
                          (mapcar (lambda (l) (concat (cadr l) "/"))
                                  (yc-layers project))))))
    (mapcar (lambda (file) (list file 1 path))
            (delete-dups
             (yc-bb--existing
              project
              (mapcar (lambda (base) (yc-bb--glob (concat base path)))
                      bases))))))

(defun yc-bb--source (project name)
  "Locate file://NAME for the current recipe, as hits."
  (let* ((recipe (yc-context-recipe project))
         (paths (if recipe
                    (yc-recipe-source-file project recipe name)
                  (and buffer-file-name
                       (split-string
                        (cdr (yc--call
                              project
                              (format "find -L %s -path %s -not -path '*/.git/*' \
2>/dev/null"
                                      (yc--q (directory-file-name
                                              (file-name-directory
                                               (yc--local buffer-file-name))))
                                      (yc--q (concat "*/" name)))))
                        "\n" t))))
         (first t))
    (mapcar (lambda (file)
              (prog1 (list file 1
                           (cond ((null recipe) name)
                                 (first (format "%s: the copy %s unpacks"
                                                name recipe))
                                 (t (format "%s: shadowed" name))))
                (setq first nil)))
            paths)))

(defun yc-bb--layers-grep (project regexp)
  "Search the metadata of PROJECT's layers for extended REGEXP, as hits."
  (yc-nav--grep
   project
   (format "grep -RnE --exclude-dir=.git %s -- %s %s 2>/dev/null"
           (mapconcat (lambda (g) (yc--q (concat "--include=" g)))
                      yc-layers--globs " ")
           (yc--q regexp)
           (concat "\\\n" (yc--q-lines (mapcar #'cadr (yc-layers project)))))))

(defun yc-bb--variable (project name)
  "Locate what sets variable NAME, as hits.
With a current recipe that is its history; without one, every
assignment in the layers."
  (let ((recipe (yc-context-recipe project)))
    (or (and recipe
             (yc-recipe-var-locations project recipe name))
        (yc-bb--layers-grep
         project
         (format "^[ \t]*(export +)?%s(:[^ =\\[]+)*(\\[[^]]+\\])? *(\\?\\?|[?:+.])?=[+.]?"
                 (regexp-quote name))))))

(defun yc-bb--task (project name)
  "Locate the pieces of task or function NAME, as hits."
  (let ((recipe (yc-context-recipe project)))
    (or (and recipe (yc-recipe-task-locations project recipe name))
        (yc-bb--layers-grep project (yc-recipe--task-regexp name)))))

(defun yc-bb--name (project name)
  "Locate the recipe that NAME, a recipe or a package, comes from, as hits."
  (let* ((recipes (yc-recipes project))
         (pn (cond ((assoc name recipes) name)
                   ((yc-image--pkgdata-recipe project name))))
         (entry (and pn (assoc pn recipes) (yc-nav--recipe project pn))))
    (when entry
      (cons (list (car entry) 1
                  (if (equal pn name)
                      (format "recipe %s" pn)
                    (format "recipe %s, which builds package %s" pn name)))
            (mapcar (lambda (append) (list append 1 (format "bbappend of %s" pn)))
                    (cdr entry))))))

(defun yc-bb--definitions (project thing)
  "Hits for THING, a (KIND . NAME) from `yc-bb--thing-at-point'."
  (pcase thing
    (`(source . ,name) (yc-bb--source project name))
    (`(file . ,path) (yc-bb--include project path))
    (`(class . ,name) (yc-bb--class project name))
    (`(variable . ,name) (yc-bb--variable project name))
    (`(task . ,name) (yc-bb--task project name))
    (`(name . ,name) (or (yc-bb--name project name)
                         (yc-bb--class project name)))))

;;;; xref backend

(defun yc-bb--xref-backend ()
  "Return the xref backend for this buffer if it belongs to a project."
  (and (yc--buffer-project) 'yc-bb))

(cl-defmethod xref-backend-identifier-at-point ((_backend (eql 'yc-bb)))
  (let ((thing (yc-bb--thing-at-point)))
    (and thing (propertize (cdr thing) 'yc-kind (car thing)))))

(cl-defmethod xref-backend-identifier-completion-table ((_backend (eql 'yc-bb)))
  (let* ((project (yc--buffer-project))
         (recipe (and project (yc-context-recipe project)))
         (buffer (and recipe (yc-recipe-env-buffer project recipe nil t))))
    (and buffer (buffer-local-value 'yc-recipe--env-index buffer))))

(defun yc-bb--classify (identifier)
  "Turn IDENTIFIER, taken from point or typed by the user, into a thing."
  (cons (or (get-text-property 0 'yc-kind identifier)
            (cond ((let ((case-fold-search nil))
                     (string-match-p "\\`do_" identifier))
                   'task)
                  ((let ((case-fold-search nil))
                     (and (string-match-p "[A-Z]" identifier)
                          (not (string-match-p "[a-z]" identifier))))
                   'variable)
                  (t 'name)))
        (substring-no-properties identifier)))

(cl-defmethod xref-backend-definitions ((_backend (eql 'yc-bb)) identifier)
  (let ((project (yc-bb--project)))
    (yc-xref-items project
                   (yc-bb--definitions project (yc-bb--classify identifier)))))

(cl-defmethod xref-backend-references ((_backend (eql 'yc-bb)) identifier)
  (let ((project (yc-bb--project))
        (name (substring-no-properties identifier)))
    (yc-xref-items
     project
     (yc-bb--layers-grep
      project
      (format "(^|[^A-Za-z0-9_-])%s([^A-Za-z0-9_-]|$)" (regexp-quote name))))))

;;;; Eldoc

(defun yc-bb-eldoc (callback &rest _)
  "Report the value of the bitbake variable at point through CALLBACK.
Uses only an environment that is already cached; never runs bitbake."
  (let* ((variable (yc-variable-at-point))
         (project (and variable (yc--buffer-project)))
         (recipe (and project (yc-context-recipe project)))
         (buffer (and recipe
                      (ignore-errors
                        (yc-recipe-env-buffer project recipe nil t))))
         (value (and buffer (yc-recipe--get buffer variable))))
    (when value
      (funcall callback
               (format "%s  %s"
                       (yc-recipe--one-line value 300)
                       (propertize (format "(in %s)" recipe) 'face 'shadow))
               :thing variable
               :face 'font-lock-variable-name-face))))

;;;; The mode

(defun yc-bb-variable-history ()
  "Show the history of the variable at point, or of one you name."
  (interactive)
  (let* ((project (yc-bb--project))
         (recipe (yc-recipe--read project "Variable of recipe")))
    (yc-recipe-var recipe (yc-read-variable project recipe))))

(defvar-keymap yc-bb-mode-map
  :doc "Keymap for `yc-bb-mode'."
  "C-c C-v" #'yc-bb-variable-history
  "C-c C-t" #'yc-recipe-task
  "C-c C-i" #'yc-recipe-info
  "C-c C-s" #'yc-recipe-sources
  "C-c C-e" #'yc-recipe-env
  "C-c C-a" #'yc-recipe-bbappends)

;;;###autoload
(define-minor-mode yc-bb-mode
  "Minor mode for bitbake files in a yocto-companion project.
\\<yc-bb-mode-map>\\[xref-find-definitions] follows what is at point: \
a class after inherit, a required
file, a file:// entry, a variable (to every place that sets it for this
recipe), a task (to every piece of it) or a recipe name.
\\[xref-find-references] searches the layers.  Eldoc shows the value of \
the variable
at point once the recipe's environment has been fetched.

\\{yc-bb-mode-map}"
  :lighter " yc"
  (if yc-bb-mode
      (progn
        (add-hook 'xref-backend-functions #'yc-bb--xref-backend nil t)
        (add-hook 'eldoc-documentation-functions #'yc-bb-eldoc nil t))
    (remove-hook 'xref-backend-functions #'yc-bb--xref-backend t)
    (remove-hook 'eldoc-documentation-functions #'yc-bb-eldoc t)))

(provide 'yc-bb)
;;; yc-bb.el ends here
