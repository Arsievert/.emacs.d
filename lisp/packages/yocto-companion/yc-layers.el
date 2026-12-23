;;; yc-layers.el --- Layers and recipes for yocto-companion  -*- lexical-binding: t -*-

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

;; The layers of a project and the recipes in them, as `bitbake-layers'
;; reports them.  The answer is cached; `bitbake-layers show-layers' is
;; asked once per session to see whether it still holds.

;;; Code:

(require 'yc-core)

;;;; Asking bitbake-layers

(defun yc--layers-script-head (project)
  "Shell text that enters PROJECT's bitbake environment and lists its layers.
The list is what `bitbake-layers show-layers' prints, followed by the
real path of each layer."
  (concat
   (yc--bitbake-preamble project)
   "echo '@@yc-section layers'
layers=$(bitbake-layers show-layers 2>/dev/null)
printf '%s\\n' \"$layers\"
echo '@@yc-section realpaths'
printf '%s\\n' \"$layers\" | awk '$2 ~ /^\\// { print $2 }' | while read -r p; do
  echo \"$p $(readlink -f \"$p\" 2>/dev/null)\"
done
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

;;;; Parsing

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
      (when (string-match "\\`\\([^ /=]+\\) +\\(/[^ ]*\\) +\\([0-9]+\\) *\\'" line)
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

;;;; The index

(defun yc--sections-layers (sections)
  "The layers in SECTIONS, the parsed output of a layers or recipes script."
  (yc--parse-layers (or (cdr (assoc "layers" sections)) "")
                    (cdr (assoc "realpaths" sections))))

(defun yc--recipes-ingest (project output)
  (let* ((sections (yc--sections output))
         (layers (yc--sections-layers sections))
         (recipes (and (assoc "end" sections)
                       (yc--parse-recipes (cdr (assoc "recipes" sections))
                                          (cdr (assoc "appends" sections))))))
    ;; An empty list means bitbake-layers failed.  Do not save it, or
    ;; no recipe would be found until a refresh.
    (when layers
      (puthash (cons (yc-project-root project) 'layers-checked) t yc--memory)
      (yc--cache-put project 'layers layers))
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
    (unless (gethash key yc--memory)
      (puthash key t yc--memory)
      (message "yocto-companion: checking the layers of %s (bitbake-layers \
show-layers)..." project)
      (let ((layers (ignore-errors
                      (yc--sections-layers
                       (yc--sections
                        (cdr (yc--call project
                                       (yc--layers-script project))))))))
        (message nil)
        (and layers
             (not (equal layers (yc--cache-get project 'layers)))
             (yc--cache-put project 'layers layers))))))

(defun yc-recipes (project)
  "Return the recipe index for PROJECT, running bitbake-layers if needed.
It is needed the first time, and when `bitbake-layers show-layers'
lists other layers than the saved ones.  If bitbake-layers fails the
saved index stays in use."
  (let ((data (yc--cache-get project 'recipes 'yc--none)))
    (if (not (or (eq data 'yc--none) (yc--layers-changed-p project)))
        data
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

;;;; Searching the layers

(defconst yc-layers--globs
  '("*.bb" "*.bbappend" "*.bbclass" "*.inc" "*.conf" "*.cfg" "*.scc" "*.wks"
    "*.wks.in")
  "The files in a layer that are metadata rather than payload.")

(defun yc-layers--grep (project regexp &optional everything)
  "Search the layers of PROJECT for extended REGEXP, as hits.
The metadata is searched, or every file with EVERYTHING."
  (yc--grep
   project
   (format "grep -RnE --exclude-dir=.git %s -- %s %s 2>/dev/null"
           (if everything
               ""
             (mapconcat (lambda (glob) (yc--q (concat "--include=" glob)))
                        yc-layers--globs " "))
           (yc--q regexp)
           (concat "\\\n" (yc--q-lines (mapcar #'cadr (yc-layers project)))))))

;;;; The layer of a file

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

(defun yc-layer-tag (project path)
  "The name of the layer PATH is in, formatted for display, or \"\"."
  (let ((layer (yc-layer-of project path)))
    (if layer (propertize (car layer) 'face 'font-lock-type-face) "")))

(provide 'yc-layers)
;;; yc-layers.el ends here
