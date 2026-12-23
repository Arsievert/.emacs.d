;;; yc-image.el --- Trace the contents of a built image  -*- lexical-binding: t -*-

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

;; Traces something found on the target (a wrong file, a service that
;; does not start, an unexpected package) back to the layers.  This file
;; indexes one image (its manifest, the packaging data of every
;; installed package and a listing of the root filesystem bitbake
;; assembled) and answers from that index:
;;
;;   `yc-whence'        which package and recipe put a file in the image,
;;                      and where the recipe mentions it
;;   `yc-package-info'  what a package contains, and the chain of
;;                      dependencies that pulled it into the image
;;   `yc-unit'          a systemd unit: who ships it, whether and why it
;;                      is enabled, and the drop-ins that change it
;;
;; Nothing here runs bitbake.  The index is built with one remote
;; command and cached until `yc-refresh'.

;;; Code:

(require 'yocto-companion)
(require 'yc-nav)

(declare-function yc-recipe-var "yc-recipe")
(declare-function yc-recipe-task "yc-recipe")
(declare-function yc-recipe-info "yc-recipe")
(declare-function yc-recipe-sources "yc-recipe")
(declare-function yc-recipe--fontify "yc-recipe")
(declare-function yc-layers-grep "yc-recipe")

;;;; Which image

(defun yc-image--parse-list (text)
  "Parse a listing of TMPDIR/work/ARCH/IMAGE/PV/rootfs directories in TEXT.
Return an alist of (IMAGE . WORKDIR)."
  (let (result)
    (dolist (line (split-string text "\n" t))
      (when (string-match "\\`\\(.*/work/[^/]+/\\([^/]+\\)/[^/]+\\)/rootfs/?\\'"
                          line)
        (push (cons (match-string 2 line) (match-string 1 line)) result)))
    (nreverse result)))

(defun yc-image--list (project)
  "Images of PROJECT that have a root filesystem, as (IMAGE . WORKDIR).
One remote command per session."
  (let ((key (cons (yc-project-root project) 'images)))
    (or (gethash key yc--memory)
        (puthash key
                 (yc-image--parse-list
                  (cdr (yc--call
                        project
                        (format "ls -d %s/work/*/*/*/rootfs 2>/dev/null"
                                (yc--q (yc--need-var project "TMPDIR"))))))
                 yc--memory))))

(defun yc-image-current (project)
  "The image of PROJECT that the image commands use.
That is the only one built, or the one chosen with `yc-image-select';
otherwise the user is asked."
  (let ((images (or (yc-image--list project)
                    (user-error "No image has been built in %s: there is no \
rootfs under %s/work" project (yc-var project "TMPDIR"))))
        (saved (yc--cache-get project 'current-image)))
    (cond ((assoc saved images) saved)
          ((null (cdr images))
           ;; Save the choice so later sessions do not ask the remote.
           (yc--cache-put project 'current-image (caar images)))
          (t (yc-image-select project)))))

;;;###autoload
(defun yc-image-select (project)
  "Choose which image of PROJECT the image commands use."
  (interactive (list (yc-current-project)))
  (let* ((images (or (yc-image--list project)
                     (user-error "No image has been built in %s" project)))
         (image (completing-read "Image: " images nil t)))
    (yc--cache-put project 'current-image image)
    image))

;;;; The index

(defun yc-image--script (project image workdir)
  (concat
   (format "W=%s\nP=%s\nD=%s\nIMG=%s\nM=%s\n"
           (yc--q workdir)
           (yc--q (or (yc-var project "PKGDATA_DIR")
                      (format "%s/pkgdata/%s" (yc--need-var project "TMPDIR")
                              (yc-var project "MACHINE"))))
           (yc--q (or (yc-var project "DEPLOY_DIR_IMAGE") ""))
           (yc--q image)
           (yc--q (or (yc-var project "MACHINE") "")))
   "[ -d \"$W/rootfs\" ] || { echo '@@yc-error no rootfs'; exit 0; }
m=$(ls -t \"$D\"/\"$IMG\"-\"$M\"*.manifest 2>/dev/null | head -1)
[ -n \"$m\" ] || m=$(ls -t \"$D\"/\"$IMG\"-*.manifest 2>/dev/null | head -1)
echo '@@yc-section manifest'
[ -n \"$m\" ] && cat \"$m\"
echo '@@yc-section roots'
cat \"$W/image_initial_manifest\" 2>/dev/null
echo '@@yc-section pkgdata'
[ -n \"$m\" ] && ( cd \"$P/runtime-reverse\" 2>/dev/null && awk '
{ i = index($0, \": \"); if (!i) next
  k = substr($0, 1, i - 1); v = substr($0, i + 2)
  j = index(k, \":\"); b = j ? substr(k, 1, j - 1) : k
  if (b ~ /^(PN|PV|PKG|RDEPENDS|RRECOMMENDS|RPROVIDES|FILES_INFO|pkg_postinst|pkg_postinst_ontarget|SUMMARY)$/)
    print FILENAME \"\\t\" b \"\\t\" (j ? substr(k, j + 1) : \"\") \"\\t\" v }
' $(awk '{print $1}' \"$m\") 2>/dev/null )
echo '@@yc-section rootfs'
( cd \"$W/rootfs\" && find . -mindepth 1 \\( -type f -o -type l \\) -printf '%P\\t%l\\n' )
echo '@@yc-section end'
"))

(defun yc-image--names (value)
  "Split a dependency list VALUE into names, dropping version constraints."
  (split-string (replace-regexp-in-string " +([^)]*)" "" (or value ""))
                "[ \t]+" t))

(defun yc-image--files (json)
  "Return the paths in a FILES_INFO JSON object, sorted."
  (let (paths)
    (condition-case nil
        (maphash (lambda (k _) (push k paths))
                 (json-parse-string json))
      (error
       (let ((start 0))
         (while (string-match "\"\\(/[^\"]*\\)\": *[0-9]+" json start)
           (setq start (match-end 0))
           (push (match-string 1 json) paths)))))
    (sort paths #'string<)))

(defun yc-image--unescape (script)
  "Turn the \\n, \\t and \\\" bitbake writes in a stored script back into text."
  (replace-regexp-in-string
   "\\\\\\([nt\"\\\\]\\)"
   (lambda (m) (pcase (aref m 1) (?n "\n") (?t "\t") (?\" "\"") (_ "\\")))
   script t t))

(defun yc-image--parse (output)
  "Build the index of an image from the indexing script's OUTPUT.
Return a plist, or nil if the output is not complete."
  (let ((sections (yc--sections output))
        (table (make-hash-table :test #'equal))
        packages roots rootfs)
    (when (assoc "end" sections)
      (dolist (line (split-string (cdr (assoc "manifest" sections)) "\n" t))
        (let ((f (split-string line " " t)))
          (when (car f)
            (let ((entry (list (car f) :arch (nth 1 f) :version (nth 2 f))))
              (puthash (car f) entry table)
              (push entry packages)))))
      (dolist (line (split-string (cdr (assoc "pkgdata" sections)) "\n" t))
        (when (string-match "\\`\\([^\t]+\\)\t\\([^\t]+\\)\t\\([^\t]*\\)\t\\(.*\\)\\'"
                            line)
          (let* ((entry (gethash (match-string 1 line) table))
                 (key (match-string 2 line))
                 (sub (match-string 3 line))
                 (value (match-string 4 line))
                 (put (lambda (prop v)
                        (setcdr entry (plist-put (cdr entry) prop v)))))
            (when entry
              (unless (string-empty-p sub) (funcall put :pkg sub))
              (pcase key
                ("PN" (funcall put :pn value))
                ("PV" (funcall put :pv value))
                ("SUMMARY" (funcall put :summary value))
                ("RDEPENDS" (funcall put :rdepends (yc-image--names value)))
                ("RRECOMMENDS"
                 (funcall put :rrecommends (yc-image--names value)))
                ("RPROVIDES" (funcall put :rprovides (yc-image--names value)))
                ("FILES_INFO" (funcall put :files (yc-image--files value)))
                ((or "pkg_postinst" "pkg_postinst_ontarget")
                 (funcall put :postinst
                          (concat (plist-get (cdr entry) :postinst)
                                  (yc-image--unescape value)))))))))
      (dolist (line (split-string (or (cdr (assoc "roots" sections)) "")
                                  "\n" t))
        (when (string-match "\\`[a-z]+,\\(.+\\)\\'" line)
          (push (match-string 1 line) roots)))
      (dolist (line (split-string (cdr (assoc "rootfs" sections)) "\n" t))
        (when (string-match "\\`\\([^\t]+\\)\t\\(.*\\)\\'" line)
          (push (cons (concat "/" (match-string 1 line))
                      (let ((link (match-string 2 line)))
                        (and (not (string-empty-p link)) link)))
                rootfs)))
      (list :packages (nreverse packages)
            :roots (nreverse roots)
            :rootfs (sort rootfs (lambda (a b) (string< (car a) (car b))))
            :time (format-time-string "%F %R")))))

(defun yc-image--kind (image)
  (intern (concat "image-" image)))

(defun yc-image-index (project &optional image)
  "Return the index of IMAGE (default: the current one) of PROJECT.
A plist with :image, :workdir, :packages, :roots, :rootfs and :time.
Built with one remote command the first time."
  (let* ((image (or image (yc-image-current project)))
         (kind (yc-image--kind image)))
    (or (yc--cache-get project kind)
        (let* ((workdir (or (cdr (assoc image (yc-image--list project)))
                            (user-error "Image %s has no rootfs" image)))
               (_ (message "yocto-companion: indexing image %s..." image))
               (output (cdr (yc--call project (yc-image--script
                                               project image workdir))))
               (index (or (yc-image--parse output)
                          (user-error "Could not index image %s: %s" image
                                      (or (yc--marker output "error")
                                          "no output")))))
          (message nil)
          (yc--cache-put project kind
                         (append (list :image image :workdir workdir)
                                 index))))))

(defun yc-image--tables (project index)
  "Lookup tables over INDEX, built once per session.
Return a plist: :owner maps a path to the package that ships it,
:resolve a name used in a dependency to the installed package, :package
a package name to its entry, :needed-by a package to its dependents as
\(NAME . KIND), and :links a path to its symlink target."
  (let ((key (list (yc-project-root project) 'image-tables
                   (plist-get index :image) (plist-get index :time))))
    (or (gethash key yc--memory)
        (let ((owner (make-hash-table :test #'equal))
              (resolve (make-hash-table :test #'equal))
              (package (make-hash-table :test #'equal))
              (needed-by (make-hash-table :test #'equal))
              (links (make-hash-table :test #'equal)))
          (dolist (entry (plist-get index :packages))
            (let ((name (car entry)) (plist (cdr entry)))
              (puthash name entry package)
              (dolist (file (plist-get plist :files))
                (puthash file name owner))
              (dolist (alias (plist-get plist :rprovides))
                (puthash alias name resolve))))
          ;; A package's real name wins over a name another one provides.
          (dolist (entry (plist-get index :packages))
            (when (plist-get (cdr entry) :pkg)
              (puthash (plist-get (cdr entry) :pkg) (car entry) resolve)))
          (dolist (entry (plist-get index :packages))
            (puthash (car entry) (car entry) resolve))
          (dolist (entry (plist-get index :packages))
            (pcase-dolist (`(,prop . ,kind) '((:rdepends . depends)
                                              (:rrecommends . recommends)))
              (dolist (dep (plist-get (cdr entry) prop))
                (let ((to (gethash dep resolve)))
                  (when (and to (not (equal to (car entry)))
                             (not (assoc (car entry) (gethash to needed-by))))
                    (push (cons (car entry) kind) (gethash to needed-by)))))))
          (dolist (file (plist-get index :rootfs))
            (puthash (car file) (or (cdr file) t) links))
          (puthash key (list :owner owner :resolve resolve :package package
                             :needed-by needed-by :links links)
                   yc--memory)))))

(defun yc-image-installed-p (project package)
  "Non-nil if PACKAGE is in the current image of PROJECT.
Uses the saved index only; return nil if there is none yet."
  (let ((index (yc-image-cached-index project)))
    (and index
         (gethash package
                  (plist-get (yc-image--tables project index) :resolve)))))

(defun yc-image--chains (index tables target)
  "Return the dependency chains that pull TARGET into the image of INDEX.
Each is a list of (PACKAGE . KIND) from something the image asks for down
to TARGET.  KIND is `root' for the first package; for the others it is
how the package before pulled it in, `depends' or `recommends'.  Only
the shortest chain from each root is returned, shortest first."
  (let ((resolve (plist-get tables :resolve))
        (package (plist-get tables :package))
        chains)
    (dolist (root (delete-dups
                   (delq nil (mapcar (lambda (r) (gethash r resolve))
                                     (plist-get index :roots)))))
      (let ((parent (make-hash-table :test #'equal))
            (queue (list root))
            found)
        (puthash root '(nil . root) parent)
        (while (and queue (not found))
          (let ((name (pop queue)))
            (if (equal name target)
                (setq found t)
              (pcase-dolist (`(,prop . ,kind) '((:rdepends . depends)
                                                (:rrecommends . recommends)))
                (dolist (dep (plist-get (cdr (gethash name package)) prop))
                  (let ((to (gethash dep resolve)))
                    (when (and to (not (gethash to parent)))
                      (puthash to (cons name kind) parent)
                      (setq queue (append queue (list to))))))))))
        (when found
          (let ((name target) chain)
            (while name
              (let ((p (gethash name parent)))
                (push (cons name (cdr p)) chain)
                (setq name (car p))))
            (push chain chains)))))
    (sort chains (lambda (a b) (< (length a) (length b))))))

(defun yc-image-cached-index (project)
  "The saved index of PROJECT's current image, or nil.  Never fetches."
  (let ((image (ignore-errors (yc--cache-get project 'current-image))))
    (and image (yc--cache-get project (yc-image--kind image)))))

;;;; Reading packages, files and units

(defvar yc-package-history nil)
(defvar yc-image-file-history nil)
(defvar yc-unit-history nil)

(defun yc-image--package-recipe (tables name)
  (plist-get (cdr (gethash name (plist-get tables :package))) :pn))

(defun yc-read-package (project &optional prompt)
  "Read the name of a package installed in the current image of PROJECT."
  (let* ((index (yc-image-index project))
         (tables (yc-image--tables project index))
         (packages (plist-get index :packages))
         (symbol (thing-at-point 'symbol t))
         (default (and symbol
                       (gethash symbol (plist-get tables :resolve)))))
    (completing-read
     (format-prompt (or prompt (format "Package in %s"
                                       (plist-get index :image)))
                    default)
     (lambda (string pred action)
       (if (eq action 'metadata)
           `(metadata
             (category . yc-package)
             (annotation-function
              . ,(lambda (name)
                   (let ((p (cdr (assoc name packages))))
                     (and p (format "  %-22s %-24s %s"
                                    (or (plist-get p :version) "")
                                    (or (plist-get p :pn) "")
                                    (or (plist-get p :summary) "")))))))
         (complete-with-action action packages string pred)))
     nil nil nil 'yc-package-history default)))

(defun yc-image--path-at-point ()
  "An absolute path under point, or nil."
  (let ((thing (thing-at-point 'filename t)))
    (and thing (string-prefix-p "/" thing)
         (replace-regexp-in-string "[.,;:]+\\'" "" thing))))

(defun yc-read-image-file (project &optional prompt)
  "Read the path of a file in the current image of PROJECT.
Other input is accepted too: a path that is not in the image, or part
of a file name to search for in every built package."
  (let* ((index (yc-image-index project))
         (tables (yc-image--tables project index))
         (links (plist-get tables :links))
         (workdir (plist-get index :workdir))
         (here (and buffer-file-name
                    (string-prefix-p (concat workdir "/rootfs/")
                                     (yc--local buffer-file-name))
                    (substring (yc--local buffer-file-name)
                               (length (concat workdir "/rootfs")))))
         (at-point (yc-image--path-at-point))
         (default (or here (and at-point (gethash at-point links) at-point))))
    (completing-read
     (format-prompt (or prompt (format "File in %s" (plist-get index :image)))
                    default)
     (lambda (string pred action)
       (if (eq action 'metadata)
           `(metadata
             (category . yc-image-file)
             (annotation-function
              . ,(lambda (path)
                   (let ((owner (gethash path (plist-get tables :owner)))
                         (link (gethash path links)))
                     (concat
                      (if (stringp link) (format "  -> %s" link) "")
                      (if owner
                          (format "  %s (%s)" owner
                                  (yc-image--package-recipe tables owner))
                        ""))))))
         (complete-with-action action links string pred)))
     nil nil nil 'yc-image-file-history default)))

(defconst yc-unit--regexp
  "\\.\\(?:service\\|socket\\|timer\\|mount\\|automount\\|target\\|path\\|slice\\|swap\\)\\'"
  "What the name of a systemd unit ends in.")

(defconst yc-unit--directory
  "\\`/\\(?:usr/lib\\|etc\\|lib\\)/systemd/system/"
  "Where system units live in a root filesystem.")

(defun yc-unit--list (index)
  "Names of the system units in the image described by INDEX."
  (let (names)
    (dolist (file (plist-get index :rootfs))
      (when (and (string-match (concat yc-unit--directory "\\([^/]+\\)\\'")
                               (car file))
                 (string-match-p yc-unit--regexp (match-string 1 (car file))))
        (push (match-string 1 (car file)) names)))
    (delete-dups (nreverse names))))

(defun yc-unit-at-point ()
  "The name of a systemd unit under point, or nil."
  (save-excursion
    (skip-chars-backward "A-Za-z0-9@_.:\\\\-")
    (when (looking-at "[A-Za-z0-9@_.:\\\\-]+")
      (let ((name (match-string-no-properties 0)))
        (and (string-match-p yc-unit--regexp name) name)))))

(defun yc-unit--state (index unit)
  "What the root filesystem in INDEX says about UNIT.
Return a plist: :files are the unit files as (PATH . LINK), :wanted the
symlinks that pull it in as (PATH KIND TARGET), :aliases other names
that are links to it, :dropins the files that extend it, and :masked
non-nil if a link to /dev/null hides it."
  (let* ((template (and (string-match "\\`\\([^@]+@\\)[^.]+\\(\\..*\\)\\'" unit)
                        (concat (match-string 1 unit) (match-string 2 unit))))
         (type (and (string-match "\\.\\([a-z]+\\)\\'" unit)
                    (match-string 1 unit)))
         (dropin (concat yc-unit--directory
                         (regexp-opt (delq nil (list unit template type)) t)
                         "\\.d/[^/]+\\'"))
         (wanted (concat yc-unit--directory
                         "\\([^/]+\\)\\.\\(wants\\|requires\\|upholds\\)/"
                         (regexp-quote unit) "\\'"))
         files wants aliases dropins masked)
    (dolist (file (plist-get index :rootfs))
      (let ((path (car file)) (link (cdr file)))
        (cond
         ((not (string-match-p yc-unit--directory path)))
         ((string-match (concat yc-unit--directory
                                (regexp-opt (delq nil (list unit template)) t)
                                "\\'")
                        path)
          (if (equal link "/dev/null")
              (setq masked path)
            (push file files)))
         ((string-match wanted path)
          (push (list path (match-string 2 path) (match-string 1 path)) wants))
         ((string-match-p dropin path) (push path dropins))
         ((and link
               (equal (file-name-nondirectory link) unit)
               (string-match-p (concat yc-unit--directory "[^/]+\\'") path))
          (push path aliases)))))
    (list :files (nreverse files) :wanted (nreverse wants)
          :aliases (nreverse aliases) :dropins (nreverse dropins)
          :masked masked :template template)))

(defun yc-unit--summary (index unit)
  "Short text saying whether UNIT is enabled in the image of INDEX."
  (let ((state (yc-unit--state index unit)))
    (cond ((plist-get state :masked) "masked")
          ((plist-get state :wanted)
           (concat "enabled: "
                   (mapconcat (lambda (w) (nth 2 w))
                              (plist-get state :wanted) ", ")))
          (t ""))))

(defun yc-read-unit (project &optional prompt)
  "Read the name of a systemd unit in the current image of PROJECT."
  (let* ((index (yc-image-index project))
         (tables (yc-image--tables project index))
         (units (or (yc-unit--list index)
                    (user-error "Image %s has no systemd units"
                                (plist-get index :image))))
         (at-point (yc-unit-at-point))
         (here (and buffer-file-name
                    (file-name-nondirectory buffer-file-name)))
         (default (or (car (member at-point units))
                      (car (member here units)))))
    (completing-read
     (format-prompt (or prompt (format "Unit in %s" (plist-get index :image)))
                    default)
     (lambda (string pred action)
       (if (eq action 'metadata)
           `(metadata
             (category . yc-unit)
             (annotation-function
              . ,(lambda (unit)
                   (let* ((state (yc-unit--state index unit))
                          (owner (gethash (car (car (plist-get state :files)))
                                          (plist-get tables :owner))))
                     (format "  %-26s %s" (or owner "")
                             (yc-unit--summary index unit))))))
         (complete-with-action action units string pred)))
     nil t nil 'yc-unit-history default)))

;;;; Drawing what is known about a file

(defun yc-image--rootfs (index path)
  "The remote name of PATH inside the root filesystem of INDEX."
  (concat (plist-get index :workdir) "/rootfs" path))

(defun yc-image--insert-title (index what)
  (insert (propertize what 'face 'info-title-2)
          "  in image "
          (propertize (plist-get index :image)
                      'face 'font-lock-function-name-face)
          (propertize (format "    indexed %s" (plist-get index :time))
                      'face 'shadow)
          "\n\n"))

(defun yc-image--insert-package (tables name)
  "Insert package NAME as a button, with its recipe as another."
  (let ((recipe (yc-image--package-recipe tables name)))
    (yc-insert-button name (lambda () (yc-package-info name))
                      "Show the package and why it is installed")
    (when recipe
      (insert "  from recipe ")
      (yc-insert-button recipe (lambda () (yc-recipe-info recipe))
                        "Show the overview of this recipe"))))

(defun yc-image--recipe-dirs (project recipe)
  "Remote directories that hold RECIPE and its bbappends, or nil."
  (let ((entry (ignore-errors (yc-nav--recipe project recipe))))
    (delete-dups
     (mapcar (lambda (f) (directory-file-name (file-name-directory f)))
             (append (and (car entry) (list (car entry))) (cdr entry))))))

(defun yc-image--mentions-script (dirs name)
  "Shell text looking for NAME under the recipe directories DIRS.
Prints the files called NAME and the metadata lines that mention it."
  (format "N=%s
echo '@@yc-section named'
find -L %s -name \"$N\" -not -path '*/.git/*' 2>/dev/null
echo '@@yc-section mentions'
grep -RnF --include='*.bb' --include='*.bbappend' --include='*.inc' \
--include='*.bbclass' -- \"$N\" %s 2>/dev/null
echo '@@yc-section end'\n"
          (yc--q name)
          (mapconcat #'yc--q dirs " ")
          (mapconcat #'yc--q dirs " ")))

(defun yc-image--insert-origin (project index tables path)
  "Insert where PATH in the image comes from: package, recipe, layer lines."
  (let* ((owner (gethash path (plist-get tables :owner)))
         (recipe (and owner (yc-image--package-recipe tables owner)))
         (name (file-name-nondirectory path)))
    (cond
     (owner
      (insert "    package   ")
      (yc-image--insert-package tables owner)
      (insert "\n")
      (let* ((entry (ignore-errors (yc-nav--recipe project recipe)))
             (dirs (yc-image--recipe-dirs project recipe))
             (sections (and dirs
                            (yc--sections
                             (cdr (yc--call
                                   project
                                   (yc-image--mentions-script dirs name))))))
             (named (split-string (or (cdr (assoc "named" sections)) "")
                                  "\n" t))
             (mentions (yc-nav--parse-grep
                        (or (cdr (assoc "mentions" sections)) ""))))
        (when (car entry)
          (insert "    recipe    ")
          (yc-insert-file-link project (car entry))
          (insert "  " (yc-layer-tag project (car entry)) "\n")
          (dolist (append (cdr entry))
            (insert "    bbappend  ")
            (yc-insert-file-link project append)
            (insert "  " (yc-layer-tag project append) "\n")))
        (when named
          (insert "\n")
          (yc-insert-heading (format "Files called %s next to the recipe" name))
          (dolist (file named)
            (insert "    ")
            (yc-insert-file-link project file)
            (insert "  " (yc-layer-tag project file) "\n")))
        (when mentions
          (insert "\n")
          (yc-insert-heading "Where the recipe and its bbappends mention it")
          (dolist (hit mentions)
            (insert "    ")
            (yc-insert-file-link project (nth 0 hit) (nth 1 hit))
            (insert "  " (yc-layer-tag project (nth 0 hit)) "\n      "
                    (propertize (truncate-string-to-width (nth 2 hit) 120
                                                          nil nil t)
                                'face 'shadow)
                    "\n")))
        (unless (or named mentions)
          (insert (propertize
                   "\n    The recipe does not name this file: it comes out \
of the upstream source's own install step.\n"
                   'face 'shadow)))
        (insert "\n    ")
        (yc-insert-button "do_install"
                          (lambda () (yc-recipe-task recipe "do_install"))
                          "Every piece of the task that installs files")
        (insert "   ")
        (yc-insert-button "SRC_URI"
                          (lambda () (yc-recipe-sources recipe))
                          "Where the recipe's source files come from")
        (insert "   ")
        (let ((variable (concat "FILES:"
                                (or (plist-get
                                     (cdr (gethash owner
                                                   (plist-get tables :package)))
                                     :pkg)
                                    owner))))
          (yc-insert-button variable
                            (lambda () (yc-recipe-var recipe variable))
                            "Why the file is in this package"))
        (insert "\n")))
     (t
      (insert "    " (propertize "No package ships this file."
                                 'face 'warning)
              "  It was made while the image was put together:\n"
              "    by a package's postinst script, an image feature, or \
ROOTFS_POSTPROCESS_COMMAND.\n")
      (let* ((link (gethash path (plist-get tables :links)))
             (target (and (stringp link)
                          (if (file-name-absolute-p link)
                              link
                            ;; Not `expand-file-name': PATH is a remote path.
                            (yc-image--join (file-name-directory path) link))))
             (target-owner (and target
                                (gethash target (plist-get tables :owner))))
             (scripts (cl-remove-if-not
                       (lambda (p)
                         (let ((s (plist-get (cdr p) :postinst)))
                           (and s (string-search name s))))
                       (plist-get index :packages))))
        (when target-owner
          (insert "\n    It is a link to " target ", from ")
          (yc-image--insert-package tables target-owner)
          (insert "\n"))
        (when scripts
          (insert "\n")
          (yc-insert-heading (format "postinst scripts that mention %s" name))
          (dolist (p scripts)
            (insert "    ")
            (yc-image--insert-package tables (car p))
            (insert "\n")))
        (insert "\n    ")
        (let ((image (plist-get index :image)))
          (yc-insert-button
           "ROOTFS_POSTPROCESS_COMMAND"
           (lambda () (yc-recipe-var image "ROOTFS_POSTPROCESS_COMMAND"))
           "What the image recipe runs over the finished rootfs")
          (insert "   ")
          (yc-insert-button
           "IMAGE_FEATURES"
           (lambda () (yc-recipe-var image "IMAGE_FEATURES"))))
        (insert "   ")
        (yc-insert-button "search the layers"
                          (lambda () (yc-layers-grep name t))
                          "Look for the file name in every layer")
        (insert "\n"))))))

(defun yc-image--join (directory relative)
  "Resolve RELATIVE against DIRECTORY, both remote-side paths."
  (let ((parts (split-string directory "/" t)))
    (dolist (part (split-string relative "/" t))
      (cond ((equal part "."))
            ((equal part "..") (setq parts (butlast parts)))
            (t (setq parts (append parts (list part))))))
    (concat "/" (string-join parts "/"))))

(defun yc-image--pkgdata-find (project name)
  "Search every built package of PROJECT for a file matching NAME.
An absolute NAME must be the whole path, anything else a part of it.
Return a list of (PACKAGE RECIPE)."
  (let ((out (cdr (yc--call
                   project
                   (format "cd %s/runtime 2>/dev/null && awk -v n=%s '
FNR == 1 { pn = \"\" }
/^PN: / { pn = $2 }
/^FILES_INFO/ && index($0, n) { print FILENAME \"\\t\" pn; nextfile }' * \
2>/dev/null | head -200"
                           (yc--q (or (yc-var project "PKGDATA_DIR")
                                      (format "%s/pkgdata/%s"
                                              (yc--need-var project "TMPDIR")
                                              (yc-var project "MACHINE"))))
                           (yc--q (if (string-prefix-p "/" name)
                                      (format "\"%s\"" name)
                                    name)))))))
    (delq nil (mapcar (lambda (line)
                        (let ((f (split-string line "\t")))
                          (and (cadr f) f)))
                      (split-string out "\n" t)))))

;;;###autoload
(defun yc-whence (path)
  "Show how PATH got into the image: package, recipe, layer.
For a file a package ships, show the package and its recipe, the
bbappends that apply, the files of that name next to the recipe and
every line of the recipe that mentions it.  For a file no package ships,
show the postinst scripts that mention it.  PATH can also be a path that
is not in the image, or part of a file name; then every built package
is searched for it."
  (interactive (list (yc-read-image-file (yc-current-project)
                                         "Where does this file come from")))
  (let* ((project (yc-current-project))
         (index (yc-image-index project))
         (tables (yc-image--tables project index))
         (link (gethash path (plist-get tables :links)))
         (elsewhere (and (not link)
                         (progn (message "Searching every built package...")
                                (yc-image--pkgdata-find project path)))))
    (message nil)
    (yc-with-view "*yc-whence*" project
      (setq yc-view-recipe
            (yc-image--package-recipe
             tables (gethash path (plist-get tables :owner)))
            yc-view-redraw (lambda (again)
                             (when again
                               (yc--cache-drop project
                                               (yc-image--kind
                                                (plist-get index :image))))
                             (yc-whence path)))
      (yc-image--insert-title index path)
      (cond
       (link
        (yc-insert-heading "In the image")
        (insert "    ")
        (yc-insert-file-link project (yc-image--rootfs index path) nil
                             (concat "rootfs" path))
        (when (stringp link) (insert "  -> " link))
        (insert "\n")
        (when (and (string-match-p yc-unit--directory path)
                   (string-match-p yc-unit--regexp path))
          (insert "    ")
          (yc-insert-button
           "systemd view of this unit"
           (lambda () (yc-unit (file-name-nondirectory path)))
           "Whether it is enabled, and what changes it")
          (insert "\n"))
        (insert "\n")
        (yc-insert-heading "Where it comes from")
        (yc-image--insert-origin project index tables path))
       (elsewhere
        (insert (propertize "Not in this image." 'face 'warning)
                "  Packages built here that have such a file:\n\n")
        (pcase-dolist (`(,package ,recipe) elsewhere)
          (insert (format "    %-36s from recipe " package))
          (yc-insert-button recipe (lambda () (yc-recipe-info recipe)))
          (insert "\n"))
        (insert "\n    A package that is built but not listed in the image \
manifest is not installed:\n    nothing the image asks for depends on it.\n"))
       (t
        (insert (propertize "Not in this image, and in no package built here."
                            'face 'warning)
                "\n\n    ")
        (yc-insert-button "search the layers"
                          (lambda ()
                            (yc-layers-grep (file-name-nondirectory path) t)))
        (insert "\n"))))))

;;;; Packages

(defun yc-image--insert-chain (tables chain)
  "Insert CHAIN, a list of (PACKAGE . KIND), as a line of buttons."
  (let ((previous nil))
    (dolist (link chain)
      (when previous
        (insert (if (eq (cdr link) 'recommends)
                    (propertize " ~recommends~> " 'face 'shadow)
                  " -> ")))
      (yc-insert-button (car link)
                        (let ((name (car link)))
                          (lambda () (yc-package-info name))))
      (setq previous link)))
  ;; The last edge matters most: it says who asked for this package.
  (when (cdr chain)
    (let* ((parent (car (nth (- (length chain) 2) chain)))
           (entry (cdr (gethash parent (plist-get tables :package))))
           (recipe (plist-get entry :pn))
           (variable (format "%s:%s"
                             (if (eq (cdr (car (last chain))) 'recommends)
                                 "RRECOMMENDS" "RDEPENDS")
                             (or (plist-get entry :pkg) parent))))
      (when recipe
        (insert "   ")
        (yc-insert-button "[where]"
                          (lambda () (yc-recipe-var recipe variable))
                          (format "History of %s in %s" variable recipe))))))

;;;###autoload
(defun yc-package-info (package)
  "Show PACKAGE of the current image and why it is installed.
Shows the dependency chains from what the image asks for down to the
package, what needs it directly, what it needs, the files it ships and
its postinst script."
  (interactive (list (yc-read-package (yc-current-project)
                                      "Package (why is it installed)")))
  (let* ((project (yc-current-project))
         (index (yc-image-index project))
         (tables (yc-image--tables project index))
         (name (gethash package (plist-get tables :resolve)))
         (entry (cdr (gethash name (plist-get tables :package))))
         (image (plist-get index :image)))
    (unless name
      (let ((built (yc-image--pkgdata-recipe project package)))
        (user-error
         (if built
             "%s is not installed in %s; recipe %s builds it, but nothing \
the image asks for depends on it"
           "%s is not installed in %s, and no recipe has built it%s")
         package image (or built ""))))
    (let ((chains (yc-image--chains index tables name))
          (needed-by (gethash name (plist-get tables :needed-by)))
          (recipe (plist-get entry :pn)))
      (yc-with-view "*yc-package*" project
        (setq yc-view-recipe recipe
              yc-view-redraw (lambda (again)
                               (when again
                                 (yc--cache-drop project
                                                 (yc-image--kind image)))
                               (yc-package-info package)))
        (yc-image--insert-title
         index (format "%s %s" name (or (plist-get entry :version) "")))
        (when (plist-get entry :summary)
          (insert "    " (plist-get entry :summary) "\n"))
        (when recipe
          (insert "    recipe ")
          (yc-insert-button recipe (lambda () (yc-recipe-info recipe)))
          (unless (equal (plist-get entry :pkg) name)
            (insert (format "  (packaged as %s, renamed on install)"
                            (plist-get entry :pkg))))
          (insert "\n"))
        (insert "\n")

        (yc-insert-heading "Why it is installed")
        (cond
         ((null chains)
          (insert (propertize "    Nothing the image asks for leads here.  \
It may be pulled in by a file-level\n    dependency (a shared library or an \
interpreter), which the index does not follow.\n"
                              'face 'shadow)))
         (t
          (dolist (chain (seq-take chains 8))
            (insert "    ")
            (if (cdr chain)
                (yc-image--insert-chain tables chain)
              (insert (propertize name 'face 'bold)
                      " is asked for by the image itself   ")
              (yc-insert-button
               "[IMAGE_INSTALL]"
               (lambda () (yc-recipe-var image "IMAGE_INSTALL")))
              (insert " ")
              (yc-insert-button
               "[IMAGE_FEATURES]"
               (lambda () (yc-recipe-var image "IMAGE_FEATURES"))))
            (insert "\n"))
          (when (> (length chains) 8)
            (insert (propertize (format "    ... and %d more ways\n"
                                        (- (length chains) 8))
                                'face 'shadow)))
          (insert (propertize "    The first name of each line is something \
the image asks for; [where] is the\n    variable that names the last \
dependency.  Dependencies on libraries are worked\n    out at packaging time \
and are in no recipe.\n" 'face 'shadow))))

        (pcase-dolist (`(,title ,list)
                       `(("Needed directly by"
                          ,(mapcar (lambda (d)
                                     (cons (car d)
                                           (and (eq (cdr d) 'recommends)
                                                "recommends")))
                                   needed-by))
                         ("Depends on"
                          ,(append
                            (mapcar #'list (plist-get entry :rdepends))
                            (mapcar (lambda (d) (cons d "recommends"))
                                    (plist-get entry :rrecommends))))))
          (when list
            (insert "\n")
            (yc-insert-heading title)
            (when (> (length list) 40)
              (insert (propertize (format "    (%d; the first 40)\n"
                                          (length list))
                                  'face 'shadow)))
            (dolist (item (seq-take list 40))
              (let ((installed (gethash (car item)
                                        (plist-get tables :resolve))))
                (insert "    ")
                (if installed
                    (yc-insert-button installed
                                      (lambda () (yc-package-info installed)))
                  (insert (propertize (car item) 'face 'shadow)))
                (when (and installed (not (equal installed (car item))))
                  (insert (propertize (format "  (as %s)" (car item))
                                      'face 'shadow)))
                (cond ((cdr item)
                       (insert (propertize (format "  (%s)" (cdr item))
                                           'face 'shadow)))
                      ((not installed)
                       (insert (propertize "  (not installed)"
                                           'face 'shadow))))
                (insert "\n")))))

        (let ((files (plist-get entry :files)))
          (insert "\n")
          (yc-insert-heading (format "Files (%d)" (length files)))
          (dolist (file (seq-take files 300))
            (insert "    ")
            (yc-insert-button file (lambda () (yc-whence file))
                              "Where this file comes from")
            (unless (gethash file (plist-get tables :links))
              (insert (propertize "  (not in the rootfs: removed after \
install)" 'face 'warning)))
            (insert "\n"))
          (when (> (length files) 300)
            (insert (propertize (format "    ... and %d more\n"
                                        (- (length files) 300))
                                'face 'shadow))))

        (when (plist-get entry :postinst)
          (insert "\n")
          (yc-insert-heading "postinst script (runs when the rootfs is built)")
          (insert (yc-recipe--fontify (plist-get entry :postinst) #'sh-mode)
                  "\n"))))))

(defun yc-image--pkgdata-recipe (project package)
  "The recipe that built PACKAGE according to pkgdata, or nil."
  (let ((out (string-trim
              (cdr (yc--call
                    project
                    (format "sed -n 's/^PN: //p' %s/runtime/%s 2>/dev/null"
                            (yc--q (or (yc-var project "PKGDATA_DIR")
                                       (format "%s/pkgdata/%s"
                                               (yc--need-var project "TMPDIR")
                                               (yc-var project "MACHINE"))))
                            (yc--q package)))))))
    (and (not (string-empty-p out)) out)))

;;;; systemd units

(defun yc-unit--script (index unit state)
  "Shell text reading what the view of UNIT needs from the rootfs.
STATE is from `yc-unit--state'."
  (let ((rootfs (concat (plist-get index :workdir) "/rootfs")))
    (concat
     (format "R=%s\nU=%s\n" (yc--q rootfs) (yc--q unit))
     "echo '@@yc-section presets'
grep -nHF -- \"$U\" \"$R\"/usr/lib/systemd/system-preset/*.preset \
\"$R\"/etc/systemd/system-preset/*.preset 2>/dev/null
echo '@@yc-section refs'
grep -rnHF -- \"$U\" \"$R/usr/lib/systemd/system\" \"$R/etc/systemd/system\" \
2>/dev/null | head -80
echo '@@yc-section text'\n"
     (mapconcat (lambda (path)
                  (format "echo '@@yc-file %s'\ncat %s 2>/dev/null\necho\n"
                          path (yc--q (concat rootfs path))))
                (append (mapcar #'car (plist-get state :files))
                        (plist-get state :dropins))
                "")
     "echo '@@yc-section end'\n")))

(defun yc-unit--texts (text)
  "Split TEXT on `@@yc-file PATH' lines into an alist of (PATH . CONTENTS)."
  (let (result (start 0) path)
    (while (string-match "^@@yc-file \\(.*\\)\n" text start)
      (when path
        (push (cons path (string-trim (substring text start
                                                 (match-beginning 0))))
              result))
      (setq path (match-string 1 text)
            start (match-end 0)))
    (when path (push (cons path (string-trim (substring text start))) result))
    (nreverse result)))

(defun yc-unit--fontify (text)
  (yc-recipe--fontify text (if (fboundp 'systemd-mode)
                               'systemd-mode
                             #'conf-unix-mode)))

(defun yc-unit--insert-owner (index tables path unit)
  "Insert who ships PATH, a file to do with UNIT.
If no package does, name the postinst scripts that mention UNIT (they
are what enables a unit), or offer to search the layers."
  (let ((owner (gethash path (plist-get tables :owner)))
        (scripts (cl-remove-if-not
                  (lambda (p)
                    (let ((s (plist-get (cdr p) :postinst)))
                      (and s (string-search unit s))))
                  (plist-get index :packages))))
    (cond
     (owner (yc-image--insert-package tables owner))
     (scripts
      (insert "no package ships it; made by the postinst of ")
      (let ((first t))
        (dolist (p scripts)
          (unless first (insert ", "))
          (setq first nil)
          (yc-insert-button (car p)
                            (let ((name (car p)))
                              (lambda () (yc-package-info name)))))))
     (t
      (insert (propertize "no package ships it and no postinst names it: an \
image-level step made it   " 'face 'shadow))
      (yc-insert-button "[search the layers]"
                        (lambda () (yc-layers-grep unit t)))))))

;;;###autoload
(defun yc-unit (unit)
  "Show what the image says about systemd UNIT.
Shows the unit file and the package and recipe that ship it; whether it is
enabled, through which symlinks and presets, or masked; the drop-ins
that change it and who ships each; the other units that refer to it; and
where the recipe gets the file from."
  (interactive (list (yc-read-unit (yc-current-project))))
  (let* ((project (yc-current-project))
         (index (yc-image-index project))
         (tables (yc-image--tables project index))
         (state (yc-unit--state index unit))
         (files (plist-get state :files))
         (main (car (or (cl-find-if (lambda (f) (not (cdr f))) files)
                        (car files))))
         (sections (yc--sections
                    (cdr (yc--call project
                                   (yc-unit--script index unit state)))))
         (texts (yc-unit--texts (or (cdr (assoc "text" sections)) "")))
         (rootfs (concat (plist-get index :workdir) "/rootfs"))
         (strip (lambda (file) (string-remove-prefix rootfs file)))
         (owner (and main (gethash main (plist-get tables :owner))))
         (recipe (and owner (yc-image--package-recipe tables owner)))
         (own (append (mapcar #'car files) (plist-get state :dropins)))
         (presets (yc-nav--parse-grep (or (cdr (assoc "presets" sections)) "")))
         (refs (cl-remove-if
                (lambda (hit) (member (funcall strip (nth 0 hit)) own))
                (yc-nav--parse-grep (or (cdr (assoc "refs" sections)) ""))))
         (install (and main
                       (string-match-p "^\\[Install\\]"
                                       (or (cdr (assoc main texts)) "")))))
    (unless (or files (plist-get state :masked) (plist-get state :wanted))
      (user-error "No unit called %s in image %s" unit
                  (plist-get index :image)))
    (yc-with-view "*yc-unit*" project
      (setq yc-view-recipe recipe
            yc-view-redraw (lambda (again)
                             (when again
                               (yc--cache-drop project
                                               (yc-image--kind
                                                (plist-get index :image))))
                             (yc-unit unit)))
      (yc-image--insert-title index unit)

      (yc-insert-heading "Unit file")
      (dolist (file files)
        (insert "    ")
        (yc-insert-file-link project (concat rootfs (car file)) nil
                             (concat "rootfs" (car file)))
        (when (cdr file) (insert "  -> " (cdr file)))
        (insert "\n      ")
        (yc-unit--insert-owner index tables (car file) unit)
        (insert "\n"))
      (when (and (plist-get state :template) files
                 (not (assoc (concat (file-name-directory main) unit) files)))
        (insert (propertize (format "    %s is an instance of the template %s\n"
                                    unit (plist-get state :template))
                            'face 'shadow)))
      (when (cdr (cl-remove-if #'cdr files))
        (insert (propertize "    The copy under /etc replaces the one under \
/usr/lib.\n" 'face 'warning)))

      (insert "\n")
      (yc-insert-heading "State")
      (when (plist-get state :masked)
        (insert "    " (propertize "MASKED" 'face 'error) " by ")
        (yc-insert-file-link project
                             (concat rootfs (plist-get state :masked)) nil
                             (concat "rootfs" (plist-get state :masked)))
        (insert " -> /dev/null: it cannot be started\n      ")
        (yc-unit--insert-owner index tables (plist-get state :masked) unit)
        (insert "\n"))
      (cond
       ((plist-get state :wanted)
        (pcase-dolist (`(,path ,kind ,target) (plist-get state :wanted))
          (insert "    " (propertize "enabled" 'face 'success)
                  (format ": %s %s it   " target
                          (pcase kind ("wants" "wants") ("requires" "requires")
                                 (_ "upholds")))
                  (propertize (concat "rootfs" path) 'face 'shadow)
                  "\n      ")
          (yc-unit--insert-owner index tables path unit)
          (insert "\n")))
       ((plist-get state :masked))
       (install
        (insert "    " (propertize "not enabled" 'face 'warning)
                ": the unit has an [Install] section, but no symlink pulls \
it in\n"))
       (t
        (insert "    static: no [Install] section, so it runs only when \
another unit or an event pulls it in\n")))
      (dolist (hit presets)
        (insert "    preset: " (propertize (nth 2 hit) 'face 'bold) "   ")
        (yc-insert-file-link project (nth 0 hit) (nth 1 hit)
                             (format "rootfs%s:%d" (funcall strip (nth 0 hit))
                                     (nth 1 hit)))
        (insert "\n      ")
        (yc-unit--insert-owner index tables (funcall strip (nth 0 hit)) unit)
        (insert "\n"))
      (when recipe
        (insert "\n    ")
        (dolist (variable (list "SYSTEMD_AUTO_ENABLE"
                                (concat "SYSTEMD_SERVICE:"
                                        (or (plist-get
                                             (cdr (gethash
                                                   owner
                                                   (plist-get tables :package)))
                                             :pkg)
                                            owner))
                                "SYSTEMD_PACKAGES"))
          (yc-insert-button variable
                            (lambda () (yc-recipe-var recipe variable))
                            (format "History of %s in %s" variable recipe))
          (insert "   "))
        (yc-insert-button "postinst" (lambda () (yc-package-info owner))
                          "The script that enables the unit")
        (insert "\n"))

      (when (plist-get state :dropins)
        (insert "\n")
        (yc-insert-heading "Drop-ins: these change the unit")
        (dolist (path (plist-get state :dropins))
          (insert "    ")
          (yc-insert-file-link project (concat rootfs path) nil
                               (concat "rootfs" path))
          (insert "\n      ")
          (yc-unit--insert-owner index tables path unit)
          (insert "\n")
          (let ((text (cdr (assoc path texts))))
            (when (and text (not (string-empty-p text)))
              (dolist (line (split-string (yc-unit--fontify text) "\n"))
                (insert "        " line "\n"))))))

      (when (plist-get state :aliases)
        (insert "\n")
        (yc-insert-heading "Also known as")
        (dolist (path (plist-get state :aliases))
          (insert "    " (file-name-nondirectory path)
                  (propertize (concat "   rootfs" path) 'face 'shadow) "\n")))

      (when refs
        (insert "\n")
        (yc-insert-heading "Referred to by")
        (dolist (hit refs)
          (let ((path (funcall strip (nth 0 hit))))
            (insert "    ")
            (yc-insert-file-link project (nth 0 hit) (nth 1 hit)
                                 (format "%s:%d" (file-name-nondirectory path)
                                         (nth 1 hit)))
            (insert "  " (nth 2 hit))
            (let ((o (gethash path (plist-get tables :owner))))
              (when o (insert (propertize (format "   (%s)" o)
                                          'face 'shadow))))
            (insert "\n"))))

      (when main
        (insert "\n")
        (yc-insert-heading "Where it comes from")
        (yc-image--insert-origin project index tables main)
        (let ((text (cdr (assoc main texts))))
          (when (and text (not (string-empty-p text)))
            (insert "\n")
            (yc-insert-heading "Contents")
            (insert (yc-unit--fontify text) "\n")))))))

;;;###autoload
(defun yc-image-rootfs-dired (project)
  "Browse the root filesystem bitbake assembled for PROJECT's image."
  (interactive (list (yc-current-project)))
  (dired (yc--remote project
                     (concat (plist-get (yc-image-index project) :workdir)
                             "/rootfs/"))))

(provide 'yc-image)
;;; yc-image.el ends here
