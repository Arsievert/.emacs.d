;;; yc-view.el --- Views for yocto-companion  -*- lexical-binding: t -*-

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

;; `yc-view-mode' and the helpers that draw into it: headings, buttons
;; and links to remote files.  Also the conversion of grep-style hits
;; into xref items.

;;; Code:

(require 'yc-core)
(require 'yc-layers)

;;;; Views

(defvar-local yc-view-recipe nil
  "Recipe the view in this buffer is about, if any.")

(defvar-local yc-view-redraw nil
  "Function of one argument that draws this view again.
The argument is non-nil when the data should be fetched again too.")

(defvar-keymap yc-view-mode-map
  :doc "Keymap for `yc-view-mode'."
  :parent (make-composed-keymap button-buffer-map special-mode-map)
  "g" #'yc-view-refresh
  "n" #'forward-button
  "p" #'backward-button)

(define-derived-mode yc-view-mode special-mode "yc-View"
  "Major mode for the buffers yocto-companion draws.
Underlined text is a link: RET or a click follows it, TAB moves to the
next one.  \\<yc-view-mode-map>\\[yc-view-refresh] fetches the data \
again and redraws."
  (setq truncate-lines t))

(defun yc-view-refresh ()
  "Fetch what this view shows again and redraw it."
  (interactive)
  (if yc-view-redraw
      (funcall yc-view-redraw t)
    (user-error "This buffer cannot be refreshed")))

(with-eval-after-load 'evil
  (when (fboundp 'evil-set-initial-state)
    (evil-set-initial-state 'yc-view-mode 'motion))
  ;; Under evil, g keeps its meaning (gg) and refresh is gr, as in the
  ;; disassembly buffers.
  (when (fboundp 'evil-define-key*)
    (evil-define-key* '(motion normal) yc-view-mode-map
      (kbd "TAB") #'forward-button
      (kbd "<backtab>") #'backward-button
      "gr" #'yc-view-refresh
      "q" #'quit-window)))

(defmacro yc-with-view (name project &rest body)
  "Draw BODY into the view buffer NAME for PROJECT and show it.
BODY runs with the buffer current, empty and writable, in
`yc-view-mode' or a mode derived from it if the buffer already is."
  (declare (indent 2))
  (let ((buffer (make-symbol "buffer")) (proj (make-symbol "project")))
    `(let ((,buffer (get-buffer-create ,name)) (,proj ,project))
       (with-current-buffer ,buffer
         (unless (derived-mode-p 'yc-view-mode) (yc-view-mode))
         (setq yc-view-project ,proj)
         (let ((inhibit-read-only t))
           (erase-buffer)
           ,@body)
         (goto-char (point-min)))
       (pop-to-buffer-same-window ,buffer)
       ,buffer)))

(defun yc-insert-heading (text)
  "Insert TEXT as a section heading."
  (insert (propertize text 'face 'bold) "\n"))

(defun yc-insert-button (label action &optional help)
  "Insert LABEL as a button that calls ACTION with no arguments."
  (insert-text-button label 'follow-link t 'help-echo help
                      'action (lambda (_) (funcall action))))

(defun yc-insert-file-link (project path &optional line label)
  "Insert a link to remote PATH of PROJECT, optionally at LINE.
LABEL defaults to PATH shortened by `yc-short-path', with the line."
  (insert-text-button
   (or label (concat (yc-short-path project path)
                     (if line (format ":%d" line) "")))
   'follow-link t
   'face 'yc-source-link
   'help-echo path
   'yc-file path
   'action (lambda (_) (yc-visit-remote project path line))))

(defun yc-fontify (text mode)
  "Return TEXT with the faces MODE would give it."
  (with-temp-buffer
    (insert text)
    ;; Silence `sh-mode's message about its indentation setup.
    (let ((inhibit-message t)
          (message-log-max nil))
      (delay-mode-hooks (funcall mode))
      (font-lock-ensure))
    (buffer-string)))

;;;; Hits

(declare-function xref-make "xref")
(declare-function xref-make-file-location "xref")
(declare-function xref-show-xrefs "xref")

(defun yc-xref-items (project hits)
  "Turn HITS, lists of (FILE LINE TEXT) with remote paths, into xref items."
  (require 'xref)
  (mapcar (lambda (h)
            (xref-make (nth 2 h)
                       (xref-make-file-location
                        (yc--remote project (nth 0 h)) (nth 1 h) 0)))
          hits))

(defun yc-show-hits (project hits)
  "Show HITS, lists of (FILE LINE TEXT), through xref.
A single hit is visited directly.  With `consult-xref' as
`xref-show-xrefs-function' the hits are shown in a picker with preview."
  (if (cdr hits)
      (let ((items (yc-xref-items project hits)))
        (xref-show-xrefs (lambda () items) nil))
    (yc-visit-remote project (nth 0 (car hits)) (nth 1 (car hits)))))

(provide 'yc-view)
;;; yc-view.el ends here
