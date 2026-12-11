;;; packages.el    -*- lexical-binding: t -*-

;; Copyright (C) 2021-2026 Austin Sievert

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

;; General package installation and settings.

;;; Code:

(use-package org
  :ensure t
  :config
  ;; Allow execution of code snippets.
  (org-babel-do-load-languages
   'org-babel-load-languages
   '((C      . t)
     (lua    . t)
     (python . t))))

(use-package magit
  :ensure t
  :custom
  (magit-ediff-dwim-show-on-hunks t)
  (ediff-split-window-function 'split-window-horizontally)
  (magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1)
  :bind (("C-x g" . magit-status)))

(use-package transient
  :ensure t)

(use-package vertico
  :ensure t
  :init (vertico-mode)
  :hook (rfn-eshadow-update-overlay . vertico-directory-tidy)
  :bind (:map vertico-map
              ("RET" . vertico-directory-enter)
              ("DEL" . vertico-directory-delete-word)))

(use-package marginalia
  :ensure t
  :init (marginalia-mode))

;; Consult configuration referenced from
;; https://github.com/minad/consult
(use-package consult
  :ensure t
  :bind
  (;; C-c bindings in `mode-specific-map'
   ("C-c M-x" . consult-mode-command)
   ("C-c h" . consult-history)
   ("C-c k" . consult-kmacro)
   ("C-c m" . consult-man)
   ("C-c i" . consult-info)
   ([remap Info-search] . consult-info)
   ;; C-x bindings in `ctl-x-map'
   ("C-x M-:" . consult-complex-command)     ;; orig. repeat-complex-command
   ("C-x b" . consult-buffer)                ;; orig. switch-to-buffer
   ("C-x 4 b" . consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
   ("C-x 5 b" . consult-buffer-other-frame)  ;; orig. switch-to-buffer-other-frame
   ("C-x t b" . consult-buffer-other-tab)    ;; orig. switch-to-buffer-other-tab
   ("C-x r b" . consult-bookmark)            ;; orig. bookmark-jump
   ("C-x p b" . consult-project-buffer)      ;; orig. project-switch-to-buffer
   ;; Custom M-# bindings for fast register access
   ("M-#" . consult-register-load)
   ("M-'" . consult-register-store)          ;; orig. abbrev-prefix-mark (unrelated)
   ("C-M-#" . consult-register)
   ;; Other custom bindings
   ("M-y" . consult-yank-pop)                ;; orig. yank-pop
   ;; M-g bindings in `goto-map'
   ("M-g e" . consult-compile-error)
   ("M-g f" . consult-flymake)               ;; Alternative: consult-flycheck
   ("M-g g" . consult-goto-line)             ;; orig. goto-line
   ("M-g M-g" . consult-goto-line)           ;; orig. goto-line
   ("M-g o" . consult-outline)               ;; Alternative: consult-org-heading
   ("M-g m" . consult-mark)
   ("M-g k" . consult-global-mark)
   ("M-g i" . consult-imenu)
   ("M-g I" . consult-imenu-multi)
   ;; M-s bindings in `search-map'
   ("M-s d" . consult-grep)
   ("M-s c" . consult-locate)
   ("C-c g" . consult-find)
   ("C-c j" . consult-ripgrep)
   ("M-s r" . consult-git-grep)
   ("C-s"   . consult-line)
   ("M-s L" . consult-line-multi)
   ("M-s k" . consult-keep-lines)
   ("M-s u" . consult-focus-lines)
   ;; Isearch integration
   ("M-s e" . consult-isearch-history)
   :map isearch-mode-map
   ("M-e" . consult-isearch-history)         ;; orig. isearch-edit-string
   ("M-s e" . consult-isearch-history)       ;; orig. isearch-edit-string
   ("M-s l" . consult-line)                  ;; needed by consult-line to detect isearch
   ("M-s L" . consult-line-multi)            ;; needed by consult-line to detect isearch
   ;; Minibuffer history
   :map minibuffer-local-map
   ("M-s" . consult-history)                 ;; orig. next-matching-history-element
   ("M-r" . consult-history))                ;; orig. previous-matching-history-element
  :hook (completion-list-mode . consult-preview-at-point-mode)
  :init
  ;; Optionally configure the register formatting. This improves the register
  ;; preview for `consult-register', `consult-register-load',
  ;; `consult-register-store' and the Emacs built-ins.
  (setopt register-preview-delay 0.5
        register-preview-function #'consult-register-format)

  ;; Optionally tweak the register preview window.
  ;; This adds thin lines, sorting and hides the mode line of the window.
  (advice-add #'register-preview :override #'consult-register-window)

  ;; Use Consult to select xref locations with preview
  (setopt xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)

  :config
  ;; For some commands and buffer sources it is useful to configure the
  ;; :preview-key on a per-command basis using the `consult-customize' macro.
  (consult-customize
   consult-theme :preview-key '(:debounce 0.2 any)
   consult-ripgrep consult-git-grep consult-grep
   consult-bookmark consult-recent-file consult-xref
   consult-source-bookmark consult-source-file-register
   consult-source-recent-file consult-source-project-recent-file
   ;; :preview-key "M-."
   :preview-key '(:debounce 0.4 any))

  ;; Optionally configure the narrowing key.
  ;; Both < and C-+ work reasonably well.
  (setopt consult-narrow-key "<")) ;; "C-+"

(use-package embark
  :ensure t
  :bind
  (("C-." . embark-act)
   ("C-;" . embark-dwim)
   ("C-h B" . embark-bindings)) ;; alternative for `describe-bindings'

  ;; Hide the mode line of the Embark live/completions buffers
  :config
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none)))))

(use-package embark-consult
  :ensure t
  :hook (embark-collect-mode . consult-preview-at-point-mode))

(use-package wgrep
  :ensure t
  :custom
  (wgrep-auto-save-buffer t)
  (wgrep-change-readonly-file t))

(use-package corfu
  :ensure t
  :custom
  (corfu-auto t)
  :init
  (global-corfu-mode))

(use-package orderless
  :ensure t
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles basic partial-completion)))))

(use-package evil
  :ensure t
  :config
  (evil-mode 1)
  :custom
  (evil-indent-convert-tabs nil))

(use-package which-key
  :ensure t
  :config
  (which-key-mode 1))

(use-package yasnippet
  :ensure t
  :config
  (yas-global-mode 1)
  :bind
  (;; Rebind important yasnippet actions
   ("C-c y i" . yas-insert-snippet)
   ("C-c y n" . yas-new-snippet)
   ("C-c y v" . yas-visit-snippet-file)))

(use-package display-line-numbers
  :ensure nil
  :hook (prog-mode . display-line-numbers-mode)
  :init
  (column-number-mode 1))

(use-package server
  :ensure nil
  :if window-system
  :hook (after-init . server-mode))

(use-package htmlize
  :ensure t)

(use-package vterm
  :ensure t
  :config
  ;; Custom vterm functions
  (defun vterm-new (name)
    "Create a new vterm buffer named *vterm-NAME*."
    (interactive "sName: ")
    (let ((vterm-buffer-name (format "*vterm-%s*" name)))
      (vterm)))

  (defun vterm-cleanup ()
    "Kill all vterm buffers that are not visible."
    (interactive)
    (dolist (buf (buffer-list))
      (when (and (string-prefix-p "*vterm" (buffer-name buf))
                 (not (get-buffer-window buf)))
        (kill-buffer buf)))))

(use-package eldoc-box
  :ensure t
  :init
  (add-hook 'eglot-managed-mode-hook #'eldoc-box-hover-at-point-mode t)
  :custom
  ;; Keep the box compact; long docs scroll rather than cover the buffer.
  ;; In a terminal a "pixel" is a character cell, so the limits there
  ;; are in columns and lines.
  ;; The width is counted in columns, not pixels: language servers
  ;; pre-format signatures to ~80 columns, so a narrower box re-wraps
  ;; their parameter lists.  88 leaves a little slack over that.
  (eldoc-box-max-pixel-width
   (lambda ()
     (if (display-graphic-p)
         (min (* 88 (frame-char-width)) (- (frame-pixel-width) 64))
       (min 88 (- (frame-width) 8)))))
  (eldoc-box-max-pixel-height
   (lambda () (if (display-graphic-p) 400 (min 20 (/ (frame-height) 2)))))
  (eldoc-box-clear-with-C-g t)
  :custom-face
  (eldoc-box-body ((t (:inherit tooltip))))
  ;; Border shares the body background, so the border width below acts
  ;; as padding instead of a hard outline.
  (eldoc-box-border ((t (:inherit tooltip))))
  ;; Terminals can't draw a strike-through, so use an underline there.
  (eldoc-box-markdown-separator
   ((((type graphic)) (:inherit shadow :strike-through t :extend t :height 0.4))
    (t (:inherit shadow :underline t :extend t))))
  :config
  ;; Padding: border (all sides) + fringes (extra horizontal room).
  ;; Graphical frames only; terminals ignore these parameters and get
  ;; the equivalent from `my/eldoc-box-tty-padding' below.
  (setf (alist-get 'internal-border-width eldoc-box-frame-parameters) 10
        (alist-get 'child-frame-border-width eldoc-box-frame-parameters) 10
        (alist-get 'left-fringe eldoc-box-frame-parameters) 6
        (alist-get 'right-fringe eldoc-box-frame-parameters) 6)

  (defun my/eldoc-box-prettify ()
    "Looser line spacing and flat code blocks inside the doc box."
    (setq-local line-spacing 0.15)
    ;; Code blocks get their own background from the theme, which reads
    ;; as stripes inside the box; blend them into the body instead.
    ;; Faces that inherit it (pre, inline code) keep their foregrounds.
    (face-remap-set-base 'markdown-code-face '(:inherit fixed-pitch))
    ;; Terminal vertical padding: a blank header line and mode line in
    ;; the body colour.  Unlike blank lines in the text, these stay put
    ;; when a long doc scrolls.
    (unless (display-graphic-p)
      (dolist (face '(header-line mode-line mode-line-active mode-line-inactive))
        (face-remap-set-base face '(:inherit eldoc-box-body)))
      (setq header-line-format " "
            mode-line-format " ")))
  (add-hook 'eldoc-box-buffer-hook #'my/eldoc-box-prettify)

  ;; The separator sits between two blank lines that are shrunk to 0.4
  ;; height.  A terminal can't shrink them, and its separator is an
  ;; underline at the bottom of a row of its own, so the gap above the
  ;; rule comes out a row taller than the gap below.  Drop the blank
  ;; line above; the separator's own row is gap enough.
  (defun my/eldoc-box-tty-tighten-separator ()
    "Remove the blank lines above each markdown separator on a terminal."
    (unless (display-graphic-p)
      (save-excursion
        (goto-char (point-min))
        (let ((inhibit-read-only t) prop)
          (while (setq prop (text-property-search-forward 'markdown-hr))
            (save-excursion
              (goto-char (prop-match-beginning prop))
              (let ((end (point)))
                (skip-chars-backward "\n")
                (when (> (- end (point)) 1)
                  (delete-region (1+ (point)) end)))))))))
  ;; Late, so it sees the gaps after eldoc-box has condensed them.
  (add-hook 'eldoc-box-buffer-hook #'my/eldoc-box-tty-tighten-separator 90)

  (defconst my/eldoc-box-tty-padding 2
    "Columns of padding on each side of the doc box in a terminal.
Roughly the 16 pixels of border and fringe a graphical frame gets.")

  ;; Terminal horizontal padding: window margins.  eldoc-box resets the
  ;; margins every time it shows the box, so set them again afterwards.
  (defun my/eldoc-box-tty-margins (&rest _)
    "Pad the doc box window with margins when it is on a terminal."
    (unless (display-graphic-p)
      (set-window-margins (selected-window)
                          my/eldoc-box-tty-padding
                          my/eldoc-box-tty-padding)))
  (add-hook 'eldoc-box-frame-hook #'my/eldoc-box-tty-margins)

  ;; eldoc-box clamps the box to the parent frame's size minus 32
  ;; "pixels".  In a terminal that is 32 lines/columns, which squashes
  ;; the box to a single line on ordinary terminal sizes.  Redo the
  ;; sizing there without the clamp; the max-pixel limits above already
  ;; keep the box inside the frame.  The width also makes room for the
  ;; padding margins; the height already counts the padding lines.
  (define-advice eldoc-box--update-childframe-geometry
      (:after (frame window) my/tty-size)
    (unless (display-graphic-p frame)
      (let* ((limit (lambda (v) (if (functionp v) (funcall v) v)))
             (size (window-text-pixel-size
                    window nil nil
                    (funcall limit eldoc-box-max-pixel-width)
                    (funcall limit eldoc-box-max-pixel-height)
                    t))
             (width (+ 1 (car size) (* 2 my/eldoc-box-tty-padding)))
             (height (cdr size))
             (pos (funcall eldoc-box-position-function width height)))
        (set-frame-size frame width height)
        (set-frame-position frame (car pos) (cdr pos))))))

(use-package markdown-mode
  :ensure t
  :custom
  (markdown-fontify-code-blocks-natively t)
  (markdown-hide-urls t))
