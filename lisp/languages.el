;;; languages.el    -*- lexical-binding: t -*-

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

;; Language/LSP specific package installation and settings.

;;; Code:

(use-package eglot
  :ensure nil
  :config
  (add-to-list 'eglot-server-programs
               '((python-mode python-ts-mode) . ("pylsp"))))

;; C packages and configurations
(defvar my/c-profiles
  ;; Select one of these in the my/c-profile configuration in config.el.
  '((default . (:style "linux" :indent 4 :tabs nil))
    (kernel  . (:style "linux" :indent 8 :tabs t))
    (allman  . (:style "bsd"   :indent 4 :tabs nil))
    (gnu     . (:style "gnu"   :indent 2 :tabs nil))))

;; Helper function to make the profiles easily accessable.
(defun my/c-profile (key)
  (plist-get (alist-get my/c-profile my/c-profiles
                        (alist-get 'default my/c-profiles))
             key))

(use-package cc-mode
  :ensure nil
  :custom
  (c-basic-offset (my/c-profile :indent))
  (c-default-style `((c-mode . ,(my/c-profile :style))
                     (c++-mode . ,(my/c-profile :style))))

  :hook
  ;; Runs for every cc-mode language.
  (c-mode-common . (lambda ()
                     (setq-local tab-width (my/c-profile :indent))
                     (setq-local indent-tabs-mode (my/c-profile :tabs))
                     ;; Function call/definition highlighting.
                     (font-lock-add-keywords nil
                                             '(("\\<\\([a-z0-9A-Z_]*\\)(" 1 font-lock-function-name-face))))))

;; Rust packages and configurations
(use-package rust-mode
  :ensure t)

;; Fish shell language
(use-package fish-mode
  :ensure t)

(use-package pyvenv
  :ensure t
  :hook (python-mode . pyvenv-mode)
  :config
  ;; This function automatically activates a .venv directory in the current project root.
  ;; Usage: M-x activate-venv
  ;;        Run from anywhere in your project to activate the .venv
  (defun activate-venv ()
    "Activate .venv in the current project root"
    (interactive)
    ;; Configure directory to root of project
    (let ((default-directory (locate-dominating-file "." ".git")))
      (if default-directory
          (let ((venv (expand-file-name ".venv" default-directory)))
            (if (file-directory-p venv)
                (pyvenv-activate venv)))))))

(use-package dape
  :ensure t)

(use-package dockerfile-mode
  :ensure t)

;; BitBake recipes/classes/appends (local package: lisp/packages/bb-mode.el)
(use-package bb-mode
  :ensure nil
  :load-path "lisp/packages/"
  :mode ("\\.bb\\'" "\\.bbappend\\'" "\\.bbclass\\'" "\\.inc\\'"))

;; Yocto build trees over TRAMP: recipes as bitbake sees them, what is in
;; the image and why, kernel config, device tree, disassembly and oops
;; decoding (local package: lisp/packages/yocto-companion/).
;; Everything lives under the C-c K prefix; C-c K K is a menu of it all.
;; In recipe files `yc-bb-mode' makes M-. follow classes, includes,
;; file:// entries, variables and tasks.
(use-package yocto-companion
  :ensure nil
  :load-path "lisp/packages/yocto-companion/"
  :commands (yc-menu yc-guide
             yc-project-add yc-project-switch yc-project-info yc-refresh
             yc-oops-mode yc-oops-decode-region yc-disassemble
             yc-config-show yc-recipe-visit yc-dtb-decompile yc-clangd-setup
             yc-recipe-info yc-recipe-var yc-recipe-task yc-whence yc-unit
             yc-package-info yc-layers-grep yc-bitbake)
  :hook (bb-mode . yc-bb-mode)
  :bind-keymap ("C-c K" . yc-command-map)
  ;; Projects can be declared here, or added per machine with
  ;; M-x yc-project-add (kept out of git).  See `yc-projects' for the keys.
  ;; :custom
  ;; (yc-projects
  ;;  '(("rpi" :root "/podman:my-builder:/workdir/build/")
  ;;    ("imx" :root "/ssh:buildhost|podman:yocto:/work/build/"
  ;;           :init ". ../poky/oe-init-build-env ."
  ;;           :kernel-recipe "linux-imx")))
  )

(use-package yaml-mode
  :ensure t)

(use-package systemd
  :ensure t)
