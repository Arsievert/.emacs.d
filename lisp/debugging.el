;;; debugging.el    -*- lexical-binding: t -*-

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

;; Debugger (dape) installation, settings and UI.

;;; Code:

;; Commands live under C-x C-a (d starts a session, b toggles a breakpoint).
;; `native' is a C/C++/Rust config that guesses the build directory, build
;; command and binary.  Override per project with `my/debug-projects'.
(use-package dape
  :ensure t
  :custom
  (dape-buffer-window-arrangement 'right)
  :config
  (defvar my/dape-build-systems
    '(("Makefile"       . "make")
      ("makefile"       . "make")
      ("GNUmakefile"    . "make")
      ("CMakeLists.txt" . "cmake --build build")
      ("Cargo.toml"     . "cargo build"))
    "Build files `native' looks for, and the command that builds each.")

  (defvar my/dape-binary-dirs '("build" "bin" "." "build/out" "target/debug")
    "Where `native' looks for a binary, relative to the build directory.")

  (defun my/dape-root ()
    "Nearest directory with a build file, else the project root."
    (or (locate-dominating-file
         default-directory
         (lambda (dir)
           (seq-some (lambda (system)
                       (file-exists-p (expand-file-name (car system) dir)))
                     my/dape-build-systems)))
        (dape-command-cwd)))

  (defun my/dape-compile ()
    "Build command for `my/dape-root', or nil."
    (let ((root (my/dape-root)))
      (seq-some (lambda (system)
                  (and (file-exists-p (expand-file-name (car system) root))
                       (cdr system)))
                my/dape-build-systems)))

  (defun my/dape--binary-p (file)
    "Non-nil if FILE is an executable that is not a script."
    (and (file-regular-p file)
         (file-executable-p file)
         (with-temp-buffer
           (insert-file-contents-literally file nil 0 2)
           (not (equal (buffer-string) "#!")))))

  (defun my/dape-program ()
    "Newest binary under `my/dape-root', else one named after the directory."
    (let* ((root (my/dape-root))
           (default-directory root)
           (binaries
            (seq-mapcat
             (lambda (dir)
               (and (file-directory-p dir)
                    (seq-filter #'my/dape--binary-p
                                (directory-files dir t "\\`[^.]" t))))
             my/dape-binary-dirs))
           (newest
            (car (sort binaries
                       (lambda (a b)
                         (time-less-p
                          (file-attribute-modification-time (file-attributes b))
                          (file-attribute-modification-time (file-attributes a))))))))
      (tramp-file-local-name
       (if newest
           (file-relative-name newest root)
         (let ((name (file-name-nondirectory (directory-file-name root))))
           (if (file-directory-p "build")
               (file-name-concat "build" name)
             name))))))

  ;; Build `native' on lldb-dap, or gdb where there is none.  The xcrun
  ;; lookup is for macOS, which keeps lldb-dap off PATH.
  (let* ((lldb-dap
          (or (executable-find "lldb-dap")
              (and (executable-find "xcrun")
                   (ignore-errors (car (process-lines "xcrun" "-f" "lldb-dap"))))))
         (base (copy-tree (alist-get (if lldb-dap 'lldb-dap 'gdb) dape-configs))))
    (when lldb-dap
      (setq base (plist-put base 'command lldb-dap)))
    (setf (alist-get 'native dape-configs)
          (append '(command-cwd my/dape-root
                    compile my/dape-compile
                    :program my/dape-program
                    :cwd ".")
                  (cl-loop for (key value) on base by #'cddr
                           unless (memq key '(command-cwd compile :program :cwd))
                           append (list key value)))))

  ;; Apply `my/debug-projects' as directory-local `dape-command'.
  (defun my/debug-register-projects ()
    "Apply `my/debug-projects'."
    (interactive)
    (pcase-dolist (`(,directory . ,command) my/debug-projects)
      (let ((class (intern (concat "my/debug:" (expand-file-name directory)))))
        (dir-locals-set-class-variables
         class `((nil . ((dape-command . ,command)))))
        (dir-locals-set-directory-class (expand-file-name directory) class))))
  (my/debug-register-projects)

  ;; Debug buttons, shown in the REPL's header line.
  (defvar my/dape-buttons
    '((dape-continue "nf-cod-debug_continue"   "Continue (1)")
      (dape-next     "nf-cod-debug_step_over"  "Step over (2)")
      (dape-step-in  "nf-cod-debug_step_into"  "Step in (3)")
      (dape-step-out "nf-cod-debug_step_out"   "Step out (4)")
      (dape-pause    "nf-cod-debug_pause"      "Pause")
      (dape-restart  "nf-cod-debug_restart"    "Rebuild and restart")
      (dape-kill     "nf-cod-debug_stop"       "Stop the program")
      (dape-quit     "nf-cod-debug_disconnect" "Quit and close the debug windows")
      (dape-breakpoint-toggle "nf-cod-circle_filled" "Toggle breakpoint at point (5)"))
    "Debug buttons, as (COMMAND NERD-ICON HELP).")

  (defun my/dape-button-bar ()
    "The debug buttons, as a header line."
    (mapconcat
     (pcase-lambda (`(,command ,icon ,help))
       (let ((map (make-sparse-keymap)))
         (define-key map [header-line mouse-1] command)
         (define-key map [header-line down-mouse-1] #'ignore)
         (propertize (format " %s " (if (require 'nerd-icons nil t)
                                        (nerd-icons-codicon icon)
                                      help))
                     'keymap map
                     'mouse-face 'dape-header-line-hover-face
                     'help-echo help)))
     my/dape-buttons ""))

  ;; 1-5 drive the debugger in normal state while a session is live.
  (with-eval-after-load 'evil
    (evil-define-minor-mode-key '(normal motion) 'dape-active-mode
      "1" #'dape-continue
      "2" #'dape-next
      "3" #'dape-step-in
      "4" #'dape-step-out
      "5" #'dape-breakpoint-toggle)
    (add-hook 'dape-active-mode-hook #'evil-normalize-keymaps))

  ;; Clickable breakpoints in every code buffer.
  (dape-breakpoint-global-mode 1)

  ;; A terminal has no fringe, so keep a margin open to click instead.
  (defun my/dape-terminal-margin ()
    "Give this buffer a breakpoint margin on a terminal."
    (when (and dape-breakpoint-mode
               (not (display-graphic-p))
               (< left-margin-width 2))
      (setq-local left-margin-width 2)
      (dolist (window (get-buffer-window-list nil nil t))
        (set-window-margins window left-margin-width right-margin-width))))
  (add-hook 'dape-breakpoint-mode-hook #'my/dape-terminal-margin)

  ;; Solid title bars to separate the info panels.
  (defun my/dape-info-title-bar ()
    "Make this info panel's header line a solid bar."
    (face-remap-add-relative
     'header-line
     `(:background ,(face-foreground 'vertical-border nil t)
       :foreground ,(face-foreground 'default nil t))))
  (add-hook 'dape-info-parent-mode-hook #'my/dape-info-title-bar)
  (set-face-attribute 'dape-header-line-active-face nil
                      :inherit 'default :weight 'bold)
  (set-face-attribute 'dape-header-line-inactive-face nil
                      :inherit 'header-line)

  ;; REPL: no banner, no ^M in program output, buttons in a title bar.
  (defun my/dape-repl-setup ()
    "Tidy the REPL buffer."
    (when comint-last-prompt
      (let ((inhibit-read-only t))
        (delete-region (point-min) (car comint-last-prompt))))
    (add-hook 'comint-output-filter-functions #'comint-strip-ctrl-m nil t)
    (setq-local header-line-format (my/dape-button-bar))
    (my/dape-info-title-bar))
  (add-hook 'dape-repl-mode-hook #'my/dape-repl-setup)

  ;; Save buffers before starting.
  (add-hook 'dape-start-hook (lambda () (save-some-buffers t t)))

  ;; Close the compilation window after a successful build.
  (defun my/dape-dismiss-compile (buffer)
    "Kill compilation BUFFER and its window."
    (quit-windows-on buffer t))
  (add-hook 'dape-compile-hook #'my/dape-dismiss-compile))
