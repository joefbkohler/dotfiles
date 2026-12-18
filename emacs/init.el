;;; Emacs --- Init file -*- lexical-binding: t; -*-
;; Copyright (C) 2025  Joe Köhler

;; Author: Joe Köhler <joe.fb.kohler@gmail.com>

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.
;;; Commentary:

;; TODO:
;; Create tree-sitter based which-function-func
;; Configure which-function-mode: face, format, functions
;; dependency checker: aspell/hunspell

;;; Code:
;; Basic required packages that should always be loaded. Mostly just functions
;; declarations, variable settings and keybindings. Other packages require
;; these as well.
(require 'joes-utils)
(require 'joes-keybindings)
(require 'joes-theme)
(require 'joes-package)
(require 'xdg)

;; Global variables
;; -- General
(setopt
    user-full-name  "Joe Köhler"
    user-mail-address "joe.fb.kohler@gmail.com"

    ring-bell-function 'joes-blink-minibuffer
    scroll-conservatively 10000
    pixel-scroll-precision-mode t
    scroll-step 1
    visible-bell nil
    enable-recursive-minibuffers t
    compilation-ask-about-save nil
    compilation-save-buffers-predicate 'ignore
    grep-save-buffers nil
    completions-detailed t
    imenu-max-item-length nil
    treesit-font-lock-level 4
    diff-font-lock-syntax 'hunk-also
    split-window-preferred-function #'joes-split-window-skip-leftmost
    ;; Allow flymake to run in my init secondary files.
    ;; It needs to be abbreviated (for reasons) and use file-truename to follow
    ;; symlink. But first expand-file-name allows me to use xdg
    trusted-content `(,(abbreviate-file-name
                           (file-truename
                               (expand-file-name "emacs/joes/" (xdg-config-home))))))

(put 'narrow-to-region 'disabled nil)
(setq-default tab-width 4)

;; Local envinronment configuration
(ignore-errors (load-file (expand-file-name "emacs/local.el" (xdg-config-home))))

;; Default minor modes globally pre-loaded
(minibuffer-depth-indicate-mode 1)
(savehist-mode 1)
(column-number-mode 1)
(global-visual-line-mode 1)
(show-paren-mode 1)
(electric-pair-mode 1)
(electric-indent-mode 1)
(delete-selection-mode 1)
(cua-selection-mode 1)
(which-function-mode 1)
(fringe-mode '(8 . 0))

;; Minor modes globally unloaded
(menu-bar-mode 0)
(ignore-errors (scroll-bar-mode 0))
(ignore-errors (tool-bar-mode 0))

;; -- External packages configuration and modes

(joes-package-initialize)
(joes-package-treesit-init-langs)

(eval-when-compile
    (require 'use-package))

(setq use-package-compute-statistics t)

(use-package joes-modes-configs
    :demand t)

(use-package joes-ispell)

(use-package joes-mode-line
    :demand t)

(use-package joes-latex
    :commands latex-mode)

(use-package joes-unity
    :after dape
    :config
    (defvar savehist-additional-variables)
    (add-to-list 'savehist-additional-variables 'joes-unity-project-paths))

(use-package transient
    :init
    (setopt transient-values-file
        (locate-user-emacs-file "transient-values.el")))

(use-package gptel
    :hook (gptel-mode . joes-gptel-mode-config)
    :config
    (defvar gptel--openai-oauth-token-file)
    (setq gptel--openai-oauth-token-file
        (expand-file-name "gptel/openai-oauth-token" (xdg-cache-home)))
    (add-hook 'gptel-post-response-functions #'joes-org-latex-preview-region))

(use-package joes-ai
    :commands (joes-ai-preload-local-models joes-ai-gptel)
    :mode ("\\.gptel\\'" . joes-ai-gptel-file-mode)
    :init
    (add-to-list 'file-coding-system-alist '("\\.gptel\\'" utf-8 . utf-8))
    (defun joes-ai-require (&rest _)
        "Load `joes-ai' before running gptel commands."
        (require 'joes-ai))
    (declare-function joes-ai-require "joes-ai")
    (declare-function joes-keybinding-ai "joes-keybindings")
    (advice-add 'gptel :before #'joes-ai-require)
    (advice-add 'gptel-menu :before #'joes-ai-require)
    :config
    (joes-keybinding-ai))

;; Useful to get the environment variables, only run in OSX
(use-package exec-path-from-shell
    :if (memq window-system '(mac ns))
    :config
    (declare-function exec-path-from-shell-initialize "exec-path-from-shell")
    (exec-path-from-shell-initialize))
 
(use-package zenburn-theme
    :config
    (joes-theme-apply-zenburn)
    (when joes-use-transparency
        (joes-theme-darker-transparent-background)))

(use-package eglot
    :commands eglot-ensure
    :hook (eglot-managed-mode . joes-eglot-config)
    :config
    (joes-theme-apply-eglot))
 
(use-package cape
    :config
    (declare-function cape-capf-super "cape")
    (declare-function cape-dabbrev "cape")
    (declare-function cape-file "cape")
    (declare-function cape-wrap-inside-code "cape")
    (declare-function cape-wrap-nonexclusive "cape")
    (add-hook 'completion-at-point-functions (cape-capf-super #'cape-dabbrev #'ispell-completion-at-point))
    (add-hook 'completion-at-point-functions #'cape-file)
    
    (advice-add 'pcomplete-completions-at-point :around #'cape-wrap-nonexclusive)
    (advice-add 'eglot-completion-at-point :around #'cape-wrap-inside-code))

(use-package magit
    :commands magit-status
    :custom
    (magit-diff-fontify-hunk 'all)
    :init
    (defun joes-git-commit-mode-config ()
        (joes-keybindings-git-commit))
    :hook (git-commit-mode . joes-git-commit-mode-config)
    :config
    (declare-function magit-auto-revert-mode "magit")
    (setq magit-save-repository-buffers nil)
    (magit-auto-revert-mode -1)
    (joes-theme-apply-magit))
 
(use-package flymake
    :config
    (setq-default elisp-flymake-byte-compile-load-path
        (append elisp-flymake-byte-compile-load-path load-path))
    (joes-theme-apply-flymake))
 
(use-package logview
    :mode ("\\.log\\'$" . logview-mode)
    :config
    (joes-theme-apply-logview))

(use-package yaml-ts-mode
    :mode ("\\.ya?ml\\'$" . yaml-ts-mode))

(use-package org
    :defer t
    :config
    (joes-theme-apply-org)
    (setopt org-startup-with-latex-preview t
        org-preview-latex-image-directory (expand-file-name "emacs/ltximg/" (xdg-cache-home))
        org-preview-latex-default-process 'dvisvgm
        org-format-latex-options (plist-put (copy-sequence org-format-latex-options) :scale 1.1))
    (setq org-format-latex-header
        (let ((base (default-value 'org-format-latex-header)))
            (if (string-match-p "\\\\everymath" base)
                base
                (concat base
                    "\n\\usepackage{bm}"
                    "\n\\everymath{\\mathversion{bold}}"
                    "\n\\everydisplay{\\mathversion{bold}}"))))
    (add-to-list 'org-latex-packages-alist '("" "fourier" t))
    (add-hook 'text-scale-mode-hook #'joes-org-latex-preview-rescale)
    (advice-add 'org-latex-preview :after
        (lambda (&rest _) (joes-org-latex-preview-rescale))
        '((name . joes-org-latex-preview-rescale-advice))))

(use-package valign
    :hook (org-mode . valign-mode))
 
(use-package pdf-tools
    :mode ("\\.pdf\\'$" . pdf-view-mode)
    :config
    (declare-function pdf-tools-install "pdf-tools")
    (pdf-tools-install :no-query))
  
;; Terminal Emulator
(use-package eat
    :commands eat eat-other-window
    :init
    (joes-keybindings-eat)
    :config
    (declare-function eat-compile-terminfo "eat")
    (eat-compile-terminfo)
    (setopt eat-kill-buffer-on-exit t))
 
(use-package ligature
    :functions global-ligature-mode
    :config
    (declare-function global-ligature-mode "ligature")
    (joes-theme-set-ligatures)
    (global-ligature-mode))

(use-package vertico
    :config
    (declare-function vertico-mode "vertico")
    (declare-function vertico-multiform-mode "vertico")
    (vertico-mode)
    (vertico-multiform-mode)
    (joes-keybindings-vertico)
    (joes-theme-apply-vertico)
    (setopt vertico-multiform-categories
      '((consult-grep buffer))))

(use-package orderless
    :config
    (setq orderless-smart-case nil)
    (setq completion-ignore-case t)
    (setq read-file-name-completion-ignore-case t)
    (setopt completion-styles '(basic orderless partial-completion))
    (add-to-list 'completion-category-overrides
        '(eglot-capf (styles orderless basic))))

(use-package marginalia
    :init
    (defun joes-marginalia-annotate-imenu (cand)
        "Annotate imenu CAND with its LSP kind, else with the Marginalia annotation."
        (if-let* ((kind (get-text-property (1- (length cand)) 'imenu-kind cand)))
            (concat #(" " 0 1 (marginalia--align t)) marginalia-separator (propertize kind 'face 'marginalia-type))
            (marginalia-annotate-imenu cand)))
    :config
    (declare-function marginalia-mode "marginalia")
    (declare-function marginalia-annotate-imenu "marginalia")
    (marginalia-mode)
    (setf (alist-get 'imenu marginalia-annotators)
        (list 'joes-marginalia-annotate-imenu 'builtin 'none))
    (setopt marginalia-separator "  "))

(use-package nerd-icons-completion
    :after marginalia
    :config
    (declare-function nerd-icons-completion-mode "nerd-icons-completion")
    (nerd-icons-completion-mode)
    (add-hook 'marginalia-mode-hook 'nerd-icons-completion-marginalia-setup)
    (setq nerd-icons-font-family joes-default-font-family))

(use-package consult
    :demand t
    :init
    (defun joes-minibuffer-complete()
        "This function allows use of tab partial completion when in minibuffer.
It still allows consult completion in eval-expression."
        (when (not (string= current-minibuffer-command "eval-expression"))
            (setq-local completion-in-region-function #'completion--in-region)))
    :hook ((minibuffer-mode . joes-minibuffer-complete))
    :config
    (recentf-mode)
    (declare-function consult-completion-in-region "consult")
    (setq-default completion-in-region-function #'consult-completion-in-region)
    (joes-keybindings-consult))

(provide 'init)
;;; init.el ends here.
