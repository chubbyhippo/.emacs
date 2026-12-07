;;; -*- lexical-binding: t -*-
(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(bookmark-save-flag t)
 '(completion-preview-minimum-symbol-length 2)
 '(context-menu-mode t)
 '(delete-selection-mode t)
 '(display-line-numbers 'relative)
 '(electric-pair-delete-adjacent-pairs t)
 '(electric-pair-mode t)
 '(fido-vertical-mode t)
 '(global-auto-revert-mode t)
 '(global-auto-revert-non-file-buffers t)
 '(global-completion-preview-mode t)
 '(icomplete-in-buffer t)
 '(isearch-lazy-count t)
 '(mouse-1-double-click-prefer-symbols t)
 '(package-selected-packages '(expreg))
 '(pixel-scroll-precision-mode t)
 '(recentf-mode t)
 '(repeat-mode t)
 '(ring-bell-function 'ignore)
 '(save-place-mode t)
 '(savehist-mode t)
 '(select-active-regions nil)
 '(set-mark-command-repeat-pop t)
 '(use-short-answers t)
 '(which-key-mode t)
 '(windmove-default-keybindings '([ignore] shift))
 '(windmove-mode t)
 '(windmove-swap-states-default-keybindings '([ignore] control shift)))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(default ((t (:inherit nil :extend nil :stipple nil :background "white" :foreground "black" :inverse-video nil :box nil :strike-through nil :overline nil :underline nil :slant normal :weight regular :height 150 :width normal :foundry "JB" :family "JetBrainsMonoNL Nerd Font")))))

(use-package completion-preview
  :bind (:map completion-preview-active-mode-map
              ("M-i" . completion-preview-complete)
              ("M-n" . completion-preview-next-candidate)
              ("M-p" . completion-preview-prev-candidate)))

(use-package eglot
  :bind (:map eglot-mode-map
              ("C-c a" . eglot-code-actions)
              ("C-c f" . eglot-format)
              ("C-c e" . eglot-code-action-extract)
              ("C-c i" . eglot-inlay-hints-mode)
              ("C-c l" . eglot-events-buffer)
              ("C-c o" . eglot-code-action-organize-imports)
              ("C-c q" . eglot-code-action-quickfix)
              ("C-c r" . eglot-rename)
              ("C-c s" . eglot-shutdown)
              ("C-c R" . eglot-reconnect))
  :hook ((python-mode
          python-ts-mode
          typescript-mode
          typescript-ts-mode)
         . eglot-ensure))

(use-package expreg
  :ensure t
  :bind (("C--" . expreg-contract)
         ("C-=" . expreg-expand)
         (:repeat-map expreg-repeat-map
                      ("-" . expreg-contract)
                      ("=" . expreg-expand))))
