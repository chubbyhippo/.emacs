;;; .emacs --- My Emacs configuration -*- lexical-binding: t -*-

;;; Commentary:
;; My .emacs configuration

;;; Code:

(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(backup-by-copying t)
 '(backup-directory-alist '(("." . "~/.emacs.d/backups")))
 '(before-save-hook '((lambda nil (setq buffer-backed-up nil))))
 '(bookmark-save-flag t)
 '(column-number-mode t)
 '(completion-eager-display t)
 '(completion-eager-update t)
 '(completion-ignore-case t t)
 '(completion-preview-ignore-case t)
 '(completion-preview-minimum-symbol-length 1)
 '(completion-show-help nil)
 '(completion-styles '(basic substring flex initials partial-completion))
 '(completions-detailed t)
 '(completions-format 'vertical)
 '(completions-max-height 8)
 '(completions-sort 'historical)
 '(context-menu-mode t)
 '(custom-enabled-themes nil)
 '(delete-old-versions t)
 '(delete-selection-mode t)
 '(dired-kept-versions 100)
 '(display-line-numbers t)
 '(display-time-day-and-date t)
 '(duplicate-line-final-position -1)
 '(duplicate-region-final-position -1)
 '(ediff-split-window-function 'split-window-horizontally)
 '(ediff-window-setup-function 'ediff-setup-windows-plain)
 '(electric-pair-delete-adjacent-pairs t)
 '(electric-pair-mode t)
 '(flymake-show-diagnostics-at-end-of-line t)
 '(font-use-system-font t)
 '(global-auto-revert-mode t)
 '(global-auto-revert-non-file-buffers t)
 '(global-completion-preview-mode t)
 '(global-so-long-mode t)
 '(global-xref-mouse-mode t)
 '(inhibit-startup-screen t)
 '(isearch-allow-motion t)
 '(isearch-allow-scroll 'unlimited)
 '(isearch-lazy-count t)
 '(kept-new-versions 100)
 '(kept-old-versions 100)
 '(major-mode-remap-alist
   '((c++-mode . c++-ts-mode) (c-mode . c-ts-mode)
     (java-mode . java-ts-mode) (python-mode . python-ts-mode)))
 '(mouse-1-double-click-prefer-symbols t)
 '(pixel-scroll-precision-mode t)
 '(read-buffer-completion-ignore-case t)
 '(read-file-name-completion-ignore-case t)
 '(recentf-mode t)
 '(repeat-mode t)
 '(ring-bell-function 'ignore)
 '(save-interprogram-paste-before-kill t)
 '(save-place-mode t)
 '(savehist-mode t)
 '(scroll-bar-mode nil)
 '(select-active-regions nil)
 '(set-mark-command-repeat-pop t)
 '(speedbar-prefer-window t)
 '(speedbar-show-unknown-files t)
 '(speedbar-use-images nil)
 '(tab-always-indent 'complete)
 '(tool-bar-mode nil)
 '(tree-widget-image-enable nil)
 '(use-short-answers t)
 '(vc-make-backup-files t)
 '(version-control t)
 '(which-key-mode t)
 '(widget-image-enable nil)
 '(windmove-default-keybindings '([ignore] shift))
 '(windmove-mode t)
 '(windmove-swap-states-default-keybindings '([ignore] control shift))
 '(xterm-mouse-mode t))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(default ((t (:family "JetBrains Mono")))))

(global-set-key (kbd "C-,") #'duplicate-dwim)
(global-set-key (kbd "C-c ,") #'duplicate-dwim)
(global-set-key (kbd "C-c C-,") #'duplicate-dwim)

(defvar-keymap my-duplicate-repeat-map
  :repeat t
  ","   #'duplicate-dwim
  "C-," #'duplicate-dwim)

(defun move-line-up ()
  "Move the current line up by one line."
  (interactive)
  (transpose-lines 1)
  (forward-line -2))

(defun move-line-down ()
  "Move the current line down by one line."
  (interactive)
  (forward-line 1)
  (transpose-lines 1)
  (forward-line -1))

(global-set-key (kbd "M-N") #'move-line-down)
(global-set-key (kbd "M-P") #'move-line-up)
(global-set-key (kbd "M-S-<down>") #'move-line-down)
(global-set-key (kbd "M-S-<up>") #'move-line-up)

(use-package bookmark
  :bind (("C-c b m" . bookmark-set)
         ("C-c b j" . bookmark-jump)
         ("C-c b l" . list-bookmarks)
         ("C-c b d" . bookmark-delete)))

(use-package completion-preview
  :bind (:map completion-preview-active-mode-map
              ("C-n" . completion-preview-next-candidate)
              ("C-p" . completion-preview-prev-candidate)))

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
  :hook ((c++-ts-mode
          c-ts-mode
          go-ts-mode
          java-ts-mode
          python-ts-mode
          rust-ts-mode
          typescript-ts-mode)
         . eglot-ensure))

(use-package flymake
  :bind (:map flymake-mode-map
              ("M-n" . flymake-goto-next-error)
              ("M-p" . flymake-goto-prev-error))
  :hook (emacs-lisp-mode . flymake-mode))

(use-package minibuffer
  :bind (:map minibuffer-local-completion-map
              ("C-n" . minibuffer-next-completion)
              ("C-p" . minibuffer-previous-completion)
              :map completion-in-region-mode-map
              ("C-n" . minibuffer-next-completion)
              ("C-p" . minibuffer-previous-completion)))

(use-package expreg
  :ensure t
  :bind (("C-=" . expreg-expand)
         ("C--" . expreg-contract)))

(use-package multiple-cursors
  :ensure t
  :bind (("C-S-c C-S-c"   . mc/edit-lines)
         ("C->"           . mc/mark-next-like-this)
         ("C-<"           . mc/mark-previous-like-this)
         ("C-c C-<"       . mc/mark-all-like-this)
         ("C-S-<mouse-1>" . mc/add-cursor-on-click)))

(use-package nov
  :ensure t
  :mode ("\\.epub\\'" . nov-mode))

;;; .emacs ends here
