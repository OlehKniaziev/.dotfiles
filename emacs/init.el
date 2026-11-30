;; -*- lexical-binding: t; -*-

;; Custom
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(when (file-exists-p custom-file)
  (load custom-file))

(require 'package)

(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
(setq package-install-upgrade-built-in t)

(package-initialize)

;; (setq-local
;;  atm/mono-font-family "Berkeley Mono"
;;  atm/mono-font-size 16)

;; (setq-local
;;  atm/mono-font-family "CodeliaLigatures"
;;  atm/mono-font-size 16)

;; (setq-local
;;  atm/mono-font-family "Iosevka Term"
;;  atm/mono-font-size 14)

;; (setq-local
;;  atm/mono-font-family "Iosevka Chonk"
;;  atm/mono-font-size 15)

(setq-local
 atm/mono-font-family "Iosevka Cozy"
 atm/mono-font-size 17)

;; (setq-local
;;  atm/mono-font-family "MonoLisa"
;;  atm/mono-font-size 15)

;; (setq-local
;;  atm/mono-font-family "Triplicate A Code"
;;  atm/mono-font-size 16)

(set-frame-font (format "%s %d" atm/mono-font-family atm/mono-font-size) nil t)

(setq-local atm/emoji-font-family
            (if (equal system-type 'windows-nt)
                "Segoe UI Emoji"
              "Noto Color Emoji"))

(set-fontset-font t 'emoji atm/emoji-font-family nil 'prepend)

(custom-set-faces
 `(markdown-code-face ((t :inherit default))))

(use-package org
  :defer t

  :hook
  (org-mode . visual-line-mode)

  :config
  (setq org-startup-indented t)
  (setq org-directory "~/notes")
  (setq org-default-notes-file (concat org-directory "/ideas.org"))
  (setq org-agenda-files '("~/notes"))
  (setq org-capture-templates
        '(("i" "Idea" item (file+headline "~/notes/ideas.org" "Ideas")
           "- [ ] %?\n"))))

(use-package org-roam
  :ensure t
  :config
  (make-directory "~/notes/roam" t)
  (setq org-roam-directory (file-truename "~/notes/roam"))
  (org-roam-db-autosync-mode))

(use-package magit
  :ensure t
  :bind (:map project-prefix-map
              ("m" . magit))
  :config
  (add-to-list 'project-switch-commands '(magit "Magit") t))

(use-package transient
  :ensure t)

(use-package flycheck
  :ensure t)

(use-package yasnippet
  :ensure t
  :config
  (yas-global-mode 1))

(use-package orderless
  :ensure t
  :custom
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides nil))

(use-package consult
  :ensure t
  :custom
  (consult-async-split-style 'semicolon)

  :config
  (setq
   xref-show-xrefs-function 'consult-xref
   xref-show-definitions-function 'consult-xref))

(use-package embark
  :ensure t

  :bind
  (("C-;" . embark-act)))

(use-package embark-consult
  :ensure t)

(use-package marginalia
  :ensure t
  :bind (:map minibuffer-local-map
              ("M-A" . marginalia-cycle))
  :init
  (add-hook 'icomplete-minibuffer-setup-hook
            (lambda () (setq truncate-lines t)))
  (marginalia-mode))

(use-package eat
  :ensure t
  :defer t

  :config
  (setq eat-term-name "xterm"))

(use-package ghostel
  :ensure t
  :defer t)

(use-package ghostel-project
  :defer t

  :bind (:map project-prefix-map
              ("t" . ghostel-project))
  :config
  (add-to-list 'project-switch-commands '(ghostel-project "Ghostel") t))

(use-package markdown-mode
  :ensure t)

(use-package terraform-mode
  :ensure t)

(use-package groovy-mode
  :ensure t)

(use-package haskell-mode
  :ensure t
  :hook
  (haskell-mode . interactive-haskell-mode))

(use-package odin-mode
  :vc (:url "https://github.com/mattt-b/odin-mode"
            :rev :newest)
  :ensure t
  :mode "\\.odin\\'")

(use-package php-mode
  :ensure t)

(use-package go-mode
  :ensure t)

(use-package tuareg
  :ensure t)

(use-package paredit
  :ensure t
  :defer t)

(use-package which-key
  :config
  (setq which-key-show-eary-on-c-h t)
  (setq which-key-idle-delay 1)
  (setq which-key-idle-secondary-delay 0.05)
  (which-key-mode))

;; this procedure was shamelessly stolen from internet
(defun mode-line-render (left right)
  "return a string of `window-width' length containing left and right aligned respectively."
  (let* ((available-width (- (window-width) (length left) 3)))
    (format (format " %%s %%%ds " available-width) left right)))

(use-package eshell
  :defer t
  :config
  (add-hook 'eshell-load-hook #'eat-eshell-mode)
  (add-to-list 'eshell-modules-list 'eshell-smart))

(use-package dired
  :custom
  (dired-dwim-target t))

(use-package emacs
  :custom
  (frame-resize-pixelwise t)
  (enable-recursive-minibuffers t)
  (cursor-type 'box)

  :config
  ;; fido
  (require 'icomplete)

  (fido-vertical-mode)

  ;; address mode
  (global-goto-address-mode 1)

  ;; fonts
  (set-face-attribute 'fixed-pitch nil :family atm/mono-font-family)

  ;; whitespace mode
  (setq whitespace-style '(face tabs trailing space-before-tab indentation empty space-after-tab tab-mark))
  (global-whitespace-mode)

  ;; electric
  (electric-indent-mode -1)

  ;; minibuffer size
  (setq max-mini-window-height 0.35)

  ;; mode line
  (setq-default mode-line-format
                '((:eval
                   (mode-line-render
                    (format-mode-line
                     '(" "
                       mode-line-modified
                       " "
                       ;; (:propertize (:eval (meow-indicator)) face italic)
                       (:propertize " %b " face bold)
                       " (%l, %c) "
                       " %@ "))
                    (format-mode-line
                     '(" %i "
                       " %p%% "
                       (vc-mode vc-mode)
                       " %m "
                       "["
                       (:eval (current-time-string))
                       "]"))))))
  ;; scratch buffer
  (setq initial-major-mode 'fundamental-mode)
  (setq initial-scratch-message nil)

  ;; misc
  (setq save-interprogram-paste-before-kill t)
  (setq read-answer-short t)
  (setq revert-buffer-quick-short-answers t)
  (setq use-short-answers t)
  (setq echo-keystrokes 0.001))

;; theming
(use-package ef-themes
  :ensure t
  :defer t

  :config
  (setq ef-themes-italic-constructs t)
  (setq ef-themes-bold-constructs nil)
  ;; (set-face-underline 'ef-themes-underline-warning '(:style line :color "#c0b000"))
  ;; (set-face-underline 'ef-themes-underline-error '(:style line :color "#df2f2f"))
  ;; (set-face-underline 'ef-themes-underline-info '(:style line :color "#22b022"))
  )

;; theming
(use-package doric-themes
  :ensure t
  :defer t)

(use-package kaolin-themes
  :ensure t
  :defer t)

(use-package moe-theme
  :ensure t
  :defer t)

(use-package flexoki-themes
  :ensure t
  :defer t)

(use-package tao-theme
  :ensure t
  :defer t)

(use-package doom-themes
  :ensure t
  :defer t

  :config
  (setq doom-themes-enable-bold t
        doom-themes-enable-italic t))

(use-package monokai-theme
  :ensure t
  :defer t)

(use-package batppuccin
  :vc (:url "https://github.com/bbatsov/batppuccin-emacs" :rev :newest)
  :ensure t
  :defer t)

(use-package ligature
  :ensure t
  :config
  (ligature-set-ligatures
   't
   '(                                   ; group a
     ".." ".=" "..." "..<" "::" ":::" ":=" "::=" ";;" ";;;" "??" "???"
     ".?" "?." ":?" "?:" "?=" "**" "***" "/*" "*/" "/**"
                                        ; group b
     "<-" "->" "-<" ">-" "<--" "-->" "<<-" "->>" "-<<" ">>-" "<-<" ">->"
     "<-|" "|->" "-|" "|-" "||-" "<!--" "<#--" "<=" "=>" ">=" "<==" "==>"
     "<<=" "=>>" "=<<" ">>=" "<=<" ">=>" "<=|" "|=>" "<=>" "<==>" "||="
     "|=" "//=" "/="
                                        ; group c
     "<<" ">>" "<<<" ">>>" "<>" "<$" "$>" "<$>" "<+" "+>" "<+>" "<:" ":<"
     "<:<" "<~" "~>" "<~>" "<<~" "<~~" "~~>" "~~" "<|" "|>"
     "<|>" "<||" "||>" "<|||" "|||>" "</" "/>" "</>" "<*" "*>" "<*>" ":?>"
                                        ; group d
     "#(" "#{" "#[" "]#" "#!" "#?" "#=" "#_" "#_(" "##" "###" "####"
                                        ; group e
     "[|" "|]" "[<" ">]" "{!!" "!!}" "{|" "|}" "{{" "}}" "{{--" "--}}"
     "{!--" "//" "///" "!!"
                                        ; group f
     "www" "@_" "&&" "&&&" "&=" "~@" "++" "+++" "/\\" "\\/" "_|_" "||"
                                        ; group g
     "=:" "=:=" "=!=" "==" "===" "=/=" "=~" "~-" "^=" "__" "!=" "!==" "-~"
     "--" "---"))
  (global-ligature-mode t))

(setq-default indent-tabs-mode nil)
(setq-default tab-width 8)
(setq-default indent-line-function 'insert-tab)

(setq-default c-ts-mode-indent-offset 4)
(setq-default c-basic-offset 4)

(setq-default go-ts-mode-indent-offset 8)

(tool-bar-mode -1)
(scroll-bar-mode -1)
(menu-bar-mode -1)

(setq ring-bell-function 'ignore)

(setq-default display-line-numbers-widen t
              display-line-numbers-type 'relative
              display-line-numbers-width 5)
(global-display-line-numbers-mode 1)

(setq inhibit-startup-screen t)

(column-number-mode)

(recentf-mode 1)
(setq recentf-max-menu-items 25)
(setq recentf-max-saved-items 25)

(setq backup-directory-alist `(("." . "~/.emacs.d/saves")))

(defvar auto-mode-pairs
  '(("\\.h\\'" . c++-mode)
    ("\\.rs\\'" . rust-ts-mode)
    ("\\.yml\\'" . yaml-ts-mode)
    ("\\(Jenkinsfile\\|\\.Jenkinsfile\\'\\)" . groovy-mode)
    ("\\(dockerfile\\|containerfile\\)" . dockerfile-ts-mode)
    ("\\(cmakelists\\.txt\\|\\.cmake\\)" . cmake-ts-mode)
    ("\\.go\\'" . go-mode)
    ("\\.mod\\'" . go-mod-ts-mode)
    ("\\.cjs\\'" . js-ts-mode)
    ("\\.mjs\\'" . js-ts-mode)
    ("\\.ts\\'" . typescript-ts-mode)
    ("\\.mts\\'" . typescript-ts-mode)
    ("\\.tsx\\'" . tsx-ts-mode)
    ("\\.yaml\\'" . yaml-ts-mode)
    ("\\.proto\\'" . protobuf-mode)))

(dolist (pair auto-mode-pairs)
  (add-to-list 'auto-mode-alist pair))

(setq major-mode-remap-alist
      '((javascript-mode . js-ts-mode)
        (js-mode . js-ts-mode)
        (python-mode . python-ts-mode)
        ;; (c-mode . c-ts-mode)
        ;; (c++-mode . c++-ts-mode)
        (mhtml-mode . html-ts-mode)
        (html-mode . html-ts-mode)
        ;; (c-or-c++-mode . c-or-c++-ts-mode)
        ))

(add-hook 'yaml-ts-mode-hook (lambda ()
                               (setq-local tab-width 2)))

(add-hook 'typescript-ts-mode-hook (lambda ()
                                     (setq-local typescript-ts-mode-indent-offset 4)))

(add-hook 'sql-mode-hook (lambda ()
                           (setq-local tab-width 4)))

(defun atm/c++-ts-mode-indent-style ()
  `(((n-p-gp nil "declaration_list" "namespace_definition") parent-bol 0)
    ((n-p-gp nil "declaration_list" "linkage_specification") parent-bol 0)
    ,@(alist-get 'k&r (c-ts-mode--indent-styles 'cpp))))

(setq-default c-ts-mode-indent-style #'atm/c++-ts-mode-indent-style)

(setq-default c-indentation-style 'k&r)

(add-hook 'c++-mode-hook
          (lambda ()
            (c-set-style "k&r")
            (c-set-offset 'innamespace 0)
            (c-set-offset 'substatement-open 0)
            (setq-local c-basic-offset 4)))

(add-hook 'c-mode-hook
          (lambda ()
            (c-set-style "k&r")
            (c-set-offset 'substatement-open 0)))

;; misc
(setq eldoc-echo-area-use-multiline-p nil)
(setq eldoc-documentation-strategy #'eldoc-documentation-compose)

(defun atm/prog-mode-hook ()
  (interactive)
  (electric-indent-local-mode +1)
  (add-to-list 'write-file-functions 'delete-trailing-whitespace))

(add-hook 'prog-mode-hook #'atm/prog-mode-hook)
(add-hook 'html-mode-hook #'atm/prog-mode-hook)

(autoload 'enable-paredit-mode "paredit")

(add-hook 'lisp-mode-hook 'enable-paredit-mode)
(add-hook 'emacs-lisp-mode-hook 'enable-paredit-mode)
(add-hook 'scheme-mode-hook 'enable-paredit-mode)

(require 'semantic/symref/grep)

(add-to-list 'semantic-symref-filepattern-alist
             `(c++-ts-mode ,@(cdr (assoc 'c++-mode semantic-symref-filepattern-alist))))

(setq projectile-project-search-path
      '("~/personal"))

(setq-default treesit-font-lock-level 3)

(setq
 scroll-step 1
 scroll-conservatively 999)

(add-to-list 'load-path (concat user-emacs-directory "atm"))
(add-to-list 'load-path (concat user-emacs-directory "packages"))

(require 'keys)

;; (require 'doom-themes)
;; (load-theme 'doom-dracula t)

(put 'upcase-region 'disabled nil)
(put 'downcase-region 'disabled nil)

(require 'eset)

;; Packages
(require 'protobuf-mode)

(add-hook 'protobuf-mode-hook
    (lambda () (c-add-style "atm/style" '((c-basic-offset . 2)) t)))

;; (require 'kaolin-themes)
;; (load-theme 'kaolin-valley-dark t)

(require 'ef-themes)
;; (load-theme 'ef-melissa-light t)
(load-theme 'ef-spring t)

;; (load-theme 'batppuccin-latte t)
;; (load-theme 'modus-operandi t)

;; (require 'doric-themes)
;; (load-theme 'doric-marble t)
