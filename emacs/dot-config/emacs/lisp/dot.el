;;; dot.el --- load all of my custom packages  -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:


(require 'elpaca-wrrn)
(require 'use-package)
;; The language configs' :init forms add to `treesit-language-source-alist'.
(require 'treesit)

(require 'env-config)
(require 'no-littering)
(require 'gcloud)
(require 'org-config)
(require 'lsp-config)
(require 'dap-config)
(require 'comments)
(require 'docker-config)
(require 'fish-config)
(require 'go-config)
(require 'json-config)
(require 'lua-config)
(require 'kdl-config)
(require 'nix-config)
(require 'python-config)
(require 'protobuf-config)
(require 'toml-config)
(require 'typescript)
(require 'yaml-config)
;; (require 'java-development)
;; (require 'scala-development)
(require 'olivetti-config)
(require 'markdown)
(require 'markdown-reader)
(require 'tramp-config)
(require 'term-config)
(require 'herdr-config)
(require 'gpt)
(require 'pi-config)
(require 'ux-config)
(require 'minibuffer-config)
(require 'meow-config)
(require 'ui-config)
(require 'vc-config)
(require 'code-nav)
(require '1password-config)
(require 'verb-config)
(require 'pr-review-config)
(use-package view
  :ensure nil
  :bind (:map view-mode-map
              ("C-j" . nil)))

(use-package editorconfig
  :ensure nil
  :config
  (editorconfig-mode))

(use-package web-mode
  :ensure t
  :init (progn
          (add-to-list 'auto-mode-alist '("\\.html\\'" . web-mode))
          (setq web-mode-engines-alist
                '(("go" . "\\.html\\'")))))

(use-package js2-mode
  :ensure t
  :mode "\\.js\\'"
  :config (add-hook 'js2-mode-hook (lambda()
                                     "Disable js2 toggle hide functions"
                                     (local-unset-key (kbd "C-c C-f"))
                                     (js2-minor-mode))))

(use-package scss-mode
  :ensure t
  :mode "\\.scss\\'"
  :init (setq scss-sass-command "sass --style=compressed"))

(use-package ediff
  :ensure nil
  :init (setq ediff-window-setup-function 'ediff-setup-windows-plain))

(use-package desktop
  :ensure nil
  :bind (:map wh-keymap
              ("d c" . desktop-clear)
              ("d s" . desktop-save)
              ("d r" . desktop-read)
              ("d d" . desktop-remove)))

(use-package wgrep
  :ensure t
  :init (require 'wgrep))

(use-package nginx-mode
  :ensure t
  :defer t)

(use-package rainbow-mode
  :ensure t
  :diminish rainbow-mode
  :hook ((web-mode . rainbow-mode)
         (scss-mode . rainbow-mode)))

;; jsonnet is a superset of json
(use-package jsonnet-mode
  :ensure t)

(use-package load-dir
  :ensure t)

(use-package ztree
  :ensure t)


(use-package rg
  :ensure t
  :init  (progn
           (setq-default rg-command-line-flags '("--sort path")))
  :bind (:map wh-keymap
              ;; Search
              ("s d" . rg-dwim)))

(use-package ace-window
  :ensure t
  :custom
  (aw-keys '(?a ?s ?d ?f ?g ?h ?j ?k ?l))
  (aw-scope 'frame)
  :bind (("C-x o" . ace-window)
         (:map wh-keymap
               ("w j" . ace-window))))

(use-package zoom-window
  :ensure t
  :bind (:map wh-keymap
              ("w z" . zoom-window-zoom)))

(use-package flyspell
  :ensure nil
  :bind (:map flyspell-mode-map
              ("C-." . nil)
              :map wh-keymap
              ("w c" . flyspell-auto-correct-word))
  :hook ((text-mode . flyspell-mode)
         (prog-mode . flyspell-prog-mode)))

(use-package yasnippet
  :ensure t
  :init
  (require 'yasnippet)
  (yas-global-mode 1)
  )


;; Ansi Color interpretation in the compilation buffer
(use-package ansi-color
  :ensure nil
  :init (progn
          (defun colorize-compilation-buffer ()
            (let ((inhibit-read-only t))
              (ansi-color-apply-on-region (point-min) (point-max))))
          (add-hook 'compilation-filter-hook 'colorize-compilation-buffer)))


(use-package beacon
  :ensure t
  :config (progn
            (require 'beacon)
            (beacon-mode +1)))

(use-package re-builder
  :ensure nil
  :custom
  (reb-re-syntax 'string))

(use-package compile
  :ensure nil
  :bind (:map wh-keymap
              ("c c" . compile)))

(use-package tab-bar
  :ensure nil
  :bind ("C-x t s" . tab-bar-select-tab-by-name))

(use-package rainbow-delimiters
  :ensure t
  :custom
  (rainbow-delimiters-mode t))

(use-package project
  :ensure nil
  :bind (:map wh-keymap
              ("p f" . project-find-file)))

(use-package smartparens
  :ensure t
  :config (smartparens-global-mode))

;; auto-format different source code files extremely intelligently
;; https://github.com/radian-software/apheleia
(use-package apheleia
  :ensure t
  :custom
  ;; The default, `cancel', refuses to format TRAMP buffers.  Run the
  ;; formatter on the remote host so it sees the remote project (e.g.
  ;; goimports and go.mod).  Formatting there is synchronous.
  (apheleia-remote-algorithm 'remote)
  :config
  (apheleia-global-mode +1))



(provide 'dot)
;; ;;; dot.el ends here
