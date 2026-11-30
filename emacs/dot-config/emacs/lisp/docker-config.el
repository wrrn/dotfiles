;;; docker-config.el --- configure docker mode -*- lexical-binding: t; -*-

(use-package dockerfile-ts-mode
  :ensure nil
  :mode
  ("Dockerfile.*\\'" . dockerfile-ts-mode)
  ("\\.Dockerfile\\'" . dockerfile-ts-mode)
  :init
  (add-to-list 'treesit-language-source-alist '(dockerfile "https://github.com/camdencheek/tree-sitter-dockerfile")))

(provide 'docker-config)
