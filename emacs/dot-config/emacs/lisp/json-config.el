;;; json-config.el --- configure json mode -*- lexical-binding: t; -*-

(use-package json-ts-mode
  :ensure nil
  :mode "\\.json\\'"
  :init
  (add-to-list 'treesit-language-source-alist '(json "https://github.com/tree-sitter/tree-sitter-json")))

(provide 'json-config)
