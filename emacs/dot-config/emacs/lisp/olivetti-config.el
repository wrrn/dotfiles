;;; olivetti-config.el --- keep text at a fixed width -*- lexical-binding: t; -*-
;;; Commentary:
;; Olivetti widens the window margins so the text area stays at
;; `olivetti-body-width' columns however wide the window gets.
;;; Code:

(use-package centered-cursor-mode
  :ensure t)

(use-package olivetti
  :ensure t
  :custom
  (olivetti-body-width 100)
  :hook
  ((prog-mode text-mode ghostel-mode) . olivetti-mode))

(provide 'olivetti-config)
;;; olivetti-config.el ends here
