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
  ((prog-mode text-mode ghostel-mode) . olivetti-mode)
  (olivetti-mode . wrrn-maybe-centered-cursor-mode))

(defun wrrn-maybe-centered-cursor-mode ()
  "Match `centered-cursor-mode' to `olivetti-mode'.
Skip `ghostel-mode' and `markdown-reader-mode'."
  (unless (derived-mode-p 'ghostel-mode 'markdown-reader-mode)
    (centered-cursor-mode (if olivetti-mode 1 -1))))

(provide 'olivetti-config)
;;; olivetti-config.el ends here
