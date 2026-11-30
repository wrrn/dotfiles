;; line-wrap.el --- Configure the line wrapping -*- lexical-binding: t; -*-

(use-package simple
  :ensure nil
  :diminish visual-line-mode
  ;; Nice Line Wrapping
  :init (setq visual-line-mode 80)
  :config (global-visual-line-mode))


(use-package adaptive-wrap
  ;; My fork, with the GNU ELPA mirror as the upstream remote.  Elpaca
  ;; adds the ~ to sourcehut repos itself.  :inherit nil drops the GNU
  ;; ELPA recipe, whose externals/adaptive-wrap branch the fork lacks.
  :ensure (:host sourcehut :protocol ssh :repo "warren/adaptive-wrap"
                 :type git :inherit nil
                 :remotes ("origin"
                           ("upstream" :host github :protocol https
                            :repo "emacs-straight/adaptive-wrap")))
  :hook
  (text-mode . adaptive-wrap-prefix-mode)
  (prog-mode . adaptive-wrap-prefix-mode)
  
  :custom
  (adaptive-wrap-extra-indent 2))

(provide 'line-wrap)
