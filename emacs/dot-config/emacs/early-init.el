;; Start up into scratch  -*- lexical-binding: t; -*-

;; Elpaca manages packages; keep package.el from activating anything.
(setq package-enable-at-startup nil)

(setq inhibit-startup-screen t
      backup-inhibited t)

;; Disable bell ringing
(setq ring-bell-function 'ignore)

;; Display
(set-scroll-bar-mode nil)

;; Remove frame decorations
(setq default-frame-alist
      `((horizontal-scroll-bars . nil)
        (vertical-scroll-bars . nil)
        (menu-bar-lines . 0)
        (tool-bar-lines . 0) ;; <----- here
        ;; Work around a Neomacs layout bug where `internal-border-width' > 1
        ;; makes `is_rightmost' false, drawing a vertical border even with a
        ;; single window.
        (internal-border-width . ,(if (or (featurep 'neomacs)
                                          (fboundp 'neomacs-core-backend))
                                      0
                                    25))
        (height . 50)
        (width . 95)))

(if (eq system-type 'darwin)
    (add-to-list 'default-frame-alist '(undecorated-round . t))
  (add-to-list 'default-frame-alist '(undecorated . t)))

(setq frame-resize-pixelwise t)
