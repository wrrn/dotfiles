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

;;; Minibuffer and echo area

;; Give the minibuffer window margins that put its text right under the
;; text area of the window being edited.  Prompts, vertico candidates
;; and messages then line up with the body text, and the right-aligned
;; info in `wrrn--update-echo-area' ends where the text ends.

(defun wrrn--minibuffer-margins ()
  "Columns (LEFT . RIGHT) that align the minibuffer with the editing window."
  (let* ((mini (minibuffer-window))
         (win  (if (window-minibuffer-p (selected-window))
                   (minibuffer-selected-window)
                 (selected-window))))
    (when (and (window-live-p win) (not (window-minibuffer-p win)))
      (let* ((body   (window-body-pixel-edges win))
             (edges  (window-pixel-edges mini))
             (fringe (window-fringes mini))
             (left   (+ (nth 0 edges) (nth 0 fringe)))
             (right  (- (nth 2 edges) (nth 1 fringe)))
             (cw     (frame-char-width)))
        (cons (max 0 (round (- (nth 0 body) left) cw))
              (max 0 (round (- right (nth 2 body)) cw)))))))

(defun wrrn--apply-minibuffer-margins (&rest _)
  "Line the minibuffer and echo area up with the editing window's text."
  (when-let* ((m (wrrn--minibuffer-margins)))
    ;; Margins are set per buffer too: the minibuffer window switches
    ;; between the minibuffer and echo-area buffers, and showing a
    ;; buffer in a window resets the window's margins to the buffer's.
    (dolist (buf (list (window-buffer (minibuffer-window))
                       (get-buffer " *Minibuf-0*")
                       (get-buffer " *Echo Area 0*")
                       (get-buffer " *Echo Area 1*")))
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (setq left-margin-width (car m)
                right-margin-width (cdr m)))))
    (set-window-margins (minibuffer-window) (car m) (cdr m))))

;; Global hook values run after the buffer-local ones olivetti uses, so
;; the editing window's margins are already updated when these run.
(add-hook 'window-configuration-change-hook #'wrrn--apply-minibuffer-margins 90)
(add-hook 'window-size-change-functions #'wrrn--apply-minibuffer-margins 90)
(add-hook 'window-selection-change-functions #'wrrn--apply-minibuffer-margins 90)
(add-hook 'minibuffer-setup-hook #'wrrn--apply-minibuffer-margins 90)
(add-hook 'window-setup-hook #'wrrn--apply-minibuffer-margins 90)

(provide 'olivetti-config)
;;; olivetti-config.el ends here
