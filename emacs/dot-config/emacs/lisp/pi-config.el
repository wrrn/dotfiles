;;; pi-config.el  --- configure pi-coding-agent  -*- lexical-binding: t; -*-
;; Configuration

(use-package pilish
  :ensure t
  :bind (("C-c p" . pilish)
         ("C-c P" . wrrn-pilish-jump))
  :config
  (add-hook 'pilish-activity-phase-functions #'wrrn-pilish--notify-done)
  (advice-add 'pilish--handle-extension-ui-request
              :before #'wrrn-pilish--notify-waiting)
  (advice-add 'pilish--list-project-files
              :around #'wrrn-pilish--remote-project-files))

;; Pilish's path and @file completions ask TRAMP for directory listings
;; and run git or find, and Emacs waits for each answer.  In remote
;; sessions, keep corfu from running them on every keystroke; TAB still
;; completes on demand.  Checked per command because pilish sets the
;; input buffer's `default-directory' after `pilish-input-mode' runs.
(defun wrrn-pilish--guard-auto-completion ()
  "Stop corfu auto completion when this pilish input buffer is remote."
  (if (file-remote-p default-directory)
      (setq-local corfu-auto-commands nil)
    (kill-local-variable 'corfu-auto-commands)))

(add-hook 'pilish-input-mode-hook
          (lambda ()
            (add-hook 'pre-command-hook
                      #'wrrn-pilish--guard-auto-completion nil t)))

;; Typing @ lists project files for completion.  Outside a git
;; repository pilish falls back to `find' over the whole tree; in ~ on
;; lona that is ~1M files and 90 MB, and Emacs waits for all of it.
(defun wrrn-pilish--remote-project-files (list-files)
  "Call LIST-FILES locally; in remote sessions, list git files only."
  (let ((default-directory (pilish--session-directory)))
    (if (file-remote-p default-directory)
        (split-string
         (shell-command-to-string
          "git ls-files --cached --others --exclude-standard 2>/dev/null")
         "\n" t)
      (funcall list-files))))

;;; Sessions

(defun wrrn-pilish--chat-buffers ()
  "Live pilish chat buffers, most recently used first."
  (seq-filter (lambda (buf)
                (eq (buffer-local-value 'major-mode buf) 'pilish-chat-mode))
              (buffer-list)))

(defun wrrn-pilish--where (buf)
  "\"@host\" when BUF's session runs over TRAMP, else \"local\"."
  (let ((host (file-remote-p (buffer-local-value 'default-directory buf) 'host)))
    (if host (concat "@" host) "local")))

;;; Switcher: an Agents group in `consult-buffer' (narrow with a)

(defun wrrn-pilish--annotate (name)
  "Show the phase and host of the chat buffer NAME."
  (when-let* ((buf (get-buffer name)))
    (format "  %-9s %s"
            (buffer-local-value 'pilish--activity-phase buf)
            (wrrn-pilish--where buf))))

(defvar pilish-input-window-display)
(declare-function pilish-split-input-window "pilish-ui")

(defun wrrn-pilish--leaf-windows (node)
  "Return all live leaf windows under window tree NODE."
  (if (window-live-p node)
      (list node)
    (let ((child (window-child node))
          (res nil))
      (while child
        (setq res (nconc res (wrrn-pilish--leaf-windows child)))
        (setq child (window-next-sibling child)))
      res)))

(defun wrrn-pilish--common-ancestor (windows)
  "Return the lowest window-tree ancestor containing all WINDOWS."
  (let ((ancestors
         (mapcar (lambda (w)
                   (let ((chain nil))
                     (while w
                       (push w chain)
                       (setq w (window-parent w)))
                     chain))
                 windows))
        (lca nil))
    (while (and (seq-every-p #'consp ancestors)
                (let ((head (caar ancestors)))
                  (seq-every-p (lambda (c) (eq (car c) head)) (cdr ancestors))))
      (setq lca (caar ancestors))
      (setq ancestors (mapcar #'cdr ancestors)))
    lca))

(defun wrrn-pilish--claim-column (win)
  "Expand WIN to fill the entire vertical column it sits in.
Replaces any other windows stacked above or below WIN in the same
column while leaving neighboring columns visible.  Return the
resulting live window."
  (let ((parent (window-parent win)))
    (cond
     ;; Column-first tree: WIN sits inside a vertical combination (e.g.
     ;; H(V(A, B), V(C, D)) or V(A, B)).  Delete sibling windows in that
     ;; column so WIN expands to its full height.
     ((and parent (window-combination-p parent))
      (dolist (w (wrrn-pilish--leaf-windows parent))
        (unless (eq w win)
          (when (window-live-p w)
            (delete-window w))))
      win)
     ;; Row-first grid (e.g. V(H(A, C), H(B, D))): WIN is in a horizontal
     ;; row inside an ancestor vertical combination.  When WIN belongs to
     ;; a full-height column on the left or right edge of that vertical
     ;; combination, delete the column windows and re-split that edge so
     ;; neighboring columns stay stacked beside it.
     ((let ((vparent parent))
        (while (and vparent (not (window-combination-p vparent)))
          (setq vparent (window-parent vparent)))
        (when vparent
          (pcase-let* ((`(,left ,_top ,right ,_bot) (window-pixel-edges win))
                       (`(,vleft ,vtop ,vright ,vbot) (window-pixel-edges vparent))
                       (side (cond ((= left vleft) 'left)
                                   ((= right vright) 'right)))
                       (leaves (wrrn-pilish--leaf-windows vparent))
                       (col-wins
                        (and side
                             (seq-filter
                              (lambda (w)
                                (pcase-let ((`(,wl ,_wt ,wr ,_wb) (window-pixel-edges w)))
                                  (and (= wl left) (= wr right))))
                              leaves)))
                       (col-height
                        (seq-reduce
                         (lambda (acc w)
                           (pcase-let ((`(,_l ,t1 ,_r ,b1) (window-pixel-edges w)))
                             (+ acc (- b1 t1))))
                         col-wins 0))
                       (other-wins (seq-difference leaves col-wins #'eq)))
            (when (and side
                       (> (length col-wins) 1)
                       other-wins
                       (= col-height (- vbot vtop)))
              (let ((col-width (- right left)))
                (dolist (w col-wins)
                  (when (window-live-p w)
                    (delete-window w)))
                (let ((remaining (wrrn-pilish--common-ancestor
                                  (seq-filter #'window-live-p other-wins))))
                  (split-window remaining (- col-width) side t))))))))
     ;; WIN already spans its entire vertical column.
     (t win))))

(defun wrrn-pilish--open-in-column (name)
  "Display pilish session NAME across the selected window's full vertical column."
  (let* ((chat-buf (get-buffer name))
         (input-buf (and (buffer-live-p chat-buf)
                         (buffer-local-value 'pilish--input-buffer chat-buf))))
    (if (not (and (buffer-live-p chat-buf) (buffer-live-p input-buf)))
        (progn
          (switch-to-buffer name)
          (pilish))
      (let ((target (wrrn-pilish--claim-column (selected-window))))
        (select-window target)
        (set-window-dedicated-p target nil)
        (switch-to-buffer chat-buf)
        (goto-char (point-max))
        (unless (eq (bound-and-true-p pilish-input-window-display) 'hidden)
          (when-let* ((input-win (pilish-split-input-window target input-buf)))
            (select-window input-win)))))))

(defvar wrrn-pilish-consult-source
  `(:name     "Agents"
              :narrow   ?a
              :category buffer
              :face     consult-buffer
              :history  buffer-name-history
              :items    ,(lambda () (mapcar #'buffer-name (wrrn-pilish--chat-buffers)))
              :annotate ,#'wrrn-pilish--annotate
              :action   ,#'wrrn-pilish--open-in-column)
  "Consult source listing pilish sessions.")

(with-eval-after-load 'consult
  (add-to-list 'consult-buffer-sources 'wrrn-pilish-consult-source 'append))

(defun wrrn-pilish-jump ()
  "Pick a pilish session and switch to it."
  (interactive)
  ;; `consult--multi' isn't autoloaded, and consult loads lazily.
  (require 'consult)
  (consult--multi '(wrrn-pilish-consult-source) :prompt "Agent: "))

;;; Desktop notifications

(defun wrrn-pilish--notify (title body)
  "Show a desktop notification with TITLE and BODY.
D-Bus on Linux, terminal-notifier on macOS."
  ;; Run notifiers on this machine even when the session is remote.
  (let ((default-directory temporary-file-directory))
    (cond ((featurep 'dbusbind)
           (require 'notifications)
           (notifications-notify :title title :body body))
          ((executable-find "terminal-notifier")
           (call-process "terminal-notifier" nil 0 nil
                         "-title" title "-message" body))
          (t (message "%s: %s" title body)))))

(defun wrrn-pilish--quiet-p (chat)
  "Non-nil when CHAT is on screen in the focused frame."
  (and (frame-focus-state)
       (get-buffer-window chat 'visible)))

(defun wrrn-pilish--notify-done (chat _input old new reason)
  "Notify when CHAT goes from busy to idle while it isn't on screen."
  (when (and (eq reason 'phase-change)
             (not (equal old "idle"))
             (equal new "idle")
             (buffer-live-p chat)
             (not (wrrn-pilish--quiet-p chat)))
    (wrrn-pilish--notify "Pi finished"
                         (format "%s %s" (buffer-name chat)
                                 (wrrn-pilish--where chat)))))

(defun wrrn-pilish--notify-waiting (event)
  "Notify when an extension prompt in EVENT needs an answer.
Runs before `pilish--handle-extension-ui-request', inside the chat buffer."
  (when (and (member (plist-get event :method)
                     '("confirm" "select" "input" "editor"))
             (not (wrrn-pilish--quiet-p (current-buffer))))
    (wrrn-pilish--notify "Pi needs you"
                         (string-join
                          (delq nil (list (buffer-name)
                                          (wrrn-pilish--where (current-buffer))
                                          (plist-get event :title)))
                          " "))))

(provide 'pi-config)
