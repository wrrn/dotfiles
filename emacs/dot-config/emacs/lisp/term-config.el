;; term-config.el --- Configure Terminal specific packages -*- lexical-binding: t; -*-

(use-package with-editor
  :ensure t
  :hook ((server-visit . with-editor-mode)
         (shell-mode . with-editor-export-editor)
         (eshell-mode . with-editor-export-editor)
         (term-exec . with-editor-export-editor))
  :config
  ;; Ensure with-editor-mode is enabled when editing git commit messages
  ;; and other editor-invoked files. C-c C-c will then save and exit.
  (add-hook 'with-editor-mode-hook
            (lambda ()
              (when (derived-mode-p 'text-mode)
                (message "Git/editor buffer opened. Use C-c C-c to finish, C-c C-k to cancel."))
              ;; Override markdown-mode's C-c C-c binding to work with with-editor
              (when (derived-mode-p 'markdown-mode)
                (local-set-key (kbd "C-c C-c") #'with-editor-finish)))))

;; Helper function for ghostel-pre-spawn-hook
;; Uses with-editor's internal setup to configure EDITOR in spawned shells.
;;
;; We call the internal `with-editor--setup' directly (rather than the public
;; `with-editor-export-editor') because ghostel has a unique advantage: its
;; `ghostel-pre-spawn' hook fires *before* the shell process starts.  That lets
;; us mutate `process-environment' up front and have the new EDITOR inherited
;; cleanly by the child shell at spawn time -- no need to inject the variable
;; into an already-running process the way `with-editor-export-editor' does.
(defun wrrn-ghostel--pixel-anchor-safe (fn &rest args)
  "Fall back to Ghostel's line anchor if Emacs pixel measurement fails.
`window-text-pixel-size' can transiently signal `args-out-of-range' when
Ghostel measures a window immediately after rewriting or evicting scrollback."
  (condition-case nil
      (apply fn args)
    (args-out-of-range nil)))

(defun wrrn-ghostel--drop-empty-default-remap ()
  "Remove ghostel's `default' face remap while `ghostel-default' is empty.
`ghostel-mode' remaps `default' to `ghostel-default' in every buffer.
With that remap, each redraw of the terminal's colored text conses
about 190 KB, so typing triggers a garbage collection about once a
second and Emacs stalls for 60-90 ms each time.  An empty face
changes nothing on screen, so the remap only costs."
  (when (seq-every-p (lambda (attr) (eq (cdr attr) 'unspecified))
                     (face-all-attributes 'ghostel-default (selected-frame)))
    (setq-local face-remapping-alist
                (delete '(default ghostel-default default)
                        face-remapping-alist))))

(defun ghostel-with-editor-setup ()
  "Set up EDITOR environment variable for ghostel terminal.
  Calls the internal with-editor setup function to configure
  emacsclient as the EDITOR for git commits and other editor-opening commands.

  `with-editor--setup' relies on the dynamic variable `with-editor--envvar'
  being bound to the name of the variable to export (normally done by the
  public `with-editor-export-editor').  Called directly it is nil, which makes
  with-editor export a garbage variable named "" instead of EDITOR.  Bind it
  explicitly here so the spawned shell gets a real EDITOR=emacsclient ..."
  (if (file-remote-p default-directory)
      ;; emacsclient on the remote host can't reach this Emacs, and
      ;; with-editor's sleeping editor needs a Lisp process filter,
      ;; which ghostel doesn't offer.  ghostel-editor (fish package)
      ;; asks over the terminal; see `wrrn-ghostel-with-editor'.
      (setenv "EDITOR" "ghostel-editor")
    (require 'with-editor)
    (let ((with-editor--envvar "EDITOR"))
      (with-editor--setup))))

(defun wrrn-ghostel-with-editor (pid arg0 arg1 dir)
  "Open a file for ghostel-editor running on a remote host.
ghostel-editor sends this through ghostel's OSC 52 eval sequence.  PID
is its process on the remote host, ARG0 and ARG1 its arguments (FILE,
or +LINE[:COL] and FILE), and DIR its working directory.  Hand the
request to with-editor's sleeping-editor code, which prefixes the
remote part of the terminal's `default-directory', opens the file in
`with-editor-mode', and signals PID when the edit ends."
  (require 'with-editor)
  (if (not (file-remote-p default-directory))
      ;; The remote shell's directory hasn't reached Emacs (no OSC 7),
      ;; so the file would open on this machine instead.
      (message "ghostel-editor: %s is local; can't tell which host %s is on"
               default-directory (if (string-empty-p arg1) arg0 arg1))
    (with-editor-sleeping-editor-filter
     nil (format "WITH-EDITOR: %s OPEN %s\037%s\037 IN %s" pid arg0 arg1 dir))))

(use-package ghostel
  :ensure t
  :custom
  (ghostel-kill-buffer-on-exit t)
  ;; Without this, self-insert keys in Emacs/copy mode exit read-only and
  ;; forward the key to the shell — so meow's j/k/h/l/n would drop us out
  ;; of Emacs mode and cycle shell history instead of navigating the buffer.
  (ghostel-readonly-fast-exit nil)
  ;; Output within this long of a keystroke counts as its echo and is
  ;; redrawn at once; later output waits for the batch redraw timer.
  ;; Echoes from remote hosts over Wi-Fi often take longer than the
  ;; default 0.05 s, which added 30-50 ms on top of the network delay.
  (ghostel-immediate-redraw-interval 0.3)
  :hook ((ghostel-pre-spawn . ghostel-with-editor-setup)
         (ghostel-mode . wrrn-ghostel--drop-empty-default-remap))
  :config
  ;; Returning nil makes `ghostel--anchor-window' use its line-based fallback.
  ;; This prevents transient pixel-layout errors from aborting terminal redraws.
  (advice-add 'ghostel--pixel-anchor :around
              #'wrrn-ghostel--pixel-anchor-safe)
  ;; ghostel only knows the shell for ssh, sshx, scp and docker.  Other
  ;; methods get TRAMP's connection-local `shell-file-name', /bin/sh, so
  ;; /rpc: terminals would skip rc files and shell integration.
  (with-eval-after-load 'ghostel-shell
    (add-to-list 'ghostel-tramp-shells '("rpc" login-shell)))
  ;; When ssh in a local ghostel reports a remote directory (OSC 7),
  ;; build an /rpc: path for it.  The host needs tramp-rpc-server; see
  ;; tramp-config.el.
  (setq ghostel-tramp-default-method "rpc")
  (add-to-list 'ghostel-eval-cmds
               '("wrrn-ghostel-with-editor" wrrn-ghostel-with-editor))
  :bind (("C-x p t" . ghostel-project)
         :map ghostel-semi-char-mode-map
         ("C-c r" . rename-buffer)
         :map wh-keymap
         ("t c" . ghostel)          ; create new terminal
         ("o t" . ghostel-other)      ; switch to or create terminal
         ("p t" . ghostel-project)))

;; Named terminals that outlive their buffers, Emacs restarts and SSH
;; drops.  zmx owns the sessions; Emacs only attaches.  zmx has to be on
;; PATH locally and on every remote host.  From an /rpc: directory the
;; session is created on that host, and the attach goes through
;; tramp-rpc (see tramp-config.el).
(use-package term-sessions
  :ensure (:host github :repo "ArthurHeymans/emacs-term-sessions")
  :init
  ;; Loading registers the term-session: link type and the Babel
  ;; advice for `:term-session' blocks, so load along with Org.
  (with-eval-after-load 'org
    (require 'term-sessions))
  :custom
  (term-sessions-preferred-frontend 'ghostel)
  :bind (:map wh-keymap
         ("t s" . term-sessions-open)   ; open or create a named session
         ("t n" . term-sessions-new)    ; new numbered session (term-1, ...)
         ("t l" . term-sessions-list)   ; list sessions, incl. open remotes
         ("t k" . term-sessions-kill))) ; end the session, not just the buffer

(defun eat--meow-emacs-mode ()
  (interactive)
  (progn
    (eat-emacs-mode)
    (meow-insert-exit)))

(use-package eat
  :ensure (:host codeberg
                 :repo "akib/emacs-eat"
                 :files ("*.el" ("term" "term/*.el") "*.texi"
                         "*.ti" ("terminfo/e" "terminfo/e/*")
                         ("terminfo/65" "terminfo/65/*")
                         ("integration" "integration/*")
                         (:exclude ".dir-locals.el" "*-tests.el")))
  :custom
  (eat-kill-buffer-on-exit t)
  :bind (
         :map eat-semi-char-mode-map
         ("i" . self-insert-command)
         ("C-j" . nil)
         ("<escape>" . eat--meow-emacs-mode)
         :map eat-mode-map
         ("C-c C-t" . eat-semi-char-mode)
         )
  )


(provide 'term-config)
