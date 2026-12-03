;;; tramp-config.el --- TRAMP and tramp-rpc  -*- lexical-binding: t; -*-

;; In a TRAMP project, pilish runs pi on the remote host, and the agent's
;; commands inherit TRAMP's PATH.  Take that PATH from the remote login
;; shell: on NixOS hosts pi and the user's tools live in profile
;; directories TRAMP doesn't search by default.
(with-eval-after-load 'tramp-sh
  (add-to-list 'tramp-remote-path 'tramp-own-remote-path)
  ;; Keep the ssh master for 10 minutes after its last session closes,
  ;; so a TRAMP reconnect doesn't take the remote pi down with it.
  ;; TRAMP passes these on the command line, which overrides
  ;; ~/.ssh/config.  %% because TRAMP treats the string as a format.
  (setq tramp-ssh-controlmaster-options
        "-o ControlMaster=auto -o ControlPath=tramp.%%C -o ControlPersist=10m"))

;; /rpc:host: paths talk to a small server on the host instead of
;; driving a remote shell.  Processes start with no shell setup, and
;; fish as the login shell doesn't matter.  The server is built with Nix
;; on lona, from the same commit as this package (the protocol must
;; match exactly).  After bumping tramp-rpc, rebuild it there:
;;   nix build github:ArthurHeymans/emacs-tramp-rpc/COMMIT#tramp-rpc-server \
;;     -o ~/.local/state/tramp-rpc/server
;; The path is the same for every host, so other hosts need the server
;; at that path too.
(use-package tramp-rpc
  :ensure (:host github :repo "ArthurHeymans/emacs-tramp-rpc"
                 :files ("lisp/*.el"))
  :after tramp
  :custom
  (tramp-rpc-deploy-never-deploy nil)
  (tramp-rpc-deploy-remote-binary-path
   "/home/warren/.local/state/tramp-rpc/server/bin/tramp-rpc-server"))

;; When direct SSH PTYs are off, and always for sudo hops, a tramp-rpc
;; terminal's PTY lives in the remote server and Emacs holds only a
;; local `cat' relay.  tramp-rpc resizes it from vterm's and eat's
;; resize hooks, but ghostel calls `set-process-window-size' directly,
;; which does nothing on a pipe.  Send that call to the remote PTY.
;; This uses tramp-rpc internals, hence the `fboundp' guard.
(defun wrrn-ghostel-tramp-rpc-resize (orig proc height width)
  "Forward `set-process-window-size' on tramp-rpc RPC PTY relays.
Call ORIG with PROC, HEIGHT and WIDTH for every other process."
  (if (and (fboundp 'tramp-rpc--rpc-pty-process-p)
           (tramp-rpc--rpc-pty-process-p proc))
      (let ((remote (tramp-rpc--remote-process proc)))
        (ignore-errors
          (tramp-rpc--call-fast (tramp-rpc-remote-process-vec remote)
                                "process.resize_pty"
                                `((pid . ,(tramp-rpc-remote-process-pid remote))
                                  (cols . ,width)
                                  (rows . ,height))))
        t)
    (funcall orig proc height width)))

(with-eval-after-load 'tramp-rpc
  (advice-add 'set-process-window-size :around
              #'wrrn-ghostel-tramp-rpc-resize))

;; No `tramp-direct-async-process': it hands the remote login shell a
;; POSIX command line, which fish on lona rejects.  In TRAMP 2.8.2 it
;; also skips the ControlMaster options above (tramp.el still calls the
;; renamed `tramp-ssh-controlmaster-options').

(provide 'tramp-config)
;;; tramp-config.el ends here
