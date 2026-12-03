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

;; Editing from shells on remote hosts.  Over ssh, EDITOR there is
;; emacs-remote-editor (fish package): it writes
;; ~/.local/state/emacs-edit/req-PID and waits.  tramp-rpc pushes the
;; host's inotify events to this Emacs, so watching that directory
;; delivers the request here, from any terminal on the host.  The file
;; opens over /rpc: in `with-editor-mode', and C-c C-c or C-c C-k
;; signals the script as with with-editor's sleeping editor.  With no
;; watch, the script gives up after two seconds and runs emacsclient -nw.
(defvar wrrn-remote-edit-hosts '("/rpc:lona:")
  "TRAMP prefixes whose edit requests this Emacs takes while connected.")

(defconst wrrn-remote-edit--dir "~/.local/state/emacs-edit/"
  "Request directory on each host; matches emacs-remote-editor.")

(defvar wrrn-remote-edit--watches (make-hash-table :test #'equal)
  "Host prefix -> `file-notify' descriptor, or time of a failed attempt.")

(defun wrrn-remote-edit--take (req)
  "Claim request file REQ and open the file it names.
REQ is a full TRAMP name like /rpc:host:.../req-PID.  Renaming it to
claimed-PID is the claim; the script deletes unclaimed requests after
two seconds, and only one of the two can succeed."
  (let ((name (file-name-nondirectory req)))
    (when (string-match "\\`req-\\([0-9]+\\)\\'" name)
      (let* ((pid (match-string 1 name))
             (dir (file-name-directory req))
             (claimed (concat dir "claimed-" pid)))
        (when (ignore-errors (rename-file req claimed) t)
          (pcase-let ((`(,arg0 ,arg1 ,cwd . ,_)
                       (with-temp-buffer
                         (insert-file-contents claimed)
                         (split-string (buffer-string) "\n"))))
            (delete-file claimed)
            (require 'with-editor)
            ;; with-editor's sleeping-editor code puts the remote prefix
            ;; of `default-directory' on the path, opens the file in
            ;; `with-editor-mode', and remembers PID to signal.
            (let ((default-directory dir))
              (with-editor-sleeping-editor-filter
               nil (format "WITH-EDITOR: %s OPEN %s\037%s\037 IN %s"
                           pid arg0 arg1 cwd)))))))))

(defun wrrn-remote-edit--claim-delay ()
  "Seconds this Emacs waits before claiming a request.
Several Emacs instances may watch the same host, and the first to
claim gets the file.  Waiting by rank sends it to the one in use: a
focused frame claims at once; with none focused (typing in another
terminal app), the Emacs running the default server claims; any other
instance claims only if neither of those did."
  (cond ((seq-some (lambda (frame) (eq (frame-focus-state frame) t))
                   (frame-list))
         0)
        ((and (bound-and-true-p server-process)
              (process-live-p server-process)
              (equal server-name "server"))
         0.25)
        (t 0.5)))

(defun wrrn-remote-edit--dispatch (req)
  "Claim REQ after this Emacs's claim delay, reporting errors."
  (let ((take (lambda ()
                (condition-case err
                    (wrrn-remote-edit--take req)
                  (error (message "remote edit: %s"
                                  (error-message-string err))))))
        (delay (wrrn-remote-edit--claim-delay)))
    (if (zerop delay)
        (funcall take)
      (run-with-timer delay nil take))))

(defun wrrn-remote-edit--event (event)
  "Claim the request a `file-notify' EVENT reports, if any."
  (pcase-let ((`(,_ ,action ,file . ,rest) event))
    (pcase action
      ('created (wrrn-remote-edit--dispatch file))
      ;; The script moves each request into place.
      ('renamed (wrrn-remote-edit--dispatch (car rest))))))

(defun wrrn-remote-edit--watch (host)
  "Watch HOST's request directory and take requests already there."
  (let ((dir (expand-file-name (concat host wrrn-remote-edit--dir))))
    (make-directory dir t)
    (puthash host
             (file-notify-add-watch dir '(change) #'wrrn-remote-edit--event)
             wrrn-remote-edit--watches)
    (dolist (req (directory-files dir t "\\`req-[0-9]+\\'"))
      (wrrn-remote-edit--dispatch req))))

(defun wrrn-remote-edit--refresh ()
  "Watch each host in `wrrn-remote-edit-hosts' that is connected.
Checks without connecting, so an unreachable host never blocks Emacs.
A watch ends with its connection; this starts a new one on reconnect.
After a failure, waits five minutes before trying that host again."
  (dolist (host wrrn-remote-edit-hosts)
    (let ((state (gethash host wrrn-remote-edit--watches)))
      (unless (or (and state (not (numberp state))
                       (ignore-errors (file-notify-valid-p state)))
                  (and (numberp state) (< (- (float-time) state) 300))
                  (not (ignore-errors (file-remote-p host nil t))))
        (condition-case err
            (wrrn-remote-edit--watch host)
          (error
           (puthash host (float-time) wrrn-remote-edit--watches)
           (message "remote edit: can't watch %s: %s"
                    host (error-message-string err))))))))

(run-with-timer 5 5 #'wrrn-remote-edit--refresh)

(provide 'tramp-config)
;;; tramp-config.el ends here
