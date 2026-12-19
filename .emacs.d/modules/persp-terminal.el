;;; persp-terminal.el --- Resume daemon workspaces on terminal reconnect -*- lexical-binding: t; -*-

(require 'perspective)

(defvar my/persp-tty-owner nil "Primary terminal client, independent of GUI and extra clients.")
(defvar my/persp-tty-session nil "Most recent terminal workspace in this daemon.")
(defvar my/persp-tty-layouts (make-hash-table :test 'eq :weakness 'key))

(defun my/persp-tty-layout ()
  "Omit transient side panels when which-key is showing key hints."
  (let ((popup (get-buffer-window " *which-key*" (selected-frame))))
    (window-state-get
     (if (and popup (window-parameter popup 'window-side))
         (window-main-window)
       (frame-root-window)))))

(defun my/persp-tty-record ()
  "Remember the outgoing layout in a form portable across frames."
  (when (and (eq my/persp-tty-owner (selected-frame)) persp-mode
             (frame-parameter nil 'persp--curr))
    (puthash (persp-curr) (my/persp-tty-layout)
             my/persp-tty-layouts)))

(defun my/persp-tty-checkpoint (&optional frame)
  "Keep a recovery point even when a hangup bypasses frame deletion hooks."
  (when (and persp-mode (eq (or frame (selected-frame)) my/persp-tty-owner)
             (frame-live-p my/persp-tty-owner))
    (with-selected-frame my/persp-tty-owner
      (when (and (frame-parameter nil 'persp--curr)
                 (not (window-minibuffer-p (frame-selected-window))))
        (my/persp-tty-record)
        ;; Keep the live objects so adding a hidden buffer is captured too.
        (setq my/persp-tty-session
              (list (persp-curr) (persp-last) (perspectives-hash)))))))

(defun my/persp-tty-detach (original frame)
  "Keep live buffers when the primary terminal FRAME goes away."
  (if (not (eq frame my/persp-tty-owner))
      (funcall original frame)
    (unwind-protect
        (my/persp-tty-checkpoint frame)
      (setq my/persp-tty-owner nil))))

(defun my/persp-tty-restore (session)
  "Rebuild SESSION in the new frame, saving the active perspective for last."
  (pcase-let ((`(,active ,last ,table) session))
    (dolist (entry (append (delq active (hash-table-values table)) (list active)))
      (unless (persp-killed-p entry)
        (let ((name (persp-name entry))
              (live (seq-filter #'buffer-live-p (persp-buffers entry)))
              (state (gethash entry my/persp-tty-layouts)))
          (persp-switch name t)
          (when live
            (setf (persp-buffers (persp-curr)) live)
            (switch-to-buffer (car live) t))
          (when state
            (condition-case err
                (window-state-put state (frame-root-window) 'safe)
              (error (message "Layout for %s unavailable (%s)" name
                              (error-message-string err)))))
          (persp-save)
          (puthash (persp-curr) (my/persp-tty-layout)
                   my/persp-tty-layouts))))
    (set-frame-parameter nil 'persp--last
                         (and last (gethash (persp-name last) (perspectives-hash))))
    (persp-update-modestring)))

(defun my/persp-tty-attach ()
  "Resume on a plain emacsclient -t connection after server initialization."
  (let ((client (frame-parameter nil 'client)))
    (when (and (daemonp) persp-mode (not (display-graphic-p))
               (processp client) (not (process-get client 'buffers))
               (not (frame-live-p my/persp-tty-owner))
               (frame-parameter nil 'persp--curr))
      (when my/persp-tty-session
        (my/persp-tty-restore my/persp-tty-session)
        (setq my/persp-tty-session nil))
      (setq my/persp-tty-owner (selected-frame))
      (my/persp-tty-checkpoint))))

(when (daemonp)
  (advice-add 'persp-save :before #'my/persp-tty-record)
  (advice-add 'persp-delete-frame :around #'my/persp-tty-detach)
  (add-hook 'window-state-change-functions #'my/persp-tty-checkpoint)
  (add-hook 'persp-activated-hook #'my/persp-tty-checkpoint)
  (add-hook 'server-after-make-frame-hook #'my/persp-tty-attach 90))

(provide 'persp-terminal)
