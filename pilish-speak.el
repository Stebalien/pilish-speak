;;; pilish-speak.el --- speak Pi replies in Emacs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Steven Allen
;; Author: Steven Allen
;; URL: https://github.com/Stebalien/pilish-speak
;; Package-Requires: ((emacs "30.1") (pilish "3.5"))
;; Version: 0.1.0
;; Keywords: processes, accessibility

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; Global minor mode that speaks the replies of Pi sessions running inside
;; Emacs via pilish.  Oberves the RPC event stream (observe-only; never
;; consumes), routes markdown through `pilish-speak-router', and plays
;; sentences through `pilish-speak-player'.  See DESIGN.org for the rules
;; and their evidence.

;;; Code:

(require 'cl-lib)
(require 'pilish-speak-router)
(require 'pilish-speak-speak)
(require 'pilish-speak-player)

(declare-function pilish-speak-player-available-p "pilish-speak-player")
(declare-function pilish-speak-player-stop "pilish-speak-player")
(defvar pilish-process-event-functions)   ; pilish-core
(defvar pilish-process-exit-functions)    ; pilish-core
(defvar pilish-speak-player-start-function)
(defvar pilish-speak-player-stop-function)
(defvar pilish-speak-player-prepare-function)
(declare-function pilish-speak-player-start "pilish-speak-player")
(declare-function pilish-speak-player-discard "pilish-speak-player")
(declare-function pilish-speak-player-prepare "pilish-speak-player")

;; Wire the real backend by default: `pilish-speak-speak' keeps these
;; indirected for tests, but silence-by-default is a trap.  setq-default
;; so later user `setq' still wins.
(setq-default pilish-speak-player-start-function
              #'pilish-speak-player-start)
(setq-default pilish-speak-player-stop-function
              #'pilish-speak-player-stop)
(setq-default pilish-speak-player-prepare-function
              #'pilish-speak-player-prepare)
(defvar pilish-speak-mode)
(declare-function pilish-speak--pump "pilish-speak-speak")

(defgroup pilish-speak nil
  "Speak Pi replies streamed through pilish."
  :group 'processes)

(defcustom pilish-speak-flush-interval 0.05
  "Seconds between router flushes (parses happen here, not in the filter)."
  :type 'float :group 'pilish-speak)

(defcustom pilish-speak-barge-resume 3
  "Seconds of input idleness after which paused playback resumes."
  :type 'number :group 'pilish-speak)

(defvar pilish-speak--active-routers nil
  "All live routers; for teardown and flush scheduling.")

(defvar pilish-speak--dirty nil
  "Routers with new data since the last flush.")

(defvar pilish-speak--flush-timer nil)
(defvar pilish-speak--resume-timer nil)

(defun pilish-speak--session (proc)
  "Unique session identity for PROC, minted once per process object.
Process names collide and get reused: pilish renames processes on
adoption, and a dying session's teardown would then clear the queue
of the live successor sharing its old name (observed as vanishing
speech when a second pilish session closed)."
  (or (process-get proc 'pilish-speak-session)
      (let ((tag (format "pilish-speak-%d"
                         (setq pilish-speak--session-counter
                               (1+ pilish-speak--session-counter)))))
        (process-put proc 'pilish-speak-session tag)
        tag)))

(defvar pilish-speak--session-counter 0
  "Counter minting unique session tags.")

;;;; Router plumbing.

(defun pilish-speak--routers (proc)
  "Routers hash of PROC, created on demand."
  (or (process-get proc 'pilish-speak-routers)
      (let ((hash (make-hash-table)))
        (process-put proc 'pilish-speak-routers hash)
        hash)))

(defun pilish-speak--router (proc index create)
  "Router for PROC content block INDEX; CREATE is nil to just fetch."
  (let ((hash (pilish-speak--routers proc)))
    (if create
        (let ((session (pilish-speak--session proc)))
          (or (gethash index hash)
              (let ((r (pilish-speak-router-create
                        (lambda (s) (pilish-speak--enqueue-raw session s))
                        (lambda (_kind desc)
                          (pilish-speak--enqueue session desc)))))
                (puthash index r hash)
                (push r pilish-speak--active-routers)
                r)))
      (gethash index hash))))

(defun pilish-speak--kill-router (proc index)
  "Kill PROC's router for content block INDEX."
  (let ((hash (pilish-speak--routers proc)))
    (when-let* ((r (gethash index hash)))
      (remhash index hash)
      (setq pilish-speak--active-routers
            (delq r pilish-speak--active-routers)
            pilish-speak--dirty (delq r pilish-speak--dirty))
      (pilish-speak-router-kill r))))

(defun pilish-speak--feed (proc index delta)
  "Feed DELTA to PROC's block INDEX and schedule a flush."
  (when-let* ((r (pilish-speak--router proc index t)))
    (pilish-speak-router-feed r delta)
    (cl-pushnew r pilish-speak--dirty)
    (unless pilish-speak--flush-timer
      (setq pilish-speak--flush-timer
            (run-at-time pilish-speak-flush-interval nil
                         #'pilish-speak--flush-tick)))))

(defun pilish-speak--flush-tick ()
  "Flush everything dirty; parses run here, outside the process filter."
  (setq pilish-speak--flush-timer nil)
  (let ((dirty pilish-speak--dirty))
    (setq pilish-speak--dirty nil)
    (dolist (r dirty)
      (when (and (pilish-speak-router-buffer r)
                 (buffer-live-p (pilish-speak-router-buffer r)))
        (pilish-speak-router-flush r)))))

;;;; Per-chat enablement (pilish-speak-mode is buffer-local).

(defun pilish-speak--chat-buffer (proc)
  "Return the chat buffer owning PROC, or nil.  Cached on PROC.
Pilish keeps each session's process in buffer-local
`pilish--process'; the reverse lookup scans once and revalidates.
`local-variable-p' guards reads so an unloaded pilish (symbol with
no global binding) never errors."
  (let ((cached (process-get proc 'pilish-speak-chat)))
    (if (and (buffer-live-p cached)
             (local-variable-p 'pilish--process cached)
             (eq (buffer-local-value 'pilish--process cached) proc))
        cached
      (let ((found (cl-loop
                    for b in (buffer-list)
                    when (and (local-variable-p 'pilish--process b)
                              (eq (buffer-local-value 'pilish--process b)
                                  proc))
                    return b)))
        (process-put proc 'pilish-speak-chat found)
        found))))

(defun pilish-speak--chat-enabled-p (proc)
  "Whether PROC's owning chat buffer has `pilish-speak-mode' on.
Orphan processes follow the global default (what
`global-pilish-speak-mode' sets); a chat buffer's local value
overrides it."
  (let ((chat (pilish-speak--chat-buffer proc)))
    (if chat
        (buffer-local-value 'pilish-speak-mode chat)
      ;; No owning chat found: the master switches decide.
      (or (and (boundp 'global-pilish-speak-mode)
               global-pilish-speak-mode)
          (default-value 'pilish-speak-mode)))))

(defun pilish-speak--any-enabled-p ()
  "True when the mode is on anywhere (globally or in some buffer)."
  (or (and (boundp 'global-pilish-speak-mode) global-pilish-speak-mode)
      (default-value 'pilish-speak-mode)
      (cl-loop for b in (buffer-list)
               thereis (and (local-variable-p 'pilish-speak-mode b)
                            (buffer-local-value 'pilish-speak-mode b)))))

;;;###autoload
(defun pilish-speak-stop ()
  "Silence immediately: kill playback and drop every queued sentence."
  (interactive)
  (pilish-speak-clear))

;;;; Event observer (observe-only: always returns nil).

(defun pilish-speak--observer (proc event)
  "Observe EVENT from PROC.  Never consumes."
  (condition-case err
      (when (and (process-live-p proc)
                 (pilish-speak--chat-enabled-p proc))
        (pcase (plist-get event :type)
          ("message_update"
           (when-let* ((ame (plist-get event :assistantMessageEvent)))
             (let ((index (plist-get ame :contentIndex)))
               (pcase (plist-get ame :type)
                 ("text_start" (pilish-speak--router proc index t))
                 ("text_delta"
                  (pilish-speak--feed proc index (plist-get ame :delta)))
                 ("text_end"
                  (when-let* ((r (pilish-speak--router proc index nil)))
                    (pilish-speak-router-finalize r (plist-get ame :content))
                    (pilish-speak-router-flush r)))))))
          ("message_end"
           (pilish-speak--message-end proc event))
          ((or "error" "auto_retry_start")
           (pilish-speak-clear (pilish-speak--session proc))
           (when (equal (plist-get event :type) "auto_retry_start")
             (pilish-speak--enqueue (pilish-speak--session proc)
                                    "Retrying.")))
          ("agent_settled"
           ;; JSON false arrives as :false, which is TRUTHY in Elisp;
           ;; only an explicit t means the reply was aborted.
           (when (eq t (plist-get event :aborted))
             (pilish-speak-clear (pilish-speak--session proc))))))
    ;; Observer errors must never break pilish's display path.
    (error (display-warning 'pilish-speak
                            (format "observer error: %S" err))))
  nil)

(defun pilish-speak--message-end (proc event)
  "Reconcile/clear PROC routers at EVENT (message_end)."
  (let* ((message (plist-get event :message))
         (role (plist-get message :role))
         (session (pilish-speak--session proc)))
    (if (equal role "user")
        ;; A send happened: this session's stale speech is dead.
        (pilish-speak-clear session)
      (let* ((content (append (plist-get message :content) nil))
             (index 0))
        (dolist (block content)
          (when (equal (plist-get block :type) "text")
            (when-let* ((r (pilish-speak--router proc index nil)))
              (pilish-speak-router-finalize r (plist-get block :text))
              (pilish-speak-router-flush r)
              (pilish-speak--kill-router proc index)))
          (setq index (1+ index)))))))

;;;; Lifecycle.

(defun pilish-speak--exit-fn (proc _response)
  "Tear down state for dying PROC (pilish calls us with PROC RESPONSE)."
  (maphash (lambda (index _) (pilish-speak--kill-router proc index))
           (pilish-speak--routers proc))
  (pilish-speak-clear (pilish-speak--session proc)))

(defun pilish-speak--teardown-all ()
  "Kill every router and queue; stop playback."
  (dolist (r pilish-speak--active-routers)
    (pilish-speak-router-kill r))
  (setq pilish-speak--active-routers nil
        pilish-speak--dirty nil)
  (when pilish-speak--flush-timer
    (cancel-timer pilish-speak--flush-timer)
    (setq pilish-speak--flush-timer nil))
  (when pilish-speak--resume-timer
    (cancel-timer pilish-speak--resume-timer)
    (setq pilish-speak--resume-timer nil))
  (setq pilish-speak--paused nil)
  (pilish-speak-clear)
  (pilish-speak-player-stop)
  (pilish-speak-player-discard))

;;;###autoload
(define-minor-mode pilish-speak-mode
  "Speak Pi replies in this pilish chat buffer.
Buffer-local: enable it per chat, or cover every chat at once with
`global-pilish-speak-mode' (or by adding `pilish-speak-mode' to
`pilish-chat-mode-hook').  The mode-line shows 🔊 where speech is
armed.  Turning a chat off drops its queued speech; the shared RPC
hooks stay installed while any buffer enables the mode."
  :lighter " 🔊" :group 'pilish-speak
  (if pilish-speak-mode
      (unless (pilish-speak--turn-on)
        (setq pilish-speak-mode nil))
    (when (and (local-variable-p 'pilish--process)
               (processp pilish--process))
      (pilish-speak-clear (pilish-speak--session pilish--process)))
    (unless (pilish-speak--any-enabled-p)
      (remove-hook 'pilish-process-event-functions #'pilish-speak--observer)
      (remove-hook 'pilish-process-exit-functions #'pilish-speak--exit-fn)
      (remove-hook 'post-command-hook #'pilish-speak--barge)
      (pilish-speak--teardown-all))))

;;;###autoload
(define-globalized-minor-mode global-pilish-speak-mode
  pilish-speak-mode
  (lambda ()
    "Enable speech, but only in pilish chats (lighter stays clean)."
    (when (derived-mode-p 'pilish-chat-mode)
      (pilish-speak-mode 1)))
  :group 'pilish-speak)

(defun pilish-speak--turn-on ()
  "Wire global hooks; refuse (nil) when the backend is unusable."
  (if (not (pilish-speak-player-available-p))
      (progn
        (display-warning 'pilish-speak
                         (format "backend %S unavailable (need its binaries)"
                                 pilish-speak-backend))
        nil)
    (add-hook 'pilish-process-event-functions #'pilish-speak--observer)
    (add-hook 'pilish-process-exit-functions #'pilish-speak--exit-fn)
    (add-hook 'post-command-hook #'pilish-speak--barge)
    t))

;;;; Barge-in (DESIGN.org 7: pause on input, idle resume only).

(defun pilish-speak--barge ()
  "Pause playback when typing in a pilish input buffer."
  (when (and (pilish-speak--any-enabled-p)
             (derived-mode-p 'pilish-input-mode)
             (memq this-command
                   '(self-insert-command org-self-insert-command)))
    (setq pilish-speak--paused t)
    (when pilish-speak--resume-timer
      (cancel-timer pilish-speak--resume-timer))
    (setq pilish-speak--resume-timer
          (run-at-time pilish-speak-barge-resume nil
                       (lambda ()
                         (setq pilish-speak--resume-timer nil
                               pilish-speak--paused nil)
                         (pilish-speak--pump))))))

(provide 'pilish-speak)
;;; pilish-speak.el ends here
