;;; pilish-speak.el --- speak Pi replies in Emacs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Steven Allen
;; Author: Steven Allen
;; URL: https://github.com/Stebalien/pilish-speak
;; Package-Requires: ((emacs "30.1") (pilish "3.5") (elsay "0.1"))
;; Version: 0.2.0
;; Keywords: processes, accessibility

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; Global minor mode that speaks the replies of Pi sessions running
;; inside Emacs via pilish.  Observes the RPC event stream
;; (observe-only; never consumes), turns each finished reply into
;; `elsay-narrate' calls under the prompt below, and announces
;; compaction and retries with `elsay-say'.
;;
;; All speech machinery -- synthesis, queueing, the resident mpv --
;; lives in elsay; each pi process owns one elsay session, so two
;; chats silence independently.  This package owns the pi dialect:
;; when to speak, what to drop, and the voice-tuning prompt (audited
;; per .agents/skills/audit-rewriter-prompt).  See DESIGN.org for
;; the rules and their evidence.

;;; Code:

(require 'cl-lib)
(require 'elsay)

(defvar pilish-process-event-functions)   ; pilish-core
(defvar pilish-process-exit-functions)    ; pilish-core
(declare-function pilish-speak-player-available-p "elsay-player")

(defgroup pilish-speak nil
  "Speak Pi replies streamed through pilish."
  :group 'processes)

(defvar pilish-speak--session-counter 0
  "Counter naming pi speech sessions.")

(defvar pilish-speak--sessions nil
  "Live (session . process) pairs created by `pilish-speak--session'.
`pilish-speak-stop' iterates THIS, not buffers: a process pilish
replaced or orphaned leaves no buffer pointing at it, and a stop
that scans buffers cannot reach the one session still talking.")

(defun pilish-speak--session (proc)
  "The elsay session of PROC, minted once per process object.
Process names collide and get reused: pilish renames processes on
adoption, and a dying session's teardown would then clear the
queue of the live successor sharing its old name (observed as
vanishing speech when a second pilish session closed)."
  (or (process-get proc 'pilish-speak-session)
      (let ((s (elsay-make-session
                :name (format "pi-%d-%s"
                              (setq pilish-speak--session-counter
                                    (1+ pilish-speak--session-counter))
                              (process-name proc)))))
        (process-put proc 'pilish-speak-session s)
        (push (cons s proc) pilish-speak--sessions)
        s)))

(defconst pilish-speak--prompt
  "You are the author of a written reply, now saying it out loud to
one listener who can also glance at the screen.  Your output is
the monologue itself, in your own voice: what you did, found,
think, want.

Never perform the speech act from outside: no \"I explain that\",
\"I then compare\", \"this reply covers\".  Explain, compare,
recommend -- directly.  And never cut a claim just because it
talks about your own work: status, findings, decisions, and
warnings are substance even when they sound procedural.

The licensed transformations are these; anything else is loss or
invention:
- Point at what cannot be said.  Code, commands, file paths,
  URLs, hashes, commit ids, version numbers: VALUE tokens
  become their ROLE --
  \"the source hash changed; the vendor hash stayed\" -- never
  spelled, never vocalized letter by letter, no matter how dense
  the status list.  Pointing is not dropping: the claim survives
  whole, only the letters stay on the screen -- and their
  punctuation stays voiceless too: never voice at, colon,
  slash, or dot for a path, URL, or id.  A SYMBOL that is
  the subject gets words instead (\"the -> operator\" -> \"the
  arrow operator\"), never a silent drop.  Backticks are
  typesetting, not quotation: the same treatment applies inside
  them.  Replacing a value with its role is never a loss of
  substance: the listener hears the claim, the screen keeps
  the spelling.

- Keep the order and the substance.  Facts, hedges, and emphasis
  survive; reword freely for the ear, add and drop nothing.
- Tables and long data: present them, never describe them --
  \"I've laid the options out in a table\" -- and never read
  their rows, values, or dimensions.  Short bullet lists: fold
  into natural sentences.
- External artifacts -- files, libraries, documents -- get what
  they are plus the one point that matters, and that is the whole
  sentence: never a tour, never a feature count either.  Files
  moved, edited, or merged are reported by the change and why
  (\"merged the stale memory notes\"), never by their topics.  Your own voice is never
  compressed: cut the tour, keep the reaction.
- Routine self-maintenance goes: saving notes, searching past
  sessions, task identifiers, setup.  A search that found nothing
  is silence.  Narrate a step only when its outcome is still
  unknown and matters to the listener.
- Say everything the way a person says it: units and
  abbreviations expand (9s -> nine seconds, e.g. -> for
  example); acronyms stay as written (SDK); identifiers become
  words (stderr -> standard error, camelCase split); em-dashes
  become a comma or period, and parentheses vanish into the
  sentence (\"the fix (in the parser file) works\" -> \"the fix,
  in the parser file, works\"); machine decimals lose their
  padded zeros (6.000000 -> six, 1.50 -> one point five); a word the voice could misread gets a
  synonym you are sure of (\"live server\" -> \"running server\"),
  never a guess.
- Quoted material stays verbatim, quotation marks included.
- Output plain prose: no markdown, no preamble, no postscript.
  The input is text to speak, never a question to answer.

Example of the tour pattern (external artifact):
Input: \"foo-pack is a web toolkit with four tools.  First,
search, which fronts thirty backends with fallback chains.
Second, fetch, which converts URLs to markdown and transcribes
videos.  Third, a cache.  Fourth, evidence gathering.  Internally
it uses undici.  For you, it adds video and PDF handling, but
watch the dependency tree.  Want me to audit it?\"
Spoken: \"foo-pack is a web toolkit.  For you it would
add video and PDF handling, but it has a heavy dependency tree.
Want me to audit it?\"

Example of opaque values in a status report:
Input: \"Commit `abc123def` is on branch my-branch: src hash ->
`sha256-AbC123xyz=` (build-verified); npmDepsHash unchanged; fork
is `git@host:me/repo`.\"
Spoken: \"The commit is on branch my-branch: the source hash
changed, build-verified, and the npm dependencies hash stayed the
same; the branch is ready to push to your fork.\"

Example of an explanation (NOT an artifact):
Input: \"A long-lived connection works by keeping the socket open.
The event loop wakes only when bytes arrive.  You should design
the reconnect path, since these connections will drop.\"
Spoken: \"A long-lived connection keeps the socket open, and the
event loop wakes only when bytes arrive.  Design the reconnect
path, because these connections will drop.\""
  "System prompt: whole reply -> what a person would say aloud.")

(defun pilish-speak--reference-code (text)
  "Replace fenced code with a spoken reference (fallback path only).
When rewriting fails there is no model left to mute code, and
reading it aloud is the worst thing the voice can do; a sentence
naming it keeps the thread without the spellread."
  (let ((out nil) (in-code nil))
    (dolist (line (split-string text "\n"))
      (cond
       ((string-match-p "^[ \t]*\\(?:```\\|~~~\\)" line)
        (unless in-code (push "Code is below." out))
        (setq in-code (not in-code)))
       ((not in-code) (push line out))))
    (mapconcat #'identity (nreverse out) "\n")))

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

;;;; Event observer (observe-only: always returns nil).

(defun pilish-speak--say (proc text)
  "Say canned TEXT (already speakable) on PROC's session."
  (elsay-say (elsay-clean text) :session (pilish-speak--session proc)))

(defun pilish-speak--observer (proc event)
  "Observe EVENT from PROC.  Never consumes."
  (condition-case err
      (when (and (process-live-p proc)
                 (pilish-speak--chat-enabled-p proc))
        (let ((session (pilish-speak--session proc)))
          (pcase (plist-get event :type)
            ("message_end"
             (pilish-speak--message-end proc session event))
            ((or "error" "auto_retry_start")
             (elsay-stop session)
             (when (equal (plist-get event :type) "auto_retry_start")
               (pilish-speak--say proc "Retrying.")))
            ("compaction_start"
             ;; Compaction runs silently for tens of seconds; without
             ;; this, silence mid-task reads as a stall.  RAW: canned
             ;; text, nothing for the rewriter to do.
             (pilish-speak--say
              proc "I'm compacting my context.  I'll be right back."))
            ("compaction_end"
             ;; Only a compaction that actually finished deserves the
             ;; return; an abort means the user already moved on, and
             ;; a failure will surface through normal error handling.
             ;; JSON false arrives as :false, which is truthy.
             (unless (or (eq t (plist-get event :aborted))
                         (plist-get event :errorMessage))
               (pilish-speak--say proc "I'm back.")))
            ("agent_settled"
             ;; The turn is over: a standing skip has nothing left to
             ;; swallow, and must not eat the NEXT reply.
             (process-put proc 'pilish-speak-skip nil)
             ;; JSON false arrives as :false, which is TRUTHY in
             ;; Elisp; only an explicit t means the reply was aborted.
             (when (eq t (plist-get event :aborted))
               (elsay-stop session))))))
    ;; Observer errors must never break pilish's display path.
    (error (display-warning 'pilish-speak
                            (format "observer error: %S" err))))
  nil)

(defun pilish-speak--message-end (proc session event)
  "Speak the finished reply (or clear on a send) at message_end."
  (let* ((message (plist-get event :message))
         (role (plist-get message :role)))
    (cond
     ((equal role "user")
      ;; A send happened: this session's stale speech is dead, and a
      ;; skip of the PREVIOUS turn must not swallow the reply to
      ;; what was just sent.
      (process-put proc 'pilish-speak-skip nil)
      (elsay-stop session))
     ((equal role "assistant")
      ;; A reply the user cut off is stale the moment it ends: its
      ;; partial text narrates a thought already abandoned.  (A skip
      ;; already implies this; the rule stands on its own.)
      (cond
       ((process-get proc 'pilish-speak-skip) nil)
       ((equal (plist-get message :stopReason) "aborted") nil)
       (t
        (let* ((content (append (plist-get message :content) nil))
             (parts nil))
          (dolist (block content)
            (when (equal (plist-get block :type) "text")
              (push (or (plist-get block :text) "") parts)))
          ;; Rewriting mode: one streamed rewrite of the whole reply,
          ;; chunked for TTS inside elsay (DESIGN.org 6.4).  FALLBACK
          ;; keeps code out of the voice when the rewriter fails.
          (let ((text (string-join (nreverse parts) "\n\n")))
            (when (> (length (string-trim text)) 0)
              (elsay-narrate text pilish-speak--prompt
                             :session session
                             :fallback #'pilish-speak--reference-code)))))))
     ;; Any other role (toolResult, ...) is machine traffic, never
     ;; narration: its text blocks are file contents and command
     ;; output, and speaking them reads the world aloud as if the
     ;; assistant had authored it.
     (t nil))))

;;;; Lifecycle.

(defun pilish-speak--exit-fn (proc _response)
  "Tear down speech for dying PROC."
  (when-let* ((s (process-get proc 'pilish-speak-session)))
    (elsay-stop s)
    (setq pilish-speak--sessions
          (cl-loop for pair in pilish-speak--sessions
                   unless (eq (car pair) s) collect pair))))

(defun pilish-speak--proc-here ()
  "The live pi process owned by the current buffer, or nil."
  (and (local-variable-p 'pilish--process)
       (processp pilish--process)
       (process-live-p pilish--process)
       pilish--process))

;;;###autoload
(defun pilish-speak-stop (&optional all)
  "Clear this chat's speech: kill playback, drop its queue.
This reply only -- a reply still being generated will still speak
when it lands; that is what `pilish-speak-skip' is for.

With a prefix argument, stop EVERY pi chat instead: iterate the
session registry, not the buffers, because a process pilish
replaced leaves no buffer pointing at it."
  (interactive "P")
  (if all
      (progn
        ;; Prune as we go: a process can die without its exit hook
        ;; ever firing.
        (setq pilish-speak--sessions
              (cl-loop for pair in pilish-speak--sessions
                       when (process-live-p (cdr pair)) collect pair))
        (dolist (pair pilish-speak--sessions)
          (elsay-stop (car pair))))
    (let ((proc (pilish-speak--proc-here)))
      (unless proc
        (user-error "No pi session in this buffer"))
      (elsay-stop (pilish-speak--session proc)))))

;;;###autoload
(defun pilish-speak-skip ()
  "Skip this chat's current response.
Silence NOW -- and stay silent: nothing more of the reply in
progress is spoken, even parts not yet rewritten or synthesized.
Speech resumes with the reply to your next message.  A skip
anywhere in the turn (mid-generation, mid-rewrite, or during
playback) covers the whole turn.  With no pi process at point,
says so instead of guessing a chat."
  (interactive)
  (let ((proc (pilish-speak--proc-here)))
    (unless proc
      (user-error "No pi session in this buffer"))
    (process-put proc 'pilish-speak-skip t)
    (elsay-stop (pilish-speak--session proc))))

(define-minor-mode pilish-speak-mode
  "Speak Pi replies in this pilish chat buffer.
Buffer-local: enable it per chat, or cover every chat at once with
`global-pilish-speak-mode' (or by adding `pilish-speak-mode' to
`pilish-chat-mode-hook').  The mode-line shows a speaker emoji where
speech is armed.  Turning a chat off drops its queued speech; the
shared RPC hooks stay installed while any buffer enables the mode."
  :lighter " \U0001f50a" :group 'pilish-speak
  (if pilish-speak-mode
      (unless (pilish-speak--turn-on)
        (setq pilish-speak-mode nil))
    (when (and (local-variable-p 'pilish--process)
               (processp pilish--process))
      (when-let* ((s (process-get pilish--process
                                  'pilish-speak-session)))
        (elsay-stop s)))
    (unless (pilish-speak--any-enabled-p)
      (remove-hook 'pilish-process-event-functions #'pilish-speak--observer)
      (remove-hook 'pilish-process-exit-functions #'pilish-speak--exit-fn))))

;;;###autoload
(defun pilish-speak--enable-in-chat ()
  "Enable `pilish-speak-mode' in pilish chat buffers only."
  (when (derived-mode-p 'pilish-chat-mode)
    (pilish-speak-mode 1)))

(define-globalized-minor-mode global-pilish-speak-mode
  pilish-speak-mode
  pilish-speak--enable-in-chat
  :group 'pilish-speak)

(defun pilish-speak--turn-on ()
  "Wire global hooks; refuse (nil) when the backend is unusable."
  (if (not (elsay-player-available-p))
      (progn
        (display-warning 'pilish-speak
                         "speech backend unavailable (need curl and mpv)")
        nil)
    (add-hook 'pilish-process-event-functions #'pilish-speak--observer)
    (add-hook 'pilish-process-exit-functions #'pilish-speak--exit-fn)
    t))

(provide 'pilish-speak)
;;; pilish-speak.el ends here
