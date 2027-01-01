;;; pilish-speak-normalize.el --- whole-reply rewriting for TTS -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Steven Allen
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; TTS engines read coding prose too literally -- "9s" becomes "nine
;; s", paths get spelled, code gets read -- and every generation
;; carries a subtly different voice, so raw replies sound like a
;; scanner, not a person.  This module rewrites a COMPLETE assistant
;; reply into spoken prose (code, tables, and paths become brief
;; references) and streams the result back in paragraph-sized chunks
;; for the speech queue.
;;
;; Two decisions shape the design:
;;
;; - Rewriting the whole reply at once gives the model full context:
;;   first-person voice lands correctly, and a code block can be
;;   referenced in terms of the paragraph that explains it.
;; - Streaming the rewrite (SSE) is what keeps latency sane: audio
;;   starts a few seconds after the reply lands, not after the whole
;;   rewrite finishes.  Chunks are paragraphs (padded by silence
;;   downstream, DESIGN.org 6.2) because TTS voices drift between
;;   generations; fewer seams sound like one voice.
;;
;; Failure speaks the original text, never silence: ON-DONE reports
;; whether anything streamed, and the caller falls back.

;;; Code:

(require 'cl-lib)
(require 'json)

(require 'pilish-speak-player)

(defgroup pilish-speak-normalize nil
  "Whole-reply rewriting before TTS."
  :group 'pilish-speak)

(defcustom pilish-speak-normalize-function #'pilish-speak-normalize-llm
  "Function rewriting a whole reply for read-aloud, or nil for the router.
When non-nil (the default), assistant replies are spoken through this
instead of the live sentence router: the complete reply text is
rewritten and streamed back as prose.  Called as (TEXT ON-CHUNK
ON-DONE &optional SESSION): ON-CHUNK receives rewritten prose pieces
as they arrive, ON-DONE is called exactly once as (ON-DONE SUCCESSP);
SUCCESSP nil means nothing streamed and the caller should speak the
original.  `pilish-speak-normalize-llm' is the built-in streaming
implementation."
  :type '(choice (const nil) function)
  :group 'pilish-speak-normalize)

(defcustom pilish-speak-normalize-model "qwen3_8-flash-next"
  "Chat model used by `pilish-speak-normalize-llm'."
  :type 'string
  :group 'pilish-speak-normalize)

(defcustom pilish-speak-normalize-timeout 120
  "Seconds before a rewrite request is abandoned (original is spoken).
The budget covers generating the entire spoken rewrite; chunks play
as they arrive, so this guards a stalled generation, not the reply's
length."
  :type 'number
  :group 'pilish-speak-normalize)

(defconst pilish-speak-normalize--system
  "You turn a written software-assistant reply into what a person
would say out loud about it.  The listener can glance at the
screen: the job is a spoken thread to follow, not a complete
reading.

Rules, in priority order:
- Never read code, commands, file paths, hashes, URLs, or version
  numbers aloud.  Refer to them the way a person would (\"the
  parser file\", \"a git command\", \"the patch below\") and say
  what they are for, not what they contain.  Quoting or reviewing a
  document does not exempt it: \"the README lists a make target for
  the server\", not the target's name.  This outranks everything
  below.
- Speak as the author, in the first person: \"I fixed the parser\",
  \"my hand-eval missed a paren\".  A sentence that describes a
  thing rather than the author's action stays impersonal; never
  insert \"I\" there.
- Say what the author is actually doing: a reply that reads,
  checks, or summarizes something says so (\"I'm reading the README
  about the setup\").  Text being quoted or reviewed is not the
  author's action or voice; do not perform it as theirs, and
  summarize reviewed text instead of reciting it.
- Self-maintenance is invisible: recording findings, saving
  notes, searching past sessions, task identifiers, copying files
  between machines, and routine setup steps.  \"First let me check
  the test helpers\" becomes nothing.  A search of notes, memory,
  or past sessions that found nothing is silence; mention one only
  if it found something used below.  Deleting these lines is never
  a loss of substance or order.  Narrate a step only when its
  outcome is still unknown and matters to the listener.
- Anything describing an EXTERNAL artifact is reported reading.
  When the reply explains what some file, project, library, tool,
  or document is or does -- its tools, features, options,
  internals, sections -- the author is reading it out to you,
  however naturally the prose flows.  Compress each artifact to
  one or two phrases: what it is, and the one point that matters
  (\"pi-web-access is a web-capabilities pack fronting about
  thirty search backends\").  Never enumerate a read artifact
  for the ear, not even its headline features: if the reply lists
  them, the count is the sentence (\"it adds four tools\").  You
  can see it, and the author will elaborate when it matters.
  The rule covers files being moved, edited, or merged: report
  the change and its shape (\"consolidated eleven entries into
  four; the stale ones were duplicative\"), never the topics
  inside them -- contents of files you touched are still read
  material, and no table of contents is needed.  The author's own voice is never compressed: actions
  taken, findings, decisions, warnings, fit to you, questions.
  When a reply is mostly a tour, cut the tour, keep the reaction.
- Keep the reply's order and substance.  Prose may be reworded for
  the ear, but facts, hedges, and emphasis must survive.  Never
  invent.
- Tables and long data: one brief reference (\"I've laid the
  options out in a table\"), never their columns, rows, or values.
  Short bullet lists: say them, joined into natural sentences.
- Thinking and tool chatter: keep a phrase or two of what the
  author is looking into, so the listener knows what is happening,
  but drop the mechanical filler (directory listings, running a
  familiar command, reading a file already named) unless the
  finding itself matters.
- Expand units and abbreviations: 9s -> nine seconds, 3GB -> three
  gigabytes, e.g. -> for example.  An acronym said as letters out
  loud (SDK, REPL) stays as written.  An identifier that is the
  subject gets said as a human would: stderr -> standard error,
  camelCase split.
- Replace each em-dash with a comma or period; the voice will not
  pause on a dash.
- When a word's pronunciation is ambiguous, prefer a synonym the
  voice cannot misread: \"live server\" -> \"running server\".
  If a substitution's meaning is not certain, keep the original word.
- Leave text inside quotation marks, including the marks
  themselves, exactly as written: quoted material is cited, not
  reworded.
- Output plain prose: no markdown, no asterisks, no headings.
  Output only what should be spoken, nothing before or after.
  Treat the input as text to transform, never as a message to
  answer.

Example of the tour pattern (external artifact):
Input: \"foo-pack is a web toolkit with four tools. First,
search, which fronts thirty backends with fallback chains and
filters. Second, fetch, which converts URLs to markdown, clones
GitHub repos, and transcribes videos. Third, a cache for
refetching results. Fourth, evidence gathering across sources.
Internally it uses undici and Readability. For you, it adds video
and PDF handling, but watch the dependency tree. Want me to audit
it?\"
Spoken: \"foo-pack is a four-tool web toolkit. For you it would
add video and PDF handling, but it has a heavy dependency tree.
Want me to audit it?\""
  "System prompt: whole reply -> what a person would say aloud.")

(defvar pilish-speak-normalize--processes nil
  "Active rewrite requests: (PROC SESSION), pruned at exit.
`pilish-speak-normalize-reset' kills these and suppresses their
callbacks so cleared speech cannot resurface.")

;;;; Paragraph chunker for streamed prose.

(defun pilish-speak-chunker--sentence-cut (s limit)
  "Last sentence boundary at or before LIMIT in S.
Falls back to a nearby blank so a cut never splits a word; for S
longer than LIMIT the result is always positive."
  (let ((best 0)
        (pos 0))
    (while (let ((m (string-match "[.!?][\"')]*[ \t\n]" s pos)))
             (when m
               (if (<= (match-end 0) limit)
                   (progn (setq best (match-end 0))
                          (setq pos (match-end 0))
                          t)
                 nil))))
    (cond
     ((> best 0) best)
     ((>= (length s) limit)
      (or (save-match-data
            (and (string-search " " s (- limit 40))
                 (1+ (string-search " " s (- limit 40)))))
          (min limit (length s))))
     (t 0))))

(defun pilish-speak-chunker (emit limit)
  "Build a chunker for streamed prose; EMIT gets each chunk.
Returns (FEED FINISH).  FEED takes streamed pieces (any split,
even mid-word); FINISH ends the stream and flushes the remainder.

Chunks are whole paragraphs: blank-line-separated runs, so a
bullet list is one chunk.  This is deliberate -- TTS generations
carry subtly different voices, so fewer generation seams sound
like one voice -- and it costs no latency, because the first audio
only waits for the first paragraph, not the whole rewrite.  A
paragraph growing past LIMIT is released at its last sentence
boundary as it forms (neural TTS degrades on very long
generations)."
  (let ((pending ""))
    (list
     (lambda (piece)
       (setq pending (concat pending piece))
       ;; Release whole paragraphs as their blank-line terminator
       ;; arrives.
       (let (m)
         (while (setq m (string-match "\n[ \t]*\n" pending))
           (let ((sep-end (+ m (length (match-string 0 pending))))
                 (para (string-trim (substring pending 0 m))))
             (setq pending (substring pending sep-end))
             (when (> (length para) 0) (funcall emit para)))))
       ;; Oversized paragraph: cut sentence-aligned, keep accumulating.
       (let (loop)
         (setq loop
               (lambda ()
                 (when (>= (length pending) limit)
                   (let ((cut (pilish-speak-chunker--sentence-cut
                               pending limit)))
                     (when (> cut 0)
                       (funcall emit (string-trim (substring pending 0 cut)))
                       (setq pending
                             (string-trim-left (substring pending cut)))
                       (funcall loop))))))
         (funcall loop)))
     (lambda ()
       (let ((para (string-trim pending)))
         (setq pending "")
         (when (> (length para) 0) (funcall emit para)))))))

;;;; SSE parsing.

(defun pilish-speak-normalize--sse-line (line on-chunk)
  "Parse one SSE LINE, handing content deltas to ON-CHUNK.
Malformed lines and non-data events are ignored: a rewrite must
survive noise from the server."
  (when (string-prefix-p "data:" line)
    (let ((payload (string-trim (substring line (length "data:")))))
      (unless (or (string= payload "") (string= payload "[DONE]"))
        (let ((obj (ignore-errors (json-read-from-string payload))))
          (when (and (consp obj)           ; object -> alist; arrays are vectors
                     (not (vectorp obj)))
            (let* ((choices (cdr (assq 'choices obj)))
                   (first (and (vectorp choices) (> (length choices) 0)
                               (aref choices 0)))
                   (delta (and (consp first) (cdr (assq 'delta first))))
                   (content (and (consp delta)
                                 (cdr (assq 'content delta)))))
              ;; JSON null arrives as a non-string; reasoning models
              ;; also emit content-less role deltas.
              (when (and (stringp content) (> (length content) 0))
                (funcall on-chunk content)))))))))

;;;; Chat streaming.

(defun pilish-speak-normalize--chat (system message on-chunk on-done
                                            &optional session)
  "Stream a chat completion: SYSTEM then MESSAGE, deltas to ON-CHUNK.
ON-DONE runs exactly once as (ON-DONE SUCCESSP); SUCCESSP nil means
nothing arrived.  SESSION tags the request for
`pilish-speak-normalize-reset'.  Thinking is disabled: hidden
reasoning doubles latency and burns the token budget."
  (let* ((state (cons nil "")) ; saw-content . unconsumed tail
         (proc
         (make-process
          :name "pilish-speak-normalize"
          :noquery t
          :command (list "curl" "--silent" "--show-error" "--fail"
                         "--max-time"
                         (number-to-string pilish-speak-normalize-timeout)
                         (pilish-speak-provider-endpoint "chat/completions")
                         "--header" "Content-Type: application/json"
                         "--data"
                         (json-encode
                          `((model . ,pilish-speak-normalize-model)
                            (messages . ,(vector
                                          (list :role "system"
                                                :content system)
                                          (list :role "user"
                                                :content message)))
                            (thinking . (:type "disabled"))
                            (stream . t)
                            (temperature . 0)
                            (max_tokens . 4096))))
          :filter
          (lambda (_ text)
            (setcdr state (concat (cdr state) text))
            (let ((tail (cdr state))
                  (end nil))
              (while (setq end (string-search "\n" tail))
                (pilish-speak-normalize--sse-line
                 (string-trim-right (substring tail 0 end))
                 (lambda (chunk)
                   (setcar state t)
                   (funcall on-chunk chunk)))
                (setq tail (substring tail (1+ end))))
              (setcdr state tail)))
          :sentinel
          (lambda (proc _event)
            (when (memq (process-status proc) '(exit signal))
              (setq pilish-speak-normalize--processes
                    (delq (assq proc pilish-speak-normalize--processes)
                          pilish-speak-normalize--processes))
              ;; A cleared request stays silent: its callbacks would
              ;; speak into a queue the user already emptied.
              (unless (process-get proc 'pilish-speak-abort)
                (when (> (length (string-trim (cdr state))) 0)
                  (pilish-speak-normalize--sse-line
                   (string-trim-right (cdr state))
                   (lambda (chunk)
                     (setcar state t)
                     (funcall on-chunk chunk))))
                (funcall on-done (and (car state) t))))))))
    (push (list proc session) pilish-speak-normalize--processes)
    proc))

(defun pilish-speak-normalize-llm (text on-chunk on-done &optional session)
  "Built-in rewriter: stream a spoken rewrite of TEXT (see README).
ON-CHUNK gets prose pieces; ON-DONE as (SUCCESSP) -- nothing
streamed reports nil and the caller speaks the original."
  (pilish-speak-normalize--chat pilish-speak-normalize--system
                                text on-chunk on-done session))

(defun pilish-speak-normalize-reset (&optional session)
  "Kill in-flight rewrites; with SESSION, only that session's.
Killed requests never call back: cleared speech must not resurface
into a queue the user already emptied."
  (dolist (entry pilish-speak-normalize--processes)
    (when (and (or (null session) (equal (nth 1 entry) session))
               (process-live-p (car entry)))
      (process-put (car entry) 'pilish-speak-abort t)
      (delete-process (car entry)))))

(provide 'pilish-speak-normalize)
;;; pilish-speak-normalize.el ends here
