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

(defvar pilish-speak-normalize--processes nil
  "Active rewrite requests: (PROC SESSION), pruned at exit.
`pilish-speak-normalize-reset' kills these and suppresses their
callbacks so cleared speech cannot resurface.")

;;;; Paragraph chunker for streamed prose.

(defun pilish-speak-chunker--sentence-cut (s limit)
  "Last sentence boundary at or before LIMIT in S, or 0 if none.
Falls back to a nearby blank so a cut never splits a word.  May
return 0 even when S is long: identifier-dense prose can go that
far without a sentence ending or a blank (real case: this very
function's caller met a 54-char fragment mid-paragraph and the
resulting signal killed the process filter, duplicating speech
from the sentinel's reprocessed buffer)."
  (let ((best 0)
        (pos 0)
        (cap (min limit (length s))))
    (while (let ((m (string-match "[.!?][\"')]*[ \t\n]" s pos)))
             (when (and m (<= (match-end 0) cap))
               (setq best (match-end 0))
               (setq pos (match-end 0))
               t)))
    (cond
     ((> best 0) best)
     ((>= (length s) limit)
      ;; Walk back from the cap for a blank.  A negative FROM is
      ;; NOT an option: string-search counts it from the string's
      ;; end and signals once the paragraph is shorter than the
      ;; offset.
      (let ((probe cap))
        (while (and (> probe 0) (not (eq ?\s (aref s (1- probe)))))
          (setq probe (1- probe)))
        (if (> probe 0) probe cap)))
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
  (let* ((state (cons nil ""))                ; saw-content . unconsumed tail
         (proc
          (make-process
           :name "pilish-speak-normalize"
           :noquery t
           :command
           (list "curl" "--silent" "--show-error" "--fail"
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
    ;; make-process has no :filter keyword (it signals
    ;; wrong-type-argument); the SSE filter attaches after creation.
    (set-process-filter
     proc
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
         (setcdr state tail))))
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
