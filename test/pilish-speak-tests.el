;;; pilish-speak-tests.el --- batch ert tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Steven Allen
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run with:
;;   PILISH_SPEAK_TS_DIR=<dir with libtree-sitter-markdown.so> \
;;   emacs -Q --batch -L . -l test/pilish-speak-tests.el \
;;         -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'json)
(require 'pilish-speak)

(defconst pilish-speak-tests--root
  (locate-file "pilish-speak-router.el"
               load-path
               load-file-rep-suffixes)
  "Absolute path of pilish-speak-router.el, resolved at load time.")

(when-let* ((dir (getenv "PILISH_SPEAK_TS_DIR")))
  (add-to-list 'treesit-extra-load-path dir))

(when (< (length treesit-extra-load-path) 1)
  ;; Helpful defaults on this machine's Nix system.
  (dolist (dir '("/run/current-system/sw/lib" "~/.cache/emacs/tree-sitter"))
    (add-to-list 'treesit-extra-load-path dir)))

(defun pilish-speak-tests--grammar-p ()
  "Non-nil when the markdown grammar can be loaded here."
  (treesit-language-available-p 'markdown))

;;;; Harness.

(defvar pilish-speak-tests--stopped 0
  "Number of player-stop calls observed by tests.")

(defvar pilish-speak-tests--heard nil
  "Reversed utterances recorded by the fake player.")

(defun pilish-speak-tests--fake-player (text done)
  "Record TEXT; complete instantly.  Implements the player interface."
  (push text pilish-speak-tests--heard)
  (funcall done nil))

(defvar pilish--process) ;; pilish internal; declared, not required.

(defmacro pilish-speak-tests--with-pipeline (&rest body)
  "Run BODY with a hermetic speak pipeline (fake player, fresh state)."
  (declare (indent 0))
  `(let ((pilish-speak-mode t)
         (pilish-speak-player-start-function
          #'pilish-speak-tests--fake-player)
         (pilish-speak-player-stop-function #'ignore)
         (pilish-speak-player-prepare-function #'ignore)
         ;; Router path by default; rewriting tests shadow this.
         (pilish-speak-normalize-function nil)
         (pilish-speak--active-routers nil)
         (pilish-speak--dirty nil)
         (pilish-speak--flush-timer nil)
                  (pilish-speak--playing nil)
         (pilish-speak-queue nil)
         (pilish-speak--next-id 0)
         (pilish-speak-tests--heard nil))
     ,@body))

(defun pilish-speak-tests--proc (name)
  "A live dummy process named NAME (routers are process-keyed)."
  (start-process name nil "sleep" "300"))

(defun pilish-speak-tests--stream (proc text &optional chunks)
  "Send TEXT as one assistant message on PROC in CHUNKS deltas."
  (pilish-speak--observer
   proc (list :type "message_start"
              :message (list :role "assistant" :content [])))
  (let ((size (or chunks (max 1 (length text))))
        (pos 0))
    (while (< pos (length text))
      (let ((end (min (length text) (+ pos size))))
        (pilish-speak--observer
         proc
         (list :type "message_update"
               :assistantMessageEvent
               (list :type "text_delta" :contentIndex 0
                     :delta (substring text pos end))))
        (setq pos end))))
  ;; No text_end: exercise the guaranteed message_end boundary.
  (pilish-speak-tests--message-end proc text))

(defun pilish-speak-tests--message-end (proc text)
  "Close the assistant message on PROC whose single text block is TEXT."
  (pilish-speak--observer
   proc (list :type "message_end"
              :message (list :role "assistant"
                             :content (vector
                                       (list :type "text" :text text))))))

(defun pilish-speak-tests--partial (proc text)
  "Message-start plus one text_delta of TEXT on PROC; no boundary."
  (pilish-speak--observer
   proc (list :type "message_start"
              :message (list :role "assistant" :content [])))
  (pilish-speak--observer
   proc (list :type "message_update"
              :assistantMessageEvent
              (list :type "text_delta" :contentIndex 0 :delta text))))

(defun pilish-speak-tests--drain ()
  "Force pending flushes (batch has no timer dispatch)."
  (pilish-speak--flush-tick))

(defun pilish-speak-tests--heard ()
  "Reversed transcript list to string."
  (mapconcat #'identity (reverse pilish-speak-tests--heard) " "))

;;;; The original live fixture.

(ert-deftest pilish-speak-fixture-replay ()
  (skip-unless (pilish-speak-tests--grammar-p))
  (let* ((fixture (expand-file-name
                   "test/fixtures/probe-table-reply.jsonl"
                   (file-name-directory
                    (file-truename pilish-speak-tests--root))))
         (events (with-temp-buffer
                   (insert-file-contents fixture)
                   (mapcar (lambda (line) (json-parse-string line
                                                             :object-type 'plist))
                           (split-string (buffer-string) "\n" t))))
         (proc (pilish-speak-tests--proc "ps-fixture")))
    (unwind-protect
        (pilish-speak-tests--with-pipeline
          (dolist (event events)
            (pilish-speak--observer proc event)
            (pilish-speak-tests--drain))
          (let ((heard (pilish-speak-tests--heard)))
            (should (string-search "Here is the requested answer." heard))
            (should (string-search "That completes all four parts." heard))
            (should-not (string-search "Apple" heard))
            (should-not (string-search "Purple" heard))
            (should-not (string-search "println" heard))
            (should (string-search "A table: Fruit, Color, with 3 rows."
                                   heard))
            ;; Code blocks are silent: prose explains them.
            (should-not (string-search "code block" heard)))
          (should-not pilish-speak-queue))
      (delete-process proc))))

;;;; Wobble / hold-last-line cases (adversarial review #2, #3).

(ert-deftest pilish-speak-pipeless-table-never-spoken ()
  (skip-unless (pilish-speak-tests--grammar-p))
  (let ((proc (pilish-speak-tests--proc "ps-pipeless")))
    (unwind-protect
        (pilish-speak-tests--with-pipeline
          (pilish-speak-tests--stream
           proc "Fruit | Color\n--- | ---\nApple | Red\n")
          (let ((heard (pilish-speak-tests--heard)))
            ;; Body cells are never spoken; headers appear in the
            ;; structural announcement.
            (should-not (string-search "Apple" heard))
            (should-not (string-search "Red" heard))
            (should (string= heard
                             "A table: Fruit, Color, with 1 row."))))
      (delete-process proc))))

(ert-deftest pilish-speak-settled-prose-speaks-next-to-forming-table ()
  (skip-unless (pilish-speak-tests--grammar-p))
  ;; The paragraph is closed by the forming table row, so it settles
  ;; and speaks; the table's own bytes wait for message_end. (The
  ;; former hold-last-line rule guarded per-sentence streaming; a
  ;; settled block speaks whole.)
  (let ((proc (pilish-speak-tests--proc "ps-hold")))
    (unwind-protect
        (pilish-speak-tests--with-pipeline
          (pilish-speak-tests--partial
           proc "Hello there.\n\n| Fruit | Count |\n")
          (pilish-speak-tests--drain)
          (should (member "Hello there." (reverse pilish-speak-tests--heard)))
          (should-not (string-search "Fruit" (pilish-speak-tests--heard)))
          ;; The delimiter row turns the held line into a table.
          (pilish-speak-tests--message-end
           proc
           "Hello there.\n\n| Fruit | Count |\n| --- | --- |\n| kiwi | 3 |\n")
          (let ((heard (pilish-speak-tests--heard)))
            (should-not (string-search "kiwi" heard))
            (should (string-search "A table: Fruit, Count" heard))
            ;; not re-spoken
            (should (= 1 (seq-count (lambda (s)
                                      (string= s "Hello there."))
                                    pilish-speak-tests--heard)))))
      (delete-process proc))))

(ert-deftest pilish-speak-tilde-and-indented-code ()
  (skip-unless (pilish-speak-tests--grammar-p))
  (let* ((md "Lead prose.\n\n~~~rust\nfn sneaky() {}\n~~~\n\nMiddle prose.\n\n    at foo (bar.js:1).\n\nTail prose.\n")
         (proc (pilish-speak-tests--proc "ps-tilde")))
    (unwind-protect
        (pilish-speak-tests--with-pipeline
          (pilish-speak-tests--stream proc md 7)
          (let ((heard (pilish-speak-tests--heard)))
            (should-not (string-search "sneaky" heard))
            (should-not (string-search "bar.js" heard))
            (should (string-search "Lead prose." heard))
            (should (string-search "Middle prose." heard))
            (should (string-search "Tail prose." heard))
            ;; Both code forms are silent now.
            (should-not (string-search "code block" heard))))
      (delete-process proc))))

(ert-deftest pilish-speak-quoted-table ()
  (skip-unless (pilish-speak-tests--grammar-p))
  (let ((proc (pilish-speak-tests--proc "ps-quoted")))
    (unwind-protect
        (pilish-speak-tests--with-pipeline
          (pilish-speak-tests--stream
           proc "> | a | b |\n> | --- | --- |\n> | 1 | 2 |\n")
          (let ((heard (pilish-speak-tests--heard)))
            (should-not (string-search " a " heard))
            (should (string-search "table" heard))))
      (delete-process proc))))

;;;; Multiple text blocks, aborted messages (review #10, #1).

(ert-deftest pilish-speak-two-text-blocks ()
  (skip-unless (pilish-speak-tests--grammar-p))
  (let ((proc (pilish-speak-tests--proc "ps-twoblocks")))
    (unwind-protect
        (pilish-speak-tests--with-pipeline
          (pilish-speak--observer
           proc (list :type "message_start"
                      :message (list :role "assistant" :content [])))
          (dolist (pair '((0 . "First part one. ") (2 . "Second part two.")))
            (pilish-speak--observer
             proc
             (list :type "message_update"
                   :assistantMessageEvent
                   (list :type "text_start" :contentIndex (car pair))))
            (pilish-speak--observer
             proc
             (list :type "message_update"
                   :assistantMessageEvent
                   (list :type "text_delta" :contentIndex (car pair)
                         :delta (cdr pair)))))
          (pilish-speak--observer
           proc (list :type "message_end"
                      :message
                      (list :role "assistant"
                            :content
                            (vector
                             (list :type "text" :text "First part one. ")
                             (list :type "toolCall" :id "t" :name "bash"
                                   :arguments "{}")
                             (list :type "text" :text "Second part two.")))))
          (let ((heard (pilish-speak-tests--heard)))
            (should (string-search "First part one." heard))
            (should (string-search "Second part two." heard))))
      (delete-process proc))))

(ert-deftest pilish-speak-bullets-spoken ()
  "List items are prose, not structure: every bullet must be spoken.
Regression: the walk stopped at list_item (neither prose, mute, nor
container), so entire bullet lists went silent."
  (skip-unless (pilish-speak-tests--grammar-p))
  (let ((proc (pilish-speak-tests--proc "ps-bullets")))
    (unwind-protect
        (pilish-speak-tests--with-pipeline
          (pilish-speak-tests--stream
           proc
           "Intro line.\n\n- first bullet.\n- second bullet.\n\n1. ordered one.\n"
           4)
          (pilish-speak-tests--drain)
          (let ((heard (pilish-speak-tests--heard)))
            (should (string-search "Intro line." heard))
            (should (string-search "first bullet." heard))
            (should (string-search "second bullet." heard))
            (should (string-search "ordered one." heard))))
      (delete-process proc))))

(ert-deftest pilish-speak-abort-no-text-end ()
  (skip-unless (pilish-speak-tests--grammar-p))
  ;; Partial text, then a USER send: stale speech must die, nothing spoken
  ;; after the send.
  (let ((proc (pilish-speak-tests--proc "ps-abort")))
    (unwind-protect
        (pilish-speak-tests--with-pipeline
          (pilish-speak-tests--stream proc "Starts speaking. Then" 4)
          (pilish-speak-tests--drain)
          (should (string-search "Starts speaking."
                                 (pilish-speak-tests--heard)))
          (let ((before (length pilish-speak-tests--heard)))
            (pilish-speak--observer
             proc (list :type "message_end"
                        :message (list :role "assistant"
                                       :content (vector
                                                 (list :type "text"
                                                       :text
                                                       "Starts speaking. Then")))))
            ;; user sends next prompt: clears whatever queued
            (pilish-speak--observer
             proc (list :type "message_end"
                        :message (list :role "user"
                                       :content (vector
                                                 (list :type "text"
                                                       :text "stop")))))
            (should-not pilish-speak-queue)
            (should (= before (length pilish-speak-tests--heard))))
          (should-not pilish-speak-queue))
      (delete-process proc))))

;;;; Cleanup.

(ert-deftest pilish-speak-clean-cases ()
  (should (string= "see the docs" (pilish-speak-clean "see [the docs](http://x)")))
  (should (string= "bold and code" (pilish-speak-clean "**bold** and `code`")))
  (should (string-search "an image" (pilish-speak-clean "look ![alt](i.png)!")))
  ;; snake_case must survive emphasis stripping
  (should (string= "foo_bar_baz works"
                   (pilish-speak-clean "foo_bar_baz works")))
  (should (string= "a link is here" (pilish-speak-clean "https://x.y/z is here"))))

;;;; Queue / slots.

(ert-deftest pilish-speak-clear-is-session-tagged ()
  "Clearing one session spares another's speech; a playing entry is
freed without waiting on the player callback, which a killed process
may never deliver."
  (let ((pilish-speak-player-start-function #'ignore) ; never completes
        (pilish-speak-player-stop-function #'ignore)
        (pilish-speak-player-prepare-function #'ignore)
        (pilish-speak--active-routers nil)
        (pilish-speak--playing nil)
        (pilish-speak-queue nil)
        (pilish-speak--next-id 0))
    (pilish-speak--enqueue "A" "first")
    (pilish-speak--enqueue "B" "spared")
    (should (equal "first" (plist-get pilish-speak--playing :text)))
    ;; Clearing B drops only B's queued entry; A keeps playing.
    (pilish-speak-clear "B")
    (should-not pilish-speak-queue)
    (should (equal "first" (plist-get pilish-speak--playing :text)))
    ;; Clearing A forgets the playing entry at once and the pump lets
    ;; B's queued speech proceed.
    (pilish-speak--enqueue "B" "next")
    (pilish-speak-clear "A")
    (should (equal "next" (plist-get pilish-speak--playing :text)))
    (should-not pilish-speak-queue)
    (pilish-speak-clear "B")
    (should-not pilish-speak--playing)))

;;;; Fuzz invariant: content identical across delta splits; forbidden
;;;; substrings never spoken at ANY split (review #15).

(ert-deftest pilish-speak-split-invariance ()
  (skip-unless (pilish-speak-tests--grammar-p))
  (let ((md (concat "One sentence here. Two sentence here.\n\n"
                    "Fruit | Color\n--- | ---\nApple | Red\n\n"
                    "Trailing `code` prose ends.\n"))
        (transcripts nil))
    (dolist (size '(1 3 7 13 999))
      (let ((proc (pilish-speak-tests--proc (format "ps-fuzz%d" size))))
        (unwind-protect
            (pilish-speak-tests--with-pipeline
              (pilish-speak-tests--stream proc md size)
              (let ((heard (pilish-speak-tests--heard)))
                (push heard transcripts)
                (should-not (string-search "Apple" heard))
                (should-not (string-search "println" heard))))
          (delete-process proc))))
    ;; All final transcripts agree.
    (should (= 1 (length (delete-dups transcripts))))))

(ert-deftest pilish-speak-per-chat-mode ()
  "Buffer-local `pilish-speak-mode' gates its chat; turning it off
also drops that session's queued speech."
  (cl-letf (((symbol-function 'pilish-speak-player-available-p)
             (lambda () t)))
    (pilish-speak-tests--with-pipeline
      (let ((proc (pilish-speak-tests--proc "chatmute"))
            (chat (generate-new-buffer " *chatmute*")))
        (unwind-protect
            (progn
              (with-current-buffer chat
                (setq-local pilish--process proc)
                (pilish-speak-mode 0))
              (should-not (pilish-speak--chat-enabled-p proc))
              (pilish-speak-tests--stream proc "Silent words.")
              (should (string-empty-p (pilish-speak-tests--heard)))
              ;; Re-enable: cached chat lookup must see the flip.
              (with-current-buffer chat
                (pilish-speak-mode 1))
              (pilish-speak-tests--stream proc "Heard words.")
              (should (string-search "Heard words."
                                     (pilish-speak-tests--heard)))
              ;; Muting mid-flight drops the session's queue.
              (setq pilish-speak-player-start-function
                    (lambda (_ done) nil))
              (pilish-speak--enqueue (pilish-speak--session proc)
                                     "First.")
              (pilish-speak--enqueue (pilish-speak--session proc)
                                     "Dropped.")
              (with-current-buffer chat
                (pilish-speak-mode 0))
              (should-not (cl-loop
                           for e in pilish-speak-queue
                           thereis (string= "Dropped."
                                            (plist-get e :text)))))
              ;; Mode off everywhere must be required before the last
              ;; chat uninstalls shared hooks: global default still on
              ;; here, so events keep flowing for other buffers.
              (should pilish-process-event-functions))
          (kill-buffer chat)
          (delete-process proc)))))

(ert-deftest pilish-speak-pump-recovers-from-backend-error ()
  "A backend signalling synchronously must free the slot at once;
one bad entry must not silence the queue behind it."
  (let ((pilish-speak-player-start-function #'ignore)
        (pilish-speak-player-stop-function #'ignore)
        (pilish-speak-player-prepare-function #'ignore)
        (pilish-speak--playing nil)
        (pilish-speak-queue nil)
        (pilish-speak--next-id 0)
        (started nil))
    (cl-letf (((symbol-function 'lwarn) #'ignore))
      (setq pilish-speak-player-start-function
            (lambda (text done)
              (push text started)
              (if (string= text "bad")
                  (error "backend exploded")
                (funcall done nil))))
      (pilish-speak--enqueue nil "bad")
      (pilish-speak--enqueue nil "good")
      ;; bad's error frees its slot; good starts and completes.
      (should (equal '("good" "bad") started))
      (should-not pilish-speak--playing)
      (should-not pilish-speak-queue))))

(ert-deftest pilish-speak-sentence-cut-survives-unbreakable-prose ()
  "Regression: identifier-dense prose has no sentence boundary or
blank within the limit, and the fallback ran string-search with a
negative FROM -- which counts from the string's end and signaled
once the paragraph was shorter, killing the process filter and
duplicating speech from the sentinel's reprocessed buffer."
  ;; Shorter than the limit, no blanks, no sentence endings.
  (should (zerop (pilish-speak-chunker--sentence-cut
                  "pilish-speak-player--startup-lag-ms" 700)))
  ;; At least limit long, no blank anywhere: hard cut at the limit.
  (let ((s (make-string 800 ?x)))
    (should (= (pilish-speak-chunker--sentence-cut s 700) 700)))
  ;; Long, blank well before the limit: cut there, never 0.
  (let* ((tail (make-string 750 ?x))
         (s (concat "word " tail)))
    (should (= (pilish-speak-chunker--sentence-cut s 700) 5))))

(ert-deftest pilish-speak-settled-not-aborted-keeps-queue ()
  "agent_settled with JSON false must not clear the queue.
json-parse-string decodes false as the keyword :false, truthy in
Elisp; the observer once muted every reply tail this way."
  (pilish-speak-tests--with-pipeline
    (let ((proc (pilish-speak-tests--proc "ps-settled")))
      (unwind-protect
          (progn
            ;; Blocking player: queued entries stay in the queue.
            (setq pilish-speak-player-start-function (lambda (_ done) nil))
            (let ((session (pilish-speak--session proc)))
              (pilish-speak--enqueue session "First.")
              (pilish-speak--enqueue session "Tail sentence.")
              (let ((texts (lambda ()
                             (mapcar (lambda (e) (plist-get e :text))
                                     pilish-speak-queue))))
                (pilish-speak--observer
                 proc (list :type "agent_settled" :aborted :false))
                (should (member "Tail sentence." (funcall texts)))
                ;; A real abort (JSON true) must still clear.
                (pilish-speak--observer
                 proc (list :type "agent_settled" :aborted t))
                (should-not (member "Tail sentence." (funcall texts))))))
        (delete-process proc)))))

(ert-deftest pilish-speak-provider-endpoint-derivation ()
  "Endpoints are the provider URL plus one path, single-slashed."
  (let ((pilish-speak-provider-url "http://host:1/v1"))
    (should (equal (pilish-speak-provider-endpoint "audio/speech")
                   "http://host:1/v1/audio/speech")))
  (let ((pilish-speak-provider-url "http://host:1/v1/"))
    (should (equal (pilish-speak-provider-endpoint "chat/completions")
                   "http://host:1/v1/chat/completions"))))

(ert-deftest pilish-speak-curl-command-seed-param ()
  "Seed rides only when configured."
  (let ((pilish-speak-tts-seed 42))
    (let ((body (car (last (pilish-speak-player--curl-command "Hi.")))))
      (should (string-search "\"seed\":42" body))))
  (let ((pilish-speak-tts-seed nil))
    (let ((body (car (last (pilish-speak-player--curl-command "Hi.")))))
      (should-not (string-search "seed" body)))))

(ert-deftest pilish-speak-curl-command-streaming ()
  "Requests PCM, the endpoint's only truly streaming format.
WAV responses are generated-then-sent (TTFB ~9.5s measured); raw PCM
is wrapped in a self-written WAV header before mpv (0.40+ dropped
rawaudio demuxer options)."
  (let ((body (car (last (pilish-speak-player--curl-command "Hi.")))))
    (should (string-search "\"response_format\":\"pcm\"" body))
    (should (string-search "\"stream_format\":\"audio\"" body))))

(ert-deftest pilish-speak-session-tag-survives-name-reuse ()
  "A process reusing a dead session's name must not inherit its queue.
Session identity is per process object; deriving it from the process
name let a dying session's teardown clear the successor's speech."
  (let* ((p1 (pilish-speak-tests--proc "tagreuse"))
         (tag1 (pilish-speak--session p1)))
    (delete-process p1)
    (let* ((p2 (pilish-speak-tests--proc "tagreuse")) ; same name now free
            (tag2 (pilish-speak--session p2)))
      (unwind-protect
          (progn
            (should tag1)
            (should tag2)
            (should-not (equal tag1 tag2)))
        (delete-process p2)))))

(ert-deftest pilish-speak-prefetch-follows-queue ()
  "Speech queued behind a playing entry is prefetched immediately."
  (pilish-speak-tests--with-pipeline
    (let ((prepared nil) (deferred nil))
      (setq pilish-speak-player-start-function
            (lambda (text done)
              (push text pilish-speak-tests--heard)
              (or deferred (setq deferred done))))
      (setq pilish-speak-player-prepare-function
            (lambda (text) (push text prepared)))
      (pilish-speak--enqueue "s1" "One.")
      (should (null prepared))   ; nothing queued behind: no prefetch
      (pilish-speak--enqueue "s1" "Two.")
      (should (equal '("Two.") prepared))
      ;; When One finishes, Two plays without a fresh fetch request:
      ;; the pump's own prefetch saw the same prepared text.
      (funcall deferred nil)
      (should (equal "Two." (plist-get pilish-speak--playing :text)))
      (should (equal '("One." "Two.")
                     (reverse pilish-speak-tests--heard))))))

(ert-deftest pilish-speak-prepare-replaces-stale-inflight ()
  "Prefetching the sentence that plays NEXT must replace a stale
in-flight prefetch of other text (regression: the no-op guard left
the queue head unfetched while an irrelevant fetch held the slot)."
  (let ((sleep-proc (make-process :name "pilish-speak-test-fake-fetch"
                                  :noquery t
                                  :command (list "sleep" "30")))
        (pilish-speak-player--prepared nil)
        (pilish-speak-player--prepare-fetch nil))
    (unwind-protect
        (progn
          (process-put sleep-proc 'pilish-speak-text "unrelated later text")
          (setq pilish-speak-player--prepare-fetch sleep-proc)
          (pilish-speak-player-prepare "needed next")
          (should (not (eq sleep-proc
                           pilish-speak-player--prepare-fetch)))
          (should-not (process-live-p sleep-proc))
          (should (string= "needed next"
                      (process-get pilish-speak-player--prepare-fetch
                                   'pilish-speak-text))))
      (when (and pilish-speak-player--prepare-fetch
                 (process-live-p pilish-speak-player--prepare-fetch))
        (delete-process pilish-speak-player--prepare-fetch))
      (setq pilish-speak-player--prepare-fetch nil)
      (pilish-speak-player-discard))))

(ert-deftest pilish-speak-clear-unwedges-pump ()
  "Clearing playback drops the slot even if the player never calls done.
A killed process may die without a done callback; the pump must not
wait for one (regression: wedged slot silenced all later speech)."
  (skip-unless (pilish-speak-tests--grammar-p))
  (let ((lost-done nil))
    (pilish-speak-tests--with-pipeline
      ;; Player that records but never completes: simulates a lost callback.
      (setq pilish-speak-player-start-function
            (lambda (text done)
              (push text pilish-speak-tests--heard)
              (or lost-done (setq lost-done done))))
      (pilish-speak--enqueue "s1" "First.")
      (should (equal (list "First.") (reverse pilish-speak-tests--heard)))
      (should pilish-speak--playing)
      ;; A send arrives: clear must free the slot without waiting on the
      ;; (now lost) done callback of the killed entry.
      (pilish-speak-clear "s1")
      (should-not pilish-speak--playing)
      ;; New speech from the fresh reply must reach the player.
      (pilish-speak--enqueue "s1" "Second.")
      (should (equal '("First." "Second.")
                     (reverse pilish-speak-tests--heard)))
      ;; The late callback for the dead entry must not clobber entry two.
      (when lost-done (funcall lost-done nil))
      (should (equal "Second." (plist-get pilish-speak--playing :text))))))


(ert-deftest pilish-speak-write-entry-dead-fetch-gets-done ()
  "Adoption race: a FETCH that exited before its sentinel attached
must still complete DONE (inline status check); without it the entry
would hang the pump.  BUF is released, never orphaned."
  (let ((sink (start-process "t-sink" nil "sleep" "30"))
        (done-val 'unset)
        (pilish-speak-player--burst nil)
        (pilish-speak-player--fifo nil)
        (pilish-speak-player--fetch nil)
        (pilish-speak-player--close-timer nil)
        (pilish-speak-player--load-timer nil)
        (buf (generate-new-buffer " *t-dead-fetch*")))
    (cl-letf (((symbol-function 'pilish-speak-player--ensure-burst)
               (lambda ()
                 (setq pilish-speak-player--burst sink)
                 sink)))
      (unwind-protect
          (progn
            (with-current-buffer buf (insert "RIFF\0\0\0\0WAVEfmt "))
            (let ((fetch (make-process :name "dead-fetch" :noquery t
                                       :command (list (executable-find "true")))))
              (while (process-live-p fetch) (accept-process-output nil 0.05))
              (pilish-speak-player--write-entry
               buf fetch
               (lambda (&optional e) (setq done-val e)))
              (let ((deadline (+ (float-time) 5)))
                (while (and (eq done-val 'unset) (< (float-time) deadline))
                  (accept-process-output nil 0.05))
                (should (eq done-val nil))
                (should-not (buffer-live-p buf)))))
        (pilish-speak-player-stop)
        (when pilish-speak-player--close-timer
          (cancel-timer pilish-speak-player--close-timer)
          (setq pilish-speak-player--close-timer nil))
        (when (buffer-live-p buf) (kill-buffer buf))
        (when (process-live-p sink) (delete-process sink))))))

(ert-deftest pilish-speak-mpv-args-resident-idle ()
  "The resident player launches idle, seekable, and IPC-addressable;
the old --start launch seek is gone (the seek is issued over IPC
once the burst file is loaded)."
  (let ((argv (pilish-speak-player--mpv-command)))
    (should (member "--idle=yes" argv))
    (should (member "--force-seekable=yes" argv))
    (should (cl-loop for a in argv
                     thereis (string-prefix-p "--input-ipc-server=" a)))
    (should-not (cl-loop for a in argv
                         thereis (string-prefix-p "--start=" a)))))

(ert-deftest pilish-speak-player-blocks-dbus ()
  "The player process must never reach the session bus: an injected
MPRIS module that --no-config cannot veto would otherwise register
the TTS stream as a media source."
  (skip-unless (executable-find "sh"))
  (let ((envfile (make-temp-file "ps-dbus"))
        (pilish-speak-player--mpv nil)
        (pilish-speak-player--mpv-stderr nil)
        (pilish-speak-player--mpv-quit-timer nil))
    (cl-letf (((symbol-function 'pilish-speak-player--mpv-command)
               (lambda ()
                 (list (executable-find "sh") "-c"
                       (format "printf %%s \"$DBUS_SESSION_BUS_ADDRESS\" > %s & sleep 2"
                               (shell-quote-argument envfile))))))
      (unwind-protect
          (progn
            (should (pilish-speak-player--ensure-mpv))
            (let ((deadline (+ (float-time) 5))
                  (seen nil))
              (while (and (not seen) (< (float-time) deadline))
                ;; make-temp-file pre-creates the file; only nonempty
                ;; content means printf has run.
                (when (file-exists-p envfile)
                  (with-temp-buffer
                    (insert-file-contents envfile)
                    (when (> (buffer-size) 0)
                      (setq seen (buffer-string)))))
                (unless seen (accept-process-output nil 0.02)))
              (should (equal "/dev/null" seen))))
        (when (and pilish-speak-player--mpv
                   (process-live-p pilish-speak-player--mpv))
          (delete-process pilish-speak-player--mpv))
        (setq pilish-speak-player--mpv nil)
        (when (and pilish-speak-player--mpv-stderr
                   (buffer-live-p pilish-speak-player--mpv-stderr))
          (kill-buffer pilish-speak-player--mpv-stderr))
        (delete-file envfile)))))

(ert-deftest pilish-speak-burst-pads-and-reuses-writer ()
  "One burst serves both entries: header once, start-pad + lead +
gap + tail silence in the exact sizes, one writer for both.  The
start pad feeds libavformat's detection window (the IPC seek skips
it); lead and gap stop words from clipping.  A `cat' of the burst
FIFO replaces mpv; opening the FIFO is a rendezvous, so reader and
writer need no coordination."
  (skip-unless (and (executable-find "sh") (executable-find "mkfifo")))
  (let* ((out (make-temp-file "ps-burst"))
         (done-count 0)
         (fake-mpv nil)
         (reader nil)
         (pilish-speak-player--burst-count 0)
         (pilish-speak-player--burst nil)
         (pilish-speak-player--fifo nil)
         (pilish-speak-player--burst-first t)
         (pilish-speak-player--burst-bytes 0)
         (pilish-speak-player--fetch nil)
         (pilish-speak-player--mpv nil)
         (pilish-speak-player--close-timer nil)
         (pilish-speak-player--load-timer nil))
    (cl-letf (((symbol-function 'pilish-speak-player--ensure-mpv)
               (lambda ()
                 (or (and fake-mpv (process-live-p fake-mpv) fake-mpv)
                     (setq fake-mpv (start-process "fake-mpv" nil
                                                   "sleep" "60")))))
              ((symbol-function 'pilish-speak-player--await-burst)
               (lambda (_writer) nil)))
      (unwind-protect
          (let* ((fifo-path (expand-file-name
                             (format "pilish-speak-%d-1.pcm"
                                     (emacs-pid))
                             temporary-file-directory))
                 ;; Drain the FIFO the way mpv would, from the very
                 ;; first byte: a writer outrunning its reader blocks,
                 ;; so the reader must be waiting when the burst
                 ;; starts.  It spins until ensure-burst mkfifo's.
                 (r (start-process
                     "fifo-reader" nil "sh" "-c"
                     (format "while [ ! -p %s ]; do :; done; cat %s > %s"
                             (shell-quote-argument fifo-path)
                             (shell-quote-argument fifo-path)
                             (shell-quote-argument out)))))
            (setq reader r)
            (let ((b1 (generate-new-buffer " *t-e1*"))
                  (b2 (generate-new-buffer " *t-e2*")))
            (with-current-buffer b1 (insert "AAAA"))
            (with-current-buffer b2 (insert "BBBB"))
            ;; Writes queue into the writer's stdin even though the
            ;; FIFO has no reader yet; DONE means "accepted".
            (pilish-speak-player--write-entry
             b1 nil (lambda (&optional _e) (setq done-count (1+ done-count))))
            (pilish-speak-player--write-entry
             b2 nil (lambda (&optional _e) (setq done-count (1+ done-count))))
            (should (= 2 done-count))
            (pilish-speak-player--end-burst)
            (let ((deadline (+ (float-time) 5)))
              (while (and (process-live-p reader)
                          (< (float-time) deadline))
                (accept-process-output reader 0.05)))
            (should-not (process-live-p reader))
            (let* ((bytes (with-temp-buffer
                            (set-buffer-multibyte nil)
                            (insert-file-contents-literally out)
                            (buffer-string)))
                   (start-pad (* 48 pilish-speak-player--start-pad-ms))
                   (lead (* 48 pilish-speak-player--lead-silence-ms))
                   (gap (* 48 pilish-speak-player--gap-silence-ms))
                   (tail (* 48 pilish-speak-player--tail-silence-ms)))
              (should (equal "RIFF" (substring bytes 0 4)))
              ;; Exactly one header: one burst served both entries.
              (should-not (string-search "RIFF" bytes 1))
              ;; Start pad then lead are silent, then entry one at its
              ;; exact offset -- the seek boundary is pad-end.
              (should (equal (make-string (+ start-pad lead) 0)
                             (substring bytes 44
                                        (+ 44 start-pad lead))))
              (should (equal "AAAA" (substring bytes (+ 44 start-pad lead)
                                               (+ 44 start-pad lead 4))))
              (should (equal (make-string gap 0)
                             (substring bytes (+ 44 start-pad lead 4)
                                        (+ 44 start-pad lead 4 gap))))
              (should (equal "BBBB"
                             (substring bytes (+ 44 start-pad lead 4 gap)
                                        (+ 44 start-pad lead 4 gap 4))))
              ;; The close appended the trailing drain pad, nothing
              ;; else: EOF is ordered after every accepted byte.
              (should (equal (+ 44 start-pad lead 4 gap 4 tail)
                             (length bytes))))))
        (when (and reader (process-live-p reader))
          (delete-process reader))
        (when (and fake-mpv (process-live-p fake-mpv))
          (delete-process fake-mpv))
        (when pilish-speak-player--close-timer
          (cancel-timer pilish-speak-player--close-timer)
          (setq pilish-speak-player--close-timer nil))
        (when pilish-speak-player--load-timer
          (cancel-timer pilish-speak-player--load-timer)
          (setq pilish-speak-player--load-timer nil))
        (when pilish-speak-player--burst
          (delete-process pilish-speak-player--burst))
        (when (and pilish-speak-player--fifo
                   (file-exists-p pilish-speak-player--fifo))
          (delete-file pilish-speak-player--fifo))
        (when (file-exists-p out) (delete-file out))))))

;; ---- paragraph size guard

(ert-deftest pilish-speak-fit-paragraph-whole-when-small ()
  (should (equal (pilish-speak-router--fit-paragraph "One short thought. Another."
                                                     100)
                 (list "One short thought. Another."))))

(ert-deftest pilish-speak-fit-paragraph-cuts-at-sentences ()
  (let* ((text "Alpha is a sentence with some length to it. Beta is another one of similar size. Gamma ends it all here.")
         (pieces (pilish-speak-router--fit-paragraph text 60)))
    (should (> (length pieces) 1))
    (dolist (p pieces)
      (should (<= (length p) 60)))
    ;; Every word survives exactly once.
    (should (equal (split-string (mapconcat #'identity pieces " ") " +")
                   (split-string text " +")))))

(ert-deftest pilish-speak-fit-paragraph-hard-splits-long-sentence ()
  (let ((text (mapconcat #'identity (make-list 100 "word") " ")))
    (let ((pieces (pilish-speak-router--fit-paragraph text 120)))
      (should (> (length pieces) 1))
      (dolist (p pieces)
        (should (<= (length p) 120))))))

;; ---- paragraph chunker (streamed rewrite output)

(ert-deftest pilish-speak-chunker-paragraphs-and-bullets ()
  "Paragraphs flush at their blank line; a bullet run is ONE chunk
(the TTS voice drifts between generations; seams are audible)."
  (let* ((chunks nil)
         (c (pilish-speak-chunker (lambda (x) (push x chunks)) 700)))
    (funcall (nth 0 c) "Intro ")
    (should (null chunks)) ; nothing until a paragraph ends
    (funcall (nth 0 c) "line.\n\n- one\n- two\n")
    (should (equal chunks '("Intro line.")))
    (funcall (nth 0 c) "\nTail.") ; blank line ends the bullet run
    (should (equal chunks '("- one\n- two" "Intro line.")))
    (funcall (nth 1 c))            ; FINISH flushes the remainder
    (should (equal chunks '("Tail." "- one\n- two" "Intro line.")))))

(ert-deftest pilish-speak-chunker-cuts-oversized-at-sentences ()
  "A paragraph past LIMIT releases at sentence boundaries as it
forms (neural TTS degrades on very long generations); the pieces
concatenate to the original."
  (let* ((chunks nil)
         (sentence "Short sentence. ")
         (text "")
         (c (pilish-speak-chunker (lambda (x) (push x chunks)) 50)))
    (dotimes (_ 8)
      (setq text (concat text sentence))
      (funcall (nth 0 c) sentence))
    (funcall (nth 1 c))
    (should (> (length chunks) 1))
    (dolist (chunk chunks)
      (should (< (length chunk) 60)))
    (should (equal (string-trim (mapconcat #'identity (reverse chunks) " "))
                   (string-trim text)))))

(ert-deftest pilish-speak-chunker-tolerates-arbitrary-splits ()
  "FEED accepts any split of the stream, even mid-word."
  (let* ((chunks nil)
         (c (pilish-speak-chunker (lambda (x) (push x chunks)) 700)))
    (mapc (nth 0 c) (list "He" "llo wor" "ld.\n\nNe" "xt."))
    (funcall (nth 1 c))
    (should (equal chunks '("Next." "Hello world.")))))

;; ---- SSE parsing

(ert-deftest pilish-speak-normalize-sse-extracts-deltas ()
  "Content deltas only: role deltas, nulls, [DONE], and garbage
are ignored -- a rewrite must survive server noise."
  (let* ((got nil)
          (on (lambda (c) (push c got))))
    (pilish-speak-normalize--sse-line
     "data: {\"choices\":[{\"delta\":{\"content\":\"Hello\"}}]}" on)
    (pilish-speak-normalize--sse-line
     "data: {\"choices\":[{\"delta\":{\"role\":\"assistant\"}}]}" on)
    (pilish-speak-normalize--sse-line
     "data: {\"choices\":[{\"delta\":{\"content\":null}}]}" on)
    (pilish-speak-normalize--sse-line "data: [DONE]" on)
    (pilish-speak-normalize--sse-line "event: foo" on)
    (pilish-speak-normalize--sse-line "garbage" on)
    (should (equal got '("Hello")))))

(ert-deftest pilish-speak-normalize-chat-starts-a-process ()
  "The make-process plist must parse: a short command list swallowed
:filter and :sentinel as curl arguments, raising only at runtime
(stringp :filter) while the reader and compiler saw a valid file."
  (let ((pilish-speak-provider-url "http://127.0.0.1:9") ; discard: refused
        (pilish-speak-normalize-timeout 5)
        (chunks 0)
        (done 'unset))
    (let ((proc (pilish-speak-normalize--chat
                 "sys" "msg"
                 (lambda (_) (cl-incf chunks))
                 (lambda (ok) (setq done ok)))))
      (should (processp proc))
      (let ((deadline (+ (float-time) 10)))
        (while (and (eq done 'unset) (< (float-time) deadline))
          (accept-process-output nil 0.05)))
      ;; Connection refused: nothing streamed, clean failure report.
      (should (eq done nil))
      (should (= chunks 0)))))

;; ---- whole-reply rewriting mode

(ert-deftest pilish-speak-rewrite-mode-streams-whole-reply ()
  "With a rewriter configured, the router stays silent during
streaming and the finished reply is spoken in rewrite chunks."
  (let ((proc (pilish-speak-tests--proc "ps-rw")))
    (unwind-protect
        (pilish-speak-tests--with-pipeline
          ;; Inside the macro: its hermetic nil must not shadow this.
          (let ((pilish-speak-normalize-function
                 (lambda (text on-chunk on-done &optional _session)
                   (should (string-search "```" text))
                   (funcall on-chunk "I wrote some code ")
                   (funcall on-chunk "for you.\n\nSecond paragraph.")
                   (funcall on-done t))))
          (pilish-speak-tests--partial proc "Live sentence.\n")
          (should-not pilish-speak-queue)
          (pilish-speak-tests--message-end
           proc "Live sentence.\n\n```rust\nfn secret() {}\n```")
          (let ((heard (pilish-speak-tests--heard)))
            (should (string-search "I wrote some code for you." heard))
            (should (string-search "Second paragraph." heard))
            (should-not (string-search "secret" heard)))))
      (delete-process proc))))

(ert-deftest pilish-speak-rewrite-failure-speaks-original-not-code ()
  "ON-DONE nil means nothing streamed: speak the original with
fenced code replaced by a reference.  Rewriting may delay or
degrade speech, never remove it -- and never spellread code."
  (let ((proc (pilish-speak-tests--proc "ps-rwfail")))
    (unwind-protect
        (pilish-speak-tests--with-pipeline
          (let ((pilish-speak-normalize-function
                 (lambda (_text _on-chunk on-done &optional _session)
                   (funcall on-done nil))))
          (pilish-speak-tests--message-end
           proc "Lead.\n\n```rust\nfn secret() {}\n```\n\nTail.")
          (let ((heard (pilish-speak-tests--heard)))
            (should (string-search "Lead." heard))
            (should (string-search "Code is below." heard))
            (should (string-search "Tail." heard))
            (should-not (string-search "secret" heard)))))
      (delete-process proc))))

(ert-deftest pilish-speak-rewrite-empty-success-is-silent ()
  "A successful rewrite that produced nothing speaks nothing (an
empty reply is a legitimate empty rewrite)."
  (let ((proc (pilish-speak-tests--proc "ps-rwempty")))
    (unwind-protect
        (pilish-speak-tests--with-pipeline
          (let ((pilish-speak-normalize-function
                 (lambda (_text _on-chunk on-done &optional _session)
                   (funcall on-done t))))
            (pilish-speak-tests--message-end proc "ok")
            ;; mapconcat returns "" for silence -- a truthy string.
            (should (string= "" (pilish-speak-tests--heard)))
            (should-not pilish-speak-queue)))
      (delete-process proc))))

(ert-deftest pilish-speak-tool-result-speaks-nothing ()
  "Tool RESULT messages are machine traffic, never narration.

Their text blocks are file contents and command output; speaking
them reads the world aloud as if the assistant had authored it."
  (let ((proc (pilish-speak-tests--proc "ps-toolres")))
    (unwind-protect
        (pilish-speak-tests--with-pipeline
          (pilish-speak--observer proc (list :type "message_end"
                                             :message (list :role "toolResult"
                                                            :content
                                                            (vector
                                                             (list :type "text"
                                                                   :text "SECRET FILE CONTENTS")))))
          (pilish-speak-tests--drain)
          (should (string-empty-p (pilish-speak-tests--heard)))
          (should-not pilish-speak-queue))
      (delete-process proc))))

(ert-deftest pilish-speak-compaction-start-announces ()
  "Silence during compaction reads as a stall; announce it once."
  (let ((proc (pilish-speak-tests--proc "ps-compact")))
    (unwind-protect
        (pilish-speak-tests--with-pipeline
          (pilish-speak--observer proc (list :type "compaction_start"
                                             :reason "threshold"))
          (pilish-speak-tests--drain)
          (should (string-search "compacting my context"
                                 (pilish-speak-tests--heard)))
          (should (= (length pilish-speak-queue) 0))
          (pilish-speak--observer proc (list :type "compaction_end"
                                             :reason "threshold"
                                             :aborted :false))
          (pilish-speak-tests--drain)
          (should (string-search "I'm back"
                                 (pilish-speak-tests--heard))))
      (delete-process proc))))

(ert-deftest pilish-speak-compaction-abort-stays-silent ()
  "An aborted compaction means the user already moved on."
  (let ((proc (pilish-speak-tests--proc "ps-cabort")))
    (unwind-protect
        (pilish-speak-tests--with-pipeline
          (pilish-speak--observer proc (list :type "compaction_end"
                                             :reason "manual"
                                             :aborted t))
          (pilish-speak-tests--drain)
          (should (string-empty-p (pilish-speak-tests--heard))))
      (delete-process proc))))

(provide 'pilish-speak-tests)
;;; pilish-speak-tests.el ends here
