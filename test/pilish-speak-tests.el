;;; pilish-speak-tests.el --- batch ert tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Steven Allen
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The pi-dialect layer: when events become speech and what the
;; observer refuses to speak.  Speech machinery itself (queues,
;; bursts, chunking) is tested by elsay; here elsay's entry points
;; are stubs recording calls.
;;
;; Run with:
;;   emacs -Q --batch -L . -L ../elsay -l test/pilish-speak-tests.el \
;;         -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'json)
(require 'pilish-speak)

(defvar pilish--process) ;; pilish internal; declared, not required.

;;;; Harness.

(defvar pilish-speak-tests--narrated nil
  "Reversed (TEXT . SESSION) pairs recorded from `elsay-narrate'.")

(defvar pilish-speak-tests--said nil
  "Reversed (TEXT . SESSION) pairs recorded from `elsay-say'.")

(defvar pilish-speak-tests--stopped nil
  "Reversed sessions passed to `elsay-stop'.")

(defmacro pilish-speak-tests--with-elsay (&rest body)
  "Run BODY with elsay's entry points stubbed to record."
  (declare (indent 0))
  `(let ((pilish-speak-mode t)   ; default on: orphan procs are heard
         (pilish-speak-tests--narrated nil)
         (pilish-speak-tests--said nil)
         (pilish-speak-tests--stopped nil))
     (cl-letf (((symbol-function 'elsay-narrate)
                (lambda (text _prompt &rest kw)
                  (push (cons text (plist-get kw :session))
                        pilish-speak-tests--narrated)))
               ((symbol-function 'elsay-say)
                (lambda (text &rest kw)
                  (push (cons text (plist-get kw :session))
                        pilish-speak-tests--said)))
               ((symbol-function 'elsay-stop)
                (lambda (&optional session)
                  (push session pilish-speak-tests--stopped))))
       ,@body)))

(defun pilish-speak-tests--proc (name)
  "A live dummy process named NAME."
  (start-process name nil "sleep" "300"))

(defun pilish-speak-tests--message-end (proc text)
  "Close the assistant message on PROC whose single text block is TEXT."
  (pilish-speak--observer
   proc (list :type "message_end"
              :message (list :role "assistant"
                             :content (vector
                                       (list :type "text" :text text))))))

(defun pilish-speak-tests--chat (name)
  "A cons (BUFFER . PROC): chat buffer owning a live dummy process."
  (let ((proc (pilish-speak-tests--proc name))
        (chat (generate-new-buffer (format " *%s*" name))))
    (with-current-buffer chat
      (setq-local pilish--process proc))
    (cons chat proc)))

(defun pilish-speak-tests--narrations ()
  "Recorded narrated texts, oldest first."
  (mapcar #'car (reverse pilish-speak-tests--narrated)))

(defun pilish-speak-tests--says ()
  "Recorded verbatim texts, oldest first."
  (mapcar #'car (reverse pilish-speak-tests--said)))

;;;; Sessions.

(ert-deftest pilish-speak-session-per-process-object ()
  "A process reusing a dead session's name must not inherit its
session.  Identity is per process object; deriving it from the
process name let a dying session's teardown clear the successor's
speech."
  (let* ((p1 (pilish-speak-tests--proc "tagreuse"))
         (s1 (pilish-speak--session p1)))
    (should (eq s1 (pilish-speak--session p1))) ; stable per process
    (delete-process p1)
    (let ((p2 (pilish-speak-tests--proc "tagreuse"))) ; same name, free now
      (unwind-protect
          (progn
            (should (elsay-session-p s1))
            (should-not (eq s1 (pilish-speak--session p2))))
        (delete-process p2)))))

;;;; message_end.

(ert-deftest pilish-speak-message-end-narrates-text-blocks ()
  "Assistant replies reach `elsay-narrate' joined, with the audit
prompt and this process's session."
  (let ((proc (pilish-speak-tests--proc "ps-me")))
    (unwind-protect
        (pilish-speak-tests--with-elsay
          (pilish-speak--observer
           proc (list :type "message_end"
                      :message
                      (list :role "assistant"
                            :content (vector
                                      (list :type "text" :text "One.")
                                      (list :type "toolUse" :text "noise")
                                      (list :type "text" :text "Two.")))))
          (should (equal (list "One.\n\nTwo.")
                         (pilish-speak-tests--narrations)))
          (should (eq (cdar pilish-speak-tests--narrated)
                      (pilish-speak--session proc))))
      (delete-process proc))))

(ert-deftest pilish-speak-message-end-empty-reply-is-silent ()
  "A blank reply is not worth a fetch."
  (let ((proc (pilish-speak-tests--proc "ps-empty")))
    (unwind-protect
        (pilish-speak-tests--with-elsay
          (pilish-speak-tests--message-end proc "   \n ")
          (should-not pilish-speak-tests--narrated))
      (delete-process proc))))

(ert-deftest pilish-speak-message-end-user-stops-session ()
  "A send kills this session's stale speech -- and only this one."
  (let ((p1 (pilish-speak-tests--proc "ps-u1"))
        (p2 (pilish-speak-tests--proc "ps-u2")))
    (unwind-protect
        (pilish-speak-tests--with-elsay
          (pilish-speak--observer
           p1 (list :type "message_end"
                    :message (list :role "user" :content "prompt")))
          (should (equal (list (pilish-speak--session p1))
                         pilish-speak-tests--stopped)))
      (delete-process p1)
      (delete-process p2))))

(ert-deftest pilish-speak-tool-result-speaks-nothing ()
  "Tool RESULT messages are machine traffic, never narration.

Their text blocks are file contents and command output; speaking
them reads the world aloud as if the assistant had authored it."
  (let ((proc (pilish-speak-tests--proc "ps-toolres")))
    (unwind-protect
        (pilish-speak-tests--with-elsay
          (pilish-speak--observer
           proc (list :type "message_end"
                      :message (list :role "toolResult"
                                     :content
                                     (vector
                                      (list :type "text"
                                            :text "SECRET FILE CONTENTS")))))
          (should-not pilish-speak-tests--narrated)
          (should-not pilish-speak-tests--said))
      (delete-process proc))))

;;;; Announcements.

(ert-deftest pilish-speak-compaction-start-announces ()
  "Silence during compaction reads as a stall; announce it once."
  (let ((proc (pilish-speak-tests--proc "ps-compact")))
    (unwind-protect
        (pilish-speak-tests--with-elsay
          (pilish-speak--observer proc (list :type "compaction_start"
                                             :reason "threshold"))
          (should (string-search "compacting my context"
                                 (mapconcat #'identity
                                            (pilish-speak-tests--says) " ")))
          (pilish-speak--observer proc (list :type "compaction_end"
                                             :reason "threshold"
                                             :aborted :false))
          (should (string-search "I'm back"
                                 (mapconcat #'identity
                                            (pilish-speak-tests--says) " "))))
      (delete-process proc))))

(ert-deftest pilish-speak-compaction-abort-stays-silent ()
  "An aborted compaction means the user already moved on."
  (let ((proc (pilish-speak-tests--proc "ps-cabort")))
    (unwind-protect
        (pilish-speak-tests--with-elsay
          (pilish-speak--observer proc (list :type "compaction_end"
                                             :reason "manual"
                                             :aborted t))
          (should-not pilish-speak-tests--said))
      (delete-process proc))))

(ert-deftest pilish-speak-settled-not-aborted-keeps-queue ()
  "agent_settled with JSON false must not clear the queue.
json-parse-string decodes false as the keyword :false, truthy in
Elisp; the observer once muted every reply tail this way."
  (let ((proc (pilish-speak-tests--proc "ps-settled")))
    (unwind-protect
        (pilish-speak-tests--with-elsay
          (pilish-speak--observer
           proc (list :type "agent_settled" :aborted :false))
          (should-not pilish-speak-tests--stopped)
          ;; A real abort (JSON true) must still stop.
          (pilish-speak--observer
           proc (list :type "agent_settled" :aborted t))
          (should (equal (list (pilish-speak--session proc))
                         pilish-speak-tests--stopped)))
      (delete-process proc))))

(ert-deftest pilish-speak-retry-announces ()
  "auto_retry_start stops stale speech, then says so; error only
stops."
  (let ((proc (pilish-speak-tests--proc "ps-retry")))
    (unwind-protect
        (pilish-speak-tests--with-elsay
          (pilish-speak--observer proc (list :type "auto_retry_start"))
          (should pilish-speak-tests--stopped)
          (should (member "Retrying." (pilish-speak-tests--says)))
          (setq pilish-speak-tests--said nil)
          (pilish-speak--observer proc (list :type "error"
                                             :errorMessage "boom"))
          (should-not pilish-speak-tests--said))
      (delete-process proc))))

;;;; Fallback.

;;;; Skip.

(ert-deftest pilish-speak-skip-silences-and-stays-silent ()
  "Skip stops now AND swallows the rest of the turn: mid-turn
message_ends stay quiet through several assistant messages, and
speech resumes only with the next turn's reply."
  (let* ((c+p (pilish-speak-tests--chat "ps-skip"))
         (chat (car c+p)) (proc (cdr c+p)))
    (unwind-protect
        (pilish-speak-tests--with-elsay
          (with-current-buffer chat (pilish-speak-skip))
          (should (member (pilish-speak--session proc)
                          pilish-speak-tests--stopped))
          (pilish-speak-tests--message-end proc "Mid-turn words.")
          (should-not pilish-speak-tests--narrated)
          ;; Tool loop: another assistant message in the same turn.
          (pilish-speak-tests--message-end proc "More of it.")
          (should-not pilish-speak-tests--narrated)
          ;; Turn over: next turn's reply is heard.
          (pilish-speak--observer proc (list :type "agent_settled"
                                             :aborted :false))
          (pilish-speak--observer
           proc (list :type "message_end"
                      :message (list :role "user" :content "next")))
          (pilish-speak-tests--message-end proc "Fresh reply.")
          (should (member "Fresh reply."
                          (pilish-speak-tests--narrations))))
      (kill-buffer chat)
      (delete-process proc))))

(ert-deftest pilish-speak-skip-needs-a-session ()
  "Skip from a buffer without pi says so; it never guesses a chat."
  (with-temp-buffer
    (should-error (call-interactively #'pilish-speak-skip)
                  :type 'user-error)))

(ert-deftest pilish-speak-aborted-reply-is-silent ()
  "A reply the user cut off narrates an abandoned thought: its
stopReason is `aborted' and no skip was needed to kill it."
  (let ((proc (pilish-speak-tests--proc "ps-abort")))
    (unwind-protect
        (pilish-speak-tests--with-elsay
          (pilish-speak--observer
           proc (list :type "message_end"
                      :message (list :role "assistant"
                                     :stopReason "aborted"
                                     :content (vector
                                               (list :type "text"
                                                     :text "Cut off.")))))
          (should-not pilish-speak-tests--narrated)
          ;; Absence of the field must not silence normal replies.
          (pilish-speak-tests--message-end proc "Whole reply.")
          (should (member "Whole reply."
                          (pilish-speak-tests--narrations))))
      (delete-process proc))))

;;;; Stop.

(ert-deftest pilish-speak-stop-all-reaches-orphaned-sessions ()
  "Stop with a prefix arg iterates the session registry: a process
no buffer points at (pilish replaced it) is exactly the one still
talking.  And STOP does not skip: the reply still landing speaks --
swallowing a turn is `pilish-speak-skip's job."
  (let ((proc (pilish-speak-tests--proc "ps-orphan")))
    (unwind-protect
        (pilish-speak-tests--with-elsay
          (let ((session (pilish-speak--session proc))) ; no buffer at all
            (pilish-speak-stop t)
            (should (member session pilish-speak-tests--stopped))
            (pilish-speak-tests--message-end proc "Next reply lands.")
            (should (member "Next reply lands."
                            (pilish-speak-tests--narrations)))))
      (delete-process proc))))

(ert-deftest pilish-speak-stop-clears-only-its-own-chat ()
  "Plain stop acts on the current buffer's chat; another chat's
session is untouched.  Without a pi process at point it errors."
  (let* ((c1 (pilish-speak-tests--chat "ps-s1"))
         (c2 (pilish-speak-tests--chat "ps-s2")))
    (unwind-protect
        (pilish-speak-tests--with-elsay
          (with-current-buffer (car c1)
            (pilish-speak-stop)
            (should (equal (list (pilish-speak--session (cdr c1)))
                           pilish-speak-tests--stopped)))
          (with-temp-buffer
            (should-error (call-interactively #'pilish-speak-stop)
                          :type 'user-error)))
      (kill-buffer (car c1))
      (kill-buffer (car c2))
      (delete-process (cdr c1))
      (delete-process (cdr c2)))))

(ert-deftest pilish-speak-reference-code-drops-fences ()
  "The narrate FALLBACK transform keeps code out of the voice when
the rewriter fails: fences vanish, a sentence names the block."
  (let ((out (pilish-speak--reference-code
              "Lead.\n\n```rust\nfn secret() {}\n```\n\nTail.")))
    (should (string-search "Code is below." out))
    (should (string-search "Lead." out))
    (should (string-search "Tail." out))
    (should-not (string-search "secret" out))))

;;;; Enablement.

(ert-deftest pilish-speak-per-chat-mode ()
  "Buffer-local `pilish-speak-mode' gates its chat; turning it off
also stops that session."
  (cl-letf (((symbol-function 'elsay-player-available-p)
             (lambda () t)))
    (let ((proc (pilish-speak-tests--proc "chatmute"))
          (chat (generate-new-buffer " *chatmute*")))
      (unwind-protect
          (pilish-speak-tests--with-elsay
            (with-current-buffer chat
              (setq-local pilish--process proc)
              (pilish-speak-mode 0))
            (should-not (pilish-speak--chat-enabled-p proc))
            (pilish-speak-tests--message-end proc "Silent words.")
            (should-not pilish-speak-tests--narrated)
            ;; Re-enable: cached chat lookup must see the flip.
            (with-current-buffer chat
              (pilish-speak-mode 1))
            (pilish-speak-tests--message-end proc "Heard words.")
            (should (member "Heard words."
                            (pilish-speak-tests--narrations)))
            ;; Muting mid-flight stops the session.
            (with-current-buffer chat
              (pilish-speak-mode 0))
            (should (member (pilish-speak--session proc)
                            pilish-speak-tests--stopped)))
        (kill-buffer chat)
        (delete-process proc)))))

(provide 'pilish-speak-tests)
;;; pilish-speak-tests.el ends here
