;;; pilish-speak-speak.el --- spoken-text cleanup and playback queue -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Steven Allen
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Cleans markdown for speech, owns the single global FIFO of session-tagged
;; entries (DESIGN.org 6.1), the serial pump, and slot
;; replacement for table descriptions.  The player backend is swappable via
;; `pilish-speak-player-start-function' (tests fake it).

;;; Code:

(require 'cl-lib)
(require 'pilish-speak-normalize)

(defvar pilish-speak-queue nil
  "Global FIFO of (entry . entry...) playback entries.
Each entry is a plist :id :session :text.  Newest at the end.")

(defvar pilish-speak--playing nil
  "Entry currently fetching/writing to the player stream, or nil.
Playback runs ahead of this: the stream holds everything already
written, so clearing takes effect at the stop, not here.")

(defvar pilish-speak--next-id 0
  "Slot id counter.")

(defcustom pilish-speak-slot-timeout 90
  "Seconds the playing slot may be held before it is force-freed.
A backend whose DONE callback never fires -- a swallowed error in a
process sentinel, a killed fetch -- would otherwise wedge the pump
forever: requests keep going out (prefetch is independent) while
nothing plays.  Generous because a slot covers fetch plus writing
the entry's bytes, not playback."
  :type 'number
  :group 'pilish-speak)

(defvar pilish-speak--slot-timer nil
  "Timer force-freeing a stuck slot, or nil.")

(declare-function pilish-speak-player-discard "pilish-speak-player")
(defvar pilish-speak-player-start-function #'ignore
  "Called as (FUNCTION TEXT DONE), DONE being (CALLBACK &optional ERROR).
DONE fires when TEXT's bytes are written to the output stream, not
when they finish playing -- playback runs ahead (DESIGN.org 6.2).
Set to a real backend by `pilish-speak-player.el'; tests bind it.")

(defvar pilish-speak-player-stop-function #'ignore
  "Called with no arguments to stop current playback immediately.")

(defvar pilish-speak-player-prepare-function #'ignore
  "Called as (FUNCTION TEXT) to prefetch speech for TEXT in background.
The pump calls it for the entry queued behind the playing one; a
backend without prefetch support stays `ignore'.")

;;;; Markdown cleanup (DESIGN.org 3.5).

(defun pilish-speak-clean (text)
  "Return TEXT as speakable prose."
  (let ((s text))
    (setq s (replace-regexp-in-string "!\\[[^]]*\\]([^)]*)" "an image" s))
    (setq s (replace-regexp-in-string "\\[\\([^]]*\\)\\]([^)]*)" "\\1" s))
    (setq s (replace-regexp-in-string "`+\\([^`\n]+\\)`+" "\\1" s))
    (setq s (replace-regexp-in-string "\\*\\*\\([^*]+\\)\\*\\*" "\\1" s))
    (setq s (replace-regexp-in-string "\\*\\([^*\n]+\\)\\*" "\\1" s))
    (setq s (replace-regexp-in-string "~~\\([^~\n]+\\)~~" "\\1" s))
    ;; __x_ / _x_ : avoid snake_case by requiring non-underscore neighbors.
    (setq s (replace-regexp-in-string
             "\\(?:^\\|[^_[:alnum:]]\\)__\\([^_\n]+\\)__" "\\1" s))
    (setq s (replace-regexp-in-string
             "\\(?:^\\|[^_[:alnum:]]\\)_\\([^_\n]+\\)_\\(?:$\\|[^_[:alnum:]]\\)"
             "\\1" s))
    (setq s (replace-regexp-in-string "<[^>\n]+>" "" s))
    (setq s (replace-regexp-in-string "https?://[^ \t\n)]+" "a link" s))
    (setq s (replace-regexp-in-string "^[ \t]*[-*+][ \t]+" "" s))
    (setq s (replace-regexp-in-string "^[ \t]*[0-9]+\\.[ \t]+" "" s))
    (setq s (replace-regexp-in-string "[ \t\n]+" " " s))
    (string-trim s)))

;;;; Queue.

(defun pilish-speak--enqueue (session text)
  "Append TEXT (already cleaned) for SESSION to the queue and pump."
  (when (and (stringp text) (> (length text) 0))
    (setq pilish-speak--next-id (1+ pilish-speak--next-id))
    (setq pilish-speak-queue
          (nconc pilish-speak-queue
                 (list (list :id pilish-speak--next-id
                             :session session :text text))))
    ;; Prefetch only what plays NEXT (pump covers playback transitions;
    ;; this covers an entry arriving behind a playing one).  A blind
    ;; prefetch of every enqueue discards the in-flight prefetch of
    ;; the entry that plays next -- aborting server requests and
    ;; cold-fetching everything.
    (when (and pilish-speak--playing (null (cdr pilish-speak-queue)))
      (funcall pilish-speak-player-prepare-function text))
    (pilish-speak--pump)))

(defun pilish-speak--enqueue-raw (session text)
  "Clean TEXT for SESSION and enqueue."
  (pilish-speak--enqueue session (pilish-speak-clean text)))

(defun pilish-speak-clear (&optional session)
  "Drop queued SESSION entries (all if nil); stop playback if affected."
  (let ((playing pilish-speak--playing))
    (setq pilish-speak-queue
          (cl-remove-if (lambda (entry)
                          (or (null session)
                              (equal (plist-get entry :session) session)))
                        pilish-speak-queue))
    (when (and playing
               (or (null session)
                   (equal (plist-get playing :session) session)))
      ;; Never rely on the player's done callback to free the slot: a
      ;; killed process may die without one, wedging the pump forever.
      (when pilish-speak--slot-timer
        (cancel-timer pilish-speak--slot-timer)
        (setq pilish-speak--slot-timer nil))
      (setq pilish-speak--playing nil)
      (funcall pilish-speak-player-stop-function)
      (pilish-speak--pump)))
  ;; Queued LLM rewrites for cleared text must not surface later.
  (pilish-speak-normalize-reset session)
  ;; An orphaned prefetch would keep the serialized TTS backend
  ;; generating audio nothing will ever play; orphaned requests pile up
  ;; and starve the live queue for minutes.
  (unless pilish-speak-queue
    (pilish-speak-player-discard)))

;;;; Pump.

(defun pilish-speak--slot-expire (entry)
  "Force-free the slot if it is still held by ENTRY.
Stops playback: the wedged entry may hold a live fetch that would
otherwise interleave its bytes with the next entry's on the
stream, and a truncated stream beats a garbled one."
  (setq pilish-speak--slot-timer nil)
  (when (eq pilish-speak--playing entry)
    (lwarn 'pilish-speak :warning
           "Playback slot stuck on %S for %ss; stopping and resuming"
           (substring (plist-get entry :text) 0
                      (min 40 (length (plist-get entry :text))))
           pilish-speak-slot-timeout)
    (setq pilish-speak--playing nil)
    (funcall pilish-speak-player-stop-function)
    (pilish-speak--pump)))

(defun pilish-speak--pump ()
  "Start the next queued entry if idle."
  (when (and (not pilish-speak--playing)
             pilish-speak-queue)
    (let ((entry (pop pilish-speak-queue)))
      (setq pilish-speak--playing entry)
      (when-let* ((timer (and (> pilish-speak-slot-timeout 0)
                              (run-with-timer pilish-speak-slot-timeout nil
                                              #'pilish-speak--slot-expire
                                              entry))))
        (setq pilish-speak--slot-timer timer))
      ;; Start FIRST: it consumes a matching ready buffer or in-flight
      ;; prefetch, freeing the slot.  Then prefetch the new queue head
      ;; (order matters: prefetching first saw the slot still held by
      ;; the fetch start is about to adopt, and the no-op guard lost
      ;; the one prefetch that mattered).
      ;; A synchronous error must not consume the slot: the watchdog
      ;; only covers the asynchronous ones a sentinel swallows.
      (condition-case err
          (funcall pilish-speak-player-start-function
                   (plist-get entry :text)
                   (lambda (&optional _error)
                     ;; Drop playback if it was cleared meanwhile.
                     (when (eq pilish-speak--playing entry)
                       (when pilish-speak--slot-timer
                         (cancel-timer pilish-speak--slot-timer)
                         (setq pilish-speak--slot-timer nil))
                       (setq pilish-speak--playing nil))
                     (pilish-speak--pump)))
        ((debug error)
         (lwarn 'pilish-speak :error "Player backend failed: %S" err)
         (when (eq pilish-speak--playing entry)
           (when pilish-speak--slot-timer
             (cancel-timer pilish-speak--slot-timer)
             (setq pilish-speak--slot-timer nil))
           (setq pilish-speak--playing nil))
         (pilish-speak--pump)))
      (when-let* ((next (car pilish-speak-queue)))
        (funcall pilish-speak-player-prepare-function
                 (plist-get next :text))))))

(provide 'pilish-speak-speak)
;;; pilish-speak-speak.el ends here
