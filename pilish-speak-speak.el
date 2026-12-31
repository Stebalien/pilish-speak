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
    ;; this covers a sentence arriving behind a playing entry).  A
    ;; blind prefetch of every enqueue discards the in-flight prefetch
    ;; of the sentence that plays next -- aborting server requests and
    ;; cold-fetching everything.
    (when (and pilish-speak--playing (null (cdr pilish-speak-queue)))
      (funcall pilish-speak-player-prepare-function text))
    (pilish-speak--pump)))

(defun pilish-speak--enqueue-raw (session sentence)
  "Clean SENTENCE for SESSION and enqueue."
  (pilish-speak--enqueue session (pilish-speak-clean sentence)))

(defun pilish-speak-slot-fill (id text)
  "Replace unplayed queue entry ID's text with TEXT.
Returns non-nil if the slot was still pending (a late replacement that
was dropped otherwise)."
  (catch 'found
    (dolist (entry pilish-speak-queue)
      (when (eq (plist-get entry :id) id)
        (plist-put entry :text text)
        (throw 'found t)))
    nil))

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

(defun pilish-speak--pump ()
  "Start the next queued entry if idle."
  (when (and (not pilish-speak--playing)
             pilish-speak-queue)
    (let ((entry (pop pilish-speak-queue)))
      (setq pilish-speak--playing entry)
      ;; Start FIRST: it consumes a matching ready buffer or in-flight
      ;; prefetch, freeing the slot.  Then prefetch the new queue head
      ;; (order matters: prefetching first saw the slot still held by
      ;; the fetch start is about to adopt, and the no-op guard lost
      ;; the one prefetch that mattered).
      (funcall pilish-speak-player-start-function
               (plist-get entry :text)
               (lambda (&optional _error)
                 ;; Drop playback if it was cleared meanwhile.
                 (when (eq pilish-speak--playing entry)
                   (setq pilish-speak--playing nil))
                 (pilish-speak--pump)))
      (when-let* ((next (car pilish-speak-queue)))
        (funcall pilish-speak-player-prepare-function
                 (plist-get next :text))))))

(provide 'pilish-speak-speak)
;;; pilish-speak-speak.el ends here
