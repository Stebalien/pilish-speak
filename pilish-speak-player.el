;;; pilish-speak-player.el --- fetch-then-play TTS backends -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Steven Allen
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Backends per DESIGN.org 6.2: no shell pipelines — Emacs owns each process
;; so cancellation is a direct `delete-process' (silence <=100ms) and HTTP
;; status is checked before any byte reaches the player.  Serial pump lives
;; in `pilish-speak-speak.el'; this module plays exactly one entry at a time.

;;; Code:

(require 'json)

(defgroup pilish-speak-player nil
  "Playback backends for pilish-speak."
  :group 'pilish-speak)

(defcustom pilish-speak-backend 'mpv
  "Playback backend: `mpv' (server TTS) or `espeak-ng' (local fallback)."
  :type '(choice (const :tag "TTS server via mpv" mpv)
                 (const :tag "espeak-ng (no server)" espeak-ng))
  :group 'pilish-speak-player)

(defcustom pilish-speak-tts-url "http://localhost:8000/v1/audio/speech"
  "OpenAI-compatible TTS endpoint, e.g. llama-swap."
  :type 'string :group 'pilish-speak-player)

(defcustom pilish-speak-tts-model "qwen3-tts"
  "Model id for the speech endpoint.
llama-swap routes on this; see `pilish-speak-voice' for speakers."
  :type 'string :group 'pilish-speak-player)

(defcustom pilish-speak-voice "ryan"
  "Speaker for the speech endpoint.
Qwen3-TTS CustomVoice speakers are baked into the checkpoint; the
server rejects requests without a valid voice."
  :type 'string :group 'pilish-speak-player)

(defcustom pilish-speak-tts-temperature nil
  "Sampling temperature for the speech endpoint, or nil for server default.
Lower (e.g. 0.4-0.6) means flatter, less dramatic delivery; the
prosody sub-model follows via `subtalker_temperature'.  Keep nil unless
your backend is known to like it: some variants reject non-1.0 values,
and qwen3-tts-base measured over 60s per sentence (vs under 2s) at 0.1."
  :type '(choice (const :tag "server default" nil) number)
  :group 'pilish-speak-player)

(defcustom pilish-speak-tts-seed nil
  "Fixed generation seed for the speech endpoint, or nil to vary.
The endpoint honors the seed (verified: same seed, same bytes), so a
fixed value makes prosody consistent across sentences.  Combine with
a lowered temperature for a calmer, steadier voice."
  :type '(choice (const :tag "random per request" nil) natural)
  :group 'pilish-speak-player)

(defcustom pilish-speak-tts-instructions nil
  "Free-form style instructions for the endpoint, or nil.
Effect depends on the served variant: Qwen3-TTS VoiceDesign is built
for these; CustomVoice speakers accept them but bake most style into
weights.  Example: \"Speak in a calm, steady, conversational tone.\""
  :type '(choice (const :tag "none" nil) string)
  :group 'pilish-speak-player)

(defcustom pilish-speak-tts-timeout 120
  "Seconds to wait for a speech response.
Cold llama-swap swaps can push first-audio latency well past 30s."
  :type 'number :group 'pilish-speak-player)

(defcustom pilish-speak-response-format "wav"
  "Response audio format requested from the endpoint.
Only used when `pilish-speak-stream-audio' is nil; streaming always
requests raw PCM."
  :type 'string :group 'pilish-speak-player)

(defcustom pilish-speak-stream-audio t
  "Feed mpv while the endpoint generates, instead of fetch-then-play.
With t the endpoint streams WAV (`stream_format' audio) and mpv
plays from the pipe as bytes arrive: first words speak well under a
second into a warm request.  With nil, each sentence is fetched
whole before playback.  (Do NOT ask the endpoint for raw PCM into
mpv: mpv >= 0.40 removed its rawaudio demuxer options and exits on
an unknown-option fatal error.)"
  :type 'boolean :group 'pilish-speak-player)

(defcustom pilish-speak-playback-speed nil
  "Playback rate multiplier for mpv, or nil for 1.0.
The Qwen3-TTS endpoint rejects a \=`speed\=` request field, but mpv can
time-stretch locally without shifting pitch, e.g. 1.3 for a brisker
narration.  Ignored by the espeak backend."
  :type '(choice (const :tag "normal" nil) number)
  :group 'pilish-speak-player)

(defcustom pilish-speak-espeak-args nil
  "Extra arguments for espeak-ng, as a list of strings."
  :type '(repeat string) :group 'pilish-speak-player)

(defvar pilish-speak-player--fetch nil "Fetching curl process.")
(defvar pilish-speak-player--player nil "Playing mpv/espeak process.")
(defvar pilish-speak-player--buf nil "Fetch output buffer.")
(defvar pilish-speak-player--prepared nil
  "Prefetched audio as (TEXT . BUFFER), or nil.")
(defvar pilish-speak-player--prepare-fetch nil
  "Prefetch curl process.")

(defun pilish-speak-player-available-p ()
  "Non-nil when the selected backend's binaries exist."
  (pcase pilish-speak-backend
    ('mpv (and (executable-find "curl") (executable-find "mpv")))
    ('espeak-ng (executable-find "espeak-ng"))
    (_ nil)))

(defun pilish-speak-player-stop ()
  "Kill any fetch/player process: immediate silence.
Prefetched audio survives a stop; use `pilish-speak-player-discard'
to drop it."
  (dolist (p (list pilish-speak-player--fetch pilish-speak-player--player))
    (when (and p (process-live-p p)) (delete-process p)))
  (setq pilish-speak-player--fetch nil
        pilish-speak-player--player nil)
  (when (and pilish-speak-player--buf (buffer-live-p pilish-speak-player--buf))
    (kill-buffer pilish-speak-player--buf))
  (setq pilish-speak-player--buf nil))

(defun pilish-speak-player-discard ()
  "Drop prefetched audio and any in-flight prefetch request."
  (when (and pilish-speak-player--prepare-fetch
             (process-live-p pilish-speak-player--prepare-fetch))
    (delete-process pilish-speak-player--prepare-fetch))
  (setq pilish-speak-player--prepare-fetch nil)
  (when (and pilish-speak-player--prepared
             (buffer-live-p (cdr pilish-speak-player--prepared)))
    (kill-buffer (cdr pilish-speak-player--prepared)))
  (setq pilish-speak-player--prepared nil))

(defun pilish-speak-player-prepare (text)
  "Prefetch speech for TEXT in the background.
Replaces any prepared entry for different text.  No-op for backends
that need no fetch."
  (when (eq pilish-speak-backend 'mpv)
    (cond
     ((and pilish-speak-player--prepared
           (not (string= (car pilish-speak-player--prepared) text)))
      (pilish-speak-player-discard)
      (pilish-speak-player-prepare text))
     ((or pilish-speak-player--prepared
          pilish-speak-player--prepare-fetch)
      nil)                      ; already prefetching or ready
     (t
      (let* ((buf (generate-new-buffer " *pilish-speak-prepare*"))
             (proc
              (make-process
               :name "pilish-speak-prepare"
               :buffer buf
               :coding 'binary
               :noquery t
               :connection-type 'pipe
               :command (pilish-speak-player--curl-command text)
               :sentinel
               (lambda (proc _event)
                 (when (and (memq (process-status proc) '(exit signal))
                            (eq proc pilish-speak-player--prepare-fetch))
                   (setq pilish-speak-player--prepare-fetch nil)
                   (if (and (eq (process-status proc) 'exit)
                            (zerop (process-exit-status proc))
                            (buffer-live-p buf)
                            (> (buffer-size buf) 0))
                       (setq pilish-speak-player--prepared
                             (cons text buf))
                     (when (buffer-live-p buf) (kill-buffer buf))))))))
        ;; Attributes let `start' adopt an in-flight prefetch and pipe
        ;; its remaining bytes straight into mpv.
        (process-put proc 'pilish-speak-text text)
        (process-put proc 'pilish-speak-buf buf)
        (setq pilish-speak-player--prepare-fetch proc))))))

(defun pilish-speak-player-start (text done)
  "Play TEXT; call DONE with nil on success, non-nil error string.
DONE is always called exactly once unless playback was stopped.
Uses prefetched results when they match: a finished fetch plays
from its buffer, an in-flight one is adopted and piped live."
  (pcase pilish-speak-backend
    ('espeak-ng (pilish-speak-player--espeak text done))
    (_ (let ((pf pilish-speak-player--prepare-fetch))
         (cond
          ((and pilish-speak-player--prepared
                (string= (car pilish-speak-player--prepared) text)
                (buffer-live-p (cdr pilish-speak-player--prepared)))
           (let ((buf (cdr (prog1 pilish-speak-player--prepared
                             (setq pilish-speak-player--prepared nil)))))
             (if pilish-speak-stream-audio
                 (pilish-speak-player--play-from buf nil done)
               (pilish-speak-player--mpv-play buf done))))
          ((and pf (string= (process-get pf 'pilish-speak-text) text))
           (setq pilish-speak-player--prepare-fetch nil)
           (if pilish-speak-stream-audio
               (pilish-speak-player--play-from
                (process-get pf 'pilish-speak-buf) pf done)
             (pilish-speak-player--await-and-play pf done)))
          (t (pilish-speak-player--mpv text done)))))))

(defun pilish-speak-player--finish (done error)
  "Run DONE with ERROR unless DONE is nil; clear process refs."
  (setq pilish-speak-player--fetch nil
        pilish-speak-player--player nil
        pilish-speak-player--buf nil)
  (when done (funcall done error)))

(defun pilish-speak-player--mpv-command ()
  "mpv argv reading audio from stdin."
  (append
   (list "mpv" "--really-quiet" "--no-terminal")
   (when pilish-speak-playback-speed
     (list (format "--speed=%g" pilish-speak-playback-speed)))
   (list "-")))

(defun pilish-speak-player--curl-command (text)
  "curl argv requesting TEXT as speech from the endpoint."
  (list "curl" "--silent" "--show-error" "--fail"
        "--max-time"
        (number-to-string (or pilish-speak-tts-timeout 120))
        pilish-speak-tts-url
        "--header" "Content-Type: application/json"
        "--data"
        (json-encode
         (append
          `((model . ,(or pilish-speak-tts-model "tts-1"))
            (input . ,text)
            (voice . ,(or pilish-speak-voice "default"))
            (response_format .
             ,(or pilish-speak-response-format "wav"))
            ,@(when pilish-speak-stream-audio
                '((stream_format . "audio"))))
          (when pilish-speak-tts-temperature
            (list (cons 'temperature pilish-speak-tts-temperature)
                  (cons 'subtalker_temperature
                        pilish-speak-tts-temperature)))
          (when pilish-speak-tts-seed
            (list (cons 'seed pilish-speak-tts-seed)))
          (when pilish-speak-tts-instructions
            (list (cons 'instructions
                        pilish-speak-tts-instructions)))))))

(defun pilish-speak-player--fetch-error (proc)
  "Human-readable failure for fetch PROC, including its stderr line."
  (format "TTS fetch failed (%s %d)%s"
          (if (eq (process-status proc) 'signal) "killed by signal"
            "curl")
          (ignore-errors (process-exit-status proc))
          (let ((errbuf (process-get proc 'pilish-speak-stderr)))
            (if (and errbuf (buffer-live-p errbuf) (> (buffer-size errbuf) 0))
                (concat ": " (with-current-buffer errbuf
                               (string-trim (buffer-string))))
              ""))))

(defun pilish-speak-player--kill-stderr (proc)
  (let ((errbuf (process-get proc 'pilish-speak-stderr)))
    (when (and errbuf (buffer-live-p errbuf)) (kill-buffer errbuf))))

(defun pilish-speak-player--start-fetch (text buf)
  "curl TEXT's audio into BUF (binary, pipe).  Return the process.
stderr goes to its own buffer: merged, curl warnings would ride into
mpv's stdin as corrupt audio bytes."
  (let ((errbuf (generate-new-buffer " *pilish-speak-curl-stderr*")))
    (let ((proc (make-process
                 :name "pilish-speak-fetch"
                 :buffer buf
                 :stderr errbuf
                 :coding 'binary
                 :noquery t
                 ;; Default process-connection-type is a pty; audio
                 ;; bytes must not pass through tty conversion.
                 :connection-type 'pipe
                 :command (pilish-speak-player--curl-command text))))
      (process-put proc 'pilish-speak-stderr errbuf)
      proc)))

(defun pilish-speak-player--mpv (text done)
  "Play TEXT: stream into mpv live, or fetch-then-play when not streaming."
  (let ((buf (generate-new-buffer " *pilish-speak-fetch*")))
    (setq pilish-speak-player--buf buf)
    (let ((fetch (pilish-speak-player--start-fetch text buf)))
      (if pilish-speak-stream-audio
          (pilish-speak-player--play-from buf fetch done)
        (setq pilish-speak-player--fetch fetch)
        (set-process-sentinel
         fetch
         (lambda (proc _event)
           (when (and (memq (process-status proc) '(exit signal))
                      (eq proc pilish-speak-player--fetch))
             (if (and (eq (process-status proc) 'exit)
                      (zerop (process-exit-status proc)))
                 (pilish-speak-player--mpv-play buf done)
               (prog1 (pilish-speak-player--finish
                       done (pilish-speak-player--fetch-error proc))
                 (pilish-speak-player--kill-stderr proc))))))))))

(defun pilish-speak-player--play-from (buf fetch done)
  "Stream WAV from BUF plus live FETCH into mpv as bytes arrive.
FETCH may be nil for an already-fetched buffer.  mpv demuxes the
growing pipe (WAV header first, unknown size is fine) and its exit
calls DONE; a failed fetch kills mpv and reports.  FETCH's exit must
reach us exactly once: an exit event consumed before the sentinel was
attached (adoption race) would otherwise leave mpv waiting for an EOF
nobody will send, holding the queue slot until the reply ends."
  (if (not (buffer-live-p buf))
      (pilish-speak-player--finish done "fetch buffer gone")
    (let ((mpv (make-process
                :name "pilish-speak-mpv"
                :noquery t
                :coding 'binary
                :connection-type 'pipe
                :command (pilish-speak-player--mpv-command)
                :sentinel
                (lambda (proc _event)
                  (when (and (memq (process-status proc) '(exit signal))
                             (eq proc pilish-speak-player--player))
                    (setq pilish-speak-player--player nil)
                    (when (and fetch (process-live-p fetch))
                      (delete-process fetch))
                    (setq pilish-speak-player--fetch nil)
                    (pilish-speak-player--finish done nil))))))
      (setq pilish-speak-player--player mpv)
      (when (> (buffer-size buf) 0)
        (process-send-string mpv (with-current-buffer buf
                                   (buffer-string))))
      (if (not fetch)
          (process-send-eof mpv)
        (setq pilish-speak-player--fetch fetch)
        ;; Everything still arriving goes straight to the speaker.
        (set-process-filter
         fetch
         (lambda (_proc data)
           (when (process-live-p mpv)
             (process-send-string mpv data))))
        (let ((fetch-finished
               (lambda (proc)
                 (when (eq proc pilish-speak-player--fetch)
                   (setq pilish-speak-player--fetch nil)
                   (if (and (eq (process-status proc) 'exit)
                            (zerop (ignore-errors (process-exit-status proc))))
                       (when (process-live-p mpv)
                         (process-send-eof mpv))
                     (let ((err (pilish-speak-player--fetch-error proc)))
                       (setq pilish-speak-player--player nil)
                       (when (process-live-p mpv) (delete-process mpv))
                       (pilish-speak-player--finish done err)))
                   (pilish-speak-player--kill-stderr proc)))))
          (set-process-sentinel
           fetch
           (lambda (proc _event)
             (when (memq (process-status proc) '(exit signal))
               (funcall fetch-finished proc))))
          ;; The exit event may have been delivered before the sentinel
          ;; existed (prefetch finished between check and attach).  The
          ;; inline path nils --fetch first, so a later sentinel is inert.
          (unless (process-live-p fetch)
            (funcall fetch-finished fetch)))))))

(defun pilish-speak-player--await-and-play (fetch done)
  "Non-streaming adoption: play FETCH's whole buffer once complete."
  (let ((buf (process-get fetch 'pilish-speak-buf)))
    (setq pilish-speak-player--fetch fetch)
    (set-process-sentinel
     fetch
     (lambda (proc _event)
       (when (and (memq (process-status proc) '(exit signal))
                  (eq proc pilish-speak-player--fetch))
         (if (and (eq (process-status proc) 'exit)
                  (zerop (process-exit-status proc)))
             (pilish-speak-player--mpv-play buf done)
           (prog1 (pilish-speak-player--finish
                   done (pilish-speak-player--fetch-error proc))
             (pilish-speak-player--kill-stderr proc))))))))

(defun pilish-speak-player--mpv-play (buf done)
  "Stream fetched audio in BUF into a new mpv process."
  (if (not (buffer-live-p buf))
      (pilish-speak-player--finish done "fetch buffer gone")
    (let ((audio (with-current-buffer buf (buffer-string))))
      (setq pilish-speak-player--player
            (make-process
             :name "pilish-speak-mpv"
             :noquery t
             :coding 'binary
             :connection-type 'pipe
             :command (append
                       (list "mpv" "--really-quiet" "--no-terminal")
                       (when pilish-speak-playback-speed
                         (list (format "--speed=%g"
                                       pilish-speak-playback-speed)))
                       (list "-"))
             :sentinel
             (lambda (proc _event)
               ;; Sentinels fire on start too; exit OR signal (kills)
               ;; complete the entry so the pump always advances.
               (when (and (memq (process-status proc) '(exit signal))
                          (eq proc pilish-speak-player--player))
                 (pilish-speak-player--finish done nil)))))
      (process-send-string pilish-speak-player--player audio)
      (process-send-eof pilish-speak-player--player))))

(defun pilish-speak-player--espeak (text done)
  "Speak TEXT with espeak-ng (single process, same kill story)."
  (setq pilish-speak-player--player
        (make-process
         :name "pilish-speak-espeak"
         :noquery t
         :command (append (list "espeak-ng")
                          pilish-speak-espeak-args (list text))
         :sentinel
         (lambda (_proc _event) (pilish-speak-player--finish done nil)))))

(provide 'pilish-speak-player)
;;; pilish-speak-player.el ends here
