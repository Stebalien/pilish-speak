;;; pilish-speak-player.el --- fetch-then-play TTS backends -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Steven Allen
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; No shell pipelines (DESIGN.org 6.2): Emacs owns each process so
;; cancellation is a direct `delete-process' (silence <=100ms) and HTTP
;; errors are reported before the player dies on corrupt input.  Serial
;; pump lives in `pilish-speak-speak.el'; this module plays exactly one
;; entry at a time.

;;; Code:

(require 'json)

(defgroup pilish-speak-player nil
  "Playback backends for pilish-speak."
  :group 'pilish-speak)

(defcustom pilish-speak-provider-url "http://localhost:8000/v1"
  "OpenAI-compatible inference server, e.g. llama-swap or gufo.
Endpoints are derived by appending to this URL: `audio/speech' for
TTS, `chat/completions' for read-aloud rewriting.  Set to the
server's root, not a full endpoint path."
  :type 'string :group 'pilish-speak-player)

(defun pilish-speak-provider-endpoint (path)
  "Append PATH to `pilish-speak-provider-url' with one slash between."
  (concat (file-name-as-directory pilish-speak-provider-url) path))

(defcustom pilish-speak-tts-model "qwen3-tts"
  "Model id for the speech endpoint.
llama-swap routes on this; see `pilish-speak-voice' for speakers."
  :type 'string :group 'pilish-speak-player)

(defcustom pilish-speak-voice "ryan"
  "Speaker for the speech endpoint.
Qwen3-TTS CustomVoice speakers are baked into the checkpoint; the
server rejects requests without a valid voice."
  :type 'string :group 'pilish-speak-player)

(defcustom pilish-speak-tts-seed nil
  "Fixed generation seed for the speech endpoint, or nil to vary.
The endpoint honors the seed (verified: same seed, same bytes), so a
fixed value makes prosody consistent across sentences."
  :type '(choice (const :tag "random per request" nil) natural)
  :group 'pilish-speak-player)

(defcustom pilish-speak-player-program "mpv"
  "Player program invoked by the default backend.
Distro wrappers may inject scripts (Nixpkgs adds mpris and modernz
via argv, which \=`--no-config\=' cannot veto).  Point this at a
script-free build -- e.g. Nix's \=`mpv-unwrapped' -- to keep the
player off D-Bus.  Requires mpv 0.42+ for \=`--no-media-controls'."
  :type 'string
  :group 'pilish-speak-player)

(defcustom pilish-speak-playback-speed nil
  "Playback rate multiplier for mpv, or nil for 1.0.
The Qwen3-TTS endpoint rejects a \=`speed\=` request field, but mpv can
time-stretch locally without shifting pitch, e.g. 1.3 for a brisker
narration."
  :type '(choice (const :tag "normal" nil) number)
  :group 'pilish-speak-player)

(defvar pilish-speak-player--fetch nil "Fetching curl process.")
(defvar pilish-speak-player--player nil "Playing mpv process.")
(defvar pilish-speak-player--prepared nil
  "Prefetched audio as (TEXT . BUFFER), or nil.")
(defvar pilish-speak-player--prepare-fetch nil
  "Prefetch curl process.")

(defun pilish-speak-player-available-p ()
  "Non-nil when curl and mpv are installed."
  (and (executable-find "curl")
       (executable-find pilish-speak-player-program)))

(defun pilish-speak-player-stop ()
  "Kill any fetch/player process: immediate silence.
Prefetched audio survives a stop; use `pilish-speak-player-discard'
to drop it."
  (dolist (p (list pilish-speak-player--fetch pilish-speak-player--player))
    (when (and p (process-live-p p)) (delete-process p)))
  (setq pilish-speak-player--fetch nil
        pilish-speak-player--player nil))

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
Keeps the ready buffer or in-flight fetch when it is for TEXT;
anything else is stale for a FIFO queue and gets replaced.  The old
\`no-op while anything fetches' guard meant the sentence that plays
NEXT never got prefetched once any other fetch was in flight."
  (cond
   ((and pilish-speak-player--prepared
         (string= (car pilish-speak-player--prepared) text))
    nil)
   ((and pilish-speak-player--prepare-fetch
         (string= (or (process-get pilish-speak-player--prepare-fetch
                                    'pilish-speak-text)
                      "")
                  text))
    nil)
   (t
    (pilish-speak-player-discard)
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
      (setq pilish-speak-player--prepare-fetch proc)))))

(defun pilish-speak-player-start (text done)
  "Play TEXT; call DONE with nil on success, non-nil error string.
DONE is always called exactly once unless playback was stopped.
Uses prefetched results when they match: a finished fetch plays
from its buffer, an in-flight one is adopted and piped live."
  (let ((pf pilish-speak-player--prepare-fetch))
    (cond
     ((and pilish-speak-player--prepared
           (string= (car pilish-speak-player--prepared) text)
           (buffer-live-p (cdr pilish-speak-player--prepared)))
      (let ((buf (cdr (prog1 pilish-speak-player--prepared
                        (setq pilish-speak-player--prepared nil)))))
        (pilish-speak-player--play-from buf nil done)))
     ((and pf (string= (process-get pf 'pilish-speak-text) text))
      (setq pilish-speak-player--prepare-fetch nil)
      (pilish-speak-player--play-from
       (process-get pf 'pilish-speak-buf) pf done))
     (t (pilish-speak-player--mpv text done)))))

(defun pilish-speak-player--finish (done error)
  "Run DONE with ERROR unless DONE is nil; clear process refs."
  (setq pilish-speak-player--fetch nil
        pilish-speak-player--player nil)
  (when done (funcall done error)))

(defconst pilish-speak-player--wav-header
  ;; 44-byte RIFF/WAVE header, both size fields 0xFFFFFFFF: streamed
  ;; data whose length mpv must not rely on.  Fields (little-endian):
  ;; "RIFF" <size> "WAVE" "fmt " 16, PCM(1), mono(1), 24000 Hz,
  ;; 48000 byte/s, align 2, 16 bit, "data" <size>.  Matches the
  ;; endpoint's PCM output format.
  (unibyte-string
   82 73 70 70                            ; RIFF, size = unknown
   255 255 255 255
   87 65 86 69                            ; WAVE
   102 109 116 32                         ; "fmt "
   16 0 0 0                               ; fmt chunk length
   1 0                                    ; PCM
   1 0                                    ; mono
   192 93 0 0                             ; 24000 Hz
   128 187 0 0                            ; 48000 byte/s
   2 0                                    ; block align
   16 0                                   ; 16-bit
   100 97 116 97                          ; "data"
   255 255 255 255)                       ; data length = unknown
  "WAV header the player writes before PCM audio bytes.")

(defun pilish-speak-player--mpv-command ()
  "mpv argv reading audio from stdin.
No --really-quiet: it suppresses the very messages that explain
early exits; diagnostics go to the stderr buffer instead."
  (append
   (list pilish-speak-player-program
         "--no-config" "--no-terminal"
         ;; 0.42's built-in media-controls registers on D-Bus per
         ;; process; the TTS player must not brand the session bus.
         "--no-media-controls")
   (when pilish-speak-playback-speed
     (list (format "--speed=%g" pilish-speak-playback-speed)))
   (list "-")))

(defun pilish-speak-player--curl-command (text)
  "curl argv requesting TEXT as speech from the endpoint."
  (list "curl" "--silent" "--show-error" "--fail"
        "--max-time" "120"
        (pilish-speak-provider-endpoint "audio/speech")
        "--header" "Content-Type: application/json"
        "--data"
        (json-encode
         (append
          `((model . ,(or pilish-speak-tts-model "tts-1"))
            (input . ,text)
            (voice . ,(or pilish-speak-voice "default"))
            ;; PCM is the endpoint's only real streaming format; wav
            ;; responses are generated-then-sent (TTFB ~9.5s).  The
            ;; player wraps PCM in its own header (mpv 0.40+ dropped
            ;; rawaudio demuxer options).
            (response_format . "pcm")
            (stream_format . "audio"))
          (when pilish-speak-tts-seed
            (list (cons 'seed pilish-speak-tts-seed)))))))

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

(defun pilish-speak-player--stderr-tail (buf n)
  "Last N chars of stderr buffer BUF, or empty string."
  (if (buffer-live-p buf)
      (with-current-buffer buf
        (buffer-substring-no-properties
         (max (point-min) (- (point-max) n)) (point-max)))
    ""))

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
  "Fetch TEXT's audio and stream it into mpv as bytes arrive."
  (let ((buf (generate-new-buffer " *pilish-speak-fetch*")))
    (pilish-speak-player--play-from
     buf (pilish-speak-player--start-fetch text buf) done)))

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
    (let* ((errbuf (generate-new-buffer " *pilish-speak-mpv-stderr*"))
           (mpv (make-process
                :name "pilish-speak-mpv"
                :noquery t
                :coding 'binary
                :connection-type 'pipe
                :stderr errbuf
                :command (pilish-speak-player--mpv-command)
                :sentinel
                (lambda (proc _event)
                  (when (and (memq (process-status proc) '(exit signal))
                             (eq proc pilish-speak-player--player))
                    (setq pilish-speak-player--player nil)
                    (when (and fetch (process-live-p fetch))
                      (delete-process fetch))
                    (setq pilish-speak-player--fetch nil)
                    (let ((code (ignore-errors (process-exit-status proc))))
                      (pilish-speak-player--finish
                       done
                       (if (and (eq (process-status proc) 'exit)
                                (equal code 0))
                           nil
                         (format "mpv %s: %s"
                                 (if (eq (process-status proc) 'exit)
                                     (format "exit %s" code)
                                   "killed")
                                 (pilish-speak-player--stderr-tail
                                  errbuf 160)))))
                    (when (buffer-live-p errbuf)
                      (kill-buffer errbuf)))))))
      (setq pilish-speak-player--player mpv)
      ;; PCM from the endpoint needs a container mpv can demux.
      (process-send-string mpv pilish-speak-player--wav-header)
      (when (> (buffer-size buf) 0)
        (process-send-string mpv (with-current-buffer buf
                                   (buffer-string))))
      (if (not fetch)
          (progn
            (process-send-eof mpv)
            ;; BUF's bytes are fully copied into the pipe; nothing else
            ;; owns it once adoption consumed the prepared cons.
            (when (buffer-live-p buf) (kill-buffer buf)))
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
                   (pilish-speak-player--kill-stderr proc)
                   (when (buffer-live-p buf) (kill-buffer buf))))))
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


(provide 'pilish-speak-player)
;;; pilish-speak-player.el ends here
