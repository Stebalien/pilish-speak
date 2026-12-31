;;; pilish-speak-player.el --- continuous-stream TTS playback -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Steven Allen
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; No shell pipelines (DESIGN.org 6.2): Emacs owns each process so
;; cancellation is a direct `delete-process' (silence <=100ms) and HTTP
;; errors are reported before corrupt bytes reach the speaker.
;;
;; One mpv process serves a whole burst of speech: each entry appends
;; raw PCM to a single stdin stream padded with silence, instead of
;; starting a new player per sentence.  A self-written WAV header with
;; unknown sizes makes mpv treat the concatenation as one endless
;; track; an idle timer closes it (drained by trailing silence) to
;; release the audio device.  The serial request pump lives in
;; `pilish-speak-speak.el'.

;;; Code:

(require 'cl-lib)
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
Any mpv works: the stream process gets a poisoned
`DBUS_SESSION_BUS_ADDRESS', so neither mpv's built-in media-controls
nor a wrapper-injected MPRIS module (Nixpkgs adds one via argv, which
\\=`--no-config\\=' cannot veto) can reach the session bus."
  :type 'string
  :group 'pilish-speak-player)

(defcustom pilish-speak-playback-speed nil
  "Playback rate multiplier for mpv, or nil for 1.0.
The Qwen3-TTS endpoint rejects a \\=`speed\\=` request field, but mpv can
time-stretch locally without shifting pitch, e.g. 1.3 for a brisker
narration."
  :type '(choice (const :tag "normal" nil) number)
  :group 'pilish-speak-player)

;;;; Output stream constants.

(defconst pilish-speak-player--sample-rate 24000
  "Sample rate of the endpoint's PCM output: 24 kHz mono s16le.")

(defun pilish-speak-player--silence (ms)
  "MS milliseconds of silence as raw s16le mono bytes."
  (make-string (/ (* pilish-speak-player--sample-rate 2 ms) 1000) 0))

;; Device resume clips roughly the first 100ms of a cold stream, and
;; mpv exiting drops whatever the device had not yet played; the pads
;; absorb both.  The gap is prosody, not protection.
(defconst pilish-speak-player--lead-silence-ms 400
  "Silence before the stream's first entry.")
(defconst pilish-speak-player--gap-silence-ms 300
  "Silence between consecutive entries on one stream.")
(defconst pilish-speak-player--tail-silence-ms 500
  "Silence written before a graceful close, so the drain is silent.")
(defconst pilish-speak-player--idle-seconds 45
  "Close the output stream after this much quiet; restarts on demand.")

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

;;;; Output stream state.

(defvar pilish-speak-player--stream nil
  "Live mpv process reading the concatenated PCM stream, or nil.")
(defvar pilish-speak-player--stream-stderr nil
  "Stderr buffer of the stream process.")
(defvar pilish-speak-player--stream-first nil
  "Non-nil while the next entry leads the stream (no gap before it).")
(defvar pilish-speak-player--idle-timer nil
  "Timer closing an idle output stream.")
(defvar pilish-speak-player--fetch nil
  "curl process writing the entry currently being streamed.")
(defvar pilish-speak-player--prepared nil
  "Prefetched audio as (TEXT . BUFFER), or nil.")
(defvar pilish-speak-player--prepare-fetch nil
  "Prefetch curl process.")

(defun pilish-speak-player-available-p ()
  "Non-nil when curl and the player program are installed."
  (and (executable-find "curl")
       (executable-find pilish-speak-player-program)))

(defun pilish-speak-player-stop ()
  "Immediate silence: kill the output stream and any active fetch.
Prefetched audio survives a stop; use `pilish-speak-player-discard'
to drop it."
  (when pilish-speak-player--idle-timer
    (cancel-timer pilish-speak-player--idle-timer)
    (setq pilish-speak-player--idle-timer nil))
  (dolist (p (list pilish-speak-player--fetch pilish-speak-player--stream))
    (when (and p (process-live-p p)) (delete-process p)))
  (setq pilish-speak-player--fetch nil
        pilish-speak-player--stream nil))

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
\\=`no-op while anything fetches' guard meant the sentence that plays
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
      ;; its remaining bytes straight into the output stream.
      (process-put proc 'pilish-speak-text text)
      (process-put proc 'pilish-speak-buf buf)
      (setq pilish-speak-player--prepare-fetch proc)))))

(defun pilish-speak-player-start (text done)
  "Append TEXT's speech to the continuous output stream.
Call DONE as (DONE &optional ERROR) once every byte of TEXT is
written to the stream -- playback runs ahead of DONE, which keeps
the serial request pump decoupled from playback.  Prefetched audio
is adopted when it matches: a finished fetch writes from its
buffer, an in-flight one is followed byte-wise."
  (let ((pf pilish-speak-player--prepare-fetch)
        (prepared pilish-speak-player--prepared))
    (cond
     ((and prepared (string= (car prepared) text) (buffer-live-p (cdr prepared)))
      (let ((buf (cdr prepared)))
        (setq pilish-speak-player--prepared nil)
        (pilish-speak-player--write-entry buf nil done)))
     ((and pf (string= (or (process-get pf 'pilish-speak-text) "") text))
      (setq pilish-speak-player--prepare-fetch nil)
      (pilish-speak-player--write-entry (process-get pf 'pilish-speak-buf)
                                        pf done))
     (t
      (let ((buf (generate-new-buffer " *pilish-speak-fetch*")))
        (pilish-speak-player--write-entry
         buf (pilish-speak-player--start-fetch text buf) done))))))

(defun pilish-speak-player--forget-stream ()
  "Drop references to the (presumably dead) stream process."
  (setq pilish-speak-player--stream nil
        pilish-speak-player--stream-first nil)
  (when (and pilish-speak-player--stream-stderr
             (buffer-live-p pilish-speak-player--stream-stderr))
    (kill-buffer pilish-speak-player--stream-stderr))
  (setq pilish-speak-player--stream-stderr nil))

(defun pilish-speak-player--ensure-stream ()
  "Return the live output stream, starting one with lead padding.
The stream is one mpv reading an endless unknown-length WAV: header
once, then concatenated PCM."
  (when (and pilish-speak-player--stream
             (not (process-live-p pilish-speak-player--stream)))
    (pilish-speak-player--forget-stream))
  (or pilish-speak-player--stream
      (let ((errbuf (generate-new-buffer " *pilish-speak-mpv-stderr*"))
            ;; Poison the session bus for the player: a TTS stream must
            ;; not grab global media keys or show up in the desktop's
            ;; "Now Playing".  This stops distro-injected MPRIS modules
            ;; (e.g. Nixpkgs mpris.so, added via wrapper argv that
            ;; --no-config cannot veto) from ever reaching the bus.
            ;; /dev/null is a deliberately invalid bus address; the D-Bus
            ;; open fails fast and the media module disables itself.
            (process-environment
             (cons "DBUS_SESSION_BUS_ADDRESS=/dev/null"
                   process-environment)))
        (prog1
            (setq pilish-speak-player--stream
                  (make-process
                   :name "pilish-speak-stream"
                   :noquery t
                   :coding 'binary
                   :connection-type 'pipe
                   :stderr errbuf
                   :command (pilish-speak-player--mpv-command)
                   :sentinel
                   (lambda (proc _event)
                     (when (and (memq (process-status proc) '(exit signal))
                                (eq proc pilish-speak-player--stream))
                       ;; A silent stderr on nonzero exit is mpv
                       ;; reacting to the stream being taken away;
                       ;; anything else is worth seeing.
                       (let ((code (ignore-errors
                                     (process-exit-status proc))))
                         (when (and (eq (process-status proc) 'exit)
                                    (not (equal code 0)))
                           (let ((tail (string-trim
                                        (pilish-speak-player--stderr-tail
                                         errbuf 200))))
                             (unless (string-empty-p tail)
                               (display-warning
                                'pilish-speak
                                (format "player exited %s: %s"
                                        code tail))))))
                       (pilish-speak-player--forget-stream)))))
          (setq pilish-speak-player--stream-stderr errbuf
                pilish-speak-player--stream-first t)
          (process-send-string pilish-speak-player--stream
                               pilish-speak-player--wav-header)
          (process-send-string pilish-speak-player--stream
                               (pilish-speak-player--silence
                                pilish-speak-player--lead-silence-ms))))))

(defun pilish-speak-player--close-stream ()
  "Close the stream gracefully: trailing silence, then EOF.
The silence lets the device drain audibly-empty audio instead of
dropping the tail of the last sentence."
  (when pilish-speak-player--idle-timer
    (cancel-timer pilish-speak-player--idle-timer)
    (setq pilish-speak-player--idle-timer nil))
  (when-let* ((proc pilish-speak-player--stream)
              ((process-live-p proc)))
    (ignore-errors
      (process-send-string proc
                           (pilish-speak-player--silence
                            pilish-speak-player--tail-silence-ms))
      (process-send-eof proc))))

(defun pilish-speak-player--arm-idle ()
  "Close the stream if nothing writes to it for a while."
  (when pilish-speak-player--idle-timer
    (cancel-timer pilish-speak-player--idle-timer))
  (setq pilish-speak-player--idle-timer
        (run-with-timer pilish-speak-player--idle-seconds nil
                        (lambda ()
                          (setq pilish-speak-player--idle-timer nil)
                          (unless pilish-speak-player--fetch
                            (pilish-speak-player--close-stream))))))

(defun pilish-speak-player--write-entry (buf fetch done)
  "Write BUF, plus live FETCH's remaining bytes, into the stream.
DONE fires once the entry is fully written or on the first error."
  (if (not (pilish-speak-player--ensure-stream))
      (progn
        (when (buffer-live-p buf) (kill-buffer buf))
        (when fetch (pilish-speak-player--kill-stderr fetch))
        (funcall done "cannot start player"))
    (let ((stream pilish-speak-player--stream)
          (failed nil))
      (cl-flet ((finish (error)
                  (when (buffer-live-p buf) (kill-buffer buf))
                  (when fetch
                    (pilish-speak-player--kill-stderr fetch)
                    (when (eq fetch pilish-speak-player--fetch)
                      (setq pilish-speak-player--fetch nil)))
                  (funcall done error)
                  (pilish-speak-player--arm-idle)))
        ;; Separate this entry from its predecessor on the same stream.
        (if pilish-speak-player--stream-first
            (setq pilish-speak-player--stream-first nil)
          (process-send-string
           stream
           (pilish-speak-player--silence
            pilish-speak-player--gap-silence-ms)))
        ;; Copy out what already arrived, then follow the rest.  A send
        ;; racing the player's death signals; treat it as failure.
        (condition-case nil
            (when (and (buffer-live-p buf) (> (buffer-size buf) 0))
              (process-send-string stream
                                   (with-current-buffer buf (buffer-string))))
          (error (setq failed t)))
        (if (not fetch)
            (finish (and failed "player exited during entry"))
          (setq pilish-speak-player--fetch fetch)
          (set-process-filter
           fetch
           (lambda (_proc data)
             (if (process-live-p stream)
                 (condition-case nil
                     (process-send-string stream data)
                   (error (setq failed t)))
               (setq failed t))))
          (let ((fetch-done
                 (lambda (proc)
                   (cond
                    (failed (finish "player exited during entry"))
                    ((not (eq (process-status proc) 'exit))
                     (finish (pilish-speak-player--fetch-error proc)))
                    ((not (zerop (ignore-errors
                                   (process-exit-status proc))))
                     (finish (pilish-speak-player--fetch-error proc)))
                    ((not (process-live-p stream))
                     (finish "player exited during entry"))
                    (t (finish nil))))))
            (set-process-sentinel
             fetch
             (lambda (proc _event)
               (when (memq (process-status proc) '(exit signal))
                 (funcall fetch-done proc))))
            ;; The exit may predate the sentinel (adoption race): an
            ;; already-dead fetch must not leave DONE unserved.
            (unless (process-live-p fetch)
              (funcall fetch-done fetch))))))))



(defun pilish-speak-player--mpv-command ()
  "mpv argv reading audio from stdin.
No --really-quiet: it suppresses the very messages that explain
early exits; diagnostics go to the stderr buffer instead."
  (append
   (list pilish-speak-player-program
         "--no-config" "--no-terminal")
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
the output stream as corrupt audio bytes."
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

(provide 'pilish-speak-player)
;;; pilish-speak-player.el ends here
