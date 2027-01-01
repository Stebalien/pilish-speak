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
;; track.  mpv starts with silence ahead of the first entry and seeks
;; past it (detection blocks on buffered data; see
;; `pilish-speak-player--start-pad-ms'), and closes when the byte-rate
;; playhead predicts the audio has drained -- releasing the device
;; promptly without ever underrunning.  The serial request pump lives
;; in `pilish-speak-speak.el'.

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

(defcustom pilish-speak-tts-seed 42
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

;; The start seek parks the playhead exactly at the first entry's
;; boundary, so this pad is the device spin-up's entire allowance:
;; 400ms still clipped the first word on a cold mpv.  Mid-stream it
;; doubles as headroom behind a fetch stall.  mpv exiting drops
;; whatever the device had not yet played; the trailing pad absorbs
;; that.  The gap is prosody, not protection.
(defconst pilish-speak-player--lead-silence-ms 1000
  "Silence before the stream's first entry.")
(defconst pilish-speak-player--gap-silence-ms 300
  "Silence between consecutive entries on one stream.")
(defconst pilish-speak-player--tail-silence-ms 500
  "Silence written before a graceful close, so the drain is silent.")

;; mpv runs libavformat format detection before playing, and detection
;; blocks reading `analyzeduration' (5 s of audio) from the front of
;; the stream.  A short entry on a kept-open pipe (a two-second
;; announcement!) never fills that window: mpv sits idle until EOF --
;; measured, 45 s of silence before "I'm back." finally played.  So
;; every stream starts with silence past the detection window, and
;; mpv begins with --force-seekable --start at the pad's end: the pad
;; feeds detection and is skipped the instant it is buffered, leaving
;; mpv parked at the boundary where the first entry's audio starts.
;; The same trick keeps a slow-trickling first entry audible the
;; moment its bytes arrive instead of ~5 s behind them.
(defconst pilish-speak-player--start-pad-ms 6000
  "Leading silence on every stream: fills detection, skipped by seek.
Must exceed libavformat's 5 s analyzeduration window by a margin.")

(defconst pilish-speak-player--close-margin-seconds 1.5
  "Extra time past the predicted audio end before closing the stream.
Covers scheduling slop and the audio output buffer, which runs a
fraction of a second ahead of the clock.")

(defconst pilish-speak-player--startup-lag-ms 1500
  "Delay from spawning mpv to it actually consuming audio.
Format probing (the start pad exists to feed it), the seek, and
opening the output device all happen BEFORE playback's byte clock
starts.  A playhead model anchored at the spawn under-reports what
the stream still owes by this much, and closing on that model
clips the end (observed: the last words vanished).")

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
(defvar pilish-speak-player--stream-bytes 0
  "Audio bytes written to the current stream (not the WAV header).
Playback is exactly 48000 byte/s, so this divided by the rate is the
audio timeline's end; minus elapsed time it is what mpv still owes.")
(defvar pilish-speak-player--stream-start 0.0
  "`float-time' when the current stream process was spawned.")
(defvar pilish-speak-player--close-timer nil
  "Timer closing the stream at its predicted audio end.")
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
  (when pilish-speak-player--close-timer
    (cancel-timer pilish-speak-player--close-timer)
    (setq pilish-speak-player--close-timer nil))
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
        pilish-speak-player--stream-first nil
        pilish-speak-player--stream-bytes 0)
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
        (let ((proc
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
                       (pilish-speak-player--forget-stream))))))
          (setq pilish-speak-player--stream proc
                pilish-speak-player--stream-stderr errbuf
                pilish-speak-player--stream-first t
                pilish-speak-player--stream-start (float-time))
          ;; Header, then the start pad (feeds detection; the seek
          ;; skips it) plus lead (device-resume clip protection,
          ;; played audibly after the seek).  A process that cannot
          ;; take its preamble is no stream at all: kill it and let
          ;; the caller see "cannot start player".
          (if (condition-case nil
                  (let ((pad (pilish-speak-player--silence
                              (+ pilish-speak-player--start-pad-ms
                                 pilish-speak-player--lead-silence-ms))))
                    (process-send-string proc
                                         pilish-speak-player--wav-header)
                    (process-send-string proc pad)
                    (cl-incf pilish-speak-player--stream-bytes
                             (length pad))
                    t)
                (error nil))
              proc
            (when (process-live-p proc) (delete-process proc))
            (pilish-speak-player--forget-stream)
            nil)))))

(defun pilish-speak-player--close-stream ()
  "Close the stream: trailing silence, brief grace, then kill.
EOF was tried and REJECTED (measured): mpv takes stdin EOF as the
end of the stream and exits while its buffer still holds audio --
it dropped seconds of tail in a headless test.  Killing is safe
only once playback has actually finished, and the playhead model
(with its startup lag) is what times that; a stream whose bytes
all played has nothing left to clip."
  (when pilish-speak-player--close-timer
    (cancel-timer pilish-speak-player--close-timer)
    (setq pilish-speak-player--close-timer nil))
  (when-let* ((proc pilish-speak-player--stream)
              ((process-live-p proc)))
    (when (> pilish-speak-player--stream-bytes 0)
      (ignore-errors
        (process-send-string proc
                             (pilish-speak-player--silence
                              pilish-speak-player--tail-silence-ms))))
    (sleep-for 0.2)
    (delete-process proc)))

(defun pilish-speak-player--playhead-margin ()
  "Seconds of written audio the stream still owes the listener.
PCM is exactly 48000 byte/s, so bytes written convert mechanically
into the audio timeline.  mpv skips the start pad instantly (seek),
then plays in real time from a point `pilish-speak-player--startup-lag-ms'
after the spawn: bytes written during that lag have not been
consumed, so the lag is owed like any other byte."
  (- (/ (float pilish-speak-player--stream-bytes)
        (* 2.0 pilish-speak-player--sample-rate))
     (/ (float pilish-speak-player--start-pad-ms) 1000.0)
     (/ (float pilish-speak-player--startup-lag-ms) 1000.0)
     (- (float-time) pilish-speak-player--stream-start)))

(defun pilish-speak-player--arm-close ()
  "Close the stream shortly after its audio is predicted to end.
A fixed idle timer is wrong in both directions: long enough to
strand a short entry behind libavformat's EOF-flush of format
detection (observed: 45 s of silence before a two-second
announcement), short enough to cut off a prefetched minute of
reply.  Closing at the playhead releases the audio device within
~2 s of the last word.

The timer re-checks the playhead when it fires, because a live
fetch keeps writing after arming; close fires even against a
stalled fetch -- bytes that stopped flowing for longer than the
buffered silence never resume cleanly (mpv does not reliably
restart after an underrun), and the pump's error recovery handles
the failed entry."
  (when pilish-speak-player--close-timer
    (cancel-timer pilish-speak-player--close-timer))
  (let ((stream pilish-speak-player--stream))
    (setq pilish-speak-player--close-timer
          (run-with-timer
           (max 0.5 (+ (pilish-speak-player--playhead-margin)
                       pilish-speak-player--close-margin-seconds))
           nil
           (lambda ()
             (setq pilish-speak-player--close-timer nil)
             (when (eq stream pilish-speak-player--stream)
               (if (plusp (pilish-speak-player--playhead-margin))
                   (pilish-speak-player--arm-close)
                 (pilish-speak-player--close-stream))))))))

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
                  (pilish-speak-player--arm-close)))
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
              (let ((data (with-current-buffer buf (buffer-string))))
                (process-send-string stream data)
                (cl-incf pilish-speak-player--stream-bytes (length data))))
          (error (setq failed t)))
        (if (not fetch)
            (finish (and failed "player exited during entry"))
          (setq pilish-speak-player--fetch fetch)
          (set-process-filter
           fetch
           (lambda (_proc data)
             (if (process-live-p stream)
                 (condition-case nil
                     (progn
                       (process-send-string stream data)
                       (cl-incf pilish-speak-player--stream-bytes
                                (length data)))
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
  ;; --no-terminal is required (stdin carries audio, not keystrokes)
  ;; but it silences mpv's log entirely; --log-file=/dev/stderr opens
  ;; the very pipe the stderr buffer reads, restoring diagnostics.
  ;; The --start seek is what makes the leading pad inaudible: mpv
  ;; buffers and skips it (forward-seek by discard, hence
  ;; --force-seekable) and waits at the boundary where audio begins.
  (append
   (list pilish-speak-player-program
         "--no-config" "--no-terminal" "--log-file=/dev/stderr"
         "--force-seekable=yes"
         (format "--start=%.3f"
                 (/ (float pilish-speak-player--start-pad-ms) 1000.0)))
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
