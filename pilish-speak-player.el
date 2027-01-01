;;; pilish-speak-player.el --- resident-mpv TTS playback -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Steven Allen
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; No shell pipelines into mpv (DESIGN.org 6.2): Emacs owns each
;; process so cancellation is a direct `delete-process' (silence
;; <=100ms) and HTTP errors are reported before corrupt bytes reach
;; the speaker.
;;
;; One RESIDENT mpv serves every burst: `--idle` plus an IPC socket,
;; fed through a per-burst FIFO (writer: an exec'd `cat').  Measured
;; on PipeWire: an idle mpv holds no audio stream at all, so the
;; device is free between bursts and there is nothing to kill; mpv
;; quits after an idle spell and respawns transparently.  Each burst
;; streams like the old stdin design -- WAV header, start pad,
;; entries padded with silence -- but format detection and drain are
;; handled by mpv itself: the pad feeds detection, an IPC
;; `playback-time' set skips it, and closing the FIFO writer EOFs the
;; stream, after which mpv plays everything it buffered (measured).
;; The serial request pump lives in `pilish-speak-speak.el'.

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

(defcustom pilish-speak-tts-model "qwen3-tts-base"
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
Any mpv works: the player process gets a poisoned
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

(defcustom pilish-speak-mpv-idle-quit 30
  "Seconds of burst-free silence before the resident mpv quits.
Idle mpv holds no audio device (measured on PipeWire), so this is
pure tidiness: it ends the process (and its socket, scripts, and
memory) when speaking goes out of use.  The next burst respawns it,
hidden behind the first fetch's latency."
  :type 'number
  :group 'pilish-speak-player)

(defcustom pilish-speak-player-debug nil
  "Log player lifecycle events to the echo area.
Covers mpv spawn/quit, burst load/seek/end, and lost audio."
  :type 'boolean
  :group 'pilish-speak)

(defun pilish-speak-player--log (&rest args)
  "Echo ARGS when `pilish-speak-player-debug'."
  (when pilish-speak-player-debug
    (apply #'message (concat "pilish-speak-player: " (car args))
           (cdr args))))


;;;; Audio format and padding.

(defconst pilish-speak-player--sample-rate 24000
  "Sample rate of the endpoint's PCM output: 24 kHz mono s16le.")

(defun pilish-speak-player--silence (ms)
  "MS milliseconds of silence as raw s16le mono bytes."
  (make-string (/ (* pilish-speak-player--sample-rate 2 ms) 1000) 0))

;; mpv starts consuming at the seek target the moment the burst loads;
;; this pad is the device spin-up's allowance -- 400ms clipped the
;; first word on a cold start.  Mid-burst it doubles as headroom
;; behind a fetch stall.  The gap is prosody, not protection.
(defconst pilish-speak-player--lead-silence-ms 1000
  "Silence between the seek target and the burst's first entry.")
(defconst pilish-speak-player--gap-silence-ms 300
  "Silence between consecutive entries on one burst.")
(defconst pilish-speak-player--tail-silence-ms 500
  "Silence written before ending a burst, so the drain is silent.")

;; libavformat detection blocks reading `analyzeduration' (5 s of
;; audio) from the front of a stream: a short burst on a pipe sat
;; until EOF -- measured, 45 s of silence before a two-second
;; announcement.  Every burst therefore leads with silence past the
;; window, and an IPC `playback-time' set (with --force-seekable; a
;; FIFO is not seekable) skips it.  Unlike the old --start flag, the
;; set must wait for the file to load, which
;; `pilish-speak-player--await-burst' does by polling.
(defconst pilish-speak-player--start-pad-ms 6000
  "Leading silence on every burst: fills detection, skipped by seek.
Must exceed libavformat's 5 s analyzeduration window by a margin.")

(defconst pilish-speak-player--close-margin-seconds 2.0
  "Grace after the predicted audio end before ending the burst.
The prediction only schedules the EOF -- mpv plays whatever it has
buffered past a closed writer (measured) -- so being wrong by a
second neither clips nor strands: it merely holds the idle player
marginally longer.  The margin exists so a late-arriving entry can
still join a live burst.")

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
  "WAV header written at the head of every burst FIFO.")

;;;; Player, IPC, and burst state.

(defvar pilish-speak-player--mpv nil
  "Resident mpv process, or nil.")
(defvar pilish-speak-player--mpv-stderr nil
  "Stderr buffer of the resident mpv.")
(defvar pilish-speak-player--mpv-quit-timer nil
  "Timer quitting an idle resident mpv.")
(defvar pilish-speak-player--sock nil
  "IPC socket process to the resident mpv, or nil.")
(defvar pilish-speak-player--ipc-tail ""
  "Partial IPC line, awaiting its newline.")
(defvar pilish-speak-player--ipc-pending nil
  "FIFO of one-shot callbacks receiving mpv reply lines.
mpv answers every command in order, so a queue is enough matching.")
(defvar pilish-speak-player--burst nil
  "Writer process (an exec'd `cat') piping into the burst FIFO.")
(defvar pilish-speak-player--fifo nil
  "Path of the live burst FIFO, or nil.")
(defvar pilish-speak-player--burst-count 0
  "Counter giving each burst FIFO a fresh name.")
(defvar pilish-speak-player--burst-first t
  "Non-nil while the next entry leads the burst (no gap before it).")
(defvar pilish-speak-player--burst-bytes 0
  "Audio bytes written to the current burst (not the WAV header).
Used only to PREDICT the audio end for scheduling the burst close;
correctness no longer depends on the prediction (mpv drains what it
buffered before closing).")
(defvar pilish-speak-player--load-timer nil
  "Timer awaiting mpv startup, then burst load, then the seek.")
(defvar pilish-speak-player--seek-done nil
  "Non-nil once the seek past the start pad has been issued.")
(defvar pilish-speak-player--close-timer nil
  "Timer ending the burst at its predicted audio end.")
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

(defun pilish-speak-player--socket-path ()
  "Unix socket path of the resident mpv's IPC server."
  (expand-file-name (format "pilish-speak-mpv-%d.sock" (emacs-pid))
                    (or (getenv "XDG_RUNTIME_DIR")
                        temporary-file-directory)))

;;;; Public API (used by pilish-speak-speak.el).

(defun pilish-speak-player-stop ()
  "Immediate silence: abandon the burst and kill any active fetch.
Prefetched audio survives a stop; use `pilish-speak-player-discard'
to drop it.  mpv itself stays resident (idle, device released)."
  (dolist (timer (list pilish-speak-player--close-timer
                       pilish-speak-player--load-timer))
    (when timer (cancel-timer timer)))
  (setq pilish-speak-player--close-timer nil
        pilish-speak-player--load-timer nil)
  (pilish-speak-player--ipc-send '("stop"))
  (when (and pilish-speak-player--fetch
             (process-live-p pilish-speak-player--fetch))
    (delete-process pilish-speak-player--fetch))
  (setq pilish-speak-player--fetch nil)
  (pilish-speak-player--kill-writer))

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
      ;; its remaining bytes straight into the burst.
      (process-put proc 'pilish-speak-text text)
      (process-put proc 'pilish-speak-buf buf)
      (setq pilish-speak-player--prepare-fetch proc)))))

(defun pilish-speak-player-start (text done)
  "Append TEXT's speech to the current burst.
Call DONE as (DONE &optional ERROR) once every byte of TEXT is
written to the burst -- playback runs ahead of DONE, which keeps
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

;;;; mpv lifecycle.

(defun pilish-speak-player--mpv-command ()
  "Resident mpv argv: idle at startup, IPC-addressable, mute to UI.
No --really-quiet: it suppresses the very messages that explain
exits; --no-terminal silences the log, and --log-file=/dev/stderr
reopens it into the stderr buffer."
  (append
   (list pilish-speak-player-program
         "--no-config" "--no-terminal" "--log-file=/dev/stderr"
         "--idle=yes" "--force-seekable=yes"
         "--input-default-bindings=no"
         (concat "--input-ipc-server="
                 (pilish-speak-player--socket-path)))
   (when pilish-speak-playback-speed
     (list (format "--speed=%g" pilish-speak-playback-speed)))))

(defun pilish-speak-player--ensure-mpv ()
  "Return the resident mpv, starting it when absent or dead.
An idle mpv holds no audio stream (measured on PipeWire: no
Stream/Output/Audio node while idle), so residency costs nothing
between bursts and spares every next burst its spawn latency."
  (when (and pilish-speak-player--mpv
             (not (process-live-p pilish-speak-player--mpv)))
    (pilish-speak-player--forget-mpv))
  (when pilish-speak-player--mpv-quit-timer
    (cancel-timer pilish-speak-player--mpv-quit-timer)
    (setq pilish-speak-player--mpv-quit-timer nil))
  (or pilish-speak-player--mpv
      (let ((errbuf (generate-new-buffer " *pilish-speak-mpv-stderr*"))
            ;; Poison the session bus: a TTS player must not grab
            ;; global media keys or appear in "Now Playing".  This is
            ;; what stops distro-injected MPRIS modules (Nixpkgs adds
            ;; mpris.so via wrapper argv that --no-config cannot
            ;; veto): the bus open fails fast and the module disables
            ;; itself.
            (process-environment
             (cons "DBUS_SESSION_BUS_ADDRESS=/dev/null"
                   process-environment))
            (sock (pilish-speak-player--socket-path)))
        ;; A stale socket from a crashed mpv would block the bind.
        (ignore-errors (delete-file sock))
        (let ((proc
               (make-process
                :name "pilish-speak-mpv"
                :noquery t
                :connection-type 'pipe
                :stderr errbuf
                :command (pilish-speak-player--mpv-command)
                :sentinel
                (lambda (proc _event)
                  (when (and (memq (process-status proc) '(exit signal))
                             (eq proc pilish-speak-player--mpv))
                    ;; A silent stderr on nonzero exit is mpv
                    ;; reacting to its world being taken away
                    ;; (stop/quit); anything else is worth seeing.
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
                    (pilish-speak-player--forget-burst)
                    (pilish-speak-player--forget-mpv))))))
          (setq pilish-speak-player--mpv proc
                pilish-speak-player--mpv-stderr errbuf)
          (pilish-speak-player--log "mpv spawned pid=%s" (process-id proc))))
  pilish-speak-player--mpv))

(defun pilish-speak-player--forget-mpv ()
  "Drop references to the (presumably dead) resident mpv."
  (setq pilish-speak-player--mpv nil)
  (when (and pilish-speak-player--mpv-stderr
             (buffer-live-p pilish-speak-player--mpv-stderr))
    (kill-buffer pilish-speak-player--mpv-stderr))
  (setq pilish-speak-player--mpv-stderr nil)
  (when pilish-speak-player--mpv-quit-timer
    (cancel-timer pilish-speak-player--mpv-quit-timer)
    (setq pilish-speak-player--mpv-quit-timer nil))
  (when (and pilish-speak-player--sock
             (process-live-p pilish-speak-player--sock))
    (delete-process pilish-speak-player--sock))
  (setq pilish-speak-player--sock nil
        pilish-speak-player--ipc-tail ""
        pilish-speak-player--ipc-pending nil))

(defun pilish-speak-player--schedule-mpv-quit ()
  "Quit the resident mpv unless a burst starts first."
  (when pilish-speak-player--mpv-quit-timer
    (cancel-timer pilish-speak-player--mpv-quit-timer))
  (when (and (> pilish-speak-mpv-idle-quit 0) pilish-speak-player--mpv)
    (let ((mpv pilish-speak-player--mpv))
      (setq pilish-speak-player--mpv-quit-timer
            (run-with-timer pilish-speak-mpv-idle-quit nil
                            (lambda ()
                              (setq pilish-speak-player--mpv-quit-timer nil)
                              (when (and (eq mpv pilish-speak-player--mpv)
                                         (not pilish-speak-player--burst))
                                (pilish-speak-player--ipc-send '("quit"))
                                ;; If mpv ignores quit, pull the plug;
                                ;; it owes us nothing by now (the
                                ;; burst ended by prediction + margin
                                ;; + drain).
                                (run-with-timer
                                 5 nil
                                 (lambda ()
                                   (when (eq mpv pilish-speak-player--mpv)
                                     (delete-process mpv)))))))))))

;;;; IPC.

(defun pilish-speak-player--ipc-ensure ()
  "Return a connected IPC socket to the resident mpv, or nil.
Connection is lazy and retrying: mpv creates its socket a moment
after spawn, and a dead socket is reconnected on next use."
  (cond
   ((and pilish-speak-player--sock
         (process-live-p pilish-speak-player--sock))
    pilish-speak-player--sock)
   ((or (null pilish-speak-player--mpv)
        (not (process-live-p pilish-speak-player--mpv)))
    nil)
   (t
    (setq pilish-speak-player--ipc-tail "")
    (setq pilish-speak-player--sock
          (ignore-errors
            (make-network-process
             :name "pilish-speak-ipc"
             :noquery t
             :family 'local
             :service (pilish-speak-player--socket-path)
             :coding 'no-conversion
             :filter #'pilish-speak-player--ipc-filter
             :sentinel
             (lambda (proc _event)
               (when (and (eq proc pilish-speak-player--sock)
                          (memq (process-status proc) '(exit signal closed)))
                 (setq pilish-speak-player--sock nil
                       pilish-speak-player--ipc-tail ""))))))
    pilish-speak-player--sock)))

(defun pilish-speak-player--ipc-filter (_proc text)
  "Dispatch complete IPC lines from TEXT to pending callbacks.
mpv answers every command with exactly one line, in order, so a
callback queue matches replies to requests; a line that fails to
parse still consumes a callback (better a nil than a desync)."
  (setq pilish-speak-player--ipc-tail
        (concat pilish-speak-player--ipc-tail text))
  (let (end)
    (while (setq end (string-search "\n" pilish-speak-player--ipc-tail))
      (let* ((line (substring pilish-speak-player--ipc-tail 0 end))
             (parsed (ignore-errors (json-read-from-string line))))
        (setq pilish-speak-player--ipc-tail
              (substring pilish-speak-player--ipc-tail (1+ end)))
        (let ((cb (pop pilish-speak-player--ipc-pending)))
          (when cb
            (ignore-errors (funcall cb parsed))))))))

(defun pilish-speak-player--ipc-reply-field (parsed field)
  "Value of FIELD (a symbol) in IPC reply PARSED, or nil."
  (when (and (consp parsed) (not (vectorp parsed)))
    (cdr (assq field parsed))))

(defun pilish-speak-player--ipc-send (command &optional callback)
  "Send one mpv COMMAND (list of strings); CALLBACK gets the reply.
Fire-and-forget when CALLBACK is nil.  Returns nil (and drops
CALLBACK) when no socket is currently connectable -- callers that
cannot afford a lost command poll through
`pilish-speak-player--await-burst' instead."
  (when-let* ((proc (pilish-speak-player--ipc-ensure)))
    ;; Every command gets a queue slot, callback or not: mpv replies
    ;; to ALL of them, and a reply without its slot would deliver a
    ;; reply to the wrong waiter.
    (setq pilish-speak-player--ipc-pending
          (nconc pilish-speak-player--ipc-pending (list callback)))
    (condition-case nil
        (progn
          (process-send-string
           proc
           (concat (json-encode `((command . ,(vconcat command)))) "\n"))
          t)
      (error
       ;; Nothing was sent, so nothing will reply: drop our slot.
       (setq pilish-speak-player--ipc-pending
             (nbutlast pilish-speak-player--ipc-pending))
       nil))))

;;;; Bursts.

(defun pilish-speak-player--kill-writer ()
  "Kill the burst writer (EOFing the FIFO for mpv) and clean up."
  (when (and pilish-speak-player--burst
             (process-live-p pilish-speak-player--burst))
    (delete-process pilish-speak-player--burst))
  (pilish-speak-player--forget-burst))

(defun pilish-speak-player--forget-burst ()
  "Drop references to the (presumably finished) burst."
  (setq pilish-speak-player--burst nil
        pilish-speak-player--burst-first t
        pilish-speak-player--burst-bytes 0
        pilish-speak-player--seek-done nil)
  (when pilish-speak-player--load-timer
    (cancel-timer pilish-speak-player--load-timer)
    (setq pilish-speak-player--load-timer nil))
  (when (and pilish-speak-player--fifo
             (file-exists-p pilish-speak-player--fifo))
    (ignore-errors (delete-file pilish-speak-player--fifo)))
  (setq pilish-speak-player--fifo nil))

(defun pilish-speak-player--ensure-burst ()
  "Return the live burst writer, starting a burst when idle.
A burst is one FIFO mpv loads as a file: the writer is `cat'
EXECed (so `delete-process' kills cat directly -- no shell to
orphan it) with its stdout on the FIFO.  Opening the FIFO write
end blocks until mpv opens the read end, and mpv's load does the
same until a writer exists: they rendezvous, no timing logic
needed.  Bytes written before either end connects queue in Emacs
process buffers as usual.

A late entry finding the burst pending close joins the live one
instead -- the close margin exists precisely to allow this."
  (when (and pilish-speak-player--burst
             (not (process-live-p pilish-speak-player--burst)))
    (pilish-speak-player--forget-burst))
  (when pilish-speak-player--close-timer
    (cancel-timer pilish-speak-player--close-timer)
    (setq pilish-speak-player--close-timer nil))
  (or pilish-speak-player--burst
      (when (pilish-speak-player--ensure-mpv)
        (let ((fifo (expand-file-name
                     (format "pilish-speak-%d-%d.pcm"
                             (emacs-pid)
                             (cl-incf pilish-speak-player--burst-count))
                     temporary-file-directory)))
          (ignore-errors (delete-file fifo))
          (unless (zerop (ignore-errors
                           (call-process "mkfifo" nil nil nil fifo)))
            (display-warning 'pilish-speak
                             (format "cannot create burst FIFO %s" fifo))
            (setq fifo nil))
          (when fifo
          (let* ((errbuf (generate-new-buffer " *pilish-speak-writer-err*"))
                 (proc
                  (make-process
                   :name "pilish-speak-writer"
                   :noquery t
                   :coding 'binary
                   :connection-type 'pipe
                   :stderr errbuf
                   :command (list shell-file-name "-c"
                                  (format "exec cat > %s"
                                          (shell-quote-argument fifo)))
                   :sentinel
                   (lambda (proc _event)
                     (when (and (memq (process-status proc) '(exit signal))
                                (eq proc pilish-speak-player--burst))
                       ;; Writer death IS burst end (its EOF drains
                       ;; mpv to idle).  Unexpected early death --
                       ;; cat cannot open its output -- is worth a
                       ;; look.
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
                                (format "burst writer exited %s: %s"
                                        code tail))))))
                       (kill-buffer errbuf)
                       (pilish-speak-player--forget-burst)
                       (pilish-speak-player--schedule-mpv-quit))))))
            (setq pilish-speak-player--burst proc
                  pilish-speak-player--fifo fifo
                  pilish-speak-player--burst-first t
                  pilish-speak-player--burst-bytes 0
                  pilish-speak-player--seek-done nil)
            ;; Schedule the loadfile/seek handshake BEFORE the first
            ;; write.  A process-send-string that outruns its reader
            ;; blocks -- pumping timers -- and the timer issuing
            ;; loadfile is what creates the reader; writing the
            ;; preamble first would block until the await gave up.
            (pilish-speak-player--await-burst proc)
            ;; Preamble: WAV header, detection pad, audible lead.
            (condition-case nil
                (progn
                  (process-send-string proc pilish-speak-player--wav-header)
                  (process-send-string
                   proc
                   (pilish-speak-player--silence
                    (+ pilish-speak-player--start-pad-ms
                       pilish-speak-player--lead-silence-ms)))
                  (cl-incf pilish-speak-player--burst-bytes
                           (+ 44 (* 2 (/ (+ pilish-speak-player--start-pad-ms
                                            pilish-speak-player--lead-silence-ms)
                                         1000)
                                    pilish-speak-player--sample-rate)))
                  proc)
              (error
               (when (process-live-p proc) (delete-process proc))
               (pilish-speak-player--forget-burst)
               nil))))))))

(defun pilish-speak-player--await-burst (writer)
  "Drive burst startup: connect IPC, load the FIFO, skip the pad.
Polls every 100ms because both mpv's socket and its file-loaded
state appear asynchronously; the seek itself is a single
`playback-time' set.  Bytes already written wait in buffers, so
nothing is lost while this runs -- it only decides when they start
sounding."
  (let ((deadline (+ (float-time) 10.0))
        (loaded nil))
    (letrec ((step (lambda ()
      (setq pilish-speak-player--load-timer nil)
      (cond
       ;; Burst gone (or replaced) while waiting: done.
       ((not (eq writer pilish-speak-player--burst))
        nil)
       ((> (float-time) deadline)
        (display-warning
         'pilish-speak "player never accepted the burst; audio was lost")
        (pilish-speak-player--log "burst never accepted; %s bytes lost" pilish-speak-player--burst-bytes)
        (pilish-speak-player--kill-writer))
       ((not loaded)
        ;; Wait for mpv to leave idle (it opens the FIFO, releasing
        ;; the blocked writer, when the loadfile below starts).  A
        ;; failed send reschedules directly: the reply callback is
        ;; this chain's heartbeat and must never be lost.
        (let* ((reschedule
                (lambda ()
                  (setq pilish-speak-player--load-timer
                        (run-with-timer 0.1 nil step))))
               (reply-cb
                (lambda (reply)
                  (when (eq writer pilish-speak-player--burst)
                    (if (eq t (pilish-speak-player--ipc-reply-field
                               reply 'data))
                        (pilish-speak-player--ipc-send
                         (list "loadfile" pilish-speak-player--fifo))
                      (pilish-speak-player--log "loadfile %s" pilish-speak-player--fifo)
                      (setq loaded t))
                    (funcall reschedule)))))
          (unless (pilish-speak-player--ipc-send
                   '("get_property" "idle-active") reply-cb)
            (setq pilish-speak-player--load-timer
                  (run-with-timer 0.2 nil step)))))
       ((not pilish-speak-player--seek-done)
        ;; Skip the detection pad.  Bytes may or may not be buffered
        ;; yet; --force-seekable makes the skip work either way
        ;; (forward seek by discard).
        (when (pilish-speak-player--ipc-send
               (list "set_property" "playback-time"
                     (/ (float pilish-speak-player--start-pad-ms) 1000.0)))
          (setq pilish-speak-player--seek-done t))
          (pilish-speak-player--log "seek past %sms pad" pilish-speak-player--start-pad-ms)
        (setq pilish-speak-player--load-timer
              (run-with-timer 0.1 nil step)))
       (t nil)))))
      (setq pilish-speak-player--load-timer
            (run-with-timer 0 nil step)))))

(defun pilish-speak-player--end-burst ()
  "End the burst: trailing silence, then EOF down the writer.
NOT `delete-process': the writer's stdin may still hold seconds of
queued entry audio (cat forwards at mpv's consumption rate), and a
killed writer drops it.  `process-send-eof' sequences perfectly --
EOF follows every byte already sent, cat forwards the rest and
closes the FIFO itself, and mpv plays everything it received even
at EOF (measured) before idling, which releases the device.
Fallback timer: a cat stuck for any reason gets killed after 10 s;
by then its queue is long drained."
  (pilish-speak-player--log "burst ending at %s bytes"
    pilish-speak-player--burst-bytes)
  (when pilish-speak-player--close-timer
    (cancel-timer pilish-speak-player--close-timer)
    (setq pilish-speak-player--close-timer nil))
  (when-let* ((proc pilish-speak-player--burst)
              ((process-live-p proc)))
    (when (> pilish-speak-player--burst-bytes 0)
      (ignore-errors
        (process-send-string proc
                             (pilish-speak-player--silence
                              pilish-speak-player--tail-silence-ms))))
    (run-with-timer
     10 nil
     (lambda ()
       (when (eq proc pilish-speak-player--burst)
         (delete-process proc))))
    (condition-case nil
        (process-send-eof proc)
      ;; A writer past saving gets the direct treatment.
      (error (delete-process proc)))))

(defun pilish-speak-player--arm-close ()
  "Schedule the burst close at the predicted audio end.
The prediction (bytes written at a mechanical 48000 B/s, minus the
seek-skipped pad) only decides WHEN to EOF and is allowed to be
wrong: EOF after drain is a no-op, EOF before drain still plays
everything written.  The margin's real job is letting a late entry
join a live burst instead of starting a new one mid-seam."
  (when pilish-speak-player--close-timer
    (cancel-timer pilish-speak-player--close-timer))
  (let ((burst pilish-speak-player--burst))
    (setq pilish-speak-player--close-timer
          (run-with-timer
           (max 0.5
                (+ (- (/ (float pilish-speak-player--burst-bytes)
                         (* 2.0 pilish-speak-player--sample-rate))
                      (/ (float pilish-speak-player--start-pad-ms)
                         1000.0))
                   pilish-speak-player--close-margin-seconds))
           nil
           (lambda ()
             (setq pilish-speak-player--close-timer nil)
             ;; The snapshot must still be THE live burst: a nil
             ;; snapshot (entry failed with no burst) or a finished
             ;; one must never end a burst that started since.
             (when (and burst (eq burst pilish-speak-player--burst))
               (pilish-speak-player--end-burst)))))))

;;;; Entry writing.

(defun pilish-speak-player--write-entry (buf fetch done)
  "Write BUF, plus live FETCH's remaining bytes, into the burst.
DONE fires once the entry is fully written or on the first error."
  (if (not (pilish-speak-player--ensure-burst))
      (progn
        (when (buffer-live-p buf) (kill-buffer buf))
        (when fetch (pilish-speak-player--kill-stderr fetch))
        (funcall done "cannot start player"))
    (let ((burst pilish-speak-player--burst)
          (failed nil))
      (cl-flet ((finish (error)
                  (when (buffer-live-p buf) (kill-buffer buf))
                  (when fetch
                    (pilish-speak-player--kill-stderr fetch)
                    (when (eq fetch pilish-speak-player--fetch)
                      (setq pilish-speak-player--fetch nil)))
                  (funcall done error)
                  (pilish-speak-player--arm-close)))
        ;; Separate this entry from its predecessor on the burst.
        (if pilish-speak-player--burst-first
            (setq pilish-speak-player--burst-first nil)
          (process-send-string
           burst
           (pilish-speak-player--silence
            pilish-speak-player--gap-silence-ms)))
        ;; Copy out what already arrived, then follow the rest.  A send
        ;; racing the writer's death signals; treat it as failure.
        (condition-case nil
            (when (and (buffer-live-p buf) (> (buffer-size buf) 0))
              (let ((data (with-current-buffer buf (buffer-string))))
                (process-send-string burst data)
                (cl-incf pilish-speak-player--burst-bytes (length data))))
          (error (setq failed t)))
        (if (not fetch)
            (finish (and failed "player exited during entry"))
          (setq pilish-speak-player--fetch fetch)
          (set-process-filter
           fetch
           (lambda (_proc data)
             (if (process-live-p burst)
                 (condition-case nil
                     (progn
                       (process-send-string burst data)
                       (cl-incf pilish-speak-player--burst-bytes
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
                    ((not (process-live-p burst))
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

;;;; curl and diagnostics.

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
