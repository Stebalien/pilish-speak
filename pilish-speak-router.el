;;; pilish-speak-router.el --- Markdown region router for pilish-speak -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Steven Allen
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Turns a stream of Pi assistant text (per-content-block deltas) into
;; speakable sentences plus announcements, never speaking code, tables, or
;; markers.  See DESIGN.org sections 3 and 4 for the rules implemented here
;; and their evidence.  The observer feeding this module only appends and
;; schedules; all parsing happens in Flush calls, outside process-filter
;; context.

;;; Code:

(require 'treesit)

(cl-defstruct pilish-speak-router
  "One text content block's speech state.
BUFFER holds the raw markdown streamed for one contentIndex.  SPOKEN-END
and ANNOUNCED-END are monotonic buffer positions.  ARMED-AT is the
position from which speaking is allowed (speak-from-now on mid-message
enable).  FINALIZED is set by text_end (fast path) or message_end (the
guaranteed boundary, DESIGN.org 2).  ON-SPEAK gets (TEXT); ON-ANNOUNCE
gets (KIND DESC)."
  (buffer nil) (parser nil)
  (armed-at 0) (spoken-end 0) (announced-end 0)
  (finalized nil) (on-speak nil) (on-announce nil))

(defcustom pilish-speak-chunk-by 'sentence
  "Granularity of spoken entries.
\\<sentence>\\: cut settled prose at sentence boundaries; speech starts
while the paragraph is still streaming.
\\<paragraph>\\: one entry per settled paragraph; nothing of a live
paragraph speaks until it settles.  Fewer, longer TTS requests --
try which reads more naturally for code-heavy replies."
  :type '(choice (const sentence) (const paragraph))
  :group 'pilish-speak)

(defcustom pilish-speak-paragraph-max-chars 700
  "Split paragraph entries longer than this into smaller pieces.
Neural TTS quality collapses on very long single generations:
repetition loops and unstable prosody.  Oversized paragraphs are
cut at sentence boundaries and repacked greedily, so pieces stay as
large as the limit allows."
  :type 'integer
  :group 'pilish-speak)

(defconst pilish-speak--min-sentence-chars 4
  "Sentences shorter than this are extended before speaking.
Guards against cutting `Mr.' or `e.g.' from the next word;
`Ok.' passes at exactly four including its terminator.")

(defun pilish-speak-router-create (on-speak on-announce)
  "Make a router with callbacks ON-SPEAK and ON-ANNOUNCE."
  (make-pilish-speak-router
   :buffer (generate-new-buffer " *pilish-speak-router*")
   :on-speak on-speak :on-announce on-announce))

(defun pilish-speak-router-kill (router)
  "Kill ROUTER's hidden buffer."
  (when-let* ((buf (and router (pilish-speak-router-buffer router))))
    (when (buffer-live-p buf) (kill-buffer buf)))
  (setf (pilish-speak-router-parser router) nil))

(defun pilish-speak-router-feed (router delta)
  "Append DELTA to ROUTER's buffer."
  (when-let* ((buf (pilish-speak-router-buffer router))
              ((buffer-live-p buf))
              ((stringp delta))
              ((> (length delta) 0)))
    (with-current-buffer buf
      (save-excursion (goto-char (point-max)) (insert delta)))))

(defun pilish-speak-router-finalize (router &optional authoritative)
  "Finalize ROUTER, reconciling against AUTHORITATIVE content if given.
Reconciliation follows DESIGN.org 3.3: replace the tail after the
longest common prefix; never rewind SPOKEN-END (no take-backs), but
warn when we spoke text the provider rewrote."
  (when-let* ((buf (pilish-speak-router-buffer router))
              ((buffer-live-p buf)))
    (when (stringp authoritative)
      (let ((current (with-current-buffer buf (buffer-string)))
            (lcp 0))
        (unless (string= current authoritative)
          (let ((limit (min (length current) (length authoritative))))
            (while (and (< lcp limit)
                        (= (aref current lcp) (aref authoritative lcp)))
              (setq lcp (1+ lcp))))
          (when (< lcp (pilish-speak-router-spoken-end router))
            (display-warning 'pilish-speak
                             (format "provider rewrote already-spoken text at %d" lcp)))
          (with-current-buffer buf
            (save-excursion
              (goto-char (1+ lcp))
              (delete-region (point) (point-max))
              (insert (substring authoritative lcp)))))))
    (setf (pilish-speak-router-finalized router) t)))

;;;; Block walking.

(defun pilish-speak-router--blocks (node acc)
  "Collect top-level blocks under NODE into ACC, flattening SECTION."
  (let ((i 0))
    (while (< i (treesit-node-child-count node))
      (let ((child (treesit-node-child node i t)))
        (cond
         ((null child))
         ((equal (treesit-node-type child) "section")
          ;; Must thread the returned list: PUSH inside the recursion
          ;; cannot update this frame's ACC binding.
          (setq acc (pilish-speak-router--blocks child acc)))
         ((string-blank-p (pilish-speak-router--node-text child)))
         (t (push child acc))))
      (setq i (1+ i))))
  acc)

(defun pilish-speak-router--node-text (node)
  "BUFFER text of NODE."
  (buffer-substring-no-properties (treesit-node-start node)
                                  (treesit-node-end node)))

(defconst pilish-speak-router--prose-types
  '("paragraph" "atx_heading" "setext_heading")
  "Node types whose text is spoken.")

(defconst pilish-speak-router--mute-types
  '("pipe_table" "fenced_code_block" "indented_code_block" "html_block"
    "thematic_break")
  "Node types never spoken verbatim; settled ones get announcements.")

(defconst pilish-speak-router--container-types
  '("list" "list_item" "block_quote")
  "Node types recursed into; their markers are never spoken.
LIST_ITEM matters: without it every bullet's paragraph is unreachable
in the walk (list -> list_item -> paragraph) and lists go silent.")

(defun pilish-speak-router-flush (router)
  "Parse ROUTER's buffer and speak everything newly settled."
  (let ((buf (pilish-speak-router-buffer router)))
    (when (and buf (buffer-live-p buf) (> (buffer-size buf) 0))
      (with-current-buffer buf
        (unless (pilish-speak-router-parser router)
          (setf (pilish-speak-router-parser router)
                (treesit-parser-create 'markdown)))
        (let* ((blocks (nreverse
                        (pilish-speak-router--blocks
                         (treesit-buffer-root-node 'markdown) nil)))
               (max-end (let ((m 0))
                          (dolist (b blocks)
                            (setq m (max m (treesit-node-end b))))
                          m)))
          (dolist (block blocks)
            (pilish-speak-router--visit router block max-end)))))))

(defun pilish-speak-router--visit (router node max-end)
  "Walk NODE given the largest settled-capable end position MAX-END."
  (let ((type (treesit-node-type node))
        (end (treesit-node-end node)))
    (cond
     ((member type pilish-speak-router--container-types)
      (let ((i 0))
        (while (< i (treesit-node-child-count node))
          (when-let* ((child (treesit-node-child node i t))
                      ((not (string-blank-p
                             (pilish-speak-router--node-text child)))))
            (pilish-speak-router--visit router child max-end))
          (setq i (1+ i)))))
     ((member type pilish-speak-router--prose-types)
      (pilish-speak-router--speak-node router node
                                       (or (pilish-speak-router-finalized router)
                                           (< end max-end))))
     ((member type pilish-speak-router--mute-types)
      (when (and (or (pilish-speak-router-finalized router)
                     (< end max-end))
                 (> end (pilish-speak-router-announced-end router)))
        (when-let* ((desc (pilish-speak-router--describe node type)))
          (when-let* ((fn (pilish-speak-router-on-announce router)))
            (funcall fn (intern type) desc)))
        (setf (pilish-speak-router-spoken-end router)
              (max (pilish-speak-router-spoken-end router) end))
        (setf (pilish-speak-router-announced-end router)
              (max (pilish-speak-router-announced-end router) end))))
     (t nil))))

;;;; Prose speaking.

(defun pilish-speak-router--speak-node (router node settled)
  "Speak NODE's unspoken prose, honoring the hold-last-line rule unless SETTLED."
  (let* ((start (treesit-node-start node))
         (end (treesit-node-end node))
         (lo (max (pilish-speak-router-spoken-end router)
                  (pilish-speak-router-armed-at router)
                  start))
         (hi (if settled end (pilish-speak-router--hold-limit start end))))
    (when (and (> hi lo)
               ;; Paragraph mode: live blocks wait for settlement; a
               ;; settled block is ONE entry, no sentence cutting.
               (not (and (eq pilish-speak-chunk-by 'paragraph)
                         (not settled))))
      (let* ((raw (buffer-substring-no-properties lo hi))
             (parts (if (eq pilish-speak-chunk-by 'paragraph)
                        (cons (pilish-speak-router--fit-paragraph
                               raw pilish-speak-paragraph-max-chars)
                              nil)
                      (pilish-speak-router--split
                       raw pilish-speak--min-sentence-chars)))
             (sentences (car parts))
             (rest (cdr parts)))
        (when settled
          ;; Settlement flushes the remainder too; nothing follows to
          ;; reclassify it.
          (when (and rest (> (length (string-trim rest)) 0))
            (setq sentences (append sentences (list rest)))))
        (dolist (sentence sentences)
          (when-let* ((fn (pilish-speak-router-on-speak router)))
            (funcall fn sentence)))
        (setf (pilish-speak-router-spoken-end router)
              (if settled hi (- hi (length rest))))))))

(defun pilish-speak-router--hold-limit (start end)
  "Unsettled-prose safe limit for region START..END.
A paragraph line is only reclassified into non-prose by a FOLLOWING
delimiter row, which needs an unescaped pipe on the candidate line and
a next line starting with | or - (pipeless GFM tables require an
internal pipe).  Scan lines and stop at the first pipe-bearing line
whose successor is unknown or delimiter-shaped; everything before that
is permanent prose or risks only a setext reclassification, which
speaks the same bytes.  Complete-sentence cutting inside the safe
region is the chunker's job."
  (save-excursion
    (let ((limit end) (pos start) (stop nil))
      (while (and (not stop) (< pos end))
        (let* ((nl (save-excursion
                    (goto-char pos)
                    (and (search-forward "\n" end t)
                         (1- (match-end 0)))))
               ;; LINE-END is the newline position, or END on the last
               ;; (newline-free) line.
               (line-end (or nl end))
               (has-pipe (save-excursion
                           (goto-char pos)
                           (search-forward "|" line-end t)))
               (succ-start (if nl (1+ nl) end))
               (succ-region (and (< succ-start end)
                                 (buffer-substring-no-properties
                                  succ-start end)))
               (succ-first
                (and succ-region
                     (string-match "[^ \t]" succ-region)
                     (aref succ-region (match-beginning 0)))))
          (cond
           ((not has-pipe)
            (setq pos succ-start))
           ((and succ-first (not (memq succ-first '(?\- ?\|))))
            ;; Known non-delimiter successor: this pipe is prose.
            (setq pos succ-start))
           (t
            (setq limit pos
                  stop t)))))
      limit)))

(defun pilish-speak-router--split (text min-chars)
  "Split TEXT into (SENTENCES . REST).
SENTENCES end on terminator + whitespace; a cut shorter than MIN-CHARS
extends the current sentence instead."
  (let ((sentences nil) (start 0) (from 0))
    (while (string-match "[.!?…][\"'”’)]*[ \t\n]+" text from)
      (let ((cut (match-end 0)))
        (when (>= (- cut start) min-chars)
          (push (substring text start cut) sentences)
          (setq start cut))
        (setq from cut)))
    (cons (nreverse sentences) (substring text start))))

;;;; Structural announcements (DESIGN.org 4).

(defun pilish-speak-router--children (node type &optional within)
  "Direct children of NODE with TYPE.
With WITHIN, first descend into WITHIN children and collect TYPE there."
  (let ((found nil) (i 0))
    (while (< i (treesit-node-child-count node))
      (let ((child (treesit-node-child node i t)))
        (cond
         ((null child))
         ((equal (treesit-node-type child) type) (push child found))
         ((and within (equal (treesit-node-type child) within))
          ;; Push-path accumulates reversed; feed the recursion's
          ;; in-order result reversed so the final NREVERSE fixes all.
          (setq found (append
                       (reverse
                        (pilish-speak-router--children child type))
                       found)))))
      (setq i (1+ i)))
    (nreverse found)))

(defun pilish-speak-router--describe (node type)
  "Announcement text for mute block NODE of TYPE."
  (cond
   ((equal type "pipe_table")
    (let ((headers (mapcar (lambda (cell)
                             (string-trim
                              (pilish-speak-router--node-text cell)))
                           (pilish-speak-router--children
                            node "pipe_table_cell" "pipe_table_header")))
          (rows (length (pilish-speak-router--children
                         node "pipe_table_row"))))
      (cond
       ((and headers (> rows 0))
        (format "A table: %s, with %d row%s."
                (mapconcat #'identity headers ", ")
                rows (if (= rows 1) "" "s")))
       (headers
        (format "A table with columns %s."
                (mapconcat #'identity headers ", ")))
       ((> rows 0) (format "A table with %d rows." rows))
       (t "A table."))))
   ((equal type "fenced_code_block")
    (let ((lang (car (mapcar (lambda (n)
                               (string-trim
                                (pilish-speak-router--node-text n)))
                             (pilish-speak-router--children
                              node "info_string"))))
          ;; Node text is "```lang\n...\n```": code lines are the
          ;; newlines minus the one closing the opening fence.
          (lines (max 0
                      (let ((count -1))
                        (dolist (ch (append
                                     (pilish-speak-router--node-text node)
                                     nil))
                          (when (eq ch ?\n) (setq count (1+ count))))
                        count))))
      (format "A code block, %d lines%s." lines
              (if (and lang (> (length lang) 0))
                  (format " of %s" lang) ""))))
   ((equal type "indented_code_block") "An indented code block.")
   ((equal type "html_block") "Some embedded HTML content.")
   (t nil)))

(defun pilish-speak-router--fit-paragraph (text max-chars)
  "Return LIST OF pieces for TEXT, none longer than MAX-CHARS.
Short text is returned whole: paragraph prosody wants one entry.
Longer text is cut at sentence boundaries and repacked greedily;
a single sentence exceeding MAX-CHARS is hard-split at spaces."
  (if (<= (length text) max-chars)
      (list text)
    (let* ((parts (pilish-speak-router--split
                   text pilish-speak--min-sentence-chars))
           ;; The splitter parks unterminated tails in REST; a size
           ;; guard must speak every byte it was handed.
           (sentences (append (car parts)
                              (let ((r (cdr parts)))
                                (when (and r (> (length (string-trim r)) 0))
                                  (list r)))))
           (pieces nil)
           (cur ""))
      (dolist (sentence (mapcar #'string-trim sentences))
        (dolist (part (pilish-speak-router--hard-split sentence max-chars))
          (if (and (> (length cur) 0)
                   (> (+ (length cur) 1 (length part)) max-chars))
              (progn (push cur pieces) (setq cur part))
            (setq cur (if (string-empty-p cur) part
                        (concat cur " " part))))))
      (when (> (length cur) 0) (push cur pieces))
      (nreverse pieces))))

(defun pilish-speak-router--hard-split (text max-chars)
  "Split TEXT at spaces into pieces of at most MAX-CHARS each."
  (if (<= (length text) max-chars)
      (list text)
    (let ((words (split-string text "[ \f\t]+" t))
          (pieces nil)
          (cur ""))
      (dolist (word words)
        (cond
         ((string-empty-p cur) (setq cur word))
         ((> (+ (length cur) 1 (length word)) max-chars)
          (push cur pieces) (setq cur word))
         (t (setq cur (concat cur " " word)))))
      (when (> (length cur) 0) (push cur pieces))
      (nreverse pieces))))

(provide 'pilish-speak-router)
;;; pilish-speak-router.el ends here
