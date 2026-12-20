(in-package #:nami-play)

;;; A player is a named pattern being played. PENDING replaces CURRENT at
;;; SWAP-BEATS, a cycle boundary. A player that is new has no CURRENT: it
;;; starts at SWAP-BEATS. PENDING-CONTEXT is the context the pending pattern
;;; is queried with.

(defstruct (player (:constructor make-player (name current pending swap-beats context
                                              &optional (pending-context context)
                                                        timeline
                                                        (pending-timeline timeline)
                                                        origin-beats
                                                        pending-origin-beats))
                   (:copier nil))
  name current pending swap-beats context pending-context
  timeline pending-timeline origin-beats pending-origin-beats)

(defun snapshot-player (player)
  "A copy of PLAYER, for rendering outside the lock that guards the table."
  (make-player (player-name player) (player-current player) (player-pending player)
               (player-swap-beats player) (player-context player)
               (player-pending-context player)
               (player-timeline player)
               (player-pending-timeline player)
               (player-origin-beats player)
               (player-pending-origin-beats player)))

(defun promote-player (player)
  "Makes PLAYER's pending pattern (and its context, timeline and origin-beats)
the current one."
  (setf (player-current player) (player-pending player)
        (player-context player) (player-pending-context player)
        (player-timeline player) (player-pending-timeline player)
        (player-origin-beats player) (player-pending-origin-beats player)
        (player-pending player) nil
        (player-pending-timeline player) nil
        (player-pending-origin-beats player) nil))

(deftype contained-error ()
  "The errors a live render logs and carries on from: every error but
ENGINE-GONE, which means there is no engine left to play on."
  '(and error (not engine:engine-gone)))

(defun make-player-table ()
  "A new empty table of players, keyed by name."
  (make-hash-table :test 'equal))

(defvar *trial-beats* +cycle+
  "The length in beats of the trial query that PLAY-PATTERN runs (TRIAL-PLAYER).")

(defun skip-event (&optional condition)
  "Invokes the SKIP-EVENT restart, which an offline render offers when a note
fails: the note is dropped and rendering goes on with the rest. CONDITION, when
given, selects the restarts established for that condition. Signals
CONTROL-ERROR when there is no such restart.

Examples:
  (restart-case (skip-event) (skip-event () :skipped))
  => :SKIPPED
  (handler-case (skip-event) (control-error () :no-restart))
  => :NO-RESTART"
  (let ((restart (find-restart 'skip-event condition)))
    (unless restart
      (error 'control-error))
    (invoke-restart restart)))

(defun player-list (players)
  (if (hash-table-p players)
      (loop for p being the hash-values of players collect p)
      players))

(defvar *note-build-error* nil
  "Bound by SEND-EVENT around a live note's send; the scheduler's checked
backend sets it to the error of an instrument's build made for that note, so
that the build error keeps its report in its log key (see NOTE-ERROR-KEY).")

(defun note-error-key (player condition &key note)
  "The log key of CONDITION for PLAYER. A BAD-EVENT's report holds the event,
with times that differ on every occurrence, so its key uses the reason and
field instead and stays the same across occurrences. With NOTE (an error
sending a note), a condition that is not a PLAY-ERROR (most often the
backend's, whose report may hold a fresh number on every note: \"ac_send
failed for request N\") is keyed on the player and its type only. Without
NOTE (an error in a player's query), a report holds the span, which differs
on every window, and often the offending value: a PATTERN-FUNCTION-ERROR is
keyed on the type of its cause instead, and any other PATTERN-ERROR on its
detail text. Any other condition's key holds its report, as does an
instrument's build error (*NOTE-BUILD-ERROR*): a failed build is not tried
again, so it is logged once and its report says what failed."
  (cond ((typep condition 'bad-event)
         (list (player-name player) (type-of condition)
               (bad-event-reason condition) (bad-event-field condition)))
        ((and note
              (not (typep condition 'play-error))
              (not (eq condition *note-build-error*)))
         (list (player-name player) (type-of condition)))
        ((and (not note) (typep condition 'pattern-function-error))
         (list (player-name player) (type-of condition)
               (type-of (pattern-error-cause condition))))
        ((and (not note) (typep condition 'timeline-error))
         (list (player-name player) (type-of condition)
               (timeline-error-timeline condition)
               (timeline-error-lane condition)))
        ((and (not note) (typep condition 'pattern-error))
         (list (player-name player) (type-of condition)
               (pattern-error-detail condition)))
        (t
         (list (player-name player) (type-of condition)
               (handler-case (princ-to-string condition)
                 (error () "(unprintable condition)"))))))

(defun name-bad-event (player condition)
  "Fills in the player of a BAD-EVENT that does not have one."
  (when (and (typep condition 'bad-event) (null (bad-event-player condition)))
    (setf (slot-value condition 'player) (player-name player))))

(defun split-loop-segments (snap from to)
  "Splits the elapsed beat span [FROM, TO) at loop boundaries of SNAP (a
TIMELINE-SNAPSHOT or NIL), returning a list of (E0 E1 P0 P1 PASS) tuples where
[E0, E1) is the elapsed sub-span, [P0, P1) is the wrapped timeline position
span (with P1 - P0 = E1 - E0), and PASS is the loop pass number (>= 0)."
  (when (>= from to)
    (return-from split-loop-segments '()))
  (let ((lp (and snap (timeline-loop snap))))
    (unless lp
      (return-from split-loop-segments (list (list from to from to 0))))
    (let ((ls (car lp))
          (le (cdr lp))
          (loop-len (- (cdr lp) (car lp)))
          (cur from)
          (out '()))
      (loop while (< cur to) do
        (if (< cur ls)
            (let ((next (min to ls)))
              (push (list cur next cur next 0) out)
              (setf cur next))
            (multiple-value-bind (pass rem) (floor (- cur ls) loop-len)
              (let* ((p0 (+ ls rem))
                     (chunk (min (- to cur) (- le p0)))
                     (e1 (+ cur chunk))
                     (p1 (+ p0 chunk)))
                (push (list cur e1 p0 p1 pass) out)
                (setf cur e1)))))
      (nreverse out))))

(defun render-segments (player from to)
  "The (pattern from to context origin-beats) segments of PLAYER's window
[FROM, TO): CURRENT before the swap and PENDING from it on."
  (let ((pending (player-pending player))
        (swap (player-swap-beats player))
        (current (list (player-current player) (player-context player)
                       (player-origin-beats player)))
        (next (list (player-pending player) (player-pending-context player)
                    (player-pending-origin-beats player))))
    (flet ((seg (which a b) (list (first which) a b (second which) (third which))))
      (cond ((and pending (<= swap from))
             (list (seg next from to)))
            ((and pending (< swap to))
             (if (player-current player)
                 (list (seg current from swap) (seg next swap to))
                 (list (seg next swap to))))
            ((player-current player)
             (list (seg current from to)))
            (t '())))))

(defun player-query (player pattern from to context)
  (handler-bind ((play-error (lambda (c) (name-bad-event player c))))
    (query (expand-tuples pattern) from to context)))

(defun send-event (player event transport backend log live &key context (beat-offset 0))
  "Sends the notes of EVENT, with pitches resolved against CONTEXT's timeline
(or *EMPTY-PITCH-ENV* when CONTEXT or its timeline is NIL), shifting beats by
BEAT-OFFSET before converting to seconds on TRANSPORT. Returns how many notes
were sent."
  (let ((sent 0)
        (pitch-source (and context (context-timeline context)))
        (pass (if context (context-pass context) 0)))
    (flet ((send ()
             (handler-bind ((play-error (lambda (c) (name-bad-event player c))))
               (dolist (n (%event-notes event transport pitch-source pass beat-offset))
                 (destructuring-bind (instrument args onset end) n
                   (backend-note backend instrument args onset end)
                   (incf sent))))))
      (if live
          (let ((*note-build-error* nil))
            (handler-case (send)
              (contained-error (c)
                (safe-log log (note-error-key player c :note t) c (player-name player)))))
          (restart-case (send)
            (skip-event ()
              :report "Skip this event and go on with the rest."
              nil))))
    sent))

(defun render-segment-events (player pattern from to base-context snap seg-transport backend log live
                              &optional origin-beats)
  "Queries PATTERN for PLAYER over elapsed beats [FROM, TO) on SNAP (or directly
when SNAP is NIL), splitting across loop boundaries when SNAP has a loop, and
sends onset notes to BACKEND via SEG-TRANSPORT. When ORIGIN-BEATS is non-nil
(:FROM-START T), shifts PATTERN per segment so it is queried at elapsed offset
[e0 - ORIGIN-BEATS, e1 - ORIGIN-BEATS) while emitted events sit in [p0, p1).
Returns the number of notes sent."
  (when (>= from to)
    (return-from render-segment-events 0))
  (let ((count 0))
    (flet ((query-and-send (pat qfrom qto ctx beat-offset)
             (let ((events (if live
                               (handler-case (player-query player pat qfrom qto ctx)
                                 (contained-error (c)
                                   (safe-log log (note-error-key player c) c
                                             (player-name player))
                                   nil))
                               (player-query player pat qfrom qto ctx))))
               (dolist (event events)
                 (when (event-onset-p event)
                   (incf count (send-event player event seg-transport backend log live
                                           :context ctx
                                           :beat-offset beat-offset)))))))
      (if (null snap)
          (let ((pat (if (and origin-beats (not (zerop origin-beats)))
                         (shift origin-beats pattern)
                         pattern)))
            (query-and-send pat from to base-context 0))
          (let ((lp (timeline-loop snap)))
            (dolist (seg (split-loop-segments snap from to))
              (destructuring-bind (e0 e1 p0 p1 pass) seg
                (declare (ignore e1))
                (let* ((ctx (if (and (eq (context-timeline base-context) snap)
                                     (equal (context-loop base-context) lp)
                                     (= (context-pass base-context) pass))
                                base-context
                                (context-with base-context :timeline snap :loop lp :pass pass)))
                       (delta (and origin-beats (+ origin-beats (- p0 e0))))
                       (pat (if (and delta (not (zerop delta)))
                                (shift delta pattern)
                                pattern)))
                  (query-and-send pat p0 p1 ctx (- e0 p0))))))))
    count))

(defun render-window (players from-beat to-beat transport backend log
                      &key live (abort-restart t) timeline-windows)
  "Queries every player over [FROM-BEAT, TO-BEAT) (or over each player's own
timeline window from TIMELINE-WINDOWS) and sends the onsets to BACKEND as
notes, returning the number of notes sent. PLAYERS is the player table or a
list of player snapshots. A player's current pattern is used before its swap
and its pending one from it on (the pending one then becomes current). Only
onsets make notes, so a note whose whole crosses the window edge is sent once,
with the window it starts in. When LIVE, an error in a player's query is logged
on LOG and that player is skipped for the window, and an error in a note is
logged and that note skipped. When not LIVE, a note error is signalled with
the restarts SKIP-EVENT and ABORT (abandon the window, returning the count so
far; not offered when ABORT-RESTART is NIL, so ABORT is the caller's) and a
query error is signalled. ENGINE-GONE is never contained, live or not. A
BAD-EVENT then names the player. An empty window (FROM-BEAT = TO-BEAT) sends
nothing and queries nothing; one that ends before it starts signals BAD-SPAN,
live or not."
  (when (> from-beat to-beat)
    (error 'bad-span :start from-beat :end to-beat
                     :detail "the window must not end before it starts"))
  (when (and (= from-beat to-beat) (null timeline-windows))
    (return-from render-window 0))
  (let ((count 0))
    (labels ((window-for (tl)
               (if (null tl)
                   (values from-beat to-beat nil transport nil)
                   (let ((entry (assoc tl timeline-windows :test #'eq)))
                     (if entry
                         (values (second entry) (third entry) (fourth entry)
                                 (fifth entry) (sixth entry))
                         (handler-case
                             (values from-beat to-beat (timeline-snapshot tl) transport nil)
                           (contained-error (c)
                             (values nil nil nil nil c)))))))
             (handle-tl-error (player err)
               (if live
                   (safe-log log (note-error-key player err) err (player-name player))
                   (error err)))
             (render-player (player)
               (let ((cur-tl (player-timeline player))
                     (pend-tl (player-pending-timeline player)))
                 (cond
                   ;; Fast path: neither current nor pending has a timeline.
                   ((and (null cur-tl) (null pend-tl))
                    (dolist (segment (render-segments player from-beat to-beat))
                      (destructuring-bind (pattern from to context origin) segment
                        (incf count (render-segment-events player pattern from to context
                                                           nil transport backend log live origin))))
                    (when (and (player-pending player) (< (player-swap-beats player) to-beat))
                      (promote-player player)))
                   ;; Timeline path: player uses one or two timelines.
                   (t
                    (let ((cur-pat (player-current player))
                          (cur-ctx (player-context player))
                          (cur-orig (player-origin-beats player))
                          (pend-pat (player-pending player))
                          (pend-ctx (player-pending-context player))
                          (pend-orig (player-pending-origin-beats player))
                          (swap (player-swap-beats player)))
                      (cond
                        ((null pend-pat)
                         (when cur-pat
                           (multiple-value-bind (f1 t1 s1 tr1 err1) (window-for cur-tl)
                             (if err1
                                 (handle-tl-error player err1)
                                 (incf count (render-segment-events player cur-pat f1 t1 cur-ctx
                                                                    s1 tr1 backend log live cur-orig))))))
                        (t
                         (multiple-value-bind (f2 t2 s2 tr2 err2) (window-for pend-tl)
                           (if err2
                               (progn
                                 (handle-tl-error player err2)
                                 (when (and cur-pat (not (eq cur-tl pend-tl)))
                                   (multiple-value-bind (f1 t1 s1 tr1 err1) (window-for cur-tl)
                                     (if err1
                                         (handle-tl-error player err1)
                                         (incf count (render-segment-events player cur-pat f1 t1 cur-ctx
                                                                            s1 tr1 backend log live cur-orig))))))
                               (progn
                                 (cond
                                   ((<= swap f2)
                                    (incf count (render-segment-events player pend-pat f2 t2 pend-ctx
                                                                       s2 tr2 backend log live pend-orig)))
                                   ((< swap t2)
                                    (when cur-pat
                                      (if (eq cur-tl pend-tl)
                                          (incf count (render-segment-events player cur-pat f2 swap cur-ctx
                                                                             s2 tr2 backend log live cur-orig))
                                          (multiple-value-bind (f1 t1 s1 tr1 err1) (window-for cur-tl)
                                            (if err1
                                                (handle-tl-error player err1)
                                                (let* ((swap-sec (beats->seconds tr2 swap))
                                                       (cut1 (min t1 (max f1 (exact-beats (seconds->beats tr1 swap-sec))))))
                                                  (incf count (render-segment-events player cur-pat f1 cut1 cur-ctx
                                                                                     s1 tr1 backend log live cur-orig)))))))
                                    (incf count (render-segment-events player pend-pat swap t2 pend-ctx
                                                                       s2 tr2 backend log live pend-orig)))
                                   (t
                                    (when cur-pat
                                      (multiple-value-bind (f1 t1 s1 tr1 err1) (window-for cur-tl)
                                        (if err1
                                            (handle-tl-error player err1)
                                            (incf count (render-segment-events player cur-pat f1 t1 cur-ctx
                                                                               s1 tr1 backend log live cur-orig)))))))
                                 (when (< swap t2)
                                   (promote-player player))))))))))))
             (render ()
               (dolist (player (player-list players))
                 (render-player player))))
      (if (or live (not abort-restart))
          (render)
          (restart-case (render)
            (abort ()
              :report "Abandon this window."
              nil))))
    count))

(defun trial-player (pattern start context &key from-start)
  "The trial of PATTERN for a swap at START: its events over one cycle
(*TRIAL-BEATS*) from START, or over one bar of CONTEXT's timeline when
present (splitting across loop boundaries), queried with CONTEXT. When
FROM-START is true, shifts PATTERN per segment so it is queried from 0 at
elapsed beat START. Signals what the query signals. It touches no player table,
so it needs no lock. Returns (values events trial-end)."
  (let* ((expanded (expand-tuples pattern))
         (tl (and context (context-timeline context))))
    (if (null tl)
        (let ((end (+ start *trial-beats*))
              (pat (if (and from-start (not (zerop start)))
                       (shift start expanded)
                       expanded)))
          (values (query pat start end context) end))
        (let* ((snap (timeline-snapshot tl))
               (lp (timeline-loop snap))
               (pos (elapsed->position snap start))
               (blen (nth-value 2 (nami-patterns::snap-beats->bar-info snap pos)))
               (end (+ start blen))
               (out '()))
          (dolist (seg (split-loop-segments snap start end))
            (destructuring-bind (e0 e1 p0 p1 pass) seg
              (declare (ignore e1))
              (let* ((ctx (if (and (eq (context-timeline context) snap)
                                   (equal (context-loop context) lp)
                                   (= (context-pass context) pass))
                              context
                              (context-with context :timeline snap :loop lp :pass pass)))
                     (delta (and from-start (+ start (- p0 e0))))
                     (pat (if (and delta (not (zerop delta)))
                              (shift delta expanded)
                              expanded)))
                (dolist (ev (query pat p0 p1 ctx))
                  (push ev out)))))
          (values (nreverse out) end)))))

(defun publish-player (table name pattern swap-beats context &optional timeline origin-beats)
  "Makes PATTERN, with CONTEXT (and optional TIMELINE and ORIGIN-BEATS), the
pending pattern of player NAME in TABLE, swapping in at SWAP-BEATS (a new
player starts there). A swap of the old player that is already due, before
SWAP-BEATS (on the same timeline), takes effect first. Returns SWAP-BEATS."
  (let ((old (gethash name table)))
    (cond (old
           ;; A swap that is already due lies before SWAP-BEATS, so before the
           ;; horizon: it takes effect before the new one is pending.
           (when (and (player-pending old)
                      (eq (player-pending-timeline old) timeline)
                      (< (player-swap-beats old) swap-beats))
             (promote-player old))
           (setf (player-pending old) pattern
                 (player-pending-context old) context
                 (player-pending-timeline old) timeline
                 (player-pending-origin-beats old) origin-beats
                 (player-swap-beats old) swap-beats))
          (t (setf (gethash name table)
                   (make-player name nil pattern swap-beats context context
                                nil timeline nil origin-beats))))
    swap-beats))
