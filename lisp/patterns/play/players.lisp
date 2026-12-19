(in-package #:nami-play)

;;; A player is a named pattern being played. PENDING replaces CURRENT at
;;; SWAP-BEATS, a cycle boundary. A player that is new has no CURRENT: it
;;; starts at SWAP-BEATS. PENDING-CONTEXT is the context the pending pattern
;;; is queried with.

(defstruct (player (:constructor make-player (name current pending swap-beats context
                                              &optional (pending-context context)))
                   (:copier nil))
  name current pending swap-beats context pending-context)

(defun snapshot-player (player)
  "A copy of PLAYER, for rendering outside the lock that guards the table."
  (make-player (player-name player) (player-current player) (player-pending player)
               (player-swap-beats player) (player-context player)
               (player-pending-context player)))

(defun promote-player (player)
  "Makes PLAYER's pending pattern (and its context) the current one."
  (setf (player-current player) (player-pending player)
        (player-context player) (player-pending-context player)
        (player-pending player) nil))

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
  "The (pattern from to context) segments of PLAYER's window
[FROM, TO): CURRENT before the swap and PENDING from it on."
  (let ((pending (player-pending player))
        (swap (player-swap-beats player))
        (current (list (player-current player) (player-context player)))
        (next (list (player-pending player) (player-pending-context player))))
    (flet ((seg (which a b) (list (first which) a b (second which))))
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

(defun render-window (players from-beat to-beat transport backend log &key live (abort-restart t))
  "Queries every player over [FROM-BEAT, TO-BEAT) and sends the onsets to
BACKEND as notes, returning the number of notes sent. PLAYERS is the player
table. A player's current pattern is used before its swap and its
pending one from it on (the pending one then becomes current). Only onsets
make notes, so a note whose whole crosses the window edge is sent once, with
the window it starts in. When LIVE, an error in a player's query is logged on
LOG and that player is skipped for the window, and an error in a note is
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
  (when (= from-beat to-beat)
    (return-from render-window 0))
  (let ((count 0))
    (flet ((render ()
             (dolist (player (player-list players))
               (dolist (segment (render-segments player from-beat to-beat))
                 (destructuring-bind (pattern from to context) segment
                   (let ((events (if live
                                     (handler-case (player-query player pattern from to context)
                                       (contained-error (c)
                                         (safe-log log (note-error-key player c) c
                                                   (player-name player))
                                         nil))
                                     (player-query player pattern from to context))))
                     (dolist (event events)
                       (when (event-onset-p event)
                         (incf count (send-event player event transport backend log live
                                                 :context context)))))))
               (when (and (player-pending player) (< (player-swap-beats player) to-beat))
                 (promote-player player)))))
      (if (or live (not abort-restart))
          (render)
          (restart-case (render)
            (abort ()
              :report "Abandon this window."
              nil))))
    count))

(defun trial-player (pattern start context)
  "The trial of PATTERN for a swap at START: its events over one cycle
(*TRIAL-BEATS*) from START, queried with CONTEXT. Signals what the query
signals. It touches no player table, so it needs no lock."
  (query (expand-tuples pattern) start (+ start *trial-beats*) context))

(defun publish-player (table name pattern swap-beats context)
  "Makes PATTERN, with CONTEXT, the pending pattern of player NAME in TABLE,
swapping in at SWAP-BEATS (a new player starts there). A swap of the old
player that is already due, before SWAP-BEATS, takes effect first. Returns
SWAP-BEATS."
  (let ((old (gethash name table)))
    (cond (old
           ;; A swap that is already due lies before SWAP-BEATS, so before the
           ;; horizon: it takes effect before the new one is pending.
           (when (and (player-pending old) (< (player-swap-beats old) swap-beats))
             (promote-player old))
           (setf (player-pending old) pattern
                 (player-pending-context old) context
                 (player-swap-beats old) swap-beats))
          (t (setf (gethash name table)
                   (make-player name nil pattern swap-beats context context))))
    swap-beats))
