(in-package #:nami-play)

;;; A transport maps beats to engine seconds. The tempo is piecewise
;;; constant. The current segment is anchored: the time of ANCHOR-BEAT is
;;; ANCHOR-SECONDS, and beats run at BPM from there. PAST holds the earlier
;;; segments, newest first, each (start-beat start-seconds bpm), so that
;;; beats before a tempo change keep their times.

(defconstant +cycle+ 4
  "The length of a cycle in beats: 4. Cycle boundaries are where a replaced
player swaps in.

Examples:
  +cycle+
  => 4")

(defstruct (transport (:constructor %make-transport (bpm anchor-beat anchor-seconds))
                      (:copier nil))
  (bpm 120 :type rational)
  (anchor-beat 0 :type rational)
  (anchor-seconds 0 :type rational)
  (past '() :type list))

(defun check-bpm (bpm)
  (check-time bpm)
  (unless (plusp bpm)
    (error 'pattern-error :value bpm
                          :detail (format nil "bpm must be positive, got ~S" bpm))))

(defun make-transport (&key (bpm 120) (origin 0))
  "Makes a transport with tempo BPM (beats per minute) whose 0-beats point falls
at ORIGIN seconds. BPM and ORIGIN must be exact rationals, and BPM positive; a
float signals TIME-NOT-RATIONAL and a non-positive BPM signals PATTERN-ERROR.
Returns the transport.

Examples:
  (beats->seconds (make-transport :bpm 120 :origin 10) 1)
  => 21/2
  (handler-case (make-transport :bpm 120.0) (time-not-rational () :signalled))
  => :SIGNALLED"
  (check-bpm bpm)
  (check-time origin)
  (%make-transport bpm 0 origin))

(defmethod beats->seconds ((transport transport) beats)
  "Returns the time in seconds, an exact rational, of BEATS (an exact
rational count from the start) on TRANSPORT. Beats before a tempo change keep
the times they had. A float BEATS signals TIME-NOT-RATIONAL.

Examples:
  (beats->seconds (make-transport :bpm 120 :origin 10) 3/2)
  => 43/4
  (beats->seconds (make-transport :bpm 60) 2)
  => 2"
  (check-time beats)
  (let ((b (transport-anchor-beat transport))
        (s (transport-anchor-seconds transport))
        (bpm (transport-bpm transport)))
    (when (< beats b)
      (let ((seg (or (find-if (lambda (seg) (<= (first seg) beats)) (transport-past transport))
                     (car (last (transport-past transport))))))
        (when seg (setf b (first seg) s (second seg) bpm (third seg)))))
    (+ s (* (- beats b) (/ 60 bpm)))))

(defmethod seconds->beats ((transport transport) seconds)
  "Returns the beats from the start, an exact rational, that fall at SECONDS on
TRANSPORT: the inverse of BEATS->SECONDS. A float SECONDS signals TIME-NOT-RATIONAL.

Examples:
  (seconds->beats (make-transport :bpm 120 :origin 10) 21/2)
  => 1
  (seconds->beats (make-transport :bpm 60) 5/2)
  => 5/2"
  (check-time seconds)
  (let ((b (transport-anchor-beat transport))
        (s (transport-anchor-seconds transport))
        (bpm (transport-bpm transport)))
    (when (< seconds s)
      (let ((seg (or (find-if (lambda (seg) (<= (second seg) seconds)) (transport-past transport))
                     (car (last (transport-past transport))))))
        (when seg (setf b (first seg) s (second seg) bpm (third seg)))))
    (+ b (* (- seconds s) (/ bpm 60)))))

(defun set-transport-bpm (transport bpm at-beats)
  "Changes the tempo of TRANSPORT to BPM from AT-BEATS on, re-anchoring there:
beats before AT-BEATS keep their times, and later beats run at the new tempo.
AT-BEATS must not be before the last tempo change. BPM must be a positive exact
rational (a float signals TIME-NOT-RATIONAL). Returns TRANSPORT.

Examples:
  (let ((tr (make-transport :bpm 120 :origin 2)))
    (set-transport-bpm tr 60 4)
    (list (beats->seconds tr 3) (beats->seconds tr 6)))
  => (7/2 6)"
  (check-bpm bpm)
  (check-time at-beats)
  (when (< at-beats (transport-anchor-beat transport))
    (error 'pattern-error :value at-beats
                          :detail (format nil "tempo change at ~A beats is before the last one at ~A beats"
                                          at-beats (transport-anchor-beat transport))))
  (let ((seconds (beats->seconds transport at-beats)))
    (push (list (transport-anchor-beat transport) (transport-anchor-seconds transport)
                (transport-bpm transport))
          (transport-past transport))
    (setf (transport-bpm transport) bpm
          (transport-anchor-beat transport) at-beats
          (transport-anchor-seconds transport) seconds)
    transport))

(defun copy-transport (transport)
  "A copy of TRANSPORT that a tempo change can modify without touching the
original, which another thread may be reading. The segment list is shared:
SET-TRANSPORT-BPM only pushes onto it."
  (let ((new (%make-transport (transport-bpm transport)
                              (transport-anchor-beat transport)
                              (transport-anchor-seconds transport))))
    (setf (transport-past new) (transport-past transport))
    new))

(defun next-boundary (beats)
  "Returns the smallest cycle boundary (a multiple of +CYCLE+ beats) that is
at least BEATS, an exact rational.

Examples:
  (next-boundary 5)
  => 8
  (next-boundary 8)
  => 8"
  (check-time beats)
  (* +cycle+ (ceiling beats +cycle+)))

(defun exact-beats (x)
  "An exact rational number of beats from X. A rational is kept as it is; a
float (from a ramped tempo segment's SECONDS->BEATS) is rounded to the
micro-beat, so timeline horizons always stay exact rationals."
  (if (rationalp x)
      x
      (/ (round (* x 1000000)) 1000000)))

(defun check-quant (quant)
  "Validates QUANT for PLAY-PATTERN: :BAR, NIL, or a positive exact rational
(as returned by BEATS). A float signals TIME-NOT-RATIONAL; any other invalid
value signals PLAY-ERROR."
  (cond ((or (eq quant :bar) (null quant)) quant)
        ((floatp quant) (check-time quant))
        ((rationalp quant)
         (unless (plusp quant)
           (error 'play-error :value quant
                              :detail (format nil ":quant must be positive, got ~S" quant)))
         quant)
        (t (error 'play-error :value quant
                              :detail (format nil ":quant must be :BAR, NIL, or a positive rational, got ~S" quant)))))

(defun next-quant-boundary (horizon quant &optional snap)
  "Returns the smallest swap beat >= HORIZON for QUANT (:BAR, NIL, or a
positive exact rational) on SNAP (a TIMELINE-SNAPSHOT or NIL)."
  (check-time horizon)
  (cond
    ((null quant) horizon)
    ((eq quant :bar)
     (if (null snap)
         (next-boundary horizon)
         (let ((lp (timeline-loop snap)))
           (if (and lp (>= horizon (car lp)))
               (let ((ls (car lp))
                     (le (cdr lp)))
                 (multiple-value-bind (pos pass) (elapsed->position snap horizon)
                   (multiple-value-bind (b bin blen)
                       (nami-patterns::snap-beats->bar-info snap pos)
                     (declare (ignore b))
                     (if (= bin 1)
                         horizon
                         (let ((next-bar (+ pos (- blen (- bin 1)))))
                           (if (< next-bar le)
                               (+ ls (* pass (- le ls)) (- next-bar ls))
                               (+ ls (* (1+ pass) (- le ls)))))))))
               (multiple-value-bind (b bin blen)
                   (nami-patterns::snap-beats->bar-info snap horizon)
                 (declare (ignore b))
                 (if (= bin 1)
                     horizon
                     (+ horizon (- blen (- bin 1)))))))))
    ((rationalp quant)
     (* quant (ceiling horizon quant)))
    (t (check-quant quant))))

;;; Loop-aware timeline transport: maps monotonic elapsed beats to engine
;;; seconds on an immutable TIMELINE-SNAPSHOT, repeating loop tempo segments
;;; across passes and offsetting by ORIGIN seconds.

(defstruct (timeline-transport (:constructor %make-timeline-transport
                                   (snapshot origin loop-start loop-end loop-len
                                             loop-start-sec loop-dur))
                               (:copier nil))
  (snapshot nil :read-only t)
  (origin 0 :read-only t)
  (loop-start nil :read-only t)
  (loop-end nil :read-only t)
  (loop-len nil :read-only t)
  (loop-start-sec nil :read-only t)
  (loop-dur nil :read-only t))

(defun make-timeline-transport (tl &key (origin 0))
  "Makes a loop-aware transport backed by an immutable snapshot of TL, with 0
elapsed beats at ORIGIN seconds (a real; exact rational by default)."
  (unless (realp origin)
    (check-time origin))
  (let* ((snap (timeline-snapshot tl))
         (lp (timeline-loop snap)))
    (if lp
        (let* ((ls (car lp))
               (le (cdr lp))
               (s-ls (beats->seconds snap ls))
               (s-le (beats->seconds snap le)))
          (%make-timeline-transport snap origin ls le (- le ls) s-ls (- s-le s-ls)))
        (%make-timeline-transport snap origin nil nil nil nil nil))))

(defmethod beats->seconds ((transport timeline-transport) beats)
  (check-time beats)
  (let ((snap (timeline-transport-snapshot transport))
        (origin (timeline-transport-origin transport))
        (ls (timeline-transport-loop-start transport)))
    (if (and ls (>= beats ls))
        (multiple-value-bind (pass rem)
            (floor (- beats ls) (timeline-transport-loop-len transport))
          (+ origin
             (timeline-transport-loop-start-sec transport)
             (* pass (timeline-transport-loop-dur transport))
             (- (beats->seconds snap (+ ls rem))
                (timeline-transport-loop-start-sec transport))))
        (+ origin (beats->seconds snap beats)))))

(defmethod seconds->beats ((transport timeline-transport) seconds)
  (unless (realp seconds)
    (check-time seconds))
  (let ((snap (timeline-transport-snapshot transport))
        (s (- seconds (timeline-transport-origin transport)))
        (ls (timeline-transport-loop-start transport)))
    (if (and ls (>= s (timeline-transport-loop-start-sec transport)))
        (let ((s-ls (timeline-transport-loop-start-sec transport))
              (loop-dur (timeline-transport-loop-dur transport))
              (loop-len (timeline-transport-loop-len transport)))
          (multiple-value-bind (pass rem-s)
              (floor (- s s-ls) loop-dur)
            (+ ls
               (* pass loop-len)
               (- (seconds->beats snap (+ s-ls rem-s)) ls))))
        (seconds->beats snap s))))
