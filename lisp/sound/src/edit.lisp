(in-package #:nami-sound)

;;;; Non-destructive editing operations built on segment maps and lazy evaluation.
;;;; Operations are verb-first (reverse-sound, loop-sound, join-sounds).

(defun %check-compatible (a b op-name)
  (unless (= (sound-rate a) (sound-rate b))
    (error 'sound-error
           :message (format nil "~A: sample-rate mismatch (~D Hz vs ~D Hz)."
                            op-name (sound-rate a) (sound-rate b))))
  (unless (= (sound-channels a) (sound-channels b))
    (error 'sound-error
           :message (format nil "~A: channel count mismatch (~D vs ~D)."
                            op-name (sound-channels a) (sound-channels b)))))

(defun trim (sound start end)
  "Returns a new SOUND containing only the span [START, END) of SOUND.
START and END may be seconds or (NAMI:SAMPLES n). Regions, marks, and labels
follow their audio.

Examples:
(let ((s (make-sound-from-arrays #(10.0d0 20.0d0 30.0d0 40.0d0) :format :f64)))
  (aref (sound-samples (trim s (nami:samples 1) (nami:samples 3))) 0))
=> #(20.0d0 30.0d0)"
  (check-type sound sound)
  (let* ((sr (sound-rate sound))
         (a (time->frames start sr))
         (b (time->frames end sr))
         (n (sound-frames sound)))
    (unless (<= 0 a b n)
      (error 'invalid-region :region-spec (list start end)
                             :message (format nil "trim: [~D, ~D) out of bounds for ~D frames." a b n)))
    (let ((len (- b a)))
      (make-remap-sound sound (list :trim a b) (%segment sound a b 0) len))))

(defun cut (sound start end)
  "Returns a new SOUND with the span [START, END) removed from SOUND.
Regions before START stay fixed, regions spanning [START, END) shorten, and
regions after END shift earlier. A file loop that's cut into is dropped with a
warning.

Examples:
(let ((s (make-sound-from-arrays #(10.0d0 20.0d0 30.0d0 40.0d0) :format :f64)))
  (aref (sound-samples (cut s (nami:samples 1) (nami:samples 3))) 0))
=> #(10.0d0 40.0d0)"
  (check-type sound sound)
  (let* ((sr (sound-rate sound))
         (a (time->frames start sr))
         (b (time->frames end sr))
         (n (sound-frames sound)))
    (unless (<= 0 a b n)
      (error 'invalid-region :region-spec (list start end)
                             :message (format nil "cut: [~D, ~D) out of bounds for ~D frames." a b n)))
    (make-remap-sound sound (list :cut a b)
                      (append (%segment sound 0 a 0) (%segment sound b n a))
                      (+ a (- n b)))))

(defun copy (sound region-spec)
  "Extracts REGION-SPEC (a span, SELECTION, REGION, or region name) from SOUND
as a new SOUND version. If it's limited to some channels, the result has only
those, in the order of its list: as written for a SELECTION, and ascending for a
REGION.

Examples:
(let* ((s (add-region (make-sound-from-arrays #(1.0d0 2.0d0 3.0d0 4.0d0) :format :f64)
                      :mid (nami:samples 1) (nami:samples 3))))
  (aref (sound-samples (copy s :mid)) 0))
=> #(2.0d0 3.0d0)"
  (check-type sound sound)
  (multiple-value-bind (a b ch) (resolve-region sound region-spec)
    (let ((sliced (trim sound (engine:samples a) (engine:samples b))))
      (if ch
          (let ((nch (length ch)))
            (make-local-sound
             sliced (list :copy region-spec)
             (identity-map sliced :kept t :channel-map (map 'vector #'list ch))
             (lambda (in start end)
               (declare (ignore start end))
               (let ((out (make-array nch)))
                 (loop for dst-c from 0
                       for src-c in ch
                       do (setf (aref out dst-c) (aref in src-c)))
                 out))
             :channels nch))
          sliced))))

(defun insert (sound other at)
  "Inserts SOUND OTHER into SOUND at time or sample position AT, shifting
everything at or after AT later by (SOUND-FRAMES OTHER).

Examples:
(let ((a (make-sound-from-arrays #(1.0d0 2.0d0) :format :f64))
      (b (make-sound-from-arrays #(9.0d0) :format :f64)))
  (aref (sound-samples (insert a b (nami:samples 1))) 0))
=> #(1.0d0 9.0d0 2.0d0)"
  (check-type sound sound)
  (check-type other sound)
  (%check-compatible sound other "insert")
  (let* ((n (sound-frames sound))
         (m (sound-frames other))
         (pos (time->frames at (sound-rate sound))))
    (unless (<= 0 pos n)
      (error 'invalid-region :region-spec at
                             :message (format nil "insert: position ~D out of bounds [0, ~D]." pos n)))
    (make-remap-sound sound (list :insert pos m)
                      (append (%segment sound 0 pos 0)
                              (%segment other 0 m pos)
                              (%segment sound pos n (+ pos m)))
                      (+ n m))))

(defun paste (sound other at &key (crossfade 0))
  "Pastes OTHER over SOUND starting at AT (overwriting frames [AT, AT+M) and
extending SOUND if AT+M exceeds its length). Optional CROSSFADE (seconds or
NAMI:SAMPLES, default 0) crossfades at the paste edges.

Examples:
(let ((a (make-sound-from-arrays #(1.0d0 2.0d0 3.0d0 4.0d0) :format :f64))
      (b (make-sound-from-arrays #(8.0d0 9.0d0) :format :f64)))
  (aref (sound-samples (paste a b (nami:samples 1))) 0))
=> #(1.0d0 8.0d0 9.0d0 4.0d0)"
  (check-type sound sound)
  (check-type other sound)
  (%check-compatible sound other "paste")
  (let* ((sr (sound-rate sound))
         (n (sound-frames sound))
         (m (sound-frames other))
         (pos (time->frames at sr))
         (xf (time->frames crossfade sr)))
    (unless (<= 0 pos n)
      (error 'invalid-region :region-spec at
                             :message (format nil "paste: position ~D out of bounds [0, ~D]." pos n)))
    (let ((end-pos (+ pos m))
          (out-len (max n (+ pos m))))
      (if (zerop xf)
          (make-remap-sound sound (list :paste pos m)
                            (append (%segment sound 0 pos 0)
                                    (%segment other 0 m pos)
                                    (%segment sound end-pos n end-pos))
                            out-len)
          (apply-to-region sound
                           (list (engine:samples pos) (engine:samples (min n end-pos)))
                           (lambda (sub) (declare (ignore sub)) other)
                           :crossfade crossfade)))))

(defun splice (a b &key (crossfade *default-crossfade*))
  "Joins sounds A and B with an overlapping raised-cosine crossfade of
CROSSFADE seconds (or NAMI:SAMPLES; default *DEFAULT-CROSSFADE* = 10 ms).
Total length is (+ (SOUND-FRAMES A) (SOUND-FRAMES B) (- xf)).

Examples:
(let ((a (make-sound-from-arrays #(1.0d0 1.0d0) :format :f64))
      (b (make-sound-from-arrays #(2.0d0 2.0d0) :format :f64)))
  (aref (sound-samples (splice a b :crossfade 0)) 0))
=> #(1.0d0 1.0d0 2.0d0 2.0d0)"
  (check-type a sound)
  (check-type b sound)
  (%check-compatible a b "splice")
  (let* ((sr (sound-rate a))
         (na (sound-frames a))
         (nb (sound-frames b))
         (nch (sound-channels a))
         (xf (min (time->frames crossfade sr) na nb))
         (out-len (+ na nb (- xf))))
    (if (zerop xf)
        (make-remap-sound a (list :splice :crossfade 0)
                          (append (%segment a 0 na 0) (%segment b 0 nb na)) out-len)
        (let* ((xf-start (- na xf))
               (xf-end na))
          (make-local-sound
           a (list :splice :crossfade crossfade)
           (list (%segment a 0 na 0 :kept t) (%segment b 0 nb xf-start :kept t))
           (lambda (in-unused start end)
             (declare (ignore in-unused))
             (let* ((n (- end start))
                    (out (allocate-f64-channels nch n)))
               ;; 1. Pure A: [0, xf-start)
               (let ((p (max start 0)) (q (min end xf-start)))
                 (when (< p q)
                   (let ((ch (pull-frames a p q)))
                     (dotimes (c nch)
                       (replace (aref out c) (aref ch c) :start1 (- p start) :end1 (- q start))))))
               ;; 2. Crossfade overlap: [xf-start, xf-end)
               (let ((p (max start xf-start)) (q (min end xf-end)))
                 (when (< p q)
                   (let* ((len (- q p))
                          (ca (pull-frames a p q))
                          (cb (pull-frames b (- p xf-start) (- q xf-start))))
                     (dotimes (c nch)
                       (let ((dst (aref out c))
                             (va (aref ca c))
                             (vb (aref cb c)))
                         (dotimes (i len)
                           (let* ((pos (+ p i))
                                  (u (/ (float (+ 0.5d0 (- pos xf-start)) 1.0d0) (float xf 1.0d0)))
                                  (w (%raised-cosine u)))
                             (setf (aref dst (- pos start))
                                   (+ (* (- 1.0d0 w) (aref va i)) (* w (aref vb i)))))))))))
               ;; 3. Pure B: [xf-end, out-len)
               (let ((p (max start xf-end)) (q (min end out-len)))
                 (when (< p q)
                   (let ((ch (pull-frames b (- p xf-start) (- q xf-start))))
                     (dotimes (c nch)
                       (replace (aref out c) (aref ch c) :start1 (- p start) :end1 (- q start))))))
               out))
           :pull-parent-p nil
           :frames out-len)))))

(defun join-sounds (sounds &key (crossfade 0))
  "Concatenates a non-empty list of compatible SOUNDS in order. When CROSSFADE
is 0 (default), joins cleanly in a single step; when positive, uses
overlapping raised-cosine crossfades of CROSSFADE seconds.

Examples:
(let ((a (make-sound-from-arrays #(1.0d0 2.0d0) :format :f64))
      (b (make-sound-from-arrays #(3.0d0 4.0d0) :format :f64)))
  (aref (sound-samples (join-sounds (list a b))) 0))
=> #(1.0d0 2.0d0 3.0d0 4.0d0)"
  (unless (and (listp sounds) (not (null sounds)))
    (error 'sound-error :message "join-sounds requires a non-empty list of sounds."))
  (when (= (length sounds) 1)
    (return-from join-sounds (first sounds)))
  (let* ((first-s (first sounds))
         (xf (time->frames crossfade (sound-rate first-s))))
    (dolist (s (rest sounds))
      (%check-compatible first-s s "join-sounds"))
    (if (zerop xf)
        (let ((cursor 0))
          (make-remap-sound first-s (list :join-sounds (length sounds))
                            (loop for s in sounds
                                  append (%segment s 0 (sound-frames s) cursor)
                                  do (incf cursor (sound-frames s)))
                            (reduce #'+ sounds :key #'sound-frames)))
        (reduce (lambda (acc next) (splice acc next :crossfade crossfade)) sounds))))

(defun mix (sounds &key gains)
  "Mixes a non-empty list of compatible SOUNDS by summing their samples (length
is the maximum of the inputs). Optional GAINS is a list of linear scale factors
(one per sound, default 1.0). The regions of each sound are tracked separately.

Examples:
(let ((a (make-sound-from-arrays #(0.25d0 0.5d0) :format :f64))
      (b (make-sound-from-arrays #(0.5d0 -0.25d0) :format :f64)))
  (aref (sound-samples (mix (list a b))) 0))
=> #(0.75d0 0.25d0)"
  (unless (and (listp sounds) (not (null sounds)))
    (error 'sound-error :message "mix requires a non-empty list of sounds."))
  (let* ((first-s (first sounds))
         (nch (sound-channels first-s))
         (out-len (reduce #'max sounds :key #'sound-frames))
         (glist (if gains
                    (progn
                      (unless (= (length gains) (length sounds))
                        (error 'sound-error :message "mix: GAINS length must match SOUNDS length."))
                      (mapcar (lambda (g) (float g 1.0d0)) gains))
                    (make-list (length sounds) :initial-element 1.0d0))))
    (dolist (s (rest sounds))
      (%check-compatible first-s s "mix"))
    (make-local-sound
     first-s (list :mix (length sounds) :gains glist)
     (loop for s in sounds
           for g in glist
           collect (%segment s 0 (sound-frames s) 0 :kept (= g 1.0d0)))
     (lambda (in-unused start end)
       (declare (ignore in-unused))
       (let* ((n (- end start))
              (out (allocate-f64-channels nch n)))
         (loop for s in sounds
               for g in glist
               for slen = (sound-frames s)
               for a = (max start 0)
               for b = (min end slen)
               when (< a b)
                 do (let ((ch (pull-frames s a b))
                          (len (- b a))
                          (dst-off (- a start)))
                      (dotimes (c nch)
                        (let ((dst (aref out c))
                              (src (aref ch c)))
                          (declare (type (simple-array double-float (*)) dst src))
                          (dotimes (i len)
                            (incf (aref dst (+ dst-off i)) (* g (aref src i))))))))
         out))
     :pull-parent-p nil
     :frames out-len)))

(defun overlay (base other &key (at 0) (gain 1.0d0))
  "Overlays OTHER (scaled by linear GAIN, default 1.0) onto BASE starting at
time or sample offset AT, extending the output length if needed. Regions of
OTHER are tracked separately and never join those of BASE, even if both are the
same sound (compare REPEAT).

Examples:
(let ((a (make-sound-from-arrays #(1.0d0 1.0d0 1.0d0) :format :f64))
      (b (make-sound-from-arrays #(0.5d0 0.5d0) :format :f64)))
  (aref (sound-samples (overlay a b :at (nami:samples 1))) 0))
=> #(1.0d0 1.5d0 1.5d0)"
  (check-type base sound)
  (check-type other sound)
  (%check-compatible base other "overlay")
  (let* ((sr (sound-rate base))
         (nch (sound-channels base))
         (nb (sound-frames base))
         (no (sound-frames other))
         (off (time->frames at sr))
         (g (float gain 1.0d0))
         (out-len (max nb (+ off no))))
    (make-local-sound
     base (list :overlay :at off :gain g)
     (list (%segment base 0 nb 0 :kept t)
           (%segment other 0 no off :kept (= g 1.0d0)))
     (lambda (in-unused start end)
       (declare (ignore in-unused))
       (let* ((n (- end start))
              (out (allocate-f64-channels nch n)))
         ;; Base
         (let ((a (max start 0)) (b (min end nb)))
           (when (< a b)
             (let ((ch (pull-frames base a b)))
               (dotimes (c nch)
                 (replace (aref out c) (aref ch c) :start1 (- a start) :end1 (- b start))))))
         ;; Other shifted by off
         (let ((a (max start off)) (b (min end (+ off no))))
           (when (< a b)
             (let ((ch (pull-frames other (- a off) (- b off)))
                   (len (- b a))
                   (dst-off (- a start)))
               (dotimes (c nch)
                 (let ((dst (aref out c))
                       (src (aref ch c)))
                   (declare (type (simple-array double-float (*)) dst src))
                   (dotimes (i len)
                     (incf (aref dst (+ dst-off i)) (* g (aref src i)))))))))
         out))
     :pull-parent-p nil
     :frames out-len)))

(defun repeat (sound count)
  "Repeats SOUND COUNT times (a non-negative integer). Each copy keeps its own
regions. The copies are one after another in a single sound, so a cut from
inside one copy to a later position in the next leaves one region; copies made
by OVERLAY, MIX or ITERATE stay separate.

Examples:
(let ((s (make-sound-from-arrays #(1.0d0 2.0d0) :format :f64)))
  (aref (sound-samples (repeat s 3)) 0))
=> #(1.0d0 2.0d0 1.0d0 2.0d0 1.0d0 2.0d0)"
  (check-type sound sound)
  (check-type count (integer 0))
  (let ((n (sound-frames sound)))
    (make-remap-sound sound (list :repeat count)
                      (loop for k below count append (%segment sound 0 n (* k n)))
                      (* n count))))

(defun loop-sound (sound duration)
  "Loops SOUND to exact DURATION (seconds or NAMI:SAMPLES).

Examples:
(let ((s (make-sound-from-arrays #(1.0d0 2.0d0 3.0d0) :format :f64)))
  (aref (sound-samples (loop-sound s (nami:samples 5))) 0))
=> #(1.0d0 2.0d0 3.0d0 1.0d0 2.0d0)"
  (check-type sound sound)
  (let* ((n (sound-frames sound))
         (target (time->frames duration (sound-rate sound))))
    (when (and (> target 0) (zerop n))
      (error 'sound-error :message "loop-sound: cannot loop an empty sound to positive duration."))
    (make-remap-sound sound (list :loop-sound target)
                      (when (plusp n)
                        (loop for at from 0 below target by n
                              append (%segment sound 0 (min n (- target at)) at)))
                      target)))

(defun reverse-sound (sound &key region (crossfade *default-crossfade*))
  "Reverses SOUND (or REGION when supplied, spliced with CROSSFADE).

Examples:
(let ((s (make-sound-from-arrays #(1.0d0 2.0d0 3.0d0) :format :f64)))
  (aref (sound-samples (reverse-sound s)) 0))
=> #(3.0d0 2.0d0 1.0d0)"
  (check-type sound sound)
  (if region
      (apply-to-region sound region #'reverse-sound :crossfade crossfade)
      (let ((n (sound-frames sound)))
        (make-remap-sound sound '(:reverse-sound) (%segment sound 0 n 0 :reversed-p t) n))))

(defun zigzag (sound times &key (crossfade 0))
  "CDP-style zigzag extension: walks through SOUND along the list of time
positions TIMES (seconds or NAMI:SAMPLES, at least 2 points), reading forward
when T_i < T_{i+1} and reversed when T_i > T_{i+1}. Optional CROSSFADE blends
the turning points.

Examples:
(let ((s (make-sound-from-arrays #(0.0d0 1.0d0 2.0d0 3.0d0) :format :f64)))
  (aref (sound-samples (zigzag s (list (nami:samples 0) (nami:samples 3) (nami:samples 1)))) 0))
=> #(0.0d0 1.0d0 2.0d0 2.0d0 1.0d0)"
  (check-type sound sound)
  (unless (and (listp times) (>= (length times) 2))
    (error 'sound-error :message "zigzag requires a list of at least 2 time positions."))
  (let* ((sr (sound-rate sound))
         (n (sound-frames sound))
         (pts (mapcar (lambda (x) (time->frames x sr)) times))
         (xf (time->frames crossfade sr)))
    (dolist (p pts)
      (unless (<= 0 p n)
        (error 'invalid-region :region-spec times
                               :message (format nil "zigzag: position ~D out of bounds [0, ~D]." p n))))
    (let* ((legs (loop for (a b) on pts while b
                       unless (= a b) collect (list (min a b) (max a b) (> a b))))
           (op (append (list :zigzag pts) (when (plusp xf) (list :crossfade xf))))
           (at 0)
           ;; Each leg starts its crossfade before the end of what's there so far.
           (segments (loop for (a b reversed) in legs
                           for start = (max 0 (- at (min xf at (- b a))))
                           collect (%segment sound a b start :reversed-p reversed :kept t)
                           do (setf at (+ start (- b a))))))
      (if (zerop xf)
          (make-remap-sound sound op (reduce #'append segments) at)
          ;; JOINED is only there for its audio; SEGMENTS say what became of loops.
          (%as-one-edit (sound)
            (let ((joined (when legs
                            (join-sounds (loop for (a b reversed) in legs
                                               for leg = (%subsound-slice sound a b)
                                               collect (if reversed (reverse-sound leg) leg))
                                         :crossfade crossfade))))
              (make-local-sound sound op segments
                                (lambda (in start end)
                                  (declare (ignore in))
                                  (pull-frames joined start end))
                                :pull-parent-p nil
                                :frames at)))))))

(defun iterate (sound count &key (delay nil) (gain-decay 1.0d0) (jitter 0) (seed 20261220))
  "CDP-style iterate: repeats SOUND COUNT times with onset spacing DELAY
(seconds or NAMI:SAMPLES; defaults to SOUND's length), per-iteration linear
amplitude multiplier GAIN-DECAY (default 1.0), and optional deterministic
onset JITTER (max random shift in seconds or NAMI:SAMPLES). The copies are
added together, so the regions of each are tracked separately (compare REPEAT).
With the default spacing, gain and jitter it's the same as REPEAT.

Examples:
(let ((s (make-sound-from-arrays #(1.0d0 1.0d0) :format :f64)))
  (aref (sound-samples (iterate s 3 :gain-decay 0.5d0)) 0))
=> #(1.0d0 1.0d0 0.5d0 0.5d0 0.25d0 0.25d0)"
  (check-type sound sound)
  (check-type count (integer 0))
  (let* ((sr (sound-rate sound))
         (n (sound-frames sound))
         (nch (sound-channels sound))
         (step (if delay (time->frames delay sr) n))
         (jit (time->frames jitter sr))
         (decay (float gain-decay 1.0d0))
         (seed64 (logand (if (integerp seed) seed 20261220) #xFFFFFFFFFFFFFFFF)))
    (when (or (zerop count) (zerop n))
      (return-from iterate (trim sound (engine:samples 0) (engine:samples 0))))
    (when (and (= step n) (= decay 1.0d0) (zerop jit))
      (return-from iterate (repeat sound count)))
    ;; Compute deterministic (onset . gain) for each iteration
    (let* ((instances
             (loop for k below count
                   for base-off = (* k step)
                   for j = (if (and (> k 0) (> jit 0))
                               (let ((u (%u64->unit-double (%splitmix64 (logand (+ seed64 k) #xFFFFFFFFFFFFFFFF)))))
                                 (round (* (- (* 2.0d0 u) 1.0d0) jit)))
                               0)
                   for off = (max 0 (+ base-off j))
                   for g = (expt decay k)
                   collect (cons off g)))
           (out-len (reduce #'max instances :key (lambda (p) (+ (car p) n)))))
      (make-local-sound
       sound (list :iterate count :delay step :gain-decay decay :jitter jit)
       (loop for (off . g) in instances
             collect (%segment sound 0 n off :kept (= g 1.0d0)))
       (lambda (in-unused start end)
         (declare (ignore in-unused))
         (let* ((len (- end start))
                (out (allocate-f64-channels nch len)))
           (dolist (inst instances out)
             (let* ((off (car inst))
                    (g (cdr inst))
                    (a (max start off))
                    (b (min end (+ off n))))
               (when (< a b)
                 (let ((ch (pull-frames sound (- a off) (- b off)))
                       (olen (- b a))
                       (dst-off (- a start)))
                   (dotimes (c nch)
                     (let ((dst (aref out c))
                           (src (aref ch c)))
                       (declare (type (simple-array double-float (*)) dst src))
                       (dotimes (i olen)
                         (incf (aref dst (+ dst-off i)) (* g (aref src i))))))))))))
       :pull-parent-p nil
       :frames out-len))))
