(in-package #:nami-sound)

;;;; Non-destructive editing operations built on position maps and lazy evaluation.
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
follow through the position map.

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
      (make-remap-sound
       sound (list :trim a b)
       (if (plusp len)
           (list (make-pos-segment :out-start 0 :out-end len
                                   :source sound :in-start a :in-end b))
           '())
       len))))

(defun cut (sound start end)
  "Returns a new SOUND with the span [START, END) removed from SOUND.
Regions before START stay fixed, regions spanning [START, END) shorten, and
regions after END shift earlier.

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
    (let ((tail (- n b))
          (segs '()))
      (when (> a 0)
        (push (make-pos-segment :out-start 0 :out-end a
                                :source sound :in-start 0 :in-end a)
              segs))
      (when (> tail 0)
        (push (make-pos-segment :out-start a :out-end (+ a tail)
                                :source sound :in-start b :in-end n)
              segs))
      (make-remap-sound sound (list :cut a b) (nreverse segs) (+ a tail)))))

(defun copy (sound region-spec)
  "Extracts REGION-SPEC (a span, SELECTION, REGION, or region name) from SOUND
as a new SOUND version.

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
    (let ((segs '()))
      (when (> pos 0)
        (push (make-pos-segment :out-start 0 :out-end pos
                                :source sound :in-start 0 :in-end pos)
              segs))
      (when (> m 0)
        (push (make-pos-segment :out-start pos :out-end (+ pos m)
                                :source other :in-start 0 :in-end m)
              segs))
      (when (< pos n)
        (push (make-pos-segment :out-start (+ pos m) :out-end (+ n m)
                                :source sound :in-start pos :in-end n)
              segs))
      (make-remap-sound sound (list :insert pos m) (nreverse segs) (+ n m)))))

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
          (let ((segs '()))
            (when (> pos 0)
              (push (make-pos-segment :out-start 0 :out-end pos
                                      :source sound :in-start 0 :in-end pos)
                    segs))
            (when (> m 0)
              (push (make-pos-segment :out-start pos :out-end end-pos
                                      :source other :in-start 0 :in-end m)
                    segs))
            (when (< end-pos n)
              (push (make-pos-segment :out-start end-pos :out-end n
                                      :source sound :in-start end-pos :in-end n)
                    segs))
            (make-remap-sound sound (list :paste pos m) (nreverse segs) out-len))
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
        (let ((segs (remove nil
                            (list (when (> na 0)
                                    (make-pos-segment :out-start 0 :out-end na
                                                      :source a :in-start 0 :in-end na))
                                  (when (> nb 0)
                                    (make-pos-segment :out-start na :out-end out-len
                                                      :source b :in-start 0 :in-end nb))))))
          (make-remap-sound a (list :splice :crossfade 0) segs out-len))
        (let* ((xf-start (- na xf))
               (xf-end na)
               ;; Position map for annotation propagation: A covers [0, na), B covers [na-xf, out-len)
               (segs (remove nil
                             (list (when (> na 0)
                                     (make-pos-segment :out-start 0 :out-end na
                                                       :source a :in-start 0 :in-end na))
                                   (when (> nb 0)
                                     (make-pos-segment :out-start xf-start :out-end out-len
                                                       :source b :in-start 0 :in-end nb))))))
          (multiple-value-bind (regs marks lbls) (propagate-annotations a segs)
            (multiple-value-bind (eff-meta eff-loops) (propagate-metadata a segs)
              (make-local-sound
               a (list :splice :crossfade crossfade)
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
               :frames out-len
               :metadata eff-meta
               :loop-tracks eff-loops
               :regions regs :marks marks :labels lbls)))))))

(defun join-sounds (sounds &key (crossfade 0))
  "Concatenates a non-empty list of compatible SOUNDS in order. When CROSSFADE
is 0 (default), joins cleanly via a single position map; when positive, uses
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
        (let ((segs '())
              (cursor 0))
          (dolist (s sounds)
            (let ((n (sound-frames s)))
              (when (> n 0)
                (push (make-pos-segment :out-start cursor :out-end (+ cursor n)
                                        :source s :in-start 0 :in-end n)
                      segs)
                (incf cursor n))))
          (make-remap-sound first-s (list :join-sounds (length sounds)) (nreverse segs) cursor))
        (reduce (lambda (acc next) (splice acc next :crossfade crossfade)) sounds))))

(defun mix (sounds &key gains)
  "Mixes a non-empty list of compatible SOUNDS by summing their samples (length
is the maximum of the inputs). Optional GAINS is a list of linear scale factors
(one per sound, default 1.0).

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
    (let ((segs (loop for s in sounds
                      when (> (sound-frames s) 0)
                        collect (make-pos-segment :out-start 0 :out-end (sound-frames s)
                                                  :source s :in-start 0 :in-end (sound-frames s)))))
      (multiple-value-bind (regs marks lbls) (propagate-annotations first-s segs)
        (multiple-value-bind (eff-meta eff-loops) (propagate-metadata first-s segs)
          (make-local-sound
           first-s (list :mix (length sounds) :gains glist)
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
           :frames out-len
           :metadata eff-meta
           :loop-tracks eff-loops
           :regions regs :marks marks :labels lbls))))))

(defun overlay (base other &key (at 0) (gain 1.0d0))
  "Overlays OTHER (scaled by linear GAIN, default 1.0) onto BASE starting at
time or sample offset AT, extending the output length if needed.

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
         (out-len (max nb (+ off no)))
         (segs (remove nil
                       (list (when (> nb 0)
                               (make-pos-segment :out-start 0 :out-end nb
                                                 :source base :in-start 0 :in-end nb))
                             (when (> no 0)
                               (make-pos-segment :out-start off :out-end (+ off no)
                                                 :source other :in-start 0 :in-end no))))))
    (multiple-value-bind (regs marks lbls) (propagate-annotations base segs)
      (multiple-value-bind (eff-meta eff-loops) (propagate-metadata base segs)
        (make-local-sound
         base (list :overlay :at off :gain g)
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
         :frames out-len
         :metadata eff-meta
         :loop-tracks eff-loops
         :regions regs :marks marks :labels lbls)))))

(defun repeat (sound count)
  "Repeats SOUND COUNT times (a non-negative integer) via a position map.

Examples:
(let ((s (make-sound-from-arrays #(1.0d0 2.0d0) :format :f64)))
  (aref (sound-samples (repeat s 3)) 0))
=> #(1.0d0 2.0d0 1.0d0 2.0d0 1.0d0 2.0d0)"
  (check-type sound sound)
  (check-type count (integer 0))
  (let* ((n (sound-frames sound))
         (segs (if (and (> n 0) (> count 0))
                   (loop for k below count
                         collect (make-pos-segment :out-start (* k n)
                                                   :out-end (* (1+ k) n)
                                                   :source sound
                                                   :in-start 0 :in-end n))
                   '())))
    (make-remap-sound sound (list :repeat count) segs (* n count))))

(defun loop-sound (sound duration)
  "Loops SOUND to exact DURATION (seconds or NAMI:SAMPLES) via a position map.

Examples:
(let ((s (make-sound-from-arrays #(1.0d0 2.0d0 3.0d0) :format :f64)))
  (aref (sound-samples (loop-sound s (nami:samples 5))) 0))
=> #(1.0d0 2.0d0 3.0d0 1.0d0 2.0d0)"
  (check-type sound sound)
  (let* ((n (sound-frames sound))
         (target (time->frames duration (sound-rate sound))))
    (when (and (> target 0) (zerop n))
      (error 'sound-error :message "loop-sound: cannot loop an empty sound to positive duration."))
    (let ((segs '())
          (cursor 0))
      (loop while (< cursor target)
            do (let ((take (min n (- target cursor))))
                 (push (make-pos-segment :out-start cursor
                                         :out-end (+ cursor take)
                                         :source sound
                                         :in-start 0 :in-end take)
                       segs)
                 (incf cursor take)))
      (make-remap-sound sound (list :loop-sound target) (nreverse segs) target))))

(defun reverse-sound (sound &key region (crossfade *default-crossfade*))
  "Reverses SOUND (or REGION when supplied, spliced with CROSSFADE) via a
reversed position map.

Examples:
(let ((s (make-sound-from-arrays #(1.0d0 2.0d0 3.0d0) :format :f64)))
  (aref (sound-samples (reverse-sound s)) 0))
=> #(3.0d0 2.0d0 1.0d0)"
  (check-type sound sound)
  (if region
      (apply-to-region sound region #'reverse-sound :crossfade crossfade)
      (let ((n (sound-frames sound)))
        (make-remap-sound
         sound '(:reverse-sound)
         (if (plusp n)
             (list (make-pos-segment :out-start 0 :out-end n
                                     :source sound :in-start 0 :in-end n
                                     :reversed-p t))
             '())
         n))))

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
    (if (zerop xf)
        (let ((segs '())
              (cursor 0))
          (loop for (a b) on pts while b
                do (cond
                     ((< a b)
                      (let ((len (- b a)))
                        (push (make-pos-segment :out-start cursor :out-end (+ cursor len)
                                                :source sound :in-start a :in-end b
                                                :reversed-p nil)
                              segs)
                        (incf cursor len)))
                     ((> a b)
                      (let ((len (- a b)))
                        (push (make-pos-segment :out-start cursor :out-end (+ cursor len)
                                                :source sound :in-start b :in-end a
                                                :reversed-p t)
                              segs)
                        (incf cursor len)))))
          (make-remap-sound sound (list :zigzag pts) (nreverse segs) cursor))
        (let ((pieces
                (loop for (a b) on pts while b
                      unless (= a b)
                        collect (if (< a b)
                                    (trim sound (engine:samples a) (engine:samples b))
                                    (reverse-sound (trim sound (engine:samples b) (engine:samples a)))))))
          (if pieces
              (join-sounds pieces :crossfade crossfade)
              (trim sound (engine:samples 0) (engine:samples 0)))))))

(defun iterate (sound count &key (delay nil) (gain-decay 1.0d0) (jitter 0) (seed 20261220))
  "CDP-style iterate: repeats SOUND COUNT times with onset spacing DELAY
(seconds or NAMI:SAMPLES; defaults to SOUND's length), per-iteration linear
amplitude multiplier GAIN-DECAY (default 1.0), and optional deterministic
onset JITTER (max random shift in seconds or NAMI:SAMPLES).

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
           (out-len (reduce #'max instances :key (lambda (p) (+ (car p) n))))
           (segs (loop for (off . nil) in instances
                       collect (make-pos-segment :out-start off :out-end (+ off n)
                                                 :source sound :in-start 0 :in-end n))))
      (multiple-value-bind (regs marks lbls) (propagate-annotations sound segs)
        (multiple-value-bind (eff-meta eff-loops) (propagate-metadata sound segs)
          (make-local-sound
           sound (list :iterate count :delay step :gain-decay decay :jitter jit)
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
           :frames out-len
           :metadata eff-meta
           :loop-tracks eff-loops
           :regions regs :marks marks :labels lbls))))))
