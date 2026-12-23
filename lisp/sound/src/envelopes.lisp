(in-package #:nami-sound)

;;;; Breakpoint envelopes: plain (levels times curves) struct matching
;;;; docs/spec.md's (env levels times ...) convention, plus extraction,
;;;; imposition, and warping.

(defstruct (envelope (:constructor %make-envelope)
                     (:predicate envelope-p))
  "A breakpoint envelope represented by LEVELS (N+1 reals), TIMES (N segment
durations in seconds), and CURVES (N curve descriptors: :LINEAR, :COSINE,
:EXP, :LOG, :STEP, or numeric curvature).

Examples:
(let ((e (make-envelope '(0 1 0) '(0.5 0.5))))
  (list (envelope-p e) (envelope-duration e)))
=> (T 1.0d0)"
  (levels #() :type (simple-array double-float (*)) :read-only t)
  (times #() :type (simple-array double-float (*)) :read-only t)
  (curves #() :type simple-vector :read-only t)
  (cum-times #() :type (simple-array double-float (*)) :read-only t))

(setf (documentation 'envelope-p 'function)
      "Returns T if OBJECT is an ENVELOPE, else NIL.

Examples:
(envelope-p (make-envelope '(0 1) '(1)))
=> T"
      (documentation 'envelope-levels 'function)
      "Returns the vector of breakpoint levels of ENVELOPE.

Examples:
(envelope-levels (make-envelope '(0 1 0) '(0.5 0.5)))
=> #(0.0d0 1.0d0 0.0d0)"
      (documentation 'envelope-times 'function)
      "Returns the vector of segment durations (in seconds) of ENVELOPE.

Examples:
(envelope-times (make-envelope '(0 1 0) '(0.25 0.75)))
=> #(0.25d0 0.75d0)"
      (documentation 'envelope-curves 'function)
      "Returns the vector of per-segment curve descriptors of ENVELOPE.

Examples:
(envelope-curves (make-envelope '(0 1 0) '(0.5 0.5) :curves :cosine))
=> #(:COSINE :COSINE)")

(defun make-envelope (levels times &key (curves :linear))
  "Constructs an ENVELOPE from LEVELS (sequence of N+1 reals), TIMES (sequence
of N non-negative durations in seconds), and CURVES (a single curve descriptor
or sequence of N curve descriptors; default :LINEAR).

Examples:
(envelope-at (make-envelope '(0 1 0) '(1 1)) 0.5d0)
=> 0.5d0"
  (let* ((n-lvls (length levels))
         (n-segs (length times)))
    (unless (and (>= n-lvls 1) (= n-lvls (1+ n-segs)))
      (error 'sound-error
             :message (format nil "make-envelope: LEVELS length (~D) must equal (1+ (length TIMES)) (~D)."
                              n-lvls n-segs)))
    (let ((lv (make-array n-lvls :element-type 'double-float))
          (tv (make-array n-segs :element-type 'double-float))
          (cv (make-array n-segs))
          (cum (make-array n-lvls :element-type 'double-float :initial-element 0.0d0)))
      (dotimes (i n-lvls)
        (setf (aref lv i) (float (elt levels i) 1.0d0)))
      (let ((acc 0.0d0))
        (dotimes (i n-segs)
          (let ((dt (float (elt times i) 1.0d0)))
            (when (< dt 0.0d0)
              (error 'sound-error :message (format nil "make-envelope: negative segment time ~A." dt)))
            (setf (aref tv i) dt)
            (incf acc dt)
            (setf (aref cum (1+ i)) acc))))
      (cond
        ((or (symbolp curves) (realp curves))
         (fill cv curves))
        ((and (typep curves 'sequence) (= (length curves) n-segs))
         (dotimes (i n-segs)
           (setf (aref cv i) (elt curves i))))
        (t
         (error 'sound-error
                :message (format nil "make-envelope: CURVES must be a curve or sequence of length ~D, got ~S."
                                 n-segs curves))))
      (%make-envelope :levels lv :times tv :curves cv :cum-times cum))))

(defun envelope-duration (env)
  "Returns the total duration of ENVELOPE in seconds as a double-float.

Examples:
(envelope-duration (make-envelope '(0 1 0) '(0.25 0.75)))
=> 1.0d0"
  (check-type env envelope)
  (let ((cum (envelope-cum-times env)))
    (aref cum (1- (length cum)))))

(defun envelope-at (env time)
  "Evaluates ENVELOPE at TIME seconds (double-float), clamping outside [0, duration].

Examples:
(envelope-at (make-envelope '(0 1 0) '(0.5 0.5)) 0.25d0)
=> 0.5d0"
  (check-type env envelope)
  (let* ((tsec (float time 1.0d0))
         (lv (envelope-levels env))
         (tv (envelope-times env))
         (cv (envelope-curves env))
         (cum (envelope-cum-times env))
         (n-segs (length tv)))
    (cond
      ((or (zerop n-segs) (<= tsec 0.0d0)) (aref lv 0))
      ((>= tsec (aref cum n-segs)) (aref lv n-segs))
      (t
       ;; Binary search for segment i with cum[i] <= tsec < cum[i+1]
       (let ((lo 0) (hi (1- n-segs)))
         (loop while (< lo hi)
               do (let ((mid (ash (+ lo hi 1) -1)))
                    (if (<= (aref cum mid) tsec)
                        (setf lo mid)
                        (setf hi (1- mid)))))
         (let* ((dt (aref tv lo))
                (y0 (aref lv lo))
                (y1 (aref lv (1+ lo)))
                (curve (aref cv lo)))
           (if (zerop dt)
               y1
               (let ((u (/ (- tsec (aref cum lo)) dt)))
                 (if (eq curve :step)
                     y0
                     (+ y0 (* (- y1 y0) (%fade-curve u curve))))))))))))

(defun extract-envelope (sound &key (follower :rms) (window 0.02d0) (hop 0.01d0)
                                 (attack 0.005d0) (release 0.05d0))
  "Extracts an amplitude ENVELOPE from SOUND. FOLLOWER may be :RMS (default),
:PEAK, or :AR (attack/release follower). WINDOW, HOP, ATTACK, and RELEASE are
in seconds (or NAMI:SAMPLES).

Examples:
(let* ((s (make-sound-from-arrays (make-array 4800 :element-type 'double-float :initial-element 0.5d0)
                                  :sample-rate 48000 :format :f64))
       (e (extract-envelope s :follower :peak :window 0.01d0 :hop 0.01d0)))
  (envelope-at e 0.05d0))
=> 0.5d0"
  (check-type sound sound)
  (let* ((sr (sound-rate sound))
         (n (sound-frames sound))
         (nch (sound-channels sound))
         (win-f (max 1 (time->frames window sr)))
         (hop-f (max 1 (time->frames hop sr)))
         (ch (pull-frames sound 0 n)))
    (when (zerop n)
      (return-from extract-envelope (make-envelope '(0.0d0) '())))
    (ecase follower
      ((:rms :peak)
       (let ((pts '())
             (ts '()))
         (loop for pos from 0 below n by hop-f
               for w-end = (min n (+ pos win-f))
               for w-len = (- w-end pos)
               do (let ((val 0.0d0))
                    (if (eq follower :peak)
                        (dotimes (c nch)
                          (let ((v (aref ch c)))
                            (loop for i from pos below w-end
                                  for a = (abs (aref v i))
                                  when (> a val) do (setf val a))))
                        (let ((sum-sq 0.0d0))
                          (dotimes (c nch)
                            (let ((v (aref ch c)))
                              (loop for i from pos below w-end
                                    for x = (aref v i)
                                    do (incf sum-sq (* x x)))))
                          (setf val (sqrt (/ sum-sq (float (* w-len nch) 1.0d0))))))
                    (push val pts)
                    (push (float (/ pos sr) 1.0d0) ts)))
         (setf pts (nreverse pts)
               ts (nreverse ts))
         (let ((dts (loop for (a b) on ts while b collect (- b a))))
           (make-envelope pts dts :curves :linear))))
      (:ar
       (let* ((att-s (max 1d-6 (float (frames->seconds (max 1 (time->frames attack sr)) sr) 1.0d0)))
              (rel-s (max 1d-6 (float (frames->seconds (max 1 (time->frames release sr)) sr) 1.0d0)))
              (att-c (exp (/ -1.0d0 (* att-s sr))))
              (rel-c (exp (/ -1.0d0 (* rel-s sr))))
              (env-val 0.0d0)
              (pts '())
              (ts '()))
         (dotimes (i n)
           (let ((amp 0.0d0))
             (dotimes (c nch)
               (let ((a (abs (aref (aref ch c) i))))
                 (when (> a amp) (setf amp a))))
             (let ((coeff (if (> amp env-val) att-c rel-c)))
               (setf env-val (+ (* coeff env-val) (* (- 1.0d0 coeff) amp))))
             (when (zerop (mod i hop-f))
               (push env-val pts)
               (push (float (/ i sr) 1.0d0) ts))))
         (setf pts (nreverse pts)
               ts (nreverse ts))
         (let ((dts (loop for (a b) on ts while b collect (- b a))))
           (make-envelope pts dts :curves :linear)))))))

(defun impose-envelope (sound env &key region (crossfade *default-crossfade*))
  "Multiplies SOUND (or REGION) sample-by-sample by ENVELOPE evaluated at each
frame's time in seconds. Evaluated lazily as :LOCAL.

Examples:
(let* ((s (make-sound-from-arrays (make-array 1000 :element-type 'double-float :initial-element 1.0d0)
                                  :sample-rate 1000 :format :f64))
       (e (make-envelope '(0 1) '(1)))
       (res (impose-envelope s e)))
  (aref (aref (sound-samples res) 0) 500))
=> 0.5d0"
  (check-type sound sound)
  (check-type env envelope)
  (if region
      (apply-to-region sound region (lambda (sub) (impose-envelope sub env)) :crossfade crossfade)
      (let ((inv-sr (/ 1.0d0 (float (sound-rate sound) 1.0d0))))
        (make-local-sound
         sound (list :impose-envelope env)
         (identity-map sound)
         (lambda (in start end)
           (let* ((nch (length in))
                  (n (- end start))
                  (out (make-array nch)))
             (dotimes (c nch out)
               (let ((src (aref in c))
                     (dst (make-array n :element-type 'double-float)))
                 (declare (type (simple-array double-float (*)) src dst))
                 (dotimes (i n)
                   (let ((g (envelope-at env (* (float (+ start i) 1.0d0) inv-sr))))
                     (setf (aref dst i) (* (aref src i) g))))
                 (setf (aref out c) dst)))))))))

(defun warp-envelope (env &key (scale 1.0d0) (offset 0.0d0) invert
                            (exaggerate 1.0d0) (smooth 0) (time-scale 1.0d0))
  "Returns a new transformed ENVELOPE:
- INVERT (boolean): reflects levels around (max 1.0 max-level).
- EXAGGERATE (positive real): raises normalised levels to power EXAGGERATE.
- SMOOTH (non-negative integer): moving-average radius over breakpoints.
- SCALE / OFFSET: linear amplitude scaling and offset.
- TIME-SCALE (positive real): scales all segment durations.

Examples:
(envelope-levels (warp-envelope (make-envelope '(0 0.5 1) '(1 1)) :invert t))
=> #(1.0d0 0.5d0 0.0d0)"
  (check-type env envelope)
  (check-type smooth (integer 0))
  (unless (and (realp exaggerate) (> exaggerate 0))
    (error 'sound-error :message (format nil "warp-envelope: EXAGGERATE must be positive, got ~S." exaggerate)))
  (unless (and (realp time-scale) (> time-scale 0))
    (error 'sound-error :message (format nil "warp-envelope: TIME-SCALE must be positive, got ~S." time-scale)))
  (let* ((orig (envelope-levels env))
         (n (length orig))
         (lv (copy-seq orig))
         (max-v (reduce #'max lv :initial-value 0.0d0)))
    ;; 1. Invert
    (when invert
      (let ((ceil (max 1.0d0 max-v)))
        (dotimes (i n)
          (setf (aref lv i) (- ceil (aref lv i))))))
    ;; 2. Exaggerate
    (unless (= exaggerate 1.0d0)
      (let ((norm (max 1d-12 (reduce #'max lv :key #'abs :initial-value 0.0d0)))
            (p (float exaggerate 1.0d0)))
        (dotimes (i n)
          (let ((x (aref lv i)))
            (setf (aref lv i) (* (if (< x 0.0d0) -1.0d0 1.0d0)
                                 norm
                                 (expt (/ (abs x) norm) p)))))))
    ;; 3. Smooth (moving average radius)
    (when (> smooth 0)
      (let ((sm (make-array n :element-type 'double-float)))
        (dotimes (i n)
          (let ((lo (max 0 (- i smooth)))
                (hi (min (1- n) (+ i smooth)))
                (sum 0.0d0))
            (loop for j from lo to hi do (incf sum (aref lv j)))
            (setf (aref sm i) (/ sum (float (1+ (- hi lo)) 1.0d0)))))
        (setf lv sm)))
    ;; 4. Scale & offset
    (let ((sc (float scale 1.0d0))
          (off (float offset 1.0d0)))
      (dotimes (i n)
        (setf (aref lv i) (+ (* (aref lv i) sc) off))))
    ;; 5. Time-scale
    (let* ((ts (float time-scale 1.0d0))
           (new-times (map 'vector (lambda (dt) (* dt ts)) (envelope-times env))))
      (make-envelope lv new-times :curves (envelope-curves env)))))
