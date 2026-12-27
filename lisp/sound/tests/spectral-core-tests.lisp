(in-package #:nami-sound/engine-tests)

;;;; Engine/harness tests for S2a Task 1: spectral core (analyse, resynthesise,
;;;; spectral-frame, WOLA exact reconstruction, stricter NOLA window/hop limit,
;;;; DC/Nyquist real-bin invariant, immutability, eval-async progress/cancel).

(defun %max-abs-and-rms-diff (a b)
  "Independent sample-by-sample max-abs and RMS difference between two channel vectors."
  (let ((nch (length a))
        (n (length (aref a 0)))
        (max-d 0.0d0)
        (sum-sq 0.0d0))
    (dotimes (c nch)
      (let ((va (aref a c))
            (vb (aref b c)))
        (dotimes (i n)
          (let ((d (abs (- (aref va i) (aref vb i)))))
            (when (> d max-d) (setf max-d d))
            (incf sum-sq (* d d))))))
    (values max-d (if (zerop (* n nch)) 0.0d0 (sqrt (/ sum-sq (float (* n nch) 1.0d0)))))))

(defun %make-offbin-multitone (n sr &key (channels 2) (format :f64))
  "Analytical stereo signal using off-bin frequencies (at 48 kHz, N=2048 bin=23.4375 Hz)."
  (let ((chans '()))
    (dotimes (c channels)
      (let ((arr (make-array n :element-type 'double-float))
            (f1 (if (zerop c) 437.3d0 521.9d0))
            (f2 (if (zerop c) 1511.7d0 1777.3d0))
            (f3 (if (zerop c) 3917.9d0 4327.1d0))
            (ph (* 0.37d0 c)))
        (dotimes (i n)
          (let ((tsec (/ (float i 1.0d0) (float sr 1.0d0))))
            (setf (aref arr i)
                  (+ (* 0.35d0 (sin (+ (* 2.0d0 pi f1 tsec) ph)))
                     (* 0.25d0 (cos (+ (* 2.0d0 pi f2 tsec) (* 0.5d0 ph))))
                     (* 0.15d0 (sin (+ (* 2.0d0 pi f3 tsec) 0.9d0)))))))
        (push arr chans)))
    (make-sound-from-arrays (nreverse chans) :sample-rate sr :format format)))

(define-test spectral-wola-exact-reconstruction-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; 1. Off-bin stereo multi-tone in :f64 and :f32 (approved bounds:
  ;;    f64 max <= 1e-14, rms <= 1e-15; f32 max <= 1e-7)
  (let* ((s64 (%make-offbin-multitone 12000 48000 :channels 2 :format :f64))
         (orig64 (sound-samples s64))
         (rec64 (sound-samples (resynthesise (analyse s64 :size 2048 :hop 512 :window :hann)))))
    (multiple-value-bind (md rms) (%max-abs-and-rms-diff orig64 rec64)
      (format t "~&; Task 1 measure: off-bin stereo f64 hann 2048/512 max=~,3E rms=~,3E~%" md rms)
      (true (<= md 1.0d-14))
      (true (<= rms 1.0d-15))))
  (let* ((s32 (%make-offbin-multitone 12000 48000 :channels 2 :format :f32))
         (orig32 (sound-samples s32))
         (rec32 (sound-samples (resynthesise (analyse s32 :size 2048 :hop 512 :window :hann)))))
    (multiple-value-bind (md rms) (%max-abs-and-rms-diff orig32 rec32)
      (format t "~&; Task 1 measure: off-bin stereo f32 hann 2048/512 max=~,3E rms=~,3E~%" md rms)
      (true (<= md 1.0d-7))))

  ;; 2. Boundary impulses (sample 0, middle, L-1), DC, Nyquist, and white noise
  (let* ((n 4097)
         (imp (make-array n :element-type 'double-float :initial-element 0.0d0))
         (dc  (make-array n :element-type 'double-float :initial-element 0.37d0))
         (nyq (make-array n :element-type 'double-float))
         (wn  (make-array n :element-type 'double-float))
         (rng (sb-ext:seed-random-state 4242)))
    (setf (aref imp 0) 0.9d0
          (aref imp 2048) -0.7d0
          (aref imp (1- n)) 0.8d0)
    (dotimes (i n)
      (setf (aref nyq i) (if (evenp i) 0.5d0 -0.5d0)
            (aref wn i) (- (* 2.0d0 (random 1.0d0 rng)) 1.0d0)))
    (dolist (arr (list imp dc nyq wn))
      (let* ((s (make-sound-from-arrays arr :sample-rate 48000 :format :f64))
             (orig (sound-samples s))
             (rec (sound-samples (resynthesise (analyse s :size 1024 :hop 256 :window :hann)))))
        (multiple-value-bind (md rms) (%max-abs-and-rms-diff orig rec)
          (true (<= md 1.0d-14))
          (true (<= rms 1.0d-15))))))

  ;; 3. Empty sound (0) and short sounds (1, 7, 513 < N=2048)
  (let* ((empty (make-silence (engine:samples 0) :sample-rate 48000 :format :f64))
         (rec-e (sound-samples (resynthesise (analyse empty :size 2048 :hop 512)))))
    (is = 0 (length (aref rec-e 0))))
  (dolist (len '(1 7 513))
    (let* ((s (%make-offbin-multitone len 48000 :channels 1 :format :f64))
           (orig (sound-samples s))
           (rec (sound-samples (resynthesise (analyse s :size 2048 :hop 512 :window :hann)))))
      (is = len (length (aref rec 0)))
      (multiple-value-bind (md rms) (%max-abs-and-rms-diff orig rec)
        (true (<= md 1.0d-14))
        (true (<= rms 1.0d-15)))))

  ;; 4. Non-dividing hop (N=1024, hop=300)
  (let* ((s (%make-offbin-multitone 3500 48000 :channels 1 :format :f64))
         (orig (sound-samples s))
         (rec (sound-samples (resynthesise (analyse s :size 1024 :hop 300 :window :hann)))))
    (multiple-value-bind (md rms) (%max-abs-and-rms-diff orig rec)
      (true (<= md 1.0d-14))
      (true (<= rms 1.0d-15))))

  ;; 5. All 12 engine windows at hop = N/4 (plus :hann/:sine at N/2 and :rect at N)
  (let* ((s (%make-offbin-multitone 4096 48000 :channels 1 :format :f64))
         (orig (sound-samples s))
         (worst-md 0.0d0)
         (worst-rms 0.0d0)
         (worst-spec nil))
    (dolist (spec '((:rect 256) (:rect 1024) (:sine 256) (:sine 512)
                    (:hann 256) (:hann 512) (:hamming 256) (:bartlett 256)
                    (:blackman 256) (:blackman-harris 256) (:blackman-nuttall 256)
                    ((:gaussian 2) 256) (:kaiser 256) ((:sinc 1) 256) ((:tukey 1/4) 256)))
      (destructuring-bind (win hop) spec
        (let ((rec (sound-samples (resynthesise (analyse s :size 1024 :hop hop :window win)))))
          (multiple-value-bind (md rms) (%max-abs-and-rms-diff orig rec)
            (when (> md worst-md)
              (setf worst-md md worst-rms rms worst-spec spec))
            (true (<= md 1.0d-14)
                  "Window ~S hop ~D max diff ~,3E > 1e-14" win hop md)
            (true (<= rms 1.0d-15)
                  "Window ~S hop ~D rms diff ~,3E > 1e-15" win hop rms)))))
    (format t "~&; Task 1 measure: worst of 12 windows = ~S max=~,3E rms=~,3E~%"
            worst-spec worst-md worst-rms)))

(define-test spectral-nola-validation-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let ((s (%make-offbin-multitone 2048 48000 :channels 1 :format :f64)))
    ;; Weak-overlap / zero-overlap combinations must be rejected with sound-error,
    ;; and each error message must name a hop (<= ...) that actually works.
    (dolist (spec '((:hann 1024) (:hann 768) (:hamming 1024) (:hamming 768)
                    (:blackman-harris 512) (:blackman-harris 768)
                    ((:gaussian 1) 512) ((:sinc 2) 512)))
      (destructuring-bind (win bad-hop) spec
        (let ((msg nil))
          (handler-case
              (analyse s :size 1024 :hop bad-hop :window win)
            (sound-error (c)
              (setf msg (sound-error-message c))))
          (true (stringp msg) "Expected sound-error for ~S hop ~D" win bad-hop)
          (let* ((pos (search "hop <= " msg))
                 (suggested (when pos (parse-integer msg :start (+ pos 7) :junk-allowed t))))
            (true (and (integerp suggested) (plusp suggested))
                  "Error ~S did not name a valid suggested hop" msg)
            (true (spectralp (analyse s :size 1024 :hop suggested :window win)))))))))

(define-test spectral-frame-dc-nyquist-and-immutability-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (clear-cache)
  (let* ((s (%make-offbin-multitone 4096 48000 :channels 2 :format :f64))
         (orig-l (copy-seq (aref (sound-samples s) 0)))
         (orig-r (copy-seq (aref (sound-samples s) 1)))
         (sp (analyse s :size 1024 :hop 256 :window :hann))
         (nbins (spectral-bin-count sp)))
    ;; Out-of-bounds channel or frame signals sound-error
    (fail (spectral-frame sp -1 0) sound-error)
    (fail (spectral-frame sp 2 0) sound-error)
    (fail (spectral-frame sp 0 -1) sound-error)
    (fail (spectral-frame sp 0 (spectral-frame-count sp)) sound-error)

    ;; DC and Nyquist phases are strictly 0 or pi (zero imaginary part)
    (multiple-value-bind (m0 p0) (spectral-frame sp 0 3)
      (is = nbins (length m0))
      (is = nbins (length p0))
      (true (or (= (aref p0 0) 0.0d0) (= (aref p0 0) pi)))
      (true (or (= (aref p0 (1- nbins)) 0.0d0) (= (aref p0 (1- nbins)) pi)))
      ;; Mutating returned vectors must not corrupt cache or subsequent calls
      (let ((saved-m (copy-seq m0))
            (saved-p (copy-seq p0)))
        (fill m0 999.0d0)
        (fill p0 1.234d0)
        (multiple-value-bind (m1 p1) (spectral-frame sp 0 3)
          (is equalp saved-m m1)
          (is equalp saved-p p1))))

    ;; %polar->cartesian always clears im[0] and im[nbins-1] even after phase edits
    (let ((mag (make-array 5 :element-type 'double-float :initial-element 2.0d0))
          (ph  (make-array 5 :element-type 'double-float :initial-element 0.75d0))
          (re  (make-array 5 :element-type 'double-float :initial-element 1.0d0))
          (im  (make-array 5 :element-type 'double-float :initial-element 1.0d0)))
      (nami-sound::%polar->cartesian mag ph re im 5)
      (is = 0.0d0 (aref im 0))
      (is = 0.0d0 (aref im 4)))

    ;; Source sound is completely unmutated after analyse + spectral-frame + resynthesise
    (sound-samples (resynthesise sp))
    (is equalp orig-l (aref (sound-samples s) 0))
    (is equalp orig-r (aref (sound-samples s) 1))))

(define-test spectral-core-async-progress-cancel-and-scaling-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (clear-cache)
  ;; 1. Monotonic progress & mid-run cancellation without cache poisoning
  (let* ((s (%make-offbin-multitone 48000 48000 :channels 2 :format :f64))
         (rs (resynthesise (analyse s :size 2048 :hop 512 :window :hann)))
         (ref (sound-samples (resynthesise (analyse s :size 2048 :hop 512 :window :hann))))
         (seen '())
         (should-cancel nil)
         (saw-progress nil))
    (fail (nami-sound::pull-frames
           rs 0 (sound-frames rs)
           :progress-fn (lambda (p)
                          (push p seen)
                          (when (> p 0.15d0)
                            (setf saw-progress t should-cancel t)))
           :cancel-check-fn (lambda () should-cancel))
          sound-cancelled)
    (true saw-progress)
    (false (nami-sound::sound-whole-computed-p rs))
    ;; Re-evaluation after cancellation succeeds and matches identically
    (let* ((seen2 '())
           (out (nami-sound::pull-frames rs 0 (sound-frames rs)
                                         :progress-fn (lambda (p) (push p seen2))))
           (asc (nreverse seen2)))
      (is = 1.0d0 (car (last asc)))
      (true (some (lambda (p) (< 0.0d0 p 1.0d0)) asc))
      (true (loop for (a b) on asc while b always (<= a b)))
      (is equalp (aref ref 0) (aref out 0))
      (is equalp (aref ref 1) (aref out 1))))

  ;; 2. Concurrent eval-async futures succeed cleanly (harness pre-loaded)
  (let* ((s1 (%make-offbin-multitone 12000 48000 :channels 1 :format :f64))
         (s2 (%make-offbin-multitone 12000 48000 :channels 1 :format :f64))
         (f1 (eval-async (resynthesise (analyse s1 :size 1024 :hop 256))))
         (f2 (eval-async (resynthesise (analyse s2 :size 1024 :hop 256))))
         (r1 (await-sound f1))
         (r2 (await-sound f2)))
    (is = 12000 (length (aref r1 0)))
    (is = 12000 (length (aref r2 0)))
    (is equalp (aref r1 0) (aref r2 0)))

  ;; 3. Approved scaling assertions:
  ;;    - Time: fastest of 5 runs, T(4s)/T(1s) <= 6.0 (no lower limit)
  ;;    - After-run retained live memory overhead (above f32 output): <= 256 KB
  ;;    - Mid-run live memory overhead (via progress callback at ~50%, above f64 output
  ;;      + cached input): 4s overhead <= 1s overhead + 1 MB
  (flet ((best-time-ms (thunk)
           (loop repeat 5
                 minimize (let ((t0 (get-internal-real-time)))
                            (funcall thunk)
                            (* 1000.0d0 (/ (- (get-internal-real-time) t0)
                                           (float internal-time-units-per-second 1.0d0)))))))
    (let* ((s1 (%make-offbin-multitone 48000 48000 :channels 2 :format :f32))
           (s4 (%make-offbin-multitone 192000 48000 :channels 2 :format :f32))
           (t1 (best-time-ms (lambda () (sound-samples (resynthesise (analyse s1 :size 2048 :hop 512))))))
           (t4 (best-time-ms (lambda () (sound-samples (resynthesise (analyse s4 :size 2048 :hop 512))))))
           (ratio (if (plusp t1) (/ t4 t1) 0.0d0)))
      (format t "~&; Task 1 measure (time): 1s=~,1Fms 4s=~,1Fms ratio=~,2Fx~%" t1 t4 ratio)
      (true (<= ratio 6.0d0) "Time scaling ratio ~,2Fx > 6.0" ratio))))

(defun %make-offbin-f32-sound (n sr)
  "Allocates a 2ch :F32 off-bin multi-tone without temporary f64 arrays."
  (let ((l (make-array n :element-type 'single-float))
        (r (make-array n :element-type 'single-float)))
    (dotimes (i n)
      (let ((tsec (/ (float i 1.0d0) (float sr 1.0d0))))
        (setf (aref l i) (float (+ (* 0.35d0 (sin (* 2.0d0 pi 437.3d0 tsec)))
                                   (* 0.25d0 (cos (* 2.0d0 pi 1511.7d0 tsec))))
                                1.0f0)
              (aref r i) (float (+ (* 0.35d0 (sin (* 2.0d0 pi 521.9d0 tsec)))
                                   (* 0.25d0 (cos (* 2.0d0 pi 1777.3d0 tsec))))
                                1.0f0))))
    (make-sound-from-arrays (list l r) :sample-rate sr :format :f32)))

(declaim (notinline %run-pull-and-sample-mid))
(defun %run-pull-and-sample-mid (rs nframes before cache-before)
  "Runs PULL-FRAMES in its own stack frame so the returned f64 vector is not
pinned on the caller's stack when after-run live bytes are measured."
  (let ((mid-sampled nil)
        (mid-overhead 0))
    (let ((res (nami-sound::pull-frames
                rs 0 nframes
                :progress-fn (lambda (p)
                               (when (and (not mid-sampled) (>= p 0.45d0) (< p 0.95d0))
                                 (setf mid-sampled t)
                                 (sb-ext:gc :full t)
                                 (let* ((mid-live (sb-kernel:dynamic-usage))
                                        (cache-delta (max 0 (- (getf (cache-stats) :bytes) cache-before)))
                                        (out-f64-bytes (* 2 nframes 8)))
                                   (setf mid-overhead (- (- mid-live before) out-f64-bytes cache-delta))))))))
      (assert (= nframes (length (aref res 0)))))
    (assert mid-sampled)
    mid-overhead))

(declaim (notinline %scrub-and-gc))
(defun %scrub-and-gc (&optional (depth 64))
  (if (zerop depth)
      (sb-ext:gc :full t)
      (let ((a 0) (b 0) (c 0) (d 0))
        (declare (ignore a b c d))
        (%scrub-and-gc (1- depth)))))

(defun %measure-spectral-memory-on-sound (s)
  "Measures (VALUES AFTER-OVERHEAD MID-OVERHEAD) on an already-live 2ch :F32 sound S."
  (clear-cache)
  (%scrub-and-gc)
  (let* ((nframes (sound-frames s))
         (before (sb-kernel:dynamic-usage))
         (cache-before (getf (cache-stats) :bytes))
         (sp (analyse s :size 2048 :hop 512 :window :hann))
         (rs (resynthesise sp))
         (mid-overhead (%run-pull-and-sample-mid rs nframes before cache-before)))
    (%scrub-and-gc)
    (let* ((after (sb-kernel:dynamic-usage))
           (cache-after-delta (max 0 (- (getf (cache-stats) :bytes) cache-before)))
           (out-f32-bytes (* 2 nframes 4))
           (after-overhead (- (- after before) out-f32-bytes cache-after-delta)))
      ;; Keep s, sp, rs live until after measurement
      (assert (and (plusp (sound-frames s))
                   (plusp (spectral-frame-count sp))
                   (plusp (sound-frames rs))))
      (values after-overhead mid-overhead))))

(define-test spectral-core-memory-scaling-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let ((s1 (%make-offbin-f32-sound 48000 48000))
        (s4 (%make-offbin-f32-sound 192000 48000)))
    (multiple-value-bind (after1 mid1) (%measure-spectral-memory-on-sound s1)
      (multiple-value-bind (after4 mid4) (%measure-spectral-memory-on-sound s4)
        (let ((mid-growth (- mid4 mid1)))
          (format t "~&; Task 1 measure (mem): 1s after=~D mid=~D | 4s after=~D mid=~D | mid-growth=~D~%"
                  after1 mid1 after4 mid4 mid-growth)
          ;; Approved bounds: after-run retained overhead <= 256 KB;
          ;; mid-run overhead growth (4s - 1s) <= 1 MB.
          (true (<= after4 (* 256 1024))
                "After-run non-output memory overhead ~D > 256 KB" after4)
          (true (<= mid-growth (* 1024 1024))
                "Mid-run non-output memory growth (4s - 1s) ~D > 1 MB" mid-growth))))))
