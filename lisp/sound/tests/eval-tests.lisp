(in-package #:nami-sound/tests)

;;;; Tests for Task 3: pull-based lazy evaluator, segment maps, thread-safe
;;;; LRU cache, sound-future, property tests, and concurrency/cancellation.

;;; Helpers for building test operations of all 4 kinds
(defun make-test-gain (parent factor &key on-chunk)
  (nami-sound::make-local-sound
   parent (list :test-gain factor)
   (nami-sound::identity-map parent)
   (lambda (in start end)
     (when on-chunk (funcall on-chunk start end))
     (let* ((nch (length in))
            (n (- end start))
            (out (make-array nch)))
       (dotimes (c nch out)
         (let ((src (aref in c))
               (dst (make-array n :element-type 'double-float)))
           (dotimes (i n)
             (setf (aref dst i) (* (aref src i) factor)))
           (setf (aref out c) dst)))))))

(defun make-test-peak-norm (parent &key on-analyse)
  (nami-sound::make-analyse-local-sound
   parent '(:test-peak-norm)
   (nami-sound::identity-map parent)
   (lambda (p)
     (when on-analyse (funcall on-analyse))
     (let ((ch (sound-samples p))
           (peak 0.0d0))
       (dotimes (c (length ch) (if (zerop peak) 1.0d0 (/ 1.0d0 peak)))
         (let ((v (aref ch c)))
           (dotimes (i (length v))
             (let ((a (abs (aref v i))))
               (when (> a peak) (setf peak a))))))))
   (lambda (in start end scale)
     (let* ((nch (length in))
            (n (- end start))
            (out (make-array nch)))
       (dotimes (c nch out)
         (let ((src (aref in c))
               (dst (make-array n :element-type 'double-float)))
           (dotimes (i n)
             (setf (aref dst i) (* (aref src i) scale)))
           (setf (aref out c) dst)))))))

(defun make-test-reverse (parent)
  (let ((n (sound-frames parent)))
    (nami-sound::make-remap-sound
     parent '(:test-reverse)
     (list (nami-sound::make-pos-segment :out-start 0 :out-end n
                                         :source parent :in-start 0 :in-end n
                                         :reversed-p t))
     n)))

(defun make-test-trim (parent a b)
  (nami-sound::make-remap-sound
   parent (list :test-trim a b)
   (list (nami-sound::make-pos-segment :out-start 0 :out-end (- b a)
                                       :source parent :in-start a :in-end b
                                       :reversed-p nil))
   (- b a)))

(defun make-test-whole-flip (parent &key on-eval)
  (nami-sound::make-whole-buffer-sound
   parent '(:test-whole-flip)
   (nami-sound::identity-map parent)
   (lambda (p cancel-fn)
     (when on-eval (funcall on-eval))
     (let* ((ch (nami-sound::pull-frames p 0 (sound-frames p) :cancel-check-fn cancel-fn))
            (nch (length ch))
            (n (sound-frames p))
            (out (make-array nch)))
       (dotimes (c nch out)
         (let ((src (aref ch c))
               (dst (make-array n :element-type 'double-float)))
           (dotimes (i n)
             (setf (aref dst i) (- (aref src (- n 1 i)))))
           (setf (aref out c) dst)))))))

(defun channels-equal-p (a b)
  (and (= (length a) (length b))
       (loop for c below (length a)
             always (let ((va (aref a c)) (vb (aref b c)))
                      (and (= (length va) (length vb))
                           (loop for i below (length va)
                                 always (= (aref va i) (aref vb i))))))))

(define-test four-operation-kinds-and-laziness-tests
  :parent nami-sound/tests
  (clear-cache)
  (let* ((n 1000)
         (data (make-array n :element-type 'double-float))
         (chunks-computed '())
         (analyse-count 0)
         (whole-count 0))
    (dotimes (i n)
      (setf (aref data i) (float (/ i n) 1.0d0)))
    (let* ((root (make-sound-from-arrays data :format :f64))
           (gained (make-test-gain root 0.5d0
                                   :on-chunk (lambda (s e) (push (cons s e) chunks-computed))))
           (normed (make-test-peak-norm root :on-analyse (lambda () (incf analyse-count))))
           (rev (make-test-reverse root))
           (whole (make-test-whole-flip root :on-eval (lambda () (incf whole-count)))))
      ;; Creating versions does zero work
      (is = 0 (length chunks-computed))
      (is = 0 analyse-count)
      (is = 0 whole-count)
      ;; Pulling only the last 100 frames of gained with chunk size 100 never computes frame 0
      (let ((*chunk-frames* 100))
        (let ((tail (sound-samples gained :start (engine:samples 900) :end (engine:samples 1000))))
          (is = 100 (length (aref tail 0)))
          (is = 1 (length chunks-computed))
          (is equal '(900 . 1000) (first chunks-computed))
          (is = (* 0.5d0 (aref data 900)) (aref (aref tail 0) 0))))
      ;; Analyse-local runs analysis exactly once across multiple pulls
      (let ((*chunk-frames* 100))
        (sound-samples normed :start (engine:samples 0) :end (engine:samples 100))
        (sound-samples normed :start (engine:samples 500) :end (engine:samples 600))
        (is = 1 analyse-count))
      ;; Remap (reverse) pulls exact reversed slice
      (let ((sl (sound-samples rev :start (engine:samples 0) :end (engine:samples 5))))
        (is = (aref data 999) (aref (aref sl 0) 0))
        (is = (aref data 995) (aref (aref sl 0) 4)))
      ;; Whole-buffer computes once and hits cache on second pull
      (let ((s1 (sound-samples whole :start (engine:samples 10) :end (engine:samples 20)))
            (s2 (sound-samples whole :start (engine:samples 50) :end (engine:samples 60))))
        (is = 1 whole-count)
        (is = (- (aref data (- 999 10))) (aref (aref s1 0) 0))
        (is = (- (aref data (- 999 50))) (aref (aref s2 0) 0))))))

(define-test lru-cache-eviction-tests
  :parent nami-sound/tests
  (clear-cache)
  (let* ((*chunk-frames* 256)
         ;; Budget fits ~2 chunks of 256 f64 mono samples (256 * 8 = 2048 bytes each)
         (*cache-budget-mb* (/ 4096 (* 1024 1024)))
         (data (make-array 1024 :element-type 'double-float :initial-element 0.25d0))
         (root (make-sound-from-arrays data :format :f64))
         (g (make-test-gain root 2.0d0)))
    (sound-samples g :start (engine:samples 0) :end (engine:samples 1024))
    (let ((st (cache-stats)))
      (true (<= (getf st :bytes) (getf st :budget-bytes)))
      (true (plusp (getf st :evictions)))
      (true (nami-sound::cache-consistent-p)))))

(define-test evaluator-property-tests
  :parent nami-sound/tests
  ;; Pulling any random span gives the exact slice of the whole result across
  ;; random operation chains (local, analyse-local, remap, whole-buffer), and
  ;; results are bit-identical across chunk sizes and tiny cache budgets.
  (let ((rng (sb-ext:seed-random-state 20261220)))
    (dolist (fmt '(:f32 :f64))
      (dotimes (trial 12)
        (let* ((n (+ 200 (random 400 rng)))
               (nch (1+ (random 2 rng)))
               (chans (loop repeat nch
                            collect (let ((v (make-array n :element-type 'double-float)))
                                      (dotimes (i n v)
                                        (setf (aref v i) (- (random 2.0d0 rng) 1.0d0))))))
               (s (make-sound-from-arrays chans :format fmt)))
          ;; Build a random chain of 3..6 operations mixing all 4 kinds
          (dotimes (step (+ 3 (random 4 rng)))
            (let ((cur-n (sound-frames s)))
              (case (random 5 rng)
                (0 (setf s (make-test-gain s (+ 0.2d0 (random 1.5d0 rng)))))
                (1 (setf s (make-test-peak-norm s)))
                (2 (setf s (make-test-reverse s)))
                (3 (when (> cur-n 40)
                     (let* ((a (random (floor cur-n 3) rng))
                            (b (+ a 20 (random (- cur-n a 20) rng))))
                       (setf s (make-test-trim s a b)))))
                (4 (setf s (make-test-whole-flip s))))))
          ;; Reference: pull whole sound with chunk-frames = 1024 and generous cache
          (clear-cache)
          (let* ((whole (let ((*chunk-frames* 1024) (*cache-budget-mb* 64))
                          (sound-samples s)))
                 (out-n (sound-frames s)))
            ;; Test across varying chunk sizes AND tiny cache budget forcing eviction
            (dolist (cfg '((37 64) (128 0.0005) (17 0.0001) (512 0)))
              (let ((*chunk-frames* (first cfg))
                    (*cache-budget-mb* (second cfg)))
                (clear-cache)
                (dotimes (q 6)
                  (let* ((a (random out-n rng))
                         (b (+ a (random (- out-n a -1) rng)))
                         (got (sound-samples s :start (engine:samples a) :end (engine:samples b)))
                         (expected (make-array nch)))
                    (dotimes (c nch)
                      (setf (aref expected c) (subseq (aref whole c) a b)))
                    (true (channels-equal-p got expected)
                          "Mismatch fmt=~S trial=~D cfg=~S span=[~D,~D)"
                          fmt trial cfg a b)))
                (true (nami-sound::cache-consistent-p))))))))))

(define-test sound-future-concurrency-and-cancellation-tests
  :parent nami-sound/tests
  (clear-cache)
  ;; 1. Concurrent sound-futures sharing evaluator and cache
  (let* ((n 4096)
         (data (make-array n :element-type 'double-float))
         (*chunk-frames* 256)
         (*cache-budget-mb* 0.01)) ; force heavy concurrent evictions
    (dotimes (i n) (setf (aref data i) (sin (* 0.01d0 i))))
    (let* ((root (make-sound-from-arrays data :format :f64))
           (chain (make-test-reverse (make-test-gain (make-test-peak-norm root) 0.75d0)))
           (expected (sound-samples chain))
           (futures (loop repeat 6 collect (eval-async chain))))
      (dolist (f futures)
        (let ((res (await-sound f :timeout 10)))
          (true (channels-equal-p res expected))
          (true (sound-future-done-p f))
          (is = 1.0d0 (future-progress f))))
      (true (nami-sound::cache-consistent-p))))
  ;; 2. Mid-run cancellation leaves the cache completely consistent
  (clear-cache)
  (let* ((n 4096)
         (data (make-array n :element-type 'double-float :initial-element 0.5d0))
         (root (make-sound-from-arrays data :format :f64))
         (started-lock (bt2:make-lock :name "cancel test"))
         (started-cv (bt2:make-condition-variable :name "cancel test"))
         (started nil)
         (slow (make-test-gain
                root 0.5d0
                :on-chunk (lambda (s e)
                            (declare (ignore s e))
                            (bt2:with-lock-held (started-lock)
                              (unless started
                                (setf started t)
                                (bt2:condition-broadcast started-cv)))
                            (sleep 0.01)))))
    (let ((*chunk-frames* 128))
      (let ((f (eval-async slow)))
        ;; Wait until at least one chunk has started
        (bt2:with-lock-held (started-lock)
          (loop until started
                do (bt2:condition-wait started-cv started-lock :timeout 2)))
        (true (cancel-future f))
        (fail (await-sound f :timeout 5) sound-cancelled)
        (true (sound-future-done-p f))
        (true (sound-future-cancelled-p f))
        ;; Cache must remain consistent and subsequent full evaluation must succeed cleanly
        (true (nami-sound::cache-consistent-p))
        (let ((full (sound-samples slow)))
          (is = n (length (aref full 0)))
          (is = 0.25d0 (aref (aref full 0) 0)))
        (true (nami-sound::cache-consistent-p)))))
  ;; 3. Concurrent %ensure-analysis on a FRESH :analyse-local sound runs analysis exactly once
  (clear-cache)
  (let* ((lock (bt2:make-lock :name "analysis counter"))
         (count 0)
         (data (make-array 512 :element-type 'double-float :initial-element 0.5d0))
         (root (make-sound-from-arrays data :format :f64))
         (normed (make-test-peak-norm
                  root
                  :on-analyse (lambda ()
                                (sleep 0.01)
                                (bt2:with-lock-held (lock) (incf count))))))
    (let ((futures (loop repeat 6 collect (eval-async normed))))
      (dolist (f futures)
        (let ((res (await-sound f :timeout 5)))
          (is = 1.0d0 (aref (aref res 0) 0)))))
    (is = 1 count))
  ;; 4. Failed analysis can be retried cleanly, and worker errors propagate via await-sound
  (clear-cache)
  (let* ((should-fail t)
         (root (make-sound-from-arrays #(0.5d0 0.5d0) :format :f64))
         (flaky (nami-sound::make-analyse-local-sound
                 root '(:flaky)
                 (nami-sound::identity-map root)
                 (lambda (p)
                   (declare (ignore p))
                   (if should-fail
                       (error 'sound-error :message "transient failure")
                       2.0d0))
                 (lambda (in s e scale)
                   (declare (ignore s e))
                   (let* ((src (aref in 0))
                          (dst (make-array (length src) :element-type 'double-float)))
                     (dotimes (i (length src) (vector dst))
                       (setf (aref dst i) (* (aref src i) scale))))))))
    (fail (await-sound (eval-async flaky) :timeout 5) sound-error)
    (setf should-fail nil)
    (let ((res (await-sound (eval-async flaky) :timeout 5)))
      (is = 1.0d0 (aref (aref res 0) 0))))
  ;; 5. Cancellation inside nested :analyse-local + :remap + :whole-buffer + await-sound :timeout
  (clear-cache)
  (let* ((started-lock (bt2:make-lock :name "nested cancel"))
         (started-cv (bt2:make-condition-variable :name "nested cancel"))
         (started nil)
         (root (make-sound-from-arrays (make-array 1024 :element-type 'double-float :initial-element 0.25d0)
                                       :format :f64))
         (slow-local (make-test-gain
                      root 1.0d0
                      :on-chunk (lambda (s e)
                                  (declare (ignore s e))
                                  (bt2:with-lock-held (started-lock)
                                    (unless started
                                      (setf started t)
                                      (bt2:condition-broadcast started-cv)))
                                  (sleep 0.015))))
         (nested (make-test-whole-flip (make-test-reverse (make-test-peak-norm slow-local)))))
    (let ((*chunk-frames* 128))
      (let ((f (eval-async nested)))
        (bt2:with-lock-held (started-lock)
          (loop until started
                do (bt2:condition-wait started-cv started-lock :timeout 2)))
        ;; Timeout while running signals sound-error
        (fail (await-sound f :timeout 0.001) sound-error)
        ;; Cancel mid-run cleanly aborts nested chain and leaves cache consistent
        (true (cancel-future f))
        (fail (await-sound f :timeout 5) sound-cancelled)
        (true (nami-sound::cache-consistent-p))))))

(define-test segment-map-edge-cases-and-zero-length-tests
  :parent nami-sound/tests
  (clear-cache)
  ;; A segment map with several segments: forward slice from A, silence gap,
  ;; reversed sub-slice from B
  (let* ((a (make-sound-from-arrays #(10.0d0 11.0d0 12.0d0 13.0d0 14.0d0) :format :f64))
         (b (make-sound-from-arrays #(20.0d0 21.0d0 22.0d0 23.0d0 24.0d0) :format :f64))
         ;; out [0,2) <- a[1,3) = (11 12)
         ;; out [2,4) <- silence = (0 0)
         ;; out [4,7) <- reversed b[1,4) = (23 22 21)
         (segs (list (nami-sound::make-pos-segment :out-start 0 :out-end 2
                                                   :source a :in-start 1 :in-end 3 :reversed-p nil)
                     (nami-sound::make-pos-segment :out-start 2 :out-end 4
                                                   :source nil :in-start 0 :in-end 0 :reversed-p nil)
                     (nami-sound::make-pos-segment :out-start 4 :out-end 7
                                                   :source b :in-start 1 :in-end 4 :reversed-p t)))
         (remapped (nami-sound::make-remap-sound a '(:multi-seg) segs 7))
         (expected #(11.0d0 12.0d0 0.0d0 0.0d0 23.0d0 22.0d0 21.0d0)))
    (dolist (csize '(1 2 3 7))
      (let ((*chunk-frames* csize))
        (clear-cache)
        (let ((got (aref (sound-samples remapped) 0)))
          (is equalp expected got))
        ;; Partial pull crossing all 3 segments
        (let ((mid (aref (sound-samples remapped :start (engine:samples 1) :end (engine:samples 6)) 0)))
          (is equalp #(12.0d0 0.0d0 0.0d0 23.0d0 22.0d0) mid)))))
  ;; Zero-length pulls across all 4 op kinds + :root
  (let* ((root (make-sound-from-arrays #(1.0d0 2.0d0 3.0d0 4.0d0) :format :f64))
         (variants (list root
                         (make-test-gain root 2.0d0)
                         (make-test-peak-norm root)
                         (make-test-reverse root)
                         (make-test-whole-flip root))))
    (dolist (s variants)
      (let ((empty (sound-samples s :start (engine:samples 2) :end (engine:samples 2))))
        (is = 0 (length (aref empty 0)))))))

(define-test whole-buffer-retained-over-budget-tests
  :parent nami-sound/tests
  ;; N1: A :whole-buffer sound larger than *cache-budget-mb* (even 0 MB)
  ;; computes once per version and is never recomputed per chunk.
  (clear-cache)
  (let* ((eval-count 0)
         (root (make-sound-from-arrays (make-array 1000 :element-type 'double-float :initial-element 0.5d0)
                                       :format :f64))
         (wb (make-test-whole-flip root :on-eval (lambda () (incf eval-count)))))
    (let ((*cache-budget-mb* 0)
          (*chunk-frames* 100))
      (loop for start from 0 below 1000 by 100
            do (let ((sl (sound-samples wb :start (engine:samples start) :end (engine:samples (+ start 100)))))
                 (is = -0.5d0 (aref (aref sl 0) 0))))
      (is = 1 eval-count))))

(define-test lru-cache-eviction-order-and-chunk-key-tests
  :parent nami-sound/tests
  ;; N2a: Strict LRU eviction order: put A, put B, get A (promotes A), put C -> B is evicted
  (clear-cache)
  (let ((*cache-budget-mb* (/ 200 (* 1024 1024)))) ; budget = 200 bytes (fits two 100-byte entries)
    (nami-sound::cache-put :a :val-a 100)
    (nami-sound::cache-put :b :val-b 100)
    ;; Touch :a so :b becomes LRU
    (multiple-value-bind (val hit) (nami-sound::cache-get :a)
      (true hit)
      (is eq :val-a val))
    ;; Insert :c -> must evict :b, keeping :a and :c
    (nami-sound::cache-put :c :val-c 100)
    (is eq nil (nth-value 1 (nami-sound::cache-get :b)))
    (true (nth-value 1 (nami-sound::cache-get :a)))
    (true (nth-value 1 (nami-sound::cache-get :c)))
    (true (nami-sound::cache-consistent-p)))
  ;; N2b: Pulling two different *chunk-frames* sizes WITHOUT clearing the cache
  (clear-cache)
  (let* ((n 500)
         (arr (make-array n :element-type 'double-float))
         (s (progn (dotimes (i n) (setf (aref arr i) (float i 1.0d0)))
                   (make-test-gain (make-sound-from-arrays arr :format :f64) 2.0d0)))
         (r1 (let ((*chunk-frames* 64)) (sound-samples s)))
         ;; Do NOT clear cache before pulling with a different chunk size!
         (r2 (let ((*chunk-frames* 100)) (sound-samples s))))
    (is equalp (aref r1 0) (aref r2 0))))

(define-test real-operations-evaluator-property-tests
  :parent nami-sound/tests
  ;; N4: Run real nami-sound operations (including :region and crossfade ops)
  ;; through span-slice, chunk-size, and tiny-cache-budget bit-identity checks.
  (let* ((sr 1000)
         (n 200)
         (a1 (make-array n :element-type 'double-float))
         (a2 (make-array n :element-type 'double-float)))
    (dotimes (i n)
      (setf (aref a1 i) (* 0.4d0 (sin (* 0.07d0 i)))
            (aref a2 i) (* 0.3d0 (cos (* 0.11d0 i)))))
    (let* ((s1 (make-sound-from-arrays a1 :sample-rate sr :format :f64))
           (s2 (make-sound-from-arrays a2 :sample-rate sr :format :f64))
           (env (make-envelope '(0.0d0 1.0d0 0.2d0 0.8d0 0.0d0) '(0.05d0 0.05d0 0.05d0 0.05d0)))
           (reg (list (engine:samples 40) (engine:samples 140)))
           (ops (list
                 (gain s1 -3.0d0)
                 (gain s1 -6.0d0 :region reg :crossfade 0.01d0)
                 (fade s1 :in 0.02d0 :out 0.03d0 :curve :cosine)
                 (normalize-peak s1 :target-db -1.0d0)
                 (normalize-rms s1 :target-db -12.0d0)
                 (trim s1 (engine:samples 20) (engine:samples 180))
                 (cut s1 (engine:samples 50) (engine:samples 90))
                 (insert s1 (trim s2 (engine:samples 0) (engine:samples 40)) (engine:samples 60))
                 (paste s1 (trim s2 (engine:samples 0) (engine:samples 40)) (engine:samples 60) :crossfade 0.01d0)
                 (splice s1 s2 :crossfade 0.02d0)
                 (join-sounds (list s1 s2) :crossfade 0.01d0)
                 (mix (list s1 s2) :gains '(0.6d0 0.4d0))
                 (overlay s1 s2 :at (engine:samples 30) :gain 0.5d0)
                 (repeat s1 2)
                 (loop-sound s1 (engine:samples 310))
                 (reverse-sound s1 :region reg :crossfade 0.01d0)
                 (zigzag s1 (list (engine:samples 0) (engine:samples 120) (engine:samples 40) (engine:samples 180)))
                 (iterate (trim s1 (engine:samples 0) (engine:samples 60)) 3 :delay (engine:samples 40) :gain-decay 0.7d0)
                 (pan s1 0.3d0)
                 (remix (pan s1 -0.2d0) '((0.7 0.3) (0.2 0.8)))
                 (impose-envelope s1 env :region reg :crossfade 0.01d0)
                 (dither-tpdf s1 :bits 16 :seed 99))))
      (dolist (op ops)
        (clear-cache)
        (let* ((whole (let ((*chunk-frames* 512) (*cache-budget-mb* 64))
                        (sound-samples op)))
               (out-n (sound-frames op))
               (nch (sound-channels op))
               (a (floor out-n 5))
               (b (floor (* 4 out-n) 5)))
          (dolist (cfg '((29 64) (43 0.0001) (17 0)))
            (let ((*chunk-frames* (first cfg))
                  (*cache-budget-mb* (second cfg)))
              (clear-cache)
              (let ((got (sound-samples op :start (engine:samples a) :end (engine:samples b)))
                    (expected (make-array nch)))
                (dotimes (c nch)
                  (setf (aref expected c) (subseq (aref whole c) a b)))
                (true (channels-equal-p got expected)
                      "Real op ~S failed cfg=~S" (sound-operation op) cfg)))))))))
