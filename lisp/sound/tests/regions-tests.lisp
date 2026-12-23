(in-package #:nami-sound/tests)

;;;; Tests for Task 5: selections, regions, marks, labels, Audacity label I/O,
;;;; silence/marker regions, position-map region tracking, and region splicing.

(define-test selection-region-mark-label-tests
  :parent nami-sound/tests
  (let* ((s (make-sound-from-arrays (list (make-array 48000 :initial-element 0.0d0)
                                          (make-array 48000 :initial-element 0.0d0))
                                    :sample-rate 48000 :format :f64))
         (s1 (add-region s :intro 0 1/2 :text "Opening"))
         (s2 (add-mark s1 :hit (engine:samples 12000) :text "Snare"))
         (s3 (add-label s2 :part 1/4 :end 3/4 :text "Main")))
    ;; Original is untouched
    (is = 0 (length (sound-regions s)))
    (is = 1 (length (sound-regions s3)))
    (is = 1 (length (sound-marks s3)))
    (is = 1 (length (sound-labels s3)))
    ;; Resolve by name, span, selection, region, nil
    (is equal '(0 24000 nil) (multiple-value-list (resolve-region s3 :intro)))
    (is equal '(12000 36000 nil) (multiple-value-list (resolve-region s3 '(1/4 3/4))))
    (is equal '(10 20 (1)) (multiple-value-list (resolve-region s3 (make-selection 10 20 :channels '(1)))))
    (is equal '(0 48000 nil) (multiple-value-list (resolve-region s3 nil)))
    ;; Invalid region signals invalid-region with use-value restart
    (fail (resolve-region s3 :missing) invalid-region)
    (is equal '(0 100 nil)
        (multiple-value-list
         (handler-bind ((invalid-region (lambda (c)
                                          (declare (ignore c))
                                          (invoke-restart 'use-value (list (engine:samples 0) (engine:samples 100))))))
           (resolve-region s3 :missing))))
    ;; Removal
    (is = 0 (length (sound-regions (remove-region s3 :intro))))
    (is = 0 (length (sound-marks (remove-mark s3 :hit))))
    (is = 0 (length (sound-labels (remove-label s3 :part))))))

(define-test audacity-labels-and-silence-regions-tests
  :parent nami-sound/tests
  ;; Audacity label round-trip (point + range labels)
  (let* ((tmp (merge-pathnames (format nil "nami-sound-audacity-~D.txt" (get-universal-time))
                               (uiop:temporary-directory)))
         (s (make-sound-from-arrays (make-array 48000 :initial-element 0.0d0) :sample-rate 48000))
         (s1 (add-region (add-mark s "click" 1/4 :text "click") "verse" 1/2 3/4 :text "verse")))
    (unwind-protect
         (progn
           (export-audacity-labels s1 tmp)
           (let ((s2 (import-audacity-labels s tmp)))
             (is = 1 (length (sound-regions s2)))
             (is = 1 (length (sound-marks s2)))
             (is = 2 (length (sound-labels s2)))
             (is = 24000 (region-start (first (sound-regions s2))))
             (is = 36000 (region-end (first (sound-regions s2))))
             (is = 12000 (mark-position (first (sound-marks s2))))))
      (when (probe-file tmp) (delete-file tmp))))
  ;; Silence-based region detection
  (let ((arr (make-array 4800 :element-type 'double-float :initial-element 0.0d0)))
    (loop for i from 400 below 1400 do (setf (aref arr i) 0.5d0))
    (loop for i from 2800 below 3800 do (setf (aref arr i) 0.5d0))
    (let* ((s (make-sound-from-arrays arr :sample-rate 48000 :format :f64))
           (s2 (regions-from-silence s :min-silence 0.01d0 :min-region 0.01d0)))
      (is = 2 (length (sound-regions s2)))
      (is = 400 (region-start (first (sound-regions s2))))
      (is = 1400 (region-end (first (sound-regions s2))))
      (is = 2800 (region-start (second (sound-regions s2))))
      (is = 3800 (region-end (second (sound-regions s2)))))))

(define-test position-map-region-tracking-tests
  :parent nami-sound/tests
  (let* ((s (make-sound-from-arrays (make-array 100 :initial-element 0.0d0) :format :f64))
         (s (add-region s :r (engine:samples 20) (engine:samples 50)))
         (s (add-mark s :m (engine:samples 30))))
    ;; 1. Trim [10, 80) -> shifts region by -10 to [10, 40), mark to 20
    (let* ((trimmed (nami-sound::make-remap-sound
                     s '(:trim)
                     (list (nami-sound::make-pos-segment :out-start 0 :out-end 70
                                                         :source s :in-start 10 :in-end 80))
                     70))
           (r (first (sound-regions trimmed)))
           (m (first (sound-marks trimmed))))
      (is = 10 (region-start r))
      (is = 40 (region-end r))
      (is = 20 (mark-position m)))
    ;; 2. Cut [30, 40) through middle of region [20, 50) -> shortens to ONE region [20, 40) (T5)
    (let* ((cut-s (nami-sound::make-remap-sound
                   s '(:cut)
                   (list (nami-sound::make-pos-segment :out-start 0 :out-end 30
                                                       :source s :in-start 0 :in-end 30)
                         (nami-sound::make-pos-segment :out-start 30 :out-end 90
                                                       :source s :in-start 40 :in-end 100))
                   90))
           (rs (sound-regions cut-s)))
      (is = 1 (length rs))
      (is equal '((20 40))
          (mapcar (lambda (r) (list (region-start r) (region-end r))) rs))
      ;; Mark at 30 was inside the cut [30, 40), so it disappears
      (is = 0 (length (sound-marks cut-s))))
    ;; 3. Reverse [0, 100) -> region [20, 50) mirrors to [50, 80), mark 30 mirrors to 69
    (let* ((rev (nami-sound::make-remap-sound
                 s '(:reverse)
                 (list (nami-sound::make-pos-segment :out-start 0 :out-end 100
                                                     :source s :in-start 0 :in-end 100
                                                     :reversed-p t))
                 100))
           (r (first (sound-regions rev)))
           (m (first (sound-marks rev))))
      (is = 50 (region-start r))
      (is = 80 (region-end r))
      (is = 69 (mark-position m)))
    ;; 4. Concat two sounds (A then B) preserves both A's and B's regions
    (let* ((b (add-region (make-sound-from-arrays (make-array 50 :initial-element 0.0d0) :format :f64)
                          :rb (engine:samples 5) (engine:samples 15)))
           (joined (nami-sound::make-remap-sound
                    s '(:join)
                    (list (nami-sound::make-pos-segment :out-start 0 :out-end 100
                                                        :source s :in-start 0 :in-end 100)
                          (nami-sound::make-pos-segment :out-start 100 :out-end 150
                                                        :source b :in-start 0 :in-end 50))
                    150)))
      (is = 2 (length (sound-regions joined)))
      (is = 20 (region-start (find-region joined :r)))
      (is = 105 (region-start (find-region joined :rb)))
      (is = 115 (region-end (find-region joined :rb))))))

(define-test region-splicing-crossfade-tests
  :parent nami-sound/tests
  (let* ((n 100)
         (s (make-sound-from-arrays (make-array n :element-type 'double-float :initial-element 1.0d0)
                                    :sample-rate 1000 :format :f64))
         (zero-fn (lambda (sub)
                    (make-sound-from-arrays
                     (make-array (sound-frames sub) :element-type 'double-float :initial-element 0.0d0)
                     :sample-rate (sound-rate sub) :format :f64))))
    ;; With :crossfade 0 -> hard boundary
    (let* ((hard (apply-to-region s (list (engine:samples 30) (engine:samples 70))
                                  zero-fn :crossfade 0))
           (v (aref (sound-samples hard) 0)))
      (is = 1.0d0 (aref v 29))
      (is = 0.0d0 (aref v 30))
      (is = 0.0d0 (aref v 69))
      (is = 1.0d0 (aref v 70)))
    ;; With default 10 ms crossfade at 1000 Hz (10 samples) -> smooth transition
    (let* ((smooth (apply-to-region s (list (engine:samples 30) (engine:samples 70))
                                    zero-fn :crossfade *default-crossfade*))
           (v (aref (sound-samples smooth) 0)))
      (is = 1.0d0 (aref v 29))
      ;; Inside left crossfade [30, 40): strictly between 0 and 1, monotonically decreasing
      (true (< 0.0d0 (aref v 30) 1.0d0))
      (true (< (aref v 35) (aref v 32)))
      ;; Middle [40, 60): pure 0.0
      (is = 0.0d0 (aref v 50))
      ;; Inside right crossfade [60, 70): strictly between 0 and 1, monotonically increasing
      (true (< 0.0d0 (aref v 65) 1.0d0))
      (true (> (aref v 68) (aref v 62)))
      (is = 1.0d0 (aref v 70)))))

(define-test region-tracking-and-splicing-edge-cases-tests
  :parent nami-sound/tests
  ;; 1. Repeated full-sound region [0, N) stays 2 distinct regions (NOT coalesced into [0, 2N))
  (let* ((s (add-region (make-sound-from-arrays (make-array 50 :initial-element 0.0d0) :format :f64)
                        :full (engine:samples 0) (engine:samples 50)))
         (rep (nami-sound::make-remap-sound
               s '(:repeat 2)
               (list (nami-sound::make-pos-segment :out-start 0 :out-end 50 :source s :in-start 0 :in-end 50)
                     (nami-sound::make-pos-segment :out-start 50 :out-end 100 :source s :in-start 0 :in-end 50))
               100))
         (regs (sound-regions rep)))
    (is = 2 (length regs))
    (is equal '(0 50) (list (region-start (first regs)) (region-end (first regs))))
    (is equal '(50 100) (list (region-start (second regs)) (region-end (second regs)))))
  ;; 2. Ping-pong (forward then reversed) keeps 2 distinct regions
  (let* ((s (add-region (make-sound-from-arrays (make-array 40 :initial-element 0.0d0) :format :f64)
                        :all (engine:samples 0) (engine:samples 40)))
         (pp (nami-sound::make-remap-sound
              s '(:pingpong)
              (list (nami-sound::make-pos-segment :out-start 0 :out-end 40 :source s :in-start 0 :in-end 40 :reversed-p nil)
                    (nami-sound::make-pos-segment :out-start 40 :out-end 80 :source s :in-start 0 :in-end 40 :reversed-p t))
              80)))
    (is = 2 (length (sound-regions pp))))
  ;; 3. regions-from-markers (NB6: imports marks/regions/labels consistently with read-sound, idempotent)
  (let* ((s (make-sound-from-arrays (make-array 100 :initial-element 0.0d0)
                                    :metadata '(:markers ((:position 10 :name "start")
                                                          (:position 90 :name "end")
                                                          (:position 20 :name ":lbl" :purpose "lbl " :length 30 :text "hi")))))
         (s2 (regions-from-markers s))
         (s3 (regions-from-markers s2)))
    (is = 2 (length (sound-marks s2)))
    (is = 1 (length (sound-labels s2)))
    (is = 10 (mark-position (first (sound-marks s2))))
    (is = 90 (mark-position (second (sound-marks s2))))
    (is = 2 (length (sound-marks s3)))
    (is = 1 (length (sound-labels s3)))
    ;; NB3: after trim, regions-from-markers does not re-add stale pre-edit markers
    (let* ((trimmed (trim s2 (engine:samples 5) (engine:samples 95)))
           (re-imp (regions-from-markers trimmed)))
      (is equal '(5 85) (mapcar #'mark-position (sound-marks re-imp)))))
  ;; 3b. Duplicate-name ambiguity error + use-first restart (earliest by start frame)
  (let* ((base (make-sound-from-arrays (make-array 100 :initial-element 0.0d0) :format :f64))
         ;; Add later span first to verify use-first picks earliest start frame (10, not 50)
         (dup (add-region (add-region base :verse (engine:samples 50) (engine:samples 80))
                          :verse (engine:samples 10) (engine:samples 30))))
    (fail (find-region dup :verse) invalid-region)
    (fail (resolve-region dup :verse) invalid-region)
    (let ((chosen (handler-bind ((invalid-region (lambda (c) (use-first c))))
                    (find-region dup :verse))))
      (is = 10 (region-start chosen))
      (is = 30 (region-end chosen)))
    (multiple-value-bind (rs re)
        (handler-bind ((invalid-region (lambda (c) (use-first c))))
          (resolve-region dup :verse))
      (is = 10 rs)
      (is = 30 re)))
  ;; 3c. Real boundary-mark deduplication across TWO distinct sources:
  ;; s has :end-mark at 50 (end of s); (reverse-sound s) maps that same mark ID to 0.
  ;; Joining (s, (reverse-sound s)) maps BOTH sources' mark to out=50; dedup keeps ONE!
  (let* ((s (add-mark (make-sound-from-arrays (make-array 50 :initial-element 0.0d0) :format :f64)
                      :end-mark (engine:samples 50)))
         (rev (reverse-sound s))
         (pp (join-sounds (list s rev) :crossfade 0)))
    (is equal '(50) (mapcar #'mark-position (sound-marks pp))))
  ;; 4. apply-to-region with delta > 0 and delta < 0, plus small *chunk-frames*
  (let* ((s (make-sound-from-arrays (make-array 100 :element-type 'double-float :initial-element 1.0d0)
                                    :sample-rate 1000 :format :f64))
         (s (add-mark (add-region s :tail (engine:samples 80) (engine:samples 95)) :m (engine:samples 85)))
         ;; Replace [30, 50) (len 20) with 40 zeros (delta = +20)
         (longer (apply-to-region s (list (engine:samples 30) (engine:samples 50))
                                  (lambda (sub)
                                    (declare (ignore sub))
                                    (make-sound-from-arrays (make-array 40 :element-type 'double-float :initial-element 0.0d0)
                                                            :sample-rate 1000 :format :f64))
                                  :crossfade 0.005d0))
         ;; Replace [30, 70) (len 40) with 20 zeros (delta = -20)
         (shorter (apply-to-region s (list (engine:samples 30) (engine:samples 70))
                                   (lambda (sub)
                                     (declare (ignore sub))
                                     (make-sound-from-arrays (make-array 20 :element-type 'double-float :initial-element 0.0d0)
                                                             :sample-rate 1000 :format :f64))
                                   :crossfade 0.005d0)))
    (is = 120 (sound-frames longer))
    (is = 80 (sound-frames shorter))
    ;; Regions/marks after r-end shifted by delta
    (is = 100 (region-start (find-region longer :tail)))
    (is = 115 (region-end (find-region longer :tail)))
    (is = 105 (mark-position (find-mark longer :m)))
    (is = 60 (region-start (find-region shorter :tail)))
    (is = 65 (mark-position (find-mark shorter :m)))
    ;; Verify both edges crossfade smoothly & chunk-size invariance holds
    (let* ((v-whole (let ((*chunk-frames* 200)) (clear-cache) (aref (sound-samples longer) 0)))
           (v-small (let ((*chunk-frames* 13)) (clear-cache) (aref (sound-samples longer) 0))))
      (is equalp v-whole v-small)
      (is = 1.0d0 (aref v-whole 29))
      (true (< 0.0d0 (aref v-whole 32) 1.0d0))
      (is = 0.0d0 (aref v-whole 50))
      (true (< 0.0d0 (aref v-whole 67) 1.0d0))
      (is = 1.0d0 (aref v-whole 70))))
  ;; 5. Channel-selective apply-to-region: untargeted channel untouched; delta != 0 signals sound-error
  (let* ((ch0 (make-array 40 :element-type 'double-float :initial-element 1.0d0))
         (ch1 (make-array 40 :element-type 'double-float :initial-element 0.5d0))
         (st (make-sound-from-arrays (list ch0 ch1) :sample-rate 1000 :format :f64))
         (sel (make-selection 10 30 :channels '(0)))
         (res (apply-to-region st sel
                               (lambda (sub)
                                 (make-sound-from-arrays
                                  (list (make-array (sound-frames sub) :element-type 'double-float :initial-element 0.0d0)
                                        (make-array (sound-frames sub) :element-type 'double-float :initial-element 0.0d0))
                                  :sample-rate 1000 :format :f64))
                               :crossfade 0))
         (out (sound-samples res)))
    (is = 0.0d0 (aref (aref out 0) 20))
    (is = 0.5d0 (aref (aref out 1) 20))
    (fail (apply-to-region st sel
                           (lambda (sub)
                             (declare (ignore sub))
                             (make-sound-from-arrays
                              (list (make-array 10 :element-type 'double-float :initial-element 0.0d0)
                                    (make-array 10 :element-type 'double-float :initial-element 0.0d0))
                              :sample-rate 1000 :format :f64))
                           :crossfade 0)
          sound-error)))
