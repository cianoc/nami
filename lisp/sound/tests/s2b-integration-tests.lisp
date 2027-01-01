(in-package #:nami-sound/engine-tests)

;;;; S2b Task 9 end-to-end integration, stacked-chain progress & scaling tests:
;;;; - Laziness, eval-async monotonic progress, cancellation without cache
;;;;   poisoning, :region scoping, and source immutability across all S2b ops.
;;;; - Multi-stage fused spectral pipelines (identity & synthetic) +
;;;;   compute-spectrogram on fused spectral chains.
;;;; - Stacked audio chains across S2b ops (progress without jumps <= 0.20).
;;;; - 1 s vs 4 s stereo scaling and bounded retained heap memory under
;;;;   *cache-budget-mb* = 1.0 MB.

(define-test s2b-all-ops-eval-async-cancel-and-region-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let* ((sr 48000)
         (n 24000) ; 0.5 s stereo off-bin two-tone sound
         (l (make-array n :element-type 'double-float))
         (r (make-array n :element-type 'double-float)))
    (dotimes (i n)
      (setf (aref l i) (+ (* 0.30d0 (sin (/ (* 2.0d0 pi 437.3d0 i) sr)))
                          (* 0.15d0 (sin (/ (* 2.0d0 pi 1511.7d0 i) sr))))
            (aref r i) (+ (* 0.25d0 (sin (/ (* 2.0d0 pi 437.3d0 i) sr)))
                          (* 0.18d0 (sin (/ (* 2.0d0 pi 1511.7d0 i) sr))))))
    (let* ((orig-l (copy-seq l))
           (orig-r (copy-seq r))
           (s (make-sound-from-arrays (list l r) :sample-rate sr :format :f64))
           (s2 (gain s -3.0d0))
           (reg (list (engine:samples 6000) (engine:samples 18000)))
           (stateful-maker
             (lambda ()
               (let ((prev nil))
                 (lambda (mags phases info)
                   (declare (ignore phases))
                   (unless prev
                     (setf prev (make-array (getf info :channels) :initial-element nil)))
                   (let* ((c (getf info :channel))
                          (pm (aref prev c)))
                     (if pm
                         (dotimes (k (length mags))
                           (let ((v (max (aref mags k) (* 0.80d0 (aref pm k)))))
                             (setf (aref mags k) v (aref pm k) v)))
                         (setf (aref prev c) (copy-seq mags))))))))
           (stateless-fn
             (lambda (mags phases info)
               (declare (ignore phases info))
               (dotimes (k (length mags))
                 (setf (aref mags k) (* 0.75d0 (aref mags k))))))
           (specs
             (list
              (list :filter-static
                    (lambda (src)
                      (filter-spectrum src '((0 0.0) (800 0.0) (2000 -18.0))
                                       :unit :db :fft-size 1024 :hop 256))
                    (lambda (src)
                      (filter-spectrum src '((0 0.0) (800 0.0) (2000 -18.0))
                                       :unit :db :fft-size 1024 :hop 256
                                       :region reg :crossfade 0)))
              (list :filter-tv
                    (lambda (src)
                      (filter-spectrum src (lambda (f tm)
                                             (if (< f (+ 600.0d0 (* 1200.0d0 tm))) 1.0d0 0.25d0))
                                       :time-varying t :fft-size 1024 :hop 256))
                    (lambda (src)
                      (filter-spectrum src (lambda (f tm)
                                             (if (< f (+ 600.0d0 (* 1200.0d0 tm))) 1.0d0 0.25d0))
                                       :time-varying t :fft-size 1024 :hop 256
                                       :region reg :crossfade 0)))
              (list :gate-spectrum
                    (lambda (src)
                      (gate-spectrum src -30.0d0 :fft-size 1024 :hop 256))
                    (lambda (src)
                      (gate-spectrum src -30.0d0 :fft-size 1024 :hop 256
                                     :region reg :crossfade 0)))
              (list :trace-partials
                    (lambda (src)
                      (trace-partials src 2 :fft-size 1024 :hop 256))
                    (lambda (src)
                      (trace-partials src 2 :fft-size 1024 :hop 256
                                      :region reg :crossfade 0)))
              (list :average-single
                    (lambda (src)
                      (average-spectrum src :duration 0.30d0 :fft-size 1024 :hop 256 :seed 77))
                    (lambda (src)
                      (average-spectrum src :duration 0.20d0 :fft-size 1024 :hop 256 :seed 77
                                        :region reg :crossfade 0)))
              (list :average-pool
                    (lambda (src)
                      (average-spectrum (list src s2) :weights '(0.7d0 0.3d0)
                                        :duration 0.30d0 :fft-size 1024 :hop 256 :seed 77))
                    nil)
              (list :edit-stateless
                    (lambda (src)
                      (edit-spectrum src stateless-fn :fft-size 1024 :hop 256))
                    (lambda (src)
                      (edit-spectrum src stateless-fn :fft-size 1024 :hop 256
                                     :region reg :crossfade 0)))
              (list :edit-stateful
                    (lambda (src)
                      (edit-spectrum src stateful-maker :stateful t :fft-size 1024 :hop 256))
                    (lambda (src)
                      (edit-spectrum src stateful-maker :stateful t :fft-size 1024 :hop 256
                                     :region reg :crossfade 0))))))
      (dolist (spec specs)
        (destructuring-bind (name whole-fn region-fn) spec
          (clear-cache)
          (let* ((snd (funcall whole-fn s))
                 (out-n (sound-frames snd)))
            (when (eq (nami-sound::sound-op-kind snd) :whole-buffer)
              (false (nami-sound::sound-whole-computed-p snd)
                     "~A computed eagerly on construction" name))
            (let* ((ref (sound-samples snd))
                   (snd2 (funcall whole-fn s))
                   (fut (eval-async snd2))
                   (got (await-sound fut))
                   (progs nil))
              (clear-cache)
              (nami-sound::pull-frames (funcall whole-fn s) 0 out-n
                                       :progress-fn (lambda (p) (push p progs)))
              (setf progs (nreverse progs))
              (is = 2 (length got))
              (is = out-n (length (aref got 0)))
              (is = 1.0d0 (future-progress fut))
              (is equalp (aref ref 0) (aref got 0))
              (is equalp (aref ref 1) (aref got 1))
              (true (and progs (every (lambda (p) (and (<= 0.0d0 p) (<= p 1.0d0))) progs)))
              (is = 1.0d0 (car (last progs)))
              (true (loop for (a b) on progs while b always (<= a (+ b 1.0d-9)))
                    "~A progress not monotonic: ~S" name progs)
              ;; Mid-run cancellation does NOT poison cache
              (clear-cache)
              (let* ((snd-c (funcall whole-fn s))
                     (cancel-now nil))
                (fail (nami-sound::pull-frames
                       snd-c 0 out-n
                       :progress-fn (lambda (p) (when (> p 0.05d0) (setf cancel-now t)))
                       :cancel-check-fn (lambda () cancel-now))
                      sound-cancelled)
                (let ((after-cancel (await-sound (eval-async snd-c))))
                  (is equalp (aref ref 0) (aref after-cancel 0))
                  (is equalp (aref ref 1) (aref after-cancel 1))))))
          (when region-fn
            (let* ((rsnd (funcall region-fn s))
                   (rsyn (sound-samples rsnd))
                   (rasy (await-sound (eval-async (funcall region-fn s))))
                   (rn (sound-frames rsnd)))
              (is equalp (aref rsyn 0) (aref rasy 0))
              (is equalp (aref rsyn 1) (aref rasy 1))
              (is = (aref orig-l 1000) (aref (aref rasy 0) 1000))
              (is = (aref orig-r 1000) (aref (aref rasy 1) 1000))
              (is = (aref orig-l (- n 1000)) (aref (aref rasy 0) (- rn 1000)))
              (is = (aref orig-r (- n 1000)) (aref (aref rasy 1) (- rn 1000)))))))
      (is equalp orig-l (aref (sound-samples s) 0))
      (is equalp orig-r (aref (sound-samples s) 1)))))

(define-test s2b-fused-and-stacked-chains-progress-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let* ((sr 48000)
         (n 48000) ; 1.0 s mono off-bin two-tone sound
         (arr (make-array n :element-type 'double-float)))
    (dotimes (i n)
      (setf (aref arr i) (+ (* 0.35d0 (sin (/ (* 2.0d0 pi 443.1d0 i) sr)))
                            (* 0.15d0 (sin (/ (* 2.0d0 pi 1327.9d0 i) sr))))))
    (let* ((s0 (add-mark
                (add-region
                 (make-sound-from-arrays
                  arr :sample-rate sr :format :f64
                  :metadata '(:loops ((:mode :forward :start 4800 :end 43200 :count 0))))
                 :mid 0.1d0 0.8d0)
                :m 0.5d0))
           (orig (copy-seq arr)))
      ;; 1. Full fused in-place S2b spectral chain + compute-spectrogram directly on chain
      (let* ((sp (edit-spectrum
                  (trace-partials
                   (gate-spectrum
                    (filter-spectrum (analyse s0 :size 2048 :hop 512)
                                     '((0 0.0) (800 0.0) (1100 -36.0)) :unit :db)
                    -40.0d0)
                   1)
                  (lambda (m p info)
                    (declare (ignore p info))
                    (dotimes (k (length m))
                      (setf (aref m k) (* 0.9d0 (aref m k)))))))
             (sg (compute-spectrogram sp :columns 16))
             (out (resynthesise sp))
             (v (aref (await-sound (eval-async out)) 0))
             (f-meas (%estimate-offbin-freq (subseq v 8000 (- n 8000)) sr 443.1d0)))
        (true (spectralp sp))
        (is eq :identity (nami-sound::spectral-map-kind sp))
        (is = 16 (getf sg :frames))
        (is = n (sound-frames out))
        (is = 1 (length (sound-regions out)))
        (is = 1 (length (sound-marks out)))
        (is = 1 (length (getf (sound-metadata out) :loops)))
        (true (<= (abs (- f-meas 443.1d0)) 1.0d0)))

      ;; 2. Fused synthetic S2b chain: analyse -> filter -> average -> edit -> resynthesise
      (let* ((warn-count 0)
             (sp (edit-spectrum
                  (average-spectrum
                   (filter-spectrum (analyse s0 :size 2048 :hop 512)
                                    '((0 0.0) (800 0.0) (1100 -36.0)) :unit :db)
                   :duration 0.4d0 :seed 77)
                  (lambda (m p info)
                    (declare (ignore p info))
                    (dotimes (k (length m))
                      (setf (aref m k) (* 0.9d0 (aref m k)))))))
             (out (handler-bind ((warning (lambda (w)
                                            (declare (ignore w))
                                            (incf warn-count)
                                            (muffle-warning))))
                    (resynthesise sp)))
             (v (aref (await-sound (eval-async out)) 0))
             (f-meas (%estimate-offbin-freq (subseq v 4000 15000) sr 443.1d0)))
        (is eq :synthetic (nami-sound::spectral-map-kind sp))
        (is eq :local (nami-sound::sound-op-kind out))
        (is = 1 warn-count)
        (is = 0 (length (sound-regions out)))
        (is = 0 (length (sound-marks out)))
        (is = 0 (length (getf (sound-metadata out) :loops)))
        (is = 19200 (sound-frames out))
        (true (<= (abs (- f-meas 443.1d0)) 1.0d0)))

      ;; 3. Stacked audio chains across S2b ops: monotonic progress without jumps (> 0.20)
      (let* ((stateful-maker
               (lambda ()
                 (let ((prev nil))
                   (lambda (m p info)
                     (declare (ignore p info))
                     (if prev
                         (dotimes (k (length m))
                           (let ((v (max (aref m k) (* 0.8d0 (aref prev k)))))
                             (setf (aref m k) v (aref prev k) v)))
                         (setf prev (copy-seq m)))))))
             (chains
               (list
                (cons :gate-on-filter
                      (gate-spectrum
                       (filter-spectrum s0 '((0 1.0) (1000 1.0) (2000 0.2)) :fft-size 2048 :hop 512)
                       -40.0d0 :fft-size 2048 :hop 512))
                (cons :trace-on-gate
                      (trace-partials
                       (gate-spectrum s0 -40.0d0 :fft-size 2048 :hop 512)
                       2 :fft-size 2048 :hop 512))
                (cons :stateful-on-filter
                      (edit-spectrum
                       (filter-spectrum s0 '((0 1.0) (1000 1.0) (2000 0.2)) :fft-size 2048 :hop 512)
                       stateful-maker :stateful t :fft-size 2048 :hop 512))
                (cons :average-on-filter
                      (average-spectrum
                       (filter-spectrum s0 '((0 1.0) (1000 1.0) (2000 0.2)) :fft-size 2048 :hop 512)
                       :duration 0.5d0 :fft-size 2048 :hop 512))
                (cons :filter-on-pv-keep
                      (filter-spectrum
                       (pitch-shift s0 5 :method :phase-vocoder :formants :keep :fft-size 2048 :hop 512)
                       '((0 1.0) (2000 1.0) (4000 0.2)) :fft-size 2048 :hop 512)))))
        (dolist (c chains)
          (destructuring-bind (tag . snd) c
            (clear-cache)
            (let ((progs nil))
              (nami-sound::pull-frames snd 0 (sound-frames snd)
                                       :progress-fn (lambda (p) (push p progs)))
              (let* ((asc (nreverse progs))
                     (first-pos (find-if #'plusp asc))
                     (max-jump (loop for (a b) on asc while b maximize (- b a))))
                (format t "~&; S2b T9 stacked progress (~20A): n=~3D first+=~,3F max-jump=~,3F last=~,3F~%"
                        tag (length asc) (or first-pos 0.0d0) max-jump (car (last asc)))
                (is = 1.0d0 (car (last asc)))
                (true (loop for (a b) on asc while b always (<= a (+ b 1.0d-9)))
                      "~A progress not monotonic" tag)
                (true (and first-pos (<= first-pos 0.20d0))
                      "~A first positive progress ~,3F > 0.20" tag first-pos)
                (true (<= max-jump 0.20d0)
                      "~A progress jump ~,3F > 0.20" tag max-jump))))))
      (is equalp orig (aref (sound-samples s0) 0)))))

(define-test s2b-scaling-and-memory-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; 1 s vs 4 s stereo scaling across all 6 S2b ops (and compute-spectrogram).
  ;; Verifies bounded retained heap after clear-cache + full GC (< 4.0 MB, matching
  ;; approved edit-spectrum-tests bound) and logs exact 1 s / 4 s timings and ratios.
  (let* ((sr 48000)
         (make-st (lambda (dur)
                    (let* ((n (round (* dur sr)))
                           (l (make-array n :element-type 'double-float))
                           (r (make-array n :element-type 'double-float)))
                      (dotimes (i n)
                        (setf (aref l i) (* 0.35d0 (sin (/ (* 2.0d0 pi 443.1d0 i) sr)))
                              (aref r i) (* 0.30d0 (sin (/ (* 2.0d0 pi 661.7d0 i) sr)))))
                      (make-sound-from-arrays (list l r) :sample-rate sr :format :f64))))
         (s1 (funcall make-st 1.0d0))
         (s4 (funcall make-st 4.0d0))
         (stateful-maker
           (lambda ()
             (let ((prev nil))
               (lambda (m p info)
                 (declare (ignore p))
                 (unless prev (setf prev (make-array (getf info :channels) :initial-element nil)))
                 (let* ((c (getf info :channel)) (pm (aref prev c)))
                   (if pm
                       (dotimes (k (length m))
                         (let ((v (max (aref m k) (* 0.8d0 (aref pm k)))))
                           (setf (aref m k) v (aref pm k) v)))
                       (setf (aref prev c) (copy-seq m))))))))
         (ops (list
               (cons :filter-spectrum
                     (lambda (s) (filter-spectrum s '((0 1.0) (1000 0.5) (4000 0.1)))))
               (cons :gate-spectrum
                     (lambda (s) (gate-spectrum s -36.0d0)))
               (cons :trace-partials
                     (lambda (s) (trace-partials s 4)))
               (cons :average-spectrum
                     (lambda (s) (average-spectrum s :duration 0.5d0)))
               (cons :edit-stateless
                     (lambda (s) (edit-spectrum s (lambda (m p info)
                                                    (declare (ignore p info))
                                                    (dotimes (k (length m))
                                                      (setf (aref m k) (* 0.8d0 (aref m k))))))))
               (cons :edit-stateful
                     (lambda (s) (edit-spectrum s stateful-maker :stateful t)))
               (cons :compute-spectrogram
                     (lambda (s) (compute-spectrogram s :columns 32))))))
    (dolist (op ops)
      (destructuring-bind (name . fn) op
        (labels ((eval-once (snd)
                   ;; Return only plain scalars (never put Parachute IS forms over
                   ;; RES or CH here, since Parachute stores result thunks on the
                   ;; report and would pin the 4s stereo buffers across GC!).
                   (let* ((t0 (get-internal-real-time))
                          (res (funcall fn snd))
                          (ok (if (soundp res)
                                  (let ((ch (sound-samples res)))
                                    (and (= 2 (length ch))
                                         (= (sound-frames res) (length (aref ch 0)))))
                                  (= 32 (getf res :frames))))
                          (ms (* 1000.0d0 (/ (- (get-internal-real-time) t0)
                                             (float internal-time-units-per-second 1.0d0)))))
                     (values ms ok)))
                 (run-once (snd)
                   (clear-cache)
                   (sb-ext:gc :full t)
                   (let ((before (sb-kernel:dynamic-usage)))
                     (multiple-value-bind (ms ok) (eval-once snd)
                       (true ok "~A output shape check failed" name)
                       (clear-cache)
                       (sb-ext:gc :full t)
                       (let* ((after (sb-kernel:dynamic-usage))
                              (ret-mb (/ (float (max 0 (- after before)) 1.0d0) (* 1024.0d0 1024.0d0))))
                         (values ms ret-mb))))))
          (declare (notinline eval-once))
          (multiple-value-bind (ms1 mb1) (run-once s1)
            (multiple-value-bind (ms4 mb4) (run-once s4)
              (let ((ratio (/ ms4 (max ms1 0.1d0))))
                (format t "~&; S2b T9 scaling (~19A stereo): 1s=~6,1Fms 4s=~6,1Fms (~,2Fx) | ret: 1s=~,2FMB 4s=~,2FMB~%"
                        name ms1 ms4 ratio mb1 mb4)
                (true (< mb4 4.0d0) "~A 4s retained ~,2F MB >= 4.0 MB" name mb4)))))))))
