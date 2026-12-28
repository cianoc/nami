(in-package #:nami-sound/engine-tests)

;;;; Engine/harness tests for S2a Task 4: TIME-STRETCH :METHOD :PAULSTRETCH
;;;; and :METHOD :NESSSTRETCH (exact lengths at 0.5x..8x, off-bin Goertzel
;;;; spectral preservation, seeded determinism, stereo :channel-link T vs NIL,
;;;; multi-resolution doublet + click comparison where :nessstretch resolves
;;;; the low doublet while keeping the high click sharper in time than
;;;; :paulstretch, :region, eval-async/cancel, and time/memory scaling).

(defun %bandpass-rms-envelope (vec sr freq &key (win-samples 256) (step 64))
  "Independent time-varying single-frequency Goertzel envelope of VEC at FREQ."
  (let* ((n (length vec))
         (nb (max 1 (floor (max 0 (- n win-samples)) step)))
         (env (make-array nb :element-type 'double-float :initial-element 0.0d0)))
    (dotimes (b nb env)
      (let ((a (* b step)))
        (setf (aref env b) (%goertzel-complex vec sr freq :start a :end (+ a win-samples)))))))

(defun %incoherent-tone-rms (vec sr freq &key (start 0) (end (length vec))
                                              (win-samples 2048) (step 1024))
  "Independent short-time RMS Goertzel amplitude at FREQ across [START, END),
insensitive to frame-to-frame random phase decorrelation."
  (let* ((len (- end start))
         (nb (max 1 (1+ (floor (max 0 (- len win-samples)) step))))
         (sum2 0.0d0))
    (dotimes (b nb (sqrt (/ sum2 (float nb 1.0d0))))
      (let* ((a (+ start (* b step)))
             (e (min end (+ a win-samples)))
             (m (%goertzel-complex vec sr freq :start a :end e)))
        (incf sum2 (* m m))))))

(defun %envelope-spread-ms (env sr step)
  "Computes RMS temporal spread (standard deviation in ms) around peak of ENV."
  (let* ((nb (length env))
         (wsum 0.0d0)
         (mean 0.0d0))
    (dotimes (i nb)
      (let ((w (expt (aref env i) 2)))
        (incf wsum w)
        (incf mean (* w i))))
    (when (<= wsum 1.0d-30) (return-from %envelope-spread-ms 0.0d0))
    (setf mean (/ mean wsum))
    (let ((var 0.0d0))
      (dotimes (i nb)
        (let ((d (- i mean)))
          (incf var (* (expt (aref env i) 2) d d))))
      (* 1000.0d0 (/ (* (sqrt (/ var wsum)) step) (float sr 1.0d0))))))

(define-test paulstretch-and-nessstretch-core-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let* ((sr 48000)
         (n (* 1 sr))
         ;; Off-bin two-tone signal: 113.7 Hz (low) + 3517.3 Hz (high)
         (arr (let ((a (make-array n :element-type 'double-float)))
                (dotimes (i n a)
                  (setf (aref a i)
                        (+ (* 0.4d0 (sin (/ (* 2.0d0 pi 113.7d0 i) sr)))
                           (* 0.35d0 (sin (/ (* 2.0d0 pi 3517.3d0 i) sr))))))))
         (orig-copy (copy-seq arr))
         (s (make-sound-from-arrays arr :sample-rate sr :format :f64)))

    ;; 1. Exact output frame counts across 0.5x, 2.0x, 4.0x, 8.0x (and empty/short)
    (let ((empty (make-silence (engine:samples 0) :sample-rate sr :format :f64))
          (short (%make-tone-sound 437.3d0 (/ 128.0d0 sr) sr)))
      (dolist (meth '(:paulstretch :nessstretch))
        (is = 0 (sound-frames (time-stretch empty 4.0d0 :method meth)))
        (is = 0 (length (aref (sound-samples (time-stretch empty 4.0d0 :method meth)) 0)))
        (let ((st-s (if (eq meth :paulstretch)
                        (time-stretch short 4.0d0 :method :paulstretch :fft-size 2048)
                        (time-stretch short 4.0d0 :method :nessstretch :min-fft-size 256 :max-fft-size 2048))))
          (is = 512 (sound-frames st-s))
          (is = 512 (length (aref (sound-samples st-s) 0))))))

    (dolist (ratio '(0.5d0 2.0d0 4.0d0 8.0d0))
      (let* ((exp-n (round (* n (rational ratio))))
             (ps (time-stretch s ratio :method :paulstretch :fft-size 8192 :seed 101))
             (ns (time-stretch s ratio :method :nessstretch :min-fft-size 512 :max-fft-size 16384 :seed 101)))
        (is = exp-n (sound-frames ps))
        (is = exp-n (sound-frames ns))
        (when (= ratio 4.0d0)
          (let* ((vp (aref (sound-samples ps) 0))
                 (vn (aref (sound-samples ns) 0))
                 (a (floor exp-n 4))
                 (b (* 3 a)))
            (is = exp-n (length vp))
            (is = exp-n (length vn))
            ;; Independent short-time Goertzel check: energy at both 113.7 Hz & 3517.3 Hz
            ;; dominates off-tone 1000 Hz (incoherent RMS avoids 1/sqrt(M) random-phase cancellation).
            (dolist (pair (list (cons :paulstretch vp) (cons :nessstretch vn)))
              (destructuring-bind (tag . v) pair
                (let* ((m-lo (%incoherent-tone-rms v sr 113.7d0 :start a :end b))
                       (m-hi (%incoherent-tone-rms v sr 3517.3d0 :start a :end b))
                       (m-bg (%incoherent-tone-rms v sr 1000.0d0 :start a :end b))
                       (rms-in (%rms-slice arr 4000 (- n 4000)))
                       (rms-out (%rms-slice v a b))
                       (lvl-db (* 20.0d0 (log (/ (max rms-out 1.0d-12) rms-in) 10.0d0))))
                  (format t "~&; Task 4 measure (~A 4x 113.7+3517.3Hz): rms-lo=~,4F rms-hi=~,4F rms-bg=~,2E lvl=~,2F dB~%"
                          tag m-lo m-hi m-bg lvl-db)
                  (true (> m-lo m-bg))
                  (true (> m-hi m-bg))
                  (true (<= (abs lvl-db) 1.5d0)
                        "~A 4x two-tone level ~,2F dB exceeded +-1.5 dB" tag lvl-db))))))))

    ;; DC preservation & finiteness check (DC bin stays strictly real, sign preserved)
    (let* ((dc-arr (make-array 24000 :element-type 'double-float))
           (_ (dotimes (i 24000)
                (setf (aref dc-arr i) (+ 0.25d0 (* 0.2d0 (sin (/ (* 2.0d0 pi 437.3d0 i) sr)))))))
           (dc-snd (make-sound-from-arrays dc-arr :sample-rate sr :format :f64)))
      (declare (ignore _))
      (dolist (meth '(:paulstretch :nessstretch))
        (let* ((st (if (eq meth :paulstretch)
                       (time-stretch dc-snd 2.0d0 :method :paulstretch :fft-size 4096 :seed 11)
                       (time-stretch dc-snd 2.0d0 :method :nessstretch :min-fft-size 512 :max-fft-size 4096 :seed 11)))
               (v (aref (sound-samples st) 0))
               (mid-mean (/ (loop for i from 12000 below 36000 sum (aref v i)) 24000.0d0)))
          (false (some (lambda (x) (or (sb-ext:float-nan-p x) (sb-ext:float-infinity-p x))) v))
          (true (plusp mid-mean)))))

    ;; Source immutability
    (is equalp orig-copy (aref (sound-samples s) 0))

    ;; 2. Seeded determinism (same seed bit-identical, different seed differs)
    (dolist (meth '(:paulstretch :nessstretch))
      (let* ((s1 (if (eq meth :paulstretch)
                     (time-stretch s 2.0d0 :method :paulstretch :fft-size 4096 :seed 42)
                     (time-stretch s 2.0d0 :method :nessstretch :min-fft-size 512 :max-fft-size 4096 :seed 42)))
             (s2 (if (eq meth :paulstretch)
                     (time-stretch s 2.0d0 :method :paulstretch :fft-size 4096 :seed 42)
                     (time-stretch s 2.0d0 :method :nessstretch :min-fft-size 512 :max-fft-size 4096 :seed 42)))
             (s3 (if (eq meth :paulstretch)
                     (time-stretch s 2.0d0 :method :paulstretch :fft-size 4096 :seed 99)
                     (time-stretch s 2.0d0 :method :nessstretch :min-fft-size 512 :max-fft-size 4096 :seed 99)))
             (v1 (aref (sound-samples s1) 0))
             (v2 (aref (sound-samples s2) 0))
             (v3 (aref (sound-samples s3) 0)))
        (is equalp v1 v2)
        (false (equalp v1 v3))))

    ;; 3. Stereo :channel-link T preserves mono-in-stereo identity and 12-sample lag;
    ;;    :channel-link NIL decorrelates channels.
    (let* ((base (aref (sound-samples (%make-tone-sound 437.3d0 0.5d0 sr :amp 0.4d0)) 0))
           (len (length base))
           (delay 12)
           (r-del (make-array len :element-type 'double-float :initial-element 0.0d0)))
      (loop for i from delay below len do (setf (aref r-del i) (aref base (- i delay))))
      (let ((s-mono2 (make-sound-from-arrays (list base (copy-seq base)) :sample-rate sr :format :f64))
            (s-del   (make-sound-from-arrays (list base r-del) :sample-rate sr :format :f64)))
        (dolist (meth '(:paulstretch :nessstretch))
          (flet ((run (snd link)
                   (if (eq meth :paulstretch)
                       (sound-samples (time-stretch snd 2.0d0 :method :paulstretch :fft-size 4096 :seed 7 :channel-link link))
                       (sound-samples (time-stretch snd 2.0d0 :method :nessstretch :min-fft-size 512 :max-fft-size 4096 :seed 7 :channel-link link)))))
            (let* ((cm-link (run s-mono2 t))
                   (cm-un   (run s-mono2 nil))
                   (cd-link (run s-del t))
                   (lag (%cross-corr-lag (aref cd-link 0) (aref cd-link 1) 40 :start 8000 :end 40000)))
              (format t "~&; Task 4 measure (~A stereo 12-sample delay): lag=~D~%" meth lag)
              (is equalp (aref cm-link 0) (aref cm-link 1))
              (false (equalp (aref cm-un 0) (aref cm-un 1)))
              (is = delay lag))))))

    ;; 4. :region and eval-async progress/cancellation
    (let* ((reg (list (engine:samples 12000) (engine:samples 24000)))
           (ps-reg (time-stretch s 2.0d0 :method :paulstretch :fft-size 2048 :region reg :crossfade 0))
           (ns-reg (time-stretch s 2.0d0 :method :nessstretch :min-fft-size 512 :max-fft-size 4096 :region reg :crossfade 0))
           (fut (eval-async ns-reg))
           (res (await-sound fut))
           (vp (aref (sound-samples ps-reg) 0))
           (vn (aref res 0)))
      (is = (+ n 12000) (sound-frames ps-reg))
      (is = (+ n 12000) (sound-frames ns-reg))
      (is = (aref arr 1000) (aref vp 1000))
      (is = (aref arr 1000) (aref vn 1000))
      (is = (aref arr 36000) (aref vp (+ 36000 12000)))
      (is = (aref arr 36000) (aref vn (+ 36000 12000))))
    (let ((saw-p nil)
          (should-cancel nil)
          (ns-can (time-stretch s 4.0d0 :method :nessstretch :min-fft-size 512 :max-fft-size 16384)))
      (fail (nami-sound::pull-frames ns-can 0 (sound-frames ns-can)
                                     :progress-fn (lambda (p)
                                                    (when (> p 0.15d0)
                                                      (setf saw-p t should-cancel t)))
                                     :cancel-check-fn (lambda () should-cancel))
            sound-cancelled)
      (true saw-p))))

(define-test nessstretch-multiresolution-vs-paulstretch-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; Multi-resolution check from plan.md:
  ;; Signal = steady low doublet (113.7 Hz + 131.3 Hz) + short 5 ms 4500 Hz click at t=0.5s.
  ;; Stretched 4x:
  ;; 1. :nessstretch (512..65536) resolves the 113.7 + 131.3 Hz low doublet cleanly (distinct
  ;;    peaks with deep valley at midpoint 122.5 Hz) AND keeps the 4500 Hz click MUCH sharper
  ;;    in time (smaller temporal spread ms) than :paulstretch (16384)!
  ;; 2. Crossover & band summing check: sweeping an off-bin tone across EVERY octave band
  ;;    (80, 300, 1000, 4500, 14000 Hz) preserves energy in all bands (kills zero-one-band mutant!).
  (let* ((sr 48000)
         (n sr)
         (arr (make-array n :element-type 'double-float :initial-element 0.0d0))
         (click-pos 24000)
         (click-len 240)) ; 5 ms
    (dotimes (i n)
      (setf (aref arr i)
            (+ (* 0.25d0 (sin (/ (* 2.0d0 pi 113.7d0 i) sr)))
               (* 0.25d0 (sin (/ (* 2.0d0 pi 131.3d0 i) sr))))))
    (dotimes (k click-len)
      (let ((w (* 0.5d0 (- 1.0d0 (cos (/ (* 2.0d0 pi k) (float (1- click-len) 1.0d0)))))))
        (incf (aref arr (+ click-pos k))
              (* 0.45d0 w (sin (/ (* 2.0d0 pi 4500.0d0 k) sr))))))
    (let* ((s (make-sound-from-arrays arr :sample-rate sr :format :f64))
           (vp (aref (sound-samples (time-stretch s 4.0d0 :method :paulstretch :fft-size 16384 :seed 55)) 0))
           (vn (aref (sound-samples (time-stretch s 4.0d0 :method :nessstretch
                                                  :min-fft-size 512 :max-fft-size 65536 :seed 55)) 0))
           ;; Measure low-doublet resolution in middle 2 s [48000..144000)
           (ns-m1 (%goertzel-complex vn sr 113.7d0 :start 48000 :end 144000))
           (ns-m2 (%goertzel-complex vn sr 131.3d0 :start 48000 :end 144000))
           (ns-mid (%goertzel-complex vn sr 122.5d0 :start 48000 :end 144000))
           ;; Measure 4500 Hz click temporal spread (ms) around expected t = 2.0 s (sample 96000)
           (env-p (%bandpass-rms-envelope (subseq vp 48000 144000) sr 4500.0d0 :win-samples 256 :step 64))
           (env-n (%bandpass-rms-envelope (subseq vn 48000 144000) sr 4500.0d0 :win-samples 256 :step 64))
           (spread-p (%envelope-spread-ms env-p sr 64))
           (spread-n (%envelope-spread-ms env-n sr 64)))
      (format t "~&; Task 4 multi-res (4x doublet+click): ness doublet=(~,4F, ~,4F) valley=~,4F | 4.5kHz spread: paul=~,1F ms ness=~,1F ms~%"
              ns-m1 ns-m2 ns-mid spread-p spread-n)
      ;; Approved Task 4 limits: doublet peak/valley >= 20x, click spread <= 0.35 * paul
      (true (>= (min ns-m1 ns-m2) (* 20.0d0 (max ns-mid 1.0d-9)))
            "NessStretch doublet peak/valley ~,1Fx < 20"
            (/ (min ns-m1 ns-m2) (max ns-mid 1.0d-9)))
      (true (<= spread-n (* 0.35d0 spread-p))
            "Expected NessStretch 4.5kHz click spread (~,1F ms) <= 0.35 * Paulstretch (~,1F ms)"
            spread-n spread-p))

    ;; Multi-band completeness across 5 octave bands (80, 300, 1000, 4500, 14000 Hz):
    ;; kills "zero one octave band" and "break band summing" mutants!
    (let* ((freqs '(80.3d0 311.7d0 1031.3d0 4517.9d0 14113.7d0))
           (multi (make-array n :element-type 'double-float :initial-element 0.0d0)))
      (dolist (f freqs)
        (dotimes (i n)
          (incf (aref multi i) (* 0.16d0 (sin (/ (* 2.0d0 pi f i) sr))))))
      (let* ((sm (make-sound-from-arrays multi :sample-rate sr :format :f64))
             (vm (aref (sound-samples (time-stretch sm 2.0d0 :method :nessstretch
                                                    :min-fft-size 512 :max-fft-size 32768 :seed 77)) 0))
             (a 24000) (b 72000)
             (mags (mapcar (lambda (f) (%incoherent-tone-rms vm sr f :start a :end b)) freqs))
             (bg   (%incoherent-tone-rms vm sr 2200.0d0 :start a :end b)))
        (format t "~&; Task 4 multi-band check (80..14kHz, short-time RMS): mags=~{~,4F ~} bg=~,2E~%" mags bg)
        (dolist (m mags)
          (true (>= m (* 1000.0d0 (max bg 1.0d-9)))
                "Band partial too weak: mag=~,4F vs bg=~,2E (< 1000x)" m bg))))))

(define-test paulstretch-and-nessstretch-scaling-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (dolist (spec (list (cons :paulstretch
                            (lambda (s) (time-stretch s 2.0d0 :method :paulstretch :fft-size 8192 :seed 5)))
                      (cons :nessstretch
                            (lambda (s) (time-stretch s 2.0d0 :method :nessstretch
                                                      :min-fft-size 512 :max-fft-size 16384 :seed 5)))))
    (destructuring-bind (name . fn) spec
      (let* ((s1 (%make-offbin-f32-sound 48000 48000))
             (s4 (%make-offbin-f32-sound 192000 48000))
             (t1 (loop repeat 3
                       minimize (let ((t0 (get-internal-real-time)))
                                  (sound-samples (funcall fn s1))
                                  (* 1000.0d0 (/ (- (get-internal-real-time) t0)
                                                 (float internal-time-units-per-second 1.0d0))))))
             (t4 (loop repeat 3
                       minimize (let ((t0 (get-internal-real-time)))
                                  (sound-samples (funcall fn s4))
                                  (* 1000.0d0 (/ (- (get-internal-real-time) t0)
                                                 (float internal-time-units-per-second 1.0d0))))))
             (ratio (/ t4 (max 1.0d-6 t1))))
        (clear-cache)
        (let ((m1-s (bt2:join-thread (bt2:make-thread (lambda () (%make-offbin-f32-sound 48000 48000)))))
              (m4-s (bt2:join-thread (bt2:make-thread (lambda () (%make-offbin-f32-sound 192000 48000))))))
          (funcall fn m1-s)
          (multiple-value-bind (after1 mid1) (%measure-op-memory-on-sound m1-s fn)
            (multiple-value-bind (after4 mid4) (%measure-op-memory-on-sound m4-s fn)
              (let ((mid-growth (- mid4 mid1)))
                (format t "~&; Task 4 scaling (~A 2x stereo): 1s=~,1Fms 4s=~,1Fms ratio=~,2Fx | 1s after=~D mid=~D | 4s after=~D mid=~D | mid-growth=~D B~%"
                        name t1 t4 ratio after1 mid1 after4 mid4 mid-growth)
                (true (<= ratio 8.0d0) "~A time scaling ratio ~,2Fx > 8.0" name ratio)
                (true (<= after4 (* 256 1024)) "~A after-run overhead ~D > 256 KB" name after4)
                (true (<= mid-growth (* 1024 1024)) "~A mid-run growth ~D > 1 MB" name mid-growth)))))))))
