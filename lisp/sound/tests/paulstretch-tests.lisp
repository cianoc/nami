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

;;; ============================================================================
;;; Section 3a-3d: Piece-by-piece streaming, extreme ratios (20x/50x/200x),
;;; octave & crossover level flatness (+-0.5 dB), and 200x evenness checks.
;;; ============================================================================

(defun %ps-make-white (n seed)
  (let ((a (make-array n :element-type 'double-float))
        (st (logand seed #xFFFFFFFFFFFFFFFF)))
    (dotimes (i n a)
      (setf st (nami-sound::%splitmix64 (logand (+ st 1) #xFFFFFFFFFFFFFFFF)))
      (setf (aref a i) (* 0.3d0 (- (* 2.0d0 (nami-sound::%u64->unit-double st)) 1.0d0))))))

(defun %ps-make-pink (n seed)
  "Paul Kellet 7-pole pinking filter on white noise, normalized to 0.15 RMS."
  (let ((w (%ps-make-white n seed))
        (a (make-array n :element-type 'double-float))
        (b0 0.0d0) (b1 0.0d0) (b2 0.0d0) (b3 0.0d0) (b4 0.0d0) (b5 0.0d0) (b6 0.0d0))
    (dotimes (i n)
      (let ((x (aref w i)))
        (setf b0 (+ (* 0.99886d0 b0) (* x 0.0555179d0))
              b1 (+ (* 0.99332d0 b1) (* x 0.0750759d0))
              b2 (+ (* 0.96900d0 b2) (* x 0.1538520d0))
              b3 (+ (* 0.86650d0 b3) (* x 0.3104856d0))
              b4 (+ (* 0.55000d0 b4) (* x 0.5329522d0))
              b5 (+ (* -0.7616d0 b5) (* x -0.0168980d0)))
        (setf (aref a i) (+ b0 b1 b2 b3 b4 b5 b6 (* x 0.5362d0))
              b6 (* x 0.115926d0))))
    (let* ((r (%rms-slice a 0 n))
           (sc (/ 0.15d0 (max r 1.0d-12))))
      (dotimes (i n a) (setf (aref a i) (* (aref a i) sc))))))

(defun %ps-welch-band-db (vecs sr bands &key (nfft 8192) (step 4096))
  "Averaged Welch PSD power in dB across a list of signal slices VECS for each
(LO-HZ . HI-HZ) pair in BANDS."
  (let* ((nbins (1+ (floor nfft 2)))
         (win (measure:window :hann nfft))
         (w2 (loop for k below nfft sum (* (aref win k) (aref win k))))
         (buf (make-array nfft :element-type 'double-float))
         (re (make-array nbins :element-type 'double-float))
         (im (make-array nbins :element-type 'double-float))
         (psd (make-array nbins :element-type 'double-float :initial-element 0.0d0))
         (nfr 0))
    (dolist (vec vecs)
      (let ((n (length vec)))
        (loop for pos from 0 to (- n nfft) by step
              do (dotimes (k nfft) (setf (aref buf k) (* (aref vec (+ pos k)) (aref win k))))
                 (measure:fft-real buf re im)
                 (dotimes (k nbins)
                   (let ((r (aref re k)) (ii (aref im k))
                         (wt (if (or (= k 0) (= k (1- nbins))) 1.0d0 2.0d0)))
                     (incf (aref psd k) (* wt (+ (* r r) (* ii ii))))))
                 (incf nfr))))
    (let ((df (/ (float sr 1.0d0) nfft))
          (scale (/ 1.0d0 (* (max 1 nfr) nfft w2))))
      (mapcar (lambda (b)
                (let* ((klo (max 1 (ceiling (/ (car b) df))))
                       (khi (min (1- nbins) (floor (/ (cdr b) df))))
                       (p 0.0d0))
                  (loop for k from klo to khi do (incf p (* (aref psd k) scale)))
                  (* 10.0d0 (log (max p 1.0d-30) 10.0d0))))
              bands))))

(defun %assert-slices-match-whole (make-sound-fn ranges &key (whole-chunk 65536) (piece-chunk 5000))
  "Pulls whole output from one instance of MAKE-SOUND-FN using WHOLE-CHUNK-sized
chunks, then pulls each (START . END) in RANGES from a fresh uncached instance
using PIECE-CHUNK-sized chunks (different chunk boundaries!) and asserts
bit-for-bit equality so piece-edge faults cannot cancel across matching chunks."
  (clear-cache)
  (let* ((whole-snd (funcall make-sound-fn))
         (whole (let ((nami-sound::*chunk-frames* whole-chunk))
                  (nami-sound::pull-frames whole-snd 0 (sound-frames whole-snd))))
         (nch (sound-channels whole-snd)))
    (clear-cache)
    (let ((fresh (funcall make-sound-fn)))
      (dolist (rng ranges)
        (destructuring-bind (a . b) rng
          (let ((piece (let ((nami-sound::*chunk-frames* piece-chunk))
                         (nami-sound::pull-frames fresh a b))))
            (dotimes (c nch)
              (is equalp (subseq (aref whole c) a b) (aref piece c)))))))))

(define-test piecewise-streaming-edge-cases-and-concurrency-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let* ((sr 48000)
         (n (* 1 sr))
         (a-l (let ((a (make-array n :element-type 'double-float)))
                (dotimes (i n a)
                  (setf (aref a i) (+ (* 0.35d0 (sin (/ (* 2.0d0 pi 223.7d0 i) sr)))
                                      (* 0.25d0 (sin (/ (* 2.0d0 pi 1817.3d0 i) sr))))))))
         (a-r (let ((a (make-array n :element-type 'double-float)))
                (dotimes (i n a)
                  (setf (aref a i) (+ (* 0.30d0 (sin (/ (* 2.0d0 pi 331.3d0 i) sr)))
                                      (* 0.20d0 (sin (/ (* 2.0d0 pi 2911.7d0 i) sr))))))))
         (s (make-sound-from-arrays (list a-l a-r) :sample-rate sr :format :f64))
         (short (%make-tone-sound 437.3d0 (/ 128.0d0 sr) sr))
         (reg (list (engine:samples 12000) (engine:samples 24000))))

    ;; 1. Whole == piece bit-for-bit on first chunk, chunk-straddling interior, last chunk,
    ;;    output shorter than one frame, :region (with crossfade), and reverse-sound on top,
    ;;    for :paulstretch, :nessstretch, and freeze-spectrum.
    (dolist (spec (list (cons :paulstretch
                              (lambda (src &key region)
                                (time-stretch src 2.0d0 :method :paulstretch
                                              :fft-size 4096 :seed 42 :region region)))
                        (cons :nessstretch
                              (lambda (src &key region)
                                (time-stretch src 2.0d0 :method :nessstretch
                                              :min-fft-size 512 :max-fft-size 8192 :seed 42 :region region)))
                        (cons :freeze
                              (lambda (src &key region)
                                (freeze-spectrum src :at 0.1d0 :duration 1.2d0
                                                 :fft-size 2048 :hop 512 :seed 42 :region region)))))
      (destructuring-bind (tag . maker) spec
        (declare (ignore tag))
        ;; Full sound: first chunk, straddling boundary [12000..22000), last chunk
        (let* ((probe (funcall maker s))
               (len (sound-frames probe)))
          (is eq :local (nami-sound::sound-op-kind probe))
          (%assert-slices-match-whole
           (lambda () (funcall maker s))
           (list (cons 0 5000)
                 (cons 0 16384)
                 (cons 12000 22000)
                 (cons (- len 5000) len))))
        ;; Output shorter than one FFT frame / one chunk
        (let* ((short-fn (lambda ()
                           (if (eq (car spec) :freeze)
                               (freeze-spectrum short :at 0 :duration (engine:samples 256)
                                                :fft-size 2048 :hop 512 :seed 42)
                               (funcall maker short))))
               (len (sound-frames (funcall short-fn))))
          (true (< len 2048))
          (%assert-slices-match-whole
           short-fn
           (list (cons 0 64) (cons 50 180) (cons (- len 64) len))))
        ;; :region (with default crossfade)
        (let* ((reg-fn (lambda () (funcall maker s :region reg)))
               (len (sound-frames (funcall reg-fn))))
          (%assert-slices-match-whole
           reg-fn
           (list (cons 0 5000)
                 (cons 10000 26000)
                 (cons (- len 6000) len))))
        ;; Operation on top: reverse-sound of stretched/frozen sound
        (let* ((rev-fn (lambda () (reverse-sound (funcall maker s))))
               (len (sound-frames (funcall rev-fn))))
          (%assert-slices-match-whole
           rev-fn
           (list (cons 0 5000)
                 (cons 14000 22000)
                 (cons (- len 5000) len))))))

    ;; 1b. Large 65536-sample frame (NessStretch default & Paulstretch 65536) across
    ;;     mismatched chunk sizes (65536 vs 16384 and 5000) catches any frame dropped
    ;;     at the start of a piece when FFT-SIZE > *CHUNK-FRAMES*.
    (dolist (maker (list (lambda () (time-stretch s 2.0d0 :method :paulstretch :fft-size 65536 :seed 42))
                         (lambda () (time-stretch s 2.0d0 :method :nessstretch
                                                  :min-fft-size 512 :max-fft-size 65536 :seed 42))))
      (let ((len (sound-frames (funcall maker))))
        (%assert-slices-match-whole
         maker
         (list (cons 0 8000)
               (cons 16384 32768)
               (cons 32768 49152)
               (cons (- len 8000) len))
         :whole-chunk 65536 :piece-chunk 16384)))

    ;; 2. Expensive upstream input (counted :whole-buffer sound, plus real blur-spectrum)
    ;;    is computed ONCE even when multiple chunks of paulstretch/nessstretch/freeze are pulled.
    (dolist (kind '(:paulstretch :nessstretch :freeze))
      (clear-cache)
      (let* ((eval-count 0)
             (lock (bt2:make-lock :name "counted-upstream"))
             (base (make-sound-from-arrays a-l :sample-rate sr :format :f64))
             (expensive
               (nami-sound::make-whole-buffer-sound
                base
                '(:counted-test-upstream)
                (nami-sound::identity-map base)
                (lambda (parent cancel-check)
                  (declare (ignore cancel-check))
                  (bt2:with-lock-held (lock) (incf eval-count))
                  (nami-sound::pull-frames parent 0 (sound-frames parent)))
                :frames (sound-frames base)
                :rate sr :channels 1 :format :f64))
             (op (case kind
                   (:paulstretch (time-stretch expensive 4.0d0 :method :paulstretch :fft-size 4096 :seed 7))
                   (:nessstretch (time-stretch expensive 4.0d0 :method :nessstretch
                                               :min-fft-size 512 :max-fft-size 8192 :seed 7))
                   (:freeze      (freeze-spectrum expensive :at 0.25d0 :duration 3.0d0 :fft-size 2048 :hop 512 :seed 7)))))
        ;; Pull 5 disjoint chunks across the output
        (dolist (pos '(0 20000 50000 85000 120000))
          (nami-sound::pull-frames op pos (+ pos 4000)))
        (is = 1 eval-count)))
    ;; Real blur-spectrum upstream -> piece == whole and computes once
    (let* ((blurred (blur-spectrum (make-sound-from-arrays a-l :sample-rate sr :format :f64)
                                   0.05d0 :fft-size 1024 :hop 256))
           (ps-b (time-stretch blurred 2.0d0 :method :paulstretch :fft-size 4096 :seed 9)))
      (false (nami-sound::sound-whole-computed-p blurred))
      (let ((p1 (nami-sound::pull-frames ps-b 0 8000)))
        (true (nami-sound::sound-whole-computed-p blurred))
        (let ((p2 (nami-sound::pull-frames ps-b 40000 48000)))
          (is = 8000 (length (aref p1 0)))
          (is = 8000 (length (aref p2 0))))))

    ;; 3. Two concurrent eval-async futures pulling different ranges of the SAME sound
    ;;    simultaneously return bit-for-bit identical results to sequential pulls.
    (dolist (kind '(:paulstretch :nessstretch :freeze))
      (clear-cache)
      (let* ((snd (case kind
                    (:paulstretch (time-stretch s 2.0d0 :method :paulstretch :fft-size 4096 :seed 33))
                    (:nessstretch (time-stretch s 2.0d0 :method :nessstretch
                                                :min-fft-size 512 :max-fft-size 8192 :seed 33))
                    (:freeze      (freeze-spectrum s :at 0.2d0 :duration 2.0d0 :fft-size 2048 :hop 512 :seed 33))))
             (ref-a (nami-sound::pull-frames snd 0 20000))
             (ref-b (nami-sound::pull-frames snd 40000 60000)))
        (clear-cache)
        (let* ((snd2 (case kind
                       (:paulstretch (time-stretch s 2.0d0 :method :paulstretch :fft-size 4096 :seed 33))
                       (:nessstretch (time-stretch s 2.0d0 :method :nessstretch
                                                   :min-fft-size 512 :max-fft-size 8192 :seed 33))
                       (:freeze      (freeze-spectrum s :at 0.2d0 :duration 2.0d0 :fft-size 2048 :hop 512 :seed 33))))
               (fa (eval-async snd2 :start (engine:samples 0) :end (engine:samples 20000)))
               (fb (eval-async snd2 :start (engine:samples 40000) :end (engine:samples 60000)))
               (ra (await-sound fa))
               (rb (await-sound fb)))
          (dotimes (c 2)
            (is equalp (aref ref-a c) (aref ra c))
            (is equalp (aref ref-b c) (aref rb c))))))))

(define-test extreme-stretch-20x-50x-200x-streaming-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let* ((sr 48000)
         (n-short (floor sr 4)) ;; 0.25 s
         (arr-short (let ((a (make-array n-short :element-type 'double-float)))
                      (dotimes (i n-short a)
                        (setf (aref a i) (+ (* 0.35d0 (sin (/ (* 2.0d0 pi 223.7d0 i) sr)))
                                            (* 0.25d0 (sin (/ (* 2.0d0 pi 3517.3d0 i) sr))))))))
         (s-short (make-sound-from-arrays arr-short :sample-rate sr :format :f64))
         (n-tiny (floor sr 20)) ;; 0.05 s -> 10 s at 200x
         (s-tiny (make-sound-from-arrays (subseq arr-short 0 n-tiny) :sample-rate sr :format :f64)))

    ;; 3b-1: Whole == piece at 20x, 50x (0.25s source) and 200x (0.05s source -> 10s).
    ;; Pull the 10 s whole buffer (3.84 MB) inside a joined worker thread so it cannot stay
    ;; pinned on the main thread's stack across the 3b-2 baseline GC, and return only the
    ;; tiny 8000-frame slice pairs to assert with Parachute on the main thread.
    (let ((slice-pairs
            (bt2:join-thread
             (bt2:make-thread
              (lambda ()
                (let ((acc nil))
                  (dolist (meth '(:paulstretch :nessstretch) (nreverse acc))
                    (dolist (spec (list (list s-short 20.0d0)
                                        (list s-short 50.0d0)
                                        (list s-tiny 200.0d0)))
                      (destructuring-bind (src ratio) spec
                        (let* ((maker (lambda ()
                                        (if (eq meth :paulstretch)
                                            (time-stretch src ratio :method :paulstretch :fft-size 8192 :seed 19)
                                            (time-stretch src ratio :method :nessstretch
                                                          :min-fft-size 512 :max-fft-size 16384 :seed 19))))
                               (len (sound-frames (funcall maker)))
                               (mid (floor len 2))
                               (whole (progn (clear-cache) (sound-samples (funcall maker)))))
                          (dolist (sl (list (cons 0 8000)
                                            (cons mid (+ mid 8000))
                                            (cons (- len 8000) len)))
                            (destructuring-bind (a . b) sl
                              (clear-cache)
                              (let ((piece (nami-sound::pull-frames (funcall maker) a b)))
                                (push (cons (subseq (aref whole 0) a b) (aref piece 0)) acc))))))))))
              :name "section-3b-1-slices"))))
      (dolist (pair slice-pairs)
        (is equalp (car pair) (cdr pair))))

    ;; 3b-2 & 3b-3: 1-second pull time and live memory at 20x vs 200x (ratio invariance).
    ;; Run each pull inside a fresh joined thread so conservative stack scanning on Linux
    ;; does not pin dead arrays from earlier test sections across the before/after GC.
    (dolist (meth '(:paulstretch :nessstretch))
      (labels ((pull-1s-stats (ratio)
                 (clear-cache)
                 (sb-ext:gc :full t)
                 (let* ((before (sb-kernel:dynamic-usage))
                        (c-before (getf (cache-stats) :bytes))
                        (best-ms
                          (bt2:join-thread
                           (bt2:make-thread
                            (lambda ()
                              (let* ((st (time-stretch s-short ratio :method meth :seed 42))
                                     (mid (floor (- (sound-frames st) sr) 2)))
                                (loop repeat 5
                                      minimize (progn
                                                 (clear-cache)
                                                 (let ((t0 (get-internal-real-time)))
                                                   (nami-sound::pull-frames st mid (+ mid sr))
                                                   (* 1000.0d0 (/ (- (get-internal-real-time) t0)
                                                                  (float internal-time-units-per-second 1.0d0))))))))
                            :name "section-3b-heap-measure"))))
                   (sb-ext:gc :full t)
                   (let* ((after (sb-kernel:dynamic-usage))
                          (c-delta (max 0 (- (getf (cache-stats) :bytes) c-before)))
                          (heap-delta (- (- after before) c-delta)))
                     (values best-ms heap-delta)))))
        (multiple-value-bind (t20 m20) (pull-1s-stats 20.0d0)
          (multiple-value-bind (t200 m200) (pull-1s-stats 200.0d0)
            (let ((tratio (/ t200 (max 1.0d-6 t20)))
                  (mdelta (- m200 m20)))
              (format t "~&; Section 3b (~A 1s pull 20x vs 200x, best-of-5): t20=~,1Fms t200=~,1Fms (ratio=~,2Fx) | heap20=~D heap200=~D (delta=~D B)~%"
                      meth t20 t200 tratio m20 m200 mdelta)
              (true (<= tratio 2.0d0) "~A T(200x)/T(20x)=~,2Fx > 2.0" meth tratio)
              (true (<= mdelta (* 1024 1024)) "~A 200x vs 20x heap delta ~D > 1 MB" meth mdelta))))))

    ;; 3a-point-of-it-all: 10s stereo at 200x (96,000,000 frames) — instant create,
    ;; fast first 1s, equally fast middle 1s [1000..1001s], flat memory.
    (let* ((n10 (* 10 sr))
           (l10 (make-array n10 :element-type 'double-float))
           (r10 (make-array n10 :element-type 'double-float)))
      (dotimes (i n10)
        (setf (aref l10 i) (* 0.3d0 (sin (/ (* 2.0d0 pi 223.7d0 i) sr)))
              (aref r10 i) (* 0.3d0 (sin (/ (* 2.0d0 pi 331.3d0 i) sr)))))
      (let ((s10 (make-sound-from-arrays (list l10 r10) :sample-rate sr :format :f64)))
        (dolist (meth '(:paulstretch :nessstretch))
          (clear-cache)
          (sb-ext:gc :full t)
          (let* ((u0 (sb-kernel:dynamic-usage))
                 (c0 (getf (cache-stats) :bytes))
                 (tc0 (get-internal-real-time))
                 (st (time-stretch s10 200.0d0 :method meth :seed 42))
                 (create-ms (* 1000.0d0 (/ (- (get-internal-real-time) tc0)
                                           (float internal-time-units-per-second 1.0d0))))
                 (tf0 (get-internal-real-time))
                 (first-1s (nami-sound::pull-frames st 0 sr))
                 (first-ms (* 1000.0d0 (/ (- (get-internal-real-time) tf0)
                                          (float internal-time-units-per-second 1.0d0)))))
            (is = (* 200 n10) (sound-frames st))
            (is = sr (length (aref first-1s 0)))
            (setf first-1s nil)
            (sb-ext:gc :full t)
            (let* ((u1 (- (- (sb-kernel:dynamic-usage) u0)
                          (max 0 (- (getf (cache-stats) :bytes) c0))))
                   (mid (* 1000 sr))
                   (tm0 (get-internal-real-time))
                   (mid-1s (nami-sound::pull-frames st mid (+ mid sr)))
                   (mid-ms (* 1000.0d0 (/ (- (get-internal-real-time) tm0)
                                          (float internal-time-units-per-second 1.0d0)))))
              (is = sr (length (aref mid-1s 0)))
              (true (> (%rms-slice (aref mid-1s 0) 0 sr) 0.05d0))
              (setf mid-1s nil)
              (sb-ext:gc :full t)
              (let* ((u2 (- (- (sb-kernel:dynamic-usage) u0)
                            (max 0 (- (getf (cache-stats) :bytes) c0))))
                     (mid-first-ratio (/ mid-ms (max 1.0d-6 first-ms)))
                     (heap-growth (- u2 u1)))
                (format t "~&; Section 3a (10s stereo 200x ~A): create=~,3Fms first1s=~,1Fms mid1s=~,1Fms (mid/first=~,2Fx) | non-cache heap: after1st=~,2FMB afterMid=~,2FMB (delta=~,2FMB)~%"
                        meth create-ms first-ms mid-ms mid-first-ratio
                        (/ u1 1048576.0d0) (/ u2 1048576.0d0) (/ heap-growth 1048576.0d0))
                (true (<= create-ms 50.0d0) "~A 200x create ~,3Fms > 50 ms" meth create-ms)
                (true (<= mid-first-ratio 3.0d0) "~A mid1s/first1s ~,2Fx > 3.0" meth mid-first-ratio)
                (true (<= heap-growth (* 1024 1024)) "~A non-cache heap growth ~D > 1 MB" meth heap-growth)))))))))

(define-test paulstretch-nessstretch-octave-level-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; Section 3c: White and pink noise through :paulstretch and :nessstretch at 2x, 50x, 200x.
  ;; Every octave (46.875 Hz .. 22 kHz) must stay within +-0.5 dB, and every narrow
  ;; crossover-centered band (+-4% around 375 .. 12000 Hz) must stay within +-0.4 dB at 2x
  ;; and +-0.7 dB at 50x and 200x (tight enough to catch non-power-complementary crossovers).
  (let* ((sr 48000)
         (n (* 6 sr))
         (octaves '((46.875d0 . 93.75d0) (93.75d0 . 187.5d0) (187.5d0 . 375.0d0)
                    (375.0d0 . 750.0d0) (750.0d0 . 1500.0d0) (1500.0d0 . 3000.0d0)
                    (3000.0d0 . 6000.0d0) (6000.0d0 . 12000.0d0) (12000.0d0 . 22000.0d0)))
         (xovers (mapcar (lambda (fc) (cons (* fc 0.96d0) (* fc 1.04d0)))
                         '(375.0d0 750.0d0 1500.0d0 3000.0d0 6000.0d0 12000.0d0)))
         (w (%ps-make-white n 12345))
         (p (%ps-make-pink n 67890)))
    (dolist (sig (list (cons :white w) (cons :pink p)))
      (let* ((snd (make-sound-from-arrays (cdr sig) :sample-rate sr :format :f64))
             (in-int (subseq (cdr sig) (floor (* 12 n) 100) (floor (* 88 n) 100)))
             (in-oct (%ps-welch-band-db (list in-int) sr octaves))
             (in-xo  (%ps-welch-band-db (list in-int) sr xovers :nfft 16384 :step 8192)))
        (dolist (meth '(:paulstretch :nessstretch))
          (dolist (ratio '(2.0d0 50.0d0 200.0d0))
            (let* ((st (time-stretch snd ratio :method meth :seed 42))
                   (tot (sound-frames st))
                   (slice-len 16384)
                   (lo (floor (* 12 tot) 100))
                   (hi (- (floor (* 88 tot) 100) slice-len))
                   (k-slices 32)
                   (slices (loop for i below k-slices
                                 for pos = (+ lo (floor (* i (- hi lo)) (1- k-slices)))
                                 collect (aref (nami-sound::pull-frames st pos (+ pos slice-len)) 0)))
                   (out-oct (%ps-welch-band-db slices sr octaves))
                   (out-xo  (%ps-welch-band-db slices sr xovers :nfft 16384 :step 8192))
                   (oct-diffs (mapcar #'- out-oct in-oct))
                   (xo-diffs  (mapcar #'- out-xo in-xo))
                   (max-oct (reduce #'max oct-diffs :key #'abs))
                   (max-xo  (reduce #'max xo-diffs :key #'abs))
                   (xo-lim  (if (= ratio 2.0d0) 0.4d0 0.7d0)))
              (format t "~&; Section 3c (~5A ~11A ~5,1Fx): max-oct=~,3F dB max-xover=~,3F dB~%"
                      (car sig) meth ratio max-oct max-xo)
              (true (<= max-oct 0.5d0)
                    "~A ~A ~,1Fx octave exceeded +-0.5 dB: worst=~,3F dB (diffs=~{~,2F~^ ~})"
                    (car sig) meth ratio max-oct oct-diffs)
              (when (eq meth :nessstretch)
                (true (<= max-xo xo-lim)
                      "~A ~A ~,1Fx narrow crossover exceeded +-~,1F dB: worst=~,3F dB (diffs=~{~,2F~^ ~})"
                      (car sig) meth ratio xo-lim max-xo xo-diffs)))))))))

(define-test paulstretch-nessstretch-200x-evenness-and-signal-coverage-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  ;; Section 3d: Evenness at 200x (hop-rate pulsing + 1-sample in-center step check)
  ;; plus standing-rule coverage of hit, noise, and gliding harmonic sound.
  (let* ((sr 48000)
         (n (* 1 sr))
         (wn (%ps-make-white n 999))
         (s-wn (make-sound-from-arrays wn :sample-rate sr :format :f64))
         ;; Gliding harmonic sound (220 -> 440 Hz, 4 harmonics)
         (glide (let ((a (make-array n :element-type 'double-float))
                      (ph 0.0d0))
                  (dotimes (i n a)
                    (let ((f (+ 220.0d0 (* 220.0d0 (/ (float i 1.0d0) n)))))
                      (incf ph (/ (* 2.0d0 pi f) sr))
                      (setf (aref a i)
                            (+ (* 0.25d0 (sin ph))
                               (* 0.15d0 (sin (* 2.0d0 ph)))
                               (* 0.10d0 (sin (* 3.0d0 ph)))
                               (* 0.07d0 (sin (* 4.0d0 ph)))))))))
         (s-glide (make-sound-from-arrays glide :sample-rate sr :format :f64))
         ;; Sharp broadband drum-like hit at 0.5 s
         (hit (let ((a (make-array n :element-type 'double-float :initial-element 0.0d0))
                    (rng (%ps-make-white 4800 555)))
                (dotimes (k 4800 a)
                  (let ((env (exp (/ (float (- k) 1.0d0) 960.0d0))))
                    (setf (aref a (+ 24000 k)) (* 2.5d0 env (aref rng k)))))))
         (s-hit (make-sound-from-arrays hit :sample-rate sr :format :f64)))

    ;; 1. Hop-rate pulsing check on 200x white noise across all candidate band hops (256..8192)
    (dolist (meth '(:paulstretch :nessstretch))
      (let* ((st (time-stretch s-wn 200.0d0 :method meth :seed 42))
             (pull-len (* 8 sr))
             (mid (floor (- (sound-frames st) pull-len) 2))
             (out (aref (nami-sound::pull-frames st mid (+ mid pull-len)) 0))
             (worst-spread-db 0.0d0))
        (dolist (h '(256 512 1024 2048 4096 8192))
          (let ((sums (make-array 4 :element-type 'double-float :initial-element 0.0d0))
                (cnts (make-array 4 :element-type 'fixnum :initial-element 0)))
            (dotimes (i pull-len)
              (let* ((ph (floor (* 4 (mod (+ mid i) h)) h))
                     (x (aref out i)))
                (incf (aref sums ph) (* x x))
                (incf (aref cnts ph))))
            (let* ((rms (loop for p below 4 collect (sqrt (/ (aref sums p) (max 1 (aref cnts p))))))
                   (sp (* 20.0d0 (log (/ (reduce #'max rms) (max 1.0d-12 (reduce #'min rms))) 10.0d0))))
              (when (> sp worst-spread-db) (setf worst-spread-db sp)))))
        (format t "~&; Section 3d (~A 200x white): worst 4-phase hop-rate RMS spread=~,3F dB~%"
                meth worst-spread-db)
        (false (some (lambda (x) (or (sb-ext:float-nan-p x) (sb-ext:float-infinity-p x))) out))
        (true (<= worst-spread-db 0.25d0)
              "~A 200x white hop-rate RMS spread ~,3F dB > 0.25 dB" meth worst-spread-db)))

    ;; 2. 1-sample in-center stepping check at 200x (N=256, H=128 -> alternates 0 and +1 sample steps)
    (let* ((tone (let ((a (make-array n :element-type 'double-float)))
                   (dotimes (i n a) (setf (aref a i) (* 0.5d0 (sin (/ (* 2.0d0 pi 443.1d0 i) sr)))))))
           (tsnd (make-sound-from-arrays tone :sample-rate sr :format :f64))
           (st (time-stretch tsnd 200.0d0 :method :paulstretch :fft-size 256 :seed 42))
           (out (aref (nami-sound::pull-frames st 4800000 (+ 4800000 sr)) 0))
           (same-diffs '()) (step-diffs '())
           (prev-r nil) (prev-in nil))
      (loop for m from 0 below 370
            for pos = (* m 128)
            for in-c = (round (/ (float (+ 4800000 pos 128) 1.0d0) 200.0d0))
            for r = (%rms-slice out pos (+ pos 128))
            do (when prev-r
                 (let ((dj (abs (* 20.0d0 (log (/ (max r 1.0d-9) (max prev-r 1.0d-9)) 10.0d0)))))
                   (if (= in-c prev-in) (push dj same-diffs) (push dj step-diffs))))
               (setf prev-r r prev-in in-c))
      (let* ((m-same (/ (reduce #'+ same-diffs) (max 1 (length same-diffs))))
             (m-step (/ (reduce #'+ step-diffs) (max 1 (length step-diffs))))
             (excess (abs (- m-step m-same))))
        (format t "~&; Section 3d (200x 1-sample step check): same=~,3F dB step+1=~,3F dB excess=~,3F dB~%"
                m-same m-step excess)
        (true (plusp (length same-diffs)))
        (true (plusp (length step-diffs)))
        (true (<= excess 0.25d0) "200x 1-sample step excess ~,3F dB > 0.25 dB" excess)))

    ;; 3. Standing-rule signal coverage: hit & gliding harmonic sound at 200x
    (dolist (meth '(:paulstretch :nessstretch))
      ;; Glide at 200x: finite, energy preserved near expected glide frequency at mid-point (~330 Hz)
      (let* ((st-g (time-stretch s-glide 200.0d0 :method meth :seed 42))
             (mid (floor (sound-frames st-g) 2))
             (vg (aref (nami-sound::pull-frames st-g (- mid sr) (+ mid sr)) 0))
             (rms-g (%rms-slice vg 0 (length vg)))
             (rms-in (%rms-slice glide 16000 32000))
             (lvl-db (* 20.0d0 (log (/ (max rms-g 1.0d-12) rms-in) 10.0d0))))
        (format t "~&; Section 3d (~A 200x glide): rms=~,4F (lvl=~,2F dB vs mid input)~%"
                meth rms-g lvl-db)
        (false (some (lambda (x) (or (sb-ext:float-nan-p x) (sb-ext:float-infinity-p x))) vg))
        (true (<= (abs lvl-db) 1.0d0) "~A 200x glide level ~,2F dB exceeded +-1.0 dB" meth lvl-db))
      ;; Hit at 200x: finite, smeared smoothly around t=100s with energy peaking in center vs quiet wings
      (let* ((st-h (time-stretch s-hit 200.0d0 :method meth :seed 42))
             (mid (floor (sound-frames st-h) 2))
             (vh-mid (aref (nami-sound::pull-frames st-h mid (+ mid sr)) 0))
             (vh-early (aref (nami-sound::pull-frames st-h (* 10 sr) (* 11 sr)) 0))
             (rms-mid (%rms-slice vh-mid 0 sr))
             (rms-early (%rms-slice vh-early 0 sr)))
        (format t "~&; Section 3d (~A 200x hit): mid-rms=~,4F early-silence-rms=~,2E~%"
                meth rms-mid rms-early)
        (false (some (lambda (x) (or (sb-ext:float-nan-p x) (sb-ext:float-infinity-p x))) vh-mid))
        (true (> rms-mid (* 100.0d0 (max rms-early 1.0d-9))))))))
