(in-package #:nami-sound/tests)

;;;; S2a lazy option validation & random-chain reference-model property tests.
;;;; Uses ref-* from unmodified reference-model-tests.lisp.

(define-test time-stretch-option-applicability-tests
  :parent nami-sound/tests
  (let ((s (make-silence 0.05d0 :sample-rate 48000 :format :f64)))
    ;; :rubberband rejects all method-specific options
    (fail (time-stretch s 1.5d0 :method :rubberband :grain-size 0.04d0) sound-error)
    (fail (time-stretch s 1.5d0 :method :rubberband :jitter 0.01d0) sound-error)
    (fail (time-stretch s 1.5d0 :method :rubberband :block-size 0.02d0) sound-error)
    (fail (time-stretch s 1.5d0 :method :rubberband :seed 42) sound-error)
    (fail (time-stretch s 1.5d0 :method :rubberband :fft-size 1024) sound-error)
    (fail (time-stretch s 1.5d0 :method :rubberband :hop 256) sound-error)
    (fail (time-stretch s 1.5d0 :method :rubberband :window :hann) sound-error)
    (fail (time-stretch s 1.5d0 :method :rubberband :phase-locking :none) sound-error)
    (fail (time-stretch s 1.5d0 :method :rubberband :transient-reset nil) sound-error)
    (fail (time-stretch s 1.5d0 :method :rubberband :channel-link nil) sound-error)
    ;; :ola rejects :jitter, :seed, :block-size, PV options
    (fail (time-stretch s 1.5d0 :method :ola :jitter 0.01d0) sound-error)
    (fail (time-stretch s 1.5d0 :method :ola :seed 42) sound-error)
    (fail (time-stretch s 1.5d0 :method :ola :fft-size 1024) sound-error)
    ;; :granular rejects :block-size, PV options
    (fail (time-stretch s 1.5d0 :method :granular :block-size 0.02d0) sound-error)
    (fail (time-stretch s 1.5d0 :method :granular :phase-locking :identity) sound-error)
    ;; :drop-repeat rejects :grain-size, :seed, PV options
    (fail (time-stretch s 1.5d0 :method :drop-repeat :grain-size 0.04d0) sound-error)
    (fail (time-stretch s 1.5d0 :method :drop-repeat :fft-size 1024) sound-error)
    ;; :zero-order rejects all method-specific options
    (fail (time-stretch s 1.5d0 :method :zero-order :block-size 0.02d0) sound-error)
    (fail (time-stretch s 1.5d0 :method :zero-order :fft-size 1024) sound-error)
    ;; :phase-vocoder rejects S1b characterful options and invalid PV params
    (fail (time-stretch s 1.5d0 :method :phase-vocoder :grain-size 0.04d0) sound-error)
    (fail (time-stretch s 1.5d0 :method :phase-vocoder :jitter 0.01d0) sound-error)
    (fail (time-stretch s 1.5d0 :method :phase-vocoder :block-size 0.02d0) sound-error)
    (fail (time-stretch s 1.5d0 :method :phase-vocoder :seed 42) sound-error)
    (fail (time-stretch s 1.5d0 :method :phase-vocoder :phase-locking :bogus) sound-error)
    (fail (time-stretch s 1.5d0 :method :phase-vocoder :fft-size 1000) sound-error)
    ;; :phase-vocoder hop/window limits:
    ;; - :phase-locking :none refuses hop > N/4
    ;; - :phase-locking :identity allows hop <= N/2 and refuses hop > N/2
    ;; - :rect at hop = N refused for :phase-vocoder only (analyse still allows it)
    (fail (time-stretch s 1.5d0 :method :phase-vocoder :fft-size 1024 :hop 512 :phase-locking :none) sound-error)
    (fail (time-stretch s 1.5d0 :method :phase-vocoder :fft-size 1024 :hop 257 :phase-locking :none) sound-error)
    (fail (time-stretch s 1.5d0 :method :phase-vocoder :fft-size 1024 :hop 513 :phase-locking :identity) sound-error)
    (fail (time-stretch s 1.5d0 :method :phase-vocoder :fft-size 1024 :hop 1024 :window :rect :phase-locking :identity) sound-error)
    (true (soundp (time-stretch s 1.5d0 :method :phase-vocoder :fft-size 1024 :hop 512 :phase-locking :identity)))
    (true (spectralp (analyse s :size 1024 :hop 1024 :window :rect)))
    ;; Valid :phase-vocoder construction is lazy and preserves default :rubberband
    (let ((pv (time-stretch s 1.5d0 :method :phase-vocoder :fft-size 1024 :hop 256
                                    :window :hann :phase-locking :identity
                                    :transient-reset '(0 0.01d0) :channel-link t))
          (pv-def (time-stretch s 1.5d0 :method :phase-vocoder))
          (def (time-stretch s 1.5d0)))
      (is = 3600 (sound-frames pv))
      (false (nami-sound::sound-whole-computed-p pv))
      (is eq :list (getf (sound-metadata pv) :transient-reset))
      (is eq nil (getf (sound-metadata pv-def) :transient-reset))
      (is eq :phase-vocoder (getf (cddr (sound-operation pv)) :method))
      (is eq :rubberband (getf (cddr (sound-operation def)) :method)))))

(defun %random-real-s2a-step (s m rng)
  "Applies one random S2a (or S1a) operation to SOUND S and reference model M,
returning (VALUES NEW-S NEW-M LOST WARNINGS NAME DROPS-EXACTNESS-P)."
  (let* ((n (sound-frames s))
         (small (< n 240))
         (a (random (max 1 (floor n 2)) rng))
         (b (+ a 3 (random (max 1 (- n a 3)) rng))))
    (macrolet ((edit (name sources sound-form model-form &key by-name (drops-exact t))
                 `(multiple-value-bind (new-s warnings) (collecting-warnings ,sound-form)
                    (multiple-value-bind (new-m lost)
                        (ref-edit (list ,@sources) (lambda ,sources ,model-form) :by-name ,by-name)
                      (return-from %random-real-s2a-step
                        (values new-s new-m lost warnings ,name ,drops-exact))))))
      (case (random 11 rng)
        (0 ;; resynthesise(analyse(s)) — in-place identity-map
         (edit :resynthesise (m)
               (resynthesise (analyse s :size 64 :hop 16 :window :hann))
               m))
        (1 ;; time-stretch :method :phase-vocoder whole-sound
         (let* ((ratios '(1/2 2/3 3/4 5/4 3/2 2))
                (r (nth (random (length ratios) rng) ratios))
                (out-n (max 1 (round (* n r)))))
           (when (or small (<= out-n n))
             (edit :pv-stretch (m)
                   (time-stretch s r :method :phase-vocoder :fft-size 64 :hop 16)
                   (ref-scale m out-n)))))
        (2 ;; time-stretch :method :phase-vocoder :region
         (when (> n 4)
           (let* ((sub-n (- b a))
                  (ratios '(1/2 2/3 3/2 2))
                  (r (nth (random (length ratios) rng) ratios))
                  (out-sub (max 1 (round (* sub-n r)))))
             (when (or small (<= out-sub sub-n))
               (edit :pv-stretch-region (m)
                     (time-stretch s r :method :phase-vocoder :fft-size 64 :hop 16
                                       :region (span a b) :crossfade 0)
                     (ref-replace m a b (ref-scale (ref-slice m a b) out-sub))
                     :by-name t)))))
        (3 ;; S1a cut
         (when (> n 4)
           (edit :cut (m)
                 (cut s (fr a) (fr b))
                 (ref-concat (ref-slice m 0 a) (ref-slice m b n))
                 :drops-exact nil)))
        (4 ;; S1a reverse-sound
         (edit :reverse (m)
               (reverse-sound s)
               (ref-reverse m)
               :drops-exact nil))
        (5 ;; S1a put-back
         (when (> n 4)
           (let* ((pm (ref-edit (list m) (lambda (x) (ref-slice x a b))))
                  (cm (ref-edit (list m) (lambda (x) (ref-concat (ref-slice x 0 a) (ref-slice x b n)))))
                  (piece (muffling (trim s (fr a) (fr b))))
                  (rest (muffling (cut s (fr a) (fr b)))))
             (edit :put-back (cm pm)
                   (insert rest piece (fr a))
                   (ref-concat (ref-slice cm 0 a) pm (ref-slice cm a (- n (- b a))))
                   :drops-exact nil))))
        (6 ;; blur-spectrum whole-sound (in-place identity-map)
         (edit :blur (m)
               (blur-spectrum s 0.005d0 :fft-size 64 :hop 16)
               m))
        (7 ;; blur-spectrum :region (in-place inside region)
         (when (> n 4)
           (edit :blur-region (m)
                 (blur-spectrum s 0.005d0 :fft-size 64 :hop 16 :region (span a b) :crossfade 0)
                 (ref-replace m a b (ref-slice m a b))
                 :by-name t)))
        (8 ;; freeze-spectrum whole-sound (synthetic: drops annotations & warns on loops)
         (let ((out-n (if small (+ 30 (random 80 rng)) (max 10 (floor n 2)))))
           (edit :freeze (m)
                 (freeze-spectrum s :at (fr (random (max 1 n) rng))
                                    :duration (fr out-n)
                                    :fft-size 64 :hop 16)
                 (ref-new out-n (ref-channels m)))))
        (9 ;; freeze-spectrum :region (replaces region with synthetic ref-new)
         (when (> n 4)
           (let* ((sub-n (- b a))
                  (out-sub (if small (+ 5 (random 40 rng)) (max 4 (min sub-n (+ 4 (random (max 1 sub-n) rng)))))))
             (edit :freeze-region (m)
                   (freeze-spectrum s :at (fr (random (max 1 sub-n) rng))
                                      :duration (fr out-sub)
                                      :fft-size 64 :hop 16
                                      :region (span a b) :crossfade 0)
                   (ref-replace m a b (ref-new out-sub (ref-channels m)))
                   :by-name t))))
        (10 ;; spectral chain: analyse -> blur -> freeze -> blur -> resynthesise (stays :synthetic)
         (let ((out-n (if small (+ 30 (random 80 rng)) (max 10 (floor n 2)))))
           (edit :spectral-chain-freeze (m)
                 (resynthesise
                  (blur-spectrum
                   (freeze-spectrum
                    (blur-spectrum (analyse s :size 64 :hop 16) 0.005d0)
                    :at (fr (random (max 1 n) rng))
                    :duration (fr out-n))
                   0.005d0))
                 (ref-new out-n (ref-channels m)))))))))

(define-test s2a-real-ops-reference-model-tests
  :parent nami-sound/tests
  ;; Random chains of S2a spectral ops (resynthesise, time-stretch :phase-vocoder
  ;; whole & :region) mixed with S1a edits checked against the independent
  ;; reference model (0 mismatches, exactness dropped by every spectral op).
  (let ((mismatches '())
        (steps 0)
        (op-counts (make-hash-table :test #'eq)))
    (dolist (seed '(9201 9202 9203))
      (let ((rng (sb-ext:seed-random-state seed)))
        (dotimes (trial 80)
          (multiple-value-bind (s m)
              (random-annotated-pair (+ 80 (random 60 rng)) (1+ (random 2 rng)) rng 16)
            (let ((names '()))
              (dotimes (step (+ 5 (random 5 rng)))
                (when (>= (sound-frames s) 1)
                  (multiple-value-bind (new-s new-m lost warnings name drops-exact)
                      (%random-real-s2a-step s m rng)
                    (when new-s
                      (incf steps)
                      (incf (gethash name op-counts 0))
                      (push name names)
                      (setf s new-s m new-m)
                      (when (and drops-exact (nami-sound::sound-exact-pcm-bits s))
                        (push (list :seed seed :trial trial :chain (reverse names)
                                    :exactness-not-dropped (nami-sound::sound-exact-pcm-bits s))
                              mismatches))
                      (flet ((check (what expected got)
                               (unless (equal expected got)
                                 (push (list :seed seed :trial trial :chain (reverse names) what
                                             :expected expected :got got)
                                       mismatches))))
                        (check :warnings
                               (sort-rows (mapcar (lambda (l) (apply #'loop-warning l)) lost))
                               (sort-rows warnings))
                        (dolist (kind '(:region :label :mark :loop))
                          (check kind (ref-view m kind) (sound-view s kind)))))))))))))
    (is equal '() (subseq (nreverse mismatches) 0 (min 3 (length mismatches))))
    (true (> steps 1400))
    (dolist (op '(:resynthesise :pv-stretch :pv-stretch-region
                  :blur :blur-region :freeze :freeze-region :spectral-chain-freeze))
      (true (> (gethash op op-counts 0) 60)
            "Expected > 60 steps of ~S, got ~D" op (gethash op op-counts 0)))
    (clear-cache)))

(define-test blur-and-freeze-option-validation-and-annotations-tests
  :parent nami-sound/tests
  ;; 1. Option validation, polymorphism, and laziness
  (let* ((s (make-silence (engine:samples 200) :sample-rate 1000 :format :f64))
         (sp (analyse s :size 64 :hop 16)))
    ;; SOUND -> lazy SOUND, SPECTRAL -> lazy SPECTRAL
    (let ((bs (blur-spectrum s 0.05d0 :fft-size 64 :hop 16))
          (bsp (blur-spectrum sp 0.05d0))
          (fs (freeze-spectrum s :at (engine:samples 50) :duration (engine:samples 300)
                                 :fft-size 64 :hop 16))
          (fsp (freeze-spectrum sp :at (engine:samples 50) :duration (engine:samples 300))))
      (true (soundp bs))
      (false (nami-sound::sound-whole-computed-p bs))
      (is = 200 (sound-frames bs))
      (true (spectralp bsp))
      (is eq :identity (nami-sound::spectral-map-kind bsp))
      (true (soundp fs))
      (false (nami-sound::sound-whole-computed-p fs))
      (is = 300 (sound-frames fs))
      (true (spectralp fsp))
      (is eq :synthetic (nami-sound::spectral-map-kind fsp))
      (is = 300 (spectral-audio-frames fsp))
      ;; Blur after freeze stays :synthetic
      (is eq :synthetic (nami-sound::spectral-map-kind (blur-spectrum fsp 0.05d0))))
    ;; SPECTRAL input refuses SOUND-only options
    (fail (blur-spectrum sp 0.05d0 :fft-size 128) sound-error)
    (fail (blur-spectrum sp 0.05d0 :hop 32) sound-error)
    (fail (blur-spectrum sp 0.05d0 :window :hamming) sound-error)
    (fail (blur-spectrum sp 0.05d0 :region (make-selection (engine:samples 10) (engine:samples 50))) sound-error)
    (fail (freeze-spectrum sp :at 0 :fft-size 128) sound-error)
    (fail (freeze-spectrum sp :at 0 :hop 32) sound-error)
    (fail (freeze-spectrum sp :at 0 :window :hamming) sound-error)
    (fail (freeze-spectrum sp :at 0 :region (make-selection (engine:samples 10) (engine:samples 50))) sound-error)
    ;; Invalid parameters signal SOUND-ERROR
    (fail (blur-spectrum s -0.1d0) sound-error)
    (fail (freeze-spectrum s :phase :bogus) sound-error)
    (fail (freeze-spectrum s :seed 1.5d0) sound-error)
    (fail (freeze-spectrum s :at (engine:samples -1)) sound-error)
    (fail (freeze-spectrum s :at (engine:samples 201)) sound-error)
    (fail (freeze-spectrum s :duration (engine:samples -1)) sound-error)
    (fail (freeze-spectrum s :span (engine:samples -1)) sound-error)
    (fail (blur-spectrum 42 0.1d0) sound-error)
    (fail (freeze-spectrum 42 :at 0) sound-error))

  ;; 2. Explicit freeze annotation tests against the reference model:
  ;;    whole sound, spectral chain, and :region including a straddling region
  ;;    and a loop touching/straddling the frozen part.
  (let* ((s0 (make-sound-from-arrays
              (make-array 100 :element-type 'double-float :initial-element 0.0d0)
              :sample-rate 1000 :format :f64
              :metadata '(:loops ((:mode :forward :start 2 :end 12 :count 0)
                                  (:mode :forward :start 25 :end 65 :count 0)
                                  (:mode :forward :start 80 :end 96 :count 0)))))
         (m0 (ref-add (ref-add (ref-add (ref-new 100 1) :loop :loop-pre 2 12)
                               :loop :loop-touch 25 65)
                      :loop :loop-post 80 96)))
    (flet ((region (name a b)
             (setf s0 (add-region s0 name (fr a) (fr b))
                   m0 (ref-add m0 :region name a b)))
           (label (name a b)
             (setf s0 (add-label s0 name (fr a) :end (fr b) :text "lbl")
                   m0 (ref-add m0 :label name a b :text "lbl")))
           (mark (name a)
             (setf s0 (add-mark s0 name (fr a))
                   m0 (ref-add m0 :mark name a a))))
      ;; Prefix [5, 20), interior [35, 55), suffix [75, 95),
      ;; straddling left [15, 45), straddling both boundaries [20, 80)
      (region :pre 5 20)
      (region :inside 35 55)
      (region :post 75 95)
      (region :straddle-left 15 45)
      (region :straddle-all 20 80)
      (label :l-straddle 25 75)
      (mark :m-pre 10)
      (mark :m-in 40)
      (mark :m-post 85))
    ;; 2a. Whole-sound freeze: drops all annotations, warns once on all 3 loops
    (multiple-value-bind (sf w-whole)
        (collecting-warnings (freeze-spectrum s0 :at (fr 30) :duration (fr 150) :fft-size 64 :hop 16))
      (multiple-value-bind (mf lost)
          (ref-edit (list m0) (lambda (x) (declare (ignore x)) (ref-new 150)))
        (is = 3 (length lost))
        (is equal (sort-rows (mapcar (lambda (l) (apply #'loop-warning l)) lost))
            (sort-rows w-whole))
        (dolist (kind '(:region :label :mark :loop))
          (is equal (ref-view mf kind) (sound-view sf kind)))))
    ;; 2b. Chain analyse -> blur -> freeze -> blur -> resynthesise: identical to whole-sound freeze
    (multiple-value-bind (sc w-chain)
        (collecting-warnings
         (resynthesise
          (blur-spectrum
           (freeze-spectrum
            (blur-spectrum (analyse s0 :size 64 :hop 16) 0.01d0)
            :at (fr 30) :duration (fr 150))
           0.01d0)))
      (multiple-value-bind (mf lost)
          (ref-edit (list m0) (lambda (x) (declare (ignore x)) (ref-new 150)))
        (is equal (sort-rows (mapcar (lambda (l) (apply #'loop-warning l)) lost))
            (sort-rows w-chain))
        (dolist (kind '(:region :label :mark :loop))
          (is equal (ref-view mf kind) (sound-view sc kind)))))
    ;; 2c. :region freeze over [30, 70) with new duration 60 (delta = +20):
    ;;     - :pre stays [5, 20), :inside dropped, :post shifts to [95, 115)
    ;;     - :straddle-left becomes [15, 30), :straddle-all splits into [20, 30) and [90, 100)
    ;;     - :loop-touch (which straddles [30, 70)) drops with ONE warning; :loop-pre & :loop-post survive!
    (multiple-value-bind (sr-s w-reg)
        (collecting-warnings
         (freeze-spectrum s0 :at (fr 10) :duration (fr 60)
                             :fft-size 64 :hop 16
                             :region (span 30 70) :crossfade 0))
      (multiple-value-bind (mr lost)
          (ref-edit (list m0) (lambda (x) (ref-replace x 30 70 (ref-new 60))) :by-name t)
        (is = 120 (sound-frames sr-s))
        (is = 1 (length lost))
        (is = 1 (length w-reg))
        (is equal (sort-rows (mapcar (lambda (l) (apply #'loop-warning l)) lost))
            (sort-rows w-reg))
        (dolist (kind '(:region :label :mark :loop))
          (is equal (ref-view mr kind) (sound-view sr-s kind)))))))
