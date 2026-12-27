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
                                    :transient-reset t :channel-link t))
          (def (time-stretch s 1.5d0)))
      (is = 3600 (sound-frames pv))
      (false (nami-sound::sound-whole-computed-p pv))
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
      (case (random 6 rng)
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
                   :drops-exact nil))))))))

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
    (true (> steps 1200))
    (dolist (op '(:resynthesise :pv-stretch :pv-stretch-region))
      (true (> (gethash op op-counts 0) 100)))
    (clear-cache)))
