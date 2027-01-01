(in-package #:nami-sound/tests)

;;;; S2c Task 1 tests: multi-source spectral provenance (regions, marks, labels,
;;;; loops, duplicate names, dropped synthetic ancestors, downstream S2a/S2b
;;;; chains), clipped progress-deps & unread-input laziness, and shared
;;;; two-sound / :amount / :region validators.

(define-test s2c-provenance-and-validators
  :parent nami-sound/tests)

(defun %make-annotated-sound (n &key (sr 48000) (nch 1) (format :f64)
                                     (prefix "a") (loop-span nil) (val 0.25d0))
  (let* ((chans (loop for c below nch
                      collect (make-array n :element-type 'double-float
                                            :initial-element (+ val (* 0.1d0 c)))))
         (meta (when loop-span
                 (list :loops (list (list :mode :forward
                                          :start (first loop-span)
                                          :end (second loop-span)
                                          :count 0)))))
         (s (make-sound-from-arrays chans :sample-rate sr :format format :metadata meta))
         (r-name (intern (format nil "~A-REG" (string-upcase prefix)) :keyword))
         (m-name (intern (format nil "~A-MRK" (string-upcase prefix)) :keyword))
         (l-name (intern (format nil "~A-LBL" (string-upcase prefix)) :keyword)))
    (when (>= n 10)
      (setf s (add-region s r-name (nami:samples 2) (nami:samples (min n 8))))
      (setf s (add-mark s m-name (nami:samples 4)))
      (setf s (add-label s l-name (nami:samples 3) :end (nami:samples (min n 7))
                         :text (format nil "~A-text" prefix))))
    s))

(defun %make-dummy-two-sound-spectral (sp1 sp2 out-frames &key (progress-deps :both))
  "Helper constructing a synthetic two-sound SPECTRAL node using Task 1's
%COMBINE-SPECTRAL-PROVENANCE and clipped PROGRESS-DEPS so provenance, chains,
and laziness can be tested independently of Task 2/3 DSP."
  (multiple-value-bind (mk prov drops)
      (nami-sound::%combine-spectral-provenance sp1 sp2 out-frames)
    (let* ((fft-size (spectral-fft-size sp1))
           (hop (spectral-hop sp1))
           (mcount (nami-sound::%stft-frame-count out-frames fft-size hop))
           (pdeps (ecase progress-deps
                    (:both (list :deps (list sp1 out-frames) (list sp2 out-frames)))
                    (:first-only (list :deps (list sp1 out-frames)))
                    (:second-only (list :deps (list sp2 out-frames)))
                    (:none (list :deps)))))
      (nami-sound::%make-spectral
       :source-sound (nami-sound::spectral-source-sound sp1)
       :parent sp1
       :progress-deps pdeps
       :operation (list :test-two-sound :frames out-frames)
       :rate (spectral-rate sp1)
       :channels (spectral-channels sp1)
       :audio-frames out-frames
       :fft-size fft-size
       :hop hop
       :window (spectral-window sp1)
       :frame-count mcount
       :bin-count (spectral-bin-count sp1)
       :format (if (or (eq (spectral-format sp1) :f64)
                       (eq (spectral-format sp2) :f64))
                   :f64
                   :f32)
       :map-kind mk
       :provenance prov
       :dropped-sources drops
       :stream-kind :test-two-sound
       :frame-fn (lambda (channel frame-idx dst-mag dst-phase)
                   (declare (ignore channel frame-idx))
                   (fill dst-mag 0.0d0)
                   (fill dst-phase 0.0d0))))))

(define-test s2c-multi-source-provenance-matches-mix
  :parent s2c-provenance-and-validators
  ;; Two distinct sounds with regions, marks, labels, loops, and a duplicate region name.
  (let* ((s1 (%make-annotated-sound 100 :prefix "a" :loop-span '(10 40)))
         (s1 (add-region s1 :shared (nami:samples 10) (nami:samples 30)))
         (s2 (%make-annotated-sound 60 :prefix "b" :loop-span '(10 50)))
         (s2 (add-region s2 :shared (nami:samples 15) (nami:samples 45)))
         (sp1 (analyse s1 :size 32 :hop 8))
         (sp2 (analyse s2 :size 32 :hop 8))
         ;; Clipped to min length = 60 (both loops fit within 60!)
         (sp-min (%make-dummy-two-sound-spectral sp1 sp2 60))
         (warnings nil)
         (res (handler-bind ((warning (lambda (w)
                                        (push (princ-to-string w) warnings)
                                        (muffle-warning w))))
                (resynthesise sp-min))))
    (is eq :multi (nami-sound::spectral-map-kind sp-min))
    (is = 60 (sound-frames res))
    (is = 0 (length warnings))
    ;; Regions from both sounds are kept separately
    (is = 4 (length (sound-regions res)))
    (true (find-region res :a-reg))
    (true (find-region res :b-reg))
    ;; Duplicate region name :SHARED signals INVALID-REGION with USE-FIRST restart
    (fail (find-region res :shared) invalid-region)
    (let ((first-shared (handler-bind ((invalid-region (lambda (c)
                                                         (declare (ignore c))
                                                         (invoke-restart 'use-first))))
                          (find-region res :shared))))
      (is = 10 (region-start first-shared))
      (is = 30 (region-end first-shared)))
    ;; Marks and labels from both sounds are kept
    (true (find-mark res :a-mrk))
    (true (find-mark res :b-mrk))
    (true (find-label res :a-lbl))
    (true (find-label res :b-lbl))
    ;; Both whole loops survive
    (is = 2 (length (getf (sound-metadata res) :loops)))
    ;; Exactness is always dropped
    (is eq nil (nami-sound::sound-exact-pcm-bits res))))

(define-test s2c-provenance-survives-downstream-s2a-s2b-ops
  :parent s2c-provenance-and-validators
  ;; Downstream in-place ops (blur, shift, filter, gate, trace, edit) must carry
  ;; multi-source provenance layers intact; freeze/average must transition to
  ;; :synthetic and warn once on BOTH sounds' lost loops!
  (let* ((s1 (%make-annotated-sound 80 :prefix "a" :loop-span '(10 40)))
         (s2 (%make-annotated-sound 80 :prefix "b" :loop-span '(12 48)))
         (sp1 (analyse s1 :size 32 :hop 8))
         (sp2 (analyse s2 :size 32 :hop 8))
         (comb (%make-dummy-two-sound-spectral sp1 sp2 80)))
    (dolist (derived (list (blur-spectrum comb 0.01d0)
                           (shift-spectrum comb 20.0d0)
                           (filter-spectrum comb '((100 1.0) (1000 0.5)))
                           (gate-spectrum comb -40.0d0)
                           (trace-partials comb 4)
                           (edit-spectrum comb (lambda (m p info) (declare (ignore m p info))))))
      (is eq :multi (nami-sound::spectral-map-kind derived))
      (let* ((warns nil)
             (out (handler-bind ((warning (lambda (w) (push w warns) (muffle-warning w))))
                    (resynthesise derived))))
        (is = 0 (length warns))
        (true (find-region out :a-reg))
        (true (find-region out :b-reg))
        (true (find-mark out :a-mrk))
        (true (find-mark out :b-mrk))
        (true (find-label out :a-lbl))
        (true (find-label out :b-lbl))
        (is = 2 (length (getf (sound-metadata out) :loops)))))
    ;; Downstream freeze-spectrum drops all annotations and warns ONCE for each sound's loop
    (let* ((fz (freeze-spectrum comb :at (nami:samples 16) :duration (nami:samples 80)))
           (warns nil)
           (out (handler-bind ((warning (lambda (w) (push (princ-to-string w) warns) (muffle-warning w))))
                  (resynthesise fz))))
      (is eq :synthetic (nami-sound::spectral-map-kind fz))
      (is = 0 (length (sound-regions out)))
      (is = 0 (length (sound-marks out)))
      (is = 0 (length (sound-labels out)))
      (is eq nil (getf (sound-metadata out) :loops))
      (is = 2 (length warns)))
    ;; Downstream average-spectrum drops all annotations and warns ONCE for each sound's loop
    (let* ((avg (average-spectrum comb :duration (nami:samples 80)))
           (warns nil)
           (out (handler-bind ((warning (lambda (w) (push (princ-to-string w) warns) (muffle-warning w))))
                  (resynthesise avg))))
      (is eq :synthetic (nami-sound::spectral-map-kind avg))
      (is = 0 (length (sound-regions out)))
      (is eq nil (getf (sound-metadata out) :loops))
      (is = 2 (length warns)))))

(define-test s2c-provenance-clipped-and-synthetic-branch-loops
  :parent s2c-provenance-and-validators
  ;; 1. Loop cut off by :length :min warns once while surviving loop stays
  (let* ((s1 (%make-annotated-sound 100 :prefix "a" :loop-span '(10 40)))
         (s2 (%make-annotated-sound 100 :prefix "b" :loop-span '(20 90)))
         (sp1 (analyse s1 :size 32 :hop 8))
         (sp2 (analyse s2 :size 32 :hop 8))
         (comb (%make-dummy-two-sound-spectral sp1 sp2 50))
         (warns nil)
         (out (handler-bind ((warning (lambda (w) (push (princ-to-string w) warns) (muffle-warning w))))
                (resynthesise comb))))
    (is = 1 (length warns))
    (is = 1 (length (getf (sound-metadata out) :loops))))
  ;; 2. Upstream synthetic second input (freeze-spectrum) warns on its lost loop when combined with live first input
  (let* ((s1 (%make-annotated-sound 80 :prefix "a" :loop-span '(10 40)))
         (s2 (%make-annotated-sound 80 :prefix "b" :loop-span '(12 48)))
         (sp1 (analyse s1 :size 32 :hop 8))
         (sp2-fz (freeze-spectrum (analyse s2 :size 32 :hop 8) :at (nami:samples 16) :duration (nami:samples 80)))
         (comb (%make-dummy-two-sound-spectral sp1 sp2-fz 80))
         (warns nil)
         (out (handler-bind ((warning (lambda (w) (push (princ-to-string w) warns) (muffle-warning w))))
                (resynthesise comb))))
    (is eq :multi (nami-sound::spectral-map-kind comb))
    (is = 1 (length warns))
    (true (find-region out :a-reg))
    (is eq nil (find-region out :b-reg))
    (is = 1 (length (getf (sound-metadata out) :loops))))
  ;; 3. Empty first input (0 frames) + non-empty second input with loop -> clipped to 0 warns once on s2's loop
  (let* ((s1 (make-sound-from-arrays (make-array 0 :element-type 'double-float) :format :f64))
         (s2 (%make-annotated-sound 80 :prefix "b" :loop-span '(10 40)))
         (sp1 (analyse s1 :size 32 :hop 8))
         (sp2 (analyse s2 :size 32 :hop 8))
         (comb (%make-dummy-two-sound-spectral sp1 sp2 0 :progress-deps :none))
         (warns nil)
         (out (handler-bind ((warning (lambda (w) (push (princ-to-string w) warns) (muffle-warning w))))
                (resynthesise comb))))
    (is = 0 (sound-frames out))
    (is = 1 (length warns))))

(define-test s2c-progress-deps-clipping-and-unread-laziness
  :parent s2c-provenance-and-validators
  ;; Verify clipped progress-deps and static-bypass unread-input laziness:
  ;; s2 is a :WHOLE-BUFFER spy sound; when excluded from progress-deps (as at
  ;; static amount=0) even though present in the segment map for annotations,
  ;; eval-async / pull-frames must NEVER evaluate s2!
  (let* ((s1-pulled 0)
         (s2-pulled 0)
         (base1 (%make-annotated-sound 100 :prefix "a"))
         (base2 (%make-annotated-sound 200 :prefix "b"))
         (s1 (nami-sound::make-whole-buffer-sound
              base1 '(:spy-1) (nami-sound::identity-map base1)
              (lambda (parent cc)
                (declare (ignore cc))
                (incf s1-pulled)
                (nami-sound::pull-frames parent 0 (sound-frames parent)))))
         (s2 (nami-sound::make-whole-buffer-sound
              base2 '(:spy-2) (nami-sound::identity-map base2)
              (lambda (parent cc)
                (declare (ignore cc))
                (incf s2-pulled)
                (nami-sound::pull-frames parent 0 (sound-frames parent)))))
         (sp1 (analyse s1 :size 32 :hop 8))
         (sp2 (analyse s2 :size 32 :hop 8)))
    ;; 1. Clipped progress-deps includes up to one FFT window (32) past the 60-frame limit:
    ;;    [0, 92) for both s1 (100) and s2 (200).
    (let* ((comb-both (%make-dummy-two-sound-spectral sp1 sp2 60 :progress-deps :both)))
      (multiple-value-bind (pdeps pre)
          (nami-sound::%spectral-collect-deps-and-precomputes comb-both)
        (is eq nil pre)
        (is eq :deps (first pdeps))
        (is equal (list (list (nami-sound::sound-id s1) 0 92) (list (nami-sound::sound-id s2) 0 92))
            (mapcar (lambda (d) (list (nami-sound::sound-id (first d)) (second d) (third d)))
                    (rest pdeps)))))
    ;; 1b. Length limit MUST stop at any :SYNTHETIC spectral (e.g. freeze-spectrum at 150
    ;;     on a 200-frame sound clipped to 60 output frames must NOT drop its [lo, hi) dep!).
    (let* ((sp2-fz (freeze-spectrum sp2 :at (nami:samples 150) :duration (nami:samples 200)))
           (comb-fz (%make-dummy-two-sound-spectral sp1 sp2-fz 60 :progress-deps :both)))
      (multiple-value-bind (pdeps pre)
          (nami-sound::%spectral-collect-deps-and-precomputes comb-fz)
        (declare (ignore pre))
        (let ((s2-dep (find (nami-sound::sound-id s2) (rest pdeps)
                            :key (lambda (d) (nami-sound::sound-id (first d))))))
          (true s2-dep)
          (true (> (third s2-dep) 150))
          (true (< (second s2-dep) (third s2-dep))))))
    ;; 2. First-only progress-deps keeps BOTH annotations in segment map, but
    ;;    %COLLECT-PENDING-HEAVY-OPS only schedules s1, never s2!
    (let* ((comb-first (%make-dummy-two-sound-spectral sp1 sp2 60 :progress-deps :first-only))
           (out (resynthesise comb-first))
           (pending (nami-sound::%collect-pending-heavy-ops out 0 60)))
      (true (find-region out :a-reg))
      (true (find-region out :b-reg))
      (is = 1 (length pending))
      (is eq s1 (first pending))
      (is = 0 s1-pulled)
      (is = 0 s2-pulled))))

(define-test s2c-shared-validators
  :parent s2c-provenance-and-validators
  (let* ((s48-1 (make-sound-from-arrays (make-array 64 :element-type 'double-float :initial-element 0.0d0)
                                        :sample-rate 48000 :format :f32))
         (s48-1-f64 (make-sound-from-arrays (make-array 32 :element-type 'double-float :initial-element 0.0d0)
                                            :sample-rate 48000 :format :f64))
         (s44-1 (make-sound-from-arrays (make-array 64 :element-type 'double-float :initial-element 0.0d0)
                                        :sample-rate 44100 :format :f32))
         (s48-2 (make-sound-from-arrays (list (make-array 64 :element-type 'double-float :initial-element 0.0d0)
                                              (make-array 64 :element-type 'double-float :initial-element 0.0d0))
                                        :sample-rate 48000 :format :f32))
         (sp-a (analyse s48-1 :size 32 :hop 8 :window :hann))
         (sp-b (analyse s48-1-f64 :size 32 :hop 8 :window :hann))
         (sp-sz (analyse s48-1 :size 64 :hop 16 :window :hann))
         (sp-hop (analyse s48-1 :size 32 :hop 4 :window :hann))
         (sp-win (analyse s48-1 :size 32 :hop 8 :window :hamming)))
    ;; :LENGTH validation
    (is eq :min (nami-sound::%validate-s2c-length :min "test"))
    (is eq :max (nami-sound::%validate-s2c-length :max "test"))
    (fail (nami-sound::%validate-s2c-length :other "test") sound-error)
    ;; :AMOUNT scalar, envelope, function validation
    (multiple-value-bind (k v) (nami-sound::%validate-s2c-amount 0 "test")
      (is eq :scalar k) (is = 0.0d0 v))
    (multiple-value-bind (k v) (nami-sound::%validate-s2c-amount 1 "test")
      (is eq :scalar k) (is = 1.0d0 v))
    (fail (nami-sound::%validate-s2c-amount -0.01d0 "test") sound-error)
    (fail (nami-sound::%validate-s2c-amount 1.01d0 "test") sound-error)
    (let ((nan (sb-kernel:make-double-float #x7ff80000 0)))
      (fail (nami-sound::%validate-s2c-amount nan "test") sound-error)
      (fail (nami-sound::%eval-s2c-amount :function (lambda (x) (declare (ignore x)) nan) 0.5d0 "test") sound-error))
    (fail (nami-sound::%validate-s2c-amount sb-ext:double-float-positive-infinity "test") sound-error)
    (fail (nami-sound::%validate-s2c-amount (make-envelope '(0.0 1.2) '(1.0)) "test") sound-error)
    (fail (nami-sound::%validate-s2c-amount (make-envelope '(-0.1 0.5) '(1.0)) "test") sound-error)
    (let ((env (make-envelope '(0.0 1.0) '(1.0))))
      (multiple-value-bind (k v) (nami-sound::%validate-s2c-amount env "test")
        (is eq :envelope k)
        (is = 0.5d0 (nami-sound::%eval-s2c-amount k v 0.5d0 "test"))))
    ;; Fix 2: envelope curve float rounding overshoot clamps to [0, 1], while functions stay strict
    (let ((env-hi (nami-sound::%make-envelope
                   :levels (make-array 1 :element-type 'double-float :initial-element (+ 1.0d0 2.220446049250313d-16))
                   :times (make-array 0 :element-type 'double-float)
                   :curves #()
                   :cum-times (make-array 1 :element-type 'double-float :initial-element 0.0d0)))
          (env-lo (nami-sound::%make-envelope
                   :levels (make-array 1 :element-type 'double-float :initial-element -1.0d-16)
                   :times (make-array 0 :element-type 'double-float)
                   :curves #()
                   :cum-times (make-array 1 :element-type 'double-float :initial-element 0.0d0))))
      (is = 1.0d0 (nami-sound::%eval-s2c-amount :envelope env-hi 0.0d0 "test"))
      (is = 0.0d0 (nami-sound::%eval-s2c-amount :envelope env-lo 0.0d0 "test")))
    (fail (nami-sound::%eval-s2c-amount :function (lambda (x) (declare (ignore x)) (+ 1.0d0 2.220446049250313d-16)) 0.5d0 "test") sound-error)
    ;; Fix 4: symbol naming a function is accepted as :AMOUNT; unbound/macro symbols are refused
    (defun %s2c-test-amount-sym (tsec) (min 1.0d0 (max 0.0d0 tsec)))
    (multiple-value-bind (k v) (nami-sound::%validate-s2c-amount '%s2c-test-amount-sym "test")
      (is eq :function k)
      (is = 0.25d0 (nami-sound::%eval-s2c-amount k v 0.25d0 "test")))
    (fail (nami-sound::%validate-s2c-amount 'not-a-bound-fn-xyz "test") sound-error)
    (fail (nami-sound::%validate-s2c-amount 'when "test") sound-error)
    (fail (nami-sound::%eval-s2c-amount :function (lambda (x) (declare (ignore x)) 1.5d0) 0.5d0 "test") sound-error)
    (fail (nami-sound::%eval-s2c-amount :function (lambda (x) (declare (ignore x)) -0.1d0) 0.5d0 "test") sound-error)
    (fail (nami-sound::%eval-s2c-amount :function (lambda (x) (declare (ignore x)) :bad) 0.5d0 "test") sound-error)
    ;; Two-sound compatibility & format promotion
    (multiple-value-bind (a b ret-sound out-frames fmt)
        (nami-sound::%resolve-two-spectral-inputs s48-1 s48-1-f64 "test" :length :min)
      (true (spectralp a)) (true (spectralp b)) (true ret-sound)
      (is = 32 out-frames) (is eq :f64 fmt))
    (multiple-value-bind (a b ret-sound out-frames fmt)
        (nami-sound::%resolve-two-spectral-inputs s48-1 s48-1-f64 "test" :length :max)
      (declare (ignore a b ret-sound fmt))
      (is = 64 out-frames))
    (fail (nami-sound::%resolve-two-spectral-inputs s48-1 s44-1 "test") sound-error)
    (fail (nami-sound::%resolve-two-spectral-inputs s48-1 s48-2 "test") sound-error)
    (fail (nami-sound::%resolve-two-spectral-inputs s48-1 sp-a "test") sound-error)
    (fail (nami-sound::%resolve-two-spectral-inputs sp-a s48-1 "test") sound-error)
    ;; Two-spectral compatibility & option refusal
    (multiple-value-bind (a b ret-sound out-frames fmt)
        (nami-sound::%resolve-two-spectral-inputs sp-a sp-b "test" :length :min)
      (is eq sp-a a) (is eq sp-b b) (is eq nil ret-sound)
      (is = 32 out-frames) (is eq :f64 fmt))
    (fail (nami-sound::%resolve-two-spectral-inputs sp-a sp-sz "test") sound-error)
    (fail (nami-sound::%resolve-two-spectral-inputs sp-a sp-hop "test") sound-error)
    (fail (nami-sound::%resolve-two-spectral-inputs sp-a sp-win "test") sound-error)
    (fail (nami-sound::%resolve-two-spectral-inputs sp-a sp-b "test" :fft-size 32 :fft-size-p t) sound-error)
    (fail (nami-sound::%resolve-two-spectral-inputs sp-a sp-b "test" :region '(0 0.001)) sound-error)
    ;; :REGION keeps region length and refuses shorter 2nd sound
    (fail (nami-sound::%apply-two-sound-region
           s48-1 s48-1-f64 (list (nami:samples 0) (nami:samples 40)) 0 "test"
           (lambda (sa sb) (declare (ignore sb)) sa))
          sound-error)
    (let ((r (nami-sound::%apply-two-sound-region
              s48-1 s48-1-f64 (list (nami:samples 10) (nami:samples 30)) 0 "test"
              (lambda (sa sb)
                (is = 20 (sound-frames sa))
                (is = 20 (sound-frames sb))
                sa))))
      (is = 64 (sound-frames r)))
    ;; Fix 3: channel-limited region on stereo A keeps untargeted channel bit-identical
    ;; and lines up B's matching channel (or mono B) with the targeted channel!
    (let* ((a-l (make-array 64 :element-type 'double-float :initial-element 0.125d0))
           (a-r (make-array 64 :element-type 'double-float :initial-element 0.25d0))
           (b-l (make-array 40 :element-type 'double-float :initial-element -0.5d0))
           (b-r (make-array 40 :element-type 'double-float :initial-element 0.75d0))
           (st-a (make-sound-from-arrays (list a-l a-r) :sample-rate 48000 :format :f64))
           (st-b (make-sound-from-arrays (list b-l b-r) :sample-rate 48000 :format :f64))
           (mono-b (make-sound-from-arrays b-r :sample-rate 48000 :format :f64))
           (reg-r (make-region :right-only 10 30 :channels '(1)))
           ;; Stereo B: fn sees ONLY 1-ch right of A and 1-ch right of B (0.75, not -0.5!)
           (res-st (nami-sound::%apply-two-sound-region
                    st-a st-b reg-r 0 "test"
                    (lambda (sa sb)
                      (is = 1 (sound-channels sa))
                      (is = 1 (sound-channels sb))
                      sb)))
           (ch-st (sound-samples res-st))
           ;; Mono B: also lines up with channel 1 of stereo A; channel 0 stays bit-identical
           (res-mo (nami-sound::%apply-two-sound-region
                    st-a mono-b reg-r 0 "test"
                    (lambda (sa sb)
                      (is = 1 (sound-channels sa))
                      (is = 1 (sound-channels sb))
                      sb)))
           (ch-mo (sound-samples res-mo)))
      (is equalp a-l (aref ch-st 0))
      (is = 0.25d0 (aref (aref ch-st 1) 9))
      (is = 0.75d0 (aref (aref ch-st 1) 10))
      (is = 0.75d0 (aref (aref ch-st 1) 29))
      (is = 0.25d0 (aref (aref ch-st 1) 30))
      (is equalp a-l (aref ch-mo 0))
      (is = 0.75d0 (aref (aref ch-mo 1) 15)))))
