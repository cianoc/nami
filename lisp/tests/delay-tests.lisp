(in-package #:nami-engine/measure-tests)

;;;; Delay lines (lisp/src/compiler/delays.lisp; docs/spec.md, "Delay lines";
;;;; plan 3b D9): delay-n, delay-l and delay-c against their Lisp reference
;;;; bit for bit, lines sized from the delay time's range or :max at each
;;;; sample rate (read from the library's state_size), the delay time clamped
;;;; at run time to [0, max] (NaN 0), the 2^22-sample cap checked at 192 kHz
;;;; and applied above it, and the compile errors.

(defun delay-nan () (sb-kernel:make-double-float #x7FF80000 0))

(defun delay-ugen (kind)
  (ecase kind (:n 'nami::delay-n) (:l 'nami::delay-l) (:c 'nami::delay-c)))

(defun delay-extra (kind)
  (ecase kind (:n 0) (:l 1) (:c 3)))

(defun define-delay (name kind params &rest options)
  "Defines the internal synthdef NAME: audio input 0 through a KIND delay
of time TM (a parameter of PARAMS), with the call's OPTIONS (:max)."
  (nami::define-synthdef name params
    `((out 0 (,(delay-ugen kind) (%input 0) tm ,@options)))
    :internal t))

(defun delay-message (params body)
  "The message of the SYNTH-COMPILE-ERROR compiling PARAMS and BODY, or NIL."
  (handler-case (progn (nami::define-synthdef 'delay-bad params body :internal t) nil)
    (nami:synth-compile-error (c) (nami:synth-compile-error-message c))))

(defun delay-reference-run (kind max-seconds sample-rate input time-at)
  "INPUT through the Lisp reference of a KIND line of MAX-SECONDS at
SAMPLE-RATE, the delay time at sample i being (FUNCALL TIME-AT i)."
  (let ((ref (nami::make-delay-reference kind max-seconds sample-rate))
        (out (make-array (length input) :element-type 'double-float)))
    (dotimes (i (length input) out)
      (setf (aref out i) (funcall ref (list (aref input i) (funcall time-at i)))))))

(defun delay-state-size (name sample-rate)
  "The state_size of synthdef NAME's descriptor at SAMPLE-RATE, called in its
built library (found by the descriptor's name, the hash)."
  (multiple-value-bind (path hash) (nami:build-synthdef name :block-size 64)
    (let ((handle (cffi:foreign-funcall "dlopen" :string (namestring path) :int 2 :pointer)))
      (assert (not (cffi:null-pointer-p handle)) () "dlopen ~A failed" path)
      (unwind-protect
           (let ((descriptors (cffi:foreign-funcall "dlsym" :pointer handle :string "synth_descriptors"
                                                            :pointer)))
             (cffi:with-foreign-object (count :int64)
               (let ((table (cffi:foreign-funcall-pointer descriptors () :pointer count :pointer)))
                 ;; Synth_Desc (engine/abi/abi.odin): struct_size u32,
                 ;; abi_version u32, name (offset 8), hash [32]u8,
                 ;; cpu_features u64, state_size (offset 56). No accessor
                 ;; exists on the Lisp side, so the layout is checked first:
                 ;; the ABI version these offsets are for, and a size that
                 ;; reaches past state_size.
                 (loop for i below (cffi:mem-ref count :int64)
                       for desc = (cffi:mem-aref table :pointer i)
                       do (assert (= 6 nami::+synth-abi-version+ (cffi:mem-ref desc :uint32 4)) ()
                                  "Synth_Desc ABI version ~D: update DELAY-STATE-SIZE's offsets."
                                  (cffi:mem-ref desc :uint32 4))
                          (assert (>= (cffi:mem-ref desc :uint32 0) 64) ()
                                  "Synth_Desc struct_size ~D is below 64." (cffi:mem-ref desc :uint32 0))
                       when (string= hash (cffi:foreign-string-to-lisp (cffi:mem-ref desc :pointer 8)))
                         return (cffi:foreign-funcall-pointer (cffi:mem-ref desc :pointer 56) ()
                                                              :double (coerce sample-rate 'double-float)
                                                              :int64)
                       finally (error "No descriptor ~A in ~A." hash path)))))
        (cffi:foreign-funcall "dlclose" :pointer handle :int)))))

;;; Each against its reference, bit for bit, at a non-integer delay of
;;; 0.37 ms (17.76 samples) at 48 kHz; an impulse comes out at sample 17
;;; (delay-n), split between 17 and 18 (delay-l).

(define-test delay-reference
  (at::with-scratch-synthdef-cache (cache)
    (let* ((frames 4000)
           (x (test-input-signal frames))
           (time 0.37d-3)
           (impulse (am:impulse 64)))
      (dolist (kind '(:n :l :c))
        (define-delay 'delay-ref kind '((tm :range (0 1/1000))))
        (dolist (simd '(t nil))
          (let ((got (first (am:run-synthdef 'delay-ref :frames frames :inputs (list x)
                                                         :args (list :tm time) :simd simd)))
                (want (delay-reference-run kind 1/1000 48000 x (constantly time))))
            (false (first-mismatch got want) "~A ~:[scalar~;SIMD~]" kind simd)
            (true (> (reduce #'max got :key #'abs) 0.1d0) "~A output is silent" kind)))
        (let ((got (first (am:run-synthdef 'delay-ref :frames 64 :inputs (list impulse)
                                                       :args (list :tm time))))
              (f (- (* time 48000d0) 17d0)))
          (false (first-mismatch got (delay-reference-run kind 1/1000 48000 impulse (constantly time))))
          (ecase kind
            (:n (is = 1d0 (aref got 17))
                (is = 1 (count-if-not #'zerop got)))
            (:l (is = (- 1d0 f) (aref got 17))
                (is = f (aref got 18))
                (true (< 0.23d0 (aref got 17) 0.25d0))
                (is = 2 (count-if-not #'zerop got)))
            (:c (is = 0d0 (aref got 15))
                (true (> (aref got 18) (aref got 17) 0d0))
                (is = 0d0 (aref got 20))))))
      ;; Each in the IR is a :delay node of its kind and maximum, and a time
      ;; of 0 passes the input through.
      (define-delay 'delay-ref :n '((tm :range (0 1/1000))))
      (let ((node (find :delay (nami:synthdef-ir 'delay-ref) :key #'second)))
        (is equal '(:n 0.001d0) (list (third node) (sixth node)) "the node's kind and maximum"))
      (let ((got (first (am:run-synthdef 'delay-ref :frames frames :inputs (list x) :args '(:tm 0d0)))))
        (false (first-mismatch got x))))))

;;; Sizes: ceil(2 x sr) + 1 samples for delay-n, one more for delay-l and
;;; three more for delay-c, at 44.1, 48 and 96 kHz, read from state_size,
;;; which is the state's fixed part (a multiple of 64 bytes, the same at
;;; every rate) plus 8 bytes per sample.

(define-test delay-sizing
  (at::with-scratch-synthdef-cache (cache)
    (let ((names '(:n delay-size-n :l delay-size-l :c delay-size-c)))
      (loop for (kind name) on names by #'cddr
            do (define-delay name kind '((tm :type seconds :range (0 2)))))
      (let ((bases '()))
        (dolist (sr '(44100 48000 96000))
          (loop for (kind name) on names by #'cddr
                do (let* ((samples (+ (ceiling (* 2 sr)) 1 (delay-extra kind)))
                          (base (- (delay-state-size name sr) (* 8 samples))))
                     (true (and (plusp base) (zerop (mod base 64)))
                           "~A at ~D: state_size less the line is ~D" kind sr base)
                     (push base bases))))
        (is = 1 (length (remove-duplicates bases)) "the fixed part changes: ~S" bases))
      ;; :max sizes a line whose time has no range.
      (define-delay 'delay-size-max :l '((tm 1)) :max 2)
      (is = (delay-state-size 'delay-size-l 48000) (delay-state-size 'delay-size-max 48000))
      ;; Two lines, of 2 s and 1 s: both grow with the rate.
      (nami::define-synthdef 'delay-size-two '((tm :range (0 2)))
        '((out 0 (list (delay-n (%input 0) tm) (delay-n (%input 1) tm :max 1)))) :internal t)
      (is = (* 8 (+ 96000 48000))
          (- (delay-state-size 'delay-size-two 96000) (delay-state-size 'delay-size-two 48000)))))
  ;; An unbounded time without :max is a compile error naming the source.
  (let ((m (delay-message '((tm 1)) '((out 0 (delay-n (%input 0) tm))))))
    (true (and m (search "parameter tm has no range" m) (search ":MAX" m) (search "ranged parameter" m))
          "~S" m))
  (let ((m (delay-message '((a :range (0 1))) '((out 0 (delay-c (%input 0) (/ 1 a)))))))
    (true (and m (search "division" m) (search "(/ 1 A)" m)) "~S" m))
  (let ((m (delay-message '() '((out 0 (delay-l (%input 0) (%input 1)))))))
    (true (and m (search "audio input 1" m)) "~S" m))
  ;; :max is a literal positive number.
  (dolist (bad '(0 -1 x "2"))
    (true (delay-message '((tm 1)) `((out 0 (delay-n (%input 0) tm :max ,bad)))) "~S" bad))
  (true (delay-message '((tm 1)) '((out 0 (delay-n (%input 0) tm :max 1 :max 2)))))
  (true (delay-message '((tm 1)) '((out 0 (delay-n (%input 0) tm :maxi 2)))))
  ;; Not inside a runtime loop's body.
  (true (search "runtime LOOP"
                (delay-message '((n 2)) '((out 0 (loop for i below n :max 4
                                                       sum (delay-n (%input 0) (* i 1/1000) :max 1))))))))

;;; The cap: 2^22 samples per line. The compiler checks it at 192 kHz (k = 1);
;;; above that the line is capped and the time clamped to it.

(defun delay-largest-max (kind)
  "The largest double :max of a KIND line that fits the cap at 192 kHz."
  (nami::rational-down (/ (- (expt 2 22) 1 (delay-extra kind)) 192000)))

(define-test delay-cap
  (is = 4194304 nami::+max-delay-line-samples+)
  (dolist (kind '(:n :l :c))
    (let ((fits (delay-largest-max kind)))
      (false (delay-message '((tm 1)) `((out 0 (,(delay-ugen kind) (%input 0) tm :max ,fits)))))
      (let ((m (delay-message '((tm 1)) `((out 0 (,(delay-ugen kind) (%input 0) tm
                                                  :max ,(nami::next-up fits)))))))
        (true (and m (search (symbol-name (delay-ugen kind)) m) (search "4194304" m)
                   (search (format nil "~F" fits) m))
              "~A: ~S" kind m))))
  ;; A maximum from the time's range is checked the same way.
  (let ((m (delay-message '((tm :type seconds)) '((out 0 (delay-n (%input 0) tm))))))
    (true (and m (search "3600" m) (search "4194304" m) (search ":MAX" m)) "~S" m))
  (at::with-scratch-synthdef-cache (cache)
    (let* ((fits (delay-largest-max :n))
           (frames (+ (expt 2 22) 8))
           (impulse (am:impulse frames)))
      (define-delay 'delay-cap-n :n '((tm 1)) :max fits)
      ;; Exactly the cap at 192 kHz, and capped above it.
      (is = (delay-state-size 'delay-cap-n 192000) (delay-state-size 'delay-cap-n 384000))
      (is = (* 8 (expt 2 22)) (- (delay-state-size 'delay-cap-n 192000)
                                 (- (delay-state-size 'delay-cap-n 48000)
                                    (* 8 (+ (ceiling (* (rational fits) 48000)) 1)))))
      ;; At 384 kHz the maximum time is clamped to the capped line: an
      ;; impulse comes out 2^22 - 1 samples later, as in the reference.
      (dolist (time (list fits (* 2 fits) 1d300))
        (let ((got (first (am:run-synthdef 'delay-cap-n :frames frames :inputs (list impulse)
                                                         :args (list :tm time) :sample-rate 384000))))
          (is = (1- (expt 2 22)) (position 1d0 got) "time ~A" time)
          (false (first-mismatch got (delay-reference-run :n fits 384000 impulse (constantly time)))
                 "time ~A" time)))
      ;; delay-l and delay-c the same: their longest delay at the cap is
      ;; 2^22 - 2 and 2^22 - 4 samples (a whole number, so no fraction).
      (dolist (kind '(:l :c))
        (let ((fits (delay-largest-max kind))
              (name (if (eq kind :l) 'delay-cap-l 'delay-cap-c)))
          (define-delay name kind '((tm 1)) :max fits)
          (is = (delay-state-size name 192000) (delay-state-size name 384000) "~A" kind)
          (dolist (time (list fits 1d300))
            (let ((got (first (am:run-synthdef name :frames frames :inputs (list impulse)
                                                    :args (list :tm time) :sample-rate 384000))))
              (is = (- (expt 2 22) 1 (delay-extra kind)) (position 1d0 got) "~A time ~A" kind time)
              (false (first-mismatch got (delay-reference-run kind fits 384000 impulse
                                                              (constantly time)))
                     "~A time ~A" kind time))))))))

;;; A time beyond its maximum, negative or NaN is clamped to [0, max] (NaN
;;; 0): delayed by the maximum, undelayed and undelayed, bit-equal to the
;;; reference, which clamps the same way. A ranged time driven out of range
;;; by its parameter is clamped too.

(define-test delay-clamp
  (at::with-scratch-synthdef-cache (cache)
    (dolist (kind '(:n :l :c))
      (define-delay 'delay-clamp kind '((tm :range (0 2) :clamp nil)))
      (dolist (sr '(44100 48000 96000))
        (let* ((frames (+ (* 2 sr) 16))
               (impulse (am:impulse frames))
               (noise (am:white-noise frames :seed 3)))
          (loop for (time at) in (list (list 5d0 (* 2 sr)) (list -1d0 0) (list (delay-nan) 0)
                                       (list sb-ext:double-float-positive-infinity (* 2 sr))
                                       (list sb-ext:double-float-negative-infinity 0))
                do (let ((got (first (am:run-synthdef 'delay-clamp :frames frames :inputs (list impulse)
                                                                   :args (list :tm time) :sample-rate sr))))
                     (is = 1d0 (aref got at) "~A at ~D, time ~A" kind sr time)
                     (false (first-mismatch got (delay-reference-run kind 2 sr impulse (constantly time)))
                            "~A at ~D, time ~A" kind sr time)))
          ;; Moved out of range by events, on noise.
          (let ((got (first (am:run-synthdef 'delay-clamp :frames frames :inputs (list noise)
                                                          :args '(:tm 0.5d0) :sample-rate sr
                                                          :events (list (list 1000 :tm 7d0)
                                                                        (list 5000 :tm (delay-nan))
                                                                        (list 9000 :tm -3d0)
                                                                        (list 13000 :tm 1.25d0))))))
            (false (first-mismatch got (delay-reference-run
                                        kind 2 sr noise
                                        (lambda (i)
                                          (cond ((< i 1000) 0.5d0) ((< i 5000) 7d0) ((< i 9000) (delay-nan))
                                                ((< i 13000) -3d0) (t 1.25d0)))))
                   "~A at ~D, events" kind sr)))))))

;;; Audio input 64 is a local of SEGMENT, as Odin's type i64 is a name there: a
;;; line's write position, an i64, is still stored. Inputs 8, 16 and 32 likewise.

(defun check-input-64 (name body want-of)
  "Checks the synthdef NAME of BODY, a form that reads audio inputs 8, 16, 32 and
64 as X, SIMD and scalar, against (FUNCALL WANT-OF x), x their sum."
  (at::with-scratch-synthdef-cache (cache)
    (let* ((frames 300)
           (numbers '(8 16 32 64))
           (inputs (loop for k to 64
                         collect (if (member k numbers)
                                     (noise-input frames k)
                                     (make-array frames :element-type 'double-float :initial-element 0d0))))
           (sum (make-array frames :element-type 'double-float)))
      (dotimes (i frames)
        (setf (aref sum i) (reduce #'+ numbers :key (lambda (k) (aref (nth k inputs) i)))))
      (nami::define-synthdef name '()
        `((out 0 (let ((x (+ ,@(loop for k in numbers collect `(%input ,k))))) ,body)))
        :internal t)
      (dolist (simd '(t nil))
        (false (first-mismatch (first (am:run-synthdef name :frames frames :inputs inputs :simd simd))
                               (funcall want-of sum))
               "~A ~:[scalar~;SIMD~]" name simd)))))

(define-test delay-input-64
  (check-input-64 'delay-input-64 '(delay-l x 1/1000 :max 1/500)
                  (lambda (x) (delay-reference-run :l 1/500 48000 x (constantly 0.001d0)))))

(define-test local-feedback-input-64
  (check-input-64 'lfb-input-64 '(local-feedback (y :delay 37) (+ x (* 1/2 y)))
                  (lambda (x) (comb-reference x 37))))

;;; SIMD across channels beside a delay line and a local-feedback: which regions
;;; (CHECK-SIMD-RULE, measure-tests.lisp), and the bits.

(define-test delay-region-simd
  (check-simd-rule :delay '(delay-l v 1/100 :max 1/50))
  (nami::define-synthdef 'delay-saw4 '()
    '((out 0 (delay-l (saw (list 110 220 331 443)) 1/100 :max 1/50))) :internal t)
  (with-inside-ugens
    (define-inside-ugen 'delay-lpf4 4 '(delay-l (lpf x 900) 1/100 :max 1/50))
    (flet ((check (name width)
             (is equal `((:per-sample ,width)) (region-shapes name))
             (false (search "f64x" (segment-text name nil)) "~A: the :simd nil segment has vectors" name)
             (true (search "_prev := f64x4{s." (segment-text name t)) "~A: no state in vectors" name)))
      (check 'delay-saw4 32)
      (with-narrow-simd
        (check 'delay-lpf4 4)
        ;; Each line's input is a lane of the filters.
        (is = 4 (at::count-of "_p] = intrinsics.simd_extract(" (segment-text 'delay-lpf4 t)))))))

(define-test feedback-region-simd
  (check-simd-rule :chunks '(local-feedback (y :delay 37) (+ v (* 1/2 y))))
  (with-inside-ugens
    (define-inside-ugen 'feedback-lpf4 4 '(local-feedback (y :delay 37) (+ (lpf x 900) (* 1/2 y))))
    ;; The filters are vectors in each chunk, and each line takes a lane of their sum.
    (with-narrow-simd
      (is = 4 (at::count-of " := intrinsics.simd_extract(" (segment-text 'feedback-lpf4 t))))))

(define-test narrow-simd-only-inside
  ;; WITH-NARROW-SIMD, left normally and by an error, leaves the normal rule, and nothing
  ;; in the normal cache.
  (with-inside-ugens
    (at::with-scratch-synthdef-cache (cache)
      (let* ((name (define-inside-ugen 'narrow-simd 4 '(delay-l (onepole x 900) 1/100 :max 1/50)))
             (hash (nami:synthdef-hash name 64))
             (used '()))
        (labels ((built-in-vectors-p ()
                   (let ((library (nami:build-synthdef name :block-size 64)))
                     (search "_prev := f64x4" (uiop:read-file-string (merge-pathnames "synth.odin" library)))))
                 (force ()
                   (push nami:*synthdef-cache-directory* used)
                   (true (vector-state-p name))
                   (true (built-in-vectors-p))
                   ;; The forced code has the hash of the normal code, and is only for its own cache.
                   (is string= hash (nami:synthdef-hash name 64))
                   (let ((nami:*synthdef-cache-directory* cache))
                     (true (scalar-source-p name))
                     (false (nami::cached-library hash))))
                 (check-undone (how)
                   (false (sb-int:encapsulated-p 'nami::simd-region-p 'narrow-simd) "left ~A" how)
                   (dolist (directory (cons cache used))
                     (let ((nami:*synthdef-cache-directory* directory))
                       (true (scalar-source-p name) "left ~A: the rule is still forced" how)
                       (false (nami::cached-library hash) "left ~A: in the cache ~A" how directory)))
                   (dolist (directory used) (false (probe-file directory) "left ~A: ~A" how directory))
                   (false (directory (merge-pathnames "**/*.*" cache)) "left ~A: the normal cache" how)
                   (let ((nami:*synthdef-cache-directory* nil))
                     (false (nami::cached-library hash) "left ~A: the user's cache" how))))
          (with-narrow-simd (force))
          (check-undone "normally")
          (is eq :left (handler-case (with-narrow-simd (force) (error "Out."))
                         (simple-error () :left)))
          (check-undone "by an error")
          (is = 2 (length (remove-duplicates used :test #'equal)))
          (false (built-in-vectors-p)))))))

(define-test narrow-simd-batches
  ;; Batches built in threads are forced too, each synthdef of them, and not for another cache.
  (with-inside-ugens
    (at::with-scratch-synthdef-cache (cache)
      (let ((names (loop for w in '(2 3 4 5)
                         collect (define-inside-ugen (numbered-name 'narrow-simd-batch w) w
                                   '(delay-l (onepole x 900) 1/100 :max 1/50)))))
        (flet ((build () (nami:build-synthdefs names :block-size 64 :split t :jobs 2)))
          (with-narrow-simd
            (is = 2 (length (remove-duplicates (mapcar #'first (build)) :test #'equal)))
            (dolist (name names) (true (built-vector-state-p name 64) "~A: no vectors" name))
            (let ((nami:*synthdef-cache-directory* cache))
              (build)
              (dolist (name names) (false (built-vector-state-p name 64) "~A: vectors in the normal cache" name)))))))))

(define-test narrow-simd-refusals
  ;; No server before or after, and nothing that an earlier process left in its directory.
  (let ((servers '()) (ran nil)
        (left (merge-pathnames "left/synth.odin" (narrow-simd-cache (1+ *narrow-simd-caches*)))))
    (ensure-directories-exist left)
    (with-open-file (s left :direction :output) (write-line "Left." s))
    (with-narrow-simd (false (probe-file left)))
    (sb-int:encapsulate 'nami::live-servers 'narrow-simd-refusals (lambda (f) (declare (ignore f)) servers))
    (unwind-protect
         (progn
           (fail (with-narrow-simd (push :a-server servers)))
           (false (sb-int:encapsulated-p 'nami::simd-region-p 'narrow-simd))
           (fail (with-narrow-simd (setf ran t)))
           (false ran))
      (sb-int:unencapsulate 'nami::live-servers 'narrow-simd-refusals))))

(define-test simd-region-without-the-three
  ;; Many channels are enough in a region without a delay line, a runtime loop or
  ;; a local-feedback.
  (dolist (n '(2 4 32))
    (nami::define-synthdef 'simd-ordinary '()
      `((out 0 (lpf (list ,@(loop for c below n collect `(%input ,c))) 900))) :internal t)
    (is equal `((:per-sample ,n)) (region-shapes 'simd-ordinary))
    (true (vector-state-p 'simd-ordinary) "lpf at ~D: no vectors" n)))

(define-test simd-region-wider-than-its-inner-vectors
  ;; A saw at 40 channels, into one line per channel: the region is 40 wide, and its
  ;; 32 samples to come are not what makes it so. The scalar code, so its bits too.
  (nami::define-synthdef 'delay-saw40 '()
    `((out 0 (delay-l (saw (list ,@(loop for c below 40 collect (+ 110 (* 7 c))))) 1/301 :max 1/50)))
    :internal t)
  (is equal '((:per-sample 40)) (region-shapes 'delay-saw40))
  (true (scalar-source-p 'delay-saw40))
  ;; The same of 4 in each of 5 channels, quicker to build: and run.
  (with-inside-ugens
    (at::with-scratch-synthdef-cache (cache)
      (eval '(nami:defugen delay-four-in-one (x) (mix (onepole (* x (list 1 2 3 4)) 900))))
      (nami::define-synthdef 'delay-four-by-five '()
        `((out 0 (delay-l (delay-four-in-one (list ,@(loop for c below 5 collect `(%input ,c)))) 1/301 :max 1/50)))
        :internal t)
      (is equal '((:per-sample 5)) (region-shapes 'delay-four-by-five))
      (with-narrow-simd (true (scalar-source-p 'delay-four-by-five)))
      (is = 5 (length (check-simd-matches-scalar
                       'delay-four-by-five "four in each of five channels" :frames 600
                       :inputs (loop for seed from 1 to 5 collect (noise-input 600 seed))))))))

(define-test simd-inner-marks
  ;; Which state is a ugen's own vector: as wide in a call whatever the call gives.
  (with-inside-ugens
    (dolist (ugen '((simd-mark-saw (x) (* x (saw 440)))           ; the saw takes nothing from X
                    (simd-mark-nested (x) (simd-mark-saw (* 2 x)))
                    (simd-mark-whole ((xs :expand nil)) (+ (mix xs) (saw (chan xs 0))))
                    (simd-mark-array ((xs :type (array :max 4))) (* (length xs) (saw (aref xs 0))))
                    (simd-mark-literal (x (kind :one-of (:a :b))) (if (eq kind :a) (saw x) (onepole x 900)))
                    ;; As wide as what the call gives it: channels.
                    (simd-mark-channels ((xs :expand nil)) (onepole xs 900))
                    (simd-mark-elements ((xs :type (array :max 4))) (onepole (channels xs) 900))))
      (eval `(nami:defugen ,@ugen)))
    (loop for (inner width body)
            in '((t 32 (simd-mark-saw (%input 0)))
                 (t 32 (simd-mark-saw (list (%input 0) (%input 1) (%input 2) (%input 3))))
                 (t 32 (simd-mark-nested (list (%input 0) (%input 1) (%input 2) (%input 3))))
                 (t 32 (simd-mark-whole (list (%input 0) (%input 1) (%input 2) (%input 3))))
                 (t 32 (simd-mark-array #(110 220 331)))
                 (t 32 (simd-mark-literal (list (%input 0) (%input 1)) :kind :a))
                 (nil 2 (simd-mark-literal (list (%input 0) (%input 1)) :kind :b))
                 (nil 4 (simd-mark-channels (list (%input 0) (%input 1) (%input 2) (%input 3))))
                 (nil 4 (simd-mark-elements #(110 220 331)))
                 ;; Outside any ugen there is no telling: channels.
                 (nil 4 (fb (y) (+ (list (%input 0) (%input 1) (%input 2) (%input 3)) (* 1/2 y)))))
          do (nami::define-synthdef 'simd-marks '() `((out 0 (delay-l ,body 1/100 :max 1/50))) :internal t)
             (let ((regions (nami:synthdef-regions 'simd-marks)))
               (is = width (reduce #'max regions :key (lambda (r) (getf r :width))) "~S" body)
               (is eq inner (and (some (lambda (r) (getf r :inner)) regions) t) "~S" body)
               (with-narrow-simd
                 (is eq inner (and (vector-state-p 'simd-marks) t) "~S" body))))))

;;; Two synthdefs can have one IR and one set of ugens, and differ only in which of
;;; their state is inside one channel, and so in their source: they need two hashes.

(define-test simd-inner-marks-in-the-hash
  (with-inside-ugens
    (define-inside-ugen 'simd-hash-inside 32 '(mix (onepole x 900)))
    (eval '(nami:defugen simd-hash-channels ((x :expand nil)) (mix (onepole x 900))))
    (let* ((inputs (loop for k below 32 collect `(%input ,k)))
           (inside `(simd-hash-inside ,@inputs))
           (channels `(simd-hash-channels (list ,@inputs))))
      (flet ((define (name delayed alone)
               (nami::define-synthdef name '()
                 `((out 0 (delay-l ,delayed 1/100 :max 1/50)) (out 1 ,alone)) :internal t))
             (source (name) (at::emitted-source name)))
        (define 'simd-hash-1 inside channels)
        (define 'simd-hash-2 channels inside)
        (define 'simd-hash-3 inside channels)
        (is equal (nami:synthdef-ir 'simd-hash-1) (nami:synthdef-ir 'simd-hash-2))
        (isnt string= (source 'simd-hash-1) (source 'simd-hash-2))
        (isnt string= (nami:synthdef-hash 'simd-hash-1 64) (nami:synthdef-hash 'simd-hash-2 64))
        (is string= (nami:synthdef-hash 'simd-hash-1 64) (nami:synthdef-hash 'simd-hash-3 64))))
    ;; Nothing more in the hash's input where there are none.
    (flet ((input (body)
             (nami::define-synthdef 'simd-hash-4 '() `((out 0 ,body)) :internal t)
             (nami::synthdef-hash-input 'simd-hash-4 64 (nami::current-build-environment))))
      (true (search ":INNER (" (input '(+ (saw 110) (saw 220) (saw 331)))))
      (false (search ":INNER" (input '(delay-l (onepole (list (%input 0) (%input 1)) 900) 1/100 :max 1/50)))))))

(define-test delay-simd-exact
  (with-inside-ugens
    (at::with-scratch-synthdef-cache (cache)
      (check-simd-exact (saw-and-pulse-cases 'delay-simd-saw '(delay-l v 1/301 :max 1/50))
                        (list (noise-input 1500 1))))
    (with-narrow-simd
      (check-simd-exact
       (loop for w in '(2 3 4 5 7 8)
             for times = `(list ,@(loop for k below w collect (/ (+ 3 (* 2 k)) 1001)))
             append
             (loop for (what body)
                     in `(("delay-n" (delay-n (onepole x 900) 1/99 :max 1/50))
                          ("delay-l" (delay-l (onepole x 900) 1/99 :max 1/50))
                          ("feedback comb" (fb (y) (+ x (* 1/2 (delay-l y 1/301 :max 1/50)))))
                          ;; The delay is the feedback's whole body.
                          ("fb of a delay" (fb (y) (delay-l (+ x (* 1/2 y)) 1/301 :max 1/50)))
                          ("integer state" (delay-l (inside-mod x) 1/301 :max 1/50))
                          ;; A time per channel, moving every sample; sin is
                          ;; libm's, on each lane.
                          ("a time per channel"
                           (delay-l x (* ,times (+ 1 (* 1/2 (sin (onepole x 50))))) :max 1/50))
                          ("two in series"
                           (delay-c (onepole (delay-n x 1/700 :max 1/50) 900) 1/301 :max 1/50))
                          ;; A line narrower than its region.
                          ("one line for all"
                           (onepole (* ,times (delay-l (mix x) 1/301 :max 1/50)) 900)))
                   for i from 0
                   collect (list (define-inside-ugen (numbered-name 'delay-simd w i) w body) w what)))
       ;; 1500 samples: past the longest delay, 960.
       (loop for seed from 1 to 8 collect (noise-input 1500 seed))))))

(define-test feedback-simd-exact
  (with-inside-ugens
    (flet ((comb (d v) `(local-feedback (y :delay ,d) (+ ,v (* g y))))
           ;; From a multiple of 4, and not, with an event that isn't on one either.
           (check (cases)
             (check-simd-exact cases (loop for seed from 1 to 8 collect (noise-input 1000 seed))
                               :runs '(() (:events ((501 :g 1/3)) :start-offset 181/4 :sample-time 1000001)))))
      (at::with-scratch-synthdef-cache (cache)
        (check (saw-and-pulse-cases 'feedback-simd-saw (comb 48 'v) '((g 1/2)))))
      (with-narrow-simd
        (check
         (loop for w in '(2 3 4 5 7 8)
               for ks = `(list ,@(loop for k below w collect (/ (+ 3 (* 2 k)) 7)))
               append
               (loop for (what body)
                       in `(,@(loop for d in '(48 63 65) ; shorter and longer than the block of 64
                                    collect `(,(format nil "a comb of ~D" d) ,(comb d '(onepole x 900))))
                            ("state in the comb's loop"
                             (local-feedback (y :delay 48) (onepole (+ x (* g y)) (* 900 ,ks))))
                            ("integer state in the comb's loop"
                             (local-feedback (y :delay 37) (inside-mod (+ x (* g y)))))
                            ("two lines, one in the other's loop"
                             (local-feedback (a :delay 5)
                               (+ (onepole x 900) (* 1/3 (local-feedback (b :delay 65) (+ (* 1/2 a) (* g b)))))))
                            ;; A line narrower than its region.
                            ("one line for all" (onepole (* ,ks ,(comb 37 '(mix x))) 700))
                            ("a delay line in the comb's loop"
                             (local-feedback (y :delay 37) (+ (onepole x 900) (* g (delay-l y 1/301 :max 1/50)))))
                            ("time values and integers"
                             (local-feedback (y :delay 37)
                               (+ (onepole x 900) (* 1/50 (sin (* ,ks 40 (node-elapsed))))
                                  (* 1/90 (f64 (rem (sample-time) (i64 7))))
                                  (* 1/200 (f64 (wrap-bits (* (i32 (* 1000 y)) 77) 8))) (* 1/4 y)))))
                     for i from 0
                     collect (list (define-inside-ugen (numbered-name 'feedback-simd w i) w body '((g 1/2)))
                                   w what))))
        ;; The delay is the block size, so the scalar run has the same blocks.
        (dolist (w '(2 5))
          (let ((name (define-inside-ugen (numbered-name 'feedback-simd-block w) w
                        '(local-feedback (y :block) (+ (onepole x 900) (* 1/2 y))))))
            (dolist (block-size '(1 64))
              (true (built-vector-state-p name block-size) "~A, block size ~D: no vectors" name block-size)
              (check-simd-matches-scalar-at name block-size
                                            (loop for seed from 1 to w collect (noise-input 600 seed))))))))))

(defun check-simd-matches-scalar-at (name block-size inputs)
  (loop for a in (am:run-synthdef name :frames 600 :inputs inputs :block-size block-size :simd t)
        for b in (am:run-synthdef name :frames 600 :inputs inputs :block-size block-size :simd nil)
        for c from 0
        do (true (find-if-not #'zerop b))
           (check-bit-equal a b (format nil "~A, block size ~D, channel ~D" name block-size c))))

;;; A region with a delay line that also runs a runtime loop, or holds a
;;; local-feedback, or both of these, gives the same bits with and without SIMD.

(define-test delay-beside-loop-and-feedback
  (with-inside-ugens
    (with-narrow-simd
      (let ((inputs (loop for seed from 1 to 3 collect (noise-input 600 seed))))
        (loop for (name body)
                in '((delay-beside-loop
                      (delay-l (* (onepole x 900) (loop for i below n :max 6 sum (sin (* i (chan x 0)))))
                               1/301 :max 1/50))
                     (delay-beside-feedback
                      (delay-l (local-feedback (y :delay 37) (+ (onepole x 900) (* 1/2 y))) 1/301 :max 1/50))
                     (loop-beside-feedback
                      (local-feedback (y :delay 37)
                        (+ (onepole x 900) (* 1/9 (loop for i below n :max 6 sum (/ y (+ 1 (f64 i)))))))))
              do (define-inside-ugen name 3 body '((n 5)))
                 (is equal '((:per-sample 3)) (region-shapes name))
                 (true (built-vector-state-p name 64) "~A: no vectors" name)
                 (let ((outs (check-simd-matches-scalar name name :frames 600 :inputs inputs)))
                   (is = 3 (length outs))
                   (true (every (lambda (c) (find-if-not #'zerop c)) outs) "~A: silent" name)))))))

;;; Reset clears the lines: a reset instance renders what a fresh one does.

(define-test delay-reset
  (at::with-scratch-synthdef-cache (cache)
    (define-delay 'delay-reset :c '((tm :range (0 1/100))))
    (let ((x (test-input-signal 3000))
          (lib (am:open-synthdef-library (nami:build-synthdef 'delay-reset :block-size 64) :block-size 64)))
      (unwind-protect
           (am:with-synthdef-instance (inst lib)
             (am:start-synthdef-instance inst :args '(:tm 0.007d0))
             (let ((a (first (am:render-synthdef-instance inst :frames 3000 :inputs (list x)))))
               (am:reset-synthdef-instance inst)
               (am:start-synthdef-instance inst :args '(:tm 0.007d0))
               (false (first-mismatch (first (am:render-synthdef-instance inst :frames 3000 :inputs (list x)))
                                      a))))
        (am:close-synthdef-library lib)))))

;;; Ranges: delay-n's output is its input's range with 0; delay-l's and
;;; delay-c's are widened for rounding and, for delay-c, the cubic's overshoot.

(define-test delay-ranges
  (at::with-scratch-synthdef-cache (cache)
    (nami::define-synthdef 'delay-range '((a :range (-1 3)) (tm :range (0 1/10))) '((out 0 a))
      :internal t)
    (is equal '(-1d0 3d0 nil)
        (multiple-value-list (nami:synthdef-value-range 'delay-range '(delay-n a tm))))
    (is equal '(0d0 5d0 nil)
        (multiple-value-list (nami:synthdef-value-range 'delay-range '(delay-n (+ a 2) tm))))
    (destructuring-bind (lo hi source) (multiple-value-list (nami:synthdef-value-range 'delay-range '(delay-l a tm)))
      (true (and (<= lo -1d0) (> lo -1.001d0) (>= hi 3d0) (< hi 3.001d0) (null source))))
    (destructuring-bind (lo hi source) (multiple-value-list (nami:synthdef-value-range 'delay-range '(delay-c a tm)))
      (true (and (<= lo -1.5d0) (> lo -1.51d0) (>= hi 3.5d0) (< hi 3.51d0) (null source))))
    (is equal '(:input 0)
        (third (multiple-value-list (nami:synthdef-value-range 'delay-range '(delay-n (%input 0) tm)))))))

;;; local-feedback (docs/spec.md, "Feedback"; plan 3b Task 9): (local-feedback
;;; (y :delay d) body...) is body's value, y naming that value d samples
;;; earlier (0 before the node has run d samples), per channel; (y :block)
;;; delays by the block size the synthdef is built for, counted from the
;;; node's own start sample. Its region runs in chunks of at most d samples,
;;; vectorised across time within each chunk when nothing else in it has
;;; state.

(defun comb-reference (x d &key (start 0))
  "X through v[n] = x[n] + 1/2 y[n], y[n] = v[n - D] (0 before the node's
first sample at START), as the emitted (+ x (* 1/2 y)) computes it."
  (let* ((n (length x))
         (v (make-array n :element-type 'double-float :initial-element 0d0)))
    (loop for i from start below n
          for y = (if (>= (- i start) d) (aref v (- i d)) 0d0)
          do (setf (aref v i) (+ (aref x i) (* 0.5d0 y))))
    v))

(defun define-comb (name option &key (input '(%input 0)) (body nil))
  "Defines the internal synthdef NAME: (local-feedback (y . OPTION)
BODY), BODY (+ INPUT (* 1/2 y)) by default."
  (nami::define-synthdef name '()
    `((out 0 (local-feedback (y ,@option) ,(or body `(+ ,input (* 1/2 y))))))
    :internal t))

(define-test local-feedback-delay
  (at::with-scratch-synthdef-cache (cache)
    (let* ((frames 1000)                ; not a multiple of 64 or 16: a shorter last call
           (x (test-input-signal frames))
           (x2 (map '(simple-array double-float (*)) (lambda (v) (* -3/4 v)) x))
           (d-combs '((2 . lfb-comb-d2) (3 . lfb-comb-d3) (5 . lfb-comb-d5) (100 . lfb-comb-d100))))
      ;; Every synthdef first, so that they are built in few batches; what
      ;; each one is for is said where it runs.
      (define-comb 'lfb-comb '(:delay 37))
      (define-comb 'lfb-comb-samples '(:delay (samples 37)))
      (loop for (d . name) in d-combs do (define-comb name `(:delay ,d)))
      (define-comb 'lfb-comb-2 '(:delay 37) :input '(list (%input 0) (%input 1)))
      (define-comb 'lfb-comb-z1 '(:delay 5) :body '(+ (%input 0) (* 1/2 (z1 y))))
      (define-comb 'lfb-comb-1 '(:delay 1))
      (nami::define-synthdef 'lfb-fb '() '((out 0 (fb (y) (+ (%input 0) (* 1/2 y))))) :internal t)
      (nami::define-synthdef 'lfb-nested '()
        '((out 0 (local-feedback (a :delay 37)
                  (local-feedback (b :delay 11) (+ (%input 0) (* 1/2 a) (* 1/4 b))))))
        :internal t)
      (nami::define-synthdef 'lfb-loop '()
        '((out 0 (loop for i from 1 to 3 sum (local-feedback (y :delay 5) (+ (* i (%input 0)) (* 1/2 y))))))
        :internal t)
      (define-comb 'lfb-sin '(:delay 8) :body '(sin (+ (%input 0) (* 1/2 y))))
      (define-comb 'lfb-unread '(:delay 4) :body '(%input 0))
      (dolist (simd '(t nil))
        (loop for (block-size . names)
                in `((64 lfb-comb lfb-comb-samples ,@(mapcar #'cdr d-combs) lfb-comb-2 lfb-comb-z1
                         lfb-comb-1 lfb-fb lfb-nested lfb-loop lfb-sin lfb-unread)
                     (16 lfb-comb lfb-comb-samples ,@(mapcar #'cdr d-combs))
                     (1 lfb-comb lfb-comb-samples lfb-comb-z1))
              do (nami-engine/contract-tests::prebuild-synthdefs names :block-size block-size :simd simd)))
      ;; The comb against its reference at block sizes 64, 16 and 1, SIMD
      ;; and scalar; (samples 37) is 37.
      (loop for (option name) in '(((:delay 37) lfb-comb) ((:delay (samples 37)) lfb-comb-samples)) do
        (dolist (block-size '(64 16 1))
          (dolist (simd '(t nil))
            (let ((got (first (am:run-synthdef name :frames frames :inputs (list x)
                                                         :block-size block-size :simd simd))))
              (false (first-mismatch got (comb-reference x 37))
                     "~S block ~D ~:[scalar~;SIMD~]" option block-size simd)))))
      ;; Its region has no other state: vectorised in chunks.
      (is equal '((:chunked 1)) (mapcar (lambda (r) (list (getf r :kind) (getf r :width)))
                                        (nami:synthdef-regions 'lfb-comb)))
      ;; A node starting mid-block counts from its own start sample.
      (dolist (simd '(t nil))
        (let ((got (first (am:run-synthdef 'lfb-comb :frames frames :inputs (list x)
                                                     :start-offset 10 :simd simd))))
          (false (first-mismatch got (comb-reference x 37 :start 10)) "mid-block ~:[scalar~;SIMD~]" simd)))
      ;; Delays below the SIMD width and above the block size.
      (loop for (d . name) in d-combs do
        (dolist (simd '(t nil))
          (dolist (block-size '(64 16))
            (false (first-mismatch (first (am:run-synthdef name :frames frames :inputs (list x)
                                                                       :block-size block-size :simd simd))
                                   (comb-reference x d))
                   "d ~D block ~D ~:[scalar~;SIMD~]" d block-size simd))))
      ;; Width 2: each channel its own comb, SIMD equal to scalar.
      (let ((outs (loop for simd in '(t nil)
                        collect (am:run-synthdef 'lfb-comb-2 :frames frames :inputs (list x x2) :simd simd))))
        (dolist (o outs)
          (is = 2 (length o))
          (false (first-mismatch (first o) (comb-reference x 37)) "channel 0")
          (false (first-mismatch (second o) (comb-reference x2 37)) "channel 1"))
        (false (first-mismatch (first (first outs)) (first (second outs))))
        (false (first-mismatch (second (first outs)) (second (second outs)))))
      (is equal '((:chunked 2)) (mapcar (lambda (r) (list (getf r :kind) (getf r :width)))
                                        (nami:synthdef-regions 'lfb-comb-2)))
      ;; With other state in the loop (z1 of y), one sample at a time, still
      ;; exact: v[n] = x[n] + 1/2 y[n - 1].
      (is eq :per-sample (getf (first (nami:synthdef-regions 'lfb-comb-z1)) :kind))
      (let ((want (let ((v (make-array frames :element-type 'double-float :initial-element 0d0)))
                    (dotimes (i frames v)
                      (setf (aref v i) (+ (aref x i) (* 0.5d0 (if (>= i 6) (aref v (- i 6)) 0d0))))))))
        (dolist (simd '(t nil))
          (dolist (block-size '(64 1))
            (false (first-mismatch (first (am:run-synthdef 'lfb-comb-z1 :frames frames :inputs (list x)
                                                                        :block-size block-size :simd simd))
                                   want)
                   "z1 block ~D ~:[scalar~;SIMD~]" block-size simd))))
      ;; d = 1 is fb: the same IR and output as the body written with fb.
      (is equal (nami:synthdef-ir 'lfb-fb) (nami:synthdef-ir 'lfb-comb-1))
      (false (first-mismatch (first (am:run-synthdef 'lfb-comb-1 :frames frames :inputs (list x)))
                             (first (am:run-synthdef 'lfb-fb :frames frames :inputs (list x)))))
      (false (first-mismatch (first (am:run-synthdef 'lfb-comb-1 :frames frames :inputs (list x)))
                             (comb-reference x 1)))
      ;; Nested: an outer comb of 37 around an inner one of 11.
      (let ((want (let ((v (make-array frames :element-type 'double-float :initial-element 0d0)))
                    (dotimes (i frames v)
                      (setf (aref v i) (+ (+ (aref x i) (* 0.5d0 (if (>= i 37) (aref v (- i 37)) 0d0)))
                                          (* 0.25d0 (if (>= i 11) (aref v (- i 11)) 0d0))))))))
        (dolist (simd '(t nil))
          (false (first-mismatch (first (am:run-synthdef 'lfb-nested :frames frames :inputs (list x)
                                                                      :simd simd))
                                 want)
                 "nested ~:[scalar~;SIMD~]" simd)))
      ;; In a constant LOOP, one comb per iteration (a three-channel
      ;; local-feedback), summed in order.
      (let ((want (let ((combs (loop for i from 1 to 3
                                     collect (comb-reference (map '(simple-array double-float (*))
                                                                  (lambda (v) (* (float i 1d0) v)) x)
                                                             5))))
                    (map '(simple-array double-float (*)) (lambda (a b c) (+ (+ a b) c))
                         (first combs) (second combs) (third combs)))))
        (dolist (simd '(t nil))
          (false (first-mismatch (first (am:run-synthdef 'lfb-loop :frames frames :inputs (list x) :simd simd))
                                 want)
                 "constant loop ~:[scalar~;SIMD~]" simd)))
      ;; A libm call in a chunked region: four lanes at a time, as the
      ;; scalar code (sin of each lane).
      (is eq :chunked (getf (first (nami:synthdef-regions 'lfb-sin)) :kind))
      (let ((want (let ((v (make-array frames :element-type 'double-float :initial-element 0d0)))
                    (dotimes (i frames v)
                      (setf (aref v i) (sin (+ (aref x i) (* 0.5d0 (if (>= i 8) (aref v (- i 8)) 0d0)))))))))
        (dolist (simd '(t nil))
          (false (first-mismatch (first (am:run-synthdef 'lfb-sin :frames frames :inputs (list x) :simd simd))
                                 want)
                 "sin ~:[scalar~;SIMD~]" simd)))
      ;; A body that does not read y is its own value.
      (false (first-mismatch (first (am:run-synthdef 'lfb-unread :frames frames :inputs (list x))) x))
      ;; Reset clears the lines: a reset instance renders what a fresh one does.
      (let ((lib (multiple-value-bind (path hash) (nami:build-synthdef 'lfb-comb :block-size 64)
                   (am:open-synthdef-library path :block-size 64 :hash hash))))
        (unwind-protect
             (am:with-synthdef-instance (inst lib)
               (am:start-synthdef-instance inst)
               (let ((a (first (am:render-synthdef-instance inst :frames frames :inputs (list x)))))
                 (am:reset-synthdef-instance inst)
                 (am:start-synthdef-instance inst)
                 (false (first-mismatch (first (am:render-synthdef-instance inst :frames frames
                                                                                 :inputs (list x)))
                                        a))))
          (am:close-synthdef-library lib))))))

(define-test local-feedback-block
  (at::with-scratch-synthdef-cache (cache)
    (let* ((frames 1000)
           (x (test-input-signal frames))
           (impulse (am:impulse frames)))
      (define-comb 'lfb-block '(:block))
      ;; The delay is the block size the synthdef is built for.
      (dolist (block-size '(64 32))
        (dolist (simd '(t nil))
          (false (first-mismatch (first (am:run-synthdef 'lfb-block :frames frames :inputs (list x)
                                                                    :block-size block-size :simd simd))
                                 (comb-reference x block-size))
                 "block ~D ~:[scalar~;SIMD~]" block-size simd))
        (let ((got (first (am:run-synthdef 'lfb-block :frames frames :inputs (list impulse)
                                                      :block-size block-size))))
          (is equal (list 0 block-size (* 2 block-size))
              (loop for i below (* 3 block-size) unless (zerop (aref got i)) collect i))))
      ;; Counted from the node's own start sample, not the block grid: a
      ;; node starting at sample 10 echoes its sample 10 at 74, then 138.
      (let* ((late (let ((v (make-array frames :element-type 'double-float :initial-element 0d0)))
                     (setf (aref v 10) 1d0)
                     v))
             (got (first (am:run-synthdef 'lfb-block :frames frames :inputs (list late)
                                                     :start-offset 10 :block-size 64))))
        (is equal '(10 74 138) (loop for i below 192 unless (zerop (aref got i)) collect i))
        (false (first-mismatch got (comb-reference late 64 :start 10))))
      ;; It depends on the block size; a fixed delay does not.
      (true (nami::synthdef-block-size-dependent-p 'lfb-block))
      (define-comb 'lfb-fixed '(:delay 64))
      (false (nami::synthdef-block-size-dependent-p 'lfb-fixed))
      ;; The contract tests' block-size check skips a ugen that uses it, and
      ;; says why; a ugen with a fixed delay is checked, and passes.
      (at::with-scratch-ugens (lfb-block-echo lfb-fixed-echo)
        (eval '(nami:defugen lfb-block-echo ((x))
                :description "Test only: an echo one block later."
                (local-feedback (y :block) (+ x (* 1/2 y)))))
        (eval '(nami:defugen lfb-fixed-echo ((x))
                :description "Test only: an echo 37 samples later."
                (local-feedback (y :delay 37) (+ x (* 1/2 y)))))
        (nami-engine/contract-tests::prebuild-contracts '(lfb-block-echo lfb-fixed-echo))
        (let ((reason (am::block-size-check-skip-reason 'lfb-block-echo)))
          (true (and reason (search "block size" reason) (search ":BLOCK" reason)) "~S" reason))
        (false (am::block-size-check-skip-reason 'lfb-fixed-echo))
        (let ((am:*block-size* 64)
              (am:*sample-rate* 48000))
          (am::check-block-size 'lfb-fixed-echo 1)
          ;; Both widen with their input (widths 2, 3 and 4), SIMD equal
          ;; to scalar and each lane to a one-channel run.
          (am::check-simd 'lfb-fixed-echo 1)
          (am::check-simd 'lfb-block-echo 1))))))

(defun lfb-message (body &optional params)
  (delay-message params `((out 0 ,body))))

(define-test local-feedback-errors
  ;; d is a literal positive integer, or (samples d) of one; :delay and
  ;; :block exclude each other.
  (dolist (option '((:delay 0) (:delay -3) (:delay 37.5) (:delay 37/2) (:delay n) (:delay (+ 30 7))
                    (:delay (samples 0)) (:delay (samples n)) (:delay (seconds 1))
                    (:delay 37 :block) (:block :delay 37) () (:delay) (:block 2) (:speed 3)
                    (:delay 37 :delay 38)))
    (let ((m (lfb-message `(local-feedback (y ,@option) (+ (%input 0) (* 1/2 y))) '((n 37)))))
      (true (and m (search "LOCAL-FEEDBACK" m)) "~S: ~S" option m)))
  (let ((m (lfb-message '(local-feedback (y :delay 0) (%input 0)))))
    (true (and m (search "positive integer" m)) "~S" m))
  (let ((m (lfb-message '(local-feedback (y :delay 37 :block) (%input 0)))))
    (true (and m (search ":BLOCK" m) (search ":DELAY" m)) "~S" m))
  ;; The variable is a symbol, and there is a body.
  (true (lfb-message '(local-feedback (3 :delay 4) (%input 0))))
  (true (lfb-message '(local-feedback (y :delay 4))))
  (true (lfb-message '(local-feedback y (%input 0))))
  ;; At most 2^22 samples, as a delay line.
  (false (lfb-message `(local-feedback (y :delay ,(expt 2 22)) (+ (%input 0) y))))
  (let ((m (lfb-message `(local-feedback (y :delay ,(1+ (expt 2 22))) (+ (%input 0) y)))))
    (true (and m (search "4194304" m)) "~S" m))
  ;; y is bound only inside the form.
  (true (search "not bound" (lfb-message '(+ (local-feedback (y :delay 4) (+ (%input 0) y)) y))))
  ;; Not inside a runtime loop's body (spec note).
  (true (search "runtime LOOP"
                (lfb-message '(loop for i below n :max 4
                               sum (local-feedback (y :delay 3) (+ (* i (%input 0)) (* 1/2 y))))
                             '((n 2))))))

;;; The 3b review's coverage cases (3b2 Task 3, [78]), checked by script in
;;; the review and kept as tests: two channels of local feedback with other
;;; state (z1) run one sample at a time; local feedback sharing a region
;;; with delay-n; :block at block size 1 is the d = 1 comb.

(define-test local-feedback-coverage
  (at::with-scratch-synthdef-cache (cache)
    (let* ((frames 1000)
           (x (test-input-signal frames))
           (x2 (map '(simple-array double-float (*)) (lambda (v) (* -3/4 v)) x)))
      ;; Width 2 with z1 of y: v[n] = x[n] + 1/2 v[n - 6] per channel, at
      ;; block sizes 64, 16 and 1, SIMD equal to scalar and to the reference.
      (define-comb 'lfb-z1-2 '(:delay 5)
        :body '(+ (list (%input 0) (%input 1)) (* 1/2 (z1 y))))
      (is equal '(:per-sample) (mapcar (lambda (r) (getf r :kind)) (nami:synthdef-regions 'lfb-z1-2)))
      (flet ((want (in)
               (let ((v (make-array frames :element-type 'double-float :initial-element 0d0)))
                 (dotimes (i frames v)
                   (setf (aref v i) (+ (aref in i) (* 0.5d0 (if (>= i 6) (aref v (- i 6)) 0d0))))))))
        (let ((want0 (want x))
              (want1 (want x2)))
          (dolist (block-size '(64 16 1))
            (let ((outs (loop for simd in '(t nil)
                              collect (am:run-synthdef 'lfb-z1-2 :frames frames :inputs (list x x2)
                                                                 :block-size block-size :simd simd))))
              (loop for o in outs
                    for simd in '(t nil)
                    do (is = 2 (length o))
                       (false (first-mismatch (first o) want0)
                              "width 2 z1 channel 0 block ~D ~:[scalar~;SIMD~]" block-size simd)
                       (false (first-mismatch (second o) want1)
                              "width 2 z1 channel 1 block ~D ~:[scalar~;SIMD~]" block-size simd))
              (false (first-mismatch (first (first outs)) (first (second outs)))
                     "channel 0 SIMD vs scalar, block ~D" block-size)
              (false (first-mismatch (second (first outs)) (second (second outs)))
                     "channel 1 SIMD vs scalar, block ~D" block-size)))))
      ;; Local feedback through a delay-n of 17.76 samples (0.37 ms at 48 kHz),
      ;; one region: v[n] = x[n] + 1/2 delay-n(y)[n], y[n] = v[n - 5], at
      ;; block sizes 64 and 1, SIMD and scalar.
      (nami::define-synthdef 'lfb-delay-n '((tm :range (0 1/1000)))
        '((out 0 (local-feedback (y :delay 5) (+ (%input 0) (* 1/2 (nami::delay-n y tm))))))
        :internal t)
      (is equal '(:per-sample) (mapcar (lambda (r) (getf r :kind)) (nami:synthdef-regions 'lfb-delay-n)))
      (let ((want (let ((ref (nami::make-delay-reference :n 1/1000 48000))
                        (v (make-array frames :element-type 'double-float :initial-element 0d0)))
                    (dotimes (i frames v)
                      (let ((d (funcall ref (list (if (>= i 5) (aref v (- i 5)) 0d0) 0.37d-3))))
                        (setf (aref v i) (+ (aref x i) (* 0.5d0 d))))))))
        (true (> (count-if-not #'zerop (map 'vector #'- want x)) 100) "the feedback path is silent")
        (dolist (block-size '(64 1))
          (dolist (simd '(t nil))
            (false (first-mismatch (first (am:run-synthdef 'lfb-delay-n :frames frames :inputs (list x)
                                                                        :args '(:tm 0.37d-3)
                                                                        :block-size block-size
                                                                        :simd simd))
                                   want)
                   "with delay-n, block ~D ~:[scalar~;SIMD~]" block-size simd))))
      ;; (y :block) built for block size 1 is the d = 1 comb.
      (define-comb 'lfb-block-1 '(:block))
      (define-comb 'lfb-comb-d1 '(:delay 1))
      (dolist (simd '(t nil))
        (let ((got (first (am:run-synthdef 'lfb-block-1 :frames frames :inputs (list x)
                                                        :block-size 1 :simd simd))))
          (false (first-mismatch got (first (am:run-synthdef 'lfb-comb-d1 :frames frames :inputs (list x)
                                                                          :block-size 1 :simd simd)))
                 ":block at block size 1 vs d = 1, ~:[scalar~;SIMD~]" simd)
          (false (first-mismatch got (comb-reference x 1)) ":block at block size 1 ~:[scalar~;SIMD~]" simd))))))
