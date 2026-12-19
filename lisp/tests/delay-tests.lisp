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
                       do (assert (= 4 nami::+synth-abi-version+ (cffi:mem-ref desc :uint32 4)) ()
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
      (define-delay 'delay-clamp kind '((tm :range (0 2))))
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
