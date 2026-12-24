(in-package #:nami-engine/measure-tests)

;;;; Typed parameters (lisp/src/compiler/params.lisp; docs/spec.md, "The
;;;; language", Parameters): the parameter syntax, DEFPARAM-TYPE and the
;;;; built-in types, conversions inlined at the parameter (block rate), the
;;;; synth ABI v3 Param_Desc each parameter becomes, the integer value of an
;;;; :int or :enum parameter inside the synth, and the client's checks of
;;;; :int, :enum and :bool values (PARAM-TYPE-ERROR).

(defun param-compile-message (params body)
  "The message of the SYNTH-COMPILE-ERROR compiling PARAMS and BODY signals,
or NIL."
  (handler-case (progn (nami::define-synthdef 'param-bad params body) nil)
    (nami:synth-compile-error (c) (nami:synth-compile-error-message c))))

(defun define-param-p1 ()
  (nami::define-synthdef 'param-p1
    '((freq :type freq) (level :type db :default -12) (n :type midinote))
    '((out 0 (* level (sin-osc freq))) (out 1 n))))

(defun define-param-kinds (&rest n-keys)
  "Defines PARAM-KINDS, with N-KEYS too for its :int parameter N."
  (nami::define-synthdef 'param-kinds
    `((n :type midinote ,@n-keys) (wave :type (:enum :sine :saw)) (gate :type bool)
      (freq :type freq))
    '((out 0 n) (out 1 wave) (out 2 gate) (out 3 freq))))

;;; The syntax, the built-in types and SYNTHDEF-PARAM-INFO

(define-test param-syntax
  (define-param-p1)
  (is equal '((:name "freq" :index 0 :kind :f64 :type nami::freq :default 440d0
               :range (20d0 20000d0) :curve :exp :units "Hz" :description nil :clamp t
               :range-form (20 (min 20000 (:nyquist 0.98d0))))
              (:name "level" :index 1 :kind :f64 :type nami::db :default -12d0
               :range (-90d0 12d0) :curve :db :units "dB" :description nil :clamp t)
              (:name "n" :index 2 :kind :int :type nami::midinote :default 60
               :range (0d0 127d0) :curve nil :units nil :description nil :clamp t))
      (nami:synthdef-param-info 'param-p1))
  ;; SYNTHDEF-PARAMS is unchanged: names and double defaults.
  (is equal '(("freq" 440d0) ("level" -12d0) ("n" 60d0)) (nami:synthdef-params 'param-p1))
  ;; The old syntax is an f64 without a range, as before.
  (nami::define-synthdef 'param-old '((freq 440)) '((out 0 freq)))
  (is equal '((:name "freq" :index 0 :kind :f64 :type nil :default 440d0 :range nil
               :curve nil :units nil :description nil))
      (nami:synthdef-param-info 'param-old))
  (is equal '((0 :param 0 "freq" 440d0) (1 :out 0 0)) (nami:synthdef-ir 'param-old))
  ;; Keys override the type's; a range alone makes an f64 with that range.
  (nami::define-synthdef 'param-keys
    '((f :type freq :range (50 5000) :units "hertz" :description "Cutoff." :curve :lin)
      (x :range (-1 1)) (y :default 3/4))
    '((out 0 (+ f x y))))
  (is equal '((:name "f" :index 0 :kind :f64 :type nami::freq :default 440d0
               :range (50d0 5000d0) :curve :lin :units "hertz" :description "Cutoff."
               :clamp t)
              (:name "x" :index 1 :kind :f64 :type nil :default 0d0 :range (-1d0 1d0)
               :curve nil :units nil :description nil :clamp t)
              (:name "y" :index 2 :kind :f64 :type nil :default 0.75d0 :range nil
               :curve nil :units nil :description nil))
      (nami:synthdef-param-info 'param-keys))
  ;; Enums and bools.
  (define-param-kinds)
  (let ((info (nami:synthdef-param-info 'param-kinds)))
    (is equal '(:name "wave" :index 1 :kind :enum :type nil :default :sine :range (0d0 1d0)
                :curve nil :units nil :description nil :members (:sine :saw))
        (second info))
    (is equal '(:name "gate" :index 2 :kind :bool :type nami::bool :default nil :range (0d0 1d0)
                :curve nil :units nil :description nil)
        (third info)))
  (is equal '(("n" 60d0) ("wave" 0d0) ("gate" 0d0) ("freq" 440d0))
      (nami:synthdef-params 'param-kinds))
  (nami::define-synthdef 'param-enum-default
    '((wave :type (:enum :sine :saw :tri) :default :tri) (on :type bool :default t))
    '((out 0 (+ wave on))))
  (is equal '(("wave" 2d0) ("on" 1d0)) (nami:synthdef-params 'param-enum-default))
  ;; Compile errors name the parameter.
  (flet ((message-has (params &rest parts)
           (let ((m (param-compile-message params '((out 0 0)))))
             (true m "no error for ~S" params)
             (dolist (p parts)
               (true (and m (search p m)) "~S: ~S does not mention ~S" params m p)))))
    (message-has '((x :type nope)) "X" "NOPE")
    (message-has '((x :typo 3)) "X" ":TYPO")
    (message-has '((w :type (:enum :sine :saw) :default :tri)) "W" ":TRI" ":SINE")
    (message-has '((x :type buffer)) "X" "plan 3c")
    (message-has '((x :type bus)) "X" "plan 3c")
    (message-has '((n :type midinote :default 60.5d0)) "N" "integer")
    (message-has '((g :type bool :default 1)) "G" "T or NIL")
    (message-has '((x :range (1 0))) "X" "range")
    (message-has '((x :type freq :curve :log)) "X" ":LOG")
    (message-has '((w :type (:enum)) ) "W" "member")
    (message-has '((w :type (:enum :a :a))) "W" ":A")
    (message-has '((x 1 2)) "X")
    (message-has '((x :type freq) (x 2)) "X" "twice")))

(define-test param-built-in-types
  (flet ((type-of-name (name) (nami:find-param-type name)))
    (is equal '(:name nami::freq :base :f64 :range (20d0 20000d0) :curve :exp :units "Hz"
                :default 440d0 :description nil :convert nil :clamp t
                :range-form (20 (min 20000 (:nyquist 0.98d0))))
        (type-of-name 'freq))
    (is equal '(:name nami::db :base :f64 :range (-90d0 12d0) :curve :db :units "dB"
                :default 0d0 :description nil :convert nami::db->amp :clamp t)
        (type-of-name 'db))
    (is equal '(:name nami::amp :base :f64 :range (0d0 1d0) :curve :lin :units nil
                :default 1d0 :description nil :convert nil :clamp t)
        (type-of-name 'amp))
    (is equal '(:name nami::pan :base :f64 :range (-1d0 1d0) :curve :lin :units nil
                :default 0d0 :description nil :convert nil :clamp t)
        (type-of-name 'pan))
    (is equal '(:name nami::midinote :base :int :range (0d0 127d0) :curve nil :units nil
                :default 60 :description nil :convert nil :clamp t)
        (type-of-name 'midinote))
    (is equal '(:name nami::ms :base :f64 :range (0d0 10000d0) :curve nil :units "ms"
                :default 10d0 :description nil :convert nil :clamp t)
        (type-of-name 'ms))
    (is equal '(:name nami::seconds :base :f64 :range (0d0 3600d0) :curve nil :units "s"
                :default 1d0 :description nil :convert nil :clamp t)
        (type-of-name 'seconds))
    (is equal '(:name nami::beats :base :f64 :range (0d0 1024d0) :curve nil :units "beats"
                :default 1d0 :description nil :convert nil :clamp t)
        (type-of-name 'beats))
    (is equal '(:name nami::bool :base :bool :range nil :curve nil :units nil
                :default nil :description nil :convert nil)
        (type-of-name 'bool))
    (is eq nil (type-of-name 'no-such-type))))

(define-test param-defparam-type
  (is eq 'param-wave (nami:defparam-type param-wave :base (:enum :sine :saw :square) :default :saw
                       :description "Oscillator shape."))
  (is equal '(:name param-wave :base (:enum :sine :saw :square) :range nil :curve nil :units nil
              :default :saw :description "Oscillator shape." :convert nil)
      (nami:find-param-type 'param-wave))
  (nami:defparam-type param-gain :range (-60 6) :curve :db :units "dB" :default -6 :convert 'db->amp)
  (is eq 'nami::db->amp (getf (nami:find-param-type 'param-gain) :convert))
  (nami:defparam-type param-gain :range (-60 6) :curve :db :units "dB" :default -6 :convert #'db->amp)
  (is eq 'nami::db->amp (getf (nami:find-param-type 'param-gain) :convert))
  (nami::define-synthdef 'param-uses-type '((w :type param-wave) (g :type param-gain)) '((out 0 (+ w g))))
  (is equal '(("w" 1d0) ("g" -6d0)) (nami:synthdef-params 'param-uses-type))
  ;; Invalid definitions are errors at once.
  (fail (nami:defparam-type param-bad :base :complex))
  (fail (nami:defparam-type param-bad :curve :log))
  (fail (nami:defparam-type param-bad :range (2 1)))
  (fail (nami:defparam-type param-bad :units 3))
  (fail (nami:defparam-type param-bad :description 'x))
  (fail (nami:defparam-type param-bad :base :int :default 1/2))
  (fail (nami:defparam-type param-bad :base :bool :default 0))
  (fail (nami:defparam-type param-bad :base (:enum :a :b) :default :c))
  (fail (nami:defparam-type param-bad :base (:enum :a :b) :range (0 1)))
  (fail (nami:defparam-type param-bad :convert 'no-such-ugen))
  (fail (nami:defparam-type param-bad :convert 'lpf)) ; three inputs
  (fail (nami:defparam-type buffer))
  (is eq nil (nami:find-param-type 'param-bad)))

;;; Conversions and integer values in the synth

(defun ugen-reference-value (ugen x)
  "The Lisp reference of the one-input UGEN at X."
  (let ((ref (getf (nami:ugen-metadata ugen) :reference)))
    (funcall (funcall ref 48000) (list x))))

(defun constant-output-p (vector value)
  (every (lambda (x) (= (f64-bits x) (f64-bits value))) vector))

(define-test param-convert
  (at::with-scratch-synthdef-cache (cache)
    (nami::define-synthdef 'param-level '((level :type db :default -12 :clamp nil)) '((out 0 level)))
    ;; The conversion node is block rate: in UPDATE, run when the parameter
    ;; changes, not per sample (no region at all).
    (let* ((ir (nami:synthdef-ir 'param-level))
           (rates (nami::loop-ir-rates (nami::lower-to-loop-ir ir))))
      ;; exp(level * c) is block rate; c = log(10) / 20 is init rate; no
      ;; node is computed per sample.
      (is eq :block (aref rates (first (find :exp ir :key #'second))))
      (is eq :block (aref rates (first (find :if ir :key #'second))))
      (loop for node in ir
            unless (eq (second node) :out)
              do (isnt eq :sample (aref rates (first node)) "~S is sample rate" node))
      (is equal '() (nami:synthdef-regions 'param-level)))
    (let ((want (ugen-reference-value 'db->amp -6d0)))
      ;; 10^(-6/20), to the last bits the reference gives.
      (true (< (abs (- want (expt 10d0 (/ -6d0 20d0)))) 1d-15))
      (true (constant-output-p
             (first (am:run-synthdef 'param-level :frames 200 :args '(:level -6)))
             want))
      (true (constant-output-p
             (first (am:run-synthdef 'param-level :frames 200 :args '(:level -6) :simd nil))
             want)))
    (true (constant-output-p (first (am:run-synthdef 'param-level :frames 64))
                             (ugen-reference-value 'db->amp -12d0)))
    ;; -90 dB and below give exactly 0; an event changes it from its offset.
    (dolist (db '(-90 -91 -1000))
      (true (constant-output-p (first (am:run-synthdef 'param-level :frames 64 :args (list :level db)))
                               0d0)))
    (let ((out (first (am:run-synthdef 'param-level :frames 128 :args '(:level 0)
                                                    :events '((100 :level -90))))))
      (true (constant-output-p (subseq out 0 100) 1d0))
      (true (constant-output-p (subseq out 100) 0d0)))))

(define-test param-db-amp-references
  ;; db->amp: 10^(x/20), and exactly 0 at -90 dB and below; amp->db its
  ;; inverse, -90 at and below db->amp's formula at -90 dB.
  (is = 0d0 (ugen-reference-value 'db->amp -90d0))
  (is = 0d0 (ugen-reference-value 'db->amp -120d0))
  (is = 1d0 (ugen-reference-value 'db->amp 0d0))
  (true (< (abs (- (ugen-reference-value 'db->amp 20d0) 10d0)) 1d-14))
  (is = -90d0 (ugen-reference-value 'amp->db 0d0))
  ;; The floor is db->amp's formula at -90 dB, before db->amp's floor to 0:
  ;; amp->db of exactly that value is exactly -90, and so is amp->db of
  ;; db->amp at -90 (0).
  (is = -90d0 (ugen-reference-value 'amp->db (exp (* -90d0 (/ (log 10d0) 20d0)))))
  (is = -90d0 (ugen-reference-value 'amp->db (ugen-reference-value 'db->amp -90d0)))
  (is = -90d0 (ugen-reference-value 'amp->db -1d0))
  (is = -90d0 (ugen-reference-value 'amp->db (* 0.999999d0 (expt 10d0 -4.5d0))))
  (true (> (ugen-reference-value 'amp->db (* 1.000001d0 (expt 10d0 -4.5d0))) -90d0))
  (true (< (abs (+ 90 (ugen-reference-value 'amp->db (* 1.000001d0 (expt 10d0 -4.5d0))))) 1d-4))
  (true (< (abs (- (ugen-reference-value 'amp->db 0.5d0) (* 20 (log 0.5d0 10)))) 1d-13))
  (true (< (abs (ugen-reference-value 'amp->db 1d0)) 1d-15))
  ;; The synth computes what the references compute.
  (at::with-scratch-synthdef-cache (cache)
    (nami::define-synthdef 'param-db-amp '((x 0d0)) '((out 0 (db->amp x)) (out 1 (amp->db x))))
    (dolist (x (list -120d0 -90d0 -89.9d0 -6d0 0d0 0.5d0 1d0 6d0 12d0 3.1622776601683795d-5 1d-6
                     (exp (* -90d0 (/ (log 10d0) 20d0)))))
      (destructuring-bind (to-amp to-db) (am:run-synthdef 'param-db-amp :frames 8 :args (list :x x))
        (true (constant-output-p to-amp (ugen-reference-value 'db->amp x)) "db->amp ~A" x)
        (true (constant-output-p to-db (ugen-reference-value 'amp->db x)) "amp->db ~A" x)))))

(define-test param-integer-values
  ;; An :int or :enum parameter is an i64 in the synth, converted from the
  ;; wire's f64 by D2: truncated toward zero, saturated, NaN 0. A bool is
  ;; the f64 as sent, held to 0 to 1 (CLAMP-BOOL-AND-ENUM). N isn't clamped, so
  ;; that values far outside its range reach the conversion (CLAMP-KINDS has a
  ;; clamped one).
  (at::with-scratch-synthdef-cache (cache)
    (define-param-kinds :clamp nil)
    ;; n and wave become i64, and f64 again at OUT.
    (is equal '(:i64 :i64 :f64 :f64) (ir-elements 'param-kinds :convert))
    (flet ((run (&rest args)
             (mapcar (lambda (v) (aref v 0))
                     (am:run-synthdef 'param-kinds :frames 4 :args args))))
      (is equal '(60d0 0d0 0d0 440d0) (run))
      (is equal '(61d0 1d0 1d0 440d0) (run :n 61 :wave 1 :gate 1))
      (is equal '(60d0 1d0 0d0 440d0) (run :n 60.9d0 :wave 1.7d0))
      (is equal '(-60d0 0d0 0d0 440d0) (run :n -60.9d0))
      ;; 200 and 200d0, outside midinote's 0 to 127, arrive alike, as 200.
      (let ((sent-int (second (nami::encode-args (nami::find-synthdef 'param-kinds) '(:n 200))))
            (sent-float (second (nami::encode-args (nami::find-synthdef 'param-kinds) '(:n 200d0)))))
        (is equal (run :n sent-int) (run :n sent-float))
        (is equal '(200d0 0d0 0d0 440d0) (run :n sent-float)))
      (is equal (list (coerce (1- (expt 2 63)) 'double-float) 0d0 0d0 440d0) (run :n 1d300))
      (is equal (list (coerce (- (expt 2 63)) 'double-float) 0d0 0d0 440d0) (run :n -1d300))
      (is equal '(0d0 0d0 0d0 440d0) (run :n (nan))))
    ;; The Param_Desc of each kind.
    (let ((source (at::emitted-source 'param-kinds)))
      (dolist (line '("{name = \"n\", default_value = f64(0h404E000000000000), min = f64(0h0000000000000000), max = f64(0h405FC00000000000), kind = abi.PARAM_INT}"
                      "{name = \"wave\", default_value = f64(0h0000000000000000), min = f64(0h0000000000000000), max = f64(0h3FF0000000000000), kind = abi.PARAM_ENUM}"
                      "{name = \"gate\", default_value = f64(0h0000000000000000), min = f64(0h0000000000000000), max = f64(0h3FF0000000000000), kind = abi.PARAM_BOOL}"
                      "{name = \"freq\", default_value = f64(0h407B800000000000), min = f64(0h4034000000000000), max = f64(0h40D3880000000000)}"))
        (true (search line source) "no ~A" line)))
    ;; The harness reads the kinds back.
    (let ((lib (am:open-synthdef-library (nami:build-synthdef 'param-kinds :block-size 64)
                                         :block-size 64)))
      (unwind-protect
           (is equal '(("n" 60d0 0d0 127d0 :int 0) ("wave" 0d0 0d0 1d0 :enum 0)
                       ("gate" 0d0 0d0 1d0 :bool 0) ("freq" 440d0 20d0 20000d0 :f64 0))
               (am:synthdef-info-params (aref (am:library-defs lib) 0)))
        (am:close-synthdef-library lib)))))

;;; Ranges that follow the sample rate (lisp/src/compiler/rate-ranges.lisp)

(defun call-with-descriptor (name function)
  "FUNCTION's value on a pointer to synthdef NAME's Synth_Desc, in its built
library (found by the descriptor's name, the hash)."
  (multiple-value-bind (path hash) (nami:build-synthdef name :block-size 64)
    (let ((handle (cffi:foreign-funcall "dlopen" :string (namestring path) :int 2 :pointer)))
      (assert (not (cffi:null-pointer-p handle)) () "dlopen ~A failed" path)
      (unwind-protect
           (let ((descriptors (cffi:foreign-funcall "dlsym" :pointer handle :string "synth_descriptors"
                                                            :pointer)))
             (cffi:with-foreign-object (count :int64)
               (let ((table (cffi:foreign-funcall-pointer descriptors () :pointer count :pointer)))
                 (loop for i below (cffi:mem-ref count :int64)
                       for desc = (cffi:mem-aref table :pointer i)
                       ;; The offsets the callers use (engine/abi/abi.odin) are
                       ;; for this ABI version.
                       do (assert (= 5 nami::+synth-abi-version+ (cffi:mem-ref desc :uint32 4)) ()
                                  "Synth_Desc ABI version ~D: update the callers' offsets."
                                  (cffi:mem-ref desc :uint32 4))
                       when (string= hash (cffi:foreign-string-to-lisp (cffi:mem-ref desc :pointer 8)))
                         return (funcall function desc)
                       finally (error "No descriptor ~A in ~A." hash path)))))
        (cffi:foreign-funcall "dlclose" :pointer handle :int)))))

(defun emitted-bounds (name sample-rate)
  "The bounds that LOAD computes for the parameters of synthdef NAME whose
ranges use the sample rate, at SAMPLE-RATE: ((index lo hi) ...), read from the
shared struct, or the IR for a constant. NAME has no delay line."
  (let* ((ir (nami:synthdef-ir name))
         (fields (nami::loop-ir-shared-fields (nami::lower-to-loop-ir ir)))
         (sr (coerce sample-rate 'double-float)))
    (call-with-descriptor
     name
     (lambda (desc)
       ;; Synth_Desc: struct_size u32, state_size at 56, then state_align,
       ;; num_params, params, num_in, num_out, num_in_ports, num_out_ports,
       ;; in_ports, out_ports, latency, shared_size at 144, load at 152.
       (assert (>= (cffi:mem-ref desc :uint32 0) 160))
       (flet ((size (offset)
                (cffi:foreign-funcall-pointer (cffi:mem-ref desc :pointer offset) () :double sr :int64)))
         (let ((state-size (size 56)) (shared-size (size 144)))
           ;; The image (a State), sample_rate, then 8 bytes a field; 64-aligned.
           (assert (= shared-size (* 64 (ceiling (+ state-size 8 (* 8 (length fields))) 64))))
           (cffi:with-foreign-objects ((memory :uint8 (+ shared-size 64)) (env :uint8 24))
             (let ((shared (cffi:make-pointer (logandc2 (+ (cffi:pointer-address memory) 63) 63))))
               (dotimes (i shared-size) (setf (cffi:mem-aref shared :uint8 i) 0))
               ;; Load_Env: struct_size u32, sample_rate f64, block_size int.
               (setf (cffi:mem-ref env :uint32 0) 24
                     (cffi:mem-ref env :double 8) sr
                     (cffi:mem-ref env :int64 16) 64)
               (cffi:foreign-funcall-pointer (cffi:mem-ref desc :pointer 152) ()
                                             :pointer shared :pointer env :void)
               (flet ((value (id)
                        (destructuring-bind (op &rest operands) (rest (nth id ir))
                          (if (eq op :const)
                              (first operands)
                              (cffi:mem-ref shared :double
                                            (+ state-size 8
                                               (* 8 (position (format nil "n~D" id) fields
                                                              :test #'string=))))))))
                 (loop for (nil op index lo hi) in ir
                       when (eq op :param-range) collect (list index (value lo) (value hi))))))))))))

(defparameter *bound-rates* '(8000 11025 22050 44100 48000 88200 96000 176400 192000 384000 4000)
  "The sample rates at which RANGE-AT is compared with the emitted code.")

(defparameter *rate-ranges*
  '((20 (min 20000 (:nyquist 0.98d0)))
    ((:nyquist 1/1000) (:nyquist 1))
    ((- (/ 480 (sample-rate))) (/ 480 (sample-rate)))
    ((max 1/3 (/ (sample-rate) 3 7) 1/7) (+ 1/10 (* 0.1d0 (sample-rate) 3) (- (sample-rate) 1/3 1)))
    ((- (/ 1 (sample-rate)) (* 0.7d0 (- (sample-rate)))) 1d6)
    ;; Empty at 10 kHz only, which no definition checks: high is then low.
    (100 (max (- (sample-rate) 9950) (- 10050 (sample-rate))))
    ;; At 45750 Hz low is 750, above the highest that high is as written.
    ((max 0 (min (- (sample-rate) 45000) (- 46500 (sample-rate)))) (min 100 (sample-rate)))))

(define-test range-at-known
  (let ((range '(20 (min 20000 (:nyquist 0.98d0)))))
    (loop for (rate hi) in '((8000 3920d0) (22050 10804.5d0) (44100 20000d0) (192000 20000d0))
          do (is equal (list 20d0 hi) (multiple-value-list (nami:range-at range rate)) "~D Hz" rate)))
  ;; A number is itself; a single float is what it prints as.
  (is equal '(-1d0 0.1d0) (multiple-value-list (nami:range-at '(-1 0.1f0) 48000)))
  ;; (:nyquist f) is (* (* f 1/2) sr), and + - * / fold left.
  (is equal (list 0d0 (* (* 0.98d0 0.5d0) 11025d0))
      (multiple-value-list (nami:range-at '(0 (:nyquist 0.98d0)) 11025)))
  (is equal (list (- (- 0.3d0 0.1d0) 0.2d0) (/ (/ 48000d0 0.3d0) 7d0))
      (multiple-value-list (nami:range-at '((- 0.3d0 0.1d0 0.2d0) (/ (sample-rate) 0.3d0 7)) 48000)))
  ;; High is low where low is above it.
  (is equal '(100d0 100d0) (multiple-value-list (nami:range-at (sixth *rate-ranges*) 10000)))
  ;; Outside 8 to 192 kHz a bound is that of the nearest rate, so within the widest.
  (is equal '(4d0 96000d0) (multiple-value-list (nami:range-at '(4 (:nyquist 1)) 384000)))
  (is equal '(4d0 4000d0) (multiple-value-list (nami:range-at '(4 (:nyquist 1)) 4000)))
  ;; The emitted bounds are these, bit for bit, and within the widest ones.
  (at::with-scratch-synthdef-cache (cache)
    (nami::define-synthdef 'range-bounds
        (loop for range in *rate-ranges*
              for i from 0
              collect (list (intern (format nil "P~D" i)) :range range))
      '((out 0 (* p0 p1 p2 p3 p4 p5 p6))))
    (let ((info (nami:synthdef-param-info 'range-bounds)))
      (dolist (rate (list* 10000 45750 *bound-rates*))
        (loop for (index lo hi) in (emitted-bounds 'range-bounds rate)
              for range in *rate-ranges*
              for i from 0
              for (widest-lo widest-hi) = (getf (nth i info) :range)
              do (is = i index)
                 (is equal (mapcar #'f64-bits (multiple-value-list (nami:range-at range rate)))
                     (list (f64-bits lo) (f64-bits hi)) "~S at ~D Hz" range rate)
                 (true (<= widest-lo lo hi widest-hi) "~S at ~D Hz: ~A ~A" range rate lo hi)))
      (is = (length *rate-ranges*) (length (emitted-bounds 'range-bounds 48000))))))

(define-test range-form-info
  (let ((form '(20 (min 20000 (:nyquist 0.98d0)))))
    (nami::define-synthdef 'range-forms `((a :range ,form) (b :type freq) (c :type freq :range (50 5000))
                                          (d :range (0 (* 2 (+ 1 1/4)))) (n :type midinote))
      '((out 0 (+ a b c d n))))
    (let ((info (nami:synthdef-param-info 'range-forms)))
      (is equal (list form form nil nil nil) (mapcar (lambda (p) (getf p :range-form)) info))
      (is equal '((20d0 20000d0) (20d0 20000d0) (50d0 5000d0) (0d0 2.5d0) (0d0 127d0))
          (mapcar (lambda (p) (getf p :range)) info)))
    ;; A ugen's inputs: the same pair.
    (is equal '((0d0 96000d0) (0 (:nyquist 1)))
        (let ((input (rest (at::ugen-input 'saw "freq"))))
          (list (getf input :range) (getf input :range-form))))
    (is equal '((0d0 1d0) nil)
        (let ((input (rest (at::ugen-input 'pulse "width"))))
          (list (getf input :range) (getf input :range-form)))))
  ;; Single floats in a bound warn, with the others, and are what they print as.
  (let ((values '()))
    (handler-bind ((nami:single-float-literal
                     (lambda (w)
                       (setf values (nami::single-float-literal-values w))
                       (muffle-warning w))))
      (nami::define-synthdef 'range-forms '((a :range (0.1f0 (* 0.7f0 (sample-rate))))) '((out 0 a))))
    (is equal '(0.1f0 0.7f0) (sort values #'<))
    (is equal (list 0.1d0 (* 0.7d0 192000)) (getf (first (nami:synthdef-param-info 'range-forms)) :range))))

(define-test range-form-errors
  (at::with-scratch-ugens (range-bad)
    (loop for (range . parts)
            in '(((20 (foo 3)) "(FOO 3)" "MIN and MAX")
                 ((20 cutoff) "CUTOFF" "no parameter")
                 ((20 (* cutoff 2)) "CUTOFF" "no parameter")
                 ((20 (:nyquist)) "(:NYQUIST)")
                 ((20 (:nyquist 1 2)) "(:NYQUIST 1 2)")
                 ((20 (sample-rate 2)) "(SAMPLE-RATE 2)")
                 ((20 (+)) "(+)")
                 ((20 (min . 3)) "(MIN . 3)")
                 ((0 (/ 1 (- (sample-rate) 44000))) "(/ 1 (- (SAMPLE-RATE) 44000))" "divide by 0" "8000" "192000")
                 ((0 (* (sample-rate) 1d300 1d300)) "overflow")
                 ;; High is too small for the synth at 44.1 kHz only.
                 ((-1 (* (- (sample-rate) 44100.00000001d0) 1d-303)) "44100.00000001d0" "underflow" "8000")
                 ;; Empty at one rate only.
                 ((3930 (min 20000 (:nyquist 0.98d0))) "8000 Hz" "3930.0" "3920.0")
                 ((0 (- 100000 (sample-rate))) "176400 Hz")
                 ((9 (* 2 4)) "lo <= hi"))
          for message = (param-compile-message `((x 0) (f :range ,range)) '((out 0 f)))
          for ugen-message = (handler-case (progn (nami::register-ugen 'range-bad `((f :range ,range)) '(f)) nil)
                               (error (e) (princ-to-string e)))
          do (true (and message (search "Parameter F" message)) "~S: ~A" range message)
             (true (and ugen-message (search "defugen RANGE-BAD: input F" ugen-message))
                   "~S: ~A" range ugen-message)
             (dolist (part parts)
               (true (search part (or message "")) "~S: ~A" range message)
               (true (search part (or ugen-message "")) "~S: ~A" range ugen-message))))
  ;; Each of the rates checked: a range empty near it alone.
  (dolist (rate '(8000 44100 48000 88200 96000 176400 192000))
    (let ((message (param-compile-message
                    `((f :range (1 (max (- (sample-rate) ,rate) (- ,rate (sample-rate)))))) '((out 0 f)))))
      (true (search (format nil "is empty at ~D Hz" rate) (or message "")) "~D Hz: ~A" rate message)))
  ;; An :int's bounds are integers.
  (dolist (range '((0 (:nyquist 1)) (0 (* 2 3))))
    (true (search "integers" (or (param-compile-message `((n :type :int :range ,range)) '((out 0 n))) ""))))
  (fail (nami:defparam-type range-bad :base :int :range (0 (:nyquist 1))))
  (fail (nami:defparam-type range-bad :range (20 (foo 1))))
  (fail (nami:range-at '(20 (foo 1)) 48000))
  ;; Too small at 10 kHz only, where the synth takes it for 0.
  (let ((message (param-compile-message '((f :range (0 (* (max 0 (- (sample-rate) 9999.99d0)) 1d-306))))
                                        '((out 0 f)))))
    (is eq nil message))
  (true (search "underflows at 10000.0 Hz"
                (handler-case (princ-to-string
                               (nami:range-at '(0 (* (max 0 (- (sample-rate) 9999.99d0)) 1d-306)) 10000))
                  (error (e) (princ-to-string e)))))
  (is eq nil (nami:find-param-type 'range-bad)))

(define-test ugen-default-in-range
  ;; DEFUGEN refuses a default outside the input's own range at every supported
  ;; rate, naming both.
  (flet ((message (input)
           (unwind-protect
                (handler-case (progn (nami::register-ugen 'default-bad (list input) '(f)) nil)
                  (error (e) (princ-to-string e)))
             (remhash "DEFAULT-BAD" nami::*ugens*))))
    (loop for (input text)
            in '(((f :range (0 1/2) :default 1)
                  "defugen DEFAULT-BAD: input F has default 1, outside its range (0 1/2).")
                 ((f :range (0 1) :default -1d-9)
                  "defugen DEFAULT-BAD: input F has default -1.0d-9, outside its range (0 1).")
                 ((f :range (1 (:nyquist 1/2)) :default 48001)
                  "defugen DEFAULT-BAD: input F has default 48001, outside its range (1 (:NYQUIST 1/2)) at every supported sample rate.")
                 ((f :range ((/ (sample-rate) 1000) 1000) :default 7)
                  "defugen DEFAULT-BAD: input F has default 7, outside its range ((/ (SAMPLE-RATE) 1000) 1000) at every supported sample rate."))
          do (is equal text (message input)))
    ;; Inside at one rate is enough, whichever it is.
    (dolist (rate '(8000 44100 48000 88200 96000 176400 192000))
      (is eq nil (message `(f :range ((max (- (sample-rate) ,rate) (- ,rate (sample-rate))) 1000000) :default 0))))
    ;; A default equal to a bound, as a double, is in the range; so is any
    ;; value of an input without a range, and 0 is not taken for a default that
    ;; is not declared.
    (dolist (input '((f :range (0 1/3) :default 1/3) (f :range (-1 0) :default -1)
                     (f :range (1 (:nyquist 1/2)) :default 48000) (f :range (0 1) :default -0d0)
                     (f :range (0 0.1f0) :default 0.1d0)
                     (f :default 1d300) (f :range (5 10)) (f :range ((/ (sample-rate) 1000) 1000))))
      (is eq nil (message input) "~S" input))))

(define-test no-recompile
  ;; One hash and one library, whose bounds are right at each rate.
  (at::with-scratch-synthdef-cache (cache)
    (nami::define-synthdef 'range-once '((f :type freq)) '((out 0 (sin-osc f))))
    (let ((hash (nami:synthdef-hash 'range-once 64))
          (path (nami:build-synthdef 'range-once :block-size 64))
          (builds (getf (nami:build-statistics) :builds)))
      (loop for (rate hi) in '((22050 10804.5d0) (96000 20000d0))
            do (is equal (list (list 0 20d0 hi)) (emitted-bounds 'range-once rate))
               (am:run-synthdef 'range-once :frames 64 :sample-rate rate))
      (is string= hash (nami:synthdef-hash 'range-once 64))
      (is equal path (nami:build-synthdef 'range-once :block-size 64))
      (is = builds (getf (nami:build-statistics) :builds)))))

(define-test range-form-propagation
  ;; A type whose bounds change only as they are written is a changed type.
  (nami:defparam-type range-prop :range (20 (:nyquist 1)))
  (unwind-protect
       (progn
         (nami::define-synthdef 'range-prop-synth '((f :type range-prop)) '((out 0 f)))
         (nami:defparam-type range-prop :range (20 (max 96000 (:nyquist 1/2))))
         (is equal '(20 (max 96000 (:nyquist 1/2)))
             (getf (first (nami:synthdef-param-info 'range-prop-synth)) :range-form)))
    (remhash "RANGE-PROP" nami::*param-types*)
    (remhash 'range-prop-synth nami::*synthdefs*)))

;;; Clamping (docs/spec.md, "Clamping"): a parameter with a range is held in it
;;; where its value enters the synth, at the start and at each change.

(defparameter *inf* sb-ext:double-float-positive-infinity)

(defun bits-list (values) (mapcar #'f64-bits values))

(defun start-and-event-values (name param sent before &key more-args (sample-rate 48000))
  "What synthdef NAME puts out when PARAM is SENT at its start, and when it is
BEFORE from sample 10 and SENT from sample 37, in the middle of a block:
(values started before-it after-it), a value per output channel each."
  (flet ((run (args events sample)
           (mapcar (lambda (out) (aref out sample))
                   (am:run-synthdef name :frames 64 :sample-rate sample-rate
                                         :args (append args more-args) :events events))))
    (let ((events (list (list 10 param before) (list 37 param sent))))
      (values (run (list param sent) '() 0) (run '() events 36) (run '() events 63)))))

;;; A default outside its range at some rates only (spec, "Clamping")

(defmacro with-default-warnings ((warnings) form &body body)
  "Runs BODY with WARNINGS bound to what each DEFAULT-CLAMPED warning of FORM
names, (synthdef ugen parameter rate default value) in order, and the values of
FORM as the variable RESULT."
  `(let* ((,warnings '())
          (result (handler-bind
                      ((nami:default-clamped
                         (lambda (c)
                           (push (list (nami:default-clamped-synthdef c) (nami:default-clamped-ugen c)
                                       (nami:default-clamped-parameter c)
                                       (nami:default-clamped-sample-rate c)
                                       (nami:default-clamped-default c) (nami:default-clamped-value c))
                                 ,warnings)
                           (muffle-warning c))))
                    ,form)))
     (setf ,warnings (nreverse ,warnings))
     ,@body))

(defun outputs-at-start (name rate &rest args)
  "The first sample of each output of the synthdef NAME at RATE."
  (mapcar (lambda (out) (aref out 0)) (am:run-synthdef name :frames 1 :sample-rate rate :args args)))

(define-test ugen-default-held
  (at::with-scratch-synthdef-cache (cache)
    (unwind-protect
         (progn
           (nami:defugen held-tone (x (f :range (20 (:nyquist 98/100)) :default 5000)) (+ x f))
           (nami:defugen held-outer (x) (* 2 (held-tone x)))
           (nami:defugen held-block (x (f :range (20 (:nyquist 98/100)) :default 5000)) (+ x (* 2 f)))
           (nami:defugen held-never (x (f :range (20 (:nyquist 98/100)) :default 3920)) (+ x f))
           ;; Always outside: an error.
           (fail (eval '(nami:defugen held-bad (x (f :range (20 (:nyquist 98/100)) :default 100000)) (+ x f))))
           (nami::define-synthdef 'held-synth '((a 0))
             '((out 0 (list (held-tone a) (held-tone (+ a 1)) (held-outer a) (held-never a)))))
           (nami::define-synthdef 'held-inside '((a 0))
             '((out 0 (list (held-tone a 100) (held-never a)))))
           (nami::define-synthdef 'held-nested '((a 0)) '((out 0 (held-outer a))))
           (nami-engine/contract-tests::prebuild-synthdefs '(held-synth held-inside held-nested) :block-size 64)
           ;; Two calls and one in another ugen: one warning, and all are held.
           (with-default-warnings (warnings) (outputs-at-start 'held-synth 8000)
             (is equal '(3920d0 3921d0 7840d0 3920d0) result)
             (is equal '((held-synth held-tone f 8000 5000d0 3920d0)) warnings))
           (with-default-warnings (warnings) (outputs-at-start 'held-synth 48000)
             (is equal '(5000d0 5001d0 10000d0 3920d0) result)
             (is equal '() warnings))
           (with-default-warnings (warnings) (outputs-at-start 'held-nested 8000)
             (is equal '(7840d0) result)
             (is equal '((held-nested held-tone f 8000 5000d0 3920d0)) warnings))
           ;; None when the call gives the input, or the default is inside at
           ;; every rate; and no code for it.
           (with-default-warnings (warnings) (outputs-at-start 'held-inside 8000)
             (is equal '(100d0 3920d0) result)
             (is equal '() warnings))
           (false (search "sample_rate" (string-downcase (prin1-to-string (nami::synthdef-ir (nami::find-synthdef 'held-inside))))))
           ;; The test wrapper gives what the call gets.
           (loop for (rate want) in '((8000 3920d0) (48000 5000d0))
                 do (with-default-warnings (warnings)
                        (am:ugen-output '(held-tone) 1 :sample-rate rate :inputs (list (am:dc 1 0)))
                      (is equalp (vector want) result)
                      (is = (if (= rate 8000) 1 0) (length warnings))
                      (is eq 'held-tone (if warnings (second (first warnings)) 'held-tone))))
           ;; Its parameter still takes any value, the declared default included,
           ;; and its block values follow.
           (with-default-warnings (warnings)
               (loop for f in '(5000 1d9)
                     collect (aref (am:ugen-output `(held-block :f ,f) 1 :sample-rate 8000 :inputs (list (am:dc 1 0)))
                                   0))
             (is equal '(10000d0 2d9) result)))
      (dolist (u '("HELD-TONE" "HELD-OUTER" "HELD-BLOCK" "HELD-NEVER" "HELD-BAD"))
        (remhash u nami::*ugens*)))))

(define-test param-default-in-range
  ;; Always outside: an error, :CLAMP NIL or not.
  (loop for (param text)
          in '(((f :range (20 (:nyquist 98/100)) :default 100000)
                "Parameter F: the default 100000.0 is outside its range (20 (:NYQUIST 49/50)) at every supported sample rate.")
               ((f :range (0 1) :default 5) "Parameter F: the default 5.0 is outside its range (0.0 1.0).")
               ((f :range (0 1) :default 5 :clamp nil)
                "Parameter F: the default 5.0 is outside its range (0.0 1.0).")
               ((f :type :int :range (0 7) :default 9) "Parameter F: the default 9 is outside its range (0.0 7.0).")
               ((f :type freq :range (0 10))
                "Parameter F: the default 440.0 of its type FREQ is outside its range (0.0 10.0); give it a :DEFAULT."))
        do (is equal text (param-compile-message (list param) '((out 0 0)))))
  (fail (nami:defparam-type held-bad-type :range (0 1) :default 5))
  (is eq nil (nami:find-param-type 'held-bad-type)))

(define-test param-default-held
  (at::with-scratch-synthdef-cache (cache)
    ;; F is outside at 8 kHz only, IN nowhere, RAW is passed as declared, and
    ;; nobody wrote LOW's and FREE's default, 0.
    (nami::define-synthdef 'param-held
        '((f :type freq :default 5000) (in :type freq :default 3920)
          (raw :type freq :default 5000 :clamp nil)
          (low :range ((/ (sample-rate) 1000) 1000))
          (free :range ((/ (sample-rate) 1000) 1000) :clamp nil))
      '((out 0 (list f (* 2 f) in raw low free (* 2 free)))))
    (is equal '(5000d0 3920d0 5000d0 8d0 8d0)
        (mapcar (lambda (p) (getf p :default)) (nami:synthdef-param-info 'param-held)))
    (nami-engine/contract-tests::prebuild-synthdefs '(param-held) :block-size 64)
    (with-default-warnings (warnings) (outputs-at-start 'param-held 8000)
      (is equal '(3920d0 7840d0 3920d0 5000d0 8d0 8d0 16d0) result)
      (is equal '((param-held nil f 8000 5000d0 3920d0)) warnings))
    (with-default-warnings (warnings) (outputs-at-start 'param-held 48000)
      (is equal '(5000d0 10000d0 3920d0 5000d0 48d0 48d0 96d0) result)
      (is equal '() warnings))
    ;; FREE takes any value, the one its default had before it was held included.
    (dolist (sent '(8d0 1d9 -3d0))
      (is equal (list sent (* 2 sent)) (nthcdr 5 (outputs-at-start 'param-held 48000 :free sent))))
    ;; So too in a synthdef where nothing is clamped, with an array or without.
    (let ((free '(free :range ((/ (sample-rate) 1000) 1000) :clamp nil)))
      (nami::define-synthdef 'free-alone (list free) '((out 0 (* 2 free))))
      (nami::define-synthdef 'free-beside-array (list free '(xs :type (array :max 2))) '((out 0 (* 2 free)))))
    (nami-engine/contract-tests::prebuild-synthdefs '(free-alone free-beside-array) :block-size 64)
    (dolist (name '(free-alone free-beside-array))
      (is equal '(96d0) (outputs-at-start name 48000))
      (is equal '(16d0) (outputs-at-start name 48000 :free 8)))))

;; A parameter with no default takes its type's, declared or not; one the type
;; doesn't declare is held in the parameter's own range, and is never an error.
(define-test type-default-overridden-range
  (at::with-scratch-synthdef-cache (cache)
    (nami:defparam-type held-undeclared :range (10 20))
    (nami:defparam-type held-undeclared-int :base :int :range (10 20))
    (nami:defparam-type held-undeclared-raw :range (10 20) :clamp nil)
    (unwind-protect
         (progn
           (loop for (param want)
                   in '(((x :type held-undeclared) 10d0)
                        ((x :type held-undeclared :range (0 30)) 10d0)
                        ((x :type held-undeclared :range (0 5)) 5d0)
                        ((x :type held-undeclared :range (15 30)) 15d0)
                        ((x :type held-undeclared :range (0 5) :clamp nil) 5d0)
                        ((x :type held-undeclared-int :range (0 30)) 10)
                        ((x :type held-undeclared-int :range (0 5)) 5)
                        ((x :type held-undeclared-raw :range (0 30)) 10d0)
                        ((x :type held-undeclared :range (0 30) :default 3) 3d0))
                 do (nami::define-synthdef 'type-default (list param) '((out 0 x)))
                    (is eql want (getf (first (nami:synthdef-param-info 'type-default)) :default) "~S" param)
                    (is = want (second (first (nami:synthdef-params 'type-default))) "~S" param))
           ;; A range that follows the rate and leaves 10 out at some rates.
           (nami::define-synthdef 'type-default-rate
               '((x :type held-undeclared :range ((/ (sample-rate) 1000) 1000))
                 (y :type held-undeclared-raw :range ((/ (sample-rate) 1000) 1000)))
             '((out 0 (list x y))))
           (loop for (rate want) in '((8000 10d0) (48000 48d0))
                 do (with-default-warnings (warnings) (outputs-at-start 'type-default-rate rate)
                      (is equal (list want want) result)
                      (is equal '() warnings))))
      (dolist (type '("HELD-UNDECLARED" "HELD-UNDECLARED-INT" "HELD-UNDECLARED-RAW"))
        (remhash type nami::*param-types*)))))

(define-test range-bounds-finite
  ;; An infinite or NaN bound is refused, by a message naming whose it is.
  (flet ((error-text (thunk)
           (handler-case (progn (funcall thunk) nil) (error (e) (princ-to-string e)))))
    (dolist (bad (list *inf* (- *inf*) (nan) sb-ext:single-float-positive-infinity))
      (dolist (range (list (list 0 bad) (list bad 0) (list bad bad) (list '(/ (sample-rate) 9) bad)
                           (list 0 `(* 2 ,bad))))
        (loop for (text . parts)
                in (list (list (param-compile-message `((x :range ,range)) '((out 0 0)))
                               "Parameter X" "range")
                         (list (error-text (lambda ()
                                             (nami::register-param-type 'range-bad :range range)))
                               "defparam-type RANGE-BAD" "range")
                         (list (error-text (lambda ()
                                             (nami::register-ugen 'range-bad `((f :range ,range)) '(f))))
                               "defugen RANGE-BAD" "input F" "range"))
              do (dolist (part (if (consp (second range)) parts (cons "finite" parts)))
                   (true (search part (or text "")) "~S: ~A" range text)))))
    (is eq nil (nami:find-param-type 'range-bad))
    (false (nami::find-ugen 'range-bad))
    ;; So is a default that is one, in any range.
    (dolist (bad (list (nan) *inf*))
      (dolist (range '((0 1) (0 (sample-rate))))
        (loop for (text part)
                in (list (list (param-compile-message `((x :range ,range :default ,bad)) '((out 0 0)))
                               "Parameter X")
                         (list (error-text (lambda ()
                                             (nami::register-ugen
                                              'range-bad `((f :range ,range :default ,bad)) '(f))))
                               "input F"))
              do (true (and text (search part text) (search "outside its range" text)) "~A" text))))))

;; Two synthdefs with one hash: the warning names the one that was opened by
;; name, and none when the library was opened by its path.
(define-test default-warning-shared-hash
  (at::with-scratch-synthdef-cache (cache)
    (let ((body '((out 0 (* 2 f)))) (rate-range '((/ (sample-rate) 1000) 1000)))
      (nami::define-synthdef 'shared-aa '((f :type freq :default 5000)) body)
      (nami::define-synthdef 'shared-bb '((f :type freq :default 5000)) body)
      ;; The undeclared default is 8, 0 held in the range.
      (nami::define-synthdef 'shared-declared `((f :range ,rate-range :default 8)) body)
      (nami::define-synthdef 'shared-undeclared `((f :range ,rate-range)) body)
      (flet ((opened (name rate)
               (multiple-value-bind (path hash) (nami:build-synthdef name :block-size 64)
                 (with-default-warnings (warnings)
                     (am:close-synthdef-library
                      (am:open-synthdef-library path :sample-rate rate :block-size 64 :hash hash))
                   (mapcar (lambda (w) (list (first w) (sixth w))) warnings))))
             (run (name rate)
               (with-default-warnings (warnings) (outputs-at-start name rate)
                 (mapcar (lambda (w) (list (first w) (sixth w))) warnings))))
        (is equal '((shared-aa 3920d0)) (opened 'shared-aa 8000))
        (is string= (nami:synthdef-hash 'shared-aa 64) (nami:synthdef-hash 'shared-bb 64))
        (dolist (name '(shared-aa shared-bb))
          (is equal '((nil 3920d0)) (opened name 8000))
          (is equal (list (list name 3920d0)) (run name 8000)))
        (is string= (nami:synthdef-hash 'shared-declared 64) (nami:synthdef-hash 'shared-undeclared 64))
        (is equal '((shared-declared 48d0)) (run 'shared-declared 48000))
        (is equal '() (run 'shared-undeclared 48000))
        ;; Only one of the two has a declared default to warn of.
        (is equal '() (opened 'shared-undeclared 48000))))
    (is equal (concatenate 'string "One of several synthdefs with the same library: the default of "
                           "parameter F, 5000.0, is outside its range at 8000 Hz; 3920.0 is used.")
        (let ((*package* (find-package '#:nami-engine/measure-tests)))
          (princ-to-string (make-condition 'nami:default-clamped
                                           :synthdef nil :parameter 'f :sample-rate 8000
                                           :default 5000d0 :value 3920d0))))))

(defvar *closed* 0 "Calls of the harness's ah_close, in CALL-COUNTING-CLOSES.")
(defvar *ah-close* nil "The harness's ah_close.")

(cffi:defcallback counting-close :void ((library :pointer))
  (incf *closed*)
  (cffi:foreign-funcall-pointer *ah-close* () :pointer library :void))

(defun call-counting-closes (thunk)
  "How many libraries the harness closes while THUNK runs."
  (am:now-ns)                           ; loads the harness
  (let* ((symbols nami-engine/measure::*harness-symbols*)
         (*ah-close* (gethash "ah_close" symbols))
         (*closed* 0))
    (unwind-protect (progn (setf (gethash "ah_close" symbols) (cffi:callback counting-close))
                           (funcall thunk)
                           *closed*)
      (setf (gethash "ah_close" symbols) *ah-close*))))

(define-test open-warns-last
  (at::with-scratch-synthdef-cache (cache)
    (nami::define-synthdef 'opened-one '((f :type freq :default 5000)) '((out 0 f)))
    (nami::define-synthdef 'opened-other '((f :type freq :default 5000)) '((out 0 (* 3 f))))
    (let ((path (nami:build-synthdef 'opened-one :block-size 64))
          (other (nami:synthdef-hash 'opened-other 64)))
      ;; The library doesn't hold the other synthdef: an error, and no warning.
      (is = 1 (call-counting-closes
               (lambda ()
                 (with-default-warnings (warnings)
                     (handler-case (am:open-synthdef-library path :sample-rate 8000 :block-size 64 :hash other)
                       (am:harness-error () :refused))
                   (is eq :refused result)
                   (is equal '() warnings)))))
      ;; Leaving from the warning closes the library.
      (is = 1 (call-counting-closes
               (lambda ()
                 (is eq :left (handler-case (am:open-synthdef-library path :sample-rate 8000 :block-size 64)
                                (nami:default-clamped () :left))))))
      ;; One that opens stays open.
      (let ((library nil))
        (is = 0 (call-counting-closes
                 (lambda ()
                   (with-default-warnings (warnings)
                       (setf library (am:open-synthdef-library path :sample-rate 8000 :block-size 64))
                     (is = 1 (length warnings))
                     (true result)))))
        (am:close-synthdef-library library)))))

(define-test opens-libraries-of-other-sessions
  ;; A library can hold synthdefs that this Lisp never hashed: built by another
  ;; process, or in a batch that an earlier session left in the cache. It opens
  ;; and runs, with warnings only for those it knows.
  (at::with-scratch-synthdef-cache (cache)
    (nami::define-synthdef 'elsewhere-one '((f :type freq :default 5000)) '((out 0 f)))
    (nami::define-synthdef 'elsewhere-two '((f :type freq :default 5000)) '((out 0 (* 3 f))))
    (let ((hash (nami:synthdef-hash 'elsewhere-two 64))
          (path (first (first (nami:build-synthdefs '(elsewhere-one elsewhere-two) :block-size 64))))
          (nami::*default-checks* (make-hash-table :test 'equal :synchronized t)))
      (flet ((opens (warned &rest args)
               (with-default-warnings (warnings)
                   (apply #'am:open-synthdef-library path :sample-rate 8000 :block-size 64 args)
                 (is = 2 (length (am:library-defs result)))
                 (is = 11760 (aref (first (am:run-synthdef
                                           result :frames 1
                                                  :def (position hash (am:library-defs result)
                                                                 :key #'am:synthdef-info-name :test #'string=)))
                                   0))
                 (am:close-synthdef-library result)
                 (is equal warned (mapcar #'first warnings)))))
        (opens '())
        (opens '() :hash hash)
        (opens '() :hash hash :name 'elsewhere-two)
        ;; This session hashes one of the two.
        (is equal hash (nami:synthdef-hash 'elsewhere-two 64))
        (opens '(elsewhere-two))))))

(define-test default-held-in-engine
  ;; The client warns when it loads the synthdef, once, at the engine's rate.
  (at::with-scratch-synthdef-cache (cache)
    (nami:defugen held-client (x (f :range (20 (:nyquist 98/100)) :default 5000)) (* x f))
    (nami::define-synthdef 'engine-held '((a 1/10000) (g :type freq :default 5000))
      '((out 0 (* 1/2 (+ (held-client a) (* a g))))))
    (let ((wav (at::scratch-wav "engine-held")))
      (unwind-protect
           (loop for (rate value count) in '((8000 0.392d0 2) (48000 0.5d0 0))
                 do (with-default-warnings (warnings)
                        (nami:render-offline
                         (lambda ()
                           (nami:play 'engine-held :at (nami:samples 0))
                           (nami:play 'engine-held :at (nami:samples 64)))
                         wav :duration (nami:samples 128) :sample-rate rate :block-size 64 :format :f64)
                      (is = count (length warnings))
                      (true (every (lambda (w) (equal '(8000d0 5000d0 3920d0) (nthcdr 3 w))) warnings))
                      (let ((out (first (at::read-wav wav))))
                        (is = value (aref out 0))
                        (is = (* 2 value) (aref out 64)))))
        (remhash "HELD-CLIENT" nami::*ugens*)
        (uiop:delete-file-if-exists wav)))))

(define-test clamp-special-values
  ;; X as it is, as a block value, and, for the sign of a zero, which a bus
  ;; drops, 1/X and 1/Z. The second synthdef has an array too, whose START and
  ;; events have code of their own.
  (at::with-scratch-synthdef-cache (cache)
    (let ((body '((out 0 (list x (* 2 x) (/ 1 x) (/ 1 z))))))
      (nami::define-synthdef 'clamp-scalars
          '((x :range (-1 2) :default 1/2) (z :range (0 1) :default 1)) body)
      (nami::define-synthdef 'clamp-beside-array
          '((x :range (-1 2) :default 1/2) (z :range (0 1) :default 1) (xs :type (array :max 3))) body))
    (nami-engine/contract-tests::prebuild-synthdefs '(clamp-scalars clamp-beside-array) :block-size 64)
    (dolist (name '(clamp-scalars clamp-beside-array))
      (loop for (sent want) in (list (list *inf* 2d0) (list (- *inf*) -1d0) (list 1d300 2d0) (list -1d300 -1d0)
                                     (list 2.0000000000000004d0 2d0) (list -1.0000000000000002d0 -1d0)
                                     ;; Within it, the ends included, bit for bit.
                                     '(2d0 2d0) '(-1d0 -1d0) '(1.9999999999999998d0 1.9999999999999998d0)
                                     '(0.1d0 0.1d0) '(0d0 0d0))
            do (multiple-value-bind (started before after) (start-and-event-values name :x sent 1.25d0)
                 (is equal (bits-list (list want (* 2 want))) (bits-list (subseq started 0 2)) "~A at the start" sent)
                 (is equal '(1.25d0 2.5d0) (subseq before 0 2))
                 (is equal (bits-list (list want (* 2 want))) (bits-list (subseq after 0 2)) "~A, an event" sent)))
      ;; NaN changes nothing: the default stays at the start, and an event
      ;; leaves the value the parameter has.
      (multiple-value-bind (started before after) (start-and-event-values name :x (nan) 1.25d0)
        (is equal '(0.5d0 1d0 2d0 1d0) started)
        (is equal '(1.25d0 2.5d0 0.8d0 1d0) before)
        (is equal '(1.25d0 2.5d0 0.8d0 1d0) after))
      ;; -0 stays -0, within X's range and as Z's low bound, 0; a value below
      ;; that is the bound, 0.
      (loop for (param output sent want) in (list (list :x 2 -0d0 (- *inf*)) (list :z 3 -0d0 (- *inf*))
                                                  (list :z 3 0d0 *inf*) (list :z 3 -1d0 *inf*))
            do (multiple-value-bind (started before after) (start-and-event-values name param sent 1/2)
                 (is equal (list want 2d0 want)
                     (mapcar (lambda (values) (nth output values)) (list started before after))
                     "~A to ~A" sent param))))))

(define-test clamp-before-convert
  (at::with-scratch-synthdef-cache (cache)
    (nami::define-synthdef 'clamp-level '((level :type db)) '((out 0 level)))
    (multiple-value-bind (started before after) (start-and-event-values 'clamp-level :level 60 -6)
      (let ((top (ugen-reference-value 'db->amp 12d0)))
        (is equal (list (list top) (list (ugen-reference-value 'db->amp -6d0)) (list top))
            (list started before after))))))

(define-test clamp-kinds
  (at::with-scratch-synthdef-cache (cache)
    ;; N as the i64 the body reads, so that no fraction or large value is
    ;; converted first.
    (nami::define-synthdef 'clamp-kinds
        '((n :type :int :range (0 7) :default 7) (m :type midinote :range (-5 -2) :default -2) (x :range (0 1))
          (y 5) (w :type (:enum :a :b :c) :default :b))
      '((out 0 (list (ash n 1) m x y w))))
    (let ((info (nami:synthdef-param-info 'clamp-kinds)))
      (is equal '(7 -2 0d0 5d0 :b) (mapcar (lambda (p) (getf p :default)) info))
      (is equal '(t t t) (mapcar (lambda (p) (getf p :clamp)) (subseq info 0 3)))
      (is eq nil (some (lambda (p) (get-properties p '(:clamp))) (nthcdr 3 info))))
    (is equal '(("n" 7d0) ("m" -2d0) ("x" 0d0) ("y" 5d0) ("w" 1d0)) (nami:synthdef-params 'clamp-kinds))
    (is equal '(14d0 -2d0 0d0 5d0 1d0)
        (mapcar (lambda (out) (aref out 0)) (am:run-synthdef 'clamp-kinds :frames 1)))
    (loop for (sent want) in (list '(9 7) '(-3 0) '(7 7) '(0 0) '(6.9d0 6) '(7.5d0 7) '(-0.5d0 0)
                                   (list 1d300 7) (list (- *inf*) 0))
          do (multiple-value-bind (started before after) (start-and-event-values 'clamp-kinds :n sent 3)
               (is equal (list (* 2d0 want) 6d0 (* 2d0 want)) (mapcar #'first (list started before after))
                   "~A" sent)))
    (multiple-value-bind (started before after) (start-and-event-values 'clamp-kinds :n (nan) 3)
      (is equal '(14d0 6d0 6d0) (mapcar #'first (list started before after))))
    ;; Without a range there is nothing to hold a value to.
    (is equal (list *inf* *inf*)
        (multiple-value-bind (started before after) (start-and-event-values 'clamp-kinds :y *inf* 3)
          (declare (ignore before))
          (list (fourth started) (fourth after))))))

;; A :bool or :enum is always clamped, to 0 to 1 or its members' indices. PLAY and
;; SET-PARAM send nothing else, so the raw values come from the harness.
(define-test clamp-bool-and-enum
  (at::with-scratch-synthdef-cache (cache)
    (let ((params '((w :type (:enum :a :b) :default :b) (g :type bool :default t) (w3 :type (:enum :a :b :c))))
          (body '((out 0 (list w g (* 2 g) w3)))))
      (nami::define-synthdef 'clamp-choices params body)
      (nami::define-synthdef 'clamp-choices-array (append params '((xs :type (array :max 3)))) body)
      (nami::define-synthdef 'clamp-no-choices '((x 1) (n :type :int)) '((out 0 (list x n)))))
    (nami-engine/contract-tests::prebuild-synthdefs '(clamp-choices clamp-choices-array) :block-size 64)
    (dolist (name '(clamp-choices clamp-choices-array))
      (is eq nil (some (lambda (p) (get-properties p '(:clamp))) (nami:synthdef-param-info name)))
      (with-default-warnings (warnings)
          (loop for (param output before-it . cases)
                  in (list (list :w 0 0 '(7 1d0) '(2 1d0) '(-1 0d0) '(1 1d0) '(0 0d0) (list *inf* 1d0)
                                 (list (- *inf*) 0d0) (list (nan) 1d0 0d0))
                           (list :g 1 0 '(2 1d0) '(-1 0d0) '(1 1d0) '(0 0d0) (list *inf* 1d0)
                                 (list (- *inf*) 0d0) (list (nan) 1d0 0d0))
                           (list :w3 3 1 '(7 2d0) '(2 2d0) '(1 1d0) '(-3 0d0) (list (nan) 0d0 1d0)))
                do (loop for (sent want after-want) in cases
                         do (multiple-value-bind (started before after)
                                (start-and-event-values name param sent before-it)
                              (is equal (list want (float before-it 1d0) (or after-want want))
                                  (mapcar (lambda (values) (nth output values)) (list started before after))
                                  "~A to ~A of ~A" sent param name)
                              (is = (* 2 (second started)) (third started)))))
        (is equal '() warnings)))
    ;; A synthdef with nothing to clamp has no code for it.
    (true (search "clamp_param" (at::emitted-source 'clamp-choices)))
    (false (search "clamp_param" (at::emitted-source 'clamp-no-choices)))))

(define-test clamp-off
  (at::with-scratch-synthdef-cache (cache)
    (nami:defparam-type clamp-raw :range (0 1) :default 1 :clamp nil)
    (nami:defparam-type clamp-held :range (0 1) :default 1)
    (unwind-protect
         (let ((body '((out 0 (list x (* 2 x))))))
           (is equal '(nil t) (loop for name in '(clamp-raw clamp-held)
                                    collect (getf (nami:find-param-type name) :clamp :none)))
           ;; The key on the parameter, on its type, and the type's overridden.
           (loop for (name param clamped) in '((clamp-off-1 (x :range (0 1) :default 1 :clamp nil) nil)
                                               (clamp-off-2 (x :type clamp-raw) nil)
                                               (clamp-off-3 (x :type clamp-held :clamp nil) nil)
                                               (clamp-off-4 (x :type clamp-raw :range (0 2)) nil)
                                               (clamp-on-1 (x :type clamp-raw :clamp t) t)
                                               (clamp-on-2 (x :type clamp-held) t))
                 do (nami::define-synthdef name (list param) body)
                    (is eq clamped (getf (first (nami:synthdef-param-info name)) :clamp :none) "~S" param))
           (nami-engine/contract-tests::prebuild-synthdefs
            '(clamp-off-1 clamp-off-2 clamp-off-3 clamp-off-4 clamp-on-1 clamp-on-2) :block-size 64)
           (dolist (name '(clamp-off-1 clamp-off-2 clamp-off-3 clamp-off-4))
             (is equal '(1d0 2d0) (mapcar (lambda (out) (aref out 0)) (am:run-synthdef name :frames 1)))
             (dolist (sent (list 1.5d0 -7d0 1d300 *inf* (- *inf*) (nan)))
               (multiple-value-bind (started before after) (start-and-event-values name :x sent 3)
                 (is equal (bits-list (list sent 3d0 sent)) (bits-list (mapcar #'first (list started before after)))
                     "~A to ~A" sent name))))
           (dolist (name '(clamp-on-1 clamp-on-2))
             (multiple-value-bind (started before after) (start-and-event-values name :x 1.5d0 -7)
               (is equal '((1d0 2d0) (0d0 0d0) (1d0 2d0)) (list started before after)))))
      (remhash "CLAMP-RAW" nami::*param-types*)
      (remhash "CLAMP-HELD" nami::*param-types*))))

(define-test clamp-errors
  (loop for (param . parts)
          in '(((x :clamp nil) "Parameter X" "no range" ":CLAMP")
               ((x :default 1 :clamp t) "Parameter X" "no range" ":CLAMP")
               ((x :type :int :clamp nil) "Parameter X" "no range" ":CLAMP")
               ((x :type bool :clamp nil) "Parameter X" ":bool" "takes no :CLAMP" "always held between 0 and 1")
               ((x :type (:enum :a :b) :clamp t) "Parameter X" ":enum" "takes no :CLAMP" "always clamped to its members' indices")
               ((x :type (array :max 4) :clamp nil) "Parameter X" "array" "no :CLAMP")
               ((x :range (0 1) :clamp :off) "Parameter X" ":CLAMP must be T or NIL, not :OFF")
               ((x :range (0 1) :clamp nil :clamp t) "Parameter X" ":CLAMP" "twice"))
        for message = (param-compile-message (list param) '((out 0 0)))
        do (dolist (part parts)
             (true (search part (or message "")) "~S: ~A" param message)))
  (fail (nami:defparam-type clamp-bad :clamp nil))
  (fail (nami:defparam-type clamp-bad :base :bool :clamp nil))
  (fail (nami:defparam-type clamp-bad :base (:enum :a) :clamp t))
  (fail (nami:defparam-type clamp-bad :range (0 1) :clamp 1))
  (is eq nil (nami:find-param-type 'clamp-bad)))

(define-test clamp-propagation
  ;; A type that stops clamping is a changed type.
  (nami:defparam-type clamp-prop :range (0 1))
  (unwind-protect
       (flet ((clamp () (getf (first (nami:synthdef-param-info 'clamp-prop-synth)) :clamp :none)))
         (nami::define-synthdef 'clamp-prop-synth '((x :type clamp-prop)) '((out 0 x)))
         (is eq t (clamp))
         (nami:defparam-type clamp-prop :range (0 1) :clamp nil)
         (is eq nil (clamp)))
    (remhash "CLAMP-PROP" nami::*param-types*)
    (remhash 'clamp-prop-synth nami::*synthdefs*)))

(define-test clamp-at-other-rates
  ;; The bounds of the rate the synth runs at, the default held in them too, and
  ;; of the nearest supported rate outside 8 to 192 kHz.
  (at::with-scratch-synthdef-cache (cache)
    (nami::define-synthdef 'clamp-rate
        '((f :type freq :default 20000) (time :range (0 (/ 961/2 (sample-rate)))))
      '((out 0 (list f (/ f (sample-rate)) (delay-n (%input 0) time))))
      :internal t)
    (loop for (rate top) in '((22050 10804.5d0) (8000 3920d0) (48000 20000d0) (384000 20000d0) (4000 3920d0))
          do (with-default-warnings (warnings)
                 (mapcar (lambda (out) (aref out 0))
                         (subseq (am:run-synthdef 'clamp-rate :frames 1 :sample-rate rate) 0 2))
               (is equal (list top (/ top rate)) result "the default at ~D Hz" rate)
               (is equal (and (< top 20000) (list (list 'clamp-rate nil 'f rate 20000d0 top))) warnings))
             (with-default-warnings (warnings)
                 (multiple-value-list (start-and-event-values 'clamp-rate :f 1d9 100 :sample-rate rate))
               (is equal (list top 100d0 top) (mapcar #'first result) "~D Hz" rate)
               (is equal (list (/ top rate) (/ 100d0 rate) (/ top rate))
                   (mapcar #'second result) "~D Hz" rate)))
    ;; The longest delay is 480.5 samples at 48 kHz, and at 384 kHz 480.5/192000 s,
    ;; which are 961; the line is long enough for it, and nothing else comes out.
    (loop for (rate samples) in '((48000 480) (22050 480) (384000 961))
          for frames = 40000
          for in = (am:impulse frames)
          for out = (with-default-warnings (warnings)
                        (third (am:run-synthdef 'clamp-rate :frames frames :sample-rate rate :args '(:time 1d9)
                                                            :inputs (list in)))
                      result)
          do (is = samples (position 0d0 out :test #'/=) "~D Hz" rate)
             (is = 1 (count 0d0 out :test #'/=) "~D Hz" rate)
             (is = 1 (aref out samples)))))

(define-test clamp-engine-equals-harness
  ;; The same values outside the ranges, at the start and in the middle of a
  ;; block, in the engine and in the harness: the same bits.
  (at::with-scratch-synthdef-cache (cache)
    (nami::define-synthdef 'clamp-both '((f :type freq) (g :type amp) (n :type :int :range (1 4)))
      '((out 0 (* g n (lf-saw f)))))
    (let ((wav (at::scratch-wav "clamp-both"))
          (changes '((100 :f 1d9) (100 :g -3) (217 :g 7) (301 :n 99) (333 :f -5d0)))
          (args '(:f 5d0 :g 40 :n -2)))
      (unwind-protect
           (progn
             (nami:render-offline
              (lambda ()
                (let ((node (nami:play 'clamp-both :at (nami:samples 0) :args args)))
                  (loop for (at param value) in changes
                        do (nami:set-param node param value :at (nami:samples at)))))
              wav :duration (nami:samples 512) :sample-rate 48000 :block-size 64 :format :f64)
             (let ((engine (first (at::read-wav wav)))
                   (harness (first (am:run-synthdef 'clamp-both :frames 512 :args args :events changes)))
                   (held (first (am:run-synthdef 'clamp-both
                                                 :frames 512 :args '(:f 20 :g 1 :n 1)
                                                 :events '((100 :f 20000) (100 :g 0) (217 :g 1) (301 :n 4)
                                                           (333 :f 20))))))
               (is = 0 (at::bit-mismatches engine harness))
               ;; And those of a run whose values are the bounds.
               (is = 0 (at::bit-mismatches harness held))
               (true (> (am::peak harness) 1))))
        (uiop:delete-file-if-exists wav)))))

;;; The client's checks

(defun param-type-error-of (thunk)
  (handler-case (progn (funcall thunk) nil)
    (nami:param-type-error (c) c)))

(define-test param-kinds-client
  (define-param-p1)
  (define-param-kinds)
  (let ((p1 (nami::find-synthdef 'param-p1))
        (kinds (nami::find-synthdef 'param-kinds)))
    ;; What is sent: enums as their index, bools as 1 or 0, ints as doubles.
    (is equal '(0 61d0 1 1d0 2 1d0) (nami::encode-args kinds '(:n 61 :wave :saw :gate t)))
    (is equal '(1 0d0 2 0d0) (nami::encode-args kinds '(:wave :sine :gate nil)))
    ;; An f64 out of its range is sent as is.
    (is equal '(0 1d6) (nami::encode-args p1 '(:freq 1000000)))
    (let ((c (param-type-error-of (lambda () (nami::encode-args p1 '(:n 60.5))))))
      (true c)
      (when c
        (is eq :n (nami:param-type-error-param c))
        (is eq 'param-p1 (nami:param-type-error-synthdef c))
        (is = 60.5 (nami:param-type-error-value c))
        (is eq :int (nami:param-type-error-expected c))))
    ;; An :int takes a whole number: an integer, or a float with no
    ;; fractional part that fits in an i64, sent exactly.
    (is equal '(0 60d0) (nami::encode-args kinds '(:n 60d0)))
    (is equal '(0 -3d0) (nami::encode-args kinds '(:n -3.0)))
    ;; Outside the declared range (midinote, 0 to 127) a whole float behaves
    ;; exactly as the same integer: both are sent unchanged.
    (is equal (nami::encode-args kinds '(:n 200)) (nami::encode-args kinds '(:n 200d0)))
    (is equal '(0 200d0) (nami::encode-args kinds '(:n 200d0)))
    ;; The i64 ends that a double holds exactly are taken.
    (is equal (list 0 (float (- (expt 2 63)) 1d0)) (nami::encode-args kinds (list :n (- (expt 2 63)))))
    (is equal (list 0 (float (expt 2 53) 1d0)) (nami::encode-args kinds (list :n (expt 2 53))))
    ;; An integer outside the i64 range, or one a double cannot hold exactly,
    ;; is refused as a float would be (no saturation at the boundary).
    (dolist (bad (list 60.5d0 (nan) sb-ext:double-float-positive-infinity 1d300 1/2
                       (expt 10 300) (- (expt 10 300)) (expt 2 63) (1+ (expt 2 53))))
      (let ((c (param-type-error-of (lambda () (nami::encode-args kinds (list :n bad))))))
        (true c "~S accepted for :n" bad)
        (when c
          (is eq :n (nami:param-type-error-param c))
          (is eq :int (nami:param-type-error-expected c)))))
    (dolist (bad '((:n :x) (:wave 1) (:wave :tri) (:gate 1) (:gate 0) (:gate :yes)))
      (true (param-type-error-of (lambda () (nami::encode-args kinds bad))) "~S accepted" bad))
    (let ((c (param-type-error-of (lambda () (nami::encode-args kinds '(:wave :tri))))))
      (is equal '(:enum :sine :saw) (nami:param-type-error-expected c))
      (let ((m (princ-to-string c)))
        (true (search ":SINE" m) "~A" m)
        (true (search ":SAW" m) "~A" m)
        (true (search ":TRI" m) "~A" m)))
    (let ((m (princ-to-string (param-type-error-of (lambda () (nami::encode-args kinds '(:gate 1)))))))
      (true (search "T or NIL" m) "~A" m)))
  ;; PLAY and SET-PARAM signal it before anything is sent.
  (at::with-scratch-synthdef-cache (cache)
    (at::with-null-server (s)
      (true (param-type-error-of (lambda () (nami:play 'param-p1 :args '(:n 60.5)))))
      (true (param-type-error-of (lambda () (nami:play 'param-kinds :args '(:wave :tri)))))
      (true (param-type-error-of (lambda () (nami:play 'param-kinds :args '(:gate 1)))))
      (let ((node (nami:play 'param-kinds :args '(:n 61 :wave :saw :gate t))))
        (true (typep (nami:set-param node :wave :sine) 'nami:future))
        (true (typep (nami:set-param node :gate nil) 'nami:future))
        (true (param-type-error-of (lambda () (nami:set-param node :n 1/2))))
        (true (param-type-error-of (lambda () (nami:set-param node :gate 1))))
        (nami:free node)))))

(define-test param-abi-version-matches-odin
  ;; The compiler's synth ABI version (in every hash) is engine/abi/abi.odin's.
  (let ((text (uiop:read-file-string (merge-pathnames "engine/abi/abi.odin" (nami:repository-root)))))
    (is = nami::+synth-abi-version+
        (parse-integer text :start (+ (search "SYNTH_ABI_VERSION ::" text) 20) :junk-allowed t))))

(define-test param-single-float-warnings
  ;; Single-float range bounds warn as single-float defaults do, in DEFSYNTH
  ;; and in DEFPARAM-TYPE.
  (flet ((warned-values (thunk)
           (let ((values '()))
             (handler-bind ((nami:single-float-literal
                              (lambda (c)
                                (setf values (append values (nami::single-float-literal-values c)))
                                (muffle-warning c))))
               (funcall thunk))
             values)))
    (is equal '(0.5f0 1.5f0)
        (warned-values (lambda () (nami::define-synthdef 'param-single '((x :range (0.5f0 1.5f0)))
                                    '((out 0 x))))))
    (is equal '(0.25f0)
        (warned-values (lambda () (nami::define-synthdef 'param-single '((x :default 0.25f0))
                                    '((out 0 x))))))
    (is equal '(0.75f0 0.5f0)
        (warned-values (lambda () (nami::register-param-type 'param-single-type
                                                             :range '(0.5f0 2) :default 0.75f0))))))

;;; Array parameters (docs/spec.md, Parameters, "Array parameters"; plan 3b
;;; D3): a fixed maximum length and a current length, the vector last sent;
;;; elements at or past it read 0.

(defun define-param-array ()
  (nami::define-synthdef 'ap '((freqs :type (array :max 4) :default #(1 2 3)))
    '((out 0 (channels freqs)))))

(defun define-param-array-ops ()
  (nami::define-synthdef 'ap-ops
    '((freqs :type (array :max 4) :default #(1 2 3)) (i :type :int :default 1)
      (notes :type (array :max 3 :element i32) :default #(60 62)))
    '((out 0 (length freqs)) (out 1 (aref freqs i)) (out 2 (aref freqs 2))
      (out 3 (aref notes i)) (out 4 (length notes)) (out 5 (aref freqs 7)))))

(defun first-samples (outs)
  (mapcar (lambda (v) (aref v 0)) outs))

(define-test array-param-syntax
  (define-param-array)
  (define-param-array-ops)
  (is equalp '((:name "freqs" :index 0 :kind :array :type nil :default #(1d0 2d0 3d0) :range nil
                :curve nil :units nil :description nil :max 4 :element :f64))
      (nami:synthdef-param-info 'ap))
  (is equalp '(:name "notes" :index 2 :kind :array :type nil :default #(60 62) :range nil
               :curve nil :units nil :description nil :max 3 :element :i32)
      (third (nami:synthdef-param-info 'ap-ops)))
  ;; SYNTHDEF-PARAMS gives element 0 of the default (0 for an empty one), as
  ;; Param_Desc.default_value does.
  (is equal '(("freqs" 1d0)) (nami:synthdef-params 'ap))
  (nami::define-synthdef 'ap-empty '((xs :type (array :max 2))) '((out 0 (length xs))))
  (is equal '(("xs" 0d0)) (nami:synthdef-params 'ap-empty))
  ;; Compile errors name the parameter.
  (flet ((message-has (params &rest parts)
           (let ((m (param-compile-message params '((out 0 0)))))
             (true m "no error for ~S" params)
             (dolist (p parts)
               (true (and m (search p m)) "~S: ~S does not mention ~S" params m p)))))
    (message-has '((xs :type (array :max 2) :default #(1 2 3))) "XS" "2")
    (message-has '((xs :type (array :max 2) :default 1)) "XS" "#(")
    (message-has '((xs :type (array :max 2) :default (1 2))) "XS" "#(")
    (message-has '((xs :type (array :max 0))) "XS" ":MAX")
    (message-has '((xs :type (array :max 1025))) "XS" "1024")
    (message-has '((xs :type (array))) "XS" ":MAX")
    (message-has '((xs :type (array :max 2 :element f32))) "XS" "F32")
    (message-has '((xs :type (array :max 2 :element i32) :default #(1.5))) "XS" "integer")
    (message-has '((xs :type (array :max 2) :range (0 1))) "XS" ":RANGE")
    (message-has '((x :default #(1 2))) "X" "array")))

(define-test array-param-roundtrip
  (at::with-scratch-synthdef-cache (cache)
    (define-param-array)
    (flet ((run (&rest keys)
             (apply #'am:run-synthdef 'ap keys)))
      ;; The default, then a shorter vector: elements past it read 0.
      (is equal '(1d0 2d0 3d0 0d0) (first-samples (run :frames 4)))
      (is equal '(10d0 20d0 0d0 0d0) (first-samples (run :frames 4 :args '(:freqs #(10 20)))))
      (is equal '(0d0 0d0 0d0 0d0) (first-samples (run :frames 4 :args '(:freqs #()))))
      (is equal '(5d0 6d0 7d0 8d0) (first-samples (run :frames 4 :args '(:freqs #(5 6 7 8)))))
      ;; An event sets all four at exactly sample 100.
      (let ((outs (run :frames 200 :args '(:freqs #(10 20)) :events '((100 :freqs #(5 6 7 8))))))
        (loop for ch in outs
              for before in '(10d0 20d0 0d0 0d0)
              for after in '(5d0 6d0 7d0 8d0)
              for j from 0
              do (is = before (aref ch 99) "channel ~D at 99" j)
                 (is = after (aref ch 100) "channel ~D at 100" j)
                 (is = after (aref ch 199) "channel ~D at 199" j)))
      ;; An empty vector later clears them all at once.
      (let ((outs (run :frames 200 :events '((70 :freqs #())))))
        (is equal '(1d0 2d0 3d0 0d0) (mapcar (lambda (v) (aref v 69)) outs))
        (is equal '(0d0 0d0 0d0 0d0) (mapcar (lambda (v) (aref v 70)) outs))))
    ;; LENGTH, AREF with an :int index and a literal one (both clamped to the
    ;; current length), integer elements.
    (define-param-array-ops)
    (flet ((run (&rest args)
             (first-samples (am:run-synthdef 'ap-ops :frames 4 :args args))))
      (is equal '(3d0 2d0 3d0 62d0 2d0 3d0) (run))
      (is equal '(2d0 10d0 20d0 60d0 2d0 20d0) (run :freqs #(10 20) :i 0))
      ;; The index is clamped to [0, length - 1]; an empty array gives 0.
      (is equal '(2d0 20d0 20d0 62d0 2d0 20d0) (run :freqs #(10 20) :i 9))
      (is equal '(2d0 10d0 20d0 60d0 2d0 20d0) (run :freqs #(10 20) :i -4))
      (is equal '(0d0 0d0 0d0 0d0 0d0 0d0) (run :freqs #() :notes #()))
      (is equal '(1d0 7d0 7d0 61d0 1d0 7d0) (run :freqs #(7) :notes #(61))))
    ;; The harness reads the kind and maximum back; an array has no range
    ;; (min -inf, max +inf), and its default_value is the default's element 0.
    (let ((lib (am:open-synthdef-library (nami:build-synthdef 'ap :block-size 64)
                                         :block-size 64)))
      (unwind-protect
           (is equal (list (list "freqs" 1d0 sb-ext:double-float-negative-infinity
                                 sb-ext:double-float-positive-infinity :array 4))
               (am:synthdef-info-params (aref (am:library-defs lib) 0)))
        (am:close-synthdef-library lib)))))

(define-test array-param-engine
  ;; Through the engine: PLAY with a vector, SET-PARAM of four values at
  ;; sample 100, all four change at exactly that sample.
  (let ((wav (at::scratch-wav "array-param")))
    (at::with-scratch-synthdef-cache (cache)
      (define-param-array)
      (let ((s (nami:boot :driver :null :outputs 4)))
        (unwind-protect
             (let ((node (nami:play 'ap :args '(:freqs #(10 20)) :at (nami:samples 0) :server s)))
               (nami:await (nami:set-param node :freqs #(5 6 7 8) :at (nami:samples 100) :server s)
                           :timeout 10)
               (is eq t (nami:await (nami:send-command s :render 256 (uiop:native-namestring wav) :f64)
                                    :timeout 10))
               (let ((samples (at::read-wav-f64 wav)))
                 (flet ((frame (n) (loop for c below 4 collect (aref samples (+ (* 4 n) c)))))
                   (is equal '(10d0 20d0 0d0 0d0) (frame 99))
                   (is equal '(5d0 6d0 7d0 8d0) (frame 100))
                   (is equal '(5d0 6d0 7d0 8d0) (frame 255)))))
          (nami:quit s)
          (uiop:delete-file-if-exists wav))))))

;;; A 1024-value array parameter (the most there can be), read one element a
;;; sample: output frame n (from the node's start) is element n mod 1024.
(defun define-long-array ()
  (nami::register-ugen 'long-cycle '()
                       '((state (n 0 :type i64))
                         (let ((y n)) (setf n (select (= n 1023) 0 (+ n 1))) y)))
  (nami::define-synthdef 'long-arr '((vals :type (array :max 1024)))
    '((out 0 (aref vals (long-cycle))))))

(defun long-values (which)
  (coerce (loop for k below 1024 collect (+ (* which 10000) k 0.25d0)) 'simple-vector))

(define-test array-long-engine
  ;; 1024 values through PLAY :ARGS, then 1024 others through SET-PARAM at
  ;; sample 2048: each arrives intact, the second at exactly that sample.
  (let ((wav (at::scratch-wav "array-long")))
    (at::with-scratch-synthdef-cache (cache)
      (unwind-protect
           (let ((s (nami:boot :driver :null :outputs 1)))
             (define-long-array)
             (unwind-protect
                  (let ((node (nami:play 'long-arr :args (list :vals (long-values 1)) :at (nami:samples 0) :server s)))
                    (nami:await (nami:set-param node :vals (long-values 2) :at (nami:samples 2048) :server s)
                                :timeout 10)
                    (is eq t (nami:await (nami:send-command s :render 3072 (uiop:native-namestring wav) :f64)
                                         :timeout 10))
                    (let ((samples (at::read-wav-f64 wav))
                          (v1 (long-values 1))
                          (v2 (long-values 2)))
                      (is = 3072 (length samples))
                      (is = 0 (loop for n below 2048 count (/= (aref samples n) (aref v1 (mod n 1024)))))
                      (is = 0 (loop for n from 2048 below 3072 count (/= (aref samples n) (aref v2 (- n 2048)))))))
               (nami:quit s)
               (uiop:delete-file-if-exists wav)))
        (remhash "LONG-CYCLE" nami::*ugens*)))))

(define-test array-pool-exhausted
  ;; An array pool of 1024 values holds one 1024-value SET-PARAM: the next is
  ;; refused with an error naming the array pool; once the first has applied,
  ;; another goes through.
  (let ((wav (at::scratch-wav "array-pool")))
    (at::with-scratch-synthdef-cache (cache)
      (unwind-protect
           (let ((s (nami:boot :driver :null :outputs 1 :array-pool 1024)))
             (define-long-array)
             (unwind-protect
                  (let ((node (nami:play 'long-arr :args (list :vals (long-values 1)) :at (nami:samples 0) :server s)))
                    (nami:await (nami:set-param node :vals (long-values 2) :at (nami:samples 1024) :server s)
                                :timeout 10)
                    (let ((c (handler-case
                                 (progn (nami:await (nami:set-param node :vals (long-values 3)
                                                                         :at (nami:samples 2048) :server s)
                                                    :timeout 10)
                                        nil)
                               (nami:engine-error (c) c))))
                      (true c "second array accepted")
                      (when c
                        (is eq :array-pool-full (nami:engine-error-kind c))
                        (true (search "array pool" (nami:engine-error-message c)) (nami:engine-error-message c))))
                    ;; A scalar-sized set needs no room in the pool.
                    (nami:await (nami:set-param node :vals #(7) :at (nami:samples 1536) :server s) :timeout 10)
                    (is eq t (nami:await (nami:send-command s :render 2048 (uiop:native-namestring wav) :f64)
                                         :timeout 10))
                    (let ((samples (at::read-wav-f64 wav)))
                      (is equal (list (aref (long-values 1) 1023) (aref (long-values 2) 0)
                                      (aref (long-values 2) 511) 7d0)
                          (list (aref samples 1023) (aref samples 1024) (aref samples 1535) (aref samples 1536))))
                    ;; The first array has applied: its chunks come back for this one.
                    (nami:await (nami:set-param node :vals (long-values 3) :at (nami:samples 2048) :server s)
                                :timeout 10)
                    (is eq t (nami:await (nami:send-command s :render 3072 (uiop:native-namestring wav) :f64)
                                         :timeout 10))
                    (let ((samples (at::read-wav-f64 wav)) ; frames 2048 to 3071
                          (v3 (long-values 3)))
                      (is = 0 (loop for k below 1024 count (/= (aref samples k) (aref v3 k))))))
               (nami:quit s)
               (uiop:delete-file-if-exists wav)))
        (remhash "LONG-CYCLE" nami::*ugens*)))))

(define-test array-rule-client
  (define-param-array)
  (define-param-p1)
  (let ((ap (nami::find-synthdef 'ap))
        (p1 (nami::find-synthdef 'param-p1)))
    ;; What is sent: the vector's elements as doubles.
    (is equalp '(0 #(10d0 20d0)) (nami::encode-args ap '(:freqs #(10 20))))
    (is equalp '(0 #()) (nami::encode-args ap '(:freqs #())))
    (flet ((check (def args expected &rest parts)
             (let ((c (param-type-error-of (lambda () (nami::encode-args def args)))))
               (true c "~S accepted" args)
               (when c
                 (is eq (first args) (nami:param-type-error-param c))
                 (is equal expected (nami:param-type-error-expected c))
                 (let ((m (princ-to-string c)))
                   (dolist (p parts)
                     (true (search p m) "~S: ~A does not mention ~S" args m p)))))))
      ;; A vector to a non-array parameter.
      (check p1 '(:freq #(1 2)) :f64 "FREQ" "array" "#(")
      ;; A number or a list to an array parameter: the message suggests #(...).
      (check ap '(:freqs 3) '(:array :max 4) "FREQS" "#(")
      (check ap '(:freqs (1 2)) '(:array :max 4) "FREQS" "#(")
      ;; Longer than :max: the message names the maximum.
      (check ap '(:freqs #(1 2 3 4 5)) '(:array :max 4) "FREQS" "4" "#(")
      ;; An element that is not a real number.
      (check ap '(:freqs #(1 :x)) '(:array :max 4) "FREQS")))
  ;; PLAY and SET-PARAM signal it before anything is sent.
  (at::with-scratch-synthdef-cache (cache)
    (at::with-null-server (s)
      (true (param-type-error-of (lambda () (nami:play 'ap :args '(:freqs 3)))))
      (true (param-type-error-of (lambda () (nami:play 'ap :args '(:freqs #(1 2 3 4 5))))))
      (let ((node (nami:play 'ap :args '(:freqs #(1)))))
        (true (typep (nami:set-param node :freqs #(1 2 3 4)) 'nami:future))
        (true (param-type-error-of (lambda () (nami:set-param node :freqs '(1 2)))))
        (true (param-type-error-of (lambda () (nami:set-param node :freqs #(1 2 3 4 5)))))
        (nami:free node))
      (let ((node (nami:play 'param-p1)))
        (true (param-type-error-of (lambda () (nami:set-param node :freq #(1 2)))))
        (nami:free node)))))

;;; The 3b review's error edges (3b2 Task 3).

(define-test single-float-big-whole
  ;; A single float sent at run time converts through its printed form,
  ;; whatever its size, as a literal does (spec, "Float literals"): 3.0e10
  ;; arrives as 3.0d10, not as 30000001024d0, the number the single float
  ;; holds. This reverses the 3b review's item [28].
  (define-param-p1)
  (let ((p1 (nami::find-synthdef 'param-p1)))
    (dolist (case '((1.6777216e7 1.6777216d7) (3.0e10 3.0d10) (1.2345679e8 1.2345679d8)))
      (destructuring-bind (x expected) case
        (true (typep x 'single-float) "~S is not read as a single float" x)
        (is eql expected (second (nami::encode-args p1 (list :freq x))) "~S to an f64" x)
        (is eql (- expected) (second (nami::encode-args p1 (list :freq (- x))))
            "~S to an f64" (- x))
        ;; An :int parameter takes it as the whole number it prints as.
        (is eql expected (second (nami::encode-args p1 (list :n x))) "~S to an :int" x)))
    (true (/= 30000001024d0 (second (nami::encode-args p1 (list :freq 3.0e10)))))
    (is eql 440.1d0 (second (nami::encode-args p1 (list :freq 440.1f0))))))

;; The check and the value sent agree: an :int is checked on the double that
;; is sent (the printed form of a single float), not on the single float's
;; exact value.
(define-test int-checked-on-sent-double
  (define-param-p1)
  (let ((p1 (nami::find-synthdef 'param-p1)))
    (flet ((sent (x) (second (nami::encode-args p1 (list :n x)))))
      ;; 9.223372e18 holds 2^63, outside the i64 range, but prints as, and is
      ;; sent as, 9.223372d18, inside it: taken, as the double sent.
      (true (= (expt 2 63) (rational 9.223372e18)))
      (is eql 9.223372d18 (sent 9.223372e18))
      (is eql -9.223372d18 (sent -9.223372e18))
      ;; 1.2345679e8 holds 123456792; the synth receives 123456790.
      (is eql 1.2345679d8 (sent 1.2345679e8))
      (is = 123456790 (rational (sent 1.2345679e8)))
      ;; Not whole as sent: refused.
      (true (param-type-error-of (lambda () (sent 60.5f0)))))))

;; A single-float infinity is treated as the double infinity of the same
;; sign: the same double sent for an f64 (as an array element too), the same
;; refusal for an :int.
(define-test single-float-infinity-like-double
  (define-param-p1)
  (let ((p1 (nami::find-synthdef 'param-p1)))
    (flet ((outcome (param x)
             (handler-case (list :sent (second (nami::encode-args p1 (list param x))))
               (nami:param-type-error () :refused))))
      (loop for (single double) in (list (list sb-ext:single-float-positive-infinity
                                               sb-ext:double-float-positive-infinity)
                                         (list sb-ext:single-float-negative-infinity
                                               sb-ext:double-float-negative-infinity))
            do (is equal (outcome :freq double) (outcome :freq single) "~S to an f64" single)
               (is equal (list :sent double) (outcome :freq single) "~S to an f64" single)
               (is eq :refused (outcome :n single) "~S to an :int" single)
               (is eq :refused (outcome :n double) "~S to an :int" double)
               (is eql double (nami::param-double single))))
    ;; As an array element: the same double for an f64 element, refused for
    ;; an integer element.
    (define-param-array-ops)
    (let ((ops (nami::find-synthdef 'ap-ops)))
      (flet ((outcome (param x)
               (handler-case (list :sent (second (nami::encode-args ops (list param (vector 1 x)))))
                 (nami:param-type-error () :refused))))
        (dolist (single (list sb-ext:single-float-positive-infinity
                              sb-ext:single-float-negative-infinity))
          (let ((double (coerce single 'double-float)))
            (is equalp (outcome :freqs double) (outcome :freqs single) "~S in an f64 array" single)
            (is equalp (list :sent (vector 1d0 double)) (outcome :freqs single))
            (is eq :refused (outcome :notes single) "~S in an i32 array" single)))))))

;; An infinity, single or double, sent to a parameter that isn't clamped, or has no
;; range, arrives in the synth as that infinity, from PLAY and from SET-PARAM; one
;; sent to a parameter that is clamped arrives as the end of its range.
(define-test infinity-arrives
  (at::with-scratch-synthdef-cache (cache)
    (nami::define-synthdef 'param-inf '((x :range (-3 4) :default 1 :clamp nil) (y :range (-3 4) :default 1)
                                        (z 1))
      '((out 0 (list x y z))))
    (let ((wav (at::scratch-wav "param-inf")))
      (loop for (sent arrives) in (list (list sb-ext:single-float-positive-infinity
                                              sb-ext:double-float-positive-infinity)
                                        (list sb-ext:single-float-negative-infinity
                                              sb-ext:double-float-negative-infinity)
                                        (list sb-ext:double-float-positive-infinity
                                              sb-ext:double-float-positive-infinity))
            do (unwind-protect
                    (progn
                      (nami:render-offline
                       (lambda ()
                         (let ((node (nami:play 'param-inf :at (nami:samples 0) :args (list :x sent :y sent :z sent))))
                           (dolist (param '(:x :y :z))
                             (nami:set-param node param 2 :at (nami:samples 64))
                             (nami:set-param node param sent :at (nami:samples 128)))))
                       wav :duration (nami:samples 192))
                      (loop for out in (at::read-wav wav)
                            for want in (list arrives (if (plusp arrives) 4d0 -3d0) arrives)
                            do (is equal (list want 2d0 want)
                                   (list (aref out 0) (aref out 64) (aref out 128)) "~S" sent)))
                 (uiop:delete-file-if-exists wav))))))

(define-test param-overflow
  ;; [29] A value beyond the double range sent to an f64 parameter is a
  ;; PARAM-TYPE-ERROR naming the parameter; the largest double is taken.
  (define-param-p1)
  (let ((p1 (nami::find-synthdef 'param-p1)))
    (dolist (bad (list (expt 10 400) (- (expt 10 400))))
      (let ((c (param-type-error-of (lambda () (nami::encode-args p1 (list :freq bad))))))
        (true c "~:[-~;~]10^400 gave no param-type-error" (plusp bad))
        (when c
          (is eq :freq (nami:param-type-error-param c))
          (is eq 'param-p1 (nami:param-type-error-synthdef c))
          (is = bad (nami:param-type-error-value c))
          (is eq :f64 (nami:param-type-error-expected c))
          (let ((m (princ-to-string c)))
            (true (and (search ":FREQ" m) (search "double" m)) "~A" m)))))
    (is eql most-positive-double-float
        (second (nami::encode-args p1 (list :freq (rational most-positive-double-float)))))))

;;; 3b2 Task 4 (B2): an array element beyond the double range is a
;;; PARAM-TYPE-ERROR naming the parameter, as an f64 parameter's value is.
(define-test param-array-element-overflow
  (nami::define-synthdef 'param-arr-big '((xs :type (array :max 4))) '((out 0 (length xs))))
  (let ((d (nami::find-synthdef 'param-arr-big)))
    (dolist (bad (list (expt 10 400) (- (expt 10 400))))
      (let ((c (param-type-error-of (lambda () (nami::encode-args d (list :xs (vector 1 bad)))))))
        (true c "an element ~:[-~;~]10^400 gave no param-type-error" (plusp bad))
        (when c
          (is eq :xs (nami:param-type-error-param c))
          (is eq 'param-arr-big (nami:param-type-error-synthdef c))
          (is equalp (vector 1 bad) (nami:param-type-error-value c))
          (is equal '(:array :max 4) (nami:param-type-error-expected c)))))
    ;; The largest double is still taken.
    (is equalp (vector 1d0 most-positive-double-float)
        (second (nami::encode-args d (list :xs (vector 1 (rational most-positive-double-float))))))))

;;; 3b2 Task 4 (B1): DEFPARAM-TYPE's errors print on one line whatever the
;;; printer settings are when they are printed.
(define-test param-type-error-one-line
  (dolist (form '((nami:defparam-type ptl-bad :range (2 1))
                  (nami:defparam-type ptl-bad :base (:enum :a-very-long-member-name :another-long-member-name :a)
                                              :default :not-a-member-of-this-enumeration)
                  (nami:defparam-type ptl-bad :units (not a string at all but a long list of symbols))
                  ;; An invalid name: the message names the list given.
                  (nami:defparam-type (ptl-bad is not a symbol but a rather long list of symbols))))
    (let ((c (handler-case (progn (eval form) nil) (error (e) e))))
      (true c "~S gave no error" form)
      (when c
        (let ((m (let ((*print-pretty* t) (*print-right-margin* 10) (*print-miser-width* nil))
                   (princ-to-string c))))
          (true (search "PTL-BAD" m) "~A" m)
          (false (find #\Newline m) "~S printed across lines:~%~A" form m)))))
  (remhash "PTL-BAD" nami::*param-types*))

(define-test param-type-warnings
  ;; [26] The single-float warning of DEFPARAM-TYPE names a parameter type
  ;; (and DEFUGEN's a ugen); [27] it comes after the definition is checked,
  ;; so an invalid definition gives its error and no warning.
  (flet ((warnings (thunk)
           (let ((texts '()))
             (handler-bind ((nami:single-float-literal
                              (lambda (c)
                                (push (princ-to-string c) texts)
                                (muffle-warning c))))
               (let ((err (handler-case (progn (funcall thunk) nil)
                            (error (e) e))))
                 (values (reverse texts) err))))))
    (unwind-protect
         (progn
           (multiple-value-bind (texts err)
               (warnings (lambda () (nami::register-param-type 'param-warn-type :range '(0 2)
                                                                                :default 0.75f0)))
             (false err)
             (is = 1 (length texts))
             (true (eql 0 (search "Parameter type PARAM-WARN-TYPE:" (first texts))) "~S" texts))
           (dolist (args '((:range (0.5f0 0.25f0))
                           (:base :int :default 0.5f0)
                           (:base :bool :range (0.5f0 1))
                           (:range (0 1) :default 0.5f0 :curve :log)))
             (multiple-value-bind (texts err)
                 (warnings (lambda () (apply #'nami::register-param-type 'param-warn-bad args)))
               (true err "~S was accepted" args)
               (is equal '() texts "~S warned before its error" args)))
           (is eq nil (nami:find-param-type 'param-warn-bad))
           (multiple-value-bind (texts err)
               (warnings (lambda () (nami::register-ugen 'param-warn-ugen '(x) '((* 0.5f0 x)))))
             (false err)
             (true (and texts (eql 0 (search "Ugen PARAM-WARN-UGEN:" (first texts)))) "~S" texts))
           (multiple-value-bind (texts err)
               (warnings (lambda () (nami::define-synthdef 'param-warn-synth '() '((out 0 0.5f0)))))
             (false err)
             (true (and texts (eql 0 (search "Synthdef PARAM-WARN-SYNTH:" (first texts)))) "~S" texts)))
      (remhash "PARAM-WARN-TYPE" nami::*param-types*)
      (remhash "PARAM-WARN-BAD" nami::*param-types*)
      (remhash "PARAM-WARN-UGEN" nami::*ugens*)
      (remhash 'param-warn-synth nami::*synthdefs*))))

(define-test param-type-error-report
  ;; [30] The report is one line, whatever the value and the printer
  ;; settings.
  (define-param-p1)
  (define-param-kinds)
  (define-param-array)
  (let ((p1 (nami::find-synthdef 'param-p1))
        (kinds (nami::find-synthdef 'param-kinds))
        (ap (nami::find-synthdef 'ap))
        (long (loop for i below 60 collect (* i 1000003))))
    (dolist (case (list (list kinds (list :n 60.5d0))
                        (list kinds (list :n long))
                        (list kinds (list :wave :triangle-wave-with-a-long-name))
                        (list kinds (list :gate long))
                        (list p1 (list :freq long))
                        (list p1 (list :freq (coerce long 'vector)))
                        (list ap (list :freqs long))
                        (list ap (list :freqs (coerce long 'vector)))))
      (let ((c (param-type-error-of (lambda () (nami::encode-args (first case) (second case))))))
        (true c "~S accepted" (second case))
        (when c
          (dolist (pretty '(nil t))
            (let ((m (let ((*print-pretty* pretty) (*print-right-margin* 40))
                       (princ-to-string c))))
              (false (find #\Newline m) "~:[~;pretty: ~]~S" pretty m))))))))
