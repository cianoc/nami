(in-package #:nami-engine/measure-tests)

;;;; Seeded random ugens (lisp/src/compiler/ugen-library-random.lisp;
;;;; docs/spec.md, "Random numbers"; plan 3b D8, plan 3b2 Task 5). The
;;;; known answers are exact values from tools/xoshiro-ref.c (see the
;;;; comment at its top), so every platform must print and match the same
;;;; numbers:
;;;;
;;;;   xoshiro-ref bits SEED 3             the first three white-noise samples
;;;;   xoshiro-ref node GLOBAL ID          a node seed
;;;;   xoshiro-ref dust 1 50 48000 480000  dust's impulses in dust-density

(defun random-test-bits (vector n)
  "The bit patterns of the first N samples of VECTOR."
  (loop for i below n collect (nami::double-bits (aref vector i))))

(defun print-random-bits (label vector)
  (format t "~&;; ~A: first samples ~{#x~16,'0X~^ ~}~%" label (random-test-bits vector 3)))

(defun same-bits-p (a b)
  "True when A and B have the same length and every sample the same bits."
  (and (= (length a) (length b))
       (every (lambda (x y) (= (nami::double-bits x) (nami::double-bits y))) a b)))

(defun random-test-wav (name)
  (at::scratch-wav (format nil "random-~A" name)))

(defun render-random (name &key global seed (frames 4800))
  "The two output channels of synthdef NAME rendered offline for FRAMES
frames from a node started at sample 0, after (SET-RANDOM-SEED GLOBAL) when
GLOBAL, the node given :SEED SEED when SEED."
  (let ((path (random-test-wav name)))
    (unwind-protect
         (progn
           (nami:render-offline (lambda ()
                                  (when global (nami:set-random-seed global))
                                  (nami:play name :at (nami:samples 0) :seed seed))
                                path :duration (nami:samples frames))
           (at::read-wav path))
      (uiop:delete-file-if-exists path))))

(define-test white-noise-known-answer
  ;; In the harness, with node seed s, call k of a synth draws from seed
  ;; s + k (wrapping): (white-noise) equals measure's WHITE-NOISE bit for bit.
  (at::with-scratch-synthdef-cache (cache)
    (nami:defsynth random-test-two-noises () (out 0 (list (white-noise) (white-noise))))
    (loop for (s first second) in
          (list (list #x0123456789ABCDEF
                      '(#x3FD16152101C6A74 #xBFEE80F68BE31C62 #xBFCDA184006C7190)
                      '(#x3FDB845AF5F408F0 #x3FE85F22DA36B9EC #x3FE43C057840E9F6))
                ;; s + 1 wraps to 0.
                (list (1- (expt 2 64))
                      '(#x3FBEAA41AA54FD50 #x3FE11DA80632A860 #x3F8DE31C0D260400)
                      '(#x3FC9EC5F36CB75F0 #x3FDFB70FBC24AB20 #xBFE9681ED8ADB308)))
          do (destructuring-bind (a b) (am:run-synthdef 'random-test-two-noises :frames 48000 :seed s)
               (print-random-bits (format nil "white-noise seed ~D, call 0" s) a)
               (print-random-bits (format nil "white-noise seed ~D, call 1" s) b)
               (is equal first (random-test-bits a 3))
               (is equal second (random-test-bits b 3))
               (true (same-bits-p a (am:white-noise 48000 :seed s)) "call 0 is not white-noise :seed ~D" s)
               (true (same-bits-p b (am:white-noise 48000 :seed (ldb (byte 64 0) (1+ s))))
                     "call 1 is not white-noise :seed ~D + 1" s)))
    ;; UGEN-OUTPUT takes the node seed too; the default is 0.
    (true (same-bits-p (am:ugen-output '(white-noise) 64 :seed 7) (am:white-noise 64 :seed 7)))
    (true (same-bits-p (am:ugen-output '(white-noise) 64) (am:white-noise 64 :seed 0)))))

(define-test random-reproducible
  ;; Offline renders: the node seed is splitmix64 once of (global seed XOR
  ;; node ID * 0x9E3779B97F4A7C15), or PLAY's :SEED. The first node of a
  ;; server has ID 2^48 + 1.
  (at::with-scratch-synthdef-cache (cache)
    (nami:defsynth random-test-noise () (out 0 (white-noise)))
    (nami:defsynth random-test-noise-2 () (out 0 (list (white-noise) (* 0.5d0 (white-noise)))))
    (let ((a (first (render-random 'random-test-noise :global 42)))
          (again (first (render-random 'random-test-noise :global 42)))
          (other (first (render-random 'random-test-noise :global 43)))
          (default (first (render-random 'random-test-noise)))
          (seeded (first (render-random 'random-test-noise :global 42 :seed 7)))
          (seeded-other (first (render-random 'random-test-noise :global 43 :seed 7)))
          (two (render-random 'random-test-noise-2 :global 42)))
      (print-random-bits "render, global seed 42" a)
      (print-random-bits "render, global seed 0" default)
      (print-random-bits "render, :seed 7" seeded)
      (true (same-bits-p a again) "two renders of one score differ")
      (false (same-bits-p a other) "global seeds 42 and 43 render the same")
      ;; xoshiro-ref node 42 281474976710657 = 5335821781813837760
      (is equal '(#xBFE12197B210BD6E #xBFE2012481BDCCDA #x3FB0AF6281A31190) (random-test-bits a 3))
      (true (same-bits-p a (am:white-noise 4800 :seed 5335821781813837760)))
      ;; xoshiro-ref node 0 281474976710657 = 1934642756139019538
      (is equal '(#x3FE6CC0BEDBDA778 #xBFEA29F595D75CAE #xBFE99F988DD3C9D0) (random-test-bits default 3))
      (true (same-bits-p default (am:white-noise 4800 :seed 1934642756139019538)))
      ;; :SEED overrides the global seed.
      (is equal '(#x3FD9AC7D7BA77CB8 #xBFDC51E134D85BEC #x3FE5BC74D2654B1E) (random-test-bits seeded 3))
      (true (same-bits-p seeded seeded-other) ":seed 7 depends on the global seed")
      ;; A second call leaves the first call's stream unchanged, and draws
      ;; from the node seed + 1.
      (true (same-bits-p a (first two)) "a second random call changed the first")
      (true (same-bits-p (second two)
                         (map '(simple-array double-float (*)) (lambda (x) (* 0.5d0 x))
                              (am:white-noise 4800 :seed 5335821781813837761)))))))

(define-test set-random-seed-timing
  ;; The global seed applies to the nodes whose PLAY the engine receives after
  ;; it is set: one already scheduled for a later time keeps the seed it was given.
  (at::with-scratch-synthdef-cache (cache)
    (nami:defsynth random-test-noise () (out 0 (white-noise)))
    (flet ((render (&rest order)
             (let ((path (random-test-wav 'random-test-seed-timing)))
               (unwind-protect
                    (progn
                      (nami:render-offline
                       (lambda ()
                         (dolist (step order)
                           (ecase step
                             (:play (nami:play 'random-test-noise :at (nami:samples 480)))
                             (:seed (nami:set-random-seed 42)))))
                       path :duration (nami:samples 4800))
                      (subseq (first (at::read-wav path)) 480))
                 (uiop:delete-file-if-exists path)))))
      ;; The node seeds from global seeds 0 and 42 are those of RANDOM-REPRODUCIBLE.
      (true (same-bits-p (render :play :seed) (am:white-noise 4320 :seed 1934642756139019538))
            "a node scheduled before SET-RANDOM-SEED did not keep its seed")
      (true (same-bits-p (render :seed :play) (am:white-noise 4320 :seed 5335821781813837760))
            "a node scheduled after SET-RANDOM-SEED did not take the new seed"))))

(define-test render-offline-seed
  ;; :SEED is the global seed of the render's own engine, 0 by default, and
  ;; (SERVER-SEED) of a live server is evaluated against that server.
  (at::with-scratch-synthdef-cache (cache)
    (nami:defsynth random-test-noise () (out 0 (white-noise)))
    (flet ((render (&rest options)
             (let ((path (random-test-wav 'random-test-render-seed)))
               (unwind-protect
                    (progn
                      (apply #'nami:render-offline
                             (lambda () (nami:play 'random-test-noise :at (nami:samples 0)))
                             path :duration (nami:samples 4800) options)
                      (first (at::read-wav path)))
                 (uiop:delete-file-if-exists path)))))
      ;; The node seeds are those of RANDOM-REPRODUCIBLE.
      (true (same-bits-p (render :seed 42) (am:white-noise 4800 :seed 5335821781813837760)))
      (true (same-bits-p (render) (am:white-noise 4800 :seed 1934642756139019538)))
      (let ((nami:*server* nil))
        (at::with-null-server (s)
          (nami:set-random-seed 42)
          (true (same-bits-p (render) (render :seed 0)) "the live seed reached a render without :SEED")
          (true (same-bits-p (render :seed (nami:server-seed)) (render :seed 42)))
          (is = 42 (nami:server-seed) "a render changed the live server's seed")))
      (dolist (bad (list -1 (expt 2 64) 1.5))
        (fail (render :seed bad) 'type-error)))))

(define-test server-seed
  (let ((nami:*server* nil))
    (at::with-null-server (s)
      (is = 0 (nami:server-seed))
      (is = 0 (nami:server-seed :server s))
      (is = 99 (nami:set-random-seed 99))
      (is = 99 (nami:server-seed)))
    (let ((s (nami:boot :driver :null :seed 123)))
      (unwind-protect
           (progn
             (is = 123 (nami:server-seed :server s))
             (is = 5 (nami:set-random-seed 5 :server s))
             (is = 5 (nami:server-seed :server s)))
        (nami:quit s)))))

(defun check-seed-refused (thunk bad argument)
  "Checks that THUNK signals the TYPE-ERROR of the explicit CHECK-TYPE of
ARGUMENT (its symbol), whose value is BAD: its message names the argument, as
a type-error from a foreign call does not."
  (let ((c (handler-case (progn (funcall thunk) nil)
             (type-error (c) c))))
    (true c "~A ~S did not signal a type-error" argument bad)
    (when c
      (is eql bad (type-error-datum c))
      (let* ((*print-pretty* nil)
             (text (princ-to-string c)))
        (true (search (format nil "The value of ~S is ~S" argument bad) text) "~A" text)))))

(define-test seed-edges
  ;; Review focus 3: 0 and 2^64 - 1 round-trip through the wire and
  ;; SERVER-SEED; -1, 2^64 and 1.5 are a TYPE-ERROR naming the argument,
  ;; from each function's own check, before it looks at the synthdef or ugen
  ;; it is given, and the server keeps its seed.
  (let ((nami:*server* nil))
    (at::with-null-server (s)
      (dolist (n (list 0 (1- (expt 2 64))))
        (is = n (nami:set-random-seed n :server s))
        (is = n (nami:server-seed :server s)))
      (nami:set-random-seed 5 :server s)
      (dolist (bad (list -1 (expt 2 64) 1.5))
        (check-seed-refused (lambda () (nami:set-random-seed bad :server s)) bad 'nami::n)
        (is = 5 (nami:server-seed :server s))))
    (dolist (bad (list -1 (expt 2 64) 1.5))
      (check-seed-refused (lambda () (nami:boot :driver :null :seed bad)) bad 'nami::seed))
    (is eq nil nami:*server*)
    (at::with-scratch-synthdef-cache (cache)
      (nami:defsynth random-test-noise () (out 0 (white-noise)))
      (at::with-null-server (s)
        (dolist (bad (list -1 (expt 2 64) 1.5))
          (check-seed-refused (lambda () (nami:play 'random-test-noise :seed bad)) bad 'nami::seed)
          (check-seed-refused (lambda () (nami:play 'no-such-synthdef :seed bad)) bad 'nami::seed)))
      (dolist (bad (list -1 (expt 2 64) 1.5))
        (check-seed-refused (lambda () (am:run-synthdef 'random-test-noise :frames 64 :seed bad)) bad 'nami-engine/measure::seed)
        (check-seed-refused (lambda () (am:run-synthdef 'no-such-synthdef :frames 64 :seed bad)) bad 'nami-engine/measure::seed)
        (check-seed-refused (lambda () (am:ugen-output '(white-noise) 64 :seed bad)) bad 'nami-engine/measure::seed)
        (check-seed-refused (lambda () (am:ugen-output '(no-such-ugen) 64 :seed bad)) bad 'nami-engine/measure::seed))
      ;; 2^64 - 1 reaches the engine: xoshiro-ref node 0xFFFFFFFFFFFFFFFF
      ;; 281474976710657 = 16451716595997072789.
      (let ((top (first (render-random 'random-test-noise :global (1- (expt 2 64))))))
        (print-random-bits "render, global seed 2^64 - 1" top)
        (is equal '(#xBFE8BA5F12FFD79A #x3FEA5574FEB2892E #xBFDC89F5B5C3E154) (random-test-bits top 3))
        (true (same-bits-p top (am:white-noise 4800 :seed 16451716595997072789)))))))

(define-test dust-density
  ;; 10 s at density 50: Poisson, 500 +- 90 (4 sigma); the count is exact
  ;; (xoshiro-ref dust 1 50 48000 480000 = 496). Every impulse is in (0, 1).
  (at::with-scratch-synthdef-cache (cache)
    (nami:defsynth random-test-dust () (out 0 (dust 50)))
    (let* ((out (first (am:run-synthdef 'random-test-dust :frames 480000 :seed 1)))
           (count (count-if #'plusp out)))
      (format t "~&;; dust 50, 10 s, seed 1: ~D impulses~%" count)
      (true (<= 410 count 590) "~D impulses, not 500 +- 90" count)
      (is = 496 count)
      (true (every (lambda (x) (and (<= 0 x) (< x 1))) out)))))

(define-test random-simd
  ;; A multichannel random call is a call per channel, each its own stream:
  ;; SIMD and scalar builds are bit-equal at widths 2 and 3.
  (at::with-scratch-synthdef-cache (cache)
    (nami:defsynth random-test-simd-2 ((f1 300) (f2 1234.5d0))
      (out 0 (lf-noise1 (list f1 f2))))
    (nami:defsynth random-test-simd-3 ((f1 300) (f2 1234.5d0) (f3 4321))
      (out 0 (lf-noise0 (list f1 f2 f3))))
    (nami:defsynth random-test-simd-3b ()
      (out 0 (rand-uniform (list -1 0 2) (list 1 3 4))))
    (dolist (name '(random-test-simd-2 random-test-simd-3 random-test-simd-3b))
      (let ((simd (am:run-synthdef name :frames 4096 :seed 11 :simd t))
            (scalar (am:run-synthdef name :frames 4096 :seed 11 :simd nil)))
        (is = (length simd) (length scalar))
        (loop for a in simd
              for b in scalar
              for c from 0
              do (true (same-bits-p a b) "~A channel ~D: SIMD and scalar differ" name c))
        ;; The channels are different streams.
        (false (same-bits-p (first simd) (second simd)) "~A: channels 0 and 1 are equal" name)))))

;; Every random call, also of a ugen that calls a random ugen, is a call of
;; its own, although its form and arguments are those of another.
(nami:defugen random-test-gated (gain)
  :description "Test: white noise through a gain."
  (* gain (white-noise)))

(define-test random-calls-not-shared
  (at::with-scratch-synthdef-cache (cache)
    (flet ((noise (k) (am:white-noise 256 :seed (+ 20 k)))
           (sum (vectors) (reduce (lambda (a b) (map '(simple-array double-float (*)) #'+ a b)) vectors)))
      ;; Calls through another ugen, one of them multichannel.
      (nami:defsynth random-test-nested ()
        (out 0 (list (random-test-gated 1) (random-test-gated 1) (white-noise)))
        (out 3 (random-test-gated (list 1 1))))
      (loop for channel in (am:run-synthdef 'random-test-nested :frames 256 :seed 20)
            for k from 0
            do (true (same-bits-p channel (noise k)) "channel ~D is not call ~D" k k))
      ;; A constant loop: a call per iteration, whether or not it reads the variable.
      (nami:defsynth random-test-loop ()
        (out 0 (list (loop for i below 3 sum (white-noise))
                     (loop for i below 3 sum (* (- (+ i 1) i) (white-noise))))))
      (destructuring-bind (a b) (am:run-synthdef 'random-test-loop :frames 256 :seed 20)
        (true (same-bits-p a (sum (list (noise 0) (noise 1) (noise 2)))))
        (true (same-bits-p b (sum (list (noise 3) (noise 4) (noise 5)))))))
    ;; A runtime loop's iterations would share one stream: a compile error.
    ;; The message says so. A ugen that calls a random ugen counts too.
    (dolist (form '((loop for i below n sum (white-noise))
                    (loop for i below n when (> (white-noise) 0) sum i)
                    (loop for i below n sum (random-test-gated 1))
                    (loop for i below n sum (loop for j below 2 sum (white-noise)))))
      (let ((c (handler-case
                   (progn (eval `(nami:defsynth random-test-runtime-loop
                                     ((n :type :int :range (0 4) :default 2))
                                   (out 0 ,form)))
                          nil)
                 (nami:synth-compile-error (c) c))))
        (true c "no compile error for ~S" form)
        (when c
          (let ((text (substitute #\Space #\Newline (princ-to-string c))))
            (true (search "A random ugen inside a runtime LOOP" text) "~A" text)
            (true (search "would share one random stream" text) "~A" text)))))
    ;; Drawn outside the loop, it is fine.
    (finish (eval '(nami:defsynth random-test-runtime-loop ((n :type :int :range (0 4) :default 2))
                    (out 0 (let ((x (white-noise))) (loop for i below n sum (* i x)))))))
    ;; %RANDOM-BITS is for ugen bodies only.
    (fail (eval '(nami:defsynth random-test-bits-outside () (out 0 (%random-bits))))
        'nami:synth-compile-error)))

(define-test random-contracts
  ;; The random ugens have contract tests, which the contract suite runs. Here
  ;; only their check 5: it compares SIMD and scalar for a random ugen with an
  ;; expanding input, and skips comparing a lane with a width-1 run, saying why
  ;; (plan 3b2 S6).
  (at::with-scratch-synthdef-cache (cache)
    (let ((ugens '(white-noise rand-uniform rand-bipolar irand dust lf-noise0 lf-noise1)))
      (prebuild-simd-and-scalar
       (loop for ugen in ugens
             append (loop for width from 1 to 4
                          collect (nami::define-ugen-test-synthdef ugen :width width))))
      (dolist (ugen ugens)
        (true (find-test (format nil "CONTRACT/~A" (symbol-name ugen)) :nami-engine/contract-tests)
              "no contract test for ~A" ugen)
        (multiple-value-bind (failed passed skipped)
            (nami-engine/contract-tests::run-checks ugen '(am::check-simd))
          (is equal '() failed "~A failed: ~S" ugen failed)
          (when (member ugen '(lf-noise0 lf-noise1 rand-uniform irand dust))
            (dolist (width '(2 3 4))
              (true (some (lambda (d) (and (search "contract 5 (simd vs scalar)" d)
                                           (search (format nil "width ~D" width) d)
                                           (search "SIMD and scalar are bit-identical" d)))
                          passed)
                    "~A: no passed SIMD-vs-scalar result at width ~D" ugen width))
            (true (some (lambda (d) (and (search "contract 5 (simd vs scalar)" d)
                                         (search "draws random numbers" d)))
                        skipped)
                  "~A: no skip of the lane-vs-width-1 comparison: ~S" ugen skipped)))))))
