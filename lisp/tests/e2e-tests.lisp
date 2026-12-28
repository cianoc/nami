(in-package #:nami-engine/tests)

;;; End to end: PLAY, SET-PARAM and FREE through RENDER-OFFLINE, checked
;;; against the Lisp reference (reference.lisp) and a committed golden file.
;;; Synthdefs are built into a scratch cache under build/.

;;; Reading WAV files (RIFF WAVE, format 3 IEEE float, 32 or 64 bits,
;;; interleaved), as engine/core/wav.odin writes them.

(defun read-u16 (octets pos) (logior (aref octets pos) (ash (aref octets (1+ pos)) 8)))

(defun read-u32 (octets pos)
  (loop for i below 4 sum (ash (aref octets (+ pos i)) (* 8 i))))

(defun read-u64 (octets pos)
  (loop for i below 8 sum (ash (aref octets (+ pos i)) (* 8 i))))

(defun read-wav (path)
  "Reads the float WAV file PATH. Returns (values channels sample-rate), where
CHANNELS is a list of (simple-array double-float (frames)), one per channel."
  (let ((octets (with-open-file (s path :element-type '(unsigned-byte 8))
                  (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
                    (read-sequence v s)
                    v))))
    (assert (and (>= (length octets) 12)
                 (string= "RIFF" (map 'string #'code-char (subseq octets 0 4)))
                 (string= "WAVE" (map 'string #'code-char (subseq octets 8 12))))
            () "~A is not a RIFF WAVE file." path)
    (let ((pos 12) tag nchannels sample-rate bits data-start data-size)
      (loop while (<= (+ pos 8) (length octets))
            do (let ((id (map 'string #'code-char (subseq octets pos (+ pos 4))))
                     (size (read-u32 octets (+ pos 4))))
                 (cond ((string= id "fmt ")
                        (setf tag (read-u16 octets (+ pos 8))
                              nchannels (read-u16 octets (+ pos 10))
                              sample-rate (read-u32 octets (+ pos 12))
                              bits (read-u16 octets (+ pos 22))))
                       ((string= id "data")
                        (setf data-start (+ pos 8) data-size size)))
                 (setf pos (+ pos 8 size (logand size 1)))))
      (assert (and (eql tag 3) (member bits '(32 64)) data-start) ()
              "~A: expected an IEEE float WAV file (format ~S, ~S bits)." path tag bits)
      (let* ((bytes (/ bits 8))
             (frames (floor data-size (* bytes nchannels)))
             (channels (loop repeat nchannels
                             collect (make-array frames :element-type 'double-float))))
        (dotimes (f frames)
          (loop for c from 0
                for channel in channels
                for p = (+ data-start (* bytes (+ c (* f nchannels))))
                do (setf (aref channel f)
                         (if (= bits 64)
                             (nami::bits-double (read-u64 octets p))
                             (coerce (sb-kernel:make-single-float
                                      (let ((u (read-u32 octets p)))
                                        (if (logbitp 31 u) (- u (ash 1 32)) u)))
                                     'double-float)))))
        (values channels sample-rate)))))

(defun max-abs-difference (a b)
  (loop for x across a for y across b maximize (abs (- x y))))

(defun bit-mismatches (got want)
  "(values count first) of the samples of GOT and WANT whose bit patterns
differ; FIRST is (index got want)."
  (let ((count 0) (first nil))
    (loop for x across got for y across want for i from 0
          unless (= (nami::double-bits x) (nami::double-bits y))
            do (incf count)
               (unless first (setf first (list i x y))))
    (values count first)))

;;; The score

(defun render-test-tone (path)
  "Renders the score (see reference.lisp) to PATH (f64) and returns PATH."
  (define-test-tone)
  (nami:render-offline
   (lambda ()
     (let ((node (nami:play 'test-tone :at (nami:samples 100)
                                     :args '(:freq 220 :cutoff 1000 :q 0.707 :amp 0.25))))
       (nami:set-param node :cutoff 2000 :at (nami:samples 1000))
       (nami:free node :at (nami:samples 4000))))
   path
   :duration (nami:samples 4800) :sample-rate 48000 :block-size 64 :format :f64))

(defun repository-file (relative)
  (merge-pathnames relative (nami:repository-root)))

(defparameter *golden-file* "tests/golden/test-tone-48k-64.wav")

(define-test matches-reference
  (with-scratch-synthdef-cache (cache)
    (let ((path (repository-file "build/test-tone.wav")))
      (is equal path (render-test-tone path))
      (multiple-value-bind (channels sample-rate) (read-wav path)
        (is = 48000 sample-rate)
        (is = 2 (length channels))
        (multiple-value-bind (left right) (reference-test-tone 4800)
          (loop for got in channels
                for want in (list left right)
                for name in '(:left :right)
                do (is = 4800 (length got))
                   (when (= 4800 (length got))
                     ;; The reference follows the emitted operation order and
                     ;; the same libm (ugens.lisp): bit for bit.
                     (multiple-value-bind (count first) (bit-mismatches got want)
                       (format t "~&;; ~(~A~): max |engine - reference| = ~,3E~%"
                               name (max-abs-difference got want))
                       (is = 0 count "~A channel: ~D samples differ from the reference, first ~S"
                           name count first))
                     (true (loop for i below 100 always (= 0d0 (aref got i)))
                           "~A: samples 0-99 are not all 0" name)
                     (true (loop for i from 4000 below 4800 always (= 0d0 (aref got i)))
                           "~A: samples 4000-4799 are not all 0" name)
                     ;; The node did play.
                     (true (> (loop for i from 100 below 4000 maximize (abs (aref got i))) 0.01d0)))))))))

(define-test matches-golden
  (let ((golden (repository-file *golden-file*)))
    (true (probe-file golden)
          "~A is missing. Create it from a render that passes MATCHES-REFERENCE: ~
           run the tests (which write build/test-tone.wav), check MATCHES-REFERENCE passed, ~
           then copy build/test-tone.wav to ~A and commit it." golden *golden-file*)
    (when (probe-file golden)
      (with-scratch-synthdef-cache (cache)
        (let ((path (repository-file (format nil "build/test-lisp-golden-~D.wav"
                                             (cffi:foreign-funcall "getpid" :int)))))
          (unwind-protect
               (progn
                 (render-test-tone path)
                 (let ((got (read-wav path))
                       (want (read-wav golden)))
                   (is = 2 (length got))
                   (is = (length want) (length got))
                   (loop for g in got
                         for w in want
                         do (is = (length w) (length g))
                            (when (= (length w) (length g))
                              (multiple-value-bind (count first) (bit-mismatches g w)
                                (format t "~&;; max |engine - golden| = ~,3E~%" (max-abs-difference g w))
                                (is = 0 count "~D samples differ from the golden file, first ~S"
                                    count first))))))
            (uiop:delete-file-if-exists path)))))))

;;; Time values (spec, "Time inside synths") in the engine. The harness is
;;; compared with these renders in types-tests.lisp.

(defun define-time-value-synthdefs ()
  "Defines two synthdefs of two channels that output the time values, and
returns their names: (node-elapsed :samples) and (node-elapsed); then
(session-seconds) and (sample-time)."
  (nami:defsynth time-elapsed () (out 0 (list (node-elapsed :samples) (node-elapsed))))
  (nami:defsynth time-counters () (out 0 (list (session-seconds) (sample-time))))
  (list 'time-elapsed 'time-counters))

(defun render-time-values (name frames start)
  "The two channels of synthdef NAME rendered offline for FRAMES frames at 48
kHz from a node started at sample START, a rational."
  (let ((path (scratch-wav "time-values")))
    (unwind-protect
         (progn
           (nami:render-offline (lambda () (nami:play name :at (/ start 48000)))
                                path :duration (nami:samples frames) :format :f64)
           (read-wav path))
      (uiop:delete-file-if-exists path))))

(define-test time-values-in-the-engine
  (with-scratch-synthdef-cache (cache)
    (destructuring-bind (elapsed counters) (define-time-value-synthdefs)
      ;; Started at sample 1000.25, in the middle of a block.
      (destructuring-bind (samples seconds) (render-time-values elapsed 1200 4001/4)
        (is equalp #(0d0 0d0 0.75d0 1.75d0) (subseq samples 999 1003))
        (loop for i from 1001 below 1200
              for want = (- (float (- i 1000) 1d0) 0.25d0)
              unless (and (= want (aref samples i)) (= (/ want 48000d0) (aref seconds i)))
                do (true nil "sample ~D: ~S samples, ~S seconds" i (aref samples i) (aref seconds i))
                   (return)))
      (destructuring-bind (seconds samples) (render-time-values counters 1200 4001/4)
        (is = 0d0 (aref samples 999))
        (loop for i from 1000 below 1200
              unless (and (= i (aref samples i)) (= (/ (float i 1d0) 48000d0) (aref seconds i)))
                do (true nil "sample ~D: ~S samples, ~S seconds" i (aref samples i) (aref seconds i))
                   (return))))))

(define-test node-elapsed-after-a-late-start
  ;; Asked to start at sample 10.25, after the engine has rendered 1024: the node
  ;; starts late, on a whole sample, and counts from there, not from 10.25.
  (with-scratch-synthdef-cache (cache)
    (let ((name (first (define-time-value-synthdefs)))
          (wav-1 (scratch-wav "elapsed-late-1"))
          (wav-2 (scratch-wav "elapsed-late-2"))
          (s (nami:boot :driver :null)))
      (unwind-protect
           (progn
             (is eq t (nami:await (nami:send-command s :render 1024 (namestring wav-1) :f64) :timeout 10))
             (nami:play name :at (/ 41/4 48000))
             (is eq t (nami:await (nami:send-command s :render 2048 (namestring wav-2) :f64) :timeout 10))
             (is = 1 (getf (nami:engine-status s) :late-events))
             (destructuring-bind (samples seconds) (read-wav wav-2)
               (let ((second (position 0d0 samples :test #'/=)))
                 (true second "the node never ran")
                 (when second
                   (loop for i from second below (length samples)
                         for want from 1d0
                         unless (and (= want (aref samples i)) (= (/ want 48000d0) (aref seconds i)))
                           do (true nil "sample ~D: ~S samples, ~S seconds; expected ~S samples" i
                                    (aref samples i) (aref seconds i) want)
                              (return))))))
        (nami:quit s)
        (uiop:delete-file-if-exists wav-1)
        (uiop:delete-file-if-exists wav-2)))))

(define-test late-notification
  (define-test-tone)
  (with-scratch-synthdef-cache (cache)
    (let* ((lock (bt2:make-lock :name "late test"))
           (received '())
           (old-hook nami:*notification-hook*)
           (wav-1 (scratch-wav "late-1"))
           (wav-2 (scratch-wav "late-2"))
           (s (nami:boot :driver :null)))
      ;; The hook runs on the receiver thread: set the global value.
      (setf nami:*notification-hook*
            (lambda (n) (bt2:with-lock-held (lock) (push n received))))
      (unwind-protect
           (progn
             (is eq t (nami:await (nami:send-command s :render 1024 (namestring wav-1) :f64) :timeout 10))
             (let ((node (nami:play 'test-tone :at (nami:samples 10))))
               (is eq t (nami:await (nami:send-command s :render 2048 (namestring wav-2) :f64) :timeout 10))
               (let ((late (loop with deadline = (+ (get-internal-real-time)
                                                    (* 5 internal-time-units-per-second))
                                 do (let ((l (bt2:with-lock-held (lock)
                                               (find :late received :key #'first))))
                                      (when l (return l)))
                                    (when (> (get-internal-real-time) deadline) (return nil))
                                    (sleep 0.01))))
                 (true late "no late notification arrived")
                 (when late
                   (is = node (getf (rest late) :node-id))
                   (true (>= (getf (rest late) :late-by) 1014)
                         "late by ~S" (getf (rest late) :late-by))
                   ;; Counted by the engine and by the client's receiver.
                   (let ((status (nami:engine-status s)))
                     (is = 1 (getf status :late-events))
                     (is = 0 (getf status :late-notifications-dropped))
                     (is = 1 (getf status :late-notifications-received)))))))
        (setf nami:*notification-hook* old-hook)
        (nami:quit s)
        (uiop:delete-file-if-exists wav-1)
        (uiop:delete-file-if-exists wav-2)))))

(define-test unknown-param
  (define-test-tone)
  (with-scratch-synthdef-cache (cache)
    (with-null-server (s)
      (let* ((node (nami:play 'test-tone))
             (sent (nami::server-next-id s)))
        (fail (nami:set-param node :nope 1) 'nami:unknown-param)
        ;; Nothing was sent.
        (is = sent (nami::server-next-id s))
        (fail (nami:play 'test-tone :args '(:nope 1)) 'nami:unknown-param)
        (is = sent (nami::server-next-id s))
        ;; Known names work.
        (finish (nami:set-param node :cutoff 500))
        (finish (nami:free node))))))

(defun define-swap-tone (level)
  "Defines SWAP-TONE as a constant LEVEL on two channels."
  (ecase level
    (1 (nami:defsynth swap-tone () (out 0 (list 0.25d0 0.25d0))))
    (2 (nami:defsynth swap-tone () (out 0 (list 0.5d0 0.5d0))))))

(define-test redefined-synthdef-plays-current-version
  ;; The engine maps a synthdef name to the library loaded last under it, so
  ;; reverting to an earlier definition (whose library this server loaded
  ;; before) must load it again, or the node would play the other version.
  (with-scratch-synthdef-cache (cache)
    (let ((path (scratch-wav "swap")))
      (unwind-protect
           (progn
             (nami:render-offline
              (lambda ()
                (loop for level in '(1 2 1)
                      for start from 0 by 64
                      do (define-swap-tone level)
                         (nami:free (nami:play 'swap-tone :at (nami:samples start))
                                  :at (nami:samples (+ start 64)))))
              path :duration (nami:samples 192) :format :f64)
             (let ((channels (read-wav path)))
               (is = 2 (length channels))
               (dolist (ch channels)
                 (is = 192 (length ch))
                 (when (= 192 (length ch))
                   (loop for (from want) in '((0 0.25d0) (64 0.5d0) (128 0.25d0))
                         do (true (loop for i from from below (+ from 64)
                                        always (= want (aref ch i)))
                                  "samples ~D-~D are not ~S (sample ~D is ~S)"
                                  from (+ from 63) want from (aref ch from)))))))
        (uiop:delete-file-if-exists path)))))

;;; Synthdef identity: names are display only, libraries are keyed by hash.

(defun add-saw-reference (out freq amp from below &key (sample-rate 48000d0))
  "Adds AMP * saw(FREQ), a node started at sample FROM and ended at BELOW, into
the double-float array OUT, with the emitted operation order (ugens.lisp)."
  (let ((phase 0d0)
        (inc (/ freq sample-rate)))
    (loop for i from from below below
          do (let ((x (- (* 2d0 phase) 1d0)))
               (incf phase inc)
               (decf phase (ffloor phase))
               (incf (aref out i) (* amp x))))
    out))

(define-test two-names-one-library-render
  ;; TONE-A and TONE-B share one library. TONE-A plays [0, 1000) and TONE-B
  ;; [500, 2000): freeing TONE-A must leave TONE-B as it was. Then TONE-A is
  ;; redefined (a new hash, rebinding only its name) and plays [2000, 3000)
  ;; beside a second TONE-B node: each sounds as its own definition.
  (define-tone-pair)
  (with-scratch-synthdef-cache (cache)
    (let ((path (scratch-wav "two-names"))
          (frames 3200))
      (unwind-protect
           (progn
             (nami:render-offline
              (lambda ()
                (nami:free (nami:play 'tone-a :at (nami:samples 0) :args '(:freq 220))
                         :at (nami:samples 1000))
                (nami:free (nami:play 'tone-b :at (nami:samples 500) :args '(:freq 330))
                         :at (nami:samples 2000))
                (nami:defsynth tone-a ((freq 220d0) (amp 0.25d0))
                  (out 0 (list (* amp 0.5d0) (* amp 0.5d0))))
                (nami:free (nami:play 'tone-a :at (nami:samples 2000)) :at (nami:samples 3000))
                (nami:free (nami:play 'tone-b :at (nami:samples 2000) :args '(:freq 330))
                         :at (nami:samples 3000)))
              path :duration (nami:samples frames) :format :f64)
             (let ((want (make-array frames :element-type 'double-float :initial-element 0d0))
                   (channels (read-wav path)))
               (add-saw-reference want 220d0 0.25d0 0 1000)
               (add-saw-reference want 330d0 0.25d0 500 2000)
               (loop for i from 2000 below 3000 do (incf (aref want i) 0.125d0))
               (add-saw-reference want 330d0 0.25d0 2000 3000)
               (is = 2 (length channels))
               (dolist (ch channels)
                 (is = frames (length ch))
                 (when (= frames (length ch))
                   (loop for (from below what) in '((0 500 "tone-a alone")
                                                    (500 1000 "tone-a + tone-b")
                                                    (1000 2000 "tone-b after tone-a is freed")
                                                    (2000 3000 "new tone-a + second tone-b")
                                                    (3000 3200 "silence"))
                         do (multiple-value-bind (count first)
                                (bit-mismatches (subseq ch from below) (subseq want from below))
                              (is = 0 count "~A [~D, ~D): ~D samples differ from the reference, first ~S"
                                  what from below count first)))
                   ;; The windows are not silent where nodes play.
                   (true (> (loop for i from 1000 below 2000 maximize (abs (aref ch i))) 0.1d0))))))
        (uiop:delete-file-if-exists path)))))

(define-test errors-carry-node-name
  ;; Two names bound to one hash, a node each: an engine error about a node
  ;; names it as it was started, name@short-hash.
  (define-tone-pair)
  (with-scratch-synthdef-cache (cache)
    (with-null-server (s)
      (let* ((a (nami:play 'tone-a))
             (b (nami:play 'tone-b))
             (hash6 (subseq (nami:synthdef-hash 'tone-a (nami:server-block-size s)) 0 6))
             (bad-index (length (nami:synthdef-params 'tone-a))))
        (is string= hash6 (subseq (nami:synthdef-hash 'tone-b (nami:server-block-size s)) 0 6))
        (loop for node in (list a b)
              for name in '("tone-a" "tone-b")
              do (let ((c (handler-case
                              (progn (nami:await (nami:send-command s :set-param node -1 0 bad-index 1)
                                               :timeout 10)
                                     nil)
                            (nami:engine-error (e) e))))
                   (true c "no engine-error for ~A" name)
                   (when c
                     (is eq :bad-param (nami:engine-error-kind c))
                     (is = node (nami:engine-error-node-id c))
                     (true (search (format nil "~A@~A" name hash6) (nami:engine-error-message c))
                           "~S does not name ~A@~A" (nami:engine-error-message c) name hash6))))))))

;;; NOW and the scheduling conversion (spec: Time, scheduling and clocks)

(define-test timing-now-seconds-conventions
  ;; NOW = (S + L + (host-now - H) * sr / 1e9) / sr: the render sample being
  ;; heard now, plus L, the speaker time it was scheduled for. H is when
  ;; sample S reaches the speakers.
  (let ((timing (list :seq 2 :sample-time 96000 :host-ns 1000000000 :output-latency 480)))
    (is = (/ (+ 96000 480 480) 48000d0)
        (nami::timing-now-seconds timing (+ 1000000000 10000000) 48000d0)))
  ;; H = 0 (the null driver: no wall clock): the render position plus L,
  ;; whatever the host time.
  (let ((timing (list :seq 2 :sample-time 96000 :host-ns 0 :output-latency 480)))
    (dolist (host-now '(0 1000000000 123456789012345))
      (is = (/ (+ 96000 480) 48000d0) (nami::timing-now-seconds timing host-now 48000d0)))))

(define-test now-agrees-with-scheduling
  ;; The engine renders an event at speaker time T at render position
  ;; T - L (speaker_to_render). Render sample R reaches the speakers at
  ;; H + (R - S) / sr. So an event at (+ (NOW) d) must be heard d seconds
  ;; after NOW was read: R - P = d * sr, where P is the render sample being
  ;; heard when NOW is read. The latency is nonzero here, so applying it
  ;; twice (or not at all) would show.
  (let* ((sr 48000d0)
         (latency 480)
         (server (nami::%make-server :sample-rate sr :output-latency latency))
         (timing (list :seq 2 :sample-time 96000 :host-ns 5000000000 :output-latency latency))
         (host-now (+ 5000000000 250000000)) ; 0.25 s after S reached the speakers
         (position (+ 96000 (* 0.25d0 sr)))  ; P = 108000
         (now (nami::timing-now-seconds timing host-now sr)))
    (dolist (d '(0 1/2 3))
      (multiple-value-bind (wire frac) (nami::wire-time server (+ now d))
        (declare (ignore frac))
        (let ((render (- wire latency)))  ; the engine's speaker_to_render
          (true (<= (abs (- render position (* d sr))) 1)
                "an event at (+ (now) ~A) renders at ~D, heard ~,1F samples from now, not ~,1F"
                d render (- render position) (* d sr)))))
    ;; With no wall clock (host_ns 0) NOW is the record's sample time plus L.
    (is = (/ (+ 96000 480) 48000d0)
        (nami::timing-now-seconds (list :seq 2 :sample-time 96000 :host-ns 0 :output-latency latency)
                                host-now sr))
    ;; (SAMPLES n) addresses render position n directly: the engine's
    ;; subtraction brings the wire time back to n.
    (is = 1234 (- (nami::wire-time server (nami:samples 1234)) latency))))

(define-test now-never-decreases
  ;; Offline (:NULL) time advances only by rendering: one thread renders 10
  ;; times 4096 frames with 200 ms pauses while another reads (NOW) at least
  ;; 100,000 times. NOW never decreases, does not move during a pause (no
  ;; wall-clock extrapolation) and ends at exactly 40960 / 48000.
  (with-null-server (s)
    (let* ((wav (scratch-wav "now-monotonic"))
           (done nil)
           (pause-errors '())
           (renderer
             (bt2:make-thread
              (lambda ()
                (unwind-protect
                     (dotimes (i 10)
                       (nami:await (nami:send-command s :render (* 4096 (1+ i)) (uiop:native-namestring wav) :f32)
                                 :timeout 10)
                       (let ((before (nami:now s)))
                         (sleep 0.2)
                         (let ((after (nami:now s)))
                           (unless (and (= before after) (= before (/ (* 4096 (1+ i)) 48000d0)))
                             (push (list i before after) pause-errors)))))
                  (setf done t)))
              :name "test renderer"))
           (reads 0)
           (decreases 0)
           (previous (nami:now s)))
      (unwind-protect
           (loop until (and done (>= reads 100000))
                 do (let ((v (nami:now s)))
                      (incf reads)
                      (when (< v previous) (incf decreases))
                      (setf previous v)))
        (bt2:join-thread renderer)
        (uiop:delete-file-if-exists wav))
      (is = 0 decreases)
      (true (null pause-errors) "NOW moved or was wrong during a pause: ~S" (reverse pause-errors))
      (is = (/ 40960 48000d0) (nami:now s)))))

(define-test now-not-blocked-by-full-ring
  ;; NOW reads the timing record under its own lock: while one thread waits
  ;; for room in a full command ring (engine stopped), NOW on another thread
  ;; returns at once.
  (with-null-server (s)
    (let* ((pid (uiop:process-info-pid (nami:server-process s)))
           (sender nil)
           (elapsed nil))
      (sb-unix:unix-kill pid sb-unix:sigstop)
      (unwind-protect
           (progn
             (setf sender
                   (bt2:make-thread
                    (lambda ()
                      (ignore-errors
                       (loop repeat 100000
                             do (nami:send-command s :set-param #x0001000000000063 -1 0 0 1))))
                    :name "test ring filler"))
             ;; Wait until the sender is blocked on the full ring.
             (loop repeat 2000
                   until (plusp (nami::server-ring-full-retries s))
                   do (sleep 0.001))
             (true (plusp (nami::server-ring-full-retries s)) "the command ring never filled")
             (let ((start (get-internal-real-time)))
               (nami:now s)
               (setf elapsed (seconds-since start))))
        (sb-unix:unix-kill pid sb-unix:sigcont)
        (when sender (bt2:join-thread sender)))
      (true (< elapsed 0.01) "(now) took ~,4F s while the ring was full" elapsed))))
