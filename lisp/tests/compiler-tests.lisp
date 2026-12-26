(in-package #:nami-engine/tests)

;;; The defsynth compiler (lisp/src/compiler/). These tests read with the
;;; default *READ-DEFAULT-FLOAT-FORMAT* (single-float), so 440.1 below is a
;;; single float. Builds go to a scratch cache under build/, deleted afterwards.

;;; A LOAD_SYNTHDEF entry for synthdef NAME: its library, its hash (the
;;; descriptor's name) and its display name.

(defun load-entry (name &key (block-size 64))
  (multiple-value-bind (library hash) (nami:build-synthdef name :block-size block-size)
    (list (uiop:native-namestring library) hash (nami::synthdef-library-name name))))

(defun ir-ops (ir op)
  (remove op ir :key #'second :test-not #'eq))

(defmacro with-scratch-synthdef-cache ((var) &body body)
  `(let* ((,var (merge-pathnames (format nil "build/test-lisp-synthdefs-~D/"
                                         (cffi:foreign-funcall "getpid" :int))
                                 (nami:repository-root)))
          (nami:*synthdef-cache-directory* ,var))
     (unwind-protect (progn ,@body)
       (uiop:delete-directory-tree ,var :validate t :if-does-not-exist :ignore))))

(defun define-test-tone ()
  ;; The brief's definition, as written: 0.707 and 0.25 are single floats
  ;; here, so it warns (tested in SINGLE-FLOAT-LITERAL); keep the log quiet.
  (handler-bind ((nami:single-float-literal #'muffle-warning))
    (define-test-tone-1)))

(defun define-test-tone-1 ()
  (nami:defsynth test-tone ((freq 220) (cutoff 1000) (q 0.707) (amp 0.25))
    (out 0 (list (* amp (lpf (lf-saw freq) cutoff q))
                 (* amp (lpf (lf-saw freq) cutoff q))))))

(define-test ir-shape
  (define-test-tone)
  (let ((ir (nami:synthdef-ir 'test-tone)))
    ;; Ugens are inlined (defugen.lisp): no node is a ugen call. The two
    ;; identical (lpf (lf-saw freq) cutoff q) are inlined once: one saw (one
    ;; state variable, its phase) and one lpf (two: ic1 and ic2).
    (is = 0 (count-if (lambda (node) (nami::find-ugen (second node))) ir))
    (is = 3 (length (ir-ops ir :fb-var)))
    (is = 1 (length (ir-ops ir :floor)) "one saw")
    (is = 1 (length (ir-ops ir :tan)) "one lpf")
    (let ((outs (ir-ops ir :out)))
      (is = 1 (length outs))
      ;; (id :out bus channel...)
      (is = 0 (third (first outs)))
      (is = 2 (length (cdddr (first outs))))
      ;; Both channels are the one (* amp lpf) node.
      (destructuring-bind (left right) (cdddr (first outs))
        (is = left right)
        (is eq :* (second (nth left ir)))
        (is equal '(:param 3) (subseq (rest (nth (third (nth left ir)) ir)) 0 2))))
    ;; Topological order: every input of a computed node is defined before it.
    (let ((seen '()))
      (dolist (node ir)
        (dolist (in (nami::node-inputs node))
          (true (member in seen) "~S uses ~S before its definition" node in))
        (push (first node) seen)))
    ;; Parameters keep declaration order, with double-float defaults.
    (is equal '(("freq" 220d0) ("cutoff" 1000d0) ("q" 0.707d0) ("amp" 0.25d0))
        (mapcar (lambda (p) (list (first p) (second p))) (nami:synthdef-params 'test-tone)))
    (is = 2 (nami:synthdef-num-outputs 'test-tone))))

(define-test hash-stable
  (define-test-tone)
  (let ((a (nami:synthdef-hash 'test-tone 64))
        (b (nami:synthdef-hash 'test-tone 64))
        (c (nami:synthdef-hash 'test-tone 128)))
    (is = 64 (length a))
    (true (every (lambda (ch) (find ch "0123456789abcdef")) a))
    (is string= a b)
    (isnt string= a c)))

(define-test sha-256-known-answers
  (is string= "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
      (nami::sha-256-hex ""))
  (is string= "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
      (nami::sha-256-hex "abc"))
  (is string= "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"
      (nami::sha-256-hex "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq")))

(define-test single-float-literal
  (let ((warning nil))
    (handler-bind ((style-warning (lambda (c)
                                    (setf warning c)
                                    (muffle-warning c))))
      (nami:defsynth single-float-tone () (out 0 (lf-saw 440.1))))
    (true warning)
    (when warning
      (true (search "*READ-DEFAULT-FLOAT-FORMAT*" (princ-to-string warning))))
    (let ((consts (ir-ops (nami:synthdef-ir 'single-float-tone) :const)))
      (true (find 440.1d0 consts :key #'third)))))

(define-test unknown-form-errors
  (let ((c (handler-case (progn (nami:defsynth bad () (out 0 (wobble 3))) nil)
             (nami:synth-compile-error (e) e))))
    (true c)
    (when c
      (true (search "WOBBLE" (princ-to-string c)))))
  ;; A failed definition is not registered.
  (fail (nami:synthdef-ir 'bad))
  (fail (nami:defsynth bad2 () (out 0 undefined-param)) 'nami:synth-compile-error)
  ;; An input without a default is required; too many inputs is an error.
  (fail (nami:defsynth bad3 () (out 0 (lpf))) 'nami:synth-compile-error)
  (fail (nami:defsynth bad3 () (out 0 (saw 1 2))) 'nami:synth-compile-error)
  (fail (nami:defsynth bad4 () (out 0 (list 1 (list 2 3)))) 'nami:synth-compile-error)
  ;; A nested value cannot be written to a bus (a flat list expands: see
  ;; MULTICHANNEL-EXPANSION-IR).
  (fail (nami:defsynth bad5 () (out 0 (saw (list 1 (list 2 3))))) 'nami:synth-compile-error)
  (fail (nami:defsynth bad6 ((f 1)) (out f 1)) 'nami:synth-compile-error)
  (fail (nami:defsynth bad7 () (saw 3)) 'nami:synth-compile-error))

(define-test builds-and-loads
  (define-test-tone)
  (with-scratch-synthdef-cache (cache)
    (let* ((path (nami:build-synthdef 'test-tone :block-size 64))
           (hash (nami:synthdef-hash 'test-tone 64)))
      (true (probe-file path))
      (true (search hash (namestring path)))
      (true (uiop:subpathp path cache))
      ;; A second call is a cache hit: same file, not rebuilt.
      (let ((written (file-write-date path)))
        (sleep 1.1)
        (is equal path (nami:build-synthdef 'test-tone :block-size 64))
        (is = written (file-write-date path)))
      (with-null-server (s)
        ;; An OK reply resolves the future with T; an ERROR reply signals.
        (is eq t (nami:await (nami:send-command s :load-synthdef (list (load-entry 'test-tone)))
                           :timeout 10))))))

(define-test concurrent-builds-of-one-synthdef
  ;; Six threads of one process build the same fresh synthdef at once: their
  ;; scratch files must not collide, and both get the one complete library.
  (define-test-tone)
  (with-scratch-synthdef-cache (cache)
    (let* ((go (bt2:make-semaphore :name "test start"))
           (threads
             (loop repeat 6
                   collect (nami-engine/test-run:make-test-thread
                            (lambda ()
                              (let ((nami:*synthdef-cache-directory* cache))
                                (bt2:wait-on-semaphore go)
                                (handler-case (nami:build-synthdef 'test-tone :block-size 64)
                                  (error (e) e))))
                            :name "test build")))
           (results (progn (bt2:signal-semaphore go :count 6)
                           (mapcar #'nami-engine/test-run:join-test-thread threads))))
      (true (every #'pathnamep results) "a build failed: ~{~A~^; ~}"
            (remove-if #'pathnamep results))
      (when (every #'pathnamep results)
        (true (every (lambda (p) (equal p (first results))) results))
        (true (probe-file (first results)))
        (with-null-server (s)
          (is eq t (nami:await (nami:send-command s :load-synthdef (list (load-entry 'test-tone)))
                             :timeout 10))))
      ;; No scratch file is left behind.
      (is equal '() (remove-if (lambda (p) (member (pathname-name p) '("synth") :test #'string=))
                               (directory (merge-pathnames "*/*.*" cache)))))))

(define-test build-error-carries-odin-output
  (define-test-tone)
  (with-scratch-synthdef-cache (cache)
    ;; An unknown flag makes Odin fail; the condition carries its output.
    (let* ((nami::*extra-odin-flags* '("-definitely-not-a-flag"))
           (c (handler-case (progn (nami:build-synthdef 'test-tone :block-size 64) nil)
                (nami:synth-build-error (e) e))))
      (true c)
      (when c
        (true (plusp (length (nami:synth-build-error-output c))))
        (true (search "definitely-not-a-flag" (nami:synth-build-error-output c))))
      ;; Nothing that looks cached is left behind.
      (false (directory (merge-pathnames (format nil "*/synth.~A" (nami:shared-library-extension))
                                         cache))))))

(define-test test-tone-renders
  ;; A smoke test of the emitted process code through the engine (the exact
  ;; comparison against a Lisp reference renderer comes later): both channels
  ;; carry the same signal, at a plausible level for amp 0.25.
  (define-test-tone)
  (with-scratch-synthdef-cache (cache)
    (let ((wav (scratch-wav "test-tone")))
      (unwind-protect
           (with-null-server (s)
             (nami:await (nami:send-command s :load-synthdef (list (load-entry 'test-tone))) :timeout 10)
             (nami:await (nami:send-command s :new-node 1 "test-tone" -1 0 '(0 440)))
             (nami:await (nami:send-command s :render 4800 (uiop:native-namestring wav) :f64) :timeout 10)
             (let* ((samples (read-wav-f64 wav))
                    (peak (reduce #'max samples :key #'abs)))
               (is = 9600 (length samples))
               (true (loop for i below (length samples) by 2
                           always (= (aref samples i) (aref samples (1+ i)))))
               (true (< 0.05d0 peak 0.3d0) "peak ~F" peak)))
        (uiop:delete-file-if-exists wav)))))

(define-test constant-arithmetic-builds-and-renders
  ;; Arithmetic on constants only: as a ugen input, as an output, and as an
  ;; audio-rate lpf's freq and q (its input is audio, so its coefficients are
  ;; computed per sample).
  (nami:defsynth const-saw-freq () (out 0 (lf-saw (+ 100 200))))
  (nami:defsynth const-output () (out 0 (* 0.5d0 0.5d0)))
  (nami:defsynth const-lpf-args ((f 1d0))
    (out 0 (lpf (lf-saw (+ 100d0 (* 50d0 (lf-saw f)))) (* 2d0 500d0) (+ 0.5d0 0.5d0))))
  (with-scratch-synthdef-cache (cache)
    (with-null-server (s)
      (dolist (name '(const-saw-freq const-output const-lpf-args))
        (is eq t (nami:await (nami:send-command s :load-synthdef (list (load-entry name)))
                           :timeout 10)
            "~S did not load" name)))
    ;; The constant output renders exactly 0.25 on bus 0.
    (let ((wav (scratch-wav "const-output")))
      (unwind-protect
           (with-null-server (s)
             (nami:await (nami:send-command s :load-synthdef (list (load-entry 'const-output)))
                       :timeout 10)
             (nami:await (nami:send-command s :new-node 1 "const-output" -1 0 '()))
             (nami:await (nami:send-command s :render 128 (uiop:native-namestring wav) :f64) :timeout 10)
             (let ((samples (read-wav-f64 wav)))
               (is = 256 (length samples))
               (true (loop for i below 256 by 2 always (= 0.25d0 (aref samples i))))))
        (uiop:delete-file-if-exists wav)))))

;;; Rate classes (loop-ir.lisp): constant, init, block, sample.

(defun define-rate-probe ()
  ;; Internal: it reads (%input 0). 0.7 is a single float here; keep the log quiet.
  (handler-bind ((nami:single-float-literal #'muffle-warning))
    (nami::define-synthdef 'rate-probe '((f 440))
                         '((out 0 (+ (* 2 pi) (* (sample-rate) 0.5) f
                                     (lpf (%input 0) f 0.7) (lpf (%input 0) 1000 0.7))))
                         :internal t)))

(defun rate-probe-sums (ir)
  "The four + nodes of RATE-PROBE's top-level sum, innermost first: it folds
left, ((((2pi + sr/2) + f) + lpf1) + lpf2)."
  (let ((sums (list (nth (fourth (first (ir-ops ir :out))) ir))))
    (loop repeat 3 do (push (nth (third (first sums)) ir) sums))
    sums))

(define-test rate-classes
  (define-rate-probe)
  (let* ((ir (nami:synthdef-ir 'rate-probe))
         (classes (nami::node-rate-classes ir)))
    (flet ((rate-of (node) (aref classes (first node))))
      (is = (length ir) (length classes))
      (let ((sums (rate-probe-sums ir)))
        (true (every (lambda (n) (eq :+ (second n))) sums))
        (destructuring-bind (two-pi half-sr) (mapcar (lambda (i) (nth i ir)) (cddr (first sums)))
          ;; (* 2 pi) multiplies two constants; (* (sample-rate) 0.5) the sample rate.
          (is equal '(:const :const) (mapcar (lambda (i) (second (nth i ir))) (cddr two-pi)))
          (is eq :sample-rate (second (nth (third half-sr) ir)))
          (is eq :init (rate-of two-pi))
          (is eq :init (rate-of half-sr)))
        ;; The sum folds left: init + init, then + f, then + each lpf.
        (is equal '(:init :block :sample :sample) (mapcar #'rate-of sums))
        ;; Each lpf's value (inlined) is computed every sample.
        (dolist (sum (cddr sums))
          (is eq :sample (aref classes (fourth sum)))))
      (is eq :init (rate-of (first (ir-ops ir :sample-rate))))
      (is eq :block (rate-of (first (ir-ops ir :param))))
      (is eq :sample (rate-of (first (ir-ops ir :input))))
      (dolist (node (ir-ops ir :fb-var)) (is eq :sample (rate-of node)))
      (dolist (node (ir-ops ir :const)) (is eq :constant (rate-of node)))
      ;; The lpf coefficients: init-rate for the constant cutoff, block-rate
      ;; for the parameter.
      (is equal '(:block :init) (sort (mapcar #'rate-of (ir-ops ir :tan)) #'string<)))))

(define-test loop-ir-phases
  (define-rate-probe)
  (let* ((ir (nami:synthdef-ir 'rate-probe))
         (lir (nami::lower-to-loop-ir ir))
         (classes (nami::node-rate-classes ir))
         (tans (mapcar #'first (ir-ops ir :tan))))
    (flet ((values-in (steps)
             (loop for (kind id) in steps when (eq kind :value) collect id)))
      ;; LOAD: every init node, in IR order, among them the coefficients of
      ;; the lpf with a constant cutoff (its tan).
      (is equal (loop for node in ir when (eq :init (aref classes (first node))) collect (first node))
          (values-in (nami::loop-ir-load lir)))
      (is = (length (nami::loop-ir-load lir)) (length (values-in (nami::loop-ir-load lir))))
      (is = 1 (count-if (lambda (id) (member id tans)) (values-in (nami::loop-ir-load lir))))
      ;; UPDATE: one group, for parameter 0: the block sum and the first
      ;; lpf's coefficients (its tan among them), every block node but the
      ;; parameter.
      (let ((update (nami::loop-ir-update lir)))
        (is = 1 (length update))
        (is equal '(0) (first (first update)))
        (is equal (loop for node in ir
                        when (and (eq :block (aref classes (first node))) (not (eq :param (second node))))
                          collect (first node))
            (values-in (second (first update))))
        (true (member (first (second (rate-probe-sums ir))) (values-in (second (first update)))))
        (is = 1 (count-if (lambda (id) (member id tans)) (values-in (second (first update))))))
      ;; SEGMENT: the sample nodes, in IR order.
      (is equal (loop for node in ir when (eq :sample (aref classes (first node))) collect (first node))
          (nami::loop-ir-segment lir)))))

(defun emitted-source (name)
  (with-output-to-string (s)
    (with-standard-io-syntax
      (nami::emit-synthdef s :name (string-downcase (symbol-name name))
                           :loop-ir (nami::lower-to-loop-ir (nami:synthdef-ir name))
                           :num-outputs (nami:synthdef-num-outputs name)
                           :hash (make-string 64 :initial-element #\0) :block-size 64))))

(defun proc-text (source name)
  "The text of the package-level proc NAME in SOURCE, from its declaration
to the closing brace in column 0."
  (let* ((start (search (format nil "~%~A :: " name) source))
         (end (and start (search (format nil "~%}~%") source :start2 (1+ start)))))
    (and start end (subseq source start end))))

(defun count-of (needle haystack)
  (loop with n = 0
        for i = (search needle haystack) then (search needle haystack :start2 (1+ i))
        while i do (incf n)
        finally (return n)))

(define-test constant-cutoff-hoisted
  ;; Single floats here: 0.7 warns. Quiet.
  (handler-bind ((nami:single-float-literal #'muffle-warning))
    (nami:defsynth hoist-constant-cutoff () (out 0 (lpf (lf-saw 100) 1000 0.7)))
    (nami:defsynth hoist-param-cutoff ((cutoff 1000)) (out 0 (lpf (lf-saw 100) cutoff 0.7))))
  (let ((source (emitted-source 'hoist-constant-cutoff)))
    (is = 1 (count-of "m_tan(" (proc-text source "load")))
    (is = 1 (count-of "m_tan(" source) "m_tan is called outside load"))
  (let ((source (emitted-source 'hoist-param-cutoff)))
    (is = 0 (count-of "m_tan(" (proc-text source "load")))
    (is = 1 (count-of "m_tan(" (proc-text source "update")))
    (is = 1 (count-of "m_tan(" source) "m_tan is called outside update")))

(defun render-mono (name frames)
  "Renders FRAMES frames of a node of synthdef NAME (no arguments) in a null
server; returns bus 0's samples."
  (let ((wav (scratch-wav (string-downcase (symbol-name name)))))
    (unwind-protect
         (with-null-server (s)
           (nami:await (nami:send-command s :load-synthdef (list (load-entry name))) :timeout 10)
           (nami:await (nami:send-command s :new-node 1 (nami::synthdef-library-name name) -1 0 '()))
           (nami:await (nami:send-command s :render frames (uiop:native-namestring wav) :f64) :timeout 10)
           (let ((samples (read-wav-f64 wav)))
             (loop for i below (length samples) by 2 collect (aref samples i))))
      (uiop:delete-file-if-exists wav))))

(define-test constant-zero-divisor-is-infinite
  ;; A divisor that is zero only after constant arithmetic passes the Lisp
  ;; check; the engine computes it (in load) as IEEE: 1/0 = +inf, 1/-0 = -inf.
  (nami:defsynth zero-after-arithmetic () (out 0 (/ 1 (- 1 1))))
  (nami:defsynth negative-zero-divisor () (out 0 (/ 1 (- 0d0))))
  (with-scratch-synthdef-cache (cache)
    (loop for (name expected) in `((zero-after-arithmetic ,sb-ext:double-float-positive-infinity)
                                   (negative-zero-divisor ,sb-ext:double-float-negative-infinity))
          do (let ((samples (handler-case (render-mono name 128)
                              (error (e) (format nil "~A" e)))))
               (true (listp samples) "~S: ~A" name samples)
               (when (listp samples)
                 (is = 128 (length samples))
                 (true (every (lambda (x) (eql x expected)) samples)
                       "~S: first sample ~S" name (first samples)))))))

;;; Identity: a synthdef's hash covers its body, not its name.

(defun define-tone-pair ()
  "Defines TONE-A and TONE-B with identical bodies: amp * saw(freq) on two channels."
  (nami:defsynth tone-a ((freq 220d0) (amp 0.25d0))
    (out 0 (list (* amp (lf-saw freq)) (* amp (lf-saw freq)))))
  (nami:defsynth tone-b ((freq 220d0) (amp 0.25d0))
    (out 0 (list (* amp (lf-saw freq)) (* amp (lf-saw freq))))))

(define-test shared-library-for-identical-bodies
  (define-tone-pair)
  (is string= (nami:synthdef-hash 'tone-a 64) (nami:synthdef-hash 'tone-b 64))
  (isnt string= (nami:synthdef-hash 'tone-a 64) (nami:synthdef-hash 'tone-a 128))
  (with-scratch-synthdef-cache (cache)
    (let* ((before (nami::odin-build-count))
           (a (nami:build-synthdef 'tone-a :block-size 64))
           (b (nami:build-synthdef 'tone-b :block-size 64)))
      (is equal a b)
      (is = 1 (- (nami::odin-build-count) before) "Odin ran ~D times"
          (- (nami::odin-build-count) before))
      ;; The library holds the hash, as its name and its bytes, and no
      ;; user-chosen name.
      (let ((hash (nami:synthdef-hash 'tone-a 64))
            (source (uiop:read-file-string (merge-pathnames "synth.odin" a))))
        (true (search (format nil "name          = \"~A\"," hash) source))
        (true (search (format nil "hash          = {0x~A, 0x~A," (subseq hash 0 2) (subseq hash 2 4))
                      source))
        (false (search "tone" (string-downcase source)))))))

(defun emitted-test-tone-source ()
  (define-test-tone)
  (with-output-to-string (s)
    (with-standard-io-syntax
      (nami::emit-synthdef s :name "test_tone" :loop-ir (nami::lower-to-loop-ir (nami:synthdef-ir 'test-tone))
                           :num-outputs 2 :hash (make-string 64 :initial-element #\0)
                           :block-size 64))))

(define-test emitted-imports-only-abi
  (let* ((source (emitted-test-tone-source))
         (lines (uiop:split-string source :separator '(#\Newline)))
         (imports (remove-if-not (lambda (l) (search "import " l)) lines)))
    (true (find "import \"engine:abi\"" lines :test #'string=))
    (true (find "foreign import libm \"system:m\"" lines :test #'string=))
    ;; base:intrinsics (allowed: Global Constraints) for opaque()'s volatile load.
    (is equal '("import \"engine:abi\"" "import \"base:intrinsics\"" "foreign import libm \"system:m\"")
        imports)))

(define-test abi-package-has-no-tests
  (is equal '() (directory (merge-pathnames "engine/abi/*_test.odin" (nami:repository-root)))))

;;; The ugen registry (ugens.lisp)

(defun ugen-input (ugen name)
  "The normalized input spec (name &key role range default units) NAME (a
string) of UGEN's metadata."
  (find name (getf (nami:ugen-metadata ugen) :inputs)
        :key (lambda (input) (symbol-name (first input))) :test #'string-equal))

(define-test registry-metadata
  (let ((lpf (nami:ugen-metadata 'lpf)))
    (true lpf)
    (is = 0 (getf lpf :latency))
    (is = 1 (getf lpf :min-block-size))
    (is equal '("IN" "FREQ" "Q") (mapcar (lambda (i) (symbol-name (first i))) (getf lpf :inputs)))
    (let ((in (ugen-input 'lpf "in"))
          (freq (ugen-input 'lpf "freq"))
          (q (ugen-input 'lpf "q")))
      ;; Inputs have no roles: rate classes decide what is a coefficient.
      (dolist (input (list in freq q))
        (false (member :role (rest input)) "~S has a role" input))
      (is equal nil (getf (rest in) :range))
      (is equal '(10d0 96000d0) (getf (rest freq) :range))
      (is equal '(0.1d0 40d0) (getf (rest q) :range))
      (is = 0.707d0 (getf (rest q) :default)))
    (is equal "FREQ" (symbol-name (second (getf lpf :characteristic))))
    (is eq :cutoff (first (getf lpf :characteristic)))
    (true (functionp (getf lpf :reference)))
    ;; The IR template replaces the Odin code generators.
    (false (member :coefficients lpf))
    (false (member :sample lpf))
    (let ((template (getf lpf :template)))
      (true template)
      (is equal '((0 :arg 0 1) (1 :arg 1 1) (2 :arg 2 1)) (subseq (getf template :nodes) 0 3))
      (is equal '(t t t) (getf template :expands))
      (is = 2 (count :fb-var (getf template :nodes) :key #'second) "ic1 and ic2")
      (is = 2 (count :fb (getf template :nodes) :key #'second)))
    (is equal '(nami::ic1 nami::ic2) (getf lpf :state))
    (is equal '("tan") (getf lpf :libm)))
  (let ((saw (nami:ugen-metadata 'saw)))
    (true saw)
    (is eq :fundamental (first (getf saw :characteristic)))
    (false (member :role (rest (ugen-input 'saw "freq")))))
  ;; Found by symbol name, from any package; unknown names give NIL.
  (is equal (nami:ugen-metadata 'lpf) (nami:ugen-metadata 'nami::lpf))
  (false (nami:ugen-metadata 'no-such-ugen)))

(define-test built-in-ugens-named-from-any-package
  ;; Users write 'lpf in their own package; the symbol need not be NAMI's.
  (let ((package (make-package "PLAIN-USER-PACKAGE" :use '())))
    (unwind-protect
         (let ((lpf (intern "LPF" package)))
           (is eq package (symbol-package lpf))
           (is equal (nami:ugen-metadata 'nami::lpf) (nami:ugen-metadata lpf))
           (is equal (multiple-value-list (nami:ugen-test-synthdef 'nami::lpf))
               (multiple-value-list (nami:ugen-test-synthdef lpf))))
      (delete-package package))))

(define-test sample-time-exported
  ;; NAMI:SAMPLE-TIME and its reader are public (nami-sound converts times).
  (let ((time (nami:samples 123)))
    (true (typep time 'nami:sample-time))
    (false (typep 123 'nami:sample-time))
    (is = 123 (nami:sample-time-n time))
    (is = -5 (nami:sample-time-n (nami:samples -5)))
    (fail (nami:sample-time-n (read-from-string "123")) 'type-error)))

(define-test input-op-is-internal
  ;; (%input k) is not part of the user language.
  (fail (nami:defsynth uses-input () (out 0 (%input 0))) 'nami:synth-compile-error))

;;; The first ugens (ugen-library.lisp) and the - and / graph ops

(define-test first-ugens-metadata
  (flet ((characteristic (ugen)
           (let ((c (getf (nami:ugen-metadata ugen) :characteristic)))
             (list (first c) (symbol-name (second c)))))
         (input (ugen name key)
           (getf (rest (ugen-input ugen name)) key)))
    (dolist (u '(sin-osc saw pulse lf-saw lf-pulse lpf hpf bpf onepole))
      (true (nami:ugen-metadata u) "~A is not defined" u)
      (is = 0 (getf (nami:ugen-metadata u) :latency) "~A latency" u))
    (is equal '(:fundamental "FREQ") (characteristic 'sin-osc))
    (is equal '(:fundamental "FREQ") (characteristic 'pulse))
    (is equal '(:cutoff "FREQ") (characteristic 'hpf))
    (is equal '(:center "FREQ") (characteristic 'bpf))
    (is equal '(:cutoff "FREQ") (characteristic 'onepole))
    (is equal '("sin" "floor") (getf (nami:ugen-metadata 'sin-osc) :libm))
    (is equal '("exp") (getf (nami:ugen-metadata 'onepole) :libm))
    (is equal '(0d0 96000d0) (input 'sin-osc "freq" :range))
    (is equal '("FREQ" "WIDTH")
        (mapcar (lambda (i) (symbol-name (first i))) (getf (nami:ugen-metadata 'pulse) :inputs)))
    (is equal '(0d0 1d0) (input 'pulse "width" :range))
    (is = 0.5d0 (input 'pulse "width" :default))
    (dolist (u '(hpf bpf))
      (is equal '("IN" "FREQ" "Q")
          (mapcar (lambda (i) (symbol-name (first i))) (getf (nami:ugen-metadata u) :inputs)))
      (is equal '(10d0 96000d0) (input u "freq" :range))
      (is equal '(0.1d0 40d0) (input u "q" :range))
      (is = 0.707d0 (input u "q" :default)))
    (is equal '("IN" "FREQ")
        (mapcar (lambda (i) (symbol-name (first i))) (getf (nami:ugen-metadata 'onepole) :inputs)))
    (is equal '(1d0 96000d0) (input 'onepole "freq" :range))
    (dolist (u '(sin-osc saw pulse lf-saw lf-pulse lpf hpf bpf onepole))
      (dolist (i (getf (nami:ugen-metadata u) :inputs))
        (false (member :role (rest i)) "~A: ~S has a role" u i)))))

(define-test subtraction-and-division-ir
  (nami:defsynth arith ((a 1) (b 2) (c 3))
    (out 0 (list (- a b c) (/ a b))))
  (let ((ir (nami:synthdef-ir 'arith)))
    ;; - folds left into binary nodes, keeping operand order.
    (let ((subs (ir-ops ir :-)))
      (is = 2 (length subs))
      (is equal '(0 1) (cddr (first subs)))
      (is equal (list (first (first subs)) 2) (cddr (second subs))))
    (let ((divs (ir-ops ir :/)))
      (is = 1 (length divs))
      (is equal '(0 1) (cddr (first divs)))))
  (fail (nami:defsynth bad-sub () (out 0 (-))) 'nami:synth-compile-error)
  (fail (nami:defsynth bad-div () (out 0 (/ 1 2 3))) 'nami:synth-compile-error)
  (fail (nami:defsynth bad-div () (out 0 (/))) 'nami:synth-compile-error)
  ;; - and / are reserved, like + and *.
  (fail (nami::register-ugen '- '() '(1d0)))
  (fail (nami::register-ugen '/ '() '(1d0))))

(define-test unary-minus-and-reciprocal-ir
  (nami:defsynth unary ((x 2))
    (out 0 (list (- x) (/ x) (- 0d0) (/ x 4) 1d0)))
  (let* ((ir (nami:synthdef-ir 'unary))
         (neg (ir-ops ir :neg))
         (divs (ir-ops ir :/)))
    ;; (- x) is one :neg node on the parameter; (- 0d0) another on a constant,
    ;; not folded.
    (is = 2 (length neg))
    (is equal '(0) (cddr (first neg)))
    (is equal (list :const 0d0) (rest (nth (third (second neg)) ir)))
    (is = 0 (count :- ir :key #'second))
    ;; (/ x) is 1d0 / x; (/ x 4) is untouched.
    (is = 2 (length divs))
    (let ((const (nth (third (first divs)) ir)))
      (is equal (list :const 1d0) (rest const))
      (is = 0 (fourth (first divs))))
    (is eql 0 (third (second divs)))
    ;; The constant 1d0 is shared with any other 1d0 in the body.
    (is = 1 (count '(:const 1d0) ir :key #'rest :test #'equal))
    (is = (third (first divs)) (car (last (first (ir-ops ir :out)))) "the literal 1d0 is not interned"))
  ;; -0d0 and 0d0 are different constants, never merged.
  (nami:defsynth zeros () (out 0 (list (- 0d0) (- -0d0))))
  (is = 2 (count :const (nami:synthdef-ir 'zeros) :key #'second))
  ;; (/ 0) is a division by the constant zero.
  (fail (nami:defsynth bad-recip () (out 0 (/ 0))) 'nami:synth-compile-error)
  (fail (nami:defsynth bad-recip () (out 0 (/ 0d0))) 'nami:synth-compile-error)
  (fail (nami:defsynth bad-recip () (out 0 (/ -0d0))) 'nami:synth-compile-error))

(define-test divide-by-constant-zero
  (let ((c (handler-case (progn (nami:defsynth bad () (out 0 (/ 1 0))) nil)
             (nami:synth-compile-error (e) e))))
    (true c "no synth-compile-error")
    (when c
      (is equal '(/ 1 0) (nami:synth-compile-error-form c))
      (true (eql 0 (search "Division by zero in " (nami:synth-compile-error-message c)))
            "~S does not say division by zero"
            (nami:synth-compile-error-message c))
      (true (search "(/ 1 0)" (princ-to-string c)) "~S does not name the form"
            (princ-to-string c))))
  (fail (nami:defsynth bad ((x 1)) (out 0 (/ x 0d0))) 'nami:synth-compile-error)
  (fail (nami:defsynth bad ((x 1)) (out 0 (/ x -0d0))) 'nami:synth-compile-error))

;;; The hash input prints strings by their characters, whatever their element
;;; type: FORMAT makes base-strings, the reader character strings. Strings
;;; reach it as parameter names in the IR and ugen names in the fingerprints.

(define-test hash-ignores-string-element-type
  (let ((literal "probe")
        (formatted (format nil "~A" "probe")))
    (true (typep formatted 'base-string))
    (false (typep literal 'base-string))
    (is string= literal formatted)
    (flet ((hash (name)
             ;; A synthdef whose parameter and (fake) ugen are named NAME.
             (nami:synthdef-hash (nami::%make-synthdef
                                :name 'hash-probe-synth
                                :ir (list (list 0 :param 0 name 1d0) (list 1 :out 0 0))
                                :params '((probe 1d0)) :num-outputs 1
                                :ugen-fingerprints (list (list name 1 '(:nodes ((0 :const 1d0))))))
                               64)))
      (let ((a (hash literal)))
        (is string= a (hash formatted))
        ;; A different name still hashes differently.
        (isnt string= a (hash "probf"))))))

(define-test hash-of-nan-literal
  ;; A NaN or infinite literal in the IR prints in the hash input (not
  ;; readably), so hashing it does not signal PRINT-NOT-READABLE.
  (let ((nan (sb-kernel:make-double-float #x7FF80000 0))) ; a quiet NaN
    (true (sb-ext:float-nan-p nan))
    (eval `(nami:defsynth nan-literal-synth () (out 0 (saw ,nan))))
    (eval `(nami:defsynth inf-literal-synth () (out 0 (saw ,sb-ext:double-float-positive-infinity))))
    (let ((h (nami:synthdef-hash 'nan-literal-synth 64)))
      (is = 64 (length h))
      (isnt string= h (nami:synthdef-hash 'inf-literal-synth 64)))))

;;; Parallel builds and server profiles (compiler/jobs.lisp, profile.lisp).

(define-test compile-jobs-auto
  (loop for (cores jobs) in '((1 1) (2 1) (4 1) (6 3) (10 7) (16 8))
        do (is = jobs (nami:resolve-compile-jobs :auto :cores cores :audio-threads 1)
               "~D cores" cores))
  (is = 3 (nami:resolve-compile-jobs 3 :cores 2))
  (fail (nami:resolve-compile-jobs 0))
  (fail (nami:resolve-compile-jobs :many)))

(define-test profile-settings
  (let ((nami:*server* nil))
    (is eq :auto (nami:profile-setting :compile-jobs))
    (let ((nami:*profile-overrides* '(:compile-jobs 2)))
      (is = 2 (nami:profile-setting :compile-jobs)))
    (let ((c (handler-case (progn (nami:profile-setting :nope) nil)
               (error (e) e))))
      (true c)
      (when c (true (search ":COMPILE-JOBS" (princ-to-string c)))))
    ;; boot rejects an unknown profile or setting before starting anything.
    (let ((c (handler-case (progn (nami:boot :driver :null :profile :nope) nil) (error (e) e))))
      (true c)
      (when c (true (search ":INSTALLATION" (princ-to-string c)))))
    (let ((c (handler-case (progn (nami:boot :driver :null :overrides '(:nope 1)) nil) (error (e) e))))
      (true c)
      (when c (true (search ":COMPILE-JOBS" (princ-to-string c)))))
    ;; *PROFILE-OVERRIDES* is checked like BOOT's :overrides: a value of the
    ;; wrong type is an error naming its setting, not used as given.
    (loop for (overrides key) in '(((:propagate :yes) :propagate)
                                   ((:compile-jobs 0) :compile-jobs))
          do (let ((c (let ((nami:*profile-overrides* overrides))
                        (handler-case (progn (nami:profile-setting key) nil)
                          (error (e) e)))))
               (true c "~S: no error" overrides)
               (when c
                 (true (search (prin1-to-string key) (princ-to-string c))
                       "~S: ~A" overrides c))))))

(define-test profile-setting-types-cover-profiles
  ;; Every setting of every profile has a type, and the profile's value is of it.
  (loop for (profile settings) on nami:*server-profiles* by #'cddr
        do (loop for (key value) on settings by #'cddr
                 for type-cell = (member key nami::*profile-setting-types*)
                 do (true type-cell "~S ~S has no type" profile key)
                    (when type-cell
                      (true (typep value (second type-cell))
                            "~S ~S = ~S is not of type ~S" profile key value (second type-cell))))))

(defun define-distinct-tones (n)
  "Defines synthdefs PAR-0 ... PAR-<n-1>, each its own constant, and returns their names."
  (loop for i below n
        for name = (intern (format nil "PAR-~D" i) '#:nami-engine/tests)
        do (eval `(nami:defsynth ,name () (out 0 ,(* 0.01d0 (1+ i)))))
        collect name))

(defun ci-p () (and (uiop:getenv "CI") t))

(define-test registry-reads-during-definitions
  ;; The registries are read from any thread (PLAY) while definitions write
  ;; them: a lookup during 200 new definitions (which grow and rehash
  ;; *SYNTHDEFS*) always finds the synthdef. The hazard it guards against is
  ;; probabilistic, so a pass does not prove the tables safe; it is the
  ;; :SYNCHRONIZED tables that do.
  (let ((names (loop for i below 200
                     collect (intern (format nil "REG-~D" i) '#:nami-engine/tests))))
    (nami:defsynth reg-probe () (out 0 0.5d0))
    (unwind-protect
         (let* ((reader (nami-engine/test-run:make-test-thread
                         (lambda ()
                           (loop repeat 20000
                                 count (nami::find-synthdef 'reg-probe nil)))
                         :name "nami registry reader")))
           (loop for name in names
                 for i from 1
                 do (eval `(nami:defsynth ,name () (out 0 ,(* 0.001d0 i)))))
           (is = 20000 (nami-engine/test-run:join-test-thread reader) "lookups that found REG-PROBE"))
      (remhash 'reg-probe nami::*synthdefs*)
      (dolist (name names) (remhash name nami::*synthdefs*)))))

;;; BUILD-SYNTHDEFS batches the uncached hashes of one call; the parallel
;;; per-synthdef path below is its fallback, BUILD-SYNTHDEFS-SEPARATELY.

(define-test parallel-builds
  (let ((names (define-distinct-tones 6)))
    (with-scratch-synthdef-cache (cache)
      (nami:reset-build-statistics)
      (let* ((before (getf (nami:build-statistics) :builds))
             (results (nami::build-synthdefs-separately names :block-size 64 :jobs 3))
             (stats (nami:build-statistics)))
        (is = 6 (length results))
        (true (every (lambda (r) (probe-file (first r))) results))
        (is = 6 (length (remove-duplicates (mapcar #'second results) :test #'string=)))
        (is = 6 (- (getf stats :builds) before))
        (true (<= (getf stats :max-concurrent) 3))
        (if (ci-p)
            (format t "~&parallel-builds: max concurrent ~D (not asserted on CI)~%"
                    (getf stats :max-concurrent))
            (true (>= (getf stats :max-concurrent) 2)
                  "max concurrent ~D" (getf stats :max-concurrent)))))))

(define-test parallel-builds-sequential
  ;; PARALLEL-BUILDS with :jobs 1.
  (let ((names (define-distinct-tones 6)))
    (with-scratch-synthdef-cache (cache)
      (nami:reset-build-statistics)
      (let* ((before (getf (nami:build-statistics) :builds))
             (results (nami::build-synthdefs-separately names :block-size 64 :jobs 1))
             (stats (nami:build-statistics)))
        (is = 6 (length results))
        (true (every (lambda (r) (probe-file (first r))) results))
        (is = 6 (length (remove-duplicates (mapcar #'second results) :test #'string=)))
        (is = 6 (- (getf stats :builds) before))
        (is = 1 (getf stats :max-concurrent))))))

(define-test parallel-builds-share-hash
  (define-tone-pair)
  (with-scratch-synthdef-cache (cache)
    (let* ((before (nami::odin-build-count))
           (results (nami:build-synthdefs '(tone-a tone-b tone-a) :block-size 64 :jobs 3)))
      (is = 3 (length results))
      (is = 1 (length (remove-duplicates (mapcar #'second results) :test #'string=)))
      (is = 1 (- (nami::odin-build-count) before)))))

(define-test parallel-builds-one-fails
  (let ((names (define-distinct-tones 3)))
    (with-scratch-synthdef-cache (cache)
      (let* ((nami::*build-flags-hook*
               (lambda (name)
                 (and (eq name (second names)) '("-definitely-not-a-flag"))))
             (c (handler-case (progn (nami:build-synthdefs names :block-size 64 :jobs 3) nil)
                  (nami:synth-build-errors (e) e))))
        (true c)
        (when c
          (is equal (list (second names))
              (mapcar #'nami:synth-build-error-name (nami:synth-build-errors-failures c))))
        ;; The others built, and are cache hits now.
        (let ((before (nami::odin-build-count)))
          (true (probe-file (nami:build-synthdef (first names) :block-size 64)))
          (true (probe-file (nami:build-synthdef (third names) :block-size 64)))
          (is = 0 (- (nami::odin-build-count) before)))))))

(define-test split-batches-of-three-at-two-jobs
  ;; :SPLIT T deals three into two contiguous batches: PAR-0 and PAR-1 in
  ;; one library, PAR-2 alone, built as a normal single build.
  (let ((names (define-distinct-tones 3)))
    (with-scratch-synthdef-cache (cache)
      (let* ((before (nami::odin-build-count))
             (results (nami:build-synthdefs names :block-size 64 :jobs 2 :split t)))
        (is = 2 (- (nami::odin-build-count) before) "odin build ran ~D times"
            (- (nami::odin-build-count) before))
        (is = 3 (length results))
        (is equal (first (first results)) (first (second results)))
        (false (equal (first (first results)) (first (third results))))
        (true (search (second (third results)) (namestring (first (third results))))
              "~A is not PAR-2's own library" (first (third results)))
        (true (every (lambda (r) (probe-file (first r))) results))))))

;;; A batch that fails although each of its synthdefs builds on its own:
;;; BATCHED-BUILD-FALLBACK, a warning, which the test runner makes an error.

(defun make-batched-build-fallback ()
  (make-condition 'nami:batched-build-fallback
                  :names '(foo bar baz)
                  :error (make-condition 'nami:synth-build-error
                                         :name "batch of FOO BAR BAZ"
                                         :command '("odin" "build")
                                         :output "batch_only_failure: undeclared name")))

(define-test batched-build-fallback-report
  (let* ((c (make-batched-build-fallback))
         (report (let ((*package* (find-package '#:nami-engine/tests)))
                   (princ-to-string c))))
    (true (typep c 'warning))
    (is equal '(foo bar baz) (nami:batched-build-fallback-names c))
    (true (typep (nami:batched-build-fallback-error c) 'nami:synth-build-error))
    (true (search "A batched build of 3 synthdefs (FOO, BAR, BAZ) failed, but each built on its own; they are now in separate libraries. The batch's error:"
                  report)
          "report: ~A" report)
    (true (search "batch_only_failure: undeclared name" report) "report: ~A" report)))

(define-test batched-build-fallback-from-build-synthdefs
  ;; The flags hook breaks only its first two calls, the batch's (one per
  ;; synthdef), so the batch fails and each then builds on its own.
  (let ((names (define-distinct-tones 2)))
    (with-scratch-synthdef-cache (cache)
      (let* ((calls 0)
             (lock (bt2:make-lock))
             (nami::*build-flags-hook*
               (lambda (name)
                 (declare (ignore name))
                 (and (<= (bt2:with-lock-held (lock) (incf calls)) 2)
                      '("-definitely-not-a-flag"))))
             (warnings '())
             (results (handler-bind ((nami:batched-build-fallback
                                       (lambda (w)
                                         (push w warnings)
                                         (muffle-warning w))))
                        (nami:build-synthdefs names :block-size 64 :jobs 2))))
        (is = 1 (length warnings))
        (when warnings
          (is equal names (nami:batched-build-fallback-names (first warnings)))
          (true (search "definitely-not-a-flag"
                        (nami:synth-build-error-output
                         (nami:batched-build-fallback-error (first warnings))))))
        (is = 2 (length results))
        (is = 2 (length (remove-duplicates (mapcar #'first results) :test #'equal))
            "not in separate libraries")
        (true (every (lambda (r) (probe-file (first r))) results))))))

;;; Under the test systems' runner (NAMI-ENGINE/TEST-RUN:RUN-SUITES) a fallback
;;; fails the test it happens in and the run goes on; one outside any test is
;;; recorded for the check run last.

(defpackage #:nami-engine/test-run-probes
  (:use)
  (:documentation "Home of tests run only from inside other tests."))

(define-test fallback-probe
  :home (find-package '#:nami-engine/test-run-probes)
  (warn (make-batched-build-fallback))
  (true t "the test goes on after the fallback"))

(defun run-inner-test (test)
  "Runs TEST with a quiet report and returns the report. *PARENT* and
*CONTEXT* are NIL for it, so neither its report nor its results are also
added to the test running it or that test's report."
  (let ((*parent* nil) (*context* nil))
    (test test :report 'quiet)))

(defun failed-descriptions (report)
  "The descriptions of REPORT's failed results that are not tests."
  (loop for r in (results-with-status :failed report)
        unless (typep r 'test-result)
          collect (or (description r) "")))

(define-test batched-build-fallback-fails-the-test-it-happens-in
  (destructuring-bind (report records)
      (nami-engine/test-run:call-with-batched-build-fallbacks-recorded
       (lambda ()
         (list (run-inner-test (find-test 'fallback-probe (find-package '#:nami-engine/test-run-probes)))
               nami-engine/test-run:*batched-build-fallbacks*)))
    (is eq :failed (status report))
    (let ((failed (failed-descriptions report)))
      (is = 1 (length failed) "failed results: ~S" failed)
      (when failed
        (dolist (part '("FOO" "BAR" "BAZ" "batch_only_failure: undeclared name"))
          (true (search part (first failed)) "~S not in ~A" part (first failed)))))
    ;; The run went on: the probe's TRUE after the fallback passed.
    (is = 1 (count-if (lambda (r) (and (not (typep r 'test-result))
                                       (eq :passed (status r))))
                      (results report)))
    (is = 1 (length records))
    (when records
      (destructuring-bind (names error-text test-name) (first records)
        (is equal '(foo bar baz) names)
        (true (search "batch_only_failure" error-text))
        (is eq 'fallback-probe test-name)))))

(define-test batched-build-fallback-outside-a-test-is-recorded
  (let ((records (nami-engine/test-run:call-with-batched-build-fallbacks-recorded
                  (lambda ()
                    ;; As outside any test.
                    (let ((*parent* nil) (*context* nil))
                      (warn (make-batched-build-fallback)))
                    nami-engine/test-run:*batched-build-fallbacks*))))
    (is = 1 (length records))
    (when records
      (destructuring-bind (names error-text test-name) (first records)
        (is equal '(foo bar baz) names)
        (true (search "batch_only_failure: undeclared name" error-text))
        (is eq nil test-name)))
    ;; The check run last fails with its details...
    (let ((report (let ((nami-engine/test-run:*batched-build-fallbacks* records))
                    (run-inner-test 'nami-engine/test-run:no-batched-build-fallback-outside-tests))))
      (is eq :failed (status report))
      (let ((text (format nil "~{~A~%~}" (failed-descriptions report))))
        (dolist (part '("FOO" "BAR" "BAZ" "batch_only_failure: undeclared name"))
          (true (search part text) "~S not in ~A" part text))))
    ;; ...and passes when every fallback was inside a test (which failed then).
    (let ((report (let ((nami-engine/test-run:*batched-build-fallbacks*
                          (list (list '(foo bar) "error" 'some-test))))
                    (run-inner-test 'nami-engine/test-run:no-batched-build-fallback-outside-tests))))
      (is eq :passed (status report)))))

(define-test run-suites-reports-fallbacks-and-goes-on
  ;; Three suites: the probe (a fallback inside a test), one that signals an
  ;; error, then a fallback outside any test followed by a passing suite.
  ;; Every suite runs; the probe's suite, the broken one and the check run
  ;; last fail.
  (let ((ran '()))
    (let ((failed (let ((*parent* nil) (*context* nil)
                        (*standard-output* (make-broadcast-stream))
                        (*error-output* (make-broadcast-stream)))
                    (nami-engine/test-run:run-suites
                     (list "probe"
                           (lambda ()
                             (push :probe ran)
                             (test (find-test 'fallback-probe
                                              (find-package '#:nami-engine/test-run-probes))
                                   :report 'quiet)))
                     (list "broken"
                           (lambda ()
                             (push :broken ran)
                             (error "a suite that cannot start")))
                     (list "outside"
                           (lambda ()
                             (push :outside ran)
                             (warn (make-batched-build-fallback))
                             (test 'batched-build-fallback-report :report 'quiet)))))))
      (is equal '(:outside :broken :probe) ran)
      (is equal '("probe" "broken" "no batched-build fallback outside tests") failed))))

(define-test fallback-thread-probe
  :home (find-package '#:nami-engine/test-run-probes)
  ;; A fallback in a test thread, which the join signals again here.
  (is eq :thread-done
      (nami-engine/test-run:join-test-thread
       (nami-engine/test-run:make-test-thread
        (lambda ()
          (warn (make-batched-build-fallback))
          :thread-done)))))

(define-test fallback-in-a-test-thread-fails-the-test
  (destructuring-bind (report records)
      (nami-engine/test-run:call-with-batched-build-fallbacks-recorded
       (lambda ()
         (list (run-inner-test (find-test 'fallback-thread-probe
                                          (find-package '#:nami-engine/test-run-probes)))
               nami-engine/test-run:*batched-build-fallbacks*)))
    (is eq :failed (status report))
    (let ((failed (failed-descriptions report)))
      (is = 1 (length failed) "failed results: ~S" failed)
      (when failed
        (dolist (part '("FOO" "BAR" "BAZ" "batch_only_failure: undeclared name"))
          (true (search part (first failed)) "~S not in ~A" part (first failed)))))
    ;; The thread's value came back: the IS in the probe passed.
    (is = 1 (count-if (lambda (r) (and (not (typep r 'test-result))
                                       (eq :passed (status r))))
                      (results report)))
    (is = 1 (length records))
    (when records
      (is equal '(foo bar baz) (first (first records)))
      (is eq 'fallback-thread-probe (third (first records))))))

(define-test other-warnings-pass-the-fallback-handler
  ;; The muffling handler is outside, so the runner's handler sees the
  ;; warning first and must leave it alone.
  (let ((passed '()))
    (destructuring-bind (value records)
        (handler-bind ((warning (lambda (w) (push w passed) (muffle-warning w))))
          (nami-engine/test-run:call-with-batched-build-fallbacks-recorded
           (lambda ()
             (warn "something else")
             (list :done nami-engine/test-run:*batched-build-fallbacks*))))
      (is eq :done value)
      (is = 1 (length passed))
      (is = 0 (length records)))))

;;; The fallback in split mode: each failed batch on its own.

(define-test split-fallback-warns-for-its-batch-only
  ;; Four tones at 2 jobs: batches (PAR-0 PAR-1) and (PAR-2 PAR-3). The hook
  ;; breaks PAR-0's first call only, which is its batch's, so that batch
  ;; fails and each of its synthdefs then builds alone; the other batch builds.
  (let ((names (define-distinct-tones 4)))
    (flet ((hook ()
             (let ((calls 0) (lock (bt2:make-lock)))
               (lambda (name)
                 (and (eq name (first names))
                      (= 1 (bt2:with-lock-held (lock) (incf calls)))
                      '("-definitely-not-a-flag"))))))
      ;; Muffled: one warning, naming that batch's synthdefs only.
      (with-scratch-synthdef-cache (cache)
        (let* ((nami::*build-flags-hook* (hook))
               (warnings '())
               (before (nami::odin-build-count))
               (results (handler-bind ((nami:batched-build-fallback
                                         (lambda (w) (push w warnings) (muffle-warning w))))
                          (nami:build-synthdefs names :block-size 64 :jobs 2 :split t))))
          ;; Two batches, then PAR-0 and PAR-1 alone.
          (is = 4 (- (nami::odin-build-count) before))
          (is = 1 (length warnings))
          (when warnings
            (is equal (subseq names 0 2) (nami:batched-build-fallback-names (first warnings))))
          (is = 4 (length results))
          (is equal (first (third results)) (first (fourth results)))
          (is = 3 (length (remove-duplicates (mapcar #'first results) :test #'equal)))))
      ;; Under the runner, outside any test: recorded, naming that batch only.
      (with-scratch-synthdef-cache (cache)
        (let* ((nami::*build-flags-hook* (hook))
               (records (nami-engine/test-run:call-with-batched-build-fallbacks-recorded
                         (lambda ()
                           (let ((*parent* nil) (*context* nil))
                             (nami:build-synthdefs names :block-size 64 :jobs 2 :split t))
                           nami-engine/test-run:*batched-build-fallbacks*))))
          (is = 1 (length records))
          (when records
            (is equal (subseq names 0 2) (first (first records)))
            (true (search "definitely-not-a-flag" (second (first records))))))))))

(define-test split-fallback-failed-batch-of-one
  ;; Three tones at 2 jobs: (PAR-0 PAR-1) and (PAR-2), and PAR-2 is broken.
  ;; Its single build is not repeated, and there is no warning.
  (let ((names (define-distinct-tones 3)))
    (with-scratch-synthdef-cache (cache)
      (let* ((nami::*build-flags-hook*
               (lambda (name) (and (eq name (third names)) '("-definitely-not-a-flag"))))
             (warnings '())
             (before (nami::odin-build-count))
             (c (handler-bind ((nami:batched-build-fallback
                                 (lambda (w) (push w warnings) (muffle-warning w))))
                  (handler-case (progn (nami:build-synthdefs names :block-size 64 :jobs 2 :split t)
                                       nil)
                    (nami:synth-build-errors (e) e)))))
        (is = 2 (- (nami::odin-build-count) before) "odin build ran ~D times"
            (- (nami::odin-build-count) before))
        (is = 0 (length warnings))
        (true c "no synth-build-errors")
        (when c
          (is equal (list (third names))
              (mapcar #'nami:synth-build-error-name (nami:synth-build-errors-failures c))))
        ;; The other two are cached, in one library.
        (let ((before (nami::odin-build-count))
              (paths (mapcar (lambda (n) (nami:build-synthdef n :block-size 64)) (subseq names 0 2))))
          (is = 0 (- (nami::odin-build-count) before))
          (is equal (first paths) (second paths)))))))

;;; Fix round 1: one process-wide limit, a checked worker hash, profile values.

(define-test builds-share-one-process-wide-limit
  (let ((a (define-distinct-tones 4))
        (b (loop for i from 10 below 14
                 for name = (intern (format nil "PAR-~D" i) '#:nami-engine/tests)
                 do (eval `(nami:defsynth ,name () (out 0 ,(* 0.01d0 (1+ i)))))
                 collect name)))
    (with-scratch-synthdef-cache (cache)
      (nami:reset-build-statistics)
      (let* ((cache-dir nami:*synthdef-cache-directory*)
             (threads (mapcar (lambda (names)
                                (nami-engine/test-run:make-test-thread
                                 (lambda ()
                                   (let ((nami:*synthdef-cache-directory* cache-dir))
                                     (nami::build-synthdefs-separately names :block-size 64 :jobs 2)))))
                              (list a b)))
             (results (mapcar #'nami-engine/test-run:join-test-thread threads))
             (max (getf (nami:build-statistics) :max-concurrent)))
        (is = 4 (length (first results)))
        (is = 4 (length (second results)))
        (true (<= max 2) "max concurrent ~D" max)
        (if (ci-p)
            (format t "~&builds-share-one-process-wide-limit: max concurrent ~D (lower bound not asserted on CI)~%" max)
            (true (>= max 2) "max concurrent ~D" max))))))

(define-test batches-share-one-process-wide-limit
  ;; Three threads each build a batch of two at once, with a limit of 2.
  (let ((groups (loop for g below 3
                      collect (loop for i below 2
                                    for name = (intern (format nil "PAR-~D" (+ 20 (* 2 g) i))
                                                       '#:nami-engine/tests)
                                    do (eval `(nami:defsynth ,name ()
                                                (out 0 ,(* 0.01d0 (+ 21 (* 2 g) i)))))
                                    collect name))))
    (with-scratch-synthdef-cache (cache)
      (nami:reset-build-statistics)
      (let* ((cache-dir nami:*synthdef-cache-directory*)
             (before (getf (nami:build-statistics) :builds))
             (threads (mapcar (lambda (names)
                                (nami-engine/test-run:make-test-thread
                                 (lambda ()
                                   (let ((nami:*synthdef-cache-directory* cache-dir))
                                     (nami:build-synthdefs names :block-size 64 :jobs 2)))))
                              groups))
             (results (mapcar #'nami-engine/test-run:join-test-thread threads))
             (stats (nami:build-statistics)))
        (is = 3 (- (getf stats :builds) before) "odin build ran ~D times"
            (- (getf stats :builds) before))
        (true (every (lambda (r) (= 2 (length r))) results))
        (true (<= (getf stats :max-concurrent) 2) "max concurrent ~D" (getf stats :max-concurrent))))))

(define-test build-thread-hash-mismatch-is-an-error
  (let ((names (define-distinct-tones 2)))
    (with-scratch-synthdef-cache (cache)
      ;; The caller hashes with another compiler version than the build threads see.
      (let* ((nami:*compiler-version* "bound only in the caller")
             (c (handler-case (progn (nami::build-synthdefs-separately names :block-size 64 :jobs 2) nil)
                  (error (e) e))))
        (true c)
        (when c
          (false (typep c 'nami:synth-build-errors))
          (true (search "differs" (princ-to-string c)))
          (true (search "PAR-" (princ-to-string c))))))))

(define-test profile-override-values-are-checked
  (let ((nami:*server* nil))
    (dolist (bad '(0 -1 :many 1.5))
      (let ((c (handler-case (progn (nami:boot :driver :null :overrides (list :compile-jobs bad)) nil)
                 (error (e) e))))
        (true c "~S accepted" bad)
        (when c (true (search ":COMPILE-JOBS" (princ-to-string c))))))
    ;; A dead server's profile is not used.
    (let ((dead (nami::%make-server :profile :live :profile-overrides '(:compile-jobs 5))))
      (setf (nami::server-alive dead) nil)
      (is eq :auto (nami:profile-setting :compile-jobs dead)))))

;;; The expression language: let, comparisons, if, min/max and libm functions
;;; (the bit-exact checks through the harness are in measure-tests.lisp).

(define-test let-makes-no-nodes
  (nami:defsynth let-ir ((x 2))
    (out 0 (let ((a (* x 3)) (b 5)) (+ a b))))
  (nami:defsynth let-ir-plain ((x 2))
    (out 0 (+ (* x 3) 5)))
  ;; Same nodes as the expression with the bindings substituted.
  (is equal (nami:synthdef-ir 'let-ir-plain) (nami:synthdef-ir 'let-ir)))

(define-test let-scoping
  ;; A let variable shadows a parameter, in its body only.
  (nami:defsynth shadow ((x 2))
    (out 0 (list (let ((x 5)) x) x)))
  (let ((ir (nami:synthdef-ir 'shadow)))
    (is equal '(:const 5d0) (rest (nth (fourth (first (ir-ops ir :out))) ir)))
    (is = 0 (fifth (first (ir-ops ir :out)))))
  ;; let: the values see the outer names; let*: each binding sees the earlier ones.
  (nami:defsynth let-parallel ((a 2)) (out 0 (let ((a 1) (b a)) b)))
  (nami:defsynth let-sequential ((a 2)) (out 0 (let* ((a 1) (b a)) b)))
  (let ((p (nami:synthdef-ir 'let-parallel)) (s (nami:synthdef-ir 'let-sequential)))
    (is eq :param (second (nth (fourth (first (ir-ops p :out))) p)))
    (is equal '(:const 1d0) (rest (nth (fourth (first (ir-ops s :out))) s))))
  ;; Several body forms: the value of the last.
  (nami:defsynth let-body ((a 2)) (out 0 (let ((b 3)) a b)))
  (let ((ir (nami:synthdef-ir 'let-body)))
    (is equal '(:const 3d0) (rest (nth (fourth (first (ir-ops ir :out))) ir))))
  ;; Unbound names name themselves; a binding's scope ends with its let.
  (let ((c (handler-case (progn (nami:defsynth unbound () (out 0 (let ((a 1)) (+ a zzz)))) nil)
             (nami:synth-compile-error (e) e))))
    (true c)
    (true (search "ZZZ" (string-upcase (nami:synth-compile-error-message c)))))
  (fail (nami:defsynth leaked () (out 0 (list (let ((a 1)) a) a))) 'nami:synth-compile-error)
  ;; One name twice: an error in let (naming it), allowed in let*, where the
  ;; later binding wins, as in CL.
  (let ((c (handler-case (progn (nami:defsynth twice () (out 0 (let ((dup 1) (dup 2)) dup))) nil)
             (nami:synth-compile-error (e) e))))
    (true c)
    (true (search "DUP" (string-upcase (nami:synth-compile-error-message c)))))
  (nami:defsynth star-twice () (out 0 (let* ((dup 1) (dup (+ dup 1))) dup)))
  (let ((ir (nami:synthdef-ir 'star-twice)))
    (is = 1 (length (ir-ops ir :+)))
    (is eq :+ (second (nth (fourth (first (ir-ops ir :out))) ir))))
  ;; A parameter named pi shadows the constant.
  (nami:defsynth pi-param ((pi 3d0)) (out 0 pi))
  (let ((ir (nami:synthdef-ir 'pi-param)))
    (is eq :param (second (nth (fourth (first (ir-ops ir :out))) ir)))
    (is = 0 (count :const ir :key #'second)))
  (fail (nami:defsynth let-parallel-bad () (out 0 (let ((a 1) (b a)) b))) 'nami:synth-compile-error)
  ;; Malformed lets.
  (fail (nami:defsynth bad-let () (out 0 (let ((a 1))))) 'nami:synth-compile-error)
  (fail (nami:defsynth bad-let () (out 0 (let (a) 1))) 'nami:synth-compile-error)
  (fail (nami:defsynth bad-let () (out 0 (let ((a 1 2)) a))) 'nami:synth-compile-error)
  (fail (nami:defsynth bad-let () (out 0 (let ((:k 1)) 1))) 'nami:synth-compile-error)
  (fail (nami:defsynth bad-let () (out 0 (let a 1))) 'nami:synth-compile-error))

(define-test expression-operators-ir
  (nami:defsynth ops ((x 0.5d0) (y 2d0))
    (out 0 (list (min x y) (max x y) (abs x) (floor x) (sqrt x) (sin x) (cos x) (tan x)
                 (exp x) (log x) (< x y) (<= x y) (> x y) (>= x y) (= x y) (/= x y)
                 (select x y 1d0) pi (sample-rate))))
  (let ((ir (nami:synthdef-ir 'ops)))
    (dolist (op '(:min :max :abs :floor :sqrt :sin :cos :tan :exp :log :< :<= :> :>= := :/= :if
                  :sample-rate))
      (is = 1 (length (ir-ops ir op)) "~S" op))
    (is equal '(0 1) (cddr (first (ir-ops ir :min))))
    (is equal '(0) (cddr (first (ir-ops ir :floor))))
    (is equal '(0 1) (subseq (cddr (first (ir-ops ir :if))) 0 2))
    (is equal '(:const 1d0) (rest (nth (fifth (first (ir-ops ir :if))) ir)))
    (true (find (list :const pi) ir :key #'rest :test #'equal))
    ;; Nothing is folded: constants stay operands.
    (nami:defsynth ops-consts () (out 0 (list (sin 1d0) (min 1d0 2d0) (< 1d0 2d0) (select 1d0 2d0 3d0))))
    (let ((ir (nami:synthdef-ir 'ops-consts)))
      (is = 1 (length (ir-ops ir :sin)))
      (is = 1 (length (ir-ops ir :min)))
      (is = 1 (length (ir-ops ir :<)))
      (is = 1 (length (ir-ops ir :if)))))
  ;; Argument counts.
  (fail (nami:defsynth bad () (out 0 (min 1))) 'nami:synth-compile-error)
  (fail (nami:defsynth bad () (out 0 (max 1 2 3))) 'nami:synth-compile-error)
  (fail (nami:defsynth bad () (out 0 (sin))) 'nami:synth-compile-error)
  (fail (nami:defsynth bad () (out 0 (floor 1 2))) 'nami:synth-compile-error)
  (fail (nami:defsynth bad () (out 0 (< 1))) 'nami:synth-compile-error)
  (fail (nami:defsynth bad () (out 0 (select 1 2))) 'nami:synth-compile-error)
  (fail (nami:defsynth bad () (out 0 (sample-rate 1))) 'nami:synth-compile-error)
  ;; The new operators are reserved names.
  (dolist (name '(let let* min max abs floor sqrt sin cos tan exp log < <= > >= = /= pi
                  sample-rate select select-nth if when unless cond case ecase))
    (fail (nami::register-ugen name '() '(1d0))
        'error)))

(define-test select-nth-ir
  (flet ((ir (form)
           (nami:synthdef-ir (nami::define-synthdef 'nth-ir '((x 0d0) (y 0d0)) `((out 0 ,form)))))
         (message (form)
           (handler-case (progn (nami::define-synthdef 'nth-bad '((x 0d0) (y 0d0)) `((out 0 ,form))) nil)
             (nami:synth-compile-error (c) (nami:synth-compile-error-message c)))))
    ;; The nodes AREF makes for the same index and elements.
    (is equal (ir '(aref #(10 20 30) (i64 x))) (ir '(select-nth x 10 20 30)))
    ;; 2 to 64 values.
    (is = 1 (length (ir-ops (ir '(select-nth x 1 2)) :if)))
    (is = 63 (length (ir-ops (ir `(select-nth x ,@(loop for i below 64 collect i))) :if)))
    (dolist (count '(0 1 65))
      (is equal (format nil "SELECT-NTH takes an index and 2 to 64 values, got ~D value~:P." count)
          (message `(select-nth x ,@(loop for i below count collect i)))))
    ;; Types: the errors name the operator written.
    (dolist (form '((select x (i32 x) (u8 y)) (select-nth x (i32 x) 1 (u8 y))))
      (is equal (format nil "~A combines i32 and u8: two integer types combine only through an ~
                             explicit conversion, as in (i32 x)." (first form))
          (message form)))))

;;; Three-phase init (Task 8): LOAD builds the initial state image, PREPARE
;;; and RESET copy it, START updates only what its arguments change.

(defun proc-body-lines (source name)
  "The non-empty lines of the body of proc NAME in SOURCE, without the
declaration line."
  (let ((text (proc-text source name)))
    (remove "" (rest (uiop:split-string (subseq text (1+ (position #\{ text)))
                                        :separator '(#\Newline)))
            :test #'string=
            :key (lambda (line) (string-trim '(#\Space #\Tab) line)))))

(define-test prepare-is-a-copy
  (define-test-tone)
  (let ((source (emitted-source 'test-tone)))
    (dolist (name '("prepare" "reset"))
      (let ((lines (proc-body-lines source name)))
        (is = 1 (length lines) "~A: ~S" name lines)
        (true (search ".image" (first lines)) "~A does not copy the image: ~S" name lines)
        (is = 1 (count-of " = " (first lines)))
        (is = 0 (count-of "update(" (first lines)) "~A calls update" name)
        (is = 0 (count-of "m_" (first lines)) "~A calls libm" name)))
    ;; LOAD builds the image with UPDATE for every parameter; START never
    ;; writes the defaults and updates only changed parameters.
    (true (search "update(&sh.image, sh, -1)" (proc-text source "load")))
    (is = 0 (count-of "-1)" (proc-text source "start")))))

(define-test load-constants-are-opaque
  ;; LOAD reads constants and parameter defaults through opaque(), so LLVM
  ;; cannot fold init values (libm calls on constants) at compile time.
  (nami:defsynth opaque-probe ((a 1d0)) (out 0 (+ a (cos 0.5d0))))
  (let ((load (proc-text (emitted-source 'opaque-probe) "load")))
    (true (search "n1 := opaque(c1)" load) "~A" load)
    (true (search "opaque(params[i].default_value)" load) "~A" load)
    (true (search "m_cos(" load))))

(define-test loop-ir-layout
  ;; The state and Shared layout comes from the loop IR, in one place.
  (define-test-tone)
  (let* ((ir (nami:synthdef-ir 'test-tone))
         (lir (nami::lower-to-loop-ir ir))
         (classes (nami::node-rate-classes ir))
         ;; The saw's phase, then the lpf's ic1 and ic2.
         (vars (mapcar #'first (ir-ops ir :fb-var)))
         (tan (first (first (ir-ops ir :tan)))))
    (is = 3 (length vars))
    (is equal (mapcar (lambda (id) (format nil "n~D_prev" id)) vars)
        (nami::loop-ir-node-state-fields lir))
    ;; The cutoff and q are parameters: the coefficients are block values,
    ;; in the state (in UPDATE order).
    (is equal (loop for (nil id) in (nami::loop-ir-update-steps lir) collect (format nil "n~D" id))
        (nami::loop-ir-block-value-fields lir))
    (true (member (format nil "n~D" tan) (nami::loop-ir-block-value-fields lir) :test #'string=))
    (is eq :block (aref classes tan))
    (is equal (append (nami::loop-ir-node-state-fields lir) (nami::loop-ir-block-value-fields lir))
        (nami::loop-ir-state-fields lir))
    ;; Each state variable starts at its init, the constant 0, in the image.
    (let ((zero (fourth (nth (first vars) ir))))
      (is equal '(:const 0d0) (rest (nth zero ir)))
      (is equal (mapcar (lambda (id) (list (format nil "n~D_prev" id) zero 0)) vars)
          (nami::loop-ir-state-initial-values lir)))))

(defun define-two-group-probe ()
  ;; 0.5 is a single float here; keep the log quiet.
  (handler-bind ((nami:single-float-literal #'muffle-warning))
    (nami:defsynth two-group-probe ((a 100) (b 200))
      (out 0 (lpf (lf-saw (* a 2)) (+ (* a 3) b) 0.5)))))

(define-test update-groups-ordered-by-dependencies
  ;; (* a 2) and (* a 3) depend on {a}; the cutoff and the lpf's coefficients
  ;; on {a, b}, and read (* a 3): the {a} group must come first.
  (define-two-group-probe)
  (let* ((ir (nami:synthdef-ir 'two-group-probe))
         (lir (nami::lower-to-loop-ir ir))
         (update (nami::loop-ir-update lir)))
    (is equal '((0) (0 1)) (mapcar #'first update))
    ;; {a}: (* a 2), the saw's (/ (* a 2) sr), and (* a 3), in IR order.
    (let* ((a*2 (find-if (lambda (n) (and (eq :* (second n)) (eql 0 (third n))
                                          (equal '(:const 2d0) (rest (nth (fourth n) ir)))))
                         ir))
           (a*3 (find-if (lambda (n) (and (eq :* (second n)) (eql 0 (third n))
                                          (equal '(:const 3d0) (rest (nth (fourth n) ir)))))
                         ir))
           (step (find-if (lambda (n) (and (eq :/ (second n)) (eql (first a*2) (third n)))) ir)))
      (true (and a*2 a*3 step))
      (is equal (list (list :value (first a*2)) (list :value (first step)) (list :value (first a*3)))
          (second (first update)))
      ;; {a, b}: the cutoff (+ (* a 3) b) first, then the lpf's coefficients
      ;; (its tan among them).
      (is equal (list :value (first (find (list :+ (first a*3) 1) ir :key #'rest :test #'equal)))
          (first (second (second update)))))
    (true (member (list :value (first (first (ir-ops ir :tan)))) (second (second update)) :test #'equal))
    (true (every (lambda (step) (equal '(0 1) (sort (copy-list (aref (nami::node-param-deps ir) (second step))) #'<)))
                 (second (second update))))
    ;; Emitted in that order.
    (let ((text (proc-text (emitted-source 'two-group-probe) "update")))
      (true (< (search "changed == 0 {" text) (search "changed == 0 || changed == 1 {" text))))))

;;; Multichannel expansion (Task 9): an expanded operation is one node of
;;; width N, and an expanded ugen call its template inlined once, N wide (the
;;; bit-exact checks through the harness are in measure-tests.lisp).

(defun node-width (ir id)
  (nami::value-type-width (aref (nami::ir-value-types ir) id)))

(defun svf-freq (ir tan)
  "The freq operand of the inlined SVF whose g is the :tan node TAN:
tan((pi * min(freq, 0.49 sr)) / sr)."
  (let* ((div (nth (third tan) ir))
         (mul (nth (third div) ir))
         (min (nth (fourth mul) ir)))
    (third min)))

(define-test multichannel-expansion-ir
  (nami:defsynth expand-ugen-ir () (out 0 (lpf (lf-saw 100) (list 500 1000 2000) 0.7d0)))
  (let* ((ir (nami:synthdef-ir 'expand-ugen-ir))
         (tans (ir-ops ir :tan))
         (vars (ir-ops ir :fb-var))
         (packs (ir-ops ir :pack))
         (out (first (ir-ops ir :out))))
    ;; The lpf is inlined once, three channels wide: one tan, ic1 and ic2
    ;; three wide; the saw (one channel) has one phase.
    (is = 1 (length tans) "an expanded call is inlined once")
    (is = 3 (node-width ir (first (first tans))))
    (is equal '(1 3 3) (mapcar (lambda (n) (node-width ir (first n))) vars))
    ;; freq is a :pack of the three constants; in and q are width 1.
    (is = 1 (length packs))
    (is equal (first (first packs)) (svf-freq ir (first tans)))
    (is equal '(500d0 1000d0 2000d0) (mapcar (lambda (i) (third (nth i ir))) (cddr (first packs))))
    (is = 1 (length (cdddr out)))
    (is = 3 (node-width ir (fourth out)))
    (is = 3 (nami:synthdef-num-outputs 'expand-ugen-ir))
    ;; Every type's layout is reserved: NIL.
    (true (every (lambda (type) (null (nami::value-type-layout type)))
                 (remove nil (nami::ir-value-types ir)))))
  ;; Arithmetic expands the same way: one width-2 node.
  (nami:defsynth expand-list-ir () (out 0 (* (list 1 2) (sin-osc 440))))
  (let* ((ir (nami:synthdef-ir 'expand-list-ir))
         (product (nth (fourth (first (ir-ops ir :out))) ir)))
    (is eq :* (second product))
    (is eq :pack (second (nth (third product) ir)))
    (is = 2 (node-width ir (first product)))
    ;; The other products are the sin-osc's own, one channel.
    (is equal '(1) (remove-duplicates (mapcar (lambda (n) (node-width ir (first n)))
                                              (remove product (ir-ops ir :*)))))
    (is = 2 (nami:synthdef-num-outputs 'expand-list-ir)))
  ;; Lists of different lengths wrap the shorter: (x y) is repacked as (x y x).
  (nami:defsynth expand-wraps-ir ((a 1) (b 2) (c 3) (x 4) (y 5))
    (out 0 (+ (list a b c) (list x y))))
  (let* ((ir (nami:synthdef-ir 'expand-wraps-ir))
         (sum (first (ir-ops ir :+))))
    (is = 1 (length (ir-ops ir :+)))
    (is = 3 (node-width ir (first sum)))
    (is equal '(:pack 0 1 2) (rest (nth (third sum) ir)))
    (is equal '(:pack 3 4 3) (rest (nth (fourth sum) ir))))
  ;; Nested lists expand recursively: (* (list 1 (list 2 3)) 10) is (10 (20 30)),
  ;; one width-1 and one width-2 product; CHAN picks an element.
  (nami:defsynth expand-nested-ir ()
    (out 0 (chan (* (list 1 (list 2 3)) 10) 0))
    (out 1 (chan (* (list 1 (list 2 3)) 10) 1)))
  (let ((ir (nami:synthdef-ir 'expand-nested-ir)))
    (is equal '(1 2) (mapcar (lambda (n) (node-width ir (first n))) (ir-ops ir :*)))
    (is = 3 (nami:synthdef-num-outputs 'expand-nested-ir)))
  ;; An (OUT bus (LIST ...)) of width-1 signals writes them as before: no
  ;; :pack node; (LIST a) is a itself.
  (nami:defsynth out-list-ir ((a 1) (b 2)) (out 0 (list a b (list a))))
  (let ((ir (nami:synthdef-ir 'out-list-ir)))
    (is equal '(0 1 0) (cdddr (first (ir-ops ir :out))))
    (is = 0 (length (ir-ops ir :pack))))
  ;; CHAN of a flat value is one channel; MIX sums the channels left to right.
  (nami:defsynth mix-ir () (out 0 (mix (sin-osc (list 100 200 300)))))
  (let* ((ir (nami:synthdef-ir 'mix-ir))
         (outer (nth (fourth (first (ir-ops ir :out))) ir))
         (inner (nth (third outer) ir))
         (chans (ir-ops ir :chan))
         (sine (third (first chans))))
    (is = 1 (nami:synthdef-num-outputs 'mix-ir))
    ;; The sin-osc is one three-channel value; mix sums its channels left to
    ;; right: (c0 + c1) + c2.
    (is = 3 (node-width ir sine))
    (is equal '(0 1 2) (mapcar #'fourth chans))
    (true (every (lambda (c) (eql sine (third c))) chans))
    (is equal (list :+ (first (first chans)) (first (second chans))) (rest inner))
    (is equal (list :+ (first inner) (first (third chans))) (rest outer)))
  ;; A flat argument wider than 1 expands element by element beside a nested
  ;; one: (+ (list 1 2 3) (list 10 (list 20 30))) is (11 (22 32) 13).
  (nami:defsynth expand-flat-and-nested-ir ()
    (out 0 (chan (+ (list 1 2 3) (list 10 (list 20 30))) 0))
    (out 1 (chan (+ (list 1 2 3) (list 10 (list 20 30))) 1))
    (out 3 (chan (+ (list 1 2 3) (list 10 (list 20 30))) 2)))
  (let* ((ir (nami:synthdef-ir 'expand-flat-and-nested-ir))
         (sums (ir-ops ir :+)))
    (flet ((value-of (id) (third (nth id ir))))
      (is equal '(1 2 1) (mapcar (lambda (n) (node-width ir (first n))) sums))
      (is equal '((1d0 10d0) (3d0 10d0))
          (mapcar (lambda (n) (mapcar #'value-of (cddr n))) (remove 2 sums :key (lambda (n) (node-width ir (first n))))))
      (let ((wide (find 2 sums :key (lambda (n) (node-width ir (first n))))))
        (is equal 2d0 (value-of (third wide)))
        (is equal '(20d0 30d0) (mapcar #'value-of (cddr (nth (fourth wide) ir))))))
    (is = 4 (nami:synthdef-num-outputs 'expand-flat-and-nested-ir)))
  ;; The same for ugens: (lpf in (list 500 1000) (list 0.5 (list 0.7 0.9))) is
  ;; (lpf(500, 0.5) (lpf(1000, 0.7) lpf(1000, 0.9))): two inlined lpfs, one
  ;; and two channels wide. The second's g, from its one freq, is one
  ;; channel; its state (ic1, ic2) two.
  (nami:defsynth expand-flat-and-nested-lpf ()
    (out 0 (chan (lpf (lf-saw 100) (list 500 1000) (list 0.5d0 (list 0.7d0 0.9d0))) 0))
    (out 1 (chan (lpf (lf-saw 100) (list 500 1000) (list 0.5d0 (list 0.7d0 0.9d0))) 1)))
  (let* ((ir (nami:synthdef-ir 'expand-flat-and-nested-lpf))
         (tans (ir-ops ir :tan)))
    (is equal '(1 1) (mapcar (lambda (n) (node-width ir (first n))) tans))
    (is equal '(500d0 1000d0) (mapcar (lambda (n) (third (nth (svf-freq ir n) ir))) tans))
    ;; The saw's phase, the first lpf's ic1 and ic2, the second's.
    (is equal '(1 1 1 2 2) (mapcar (lambda (n) (node-width ir (first n))) (ir-ops ir :fb-var)))
    (is = 3 (nami:synthdef-num-outputs 'expand-flat-and-nested-lpf)))
  ;; SPLAY is width 2 whatever the width of its input.
  (dolist (n '(1 2 5))
    (eval `(nami:defsynth splay-ir () (out 0 (splay (sin-osc (list ,@(loop for i below n collect (* 100 (1+ i)))))))))
    (is = 2 (nami:synthdef-num-outputs 'splay-ir) "splay of ~D channels" n)))

(defun compile-error-of (thunk)
  (handler-case (progn (funcall thunk) nil)
    (nami:synth-compile-error (e) e)))

(define-test chan-out-of-range
  (let ((c (compile-error-of (lambda () (nami:defsynth bad-chan () (out 0 (chan (list 1 2) 2)))))))
    (true c "no synth-compile-error")
    (when c
      (is equal '(chan (list 1 2) 2) (nami:synth-compile-error-form c))
      (true (search "(CHAN (LIST 1 2) 2)" (princ-to-string c)) "~A" c)))
  (let ((c (compile-error-of (lambda () (nami:defsynth bad-chan () (out 0 (chan (* (list 1 (list 2 3)) 10) 2)))))))
    (true c "no synth-compile-error for a nested value")
    (when c (is equal '(chan (* (list 1 (list 2 3)) 10) 2) (nami:synth-compile-error-form c))))
  ;; The index must be a literal non-negative integer.
  (fail (nami:defsynth bad-chan ((i 0)) (out 0 (chan (list 1 2) i))) 'nami:synth-compile-error)
  (fail (nami:defsynth bad-chan () (out 0 (chan (list 1 2) -1))) 'nami:synth-compile-error)
  (fail (nami:defsynth bad-chan () (out 0 (chan (list 1 2)))) 'nami:synth-compile-error))

(define-test out-of-nested-value
  (let ((c (compile-error-of (lambda () (nami:defsynth bad-out () (out 0 (* (list 1 (list 2 3)) 10)))))))
    (true c "no synth-compile-error")
    (when c
      (is equal '(out 0 (* (list 1 (list 2 3)) 10)) (nami:synth-compile-error-form c))
      (true (search "CHAN" (nami:synth-compile-error-message c)) "~S does not suggest CHAN"
            (nami:synth-compile-error-message c))))
  ;; (OUT bus (LIST ...)) follows the same rule.
  (let ((c (compile-error-of (lambda () (nami:defsynth bad-out () (out 0 (list 1 (sin-osc (list 2 3)))))))))
    (true c "no synth-compile-error for (OUT bus (LIST ...))")
    (when c (true (search "CHAN" (nami:synth-compile-error-message c)))))
  ;; MIX, SPLAY and LIST are checked too.
  (fail (nami:defsynth bad-mix () (out 0 (mix))) 'nami:synth-compile-error)
  (fail (nami:defsynth bad-mix () (out 0 (mix 1 2))) 'nami:synth-compile-error)
  (fail (nami:defsynth bad-splay () (out 0 (splay (list 1 2) :width 3))) 'nami:synth-compile-error)
  (fail (nami:defsynth bad-splay () (out 0 (splay (list 1 2) :level-comp 1))) 'nami:synth-compile-error)
  (fail (nami:defsynth bad-splay () (out 0 (splay (list 1 2) :level))) 'nami:synth-compile-error)
  ;; SPLAY takes a flat value, and one-channel options.
  (fail (nami:defsynth bad-splay () (out 0 (splay (list 1 (list 2 3))))) 'nami:synth-compile-error)
  (fail (nami:defsynth bad-splay () (out 0 (splay (list 1 2) :spread (list 1 2)))) 'nami:synth-compile-error)
  ;; An option given twice is an error naming it.
  (let ((c (compile-error-of (lambda () (nami:defsynth bad-splay () (out 0 (splay (list 1 2) :level 1 :level 2)))))))
    (true c "no synth-compile-error for a repeated option")
    (when c (true (search ":LEVEL" (nami:synth-compile-error-message c)) "~S"
                  (nami:synth-compile-error-message c))))
  (fail (nami:defsynth bad-list () (out 0 (list))) 'nami:synth-compile-error)
  (dolist (name '(chan mix splay))
    (fail (nami::register-ugen name '() '(1d0))
        'error)))

;;; A ugen input declared :expand nil receives the whole value.

(defun register-sum-all ()
  "Defines the scratch ugen SUM-ALL: the sum of the channels of its one
non-expanding input, left to right."
  (eval '(nami:defugen sum-all ((xs :expand nil))
          :reference (lambda (sr) (declare (ignore sr))
                       (lambda (inputs) (reduce #'+ (first inputs))))
          (mix xs))))

(define-test expand-nil-input-ir
  (unwind-protect
       (progn
         (register-sum-all)
         (eval '(nami:defsynth sum-all-ir ((a 1) (b 2) (c 3)) (out 0 (sum-all (list a b c)))))
         (let* ((ir (nami:synthdef-ir 'sum-all-ir))
                (out (first (ir-ops ir :out)))
                (sum (nth (fourth out) ir)))
           ;; One channel: (a + b) + c, left to right.
           (is = 1 (node-width ir (first sum)))
           (is = 1 (nami:synthdef-num-outputs 'sum-all-ir))
           (is equal (list :+ (third sum) 2) (rest sum))
           (is equal '(:+ 0 1) (rest (nth (third sum) ir)))
           (is = 2 (length (ir-ops ir :+)))
           ;; The template for a three-channel argument is its own, cached.
           (is = 2 (hash-table-count (nami::ugen-templates (nami::find-ugen 'sum-all)))))
         ;; Its value cannot be nested.
         (fail (eval '(nami:defsynth sum-all-nested () (out 0 (sum-all (list 1 (list 2 3))))))
             'nami:synth-compile-error))
    (remhash "SUM-ALL" nami::*ugens*)))

;;; Per-sample regions (spec, compiler stage 4): z1, fb, and the regions the
;;; :sample nodes form.

(defun region-kinds (name)
  (mapcar (lambda (r) (getf r :kind)) (nami:synthdef-regions name)))

(define-test regions
  ;; Two independent chains: the lpf one (stateful) and arithmetic on an
  ;; input (stateless). 0.7 and 0.5 are single floats here: quiet.
  (handler-bind ((nami:single-float-literal #'muffle-warning))
    (nami::define-synthdef 'regions-two '()
                         '((out 0 (list (lpf (lf-saw 100) 1000 0.7) (* (%input 0) 0.5))))
                         :internal t)
    (nami::define-synthdef 'regions-joined '()
                         '((out 0 (+ (lpf (lf-saw 100) 1000 0.7) (* (%input 0) 0.5))))
                         :internal t))
  (let* ((ir (nami:synthdef-ir 'regions-two))
         (regions (nami:synthdef-regions 'regions-two))
         (classes (nami::node-rate-classes ir))
         (input (first (first (ir-ops ir :input))))
         (scaled (first (find-if (lambda (n) (and (eq :* (second n)) (eql input (third n)))) ir))))
    (is = 2 (length regions))
    (is equal '(:per-sample :vector) (sort (region-kinds 'regions-two) #'string<))
    (let ((per-sample (find :per-sample regions :key (lambda (r) (getf r :kind))))
          (vector (find :vector regions :key (lambda (r) (getf r :kind)))))
      ;; The inlined saw and lpf: every :sample node but the input and its product.
      (is equal (loop for node in ir
                      when (and (eq :sample (aref classes (first node)))
                                (not (member (first node) (list input scaled))))
                        collect (first node))
          (getf per-sample :nodes))
      (is = 3 (count-if (lambda (id) (eq :fb-var (second (nth id ir)))) (getf per-sample :nodes)))
      (is equal (list input scaled) (getf vector :nodes))
      (is = 1 (getf per-sample :width))
      (is = 1 (getf vector :width))))
  ;; Joined by +: one region, per-sample (it holds the lpf).
  (let* ((ir (nami:synthdef-ir 'regions-joined))
         (regions (nami:synthdef-regions 'regions-joined)))
    (is = 1 (length regions))
    (is eq :per-sample (getf (first regions) :kind))
    (is equal (loop for node in ir
                    when (eq :sample (aref (nami::node-rate-classes ir) (first node))) collect (first node))
        (getf (first regions) :nodes)))
  ;; z1 and fb make their region per-sample; a :pack joins its operands to
  ;; its reader; the width is the widest node's.
  (nami::define-synthdef 'regions-z1 '()
                       '((out 0 (* (list (%input 0) (%input 1)) (z1 (%input 0)))))
                       :internal t)
  (let ((regions (nami:synthdef-regions 'regions-z1)))
    (is = 1 (length regions))
    (is eq :per-sample (getf (first regions) :kind))
    (is = 2 (getf (first regions) :width)))
  (nami::define-synthdef 'regions-fb '() '((out 0 (fb (y) (+ (%input 0) (* 0.5d0 y))))) :internal t)
  (is equal '(:per-sample) (region-kinds 'regions-fb))
  ;; Constants, init and block values are inputs to a region, not in it.
  (nami::define-synthdef 'regions-inputs '((g 1d0))
                       '((out 0 (* (+ (%input 0) (sin 2d0)) g)))
                       :internal t)
  (let ((regions (nami:synthdef-regions 'regions-inputs))
        (ir (nami:synthdef-ir 'regions-inputs)))
    (is equal '(:vector) (region-kinds 'regions-inputs))
    (is equal (loop for node in ir
                    when (or (eq (second node) :input)
                             (eq :sample (aref (nami::node-rate-classes ir) (first node))))
                      collect (first node))
        (getf (first regions) :nodes))
    (is = 3 (length (getf (first regions) :nodes))))
  ;; No :sample node, no region.
  (nami:defsynth regions-none ((g 1d0)) (out 0 (* g 2d0)))
  (is equal '() (nami:synthdef-regions 'regions-none)))

(define-test z1-and-fb-ir
  (nami::define-synthdef 'z1-ir '() '((out 0 (z1 (list (%input 0) (%input 1))))) :internal t)
  (let* ((ir (nami:synthdef-ir 'z1-ir))
         (z1 (first (ir-ops ir :z1))))
    (is = 1 (length (ir-ops ir :z1)))
    (is = 2 (node-width ir (first z1)))
    (is eq :sample (aref (nami::node-rate-classes ir) (first z1))))
  ;; fb's variable takes the width of the body's value.
  (nami::define-synthdef 'fb-ir '()
                       '((out 0 (fb (y) (+ (* 0.1d0 (list (%input 0) (%input 1))) (* 0.9d0 y)))))
                       :internal t)
  (let* ((ir (nami:synthdef-ir 'fb-ir))
         (fb (first (ir-ops ir :fb))))
    (is = 1 (length (ir-ops ir :fb)))
    (is = 2 (node-width ir (first fb)))
    (is = 2 (node-width ir (third fb)))
    (is = 2 (nami:synthdef-num-outputs 'fb-ir)))
  ;; A body that picks a channel of its variable (cross-coupled feedback).
  (nami::define-synthdef 'fb-cross '()
                       '((out 0 (fb (y) (list (+ (%input 0) (* 0.5d0 (chan y 1)))
                                              (+ (%input 1) (* 0.5d0 (chan y 0)))))))
                       :internal t)
  (is = 2 (node-width (nami:synthdef-ir 'fb-cross)
                      (first (first (ir-ops (nami:synthdef-ir 'fb-cross) :fb)))))
  ;; Two fb forms with the same body are two feedback loops, not one.
  (nami::define-synthdef 'fb-two '()
                       '((out 0 (list (fb (y) (+ (%input 0) (* 0.5d0 y)))
                                      (fb (y) (+ (%input 0) (* 0.5d0 y))))))
                       :internal t)
  (is = 2 (length (ir-ops (nami:synthdef-ir 'fb-two) :fb))))

(define-test fb-variable-scope
  ;; An fb variable used outside its form is a compile error.
  (let ((c (compile-error-of (lambda ()
                               (nami:defsynth fb-outside ()
                                 (out 0 (+ (fb (y) (* 0.5d0 y)) y)))))))
    (true c "no synth-compile-error")
    (when c (is eq 'y (nami:synth-compile-error-form c))))
  (fail (nami:defsynth fb-bad () (out 0 (fb y (* 0.5d0 y)))) 'nami:synth-compile-error)
  (fail (nami:defsynth fb-bad () (out 0 (fb (y z) (* 0.5d0 y)))) 'nami:synth-compile-error)
  (fail (nami:defsynth fb-bad () (out 0 (fb (y)))) 'nami:synth-compile-error)
  (fail (nami:defsynth fb-bad () (out 0 (fb (:y) 1d0))) 'nami:synth-compile-error)
  (fail (nami:defsynth fb-bad () (out 0 (fb (y) (list 1d0 (list 2d0 3d0))))) 'nami:synth-compile-error)
  ;; No width of Y up to 64 fits: an error about FB's width, not CHAN's.
  (let ((c (compile-error-of (lambda () (nami:defsynth fb-too-wide () (out 0 (fb (y) (chan y 70))))))))
    (true c "no synth-compile-error")
    (when c
      (true (search "FB found no width" (nami:synth-compile-error-message c)) "~A"
            (nami:synth-compile-error-message c))))
  ;; An error in the body that Y's width does not change is reported as it is.
  (let ((c (compile-error-of (lambda () (nami:defsynth fb-unbound () (out 0 (fb (y) (+ y zz))))))))
    (true c "no synth-compile-error")
    (when c (is eq 'zz (nami:synth-compile-error-form c))))
  (fail (nami:defsynth z1-bad () (out 0 (z1))) 'nami:synth-compile-error)
  (fail (nami:defsynth z1-bad () (out 0 (z1 1d0 2d0))) 'nami:synth-compile-error)
  (dolist (name '(z1 fb))
    (fail (nami::register-ugen name '() '(1d0))
        'error)))

(define-test vectorize-is-part-of-the-hash
  (nami::define-synthdef 'vector-hash '() '((out 0 (* (%input 0) 2d0))) :internal t)
  (let ((on (let ((nami:*vectorize-across-time* t)) (nami:synthdef-hash 'vector-hash 64)))
        (off (let ((nami:*vectorize-across-time* nil)) (nami:synthdef-hash 'vector-hash 64))))
    (isnt equal on off))
  ;; The emitted segment: a loop over four samples at a time, of f64x4
  ;; (#simd[4]f64) values, only when vectorising.
  (flet ((segment (vectorize)
           (let ((nami:*vectorize-across-time* vectorize))
             (proc-text (emitted-source 'vector-hash) "segment"))))
    (true (search "f64x4 :: #simd[4]f64" (emitted-source 'vector-hash)))
    (true (search "i += 4" (segment t)))
    (true (search "f64x4" (segment t)))
    (false (search "i += 4" (segment nil)))
    (false (search "f64x4" (segment nil)))))

(define-test simd-is-part-of-the-hash
  ;; :simd (Task 12) is a build option: part of the hash, so the SIMD and
  ;; the scalar build are cached apart. *SIMD* is its default.
  (nami::define-synthdef 'simd-hash '() '((out 0 (z1 (list (%input 0) (%input 1))))) :internal t)
  (is eq t nami:*simd*)
  (let ((on (let ((nami:*simd* t)) (nami:synthdef-hash 'simd-hash 64)))
        (off (let ((nami:*simd* nil)) (nami:synthdef-hash 'simd-hash 64))))
    (isnt equal on off)
    (with-scratch-synthdef-cache (cache)
      (multiple-value-bind (path-on hash-on) (nami:build-synthdef 'simd-hash :block-size 64)
        (multiple-value-bind (path-off hash-off) (nami:build-synthdef 'simd-hash :block-size 64 :simd nil)
          (is equal on hash-on)
          (is equal off hash-off)
          (isnt equal (namestring path-on) (namestring path-off))))))
  ;; The width-2 per-sample region is one #simd[2]f64 vector per value with
  ;; :simd t, and scalar code per channel with :simd nil (which also emits
  ;; :vector regions as scalar loops).
  (flet ((segment (simd)
           (let ((nami:*simd* simd))
             (proc-text (emitted-source 'simd-hash) "segment"))))
    (true (search "f64x2" (segment t)))
    (false (search "f64x" (segment nil))))
  (nami::define-synthdef 'simd-hash-vector '() '((out 0 (* (%input 0) 2d0))) :internal t)
  ;; With :simd nil, *VECTORIZE-ACROSS-TIME* changes no code, nor the hash.
  (let ((nami:*simd* nil))
    (is equal
        (let ((nami:*vectorize-across-time* t)) (nami:synthdef-hash 'simd-hash-vector 64))
        (let ((nami:*vectorize-across-time* nil)) (nami:synthdef-hash 'simd-hash-vector 64))))
  (let ((nami:*simd* nil))
    (false (search "f64x4" (proc-text (emitted-source 'simd-hash-vector) "segment")))))

;;; DEFUGEN (Task 11): ugens written in the language, compiled once into an
;;; IR template and inlined at each call (the bit-exact checks through the
;;; harness are in measure-tests.lisp). Scratch ugens are removed after each
;;; test, so the contract tests never see them.

(defmacro with-scratch-ugens ((&rest names) &body body)
  `(unwind-protect (progn ,@body)
     (dolist (name ',names) (remhash (symbol-name name) nami::*ugens*))))

(defun define-dc-block ()
  "DC-BLOCK: y = (x - x[n-1]) + 0.995 y[n-1]."
  (eval '(nami:defugen dc-block ((x))
          :description "Test only: a DC blocker."
          (fb (y) (+ (- x (z1 x)) (* 0.995d0 y))))))

(defun define-leaky ()
  "LEAKY, y = x + g y[n-1], and DC-LEAKY, LEAKY of DC-BLOCK with g 0.25."
  (eval '(nami:defugen leaky ((x) (g :default 0.5d0)) (fb (y) (+ x (* g y)))))
  (eval '(nami:defugen dc-leaky ((x)) (leaky (dc-block x) :g 0.25d0))))

(defun define-state-probe ()
  "STATE-PROBE: three state variables, a starting at the constant 0.25, b at
1 / sr and c at sin(0.5) (init-rate), each output, then increased by STEP."
  (eval '(nami:defugen state-probe ((step :default 1d0))
          (state (a 0.25d0) (b (/ 1d0 (sample-rate))) (c (sin 0.5d0)))
          (let ((value (list a b c)))
            (setf a (+ a step) b (+ b step))
            (setf c (+ c step))
            value))))

(define-test defugen-keywords-defaults
  ;; (lpf x :q 2) is (lpf x 1000 2): freq takes its default. Same IR, so the
  ;; same code; inputs by keyword in any order.
  (nami::define-synthdef 'kw-a '() '((out 0 (lpf (%input 0) :q 2))) :internal t)
  (nami::define-synthdef 'kw-b '() '((out 0 (lpf (%input 0) 1000 2))) :internal t)
  (nami::define-synthdef 'kw-c '() '((out 0 (lpf :q 2 :in (%input 0)))) :internal t)
  (is equal (nami:synthdef-ir 'kw-b) (nami:synthdef-ir 'kw-a))
  (is equal (nami:synthdef-ir 'kw-b) (nami:synthdef-ir 'kw-c))
  (is string= (nami:synthdef-hash 'kw-b 64) (nami:synthdef-hash 'kw-a 64))
  ;; Errors name the ugen and the form.
  (flet ((check (body &rest parts)
           (let ((c (compile-error-of
                     (lambda () (nami::define-synthdef 'kw-bad '() `((out 0 ,body)) :internal t)))))
             (true c "~S: no synth-compile-error" body)
             (when c
               (is equal body (nami:synth-compile-error-form c))
               (dolist (part (cons "LPF" parts))
                 (true (search part (nami:synth-compile-error-message c)) "~S: ~S not in ~S"
                       body part (nami:synth-compile-error-message c)))))))
    (check '(lpf :q 2) "in" "required")
    (check '(lpf (%input 0) :cutoff 3) ":CUTOFF")
    (check '(lpf (%input 0) 1000 :freq 3) "freq" "twice")
    (check '(lpf (%input 0) 1 2 3) "at most 3")
    (check '(lpf (%input 0) :q) ":Q" "no value")
    (check '(lpf :q 2 (%input 0)) "keyword"))
  (fail (nami:defsynth kw-bad () (out 0 (lpf :freq 100))) 'nami:synth-compile-error))

(define-test defugen-template-and-calls-ir
  (with-scratch-ugens (dc-block)
    (define-dc-block)
    (let* ((meta (nami:ugen-metadata 'dc-block))
           (nodes (getf (getf meta :template) :nodes)))
      (is equal '(0 :arg 0 1) (first nodes))
      (is = 1 (count :z1 nodes :key #'second))
      (is = 1 (count :fb nodes :key #'second))
      (is equal '() (getf meta :state))
      (is equal "Test only: a DC blocker." (getf meta :description))
      (false (getf meta :reference))
      (is = 1 (getf meta :version)))
    ;; Two calls on different inputs: two inlined copies, each with its state.
    (nami::define-synthdef 'dc-two '() '((out 0 (list (dc-block (%input 0)) (dc-block (%input 1)))))
                         :internal t)
    (let ((ir (nami:synthdef-ir 'dc-two)))
      (is = 2 (length (ir-ops ir :fb)))
      (is = 2 (length (ir-ops ir :fb-var)))
      (is = 2 (length (ir-ops ir :z1)))
      (is = 0 (length (ir-ops ir :arg)) "a template placeholder is left"))
    ;; Two identical calls (the same values) are inlined once.
    (nami::define-synthdef 'dc-same '() '((out 0 (list (dc-block (%input 0)) (dc-block (%input 0)))))
                         :internal t)
    (is = 1 (length (ir-ops (nami:synthdef-ir 'dc-same) :fb)))
    ;; A two-channel argument: one copy, two channels wide, each channel
    ;; with its own state.
    (nami::define-synthdef 'dc-wide '() '((out 0 (dc-block (list (%input 0) (%input 1))))) :internal t)
    (let ((ir (nami:synthdef-ir 'dc-wide)))
      (is = 2 (nami:synthdef-num-outputs 'dc-wide))
      (dolist (op '(:fb :fb-var :z1))
        (is = 1 (length (ir-ops ir op)) "~S" op)
        (is = 2 (node-width ir (first (first (ir-ops ir op)))) "~S width" op)))))

(define-test defugen-nested-ir
  (with-scratch-ugens (dc-block leaky dc-leaky self-call)
    (define-dc-block)
    (define-leaky)
    (nami::define-synthdef 'dc-leaky-ir '() '((out 0 (dc-leaky (%input 0)))) :internal t)
    (let ((ir (nami:synthdef-ir 'dc-leaky-ir)))
      (is = 2 (length (ir-ops ir :fb)) "the two fb loops"))
    ;; The synthdef records the fingerprint of every ugen it inlines, the
    ;; inner ones too; each is the ugen's name, version, inputs and body.
    (let ((fingerprints (nami::%synthdef-ugen-fingerprints (nami::find-synthdef 'dc-leaky-ir))))
      (is equal '("DC-BLOCK" "DC-LEAKY" "LEAKY") (mapcar #'first fingerprints))
      (is equal (list "LEAKY" 1 (nami::canonical-forms
                                 (list :inputs (getf (nami:ugen-metadata 'leaky) :inputs)
                                       :body '((fb (y) (+ x (* g y)))))))
          (third fingerprints)))
    ;; A ugen cannot call itself: not when new (it is not defined yet)...
    (fail (eval '(nami:defugen self-call ((x)) (self-call x))) 'nami:synth-compile-error)
    (false (nami::find-ugen 'self-call))
    ;; ...nor when redefined; the old definition stays.
    (let ((c (handler-case (progn (eval '(nami:defugen leaky ((x)) (leaky x))) nil)
               (nami:synth-compile-error (e) e))))
      (true c "a recursive redefinition compiled")
      (when c (true (search "itself" (nami:synth-compile-error-message c)))))
    (is = 2 (length (getf (nami:ugen-metadata 'leaky) :inputs)))))

(define-test defugen-fingerprint-canonical
  ;; A gensym-named variable (from a macro) and the package a body was read
  ;; in do not change a ugen's fingerprint.
  (with-scratch-ugens (gensym-gain)
    (flet ((define-it ()
             (let ((g (gensym "GAIN")))
               (eval `(nami:defugen gensym-gain ((x)) (let ((,g 0.5d0)) (* ,g x)))))
             (nami::ugen-fingerprint (nami::find-ugen 'gensym-gain))))
      (let ((a (define-it))
            (b (define-it)))
        (is equal a b)
        (is equal '("LET" (((:uninterned 0) 0.5d0)) ("*" (:uninterned 0) "X"))
            (first (getf (third a) :body))))))
  (is equal (nami::canonical-forms (list (intern "X" :nami) (intern "X" :cl-user)))
      (nami::canonical-forms (list (intern "X" :cl-user) (intern "X" :nami))))
  ;; Two gensyms are told apart, by order of first appearance.
  (let ((g (gensym)) (h (gensym)))
    (is equal '((:uninterned 0) (:uninterned 1) (:uninterned 0))
        (nami::canonical-forms (list g h g)))))

(define-test defugen-fingerprint-in-hash
  ;; Under :propagate :explicit, so that redefining PROBE-GAIN does not
  ;; compile PROBE-GAIN-SYNTH again (propagation is tested in PROPAGATE-*).
  (unwind-protect
   (with-scratch-ugens (probe-gain)
   (let ((nami:*profile-overrides* '(:propagate :explicit)))
    (eval '(nami:defugen probe-gain ((x)) (* 0.5d0 x)))
    (nami::define-synthdef 'probe-gain-synth '() '((out 0 (probe-gain (%input 0)))) :internal t)
    (let ((ir (nami:synthdef-ir 'probe-gain-synth))
          (a (nami:synthdef-hash 'probe-gain-synth 64)))
      ;; The same body at a new version: the synthdef keeps the fingerprint
      ;; it was compiled with until it is compiled again; then only the
      ;; version differs, not the IR, and the hash changes.
      (eval '(nami:defugen probe-gain ((x)) :version 2 (* 0.5d0 x)))
      (is string= a (nami:synthdef-hash 'probe-gain-synth 64))
      (nami::define-synthdef 'probe-gain-synth '() '((out 0 (probe-gain (%input 0)))) :internal t)
      (is equal ir (nami:synthdef-ir 'probe-gain-synth))
      (let ((b (nami:synthdef-hash 'probe-gain-synth 64)))
        (isnt string= a b)
        ;; A different template changes it too.
        (eval '(nami:defugen probe-gain ((x)) :version 2 (* 0.25d0 x)))
        (nami::define-synthdef 'probe-gain-synth '() '((out 0 (probe-gain (%input 0)))) :internal t)
        (isnt string= b (nami:synthdef-hash 'probe-gain-synth 64))))))
    (remhash 'probe-gain-synth nami::*synthdefs*)))

(define-test defugen-expand-nil-width-errors
  ;; A non-expanding input takes its width from the call: PICK3 needs three
  ;; channels, so it is defined, and a call with two is an error there,
  ;; naming the ugen and the form.
  (with-scratch-ugens (pick3)
    (eval '(nami:defugen pick3 ((xs :expand nil)) (chan xs 2)))
    (true (nami::find-ugen 'pick3))
    ;; No one-channel template; its fingerprint does not need one.
    (false (getf (nami:ugen-metadata 'pick3) :template))
    (is equal (list "PICK3" 1 (list :inputs '(("XS" :range nil :default nil :units nil :expand nil))
                                    :body '(("CHAN" "XS" 2))))
        (nami::ugen-fingerprint (nami::find-ugen 'pick3)))
    (nami::define-synthdef 'pick3-three '() '((out 0 (pick3 (list 1d0 2d0 3d0)))) :internal t)
    (is = 1 (nami:synthdef-num-outputs 'pick3-three))
    (let ((c (handler-case
                 (progn (nami::define-synthdef 'pick3-two '() '((out 0 (pick3 (list 1d0 2d0))))
                                             :internal t)
                        nil)
               (nami:synth-compile-error (e) e))))
      (true c "a two-channel call of PICK3 compiled")
      (when c
        (true (search "PICK3" (princ-to-string c)) "~A" c)
        (true (search "(PICK3 (LIST 1.0d0 2.0d0))" (princ-to-string c)) "~A" c)))))

(define-test defugen-expand-nil-other-errors-at-definition
  ;; Only the errors that come from taking an :expand nil input as one
  ;; channel wait for the call; every other error in such a body is an error
  ;; at definition.
  (with-scratch-ugens (pick3 pick3-of bad-wide)
    (eval '(nami:defugen pick3 ((xs :expand nil)) (chan xs 2)))
    (flet ((fails-at-definition (form &rest parts)
             (let ((c (handler-case (progn (eval form) nil)
                        (nami:synth-compile-error (e) e))))
               (true c "~S was defined" form)
               (when c
                 (dolist (part parts)
                   (true (search part (princ-to-string c)) "~S not in ~A" part c))))))
      ;; A typo after the width-dependent CHAN.
      (fails-at-definition '(nami:defugen bad-wide ((xs :expand nil)) (+ (chan xs 2) undefined-thing))
                           "UNDEFINED-THING")
      ;; A forward reference.
      (fails-at-definition '(nami:defugen bad-wide ((xs :expand nil)) (later-ugen (chan xs 2)))
                           "LATER-UGEN" "defined before")
      (false (nami::find-ugen 'bad-wide))
      ;; A CHAN out of range on a value that does not come from the input.
      (fails-at-definition '(nami:defugen bad-wide ((xs :expand nil)) (+ (chan xs 2) (chan (list 1d0 2d0) 2)))
                           "out of range")
      (false (nami::find-ugen 'bad-wide))
      ;; A broken redefinition keeps the old definition.
      (fails-at-definition '(nami:defugen pick3 ((xs :expand nil)) (no-such-op (chan xs 2)))
                           "NO-SUCH-OP")
      (is equal '((chan xs 2)) (nami::ugen-body (nami::find-ugen 'pick3))))
    ;; PICK3 still works, also inside another ugen's body on that ugen's own
    ;; :expand nil input: defined, and checked at its calls.
    (eval '(nami:defugen pick3-of ((ys :expand nil)) (* 2d0 (pick3 ys))))
    (nami::define-synthdef 'pick3-of-three '() '((out 0 (pick3-of (list 1d0 2d0 3d0)))) :internal t)
    (is = 1 (nami:synthdef-num-outputs 'pick3-of-three))
    (fail (nami::define-synthdef 'pick3-of-two '() '((out 0 (pick3-of (list 1d0 2d0)))) :internal t)
        'nami:synth-compile-error)))

;;; The width of a multichannel value, (length x), and :width on an
;;; :expand nil input (plan 3b2 Task 6, S3).

(defun define-internal (name &rest body)
  "Defines the internal synthdef NAME, with no parameters, of the forms BODY."
  (nami::define-synthdef name '() body :internal t))

(defun output-constant (ir)
  "The operands of the :const node that is channel 0 of IR's one :out, looking
through conversions to f64; NIL when it is not a constant."
  (let ((node (nth (fourth (first (ir-ops ir :out))) ir)))
    (loop while (eq (second node) :convert) do (setf node (nth (fourth node) ir)))
    (and (eq (second node) :const) (cddr node))))

(define-test length-of-channels
  (with-scratch-ugens (doc-n plain-n array-n wrapped-n)
    (with-scratch-synthdef-cache (cache)
      (eval '(nami:defugen doc-n ((x :expand nil)) (f64 (length x))))
      ;; Each width is a template of its own, and the length a constant in it.
      (loop for (name width) in '((len-1 1) (len-3 3) (len-8 8))
            do (define-internal name `(out 0 (doc-n (list ,@(loop for k below width collect `(%input ,k))))))
               (is equal (list width :i64) (output-constant (nami:synthdef-ir name)))
               (is equal (list (float width 1d0))
                   (remove-duplicates (render-mono name 128))))
      (is = 3 (hash-table-count (nami::ugen-templates (nami::find-ugen 'doc-n))))
      ;; A single number is one channel; so is an input that expands, in each
      ;; of the call's instances.
      (define-internal 'len-number '(out 0 (doc-n 440)))
      (is equal '(1 :i64) (output-constant (nami:synthdef-ir 'len-number)))
      (eval '(nami:defugen plain-n (x) (+ x (length x))))
      (define-internal 'len-plain '(out 0 (chan (plain-n (list 10 20 30)) 2)))
      (is equal '(31d0) (remove-duplicates (render-mono 'len-plain 128)))
      ;; (channels a) has the array's maximum of channels, whatever its
      ;; current length, which (length a) still is.
      (eval '(nami:defugen array-n ((a :type (array :max 8)))
              (+ (* 100 (length (channels a))) (length a))))
      (define-internal 'len-array '(out 0 (array-n #(1 2 3))))
      (is equal '(803d0) (remove-duplicates (render-mono 'len-array 128)))
      ;; In a synthdef body: a list, a variable naming one, an expanded call,
      ;; integer channels.
      (loop for (body width) in '(((length (list 1 2 3)) 3)
                                  ((let ((x (list 1 2 3 4))) (length x)) 4)
                                  ((length (lf-saw (list 100 200))) 2)
                                  ((length (list (i32 (%input 0)) (i32 (%input 1)))) 2))
            do (define-internal 'len-body `(out 0 ,body))
               (is equal (list width :i64) (output-constant (nami:synthdef-ir 'len-body)) "~S" body))
      ;; Through another ugen's :expand nil input.
      (eval '(nami:defugen wrapped-n ((y :expand nil)) (doc-n y)))
      (define-internal 'len-wrapped '(out 0 (wrapped-n (list 1 2 3 4 5))))
      (is equal '(5 :i64) (output-constant (nami:synthdef-ir 'len-wrapped))))))

(define-test length-in-constant-places
  ;; The length is a compile-time constant: it can start a state variable,
  ;; and it bounds a LOOP with no :MAX. It is not a literal, so the loop is a
  ;; runtime loop and CHAN does not take it as an index.
  (with-scratch-ugens (len-state len-loop len-chan)
    (with-scratch-synthdef-cache (cache)
      (eval '(nami:defugen len-state ((x :expand nil))
              (state (z (/ 1 (f64 (length x)))))
              (setf z (+ z 1))
              (+ z (* 0 (mix x)))))
      (define-internal 'len-state-4 '(out 0 (len-state (list 1 2 3 4))))
      (is equal '(1.25d0 2.25d0) (subseq (render-mono 'len-state-4 128) 0 2))
      (eval '(nami:defugen len-loop ((x :expand nil))
              (+ (* 0 (mix x)) (loop for i below (length x) sum (+ i 1)))))
      (define-internal 'len-loop-4 '(out 0 (len-loop (list 1 2 3 4))))
      (is equal '(10d0) (remove-duplicates (render-mono 'len-loop-4 128)))
      (true (ir-ops (nami:synthdef-ir 'len-loop-4) :loop))
      (let ((c (compile-error-of
                (lambda () (eval '(nami:defugen len-chan ((x :expand nil)) (chan x (length x))))))))
        (true (and c (search "literal" (princ-to-string c))) "~A" c)))))

(define-test loop-below-length
  ;; A LOOP over (length x) at several widths, its body reading X or not,
  ;; against sums worked out by hand (X's channels are 10, 20, ..., so n
  ;; channels sum to 5 n (n + 1), and the i below n to n (n - 1) / 2).
  (with-scratch-ugens (ll-index ll-chan ll-mix ll-beside ll-do ll-from ll-four ll-fixed ll-count)
    (with-scratch-synthdef-cache (cache)
      (eval '(nami:defugen ll-index ((x :expand nil)) (loop for i below (length x) sum i)))
      (eval '(nami:defugen ll-chan ((x :expand nil))
              (loop for i below (length x) sum (* (+ i 1) (chan x 0)))))
      (eval '(nami:defugen ll-mix ((x :expand nil) (g :default 2))
              (* g (loop for i below (length x) sum (* i (mix x))))))
      (eval '(nami:defugen ll-beside ((x :expand nil))
              (+ (mix x) (loop for i below (length x) sum i))))
      (eval '(nami:defugen ll-do ((x :expand nil))
              (state (z 0))
              (setf z 0)
              (loop for i below (length x) do (setf z (+ z (* i (mix x)))))
              z))
      (eval '(nami:defugen ll-from ((x :expand nil))
              (loop for i from 1 to (length x) maximize (* i (chan x 0)))))
      ;; A count that is not a length: the widths alone made these fail.
      (eval '(nami:defugen ll-count ((x :expand nil) n)
              (+ (mix x) (loop for i below n :max 8 sum i))))
      (labels ((synth (ugen width more)
                 (let ((name (intern (format nil "~A-~D" ugen width) :nami-engine/tests)))
                   (define-internal name
                       `(out 0 (,ugen (list ,@(loop for k from 1 to width collect (* 10 k))) ,@more)))
                   name))
               (value (ugen width &rest more)
                 (remove-duplicates (render-mono (synth ugen width more) 128))))
        ;; Built together first. One whose definition is an error is left out
        ;; here, and reported by its own assertion below.
        (nami:build-synthdefs
         (loop for n in '(1 2 3 4 8)
               append (loop for (ugen . more) in '((ll-index) (ll-chan) (ll-mix) (ll-beside) (ll-do)
                                                   (ll-from) (ll-count 4))
                            for name = (ignore-errors (synth ugen n more))
                            when name collect name))
         :block-size 64)
        (loop for (n indices sum) in '((1 0 10) (2 1 30) (3 3 60) (4 6 100) (8 28 360))
              do (loop for (ugen want . more) in `((ll-index ,indices)
                                                   (ll-chan ,(* 10 (+ indices n)))
                                                   (ll-mix ,(* 2 indices sum))
                                                   (ll-beside ,(+ sum indices))
                                                   (ll-do ,(* indices sum))
                                                   (ll-from ,(* 10 n))
                                                   (ll-count ,(+ sum 6) 4))
                       do (is equal (list (float want 1d0))
                              (handler-case (apply #'value ugen n more)
                                (error (e) (princ-to-string e)))
                              "~A at width ~D" ugen n)))
        ;; Declared :width: compiled at 4 when defined.
        (is eq 'll-four
            (handler-case (eval '(nami:defugen ll-four ((x :expand nil :width 4))
                                  (loop for i below (length x) sum (* i (chan x 3)))))
              (error (e) (princ-to-string e))))
        (is equal '(240d0) (handler-case (value 'll-four 4) (error (e) (princ-to-string e))))
        (is eq 'll-fixed
            (handler-case (eval '(nami:defugen ll-fixed ((x :expand nil :width 4))
                                  (loop for i below (length x) sum i)))
              (error (e) (princ-to-string e))))
        (is equal '(6d0) (handler-case (value 'll-fixed 4) (error (e) (princ-to-string e))))))))

(define-test length-errors
  (flet ((message (body)
           (let ((c (compile-error-of (lambda () (define-internal 'len-bad `(out 0 ,body))))))
             (and c (nami:synth-compile-error-message c)))))
    (let ((m (message '(length (list 1 (list 2 3))))))
      (true (and m (search "LENGTH" m) (search "nested" m)) "~S" m))
    (let ((m (message '(length 3))))
      (true (and m (search "LENGTH" m) (search "multichannel" m)) "~S" m))
    (true (search "1 argument" (message '(length (list 1 2) 3))))))

(define-test length-keeps-random-numbering
  ;; Asking for a width adds no random call: the streams of a random ugen's
  ;; calls are those of the same body with the number written out.
  (with-scratch-ugens (noisy-len noisy-lit)
    (eval '(nami:defugen noisy-len ((x :expand nil))
            (+ (* (white-noise) (length x)) (mix x) (white-noise))))
    (eval '(nami:defugen noisy-lit ((x :expand nil))
            (+ (* (white-noise) 3) (mix x) (white-noise))))
    (flet ((seeds (ugen)
             (define-internal 'noisy-synth `(out 0 (+ (white-noise) (,ugen (list 1 2 3)) (,ugen (list 1 2 3)))))
             (mapcar #'cddr (ir-ops (nami:synthdef-ir 'noisy-synth) :rng-seed))))
      (is equal (seeds 'noisy-lit) (seeds 'noisy-len))
      (is equal '(0 1 2 3 4) (remove-duplicates (mapcar #'first (seeds 'noisy-len)))))))

(define-test householder-any-width
  ;; x - (2 / n) * sum(x), n the width of the call, against the same
  ;; arithmetic in Lisp, bit for bit.
  (with-scratch-ugens (hh)
    (with-scratch-synthdef-cache (cache)
      (eval '(nami:defugen hh ((x :expand nil))
              (- x (* (/ 2 (f64 (length x))) (mix x)))))
      (dotimes (k 3)
        (define-internal 'hh-3 `(out 0 (let ((r (fb (y) (+ y 0.013d0))))
                                         (chan (hh (list r 0.3d0 (* r 0.7d0))) ,k))))
        (let ((r 0d0))
          (is equal (loop repeat 128
                          collect (progn (setf r (+ r 0.013d0))
                                         (let* ((x (list r 0.3d0 (* r 0.7d0)))
                                                (s (+ (+ (first x) (second x)) (third x))))
                                           (- (nth k x) (* (/ 2d0 3d0) s)))))
              (render-mono 'hh-3 128)
              "channel ~D" k))))))

(define-test width-checked
  (with-scratch-ugens (four four-of four-pair four-exact bad-four)
    (eval '(nami:defugen four ((x :expand nil :width 4) (g :default 1)) (* g (list (chan x 3) (length x)))))
    (is equal '("X" 4) (let ((input (first (getf (nami:ugen-metadata 'four) :inputs))))
                         (list (symbol-name (first input)) (getf (rest input) :width))))
    ;; Compiled at its width when defined, so it has a template.
    (true (getf (nami:ugen-metadata 'four) :template))
    (define-internal 'four-ok '(out 0 (four (list 1 2 3 4))))
    (is = 2 (nami:synthdef-num-outputs 'four-ok))
    (flet ((rejects (width body &optional (ugen "FOUR"))
             (let* ((c (compile-error-of (lambda () (define-internal 'four-bad `(out 0 ,body)))))
                    (m (and c (princ-to-string c))))
               (true c "~S compiled" body)
               (when c
                 (dolist (part (list (format nil "Input X of ~A" ugen) ":width 4"
                                     (format nil "gives it ~D" width)))
                   (true (search part m) "~S not in ~A" part m))))))
      (rejects 3 '(four (list 1 2 3)))
      (rejects 5 '(four (list 1 2 3 4 5)))
      (rejects 1 '(four 440))
      ;; Not hidden by the expansion of another input.
      (rejects 3 '(four (list 1 2 3) (list 1 2)))
      ;; A ugen that passes its own :expand nil input on is defined, whatever
      ;; it does with the result, and checked at its calls.
      (eval '(nami:defugen four-of ((y :expand nil)) (chan (four y) 1)))
      (define-internal 'four-of-ok '(out 0 (four-of (list 1 2 3 4))))
      (is = 1 (nami:synthdef-num-outputs 'four-of-ok))
      (rejects 3 '(four-of (list 1 2 3)))
      ;; The widths that no call can put right are errors at definition.
      (true (compile-error-of (lambda () (eval '(nami:defugen bad-four (y) (four y))))))
      (true (compile-error-of
             (lambda () (eval '(nami:defugen bad-four ((y :expand nil :width 3)) (four y))))))
      (true (compile-error-of
             (lambda () (eval '(nami:defugen bad-four ((y :expand nil :width 4)) (chan y 4))))))
      (false (nami::find-ugen 'bad-four))
      (eval '(nami:defugen four-exact ((y :expand nil :width 4)) (four y))))))

(define-test width-in-fingerprint
  ;; :width is part of the ugen's inputs, so of its fingerprint, and only
  ;; when given: other ugens keep theirs.
  (with-scratch-ugens (wide-in)
    (flet ((inputs () (getf (third (nami::ugen-fingerprint (nami::find-ugen 'wide-in))) :inputs)))
      (eval '(nami:defugen wide-in ((x :expand nil)) (mix x)))
      (is equal '(("X" :range nil :default nil :units nil :expand nil)) (inputs))
      (eval '(nami:defugen wide-in ((x :expand nil :width 2)) (mix x)))
      (is equal '(("X" :range nil :default nil :units nil :expand nil :width 2)) (inputs)))))

(define-test width-redefinition
  ;; Templates that hold a ugen inlined are dropped when it is redefined.
  (with-scratch-ugens (len-inner len-outer)
    (eval '(nami:defugen len-inner ((x :expand nil)) (length x)))
    (eval '(nami:defugen len-outer ((x :expand nil)) (len-inner x)))
    (define-internal 'len-before '(out 0 (len-outer (list 1 2 3))))
    (is equal '(3 :i64) (output-constant (nami:synthdef-ir 'len-before)))
    (remhash 'len-before nami::*synthdefs*)
    (eval '(nami:defugen len-inner ((x :expand nil :width 3)) (length (list (chan x 0) (chan x 1)))))
    (define-internal 'len-after '(out 0 (len-outer (list 1 2 3))))
    (is equal '(2 :i64) (output-constant (nami:synthdef-ir 'len-after)))
    (true (compile-error-of (lambda () (define-internal 'len-after '(out 0 (len-outer (list 1 2)))))))
    ;; Now LEN-INNER declares a :width before the change (see also
    ;; WIDTH-CHECKED-CALL-IS-A-DEPENDENCY): LEN-OUTER, defined while it did,
    ;; is compiled again for a new body and for a new width.
    (remhash 'len-after nami::*synthdefs*)
    (eval '(nami:defugen len-outer ((y :expand nil)) (len-inner y)))
    (define-internal 'len-again '(out 0 (len-outer (list 1 2 3))))
    (remhash 'len-again nami::*synthdefs*)
    (eval '(nami:defugen len-inner ((x :expand nil :width 3)) (length x)))
    (define-internal 'len-again '(out 0 (len-outer (list 1 2 3))))
    (is equal '(3 :i64) (output-constant (nami:synthdef-ir 'len-again)))
    (remhash 'len-again nami::*synthdefs*)
    (eval '(nami:defugen len-inner ((x :expand nil :width 4)) (length x)))
    (define-internal 'len-again '(out 0 (len-outer (list 1 2 3 4))))
    (is equal '(4 :i64) (output-constant (nami:synthdef-ir 'len-again)))
    (true (compile-error-of (lambda () (define-internal 'len-again '(out 0 (len-outer (list 1 2 3)))))))))

(define-test width-needs-expand-nil
  (with-scratch-ugens (bad-width)
    (loop for (spec . parts) in '(((x :width 4) ":EXPAND NIL")
                                  ((x :expand t :width 4) ":EXPAND NIL")
                                  ((x :type (array :max 4) :width 4) ":WIDTH")
                                  ((x :expand nil :width 0) ":width 0")
                                  ((x :expand nil :width -1) ":width -1")
                                  ((x :expand nil :width 2.0) ":width 2.0")
                                  ((x :expand nil :width nil) ":width NIL"))
          do (let ((m (handler-case (progn (nami::register-ugen 'bad-width (list spec) '(1)) nil)
                        (error (e) (princ-to-string e)))))
               (true m "~S was accepted" spec)
               (dolist (part (cons "BAD-WIDTH" parts))
                 (true (search part m :test #'char-equal) "~S not in ~A" part m))
               (false (nami::find-ugen 'bad-width))))))

(define-test align-option
  ;; :align nil on any kind of input is kept in the metadata; the default, T,
  ;; is not written there, so no other ugen's hash changes.
  (with-scratch-ugens (aligned-in)
    (flet ((input (spec)
             (nami::register-ugen 'aligned-in (list spec) '(1))
             (first (getf (nami:ugen-metadata 'aligned-in) :inputs))))
      (loop for spec in '((x) (x :range (0 1) :default 0) (x :expand nil :width 2) (x :type (array :max 4)))
            for plain = (input spec)
            do (is equal plain (input (append spec '(:align t))))
               (true (nami::input-aligned-p plain))
               (is equal (append plain '(:align nil)) (input (append spec '(:align nil))))
               (false (nami::input-aligned-p (input (append spec '(:align nil))))))))
  (with-scratch-ugens (bad-align)
    (loop for spec in '((x :align :no) (x :align 0) (x :type (array :max 4) :align 1))
          do (let ((m (handler-case (progn (nami::register-ugen 'bad-align (list spec) '(1)) "")
                        (error (e) (princ-to-string e)))))
               (dolist (part (list "BAD-ALIGN" "X" (format nil ":align ~S" (getf (rest spec) :align)) "T or NIL"))
                 (true (search part m :test #'char-equal) "~S not in ~A" part m))
               (false (nami::find-ugen 'bad-align))))))

(define-test unread-sample-nodes-left-out
  ;; Channel 1 of a list of two audio inputs: input 0 is never read, so it is
  ;; not in SEGMENT (Odin rejects a local that is never used), nor is a
  ;; state variable whose value reaches no output.
  (nami::define-synthdef 'unread-input '() '((out 0 (chan (list (%input 0) (%input 1)) 1)))
                       :internal t)
  (let* ((ir (nami:synthdef-ir 'unread-input))
         (lir (nami::lower-to-loop-ir ir))
         (inputs (ir-ops ir :input)))
    (is = 2 (length inputs))
    (is equal (list (first (second inputs))) (nami::loop-ir-segment lir)))
  (nami::define-synthdef 'unread-state '()
                       '((out 0 (let ((ramp (fb (y) (+ y 1d0)))) (chan (list ramp 0.5d0) 1))))
                       :internal t)
  (let* ((ir (nami:synthdef-ir 'unread-state))
         (lir (nami::lower-to-loop-ir ir)))
    (true (ir-ops ir :fb-var))
    (is equal '() (nami::loop-ir-segment lir))
    (is equal '() (nami::loop-ir-state-initial-values lir))))

(define-test defugen-forward-reference-error
  ;; A ugen calling one not defined yet: the error says so.
  (with-scratch-ugens (uses-later)
    (let ((c (handler-case (progn (eval '(nami:defugen uses-later ((x)) (later-ugen x))) nil)
               (nami:synth-compile-error (e) e))))
      (true c)
      (when c
        (true (search "LATER-UGEN" (nami:synth-compile-error-message c)))
        (true (search "defined before" (nami:synth-compile-error-message c)))))))

(define-test defugen-errors
  (with-scratch-ugens (bad-ugen)
    (flet ((bad (form &rest parts)
             (let ((c (handler-case (progn (eval form) nil)
                        (nami:synth-compile-error (e) e))))
               (true c "~S compiled" form)
               (when c
                 (true (search "ugen BAD-UGEN" (princ-to-string c)) "~A" c)
                 (dolist (part parts)
                   (true (search part (nami:synth-compile-error-message c)) "~S not in ~S"
                         part (nami:synth-compile-error-message c)))))))
      ;; INIT is a constant or init-rate expression, one channel.
      (bad '(nami:defugen bad-ugen ((x)) (state (a x)) a) "init-rate")
      (bad '(nami:defugen bad-ugen ((x)) (state (a (z1 1d0))) a) "init-rate")
      (bad '(nami:defugen bad-ugen ((x)) (state (a (list 1d0 2d0))) a) "one channel")
      ;; SETF: at the top level only, of a state variable, one channel.
      (bad '(nami:defugen bad-ugen ((x)) (state (a 0d0)) (+ x (setf a 1d0))) "top level")
      (bad '(nami:defugen bad-ugen ((x)) (setf x 1d0) x) "not a state variable")
      (bad '(nami:defugen bad-ugen ((x)) (state (a 0d0)) (let ((a 1d0)) (setf a 2d0)) x)
           "not a state variable")
      (bad '(nami:defugen bad-ugen ((x)) (state (a 0d0)) (setf a (list x x)) a) "one channel")
      (bad '(nami:defugen bad-ugen ((x)) (state (a 0d0)) (setf a) a))
      ;; STATE: first, each variable once, then a value.
      (bad '(nami:defugen bad-ugen ((x)) x (state (a 0d0))) "first form")
      (bad '(nami:defugen bad-ugen ((x)) (state (a 0d0) (a 1d0)) a) "twice")
      (bad '(nami:defugen bad-ugen ((x)) (state (x 0d0)) x) "name of an input")
      (bad '(nami:defugen bad-ugen ((x)) (state (a 0d0))) "needs a form")
      ;; The value is flat; OUT is for synthdefs.
      (bad '(nami:defugen bad-ugen ((x)) (list x (list x x))) "flat")
      (bad '(nami:defugen bad-ugen ((x)) (out 0 x)))
      (bad '(nami:defugen bad-ugen ((x)) (+ x undefined-thing)) "UNDEFINED-THING"))
    (false (nami::find-ugen 'bad-ugen))
    ;; Malformed definitions are errors too.
    (fail (eval '(nami:defugen bad-ugen ((x :role :coef)) x)))
    (fail (eval '(nami:defugen bad-ugen ((x)) :nope 1 x)))
    (fail (eval '(nami:defugen bad-ugen ((x) (x)) x)))
    (fail (eval '(nami:defugen bad-ugen ((x)) :characteristic (:cutoff y) x)))
    (fail (eval '(nami:defugen bad-ugen ((x)))))
    (fail (eval '(nami:defugen let ((x)) x)))
    (false (nami::find-ugen 'bad-ugen)))
  ;; STATE and SETF are not part of DEFSYNTH bodies.
  (fail (nami:defsynth bad-setf ((a 1d0)) (out 0 (setf a 2d0))) 'nami:synth-compile-error)
  (fail (nami:defsynth bad-state () (out 0 (state (a 1d0)))) 'nami:synth-compile-error))

(define-test state-init-in-image-emitted
  ;; A state variable's init, :constant (a) or :init-rate (b from the sample
  ;; rate, c a libm call on a constant), is written into the image in LOAD;
  ;; START never assigns it.
  (with-scratch-ugens (state-probe)
    (define-state-probe)
    (nami::define-synthdef 'state-probe-synth '((step 1d0)) '((out 0 (state-probe step))) :internal t)
    (let* ((ir (nami:synthdef-ir 'state-probe-synth))
           (classes (nami::node-rate-classes ir))
           (vars (ir-ops ir :fb-var))
           (inits (mapcar #'fourth vars))
           (lir (nami::lower-to-loop-ir ir))
           (source (emitted-source 'state-probe-synth)))
      (is = 3 (length vars))
      (is equal '(:constant :init :init) (mapcar (lambda (i) (aref classes i)) inits))
      (is equal (loop for v in vars for i in inits collect (list (format nil "n~D_prev" (first v)) i 0))
          (nami::loop-ir-state-initial-values lir))
      (let ((load (proc-text source "load")))
        (loop for v in vars
              for i in inits
              do (true (search (format nil "sh.image.n~D_prev = n~D" (first v) i) load)
                       "the init of n~D is not in the image: ~A" (first v) load))
        ;; Before UPDATE, which may read the image.
        (true (< (search "_prev = " load) (search "update(&sh.image" load))))
      (dolist (proc '("start" "update" "prepare" "reset"))
        (is = 0 (count-of "_prev" (proc-text source proc)) "~A assigns state" proc)))))

;;; IF, WHEN, UNLESS, COND, CASE and ECASE choose as the body compiles
;;; (conditions.lisp; plan 3b3 Task 6).

(defun form-ir (form)
  "The IR of the synthdef (out 0 FORM), with the parameters X and FREQ."
  (nami:synthdef-ir (nami::define-synthdef 'form-ir '((x 0d0) (freq 100d0)) `((out 0 ,form))
                                           :internal t)))

(defun form-error (form)
  "The message of the compile error of FORM, compiled as FORM-IR does, or NIL."
  (let ((c (compile-error-of (lambda () (form-ir form)))))
    (and c (nami:synth-compile-error-message c))))

(defun ugen-error (form)
  "The message of the compile error of the DEFUGEN form FORM, or NIL."
  (let ((c (compile-error-of (lambda () (eval form)))))
    (and c (nami:synth-compile-error-message c))))

(defun ugen-nodes (name &rest widths)
  "The nodes of ugen NAME's template at the input WIDTHS."
  (nami::template-nodes (nami::ugen-template (nami::find-ugen name) widths)))

(define-test if-chooses-branch
  ;; Only the chosen branch is compiled, and the IR is that of the branch: the
  ;; other one may call a ugen that does not exist.
  (let ((saw (form-ir '(lf-saw 100))))
    (dolist (form '((if (> 3 2) (lf-saw 100) (no-such-ugen))
                    (if (< 3 2) (no-such-ugen) (lf-saw 100))
                    (if t (lf-saw 100))
                    (if :any-keyword (lf-saw 100) (no-such-ugen))
                    (if nil (no-such-ugen) (lf-saw 100))
                    (when (> 3 2) (lf-saw 100))
                    (unless (> 2 3) (lf-saw 100))
                    (cond ((> 2 3) (no-such-ugen)) ((> 3 2) (lf-saw 100)) ((no-such-test) 1))
                    (cond (nil (no-such-ugen)) (t (lf-saw 100)))
                    ;; A clause of several forms, whose value is the last one's.
                    (cond ((> 2 3)) (t (when nil 1) (if nil 2) (lf-saw 100)))
                    (case 2 (1 (no-such-ugen)) (2 (lf-saw 100)) (3 (no-such-ugen)))
                    (case (+ 1 2) ((1 2) (no-such-ugen)) ((3 4) (lf-saw 100)))
                    (case :b (:a (no-such-ugen)) ((:b :c) (lf-saw 100)) (t (no-such-ugen)))
                    (case :z (:a (no-such-ugen)) (t (lf-saw 100)))
                    (case :z (:a (no-such-ugen)) (otherwise (lf-saw 100)))
                    (case nil (nil (no-such-ugen)) ((nil) (lf-saw 100)))
                    (case t ((nil) (no-such-ugen)) ((t) (lf-saw 100)))
                    (case 1/2 (0.5d0 (lf-saw 100)))
                    (ecase 2 (1 (no-such-ugen)) ((2 3) (lf-saw 100)))
                    (ecase t ((nil) (no-such-ugen)) (t (lf-saw 100)))
                    ;; One in another.
                    (if (> 3 2) (case 1 (1 (lf-saw 100))) (no-such-ugen))))
      (is equal saw (form-ir form) "~S" form)))
  ;; In place: a chosen literal is that literal, whatever it meets.
  (loop for (form want)
          in '(((let ((k 1)) (if (= k 1) (lf-saw 100) (no-such-ugen))) (let ((k 1)) (lf-saw 100)))
               ((+ (i32 x) (if t 3 4)) (+ (i32 x) 3))
               ((+ (i32 x) (let ((k (if nil 3 4))) k)) (+ (i32 x) (let ((k 4)) k)))
               ((aref #(5 6 7) (case :b (:a 0) (:b 1))) (aref #(5 6 7) 1))
               ((loop for i below (if t 3 9) sum (sin (* i x))) (loop for i below 3 sum (sin (* i x))))
               ((let ((a (if t #(1 2) #(3)))) (aref a 1)) (let ((a #(1 2))) (aref a 1)))
               ((if t (list x freq) x) (list x freq)))
        do (is equal (form-ir want) (form-ir form) "~S" form)))

(define-test if-known-conditions
  (flet ((chosen (condition)
           ;; :then, :else or the error message.
           (or (form-error `(if ,condition 1 2))
               (let ((ir (form-ir `(if ,condition 1 2))))
                 (cond ((equal ir (form-ir 1)) :then) ((equal ir (form-ir 2)) :else) (t ir))))))
    (loop for (want . conditions)
            in '((:then
                  t :a (= 1 1) (= 1 1 1) (/= 1 2) (/= 1 2 3) (< 1 2) (< 1 2 3) (<= 1 1 2) (> 2 1) (>= 2 2 1)
                  (eq :a :a) (eql 3 3) (eql nil nil) (not nil) (not (> 1 2))
                  (and) (and t :a) (and (> 2 1) (< 2 3)) (or nil t) (or nil :a)
                  (= (+ 1 2 3) 6) (= (- 5 2 1) 2) (= (- 5) -5) (= (* 2 3 4) 24)
                  (= (/ 1 3) 1/3) (= (/ 4) 1/4) (= (/ 12 2 3) 2)
                  (= (min 3 1 2) 1) (= (max 3 1 2) 3) (= (abs -7/2) 7/2)
                  (= (mod -7 3) 2) (= (rem -7 3) -1) (= (mod 7/2 1) 1/2)
                  (= (floor 7/2) 3) (= (floor -7/2) -4) (= (floor 7 2) 3) (= (floor -7 2) -4)
                  ;; Exact, where doubles are not.
                  (= (* 3 1/3) 1) (/= (+ 0.1d0 0.2d0) 0.3d0) (< 9007199254740992 9007199254740993)
                  (= (- (+ 1d300 1) 1d300) 1) (= 0.5d0 1/2) (eql 1 1d0)
                  ;; Known without its unknown part.
                  (or t (> x 1)) (not (and nil (> x 1)))
                  (eq (and t :a) :a) (eql (or nil 4) 4) (eql (or nil (and t 8)) 8)
                  ;; Lengths.
                  (= (length #(1 2 3)) 3) (= (length (list x freq x)) 3) (= (length x) 1)
                  (= (length (lf-saw (list 1 2))) 2) (= (length (channels #(1 2 3 4))) 4)
                  (> pi 3))
                 (:else
                  nil (= 1 2) (/= 1 1) (/= 1 2 1) (< 1 1) (< 1 3 2) (<= 2 1) (> 1 1) (>= 1 2)
                  (eq :a :b) (eql 1 2) (eq :a nil) (not t) (not :a) (and t nil) (and nil t) (or) (or nil nil)
                  (= (* 3 0.1d0) 3/10) (and nil (> x 1))))
          do (dolist (condition conditions)
               (is equal want (chosen condition) "~S" condition))))
  ;; Variables bound to known forms; the value they emit is unchanged.
  (dolist (form '((let ((k 3)) (if (> k 2) 1 (no-such-ugen)))
                  (let* ((k 3) (j (* k 2)) (big (> j 5))) (if big 1 (no-such-ugen)))
                  (let ((mode :x4)) (case mode (:plain (no-such-ugen)) (:x4 1)))
                  (let* ((a :x4) (b a)) (if (eq b :x4) 1 (no-such-ugen)))
                  (let ((on nil)) (if on (no-such-ugen) 1))
                  (let ((key (or nil 4))) (ecase key (4 1)))
                  (let ((half (floor 7 2))) (ecase half (3 1)))
                  (let ((odd (= (mod 7 2) 1))) (when odd 1))
                  (let ((mode (if (> 3 2) :a :b))) (ecase mode (:a 1)))
                  (let ((n (length (list x x)))) (ecase n (2 1)))
                  (let ((a #(1 2 3))) (ecase (length a) (3 1)))))
    (is equal '(1d0) (output-constant (form-ir form)) "~S" form)
    (false (ir-ops (form-ir form) :if) "~S" form))
  (is equal (form-ir '(* x (+ 1 2))) (form-ir '(let ((k (+ 1 2))) (if (= k 3) (* x k) 0))))
  ;; The current length of an array input is not known, its maximum is; that of
  ;; an :EXPAND NIL input is the call's, and an input that expands is 1 wide.
  (with-scratch-ugens (cw cw-one cw-array cw-state)
    (eval '(nami:defugen cw ((x :expand nil)) (if (= (length x) 4) (chan x 3) (chan x 0))))
    (dolist (width '(1 4))
      (is equal `((0 :arg 0 ,width) ,@(when (= width 4) '((1 :chan 0 3)))) (ugen-nodes 'cw width)))
    (eval '(nami:defugen cw-one (x) (if (= (length x) 1) x (no-such-ugen))))
    (true (nami::find-ugen 'cw-one))
    (eval '(nami:defugen cw-array ((a :type (array :max 8)))
            (if (= (length (channels a)) 8) (aref a 0) (no-such-ugen))))
    (true (nami::find-ugen 'cw-array))
    (eval '(nami:defugen cw-state (x) (state (s #(0 0 0))) (setf (aref s 0) x)
            (if (= (length s) 3) (aref s 0) (no-such-ugen))))
    (true (nami::find-ugen 'cw-state))
    (true (search "(LENGTH A)" (ugen-error '(nami:defugen cw-array ((a :type (array :max 8)))
                                             (if (= (length a) 8) 1 2)))))))

(define-test if-condition-scope
  ;; An inner binding hides an outer one, known or not, and only inside its
  ;; form; a LET value sees the outer names, a LET* value the earlier ones.
  (dolist (form '((let ((k 1)) (if (= k 1) 1 9))
                  (let ((k 1)) (let ((k 2)) (if (= k 2) 1 9)))
                  (let ((x 1)) (if (= x 1) 1 9))
                  (let ((k x)) (let ((k 1)) (if (= k 1) 1 9)))
                  (let ((pi 1)) (if (= pi 1) 1 9))
                  ;; LET's J is the outer K.
                  (let ((k 1)) (let ((k x) (j k)) (if (= j 1) 1 9)))
                  ;; The outer K again after the inner form.
                  (let ((k 1)) (let ((l (let ((k x)) k))) (if (= k 1) 1 9)))))
    (is equal '(1d0) (output-constant (form-ir form)) "~S" form))
  (dolist (form '((let ((k 1)) (let ((k x)) (if (= k 1) 1 9)))
                  (let ((k 1)) (fb (k) (if (= k 1) 1 9)))
                  (let ((k 1)) (local-feedback (k :delay 4) (if (= k 1) 1 9)))
                  (let ((i 1)) (loop for i below 4 sum (if (= i 1) 1 9)))
                  (let ((k x)) (let ((k k)) (if (= k 1) 1 9)))
                  (let ((k 1)) (let ((k x) (j k)) (if (= k j) 1 9)))
                  ;; LET*'s J is the inner K.
                  (let ((k 1)) (let* ((k x) (j k)) (if (= j 1) 1 9)))))
    (let ((message (form-error form)))
      (true (and message (search "SELECT" message)) "~S: ~A" form message)))
  ;; SETF can set only state, never a LET variable, so none stops being known.
  (with-scratch-ugens (bad-ugen)
    (true (search "not a state variable"
                  (ugen-error '(nami:defugen bad-ugen (x) (state (s 0)) (let ((k 1)) (setf k 2) (if (= k 1) x s))))))
    ;; A LET of a state variable is not known.
    (true (search "SELECT" (ugen-error '(nami:defugen bad-ugen (x) (state (s 0)) (let ((k s)) (if (= k 0) x 1))))))))

(define-test if-runtime-condition
  (flet ((check (message &rest parts)
           (dolist (part (cons "SELECT" parts))
             (true (and message (search part message)) "~S not in ~A" part message))))
    ;; The whole condition, what it depends on, and SELECT.
    (check (form-error '(if (> freq 200) 1 2)) "IF" "(> FREQ 200)" "depends on FREQ")
    (check (form-error '(if x 1 2)) "The condition X of IF")
    (check (form-error '(when (and (> 2 1) (< (+ 1 x) 2)) 1)) "WHEN" "(AND (> 2 1) (< (+ 1 X) 2))" "depends on X")
    (check (form-error '(unless (> 1 (%input 0)) 1)) "UNLESS" "(> 1 (%INPUT 0))" "depends on (%INPUT 0)")
    (check (form-error '(cond ((> 1 2) 1) ((> x 0) 2))) "COND" "(> X 0)" "depends on X")
    (check (form-error '(case x (1 2) (t 3))) "The key X of CASE" "SELECT-NTH")
    (check (form-error '(ecase (floor x) (1 2))) "The key (FLOOR X) of ECASE" "depends on X" "SELECT-NTH")
    (check (form-error '(if (> (sample-rate) 50000) 1 2)) "(> (SAMPLE-RATE) 50000)" "depends on (SAMPLE-RATE)")
    ;; Computed as the synth runs, though its arguments are literals.
    (check (form-error '(if (> (sqrt 4) 1) 1 2)) "depends on (SQRT 4)")
    (check (form-error '(let ((f (* 2 freq))) (if (> f 200) 1 2))) "(> F 200)" "depends on F")
    (with-scratch-ugens (bad-ugen)
      (check (ugen-error '(nami:defugen bad-ugen (in) (if (> in 0) 1 2))) "(> IN 0)" "depends on IN")
      (check (ugen-error '(nami:defugen bad-ugen (in) (state (s 0)) (setf s in) (if (> s 0) 1 2)))
             "(> S 0)" "depends on S")
      (false (nami::find-ugen 'bad-ugen)))))

(define-test if-number-condition
  ;; 0 is true in Lisp and false in SELECT: neither.
  (loop for (form . parts) in '(((if 0 1 2) "The condition 0 of IF" "(/= 0 0)")
                                ((if 1 1 2) "The condition 1 of IF" "(/= 1 0)")
                                ((when (length x) 1) "(/= (LENGTH X) 0)")
                                ((unless (+ 1 2) 1) "(/= (+ 1 2) 0)")
                                ((cond (0.5d0 1)) "(/= 0.5d0 0)")
                                ((if (or nil 4) 1 2) "(/= (OR NIL 4) 0)")
                                ((if (not 0) 1 2) "The argument 0 of NOT" "(/= 0 0)")
                                ;; AND and OR test every argument but the last.
                                ((if (and 1 :a) 1 2) "The argument 1 of AND" "(/= 1 0)")
                                ((if (and t (length x) nil) 1 2) "The argument (LENGTH X) of AND" "(/= (LENGTH X) 0)")
                                ((case (or 3 4) (3 1)) "The argument 3 of OR" "(/= 3 0)")
                                ((if (or (and t 8) t) 1 2) "The argument (AND T 8) of OR" "(/= (AND T 8) 0)"))
        for message = (form-error form)
        do (dolist (part (cons "number" parts))
             (true (and message (search part message)) "~S: ~S not in ~A" form part message))))

(define-test if-condition-errors
  (loop for (form . parts)
          in '(((if (> :a 1) 1 2) "> takes numbers" ":A")
               ((if (= (+ 1 nil) 1) 1 2) "+ takes numbers" "NIL")
               ((if (= (/ 1 (- 2 2)) 1) 1 2) "Division by zero in (/ 1 (- 2 2))")
               ((if (= (/ 0) 1) 1 2) "Division by zero in (/ 0)")
               ((if (= (mod 3 0) 1) 1 2) "MOD by zero in (MOD 3 0)")
               ((if (= (rem 3 0) 1) 1 2) "REM by zero in (REM 3 0)")
               ((if (= (floor 3 0) 1) 1 2) "FLOOR by zero in (FLOOR 3 0)")
               ((if (evenp 2) 1 2) "Unknown operator EVENP" "FLOOR")
               ((if (> no-such-name 2) 1 2) "NO-SUCH-NAME is not bound")
               ((if (eq :a) 1 2) "EQ takes 2 arguments, got 1")
               ((if (= (floor 1 2 3) 0) 1 2) "FLOOR takes 1 or 2 arguments, got 3")
               ((if (<) 1 2) "< takes at least 1 argument, got 0")
               ((if (= (length 3) 0) 1 2) "LENGTH takes an array")
               ;; Literals of other kinds.
               ((if (= "a" 1) 1 2) "The literal \"a\" cannot be used in a condition")
               ((if (= #c(1 2) 1) 1 2) "The literal #C(1 2) cannot be used in a condition")
               ((if #(1 2) 1 2) "The literal #(1 2) cannot be used in a condition")
               ((if (eq 'a :a) 1 2) "(QUOTE A)" "use a keyword, as in :A")
               ((if (eq 'nil nil) 1 2) "(QUOTE NIL)" "without the quote, as NIL")
               ((if (eq 't t) 1 2) "(QUOTE T)" "without the quote, as T")
               ((if (eq ':a :a) 1 2) "(QUOTE :A)" "without the quote, as :A")
               ((if (eq '(1) :a) 1 2) "The literal (QUOTE (1)) cannot be used in a condition")
               ;; Malformed forms.
               ((if t) "IF takes a condition and 1 or 2 forms")
               ((if t 1 2 3) "IF takes a condition and 1 or 2 forms")
               ((when) "WHEN takes a condition")
               ((cond 1) "clause" "COND")
               ((cond (nil 1) ()) "clause" "COND")
               ((case) "CASE takes a key")
               ((case 1 2) "clause" "CASE")
               ((case 1 (t 1) (1 2)) "last")
               ((case 1 (otherwise 1) (1 2)) "last")
               ((case 1 (one 1)) "ONE" "keyword")
               ((ecase 1 (otherwise 1)) "OTHERWISE")
               ;; A variable with no signal value.
               ((let ((m :x4)) (* 2 m)) "M" ":X4" "not a signal")
               ((let ((m (floor 7 2))) (* 2 m)) "M" "(FLOOR 7 2)" "FLOOR takes 1 argument"))
        for message = (form-error form)
        do (dolist (part parts)
             (true (and message (search part message)) "~S: ~S not in ~A" form part message)))
  ;; An error in the branch not taken is not reported; one in a LET value is,
  ;; as before, and so is one in a value only a condition reads.
  (false (form-error '(if t 1 (+ (undefined-thing) :a))))
  (true (form-error '(let ((k (undefined-thing 1))) 1)))
  (true (search "Division by zero in (/ 4 (- 1 1))"
                (or (form-error '(let ((k (/ 4 (- 1 1)))) (if (> k 1) 1 2))) "")))
  ;; There it is computed as the synth runs, so it is no error by itself.
  (false (form-error '(let ((k (/ 4 (- 1 1)))) k))))

(define-test if-no-value
  (loop for (form . parts)
          in '(((* 2 (when (> 1 2) 3)) "(WHEN (> 1 2) 3)" "no value")
               ((* 2 (if nil 3)) "(IF NIL 3)" "no value")
               ((* 2 (unless t 3)) "no value")
               ((* 2 (cond (nil 3) ((> 1 2) 4))) "no value")
               ((* 2 (cond (t))) "no value")
               ((* 2 (case 3 (1 3) (2 4))) "no value")
               ((* 2 (case 3 (3))) "no value")
               ((let ((k (when nil 1))) 2) "no value")
               ((let ((k 1)) (when nil k)) "no value")
               ((if t (when nil 1)) "(WHEN NIL 1)" "no value")
               ((ecase 3 (1 3) ((2 :b) 4)) "ECASE" "3" "1, 2, :B")
               ((ecase :c (:a 1) ((nil) 2)) ":C" ":A, NIL"))
        for message = (form-error form)
        do (dolist (part parts)
             (true (and message (search part message)) "~S: ~S not in ~A" form part message)))
  (with-scratch-ugens (bad-ugen)
    (true (search "no value" (ugen-error '(nami:defugen bad-ugen (x) x (when nil x)))))
    ;; An ECASE without a match is an error in a statement too.
    (true (search "matches none" (ugen-error '(nami:defugen bad-ugen (x) (ecase 3 (1 x)) x))))))

(define-test if-width-errors-wait-for-the-call
  ;; At definition an :EXPAND NIL input is one channel wide: a choice that only
  ;; that width fails is left to the calls, as a CHAN past the end is.
  (with-scratch-ugens (we-ecase we-when we-divide we-let we-value bad-ugen)
    (eval '(nami:defugen we-ecase ((x :expand nil)) (ecase (length x) (2 (chan x 1)) (4 (chan x 3)))))
    (eval '(nami:defugen we-when ((x :expand nil)) (* 2 (when (> (length x) 1) (chan x 1)))))
    (eval '(nami:defugen we-divide ((x :expand nil)) (if (= (/ 6 (- (length x) 1)) 2) (chan x 3) (chan x 1))))
    (eval '(nami:defugen we-let ((x :expand nil)) (let ((n (- (length x) 1))) (ecase n (3 (chan x 3)) (1 (chan x 1))))))
    (is equal '((0 :arg 0 4) (1 :chan 0 3)) (ugen-nodes 'we-ecase 4))
    (is equal '((0 :arg 0 2) (1 :chan 0 1)) (ugen-nodes 'we-ecase 2))
    (is equal '((0 :arg 0 4) (1 :chan 0 3)) (ugen-nodes 'we-divide 4))
    (is equal '(:chan 0 3) (rest (first (last (ugen-nodes 'we-let 4)))))
    (dolist (call '((we-ecase (list 1 2 3)) (we-when 1) (we-divide 1) (we-let (list 1 2 3))))
      (let ((message (form-error call)))
        (true (and message (search (symbol-name (first call)) message)) "~S: ~A" call message)))
    ;; So is one from the width of the value chosen, itself of any kind.
    (eval '(nami:defugen we-value ((x :expand nil)) (chan (if (= (length x) 1) 5 (list 1 2)) 1)))
    (is equal '(2d0) (output-constant (form-ir '(we-value (list 8 9)))))
    (true (search "WE-VALUE" (form-error '(we-value 1))))
    (eval '(nami:defugen we-value ((x :expand nil))
            (let ((v (case (length x) (1 (list 5 (list 6 7))) (t (list 1 2 3))))) (chan v 2))))
    (is equal '(3d0) (output-constant (form-ir '(we-value (list 8 9)))))
    ;; Any other error is one at definition.
    (true (search "matches none" (ugen-error '(nami:defugen bad-ugen ((x :expand nil)) (ecase 3 (4 x))))))
    (true (search "UNDEFINED-THING"
                  (ugen-error '(nami:defugen bad-ugen ((x :expand nil))
                                (+ (ecase (length x) (2 (chan x 1))) undefined-thing)))))))

;; Arrays and other values that a width chooses.
(define-test if-arrays-chosen-by-width
  ;; Each compiles at its definition, one channel wide, though only a wider
  ;; call has the array it needs, and works at two widths.
  (with-scratch-ugens (aw-if aw-ecase aw-channels aw-across aw-feedback aw-in aw-input aw-count aw-collect aw-pick aw-user)
    (with-scratch-synthdef-cache (cache)
      (flet ((value (form)
               (define-internal 'aw-synth `(out 0 ,form))
               (first (render-mono 'aw-synth 128)))
             (no-match (form) (search "matches none" (or (form-error form) ""))))
        (eval '(nami:defugen aw-if ((x :expand nil))
                (let ((a (if (= (length x) 1) #(1) (if (= (length x) 2) #(1 2) #(1 2 3)))))
                  (ecase (length a) (2 (chan x 1)) (3 (chan x 2))))))
        (is = 6d0 (value '(aw-if (list 5 6))))
        (is = 7d0 (value '(aw-if (list 5 6 7))))
        (true (no-match '(aw-if 5)))
        (eval '(nami:defugen aw-ecase ((x :expand nil))
                (let ((a (ecase (length x) (2 #(1 2)) (4 #(3 4 5 6))))) (* (chan x 0) (aref a 0)))))
        (is = 7d0 (value '(aw-ecase (list 7 8))))
        (is = 21d0 (value '(aw-ecase (list 7 8 9 10))))
        (true (no-match '(aw-ecase (list 1 2 3))))
        (true (no-match '(aw-ecase 1)))
        (eval '(nami:defugen aw-channels ((x :expand nil))
                (chan (channels (ecase (length x) (2 #(1 2)) (4 #(3 4 5 6)))) 1)))
        (is = 2d0 (value '(aw-channels (list 8 9))))
        (is = 4d0 (value '(aw-channels (list 6 7 8 9))))
        (true (no-match '(aw-channels (list 7 8 9))))
        (eval '(nami:defugen aw-across ((x :expand nil))
                (let ((a (ecase (length x) (2 #(1 2)) (4 #(3 4 5 6))))) (loop for v across a maximize v))))
        (is = 2d0 (value '(aw-across (list 8 9))))
        (is = 6d0 (value '(aw-across (list 6 7 8 9))))
        (true (no-match '(aw-across (list 7 8 9))))
        ;; In a feedback form, whose body is tried on a copy first.
        (eval '(nami:defugen aw-feedback ((x :expand nil))
                (let ((a (ecase (length x) (2 #(1 2)) (4 #(3 4 5 6))))) (fb (y) (+ (* 0 y) (aref a 1))))))
        (is = 2d0 (value '(aw-feedback (list 8 9))))
        (is = 4d0 (value '(aw-feedback (list 6 7 8 9))))
        ;; Given to an array input, also one too long for it at one channel.
        (eval '(nami:defugen aw-in ((a :type (array :max 4))) (aref a 0)))
        (eval '(nami:defugen aw-input ((x :expand nil))
                (+ (aw-in (ecase (length x) (2 #(1 2)) (4 #(3 4 5 6)))) (aw-in (if (= (length x) 1) #(1 2 3 4 5) #(7))))))
        (is = 8d0 (value '(aw-input (list 8 9))))
        (is = 10d0 (value '(aw-input (list 6 7 8 9))))
        (true (no-match '(aw-input (list 7 8 9))))
        ;; A LOOP whose count, or source, a width chooses.
        (eval '(nami:defugen aw-count ((x :expand nil))
                (let* ((n (if (= (length x) 1) 1 3)) (a (loop for i below n collect (* 2 i))))
                  (ecase (length a) (3 (chan (channels a) 2))))))
        (is = 4d0 (value '(aw-count (list 8 9))))
        (true (no-match '(aw-count 1)))
        (eval '(nami:defugen aw-count ((x :expand nil))
                (let ((a (loop for i below (if (= (length x) 1) 1 3) collect (* 2 i))))
                  (ecase (length a) (3 (chan (channels a) 2))))))
        (is = 4d0 (value '(aw-count (list 8 9))))
        (eval '(nami:defugen aw-collect ((x :expand nil))
                (let ((a (loop for v across (ecase (length x) (2 #(1 2))) collect 5)))
                  (ecase (length a) (2 (chan x 1))))))
        (is = 9d0 (value '(aw-collect (list 8 9))))
        ;; Through another ugen's choice.
        (eval '(nami:defugen aw-pick ((x :expand nil)) (if (= (length x) 1) 5 (list 1 2))))
        (eval '(nami:defugen aw-user ((x :expand nil)) (chan (aw-pick x) 1)))
        (is = 2d0 (value '(aw-user (list 8 9))))
        (true (search "out of range" (form-error '(aw-user 1))))))))

(define-test if-width-errors-of-others-stay
  ;; An error that no width-chosen value has a part in is one at definition,
  ;; though the same node is also chosen by width, or is in the same form.
  (with-scratch-ugens (bad-ugen two gain-two four some-long)
    (eval '(nami:defugen four ((a :type (array :max 4))) (aref a 0)))
    (eval '(nami:defugen two ((x :expand nil :width 2)) (chan x 1)))
    (eval '(nami:defugen gain-two (g (x :expand nil :width 2)) (* g (chan x 1))))
    (dolist (body '((+ (if (= (length x) 1) y 0) (chan y 3))
                    (let ((v (if (= (length x) 1) y 0))) (+ v (chan y 3)))
                    (let ((v (if (= (length x) 1) y 0))) (chan y 3))
                    (progn-1 (if (= (length x) 1) y 0) (chan y 3))
                    (+ (fb (z) (+ (* 1/2 z) (if (= (length x) 1) (* y 3) 0))) (chan (* y 7) 3))
                    (+ (if (= (length x) 1) y 0) (two y))
                    (gain-two (if (= (length x) 1) y 0) y)))
      (let ((message (ugen-error `(nami:defugen bad-ugen ((x :expand nil) y)
                                   ,@(if (eq (first body) 'progn-1) (rest body) (list body))))))
        (true message "~S" body)))
    ;; A LOOP's DO is compiled twice, first on a copy of the graph whose
    ;; nodes are numbered otherwise: what waits there marks no node here.
    (true (search "index 3 is out of range"
                  (or (ugen-error '(nami:defugen bad-ugen ((x :expand nil) (y :range (0 4)))
                                    (state (s 0) (r 0))
                                    (loop for i below (i64 y) :max 4
                                          do (setf s (+ (* y 7) (chan x 1)) r (+ r 1)))
                                    (+ s (chan (* y 7) 3))))
                      "")))
    ;; A signal is no array at any width, though this one is a wider call's.
    (dolist (body '((aref (chan x 1) 0) (loop for v across (chan x 1) sum v) (four (chan x 1))
                    (channels (chan x 1)) (aref (if t (chan x 1)) 0)
                    (aref (f64 (ecase (length x) (2 7))) 0) (aref (* 2 (ecase (length x) (2 7))) 0)
                    (aref (chan (ecase (length x) (2 (list 1 2)) (4 (list 3 4))) 0) 0)
                    (aref (mix (ecase (length x) (2 (list 1 2)) (4 (list 3 4)))) 0)
                    (aref (aref (ecase (length x) (2 #(7))) 0) 0)))
      (let ((message (ugen-error `(nami:defugen bad-ugen ((x :expand nil)) ,body))))
        (true (and message (search "array" message)) "~S: ~A" body message)))
    ;; Always too long for the input, whatever the elements are.
    (dolist (body '((four (loop for v across #(1 2 3 4 5) collect (* v (chan x 0))))
                    (four (loop for v across #(1 2 3 4 5) collect (* v (if (= (length x) 1) 1 2))))
                    (let ((a (loop for i below 5 collect (if (= (length x) 1) i 2)))) (four a))
                    (four (loop for v across (loop for i below 5 collect (if (= (length x) 1) i 2)) collect v))
                    (four (loop for i below (* (chan x 0) (if (= (length x) 1) 5 1)) :max 5 collect 1))))
      (let ((message (ugen-error `(nami:defugen bad-ugen ((x :expand nil)) ,body))))
        (true (and message (search "at most 4 elements" message)) "~S: ~A" body message)))
    ;; Its length chosen by the width, it waits.
    (dolist (body '((four (loop for v across (if (= (length x) 1) #(1 2 3 4 5) #(1)) collect v))
                    (four (loop for i below (if (= (length x) 1) 5 2) collect i))
                    (let ((a (if (= (length x) 1) #(1 2 3 4 5) #(1)))) (four a))
                    ;; A count computed from the width, named or not.
                    (four (loop for i below (- 6 (length x)) collect 1))
                    (four (loop for i from (length x) to 5 collect i))
                    (let ((n (- 6 (length x)))) (four (loop for i below n collect (* i (chan x 0)))))
                    (four (loop for v across (loop for i below (- 6 (length x)) collect 1) collect v))
                    ;; Not known to a condition, but chosen by one.
                    (four (loop for i below (select (> (chan x 0) 0) (if (= (length x) 1) 5 1) 1) collect i))))
      (false (ugen-error `(nami:defugen some-long ((x :expand nil)) ,body)) "~S" body)
      (true (search "at most 4 elements" (or (form-error '(some-long 1)) "")) "~S" body)
      (false (form-error '(some-long (list 1 2 3))) "~S" body))
    ;; The same with the value chosen by the width itself waits.
    (false (ugen-error '(nami:defugen bad-ugen ((x :expand nil) y) (two (if (= (length x) 1) y (list y y))))))))

(define-test if-value-keeps-its-type
  ;; A value that an ECASE without a clause for one channel chooses may be of
  ;; any type, so at definition nothing is concluded from it: each of these
  ;; compiles there, and is right at two widths.
  (with-scratch-ugens (vt)
    (with-scratch-synthdef-cache (cache)
      (loop for (body at-2 at-4)
              in '(((+ (u8 y) (loop for i below 3 sum (* i (ecase (length x) (2 1/2) (4 1/4))))) 11.5 10.75)
                   ((+ (u8 y) (loop for i below 3 sum (* i (ecase (length x) (2 (chan x 1)) (4 (chan x 3)))))) 19 28)
                   ((+ (u8 y) (loop for i below 3 maximize (* i (ecase (length x) (2 1/2) (4 1/4))))) 11 10.5)
                   ((+ (u8 y) (aref (loop for i below 3 collect (* i (ecase (length x) (2 1/2) (4 1/4)))) 1))
                    10.5 10.25)
                   ((+ (u8 y) (aref (loop for i below 3 collect (* i (ecase (length x) (2 1/2) (4 1/4)))) (i32 1)))
                    10.5 10.25)
                   ((+ (u8 y) (loop for i below y :max 3 sum (* i (ecase (length x) (2 1/2) (4 1/4))))) 11.5 10.75)
                   ((+ (u8 y) (aref (loop for i below y :max 3 collect (* i (ecase (length x) (2 1/2) (4 1/4)))) 1))
                    10.5 10.25)
                   ((let ((k (ecase (length x) (2 1/2) (4 1/4)))) (+ (u8 y) (loop for i below 3 sum (* i k))))
                    11.5 10.75)
                   ((mix (list (+ (i32 y) (ecase (length x) (2 1/2) (4 1/4))) (u8 y))) 20.5 20.25)
                   ((let ((k (ecase (length x) (2 1/2) (4 1/4)))) (mix (list (+ (i32 y) k) (u8 y)))) 20.5 20.25)
                   ((select-nth 0 (* (i32 y) (ecase (length x) (2 1/2) (4 1/4))) (u8 y)) 5 2.5)
                   ((select (> y 0) (* (i32 y) (ecase (length x) (2 1/2) (4 1/4))) (u8 y)) 5 2.5)
                   ;; Integers too, where any number will do.
                   ((f64 (+ (i32 y) (ecase (length x) (2 1) (4 2)))) 11 12)
                   ((f64 (/ (i32 y) (ecase (length x) (2 2) (4 4)))) 5 2)
                   ((f64 (loop for i below (ecase (length x) (2 2) (4 4)) sum i)) 1 6))
            do (is eq nil (ugen-error `(nami:defugen vt ((x :expand nil) y) ,body)) "~S" body)
               (when (nami::find-ugen 'vt)
                 (loop for (want arg) in `((,at-2 (list 7 3)) (,at-4 (list 7 4 5 6)))
                       do (define-internal 'vt-synth `(out 0 (f64 (vt ,arg 10))))
                          (is = want (first (render-mono 'vt-synth 128)) "~S ~S" body arg))
                 (remhash "VT" nami::*ugens*))))))

(define-test if-integer-needs-its-type
  ;; Where an integer is required, such a value is an error at definition that
  ;; says what to write; written so, it is right at two widths.
  (with-scratch-ugens (it bad-ugen)
    (with-scratch-synthdef-cache (cache)
      (loop for (at-2 at-4 . body)              ; K: the value
              in '((6 7 (aref #(5 6 7) k))
                   (6 7 (let ((v k)) (aref #(5 6 7) v)))
                   (0 2 (f64 (logand (i32 y) k)))
                   (9 10 (f64 (logior k 8)))
                   (0 0 (f64 (mod (i32 y) k)))
                   (-2 -3 (f64 (lognot k)))
                   (20 40 (f64 (ash (i32 y) k)))
                   (1024 2048 (f64 (ash k (i32 y))))
                   (1 2 (f64 (wrap-bits k 8)))
                   (1 2 (state (s 0 :type i32)) (setf s k) (f64 s)))
            do (let ((message (ugen-error `(nami:defugen bad-ugen ((x :expand nil) y)
                                             ,@(subst '(ecase (length x) (2 1) (4 2)) 'k body)))))
                 (true (and message (search "add a clause for one channel, or convert it, as in (i32 (ecase ...))"
                                            message))
                       "~S: ~A" body message))
               (dolist (k '((i32 (ecase (length x) (2 1) (4 2)))
                            (ecase (length x) (1 (i32 1)) (2 (i32 1)) (4 (i32 2)))))
                 (is eq nil (ugen-error `(nami:defugen it ((x :expand nil) y) ,@(subst k 'k body))) "~S ~S" body k)
                 (when (nami::find-ugen 'it)
                   (loop for (want arg) in `((,at-2 (list 7 3)) (,at-4 (list 7 4 5 6)))
                         do (define-internal 'it-synth `(out 0 (it ,arg 10)))
                            (is = want (first (render-mono 'it-synth 128)) "~S ~S ~S" body k arg))
                   (remhash "IT" nami::*ugens*))))
      ;; WRAP-BITS's count is a literal, so only the clause helps.
      (dolist (body '((f64 (wrap-bits (i32 y) (ecase (length x) (2 2) (4 4))))
                      (let ((n (ecase (length x) (2 2) (4 4)))) (f64 (wrap-bits (i32 y) n)))))
        (let ((message (ugen-error `(nami:defugen bad-ugen ((x :expand nil) y) ,body))))
          (true (search "add a clause for one channel." (or message "")) "~S: ~A" body message)
          (false (search "convert it" (or message "")) "~S: ~A" body message)))
      (is eq nil (ugen-error '(nami:defugen it ((x :expand nil) y)
                               (f64 (wrap-bits (i32 y) (ecase (length x) (1 1) (2 2) (4 4)))))))
      (loop for (want arg) in '((-2 (list 7 3)) (-6 (list 7 4 5 6)))
            do (define-internal 'it-synth `(out 0 (it ,arg 10)))
               (is = want (first (render-mono 'it-synth 128)) "~S" arg))
      ;; Errors at every width are errors at definition.
      (loop for (part . body)
              in '(("must be a literal integer" (f64 (wrap-bits (i32 y) (+ 1 (ecase (length x) (2 1) (4 2))))))
                   ("is f64, not i32" (state (s 0 :type i32)) (setf s (+ 1 (ecase (length x) (2 1) (4 2)))) (f64 s))
                   ("LOGAND takes integers" (logand (sin y) (ecase (length x) (2 1)))))
            do (let ((message (ugen-error `(nami:defugen bad-ugen ((x :expand nil) y) ,@body))))
                 (true (and message (search part message)) "~S: ~A" body message))))))

(define-test if-single-float-warning
  ;; A single float in a condition counts as the double the compiler would
  ;; emit, 0.1d0 and not the single's own value, and warns, once.
  (flet ((warned (form)
           (let ((values '()))
             (handler-bind ((nami:single-float-literal
                              (lambda (w)
                                (setf values (append values (nami::single-float-literal-values w)))
                                (muffle-warning w))))
               (values (form-ir form) values)))))
    (loop for (form want) in '(((if (= 0.1f0 0.1d0) 1 2) (0.1f0))
                               ((let ((k 0.5f0)) (if (= k 1/2) 1 2)) (0.5f0))
                               ((let ((k (floor 7.5f0 2))) (if (= k 3) 1 2)) (7.5f0))
                               ((case 1/4 (0.25f0 1) (t 2)) (0.25f0))
                               ((if t 1 0.75f0) ()))
          do (multiple-value-bind (ir values) (warned form)
               (is equal want values "~S" form)
               (is equal '(1d0) (output-constant ir) "~S" form)))))

(define-test if-statements
  ;; Review Focus 5. A SETF in the branch not taken does not happen, and a form
  ;; that chooses nothing between two statements changes neither the state nor
  ;; the value of the body.
  (with-scratch-ugens (st-plain st-if bad-ugen)
    (with-scratch-synthdef-cache (cache)
      (eval '(nami:defugen st-plain (step)
              (state (a 0) (b 0))
              (setf a (+ a step))
              (setf b (- b step))
              (+ a (* 100 b))))
      (let ((plain (ugen-nodes 'st-plain 1)))
        (define-internal 'st-plain-synth '(out 0 (st-plain 1)))
        (dolist (body '(;; Taken, in every form, with and without a LET.
                        ((if t (setf a (+ a step)) (setf a 1000))
                         (when nil (setf a 1000))
                         (cond (nil (setf a 1000)) (t (setf b (- b step))))
                         (+ a (* 100 b)))
                        ((when t (setf a (+ a step)) (unless nil (setf b (- b step))))
                         (unless t (setf a 1000) (setf b 1000))
                         (case 1 (2 (setf a 1000)))
                         (if nil (setf b 1000))
                         (let ((on nil)) (when on (setf a 1000)))
                         (+ a (* 100 b)))
                        ((case :go (:stop (setf a 1000))
                           (:go (let ((k step)) (setf a (+ a k)))
                            (ecase 2 (1 (setf b 1000)) (2 (setf b (- b step))))
                            (when nil a)
                            (+ a (* 100 b)))))))
          (eval `(nami:defugen st-if (step) (state (a 0) (b 0)) ,@body))
          (is equal plain (ugen-nodes 'st-if 1) "~S" body)
          (define-internal 'st-if-synth '(out 0 (st-if 1)))
          (is equal (render-mono 'st-plain-synth 128) (render-mono 'st-if-synth 128) "~S" body)))
      ;; In a LOOP's DO.
      (eval '(nami:defugen st-if (step) (state (a 0))
              (loop for i below 4 do (when t (setf a (+ a step))) (when nil (setf a 1000)))
              a))
      (define-internal 'st-if-synth '(out 0 (st-if 1)))
      (is equal '(4d0 8d0 12d0) (subseq (render-mono 'st-if-synth 128) 0 3))
      ;; As an argument a conditional is no statement.
      (true (search "SETF is only valid"
                    (ugen-error '(nami:defugen bad-ugen (x) (state (a 0)) (+ x (if t (setf a 1) 2))))))
      (true (search "SETF is only valid"
                    (ugen-error '(nami:defugen bad-ugen (x) (state (a 0)) (let ((k (when t (setf a 1)))) k))))))))

(define-test loop-when-unchanged
  ;; LOOP's own WHEN tests every iteration as the synth runs, with a constant
  ;; and a run-time count; WHEN as a form in its body still chooses.
  (with-scratch-synthdef-cache (cache)
    (define-internal 'loop-when-1 '(out 0 (loop for i below 6 when (> i 2) sum (* 10 i))))
    (define-internal 'loop-when-2
        '(out 0 (loop for i below (i64 (+ 5 (sin 0))) :max 8 when (> i 2) sum (when t (* 10 i)))))
    (is equal '(120d0) (remove-duplicates (render-mono 'loop-when-1 128)))
    (is equal '(70d0) (remove-duplicates (render-mono 'loop-when-2 128))))
  ;; Its test is no condition of this kind: a known one is computed too, and
  ;; an iteration variable is no error.
  (true (ir-ops (form-ir '(loop for i below 4 when (> 2 1) sum (* x i))) :if))
  (true (ir-ops (form-ir '(loop for i below 4 when (> x i) sum i)) :if)))

;;; Propagation (Task 13): redefining a ugen rebuilds every synthdef that
;;; uses it, directly or through other ugens, all or nothing (spec,
;;; "Updating ugens and synthdefs while running"). Each test removes its
;;; ugens and synthdefs, so no later redefinition of these names sees them.

(defmacro with-propagation-scratch ((&key ugens synthdefs) &body body)
  `(unwind-protect (with-scratch-ugens ,ugens ,@body)
     (dolist (name ',synthdefs) (remhash name nami::*synthdefs*))))

(defun define-inner-outer ()
  "INNER, 0.5 x, and OUTER, which calls it: INNER(x) + 1."
  (eval '(nami:defugen inner ((x)) (* 0.5d0 x)))
  (eval '(nami:defugen outer ((x)) (+ (inner x) 1d0))))

(define-test width-checked-call-is-a-dependency
  ;; A call that waits for its ugen's calls to give it enough channels is
  ;; still a use of the ugen it calls: redefining that one reaches the
  ;; caller, the caller's callers and their synthdefs.
  (with-propagation-scratch (:ugens (wd-leaf wd-in wd-mid wd-atop wd-pick wd-picks)
                             :synthdefs (wd-synth wd-pick-synth))
    (with-scratch-synthdef-cache (cache)
      (flet ((uses (name) (nami::ugen-uses (nami::find-ugen name)))
             (value (name) (remove-duplicates (render-mono name 128))))
        (eval '(nami:defugen wd-in ((x :expand nil :width 4)) (* 10 (length x))))
        (eval '(nami:defugen wd-mid ((y :expand nil)) (wd-in y)))
        (eval '(nami:defugen wd-atop ((y :expand nil)) (+ 1 (wd-mid y))))
        (is equal '("WD-IN") (uses 'wd-mid))
        (is equal '("WD-IN" "WD-MID") (uses 'wd-atop))
        (define-internal 'wd-synth '(out 0 (wd-atop (list 1 2 3 4))))
        (is equal '(41d0) (value 'wd-synth))
        ;; A width the synthdef's call does not give: refused, nothing changed.
        (let ((e (handler-case
                     (progn (eval '(nami:defugen wd-in ((x :expand nil :width 3)) (* 5 (length x)))) nil)
                   (nami:ugen-propagation-error (e) e))))
          (true e "wd-in at :width 3 was accepted")
          (when e
            (is equal '((:synthdef wd-synth))
                (mapcar (lambda (f) (list (getf f :kind) (getf f :name)))
                        (nami:ugen-propagation-error-failures e)))
            (true (search ":width 3" (princ-to-string e)) "~A" e)))
        (is equal '(41d0) (value 'wd-synth))
        ;; A new body.
        (eval '(nami:defugen wd-in ((x :expand nil :width 4)) (* 77 (length x))))
        (is equal '(309d0) (value 'wd-synth))
        ;; The changed ugen calls one it did not before: its callers use that
        ;; one too, in whatever order they were compiled again.
        (eval '(nami:defugen wd-leaf (x) (* 2 x)))
        (eval '(nami:defugen wd-in ((x :expand nil :width 4)) (wd-leaf (length x))))
        (is equal '(9d0) (value 'wd-synth))
        (is equal '("WD-IN" "WD-LEAF" "WD-MID") (uses 'wd-atop))
        (eval '(nami:defugen wd-leaf (x) (* 3 x)))
        (is equal '(13d0) (value 'wd-synth))
        ;; The same for an input that declares no :width, too narrow for its
        ;; ugen's body.
        (eval '(nami:defugen wd-pick ((x :expand nil)) (chan x 2)))
        (eval '(nami:defugen wd-picks ((y :expand nil)) (wd-pick y)))
        (is equal '("WD-PICK") (uses 'wd-picks))
        (define-internal 'wd-pick-synth '(out 0 (wd-picks (list 1 2 3))))
        (is equal '(3d0) (value 'wd-pick-synth))
        (eval '(nami:defugen wd-pick ((x :expand nil)) (* 100 (chan x 1))))
        (is equal '(200d0) (value 'wd-pick-synth))))))

(define-test dropped-indirect-dependency
  ;; The changed ugen no longer calls one it called: its callers, and theirs,
  ;; no longer use that one, in whatever order they are compiled again (DD-ATOP
  ;; before DD-MID), and under :explicit before they are compiled again.
  (dolist (mode '(:auto :explicit))
    (with-propagation-scratch (:ugens (dd-leaf dd-in dd-mid dd-atop) :synthdefs (dd-synth))
      (with-scratch-synthdef-cache (cache)
        (let ((nami:*profile-overrides* (list :propagate mode)))
          (flet ((uses (name) (nami::ugen-uses (nami::find-ugen name))))
            (eval '(nami:defugen dd-leaf (x) (* 2 x)))
            (eval '(nami:defugen dd-in ((x :expand nil :width 4)) (dd-leaf (length x))))
            (eval '(nami:defugen dd-mid ((y :expand nil)) (dd-in y)))
            (eval '(nami:defugen dd-atop ((y :expand nil)) (+ 1 (dd-mid y))))
            (is equal '("DD-IN" "DD-LEAF" "DD-MID") (uses 'dd-atop))
            (define-internal 'dd-synth '(out 0 (dd-atop (list 1 2 3 4))))
            (eval '(nami:defugen dd-in ((x :expand nil :width 4)) (* 5 (length x))))
            (is equal '("DD-IN" "DD-MID") (uses 'dd-atop) "~S" mode)
            (is equal '("DD-IN") (uses 'dd-mid) "~S" mode)
            ;; So DD-LEAF may call DD-ATOP: no ugen would call itself.
            (finish (eval '(nami:defugen dd-leaf ((x :expand nil)) (dd-atop x))))
            (is equal '("DD-ATOP" "DD-IN" "DD-MID") (uses 'dd-leaf) "~S" mode)))))))

(define-test width-dependent-call-is-a-dependency
  ;; WC-MID calls WC-IN only where its input is four channels wide, not at its
  ;; definition's width: redefining WC-IN still reaches the synthdefs and ugens
  ;; that call WC-MID so, in whatever order they are compiled again (WC-ATOP
  ;; before WC-MID, WC-Z after), and the report names WC-MID's calls.
  (dolist (mode '(:auto :explicit))
    (with-propagation-scratch (:ugens (wc-in wc-mid wc-atop wc-z)
                               :synthdefs (wc-synth wc-atop-synth wc-z-synth wc-narrow))
      (with-scratch-synthdef-cache (cache)
        (let ((nami:*profile-overrides* (list :propagate mode))
              (synths '(wc-synth wc-atop-synth wc-z-synth)))
          (flet ((uses (name) (nami::ugen-uses (nami::find-ugen name)))
                 (values-now ()
                   (loop for s in synths append (remove-duplicates (render-mono s 128))))
                 (redefine (form)
                   (eval form)
                   (when (eq mode :explicit) (nami:propagate-ugen (second form)))))
            (eval '(nami:defugen wc-in (x) (* 2 x)))
            (eval '(nami:defugen wc-mid ((x :expand nil))
                    (if (= (length x) 4) (wc-in (chan x 3)) (chan x 0))))
            (is equal '() (uses 'wc-mid))
            (eval '(nami:defugen wc-atop (y) (+ 1 (wc-mid (list y y y y)))))
            (eval '(nami:defugen wc-z (y) (+ 2 (wc-mid (list y y y y)))))
            (is equal '("WC-IN") (uses 'wc-mid))
            (is equal '("WC-IN" "WC-MID") (uses 'wc-atop))
            (define-internal 'wc-synth '(out 0 (wc-mid (list 1 2 3 4))))
            (define-internal 'wc-atop-synth '(out 0 (wc-atop 10)))
            (define-internal 'wc-z-synth '(out 0 (wc-z 10)))
            (define-internal 'wc-narrow '(out 0 (wc-mid 7)))
            (is equal '(8d0 21d0 22d0) (values-now) "~S" mode)
            (let ((hashes (mapcar (lambda (s) (nami:synthdef-hash s 64)) synths))
                  (narrow (nami:synthdef-hash 'wc-narrow 64)))
              (redefine '(nami:defugen wc-in (x) (* 3 x)))
              (is equal '(12d0 31d0 32d0) (values-now) "~S" mode)
              (loop for s in synths for h in hashes do (isnt string= h (nami:synthdef-hash s 64)))
              ;; WC-NARROW's call does not reach WC-IN.
              (is string= narrow (nami:synthdef-hash 'wc-narrow 64)))
            ;; Compiled again, and still known to be used.
            (is equal '("WC-IN") (uses 'wc-mid))
            (redefine '(nami:defugen wc-in (x) (* 5 x)))
            (is equal '(20d0 51d0 52d0) (values-now) "~S" mode)
            ;; A change that breaks the call: refused, naming it.
            (let ((e (handler-case (progn (redefine '(nami:defugen wc-in (x y) (* x y))) nil)
                       (nami:ugen-propagation-error (e) e))))
              (true e)
              (when e
                (let ((failure (find 'wc-synth (nami:ugen-propagation-error-failures e)
                                     :key (lambda (f) (getf f :name)))))
                  (is equal '((wc-mid (list 1 2 3 4))) (getf failure :forms))
                  (true (search "WC-MID" (princ-to-string (getf failure :error)))))
                (is equal '(wc-atop wc-z)
                    (loop for f in (nami:ugen-propagation-error-failures e)
                          when (eq (getf f :kind) :ugen) collect (getf f :name)))))
            (is equal '(20d0 51d0 52d0) (values-now) "~S" mode)))))))

(define-test recursion-at-another-width
  ;; A ugen that calls itself, or one that calls it, only at a width its
  ;; definition does not compile: a compile error where that width is asked
  ;; for, not an endless compile.
  (with-scratch-ugens (rw-self rw-a rw-b rw-c rw-d)
    (eval '(nami:defugen rw-self ((x :expand nil)) (if (= (length x) 1) x (rw-self (chan x 0)))))
    (false (form-error '(rw-self 1)))
    (true (search "RW-SELF calls itself" (or (form-error '(rw-self (list 1 2))) "")))
    ;; Each calls the other at width 2 only: neither definition sees it.
    (eval '(nami:defugen rw-b ((x :expand nil)) x))
    (eval '(nami:defugen rw-a ((x :expand nil)) (if (= (length x) 2) (rw-b x) x)))
    (eval '(nami:defugen rw-b ((x :expand nil)) (if (= (length x) 2) (rw-a x) x)))
    (dolist (call '((rw-a (list 1 2)) (rw-b (list 1 2))))
      (let ((message (form-error call)))
        (true (and message (search "a ugen cannot be recursive" message)
                   (or (search "RW-A calls RW-B, which calls RW-A" message)
                       (search "RW-B calls RW-A, which calls RW-B" message)))
              "~S: ~A" call message)))
    ;; RW-D's definition reaches RW-C at a width where that calls RW-D.
    (eval '(nami:defugen rw-d (x) x))
    (eval '(nami:defugen rw-c ((x :expand nil)) (if (= (length x) 2) (rw-d (chan x 0)) (chan x 0))))
    (let ((message (ugen-error '(nami:defugen rw-d (x) (rw-c (list x x))))))
      (true (and message (search "RW-C calls RW-D, which calls RW-C" message)) "~A" message))
    (is equal '(x) (nami::ugen-body (nami::find-ugen 'rw-d)))
    ;; The same once RW-C has been compiled at that width.
    (false (form-error '(rw-c (list 1 2))))
    (let ((message (ugen-error '(nami:defugen rw-d (x) (rw-c (list x x))))))
      (true (and message (search "RW-D calls RW-C, which calls RW-D" message)) "~A" message))))

(define-test refused-redefinition-leaves-no-trace
  ;; NT-IN is redefined two channels wide: NT-S then calls NT-MID at a width it
  ;; had not been compiled for, where it calls NT-IN, and NT-MONO refuses the
  ;; change. Nothing compiled with the refused definition stays behind.
  (dolist (mode '(:auto :explicit))
    (with-propagation-scratch (:ugens (nt-in nt-mid nt-mono) :synthdefs (nt-s nt-m nt-w))
      (with-scratch-synthdef-cache (cache)
        (let ((nami:*profile-overrides* (list :propagate mode)))
          (flet ((state ()
                   (loop for n in '(nt-in nt-mid nt-mono)
                         for u = (nami::find-ugen n)
                         collect (list u (copy-list (nami::ugen-calls u))
                                       (loop for w being the hash-keys of (nami::ugen-templates u)
                                               using (hash-value v)
                                             collect (cons w v)))))
                 (refused (thunk)
                   (handler-case (progn (funcall thunk) nil) (nami:ugen-propagation-error () t))))
            (eval '(nami:defugen nt-in (x) (* 2 x)))
            (eval '(nami:defugen nt-mid ((x :expand nil)) (if (= (length x) 2) (nt-in (chan x 1)) (chan x 0))))
            (eval '(nami:defugen nt-mono ((x :expand nil :width 1)) (* 1 x)))
            (define-internal 'nt-s '(out 0 (nt-mid (nt-in 1))))
            (define-internal 'nt-m '(out 0 (nt-mono (nt-in 1))))
            (define-internal 'nt-w '(out 0 (nt-in (list 1 2))))
            (cond ((eq mode :auto)
                   (let ((before (state)))
                     (true (refused (lambda () (eval '(nami:defugen nt-in (x) (list (* 3 x) (* 5 x)))))))
                     (is equalp before (state)))
                   (is equal (form-ir '(let ((l (list 7 8))) (* 2 (chan l 1)))) (form-ir '(nt-mid (list 7 8)))))
                  (t
                   ;; There the definition is installed, and only its use
                   ;; waits; NT-W calls it at a width it is not compiled for.
                   (eval '(nami:defugen nt-in ((x :expand nil)) (list (* 3 (chan x 0)) (* 5 (chan x 0)))))
                   (let ((before (state)))
                     (true (refused (lambda () (nami:propagate-ugen 'nt-in))))
                     (is equalp before (state)))))))))))

(define-test accepted-redefinition-leaves-no-old-template
  ;; As above, with nothing to refuse it: every template left is what its
  ;; ugen compiles to now, also under :EXPLICIT, before the change propagates.
  (dolist (mode '(:auto :explicit))
    (with-propagation-scratch (:ugens (nt-in nt-mid nt-side) :synthdefs (nt-s nt-w))
      (with-scratch-synthdef-cache (cache)
        (let ((nami:*profile-overrides* (list :propagate mode)))
          (eval '(nami:defugen nt-in (x) (* 2 x)))
          (eval '(nami:defugen nt-mid ((x :expand nil)) (if (= (length x) 2) (nt-in (chan x 1)) (chan x 0))))
          (eval '(nami:defugen nt-side (x) (nt-mid (list x x))))
          (define-internal 'nt-s '(out 0 (nt-mid (nt-in 1))))
          (define-internal 'nt-w '(out 0 (nt-side 1)))
          (dolist (definition '((nami:defugen nt-in (x) (list (* 3 x) (* 5 x))) (nami:defugen nt-in (x) (* 7 x))))
            (eval definition)
            (loop for u being the hash-values of nami::*ugens*
                  do (loop for (w . literals) being the hash-keys of (nami::ugen-templates u) using (hash-value v)
                           do (is equal (nami::template-nodes (nami::compile-template u w literals))
                                  (nami::template-nodes v)
                                  "~S ~S ~S ~S" mode (nami::ugen-name u) w literals)))
            (is equal '("NT-IN") (nami::ugen-uses (nami::find-ugen 'nt-mid)))
            (is equal '("NT-IN" "NT-MID") (nami::ugen-uses (nami::find-ugen 'nt-side))))
          (is equal (form-ir '(let ((l (list 7 8))) (* 7 (chan l 1)))) (form-ir '(nt-mid (list 7 8)))))))))

(define-test call-found-by-a-change-is-a-dependency
  ;; Only the change makes a synthdef reach NT-IN through NT-MID; the next
  ;; change knows it, and its report names that call.
  (with-propagation-scratch (:ugens (nt-in nt-mid) :synthdefs (nt-s))
    (with-scratch-synthdef-cache (cache)
      (let ((nami:*profile-overrides* (list :propagate :auto)))
        (eval '(nami:defugen nt-in (x) (* 2 x)))
        (eval '(nami:defugen nt-mid ((x :expand nil)) (if (= (length x) 2) (nt-in (chan x 1)) (chan x 0))))
        (define-internal 'nt-s '(out 0 (nt-mid (nt-in 1))))
        (eval '(nami:defugen nt-in (x) (list (* 3 x) (* 5 x))))
        (is equal '("NT-IN") (nami::ugen-uses (nami::find-ugen 'nt-mid)))
        (let ((e (handler-case (progn (eval '(nami:defugen nt-in (x y) (* x y))) nil)
                   (nami:ugen-propagation-error (e) e))))
          (true e)
          (when e
            (is equal '((nt-mid (nt-in 1)) (nt-in 1))
                (getf (find 'nt-s (nami:ugen-propagation-error-failures e) :key (lambda (f) (getf f :name)))
                      :forms))))))))

(define-test reloaded-ugen-keeps-its-calls
  ;; Evaluating an unchanged DEFUGEN again, as loading its file again does,
  ;; compiles it at its definition's width only; the calls it makes at others
  ;; are still known, so a change that breaks RL-TOP is still refused.
  (dolist (mode '(:auto :explicit))
    (dolist (again '((rl-mid) (rl-in rl-mid rl-top) (rl-top rl-mid rl-in) (rl-mid rl-mid)))
      (with-propagation-scratch (:ugens (rl-in rl-mid rl-top))
        (let ((nami:*profile-overrides* (list :propagate mode))
              (file '((nami:defugen rl-in (x) (* 2 x))
                      (nami:defugen rl-mid ((x :expand nil)) (if (= (length x) 2) (rl-in (chan x 1)) (chan x 0)))
                      (nami:defugen rl-top (y) (rl-mid (list y y))))))
          (flet ((change ()
                   ;; The ugens that a second input of RL-IN breaks.
                   (handler-case (progn (eval '(nami:defugen rl-in (x z) (* x z)))
                                        (when (eq mode :explicit) (nami:propagate-ugen 'rl-in))
                                        '())
                     (nami:ugen-propagation-error (e)
                       (mapcar (lambda (f) (getf f :name)) (nami:ugen-propagation-error-failures e))))))
            (mapc #'eval file)
            (dolist (name again) (eval (find name file :key #'second)))
            (is equal '("RL-IN") (nami::ugen-uses (nami::find-ugen 'rl-mid)) "~S ~S" mode again)
            (is equal '("RL-IN" "RL-MID") (nami::ugen-uses (nami::find-ugen 'rl-top)) "~S ~S" mode again)
            (is equal '(rl-top) (change) "~S ~S" mode again)))))))

(define-test condition-operators-are-reserved
  ;; So a condition never reads a call differently from the signal language.
  (dolist (name (append '("AND" "OR" "LENGTH") (mapcar #'first nami::*condition-operators*)
                        nami::*conditional-operators*))
    (true (member name nami::*reserved-operator-names* :test #'string=) "~A" name))
  (dolist (name '(and or not eq eql))
    (true (handler-case (progn (eval `(nami:defugen ,name (a b) (* a b))) nil) (error () t)) "~S" name)
    (false (nami::find-ugen name) "~S" name)))

(define-test random-at-another-width
  ;; A ugen that draws random numbers at some width is a random one.
  (with-scratch-ugens (ra-wide)
    (eval '(nami:defugen ra-wide ((x :expand nil)) (if (= (length x) 2) (white-noise) (chan x 0))))
    (false (nami::ugen-random-p (nami::find-ugen 'ra-wide)))
    (form-ir '(ra-wide (list 1 2)))
    (true (nami::ugen-random-p (nami::find-ugen 'ra-wide)))))

;;; Literal inputs, (mode :one-of (:plain :x4)): the body is compiled for each
;;; value (defugen.lisp; plan 3b3 Task 7).

(defun definition-error (form)
  "The text of the error of evaluating FORM, or NIL."
  (handler-case (progn (eval form) nil) (error (e) (princ-to-string e))))

(defun ugen-nodes-with (name widths &rest literals)
  "UGEN-NODES at the values LITERALS of ugen NAME's literal inputs."
  (nami::template-nodes (nami::ugen-template (nami::find-ugen name) widths literals)))

(define-test literal-input-specialises
  ;; A call compiles to the IR of the branch its value chooses, and that alone.
  (with-scratch-ugens (li-a li-b li-mode li-outer li-on)
    (eval '(nami:defugen li-a (x) (* 3 x)))
    (eval '(nami:defugen li-b (x) (fb (y) (+ (sin x) (* 1/2 y)))))
    (eval '(nami:defugen li-mode (x (mode :one-of (:plain :x4) :default :plain))
            (case mode (:plain (* 3 x)) (:x4 (fb (y) (+ (sin x) (* 1/2 y)))))))
    (eval '(nami:defugen li-outer ((quality :one-of (:x4 :plain)) x) (li-mode x :mode quality)))
    (eval '(nami:defugen li-on (x (on :one-of (t nil) :default nil)) (if on (fb (y) (+ (sin x) (* 1/2 y))) (* 3 x))))
    (loop for (want . forms)
            in '(((li-a (lf-saw freq))
                  (li-mode (lf-saw freq)) (li-mode (lf-saw freq) :mode :plain) (li-mode :mode :plain :x (lf-saw freq))
                  (let ((m :plain)) (li-mode (lf-saw freq) :mode m))
                  (li-outer :quality :plain :x (lf-saw freq))
                  (li-on (lf-saw freq)) (li-on (lf-saw freq) nil) (li-on (lf-saw freq) :on nil))
                 ((li-b (lf-saw freq))
                  (li-mode (lf-saw freq) :mode :x4)
                  (let* ((a :x4) (m a)) (li-mode (lf-saw freq) :mode m))
                  (li-outer :quality :x4 :x (lf-saw freq))
                  (li-on (lf-saw freq) t))
                 ((let ((on (> 2 1))) (li-b (lf-saw freq))) (let ((on (> 2 1))) (li-on (lf-saw freq) :on on)))
                 ;; It takes no part in expansion, and calls with different
                 ;; values are different calls; the same call is shared.
                 ((li-b (list x freq x)) (li-mode (list x freq x) :mode :x4))
                 ((list (li-a freq) (li-b freq)) (list (li-mode freq) (li-mode freq :mode :x4)))
                 ((let ((y (li-b freq))) (+ y y)) (+ (li-mode freq :mode :x4) (li-mode :mode :x4 :x freq))))
          do (dolist (form forms)
               (is equal (form-ir want) (form-ir form) "~S" form))))
  ;; Among inputs of every other kind.
  (with-scratch-ugens (li-kinds li-kinds-x4)
    (let ((body '(+ (* x (aref a i)) (f64 (length a)) (mix xs))))
      (eval `(nami:defugen li-kinds-x4 ((a :type (array :max 4)) x (xs :expand nil)) ,(subst 1 'i body)))
      (eval `(nami:defugen li-kinds ((i :one-of (0 1)) (a :type (array :max 4)) (m :one-of (:u :v) :default :v) x
                                     (xs :expand nil))
               (ecase m (:u 0) (:v ,body))))
      (is equal (form-ir '(li-kinds-x4 #(1 2 3) (list x freq) (list 5 6 7)))
          (form-ir '(li-kinds 1 #(1 2 3) :x (list x freq) :xs (list 5 6 7)))))))

(define-test literal-input-metadata
  (with-scratch-ugens (li-meta)
    (eval '(nami:defugen li-meta (x (mode :one-of (:plain :x4) :default :x4) (n :one-of (1 2.0d0 1/3)) (on :one-of (t nil) :default nil))
            (case mode (:plain x) (:x4 (sin (* n x))))))
    (let ((metadata (nami:ugen-metadata 'li-meta)))
      ;; :DEFAULT only when given: NIL may be a value.
      (is equal '((x :range nil :default nil :units nil :expand t)
                  (mode :range nil :default :x4 :units nil :expand nil :one-of (:plain :x4))
                  (n :range nil :units nil :expand nil :one-of (1 2d0 1/3))
                  (on :range nil :default nil :units nil :expand nil :one-of (t nil)))
          (getf metadata :inputs))
      ;; The template of the defaults, or the first value where there is none.
      (is equal '("sin") (getf metadata :libm))
      (is equal (ugen-nodes-with 'li-meta '(1 nil nil nil) :x4 1 nil)
          (getf (getf metadata :template) :nodes)))))

(define-test literal-input-errors
  (with-scratch-ugens (bad-ugen li-mode li-need li-caller li-both)
    (eval '(nami:defugen li-mode (x (mode :one-of (:plain :x4) :default :plain)) (case mode (:plain x) (:x4 (sin x)))))
    (eval '(nami:defugen li-need (x (n :one-of (1 2 1/2))) (* n x)))
    (eval '(nami:defugen li-both (x (a :one-of (:u :v) :default :u) (b :one-of (:v :w) :default :v)) (if (eq a b) x (- x))))
    ;; In a call.
    (loop for (form . parts)
            in '(((li-mode x :mode freq) "Input MODE of LI-MODE" ":PLAIN, :X4" "FREQ" "known only as the synth runs")
                 ((let ((m (* 2 freq))) (li-mode x :mode m)) "MODE" ":PLAIN, :X4" "M, which" "as the synth runs")
                 ((li-mode x :mode :x8) "Input MODE of LI-MODE takes one of :PLAIN, :X4, not :X8.")
                 ((let ((m :x8)) (li-mode x :mode m)) "takes one of :PLAIN, :X4, not M, which is :X8.")
                 ((li-mode x :mode 4) "takes one of :PLAIN, :X4, not 4.")
                 ((li-mode x freq) "Input MODE of LI-MODE" ":PLAIN, :X4" "FREQ")
                 ((li-mode x :mode x4) "Input MODE of LI-MODE" ":PLAIN, :X4" "X4, which is not bound")
                 ((li-mode x :mode ':x4) "Input MODE of LI-MODE" ":PLAIN, :X4")
                 ((li-mode x :mode "x4") "Input MODE of LI-MODE" ":PLAIN, :X4" "\"x4\"")
                 ((li-mode x :mode (sin x)) "Input MODE of LI-MODE" ":PLAIN, :X4" "(SIN X)")
                 ((li-mode x :mode (if (> freq 1) :x4 :plain)) "Input MODE of LI-MODE" ":PLAIN, :X4" "(IF (> FREQ 1)")
                 ((li-need x 3) "Input N of LI-NEED takes one of 1, 2, 1/2, not 3.")
                 ((li-need x :n (+ 1 1)) "Input N of LI-NEED" "1, 2, 1/2" "(+ 1 1)")
                 ((li-need x :n (sample-rate)) "Input N of LI-NEED" "1, 2, 1/2" "(SAMPLE-RATE)")
                 ((li-need x) "LI-NEED: input n is required" "1, 2, 1/2")
                 ;; By position a keyword reads as the name of an input.
                 ((li-mode x :x4) "LI-MODE" ":X4 is a value of input mode" "give it by name, as :MODE :X4")
                 ((li-mode x :plain :mode :x4) "give it by name, as :MODE :PLAIN")
                 ((li-both x :v) "as :A :V or :B :V")
                 ((li-mode x :x8) "keyword :X8 has no value")
                 ((li-mode x :x8 1) "has no input :X8"))
          for message = (form-error form)
          do (dolist (part parts)
               (true (and message (search part message)) "~S: ~S not in ~A" form part message)))
    ;; Infinities and NaN are no value either.
    (dolist (bits '(#x7ff00000 -524288))
      (let ((x (sb-kernel:make-double-float bits 0)))
        (true (search "Input N of LI-NEED takes one of" (or (form-error `(li-need x :n ,x)) "")))))
    ;; In the body it is that literal: a keyword is no signal, and SETF sets
    ;; state only.
    (true (search "only a condition can use" (ugen-error '(nami:defugen bad-ugen (x (mode :one-of (:a))) (* x mode)))))
    (true (search "not a state variable" (ugen-error '(nami:defugen bad-ugen (x (n :one-of (1))) (setf n 2) x))))
    ;; In a definition.
    (loop for (inputs . parts)
            in `(((x (mode :one-of (:plain :x4) :default :x8)) "MODE" ":default :X8" ":PLAIN, :X4")
                 ((x (mode :one-of (:plain :x4) :default nil)) "MODE" ":default NIL" ":PLAIN, :X4")
                 ((x (mode :one-of (:plain) :range (0 1))) "MODE" ":RANGE")
                 ((x (mode :one-of (:plain) :units "Hz")) "MODE" ":UNITS")
                 ((x (mode :one-of (:plain) :type (array :max 4))) "MODE" ":TYPE")
                 ((x (mode :one-of (:plain) :expand nil)) "MODE" ":EXPAND")
                 ((x (mode :one-of (:plain) :width 2)) "MODE" ":WIDTH")
                 ((x (mode :one-of (:plain) :align nil)) "MODE" ":ALIGN")
                 ((x (mode :one-of ())) "MODE" ":one-of NIL")
                 ((x (mode :one-of :plain)) "MODE" ":one-of :PLAIN")
                 ((x (mode :one-of (:plain . :x4))) "MODE" ":one-of")
                 ((x (mode :one-of (:plain x4))) "MODE" "X4")
                 ((x (mode :one-of (:plain "x4"))) "MODE" "\"x4\"")
                 ((x (mode :one-of (1 #c(1 2)))) "MODE" "#C(1 2)")
                 ((x (mode :one-of (1 ,sb-ext:double-float-positive-infinity))) "MODE" "finite")
                 ((x (mode :one-of (:plain :x4 :plain))) "MODE" ":PLAIN" "twice")
                 ((x (mode :one-of (1 2 1.0d0))) "MODE" "1.0d0" "twice")
                 ((x (mode :one-of (0.1f0 0.1d0))) "MODE" "0.1d0" "twice")
                 ((x (mode :one-of ,(loop for i below 65 collect i))) "MODE" "65 combinations" "at most 64")
                 ((x (m1 :one-of (1 2 3 4 5)) (m2 :one-of ,(loop for i below 13 collect i)))
                  "M1, M2" "65 combinations" "at most 64"))
          for message = (definition-error `(nami:defugen bad-ugen ,inputs x))
          do (dolist (part (cons "BAD-UGEN" parts))
               (true (and message (search part message :test #'char-equal)) "~S: ~S not in ~A" inputs part message)))
    (false (nami::find-ugen 'bad-ugen))
    (is eq nil (definition-error `(nami:defugen bad-ugen (x (m1 :one-of (1 2 3 4)) (m2 :one-of ,(loop for i below 16 collect i)))
                                    (* x m1 m2))))
    ;; It is no parameter: neither a characteristic nor what a type converts.
    (true (search ":characteristic" (or (definition-error '(nami:defugen bad-ugen (x (n :one-of (1 2)))
                                                            :characteristic (:cutoff n) (* n x)))
                                        "")))
    (eval '(nami:defugen bad-ugen ((n :one-of (1 2))) n))
    (true (search "literal" (or (definition-error '(nami:defparam-type li-type :convert 'bad-ugen)) "")))))

(define-test literal-input-every-branch
  ;; A mistake in any combination is found at the definition, naming its values.
  (with-scratch-ugens (bad-ugen li-late)
    (loop for (form . parts)
            in '(((nami:defugen bad-ugen (x (mode :one-of (:plain :x4) :default :plain))
                    (case mode (:plain x) (:x4 (no-such-operator x))))
                  "NO-SUCH-OPERATOR" "ugen BAD-UGEN with :MODE :X4:")
                 ((nami:defugen bad-ugen (x (a :one-of (1 2)) (b :one-of (t nil)))
                    (if (and (= a 2) (not b)) (chan x 3) x))
                  "out of range" "with :A 2 :B NIL:")
                 ((nami:defugen bad-ugen (x (n :one-of (1 0))) (/ x n)) "with :N 0:")
                 ((nami:defugen bad-ugen (x (mode :one-of (:plain :x4))) (ecase mode (:plain x)))
                  ":X4" "matches none of its keys"))
          for c = (compile-error-of (lambda () (eval form)))
          do (dolist (part parts)
               (true (and c (search part (princ-to-string c))) "~S: ~S not in ~A" form part c)))
    ;; Without literal inputs the text is as it was.
    (true (search "Cannot compile ugen BAD-UGEN: Unknown operator"
                  (princ-to-string (compile-error-of (lambda () (eval '(nami:defugen bad-ugen (x) (no-such-operator x))))))))
    ;; An error that only the definition's width has waits for the calls, at each
    ;; value; a single float in the body warns once.
    (let ((warned '()))
      (handler-bind ((nami:single-float-literal
                       (lambda (w) (push (nami::single-float-literal-values w) warned) (muffle-warning w))))
        (eval '(nami:defugen li-late ((x :expand nil) (n :one-of (1 3 0.25f0) :default 1))
                (* 0.5f0 (case n (1 (chan x 0)) (3 (chan x 2)) (t (* n (chan x 0))))))))
      (is equal '((0.5f0 0.25f0)) warned))
    (is equal (form-ir '(li-late (list freq) :n 1)) (form-ir '(li-late freq)))
    (false (form-error '(li-late (list 1 2 freq) :n 3)))
    (true (search "index 2 is out of range" (or (form-error '(li-late x :n 3)) "")))))

(define-test literal-input-numbers
  ;; In the body a number is that literal, as written in the list, whatever
  ;; the call wrote: a constant loop count, a factor, an integer beside one.
  (with-scratch-ugens (li-n li-two li-half)
    (eval '(nami:defugen li-n (x (n :one-of (1 2 4)))
            (+ (* n x) (f64 (loop for i below n sum (* i (i64 x)))) (f64 (* n (i32 x))))))
    (eval '(nami:defugen li-two (x)
            (let ((n 2)) (+ (* n x) (f64 (loop for i below n sum (* i (i64 x)))) (f64 (* n (i32 x)))))))
    (dolist (n '(2 2.0d0 4/2 2.0f0))
      (is equal (form-ir '(li-two freq))
          (handler-bind ((nami:single-float-literal #'muffle-warning)) (form-ir `(li-n freq ,n)))
          "~S" n))
    (false (ir-ops (form-ir '(li-n freq 4)) :loop))
    ;; Numbers match as conditions compare them, a float as its double.
    (eval '(nami:defugen li-half (x (g :one-of (1/2 0.1d0 -0.0d0))) (if (= g 1/2) x (if (= g 0) (- x) (* g x)))))
    (loop for (g same) in '((0.5d0 1/2) (0.1f0 0.1d0) (0 -0.0d0))
          do (is equal (form-ir `(li-half freq ,same))
                 (handler-bind ((nami:single-float-literal #'muffle-warning)) (form-ir `(li-half freq ,g)))
                 "~S" g))
    (true (search "takes one of" (or (form-error '(li-half x 1/10)) "")))))

;;; Where the language asks for a written integer (or, for a delay ugen's :MAX, a
;;; number), a literal input and a LET variable bound to a literal count as one.

(defparameter *written-number-places*
  '((((chan (list x (* 2 x)) n)) (0 1)
     (2 "index 2 is out of range") (-1 "non-negative integer, not -1") (1/2 "non-negative integer, not 1/2"))
    (((loop for i below (i32 x) :max n sum (* i x))) (2 5)
     (0 ":MAX takes a literal positive integer, not 0") (3/2 "positive integer, not 3/2") (5000 ":MAX 5000 in"))
    (((loop for i below 4 :max n sum (* i x))) (2 3)
     (-2 "positive integer, not -2"))
    (((local-feedback (y :delay n) (+ x (* 1/2 y)))) (1 37)
     (0 "samples, not 0") (4194305 "4194305 samples, is above"))
    (((local-feedback (y :delay (samples n)) (+ x (* 1/2 y)))) (1 37)
     (0 "samples, not (SAMPLES 0)") (5/2 "samples, not (SAMPLES 5/2)"))
    (((state (i n :type i8)) (setf i (+ i 1)) (* x (f64 i))) (3 -4)
     (200 "200"))
    (((f64 (wrap-bits (i32 x) n))) (8 12)
     (65 "from 1 to 64, not 65") (1/2 "from 1 to 64, not 1/2"))
    (((delay-n x 1/1000 :max n)) (1 1/4)
     (0 "number of seconds, not 0"))
    ;; These clamp or take any integer.
    (((aref #(5 6 7) n)) (0 2))
    (((loop for i below n sum (* i x))) (2 3))
    (((loop for i from n below 6 sum (* i x))) (2 3))
    (((f64 (ash (i32 x) n))) (1 -2)))
  "(body good-values (bad-value error-part) ...) each.")

(defun form-ir-once (form)
  "FORM-IR of FORM, forgotten again: the ugens it calls can then be redefined."
  (unwind-protect (form-ir form)
    (remhash 'form-ir nami::*synthdefs*)))

(define-test literal-input-as-written
  (with-scratch-ugens (wn-lit wn-let wn-written)
    (loop for (body good . bad) in *written-number-places*
          for state = (string= (symbol-name (car (first body))) "STATE")
          do ;; The code is that of the number written there.
             (is eq nil (ugen-error `(nami:defugen wn-lit (x (n :one-of ,good)) ,@body)) "~S" body)
             (dolist (n good)
               (let ((written (subst n 'n body)))
                 (is eq nil (ugen-error `(nami:defugen wn-written (x (n :one-of ,good)) ,@written)) "~S" written)
                 (is equal (form-ir-once `(wn-written freq :n ,n)) (form-ir-once `(wn-lit freq :n ,n)) "~S, ~S" body n)
                 ;; A STATE form comes before any LET.
                 (unless state
                   (is eq nil (ugen-error `(nami:defugen wn-let (x) (let ((n ,n)) ,@body))) "~S" body)
                   (is eq nil (ugen-error `(nami:defugen wn-written (x) (let ((n ,n)) ,@written))) "~S" written)
                   (is equal (form-ir-once '(wn-written freq)) (form-ir-once '(wn-let freq)) "~S, LET ~S" body n))))
             ;; One bad value is an error at the definition, which names it and
             ;; says what it says of a written one.
             (loop for (n part) in bad
                   do (flet ((report (inputs body)
                               (princ-to-string
                                (compile-error-of (lambda () (eval `(nami:defugen wn-lit ,inputs ,@body)))))))
                        (let ((message (report `(x (n :one-of (,(first good) ,n))) body))
                              (written (report '(x) (subst n 'n body))))
                          (true (search (format nil "WN-LIT with :N ~S: " n) message) "~S, ~S: ~A" body n message)
                          (true (search part message) "~S, ~S: ~A" body n message)
                          (true (search part written) "~S, ~S written: ~A" body n written)))))
    ;; What is no number is refused as before.
    (loop for (part . body) in '(("non-negative integer, not MODE" (chan (list x x) mode))
                                 ("positive integer, not X" (loop for i below 4 :max x sum i))
                                 ("samples, not (+ 1 1)" (local-feedback (y :delay (+ 1 1)) (+ x y)))
                                 ("number of seconds, not X" (delay-n x 1/1000 :max x)))
          for message = (ugen-error `(nami:defugen wn-lit (x (mode :one-of (:a))) ,@body))
          do (true (and message (search part message)) "~S: ~A" body message))))

(define-test written-number-chosen-by-width
  ;; A number that a call's width chose: CHAN's "out of range" waits for the
  ;; call. The other errors of a written number don't.
  (with-scratch-ugens (wc-ugen)
    (flet ((constant (form)
             ;; The constant that FORM's :out node writes.
             (let* ((ir (form-ir-once form)) (out (find :out ir :key #'second)))
               (third (assoc (fourth out) ir)))))
      (loop for (value error body)
              in '((20d0 "index 5 is out of range" (let ((n (case (length x) (1 5) (t 1)))) (chan (list 10 20) n)))
                   (20d0 "index 2 is out of range"
                    (let ((n (case (length x) (1 1) (t 3))))
                      (chan (channels (loop for a across #(0 10 20 30) :max n collect (f64 a))) 2))))
            do (is eq nil (ugen-error `(nami:defugen wc-ugen ((x :expand nil)) ,body)) "~S" body)
               (is eql value (constant '(wc-ugen (list 1 2))) "~S" body)
               (true (search error (princ-to-string (compile-error-of (lambda () (form-ir-once '(wc-ugen 1))))))
                     "~S" body)))
    ;; When the definition's width chooses none: say what helps.
    (dolist (body '((chan (list 1 2) n) (loop for i below 4 :max n sum i)
                    (local-feedback (y :delay n) (+ 1 y)) (delay-n 1 1/1000 :max n)))
      (let ((message (ugen-error `(nami:defugen wc-ugen ((x :expand nil))
                                    (let ((n (ecase (length x) (2 1) (3 1)))) ,body)))))
        (true (search "add a clause for one channel." (or message "")) "~S: ~A" body message)))
    ;; What is no signal either: say what wanted the number.
    (loop for (part . body) in '(("The index of CHAN must be a literal non-negative integer, not M." chan x m)
                                 (":MAX takes a literal positive integer, not M." loop for i below 4 :max m sum i)
                                 ("The index of CHAN must be a literal non-negative integer, not (IF "
                                  chan x (if (= (length x) 1) :a :b)))
          for message = (ugen-error `(nami:defugen wc-ugen ((x :expand nil) (m :one-of (:a :b))) ,body))
          do (true (search part (or message "")) "~S: ~A" body message))))

(define-test written-number-single-float
  ;; A variable's single float warns where it is bound, not again at :MAX.
  (flet ((warned (form)
           (let ((values '()))
             (handler-bind ((nami:single-float-literal
                              (lambda (w)
                                (setf values (append values (nami::single-float-literal-values w)))
                                (muffle-warning w))))
               (form-ir-once form))
             values)))
    (is equal '(0.25f0) (warned '(delay-n freq 1/1000 :max 0.25f0)))
    (is equal '(0.25f0) (warned '(let ((m 0.25f0)) (delay-n freq 1/1000 :max m))))))

(define-test literal-input-range
  ;; A call's declared :OUTPUT-RANGE holds while its inputs are finite; a literal
  ;; input is none of them.
  (with-scratch-ugens (lr-held)
    (eval '(nami:defugen lr-held ((mode :one-of (:hold :track)) x)
            :output-range (-2 2)
            (state (y 0))
            (setf y (if (eq mode :track) x (+ y x)))
            y))
    (eval '(nami:defsynth lr-synth ((g :range (0 1))) (out 0 (lr-held :mode :hold :x g))))
    (unwind-protect
         (is equal '(-2d0 2d0 nil)
             (multiple-value-list (nami:synthdef-value-range 'lr-synth '(lr-held :mode :hold :x g))))
      (remhash 'lr-synth nami::*synthdefs*))))

(define-test literal-input-chosen-by-width
  ;; A value that a call's width chooses: one that only the definition's width
  ;; makes wrong waits for the calls, and what depends on it with it.
  (with-scratch-ugens (lw-in lw-a lw-b lw-c bad-ugen)
    (eval '(nami:defugen lw-in (x (n :one-of (2 4))) (if (= n 2) (* 10 x) (list x (* 100 x)))))
    (eval '(nami:defugen lw-a ((x :expand nil)) (let ((n (length x))) (lw-in (chan x 0) :n n))))
    (eval '(nami:defugen lw-b ((x :expand nil))
            (let ((n (ecase (length x) (1 2) (3 4)))) (chan (lw-in (chan x 0) :n n) 1))))
    (eval '(nami:defugen lw-c ((x :expand nil)) (let ((n (ecase (length x) (3 4)))) (lw-in (chan x 0) :n n))))
    (is equal '("LW-IN") (nami::ugen-uses (nami::find-ugen 'lw-a)))
    (flet ((factors (form)
             (loop for (nil op x) in (form-ir form) when (and (eq op :const) (member x '(10d0 100d0))) collect x)))
      (is equal '(10d0) (factors '(lw-a (list freq x))))
      (is equal '(100d0) (factors '(lw-b (list freq x x))))
      (is equal '(100d0) (factors '(lw-c (list freq x x)))))
    (true (search "Input N of LW-IN takes one of 2, 4, not N, which is 3." (or (form-error '(lw-a (list 1 2 3))) "")))
    (true (search "matches none of its keys" (or (form-error '(lw-c (list 1 2))) "")))
    ;; At any width: an error at the definition.
    (true (search "not N, which is 3." (or (ugen-error '(nami:defugen bad-ugen (x) (let ((n (length (list x x x)))) (lw-in x :n n))))
                                           "")))))

(define-test literal-input-propagation
  ;; Review Focus 2. A synth gives :x4 to PI-OUTER, which passes it to
  ;; PI-INNER; only that branch calls PI-HELP. Redefining the helper reaches the
  ;; synth, and taking :x4 away from PI-INNER is refused and changes nothing.
  (dolist (mode '(:auto :explicit))
    (with-propagation-scratch (:ugens (pi-help pi-inner pi-outer) :synthdefs (pi-x4 pi-plain pi-direct pi-old))
      (with-scratch-synthdef-cache (cache)
        (let ((nami:*profile-overrides* (list :propagate mode))
              (inner '(nami:defugen pi-inner (x (mode :one-of (:plain :x4) :default :plain))
                       (case mode (:plain x) (:x4 (pi-help x))))))
          (labels ((uses (name) (nami::ugen-uses (nami::find-ugen name)))
                   (values-now ()
                     (loop for s in '(pi-x4 pi-plain pi-direct) append (remove-duplicates (render-mono s 128))))
                   (hashes () (loop for s in '(pi-x4 pi-plain pi-direct) collect (nami:synthdef-hash s 64)))
                   (redefine (form)
                     (eval form)
                     (when (eq mode :explicit) (nami:propagate-ugen (second form))))
                   (refusal (form)
                     (handler-case (progn (redefine form) nil) (nami:ugen-propagation-error (e) e)))
                   (state ()
                     (loop for n in '(pi-help pi-inner pi-outer)
                           for u = (nami::find-ugen n)
                           collect (list u (copy-list (nami::ugen-calls u))
                                         (loop for k being the hash-keys of (nami::ugen-templates u) using (hash-value v)
                                               collect (cons k v))))))
            (eval '(nami:defugen pi-help (x) (* 2 x)))
            (eval inner)
            (eval '(nami:defugen pi-outer (x (mode :one-of (:plain :x4) :default :plain)) (+ 1 (pi-inner x :mode mode))))
            ;; Every combination's calls, though no call has asked for :x4.
            (is equal '("PI-HELP") (uses 'pi-inner))
            (is equal '("PI-HELP" "PI-INNER") (uses 'pi-outer))
            (define-internal 'pi-x4 '(out 0 (pi-outer 10 :mode :x4)))
            (define-internal 'pi-plain '(out 0 (pi-outer 10)))
            (define-internal 'pi-direct '(out 0 (pi-inner 10 :mode :x4)))
            (is equal '(21d0 11d0 20d0) (values-now) "~S" mode)
            (let ((before (hashes)))
              (redefine '(nami:defugen pi-help (x) (* 3 x)))
              (is equal '(31d0 11d0 30d0) (values-now) "~S" mode)
              (is equal '(t nil t) (mapcar (lambda (a b) (not (string= a b))) before (hashes)) "~S" mode))
            ;; A default is part of the definition.
            (let ((before (hashes)))
              (redefine (subst '(mode :one-of (:plain :x4) :default :x4) '(mode :one-of (:plain :x4) :default :plain) inner
                               :test #'equal))
              (is equal '(31d0 11d0 30d0) (values-now) "~S" mode)
              (is equal '(t t t) (mapcar (lambda (a b) (not (string= a b))) before (hashes)) "~S" mode))
            (define-internal 'pi-old '(out 0 (pi-inner 10)))
            (is equal '(30d0) (remove-duplicates (render-mono 'pi-old 128)))
            ;; Evaluated again unchanged, then the helper once more.
            (redefine '(nami:defugen pi-outer (x (mode :one-of (:plain :x4) :default :plain)) (+ 1 (pi-inner x :mode mode))))
            (is equal '("PI-HELP" "PI-INNER") (uses 'pi-outer))
            (redefine '(nami:defugen pi-help (x) (* 5 x)))
            (is equal '(51d0 11d0 50d0) (values-now) "~S" mode)
            ;; Taking a value away: PI-PLAIN does not use it, but PI-OUTER, all
            ;; of whose combinations must compile, does.
            (let* ((before (state))
                   (hashes (hashes))
                   (e (refusal '(nami:defugen pi-inner (x (mode :one-of (:plain) :default :plain)) x))))
              (true e "~S: taking :x4 away was accepted" mode)
              (when e
                (is equal '((:ugen pi-outer) (:synthdef pi-direct) (:synthdef pi-x4))
                    (mapcar (lambda (f) (list (getf f :kind) (getf f :name))) (nami:propagation-error-failures e)))
                (loop for f in (nami:propagation-error-failures e)
                      for text in '("not MODE, which is :X4" "takes one of :PLAIN, not :X4." "not MODE, which is :X4")
                      do (true (search "Input MODE of PI-INNER takes one of :PLAIN, " (princ-to-string (getf f :error)))
                               "~A" (getf f :error))
                         (true (search text (princ-to-string (getf f :error))) "~S not in ~A" text (getf f :error)))
                (dolist (part '("PI-OUTER" "PI-X4" "PI-DIRECT" "MODE" ":X4"))
                  (true (search part (princ-to-string e)) "~S not in ~A" part e)))
              ;; Under :EXPLICIT the definition itself has changed.
              (when (eq mode :auto)
                (is equalp before (state)))
              (is equal hashes (hashes))
              (is equal '(51d0 11d0 50d0) (values-now) "~S" mode))))))))

(define-test literal-input-random
  ;; A ugen is random for the values that make it so, also once another
  ;; definition has emptied its templates.
  (with-scratch-ugens (lr-ugen lr-other)
    (eval '(nami:defugen lr-ugen (x (mode :one-of (:plain :noisy) :default :plain)) (if (eq mode :noisy) (white-noise) x)))
    (flet ((check ()
             (true (nami::ugen-random-p (nami::find-ugen 'lr-ugen) '(:noisy)))
             (false (nami::ugen-random-p (nami::find-ugen 'lr-ugen) '(:plain)))
             (false (nami::ugen-random-p (nami::find-ugen 'lr-ugen)))))
      (check)
      (eval '(nami:defugen lr-other (x) x))
      (is = 0 (hash-table-count (nami::ugen-templates (nami::find-ugen 'lr-ugen))))
      (check))))

(define-test mutual-recursion-refused
  ;; A redefinition through which a ugen would call itself by way of others is
  ;; a compile error naming them in order, and changes nothing.
  (flet ((refused (form text synthdefs ugens)
           "Checks that FORM is refused with TEXT, that no `odin build` runs,
and that the hashes of SYNTHDEFS and the bodies of UGENS stay."
           (flet ((state ()
                    (list (mapcar (lambda (s) (nami:synthdef-hash s 64)) synthdefs)
                          (mapcar (lambda (u) (nami::ugen-fingerprint (nami::find-ugen u))) ugens)
                          (mapcar (lambda (u) (nami::ugen-uses (nami::find-ugen u))) ugens)
                          (nami::odin-build-count))))
             (let ((before (state))
                   (c (compile-error-of (lambda () (eval form)))))
               (true c "~S was accepted" form)
               (when c
                 (is eq (second form) (nami:synth-compile-error-name c))
                 (true (search text (nami:synth-compile-error-message c))
                       "~S not in ~A" text (nami:synth-compile-error-message c)))
               (is equal before (state) "~S changed something" form)))))
    (dolist (mode '(:auto :explicit))
      (with-propagation-scratch (:ugens (ma mb mc m-other mw mx) :synthdefs (mr-two mr-three mr-wide))
        (with-scratch-synthdef-cache (cache)
          (let ((nami:*profile-overrides* (list :propagate mode)))
            (eval '(nami:defugen ma (x) (* 2 x)))
            (eval '(nami:defugen mb (x) (+ 1 (ma x))))
            (define-internal 'mr-two '(out 0 (mb (%input 0))))
            ;; With MB's template in the cache, and without it: defining any
            ;; ugen empties the others' caches.
            (refused '(nami:defugen ma (x) (- (mb x))) "MA calls MB, which calls MA" '(mr-two) '(ma mb))
            (eval '(nami:defugen m-other (x) x))
            (refused '(nami:defugen ma (x) (- (mb x))) "MA calls MB, which calls MA" '(mr-two) '(ma mb))
            ;; Through three.
            (eval '(nami:defugen mc (x) (* 3 (mb x))))
            (define-internal 'mr-three '(out 0 (mc (%input 0))))
            (refused '(nami:defugen ma (x) (- (mc x))) "MA calls MC, which calls MB, which calls MA"
                     '(mr-two mr-three) '(ma mb mc))
            ;; Where the call waits for a wider input, and so is not inlined.
            (eval '(nami:defugen mw ((x :expand nil :width 4)) (chan x 3)))
            (eval '(nami:defugen mx ((y :expand nil)) (mw y)))
            (define-internal 'mr-wide '(out 0 (mx (list 1 2 3 4))))
            (refused '(nami:defugen mw ((x :expand nil)) (mx x)) "MW calls MX, which calls MW"
                     '(mr-wide) '(mw mx))
            ;; Once MB no longer calls MA, MA may call it.
            (eval '(nami:defugen mb (x) (+ 1 x)))
            (finish (eval '(nami:defugen ma (x) (- (mb x)))))
            (is equal '("MB") (nami::ugen-uses (nami::find-ugen 'ma)))))))))

(defun built-names (thunk)
  "Calls THUNK; returns the synthdef names built meanwhile (each library
build, alone or in a batch, asks *BUILD-FLAGS-HOOK* once per synthdef) and
the number of `odin build` runs."
  (let* ((names '())
         (lock (bt2:make-lock))
         (before (nami::odin-build-count))
         (nami::*build-flags-hook* (lambda (name)
                                   (bt2:with-lock-held (lock) (push name names))
                                   '())))
    (funcall thunk)
    (values (sort names #'string< :key #'symbol-name)
            (- (nami::odin-build-count) before))))

(define-test propagate-rebuilds-dependents
  (with-propagation-scratch (:ugens (inner outer) :synthdefs (prop-a prop-b prop-c))
    (with-scratch-synthdef-cache (cache)
      (define-inner-outer)
      (nami::define-synthdef 'prop-a '() '((out 0 (outer (%input 0)))) :internal t)
      (nami::define-synthdef 'prop-b '() '((out 0 (inner (%input 0)))) :internal t)
      (nami::define-synthdef 'prop-c '() '((out 0 (* 2d0 (%input 0)))) :internal t)
      ;; The ugens each uses, transitively.
      (is equal '("INNER" "OUTER") (mapcar #'symbol-name (nami:synthdef-dependencies 'prop-a)))
      (is equal '("INNER") (mapcar #'symbol-name (nami:synthdef-dependencies 'prop-b)))
      (is equal '() (nami:synthdef-dependencies 'prop-c))
      (let ((a (nami:synthdef-hash 'prop-a 64))
            (b (nami:synthdef-hash 'prop-b 64))
            (c (nami:synthdef-hash 'prop-c 64)))
        ;; The same definition again: nothing to rebuild.
        (multiple-value-bind (names runs)
            (built-names (lambda () (eval '(nami:defugen inner ((x)) (* 0.5d0 x)))))
          (is equal '() names)
          (is = 0 runs))
        (is string= a (nami:synthdef-hash 'prop-a 64))
        ;; A new body: A (through OUTER) and B are rebuilt, exactly those
        ;; two, in one batch; C is not.
        (multiple-value-bind (names runs)
            (built-names (lambda () (eval '(nami:defugen inner ((x)) (* 0.25d0 x)))))
          (is equal '("PROP-A" "PROP-B") (mapcar #'symbol-name names))
          (is = 1 runs "not one batched build"))
        (isnt string= a (nami:synthdef-hash 'prop-a 64))
        (isnt string= b (nami:synthdef-hash 'prop-b 64))
        (is string= c (nami:synthdef-hash 'prop-c 64))
        ;; A :version-only change (the same IR) propagates too: the
        ;; fingerprint, and so the hash, changes.
        (let ((ir (nami:synthdef-ir 'prop-b))
              (b (nami:synthdef-hash 'prop-b 64)))
          (eval '(nami:defugen inner ((x)) :version 2 (* 0.25d0 x)))
          (is equal ir (nami:synthdef-ir 'prop-b))
          (isnt string= b (nami:synthdef-hash 'prop-b 64)))
        ;; Rebuilt from their source with the new INNER, and cached.
        (true (find 0.25d0 (ir-ops (nami:synthdef-ir 'prop-a) :const) :key #'third))
        (true (nami::cached-library (nami:synthdef-hash 'prop-a 64)))
        (true (nami::cached-library (nami:synthdef-hash 'prop-b 64)))
        (is equal '("INNER" "OUTER") (mapcar #'symbol-name (nami:synthdef-dependencies 'prop-a)))))))

(define-test propagate-output-range
  ;; A ugen's :output-range is part of its fingerprint (range analysis sizes
  ;; delay lines from it): a redefinition changing only that rebuilds the
  ;; synthdefs that use it, with a new hash, though their IR is the same.
  (with-propagation-scratch (:ugens (ranged-half) :synthdefs (prop-ranged))
    (with-scratch-synthdef-cache (cache)
      (eval '(nami:defugen ranged-half ((x)) :output-range (-1 1) (* 0.5d0 x)))
      (nami::define-synthdef 'prop-ranged '() '((out 0 (ranged-half (%input 0)))) :internal t)
      (let ((ir (nami:synthdef-ir 'prop-ranged))
            (a (nami:synthdef-hash 'prop-ranged 64)))
        (nami:build-synthdef 'prop-ranged :block-size 64)
        (multiple-value-bind (names runs)
            (built-names (lambda ()
                           (eval '(nami:defugen ranged-half ((x)) :output-range (-2 2) (* 0.5d0 x)))))
          (is equal '("PROP-RANGED") (mapcar #'symbol-name names))
          (is = 1 runs))
        (is equal ir (nami:synthdef-ir 'prop-ranged))
        (isnt string= a (nami:synthdef-hash 'prop-ranged 64))
        (true (nami::cached-library (nami:synthdef-hash 'prop-ranged 64)))))))

(define-test propagate-all-or-nothing
  (with-propagation-scratch (:ugens (inner outer) :synthdefs (prop2-a prop2-b))
    (with-scratch-synthdef-cache (cache)
      (define-inner-outer)
      (nami::define-synthdef 'prop2-a '() '((out 0 (outer (%input 0)))) :internal t)
      (nami::define-synthdef 'prop2-b '() '((out 0 (inner (%input 0)))) :internal t)
      (let ((a (nami:synthdef-hash 'prop2-a 64))
            (b (nami:synthdef-hash 'prop2-b 64))
            (builds (nami::odin-build-count))
            (c (handler-case (progn (eval '(nami:defugen inner ((x) (y)) (* x y))) nil)
                 (nami:ugen-propagation-error (e) e))))
        (true c "no ugen-propagation-error")
        (when c
          (is equal "INNER" (symbol-name (nami:ugen-propagation-error-ugen c)))
          ;; Every failing synthdef, with its error and its call site.
          (let ((failures (remove :ugen (nami:ugen-propagation-error-failures c)
                                  :key (lambda (f) (getf f :kind)))))
            (is equal '("PROP2-A" "PROP2-B")
                (mapcar (lambda (f) (symbol-name (getf f :name))) failures))
            (is equal '((outer (%input 0))) (getf (first failures) :forms))
            (is equal '((inner (%input 0))) (getf (second failures) :forms))
            (dolist (f failures)
              (true (typep (getf f :error) 'nami:synth-compile-error))))
          ;; OUTER, which calls INNER, is broken too.
          (let ((ugen (find :ugen (nami:ugen-propagation-error-failures c)
                            :key (lambda (f) (getf f :kind)))))
            (true ugen "OUTER is not listed")
            (when ugen
              (is equal "OUTER" (symbol-name (getf ugen :name)))
              (is equal '((inner x)) (getf ugen :forms))))
          ;; The message names each synthdef and form.
          (let ((text (princ-to-string c)))
            (dolist (part '("INNER" "PROP2-A" "PROP2-B" "(OUTER (%INPUT 0))" "(INNER (%INPUT 0))"))
              (true (search part text) "~S not in ~A" part text))))
        ;; Nothing changed: no build, the old hashes, the old INNER.
        (is = builds (nami::odin-build-count))
        (is string= a (nami:synthdef-hash 'prop2-a 64))
        (is string= b (nami:synthdef-hash 'prop2-b 64))
        (is = 1 (length (getf (nami:ugen-metadata 'inner) :inputs)))
        (is equal '((* 0.5d0 x)) (nami::ugen-body (nami::find-ugen 'inner)))
        ;; OUTER still compiles with the old INNER.
        (nami::define-synthdef 'prop2-a '() '((out 0 (outer (%input 0)))) :internal t)
        (is string= a (nami:synthdef-hash 'prop2-a 64))))))

(define-test propagate-explicit
  (is eq :auto (getf (nami::profile-settings :live) :propagate))
  (is eq :explicit (getf (nami::profile-settings :installation) :propagate))
  (fail (nami::check-profile-overrides :live '(:propagate :sometimes)))
  (with-propagation-scratch (:ugens (inner outer) :synthdefs (prop3-a prop3-b prop3-c))
    (with-scratch-synthdef-cache (cache)
      (let ((nami:*profile-overrides* '(:propagate :explicit)))
        (define-inner-outer)
        (nami::define-synthdef 'prop3-a '() '((out 0 (outer (%input 0)))) :internal t)
        (nami::define-synthdef 'prop3-b '() '((out 0 (inner (%input 0)))) :internal t)
        (nami::define-synthdef 'prop3-c '() '((out 0 (* 2d0 (%input 0)))) :internal t)
        (let ((a (nami:synthdef-hash 'prop3-a 64))
              (b (nami:synthdef-hash 'prop3-b 64))
              (c (nami:synthdef-hash 'prop3-c 64)))
          ;; Redefinition records the new ugen only.
          (multiple-value-bind (names runs)
              (built-names (lambda () (eval '(nami:defugen inner ((x)) (* 0.25d0 x)))))
            (is equal '() names)
            (is = 0 runs))
          (is equal '((* 0.25d0 x)) (nami::ugen-body (nami::find-ugen 'inner)))
          (is string= a (nami:synthdef-hash 'prop3-a 64))
          (is string= b (nami:synthdef-hash 'prop3-b 64))
          ;; PROPAGATE-UGEN does the rest.
          (multiple-value-bind (names runs)
              (built-names (lambda () (nami:propagate-ugen 'inner)))
            (is equal '("PROP3-A" "PROP3-B") (mapcar #'symbol-name names))
            (is = 1 runs))
          (isnt string= a (nami:synthdef-hash 'prop3-a 64))
          (isnt string= b (nami:synthdef-hash 'prop3-b 64))
          (is string= c (nami:synthdef-hash 'prop3-c 64))
          ;; A broken change is reported by PROPAGATE-UGEN; the synthdefs keep
          ;; their hashes.
          (let ((a (nami:synthdef-hash 'prop3-a 64)))
            (eval '(nami:defugen inner ((x) (y)) (* x y)))
            (fail (nami:propagate-ugen 'inner) 'nami:ugen-propagation-error)
            (is string= a (nami:synthdef-hash 'prop3-a 64))))))))

(define-test propagate-build-failure
  ;; A dependent whose Odin build fails: the error names it, with its build
  ;; error and its call site, and nothing changes.
  (with-propagation-scratch (:ugens (inner outer) :synthdefs (prop4-a prop4-b))
    (with-scratch-synthdef-cache (cache)
      (define-inner-outer)
      (nami::define-synthdef 'prop4-a '() '((out 0 (outer (%input 0)))) :internal t)
      (nami::define-synthdef 'prop4-b '() '((out 0 (inner (%input 0)))) :internal t)
      (let* ((a (nami:synthdef-hash 'prop4-a 64))
             (b (nami:synthdef-hash 'prop4-b 64))
             (c (let ((nami::*synthdef-source-hook*
                        (lambda (name)
                          (and (eq name 'prop4-b)
                               (format nil "prop4_probe := prop4_no_such_identifier~%")))))
                  (handler-case (progn (eval '(nami:defugen inner ((x)) (* 0.25d0 x))) nil)
                    (nami:ugen-propagation-error (e) e)))))
        (true c "no ugen-propagation-error")
        (when c
          (let ((failures (nami:ugen-propagation-error-failures c)))
            (is equal '(prop4-b) (mapcar (lambda (f) (getf f :name)) failures))
            (let ((f (first failures)))
              (is eq :synthdef (getf f :kind))
              (is equal '((inner (%input 0))) (getf f :forms))
              (true (typep (getf f :error) 'nami:synth-build-error))
              (true (search "prop4_no_such_identifier"
                            (nami:synth-build-error-output (getf f :error)))))))
        (is string= a (nami:synthdef-hash 'prop4-a 64))
        (is string= b (nami:synthdef-hash 'prop4-b 64))
        (is equal '((* 0.5d0 x)) (nami::ugen-body (nami::find-ugen 'inner)))))))

(define-test propagate-rejected-no-single-float-warning
  ;; 3b2 Task 4 fix round (as B3 for DEFPARAM-TYPE): a ugen redefinition
  ;; that propagation rejects gives no single-float warning; the same
  ;; literal in an accepted redefinition warns once.
  (with-propagation-scratch (:ugens (inner) :synthdefs (prop5-a))
    (with-scratch-synthdef-cache (cache)
      (let ((nami:*profile-overrides* '(:propagate :auto)))
        (eval '(nami:defugen inner ((x)) (* 0.5d0 x)))
        (nami::define-synthdef 'prop5-a '() '((out 0 (inner (%input 0)))) :internal t)
        (flet ((warnings (form)
                 (let ((ws '()))
                   (handler-bind ((nami:single-float-literal
                                    (lambda (w) (push w ws) (muffle-warning w))))
                     (handler-case (eval form)
                       (nami:ugen-propagation-error () :rejected)))
                   ws)))
          ;; A required second input breaks PROP5-A's call.
          (is equal '() (warnings '(nami:defugen inner ((x) (y)) (* 0.25f0 x y)))
              "a rejected redefinition warned")
          (is = 1 (length (getf (nami:ugen-metadata 'inner) :inputs)))
          (is = 1 (length (warnings '(nami:defugen inner ((x)) (* 0.25f0 x)))))
          (is equal '((* 0.25f0 x)) (nami::ugen-body (nami::find-ugen 'inner))))))))

(define-test propagate-drops-test-wrappers
  ;; The generated test wrappers of a ugen (UGEN-TEST/<U>, and one per SIMD
  ;; width), made as measurement makes them, are not dependents: a
  ;; redefinition with an extra required input succeeds, drops them (nothing
  ;; is built), and the next wrapper is made from the new ugen.
  (with-scratch-ugens (inner)
    (with-scratch-synthdef-cache (cache)
      (eval '(nami:defugen inner ((x)) (* 0.5d0 x)))
      (let ((wrappers (list (nami:ugen-test-synthdef 'inner)
                            (nami:ugen-test-synthdef 'inner :width 2))))
        (unwind-protect
             (progn
               (dolist (w wrappers) (true (nami::find-synthdef w nil)))
               (is = 1 (length (ir-ops (nami:synthdef-ir (first wrappers)) :input)))
               (multiple-value-bind (names runs)
                   (built-names (lambda () (eval '(nami:defugen inner ((x) (y)) (* x y)))))
                 (is equal '() names)
                 (is = 0 runs))
               (is = 2 (length (getf (nami:ugen-metadata 'inner) :inputs)))
               (dolist (w wrappers)
                 (false (nami::find-synthdef w nil) "~S is still registered" w))
               ;; The next wrappers have the new inputs: two audio inputs, and
               ;; four at width 2.
               (is = 2 (length (ir-ops (nami:synthdef-ir (nami:ugen-test-synthdef 'inner)) :input)))
               (is = 4 (length (ir-ops (nami:synthdef-ir (nami:ugen-test-synthdef 'inner :width 2))
                                       :input))))
          (dolist (w wrappers) (remhash w nami::*synthdefs*)))))))

;;; Redefining a parameter type (3b2 Task 3, [21]) propagates as a ugen's
;;; redefinition does: under :propagate :auto every synthdef that uses the
;;; type is compiled again from its source and built, all or nothing.

(defmacro with-param-type-scratch ((&rest names) &body body)
  `(unwind-protect (progn ,@body)
     (dolist (name ',names) (remhash (symbol-name name) nami::*param-types*))))

(define-test param-type-redefinition
  (with-propagation-scratch (:synthdefs (ptr-a ptr-b ptr-c ptr-d))
    (with-param-type-scratch (ptr-level)
      (with-scratch-synthdef-cache (cache)
        (let ((nami:*profile-overrides* '(:propagate :auto)))
          (eval '(nami:defparam-type ptr-level :range (0 1) :default 1/2 :units "x"))
          (nami::define-synthdef 'ptr-a '((level :type ptr-level)) '((out 0 level)))
          (nami::define-synthdef 'ptr-b '((level :type ptr-level :range (0 4))) '((out 0 level)))
          (nami::define-synthdef 'ptr-c '((level 1/2)) '((out 0 level)))
          (nami:build-synthdef 'ptr-a :block-size 64)
          (nami:build-synthdef 'ptr-b :block-size 64)
          (let ((a (nami:synthdef-hash 'ptr-a 64))
                (b (nami:synthdef-hash 'ptr-b 64))
                (c (nami:synthdef-hash 'ptr-c 64)))
            ;; The same definition again: nothing is compiled or built.
            (let ((before (nami::find-synthdef 'ptr-a)))
              (multiple-value-bind (names runs)
                  (built-names (lambda ()
                                 (eval '(nami:defparam-type ptr-level :range (0 1) :default 1/2
                                                                       :units "x"))))
                (is equal '() names)
                (is = 0 runs))
              (is eq before (nami::find-synthdef 'ptr-a)))
            ;; A new range and units: A takes both and is rebuilt; B keeps its
            ;; own range, takes the units and is compiled again, but its
            ;; code (and hash) is the same, so its cached library is used;
            ;; C does not use the type.
            (multiple-value-bind (names runs)
                (built-names (lambda ()
                               (eval '(nami:defparam-type ptr-level :range (0 2) :default 1/2
                                                                     :units "y"))))
              (is equal '("PTR-A") (mapcar #'symbol-name names) "built ~S" names)
              (is = 1 runs))
            (is equal '(0d0 2d0) (getf (first (nami:synthdef-param-info 'ptr-a)) :range))
            (is equal "y" (getf (first (nami:synthdef-param-info 'ptr-a)) :units))
            (is equal '(0d0 4d0) (getf (first (nami:synthdef-param-info 'ptr-b)) :range))
            (is equal "y" (getf (first (nami:synthdef-param-info 'ptr-b)) :units))
            (isnt string= a (nami:synthdef-hash 'ptr-a 64))
            (true (nami::cached-library (nami:synthdef-hash 'ptr-a 64)))
            (is string= b (nami:synthdef-hash 'ptr-b 64))
            (is string= c (nami:synthdef-hash 'ptr-c 64))
            ;; A change that breaks a dependent (a :bool takes no range, and
            ;; B declares one): an error naming it, and nothing changes.
            (let ((a (nami:synthdef-hash 'ptr-a 64))
                  (builds (nami::odin-build-count))
                  (m (handler-case (progn (eval '(nami:defparam-type ptr-level :base :bool)) nil)
                       (error (e) (princ-to-string e)))))
              (true (and m (search "PTR-LEVEL" m) (search "PTR-B" m) (search "range" m)) "~S" m)
              (false (and m (search "PTR-A" m)) "~S names PTR-A, which compiles" m)
              (is = builds (nami::odin-build-count))
              (is equal '(0d0 2d0) (getf (nami:find-param-type 'ptr-level) :range))
              (is eq :f64 (getf (nami:find-param-type 'ptr-level) :base))
              (is string= a (nami:synthdef-hash 'ptr-a 64))
              (is equal '(0d0 2d0) (getf (first (nami:synthdef-param-info 'ptr-a)) :range))))
          ;; Under :propagate :explicit the type changes for synthdefs
          ;; defined after it; existing ones keep the old one.
          (let ((nami:*profile-overrides* '(:propagate :explicit)))
            (multiple-value-bind (names runs)
                (built-names (lambda ()
                               (eval '(nami:defparam-type ptr-level :range (0 3) :default 1/2))))
              (is equal '() names)
              (is = 0 runs))
            (is equal '(0d0 3d0) (getf (nami:find-param-type 'ptr-level) :range))
            (is equal '(0d0 2d0) (getf (first (nami:synthdef-param-info 'ptr-a)) :range))
            (nami::define-synthdef 'ptr-d '((level :type ptr-level)) '((out 0 level)))
            (is equal '(0d0 3d0) (getf (first (nami:synthdef-param-info 'ptr-d)) :range))))))))

;;; 3b2 Task 4 (A, B1, B3, B5): a parameter type's failed propagation is a
;;; PARAM-TYPE-PROPAGATION-ERROR, a PROPAGATION-ERROR like
;;; UGEN-PROPAGATION-ERROR, with a failure per synthdef.

(defun param-type-propagation-error-of (thunk)
  (handler-case (progn (funcall thunk) nil)
    (nami::param-type-propagation-error (e) e)))

(define-test propagation-error-report
  ;; The parent condition prints its failures, as its two children do.
  (let ((text (princ-to-string
               (make-condition 'nami:propagation-error
                               :failures (list (list :kind :synthdef :name 'pr-synth :forms '((pr-ugen 1))
                                                     :error (make-condition 'nami:synth-compile-error
                                                                            :name 'pr-synth :form '(pr-ugen 1)
                                                                            :message "No such thing.")))))))
    (dolist (part '("1 dependent," "nothing was changed" "synthdef PR-SYNTH, at (PR-UGEN 1):" "No such thing."))
      (true (search part text) "~S not in ~A" part text))))

(define-test param-type-propagation-error-typed
  (dolist (name '("PROPAGATION-ERROR" "PROPAGATION-ERROR-FAILURES"
                  "PARAM-TYPE-PROPAGATION-ERROR" "PARAM-TYPE-PROPAGATION-ERROR-TYPE"
                  "PROPAGATION-LOAD-FAILED-KIND"))
    (is eq :external (nth-value 1 (find-symbol name :nami)) "~A is not exported" name))
  (true (subtypep 'nami:ugen-propagation-error 'nami::propagation-error))
  (true (subtypep 'nami::param-type-propagation-error 'nami::propagation-error))
  (with-propagation-scratch (:synthdefs (ptt-a ptt-b))
    (with-param-type-scratch (ptt-level)
      (with-scratch-synthdef-cache (cache)
        (let ((nami:*profile-overrides* '(:propagate :auto)))
          (eval '(nami:defparam-type ptt-level :range (0 1) :default 1/2))
          (nami::define-synthdef 'ptt-a '((level :type ptt-level)) '((out 0 level)))
          (nami::define-synthdef 'ptt-b '((level :type ptt-level :range (0 4))) '((out 0 level)))
          ;; A :bool takes no range, and PTT-B declares one: a compile failure.
          (let ((c (param-type-propagation-error-of
                    (lambda () (eval '(nami:defparam-type ptt-level :base :bool))))))
            (true c "no param-type-propagation-error")
            (when c
              (is eq 'ptt-level (nami::param-type-propagation-error-type c))
              (let ((failures (nami::propagation-error-failures c)))
                (is equal '(ptt-b) (mapcar (lambda (f) (getf f :name)) failures))
                (let ((f (first failures)))
                  (is eq :synthdef (getf f :kind))
                  (is equal '((level :type ptt-level :range (0 4))) (getf f :forms))
                  (true (typep (getf f :error) 'nami:synth-compile-error))))
              ;; B1: the report formats the forms on one line, whatever the
              ;; printer settings when it is printed.
              (let ((m (let ((*print-pretty* t) (*print-right-margin* 20) (*print-miser-width* nil))
                         (princ-to-string c))))
                (true (search "synthdef PTT-B, at (LEVEL :TYPE PTT-LEVEL :RANGE (0 4)):" m) "~A" m))))
          (is eq :f64 (getf (nami:find-param-type 'ptt-level) :base)))))))

(define-test param-type-propagation-build-failure
  ;; B5: a dependent whose Odin build fails. The error names it with its
  ;; build error and its parameter specs, and nothing changes. B3: the
  ;; rejected definition gives no single-float warning.
  (with-propagation-scratch (:synthdefs (ptb-a ptb-b))
    (with-param-type-scratch (ptb-level)
      (with-scratch-synthdef-cache (cache)
        (let ((nami:*profile-overrides* '(:propagate :auto)))
          (eval '(nami:defparam-type ptb-level :range (0 1) :default 1/2))
          (nami::define-synthdef 'ptb-a '((level :type ptb-level)) '((out 0 level)))
          (nami::define-synthdef 'ptb-b '((level 1/2)) '((out 0 level)))
          (let* ((a (nami:synthdef-hash 'ptb-a 64))
                 (warnings '())
                 (c (let ((nami::*synthdef-source-hook*
                            (lambda (name)
                              (and (eq name 'ptb-a)
                                   (format nil "ptb_probe := ptb_no_such_identifier~%")))))
                      (handler-bind ((nami:single-float-literal
                                       (lambda (w) (push w warnings) (muffle-warning w))))
                        (param-type-propagation-error-of
                         (lambda () (eval '(nami:defparam-type ptb-level :range (0 2.5f0)
                                                                         :default 1/2))))))))
            (true c "no param-type-propagation-error")
            (when c
              (let ((failures (nami::propagation-error-failures c)))
                (is equal '(ptb-a) (mapcar (lambda (f) (getf f :name)) failures))
                (let ((f (first failures)))
                  (is eq :synthdef (getf f :kind))
                  (is equal '((level :type ptb-level)) (getf f :forms))
                  (true (typep (getf f :error) 'nami:synth-build-error))
                  (when (typep (getf f :error) 'nami:synth-build-error)
                    (true (search "ptb_no_such_identifier"
                                  (nami:synth-build-error-output (getf f :error))))))))
            (is equal '() warnings "a rejected definition warned: ~A" warnings)
            (is equal '(0d0 1d0) (getf (nami:find-param-type 'ptb-level) :range))
            (is equal '(0d0 1d0) (getf (first (nami:synthdef-param-info 'ptb-a)) :range))
            (is string= a (nami:synthdef-hash 'ptb-a 64)))
          ;; The same definition accepted: the warning comes, once.
          (let ((warnings '()))
            (handler-bind ((nami:single-float-literal
                             (lambda (w) (push w warnings) (muffle-warning w))))
              (eval '(nami:defparam-type ptb-level :range (0 2.5f0) :default 1/2)))
            (is = 1 (length warnings))
            (is equal '(0d0 2.5d0) (getf (first (nami:synthdef-param-info 'ptb-a)) :range))))))))

;;; A ugen redefined with a different number of inputs after a parameter
;;; type uses it as its :convert (3b2 Task 3, [24]): the error names the
;;; parameter type and the ugen.

(define-test param-type-convert-arity-change
  (with-propagation-scratch (:synthdefs (pta-a pta-b))
    (with-param-type-scratch (pta-gain)
      (with-scratch-ugens (pta-conv)
        (with-scratch-synthdef-cache (cache)
          (let ((nami:*profile-overrides* '(:propagate :auto)))
            (eval '(nami:defugen pta-conv ((x)) (* 2d0 x)))
            (eval '(nami:defparam-type pta-gain :convert pta-conv))
            (nami::define-synthdef 'pta-a '((g :type pta-gain)) '((out 0 g)))
            ;; Under :auto, the propagation fails at PTA-A and names both.
            (let ((c (handler-case (progn (eval '(nami:defugen pta-conv ((x) (y)) (* x y))) nil)
                       (nami:ugen-propagation-error (e) e))))
              (true c "no ugen-propagation-error")
              (when c
                (let ((f (first (nami:ugen-propagation-error-failures c))))
                  (is eq 'pta-a (getf f :name))
                  (true (typep (getf f :error) 'nami:synth-compile-error))
                  (when (typep (getf f :error) 'nami:synth-compile-error)
                    (let ((m (nami:synth-compile-error-message (getf f :error))))
                      (true (and (search "PTA-GAIN" m) (search "PTA-CONV" m) (search "2 inputs" m))
                            "~S" m))))))
            (is = 1 (length (getf (nami:ugen-metadata 'pta-conv) :inputs))))
          ;; Under :explicit the new ugen is installed; a synthdef using the
          ;; type then is a compile error naming both.
          (let ((nami:*profile-overrides* '(:propagate :explicit)))
            (eval '(nami:defugen pta-conv ((x) (y)) (* x y)))
            (let ((m (handler-case (progn (nami::define-synthdef 'pta-b '((g :type pta-gain)) '((out 0 g)))
                                          nil)
                       (nami:synth-compile-error (e) (nami:synth-compile-error-message e)))))
              (true (and m (search "PTA-GAIN" m) (search "PTA-CONV" m) (search "2 inputs" m))
                    "~S" m))))))))

;;; A parameter type's :convert is a call of its ugen, so an input declared
;;; :width refuses the parameter's one channel, as in a call written out.

(define-test param-type-convert-width
  (with-propagation-scratch (:synthdefs (ptw-a ptw-b))
    (with-param-type-scratch (ptw-two ptw-one)
      (with-scratch-ugens (ptw-wide ptw-narrow)
        (with-scratch-synthdef-cache (cache)
          (eval '(nami:defugen ptw-wide ((x :expand nil :width 2)) (length x)))
          (eval '(nami:defugen ptw-narrow ((x :expand nil :width 1)) (* 3 (chan x 0))))
          (eval '(nami:defparam-type ptw-two :range (0 1) :default 1 :convert ptw-wide))
          (eval '(nami:defparam-type ptw-one :range (0 1) :default 1 :convert ptw-narrow))
          (let ((m (handler-case (progn (nami::define-synthdef 'ptw-a '((g :type ptw-two)) '((out 0 g))) nil)
                     (nami:synth-compile-error (e) (nami:synth-compile-error-message e)))))
            (true (and m (search "Input X of PTW-WIDE" m) (search ":width 2" m) (search "gives it 1" m))
                  "~S" m))
          ;; One channel is what a :width 1 input wants: as the call written out.
          (nami::define-synthdef 'ptw-a '((g :type ptw-one)) '((out 0 g)))
          (nami::define-synthdef 'ptw-b '((g :range (0 1) :default 1)) '((out 0 (ptw-narrow g))))
          (is equal (nami:synthdef-ir 'ptw-b) (nami:synthdef-ir 'ptw-a)))))))

;;; Graphviz export (compiler/graphviz.lisp).

(defun graphviz-lines (name)
  (uiop:split-string (with-output-to-string (s) (nami:synthdef-graphviz name s))
                     :separator '(#\Newline)))

(defun graphviz-node-line-p (line)
  (let ((trimmed (string-left-trim " " line)))
    (and (> (length trimmed) 2) (string= "\"n" trimmed :end2 2)
         (search "[label=" trimmed))))

(defun graphviz-node-id (line)
  "The id of the node a DOT node line declares (\"n<id>\" [label=...)."
  (let ((start (+ 2 (search "\"n" line))))
    (parse-integer line :start start :end (position #\" line :start start))))

(defun graphviz-cluster (lines i)
  "The line after LINES' `  subgraph cluster_I {` line, and the ids of the
node lines from there up to the cluster's closing `  }` line, in order."
  (let ((rest (rest (member (format nil "  subgraph cluster_~D {" i) lines :test #'string=))))
    (values (first rest)
            (loop for l in (rest rest)
                  until (string= l "  }")
                  when (graphviz-node-line-p l) collect (graphviz-node-id l)))))

(define-test graphviz-shape
  (define-test-tone)
  (let* ((lines (graphviz-lines 'test-tone))
         (ir (nami:synthdef-ir 'test-tone))
         (live (nami::live-nodes ir)))
    (true (and (>= (length (first lines)) 7) (string= "digraph" (first lines) :end2 7)))
    ;; One node line per live node, each id once.
    (is = (count t live) (count-if #'graphviz-node-line-p lines))
    (dolist (node ir)
      (is = (if (aref live (first node)) 1 0)
          (count-if (lambda (l) (and (graphviz-node-line-p l)
                                     (search (format nil "\"n~D\" [" (first node)) l)))
                    lines)))
    ;; One cluster per region: cluster_I's first line is its label, with
    ;; region I's kind, and its node lines are region I's nodes, in order.
    (let ((regions (nami:synthdef-regions 'test-tone)))
      (is = (length regions) (count-if (lambda (l) (search "subgraph cluster_" l)) lines))
      (loop for r in regions
            for i from 0
            do (multiple-value-bind (label ids) (graphviz-cluster lines i)
                 (is equal (format nil "    label=\"region ~D: ~(~A~)\";" i (getf r :kind)) label)
                 (is equal (getf r :nodes) ids))))
    ;; An edge for each operand of each live node. (Every :input node is in
    ;; its region's cluster: GRAPHVIZ-INPUT-IN-CLUSTER.)
    (is = (loop for node in ir when (aref live (first node))
                sum (length (nami::dot-edges node)))
        (count-if (lambda (l) (search " -> " l)) lines))
    (is equal lines (graphviz-lines 'test-tone))
    (is string= "}" (car (last lines 2)))))

(define-test graphviz-input-in-cluster
  ;; lpf's test wrapper reads its input (an :input node) in a per-sample
  ;; region: its node line is inside that cluster, not at top level.
  (with-scratch-synthdef-cache (cache)
    (let ((wrapper (nami:ugen-test-synthdef 'lpf)))
      (unwind-protect
           (let* ((lines (graphviz-lines wrapper))
                  (inputs (ir-ops (nami:synthdef-ir wrapper) :input)))
             (is = 1 (length inputs))
             (dolist (node inputs)
               (let* ((id (first node))
                      (line (format nil "    \"n~D\" [" id))
                      (at (position-if (lambda (l) (and (>= (length l) (length line))
                                                        (string= line l :end2 (length line))))
                                       lines))
                      (opening (and at (position-if (lambda (l) (search "  subgraph cluster_" l))
                                                    lines :end at :from-end t)))
                      (closing (and at (position "  }" lines :test #'string= :start at))))
                 (true at "no cluster node line for n~D" id)
                 (true (and opening closing
                            (null (position "  }" lines :test #'string= :start opening :end at))
                            (search "subgraph cluster_" (nth opening lines)))
                       "n~D is not inside a cluster" id)
                 (false (find-if (lambda (l) (let ((top (format nil "  \"n~D\" [" id)))
                                               (and (>= (length l) (length top))
                                                    (string= top l :end2 (length top)))))
                                 lines)
                        "n~D has a top-level node line" id))))
        (remhash wrapper nami::*synthdefs*)))))

(define-test graphviz-docstring-example
  ;; Every line of SYNTHDEF-GRAPHVIZ's docstring example other than "..."
  ;; is a line of the real output for its synthdef, in order.
  (nami:defsynth tone ((freq 220d0)) (out 0 (* 0.1d0 (lf-saw freq))))
  (unwind-protect
       (let* ((doc (documentation 'nami:synthdef-graphviz 'function))
              (example (loop for l in (uiop:split-string doc :separator '(#\Newline))
                             when (and (> (length l) 5) (string= "  ;; " l :end2 5))
                               collect (subseq l 5)))
              (lines (graphviz-lines 'tone)))
         (flet ((elided-p (e) (string= "..." (string-trim " " e))))
           (true (> (count-if-not #'elided-p example) 5))
           (let ((rest lines))
             (dolist (e example)
               (unless (elided-p e)
                 (let ((tail (member e rest :test #'string=)))
                   (true tail "~S is not in the output (in order)" e)
                   (setf rest (rest tail))))))))
    (remhash 'tone nami::*synthdefs*)))

(define-test graphviz-quoting
  ;; Ops such as :+ and :* and keywords are quoted; no label breaks the DOT.
  (define-test-tone)
  (let ((text (format nil "~{~A~%~}" (graphviz-lines 'test-tone))))
    (true (search " :*\\nw1 sample" text))
    (is string= "a\\\"b\\\\c\\n" (nami::dot-escape (format nil "a\"b\\c~%")))))

(define-test graphviz-dot-accepts
  (define-test-tone)
  (let ((dot (find-if #'probe-file '("/opt/homebrew/bin/dot" "/usr/bin/dot"))))
    (if dot
        (let ((text (with-output-to-string (s) (nami:synthdef-graphviz 'test-tone s))))
          (multiple-value-bind (out err code)
              (uiop:run-program (list dot "-Tsvg") :input (make-string-input-stream text)
                                                   :output :string :error-output :string
                                                   :ignore-error-status t)
            (is = 0 code "dot -Tsvg rejected the output: ~A" err)
            (true (search "<svg" out))))
        (skip "dot is not installed (looked for /opt/homebrew/bin/dot and /usr/bin/dot)"
          (true nil)))))

(define-test ugen-documentation
  ;; :description is the ugen's documentation, of the documentation type
  ;; NAMI:UGEN (spec note S7); NIL without one, and a redefinition without
  ;; one clears it. SETF sets it.
  (is eq :external (nth-value 1 (find-symbol "UGEN" :nami)))
  (with-scratch-ugens (doc-x doc-y)
    (eval '(nami:defugen doc-x (x) :description "Doubles." (* 2 x)))
    (is equal "Doubles." (documentation 'doc-x 'nami::ugen))
    (is equal "Doubles." (getf (nami:ugen-metadata 'doc-x) :description))
    (eval '(nami:defugen doc-y (x) (* 3 x)))
    (is eq nil (documentation 'doc-y 'nami::ugen))
    (eval '(nami:defugen doc-x (x) (* 2 x)))
    (is eq nil (documentation 'doc-x 'nami::ugen))
    (is equal "Doubles again." (setf (documentation 'doc-x 'nami::ugen) "Doubles again."))
    (is equal "Doubles again." (documentation 'doc-x 'nami::ugen))
    (is equal "Doubles again." (getf (nami:ugen-metadata 'doc-x) :description))
    (is eq nil (setf (documentation 'doc-x 'nami::ugen) nil))
    (is eq nil (documentation 'doc-x 'nami::ugen))
    ;; Not a ugen: NIL, and setting it is an error; a non-string is an error.
    (is eq nil (documentation 'no-such-ugen-here 'nami::ugen))
    (fail (setf (documentation 'no-such-ugen-here 'nami::ugen) "x"))
    (fail (setf (documentation 'doc-x 'nami::ugen) 42))
    ;; The ugen's documentation is its own: a function of the same name
    ;; keeps its docstring, and setting either leaves the other.
    (unwind-protect
         (progn
           (eval '(defun doc-x (x) "A function doubling X." (* 2 x)))
           (is equal "A function doubling X." (documentation 'doc-x 'function))
           (is equal "Doubles." (setf (documentation 'doc-x 'nami::ugen) "Doubles."))
           (is equal "A function doubling X." (documentation 'doc-x 'function))
           (setf (documentation 'doc-x 'function) "Still a function.")
           (is equal "Doubles." (documentation 'doc-x 'nami::ugen))
           (is equal "Still a function." (documentation 'doc-x 'function)))
      (fmakunbound 'doc-x))))

;;; LOAD-CHECK (spec, "Stability checks"): a statement of DEFSYNTH and DEFUGEN
;;; bodies, compiled to a :load-check node. Here the compile errors and the IR;
;;; the checks run in LOAD in measure-tests.lisp (the harness) and
;;; server-tests.lisp (the engine).

(defun define-checked-string ()
  "CHECKED-STRING: a finite-difference string of 20 segments of 1 cm, waves at 340
m/s, which is stable only while a wave crosses less than a segment in a sample."
  (nami:defsynth checked-string ()
    (load-check (< (* 340 (/ 1 (sample-rate))) 0.01d0)
                "dx ~A is below the minimum ~A" 0.01d0 (/ 340 (sample-rate)))
    (out 0 (fd-string (impulse-at-start) 340 0.01d0))))

(defun define-string-ugens ()
  "FD-STRING, the string without its check, and IMPULSE-AT-START, 1 at the node's
first sample and 0 after."
  (eval '(nami:defugen impulse-at-start ()
          (state (x 1))
          (let ((y x)) (setf x 0) y)))
  (eval '(nami:defugen fd-string (in (c :default 340) (dx :default 1/100))
          (state (u #(0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0))
                 (old #(0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0)))
          (let* ((k (/ c (* dx (sample-rate))))
                 (k2 (* k k)))
            (loop for i from 1 to 19
                  do (setf (aref old i)
                           (- (+ (* 2 (- 1 k2) (aref u i)) (* k2 (+ (aref u (- i 1)) (aref u (+ i 1)))))
                              (aref old i))))
            (setf (aref old 4) (+ (aref old 4) in))
            (loop for i from 1 to 19
                  do (let ((new (aref old i)))
                       (setf (aref old i) (aref u i)
                             (aref u i) new)))
            (aref u 13)))))

(defmacro with-checked-string (() &body body)
  "BODY with CHECKED-STRING and its ugens defined."
  `(with-propagation-scratch (:ugens (fd-string impulse-at-start) :synthdefs (checked-string))
     (define-string-ugens)
     (define-checked-string)
     ,@body))

(defun load-check-error (check &rest params)
  "The message of the compile error of a synthdef with the form CHECK and PARAMS,
or NIL."
  (let ((c (compile-error-of
            (lambda () (nami::define-synthdef 'lc-bad params `(,check (out 0 0d0)))))))
    (remhash 'lc-bad nami::*synthdefs*)
    (and c (nami:synth-compile-error-message c))))

(define-test load-check-errors
  (flet ((check (words check &rest params)
           (let ((message (apply #'load-check-error check params)))
             (true message "~S compiled" check)
             (dolist (word words)
               (true (search word message) "~S does not say ~S: ~A" check word message)))))
    ;; A test or an argument that LOAD does not know, naming it.
    (check '("test" "(< FREQ 100)") '(load-check (< freq 100) "x") '(freq 1))
    (check '("argument" "(* 2 FREQ)") '(load-check 1 "~A ~A" 5 (* 2 freq)) '(freq 1))
    (check '("argument" "FREQ") '(load-check 1 "~A" freq) '(freq :type :int :default 1))
    (check '("argument" "(LENGTH A)") '(load-check 1 "~A" (length a))
           '(a :type (array :max 4) :default #(1 2)))
    (dolist (form '((sample-time) (session-seconds) (node-elapsed) (node-elapsed :samples)
                    (sin-osc 100) (z1 1) (white-noise) (list 1 (sample-time))
                    (fb (y) (+ y 1)) (delay-n 1 0.01d0 :max 0.1d0)))
      (check (list "test" (prin1-to-string form)) `(load-check ,form "x"))
      (check (list "argument" (prin1-to-string form)) `(load-check 1 "~A" ,form)))
    ;; Directives.
    (loop for (control directive) in '(("~a" "~a") ("~D" "~D") ("x ~5A" "~5") ("x~%" "~%") ("x ~" "~")
                                       ("~A ~~~" "~") ("~:A" "~:"))
          do (check (list "~A and ~~" (format nil "not ~S" directive)) `(load-check 1 ,control 5)))
    ;; Their number.
    (check '("1 ~A" "0 arguments") '(load-check 1 "~A"))
    (check '("0 ~A" "1 argument") '(load-check 1 "x" 5))
    (check '("0 ~A" "1 argument") '(load-check 1 "~~A" 5))
    (check '("2 ~A" "3 arguments") '(load-check 1 "~A~~~A" 1 2 3))
    (check '("at most 8" "9") '(load-check 1 "~A~A~A~A~A~A~A~A~A" 1 2 3 4 5 6 7 8 9))
    (false (load-check-error '(load-check 1 "~A~A~A~A~A~A~A~A~~" 1 2 3 4 5 6 7 8)))
    ;; The message is a literal string, and one that C can hold.
    (check '("literal string" "MESSAGE") '(load-check 1 message))
    (check '("literal string" "5") '(load-check 1 5))
    (check '("null character") `(load-check 1 ,(format nil "a~Ab" (code-char 0))))
    (check '("LOAD-CHECK takes") '(load-check))
    (check '("LOAD-CHECK takes") '(load-check 1))
    ;; It has no value.
    (dolist (form '((load-check 1 "x") (+ 1 (load-check 1 "x")) (let ((a 1)) (load-check a "x"))
                    (let ((a (load-check 1 "x"))) a) (if t (load-check 1 "x"))))
      (let ((message (form-error form)))
        (true (and message (search "LOAD-CHECK" message) (search "no value" message)) "~S: ~A" form message)))
    ;; A body needs an OUT beside its checks.
    (let ((c (compile-error-of (lambda () (nami:defsynth lc-bad () (load-check 1 "x"))))))
      (true (and c (search "at least one (OUT bus signal)" (nami:synth-compile-error-message c))) "~A" c))
    ;; An error in the test is the test's.
    (check '("NO-SUCH-UGEN") '(load-check (no-such-ugen) "x")))
  (true (search "LOAD-CHECK" (definition-error '(nami:defugen load-check (x) x)))))

(define-test load-check-errors-in-ugens
  (with-scratch-ugens (lc-ugen lc-outer lc-array)
    ;; At the definition: what no call can make known.
    (dolist (form '((sample-time) (node-elapsed) z (sin-osc 100) (+ x z)))
      (let ((message (ugen-error `(nami:defugen lc-ugen (x) (state (z 0)) (load-check ,form "x") x))))
        (true (and message (search "test" message) (search (prin1-to-string form) message))
              "~S: ~A" form message)))
    (let ((message (ugen-error '(nami:defugen lc-ugen (x) (load-check x "x")))))
      (true (and message (search "no value" message)) "~A" message))
    ;; At a call: an input that the check reads and LOAD does not know.
    (eval '(nami:defugen lc-ugen (x (limit :default 2) (gain :default 1))
            (load-check (< limit 3) "limit ~A" limit)
            (* x gain)))
    (eval '(nami:defugen lc-outer (x top) (lc-ugen x :limit (* 2 top))))
    (flet ((message-of (form)
             (form-error form)))
      ;; X and GAIN take any signal: the check does not read them.
      (false (message-of '(lc-ugen (sin-osc freq) 1 x)))
      (loop for (form input) in '(((lc-ugen 1 freq) "LIMIT")
                                  ((lc-ugen 1 (list 1 freq)) "LIMIT")
                                  ((lc-ugen 1 (list 1 (list 1 freq))) "LIMIT")
                                  ((lc-ugen 1 (sample-time)) "LIMIT")
                                  ((lc-outer 1 freq) "TOP"))
            do (let ((message (message-of form)))
                 (true message "~S compiled" form)
                 (dolist (word (list input "(LOAD-CHECK (< LIMIT 3) \"limit ~A\" LIMIT)"))
                   (true (search word message) "~S does not say ~S: ~A" form word message)))))
    ;; An array input, by its elements or its length.
    (eval '(nami:defugen lc-array ((xs :type (array :max 4)))
            (load-check (> (length xs) 1) "x")
            (mix (channels xs))))
    (false (form-error '(lc-array #(1 2))))
    (let ((c (compile-error-of (lambda () (nami:defsynth lc-bad ((a :type (array :max 4) :default #(1 2)))
                                            (out 0 (lc-array a)))))))
      (true (and c (search "XS" (nami:synth-compile-error-message c))) "~A" c))))

(defun load-check-texts (name)
  "The messages of the checks of synthdef NAME, in the order LOAD runs them."
  (mapcar #'fourth (ir-ops (nami:synthdef-ir name) :load-check)))

(define-test load-check-ir
  (with-propagation-scratch (:ugens (lc-low lc-mid lc-wide) :synthdefs (lc-ir))
    (flet ((texts (&rest body)
             (nami::define-synthdef 'lc-ir '((freq 100d0)) body)
             ;; Whatever is in the IR is in the code.
             (is = (length (load-check-texts 'lc-ir))
                 (count-of "env.check_control = " (proc-text (emitted-source 'lc-ir) "load")))
             (load-check-texts 'lc-ir)))
      (is equal '() (texts '(out 0 freq)))
      (false (search "env.failed" (emitted-source 'lc-ir)))
      ;; In source order, also among the OUTs.
      (is equal '("a" "b" "c")
          (texts '(load-check 1 "a") '(out 0 freq) '(load-check 2 "b") '(out 1 freq) '(load-check 1 "c")))
      ;; Statements of a LET, a condition's chosen branch and a loop's DO.
      (is equal '("a" "b" "taken")
          (texts '(out 0 (let ((dx 1/2))
                           (load-check dx "a")
                           (let ((c 2)) (load-check c "b"))
                           (when (> dx 1) (load-check 0 "when"))
                           (if (< dx 1) (load-check 1 "taken") (load-check 0 "not taken"))
                           freq))))
      ;; Ugens, called from the synthdef and from another ugen; equal checks
      ;; are one, whoever makes them.
      (eval '(nami:defugen lc-low (x (limit :default 2)) (load-check (< limit 5) "low ~A" limit) (z1 x)))
      (eval '(nami:defugen lc-mid (x) (load-check 1 "mid") (+ (lc-low x) (lc-low (* 2 x) 3))))
      (is equal '("low ~A") (texts '(out 0 (lc-low freq))))
      (is equal '("low ~A") (texts '(out 0 (list (lc-low freq) (lc-low (* 2 freq))))))
      (is equal '("low ~A" "low ~A") (texts '(out 0 (list (lc-low freq) (lc-low freq 3)))))
      (is equal '("mid" "low ~A" "low ~A") (texts '(out 0 (list (lc-mid freq) (lc-low freq 3)))))
      ;; Also when nothing uses the ugen's value; a check is live in itself.
      (is equal '("low ~A") (texts '(out 0 (let ((y (lc-low freq))) freq))))
      (true (search "LOAD-CHECK \\\"low ~A" (with-output-to-string (s) (nami:synthdef-graphviz 'lc-ir s))))
      (is equal '("same") (texts '(load-check 1 "same") `(load-check 1 ,(coerce "same" 'simple-base-string))
                                 '(out 0 freq)))
      ;; One per channel of the test or an argument, the shorter wrapping, in a
      ;; synthdef and in ugens that are widened or inlined once per channel.
      (is equal '("a ~A" "a ~A") (texts '(load-check (list 1 2) "a ~A" 5) '(out 0 freq)))
      (is equal '("a ~A" "a ~A" "a ~A") (texts '(load-check (list 1 2) "a ~A" (list 5 6 7)) '(out 0 freq)))
      (is equal '("a" "a" "a") (texts '(load-check (list 1 (list 2 3)) "a") '(out 0 freq)))
      (is equal '("low ~A" "low ~A") (texts '(out 0 (lc-low freq (list 2 3)))))
      (is equal '("low ~A") (texts '(out 0 (lc-low (list freq 1) 3))))
      (eval '(nami:defugen lc-wide (x limit)
              (load-check (< limit 5) "wide ~A" limit)
              (mix (* x (list limit 1)))))
      (is equal '("wide ~A" "wide ~A") (texts '(out 0 (lc-wide freq (list 2 3))))))))

(define-test load-check-in-loops
  (with-propagation-scratch (:ugens (lc-do) :synthdefs (lc-loop))
    (nami:defsynth lc-loop ((freq 100))
      (out 0 (loop for i below 3
                   sum (let ((k (+ i 1))) (load-check (< k 9) "k ~A" k) (* k freq)))))
    (is = 3 (length (load-check-texts 'lc-loop)))
    (nami:defsynth lc-loop ((freq 100))
      (out 0 (loop for i below 1
                   sum (let () (load-check (< i 9) "i ~A" i) (* (+ i 1) freq)))))
    (is = 1 (length (load-check-texts 'lc-loop)))
    (eval '(nami:defugen lc-do (x)
            (loop for i below 3 do (load-check (< (* i (/ x (sample-rate))) 9) "i ~A" i))
            x))
    (nami:defsynth lc-loop () (out 0 (lc-do 5)))
    (is = 3 (length (load-check-texts 'lc-loop)))
    ;; In a runtime loop, one that does not read the index runs once.
    (nami:defsynth lc-loop ((n :type :int :range (0 4) :default 2))
      (out 0 (loop for i below n sum (let () (load-check (< (sample-rate) 9) "x") (f64 i)))))
    (is = 1 (length (load-check-texts 'lc-loop)))
    ;; A runtime loop's index is not known in LOAD.
    (let ((c (compile-error-of
              (lambda ()
                (nami:defsynth lc-loop ((n :type :int :range (0 4) :default 2))
                  (out 0 (loop for i below n sum (let () (load-check (< i 9) "x") (f64 i)))))))))
      (true (and c (search "(< I 9)" (nami:synth-compile-error-message c))) "~A" c))))
