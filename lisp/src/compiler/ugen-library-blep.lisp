(in-package #:nami)

;;;; The band-limited oscillators, SAW and PULSE. Each is its naive shape (LF-SAW
;;;; and LF-PULSE) plus a correction that turns every jump into a band-limited step
;;;; (a BLEP). The step's kernel is minimum-phase, so there is no latency, but the
;;;; output rings after an edge; its absolute integral, 2.362, bounds the output,
;;;; as the naive shape is within -1 and 1.
;;;;
;;;; At k samples after the first sample to follow an edge, which it follows by d
;;;; samples (0 to 1), the step from 0 to 1 still lacks r_k(d), a polynomial of
;;;; degree 6 in d for each k from 0 to 31 and nothing after that: the coefficients
;;;; below, computed by tools/blep-coefficients.lisp, are of d^j in row j.
;;;;
;;;; Each sample adds its corrections, c_0 for itself and c_1 to c_31 for the
;;;; samples after it, to a queue that moves up one place a sample:
;;;;
;;;;   c_k = w_0 a_0k + w_1 a_1k + ... + w_6 a_6k,    a_jk row j's k-th number,
;;;;   queue = (queue_1 + c_0, queue_2 + c_1, ..., queue_31 + c_30, c_31),
;;;;   y = naive + queue_0.
;;;;
;;;; The weight w_j of a step by H at a distance d is -H d^j. A ramp that rises by h
;;;; a sample lags too, by h r_k averaged over d, the integral of the polynomial:
;;;; a weight of -h / (j + 1). (Without it the output has an offset that follows the
;;;; frequency.)
;;;;
;;;; Where the edges are is in the comments at SAW and PULSE. The polynomials fit least
;;;; well at d = 0 and 1, where a step is 110 dB from the exact one; within, 120 to 140.
;;;;
;;;; Both oscillators hold FREQ between 0 and Nyquist and PULSE holds WIDTH between
;;;; 0 and 1, so the bound above is true of any finite input.

(eval-when (:compile-toplevel :load-toplevel :execute)
;; Coefficients: written by tools/blep-coefficients.lisp; do not edit.
(defparameter *blep-coefficients*
  '((1.0000000107527534d0 0.9983767913018655d0 0.9467027976741179d0
     0.6248244234147711d0 0.0062517176071715105d0 -0.1892593651040972d0
     0.10202980514648663d0 0.01399309659384315d0 -0.07045087889488501d0
     0.0668158253984001d0 -0.032621918353969354d0 -0.0030690209235656684d0
     0.024044254329044362d0 -0.027500944292387936d0 0.01932674933801179d0
     -0.007634406921869564d0 -0.0014910073814926891d0 0.005833617725308561d0
     -0.0060629065235391815d0 0.004230450822221213d0 -0.0020650700474844808d0
     5.392288028037269d-4 2.1776682077644203d-4 -4.314454746595642d-4
     3.756461802313003d-4 -2.4342381145134778d-4 1.2898970704501125d-4
     -5.764384703445957d-5 2.2229413878291346d-5 -7.897663055875475d-6
     3.123820632965217d-6 -1.5475387359232981d-6)
    (-8.986674904873164d-7 -0.007743182366201984d0 -0.13647762894986046d0
     -0.5322493627057935d0 -0.5510674687188408d0 0.18758637227797828d0
     0.1806857646650352d0 -0.2446025849645284d0 0.1265465738707151d0
     0.01662236678995407d0 -0.0997771160553642d0 0.1087178191901712d0
     -0.06961656113393969d0 0.018266879282568056d0 0.019618030614194416d0
     -0.03489476933788158d0 0.03159902050211941d0 -0.019395331734267086d0
     0.006954259993887406d0 0.0011961233231566088d0 -0.004507979218197972d0
     0.004546640487812523d0 -0.0032297674897091596d0 0.0018004954479983579d0
     -7.775952406565021d-4 2.1866605097157655d-4 1.0375320888277912d-5
     -6.52752246962013d-5 5.404626153526418d-5 -3.055430456641837d-5
     1.276147349313571d-5 -2.1286410103841046d-6)
    (-2.091524721887312d-5 -0.015346034314083918d0 -0.13709149259618045d0
     -0.19864750155016422d0 0.24455403099098452d0 0.31336545094214463d0
     -0.28449554445937597d0 0.02159606123852531d0 0.16365754826847606d0
     -0.19278773781451353d0 0.11633895184979827d0 -0.013976564760050797d0
     -0.0582076434660691d0 0.0816369348019354d0 -0.06638413193549571d0
     0.0342728510512716d0 -0.004527802069052853d0 -0.013109415434622393d0
     0.018107002975459422d0 -0.015019480761665047d0 0.009122348138062742d0
     -0.003916874028087415d0 6.87084839387823d-4 7.396545353217866d-4
     -0.0010396242997915365d0 8.41542746497343d-4 -5.354655083857086d-4
     2.900695077766691d-4 -1.403773499040984d-4 6.418988865392549d-5
     -2.9281983982691486d-5 1.5953310084456638d-5)
    (-1.9952712428939682d-4 -0.017269133334120224d0 -0.05763390146821039d0
     0.05897939809015997d0 0.1703724218996233d0 -0.1587632549227404d0
     -0.09857079123625413d0 0.199522316880769d0 -0.12804332725568365d0
     0.0020457504497195227d0 0.08640649007159078d0 -0.10765192374962654d0
     0.07745016621682248d0 -0.028201337891810854d0 -0.012929539785087865d0
     0.033446216783848716d0 -0.034432680688684006d0 0.024132198287188572d0
     -0.011343411131748532d0 0.0016009222951330515d0 0.0034479626503427178d0
     -0.004712370930734373d0 0.003936163726888187d0 -0.0025587673036421643d0
     0.0013572308275022935d0 -5.776880151357783d-4 1.7550408339180815d-4
     -1.2697992218409915d-5 -2.847673832824573d-5 2.4344393883971276d-5
     -1.4251102073093004d-5 -1.9966816143500163d-6)
    (-4.2037382754271223d-4 -0.00813167236171541d0 -0.005319049039931896d0
     0.05777890527172199d0 -0.023777457164650285d0 -0.09856043871300897d0
     0.11879250936022244d0 -0.016311769425729174d0 -0.08120848725010398d0
     0.10815854026876273d0 -0.07317985561930986d0 0.015365928875691562d0
     0.030908318433750484d0 -0.05034636906362495d0 0.04531818641618739d0
     -0.027261973884197814d0 0.007994492674477502d0 0.005297879261339739d0
     -0.010886482853634626d0 0.010648300101207417d0 -0.007602625731727258d0
     0.004180169492479469d0 -0.0016205725813925004d0 1.7474021837206807d-4
     4.137931702604699d-4 -5.096801099144421d-4 4.030509646094887d-4
     -2.637646904827614d-4 1.525133631047673d-4 -8.187573529267157d-5
     4.7323606653422966d-5 -2.2106405111144905d-5)
    (-4.767674327119915d-4 -0.005363322966995831d0 0.015237744903270106d0
     0.002944852548430674d0 -0.04697819864874063d0 0.048938778428044304d0
     0.00909399446905661d0 -0.06243044214263345d0 0.06600386746129695d0
     -0.031131124014005036d0 -0.010786297558961091d0 0.036813013657363655d0
     -0.04071889222557163d0 0.028680770429013056d0 -0.011211150793027931d0
     -0.00320275607601591d0 0.010773106488310997d0 -0.011899774196408502d0
     0.009150461828835383d0 -0.005251263800321929d0 0.001979729265702804d0
     1.8523406192300033d-5 -8.654697028429044d-4 9.865979053914416d-4
     -7.856649471640122d-4 5.165318002699715d-4 -2.96655373702868d-4
     1.5654688783262177d-4 -7.83272612254926d-5 3.993494092445234d-5
     -2.4424071474209704d-5 5.991105612739997d-6)
    (-5.049053533107638d-4 0.0021796250198236585d0 -5.938220861806011d-4
     -0.007380004131975987d0 0.011386396661601789d0 -0.0012772442768262462d0
     -0.01354412581579679d0 0.01778370239065556d0 -0.009689737836659199d0
     -0.002346178219576979d0 0.010551723392379865d0 -0.01215582561033087d0
     0.008639803579722447d0 -0.0032091480376930034d0 -0.0013728409630892732d0
     0.0037841792364806353d0 -0.004081784441742665d0 0.0030780681578116607d0
     -0.0016885136961770691d0 5.298529650898057d-4 1.649125180652584d-4
     -4.375964568851176d-4 4.4338125205831765d-4 -3.3564788975438834d-4
     2.127990077921699d-4 -1.1696156259739275d-4 5.655769834476816d-5
     -2.5004418944616608d-5 1.0493213552926928d-5 -5.0187749071754526d-6
     3.199722376568189d-6 5.835900045236709d-6))
  "The polynomials r_k(d): row j has the coefficients of d^j, for k from 0 to 31.")
;; End of the coefficients
) ; EVAL-WHEN

(defmacro define-blep-ugen (name (freq &rest inputs) (&rest options)
                            &key state bindings naive falls rises slope updates)
  "Defines the oscillator NAME, with the inputs FREQ and INPUTS and DEFUGEN's OPTIONS,
whose output is the form NAIVE with its jumps, and its slope, band-limited (see the file
comment). FALLS and RISES are lists of (count distance), two variables each: a jump by 2
down or up, if COUNT is 1, that this sample follows by DISTANCE samples; when COUNT is 0,
DISTANCE must be 0. SLOPE is the variable of the rise over the last sample, in units of
2, if there is one.

The ugen has the phase: PHASE, STEP and WRAP are state, and DT and NEXT bound (see below).
NAIVE and the edges see these, the variables of STATE as the sample before left them, and
those of BINDINGS, as in LET*. UPDATES are STATE's SETFs."
  (let* ((edges (append falls rises))
         (powers (loop for (nil distance) in edges   ; (d^1 d^2 ... d^6), variables
                       collect (cons distance (loop for j from 2 below (length *blep-coefficients*)
                                                    collect (intern (format nil "~A^~D" distance j)))))))
    (flet ((sum (forms) (reduce (lambda (a b) `(+ ,a ,b)) forms))
           (terms (edges j)
             (loop for (count distance) in edges
                   collect (if (zerop j) count (nth (1- j) (assoc distance powers))))))
      `(defugen ,name (,freq ,@inputs)
         ,@options
         (state (phase 0d0) (step 0d0) (wrap 0d0) ,@state)
         (let* ((dt (min (max (/ ,(first freq) (sample-rate)) 0d0) 0.5d0))
                ,@bindings
                ,@(loop for (distance . higher) in powers
                        append (loop for power in higher
                                     for before = distance then last
                                     for last = power
                                     collect `(,power (* ,before ,distance))))
                (next (+ phase dt))
                (corrections
                  ,(sum (loop for row in *blep-coefficients*
                              for j from 0
                              for down = (sum (terms falls j))
                              for up = (append (terms rises j)
                                               (when slope
                                                 (list (if (zerop j) slope `(* ,slope ,(/ (float (1+ j) 1d0)))))))
                              collect `(* (* 2d0 ,(if up `(- ,down ,@up) down)) (list ,@row)))))
                (queue (fb (queue)
                         (+ (list ,@(loop for k from 1 to 31 collect `(chan queue ,k)) 0d0) corrections)))
                (y (+ ,naive (chan queue 0))))
           (setf step dt)
           (setf wrap (>= next 1d0))
           ,@updates
           (setf phase (- next (floor next)))
           y)))))

(defun make-blep-reference (sr edges)
  "A reference closure (see DEFUGEN), at the sample rate SR, of a ugen of
DEFINE-BLEP-UGEN. EDGES is a function of the phase, the step, the wrap and the inputs
after FREQ, all doubles, that returns NAIVE, FALLS and RISES, as lists of (count
distance), and SLOPE, and makes the UPDATES."
  (declare (type function edges))
  (let ((sr (coerce sr 'double-float))
        (phase 0d0) (step 0d0) (wrap 0d0)
        (queue (make-array 33 :element-type 'double-float :initial-element 0d0))
        (rows (mapcar (lambda (row) (coerce row '(simple-array double-float (*)))) *blep-coefficients*)))
    (declare (type double-float sr phase step wrap))
    (flet ((total (edges)
             ;; The sum of count and of the powers of distance, one for each row.
             (let ((sums (mapcar #'first edges)) (powers (mapcar #'second edges)))
               (loop repeat (length rows)
                     collect (if edges (reduce #'+ sums) 0d0)
                     do (setf sums powers
                              powers (mapcar (lambda (power edge) (* power (second edge))) powers edges))))))
      (lambda (inputs)
        (destructuring-bind (freq . others) (mapcar (lambda (x) (coerce x 'double-float)) inputs)
          (multiple-value-bind (naive falls rises slope) (apply edges phase step wrap others)
            (declare (type double-float naive slope))
            (let* ((weights (loop for fall of-type double-float in (total falls)
                                  for rise of-type double-float in (total rises)
                                  for j from 1
                                  collect (* 2d0 (- fall rise (* slope (/ 1d0 j))))))
                   (dt (min (max (/ (the double-float freq) sr) 0d0) 0.5d0))
                   (next (+ phase dt)))
              (dotimes (k 32)
                (setf (aref queue k)
                      (+ (aref queue (1+ k))
                         (the double-float
                              (reduce #'+ (mapcar (lambda (weight row)
                                                    (* (the double-float weight)
                                                       (aref (the (simple-array double-float (*)) row) k)))
                                                  weights rows))))))
              (setf step dt
                    wrap (if (>= next 1) 1d0 0d0)
                    phase (- next (ffloor next)))
              (+ naive (aref queue 0)))))))))

;;; The phase p, as in LF-SAW: after each sample p += dt, then p -= floor(p), with
;;; dt = freq / sr. WRAP is 1 when that took it past 1, so at the next sample, STEP
;;; being the dt of the way there, the wrap was p / STEP samples ago. At the first
;;; sample WRAP and STEP are 0: it is no edge, and no ramp led there.

;; A step by -2 at each wrap, on a ramp that rises by 2 STEP a sample.
(define-blep-ugen saw ((freq :range (0 (:nyquist 1)) :default 440d0 :units "Hz"))
    (:reference (lambda (sr)
                  (make-blep-reference
                   sr (lambda (phase step wrap)
                        (declare (type double-float phase step wrap))
                        (values (- (* 2d0 phase) 1d0)
                                (list (list wrap (if (= wrap 0) 0d0 (/ phase step))))
                                '()
                                step))))
     :characteristic (:fundamental freq)
     :description "Band-limited sawtooth, rising: no aliasing to speak of, and no latency. Its edges ring, so it peaks at up to 1.43. FREQ is held between 0 and Nyquist. LF-SAW is the naive shape, for modulation."
     :output-range (-2.4d0 2.4d0))
  :bindings ((ago (select wrap (/ phase step) 0d0)))
  :naive (- (* 2d0 phase) 1d0)
  :falls ((wrap ago))
  :slope step)

;; The level is phase < width, at every instant: between two samples both move in a
;; straight line, the phase by STEP and the width from BEFORE to HELD. So phase - width
;; does too, by STEP - (HELD - BEFORE), and where it is now x and passed 0 on the way,
;; that was x / (STEP - (HELD - BEFORE)) samples ago: AGO. HIGH is the level now, LAST that
;; of the sample before (2 at the first sample, which is no edge). The edges on the way:
;;
;; - Without a wrap, phase - width is one straight line, and passes 0 once if HIGH and
;;   LAST differ, and not at all if they are equal: a fall when the phase overtook the
;;   width, a rise when the width overtook the phase.
;; - With a wrap (one at most, as STEP is at most 1/2) there are two lines. The first ends
;;   at the wrap, with the phase at 1 and so not below the width: a fall on the way if
;;   LAST is 1, with x = 1 + phase - width, else nothing. At the wrap the phase is 0: a
;;   rise. The second starts there, high: a fall if HIGH is 0, else nothing. When the
;;   width is 0 or 1 at the wrap, a fall is there too, and cancels the rise.
;;
;; That is all of them. Three edges need a width that falls by more than 1 - STEP; and
;; with a constant width one of the two falls is always missing.
(define-blep-ugen pulse ((freq :range (0 (:nyquist 1)) :default 440d0 :units "Hz")
                         (width :range (0d0 1d0) :default 0.5d0))
    (:reference (lambda (sr)
                  (let ((last 2d0) (before 0d0))
                    (declare (type double-float last before))
                    (make-blep-reference
                     sr (lambda (phase step wrap width)
                          (declare (type double-float phase step wrap width))
                          (let* ((width (min (max width 0d0) 1d0))
                                 (rate (abs (- step (- width before))))
                                 (high (if (< phase width) 1d0 0d0))
                                 (rise (if (= wrap 1) 1d0 (if (and (= last 0) (= high 1)) 1d0 0d0)))
                                 (early (if (= wrap 1) last 0d0))
                                 (fall (if (or (= wrap 1) (= last 1)) (- 1d0 high) 0d0)))
                            (declare (type double-float width rate high rise early fall))
                            (flet ((ago (x)
                                     (declare (type double-float x))
                                     (if (< (abs x) rate) (/ (abs x) rate) 1d0)))
                              (setf last high
                                    before width)
                              (values (- (* 2d0 high) 1d0)
                                      (list (list early (if (= early 0) 0d0 (ago (+ phase (- 1d0 width)))))
                                            (list fall (if (= fall 0) 0d0 (ago (- phase width)))))
                                      (list (list rise (cond ((= rise 0) 0d0)
                                                             ((= wrap 0) (ago (- phase width)))
                                                             ((< phase step) (/ phase step))
                                                             (t 1d0))))
                                      0d0)))))))
     :characteristic (:fundamental freq)
     :description "Band-limited pulse wave, 1 for the first WIDTH of each period, else -1: no aliasing to speak of, also when WIDTH moves, and no latency. Its edges ring, so it peaks at about 1.43, and higher, but below 2.4, where the pulse or the gap is only a few samples long. FREQ is held between 0 and Nyquist, WIDTH between 0 and 1. LF-PULSE is the naive shape, for modulation."
     :output-range (-2.4d0 2.4d0))
  :state ((last 2d0) (before 0d0))
  :bindings ((held (min (max width 0d0) 1d0))
             (high (< phase held))
             (rate (abs (- step (- held before))))
             (x (abs (- phase held)))
             (crossed (select (< x rate) (/ x rate) 1d0))
             (rise (select wrap 1d0 (< last high)))
             (rose (select rise
                           (select wrap (select (< phase step) (/ phase step) 1d0) crossed)
                           0d0))
             (early (select wrap last 0d0))
             (x-early (+ phase (- 1d0 held)))
             (fell-early (select early (select (< x-early rate) (/ x-early rate) 1d0) 0d0))
             (fall (select (max wrap (= last 1d0)) (- 1d0 high) 0d0))
             (fell (select fall crossed 0d0)))
  :naive (- (* 2d0 high) 1d0)
  :falls ((early fell-early) (fall fell))
  :rises ((rise rose))
  :updates ((setf last high)
            (setf before held)))
