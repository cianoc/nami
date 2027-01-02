(in-package #:nami-sound/tests)

;;;; Regions, labels, marks, loops and exactness follow segment maps. These are
;;;; the named cases; reference-model-tests.lisp covers random chains of edits.

(defun silent-sound (n &key (rate 1000) (channels 1) metadata)
  (make-sound-from-arrays (loop repeat channels
                                collect (make-array n :element-type 'double-float :initial-element 0.0d0))
                          :sample-rate rate :format :f64 :metadata metadata))

(defun marked-sound (n name &rest options)
  "N silent frames, all in a region called NAME."
  (add-region (apply #'silent-sound n options) name (fr 0) (fr n)))

(defun looped-sound (n &rest loops)
  "N silent frames with a file loop for each (START END) in LOOPS."
  (silent-sound n :metadata (list :loops (loop for (start end) in loops
                                               collect (list :mode :forward :start start :end end :count 0)))))

(defun exact-sound (n &key (bits 16) (channels 1) (seed 1))
  "N random frames that are exact at BITS bits, and known to be."
  (let ((rng (sb-ext:seed-random-state seed)))
    (nami-sound::%derive-sound
     (make-sound-from-arrays (loop repeat channels collect (code-samples n rng bits))
                             :sample-rate 1000 :format :f64)
     '(:test-exact) (list (list)) :op-kind :local :exact-bits bits
     :op-fn (lambda (in start end) (declare (ignore start end)) in))))

(defun float-sound (n &key (channels 1))
  "N frames that are exact at no depth."
  (make-sound-from-arrays (loop repeat channels
                                collect (make-array n :element-type 'double-float :initial-element 0.1d0))
                          :sample-rate 1000 :format :f64))

(defun written-error (s bits)
  "Writes S at BITS and returns the largest difference on reading it back: zero
if it wasn't dithered."
  (let ((path (make-temp-audio-path "segment-map" "wav")))
    (unwind-protect
         (progn (write-sound s path :bit-depth (ecase bits (8 :pcm8) (16 :pcm16) (24 :pcm24)))
                (getf (compare-sounds s (read-sound path :format :f64)) :max-abs-diff))
      (when (probe-file path) (delete-file path)))))

(defun region-rows (s)
  (mapcar (lambda (r) (list (region-name r) (region-start r) (region-end r) (region-channels r)))
          (sound-regions s)))

;;; Overlapping copies

(define-test overlapping-copies-stay-apart-tests
  :parent nami-sound/tests
  ;; A cut longer than the distance between two copies shortens both.
  (let* ((v (add-label (marked-sound 1000 :v) :lv (fr 0) :end (fr 1000)))
         (echo (overlay v v :at (fr 100)))
         (after (cut echo (fr 500) (fr 700))))
    (is equal '((:v 0 1000) (:v 100 1100)) (region-spans echo))
    (is equal '((:v 0 800) (:v 100 900)) (region-spans after))
    (is equal '((:lv 0 800) (:lv 100 900)) (label-spans after)))
  (let ((echo (iterate (marked-sound 96000 :verse :rate 48000) 2 :delay (fr 4800) :gain-decay 0.5d0)))
    (is equal '((:verse 0 84000) (:verse 4800 88800)) (region-spans (cut echo (fr 40000) (fr 52000)))))
  ;; Copies of copies stay apart too.
  (let* ((v (marked-sound 1000 :v))
         (four (overlay (overlay v v :at (fr 100)) (overlay v v :at (fr 100)) :at (fr 50))))
    (is equal '((:v 0 700) (:v 50 750) (:v 100 800) (:v 150 850))
        (region-spans (cut four (fr 500) (fr 800)))))
  ;; A mixed-in copy never joins the original, even where their positions line up.
  (let* ((v (marked-sound 100 :v))
         (halves (overlay (trim v (fr 0) (fr 50)) (trim v (fr 50) (fr 100)) :at (fr 50))))
    (is equal '((:v 0 50) (:v 50 100)) (region-spans halves)))
  ;; Copies end to end: a cut across the join is a jump in REPEAT, so one region
  ;; goes on if the source moved forward; in ITERATE they're separate copies.
  (let ((v (marked-sound 1000 :v)))
    (is equal '((:v 0 800)) (region-spans (cut (repeat v 2) (fr 400) (fr 1600))))
    (is equal '((:v 0 400) (:v 400 800))
        (region-spans (cut (iterate v 2 :gain-decay 0.5d0) (fr 400) (fr 1600))))
    (is equal '((:v 0 400) (:v 400 800))
        (region-spans (cut (overlay v v :at (fr 1000)) (fr 400) (fr 1600))))))

;;; Edits after cuts

(define-test edits-after-cuts-tests
  :parent nami-sound/tests
  (let* ((s (add-label (add-region (silent-sound 1000) :r (fr 0) (fr 1000)) :l (fr 0) :end (fr 1000)))
         (c (cut s (fr 400) (fr 600))))
    ;; Putting the cut piece back restores one region.
    (let ((back (insert c (trim s (fr 400) (fr 600)) (fr 400))))
      (is equal '((:r 0 1000)) (region-spans back))
      (is equal '((:l 0 1000)) (label-spans back))
      (true (soundp (gain back -1.0d0 :region :r))))
    ;; 699 to 500 is a jump backward.
    (let ((joined (join-sounds (list (trim c (fr 0) (fr 500)) (trim s (fr 500) (fr 1000))))))
      (is equal '((:r 0 500) (:r 500 1000)) (region-spans joined))
      (is equal '((:l 0 500) (:l 500 1000)) (label-spans joined)))
    ;; The gap left by a cut is remembered through a reversal, forward and backward.
    (is equal '((:r 0 1000))
        (region-spans (insert (reverse-sound c) (reverse-sound (trim s (fr 400) (fr 600))) (fr 400))))
    (is equal '((:r 0 400) (:r 400 600) (:r 600 1000))
        (region-spans (insert (reverse-sound c) (trim s (fr 400) (fr 600)) (fr 400)))))
  ;; One reversed frame is the same frame, so it doesn't break a region.
  (is equal '((:r 0 100))
      (region-spans (reverse-sound (marked-sound 100 :r) :region (span 50 51) :crossfade 0)))
  (is equal '((:r 0 50) (:r 50 52) (:r 52 100))
      (region-spans (reverse-sound (marked-sound 100 :r) :region (span 50 52) :crossfade 0)))
  ;; A last piece of one sample counts.
  (is equal '((:r 0 51))
      (region-spans (cut (marked-sound 100 :r) (fr 50) (fr 99))))
  (is equal '((:r 9 10)) (region-spans (trim (add-region (silent-sound 100) :r (fr 19) (fr 40))
                                             (fr 10) (fr 20)))))

(define-test joining-a-sound-to-its-own-copy-is-ambiguous-tests
  :parent nami-sound/tests
  (let ((twice (join-sounds (list (marked-sound 100 :verse) (marked-sound 50 :other)))))
    (true (soundp (gain twice -1.0d0 :region :verse))))
  (let* ((s (marked-sound 100 :verse))
         (twice (join-sounds (list s (gain s -3.0d0))))
         (message nil))
    (is equal '((:verse 0 100) (:verse 100 200)) (region-spans twice))
    (dolist (use (list (lambda () (find-region twice :verse))
                       (lambda () (resolve-region twice :verse))
                       (lambda () (copy twice :verse))
                       (lambda () (gain twice -1.0d0 :region :verse))))
      (handler-case (progn (funcall use) (setf message nil))
        (invalid-region (c) (setf message (princ-to-string c))))
      ;; The error lists both matches.
      (true (and message (search "(:VERSE 0 100)" message) (search "(:VERSE 100 200)" message))
          "Expected both matches in ~S" message))
    (is = 0 (region-start (handler-bind ((invalid-region #'use-first)) (find-region twice :verse))))
    ;; A region or a span picks another one.
    (is = 100 (sound-frames (copy twice (second (sound-regions twice)))))))

;;; What annotations keep

(define-test annotations-keep-their-details-tests
  :parent nami-sound/tests
  (let* ((s (add-region (silent-sound 100 :channels 2) :r (fr 20) (fr 60) :text "words" :channels '(1)))
         (s (add-region s :dot (fr 30) (fr 30) :text "dot"))
         (s (add-label s :here (fr 40) :text "point"))
         (s (add-label s :l (fr 25) :end (fr 45) :text "span"))
         (s (add-mark s :m (fr 35) :text "hit"))
         (s (add-mark s :end (fr 100))))
    (dolist (edited (list (cut s (fr 0) (fr 10))
                          (trim s (fr 10) (fr 100))
                          (reverse-sound (trim (reverse-sound s) (fr 0) (fr 90)))))
      (is equal '((:r 10 50 (1)) (:dot 20 20 nil)) (region-rows edited))
      (is equal '("words" "dot") (mapcar #'region-text (sound-regions edited)))
      (is equal '((:l 15 35) (:here 30 30)) (label-spans edited))
      (is equal '("span" "point") (mapcar #'label-text (sound-labels edited)))
      (is equal "hit" (mark-text (find-mark edited :m)))
      (is = 25 (mark-position (find-mark edited :m))))
    ;; A mark at the very end follows the last sample.
    (is = 90 (mark-position (find-mark (cut s (fr 0) (fr 10)) :end)))
    (is = 0 (mark-position (find-mark (reverse-sound s) :end)))
    (is equal '() (remove :end (sound-marks (trim s (fr 0) (fr 90))) :key #'mark-name :test-not #'eq)))
  ;; Two sources that put the same mark or point on one position give one of it.
  (let* ((s (add-region (add-label (add-mark (silent-sound 50) :m (fr 50)) :l (fr 50)) :p (fr 50) (fr 50)))
         (mirrored (join-sounds (list s (reverse-sound s)))))
    (is equal '(50) (mapcar #'mark-position (sound-marks mirrored)))
    (is equal '((:l 50 50)) (label-spans mirrored))
    (is equal '((:p 50 50)) (region-spans mirrored)))
  ;; The dedup compares annotations, not names.
  (let ((s (add-mark (add-mark (silent-sound 50) :m (fr 10)) :m (fr 10))))
    (is = 2 (length (sound-marks (cut s (fr 20) (fr 30))))))
  ;; A region operation joins labels again on both sides.
  (is equal '((:l 10 90))
      (label-spans (gain (add-label (silent-sound 100) :l (fr 10) :end (fr 90)) -6.0d0
                         :region (span 30 50) :crossfade 0))))

;;; Channels

(define-test channel-limited-regions-follow-their-channels-tests
  :parent nami-sound/tests
  (let* ((s (make-sound-from-arrays (list (make-array 100 :element-type 'double-float :initial-element 0.25d0)
                                          (make-array 100 :element-type 'double-float :initial-element 0.5d0))
                                    :sample-rate 1000 :format :f64))
         (s (add-region (add-region s :right (fr 10) (fr 50) :channels '(1)) :all (fr 0) (fr 100)))
         (parts (split-channels s)))
    ;; Splitting: each part has only its own regions, now on its only channel.
    (is equal '((:all 0 100 nil)) (region-rows (first parts)))
    (is equal '((:all 0 100 nil) (:right 10 50 nil)) (region-rows (second parts)))
    ;; The region of the split part still selects its audio.
    (let ((quieter (sound-samples (gain (second parts) -6.0d0 :region :right :crossfade 0))))
      (true (< (aref (aref quieter 0) 20) 0.3d0))
      (is = 0.5d0 (aref (aref quieter 0) 60)))
    (fail (gain (first parts) -6.0d0 :region :right :crossfade 0) invalid-region)
    ;; Gain on a channel-limited region leaves the other channel alone.
    (let* ((quieter (gain s -6.0d0 :region :right :crossfade 0))
           (samples (sound-samples quieter)))
      (is = 0.25d0 (aref (aref samples 0) 20))
      (true (< (aref (aref samples 1) 20) 0.3d0))
      (is equal '((:all 0 100 nil) (:right 10 50 (1))) (region-rows quieter)))
    ;; Swapping, dropping, folding and copying channels.
    (is equal '((:all 0 100 nil) (:right 10 50 (0))) (region-rows (remix s '((0 1) (1 0)))))
    (is equal '((:all 0 100 nil)) (region-rows (remix s '((1 0) (1 0)))))
    (is equal '((:all 0 100 nil) (:right 10 50 nil)) (region-rows (to-mono s)))
    (is equal '((:all 0 100 nil)) (region-rows (to-mono s :method :left)))
    (is equal '((:right 0 40 nil) (:all 0 40 nil)) (region-rows (copy s :right)))
    ;; Blending channels in part of the sound adds the region to the other channel
    ;; there, and leaves it whole on its own.
    (is equal '((:right 10 50 (1)) (:right 20 30 (0)))
        (remove :all (region-rows (apply-to-region s (span 20 30)
                                                   (lambda (x) (remix x '((0.8d0 0.2d0) (0.2d0 0.8d0))))
                                                   :crossfade 0))
                :key #'first))
    ;; Folding pieces to mono and joining them is the same as folding the whole.
    (is equal '((:all 0 100 nil) (:right 10 50 nil))
        (region-rows (join-sounds (list (to-mono (trim s (fr 0) (fr 20))) (to-mono (trim s (fr 20) (fr 100)))))))
    ;; Reversing one channel turns only that channel's part of a region.
    (is equal '((:all 0 20 (0)) (:all 0 100 (1)) (:right 10 50 (1)) (:all 20 40 (0)) (:all 40 100 (0)))
        (region-rows (reverse-sound s :region (make-selection 20 40 :channels '(0)) :crossfade 0)))))

(define-test merge-channels-keeps-every-input-s-annotations-tests
  :parent nami-sound/tests
  (let* ((a (add-mark (add-label (add-region (silent-sound 100) :a (fr 10) (fr 50)) :la (fr 0) :end (fr 20))
                      :ma (fr 5)))
         (b (add-mark (add-label (add-region (silent-sound 100) :b (fr 20) (fr 60)) :lb (fr 30) :end (fr 40))
                      :mb (fr 7)))
         (both (merge-channels (list a b))))
    (is equal '((:a 10 50 (0)) (:b 20 60 (1))) (region-rows both))
    (is equal '((:la 0 20) (:lb 30 40)) (label-spans both))
    (is equal '(5 7) (mapcar #'mark-position (sound-marks both)))
    (is equal '((:a 10 50 (0 1)) (:b 20 60 (2)))
        (region-rows (merge-channels (list (add-region (silent-sound 100 :channels 2) :a (fr 10) (fr 50)) b)))))
  ;; Splitting and merging gives back what there was.
  (let* ((s (add-mark (add-label (add-region (add-region (silent-sound 100 :channels 2) :verse (fr 0) (fr 100))
                                             :right (fr 10) (fr 30) :channels '(1))
                                 :l (fr 5) :end (fr 25))
                      :m (fr 9)))
         (again (merge-channels (split-channels s))))
    (is equal '((:verse 0 100 nil) (:right 10 30 (1))) (region-rows again))
    (is equal '((:l 5 25)) (label-spans again))
    (is equal '(9) (mapcar #'mark-position (sound-marks again))))
  ;; Loops of every input survive, without a warning.
  (multiple-value-bind (both warnings)
      (collecting-warnings (merge-channels (list (looped-sound 100 '(10 20)) (looped-sound 100 '(30 60)))))
    (is equal '((10 20) (30 60)) (loop-spans both))
    (is equal '() warnings))
  ;; Channels cut differently and merged give separate copies of one label, which
  ;; a later cut must not mix up.
  (let* ((s (add-label (silent-sound 100 :channels 2) :l (fr 0) :end (fr 100)))
         (parts (split-channels s))
         (uneven (merge-channels (list (trim (first parts) (fr 0) (fr 80))
                                       (trim (second parts) (fr 20) (fr 100)))))
         (later (merge-channels (list (first parts) (reverse-sound (second parts))))))
    (is equal '((:l 0 80) (:l 0 80)) (label-spans uneven))
    (is equal '((:l 0 80) (:l 0 80)) (label-spans (cut later (fr 40) (fr 60)))))
  ;; Regions that differ between channels stay apart when the channels are added.
  (let ((mono (to-mono (reverse-sound (marked-sound 100 :v :channels 2)
                                      :region (make-selection 50 100 :channels '(1)) :crossfade 0))))
    (is equal '((:v 0 100) (:v 0 50) (:v 50 100)) (sort-rows (region-spans mono)))
    (is equal '((:v 0 40) (:v 0 80) (:v 40 80)) (sort-rows (region-spans (cut mono (fr 40) (fr 60)))))))

;;; Loops

(define-test loops-survive-only-whole-tests
  :parent nami-sound/tests
  (flet ((check (edited warnings &key loops warned)
           (is equal loops (loop-spans edited))
           (is equal (loop for (a b) in warned collect (loop-warning a b)) warnings)))
    (macrolet ((edit (form &rest expected)
                 `(multiple-value-bind (s w) (collecting-warnings ,form) (check s w ,@expected))))
      (let ((s (looped-sound 1000 '(600 900))))
        (edit (cut s (fr 0) (fr 100)) :loops '((500 800)))
        (edit (cut s (fr 700) (fr 750)) :warned '((600 900)))
        ;; The warning gives the position of the copy that was lost.
        (edit (trim (muffling (repeat s 2)) (fr 0) (fr 1700)) :loops '((600 900)) :warned '((1600 1900)))
        (edit (trim (muffling (repeat s 2)) (fr 700) (fr 2000)) :loops '((900 1200)) :warned '((600 900)))
        ;; Every copy in ITERATE keeps its loop.
        (edit (iterate s 3 :delay (fr 500) :gain-decay 0.5d0) :loops '((600 900) (1100 1400) (1600 1900)))
        ;; Zigzag that plays the first of two loops twice and never the second.
        (edit (zigzag (muffling (repeat s 2)) (list (fr 0) (fr 1000) (fr 0) (fr 1000)))
              :loops '((600 900) (1100 1400) (2600 2900)) :warned '((1600 1900)))
        ;; Only one leg plays the loop whole.
        (edit (zigzag s (list (fr 0) (fr 950) (fr 700)) :crossfade (fr 10)) :loops '((600 900)))
        ;; A version of the sound that moved nothing has loops of its own.
        (dolist (same (list (gain s -3.0d0) (snapshot s :same) (add-mark s :m (fr 1))))
          (edit (insert s same (fr 700)) :loops '((1300 1600)) :warned '((600 900)))
          (edit (insert same s (fr 700)) :loops '((1300 1600)) :warned '((600 900))))
        ;; A region operation reports each lost loop once, at its own position.
        (edit (apply-to-region s (span 0 1000) (lambda (x) (trim x (fr 0) (fr 800))) :crossfade 0)
              :warned '((600 900)))
        (edit (apply-to-region s (span 500 1000) (lambda (x) (trim x (fr 0) (fr 300))) :crossfade 0)
              :warned '((600 900)))
        (edit (apply-to-region s (span 700 800) (lambda (x) (reverse-sound (reverse-sound x))) :crossfade 0)
              :loops '((600 900)))
        ;; Only the result counts, not the steps on the way to it. A piece of an
        ;; older version put back in place completes the loop again.
        (let ((s2 (add-mark s :m (fr 1))))
          (flet ((put-back (a b oa ob)
                   (apply-to-region s2 (span a b)
                                    (lambda (x) (declare (ignore x)) (trim s (fr oa) (fr ob)))
                                    :crossfade 0)))
            (edit (put-back 650 700 650 700) :loops '((600 900)))
            (edit (put-back 500 700 500 700) :loops '((600 900)))
            (edit (put-back 500 950 500 950) :loops '((600 900)))
            ;; Out of place by 10 frames, it's one lost loop, whichever version cut it.
            (edit (put-back 650 700 660 710) :warned '((600 900)))
            (edit (put-back 500 950 500 800) :warned '((600 900)))
            ;; The loop outside the region is still whole.
            (edit (put-back 0 200 700 900) :loops '((600 900)))))
        ;; The warning gives the loop's position in the sound being edited.
        (edit (apply-to-region (cut s (fr 0) (fr 100)) (span 550 600)
                               (lambda (x) (declare (ignore x)) (trim s (fr 660) (fr 710))) :crossfade 0)
              :warned '((500 800)))
        (edit (apply-to-region s (span 500 1000)
                               (lambda (x) (insert (cut x (fr 200) (fr 250)) (trim x (fr 200) (fr 250)) (fr 200)))
                               :crossfade 0)
              :loops '((600 900)))
        (edit (apply-to-region s nil (lambda (x) (join-sounds (list (trim x (fr 0) (fr 700)) (trim x (fr 700) (fr 1000))))))
              :loops '((600 900)))
        ;; A result that isn't made from S at all loses S's loop, whether the whole
        ;; sound is given as NIL or as a span.
        (dolist (whole (list nil (span 0 1000)))
          (edit (apply-to-region s whole (lambda (x) (declare (ignore x)) (silent-sound 400)) :crossfade 0)
                :warned '((600 900)))
          (edit (apply-to-region s whole (lambda (x) (declare (ignore x)) (looped-sound 400 '(100 300)))
                                 :crossfade 0)
                :loops '((100 300)) :warned '((600 900)))
          (edit (apply-to-region s whole (lambda (x) (declare (ignore x)) (gain s -3.0d0)) :crossfade 0)
                :loops '((600 900))))
        ;; A copy that one step made and a later one cut was never in the sound.
        (edit (apply-to-region s (span 500 1000)
                               (lambda (x) (trim (gain (repeat x 2) -3.0d0) (fr 0) (fr 700)))
                               :crossfade 0)
              :loops '((600 900)))
        ;; A loop joined from parts of two is the one that its first part is from.
        (let* ((two (repeat (looped-sound 100 '(20 50)) 2))
               (joined (muffling (join-sounds (list (trim two (fr 0) (fr 35)) (trim two (fr 135) (fr 200)))))))
          (is equal '((20 50)) (loop-spans joined))
          (edit (apply-to-region joined (span 0 100)
                                 (lambda (x) (declare (ignore x)) (trim two (fr 0) (fr 40)))
                                 :crossfade 0)
                :warned '((20 50) (120 150))))
        ;; Nested region functions settle with the outermost one.
        (edit (apply-to-region s (span 500 1000)
                               (lambda (x)
                                 (let ((y (apply-to-region x (span 200 250) #'reverse-sound :crossfade 0)))
                                   (apply-to-region y (span 200 250) #'reverse-sound :crossfade 0)))
                               :crossfade 0)
              :loops '((600 900)))
        ;; A version saved from inside a region function is an ordinary sound once
        ;; the operation is over, so losing its loop warns, at its own position.
        (let (saved)
          (edit (apply-to-region s (span 500 1000) (lambda (x) (setf saved x)) :crossfade 0)
                :loops '((600 900)))
          (edit (cut saved (fr 150) (fr 200)) :warned '((100 400))))
        ;; Edits outside a function each report what they lose, and the loop comes
        ;; back once its parts are together again.
        (let ((piece (muffling (trim s (fr 700) (fr 750)))) (rest (muffling (cut s (fr 700) (fr 750)))))
          (is equal '() (append (loop-spans piece) (loop-spans rest)))
          (edit (insert rest piece (fr 700)) :loops '((600 900)))
          (edit (insert rest piece (fr 690)))
          (edit (reverse-sound rest)))
        ;; A loop in another sound, trimmed inside the function, was lost there.
        (let ((other (looped-sound 400 '(100 300))))
          (edit (apply-to-region s (span 0 200)
                                 (lambda (x) (declare (ignore x)) (trim other (fr 0) (fr 200)))
                                 :crossfade 0)
                :loops '((600 900)) :warned '((100 300)))
          (edit (apply-to-region s (span 0 400) (lambda (x) (declare (ignore x)) other) :crossfade 0)
                :loops '((100 300) (600 900))))
        ;; Removing nothing from the loop but adding inside it.
        (edit (insert s (silent-sound 10) (fr 700)) :warned '((600 900)))
        (edit (insert s (silent-sound 10) (fr 600)) :loops '((610 910)))
        ;; An edit that leaves nothing of the sound still reports its loop.
        (edit (paste s (silent-sound 1000) (fr 0)) :warned '((600 900)))
        ;; Metadata and annotation edits leave loops alone.
        (edit (snapshot (add-mark s :m (fr 700)) :here) :loops '((600 900)))))))

(define-test loops-keep-their-mode-and-count-tests
  :parent nami-sound/tests
  (let ((s (silent-sound 1000 :metadata '(:loops ((:mode :backward :start 200 :end 300 :count 3)
                                                  (:mode :alternating :start 600 :end 900 :count 7))))))
    (flet ((rows (s)
             (mapcar (lambda (lp) (list (getf lp :mode) (getf lp :start) (getf lp :end) (getf lp :count)))
                     (getf (sound-metadata s) :loops))))
      (is equal '((:backward 100 200 3) (:alternating 500 800 7)) (rows (cut s (fr 0) (fr 100))))
      (is equal '((:backward 200 300 3) (:alternating 600 900 7))
          (rows (apply-to-region s (span 250 700) (lambda (x) (reverse-sound (reverse-sound x)))
                                 :crossfade 0))))))

;;; Exactness and the :NONE choice

(defun exact-bits (s) (nami-sound::sound-exact-pcm-bits s))

(define-test exactness-survives-edits-that-keep-sample-values-tests
  :parent nami-sound/tests
  (let* ((s (exact-sound 200))
         (st (exact-sound 200 :channels 2 :seed 2))
         (kept
           (list (list :add-mark (add-mark s :m (fr 10)))
                 (list :add-label (add-label s :l (fr 10)))
                 (list :add-region (add-region s :r (fr 10) (fr 50)))
                 (list :snapshot (snapshot s :here))
                 (list :copy-channels (copy st (make-selection 10 100 :channels '(1))))
                 (list :reverse-region (reverse-sound s :region (span 20 80) :crossfade 0))
                 (list :annotate-region (apply-to-region s (span 20 80)
                                                         (lambda (x) (add-mark x :m (fr 3))) :crossfade 0))
                 (list :annotate-region-crossfade
                       (apply-to-region s (span 20 80) (lambda (x) (add-region x :r (fr 3) (fr 9)))))
                 (list :annotate-one-channel
                       (apply-to-region st (make-selection 20 80 :channels '(1))
                                        (lambda (x) (add-region x :r (fr 3) (fr 9)))))
                 (list :gain-0-db (gain s 0.0d0))
                 (list :gain-0-db-region (gain s 0.0d0 :region (span 20 80)))
                 (list :no-fade (fade s :in 0 :out 0))
                 (list :mono-to-stereo (to-stereo s))
                 (list :swap (remix st '((0 1) (1 0))))
                 (list :silent-channel (remix st '((0 1) (0 0))))
                 (list :split (second (split-channels st)))
                 (list :merge (merge-channels (list s st)))
                 (list :mix-apart (overlay s s :at (fr 200)))
                 (list :mix-apart-gap (overlay s s :at (fr 250)))
                 (list :mix-one (mix (list s)))
                 (list :iterate-apart (iterate s 2 :delay (fr 300)))
                 (list :zigzag (zigzag s (list (fr 0) (fr 90) (fr 30))))
                 (list :silence (join-sounds (list s (make-silence (fr 50) :sample-rate 1000 :format :f64)))))))
    (loop for (name edited) in kept
          do (is eql 16 (exact-bits edited) "~A should stay exact at 16 bits." name)
             (true (exact-at-p edited 16) "~A should have only 16-bit codes." name)
             (is = 0.0d0 (written-error edited 16) "~A shouldn't be dithered." name))
    (loop for (name edited)
            in (list (list :gain (gain s -1.0d0))
                     (list :gain-region (gain s -1.0d0 :region (span 20 80) :crossfade 0))
                     (list :reverse-region-crossfade (reverse-sound s :region (span 20 80)))
                     (list :overlap (overlay s s :at (fr 199)))
                     (list :mix (mix (list s s)))
                     (list :gain-in-mix (overlay s s :at (fr 200) :gain 0.5d0))
                     (list :splice-crossfade (splice s s))
                     (list :zigzag-crossfade (zigzag s (list (fr 0) (fr 90) (fr 30)) :crossfade (fr 5)))
                     (list :to-mono (to-mono st))
                     (list :fade (fade s :in (fr 10)))
                     (list :normalize (normalize-peak s :target-db -3.0d0))
                     (list :float (join-sounds (list s (float-sound 10))))
                     (list :float-merged (merge-channels (list s (float-sound 200)))))
          do (is eql nil (exact-bits edited) "~A changes sample values." name)))
  ;; Mono to stereo is exact when it copies the channel; a pan law changes it.
  (let ((s (exact-sound 200)))
    (is equalp (aref (sound-samples s) 0) (aref (sound-samples (to-stereo s)) 1))
    (is eql 16 (exact-bits (to-stereo s)))
    (is eql nil (exact-bits (pan s 0)))
    (is eql nil (exact-bits (pan (to-stereo s) 0.3d0)))
    (true (plusp (written-error (pan s 0) 16))))
  ;; Silence is exact at every depth, and doesn't raise the depth of the rest.
  (let ((silence (make-silence (fr 50) :sample-rate 1000 :format :f64)))
    (dolist (bits '(8 16 24))
      (is = 0.0d0 (written-error silence bits))
      (is eql bits (exact-bits (insert (exact-sound 60 :bits bits) silence (fr 30)))))
    (is eql 16 (exact-bits (overlay silence (exact-sound 20) :at (fr 60)))))
  ;; Nothing at all is exact too.
  (is eql 1 (exact-bits (trim (float-sound 10) (fr 3) (fr 3))))
  ;; The greatest depth wins, whichever way the sounds are combined.
  (let ((s16 (exact-sound 100)) (s24 (exact-sound 100 :bits 24 :seed 3)))
    (dolist (edited (list (join-sounds (list s16 s24)) (join-sounds (list s24 s16))
                          (merge-channels (list s16 s24)) (merge-channels (list s24 s16))
                          (overlay s16 s24 :at (fr 100)) (paste s16 (trim s24 (fr 0) (fr 9)) (fr 5))))
      (is eql 24 (exact-bits edited))
      (true (plusp (written-error edited 16))))))

(define-test dither-none-survives-edits-that-keep-sample-values-tests
  :parent nami-sound/tests
  (flet ((opted-out-p (s) (eq :none (getf (sound-metadata s) :dither))))
    (let* ((plain (float-sound 200))
           (opt (dither plain :method :none :bits 16)))
      ;; The reference: how :NONE at 16 bits rounds.
      (true (opted-out-p opt))
      (let ((rounded (written-error opt 16)))
        (dolist (edited (list (snapshot opt :here) (trim opt (fr 0) (fr 50)) (reverse-sound opt)
                              (reverse-sound opt :region (span 20 80) :crossfade 0)
                              (apply-to-region opt (span 20 80) (lambda (x) (add-mark x :m (fr 3))))
                              (copy opt (make-selection 0 50 :channels '(0)))
                              (gain opt 0.0d0) (to-stereo opt)
                              (join-sounds (list opt (make-silence (fr 9) :sample-rate 1000 :format :f64)))
                              (join-sounds (list opt (exact-sound 50)))
                              (join-sounds (list (exact-sound 50) opt))))
          (true (opted-out-p edited))
          ;; Constant input rounds to one value unless it's dithered.
          (is = rounded (written-error edited 16))))
      ;; Joined to a sound that didn't opt out and isn't exact at 16 bits.
      (dolist (edited (list (join-sounds (list opt plain)) (join-sounds (list plain opt))
                            (join-sounds (list opt (exact-sound 50 :bits 24)))
                            (merge-channels (list opt plain))
                            (join-sounds (list opt (dither plain :method :none :bits 24)))
                            (gain opt -1.0d0) (overlay opt opt :at (fr 100))))
        (false (opted-out-p edited))
        (is eql nil (nami-sound::sound-dither-none-bits edited))))
    ;; Opting out at a depth below a sound's own keeps both facts.
    (let* ((opt8 (dither (exact-sound 200) :method :none :bits 8))
           (edited (trim opt8 (fr 10) (fr 100))))
      (is eql 16 (exact-bits edited))
      (is eql 8 (nami-sound::sound-dither-none-bits edited))
      (true (opted-out-p edited))
      (is = 0.0d0 (written-error edited 16))
      (is <= (/ 0.5d0 128) (written-error edited 8)))))

(define-test level-changes-are-dithered-tests
  :parent nami-sound/tests
  (let ((s (exact-sound 200)))
    ;; MIX and ITERATE put nothing on top of anything here, so only the gain counts.
    (loop for (name edited)
            in (list (list :impose-envelope (impose-envelope s (make-envelope '(1 0.5) '(0.2))))
                     (list :normalize-rms (normalize-rms s))
                     (list :mix-gains (mix (list s) :gains '(0.7d0)))
                     (list :iterate-decay (iterate s 2 :delay (fr 300) :gain-decay 0.7d0)))
          do (is eql nil (exact-bits edited) "~A changes sample values." name)
             ;; Opting out writes the plain rounding, which dither must differ from.
             (true (/= (written-error edited 16)
                       (written-error (dither edited :method :none :bits 16) 16))
                   "~A should be dithered." name))))

;;; The crossfade of a region function

(define-test unchanged-audio-is-not-crossfaded-tests
  :parent nami-sound/tests
  (let ((s (exact-sound 200 :channels 2)))
    (flet ((edited (fn &rest options) (apply #'apply-to-region s (span 50 150) fn options))
           (same-samples-p (a b) (equalp (sound-samples a) (sound-samples b))))
      ;; The same samples in the same places: a fade would only add rounding.
      (loop for (name fn)
              in (list (list :itself #'identity)
                       (list :annotated (lambda (x) (add-mark x :m (fr 3))))
                       (list :rejoined (lambda (x) (join-sounds (list (trim x (fr 0) (fr 40))
                                                                      (trim x (fr 40) (fr 100)))))))
            do (true (same-samples-p s (edited fn)) "~A changes no samples." name)
               (is eql 16 (exact-bits (edited fn)) "~A needs no crossfade." name))
      ;; Each of these differs from the original in one way only.
      (loop for (name fn)
              in (list (list :moved (lambda (x) (join-sounds (list (trim x (fr 10) (fr 100))
                                                                   (trim x (fr 0) (fr 10))))))
                       (list :channels-swapped (lambda (x) (remix x '((0 1) (1 0)))))
                       ;; No segment covers the last 60 frames, so they're silent.
                       (list :partly-covered
                             (lambda (x)
                               (nami-sound::make-remap-sound x '(:test-gap) (nami-sound::%segment x 0 40 0) 100)))
                       (list :values-changed (lambda (x) (gain x -6.0d0))))
            do (false (same-samples-p (edited fn) (edited fn :crossfade 0))
                      "~A should be crossfaded." name))))
  ;; Going through single floats rounds, even where the segment map keeps values.
  (let* ((s (float-sound 200))
         (through-f32 (lambda (x)
                        (paste (make-sound-from-arrays (make-array 100 :initial-element 0)
                                                       :sample-rate 1000 :format :f32)
                               x (fr 0)))))
    (false (equalp (sound-samples (apply-to-region s (span 50 150) through-f32))
                   (sound-samples (apply-to-region s (span 50 150) through-f32 :crossfade 0))))))

;;; Regions given to a new root sound belong to its audio, not to where they came from

(define-test regions-of-a-new-root-are-its-own-tests
  :parent nami-sound/tests
  (let* ((v (add-label (marked-sound 100 :v) :l (fr 0) :end (fr 100)))
         (a (trim v (fr 0) (fr 80))) (b (trim v (fr 20) (fr 100)))
         (root (make-sound-from-arrays (make-array 80 :initial-element 0.0d0) :sample-rate 1000 :format :f64
                                       :regions (append (sound-regions a) (sound-regions b))
                                       :labels (append (sound-labels a) (sound-labels b)))))
    (is equal '((:v 0 70) (:v 0 70)) (region-spans (cut root (fr 40) (fr 50))))
    (is equal '((:l 0 70) (:l 0 70)) (label-spans (cut root (fr 40) (fr 50))))))

;;; Many copies

(define-test many-copies-of-a-region-tests
  :parent nami-sound/tests
  (let ((s (repeat (marked-sound 4 :r) 16000)))
    (is = 16000 (length (sound-regions s)))
    (is = 15999 (length (sound-regions (cut s (fr 6) (fr 10))))))
  ;; Ten times the copies should take about ten times as long to cut, not a
  ;; hundred times. On 2026-12-23 (Apple Silicon Mac, SBCL 2.6.11) one cut took
  ;; 1.1 ms with 1,600 copies and 12.2 ms with 16,000: a ratio of about 11.
  (flet ((cut-time (copies)
           ;; The fastest of several runs, with enough cuts in each to time.
           (let ((s (repeat (marked-sound 4 :r) copies))
                 (cuts (floor 160000 copies)))
             (sb-ext:gc :full t)
             (loop repeat 5
                   minimize (let ((start (get-internal-real-time)))
                              (dotimes (i cuts) (cut s (fr 6) (fr 10)))
                              (/ (- (get-internal-real-time) start) cuts))))))
    (let ((few (cut-time 1600)) (many (cut-time 16000)))
      (true (< (/ many few) 30)
            "Cutting 16,000 copies took ~,2F ms, 1,600 took ~,2F ms"
            (/ many internal-time-units-per-second 1/1000) (/ few internal-time-units-per-second 1/1000)))))

;;; Time-scaled segments (S1b)

(defun test-scale-sound (s out-frames &key reversed-p (rate (sound-rate s)))
  "Synthetic time-scaled sound for testing segment-map derivation before real
SRC/stretch ops exist."
  (nami-sound::make-whole-buffer-sound
   s (list :test-scale out-frames :reversed-p reversed-p :rate rate)
   (nami-sound::scaled-map s out-frames :reversed-p reversed-p)
   (lambda (parent cancel-check)
     (declare (ignore parent cancel-check))
     (nami-sound::allocate-f64-channels (sound-channels s) out-frames))
   :frames out-frames :rate rate))

(define-test scaled-segment-regions-marks-labels-tests
  :parent nami-sound/tests
  ;; 2x stretch of a 10-frame stereo sound with region, channel region, label, marks.
  (let* ((s (make-sound-from-arrays (list (make-array 10 :initial-element 0.0d0)
                                          (make-array 10 :initial-element 0.0d0))
                                    :sample-rate 1000 :format :f64
                                    :metadata '(:bwf (:time-reference 1000)
                                                :markers ((:name "m" :position 2)))))
         (s (add-region s :a (fr 2) (fr 6) :text "mid"))
         (s (add-region s :ch1 (fr 3) (fr 7) :channels '(1)))
         (s (add-label s :lbl (fr 1) :end (fr 5) :text "L"))
         (s (add-mark s :m0 (fr 0)))
         (s (add-mark s :m5 (fr 5)))
         (s (add-mark s :mend (fr 10)))
         (s2 (test-scale-sound s 20)))
    (is equal '((:a 4 12) (:ch1 6 14)) (region-spans s2))
    (is equal '(1) (region-channels (find-region s2 :ch1)))
    (is equal '((:lbl 2 10)) (label-spans s2))
    (is equal '((:m0 0) (:m5 10) (:mend 20))
        (mapcar (lambda (m) (list (mark-name m) (mark-position m))) (sound-marks s2)))
    ;; Same-rate stretch keeps BWF time-reference, strips raw file markers.
    (is = 1000 (getf (getf (sound-metadata s2) :bwf) :time-reference))
    (is eq nil (getf (sound-metadata s2) :markers)))
  ;; Non-integer compression 10 -> 7: [2, 6) maps to [ceil(14/10 - 1/2), ceil(42/10 - 1/2)) = [1, 4).
  (let* ((s (add-region (marked-sound 10 :all) :mid (fr 2) (fr 6)))
         (s (add-region s :tiny (fr 0) (fr 1)))
         (c7 (test-scale-sound s 7))
         (c3 (test-scale-sound s 3)))
    (is equal '((:all 0 7) (:tiny 0 1) (:mid 1 4)) (region-spans c7))
    ;; Under 10 -> 3, [0, 1) has x(0)=5/3 >= 1, so it collapses and drops.
    (is equal '((:all 0 3) (:mid 1 2)) (region-spans c3)))
  ;; Reversed scaling 10 -> 20: [2, 6) maps to [8, 16), marks mirror.
  (let* ((s (add-mark (add-mark (add-region (float-sound 10) :mid (fr 2) (fr 6))
                                :m2 (fr 2))
                      :mend (fr 10)))
         (r20 (test-scale-sound s 20 :reversed-p t)))
    (is equal '((:mid 8 16)) (region-spans r20))
    (is equal '((:mend 0) (:m2 15))
        (mapcar (lambda (m) (list (mark-name m) (mark-position m))) (sound-marks r20))))
  ;; Region-scoped stretch: prefix unchanged, inside scaled, straddling region continues, suffix shifted.
  (let* ((s (float-sound 20))
         (s (add-region s :before (fr 0) (fr 4)))
         (s (add-region s :inside (fr 6) (fr 10)))
         (s (add-region s :straddle (fr 3) (fr 15)))
         (s (add-region s :after (fr 14) (fr 18)))
         ;; Stretch [5, 11) (6 frames) -> 12 frames (+6 delta, total 26 frames).
         (out (apply-to-region s (span 5 11) (lambda (sub) (test-scale-sound sub 12)) :crossfade 0)))
    (is = 26 (sound-frames out))
    (is equal '((:before 0 4) (:straddle 3 21) (:inside 7 15) (:after 20 24))
        (region-spans out)))
  ;; Sample-rate change scales BWF time-reference (both when frame count changes
  ;; and when frame count happens to stay equal, so %untouched-p must check rate).
  (let* ((s (make-sound-from-arrays (make-array 48 :initial-element 0.0d0)
                                    :sample-rate 48000 :format :f64
                                    :metadata '(:bwf (:time-reference 48000)
                                                :markers ((:name "m" :position 10)))))
         (r (test-scale-sound s 44 :rate 44100))
         (r-same-len (test-scale-sound s 48 :rate 44100)))
    (is = 44100 (sound-rate r))
    (is = 44100 (getf (getf (sound-metadata r) :bwf) :time-reference))
    (is = 44100 (getf (getf (sound-metadata r-same-len) :bwf) :time-reference))
    (is eq nil (getf (sound-metadata r-same-len) :markers)))
  ;; Cross-channel run merging under scaling: identical spans on both channels
  ;; merge into one all-channel (CHANNELS NIL) region.
  (let* ((s (make-sound-from-arrays (list (make-array 20 :initial-element 0.0d0)
                                          (make-array 20 :initial-element 0.0d0))
                                    :sample-rate 1000 :format :f64))
         (s (add-region s :all (fr 2) (fr 16)))
         (s1 (merge-channels (split-channels s)))
         (s2 (test-scale-sound s1 17)))
    (is = 1 (length (sound-regions s2)))
    (is eq nil (region-channels (first (sound-regions s2)))))
  ;; Exactness and :dither :none are never kept across a scaled segment.
  (let* ((ex (exact-sound 20 :bits 16))
         (opt (dither ex :method :none :bits 16))
         (s1 (test-scale-sound ex 40))
         (s2 (test-scale-sound opt 40))
         ;; Even if a caller passes :kept-p t on a scaled pos-segment, exactness is refused.
         (bogus (nami-sound::%derive-sound
                 ex '(:bogus)
                 (list (list (nami-sound::make-pos-segment
                              :out-start 0 :out-end 40 :source ex
                              :in-start 0 :in-end 20 :kept-p t)))
                 :frames 40 :op-kind :whole-buffer)))
    (is eq nil (exact-bits s1))
    (is eq nil (exact-bits s2))
    (is eq nil (nami-sound::sound-dither-none-bits s2))
    (is eq nil (exact-bits bogus))))

(define-test scaled-segment-loops-tests
  :parent nami-sound/tests
  ;; Whole loop survives stretch (2x), non-integer compression (10 -> 7 and 10 -> 5),
  ;; reversed stretch, and sample-rate change, keeping mode and count.
  (let* ((s (make-sound-from-arrays (make-array 10 :initial-element 0.0d0)
                                    :sample-rate 1000 :format :f64
                                    :metadata '(:loops ((:mode :pingpong :start 2 :end 6 :count 3)))))
         (s20 (test-scale-sound s 20))
         (s7 (test-scale-sound s 7))
         (s5 (test-scale-sound s 5))
         (r20 (test-scale-sound s 20 :reversed-p t))
         (sr2 (test-scale-sound s 20 :rate 2000)))
    (is equal '((4 12)) (loop-spans s20))
    (is eq :pingpong (getf (first (getf (sound-metadata s20) :loops)) :mode))
    (is = 3 (getf (first (getf (sound-metadata s20) :loops)) :count))
    (is equal '((1 4)) (loop-spans s7))
    (is equal '((1 3)) (loop-spans s5))
    (is equal '((8 16)) (loop-spans r20))
    (is equal '((4 12)) (loop-spans sr2)))
  ;; Cut-then-stretch must NOT falsely revive a cut loop.
  (let* ((s (make-sound-from-arrays (make-array 10 :initial-element 0.0d0)
                                    :sample-rate 1000 :format :f64
                                    :metadata '(:loops ((:mode :forward :start 2 :end 6 :count 0)))))
         (cut-s (muffling (cut s (fr 3) (fr 4))))
         (stretched (test-scale-sound cut-s 18))
         (compressed (test-scale-sound cut-s 2)))
    (is equal '() (loop-spans cut-s))
    (is equal '() (loop-spans stretched))
    (is equal '() (loop-spans compressed)))
  ;; Cut into two halves, stretch both, rejoin -> loop comes back whole.
  (let* ((s (make-sound-from-arrays (make-array 10 :initial-element 0.0d0)
                                    :sample-rate 1000 :format :f64
                                    :metadata '(:loops ((:mode :forward :start 2 :end 6 :count 0)))))
         (left (test-scale-sound (muffling (trim s (fr 0) (fr 4))) 8))
         (right (test-scale-sound (muffling (trim s (fr 4) (fr 10))) 12))
         (rejoined (join-sounds (list left right))))
    (is equal '((4 12)) (loop-spans rejoined)))
  ;; Stretching a :region strictly inside a loop keeps the loop whole with new length.
  (let* ((s (make-sound-from-arrays (make-array 10 :initial-element 0.0d0)
                                    :sample-rate 1000 :format :f64
                                    :metadata '(:loops ((:mode :forward :start 1 :end 7 :count 0)))))
         (out (apply-to-region s (span 2 5) (lambda (sub) (test-scale-sound sub 6)) :crossfade 0)))
    (is equal '((1 10)) (loop-spans out)))
  ;; Extreme compression collapsing a 1-frame loop to 0 frames drops it with one warning.
  (let ((s (make-sound-from-arrays (make-array 10 :initial-element 0.0d0)
                                   :sample-rate 1000 :format :f64
                                   :metadata '(:loops ((:mode :forward :start 0 :end 1 :count 0))))))
    (multiple-value-bind (c3 warnings) (collecting-warnings (test-scale-sound s 3))
      (is equal '() (loop-spans c3))
      (is equal (list (loop-warning 0 1)) warnings))))

(define-test scaled-loop-cut-interpolation-tests
  :parent nami-sound/tests
  ;; 8 -> 4 -> 8 then trim frame 0 must drop the loop (linear coverage cut,
  ;; never allowing frame-centre extrapolation to stay at 0).
  (let* ((s (make-sound-from-arrays (make-array 8 :initial-element 0.0d0)
                                    :sample-rate 1000 :format :f64
                                    :metadata '(:loops ((:mode :forward :start 0 :end 8 :count 0)))))
         (s848 (test-scale-sound (test-scale-sound s 4) 8)))
    (is equal '((0 8)) (loop-spans s848))
    (multiple-value-bind (trimmed warnings) (collecting-warnings (trim s848 (fr 1) (fr 8)))
      (is equal '() (loop-spans trimmed))
      (is equal (list (loop-warning 0 8)) warnings)))
  ;; Also when the loop sits inside a larger sound (10 -> 5 -> 10, loop [1, 9)).
  (let* ((s (make-sound-from-arrays (make-array 10 :initial-element 0.0d0)
                                    :sample-rate 1000 :format :f64
                                    :metadata '(:loops ((:mode :forward :start 1 :end 9 :count 0)))))
         (s10510 (test-scale-sound (test-scale-sound s 5) 10)))
    (is equal '((0 8)) (loop-spans s10510))
    (multiple-value-bind (trimmed warnings) (collecting-warnings (trim s10510 (fr 1) (fr 10)))
      (is equal '() (loop-spans trimmed))
      (is equal (list (loop-warning 0 8)) warnings)))
  ;; 8 -> 4 -> 24 then cut and rejoin must keep the loop whole.
  (let* ((s (make-sound-from-arrays (make-array 8 :initial-element 0.0d0)
                                    :sample-rate 1000 :format :f64
                                    :metadata '(:loops ((:mode :forward :start 0 :end 8 :count 0)))))
         (s24 (test-scale-sound (test-scale-sound s 4) 24))
         (left (muffling (trim s24 (fr 0) (fr 7))))
         (right (muffling (trim s24 (fr 7) (fr 24))))
         (rejoined (join-sounds (list left right))))
    (is equal '((0 24)) (loop-spans rejoined))))

(define-test scaled-continuity-coverage-tests
  :parent nami-sound/tests
  ;; Compressing [3, 11) -> 2 inside a [0, 15) region must stay ONE region [0, 9),
  ;; not split because frame centres overlap.
  (let* ((s (add-region (float-sound 15) :r (fr 0) (fr 15)))
         (out (apply-to-region s (span 3 11) (lambda (sub) (test-scale-sound sub 2)) :crossfade 0)))
    (is equal '((:r 0 9)) (region-spans out)))
  ;; Alternating 1000 <-> 1500 region stretches 200 times must keep ONE region.
  (let ((s (add-region (float-sound 2000) :r (fr 0) (fr 2000))))
    (dotimes (i 200)
      (let* ((target (if (evenp i) 1500 1000))
             (cur-end (if (evenp i) 1200 1700)))
        (setf s (apply-to-region s (span 200 cur-end)
                                 (lambda (sub) (test-scale-sound sub target))
                                 :crossfade 0))))
    (is = 1 (length (sound-regions s)))
    (is = 0 (region-start (first (sound-regions s))))
    (is = (sound-frames s) (region-end (first (sound-regions s)))))
  ;; Region [0, 24) with [3, 11) -> 2, then 9, then 72, plus moving stretches.
  (let* ((s (add-region (float-sound 24) :r (fr 0) (fr 24)))
         (s (apply-to-region s (span 3 11) (lambda (sub) (test-scale-sound sub 2)) :crossfade 0))
         (s (test-scale-sound s 9))
         (s (test-scale-sound s 72)))
    (is equal '((:r 0 72)) (region-spans s))
    (dotimes (i 20)
      (let* ((a (* 2 (mod i 10)))
             (b (+ a 12))
             (out (if (evenp i) 15 9)))
        (setf s (apply-to-region s (span a b) (lambda (sub) (test-scale-sound sub out)) :crossfade 0))))
    (is = 1 (length (sound-regions s)))
    (is = 0 (region-start (first (sound-regions s))))
    (is = (sound-frames s) (region-end (first (sound-regions s))))))

(define-test scaled-loop-empty-span-collapse-tests
  :parent nami-sound/tests
  ;; Whole loop survives when a prefix, suffix, or middle span rounds to 0 output frames,
  ;; passing its coverage to its touching neighbour in the same segment.
  (let ((s (make-sound-from-arrays (make-array 10 :initial-element 0.0d0)
                                   :sample-rate 1000 :format :f64
                                   :metadata '(:loops ((:mode :forward :start 0 :end 10 :count 0))))))
    ;; Prefix [0, 1) + stretched [1, 10) -> 18 frames (total 19), then 19 -> 5 collapses [0, 1).
    (let* ((pre (apply-to-region s (span 1 10) (lambda (sub) (test-scale-sound sub 18)) :crossfade 0))
           (c5 (test-scale-sound pre 5)))
      (is equal '((0 5)) (loop-spans c5)))
    ;; Stretched [0, 9) -> 18 frames + suffix [9, 10) (total 19), then 19 -> 5 collapses [18, 19).
    (let* ((suf (apply-to-region s (span 0 9) (lambda (sub) (test-scale-sound sub 18)) :crossfade 0))
           (c5 (test-scale-sound suf 5)))
      (is equal '((0 5)) (loop-spans c5)))
    ;; Stretched [0, 4) -> 8 + middle [4, 5) + stretched [5, 10) -> 10 (total 19), then 19 -> 5 collapses [8, 9).
    (let* ((m1 (apply-to-region s (span 0 4) (lambda (sub) (test-scale-sound sub 8)) :crossfade 0))
           (m2 (apply-to-region m1 (span 9 14) (lambda (sub) (test-scale-sound sub 10)) :crossfade 0))
           (c5 (test-scale-sound m2 5)))
      (is equal '((0 5)) (loop-spans c5)))
    ;; Negative: a real cut gap before compression must NOT be bridged by an empty span.
    (let* ((cut-s (muffling (cut s (fr 1) (fr 2))))
           (stretched (apply-to-region cut-s (span 1 9) (lambda (sub) (test-scale-sound sub 18)) :crossfade 0))
           (c5 (test-scale-sound stretched 5)))
      (is equal '() (loop-spans c5)))
    ;; Item 1: loop [0, 10); stretch [0, 5) to 10; scale whole 15 frames to 1 frame reversed -> loop survives.
    (let* ((s15 (apply-to-region s (span 0 5) (lambda (sub) (test-scale-sound sub 10)) :crossfade 0))
           (r1 (test-scale-sound s15 1 :reversed-p t)))
      (is equal '((0 1)) (loop-spans r1)))
    ;; Non-blocking: two empty spans in a row (loop [0, 10); [2, 10) -> 40, [0, 1) -> 2, all 43 -> 6).
    (let* ((s42 (apply-to-region s (span 2 10) (lambda (sub) (test-scale-sound sub 40)) :crossfade 0))
           (s43 (apply-to-region s42 (span 0 1) (lambda (sub) (test-scale-sound sub 2)) :crossfade 0))
           (c6 (test-scale-sound s43 6)))
      (is equal '((0 6)) (loop-spans c6))))
  ;; Ruling 3: hand-off crosses segment boundaries too: loop [10, 30) of 40 with
  ;; [29, 40) stretched to 5 and to 6 (both keep the loop).
  (let ((s (make-sound-from-arrays (make-array 40 :initial-element 0.0d0)
                                   :sample-rate 1000 :format :f64
                                   :metadata '(:loops ((:mode :forward :start 10 :end 30 :count 0))))))
    (multiple-value-bind (s5 w5)
        (collecting-warnings (apply-to-region s (span 29 40) (lambda (sub) (test-scale-sound sub 5)) :crossfade 0))
      (is equal '((10 29)) (loop-spans s5))
      (is equal '() w5))
    (multiple-value-bind (s6 w6)
        (collecting-warnings (apply-to-region s (span 29 40) (lambda (sub) (test-scale-sound sub 6)) :crossfade 0))
      (is equal '((10 30)) (loop-spans s6))
      (is equal '() w6))
    ;; Fix 7: loop [10, 30) of 40 with [29, 40) -> 1 reversed (kept).
    (multiple-value-bind (s1r w1r)
        (collecting-warnings (apply-to-region s (span 29 40)
                                              (lambda (sub) (test-scale-sound sub 1 :reversed-p t))
                                              :crossfade 0))
      (is equal '((10 29)) (loop-spans s1r))
      (is equal '() w1r))
    ;; Fix 3: loop [10, 30) of 40 with reversed R ([29, 40) -> 5) and reversed L ([0, 29)) joined -> kept.
    (let* ((l (muffling (trim s (fr 0) (fr 29))))
           (r (muffling (test-scale-sound (muffling (trim s (fr 29) (fr 40))) 5)))
           (joined (join-sounds (list (reverse-sound r) (reverse-sound l)))))
      (is equal '((5 24)) (loop-spans joined))))
  ;; Fix 2: loop [0, 4) of 4, join [2, 4) then [0, 2), scale to 1 frame -> no loop.
  (let* ((s (make-sound-from-arrays (make-array 4 :initial-element 0.0d0)
                                    :sample-rate 1000 :format :f64
                                    :metadata '(:loops ((:mode :forward :start 0 :end 4 :count 0)))))
         (swapped (muffling (join-sounds (list (muffling (trim s (fr 2) (fr 4)))
                                               (muffling (trim s (fr 0) (fr 2)))))))
         (c1 (test-scale-sound swapped 1)))
    (is equal '() (loop-spans c1)))
  ;; Fix 4: a sliver doesn't end a run: loop [0, 6) with an untouching
  ;; sliver sitting at boundary 3 between [1, 3) (cov [0,2)) and [3, 9) (cov [2,6))
  ;; must still join into [1, 9).
  (let* ((s (make-sound-from-arrays (make-array 6 :initial-element 0.0d0)
                                    :sample-rate 1000 :format :f64
                                    :metadata '(:loops ((:mode :forward :start 0 :end 6 :count 0)))))
         (sil (make-silence (fr 1) :sample-rate 1000 :format :f64))
         (a (muffling (trim s (fr 0) (fr 2))))
         (b0 (muffling (join-sounds (list (muffling (trim s (fr 5) (fr 6)))
                                          (muffling (trim s (fr 2) (fr 6)))))))
         (b2 (muffling (test-scale-sound b0 2)))
         (b (muffling (test-scale-sound b2 6)))
         (joined (join-sounds (list sil a b))))
    (is equal '((1 9)) (loop-spans joined)))
  ;; Fix 5: on equal starts, zero-length pieces sort before non-empty pieces.
  ;; x = join(trim(0, 5), sl_at_1) has rank-0 [0,5) (cov [0,5)) and rank-1 sliver at 6 (cov [5,6)).
  ;; Scaling x reversed to 2 frames puts both at start 0; sliver must sort first to keep loop (0 2).
  (let* ((s (make-sound-from-arrays (make-array 6 :initial-element 0.0d0)
                                    :sample-rate 1000 :format :f64
                                    :metadata '(:loops ((:mode :forward :start 0 :end 6 :count 0)))))
         (sil2 (make-silence (fr 2) :sample-rate 1000 :format :f64))
         (sl (muffling (test-scale-sound (muffling (join-sounds (list sil2 (muffling (trim s (fr 5) (fr 6)))))) 1)))
         (x (muffling (join-sounds (list (muffling (trim s (fr 0) (fr 5))) sl))))
         (r2 (test-scale-sound x 2 :reversed-p t)))
    (is equal '((0 2)) (loop-spans r2)))
  ;; Ruling: when two heard pieces in a chain are equidistant from a middle sliver,
  ;; earlier output wins (so cutting the later piece leaves the earlier piece with the sliver).
  (let* ((s (make-sound-from-arrays (make-array 10 :initial-element 0.0d0)
                                    :sample-rate 1000 :format :f64
                                    :metadata '(:loops ((:mode :forward :start 0 :end 10 :count 0)))))
         ;; [0, 4) -> 8, [4, 5) stays 1, [5, 10) -> 10 (total 19); compress 19 -> 5 so [8, 9) collapses
         ;; between [0, 2) (cov [0, 4)) and [2, 5) (cov [5, 10)). Earlier piece [0, 2) gets [4, 5).
         (m1 (apply-to-region s (span 0 4) (lambda (sub) (test-scale-sound sub 8)) :crossfade 0))
         (m2 (apply-to-region m1 (span 9 14) (lambda (sub) (test-scale-sound sub 10)) :crossfade 0))
         (c5 (test-scale-sound m2 5))
         ;; Take earlier piece [0, 2) (must now hold cov [0, 5)) and rejoin with original [5, 10) -> whole!
         (rejoined (join-sounds (list (muffling (trim c5 (fr 0) (fr 2)))
                                      (muffling (trim s (fr 5) (fr 10)))))))
    (is equal '((0 7)) (loop-spans rejoined))))

(define-test sliver-chain-and-handoff-regression-tests
  :parent nami-sound/tests
  (flet ((scale-reg (s a b out &key reversed-p)
           (muffling
            (apply-to-region s (span a b)
                             (lambda (sub) (test-scale-sound sub out :reversed-p reversed-p))
                             :crossfade 0)))
         (ins-sil (s n at)
           (muffling (insert s (silent-sound n) (fr at)))))
    ;; A. An untouching sliver breaks the chain (cannot skip over it to an earlier chain).
    ;; A1. 1 frame: S -> 3, insert S at 1, -> 1: no loop.
    (let* ((s (looped-sound 1 '(0 1)))
           (s1 (test-scale-sound s 3))
           (s2 (muffling (insert s1 s (fr 1))))
           (s3 (muffling (test-scale-sound s2 1))))
      (is equal '() (loop-spans s3)))
    ;; A2. 2 frames: insert S into S at 1, insert that into S at 1, [0, 3) -> 1: loop (1 2).
    (let* ((s (looped-sound 2 '(0 2)))
           (s1 (muffling (insert s s (fr 1))))
           (s2 (muffling (insert s s1 (fr 1))))
           (s3 (scale-reg s2 0 3 1)))
      (is equal '((1 2)) (loop-spans s3)))
    ;; A3. 3 frames: [1, 3) -> 1, insert that into S at 1, [0, 4) -> 2 reversed: loop (1 2).
    (let* ((s (looped-sound 3 '(0 3)))
           (s1 (scale-reg s 1 3 1))
           (s2 (muffling (insert s s1 (fr 1))))
           (s3 (scale-reg s2 0 4 2 :reversed-p t)))
      (is equal '((1 2)) (loop-spans s3)))

    ;; B. Everything a region function does is one edit: hand off slivers after the whole edit.
    ;; B1. 2 frames: insert S into S at 1, [2, 4) -> 1: regions (0 1), (1 2), (2 3).
    (let* ((s (add-region (looped-sound 2 '(0 2)) :r (fr 0) (fr 2)))
           (s1 (muffling (insert s s (fr 1))))
           (s2 (scale-reg s1 2 4 1)))
      (is equal '((:r 0 1) (:r 1 2) (:r 2 3)) (region-spans s2)))
    ;; B2. 2 frames: join S + S, [1, 3) -> 1, cut [1, 2): regions (0 1), (1 2).
    (let* ((s (add-region (looped-sound 2 '(0 2)) :r (fr 0) (fr 2)))
           (s1 (join-sounds (list s s)))
           (s2 (scale-reg s1 1 3 1))
           (s3 (muffling (cut s2 (fr 1) (fr 2)))))
      (is equal '((:r 0 1) (:r 1 2)) (region-spans s3)))
    ;; B3. 2 frames: [0, 1) -> 2, [1, 3) -> 1, keep [0, 1), join [1, 2) of S: loop (0 2).
    (let* ((s (looped-sound 2 '(0 2)))
           (s1 (scale-reg s 0 1 2))
           (s2 (scale-reg s1 1 3 1))
           (s3 (join-sounds (list (muffling (trim s2 (fr 0) (fr 1)))
                                  (muffling (trim s (fr 1) (fr 2)))))))
      (is equal '((0 2)) (loop-spans s3)))
    ;; B4 (A and B together). 3 frames: insert S into S at 1, cut [2, 3), [1, 5) -> 1: loop (0 2).
    (let* ((s (looped-sound 3 '(0 3)))
           (s1 (muffling (insert s s (fr 1))))
           (s2 (muffling (cut s1 (fr 2) (fr 3))))
           (s3 (scale-reg s2 1 5 1)))
      (is equal '((0 2)) (loop-spans s3)))

    ;; C. A cut containing a sliver: the earlier output keeps it.
    ;; C1. 3 frames, loop [1, 3): insert 1 silent at 2, -> 3, insert 1 silent at 1, -> 2: no loop.
    (let* ((s (looped-sound 3 '(1 3)))
           (s1 (ins-sil s 1 2))
           (s2 (test-scale-sound s1 3))
           (s3 (ins-sil s2 1 1))
           (s4 (test-scale-sound s3 2)))
      (is equal '() (loop-spans s4)))
    ;; C2. 4 frames, loop [0, 3): insert 2 silent at 2, -> 3, insert 1 silent at 2, -> 3: loop (0 1).
    (let* ((s (looped-sound 4 '(0 3)))
           (s1 (ins-sil s 2 2))
           (s2 (test-scale-sound s1 3))
           (s3 (ins-sil s2 1 2))
           (s4 (test-scale-sound s3 3)))
      (is equal '((0 1)) (loop-spans s4)))

    ;; D. Reversed: slivers at one boundary in the right order.
    ;; D1. 4 frames: [2, 3) -> 8, insert 1 silent at 1, -> 2 reversed: loop (0 2).
    (let* ((s (looped-sound 4 '(0 4)))
           (s1 (scale-reg s 2 3 8))
           (s2 (ins-sil s1 1 1))
           (s3 (test-scale-sound s2 2 :reversed-p t)))
      (is equal '((0 2)) (loop-spans s3)))))

(define-test region-edit-settling-and-stereo-sliver-tests
  :parent nami-sound/tests
  ;; B1: every version made inside apply-to-region is settled when made, while
  ;; later steps of the same edit still see its unsettled form.
  (let* ((s (looped-sound 10 '(0 10)))
         (saved nil)
         (wb-runs 0)
         (hook-sounds '())
         (hook (lambda (event sound &key detail)
                 (declare (ignore event detail))
                 (push sound hook-sounds)))
         (path (make-temp-audio-path "b1-loop" "wav")))
    (add-change-hook hook)
    (unwind-protect
         (let ((result
                 (apply-to-region
                  s nil
                  (lambda (x)
                    (let* ((pre (apply-to-region x (span 1 10)
                                                 (lambda (sub) (test-scale-sound sub 18))
                                                 :crossfade 0))
                           (c5 (nami-sound::make-whole-buffer-sound
                                pre '(:test-scale-counted 5)
                                (nami-sound::scaled-map pre 5)
                                (lambda (parent cancel-check)
                                  (declare (ignore parent cancel-check))
                                  (incf wb-runs)
                                  (nami-sound::allocate-f64-channels 1 5))
                                :frames 5)))
                      (setf saved c5)
                      (gain c5 -3.0d0))))))
           (is equal '((0 5)) (loop-spans result))
           (is equal '((0 5)) (loop-spans (undo result)))
           (is equal '((0 5)) (loop-spans saved))
           (write-sound result path :bit-depth :pcm16)
           (is equal '((0 5)) (loop-spans (read-sound path :format :f64)))
           ;; Change hooks received the exact returned version (not an unsettled copy).
           (true (member result hook-sounds :test #'eq))
           ;; Evaluating both saved and result runs the whole-buffer op only once.
           (sound-samples saved)
           (sound-samples result)
           (is = 1 wb-runs))
      (remove-change-hook hook)
      (when (probe-file path) (delete-file path))))

  ;; B2: stretch tag is dropped once an edit settles, so stereo channels playing
  ;; the same audio keep one all-channel region and (gain v -1 :region :all) works.
  (let* ((s (add-region (silent-sound 10 :channels 2) :all (fr 0) (fr 10)))
         (parts (split-channels s))
         (ch0 (apply-to-region (first parts) (span 0 5)
                               (lambda (x) (test-scale-sound (test-scale-sound x 10) 5))
                               :crossfade 0))
         (v (merge-channels (list ch0 (second parts)))))
    (is equal '((:all 0 10 nil)) (region-rows v))
    (true (soundp (gain v -1.0d0 :region :all :crossfade 0))))

  ;; B3: while deferring, don't merge zero-length runs across channels (6-frame
  ;; stereo chain where channel 1 keeps its own sliver order -> (2 4) and (4 6)).
  (let* ((s (add-region (silent-sound 6 :channels 2) :r (fr 2) (fr 6)))
         (s-parts (split-channels s))
         (s-l (first s-parts))
         (s-r (second s-parts))
         (out (apply-to-region
               s (span 4 6)
               (lambda (sub)
                 (let* ((parts (split-channels sub))
                        (l (first parts))
                        (r (second parts))
                        (l6 (test-scale-sound l 6))
                        (r6 (test-scale-sound r 6))
                        ;; Two non-touching slivers in opposite order on ch 0 vs ch 1.
                        (c0 (join-sounds (list (trim s-l (fr 2) (fr 3)) (trim l (fr 0) (fr 1)) l6)))
                        (c1 (join-sounds (list (trim r (fr 0) (fr 1)) (trim s-r (fr 2) (fr 3)) r6))))
                   (test-scale-sound (merge-channels (list c0 c1)) 2)))
               :crossfade 0))
         (ch1-regions (loop for r in (sound-regions out)
                            when (or (null (region-channels r)) (member 1 (region-channels r)))
                              collect (list (region-start r) (region-end r)))))
    (is equal '((2 4) (4 6)) ch1-regions))

  ;; Silent loop loss: repeat a 7-frame loop 3 times; on [1, 15), join the piece
  ;; to itself and trim to [14, 27). Loop [14, 21) must warn when lost.
  (let* ((s (looped-sound 7 '(0 7)))
         (r (repeat s 3)))
    (multiple-value-bind (out warnings)
        (collecting-warnings
          (apply-to-region r (span 1 15)
                           (lambda (sub) (trim (join-sounds (list sub sub)) (fr 14) (fr 27)))
                           :crossfade 0))
      (is equal '((0 7) (7 14)) (loop-spans out))
      (is equal (list (loop-warning 14 21)) warnings))))

(define-test sliver-mutation-coverage-tests
  :parent nami-sound/tests
  (flet ((scale-reg (s a b out &key reversed-p)
           (muffling
            (apply-to-region s (span a b)
                             (lambda (sub) (test-scale-sound sub out :reversed-p reversed-p))
                             :crossfade 0))))
    ;; 1. Label slivers carried between steps of a region edit.
    (let* ((s (add-label (silent-sound 2) :l (fr 0) :end (fr 2) :text "x"))
           (s1 (insert s s (fr 1)))
           (s2 (scale-reg s1 2 4 1)))
      (is equal '((:l 0 1) (:l 1 2) (:l 2 3)) (label-spans s2)))

    ;; 2. Region slivers kept through a no-op step such as snapshot.
    (let* ((s (add-region (silent-sound 2) :r (fr 0) (fr 2)))
           (s1 (insert s s (fr 1)))
           (s2 (apply-to-region s1 (span 2 4)
                                (lambda (sub) (snapshot (test-scale-sound sub 1) :mid))
                                :crossfade 0)))
      (is equal '((:r 0 1) (:r 1 2) (:r 2 3)) (region-spans s2)))

    ;; 3. A sliver splitting a span: untouching sliver at boundary 2 prevents
    ;;    same-rate [0, 2) and [2, 4) from merging into one span.
    (let* ((s (looped-sound 4 '(0 4)))
           (b0 (muffling (join-sounds (list (muffling (trim s (fr 3) (fr 4)))
                                            (test-scale-sound (muffling (trim s (fr 2) (fr 4))) 3)))))
           (b (muffling (test-scale-sound b0 2)))
           (x (muffling (join-sounds (list (muffling (trim s (fr 0) (fr 2))) b))))
           (c1 (muffling (test-scale-sound x 1))))
      (is equal '() (loop-spans c1)))

    ;; 4. Slivers ordered before heard spans at the same source position.
    ;;    Inside apply-to-region: step 1 creates a deferred sliver [2, 3) at boundary 3
    ;;    between heard [0, 3) (cov [0, 2)) and heard [3, 4) (cov [3, 4)); step 2 scales
    ;;    4 -> 1 so both the sliver and [3, 4) land at output boundary 1.
    (let* ((s (looped-sound 4 '(0 4)))
           (s1 (scale-reg s 0 2 3))
           (s2 (scale-reg s1 4 5 2))
           (out (apply-to-region
                 s2 nil
                 (lambda (x)
                   ;; x is 6 frames: [0, 3) cov [0, 2), [3, 4) cov [2, 3), [4, 6) cov [3, 4).
                   ;; Scaling [3, 6) -> 1 makes [3, 4) a deferred sliver at 3 and [4, 6) heard [3, 4).
                   (let ((y (apply-to-region x (span 3 6)
                                             (lambda (sub) (test-scale-sound sub 1))
                                             :crossfade 0)))
                     ;; y is 4 frames: [0, 3) cov [0, 2), sliver@3 cov [2, 3), [3, 4) cov [3, 4).
                     (test-scale-sound y 1)))
                 :crossfade 0)))
      (is equal '((0 1)) (loop-spans out)))

    ;; 5. Stretch tag keeps equal-rate spans from a scaling separate until
    ;;    sliver hand-off (fails if stretch tag is removed entirely).
    (let* ((s (looped-sound 3 '(0 3)))
           (s1 (scale-reg s 1 2 2))
           (scaled (apply-to-region s1 nil (lambda (x) (test-scale-sound x 2)) :crossfade 0))
           (joined (join-sounds (list (muffling (trim scaled (fr 0) (fr 1)))
                                      (muffling (trim s (fr 2) (fr 3)))))))
      (is equal '((0 2)) (loop-spans joined)))))

(define-test nested-region-function-regression-tests
  :parent nami-sound/tests
  ;; 1. Stretch tag is ignored when channels are mixed mid-edit.
  ;;    Stereo, 2 frames; on channel 0 of [0, 1): repeat, scale to 1; then blend.
  (let* ((s (add-region (silent-sound 2 :channels 2) :all (fr 0) (fr 2)))
         (out (apply-to-region
               s nil
               (lambda (x)
                 (let ((y (apply-to-region x (make-selection 0 1 :channels '(0))
                                           (lambda (sub) (test-scale-sound (repeat sub 2) 1))
                                           :crossfade 0)))
                   (remix y '((0.8d0 0.2d0) (0.2d0 0.8d0))))))))
    (is equal '((:all 0 2 nil)) (region-rows out)))

  ;; 2a. Each cut through a sliver decides separately (earlier output keeps it).
  ;;     Mono, 3 frames, function on [0, 2); on [1, 2): join to itself, scale to 1;
  ;;     on [0, 1): replace [0, 1) with itself; then cut [1, 2).
  (let* ((s (add-region (silent-sound 3) :all (fr 0) (fr 3)))
         (out (apply-to-region
               s (span 0 2)
               (lambda (x)
                 (let* ((y (apply-to-region x (span 1 2)
                                            (lambda (sub) (test-scale-sound (join-sounds (list sub sub)) 1))
                                            :crossfade 0))
                        (z (apply-to-region y (span 0 1) #'identity :crossfade 0)))
                   (cut z (fr 1) (fr 2))))
               :crossfade 0)))
    (is equal '((:all 0 2 nil)) (region-rows out)))

  ;; 2b. Smaller chain for per-cut sliver sides (also keeps loop [0, 1)).
  ;;     Mono, 3 frames, loop [0, 2); in one whole-sound region function:
  ;;     scale [1, 3) to 1; trim to [0, 1); insert the piece into itself at 0; trim to [1, 2).
  (let ((s (looped-sound 3 '(0 2))))
    (multiple-value-bind (out warnings)
        (collecting-warnings
          (apply-to-region
           s nil
           (lambda (x)
             (let* ((y (apply-to-region x (span 1 3)
                                        (lambda (sub) (test-scale-sound sub 1))
                                        :crossfade 0))
                    (p (trim y (fr 0) (fr 1)))
                    (ins (insert p p (fr 0))))
               (trim ins (fr 1) (fr 2))))))
      (is equal '((0 1)) (loop-spans out))
      (is equal '() warnings)))

  ;; 3a. A no-op step must not leak stretch tags across channels.
  ;;     Stereo, 3 frames, function on [1, 3); on channel 0 of [1, 2): scale to 2, then 1;
  ;;     on [1, 2): trim to all of itself; then scale to 1.
  (let* ((s (add-region (silent-sound 3 :channels 2) :all (fr 0) (fr 3)))
         (out (apply-to-region
               s (span 1 3)
               (lambda (x)
                 (let* ((y (apply-to-region x (make-selection 0 1 :channels '(0))
                                            (lambda (sub) (test-scale-sound (test-scale-sound sub 2) 1))
                                            :crossfade 0))
                        (z (apply-to-region y (span 0 1)
                                            (lambda (sub) (trim sub (fr 0) (fr 1)))
                                            :crossfade 0)))
                   (test-scale-sound z 1)))
               :crossfade 0)))
    (is equal '((:all 0 2 (0)) (:all 0 2 (1))) (region-rows out)))

  ;; 3b. A step on channel 0 must not change channel 1.
  ;;     Stereo, 2 frames, function on channel 1 of [1, 2): scale to 2;
  ;;     on channel 0 of [1, 2): swap, repeat, scale to 1; reverse [1, 2), scale to 1.
  (let* ((s (add-region (silent-sound 2 :channels 2) :all (fr 0) (fr 2)))
         (out (apply-to-region
               s (make-selection 1 2 :channels '(1))
               (lambda (sub)
                 (let* ((x (test-scale-sound sub 2))
                        (y (apply-to-region x (make-selection 1 2 :channels '(0))
                                            (lambda (c0)
                                              (test-scale-sound
                                               (repeat (remix c0 '((0 1) (1 0))) 2) 1))
                                            :crossfade 0))
                        (z (reverse-sound y :region (span 1 2) :crossfade 0)))
                   (test-scale-sound z 1)))
               :crossfade 0)))
    (is equal '((:all 0 2 nil)) (region-rows out)))

  ;; 3b (smaller chain, no blend or swap): stereo, 3 frames, :all over everything.
  ;;     In one whole-sound region function: on channel 0 of [0, 1), join three copies
  ;;     and scale to 1; scale [1, 2) to 2, reversed; trim to [1, 4).
  (let* ((s (add-region (silent-sound 3 :channels 2) :all (fr 0) (fr 3)))
         (out (apply-to-region
               s nil
               (lambda (x)
                 (let* ((y (apply-to-region x (make-selection 0 1 :channels '(0))
                                            (lambda (sub)
                                              (test-scale-sound (join-sounds (list sub sub sub)) 1))
                                            :crossfade 0))
                        (z (apply-to-region y (span 1 2)
                                            (lambda (sub) (test-scale-sound sub 2 :reversed-p t))
                                            :crossfade 0)))
                   (trim z (fr 1) (fr 4)))))))
    (is equal '((:all 0 2 nil) (:all 2 3 nil)) (region-rows out)))

  ;; 4. A loop keeps its identity inside a region function.
  ;;    Mono, 1 frame, loop [0, 1); region function: join to itself, scale to 1;
  ;;    then replace [0, 1) of the original with the result -> no warning.
  (let* ((s (looped-sound 1 '(0 1)))
         (res (apply-to-region s nil
                               (lambda (x) (test-scale-sound (join-sounds (list x x)) 1)))))
    (multiple-value-bind (out warnings)
        (collecting-warnings
          (apply-to-region s (span 0 1) (constantly res) :crossfade 0))
      (is equal '((0 1)) (loop-spans out))
      (is equal '() warnings))))

(define-test spread-and-origin-interval-tests
  :parent nami-sound/tests
  ;; 1. Blocker: merge-channels inside a region function must not double labels
  ;;    or loops when channels were scaled separately (both nil and (span 0 4)).
  (let* ((s (add-label (looped-sound 4 '(1 3)) :l (fr 1) :end (fr 4)))
         (s (merge-channels (list s s)))
         (path (make-temp-audio-path "spread-merge" "wav")))
    (unwind-protect
         (dolist (reg (list nil (span 0 4)))
           (let ((out (apply-to-region
                       s reg
                       (lambda (x)
                         (let ((parts (split-channels x)))
                           (merge-channels (list (test-scale-sound (first parts) 8)
                                                 (test-scale-sound (second parts) 8)))))
                       :crossfade 0)))
             (is equal '((2 6)) (loop-spans out))
             (is equal '((:l 2 8)) (label-spans out))
             (write-sound out path :bit-depth :pcm16)
             (is equal '((2 6)) (loop-spans (read-sound path :format :f64)))))
      (when (probe-file path) (delete-file path))))

  ;; 2. Ruling: labels and loops spread to all channels at a mid-edit merge, as
  ;;    separate copies where channels differ. 3 stereo frames, loop [1, 3);
  ;;    a function on [0, 2) reverses channel 0, then merges -> loop dropped.
  (let ((s (looped-sound 3 '(1 3))))
    (setf s (merge-channels (list s s)))
    (multiple-value-bind (out warnings)
        (collecting-warnings
          (apply-to-region
           s (span 0 2)
           (lambda (sub)
             (let ((parts (split-channels sub)))
               (merge-channels (list (reverse-sound (first parts)) (second parts)))))
           :crossfade 0))
      (is equal '() (loop-spans out))
      (is equal (list (loop-warning 1 3)) warnings)))

  ;; 3. Channel 0 has one sliver [1, 2) at boundary 1, and channel 1 has two like it. The
  ;;    mix makes the first of those one with channel 0's, and there is one region.
  (let* ((s (add-region (silent-sound 3 :channels 2) :r (fr 0) (fr 3)))
         (out (apply-to-region
               s nil
               (lambda (x)
                 (let* ((parts (split-channels x))
                        (l (first parts))
                        (r (second parts))
                        ;; c0: [0,1) + (scale ([1,2) + [2,3)*2) -> 1) => 1 sliver [1,2) at 1
                        (c0 (join-sounds
                             (list (trim l (fr 0) (fr 1))
                                   (test-scale-sound
                                    (join-sounds (list (trim l (fr 1) (fr 2))
                                                       (test-scale-sound (trim l (fr 2) (fr 3)) 2)))
                                    1))))
                        ;; c1: [0,1) + (scale ([1,2) + [1,2) + [2,3)*4) -> 1) => 2 slivers [1,2) at 1
                        (c1 (join-sounds
                             (list (trim r (fr 0) (fr 1))
                                   (test-scale-sound
                                    (join-sounds (list (trim r (fr 1) (fr 2))
                                                       (trim r (fr 1) (fr 2))
                                                       (test-scale-sound (trim r (fr 2) (fr 3)) 4)))
                                    1)))))
                   (remix (merge-channels (list c0 c1)) '((0.5d0 0.5d0) (0.5d0 0.5d0))))))))
    (is equal '((:r 0 2 nil)) (region-rows out)))

  ;; 4a. Origin intervals are mirrored when reversed.
  (let* ((s (looped-sound 7 '(0 7)))
         (r (repeat s 3)))
    (multiple-value-bind (out warnings)
        (collecting-warnings
          (apply-to-region r (span 1 15)
                           (lambda (sub)
                             (reverse-sound (trim (reverse-sound (join-sounds (list sub sub)))
                                                  (fr 1) (fr 14))))
                           :crossfade 0))
      (is equal '((0 7) (7 14)) (loop-spans out))
      (is equal (list (loop-warning 14 21)) warnings)))

  ;; 4b. A snapshot keeps origin intervals.
  (let* ((s (looped-sound 7 '(0 7)))
         (r (repeat s 3)))
    (multiple-value-bind (out warnings)
        (collecting-warnings
          (apply-to-region r (span 1 15)
                           (lambda (sub)
                             (trim (snapshot (join-sounds (list sub sub)) :mid) (fr 14) (fr 27)))
                           :crossfade 0))
      (is equal '((0 7) (7 14)) (loop-spans out))
      (is equal (list (loop-warning 14 21)) warnings)))

  ;; 4c. A cut's side flips when its piece is reversed.
  (let ((s (looped-sound 4 '(0 3))))
    (multiple-value-bind (out warnings)
        (collecting-warnings
          (apply-to-region
           s nil
           (lambda (x)
             (let* ((y (apply-to-region x (span 2 4)
                                        (lambda (sub) (test-scale-sound sub 1))
                                        :crossfade 0))
                    (p (trim y (fr 0) (fr 2)))
                    (rp (trim (reverse-sound y) (fr 1) (fr 3))))
               (join-sounds (list p rp))))))
      (is equal '((0 2) (2 4)) (loop-spans out))
      (is equal '() warnings)))

  ;; 4d. A removed region doesn't keep its slivers (even when only a sliver remains).
  (let* ((s (add-region (silent-sound 3) :r (fr 0) (fr 2)))
         (y (apply-to-region s (span 1 3)
                             (lambda (sub) (remove-region (test-scale-sound sub 1) :r))
                             :crossfade 0))
         (joined (join-sounds (list (trim y (fr 0) (fr 1)) (trim s (fr 1) (fr 2))))))
    (is equal '((:r 0 2)) (region-spans joined)))

  ;; 5. %name-slivers shares one origin across channels for matching new slivers
  ;;    so swapping channels on the :after side of a cut still drops the :after sliver.
  (let* ((s (add-region (silent-sound 4 :channels 2) :r (fr 0) (fr 4)))
         ;; Reverse [0, 2) on ch 0 so ch 0 and ch 1 are separate region objects;
         ;; stretch [0, 2) -> 3 and [4, 5) -> 2 (total 6 frames) so scaling 6 -> 2
         ;; collapses [3, 4) (cov [2, 3)) into two separate new per-channel slivers
         ;; at boundary 1 in the same step.
         (s1 (reverse-sound s :region (make-selection 0 2 :channels '(0)) :crossfade 0))
         (s2 (apply-to-region s1 (span 0 2) (lambda (sub) (test-scale-sound sub 3)) :crossfade 0))
         (s3 (apply-to-region s2 (span 4 5) (lambda (sub) (test-scale-sound sub 2)) :crossfade 0))
         (out (apply-to-region
               s3 nil
               (lambda (x)
                 (let* ((y (test-scale-sound x 2))
                        (p (trim y (fr 0) (fr 1)))
                        (q (remix (trim y (fr 1) (fr 2)) '((0 1) (1 0)))))
                   (join-sounds (list p (silent-sound 1 :channels 2) q))))))
         (ch1-regions (loop for r in (sound-regions (cut out (fr 1) (fr 2)))
                            when (or (null (region-channels r)) (member 1 (region-channels r)))
                              collect (list (region-start r) (region-end r)))))
    (is equal '((0 2)) ch1-regions)))

(define-test model3-regression-tests
  :parent nami-sound/tests
  ;; 1. Merging two copies of a loop onto one stereo sound keeps both loops'
  ;;    origin intervals so neither triggers a false lost-loop warning.
  (let ((rep (repeat (looped-sound 1 '(0 1)) 2)))
    (multiple-value-bind (out warnings)
        (collecting-warnings
          (apply-to-region
           rep nil
           (lambda (x)
             (merge-channels (list (trim x (fr 0) (fr 1))
                                   (trim x (fr 1) (fr 2)))))))
      (is equal '((0 1)) (loop-spans out))
      (is equal '() warnings)))

  ;; 2. Unmatched sliver at the edge of a mid-edit channel mix settles in
  ;;    segment emission order across copies, dropping the later :after side.
  (let* ((s (add-region (silent-sound 2 :channels 2) :all (fr 0) (fr 2)))
         (out (apply-to-region
               s nil
               (lambda (x)
                 (let ((y (apply-to-region
                           x (make-selection 1 2 :channels '(1))
                           (lambda (sub) (test-scale-sound (join-sounds (list sub sub)) 1))
                           :crossfade 0)))
                   (apply-to-region
                    y (span 0 1)
                    (lambda (sub) (remix sub '((0.8d0 0.2d0) (0.2d0 0.8d0))))
                    :crossfade 0))))))
    (is equal '((:all 0 2 nil)) (region-rows out)))

  ;; 3. When two copies of a loop start at the same frame, the lower channel's
  ;;    copy keeps its identity so replacing [0, 1) drops [0, 1), not [0, 2).
  (let* ((s (looped-sound 2 '(0 2)))
         (v1 (apply-to-region
              s nil
              (lambda (x)
                (let* ((j (join-sounds (list x x)))
                       (c1 (test-scale-sound j 1))
                       (ins (insert c1 (silent-sound 1) (fr 1)))
                       (m (merge-channels (list x ins))))
                  (first (split-channels m)))))))
    (multiple-value-bind (out warnings)
        (collecting-warnings
          (apply-to-region v1 (span 0 1) (constantly s) :crossfade 0))
      (is equal '((0 2)) (loop-spans out))
      (is equal (list (loop-warning 0 1)) warnings)))

  ;; 4. Runs and slivers of loops are sorted with a strict weak ordering;
  ;;    without it, loops are lost, doubled, or invented (including in written files).
  (let* ((s (looped-sound 3 '(1 3)))
         (path (make-temp-audio-path "loop-seq-order" "wav")))
    (unwind-protect
         (multiple-value-bind (out warnings)
             (collecting-warnings
               (apply-to-region
                s nil
                (lambda (x)
                  (let* ((a (insert x x (fr 2)))
                         (b (overlay a a :at (fr 1)))
                         (c (overlay b b :at (fr 5)))
                         (d (insert c c (fr 5))))
                    (test-scale-sound d 1)))))
           (is equal '() (loop-spans out))
           (is equal (list (loop-warning 1 3)) warnings)
           (write-sound out path)
           (is equal '() (loop-spans (read-sound path :format :f64))))
      (when (probe-file path) (delete-file path))))

  ;; 5. Merging origin intervals by (start, end) prevents exponential doubling
  ;;    across repeated split/merge rounds in one region function (both on
  ;;    identical channels and on separately stretched channels).
  (let* ((s (make-sound-from-arrays
             (list (make-array 4 :initial-element 0.0d0)
                   (make-array 4 :initial-element 0.0d0))
             :sample-rate 1000 :format :f64
             :metadata '(:loops ((:mode :forward :start 1 :end 3 :count 0)))))
         (counts '()))
    (multiple-value-bind (out warnings)
        (collecting-warnings
          (apply-to-region
           s nil
           (lambda (x)
             (let ((cur x))
               (dotimes (i 18 cur)
                 (setf cur (if (evenp i)
                               (merge-channels (split-channels cur))
                               (let ((target (if (= (mod i 4) 1) 8 4)))
                                 (merge-channels
                                  (mapcar (lambda (c) (test-scale-sound c target))
                                          (split-channels cur))))))
                 (push (first (nami-sound::%loop-origin-counts cur)) counts))))))
      (is equal '((2 6)) (loop-spans out))
      (is equal '() warnings)
      (is = 18 (length counts))
      (true (every (lambda (n) (= n 1)) counts)))))

(define-test reversed-marks-mirror-tests
  :parent nami-sound/tests
  ;; Reversed marks use the true mirror of forward scaling: scale-then-reverse
  ;; matches reversed scaling for every mark position, and regions/loops agree
  ;; across reverse-then-scale, scale-then-reverse, and reversed scaling.
  (dolist (pair '((4 10) (10 7) (10 3) (10 20)))
    (destructuring-bind (n m) pair
      (let ((s (make-sound-from-arrays (make-array n :initial-element 0.0d0)
                                       :sample-rate 1000 :format :f64
                                       :metadata (list :loops (list (list :mode :forward :start 1 :end (1- n) :count 0))))))
        (setf s (add-region s :r (fr 1) (fr (1- n))))
        (dotimes (p (1+ n))
          (setf s (add-mark s (intern (format nil "M~D" p) :keyword) (fr p))))
        (let ((rev-scaled (test-scale-sound s m :reversed-p t))
              (scale-then-rev (reverse-sound (test-scale-sound s m))))
          (is equal (sound-view scale-then-rev :mark) (sound-view rev-scaled :mark))
          (is equal (sound-view scale-then-rev :region) (sound-view rev-scaled :region))
          (is equal (sound-view scale-then-rev :loop) (sound-view rev-scaled :loop))))))
  ;; Ruling 5: reversing a 1-frame sound mirrors marks like any other (p -> N - p):
  ;; an end mark at 1 moves to 0.
  (let* ((s (add-mark (add-mark (float-sound 1) :m0 (fr 0)) :mend (fr 1)))
         (r (reverse-sound s)))
    (is equal '((:m0 0) (:mend 0))
        (mapcar (lambda (m) (list (mark-name m) (mark-position m))) (sound-marks r)))))

(define-test scaled-mutation-and-empty-rate-tests
  :parent nami-sound/tests
  ;; 1. BWF time-reference uses ROUND, not FLOOR: 1 * 5000 / 3000 = 5/3 -> 2 (not 1).
  (let* ((s (make-sound-from-arrays (make-array 3 :initial-element 0.0d0)
                                    :sample-rate 3000 :format :f64
                                    :metadata '(:bwf (:time-reference 1))))
         (r (test-scale-sound s 5 :rate 5000)))
    (is = 2 (getf (getf (sound-metadata r) :bwf) :time-reference)))
  ;; 2. %backward-p on 1 source frame stretched to 4 and reversed: direction is -1,
  ;;    so joining forward [0,2) with reversed [2,4) stays 2 regions, not 1.
  (let* ((s (add-region (float-sound 1) :r (fr 0) (fr 1)))
         (fwd (test-scale-sound s 4))
         (rev (test-scale-sound s 4 :reversed-p t))
         (joined (join-sounds (list (trim fwd (fr 0) (fr 2))
                                    (trim rev (fr 2) (fr 4))))))
    (is equal '((:r 0 2) (:r 2 4)) (region-spans joined)))
  ;; 3. Empty sound on a rate change: preserves frame-0 mark/region/label,
  ;;    scales BWF time-reference, and strips raw markers.
  (let* ((s (make-sound-from-arrays (make-array 0 :element-type 'double-float)
                                    :sample-rate 48000 :format :f64
                                    :metadata '(:bwf (:time-reference 48000)
                                                :markers ((:name "m" :position 0)))))
         (s (add-mark s :m0 (fr 0)))
         (s (add-region s :z (fr 0) (fr 0)))
         (s (add-label s :p (fr 0) :end (fr 0) :text "pt"))
         (r (test-scale-sound s 0 :rate 44100)))
    (is = 44100 (sound-rate r))
    (is equal '((:m0 0)) (mapcar (lambda (m) (list (mark-name m) (mark-position m))) (sound-marks r)))
    (is equal '((:z 0 0)) (region-spans r))
    (is equal '((:p 0 0)) (label-spans r))
    (is = 44100 (getf (getf (sound-metadata r) :bwf) :time-reference))
    (is eq nil (getf (sound-metadata r) :markers)))
  ;; 3b. Empty sound BWF rounding: time-reference 1, 3000 -> 5000 Hz gives 2 (not 1).
  (let* ((s (make-sound-from-arrays (make-array 0 :element-type 'double-float)
                                    :sample-rate 3000 :format :f64
                                    :metadata '(:bwf (:time-reference 1))))
         (r (test-scale-sound s 0 :rate 5000)))
    (is = 2 (getf (getf (sound-metadata r) :bwf) :time-reference)))
  ;; 4. Span merging must not ignore coverage gaps (cut [4, 6) out of loop [0, 10)).
  (let* ((s (make-sound-from-arrays (make-array 10 :initial-element 0.0d0)
                                    :sample-rate 1000 :format :f64
                                    :metadata '(:loops ((:mode :forward :start 0 :end 10 :count 0)))))
         (c (muffling (cut s (fr 4) (fr 6)))))
    (is equal '() (loop-spans c))))

;;; Lanes, on their own

(defun lane-from (copy place &rest rows)
  "A lane of annotation 1 with a part for each (START LENGTH DIR COV-START COV-END) in ROWS."
  (nami-sound::make-lane
   :id 1 :copy copy :place place
   :parts (coerce (loop for (start length dir cov-start cov-end) in rows
                        for seq from 0
                        collect (nami-sound::make-part :start start :length length :dir dir :seq seq
                                                       :cov-start cov-start :cov-end cov-end))
                  'simple-vector)))

(defun lane-rows (lane)
  "The parts of LANE as LANE-FROM takes them."
  (loop for part across (nami-sound::lane-parts lane)
        collect (list (nami-sound::part-start part) (nami-sound::part-length part)
                      (nami-sound::part-dir part)
                      (nami-sound::part-cov-start part) (nami-sound::part-cov-end part))))

(define-test lane-append-tests
  :parent nami-sound/tests
  (flet ((appended (row next &optional stretch next-stretch)
           (let ((parts '()))
             (loop for part across (nami-sound::lane-parts (lane-from 0 0 row next))
                   for tag in (list stretch next-stretch)
                   do (setf (nami-sound::part-stretch part) tag
                            parts (nami-sound::%append-part parts part)))
             (length parts))))
    (is = 1 (appended '(0 2 1 0 1) '(2 4 1 1 3)))
    (is = 1 (appended '(0 2 -1 2 3) '(2 4 -1 0 2)))
    (is = 1 (appended '(0 2 1 0 1) '(2 4 1 1 3) (list :scaling 0) (list :scaling 0)))
    (is = 2 (appended '(0 2 1 0 1) '(2 4 1 1 3) (list :scaling 0) (list :scaling 2)) "another stretch")
    (is = 2 (appended '(0 2 1 0 1) '(2 4 1 1 4)) "another rate")
    (is = 2 (appended '(0 2 1 0 1) '(2 4 -1 1 3)) "another direction")
    (is = 2 (appended '(0 2 1 0 1) '(3 4 1 1 3)) "later")
    (is = 2 (appended '(0 2 1 0 1) '(2 4 1 2 4)) "further on in the original")
    (is = 2 (appended '(0 2 1 0 1) '(2 0 1 1 2)) "a sliver")))

(define-test lane-hand-off-tests
  :parent nami-sound/tests
  (flet ((handed-off (keep-slivers-p &rest rows)
           (lane-rows (nami-sound::%hand-off (apply #'lane-from 0 0 rows) keep-slivers-p))))
    ;; Of three slivers between two heard parts the middle one is as near to both, so the
    ;; earlier part gets it.
    (is equal '((0 2 1 0 4) (2 2 1 4 7))
        (handed-off nil '(0 2 1 0 2) '(2 0 1 2 3) '(2 0 1 3 4) '(2 0 1 4 5) '(2 2 1 5 7)))
    ;; Backward, the coverage goes down.
    (is equal '((0 2 -1 4 7) (2 2 -1 0 4))
        (handed-off nil '(0 2 -1 5 7) '(2 0 -1 4 5) '(2 0 -1 3 4) '(2 2 -1 0 3)))
    ;; A sliver that nothing plays on to has no heard part in its chain.
    (let ((rows '((0 2 1 0 2) (2 0 1 5 6) (2 2 1 2 4))))
      (is equal '((0 2 1 0 2) (2 2 1 2 4)) (apply #'handed-off nil rows))
      (is equal rows (apply #'handed-off t rows)))))

(define-test lane-channel-tests
  :parent nami-sound/tests
  (flet ((groups (layout)
           (loop for group in (mapcan #'nami-sound::%same-on-channels (nami-sound::%lanes-by-copy layout))
                 collect (loop for (channels nil parts) in group
                               collect (cons channels (mapcar #'nami-sound::part-start parts)))))
         (separated (layout &rest rows)
           (let ((new (nami-sound::%separate-copies layout (coerce rows 'vector)
                                                    (lambda (key channel copy)
                                                      (declare (ignore key copy))
                                                      (+ 100 channel)))))
             (loop for lanes across new
                   collect (loop for lane in lanes
                                 collect (cons (nami-sound::lane-copy lane) (lane-rows lane)))))))
    ;; Channel 0 has a run of two rates and one sliver. Channels 1 and 2, which share a lane,
    ;; have the same run, two slivers like that one, and a run of their own.
    (let* ((left (lane-from 0 0 '(0 2 1 0 2) '(2 1 1 2 6) '(3 0 1 6 7)))
           (right (lane-from 0 1 '(0 2 1 0 2) '(2 1 1 2 6) '(3 0 1 6 7) '(3 0 1 6 7) '(5 2 1 0 2)))
           (layout (vector (list left) (list right) (list right))))
      (is equal '((((0) 0 2) ((1 2) 0 2)) (((0) 3) ((1 2) 3)) (((1 2) 3)) (((1 2) 5)))
          (groups layout))
      ;; The second sliver and the run of its own go to a copy named after channel 1.
      (let ((own '(101 (3 0 1 6 7) (5 2 1 0 2)))
            (shared '(0 (0 2 1 0 2) (2 1 1 2 6) (3 0 1 6 7))))
        ;; Outputs with one channel keep what that has as it is.
        (let ((alone '(0 (0 2 1 0 2) (2 1 1 2 6) (3 0 1 6 7) (3 0 1 6 7) (5 2 1 0 2))))
          (is equal `((,shared) (,alone) (,alone) (,shared ,own))
              (separated layout '(0) '(1) '(2) '(0 1 2))))
        (is equal `((,shared ,own) (,shared ,own) (,shared ,own))
            (separated layout '(0 1 2) '(0 1 2) '(0 1 2))))
      ;; A copy that isn't on channel 0 stays what it was.
      (is equal '(((0 (1 2 1 0 2))) ((0 (1 2 1 0 2))))
          (separated (vector '() (list (lane-from 0 0 '(1 2 1 0 2)))) '(0 1) '(0 1)))))
  ;; Channels that play the same share their lanes, also when they're merged from two sounds.
  (let* ((s (repeat (add-label (silent-sound 4) :l (fr 0) :end (fr 3)) 3))
         (stereo (merge-channels (list s s))))
    (dolist (sound (list stereo (cut stereo (fr 1) (fr 2))))
      (let ((layout (nami-sound::%place-lanes (nami-sound::sound-segment-map sound) 2 :label
                                              (lambda (source) (nami-sound::%layout source :label))
                                              #'list)))
        (is = 1 (length (aref layout 0)))
        (is eq (aref layout 0) (aref layout 1))))))

;;; A channel that one output adds to another, and another output passes on alone

(define-test passed-on-channel-keeps-its-regions-tests
  :parent nami-sound/tests
  ;; S has 3 channels of 6 frames, with :R on all of it, and frames 0-3 of channel 1 reversed.
  (let* ((s (reverse-sound (add-region (silent-sound 6 :channels 3) :r (fr 0) (fr 6))
                           :region (make-selection 0 3 :channels '(1)) :crossfade 0))
         ;; A region function on [2, 5) swaps channels 0 and 1 and then swaps them back. The second
         ;; time it also adds the one that was channel 0 to channel 2.
         (mixed (apply-to-region s (span 2 5)
                                 (lambda (x)
                                   (remix (remix x '((0 1 0) (1 0 0) (0 0 1)))
                                          '((0 1 0) (1 0 0) (0 0.3d0 0.3d0))))
                                 :crossfade 0)))
    (flet ((on-channel (sound c)
             (region-spans (remix sound (list (loop for from below 3 collect (if (= from c) 1 0)))))))
      (is equal '((:r 0 6)) (on-channel mixed 0) "nothing was added to channel 0")
      (is equal (on-channel s 1) (on-channel mixed 1) "nor to channel 1")
      ;; Each overlapping copy that a mix makes is one of its own from then on, so a later mix of
      ;; channel 2 with channel 0 has :R more than once.
      (is equal '((:r 0 2) (:r 0 6) (:r 2 5) (:r 5 6))
          (sort-rows (region-spans (remix mixed '((0.3d0 0 0.3d0)))))))))

(define-test snapshot-in-an-edit-keeps-slivers-tests
  :parent nami-sound/tests
  ;; A step that leaves the audio unchanged passes on what the edit hasn't settled yet.
  ;; 4 frames, a label, region or loop [0, 3). A region function scales [2, 4) to 1 frame, so
  ;; that the annotation's last frame gets none, cuts there, joins the two pieces and scales up.
  (loop
    with pieces = '((nil ((:l 0 4) (:l 6 7)) ()) (t ((:l 2 7)) ()))
    for (s spans expected)
      in (list (list (add-label (silent-sound 4) :l (fr 0) :end (fr 3)) #'label-spans pieces)
               (list (add-region (silent-sound 4) :l (fr 0) (fr 3)) #'region-spans pieces)
               ;; Only whole loops are listed. The trim of S drops its loop, and swapped, the
               ;; edit does too: there, the loop has no end before that trim is joined on.
               (list (version-sound (looped-version 4 '((0 3)))) #'loop-spans
                     '((nil ((0 4)) ((0 3))) (t ((2 7)) ((0 3) (0 3))))))
    do (flet ((edited (swapped-p snapshots)
                (flet ((kept (name sound) (if (member name snapshots) (snapshot sound name) sound)))
                  (apply-to-region
                   s nil
                   (lambda (x)
                     (let* ((y (apply-to-region x (span 2 4) (lambda (sub) (test-scale-sound sub 1))
                                                :crossfade 0))
                            (before (kept :before (trim (kept :first y) (fr 0) (fr 2))))
                            (after (kept :after (trim (kept :second y) (fr 2) (fr 3))))
                            (joined (join-sounds (if swapped-p
                                                     (list after before)
                                                     (list before after)))))
                       (test-scale-sound (kept :joined joined) 6)))))))
         (dolist (snapshots '(() (:first) (:second) (:first :second) (:before) (:after) (:joined)
                              (:first :second :before :after :joined)))
           ;; The original's last frame goes on from the annotation only if that doesn't have
           ;; the frame already, from the sliver. The side of the cut that comes first has it.
           (loop for (swapped-p rows dropped) in expected
                 do (multiple-value-bind (out warnings)
                        (collecting-warnings
                          (join-sounds (list (edited swapped-p snapshots) (trim s (fr 2) (fr 3)))))
                      (is equal rows (funcall spans out)
                          "~A, swapped ~A, snapshots ~A" spans swapped-p snapshots)
                      (is equal (loop for (start end) in dropped collect (loop-warning start end)) warnings
                          "~A, swapped ~A, snapshots ~A, warnings" spans swapped-p snapshots)))))))

(defun check-edit (expected edit sound &optional (what "the edit"))
  "Checks the regions, labels, loops and warnings that EDIT, a function, gives for SOUND."
  (multiple-value-bind (out warnings) (collecting-warnings (funcall edit sound))
    (destructuring-bind (regions labels loops dropped) expected
      (is equal regions (region-spans out) "~A: regions" what)
      (is equal labels (label-spans out) "~A: labels" what)
      (is equal loops (loop-spans out) "~A: loops" what)
      (is equal (loop for (start end) in dropped collect (loop-warning start end)) warnings
          "~A: warnings" what))))

(define-test failed-edit-leaves-nothing-behind-tests
  :parent nami-sound/tests
  ;; S has 8 frames, with a region, a label and a loop on [0, 3), and a loop on [3, 5). A region
  ;; function makes [2, 4) one frame, in which the last frame of the first three gets no place of
  ;; its own, and cuts that frame. It also uses a part of a sound with a loop on [1, 3).
  (labels ((original ()
             (add-label (add-region (looped-sound 8 '(0 3) '(3 5)) :r (fr 0) (fr 3))
                        :l (fr 0) :end (fr 3)))
           (edited (s &optional fail-p)
             (apply-to-region
              s nil
              (lambda (x)
                (let* ((scaled (apply-to-region x (span 2 4) (lambda (sub) (test-scale-sound sub 1))
                                                :crossfade 0))
                       (rest (cut scaled (fr 2) (fr 3)))
                       (part (trim (looped-sound 4 '(1 3)) (fr 0) (fr 2))))
                  (when fail-p (error "This edit fails."))
                  (join-sounds (list rest part))))))
           (check-edits (s what)
             (check-edit '(((:r 0 2)) ((:l 0 2)) ((0 2)) ((3 5) (1 3))) #'edited s what)
             ;; Other edits don't report what the failed one lost, and do report their own.
             (check-edit '(((:r 0 3)) ((:l 0 3)) ((0 3) (3 5)) ())
                         (lambda (s) (apply-to-region s nil (lambda (x) (gain x -3.0d0)))) s what)
             (check-edit '(((:r 0 3)) ((:l 0 3)) ((0 3)) ((3 5)))
                         (lambda (s) (trim s (fr 0) (fr 4))) s what)))
    (check-edits (original) "a fresh sound")
    (let ((s (original)))
      (fail (edited s t))
      (check-edits s "after a failed edit"))))

(define-test saved-step-is-settled-in-a-later-edit-tests
  :parent nami-sound/tests
  ;; S has 4 frames, with a region, a label and a loop on [0, 3). Scaling [2, 4) to one frame
  ;; leaves the last frame of all three without a place of its own.
  (let* ((s (add-label (add-region (looped-sound 4 '(0 3)) :r (fr 0) (fr 3)) :l (fr 0) :end (fr 3)))
         (steps (list
                 ;; The last two frames alone. The regions and labels have nothing there.
                 (lambda (x) (test-scale-sound (trim x (fr 2) (fr 4)) 1))
                 ;; All of S. The two frames before cover the third one too.
                 (lambda (x)
                   (apply-to-region x (span 2 4) (lambda (sub) (test-scale-sound sub 1)) :crossfade 0))))
         (alone (muffling (loop for step in steps collect (funcall step s))))
         (saved '()))
    (muffling
      (apply-to-region s nil (lambda (x)
                               (setf saved (loop for step in steps collect (funcall step x)))
                               (join-sounds saved))))
    (loop for (last-two all) in (list alone saved)
          for what in '("made on its own" "saved from a region function")
          do ;; The original's third frame goes on from the first two, which don't cover it.
             (check-edit '(((:r 0 3)) ((:l 0 3)) ((0 2)) ())
                         (lambda (s)
                           (join-sounds
                            (list (apply-to-region
                                   s nil
                                   (lambda (x)
                                     (cut (join-sounds (list (trim x (fr 0) (fr 2)) last-two))
                                          (fr 2) (fr 3))))
                                  (muffling (trim s (fr 2) (fr 3))))))
                         s what)
             ;; Half of what the first two frames cover: from the middle of the second one on. So
             ;; the loop isn't whole.
             (check-edit '(((:r 0 2)) ((:l 0 2)) () ((0 3)))
                         (lambda (s)
                           (apply-to-region
                            s nil
                            (lambda (x) (join-sounds (list (trim x (fr 0) (fr 1)) (trim all (fr 1) (fr 3)))))))
                         s what)
             ;; The loop is reported lost where that version has it, not where S does.
             (check-edit '(((:r 0 1)) ((:l 0 1)) () ((0 2)))
                         (lambda (s)
                           (apply-to-region s nil (lambda (x) (declare (ignore x)) (trim all (fr 1) (fr 3)))))
                         (silent-sound 4) what))))

(define-test labels-keep-their-order-tests
  :parent nami-sound/tests
  ;; The order in which SOUND-LABELS lists labels that start together.
  (flet ((label (s name start end) (add-label s name (fr start) :end (fr end)))
         (names (s) (mapcar #'label-name (sound-labels s))))
    ;; Where an edit makes them start together, they stay in the order they were listed in,
    ;; and are the other way round if it's reversed.
    (let ((s (label (label (label (silent-sound 12) :c 4 10) :a 0 9) :b 2 10)))
      (is equal '(:c :a :b) (names (trim s (fr 6) (fr 12))))
      (is equal '(:a :b :c) (names (trim (trim s (fr 0) (fr 11)) (fr 6) (fr 11)))) ; listed by start
      (is equal '(:c :b :a) (names (reverse-sound s)))
      (is equal '(:c :a :b)
          (names (apply-to-region s nil (lambda (x) (trim (snapshot x :x) (fr 6) (fr 12)))))))
    ;; A label that a step adds is listed after the others by the next step, though :B
    ;; starts later.
    (let ((s (label (label (silent-sound 12) :a 0 9) :b 4 10)))
      (is equal '(:a :b :c)
          (names (apply-to-region s nil (lambda (x) (trim (label (trim x (fr 0) (fr 11)) :c 2 9)
                                                          (fr 6) (fr 11)))))))
    ;; :P is in the first of two sounds added together, but :Q begins first. At frame 6 both
    ;; start. The first sound's label is listed first, and in a region function :Q is.
    (let* ((p (label (silent-sound 4) :p 0 4)) (q (label (silent-sound 6) :q 0 6))
           (first (join-sounds (list (silent-sound 2) p p))) (second (join-sounds (list q q))))
      (flet ((both (x) (overlay x second)))
        (is equal '((:q 0 6) (:p 2 6) (:p 6 10) (:q 6 12)) (label-spans (both first)))
        (is equal '((:q 0 6) (:p 2 6) (:q 6 12) (:p 6 10))
            (label-spans (apply-to-region first nil #'both)))))))

(define-test regions-at-one-frame-keep-their-order-tests
  :parent nami-sound/tests
  ;; The order in which SOUND-REGIONS lists regions that start together. FIND-REGION takes
  ;; the first of them.
  (flet ((region (s name start end &rest channels)
           (add-region s name (fr start) (fr end) :channels channels))
         (names (s) (mapcar #'region-name (sound-regions s)))
         (mixed (s) (remix s '((0.5d0 0.5d0) (0.5d0 0.5d0)))))
    (dolist (s (list (region (region (region (silent-sound 12 :channels 2) :b 2 8) :a 2 8) :c 2 8)
                     ;; On different channels, and as long as each other only once trimmed.
                     (trim (region (region (region (silent-sound 12 :channels 2) :b 2 9 1) :a 2 10) :c 2 8 0)
                           (fr 0) (fr 8))))
      (flet ((check (expected edit)
               (is equal expected (names (funcall edit s)))
               (is equal expected (names (apply-to-region s nil edit)) "in a region function")))
        (check '(:b :a :c) #'identity)
        (check '(:b :a :c) (lambda (x) (cut x (fr 4) (fr 6))))
        (check '(:b :a :c) (lambda (x) (cut x (fr 0) (fr 3))))
        (check '(:b :a :c) #'mixed)
        (check '(:b :a :c) (lambda (x) (cut (mixed x) (fr 1) (fr 4))))
        (check '(:b :a :c) (lambda (x) (test-scale-sound x 5)))
        ;; Reversed, the last one is met first.
        (check '(:c :a :b) #'reverse-sound)
        (check '(:b :a :c) (lambda (x) (reverse-sound (mixed (reverse-sound x)))))))
    ;; A merge lists them by channel, and one that a step adds comes after the others.
    (let ((s (region (region (silent-sound 12 :channels 2) :b 2 8 1) :a 2 8 0)))
      (is equal '(:b :a) (names s))
      (is equal '(:a :b) (names (merge-channels (split-channels s))))
      (is equal '(:a :b) (names (apply-to-region s nil (lambda (x) (merge-channels (split-channels x))))))
      (is equal '(:b :a :c)
          (names (apply-to-region s nil (lambda (x) (cut (region x :c 1 8) (fr 0) (fr 4)))))))))

(define-test regions-mixed-after-scaling-tests
  :parent nami-sound/tests
  ;; Of alike slivers at a mix, the second on one channel isn't the first on the other: it
  ;; goes to that channel's own copy.
  (flet ((check (expected frames recipe)
           (multiple-value-bind (model code) (recipe-spans frames (list :region 0 frames) recipe)
             (is equal expected model)
             (is equal expected code))))
    (check '((0 1) (1 2)) 8
           '(:edit-region (:edit-region s 4 6 (1) ((:join (0 0) ()) (:scale (1) (2)))) nil nil nil
             ((:edit-region (0) (0 5 nil ((:split (0) (1)) (:merge (1 1) ()))))
              (:edit-region (1) (nil nil nil ((:scale-region (0) (0 7 1)) (:blend (1) ()))))))))
  (let* ((s (marked-sound 6 :known :channels 2))
         (original (make-version 's s (ref-add (ref-new 6 2) :region :known 0 6))))
    (multiple-value-bind (version lost warnings)
        (apply-piece-edit
         :edit-region (list (apply-piece-edit :join (list original original original) '()))
         '(7 16 nil
           ((:scale-region-reversed (0) (3 6 15))
            (:edit-region (1) (nil nil nil ((:swap (0) ()) (:cut (0) (12 18)) (:replace-region (2 2) (10 11))
                                            (:split (3) (0)) (:split (0) (0)) (:insert-silence (4) (0 3))
                                            (:scale (6) (29)) (:merge (4 7) ()))))
            (:edit-region (2) (22 26 nil ((:join (0 0) ()) (:scale (1) (1)))))
            (:blend (3) ()))))
      (dolist (rows (list (ref-view (version-model version) :region) (sound-view (version-sound version) :region)))
        (true (find '(26 29) rows :key (lambda (row) (subseq row 1 3)) :test #'equal))
        (false (find '(26 30) rows :key (lambda (row) (subseq row 1 3)) :test #'equal)))
      ;; Also for each version made inside the region functions.
      (is equal '() (remove :exactness (version-mismatches version lost warnings) :key #'first)))))

(define-test mixed-slivers-keep-the-lower-channels-side-tests
  :parent nami-sound/tests
  ;; Channel 0 has a sliver at frame 1, after the cut there. Channel 1 has two like it, one
  ;; before the cut and one after. The mix makes the first two into one, after the cut like
  ;; channel 0's, so the other, in channel 1's own copy, is on the same side and stays.
  (multiple-value-bind (model code)
      (recipe-spans 10 '(:region 0 10)
                    '(:edit-region s nil nil nil
                      ((:edit-region (0) (1 5 (1) ((:insert (0 0) (1)) (:scale (1) (4)))))
                       (:edit-region (1) (1 10 (0) ((:swap (0) ()) (:scale (1) (1)) (:scale (2) (9)))))
                       (:blend (2) ()))))
    (is equal '((0 1) (0 10) (1 3) (3 10)) model)
    (is equal '((0 1) (0 10) (1 3) (3 10)) code))
  ;; Only channels that are added count. Channel 1 has a cut's first side at frame 1, and
  ;; channels 0 and 2, which are the same, its second. At frame 2 all have the second. Output 0
  ;; adds channels 1 and 2, so it keeps the first side, and what's at 2 isn't on that side.
  ;; Output 1 adds all three, and keeps the second. So the regions at 2 differ.
  (let* ((routes '((0) (1) (0)))
         (s (add-region (silent-sound 10) :r (fr 0) (fr 8)))
         (m (ref-add (ref-new 10) :region :r 0 8))
         (code (apply-to-region
                s nil
                (lambda (x)
                  (let* ((shorter (apply-to-region x (span 3 5) (lambda (part) (test-scale-sound part 1))
                                                   :crossfade 0))
                         (y (test-scale-sound (trim shorter (fr 0) (fr 7)) 2))
                         (gap (trim x (fr 8) (fr 9)))
                         (a (trim y (fr 0) (fr 1)))
                         (b (trim y (fr 1) (fr 2)))
                         (two (join-sounds (list (merge-channels (list gap a)) (merge-channels (list b gap))
                                                 (merge-channels (list b b))))))
                    (remix (remix two '((1 0) (0 1) (1 0))) '((0 0.5d0 0.5d0) (0.3d0 0.3d0 0.3d0)))))
                :crossfade 0))
         (model (ref-edit
                 (list m)
                 (lambda (x)
                   (let* ((y (ref-scale (ref-slice (ref-replace x 3 5 (ref-scale (ref-slice x 3 5) 1)) 0 7) 2))
                          (gap (ref-slice x 8 9))
                          (a (ref-slice y 0 1))
                          (b (ref-slice y 1 2))
                          (two (ref-concat (ref-merge (list gap a)) (ref-merge (list b gap))
                                           (ref-merge (list b b))))
                          (three (ref-arrange 3 3 (list (list :model two :route (lambda (c) (nth c routes)))))))
                     (ref-arrange 3 2 (list (list :model (ref-separate-channels three '(:region))
                                                  :route (lambda (c) (if (= c 0) '(1 2) '(0 1 2)))))))))))
    (is equal '((:r 0 1 nil nil) (:r 1 2 nil nil) (:r 2 3 (0) nil) (:r 2 3 (1) nil)) (ref-view model :region))
    (is equal (ref-view model :region) (sound-view code :region))))

;; Frames 3 to 5 of :R become a sliver, at frame 1 of what's left of it. A cut there leaves it at
;; the end of one part and the start of the other. The two parts, one a copy, meet again at
;; frame 1, on different channels, and are mixed. The lower channel's sliver plays first, so it's
;; the one that stays.
(define-test lower-channel-plays-first-at-a-mix-tests
  :parent nami-sound/tests
  (flet ((check (expected &rest merges)
           (let* ((s (add-region (silent-sound 10) :r (fr 0) (fr 8)))
                  (m (ref-add (ref-new 10) :region :r 0 8))
                  (version (version-from-recipe
                            `(:edit-region s nil nil nil
                              ((:scale-region (0) (3 5 1)) (:trim (1) (0 7)) (:scale (2) (2)) (:trim (0) (8 9))
                               (:trim (3) (0 1)) (:trim (3) (1 2)) (:overlay (4 6) (0))
                               ,@merges (:join (8 9) ()) (:blend (10) ())))
                            (make-version 's s m))))
             (is equal expected
                 (loop for (nil start end nil cells) in (ref-runs (version-model version) :region)
                       collect (list start end (cell-cov-lo (first cells))
                                     (cell-cov-hi (first (last cells))))))
             (is equal expected
                 (loop for r in (sound-regions (version-sound version))
                       for spans = (nami-sound::region-spans r)
                       collect (list (region-start r) (region-end r) (fourth (first spans))
                                     (fifth (first (last spans)))))))))
    ;; Rows are (START END FROM TO): that part of :R as it was, from FROM to TO, plays there.
    ;; Channel 1 has the part before the cut, and channel 0 the one after it.
    (check '((0 1 0 3) (1 2 3 8)) '(:merge (4 5) ()) '(:merge (7 4) ()))
    ;; The other way round.
    (check '((0 1 0 5) (1 2 5 8)) '(:merge (5 4) ()) '(:merge (4 7) ()))))

(define-test merged-slivers-keep-their-place-tests
  :parent nami-sound/tests
  ;; A sliver that a mix makes of two is listed where the earlier one was, whichever channel
  ;; that was on.
  (let* ((s (add-region (marked-sound 16 :all :channels 2) :right (fr 0) (fr 16) :channels '(1)))
         (m (ref-add (ref-add (ref-new 16 2) :region :all 0 16) :region :right 0 16 :channels '(1)))
         (version (version-from-recipe
                   '(:edit-region (:insert s s 5) nil nil nil
                     ((:scale (0) (7)) (:scale (1) (1))
                      (:edit-region (2) (0 1 (1) ((:scale-region (0) (0 1 9)) (:join (1 1) ()) (:scale (2) (1)))))
                      (:blend (3) ())))
                   (make-version 's s m))))
    (is equal '((:all 0 1 nil) (:right 0 1 nil)) (region-rows (version-sound version)))
    (is equal (ref-view (version-model version) :region) (sound-view (version-sound version) :region)))
  ;; Channel 1 has two slivers like the one of channel 0, so the second goes to a copy of its
  ;; own. It still counts for where the lower channel's copy is listed.
  (let* ((s (marked-sound 4 :r :channels 2))
         (m (ref-add (ref-new 4 2) :region :r 0 4))
         (version (version-from-recipe
                   '(:edit-region s nil nil nil
                     ((:join (0 0) ()) (:reverse (1) ()) (:scale (2) (1)) (:join (3 0) ())
                      (:split (4) (0)) (:reverse (5) ()) (:scale (6) (3))
                      (:split (4) (1)) (:scale (8) (2)) (:reverse (9) ()) (:scale (10) (3))
                      (:merge (7 11) ()) (:blend (12) ()) (:reverse (13) ())))
                   (make-version 's s m))))
    (is equal '((:r 0 1 nil) (:r 0 3 nil) (:r 1 3 nil)) (region-rows (version-sound version)))
    (is equal (ref-view (version-model version) :region) (sound-view (version-sound version) :region))))

(define-test dropped-sliver-leaves-one-span-tests
  :parent nami-sound/tests
  ;; The first two frames of 8 become a sliver, and the others two frames. The first of those
  ;; is taken with the sliver on both of its sides, and the second put after it again. Only the
  ;; first sliver is kept, so nothing is between the two frames and they share its part evenly.
  (let ((steps '((:scale-region (0) (0 2 1)) (:scale (1) (2)) (:trim (2) (0 1)) (:join (3 3 3) ())
                 (:trim (4) (1 2)) (:trim (2) (1 2)) (:join (5 6) ()))))
    (loop for (kind s annotations spans)
            in (list (list :region (marked-sound 8 :r) #'sound-regions #'nami-sound::region-spans)
                     (list :label (add-label (silent-sound 8) :r (fr 0) :end (fr 8))
                           #'sound-labels #'nami-sound::label-spans))
          for version = (version-from-recipe (list* :edit-region 's nil nil nil (list steps))
                                             (make-version 's s (ref-add (ref-new 8) kind :r 0 8)))
          do (is equal '(((0 2 1 0 8))) (mapcar spans (funcall annotations (version-sound version))) "~A" kind)
             (is equal '((0 4) (4 8))
                 (loop for (nil nil nil nil cells) in (ref-runs (version-model version) kind)
                       append (loop for cell in cells collect (list (cell-cov-lo cell) (cell-cov-hi cell))))
                 "~A, the model's" kind))))

(define-test reversed-piece-keeps-its-sliver-tests
  :parent nami-sound/tests
  ;; The annotation's last frame becomes a sliver at a cut. It's before the cut in the first
  ;; piece. In the second, reversed, it's after the cut as heard, but still before it in its
  ;; own direction: the same side, so both pieces keep it.
  (let ((steps '((:scale-region (0) (2 4 1)) (:trim (1) (0 2)) (:reverse (1) ()) (:trim (3) (1 3))
                 (:join (2 4) ()))))
    (loop for (kind s annotations spans)
            in (list (list :region (add-region (silent-sound 4) :r (fr 0) (fr 3))
                           #'sound-regions #'nami-sound::region-spans)
                     (list :label (add-label (silent-sound 4) :r (fr 0) :end (fr 3))
                           #'sound-labels #'nami-sound::label-spans))
          for version = (version-from-recipe (list* :edit-region 's nil nil nil (list steps))
                                             (make-version 's s (ref-add (ref-new 4) kind :r 0 3)))
          do (is equal '(((0 2 1 0 3)) ((0 2 -1 0 3)))
                 (mapcar spans (funcall annotations (version-sound version))) "~A" kind)
             (is equal '((0 3/2) (3/2 3) (3/2 3) (0 3/2))
                 (loop for (nil nil nil nil cells) in (ref-runs (version-model version) kind)
                       append (loop for cell in cells collect (list (cell-cov-lo cell) (cell-cov-hi cell))))
                 "~A, the model's" kind))))

(define-test region-on-every-channel-by-name-tests
  :parent nami-sound/tests
  ;; A region written with every channel in its list follows those channels, so silence gets
  ;; nothing of it. Any edit writes the list as NIL, also for a region of no length.
  (let ((s (add-region (silent-sound 4 :channels 2) :r (fr 0) (fr 4) :channels '(0 1))) (kept '()))
    (is equal '((:r 0 4 (0))) (region-rows (remix s '((1 0) (0 0)))))
    (apply-to-region s nil (lambda (x)
                             (push (add-region x :point (fr 2) (fr 2) :channels '(0 1)) kept)
                             (first kept))
                     :crossfade 0)
    (is equal '((:r 0 4 nil) (:point 2 2 nil)) (region-rows (first kept)))))

(define-test silent-outputs-of-a-remix-tests
  :parent nami-sound/tests
  ;; An output that a remix leaves silent has the regions that are on every channel.
  (let* ((s (add-region (silent-sound 4 :channels 2) :r (fr 0) (fr 4)))
         (half (merge-channels (list (first (split-channels s)) (silent-sound 4))))
         (left '((1 0) (0 0))))
    ;; The copy is on every channel in one place, and only on channel 0 in another. Each of
    ;; its regions is decided for itself, whichever is listed first.
    (is equal '((:r 0 4 nil) (:r 4 8 (0))) (region-rows (remix (join-sounds (list s half)) left)))
    (is equal '((:r 0 4 (0)) (:r 4 8 nil)) (region-rows (remix (join-sounds (list half s)) left)))
    ;; In a region function, a region that each channel was given by a scaling of its own is
    ;; on each of them, but not one on every channel.
    (flet ((mixed (rows function)
             (region-rows (apply-to-region s nil (lambda (x) (remix (funcall function x) rows))
                                           :crossfade 0)))
           (apart (x)
             (merge-channels (loop for channel in (split-channels x)
                                   collect (test-scale-sound channel 8))))
           (together (x) (test-scale-sound x 8)))
      (is equal '((:r 0 8 (0))) (mixed left #'apart))
      (is equal '() (mixed '((0 0)) #'apart))
      (is equal '((:r 0 8 nil)) (mixed left #'together))
      (is equal '((:r 0 8 nil)) (mixed '((0 0)) #'together))
      ;; Unscaled, what's the same on every channel is one again once they're merged.
      (is equal '((:r 0 4 nil)) (mixed left (lambda (x) (merge-channels (split-channels x)))))))
  ;; A part of no length that a mix gives to both outputs is one, so silence keeps it too, and
  ;; :R stays listed before :P.
  (let ((s (add-region (add-region (silent-sound 6 :channels 2) :r (fr 0) (fr 6))
                       :p (fr 0) (fr 6) :channels '(0))))
    (is equal '((:r 0 1 nil) (:p 0 1 nil))
        (region-rows
         (apply-to-region s nil
                          (lambda (x)
                            (let ((y (test-scale-sound (join-sounds (list x x)) 1)))
                              (reduce #'remix '(((0 0 0 0.4d0) (0.4d0 0 0 0)) ((0.4d0 0.4d0) (0 0.4d0)) ((0 0)))
                                      :initial-value (merge-channels (list y y)))))
                          :crossfade 0)))))

(define-test copies-at-a-mix-tests
  :parent nami-sound/tests
  (labels ((edited (s function) (sound-regions (apply-to-region s nil function :crossfade 0)))
           (rows (regions)
             (mapcar (lambda (r) (list (region-start r) (region-end r) (region-channels r))) regions))
           (apart (x frames odd)        ; each channel by a scaling of its own, ODD by two
             (merge-channels
              (loop for channel in (split-channels x)
                    for c from 0
                    collect (test-scale-sound (if (= c odd)
                                                  (test-scale-sound channel (1+ (floor (sound-frames x) 2)))
                                                  channel)
                                              frames)))))
    ;; What channels 1 and 2 have alike is one region where they're added together.
    (let ((s (add-region (silent-sound 4 :channels 3) :r (fr 1) (fr 4))))
      (is equal '((0 2 nil)) (rows (edited s (lambda (x) (remix (apart x 2 0) '((0 0.4d0 0.4d0))))))))
    ;; Copies that overlap and aren't alike stay separate, also with the same start and end,
    ;; and also when a third channel is added.
    (let ((s (add-region (silent-sound 6) :r (fr 0) (fr 6))))
      (flet ((mixes (x)
               (let ((reversed (reverse-sound x))
                     (late (join-sounds (list (silent-sound 2) (trim x (fr 0) (fr 4))))))
                 (list (remix (merge-channels (list x reversed)) '((0.5d0 0.5d0)))
                       (remix (merge-channels (list x reversed late)) '((0.3d0 0.3d0 0.3d0)))
                       (remix (merge-channels (list x reversed late))
                              '((0 0.3d0 0.3d0) (0.3d0 0.3d0 0.3d0)))
                       (overlay x x :at (fr 0))))))
        (loop for expected in '(((0 6 nil) (0 6 nil))
                                ((0 6 nil) (0 6 nil) (2 6 nil))
                                ((0 6 (1)) (0 6 nil) (2 6 nil))
                                ((0 6 nil) (0 6 nil)))
              for i from 0
              do (is equal expected (rows (sound-regions (nth i (mixes s)))) "mix ~A" i)
                 (is equal expected (rows (edited s (lambda (x) (nth i (mixes x))))) "mix ~A, in an edit" i))))
    ;; Two regions alike but for their text never change places. In the first two edits, the
    ;; copies of each are listed in the order of where the mix's lowest channel has them.
    (flet ((texts (frames function)
             (let ((s (silent-sound frames :channels 3)))
               (dolist (text '("a" "b"))
                 (setf s (add-region s :r (fr 1) (fr frames) :text text)))
               (mapcar #'region-text
                       (edited s (lambda (x) (remix (funcall function x) '((0 0.4d0 0.4d0)))))))))
      (is equal '("a" "a" "b" "b") (texts 6 (lambda (x) (trim (apart x 3 1) (fr 1) (fr 2)))))
      (is equal '("a" "a" "b" "b") (texts 8 (lambda (x) (apart (cut x (fr 5) (fr 7)) 2 1))))
      (is equal '("b" "b" "a" "a") (texts 6 (lambda (x) (apart (reverse-sound x) 2 2)))))
    ;; A region on some of the channels is still one when an edit splits the channels and merges
    ;; them again.
    (let ((s (add-region (silent-sound 6 :channels 3) :r (fr 0) (fr 6) :channels '(2 0))))
      (is equal '((0 6 (0 2)))
          (rows (edited s (lambda (x) (merge-channels (split-channels x)))))))))

(define-test three-channel-mix-tests
  :parent nami-sound/tests
  ;; Three channels, made and mixed in one region function: channels 1 and 2 are added
  ;; together on one output channel, and all three on the other.
  (labels ((mixed (x)
             (remix x '((0 0.5d0 0.5d0) (0.3d0 0.3d0 0.3d0))))
           (model-mixed (m)
             (ref-arrange (ref-frames m) 2 (list (list :model (ref-separate-channels m '(:region))
                                                       :route (lambda (c) (if (= c 0) '(1 2) '(0 1 2)))))))
           (spans-and-channels (rows) (mapcar (lambda (row) (subseq row 1 4)) rows))
           (check (what expected s m edit model-edit)
             (loop for (then after model-after)
                     in (list (list "mixed" #'identity #'identity)
                              (list "then trimmed" (lambda (x) (trim x (fr 0) (fr 3)))
                                    (lambda (m) (ref-slice m 0 3)))
                              (list "then scaled" (lambda (x) (test-scale-sound x 13))
                                    (lambda (m) (ref-scale m 13)))
                              (list "then reversed" #'reverse-sound #'ref-reverse)
                              (list "then joined to itself, in halves"
                                    (lambda (x) (join-sounds (list (trim x (fr 0) (fr 4)) x (trim x (fr 4) (fr 8)))))
                                    (lambda (m) (ref-concat (ref-slice m 0 4) m (ref-slice m 4 8)))))
                   for rows in expected
                   do (is equal rows
                          (spans-and-channels
                           (ref-view (ref-edit (list m) (lambda (m) (funcall model-after (model-mixed (funcall model-edit m)))))
                                     :region))
                          "~A, ~A, the model's" what then)
                      (is equal rows
                          (spans-and-channels
                           (sound-view (apply-to-region s nil (lambda (x) (funcall after (mixed (funcall edit x)))))
                                       :region))
                          "~A, ~A, the code's" what then))))
    (let ((s (add-region (silent-sound 12) :r (fr 1) (fr 11)))
          (m (ref-add (ref-new 12) :region :r 1 11)))
      (check "Channels 1 and 2 alike"
             '(((0 8 (1)) (0 8 nil))
               ((0 3 (1)) (0 3 nil))
               ((0 13 (1)) (0 13 nil))
               ((0 8 (1)) (0 8 nil))
               ((0 4 (1)) (0 4 nil) (12 16 (1)) (12 16 nil) (4 12 (1)) (4 12 nil)))
             s m
             (lambda (x)
               (flet ((scaled (x) (test-scale-sound (test-scale-sound x 3) 8)))
                 (merge-channels (list (scaled (trim x (fr 0) (fr 7))) (scaled x) (scaled x)))))
             (lambda (m)
               (flet ((scaled (m) (ref-scale (ref-scale m 3) 8)))
                 (ref-merge (list (scaled (ref-slice m 0 7)) (scaled m) (scaled m)))))))
    ;; The region is at 0 and at 4 on channel 0, only at 4 on channel 1, and only at 0 on
    ;; channel 2. So channel 2's comes before channel 1's where they're added.
    (let ((s (add-region (silent-sound 4) :r (fr 0) (fr 2)))
          (m (ref-add (ref-new 4) :region :r 0 2)))
      (check "A part of channel 0 on each of the others"
             '(((0 2 nil) (4 6 nil))
               ((0 2 nil))
               ((0 3 nil) (6 10 nil))
               ((2 4 nil) (6 8 nil))
               ((0 2 nil) (12 14 nil) (4 6 nil) (8 10 nil)))
             s m
             (lambda (x)
               (let ((gap (silent-sound 4)))
                 (merge-channels (list (join-sounds (list x x)) (join-sounds (list gap x)) (join-sounds (list x gap))))))
             (lambda (m)
               (let ((gap (ref-new 4)))
                 (ref-merge (list (ref-concat m m) (ref-concat gap m) (ref-concat m gap))))))))
  ;; A mix that leaves channel 2 as it is leaves its region the copy that it was, so it goes
  ;; on where channel 2 is taken by itself.
  (let* ((s (marked-sound 8 :r))
         (three (merge-channels (list s s (reverse-sound s)))))
    (is equal '((:r 0 8 (0)) (:r 0 8 (1)))
        (region-rows (join-sounds (list (remix (trim three (fr 0) (fr 4)) '((0.5d0 0.5d0 0) (0 0 1)))
                                        (remix (trim three (fr 4) (fr 8)) '((1 0 0) (0 0 1)))))))))

;;; Loops
;;;
;;; Chains of edits as recipes (see REFERENCE-MODEL-TESTS), on S. The model has to give the
;;; expected loops and warnings too.

(defun looped-version (frames loops &optional (channels 1))
  "S, FRAMES silent frames with file loops LOOPS, a list of (START END)."
  (let ((m (ref-new frames channels)))
    (loop for (start end) in loops do (setf m (ref-add m :loop :loop start end)))
    (make-version 's (silent-sound frames :channels channels
                                          :metadata (list :loops (loop for (start end) in loops
                                                                       collect (list :mode :forward :start start
                                                                                     :end end :count 0))))
                  m)))

(defun edited-version (recipe original)
  "Returns (VALUES VERSION LOST WARNINGS) of the last edit of RECIPE. Unlike VERSION-FROM-RECIPE,
it makes a version that RECIPE has several times only once."
  (let ((made (make-hash-table :test #'equal)))
    (labels ((version (recipe)
               (cond ((eq recipe 's) original)
                     ((gethash recipe made))
                     (t (let ((sources (loop for x in (rest recipe)
                                             while (or (eq x 's) (and (consp x) (keywordp (first x)))) collect x)))
                          (multiple-value-bind (new lost warnings)
                              (apply-piece-edit (first recipe) (mapcar #'version sources)
                                                (nthcdr (1+ (length sources)) recipe))
                            (values (setf (gethash recipe made) new) lost warnings)))))))
      (version recipe))))

(defun check-loops (what original recipe loops dropped)
  "Checks that RECIPE gives LOOPS, and that its last edit warns about those DROPPED."
  (multiple-value-bind (version lost warnings) (edited-version recipe original)
    (let ((loops (sort-rows loops))
          (expected (sort-rows (loop for (start end) in dropped collect (loop-warning start end)))))
      (is equal loops (ref-view (version-model version) :loop) "~A, the model's loops" what)
      (is equal loops (sound-view (version-sound version) :loop) "~A, the code's loops" what)
      (is equal expected (sort-rows (loop for (start end) in lost collect (loop-warning start end)))
          "~A, dropped by the model" what)
      (is equal expected (sort-rows warnings) "~A, dropped by the code" what))
    version))

(define-test alike-loop-slivers-stay-apart-tests
  :parent nami-sound/tests
  ;; On the left channel, pieces of the loop follow silence and all get no frame when it's scaled
  ;; to one. The first and the last are alike. After a merge, a piece is joined on that goes on
  ;; from one of them. Which of them is last decides whether there's a loop.
  (flet ((joined (pieces next)
           `(:join (:merge (:scale (:insert-silence (:join ,@pieces) 0 5) 1) (:trim s 0 1))
                   (:merge ,next ,next))))
    (let ((s (looped-version 2 '((0 2))))
          (whole (joined '((:trim s 0 1) s (:trim s 0 1)) '(:trim s 1 2))))
      (check-loops "The last piece goes on into the next" s whole '((1 2)) '())
      (check-loops "That loop cut off" s `(:cut ,whole 1 2) '() '((1 2)))
      (check-loops "S replaced by that loop" s `(:replace-region (:merge s s) ,whole 0 2) '((1 2)) '()))
    (check-loops "Only the middle piece would go on" (looped-version 3 '((0 3)))
                 (joined '((:trim s 0 1) (:trim s 0 2) (:trim s 0 1)) '(:trim s 2 3))
                 '() '())))

(define-test alike-loop-slivers-in-a-file-tests
  :parent nami-sound/tests
  ;; The same with exported operations only, from a file to a file.
  (let ((in (make-temp-audio-path "slivers-in" "wav")) (out (make-temp-audio-path "slivers-out" "wav")))
    (unwind-protect
         (muffling
           (write-sound (make-sound-from-arrays (list (make-array 96 :initial-element 0.1d0))
                                                :sample-rate 48000 :format :f64
                                                :metadata '(:loops ((:mode :forward :start 0 :end 2 :count 0))))
                        in :format :wav)
           (flet ((silence (frames) (make-silence (fr frames) :channels 1 :sample-rate 48000)))
             (let* ((s (read-sound in))
                    (first-half (trim s (fr 0) (fr 1)))
                    (second-half (trim s (fr 1) (fr 2)))
                    (pieces (join-sounds (list (silence 96) first-half (trim s (fr 0) (fr 2)) first-half
                                               (silence 2))))
                    (left (resample (trim (resample pieces 4000) (fr 0) (fr 8)) 48000))
                    (right (join-sounds (list first-half (silence (1- (sound-frames left))))))
                    (joined (join-sounds (list (merge-channels (list left right))
                                               (merge-channels (list second-half second-half))))))
               (is equal '((96 97)) (loop-spans joined))
               (write-sound joined out :format :wav)
               (is equal '((96 97)) (loop-spans (read-sound out))))))
      (dolist (path (list in out)) (when (probe-file path) (delete-file path))))))

(define-test merged-loop-slivers-stay-apart-tests
  :parent nami-sound/tests
  ;; These slivers have all of a loop, so they never show in a result, but a version keeps each.
  (loop for (frames loops recipe expected)
          in '((8 ((3 4) (6 7))
                (:merge (:split (:swap (:scale-reversed s 2)) 0)
                 (:scale (:join (:join (:scale (:scale-reversed (:split s 0) 2) 3)
                                       (:scale (:scale-reversed (:split s 0) 2) 3))
                                (:scale-reversed (:scale-reversed (:split s 0) 2) 17)
                                (:split (:swap (:scale-reversed s 2)) 0))
                         2))
                (0 0 0 0 1 1 2 2))
               (4 ((1 2) (3 4))
                (:merge (:trim (:trim (:replace-region (:split s 0) (:split s 0) 1 3) 5 6) 0 1)
                 (:scale (:join (:scale (:replace-region (:split s 0) (:split s 0) 1 3) 4)
                                (:scale (:replace-region (:split s 0) (:split s 0) 1 3) 4)
                                (:scale (:replace-region (:split s 0) (:split s 0) 1 3) 4))
                         1))
                (0 0 0 0 1 1 1 1 1))
               (4 ((0 1) (2 4))
                (:merge (:insert-silence (:split (:join s s) 1) 5 3)
                 (:scale (:scale (:insert-silence (:split (:join s s) 1) 5 3) 1) 11))
                (0 0 0 11)))
        do (let ((version (edited-version recipe (looped-version frames loops 2))))
             (is equal expected
                 (loop for cells across (aref (ref-gaps (version-model version)) 0)
                       for position from 0
                       append (loop for cell in cells collect position)))
             (is equal expected
                 (sort (loop for track in (nami-sound::sound-loop-tracks (version-sound version))
                             for start = (nami-sound::loop-track-start track)
                             when (= start (nami-sound::loop-track-end track)) collect start)
                       #'<)))))

(define-test alike-loop-slivers-on-two-of-three-channels-tests
  :parent nami-sound/tests
  ;; Channel 0 has the slivers A S A, channel 2 has A A A, and channel 1 has A as a frame. The
  ;; first two A's are the same on channels 0 and 2. The third A and the frame are copies of
  ;; their own, so only channel 0's last A goes on into the frame that's joined on.
  (let ((s (looped-version 2 '((0 2))))
        (merged '(:merge (:scale (:insert-silence (:join (:trim s 0 1) s (:trim s 0 1)) 0 5) 1)
                         (:trim s 0 1)
                         (:scale (:insert-silence (:join (:trim s 0 1) (:trim s 0 1) (:trim s 0 1)) 0 5) 1)))
        (next '(:trim s 1 2)))
    (check-loops "Merged" s merged '() '())
    (check-loops "Joined" s `(:join ,merged (:merge ,next ,next ,next)) '((1 2)) '())))

(define-test loop-copies-separated-before-hand-off-tests
  :parent nami-sound/tests
  ;; A merge on its own makes the channels' copies separate before it hands off slivers, as in a
  ;; region function.
  (let ((pieces '(:insert (:join (:scale s 4) (:scale s 4)) s 3)))
    (check-loops "One frame" (looped-version 1 '((0 1)) 2)
                 `(:merge (:repeat (:scale (:split ,pieces 0) 1)) (:scale (:split ,pieces 1) 2))
                 '((0 1) (1 2)) '()))
  (let ((reversed '(:reverse (:edit-region s 11 14 (0)
                              ((:split (0) (1)) (:insert (1 1) (2)) (:split (0) (0))
                               (:edit-region (3) (0 3 nil ((:scale (0) (8)) (:scale (1) (4)) (:join (2 0) nil))))
                               (:reverse (4) nil) (:scale (5) (6)) (:merge (2 6) nil) (:scale (7) (3)))))))
    (check-loops "A chain found by the stress run" (looped-version 16 '((5 7) (9 15)) 2)
                 `(:merge
                   (:scale (:split (:scale-region-reversed ,reversed 5 13 13) 0) 4)
                   (:scale (:edit-region (:split ,reversed 1) 2 3 nil
                            ((:split (0) (0)) (:join (1 1) nil) (:split (0) (0))
                             (:edit-region (3) (0 1 nil
                                                ((:scale (0) (19)) (:scale (1) (2)) (:join (2 0) nil)
                                                 (:split (2) (0)) (:join (4 4) nil) (:scale (5) (21))
                                                 (:split (5) (0)) (:reverse-region (7) (0 2))
                                                 (:scale-reversed (8) (12)) (:scale (9) (21))
                                                 (:merge (6 10) nil) (:split (11) (0)))))
                             (:trim (4) (15 20)) (:scale (5) (2)) (:merge (2 6) nil) (:split (7) (0))))
                           4))
                 '((2 3)) '((0 2)))))

(define-test merge-keeps-a-loops-name-on-its-copy-tests
  :parent nami-sound/tests
  ;; Copies of a loop that start together, were split off equally often and were on one channel
  ;; before a merge. The one that had the loop's name there keeps it.
  (check-loops "Copies [0, 1), which has the name, and [0, 8)" (looped-version 4 '((2 4)) 2)
               '(:replace-region
                 (:edit-region (:join s s) nil nil nil
                  ((:split (0) (0))
                   (:edit-region (0) (2 5 nil ((:scale (0) (1)) (:join (0 1) ()) (:scale-reversed (2) (17)))))
                   (:edit-region (2) (nil nil nil ((:repeat (0) ()) (:trim (1) (24 28)) (:scale (2) (44))
                                                   (:merge (1 3) ()) (:split (4) (0)))))
                   (:scale (3) (8))
                   (:merge (1 4) ())))
                 s 1 1)
               '((0 1) (3 5) (6 7) (6 8) (8 9) (10 11) (10 12)) '((0 8)))
  (let ((edited '(:edit-region s nil nil nil
                  ((:split (0) (1))
                   (:edit-region (1) (8 10 nil ((:scale (0) (2)) (:reverse (0) nil) (:join (2 2) nil))))
                   (:split (0) (1))
                   (:edit-region (3) (nil nil nil
                                      ((:join (0 0) nil) (:split (1) (0)) (:join (2 2) nil)
                                       (:scale-reversed (3) (13)) (:split (1) (0)) (:trim (5) (0 13))
                                       (:merge (4 6) nil) (:split (7) (0)))))
                   (:merge (2 4) nil)))))
    (check-loops "A chain found by the stress run" (looped-version 11 '((0 11)) 2)
                 `(:replace-region (:join s (:scale ,edited 2)) ,edited 9 13)
                 '((9 12) (9 20) (12 16) (16 19) (19 22)) '())))

(define-test merge-with-a-lower-channel-moves-no-name-tests
  :parent nami-sound/tests
  ;; One channel has two copies of S's loop, [0, 2) and [0, 4), and the second has the name. The
  ;; last step merges it with a lower channel that has half of the loop, which leaves both with
  ;; equal standing. The lower channel has neither whole, so the other one decides: [0, 4) came
  ;; first there, and keeps the name. Putting S in place of everything loses [0, 2), before that
  ;; merge and after. The model is wrong here after the merge, so this checks only the code.
  (let ((s (looped-version 4 '((0 4)) 2))
        (steps '((:split (0) (0)) (:scale (1) (2)) (:insert-silence (2) (2 2))
                 (:trim (1) (0 2)) (:insert-silence (4) (2 2))
                 (:merge (1 3) ()) (:split (6) (0))
                 (:merge (5 7) ()))))
    (loop for (what . count) in '(("Before the last merge" . 6) ("After it" . 8))
          for version = (edited-version `(:edit-region s nil nil nil ,(subseq steps 0 count)) s)
          do (is equal '((0 2) (0 4)) (sound-view (version-sound version) :loop) "~A, the loops" what)
             (is equal (list (loop-warning 0 2))
                 (nth-value 2 (apply-piece-edit :replace-region (list version s) '(0 4)))
                 "~A, the loop dropped when S replaces it all" what))))

(define-test merge-that-splits-a-copy-off-again-moves-its-name-tests
  :parent nami-sound/tests
  ;; One channel has two copies of S's loop, [0, 6) and [0, 4), split off once each, and the first
  ;; has the name. The last step merges it with a lower channel that has only the end of [0, 6).
  ;; So that copy is split off once more. The two don't have equal standing then, and [0, 4), split
  ;; off less often, gets the name.
  (let ((s (looped-version 4 '((0 4)) 2))
        (steps '((:split (0) (0)) (:insert-silence (1) (0 6)) (:trim (2) (0 6)) (:scale (1) (6))
                 (:overlay (3 4) (0)) (:overlay (5 1) (0))
                 (:trim (6) (4 6)) (:insert-silence (7) (2 4)))))
    (loop for (what last lost) in '(("Merged with itself" (:merge (6 6) ()) (0 4))
                                    ("Merged with the lower channel" (:merge (8 6) ()) (0 6)))
          for version = (edited-version `(:edit-region s nil nil nil (,@steps ,last)) s)
          do (is equal '((0 4) (0 6)) (sound-view (version-sound version) :loop) "~A, the loops" what)
             (is equal (list (apply #'loop-warning lost))
                 (nth-value 2 (apply-piece-edit :replace-region (list version s) '(0 6)))
                 "~A, the loop dropped when S replaces it all" what))))

(define-test merge-of-two-holders-keeps-the-lower-channel-s-name-tests
  :parent nami-sound/tests
  ;; Two channels have whole copies of S's loop that start together. In the lower one [0, 2) has the
  ;; name, as it's the only whole one there, and in the other one [0, 4) has it. After the merge
  ;; both have equal standing, so the lower channel decides, and [0, 2) keeps the name.
  (let ((s (looped-version 4 '((0 4)) 2))
        (steps '((:split (0) (0)) (:scale (1) (2)) (:insert-silence (2) (2 2))
                 (:trim (1) (0 2)) (:insert-silence (4) (2 2))
                 (:merge (1 3) ()) (:split (6) (0))
                 (:trim (7) (0 2)) (:insert-silence (8) (2 2)))))
    (loop for (what last loops . lost) in '(("The lower channel" (:merge (9 9) ()) ((0 2)))
                                            ("The other channel" (:merge (7 7) ()) ((0 2) (0 4)) (0 2))
                                            ("Merged" (:merge (9 7) ()) ((0 2) (0 4)) (0 4)))
          for version = (edited-version `(:edit-region s nil nil nil (,@steps ,last)) s)
          do (is equal loops (sound-view (version-sound version) :loop) "~A, the loops" what)
             (is equal (mapcar (lambda (loop) (apply #'loop-warning loop)) lost)
                 (nth-value 2 (apply-piece-edit :replace-region (list version s) '(0 4)))
                 "~A, the loops dropped when S replaces it all" what))))

(define-test merge-goes-by-the-lowest-channel-with-a-whole-copy-tests
  :parent nami-sound/tests
  ;; Channel 0 has only the ends of the copies [0, 4) and [0, 3) of S's loop. Channel 1 has [0, 3)
  ;; and [0, 2) whole, and channel 2 all three. The merge splits [0, 3) off twice, and the others
  ;; once. Channel 1 is the lowest that has one of these two whole, so [0, 2) gets the name, though
  ;; [0, 3) had it on that channel before, and [0, 4) on channel 2.
  (let ((s (looped-version 4 '((0 4)) 3))
        (steps '((:split (0) (0)) (:scale (1) (3)) (:insert-silence (2) (3 1))
                 (:scale (1) (2)) (:insert-silence (4) (2 2))
                 (:overlay (1 3) (0)) (:overlay (6 5) (0))
                 (:trim (7) (2 4)) (:insert-silence (8) (0 2))
                 (:trim (7) (0 3)) (:insert-silence (10) (3 1)))))
    (loop for (what last loops . lost)
            in '(("Channel 1 before" (:merge (11 11 11) ()) ((0 2) (0 3)) (0 2))
                 ("Channel 2 before" (:merge (7 7 7) ()) ((0 2) (0 3) (0 4)) (0 2) (0 3))
                 ("Merged" (:merge (9 11 7) ()) ((0 2) (0 3) (0 4)) (0 3) (0 4)))
          for version = (edited-version `(:edit-region s nil nil nil (,@steps ,last)) s)
          do (is equal loops (sound-view (version-sound version) :loop) "~A, the loops" what)
             (is equal (sort-rows (mapcar (lambda (loop) (apply #'loop-warning loop)) lost))
                 (sort-rows (nth-value 2 (apply-piece-edit :replace-region (list version s) '(0 4))))
                 "~A, the loops dropped when S replaces it all" what))))

(define-test merge-keeps-the-order-of-loop-copies-tests
  :parent nami-sound/tests
  ;; One channel has two copies of S's loop, [0, 4) and [0, 6). Merged with itself, or with a
  ;; lower channel that has only part of them, the one that came first there, and so had the name,
  ;; keeps it. Putting S in place of everything loses the other copy, [0, 4). The model is wrong
  ;; after some of these merges, so this checks only the code.
  (let ((s (looped-version 4 '((0 4)) 2)))
    (flet ((check (what steps lower channel)
             (dolist (first (list channel lower))
               (let ((version (edited-version
                               `(:edit-region s nil nil nil (,@steps (:merge (,first ,channel) ())))
                               s)))
                 (is equal (list (loop-warning 0 4))
                     (nth-value 2 (apply-piece-edit :replace-region (list version s) '(0 6)))
                     "~A, merged with step ~D" what first)))))
      ;; The lower channel has the end of [0, 6), so on the higher one that's split off again. Both
      ;; copies have then been split off twice, but before the merge it was once for [0, 6).
      (check "Mixed in twice and once"
             '((:split (0) (0)) (:insert-silence (1) (0 6)) (:trim (2) (0 6)) (:scale (1) (6))
               (:overlay (3 1) (0)) (:overlay (3 5) (0)) (:overlay (6 4) (0))
               (:trim (7) (4 6)) (:insert-silence (8) (2 4)))
             9 7)
      ;; Both are mixed in once, [0, 6) first, and the lower channel has the start of both.
      (check "Mixed in once each"
             '((:split (0) (0)) (:insert-silence (1) (0 6)) (:trim (2) (0 6)) (:scale (1) (6))
               (:insert-silence (1) (0 2)) (:overlay (3 4) (0)) (:overlay (6 5) (0)) (:reverse (7) ())
               (:trim (8) (0 2)) (:insert-silence (9) (2 4)))
             10 8))))

(define-test loop-copies-of-unequal-standing-tests
  :parent nami-sound/tests
  ;; Two copies of S's loop start at frame 0: [0, 2), mixed in twice, and after that [0, 4),
  ;; mixed in once. The one split off less often keeps the name, so S replaces it.
  (let ((mixed-in '(:overlay (:trim (:insert-silence s 0 4) 0 4) s 0)))
    (check-loops "Mixed in twice and once" (looped-version 4 '((0 4)))
                 `(:replace-region (:overlay (:overlay (:trim (:insert-silence s 0 4) 0 4) (:scale ,mixed-in 2) 0)
                                             s 0)
                                   s 0 4)
                 '((0 4)) '((0 2)))))

(define-test each-frame-keeps-its-loops-name-tests
  :parent nami-sound/tests
  ;; W is S twice, with loops of their own: the first is S's, so if a loop named after it is
  ;; replaced by S, it isn't lost.
  (flet ((replaced (loop end) `(:replace-region ,loop s 0 ,end)))
    (let* ((s (looped-version 4 '((0 4))))
           (w '(:repeat s))
           ;; Three frames of a loop, the first from W's second loop, the others from its first.
           (part `(:join (:trim ,w 5 6) (:trim ,w 2 4))))
      (check-loops "The end of a cut-off part, reversed" s
                   (replaced `(:join (:reverse (:trim ,part 1 3)) (:reverse (:trim ,w 4 6))) 4)
                   '((0 4)) '())
      (check-loops "A part scaled and reversed is named after its first frame in the source" s
                   (replaced `(:join (:scale-reversed ,part 6) (:scale-reversed (:trim ,w 4 5) 2)) 8)
                   '((0 4)) '((0 8))))
    ;; A sliver, the start of W's second loop, goes to the rest of the first.
    (let* ((s (looped-version 6 '((0 6))))
           (w '(:repeat s))
           (loop `(:join (:scale (:insert-silence (:trim ,w 6 7) 0 2) 1) (:trim ,w 1 6))))
      (check-loops "A part that took on a sliver before it is named after that" s
                   (replaced loop 6) '((0 6)) '((1 6)))
      ;; This part, frames 2 to 5 of the loop, isn't whole, and just its first frame has the name.
      (let ((part `(:join (:scale (:insert-silence (:trim ,w 8 9) 0 2) 1) (:trim ,w 3 6))))
        (check-loops "In a cut-off part that's only the first frame" s
                     (replaced `(:join (:reverse (:trim ,part 1 4)) (:reverse (:trim ,w 0 2))) 5)
                     '((0 6)) '())))))

(define-test reversed-loop-of-two-pieces-has-its-first-pieces-name-tests
  :parent nami-sound/tests
  ;; W is S twice, with loops of their own: the first is S's. The start of the first and the end of
  ;; the second make one loop, and in one region function it can be reversed as well. The name is
  ;; that of the piece that plays first in the end, so then S's loop is the one that's lost.
  (loop for (name lost . steps) in '(("as it is" () (:join (1 2) ()))
                                     ("reversed" ((0 2)) (:join (1 2) ()) (:reverse (3) ()))
                                     ("pieces at two rates, scaled and reversed" ((0 8))
                                      (:scale (2) (3)) (:join (1 3) ()) (:scale-reversed (4) (8))))
        for frames = (if (equal lost '((0 8))) 8 2)
        do (check-loops name (looped-version 2 '((0 2)))
                        `(:replace-region (:edit-region (:repeat s) nil nil nil
                                                        ((:trim (0) (0 1)) (:trim (0) (3 4)) ,@steps))
                                          s 0 ,frames)
                        '((0 2)) lost)))

;;; The order of a region's channel list

(defun numbered-channels (channels)
  "A sound of 3 frames, with the sample value C + 1 on all of channel C."
  (make-sound-from-arrays (loop for c below channels
                                collect (make-array 3 :initial-element (float (1+ c) 1.0d0)))
                          :sample-rate 1000 :format :f64))

(define-test region-channels-are-in-ascending-order-tests
  :parent nami-sound/tests
  (is equal '(0 2) (region-channels (make-region :r 0 3 :channels '(2 0))))
  (is equal '(0 2) (region-channels (make-region :r 0 3 :channels '(2 0 2))) "a channel twice")
  (fail (make-region :r 0 3 :channels '(:left)) 'invalid-region)
  (flet ((lists (sound) (mapcar #'region-channels (sound-regions sound)))
         (values-of (sound) (map 'list (lambda (channel) (aref channel 0)) (sound-samples sound))))
    (let* ((s (add-region (add-region (numbered-channels 3) :r (fr 0) (fr 3) :channels '(2 0))
                          :point (fr 1) (fr 1) :channels '(2 1)))
           (swap '((0 1 0) (1 0 0) (0 0 1)))
           (swapped (remix s swap)))
      (is equal '((0 2) (1 2)) (lists s))
      (is equal '((1 2) (0 2)) (lists swapped) "channels 0 and 1 swapped")
      (is equal '((0 2) (1 2)) (lists (remix swapped swap)) "and swapped back")
      ;; Both parts of this region list the same channels, whichever comes first.
      (loop for sounds in (list (list s (remix swapped swap)) (list (remix swapped swap) s))
            for c = (cut (join-sounds sounds :crossfade 0) (fr 1) (fr 4))
            do (is equal '(0 2) (region-channels (find-region c :r)))
               (is equal '(1.0d0 3.0d0) (values-of (copy c :r))))
      ;; COPY goes by the region's list, or by a selection's as it was written.
      (is equal '(1.0d0 3.0d0) (values-of (copy s :r)))
      (is equal '(1.0d0 3.0d0) (values-of (copy s (make-region :other 0 3 :channels '(2 0)))))
      (is equal '(2 0) (selection-channels (make-selection 0 3 :channels '(2 0))))
      (is equal '(3.0d0 1.0d0) (values-of (copy s (make-selection 0 3 :channels '(2 0))))))))

(defun region-on-two-channels ()
  "A sound of 3 frames and 3 channels with a label, a loop, and a region on all frames of channels
0 and 2, and the same after two channels are swapped and swapped back."
  (let ((s (add-region (silent-sound 3 :channels 3
                                       :metadata '(:loops ((:mode :forward :start 0 :end 2 :count 0))))
                       :r (fr 0) (fr 3) :channels '(0 2) :text "text"))
        (swap '((0 1 0) (1 0 0) (0 0 1))))
    (setf s (add-label s :l (fr 0) :end (fr 2)))
    (values s (remix (remix s swap) swap))))

(define-test parts-of-a-lane-have-the-same-details-tests
  :parent nami-sound/tests
  ;; When parts are joined, or slivers handed off, the result has the details of one of them. Only
  ;; the channel lists of a region's parts may differ, and the channels that a region lists are
  ;; those that its lanes are on, in ascending order, whatever these lists say. 200 random chains
  ;; with one region on different channels.
  (let ((rng (sb-ext:seed-random-state 20261227)) (lists 0) (wrong '()))
    (labels ((pick (list) (nth (random (length list) rng) list))
             (details (object)
               (etypecase object
                 (nami-sound::region (list (nami-sound::region-id object) (region-name object) (region-text object)))
                 (nami-sound::label (list (nami-sound::label-id object) (label-name object) (label-text object)))
                 (nami-sound::loop-track
                  (list (nami-sound::loop-track-id object) (nami-sound::loop-track-mode object)
                        (nami-sound::loop-track-count object) (nami-sound::loop-track-length object)))))
             (compare-parts (a b)
               (let ((a (nami-sound::part-object a)) (b (nami-sound::part-object b)))
                 (unless (equal (details a) (details b)) (push (list a b) wrong))
                 (when (and (nami-sound::region-p a) (not (equal (region-channels a) (region-channels b))))
                   (incf lists))))
             (step-on (s pool depth)
               (let* ((n (sound-frames s)) (a (random n rng)) (b (+ a 1 (random (- n a) rng)))
                      (other (pick pool)) (permutation (pick '(((0 1 0) (1 0 0) (0 0 1)) ((0 0 1) (0 1 0) (1 0 0))))))
                 (ecase (random (if (plusp depth) 8 6) rng)
                   ((0 1) (if (< n 40) (join-sounds (list s other) :crossfade 0) s))
                   (2 (if (< (- b a) n) (cut s (fr a) (fr b)) s))
                   (3 (reverse-sound s))
                   (4 (test-scale-sound s (1+ (random 12 rng))))
                   (5 (remix (remix s permutation) permutation))
                   ((6 7) (apply-to-region s (when (zerop (random 2 rng)) (span a b))
                                           (lambda (x)
                                             (let ((y x))
                                               (dotimes (k 3 y) (setf y (step-on y (list x y other) (1- depth))))))
                                           :crossfade 0))))))
      (sb-int:encapsulate 'nami-sound::%append-part 'check
                          (lambda (function parts part)
                            (when parts (compare-parts (first parts) part))
                            (funcall function parts part)))
      (sb-int:encapsulate 'nami-sound::%hand-off 'check
                          (lambda (function lane keep-slivers-p)
                            (loop for (a b) on (coerce (nami-sound::lane-parts lane) 'list)
                                  while b do (compare-parts a b))
                            (funcall function lane keep-slivers-p)))
      (sb-int:encapsulate 'nami-sound::%run-channels 'check
                          (lambda (function mask channels)
                            (let ((listed (funcall function mask channels)))
                              (unless (if listed
                                          (and (= mask (nami-sound::%channels->mask listed))
                                               (apply #'< listed))
                                          (= mask (nami-sound::%full-mask channels)))
                                (push (list mask listed) wrong))
                              listed)))
      (unwind-protect
           (muffling
             (dotimes (chain 200)
               (multiple-value-bind (s other) (region-on-two-channels)
                 (let ((pool (list s other (remix s '((0 0 1) (0 1 0) (1 0 0)))
                                   (remix s '((0 1 0) (1 0 0) (0 0 1)))))
                       (x (join-sounds (list s other) :crossfade 0)))
                   (dotimes (k 6) (setf x (step-on x pool 2)))))))
        (dolist (name '(nami-sound::%append-part nami-sound::%hand-off nami-sound::%run-channels))
          (sb-int:unencapsulate name 'check))))
    (is equal '() wrong)
    ;; It came to that at all.
    (true (plusp lists))))

(define-test step-that-changes-nothing-keeps-lost-loops-tests
  :parent nami-sound/tests
  ;; S twice has loops [0, 2) and [2, 4). Frames 1 and 2 joined to themselves have the start of
  ;; the second before the end of the first, but each frame is still of its own loop.
  (loop for (name . steps) in '(("no extra step" (:join (0 0) ()) (:trim (1) (2 3)))
                                ("a trim that keeps everything"
                                 (:join (0 0) ()) (:trim (1) (0 4)) (:trim (2) (2 3))))
        do (check-loops name (looped-version 2 '((0 2)))
                        `(:edit-region (:repeat s) 1 3 nil ,steps) '((0 2)) '((2 4)))))

(define-test loops-keep-their-order-tests
  :parent nami-sound/tests
  ;; The order in which SOUND-METADATA lists loops that start together, which is also a file's:
  ;; as they were placed. Here the longer one was placed first, on the lower channel. The merge
  ;; with S, where the other comes first, makes copies of both.
  (let ((version (edited-version
                  '(:edit-region s nil nil nil
                    ((:trim (0) (2 4))
                     (:trim (0) (0 1)) (:insert-silence (2) (1 1)) (:merge (1 3) ()) (:split (4) (0))
                     (:insert-silence (5) (0 6)) (:insert-silence (0) (4 4)) (:merge (7 6) ())
                     (:split (8) (0))))
                  (looped-version 4 '((0 1) (2 4))))))
    (is equal '((0 1) (2 4) (6 8) (6 7)) (loop-spans (version-sound version)))
    (is equal '((0 1) (2 4) (6 7) (6 8)) (ref-view (version-model version) :loop)))
  ;; Two copies that start together, and the same twice as long on the other channel. A mix
  ;; numbers its copies in the order of that list.
  (let ((version (edited-version
                  '(:edit-region s nil nil nil
                    ((:split (0) (0)) (:scale (1) (2)) (:overlay (1 2) (0)) (:scale (3) (8))
                     (:insert-silence (3) (4 4)) (:merge (5 4) ()) (:overlay (6 6) (1))))
                  (looped-version 4 '((0 4)) 2))))
    (is equal '((0 4) (0 2) (0 8) (0 4) (1 5) (1 3) (1 9) (1 5)) (loop-spans (version-sound version)))
    (is equal '((0 2) (0 4) (0 4) (0 8) (1 3) (1 5) (1 5) (1 9)) (ref-view (version-model version) :loop))))

(define-test loops-that-start-together-are-listed-by-copy-tests
  :parent nami-sound/tests
  ;; Copies of S's loop, half as long and mixed in after it, end where it ends. Once reversed they
  ;; all start together, and the original is still first in the list, though the copies are placed
  ;; first. The model sorts its loops by where they end, so this checks only the code.
  (let* ((s (version-sound (looped-version 4 '((0 4)))))
         (short (test-scale-sound s 2)))
    (flet ((reversed (copies)
             (let ((mix s))
               (dotimes (i copies (reverse-sound mix))
                 (setf mix (overlay mix short :at (fr 2)))))))
      (is equal '((0 4) (0 2)) (loop-spans (reversed 1)))
      (is equal (list (loop-warning 0 4) (loop-warning 0 2))
          (nth-value 1 (collecting-warnings (trim (reversed 1) (fr 1) (fr 4)))))
      ;; A WAV file has room for the first 16 loops in the list.
      (let ((path (make-temp-audio-path "seventeen-loops" "wav")))
        (unwind-protect
             (muffling
               (write-sound (reversed 16) path :format :wav)
               (is equal (cons '(0 4) (loop repeat 15 collect '(0 2))) (loop-spans (read-sound path))))
          (when (probe-file path) (delete-file path))))))
  ;; Two loops, mixed in again and reversed, still have their order after a split and a merge.
  (let ((s (version-sound (looped-version 7 '((0 4) (0 7)) 2))))
    (is equal '((0 7) (3 10) (3 7) (6 10))
        (loop-spans (merge-channels (split-channels (reverse-sound (overlay s s :at (fr 3)))))))))

(define-test removed-points-stay-removed-tests
  :parent nami-sound/tests
  ;; A region or label of no length that a step of a region function removes is gone, also for the
  ;; steps after it. Others of no length stay.
  (flet ((names (s)
           (list (mapcar #'region-name (sound-regions s)) (mapcar #'label-name (sound-labels s))))
         (edited (s fn) (apply-to-region s nil fn :crossfade 0)))
    (let ((s (silent-sound 4)))
      (dolist (name '(:p :q))
        (setf s (add-label (add-region s name (fr 2) (fr 2)) name (fr 2))))
      (is equal '((:p :q) (:p :q)) (names (edited s (lambda (x) (gain x 0.5)))))
      (is equal '((:q) (:p :q)) (names (edited s (lambda (x) (remove-region x :p)))))
      (is equal '((:p :q) (:q)) (names (edited s (lambda (x) (remove-label x :p)))))
      (is equal '((:q) (:q))
          (names (edited s (lambda (x) (gain (remove-label (remove-region x :p) :p) 0.5))))))))

(define-test untouched-steps-list-loops-by-start-tests
  :parent nami-sound/tests
  ;; A file can list its loops in any order, and an operation that changes no timing keeps that.
  ;; A step inside a region function lists them by start, also if it's one of those operations.
  (flet ((looped (frames loops)
           (make-sound-from-arrays (list (make-array frames :initial-element 0.1d0))
                                   :sample-rate 1000 :format :f64 :metadata (list :loops loops)))
         (spans (start end) (list :mode :forward :start start :end end :count 0)))
    (let ((s (add-label (add-mark (add-region (looped 6 (list (spans 3 5) (spans 0 2)))
                                              :r (fr 1) (fr 2))
                                  :m (fr 1))
                        :l (fr 1)))
          (edited '()))
      (loop for (name step)
              in (list (list "GAIN" (lambda (x) (gain x 0.5)))
                       (list "FADE-IN" (lambda (x) (fade-in x (fr 2))))
                       (list "NORMALIZE-PEAK" #'normalize-peak)
                       (list "DITHER" #'dither-tpdf)
                       (list "TRIM" (lambda (x) (trim x (fr 0) (fr 6))))
                       (list "SNAPSHOT" (lambda (x) (snapshot x :here)))
                       (list "ADD-REGION" (lambda (x) (add-region x :new (fr 2) (fr 4))))
                       (list "REMOVE-REGION" (lambda (x) (remove-region x :r)))
                       (list "ADD-MARK" (lambda (x) (add-mark x :new (fr 2))))
                       (list "REMOVE-MARK" (lambda (x) (remove-mark x :m)))
                       (list "ADD-LABEL" (lambda (x) (add-label x :new (fr 2))))
                       (list "REMOVE-LABEL" (lambda (x) (remove-label x :l))))
            do (is equal '((3 5) (0 2)) (loop-spans (funcall step s)) "~A" name)
               (is equal '((0 2) (3 5))
                   (loop-spans (apply-to-region s nil (lambda (x) (first (push (funcall step x) edited)))
                                                :crossfade 0))
                   "~A in a region function" name))
      ;; Those versions are the same once the edit is over.
      (dolist (version edited) (is equal '((0 2) (3 5)) (loop-spans version))))
    ;; An entry of no length isn't a loop, and only what makes a loop is kept.
    (let ((s (looped 6 (list (append (spans 3 5) '(:extra 1)) (spans 2 2) (spans 0 2)))))
      (is equal (getf (sound-metadata s) :loops) (getf (sound-metadata (gain s 0.5)) :loops))
      (is equal (list (spans 0 2) (spans 3 5))
          (getf (sound-metadata (apply-to-region s nil (lambda (x) (gain x 0.5)) :crossfade 0)) :loops)))
    ;; A WAV file has room for 16 loops.
    (let ((s (looped 50 (cons (spans 40 41) (loop for i below 16 collect (spans i (1+ i))))))
          (path (make-temp-audio-path "seventeen-loops-in-a-function" "wav")))
      (unwind-protect
           (muffling
             (write-sound (apply-to-region s nil (lambda (x) (gain x 0.5)) :crossfade 0) path :format :wav)
             (is equal (loop for i below 16 collect (list i (1+ i))) (loop-spans (read-sound path))))
        (when (probe-file path) (delete-file path))))))

(define-test lost-loops-are-reported-in-order-tests
  :parent nami-sound/tests
  ;; A region function that uses another sound, E, loses all of its loops in the last step. They
  ;; are reported by where they started before that step, and then as they had been placed.
  (flet ((lost (frames loops last-step)
           (let ((p (silent-sound 4))
                 (e (silent-sound frames :metadata (list :loops (loop for (start end) in loops
                                                                       collect (list :mode :forward :count 0
                                                                                     :start start :end end))))))
             (nth-value 1 (collecting-warnings
                            (apply-to-region p nil
                                             (lambda (x) (join-sounds (list x (funcall last-step e))))
                                             :crossfade 0))))))
    ;; Once reversed, both start at 1, and [7, 8) was placed first.
    (is equal (list (loop-warning 7 8) (loop-warning 6 8))
        (lost 8 '((6 8) (7 8))
              (lambda (e) (trim (reverse-sound e :region (span 1 8) :crossfade 0) (fr 6) (fr 8)))))
    ;; A step that changes no timing leaves them as E lists them.
    (is equal (list (loop-warning 7 8) (loop-warning 4 8) (loop-warning 2 7))
        (lost 8 '((7 8) (4 8) (2 7)) (lambda (e) (trim (gain e 0.5) (fr 0) (fr 1)))))
    ;; E is inserted into itself reversed, which cuts the loops of that in two. What is left of
    ;; [1, 4) there starts before what is left of [1, 3), but only the whole ones count.
    (is equal (list (loop-warning 1 3) (loop-warning 1 4))
        (lost 4 '((1 3) (1 4)) (lambda (e) (trim (insert (reverse-sound e) e (fr 2)) (fr 7) (fr 8)))))))

(define-test reversed-loops-keep-their-frames-loops-tests
  :parent nami-sound/tests
  ;; S twice; the start of the second loop and the end of the first, joined and reversed. Then
  ;; the first two frames are the first loop's, and with its own start they make it whole.
  (check-loops "Reversed once" (looped-version 4 '((0 4)))
               '(:edit-region (:repeat s) nil nil nil
                 ((:trim (0) (4 6)) (:trim (0) (2 4)) (:join (1 2) ()) (:reverse (3) ()) (:trim (4) (0 2))
                  (:trim (0) (0 2)) (:reverse (6) ()) (:join (5 7) ())))
               '((0 4)) '((4 8))))

(define-test merged-loops-are-united-frame-by-frame-tests
  :parent nami-sound/tests
  ;; S twice. Both channels of a merge play all of a loop, made of frames of the two loops, and
  ;; divided into parts differently: on one, the first frame has been scaled to 2 and back to 1.
  (let ((s (looped-version 4 '((0 4)))))
    (check-loops "Only the first two frames are also the second loop's" s
                 '(:edit-region (:repeat s) nil nil nil
                   ((:trim (0) (4 6)) (:trim (0) (2 4)) (:join (1 2) ())
                    (:trim (0) (0 1)) (:scale (4) (2)) (:scale (5) (1)) (:trim (0) (1 4)) (:join (6 7) ())
                    (:merge (3 8) ()) (:split (9) (0))
                    (:trim (10) (2 4)) (:trim (0) (0 2)) (:join (12 11) ())))
                 '((0 4)) '((4 8)))
    (check-loops "The last three frames are also the first loop's" s
                 '(:edit-region (:repeat s) nil nil nil
                   ((:trim (0) (4 8))
                    (:trim (0) (4 5)) (:scale (2) (2)) (:scale (3) (1)) (:trim (0) (1 4)) (:join (4 5) ())
                    (:merge (1 6) ()) (:split (7) (0))
                    (:trim (8) (1 4)) (:trim (0) (4 5)) (:join (10 9) ())))
                 '((0 4)) '())))

(define-test reversed-loop-slivers-keep-their-side-tests
  :parent nami-sound/tests
  ;; The loop's last frame gets none in a scaling, and a cut goes through it there. Both the step
  ;; before the cut and what's after the same cut in its reversal are on the loop's side of it,
  ;; so each keeps the sliver, and is whole.
  (check-loops "Before the cut, forward and backward" (looped-version 4 '((0 3)))
               '(:edit-region s nil nil nil
                 ((:scale-region (0) (2 4 1)) (:trim (1) (0 2)) (:reverse (1) ()) (:trim (3) (1 3))
                  (:join (2 4) ())))
               '((0 2) (2 4)) '()))

;;; Positions past the end of a sound. A file can have loops that end there.

(defun six-frames (&rest arguments)
  (apply #'make-sound-from-arrays (list (make-array 6 :initial-element 0.1d0))
         :sample-rate 1000 :format :f64 arguments))

(defun file-loops (&rest loops)
  "Writes a file of 6 frames with a loop for each (START END) in LOOPS. Returns the sound that
READ-SOUND makes of it, and the warnings."
  (let ((path (make-temp-audio-path "file-loops" "wav")))
    (unwind-protect
         (progn
           (write-sound (six-frames) path
                        :format :wav
                        :metadata (list :loops (loop for (start end) in loops
                                                     collect (list :mode :alternating :start start :end end
                                                                   :count 2))))
           (collecting-warnings
             (let ((s (read-sound path)))
               (sound-samples s)        ; before the file goes
               s)))
      (when (probe-file path) (delete-file path)))))

(define-test read-sound-shortens-loops-past-the-end-tests
  :parent nami-sound/tests
  (flet ((message (start end)
           (format nil "Loop [~D, ~D) runs past the sound's end and was shortened to [~D, 6)."
                   start end start)))
    (loop for (loops expected . shortened) in '((((0 3) (2 6)) ((0 3) (2 6)))
                                                (((0 3) (2 9)) ((0 3) (2 6)) (2 9))
                                                (((5 7) (0 3) (2 9)) ((5 6) (0 3) (2 6)) (5 7) (2 9)))
          do (multiple-value-bind (s warnings) (apply #'file-loops loops)
               (is equal expected (loop-spans s))
               (is equal (loop for (start end) in shortened collect (message start end)) warnings)))
    ;; The rest of the loop stays, and edits take it for a whole one.
    (let ((s (file-loops '(2 9))))
      (is equal '((:mode :alternating :start 2 :end 6 :count 2))
          (loop for lp in (getf (sound-metadata s) :loops)
                collect (loop for key in '(:mode :start :end :count) append (list key (getf lp key)))))
      (check-edit '(() () ((2 6)) ()) (lambda (x) (gain x 0.5)) s "a step that moves nothing")
      (check-edit '(() () ((1 5)) ()) (lambda (x) (trim x (fr 1) (fr 6))) s "a trim before the loop")
      (check-edit '(() () () ((2 6))) (lambda (x) (trim x (fr 0) (fr 5))) s "a trim into the loop"))))

(define-test read-sound-drops-loops-that-start-past-the-end-tests
  :parent nami-sound/tests
  (flet ((dropped (start end)
           (format nil "Loop [~D, ~D) starts at the sound's end or past it and was dropped." start end))
         (metadata-loops (s) (loop for lp in (getf (sound-metadata s) :loops)
                                   collect (list (getf lp :start) (getf lp :end)))))
    (loop for (loops kept . lost) in '((((0 3) (6 8) (7 9)) ((0 3)) (6 8) (7 9))
                                       (((6 8) (5 6)) ((5 6)) (6 8))
                                       (((6 6)) () (6 6)))
          do (multiple-value-bind (s warnings) (apply #'file-loops loops)
               (is equal kept (loop-spans s))
               (is equal kept (metadata-loops s))
               (is equal (loop for (start end) in lost collect (dropped start end)) warnings)
               ;; Once: a later edit says nothing more about it.
               (is equal '() (nth-value 1 (collecting-warnings (gain s 0.5)))))))
  ;; With no loop left, the metadata has no entry for them, as in a file without loops.
  (is eq nil (member :loops (sound-metadata (muffling (file-loops '(6 8)))))))

(define-test metadata-of-a-read-sound-makes-a-new-sound-tests
  :parent nami-sound/tests
  (loop for loops in '(() ((0 3)) ((2 6)) ((2 9)) ((6 8)) ((9 12)) ((0 3) (2 9) (6 8) (5 7)) ((6 6) (3 3)) ((4 2) (9 2)))
        do (let* ((s (muffling (apply #'file-loops loops)))
                  (new (six-frames :metadata (sound-metadata s))))
             (is equal (loop-spans s) (loop-spans new) "loops ~S" loops)))
  ;; The marks and regions of a file as well, up to the end itself.
  (let ((path (make-temp-audio-path "read-metadata" "wav")))
    (unwind-protect
         (progn
           (write-sound (add-mark (add-region (six-frames) :r (fr 2) (fr 6)) :end (fr 6)) path :format :wav)
           (let* ((s (read-sound path))
                  (new (six-frames :metadata (sound-metadata s) :regions (sound-regions s)
                                   :marks (sound-marks s) :labels (sound-labels s))))
             (is equal '(6) (mapcar #'mark-position (sound-marks s)))
             (is equal '(6) (mapcar #'mark-position (sound-marks new)))
             (is equal '((:r 2 6)) (region-spans new))))
      (when (probe-file path) (delete-file path)))))

(define-test new-sound-with-positions-past-the-end-tests
  :parent nami-sound/tests
  (flet ((refused (message &rest arguments)
           (let ((c (nth-value 1 (ignore-errors (apply #'six-frames arguments)))))
             (of-type invalid-region c)
             (true (and c (search message (princ-to-string c))) "~S in ~A" message c)))
         (loops (start end) (list :loops (list (list :mode :forward :start start :end end :count 0)))))
    (refused "Region [2, 9) is past the end of a sound of 6 frames" :regions (list (make-region :r 2 9)))
    (refused "Region [7, 7)" :regions (list (make-region :ok 0 6) (make-region :r 7 7)))
    (refused "Label [2, 9)" :labels (list (make-label :l 2 :end 9)))
    (refused "Mark 7" :marks (list (make-mark :m 7)))
    (refused "Loop [2, 9)" :metadata (loops 2 9))
    (refused "Loop [7, 9)" :metadata (loops 7 9))
    ;; The end itself is a position in the sound.
    (let ((s (six-frames :regions (list (make-region :r 2 6) (make-region :end 6 6))
                         :labels (list (make-label :l 6)) :marks (list (make-mark :m 6))
                         :metadata (loops 2 6))))
      (is equal '((:r 2 6) (:end 6 6)) (region-spans s))
      (is equal '((:l 6 6)) (label-spans s))
      (is equal '(6) (mapcar #'mark-position (sound-marks s)))
      (is equal '((2 6)) (loop-spans s)))))

;;; A region function can use other sounds, which have loops of their own. Such a loop is lost by
;;; the first step whose own version, as if the edit had stopped there, no longer has it whole. If
;;; the result hasn't got it either, there's a warning, in the order of those steps, with the
;;; loop's position in the sound that the step took it from.

(defun looped-frames (frames &optional start end)
  "A silent sound of FRAMES, with a loop from START to END if they're given."
  (silent-sound frames :metadata (when start
                                   `(:loops ((:mode :forward :start ,start :end ,end :count 0))))))

(defun joined-and-shrunk (sound at gap frames)
  "SOUND twice, apart from GAP silent frames at frame AT of it, played in FRAMES. That cuts into
the first copy, and closes the gap again."
  (let* ((parted (insert (join-sounds (list sound sound)) (looped-frames gap) (fr at)))
         (shrunk (varispeed parted (/ (sound-frames parted) frames) :method :zero-order)))
    (is = frames (sound-frames shrunk))
    shrunk))

(define-test loop-that-a-step-puts-back-together-is-not-lost-tests
  :parent nami-sound/tests
  ;; E's loop [4, 7) is cut apart at 6, but whole at [0, 1) of the step's own version. So that step
  ;; doesn't lose it. If the version is joined on, the loop is in the result. If that's cut off
  ;; again, that step loses it.
  (let ((p (looped-frames 4)) (e (looped-frames 7 4 7)))
    (loop for (what use loops . lost)
            in `(("Not used" ,(lambda (x made) (declare (ignore made)) x) ())
                 ("Joined on" ,(lambda (x made) (join-sounds (list x made))) ((4 5)))
                 ("Joined on and cut off"
                  ,(lambda (x made) (trim (join-sounds (list x made)) (fr 0) (fr 4))) () (4 7)))
          do (let ((made nil))
               (multiple-value-bind (result warnings)
                   (collecting-warnings
                     (apply-to-region p nil (lambda (x)
                                              (setf made (joined-and-shrunk e 6 3 2))
                                              (funcall use x made))
                                      :crossfade 0))
                 (is equal '((0 1)) (loop-spans made) "~A, the step's own version" what)
                 (is equal loops (loop-spans result) "~A, the loops" what)
                 (is equal (mapcar (lambda (loop) (apply #'loop-warning loop)) lost) warnings
                     "~A, warnings" what))))))

(define-test loops-of-other-sounds-are-reported-as-steps-lose-them-tests
  :parent nami-sound/tests
  ;; The first step puts E's loop together again, so it's lost by the last one, after F's.
  (let ((p (looped-frames 2)) (e (looped-frames 2 0 2)) (f (looped-frames 3 1 3)))
    (multiple-value-bind (result warnings)
        (collecting-warnings
          (apply-to-region p nil (lambda (x)
                                   (is equal '((0 1)) (loop-spans (joined-and-shrunk e 1 1 1)))
                                   (trim f (fr 0) (fr 2))
                                   (trim e (fr 0) (fr 1))
                                   x)
                           :crossfade 0))
      (is equal '() (loop-spans result))
      (is equal (list (loop-warning 1 3) (loop-warning 0 2)) warnings))))

(define-test loop-of-another-sound-is-reported-where-a-step-lost-it-tests
  :parent nami-sound/tests
  ;; LATER is E one frame later, so its loop [1, 3) is E's [0, 2). The first step doesn't lose it,
  ;; and the last one takes it from LATER.
  (let* ((p (looped-frames 2)) (e (looped-frames 2 0 2)) (later (insert e (looped-frames 1) (fr 0))))
    (is equal '((1 3)) (loop-spans later))
    (multiple-value-bind (result warnings)
        (collecting-warnings
          (apply-to-region p nil (lambda (x)
                                   (is equal '((0 1)) (loop-spans (joined-and-shrunk e 1 1 1)))
                                   (trim later (fr 0) (fr 2))
                                   x)
                           :crossfade 0))
      (is equal '() (loop-spans result))
      (is equal (list (loop-warning 1 3)) warnings))))

(define-test loops-that-one-step-loses-from-two-sounds-are-reported-in-their-order-tests
  :parent nami-sound/tests
  ;; W has E's loop twice, whole both times: [0, 2), of two pieces, the second a sliver at 2, and
  ;; [3, 5). REST starts at that sliver, and FIRST ends at it. REST has the second copy whole, FIRST
  ;; the first one, and D's loop is whole on REST too. So no step before the last loses a loop. The
  ;; last cuts D's loop and E's second copy apart. It also takes the sliver from FIRST, as a sliver on
  ;; both sides of a cut goes to the side that comes first in the output, here REST's first part. So
  ;; that step loses D's loop and E's from REST, and E's from FIRST.
  ;; The rules ask for a warning for each, but not for an order within one step. There it's the order
  ;; of the sources in the step's segment map, REST's loops by where they start before those of FIRST:
  ;; D's, then E's. That order was read from the code before S1c (8c6b4ce), not seen in what it gives:
  ;; it warns about E's loop first, as it takes FIRST's for lost before its pieces are put together.
  (let ((p (looped-frames 2)) (e (looped-frames 7 1 6)) (d (looped-frames 3 0 3)))
    (multiple-value-bind (result warnings)
        (collecting-warnings
          (apply-to-region p nil
                           (lambda (x)
                             (declare (ignore x))
                             (let* ((w (joined-and-shrunk e 5 1 5))
                                    (first (trim w (fr 0) (fr 2)))
                                    (rest (overlay (trim w (fr 2) (fr 5)) d)))
                               (is equal '((0 2) (3 5)) (loop-spans w))
                               (is equal '((0 2)) (loop-spans first))
                               (is equal '((0 3) (1 3)) (loop-spans rest))
                               (insert rest first (fr 2))))
                           :crossfade 0))
      (is equal '() (loop-spans result))
      (is equal (list (loop-warning 0 3) (loop-warning 1 6)) warnings))))

(define-test moving-region-stretches-speed-tests
  :parent nami-sound/tests
  ;; Denominator growth under repeated moving region stretches is accepted for now,
  ;; timed per operation at 200 vs 50 operations (fastest of 5 runs), limit 4x.
  (flet ((per-op-time (ops)
           (sb-ext:gc :full t)
           (loop repeat 5
                 minimize (let ((start (get-internal-real-time))
                                (s (add-region (float-sound 2000) :r (fr 0) (fr 2000))))
                            (dotimes (i ops)
                              (let* ((off (* 3 (mod i 40)))
                                     (a off)
                                     (b (+ off 200))
                                     (out (if (evenp i) 203 197)))
                                (setf s (apply-to-region s (span a b)
                                                         (lambda (sub) (test-scale-sound sub out))
                                                         :crossfade 0))))
                            (/ (max 1 (- (get-internal-real-time) start)) ops)))))
    (let ((t50 (per-op-time 50))
          (t200 (per-op-time 200)))
      (true (< (/ t200 t50) 4)
            "200 moving stretches took ~,3F ms/op vs ~,3F ms/op at 50 ops (ratio ~,2Fx)"
            (/ t200 internal-time-units-per-second 1/1000)
            (/ t50 internal-time-units-per-second 1/1000)
            (float (/ t200 t50) 1.0d0)))))
