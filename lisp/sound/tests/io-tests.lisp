(in-package #:nami-sound/tests)

;;;; Tests for Task 4 + PR #25 review fixes:
;;;; - Exact PCM integer code round-trips (:pcm8/:pcm16/:pcm24/:pcm32, SFC_SET_NORM_DOUBLE = SF_FALSE)
;;;; - In-memory AND written-and-reread 16-bit TPDF dither measured quality (-96.33 +/- 0.25 dBFS, <= 2.5 dB)
;;;; - Version-based dither opt-out (dither s :method :none), :pcm32 dithering, exactness rules
;;;; - BWF bext (with current date/time default & time-ref shift on edits), WAV cue+ltxt+labl+note
;;;;   for marks/regions/labels (keywords & strings), smpl loops following edits, FLAC & >100 cue warnings
;;;; - Lazy seeking counting actual decoded frames (*file-frames-read*)
;;;; - Nanosecond mtime & size change detection (including same-size rewrite)

(defvar *temp-path-counter* 0)

(defun make-temp-audio-path (name ext)
  (merge-pathnames (format nil "nami-sound-test-~A-~D-~D.~A"
                           name (sb-posix:getpid) (incf *temp-path-counter*) ext)
                   (uiop:temporary-directory)))

(defun %write-encoded-fixture (path major-code sub-code frames sr)
  "Writes a simple sine fixture in an encoded format (e.g., Ogg or MP3) using
libsndfile directly so read-sound can be tested on Ogg and MP3 without external tools."
  (nami-sound:load-sndfile-library)
  (let ((native (uiop:native-namestring (merge-pathnames path))))
    (cffi:with-foreign-object (info '(:struct nami-sound::sf-info))
      (setf (cffi:foreign-slot-value info '(:struct nami-sound::sf-info) 'nami-sound::frames) 0
            (cffi:foreign-slot-value info '(:struct nami-sound::sf-info) 'nami-sound::samplerate) sr
            (cffi:foreign-slot-value info '(:struct nami-sound::sf-info) 'nami-sound::channels) 1
            (cffi:foreign-slot-value info '(:struct nami-sound::sf-info) 'nami-sound::format) (logior major-code sub-code)
            (cffi:foreign-slot-value info '(:struct nami-sound::sf-info) 'nami-sound::sections) 0
            (cffi:foreign-slot-value info '(:struct nami-sound::sf-info) 'nami-sound::seekable) 0)
      (let ((h (nami-sound::%sf-open native nami-sound::+sfm-write+ info)))
        (when (cffi:null-pointer-p h)
          (error "Could not open fixture ~A: ~A" native (nami-sound::%sf-strerror h)))
        (unwind-protect
             (cffi:with-foreign-object (buf :double frames)
               (dotimes (i frames)
                 (setf (cffi:mem-aref buf :double i)
                       (* 0.5d0 (sin (/ (* 2.0d0 pi 440.0d0 i) sr)))))
               (nami-sound::%sf-writef-double h buf frames))
          (nami-sound::%sf-close h))))))

(define-test io-roundtrip-formats-tests
  :parent nami-sound/tests
  (let* ((n 1024)
         (l (make-array n :element-type 'double-float))
         (r (make-array n :element-type 'double-float)))
    (dotimes (i n)
      (setf (aref l i) (* 0.5d0 (sin (/ (* 2.0d0 pi 997.0d0 i) 48000.0d0)))
            (aref r i) (* 0.25d0 (cos (/ (* 2.0d0 pi 440.3d0 i) 48000.0d0)))))
    (let ((src (make-sound-from-arrays (list l r) :sample-rate 48000 :format :f64
                                                  :metadata '(:title "Nami Test" :artist "Nami"))))
      ;; Verify container, subtype, and audio round-trip for every format
      (dolist (spec '((:wav  "wav"  :f64   :wav  :f64   1d-12)
                      (:wav  "wav"  :f32   :wav  :f32   1d-6)
                      (:wav  "wav"  :pcm32 :wav  :pcm32 1d-8)
                      (:wav  "wav"  :pcm24 :wav  :pcm24 2d-6)
                      (:wav  "wav"  :pcm16 :wav  :pcm16 1d-4)
                      (:bwf  "bwf"  :pcm24 :bwf  :pcm24 2d-6)
                      (:rf64 "rf64" :f32   :rf64 :f32   1d-6)
                      (:aiff "aiff" :pcm24 :aiff :pcm24 2d-6)
                      (:flac "flac" :pcm24 :flac :pcm24 2d-6)))
        (destructuring-bind (fmt ext depth exp-cont exp-sub tol) spec
          (let ((p (make-temp-audio-path (format nil "rt-~A-~A" fmt depth) ext)))
            (unwind-protect
                 (progn
                   (write-sound src p :format fmt :bit-depth depth)
                   (let* ((info (read-file-info p))
                          (loaded (read-sound p :format :f64))
                          (cmp (compare-sounds src loaded)))
                     (is eq exp-cont (getf info :container))
                     (is eq exp-sub (getf info :subtype))
                     (is = n (sound-frames loaded))
                     (is = 48000 (sound-rate loaded))
                     (is = 2 (sound-channels loaded))
                     (true (< (getf cmp :max-abs-diff) tol)
                           "Format ~S depth ~S diff ~G >= ~G" fmt depth (getf cmp :max-abs-diff) tol)
                     (is string= "Nami Test" (getf (sound-metadata loaded) :title))))
              (when (probe-file p) (delete-file p))))))
      ;; Unsupported write formats signal unsupported-format
      (fail (write-sound src (make-temp-audio-path "bad" "mp3") :format :mp3) unsupported-format)
      (fail (write-sound src (make-temp-audio-path "bad" "ogg") :format :ogg) unsupported-format))))

(define-test io-exact-pcm-code-roundtrip-tests
  :parent nami-sound/tests
  ;; B2 + R2 + NB7: With SFC_SET_NORM_DOUBLE disabled, exact integer codes k / 2^(bits-1)
  ;; round-trip bit-for-bit across :pcm8 (WAV, BWF, RF64), :pcm16, :pcm24, and :pcm32.
  (dolist (spec '((:wav  "wav"  :pcm8  8  128.0d0        (-128 -100 -1 0 1 100 127))
                  (:bwf  "bwf"  :pcm8  8  128.0d0        (-128 -100 -1 0 1 100 127))
                  (:rf64 "rf64" :pcm8  8  128.0d0        (-128 -100 -1 0 1 100 127))
                  (:wav  "wav"  :pcm16 16 32768.0d0      (-32768 -20000 -1 0 1 20000 32767))
                  (:wav  "wav"  :pcm24 24 8388608.0d0    (-8388608 -1234567 -1 0 1 1234567 8388607))
                  (:wav  "wav"  :pcm32 32 2147483648.0d0 (-2147483648 -123456789 -1 0 1 123456789 2147483647))))
    (destructuring-bind (fmt ext depth bits scale codes) spec
      (let* ((p (make-temp-audio-path (format nil "exact-~A-~A" fmt depth) ext))
             (arr (map '(simple-array double-float (*))
                       (lambda (k) (/ (float k 1.0d0) scale))
                       codes))
             (s (dither (make-sound-from-arrays arr :sample-rate 48000 :format :f64)
                        :method :none :bits bits)))
        (unwind-protect
             (progn
               (write-sound s p :format fmt :bit-depth depth)
               (let* ((reloaded (read-sound p :format :f64))
                      (got (aref (sound-samples reloaded) 0))
                      (got-codes (loop for i below (length got)
                                       collect (round (* (aref got i) scale)))))
                 (is equal codes got-codes)))
          (when (probe-file p) (delete-file p)))))))

(define-test io-bwf-cues-and-smpl-roundtrip-tests
  :parent nami-sound/tests
  ;; B4 + R3 + N2 + N3 + N4 + N5:
  ;; BWF bext (explicit & default current date/time), WAV cue+ltxt+labl+note
  ;; for marks/regions/labels (keywords & strings, distinct text), smpl loops,
  ;; FLAC warning on dropped annotations, and >100 cue truncation warning.
  (let* ((p (make-temp-audio-path "bwf-full" "bwf"))
         (p-def (make-temp-audio-path "bwf-defdate" "bwf"))
         (p-flac (make-temp-audio-path "flac-warn" "flac"))
         (p-many (make-temp-audio-path "many-cues" "wav"))
         (bwf-in '(:description "Studio master"
                   :originator "Nami"
                   :originator-reference "REF001"
                   :origination-date "2026-12-22"
                   :origination-time "16:45:00"
                   :time-reference 48000
                   :version 1
                   :coding-history "A=PCM,F=48000,W=24,M=mono"))
         (loops-in '((:mode :forward :start 100 :end 800 :count 0)))
         (base (make-sound-from-arrays (make-array 1024 :element-type 'double-float :initial-element 0.0d0)
                                       :sample-rate 48000 :format :f64
                                       :metadata (list :title "BWF Test" :bwf bwf-in :loops loops-in)))
         (s (add-label
             (add-label
              (add-region
               (add-region
                (add-mark
                 (add-mark
                  (add-mark base :hit (engine:samples 32) :text "kick")
                  :bare (engine:samples 48))
                 "downbeat" (engine:samples 64) :text "beat 1")
                :verse (engine:samples 128) (engine:samples 512) :text "Verse 1")
               "chorus" (engine:samples 512) (engine:samples 768))
              :phrase (engine:samples 200) :end (engine:samples 400) :text "legato")
             "cue-note" (engine:samples 300) :text "breath")))
    (unwind-protect
         (progn
           (write-sound s p :format :bwf :bit-depth :pcm24)
           (let* ((info (read-file-info p))
                  (loaded (read-sound p :format :f64))
                  (meta (sound-metadata loaded))
                  (bwf-out (getf meta :bwf))
                  (loops-out (getf meta :loops)))
             (is eq :bwf (getf info :container))
             (is eq :pcm24 (getf info :subtype))
             ;; BWF bext fields
             (is string= "Studio master" (getf bwf-out :description))
             (is string= "Nami" (getf bwf-out :originator))
             (is string= "REF001" (getf bwf-out :originator-reference))
             (is string= "2026-12-22" (getf bwf-out :origination-date))
             (is string= "16:45:00" (getf bwf-out :origination-time))
             (is = 48000 (getf bwf-out :time-reference))
             ;; Marks: keyword with distinct text, bare keyword, string with text
             (is = 3 (length (sound-marks loaded)))
             (let ((m0 (first (sound-marks loaded)))
                   (m1 (second (sound-marks loaded)))
                   (m2 (third (sound-marks loaded))))
               (is eq :hit (mark-name m0))
               (is = 32 (mark-position m0))
               (is string= "kick" (mark-text m0))
               (is eq :bare (mark-name m1))
               (is = 48 (mark-position m1))
               (is eq nil (mark-text m1))
               (is string= "downbeat" (mark-name m2))
               (is = 64 (mark-position m2))
               (is string= "beat 1" (mark-text m2)))
             ;; Regions: keyword :verse resolves via resolve-region & keeps text; string "chorus" stays string
             (is = 2 (length (sound-regions loaded)))
             (let ((r0 (first (sound-regions loaded)))
                   (r1 (second (sound-regions loaded))))
               (is eq :verse (region-name r0))
               (is = 128 (region-start r0))
               (is = 512 (region-end r0))
               (is string= "Verse 1" (region-text r0))
               (multiple-value-bind (rs re) (resolve-region loaded :verse)
                 (is = 128 rs)
                 (is = 512 re))
               (is string= "chorus" (region-name r1))
               (is = 512 (region-start r1))
               (is = 768 (region-end r1))
               (is eq nil (region-text r1)))
             ;; Labels: span keyword label and point string label
             (is = 2 (length (sound-labels loaded)))
             (let ((l0 (first (sound-labels loaded)))
                   (l1 (second (sound-labels loaded))))
               (is eq :phrase (label-name l0))
               (is = 200 (label-start l0))
               (is = 400 (label-end l0))
               (is string= "legato" (label-text l0))
               (is string= "cue-note" (label-name l1))
               (is = 300 (label-start l1))
               (is = 300 (label-end l1))
               (is string= "breath" (label-text l1)))
             ;; smpl loops
             (is = 1 (length loops-out))
             (is eq :forward (getf (first loops-out) :mode))
             (is = 100 (getf (first loops-out) :start))
             (is = 800 (getf (first loops-out) :end))
             ;; NB6: regions-from-markers on a loaded sound is idempotent (no duplicate ":HIT"/":VERSE")
             (let ((re-imported (regions-from-markers loaded)))
               (is = (length (sound-marks loaded)) (length (sound-marks re-imported)))
               (is = (length (sound-regions loaded)) (length (sound-regions re-imported)))
               (is = (length (sound-labels loaded)) (length (sound-labels re-imported)))))
           ;; NB8 + mutation survivor: lossless escaping for ":literal", "\:hit", and ""
           (let ((p-esc (make-temp-audio-path "escaped-names" "wav")))
             (unwind-protect
                  (let* ((es (add-mark
                              (add-mark
                               (add-mark (make-silence 0.01d0 :sample-rate 48000 :channels 1)
                                         ":literal" (engine:samples 10))
                               "\\:hit" (engine:samples 20))
                              "" (engine:samples 30))))
                    (write-sound es p-esc :format :wav :bit-depth :pcm16)
                    (let ((ms (sound-marks (read-sound p-esc :format :f64))))
                      (is equal '(":literal" "\\:hit" "") (mapcar #'mark-name ms))))
               (when (probe-file p-esc) (delete-file p-esc))))
           ;; NB3: writing loops to FLAC warns; writing >16 loops warns and truncates to 16
           (let ((p-lflac (make-temp-audio-path "loops-flac" "flac"))
                 (p-l18 (make-temp-audio-path "loops-18" "wav")))
             (unwind-protect
                  (let ((loop-warn-flac nil)
                        (loop-warn-18 nil)
                        (s-18 (make-sound-from-arrays
                               (make-array 1000 :element-type 'double-float :initial-element 0.0d0)
                               :sample-rate 48000 :format :f64
                               :metadata (list :loops (loop for i below 18
                                                            collect (list :mode :forward :start (* i 10) :end (+ (* i 10) 5) :count 0))))))
                    (handler-bind ((warning (lambda (w) (setf loop-warn-flac t) (muffle-warning w))))
                      (write-sound base p-lflac :format :flac :bit-depth :pcm24))
                    (true loop-warn-flac "Expected warning when writing smpl loops to FLAC")
                    (handler-bind ((warning (lambda (w) (setf loop-warn-18 t) (muffle-warning w))))
                      (write-sound s-18 p-l18 :format :wav :bit-depth :pcm16))
                    (true loop-warn-18 "Expected warning when writing >16 smpl loops")
                    (is = 16 (length (getf (sound-metadata (read-sound p-l18 :format :f64)) :loops))))
               (when (probe-file p-lflac) (delete-file p-lflac))
               (when (probe-file p-l18) (delete-file p-l18))))
           ;; N4: default bext origination-date matches current decoded year-month-day
           (multiple-value-bind (sec min hr day mon yr) (get-decoded-time)
             (declare (ignore sec min hr))
             (let ((today (format nil "~4,'0D-~2,'0D-~2,'0D" yr mon day)))
               (write-sound (make-silence 0.01d0 :sample-rate 48000 :channels 1)
                            p-def :format :bwf :bit-depth :pcm24)
               (let ((bwf-def (getf (getf (read-file-info p-def) :metadata) :bwf)))
                 (is string= today (getf bwf-def :origination-date)))))
           ;; N3: writing FLAC with marks/regions warns that annotations are dropped
           (let ((flac-warned nil))
             (handler-bind ((warning (lambda (w) (setf flac-warned t) (muffle-warning w))))
               (write-sound s p-flac :format :flac :bit-depth :pcm24))
             (true flac-warned "Expected warning when writing FLAC with marks/regions/labels"))
           ;; N2: writing >100 cue entries warns and truncates to 100
           (let ((many (make-silence 0.05d0 :sample-rate 48000 :channels 1))
                 (trunc-warned nil))
             (dotimes (i 105)
               (setf many (add-mark many (format nil "m-~D" i) (engine:samples (* i 10)))))
             (handler-bind ((warning (lambda (w) (setf trunc-warned t) (muffle-warning w))))
               (write-sound many p-many :format :wav :bit-depth :pcm16))
             (true trunc-warned "Expected warning when writing >100 cue entries")
             (is = 100 (length (sound-marks (read-sound p-many :format :f64))))))
      (dolist (f (list p p-def p-flac p-many))
        (when (probe-file f) (delete-file f))))))

(define-test io-loops-and-bext-follow-edits-tests
  :parent nami-sound/tests
  ;; R4: smpl loops map through position-map, dropped loops warn, and
  ;; bext :time-reference shifts by the new start frame.
  (let* ((p (make-temp-audio-path "r4-trimmed" "bwf"))
         (bwf-in '(:description "Edit-tracked" :time-reference 48000))
         (loops-in '((:mode :forward :start 100 :end 300 :count 0)
                     (:mode :forward :start 600 :end 900 :count 0)))
         (s (make-sound-from-arrays (make-array 1000 :element-type 'double-float :initial-element 0.0d0)
                                    :sample-rate 48000 :format :f64
                                    :metadata (list :bwf bwf-in :loops loops-in)))
         (drop-warned nil))
    (unwind-protect
         (let ((trimmed
                 (handler-bind ((warning (lambda (w) (setf drop-warned t) (muffle-warning w))))
                   (trim s (engine:samples 50) (engine:samples 400)))))
           (true drop-warned "Expected warning when loop [600, 900) is dropped by trim")
           (write-sound trimmed p :format :bwf :bit-depth :pcm24)
           (let* ((loaded (read-sound p :format :f64))
                  (meta (sound-metadata loaded))
                  (bwf-out (getf meta :bwf))
                  (loops-out (getf meta :loops)))
             (is = 48050 (getf bwf-out :time-reference))
             (is = 1 (length loops-out))
             (is = 50 (getf (first loops-out) :start))
             (is = 250 (getf (first loops-out) :end))))
      (when (probe-file p) (delete-file p)))))

(define-test io-dither-rules-and-exactness-tests
  :parent nami-sound/tests
  (let* ((n 1024)
         (arr (make-array n :element-type 'double-float :initial-element (/ 100.0d0 32768.0d0)))
         (s (make-sound-from-arrays arr :sample-rate 48000 :format :f64))
         (p1 (make-temp-audio-path "exact-p1" "wav"))
         (p2 (make-temp-audio-path "exact-p2" "wav"))
         (p3 (make-temp-audio-path "exact-p3" "wav"))
         (p24 (make-temp-audio-path "exact-p24" "wav"))
         (p24-to-16 (make-temp-audio-path "exact-p24-16" "wav"))
         (p-paste (make-temp-audio-path "exact-paste" "wav"))
         (p-merge (make-temp-audio-path "exact-merge" "wav"))
         (p-d1 (make-temp-audio-path "dither-eq-1" "wav"))
         (p-d2 (make-temp-audio-path "dither-eq-2" "wav"))
         (p-opt (make-temp-audio-path "dither-optout" "wav"))
         (p32a (make-temp-audio-path "pcm32-tpdf" "wav"))
         (p32b (make-temp-audio-path "pcm32-none" "wav")))
    (unwind-protect
         (progn
           ;; R5: write-sound no longer takes :dither; dither uses ecase on :method
           (fail (apply #'write-sound s p1 '(:bit-depth :pcm16 :dither :none)) program-error)
           (fail (dither s :method :tdpf) type-error)
           ;; R5: (dither s :method :none :bits 16) records :dither :none in metadata & history
           ;; and write-sound honours it without dithering!
           (let ((no-d (dither s :method :none :bits 16)))
             (is eq :none (getf (sound-metadata no-d) :dither))
             (is eq :none (getf (rest (sound-operation no-d)) :method))
             (write-sound no-d p-opt :bit-depth :pcm16)
             (is = 0.0d0 (getf (compare-sounds no-d (read-sound p-opt :format :f64)) :max-abs-diff)))
           ;; B3: :pcm32 IS dithered by default (differs from (dither frac :method :none :bits 32))
           (let* ((frac (make-sound-from-arrays (make-array 256 :element-type 'double-float :initial-element 0.1d0)
                                                :sample-rate 48000 :format :f64)))
             (write-sound frac p32a :bit-depth :pcm32)
             (write-sound (dither frac :method :none :bits 32) p32b :bit-depth :pcm32)
             (let ((cmp (compare-sounds (read-sound p32a :format :f64) (read-sound p32b :format :f64))))
               (true (> (getf cmp :max-abs-diff) 0.0d0)
                     "Expected :pcm32 default TPDF to differ from (dither :method :none :bits 32)")))
           ;; B3 + N12: Exactness tracking through version history
           (write-sound (dither s :method :none :bits 16) p1 :bit-depth :pcm16)
           (let* ((r16 (read-sound p1 :format :f64))
                  (trimmed (reverse-sound (trim r16 (engine:samples 100) (engine:samples 500))))
                  (gained (gain trimmed -1.0d0))
                  (flt (make-sound-from-arrays (make-array 400 :element-type 'double-float
                                                           :initial-element (/ 100.0d0 32768.0d0))
                                               :sample-rate 48000 :format :f64)))
             ;; Trimmed/reversed 16-bit PCM stays exact -> write skips dither
             (write-sound trimmed p2 :bit-depth :pcm16)
             (is = 0.0d0 (getf (compare-sounds trimmed (read-sound p2 :format :f64)) :max-abs-diff))
             ;; Gained version is not exact -> write dithers
             (write-sound gained p3 :bit-depth :pcm16)
             (true (> (getf (compare-sounds gained (read-sound p3 :format :f64)) :max-abs-diff) 0.0d0))
             ;; R7 (M12): 16-bit file pasted with a float sound MUST be dithered
             (let ((pasted (paste trimmed (trim flt (engine:samples 0) (engine:samples 100)) (engine:samples 50))))
               (write-sound pasted p-paste :bit-depth :pcm16)
               (true (> (getf (compare-sounds pasted (read-sound p-paste :format :f64)) :max-abs-diff) 0.0d0)
                     "Expected 16-bit file pasted with float sound to be dithered"))
             ;; R7 (M13): 16-bit file merged with a float sound MUST be dithered (every, not some)
             (let ((merged (merge-channels (list trimmed flt))))
               (write-sound merged p-merge :bit-depth :pcm16)
               (true (> (getf (compare-sounds merged (read-sound p-merge :format :f64)) :max-abs-diff) 0.0d0)
                     "Expected 16-bit file merged with float sound to be dithered")))
           ;; R7 (M11): 24-bit-exact version written at 16 bits MUST be dithered
           (write-sound (dither s :method :none :bits 24) p24 :bit-depth :pcm24)
           (let ((r24 (read-sound p24 :format :f64)))
             (write-sound r24 p24-to-16 :bit-depth :pcm16)
             (true (> (getf (compare-sounds r24 (read-sound p24-to-16 :format :f64)) :max-abs-diff) 0.0d0)
                   "Expected 24-bit-exact version written at 16 bits to be dithered")
             ;; Mixed exact depths (mutation survivor): 24-bit pasted into 16-bit -> max=24 -> dithered at 16 bits!
             (let* ((r16 (read-sound p1 :format :f64))
                    (mixed (paste r16 (trim r24 (engine:samples 0) (engine:samples 200)) (engine:samples 100)))
                    (p-mix (make-temp-audio-path "mix-16-24" "wav")))
               (unwind-protect
                    (progn
                      (write-sound mixed p-mix :bit-depth :pcm16)
                      (true (> (getf (compare-sounds mixed (read-sound p-mix :format :f64)) :max-abs-diff) 0.0d0)
                            "Expected 24-bit pasted into 16-bit to be dithered on 16-bit write"))
                 (when (probe-file p-mix) (delete-file p-mix)))))
           ;; Mutation survivors: exactness preserved by SNAPSHOT and SPLIT-CHANNELS
           (let* ((r16 (read-sound p1 :format :f64))
                  (snapped (snapshot r16 :exact-snap))
                  (st16 (merge-channels (list r16 r16)))
                  (ch0 (first (split-channels st16)))
                  (p-snap (make-temp-audio-path "exact-snap" "wav"))
                  (p-split (make-temp-audio-path "exact-split" "wav")))
             (unwind-protect
                  (progn
                    (write-sound snapped p-snap :bit-depth :pcm16)
                    (is = 0.0d0 (getf (compare-sounds snapped (read-sound p-snap :format :f64)) :max-abs-diff))
                    (write-sound ch0 p-split :bit-depth :pcm16)
                    (is = 0.0d0 (getf (compare-sounds ch0 (read-sound p-split :format :f64)) :max-abs-diff)))
               (when (probe-file p-snap) (delete-file p-snap))
               (when (probe-file p-split) (delete-file p-split))))
           ;; NB1 + NB2: :none for 16 bits still dithers at 24 bits; DSP ops clear stale :dither :none metadata
           (let* ((frac (make-sound-from-arrays (make-array 256 :element-type 'double-float :initial-element 0.1d0)
                                                :sample-rate 48000 :format :f64))
                  (opt16 (dither frac :method :none :bits 16))
                  (opt24 (dither frac :method :none :bits 24))
                  (gained-opt (gain opt16 -1.0d0))
                  (tpdf-opt (dither-tpdf opt16 :bits 16))
                  (p-nb1a (make-temp-audio-path "nb1-opt16-at-24" "wav"))
                  (p-nb1b (make-temp-audio-path "nb1-opt24-at-24" "wav")))
             (unwind-protect
                  (progn
                    (write-sound opt16 p-nb1a :bit-depth :pcm24)
                    (write-sound opt24 p-nb1b :bit-depth :pcm24)
                    (true (> (getf (compare-sounds (read-sound p-nb1a :format :f64)
                                                   (read-sound p-nb1b :format :f64))
                                   :max-abs-diff)
                             0.0d0)
                          "Expected (dither :method :none :bits 16) to still dither when written at :pcm24")
                    (is eq nil (getf (sound-metadata gained-opt) :dither))
                    (is eq nil (getf (sound-metadata tpdf-opt) :dither))
                    ;; NB1: region op clears stale :dither :none metadata too
                    (let ((reg-opt (gain opt16 -1.0d0 :region (list (engine:samples 10) (engine:samples 50)) :crossfade 0)))
                      (is eq nil (getf (sound-metadata reg-opt) :dither))))
               (when (probe-file p-nb1a) (delete-file p-nb1a))
               (when (probe-file p-nb1b) (delete-file p-nb1b))))
           ;; T1: :none opt-out survives all sample-preserving edits (trim, reverse, repeat,
           ;; join, split-channels, merge-channels, add-mark, add-region, snapshot, join with r16)
           (let* ((opt (dither s :method :none :bits 16))
                  (r16 (read-sound p1 :format :f64))
                  (variants (list (trim opt (engine:samples 10) (engine:samples 200))
                                  (reverse-sound opt)
                                  (repeat opt 2)
                                  (join-sounds (list opt opt) :crossfade 0)
                                  (join-sounds (list r16 opt) :crossfade 0)
                                  (first (split-channels (merge-channels (list opt opt))))
                                  (merge-channels (list r16 opt))
                                  (add-mark opt :m (engine:samples 10))
                                  (add-region opt :r (engine:samples 10) (engine:samples 50))
                                  (snapshot opt :none-snap))))
             (dolist (v variants)
               (let ((pv (make-temp-audio-path "t1-opt" "wav")))
                 (unwind-protect
                      (progn
                        (write-sound v pv :bit-depth :pcm16)
                        (is = 0.0d0 (getf (compare-sounds v (read-sound pv :format :f64)) :max-abs-diff)))
                   (when (probe-file pv) (delete-file pv))))))
           ;; Mixed 16/24-bit dither through merge-channels (mutation survivor)
           (let* ((r16 (read-sound p1 :format :f64))
                  (r24 (read-sound p24 :format :f64))
                  (m16-24 (merge-channels (list r16 r24)))
                  (pm (make-temp-audio-path "mix-merge-16-24" "wav")))
             (unwind-protect
                  (progn
                    (write-sound m16-24 pm :bit-depth :pcm16)
                    (true (> (getf (compare-sounds m16-24 (read-sound pm :format :f64)) :max-abs-diff) 0.0d0)
                          "Expected merge-channels of 16-bit and 24-bit files to be dithered at :pcm16"))
               (when (probe-file pm) (delete-file pm))))
           ;; R7 (M15): (write-sound (dither-tpdf s :bits 16) ...) equals write-sound's own TPDF output
           (let ((sig (make-sound-from-arrays
                       (let ((a (make-array 512 :element-type 'double-float)))
                         (dotimes (i 512 a)
                           (setf (aref a i) (* 0.01d0 (sin (/ (* 2.0d0 pi 997.0d0 i) 48000.0d0))))))
                       :sample-rate 48000 :format :f64)))
             (write-sound (dither-tpdf sig :bits 16 :seed 20261220) p-d1 :bit-depth :pcm16 :seed 20261220)
             (write-sound sig p-d2 :bit-depth :pcm16 :seed 20261220)
             (is = 0.0d0 (getf (compare-sounds (read-sound p-d1 :format :f64)
                                               (read-sound p-d2 :format :f64))
                               :max-abs-diff))))
      (dolist (f (list p1 p2 p3 p24 p24-to-16 p-paste p-merge p-d1 p-d2 p-opt p32a p32b))
        (when (probe-file f) (delete-file f))))))

(define-test io-ogg-and-mp3-read-tests
  :parent nami-sound/tests
  (let ((ogg-path (make-temp-audio-path "fixture" "ogg"))
        (mp3-path (make-temp-audio-path "fixture" "mp3")))
    (unwind-protect
         (progn
           (%write-encoded-fixture ogg-path nami-sound::+sf-format-ogg+ nami-sound::+sf-format-vorbis+ 4800 48000)
           (let ((s (read-sound ogg-path :format :f64)))
             (is = 4800 (sound-frames s))
             (is = 48000 (sound-rate s))
             (is = 1 (sound-channels s))
             (is = 200 (length (aref (sound-samples s :start (engine:samples 100) :end (engine:samples 300)) 0))))
           (%write-encoded-fixture mp3-path nami-sound::+sf-format-mpeg+ nami-sound::+sf-format-mpeg-layer-iii+ 4800 48000)
           (let ((s (read-sound mp3-path :format :f64)))
             (true (>= (sound-frames s) 4800))
             (is = 48000 (sound-rate s))
             (is = 1 (sound-channels s))
             (is = 200 (length (aref (sound-samples s :start (engine:samples 100) :end (engine:samples 300)) 0)))))
      (when (probe-file ogg-path) (delete-file ogg-path))
      (when (probe-file mp3-path) (delete-file mp3-path)))))

(define-test io-lazy-seeking-change-detection-and-clipping-tests
  :parent nami-sound/tests
  (let ((p (make-temp-audio-path "seek" "wav")))
    (unwind-protect
         (let* ((n 20000)
                (arr (make-array n :element-type 'double-float)))
           (dotimes (i n) (setf (aref arr i) (float (/ i n) 1.0d0)))
           (write-sound (make-sound-from-arrays arr :format :f64) p :bit-depth :f64)
           ;; N3: Lazy seeking counts ACTUAL frames decoded from disk (must be <= 512, not 20000!)
           (clear-cache)
           (setf nami-sound::*file-frames-read* 0)
           (let* ((*chunk-frames* 256)
                  (s (read-sound p :format :f64))
                  (tail (sound-samples s :start (engine:samples 19900) :end (engine:samples 20000))))
             (is = 100 (length (aref tail 0)))
             (true (< (abs (- (aref (aref tail 0) 0) (/ 19900.0d0 n))) 1d-12))
             (true (<= nami-sound::*file-frames-read* 512)
                   "Expected <= 512 frames read from disk, got ~D" nami-sound::*file-frames-read*)
             ;; N1 (M29): Same-size immediate rewrite (same second, different nanosecond mtime)
             ;; MUST still be detected and signal sound-io-error!
             (let ((arr2 (make-array n :element-type 'double-float :initial-element 0.25d0)))
               (sleep 0.02)
               (write-sound (make-sound-from-arrays arr2 :format :f64) p :bit-depth :f64)
               (clear-cache)
               (fail (sound-samples s :start (engine:samples 0) :end (engine:samples 10)) sound-io-error))
             ;; N5: Different-size change also signals sound-io-error
             (write-sound (make-sound-from-arrays (make-array 100 :element-type 'double-float :initial-element 0.0d0)
                                                  :format :f64)
                          p :bit-depth :f64)
             (clear-cache)
             (fail (sound-samples s :start (engine:samples 0) :end (engine:samples 10)) sound-io-error))
           ;; Re-write original for defsound test
           (write-sound (make-sound-from-arrays arr :format :f64) p :bit-depth :f64)
           (let ((d1 (register-sound :io-test-kick p :format :f64))
                 (d2 (register-sound :io-test-kick p :format :f64)))
             (is eq d1 d2)
             (is = n (sound-frames d1)))
           (remove-sound :io-test-kick))
      (when (probe-file p) (delete-file p))))
  ;; Clipping warning reports exact count & peak
  (let ((p (make-temp-audio-path "clip" "wav"))
        (warned-count nil)
        (warned-peak nil))
    (unwind-protect
         (let ((hot (make-sound-from-arrays #(0.0d0 1.25d0 -1.5d0 0.5d0) :format :f64)))
           (handler-bind ((clipping-warning
                            (lambda (w)
                              (setf warned-count (clipping-warning-count w)
                                    warned-peak (clipping-warning-peak w))
                              (muffle-warning w))))
             (write-sound hot p :bit-depth :pcm16))
           (is = 2 warned-count)
           (is = 1.5d0 warned-peak))
      (when (probe-file p) (delete-file p)))))

(define-test dither-determinism-and-chunk-invariance-tests
  :parent nami-sound/tests
  (let* ((n 1000)
         (arr (make-array n :element-type 'double-float)))
    (dotimes (i n)
      (setf (aref arr i) (* 0.001d0 (sin (/ (* 2.0d0 pi 997.0d0 i) 48000.0d0)))))
    (let* ((s (make-sound-from-arrays arr :format :f64))
           (d (dither s :method :tpdf :bits 16 :seed 42))
           (whole (let ((*chunk-frames* 1000)) (clear-cache) (sound-samples d)))
           (chunked (let ((*chunk-frames* 73)) (clear-cache) (sound-samples d))))
      (is equalp (aref whole 0) (aref chunked 0)))))

(defun %measure-tpdf-16bit-quality (sig d sr freq nfft nseg)
  "Returns (VALUES NOISE-DBFS MAX-HARMONIC-EXCESS-DB) for a 16-bit TPDF-dithered
signal D compared against reference sine SIG."
  (let* ((total (* nfft nseg))
         (sum-sq 0.0d0))
    (dotimes (i total)
      (let ((e (- (aref d i) (aref sig i))))
        (incf sum-sq (* e e))))
    (let ((noise-dbfs (* 20.0d0 (log (sqrt (/ sum-sq total)) 10.0d0)))
          (win (make-array nfft :element-type 'double-float))
          (win-pow 0.0d0))
      (dotimes (k nfft)
        (let ((w (* 0.5d0 (- 1.0d0 (cos (/ (* 2.0d0 pi k) nfft))))))
          (setf (aref win k) w)
          (incf win-pow (* w w))))
      (flet ((avg-bin-db (target-hz)
               (let ((p-sum 0.0d0)
                     (omega (/ (* 2.0d0 pi target-hz) sr)))
                 (dotimes (seg nseg)
                   (let ((off (* seg nfft)) (re 0.0d0) (im 0.0d0))
                     (dotimes (k nfft)
                       (let ((x (* (aref d (+ off k)) (aref win k)))
                             (ang (* omega k)))
                         (incf re (* x (cos ang)))
                         (decf im (* x (sin ang)))))
                     (incf p-sum (+ (* re re) (* im im)))))
                 (* 10.0d0 (log (/ p-sum (* nseg win-pow)) 10.0d0)))))
        (let* ((ref-freqs '(1311.0d0 2450.0d0 3510.0d0 4620.0d0 5730.0d0 6840.0d0 7950.0d0 9110.0d0))
               (floor-vals (mapcar #'avg-bin-db ref-freqs))
               (floor-db (/ (reduce #'+ floor-vals) (length floor-vals)))
               (max-excess (loop for h from 2 to 10
                                 maximize (- (avg-bin-db (* h freq)) floor-db))))
          (values noise-dbfs max-excess))))))

(define-test dither-tpdf-in-memory-measured-quality-tests
  :parent nami-sound/tests
  ;; R7 (M28): Approved measured assertions on in-memory DITHER-TPDF alongside written-file test.
  (let* ((sr 48000)
         (freq 997.0d0)
         (amp (* (sqrt 2.0d0) (expt 10.0d0 (/ -60.0d0 20.0d0))))
         (nfft 8192)
         (nseg 64)
         (total (* nfft nseg))
         (sig (make-array total :element-type 'double-float)))
    (dotimes (i total)
      (setf (aref sig i) (* amp (sin (/ (* 2.0d0 pi freq i) sr)))))
    (let* ((s (make-sound-from-arrays sig :sample-rate sr :format :f64))
           (d (aref (sound-samples (dither-tpdf s :bits 16 :seed 20261220)) 0)))
      (multiple-value-bind (noise-dbfs max-excess)
          (%measure-tpdf-16bit-quality sig d sr freq nfft nseg)
        (true (<= (abs (- noise-dbfs -96.33d0)) 0.25d0)
              "In-memory 16-bit TPDF wideband error RMS ~,3F dBFS outside -96.33 +/- 0.25 dBFS"
              noise-dbfs)
        (true (<= max-excess 2.5d0)
              "In-memory 16-bit TPDF max harmonic excess ~,3F dB exceeded 2.5 dB"
              max-excess)))))

(define-test dither-tpdf-written-file-measured-quality-tests
  :parent nami-sound/tests
  ;; B2 + B3: Approved measured assertions run on a WRITTEN-AND-REREAD 16-bit WAV file!
  (let* ((sr 48000)
         (freq 997.0d0)
         (amp (* (sqrt 2.0d0) (expt 10.0d0 (/ -60.0d0 20.0d0))))
         (nfft 8192)
         (nseg 64)
         (total (* nfft nseg))
         (sig (make-array total :element-type 'double-float))
         (p (make-temp-audio-path "tpdf-measured" "wav")))
    (dotimes (i total)
      (setf (aref sig i) (* amp (sin (/ (* 2.0d0 pi freq i) sr)))))
    (unwind-protect
         (let ((s (make-sound-from-arrays sig :sample-rate sr :format :f64)))
           (write-sound s p :format :wav :bit-depth :pcm16 :seed 20261220)
           (let* ((reloaded (read-sound p :format :f64))
                  (d (aref (sound-samples reloaded) 0)))
             (multiple-value-bind (noise-dbfs max-excess)
                 (%measure-tpdf-16bit-quality sig d sr freq nfft nseg)
               (true (<= (abs (- noise-dbfs -96.33d0)) 0.25d0)
                     "Written 16-bit TPDF wideband error RMS ~,3F dBFS outside -96.33 +/- 0.25 dBFS"
                     noise-dbfs)
               (true (<= max-excess 2.5d0)
                     "Written 16-bit TPDF max harmonic excess ~,3F dB exceeded 2.5 dB"
                     max-excess))))
      (when (probe-file p) (delete-file p)))))

(define-test io-latin1-utf8-and-atomic-overwrite-tests
  :parent nami-sound/tests
  ;; S4: Latin-1 é (0xE9) in INFO title, cue labl name, and bext description decodes
  ;; without error; long accented bext description truncates on UTF-8 char boundary.
  (let ((p-lat (make-temp-audio-path "latin1" "bwf"))
        (p-long (make-temp-audio-path "utf8-trunc" "bwf"))
        (p-self (make-temp-audio-path "overwrite-self" "wav")))
    (unwind-protect
         (progn
           ;; 1. Write a valid BWF with ASCII placeholders "cafX" then patch 'X' -> 0xE9 (Latin-1 é)
           (let* ((s (add-mark (make-sound-from-arrays #(0.0d0 0.25d0 -0.25d0 0.0d0)
                                                       :sample-rate 48000 :format :f64
                                                       :metadata '(:title "cafX"
                                                                   :bwf (:description "cafX")))
                               "cafX" (engine:samples 1))))
             (write-sound s p-lat :format :bwf :bit-depth :pcm16)
             (let* ((raw (with-open-file (in p-lat :element-type '(unsigned-byte 8))
                           (let ((buf (make-array (file-length in) :element-type '(unsigned-byte 8))))
                             (read-sequence buf in)
                             buf)))
                    (pat (map 'vector #'char-code "cafX"))
                    (patched 0))
               (loop for i from 0 to (- (length raw) 4)
                     when (and (= (aref raw i) (aref pat 0))
                               (= (aref raw (+ i 1)) (aref pat 1))
                               (= (aref raw (+ i 2)) (aref pat 2))
                               (= (aref raw (+ i 3)) (aref pat 3)))
                       do (setf (aref raw (+ i 3)) #xE9)
                          (incf patched))
               (true (>= patched 3) "Expected at least 3 cafX occurrences (title, bext, labl)")
               (with-open-file (out p-lat :direction :output :if-exists :supersede
                                          :element-type '(unsigned-byte 8))
                 (write-sequence raw out)))
             (let* ((loaded (read-sound p-lat :format :f64))
                    (meta (sound-metadata loaded))
                    (expected (concatenate 'string "caf" (string (code-char #xE9)))))
               (is = 4 (sound-frames loaded))
               (is string= expected (getf meta :title))
               (is string= expected (getf (getf meta :bwf) :description))
               (is string= expected (mark-name (first (sound-marks loaded))))))
           ;; 2. Long accented bext description (255 'a's + 2-byte UTF-8 'é') truncates cleanly
           (let* ((long-desc (concatenate 'string (make-string 255 :initial-element #\a)
                                          (string (code-char #xE9))))
                  (s (make-sound-from-arrays #(0.0d0 0.5d0)
                                             :sample-rate 48000 :format :f64
                                             :metadata (list :bwf (list :description long-desc)))))
             (write-sound s p-long :format :bwf :bit-depth :pcm16)
             (let* ((loaded (read-sound p-long :format :f64))
                    (desc (getf (getf (sound-metadata loaded) :bwf) :description)))
               (is = 255 (length desc))
               (is string= (make-string 255 :initial-element #\a) desc)))
           ;; 3. S5: Writing a sound over its own source file with a cold cache succeeds atomically!
           (let* ((arr (make-array 512 :element-type 'double-float :initial-element 0.5d0))
                  (orig (make-sound-from-arrays arr :sample-rate 48000 :format :f64)))
             (write-sound orig p-self :format :wav :bit-depth :f64)
             (clear-cache)
             (write-sound (gain (read-sound p-self :format :f64) -6.0d0) p-self :format :wav :bit-depth :f64)
             (let* ((after (read-sound p-self :format :f64))
                    (got (aref (aref (sound-samples after) 0) 0))
                    (expected (* 0.5d0 (expt 10.0d0 (/ -6.0d0 20.0d0)))))
               (is = 512 (sound-frames after))
               (true (< (abs (- got expected)) 1d-12))))
           ;; 4. T4: read-only target refused; symlink followed; file mode preserved;
           ;;    truncated temp file fails cleanly leaving original intact and removing temp file
           (let ((p-ro (make-temp-audio-path "readonly" "wav"))
                 (p-real (make-temp-audio-path "sym-real" "wav"))
                 (p-link (make-temp-audio-path "sym-link" "wav"))
                 (p-mode (make-temp-audio-path "mode-600" "wav"))
                 (p-trunc (make-temp-audio-path "trunc-flac" "flac"))
                 (p-wild (format nil "~Aloop [1]-~D.wav"
                                 (uiop:native-namestring (uiop:temporary-directory))
                                 (sb-posix:getpid))))
             (unwind-protect
                  (let ((s1 (make-sound-from-arrays (make-array 256 :element-type 'double-float :initial-element 0.5d0)
                                                    :sample-rate 48000 :format :f64))
                        (s2 (make-sound-from-arrays (make-array 256 :element-type 'double-float :initial-element 0.25d0)
                                                    :sample-rate 48000 :format :f64)))
                    ;; 4a. Read-only target (0444) signals sound-io-error and keeps original audio
                    (write-sound s1 p-ro :format :wav :bit-depth :f64)
                    (sb-posix:chmod (uiop:native-namestring p-ro) #o444)
                    (fail (write-sound s2 p-ro :format :wav :bit-depth :f64) sound-io-error)
                    (is = 0.5d0 (aref (aref (sound-samples (read-sound p-ro :format :f64)) 0) 0))
                    ;; 4b. Symlink followed: real file updated, link stays a symlink
                    (write-sound s1 p-real :format :wav :bit-depth :f64)
                    (sb-posix:symlink (uiop:native-namestring p-real) (uiop:native-namestring p-link))
                    (write-sound s2 p-link :format :wav :bit-depth :f64)
                    (is = 0.25d0 (aref (aref (sound-samples (read-sound p-real :format :f64)) 0) 0))
                    (is string= (uiop:native-namestring p-real) (sb-posix:readlink (uiop:native-namestring p-link)))
                    ;; 4c. File mode 0600 preserved across overwrite
                    (write-sound s1 p-mode :format :wav :bit-depth :f64)
                    (sb-posix:chmod (uiop:native-namestring p-mode) #o600)
                    (write-sound s2 p-mode :format :wav :bit-depth :f64)
                    (is = #o600 (logand (sb-posix:stat-mode (sb-posix:stat (uiop:native-namestring p-mode))) #o777))
                    ;; 4d. A temp file too short to open fails cleanly, leaves the original
                    ;;     intact, and is deleted (io-safety-tests.lisp has the full-disk cases)
                    (write-sound s1 p-trunc :format :flac :bit-depth :pcm24)
                    (let ((seen-tmp nil))
                      (let ((nami-sound::*after-write-temp-hook*
                              (lambda (tmp)
                                (setf seen-tmp tmp)
                                (sb-posix:truncate tmp 12))))
                        (fail (write-sound s2 p-trunc :format :flac :bit-depth :pcm24) sound-io-error))
                      (true (stringp seen-tmp))
                      (is eq nil (handler-case (progn (sb-posix:stat seen-tmp) t) (sb-posix:syscall-error () nil)))
                      (true (< (abs (- (aref (aref (sound-samples (read-sound p-trunc :format :f64)) 0) 0) 0.5d0)) 1d-4)))
                    ;; 4e. NB6: Wildcard filename "loop [1].wav" reads and writes cleanly
                    (write-sound s1 p-wild :format :wav :bit-depth :f64)
                    (is = 256 (sound-frames (read-sound p-wild :format :f64)))
                    ;; 4f. NB7: Mixed valid UTF-8 'é' + one stray invalid byte preserves 'é'
                    (let* ((mixed (make-array 5 :element-type '(unsigned-byte 8)
                                                :initial-contents '(#x63 #x61 #x66 #xC3 #xA9)))
                           (with-bad (concatenate '(simple-array (unsigned-byte 8) (*)) mixed #(#xFF)))
                           (decoded (cffi:with-foreign-object (ptr :uint8 7)
                                      (dotimes (i 6) (setf (cffi:mem-aref ptr :uint8 i) (aref with-bad i)))
                                      (setf (cffi:mem-aref ptr :uint8 6) 0)
                                      (nami-sound::%read-c-bytes-utf8-or-latin1 ptr 6))))
                      (is string= (concatenate 'string "caf" (string (code-char #xE9)) (string (code-char #xFF)))
                          decoded)))
               (ignore-errors (sb-posix:chmod (uiop:native-namestring p-ro) #o644))
               (dolist (f (list p-ro p-real p-link p-mode p-trunc))
                 (ignore-errors (sb-posix:unlink (uiop:native-namestring f))))
               (ignore-errors (sb-posix:unlink p-wild)))))
      (dolist (f (list p-lat p-long p-self))
        (when (probe-file f) (delete-file f))))))
