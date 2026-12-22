(in-package #:nami-sound/tests)

;;;; Tests for Task 4 + PR #25 review fixes (B2, B3, B4, N3, N5, N12):
;;;; - Exact PCM integer code round-trips (SFC_SET_NORM_DOUBLE = SF_FALSE)
;;;; - Written-and-reread 16-bit TPDF dither measured quality (-96.33 +/- 0.25 dBFS, <= 2.5 dB)
;;;; - ECASE on :dither, :pcm32 dithering, exactness tracking through remaps
;;;; - BWF bext, cue markers (marks & regions), and smpl loops round-trip
;;;; - Lazy seeking counting actual decoded frames (*file-frames-read*)
;;;; - File mtime/size change detection

(defun make-temp-audio-path (name ext)
  (merge-pathnames (format nil "nami-sound-test-~A-~D-~D.~A"
                           name (get-universal-time) (random 100000) ext)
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
  ;; B2: With SFC_SET_NORM_DOUBLE disabled, exact integer codes k / 2^(bits-1)
  ;; round-trip bit-for-bit across :pcm16, :pcm24, and :pcm32 (no 0x7FFF scaling shift!).
  (dolist (spec '((:pcm16 32768.0d0 (-32768 -20000 -1 0 1 20000 32767))
                  (:pcm24 8388608.0d0 (-8388608 -1234567 -1 0 1 1234567 8388607))
                  (:pcm32 2147483648.0d0 (-2147483648 -123456789 -1 0 1 123456789 2147483647))))
    (destructuring-bind (depth scale codes) spec
      (let* ((p (make-temp-audio-path (format nil "exact-~A" depth) "wav"))
             (arr (map '(simple-array double-float (*))
                       (lambda (k) (/ (float k 1.0d0) scale))
                       codes))
             (s (make-sound-from-arrays arr :sample-rate 48000 :format :f64)))
        (unwind-protect
             (progn
               (write-sound s p :format :wav :bit-depth depth :dither :none)
               (let* ((reloaded (read-sound p :format :f64))
                      (got (aref (sound-samples reloaded) 0))
                      (got-codes (loop for i below (length got)
                                       collect (round (* (aref got i) scale)))))
                 (is equal codes got-codes)))
          (when (probe-file p) (delete-file p)))))))

(define-test io-bwf-cues-and-smpl-roundtrip-tests
  :parent nami-sound/tests
  ;; B4: BWF bext, cue markers (marks + regions), and smpl loops round-trip!
  (let* ((p (make-temp-audio-path "bwf-full" "bwf"))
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
         (s (add-region (add-mark base "downbeat" (engine:samples 64) :text "downbeat")
                        "verse" (engine:samples 128) (engine:samples 512))))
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
             ;; Cue marks and regions
             (is = 1 (length (sound-marks loaded)))
             (is = 64 (mark-position (first (sound-marks loaded))))
             (is string= "downbeat" (mark-name (first (sound-marks loaded))))
             (is = 1 (length (sound-regions loaded)))
             (is string= "verse" (region-name (first (sound-regions loaded))))
             (is = 128 (region-start (first (sound-regions loaded))))
             (is = 512 (region-end (first (sound-regions loaded))))
             ;; smpl loops
             (is = 1 (length loops-out))
             (is eq :forward (getf (first loops-out) :mode))
             (is = 100 (getf (first loops-out) :start))
             (is = 800 (getf (first loops-out) :end))))
      (when (probe-file p) (delete-file p)))))

(define-test io-dither-rules-and-exactness-tests
  :parent nami-sound/tests
  (let* ((n 1024)
         (arr (make-array n :element-type 'double-float :initial-element (/ 100.0d0 32768.0d0)))
         (s (make-sound-from-arrays arr :sample-rate 48000 :format :f64))
         (p1 (make-temp-audio-path "exact-p1" "wav"))
         (p2 (make-temp-audio-path "exact-p2" "wav"))
         (p3 (make-temp-audio-path "exact-p3" "wav"))
         (p32a (make-temp-audio-path "pcm32-tpdf" "wav"))
         (p32b (make-temp-audio-path "pcm32-none" "wav")))
    (unwind-protect
         (progn
           ;; B3: typo in :dither signals type-error (ecase)
           (fail (write-sound s p1 :bit-depth :pcm16 :dither :tdpf) type-error)
           (fail (dither s :method :tdpf) type-error)
           ;; B3: (dither s :method :none) records :dither :none in version metadata
           (let ((no-d (dither s :method :none)))
             (is eq :none (getf (sound-metadata no-d) :dither)))
           ;; B3: :pcm32 IS dithered by default (differs from :dither :none on fractional f64)
           (let* ((frac (make-sound-from-arrays (make-array 256 :element-type 'double-float :initial-element 0.1d0)
                                                :sample-rate 48000 :format :f64)))
             (write-sound frac p32a :bit-depth :pcm32 :dither :tpdf)
             (write-sound frac p32b :bit-depth :pcm32 :dither :none)
             (let ((cmp (compare-sounds (read-sound p32a :format :f64) (read-sound p32b :format :f64))))
               (true (> (getf cmp :max-abs-diff) 0.0d0)
                     "Expected :pcm32 :tpdf to differ from :dither :none")))
           ;; B3 + N12: Exactness tracking through version history!
           ;; Write a 16-bit PCM file, read it back -> exact-pcm-bits = 16.
           (write-sound s p1 :bit-depth :pcm16 :dither :none)
           (let* ((r16 (read-sound p1 :format :f64))
                  ;; Trimming/reversing preserves exactness at 16 bits -> re-write skips dither!
                  (trimmed (reverse-sound (trim r16 (engine:samples 100) (engine:samples 500))))
                  ;; Applying gain destroys exactness -> re-write DOES dither!
                  (gained (gain trimmed 0.0d0)))
             (write-sound trimmed p2 :bit-depth :pcm16 :dither :tpdf)
             (let ((cmp-exact (compare-sounds trimmed (read-sound p2 :format :f64))))
               (is = 0.0d0 (getf cmp-exact :max-abs-diff)))
             (write-sound gained p3 :bit-depth :pcm16 :dither :tpdf)
             (let ((cmp-dithered (compare-sounds gained (read-sound p3 :format :f64))))
               (true (> (getf cmp-dithered :max-abs-diff) 0.0d0)
                     "Expected gained (non-exact) version to be dithered on 16-bit write"))))
      (dolist (f (list p1 p2 p3 p32a p32b))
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
             ;; N5: Changing the file on disk (size/mtime) after read-sound signals sound-io-error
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

(define-test dither-tpdf-written-file-measured-quality-tests
  :parent nami-sound/tests
  ;; B2 + B3: Approved measured assertions run on a WRITTEN-AND-REREAD 16-bit WAV file!
  ;; -60 dBFS (RMS relative to 1.0) 997 Hz sine at 48 kHz, 64x8192 Hann averaged
  ;; spectrum, seed 20261220. Fails immediately if write-sound skips dither or if
  ;; libsndfile re-quantises the written codes.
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
           (write-sound s p :format :wav :bit-depth :pcm16 :dither :tpdf :seed 20261220)
           (let* ((reloaded (read-sound p :format :f64))
                  (d (aref (sound-samples reloaded) 0))
                  (sum-sq 0.0d0))
             (dotimes (i total)
               (let ((e (- (aref d i) (aref sig i))))
                 (incf sum-sq (* e e))))
             (let ((noise-dbfs (* 20.0d0 (log (sqrt (/ sum-sq total)) 10.0d0))))
               (true (<= (abs (- noise-dbfs -96.33d0)) 0.25d0)
                     "Written 16-bit TPDF wideband error RMS ~,3F dBFS outside -96.33 +/- 0.25 dBFS"
                     noise-dbfs))
             ;; Averaged Hann-windowed spectrum at harmonics 2f..10f vs inharmonic noise floor
             (let ((win (make-array nfft :element-type 'double-float))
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
                   (true (<= max-excess 2.5d0)
                         "Written 16-bit TPDF max harmonic excess ~,3F dB exceeded 2.5 dB"
                         max-excess))))))
      (when (probe-file p) (delete-file p)))))
