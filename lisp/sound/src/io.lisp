(in-package #:nami-sound)

;;;; Audio file I/O via libsndfile (CFFI).
;;;; - Read/write WAV, BWF, RF64, AIFF, FLAC; read Ogg and MP3.
;;;; - Large files are read lazily on demand via sf_seek + sf_readf_double.
;;;; - Bit-depth reduction on write applies TPDF dither by default and reports
;;;;   any clipping via CLIPPING-WARNING.

;;; libsndfile string & command constants (from sndfile.h)
(defconstant +sf-str-title+       #x01)
(defconstant +sf-str-copyright+   #x02)
(defconstant +sf-str-software+    #x03)
(defconstant +sf-str-artist+      #x04)
(defconstant +sf-str-comment+     #x05)
(defconstant +sf-str-date+        #x06)
(defconstant +sf-str-album+       #x07)

(defconstant +sf-seek-set+ 0)

(defconstant +sfc-get-cue-count+      #x10CD)
(defconstant +sfc-get-cue+            #x10CE)
(defconstant +sfc-set-cue+            #x10CF)
(defconstant +sfc-get-broadcast-info+ #x10F0)
(defconstant +sfc-set-broadcast-info+ #x10F1)

(cffi:defcstruct sf-cue-point
  (indx :int32)
  (position :uint32)
  (fcc-chunk :int32)
  (chunk-start :int32)
  (block-start :int32)
  (sample-offset :uint32)
  (name :char :count 256))

(cffi:defcstruct sf-cues-small
  (cue-count :uint32)
  (cue-points (:struct sf-cue-point) :count 100))

(defparameter +sf-string-tags+
  `((:title . ,+sf-str-title+)
    (:copyright . ,+sf-str-copyright+)
    (:software . ,+sf-str-software+)
    (:artist . ,+sf-str-artist+)
    (:comment . ,+sf-str-comment+)
    (:date . ,+sf-str-date+)
    (:album . ,+sf-str-album+)))

;;; Low-level libsndfile wrappers

(defun %sf-strerror (handle)
  (cffi:foreign-funcall-pointer (sf-sym "sf_strerror") ()
                                :pointer (or handle (cffi:null-pointer))
                                :string))

(defun %sf-open (path mode info-ptr)
  (cffi:foreign-funcall-pointer (sf-sym "sf_open") ()
                                :string path :int mode :pointer info-ptr :pointer))

(defun %sf-close (handle)
  (cffi:foreign-funcall-pointer (sf-sym "sf_close") () :pointer handle :int))

(defun %sf-seek (handle frames whence)
  (cffi:foreign-funcall-pointer (sf-sym "sf_seek") ()
                                :pointer handle :int64 frames :int whence :int64))

(defun %sf-readf-double (handle buf frames)
  (cffi:foreign-funcall-pointer (sf-sym "sf_readf_double") ()
                                :pointer handle :pointer buf :int64 frames :int64))

(defun %sf-writef-double (handle buf frames)
  (cffi:foreign-funcall-pointer (sf-sym "sf_writef_double") ()
                                :pointer handle :pointer buf :int64 frames :int64))

(defun %sf-get-string (handle str-type)
  (let ((p (cffi:foreign-funcall-pointer (sf-sym "sf_get_string") ()
                                         :pointer handle :int str-type :pointer)))
    (unless (cffi:null-pointer-p p)
      (cffi:foreign-string-to-lisp p))))

(defun %sf-set-string (handle str-type str)
  (cffi:foreign-funcall-pointer (sf-sym "sf_set_string") ()
                                :pointer handle :int str-type :string str :int))

(defun %sf-command (handle cmd data datasize)
  (cffi:foreign-funcall-pointer (sf-sym "sf_command") ()
                                :pointer handle :int cmd :pointer data :int datasize :int))

;;; Format mapping

(defun %major-format->keyword (fmt)
  (let ((major (logand fmt +sf-format-typemask+)))
    (cond
      ((= major +sf-format-wav+)  :wav)
      ((= major +sf-format-rf64+) :rf64)
      ((= major +sf-format-aiff+) :aiff)
      ((= major +sf-format-flac+) :flac)
      ((= major +sf-format-ogg+)  :ogg)
      ((= major +sf-format-mpeg+) :mp3)
      (t :unknown))))

(defun %subtype->keyword (fmt)
  (let ((sub (logand fmt +sf-format-submask+)))
    (cond
      ((= sub +sf-format-pcm-s8+)  :pcm8)
      ((= sub +sf-format-pcm-u8+)  :pcm8)
      ((= sub +sf-format-pcm-16+)  :pcm16)
      ((= sub +sf-format-pcm-24+)  :pcm24)
      ((= sub +sf-format-pcm-32+)  :pcm32)
      ((= sub +sf-format-float+)   :f32)
      ((= sub +sf-format-double+)  :f64)
      ((= sub +sf-format-vorbis+)  :vorbis)
      ((= sub +sf-format-mpeg-layer-iii+) :mp3)
      (t :unknown))))

(defun %infer-container-format (path explicit-format)
  (or explicit-format
      (let ((ext (string-downcase (or (pathname-type (pathname path)) ""))))
        (cond
          ((string= ext "wav")  :wav)
          ((string= ext "bwf")  :bwf)
          ((string= ext "rf64") :rf64)
          ((member ext '("aif" "aiff") :test #'string=) :aiff)
          ((string= ext "flac") :flac)
          ((member ext '("ogg" "oga") :test #'string=) :ogg)
          ((string= ext "mp3")  :mp3)
          (t :wav)))))

(defun %write-format-code (container bit-depth)
  (let* ((major
           (case container
             ((:wav :bwf) +sf-format-wav+)
             (:rf64 +sf-format-rf64+)
             (:aiff +sf-format-aiff+)
             (:flac +sf-format-flac+)
             (t (error 'unsupported-format
                       :format-name container
                       :message "Only :WAV, :BWF, :RF64, :AIFF, and :FLAC are supported for writing."))))
         (eff-depth (or bit-depth
                        (case container
                          ((:flac :bwf :aiff) :pcm24)
                          (t :f32))))
         (sub
           (case eff-depth
             ((8 :pcm8)   (if (eq container :wav) +sf-format-pcm-u8+ +sf-format-pcm-s8+))
             ((16 :pcm16) +sf-format-pcm-16+)
             ((24 :pcm24) +sf-format-pcm-24+)
             ((32 :pcm32) +sf-format-pcm-32+)
             (:f32        +sf-format-float+)
             (:f64        +sf-format-double+)
             (t (error 'unsupported-format
                       :format-name eff-depth
                       :message "Bit depth must be 8/16/24/32, :PCM8/:PCM16/:PCM24/:PCM32, :F32, or :F64."))))
         (code (logior major sub)))
    (unless (%sf-format-check-p code)
      (error 'unsupported-format
             :format-name (list container eff-depth)
             :message "libsndfile rejected this container/bit-depth combination."))
    (values code eff-depth)))

(defun %depth->pcm-bits (eff-depth)
  (case eff-depth
    ((8 :pcm8) 8)
    ((16 :pcm16) 16)
    ((24 :pcm24) 24)
    (t nil)))

;;; Reading metadata & cues

(defun %read-file-metadata (handle)
  (let ((meta '()))
    (dolist (pair +sf-string-tags+)
      (let ((val (%sf-get-string handle (cdr pair))))
        (when (and val (plusp (length val)))
          (setf (getf meta (car pair)) val))))
    ;; Read cue markers if present
    (cffi:with-foreign-object (count-ptr :uint32)
      (setf (cffi:mem-ref count-ptr :uint32) 0)
      (when (and (not (zerop (%sf-command handle +sfc-get-cue-count+ count-ptr 4)))
                 (plusp (cffi:mem-ref count-ptr :uint32)))
        (cffi:with-foreign-object (cues '(:struct sf-cues-small))
          (let ((sz (cffi:foreign-type-size '(:struct sf-cues-small))))
            (when (not (zerop (%sf-command handle +sfc-get-cue+ cues sz)))
              (let* ((n (min 100 (cffi:foreign-slot-value cues '(:struct sf-cues-small) 'cue-count)))
                     (pts-ptr (cffi:foreign-slot-pointer cues '(:struct sf-cues-small) 'cue-points))
                     (markers '()))
                (dotimes (i n)
                  (let* ((pt (cffi:mem-aptr pts-ptr '(:struct sf-cue-point) i))
                         (pos (cffi:foreign-slot-value pt '(:struct sf-cue-point) 'sample-offset))
                         (name-ptr (cffi:foreign-slot-pointer pt '(:struct sf-cue-point) 'name))
                         (name (cffi:foreign-string-to-lisp name-ptr :max-chars 256)))
                    (push (list :position pos :name name) markers)))
                (when markers
                  (setf (getf meta :markers) (nreverse markers)))))))))
    meta))

(defun sound-file-info (path)
  "Inspects the header of audio file PATH via libsndfile without decoding its
audio samples. Returns a property list with :FRAMES, :SAMPLE-RATE, :CHANNELS,
:CONTAINER, :SUBTYPE, :SEEKABLE-P, and :METADATA.

Examples:
(let* ((tmp (merge-pathnames \"nami-sound-doc-info.wav\" (uiop:temporary-directory)))
       (s (make-sound-from-arrays #(0.0 0.5 -0.5 0.0) :sample-rate 48000)))
  (unwind-protect
       (progn
         (write-sound s tmp :bit-depth :f32)
         (getf (sound-file-info tmp) :frames))
    (when (probe-file tmp) (delete-file tmp))))
=> 4"
  (load-sndfile-library)
  (let ((native (uiop:native-namestring (merge-pathnames path))))
    (cffi:with-foreign-object (info '(:struct sf-info))
      (setf (cffi:foreign-slot-value info '(:struct sf-info) 'frames) 0
            (cffi:foreign-slot-value info '(:struct sf-info) 'samplerate) 0
            (cffi:foreign-slot-value info '(:struct sf-info) 'channels) 0
            (cffi:foreign-slot-value info '(:struct sf-info) 'format) 0
            (cffi:foreign-slot-value info '(:struct sf-info) 'sections) 0
            (cffi:foreign-slot-value info '(:struct sf-info) 'seekable) 0)
      (let ((handle (%sf-open native +sfm-read+ info)))
        (when (cffi:null-pointer-p handle)
          (error 'sound-io-error :path native :message (%sf-strerror handle)))
        (unwind-protect
             (let ((fmt (cffi:foreign-slot-value info '(:struct sf-info) 'format)))
               (list :frames (cffi:foreign-slot-value info '(:struct sf-info) 'frames)
                     :sample-rate (cffi:foreign-slot-value info '(:struct sf-info) 'samplerate)
                     :channels (cffi:foreign-slot-value info '(:struct sf-info) 'channels)
                     :container (%major-format->keyword fmt)
                     :subtype (%subtype->keyword fmt)
                     :seekable-p (not (zerop (cffi:foreign-slot-value info '(:struct sf-info) 'seekable)))
                     :metadata (%read-file-metadata handle)))
          (%sf-close handle))))))

;;; Lazy file reader

(defun %read-file-range (native nch start end)
  "Opens NATIVE, seeks to START, reads (- END START) frames, and returns a
vector of NCH double-float arrays."
  (let ((n (- end start)))
    (when (zerop n)
      (return-from %read-file-range (allocate-f64-channels nch 0)))
    (cffi:with-foreign-object (info '(:struct sf-info))
      (setf (cffi:foreign-slot-value info '(:struct sf-info) 'frames) 0
            (cffi:foreign-slot-value info '(:struct sf-info) 'samplerate) 0
            (cffi:foreign-slot-value info '(:struct sf-info) 'channels) 0
            (cffi:foreign-slot-value info '(:struct sf-info) 'format) 0
            (cffi:foreign-slot-value info '(:struct sf-info) 'sections) 0
            (cffi:foreign-slot-value info '(:struct sf-info) 'seekable) 0)
      (let ((handle (%sf-open native +sfm-read+ info)))
        (when (cffi:null-pointer-p handle)
          (error 'sound-io-error :path native :message (%sf-strerror handle)))
        (unwind-protect
             (progn
               (when (> start 0)
                 (let ((pos (%sf-seek handle start +sf-seek-set+)))
                   (when (< pos 0)
                     (error 'sound-io-error :path native
                                            :message (format nil "Seek to frame ~D failed: ~A"
                                                             start (%sf-strerror handle))))))
               (let ((out (allocate-f64-channels nch n)))
                 (cffi:with-foreign-object (buf :double (* n nch))
                   (let ((got (%sf-readf-double handle buf n)))
                     (when (< got 0)
                       (error 'sound-io-error :path native :message (%sf-strerror handle)))
                     (dotimes (i got)
                       (let ((base (* i nch)))
                         (dotimes (c nch)
                           (setf (aref (aref out c) i)
                                 (cffi:mem-aref buf :double (+ base c))))))))
                 out))
          (%sf-close handle))))))

(defun read-sound (path &key (format :f32))
  "Opens audio file PATH (WAV, BWF, RF64, AIFF, FLAC, Ogg, or MP3) and returns
a lazy root SOUND. Audio samples are not loaded into memory until pulled;
requests seek and read only the needed chunks through libsndfile.

Examples:
(let* ((tmp (merge-pathnames \"nami-sound-doc-read.wav\" (uiop:temporary-directory)))
       (s (make-sound-from-arrays #(0.0 0.5 -0.5 0.0) :sample-rate 48000 :format :f64)))
  (unwind-protect
       (progn
         (write-sound s tmp :bit-depth :f64)
         (sound-frames (read-sound tmp :format :f64)))
    (when (probe-file tmp) (delete-file tmp))))
=> 4"
  (unless (member format '(:f32 :f64))
    (error 'sound-error :message (format nil "Storage format must be :F32 or :F64, got ~S." format)))
  (let* ((native (uiop:native-namestring (merge-pathnames path)))
         (info (sound-file-info native))
         (frames (getf info :frames))
         (sr (getf info :sample-rate))
         (nch (getf info :channels))
         (meta (list* :container (getf info :container)
                      :subtype (getf info :subtype)
                      :source-path native
                      (getf info :metadata)))
         (reader-lock (bt2:make-lock :name "sound file reader"))
         (reader-fn (lambda (start end)
                      (bt2:with-lock-held (reader-lock)
                        (%read-file-range native nch start end))))
         (s (%make-sound :frames frames
                         :rate sr
                         :channels nch
                         :format format
                         :parent nil
                         :operation (list :source :file native)
                         :metadata meta
                         :op-kind :root
                         :source (list :file reader-fn native))))
    (notify-change :created s :detail (list :source :file native))
    s))

;;; Wire DEFSOUND's default file loader to READ-SOUND
(setf *%default-file-loader* #'read-sound)

;;; Writing audio files with mandatory TPDF dither on PCM bit-depth reduction

(defun write-sound (sound path &key format bit-depth (dither :tpdf) (seed 20261220)
                                 metadata (report-clipping t))
  "Writes SOUND to PATH (WAV, BWF, RF64, AIFF, or FLAC) via libsndfile and
returns PATH. FORMAT defaults from PATH's extension; BIT-DEPTH defaults to
:F32 for WAV/RF64 and :PCM24 for FLAC/BWF/AIFF. Any PCM bit-depth reduction
applies TPDF dither by default (DITHER :TPDF; pass :NONE to disable). Signals
CLIPPING-WARNING if any sample exceeds [-1.0, 1.0] when REPORT-CLIPPING is true.

Examples:
(let* ((tmp (merge-pathnames \"nami-sound-doc-write.wav\" (uiop:temporary-directory)))
       (s (make-sound-from-arrays #(0.0 0.25 -0.25) :sample-rate 48000)))
  (unwind-protect
       (progn
         (write-sound s tmp :bit-depth :pcm16)
         (and (probe-file tmp) t))
    (when (probe-file tmp) (delete-file tmp))))
=> T"
  (check-type sound sound)
  (load-sndfile-library)
  (let* ((native (uiop:native-namestring (merge-pathnames path)))
         (container (%infer-container-format native format))
         (sr (sound-rate sound))
         (nch (sound-channels sound))
         (total (sound-frames sound)))
    (multiple-value-bind (sf-fmt eff-depth) (%write-format-code container bit-depth)
      (let ((pcm-bits (%depth->pcm-bits eff-depth))
            (merged-meta (append metadata (sound-metadata sound)))
            (clip-count 0)
            (clip-peak 0.0d0))
        (ensure-directories-exist (pathname native))
        (cffi:with-foreign-object (info '(:struct sf-info))
          (setf (cffi:foreign-slot-value info '(:struct sf-info) 'frames) 0
                (cffi:foreign-slot-value info '(:struct sf-info) 'samplerate) sr
                (cffi:foreign-slot-value info '(:struct sf-info) 'channels) nch
                (cffi:foreign-slot-value info '(:struct sf-info) 'format) sf-fmt
                (cffi:foreign-slot-value info '(:struct sf-info) 'sections) 0
                (cffi:foreign-slot-value info '(:struct sf-info) 'seekable) 0)
          (let ((handle (%sf-open native +sfm-write+ info)))
            (when (cffi:null-pointer-p handle)
              (error 'sound-io-error :path native :message (%sf-strerror handle)))
            (unwind-protect
                 (progn
                   ;; Write string metadata before audio frames
                   (dolist (pair +sf-string-tags+)
                     (let ((val (getf merged-meta (car pair))))
                       (when (and val (stringp val) (plusp (length val)))
                         (%sf-set-string handle (cdr pair) val))))
                   ;; Stream chunk by chunk
                   (let ((csize (max 1 *chunk-frames*)))
                     (loop for start from 0 below total by csize
                           do (let* ((end (min total (+ start csize)))
                                     (n (- end start))
                                     (ch-vec (pull-frames sound start end)))
                                ;; Check clipping
                                (dotimes (c nch)
                                  (let ((v (aref ch-vec c)))
                                    (declare (type (simple-array double-float (*)) v))
                                    (dotimes (i n)
                                      (let ((a (abs (aref v i))))
                                        (when (> a 1.0d0)
                                          (incf clip-count)
                                          (when (> a clip-peak) (setf clip-peak a)))))))
                                ;; Apply TPDF dither on PCM bit-depth reduction
                                (when (and pcm-bits (eq dither :tpdf))
                                  (dotimes (c nch)
                                    (setf (aref ch-vec c)
                                          (%apply-tpdf-channel (aref ch-vec c) pcm-bits c start seed))))
                                ;; Interleave and write
                                (cffi:with-foreign-object (buf :double (* n nch))
                                  (dotimes (i n)
                                    (let ((base (* i nch)))
                                      (dotimes (c nch)
                                        (let ((x (aref (aref ch-vec c) i)))
                                          (when pcm-bits
                                            (setf x (max -1.0d0 (min 1.0d0 x))))
                                          (setf (cffi:mem-aref buf :double (+ base c)) x)))))
                                  (let ((written (%sf-writef-double handle buf n)))
                                    (unless (= written n)
                                      (error 'sound-io-error
                                             :path native
                                             :message (format nil "Short write (~D/~D frames): ~A"
                                                              written n (%sf-strerror handle))))))))))
              (%sf-close handle))))
        (when (and report-clipping (plusp clip-count))
          (warn 'clipping-warning :count clip-count :peak clip-peak))
        path))))
