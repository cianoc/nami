(in-package #:nami-sound)

;;;; Audio file I/O via libsndfile (CFFI).
;;;; - Read/write WAV, BWF (with bext chunk), RF64, AIFF, FLAC; read Ogg and MP3.
;;;; - Cue markers (regions & marks) and smpl instrument loops read/written.
;;;; - Integer PCM (:PCM16, :PCM24, :PCM32) disables libsndfile's double
;;;;   normalisation (SFC_SET_NORM_DOUBLE = SF_FALSE) and writes/reads exact
;;;;   signed integer code values, so TPDF dither is never re-quantised.
;;;; - Large files are read lazily on demand via sf_seek + sf_readf_double,
;;;;   verifying mtime and file size on each read.

;;; libsndfile string & command constants (from sndfile.h)
(defconstant +sf-str-title+       #x01)
(defconstant +sf-str-copyright+   #x02)
(defconstant +sf-str-software+    #x03)
(defconstant +sf-str-artist+      #x04)
(defconstant +sf-str-comment+     #x05)
(defconstant +sf-str-date+        #x06)
(defconstant +sf-str-album+       #x07)

(defconstant +sf-seek-set+ 0)
(defconstant +sf-false+ 0)
(defconstant +sf-true+  1)

(defconstant +sfc-set-norm-double+    #x1012)
(defconstant +sfc-get-cue-count+      #x10CD)
(defconstant +sfc-get-cue+            #x10CE)
(defconstant +sfc-set-cue+            #x10CF)
(defconstant +sfc-get-instrument+     #x10D0)
(defconstant +sfc-set-instrument+     #x10D1)
(defconstant +sfc-get-broadcast-info+ #x10F0)
(defconstant +sfc-set-broadcast-info+ #x10F1)

(defconstant +sf-loop-none+        800)
(defconstant +sf-loop-forward+     801)
(defconstant +sf-loop-backward+    802)
(defconstant +sf-loop-alternating+ 803)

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

(cffi:defcstruct sf-instrument-loop
  (mode :int)
  (start :uint32)
  (end :uint32)
  (count :uint32))

(cffi:defcstruct sf-instrument
  (gain :int)
  (basenote :char)
  (detune :char)
  (velocity-lo :char)
  (velocity-hi :char)
  (key-lo :char)
  (key-hi :char)
  (loop-count :int)
  (loops (:struct sf-instrument-loop) :count 16))

(cffi:defcstruct sf-broadcast-info
  (description :char :count 256)
  (originator :char :count 32)
  (originator-reference :char :count 32)
  (origination-date :char :count 10)
  (origination-time :char :count 8)
  (time-reference-low :uint32)
  (time-reference-high :uint32)
  (version :short)
  (umid :char :count 64)
  (loudness-value :int16)
  (loudness-range :int16)
  (max-true-peak-level :int16)
  (max-momentary-loudness :int16)
  (max-shortterm-loudness :int16)
  (reserved :char :count 180)
  (coding-history-size :uint32)
  (coding-history :char :count 256))

(cffi:defcstruct sf-chunk-info
  (id :char :count 64)
  (id-size :uint)
  (datalen :uint)
  (data :pointer))

(defparameter +sf-string-tags+
  `((:title . ,+sf-str-title+)
    (:copyright . ,+sf-str-copyright+)
    (:software . ,+sf-str-software+)
    (:artist . ,+sf-str-artist+)
    (:comment . ,+sf-str-comment+)
    (:date . ,+sf-str-date+)
    (:album . ,+sf-str-album+)))

;;; Internal counter of frames actually decoded from disk (for lazy-seeking tests)
(defvar *file-frames-read* 0)
(defvar *file-frames-read-lock* (bt2:make-lock :name "nami-sound file-frames-read"))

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

(defun %sf-set-chunk (handle chunk-info-ptr)
  (cffi:foreign-funcall-pointer (sf-sym "sf_set_chunk") ()
                                :pointer handle :pointer chunk-info-ptr :int))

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

(defun %subtype->exact-pcm-bits (subtype)
  (case subtype
    (:pcm8  8)
    (:pcm16 16)
    (:pcm24 24)
    (:pcm32 32)
    (t nil)))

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
  "Returns the signed integer bit depth for PCM formats (8, 16, 24, 32), or NIL for float."
  (case eff-depth
    ((8 :pcm8)   8)
    ((16 :pcm16) 16)
    ((24 :pcm24) 24)
    ((32 :pcm32) 32)
    (t nil)))

(defun %unnormalised-pcm-scale (bits)
  "Exact power-of-two scale 2^(bits-1) for signed integer PCM codes (16, 24, 32)."
  (case bits
    (16 32768.0d0)
    (24 8388608.0d0)
    (32 2147483648.0d0)
    (t nil)))

;;; Foreign string & struct helpers for BWF bext, cue markers, and smpl loops

(defun %zero-foreign (ptr nbytes)
  (dotimes (i nbytes)
    (setf (cffi:mem-aref ptr :uint8 i) 0)))

(defun %write-fixed-c-string (ptr max-len str)
  (when (and str (stringp str))
    (let* ((octets (sb-ext:string-to-octets str :external-format :utf-8))
           (n (min max-len (length octets))))
      (dotimes (i n)
        (setf (cffi:mem-aref ptr :uint8 i) (aref octets i))))))

(defun %read-fixed-c-string (ptr max-len)
  (let ((len 0))
    (loop while (and (< len max-len) (not (zerop (cffi:mem-aref ptr :uint8 len))))
          do (incf len))
    (if (zerop len)
        ""
        (cffi:foreign-string-to-lisp ptr :count len :encoding :utf-8))))

(defun %loop-mode->keyword (code)
  (cond
    ((= code +sf-loop-forward+) :forward)
    ((= code +sf-loop-backward+) :backward)
    ((= code +sf-loop-alternating+) :alternating)
    (t :none)))

(defun %keyword->loop-mode (kw)
  (case kw
    (:forward +sf-loop-forward+)
    (:backward +sf-loop-backward+)
    (:alternating +sf-loop-alternating+)
    (t +sf-loop-none+)))

(defun %parse-cue-region-name (name)
  "If NAME has the format \"region:<rname>:<end>\", returns (VALUES RNAME END-INT), else NIL."
  (when (and (stringp name) (>= (length name) 9) (string= "region:" name :end2 7))
    (let ((last-colon (position #\: name :from-end t)))
      (when (and last-colon (> last-colon 7))
        (let ((rname (subseq name 7 last-colon))
              (end-val (ignore-errors (parse-integer name :start (1+ last-colon)))))
          (when (and (plusp (length rname)) (integerp end-val) (>= end-val 0))
            (values rname end-val)))))))

(defun %read-file-metadata (handle)
  "Reads string tags, BWF broadcast info (bext), cue markers, and smpl loops from HANDLE."
  (let ((meta '()))
    ;; 1. String tags
    (dolist (pair +sf-string-tags+)
      (let ((val (%sf-get-string handle (cdr pair))))
        (when (and val (plusp (length val)))
          (setf (getf meta (car pair)) val))))
    ;; 2. BWF broadcast info (bext)
    (cffi:with-foreign-object (bext '(:struct sf-broadcast-info))
      (let ((sz (cffi:foreign-type-size '(:struct sf-broadcast-info))))
        (%zero-foreign bext sz)
        (when (not (zerop (%sf-command handle +sfc-get-broadcast-info+ bext sz)))
          (let* ((lo (cffi:foreign-slot-value bext '(:struct sf-broadcast-info) 'time-reference-low))
                 (hi (cffi:foreign-slot-value bext '(:struct sf-broadcast-info) 'time-reference-high))
                 (ch-sz (min 256 (cffi:foreign-slot-value bext '(:struct sf-broadcast-info) 'coding-history-size)))
                 (bwf (list :description (%read-fixed-c-string (cffi:foreign-slot-pointer bext '(:struct sf-broadcast-info) 'description) 256)
                            :originator (%read-fixed-c-string (cffi:foreign-slot-pointer bext '(:struct sf-broadcast-info) 'originator) 32)
                            :originator-reference (%read-fixed-c-string (cffi:foreign-slot-pointer bext '(:struct sf-broadcast-info) 'originator-reference) 32)
                            :origination-date (%read-fixed-c-string (cffi:foreign-slot-pointer bext '(:struct sf-broadcast-info) 'origination-date) 10)
                            :origination-time (%read-fixed-c-string (cffi:foreign-slot-pointer bext '(:struct sf-broadcast-info) 'origination-time) 8)
                            :time-reference (logior lo (ash hi 32))
                            :version (cffi:foreign-slot-value bext '(:struct sf-broadcast-info) 'version)
                            :coding-history (%read-fixed-c-string (cffi:foreign-slot-pointer bext '(:struct sf-broadcast-info) 'coding-history) ch-sz))))
            (setf (getf meta :bwf) bwf)))))
    ;; 3. Cue markers
    (cffi:with-foreign-object (count-ptr :uint32)
      (setf (cffi:mem-ref count-ptr :uint32) 0)
      (when (and (not (zerop (%sf-command handle +sfc-get-cue-count+ count-ptr 4)))
                 (plusp (cffi:mem-ref count-ptr :uint32)))
        (cffi:with-foreign-object (cues '(:struct sf-cues-small))
          (let ((sz (cffi:foreign-type-size '(:struct sf-cues-small))))
            (%zero-foreign cues sz)
            (when (not (zerop (%sf-command handle +sfc-get-cue+ cues sz)))
              (let* ((n (min 100 (cffi:foreign-slot-value cues '(:struct sf-cues-small) 'cue-count)))
                     (pts-ptr (cffi:foreign-slot-pointer cues '(:struct sf-cues-small) 'cue-points))
                     (markers '()))
                (dotimes (i n)
                  (let* ((pt (cffi:mem-aptr pts-ptr '(:struct sf-cue-point) i))
                         (pos (cffi:foreign-slot-value pt '(:struct sf-cue-point) 'sample-offset))
                         (name-ptr (cffi:foreign-slot-pointer pt '(:struct sf-cue-point) 'name))
                         (name (%read-fixed-c-string name-ptr 256)))
                    (push (list :position pos :name name) markers)))
                (when markers
                  (setf (getf meta :markers) (nreverse markers)))))))))
    ;; 4. smpl instrument loops
    (cffi:with-foreign-object (inst '(:struct sf-instrument))
      (let ((sz (cffi:foreign-type-size '(:struct sf-instrument))))
        (%zero-foreign inst sz)
        (when (not (zerop (%sf-command handle +sfc-get-instrument+ inst sz)))
          (let ((lc (min 16 (cffi:foreign-slot-value inst '(:struct sf-instrument) 'loop-count))))
            (when (plusp lc)
              (let ((loops-ptr (cffi:foreign-slot-pointer inst '(:struct sf-instrument) 'loops))
                    (loops '()))
                (dotimes (i lc)
                  (let ((lp (cffi:mem-aptr loops-ptr '(:struct sf-instrument-loop) i)))
                    (push (list :mode (%loop-mode->keyword (cffi:foreign-slot-value lp '(:struct sf-instrument-loop) 'mode))
                                :start (cffi:foreign-slot-value lp '(:struct sf-instrument-loop) 'start)
                                :end (cffi:foreign-slot-value lp '(:struct sf-instrument-loop) 'end)
                                :count (cffi:foreign-slot-value lp '(:struct sf-instrument-loop) 'count))
                          loops)))
                (setf (getf meta :loops) (nreverse loops))))))))
    meta))

(defun %write-bext-info (handle bwf-plist)
  (cffi:with-foreign-object (bext '(:struct sf-broadcast-info))
    (let ((sz (cffi:foreign-type-size '(:struct sf-broadcast-info))))
      (%zero-foreign bext sz)
      (%write-fixed-c-string (cffi:foreign-slot-pointer bext '(:struct sf-broadcast-info) 'description)
                             256 (or (getf bwf-plist :description) ""))
      (%write-fixed-c-string (cffi:foreign-slot-pointer bext '(:struct sf-broadcast-info) 'originator)
                             32 (or (getf bwf-plist :originator) "nami-sound"))
      (%write-fixed-c-string (cffi:foreign-slot-pointer bext '(:struct sf-broadcast-info) 'originator-reference)
                             32 (or (getf bwf-plist :originator-reference) ""))
      (%write-fixed-c-string (cffi:foreign-slot-pointer bext '(:struct sf-broadcast-info) 'origination-date)
                             10 (or (getf bwf-plist :origination-date) "2026-01-01"))
      (%write-fixed-c-string (cffi:foreign-slot-pointer bext '(:struct sf-broadcast-info) 'origination-time)
                             8 (or (getf bwf-plist :origination-time) "00:00:00"))
      (let ((tref (or (getf bwf-plist :time-reference) 0)))
        (setf (cffi:foreign-slot-value bext '(:struct sf-broadcast-info) 'time-reference-low)
              (logand tref #xFFFFFFFF)
              (cffi:foreign-slot-value bext '(:struct sf-broadcast-info) 'time-reference-high)
              (logand (ash tref -32) #xFFFFFFFF)))
      (setf (cffi:foreign-slot-value bext '(:struct sf-broadcast-info) 'version)
            (or (getf bwf-plist :version) 1))
      (let ((hist (or (getf bwf-plist :coding-history) "")))
        (%write-fixed-c-string (cffi:foreign-slot-pointer bext '(:struct sf-broadcast-info) 'coding-history)
                               255 hist)
        (setf (cffi:foreign-slot-value bext '(:struct sf-broadcast-info) 'coding-history-size)
              (min 255 (length (sb-ext:string-to-octets hist :external-format :utf-8)))))
      (%sf-command handle +sfc-set-broadcast-info+ bext sz))))

(defun %build-adtl-labl-bytes (entries)
  "Builds the payload of a RIFF LIST/adtl chunk containing labl subchunks for
ENTRIES (list of (pos . name) pairs, 1-indexed). Each labl payload is padded
to a 4-byte boundary so the enclosing LIST chunk has a 4-byte-aligned datalen
as required by libsndfile's sf_set_chunk."
  (let ((bytes (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (flet ((push-u8 (b) (vector-push-extend (logand b #xFF) bytes))
           (push-u32-le (v)
             (vector-push-extend (logand v #xFF) bytes)
             (vector-push-extend (logand (ash v -8) #xFF) bytes)
             (vector-push-extend (logand (ash v -16) #xFF) bytes)
             (vector-push-extend (logand (ash v -24) #xFF) bytes))
           (push-ascii (s)
             (loop for ch across s do (vector-push-extend (char-code ch) bytes))))
      (push-ascii "adtl")
      (loop for (nil . name) in entries
            for i from 1
            do (when (and (stringp name) (plusp (length name)))
                 (let* ((octets (sb-ext:string-to-octets name :external-format :utf-8))
                        (raw-len (+ 4 (length octets) 1)) ; indx(4) + utf8 + NUL
                        (padded-len (* 4 (ceiling raw-len 4)))
                        (pad-nuls (- padded-len (+ 4 (length octets)))))
                   (push-ascii "labl")
                   (push-u32-le padded-len)
                   (push-u32-le i)
                   (loop for b across octets do (push-u8 b))
                   (dotimes (k pad-nuls) (push-u8 0))))))
    bytes))

(defun %write-cues (handle sound container)
  "Writes cue markers (marks and regions) via SFC_SET_CUE and, for WAV/BWF,
writes cue labels via sf_set_chunk (RIFF LIST/adtl/labl). Returns a foreign
pointer that must be freed with CFFI:FOREIGN-FREE after sf_close, or NIL."
  (let ((entries '()))
    (dolist (m (sound-marks sound))
      (push (cons (mark-position m) (or (mark-text m) (princ-to-string (mark-name m)))) entries))
    (dolist (r (sound-regions sound))
      (push (cons (region-start r)
                  (format nil "region:~A:~D" (region-name r) (region-end r)))
            entries))
    (when entries
      (setf entries (nreverse entries))
      (when (> (length entries) 100)
        (setf entries (subseq entries 0 100)))
      (cffi:with-foreign-object (cues '(:struct sf-cues-small))
        (let ((sz (cffi:foreign-type-size '(:struct sf-cues-small)))
              (pts-ptr (cffi:foreign-slot-pointer cues '(:struct sf-cues-small) 'cue-points)))
          (%zero-foreign cues sz)
          (setf (cffi:foreign-slot-value cues '(:struct sf-cues-small) 'cue-count) (length entries))
          (loop for (pos . name) in entries
                for i from 0
                do (let ((pt (cffi:mem-aptr pts-ptr '(:struct sf-cue-point) i)))
                     (setf (cffi:foreign-slot-value pt '(:struct sf-cue-point) 'indx) (1+ i)
                           (cffi:foreign-slot-value pt '(:struct sf-cue-point) 'position) pos
                           (cffi:foreign-slot-value pt '(:struct sf-cue-point) 'fcc-chunk) #x61746164
                           (cffi:foreign-slot-value pt '(:struct sf-cue-point) 'chunk-start) 0
                           (cffi:foreign-slot-value pt '(:struct sf-cue-point) 'block-start) 0
                           (cffi:foreign-slot-value pt '(:struct sf-cue-point) 'sample-offset) pos)
                     (%write-fixed-c-string (cffi:foreign-slot-pointer pt '(:struct sf-cue-point) 'name)
                                            255 name)))
          (%sf-command handle +sfc-set-cue+ cues sz)))
      ;; For WAV/BWF, libsndfile's SFC_SET_CUE writes the RIFF 'cue ' chunk but
      ;; omits cue names; attach a standard RIFF LIST/adtl/labl chunk so names
      ;; and region bounds round-trip through libsndfile's SFC_GET_CUE.
      (when (member container '(:wav :bwf))
        (let* ((payload (%build-adtl-labl-bytes entries))
               (nbytes (length payload)))
          (when (> nbytes 4)
            (let ((data-ptr (cffi:foreign-alloc :uint8 :count nbytes)))
              (dotimes (i nbytes)
                (setf (cffi:mem-aref data-ptr :uint8 i) (aref payload i)))
              (cffi:with-foreign-object (ci '(:struct sf-chunk-info))
                (%zero-foreign ci (cffi:foreign-type-size '(:struct sf-chunk-info)))
                (%write-fixed-c-string (cffi:foreign-slot-pointer ci '(:struct sf-chunk-info) 'id) 4 "LIST")
                (setf (cffi:foreign-slot-value ci '(:struct sf-chunk-info) 'id-size) 4
                      (cffi:foreign-slot-value ci '(:struct sf-chunk-info) 'datalen) nbytes
                      (cffi:foreign-slot-value ci '(:struct sf-chunk-info) 'data) data-ptr)
                (%sf-set-chunk handle ci))
              data-ptr)))))))

(defun %write-instrument-loops (handle loops)
  (when loops
    (let ((n (min 16 (length loops))))
      (cffi:with-foreign-object (inst '(:struct sf-instrument))
        (let ((sz (cffi:foreign-type-size '(:struct sf-instrument)))
              (loops-ptr (cffi:foreign-slot-pointer inst '(:struct sf-instrument) 'loops)))
          (%zero-foreign inst sz)
          (setf (cffi:foreign-slot-value inst '(:struct sf-instrument) 'basenote) 60
                (cffi:foreign-slot-value inst '(:struct sf-instrument) 'velocity-lo) 0
                (cffi:foreign-slot-value inst '(:struct sf-instrument) 'velocity-hi) 127
                (cffi:foreign-slot-value inst '(:struct sf-instrument) 'key-lo) 0
                (cffi:foreign-slot-value inst '(:struct sf-instrument) 'key-hi) 127
                (cffi:foreign-slot-value inst '(:struct sf-instrument) 'loop-count) n)
          (loop for lp-spec in (subseq loops 0 n)
                for i from 0
                do (let ((lp (cffi:mem-aptr loops-ptr '(:struct sf-instrument-loop) i)))
                     (setf (cffi:foreign-slot-value lp '(:struct sf-instrument-loop) 'mode)
                           (%keyword->loop-mode (or (getf lp-spec :mode) :forward))
                           (cffi:foreign-slot-value lp '(:struct sf-instrument-loop) 'start)
                           (or (getf lp-spec :start) 0)
                           (cffi:foreign-slot-value lp '(:struct sf-instrument-loop) 'end)
                           (or (getf lp-spec :end) 0)
                           (cffi:foreign-slot-value lp '(:struct sf-instrument-loop) 'count)
                           (or (getf lp-spec :count) 0))))
          (%sf-command handle +sfc-set-instrument+ inst sz))))))

;;; File stat helper (mtime + byte size)

(defun %file-stat (native)
  (unless (probe-file native)
    (error 'sound-io-error :path native :message "Audio file no longer exists on disk."))
  (let ((mtime (file-write-date native))
        (size (with-open-file (s native :element-type '(unsigned-byte 8))
                (file-length s))))
    (values mtime size)))

(defun read-file-info (path)
  "Inspects the header of audio file PATH via libsndfile without decoding its
audio samples. Returns a property list with :FRAMES, :SAMPLE-RATE, :CHANNELS,
:CONTAINER (:WAV, :BWF, :RF64, :AIFF, :FLAC, :OGG, :MP3), :SUBTYPE,
:SEEKABLE-P, and :METADATA (including :BWF, :MARKERS, and :LOOPS when present).

Examples:
(let* ((tmp (merge-pathnames \"nami-sound-doc-info.wav\" (uiop:temporary-directory)))
       (s (make-sound-from-arrays #(0.0 0.5 -0.5 0.0) :sample-rate 48000)))
  (unwind-protect
       (progn
         (write-sound s tmp :bit-depth :f32)
         (getf (read-file-info tmp) :frames))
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
             (let* ((fmt (cffi:foreign-slot-value info '(:struct sf-info) 'format))
                    (meta (%read-file-metadata handle))
                    (raw-container (%major-format->keyword fmt))
                    (container (if (and (eq raw-container :wav) (getf meta :bwf))
                                   :bwf
                                   raw-container)))
               (list :frames (cffi:foreign-slot-value info '(:struct sf-info) 'frames)
                     :sample-rate (cffi:foreign-slot-value info '(:struct sf-info) 'samplerate)
                     :channels (cffi:foreign-slot-value info '(:struct sf-info) 'channels)
                     :container container
                     :subtype (%subtype->keyword fmt)
                     :seekable-p (not (zerop (cffi:foreign-slot-value info '(:struct sf-info) 'seekable)))
                     :metadata meta))
          (%sf-close handle))))))

;;; Lazy file reader with mtime/size check & exact integer PCM decoding

(defun %read-file-range (native nch start end exact-bits expected-mtime expected-size)
  "Opens NATIVE, verifies mtime and byte size match the values recorded at
READ-SOUND time, seeks to START, reads (- END START) frames, and returns a
vector of NCH double-float arrays. Uses SFC_SET_NORM_DOUBLE = SF_FALSE for
16/24/32-bit PCM so integer codes decode without scaling error."
  (let ((n (- end start)))
    (when (zerop n)
      (return-from %read-file-range (allocate-f64-channels nch 0)))
    (multiple-value-bind (cur-mtime cur-size) (%file-stat native)
      (unless (and (eql cur-mtime expected-mtime) (eql cur-size expected-size))
        (restart-case
            (error 'sound-io-error
                   :path native
                   :message (format nil "File changed on disk since READ-SOUND (mtime ~S->~S, size ~S->~S)."
                                    expected-mtime cur-mtime expected-size cur-size))
          (continue ()
            :report "Read from the modified file anyway."))))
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
             (let ((pcm-scale (%unnormalised-pcm-scale exact-bits)))
               (when pcm-scale
                 (%sf-command handle +sfc-set-norm-double+ (cffi:null-pointer) +sf-false+))
               (when (> start 0)
                 (let ((pos (%sf-seek handle start +sf-seek-set+)))
                   (when (< pos 0)
                     (error 'sound-io-error :path native
                                            :message (format nil "Seek to frame ~D failed: ~A"
                                                             start (%sf-strerror handle))))))
               (let ((out (allocate-f64-channels nch n))
                     (inv-scale (if pcm-scale (/ 1.0d0 pcm-scale) 1.0d0)))
                 (cffi:with-foreign-object (buf :double (* n nch))
                   (let ((got (%sf-readf-double handle buf n)))
                     (when (< got 0)
                       (error 'sound-io-error :path native :message (%sf-strerror handle)))
                     (bt2:with-lock-held (*file-frames-read-lock*)
                       (incf *file-frames-read* got))
                     (dotimes (i got)
                       (let ((base (* i nch)))
                         (dotimes (c nch)
                           (setf (aref (aref out c) i)
                                 (* (cffi:mem-aref buf :double (+ base c)) inv-scale)))))))
                 out))
          (%sf-close handle))))))

(defun %annotations-from-file-markers (markers total-frames)
  "Parses cue MARKERS into (VALUES REGIONS MARKS)."
  (let ((regs '())
        (marks '()))
    (loop for idx from 0
          for entry in markers
          for pos = (getf entry :position)
          for raw-name = (getf entry :name)
          when (and (integerp pos) (<= 0 pos total-frames))
            do (multiple-value-bind (rname rend) (%parse-cue-region-name raw-name)
                 (if (and rname (<= pos rend total-frames))
                     (push (make-region rname pos rend) regs)
                     (let ((mname (if (and raw-name (plusp (length raw-name)))
                                      raw-name
                                      (format nil "marker-~D" idx))))
                       (push (make-mark mname pos :text mname) marks)))))
    (values (nreverse regs) (nreverse marks))))

(defun read-sound (path &key (format :f32))
  "Opens audio file PATH (WAV, BWF, RF64, AIFF, FLAC, Ogg, or MP3) and returns
a lazy root SOUND. Audio samples are not loaded into memory until pulled;
requests seek and read only the needed chunks through libsndfile. Records the
file's mtime and size and signals SOUND-IO-ERROR if the file changes on disk.
Imports BWF broadcast info (:BWF), smpl loops (:LOOPS), and cue markers
(as SOUND-MARKS and SOUND-REGIONS).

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
         (info (read-file-info native)))
    (multiple-value-bind (mtime size) (%file-stat native)
      (let* ((frames (getf info :frames))
             (sr (getf info :sample-rate))
             (nch (getf info :channels))
             (subtype (getf info :subtype))
             (exact-bits (%subtype->exact-pcm-bits subtype))
             (file-meta (getf info :metadata))
             (meta (list* :container (getf info :container)
                          :subtype subtype
                          :source-path native
                          file-meta))
             (reader-lock (bt2:make-lock :name "sound file reader"))
             (reader-fn (lambda (start end)
                          (bt2:with-lock-held (reader-lock)
                            (%read-file-range native nch start end exact-bits mtime size)))))
        (multiple-value-bind (file-regs file-marks)
            (%annotations-from-file-markers (getf file-meta :markers) frames)
          (let ((s (%make-sound :frames frames
                                :rate sr
                                :channels nch
                                :format format
                                :parent nil
                                :operation (list :source :file native)
                                :metadata meta
                                :regions file-regs
                                :marks file-marks
                                :exact-pcm-bits exact-bits
                                :op-kind :root
                                :source (list :file reader-fn native))))
            (notify-change :created s :detail (list :source :file native))
            s))))))

;;; Wire DEFSOUND's default file loader to READ-SOUND
(setf *%default-file-loader* #'read-sound)

;;; Writing audio files with exact PCM code values, BWF/cue/smpl, and dither rules

(defun write-sound (sound path &key format bit-depth (dither :tpdf) (seed 20261220)
                                 metadata (report-clipping t))
  "Writes SOUND to PATH (WAV, BWF, RF64, AIFF, or FLAC) via libsndfile and
returns PATH. FORMAT defaults from PATH's extension; BIT-DEPTH defaults to
:F32 for WAV/RF64 and :PCM24 for FLAC/BWF/AIFF.

DITHER must be :TPDF (default) or :NONE (checked with ECASE). On integer PCM
outputs (:PCM8, :PCM16, :PCM24, :PCM32), TPDF dither is applied automatically
unless SOUND is already known to be exact at or below the target bit depth
(e.g. a 16-bit PCM file only trimmed or remapped). Integer PCM outputs disable
libsndfile's double normalisation (SFC_SET_NORM_DOUBLE) and write exact integer
code values. Writes BWF bext chunks, cue markers (marks and regions), and smpl
loops when present. Signals CLIPPING-WARNING if any sample exceeds [-1.0, 1.0]
when REPORT-CLIPPING is true.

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
  (ecase dither (:tpdf) (:none))
  (load-sndfile-library)
  (let* ((native (uiop:native-namestring (merge-pathnames path)))
         (container (%infer-container-format native format))
         (sr (sound-rate sound))
         (nch (sound-channels sound))
         (total (sound-frames sound)))
    (multiple-value-bind (sf-fmt eff-depth) (%write-format-code container bit-depth)
      (let* ((pcm-bits (%depth->pcm-bits eff-depth))
             (pcm-scale (%unnormalised-pcm-scale pcm-bits))
             (exact-bits (sound-exact-pcm-bits sound))
             (exact-ok (and pcm-bits exact-bits (<= exact-bits pcm-bits)))
             (apply-dither (and pcm-bits (eq dither :tpdf) (not exact-ok)))
             (merged-meta (append metadata (sound-metadata sound)))
             (clip-count 0)
             (clip-peak 0.0d0)
             (seed64 (logand (if (integerp seed) seed 20261220) #xFFFFFFFFFFFFFFFF)))
        (ensure-directories-exist (pathname native))
        (cffi:with-foreign-object (info '(:struct sf-info))
          (setf (cffi:foreign-slot-value info '(:struct sf-info) 'frames) 0
                (cffi:foreign-slot-value info '(:struct sf-info) 'samplerate) sr
                (cffi:foreign-slot-value info '(:struct sf-info) 'channels) nch
                (cffi:foreign-slot-value info '(:struct sf-info) 'format) sf-fmt
                (cffi:foreign-slot-value info '(:struct sf-info) 'sections) 0
                (cffi:foreign-slot-value info '(:struct sf-info) 'seekable) 0)
          (let ((handle (%sf-open native +sfm-write+ info))
                (cue-chunk-ptr nil))
            (when (cffi:null-pointer-p handle)
              (error 'sound-io-error :path native :message (%sf-strerror handle)))
            (unwind-protect
                 (progn
                   ;; Disable libsndfile double normalisation for 16/24/32-bit PCM
                   (when pcm-scale
                     (%sf-command handle +sfc-set-norm-double+ (cffi:null-pointer) +sf-false+))
                   ;; Write string metadata before audio frames
                   (dolist (pair +sf-string-tags+)
                     (let ((val (getf merged-meta (car pair))))
                       (when (and val (stringp val) (plusp (length val)))
                         (%sf-set-string handle (cdr pair) val))))
                   ;; Write BWF bext chunk for :bwf or when :bwf metadata is present
                   (when (or (eq container :bwf) (getf merged-meta :bwf))
                     (%write-bext-info handle (getf merged-meta :bwf)))
                   ;; Write cue markers (marks and regions)
                   (setf cue-chunk-ptr (%write-cues handle sound container))
                   ;; Write smpl instrument loops when present
                   (when (getf merged-meta :loops)
                     (%write-instrument-loops handle (getf merged-meta :loops)))
                   ;; Stream chunk by chunk
                   (let ((csize (max 1 *chunk-frames*))
                         (min-code (when pcm-bits (float (- (ash 1 (1- pcm-bits))) 1.0d0)))
                         (max-code (when pcm-bits (float (1- (ash 1 (1- pcm-bits))) 1.0d0))))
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
                                ;; Interleave and write
                                (cffi:with-foreign-object (buf :double (* n nch))
                                  (cond
                                    ;; Exact integer code write for 16/24/32-bit PCM (SFC_SET_NORM_DOUBLE = SF_FALSE)
                                    (pcm-scale
                                     (dotimes (i n)
                                       (let ((base (* i nch))
                                             (fidx (+ start i)))
                                         (dotimes (c nch)
                                           (let* ((x (aref (aref ch-vec c) i))
                                                  (scaled (* x pcm-scale))
                                                  (dithered (if apply-dither
                                                                (+ scaled (%tpdf-sample seed64 c fidx))
                                                                scaled))
                                                  (code (max min-code (min max-code (float (round dithered) 1.0d0)))))
                                             (setf (cffi:mem-aref buf :double (+ base c)) code))))))
                                    ;; 8-bit PCM (uses normalised double path with TPDF)
                                    (pcm-bits
                                     (when apply-dither
                                       (dotimes (c nch)
                                         (setf (aref ch-vec c)
                                               (%apply-tpdf-channel (aref ch-vec c) pcm-bits c start seed))))
                                     (dotimes (i n)
                                       (let ((base (* i nch)))
                                         (dotimes (c nch)
                                           (let ((x (max -1.0d0 (min 1.0d0 (aref (aref ch-vec c) i)))))
                                             (setf (cffi:mem-aref buf :double (+ base c)) x))))))
                                    ;; Float/double formats (:f32, :f64)
                                    (t
                                     (dotimes (i n)
                                       (let ((base (* i nch)))
                                         (dotimes (c nch)
                                           (setf (cffi:mem-aref buf :double (+ base c))
                                                 (aref (aref ch-vec c) i)))))))
                                  (let ((written (%sf-writef-double handle buf n)))
                                    (unless (= written n)
                                      (error 'sound-io-error
                                             :path native
                                             :message (format nil "Short write (~D/~D frames): ~A"
                                                              written n (%sf-strerror handle))))))))))
              (progn
                (%sf-close handle)
                (when cue-chunk-ptr
                  (cffi:foreign-free cue-chunk-ptr))))))
        (when (and report-clipping (plusp clip-count))
          (warn 'clipping-warning :count clip-count :peak clip-peak))
        path))))
