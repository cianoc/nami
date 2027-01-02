(in-package #:nami-sound)

;;;; Audio file I/O via libsndfile (CFFI).
;;;; - Read/write WAV, BWF (with bext chunk), RF64, AIFF, FLAC; read Ogg and MP3.
;;;; - Cue markers (marks, WAV regions via cue+ltxt, labels, names/text via
;;;;   LIST/adtl labl/note) and smpl instrument loops read/written on WAV/BWF;
;;;;   non-WAV formats warn when annotations cannot be persisted.
;;;; - Integer PCM (:PCM8, :PCM16, :PCM24, :PCM32) disables libsndfile's double
;;;;   normalisation (SFC_SET_NORM_DOUBLE = SF_FALSE) and writes/reads exact
;;;;   signed integer code values, so TPDF dither is never re-quantised.
;;;; - Large files are read lazily on demand via sf_seek + sf_readf_double,
;;;;   verifying nanosecond mtime and file size on each read.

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

(defun %decode-utf8-per-byte-fallback (octets)
  "Decodes OCTETS by preserving every valid UTF-8 sequence and falling back to
Latin-1 only for individual invalid bytes."
  (let ((n (length octets))
        (out (make-string-output-stream))
        (i 0))
    (loop while (< i n)
          for b = (aref octets i)
          do (cond
               ((< b #x80)
                (write-char (code-char b) out)
                (incf i))
               ((and (<= #xC2 b #xDF) (< (+ i 1) n)
                     (= (logand (aref octets (+ i 1)) #xC0) #x80))
                (write-string (sb-ext:octets-to-string octets :start i :end (+ i 2) :external-format :utf-8) out)
                (incf i 2))
               ((and (<= #xE0 b #xEF) (< (+ i 2) n)
                     (= (logand (aref octets (+ i 1)) #xC0) #x80)
                     (= (logand (aref octets (+ i 2)) #xC0) #x80)
                     (let ((cp (logior (ash (logand b #x0F) 12)
                                       (ash (logand (aref octets (+ i 1)) #x3F) 6)
                                       (logand (aref octets (+ i 2)) #x3F))))
                       (and (>= cp #x800) (not (<= #xD800 cp #xDFFF)))))
                (write-string (sb-ext:octets-to-string octets :start i :end (+ i 3) :external-format :utf-8) out)
                (incf i 3))
               ((and (<= #xF0 b #xF4) (< (+ i 3) n)
                     (= (logand (aref octets (+ i 1)) #xC0) #x80)
                     (= (logand (aref octets (+ i 2)) #xC0) #x80)
                     (= (logand (aref octets (+ i 3)) #xC0) #x80)
                     (let ((cp (logior (ash (logand b #x07) 18)
                                       (ash (logand (aref octets (+ i 1)) #x3F) 12)
                                       (ash (logand (aref octets (+ i 2)) #x3F) 6)
                                       (logand (aref octets (+ i 3)) #x3F))))
                       (<= #x10000 cp #x10FFFF)))
                (write-string (sb-ext:octets-to-string octets :start i :end (+ i 4) :external-format :utf-8) out)
                (incf i 4))
               (t
                (write-char (code-char b) out)
                (incf i))))
    (get-output-stream-string out)))

(defun %read-c-bytes-utf8-or-latin1 (ptr &optional max-len)
  "Reads a NUL-terminated (or MAX-LEN bounded) byte string from foreign PTR,
decoding as UTF-8 and falling back to Latin-1 per invalid byte if any bytes
are not valid UTF-8."
  (let ((len 0))
    (loop while (and (or (null max-len) (< len max-len))
                     (not (zerop (cffi:mem-aref ptr :uint8 len))))
          do (incf len))
    (if (zerop len)
        ""
        (let ((octets (make-array len :element-type '(unsigned-byte 8))))
          (dotimes (i len)
            (setf (aref octets i) (cffi:mem-aref ptr :uint8 i)))
          (handler-case
              (sb-ext:octets-to-string octets :external-format :utf-8)
            (error ()
              (%decode-utf8-per-byte-fallback octets)))))))

(defun %sf-get-string (handle str-type)
  (let ((p (cffi:foreign-funcall-pointer (sf-sym "sf_get_string") ()
                                         :pointer handle :int str-type :pointer)))
    (unless (cffi:null-pointer-p p)
      (%read-c-bytes-utf8-or-latin1 p))))

(defun %sf-set-string (handle str-type str)
  (cffi:foreign-funcall-pointer (sf-sym "sf_set_string") ()
                                :pointer handle :int str-type :string str :int))

(defun %sf-set-chunk (handle chunk-info-ptr)
  (cffi:foreign-funcall-pointer (sf-sym "sf_set_chunk") ()
                                :pointer handle :pointer chunk-info-ptr :int))

(defun %sf-get-chunk-iterator (handle chunk-info-ptr)
  (cffi:foreign-funcall-pointer (sf-sym "sf_get_chunk_iterator") ()
                                :pointer handle :pointer chunk-info-ptr :pointer))

(defun %sf-next-chunk-iterator (iter)
  (cffi:foreign-funcall-pointer (sf-sym "sf_next_chunk_iterator") ()
                                :pointer iter :pointer))

(defun %sf-get-chunk-size (iter chunk-info-ptr)
  (cffi:foreign-funcall-pointer (sf-sym "sf_get_chunk_size") ()
                                :pointer iter :pointer chunk-info-ptr :int))

(defun %sf-get-chunk-data (iter chunk-info-ptr)
  (cffi:foreign-funcall-pointer (sf-sym "sf_get_chunk_data") ()
                                :pointer iter :pointer chunk-info-ptr :int))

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

(defun %native-path-string (path)
  "Converts PATH (pathname or string) to an absolute native OS path string
without parsing wildcard characters ([, *, ?). A leading ~/ is the home folder."
  (let ((s (if (pathnamep path)
               (uiop:native-namestring (merge-pathnames path))
               (string path))))
    (cond
      ((uiop:string-prefix-p "/" s) s)
      ((uiop:string-prefix-p "~/" s)
       (concatenate 'string (uiop:native-namestring (user-homedir-pathname)) (subseq s 2)))
      (t (concatenate 'string
                      (uiop:native-namestring (uiop:ensure-directory-pathname *default-pathname-defaults*))
                      s)))))

(defun %native-dirname (native)
  (let ((slash (position #\/ native :from-end t)))
    (if slash
        (subseq native 0 (1+ slash))
        "./")))

(defun %native-extension (native)
  (let* ((slash (position #\/ native :from-end t))
         (start (if slash (1+ slash) 0))
         (dot (position #\. native :from-end t :start start)))
    (if (and dot (> dot start))
        (string-downcase (subseq native (1+ dot)))
        "")))

(defun %resolve-symlink-target (native)
  "Follows symlinks starting at NATIVE and returns the resolved native path
string. If NATIVE does not exist or is not a symlink, returns NATIVE. Signals
SOUND-IO-ERROR after 40 links, which is almost certainly a loop."
  (let ((cur native))
    (dotimes (hop 40 (error 'sound-io-error :path native
                                            :message "Too many symbolic links: they may form a loop."))
      (let ((link (handler-case (sb-posix:readlink cur)
                    (sb-posix:syscall-error () nil))))
        (unless link
          (return cur))
        (setf cur (if (and (plusp (length link)) (char= (char link 0) #\/))
                      link
                      (concatenate 'string (%native-dirname cur) link)))))))

(defun %infer-container-format (path explicit-format)
  (or explicit-format
      (let ((ext (%native-extension path)))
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
             ((8 :pcm8)   (if (member container '(:wav :bwf :rf64))
                              +sf-format-pcm-u8+
                              +sf-format-pcm-s8+))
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
  "Exact power-of-two scale 2^(bits-1) for signed integer PCM codes (8, 16, 24, 32)."
  (case bits
    (8  128.0d0)
    (16 32768.0d0)
    (24 8388608.0d0)
    (32 2147483648.0d0)
    (t nil)))

;;; Foreign string & struct helpers for BWF bext, cue markers, and smpl loops

(defun %zero-foreign (ptr nbytes)
  (dotimes (i nbytes)
    (setf (cffi:mem-aref ptr :uint8 i) 0)))

(defun %write-fixed-c-string (ptr max-len str)
  "Writes STR as UTF-8 into foreign PTR, truncating cleanly at a UTF-8
character boundary so MAX-LEN bytes are never exceeded and no partial multi-byte
character is ever written."
  (when (and str (stringp str))
    (let* ((octets (sb-ext:string-to-octets str :external-format :utf-8))
           (total (length octets))
           (n (min max-len total)))
      ;; If we truncated inside a multi-byte UTF-8 sequence, back up to the
      ;; start of that character (continuation bytes match 10xxxxxx = #x80..#xBF).
      (when (< n total)
        (loop while (and (> n 0) (= (logand (aref octets n) #xC0) #x80))
              do (decf n)))
      (dotimes (i n)
        (setf (cffi:mem-aref ptr :uint8 i) (aref octets i)))
      n)))

(defun %read-fixed-c-string (ptr max-len)
  (%read-c-bytes-utf8-or-latin1 ptr max-len))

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

(defun %read-u32-le (ptr offset)
  (logior (cffi:mem-aref ptr :uint8 offset)
          (ash (cffi:mem-aref ptr :uint8 (+ offset 1)) 8)
          (ash (cffi:mem-aref ptr :uint8 (+ offset 2)) 16)
          (ash (cffi:mem-aref ptr :uint8 (+ offset 3)) 24)))

(defun %read-fourcc (ptr offset)
  (coerce (list (code-char (cffi:mem-aref ptr :uint8 offset))
                (code-char (cffi:mem-aref ptr :uint8 (+ offset 1)))
                (code-char (cffi:mem-aref ptr :uint8 (+ offset 2)))
                (code-char (cffi:mem-aref ptr :uint8 (+ offset 3))))
          'string))

(defun %read-adtl-chunks (handle)
  "Reads any RIFF LIST/adtl chunk(s) from HANDLE via sf_get_chunk_iterator and
returns (VALUES LABLS NOTES LTXTS) hash tables keyed by 1-based cue point ID."
  (let ((labls (make-hash-table :test 'eql))
        (notes (make-hash-table :test 'eql))
        (ltxts (make-hash-table :test 'eql)))
    (cffi:with-foreign-object (q '(:struct sf-chunk-info))
      (%zero-foreign q (cffi:foreign-type-size '(:struct sf-chunk-info)))
      (%write-fixed-c-string (cffi:foreign-slot-pointer q '(:struct sf-chunk-info) 'id) 4 "LIST")
      (setf (cffi:foreign-slot-value q '(:struct sf-chunk-info) 'id-size) 4)
      (let ((it (%sf-get-chunk-iterator handle q)))
        (loop while (and it (not (cffi:null-pointer-p it)))
              do (cffi:with-foreign-object (ci '(:struct sf-chunk-info))
                   (%zero-foreign ci (cffi:foreign-type-size '(:struct sf-chunk-info)))
                   (when (zerop (%sf-get-chunk-size it ci))
                     (let ((len (cffi:foreign-slot-value ci '(:struct sf-chunk-info) 'datalen)))
                       (when (>= len 4)
                         (let ((buf (cffi:foreign-alloc :uint8 :count len)))
                           (unwind-protect
                                (progn
                                  (setf (cffi:foreign-slot-value ci '(:struct sf-chunk-info) 'data) buf)
                                  (when (and (zerop (%sf-get-chunk-data it ci))
                                             (string= "adtl" (%read-fourcc buf 0)))
                                    (let ((off 4))
                                      (loop while (<= (+ off 8) len)
                                            do (let* ((sub-id (%read-fourcc buf off))
                                                      (sub-len (%read-u32-le buf (+ off 4)))
                                                      (body (+ off 8)))
                                                 (when (<= (+ body sub-len) len)
                                                   (cond
                                                     ((and (string= sub-id "labl") (>= sub-len 4))
                                                      (let ((cid (%read-u32-le buf body))
                                                            (txt (%read-fixed-c-string
                                                                  (cffi:inc-pointer buf (+ body 4))
                                                                  (- sub-len 4))))
                                                        (setf (gethash cid labls) txt)))
                                                     ((and (string= sub-id "note") (>= sub-len 4))
                                                      (let ((cid (%read-u32-le buf body))
                                                            (txt (%read-fixed-c-string
                                                                  (cffi:inc-pointer buf (+ body 4))
                                                                  (- sub-len 4))))
                                                        (setf (gethash cid notes) txt)))
                                                     ((and (string= sub-id "ltxt") (>= sub-len 12))
                                                      (let ((cid (%read-u32-le buf body))
                                                            (slen (%read-u32-le buf (+ body 4)))
                                                            (purpose (%read-fourcc buf (+ body 8))))
                                                        (setf (gethash cid ltxts) (cons purpose slen))))))
                                                 (setf off (+ body sub-len (if (oddp sub-len) 1 0))))))))
                             (cffi:foreign-free buf)))))))
                 (setf it (%sf-next-chunk-iterator it)))))
    (values labls notes ltxts)))

(defun %read-file-metadata (handle)
  "Reads string tags, BWF broadcast info (bext), cue markers (with LIST/adtl
labl/note/ltxt), and smpl loops from HANDLE."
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
    ;; 3. Cue markers + RIFF LIST/adtl (labl, note, ltxt)
    (cffi:with-foreign-object (count-ptr :uint32)
      (setf (cffi:mem-ref count-ptr :uint32) 0)
      (when (and (not (zerop (%sf-command handle +sfc-get-cue-count+ count-ptr 4)))
                 (plusp (cffi:mem-ref count-ptr :uint32)))
        (let ((total-cues (cffi:mem-ref count-ptr :uint32)))
          (when (> total-cues 100)
            (warn "File contains ~D cue points; libsndfile SF_CUES reads at most 100, truncating."
                  total-cues)))
        (multiple-value-bind (labls notes ltxts) (%read-adtl-chunks handle)
          (cffi:with-foreign-object (cues '(:struct sf-cues-small))
            (let ((sz (cffi:foreign-type-size '(:struct sf-cues-small))))
              (%zero-foreign cues sz)
              (when (not (zerop (%sf-command handle +sfc-get-cue+ cues sz)))
                (let* ((n (min 100 (cffi:foreign-slot-value cues '(:struct sf-cues-small) 'cue-count)))
                       (pts-ptr (cffi:foreign-slot-pointer cues '(:struct sf-cues-small) 'cue-points))
                       (markers '()))
                  (dotimes (i n)
                    (let* ((pt (cffi:mem-aptr pts-ptr '(:struct sf-cue-point) i))
                           (cid (cffi:foreign-slot-value pt '(:struct sf-cue-point) 'indx))
                           (pos (cffi:foreign-slot-value pt '(:struct sf-cue-point) 'sample-offset))
                           (sf-name (%read-fixed-c-string (cffi:foreign-slot-pointer pt '(:struct sf-cue-point) 'name) 256))
                           (raw-name (or (gethash cid labls) sf-name))
                           (note (gethash cid notes))
                           (ltxt (gethash cid ltxts))
                           (entry (list :position pos :name raw-name)))
                      (when note
                        (setf (getf entry :text) note))
                      (when ltxt
                        (setf (getf entry :purpose) (car ltxt)
                              (getf entry :length) (cdr ltxt)))
                      (push entry markers)))
                  (when markers
                    (setf (getf meta :markers) (nreverse markers))))))))))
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

(defun %current-bext-date-and-time ()
  "Returns (VALUES \"YYYY-MM-DD\" \"HH:MM:SS\") for the current local time."
  (multiple-value-bind (sec min hr day mon yr) (get-decoded-time)
    (values (format nil "~4,'0D-~2,'0D-~2,'0D" yr mon day)
            (format nil "~2,'0D:~2,'0D:~2,'0D" hr min sec))))

(defun %write-bext-info (handle bwf-plist)
  (multiple-value-bind (def-date def-time) (%current-bext-date-and-time)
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
                               10 (or (getf bwf-plist :origination-date) def-date))
        (%write-fixed-c-string (cffi:foreign-slot-pointer bext '(:struct sf-broadcast-info) 'origination-time)
                               8 (or (getf bwf-plist :origination-time) def-time))
        (let ((tref (or (getf bwf-plist :time-reference) 0)))
          (setf (cffi:foreign-slot-value bext '(:struct sf-broadcast-info) 'time-reference-low)
                (logand tref #xFFFFFFFF)
                (cffi:foreign-slot-value bext '(:struct sf-broadcast-info) 'time-reference-high)
                (logand (ash tref -32) #xFFFFFFFF)))
        (setf (cffi:foreign-slot-value bext '(:struct sf-broadcast-info) 'version)
              (or (getf bwf-plist :version) 1))
        (let ((hist (or (getf bwf-plist :coding-history) "")))
          (let ((written-len (%write-fixed-c-string
                              (cffi:foreign-slot-pointer bext '(:struct sf-broadcast-info) 'coding-history)
                              255 hist)))
            (setf (cffi:foreign-slot-value bext '(:struct sf-broadcast-info) 'coding-history-size)
                  (or written-len 0))))
        (%sf-command handle +sfc-set-broadcast-info+ bext sz)))))

(defun %build-adtl-bytes (entries)
  "Builds the payload of a RIFF LIST/adtl chunk containing labl, note, and ltxt
subchunks for ENTRIES. Each entry is a plist (:POS :NAME :TEXT :PURPOSE :LENGTH).
Every subchunk payload is padded to a 4-byte boundary so the enclosing LIST
chunk has a 4-byte-aligned datalen as required by libsndfile's sf_set_chunk."
  (let ((bytes (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (flet ((push-u8 (b) (vector-push-extend (logand b #xFF) bytes))
           (push-u32-le (v)
             (vector-push-extend (logand v #xFF) bytes)
             (vector-push-extend (logand (ash v -8) #xFF) bytes)
             (vector-push-extend (logand (ash v -16) #xFF) bytes)
             (vector-push-extend (logand (ash v -24) #xFF) bytes))
           (push-ascii (s)
             (loop for ch across s do (vector-push-extend (char-code ch) bytes))))
      (flet ((push-text-subchunk (fourcc cid str)
               (when (and (stringp str) (plusp (length str)))
                 (let* ((octets (sb-ext:string-to-octets str :external-format :utf-8))
                        (raw-len (+ 4 (length octets) 1))
                        (padded-len (* 4 (ceiling raw-len 4)))
                        (pad-nuls (- padded-len (+ 4 (length octets)))))
                   (push-ascii fourcc)
                   (push-u32-le padded-len)
                   (push-u32-le cid)
                   (loop for b across octets do (push-u8 b))
                   (dotimes (k pad-nuls) (push-u8 0))))))
        (push-ascii "adtl")
        (loop for entry in entries
              for i from 1
              do (let ((name (getf entry :name))
                       (text (getf entry :text))
                       (purpose (getf entry :purpose))
                       (slen (getf entry :length)))
                   (push-text-subchunk "labl" i name)
                   (push-text-subchunk "note" i text)
                   (when purpose
                     ;; Standard RIFF ltxt subchunk (20-byte body, 4-byte aligned):
                     ;; dwCuePointID(4) dwSampleLength(4) dwPurposeID(4) country/lang/dialect/cp(8)
                     (push-ascii "ltxt")
                     (push-u32-le 20)
                     (push-u32-le i)
                     (push-u32-le (or slen 0))
                     (push-ascii purpose)
                     (push-u32-le 0)
                     (push-u32-le 0))))))
    bytes))

(defun %write-cues (handle sound container)
  "Writes marks, regions, and labels via SFC_SET_CUE and, for WAV/BWF, attaches
a standard RIFF LIST/adtl chunk (labl, note, and ltxt for regions/labels).
Warns if the container format cannot persist cue markers or if there are more
than 100 cue entries. Returns a foreign pointer to free after sf_close, or NIL."
  (let ((entries '()))
    (dolist (m (sound-marks sound))
      (push (list :pos (mark-position m)
                  :name (%encode-annotation-name (mark-name m))
                  :text (mark-text m)
                  :purpose nil
                  :length nil)
            entries))
    (dolist (r (sound-regions sound))
      (push (list :pos (region-start r)
                  :name (%encode-annotation-name (region-name r))
                  :text (region-text r)
                  :purpose "rgn "
                  :length (- (region-end r) (region-start r)))
            entries))
    (dolist (l (sound-labels sound))
      (push (list :pos (label-start l)
                  :name (%encode-annotation-name (label-name l))
                  :text (let ((tx (label-text l))) (when (and (stringp tx) (plusp (length tx))) tx))
                  :purpose "lbl "
                  :length (- (label-end l) (label-start l)))
            entries))
    (when entries
      (setf entries (nreverse entries))
      (unless (member container '(:wav :bwf))
        (warn "~A format does not persist cue markers/regions/labels via libsndfile; ~D annotation(s) dropped."
              container (length entries))
        (return-from %write-cues nil))
      (when (> (length entries) 100)
        (warn "Sound has ~D cue entries (marks/regions/labels); libsndfile's SF_CUES limit is 100, truncating to the first 100."
              (length entries))
        (setf entries (subseq entries 0 100)))
      (cffi:with-foreign-object (cues '(:struct sf-cues-small))
        (let ((sz (cffi:foreign-type-size '(:struct sf-cues-small)))
              (pts-ptr (cffi:foreign-slot-pointer cues '(:struct sf-cues-small) 'cue-points)))
          (%zero-foreign cues sz)
          (setf (cffi:foreign-slot-value cues '(:struct sf-cues-small) 'cue-count) (length entries))
          (loop for entry in entries
                for i from 0
                do (let ((pt (cffi:mem-aptr pts-ptr '(:struct sf-cue-point) i))
                         (pos (getf entry :pos))
                         (name (getf entry :name)))
                     (setf (cffi:foreign-slot-value pt '(:struct sf-cue-point) 'indx) (1+ i)
                           (cffi:foreign-slot-value pt '(:struct sf-cue-point) 'position) pos
                           (cffi:foreign-slot-value pt '(:struct sf-cue-point) 'fcc-chunk) #x61746164
                           (cffi:foreign-slot-value pt '(:struct sf-cue-point) 'chunk-start) 0
                           (cffi:foreign-slot-value pt '(:struct sf-cue-point) 'block-start) 0
                           (cffi:foreign-slot-value pt '(:struct sf-cue-point) 'sample-offset) pos)
                     (%write-fixed-c-string (cffi:foreign-slot-pointer pt '(:struct sf-cue-point) 'name)
                                            255 name)))
          (%sf-command handle +sfc-set-cue+ cues sz)))
      (let* ((payload (%build-adtl-bytes entries))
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
            data-ptr))))))

(defun %write-instrument-loops (handle loops container)
  (when loops
    (unless (member container '(:wav :bwf))
      (warn "~A format does not persist smpl loops via libsndfile; ~D loop(s) dropped."
            container (length loops))
      (return-from %write-instrument-loops 0))
    (when (> (length loops) 16)
      (warn "Sound has ~D smpl loops; libsndfile SF_INSTRUMENT holds at most 16, truncating to the first 16."
            (length loops)))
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

;;; File stat helper (nanosecond mtime + byte size via POSIX stat)

(defun %file-stat (native)
  "Returns (VALUES MTIME-NS BYTE-SIZE) for NATIVE with nanosecond mtime
resolution, or signals SOUND-IO-ERROR if the file does not exist."
  (sb-alien:with-alien ((buf sb-posix::alien-stat))
    (let* ((ptr (sb-alien:addr buf))
           (rc (sb-alien:alien-funcall
                (sb-alien:extern-alien "stat" (function sb-alien:int sb-alien:c-string (* sb-posix::alien-stat)))
                native ptr)))
      (unless (zerop rc)
        (error 'sound-io-error :path native :message "Audio file no longer exists on disk."))
      (let* ((sap (sb-alien:alien-sap buf))
             (off sb-posix::offset-of-alien-stat-mtime)
             (sec (sb-sys:sap-ref-64 sap off))
             ;; struct timespec { time_t tv_sec; long tv_nsec; } on 64-bit POSIX
             (nsec (sb-sys:sap-ref-64 sap (+ off 8))))
        (values (+ (* sec 1000000000) nsec)
                (sb-posix::alien-stat-size ptr))))))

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
  (let ((native (%native-path-string path)))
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
  "Parses cue MARKERS (with optional :PURPOSE, :LENGTH, :TEXT from LIST/adtl)
into (VALUES REGIONS MARKS LABELS)."
  (let ((regs '())
        (marks '())
        (labels '()))
    (loop for idx from 0
          for entry in markers
          for pos = (getf entry :position)
          for raw-name = (getf entry :name)
          for note = (getf entry :text)
          for purpose = (getf entry :purpose)
          for slen = (getf entry :length)
          when (and (integerp pos) (<= 0 pos total-frames))
            do (let ((decoded-name (or (%decode-annotation-name raw-name)
                                       (format nil "marker-~D" idx))))
                 (cond
                   ((and (stringp purpose) (string= purpose "rgn ")
                         (integerp slen) (<= (+ pos slen) total-frames))
                    (push (make-region decoded-name pos (+ pos slen) :text note) regs))
                   ((and (stringp purpose) (string= purpose "lbl ")
                         (integerp slen) (<= (+ pos slen) total-frames))
                    (push (make-label decoded-name pos :end (+ pos slen) :text (or note "")) labels))
                   (t
                    (push (make-mark decoded-name pos :text note) marks)))))
    (values (nreverse regs) (nreverse marks) (nreverse labels))))

(defun read-sound (path &key (format :f32))
  "Opens audio file PATH (WAV, BWF, RF64, AIFF, FLAC, Ogg, or MP3) and returns
a lazy root SOUND. Audio samples are not loaded into memory until pulled;
requests seek and read only the needed chunks through libsndfile. Records the
file's mtime and size and signals SOUND-IO-ERROR if the file changes on disk.
Imports BWF broadcast info (:BWF), smpl loops (:LOOPS), and cue markers
(as SOUND-MARKS and SOUND-REGIONS). A loop that runs past the sound's end is
shortened to the end, and one that starts at the end or past it is dropped, with
one warning for each.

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
  (let* ((native (%native-path-string path))
         (info (read-file-info native)))
    (multiple-value-bind (mtime size) (%file-stat native)
      (let* ((frames (getf info :frames))
             (sr (getf info :sample-rate))
             (nch (getf info :channels))
             (subtype (getf info :subtype))
             (exact-bits (%subtype->exact-pcm-bits subtype))
             (file-meta (%with-loops-in-sound (getf info :metadata) frames))
             (meta (list* :container (getf info :container)
                          :subtype subtype
                          :source-path native
                          file-meta))
             (reader-lock (bt2:make-lock :name "sound file reader"))
             (reader-fn (lambda (start end)
                          (bt2:with-lock-held (reader-lock)
                            (%read-file-range native nch start end exact-bits mtime size)))))
        (multiple-value-bind (file-regs file-marks file-labels)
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
                                :labels file-labels
                                :exact-pcm-bits exact-bits
                                :loop-tracks (%metadata-loop-tracks meta)
                                :op-kind :root
                                :source (list :file reader-fn native))))
            (notify-change :created s :detail (list :source :file native))
            s))))))

;;; Wire DEFSOUND's default file loader to READ-SOUND
(setf *%default-file-loader* #'read-sound)

;;; Writing audio files with exact PCM code values, BWF/cue/smpl, and dither rules

(defvar *atomic-write-lock* (bt2:make-lock :name "nami-sound atomic-write"))
(defvar *atomic-write-counter* 0)
(defvar *after-write-temp-hook* nil
  "Optional internal test hook called with TMP-NATIVE after sf_close and before
fsync/verification/rename (used to test full-disk / truncated-file recovery).")

(defun %create-atomic-temp-file (target-native mode)
  "Creates an empty file with a new name in TARGET-NATIVE's folder and returns
its native path. MODE is the mode of the file it will replace, or NIL. The file
never has wider permissions than MODE, except that its owner can write to it."
  (loop
    (let* ((seq (bt2:with-lock-held (*atomic-write-lock*) (incf *atomic-write-counter*)))
           (path (format nil "~A.nami-write-~D-~D.tmp" (%native-dirname target-native)
                         (sb-posix:getpid) seq)))
      (handler-case
          (progn
            (sb-posix:close (sb-posix:open path (logior sb-posix:o-creat sb-posix:o-excl sb-posix:o-wronly)
                                           (if mode (logior #o600 (logand mode #o777)) #o666)))
            (return path))
        (sb-posix:syscall-error (c)
          ;; The name is taken by a file that a crashed process left: try the next.
          (unless (= (sb-posix:syscall-errno c) sb-posix:eexist)
            (error 'sound-io-error :path target-native
                                   :message (format nil "Can't create a temporary file: ~A"
                                                    (sb-int:strerror (sb-posix:syscall-errno c))))))))))

(defun %verify-written-file (tmp-native target-native expected-frames channels &key padding-frame-p)
  "Reopens TMP-NATIVE and checks that it has EXPECTED-FRAMES frames and that the
last one can be read. On a full disk, sf_close can return 0 for a file that's cut
short, and a FLAC header can give the full count for one. With PADDING-FRAME-P,
one more frame is allowed. Errors name TARGET-NATIVE."
  (flet ((failed (control &rest args)
           (error 'sound-io-error :path target-native :message (apply #'format nil control args))))
    (cffi:with-foreign-object (vinfo '(:struct sf-info))
      (%zero-foreign vinfo (cffi:foreign-type-size '(:struct sf-info)))
      (let ((vh (%sf-open tmp-native +sfm-read+ vinfo)))
        (when (cffi:null-pointer-p vh)
          (failed "Written file failed verification: ~A" (%sf-strerror vh)))
        (unwind-protect
             (let ((got-frames (cffi:foreign-slot-value vinfo '(:struct sf-info) 'frames)))
               (unless (or (= got-frames expected-frames)
                           (and padding-frame-p (= got-frames (1+ expected-frames))))
                 (failed "Written file truncated (~D/~D frames)." got-frames expected-frames))
               (when (plusp expected-frames)
                 (cffi:with-foreign-object (buf :double channels)
                   (unless (and (= (%sf-seek vh (1- expected-frames) +sf-seek-set+) (1- expected-frames))
                                (= (%sf-readf-double vh buf 1) 1))
                     (failed "Written file truncated: its last frame can't be read.")))))
          (%sf-close vh))))))

(defun write-sound (sound path &key format bit-depth (seed 20261220)
                                 metadata (report-clipping t))
  "Writes SOUND to PATH (WAV, BWF, RF64, AIFF, or FLAC) via libsndfile and
returns PATH. FORMAT defaults from PATH's extension; BIT-DEPTH defaults to
:F32 for WAV/RF64 and :PCM24 for FLAC/BWF/AIFF.

Writes to a temporary file in the same directory as the resolved target (following
symlinks), fsyncs it, verifies the frame count and the last frame, and atomically
renames it over the target on success, keeping the original file's mode. If
anything fails, the original stays as it was. Refuses read-only targets.
Overwriting a sound's own source file completes safely without corrupting the
output; call READ-SOUND again afterwards to read the updated file (earlier
uncached versions referencing the old file will signal SOUND-IO-ERROR).

Writing at an integer PCM depth (:PCM8, :PCM16, :PCM24, :PCM32) applies TPDF
dither unless SOUND is already exact at or below that depth (which includes a
version produced by DITHER-TPDF, or a PCM file only trimmed/remapped), or was
explicitly opted out at that target depth via (DITHER s :METHOD :NONE :BITS n).
Integer PCM outputs disable libsndfile's double normalisation
(SFC_SET_NORM_DOUBLE) and write exact signed integer code values.
On WAV/BWF, writes BWF bext chunks, cue markers (marks, WAV regions via
cue+ltxt, labels, names/text via LIST/adtl labl/note), and smpl loops; warns if
a non-WAV format drops annotations or loops, or if >100 cue entries or >16
loops are truncated. Signals CLIPPING-WARNING if any sample exceeds [-1.0, 1.0]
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
  (load-sndfile-library)
  (let* ((requested-native (%native-path-string path))
         (container (%infer-container-format requested-native format))
         (real-native (%resolve-symlink-target requested-native))
         (sr (sound-rate sound))
         (nch (sound-channels sound))
         (total (sound-frames sound)))
    (multiple-value-bind (sf-fmt eff-depth) (%write-format-code container bit-depth)
      (let* ((pcm-bits (%depth->pcm-bits eff-depth))
             (pcm-scale (%unnormalised-pcm-scale pcm-bits))
             (exact-bits (sound-exact-pcm-bits sound))
             (exact-ok (and pcm-bits exact-bits (<= exact-bits pcm-bits)))
             (opt-out-ok (and pcm-bits (eql (sound-dither-none-bits sound) pcm-bits)))
             (apply-dither (and pcm-bits (not exact-ok) (not opt-out-ok)))
             (merged-meta (append metadata (sound-metadata sound)))
             (clip-count 0)
             (clip-peak 0.0d0)
             (seed64 (logand (if (integerp seed) seed 20261220) #xFFFFFFFFFFFFFFFF))
             (orig-mode nil))
        ;; If target already exists, refuse if read-only and capture its mode
        (let ((st (handler-case (sb-posix:stat real-native)
                    (sb-posix:syscall-error () nil))))
          (when st
            (handler-case (sb-posix:access real-native sb-posix:w-ok)
              (sb-posix:syscall-error ()
                (error 'sound-io-error
                       :path real-native
                       :message "Permission denied: target file is not writable.")))
            (setf orig-mode (logand (sb-posix:stat-mode st) #o7777))))
        (ensure-directories-exist
         (uiop:ensure-directory-pathname (uiop:parse-native-namestring (%native-dirname real-native))))
        (let ((tmp-native (%create-atomic-temp-file real-native orig-mode))
              (renamed-p nil))
          (unwind-protect
               (progn
                 (cffi:with-foreign-object (info '(:struct sf-info))
                   (setf (cffi:foreign-slot-value info '(:struct sf-info) 'frames) 0
                         (cffi:foreign-slot-value info '(:struct sf-info) 'samplerate) sr
                         (cffi:foreign-slot-value info '(:struct sf-info) 'channels) nch
                         (cffi:foreign-slot-value info '(:struct sf-info) 'format) sf-fmt
                         (cffi:foreign-slot-value info '(:struct sf-info) 'sections) 0
                         (cffi:foreign-slot-value info '(:struct sf-info) 'seekable) 0)
                   (let ((handle (%sf-open tmp-native +sfm-write+ info))
                         (cue-chunk-ptr nil)
                         (closed-p nil))
                     (when (cffi:null-pointer-p handle)
                       (error 'sound-io-error :path real-native :message (%sf-strerror handle)))
                     (unwind-protect
                          (progn
                            ;; Disable libsndfile double normalisation for 8/16/24/32-bit PCM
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
                            ;; Write cue markers (marks, regions, and labels)
                            (setf cue-chunk-ptr (%write-cues handle sound container))
                            ;; Write smpl instrument loops when present
                            (when (getf merged-meta :loops)
                              (%write-instrument-loops handle (getf merged-meta :loops) container))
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
                                             ;; Exact integer code write for 8/16/24/32-bit PCM (SFC_SET_NORM_DOUBLE = SF_FALSE)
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
                                                      :path real-native
                                                      :message (format nil "Short write (~D/~D frames): ~A"
                                                                       written n (%sf-strerror handle)))))))))
                            ;; Close and check sf_close return code
                            (let ((close-rc (%sf-close handle)))
                              (setf closed-p t)
                              (unless (zerop close-rc)
                                (error 'sound-io-error
                                       :path real-native
                                       :message (format nil "sf_close failed with error code ~D." close-rc)))))
                       (progn
                         (unless closed-p
                           (ignore-errors (%sf-close handle)))
                         (when cue-chunk-ptr
                           (cffi:foreign-free cue-chunk-ptr))))))
                 ;; Optional test hook before verification & rename
                 (when *after-write-temp-hook*
                   (funcall *after-write-temp-hook* tmp-native))
                 ;; fsync temporary file before verification and rename
                 (let ((fd (sb-posix:open tmp-native sb-posix:o-rdonly)))
                   (unwind-protect (sb-posix:fsync fd)
                     (sb-posix:close fd)))
                 (%verify-written-file tmp-native real-native total nch
                                       ;; An odd number of bytes gets a padding byte in AIFF,
                                       ;; which libsndfile counts as a frame in 8-bit mono.
                                       :padding-frame-p (and (eq container :aiff) (eql pcm-bits 8)
                                                             (= nch 1) (oddp total)))
                 ;; Creation applied the umask, so set the original's mode exactly
                 (when orig-mode
                   (sb-posix:chmod tmp-native orig-mode))
                 ;; Atomically move temp file over resolved target path
                 (sb-posix:rename tmp-native real-native)
                 (setf renamed-p t))
            (unless renamed-p
              (ignore-errors (sb-posix:unlink tmp-native)))))
        (when (and report-clipping (plusp clip-count))
          (warn 'clipping-warning :count clip-count :peak clip-peak))
        path))))
