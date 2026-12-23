(in-package #:nami-sound)

;;;; Position maps and pull-based lazy evaluator.
;;;;
;;;; Every remapping operation declares a POSITION-MAP: an ordered list of
;;;; POS-SEGMENT structs covering [0, out-frames). This single data structure
;;;; drives both piecewise sample pulling and region tracking (Tasks 5-6).
;;;;
;;;; Processing is always double-float (f64); storage and cache entries match
;;;; each sound's SOUND-FORMAT (:f32 or :f64). To guarantee bit-identical
;;;; results regardless of cache hits, misses, or chunk sizes, every computed
;;;; chunk is quantised to SOUND-FORMAT before being returned.

;;; Position map segments

(defstruct (pos-segment (:constructor make-pos-segment))
  "One contiguous piece of a remapping operation's position map: output frames
[OUT-START, OUT-END) come from SOURCE's input frames [IN-START, IN-END)
(or silence when SOURCE is NIL), reversed when REVERSED-P is true."
  (out-start 0 :type (integer 0) :read-only t)
  (out-end 0 :type (integer 0) :read-only t)
  (source nil :read-only t)
  (in-start 0 :type (integer 0) :read-only t)
  (in-end 0 :type (integer 0) :read-only t)
  (reversed-p nil :type boolean :read-only t))

;;; Storage conversion helpers

(defun allocate-f64-channels (nch nframes)
  (let ((out (make-array nch)))
    (dotimes (c nch out)
      (setf (aref out c) (make-array nframes :element-type 'double-float :initial-element 0.0d0)))))

(defun channels-f64->storage (ch-vec format)
  "Converts a vector of f64 channel arrays to storage format (:F32 or :F64)."
  (let* ((nch (length ch-vec))
         (out (make-array nch)))
    (if (eq format :f32)
        (dotimes (c nch out)
          (let* ((src (aref ch-vec c))
                 (n (length src))
                 (dst (make-array n :element-type 'single-float)))
            (declare (type (simple-array double-float (*)) src)
                     (type (simple-array single-float (*)) dst))
            (dotimes (i n)
              (setf (aref dst i) (float (aref src i) 1.0f0)))
            (setf (aref out c) dst)))
        (dotimes (c nch out)
          (let* ((src (aref ch-vec c))
                 (n (length src))
                 (dst (make-array n :element-type 'double-float)))
            (declare (type (simple-array double-float (*)) src dst))
            (replace dst src)
            (setf (aref out c) dst))))))

(defun storage-slice->f64 (stored-vec offset len)
  "Extracts [OFFSET, OFFSET+LEN) from stored channel arrays into fresh f64 arrays."
  (let* ((nch (length stored-vec))
         (out (make-array nch)))
    (dotimes (c nch out)
      (let ((src (aref stored-vec c))
            (dst (make-array len :element-type 'double-float)))
        (if (typep src '(simple-array single-float (*)))
            (dotimes (i len)
              (setf (aref dst i) (float (aref src (+ offset i)) 1.0d0)))
            (dotimes (i len)
              (setf (aref dst i) (aref src (+ offset i)))))
        (setf (aref out c) dst)))))

(defun storage-bytes (stored-vec format)
  (if (zerop (length stored-vec))
      0
      (* (length stored-vec)
         (length (aref stored-vec 0))
         (if (eq format :f64) 8 4))))

;;; Sound derivation constructors (used by editing, levels, envelopes, etc.)

(defun %strip-dither-meta (plist)
  "Returns a fresh copy of PLIST with any stale :DITHER entry removed."
  (let ((copy (copy-plist plist)))
    (remf copy :dither)
    copy))

(defun make-local-sound (parent operation op-fn
                         &key (frames (sound-frames parent))
                              (rate (sound-rate parent))
                              (channels (sound-channels parent))
                              (format (sound-format parent))
                              (metadata nil metadata-supplied-p)
                              (regions (sound-regions parent))
                              (marks (sound-marks parent))
                              (labels (sound-labels parent))
                              (pull-parent-p t)
                              (position-map nil)
                              (exact-pcm-bits nil)
                              (dither-none-bits nil)
                              (loop-tracks nil loop-tracks-supplied-p))
  "Creates a lazy :LOCAL sound derived from PARENT. When PULL-PARENT-P is true
(default), OP-FN is called as (FUNCALL OP-FN IN-CHANNELS START END) with the
matching slice of PARENT; when NIL, IN-CHANNELS is NIL and OP-FN pulls its own
inputs."
  (let ((s (%make-sound :frames frames :rate rate :channels channels :format format
                        :parent parent :operation operation
                        :metadata (if metadata-supplied-p
                                      (copy-plist metadata)
                                      (%strip-dither-meta (sound-metadata parent)))
                        :regions (copy-list regions)
                        :marks (copy-list marks)
                        :labels (copy-list labels)
                        :exact-pcm-bits exact-pcm-bits
                        :dither-none-bits dither-none-bits
                        :loop-tracks (if loop-tracks-supplied-p
                                         loop-tracks
                                         (sound-loop-tracks parent))
                        :op-kind :local :pull-parent-p pull-parent-p
                        :position-map position-map :op-fn op-fn)))
    (notify-change :created s :detail operation)
    s))

(defun make-analyse-local-sound (parent operation analysis-fn op-fn
                                 &key (format (sound-format parent))
                                      (metadata nil metadata-supplied-p)
                                      (regions (sound-regions parent))
                                      (marks (sound-marks parent))
                                      (labels (sound-labels parent)))
  "Creates a lazy :ANALYSE-LOCAL sound derived from PARENT. ANALYSIS-FN is
called once as (FUNCALL ANALYSIS-FN PARENT) and cached on the version; OP-FN
is then called piecewise as (FUNCALL OP-FN IN-CHANNELS START END ANALYSIS)."
  (let ((s (%make-sound :frames (sound-frames parent)
                        :rate (sound-rate parent)
                        :channels (sound-channels parent)
                        :format format
                        :parent parent :operation operation
                        :metadata (if metadata-supplied-p
                                      (copy-plist metadata)
                                      (%strip-dither-meta (sound-metadata parent)))
                        :regions (copy-list regions)
                        :marks (copy-list marks)
                        :labels (copy-list labels)
                        :loop-tracks (sound-loop-tracks parent)
                        :op-kind :analyse-local
                        :analysis-fn analysis-fn
                        :op-fn op-fn)))
    (notify-change :created s :detail operation)
    s))

;;; Region and metadata propagation hooks; implemented in regions.lisp.
(defvar *%propagate-regions-fn* nil)
(defvar *%propagate-metadata-fn* nil)

(defun %combined-exact-and-none (sources)
  "Given a list of source SOUNDs, returns (VALUES EXACT-BITS DITHER-NONE-BITS):
- EXACT-BITS is the maximum exact-pcm-bits if EVERY source is exact PCM, else NIL.
- DITHER-NONE-BITS is B if EXACT-BITS is NIL and every source is either opted out
  at B or exact at <= B (with at least one source opted out at B), else NIL."
  (when sources
    (if (every #'sound-exact-pcm-bits sources)
        (values (reduce #'max sources :key #'sound-exact-pcm-bits) nil)
        (let ((cand (some #'sound-dither-none-bits sources)))
          (if (and cand
                   (every (lambda (src)
                            (or (eql (sound-dither-none-bits src) cand)
                                (let ((eb (sound-exact-pcm-bits src)))
                                  (and eb (<= eb cand)))))
                          sources))
              (values nil cand)
              (values nil nil))))))

(defun %remap-exact-and-none (position-map)
  "Computes (VALUES EXACT-BITS DITHER-NONE-BITS) across all non-nil sources in POSITION-MAP."
  (let ((sources '()))
    (dolist (seg position-map)
      (let ((src (pos-segment-source seg)))
        (when (and src (not (member src sources :test #'eq)))
          (push src sources))))
    (%combined-exact-and-none sources)))

(defun make-remap-sound (parent operation position-map out-frames
                         &key (rate (sound-rate parent))
                              (channels (sound-channels parent))
                              (format (sound-format parent))
                              (metadata nil metadata-supplied-p)
                              (loop-tracks nil loop-tracks-supplied-p)
                              (regions nil regions-supplied-p)
                              (marks nil marks-supplied-p)
                              (labels nil labels-supplied-p))
  "Creates a lazy :REMAP sound derived from PARENT using POSITION-MAP (a list
of POS-SEGMENT structs covering [0, OUT-FRAMES)). When regions/marks/labels
are not explicitly supplied and propagation hooks are installed, they and
position-sensitive file metadata (:LOOPS, :BWF :TIME-REFERENCE) are
automatically propagated through POSITION-MAP."
  (multiple-value-bind (prop-regions prop-marks prop-labels)
      (if (and *%propagate-regions-fn*
               (not (and regions-supplied-p marks-supplied-p labels-supplied-p)))
          (funcall *%propagate-regions-fn* parent position-map)
          (values (sound-regions parent) (sound-marks parent) (sound-labels parent)))
    (multiple-value-bind (exact-bits none-bits) (%remap-exact-and-none position-map)
      (multiple-value-bind (eff-meta eff-loops)
          (cond
            (metadata-supplied-p
             (values (copy-plist metadata)
                     (if loop-tracks-supplied-p loop-tracks (sound-loop-tracks parent))))
            (*%propagate-metadata-fn*
             (funcall *%propagate-metadata-fn* parent position-map))
            (t
             (values (%strip-dither-meta (sound-metadata parent))
                     (sound-loop-tracks parent))))
        (if none-bits
            (setf (getf eff-meta :dither) :none)
            (remf eff-meta :dither))
        (let ((s (%make-sound :frames out-frames :rate rate :channels channels :format format
                              :parent parent :operation operation
                              :metadata eff-meta
                              :regions (copy-list (if regions-supplied-p regions prop-regions))
                              :marks (copy-list (if marks-supplied-p marks prop-marks))
                              :labels (copy-list (if labels-supplied-p labels prop-labels))
                              :exact-pcm-bits exact-bits
                              :dither-none-bits none-bits
                              :loop-tracks (if loop-tracks-supplied-p loop-tracks eff-loops)
                              :op-kind :remap
                              :position-map position-map)))
          (notify-change :created s :detail operation)
          s)))))

(defun make-whole-buffer-sound (parent operation op-fn
                                &key (frames (sound-frames parent))
                                     (rate (sound-rate parent))
                                     (channels (sound-channels parent))
                                     (format (sound-format parent))
                                     (metadata nil metadata-supplied-p)
                                     (regions (sound-regions parent))
                                     (marks (sound-marks parent))
                                     (labels (sound-labels parent)))
  "Creates a lazy :WHOLE-BUFFER sound derived from PARENT. OP-FN is called
once as (FUNCALL OP-FN PARENT CANCEL-CHECK-FN) returning a vector of f64
channel arrays of length FRAMES, which is cached under the LRU budget."
  (let ((s (%make-sound :frames frames :rate rate :channels channels :format format
                        :parent parent :operation operation
                        :metadata (if metadata-supplied-p
                                      (copy-plist metadata)
                                      (%strip-dither-meta (sound-metadata parent)))
                        :regions (copy-list regions)
                        :marks (copy-list marks)
                        :labels (copy-list labels)
                        :loop-tracks (sound-loop-tracks parent)
                        :op-kind :whole-buffer
                        :op-fn op-fn)))
    (notify-change :created s :detail operation)
    s))

;;; Core pull evaluator

(defvar *current-cancel-check-fn* nil
  "Dynamic cancel-check function inherited by nested PULL-FRAMES and ANALYSIS-FN calls.")

(defun %check-cancel (cancel-check-fn)
  (let ((fn (or cancel-check-fn *current-cancel-check-fn*)))
    (when (and fn (funcall fn))
      (error 'sound-cancelled))))

(defun %ensure-analysis (sound cancel-check-fn)
  "Computes and caches the analysis for an :ANALYSE-LOCAL sound thread-safely.
Honours CANCEL-CHECK-FN via *CURRENT-CANCEL-CHECK-FN* so scans of large parents
can be cancelled cleanly without leaving partial analysis state."
  (%check-cancel cancel-check-fn)
  (bt2:with-lock-held ((sound-analysis-lock sound))
    (unless (sound-analysis-computed-p sound)
      (let ((*current-cancel-check-fn* (or cancel-check-fn *current-cancel-check-fn*)))
        (%check-cancel *current-cancel-check-fn*)
        (setf (sound-analysis-value sound)
              (funcall (sound-analysis-fn sound) (sound-parent sound))
              (sound-analysis-computed-p sound) t)))
    (sound-analysis-value sound)))

(defun %pull-root (sound start end)
  (let* ((source (sound-source sound))
         (kind (first source))
         (n (- end start)))
    (ecase kind
      (:arrays
       (storage-slice->f64 (second source) start n))
      (:generator
       (let ((f64 (funcall (second source) start end)))
         (storage-slice->f64 (channels-f64->storage f64 (sound-format sound)) 0 n)))
      (:file
       (let ((reader-fn (second source)))
         (let ((f64 (funcall reader-fn start end)))
           (storage-slice->f64 (channels-f64->storage f64 (sound-format sound)) 0 n)))))))

(defun %pull-remap-raw (sound start end cancel-check-fn)
  (let* ((n (- end start))
         (nch (sound-channels sound))
         (out (allocate-f64-channels nch n)))
    (dolist (seg (sound-position-map sound) out)
      (%check-cancel cancel-check-fn)
      (let ((ov-start (max start (pos-segment-out-start seg)))
            (ov-end (min end (pos-segment-out-end seg))))
        (when (< ov-start ov-end)
          (let ((src (pos-segment-source seg))
                (ov-len (- ov-end ov-start))
                (dst-off (- ov-start start)))
            (when src
              (if (pos-segment-reversed-p seg)
                  (let* ((in-a (- (pos-segment-in-end seg)
                                  (- ov-end (pos-segment-out-start seg))))
                         (in-b (- (pos-segment-in-end seg)
                                  (- ov-start (pos-segment-out-start seg))))
                         (pulled (pull-frames src in-a in-b :cancel-check-fn cancel-check-fn)))
                    (dotimes (c nch)
                      (let ((src-ch (aref pulled c))
                            (dst-ch (aref out c)))
                        (declare (type (simple-array double-float (*)) src-ch dst-ch))
                        (dotimes (i ov-len)
                          (setf (aref dst-ch (+ dst-off i))
                                (aref src-ch (- ov-len 1 i)))))))
                  (let* ((in-a (+ (pos-segment-in-start seg)
                                  (- ov-start (pos-segment-out-start seg))))
                         (in-b (+ in-a ov-len))
                         (pulled (pull-frames src in-a in-b :cancel-check-fn cancel-check-fn)))
                    (dotimes (c nch)
                      (let ((src-ch (aref pulled c))
                            (dst-ch (aref out c)))
                        (declare (type (simple-array double-float (*)) src-ch dst-ch))
                        (replace dst-ch src-ch :start1 dst-off :end1 (+ dst-off ov-len)
                                               :start2 0 :end2 ov-len))))))))))))

(defun %compute-chunk-stored (sound chunk-start chunk-end cancel-check-fn)
  "Computes [CHUNK-START, CHUNK-END) for SOUND and returns it in SOUND-FORMAT."
  (%check-cancel cancel-check-fn)
  (let ((f64
          (ecase (sound-op-kind sound)
            (:root
             (%pull-root sound chunk-start chunk-end))
            (:local
             (let ((in (if (and (sound-parent sound) (sound-pull-parent-p sound))
                           (pull-frames (sound-parent sound) chunk-start chunk-end
                                        :cancel-check-fn cancel-check-fn)
                           nil)))
               (%check-cancel cancel-check-fn)
               (funcall (sound-op-fn sound) in chunk-start chunk-end)))
            (:analyse-local
             (let* ((analysis (%ensure-analysis sound cancel-check-fn))
                    (in (pull-frames (sound-parent sound) chunk-start chunk-end
                                     :cancel-check-fn cancel-check-fn)))
               (%check-cancel cancel-check-fn)
               (funcall (sound-op-fn sound) in chunk-start chunk-end analysis)))
            (:remap
             (%pull-remap-raw sound chunk-start chunk-end cancel-check-fn)))))
    (channels-f64->storage f64 (sound-format sound))))

(defun %pull-whole-buffer (sound start end cancel-check-fn)
  "Computes a :WHOLE-BUFFER sound once and retains the result per version (like
analyses), so results larger than *CACHE-BUDGET-MB* are never recomputed per chunk."
  (%check-cancel cancel-check-fn)
  (let ((stored
          (bt2:with-lock-held ((sound-whole-lock sound))
            (unless (sound-whole-computed-p sound)
              (let ((*current-cancel-check-fn* (or cancel-check-fn *current-cancel-check-fn*)))
                (%check-cancel *current-cancel-check-fn*)
                (let ((f64 (funcall (sound-op-fn sound)
                                    (sound-parent sound)
                                    *current-cancel-check-fn*)))
                  (%check-cancel *current-cancel-check-fn*)
                  (setf (sound-whole-value sound)
                        (channels-f64->storage f64 (sound-format sound))
                        (sound-whole-computed-p sound) t))))
            (sound-whole-value sound))))
    (storage-slice->f64 stored start (- end start))))

(defun pull-frames (sound start end &key progress-fn cancel-check-fn)
  "Pulls frames [START, END) of SOUND as a vector of (simple-array double-float (*)),
using piecewise chunked caching (for :LOCAL, :ANALYSE-LOCAL, :REMAP) or whole-buffer
caching (for :WHOLE-BUFFER). Checks CANCEL-CHECK-FN between chunks and reports
progress via PROGRESS-FN when supplied."
  (check-type sound sound)
  (unless (and (integerp start) (integerp end)
               (<= 0 start end (sound-frames sound)))
    (error 'invalid-region
           :region-spec (list start end)
           :message (format nil "Frame range [~D, ~D) out of bounds for sound with ~D frames."
                            start end (sound-frames sound))))
  (let ((total (- end start))
        (nch (sound-channels sound))
        (cancel-fn (or cancel-check-fn *current-cancel-check-fn*)))
    (let ((*current-cancel-check-fn* cancel-fn))
      (when (zerop total)
        (%check-cancel cancel-fn)
        (when progress-fn (funcall progress-fn 1.0d0))
        (return-from pull-frames (allocate-f64-channels nch 0)))
      ;; Array roots are already in-memory storage; :file and :generator roots
      ;; flow through the chunked LRU-cached loop for caching, progress, and cancellation.
      (when (and (eq (sound-op-kind sound) :root)
                 (eq (first (sound-source sound)) :arrays))
        (%check-cancel cancel-fn)
        (let ((res (%pull-root sound start end)))
          (when progress-fn (funcall progress-fn 1.0d0))
          (return-from pull-frames res)))
      (when (eq (sound-op-kind sound) :whole-buffer)
        (let ((res (%pull-whole-buffer sound start end cancel-fn)))
          (when progress-fn (funcall progress-fn 1.0d0))
          (return-from pull-frames res)))
      ;; Piecewise chunked evaluation for :file/:generator roots, :local, :analyse-local, :remap
      (let* ((csize (max 1 *chunk-frames*))
             (first-chunk (floor start csize))
             (last-chunk (floor (1- end) csize))
             (out (allocate-f64-channels nch total))
             (done 0)
             (sid (sound-id sound))
             (sframes (sound-frames sound))
             (sfmt (sound-format sound)))
        (loop for cidx from first-chunk to last-chunk
              do (%check-cancel cancel-fn)
                 (let* ((c-start (* cidx csize))
                        (c-end (min sframes (+ c-start csize)))
                        (key (list sid cidx csize))
                        (stored
                          (multiple-value-bind (hit found-p) (cache-get key)
                            (if found-p
                                hit
                                (let ((computed (%compute-chunk-stored sound c-start c-end cancel-fn)))
                                  (%check-cancel cancel-fn)
                                  (cache-put key computed (storage-bytes computed sfmt))
                                  computed))))
                        (ov-start (max start c-start))
                        (ov-end (min end c-end))
                        (ov-len (- ov-end ov-start))
                        (src-off (- ov-start c-start))
                        (dst-off (- ov-start start))
                        (slice (storage-slice->f64 stored src-off ov-len)))
                   (dotimes (c nch)
                     (replace (aref out c) (aref slice c)
                              :start1 dst-off :end1 (+ dst-off ov-len)
                              :start2 0 :end2 ov-len))
                   (incf done ov-len)
                   (when progress-fn
                     (funcall progress-fn (/ (float done 1.0d0) (float total 1.0d0))))))
        out))))

;;; Wire compare-sounds in version.lisp to the real evaluator
(setf *%pull-frames-fn* (lambda (s start end) (pull-frames s start end)))

(defun sound-samples (sound &key (start 0) end)
  "Evaluates SOUND over [START, END) and returns a vector of channel arrays
of type (SIMPLE-ARRAY DOUBLE-FLOAT (*)). START and END may be seconds (real)
or (NAMI:SAMPLES n); END defaults to the end of SOUND.

Examples:
(let ((s (make-sound-from-arrays #(0.0 0.5 -0.5 1.0) :format :f64)))
  (aref (sound-samples s :start (nami:samples 1) :end (nami:samples 3)) 0))
=> #(0.5d0 -0.5d0)"
  (check-type sound sound)
  (let* ((sr (sound-rate sound))
         (s (time->frames start sr))
         (e (if end (time->frames end sr) (sound-frames sound))))
    (pull-frames sound s e)))

(defun eval-async (sound &key (start 0) end)
  "Starts background evaluation of SOUND over [START, END) and returns a
SOUND-FUTURE. Use AWAIT-SOUND to get the channel arrays, FUTURE-PROGRESS to
inspect progress, and CANCEL-FUTURE to cancel.

Examples:
(let* ((s (make-sound-from-arrays #(0.25 0.75) :format :f64))
       (f (eval-async s)))
  (aref (await-sound f) 0))
=> #(0.25d0 0.75d0)"
  (check-type sound sound)
  (let* ((sr (sound-rate sound))
         (s (time->frames start sr))
         (e (if end (time->frames end sr) (sound-frames sound))))
    (unless (<= 0 s e (sound-frames sound))
      (error 'invalid-region
             :region-spec (list start end)
             :message (format nil "Frame range [~D, ~D) out of bounds for sound with ~D frames."
                              s e (sound-frames sound))))
    (start-sound-future
     (lambda (progress-fn cancel-check-fn)
       (pull-frames sound s e
                    :progress-fn progress-fn
                    :cancel-check-fn cancel-check-fn)))))
