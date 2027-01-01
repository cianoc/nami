(in-package #:nami-sound)

;;;; Pull-based lazy evaluator.
;;;;
;;;; Every operation declares a segment map (segments.lisp). For a remapping
;;;; operation the same map also gives the audio, piece by piece.
;;;;
;;;; Processing is always double-float (f64); storage and cache entries match
;;;; each sound's SOUND-FORMAT (:f32 or :f64). To guarantee bit-identical
;;;; results regardless of cache hits, misses, or chunk sizes, every computed
;;;; chunk is quantised to SOUND-FORMAT before being returned.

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

;;; Constructors for the four kinds of operation. Each takes the operation's
;;; segment map, from which %DERIVE-SOUND works out everything except the audio.

(defun %announce (sound)
  (notify-change :created sound :detail (sound-operation sound))
  sound)

(defun make-local-sound (parent operation map op-fn
                         &rest options
                         &key frames rate channels format (pull-parent-p t)
                              exact-bits none-bits extra-metadata progress-deps analysis-fn)
  "Creates a lazy :LOCAL sound derived from PARENT through segment map MAP. When
PULL-PARENT-P is true (default), OP-FN is called as (FUNCALL OP-FN IN-CHANNELS
START END) with the matching slice of PARENT; when NIL, IN-CHANNELS is NIL and
OP-FN pulls its own inputs."
  (declare (ignore frames rate channels format pull-parent-p exact-bits none-bits extra-metadata analysis-fn))
  (let* ((clean-opts (loop for (k v) on options by #'cddr
                           unless (eq k :progress-deps)
                             append (list k v)))
         (s (apply #'%derive-sound parent operation map :op-kind :local :op-fn op-fn clean-opts)))
    (when progress-deps
      (setf (sound-progress-deps s) progress-deps))
    (%announce s)))

(defun make-analyse-local-sound (parent operation map analysis-fn op-fn
                                 &rest options
                                 &key frames rate channels format (pull-parent-p t)
                                      exact-bits none-bits extra-metadata progress-deps)
  "Creates a lazy :ANALYSE-LOCAL sound derived from PARENT through segment map
MAP. ANALYSIS-FN is called once as (FUNCALL ANALYSIS-FN PARENT) and cached on
the version; OP-FN is then called piecewise as (FUNCALL OP-FN IN-CHANNELS START
END ANALYSIS)."
  (declare (ignore frames rate channels format pull-parent-p exact-bits none-bits extra-metadata))
  (let* ((clean-opts (loop for (k v) on options by #'cddr
                           unless (eq k :progress-deps)
                             append (list k v)))
         (s (apply #'%derive-sound parent operation map
                   :op-kind :analyse-local :analysis-fn analysis-fn :op-fn op-fn clean-opts)))
    (when progress-deps
      (setf (sound-progress-deps s) progress-deps))
    (%announce s)))

(defun make-remap-sound (parent operation segments out-frames)
  "Creates a lazy :REMAP sound of OUT-FRAMES frames derived from PARENT. SEGMENTS
is a single layer of POS-SEGMENTs, which both gives the audio and is the segment
map. The evaluator copies the samples, so every segment keeps its values."
  (%announce (%derive-sound parent operation (list (mapcar #'%kept-segment segments))
                            :frames out-frames :op-kind :remap)))

(defun make-whole-buffer-sound (parent operation map op-fn
                                &key (frames (sound-frames parent))
                                     (rate (sound-rate parent))
                                     (channels (sound-channels parent))
                                     (format (sound-format parent))
                                     exact-bits none-bits extra-metadata progress-deps)
  "Creates a lazy :WHOLE-BUFFER sound derived from PARENT through segment map MAP.
OP-FN is called once as (FUNCALL OP-FN PARENT CANCEL-CHECK-FN) returning a vector
of f64 channel arrays of length FRAMES. The version holds the result, outside the
chunk cache, and it's freed with the version."
  (let ((s (%derive-sound parent operation map
                          :frames frames :rate rate :channels channels :format format
                          :op-kind :whole-buffer :op-fn op-fn
                          :exact-bits exact-bits :none-bits none-bits
                          :extra-metadata extra-metadata)))
    (when progress-deps
      (setf (sound-progress-deps s) progress-deps))
    (%announce s)))

;;; Core pull evaluator

(defvar *current-cancel-check-fn* nil
  "Dynamic cancel-check function inherited by nested PULL-FRAMES and ANALYSIS-FN calls.")

(defvar *current-progress-fn* nil
  "Dynamic progress callback inherited by :WHOLE-BUFFER evaluators during EVAL-ASYNC.")

(defvar *in-whole-buffer-dsp* nil
  "Dynamically bound to T while a :WHOLE-BUFFER op-fn is actively executing DSP.")

(defun %check-cancel (cancel-check-fn)
  (let ((fn (or cancel-check-fn *current-cancel-check-fn*)))
    (when (and fn (funcall fn))
      (error 'sound-cancelled))))

(defun %report-progress (fraction)
  (when *current-progress-fn*
    (funcall *current-progress-fn* (max 0.0d0 (min 1.0d0 (float fraction 1.0d0))))))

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
    (dolist (seg (first (sound-segment-map sound)) out)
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
                    (in (if (and (sound-parent sound) (sound-pull-parent-p sound))
                            (pull-frames (sound-parent sound) chunk-start chunk-end
                                         :cancel-check-fn cancel-check-fn)
                            nil)))
               (%check-cancel cancel-check-fn)
               (funcall (sound-op-fn sound) in chunk-start chunk-end analysis)))
            (:remap
             (%pull-remap-raw sound chunk-start chunk-end cancel-check-fn)))))
    (channels-f64->storage f64 (sound-format sound))))

(defun %segment-map-has-source-p (map)
  "Returns T if any POS-SEGMENT in MAP references an upstream source sound."
  (dolist (layer map nil)
    (dolist (seg layer)
      (when (pos-segment-source seg)
        (return-from %segment-map-has-source-p t)))))

(defun %heavy-local-sound-p (sound)
  "Returns T when SOUND is a :LOCAL node performing heavy per-chunk DSP
(e.g. piece-by-piece spectral resynthesis or paulstretch/nessstretch) rather
than a fast samplewise/remapping operation."
  (and (eq (sound-op-kind sound) :local)
       (let ((op (sound-operation sound)))
         (and (consp op)
              (member (first op) '(:resynthesise :time-stretch) :test #'eq)))))

(defun %collect-pending-heavy-ops (sound start end)
  "Returns a post-order list of unique uncomputed :WHOLE-BUFFER and
:ANALYSE-LOCAL sound nodes needed to evaluate [START, END) of SOUND."
  (let ((visited (make-hash-table :test #'equal))
        (seen-ops (make-hash-table :test #'eql))
        (result '()))
    (labels ((record-op (s)
               (unless (gethash (sound-id s) seen-ops)
                 (setf (gethash (sound-id s) seen-ops) t)
                 (push s result)))
             (visit-map (s a b)
               (dolist (layer (sound-segment-map s))
                 (dolist (seg layer)
                   (let ((ov-start (max a (pos-segment-out-start seg)))
                         (ov-end (min b (pos-segment-out-end seg))))
                     (when (and (< ov-start ov-end) (pos-segment-source seg))
                       (let* ((src (pos-segment-source seg))
                              (src-frames (sound-frames src))
                              (out-len (- (pos-segment-out-end seg) (pos-segment-out-start seg)))
                              (in-len (- (pos-segment-in-end seg) (pos-segment-in-start seg))))
                         (if (= in-len out-len)
                             (if (pos-segment-reversed-p seg)
                                 (let ((in-a (- (pos-segment-in-end seg)
                                                (- ov-end (pos-segment-out-start seg))))
                                       (in-b (- (pos-segment-in-end seg)
                                                (- ov-start (pos-segment-out-start seg)))))
                                   (visit src (max 0 in-a) (min src-frames in-b)))
                                 (let* ((in-a (+ (pos-segment-in-start seg)
                                                 (- ov-start (pos-segment-out-start seg))))
                                        (in-b (+ in-a (- ov-end ov-start))))
                                   (visit src (max 0 in-a) (min src-frames in-b))))
                             (visit src
                                    (max 0 (pos-segment-in-start seg))
                                    (min src-frames (pos-segment-in-end seg))))))))))
             (visit (s a b)
               (when (and s (< a b))
                 (let ((key (list (sound-id s) a b)))
                   (unless (gethash key visited)
                     (setf (gethash key visited) t)
                     (case (sound-op-kind s)
                       (:root nil)
                       (:local
                        (if (sound-pull-parent-p s)
                            (when (sound-parent s)
                              (visit (sound-parent s) a b))
                            (if (%segment-map-has-source-p (sound-segment-map s))
                                (visit-map s a b)
                                ;; Synthetic :local sound (e.g. freeze/average resynthesis):
                                ;; its segment map drops sources, so follow its declared
                                ;; progress-deps (exact source ranges read), or sound-parent.
                                (if (sound-progress-deps s)
                                    (dolist (dep (cdr (sound-progress-deps s)))
                                      (visit (first dep) (second dep) (third dep)))
                                    (when (sound-parent s)
                                      (visit (sound-parent s) 0 (sound-frames (sound-parent s)))))))
                        (when (and (sound-analysis-fn s) (not (sound-analysis-computed-p s)))
                          (record-op s)))
                       (:analyse-local
                        (if (sound-analysis-computed-p s)
                            (when (and (sound-parent s) (sound-pull-parent-p s))
                              (visit (sound-parent s) a b))
                            (progn
                              (if (sound-progress-deps s)
                                  (dolist (dep (cdr (sound-progress-deps s)))
                                    (visit (first dep) (second dep) (third dep)))
                                  (when (sound-parent s)
                                    (visit (sound-parent s) 0 (sound-frames (sound-parent s)))))
                              (record-op s))))
                       (:whole-buffer
                        (unless (sound-whole-computed-p s)
                          (if (sound-progress-deps s)
                              (dolist (dep (cdr (sound-progress-deps s)))
                                (visit (first dep) (second dep) (third dep)))
                              (when (sound-parent s)
                                (visit (sound-parent s) 0 (sound-frames (sound-parent s)))))
                          (record-op s)))
                       (:remap
                        (visit-map s a b))))))))
      (visit sound start end)
      (nreverse result))))

(defun %pull-whole-buffer (sound start end cancel-check-fn)
  "Computes a :WHOLE-BUFFER sound once and retains the result per version (like
analyses), so results larger than *CACHE-BUDGET-MB* are never recomputed per chunk."
  (%check-cancel cancel-check-fn)
  (let ((stored
          (bt2:with-lock-held ((sound-whole-lock sound))
            (unless (sound-whole-computed-p sound)
              (let* ((*current-cancel-check-fn* (or cancel-check-fn *current-cancel-check-fn*)))
                (%check-cancel *current-cancel-check-fn*)
                (let ((f64 (let ((*in-whole-buffer-dsp* t))
                             (funcall (sound-op-fn sound)
                                      (sound-parent sound)
                                      *current-cancel-check-fn*))))
                  (%check-cancel *current-cancel-check-fn*)
                  (setf (sound-whole-value sound)
                        (channels-f64->storage f64 (sound-format sound))
                        (sound-whole-computed-p sound) t))))
            (sound-whole-value sound))))
    (storage-slice->f64 stored start (- end start))))

(defun %make-monotonic-progress-fn (progress-fn)
  (let ((high 0.0d0))
    (lambda (p)
      (let ((clamped (max high (min 1.0d0 (float p 1.0d0)))))
        (setf high clamped)
        (funcall progress-fn clamped)))))

(defun %scale-progress-fn (outer-pf lo hi)
  (when outer-pf
    (let ((span (- hi lo)))
      (lambda (sub-p)
        (let ((cp (max 0.0d0 (min 1.0d0 (float sub-p 1.0d0)))))
          (funcall outer-pf (+ lo (* span cp))))))))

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
  (let* ((total (- end start))
         (nch (sound-channels sound))
         (cancel-fn (or cancel-check-fn *current-cancel-check-fn*))
         ;; Only a caller that explicitly passes :PROGRESS-FN drives progress;
         ;; nested PULL-FRAMES calls (e.g. pulling a parent inside a whole-buffer
         ;; op or chunk loop) suppress *CURRENT-PROGRESS-FN* so partial/cached
         ;; child pulls never jump the outer progress bar.
         (active-progress (when progress-fn (%make-monotonic-progress-fn progress-fn))))
    (let ((*current-cancel-check-fn* cancel-fn)
          (*current-progress-fn* nil))
      (when (zerop total)
        (%check-cancel cancel-fn)
        (when progress-fn (funcall active-progress 1.0d0))
        (return-from pull-frames (allocate-f64-channels nch 0)))
      ;; Array roots are already in-memory storage; :file and :generator roots
      ;; flow through the chunked LRU-cached loop for caching, progress, and cancellation.
      (when (and (eq (sound-op-kind sound) :root)
                 (eq (first (sound-source sound)) :arrays))
        (%check-cancel cancel-fn)
        (let ((res (%pull-root sound start end)))
          (when progress-fn (funcall active-progress 1.0d0))
          (return-from pull-frames res)))
      ;; When an outermost caller supplies PROGRESS-FN, pre-compute any pending
      ;; :WHOLE-BUFFER and :ANALYSE-LOCAL dependencies in post-order with their
      ;; own dedicated share of the progress range so region-scoped and nested
      ;; operations report smooth progress during their main DSP work.
      (let ((chunk-lo-base 0.0d0))
        (when progress-fn
          (let ((pending (%collect-pending-heavy-ops sound start end)))
            (when pending
              (let* ((k (length pending))
                     (heavy-share (cond
                                    ((eq (sound-op-kind sound) :whole-buffer) 1.0d0)
                                    ((and (sound-analysis-fn sound)
                                          (not (sound-analysis-computed-p sound)))
                                     0.90d0)
                                    ((%heavy-local-sound-p sound)
                                     (/ (float k 1.0d0) (float (1+ k) 1.0d0)))
                                    (t 0.90d0))))
                (loop for op in pending
                      for idx from 0
                      for lo = (* heavy-share (/ (float idx 1.0d0) (float k 1.0d0)))
                      for hi = (* heavy-share (/ (float (1+ idx) 1.0d0) (float k 1.0d0)))
                      do (%check-cancel cancel-fn)
                         (let ((*current-progress-fn* (%scale-progress-fn active-progress lo hi)))
                           (ecase (sound-op-kind op)
                             (:whole-buffer
                              (%pull-whole-buffer op 0 0 cancel-fn))
                             ((:analyse-local :local)
                              (%ensure-analysis op cancel-fn)))
                           (funcall active-progress hi)))
                (setf chunk-lo-base heavy-share)))))
        (when (eq (sound-op-kind sound) :whole-buffer)
          (let* ((*current-progress-fn* active-progress)
                 (res (%pull-whole-buffer sound start end cancel-fn)))
            (when active-progress (funcall active-progress 1.0d0))
            (return-from pull-frames res)))
        ;; Piecewise chunked evaluation for :file/:generator roots, :local, :analyse-local, :remap
        (let* ((csize (max 1 *chunk-frames*))
               (first-chunk (floor start csize))
               (last-chunk (floor (1- end) csize))
               (out (allocate-f64-channels nch total))
               (done 0)
               (sid (sound-id sound))
               (sframes (sound-frames sound))
               (sfmt (sound-format sound))
               (chunk-span (- 1.0d0 chunk-lo-base)))
          (loop for cidx from first-chunk to last-chunk
                do (%check-cancel cancel-fn)
                   (let* ((c-start (* cidx csize))
                          (c-end (min sframes (+ c-start csize)))
                          (ov-start (max start c-start))
                          (ov-end (min end c-end))
                          (ov-len (- ov-end ov-start))
                          (chunk-lo (+ chunk-lo-base (* chunk-span (/ (float done 1.0d0) (float total 1.0d0)))))
                          (chunk-hi (+ chunk-lo-base (* chunk-span (/ (float (+ done ov-len) 1.0d0) (float total 1.0d0)))))
                          (chunk-pf (%scale-progress-fn active-progress chunk-lo chunk-hi))
                          (key (list sid cidx csize))
                          (stored
                            (multiple-value-bind (hit found-p) (cache-get key)
                              (if found-p
                                  hit
                                  (let* ((*current-progress-fn* chunk-pf)
                                         (computed (%compute-chunk-stored sound c-start c-end cancel-fn)))
                                    (%check-cancel cancel-fn)
                                    (cache-put key computed (storage-bytes computed sfmt))
                                    computed))))
                          (src-off (- ov-start c-start))
                          (dst-off (- ov-start start))
                          (slice (storage-slice->f64 stored src-off ov-len)))
                     (dotimes (c nch)
                       (replace (aref out c) (aref slice c)
                                :start1 dst-off :end1 (+ dst-off ov-len)
                                :start2 0 :end2 ov-len))
                     (incf done ov-len)
                     (when active-progress
                       (funcall active-progress chunk-hi))))
          out)))))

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

(defvar *pre-eval-async-hook* nil
  "Optional function of (SOUND) called synchronously on the caller's thread by
EVAL-ASYNC before spawning the background thread (used to pre-load native
libraries such as the harness library safely before concurrent futures start).")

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
    (when *pre-eval-async-hook*
      (funcall *pre-eval-async-hook* sound))
    (start-sound-future
     (lambda (progress-fn cancel-check-fn)
       (pull-frames sound s e
                    :progress-fn progress-fn
                    :cancel-check-fn cancel-check-fn)))))
