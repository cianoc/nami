(in-package #:nami-sound)

;;;; Region-scoped operation splicing with raised-cosine edge crossfades.
;;;; Default crossfade is 10 ms (*DEFAULT-CROSSFADE* = 0.01d0); :CROSSFADE 0
;;;; disables crossfading cleanly.

(defvar *default-crossfade* 0.01d0
  "Default raised-cosine crossfade duration in seconds (10 ms) at region splice
edges. Pass :CROSSFADE 0 to disable crossfading.

Examples:
(= *default-crossfade* 0.01d0)
=> T")

(declaim (inline %raised-cosine))
(defun %raised-cosine (u)
  "Smooth raised-cosine fade-in weight in [0, 1] for U in [0, 1]."
  (declare (type double-float u))
  (* 0.5d0 (- 1.0d0 (cos (* pi u)))))

(defun %subsound-slice (sound start end)
  "Internal zero-copy slice [START, END) of SOUND, for a step inside %AS-ONE-EDIT."
  (make-remap-sound sound (list :slice start end) (%segment sound start end 0) (- end start)))

(defun %subset-map (nch channels)
  "A channel map that reaches only CHANNELS of NCH."
  (coerce (loop for c below nch collect (if (member c channels) (list c) :none)) 'vector))

(defun apply-to-region (sound region-spec fn &key (crossfade *default-crossfade*))
  "Applies FN (a function taking a SOUND and returning a SOUND) to the region
specified by REGION-SPEC on SOUND, splicing the processed result back into SOUND
with a raised-cosine crossfade of CROSSFADE seconds (or NAMI:SAMPLES; default
*DEFAULT-CROSSFADE* = 10 ms; 0 for no crossfade). When REGION-SPEC is NIL,
applies FN to the whole SOUND.

Whatever FN does counts as one edit. A file loop survives if it's whole in the
result, even if a step in FN cut into it; otherwise it's dropped with one
warning. Edit grouping is dynamic per thread, so steps run in another thread
inside FN settle early as separate edits.

Examples:
(let* ((s (make-sound-from-arrays #(1.0d0 1.0d0 1.0d0 1.0d0) :format :f64))
       (s2 (apply-to-region s (list (nami:samples 1) (nami:samples 3))
                            (lambda (sub)
                              (declare (ignore sub))
                              (make-sound-from-arrays #(0.0d0 0.0d0) :format :f64))
                            :crossfade 0)))
  (aref (sound-samples s2) 0))
=> #(1.0d0 0.0d0 0.0d0 1.0d0)"
  (check-type sound sound)
  (%as-one-edit (sound)
    (if region-spec
        (%apply-to-region sound region-spec fn crossfade)
        (funcall fn sound))))

(defun %apply-to-region (sound region-spec fn crossfade)
  (multiple-value-bind (r-start r-end r-channels) (resolve-region sound region-spec)
    (let* ((sr (sound-rate sound))
           (orig-len (sound-frames sound))
           (nch (sound-channels sound))
           (sub (%subsound-slice sound r-start r-end))
           (processed (funcall fn sub)))
      (unless (soundp processed)
        (error 'sound-error :message (format nil "Region operation must return a SOUND, got ~S." processed)))
      (unless (= (sound-channels processed) nch)
        (error 'sound-error :message (format nil "Region operation changed channel count (~D -> ~D)."
                                             nch (sound-channels processed))))
      (unless (= (sound-rate processed) sr)
        (error 'sound-error :message (format nil "Region operation changed sample rate (~D -> ~D)."
                                             sr (sound-rate processed))))
      (let* ((proc-len (sound-frames processed))
             (delta (- proc-len (- r-end r-start))))
        (when (and r-channels (not (zerop delta)))
          (error 'sound-error
                 :message (format nil "Cannot apply length-changing operation (delta ~D frames) to a channel subset ~S."
                                  delta r-channels)))
        (let* ((tail-len (- orig-len r-end))
               (out-len (+ r-start proc-len tail-len))
               ;; FN may only have changed annotations. Fading between equal
               ;; samples would only add rounding.
               (xf-req (if (%unchanged-audio-p processed sub) 0 (time->frames crossfade sr)))
               (xf (min xf-req (floor proc-len 2)))
               (xf-left (if (> r-start 0) (min xf (- orig-len r-start)) 0))
               (xf-right (if (> tail-len 0) (min xf r-end) 0))
               (target-ch (or r-channels (loop for c below nch collect c)))
               (other-ch (set-difference (loop for c below nch collect c) target-ch))
               ;; The middle comes from PROCESSED, so that annotations FN added or
               ;; removed count. On channels it doesn't reach, regions stay with SOUND.
               (layer (append
                       (%segment sound 0 r-start 0 :kept t)
                       (%segment processed 0 proc-len r-start
                                 :kept (= 0 xf-left xf-right)
                                 :channel-map (when other-ch (%subset-map nch target-ch))
                                 :follow (if other-ch :whole t))
                       (when other-ch
                         (%segment sound r-start r-end r-start
                                   :kept t
                                   :channel-map (%subset-map nch other-ch)
                                   :follow :regions))
                       (%segment sound r-end orig-len (+ r-start proc-len) :kept t))))
          (make-local-sound
           sound
           (list :apply-to-region region-spec (sound-operation processed) :crossfade crossfade)
           (list layer)
           (lambda (in-unused start end)
             (declare (ignore in-unused))
             (let* ((n (- end start))
                    (out (allocate-f64-channels nch n))
                    (p-start r-start)
                    (p-end (+ r-start proc-len)))
               ;; 1. Prefix [0, p-start) from original sound
               (let ((a (max start 0))
                     (b (min end p-start)))
                 (when (< a b)
                   (let ((chunk (pull-frames sound a b)))
                     (dotimes (c nch)
                       (replace (aref out c) (aref chunk c)
                                :start1 (- a start) :end1 (- b start))))))
               ;; 2. Middle [p-start, p-end): processed on target channels,
               ;;    original on untargeted channels, plus separate left/right
               ;;    crossfade reference pulls aligned to r-start and r-end.
               (let ((a (max start p-start))
                     (b (min end p-end)))
                 (when (< a b)
                   (let* ((len (- b a))
                          (proc-chunk (pull-frames processed (- a p-start) (- b p-start)))
                          (untargeted-chunk (when r-channels (pull-frames sound a b)))
                          (la (max a p-start))
                          (lb (min b (+ p-start xf-left)))
                          (left-orig (when (< la lb)
                                       (pull-frames sound
                                                    (+ r-start (- la p-start))
                                                    (+ r-start (- lb p-start)))))
                          (ra (max a (- p-end xf-right)))
                          (rb (min b p-end))
                          (right-orig (when (< ra rb)
                                        (pull-frames sound
                                                     (- r-end (- p-end ra))
                                                     (- r-end (- p-end rb))))))
                     (dotimes (c nch)
                       (let ((dst (aref out c))
                             (pch (aref proc-chunk c))
                             (uch (and untargeted-chunk (aref untargeted-chunk c)))
                             (lch (and left-orig (aref left-orig c)))
                             (rch (and right-orig (aref right-orig c)))
                             (targeted (member c target-ch)))
                         (dotimes (i len)
                           (let* ((pos (+ a i))
                                  (dst-idx (- pos start))
                                  (val (if targeted (aref pch i) (aref uch i))))
                             (when targeted
                               (when (and lch (<= la pos) (< pos lb))
                                 (let* ((u (/ (float (+ 0.5d0 (- pos p-start)) 1.0d0)
                                              (float xf-left 1.0d0)))
                                        (w (%raised-cosine u)))
                                   (setf val (+ (* (- 1.0d0 w) (aref lch (- pos la)))
                                                (* w val)))))
                               (when (and rch (<= ra pos) (< pos rb))
                                 (let* ((u (/ (float (+ 0.5d0 (- pos (- p-end xf-right))) 1.0d0)
                                              (float xf-right 1.0d0)))
                                        (w (%raised-cosine u)))
                                   (setf val (+ (* (- 1.0d0 w) val)
                                                (* w (aref rch (- pos ra))))))))
                             (setf (aref dst dst-idx) val))))))))
               ;; 3. Suffix [p-end, out-len) from original sound [r-end, orig-len)
               (let ((a (max start p-end))
                     (b (min end out-len)))
                 (when (< a b)
                   (let* ((src-a (+ r-end (- a p-end)))
                          (src-b (+ r-end (- b p-end)))
                          (chunk (pull-frames sound src-a src-b)))
                     (dotimes (c nch)
                       (replace (aref out c) (aref chunk c)
                                :start1 (- a start) :end1 (- b start))))))
               out))
           :pull-parent-p nil
           :frames out-len))))))
