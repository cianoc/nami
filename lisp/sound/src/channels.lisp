(in-package #:nami-sound)

;;;; Channel operations: split, merge, remix (matrix), pan, mono & stereo.

(defun split-channels (sound)
  "Splits SOUND into a list of mono SOUNDs, one per channel, evaluated lazily.
Each has the regions that are on its channel.

Examples:
(let ((st (make-sound-from-arrays (list #(1.0d0 2.0d0) #(3.0d0 4.0d0)) :format :f64)))
  (mapcar (lambda (s) (aref (sound-samples s) 0)) (split-channels st)))
=> (#(1.0d0 2.0d0) #(3.0d0 4.0d0))"
  (check-type sound sound)
  (loop for c below (sound-channels sound)
        collect (let ((ch-idx c))
                  (make-local-sound
                   sound (list :split-channel ch-idx)
                   (identity-map sound :kept t :channel-map (vector (list ch-idx)))
                   (lambda (in start end)
                     (declare (ignore start end))
                     (vector (aref in ch-idx)))
                   :channels 1))))

(defun merge-channels (sounds)
  "Combines a non-empty list of SOUNDS (with equal sample rate and frame count)
into a single multi-channel SOUND by stacking their channels in order. Regions
of each sound stay on the channels they came from; a region that is the same on
several channels, as after SPLIT-CHANNELS, becomes one again. Marks, labels and
loops of every sound are kept.

Examples:
(let ((l (make-sound-from-arrays #(1.0d0 2.0d0) :format :f64))
      (r (make-sound-from-arrays #(3.0d0 4.0d0) :format :f64)))
  (sound-channels (merge-channels (list l r))))
=> 2"
  (unless (and (listp sounds) (not (null sounds)))
    (error 'sound-error :message "merge-channels requires a non-empty list of sounds."))
  (let* ((first-s (first sounds))
         (sr (sound-rate first-s))
         (n (sound-frames first-s))
         (total-ch 0))
    (dolist (s sounds)
      (check-type s sound)
      (unless (= (sound-rate s) sr)
        (error 'sound-error :message (format nil "merge-channels: rate mismatch (~D vs ~D)." sr (sound-rate s))))
      (unless (= (sound-frames s) n)
        (error 'sound-error :message (format nil "merge-channels: length mismatch (~D vs ~D)." n (sound-frames s))))
      (incf total-ch (sound-channels s)))
    (make-local-sound
     first-s (list :merge-channels total-ch)
     ;; One layer: the sounds are side by side, not added together.
     (list (loop for s in sounds
                 for first-ch = 0 then next-ch
                 for next-ch = (+ first-ch (sound-channels s))
                 append (%segment s 0 n 0 :kept t
                                  :channel-map (coerce (loop for c below total-ch
                                                             collect (if (< -1 (- c first-ch) (sound-channels s))
                                                                         (list (- c first-ch))
                                                                         :none))
                                                       'vector))))
     (lambda (in-unused start end)
       (declare (ignore in-unused))
       (let ((out (make-array total-ch))
             (dst-c 0))
         (dolist (s sounds out)
           (let ((ch (pull-frames s start end)))
             (dotimes (i (length ch))
               (setf (aref out dst-c) (aref ch i))
               (incf dst-c))))))
     :pull-parent-p nil
     :channels total-ch)))

(defun remix (sound matrix)
  "Remixes SOUND's channels through MATRIX (a non-empty list of output-channel
rows, each a list of linear weights of length (SOUND-CHANNELS SOUND)).

Examples:
(let* ((st (make-sound-from-arrays (list #(1.0d0 0.0d0) #(0.0d0 1.0d0)) :format :f64))
       (swapped (remix st '((0 1) (1 0)))))
  (aref (sound-samples swapped) 0))
=> #(0.0d0 1.0d0)"
  (check-type sound sound)
  (let ((in-ch (sound-channels sound)))
    (unless (and (listp matrix) (not (null matrix))
                 (every (lambda (row) (and (listp row) (= (length row) in-ch))) matrix))
      (error 'sound-error
             :message (format nil "remix: MATRIX must be a non-empty list of rows of length ~D." in-ch)))
    (let* ((out-ch (length matrix))
           (mat (map 'vector (lambda (row)
                               (map 'vector (lambda (w) (float w 1.0d0)) row))
                     matrix)))
      (make-local-sound
       sound (list :remix matrix)
       ;; Values are unchanged if each output is one input at weight 1, or silent.
       (identity-map sound
                     :kept (every (lambda (row)
                                    (let ((used (remove 0.0d0 row :test #'=)))
                                      (or (= 0 (length used))
                                          (and (= 1 (length used)) (= 1.0d0 (aref used 0))))))
                                  mat)
                     :channel-map (map 'vector
                                       (lambda (row)
                                         (loop for w across row
                                               for c from 0
                                               unless (zerop w) collect c))
                                       mat))
       (lambda (in start end)
         (let* ((n (- end start))
                (out (allocate-f64-channels out-ch n)))
           (dotimes (oc out-ch out)
             (let ((row (aref mat oc))
                   (dst (aref out oc)))
               (declare (type (simple-array double-float (*)) dst))
               (dotimes (ic in-ch)
                 (let ((w (aref row ic)))
                   (unless (zerop w)
                     (let ((src (aref in ic)))
                       (declare (type (simple-array double-float (*)) src))
                       (dotimes (i n)
                         (incf (aref dst i) (* w (aref src i))))))))))))
       :channels out-ch))))

(defun pan (sound position &key region (crossfade *default-crossfade*))
  "Equal-power panning of SOUND to stereo. POSITION is a real in [-1, 1]
(-1 hard left, 0 centre, +1 hard right). For mono input, outputs stereo; for
stereo input, applies equal-power balance; for >2 channels, downmixes to stereo
first. Supports :REGION when input is already stereo.

Examples:
(let* ((m (make-sound-from-arrays #(1.0d0 1.0d0) :format :f64))
       (left (pan m -1.0d0)))
  (list (sound-channels left) (round (aref (aref (sound-samples left) 0) 0))
        (round (aref (aref (sound-samples left) 1) 0))))
=> (2 1 0)"
  (check-type sound sound)
  (unless (and (realp position) (<= -1 position 1))
    (error 'sound-error :message (format nil "pan: POSITION must be in [-1, 1], got ~S." position)))
  (if region
      (apply-to-region sound region (lambda (sub) (pan sub position)) :crossfade crossfade)
      (let* ((theta (* (/ pi 4.0d0) (+ 1.0d0 (float position 1.0d0))))
             (gl (cos theta))
             (gr (sin theta)))
        (case (sound-channels sound)
          (1 (remix sound (list (list gl) (list gr))))
          (2 (remix sound (list (list (* gl (sqrt 2.0d0)) 0.0d0)
                                (list 0.0d0 (* gr (sqrt 2.0d0))))))
          (t (pan (to-stereo sound) position))))))

(defun to-mono (sound &key (method :average))
  "Converts SOUND to a 1-channel mono SOUND. METHOD may be :AVERAGE (default,
equal-weight mean of channels), :SUM, :LEFT (channel 0), or :RIGHT (channel 1).

Examples:
(let ((st (make-sound-from-arrays (list #(1.0d0 0.0d0) #(0.0d0 1.0d0)) :format :f64)))
  (aref (sound-samples (to-mono st)) 0))
=> #(0.5d0 0.5d0)"
  (check-type sound sound)
  (let ((nch (sound-channels sound)))
    (when (and (= nch 1) (member method '(:average :sum :left)))
      (return-from to-mono sound))
    (ecase method
      (:average (remix sound (list (make-list nch :initial-element (/ 1.0d0 nch)))))
      (:sum     (remix sound (list (make-list nch :initial-element 1.0d0))))
      (:left    (first (split-channels sound)))
      (:right
       (when (< nch 2)
         (error 'sound-error :message "to-mono :RIGHT requires at least 2 channels."))
       (second (split-channels sound))))))

(defun to-stereo (sound)
  "Converts SOUND to a 2-channel stereo SOUND: duplicates mono to both channels,
returns stereo unchanged, or folds >2 channels evenly into left/right.

Examples:
(let ((m (make-sound-from-arrays #(0.5d0 -0.5d0) :format :f64)))
  (sound-channels (to-stereo m)))
=> 2"
  (check-type sound sound)
  (let ((nch (sound-channels sound)))
    (cond
      ((= nch 2) sound)
      ((= nch 1) (remix sound '((1.0d0) (1.0d0))))
      (t
       (let* ((l-count (ceiling nch 2))
              (r-count (floor nch 2))
              (l-row (loop for c below nch collect (if (evenp c) (/ 1.0d0 l-count) 0.0d0)))
              (r-row (loop for c below nch collect (if (oddp c) (/ 1.0d0 r-count) 0.0d0))))
         (remix sound (list l-row r-row)))))))
