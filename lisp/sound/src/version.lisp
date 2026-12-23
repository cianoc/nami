(in-package #:nami-sound)

;;;; Immutable sound versions, metadata, history, snapshots, and change hooks.

(defvar *next-sound-id* 0)
(defvar *sound-id-lock* (bt2:make-lock :name "nami-sound id"))

(defun next-sound-id ()
  (bt2:with-lock-held (*sound-id-lock*)
    (incf *next-sound-id*)))

(defvar *change-hooks* '()
  "List of functions called when a sound version, snapshot, region, or named
sound changes. Each hook is called as (FUNCALL HOOK EVENT-TYPE SOUND &KEY DETAIL).

Examples:
(listp *change-hooks*)
=> T")

(defvar *change-hooks-lock* (bt2:make-lock :name "nami-sound change-hooks"))

(defun add-change-hook (fn)
  "Registers FN in *CHANGE-HOOKS* if not already present. FN is called as
(FUNCALL FN EVENT-TYPE SOUND &KEY DETAIL). Returns FN.

Examples:
(let* ((*change-hooks* nil)
       (fn (lambda (ev s &key detail) (declare (ignore ev s detail)))))
  (add-change-hook fn)
  (length *change-hooks*))
=> 1"
  (check-type fn (or function symbol))
  (bt2:with-lock-held (*change-hooks-lock*)
    (pushnew fn *change-hooks*))
  fn)

(defun remove-change-hook (fn)
  "Removes FN from *CHANGE-HOOKS*. Returns T if FN was present, else NIL.

Examples:
(let* ((*change-hooks* nil)
       (fn (lambda (ev s &key detail) (declare (ignore ev s detail)))))
  (add-change-hook fn)
  (list (remove-change-hook fn) (length *change-hooks*)))
=> (T 0)"
  (bt2:with-lock-held (*change-hooks-lock*)
    (let ((present (and (member fn *change-hooks*) t)))
      (setf *change-hooks* (remove fn *change-hooks*))
      present)))

(defun notify-change (event-type sound &key detail)
  "Invokes all registered *CHANGE-HOOKS* with EVENT-TYPE, SOUND, and DETAIL."
  (let ((hooks (bt2:with-lock-held (*change-hooks-lock*)
                 (copy-list *change-hooks*))))
    (dolist (fn hooks)
      (funcall fn event-type sound :detail detail))))

;;; Storage format conversion helpers

(defun coerce-channel-vector (seq format)
  "Copies SEQ into a fresh (simple-array single-float (*)) for :F32 or
(simple-array double-float (*)) for :F64."
  (let* ((n (length seq))
         (etype (ecase format
                  (:f32 'single-float)
                  (:f64 'double-float)))
         (out (make-array n :element-type etype)))
    (if (eq format :f32)
        (dotimes (i n)
          (setf (aref out i) (float (elt seq i) 1.0f0)))
        (dotimes (i n)
          (setf (aref out i) (float (elt seq i) 1.0d0))))
    out))

(defun copy-plist (plist)
  (copy-list plist))

;;; Immutable sound version structure

(defstruct (sound (:constructor %make-sound)
                  (:predicate soundp))
  "An immutable version of an audio sound. Each operation returns a new SOUND
whose SOUND-PARENT is the input version; nothing is mutated in place.

Examples:
(soundp (make-sound-from-arrays #(0.0d0 0.5d0 -0.5d0)))
=> T"
  (id (next-sound-id) :type (integer 1) :read-only t)
  (frames 0 :type (integer 0) :read-only t)
  (rate 48000 :type (integer 1) :read-only t)
  (channels 1 :type (integer 1) :read-only t)
  (format :f32 :type (member :f32 :f64) :read-only t)
  (parent nil :read-only t)
  (operation nil :read-only t)
  (metadata nil :read-only t)
  (regions nil :read-only t)
  (marks nil :read-only t)
  (labels nil :read-only t)
  (snapshot-name nil :read-only t)
  ;; Internal evaluation fields (used by Task 3's lazy evaluator)
  (op-kind :root :type (member :root :local :analyse-local :remap :whole-buffer) :read-only t)
  (pull-parent-p t :type boolean :read-only t)
  (exact-pcm-bits nil :read-only t)
  (dither-none-bits nil :read-only t)
  (loop-tracks nil :read-only t)
  (source nil :read-only t)
  (op-fn nil :read-only t)
  (position-map nil :read-only t)
  (analysis-fn nil :read-only t)
  (analysis-lock (bt2:make-lock :name "sound analysis") :read-only t)
  (analysis-computed-p nil)
  (analysis-value nil)
  (whole-lock (bt2:make-lock :name "sound whole-buffer") :read-only t)
  (whole-computed-p nil)
  (whole-value nil))

(defmethod print-object ((s sound) stream)
  (print-unreadable-object (s stream :type t :identity nil)
    (format stream "#~D ~Dch ~DHz ~D frames (~,3Fs)~@[ ~S~]~@[ [~S]~]"
            (sound-id s)
            (sound-channels s)
            (sound-rate s)
            (sound-frames s)
            (float (sound-duration s) 1.0d0)
            (sound-format s)
            (sound-snapshot-name s))))

(setf (documentation 'soundp 'function)
      "Returns T if OBJECT is a SOUND, else NIL.

Examples:
(list (soundp (make-sound-from-arrays #(0 1))) (soundp 42))
=> (T NIL)"
      (documentation 'sound-frames 'function)
      "Returns the number of sample frames in SOUND (a non-negative integer).

Examples:
(sound-frames (make-sound-from-arrays #(0 0.5 0 -0.5)))
=> 4"
      (documentation 'sound-rate 'function)
      "Returns the sample rate of SOUND in Hz (a positive integer).

Examples:
(sound-rate (make-sound-from-arrays #(0 0) :sample-rate 44100))
=> 44100"
      (documentation 'sound-channels 'function)
      "Returns the number of audio channels in SOUND (a positive integer).

Examples:
(sound-channels (make-sound-from-arrays (list #(0 1) #(1 0))))
=> 2"
      (documentation 'sound-format 'function)
      "Returns the storage format of SOUND, either :F32 (default) or :F64.

Examples:
(sound-format (make-sound-from-arrays #(0 1) :format :f64))
=> :F64"
      (documentation 'sound-parent 'function)
      "Returns the parent SOUND version that produced SOUND, or NIL for a root sound.

Examples:
(sound-parent (make-sound-from-arrays #(0 1)))
=> NIL"
      (documentation 'sound-operation 'function)
      "Returns the operation descriptor (a list or keyword) that produced SOUND.

Examples:
(sound-operation (make-sound-from-arrays #(0 1)))
=> (:SOURCE :ARRAY)"
      (documentation 'sound-metadata 'function)
      "Returns the metadata property list of SOUND (file metadata, markers, etc.).

Examples:
(sound-metadata (make-sound-from-arrays #(0 1) :metadata '(:title \"tone\")))
=> (:TITLE \"tone\")"
      (documentation 'sound-regions 'function)
      "Returns the list of regions attached to SOUND.

Examples:
(sound-regions (make-sound-from-arrays #(0 1)))
=> NIL"
      (documentation 'sound-marks 'function)
      "Returns the list of marks attached to SOUND.

Examples:
(sound-marks (make-sound-from-arrays #(0 1)))
=> NIL"
      (documentation 'sound-labels 'function)
      "Returns the list of labels attached to SOUND.

Examples:
(sound-labels (make-sound-from-arrays #(0 1)))
=> NIL"
      (documentation 'sound-snapshot-name 'function)
      "Returns the snapshot name of SOUND if created by SNAPSHOT, else NIL.

Examples:
(sound-snapshot-name (snapshot (make-sound-from-arrays #(0 1)) :orig))
=> :ORIG")

(defun sound-duration (sound)
  "Returns the exact duration of SOUND in seconds as a rational number.

Examples:
(sound-duration (make-sound-from-arrays (make-array 24000 :initial-element 0) :sample-rate 48000))
=> 1/2"
  (check-type sound sound)
  (/ (sound-frames sound) (sound-rate sound)))

(defun make-sound-from-arrays (channels &key (sample-rate 48000) (format :f32)
                                          metadata regions marks labels)
  "Creates an immutable root SOUND from CHANNELS. CHANNELS may be a single
1D sequence (mono) or a non-empty list of equal-length 1D sequences (one per
channel). Data is copied into :F32 (default) or :F64 storage so later mutation
of the caller's arrays does not affect the sound.

Examples:
(let ((s (make-sound-from-arrays (list #(0.0 0.5) #(0.5 0.0)) :sample-rate 48000)))
  (list (sound-channels s) (sound-frames s) (sound-rate s)))
=> (2 2 48000)"
  (check-type sample-rate (integer 1))
  (unless (member format '(:f32 :f64))
    (error 'sound-error :message (format nil "Storage format must be :F32 or :F64, got ~S." format)))
  (let* ((chan-list (cond
                      ((and (listp channels) (not (null channels))
                            (every (lambda (x) (or (vectorp x) (listp x))) channels))
                       channels)
                      ((vectorp channels)
                       (list channels))
                      (t
                       (error 'sound-error
                              :message (format nil "CHANNELS must be a vector or non-empty list of sequences, got ~S."
                                               channels)))))
         (n-frames (length (first chan-list))))
    (dolist (ch (rest chan-list))
      (unless (= (length ch) n-frames)
        (error 'sound-error
               :message (format nil "All channels must have equal length (~D vs ~D)."
                                n-frames (length ch)))))
    (let* ((copied (map 'vector (lambda (ch) (coerce-channel-vector ch format)) chan-list))
           (s (%make-sound :frames n-frames
                           :rate sample-rate
                           :channels (length chan-list)
                           :format format
                           :parent nil
                           :operation '(:source :array)
                           :metadata (copy-plist metadata)
                           :regions (copy-list regions)
                           :marks (copy-list marks)
                           :labels (copy-list labels)
                           :op-kind :root
                           :source (list :arrays copied))))
      (notify-change :created s :detail '(:source :array))
      s)))

;;; History, undo, snapshot, and comparison

(defun undo (sound &optional (steps 1))
  "Returns the ancestor version STEPS back from SOUND (default 1). Signals
SOUND-ERROR with a USE-VALUE restart if SOUND has fewer than STEPS ancestors.

Examples:
(let* ((s0 (make-sound-from-arrays #(0 1)))
       (s1 (snapshot s0 :v1)))
  (eq (undo s1) s0))
=> T"
  (check-type sound sound)
  (check-type steps (integer 0))
  (let ((cur sound))
    (dotimes (i steps cur)
      (let ((p (sound-parent cur)))
        (unless p
          (return-from undo
            (restart-case
                (error 'sound-error
                       :message (format nil "Cannot undo ~D step~:P: reached root version after ~D step~:P."
                                        steps i))
              (use-value (v)
                :report "Return a replacement sound."
                v))))
        (setf cur p)))))

(defun history (sound)
  "Returns the list of SOUND versions from the root version to SOUND, oldest first.

Examples:
(let* ((s0 (make-sound-from-arrays #(0 1)))
       (s1 (snapshot s0 :v1)))
  (length (history s1)))
=> 2"
  (check-type sound sound)
  (let ((acc '()))
    (loop for cur = sound then (sound-parent cur)
          while cur
          do (push cur acc))
    acc))

(defun snapshot (sound name)
  "Returns a new immutable SOUND version tagged with NAME (a symbol or string),
with SOUND as its parent. Creating the snapshot does not copy or render audio;
when pulled, the snapshot caches its own chunks under the LRU budget.

Examples:
(let* ((s0 (make-sound-from-arrays #(0 1)))
       (s1 (snapshot s0 :before-edit)))
  (list (sound-snapshot-name s1) (eq (sound-parent s1) s0)))
=> (:BEFORE-EDIT T)"
  (check-type sound sound)
  (let ((s (%make-sound :frames (sound-frames sound)
                        :rate (sound-rate sound)
                        :channels (sound-channels sound)
                        :format (sound-format sound)
                        :parent sound
                        :operation (list :snapshot name)
                        :metadata (copy-plist (sound-metadata sound))
                        :regions (copy-list (sound-regions sound))
                        :marks (copy-list (sound-marks sound))
                        :labels (copy-list (sound-labels sound))
                        :snapshot-name name
                        :exact-pcm-bits (sound-exact-pcm-bits sound)
                        :dither-none-bits (sound-dither-none-bits sound)
                        :loop-tracks (sound-loop-tracks sound)
                        :op-kind :local
                        :op-fn (lambda (buf start end)
                                 (declare (ignore start end))
                                 buf))))
    (notify-change :snapshot s :detail name)
    s))

(defun find-snapshot (sound name)
  "Searches SOUND's history for the most recent version tagged NAME by SNAPSHOT.
Returns that SOUND version, or NIL if not found.

Examples:
(let* ((s0 (make-sound-from-arrays #(0 1)))
       (s1 (snapshot s0 :base))
       (s2 (snapshot s1 :next)))
  (eq (find-snapshot s2 :base) s1))
=> T"
  (check-type sound sound)
  (loop for cur = sound then (sound-parent cur)
        while cur
        when (equal (sound-snapshot-name cur) name)
          return cur))

;;; Internal hook filled in by Task 3's evaluator so compare-sounds works
;;; on both root array sounds (Task 2) and arbitrary lazy chains (Task 3+).
(defvar *%pull-frames-fn* nil)

(defun %root-or-pull-channels (sound start end)
  (if *%pull-frames-fn*
      (funcall *%pull-frames-fn* sound start end)
      ;; Fallback before Task 3's evaluator is loaded: walk snapshot parents to array root.
      (let ((cur sound))
        (loop while (and (sound-parent cur) (eq (first (sound-operation cur)) :snapshot))
              do (setf cur (sound-parent cur)))
        (unless (and (eq (sound-op-kind cur) :root)
                     (eq (first (sound-source cur)) :arrays))
          (error 'sound-error :message "Evaluator not loaded for non-array sound."))
        (let* ((arrs (second (sound-source cur)))
               (n (- end start))
               (nch (length arrs))
               (out (make-array nch)))
          (dotimes (c nch out)
            (let ((src (aref arrs c))
                  (dst (make-array n :element-type 'double-float)))
              (dotimes (i n)
                (setf (aref dst i) (float (aref src (+ start i)) 1.0d0)))
              (setf (aref out c) dst)))))))

(defun compare-sounds (a b)
  "Compares two SOUND versions A and B and returns a property list describing
their structural and sample differences: :SAME-RATE-P, :SAME-CHANNELS-P,
:SAME-FRAMES-P, :FRAMES-DIFF, :MAX-ABS-DIFF, and :RMS-DIFF. Sample diffs are
computed over the overlapping prefix when rates and channel counts match, or
NIL otherwise.

Examples:
(let* ((s1 (make-sound-from-arrays #(0.0 0.5 -0.5)))
       (s2 (make-sound-from-arrays #(0.0 0.5 -0.5))))
  (getf (compare-sounds s1 s2) :max-abs-diff))
=> 0.0d0"
  (check-type a sound)
  (check-type b sound)
  (let* ((same-rate (= (sound-rate a) (sound-rate b)))
         (same-ch (= (sound-channels a) (sound-channels b)))
         (same-frames (= (sound-frames a) (sound-frames b)))
         (frames-diff (- (sound-frames b) (sound-frames a)))
         (max-abs nil)
         (rms nil))
    (when (and same-rate same-ch)
      (let ((n (min (sound-frames a) (sound-frames b)))
            (nch (sound-channels a)))
        (if (zerop n)
            (setf max-abs 0.0d0 rms 0.0d0)
            (let ((ca (%root-or-pull-channels a 0 n))
                  (cb (%root-or-pull-channels b 0 n))
                  (m 0.0d0)
                  (sum-sq 0.0d0))
              (dotimes (c nch)
                (let ((va (aref ca c))
                      (vb (aref cb c)))
                  (dotimes (i n)
                    (let ((d (abs (- (aref va i) (aref vb i)))))
                      (when (> d m) (setf m d))
                      (incf sum-sq (* d d))))))
              (setf max-abs m
                    rms (sqrt (/ sum-sq (* n nch))))))))
    (list :same-rate-p same-rate
          :same-channels-p same-ch
          :same-frames-p same-frames
          :frames-diff frames-diff
          :max-abs-diff max-abs
          :rms-diff rms)))
