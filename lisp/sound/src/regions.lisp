(in-package #:nami-sound)

;;;; Selections, regions, marks, labels, Audacity label I/O, silence regions,
;;;; file-marker import, and position-map-driven annotation tracking.

;;; Unique annotation identity generator (preserved across position-map propagation)
(defvar *annotation-id-lock* (bt2:make-lock :name "nami-sound annotation-id"))
(defvar *next-annotation-id* 0)

(defun %next-annotation-id ()
  (bt2:with-lock-held (*annotation-id-lock*)
    (incf *next-annotation-id*)))

;;; Immutable annotation structs

(defstruct (selection (:constructor %make-selection)
                      (:predicate selection-p))
  "A frame span [START, END) with optional CHANNELS list (NIL means all channels).

Examples:
(let ((sel (make-selection 0 48000)))
  (list (selection-start sel) (selection-end sel)))
=> (0 48000)"
  (start 0 :type (integer 0) :read-only t)
  (end 0 :type (integer 0) :read-only t)
  (channels nil :read-only t))

(setf (documentation 'selection-p 'function)
      "Returns T if OBJECT is a SELECTION, else NIL.

Examples:
(selection-p (make-selection 0 100))
=> T"
      (documentation 'selection-start 'function)
      "Returns the start frame (integer) of SELECTION.

Examples:
(selection-start (make-selection 10 20))
=> 10"
      (documentation 'selection-end 'function)
      "Returns the end frame (integer) of SELECTION.

Examples:
(selection-end (make-selection 10 20))
=> 20"
      (documentation 'selection-channels 'function)
      "Returns the channel index list of SELECTION, or NIL for all channels.

Examples:
(selection-channels (make-selection 0 10 :channels '(0)))
=> (0)")

(defun make-selection (start end &key channels)
  "Constructs a SELECTION over integer frames [START, END) with optional CHANNELS.
Signals INVALID-REGION if START > END or any index is negative.

Examples:
(selection-end (make-selection 100 500 :channels '(0 1)))
=> 500"
  (unless (and (integerp start) (integerp end) (<= 0 start end))
    (error 'invalid-region
           :region-spec (list start end)
           :message (format nil "Selection [~S, ~S) must satisfy 0 <= start <= end." start end)))
  (%make-selection :start start :end end :channels (copy-list channels)))

(defstruct (region (:constructor %make-region)
                   (:predicate region-p))
  "A named frame span [START, END) stored with a SOUND, with optional CHANNELS and TEXT.

Examples:
(let ((r (make-region :verse 0 48000 :text \"Verse 1\")))
  (list (region-name r) (region-start r) (region-end r)))
=> (:VERSE 0 48000)"
  (id 0 :type integer :read-only t)
  (name nil :read-only t)
  (start 0 :type (integer 0) :read-only t)
  (end 0 :type (integer 0) :read-only t)
  (channels nil :read-only t)
  (text nil :read-only t))

(setf (documentation 'region-p 'function)
      "Returns T if OBJECT is a REGION, else NIL.

Examples:
(region-p (make-region :a 0 10))
=> T"
      (documentation 'region-name 'function)
      "Returns the name (symbol or string) of REGION.

Examples:
(region-name (make-region :intro 0 100))
=> :INTRO"
      (documentation 'region-start 'function)
      "Returns the start frame (integer) of REGION.

Examples:
(region-start (make-region :intro 50 100))
=> 50"
      (documentation 'region-end 'function)
      "Returns the end frame (integer) of REGION.

Examples:
(region-end (make-region :intro 50 100))
=> 100"
      (documentation 'region-channels 'function)
      "Returns the channel list of REGION, or NIL for all channels.

Examples:
(region-channels (make-region :intro 0 10 :channels '(1)))
=> (1)"
      (documentation 'region-text 'function)
      "Returns the optional descriptive text of REGION, or NIL.

Examples:
(region-text (make-region :intro 0 10 :text \"opening\"))
=> \"opening\"")

(defun make-region (name start end &key channels text)
  "Constructs a named REGION over integer frames [START, END).

Examples:
(region-name (make-region :chorus 100 200))
=> :CHORUS"
  (unless (and (integerp start) (integerp end) (<= 0 start end))
    (error 'invalid-region
           :region-spec (list name start end)
           :message (format nil "Region ~S [~S, ~S) must satisfy 0 <= start <= end." name start end)))
  (%make-region :id (%next-annotation-id)
                :name name :start start :end end :channels (copy-list channels) :text text))

(defstruct (mark (:constructor %make-mark)
                 (:predicate mark-p))
  "A named single-frame position stored with a SOUND.

Examples:
(let ((m (make-mark :hit 1200 :text \"snare\")))
  (list (mark-name m) (mark-position m)))
=> (:HIT 1200)"
  (id 0 :type integer :read-only t)
  (name nil :read-only t)
  (position 0 :type (integer 0) :read-only t)
  (text nil :read-only t))

(setf (documentation 'mark-p 'function)
      "Returns T if OBJECT is a MARK, else NIL.

Examples:
(mark-p (make-mark :m 0))
=> T"
      (documentation 'mark-name 'function)
      "Returns the name of MARK.

Examples:
(mark-name (make-mark :hit 10))
=> :HIT"
      (documentation 'mark-position 'function)
      "Returns the integer frame position of MARK.

Examples:
(mark-position (make-mark :hit 10))
=> 10"
      (documentation 'mark-text 'function)
      "Returns the optional text of MARK, or NIL.

Examples:
(mark-text (make-mark :hit 10 :text \"kick\"))
=> \"kick\"")

(defun make-mark (name position &key text)
  "Constructs a named MARK at integer frame POSITION.

Examples:
(mark-position (make-mark :onset 440))
=> 440"
  (unless (and (integerp position) (>= position 0))
    (error 'invalid-region
           :region-spec (list name position)
           :message (format nil "Mark ~S position ~S must be a non-negative integer." name position)))
  (%make-mark :id (%next-annotation-id) :name name :position position :text text))

(defstruct (label (:constructor %make-label)
                  (:predicate label-p)
                  (:conc-name label-))
  "A named label attached to a SOUND, spanning [START, END) (point label when
START = END) with descriptive TEXT.

Examples:
(let ((l (make-label :note 100 :end 200 :text \"A4\")))
  (list (label-name l) (label-start l) (label-end l) (label-text l)))
=> (:NOTE 100 200 \"A4\")"
  (id 0 :type integer :read-only t)
  (name nil :read-only t)
  (start 0 :type (integer 0) :read-only t)
  (end 0 :type (integer 0) :read-only t)
  (text "" :read-only t))

(setf (documentation 'label-p 'function)
      "Returns T if OBJECT is a LABEL, else NIL.

Examples:
(label-p (make-label :l 0 :text \"hi\"))
=> T"
      (documentation 'label-name 'function)
      "Returns the name of LABEL.

Examples:
(label-name (make-label :a 0))
=> :A"
      (documentation 'label-start 'function)
      "Returns the start frame (integer) of LABEL.

Examples:
(label-start (make-label :a 10 :end 20))
=> 10"
      (documentation 'label-end 'function)
      "Returns the end frame (integer) of LABEL.

Examples:
(label-end (make-label :a 10 :end 20))
=> 20"
      (documentation 'label-text 'function)
      "Returns the text string of LABEL.

Examples:
(label-text (make-label :a 10 :text \"downbeat\"))
=> \"downbeat\"")

(defun make-label (name start &key (end start) (text ""))
  "Constructs a LABEL from integer frame START to END (default START) with TEXT.

Examples:
(label-text (make-label :p 100 :text \"drop\"))
=> \"drop\""
  (unless (and (integerp start) (integerp end) (<= 0 start end))
    (error 'invalid-region
           :region-spec (list name start end)
           :message (format nil "Label ~S [~S, ~S) must satisfy 0 <= start <= end." name start end)))
  (%make-label :id (%next-annotation-id) :name name :start start :end end :text (or text "")))

;;; Resolving region specs against a sound

(defun %validate-channels (channels nch spec)
  (when channels
    (dolist (c channels)
      (unless (and (integerp c) (<= 0 c (1- nch)))
        (error 'invalid-region
               :region-spec spec
               :message (format nil "Channel ~S out of range [0, ~D)." c nch))))))

(defun resolve-region (sound region-spec)
  "Resolves REGION-SPEC against SOUND and returns (VALUES START-FRAME END-FRAME CHANNELS).
REGION-SPEC may be:
- NIL (the whole sound);
- a SELECTION or REGION struct;
- a 2-element list (START END) where each element is seconds or (NAMI:SAMPLES n);
- a symbol or string naming a region in (SOUND-REGIONS SOUND).
Signals INVALID-REGION with a USE-VALUE restart if invalid or not found.

Examples:
(let ((s (make-sound-from-arrays (make-array 48000 :initial-element 0.0) :sample-rate 48000)))
  (multiple-value-list (resolve-region s '(0 1/2))))
=> (0 24000 NIL)"
  (check-type sound sound)
  (let ((n (sound-frames sound))
        (sr (sound-rate sound))
        (nch (sound-channels sound)))
    (loop
      (cond
        ((null region-spec)
         (return (values 0 n nil)))
        ((selection-p region-spec)
         (let ((a (selection-start region-spec))
               (b (selection-end region-spec))
               (ch (selection-channels region-spec)))
           (restart-case
               (progn
                 (unless (<= 0 a b n)
                   (error 'invalid-region :region-spec region-spec
                                          :message (format nil "Selection [~D, ~D) exceeds ~D frames." a b n)))
                 (%validate-channels ch nch region-spec)
                 (return (values a b ch)))
             (use-value (v) (setf region-spec v)))))
        ((region-p region-spec)
         (let ((a (region-start region-spec))
               (b (region-end region-spec))
               (ch (region-channels region-spec)))
           (restart-case
               (progn
                 (unless (<= 0 a b n)
                   (error 'invalid-region :region-spec region-spec
                                          :message (format nil "Region [~D, ~D) exceeds ~D frames." a b n)))
                 (%validate-channels ch nch region-spec)
                 (return (values a b ch)))
             (use-value (v) (setf region-spec v)))))
        ((and (listp region-spec) (= (length region-spec) 2))
         (let ((a (time->frames (first region-spec) sr))
               (b (time->frames (second region-spec) sr)))
           (if (<= 0 a b n)
               (return (values a b nil))
               (restart-case
                   (error 'invalid-region :region-spec region-spec
                                          :message (format nil "Span [~D, ~D) invalid for ~D frames." a b n))
                 (use-value (v) (setf region-spec v))))))
        ((or (symbolp region-spec) (stringp region-spec))
         (let ((found (find-region sound region-spec)))
           (if found
               (return (values (region-start found) (region-end found) (region-channels found)))
               (restart-case
                   (error 'invalid-region :region-spec region-spec
                                          :message (format nil "No region named ~S on sound." region-spec))
                 (use-value (v) (setf region-spec v))))))
        (t
         (restart-case
             (error 'invalid-region :region-spec region-spec
                                    :message (format nil "Unrecognised region specification ~S." region-spec))
           (use-value (v) (setf region-spec v))))))))

;;; Immutable annotation attachment helpers

(defun %with-annotations (sound operation &key (regions (sound-regions sound))
                                               (marks (sound-marks sound))
                                               (labels (sound-labels sound)))
  (let ((s (make-local-sound sound operation
                             (lambda (in start end)
                               (declare (ignore start end))
                               in)
                             :regions regions
                             :marks marks
                             :labels labels
                             :exact-pcm-bits (sound-exact-pcm-bits sound))))
    (notify-change :annotations s :detail operation)
    s))

(defun find-region (sound name)
  "Returns the first REGION named NAME in SOUND, or NIL if not found.

Examples:
(let* ((s (make-sound-from-arrays (make-array 100 :initial-element 0.0)))
       (s2 (add-region s :a (nami:samples 10) (nami:samples 50))))
  (region-end (find-region s2 :a)))
=> 50"
  (check-type sound sound)
  (find name (sound-regions sound) :key #'region-name :test #'equal))

(defun add-region (sound name start end &key channels text)
  "Returns a new SOUND version with a named REGION [START, END) attached.
START and END may be seconds or (NAMI:SAMPLES n).

Examples:
(let* ((s (make-sound-from-arrays (make-array 100 :initial-element 0.0)))
       (s2 (add-region s :hit (nami:samples 10) (nami:samples 40))))
  (length (sound-regions s2)))
=> 1"
  (check-type sound sound)
  (let* ((sr (sound-rate sound))
         (a (time->frames start sr))
         (b (time->frames end sr)))
    (unless (<= 0 a b (sound-frames sound))
      (error 'invalid-region :region-spec (list name start end)
                             :message (format nil "Region [~D, ~D) out of bounds for ~D frames."
                                              a b (sound-frames sound))))
    (%validate-channels channels (sound-channels sound) (list name start end))
    (let ((r (make-region name a b :channels channels :text text)))
      (%with-annotations sound (list :add-region name a b)
                         :regions (append (sound-regions sound) (list r))))))

(defun remove-region (sound name)
  "Returns a new SOUND version with all regions named NAME removed.

Examples:
(let* ((s (add-region (make-sound-from-arrays (make-array 100 :initial-element 0.0))
                      :a (nami:samples 0) (nami:samples 10)))
       (s2 (remove-region s :a)))
  (length (sound-regions s2)))
=> 0"
  (check-type sound sound)
  (%with-annotations sound (list :remove-region name)
                     :regions (remove name (sound-regions sound) :key #'region-name :test #'equal)))

(defun find-mark (sound name)
  "Returns the first MARK named NAME in SOUND, or NIL if not found.

Examples:
(let* ((s (add-mark (make-sound-from-arrays (make-array 100 :initial-element 0.0))
                    :m (nami:samples 25))))
  (mark-position (find-mark s :m)))
=> 25"
  (check-type sound sound)
  (find name (sound-marks sound) :key #'mark-name :test #'equal))

(defun add-mark (sound name position &key text)
  "Returns a new SOUND version with a named MARK at POSITION (seconds or NAMI:SAMPLES).

Examples:
(let ((s (add-mark (make-sound-from-arrays (make-array 100 :initial-element 0.0))
                   :hit (nami:samples 12))))
  (length (sound-marks s)))
=> 1"
  (check-type sound sound)
  (let ((pos (time->frames position (sound-rate sound))))
    (unless (<= 0 pos (sound-frames sound))
      (error 'invalid-region :region-spec (list name position)
                             :message (format nil "Mark ~D out of bounds for ~D frames."
                                              pos (sound-frames sound))))
    (%with-annotations sound (list :add-mark name pos)
                       :marks (append (sound-marks sound) (list (make-mark name pos :text text))))))

(defun remove-mark (sound name)
  "Returns a new SOUND version with all marks named NAME removed.

Examples:
(let* ((s (add-mark (make-sound-from-arrays (make-array 100 :initial-element 0.0))
                    :m (nami:samples 10)))
       (s2 (remove-mark s :m)))
  (length (sound-marks s2)))
=> 0"
  (check-type sound sound)
  (%with-annotations sound (list :remove-mark name)
                     :marks (remove name (sound-marks sound) :key #'mark-name :test #'equal)))

(defun find-label (sound name)
  "Returns the first SOUND-LABEL named NAME in SOUND, or NIL if not found.

Examples:
(let ((s (add-label (make-sound-from-arrays (make-array 100 :initial-element 0.0))
                    :l (nami:samples 10) :end (nami:samples 30) :text \"part\")))
  (label-text (find-label s :l)))
=> \"part\""
  (check-type sound sound)
  (find name (sound-labels sound) :key #'label-name :test #'equal))

(defun add-label (sound name start &key (end start) (text ""))
  "Returns a new SOUND version with a SOUND-LABEL spanning [START, END) attached.

Examples:
(let ((s (add-label (make-sound-from-arrays (make-array 100 :initial-element 0.0))
                    :l (nami:samples 5) :text \"click\")))
  (length (sound-labels s)))
=> 1"
  (check-type sound sound)
  (let* ((sr (sound-rate sound))
         (a (time->frames start sr))
         (b (time->frames end sr)))
    (unless (<= 0 a b (sound-frames sound))
      (error 'invalid-region :region-spec (list name start end)
                             :message (format nil "Label [~D, ~D) out of bounds for ~D frames."
                                              a b (sound-frames sound))))
    (%with-annotations sound (list :add-label name a b)
                       :labels (append (sound-labels sound)
                                       (list (make-label name a :end b :text text))))))

(defun remove-label (sound name)
  "Returns a new SOUND version with all labels named NAME removed.

Examples:
(let* ((s (add-label (make-sound-from-arrays (make-array 100 :initial-element 0.0))
                     :l (nami:samples 5) :text \"x\"))
       (s2 (remove-label s :l)))
  (length (sound-labels s2)))
=> 0"
  (check-type sound sound)
  (%with-annotations sound (list :remove-label name)
                     :labels (remove name (sound-labels sound) :key #'label-name :test #'equal)))

;;; Regions from file markers, silence, and Audacity label files

(defun regions-from-markers (sound)
  "Converts file cue/BWF markers in (SOUND-METADATA SOUND) into marks and
labels on a new SOUND version.

Examples:
(let* ((s (make-sound-from-arrays (make-array 100 :initial-element 0.0)
                                  :metadata '(:markers ((:position 20 :name \"m1\")))))
       (s2 (regions-from-markers s)))
  (mark-position (first (sound-marks s2))))
=> 20"
  (check-type sound sound)
  (let* ((raw (getf (sound-metadata sound) :markers))
         (n (sound-frames sound))
         (new-marks (copy-list (sound-marks sound)))
         (new-labels (copy-list (sound-labels sound))))
    (loop for idx from 0
          for entry in raw
          for pos = (getf entry :position)
          for raw-name = (getf entry :name)
          for label-name = (if (and raw-name (plusp (length raw-name)))
                               raw-name
                               (format nil "marker-~D" idx))
          when (and (integerp pos) (<= 0 pos n))
            do (setf new-marks (append new-marks (list (make-mark label-name pos :text label-name)))
                     new-labels (append new-labels (list (make-label label-name pos :end pos :text label-name)))))
    (%with-annotations sound '(:regions-from-markers)
                       :marks new-marks :labels new-labels)))

(defun regions-from-silence (sound &key (threshold-db -50.0d0) (min-silence 0.1d0)
                                     (min-region 0.05d0) (prefix "region-"))
  "Detects non-silent segments separated by silences below THRESHOLD-DB lasting
at least MIN-SILENCE seconds, keeping segments at least MIN-REGION seconds long.
Returns a new SOUND version with those regions attached.

Examples:
(let* ((arr (make-array 4800 :element-type 'double-float :initial-element 0.0d0)))
  (loop for i from 500 below 1500 do (setf (aref arr i) 0.5d0))
  (loop for i from 3000 below 4000 do (setf (aref arr i) 0.5d0))
  (let* ((s (make-sound-from-arrays arr :sample-rate 48000 :format :f64))
         (s2 (regions-from-silence s :min-silence 0.01d0 :min-region 0.01d0)))
    (length (sound-regions s2))))
=> 2"
  (check-type sound sound)
  (let* ((sr (sound-rate sound))
         (n (sound-frames sound))
         (nch (sound-channels sound))
         (thresh (expt 10.0d0 (/ (float threshold-db 1.0d0) 20.0d0)))
         (min-sil-frames (max 1 (time->frames min-silence sr)))
         (min-reg-frames (max 1 (time->frames min-region sr)))
         (ch (pull-frames sound 0 n))
         (segments '())
         (in-sound nil)
         (reg-start 0)
         (sil-run 0))
    (dotimes (i n)
      (let ((amp 0.0d0))
        (dotimes (c nch)
          (let ((a (abs (aref (aref ch c) i))))
            (when (> a amp) (setf amp a))))
        (if (>= amp thresh)
            (progn
              (unless in-sound
                (setf in-sound t reg-start i))
              (setf sil-run 0))
            (when in-sound
              (incf sil-run)
              (when (>= sil-run min-sil-frames)
                (let ((reg-end (1+ (- i sil-run))))
                  (when (>= (- reg-end reg-start) min-reg-frames)
                    (push (cons reg-start reg-end) segments)))
                (setf in-sound nil sil-run 0))))))
    (when in-sound
      (let ((reg-end (- n sil-run)))
        (when (>= (- reg-end reg-start) min-reg-frames)
          (push (cons reg-start reg-end) segments))))
    (let ((new-regs
            (loop for idx from 1
                  for (a . b) in (nreverse segments)
                  collect (make-region (format nil "~A~D" prefix idx) a b))))
      (%with-annotations sound (list :regions-from-silence threshold-db min-silence min-region)
                         :regions (append (sound-regions sound) new-regs)))))

(defun %parse-double (str)
  (let ((*read-eval* nil))
    (let ((v (read-from-string (string-trim '(#\Space #\Tab #\Return) str))))
      (unless (realp v)
        (error 'sound-io-error :message (format nil "Expected number in label file, got ~S." str)))
      (float v 1.0d0))))

(defun %split-tabs (line)
  (let ((parts '()) (start 0) (len (length line)))
    (loop for pos = (position #\Tab line :start start)
          do (push (subseq line start (or pos len)) parts)
             (if pos (setf start (1+ pos)) (return (nreverse parts))))))

(defun import-audacity-labels (sound path)
  "Imports an Audacity tab-separated label file (start<TAB>end<TAB>text in
seconds) from PATH and returns a new SOUND version with the imported regions,
marks, and labels attached.

Examples:
(let* ((tmp (merge-pathnames \"nami-sound-doc-labels.txt\" (uiop:temporary-directory)))
       (s (make-sound-from-arrays (make-array 48000 :initial-element 0.0) :sample-rate 48000)))
  (unwind-protect
       (progn
         (with-open-file (out tmp :direction :output :if-exists :supersede)
           (format out \"0.100000~C0.500000~Cverse~%\" #\\Tab #\\Tab))
         (let ((s2 (import-audacity-labels s tmp)))
           (region-name (first (sound-regions s2)))))
    (when (probe-file tmp) (delete-file tmp))))
=> \"verse\""
  (check-type sound sound)
  (let ((sr (sound-rate sound))
        (n (sound-frames sound))
        (new-regs (copy-list (sound-regions sound)))
        (new-marks (copy-list (sound-marks sound)))
        (new-labels (copy-list (sound-labels sound))))
    (unless (probe-file path)
      (error 'sound-io-error :path (namestring path) :message "Audacity label file not found."))
    (with-open-file (in path :direction :input)
      (loop for line = (read-line in nil nil)
            while line
            for trimmed = (string-trim '(#\Space #\Tab #\Return) line)
            when (and (plusp (length trimmed)) (not (char= (char trimmed 0) #\#)))
              do (let ((cols (%split-tabs trimmed)))
                   (unless (>= (length cols) 2)
                     (error 'sound-io-error :path (namestring path)
                                            :message (format nil "Malformed Audacity label line: ~S" line)))
                   (let* ((a (min n (max 0 (time->frames (%parse-double (first cols)) sr))))
                          (b (min n (max a (time->frames (%parse-double (second cols)) sr))))
                          (txt (if (>= (length cols) 3) (third cols) "")))
                     (setf new-labels (append new-labels (list (make-label txt a :end b :text txt))))
                     (if (= a b)
                         (setf new-marks (append new-marks (list (make-mark txt a :text txt))))
                         (setf new-regs (append new-regs (list (make-region txt a b :text txt)))))))))
    (%with-annotations sound (list :import-audacity-labels (namestring path))
                       :regions new-regs :marks new-marks :labels new-labels)))

(defun export-audacity-labels (sound path &key (include :all))
  "Exports SOUND's regions, marks, and/or labels to PATH in Audacity
tab-separated format (start_sec<TAB>end_sec<TAB>text) and returns PATH.
INCLUDE may be :ALL (default), :REGIONS, :MARKS, or :LABELS.

Examples:
(let* ((tmp (merge-pathnames \"nami-sound-doc-export-labels.txt\" (uiop:temporary-directory)))
       (s (add-region (make-sound-from-arrays (make-array 48000 :initial-element 0.0) :sample-rate 48000)
                      \"intro\" 0 1/2)))
  (unwind-protect
       (progn
         (export-audacity-labels s tmp :include :regions)
         (and (probe-file tmp) t))
    (when (probe-file tmp) (delete-file tmp))))
=> T"
  (check-type sound sound)
  (let ((sr (sound-rate sound))
        (rows '()))
    (when (member include '(:all :regions))
      (dolist (r (sound-regions sound))
        (push (list (region-start r) (region-end r)
                    (or (region-text r) (princ-to-string (region-name r))))
              rows)))
    (when (member include '(:all :marks))
      (dolist (m (sound-marks sound))
        (push (list (mark-position m) (mark-position m)
                    (or (mark-text m) (princ-to-string (mark-name m))))
              rows)))
    (when (member include '(:all :labels))
      (dolist (l (sound-labels sound))
        (push (list (label-start l) (label-end l)
                    (if (plusp (length (label-text l)))
                        (label-text l)
                        (princ-to-string (label-name l))))
              rows)))
    ;; Deduplicate identical rows and sort by start, then end
    (setf rows (sort (remove-duplicates rows :test #'equal)
                     (lambda (x y)
                       (or (< (first x) (first y))
                           (and (= (first x) (first y)) (< (second x) (second y)))))))
    (ensure-directories-exist (pathname path))
    (with-open-file (out path :direction :output :if-exists :supersede)
      (dolist (row rows)
        (format out "~,6F~C~,6F~C~A~%"
                (float (frames->seconds (first row) sr) 1.0d0)
                #\Tab
                (float (frames->seconds (second row) sr) 1.0d0)
                #\Tab
                (third row))))
    path))

;;; Position-map-driven annotation tracking (single source of truth)

(defun %map-span-through-segments (source start end segments)
  "Maps input frame span [START, END) on SOURCE through SEGMENTS.
Returns a sorted list of non-empty (OUT-A . OUT-B) pairs, coalescing adjacent
contiguous pieces only when they preserve direction and advance monotonically
in input coordinates (so a cut through a region coalesces into one shortened
region, while repeated or ping-ponged copies stay separate)."
  ;; Each piece is (list out-a out-b in-a in-b reversed-p)
  (let ((pieces '()))
    (dolist (seg segments)
      (when (eq (pos-segment-source seg) source)
        (let* ((in-a (pos-segment-in-start seg))
               (in-b (pos-segment-in-end seg))
               (ov-a (max start in-a))
               (ov-b (min end in-b)))
          (when (< ov-a ov-b)
            (if (pos-segment-reversed-p seg)
                (let ((out-a (+ (pos-segment-out-start seg) (- in-b ov-b)))
                      (out-b (+ (pos-segment-out-start seg) (- in-b ov-a))))
                  (push (list out-a out-b ov-a ov-b t) pieces))
                (let ((out-a (+ (pos-segment-out-start seg) (- ov-a in-a)))
                      (out-b (+ (pos-segment-out-start seg) (- ov-b in-a))))
                  (push (list out-a out-b ov-a ov-b nil) pieces)))))))
    (setf pieces (stable-sort (nreverse pieces) #'< :key #'first))
    (let ((merged '()))
      (dolist (p pieces (mapcar (lambda (x) (cons (first x) (second x))) (nreverse merged)))
        (let ((prev (first merged)))
          (if (and prev
                   (= (second prev) (first p))
                   (eq (fifth prev) (fifth p))
                   (if (fifth prev)
                       ;; Reversed: input advances downwards without wrap
                       (>= (third prev) (fourth p))
                       ;; Forward: input advances upwards without wrap
                       (<= (fourth prev) (third p))))
              (progn
                (setf (second prev) (second p))
                (if (fifth prev)
                    (setf (third prev) (third p))
                    (setf (fourth prev) (fourth p))))
              (push (copy-list p) merged)))))))

(defun %map-point-through-segments (source pos segments)
  "Maps single input frame POS on SOURCE through SEGMENTS.
Returns a sorted list of output frame positions."
  (let ((pts '())
        (src-len (sound-frames source)))
    (dolist (seg segments)
      (when (eq (pos-segment-source seg) source)
        (let ((in-a (pos-segment-in-start seg))
              (in-b (pos-segment-in-end seg)))
          (cond
            ((and (<= in-a pos) (< pos in-b))
             (push (if (pos-segment-reversed-p seg)
                       (+ (pos-segment-out-start seg) (- in-b 1 pos))
                       (+ (pos-segment-out-start seg) (- pos in-a)))
                   pts))
            ;; Boundary case: mark at the very end of the source sound
            ((and (= pos src-len) (= pos in-b) (> in-b in-a))
             (push (if (pos-segment-reversed-p seg)
                       (pos-segment-out-start seg)
                       (pos-segment-out-end seg))
                   pts))))))
    (sort (remove-duplicates pts) #'<)))

(defun %join-adjacent-regions (tagged-regs)
  "Joins adjacent region pieces that share the same annotation identity across
different source segments (e.g., splice edges of APPLY-TO-REGION), without
merging separate loop iterations from the same source."
  (let ((sorted (stable-sort (copy-list tagged-regs) #'< :key (lambda (x) (region-start (cdr x)))))
        (merged '()))
    (dolist (item sorted (mapcar #'cdr (nreverse merged)))
      (let* ((src (car item))
             (r (cdr item))
             (prev (first merged)))
        (if (and prev
                 (not (eq (car prev) src))
                 (plusp (region-id r))
                 (= (region-id (cdr prev)) (region-id r))
                 (= (region-end (cdr prev)) (region-start r))
                 (equal (region-name (cdr prev)) (region-name r))
                 (equal (region-channels (cdr prev)) (region-channels r))
                 (equal (region-text (cdr prev)) (region-text r)))
            (setf (first merged)
                  (cons src
                        (%make-region :id (region-id r)
                                      :name (region-name r)
                                      :start (region-start (cdr prev))
                                      :end (region-end r)
                                      :channels (region-channels r)
                                      :text (region-text r))))
            (push item merged))))))

(defun %dedup-boundary-marks (tagged-marks)
  "Sorts marks by position and drops exact boundary duplicates that share the
same annotation identity across different source segments."
  (let ((sorted (stable-sort (copy-list tagged-marks) #'< :key (lambda (x) (mark-position (cdr x)))))
        (out '()))
    (dolist (item sorted (mapcar #'cdr (nreverse out)))
      (let* ((src (car item))
             (m (cdr item))
             (prev (first out)))
        (unless (and prev
                     (not (eq (car prev) src))
                     (plusp (mark-id m))
                     (= (mark-id (cdr prev)) (mark-id m))
                     (= (mark-position (cdr prev)) (mark-position m)))
          (push item out))))))

(defun %join-adjacent-labels (tagged-labels)
  "Joins adjacent label span pieces (and deduplicates point labels) sharing the
same annotation identity across different source segments."
  (let ((sorted (stable-sort (copy-list tagged-labels) #'< :key (lambda (x) (label-start (cdr x)))))
        (merged '()))
    (dolist (item sorted (mapcar #'cdr (nreverse merged)))
      (let* ((src (car item))
             (l (cdr item))
             (prev (first merged)))
        (cond
          ((and prev
                (not (eq (car prev) src))
                (plusp (label-id l))
                (= (label-id (cdr prev)) (label-id l))
                (= (label-start (cdr prev)) (label-end (cdr prev)))
                (= (label-start l) (label-end l))
                (= (label-start (cdr prev)) (label-start l)))
           ;; Duplicate point label at splice edge
           nil)
          ((and prev
                (not (eq (car prev) src))
                (plusp (label-id l))
                (= (label-id (cdr prev)) (label-id l))
                (< (label-start (cdr prev)) (label-end (cdr prev)))
                (< (label-start l) (label-end l))
                (= (label-end (cdr prev)) (label-start l))
                (equal (label-name (cdr prev)) (label-name l))
                (equal (label-text (cdr prev)) (label-text l)))
           (setf (first merged)
                 (cons src
                       (%make-label :id (label-id l)
                                    :name (label-name l)
                                    :start (label-start (cdr prev))
                                    :end (label-end l)
                                    :text (label-text l)))))
          (t
           (push item merged)))))))

(defun propagate-annotations (parent position-map)
  "Propagates regions, marks, and labels from every distinct source SOUND
referenced in POSITION-MAP through POSITION-MAP, preserving annotation
identities and joining adjacent pieces of the same annotation across splice
edges. Returns (VALUES NEW-REGIONS NEW-MARKS NEW-LABELS)."
  (declare (ignore parent))
  (let ((sources '()))
    (dolist (seg position-map)
      (let ((s (pos-segment-source seg)))
        (when (and s (not (member s sources :test #'eq)))
          (push s sources))))
    (setf sources (nreverse sources))
    (let ((out-regs '())
          (out-marks '())
          (out-labels '()))
      (dolist (src sources)
        ;; Regions
        (dolist (r (sound-regions src))
          (if (= (region-start r) (region-end r))
              (dolist (p (%map-point-through-segments src (region-start r) position-map))
                (push (cons src (%make-region :id (region-id r)
                                              :name (region-name r)
                                              :start p :end p
                                              :channels (region-channels r)
                                              :text (region-text r)))
                      out-regs))
              (dolist (span (%map-span-through-segments src (region-start r) (region-end r) position-map))
                (push (cons src (%make-region :id (region-id r)
                                              :name (region-name r)
                                              :start (car span) :end (cdr span)
                                              :channels (region-channels r)
                                              :text (region-text r)))
                      out-regs))))
        ;; Marks
        (dolist (m (sound-marks src))
          (dolist (p (%map-point-through-segments src (mark-position m) position-map))
            (push (cons src (%make-mark :id (mark-id m)
                                        :name (mark-name m)
                                        :position p
                                        :text (mark-text m)))
                  out-marks)))
        ;; Labels
        (dolist (l (sound-labels src))
          (if (= (label-start l) (label-end l))
              (dolist (p (%map-point-through-segments src (label-start l) position-map))
                (push (cons src (%make-label :id (label-id l)
                                             :name (label-name l)
                                             :start p :end p
                                             :text (label-text l)))
                      out-labels))
              (dolist (span (%map-span-through-segments src (label-start l) (label-end l) position-map))
                (push (cons src (%make-label :id (label-id l)
                                             :name (label-name l)
                                             :start (car span) :end (cdr span)
                                             :text (label-text l)))
                      out-labels)))))
      (values (%join-adjacent-regions (nreverse out-regs))
              (%dedup-boundary-marks (nreverse out-marks))
              (%join-adjacent-labels (nreverse out-labels))))))

(defun propagate-metadata (parent position-map)
  "Propagates position-sensitive file metadata (:LOOPS and :BWF :TIME-REFERENCE)
from PARENT through POSITION-MAP. Loops are mapped through POSITION-MAP like
spans; any loop that does not survive the edit is dropped with a warning.
BWF :TIME-REFERENCE is shifted by the new start frame relative to PARENT."
  (let ((meta (copy-plist (sound-metadata parent))))
    ;; 1. Map smpl :LOOPS through position-map
    (let ((loops (getf meta :loops)))
      (when loops
        (let ((new-loops '()))
          (dolist (lp loops)
            (let* ((st (or (getf lp :start) 0))
                   (en (or (getf lp :end) st))
                   (spans (if (< st en)
                              (%map-span-through-segments parent st en position-map)
                              (mapcar (lambda (p) (cons p p))
                                      (%map-point-through-segments parent st position-map)))))
              (if spans
                  (dolist (sp spans)
                    (push (list :mode (or (getf lp :mode) :forward)
                                :start (car sp)
                                :end (cdr sp)
                                :count (or (getf lp :count) 0))
                          new-loops))
                  (warn "Loop [~D, ~D) did not survive edit and was dropped." st en))))
          (setf new-loops (nreverse new-loops))
          (if new-loops
              (setf (getf meta :loops) new-loops)
              (remf meta :loops)))))
    ;; 2. Shift BWF :TIME-REFERENCE by the new start offset into PARENT
    (let ((bwf (getf meta :bwf)))
      (when (and bwf (integerp (getf bwf :time-reference)))
        (let ((first-seg (find-if (lambda (seg)
                                    (and (eq (pos-segment-source seg) parent)
                                         (not (pos-segment-reversed-p seg))))
                                  position-map)))
          (when first-seg
            (let* ((old-tref (getf bwf :time-reference))
                   (shift (- (pos-segment-in-start first-seg)
                             (pos-segment-out-start first-seg)))
                   (new-tref (max 0 (+ old-tref shift)))
                   (new-bwf (copy-plist bwf)))
              (setf (getf new-bwf :time-reference) new-tref
                    (getf meta :bwf) new-bwf))))))
    meta))

;;; Install the position-map propagation hooks in eval.lisp (single source of truth!)
(setf *%propagate-regions-fn* #'propagate-annotations
      *%propagate-metadata-fn* #'propagate-metadata)

;;; Position-map composition (single source of truth for region-scoped splicing)

(defun compose-segment-over-map (outer-seg inner-segs)
  "Composes a single outer POS-SEGMENT over INNER-SEGS (the position map of
OUTER-SEG's source), returning a list of composed POS-SEGMENTs sorted by out-start."
  (let ((o-out-start (pos-segment-out-start outer-seg))
        (o-in-start (pos-segment-in-start outer-seg))
        (o-in-end (pos-segment-in-end outer-seg))
        (o-rev (pos-segment-reversed-p outer-seg))
        (out '()))
    (dolist (in-seg inner-segs)
      (let* ((i-out-start (pos-segment-out-start in-seg))
             (i-out-end (pos-segment-out-end in-seg))
             (ov-a (max o-in-start i-out-start))
             (ov-b (min o-in-end i-out-end)))
        (when (< ov-a ov-b)
          (let* ((new-out-a (if o-rev
                                (+ o-out-start (- o-in-end ov-b))
                                (+ o-out-start (- ov-a o-in-start))))
                 (new-out-b (if o-rev
                                (+ o-out-start (- o-in-end ov-a))
                                (+ o-out-start (- ov-b o-in-start))))
                 (i-src (pos-segment-source in-seg))
                 (i-rev (pos-segment-reversed-p in-seg))
                 (new-in-a (cond
                             ((null i-src) 0)
                             (i-rev (- (pos-segment-in-end in-seg) (- ov-b i-out-start)))
                             (t (+ (pos-segment-in-start in-seg) (- ov-a i-out-start)))))
                 (new-in-b (cond
                             ((null i-src) 0)
                             (i-rev (- (pos-segment-in-end in-seg) (- ov-a i-out-start)))
                             (t (+ (pos-segment-in-start in-seg) (- ov-b i-out-start)))))
                 (new-rev (and i-src (not (eq (not (null o-rev)) (not (null i-rev)))))))
            (push (make-pos-segment :out-start new-out-a :out-end new-out-b
                                    :source i-src :in-start new-in-a :in-end new-in-b
                                    :reversed-p new-rev)
                  out)))))
    (stable-sort (nreverse out) #'< :key #'pos-segment-out-start)))

(defun shift-position-map (segs offset)
  "Returns a copy of SEGS with every segment's OUT-START and OUT-END shifted by OFFSET."
  (mapcar (lambda (seg)
            (make-pos-segment :out-start (+ offset (pos-segment-out-start seg))
                              :out-end (+ offset (pos-segment-out-end seg))
                              :source (pos-segment-source seg)
                              :in-start (pos-segment-in-start seg)
                              :in-end (pos-segment-in-end seg)
                              :reversed-p (pos-segment-reversed-p seg)))
          segs))

(defun %sound-depends-on-p (sound target &optional (visited (make-hash-table :test #'eq)))
  "Returns T if SOUND is TARGET or transitively references TARGET via parent or
position-map. Memoises visited nodes so shared DAGs run in O(V+E) time."
  (cond
    ((null sound) nil)
    ((eq sound target) t)
    ((gethash sound visited) nil)
    (t
     (setf (gethash sound visited) t)
     (cond
       ((sound-position-map sound)
        (some (lambda (seg) (%sound-depends-on-p (pos-segment-source seg) target visited))
              (sound-position-map sound)))
       ((sound-parent sound)
        (%sound-depends-on-p (sound-parent sound) target visited))
       (t nil)))))

(defun sound->position-map (sound &key stop-at)
  "Derives the effective position map of SOUND back to STOP-AT (or root sounds).
Length-preserving :LOCAL / :ANALYSE-LOCAL / :WHOLE-BUFFER operations act as the
identity map onto their parent; :REMAP (and spliced sounds storing a position
map) compose recursively. Any sound that does not depend on STOP-AT is kept as
its own source segment so its annotations are preserved."
  (let ((n (sound-frames sound)))
    (cond
      ((zerop n) '())
      ((or (eq sound stop-at)
           (and stop-at (not (%sound-depends-on-p sound stop-at))))
       (list (make-pos-segment :out-start 0 :out-end n :source sound :in-start 0 :in-end n)))
      ((sound-position-map sound)
       (let ((composed '()))
         (dolist (seg (sound-position-map sound))
           (let ((src (pos-segment-source seg)))
             (cond
               ((or (null src) (eq src stop-at)
                    (and stop-at (not (%sound-depends-on-p src stop-at))))
                (push seg composed))
               (t
                (dolist (c (compose-segment-over-map seg (sound->position-map src :stop-at stop-at)))
                  (push c composed))))))
         (stable-sort (nreverse composed) #'< :key #'pos-segment-out-start)))
      ((and (sound-parent sound)
            (member (sound-op-kind sound) '(:local :analyse-local :whole-buffer)))
       (let* ((parent (sound-parent sound))
              (pn (sound-frames parent))
              (common (min n pn))
              (segs '()))
         (when (> common 0)
           (let ((id-seg (make-pos-segment :out-start 0 :out-end common
                                           :source parent :in-start 0 :in-end common)))
             (if (eq parent stop-at)
                 (push id-seg segs)
                 (dolist (c (compose-segment-over-map id-seg (sound->position-map parent :stop-at stop-at)))
                   (push c segs)))))
         (when (> n common)
           (push (make-pos-segment :out-start common :out-end n
                                   :source nil :in-start 0 :in-end 0)
                 segs))
         (stable-sort (nreverse segs) #'< :key #'pos-segment-out-start)))
      (t
       (list (make-pos-segment :out-start 0 :out-end n :source sound :in-start 0 :in-end n))))))
