(in-package #:nami-sound)

;;;; Selections, regions, marks, labels, Audacity label I/O, silence regions,
;;;; file-marker import, and position-map-driven annotation tracking.

;;; Unique annotation identity generator (preserved across position-map propagation)
(defvar *annotation-id-lock* (bt2:make-lock :name "nami-sound annotation-id"))
(defvar *next-annotation-id* 0)

(defun %next-annotation-id ()
  (bt2:with-lock-held (*annotation-id-lock*)
    (incf *next-annotation-id*)))

(defvar *loop-id-lock* (bt2:make-lock :name "nami-sound loop-id"))
(defvar *loop-id-table* (make-hash-table :test #'eq :weakness :key))

(defun %loop-id (lp)
  "Returns the stable annotation ID for loop plist LP."
  (or (getf lp :%id)
      (bt2:with-lock-held (*loop-id-lock*)
        (or (gethash lp *loop-id-table*)
            (setf (gethash lp *loop-id-table*) (%next-annotation-id))))))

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
  (text nil :read-only t)
  (src-start 0 :type (integer 0) :read-only t)
  (src-end 0 :type (integer 0) :read-only t)
  (reversed-p nil :read-only t))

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
                :name name :start start :end end :channels (copy-list channels) :text text
                :src-start 0 :src-end (- end start) :reversed-p nil))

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
  (text "" :read-only t)
  (src-start 0 :type (integer 0) :read-only t)
  (src-end 0 :type (integer 0) :read-only t)
  (reversed-p nil :read-only t))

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
  (%make-label :id (%next-annotation-id) :name name :start start :end end :text (or text "")
               :src-start 0 :src-end (- end start) :reversed-p nil))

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
- a symbol or string naming a region in (SOUND-REGIONS SOUND). If more than
  one region shares that name, signals INVALID-REGION (naming the matches) with
  a USE-FIRST restart; pass a REGION struct directly to target a specific
  occurrence.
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
         (let ((found (restart-case (find-region sound region-spec)
                        (use-value (v)
                          :report "Supply a replacement region specification."
                          (setf region-spec v)
                          :retry))))
           (cond
             ((eq found :retry) nil)
             (found
              (return (values (region-start found) (region-end found) (region-channels found))))
             (t
              (restart-case
                  (error 'invalid-region :region-spec region-spec
                                         :message (format nil "No region named ~S on sound." region-spec))
                (use-value (v) (setf region-spec v)))))))
        (t
         (restart-case
             (error 'invalid-region :region-spec region-spec
                                    :message (format nil "Unrecognised region specification ~S." region-spec))
           (use-value (v) (setf region-spec v))))))))

;;; Immutable annotation attachment helpers

(defun %with-annotations (sound operation &key (regions (sound-regions sound))
                                               (marks (sound-marks sound))
                                               (labels (sound-labels sound)))
  (let* ((meta (copy-plist (sound-metadata sound)))
         (s (make-local-sound sound operation
                              (lambda (in start end)
                                (declare (ignore start end))
                                in)
                              :metadata meta
                              :regions regions
                              :marks marks
                              :labels labels
                              :exact-pcm-bits (sound-exact-pcm-bits sound)
                              :dither-none-bits (sound-dither-none-bits sound)
                              :loop-tracks (sound-loop-tracks sound))))
    (notify-change :annotations s :detail operation)
    s))

(defun find-region (sound name)
  "Returns the unique REGION named NAME in SOUND, or NIL if none matches.
If more than one region shares NAME (e.g. after JOIN-SOUNDS or REPEAT), signals
INVALID-REGION naming all matching spans, with a USE-FIRST restart that returns
the earliest match in start-frame order. Inspect (SOUND-REGIONS SOUND) to access
all occurrences directly.

Examples:
(let* ((s (make-sound-from-arrays (make-array 100 :initial-element 0.0)))
       (s2 (add-region s :a (nami:samples 10) (nami:samples 50))))
  (region-end (find-region s2 :a)))
=> 50"
  (check-type sound sound)
  (let ((matches (stable-sort
                  (remove-if-not (lambda (r) (equal (region-name r) name))
                                 (sound-regions sound))
                  #'< :key #'region-start)))
    (cond
      ((null matches) nil)
      ((null (rest matches)) (first matches))
      (t
       (restart-case
           (error 'invalid-region
                  :region-spec name
                  :message (format nil "Ambiguous region name ~S: matches ~D regions ~S."
                                   name (length matches)
                                   (mapcar (lambda (r)
                                             (list (region-name r) (region-start r) (region-end r)))
                                           matches)))
         (use-first ()
           :report "Use the earliest matching region in start-frame order."
           (first matches)))))))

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

(defun %encode-annotation-name (name)
  "Encodes annotation NAME (keyword or string) losslessly as a UTF-8 string for
WAV labl chunks:
- Keywords encode as \":NAME\".
- Empty string encodes as \"\\e\".
- Strings starting with \":\" or \"\\\" escape with a leading \"\\\".
- All other strings encode verbatim."
  (cond
    ((keywordp name) (concatenate 'string ":" (symbol-name name)))
    ((stringp name)
     (cond
       ((zerop (length name)) "\\e")
       ((or (char= (char name 0) #\:)
            (char= (char name 0) #\\))
        (concatenate 'string "\\" name))
       (t name)))
    ((symbolp name) (symbol-name name))
    (t (princ-to-string name))))

(defun %decode-annotation-name (str)
  "Decodes an annotation name encoded by %ENCODE-ANNOTATION-NAME back to a
keyword or string (inverse of %ENCODE-ANNOTATION-NAME)."
  (cond
    ((or (null str) (zerop (length str))) nil)
    ((string= str "\\e") "")
    ((and (> (length str) 1) (char= (char str 0) #\:))
     (intern (subseq str 1) :keyword))
    ((and (>= (length str) 2) (char= (char str 0) #\\))
     (subseq str 1))
    (t str)))

(defun regions-from-markers (sound)
  "Converts file cue/BWF markers in (SOUND-METADATA SOUND) into regions, marks,
and labels on a new SOUND version. Idempotent: annotations already present on
SOUND (e.g. imported by READ-SOUND) are not duplicated.

Examples:
(let* ((s (make-sound-from-arrays (make-array 100 :initial-element 0.0)
                                  :metadata '(:markers ((:position 20 :name \"m1\")))))
       (s2 (regions-from-markers s)))
  (mark-position (first (sound-marks s2))))
=> 20"
  (check-type sound sound)
  (let* ((raw (getf (sound-metadata sound) :markers))
         (n (sound-frames sound))
         (new-regs (copy-list (sound-regions sound)))
         (new-marks (copy-list (sound-marks sound)))
         (new-labels (copy-list (sound-labels sound))))
    (loop for idx from 0
          for entry in raw
          for pos = (getf entry :position)
          for raw-name = (getf entry :name)
          for note = (getf entry :text)
          for purpose = (getf entry :purpose)
          for slen = (getf entry :length)
          when (and (integerp pos) (<= 0 pos n))
            do (let ((name (or (%decode-annotation-name raw-name)
                               (format nil "marker-~D" idx))))
                 (cond
                   ((and (stringp purpose) (string= purpose "rgn ")
                         (integerp slen) (<= (+ pos slen) n))
                    (let ((end (+ pos slen)))
                      (unless (find-if (lambda (r)
                                         (and (equal (region-name r) name)
                                              (= (region-start r) pos)
                                              (= (region-end r) end)))
                                       new-regs)
                        (setf new-regs (append new-regs (list (make-region name pos end :text note)))))))
                   ((and (stringp purpose) (string= purpose "lbl ")
                         (integerp slen) (<= (+ pos slen) n))
                    (let ((end (+ pos slen)))
                      (unless (find-if (lambda (l)
                                         (and (equal (label-name l) name)
                                              (= (label-start l) pos)
                                              (= (label-end l) end)))
                                       new-labels)
                        (setf new-labels (append new-labels (list (make-label name pos :end end :text (or note ""))))))))
                   (t
                    (unless (find-if (lambda (m)
                                       (and (equal (mark-name m) name)
                                            (= (mark-position m) pos)))
                                     new-marks)
                      (setf new-marks (append new-marks (list (make-mark name pos :text note)))))))))
    (%with-annotations sound '(:regions-from-markers)
                       :regions new-regs :marks new-marks :labels new-labels)))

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

(defvar *inside-region-op* nil
  "Bound to T while evaluating FN inside APPLY-TO-REGION so inner remaps keep
partial loop tracks without emitting premature drop warnings.")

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

(defun %map-piece-through-segments (source r-start r-end src-start src-end r-rev segments)
  "Maps a span piece covering [R-START, R-END) on SOURCE (whose birth-coordinate
interval is [SRC-START, SRC-END) with direction R-REV) through SEGMENTS.
Returns a list of (OUT-START OUT-END NEW-SRC-START NEW-SRC-END NEW-REV)."
  (let ((pieces '()))
    (dolist (seg segments (nreverse pieces))
      (when (eq (pos-segment-source seg) source)
        (let* ((in-a (pos-segment-in-start seg))
               (in-b (pos-segment-in-end seg))
               (ov-a (max r-start in-a))
               (ov-b (min r-end in-b)))
          (when (< ov-a ov-b)
            (let* ((seg-rev (not (null (pos-segment-reversed-p seg))))
                   (out-a (if seg-rev
                              (+ (pos-segment-out-start seg) (- in-b ov-b))
                              (+ (pos-segment-out-start seg) (- ov-a in-a))))
                   (out-b (if seg-rev
                              (+ (pos-segment-out-start seg) (- in-b ov-a))
                              (+ (pos-segment-out-start seg) (- ov-b in-a))))
                   (off-a (- ov-a r-start))
                   (off-b (- ov-b r-start))
                   (new-sa (if r-rev (- src-end off-b) (+ src-start off-a)))
                   (new-sb (if r-rev (- src-end off-a) (+ src-start off-b)))
                   (new-rev (not (eq (not (null r-rev)) seg-rev))))
              (push (list out-a out-b new-sa new-sb new-rev) pieces))))))))

(defun %piece-join-score (prev p allow-forward-jump)
  "Returns NIL if piece P cannot continue open run PREV, 0 for an exact
contiguous continuation (zero gap), or a positive gap (> 0) for a forward jump
(deletion) when ALLOW-FORWARD-JUMP is true."
  (when (and (= (fourth prev) (third p))      ; output spans touch
             (equal (second prev) (second p))) ; same metadata
    (let* ((len1 (- (fourth prev) (third prev)))
           (len2 (- (fourth p) (third p)))
           (sa1 (fifth prev)) (sb1 (sixth prev)) (r1 (seventh prev))
           (sa2 (fifth p))    (sb2 (sixth p))    (r2 (seventh p)))
      (flet ((fwd-gap () (if allow-forward-jump
                             (when (<= sb1 sa2) (- sa2 sb1))
                             (when (= sb1 sa2) 0)))
             (rev-gap () (if allow-forward-jump
                             (when (>= sa1 sb2) (- sa1 sb2))
                             (when (= sa1 sb2) 0))))
        (cond
          ((and (>= len1 2) (>= len2 2))
           (when (eq r1 r2)
             (if r1 (rev-gap) (fwd-gap))))
          ((= len1 1)
           (if (= len2 1)
               (let ((fg (fwd-gap)) (rg (rev-gap)))
                 (cond ((and fg rg) (min fg rg)) (fg fg) (rg rg) (t nil)))
               (if r2 (rev-gap) (fwd-gap))))
          (t ; len2 == 1, len1 >= 2
           (if r1 (rev-gap) (fwd-gap))))))))

(defun %join-birth-continuous-pieces (raw-pieces &key (allow-forward-jump t))
  "Groups RAW-PIECES — each (ID META OUT-START OUT-END SRC-START SRC-END REV) —
by annotation ID, sorts each ID bucket by (OUT-START, SRC-START), and extends
any matching open run in the bucket (handling overlapping copies). When
ALLOW-FORWARD-JUMP is true (regions/labels), a deletion/forward jump continues
a run while a backward jump (repeat/copy) starts a new run; when NIL (loops),
only exact zero-gap continuity joins."
  (let ((buckets (make-hash-table :test #'eql))
        (bucket-order '()))
    (dolist (p raw-pieces)
      (let ((id (first p)))
        (unless (gethash id buckets)
          (push id bucket-order))
        (push p (gethash id buckets))))
    (let ((all-merged '()))
      (dolist (id (nreverse bucket-order))
        (let ((sorted (stable-sort (nreverse (gethash id buckets))
                                   (lambda (a b)
                                     (or (< (third a) (third b))
                                         (and (= (third a) (third b))
                                              (< (fifth a) (fifth b)))))))
              (open-runs '()))
          (dolist (p sorted)
            (let ((best nil)
                  (best-score nil))
              (when (plusp id)
                (dolist (cand open-runs)
                  (let ((sc (%piece-join-score cand p allow-forward-jump)))
                    (when (and sc (or (null best-score) (< sc best-score)))
                      (setf best cand best-score sc)))))
              (if best
                  (let* ((len1 (- (fourth best) (third best)))
                         (len2 (- (fourth p) (third p)))
                         (sa1 (fifth best)) (sb1 (sixth best)) (r1 (seventh best))
                         (sa2 (fifth p))    (sb2 (sixth p))    (r2 (seventh p))
                         (new-rev (cond
                                    ((>= len1 2) r1)
                                    ((>= len2 2) r2)
                                    (t (>= sa1 sb2)))))
                    (setf (fourth best) (fourth p)
                          (fifth best) (min sa1 sa2)
                          (sixth best) (max sb1 sb2)
                          (seventh best) new-rev))
                  (push (copy-list p) open-runs))))
          (dolist (m (nreverse open-runs))
            (push m all-merged))))
      (stable-sort (nreverse all-merged) #'< :key #'third))))

(defun %dedup-boundary-points (items id-fn pos-fn)
  "Sorts point annotations by position and removes duplicate (ID, POSITION)
entries at splice boundaries."
  (let ((sorted (stable-sort (copy-list items) #'< :key pos-fn))
        (seen (make-hash-table :test #'equal))
        (out '()))
    (dolist (it sorted (nreverse out))
      (let* ((id (funcall id-fn it))
             (pos (funcall pos-fn it))
             (key (cons id pos)))
        (unless (and (plusp id) (gethash key seen))
          (when (plusp id)
            (setf (gethash key seen) t))
          (push it out))))))

(defun propagate-annotations (parent position-map)
  "Propagates regions, marks, and labels from every distinct source SOUND
referenced in POSITION-MAP through POSITION-MAP, preserving annotation
identities and birth-coordinate spans and joining only maximal continuous runs.
Returns (VALUES NEW-REGIONS NEW-MARKS NEW-LABELS)."
  (declare (ignore parent))
  (let ((sources '()))
    (dolist (seg position-map)
      (let ((s (pos-segment-source seg)))
        (when (and s (not (member s sources :test #'eq)))
          (push s sources))))
    (setf sources (nreverse sources))
    (let ((reg-pieces '())
          (pt-regs '())
          (out-marks '())
          (lbl-pieces '())
          (pt-labels '()))
      (dolist (src sources)
        ;; Regions
        (dolist (r (sound-regions src))
          (if (= (region-start r) (region-end r))
              (dolist (p (%map-point-through-segments src (region-start r) position-map))
                (push (%make-region :id (region-id r) :name (region-name r)
                                    :start p :end p
                                    :channels (region-channels r) :text (region-text r)
                                    :src-start 0 :src-end 0 :reversed-p nil)
                      pt-regs))
              (let ((meta (list (region-name r) (region-channels r) (region-text r))))
                (dolist (pc (%map-piece-through-segments
                             src (region-start r) (region-end r)
                             (region-src-start r) (region-src-end r) (region-reversed-p r)
                             position-map))
                  (push (list* (region-id r) meta pc) reg-pieces)))))
        ;; Marks
        (dolist (m (sound-marks src))
          (dolist (p (%map-point-through-segments src (mark-position m) position-map))
            (push (%make-mark :id (mark-id m) :name (mark-name m)
                              :position p :text (mark-text m))
                  out-marks)))
        ;; Labels
        (dolist (l (sound-labels src))
          (if (= (label-start l) (label-end l))
              (dolist (p (%map-point-through-segments src (label-start l) position-map))
                (push (%make-label :id (label-id l) :name (label-name l)
                                   :start p :end p :text (label-text l)
                                   :src-start 0 :src-end 0 :reversed-p nil)
                      pt-labels))
              (let ((meta (list (label-name l) (label-text l))))
                (dolist (pc (%map-piece-through-segments
                             src (label-start l) (label-end l)
                             (label-src-start l) (label-src-end l) (label-reversed-p l)
                             position-map))
                  (push (list* (label-id l) meta pc) lbl-pieces))))))
      (let* ((merged-regs
               (mapcar (lambda (pc)
                         (destructuring-bind (id (name ch text) oa ob sa sb rev) pc
                           (%make-region :id id :name name :start oa :end ob
                                         :channels ch :text text
                                         :src-start sa :src-end sb :reversed-p rev)))
                       (%join-birth-continuous-pieces (nreverse reg-pieces))))
             (all-regs (stable-sort
                        (append merged-regs
                                (%dedup-boundary-points (nreverse pt-regs) #'region-id #'region-start))
                        #'< :key #'region-start))
             (all-marks (%dedup-boundary-points (nreverse out-marks) #'mark-id #'mark-position))
             (merged-lbls
               (mapcar (lambda (pc)
                         (destructuring-bind (id (name text) oa ob sa sb rev) pc
                           (%make-label :id id :name name :start oa :end ob :text text
                                        :src-start sa :src-end sb :reversed-p rev)))
                       (%join-birth-continuous-pieces (nreverse lbl-pieces))))
             (all-lbls (stable-sort
                        (append merged-lbls
                                (%dedup-boundary-points (nreverse pt-labels) #'label-id #'label-start))
                        #'< :key #'label-start)))
        (values all-regs all-marks all-lbls)))))

(defun %sound-loop-tracks (sound)
  "Returns the internal loop-track list for SOUND. Each track is
(ID MODE COUNT ORIG-LEN START END SRC-START SRC-END REVERSED-P)."
  (or (sound-loop-tracks sound)
      (loop for lp in (getf (sound-metadata sound) :loops)
            for st = (or (getf lp :start) 0)
            for en = (or (getf lp :end) st)
            when (< st en)
              collect (list (%loop-id lp)
                            (or (getf lp :mode) :forward)
                            (or (getf lp :count) 0)
                            (- en st)
                            st en 0 (- en st) nil))))

(defun propagate-metadata (parent position-map &key (keep-partial-loops *inside-region-op*)
                                                    (warn-dropped-loops (not *inside-region-op*))
                                                    (expected-from-parent-only nil))
  "Propagates position-sensitive file metadata (:LOOPS and :BWF :TIME-REFERENCE)
through POSITION-MAP, returning (VALUES NEW-META NEW-LOOP-TRACKS).
Public :LOOPS contains only (:MODE :START :END :COUNT) (no internal keys);
stale :MARKERS and :DITHER keys are cleared. A loop survives iff its whole span
comes through as one contiguous run; each dropped loop copy warns once when
WARN-DROPPED-LOOPS is true."
  (let ((meta (%strip-dither-meta (sound-metadata parent)))
        (sources '()))
    ;; NB3: clear stale raw file :markers after an edit so regions-from-markers
    ;; cannot re-import pre-edit marker positions.
    (remf meta :markers)
    (dolist (seg position-map)
      (let ((s (pos-segment-source seg)))
        (when (and s (not (member s sources :test #'eq)))
          (push s sources))))
    (setf sources (nreverse sources))
    ;; 1. Map smpl loops from all sources through position-map
    (let ((loop-pieces '())
          (expected-counts (make-hash-table :test #'eql)) ; id -> count of full copies in inputs
          (orig-spans (make-hash-table :test #'eql))      ; id -> (st en)
          (orig-order '())
          (new-tracks '()))
      (flet ((record-source-loops (src count-expected-p)
               (dolist (tr (%sound-loop-tracks src))
                 (destructuring-bind (id mode count orig-len st en sa sb rev) tr
                   (let ((seen-before (gethash id orig-spans)))
                     (unless seen-before
                       (push id orig-order)
                       (setf (gethash id orig-spans) (list st en)))
                     (when (and (= (- sb sa) orig-len)
                                (or count-expected-p (not seen-before)))
                       (incf (gethash id expected-counts 0))))
                   (when (< st en)
                     (let ((lmeta (list mode count orig-len)))
                       (dolist (pc (%map-piece-through-segments src st en sa sb rev position-map))
                         (push (list* id lmeta pc) loop-pieces))))))))
        ;; Always record parent's loops so dropped loops are detected even if
        ;; position-map has no segments from parent (e.g. empty trim)
        (record-source-loops parent t)
        (dolist (src sources)
          (unless (eq src parent)
            (record-source-loops src (not expected-from-parent-only)))))
      (if (plusp (hash-table-count orig-spans))
          (let ((merged (%join-birth-continuous-pieces (nreverse loop-pieces) :allow-forward-jump nil))
                (surviving-counts (make-hash-table :test #'eql))
                (pub-loops '()))
            (dolist (pc merged)
              (destructuring-bind (id (mode count orig-len) oa ob sa sb rev) pc
                (when (or keep-partial-loops (= (- sb sa) orig-len))
                  (when (= (- sb sa) orig-len)
                    (incf (gethash id surviving-counts 0)))
                  (push (list id mode count orig-len oa ob sa sb rev) new-tracks)
                  (when (= (- sb sa) orig-len)
                    (push (list :mode mode :start oa :end ob :count count) pub-loops)))))
            (when warn-dropped-loops
              (dolist (id (nreverse orig-order))
                (let ((exp (gethash id expected-counts 0))
                      (got (gethash id surviving-counts 0)))
                  (when (< got exp)
                    (destructuring-bind (st en) (gethash id orig-spans)
                      (warn "Loop [~D, ~D) did not survive edit and was dropped." st en))))))
            (setf new-tracks (nreverse new-tracks)
                  pub-loops (nreverse pub-loops))
            (if pub-loops
                (setf (getf meta :loops) pub-loops)
                (remf meta :loops)))
          (remf meta :loops))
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
      (values meta new-tracks))))

;;; Install the position-map propagation hooks in eval.lisp (single source of truth!)
(setf *%propagate-regions-fn* #'propagate-annotations
      *%propagate-metadata-fn* #'propagate-metadata)
