(in-package #:nami-sound)

;;;; Selections, regions, marks, labels and file loops as immutable structs.
;;;;
;;;; Regions, labels and loops remember where their audio came from, so that
;;;; edits can follow it (see segments.lisp):
;;;;   ID     identifies the annotation, and is kept by every edit.
;;;;   COPY   tells apart copies of it that can sound at the same time.
;;;;   SPANS  lists the parts of the original annotation it's made of, each
;;;;          (OFFSET LENGTH DIR COV-START COV-END): from frame OFFSET of this one,
;;;;          LENGTH frames play the original in direction DIR (1 forward, -1
;;;;          backward), covering its frames [COV-START, COV-END) evenly. LENGTH is
;;;;          0 for the part of a loop that got no frames of its own. NIL means the
;;;;          whole original, unchanged.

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
      "Returns the channel index list of SELECTION in the order it was written, or NIL for
all channels. COPY puts the channels of its result in the order of this list.

Examples:
(selection-channels (make-selection 0 10 :channels '(0)))
=> (0)
(let ((s (make-sound-from-arrays '(#(0.1d0) #(0.2d0) #(0.3d0)) :format :f64)))
  (map 'list (lambda (channel) (aref channel 0))
       (sound-samples (copy s (make-selection 0 1 :channels '(2 0))))))
=> (0.3d0 0.1d0)")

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
  (copy 0 :type integer :read-only t)
  (spans nil :read-only t))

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
      "Returns the channel list of REGION in ascending order, or NIL for all channels. COPY
puts the channels of its result in the order of this list; a SELECTION can have another order.

Examples:
(region-channels (make-region :intro 0 10 :channels '(2 0)))
=> (0 2)"
      (documentation 'region-text 'function)
      "Returns the optional descriptive text of REGION, or NIL.

Examples:
(region-text (make-region :intro 0 10 :text \"opening\"))
=> \"opening\"")

(defun make-region (name start end &key channels text)
  "Constructs a named REGION over integer frames [START, END). CHANNELS, a list of channel
numbers, limits it to those channels (default all). The region lists each once, in ascending
order. Signals INVALID-REGION if START > END, or if START, END or a channel isn't a
non-negative integer.

Examples:
(region-name (make-region :chorus 100 200))
=> :CHORUS"
  (unless (and (integerp start) (integerp end) (<= 0 start end))
    (error 'invalid-region
           :region-spec (list name start end)
           :message (format nil "Region ~S [~S, ~S) must satisfy 0 <= start <= end." name start end)))
  (unless (every (lambda (c) (typep c '(integer 0))) channels)
    (error 'invalid-region
           :region-spec (list name start end)
           :message (format nil "Region ~S: channels ~S must be non-negative integers." name channels)))
  (%make-region :id (%next-annotation-id)
                :name name :start start :end end
                :channels (sort (remove-duplicates (copy-list channels)) #'<) :text text))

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
  (copy 0 :type integer :read-only t)
  (spans nil :read-only t))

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

;;; A sound made from new audio is a new original, even if its regions or labels
;;; were taken from another sound: they no longer say where the audio came from.

(defun %region-of-new-audio (region)
  (%make-region :id (%next-annotation-id) :name (region-name region) :text (region-text region)
                :start (region-start region) :end (region-end region)
                :channels (region-channels region)))

(defun %label-of-new-audio (label)
  (%make-label :id (%next-annotation-id) :name (label-name label) :text (label-text label)
               :start (label-start label) :end (label-end label)))

(defstruct loop-track
  "A file loop as edits see it, or a part of one that was cut into: edits keep
the parts, so that a later one can put them back together. LENGTH is the whole
loop's length. NAME is the same for one loop in every version of a sound, and
differs between the loops of one version, copies included. A cut-off part with frames of
several loops has NAMES, ((START END NAME) ...) relative to its start, and the first as NAME.
STANDING is (DEPTH . RANK): how many times COPY has been split off as a separate copy, and
its place among those that start at one frame and have been split off equally often."
  (id 0 :type integer :read-only t)
  (mode :forward :read-only t)
  (count 0 :read-only t)
  (length 0 :type (integer 0) :read-only t)
  (start 0 :type (integer 0) :read-only t)
  (end 0 :type (integer 0) :read-only t)
  (copy 0 :type integer :read-only t)
  (spans nil :read-only t)
  (name (%next-annotation-id) :type integer :read-only t)
  (names nil :read-only t)
  (standing '(0 . 0) :read-only t))

(defun %whole-spans-p (spans orig-length)
  "True if SPANS (in output order) cover [0, ORIG-LENGTH) continuously without
gaps in source coordinates."
  (when (and spans (plusp orig-length))
    (let ((dir (third (first spans))))
      (if (plusp dir)
          (and (= 0 (fourth (first spans)))
               (= orig-length (fifth (car (last spans))))
               (loop for (s1 s2) on spans while s2
                     always (= (fifth s1) (fourth s2))))
          (and (= orig-length (fifth (first spans)))
               (= 0 (fourth (car (last spans))))
               (loop for (s1 s2) on spans while s2
                     always (= (fourth s1) (fifth s2))))))))

(defun %whole-loop-p (track)
  (let ((len (- (loop-track-end track) (loop-track-start track)))
        (orig (loop-track-length track))
        (spans (loop-track-spans track)))
    (and (plusp len)
         (if spans
             (%whole-spans-p spans orig)
             (= orig len)))))

;;; Positions past the end of a new sound

(defun %check-positions (frames regions marks labels loops)
  "Signals INVALID-REGION if one of REGIONS, MARKS, LABELS or LOOPS, a list of plists, is past
the end of a new sound of FRAMES."
  (flet ((check (end spec what &rest arguments)
           (when (> end frames)
             (error 'invalid-region
                    :region-spec spec
                    :message (format nil "~? is past the end of a sound of ~D frames" what arguments frames)))))
    (dolist (r regions)
      (check (region-end r) r "Region [~D, ~D)" (region-start r) (region-end r)))
    (dolist (m marks)
      (check (mark-position m) m "Mark ~D" (mark-position m)))
    (dolist (l labels)
      (check (label-end l) l "Label [~D, ~D)" (label-start l) (label-end l)))
    (dolist (lp loops)
      (let* ((start (or (getf lp :start) 0)) (end (or (getf lp :end) start)))
        (check (max start end) lp "Loop [~D, ~D)" start end)))))

(defun %with-loops-in-sound (metadata frames)
  "METADATA of a file with FRAMES, where each of the :LOOPS stops at the end at the latest. One that
runs past it is shortened to there, and one that starts there or later is dropped, with a warning
for each."
  (flet ((in-sound (lp &aux (start (getf lp :start)) (end (getf lp :end)))
           (cond ((>= start frames)
                  (warn "Loop [~D, ~D) starts at the sound's end or past it and was dropped." start end)
                  nil)
                 ((> end frames)
                  (warn "Loop [~D, ~D) runs past the sound's end and was shortened to [~D, ~D)."
                        start end start frames)
                  (let ((new (copy-list lp)))
                    (setf (getf new :end) frames)
                    (list new)))
                 (t (list lp)))))
    (loop for (key value) on metadata by #'cddr
          for kept = (if (eq key :loops) (mapcan #'in-sound value) value)
          when (or kept (not (eq key :loops)))
            append (list key kept))))

(defun %metadata-loop-tracks (metadata)
  "Returns loop tracks for the :LOOPS entry of a root sound's METADATA."
  (loop for lp in (getf metadata :loops)
        for start = (or (getf lp :start) 0)
        for end = (or (getf lp :end) start)
        when (< start end)
          collect (make-loop-track :id (%next-annotation-id)
                                   :mode (or (getf lp :mode) :forward)
                                   :count (or (getf lp :count) 0)
                                   :length (- end start) :start start :end end)))
