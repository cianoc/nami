(in-package #:nami-sound)

;;;; Segment maps: how an operation's output is made from its input.
;;;;
;;;; Every operation declares one, and that's all it says about regions, marks,
;;;; labels, loops and exactness: the functions here derive them from the map.
;;;;
;;;; A segment map is a list of layers. A layer is a list of POS-SEGMENTs that
;;;; never put two source samples on the same output sample; an operation that
;;;; adds sounds together has one layer for each of them. Output that no segment
;;;; covers is silence.
;;;;
;;;; The rules:
;;;; - A region or label continues while its position in the original moves on in
;;;;   the same direction, including over a gap (a cut). A jump backward starts
;;;;   a new one.
;;;; - Each layer after the first makes separate copies, which never join the
;;;;   original, even where their positions line up.
;;;; - A region limited to some channels follows those channels.
;;;; - A loop is there only whole. Edits keep the parts of one that was cut into,
;;;;   so it comes back if they're put together again. Losing one warns. The steps
;;;;   of a region function count as one edit: only its result matters.
;;;; - A sound is exact at a bit depth if every sample is an unchanged sample of
;;;;   a sound that is, or silence.

(defstruct (pos-segment (:constructor make-pos-segment))
  "Output frames [OUT-START, OUT-END) come from SOURCE's frames [IN-START,
IN-END), backward if REVERSED-P. SOURCE is NIL for audio that comes from no
sound, which is silence if KEPT-P.
KEPT-P: the sample values are SOURCE's, unchanged.
CHANNEL-MAP: NIL if output channels are SOURCE's channels, else a vector with,
for each output channel, the list of source channels in it, or :NONE if this
segment doesn't reach that channel.
FOLLOW: what follows the audio. T is everything; NIL is nothing; :REGIONS is
regions only; :WHOLE is everything, with marks, labels and loops treated as if
the segment reached every channel."
  (out-start 0 :type (integer 0) :read-only t)
  (out-end 0 :type (integer 0) :read-only t)
  (source nil :read-only t)
  (in-start 0 :type (integer 0) :read-only t)
  (in-end 0 :type (integer 0) :read-only t)
  (reversed-p nil :type boolean :read-only t)
  (kept-p nil :type boolean :read-only t)
  (channel-map nil :read-only t)
  (follow t :type (member t nil :regions :whole) :read-only t))

(defun %segment (source in-start in-end out-start &key reversed-p kept channel-map (follow t))
  "Returns a list of the one segment putting [IN-START, IN-END) of SOURCE at
OUT-START, or NIL if it's empty."
  (when (< in-start in-end)
    (list (make-pos-segment :out-start out-start :out-end (+ out-start (- in-end in-start))
                            :source source :in-start in-start :in-end in-end
                            :reversed-p reversed-p :kept-p (and kept t)
                            :channel-map channel-map :follow follow))))

(defun %kept-segment (seg)
  "SEG, declared to keep its source's sample values."
  (make-pos-segment :out-start (pos-segment-out-start seg) :out-end (pos-segment-out-end seg)
                    :source (pos-segment-source seg)
                    :in-start (pos-segment-in-start seg) :in-end (pos-segment-in-end seg)
                    :reversed-p (pos-segment-reversed-p seg) :kept-p t
                    :channel-map (pos-segment-channel-map seg) :follow (pos-segment-follow seg)))

(defun %scaled-segment (source in-start in-end out-start out-end
                        &key reversed-p channel-map (follow t))
  "Returns a list of the one segment mapping [IN-START, IN-END) of SOURCE onto
[OUT-START, OUT-END) with exact rational scale (OUT-END - OUT-START) / (IN-END - IN-START),
or NIL if either span is empty. KEPT-P is always NIL."
  (when (and (< in-start in-end) (< out-start out-end))
    (list (make-pos-segment :out-start out-start :out-end out-end
                            :source source :in-start in-start :in-end in-end
                            :reversed-p reversed-p :kept-p nil
                            :channel-map channel-map :follow follow))))

(defun scaled-map (source out-frames &key reversed-p channel-map (follow t))
  "The segment map of an operation that scales all of SOURCE onto OUT-FRAMES.
Sample values are never marked as kept."
  (list (%scaled-segment source 0 (sound-frames source) 0 out-frames
                         :reversed-p reversed-p :channel-map channel-map :follow follow)))

(defun identity-map (source &key kept channel-map)
  "The segment map of an operation that moves nothing. KEPT says whether sample
values are unchanged."
  (list (%segment source 0 (sound-frames source) 0 :kept kept :channel-map channel-map)))

(defun %map-sources (map)
  "The distinct sounds in MAP, in order."
  (let ((seen (make-hash-table :test #'eq)) (sources '()))
    (dolist (layer map (nreverse sources))
      (dolist (seg layer)
        (let ((source (pos-segment-source seg)))
          (when (and source (not (gethash source seen)))
            (setf (gethash source seen) t)
            (push source sources)))))))

;;; Following spans of audio (regions, labels and loops)

(defstruct (item (:constructor make-item (object id copy start end spans
                                                 &optional channels origin side)))
  "A region, label or loop of a source sound, reduced to what edits need. RANK
is its place among them. SHARED-P is true if another item with the same ID and
COPY is on a lower channel."
  object id copy start end spans channels origin side rank shared-p)

(defstruct (item-index (:constructor %make-item-index (items reach)))
  "ITEMS is a vector ordered by start. REACH holds, for each, the furthest end of
it and those before it, so that a segment can go straight to the items it meets."
  items reach)

(defstruct piece
  "The part of one item span that one segment carries to the output. MASK has a
bit for each output channel it's on."
  start length dir cov-start cov-end mask object objects origins stretch origin side
  src-pos src-heard-p)

(defstruct run
  "Pieces joined into one region, label or loop of the output. SPANS are as in
annotations.lisp, but in reverse order until the run is finished. OBJECTS are
what it's made of, in no order; FIRST-OBJECT is where its first part is from."
  start end spans mask objects origins first-object origin side)

(defun %full-mask (channels) (1- (ash 1 channels)))

(defun %channels->mask (channels)
  (reduce #'logior channels :key (lambda (c) (ash 1 c)) :initial-value 0))

(defun %mask->channels (mask)
  (loop for c below (integer-length mask) when (logbitp c mask) collect c))

(defun %covered-mask (seg channels)
  "The output channels SEG reaches."
  (let ((map (pos-segment-channel-map seg)))
    (if map
        (loop with mask = 0
              for c from 0
              for entry across map
              unless (eq entry :none) do (setf mask (logior mask (ash 1 c)))
              finally (return mask))
        (%full-mask channels))))

(defun %output-mask (seg item-channels channels)
  "The output channels on which SEG carries an item of its source limited to
ITEM-CHANNELS, which isn't NIL."
  (let ((map (pos-segment-channel-map seg)))
    (if map
        (loop with mask = 0
              for c from 0
              for entry across map
              when (and (listp entry) (intersection entry item-channels))
                do (setf mask (logior mask (ash 1 c)))
              finally (return mask))
        (logand (%channels->mask item-channels) (%full-mask channels)))))

(defun %backward-p (seg)
  "True if SEG plays backward. One output frame reads the same either way."
  (and (pos-segment-reversed-p seg)
       (> (- (pos-segment-out-end seg) (pos-segment-out-start seg)) 1)))

(defun %cov-touches-p (d1 cs1 ce1 d2 cs2 ce2)
  "True if span (D1 CS1 CE1) is immediately followed in source coverage by
span (D2 CS2 CE2) in the same direction."
  (and (= d1 d2)
       (if (plusp d1)
           (= ce1 cs2)
           (= cs1 ce2))))

(defstruct pending-loops
  "What the steps of one edit did to loops and deferred slivers. ORIGINS maps
each loop track made by a step to the loops, from before the edit, that it's
made of; SPAN-ORIGINS tracks those origins per span so trimming off part of a
temporarily joined loop doesn't falsely keep a lost loop. LOST has the loops of
which some step left no whole one. REGION-SLIVERS, LABEL-SLIVERS and SLIVER-META
hold unsettled slivers until the outermost %AS-ONE-EDIT finishes. RAW maps each
settled version made during the edit to its unsettled form for later steps."
  (origins (make-hash-table :test #'eq))
  (span-origins (make-hash-table :test #'eq))
  (lost (make-hash-table :test #'eq))
  (region-slivers (make-hash-table :test #'eq))
  (label-slivers (make-hash-table :test #'eq))
  (sliver-meta (make-hash-table :test #'eq))
  (raw (make-hash-table :test #'eq)))

(defvar *pending-loops* nil
  "The PENDING-LOOPS of the edit that's under way, or NIL outside one.")

(defun %raw (sound)
  "SOUND as later steps of the edit under way see it: before hand-off."
  (or (and *pending-loops* (gethash sound (pending-loops-raw *pending-loops*))) sound))

(defvar *defer-handoff* nil
  "True while intermediate steps of %AS-ONE-EDIT defer sliver hand-off and side-settling.")

(defun %loop-origins (track)
  "The whole loops from before the current edit that TRACK is made of. Outside
an edit of several steps, that's TRACK itself if it's whole."
  (multiple-value-bind (origins found)
      (if *pending-loops* (gethash track (pending-loops-origins *pending-loops*)) (values nil nil))
    (cond (found origins)
          ((%whole-loop-p track) (list track)))))

(defun %span-loop-origins (span obj)
  "The pre-edit whole-loop origins carried by SPAN of OBJ."
  (when (loop-track-p obj)
    (if *pending-loops*
        (multiple-value-bind (origins found)
            (gethash span (pending-loops-span-origins *pending-loops*))
          (if found origins (%loop-origins obj)))
        (%loop-origins obj))))

(defun %item-pieces (item seg mask)
  "The pieces of ITEM that SEG carries (including zero-length pieces when a
span rounds to 0 output frames, so %JOIN-PIECES can hand their coverage off
across segment boundaries). Pieces are returned in forward source playing order;
%FOLLOW-SPANS reverses a backward segment's pieces before sorting by output.
Note: exact rational coverage endpoints can grow denominators across long
chains of coprime region stretches; this is accepted for now."
  (let* ((in-start (pos-segment-in-start seg))
         (in-end (pos-segment-in-end seg))
         (out-start (pos-segment-out-start seg))
         (out-end (pos-segment-out-end seg))
         (in-len (- in-end in-start))
         (out-len (- out-end out-start)))
    (when (and (plusp in-len) (plusp out-len))
      (let* ((ratio (/ out-len in-len))
             (scaled-p (/= in-len out-len))
             (backward (%backward-p seg))
             (item-len (- (item-end item) (item-start item))))
        (if (zerop item-len)
            ;; Zero-length sliver at (item-start item): carry it forward to its
            ;; mapped boundary position. A cut through POS leaves the sliver on
            ;; both sides (:AFTER at IN-START > 0, :BEFORE at IN-END < frames)
            ;; so %SETTLE-SLIVER-SIDES can keep the earlier output's side.
            (let ((pos (item-start item)))
              (when (<= in-start pos in-end)
                (let* ((to (+ out-start
                              (if backward
                                  (floor (+ (* (- in-end pos) ratio) 1/2))
                                  (ceiling (- (* (- pos in-start) ratio) 1/2)))))
                       (side (cond ((and (= pos in-start) (plusp in-start)) :after)
                                   ((and (= pos in-end)
                                         (< in-end (sound-frames (pos-segment-source seg))))
                                    :before)
                                   (t (item-side item))))
                       (origin (or (item-origin item) (item-object item))))
                  (loop for span in (item-spans item)
                        for (nil nil dir cov-start cov-end) = span
                        collect (make-piece :start to :length 0
                                            :dir (if backward (- dir) dir)
                                            :cov-start cov-start :cov-end cov-end
                                            :mask mask :object (item-object item)
                                            :origins (%span-loop-origins span (item-object item))
                                            :origin origin :side side
                                            :src-pos pos :src-heard-p nil)))))
            (let ((raw-spans (or (item-spans item)
                                 (list (list 0 item-len 1 0 item-len)))))
              (loop for span in raw-spans
                    for (offset length dir cov-start cov-end stretch) = span
                    for span-start = (+ (item-start item) offset)
                    for a = (max span-start in-start)
                    for b = (min (+ span-start length) in-end)
                    when (< a b)
                      collect (let* ((f0 (/ (- a span-start) length))
                                     (f1 (/ (- b span-start) length))
                                     (cov-w (- cov-end cov-start))
                                     (sub-cs (if (plusp dir)
                                                 (+ cov-start (* f0 cov-w))
                                                 (- cov-end (* f1 cov-w))))
                                     (sub-ce (if (plusp dir)
                                                 (+ cov-start (* f1 cov-w))
                                                 (- cov-end (* f0 cov-w))))
                                     (out-dir (if backward (- dir) dir))
                                     ;; Reversed regions mirror forward regions at exact 1/2 ties
                                     ;; (using BACKWARD so 1-frame outputs keep forward edges).
                                     (u-start (if backward
                                                  (floor (+ (* (- in-end b) ratio) 1/2))
                                                  (ceiling (- (* (- a in-start) ratio) 1/2))))
                                     (u-end (if backward
                                                (floor (+ (* (- in-end a) ratio) 1/2))
                                                (ceiling (- (* (- b in-start) ratio) 1/2)))))
                                (make-piece :start (+ out-start u-start)
                                            :length (- u-end u-start)
                                            :dir out-dir
                                            :cov-start sub-cs
                                            :cov-end sub-ce
                                            :mask mask
                                            :object (item-object item)
                                            :origins (%span-loop-origins span (item-object item))
                                            :stretch (if scaled-p (cons seg span-start) stretch)
                                            :src-pos a
                                            :src-heard-p t)))))))))

(defun %piece-src-before-p (a b)
  "Orders pieces within one segment in forward source playing order: ascending
SRC-POS, with source slivers before heard spans starting at the same position."
  (or (< (piece-src-pos a) (piece-src-pos b))
      (and (= (piece-src-pos a) (piece-src-pos b))
           (not (piece-src-heard-p a))
           (piece-src-heard-p b))))

(defun %piece-before-p (a b)
  "Orders pieces by start ascending, with zero-length pieces before non-empty
pieces at the same start."
  (or (< (piece-start a) (piece-start b))
      (and (= (piece-start a) (piece-start b))
           (zerop (piece-length a))
           (plusp (piece-length b)))))

(defun %pieces-touch-in-chain-p (p1 p2)
  "True if piece P1 is immediately followed by P2 in a touching chain (same
direction, touching source coverage, and meeting output boundary e1 = s2)."
  (and (%cov-touches-p (piece-dir p1) (piece-cov-start p1) (piece-cov-end p1)
                       (piece-dir p2) (piece-cov-start p2) (piece-cov-end p2))
       (= (+ (piece-start p1) (piece-length p1)) (piece-start p2))))

(defun %handoff-empty-pieces (pieces keep-empty-p)
  "Resolves zero-length pieces in PIECES by splitting PIECES (in playing order)
into contiguous touching chains (an untouching piece breaks the current chain)
and handing each empty piece's coverage to the nearest heard piece in its chain
(earlier output on ties). Chains with no heard pieces keep their slivers
individually when KEEP-EMPTY-P is true, or drop them otherwise."
  (if (every (lambda (p) (plusp (piece-length p))) pieces)
      pieces
      (let ((chains '()))
        (dolist (p pieces)
          (let ((last (first (first chains))))
            (if (and last (%pieces-touch-in-chain-p last p))
                (push p (first chains))
                (push (list p) chains))))
        (setf chains (nreverse (mapcar #'nreverse chains)))
        (let ((result '()))
          (dolist (ch chains)
            (let* ((vec (coerce ch 'vector))
                   (len (length vec))
                   (heard-idx (loop for i below len
                                    when (plusp (piece-length (aref vec i)))
                                      collect i)))
              (cond
                (heard-idx
                 (let ((groups (make-array len :initial-element nil)))
                   (dotimes (i len)
                     (let ((target (if (plusp (piece-length (aref vec i)))
                                       i
                                       (let ((best nil) (best-d most-positive-fixnum))
                                         (dolist (h heard-idx best)
                                           (let ((d (abs (- h i))))
                                             (when (< d best-d)
                                               (setf best h best-d d))))))))
                       (push (aref vec i) (aref groups target))))
                   (dolist (h heard-idx)
                     (let* ((members (nreverse (aref groups h)))
                            (p (copy-piece (aref vec h))))
                       (setf (piece-cov-start p) (reduce #'min members :key #'piece-cov-start)
                             (piece-cov-end p) (reduce #'max members :key #'piece-cov-end)
                             (piece-object p) (piece-object (first members))
                             (piece-objects p) (remove-duplicates (mapcar #'piece-object members) :test #'eq)
                             (piece-origins p) (remove-duplicates
                                                (loop for m in members append (piece-origins m))
                                                :test #'eq))
                       (push p result)))))
                (keep-empty-p
                 (dolist (p ch)
                   (push (copy-piece p) result))))))
          (stable-sort (nreverse result) #'%piece-before-p)))))

(defun %same-origins-p (a b)
  "True if lists A and B contain the same set of loop origins (under EQ)."
  (and (= (length a) (length b))
       (every (lambda (x) (member x b :test #'eq)) a)))

(defun %note-span-origins (span origins)
  (when *pending-loops*
    (setf (gethash span (pending-loops-span-origins *pending-loops*)) origins))
  span)

(defun %join-pieces (pieces mask &optional keep-empty-p defer-p)
  "Joins PIECES, all of one copy of one annotation on the same channels, into
runs. PIECES are in output order and don't overlap."
  (let ((resolved (if defer-p
                      pieces
                      (%handoff-empty-pieces pieces keep-empty-p)))
        (runs '()) (run nil) (saw-sliver-p nil))
    (dolist (p resolved (nreverse runs))
      (let* ((start (piece-start p)) (length (piece-length p))
             (dir (piece-dir p))
             (cov-start (piece-cov-start p)) (cov-end (piece-cov-end p))
             (stretch (and defer-p (piece-stretch p)))
             (p-objs (or (piece-objects p) (list (piece-object p))))
             (p-origins (piece-origins p)))
        (if (zerop length)
            (progn
              (setf saw-sliver-p t)
              (push (make-run :start start :end start :mask mask
                              :spans (list (%note-span-origins (list 0 0 dir cov-start cov-end) p-origins))
                              :objects p-objs
                              :origins (copy-list p-origins)
                              :first-object (piece-object p)
                              :origin (piece-origin p)
                              :side (piece-side p))
                    runs))
            (if (and run
                     (= start (run-end run))
                     (destructuring-bind (offset last-length last-dir last-cs last-ce &optional last-stretch)
                         (first (run-spans run))
                       (declare (ignore offset last-length last-stretch))
                       (and (= dir last-dir)
                            (if (plusp dir)
                                (>= cov-start last-ce)
                                (<= cov-end last-cs)))))
                (let* ((last (first (run-spans run)))
                       (last-offset (first last))
                       (last-length (second last))
                       (last-dir (third last))
                       (last-cs (fourth last))
                       (last-ce (fifth last))
                       (last-stretch (sixth last))
                       (last-origins (when *pending-loops*
                                       (gethash last (pending-loops-span-origins *pending-loops*)))))
                  (if (and (not saw-sliver-p)
                           (= (* (- cov-end cov-start) last-length)
                              (* (- last-ce last-cs) length))
                           (if (plusp dir) (= last-ce cov-start) (= cov-end last-cs))
                           (equal last-stretch stretch)
                           (or (not *pending-loops*) (%same-origins-p last-origins p-origins)))
                      (setf (first (run-spans run))
                            (%note-span-origins
                             (if last-stretch
                                 (list last-offset (+ last-length length) last-dir
                                       (min last-cs cov-start) (max last-ce cov-end) last-stretch)
                                 (list last-offset (+ last-length length) last-dir
                                       (min last-cs cov-start) (max last-ce cov-end)))
                             p-origins))
                      (push (%note-span-origins
                             (if stretch
                                 (list (- start (run-start run)) length dir cov-start cov-end stretch)
                                 (list (- start (run-start run)) length dir cov-start cov-end))
                             p-origins)
                            (run-spans run)))
                  (setf saw-sliver-p nil
                        (run-end run) (+ start length))
                  (dolist (obj p-objs)
                    (pushnew obj (run-objects run) :test #'eq))
                  (dolist (orig p-origins)
                    (pushnew orig (run-origins run) :test #'eq)))
                (progn
                  (setf saw-sliver-p nil
                        run (make-run :start start :end (+ start length) :mask mask
                                      :spans (list (%note-span-origins
                                                    (if stretch
                                                        (list 0 length dir cov-start cov-end stretch)
                                                        (list 0 length dir cov-start cov-end))
                                                    p-origins))
                                      :objects (copy-list p-objs)
                                      :origins (copy-list p-origins)
                                      :first-object (piece-object p)))
                  (push run runs))))))))

(defun %run-span-key (spans)
  "Span comparison key for merging identical runs across channels (ignoring STRETCH)."
  (mapcar (lambda (s) (list (first s) (second s) (third s) (fourth s) (fifth s))) spans))

(defun %runs-of-copy (pieces channels &optional keep-empty-p defer-p)
  "Joins the PIECES of one copy of one annotation, channel by channel. A run
that is the same on several channels is one run."
  (let ((pieces (stable-sort pieces #'%piece-before-p))
        (mask (piece-mask (first pieces))))
    (if (every (lambda (p) (= mask (piece-mask p))) pieces)
        (%join-pieces pieces mask keep-empty-p defer-p)
        (let ((groups '()) (runs '()) (same-runs (make-hash-table :test #'equal)))
          ;; Channels that carry the same pieces give the same runs.
          (dotimes (c channels)
            (let* ((here (remove-if-not (lambda (p) (logbitp c (piece-mask p))) pieces))
                   (group (find here groups :key #'cdr :test #'equal)))
              (cond (group (setf (car group) (logior (car group) (ash 1 c))))
                    (here (push (cons (ash 1 c) here) groups)))))
          (loop for (group-mask . here) in (nreverse groups)
                do (dolist (run (%join-pieces here group-mask keep-empty-p defer-p))
                     (let* ((key (list (run-start run) (%run-span-key (run-spans run))
                                       (when (and defer-p (= (run-start run) (run-end run)))
                                         (cons (run-origin run) (run-side run)))))
                            (same (and (not (and defer-p (= (run-start run) (run-end run))))
                                       (gethash key same-runs))))
                       (if same
                           (setf (run-mask same) (logior (run-mask same) (run-mask run))
                                 (run-objects same) (union (run-objects same) (run-objects run))
                                 (run-origins same) (union (run-origins same) (run-origins run) :test #'eq))
                           (push (setf (gethash key same-runs) run) runs)))))
          (nreverse runs)))))

(defun %segment-carries (seg kind channels)
  "The channel mask on which SEG carries KIND (:REGION or another) when the item
isn't limited to some channels, or NIL if it doesn't carry KIND."
  (ecase (pos-segment-follow seg)
    ((t) (%covered-mask seg channels))
    ((nil) nil)
    (:regions (when (eq kind :region) (%covered-mask seg channels)))
    (:whole (if (eq kind :region) (%covered-mask seg channels) (%full-mask channels)))))

(defun %make-copy-namer ()
  "Returns a function giving a new COPY for each different list of arguments,
and the same one for the same arguments."
  (let ((names (make-hash-table :test #'equal)))
    (lambda (&rest key)
      (or (gethash key names)
          (setf (gethash key names) (%next-annotation-id))))))

(defun %lowest-channel (mask)
  (1- (integer-length (logand mask (- mask)))))

(defun %item-lowest-channel (item)
  (reduce #'min (or (item-channels item) '(0))))

(defun %index-items (items)
  "Returns an ITEM-INDEX of ITEMS, after setting RANK and SHARED-P in each."
  (let ((lowest (make-hash-table :test #'equal)))
    (loop for item in items
          for i from 0
          for key = (cons (item-id item) (item-copy item))
          do (setf (item-rank item) i
                   (gethash key lowest) (min (%item-lowest-channel item)
                                             (gethash key lowest most-positive-fixnum))))
    (dolist (item items)
      (setf (item-shared-p item) (> (%item-lowest-channel item)
                                    (gethash (cons (item-id item) (item-copy item)) lowest)))))
  (let* ((sorted (stable-sort (coerce items 'vector) #'< :key #'item-start))
         (reach (make-array (length sorted)))
         (furthest 0))
    (dotimes (i (length sorted))
      (setf furthest (max furthest (item-end (aref sorted i)))
            (aref reach i) furthest))
    (%make-item-index sorted reach)))

(defun %items-in (index in-start in-end)
  "The items of INDEX that overlap [IN-START, IN-END) (including zero-length
loop slivers at positions in [IN-START, IN-END]), in their original order."
  (let* ((items (item-index-items index))
         (reach (item-index-reach index))
         (low 0) (high (length items)))
    ;; Binary search for the first item from which something reaches IN-START.
    (loop while (< low high)
          do (let ((middle (floor (+ low high) 2)))
               (if (>= (aref reach middle) in-start) (setf high middle) (setf low (1+ middle)))))
    (sort (loop for i from low below (length items)
                for item = (aref items i)
                while (<= (item-start item) in-end)
                when (if (= (item-start item) (item-end item))
                         (<= in-start (item-start item) in-end)
                         (and (< (item-start item) in-end) (> (item-end item) in-start)))
                  collect item)
          #'< :key #'item-rank)))

(defun %item-copy-in (item seg layer namer)
  "The COPY of ITEM that SEG makes in the output. The original stays the
original on the first layer. Where SEG adds channels together, runs of one copy
that were on different channels must stay apart: only the lowest keeps its COPY."
  (let ((copy (if (zerop layer)
                  (item-copy item)
                  (funcall namer :layer layer (item-copy item)))))
    (if (and (item-shared-p item)
             (find-if (lambda (entry)
                        (and (consp entry) (rest entry) (intersection entry (item-channels item))))
                      (pos-segment-channel-map seg)))
        (funcall namer :fold (%item-lowest-channel item) copy)
        copy)))

(defun %spread-runs (runs copy namer)
  "Labels and loops have no channels, so RUNS of one COPY that ended up on
different channels all reach every channel, as separate copies. Returns a list
of (COPY RUN)."
  (let ((lowest (reduce #'min runs :key (lambda (run) (%lowest-channel (run-mask run))))))
    (loop for run in runs
          for channel = (%lowest-channel (run-mask run))
          collect (list (if (= channel lowest) copy (funcall namer :channel channel copy)) run))))

(defun %settle-sliver-sides (buckets order channels)
  "Where an edit used both sides of a cut that had a sliver in it, leaves the
sliver on the side that comes first in the output (per channel)."
  (let ((all-slivers '()))
    (dolist (key order)
      (dolist (p (gethash key buckets))
        (when (and (zerop (piece-length p)) (piece-side p))
          (push p all-slivers))))
    (when all-slivers
      (setf all-slivers (stable-sort (nreverse all-slivers) #'< :key #'piece-start))
      (dotimes (c channels)
        (let ((first-side (make-hash-table :test #'eq)))
          (dolist (p all-slivers)
            (when (logbitp c (piece-mask p))
              (let* ((origin (piece-origin p))
                     (seen (gethash origin first-side)))
                (cond ((null seen)
                       (setf (gethash origin first-side) (piece-side p)))
                      ((not (eq seen (piece-side p)))
                       (setf (piece-mask p) (logandc2 (piece-mask p) (ash 1 c))))))))))
      (dolist (key order)
        (setf (gethash key buckets)
              (delete-if (lambda (p) (zerop (piece-mask p))) (gethash key buckets)))))))

(defun %follow-spans (map channels kind items-of namer &optional defer-p)
  "Follows items through MAP. ITEMS-OF returns a source's items. Returns a list
of (ID COPY RUN)."
  (let ((buckets (make-hash-table :test #'equal))
        (order '())
        (items (make-hash-table :test #'eq)))
    (dolist (source (%map-sources map))
      (setf (gethash source items) (%index-items (funcall items-of source))))
    (loop for layer in map
          for index from 0
          do (dolist (seg (stable-sort (copy-list layer) #'< :key #'pos-segment-out-start))
               (when (and (pos-segment-source seg) (%segment-carries seg kind channels))
                 (let ((seg-entries '()))
                   (dolist (item (%items-in (gethash (pos-segment-source seg) items)
                                            (pos-segment-in-start seg) (pos-segment-in-end seg)))
                     (let ((mask (if (item-channels item)
                                     (%output-mask seg (item-channels item) channels)
                                     (%segment-carries seg kind channels))))
                       (unless (zerop mask)
                         (let ((key (cons (item-id item) (%item-copy-in item seg index namer))))
                           (dolist (piece (%item-pieces item seg mask))
                             (push (cons key piece) seg-entries))))))
                   (setf seg-entries (stable-sort (nreverse seg-entries) #'%piece-src-before-p :key #'cdr))
                   (when (%backward-p seg)
                     (setf seg-entries (nreverse seg-entries)))
                   (dolist (entry seg-entries)
                     (let ((key (car entry)) (piece (cdr entry)))
                       (unless (gethash key buckets) (push key order))
                       (push piece (gethash key buckets))))))))
    (setf order (nreverse order))
    (dolist (key order)
      (setf (gethash key buckets) (nreverse (gethash key buckets))))
    (unless defer-p
      (%settle-sliver-sides buckets order channels))
    (loop for key in order
          for copy-pieces = (gethash key buckets)
          for runs = (and copy-pieces (%runs-of-copy copy-pieces channels (eq kind :loop) defer-p))
          when runs
            nconc (loop for (copy run) in (if (eq kind :region)
                                              (mapcar (lambda (run) (list (cdr key) run)) runs)
                                              (%spread-runs runs (cdr key) namer))
                        collect (list (car key) copy run)))))

(defun %run-channels (run object-channels channels)
  "The channel list for RUN, or NIL for every channel. Keeps OBJECT-CHANNELS in
the order it was written if it's still right."
  (let ((mask (run-mask run)))
    (cond ((= mask (%full-mask channels)) nil)
          ((and object-channels (= mask (%channels->mask object-channels))) object-channels)
          (t (%mask->channels mask)))))

;;; Following single positions (marks, and regions and labels of no length)

(defun %follow-point (position seg)
  "The output position to which SEG carries POSITION of its source, or NIL. The
end of a sound has no sample of its own, so it follows the last one."
  (let* ((in-start (pos-segment-in-start seg)) (in-end (pos-segment-in-end seg))
         (out-start (pos-segment-out-start seg)) (out-end (pos-segment-out-end seg))
         (in-len (- in-end in-start)) (out-len (- out-end out-start))
         (reversed (pos-segment-reversed-p seg)))
    (when (and (plusp in-len) (plusp out-len))
      (let ((ratio (/ out-len in-len)))
        (cond ((and (<= in-start position) (< position in-end))
               (if reversed
                   (+ out-start (max 0 (floor (- (* (- in-end position) ratio) 1/2))))
                   (+ out-start (ceiling (- (* (- position in-start) ratio) 1/2)))))
              ((= position in-end (sound-frames (pos-segment-source seg)))
               (if reversed out-start out-end)))))))

(defun %follow-points (map channels kind points-of)
  "Follows points through MAP. POINTS-OF returns a list of (OBJECT ID POSITION
CHANNELS) for a source. Returns a list of (OBJECT POSITION MASK), without
repeats of an annotation at one position."
  (let ((found (make-hash-table :test #'equal))
        (order '())
        (points (make-hash-table :test #'eq)))
    (dolist (source (%map-sources map))
      (setf (gethash source points) (funcall points-of source)))
    (dolist (layer map)
      (dolist (seg layer)
        (when (and (pos-segment-source seg) (%segment-carries seg kind channels))
          (loop for (object id position limited) in (gethash (pos-segment-source seg) points)
                for to = (%follow-point position seg)
                for mask = (if limited
                               (%output-mask seg limited channels)
                               (%segment-carries seg kind channels))
                when (and to (plusp mask))
                  do (let* ((key (cons id to)) (entry (gethash key found)))
                       (if entry
                           (setf (third entry) (logior (third entry) mask))
                           (push (setf (gethash key found) (list object to mask)) order)))))))
    (stable-sort (nreverse order) #'< :key #'second)))

;;; What each kind of annotation becomes

(defun %sliver-origin (obj)
  (when *pending-loops*
    (car (gethash obj (pending-loops-sliver-meta *pending-loops*)))))

(defun %sliver-side (obj)
  (when *pending-loops*
    (cdr (gethash obj (pending-loops-sliver-meta *pending-loops*)))))

(defun %record-sliver-meta (obj run)
  (when (and *pending-loops* (= (run-start run) (run-end run)))
    (setf (gethash obj (pending-loops-sliver-meta *pending-loops*))
          (cons (run-origin run) (run-side run))))
  obj)

(defun %derive-regions (map channels namer &optional defer-p)
  "Returns (VALUES REGIONS PENDING-SLIVERS)."
  (let ((heard '())
        (slivers '()))
    (loop for (id copy run)
            in (%follow-spans map channels :region
                              (lambda (source &aux (source (%raw source)))
                                (append
                                 (loop for r in (sound-regions source)
                                       when (< (region-start r) (region-end r))
                                         collect (make-item r (region-id r) (region-copy r)
                                                            (region-start r) (region-end r)
                                                            (region-spans r) (region-channels r)))
                                 (when *pending-loops*
                                   (loop for r in (gethash source (pending-loops-region-slivers *pending-loops*))
                                         collect (make-item r (region-id r) (region-copy r)
                                                            (region-start r) (region-end r)
                                                            (region-spans r) (region-channels r)
                                                            (%sliver-origin r) (%sliver-side r))))))
                              namer defer-p)
          for r = (first (run-objects run))
          for made = (%make-region :id id :copy copy :name (region-name r) :text (region-text r)
                                   :channels (%run-channels run (region-channels r) channels)
                                   :start (run-start run) :end (run-end run)
                                   :spans (reverse (run-spans run)))
          do (if (= (run-start run) (run-end run))
                 (push (%record-sliver-meta made run) slivers)
                 (push made heard)))
    (let ((points (loop for (r position mask)
                          in (%follow-points map channels :region
                                             (lambda (source &aux (source (%raw source)))
                                               (loop for r in (sound-regions source)
                                                     when (= (region-start r) (region-end r))
                                                       collect (list r (region-id r) (region-start r)
                                                                     (region-channels r)))))
                        collect (%make-region :id (region-id r) :copy (region-copy r)
                                              :name (region-name r) :text (region-text r)
                                              :channels (%run-channels (make-run :mask mask) (region-channels r)
                                                                       channels)
                                              :start position :end position))))
      (values (stable-sort (nconc (nreverse heard) points) #'< :key #'region-start)
              (nreverse slivers)))))

(defun %derive-labels (map channels namer &optional defer-p)
  "Returns (VALUES LABELS PENDING-SLIVERS)."
  (let ((heard '())
        (slivers '()))
    (loop for (id copy run)
            in (%follow-spans map channels :label
                              (lambda (source &aux (source (%raw source)))
                                (append
                                 (loop for l in (sound-labels source)
                                       when (< (label-start l) (label-end l))
                                         collect (make-item l (label-id l) (label-copy l)
                                                            (label-start l) (label-end l)
                                                            (label-spans l)))
                                 (when *pending-loops*
                                   (loop for l in (gethash source (pending-loops-label-slivers *pending-loops*))
                                         collect (make-item l (label-id l) (label-copy l)
                                                            (label-start l) (label-end l)
                                                            (label-spans l) nil
                                                            (%sliver-origin l) (%sliver-side l))))))
                              namer defer-p)
          for l = (first (run-objects run))
          for made = (%make-label :id id :copy copy :name (label-name l) :text (label-text l)
                                  :start (run-start run) :end (run-end run)
                                  :spans (reverse (run-spans run)))
          do (if (= (run-start run) (run-end run))
                 (push (%record-sliver-meta made run) slivers)
                 (push made heard)))
    (let ((points (loop for (l position)
                          in (%follow-points map channels :label
                                             (lambda (source &aux (source (%raw source)))
                                               (loop for l in (sound-labels source)
                                                     when (= (label-start l) (label-end l))
                                                       collect (list l (label-id l) (label-start l) nil))))
                        collect (%make-label :id (label-id l) :copy (label-copy l)
                                             :name (label-name l) :text (label-text l)
                                             :start position :end position))))
      (values (stable-sort (nconc (nreverse heard) points) #'< :key #'label-start)
              (nreverse slivers)))))

(defun %derive-marks (map channels)
  (loop for (m position)
          in (%follow-points map channels :mark
                             (lambda (source)
                               (loop for m in (sound-marks source)
                                     collect (list m (mark-id m) (mark-position m) nil))))
        collect (%make-mark :id (mark-id m) :name (mark-name m) :text (mark-text m)
                            :position position)))

(defun %note-origins (track sources)
  "Records during an edit of several steps that TRACK is made of the loops SOURCES."
  (when *pending-loops*
    (setf (gethash track (pending-loops-origins *pending-loops*))
          (remove-duplicates (loop for tr in sources append (%loop-origins tr)))))
  track)

(defun %warn-lost-loop (track)
  (warn "Loop [~D, ~D) did not survive edit and was dropped."
        (loop-track-start track) (loop-track-end track)))

(defun %settle-sound-after-edit (sound)
  "Finalizes deferred slivers on SOUND, returning a new immutable SOUND with
settled regions, labels, loops and metadata."
  (if (zerop (sound-frames sound))
      sound
      (let* ((*defer-handoff* nil)
             (map (identity-map sound :kept t))
             (channels (sound-channels sound))
             (namer (%make-copy-namer))
             (tracks (%derive-loops sound map channels namer nil))
             (regions (%derive-regions map channels namer nil))
             (labels (%derive-labels map channels namer nil))
             (meta (copy-plist (sound-metadata sound)))
             (loops (loop for tr in tracks
                          when (%whole-loop-p tr)
                            collect (list :mode (loop-track-mode tr) :start (loop-track-start tr)
                                          :end (loop-track-end tr) :count (loop-track-count tr)))))
        (if loops (setf (getf meta :loops) loops) (remf meta :loops))
        (%make-sound :frames (sound-frames sound) :rate (sound-rate sound)
                     :channels channels :format (sound-format sound)
                     :parent (sound-parent sound) :operation (sound-operation sound)
                     :metadata meta :loop-tracks tracks
                     :regions (copy-list regions) :marks (copy-list (sound-marks sound))
                     :labels (copy-list labels)
                     :exact-pcm-bits (sound-exact-pcm-bits sound)
                     :dither-none-bits (sound-dither-none-bits sound)
                     :snapshot-name (sound-snapshot-name sound)
                     :op-kind (sound-op-kind sound) :op-fn (sound-op-fn sound)
                     :analysis-fn (sound-analysis-fn sound)
                     :pull-parent-p (sound-pull-parent-p sound)
                     :segment-map (sound-segment-map sound)
                     :source (sound-source sound)))))

(defun %call-as-one-edit (parent thunk)
  "Calls THUNK, which edits PARENT in several steps, and returns its result. The
steps don't warn about loops and defer sliver hand-off until the whole edit
finishes. Each loop of PARENT, and each that some step lost, gives one warning
if it isn't whole in the result, whichever versions of it the steps used."
  (if *pending-loops*
      (funcall thunk)                   ; part of a larger edit
      (let* ((*pending-loops* (make-pending-loops))
             (*defer-handoff* t)
             (result (funcall thunk))
             (kept (make-hash-table))
             ;; The result may not be made from PARENT at all, so PARENT's loops
             ;; count even if no step lost them.
             (own (when (soundp result)
                    (remove-if-not #'%whole-loop-p (sound-loop-tracks parent)))))
        (when (soundp result)
          (dolist (tr (sound-loop-tracks result))
            (when (%whole-loop-p tr)
              (dolist (origin (%loop-origins tr))
                (setf (gethash (loop-track-name origin) kept) t)))))
        ;; Warning about a loop once settles it. PARENT's own position for it is
        ;; the one to report, so PARENT's loops come first.
        (let ((lost (pending-loops-lost *pending-loops*)))
          (dolist (tr (append own
                              (loop for tr being the hash-keys of lost collect tr)))
            (unless (gethash (loop-track-name tr) kept)
              (setf (gethash (loop-track-name tr) kept) t)
              (%warn-lost-loop tr))))
        result)))

(defmacro %as-one-edit ((parent) &body body)
  `(%call-as-one-edit ,parent (lambda () ,@body)))

(defun %derive-loops (parent map channels namer &optional defer-p)
  "Returns the loop tracks for the output, whole and cut off, and reports each
loop that is lost: with a warning, or to the edit that this is a step of."
  (let ((runs (stable-sort
               (%follow-spans map channels :loop
                              (lambda (source &aux (source (%raw source)))
                                (loop for tr in (sound-loop-tracks source)
                                      collect (make-item tr (loop-track-id tr) (loop-track-copy tr)
                                                         (loop-track-start tr) (loop-track-end tr)
                                                         (loop-track-spans tr) nil
                                                         (%sliver-origin tr) (%sliver-side tr))))
                              namer defer-p)
               #'< :key (lambda (entry) (run-start (third entry)))))
        (names (make-hash-table))
        (kept (make-hash-table :test #'eq)))
    (prog1
        (loop for (id copy run) in runs
              for first = (run-first-object run)
              for spans = (reverse (run-spans run))
              ;; A loop is whole iff its spans cover [0, orig-length) continuously
              ;; without gaps and occupy at least one output frame.
              for whole = (and (< (run-start run) (run-end run))
                               (%whole-spans-p spans (loop-track-length first)))
              for name = (loop-track-name first)
              for origins = (run-origins run)
              do (when whole
                   ;; The next whole copy of a loop is a loop of its own.
                   (when (gethash name names) (setf name (%next-annotation-id)))
                   (setf (gethash name names) t)
                   (dolist (origin origins) (setf (gethash origin kept) t)))
              collect (let ((made (make-loop-track :id id :copy copy :mode (loop-track-mode first)
                                                   :count (loop-track-count first)
                                                   :length (loop-track-length first)
                                                   :start (run-start run) :end (run-end run)
                                                   :spans spans :name name)))
                        (when *pending-loops*
                          (setf (gethash made (pending-loops-origins *pending-loops*)) origins))
                        (%record-sliver-meta made run)))
      (dolist (source (adjoin parent (%map-sources map)))
        (dolist (tr (sound-loop-tracks (%raw source)))
          (when (%whole-loop-p tr)
            (dolist (origin (%loop-origins tr))
              (unless (gethash origin kept)
                (if *pending-loops*
                    (setf (gethash origin (pending-loops-lost *pending-loops*)) t)
                    (%warn-lost-loop origin))))))))))

;;; Exactness

(defconstant +silence-bits+ 1 "Silence is exact at every bit depth.")

(defun %overlapping-p (map)
  "True if two layers of MAP put audio on the same frame."
  (when (rest map)
    (loop with reached = 0
          for seg in (sort (loop for layer in map append (copy-list layer))
                           #'< :key #'pos-segment-out-start)
          thereis (< (pos-segment-out-start seg) reached)
          do (setf reached (max reached (pos-segment-out-end seg))))))

(defun %unscaled-segment-p (seg)
  (= (- (pos-segment-out-end seg) (pos-segment-out-start seg))
     (- (pos-segment-in-end seg) (pos-segment-in-start seg))))

(defun %derive-exactness (map)
  "Returns (VALUES EXACT-BITS NONE-BITS) for the output of MAP.
EXACT-BITS is the greatest depth of the sources if all are exact. NONE-BITS is a
depth at which some source opted out of dithering, and at which every other one
did too or is exact. Time-scaled segments never preserve exactness."
  (when (and (every (lambda (layer)
                      (every (lambda (seg)
                               (and (pos-segment-kept-p seg)
                                    (or (null (pos-segment-source seg))
                                        (%unscaled-segment-p seg))))
                             layer))
                    map)
             (not (%overlapping-p map)))
    (let ((sources (%map-sources map)))
      (values (cond ((null sources) +silence-bits+)
                    ((every #'sound-exact-pcm-bits sources)
                     (reduce #'max sources :key #'sound-exact-pcm-bits)))
              (loop for bits in (remove nil (mapcar #'sound-dither-none-bits sources))
                    when (every (lambda (source)
                                  (let ((exact (sound-exact-pcm-bits source)))
                                    (or (eql bits (sound-dither-none-bits source))
                                        (and exact (<= exact bits)))))
                                sources)
                      return bits)))))

(defun %unchanged-audio-p (sound original)
  "True if SOUND holds exactly ORIGINAL's samples, going by segment maps only."
  (labels ((channels-in-place-p (seg)
             (let ((map (pos-segment-channel-map seg)))
               (or (null map)
                   (loop for c from 0
                         for entry across map
                         always (or (eq entry :none) (equal entry (list c)))))))
           (same-p (s start end offset)
             ;; Frames [START, END) of S are ORIGINAL's, shifted by OFFSET.
             (cond
               ((eq s original) (zerop offset))
               ((or (null (sound-segment-map s)) (rest (sound-segment-map s))) nil)
               ;; Going through single floats rounds.
               ((not (eq (sound-format s) (sound-format original))) nil)
               (t
                (let ((covered 0))
                  (and
                   (loop for seg in (first (sound-segment-map s))
                         for a = (max start (pos-segment-out-start seg))
                         for b = (min end (pos-segment-out-end seg))
                         for shift = (- (pos-segment-in-start seg) (pos-segment-out-start seg))
                         always (or (>= a b)
                                    (progn
                                      (incf covered (* (- b a)
                                                       (logcount (%covered-mask seg (sound-channels s)))))
                                      (and (pos-segment-source seg)
                                           (pos-segment-kept-p seg)
                                           (%unscaled-segment-p seg)
                                           (not (%backward-p seg))
                                           (channels-in-place-p seg)
                                           (same-p (pos-segment-source seg) (+ a shift) (+ b shift)
                                                   (- offset shift))))))
                   (= covered (* (- end start) (sound-channels s)))))))))
    (and (= (sound-frames sound) (sound-frames original))
         (= (sound-rate sound) (sound-rate original))
         (= (sound-channels sound) (sound-channels original))
         (same-p sound 0 (sound-frames sound) 0))))

;;; File metadata

(defun %strip-dither-meta (metadata)
  (let ((copy (copy-plist metadata)))
    (remf copy :dither)
    copy))

(defun %parent-in-place-p (parent map)
  "True if every frame of PARENT is still at its own position, unscaled and
unreversed (even a 1-frame reverse mirrors its end mark 1 -> 0)."
  (loop for seg in (first map)
          thereis (and (eq parent (pos-segment-source seg))
                       (= 0 (pos-segment-in-start seg) (pos-segment-out-start seg))
                       (= (pos-segment-in-end seg) (sound-frames parent))
                       (= (pos-segment-out-end seg) (sound-frames parent))
                       (not (pos-segment-reversed-p seg)))))

(defun %derive-metadata (parent map tracks none-bits rate)
  "PARENT's metadata after the edit: :LOOPS come from TRACKS, the BWF time
reference moves with the start (and scales on sample-rate change), and entries
that no longer hold are removed."
  (let ((meta (%strip-dither-meta (sound-metadata parent)))
        (loops (loop for tr in tracks
                     when (%whole-loop-p tr)
                       collect (list :mode (loop-track-mode tr) :start (loop-track-start tr)
                                     :end (loop-track-end tr) :count (loop-track-count tr))))
        (bwf (getf (sound-metadata parent) :bwf))
        (in-rate (sound-rate parent)))
    (if loops (setf (getf meta :loops) loops) (remf meta :loops))
    ;; Raw file markers keep the positions they had in the file.
    (unless (and (= rate in-rate) (%parent-in-place-p parent map)) (remf meta :markers))
    (when (and bwf (integerp (getf bwf :time-reference)))
      (let ((first-seg (loop for layer in map
                               thereis (find-if (lambda (seg)
                                                  (and (eq parent (pos-segment-source seg))
                                                       (not (pos-segment-reversed-p seg))))
                                                layer))))
        (cond
          (first-seg
           (let* ((new (copy-plist bwf))
                  (shifted (+ (getf bwf :time-reference) (pos-segment-in-start first-seg)))
                  (scaled (if (= rate in-rate)
                              shifted
                              (round (* shifted (/ rate in-rate))))))
             (setf (getf new :time-reference)
                   (max 0 (- scaled (pos-segment-out-start first-seg)))
                   (getf meta :bwf) new)))
          ((and (= 0 (sound-frames parent)) (/= rate in-rate))
           (let ((new (copy-plist bwf)))
             (setf (getf new :time-reference)
                   (max 0 (round (* (getf bwf :time-reference) (/ rate in-rate))))
                   (getf meta :bwf) new))))))
    (when none-bits (setf (getf meta :dither) :none))
    meta))

;;; The one way to make a sound from another

(defun %untouched-p (parent map rate)
  "True if MAP is just PARENT in place at the same sample rate, so its
annotations stay as they are."
  (and (= rate (sound-rate parent))
       (null (rest map))
       (%parent-in-place-p parent map)
       (let ((seg (first (first map))))
         (and (null (pos-segment-channel-map seg)) (eq t (pos-segment-follow seg))))
       (notany #'pos-segment-source (rest (first map)))))

(defun %derive-sound (parent operation map
                      &key (frames (sound-frames parent)) (rate (sound-rate parent))
                        (channels (sound-channels parent)) (format (sound-format parent))
                        op-kind op-fn analysis-fn (pull-parent-p t) snapshot-name
                        annotations exact-bits none-bits)
  "Makes the version of PARENT that OPERATION returns. Regions, marks, labels,
loops, exactness and position-dependent metadata all come from MAP. Only an
operation that edits annotations passes ANNOTATIONS, a list of regions, marks
and labels; only DITHER passes EXACT-BITS or NONE-BITS."
  (let* ((empty-kept (and (= 0 (sound-frames parent) frames)
                          (every #'null map)))
         (untouched (or (and empty-kept (= rate (sound-rate parent)))
                        (%untouched-p parent map rate)))
         (defer-p (and *defer-handoff* (not (null *pending-loops*))))
         (namer (%make-copy-namer)))
    (multiple-value-bind (map-exact-bits map-none-bits) (%derive-exactness map)
      (let* ((none-bits (or none-bits (unless exact-bits map-none-bits)))
             (tracks (if untouched
                         ;; Each version has its own, so that a later edit can
                         ;; tell which version's loop it lost.
                         (loop for tr in (sound-loop-tracks (%raw parent))
                               for cp = (%note-origins (copy-loop-track tr) (list tr))
                               do (when (and *pending-loops* (= (loop-track-start tr) (loop-track-end tr)))
                                    (let ((meta (gethash tr (pending-loops-sliver-meta *pending-loops*))))
                                      (when meta
                                        (setf (gethash cp (pending-loops-sliver-meta *pending-loops*)) meta))))
                               collect cp)
                         (%derive-loops parent map channels namer defer-p)))
             (metadata (if untouched
                           (let ((meta (%strip-dither-meta (sound-metadata parent))))
                             (when none-bits (setf (getf meta :dither) :none))
                             meta)
                           (%derive-metadata parent map tracks none-bits rate)))
             (reg-slivers nil)
             (lbl-slivers nil))
        (destructuring-bind (regions marks labels)
            (cond (annotations
                   (when *pending-loops*
                     (let ((raw (%raw parent)))
                       (flet ((edit (new old raws id)
                                ;; Apply the same annotation additions/removals to the raw list.
                                (let ((gone (mapcar id (set-difference old new :test #'eq))))
                                  (append (remove-if (lambda (x) (member (funcall id x) gone)) raws)
                                          (set-difference new old :test #'eq))))
                              (still (new old raws id name-fn remove-op)
                                (let* ((gone (mapcar id (set-difference old new :test #'eq)))
                                       (rem-name (and (consp operation) (eq (first operation) remove-op)
                                                      (second operation))))
                                  (remove-if (lambda (x)
                                               (or (member (funcall id x) gone)
                                                   (and rem-name (equal (funcall name-fn x) rem-name))))
                                             raws))))
                         (destructuring-bind (regions marks labels) annotations
                           (setf reg-slivers (still regions (sound-regions parent)
                                                    (gethash raw (pending-loops-region-slivers *pending-loops*))
                                                    #'region-id #'region-name :remove-region)
                                 lbl-slivers (still labels (sound-labels parent)
                                                    (gethash raw (pending-loops-label-slivers *pending-loops*))
                                                    #'label-id #'label-name :remove-label)
                                 annotations (list (edit regions (sound-regions parent) (sound-regions raw) #'region-id)
                                                   marks
                                                   (edit labels (sound-labels parent) (sound-labels raw) #'label-id)))))))
                   annotations)
                  ((or untouched empty-kept)
                   (when *pending-loops*
                     (setf reg-slivers (gethash (%raw parent) (pending-loops-region-slivers *pending-loops*))
                           lbl-slivers (gethash (%raw parent) (pending-loops-label-slivers *pending-loops*))))
                   (list (sound-regions (%raw parent)) (sound-marks parent) (sound-labels (%raw parent))))
                  (t
                   (multiple-value-bind (regs rsl) (%derive-regions map channels namer defer-p)
                     (multiple-value-bind (lbls lsl) (%derive-labels map channels namer defer-p)
                       (setf reg-slivers rsl lbl-slivers lsl)
                       (list regs (%derive-marks map channels) lbls)))))
          (let ((sound (%make-sound :frames frames :rate rate :channels channels :format format
                                    :parent parent :operation operation
                                    :metadata metadata :loop-tracks tracks
                                    :regions (copy-list regions) :marks (copy-list marks) :labels (copy-list labels)
                                    :exact-pcm-bits (or exact-bits map-exact-bits)
                                    :dither-none-bits none-bits
                                    :snapshot-name snapshot-name
                                    :op-kind op-kind :op-fn op-fn :analysis-fn analysis-fn
                                    :pull-parent-p pull-parent-p :segment-map map)))
            (when *pending-loops*
              (when reg-slivers
                (setf (gethash sound (pending-loops-region-slivers *pending-loops*)) reg-slivers))
              (when lbl-slivers
                (setf (gethash sound (pending-loops-label-slivers *pending-loops*)) lbl-slivers))
              (let ((settled (%settle-sound-after-edit sound)))
                (setf (gethash settled (pending-loops-raw *pending-loops*)) sound
                      sound settled)))
            sound))))))
