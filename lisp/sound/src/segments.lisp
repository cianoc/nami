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

;;; Following spans of audio the old way. Nothing uses it any more: annotations follow as lanes,
;;; below.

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
  start length dir cov-start cov-end mask object objects origins origin-intervals
  stretch origin side src-pos src-heard-p seq)

(defstruct run
  "Pieces joined into one region, label or loop of the output. SPANS are as in
annotations.lisp, but in reverse order until the run is finished. OBJECTS are
what it's made of, in no order; FIRST-OBJECT is where its first part is from."
  start end spans mask objects origins origin-intervals first-object origin side seq)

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
made of; ORIGIN-INTERVALS maps each loop track to ((REL-START REL-END ORIGINS) ...)
so trimming off part of a temporarily joined loop drops its origins without
splitting equal-rate spans. LOST has the loops of which some step left no whole
one. SLIVER-META holds unsettled slivers until the outermost %AS-ONE-EDIT finishes.
LAYOUTS has a plist of the layouts of each settled version made during the edit, by
kind, with its :KEPT loops (see %SETTLE-LOOPS), and RAW its unsettled form, for later steps."
  (origins (make-hash-table :test #'eq))
  (origin-intervals (make-hash-table :test #'eq))
  (lost (make-hash-table :test #'eq))
  (layouts (make-hash-table :test #'eq))
  (sliver-meta (make-hash-table :test #'eq))
  (raw (make-hash-table :test #'eq)))

(defvar *pending-loops* nil
  "The PENDING-LOOPS of the edit that's under way, or NIL outside one.")

(defun %raw (sound)
  "SOUND as later steps of the edit under way see it: before hand-off. Of its regions and
labels, they read only those of no length; the others are in SOUND's layouts."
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

(defun %track-origin-intervals (track)
  "Returns ((REL-START REL-END ORIGINS) ...) for LOOP-TRACK TRACK."
  (multiple-value-bind (intervals found)
      (if *pending-loops*
          (gethash track (pending-loops-origin-intervals *pending-loops*))
          (values nil nil))
    (if found
        intervals
        (list (list 0 (- (loop-track-end track) (loop-track-start track))
                    (%loop-origins track))))))

(defun %clip-origin-intervals (obj item-start a b out-len scaled-p backward)
  "Computes (VALUES ORIGINS ORIGIN-INTERVALS) for the piece mapping source
frames [A, B) of OBJ (starting at ITEM-START) to OUT-LEN output frames."
  (when (loop-track-p obj)
    (let ((rel-a (- a item-start))
          (rel-b (- b item-start))
          (intervals (%track-origin-intervals obj))
          (all-origs '())
          (clipped '()))
      (dolist (iv intervals)
        (destructuring-bind (is ie origs) iv
          (let ((ca (max rel-a is))
                (cb (min rel-b ie)))
            (when (< ca cb)
              (dolist (o origs) (pushnew o all-origs :test #'eq))
              (unless scaled-p
                (let ((p0 (if backward (- rel-b cb) (- ca rel-a)))
                      (p1 (if backward (- rel-b ca) (- cb rel-a))))
                  (push (list p0 p1 origs) clipped)))))))
      (values all-origs
              (if scaled-p
                  (list (list 0 out-len all-origs))
                  (nreverse clipped))))))

(defun %cut-side (dir heard-side)
  "The side of a cut, :BEFORE or :AFTER, that a sliver playing in direction DIR
is on in its own direction, if it's heard on HEARD-SIDE. Reversing the sliver
changes both DIR and the side as heard, so this side stays the same."
  (cond ((plusp dir) heard-side)
        ((eq heard-side :before) :after)
        (t :before)))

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
            ;; so %SETTLE-SLIVER-SIDES can keep the earlier output's side for
            ;; each cut independently.
            (let ((pos (item-start item)))
              (when (<= in-start pos in-end)
                (let* ((to (+ out-start
                              (if backward
                                  (floor (+ (* (- in-end pos) ratio) 1/2))
                                  (ceiling (- (* (- pos in-start) ratio) 1/2)))))
                       (cut-side (cond ((and (= pos in-start) (plusp in-start)) :after)
                                       ((and (= pos in-end)
                                             (< in-end (sound-frames (pos-segment-source seg))))
                                        :before))))
                  (loop for span in (item-spans item)
                        for (nil nil dir cov-start cov-end) = span
                        ;; Only a settled loop part has no origin yet: it's its own.
                        for origin = (or (item-origin item) (item-object item))
                        for side = (if cut-side
                                       (append (item-side item) (list (%cut-side dir cut-side)))
                                       (item-side item))
                        for origs = (when (loop-track-p (item-object item))
                                      (%loop-origins (item-object item)))
                        collect (make-piece :start to :length 0
                                            :dir (if backward (- dir) dir)
                                            :cov-start cov-start :cov-end cov-end
                                            :mask mask :object (item-object item)
                                            :origins origs
                                            :origin-intervals (when origs (list (list 0 0 origs)))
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
                                                (ceiling (- (* (- b in-start) ratio) 1/2))))
                                     (out-piece-len (- u-end u-start)))
                                (multiple-value-bind (origs ivs)
                                    (%clip-origin-intervals (item-object item) (item-start item)
                                                            a b out-piece-len scaled-p backward)
                                  (make-piece :start (+ out-start u-start)
                                              :length out-piece-len
                                              :dir out-dir
                                              :cov-start sub-cs
                                              :cov-end sub-ce
                                              :mask mask
                                              :object (item-object item)
                                              :origins origs
                                              :origin-intervals ivs
                                              :stretch (if scaled-p (cons seg span-start) stretch)
                                              :src-pos a
                                              :src-heard-p t))))))))))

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
                            (p (copy-piece (aref vec h)))
                            (all-origs (remove-duplicates
                                        (loop for m in members append (piece-origins m))
                                        :test #'eq)))
                       (setf (piece-cov-start p) (reduce #'min members :key #'piece-cov-start)
                             (piece-cov-end p) (reduce #'max members :key #'piece-cov-end)
                             (piece-object p) (piece-object (first members))
                             (piece-objects p) (remove-duplicates (mapcar #'piece-object members) :test #'eq)
                             (piece-origins p) all-origs
                             (piece-origin-intervals p) (if (rest members)
                                                            (list (list 0 (piece-length p) all-origs))
                                                            (piece-origin-intervals p)))
                       (push p result)))))
                (keep-empty-p
                 (dolist (p ch)
                   (push (copy-piece p) result))))))
          (stable-sort (nreverse result) #'%piece-before-p)))))

(defun %shift-origin-intervals (intervals offset)
  (loop for (a b origs) in intervals
        collect (list (+ a offset) (+ b offset) origs)))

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
             (p-origins (piece-origins p))
             (p-ivs (piece-origin-intervals p)))
        (if (zerop length)
            (progn
              (setf saw-sliver-p t)
              (push (make-run :start start :end start :mask mask
                              :spans (list (list 0 0 dir cov-start cov-end))
                              :objects p-objs
                              :origins (copy-list p-origins)
                              :origin-intervals (copy-list p-ivs)
                              :first-object (piece-object p)
                              :origin (piece-origin p)
                              :side (piece-side p)
                              :seq (piece-seq p))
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
                       (last-stretch (sixth last)))
                  (if (and (not saw-sliver-p)
                           (= (* (- cov-end cov-start) last-length)
                              (* (- last-ce last-cs) length))
                           (if (plusp dir) (= last-ce cov-start) (= cov-end last-cs))
                           (equal last-stretch stretch))
                      (setf (first (run-spans run))
                            (if last-stretch
                                (list last-offset (+ last-length length) last-dir
                                      (min last-cs cov-start) (max last-ce cov-end) last-stretch)
                                (list last-offset (+ last-length length) last-dir
                                      (min last-cs cov-start) (max last-ce cov-end))))
                      (push (if stretch
                                (list (- start (run-start run)) length dir cov-start cov-end stretch)
                                (list (- start (run-start run)) length dir cov-start cov-end))
                            (run-spans run)))
                  (setf saw-sliver-p nil
                        (run-end run) (+ start length)
                        (run-origin-intervals run)
                        (nconc (run-origin-intervals run)
                               (%shift-origin-intervals p-ivs (- start (run-start run)))))
                  (dolist (obj p-objs)
                    (pushnew obj (run-objects run) :test #'eq))
                  (dolist (orig p-origins)
                    (pushnew orig (run-origins run) :test #'eq)))
                (progn
                  (setf saw-sliver-p nil
                        run (make-run :start start :end (+ start length) :mask mask
                                      :spans (list (if stretch
                                                       (list 0 length dir cov-start cov-end stretch)
                                                       (list 0 length dir cov-start cov-end)))
                                      :objects (copy-list p-objs)
                                      :origins (copy-list p-origins)
                                      :origin-intervals (copy-list p-ivs)
                                      :first-object (piece-object p)
                                      :seq (piece-seq p)))
                  (push run runs))))))))

(defun %merge-origin-intervals (a b)
  "Merges two origin-interval lists, keeping one entry per (START, END) and
uniting their origins."
  (cond ((null a) b)
        ((null b) a)
        (t
         (let ((by-span (make-hash-table :test #'equal))
               (order '()))
           (dolist (list (list a b))
             (dolist (iv list)
               (let* ((key (cons (first iv) (second iv)))
                      (existing (gethash key by-span)))
                 (if existing
                     (setf (third existing)
                           (union (third existing) (third iv) :test #'eq))
                     (let ((copy (list (first iv) (second iv) (copy-list (third iv)))))
                       (setf (gethash key by-span) copy)
                       (push copy order))))))
           (nreverse order)))))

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
                     (let* ((key (list (run-start run)
                                       (if defer-p
                                           (run-spans run)
                                           (%run-span-key (run-spans run)))))
                            (same (and (not (and defer-p (= (run-start run) (run-end run))))
                                       (gethash key same-runs))))
                       (if same
                           (setf (run-mask same) (logior (run-mask same) (run-mask run))
                                 (run-objects same) (union (run-objects same) (run-objects run))
                                 (run-origins same) (union (run-origins same) (run-origins run) :test #'eq)
                                 (run-origin-intervals same)
                                 (%merge-origin-intervals (run-origin-intervals same)
                                                          (run-origin-intervals run)))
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

(defun %coalesce-spans (spans item-len)
  "Canonical stretch-free span list for comparing runs across channels: drops
STRETCH and merges adjacent touching equal-rate spans."
  (let ((raw (or spans (when (plusp item-len) (list (list 0 item-len 1 0 item-len)))))
        (acc '()))
    (dolist (s raw (nreverse acc))
      (destructuring-bind (off len dir cs ce &optional stretch) s
        (declare (ignore stretch))
        (let ((prev (first acc)))
          (if (and prev
                   (plusp len) (plusp (second prev))
                   (= (+ (first prev) (second prev)) off)
                   (= (third prev) dir)
                   (= (* (- ce cs) (second prev)) (* (- (fifth prev) (fourth prev)) len))
                   (if (plusp dir) (= (fifth prev) cs) (= ce (fourth prev))))
              (setf (first acc)
                    (list (first prev) (+ (second prev) len) dir
                          (min (fourth prev) cs) (max (fifth prev) ce)))
              (push (list off len dir cs ce) acc)))))))

(defun %item-equiv-key (item)
  "Key identifying runs that play identical audio (ignoring STRETCH)."
  (list (item-id item) (item-copy item) (item-start item) (item-end item)
        (%coalesce-spans (item-spans item) (- (item-end item) (item-start item)))))

(defun %index-items (items)
  "Returns an ITEM-INDEX of ITEMS, after setting RANK and SHARED-P in each."
  (let ((copy-lowest (make-hash-table :test #'equal))
        (run-lowest (make-hash-table :test #'equal)))
    (loop for item in items
          for i from 0
          for ckey = (cons (item-id item) (item-copy item))
          for rkey = (%item-equiv-key item)
          for ch = (%item-lowest-channel item)
          do (setf (item-rank item) i
                   (gethash ckey copy-lowest) (min ch (gethash ckey copy-lowest most-positive-fixnum))
                   (gethash rkey run-lowest) (min ch (gethash rkey run-lowest most-positive-fixnum))))
    (dolist (item items)
      (setf (item-shared-p item)
            (> (gethash (%item-equiv-key item) run-lowest)
               (gethash (cons (item-id item) (item-copy item)) copy-lowest)))))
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
different channels all reach every channel, as separate copies. Runs that play
the same audio (ignoring STRETCH) merge into one run so mid-edit channel merges
don't double labels or loops. Returns a list of (COPY RUN)."
  (let ((seen (make-hash-table :test #'equal))
        (counts (make-hash-table :test #'equal))
        (unique '()))
    (dolist (run runs)
      (let* ((start (run-start run))
             (end (run-end run))
             (spans (%coalesce-spans (reverse (run-spans run)) (- end start)))
             (base-key (list start end spans))
             (k (if (= start end)
                    (prog1 (gethash (cons (run-mask run) base-key) counts 0)
                      (incf (gethash (cons (run-mask run) base-key) counts 0)))
                    0))
             (key (cons k base-key))
             (same (gethash key seen)))
        (if same
            (setf (run-mask same) (logior (run-mask same) (run-mask run))
                  (run-objects same) (union (run-objects same) (run-objects run) :test #'eq)
                  (run-origins same) (union (run-origins same) (run-origins run) :test #'eq)
                  (run-origin-intervals same)
                  (%merge-origin-intervals (run-origin-intervals same)
                                           (run-origin-intervals run)))
            (push (setf (gethash key seen) run) unique))))
    (setf unique (nreverse unique))
    (let ((lowest (reduce #'min unique :key (lambda (run) (%lowest-channel (run-mask run))))))
      (loop for run in unique
            for channel = (%lowest-channel (run-mask run))
            collect (list (if (= channel lowest) copy (funcall namer :channel channel copy)) run)))))

(defun %same-side-p (s1 s2)
  "False if some cut put slivers with side lists S1 and S2 on different sides."
  (let ((split (mismatch s1 s2)))
    (or (null split) (>= split (min (length s1) (length s2))))))

(defun %name-new-slivers (buckets order channels)
  "Gives every newly created sliver (with ORIGIN NIL) an origin, a fresh ID.
Matching slivers at the same output boundary on different channels share one
origin so later swaps or mixes treat them as the same sliver."
  (let ((by-pos (make-hash-table)))
    (dolist (key order)
      (dolist (p (gethash key buckets))
        (when (and (zerop (piece-length p)) (null (piece-origin p)))
          (push (cons key p) (gethash (piece-start p) by-pos)))))
    (maphash (lambda (pos entries)
               (declare (ignore pos))
               (let ((ordered (nreverse entries))
                     (named (make-hash-table :test #'equal)))
                 (dotimes (c channels)
                   (let ((counts (make-hash-table :test #'equal)))
                     (dolist (entry ordered)
                       (let* ((key (car entry))
                              (p (cdr entry)))
                         (when (logbitp c (piece-mask p))
                           (let* ((sig (list key (piece-dir p) (piece-cov-start p) (piece-cov-end p)))
                                  (before (gethash sig counts 0))
                                  (nkey (cons before sig)))
                             (incf (gethash sig counts 0))
                             (let ((existing (gethash nkey named)))
                               (if existing
                                   (unless (piece-origin p)
                                     (setf (piece-origin p) existing))
                                   (let ((orig (or (piece-origin p) (%next-annotation-id))))
                                     (setf (piece-origin p) orig
                                           (gethash nkey named) orig))))))))))))
             by-pos)))

(defun %settle-sliver-sides (buckets order all-slivers channels)
  "Where an edit used both sides of a cut that had a sliver in it, leaves the
sliver on the side that comes first in the output (per channel, per cut).
ALL-SLIVERS is in segment emission order so earlier segments win ties at the
same output boundary even across different copies."
  (when all-slivers
    (let ((ordered (stable-sort (copy-list all-slivers) #'< :key #'piece-start)))
      (dotimes (c channels)
        (let ((kept (make-hash-table :test #'eq)))
          (dolist (p ordered)
            (when (logbitp c (piece-mask p))
              (let ((origin (piece-origin p))
                    (side (piece-side p)))
                (if (every (lambda (other) (%same-side-p side other)) (gethash origin kept))
                    (pushnew side (gethash origin kept) :test #'equal)
                    (setf (piece-mask p) (logandc2 (piece-mask p) (ash 1 c)))))))))
      (dolist (key order)
        (setf (gethash key buckets)
              (delete-if (lambda (p) (zerop (piece-mask p))) (gethash key buckets)))))))

(defun %follow-spans (map channels kind items-of namer &optional defer-p)
  "Follows items through MAP. ITEMS-OF returns a source's items. Returns a list
of (ID COPY RUN)."
  (let ((buckets (make-hash-table :test #'equal))
        (order '())
        (all-slivers '())
        (seq 0)
        (items (make-hash-table :test #'eq)))
    (dolist (source (%map-sources map))
      (setf (gethash source items) (%index-items (funcall items-of source))))
    (loop for layer in map
          for index from 0
          do (dolist (seg (stable-sort (copy-list layer) #'< :key #'pos-segment-out-start))
               (when (and (pos-segment-source seg) (%segment-carries seg kind channels))
                 (let ((seg-entries '())
                       ;; Deduplicate equivalent runs/slivers folded from different
                       ;; source channels onto the same output channel (matching the
                       ;; k-th occurrence of an equal sliver per channel).
                       (folded-seen (make-hash-table :test #'equal))
                       (folded-counts (make-hash-table :test #'equal)))
                   (dolist (item (%items-in (gethash (pos-segment-source seg) items)
                                            (pos-segment-in-start seg) (pos-segment-in-end seg)))
                     (let ((mask (if (item-channels item)
                                     (%output-mask seg (item-channels item) channels)
                                     (%segment-carries seg kind channels))))
                       (unless (zerop mask)
                         (let* ((key (cons (item-id item) (%item-copy-in item seg index namer)))
                                (base-fkey (cons key (%item-equiv-key item)))
                                (ich (item-channels item))
                                (k (prog1 (gethash (cons ich base-fkey) folded-counts 0)
                                     (incf (gethash (cons ich base-fkey) folded-counts 0))))
                                (fkey (cons k base-fkey)))
                           (dolist (prev (gethash fkey folded-seen))
                             (unless (equal (car prev) ich)
                               (setf mask (logandc2 mask (cdr prev)))))
                           (unless (zerop mask)
                             (push (cons ich mask) (gethash fkey folded-seen))
                             (dolist (piece (%item-pieces item seg mask))
                               (push (cons key piece) seg-entries)))))))
                   (setf seg-entries (stable-sort (nreverse seg-entries) #'%piece-src-before-p :key #'cdr))
                   (when (%backward-p seg)
                     (setf seg-entries (nreverse seg-entries)))
                   (dolist (entry seg-entries)
                     (let ((key (car entry)) (piece (cdr entry)))
                       (setf (piece-seq piece) (incf seq))
                       (unless (gethash key buckets) (push key order))
                       (push piece (gethash key buckets))
                       (when (and (zerop (piece-length piece)) (piece-side piece))
                         (push piece all-slivers))))))))
    (setf order (nreverse order))
    (dolist (key order)
      (setf (gethash key buckets) (nreverse (gethash key buckets))))
    (when defer-p
      (%name-new-slivers buckets order channels))
    (unless defer-p
      (%settle-sliver-sides buckets order (nreverse all-slivers) channels))
    (loop for key in order
          for copy-pieces = (gethash key buckets)
          for runs = (and copy-pieces (%runs-of-copy copy-pieces channels (eq kind :loop) defer-p))
          when runs
            nconc (loop for (copy run) in (if (eq kind :region)
                                              (mapcar (lambda (run) (list (cdr key) run)) runs)
                                              (%spread-runs runs (cdr key) namer))
                        collect (list (car key) copy run)))))

(defun %run-channels (mask object-channels channels)
  "The channel list for MASK, or NIL for every channel. Keeps OBJECT-CHANNELS in
the order it was written if it's still right."
  (cond ((= mask (%full-mask channels)) nil)
        ((and object-channels (= mask (%channels->mask object-channels))) object-channels)
        (t (%mask->channels mask))))

;;; Lanes
;;;
;;; An edit under way keeps, for each channel, one ordered list of parts for each
;;; copy of an annotation: a lane. A step places its sources' lanes through its
;;; segment map. Runs are only read off the lanes to compare channels and to settle.

(defstruct part
  "What one stretch of frames plays of an annotation, or a sliver of it that got no
frames, if LENGTH is 0. DIR, COV-START and COV-END are as in SPANS (annotations.lisp).
STRETCH says, during an edit, which part of the source of which scaling it was.
OBJECT is the annotation. ORIGINS is for loops, and says where each frame is from:
((START END NAME LOOPS) ...), relative to the part and in playing order, with the NAME of
the frame's own loop, and the whole loops from before the edit that it was part of.
A sliver has ORIGIN, the same wherever an edit takes it, and SIDE, the side it's on of each
cut through it so far.
SEQ is for listing annotations in order, and says nothing about playing order. It
orders slivers by where they were placed, and heard parts by their run: by its start,
or in a settled version by its place in the list. LISTED-AS is for a sliver that a mix
gave a copy of its own although the lowest channel's copy has one like it: that copy. For
the listing it still counts as that copy's, not its own, so which slivers a mix takes for
one another doesn't change the order in which regions are listed.
ORDER says which of a channel's slivers at one frame plays first: (CHANNEL . NUMBER), with the
channel a mix took it from, or 0, and then the order in which a step placed them. All heard
parts of a run of a loop share one too, for the order in which the edit placed the runs: loops
that start together are listed by it."
  start length dir cov-start cov-end stretch object origins origin side seq listed-as order)

(defstruct lane
  "The parts of one COPY of the annotation ID on a channel. PARTS is a vector in
playing order; while a step fills the lane it's a list, last part first. PLACE orders
the lanes of a layout, on all channels together, by when they were first placed.
AS-WRITTEN-P: its parts are those of annotations as a version lists them, and no step has
placed it. So the channels of their OBJECTs are still theirs.
STANDING is for loops (see LOOP-TRACK). While a step makes the lane, its RANK is a list
that %RANK-LANES replaces."
  id copy parts place as-written-p standing)

;;; A layout is a vector with, for each channel, the list of its lanes by PLACE.
;;; Channels that play the same have the same (EQ) lanes.

(defun %heard-p (part) (plusp (part-length part)))
(defun %part-end (part) (+ (part-start part) (part-length part)))
(defun %lane-start (lane) (part-start (aref (lane-parts lane) 0)))
(defun %lane-end (lane)
  (let ((parts (lane-parts lane))) (%part-end (aref parts (1- (length parts))))))

(defun %in-order (list before-p)
  "LIST sorted stably by BEFORE-P, or LIST itself if it's in order already."
  (if (loop for (a b) on list
            while b never (funcall before-p b a))
      list
      (stable-sort (copy-list list) before-p)))

(defun %starts-before-p (part other)
  "True if PART plays before OTHER of the same lane, going by where they start."
  (or (< (part-start part) (part-start other))
      (and (= (part-start part) (part-start other)) (not (%heard-p part)) (%heard-p other))))

(defun %slivers-p (layout)
  (loop for lanes across layout
        thereis (loop for lane in lanes thereis (notevery #'%heard-p (lane-parts lane)))))

(defun %map-lists (function layout)
  "A vector with what FUNCTION returns for each channel's list of lanes in LAYOUT. It's
called once for all channels that share a list."
  (let ((done '()))
    (map 'vector
         (lambda (lanes)
           (cdr (or (assoc lanes done :test #'eq)
                    (first (push (cons lanes (funcall function lanes)) done)))))
         layout)))

(defun %share-equal-lists (layout)
  "LAYOUT, with one list for channels that have the same lanes."
  (loop for c from 1 below (length layout)
        do (setf (aref layout c) (find (aref layout c) layout :test #'equal)))
  layout)

(defun %one-list-p (layout)
  "True if every channel has the same lanes."
  (every (lambda (lanes) (equal lanes (aref layout 0))) layout))

(defun %annotation-values (annotation)
  "Returns (VALUES ID COPY START END SPANS) of a region, label or loop."
  (etypecase annotation
    (region (values (region-id annotation) (region-copy annotation)
                    (region-start annotation) (region-end annotation) (region-spans annotation)))
    (label (values (label-id annotation) (label-copy annotation)
                   (label-start annotation) (label-end annotation) (label-spans annotation)))
    (loop-track (values (loop-track-id annotation) (loop-track-copy annotation)
                        (loop-track-start annotation) (loop-track-end annotation)
                        (loop-track-spans annotation)))))

(defun %annotation-id (annotation)
  (etypecase annotation (region (region-id annotation)) (label (label-id annotation))))

(defun %annotation-copy (annotation)
  (etypecase annotation (region (region-copy annotation)) (label (label-copy annotation))))

(defun %annotation-name (annotation)
  (etypecase annotation (region (region-name annotation)) (label (label-name annotation))))

(defun %annotation-channels (annotation)
  "The list of channels ANNOTATION is limited to, or NIL for all, as for labels and loops."
  (etypecase annotation (region (region-channels annotation)) ((or label loop-track) nil)))

(defun %annotation-start (annotation)
  (etypecase annotation (region (region-start annotation)) (label (label-start annotation))))

(defun %point-p (annotation)
  "True if the region or label ANNOTATION has no length. A loop's sliver isn't a point."
  (etypecase annotation
    (loop-track nil)
    (region (= (region-start annotation) (region-end annotation)))
    (label (= (label-start annotation) (label-end annotation)))))

(defun %annotations (sound kind)
  (ecase kind
    (:region (sound-regions sound))
    (:label (sound-labels sound))
    (:loop (sound-loop-tracks sound))))

(defun %annotations-layout (annotations channels)
  "The layout of ANNOTATIONS, the regions, labels or loops that a version with CHANNELS
channels lists. Regions and labels of no length aren't in it."
  (let ((by-copy (make-hash-table :test #'equal))
        (copies '())                    ; ((ID . COPY) (CHANNELS . PARTS) ...), both last first
        (place 0)
        (layout (make-array channels :initial-element '())))
    (loop for annotation in annotations
          for seq from 0
          unless (%point-p annotation)
            do (multiple-value-bind (id copy start end spans) (%annotation-values annotation)
                 (let* ((key (cons id copy))
                        (entry (or (gethash key by-copy)
                                   (first (push (setf (gethash key by-copy) (list key)) copies)))))
                   (flet ((part (offset length dir cov-start cov-end)
                            (make-part :start (+ start offset) :length length :dir dir
                                       :cov-start cov-start :cov-end cov-end
                                       :object annotation :seq seq
                                       :origins (when (loop-track-p annotation)
                                                  (%track-origins annotation offset length))
                                       ;; A loop's sliver is its own origin.
                                       :origin (when (zerop length) annotation))))
                     (push (cons (%annotation-channels annotation)
                                 (if spans
                                     (loop for (offset length dir cov-start cov-end) in spans
                                           collect (part offset length dir cov-start cov-end))
                                     (list (part 0 (- end start) 1 0 (- end start)))))
                           (rest entry))))))
    (loop for ((id . copy) . all) in (nreverse copies)
          for lanes = '()               ; ((CHANNELS . PARTS) ...) -> lane
          do (dotimes (c channels)
               (let ((here (remove-if-not (lambda (limited) (or (null limited) (member c limited)))
                                          all :key #'first)))
                 (when here
                   (let ((same (assoc here lanes :test #'equal)))
                     (unless same
                       (let* ((parts (loop for (nil . parts) in (reverse here) append parts))
                              (loop-p (loop-track-p (part-object (first parts)))))
                         ;; A loop can have slivers between its parts.
                         (when loop-p (setf parts (%in-order parts #'%starts-before-p)))
                         (setf same (cons here (make-lane :id id :copy copy :place (incf place)
                                                          :as-written-p t
                                                          :standing (when loop-p
                                                                      (loop-track-standing
                                                                       (part-object (first parts))))
                                                          :parts (coerce parts 'simple-vector))))
                         (push same lanes)))
                     (push (cdr same) (aref layout c)))))))
    (%share-equal-lists (map-into layout #'nreverse layout))))

(defun %layout (sound kind)
  "The layout of SOUND's annotations of KIND, as the next step of an edit sees them."
  (or (and *pending-loops* (getf (gethash sound (pending-loops-layouts *pending-loops*)) kind))
      (%annotations-layout (%annotations sound kind) (sound-channels sound))))

;;; Where the frames of a loop are from

(defun %joined-origins (origins)
  "ORIGINS, with neighbours made one that are from the same loops."
  (let ((joined '()))
    (dolist (new origins (nreverse joined))
      (destructuring-bind (&optional start end name loops) (first joined)
        (declare (ignore end))
        (if (and start (eql name (third new)) (null (set-exclusive-or loops (fourth new) :test #'eq)))
            (setf (first joined) (list start (second new) name loops))
            (push new joined))))))

(defun %origins-in (origins from to &optional backward)
  "The part of ORIGINS from frame FROM to TO, relative to FROM, or to TO if it's played BACKWARD."
  (let ((found (loop for (start end . loops) in origins
                     for a = (max from start) for b = (min to end)
                     when (< a b)
                       collect (if backward
                                   (list* (- to b) (- to a) loops)
                                   (list* (- a from) (- b from) loops)))))
    (if backward (nreverse found) found)))

(defun %all-loops (origins)
  (reduce (lambda (a b) (union a b :test #'eq)) origins :key #'fourth :initial-value '()))

(defun %as-one-origin (origins length)
  "The origins of LENGTH frames, or of a sliver, that all play from everything ORIGINS says."
  (list (list 0 length (third (first origins)) (%all-loops origins))))

(defun %run-origins (run)
  "The origins of RUN, a list of parts, relative to its start."
  (%joined-origins (loop with start = (part-start (first run))
                         for part in run
                         for offset = (- (part-start part) start)
                         append (loop for (a b . loops) in (part-origins part)
                                      collect (list* (+ offset a) (+ offset b) loops)))))

(defun %track-origins (track offset length)
  "The origins of LENGTH frames of the settled loop TRACK from OFFSET on, or of a sliver."
  (let ((names (or (loop-track-names track)
                   (list (list 0 (- (loop-track-end track) (loop-track-start track)) (loop-track-name track)))))
        (loops (when (%whole-loop-p track) (list track))))
    (loop for (start end name) in (if (zerop length) names (%origins-in names offset (+ offset length)))
          collect (list start end name loops))))

(defun %unite-origins (run others)
  "RUN, a list of parts or one sliver, with each frame also from the loops that it's from in
OTHERS, the same run or sliver on other channels, however it's divided into parts there."
  (let* ((start (part-start (first run)))
         (all (loop for parts in (cons run others) append (%run-origins parts)))
         (cuts (sort (remove-duplicates (loop for (a b) in all collect a collect b)) #'<))
         (united (if (%heard-p (first run))
                     (%joined-origins
                      (loop for (a b) on cuts
                            while b
                            collect (let ((here (remove-if-not
                                                 (lambda (origin) (<= (first origin) a (1- b) (1- (second origin))))
                                                 all)))
                                      (list a b (third (first here)) (%all-loops here)))))
                     (%as-one-origin all 0))))
    (loop for part in run
          for offset = (- (part-start part) start)
          collect (let ((new (copy-part part)))
                    (setf (part-origins new)
                          (if (%heard-p part)
                              (%origins-in united offset (+ offset (part-length part)))
                              united))
                    new))))

(defun %new-standing (lane split-p key)
  "The STANDING of what a step makes of LANE, as a separate copy if SPLIT-P, or NIL if it isn't a
loop's. Its RANK is a list for %RANK-LANES: KEY, the layer or the lowest channel it's from, and
then the STANDING it had."
  (when (lane-standing lane)
    (destructuring-bind (depth . rank) (lane-standing lane)
      (list (if split-p (1+ depth) depth) key depth rank))))

(defun %rank-lanes (layout)
  "Replaces the RANKs of the lanes of loops that a step made for LAYOUT, lists, by numbers in the
same order, and returns LAYOUT."
  (let ((new (remove-duplicates (loop for lanes across (remove-duplicates layout :test #'eq)
                                      append (remove-if-not (lambda (lane) (consp (cdr (lane-standing lane))))
                                                            lanes))
                                :test #'eq)))
    (loop for lane in (sort new (lambda (a b)
                                  (loop for x in a for y in b
                                        unless (= x y) return (< x y)))
                            :key (lambda (lane) (cdr (lane-standing lane))))
          for rank from 0
          do (setf (lane-standing lane) (cons (car (lane-standing lane)) rank)))
    layout))

;;; Placing lanes

(defun %place-part (part seg)
  "The part that SEG makes of PART of its source, or NIL if it doesn't reach it. It
has no SEQ yet. A cut through a sliver leaves it on both sides, for %SETTLE-SIDES to
choose from. Coverage is exact, so its denominators can grow over a long chain of
scalings."
  (let* ((in-start (pos-segment-in-start seg)) (in-end (pos-segment-in-end seg))
         (out-start (pos-segment-out-start seg))
         (in-len (- in-end in-start))
         (out-len (- (pos-segment-out-end seg) out-start))
         (scaled-p (/= in-len out-len))
         (backward (%backward-p seg))
         (start (part-start part)) (length (part-length part))
         (dir (part-dir part)))
    (flet ((output (position)
             ;; Reversed parts mirror forward ones, also where they round from 1/2.
             (let ((distance (if backward (- in-end position) (- position in-start))))
               (+ out-start
                  (cond ((not scaled-p) distance)
                        (backward (floor (+ (/ (* distance out-len) in-len) 1/2)))
                        (t (ceiling (- (/ (* distance out-len) in-len) 1/2)))))))
           (placed (start length)
             (let ((new (copy-part part)))
               (setf (part-start new) start
                     (part-length new) length
                     (part-dir new) (if backward (- dir) dir)
                     (part-seq new) nil)
               new)))
      (cond
        ((not (and (plusp in-len) (plusp out-len))) nil)
        ((zerop length)
         (when (<= in-start start in-end)
           (let ((new (placed (output start) 0))
                 (heard-side (cond ((and (= start in-start) (plusp in-start)) :after)
                                   ((and (= start in-end) (< in-end (sound-frames (pos-segment-source seg))))
                                    :before))))
             (when heard-side
               (setf (part-side new) (append (part-side part) (list (%cut-side dir heard-side)))))
             new)))
        (t
         (let ((a (max start in-start)) (b (min (+ start length) in-end)))
           (when (< a b)
             (let* ((from (output (if backward b a)))
                    (new (placed from (- (output (if backward a b)) from))))
               (when (< (- b a) length)
                 (let* ((cov-start (part-cov-start part)) (cov-end (part-cov-end part))
                        (rate (/ (- cov-end cov-start) length))
                        (before (* rate (- a start))) (after (* rate (- (+ start length) b))))
                   (setf (part-cov-start new) (+ cov-start (if (plusp dir) before after))
                         (part-cov-end new) (- cov-end (if (plusp dir) after before)))))
               (when scaled-p (setf (part-stretch new) (cons seg start)))
               (when (part-origins part)
                 (setf (part-origins new)
                       (if scaled-p
                           (%as-one-origin (%origins-in (part-origins part) (- a start) (- b start))
                                           (part-length new))
                           (%origins-in (part-origins part) (- a start) (- b start) backward))))
               new))))))))

(defun %parts-touch-p (part next)
  "True if NEXT starts where PART ends, and plays on exactly from it."
  (and (= (%part-end part) (part-start next))
       (%cov-touches-p (part-dir part) (part-cov-start part) (part-cov-end part)
                       (part-dir next) (part-cov-start next) (part-cov-end next))))

(defun %plays-on-p (part next)
  "True if the heard part NEXT is in the same run as the heard part PART before it: it
starts where PART ends, and plays on from it or from further on."
  (and (= (%part-end part) (part-start next))
       (= (part-dir part) (part-dir next))
       (if (plusp (part-dir part))
           (>= (part-cov-start next) (part-cov-end part))
           (<= (part-cov-end next) (part-cov-start part)))))

(defun %append-part (parts part)
  "Adds PART to PARTS, a list with the last part first, and returns the new list. If
PART goes on from the last one at the same rate, and no scaling keeps them apart, that
one is extended."
  (let ((last (first parts)))
    (if (and last (%heard-p last) (%heard-p part)
             (%parts-touch-p last part)
             (= (* (- (part-cov-end part) (part-cov-start part)) (part-length last))
                (* (- (part-cov-end last) (part-cov-start last)) (part-length part)))
             (equal (part-stretch last) (part-stretch part)))
        (let ((longer (copy-part last)))
          (setf (part-length longer) (+ (part-length last) (part-length part))
                (part-cov-start longer) (min (part-cov-start last) (part-cov-start part))
                (part-cov-end longer) (max (part-cov-end last) (part-cov-end part))
                (part-origins longer) (when (part-origins last) (%run-origins (list last part))))
          (cons longer (rest parts)))
        (cons part parts))))

(defun %joined-parts (parts)
  "A vector of PARTS, a list in playing order, with those extended that now go on without a
sliver between them."
  (coerce (nreverse (reduce #'%append-part parts :initial-value '())) 'simple-vector))

(defun %first-index (count test)
  "The first index below COUNT that passes TEST, or COUNT. All after it pass too."
  (let ((low 0) (high count))
    (loop while (< low high)
          do (let ((middle (floor (+ low high) 2)))
               (if (funcall test middle) (setf high middle) (setf low (1+ middle)))))
    low))

(defstruct (lane-index (:constructor %make-lane-index (lanes reach)))
  "LANES is a vector ordered by start. REACH holds, for each, the furthest end of it
and those before it."
  lanes reach)

(defun %index-lanes (lanes)
  (let ((sorted (coerce (%in-order lanes (lambda (a b) (< (%lane-start a) (%lane-start b))))
                        'simple-vector))
        (furthest 0))
    (%make-lane-index sorted (map 'simple-vector
                                  (lambda (lane) (setf furthest (max furthest (%lane-end lane))))
                                  sorted))))

(defun %lanes-in (index in-start in-end)
  "The lanes of INDEX that have something from IN-START to IN-END, by start."
  (let ((lanes (lane-index-lanes index)) (reach (lane-index-reach index)))
    (loop for i from (%first-index (length lanes) (lambda (i) (>= (aref reach i) in-start)))
            below (length lanes)
          for lane = (aref lanes i)
          while (<= (%lane-start lane) in-end)
          when (>= (%lane-end lane) in-start) collect lane)))

(defun %listed-before-p (part lane other other-lane &optional (from 0))
  "True if PART of LANE goes before OTHER of OTHER-LANE when lanes are put in order: by
start, or FROM if that's later, slivers first, and then by SEQ, by ORDER if they're runs of
loops, and by the lanes' order."
  (let ((start (max from (part-start part))) (other-start (max from (part-start other))))
    (cond ((/= start other-start) (< start other-start))
          ((not (eq (%heard-p part) (%heard-p other))) (%heard-p other))
          ((/= (part-seq part) (part-seq other)) (< (part-seq part) (part-seq other)))
          ((and (%heard-p part) (part-order part) (part-order other))
           (< (cdr (part-order part)) (cdr (part-order other))))
          (t (< (lane-place lane) (lane-place other-lane))))))

(defun %loops-as-listed (lanes seg)
  "LANES of loops, those that SEG takes something from, in the order in which their source lists
the first run or sliver that SEG takes of each."
  (let ((in-start (pos-segment-in-start seg)) (in-end (pos-segment-in-end seg)))
    (flet ((taken-p (part)
             (if (%heard-p part)
                 (and (< (part-start part) in-end) (> (%part-end part) in-start))
                 (<= in-start (part-start part) in-end)))
           (place (part)
             ;; Two numbers to sort by. PART is the first that SEG takes something of in a lane.
             (cond ((null part) (list in-end 0)) ; nothing: after all that start before SEG's end
                   ;; A version from before the edit: the place in its list of loops.
                   ((null (part-order part)) (list 0 (part-seq part)))
                   ;; A step of the edit: where the run starts, then which was placed first.
                   ((%heard-p part) (list (part-seq part) (cdr (part-order part))))
                   ;; A sliver that a step made: where it is, then which was placed first.
                   (t (list (part-start part) (part-seq part))))))
      (flet ((before-p (a b)
               (or (< (first a) (first b)) (and (= (first a) (first b)) (< (second a) (second b))))))
        (mapcar #'cdr
                (%in-order (loop for lane in lanes
                                 collect (cons (let* ((parts (lane-parts lane))
                                                      (low (%first-index (length parts)
                                                                         (lambda (i) (>= (%part-end (aref parts i))
                                                                                         in-start))))
                                                      (at (position-if #'taken-p parts :start low)))
                                                 (place (and at (aref parts at))))
                                               lane))
                           (lambda (a b) (before-p (car a) (car b)))))))))

(defun %plays-before-p (sliver other)
  "True if SLIVER plays before OTHER on one channel."
  (destructuring-bind ((channel . number) (other-channel . other-number))
      (list (or (part-order sliver) '(0 . 0)) (or (part-order other) '(0 . 0)))
    (cond ((/= (part-start sliver) (part-start other)) (< (part-start sliver) (part-start other)))
          ((/= channel other-channel) (< channel other-channel))
          (t (< number other-number)))))

(defstruct placing
  "A copy that a step is placing. For each output channel, FEEDS has the list of FEEDs
for it, last first, and LANES its new lane. LISTED-P: something of it has been placed."
  id copy feeds lanes listed-p)

(defstruct (feed (:constructor make-feed (seg layer lane placing)))
  "What SEG, in LAYER, takes from LANE of its source for the copy PLACING. TO lists the new
lanes that get it."
  seg layer lane placing to)

(defun %same-part-p (part other)
  "True if PART and OTHER, from two lanes of one copy, are one thing on the channels of both,
and not only alike: one sliver, or heard at the same frames and divided the same way by
scalings."
  (if (%heard-p part)
      (and (%heard-p other)
           (= (part-start part) (part-start other)) (= (part-length part) (part-length other))
           (= (part-dir part) (part-dir other))
           (= (part-cov-start part) (part-cov-start other)) (= (part-cov-end part) (part-cov-end other))
           (equal (part-stretch part) (part-stretch other)))
      (and (not (%heard-p other)) (= (part-seq part) (part-seq other)))))

(defun %same-feeds-p (feeds others kind)
  "True if two channels with FEEDS and OTHERS get the same parts, so that they can share a
lane. For regions, that takes the same segments: the order in which segments place slivers
counts for each channel. Labels and loops are listed as the lowest channel has them."
  (flet ((same-p (a b)
           (let ((x (feed-seg a)) (y (feed-seg b)))
             (and (eq (feed-lane a) (feed-lane b))
                  (or (eq x y)
                      (and (not (eq kind :region))
                           (= (pos-segment-in-start x) (pos-segment-in-start y))
                           (= (pos-segment-in-end x) (pos-segment-in-end y))
                           (= (pos-segment-out-start x) (pos-segment-out-start y))
                           (= (pos-segment-out-end x) (pos-segment-out-end y))
                           (eq (pos-segment-reversed-p x) (pos-segment-reversed-p y))))))))
    (and (= (length feeds) (length others)) (every #'same-p feeds others))))

(defun %copy-in-layer (copy layer namer)
  "What a step makes of COPY in LAYER. Each layer after the first makes copies of its own."
  (if (zerop layer) copy (funcall namer :layer layer copy)))

(defun %list-feeds (map channels kind layout-of namer)
  "Returns (VALUES FEEDS PLACINGS): the feeds of each segment of MAP that has any, in
output order, as a list of lists, and the copies they go to, by (ID . COPY)."
  (let ((indexes (make-hash-table :test #'eq)) ; source -> ((CHANNEL-MAP . LANE-INDEXES) ...)
        (placings (make-hash-table :test #'equal))
        (by-segment '()))
    (labels ((lanes-for (seg)
               ;; The source's lanes for each output channel. Labels and loops are on every
               ;; channel, so any of its channels has them all.
               (let ((layout (funcall layout-of (pos-segment-source seg)))
                     (rows (pos-segment-channel-map seg)))
                 (cond ((not (eq kind :region)) (make-array channels :initial-element (aref layout 0)))
                       (rows (%separate-copies layout rows namer :mix-p t))
                       (t layout))))
             (indexes (seg)
               (let ((source (pos-segment-source seg))
                     (rows (when (eq kind :region) (pos-segment-channel-map seg))))
                 (cdr (or (assoc rows (gethash source indexes) :test #'eq)
                          (first (push (cons rows (%map-lists #'%index-lanes (lanes-for seg)))
                                       (gethash source indexes)))))))
             (placing (id copy)
               (let ((key (cons id copy)))
                 (or (gethash key placings)
                     (setf (gethash key placings)
                           (make-placing :id id :copy copy
                                         :feeds (make-array channels :initial-element '())
                                         :lanes (make-array channels :initial-element nil))))))
             (feeds (seg number index &aux (lanes (%lanes-in index (pos-segment-in-start seg)
                                                             (pos-segment-in-end seg))))
               (loop for lane in (if (eq kind :loop) (%loops-as-listed lanes seg) lanes)
                     for copy = (%copy-in-layer (lane-copy lane) number namer)
                     collect (make-feed seg number lane (placing (lane-id lane) copy)))))
      (loop for layer in map
            for number from 0
            do (dolist (seg (%in-order layer (lambda (a b) (< (pos-segment-out-start a)
                                                              (pos-segment-out-start b)))))
                 (let ((mask (and (pos-segment-source seg) (%segment-carries seg kind channels)))
                       (by-index '()))  ; one entry for all channels that get the same lanes
                   (when mask
                     (loop for index across (indexes seg)
                           for c from 0
                           when (logbitp c mask)
                             do (dolist (feed (cdr (or (assoc index by-index :test #'eq)
                                                       (first (push (cons index (feeds seg number index))
                                                                    by-index)))))
                                  (push feed (aref (placing-feeds (feed-placing feed)) c)))))
                   (let ((feeds (loop for (nil . feeds) in (nreverse by-index) append feeds)))
                     (when feeds (push feeds by-segment)))))))
    (values (nreverse by-segment) placings)))

(defun %share-new-lanes (placing kind)
  "Gives PLACING, a copy of an annotation of KIND, one new lane for each different list of
feeds."
  (let ((feeds (placing-feeds placing)) (lanes (placing-lanes placing)))
    (dotimes (c (length feeds))
      (when (aref feeds c)
        (let ((same (loop for before below c
                          when (%same-feeds-p (aref feeds c) (aref feeds before) kind) return before)))
          (setf (aref lanes c)
                (if same
                    (aref lanes same)
                    (let ((lane (make-lane :id (placing-id placing) :copy (placing-copy placing)))
                          (first (car (last (aref feeds c)))))
                      (setf (lane-standing lane)
                            (%new-standing (feed-lane first) (plusp (feed-layer first)) (feed-layer first)))
                      (dolist (feed (aref feeds c) lane) (push lane (feed-to feed)))))))))))

(defun %fill-lane (lane part)
  "Adds the newly placed PART to LANE."
  (when (%heard-p part)
    (let* ((last (find-if #'%heard-p (lane-parts lane)))
           (run (when (and last (%plays-on-p last part)) last)))
      (setf (part-seq part) (if run (part-seq run) (part-start part))
            (part-order part) (when (lane-standing lane) ; a loop's; %PLACE-LANES numbers it
                                (if run (part-order run) (list 0))))))
  (setf (lane-parts lane) (%append-part (lane-parts lane) part)))

(defun %new-run-p (part)
  "True if PART, newly placed and heard, starts a run of a loop that has no number yet."
  (and (%heard-p part) (part-order part) (null (cdr (part-order part)))))

(defun %place-feed (feed)
  "Fills FEED's new lanes with what its segment carries. Returns (FEED PART . NEW-PARTS),
with PART from the source, for each sliver this makes, for each run of a loop that starts, and
for the first part that lists FEED's copy if none has yet: what %PLACE-LANES has to put in order."
  (let* ((seg (feed-seg feed))
         (parts (lane-parts (feed-lane feed)))
         (low (%first-index (length parts) (lambda (i) (>= (%part-end (aref parts i))
                                                           (pos-segment-in-start seg)))))
         (high (%first-index (length parts) (lambda (i) (> (part-start (aref parts i))
                                                           (pos-segment-in-end seg)))))
         (listed-p (placing-listed-p (feed-placing feed)))
         (to-order '()))
    (loop with backward = (%backward-p seg)
          repeat (- high low)
          for i = (if backward (1- high) low) then (if backward (1- i) (1+ i))
          for new = (loop for lane in (feed-to feed)
                          for part = (%place-part (aref parts i) seg)
                          while part
                          do (%fill-lane lane part)
                          collect part)
          when (and new (not (and listed-p (%heard-p (first new)) (notany #'%new-run-p new))))
            do (push (list* feed (aref parts i) new) to-order)
               (unless (part-listed-as (first new)) (setf listed-p t)))
    (nreverse to-order)))

(defun %place-lanes (map channels kind layout-of namer)
  "The layout that MAP makes of its sources' annotations of KIND, with CHANNELS
channels. LAYOUT-OF returns a source's layout, and NAMER names new copies. New slivers
have no origin yet, and copies that differ between channels are separate only where a
segment adds channels together. A segment may bring at most one source lane of a copy to an
output channel: everything after this relies on a lane's parts being in playing order."
  (multiple-value-bind (by-segment placings) (%list-feeds map channels kind layout-of namer)
    (loop for placing being the hash-values of placings do (%share-new-lanes placing kind))
    (let ((listed '()) (order 0) (number 0) (sliver-number 0) (place 0))
      (dolist (feeds by-segment)
        (let* ((seg (feed-seg (first feeds))) (backward (%backward-p seg))
               (placed (mapcan #'%place-feed feeds))
               (last-lane nil) (last-part nil)) ; what the last sliver was made of
          (loop for (nil nil . new)
                  in (%in-order (remove-if #'%heard-p placed :key #'third)
                                (lambda (a b)
                                  (when backward (rotatef a b))
                                  (%plays-before-p (second a) (second b))))
                do (incf order)
                   (dolist (sliver new) (setf (part-order sliver) (cons 0 order))))
          (loop for (feed part . new)
                  in (%in-order placed
                                (lambda (a b)
                                  (when backward (rotatef a b))
                                  (%listed-before-p (second a) (feed-lane (first a))
                                                    (second b) (feed-lane (first b))
                                                    (pos-segment-in-start seg))))
                for as = (part-listed-as (first new))
                for lower = (when as
                              (gethash (cons (lane-id (feed-lane feed))
                                             (%copy-in-layer as (feed-layer feed) namer))
                                       placings))
                for placing = (or lower (feed-placing feed))
                do (when as             ; without that copy in the output, it counts as its own
                     (dolist (part new) (setf (part-listed-as part) (and lower (placing-copy lower)))))
                   (unless (placing-listed-p placing)
                     (setf (placing-listed-p placing) t)
                     (push placing listed))
                   (incf number)
                   (dolist (part new) (when (%new-run-p part) (setf (cdr (part-order part)) number)))
                   (unless (%heard-p (first new))
                     (let ((lane (feed-lane feed)))
                       ;; One thing on several channels makes one sliver.
                       (unless (and last-lane (eq (lane-id lane) (lane-id last-lane))
                                    (eql (lane-copy lane) (lane-copy last-lane))
                                    (%same-part-p part last-part))
                         (setf sliver-number number))
                       (setf last-lane lane last-part part))
                     (dolist (sliver new) (setf (part-seq sliver) sliver-number))))))
      (setf listed (nreconc listed (loop for placing being the hash-values of placings
                                         unless (placing-listed-p placing) collect placing)))
      (dolist (placing listed)
        (loop for lane across (placing-lanes placing)
              unless (or (null lane) (lane-place lane)) ; one that several channels share is done
                do (setf (lane-parts lane) (coerce (nreverse (lane-parts lane)) 'simple-vector)
                         (lane-place lane) (incf place))))
      (%rank-lanes
       (%share-equal-lists
        (coerce (loop for c below channels
                      collect (loop for placing in listed
                                    for lane = (aref (placing-lanes placing) c)
                                    when (and lane (plusp (length (lane-parts lane)))) collect lane))
                'vector))))))

;;; Comparing channels

(defun %lane-runs (lane)
  "The runs of LANE in playing order, each a list of its heard parts."
  (let ((runs '()) (run '()))
    (loop for part across (lane-parts lane)
          when (%heard-p part)
            do (when (and run (not (%plays-on-p (first run) part)))
                 (push (nreverse run) runs)
                 (setf run '()))
               (push part run))
    (when run (push (nreverse run) runs))
    (nreverse runs)))

(defun %parts-spans (parts)
  "The SPANS (annotations.lisp) of an annotation that plays PARTS, as they're divided."
  (loop with start = (part-start (first parts))
        for part in parts
        collect (list (- (part-start part) start) (part-length part) (part-dir part)
                      (part-cov-start part) (part-cov-end part))))

(defun %run-spans (run)
  "The SPANS of an annotation that plays RUN, with parts that go on at the same rate joined."
  (let ((joined '()))
    (dolist (part run)
      (when (part-stretch part)
        (setf part (copy-part part)
              (part-stretch part) nil))
      (setf joined (%append-part joined part)))
    (%parts-spans (nreverse joined))))

(defun %sliver-values (part)
  "What slivers of one copy have to share to be alike."
  (list (part-start part) (part-dir part) (part-cov-start part) (part-cov-end part)))

(defun %make-sliver-key ()
  "Returns a function giving a key for each sliver of a lane, called on them in playing
order. Two lanes' slivers have EQUAL keys if they're alike, at one frame, and as many like
them came before."
  (let ((counts (make-hash-table :test #'equal)))
    (lambda (part)
      (let ((alike (%sliver-values part)))
        (cons (1- (incf (gethash alike counts 0))) alike)))))

(defun %lanes-by-copy (layout)
  "For each copy in LAYOUT, in order, a list of (CHANNELS . LANE) for its different
lanes, the one with the lowest channel first."
  (if (%one-list-p layout)
      (loop with channels = (loop for c below (length layout) collect c)
            for lane in (aref layout 0)
            collect (list (cons channels lane)))
      (let ((by-copy (make-hash-table :test #'equal)) (copies '()))
        (loop for lanes across layout
              for c from 0
              do (dolist (lane lanes)
                   (let* ((key (cons (lane-id lane) (lane-copy lane)))
                          (copy (or (gethash key by-copy)
                                    (first (push (setf (gethash key by-copy) (list lane)) copies))))
                          (same (rassoc lane (rest copy) :test #'eq)))
                     (if same
                         (push c (car same))
                         (push (cons (list c) lane) (rest copy))))))
        (loop for (nil . lanes) in (%in-order (nreverse copies)
                                              (lambda (a b) (< (lane-place (first a)) (lane-place (first b)))))
              collect (loop for (channels . lane) in (reverse lanes)
                            collect (cons (reverse channels) lane))))))

(defun %lane-items (lane)
  "The runs and slivers of LANE, each a list of parts, in the playing order of their first
parts."
  (let ((runs (%lane-runs lane)))
    (loop for part across (lane-parts lane)
          if (not (%heard-p part)) collect (list part)
          else if (eq part (first (first runs))) collect (pop runs))))

(defun %same-on-channels (lanes)
  "Which runs and slivers of one copy are the same on several channels: those that start at
one frame and have the same coverage, whatever scalings they went through. Of several
slivers alike at one frame, the first on one channel is the first on another, and so on.
LANES are the copy's, as in %LANES-BY-COPY. Returns a list of groups, by lowest channel, then
in playing order. A group is a list of (CHANNELS LANE PARTS INDEX), one for each different
lane that has the run or sliver PARTS, as its item number INDEX, the one with the lowest
channel first."
  (let ((groups '())
        ;; If the channels share one lane there's nothing to compare.
        (by-key (when (rest lanes) (make-hash-table :test #'equal))))
    (loop for (channels . lane) in lanes
          for sliver-key = (when by-key (%make-sliver-key))
          do (loop for parts in (%lane-items lane)
                   for index from 0
                   for first = (first parts)
                   for key = (cond ((not by-key) nil)
                                   ((%heard-p first) (cons (part-start first) (%run-spans parts)))
                                   (t (funcall sliver-key first)))
                   for group = (and key (gethash key by-key))
                   for member = (list channels lane parts index)
                   do (cond (group (push member (rest group)))
                            (t (push (list member) groups)
                               (when key (setf (gethash key by-key) (first groups)))))))
    (loop for (first . others) in (nreverse groups)
          collect (cons first (reverse others)))))

(defstruct group
  "A run or sliver of one copy, for %SEPARATE-COPIES. MEMBERS is a group as in
%SAME-ON-CHANNELS, NUMBER its place among all of them, and COPY the copy it goes to.
LISTED-AS is for that of its parts, if it's a sliver (see PART)."
  number copy listed-as members)

(defun %separate-groups (lanes namer added number)
  "The GROUPs of the copy that has LANES, a list of (CHANNELS . LANE), numbered from
NUMBER. One that isn't on the copy's lowest channel, but is on one of those ADDED together,
gets a copy of its own. If it's a sliver like one on the lowest channel, it's listed as that."
  (let ((lowest (first (car (first lanes))))
        (slivers (make-hash-table :test #'equal))) ; the %SLIVER-VALUES on the lowest channel
    (loop for members in (%same-on-channels lanes)
          for number from number
          for ((channel) lane (part)) = (first members)
          for alike = (unless (%heard-p part) (%sliver-values part))
          for apart-p = (and (/= channel lowest)
                             (loop for (channels) in members thereis (intersection channels added)))
          when (and alike (= channel lowest))
            do (setf (gethash alike slivers) t)
          collect (make-group
                   :number number :members members
                   :copy (if apart-p
                             (funcall namer :channel channel (lane-copy lane))
                             (lane-copy lane))
                   :listed-as (when (and apart-p alike (gethash alike slivers)) (lane-copy lane))))))

(defun %group-standing (group)
  "The STANDING of the new lane that GROUP goes to, or NIL if it isn't a loop's."
  (destructuring-bind (channels lane &rest item) (first (group-members group))
    (declare (ignore item))
    (%new-standing lane (not (eql (group-copy group) (lane-copy lane))) (first channels))))

(defun %one-thing-p (member other)
  "True if MEMBER and OTHER, of one group as in %SAME-ON-CHANNELS, are one thing on the
channels of both (see %SAME-PART-P)."
  (let ((parts (third member)) (others (third other)))
    (and (= (length parts) (length others)) (every #'%same-part-p parts others))))

(defun %on-every-channel-p (members channels)
  "True if the group MEMBERS is one thing on all of the source's CHANNELS, a number. In a lane
as a version lists it, that's a region written without a list of channels."
  (destructuring-bind (first . others) members
    (and (= channels (loop for (on) in members sum (length on)))
         (if (lane-as-written-p (second first))
             (null (%annotation-channels (part-object (first (third first)))))
             (loop for other in others always (%one-thing-p first other))))))

(defun %lowest-in (source channels)
  "The lowest of CHANNELS that's in the list SOURCE, or of all if that's NIL, for silence."
  (reduce #'min (if source (intersection channels source) channels)))

(defun %members-for (source members channels)
  "Those of MEMBERS, a group as in %SAME-ON-CHANNELS, that an output with SOURCE has, the
one it takes first. SOURCE is a lane, or the list of channels that are added together: none
is silence, which has what's on every one of the source's CHANNELS, a number. Of slivers, the
lowest channel of SOURCE decides. Of runs, it's the lowest channel that has the same one."
  (flet ((lowest (member)
           (if (%heard-p (first (third member)))
               (loop for other in members
                     when (%one-thing-p member other) minimize (first (first other)))
               (%lowest-in source (first member)))))
    (cond ((lane-p source) (remove source members :key #'second :test-not #'eq))
          (source (sort (loop for member in members
                              when (intersection (first member) source) collect member)
                        #'< :key #'lowest))
          ((%on-every-channel-p members channels) members))))

(defun %separate-copies (layout rows namer &key mix-p)
  "The layout of outputs that get ROWS of the channels of LAYOUT: a vector with, for each,
the list of channels in it, or :NONE, as in the CHANNEL-MAP of a POS-SEGMENT. Each run and
sliver that isn't on the lowest channel its copy reaches gets a copy of its own if it's on
one that is added to another, named after its lowest channel by NAMER. What was the same on
several channels is there once where they're put together, as the lowest of them had it.
For MIX-P, see %PUT-TOGETHER."
  (let ((channels (length layout))
        (added (loop for row across rows when (and (consp row) (rest row)) append row)))
    (cond
      ((%one-list-p layout)
       (map 'vector (lambda (row)
                      (cond ((eq row :none) '())
                            (row (aref layout 0))
                            ;; Silence. All parts of a lane that every channel has are alike in this.
                            (t (remove-if (lambda (lane)
                                            (and (lane-as-written-p lane)
                                                 (%annotation-channels
                                                  (part-object (aref (lane-parts lane) 0)))))
                                          (aref layout 0)))))
            rows))
      ((every (lambda (row) (or (eq row :none) (and row (null (rest row))))) rows)
       (map 'vector (lambda (row) (if (eq row :none) '() (aref layout (first row)))) rows))
      (t
       (let ((new (make-array (length rows) :initial-element '())) (number 1))
         (dolist (lanes (%lanes-by-copy layout))
           (let ((groups (%separate-groups lanes namer added number))
                 (made '()))            ; ((SOURCE . LANES) ...)
             (incf number (length groups))
             (loop for row across rows
                   for i from 0
                   ;; One lane, or a list of channels.
                   for source = (if (and (consp row) (null (rest row)))
                                    (or (cdr (assoc (first row) lanes :test #'member)) :none)
                                    row)
                   unless (eq source :none)
                     do (let ((lanes (or (assoc source made :test #'equal)
                                         (first (push (cons source
                                                            (%put-together
                                                             (loop for group in groups
                                                                   for members = (%members-for
                                                                                  source (group-members group)
                                                                                  channels)
                                                                   when members
                                                                     collect (cons group members))
                                                             source mix-p))
                                                      made)))))
                          (dolist (lane (rest lanes)) (push lane (aref new i)))))))
         (%rank-lanes (%share-equal-lists (map-into new #'nreverse new))))))))

(defun %put-together (groups source mix-p)
  "The lanes that GROUPS of what was one copy make for an output with SOURCE, as in
%MEMBERS-FOR. Each is (GROUP . MEMBERS), with those of its members to use, and gives its
copy's lane the parts of the first of them. If SOURCE is a lane, they're all of it and keep
its order. If not, slivers of a lower channel play first. With MIX-P, a sliver is listed where
the first of its members was, and LISTED-AS counts."
  (let ((new '()))
    (loop for (group . members) in (if (lane-p source)
                                       (sort groups #'< :key (lambda (entry) (fourth (second entry))))
                                       groups)
          for (channels lane parts) = (first members)
          for number = (group-number group)
          for copy = (group-copy group)
          for to = (or (find copy new :key #'lane-copy)
                       (first (push (make-lane :id (lane-id lane) :copy copy :place number
                                               :standing (%group-standing group))
                                    new)))
          do (setf (lane-place to) (min number (lane-place to)))
             (when (and (rest members) (part-origins (first parts)))
               (setf parts (%unite-origins parts (mapcar #'third (rest members)))))
             (unless (or (lane-p source) (%heard-p (first parts)))
               (let ((sliver (copy-part (first parts))))
                 (setf (part-order sliver) (cons (%lowest-in source channels) (cdr (part-order sliver)))
                       parts (list sliver))
                 (when mix-p
                   (setf (part-seq sliver) (loop for (nil nil (sliver)) in members
                                                 minimize (part-seq sliver))
                         (part-listed-as sliver) (or (group-listed-as group)
                                                     (part-listed-as sliver))))))
             (dolist (part parts) (push part (lane-parts to))))
    (dolist (lane new (sort new #'< :key #'lane-place))
      (setf (lane-parts lane)
            (%joined-parts
             ;; A run can have slivers between its parts.
             (%in-order (nreverse (lane-parts lane)) #'%starts-before-p))))))

(defun %name-slivers (layout)
  "Gives the new slivers of LAYOUT an origin, a fresh ID. The same sliver on several
channels has one origin, so that swapping or mixing them later doesn't make it two.
Changes the slivers, which only LAYOUT has, and returns LAYOUT."
  (when (%slivers-p layout)
    (dolist (lanes (%lanes-by-copy layout))
      (let ((origins (make-hash-table :test #'equal)))
        (loop for (nil . lane) in lanes
              for sliver-key = (%make-sliver-key)
              do (loop for part across (lane-parts lane)
                       unless (or (%heard-p part) (part-origin part))
                         do (let ((key (funcall sliver-key part)))
                              (setf (part-origin part)
                                    (or (gethash key origins)
                                        (setf (gethash key origins) (%next-annotation-id))))))))))
  layout)

;;; Settling

(defun %settle-sides (layout)
  "Where an edit used both sides of a cut that had a sliver in it, leaves the sliver on
the side that comes first in the output. Each channel and each cut is decided for itself."
  (flet ((settled (lanes)
           (let ((slivers '())
                 (kept (make-hash-table :test #'eql)) ; origin -> the sides of those kept
                 (dropped (make-hash-table :test #'eq)))
             (dolist (lane lanes)
               (loop for part across (lane-parts lane)
                     when (and (not (%heard-p part)) (part-side part))
                       do (push part slivers)))
             (loop for part in (%in-order slivers #'%plays-before-p)
                   for side = (part-side part)
                   do (if (every (lambda (other) (%same-side-p side other)) (gethash (part-origin part) kept))
                          (pushnew side (gethash (part-origin part) kept) :test #'equal)
                          (setf (gethash part dropped) t)))
             (if (zerop (hash-table-count dropped))
                 lanes
                 (loop for lane in lanes
                       collect (if (some (lambda (part) (gethash part dropped)) (lane-parts lane))
                                   (let ((new (copy-lane lane)))
                                     (setf (lane-parts new)
                                           (%joined-parts (loop for part across (lane-parts lane)
                                                                unless (gethash part dropped) collect part)))
                                     new)
                                   lane))))))
    (%map-lists #'settled layout)))

(defun %hand-off (lane keep-slivers-p)
  "Gives the coverage of each sliver of LANE to the nearest heard part in its chain,
counting parts, or the earlier of two. A chain goes on only while each part plays on
exactly from the one before. Slivers in a chain without a heard part are dropped, unless
KEEP-SLIVERS-P. All frames of a part that gets some of a loop are then from everything the
slivers were from too, and the first one is named after the first of them."
  (let* ((parts (lane-parts lane)) (count (length parts)))
    (if (every #'%heard-p parts)
        lane
        (let ((new-parts '()) (new (copy-lane lane)))
          (labels ((hand-off-chain (start end)
                     (let ((heard (loop for i from start below end
                                        when (%heard-p (aref parts i)) collect i)))
                       (if heard
                           ;; Each gets what's from LOW to HIGH, halfway to the next.
                           (loop for low = start then (1+ high)
                                 for (i next) on heard
                                 for high = (if next (floor (+ i next) 2) (1- end))
                                 do (push (covering (aref parts i) low high) new-parts))
                           (when keep-slivers-p
                             (loop for i from start below end do (push (aref parts i) new-parts))))))
                   (covering (part low high)
                     (if (= low high)
                         part
                         (let ((longer (copy-part part)) (first (aref parts low)) (last (aref parts high)))
                           (setf (part-cov-start longer) (min (part-cov-start first) (part-cov-start last))
                                 (part-cov-end longer) (max (part-cov-end first) (part-cov-end last)))
                           (when (part-origins part)
                             (setf (part-origins longer) (origins part low high)))
                           longer)))
                   (origins (part low high)
                     (let* ((all (loop for i from low to high append (part-origins (aref parts i))))
                            (loops (%all-loops all)))
                       (%joined-origins
                        (cons (list 0 1 (third (first all)) loops)
                              (loop for (start end name) in (part-origins part)
                                    when (> end 1) collect (list (max start 1) end name loops)))))))
            (loop with start = 0
                  for i from 1 to count
                  when (or (= i count) (not (%parts-touch-p (aref parts (1- i)) (aref parts i))))
                    do (hand-off-chain start i)
                       (setf start i)))
          (setf (lane-parts new) (coerce (nreverse new-parts) 'simple-vector))
          new))))

(defun %listed-by-beginning (layout)
  "LAYOUT with its lanes in the order of where their copies begin, on any channel. That's how
the versions made during an edit list annotations."
  (let* ((copies (%lanes-by-copy layout))
         (beginnings (make-hash-table :test #'equal))) ; (ID . COPY) -> (PART . LANE)
    (labels ((before-p (a b)            ; either can be NIL, for nowhere
               (and a (or (null b) (%listed-before-p (car a) (cdr a) (car b) (cdr b)))))
             (note (part lane copy)
               (let ((key (cons (lane-id lane) copy)) (new (cons part lane)))
                 (when (before-p new (gethash key beginnings))
                   (setf (gethash key beginnings) new))))
             (beginning (lanes)
               (let ((lane (cdr (first lanes))))
                 (gethash (cons (lane-id lane) (lane-copy lane)) beginnings))))
      (dolist (lanes copies)
        (loop for (nil . lane) in lanes
              for own = (find nil (lane-parts lane) :key #'part-listed-as)
              do (when own (note own lane (lane-copy lane)))
                 (loop for part across (lane-parts lane)
                       when (part-listed-as part) do (note part lane (part-listed-as part)))))
      (let ((ordered (%in-order copies (lambda (a b) (before-p (beginning a) (beginning b))))))
        (if (eq copies ordered)
            layout
            (let ((new (make-hash-table :test #'eq)) (place 0))
              (dolist (lanes ordered)
                (loop for (nil . lane) in lanes
                      do (setf (gethash lane new) (copy-lane lane)
                               (lane-place (gethash lane new)) (incf place))))
              (%map-lists (lambda (lanes)
                            (sort (loop for lane in lanes collect (gethash lane new))
                                  #'< :key #'lane-place))
                          layout)))))))

(defun %settled-runs (layout)
  "The runs of the version that has LAYOUT, once slivers are handed off: (LANE CHANNEL-MASK
RUN) for each, copy by copy. A run that's the same on several channels is one run."
  (let ((layout (if *pending-loops* (%listed-by-beginning layout) layout)))
    (when (%slivers-p layout)
      (setf layout (%map-lists (lambda (lanes) (loop for lane in lanes collect (%hand-off lane nil)))
                               (%settle-sides layout))))
    (loop for lanes in (%lanes-by-copy layout)
          for ((channels . lane) . others) = lanes
          nconc (if others
                    (loop for group in (%same-on-channels lanes)
                          for (nil lane run) = (first group)
                          collect (list lane (%channels->mask (loop for (channels) in group append channels)) run))
                    (loop with mask = (%channels->mask channels)
                          for run in (%lane-runs lane) collect (list lane mask run))))))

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

(defun %moved-annotation (annotation start end channels
                          &optional (copy (%annotation-copy annotation)) spans)
  "The region or label that COPY of ANNOTATION is on [START, END). Labels have no CHANNELS."
  (etypecase annotation
    (region (%make-region :id (region-id annotation) :copy copy
                          :name (region-name annotation) :text (region-text annotation)
                          :channels channels :start start :end end :spans spans))
    (label (%make-label :id (label-id annotation) :copy copy
                        :name (label-name annotation) :text (label-text annotation)
                        :start start :end end :spans spans))))

(defun %settle-annotations (layout points)
  "The regions or labels that a version with LAYOUT, and with POINTS as those of no length,
has, by start."
  (let ((channels (length layout)))
    (%in-order (nconc (loop for (lane mask run) in (%settled-runs layout)
                            for annotation = (part-object (first run))
                            collect (%moved-annotation annotation
                                                       (part-start (first run)) (%part-end (first (last run)))
                                                       (%run-channels mask (%annotation-channels annotation)
                                                                      channels)
                                                       (lane-copy lane) (%run-spans run)))
                      (loop for point in points
                            for limited = (%annotation-channels point)
                            for start = (%annotation-start point)
                            ;; A list of every channel is written as NIL.
                            collect (if (and limited (= (%channels->mask limited) (%full-mask channels)))
                                        (%moved-annotation point start start nil)
                                        point)))
               (lambda (a b) (< (%annotation-start a) (%annotation-start b))))))

(defun %derive-annotations (map channels kind namer)
  "Returns (VALUES LAYOUT POINTS) for the output of MAP: the layout of its regions, labels or
loops, whichever KIND is, and the regions or labels of no length."
  (let ((layout (%name-slivers
                 (%place-lanes map channels kind (lambda (source) (%layout source kind)) namer)))
        ;; An edit's raw versions list the points it added last, as the next step sees them.
        (points (loop for (annotation position mask)
                        in (%follow-points map channels kind
                                           (lambda (source)
                                             (loop for a in (%annotations (%raw source) kind)
                                                   when (%point-p a)
                                                     collect (list a (%annotation-id a) (%annotation-start a)
                                                                   (%annotation-channels a)))))
                      collect (%moved-annotation annotation position position
                                                 (%run-channels mask (%annotation-channels annotation)
                                                                channels)))))
    ;; Labels and loops are the whole sound's, so they reach every channel.
    (unless (eq kind :region)
      (let ((all (loop for c below channels collect c)))
        (setf layout (%separate-copies layout (make-array channels :initial-element all) namer))))
    (values layout points)))

(defun %edit-layout (sound kind annotations operation)
  "The layout of SOUND's annotations of KIND, in the edit under way, after OPERATION changed
their list to ANNOTATIONS. One removed by name goes even if only a sliver of it is left."
  (let* ((old (%annotations sound kind))
         (gone (mapcar #'%annotation-id (set-difference old annotations :test #'eq)))
         (removed-p (and (consp operation)
                         (eq (first operation) (ecase kind (:region :remove-region) (:label :remove-label)))))
         (channels (sound-channels sound))
         (kept (%map-lists
                (lambda (lanes)
                  (remove-if (lambda (lane)
                               (or (member (lane-id lane) gone)
                                   (and removed-p
                                        (equal (second operation)
                                               (%annotation-name (part-object (aref (lane-parts lane) 0)))))))
                             lanes))
                (%layout sound kind)))
         (added (%annotations-layout (set-difference annotations old :test #'eq) channels))
         ;; New ones are listed after all others.
         (seq 0) (place 0))
    (loop for lanes across kept
          do (dolist (lane lanes)
               (setf place (max place (lane-place lane))
                     seq (reduce #'max (lane-parts lane) :key (lambda (part) (1+ (part-seq part)))
                                                         :initial-value seq))))
    (loop for lane in (remove-duplicates (loop for lanes across added append lanes))
          do (incf (lane-place lane) place)
             (loop for part across (lane-parts lane) do (incf (part-seq part) seq)))
    (%share-equal-lists (map 'vector #'append kept added))))

(defun %version-loops (sound)
  "The whole loops from before the edit under way that the whole loops of SOUND are from. For
a version made before it, they're its own."
  (let ((layouts (and *pending-loops* (gethash sound (pending-loops-layouts *pending-loops*)))))
    (if layouts
        (getf layouts :kept)
        (remove-if-not #'%whole-loop-p (sound-loop-tracks sound)))))

(defun %lose-loop (track)
  "Warns that TRACK is lost, or tells the edit that this is a step of."
  (if *pending-loops*
      (setf (gethash track (pending-loops-lost *pending-loops*)) t)
      (%warn-lost-loop track)))

(defstruct loop-run
  "A loop of a version being settled: PARTS, a run or a sliver of LANE, with their SPANS and
ORIGINS. WHOLE-P is true if they play all of it."
  lane parts spans origins whole-p)

(defun %loop-run-start (run) (part-start (first (loop-run-parts run))))

(defun %listed-loops (layout)
  "The LOOP-RUNs of the version that has LAYOUT, with the slivers that a later edit might still
need, in the order in which it lists them: by start, then by copy."
  (let ((layout (%settle-sides (if *pending-loops* (%listed-by-beginning layout) layout))))
    (%in-order
     (loop for lane in (aref layout 0)  ; every channel has the same
           for settled = (copy-lane (%hand-off lane t))
           do (setf (lane-parts settled)
                    ;; Which part of which scaling it was counts only during the edit.
                    (%joined-parts (loop for part across (lane-parts settled)
                                         collect (let ((new (copy-part part)))
                                                   (setf (part-stretch new) nil)
                                                   new))))
           append (loop for parts in (%lane-items settled)
                        for spans = (%parts-spans parts)
                        for length = (loop-track-length (part-object (first parts)))
                        collect (make-loop-run :lane lane :parts parts :spans spans
                                               :origins (%run-origins parts)
                                               :whole-p (and (%heard-p (first parts))
                                                             (%whole-spans-p spans length)))))
     (lambda (a b)
       (or (< (%loop-run-start a) (%loop-run-start b))
           (and (= (%loop-run-start a) (%loop-run-start b))
                (< (lane-copy (loop-run-lane a)) (lane-copy (loop-run-lane b)))))))))

(defun %placed-first-p (a b)
  "True if the LOOP-RUN A was placed before B. In this order a later step of the edit reports those
that it loses."
  (%listed-before-p (first (loop-run-parts a)) (loop-run-lane a)
                    (first (loop-run-parts b)) (loop-run-lane b)))

(defun %has-name-first-p (a b)
  "True if the LOOP-RUN A keeps the name of a loop when B is a copy of it too."
  (destructuring-bind ((depth . rank) (other-depth . other-rank))
      (list (lane-standing (loop-run-lane a)) (lane-standing (loop-run-lane b)))
    (cond ((/= (%loop-run-start a) (%loop-run-start b)) (< (%loop-run-start a) (%loop-run-start b)))
          ((/= depth other-depth) (< depth other-depth))
          (t (< rank other-rank)))))

(defun %settle-loops (layout parents)
  "Returns (VALUES TRACKS KEPT) for the version that has LAYOUT: its loop tracks, and the whole
loops from before the edit that its whole ones are from. Each whole loop of PARENTS that isn't
among those is reported as lost.
Whole copies of a loop compete for its identity. The one that starts first has it. Of those that
start at one frame, it's the one split off less often, so the original wins over a mixed-in copy;
of copies of equal standing, it's the lower channel's. When a merge leaves copies that start
at the same frame with equal standing, the lowest channel that has one of them whole decides: of
those on it, the one that came first there before the merge gets the loop's identity."
  (let* ((runs (%listed-loops layout))
         (whole (remove-if-not #'loop-run-whole-p runs))
         (names (make-hash-table))      ; those that a whole loop has
         (new-names (make-hash-table :test #'eq))
         (kept (make-hash-table :test #'eq)))
    (dolist (run (%in-order whole #'%has-name-first-p))
      (let ((name (third (first (loop-run-origins run)))))
        ;; The next whole copy of a loop is a loop of its own.
        (when (gethash name names) (setf (gethash run new-names) (%next-annotation-id)))
        (setf (gethash name names) t)))
    (dolist (run (%in-order whole #'%placed-first-p))
      (dolist (from (%all-loops (loop-run-origins run))) (setf (gethash from kept) t)))
    (dolist (parent parents)
      (dolist (track (%version-loops parent))
        (unless (gethash track kept) (%lose-loop track))))
    (values
     (loop for run in runs
           for lane = (loop-run-lane run)
           for parts = (loop-run-parts run)
           for object = (part-object (first parts))
           for origins = (loop-run-origins run)
           for by-name = (%joined-origins (loop for (start end name) in origins
                                                collect (list start end name '())))
           collect (make-loop-track
                    :id (lane-id lane) :copy (lane-copy lane) :standing (lane-standing lane)
                    :mode (loop-track-mode object) :count (loop-track-count object)
                    :length (loop-track-length object) :spans (loop-run-spans run)
                    :start (%loop-run-start run) :end (%part-end (first (last parts)))
                    :name (or (gethash run new-names) (third (first origins)))
                    :names (when (and (rest by-name) (not (loop-run-whole-p run))) by-name)))
     (loop for track being the hash-keys of kept collect track))))

(defun %loop-origin-counts (sound)
  "For tests: how many origin intervals each loop lane of SOUND has, in the edit under way."
  (loop for lane in (aref (%layout sound :loop) 0)
        collect (loop for part across (lane-parts lane) sum (length (part-origins part)))))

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

(defun %with-loops (metadata tracks)
  "METADATA, changed to have the whole loops of TRACKS as its :LOOPS."
  (let ((loops (loop for tr in tracks
                     when (%whole-loop-p tr)
                       collect (list :mode (loop-track-mode tr) :start (loop-track-start tr)
                                     :end (loop-track-end tr) :count (loop-track-count tr)))))
    (if loops (setf (getf metadata :loops) loops) (remf metadata :loops))
    metadata))

(defun %settle-sound-after-edit (sound regions labels)
  "SOUND, made by a step of an edit, as a version of its own, with the settled REGIONS and
LABELS."
  (if (zerop (sound-frames sound))
      sound
      (%make-sound :frames (sound-frames sound) :rate (sound-rate sound)
                   :channels (sound-channels sound) :format (sound-format sound)
                   :parent (sound-parent sound) :operation (sound-operation sound)
                   ;; A step that changes no timing has kept its parent's list of loops.
                   :metadata (%with-loops (copy-plist (sound-metadata sound)) (sound-loop-tracks sound))
                   :loop-tracks (sound-loop-tracks sound)
                   :regions (copy-list regions) :marks (copy-list (sound-marks sound))
                   :labels (copy-list labels)
                   :exact-pcm-bits (sound-exact-pcm-bits sound)
                   :dither-none-bits (sound-dither-none-bits sound)
                   :snapshot-name (sound-snapshot-name sound)
                   :op-kind (sound-op-kind sound) :op-fn (sound-op-fn sound)
                   :analysis-fn (sound-analysis-fn sound)
                   :pull-parent-p (sound-pull-parent-p sound)
                   :segment-map (sound-segment-map sound)
                   :source (sound-source sound))))

(defun %call-as-one-edit (parent thunk)
  "Calls THUNK, which edits PARENT in several steps, and returns its result. The
steps don't warn about loops and defer sliver hand-off until the whole edit
finishes. Each loop of PARENT, and each that some step lost, gives one warning
if it isn't whole in the result, whichever versions of it the steps used.
A step has lost a loop if what it made hasn't got it whole once its pieces are
put back together, as if the edit had stopped there."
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
          (dolist (origin (%version-loops result))
            (setf (gethash (loop-track-name origin) kept) t)))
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
loop that is lost: with a warning, or to the edit that this is a step of.
When copies of a loop compete at the same frame, the original keeps its
identity over a mixed-in copy, and the lower channel decides only between
copies of equal standing."
  (let ((runs (stable-sort
               (stable-sort
                (%follow-spans map channels :loop
                               (lambda (source &aux (source (%raw source)))
                                 (loop for tr in (sound-loop-tracks source)
                                       collect (make-item tr (loop-track-id tr) (loop-track-copy tr)
                                                          (loop-track-start tr) (loop-track-end tr)
                                                          (loop-track-spans tr) nil
                                                          (%sliver-origin tr) (%sliver-side tr))))
                               namer defer-p)
                (if defer-p
                    (lambda (a b) (< (run-seq (third a)) (run-seq (third b))))
                    (lambda (a b) (< (second a) (second b)))))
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
                   ;; The next whole copy of a loop is a loop of its own once settled.
                   (when (and (not defer-p) (gethash name names))
                     (setf name (%next-annotation-id)))
                   (setf (gethash name names) t)
                   (dolist (origin origins) (setf (gethash origin kept) t)))
              collect (let ((made (make-loop-track :id id :copy copy :mode (loop-track-mode first)
                                                   :count (loop-track-count first)
                                                   :length (loop-track-length first)
                                                   :start (run-start run) :end (run-end run)
                                                   :spans spans :name name)))
                        (when *pending-loops*
                          (setf (gethash made (pending-loops-origins *pending-loops*)) origins
                                (gethash made (pending-loops-origin-intervals *pending-loops*))
                                (run-origin-intervals run)))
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
  (let ((meta (%with-loops (%strip-dither-meta (sound-metadata parent)) tracks))
        (bwf (getf (sound-metadata parent) :bwf))
        (in-rate (sound-rate parent)))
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
                        annotations exact-bits none-bits extra-metadata)
  "Makes the version of PARENT that OPERATION returns. Regions, marks, labels,
loops, exactness and position-dependent metadata all come from MAP. Only an
operation that edits annotations passes ANNOTATIONS, a list of regions, marks
and labels; only DITHER passes EXACT-BITS or NONE-BITS."
  (let* ((empty-kept (and (= 0 (sound-frames parent) frames)
                          (every #'null map)))
         (untouched (or (and empty-kept (= rate (sound-rate parent)))
                        (%untouched-p parent map rate)))
         (namer (%make-copy-namer))
         (layouts '())                  ; (KIND LAYOUT ...), and :KEPT as in %SETTLE-LOOPS
         (tracks '()))
    (if (and untouched (not *pending-loops*))
        ;; Each version has its own, so that a later edit can tell which version's loop it lost.
        (setf tracks (mapcar #'copy-loop-track (sound-loop-tracks parent)))
        (let ((layout (if untouched (%layout parent :loop) (%derive-annotations map channels :loop namer))))
          (multiple-value-bind (settled kept) (%settle-loops layout (adjoin parent (%map-sources map)))
            (setf tracks settled
                  layouts (list :loop layout :kept (if untouched (%version-loops parent) kept))))))
    (multiple-value-bind (map-exact-bits map-none-bits) (%derive-exactness map)
      (let* ((none-bits (or none-bits (unless exact-bits map-none-bits)))
             (metadata (let ((base (if untouched
                                       (let ((meta (%strip-dither-meta (sound-metadata parent))))
                                         (when none-bits (setf (getf meta :dither) :none))
                                         meta)
                                       (%derive-metadata parent map tracks none-bits rate))))
                         (when extra-metadata
                           (setf base (copy-plist base))
                           (loop for (k v) on extra-metadata by #'cddr
                                 do (setf (getf base k) v)))
                         base)))
        (destructuring-bind (regions marks labels)
            (cond (annotations
                   (when *pending-loops*
                     (destructuring-bind (regions marks labels) annotations
                       (flet ((edit (new kind)
                                ;; Make the same changes to the raw list, and to the layout.
                                (let* ((old (%annotations parent kind))
                                       (gone (mapcar #'%annotation-id (set-difference old new :test #'eq))))
                                  (setf (getf layouts kind) (%edit-layout parent kind new operation))
                                  (append (remove-if (lambda (a) (member (%annotation-id a) gone))
                                                     (%annotations (%raw parent) kind))
                                          (set-difference new old :test #'eq)))))
                         (setf annotations (list (edit regions :region) marks (edit labels :label))))))
                   annotations)
                  ((or untouched empty-kept)
                   (when *pending-loops*
                     (setf (getf layouts :region) (%layout parent :region)
                           (getf layouts :label) (%layout parent :label)))
                   (list (sound-regions (%raw parent)) (sound-marks parent) (sound-labels (%raw parent))))
                  (t
                   (flet ((derive (kind)
                            (multiple-value-bind (layout points) (%derive-annotations map channels kind namer)
                              (setf (getf layouts kind) layout)
                              (if *pending-loops* points (%settle-annotations layout points)))))
                     (list (derive :region) (%derive-marks map channels) (derive :label)))))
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
              (flet ((settled (kind list)
                       (%settle-annotations (getf layouts kind) (remove-if-not #'%point-p list))))
                (let ((settled (%settle-sound-after-edit sound (settled :region regions) (settled :label labels))))
                  (setf (gethash settled (pending-loops-raw *pending-loops*)) sound
                        (gethash settled (pending-loops-layouts *pending-loops*)) layouts
                        sound settled))))
            sound))))))
