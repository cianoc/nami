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

;;; Following spans of audio (regions and loops; labels follow as lanes, below)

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
one. REGION-SLIVERS and SLIVER-META hold unsettled slivers until the outermost
%AS-ONE-EDIT finishes. LABEL-LAYOUTS has the label layout of each settled version
made during the edit, and RAW its unsettled form, for later steps."
  (origins (make-hash-table :test #'eq))
  (origin-intervals (make-hash-table :test #'eq))
  (lost (make-hash-table :test #'eq))
  (region-slivers (make-hash-table :test #'eq))
  (label-layouts (make-hash-table :test #'eq))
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

(defun %run-channels (run object-channels channels)
  "The channel list for RUN, or NIL for every channel. Keeps OBJECT-CHANNELS in
the order it was written if it's still right."
  (let ((mask (run-mask run)))
    (cond ((= mask (%full-mask channels)) nil)
          ((and object-channels (= mask (%channels->mask object-channels))) object-channels)
          (t (%mask->channels mask)))))

;;; Lanes
;;;
;;; An edit under way keeps, for each channel, one ordered list of parts for each
;;; copy of an annotation: a lane. A step places its sources' lanes through its
;;; segment map. Runs are only read off the lanes to compare channels and to settle.

(defstruct part
  "What one stretch of frames plays of an annotation, or a sliver of it that got no
frames, if LENGTH is 0. DIR, COV-START and COV-END are as in SPANS (annotations.lisp).
STRETCH says, during an edit, which part of the source of which scaling it was.
OBJECT is the annotation. ORIGINS is for loops: ((START END LOOP LOOPS) ...),
relative to the part. A sliver has ORIGIN, the same wherever an edit takes it, and
SIDE, the side it's on of each cut through it so far.
SEQ is for listing annotations in order, and says nothing about playing order. It
orders slivers by where they were placed, and heard parts by their run: by its start,
or in a settled version by its place in the list."
  start length dir cov-start cov-end stretch object origins origin side seq)

(defstruct lane
  "The parts of one COPY of the annotation ID on a channel. PARTS is a vector in
playing order; while a step fills the lane it's a list, last part first. PLACE orders
the lanes of a layout, on all channels together, by when they were first placed."
  id copy parts place)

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

(defun %slivers-p (layout)
  (loop for lanes across layout
        thereis (loop for lane in lanes thereis (notevery #'%heard-p (lane-parts lane)))))

(defun %share-equal-lists (layout)
  "LAYOUT, with one list for channels that have the same lanes."
  (loop for c from 1 below (length layout)
        do (setf (aref layout c) (find (aref layout c) layout :test #'equal)))
  layout)

(defun %one-list-p (layout)
  "True if every channel has the same lanes."
  (every (lambda (lanes) (equal lanes (aref layout 0))) layout))

(defun %annotation-parts (object start end spans seq)
  "The parts of the settled annotation OBJECT, on frames [START, END)."
  (loop for (offset length dir cov-start cov-end)
          in (or spans (list (list 0 (- end start) 1 0 (- end start))))
        collect (make-part :start (+ start offset) :length length :dir dir
                           :cov-start cov-start :cov-end cov-end :object object :seq seq)))

(defun %settled-layout (sound kind)
  "The layout of the annotations of KIND that SOUND lists. Points aren't in it."
  (let ((by-copy (make-hash-table :test #'equal)) (lanes '()))
    (flet ((add (id copy parts)
             (let* ((key (cons id copy))
                    (lane (or (gethash key by-copy)
                              (first (push (setf (gethash key by-copy)
                                                 (make-lane :id id :copy copy
                                                            :place (hash-table-count by-copy)))
                                           lanes)))))
               (dolist (part parts) (push part (lane-parts lane))))))
      (ecase kind
        (:label
         (loop for l in (sound-labels sound)
               for seq from 0
               when (< (label-start l) (label-end l))
                 do (add (label-id l) (label-copy l)
                         (%annotation-parts l (label-start l) (label-end l) (label-spans l) seq))))))
    (dolist (lane lanes)
      (setf (lane-parts lane) (coerce (nreverse (lane-parts lane)) 'simple-vector)))
    (make-array (sound-channels sound) :initial-element (nreverse lanes))))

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
                (part-cov-end longer) (max (part-cov-end last) (part-cov-end part)))
          (cons longer (rest parts)))
        (cons part parts))))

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
start, or FROM if that's later, slivers first, and then by SEQ and by the lanes' order."
  (let ((start (max from (part-start part))) (other-start (max from (part-start other))))
    (cond ((/= start other-start) (< start other-start))
          ((not (eq (%heard-p part) (%heard-p other))) (%heard-p other))
          ((/= (part-seq part) (part-seq other)) (< (part-seq part) (part-seq other)))
          (t (< (lane-place lane) (lane-place other-lane))))))

(defstruct placing
  "A copy that a step is placing. For each output channel, FEEDS has the list of FEEDs
for it, last first, and LANES its new lane. LISTED-P: something of it has been placed."
  id copy feeds lanes listed-p)

(defstruct (feed (:constructor make-feed (seg lane placing)))
  "What SEG takes from LANE of its source for the copy PLACING. TO lists the new lanes
that get it."
  seg lane placing to)

(defun %same-feeds-p (feeds others)
  "True if two channels with FEEDS and OTHERS play the same."
  (flet ((same-p (a b)
           (let ((x (feed-seg a)) (y (feed-seg b)))
             (or (eq a b)
                 (and (eq (feed-lane a) (feed-lane b))
                      (= (pos-segment-in-start x) (pos-segment-in-start y))
                      (= (pos-segment-in-end x) (pos-segment-in-end y))
                      (= (pos-segment-out-start x) (pos-segment-out-start y))
                      (= (pos-segment-out-end x) (pos-segment-out-end y))
                      (eq (pos-segment-reversed-p x) (pos-segment-reversed-p y)))))))
    (and (= (length feeds) (length others)) (every #'same-p feeds others))))

(defun %list-feeds (map channels kind layout-of namer)
  "Returns (VALUES FEEDS PLACINGS): the feeds of each segment of MAP that has any, in
output order, as a list of lists, and the copies they go to. Each layer after the first
makes copies of its own."
  (let ((indexes (make-hash-table :test #'eq))
        (placings (make-hash-table :test #'equal))
        (by-segment '()))
    (flet ((index (source)
             (or (gethash source indexes)
                 ;; Labels and loops are on every channel, so any channel has them all.
                 (setf (gethash source indexes) (%index-lanes (aref (funcall layout-of source) 0)))))
           (placing (id copy)
             (let ((key (cons id copy)))
               (or (gethash key placings)
                   (setf (gethash key placings)
                         (make-placing :id id :copy copy
                                       :feeds (make-array channels :initial-element '())
                                       :lanes (make-array channels :initial-element nil)))))))
      (loop for layer in map
            for number from 0
            do (dolist (seg (%in-order layer (lambda (a b) (< (pos-segment-out-start a)
                                                              (pos-segment-out-start b)))))
                 (let ((mask (and (pos-segment-source seg) (%segment-carries seg kind channels)))
                       (feeds '()))
                   (when mask
                     (dolist (lane (%lanes-in (index (pos-segment-source seg))
                                              (pos-segment-in-start seg) (pos-segment-in-end seg)))
                       (let* ((copy (if (zerop number)
                                        (lane-copy lane)
                                        (funcall namer :layer number (lane-copy lane))))
                              (feed (make-feed seg lane (placing (lane-id lane) copy))))
                         (dotimes (c channels)
                           (when (logbitp c mask)
                             (push feed (aref (placing-feeds (feed-placing feed)) c))))
                         (push feed feeds))))
                   (when feeds (push (nreverse feeds) by-segment))))))
    (values (nreverse by-segment)
            (loop for placing being the hash-values of placings collect placing))))

(defun %share-new-lanes (placing)
  "Gives PLACING one new lane for each different list of feeds."
  (let ((feeds (placing-feeds placing)) (lanes (placing-lanes placing)))
    (dotimes (c (length feeds))
      (when (aref feeds c)
        (let ((same (position (aref feeds c) feeds :end c :test #'%same-feeds-p)))
          (setf (aref lanes c)
                (if same
                    (aref lanes same)
                    (let ((lane (make-lane :id (placing-id placing) :copy (placing-copy placing))))
                      (dolist (feed (aref feeds c) lane) (push lane (feed-to feed)))))))))))

(defun %fill-lane (lane part)
  "Adds the newly placed PART to LANE."
  (when (%heard-p part)
    (let ((last (find-if #'%heard-p (lane-parts lane))))
      (setf (part-seq part) (if (and last (%plays-on-p last part)) (part-seq last) (part-start part)))))
  (setf (lane-parts lane) (%append-part (lane-parts lane) part)))

(defun %place-feed (feed)
  "Fills FEED's new lanes with what its segment carries. Returns (FEED PART . NEW-PARTS),
with PART from the source, for each sliver this makes, and for the first part if FEED's copy
isn't listed yet: what %PLACE-LANES has to put in order."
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
          when (and new (not (and listed-p (%heard-p (first new)))))
            do (push (list* feed (aref parts i) new) to-order)
               (setf listed-p t))
    (nreverse to-order)))

(defun %place-lanes (map channels kind layout-of namer)
  "The layout that MAP makes of its sources' annotations of KIND, with CHANNELS
channels. LAYOUT-OF returns a source's layout, and NAMER names new copies. New slivers
have no origin yet, and copies that differ between channels aren't separate yet."
  (multiple-value-bind (by-segment placings) (%list-feeds map channels kind layout-of namer)
    (mapc #'%share-new-lanes placings)
    (let ((listed '()) (slivers 0) (place 0))
      (dolist (feeds by-segment)
        (let* ((seg (feed-seg (first feeds))) (backward (%backward-p seg)))
          (loop for (feed nil . new)
                  in (%in-order (mapcan #'%place-feed feeds)
                                (lambda (a b)
                                  (when backward (rotatef a b))
                                  (%listed-before-p (second a) (feed-lane (first a))
                                                    (second b) (feed-lane (first b))
                                                    (pos-segment-in-start seg))))
                for placing = (feed-placing feed)
                do (unless (placing-listed-p placing)
                     (setf (placing-listed-p placing) t)
                     (push placing listed))
                   (unless (%heard-p (first new))
                     (incf slivers)
                     (dolist (part new) (setf (part-seq part) slivers))))))
      (setf listed (nreverse listed))
      (dolist (placing listed)
        (loop for lane across (placing-lanes placing)
              unless (or (null lane) (lane-place lane)) ; one that several channels share is done
                do (setf (lane-parts lane) (coerce (nreverse (lane-parts lane)) 'simple-vector)
                         (lane-place lane) (incf place))))
      (%share-equal-lists
       (coerce (loop for c below channels
                     collect (loop for placing in listed
                                   for lane = (aref (placing-lanes placing) c)
                                   when (and lane (plusp (length (lane-parts lane)))) collect lane))
               'vector)))))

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

(defun %run-spans (run)
  "The SPANS (annotations.lisp) of an annotation that plays RUN."
  (let ((start (part-start (first run))) (joined '()))
    (dolist (part run)
      (when (part-stretch part)
        (setf part (copy-part part)
              (part-stretch part) nil))
      (setf joined (%append-part joined part)))
    (loop for part in (nreverse joined)
          collect (list (- (part-start part) start) (part-length part) (part-dir part)
                        (part-cov-start part) (part-cov-end part)))))

(defun %make-sliver-key ()
  "Returns a function giving a key for each sliver of a lane, called on them in playing
order. Two lanes' slivers have EQUAL keys if they're alike, at one frame, and as many like
them came before."
  (let ((counts (make-hash-table :test #'equal)))
    (lambda (part)
      (let ((alike (list (part-start part) (part-dir part) (part-cov-start part) (part-cov-end part))))
        (cons (1- (incf (gethash alike counts 0))) alike)))))

(defun %lanes-by-copy (layout)
  "For each copy in LAYOUT, in order, a list of (CHANNELS . LANE) for its different
lanes, the one with the lowest channel first."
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
                        collect (cons (reverse channels) lane)))))

(defun %lane-items (lane)
  "The runs and slivers of LANE, each a list of parts, in the playing order of their first
parts."
  (let ((runs (%lane-runs lane)))
    (loop for part across (lane-parts lane)
          if (not (%heard-p part)) collect (list part)
          else if (eq part (first (first runs))) collect (pop runs))))

(defun %same-on-channels (layout)
  "Which runs and slivers are the same on several channels of LAYOUT: those of one copy
that start at one frame and have the same coverage, whatever scalings they went through.
Of several slivers alike at one frame, the first on one channel is the first on another,
and so on. Returns a list of groups, copy by copy, then by lowest channel, then in playing
order. A group is a list of (CHANNELS LANE PARTS), one for each different lane that has the
run or sliver PARTS, the one with the lowest channel first."
  (flet ((lane-groups (lanes)
           (let ((groups '())
                 ;; If the channels share one lane there's nothing to compare.
                 (by-key (when (rest lanes) (make-hash-table :test #'equal))))
             (loop for (channels . lane) in lanes
                   for sliver-key = (%make-sliver-key)
                   do (loop for parts in (%lane-items lane)
                            for first = (first parts)
                            for key = (cond ((not by-key) nil)
                                            ((%heard-p first) (cons (part-start first) (%run-spans parts)))
                                            (t (funcall sliver-key first)))
                            for group = (and key (gethash key by-key))
                            for member = (list channels lane parts)
                            do (cond (group (push member (rest group)))
                                     (t (push (list member) groups)
                                        (when key (setf (gethash key by-key) (first groups)))))))
             (loop for (first . others) in (nreverse groups)
                   collect (cons first (reverse others))))))
    (mapcan #'lane-groups (%lanes-by-copy layout))))

(defun %separate-copies (layout namer &key spread)
  "Gives each run and sliver of LAYOUT that isn't on the lowest channel its copy reaches
a copy of its own, named after its lowest channel by NAMER, so that channels can be put
together. With SPREAD, every channel gets every lane, and what was the same on several
channels is there once, as the lowest of them had it."
  (if (%one-list-p layout)
      layout
      (let ((copies (make-hash-table :test #'eq)) ; part -> its copy from now on
            (new-lists (make-array (length layout) :initial-element '()))
            (place 0))
        (loop with last-lane = nil and lowest = nil
              for group in (%same-on-channels layout)
              for ((channel) lane) = (first group)
              do (unless (and last-lane (= (lane-id lane) (lane-id last-lane))
                              (= (lane-copy lane) (lane-copy last-lane)))
                   (setf lowest channel))
                 (setf last-lane lane)
                 (loop with copy = (if (= channel lowest)
                                       (lane-copy lane)
                                       (funcall namer :channel channel (lane-copy lane)))
                       for (nil nil parts) in (if spread (list (first group)) group)
                       do (dolist (part parts) (setf (gethash part copies) copy))))
        (loop for lanes in (%lanes-by-copy layout)
              do (loop for (channels . lane) in lanes
                       do (loop for new in (%divide-lane lane copies)
                                do (setf (lane-place new) (incf place))
                                   (if spread
                                       (push new (aref new-lists 0))
                                       (dolist (c channels) (push new (aref new-lists c)))))))
        (map-into new-lists #'nreverse new-lists)
        (if spread
            (fill new-lists (aref new-lists 0))
            (%share-equal-lists new-lists)))))

(defun %divide-lane (lane copies)
  "The lanes that LANE becomes when each of its parts goes to the copy that the table
COPIES has for it. Parts without one are left out."
  (let ((new '()))
    (loop for part across (lane-parts lane)
          for copy = (gethash part copies)
          when copy
            do (push part (lane-parts (or (find copy new :key #'lane-copy)
                                          (first (push (make-lane :id (lane-id lane) :copy copy) new))))))
    (dolist (lane new (nreverse new))
      (setf (lane-parts lane) (coerce (nreverse (lane-parts lane)) 'simple-vector)))))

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
                       do (push (cons part lane) slivers)))
             (loop for (part) in (%in-order slivers (lambda (a b)
                                                      (%listed-before-p (car a) (cdr a) (car b) (cdr b))))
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
                                           (remove-if (lambda (part) (gethash part dropped)) (lane-parts lane)))
                                     new)
                                   lane))))))
    (if (%slivers-p layout)
        (let ((done '())) ; (LANES . SETTLED-LANES), so that channels go on sharing them
          (map 'vector (lambda (lanes)
                         (cdr (or (assoc lanes done :test #'eq)
                                  (first (push (cons lanes (settled lanes)) done)))))
               layout))
        layout)))

(defun %hand-off (lane keep-slivers-p)
  "Gives the coverage of each sliver of LANE to the nearest heard part in its chain,
counting parts, or the earlier of two. A chain goes on only while each part plays on
exactly from the one before. Slivers in a chain without a heard part are dropped, unless
KEEP-SLIVERS-P."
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
                                 do (push (covering (aref parts i) (aref parts low) (aref parts high))
                                          new-parts))
                           (when keep-slivers-p
                             (loop for i from start below end do (push (aref parts i) new-parts))))))
                   (covering (part first last)
                     (if (eq first last)
                         part
                         (let ((longer (copy-part part)))
                           (setf (part-cov-start longer) (min (part-cov-start first) (part-cov-start last))
                                 (part-cov-end longer) (max (part-cov-end first) (part-cov-end last)))
                           longer))))
            (loop with start = 0
                  for i from 1 to count
                  when (or (= i count) (not (%parts-touch-p (aref parts (1- i)) (aref parts i))))
                    do (hand-off-chain start i)
                       (setf start i)))
          (setf (lane-parts new) (coerce (nreverse new-parts) 'simple-vector))
          new))))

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
                 (push (cons (run-seq run) (%record-sliver-meta made run)) slivers)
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
              (mapcar #'cdr (stable-sort (nreverse slivers) #'< :key #'car))))))

(defun %label-layout (sound)
  "SOUND's labels as the next step of an edit sees them."
  (or (and *pending-loops* (gethash sound (pending-loops-label-layouts *pending-loops*)))
      (%settled-layout sound :label)))

(defun %settle-labels (layout points)
  "The labels that a version with LAYOUT and the labels POINTS of no length has, by start."
  (let ((lanes (aref layout 0)))
    ;; Labels that start together are listed in the order of their lanes. For a step of an
    ;; edit that's by where the lanes begin, otherwise by when they were placed, which isn't
    ;; the same if there are several layers.
    (when *pending-loops*
      (setf lanes (%in-order lanes (lambda (a b)
                                     (%listed-before-p (aref (lane-parts a) 0) a
                                                       (aref (lane-parts b) 0) b)))))
    (%in-order (nconc (loop for lane in (aref (%settle-sides (vector lanes)) 0)
                            nconc (loop for run in (%lane-runs (%hand-off lane nil))
                                        for l = (part-object (first run))
                                        collect (%make-label :id (lane-id lane) :copy (lane-copy lane)
                                                             :name (label-name l) :text (label-text l)
                                                             :start (part-start (first run))
                                                             :end (%part-end (car (last run)))
                                                             :spans (%run-spans run))))
                      (copy-list points))
               (lambda (a b) (< (label-start a) (label-start b))))))

(defun %point-label-p (label) (= (label-start label) (label-end label)))

(defun %derive-labels (map channels namer)
  "Returns (VALUES LABELS LAYOUT)."
  (let ((layout (%separate-copies
                 (%name-slivers (%place-lanes map channels :label #'%label-layout namer))
                 namer :spread t))
        ;; An edit's raw versions list the points it added last, as the next step sees them.
        (points (loop for (l position)
                        in (%follow-points map channels :label
                                           (lambda (source)
                                             (loop for l in (sound-labels (%raw source))
                                                   when (%point-label-p l)
                                                     collect (list l (label-id l) (label-start l) nil))))
                      collect (%make-label :id (label-id l) :copy (label-copy l)
                                           :name (label-name l) :text (label-text l)
                                           :start position :end position))))
    (values (%settle-labels layout points) layout)))

(defun %edit-label-layout (sound labels operation)
  "The label layout of SOUND, in the edit under way, after OPERATION changed its list of
labels to LABELS. A label removed by name goes even if only a sliver of it is left."
  (let* ((old (sound-labels sound))
         (gone (mapcar #'label-id (set-difference old labels :test #'eq)))
         (name (when (and (consp operation) (eq (first operation) :remove-label)) (second operation)))
         (lanes (remove-if (lambda (lane)
                             (or (member (lane-id lane) gone)
                                 (and name (equal name (label-name (part-object (aref (lane-parts lane) 0)))))))
                           (aref (%label-layout sound) 0)))
         ;; New ones are listed after all others.
         (seq (loop for lane in lanes maximize (1+ (reduce #'max (lane-parts lane) :key #'part-seq))))
         (place (loop for lane in lanes maximize (1+ (lane-place lane)))))
    (make-array (sound-channels sound)
                :initial-element
                (append lanes
                        (loop for l in (remove-if #'%point-label-p (set-difference labels old :test #'eq))
                              for parts = (%annotation-parts l (label-start l) (label-end l) (label-spans l)
                                                             (or seq 0))
                              for new-place from (or place 0)
                              collect (make-lane :id (label-id l) :copy (label-copy l) :place new-place
                                                 :parts (coerce parts 'simple-vector)))))))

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

(defun %settle-sound-after-edit (sound labels)
  "Finalizes deferred slivers on SOUND, returning a new immutable SOUND with
settled regions, loops and metadata, and the settled LABELS."
  (if (zerop (sound-frames sound))
      sound
      (let* ((*defer-handoff* nil)
             (map (identity-map sound :kept t))
             (channels (sound-channels sound))
             (namer (%make-copy-namer))
             (tracks (%derive-loops sound map channels namer nil))
             (regions (%derive-regions map channels namer nil))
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
                        annotations exact-bits none-bits extra-metadata)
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
                               do (when *pending-loops*
                                    (multiple-value-bind (ivs found)
                                        (gethash tr (pending-loops-origin-intervals *pending-loops*))
                                      (when found
                                        (setf (gethash cp (pending-loops-origin-intervals *pending-loops*)) ivs)))
                                    (when (= (loop-track-start tr) (loop-track-end tr))
                                      (let ((meta (or (gethash tr (pending-loops-sliver-meta *pending-loops*))
                                                      (cons tr nil)))) ; its own origin, no sides
                                        (setf (gethash tr (pending-loops-sliver-meta *pending-loops*)) meta
                                              (gethash cp (pending-loops-sliver-meta *pending-loops*)) meta))))
                               collect cp)
                         (%derive-loops parent map channels namer defer-p)))
             (metadata (let ((base (if untouched
                                       (let ((meta (%strip-dither-meta (sound-metadata parent))))
                                         (when none-bits (setf (getf meta :dither) :none))
                                         meta)
                                       (%derive-metadata parent map tracks none-bits rate))))
                         (when extra-metadata
                           (setf base (copy-plist base))
                           (loop for (k v) on extra-metadata by #'cddr
                                 do (setf (getf base k) v)))
                         base))
             (reg-slivers nil)
             (label-layout nil)
             (settled-labels nil))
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
                                 label-layout (%edit-label-layout parent labels operation)
                                 annotations (list (edit regions (sound-regions parent) (sound-regions raw) #'region-id)
                                                   marks
                                                   (edit labels (sound-labels parent) (sound-labels raw) #'label-id)))))))
                   annotations)
                  ((or untouched empty-kept)
                   (when *pending-loops*
                     (setf reg-slivers (gethash (%raw parent) (pending-loops-region-slivers *pending-loops*))
                           label-layout (%label-layout parent)))
                   (list (sound-regions (%raw parent)) (sound-marks parent) (sound-labels (%raw parent))))
                  (t
                   (multiple-value-bind (regs rsl) (%derive-regions map channels namer defer-p)
                     (multiple-value-bind (lbls layout) (%derive-labels map channels namer)
                       (setf reg-slivers rsl label-layout layout settled-labels lbls)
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
              (let ((settled (%settle-sound-after-edit
                              sound
                              (or settled-labels
                                  (%settle-labels label-layout (remove-if-not #'%point-label-p labels))))))
                (setf (gethash settled (pending-loops-raw *pending-loops*)) sound
                      (gethash settled (pending-loops-label-layouts *pending-loops*)) label-layout
                      sound settled)))
            sound))))))
