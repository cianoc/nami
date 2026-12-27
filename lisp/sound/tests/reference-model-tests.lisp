(in-package #:nami-sound/tests)

;;;; Slow frame-by-frame reference model for regions, marks, labels, loops and
;;;; exactness, and the property tests that compare it with the real operations.
;;;;
;;;; The model is written from the spec's rules and shares nothing with src/.
;;;;
;;;; A version is what each channel plays: FRAMES, with a boundary before, between
;;;; and after them.
;;;;   - A frame holds a CELL for every annotation copy it plays: the direction, and
;;;;     the part of the annotation it stands for (its coverage).
;;;;   - A boundary holds, in the order they play, the cells of the audio that
;;;;     rounded to no frames there: SLIVERS.
;;;; An edit places parts of its sources. Output frame U of a part made of source
;;;; frames [A, B) samples A + (U + 1/2)(B - A)/L, or B - (U + 1/2)(B - A)/L when
;;;; reversed, and plays the source frame that holds that position. Everything else
;;;; follows from which frames play what:
;;;;   - a SPAN is a stretch of frames that plays one copy at one rate without a
;;;;     gap or a sliver of it in between. Spans that a scaling brings to the same
;;;;     rate stay separate until the edit it is part of is over. A later scaling
;;;;     takes a span as one piece: either some frames play it, and share its
;;;;     coverage evenly, or none do, and it becomes a sliver;
;;;;   - once the whole edit is laid out, slivers are handed off. Listing the spans
;;;;     and slivers of a copy in playing order, a chain goes on only if the next
;;;;     starts where the last one ended, and plays on exactly from it. A sliver
;;;;     gives its coverage to the nearest span in its chain (counting steps), the
;;;;     earlier of two. If there is none, only loops keep it, for a later edit;
;;;;   - cutting at a boundary leaves its slivers on both sides. If one edit uses
;;;;     both sides, the slivers are on the side that comes first in the output;
;;;;   - all that a region function does is one edit, however many steps it has and
;;;;     whatever region functions they have: its steps hand off nothing. A version
;;;;     kept from inside one is as if the edit had stopped there;
;;;;   - a region goes on while the next frame plays the same copy in the same
;;;;     direction, further on in it;
;;;;   - every layer of a mix after the first is a separate copy;
;;;;   - regions belong to channels; labels, marks and loops to the whole sound.
;;;;     Merging channels puts every label, mark and loop on all of them at once,
;;;;     also in the middle of an edit, with separate copies where the channels
;;;;     differ. So a region function that splits, edits and merges channels gives
;;;;     what its steps would as separate edits;
;;;;   - the same frame or sliver of a copy on several channels is one when they are
;;;;     merged or mixed. Of slivers alike at one boundary, the first on one channel
;;;;     is the first on another, the second the second, and so on;
;;;;   - a loop is there if one run of frames of one copy covers all of it;
;;;;   - of several copies of a loop, one keeps its identity, so a warning is about the
;;;;     others. The copy that starts first keeps it, even a mixed-in one when the
;;;;     original starts later. Only where they start at the same frame does the
;;;;     original keep it over a mixed-in copy, whatever channels they are on;
;;;;   - the lower channel decides only between copies of equal standing that start at
;;;;     the same frame. Equal standing is having been split off as a separate copy the
;;;;     same number of times. Where channels differ at a merge, the higher channel's is
;;;;     split off too, so a mixed-in copy on a lower channel can win over it.
;;;;   - When a mix joins matching parts of a region that were compressed to zero frames on
;;;;     two channels, and they lie on different sides of a cut, the lower channel's side is
;;;;     kept.
;;;;   - When a mix brings parts of different copies of a region that were compressed to zero
;;;;     frames, from opposite sides of a cut, to the same frame, the lower channel's part
;;;;     counts as playing first.
;;;;   - When a merge leaves copies that start at the same frame with equal standing, the
;;;;     lowest channel that has one of them whole decides: of those on it, the one that came
;;;;     first there before the merge gets the loop's identity.
;;;;     "Came first there" means the copy that had the loop's identity on that channel. If
;;;;     it's no longer among the tied ones, it's the next in line: split off less often, then
;;;;     mixed in earlier.

(defvar *ann-count* 0)

(defstruct ann (id (incf *ann-count*)) kind name length text)

(defstruct cell ann copy dir cov-lo cov-hi
  inst    ; during an edit, the whole loops of its sources that this came from
  name    ; for loops: the same in every version, but not in two loops of one
  stretch ; during an edit, which span of which of its scalings this is part of
  origin  ; for slivers, during an edit: (ID . DIRECTION) of the sliver this was at first,
          ; the same on every channel that has it
  side)   ; and the side it is on, :BEFORE or :AFTER, of each cut through it so far

(defstruct (ref (:constructor %make-ref))
  (frames 0) (channels 1)
  cells      ; [channel][frame] -> list of CELLs
  gaps       ; [channel][boundary, 0 to FRAMES] -> list of sliver CELLs, in playing order
  points)    ; list of (ANN POSITION CHANNELS): marks and zero-length annotations

(defun ref-lanes (channels size)
  (coerce (loop repeat channels collect (make-array size :initial-element '())) 'vector))

(defun ref-new (frames &optional (channels 1))
  (%make-ref :frames frames :channels channels
             :cells (ref-lanes channels frames) :gaps (ref-lanes channels (1+ frames))))

(defun ref-all-channels (m)
  (loop for c below (ref-channels m) collect c))

(defun map-lanes (lanes fn)
  (coerce (loop for lane across lanes
                for c from 0
                collect (let ((new (make-array (length lane))))
                          (dotimes (i (length lane) new)
                            (setf (aref new i) (funcall fn c i (aref lane i))))))
          'vector))

(defun ref-map-cells (m fn &optional (gap-fn (lambda (c p cells) (declare (ignore c p)) cells)))
  "Copy of M with (FUNCALL FN CHANNEL FRAME CELLS) in place of every frame's cells,
and (FUNCALL GAP-FN CHANNEL BOUNDARY CELLS) in place of every boundary's."
  (%make-ref :frames (ref-frames m) :channels (ref-channels m) :points (ref-points m)
             :cells (map-lanes (ref-cells m) fn) :gaps (map-lanes (ref-gaps m) gap-fn)))

(defun ref-add (m kind name a b &key text channels)
  "Attaches a span annotation covering [A, B) (a point when A = B)."
  (let ((ann (make-ann :kind kind :name name :length (- b a) :text text)))
    (if (= a b)
        (let ((new (copy-ref m)))
          (setf (ref-points new) (append (ref-points m) (list (list ann a (ref-all-channels m)))))
          new)
        (let ((loop-name (gensym "LOOP")))
          (ref-map-cells m (lambda (c i cells)
                             (if (and (<= a i) (< i b) (or (null channels) (member c channels)))
                                 (append cells (list (make-cell :ann ann :copy '() :dir 1
                                                                :cov-lo (- i a) :cov-hi (1+ (- i a))
                                                                :name loop-name)))
                                 cells)))))))

(defun ref-remove-name (m kind name)
  (labels ((hit (ann) (and (eq kind (ann-kind ann)) (equal name (ann-name ann))))
           (rest-of (c i cells)
             (declare (ignore c i))
             (remove-if (lambda (cell) (hit (cell-ann cell))) cells)))
    (let ((new (ref-map-cells m #'rest-of #'rest-of)))
      (setf (ref-points new) (remove-if (lambda (p) (hit (car p))) (ref-points m)))
      new)))

;;; How one cell follows another

(defun same-copy-p (x y)
  (and (eq (cell-ann x) (cell-ann y)) (equal (cell-copy x) (cell-copy y))))

(defun same-audio-p (x y)
  "The same audio of the same copy (at one frame or boundary)."
  (and (same-copy-p x y) (= (cell-dir x) (cell-dir y))
       (= (cell-cov-lo x) (cell-cov-lo y)) (= (cell-cov-hi x) (cell-cov-hi y))))

(defun ref-add-cells (cells more)
  "CELLS, and those of MORE, which another channel plays at the same place, that CELLS
doesn't have. Of several alike, the first of MORE is the first of CELLS, and so on.
What both have is one, whatever loops of the sources it came from: it's named as in
CELLS, and comes from all of them."
  (let ((left (copy-list cells)) (new '()))
    (dolist (cell more (append cells (nreverse new)))
      (let ((same (find-if (lambda (x) (same-audio-p x cell)) left)))
        (cond (same (setf left (remove same left :test #'eq)
                          (cell-inst same) (union (cell-inst same) (cell-inst cell) :test #'eq)))
              (t (push cell new)))))))

(defun ref-continues-p (prev next)
  "NEXT plays on from PREV, or from further on."
  (and next
       (= (cell-dir prev) (cell-dir next))
       (if (plusp (cell-dir prev))
           (>= (cell-cov-lo next) (cell-cov-hi prev))
           (<= (cell-cov-hi next) (cell-cov-lo prev)))))

(defun ref-touches-p (prev next)
  "NEXT plays on exactly where PREV stops."
  (and (= (cell-dir prev) (cell-dir next))
       (if (plusp (cell-dir prev))
           (= (cell-cov-lo next) (cell-cov-hi prev))
           (= (cell-cov-hi next) (cell-cov-lo prev)))))

(defun cell-width (cell) (- (cell-cov-hi cell) (cell-cov-lo cell)))

(defun cell-copy-depth (cell)
  "How many times the copy that CELL plays was split off as a separate one."
  (loop for copy = (cell-copy cell) then (third copy) while copy count t))

;;; Reading runs off the frames

(defun ref-channel-runs (m channel kind)
  "Runs of KIND on CHANNEL, each (ANN COPY START END POSITIONS CELLS)."
  (let ((lane (aref (ref-cells m) channel))
        (runs '()))
    (flet ((find-cell (i cell)
             (when (< i (ref-frames m))
               (let ((same (remove-if-not (lambda (x) (same-copy-p x cell)) (aref lane i))))
                 (assert (null (rest same)) () "Two samples of one copy at frame ~D." i)
                 (first same)))))
      (dotimes (i (ref-frames m) (nreverse runs))
        (dolist (cell (aref lane i))
          (when (eq kind (ann-kind (cell-ann cell)))
            (let ((before (and (plusp i) (find-cell (1- i) cell))))
              (unless (and before (ref-continues-p before cell))
                (let ((cells (list cell)))
                  (loop for j from (1+ i)
                        for next = (find-cell j cell)
                        while (and next (ref-continues-p (first cells) next))
                        do (push next cells))
                  (setf cells (nreverse cells))
                  (push (list (cell-ann cell) (cell-copy cell) i (+ i (length cells))
                              (mapcar (lambda (x) (list (cell-dir x) (cell-cov-lo x) (cell-cov-hi x))) cells)
                              cells)
                        runs))))))))))

(defun ref-runs (m kind)
  "Runs of KIND over all channels. The same run on several channels is one run.
Each is (ANN START END CHANNELS CELLS), with CHANNELS NIL for every channel."
  (let ((seen '()))
    (dolist (c (ref-all-channels m))
      (dolist (run (ref-channel-runs m c kind))
        (destructuring-bind (ann copy start end positions cells) run
          (let* ((key (list copy start end positions))
                 (entry (find-if (lambda (e) (and (eq (first e) ann) (equal (second e) key))) seen)))
            (if entry
                (setf (third entry) (append (third entry) (list c))
                      (fourth entry) (append (fourth entry) cells))
                (push (list ann key (list c) cells) seen))))))
    (loop for (ann (nil start end nil) channels cells) in (nreverse seen)
          collect (list ann start end
                        (if (= (length channels) (ref-channels m)) nil channels)
                        cells))))

(defun ref-whole-loop-p (run)
  "True if RUN plays all of its loop, from one end to the other without a gap."
  (destructuring-bind (ann start end channels cells) run
    (declare (ignore channels))
    ;; CELLS holds one channel's frames after another's, all alike.
    (let* ((cells (subseq cells 0 (- end start)))
           (first (first cells))
           (last (car (last cells))))
      (and (loop for (prev next) on cells while next always (ref-touches-p prev next))
           (= 0 (min (cell-cov-lo first) (cell-cov-lo last)))
           (= (ann-length ann) (max (cell-cov-hi first) (cell-cov-hi last)))))))

;;; Laying out an edit

(defstruct (span (:constructor make-span (start end cells)))
  start end cells)  ; CELLS: one for each frame

(defun span-whole (span)
  "One cell for all that SPAN plays."
  (let ((new (copy-cell (first (span-cells span)))))
    (setf (cell-cov-lo new) (reduce #'min (span-cells span) :key #'cell-cov-lo)
          (cell-cov-hi new) (reduce #'max (span-cells span) :key #'cell-cov-hi)
          (cell-inst new) (remove-duplicates (reduce #'append (span-cells span) :key #'cell-inst)
                                             :test #'eq))
    new))

(defun ref-spans (m channel a b)
  "The spans of the frames [A, B) of CHANNEL: each as many frames as play one copy
at one rate without a gap, or a sliver of it between them. The spans of a scaling
stay separate."
  (let ((lane (aref (ref-cells m) channel)) (open '()) (closed '()))
    (loop for i from a below b
          do (let ((next '()))
               (dolist (cell (aref lane i))
                 (let ((span (find-if (lambda (span)
                                        (let ((last (first (span-cells span))))
                                          (and (same-copy-p last cell) (ref-touches-p last cell)
                                               (= (cell-width last) (cell-width cell))
                                               (equal (cell-stretch last) (cell-stretch cell))
                                               (notany (lambda (sliver) (same-copy-p sliver cell))
                                                       (aref (aref (ref-gaps m) channel) i)))))
                                      open)))
                   (cond (span (push cell (span-cells span))
                               (setf (span-end span) (1+ i) open (remove span open)))
                         (t (setf span (make-span i (1+ i) (list cell)))))
                   (push span next)))
               (setf closed (append open closed) open next)))
    (setf closed (append open closed))
    (dolist (span closed (stable-sort closed #'< :key #'span-start))
      (setf (span-cells span) (reverse (span-cells span))))))

(defun ref-cut-sliver (cell side)
  "Notes that CELL is on SIDE of a cut through it, as seen in its first direction."
  (let ((side (cond ((= (cell-dir cell) (cdr (cell-origin cell))) side)
                    ((eq side :before) :after)
                    (t :before))))
    (setf (cell-side cell) (append (cell-side cell) (list side)))))

(defun ref-play-order (m channel a b backward)
  "What the source frames [A, B) of CHANNEL play, first to last: spans, and
(BOUNDARY . SLIVER) for the slivers from the boundaries A to B."
  (let ((starting (make-hash-table)) (ending (make-hash-table)) (items '()))
    (dolist (span (ref-spans m channel a b))
      (push span (gethash (span-start span) starting))
      (push span (gethash (span-end span) ending)))
    (flet ((slivers (p)
             (loop for cell in (aref (aref (ref-gaps m) channel) p)
                   for new = (copy-cell cell)
                   ;; A cut through P leaves its slivers on this side as well.
                   do (cond ((and (= p a) (plusp a)) (ref-cut-sliver new :after))
                            ((and (= p b) (< b (ref-frames m))) (ref-cut-sliver new :before)))
                   collect (cons p new))))
      (if backward
          (loop for p from b downto a
                do (dolist (item (reverse (slivers p))) (push item items))
                   (dolist (span (gethash p ending)) (push span items)))
          (loop for p from a to b
                do (dolist (item (slivers p)) (push item items))
                   (dolist (span (gethash p starting)) (push span items)))))
    (nreverse items)))

(defun ref-played-frames (a b length reversed)
  "The source frame that each of LENGTH output frames of a part [A, B) plays."
  (let ((played (make-array length)) (step (/ (- b a) length)))
    (dotimes (u length played)
      (setf (aref played u) (floor (if reversed
                                       (- b (* (+ u 1/2) step))
                                       (+ a (* (+ u 1/2) step))))))))

(defun ref-place-points (out part-points played at reversed at-end kinds reached-from)
  "Marks are the starts of frames: the first frame at or after the mark, or the
end. Reversed, that frame's place counted from the other end, and 0 for the end."
  (loop for (ann pos from) in part-points
        for before = (count-if (lambda (f) (< f pos)) played)
        for length = (length played)
        for to = (+ at (cond ((not reversed) (if (eql pos at-end) length before))
                             (t (max 0 (1- (count-if (lambda (f) (>= f pos)) played))))))
        for reached = (funcall reached-from from)
        when (and reached (member (ann-kind ann) kinds))
          do (let ((there (find-if (lambda (p) (and (eq ann (first p)) (= to (second p))))
                                   (ref-points out))))
               (if there
                   (setf (third there) (sort (union reached (third there)) #'<))
                   (push (list ann to reached) (ref-points out))))))

(defun ref-arrange (frames channels parts)
  "Builds a model from PARTS, in output order, each a plist: :MODEL, :A and :B (the
source frames), :OUT-FRAMES (their length in the output, default (- B A)), :AT
(output frame), :REV, :LAYER (default 0), :ROUTE (function from output channel to
a list of source channels, or :NONE), :KINDS (kinds that follow). Slivers aren't
handed off yet: that takes the whole edit."
  (let ((out (ref-new frames channels))
        (tag (gensym "MIX")))
    (dolist (part parts (ref-name-slivers out))
      (destructuring-bind (&key model (a 0) (b (ref-frames model)) (out-frames (- b a)) (at 0) rev
                             (layer 0) (route #'list) (kinds '(:region :label :loop :mark)))
          part
        (when (and (< a b) (plusp out-frames))
          (let* ((played (ref-played-frames a b out-frames rev))
                 ;; Reversed to a single frame, a part reads as it does forward.
                 (backward (and rev (> out-frames 1)))
                 (at-end (when (= b (ref-frames model)) b))
                 (scaling (unless (= out-frames (- b a)) (gensym "SCALING"))))
            (flet ((boundary (p)
                     ;; Where source boundary P is in the output: after the frames
                     ;; that play what comes before it.
                     (+ at (count-if (if backward (lambda (f) (>= f p)) (lambda (f) (< f p))) played)))
                   (placed (cell)
                     (let ((new (copy-cell cell)))
                       (when backward (setf (cell-dir new) (- (cell-dir cell))))
                       (when (plusp layer) (setf (cell-copy new) (list tag layer (cell-copy cell))))
                       new))
                   (follows-p (cell) (member (ann-kind (cell-ann cell)) kinds)))
              (ref-place-points out
                                (remove-if-not (lambda (point) (or (<= a (second point) (1- b))
                                                                   (eql (second point) at-end)))
                                               (ref-points model))
                                played at rev at-end kinds
                                (lambda (from)
                                  (loop for c below channels
                                        for sources = (funcall route c)
                                        when (and (listp sources) (intersection sources from))
                                          collect c)))
              (dotimes (c channels)
                (let ((sources (funcall route c))
                      (lane (aref (ref-cells out) c))
                      (gaps (aref (ref-gaps out) c))
                      (mixed (make-hash-table))) ; boundary -> slivers placed from the source channels so far
                  (dolist (source (if (eq sources :none) '() sources))
                    (let ((mine (make-hash-table)) ; the same, from this one, last to first
                          (played-here (make-hash-table)) ; output frame -> its (PLACE . CELL)s
                          (source-lane (aref (ref-cells model) source)))
                      (flet ((place-sliver (p cell) (push cell (gethash p mine))))
                        (dolist (item (ref-play-order model source a b backward))
                          (if (consp item)
                              (when (follows-p (cdr item))
                                (place-sliver (boundary (car item)) (placed (cdr item))))
                              (let ((whole (span-whole item)))
                                (when scaling
                                  (setf (cell-stretch whole) (list scaling (span-start item))))
                                (when (follows-p whole)
                                  (let ((heard (loop for u from 0 for f across played
                                                     when (and (<= (span-start item) f) (< f (span-end item)))
                                                       collect u)))
                                    (if heard
                                        (let ((cells (ref-share-evenly (placed whole) (length heard))))
                                          ;; Unscaled, each frame is still of the loops it was, and
                                          ;; named as it was, whatever else its span plays.
                                          (unless scaling
                                            (loop for cell in cells
                                                  for old in (if backward
                                                                 (reverse (span-cells item))
                                                                 (span-cells item))
                                                  do (setf (cell-inst cell) (cell-inst old)
                                                           (cell-name cell) (cell-name old))))
                                          (loop for u in heard for cell in cells
                                                for f = (aref played u)
                                                for old = (nth (- f (span-start item))
                                                               (span-cells item))
                                                for place = (position old (aref source-lane f)
                                                                      :test #'eq)
                                                do (push (cons place cell)
                                                         (gethash (+ at u) played-here))))
                                        (place-sliver (boundary (if backward (span-end item) (span-start item)))
                                                      (placed whole)))))))))
                      ;; The copies at a frame stay in the order they have in the source,
                      ;; wherever their spans start and whichever way they play.
                      (loop for i being the hash-keys of played-here using (hash-value cells)
                            do (setf (aref lane i)
                                     (ref-add-cells (aref lane i)
                                                    (mapcar #'cdr (sort cells #'< :key #'car)))))
                      (loop for p being the hash-keys of mine using (hash-value slivers)
                            do (setf (gethash p mixed)
                                     (ref-add-cells (gethash p mixed) (reverse slivers))))))
                  (loop for p being the hash-keys of mixed using (hash-value slivers)
                        do (setf (aref gaps p) (append (aref gaps p) slivers))))))))))))

(defun ref-name-slivers (m)
  "Gives the slivers of M that have no origin yet, all of them fresh, one each. The
same sliver on several channels has one origin, or channels that play the same would
come to differ when they are mixed or swapped in part of an edit. Returns M."
  (dotimes (p (1+ (ref-frames m)) m)
    (let ((named '())) ; (SLIVER . HOW-MANY-LIKE-IT-CAME-BEFORE-ON-ITS-CHANNEL)
      (dotimes (c (ref-channels m))
        (let ((here '()))
          (dolist (cell (remove-if #'cell-origin (aref (aref (ref-gaps m) c) p)))
            (let* ((before (count-if (lambda (x) (same-audio-p x cell)) here))
                   (other (find-if (lambda (n) (and (= before (cdr n)) (same-audio-p (car n) cell))) named)))
              (setf (cell-origin cell)
                    (if other (cell-origin (car other)) (cons (gensym "SLIVER") (cell-dir cell))))
              (unless other (push (cons cell before) named))
              (push cell here))))))))

(defun ref-share-evenly (whole count)
  "COUNT cells, in playing order, that play WHOLE between them."
  (loop with width = (/ (cell-width whole) count)
        for k below count
        collect (let ((new (copy-cell whole)))
                  (if (plusp (cell-dir whole))
                      (setf (cell-cov-lo new) (+ (cell-cov-lo whole) (* k width))
                            (cell-cov-hi new) (+ (cell-cov-lo whole) (* (1+ k) width)))
                      (setf (cell-cov-lo new) (- (cell-cov-hi whole) (* (1+ k) width))
                            (cell-cov-hi new) (- (cell-cov-hi whole) (* k width))))
                  new)))

;;; Handing off slivers, once an edit is laid out

(defun ref-same-side-p (x y)
  "False if some cut put the slivers X and Y, of one origin, on different sides."
  (let ((split (mismatch (cell-side x) (cell-side y))))
    (or (null split) (>= split (min (length (cell-side x)) (length (cell-side y)))))))

(defun ref-settle-sides (m)
  "Where an edit used both sides of a cut that had a sliver in it, leaves the
sliver on the side that comes first in the output."
  (let ((kept (make-hash-table :test #'equal))) ; (CHANNEL . ORIGIN) -> slivers so far
    (ref-map-cells m (lambda (c i cells) (declare (ignore c i)) cells)
                   (lambda (c p cells) ; from the first boundary to the last
                     (declare (ignore p))
                     (loop for cell in cells
                           for key = (cons c (car (cell-origin cell)))
                           when (every (lambda (other) (ref-same-side-p cell other)) (gethash key kept))
                             collect cell and do (push cell (gethash key kept)))))))

(defun ref-chains (items)
  "Splits ITEMS, what one copy plays on one channel in playing order, into chains.
Each is (START END CELL SPAN-OR-NIL); a chain goes on only if the next starts where
the last one ended, and plays on exactly from it."
  (let ((chains '()))
    (dolist (item items (nreverse (mapcar #'reverse chains)))
      (let ((last (first (first chains))))
        (if (and last (= (second last) (first item)) (ref-touches-p (third last) (third item)))
            (push item (first chains))
            (push (list item) chains))))))

(defun ref-nearest-heard (chain position)
  "The heard item of CHAIN fewest steps from the one at POSITION, the earlier of two."
  (let ((nearest nil) (steps nil))
    (loop for item in chain for i from 0
          when (and (fourth item) (or (null steps) (< (abs (- i position)) steps)))
            do (setf nearest item steps (abs (- i position))))
    nearest))

(defun ref-hand-off (m)
  "Gives the coverage of every sliver to the nearest heard span in its chain. Of
the slivers in chains without one, only loops keep theirs."
  (let ((new (ref-map-cells m (lambda (c i cells) (declare (ignore c i)) cells)
                            (constantly '()))))
    (dotimes (c (ref-channels m) new)
      (let ((items (loop for item in (ref-play-order m c 0 (ref-frames m) nil)
                         collect (if (consp item)
                                     (list (car item) (car item) (cdr item) nil)
                                     (list (span-start item) (span-end item) (span-whole item) item))))
            (kept '()))
        (dolist (one (remove-duplicates (mapcar #'third (remove-if #'fourth items))
                                        :test #'same-copy-p :from-end t))
          (dolist (chain (ref-chains (remove-if-not (lambda (item) (same-copy-p one (third item))) items)))
            (let ((given (make-hash-table :test #'eq))) ; heard item -> all that it plays now
              (loop for item in chain for i from 0
                    for heard = (or (and (fourth item) item) (ref-nearest-heard chain i))
                    if heard do (push (third item) (gethash heard given))
                    else do (push item kept))
              (loop for heard being the hash-keys of given using (hash-value cells)
                    when (rest cells)
                      do (ref-give-coverage new c (fourth heard) (reverse cells))))))
        (dolist (item items) ; in playing order
          (when (and (member item kept :test #'eq) (eq :loop (ann-kind (cell-ann (third item)))))
            (let ((gaps (aref (ref-gaps new) c)))
              (setf (aref gaps (first item)) (append (aref gaps (first item)) (list (third item)))))))))))

(defun ref-give-coverage (m channel span cells)
  "Lets the frames of SPAN play all of CELLS, in playing order, between them."
  (let ((shared (ref-share-evenly (span-whole (make-span 0 0 cells)) (length (span-cells span))))
        (lane (aref (ref-cells m) channel)))
    (loop for cell in shared for old in (span-cells span)
          for i from (span-start span)
          ;; Each frame is still of the loop it was, but a loop is named after its first part.
          do (setf (cell-name cell) (cell-name (if (= i (span-start span)) (first cells) old))
                   (cell-stretch cell) (cell-stretch old)
                   (aref lane i) (substitute cell old (aref lane i) :test #'eq)))))

;;; Channels

(defun ref-separate-channels (m kinds &key spread)
  "Gives runs and slivers of KINDS that aren't on the lowest channel their copy
reaches a copy of their own, so that they can share a channel. With SPREAD, puts
every one on all channels: at each frame, those of the lowest channel first, and of
one channel's, those split off less often before now first. The same sliver on several
channels is one sliver; of several alike at one boundary, the first on one channel is
the first on another."
  (let ((new-copy (make-hash-table :test #'eq))
        (tag (gensym "CHANNEL"))
        (groups '())) ; (LOWEST-CHANNEL . CELLS), for each run and each sliver
    (dolist (kind kinds)
      (dolist (run (ref-runs m kind))
        (push (cons (if (fourth run) (reduce #'min (fourth run)) 0) (fifth run)) groups)))
    (dotimes (p (1+ (ref-frames m)))
      (let ((here '()))
        (dotimes (c (ref-channels m))
          (let ((open here)) ; those that no sliver of this channel is in yet, first to last
            (dolist (cell (aref (aref (ref-gaps m) c) p))
              (when (member (ann-kind (cell-ann cell)) kinds)
                (let ((group (find-if (lambda (g) (same-audio-p cell (second g))) open)))
                  (cond (group (push cell (cddr group))
                               (setf open (remove group open :test #'eq)))
                        (t (setf here (append here (list (list c cell)))))))))))
        (setf groups (append here groups))))
    (dolist (group groups)
      (let ((base (loop for other in groups
                        when (same-copy-p (second group) (second other)) minimize (first other))))
        (dolist (cell (rest group))
          (setf (gethash cell new-copy)
                (if (= (first group) base) (cell-copy cell) (list tag (first group) (cell-copy cell)))))))
    (labels ((spreads-p (cell) (and spread (member (ann-kind (cell-ann cell)) kinds)))
             (renamed (cells)
               (loop for cell in cells
                     collect (let ((new (copy-cell cell)))
                               (setf (cell-copy new) (gethash cell new-copy (cell-copy cell)))
                               new)))
             (by-standing (cells) (stable-sort (copy-list cells) #'< :key #'cell-copy-depth))
             (separated (lanes c i order)
               (append (renamed (remove-if #'spreads-p (aref (aref lanes c) i)))
                       (let ((all '()))
                         (dotimes (from (ref-channels m) all)
                           (let ((more (remove-if-not #'spreads-p (aref (aref lanes from) i))))
                             (setf all (ref-add-cells all (renamed (funcall order more))))))))))
      (ref-map-cells m
                     (lambda (c i cells)
                       (declare (ignore cells))
                       (separated (ref-cells m) c i #'by-standing))
                     (lambda (c p cells) ; slivers stay in the order they play
                       (declare (ignore cells))
                       (separated (ref-gaps m) c p #'identity))))))

(defun ref-spread (m)
  "Labels, loops and marks are the whole sound's, so they reach every channel. That
happens when channels are merged, also in the middle of an edit."
  (let ((new (ref-separate-channels m '(:label :loop) :spread t)))
    (setf (ref-points new)
          (loop for (ann pos channels) in (ref-points m)
                collect (list ann pos (if (eq (ann-kind ann) :region) channels (ref-all-channels m)))))
    new))

;;; Edits, and the loops they lose

(defun ref-tag-loops (m)
  "Marks every loop cell with the loop occurrence it belongs to, so a lost loop
can be recognised after an edit, and gives every sliver an identity. Returns
(VALUES MODEL OCCURRENCES)."
  (let ((occurrences '())
        (owner (make-hash-table :test #'eq)))
    (dolist (run (ref-runs m :loop))
      (when (ref-whole-loop-p run)
        (let ((occ (list (second run) (third run) (cell-name (first (fifth run))))))
          (push occ occurrences)
          (dolist (cell (fifth run)) (setf (gethash cell owner) occ)))))
    (values (ref-name-slivers
             (ref-map-cells m
                            (lambda (c i cells)
                              (declare (ignore c i))
                              (mapcar (lambda (cell)
                                        (let ((occ (gethash cell owner)))
                                          (if occ
                                              (let ((new (copy-cell cell)))
                                                (setf (cell-inst new) (list occ))
                                                new)
                                              cell)))
                                      cells))
                            (lambda (c p cells)
                              (declare (ignore c p))
                              (mapcar #'copy-cell cells))))
            (nreverse occurrences))))

(defun ref-copy-depth (run)
  "How many times RUN was made a separate copy."
  (cell-copy-depth (first (fifth run))))

(defun ref-settle (m occurrences by-name)
  "Returns M ready for the next edit, and the OCCURRENCES of which no whole loop
is left. BY-NAME, a loop that several SOURCES have is one loop."
  (let ((new-name (make-hash-table :test #'eq))
        (used '())
        (alive '()))
    ;; The first whole one keeps the name. Of several at one place, that's the original,
    ;; not a copy mixed in with it; of equally deep copies, the lower channel's; and of
    ;; several on that channel, the first in the order of the copies at a frame.
    (dolist (run (stable-sort (stable-sort (ref-runs m :loop) #'< :key #'ref-copy-depth)
                              #'< :key #'second))
      (when (ref-whole-loop-p run)
        (let ((name (cell-name (first (fifth run)))))
          (when (member name used) (setf name (gensym "LOOP")))
          (push name used)
          (dolist (cell (fifth run))
            (setf (gethash cell new-name) name)
            (dolist (occ (cell-inst cell)) (pushnew occ alive :test #'eq))))))
    (flet ((settled (c i cells)
             (declare (ignore c i))
             (loop for cell in cells
                   collect (let ((new (copy-cell cell)))
                             (setf (cell-inst new) nil (cell-origin new) nil (cell-side new) nil
                                   (cell-stretch new) nil
                                   (cell-name new) (gethash cell new-name (cell-name cell)))
                             new))))
      (values (ref-map-cells m #'settled #'settled)
              (if by-name
                  (remove-duplicates
                   (remove-if (lambda (occ) (member (third occ) alive :key #'third)) occurrences)
                   :key #'third :from-end t)
                  (remove-if (lambda (occ) (member occ alive :test #'eq)) occurrences))))))

(defun ref-edit (sources builder &key by-name)
  "One top-level edit. BUILDER gets the tagged SOURCES and returns the new model.
Returns (VALUES MODEL LOST-LOOPS). A region operation, whatever its function
does, is one edit in which loops count BY-NAME."
  (let ((occurrences '()) (tagged '()))
    (dolist (m sources)
      (multiple-value-bind (new occs) (ref-tag-loops m)
        (push new tagged)
        (setf occurrences (append occurrences occs))))
    (multiple-value-bind (m lost)
        (ref-settle (ref-hand-off (ref-settle-sides (apply builder (nreverse tagged))))
                    occurrences by-name)
      (values (ref-spread m) (loop for (start end) in lost collect (list start end))))))

(defun ref-stopped-at (m)
  "What M, made by a step inside an edit, is as a version of its own."
  (ref-spread (values (ref-settle (ref-hand-off (ref-settle-sides m)) '() t))))

(defun ref-slice (m a b)
  (ref-arrange (- b a) (ref-channels m) (list (list :model m :a a :b b))))

(defun ref-reverse (m)
  (ref-arrange (ref-frames m) (ref-channels m) (list (list :model m :rev t))))

(defun ref-scale (m out-frames &key rev)
  (ref-arrange out-frames (ref-channels m) (list (list :model m :out-frames out-frames :rev rev))))

(defun ref-concat (&rest models)
  (let ((at 0) (parts '()))
    (dolist (m models)
      (push (list :model m :at at) parts)
      (incf at (ref-frames m)))
    (ref-arrange at (ref-channels (first models)) (nreverse parts))))

(defun ref-stack (offsets-and-models)
  "A mix: each (OFFSET . MODEL) is a layer."
  (ref-arrange (loop for (at . m) in offsets-and-models maximize (+ at (ref-frames m)))
               (ref-channels (cdr (first offsets-and-models)))
               (loop for (at . m) in offsets-and-models
                     for layer from 0
                     collect (list :model m :at at :layer layer))))

(defun ref-replace (m a b middle)
  (ref-concat (ref-slice m 0 a) middle (ref-slice m b (ref-frames m))))

(defun ref-replace-on-channels (m a b middle channels)
  "Like REF-REPLACE for a MIDDLE of equal length that only reaches CHANNELS.
Marks, labels and loops have no channels, so they follow MIDDLE."
  (ref-arrange (ref-frames m) (ref-channels m)
               (list (list :model m :a 0 :b a)
                     (list :model middle :at a :route (lambda (c) (if (member c channels) (list c) :none)))
                     (list :model middle :at a :kinds '(:label :loop :mark)
                           :route (lambda (c) (if (member c channels) :none (list c))))
                     (list :model m :a a :b b :at a :kinds '(:region)
                           :route (lambda (c) (if (member c channels) :none (list c))))
                     (list :model m :a b :at b))))

(defun ref-merge (models)
  "MODELS side by side, the channels of each after those of the one before."
  (let ((parts '()) (total 0))
    (dolist (m models)
      (let ((first total) (count (ref-channels m)))
        (push (list :model m :route (lambda (c) (if (< -1 (- c first) count) (list (- c first)) :none)))
              parts)
        (incf total count)))
    (ref-spread (ref-arrange (ref-frames (first models)) total (nreverse parts)))))

;;; Comparable views of both sides

(defun sort-rows (rows)
  (sort (copy-list rows) #'string< :key #'prin1-to-string))

(defun ref-view (m kind)
  (sort-rows
   (append (loop for run in (ref-runs m kind)
                 for (ann start end channels) = run
                 when (or (not (eq kind :loop)) (ref-whole-loop-p run))
                 collect (ecase kind
                           (:region (list (ann-name ann) start end channels (ann-text ann)))
                           (:label (list (ann-name ann) start end (ann-text ann)))
                           (:loop (list start end))))
           (loop for (ann pos channels) in (ref-points m)
                 when (eq kind (ann-kind ann))
                   collect (ecase kind
                             (:region (list (ann-name ann) pos pos
                                            (if (= (length channels) (ref-channels m)) nil channels)
                                            (ann-text ann)))
                             (:label (list (ann-name ann) pos pos (ann-text ann)))
                             (:mark (list (ann-name ann) pos (ann-text ann))))))))

(defun sound-view (s kind)
  (sort-rows
   (ecase kind
     (:region (mapcar (lambda (r) (list (region-name r) (region-start r) (region-end r)
                                        (region-channels r) (region-text r)))
                      (sound-regions s)))
     (:label (mapcar (lambda (l) (list (label-name l) (label-start l) (label-end l) (label-text l)))
                     (sound-labels s)))
     (:mark (mapcar (lambda (m) (list (mark-name m) (mark-position m) (mark-text m)))
                    (sound-marks s)))
     (:loop (mapcar (lambda (lp) (list (getf lp :start) (getf lp :end)))
                    (getf (sound-metadata s) :loops))))))

(defun region-spans (s &optional name)
  "((NAME START END) ...) for the regions of S in order, or only those called NAME."
  (loop for r in (sound-regions s)
        when (or (null name) (equal name (region-name r)))
          collect (list (region-name r) (region-start r) (region-end r))))

(defun label-spans (s)
  (mapcar (lambda (l) (list (label-name l) (label-start l) (label-end l))) (sound-labels s)))

(defun loop-spans (s)
  (mapcar (lambda (lp) (list (getf lp :start) (getf lp :end))) (getf (sound-metadata s) :loops)))

(defun call-collecting-warnings (thunk)
  "Returns (VALUES RESULT MESSAGES)."
  (let ((messages '()))
    (let ((result (handler-bind ((warning (lambda (w)
                                            (push (princ-to-string w) messages)
                                            (muffle-warning w))))
                    (funcall thunk))))
      (values result (nreverse messages)))))

(defmacro collecting-warnings (&body body)
  `(call-collecting-warnings (lambda () ,@body)))

(defmacro muffling (&body body)
  `(handler-bind ((warning #'muffle-warning)) ,@body))

(defun loop-warning (start end)
  (format nil "Loop [~D, ~D) did not survive edit and was dropped." start end))

;;; Random chains

(defun code-samples (n rng &optional (bits 16))
  "N random sample values that are exact BITS-bit codes."
  (let ((v (make-array n :element-type 'double-float))
        (full (ash 1 (1- bits))))
    (dotimes (i n v)
      (setf (aref v i) (/ (float (- (random full rng) (floor full 2)) 1.0d0) full)))))

(defun random-annotated-pair (n channels rng bits)
  "A sound with loops, regions, labels and marks, exact at BITS, and its model."
  (let* ((s (dither-tpdf
             (make-sound-from-arrays (loop repeat channels collect (code-samples n rng bits))
                                     :sample-rate 1000 :format :f64
                                     :metadata '(:loops ((:mode :forward :start 20 :end 50 :count 0)
                                                         (:mode :forward :start 55 :end 70 :count 2))))
             :bits bits))
         (m (ref-add (ref-add (ref-new n channels) :loop :l1 20 50) :loop :l2 55 70)))
    (flet ((region (name a b &key text channels)
             (setf s (add-region s name (engine:samples a) (engine:samples b) :text text :channels channels)
                   m (ref-add m :region name a b :text text :channels channels)))
           (label (name a b text)
             (setf s (add-label s name (engine:samples a) :end (engine:samples b) :text text)
                   m (ref-add m :label name a b :text text)))
           (mark (name a text)
             (setf s (add-mark s name (engine:samples a) :text text)
                   m (ref-add m :mark name a a :text text))))
      (region :outer 0 n :text "all")
      (region :inner 15 45)
      (region :point 33 33 :text "dot")
      (when (> channels 1)
        (region :right 25 65 :channels '(1) :text "r"))
      (label :l0 10 60 "lbl")
      (label :here 40 40 "point")
      (mark :m0 25 "hit")
      (mark :end n nil))
    (values s m)))

(defun fr (n) (engine:samples n))
(defun span (a b) (list (engine:samples a) (engine:samples b)))

(defun random-step (s m older rng)
  "Applies one random edit to sound S and model M. OLDER is a list of earlier
(SOUND . MODEL) versions. Returns (VALUES SOUND MODEL LOST WARNINGS KEPT-P NAME),
or NIL when the chosen edit doesn't fit."
  (let* ((n (sound-frames s))
         (channels (sound-channels s))
         (small (and (< n 260) (< (length (sound-regions s)) 30)))
         (a (random (floor n 2) rng))
         (b (+ a 6 (random (- n a 6) rng)))
         (old (nth (random (length older) rng) older))
         (oa (random (floor (sound-frames (car old)) 2) rng))
         (ob (+ oa 4 (random (- (sound-frames (car old)) oa 4) rng))))
    (macrolet ((edit (name kept sources sound-form model-form &optional by-name)
                 ;; MODEL-FORM sees the tagged SOURCES under their own names.
                 `(multiple-value-bind (new-s warnings) (collecting-warnings ,sound-form)
                    (multiple-value-bind (new-m lost)
                        (ref-edit (list ,@sources) (lambda ,sources ,model-form) :by-name ,by-name)
                      (return-from random-step
                        (values new-s new-m lost warnings ,kept ,name)))))
               (region-edit (name kept region-fn middle)
                 `(edit ,name ,kept (m)
                        (apply-to-region s (span a b) ,region-fn :crossfade 0)
                        (let ((sub (ref-slice m a b)))
                          (declare (ignorable sub))
                          (ref-replace m a b ,middle))
                        t)))
      (case (random 47 rng)
        ;; Time-scaled spans (S1b)
        ((43 44)
         (let* ((factors '(1/2 2/3 3/4 5/4 3/2 2))
                (f (nth (random (length factors) rng) factors))
                (out-n (max 1 (round (* n f))))
                (rev (zerop (random 4 rng))))
           (when (or small (<= out-n n))
             (edit (if rev :scale-reversed :scale) nil (m)
                   (test-scale-sound s out-n :reversed-p rev)
                   (ref-scale m out-n :rev rev)))))
        ((45 46)
         (let* ((sub-n (- b a))
                (factors '(1/2 2/3 3/2 2))
                (f (nth (random (length factors) rng) factors))
                (out-sub (max 1 (round (* sub-n f)))))
           (when (or small (<= out-sub sub-n))
             (region-edit :scale-region nil
                          (lambda (x) (test-scale-sound x out-sub))
                          (ref-scale sub out-sub)))))
        ;; A part cut off by one step and put back by a later one
        ((38 39) (let ((pm (ref-edit (list m) (lambda (x) (ref-slice x a b))))
                       (cm (ref-edit (list m) (lambda (x) (ref-concat (ref-slice x 0 a) (ref-slice x b n)))))
                       (piece (muffling (trim s (fr a) (fr b))))
                       (rest (muffling (cut s (fr a) (fr b)))))
                   (edit :put-back t (cm pm) (insert rest piece (fr a))
                         (ref-concat (ref-slice cm 0 a) pm (ref-slice cm a (- n (- b a)))))))
        (40 (region-edit :put-back-in-region t
                         (lambda (x) (insert (cut x (fr 2) (fr 5)) (trim x (fr 2) (fr 5)) (fr 2)))
                         sub))
        ((41 42)
         (when (= channels (sound-channels (car old)))
           (let ((om (cdr old)) (oa oa) (ob ob))
             (when (and (<= b (sound-frames (car old))) (plusp (random 3 rng)))
               (setf oa a ob b))
             (edit :older-in-region t (m om)
                   (apply-to-region s (span a b)
                                    (lambda (x) (declare (ignore x)) (trim (car old) (fr oa) (fr ob)))
                                    :crossfade 0)
                   (ref-replace m a b (ref-slice om oa ob))
                   t))))
        (0 (edit :trim t (m) (trim s (fr a) (fr b)) (ref-slice m a b)))
        ((1 2) (let ((b (min b (+ a 1 (random 60 rng)))))
                 (edit :cut t (m) (cut s (fr a) (fr b))
                       (ref-concat (ref-slice m 0 a) (ref-slice m b n)))))
        (3 (edit :reverse t (m) (reverse-sound s) (ref-reverse m)))
        (4 (when small
             (let ((copy (gain s -3.0d0)))
               (edit :join-processed nil (m) (join-sounds (list s copy)) (ref-concat m m)))))
        (5 (when small (edit :repeat t (m) (repeat s 2) (ref-concat m m))))
        (6 (region-edit :gain-region nil (lambda (x) (gain x -6.0d0)) sub))
        (7 (region-edit :reverse-region t #'reverse-sound (ref-reverse sub)))
        (8 (region-edit :annotate-region t
                        (lambda (x)
                          (add-label (add-mark (add-region x :new (fr 1) (fr 4)) :nm (fr 2))
                                     :nl (fr 0) :end (fr 5) :text "n"))
                        (ref-add (ref-add (ref-add sub :region :new 1 4) :mark :nm 2 2)
                                 :label :nl 0 5 :text "n")))
        (9 (region-edit :remove-in-region t (lambda (x) (remove-mark (remove-region x :inner) :m0))
                        (ref-remove-name (ref-remove-name sub :region :inner) :mark :m0)))
        (10 (region-edit :nested-region nil
                         (lambda (x) (reverse-sound (gain x -3.0d0 :region (span 2 5) :crossfade 0)
                                                    :region (span 1 5) :crossfade 0))
                         (ref-replace sub 1 5 (ref-reverse (ref-slice sub 1 5)))))
        (11 (when small
              (region-edit :repeat-in-region t (lambda (x) (repeat x 2)) (ref-concat sub sub))))
        (12 (when small
              (region-edit :overlay-in-region nil (lambda (x) (overlay x x :at (fr 3) :gain 0.5d0))
                           (ref-stack (list (cons 0 sub) (cons 3 sub))))))
        ((13 14) (when small
                   (let ((at (random n rng)))
                     (edit :overlay-self nil (m) (overlay s s :at (fr at) :gain 0.5d0)
                           (ref-stack (list (cons 0 m) (cons at m)))))))
        (15 (when small
              (let ((copy (gain s -3.0d0)))
                (edit :mix-self nil (m) (mix (list s copy)) (ref-stack (list (cons 0 m) (cons 0 m)))))))
        (16 (when (< n 150)
              (let ((delay (1+ (random n rng))))
                (edit :iterate nil (m) (iterate s 3 :delay (fr delay) :gain-decay 0.5d0)
                      (ref-stack (list (cons 0 m) (cons delay m) (cons (* 2 delay) m)))))))
        (17 (when small
              (edit :splice-crossfade nil (m) (splice s s :crossfade (fr 5))
                    (ref-stack (list (cons 0 m) (cons (- n 5) m))))))
        ;; Older versions of the same sound, put back in different ways
        ((18 19) (when (and small (= channels (sound-channels (car old))))
                   (let* ((piece (muffling (trim (car old) (fr oa) (fr ob))))
                          (pm (ref-edit (list (cdr old)) (lambda (x) (ref-slice x oa ob)))))
                     (edit :insert-older t (m pm) (insert s piece (fr a))
                           (ref-concat (ref-slice m 0 a) pm (ref-slice m a n))))))
        (20 (when (and small (= channels (sound-channels (car old))))
              (let* ((piece (muffling (trim (car old) (fr oa) (fr ob))))
                     (pm (ref-edit (list (cdr old)) (lambda (x) (ref-slice x oa ob)))))
                (edit :join-older t (m pm) (join-sounds (list s piece)) (ref-concat m pm)))))
        (21 (when (= channels (sound-channels (car old)))
              (let* ((piece (muffling (trim (car old) (fr oa) (fr ob))))
                     (pm (ref-edit (list (cdr old)) (lambda (x) (ref-slice x oa ob))))
                     (end (+ a (- ob oa))))
                (edit :paste-older t (m pm) (paste s piece (fr a))
                      (if (< end n)
                          (ref-concat (ref-slice m 0 a) pm (ref-slice m end n))
                          (ref-concat (ref-slice m 0 a) pm))))))
        (22 (when (> channels 1)
              (edit :swap-channels t (m) (remix s '((0 1) (1 0)))
                    (ref-arrange n 2 (list (list :model m :route (lambda (c) (list (- 1 c)))))))))
        (23 (when (> channels 1)
              (edit :split-and-merge t (m) (merge-channels (split-channels s)) (ref-concat m))))
        (24 (when (> channels 1)
              (edit :reverse-one-channel t (m)
                    (apply-to-region s (make-selection a b :channels '(0)) #'reverse-sound :crossfade 0)
                    (ref-replace-on-channels m a b (ref-reverse (ref-slice m a b)) '(0)))))
        (25 (when (> channels 1)
              (edit :gain-one-channel nil (m)
                    (gain s -2.0d0 :region (make-selection a b :channels '(1)) :crossfade 0)
                    (ref-concat m))))
        (26 (let ((c (random n rng)) (xf (random 2 rng)))
              (when (and small (/= b c) (or (zerop xf) (< 12 (abs (- b c)))) (> (- b a) 6))
                (let ((back (if (< c b)
                                (list :model m :a c :b b :rev t)
                                (list :model m :a b :b c))))
                  (edit (if (zerop xf) :zigzag :zigzag-crossfade) (zerop xf) (m)
                        (zigzag s (list (fr a) (fr b) (fr c)) :crossfade (fr (* 5 xf)))
                        (progn
                          (setf (getf back :model) m)
                          (ref-arrange (- (+ (- b a) (abs (- b c))) (* 5 xf)) channels
                                       (list (list :model m :a a :b b)
                                             (list* :at (- b a (* 5 xf)) :layer xf back)))))))))
        ;; A version of the sound itself that moved nothing
        ((34 35) (when small
                   (let ((copy (if (zerop (random 2 rng)) (gain s -3.0d0) (snapshot s :same)))
                         (cm m))
                     (edit :insert-unmoved nil (m cm) (insert s copy (fr a))
                           (ref-concat (ref-slice m 0 a) cm (ref-slice m a n))))))
        ;; Channels added together, in part of the sound
        (36 (when (> channels 1)
              (region-edit :blend-in-region nil
                           (lambda (x) (remix x '((0.8d0 0.2d0) (0.2d0 0.8d0))))
                           (ref-arrange (- b a) 2
                                        (list (list :model (ref-separate-channels sub '(:region))
                                                    :route (constantly '(0 1))))))))
        (37 (edit :crossfaded-region nil (m)
                  (reverse-sound s :region (span a b) :crossfade (fr 3))
                  (ref-replace m a b (ref-reverse (ref-slice m a b)))))
        ;; Channels edited apart, so annotations differ between them
        ((30 31 32)
         (when (> channels 1)
           (let ((parts (split-channels s)) (c (min b (+ a 1 (random 40 rng)))))
             (if (zerop (random 2 rng))
                 (edit :merge-reversed-part t (m)
                       (merge-channels (list (first parts) (reverse-sound (second parts))))
                       (ref-arrange n 2 (list (list :model m :route (lambda (c) (if (= c 0) '(0) :none)))
                                              (list :model m :rev t :route (lambda (c) (if (= c 1) '(1) :none))))))
                 (let* ((pad (- c a)) tm
                        (cut-part (muffling (cut (second parts) (fr a) (fr c))))
                        (cm (ref-edit (list m)
                                      (lambda (x)
                                        (ref-arrange (- n pad) 1
                                                     (list (list :model x :b a :route (constantly '(1)))
                                                           (list :model x :a c :at a :route (constantly '(1)))))))))
                   (setf tm (ref-edit (list m) (lambda (x)
                                                 (ref-arrange (- n pad) 1
                                                              (list (list :model x :b (- n pad)
                                                                          :route (constantly '(0))))))))
                   (edit :merge-cut-part t (tm cm)
                         (merge-channels (list (muffling (trim (first parts) (fr 0) (fr (- n pad)))) cut-part))
                         (ref-arrange (- n pad) 2
                                      (list (list :model tm :route (lambda (c) (if (= c 0) '(0) :none)))
                                            (list :model cm :route (lambda (c) (if (= c 1) '(0) :none)))))))))))
        (33 (when (> channels 1)
              (edit :to-mono nil (m) (to-mono s)
                    (ref-arrange n 1 (list (list :model (ref-separate-channels m '(:region))
                                                 :route (constantly '(0 1))))))))
        ;; A new sound with annotations of its own
        ((28 29)
         (when (and small (= channels 1))
           (let* ((other (add-mark (add-region (make-sound-from-arrays (code-samples 12 rng 8)
                                                                       :sample-rate 1000 :format :f64)
                                               :fresh (fr 2) (fr 8))
                                   :fm (fr 5)))
                  (om (ref-add (ref-add (ref-new 12) :region :fresh 2 8) :mark :fm 5 5)))
             (if (zerop (random 2 rng))
                 (edit :insert-fresh nil (m om) (insert s other (fr a))
                       (ref-concat (ref-slice m 0 a) om (ref-slice m a n)))
                 (edit :paste-fresh nil (m om) (paste s other (fr a) :crossfade 0)
                       (if (< (+ a 12) n)
                           (ref-concat (ref-slice m 0 a) om (ref-slice m (+ a 12) n))
                           (ref-concat (ref-slice m 0 a) om)))))))
        (27 (edit :truncate t (m) (loop-sound s (fr (+ n 7)))
                  (ref-concat m (ref-slice m 0 7))))))))

(defun exact-at-p (s bits)
  "True if every sample of S is a whole BITS-bit code."
  (let ((full (float (ash 1 (1- bits)) 1.0d0)))
    (every (lambda (ch) (every (lambda (x) (= (* x full) (fround (* x full)))) ch))
           (sound-samples s))))

(defun run-reference-chains (trials seed)
  "Runs TRIALS random chains. Returns (VALUES MISMATCHES STATISTICS)."
  (let ((rng (sb-ext:seed-random-state seed))
        (mismatches '())
        (stats (make-hash-table)))
    (flet ((note (key) (incf (gethash key stats 0))))
      (dotimes (trial trials)
        (let ((bits (if (zerop (random 2 rng)) 16 8))
              (names '())
              (kept t))
          (multiple-value-bind (s m)
              (random-annotated-pair (+ 80 (random 60 rng)) (1+ (random 2 rng)) rng bits)
            (let ((older (list (cons s m))))
              (dotimes (step (+ 3 (random 5 rng)))
                (when (> (sound-frames s) 20)
                  (multiple-value-bind (new-s new-m lost warnings step-kept name)
                      (random-step s m older rng)
                    (when new-s
                      (note name)
                      (push name names)
                      (setf s new-s m new-m kept (and kept step-kept))
                      (push (cons s m) older)
                      (flet ((check (what expected got)
                               (unless (equal expected got)
                                 (push (list :trial trial :chain (reverse names) what
                                             :expected expected :got got)
                                       mismatches))))
                        (when lost (note :lost-loops))
                        (check :warnings
                               (sort-rows (mapcar (lambda (l) (apply #'loop-warning l)) lost))
                               (sort-rows warnings))
                        (dolist (kind '(:region :label :mark :loop))
                          (check kind (ref-view m kind) (sound-view s kind)))
                        ;; Exactness: kept whenever only value-preserving edits ran, and
                        ;; never claimed for samples that aren't whole codes.
                        (let ((claimed (nami-sound::sound-exact-pcm-bits s)))
                          (when kept (check :exactness bits claimed))
                          (when claimed (check :codes t (exact-at-p s claimed))))))))))
            (when (ref-view m :loop) (note :chains-ending-with-a-loop))
            (when (ref-runs m :region)
              (when (loop for (ann1 s1 e1) in (ref-runs m :region)
                            thereis (loop for (ann2 s2 e2) in (ref-runs m :region)
                                            thereis (and (eq ann1 ann2) (not (and (= s1 s2) (= e1 e2)))
                                                         (< s1 e2) (< s2 e1))))
                (note :chains-ending-with-overlapping-copies)))))))
    (values (nreverse mismatches) stats)))

(define-test reference-model-property-tests
  :parent nami-sound/tests
  ;; Regions, labels, marks, loops, loop warnings and exactness after random
  ;; chains of real edits match the sample-level model exactly, with no tolerance.
  (multiple-value-bind (mismatches stats) (run-reference-chains 400 20261223)
    (is equal '() (subseq mismatches 0 (min 3 (length mismatches))))
    ;; The chains must keep covering what earlier reviews found untested.
    (true (> (gethash :chains-ending-with-overlapping-copies stats 0) 50))
    (true (> (gethash :chains-ending-with-a-loop stats 0) 50))
    (true (> (gethash :lost-loops stats 0) 50))
    (true (> (gethash :insert-older stats 0) 50))
    (true (> (gethash :overlay-self stats 0) 50))
    (true (> (gethash :insert-unmoved stats 0) 20))
    (true (> (gethash :put-back stats 0) 20))
    (true (> (gethash :older-in-region stats 0) 20))
    (true (> (gethash :blend-in-region stats 0) 10))
    (true (> (gethash :zigzag-crossfade stats 0) 5))
    (true (> (gethash :reverse-one-channel stats 0) 10))
    (true (> (gethash :scale stats 0) 20))
    (true (> (gethash :scale-reversed stats 0) 5))
    (true (> (gethash :scale-region stats 0) 20))))

(defun random-scale-heavy-step (s m rng)
  "One random step heavily biased toward scale, region-scale, cut, trim,
reverse and rejoin."
  (let* ((n (sound-frames s))
         (small (< n 240))
         (a (random (max 1 (floor n 2)) rng))
         (b (+ a 3 (random (max 1 (- n a 3)) rng))))
    (macrolet ((edit (name sources sound-form model-form &optional by-name)
                 `(multiple-value-bind (new-s warnings) (collecting-warnings ,sound-form)
                    (multiple-value-bind (new-m lost)
                        (ref-edit (list ,@sources) (lambda ,sources ,model-form) :by-name ,by-name)
                      (return-from random-scale-heavy-step
                        (values new-s new-m lost warnings ,name))))))
      (case (random 10 rng)
        ((0 1 2)
         (let* ((factors '(1/32 1/16 1/8 1/4 1/3 1/2 2/3 3/4 5/4 3/2 2))
                (f (nth (random (length factors) rng) factors))
                (out-n (if (zerop (random 5 rng))
                           (+ 1 (random 3 rng))
                           (max 1 (round (* n f)))))
                (rev (zerop (random 3 rng))))
           (when (or small (<= out-n n))
             (edit (if rev :scale-reversed :scale) (m)
                   (test-scale-sound s out-n :reversed-p rev)
                   (ref-scale m out-n :rev rev)))))
        ((3 4 5)
         (when (> n 4)
           (let* ((sub-n (- b a))
                  (factors '(1/4 1/3 1/2 2/3 3/2 2))
                  (f (nth (random (length factors) rng) factors))
                  (out-sub (max 1 (round (* sub-n f)))))
             (when (or small (<= out-sub sub-n))
               (edit :scale-region (m)
                     (apply-to-region s (span a b) (lambda (x) (test-scale-sound x out-sub)) :crossfade 0)
                     (ref-replace m a b (ref-scale (ref-slice m a b) out-sub))
                     t)))))
        (6 (when (> n 4)
             (edit :cut (m) (cut s (fr a) (fr b))
                   (ref-concat (ref-slice m 0 a) (ref-slice m b n)))))
        (7 (when (> n 4)
             (let* ((pm (ref-edit (list m) (lambda (x) (ref-slice x a b))))
                    (cm (ref-edit (list m) (lambda (x) (ref-concat (ref-slice x 0 a) (ref-slice x b n)))))
                    (piece (muffling (trim s (fr a) (fr b))))
                    (rest (muffling (cut s (fr a) (fr b)))))
               (edit :put-back (cm pm) (insert rest piece (fr a))
                     (ref-concat (ref-slice cm 0 a) pm (ref-slice cm a (- n (- b a))))))))
        (8 (edit :reverse (m) (reverse-sound s) (ref-reverse m)))
        (9 (when (> n 5)
             (let* ((cut-pt (+ 2 (random (max 1 (- n 4)) rng)))
                    (lm (ref-edit (list m) (lambda (x) (ref-slice x 0 cut-pt))))
                    (rm (ref-edit (list m) (lambda (x) (ref-slice x cut-pt n))))
                    (l-out (max 1 (round (* cut-pt (if (zerop (random 2 rng)) 1/2 3/2)))))
                    (r-out (max 1 (round (* (- n cut-pt) (if (zerop (random 2 rng)) 1/2 3/2)))))
                    (ls (muffling (test-scale-sound (muffling (trim s (fr 0) (fr cut-pt))) l-out)))
                    (rs (muffling (test-scale-sound (muffling (trim s (fr cut-pt) (fr n))) r-out)))
                    (lm2 (ref-edit (list lm) (lambda (x) (ref-scale x l-out))))
                    (rm2 (ref-edit (list rm) (lambda (x) (ref-scale x r-out)))))
               (when (or small (<= (+ l-out r-out) n))
                 (edit :split-scale-rejoin (lm2 rm2)
                       (join-sounds (list ls rs))
                       (ref-concat lm2 rm2))))))))))

(defun run-scale-heavy-chains (trials seed)
  "Runs TRIALS scale-heavy random chains (including 1 to 3 frame scales).
Returns (VALUES MISMATCHES COUNT)."
  (let ((rng (sb-ext:seed-random-state seed))
        (mismatches '())
        (steps 0))
    (dotimes (trial trials)
      (multiple-value-bind (s m)
          (random-annotated-pair (+ 80 (random 60 rng)) (1+ (random 2 rng)) rng 16)
        (let ((names '()))
          (dotimes (step (+ 4 (random 6 rng)))
            (when (>= (sound-frames s) 1)
              (multiple-value-bind (new-s new-m lost warnings name)
                  (random-scale-heavy-step s m rng)
                (when new-s
                  (incf steps)
                  (push name names)
                  (setf s new-s m new-m)
                  (flet ((check (what expected got)
                           (unless (equal expected got)
                             (push (list :seed seed :trial trial :chain (reverse names) what
                                         :expected expected :got got)
                                   mismatches))))
                    (check :warnings
                           (sort-rows (mapcar (lambda (l) (apply #'loop-warning l)) lost))
                           (sort-rows warnings))
                    (dolist (kind '(:region :label :mark :loop))
                      (check kind (ref-view m kind) (sound-view s kind)))))))))))
    (values (nreverse mismatches) steps)))

;;; Chains of small pieces
;;;
;;; Sounds of 3 to 24 frames, where pieces round to nothing all the time. Every
;;; step works on any version made so far, so pieces that were trimmed, scaled and
;;; reversed separately, and pieces of older versions, are joined in any order.
;;; A version is written as the edits that make it from the sound S, for example
;;; (:JOIN (:SCALE (:TRIM S 0 2) 1) (:TRIM S 2 4)), so a mismatch reads as a recipe.

(defstruct (version (:constructor make-version (recipe sound model &optional inside)))
  recipe sound model
  inside) ; other versions its edit made, or that undo gets back to: (WHAT SOUND MODEL)s

(defun random-small-pair (n channels rng)
  "A sound of N frames with one or two loops, regions, a label and marks, exact at
16 bits, and its model."
  (flet ((random-span (lo hi)
           (let* ((a (+ lo (random (- hi lo) rng))) (b (+ a 1 (random (- hi a) rng)))) (list a b))))
    (let* ((middle (floor n 2))
           (loops (case (random 3 rng)
                    (0 (list (list 0 n)))
                    (1 (list (random-span 0 n)))
                    (t (list (random-span 0 middle) (random-span middle n)))))
           (s (dither-tpdf
               (make-sound-from-arrays (loop repeat channels collect (code-samples n rng))
                                       :sample-rate 1000 :format :f64
                                       :metadata (list :loops (loop for (a b) in loops
                                                                    collect (list :mode :forward :start a :end b
                                                                                  :count 0))))
               :bits 16))
           (m (ref-new n channels)))
      (loop for (a b) in loops do (setf m (ref-add m :loop :loop a b)))
      (flet ((region (name a b &optional channels)
               (setf s (add-region s name (fr a) (fr b) :channels channels)
                     m (ref-add m :region name a b :channels channels))))
        (region :all 0 n)
        (apply #'region :part (random-span 0 n))
        (when (> channels 1) (region :right 0 n '(1))))
      (destructuring-bind (a b) (random-span 0 n)
        (setf s (add-label s :l (fr a) :end (fr b) :text "l") m (ref-add m :label :l a b :text "l")))
      (loop for (name at) in (list (list :m (random n rng)) (list :end n))
            do (setf s (add-mark s name (fr at)) m (ref-add m :mark name at at)))
      (values s m loops))))

(defvar *made* nil
  "NIL, or a list whose rest has a (VERSION . PARENT) for everything made inside the
region functions of an edit, newest first.")

(defun note-made (version parent)
  (when *made* (push (cons version parent) (rest *made*))))

(defun parent-made (version)
  (cdr (assoc version (rest *made*) :test #'eq)))

(defun run-steps (piece steps apply &optional whole)
  "What a region function of several STEPS makes of PIECE, a part of WHOLE, or all
there is if that's NIL. Each step is (OP SOURCES ARGUMENTS), as APPLY takes them,
with SOURCES numbers: 0 is PIECE, 1 what the first step made, and so on. The last
step makes the result."
  (let ((made (list piece)))
    (when whole (note-made piece whole))
    (loop for (op sources arguments) in steps
          for from = (loop for k in sources collect (nth k (reverse made)))
          for new = (funcall apply op from arguments)
          do (note-made new (if (whole-sound-function-p op arguments) (parent-made new) (first from)))
             (push new made))
    (first made)))

(defun whole-sound-function-p (op arguments)
  "True for a region function on no region. Its result is what its last step made, so
undo gets back to what that step was applied to."
  (and (eq op :edit-region) (null (first arguments))))

(defun piece-sound (op sounds arguments)
  "Applies the edit OP to SOUNDS."
  (destructuring-bind (x &optional y &rest more) sounds
    (declare (ignore more))
    (destructuring-bind (&optional a b length steps) arguments
      (ecase op
        (:trim (trim x (fr a) (fr b)))
        (:cut (cut x (fr a) (fr b)))
        (:reverse (reverse-sound x))
        (:repeat (repeat x 2))
        (:join (join-sounds sounds))
        (:insert (insert x y (fr a)))
        (:insert-silence (insert x (make-silence (fr b) :channels (sound-channels x)
                                                        :sample-rate 1000 :format :f64)
                                 (fr a)))
        (:overlay (overlay x y :at (fr a)))
        (:scale (test-scale-sound x a))
        (:scale-reversed (test-scale-sound x a :reversed-p t))
        (:swap (remix x '((0 1) (1 0))))
        (:blend (remix x '((0.8d0 0.2d0) (0.2d0 0.8d0))))
        (:split (nth a (split-channels x)))
        (:merge (merge-channels sounds))
        (:reverse-region (reverse-sound x :region (span a b) :crossfade 0))
        (:reverse-left (reverse-sound x :region (make-selection a b :channels '(0)) :crossfade 0))
        (:scale-region (apply-to-region x (span a b) (lambda (sub) (test-scale-sound sub length))
                                        :crossfade 0))
        (:scale-region-reversed
         (apply-to-region x (span a b) (lambda (sub) (test-scale-sound sub length :reversed-p t))
                          :crossfade 0))
        (:replace-region (apply-to-region x (span a b) (constantly y) :crossfade 0))
        ;; Here LENGTH is a list of channels, or NIL for all. Without A and B, the
        ;; region function gets the whole sound.
        (:edit-region (apply-to-region x (when a (make-selection a b :channels length))
                                       (lambda (sub) (run-steps sub steps #'piece-sound (when a x)))
                                       :crossfade 0))))))

(defun piece-model (op models arguments)
  "Applies the edit OP to MODELS, without handing off any slivers."
  (destructuring-bind (x &optional y &rest more) models
    (declare (ignore more))
    (destructuring-bind (&optional a b length steps) arguments
      (flet ((replaced (fn) (ref-replace x a b (funcall fn (ref-slice x a b)))))
        (ecase op
          (:trim (ref-slice x a b))
          (:cut (ref-replace x a b (ref-new 0 (ref-channels x))))
          (:reverse (ref-reverse x))
          (:repeat (ref-concat x x))
          (:join (apply #'ref-concat models))
          (:insert (ref-replace x a a y))
          (:insert-silence (ref-replace x a a (ref-new b (ref-channels x))))
          (:overlay (ref-stack (list (cons 0 x) (cons a y))))
          (:scale (ref-scale x a))
          (:scale-reversed (ref-scale x a :rev t))
          (:swap (ref-arrange (ref-frames x) 2 (list (list :model x :route (lambda (c) (list (- 1 c)))))))
          ;; Labels and loops are the same on both channels, also within an edit.
          (:blend (ref-arrange (ref-frames x) 2
                               (list (list :model (ref-separate-channels x '(:region))
                                           :route (constantly '(0 1))))))
          (:split (ref-arrange (ref-frames x) 1 (list (list :model x :route (constantly (list a))))))
          (:merge (ref-merge models))
          (:reverse-region (replaced #'ref-reverse))
          (:reverse-left (ref-replace-on-channels x a b (ref-reverse (ref-slice x a b)) '(0)))
          (:scale-region (replaced (lambda (sub) (ref-scale sub length))))
          (:scale-region-reversed (replaced (lambda (sub) (ref-scale sub length :rev t))))
          (:replace-region (ref-replace x a b y))
          (:edit-region
           (if (null a)
               (run-steps x steps #'piece-model)
               (let ((middle (run-steps (ref-slice x a b) steps #'piece-model x)))
                 (if length
                     (ref-replace-on-channels x a b middle length)
                     (ref-replace x a b middle))))))))))

(defun piece-frames (op frames arguments)
  "How long the result of the edit OP is, for sources as long as FRAMES."
  (destructuring-bind (x &optional y &rest more) frames
    (declare (ignore more))
    (destructuring-bind (&optional a b length steps) arguments
      (ecase op
        (:trim (- b a))
        (:cut (- x (- b a)))
        ((:reverse :swap :blend :split :merge :reverse-region :reverse-left) x)
        (:repeat (* 2 x))
        ((:join :insert) (reduce #'+ frames))
        (:insert-silence (+ x b))
        (:overlay (max x (+ a y)))
        ((:scale :scale-reversed) a)
        ((:scale-region :scale-region-reversed) (+ (- x (- b a)) length))
        (:replace-region (+ (- x (- b a)) y))
        (:edit-region (if a
                          (+ (- x (- b a)) (run-steps (- b a) steps #'piece-frames))
                          (run-steps x steps #'piece-frames)))))))

(defun versions-inside (op versions arguments sound sounds-made models-made)
  "The other versions to compare after the edit OP made SOUND: all that its region
functions made, and what undo gets back to from each of those and from SOUND."
  (when (eq op :edit-region)
    (assert (= (length sounds-made) (length models-made)))
    (append
     (list (list :undo-result (undo sound)
                 (if (whole-sound-function-p op arguments)
                     (ref-stopped-at (cdr (first models-made)))
                     (version-model (first versions)))))
     (loop for (s) in (reverse sounds-made)
           for (m . parent) in (reverse models-made)
           for k from 0
           collect (list (list :made k) s (ref-stopped-at m))
           collect (list (list :undo-made k) (undo s) (ref-stopped-at parent))))))

(defun apply-piece-edit (op versions arguments)
  "Applies the edit OP to the sounds and to the models of VERSIONS. Returns
(VALUES NEW-VERSION LOST WARNINGS)."
  (let ((used (remove-duplicates versions)) (sounds-made (list :sounds)) (models-made (list :models)))
    (multiple-value-bind (s warnings)
        (collecting-warnings (let ((*made* sounds-made))
                               (piece-sound op (mapcar #'version-sound versions) arguments)))
      (multiple-value-bind (m lost)
          ;; A version used twice is one source, and so has each of its loops once.
          (ref-edit (mapcar #'version-model used)
                    (lambda (&rest models)
                      (let ((*made* models-made))
                        (piece-model op (loop for version in versions
                                              collect (nth (position version used) models))
                                     arguments)))
                    :by-name (member op '(:reverse-region :reverse-left :scale-region
                                          :scale-region-reversed :replace-region :edit-region)))
        (values (make-version (list* op (append (mapcar #'version-recipe versions) arguments)) s m
                              (versions-inside op versions arguments s (rest sounds-made) (rest models-made)))
                lost warnings)))))

(defun steps-keep-samples-p (steps)
  "True if no step can change a sample value."
  (loop for (op nil arguments) in steps
        never (or (member op '(:scale :scale-reversed :scale-region :scale-region-reversed :overlay :blend))
                  (and (eq op :edit-region) (not (steps-keep-samples-p (fourth arguments)))))))

(defun recipe-exactness (recipe)
  ":KEPT if the edits of RECIPE all keep sample values, :LOST if its result plays
a scaled span, or NIL if that depends."
  (if (atom recipe)
      :kept
      (destructuring-bind (op . rest) recipe
        (let ((sources (if (eq op :edit-region)
                           (list (recipe-exactness (first rest)))
                           (mapcar #'recipe-exactness (remove-if #'integerp rest)))))
          (cond ((eq op :edit-region)
                 (when (and (eq :kept (first sources)) (steps-keep-samples-p (fifth rest))) :kept))
                ((member op '(:scale :scale-reversed :scale-region :scale-region-reversed)) :lost)
                ((eq op :overlay) nil)
                ((every (lambda (x) (eq x :kept)) sources) :kept)
                ((and (member op '(:reverse :repeat :join :insert :insert-silence)) (member :lost sources))
                 :lost))))))

(defun version-mismatches (version lost warnings)
  "Where the sound of VERSION, or one made on the way to it, differs from its model:
(WHAT EXPECTED GOT) for each."
  (let ((s (version-sound version)) (m (version-model version)) (mismatches '()))
    (flet ((check (what expected got)
             (unless (equal expected got) (push (list what :expected expected :got got) mismatches))))
      (check :frames (ref-frames m) (sound-frames s))
      (check :warnings (sort-rows (mapcar (lambda (l) (apply #'loop-warning l)) lost)) (sort-rows warnings))
      (dolist (kind '(:region :label :mark :loop))
        (check kind (ref-view m kind) (sound-view s kind)))
      (loop for (what sound model) in (version-inside version)
            do (check (list what :frames) (ref-frames model) (sound-frames sound))
               (dolist (kind '(:region :label :mark :loop))
                 (check (list what kind) (ref-view model kind) (sound-view sound kind))))
      (let ((exactness (recipe-exactness (version-recipe version))))
        (when exactness
          (check :exactness (if (eq exactness :kept) 16 nil) (nami-sound::sound-exact-pcm-bits s)))))
    (nreverse mismatches)))

(defun piece-channels (op channels)
  "How many channels the result of the edit OP has, for sources that have CHANNELS."
  (case op
    (:split 1)
    (:merge (reduce #'+ channels))
    (t (first channels))))

(defun random-piece-edit (sizes rng &key (region-functions 0) on)
  "One random edit of any of the versions of SIZES, a (FRAMES . CHANNELS) for each,
oldest first (the newest is the likeliest), or of version number ON. Returns (OP
SOURCES ARGUMENTS), with SOURCES numbers into SIZES, or NIL if the one chosen
doesn't fit. Versions edited together have equally many channels. REGION-FUNCTIONS
is how deep region functions of several steps can be nested; from 1, a third of the
edits are one."
  (labels ((pick (from)
             (let ((count (length from)))
               (nth (- count 1 (if (zerop (random 2 rng)) 0 (random count rng))) from)))
           (new-length () (if (zerop (random 3 rng)) (1+ (random 3 rng)) (1+ (random 24 rng)))))
    (let* ((x (or on (pick (loop for k below (length sizes) collect k))))
           (n (car (nth x sizes)))
           (channels (cdr (nth x sizes)))
           (alike (loop for size in sizes for k from 0 when (= channels (cdr size)) collect k))
           (y (pick alike))
           (a (random n rng)) (b (+ a 1 (random (- n a) rng))))
      (flet ((edit (op sources &rest arguments)
               (when (<= (loop for k in sources sum (car (nth k sizes))) 48) (list op sources arguments))))
        (case (random (if (plusp region-functions) 36 24) rng)
          ((0 1 2) (edit :trim (list x) a b))
          (3 (when (< (- b a) n) (edit :cut (list x) a b)))
          ((4 5 6 7) (edit :scale (list x) (new-length)))
          ((8 9) (edit :scale-reversed (list x) (new-length)))
          ((10 11) (edit :reverse (list x)))
          ((12 13 14 15) (edit :join (list x y)))
          (16 (edit :join (list x y (pick alike))))
          (17 (edit :insert (list x y) a))
          (18 (edit :insert-silence (list x) a (1+ (random 3 rng))))
          (19 (edit :scale-region (list x) a b (new-length)))
          (20 (edit :scale-region-reversed (list x) a b (new-length)))
          (21 (edit :reverse-region (list x) a b))
          (22 (edit :replace-region (list x y) a b))
          (23 (case (random 3 rng)
                (0 (edit :repeat (list x)))
                (1 (edit :overlay (list x y) a))
                (2 (when (> channels 1) (edit :reverse-left (list x) a b)))))
          (t (when (<= n 48) ; or no step would fit
               (let ((only (when (and (> channels 1) (plusp (random 3 rng))) (list (random 2 rng)))))
                 (if (zerop (random 4 rng))
                     (edit :edit-region (list x) nil nil nil
                           (random-steps n channels rng (1- region-functions) nil))
                     (edit :edit-region (list x) a b only
                           (random-steps (- b a) channels rng (1- region-functions) only)))))))))))

(defun random-steps (length channels rng region-functions same-length)
  "Two or more random steps for a region function that gets LENGTH frames on
CHANNELS channels. In one of six places, instead of an edit, single channels are
split off, edited apart and merged. The last steps give the result CHANNELS channels
again and, with SAME-LENGTH, LENGTH frames."
  (let ((sizes (list (cons length channels))) (steps '()))
    (labels ((size (k) (nth k sizes))
             (newest () (1- (length sizes)))
             (add (op sources arguments)
               (setf steps (append steps (list (list op sources arguments)))
                     sizes (append sizes
                                   (list (cons (piece-frames op (loop for k in sources collect (car (size k)))
                                                             arguments)
                                               (piece-channels op (loop for k in sources collect (cdr (size k))))))))
               (newest))
             (add-random (&optional on)
               (let ((step (random-piece-edit sizes rng :region-functions region-functions :on on)))
                 (when step (apply #'add step))))
             (one-channel (from)
               "One channel of version FROM, or of any one in a third of the cases, after up to two edits."
               (let* ((from (if (zerop (random 3 rng)) (random (length sizes) rng) from))
                      (part (add :split (list from) (list (random (cdr (size from)) rng)))))
                 (loop repeat (random 3 rng) do (setf part (or (add-random part) part)))
                 part))
             (merge-parts (from)
               (let* ((left (one-channel from)) (right (one-channel from))
                      (n (car (size left))))
                 (cond ((and (< n (car (size right))) (zerop (random 2 rng)))
                        (setf right (add :trim (list right) (list 0 n))))
                       ((/= n (car (size right)))
                        (setf right (add :scale (list right) (list n)))))
                 (add :merge (list left right) '()))))
      (loop with count = (+ 2 (random 3 rng))
            while (< (length steps) count)
            do (cond ((and (= 2 (cdr (size (newest)))) (zerop (random 8 rng)))
                      (add (if (zerop (random 2 rng)) :swap :blend) (list (newest)) '()))
                     ((zerop (random 6 rng)) (merge-parts (newest)))
                     (t (add-random))))
      (let ((has (cdr (size (newest)))))
        (cond ((< has channels) (add :merge (list (newest) (newest)) '()))
              ((> has channels) (add :split (list (newest)) (list (random has rng))))))
      (when (and same-length (/= length (car (size (newest)))))
        (add :scale (list (newest)) (list length))))
    steps))

(defun count-region-functions (steps stats)
  "Counts in STATS what the STEPS of a region function reach."
  (loop for (op nil arguments) in steps
        do (when (member op '(:swap :blend)) (incf (gethash :channels-in-region-function stats 0)))
           (when (eq op :merge) (incf (gethash :merges-in-region-function stats 0)))
           (when (eq op :edit-region)
             (incf (gethash :nested-region-functions stats 0))
             (unless (first arguments) (incf (gethash :nested-on-whole-sound stats 0)))
             (when (third arguments) (incf (gethash :nested-on-one-channel stats 0)))
             (count-region-functions (fourth arguments) stats))))

(defun run-piece-chains (trials seed &key (region-functions 0))
  "Runs TRIALS random chains of small pieces, each up to its first mismatch.
Returns (VALUES MISMATCHES STATISTICS), with the number of times each edit ran.
REGION-FUNCTIONS is how deep region functions of several steps are nested; with
them, half of the sounds are stereo instead of a quarter."
  (let ((rng (sb-ext:seed-random-state seed)) (mismatches '()) (stats (make-hash-table)))
    (flet ((note (key) (incf (gethash key stats 0))))
      (dotimes (trial trials (values (nreverse mismatches) stats))
        (let ((n (+ 3 (random 22 rng)))
              (channels (if (zerop (random (if (plusp region-functions) 2 4) rng)) 2 1)))
          (multiple-value-bind (s m loops) (random-small-pair n channels rng)
            (let ((versions (list (make-version 's s m)))) ; oldest first
              (loop repeat (+ 4 (random 9 rng))
                    for edit = (random-piece-edit (loop for v in versions
                                                        collect (cons (sound-frames (version-sound v)) channels))
                                                  rng :region-functions region-functions)
                    when edit
                      do (destructuring-bind (op sources arguments) edit
                           (multiple-value-bind (new lost warnings)
                               (apply-piece-edit op (loop for k in sources collect (nth k versions)) arguments)
                             (note op)
                             (when (eq op :edit-region)
                               (when (third arguments) (note :region-function-on-one-channel))
                               (unless (first arguments) (note :region-function-on-whole-sound))
                               (incf (gethash :versions-inside stats 0) (length (version-inside new)))
                               (count-region-functions (fourth arguments) stats))
                             (when lost (note :lost-loops))
                             (when (ref-view (version-model new) :loop) (note :kept-loops))
                             (when (loop for lane across (ref-gaps (version-model new))
                                           thereis (some #'identity lane))
                               (note :slivers))
                             (let ((wrong (version-mismatches new lost warnings)))
                               (when wrong
                                 (push (list :seed seed :trial trial :frames n :channels channels :loops loops
                                             :recipe (version-recipe new) :mismatches wrong)
                                       mismatches)
                                 (return)))
                             (setf versions (append versions (list new)))))))))))))

(define-test scale-heavy-reference-model-tests
  :parent nami-sound/tests
  ;; Scale-heavy chains (scale, region-scale, cut, reverse, split-scale-rejoin)
  ;; across multiple seeds match the reference model exactly.
  (dolist (seed '(20261225 20261226 20261227))
    (multiple-value-bind (mismatches steps) (run-scale-heavy-chains 150 seed)
      (is equal '() (subseq mismatches 0 (min 3 (length mismatches))))
      (true (> steps 400))))
  ;; Joins of separately scaled and reversed pieces, sounds of 3 to 24 frames, and
  ;; pieces of older versions.
  (let ((mismatches (run-piece-chains 2000 20261228)))
    (is equal '() (subseq mismatches 0 (min 3 (length mismatches)))))
  ;; Region functions of several steps, nested, and limited to a channel, with the
  ;; versions made inside them and those that undo gets back to.
  (let ((mismatches (run-piece-chains 2000 20261229 :region-functions 2)))
    (is equal '() (subseq mismatches 0 (min 3 (length mismatches))))))

(define-test equal-rate-spans-stay-separate-tests
  :parent nami-sound/tests
  ;; Loop [0, 3) of 3, [1, 2) -> 2, then all of it -> 2: the first output frame plays
  ;; [1, 2) at the rate at which the second plays [2, 3), but they are separate spans,
  ;; so the first gets all of the sliver [0, 1) and goes on into [2, 3) of the original.
  (let* ((s (make-sound-from-arrays (make-array 3 :initial-element 0.0d0)
                                    :sample-rate 1000 :format :f64
                                    :metadata '(:loops ((:mode :forward :start 0 :end 3 :count 0)))))
         (original (make-version 's s (ref-add (ref-new 3) :loop :loop 0 3))))
    (flet ((edit (op versions &rest arguments)
             (values (apply-piece-edit op versions arguments))))
      (let* ((scaled (edit :scale (list (edit :scale-region (list original) 1 2 2)) 2))
             (joined (edit :join (list (edit :trim (list scaled) 0 1)
                                       (edit :trim (list original) 2 3)))))
        (is equal '((0 2)) (ref-view (version-model joined) :loop))
        (is equal '((0 2)) (loop-spans (version-sound joined)))))))

(define-test stretch-ends-with-its-edit-tests
  :parent nami-sound/tests
  ;; Which span of which scaling a frame is part of matters only during the edit. Region
  ;; [0, 2) of 2 stereo frames; on channel 0, [0, 1) is joined to itself, then scaled
  ;; back to 1. Both channels play the same audio, so it's one region, not one each.
  (let* ((s (add-region (make-sound-from-arrays (loop repeat 2 collect (make-array 2 :initial-element 0.0d0))
                                                :sample-rate 1000 :format :f64)
                        :all (fr 0) (fr 2)))
         (original (make-version 's s (ref-add (ref-new 2 2) :region :all 0 2)))
         (edited (apply-piece-edit :edit-region (list original)
                                   '(0 1 (0) ((:join (0 0) ()) (:scale (1) (1)))))))
    (is equal '((:all 0 2 nil nil)) (ref-view (version-model edited) :region))
    (is equal '((:all 0 2 nil nil)) (sound-view (version-sound edited) :region))
    (false (loop for lane across (ref-cells (version-model edited))
                   thereis (loop for cells across lane thereis (some #'cell-stretch cells))))))

(define-test merges-inside-region-functions-tests
  :parent nami-sound/tests
  ;; What a region function on all of the sound, or on [A, B), does with channels.
  (flet ((edited (frames loop-start loop-end a b steps)
           (let* ((s (make-sound-from-arrays
                      (loop repeat 2 collect (make-array frames :initial-element 0.0d0))
                      :sample-rate 1000 :format :f64
                      :metadata (list :loops (list (list :mode :forward :start loop-start :end loop-end :count 0)))))
                  (original (make-version 's s (ref-add (ref-new frames 2) :loop :loop loop-start loop-end))))
             (values (apply-piece-edit :edit-region (list original) (list a b nil steps))))))
    ;; Loop [1, 3) of 3; on [0, 2), channel 0 is reversed, then merged with channel 1. The
    ;; parts of the loop differ between the channels at the merge, so channel 1's is a copy
    ;; of its own, which frame 2 doesn't go on from. As separate edits, the loop is lost too.
    (let ((v (edited 3 1 3 0 2 '((:split (0) (0)) (:split (0) (1)) (:reverse (1) ()) (:merge (3 2) ())))))
      (is equal '() (ref-view (version-model v) :loop))
      (is equal '() (loop-spans (version-sound v))))
    ;; Loop [0, 6) of 6; on channel 1, [5, 6) is joined to itself and scaled back to 1, so
    ;; there's a sliver of it before frame 5. Scaled to 2, that channel has two like it in
    ;; one place, the other channel one. Dropping both would leave a gap in the loop.
    (let ((v (edited 6 0 6 nil nil '((:edit-region (0) (5 6 (1) ((:join (0 0) ()) (:scale (1) (1)))))
                                     (:trim (1) (3 5)) (:scale (1) (2)) (:merge (2 3) ())))))
      (is equal '((0 2)) (ref-view (version-model v) :loop))
      (is equal '((0 2)) (loop-spans (version-sound v))))))

(define-test pieces-of-two-loops-merge-tests
  :parent nami-sound/tests
  ;; A loop [0, 3) played twice is two loops, with names of their own. Where a merge puts
  ;; frames 0 and 1 of both side by side, they are one part of a loop, not two samples of
  ;; one copy at a frame.
  (let* ((s (make-sound-from-arrays (make-array 3 :initial-element 0.0d0)
                                    :sample-rate 1000 :format :f64
                                    :metadata '(:loops ((:mode :forward :start 0 :end 3 :count 0)))))
         (original (make-version 's s (ref-add (ref-new 3) :loop :loop 0 3)))
         (twice (apply-piece-edit :repeat (list original) '()))
         (merged (apply-piece-edit :edit-region (list twice)
                                   '(nil nil nil ((:trim (0) (0 2)) (:trim (0) (3 5)) (:merge (1 2) ()))))))
    (is equal '((0 3) (3 6)) (ref-view (version-model twice) :loop))
    (is equal '((0 2 nil)) (mapcar (lambda (run) (subseq run 1 4)) (ref-runs (version-model merged) :loop)))
    (is equal '() (loop-spans (version-sound merged)))))

;;; Chains written as recipes

(defun version-from-recipe (recipe original)
  "Makes the version that RECIPE describes from ORIGINAL, its S."
  (if (eq recipe 's)
      original
      (let ((sources (loop for x in (rest recipe)
                           while (or (eq x 's) (and (consp x) (keywordp (first x)))) collect x)))
        (values (apply-piece-edit (first recipe)
                                  (loop for source in sources collect (version-from-recipe source original))
                                  (nthcdr (1+ (length sources)) recipe))))))

(defun recipe-spans (frames annotation recipe)
  "Returns (VALUES MODEL-SPANS CODE-SPANS), each a list of (START END)."
  (destructuring-bind (kind start end) annotation
    (let ((s (make-sound-from-arrays (loop repeat 2 collect (make-array frames :initial-element 0.0d0))
                                     :sample-rate 1000 :format :f64
                                     :metadata (when (eq kind :loop)
                                                 (list :loops (list (list :mode :forward :start start
                                                                          :end end :count 0)))))))
      (ecase kind
        (:label (setf s (add-label s :known (fr start) :end (fr end))))
        (:region (setf s (add-region s :known (fr start) (fr end))))
        (:loop))
      (let ((version (version-from-recipe
                      recipe (make-version 's s (ref-add (ref-new frames 2) kind :known start end)))))
        (flet ((spans (rows)
                 (if (eq kind :loop) rows (loop for row in rows collect (subseq row 1 3)))))
          (values (spans (ref-view (version-model version) kind))
                  (spans (sound-view (version-sound version) kind))))))))

(define-test settled-mismatch-tests
  :parent nami-sound/tests
  ;; Chains on which the model and the sound code used to differ.
  (loop for (name . case) in
        '((:cut-put-back-before-a-merge
           ;; A step cuts through a sliver and puts it back, then merges the channels.
           :frames 4 :annotation (:label 0 3)
           :recipe (:edit-region s 1 3 nil
                    ((:edit-region (0) (0 2 (0) ((:join (0 0) ()) (:split (1) (0)) (:insert (2 2) (0))
                                                 (:merge (3 3) ()) (:scale (4) (2)))))
                     (:edit-region (1) (0 2 (0) ((:scale-reversed (0) (2)) (:split (1) (0))
                                                 (:reverse-region (2) (0 1)) (:merge (2 3) ()))))
                     (:edit-region (2) (0 1 (1) ((:scale-region-reversed (0) (0 1 2)) (:scale (1) (1)))))))
           :spans ((0 2) (2 3)))
          (:label-with-slivers-of-one-cut-on-both-channels
           ;; At the merge, both channels have slivers from both sides of one cut.
           :frames 3 :annotation (:label 0 3)
           :recipe (:edit-region s 1 2 (1)
                    ((:join (0 0) ())
                     (:edit-region (1) (1 2 (1) ((:repeat (0) ()) (:scale (1) (1)))))
                     (:edit-region (2) (1 2 nil ((:join (0 0) ()))))
                     (:split (3) (0))
                     (:scale-region-reversed (4) (1 3 3))
                     (:edit-region (5) (1 4 nil ((:reverse (0) ()) (:cut (1) (1 3)))))
                     (:reverse (4) ()) (:join (7 4) ()) (:scale (8) (2)) (:merge (6 9) ()) (:scale (10) (1))))
           :spans ((0 1) (1 2) (2 3)))
          (:loop-in-pieces-merged-then-reversed
           ;; The pieces don't make a whole loop.
           :frames 3 :annotation (:loop 0 2)
           :recipe (:edit-region s nil nil nil
                    ((:edit-region (0) (1 3 (0) ((:join (0 0) ()) (:scale (1) (2)))))
                     (:edit-region (1) (1 2 nil ((:scale (0) (2)) (:split (1) (0)) (:trim (2) (1 2))
                                                 (:scale (2) (1)) (:merge (3 4) ()))))
                     (:reverse (2) ())))
           :spans ())
          (:region-scaled-then-channels-mixed
           ;; Most of the region is scaled to one frame, then the channels are mixed, which
           ;; differ in one of the frames that were scaled.
           :frames 8 :annotation (:region 0 8)
           :recipe (:edit-region (:edit-region s 4 6 (1) ((:join (0 0) ()) (:scale (1) (2)))) nil nil nil
                    ((:edit-region (0) (0 5 nil ((:split (0) (1)) (:merge (1 1) ()))))
                     (:edit-region (1) (nil nil nil ((:scale-region (0) (0 7 1)) (:blend (1) ()))))))
           :spans ((0 1) (1 2)))
          (:loop-copies-separated-before-hand-off
           ;; A merge separates the channels' copies of a loop before slivers are handed off,
           ;; also when it's an edit of its own.
           :frames 1 :annotation (:loop 0 1)
           :recipe (:merge (:repeat (:scale (:split (:insert (:join (:scale s 4) (:scale s 4)) s 3) 0) 1))
                           (:scale (:split (:insert (:join (:scale s 4) (:scale s 4)) s 3) 1) 2))
           :spans ((0 1) (1 2))))
        do (destructuring-bind (&key frames annotation recipe spans) case
             (multiple-value-bind (model code) (recipe-spans frames annotation recipe)
               (is equal spans model "~(~A~), the model" name)
               (is equal spans code "~(~A~), the code" name)))))

;; S, 4 stereo frames, has a loop on all of them. After RECIPE, everything is replaced by
;; a sound with the loop that has the original identity, so that one isn't lost, and the
;; warnings are about the copies that didn't keep it.
(define-test loop-identity-tests
  :parent nami-sound/tests
  (let* ((s (make-sound-from-arrays (loop repeat 2 collect (make-array 4 :initial-element 0.0d0))
                                    :sample-rate 1000 :format :f64
                                    :metadata '(:loops ((:mode :forward :start 0 :end 4 :count 0)))))
         (original (make-version 's s (ref-add (ref-new 4 2) :loop :loop 0 4)))
         ;; Silence with S mixed in, so its loop is only a mixed-in copy.
         (mixed-in '(:overlay (:trim (:insert-silence s 0 4) 0 4) s 0)))
    (flet ((check (name recipe loops dropped &optional (replacement 's))
             (let ((version (version-from-recipe recipe original)))
               (is equal loops (ref-view (version-model version) :loop) "~A, the model's loops" name)
               (is equal loops (sound-view (version-sound version) :loop) "~A, the code's loops" name)
               (multiple-value-bind (replaced lost warnings)
                   (apply-piece-edit :replace-region
                                     (list version (version-from-recipe replacement original))
                                     (list 0 (ref-frames (version-model version))))
                 (declare (ignore replaced))
                 (is equal (list dropped) lost "~A, dropped by the model" name)
                 (is equal (list (apply #'loop-warning dropped)) warnings
                     "~A, dropped by the code" name)))))
      (check "The copy that starts first, before the original"
             '(:overlay (:insert-silence s 0 2) s 0)
             '((0 4) (2 6)) '(2 6))
      (check "At one frame, the original on the higher channel"
             `(:merge (:insert-silence (:scale (:split ,mixed-in 0) 2) 2 2) (:split s 1))
             '((0 2) (0 4)) '(0 2))
      (check "Two mixed-in copies, the lower channel's"
             `(:merge (:split ,mixed-in 0) (:insert-silence (:scale (:split ,mixed-in 1) 2) 2 2))
             '((0 2) (0 4)) '(0 2))
      ;; Channel 0 has only the first half of the loop. Channel 2 has all of it, but
      ;; differs from channel 0, so the merge splits it off. That puts it on a par with
      ;; the mixed-in copy on channel 1, scaled to 3 frames, and the lower channel wins.
      (check "A mixed-in copy and a higher channel split off by a merge"
             '(:edit-region s nil nil nil
               ((:split (0) (0))
                (:insert-silence (1) (0 4)) (:trim (2) (0 4)) (:overlay (3 1) (0)) ; 4: mixed in
                (:scale (4) (3)) (:insert-silence (5) (3 1))                       ; 6: channel 1
                (:trim (1) (0 2)) (:insert-silence (7) (2 2))                      ; 8: channel 0
                (:merge (8 6 1) ())))
             '((0 3) (0 4)) '(0 4) '(:merge s (:split s 0))))))

;; Copies of a loop that a merge leaves with equal standing at one frame. S has 4 frames
;; with a loop on all of them, and STEPS are those of a region function on all of S. Then S
;; replaces everything, so the loops that are lost are the copies without the name.
(define-test merged-loop-identity-tests
  :parent nami-sound/tests
  (let ((two-copies
          ;; 5 has only the first half of the loop. 7 has two copies: [0, 4), which has the
          ;; name, and [0, 2), split off once by the merge.
          '((:split (0) (0)) (:scale (1) (2)) (:insert-silence (2) (2 2)) (:trim (1) (0 2))
            (:insert-silence (4) (2 2)) (:merge (1 3) ()) (:split (6) (0))))
        (parts
          ;; 1 is the loop, 3 four frames of silence, 4 the loop scaled to 2 frames.
          '((:split (0) (0)) (:insert-silence (1) (0 4)) (:trim (2) (0 4)) (:scale (1) (2)))))
    (loop
      for (name channels loops dropped . steps) in
      `(;; [0, 4) had the name on the only channel that has them whole, and still ties.
        ("A: a part on the lower channel" 2 ((0 2) (0 4)) ((0 2))
         ,@two-copies (:merge (5 7) ()))
        ;; [0, 6) had the name, but is split off twice now, [0, 4) once.
        ("B: the one with the name split off more often" 2 ((0 4) (0 6)) ((0 6))
         (:split (0) (0)) (:insert-silence (1) (0 6)) (:trim (2) (0 6)) (:scale (1) (6))
         (:overlay (3 4) (0)) (:overlay (5 1) (0)) (:trim (6) (4 6)) (:insert-silence (7) (2 4))
         (:merge (8 6) ()))
        ;; The lower channel has only [0, 2) whole.
        ("C: the other one whole on the lower channel" 2 ((0 2) (0 4)) ((0 4))
         ,@two-copies (:trim (7) (0 2)) (:insert-silence (8) (2 2)) (:merge (9 7) ()))
        ;; [0, 3) is split off twice, the others once. Channel 1 has [0, 2) whole, not [0, 4).
        ("D: three channels" 3 ((0 2) (0 3) (0 4)) ((0 3) (0 4))
         (:split (0) (0)) (:scale (1) (3)) (:insert-silence (2) (3 1)) (:scale (1) (2))
         (:insert-silence (4) (2 2)) (:overlay (1 3) (0)) (:overlay (6 5) (0)) (:trim (7) (2 4))
         (:insert-silence (8) (0 2)) (:trim (7) (0 3)) (:insert-silence (10) (3 1))
         (:merge (9 11 7) ()))
        ;; [0, 2) is mixed in twice, then [0, 4) once, so that has the name. The lower channel
        ;; has its end, so it's split off twice as well.
        ("The one with the name mixed in last" 2 ((0 2) (0 4)) ((0 2))
         ,@parts (:insert-silence (4) (2 2)) (:overlay (3 5) (0)) (:overlay (3 6) (0))
         (:overlay (7 1) (0)) (:trim (8) (2 4)) (:insert-silence (9) (0 2)) (:merge (10 8) ()))
        ;; All three tie, and [0, 4) had the name.
        ("Three copies on one channel" 2 ((0 2) (0 3) (0 4)) ((0 2) (0 3))
         (:split (0) (0)) (:scale (1) (3)) (:insert-silence (2) (3 1)) (:scale (1) (2))
         (:insert-silence (4) (2 2)) (:merge (1 3 5) ()) (:split (6) (0))
         (:trim (1) (3 4)) (:insert-silence (8) (0 3)) (:merge (9 7) ()))
        ("Silence on a channel between them" 3 ((0 2) (0 4)) ((0 2))
         ,@two-copies (:insert-silence (1) (0 4)) (:trim (8) (0 4)) (:merge (5 9 7) ()))
        ;; The first merge splits [0, 4) off, so in the second one nothing differs from it.
        ("Merged twice" 3 ((0 2) (0 4)) ((0 2))
         ,@two-copies (:merge (5 7) ()) (:split (8) (0)) (:merge (5 5 9) ()))
        ("Reversed twice before the merge" 2 ((0 2) (0 4)) ((0 2))
         ,@two-copies (:reverse-region (7) (0 4)) (:reverse (8) ()) (:merge (5 9) ()))
        ("Reversed twice after the merge" 2 ((0 2) (0 4)) ((0 2))
         ,@two-copies (:merge (5 7) ()) (:reverse (8) ()) (:reverse (9) ()))
        ("Scaled after the merge" 2 ((0 4) (0 8)) ((0 4))
         ,@two-copies (:merge (5 7) ()) (:scale (8) (8)))
        ;; Both are mixed in once, [0, 3) first.
        ("Mixed in one after the other" 2 ((0 2) (0 3)) ((0 2))
         ,@parts (:insert-silence (4) (2 2)) (:scale (1) (3)) (:insert-silence (6) (3 1))
         (:overlay (3 7) (0)) (:overlay (8 5) (0)) (:merge (3 9) ()))
        ;; The same for [0, 4) and [2, 4), which start together once they're reversed.
        ("Mixed in at different frames, then reversed" 2 ((0 2) (0 4)) ((0 2))
         ,@parts (:insert-silence (4) (0 2)) (:overlay (3 1) (0)) (:overlay (6 5) (0))
         (:reverse (7) ()) (:merge (3 8) ()))
        ;; [0, 4) first, then [1, 3), which start together once they're scaled to 2 frames.
        ("Mixed in at different frames, then scaled" 2 ((0 1) (0 2)) ((0 1))
         ,@parts (:insert-silence (4) (0 1)) (:insert-silence (5) (3 1)) (:overlay (3 1) (0))
         (:overlay (7 6) (0)) (:scale (8) (2)) (:scale (3) (2)) (:merge (10 9) ())))
      do (let* ((s (make-sound-from-arrays
                    (loop repeat channels collect (make-array 4 :initial-element 0.0d0))
                    :sample-rate 1000 :format :f64
                    :metadata '(:loops ((:mode :forward :start 0 :end 4 :count 0)))))
                (original (make-version 's s (ref-add (ref-new 4 channels) :loop :loop 0 4)))
                (version (apply-piece-edit :edit-region (list original) (list nil nil nil steps))))
           (is equal loops (ref-view (version-model version) :loop) "~A, the model's loops" name)
           (is equal loops (sound-view (version-sound version) :loop) "~A, the code's loops" name)
           (multiple-value-bind (replaced lost warnings)
               (apply-piece-edit :replace-region (list version original)
                                 (list 0 (ref-frames (version-model version))))
             (declare (ignore replaced))
             (is equal dropped (sort-rows lost) "~A, dropped by the model" name)
             (is equal (mapcar (lambda (l) (apply #'loop-warning l)) dropped) (sort-rows warnings)
                 "~A, dropped by the code" name))))))

;; S, 4 frames, has a loop on all of them, and T is S twice, with loops [0, 4) and [4, 8).
;; Joined to itself, T's [2, 6) has the start of the second loop right before the end of
;; the first, so those four frames are one span, but each is still of its own loop. A step
;; that changes nothing must leave it so, whether it keeps everything or reverses twice.
(define-test step-that-changes-nothing-tests
  :parent nami-sound/tests
  (let* ((s (make-sound-from-arrays (list (make-array 4 :initial-element 0.0d0))
                                    :sample-rate 1000 :format :f64
                                    :metadata '(:loops ((:mode :forward :start 0 :end 4 :count 0)))))
         (original (make-version 's s (ref-add (ref-new 4) :loop :loop 0 4)))
         (twice (apply-piece-edit :repeat (list original) '())))
    (flet ((check (what loops dropped version lost warnings)
             (is equal loops (ref-view (version-model version) :loop) "~A, the model's loops" what)
             (is equal loops (loop-spans (version-sound version)) "~A, the code's loops" what)
             (is equal dropped lost "~A, dropped by the model" what)
             (let ((expected (mapcar (lambda (l) (apply #'loop-warning l)) dropped)))
               (is equal expected warnings "~A, dropped by the code" what))))
      ;; Each of NOTHING takes what the step before it made, number K, and changes nothing.
      (loop for (name . nothing) in '(("no extra step")
                                      ("a trim that keeps everything" (:trim (0 8)))
                                      ("two reversals" (:reverse ()) (:reverse ())))
            do (flet ((with-nothing (k)
                        (loop for (op arguments) in nothing for from from k
                              collect (list op (list from) arguments))))
                 ;; The end of the first loop goes between its start and the end of the
                 ;; second, so the second is lost.
                 (multiple-value-bind (edited lost warnings)
                     (apply-piece-edit :edit-region (list twice)
                                       `(2 6 nil ((:join (0 0) ()) ,@(with-nothing 1)
                                                  (:trim (,(1+ (length nothing))) (4 6)))))
                   (check name '((0 4)) '((4 8)) edited lost warnings))
                 ;; The first loop put together again from its end and its start, reversed, so
                 ;; its end comes first and names it. It's still the first loop, S's own, so
                 ;; when S replaces it, it isn't lost.
                 (let ((k (+ 2 (length nothing))))
                   (multiple-value-bind (reversed lost warnings)
                       (apply-piece-edit :edit-region (list twice)
                                         `(nil nil nil
                                           ((:trim (0) (2 6)) (:join (1 1) ()) ,@(with-nothing 2)
                                            (:trim (,k) (4 6)) (:reverse (,(+ k 1)) ())
                                            (:trim (0) (0 2)) (:reverse (,(+ k 3)) ())
                                            (:join (,(+ k 2) ,(+ k 4)) ()))))
                     (check (format nil "~A, reversed" name) '((0 4)) '((4 8)) reversed lost warnings)
                     (multiple-value-bind (replaced lost warnings)
                         (apply-piece-edit :replace-region (list reversed original) '(0 4))
                       (check (format nil "~A, reversed and replaced" name)
                              '((0 4)) '() replaced lost warnings)))))))))
