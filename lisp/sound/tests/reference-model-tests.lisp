(in-package #:nami-sound/tests)

;;;; Slow sample-level reference model for regions, marks, labels, loops and
;;;; exactness, and the property test that compares it with the real operations.
;;;;
;;;; The model shares no code with src/. Every output sample of every channel
;;;; holds the list of annotation samples that landed on it, each one a CELL:
;;;; which annotation, which copy of it, the position inside the annotation, and
;;;; the direction it plays in. An operation only rearranges cells. Regions are
;;;; then read off by walking the samples:
;;;;   - a run goes on while the next sample holds the same annotation and copy,
;;;;     plays in the same direction, and its position moves on in it;
;;;;   - every layer of a mix after the first is a separate copy;
;;;;   - regions belong to channels; labels, marks and loops to the whole sound,
;;;;     so ones that end up differing between channels are separate copies;
;;;;   - a loop is there if all of it is there as one unbroken run of one copy. A
;;;;     cut-off loop isn't, but a later edit can put the missing part back.

(defvar *ann-count* 0)

(defstruct ann (id (incf *ann-count*)) kind name length text)

(defstruct cell ann copy dir cov-lo cov-hi
  inst   ; during an edit, the whole loops of its sources that this came from
  name)  ; for loops: the same in every version, but not in two loops of one

(defstruct (ref (:constructor %make-ref))
  (frames 0) (channels 1)
  cells      ; [channel][frame] -> list of CELLs
  points     ; list of (ANN POSITION CHANNELS): marks and zero-length annotations
  slivers)   ; list of (ANN COPY DIR COV-LO COV-HI POS CHANNELS INST NAME): zero-length loop slivers

(defun ref-new (frames &optional (channels 1))
  (%make-ref :frames frames :channels channels
             :cells (coerce (loop repeat channels
                                  collect (make-array frames :initial-element '()))
                            'vector)))

(defun ref-all-channels (m)
  (loop for c below (ref-channels m) collect c))

(defun ref-map-cells (m fn)
  "Copy of M with (FUNCALL FN CHANNEL FRAME CELLS) in place of every cell list."
  (%make-ref :frames (ref-frames m) :channels (ref-channels m)
             :points (ref-points m) :slivers (ref-slivers m)
             :cells (coerce (loop for c below (ref-channels m)
                                  for lane = (aref (ref-cells m) c)
                                  collect (let ((new (make-array (ref-frames m))))
                                            (dotimes (i (ref-frames m) new)
                                              (setf (aref new i) (funcall fn c i (aref lane i))))))
                            'vector)))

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
  (flet ((hit (ann) (and (eq kind (ann-kind ann)) (equal name (ann-name ann)))))
    (let ((new (ref-map-cells m (lambda (c i cells)
                                  (declare (ignore c i))
                                  (remove-if (lambda (cell) (hit (cell-ann cell))) cells)))))
      (setf (ref-points new) (remove-if (lambda (p) (hit (car p))) (ref-points m))
            (ref-slivers new) (remove-if (lambda (s) (hit (car s))) (ref-slivers m)))
      new)))

;;; Reading runs off the samples

(defun ref-continues-p (prev next)
  (and next
       (= (cell-dir prev) (cell-dir next))
       (if (plusp (cell-dir prev))
           (>= (cell-cov-lo next) (cell-cov-hi prev))
           (<= (cell-cov-hi next) (cell-cov-lo prev)))))

(defun ref-channel-runs (m channel kind)
  "Runs of KIND on CHANNEL, each (ANN COPY START END POSITIONS CELLS)."
  (let ((lane (aref (ref-cells m) channel))
        (runs '()))
    (flet ((find-cell (i cell)
             (when (< i (ref-frames m))
               (let ((same (remove-if-not (lambda (x) (and (eq (cell-ann x) (cell-ann cell))
                                                           (equal (cell-copy x) (cell-copy cell))))
                                          (aref lane i))))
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
  ;; A run holds the whole loop iff its cells (from one channel; REF-RUNS
  ;; appends all channels' cells with identical positions) cover [0, orig-length)
  ;; continuously without gaps in source coverage.
  (let* ((ann (first run))
         (run-len (- (third run) (second run)))
         (cells (subseq (fifth run) 0 (min run-len (length (fifth run)))))
         (len (ann-length ann)))
    (when (and (plusp run-len) (= (length cells) run-len))
      (let ((dir (cell-dir (first cells))))
        (if (plusp dir)
            (and (= 0 (cell-cov-lo (first cells)))
                 (= len (cell-cov-hi (car (last cells))))
                 (loop for (c1 c2) on cells while c2
                       always (= (cell-cov-hi c1) (cell-cov-lo c2))))
            (and (= len (cell-cov-hi (first cells)))
                 (= 0 (cell-cov-lo (car (last cells))))
                 (loop for (c1 c2) on cells while c2
                       always (= (cell-cov-lo c1) (cell-cov-hi c2)))))))))

;;; Arranging cells

(defun ref-tag-loops (m)
  "Marks every loop cell with the loop occurrence it belongs to, so a lost loop
can be recognised after an edit. Returns (VALUES MODEL OCCURRENCES)."
  (let ((occurrences '())
        (owner (make-hash-table :test #'eq)))
    (dolist (run (ref-runs m :loop))
      (when (ref-whole-loop-p run)
        (let ((occ (list (second run) (third run) (cell-name (first (fifth run))))))
          (push occ occurrences)
          (dolist (cell (fifth run)) (setf (gethash cell owner) occ)))))
    (values (ref-map-cells m (lambda (c i cells)
                               (declare (ignore c i))
                               (mapcar (lambda (cell)
                                         (let ((occ (gethash cell owner)))
                                           (if occ
                                               (let ((new (copy-cell cell)))
                                                 (setf (cell-inst new) (list occ))
                                                 new)
                                               cell)))
                                       cells)))
            (nreverse occurrences))))

(defun %ref-extract-spans (lane a b kinds)
  "Splits the cells of LANE in [A, B) into maximal contiguous same-rate,
touching-coverage spans per (ANN, COPY). Returns a hash-table mapping
(ANN . COPY) to a list of (S-A S-B DIR COV-LO COV-HI TEMPLATE) in source order."
  (let ((by-key (make-hash-table :test #'equal)))
    (loop for k from a below b
          do (dolist (cell (aref lane k))
               (when (member (ann-kind (cell-ann cell)) kinds)
                 (let* ((key (cons (cell-ann cell) (cell-copy cell)))
                        (dir (cell-dir cell))
                        (lo (cell-cov-lo cell))
                        (hi (cell-cov-hi cell))
                        (w (- hi lo))
                        (cur (first (gethash key by-key))))
                   (if (and cur
                            (= (second cur) k)
                            (= (third cur) dir)
                            (= (* (- (fifth cur) (fourth cur)) 1)
                               (* w (- (second cur) (first cur))))
                            (if (plusp dir) (= (fifth cur) lo) (= (fourth cur) hi)))
                       (setf (second cur) (1+ k)
                             (fourth cur) (min (fourth cur) lo)
                             (fifth cur) (max (fifth cur) hi))
                       (push (list k (1+ k) dir lo hi cell) (gethash key by-key)))))))
    (maphash (lambda (k v) (setf (gethash k by-key) (nreverse v))) by-key)
    by-key))

(defun %ref-find-point (x-of olen rev pos)
  "Finds the output frame offset for source position POS by searching X-OF
frame by frame (no formulas from src/)."
  (if rev
      (or (loop for u below olen
                when (>= (aref x-of u) pos)
                  maximize u into best
                finally (return best))
          0)
      (or (loop for u below olen
                when (>= (aref x-of u) pos)
                  return u)
          olen)))

(defun %ref-chain-entries (entries)
  "Groups ENTRIES of one (ANN, COPY) into chains of touching spans.
Each entry is (US POS-START POS-END DIR COV-LO COV-HI TMPL), where US is the
sorted list of output frames (NIL for an unheard span at POS-START = POS-END).
Touching means adjacent/coincident output bounds, same direction, and touching
coverage."
  (flet ((pair-touches-p (e1 e2)
           (destructuring-bind (us1 s1 e1-end d1 lo1 hi1 tmpl1) e1
             (declare (ignore tmpl1))
             (destructuring-bind (us2 s2 e2-end d2 lo2 hi2 tmpl2) e2
               (declare (ignore tmpl2))
               (and (= d1 d2)
                    (if (plusp d1) (= hi1 lo2) (= lo1 hi2))
                    (cond
                      ((and us1 us2) (= e1-end s2))
                      ((and us1 (null us2)) (<= s1 s2 e1-end))
                      ((and (null us1) us2) (<= s2 s1 e2-end))
                      (t (= s1 s2))))))))
    ;; Order by coverage progression within each direction, preserving output order.
    (let ((ordered (stable-sort (copy-list entries) #'< :key #'second))
          (chains '()))
      ;; Build chains greedily: attach each entry to an existing chain whose tail
      ;; touches it, or whose head it precedes; otherwise start a new chain.
      (dolist (e ordered)
        (let ((attached nil))
          (dolist (ch chains)
            (when (pair-touches-p (car (last ch)) e)
              (nconc ch (list e))
              (setf attached t)
              (return)))
          (unless attached
            (loop for cell on chains
                  when (pair-touches-p e (first (car cell)))
                    do (setf (car cell) (cons e (car cell))
                             attached t)
                       (return)))
          (unless attached
            (push (list e) chains))))
      ;; Merge any two chains whose ends now touch.
      (loop with changed = t
            while changed
            do (setf changed nil)
               (block merge-pass
                 (loop for c1 in chains do
                   (loop for c2 in chains
                         unless (eq c1 c2)
                           when (pair-touches-p (car (last c1)) (first c2))
                             do (nconc c1 c2)
                                (setf chains (delete c2 chains :test #'eq)
                                      changed t)
                                (return-from merge-pass)))))
      (nreverse chains))))

(defun %ref-handoff-chain (chain)
  "Given a chain of touching entries (US POS-START POS-END DIR COV-LO COV-HI TMPL),
gives each unheard span's coverage to the nearest heard span in the chain,
earlier output first. Returns (VALUES HEARD-ENTRIES UNHEARD-SLIVER)."
  (let* ((vec (coerce chain 'vector))
         (len (length vec))
         (heard-indices (loop for i below len when (first (aref vec i)) collect i)))
    (if (null heard-indices)
        ;; Whole chain unheard: collapse into one sliver at the first entry's position.
        (let* ((e0 (aref vec 0))
               (lo (reduce #'min chain :key #'fifth))
               (hi (reduce #'max chain :key #'sixth)))
          (values nil (list (second e0) (fourth e0) lo hi (seventh e0))))
        (let ((cov-lo (make-array len))
              (cov-hi (make-array len)))
          (dotimes (i len)
            (setf (aref cov-lo i) (fifth (aref vec i))
                  (aref cov-hi i) (sixth (aref vec i))))
          (dotimes (i len)
            (unless (first (aref vec i))
              ;; Nearest heard index in the chain; ties go to earlier output first.
              (let ((best nil) (best-dist most-positive-fixnum) (best-out most-positive-fixnum))
                (dolist (h heard-indices)
                  (let ((d (abs (- h i)))
                        (out-s (second (aref vec h))))
                    (when (or (< d best-dist)
                              (and (= d best-dist) (< out-s best-out)))
                      (setf best h best-dist d best-out out-s))))
                (setf (aref cov-lo best) (min (aref cov-lo best) (fifth (aref vec i)))
                      (aref cov-hi best) (max (aref cov-hi best) (sixth (aref vec i)))))))
          (values (loop for h in heard-indices
                        for e = (aref vec h)
                        collect (list (first e) (fourth e) (aref cov-lo h) (aref cov-hi h) (seventh e)))
                  nil)))))

(defun ref-arrange (frames channels parts)
  "Builds a model from PARTS, each a plist: :MODEL, :A and :B (the source span),
:OUT-FRAMES (output span length, default (- B A)), :AT (output frame), :REV,
:LAYER (default 0), :ROUTE (function from output channel to a list of source
channels, or :NONE), :KINDS (kinds that follow)."
  (let ((out (ref-new frames channels))
        (tag (gensym "MIX"))
        (layer-entries (make-hash-table :test #'equal)))
    ;; 1. Collect per-(layer, channel, ann, copy) entries across all parts so
    ;;    empty-span hand-off crosses segment boundaries too.
    (dolist (part parts)
      (destructuring-bind (&key model (a 0) (b (ref-frames model)) out-frames (at 0) rev (layer 0)
                             (route #'list) (kinds '(:region :label :loop :mark)))
          part
        (let* ((in-len (- b a))
               (olen (or out-frames in-len))
               (flip (and rev (> olen 1))))
          (when (and (plusp in-len) (plusp olen))
            (let ((inv-ratio (/ in-len olen))
                  (x-of (make-array olen))
                  (src-of (make-array olen)))
              ;; Direct x(u) sampling; both forward and reversed use (floor x(u)),
              ;; so regions mirror like marks at exact 1/2 ties.
              (dotimes (u olen)
                (let ((x (if rev
                             (- b (* (+ u 1/2) inv-ratio))
                             (+ a (* (+ u 1/2) inv-ratio)))))
                  (setf (aref x-of u) x
                        (aref src-of u) (floor x))))
              (dotimes (c channels)
                (let ((sources (funcall route c)))
                  (unless (eq sources :none)
                    (dolist (sc sources)
                      ;; Collect cell spans from [a, b).
                      (let ((by-key (%ref-extract-spans (aref (ref-cells model) sc) a b kinds)))
                        (maphash
                         (lambda (key spans)
                           (dolist (sp spans)
                             (destructuring-bind (s-a s-b dir cs ce tmpl) sp
                               (let* ((out-dir (if flip (- dir) dir))
                                      (us (loop for u below olen
                                                for src = (aref src-of u)
                                                when (and (<= s-a src) (< src s-b))
                                                  collect (+ at u)))
                                      (out-start (if us
                                                     (first us)
                                                     (+ at (if rev
                                                               (or (loop for u below olen
                                                                         when (< (aref x-of u) s-b)
                                                                           return u)
                                                                   olen)
                                                               (or (loop for u below olen
                                                                         when (>= (aref x-of u) s-a)
                                                                           return u)
                                                                   olen)))))
                                      (out-end (if us (1+ (car (last us))) out-start))
                                      (bucket (list layer c (car key) (cdr key))))
                                 (push (list us out-start out-end out-dir cs ce tmpl)
                                       (gethash bucket layer-entries))))))
                         by-key))
                      ;; Collect zero-length loop slivers from [a, b].
                      (dolist (sl (ref-slivers model))
                        (destructuring-bind (ann copy dir cs ce pos sl-ch inst name) sl
                          (when (and (member (ann-kind ann) kinds)
                                     (member sc sl-ch)
                                     (<= a pos b)
                                     (or (< pos b) (= pos b (ref-frames model))))
                            (let* ((out-dir (if flip (- dir) dir))
                                   (to (if (= pos b (ref-frames model))
                                           (if rev at (+ at olen))
                                           (+ at (%ref-find-point x-of olen rev pos))))
                                   (tmpl (make-cell :ann ann :copy copy :dir dir
                                                    :cov-lo cs :cov-hi ce :inst inst :name name))
                                   (bucket (list layer c ann copy)))
                              (push (list nil to to out-dir cs ce tmpl)
                                    (gethash bucket layer-entries))))))))))
              ;; Derive marks by searching x(u) frame by frame (no formulas from src/).
              (loop for (ann pos from) in (ref-points model)
                    for to = (cond ((and (<= a pos) (< pos b))
                                    (+ at (%ref-find-point x-of olen rev pos)))
                                   ((and (= pos b (ref-frames model)) (< a b))
                                    (if rev at (+ at olen))))
                    for reached = (loop for c below channels
                                        for sources = (funcall route c)
                                        when (and (listp sources) (intersection sources from))
                                          collect c)
                    when (and to reached (member (ann-kind ann) kinds))
                      do (let ((there (find-if (lambda (p) (and (eq ann (first p)) (= to (second p))))
                                               (ref-points out))))
                           (if there
                               (setf (third there) (sort (union reached (third there)) #'<))
                               (push (list ann to reached) (ref-points out))))))))))
    ;; 2. Run the chain hand-off rule per (layer, channel, ann, copy), then spread
    ;;    coverage evenly across each heard span's output frames.
    (maphash
     (lambda (bucket entries)
       (destructuring-bind (layer c ann copy) bucket
         (declare (ignore ann copy))
         (dolist (chain (%ref-chain-entries (nreverse entries)))
           (multiple-value-bind (heard sliver) (%ref-handoff-chain chain)
             (dolist (em heard)
               (destructuring-bind (us out-dir cs ce tmpl) em
                 (let* ((k (length us))
                        (w (/ (- ce cs) k)))
                   (loop for i in us
                         for idx from 0
                         for c-lo = (if (plusp out-dir)
                                        (+ cs (* idx w))
                                        (- ce (* (1+ idx) w)))
                         for c-hi = (if (plusp out-dir)
                                        (+ cs (* (1+ idx) w))
                                        (- ce (* idx w)))
                         do (let ((new (copy-cell tmpl)))
                              (setf (cell-dir new) out-dir
                                    (cell-cov-lo new) c-lo
                                    (cell-cov-hi new) c-hi)
                              (when (plusp layer)
                                (setf (cell-copy new) (list tag layer (cell-copy tmpl))))
                              (pushnew new (aref (aref (ref-cells out) c) i)
                                       :test #'equalp))))))
             (when (and sliver (eq :loop (ann-kind (cell-ann (fifth sliver)))))
               (destructuring-bind (pos out-dir cs ce tmpl) sliver
                 (let ((new-copy (if (plusp layer) (list tag layer (cell-copy tmpl)) (cell-copy tmpl))))
                   (push (list (cell-ann tmpl) new-copy out-dir cs ce pos (list c)
                               (cell-inst tmpl) (cell-name tmpl))
                         (ref-slivers out)))))))))
     layer-entries)
    out))

(defun ref-separate-channels (m kinds &key spread)
  "Gives runs of KINDS that aren't on the lowest channel their annotation reaches
a copy of their own, so that they can share a channel. With SPREAD, puts every
such run on all channels."
  (let ((new-copy (make-hash-table :test #'eq))
        (tag (gensym "CHANNEL"))
        (runs (loop for kind in kinds append (ref-runs m kind))))
    (dolist (run runs)
      (let ((lowest (if (fourth run) (reduce #'min (fourth run)) 0))
            (base (loop for other in runs
                        when (and (eq (first run) (first other))
                                  (equal (cell-copy (first (fifth run))) (cell-copy (first (fifth other)))))
                          minimize (if (fourth other) (reduce #'min (fourth other)) 0))))
        (dolist (cell (fifth run))
          (setf (gethash cell new-copy)
                (if (= lowest base) (cell-copy cell) (list tag lowest (cell-copy cell)))))))
    (flet ((rename (cell)
             (let ((new (copy-cell cell)))
               (setf (cell-copy new) (gethash cell new-copy (cell-copy cell)))
               new)))
      (ref-map-cells
       m (lambda (c i cells)
           (declare (ignore c))
           (let ((result (mapcar #'rename cells)))
             (when spread
               (dotimes (other (ref-channels m))
                 (dolist (cell (aref (aref (ref-cells m) other) i))
                   (when (member (ann-kind (cell-ann cell)) kinds)
                     (pushnew (rename cell) result :test #'equalp)))))
             result))))))

(defun ref-spread (m)
  "Labels, loops and marks reach every channel once an edit is over."
  (let ((new (ref-separate-channels m '(:label :loop) :spread t)))
    (setf (ref-points new)
          (loop for (ann pos channels) in (ref-points m)
                collect (list ann pos (if (eq (ann-kind ann) :region) channels (ref-all-channels m))))
          (ref-slivers new)
          (loop for (ann copy dir cs ce pos channels inst name) in (ref-slivers m)
                collect (list ann copy dir cs ce pos (ref-all-channels m) inst name)))
    new))

(defun ref-copy-depth (run)
  "How many times RUN was made a separate copy."
  (loop for copy = (cell-copy (first (fifth run))) then (third copy) while copy count t))

(defun ref-settle (m occurrences by-name)
  "Returns M ready for the next edit, and the OCCURRENCES of which no whole loop
is left. BY-NAME, a loop that several SOURCES have is one loop."
  (let ((new-name (make-hash-table :test #'eq))
        (used '())
        (alive '()))
    ;; The first whole one keeps the name. Of two at one place, that's the original,
    ;; not a copy mixed in with it.
    (dolist (run (stable-sort (stable-sort (ref-runs m :loop) #'< :key #'ref-copy-depth)
                              #'< :key #'second))
      (when (ref-whole-loop-p run)
        (let ((name (cell-name (first (fifth run)))))
          (when (member name used) (setf name (gensym "LOOP")))
          (push name used)
          (dolist (cell (fifth run))
            (setf (gethash cell new-name) name)
            (dolist (occ (cell-inst cell)) (pushnew occ alive :test #'eq))))))
    (values (ref-map-cells m (lambda (c i cells)
                               (declare (ignore c i))
                               (loop for cell in cells
                                     collect (let ((new (copy-cell cell)))
                                               (setf (cell-inst new) nil
                                                     (cell-name new) (gethash cell new-name (cell-name cell)))
                                               new))))
            (if by-name
                (remove-duplicates
                 (remove-if (lambda (occ) (member (third occ) alive :key #'third)) occurrences)
                 :key #'third :from-end t)
                (remove-if (lambda (occ) (member occ alive :test #'eq)) occurrences)))))

(defun ref-edit (sources builder &key by-name)
  "One top-level edit. BUILDER gets the tagged SOURCES and returns the new model.
Returns (VALUES MODEL LOST-LOOPS). A region operation, whatever its function
does, is one edit in which loops count BY-NAME."
  (let ((occurrences '()) (tagged '()))
    (dolist (m sources)
      (multiple-value-bind (new occs) (ref-tag-loops m)
        (push new tagged)
        (setf occurrences (append occurrences occs))))
    (multiple-value-bind (m lost) (ref-settle (apply builder (nreverse tagged)) occurrences by-name)
      (values (ref-spread m) (loop for (start end) in lost collect (list start end))))))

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

(define-test scale-heavy-reference-model-tests
  :parent nami-sound/tests
  ;; Scale-heavy chains (scale, region-scale, cut, reverse, split-scale-rejoin)
  ;; across multiple seeds match the independent model with 0 mismatches.
  (dolist (seed '(20261225 20261226 20261227))
    (multiple-value-bind (mismatches steps) (run-scale-heavy-chains 150 seed)
      (is equal '() (subseq mismatches 0 (min 3 (length mismatches))))
      (true (> steps 400)))))
