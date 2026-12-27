(in-package #:nami-sound/tests)

;;;; Long checks of how regions, labels, marks and loops follow edits, run by hand with
;;;; lisp/sound/test.sh stress:
;;;;
;;;;   model SEED           random chains of edits against the reference model
;;;;   log SEED FILE        one line for each version that random chains make
;;;;   compare OLD NEW      two logs, from two versions of the code
;;;;   timing               how long single edits take, and what they allocate
;;;;
;;;; To compare two versions of the code, log the same SEED with both. The chains don't
;;;; depend on the code, so the logs hold the same versions line by line. A log also has
;;;; what the model can't judge: the order of annotations, copies, names, metadata, segment
;;;; maps, regions on the silent outputs of a remix, and all but the loops of region functions
;;;; that use other sounds than the one they edit.

(defparameter *processes* 7)
(defparameter *seeds* 14 "How many seeds, from the one given on, a MODEL or LOG run uses.")

;;; Generators of chains
;;;
;;; A chain function makes one chain from RNG and calls (VISIT EDIT VERSION WARNINGS
;;; MISMATCHES) for the sound it starts with, where EDIT is NIL, and after each edit. The
;;; edits depend only on the model, and on the sizes and channel counts of the sounds, and
;;; the chain goes on after a mismatch.

(defun edit-chain-visitor (visit)
  "VISIT, as RUN-EDIT-CHAIN calls it."
  (lambda (edit version lost warnings)
    (funcall visit edit version warnings (chain-mismatches version lost warnings))
    nil))

(defun piece-chain (rng visit region-functions)
  "A chain as in RUN-PIECE-CHAINS."
  (let* ((n (+ 3 (random 22 rng)))
         (channels (if (zerop (random (if (plusp region-functions) 2 4) rng)) 2 1)))
    (multiple-value-bind (s m) (random-small-pair n channels rng)
      (let ((original (make-version 's s m)))
        (funcall visit nil original '() (chain-mismatches original '() '()))
        (run-edit-chain original (+ 4 (random 9 rng))
                        (lambda (sizes) (random-piece-edit sizes rng :region-functions region-functions))
                        (edit-chain-visitor visit))))))

(defun channel-chain (rng visit region-functions)
  "A chain as in RUN-CHANNEL-CHAINS."
  (random-channel-chain rng region-functions
                        (lambda (original loops)
                          (declare (ignore loops))
                          (funcall visit nil original '() (chain-mismatches original '() '())))
                        (edit-chain-visitor visit)))

(defun random-mix-edit (sizes rng)
  "Like RANDOM-CHANNEL-EDIT, but a third of the edits are region functions that edit single
channels, or scale both to a few frames, and then mix them. That's where slivers that only
one channel has, or has more of, meet."
  (let ((stereo (loop for size in sizes for k from 0 when (= 2 (cdr size)) collect k)))
    (if (and stereo (zerop (random 3 rng)))
        (let* ((x (nth (random (length stereo) rng) stereo))
               (frames (car (nth x sizes)))
               (steps '()))
          (flet ((add (op &rest arguments) ; to what the step before made
                   (setf steps (append steps (list (list op (list (length steps)) arguments))))))
            (loop repeat (1+ (random 3 rng))
                  do (if (zerop (random 3 rng))
                         (add :scale (setf frames (1+ (random 8 rng))))
                         (let* ((a (random frames rng))
                                (b (+ a 1 (random (- frames a) rng)))
                                (only (list (random 2 rng))))
                           (add :edit-region a b only (random-steps (- b a) 2 rng 0 only)))))
            (add :blend)
            (when (zerop (random 2 rng)) (add :scale (1+ (random 24 rng)))))
          (list :edit-region (list x) (list nil nil nil steps)))
        (random-channel-edit sizes rng :region-functions 1))))

(defun mix-chain (rng visit)
  "A chain of 3 to 8 edits by RANDOM-MIX-EDIT on a stereo sound of 3 to 16 frames."
  (multiple-value-bind (s m) (random-small-pair (+ 3 (random 14 rng)) 2 rng)
    (let ((original (make-version 's s m)))
      (funcall visit nil original '() (chain-mismatches original '() '()))
      (run-edit-chain original (+ 3 (random 6 rng))
                      (lambda (sizes) (random-mix-edit sizes rng))
                      (edit-chain-visitor visit)))))

(defun random-loop-steps (frames rng)
  "Three or more steps for a region function that gets FRAMES frames of one channel: they
cut out parts, join and reverse them, and change no rate."
  (let ((lengths (list frames)) (steps '()))
    (flet ((any () (random (length lengths) rng))
           (add (op sources arguments length)
             (setf steps (append steps (list (list op sources arguments)))
                   lengths (append lengths (list length)))))
      (loop with count = (+ 3 (random 5 rng))
            while (< (length steps) count)
            do (let* ((x (if (zerop (random 2 rng)) (1- (length lengths)) (any)))
                      (y (any))
                      (n (nth x lengths))
                      (joined (+ n (nth y lengths)))
                      (a (random n rng))
                      (b (+ a 1 (random (- n a) rng))))
                 (case (random 8 rng)
                   ((0 1 2) (add :trim (list x) (list a b) (- b a)))
                   ((3 4 5) (when (<= joined 48) (add :join (list x y) '() joined)))
                   (t (add :reverse (list x) '() n))))))
    steps))

(defun random-loop-edit (sizes rng)
  "An edit as RANDOM-PIECE-EDIT returns, for one channel: a region function of
RANDOM-LOOP-STEPS in half of the cases, or one that joins, reverses or replaces parts."
  (let* ((count (length sizes))
         (x (if (zerop (random 2 rng)) (1- count) (random count rng)))
         (y (random count rng))
         (n (car (nth x sizes)))
         (a (random n rng))
         (b (+ a 1 (random (- n a) rng))))
    (flet ((edit (op sources &rest arguments)
             (when (<= (loop for k in sources sum (car (nth k sizes))) 48) (list op sources arguments))))
      (case (random 8 rng)
        (0 (edit :join (list x y)))
        (1 (edit :repeat (list x)))
        (2 (edit :reverse (list x)))
        (3 (edit :replace-region (list x y) a b))
        ((4 5) (edit :edit-region (list x) nil nil nil (random-loop-steps n rng)))
        (t (edit :edit-region (list x) a b nil (random-loop-steps (- b a) rng)))))))

(defun loop-chain (rng visit)
  "A chain of 4 to 9 edits by RANDOM-LOOP-EDIT on a loop of 2 or 3 frames and that loop
twice. So few cuts are possible that parts of different copies of a loop often fit together:
which loop is which, and which are lost, is then hard to tell."
  (let* ((n (+ 2 (random 2 rng)))
         (original (make-version 's (dither-tpdf (looped-sound n (list 0 n)) :bits 16)
                                 (ref-add (ref-new n) :loop :loop 0 n))))
    (funcall visit nil original '() (chain-mismatches original '() '()))
    (run-edit-chain original (+ 4 (random 6 rng))
                    (lambda (sizes)
                      (if (rest sizes) (random-loop-edit sizes rng) (list :repeat '(0) '())))
                    (edit-chain-visitor visit))))

(defun visit-pair (visit name s m lost warnings &optional (exactness :unknown))
  "Calls VISIT for the edit called NAME, which made sound S and model M. S should be exact
at EXACTNESS bits, or at no depth if that's NIL."
  (let* ((version (make-version name s m))
         (exact-bits (nami-sound::sound-exact-pcm-bits s))
         ;; VERSION-MISMATCHES would go by the recipe, and there's none.
         (mismatches (remove :exactness (version-mismatches version lost warnings) :key #'first)))
    (funcall visit name version warnings
             (if (or (eq exactness :unknown) (eql exactness exact-bits))
                 mismatches
                 (append mismatches (list (list :exactness :expected exactness :got exact-bits)))))))

(defun check-region-counts-agree (s m)
  "RANDOM-STEP chooses other edits once a sound has 30 regions. While the code and the model
are on the same side of that, its choice is the model's too. If not, signals an error, which
ends the chain: from here on, it would depend on the code."
  (let ((code (length (sound-regions s))) (model (length (ref-view m :region))))
    (unless (eq (< code 30) (< model 30))
      (error "The code has ~D regions and the model ~D, so the next edit would depend on the code."
             code model))))

(defun reference-chain (rng visit)
  "A chain as in RUN-REFERENCE-CHAINS."
  (let ((bits (if (zerop (random 2 rng)) 16 8)) (kept t))
    (multiple-value-bind (s m)
        (random-annotated-pair (+ 80 (random 60 rng)) (1+ (random 2 rng)) rng bits)
      (visit-pair visit nil s m '() '() bits)
      (let ((older (list (cons s m))))
        (dotimes (step (+ 3 (random 5 rng)))
          (when (> (sound-frames s) 20)
            (check-region-counts-agree s m)
            (multiple-value-bind (new-s new-m lost warnings step-kept name)
                (random-step s m older rng)
              (when new-s
                (setf s new-s m new-m kept (and kept step-kept))
                (push (cons s m) older)
                (visit-pair visit name s m lost warnings (if kept bits :unknown))))))))))

(defun scale-heavy-chain (rng visit)
  "A chain as in RUN-SCALE-HEAVY-CHAINS."
  (multiple-value-bind (s m) (random-annotated-pair (+ 80 (random 60 rng)) (1+ (random 2 rng)) rng 16)
    (visit-pair visit nil s m '() '())
    (dotimes (step (+ 4 (random 6 rng)))
      (multiple-value-bind (new-s new-m lost warnings name) (random-scale-heavy-step s m rng)
        (when new-s
          (setf s new-s m new-m)
          (visit-pair visit name s m lost warnings))))))

(defun real-operation-chain (rng visit)
  "A chain as in S1B-REAL-OPS-REFERENCE-MODEL-TESTS: resampling, stretching, limiting and
so on, among cuts and reversals."
  (multiple-value-bind (s m) (random-annotated-pair (+ 80 (random 60 rng)) (1+ (random 2 rng)) rng 16)
    (setf s (muffling (dither-noise-shaped s :bits 16)))
    (visit-pair visit nil s m '() '() 16)
    (dotimes (step (+ 5 (random 5 rng)))
      (multiple-value-bind (new-s new-m lost warnings name exactness)
          (%random-real-s1b-step s m rng)
        (when new-s
          (setf s new-s m new-m)
          (visit-pair visit name s m lost warnings
                      (ecase exactness ((t) nil) (:sets-16 16) ((nil) :unknown))))))))

;;; Silent outputs
;;;
;;; On an output that a remix leaves silent, the model has no region. The code keeps those
;;; that have no list of channels. So on such a channel, and on any that later has some of it,
;;; the model doesn't judge regions. COMPARE does: they have to stay as the old code has them.
;;;
;;; What's on a silent channel still matters on the others: a mix that adds channels looks at
;;; all of them, to tell which copies of a region need a name of their own. So REMIXED-MODEL
;;; puts the regions there that the code keeps.

(defvar *silent-channels* nil
  "NIL, or in SILENT-CHAIN a table from each model to two lists: its channels that are silent
outputs, or have something of one in them, on which the model doesn't judge regions; and the
numbers of its regions that were added with a list of channels since the last other edit.")

(defun silent-channels (m)
  (and *silent-channels* (first (gethash m *silent-channels*))))

(defun listed-regions (m)
  (second (gethash m *silent-channels*)))

(defun note-channels (m silent &optional listed)
  "Returns M, after noting its silent channels and LISTED regions."
  (setf (gethash m *silent-channels*) (list (sort (remove-duplicates silent) #'<) listed))
  m)

(defun note-as (m sources &optional (follow #'identity))
  "Returns M, after noting for it the silent channels of the models SOURCES, put together.
FOLLOW gets each source's, and returns those of M."
  (note-channels m (loop for source in sources append (funcall follow (silent-channels source)))))

(defun add-listed-region (m name a b channels)
  "Adds a region to the model M as REF-ADD does, and notes it if it has a list of CHANNELS."
  (note-channels (ref-add m :region name a b :channels channels) (silent-channels m)
                 (append (when channels (list *ann-count*)) (listed-regions m))))

(defun silent-chain-sound (op sounds arguments)
  "Applies the edit OP to SOUNDS: one of PIECE-SOUND's, or :REMIX with a list of the source
channels for each output, or :REGION with a name, start, end and list of channels."
  (let ((x (first sounds)))
    (case op
      (:remix (remix x (loop for row in arguments
                             collect (loop for c below (sound-channels x)
                                           collect (cond ((not (member c row)) 0) ((rest row) 0.3d0) (t 1))))))
      (:region (destructuring-bind (name a b channels) arguments
                 (add-region x name (fr a) (fr b) :channels channels)))
      (:edit-region (destructuring-bind (a b only steps) arguments
                      (declare (ignore only))
                      (apply-to-region x (when a (span a b))
                                       (lambda (sub) (run-steps sub steps #'silent-chain-sound (when a x)))
                                       :crossfade 0)))
      (t (piece-sound op sounds arguments)))))

(defun kept-in-silence (lanes i listed)
  "Copies of the cells, or slivers, at I in LANES that the code keeps on a silent output: those
of regions that aren't LISTED and are one thing on every channel, not scaled for each apart."
  (loop for cell in (aref (aref lanes 0) i)
        when (and (eq :region (ann-kind (cell-ann cell)))
                  (not (member (ann-id (cell-ann cell)) listed))
                  (every (lambda (lane)
                           (find-if (lambda (other)
                                      (and (same-audio-p cell other)
                                           (equal (cell-stretch cell) (cell-stretch other))))
                                    (aref lane i)))
                         lanes))
          collect (copy-cell cell)))

(defun separate-mixed-channels (m rows)
  "The model M with a separate copy for each region that a remix to ROWS mixes with another
copy of it, as REF-SEPARATE-CHANNELS makes them.
The spec tracks each overlapping copy made by a mix separately, and else a region goes on while
its source moves on. Only channels that are added together overlap. So a run or a sliver that is
on none of these keeps its copy: passing its channel on alone doesn't end the region.
One that is on a mixed channel gets the new copy on every output, also on one that has its
channel alone. There the region should go on by that rule, but the code ends it too, so this
hides that. If such an output kept the old copy, a later mix would take the two for different."
  (let ((mixed (loop for row in rows when (rest row) append row))
        (kept (make-hash-table :test #'eq))) ; the cells that keep their copy
    (loop for (nil nil nil channels cells) in (ref-runs m :region)
          unless (intersection (or channels (ref-all-channels m)) mixed)
            do (dolist (cell cells) (setf (gethash cell kept) t)))
    ;; Of slivers alike at one boundary, the first on one channel is the first on another.
    (flet ((alike (cell cells) (remove-if-not (lambda (other) (same-audio-p cell other)) cells)))
      (loop for gaps across (ref-gaps m)
            do (loop for cells across gaps
                     for p from 0
                     do (loop for cell in cells
                              for nth = (position cell (alike cell cells) :test #'eq)
                              unless (loop for c in mixed
                                             thereis (nthcdr nth (alike cell (aref (aref (ref-gaps m) c) p))))
                                do (setf (gethash cell kept) t)))))
    (flet ((in (lanes)
             (lambda (c i cells)
               (loop for cell in (aref (aref lanes c) i)
                     for separate in cells
                     collect (if (gethash cell kept) cell separate)))))
      (ref-map-cells (ref-separate-channels m '(:region)) (in (ref-cells m)) (in (ref-gaps m))))))

(defun remixed-model (x rows)
  "The model X after a remix to ROWS, a list of the source channels for each output."
  (let* ((from (separate-mixed-channels x rows))
         (new (ref-arrange (ref-frames x) (length rows)
                           (list (list :model from :kinds '(:region) :route (lambda (c) (nth c rows)))
                                 ;; The others are the whole sound's, so any channel has them all.
                                 (list :model x :kinds '(:label :loop :mark)
                                       :route (constantly '(0)))))))
    (flet ((add-kept (lane lanes)
             (dotimes (i (length lane))
               (setf (aref lane i) (append (kept-in-silence lanes i (listed-regions x))
                                           (aref lane i))))))
      (loop for row in rows
            for c from 0
            unless row
              do (add-kept (aref (ref-cells new) c) (ref-cells from))
                 (add-kept (aref (ref-gaps new) c) (ref-gaps from))))
    (note-as new (list x)
             (lambda (channels)
               (loop for row in rows
                     for c from 0
                     when (or (null row) (intersection row channels)) collect c)))))

(defun silent-chain-model (op models arguments)
  "The same as SILENT-CHAIN-SOUND for MODELS. Notes the channels of what it returns."
  (let ((x (first models)))
    (case op
      (:remix (remixed-model x arguments))
      (:region (destructuring-bind (name a b channels) arguments
                 (add-listed-region x name a b channels)))
      (:edit-region
       (destructuring-bind (a b only steps) arguments
         (declare (ignore only))
         (if a
             (let ((middle (run-steps (note-as (ref-slice x a b) models) steps #'silent-chain-model x)))
               (note-as (ref-replace x a b middle) (list x middle)))
             (run-steps x steps #'silent-chain-model))))
      (:split (note-as (piece-model op models arguments) models
                       (lambda (channels) (when (member (first arguments) channels) (list 0)))))
      (:merge (note-channels (piece-model op models arguments)
                             (loop for m in models
                                   for first = 0 then (+ first count)
                                   for count = (ref-channels m)
                                   append (loop for c in (silent-channels m) collect (+ first c)))))
      (t (note-as (piece-model op models arguments) models)))))

(defun silent-chain-size (op sizes arguments)
  "The (FRAMES . CHANNELS) of what the edit OP makes of versions with SIZES."
  (case op
    (:remix (cons (car (first sizes)) (length arguments)))
    (:region (first sizes))
    (:edit-region (destructuring-bind (a b only steps) arguments
                    (declare (ignore only))
                    (destructuring-bind (frames . channels) (first sizes)
                      (let ((new (run-steps (cons (if a (- b a) frames) channels) steps #'silent-chain-size)))
                        (if a (cons (+ (- frames (- b a)) (car new)) channels) new)))))
    (t (cons (piece-frames op (mapcar #'car sizes) arguments)
             (piece-channels op (mapcar #'cdr sizes))))))

(defun apply-silent-chain-edit (op versions arguments)
  "Like APPLY-PIECE-EDIT, for the edits of SILENT-CHAIN."
  (let ((used (remove-duplicates versions)) (sounds-made (list :sounds)) (models-made (list :models))
        (made nil))
    (multiple-value-bind (s warnings)
        (collecting-warnings (let ((*made* sounds-made))
                               (silent-chain-sound op (mapcar #'version-sound versions) arguments)))
      (multiple-value-bind (m lost)
          (ref-edit (mapcar #'version-model used)
                    (lambda (&rest models)
                      (loop for m in models
                            for version in used
                            for noted = (version-model version)
                            do (note-channels m (silent-channels noted) (listed-regions noted)))
                      (let ((*made* models-made))
                        (setf made (silent-chain-model op (loop for version in versions
                                                                collect (nth (position version used) models))
                                                       arguments))))
                    :by-name (eq op :edit-region))
        ;; Any other edit writes a list of every channel as NIL.
        (note-channels m (silent-channels made) (when (eq op :region) (listed-regions made)))
        (let ((inside (versions-inside op versions arguments s (rest sounds-made) (rest models-made))))
          (loop for (what nil model) in inside
                do (destructuring-bind (made . parent)
                       (if (consp what)
                           (nth (second what) (reverse (rest models-made)))
                           (second models-made))
                     (note-as model (list (cond ((and (consp what) (eq :made (first what))) made)
                                                ;; Undo gets back to what the step was applied to, or
                                                ;; the edit, if it was to a part.
                                                ((or (consp what) (whole-sound-function-p op arguments)) parent)
                                                (t (version-model (first versions))))))))
          (values (make-version 'made s m inside) lost warnings))))))

(defun judged-regions (version)
  "Returns (VALUES EXPECTED GOT), what the model and the sound of VERSION have as regions on
each channel that the model judges: (CHANNEL NAME START END TEXT FRAMES) for each, as in
SPAN-FRAMES."
  (let* ((s (version-sound version)) (m (version-model version))
         (judged (set-difference (ref-all-channels m) (silent-channels m))))
    (values
     (sort-rows (loop for c in judged
                      append (loop for (ann nil start end nil cells) in (ref-channel-runs m c :region)
                                   collect (list c (ann-name ann) start end (ann-text ann) (cell-frames cells)))))
     (sort-rows (loop for r in (sound-regions s)
                      for start = (region-start r) and end = (region-end r)
                      append (loop for c in (or (region-channels r) (ref-all-channels m))
                                   when (member c judged)
                                     collect (list c (region-name r) start end (region-text r)
                                                   (span-frames (nami-sound::region-spans r)
                                                                (- end start)))))))))

(defvar *judged-channels* nil
  "NIL, or (JUDGED . ALL): on how many channels of the versions of SILENT-CHAIN the model judged
regions, and how many channels they had.")

(defun silent-chain-mismatches (version lost warnings)
  "VERSION-MISMATCHES, with regions compared channel by channel and only where the model
judges them, and without exactness, which a mix loses. So whether one region or several are on
some channels isn't judged here, only what is on each."
  (when *judged-channels*
    (let* ((m (version-model version)) (all (ref-channels m)))
      (incf (car *judged-channels*) (- all (length (silent-channels m))))
      (incf (cdr *judged-channels*) all)))
  (append
   (remove-if (lambda (key) (or (member key '(:exactness :region))
                                (and (consp key) (eq :region (second key)))))
              (version-mismatches (make-version nil (version-sound version) (version-model version)
                                                (version-inside version))
                                  lost warnings)
              :key #'first)
   (loop for (what sound model) in (cons (list nil (version-sound version) (version-model version))
                                         (version-inside version))
         for (expected got) = (loop for rows in (multiple-value-list
                                                 (judged-regions (make-version what sound model)))
                                    collect (mapcar (lambda (row) (subseq row 0 5)) rows))
         unless (equal expected got)
           collect (list (if what (list what :region) :region) :expected expected :got got))))

(defun random-channel-list (channels rng)
  "Some of CHANNELS channels in order, at least one and maybe all."
  (let ((left (loop for c below channels collect c)))
    (loop repeat (random channels rng)
          do (setf left (remove (nth (random (length left) rng) left) left)))
    left))

(defun random-silent-step (sizes rng)
  "An edit as RANDOM-PIECE-EDIT returns, or NIL. A third of them are remixes, in which a third
of the outputs are silent."
  (let* ((count (length sizes))
         (x (if (zerop (random 3 rng)) (random count rng) (1- count))))
    (destructuring-bind (n . channels) (nth x sizes)
      (let* ((a (random n rng)) (b (+ a 1 (random (- n a) rng))))
        (flet ((edit (op sources &rest arguments) (list op sources arguments))
               (any (test)              ; another version, or this one, whose size passes TEST
                 (let ((those (loop for size in sizes for k from 0 when (funcall test size) collect k)))
                   (nth (random (length those) rng) those))))
          (case (random 18 rng)
            ((0 1 2 3 4 5)
             (list :remix (list x)
                   (loop repeat (1+ (random 4 rng))
                         collect (case (random 3 rng)
                                   (0 '())
                                   (1 (list (random channels rng)))
                                   (t (random-channel-list channels rng))))))
            ((6 7 8) (let ((y (any (lambda (size) (= channels (cdr size))))))
                       (when (<= (+ n (car (nth y sizes))) 32) (edit :join (list x y)))))
            ((9 10) (let ((y (any (lambda (size) (= n (car size))))))
                      (when (<= (+ channels (cdr (nth y sizes))) 4) (edit :merge (list x y)))))
            (11 (edit :split (list x) (random channels rng)))
            (12 (edit :trim (list x) a b))
            (13 (edit :reverse (list x)))
            (14 (edit :scale (list x) (1+ (random 8 rng))))
            (15 (edit :scale-region (list x) a b (1+ (random 3 rng))))
            (16 (edit :region (list x) :new a b
                      (when (plusp (random 3 rng)) (random-channel-list channels rng))))
            (t (let ((y (any (lambda (size) (= channels (cdr size))))))
                 (edit :overlay (list x y) (random (1+ n) rng))))))))))

(defun random-silent-steps (size rng)
  "Two or more steps for a region function that gets a piece of SIZE, by RANDOM-SILENT-STEP.
In a third of the cases, each channel is first scaled by itself and all merged again."
  (let ((sizes (list size)) (steps '()))
    (flet ((add (step)
             (destructuring-bind (op sources arguments) step
               (setf steps (append steps (list step))
                     sizes (append sizes (list (silent-chain-size op (loop for k in sources collect (nth k sizes))
                                                                  arguments)))))
             (1- (length sizes))))
      (when (and (> (cdr size) 1) (zerop (random 3 rng)))
        (let ((frames (1+ (random 8 rng))))
          (add (list :merge (loop for c below (cdr size)
                                  collect (add (list :scale (list (add (list :split '(0) (list c))))
                                                     (list frames))))
                     '()))))
      (loop repeat (+ 2 (random 5 rng))
            do (let ((step (random-silent-step sizes rng))) (when step (add step)))))
    (or steps (list (list :reverse '(0) '())))))

(defun random-silent-edit (sizes rng)
  "An edit as RANDOM-SILENT-STEP returns, or in half of the cases a region function of
RANDOM-SILENT-STEPS, mostly on the whole sound."
  (if (zerop (random 2 rng))
      (random-silent-step sizes rng)
      (let* ((x (random (length sizes) rng)) (size (nth x sizes)) (n (car size))
             (a (random n rng)) (b (+ a 1 (random (- n a) rng)))
             (part-p (zerop (random 4 rng)))
             (steps (random-silent-steps (if part-p (cons (- b a) (cdr size)) size) rng)))
        ;; What replaces a part has as many channels as the sound.
        (when (or (not part-p)
                  (= (cdr size) (cdr (run-steps (cons (- b a) (cdr size)) steps #'silent-chain-size))))
          (list :edit-region (list x) (if part-p (list a b nil steps) (list nil nil nil steps)))))))

(defun silent-chain (rng visit)
  "A chain of 4 to 10 edits by RANDOM-SILENT-EDIT, on a sound of 3 to 10 frames and up to 4
channels, with regions with and without a list of channels."
  (let* ((*silent-channels* (make-hash-table :test #'eq))
         (channels (1+ (random 4 rng))) (n (+ 3 (random 8 rng))) (versions '()))
    (multiple-value-bind (s m) (random-small-pair n channels rng)
      ;; Its regions have no list of every channel.
      (note-channels m '())
      (loop for name in '(:some :others)
            for only = (random-channel-list channels rng)
            for start = (random n rng)
            for end = (+ start 1 (random (- n start) rng))
            do (setf s (add-region s name (fr start) (fr end) :channels only)
                     m (add-listed-region m name start end only)))
      (setf versions (list (make-version 's s m)))
      (funcall visit nil (first versions) '() (silent-chain-mismatches (first versions) '() '()))
      (loop repeat (+ 4 (random 7 rng))
            for edit = (random-silent-edit (loop for version in versions
                                                 for m = (version-model version)
                                                 collect (cons (ref-frames m) (ref-channels m)))
                                           rng)
            when edit
              do (destructuring-bind (op sources arguments) edit
                   (multiple-value-bind (new lost warnings)
                       (apply-silent-chain-edit op (loop for k in sources collect (nth k versions)) arguments)
                     (funcall visit edit new warnings (silent-chain-mismatches new lost warnings))
                     (setf versions (append versions (list new)))))))))

;;; Region functions that use other sounds
;;;
;;; The model takes every source of an edit for one that it edits, but a region function that
;;; uses other sounds edits only one. GUEST-MODEL makes one edit of it, so a MODEL run judges the
;;; loops of these chains, but not what else they do. COMPARE does: everything a user can see has to stay as the old code has it, in the same order, but for
;;; some warnings about loops of the other sounds, which JUDGED-WARNINGS judges. The sounds list
;;; their loops in any order, as files can.

(defparameter *same-steps*
  `((:gain ,(lambda (x) (gain x 0.5)))
    (:fade ,(lambda (x) (fade-in x (fr 1))))
    (:trim ,(lambda (x) (trim x (fr 0) (fr (sound-frames x)))))
    (:join ,(lambda (x) (join-sounds (list x))))
    (:remix ,(lambda (x) (remix x (if (= 1 (sound-channels x)) '((1.0d0)) '((1.0d0 0.0d0) (0.0d0 1.0d0))))))
    (:snapshot ,(lambda (x) (snapshot x :here)))
    (:add-region ,(lambda (x) (add-region x :new (fr 0) (fr 1))))
    (:add-mark ,(lambda (x) (add-mark x :new (fr 0))))
    (:add-label ,(lambda (x) (add-label x :new (fr 0))))
    (:remove-region ,(lambda (x) (if (sound-regions x) (remove-region x (first (sound-regions x))) x)))
    (:remove-mark ,(lambda (x) (if (sound-marks x) (remove-mark x (first (sound-marks x))) x)))
    (:remove-label ,(lambda (x) (if (sound-labels x) (remove-label x (first (sound-labels x))) x))))
  "Edits that leave every frame where it is.")

(defun run-guest-steps (pool steps apply)
  "What the last of STEPS makes. The sources of a step are numbers in POOL, which has the part
that the region function gets, the other sounds, and then what each step made."
  (dolist (step steps (first (last pool)))
    (destructuring-bind (op sources arguments) step
      (setf pool (append pool (list (funcall apply op (loop for k in sources collect (nth k pool))
                                             arguments)))))))

(defun guest-size (op sizes arguments)
  "The (FRAMES . CHANNELS) of what the edit OP makes of versions with SIZES."
  (case op
    (:same (first sizes))
    (:function (destructuring-bind (a b steps) arguments
                 (destructuring-bind ((frames . channels) . others) sizes
                   (let ((new (run-guest-steps (acons (if a (- b a) frames) channels others)
                                               steps #'guest-size)))
                     (if a (cons (+ (- frames (- b a)) (car new)) channels) new)))))
    (t (cons (piece-frames op (mapcar #'car sizes) arguments)
             (piece-channels op (mapcar #'cdr sizes))))))

(defvar *guest-versions* '() "All that an edit by GUEST-SOUND made so far, last first.")

(defun guest-sound (op sounds arguments)
  "Applies the edit OP to SOUNDS: one of PIECE-SOUND's, or :SAME with a name in *SAME-STEPS*, or
:FUNCTION, a region function on the first of SOUNDS that can use the others too, with its start
and end, or NIL for the whole sound, and its steps."
  (let ((made (case op
                (:same (funcall (second (assoc (first arguments) *same-steps*)) (first sounds)))
                (:function (destructuring-bind (a b steps) arguments
                             (apply-to-region (first sounds) (when a (span a b))
                                              (lambda (x)
                                                (run-guest-steps (cons x (rest sounds)) steps #'guest-sound))
                                              :crossfade 0)))
                (t (piece-sound op sounds arguments)))))
    (push made *guest-versions*)
    made))

(defun random-guest-edit (sizes rng depth)
  "An edit as RANDOM-PIECE-EDIT returns, for GUEST-SOUND, or NIL. Region functions are up to
DEPTH deep."
  (flet ((recent () (if (zerop (random 2 rng)) (1- (length sizes)) (random (length sizes) rng)))
         (size-of-edit (edit sizes)
           (destructuring-bind (op sources arguments) edit
             (guest-size op (loop for k in sources collect (nth k sizes)) arguments))))
    (let ((edit
            (case (random 10 rng)
              ((0 1) (list :same (list (recent))
                           (list (first (nth (random (length *same-steps*) rng) *same-steps*)))))
              ((2 3) (random-channel-edit sizes rng))
              ((4 5 6) (random-piece-edit sizes rng))
              (t (when (plusp depth)
                   (let ((x (recent)))
                     (destructuring-bind (n . channels) (nth x sizes)
                       (let* ((part-p (plusp (random 3 rng)))
                              (a (random n rng)) (b (+ a 1 (random (- n a) rng)))
                              (others (loop repeat (random 4 rng) collect (random (length sizes) rng)))
                              (pool (acons (if part-p (- b a) n) channels
                                           (loop for k in others collect (nth k sizes))))
                              (steps '()))
                         (loop repeat (1+ (random 7 rng))
                               for step = (random-guest-edit pool rng (1- depth))
                               do (when step
                                    (push step steps)
                                    (setf pool (append pool (list (size-of-edit step pool))))))
                         ;; What the function returns has as many channels as the sound.
                         (loop while (and steps (/= channels (cdr (first (last pool)))))
                               do (pop steps)
                                  (setf pool (butlast pool)))
                         (when steps
                           (list :function (cons x others)
                                 (list (when part-p a) (when part-p b) (reverse steps))))))))))))
      (when (and edit (<= 1 (car (size-of-edit edit sizes)) 60)) edit))))

(defun random-loop-list (frames rng)
  "What :LOOPS of a sound with FRAMES could be: up to 4 loops, or 15 to 20 in one of 8 cases, in
any order. In a third of the cases most have one start. Some have no length, or an extra key."
  (let ((loops (loop repeat (if (zerop (random 8 rng)) (+ 15 (random 6 rng)) (random 5 rng))
                     for a = (random frames rng) for b = (+ a 1 (random (- frames a) rng))
                     collect (append (list :mode (if (zerop (random 4 rng)) :backward :forward)
                                           :start a :end (if (zerop (random 12 rng)) a b)
                                           :count (random 3 rng))
                                     (when (zerop (random 12 rng)) (list :extra 1))))))
    (when (and loops (zerop (random 3 rng)))
      (let ((start (getf (first loops) :start)))
        (dolist (other (rest loops))
          (when (< start (getf other :end)) (setf (getf other :start) start)))))
    loops))

(defun random-guest-start (channels rng)
  "A sound of 3 to 22 frames with a region, a mark, a label and a RANDOM-LOOP-LIST."
  (let* ((n (+ 3 (random (if (zerop (random 4 rng)) 20 7) rng))) (loops (random-loop-list n rng)))
    (add-label (add-mark (add-region (make-sound-from-arrays
                                      (loop repeat channels collect (make-array n :initial-element 0.1d0))
                                      :sample-rate 1000 :format :f64
                                      :metadata (append (when loops (list :loops loops))
                                                        (list :bwf (list :time-reference 100) :note 1)))
                                     :r (fr 0) (fr 2))
                         :m (fr 1))
               :l (fr 1))))

(defun loops-in-a-file (sound)
  "The loops that a WAV file has after SOUND was written to it."
  (let ((path (make-temp-audio-path "stress" "wav")))
    (unwind-protect (muffling (write-sound sound path :format :wav)
                              (getf (sound-metadata (read-sound path)) :loops))
      (when (probe-file path) (delete-file path)))))

;;; What a region function that uses other sounds has to warn about. It loses a loop of another
;;; sound with the first step whose own version, settled as if the edit had stopped there, no
;;; longer has it whole.

(defun call-noting-versions (note thunk)
  "Calls THUNK, and NOTE with each version that an operation makes meanwhile, the sound that was
edited, and the segment map."
  (sb-int:encapsulate 'nami-sound::%derive-sound 'note
                      (lambda (function parent operation map &rest options)
                        (let ((made (apply function parent operation map options)))
                          (funcall note made parent map)
                          made)))
  (unwind-protect (funcall thunk)
    (sb-int:unencapsulate 'nami-sound::%derive-sound 'note)))

(defun numbered-loops (sounds)
  "Returns (VALUES COPIES NAMES): copies of SOUNDS whose whole loops have the numbers from 1 on as
their counts, and (NAME . NUMBER) for the first one with each name. A loop that's cut off has that
number of its name with a minus, or 0 if there's none."
  (let ((names '()) (number 0))
    (flet ((renumbered (sound function)
             (let ((copy (copy-structure sound)))
               (setf (slot-value copy 'nami-sound::loop-tracks)
                     (loop for track in (nami-sound::sound-loop-tracks sound)
                           for new = (copy-structure track)
                           do (setf (slot-value new 'nami-sound::count) (funcall function track))
                           collect new))
               copy)))
      (flet ((number-whole (track)
               (cond ((nami-sound::%whole-loop-p track)
                      (incf number)
                      (unless (assoc (nami-sound::loop-track-name track) names)
                        (push (cons (nami-sound::loop-track-name track) number) names))
                      number)
                     (t 0)))
             (number-rest (track)
               (if (nami-sound::%whole-loop-p track)
                   (nami-sound::loop-track-count track)
                   (- (or (cdr (assoc (nami-sound::loop-track-name track) names)) 0)))))
        (let ((copies (loop for sound in sounds collect (renumbered sound #'number-whole))))
          (values (loop for copy in copies collect (renumbered copy #'number-rest)) names))))))

(defun numbers-in-place (sound)
  "(NUMBER START END) for each whole loop of a version made of NUMBERED-LOOPS, as listed."
  (loop for track in (nami-sound::sound-loop-tracks sound)
        when (nami-sound::%whole-loop-p track)
          collect (list (nami-sound::loop-track-count track)
                        (nami-sound::loop-track-start track) (nami-sound::loop-track-end track))))

(defun order-of-placing (rows map rows-of)
  "ROWS, the NUMBERS-IN-PLACE of a version that MAP makes, in the order in which the step placed the
loops: by start, and those that start together as the segments play them, layer by layer. A segment
has them by where they start in its source, then in the source's order, which ROWS-OF gives, and
backwards if it plays backwards."
  (flet ((place (row)
           (destructuring-bind (number start end) row
             (declare (ignore end))
             (loop
               for layer in map and n from 0
               do (loop
                    for seg in (sort (copy-list layer) #'< :key #'nami-sound::pos-segment-out-start)
                    for k from 0
                    for out = (nami-sound::pos-segment-out-start seg)
                    for out-end = (nami-sound::pos-segment-out-end seg)
                    for in = (nami-sound::pos-segment-in-start seg)
                    for in-end = (nami-sound::pos-segment-in-end seg)
                    for source = (nami-sound::pos-segment-source seg)
                    for backwards-p = (nami-sound::%backward-p seg)
                    when (and source (<= out start) (< start out-end))
                      do (let* ((there (stable-sort (copy-list (funcall rows-of source)) #'<
                                                    :key (lambda (row) (max in (second row)))))
                                (nearest nil) (index nil))
                           ;; Of several copies in the source, it's the one that comes out here.
                           (loop for (other from to) in there and i from 0
                                 for at = (+ out (* (if backwards-p (- in-end to) (- from in))
                                                    (/ (- out-end out) (max 1 (- in-end in)))))
                                 when (and (= (abs other) (abs number))
                                           (or (null nearest) (< (abs (- at start)) nearest)))
                                   do (setf nearest (abs (- at start)) index i))
                           (when index
                             (return-from place (list start n k (if backwards-p (- index) index))))))
               finally (return (list start (length map) 0 0)))))
         (before-p (a b)
           (loop for x in a for y in b
                 when (/= x y) return (< x y))))
    (stable-sort (copy-list rows) #'before-p :key #'place)))

(defun loop-history (sounds arguments)
  "Which whole loops the versions have that the region function with ARGUMENTS makes of SOUNDS, for
EXPECTED-WARNINGS: (BEFORE STEPS RESULT). BEFORE has for each of SOUNDS, the edited one first, its
whole loops as (NUMBER START END NAME), as listed. NUMBER is the loop's own, and NAME is the number
of the first one here with its name: it's the same loop, in another version. STEPS has for each
version made (SOURCES . NUMBERS): what it's made from, and which whole loops it has. SOURCES are in
the order of the segment map, after the edited one if that isn't there. NUMBERS are in the
ORDER-OF-PLACING, or the source's order if the step leaves everything in place, as the code before
S1c had them. If the first piece of a loop is from one that was cut off before the edit, its number
is that one's name with a minus, or 0 if it isn't whole in any of SOUNDS. SOURCES and RESULT count
the versions from 0 on, first those of BEFORE. To see which loop is which, this makes the edit once
more, with NUMBERED-LOOPS, and reads the counts of each version."
  (let ((versions '()) (rows '()) (steps '()))
    (labels ((place (sound) (position sound versions))
             (rows-of (sound)
               ;; Silence that a step adds is no version of the edit's, but has no loops either.
               (if (place sound)
                   (nth (place sound) rows)
                   (assert (null (numbers-in-place sound)))))
             (add (sound its-rows)
               (setf versions (append versions (list sound)) rows (append rows (list its-rows))))
             (note (made parent map)
               (let* ((sources (adjoin parent (nami-sound::%map-sources map)))
                      (listed (numbers-in-place made))
                      (its-rows (if (and (nami-sound::%untouched-p parent map (sound-rate made))
                                         (equal (sort-rows listed) (sort-rows (rows-of parent))))
                                    (rows-of parent)
                                    (order-of-placing listed map #'rows-of))))
                 (mapc #'rows-of sources)
                 (push (cons (remove nil (mapcar #'place sources)) (mapcar #'first its-rows)) steps)
                 (add made its-rows))))
      (let ((distinct (remove-duplicates sounds :from-end t)))
        (multiple-value-bind (copies names) (numbered-loops distinct)
          (dolist (copy copies) (add copy (numbers-in-place copy)))
          (let* ((before (loop for copy in copies
                               collect (loop for track in (nami-sound::sound-loop-tracks copy)
                                             for name = (nami-sound::loop-track-name track)
                                             when (nami-sound::%whole-loop-p track)
                                               collect (list (nami-sound::loop-track-count track)
                                                             (nami-sound::loop-track-start track)
                                                             (nami-sound::loop-track-end track)
                                                             (cdr (assoc name names))))))
                 (from (loop for s in sounds collect (nth (position s distinct) copies)))
                 (result (call-noting-versions
                          #'note (lambda () (muffling (guest-sound :function from arguments))))))
            (list before (reverse steps) (place result))))))))

(defun expected-warnings (history)
  "What an edit with this LOOP-HISTORY has to warn about: (VALUES OWN OTHERS LOST KEPT). OWN are rows
of BEFORE, the edited sound's loops that the result hasn't got whole, as listed. OTHERS are the rows
of the loops of other sounds that a step lost and the result hasn't got whole: in the order of the
steps, for one step in that of its sources, and for one source as LOOP-HISTORY has them. Each has
the position it had before the edit, in the version of its sound that the step got it from. A loop
is there once, whichever versions of it were lost. LOST are the names of all that a step lost, and
KEPT of those in the result. The only value is :UNDECIDED if it depends on a loop with a piece that
was cut off before the edit: the history doesn't tell which versions of it the others are from."
  (destructuring-bind (before steps result) history
    (let* ((rows (apply #'append before))
           (versions (append (mapcar (lambda (loops) (mapcar #'first loops)) before) (mapcar #'rest steps)))
           (result (nth result versions))
           (kept (loop for number in result when (plusp number) collect (fourth (assoc number rows))))
           (settled kept) (own '()) (others '()) (lost '()))
      (flet ((undecided () (return-from expected-warnings :undecided)))
        (dolist (row (first before))
          (unless (member (fourth row) settled)
            (push (fourth row) settled)
            (push row own)))
        (loop for (sources . numbers) in steps
              do (dolist (source sources)
                   (dolist (number (nth source versions))
                     (cond ((plusp number)
                            (unless (member number numbers)
                              (let ((row (assoc number rows)))
                                (pushnew (fourth row) lost)
                                (unless (member (fourth row) settled)
                                  (push (fourth row) settled)
                                  (push row others)))))
                           ((and (> (count number (nth source versions)) (count number numbers))
                                 (not (member (- number) kept)))
                            (undecided))))))
        (when (loop for (nil nil nil name) in (append own others) thereis (member (- name) result))
          (undecided)))
      (values (reverse own) (reverse others) lost kept))))

(defun loops-by-name (history)
  "HISTORY with the names of loops for their numbers, in the versions that the steps made."
  (destructuring-bind (&optional before steps result) history
    (list before
          (loop for (sources . numbers) in steps
                collect (cons sources
                              (loop for number in numbers
                                    collect (if (plusp number)
                                                (fourth (assoc number (apply #'append before)))
                                                (- number)))))
          result)))

(defun guest-chain (rng visit)
  "A chain of 1 to 4 edits by RANDOM-GUEST-EDIT on 2 or 3 sounds. Calls VISIT with a list for each
version: the sound, those made inside the edit, in a quarter of the cases T, for writing it to a
file, and for a region function its LOOP-HISTORY."
  (let ((channels (1+ (random 2 rng))) (sounds '()) (sizes '()))
    (flet ((note (sound size)
             (setf sounds (append sounds (list sound)) sizes (append sizes (list size)))))
      (loop repeat (+ 2 (random 2 rng))
            for sound = (random-guest-start channels rng)
            do (funcall visit nil (list sound '() nil '()) '() '())
               (note sound (cons (sound-frames sound) channels)))
      (loop with left = (1+ (random 4 rng))
            repeat 20
            while (plusp left)
            for edit = (random-guest-edit sizes rng 2)
            for file-p = (zerop (random 4 rng))
            when edit
              do (destructuring-bind (op sources arguments) edit
                   (let ((*guest-versions* '()) (from (loop for k in sources collect (nth k sounds))))
                     (multiple-value-bind (sound warnings)
                         (collecting-warnings (guest-sound op from arguments))
                       (funcall visit edit
                                (list sound (reverse (rest *guest-versions*)) file-p
                                      (when (eq op :function) (loop-history from arguments)))
                                warnings '())
                       (note sound (guest-size op (loop for k in sources collect (nth k sizes)) arguments)))))
                 (decf left)))))

(defun chain-rng (seed trial)
  "A random state of its own for each chain, so that none depends on how another went."
  (sb-ext:seed-random-state (coerce (list seed trial) '(vector (unsigned-byte 32)))))

(defun run-chains (chain trials seed)
  "Runs TRIALS chains of the chain function CHAIN, each up to its first mismatch, and
returns a plist for each that has one."
  (flet ((first-wrong (trial)
           (let ((start nil) (edits '()))
             (funcall chain (chain-rng seed trial)
                      (lambda (edit version warnings mismatches)
                        (declare (ignore warnings))
                        (if edit
                            (push edit edits)
                            (let ((m (version-model version)))
                              (setf start (list :frames (ref-frames m) :channels (ref-channels m)
                                                :loops (ref-view m :loop)))))
                        (when mismatches
                          (return-from first-wrong
                            (append (list :seed seed :trial trial) start
                                    ;; Only versions made by APPLY-PIECE-EDIT have a recipe.
                                    (if (consp (version-recipe version))
                                        (list :recipe (version-recipe version))
                                        (list :chain (reverse edits)))
                                    (list :mismatches mismatches))))))
             nil)))
    (loop for trial below trials
          for wrong = (first-wrong trial)
          when wrong collect wrong)))

(defun first-mismatches (mismatches seed)
  "Puts what RUN-REFERENCE-CHAINS and RUN-SCALE-HEAVY-CHAINS return, (... :TRIAL TRIAL :CHAIN
EDITS WHAT :EXPECTED X :GOT Y) for each mismatch, in the form of RUN-CHAINS. They go on after
a mismatch; this keeps those of the first edit that went wrong in each chain."
  (loop for trial in (remove-duplicates (mapcar (lambda (m) (second (member :trial m))) mismatches)
                                        :from-end t)
        for its = (remove trial mismatches :key (lambda (m) (second (member :trial m))) :test #'/=)
        for edits = (second (member :chain (first its)))
        collect (list :seed seed :trial trial :chain edits
                      :mismatches (loop for m in its
                                        when (equal edits (second (member :chain m)))
                                          collect (last m 5)))))

(defstruct (generator (:constructor make-generator
                          (name model-chains run log-chains chain &optional (writer 'write-step))))
  name
  model-chains ; how many a MODEL run makes for each seed, 0 if the model doesn't judge them
  run          ; (TRIALS SEED) -> a plist for each chain with a mismatch, and maybe more values
  log-chains   ; the same two for a LOG run
  chain        ; the chain function
  writer)      ; what writes the lines for a version, called like WRITE-STEP

(defparameter *generators*
  (flet ((pieces (name model-chains log-chains depth)
           (make-generator
            name
            model-chains (lambda (trials seed) (run-piece-chains trials seed :region-functions depth))
            log-chains (lambda (rng visit) (piece-chain rng visit depth))))
         (channels (name model-chains log-chains depth)
           (make-generator
            name
            model-chains (lambda (trials seed) (run-channel-chains trials seed :region-functions depth))
            log-chains (lambda (rng visit) (channel-chain rng visit depth)))))
    (list (pieces "pieces" 1000 300 0)
          (pieces "pieces-in-functions-2-deep" 1100 150 2)
          (pieces "pieces-in-functions-3-deep" 450 50 3)
          (channels "channels" 500 200 0)
          (channels "channels-in-functions-2-deep" 500 100 2)
          (make-generator "mixes-in-functions"
                          200 (lambda (trials seed) (run-chains #'mix-chain trials seed))
                          100 #'mix-chain)
          (make-generator "silent-outputs"
                          400 (lambda (trials seed) (run-chains #'silent-chain trials seed))
                          150 #'silent-chain)
          (make-generator "loop-pieces"
                          3000 (lambda (trials seed) (run-chains #'loop-chain trials seed))
                          300 #'loop-chain)
          (make-generator "reference"
                          100 (lambda (trials seed)
                                (first-mismatches (run-reference-chains trials seed) seed))
                          50 #'reference-chain)
          (make-generator "scale-heavy"
                          100 (lambda (trials seed)
                                (first-mismatches (run-scale-heavy-chains trials seed) seed))
                          50 #'scale-heavy-chain)
          (make-generator "real-operations"
                          100 (lambda (trials seed) (run-chains #'real-operation-chain trials seed))
                          50 #'real-operation-chain)
          (make-generator "guests-in-functions"
                          500 (lambda (trials seed) (run-guest-chains trials seed))
                          500 #'guest-chain 'write-guest-step))))

(defun judged-generators ()
  (remove 0 *generators* :key #'generator-model-chains))

;;; Several processes

(defun printed (value)
  "VALUE on one line."
  (let ((*print-pretty* nil)) (prin1-to-string value)))

(defun error-text (condition)
  "What CONDITION says, on one line."
  (substitute #\Space #\Newline (princ-to-string condition)))

(defun tabbed (fields)
  "The strings FIELDS on one line, with tabs between them."
  (format nil (format nil "~~{~~A~~^~C~~}" #\Tab) fields))

(defun call-with-output-file (path function)
  (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
    (funcall function out)))

(defun work (mode first-seed seeds path)
  "One process's part of a MODEL or LOG run: SEEDS seeds from FIRST-SEED on, written to PATH."
  (let ((*package* (find-package '#:nami-sound/tests)))
    (call-with-output-file path
      (lambda (out)
        (loop for seed from first-seed repeat seeds
              do (if (string= mode "model") (write-mismatches seed out) (write-log seed out)))))))

(defun run-in-processes (mode seed function)
  "Splits the seeds of a MODEL or LOG run over processes. Calls FUNCTION with the file that
each one wrote, in the order of their seeds. Signals an error if one of them failed. The
files are deleted in any case."
  (let ((each (/ *seeds* *processes*))
        (script (namestring (asdf:system-relative-pathname "nami-sound" "test.sh")))
        (parts '()))                    ; (PATH FIRST-SEED PROCESS)s
    (unwind-protect
         (progn
           (loop for first-seed from seed by each repeat *processes*
                 for path = (make-temp-audio-path "stress" "txt")
                 do (push (list path first-seed
                                (uiop:launch-program
                                 (list "sh" script "stress" "work" mode (princ-to-string first-seed)
                                       (princ-to-string each) (namestring path))
                                 :output :interactive :error-output :interactive))
                          parts))
           (setf parts (nreverse parts))
           (let ((failed (loop for (nil first-seed process) in parts
                               unless (zerop (uiop:wait-process process)) collect first-seed)))
             (when failed
               (error "The process~P for the ~D seeds from ~{~D~^ and ~} on failed, so there's no result."
                      (length failed) each failed)))
           (loop for (path) in parts
                 do (funcall function path)
                    (delete-file path)))
      (loop for (path nil process) in parts
            do (when (uiop:process-alive-p process)
                 (uiop:terminate-process process)
                 (uiop:wait-process process))
               (when (probe-file path) (delete-file path))))))

;;; Against the model

(defun hand-off-keeps-name-and-details-p ()
  "True if a loop that's handed the frames of another one of its copies has all its details from the
one it's named after. The end of one loop and the start of the next are scaled to one frame, twice in
a row, so the second time the start plays first. In real sounds the two have the same details, so this
only shows with NUMBERED-LOOPS: LOOP-HISTORY then takes a loop for the wrong one."
  (let* ((s (looped-sound 3 '(0 3)))
         (history (loop-history (list (join-sounds (list s s) :crossfade 0))
                                '(nil nil ((:trim (0) (1 4)) (:scale (1) (1)) (:join (2 2) ()))))))
    (or (equal '((((1 0 3 1) (2 3 6 2))) (((0)) ((1)) ((2) 2)) 3) history)
        (format t "~&A loop has the name of one loop and the details of another: ~A~%" (printed history)))))

;;; GUEST-CHAIN beside the model: the other sounds of a region function are more sources of the one
;;; edit. Only loops are compared. What the edit warns about is EXPECTED-WARNINGS' business.

(defun guest-model (op models arguments)
  "What GUEST-SOUND does to sounds, done to their MODELS."
  (case op
    (:same (first models))
    (:function (destructuring-bind (a b steps) arguments
                 (destructuring-bind (x . others) models
                   (let ((new (run-guest-steps (cons (if a (ref-slice x a b) x) others) steps #'guest-model)))
                     (if a (ref-replace x a b new) new)))))
    (t (piece-model op models arguments))))

(defun guest-edit-model (edit models)
  "The model that EDIT of GUEST-CHAIN makes of those of the versions so far."
  (destructuring-bind (op sources arguments) edit
    (let* ((from (loop for k in sources collect (nth k models))) (used (remove-duplicates from)))
      ;; A version used twice is one source, and so has each of its loops once.
      (values (ref-edit used
                        (lambda (&rest tagged)
                          (guest-model op (loop for m in from collect (nth (position m used) tagged)) arguments))
                        :by-name (member op '(:function :reverse-region :reverse-left :scale-region
                                              :scale-region-reversed :replace-region)))))))

(defun guest-mismatches (rng)
  "The loops of the first version of GUEST-CHAIN that aren't as in the model, or NIL. Each has the number
of the loop in the first sounds that it's named after, or none if it's a copy with a name of its own."
  (let ((models '()) (in-code (make-hash-table)) (in-model (make-hash-table)) (edits '()))
    (flet ((starting-model (s)
             (let ((m (ref-new (sound-frames s) (sound-channels s))))
               (dolist (track (nami-sound::sound-loop-tracks s) m)
                 (setf m (ref-add m :loop :loop (nami-sound::loop-track-start track)
                                  (nami-sound::loop-track-end track))
                       (gethash (nami-sound::loop-track-name track) in-code) (hash-table-count in-model))
                 (loop for (nil name) in (model-loop-parts m)
                       unless (gethash name in-model)
                         do (setf (gethash name in-model) (hash-table-count in-model))))))
           (rows (parts numbers)
             (sort-rows (loop for (place name) in parts collect (list place (gethash name numbers))))))
      (guest-chain rng
                   (lambda (edit version warnings mismatches)
                     (declare (ignore warnings mismatches))
                     (when edit (push edit edits))
                     (let* ((m (if edit (guest-edit-model edit models) (starting-model (first version))))
                            (expected (rows (model-loop-parts m) in-model))
                            (got (rows (code-loop-parts (first version)) in-code)))
                       (unless (equal expected got)
                         (return-from guest-mismatches
                           (list :chain (reverse edits) :mismatches (list (list :loops :expected expected :got got)))))
                       (setf models (append models (list m))))))
      nil)))

(defun run-guest-chains (trials seed)
  "Runs TRIALS chains of GUEST-CHAIN, and returns a plist for each with a mismatch."
  (loop for trial below trials
        for wrong = (guest-mismatches (chain-rng seed trial))
        when (zerop (mod trial 100)) do (clear-cache)
        when wrong collect (list* :seed seed :trial trial wrong)))

(defun write-mismatches (seed out)
  "Writes (GENERATOR SEED CHAINS MISMATCHES JUDGED-CHANNELS) to OUT for each generator that the
model judges."
  (dolist (g (judged-generators))
    (let ((chains (generator-model-chains g)) (*judged-channels* (cons 0 0)))
      (format out "~A~%"
              (printed (handler-case
                           (list (generator-name g) seed chains (funcall (generator-run g) chains seed)
                                 *judged-channels*)
                         ;; An error in one chain ends those of its generator for this seed, so
                         ;; none of them count.
                         (error (c)
                           (list (generator-name g) seed 0
                                 (list (list :seed seed :trial :unknown :error (error-text c))))))))))
  (clear-cache))

(defun print-mismatch (name mismatch)
  (format t "~&~%Mismatch in ~A" name)
  (loop for (key value) on mismatch by #'cddr
        do (format t "~%  ~(~A~): ~A" key (printed value)))
  (terpri))

(defun stress-model (seed)
  "Prints the first mismatches of each chain that has any, then how many chains of each
generator do. Returns true if none does, all chains were made, and regions were judged on some
channels of those with silent outputs."
  (let ((rows '()) (complete (hand-off-keeps-name-and-details-p)))
    (run-in-processes "model" seed
      (lambda (path)
        (let ((*package* (find-package '#:nami-sound/tests)))
          (with-open-file (in path :external-format :utf-8)
            (loop for row = (read in nil) while row
                  do (push row rows)
                     (dolist (mismatch (fourth row)) (print-mismatch (first row) mismatch)))))))
    (format t "~&~%Seeds ~D to ~D~%~32A ~9@A ~12@A~%" seed (+ seed *seeds* -1)
            "generator" "chains" "mismatching")
    (flet ((total (name rows expected)
             (let ((chains (reduce #'+ rows :key #'third))
                   (wrong (loop for row in rows sum (length (fourth row)))))
               (format t "~32A ~9:D ~12:D~%" name chains wrong)
               (unless (= chains expected)
                 (setf complete nil)
                 (format t "  There should be ~:D chains.~%" expected))
               wrong)))
      (dolist (g (judged-generators))
        (total (generator-name g) (remove (generator-name g) rows :key #'first :test-not #'string=)
               (* *seeds* (generator-model-chains g))))
      (let ((judged (loop for row in rows sum (or (car (fifth row)) 0)))
            (channels (loop for row in rows sum (or (cdr (fifth row)) 0))))
        (format t "  In silent-outputs, regions were judged on ~:D of ~:D channels: not on a silent output, ~
                   or on a channel with some of one in it.~%" judged channels)
        (when (zerop judged) (setf complete nil)))
      (let ((wrong (total "all" rows (* *seeds* (reduce #'+ *generators* :key #'generator-model-chains)))))
        (and complete (zerop wrong))))))

;;; Log lines
;;;
;;; The first line of a log says which code made it, and how many chains there are. The others
;;; have these fields, with tabs between them: the generator, seed, trial and step; the
;;; version, :RESULT for what the edit made, or as in VERSIONS-INSIDE; the edit; what
;;; VERSION-LOG-LINE gives; and the model's verdict. WRITE-GUEST-STEP writes other fields.

(defstruct names
  "How the annotations, copies and loop names of a chain are written: :N5.2-7 is the one of
its kind that first appeared on the chain's line 5, at the frames [2, 7), and :N5.2-7.2 the
second there. So one more or less on a line doesn't change how the others are written."
  (table (make-hash-table :test #'equal)) ; (KIND . NUMBER) -> how it's written
  (counts (make-hash-table :test #'equal)) ; (KIND START END) -> how many first appeared there
  (line 1)
  loops) ; what LOOP-NAME-MISMATCHES has found out: (NAME-IN-THE-MODEL . NAMES-IN-THE-CODE)s

(defun next-line (names)
  (incf (names-line names))
  (clrhash (names-counts names)))

(defun name-of (names kind number start end)
  "How NUMBER, which the code gave to something of KIND at [START, END), is written."
  (let ((key (cons kind number)))
    (or (gethash key (names-table names))
        (let ((count (incf (gethash (list kind start end) (names-counts names) 0))))
          (setf (gethash key (names-table names))
                (intern (format nil "N~D.~D-~D~@[.~D~]" (names-line names) start end
                                (when (> count 1) count))
                        :keyword))))))

(defun span-rows (spans)
  ;; A sixth element, which some have, is only for the edit that's under way.
  (loop for span in spans collect (subseq span 0 5)))

(defun map-rows (map)
  "The segment map MAP without its sounds: (OUT-START OUT-END IN-START IN-END SOURCE-P
REVERSED-P KEPT-P CHANNEL-MAP FOLLOW) for each segment of each layer."
  (loop for layer in map
        collect (loop for seg in layer
                      collect (list (nami-sound::pos-segment-out-start seg)
                                    (nami-sound::pos-segment-out-end seg)
                                    (nami-sound::pos-segment-in-start seg)
                                    (nami-sound::pos-segment-in-end seg)
                                    (and (nami-sound::pos-segment-source seg) t)
                                    (nami-sound::pos-segment-reversed-p seg)
                                    (nami-sound::pos-segment-kept-p seg)
                                    (nami-sound::pos-segment-channel-map seg)
                                    (nami-sound::pos-segment-follow seg)))))

(defun sorted-plist (plist)
  (loop for (key value) in (sort (loop for (key value) on plist by #'cddr collect (list key value))
                                 #'string< :key #'first)
        collect key collect value))

(defun version-log-line (version warnings names)
  "Everything about the sound of VERSION that an edit derives, and the WARNINGS, in the
order the code has them. NAMES is the chain's. For SILENT-CHAIN also the silent channels."
  (let ((s (version-sound version)))
    (flet ((id (kind number start end) (name-of names kind number start end))
           (copy (kind number start end) (if (eql 0 number) 0 (name-of names kind number start end))))
      (tabbed
       (loop for (field value)
               on (list*
                   :size (list (sound-frames s) (sound-channels s) (sound-rate s) (sound-format s))
                   :exact (nami-sound::sound-exact-pcm-bits s)
                   :dither-none (nami-sound::sound-dither-none-bits s)
                   :regions
                   (loop for r in (sound-regions s)
                         for start = (region-start r) and end = (region-end r)
                         collect (list (region-name r) start end
                                       (region-channels r) (region-text r)
                                       (id :region (nami-sound::region-id r) start end)
                                       (copy :region-copy (nami-sound::region-copy r) start end)
                                       (span-rows (nami-sound::region-spans r))))
                   :labels
                   (loop for l in (sound-labels s)
                         for start = (label-start l) and end = (label-end l)
                         collect (list (label-name l) start end (label-text l)
                                       (id :label (nami-sound::label-id l) start end)
                                       (copy :label-copy (nami-sound::label-copy l) start end)
                                       (span-rows (nami-sound::label-spans l))))
                   :marks
                   (loop for m in (sound-marks s)
                         for at = (mark-position m)
                         collect (list (mark-name m) at (mark-text m)
                                       (id :mark (nami-sound::mark-id m) at at)))
                   ;; Whole loops, and the parts of those that were cut into.
                   :loops
                   (loop for tr in (nami-sound::sound-loop-tracks s)
                         for start = (nami-sound::loop-track-start tr)
                         for end = (nami-sound::loop-track-end tr)
                         collect (list start end
                                       (nami-sound::loop-track-mode tr) (nami-sound::loop-track-count tr)
                                       (nami-sound::loop-track-length tr)
                                       (id :loop (nami-sound::loop-track-id tr) start end)
                                       (copy :loop-copy (nami-sound::loop-track-copy tr) start end)
                                       (id :loop-name (nami-sound::loop-track-name tr) start end)
                                       (span-rows (nami-sound::loop-track-spans tr))))
                   :public-loops (getf (sound-metadata s) :loops)
                   :metadata (sorted-plist (uiop:remove-plist-key :loops (sound-metadata s)))
                   :warnings warnings
                   :map (map-rows (nami-sound::sound-segment-map s))
                   (when *silent-channels* (list :silent (silent-channels (version-model version)))))
             by #'cddr
             collect (format nil "~(~A~) ~A" field (printed value)))))))

(defun span-frames (spans length)
  "What each of LENGTH frames plays of an annotation with SPANS: (DIRECTION START END) for
each, as in the model's cells. A sliver, which has no frames, counts as one."
  (loop for (nil frames direction start end) in (or spans (list (list 0 length 1 0 length)))
        for count = (max 1 frames)
        for width = (/ (- end start) count)
        append (loop for k below count
                     for from = (+ start (* width (if (plusp direction) k (- count k 1))))
                     collect (list direction from (+ from width)))))

(defun cell-frames (cells)
  (loop for cell in cells collect (list (cell-dir cell) (cell-cov-lo cell) (cell-cov-hi cell))))

(defun model-loop-parts (m)
  "((START END WHOLE-P FRAMES) NAME) for each loop of M, whole or cut off, and each sliver
of one that a later edit might still need."
  (append (loop for run in (ref-runs m :loop)
                for (nil start end nil cells) = run
                collect (list (list start end (ref-whole-loop-p run)
                                    (cell-frames (subseq cells 0 (- end start))))
                              (cell-name (first cells))))
          ;; Loops are on all channels alike.
          (loop for cells across (aref (ref-gaps m) 0)
                for position from 0
                append (loop for cell in cells
                             when (eq :loop (ann-kind (cell-ann cell)))
                               collect (list (list position position nil (cell-frames (list cell)))
                                             (cell-name cell))))))

(defun code-loop-parts (s)
  "The same for the sound S."
  (loop for tr in (nami-sound::sound-loop-tracks s)
        for start = (nami-sound::loop-track-start tr)
        for end = (nami-sound::loop-track-end tr)
        collect (list (list start end (and (nami-sound::%whole-loop-p tr) t)
                            (span-frames (nami-sound::loop-track-spans tr) (- end start)))
                      (nami-sound::loop-track-name tr))))

(defun span-mismatches (version)
  "The kinds of annotations, (:REGION-SPANS) and so on, of which some in VERSION play other
parts than in the model. VERSION-MISMATCHES sees only where they are."
  (let ((s (version-sound version)) (m (version-model version)))
    (flet ((model-rows (kind)
             (loop for (ann start end channels cells) in (ref-runs m kind)
                   collect (list (ann-name ann) start end (when (eq kind :region) channels) (ann-text ann)
                                 (cell-frames (subseq cells 0 (- end start))))))
           (row (name start end channels text spans)
             (when (< start end)        ; a point has no spans
               (list (list name start end channels text (span-frames spans (- end start)))))))
      (loop for (kind expected got)
              in (list (if *silent-channels*
                           (list* :region-spans (multiple-value-list (judged-regions version)))
                           (list :region-spans
                                 (model-rows :region)
                                 (loop for r in (sound-regions s)
                                       append (row (region-name r) (region-start r) (region-end r)
                                                   (region-channels r) (region-text r)
                                                   (nami-sound::region-spans r)))))
                       (list :label-spans
                             (model-rows :label)
                             (loop for l in (sound-labels s)
                                   append (row (label-name l) (label-start l) (label-end l) nil
                                               (label-text l) (nami-sound::label-spans l))))
                       (list :loop-spans
                             (mapcar #'first (model-loop-parts m))
                             (mapcar #'first (code-loop-parts s))))
            unless (equal (sort-rows expected) (sort-rows got)) collect kind))))

(defun loop-name-mismatches (version names)
  "(:LOOP-NAME) if the code takes a loop, or a part of one, in VERSION for another than the
model does, or NIL. Names differ between the two, so this keeps track in NAMES of which
goes with which. Several loops on the same frames can go with each other in any way that
fits what came before. VERSION-MISMATCHES sees such a mistake only once it leads to a wrong
warning."
  (let* ((in-model (model-loop-parts (version-model version)))
         (in-code (code-loop-parts (version-sound version)))
         (places (remove-duplicates (mapcar #'first in-model) :test #'equal)))
    (dolist (place places)
      (flet ((here (parts) (remove place parts :key #'first :test-not #'equal))
             (names-of (parts) (remove-duplicates (mapcar #'second parts))))
        (let* ((expected (names-of (here in-model))) (got (names-of (here in-code))))
          ;; If the numbers of loops differ, that's for SPAN-MISMATCHES.
          (when (= (length (here in-model)) (length (here in-code)))
            (unless (= (length expected) (length got))
              (return-from loop-name-mismatches '(:loop-name)))
            (dolist (name expected)
              (let* ((known (assoc name (names-loops names)))
                     (possible (if known
                                   (intersection (rest known) got)
                                   (remove-if (lambda (code-name)
                                                (loop for (other . code-names) in (names-loops names)
                                                        thereis (and (equal code-names (list code-name))
                                                                     (not (member other expected)))))
                                              got))))
                (cond ((null possible) (return-from loop-name-mismatches '(:loop-name)))
                      (known (setf (rest known) possible))
                      (t (push (cons name possible) (names-loops names))))))))))))

(defun verdict (kinds)
  "The model's verdict on a version, which KINDS of its mismatches are: those of
VERSION-MISMATCHES, SPAN-MISMATCHES and LOOP-NAME-MISMATCHES."
  (if kinds
      (format nil "differs from the model: ~A" (printed (remove-duplicates kinds :from-end t)))
      "agrees with the model"))

(defun write-step (out place edit version warnings mismatches names)
  "Writes the lines for VERSION, which EDIT made, and those inside it to OUT."
  (flet ((loop-names (known) (make-names :loops (mapcar #'copy-list known)))
         (line (what version warnings kinds known-names)
           (write-line (tabbed (list place (printed what) (format nil "edit ~A" (printed edit))
                                     (version-log-line version warnings names)
                                     (verdict (append kinds (span-mismatches version)
                                                      (loop-name-mismatches version known-names)))))
                       out)
           (next-line names)))
    ;; A key of MISMATCHES is a KIND, or (WHAT KIND) for the versions inside. The model names
    ;; new loops afresh in each of these, so for them only what was known before the edit counts.
    (let ((known (names-loops names)))
      (setf (names-loops names) (mapcar #'copy-list known))
      (line :result version warnings (remove-if-not #'keywordp (mapcar #'first mismatches))
            names)
      (loop for (what sound model) in (version-inside version)
            do (line what (make-version what sound model) '()
                     (loop for (key) in mismatches
                           when (and (consp key) (equal what (first key))) collect (second key))
                     (loop-names known))))))

(defun write-guest-step (out place edit version warnings mismatches names)
  "Writes the line for a VERSION of GUEST-CHAIN to OUT. It has what VERSION-LOG-LINE has, but
not the names of annotations and loops. So the fields for these aren't called REGIONS and LOOPS, for
which FIELD-CHANGE has rules about names. INSIDE has the same for each version made inside the edit."
  (declare (ignore mismatches names))
  (destructuring-bind (sound inside file-p history) version
    (flet ((derived (s)
             (list :size (list (sound-frames s) (sound-channels s) (sound-rate s) (sound-format s))
                   :exact (nami-sound::sound-exact-pcm-bits s)
                   :dither-none (nami-sound::sound-dither-none-bits s)
                   :public-loops (getf (sound-metadata s) :loops)
                   :loop-parts        ; whole loops, and what's left of those that were cut into
                   (loop for tr in (nami-sound::sound-loop-tracks s)
                         collect (list (nami-sound::loop-track-start tr) (nami-sound::loop-track-end tr)
                                       (nami-sound::loop-track-mode tr) (nami-sound::loop-track-count tr)
                                       (nami-sound::loop-track-length tr)
                                       (span-rows (nami-sound::loop-track-spans tr))))
                   :metadata (sorted-plist (uiop:remove-plist-key :loops (sound-metadata s)))
                   :annotations
                   (list (loop for r in (sound-regions s)
                               collect (list (region-name r) (region-start r) (region-end r)
                                             (region-channels r) (span-rows (nami-sound::region-spans r))))
                         (loop for l in (sound-labels s)
                               collect (list (label-name l) (label-start l) (label-end l)
                                             (span-rows (nami-sound::label-spans l))))
                         (loop for m in (sound-marks s) collect (list (mark-name m) (mark-position m))))
                   :map (map-rows (nami-sound::sound-segment-map s)))))
      (write-line
       (tabbed (append (list place ":RESULT" (format nil "edit ~A" (printed edit)))
                       (loop for (field value)
                               on (append (derived sound)
                                          (list :file-loops (if file-p (loops-in-a-file sound) :not-written)
                                                :warnings warnings
                                                :inside
                                                (loop for s in inside
                                                      collect (loop for (nil value) on (derived s) by #'cddr
                                                                    collect value))
                                                :history history))
                             by #'cddr
                             collect (format nil "~(~A~) ~A" field (printed value)))
                       (list "not judged by the model")))
       out))))

(defun write-chain (generator seed trial out)
  "Writes the lines for one chain to OUT."
  (let ((names (make-names)) (step 0))
    (flet ((place () (format nil "~A seed ~D trial ~D step ~D" (generator-name generator) seed trial step)))
      (handler-case
          (funcall (generator-chain generator) (chain-rng seed trial)
                   (lambda (edit version warnings mismatches)
                     (funcall (generator-writer generator)
                              out (place) edit version warnings mismatches names)
                     (incf step)))
        ;; There's no version to go on from.
        (error (c)
          (write-line (tabbed (list (place) ":RESULT" "edit unknown"
                                    (format nil "error ~A" (error-text c))
                                    (verdict '(:error))))
                      out))))))

(defun write-log (seed out)
  "Writes the lines for the chains that all generators make from SEED to OUT."
  (dolist (g *generators*)
    (dotimes (trial (generator-log-chains g)) (write-chain g seed trial out)))
  (clear-cache))

(defun expected-log-chains ()
  (* *seeds* (reduce #'+ *generators* :key #'generator-log-chains)))

(defun code-fields ()
  "Which code this is: the directory of its source, and a hash of its segments.lisp."
  (let ((file (asdf:system-relative-pathname "nami-sound" "src/segments.lisp")))
    (list (format nil "code ~A" (namestring (uiop:pathname-directory-pathname file)))
          (format nil "segments.lisp ~(~{~2,'0X~}~)" (coerce (sb-md5:md5sum-file file) 'list)))))

(defun stress-log (seed path)
  "Writes the log for *SEEDS* seeds from SEED on to PATH. Returns true if it has all chains,
and none ended with an error."
  (let ((lines 0) (wrong 0) (errors 0) (chains 0) (chain nil))
    (call-with-output-file path
      (lambda (out)
        (write-line (tabbed (append (code-fields)
                                    (list (format nil "seeds ~D to ~D" seed (+ seed *seeds* -1))
                                          (format nil "chains ~D" (expected-log-chains)))))
                    out)
        (run-in-processes "log" seed
          (lambda (part)
            (with-open-file (in part :external-format :utf-8)
              (loop for line = (read-line in nil) while line
                    do (write-line line out)
                       (incf lines)
                       (unless (equal chain (line-chain line))
                         (setf chain (line-chain line))
                         (incf chains))
                       (when (line-error-p line) (incf errors))
                       (when (line-kinds line) (incf wrong))))))))
    (format t "~&Seeds ~D to ~D: ~:D versions in ~A. The code differs from the model in ~:D of them.~%"
            seed (+ seed *seeds* -1) lines path wrong)
    (and (report-errors errors)
         (report-chains chains (expected-log-chains)))))

(defun report-errors (count)
  "Says so and returns false if there are errors."
  (cond ((zerop count) t)
        (t (format t "~:D chain~:P ended with an error.~%" count) nil)))

(defun report-chains (count expected)
  "Says so and returns false if chains are missing."
  (cond ((= count expected) t)
        (t (format t "There are ~:D chains, and there should be ~:D.~%" count expected) nil)))

;;; Comparing logs
;;;
;;; What the old code got wrong may change, if the new code gets it right. That's settled for
;;; each field of a line: one can differ only if the old code's verdict has a kind of mismatch
;;; that shows in such a change, and the new code's has none. All other fields have to be equal,
;;; but for two rules about regions. Copies of one region, those with one ID, may change places
;;; with each other. And on a silent output, where the model judges nothing, the new code must
;;; have the regions that the old code has. Copies of a loop that play the same in one place can
;;; swap names, which the model can't see, if nothing else at all differs between the lines. The
;;; warnings of a region function that uses other sounds, which the model doesn't judge, may change
;;; to what JUDGED-WARNINGS works out from the versions that it made, if nothing else differs. The
;;; exceptions are single chains, listed by name in *KNOWN-DIFFERENCES*.

(defparameter *field-kinds*
  '(("size" :frames) ("exact" :exactness) ("regions" :region :region-spans)
    ("labels" :label :label-spans) ("marks" :mark) ("loops" :loop :loop-spans :loop-name)
    ("public-loops" :loop) ("warnings" :warnings))
  "The fields that the model judges, each with the kinds of mismatches that show in it.")

(defun fields (line)
  (uiop:split-string line :separator '(#\Tab)))

(defun line-kinds (line)
  "The kinds of mismatches in the verdict of LINE."
  (let* ((verdict (subseq line (1+ (position #\Tab line :from-end t))))
         (list (position #\( verdict)))
    (when list
      (let ((*read-eval* nil)) (read-from-string verdict t nil :start list)))))

(defun line-error-p (line)
  (member :error (line-kinds line)))

(defun line-chain (line)
  "The generator, seed and trial of LINE."
  (subseq line 0 (search " step " line)))

(defun line-version (line)
  "What tells which version LINE is about: its place in the chain, and the edit."
  (subseq (fields line) 0 3))

(defun field-name (field)
  (subseq field 0 (position #\Space field)))

(defun differing-fields (old new)
  "(NAME OLD NEW) for each field between the edit and the verdict in which the lines OLD and
NEW of one version differ. A LOOP-HISTORY differs only if some version has other loops: a number
says too which piece of a loop the code takes for the first. If only one line has a field in some
place, or they have different ones there, NAME is \"other fields\", and a missing field is NIL."
  (let ((old-fields (butlast (nthcdr 3 (fields old)))) (new-fields (butlast (nthcdr 3 (fields new)))))
    (loop for k below (max (length old-fields) (length new-fields))
          for old-field = (nth k old-fields)
          for new-field = (nth k new-fields)
          for name = (when (and old-field new-field (string= (field-name old-field) (field-name new-field)))
                       (field-name old-field))
          unless (or (equal old-field new-field)
                     (and (equal "history" name)
                          (equal (loops-by-name (field-value old-field))
                                 (loops-by-name (field-value new-field)))))
            collect (list (or name "other fields") old-field new-field))))

(defun same-line-p (old new)
  "True if the lines OLD and NEW, either of which can be NIL, say the same."
  (or (equal old new)
      (and old new
           (equal (line-version old) (line-version new))
           (null (differing-fields old new))
           (equal (last (fields old)) (last (fields new))))))

(defun field-value (field)
  (let ((*read-eval* nil)) (read-from-string field t nil :start (1+ (position #\Space field)))))

(defun line-value (name line)
  "The value of the field called NAME in LINE, or NIL if it has none."
  (let ((field (find name (butlast (nthcdr 3 (fields line))) :key #'field-name :test #'string=)))
    (when field (field-value field))))

(defun regions-by-channel (line channels)
  "What LINE has as regions on each of CHANNELS: (CHANNEL NAME START END TEXT ID SPANS) for each,
sorted."
  (sort-rows (loop for (name start end limited text id nil spans) in (line-value "regions" line)
                   append (loop for c in channels
                                when (or (null limited) (member c limited))
                                  collect (list c name start end text id spans)))))

(defun regions-on-silent-channels (line)
  "REGIONS-BY-CHANNEL for the silent channels of LINE, from SILENT-CHAIN. NIL for a line of any
other chain."
  (regions-by-channel line (line-value "silent" line)))

(defun copies-swapped-p (old new)
  "True if the rows of regions OLD and NEW differ only in that copies of one region changed
places. Copies that are alike in all else show it by their names. A name says where the copy was
first met in the log, so another one may be new, but no two copies can have become one."
  (flet ((column (n rows) (mapcar (lambda (row) (nth n row)) rows)))
    (let ((ids (column 5 old)) (was (column 6 old)) (is (column 6 new)))
      (and (equal ids (column 5 new))
           (or (equal (sort-rows old) (sort-rows new))
               (and (equal (mapcar (lambda (row) (append (subseq row 0 6) (nthcdr 7 row))) old)
                           (mapcar (lambda (row) (append (subseq row 0 6) (nthcdr 7 row))) new))
                    (let ((pairs (remove-duplicates (mapcar #'list ids was is) :test #'equal)))
                      (flet ((different (key) (remove-duplicates pairs :key key :test #'equal)))
                        (and (= (length pairs)
                                (length (different (lambda (pair) (list (first pair) (second pair)))))
                                (length (different (lambda (pair) (list (first pair) (third pair))))))
                             (loop for (id before after) in pairs
                                   thereis (and (not (eql before after))
                                                (find-if (lambda (pair)
                                                           (and (eql id (first pair)) (eql before (third pair))))
                                                         pairs))))))))))))

(defun field-change (name old new)
  "Compares the field called NAME in two lines. Returns in a few words what changes from OLD
to NEW, the kinds of mismatches that such a change can fix, and those that the new code can't
have after it. The first of these is T if the change is allowed whatever the model says: where
copies of one region changed places. The model says nothing about the order of annotations, or
which of them are copies, only which loop is which; and a wrong loop name excuses no change
but one of names."
  (flet ((rows (field) (field-value field))
         (without-names (row)           ; :N5.2-7 and so on, and the 0 of an original
           (remove-if (lambda (x) (or (eql x 0) (and (keywordp x) (find #\. (symbol-name x))))) row)))
    (let* ((kinds (rest (assoc name *field-kinds* :test #'string=)))
           (rows-p (member name '("regions" "labels" "marks" "loops") :test #'string=))
           (old-rows (when rows-p (rows old))) (new-rows (when rows-p (rows new)))
           (old-content (mapcar #'without-names old-rows))
           (new-content (mapcar #'without-names new-rows)))
      (cond ((not (and rows-p (equal (sort-rows old-content) (sort-rows new-content))))
             (values name (remove :loop-name kinds) kinds))
            ((and (string= name "regions") (copies-swapped-p old-rows new-rows))
             (values "places of copies of one region" t '()))
            ((and (equal old-content new-content)
                  (not (equal (sort-rows old-rows) (sort-rows new-rows))))
             (let ((names (intersection kinds '(:loop-name))))
               (values (format nil "identity of ~A" name) names names)))
            (t (values (format nil "order of ~A" name) '() '()))))))

(defun fixed-kinds (old new)
  "The kinds of mismatches that the line OLD has and NEW hasn't, and :PLACES if copies of one
region changed places, if that accounts for all that differs between the two. If not, NIL, and
why not."
  (let ((old-kinds (line-kinds old)) (new-kinds (line-kinds new)))
    (flet ((no (why) (return-from fixed-kinds (values nil why))))
      (when (or (line-error-p old) (line-error-p new)) (no "an error"))
      (unless (equal (line-version old) (line-version new)) (no "another version"))
      (unless (equal (regions-on-silent-channels old) (regions-on-silent-channels new))
        (no "regions on a silent output"))
      (let ((more (set-difference new-kinds old-kinds))
            (fixed (remove-if (lambda (kind) (member kind new-kinds)) old-kinds))
            (places '()))
        (when more (no (format nil "new mismatches ~A" (printed more))))
        (let ((unexplained
                (loop for (name old-field new-field) in (differing-fields old new)
                      for (change fixable excluded)
                        = (multiple-value-list (field-change name old-field new-field))
                      if (eq fixable t)
                        do (setf places '(:places))
                      else unless (and (intersection fixable fixed)
                                       (not (intersection excluded new-kinds)))
                             collect change)))
          (when unexplained (no (format nil "~{~A~^, ~}" unexplained))))
        ;; A verdict on what is the same can change after an earlier line did.
        (or (append fixed places) (no "the verdict"))))))

(defparameter *known-differences*
  '(("silent-outputs seed 1 trial 4" :silent-coverage)
    ("silent-outputs seed 2 trial 133" :silent-coverage)
    ("silent-outputs seed 502 trial 68" :silent-coverage)
    ("silent-outputs seed 511 trial 90" :silent-coverage)
    ("silent-outputs seed 1035 trial 87" :silent-coverage)
    ("silent-outputs seed 777002 trial 111" :silent-coverage)
    ("silent-outputs seed 777005 trial 37" :listed-once)
    ("silent-outputs seed 1029 trial 130" :listed-once)
    ("silent-outputs seed 1031 trial 44" :listed-once)
    ("silent-outputs seed 1038 trial 30" :listed-once)
    ("silent-outputs seed 41002 trial 21" :listed-once)
    ("silent-outputs seed 41011 trial 31" :listed-once)
    ("silent-outputs seed 41011 trial 85" :listed-once)
    ("silent-outputs seed 52003 trial 47" :listed-once)
    ("silent-outputs seed 83001 trial 24" :listed-once)
    ("silent-outputs seed 90103 trial 118" :listed-once)
    ("silent-outputs seed 90105 trial 10" :listed-once)
    ("silent-outputs seed 90111 trial 141" :listed-once :copy-names :silent-coverage)
    ("pieces-in-functions-3-deep seed 90111 trial 46" :places)
    ("mixes-in-functions seed 7340010 trial 94" :places)
    ("mixes-in-functions seed 20261226 trial 91" :copy-names)
    ("silent-outputs seed 314160 trial 134" :silent-coverage)
    ("silent-outputs seed 314169 trial 21" :silent-coverage)
    ("silent-outputs seed 7340007 trial 32" :silent-coverage)
    ("loop-pieces seed 1037 trial 192" :loop-names)
    ("loop-pieces seed 41000 trial 14" :loop-names)
    ("loop-pieces seed 52002 trial 178" :loop-names)
    ("loop-pieces seed 52004 trial 46" :loop-names)
    ("loop-pieces seed 90110 trial 54" :loop-names)
    ("loop-pieces seed 777009 trial 101" :loop-names)
    ("loop-pieces seed 7340001 trial 267" :loop-names)
    ("pieces-in-functions-2-deep seed 1037 trial 33" :loop-names)
    ("channels-in-functions-2-deep seed 41004 trial 59" :loop-names)
    ("channels-in-functions-2-deep seed 83008 trial 39" :loop-names)
    ("channels-in-functions-2-deep seed 7340014 trial 30" :loop-names)
    ("guests-in-functions seed 5520003 trial 3436" :step-loop-names)
    ("guests-in-functions seed 5520003 trial 3481" :step-loop-names)
    ("guests-in-functions seed 5510006 trial 4594" :alike-slivers))
  "The chains in which regions or loop names may differ from the old code's though the model
doesn't ask for it, each with the ways in which they may, one of which must hold for each line.
The plan of S1c says why. A chain that isn't here is an error, however much it looks like these.
The audio must be identical, but a log has none: that's checked by hand before a chain is added.")

(defun copies-renamed-p (old new)
  "True if the rows of regions OLD and NEW are the same, in the same order, but for the names of
copies, and each name in one stands for one name in the other, 0, for an original, only for 0.
The log names a copy by where it was first met, so a copy gets another name if an earlier
version had it in another place."
  (flet ((but-name (row) (append (subseq row 0 6) (nthcdr 7 row)))
         (name (row) (list (nth 5 row) (nth 6 row)))) ; with the region's id
    (and (equal (mapcar #'but-name old) (mapcar #'but-name new))
         (let ((pairs (remove-duplicates (mapcar (lambda (a b) (list (name a) (name b))) old new)
                                         :test #'equal)))
           (flet ((names (key) (remove-duplicates (mapcar key pairs) :test #'equal)))
             (and (= (length pairs) (length (names #'first)) (length (names #'second)))
                  (loop for ((nil a) (nil b)) in pairs always (eq (eql a 0) (eql b 0)))))))))

(defun rows-on (line channels)
  "The regions of LINE that are on any of CHANNELS, in the order of the list, each with those of
CHANNELS that it's on."
  (loop for (name start end limited . others) in (line-value "regions" line)
        for on = (if limited (intersection channels limited) channels)
        when on collect (list* name start end (sort (copy-list on) #'<) others)))

(defun listed-less-p (old new)
  "True if the rows of regions NEW are those of OLD in the same order, but for some that OLD has
more than once, with other channels or as another copy."
  (flet ((content (rows)
           (loop for (name start end nil text id nil spans) in rows
                 collect (list name start end text id spans)))
         (once (rows) (remove-duplicates rows :test #'equal :from-end t)))
    (let ((was (content old)) (is (content new)))
      (and (< (length is) (length was))
           (equal (once was) (once is))
           (loop for row in (once is)
                 always (<= (count row is :test #'equal) (count row was :test #'equal)))))))

(defun only-loop-names-differ-p (old new)
  "True if the lines OLD and NEW of one version, neither wrong by the model, are the same but for the
names of loops. Then the audio is the same too: it's made from the edit, its sources, and their formats
and segment maps, and nothing that makes it reads a loop."
  (flet ((but-name (row) (append (subseq row 0 7) (nthcdr 8 row))))
    (and (equal (line-version old) (line-version new))
         (equal '("loops") (mapcar #'first (differing-fields old new)))
         (null (line-kinds old)) (null (line-kinds new))
         (equal (mapcar #'but-name (line-value "loops" old)) (mapcar #'but-name (line-value "loops" new))))))

(defun loop-names-swapped-p (old new)
  "True if all that differs between the lines OLD and NEW is that copies of a loop that play the
same in one place have each other's names."
  (flet ((named-places (line)
           (sort-rows (loop for (start end mode count length id nil name spans) in (line-value "loops" line)
                            collect (list start end mode count length id name spans)))))
    (and (only-loop-names-differ-p old new)
         (equal (named-places old) (named-places new)))))

(defun only-step-loop-names-differ-p (old new)
  "True if all that differs between the lines OLD and NEW is which loops the steps of a region
function have, by the LOOP-HISTORY: the same loops before, the same steps with as many loops each,
and the same result."
  (and (equal (line-version old) (line-version new))
       (equal '("history") (mapcar #'first (differing-fields old new)))
       (equal (last (fields old)) (last (fields new)))
       (destructuring-bind (old-before old-steps old-result) (line-value "history" old)
         (destructuring-bind (before steps result) (line-value "history" new)
           (flet ((but-numbers (step) (cons (first step) (length step))))
             (and (equal old-before before) (equal old-result result)
                  (equal (mapcar #'but-numbers old-steps) (mapcar #'but-numbers steps))))))))

(defun only-alike-slivers-added-p (old new)
  "True if all that differs between the lines OLD and NEW is that NEW has some slivers of loops more
often than OLD, which has each of them at least once in the same place."
  (and (equal (line-version old) (line-version new))
       (equal '("loop-parts") (mapcar #'first (differing-fields old new)))
       (equal (last (fields old)) (last (fields new)))
       (let ((was (line-value "loop-parts" old)) (is (line-value "loop-parts" new)))
         (loop for row in (remove-duplicates (append was is) :test #'equal)
               for before = (count row was :test #'equal)
               for after = (count row is :test #'equal)
               always (or (= before after)
                          (and (= (first row) (second row)) (< 0 before after)))))))

(defun only-channel-order-differs-p (old new)
  "True if all that differs between the lines OLD and NEW is the order in which some regions list
their channels. Edits of a region change the same channels then; only COPY uses the order. This is
known difference 8 in the plan of S1c."
  (flet ((in-order (row) (append (subseq row 0 3) (list (sort (copy-list (fourth row)) #'<)) (nthcdr 4 row))))
    (and (equal (line-version old) (line-version new))
         (equal '("regions") (mapcar #'first (differing-fields old new)))
         (equal (last (fields old)) (last (fields new)))
         (equal (mapcar #'in-order (line-value "regions" old)) (mapcar #'in-order (line-value "regions" new))))))

(defun known-difference (old new)
  "The first of the kinds in *KNOWN-DIFFERENCES* for the chain of the lines OLD and NEW that is
all that differs between them, or NIL:
  :SILENT-COVERAGE   the regions on silent channels, and on the others only the names that the
                     log gives to copies;
  :LISTED-ONCE       a region that the old code lists more than once, and the new code less often,
                     on the same channels;
  :PLACES            the order of regions that start at one frame;
  :COPY-NAMES        the names that the log gives to copies;
  :LOOP-NAMES        which loops have which name;
  :STEP-LOOP-NAMES   which loops the steps of a region function have; or
  :ALIKE-SLIVERS     slivers of a loop that a merge kept apart, where the old code made them one."
  (let ((kinds (rest (assoc (line-chain old) *known-differences* :test #'string=))))
    (when (and (member :loop-names kinds) (only-loop-names-differ-p old new))
      (return-from known-difference :loop-names))
    (when (and (member :step-loop-names kinds) (only-step-loop-names-differ-p old new))
      (return-from known-difference :step-loop-names))
    (when (and (member :alike-slivers kinds) (only-alike-slivers-added-p old new))
      (return-from known-difference :alike-slivers))
    (when (and kinds
               (equal (line-version old) (line-version new))
               (equal '("regions") (mapcar #'first (differing-fields old new)))
               (subsetp (line-kinds new) (line-kinds old)))
      (let* ((channels (loop for c below (second (line-value "size" old)) collect c))
             (heard (set-difference channels (line-value "silent" old)))
             (old-rows (line-value "regions" old)) (new-rows (line-value "regions" new)))
        (flet ((on-channels (line)
                 (remove-duplicates (regions-by-channel line channels) :test #'equal)))
          (find-if (lambda (kind)
                     (ecase kind
                       (:silent-coverage (copies-renamed-p (rows-on old heard) (rows-on new heard)))
                       (:listed-once (and (listed-less-p old-rows new-rows)
                                          (equal (on-channels old) (on-channels new))))
                       (:places (and (equal (sort-rows old-rows) (sort-rows new-rows))
                                     (equal (mapcar #'second old-rows) (mapcar #'second new-rows))))
                       (:copy-names (copies-renamed-p old-rows new-rows))
                       ((:loop-names :step-loop-names :alike-slivers) nil))) ; seen to above
                   kinds))))))

(defun loop-warnings (rows)
  "The warnings about loops that are ROWS of a LOOP-HISTORY."
  (loop for (nil start end) in rows collect (loop-warning start end)))

(defun loops-warned-about (messages others expected unlost)
  "Which loops the MESSAGES of the old code, all about loops of other sounds, are about: a name for
each, or :UNDECIDED. OTHERS are the rows of those loops. A message that's among those for the rows
EXPECTED is about the same loop. The rest are about the other loops of EXPECTED, in versions that
have them where the message says, or else about loops that have their names in UNLOST."
  (let ((left (copy-list expected)) (names (make-list (length messages) :initial-element nil)))
    (flet ((find-loops (possible)
             (loop for message in messages
                   for cell on names
                   unless (first cell)
                     do (setf (first cell) (funcall possible message)))))
      (find-loops (lambda (message)
                    (let ((row (find message left :key (lambda (row) (first (loop-warnings (list row))))
                                                  :test #'string=)))
                      (when row
                        (setf left (remove row left))
                        (fourth row)))))
      (flet ((names-there (message)
               (loop for row in others
                     when (string= message (first (loop-warnings (list row)))) collect (fourth row))))
        (find-loops (lambda (message)
                      (let ((row (find-if (lambda (row) (member (fourth row) (names-there message))) left)))
                        (when row
                          (setf left (remove row left))
                          (fourth row)))))
        (find-loops (lambda (message)
                      (let ((name (find-if (lambda (name) (member name unlost)) (names-there message))))
                        (when name
                          (setf unlost (remove name unlost))
                          name)))))
      (if (or left (member nil names)) :undecided names))))

(defun judged-warnings (old new)
  "How the warnings of the lines OLD and NEW of one region function that uses other sounds differ,
if that's all that does and the new ones are right: a list of :MISSING, :ORDER and :POSITION.
If not, NIL, and why the new ones aren't right if only warnings differ. The old code judged what a
step loses before it put the pieces of its version back together. So it warned about loops that no
step lost, or too early, or about another version of a loop.
Right is what EXPECTED-WARNINGS works out from the LOOP-HISTORY. Both lines have to agree in that by
name, and to give the same there: two versions of a loop have one name but not one position, so if NEW
took a loop from the wrong one, its history and its warning would be wrong together.
Both have to have all warnings about the edited sound, first and alike. Each of the others in OLD
has to be about another sound's loop that NEW warns about too, or that no step lost and the result
hasn't got."
  (flet ((no (why) (return-from judged-warnings (values nil why))))
    (unless (and (equal (line-version old) (line-version new))
                 (not (line-error-p old)) (not (line-error-p new))
                 (equal '("warnings") (mapcar #'first (differing-fields old new)))
                 (equal (first (last (fields old))) (first (last (fields new)))))
      (no nil))
    (let ((old-history (line-value "history" old)) (history (line-value "history" new))
          (was (line-value "warnings" old)) (is (line-value "warnings" new)))
      (unless (and old-history history) (no "warnings of another edit than a region function"))
      (unless (equal (multiple-value-list (expected-warnings old-history))
                     (multiple-value-list (expected-warnings history)))
        (no "warnings about another version of a loop"))
      (multiple-value-bind (own others lost kept) (expected-warnings history)
        (when (eq own :undecided) (no "warnings about a loop that can't be told"))
        (unless (equal is (loop-warnings (append own others))) (no "wrong warnings"))
        (let* ((count (length own)) (names (mapcar #'fourth others))
               (edited (mapcar #'fourth (first (first history))))
               (rows (remove-if (lambda (row) (member (fourth row) edited))
                                (apply #'append (rest (first history)))))
               (unlost (set-difference (remove-duplicates (mapcar #'fourth rows)) (append lost kept))))
          (unless (and (<= count (length was)) (equal (subseq was 0 count) (subseq is 0 count)))
            (no "warnings about the edited sound"))
          (let* ((old-messages (nthcdr count was)) (messages (nthcdr count is))
                 (old-names (loops-warned-about old-messages rows others unlost)))
            (when (eq old-names :undecided) (no "warnings that the old code hasn't, or about other loops"))
            (or (append (when (set-difference old-names names) '(:missing))
                        (unless (equal names (remove-if-not (lambda (name) (member name names)) old-names))
                          '(:order))
                        (unless (subsetp (mapcar #'list names messages) (mapcar #'list old-names old-messages)
                                         :test #'equal)
                          '(:position)))
                (no "warnings"))))))))

(defun chain-reader (stream)
  "Returns a function that gives the lines of the next chain in STREAM, or NIL at the end."
  (let ((next (read-line stream nil)))
    (lambda ()
      (when next
        (loop with chain = (line-chain next)
              collect next
              do (setf next (read-line stream nil))
              while (and next (string= chain (line-chain next))))))))

(defun print-difference (old new why old-lines)
  "Shows where the lines OLD and NEW differ, one of which can be NIL, WHY that's wrong, and
the edits in OLD-LINES, the chain, that led to them."
  (destructuring-bind (place what . fields) (fields (or old new))
    (declare (ignore fields))
    (format t "~&~%~A, version ~A: ~A~%  The chain up to there; edits name their sources by step:~%"
            place what why)
    (loop for line in old-lines
          for (step what edit size) = (fields line)
          when (string= what ":RESULT")
            do (format t "    ~A: ~A, ~A~%" (subseq step (+ 6 (search " step " step))) edit size)
          until (string= step place))
    (cond ((null old) (format t "  Only the new log has this version.~%"))
          ((null new) (format t "  Only the old log has this version.~%"))
          ((not (equal (line-version old) (line-version new)))
           ;; The fourth field is the size, or the error that ended the chain.
           (format t "  The new log has another version here:~{ ~A~}~%" (subseq (fields new) 0 4)))
          (t (loop for (nil old-field new-field) in (differing-fields old new)
                   do (format t "  old: ~A~%  new: ~A~%" old-field new-field))
             (format t "  The old code ~A.~%  The new code ~A.~%"
                     (first (last (fields old))) (first (last (fields new))))))))

(defun read-log-header (in path)
  "Reads the first line of the log IN, from PATH, prints it, and returns its fields."
  (let ((header (read-line in nil)))
    (unless (uiop:string-prefix-p "code " header)
      (error "~A doesn't start with the code that made it, so it isn't a log." path))
    (format t "~&~A~%~{  ~A~%~}" path (fields header))
    (fields header)))

(defun print-counts (title table)
  "Prints the numbers in TABLE, highest first, under TITLE."
  (when (plusp (hash-table-count table))
    (format t "~A~%" title)
    (loop for (key . count) in (sort (loop for key being the hash-keys of table using (hash-value count)
                                           collect (cons key count))
                                     (lambda (a b) (or (> (cdr a) (cdr b))
                                                       (and (= (cdr a) (cdr b)) (string< (car a) (car b))))))
          do (format t "  ~8:D  ~A~%" count key))))

(defun stress-compare (old-path new-path &key (show 5))
  "Compares two logs of the same seeds from two versions of the code. Returns true if they have
the same versions, no errors, and differ only where the old code is wrong by the model and
the new code right, where copies of one region changed places, where copies of a loop swapped
names, where regions list the same channels in another order, where JUDGED-WARNINGS finds the new
warnings right, or as *KNOWN-DIFFERENCES* says.
Prints the first line that breaks this in each of the first SHOW chains with any, and counts by
kind."
  (let ((lines 0) (differing 0) (old-wrong 0) (new-wrong 0) (errors 0) (chains 0)
        (places 0) (only-places 0) (swapped 0) (swapped-chains '()) (reordered 0) (known 0) (known-chains '())
        (judged 0) (judged-chains '()) (judged-kinds (make-hash-table :test #'equal))
        (bad 0) (bad-chains '()) (expected 0) (other-code-p nil)
        (accepted (make-hash-table :test #'equal)) (rejected (make-hash-table :test #'equal)))
    (flet ((bad (old new why chain)
             (incf bad)
             (incf (gethash (format nil "~A: ~A" (subseq (first chain) 0 (search " seed " (first chain))) why)
                            rejected 0))
             (unless (equal (line-chain (first chain)) (first bad-chains))
               (push (line-chain (first chain)) bad-chains)
               (when (<= (length bad-chains) show) (print-difference old new why chain)))))
      (with-open-file (old-in old-path :external-format :utf-8)
        (with-open-file (new-in new-path :external-format :utf-8)
          (destructuring-bind (old-source old-hash . old-chains) (read-log-header old-in old-path)
            (declare (ignore old-source))
            (destructuring-bind (new-source new-hash . new-chains) (read-log-header new-in new-path)
              (declare (ignore new-source))
              (setf other-code-p (string/= old-hash new-hash)
                    expected (parse-integer (second old-chains) :start (length "chains ")))
              (unless (equal old-chains new-chains)
                (error "The logs weren't made with the same seeds and generators."))))
          (loop with next-old = (chain-reader old-in) and next-new = (chain-reader new-in)
                for old-lines = (funcall next-old)
                for new-lines = (funcall next-new)
                while (or old-lines new-lines)
                do (unless (and old-lines new-lines
                                (string= (line-chain (first old-lines)) (line-chain (first new-lines))))
                     (error "The logs hold different chains: ~A in ~A, ~A in ~A."
                            (if old-lines (line-chain (first old-lines)) "none left") old-path
                            (if new-lines (line-chain (first new-lines)) "none left") new-path))
                   (incf chains)
                   (when (or (some #'line-error-p old-lines) (some #'line-error-p new-lines)) (incf errors))
                   (loop for k below (max (length old-lines) (length new-lines))
                         for old = (nth k old-lines)
                         for new = (nth k new-lines)
                         do (incf lines)
                            (when (and old (line-kinds old)) (incf old-wrong))
                            (when (and new (line-kinds new)) (incf new-wrong))
                            (unless (same-line-p old new)
                              (incf differing)
                              (multiple-value-bind (kinds why)
                                  (if (and old new) (fixed-kinds old new) (values nil "missing from a log"))
                                (multiple-value-bind (warning-kinds wrong)
                                    (when (and (null kinds) old new) (judged-warnings old new))
                                  (cond ((and (null kinds) old new (loop-names-swapped-p old new))
                                         (incf swapped)
                                         (pushnew (line-chain old) swapped-chains :test #'string=))
                                        ((and (null kinds) old new (only-channel-order-differs-p old new))
                                         (incf reordered))
                                        ((and (null kinds) old new (known-difference old new))
                                         (incf known)
                                         (pushnew (line-chain old) known-chains :test #'string=))
                                        (warning-kinds
                                         (incf judged)
                                         (pushnew (line-chain old) judged-chains :test #'string=)
                                         (dolist (kind warning-kinds)
                                           (incf (gethash (string-downcase kind) judged-kinds 0))))
                                        ((null kinds) (bad old new (or wrong why) (if old old-lines new-lines)))
                                        ((equal kinds '(:places)) (incf only-places)))
                                  (when (member :places kinds) (incf places))
                                  (dolist (kind (remove :places kinds))
                                    (incf (gethash (printed kind) accepted 0)))))))))))
    (when (> (length bad-chains) show)
      (format t "~&~%... and ~:D more chains.~%" (- (length bad-chains) show)))
    (format t "~&~%~:D versions. By the model, the old code is wrong in ~:D and the new code in ~:D.~%"
            lines old-wrong new-wrong)
    (format t "~:D differ: in ~:D the new code is right where the old code is wrong, in ~:D not.~%"
            differing (- differing bad only-places swapped reordered known judged)
            (+ bad only-places swapped reordered known judged))
    (format t "Copies of one region changed places in ~:D, in ~:D of them with nothing else.~%"
            places only-places)
    (format t "Copies of a loop in one place swapped names in ~:D, in ~:D chain~:P, with nothing else.~%"
            swapped (length swapped-chains))
    (format t "Regions list the same channels in another order in ~:D, with nothing else.~%" reordered)
    (format t "In ~:D, in ~:D chain~:P, only warnings about loops of other sounds differ, ~
               and the new ones are right.~%"
            judged (length judged-chains))
    (print-counts "How the old warnings differ from those (a version can have several):" judged-kinds)
    (format t "~:D are known differences~@[, in ~{~A~^, ~}~].~%" known (reverse known-chains))
    (print-counts "What the new code gets right (a version can have several):" accepted)
    (print-counts "What else differs:" rejected)
    (unless other-code-p
      (format t "Both logs are from the same segments.lisp, so this says nothing about a change.~%"))
    (let ((no-errors-p (report-errors errors)) (complete-p (report-chains chains expected)))
      (and other-code-p no-errors-p complete-p (plusp lines) (zerop bad)))))

;;; Timings

(defun measure-row (name divisor thunk)
  "Prints the time and the allocation of THUNK, the fastest of 5 runs, divided by DIVISOR."
  (sb-ext:gc :full t)
  (let ((ticks most-positive-fixnum) (bytes 0))
    (loop repeat 5
          do (let ((consed (sb-ext:get-bytes-consed)) (start (get-internal-real-time)))
               (funcall thunk)
               (let ((took (- (get-internal-real-time) start)))
                 (when (< took ticks)
                   (setf ticks took bytes (- (sb-ext:get-bytes-consed) consed))))))
    (format t "~&~66A ~9,2F ms ~9,2F MB~%" name
            (/ ticks divisor internal-time-units-per-second 1/1000) (/ bytes divisor 1000000))
    (finish-output)))

(defun many-regions (count)
  "4 frames for each of COUNT regions, all of them different ones."
  (make-sound-from-arrays (make-array (* 4 count) :initial-element 0.0d0) :sample-rate 1000 :format :f64
                          :regions (loop for k below count collect (make-region k (* 4 k) (* 4 (1+ k))))))

(defun stress-timing ()
  "Prints how long single edits take, the fastest of 5 runs, and what they allocate. Nothing
else should run on the machine. Returns true."
  (labels ((row (name thunk &key (times 1))
             (measure-row name times (lambda () (loop repeat times do (funcall thunk)))))
           (cut-one (s) (cut s (fr 6) (fr 10)))
           (reverse-left (s)
             (destructuring-bind (left right) (split-channels s)
               (merge-channels (list (reverse-sound left) right))))
           (sliver-copies (count)
             ;; A step cuts off a sliver of the loop, and a later one repeats it.
             (muffling
               (apply-to-region (looped-sound 4 '(0 3)) nil
                                (lambda (x)
                                  (let ((y (apply-to-region x (span 2 4) (lambda (q) (test-scale-sound q 1))
                                                            :crossfade 0)))
                                    (repeat (trim y (fr 0) (fr 2)) count))))))
           (moving-stretches (count)
             (let ((s (add-region (float-sound 2000) :r (fr 0) (fr 2000))))
               (dotimes (i count s)
                 (let ((a (* 3 (mod i 40))))
                   (setf s (apply-to-region s (span a (+ a 200))
                                            (lambda (q) (test-scale-sound q (if (evenp i) 203 197)))
                                            :crossfade 0)))))))
    (loop for copies in '(1600 16000)
          for times in '(100 10)
          for s = (repeat (marked-sound 4 :r) copies)
          for stereo = (merge-channels (list s s))
          do (flet ((row (name thunk &key (times 1))
                      (row (format nil "~A, ~:D copies" name copies) thunk :times times)))
               (row "One cut" (lambda () (cut-one s)) :times times)
               (row "APPLY-TO-REGION on 100 frames, 3 steps"
                    (lambda ()
                      (apply-to-region s (span 100 200)
                                       (lambda (x) (reverse-sound (reverse-sound (gain x -3.0d0))))
                                       :crossfade 0)))
               (row "Region function on the whole sound, 3 steps"
                    (lambda ()
                      (apply-to-region s nil (lambda (x) (reverse-sound (reverse-sound (cut-one x)))))))
               (row "Split, reverse a channel, merge, in one function"
                    (lambda () (apply-to-region stereo nil #'reverse-left)))
               (row "Mix two channels"
                    (lambda () (remix stereo '((0.8d0 0.2d0) (0.2d0 0.8d0)))))))
    (let ((labelled (repeat (add-label (silent-sound 4) :l (fr 0) :end (fr 4)) 16000))
          (looped (repeat (looped-sound 4 '(0 4)) 16000)))
      (row "One cut, 16,000 labels" (lambda () (cut-one labelled)) :times 10)
      (row "One cut, 16,000 loops" (lambda () (muffling (cut-one looped))) :times 10))
    (dolist (count '(1000 4000))
      (row (format nil "One cut sliver repeated ~:D times" count) (lambda () (sliver-copies count))))
    (dolist (count '(50 200))
      (measure-row (format nil "Moving region stretch, each of ~D" count) count
                   (lambda () (moving-stretches count))))
    ;; Going on 40 frames and back a little less, each leg meets about 10 regions.
    (let ((s (many-regions 1000))
          (turns (loop for turn from 0 to 1000
                       collect (fr (+ (floor (* turn 3950) 1000) (if (oddp turn) 40 0))))))
      (row "ZIGZAG with 1,000 legs over 1,000 regions" (lambda () (zigzag s turns)))))
  t)

;;; Command line

(defparameter *stress-usage*
  "Usage: lisp/sound/test.sh stress MODE
  model SEED          run random chains against the reference model
  log SEED FILE       write a line for each version that random chains make
  compare OLD NEW     compare two logs, from two versions of the code
  timing              time single edits; run nothing else meanwhile
SEED is a whole number, the first of 14 seeds in a row.")

(defun stress-main (arguments)
  "Runs the stress mode that ARGUMENTS ask for: the directory that relative file names
start from, then the mode and what it takes. Leaves Lisp with exit code 0 if all is well, 1 if
a check failed, or 2 if ARGUMENTS make no sense."
  (destructuring-bind (directory &optional mode &rest rest) arguments
    (labels ((usage ()
               (format *error-output* "~A~%" *stress-usage*)
               (uiop:quit 2))
             (number (string)
               (if (and (plusp (length string)) (every #'digit-char-p string))
                   (parse-integer string)
                   (usage)))
             (file (name)
               (merge-pathnames (uiop:parse-native-namestring name)
                                (uiop:parse-native-namestring directory :ensure-directory t)))
             (asked-for-p (name count)
               (and (equal mode name) (= count (length rest))))
             (run ()
               (cond ((asked-for-p "model" 1) (stress-model (number (first rest))))
                     ((asked-for-p "log" 2) (stress-log (number (first rest)) (file (second rest))))
                     ((asked-for-p "compare" 2) (stress-compare (file (first rest)) (file (second rest))))
                     ((asked-for-p "timing" 0) (stress-timing))
                     ;; What RUN-IN-PROCESSES starts.
                     ((asked-for-p "work" 4)
                      (destructuring-bind (what first-seed seeds path) rest
                        (work what (number first-seed) (number seeds) (file path))
                        t))
                     (t (usage)))))
      ;; Otherwise it would be 0, as if all were well.
      (sb-sys:enable-interrupt sb-unix:sigterm
                               (lambda (&rest arguments)
                                 (declare (ignore arguments))
                                 (sb-ext:exit :code 1)))
      ;; test.sh would leave Lisp at once on an error, and RUN-IN-PROCESSES has to clean up.
      (uiop:quit (if (handler-case (run)
                       (error (c) (format *error-output* "~&ERROR: ~A~%" c) nil))
                     0
                     1)))))
