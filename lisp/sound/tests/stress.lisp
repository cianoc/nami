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
;;;; what the model can't judge: the order of annotations, spans, copies, names, metadata
;;;; and segment maps.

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

(defstruct (generator (:constructor make-generator (name model-chains run log-chains chain)))
  name
  model-chains ; how many a MODEL run makes for each seed
  run          ; (TRIALS SEED) -> a plist for each chain with a mismatch, and maybe more values
  log-chains   ; the same two for a LOG run
  chain)       ; the chain function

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
                          50 #'real-operation-chain))))

;;; Several processes

(defun printed (value)
  "VALUE on one line."
  (let ((*print-pretty* nil)) (prin1-to-string value)))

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
each one wrote, in the order of their seeds. Signals an error if one of them failed."
  (let* ((each (/ *seeds* *processes*))
         (script (namestring (asdf:system-relative-pathname "nami-sound" "test.sh")))
         (processes
           (loop for first-seed from seed by each repeat *processes*
                 for path = (make-temp-audio-path "stress" "txt")
                 collect (list path first-seed
                               (uiop:launch-program
                                (list "sh" script "stress" "work" mode (princ-to-string first-seed)
                                      (princ-to-string each) (namestring path))
                                :output :interactive :error-output :interactive)))))
    (unwind-protect
         (let ((failed (loop for (nil first-seed process) in processes
                             unless (zerop (uiop:wait-process process)) collect first-seed)))
           (when failed
             (error "The process~P for the ~D seeds from ~{~D~^ and ~} on failed, so there's no result."
                    (length failed) each failed))
           (loop for (path) in processes do (funcall function path)))
      (loop for (path) in processes when (probe-file path) do (delete-file path)))))

;;; Against the model

(defun write-mismatches (seed out)
  "Writes (GENERATOR CHAINS MISMATCHES) to OUT for each generator."
  (dolist (g *generators*)
    (format out "~A~%"
            (printed (list (generator-name g) (generator-model-chains g)
                           ;; An error in one chain ends those of its generator for this seed.
                           (handler-case (funcall (generator-run g) (generator-model-chains g) seed)
                             (error (c) (list (list :seed seed :trial :unknown
                                                    :error (substitute #\Space #\Newline
                                                                       (princ-to-string c))))))))))
  (clear-cache))

(defun print-mismatch (name mismatch)
  (format t "~&~%Mismatch in ~A" name)
  (loop for (key value) on mismatch by #'cddr
        do (format t "~%  ~(~A~): ~A" key (printed value)))
  (terpri))

(defun stress-model (seed)
  "Prints the first mismatches of each chain that has any, then how many chains of each
generator do. Returns true if none does."
  (let ((totals (loop for g in *generators* collect (list (generator-name g) 0 0))))
    (run-in-processes "model" seed
      (lambda (path)
        (let ((*package* (find-package '#:nami-sound/tests)))
          (with-open-file (in path :external-format :utf-8)
            (loop for row = (read in nil) while row
                  do (destructuring-bind (name chains mismatches) row
                       (dolist (mismatch mismatches) (print-mismatch name mismatch))
                       (let ((total (assoc name totals :test #'string=)))
                         (incf (second total) chains)
                         (incf (third total) (length mismatches)))))))))
    (format t "~&~%Seeds ~D to ~D~%~32A ~9@A ~12@A~%" seed (+ seed *seeds* -1)
            "generator" "chains" "mismatching")
    (loop for (name chains wrong) in totals do (format t "~32A ~9:D ~12:D~%" name chains wrong))
    (let ((wrong (reduce #'+ totals :key #'third)))
      (format t "~32A ~9:D ~12:D~%" "all" (reduce #'+ totals :key #'second) wrong)
      (zerop wrong))))

;;; Log lines
;;;
;;; A line has these fields, with tabs between them: the generator, seed, trial and step; the
;;; version, :RESULT for what the edit made, or as in VERSIONS-INSIDE; the edit; what
;;; VERSION-LOG-LINE gives; and the model's verdict.

(defstruct names
  "How the annotations, copies and loop names of a chain are written: :N5.2 is the second that
first appeared on the chain's line 5. Counting from 1 on each line, one more or less of them
on a line doesn't change how those that appear later are written."
  (table (make-hash-table :test #'equal)) (line 1) (count 0)
  loops) ; what LOOP-NAME-MISMATCHES has found out: (NAME-IN-THE-MODEL . NAMES-IN-THE-CODE)s

(defun next-line (names)
  (incf (names-line names))
  (setf (names-count names) 0))

(defun name-of (names kind number)
  "How NUMBER, which the code gave to something of KIND, is written."
  (let ((key (cons kind number)))
    (or (gethash key (names-table names))
        (setf (gethash key (names-table names))
              (intern (format nil "N~D.~D" (names-line names) (incf (names-count names)))
                      :keyword)))))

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
order the code has them. NAMES is the chain's."
  (let ((s (version-sound version)))
    (flet ((id (number) (name-of names :annotation number))
           (copy (number) (if (eql 0 number) 0 (name-of names :copy number))))
      (tabbed
       (loop for (field value)
               on (list
                   :size (list (sound-frames s) (sound-channels s) (sound-rate s) (sound-format s))
                   :exact (nami-sound::sound-exact-pcm-bits s)
                   :dither-none (nami-sound::sound-dither-none-bits s)
                   :regions
                   (loop for r in (sound-regions s)
                         collect (list (region-name r) (region-start r) (region-end r)
                                       (region-channels r) (region-text r)
                                       (id (nami-sound::region-id r)) (copy (nami-sound::region-copy r))
                                       (span-rows (nami-sound::region-spans r))))
                   :labels
                   (loop for l in (sound-labels s)
                         collect (list (label-name l) (label-start l) (label-end l) (label-text l)
                                       (id (nami-sound::label-id l)) (copy (nami-sound::label-copy l))
                                       (span-rows (nami-sound::label-spans l))))
                   :marks
                   (loop for m in (sound-marks s)
                         collect (list (mark-name m) (mark-position m) (mark-text m)
                                       (id (nami-sound::mark-id m))))
                   ;; Whole loops, and the parts of those that were cut into.
                   :loops
                   (loop for tr in (nami-sound::sound-loop-tracks s)
                         collect (list (nami-sound::loop-track-start tr) (nami-sound::loop-track-end tr)
                                       (nami-sound::loop-track-mode tr) (nami-sound::loop-track-count tr)
                                       (nami-sound::loop-track-length tr)
                                       (id (nami-sound::loop-track-id tr))
                                       (copy (nami-sound::loop-track-copy tr))
                                       (name-of names :loop (nami-sound::loop-track-name tr))
                                       (span-rows (nami-sound::loop-track-spans tr))))
                   :metadata (sorted-plist (sound-metadata s))
                   :warnings warnings
                   :map (map-rows (nami-sound::sound-segment-map s)))
             by #'cddr
             collect (format nil "~(~A~) ~A" field (printed value)))))))

(defun loop-name-mismatches (version names)
  "Loops, and parts of loops, of VERSION that the code takes for others than the model does:
((:LOOP-NAME START END)) for the first, or NIL. Names differ between the two, so this keeps
track in NAMES of which goes with which. Several loops on the same frames can go with each
other in any way that fits what came before. VERSION-MISMATCHES sees such a mistake only
once it leads to a wrong warning."
  (let* ((version-loops
           (append (loop for run in (ref-runs (version-model version) :loop)
                         collect (list (list (second run) (third run) (ref-whole-loop-p run))
                                       (cell-name (first (fifth run))) nil))
                   (loop for tr in (nami-sound::sound-loop-tracks (version-sound version))
                         when (< (nami-sound::loop-track-start tr) (nami-sound::loop-track-end tr))
                           collect (list (list (nami-sound::loop-track-start tr)
                                               (nami-sound::loop-track-end tr)
                                               (nami-sound::%whole-loop-p tr))
                                         nil (nami-sound::loop-track-name tr)))))
         (places (remove-duplicates (mapcar #'first version-loops) :test #'equal)))
    (dolist (place places)
      (let* ((here (remove place version-loops :key #'first :test-not #'equal))
             (expected (remove-duplicates (remove nil (mapcar #'second here))))
             (got (remove-duplicates (remove nil (mapcar #'third here)))))
        ;; Where the numbers differ, the loops themselves do.
        (when (= (length expected) (length got))
          (dolist (name expected)
            (let* ((known (assoc name (names-loops names)))
                   (possible (if known
                                 (intersection (rest known) got)
                                 (remove-if (lambda (code-name)
                                              (loop for (other . code-names) in (names-loops names)
                                                      thereis (and (equal code-names (list code-name))
                                                                   (not (member other expected)))))
                                            got))))
              (cond ((null possible)
                     (return-from loop-name-mismatches (list (cons :loop-name (subseq place 0 2)))))
                    (known (setf (rest known) possible))
                    (t (push (cons name possible) (names-loops names)))))))))))

(defun verdict (mismatches)
  (if mismatches
      (format nil "differs from the model: ~A"
              (printed (remove-duplicates mismatches :from-end t :test #'equal)))
      "agrees with the model"))

(defun write-step (out place edit version warnings mismatches names)
  "Writes the lines for VERSION, which EDIT made, and those inside it to OUT."
  (flet ((line (what version warnings differs)
           (write-line (tabbed (list place (printed what) (format nil "edit ~A" (printed edit))
                                     (version-log-line version warnings names)
                                     (verdict differs)))
                       out)
           (next-line names)))
    ;; A key of MISMATCHES is a KIND, or (WHAT KIND) for the versions inside.
    (line :result version warnings
          (append (remove-if-not #'keywordp (mapcar #'first mismatches))
                  (mapcar #'first (loop-name-mismatches version names))))
    (loop for (what sound model) in (version-inside version)
          do (line what (make-version what sound model) '()
                   (loop for (key) in mismatches
                         when (and (consp key) (equal what (first key))) collect (second key))))))

(defun write-chain (generator seed trial out)
  "Writes the lines for one chain to OUT."
  (let ((names (make-names)) (step 0))
    (flet ((place () (format nil "~A seed ~D trial ~D step ~D" (generator-name generator) seed trial step)))
      (handler-case
          (funcall (generator-chain generator) (chain-rng seed trial)
                   (lambda (edit version warnings mismatches)
                     (write-step out (place) edit version warnings mismatches names)
                     (incf step)))
        ;; There's no version to go on from.
        (error (c)
          (write-line (tabbed (list (place) ":RESULT" "edit unknown"
                                    (format nil "error ~A" (substitute #\Space #\Newline
                                                                       (princ-to-string c)))
                                    (verdict '(:error))))
                      out))))))

(defun write-log (seed out)
  "Writes the lines for the chains that all generators make from SEED to OUT."
  (dolist (g *generators*)
    (dotimes (trial (generator-log-chains g)) (write-chain g seed trial out)))
  (clear-cache))

(defun stress-log (seed path)
  "Writes the log for *SEEDS* seeds from SEED on to PATH. Returns true."
  (let ((lines 0) (wrong 0))
    (call-with-output-file path
      (lambda (out)
        (run-in-processes "log" seed
          (lambda (part)
            (with-open-file (in part :external-format :utf-8)
              (loop for line = (read-line in nil) while line
                    do (write-line line out)
                       (incf lines)
                       (unless (line-agrees-p line) (incf wrong))))))))
    (format t "~&Seeds ~D to ~D: ~:D versions in ~A. The code differs from the model in ~:D of them.~%"
            seed (+ seed *seeds* -1) lines path wrong)
    t))

;;; Comparing logs

(defun fields (line)
  (uiop:split-string line :separator '(#\Tab)))

(defun line-agrees-p (line)
  (uiop:string-suffix-p line (verdict '())))

(defun line-chain (line)
  "The generator, seed and trial of LINE."
  (subseq line 0 (search " step " line)))

(defun line-version (line)
  "What tells which version LINE is about: its place in the chain, and the edit."
  (subseq (fields line) 0 3))

(defun chain-reader (stream)
  "Returns a function that gives the lines of the next chain in STREAM, or NIL at the end."
  (let ((next (read-line stream nil)))
    (lambda ()
      (when next
        (loop with chain = (line-chain next)
              collect next
              do (setf next (read-line stream nil))
              while (and next (string= chain (line-chain next))))))))

(defun print-difference (old new old-lines)
  "Shows where the lines OLD and NEW differ, one of which can be NIL, and the edits in
OLD-LINES, the chain, that led to them."
  (destructuring-bind (place what edit . old-fields) (fields (or old new))
    (declare (ignore edit))
    (format t "~&~%~A, version ~A~%  The chain up to there; edits name their sources by step:~%" place what)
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
          (t (loop for old-field in old-fields
                   for new-field in (nthcdr 3 (fields new))
                   unless (string= old-field new-field)
                     do (format t "  old: ~A~%  new: ~A~%" old-field new-field))
             (when (string= (car (last old-fields)) (car (last (fields new))))
               (format t "  both: ~A~%" (car (last old-fields))))))))

(defun stress-compare (old-path new-path &key (show 5))
  "Compares two logs of the same seeds. Returns true if they have the same versions, and
wherever a line differs, the old code is wrong by the model and the new code right. Prints
the first line that breaks this in each of the first SHOW chains with any."
  (let ((lines 0) (differing 0) (bad 0) (bad-chains '()) (old-wrong 0) (new-wrong 0))
    (flet ((bad (old new chain)
             (incf bad)
             (unless (equal (line-chain (first chain)) (first bad-chains))
               (push (line-chain (first chain)) bad-chains)
               (when (<= (length bad-chains) show) (print-difference old new chain)))))
      (with-open-file (old-in old-path :external-format :utf-8)
        (with-open-file (new-in new-path :external-format :utf-8)
          (loop with next-old = (chain-reader old-in) and next-new = (chain-reader new-in)
                for old-lines = (funcall next-old)
                for new-lines = (funcall next-new)
                while (or old-lines new-lines)
                do (unless (and old-lines new-lines
                                (string= (line-chain (first old-lines)) (line-chain (first new-lines))))
                     (error "The logs hold different chains, so they weren't made with the same ~
                             seeds and generators: ~A in ~A, ~A in ~A."
                            (if old-lines (line-chain (first old-lines)) "none left") old-path
                            (if new-lines (line-chain (first new-lines)) "none left") new-path))
                   (loop for k below (max (length old-lines) (length new-lines))
                         for old = (nth k old-lines)
                         for new = (nth k new-lines)
                         do (incf lines)
                            (when (and old (not (line-agrees-p old))) (incf old-wrong))
                            (when (and new (not (line-agrees-p new))) (incf new-wrong))
                            (unless (equal old new)
                              (incf differing)
                              (unless (and old new
                                           (equal (line-version old) (line-version new))
                                           (not (line-agrees-p old)) (line-agrees-p new))
                                (bad old new (if old old-lines new-lines)))))))))
    (when (> (length bad-chains) show)
      (format t "~&~%... and ~:D more chains.~%" (- (length bad-chains) show)))
    (format t "~&~%~:D versions. By the model, the old code is wrong in ~:D and the new code in ~:D.~%"
            lines old-wrong new-wrong)
    (format t "~:D differ: in ~:D the old code is wrong and the new code right, in ~:D not.~%"
            differing (- differing bad) bad)
    (and (plusp lines) (zerop bad))))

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
               (and (equal mode name) (= count (length rest)))))
      (uiop:quit
       (if (cond ((asked-for-p "model" 1) (stress-model (number (first rest))))
                 ((asked-for-p "log" 2) (stress-log (number (first rest)) (file (second rest))))
                 ((asked-for-p "compare" 2) (stress-compare (file (first rest)) (file (second rest))))
                 ((asked-for-p "timing" 0) (stress-timing))
                 ;; What RUN-IN-PROCESSES starts.
                 ((asked-for-p "work" 4)
                  (destructuring-bind (what first-seed seeds path) rest
                    (work what (number first-seed) (number seeds) (file path))
                    t))
                 (t (usage)))
           0
           1)))))
