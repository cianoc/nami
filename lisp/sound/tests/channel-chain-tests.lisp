(in-package #:nami-sound/tests)

;;;; Chains of small pieces (see reference-model-tests.lisp) in which single channels are
;;;; split off, edited apart and merged by separate edits, not only inside a region
;;;; function. Versions of one and of two channels are mixed freely.

(defun random-channel-edit (sizes rng &key (region-functions 0))
  "Like RANDOM-PIECE-EDIT, but 40 in 100 edits split off a channel, scale a mono version
to a few frames, merge two mono versions, or swap or mix channels. The second value is an
edit to make right after it, or NIL: a merge whose second version had to be trimmed or
scaled first. A version is never merged with itself."
  (labels ((numbers (channels)
             (loop for size in sizes for k from 0 when (= channels (cdr size)) collect k))
           (frames (k) (car (nth k sizes)))
           (any (from) (nth (random (length from) rng) from))
           (merge-with-another (left mono)
             (let ((others (remove left mono)) (n (frames left)))
               (when others
                 (let* ((right (any others)) (length (frames right)))
                   (if (= n length)
                       (list :merge (list left right) '())
                       (values (if (and (< n length) (zerop (random 2 rng)))
                                   (list :trim (list right) (list 0 n))
                                   (list :scale (list right) (list n)))
                               (list :merge (list left (length sizes)) '()))))))))
    (let ((roll (random 100 rng)) (mono (numbers 1)) (stereo (numbers 2)))
      (cond ((< roll 12) (when stereo (list :split (list (any stereo)) (list (random 2 rng)))))
            ((< roll 20) (when mono (list :scale (list (any mono)) (list (1+ (random 4 rng))))))
            ((< roll 36) (when mono (merge-with-another (any mono) mono)))
            ((< roll 40) (when stereo
                           (list (if (zerop (random 2 rng)) :swap :blend) (list (any stereo)) '())))
            (t (random-piece-edit sizes rng :region-functions region-functions))))))

(defun recipe-mixes-channels-p (recipe)
  "True if RECIPE has a :BLEND that isn't a step of a region function."
  (and (consp recipe)
       (or (eq :blend (first recipe))
           (some #'recipe-mixes-channels-p
                 (if (eq :edit-region (first recipe)) (list (second recipe)) (rest recipe))))))

(defun chain-mismatches (version lost warnings)
  "VERSION-MISMATCHES, without exactness where RECIPE-EXACTNESS can't tell: it doesn't
know that a :BLEND changes samples, unless a region function does it."
  (let ((mismatches (version-mismatches version lost warnings)))
    (if (recipe-mixes-channels-p (version-recipe version))
        (remove :exactness mismatches :key #'first)
        mismatches)))

(defun run-edit-chain (original count random-edit visit)
  "Applies up to COUNT random edits, each to any of the versions made so far, starting
with ORIGINAL. RANDOM-EDIT gets their sizes, as RANDOM-PIECE-EDIT does, and returns an edit
like it, and maybe a second one to make right after it, which doesn't count. After each
edit VISIT gets the edit, the new version, the loops lost by the model and the warnings.
The chain ends early if it returns true."
  (let ((versions (list original)))     ; oldest first
    (loop repeat count
          do (dolist (edit (multiple-value-list
                            (funcall random-edit
                                     ;; The model's sizes, so the edits can't depend on the code.
                                     (loop for v in versions
                                           collect (cons (ref-frames (version-model v))
                                                         (ref-channels (version-model v)))))))
               (when edit
                 (destructuring-bind (op sources arguments) edit
                   (multiple-value-bind (new lost warnings)
                       (apply-piece-edit op (loop for k in sources collect (nth k versions)) arguments)
                     (when (funcall visit edit new lost warnings) (return-from run-edit-chain))
                     (setf versions (append versions (list new))))))))))

(defun random-channel-chain (rng region-functions start visit)
  "One chain of 5 to 14 edits on a stereo sound of 3 to 16 frames. START gets the original
and its loops, VISIT is as for RUN-EDIT-CHAIN."
  (multiple-value-bind (s m loops) (random-small-pair (+ 3 (random 14 rng)) 2 rng)
    (let ((original (make-version 's s m)))
      (funcall start original loops)
      (run-edit-chain original (+ 5 (random 10 rng))
                      (lambda (sizes)
                        (random-channel-edit sizes rng :region-functions region-functions))
                      visit))))

(defun run-channel-chains (trials seed &key (region-functions 0))
  "Runs TRIALS random chains, each up to its first mismatch. Returns (VALUES MISMATCHES
STATISTICS), as RUN-PIECE-CHAINS does. :MERGE counts only merges of two versions that were
made differently."
  (let ((rng (sb-ext:seed-random-state seed)) (mismatches '()) (stats (make-hash-table)))
    (dotimes (trial trials (values (nreverse mismatches) stats))
      (let (frames loops)
        (random-channel-chain
         rng region-functions
         (lambda (original its-loops)
           (setf frames (ref-frames (version-model original)) loops its-loops))
         (lambda (edit new lost warnings)
           (destructuring-bind (op left &optional right &rest more) (version-recipe new)
             (declare (ignore more))
             (unless (and (eq op :merge) (equal left right))
               (incf (gethash (first edit) stats 0))))
           (let ((wrong (chain-mismatches new lost warnings)))
             (when wrong
               (push (list :seed seed :trial trial :frames frames :channels 2 :loops loops
                           :recipe (version-recipe new) :mismatches wrong)
                     mismatches)
               t))))))))

(define-test channel-chain-tests
  :parent nami-sound/tests
  ;; Channels split off, edited apart and merged as separate edits, with region functions
  ;; among them, match the reference model exactly. `lisp/sound/test.sh stress model` runs
  ;; many more.
  (multiple-value-bind (mismatches stats) (run-channel-chains 400 20261230 :region-functions 2)
    (is equal '() (subseq mismatches 0 (min 3 (length mismatches))))
    (true (> (gethash :merge stats 0) 60))))
