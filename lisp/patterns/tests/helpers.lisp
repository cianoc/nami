;;;; Test helpers, shared by every test file.

(in-package #:nami-patterns/tests)

(defun evs (pattern start end &key (cycle 1) (seed 0) (pass 0) loop)
  "The events of PATTERN over [START, END) as lists (ws we ps pe value), in
query order. WS and WE are nil for a continuous event."
  (mapcar (lambda (e)
            (list (event-whole-start e) (event-whole-end e)
                  (event-part-start e) (event-part-end e)
                  (event-value e)))
          (query pattern start end
                 (make-context :cycle cycle :seed seed :pass pass :loop loop))))

(defun evs= (a b)
  "True when the event lists A and B have the same length and each pair is
equal: times by eql, values by value=."
  (and (= (length a) (length b))
       (every (lambda (x y)
                (and (eql (first x) (first y))
                     (eql (second x) (second y))
                     (eql (third x) (third y))
                     (eql (fourth x) (fourth y))
                     (value= (fifth x) (fifth y))))
              a b)))

;;; Fragments of one event need not be adjacent in query order: with
;;; simultaneous events a split query gives e1-part1, e2-part1, e1-part2,
;;; e2-part2. So fragments are joined by lookup, not by adjacency.
(defun defragment (events)
  "Join the fragments of each event: a fragment joins an earlier entry with
the same whole, a value= value and a part end equal to the fragment's part
start. EVENTS are (ws we ps pe value) lists. Continuous events (nil whole)
are never joined. Returns fresh lists, in order of each event's first
fragment."
  (let ((out '()))
    (dolist (e events (nreverse out))
      (let ((prev (and (first e)
                       (find-if (lambda (o)
                                  (and (eql (first o) (first e))
                                       (eql (second o) (second e))
                                       (eql (fourth o) (third e))
                                       (value= (fifth o) (fifth e))))
                                out))))
        (if prev
            (setf (fourth prev) (fourth e))
            (push (copy-list e) out))))))

(defun evs-same-set-p (a b)
  "True when the event lists A and B hold the same events, in any order:
each event of A matches a distinct event of B, times by eql, values by
value=."
  (and (= (length a) (length b))
       (let ((remaining (copy-list b)))
         (every (lambda (x)
                  (let ((y (find-if (lambda (y) (evs= (list x) (list y)))
                                    remaining)))
                    (when y
                      (setf remaining (delete y remaining :test #'eq :count 1))
                      t)))
                a))))

(defun split-consistent-p (pattern start end mid &rest ctx-args)
  "True when querying [START, END) gives the same events as querying
[START, MID) and [MID, END) and defragmenting the two results together.
The comparison is exact but ignores order. CTX-ARGS are keyword arguments
for make-context."
  (let ((ctx (apply #'make-context ctx-args)))
    (flet ((q (s e)
             (mapcar (lambda (ev)
                       (list (event-whole-start ev) (event-whole-end ev)
                             (event-part-start ev) (event-part-end ev)
                             (event-value ev)))
                     (query pattern s e ctx))))
      (evs-same-set-p (defragment (q start end))
                      (defragment (append (q start mid) (q mid end)))))))

(defun event->tuple (e)
  (list (event-whole-start e) (event-whole-end e)
        (event-part-start e) (event-part-end e)
        (event-value e)))

(defun check-query-properties (label pattern ctx a b splits
                               &key zw-strict-splits (check-wholes t))
  "Assert split-invariance and whole-completeness for PATTERN over [A, B) with CTX.
1. Every discrete event in the defragmented [A, B) query has ws <= ps <= pe <= we;
   when CHECK-WHOLES is true (the default), every event whose whole lies inside
   [A, B) (A <= ws and we <= B) has part = whole (ps = ws and pe = we).
   The part = whole check assumes the output's cuts line up with event
   boundaries; functions that cut events by design (such as LINGER 1/3 or ZOOM
   across event boundaries) do not satisfy it, and that is expected as in Tidal
   (pass :CHECK-WHOLES NIL for those).
2. For every split point M in SPLITS, defragmenting [A, M) ++ [M, B) matches
   the defragmented [A, B) query (same multiset of events), and a zero-width
   query at M emits parts [M, M) whose (ws we value) entries belong to the
   active events at M (matching count when M is in ZW-STRICT-SPLITS)."
  (let ((whole (defragment (mapcar #'event->tuple (query pattern a b ctx)))))
    (dolist (e whole)
      (destructuring-bind (ws we ps pe v) e
        (declare (ignore v))
        (when ws
          (true (<= ws ps pe we)
                "~A part [~S,~S) inside whole [~S,~S)" label ps pe ws we)
          (when (and check-wholes (<= a ws) (<= we b))
            (is eql ws ps "~A whole-in-span ps=ws (~S vs ~S)" label ps ws)
            (is eql we pe "~A whole-in-span pe=we (~S vs ~S)" label pe we)))))
    (dolist (m splits)
      (let ((split (defragment
                    (append (mapcar #'event->tuple (query pattern a m ctx))
                            (mapcar #'event->tuple (query pattern m b ctx))))))
        (true (evs-same-set-p whole split)
              "~A split at ~S: expected ~S, got ~S" label m whole split))
      (let ((zw '())
            (expected (loop for e in whole
                            when (and (<= (third e) m) (< m (fourth e)))
                              collect (list (first e) (second e) (fifth e)))))
        (nami-patterns::%query pattern m m ctx
                               (lambda (ws we ps pe v)
                                 (is eql m ps "~A zero-width ps at ~S" label m)
                                 (is eql m pe "~A zero-width pe at ~S" label m)
                                 (push (list ws we v) zw)))
        (setf zw (nreverse zw))
        (dolist (z zw)
          (true (member z expected
                        :test (lambda (x y)
                                (and (eql (first x) (first y))
                                     (eql (second x) (second y))
                                     (value= (third x) (third y)))))
                "~A zero-width ~S not in expected ~S at ~S" label z expected m))
        (when (member m zw-strict-splits :test #'eql)
          (is eql (length expected) (length zw)
              "~A zero-width count at ~S" label m))))))
