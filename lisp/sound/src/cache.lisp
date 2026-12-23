(in-package #:nami-sound)

;;;; Thread-safe LRU cache with adjustable MB budget.
;;;; Stores rendered chunks in each sound's storage format (:F32 = 4 bytes/sample,
;;;; :F64 = 8 bytes/sample). Whole-buffer results are held by their version instead.

(defvar *cache-budget-mb* 256
  "Maximum memory budget in megabytes for the LRU audio chunk cache.
Default is 256 MB. Setting a smaller value evicts least-recently-used entries
on the next cache write.

Examples:
(plusp *cache-budget-mb*)
=> T")

(defvar *chunk-frames* 16384
  "Default chunk size in frames for piecewise lazy evaluation and caching.

Examples:
(plusp *chunk-frames*)
=> T")

(defstruct cache-node
  (key nil)
  (data nil)
  (bytes 0 :type (integer 0))
  (prev nil)
  (next nil))

(defstruct lru-cache
  (lock (bt2:make-lock :name "nami-sound lru-cache"))
  (table (make-hash-table :test 'equal))
  (head nil)  ; most recently used
  (tail nil)  ; least recently used
  (total-bytes 0 :type (integer 0))
  (hits 0 :type (integer 0))
  (misses 0 :type (integer 0))
  (evictions 0 :type (integer 0)))

(defvar *audio-cache* (make-lru-cache))

(defun cache-budget-bytes ()
  (max 0 (floor (* (rational *cache-budget-mb*) 1024 1024))))

(defun %unlink-node (cache node)
  (let ((prev (cache-node-prev node))
        (next (cache-node-next node)))
    (if prev
        (setf (cache-node-next prev) next)
        (setf (lru-cache-head cache) next))
    (if next
        (setf (cache-node-prev next) prev)
        (setf (lru-cache-tail cache) prev))
    (setf (cache-node-prev node) nil
          (cache-node-next node) nil)))

(defun %push-front (cache node)
  (let ((old-head (lru-cache-head cache)))
    (setf (cache-node-prev node) nil
          (cache-node-next node) old-head)
    (if old-head
        (setf (cache-node-prev old-head) node)
        (setf (lru-cache-tail cache) node))
    (setf (lru-cache-head cache) node)))

(defun %evict-to-budget (cache budget)
  (loop while (and (> (lru-cache-total-bytes cache) budget)
                   (lru-cache-tail cache))
        do (let ((victim (lru-cache-tail cache)))
             (%unlink-node cache victim)
             (remhash (cache-node-key victim) (lru-cache-table cache))
             (decf (lru-cache-total-bytes cache) (cache-node-bytes victim))
             (incf (lru-cache-evictions cache)))))

(defun cache-get (key)
  "Looks up KEY in *AUDIO-CACHE*. Returns (VALUES DATA HIT-P)."
  (let ((cache *audio-cache*))
    (bt2:with-lock-held ((lru-cache-lock cache))
      (let ((node (gethash key (lru-cache-table cache))))
        (if node
            (progn
              (%unlink-node cache node)
              (%push-front cache node)
              (incf (lru-cache-hits cache))
              (values (cache-node-data node) t))
            (progn
              (incf (lru-cache-misses cache))
              (values nil nil)))))))

(defun cache-put (key data bytes)
  "Inserts or updates KEY -> DATA (occupying BYTES) in *AUDIO-CACHE*, evicting
LRU entries as needed to stay within *CACHE-BUDGET-MB*. Returns DATA."
  (let ((cache *audio-cache*)
        (budget (cache-budget-bytes)))
    (bt2:with-lock-held ((lru-cache-lock cache))
      (let ((existing (gethash key (lru-cache-table cache))))
        (when existing
          (%unlink-node cache existing)
          (remhash key (lru-cache-table cache))
          (decf (lru-cache-total-bytes cache) (cache-node-bytes existing))))
      (when (and (> budget 0) (<= bytes budget))
        (let ((node (make-cache-node :key key :data data :bytes bytes)))
          (setf (gethash key (lru-cache-table cache)) node)
          (%push-front cache node)
          (incf (lru-cache-total-bytes cache) bytes)))
      (%evict-to-budget cache budget))
    data))

(defun clear-cache ()
  "Empties the LRU audio chunk cache and resets its counters. Returns NIL.

Examples:
(progn (clear-cache) (getf (cache-stats) :entries))
=> 0"
  (let ((cache *audio-cache*))
    (bt2:with-lock-held ((lru-cache-lock cache))
      (clrhash (lru-cache-table cache))
      (setf (lru-cache-head cache) nil
            (lru-cache-tail cache) nil
            (lru-cache-total-bytes cache) 0
            (lru-cache-hits cache) 0
            (lru-cache-misses cache) 0
            (lru-cache-evictions cache) 0)))
  nil)

(defun cache-stats ()
  "Returns a property list describing the LRU audio cache state:
:ENTRIES, :BYTES, :BUDGET-BYTES, :HITS, :MISSES, and :EVICTIONS.

Examples:
(let ((st (cache-stats)))
  (and (integerp (getf st :entries)) (integerp (getf st :bytes))))
=> T"
  (let ((cache *audio-cache*))
    (bt2:with-lock-held ((lru-cache-lock cache))
      (list :entries (hash-table-count (lru-cache-table cache))
            :bytes (lru-cache-total-bytes cache)
            :budget-bytes (cache-budget-bytes)
            :hits (lru-cache-hits cache)
            :misses (lru-cache-misses cache)
            :evictions (lru-cache-evictions cache)))))

(defun cache-consistent-p ()
  "Verifies all internal LRU cache invariants under lock. Returns T if consistent."
  (let ((cache *audio-cache*))
    (bt2:with-lock-held ((lru-cache-lock cache))
      (let ((count 0)
            (bytes 0)
            (prev nil)
            (seen (make-hash-table :test 'eq)))
        (loop for cur = (lru-cache-head cache) then (cache-node-next cur)
              while cur
              do (when (gethash cur seen) (return-from cache-consistent-p nil))
                 (setf (gethash cur seen) t)
                 (unless (eq (cache-node-prev cur) prev)
                   (return-from cache-consistent-p nil))
                 (unless (eq (gethash (cache-node-key cur) (lru-cache-table cache)) cur)
                   (return-from cache-consistent-p nil))
                 (incf count)
                 (incf bytes (cache-node-bytes cur))
                 (setf prev cur))
        (and (eq prev (lru-cache-tail cache))
             (= count (hash-table-count (lru-cache-table cache)))
             (= bytes (lru-cache-total-bytes cache))
             (<= bytes (cache-budget-bytes)))))))
