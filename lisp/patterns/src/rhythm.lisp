;;;; Rhythm inputs: step strings, rhythm trees and Euclidean rhythms.
;;;;
;;;; Each parses once, at construction, into a list of leaves
;;;; (start-fraction end-fraction value), sorted by start, with disjoint
;;;; extents inside [0, 1]. A query maps the leaves into each cycle (or, with
;;;; :length, once onto [0, length)) and emits parts clipped to the query,
;;;; wholes intact. The result is ordered: leaves are sorted and disjoint, and
;;;; cycles come in order.

(in-package #:nami-patterns)

(defun leaves-pattern (leaves length meta)
  "A pattern for the list LEAVES of (start-fraction end-fraction value). Without
LENGTH the leaves fill each cycle; with it they fill [0, LENGTH) once, and the
pattern is a phrase. META is extra meta plist content."
  (let ((vec (coerce leaves 'simple-vector)))
    (flet ((play (base size s e emit)
             (let ((rel-s (/ (- s base) size))
                   (rel-e (/ (- e base) size)))
               (loop for leaf across vec
                     for lf0 = (first leaf)
                     for lf1 = (second leaf)
                     until (>= lf0 rel-e)
                     when (> lf1 rel-s)
                       do (let* ((ws (+ base (* size lf0)))
                                 (we (+ base (* size lf1)))
                                 (ps (max ws s))
                                 (pe (min we e)))
                            (when (< ps pe)
                              (funcall emit ws we ps pe (third leaf))))))))
      (declare (inline play))
      (if length
          (%make-pattern
           (lambda (start end ctx emit)
             (declare (ignore ctx))
             (let ((qs (max start 0))
                   (qe (min end length)))
               (when (< qs qe)
                 (play 0 length qs qe emit))))
           (list* :length length meta)
           t)
          (%make-pattern
           (lambda (start end ctx emit)
             (flet ((on-cycle (n s e)
                      (play (cycle-start ctx n) (cycle-length-of ctx n) s e emit)))
               (declare (dynamic-extent #'on-cycle))
               (map-cycles #'on-cycle ctx start end)))
           meta
           t)))))

(defun lay-out (items start end resolve)
  "Divide [START, END) among ITEMS, each (weight . payload) with positive
WEIGHT, and return the leaves. RESOLVE is called as (RESOLVE payload s e last)
where LAST is the previous leaf when a tie may extend it, else nil; it returns
the list of new leaves and the leaf a following tie may extend."
  (let ((total (reduce #'+ items :key #'car))
        (acc 0)
        (last nil)
        (out '()))
    (dolist (item items)
      (let ((s (+ start (* (- end start) (/ acc total))))
            (e (+ start (* (- end start) (/ (+ acc (car item)) total)))))
        (incf acc (car item))
        (multiple-value-bind (leaves next) (funcall resolve (cdr item) s e last)
          (dolist (l leaves) (push l out))
          (setf last next))))
    (nreverse out)))

;;; Step strings

(defun step-error (string position detail)
  (error 'step-string-error :position position :value string :detail detail))

(defun parse-steps (string)
  "Parse STRING into a list of items, each (:note value), (:rest), (:tie) or
(:group items). Numbers are parsed digit by digit, never with the reader."
  (let ((i 0) (n (length string)))
    (labels ((digit-run (from)
               (or (position-if-not #'digit-char-p string :start from) n))
             (parse-level (open-at)
               (let ((items '()))
                 (loop
                   (when (>= i n)
                     (when open-at
                       (step-error string open-at
                                   "unbalanced \"(\": no matching \")\""))
                     (return (nreverse items)))
                   (let ((c (char string i)))
                     (cond ((or (char= c #\Space) (char= c #\|) (char= c #\Tab)
                                (char= c #\Newline))
                            (incf i))
                           ((char= c #\()
                            (let ((at i))
                              (incf i)
                              (push (list :group (parse-level at)) items)))
                           ((char= c #\))
                            (unless open-at
                              (step-error string i
                                          "unbalanced \")\": no matching \"(\""))
                            (incf i)
                            (return (nreverse items)))
                           ((char= c #\_) (push (list :rest) items) (incf i))
                           ((char= c #\-) (push (list :tie) items) (incf i))
                           ((digit-char-p c)
                            (let* ((e (digit-run i))
                                   (num (parse-integer string :start i :end e)))
                              (when (and (< (1+ e) n) (char= (char string e) #\/)
                                         (digit-char-p (char string (1+ e))))
                                (let* ((e2 (digit-run (1+ e)))
                                       (den (parse-integer string :start (1+ e)
                                                                  :end e2)))
                                  (when (zerop den)
                                    (step-error string e
                                                "zero denominator in a number"))
                                  (setf num (/ num den) e e2)))
                              (push (list :note num) items)
                              (setf i e)))
                           (t (push (list :note (intern (string (char-upcase c))
                                                        :keyword))
                                    items)
                              (incf i))))))))
      (parse-level nil))))

(defun resolve-step (item s e last)
  (ecase (first item)
    (:note (let ((leaf (list s e (second item)))) (values (list leaf) leaf)))
    (:rest (values nil nil))
    (:tie (cond (last (setf (second last) e) (values nil last))
                (t (values nil nil))))
    (:group (values (lay-out (mapcar (lambda (x) (cons 1 x)) (second item))
                             s e #'resolve-step)
                    nil))))

(defun steps (string &key length)
  "Return a pattern from the step string STRING, one cycle long (or, with
LENGTH, a phrase of LENGTH beats), divided equally among its steps. `_` is a
rest; `-` extends the previous note by one step (after a group, or at the
start, it is a rest); spaces, tabs, newlines and `|` are ignored; `( ... )`
subdivides one step; digits with an optional `/digits` are a number; any other
character is the keyword of its upcased character. An unbalanced parenthesis,
a zero denominator or a STRING that is not a string signals STEP-STRING-ERROR;
ERROR-POSITION gives the character index of an unbalanced parenthesis. An
empty string gives silence.

Examples:
(mapcar #'event-value (query (steps \"1 2 3 4\") 0 4))
=> (1 2 3 4)
(query (steps \"1 _ 3 -\") 0 4)
=> (#<EVENT 1 whole [0, 1) part [0, 1)> #<EVENT 3 whole [2, 4) part [2, 4)>)
(query (steps \"1 (2 3)\") 0 4)
=> (#<EVENT 1 whole [0, 2) part [0, 2)> #<EVENT 2 whole [2, 3) part [2, 3)> #<EVENT 3 whole [3, 4) part [3, 4)>)
(mapcar #'event-value (query (steps \"a 1/2\") 0 4))
=> (:A 1/2)
(query (steps \"x x\" :length 2) 0 8)
=> (#<EVENT :X whole [0, 1) part [0, 1)> #<EVENT :X whole [1, 2) part [1, 2)>)
(handler-case (steps \"(1 2\") (step-string-error (e) (error-position e)))
=> 0"
  (unless (stringp string)
    (error 'step-string-error :value string
                              :detail "a step string must be a string"))
  (when length (check-length length))
  (let ((items (parse-steps string)))
    (if (null items)
        (if length (phrase silence length) silence)
        (leaves-pattern (lay-out (mapcar (lambda (x) (cons 1 x)) items)
                                 0 1 #'resolve-step)
                        length nil))))

;;; Rhythm trees

(defun tree-error (element path detail)
  (error 'rhythm-tree-error :position path :value element :detail detail))

(defun tree-items (elements path)
  "Validate the list ELEMENTS, whose own path is PATH, and return items
(weight . payload) for lay-out, payload being (:note), (:rest), (:tie) or
(:group children-items). Paths are lists of indices."
  (unless (listp elements)
    (tree-error elements path "a rhythm tree is a list of elements"))
  (let ((items
          (loop for el in elements
                for idx from 0
                for here = (append path (list idx))
                collect
                (cond ((integerp el)
                       (when (zerop el)
                         (tree-error el here "a proportion cannot be zero"))
                       (cons (abs el) (list (if (plusp el) :note :rest))))
                      ((and (consp el) (eq (first el) :tie))
                       (unless (and (= (length el) 2) (integerp (second el))
                                    (plusp (second el)))
                         (tree-error el here
                                     "a tie is (:tie n) with n a positive integer"))
                       (cons (second el) (list :tie)))
                      ((and (consp el) (listp (cdr el)) (= (length el) 2)
                            (integerp (first el)) (listp (second el)))
                       (unless (plusp (first el))
                         (tree-error el here
                                     "a group's proportion must be a positive integer"))
                       (when (null (second el))
                         (tree-error el here "a group needs at least one child"))
                       (cons (first el)
                             (list :group (tree-items (second el) here))))
                      (t (tree-error el here
                                     "expected an integer, (:tie n) or (n (children...))"))))))
    ;; A tie needs a note directly before it in its own list.
    (let ((prev-note nil))
      (loop for item in items
            for el in elements
            for idx from 0
            do (case (first (cdr item))
                 (:note (setf prev-note t))
                 (:tie (unless prev-note
                         (tree-error el (append path (list idx))
                                     "a tie needs a previous note")))
                 (t (setf prev-note nil)))))
    items))

(defun tree-resolver (value)
  "Return the lay-out resolver whose notes have the value VALUE."
  (labels ((resolve (payload s e last)
             (ecase (first payload)
               (:note (let ((leaf (list s e value))) (values (list leaf) leaf)))
               (:rest (values nil nil))
               (:tie (setf (second last) e) (values nil last))
               (:group (values (lay-out (second payload) s e #'resolve) nil)))))
    #'resolve))

(defun rhythm-tree (tree &key length (value (fields)))
  "Return a pattern from the rhythm tree TREE, a list of elements, one cycle
long (or, with LENGTH, a phrase of LENGTH beats). Elements: a positive
integer n is a note of proportion n; a negative one a rest of proportion |n|;
(:tie n) extends the previous note by proportion n; (n (children...)) is a
group of proportion n, divided among its children. Notes have the value
VALUE, by default the empty fields map, so merge fields into them, as in
(!> (rhythm-tree '(1 -1 2)) (fields :freq 48)).
The tree is kept in the pattern's meta (see RHYTHM-TREE-OF). A bad element
signals RHYTHM-TREE-ERROR; ERROR-POSITION gives the element's path, a list of
indices.

Examples:
(query (rhythm-tree '(1 -1 2)) 0 4)
=> (#<EVENT #<FIELDS> whole [0, 1) part [0, 1)> #<EVENT #<FIELDS> whole [2, 4) part [2, 4)>)
(query (rhythm-tree '(1 (:tie 1) 2)) 0 4)
=> (#<EVENT #<FIELDS> whole [0, 2) part [0, 2)> #<EVENT #<FIELDS> whole [2, 4) part [2, 4)>)
(query (rhythm-tree '(2 (1 (1 1)))) 0 4)
=> (#<EVENT #<FIELDS> whole [0, 8/3) part [0, 8/3)> #<EVENT #<FIELDS> whole [8/3, 10/3) part [8/3, 10/3)> #<EVENT #<FIELDS> whole [10/3, 4) part [10/3, 4)>)
(query (!> (rhythm-tree '(1 -1 2)) (fields :freq 48)) 0 4)
=> (#<EVENT #<FIELDS :FREQ 48> whole [0, 1) part [0, 1)> #<EVENT #<FIELDS :FREQ 48> whole [2, 4) part [2, 4)>)
(handler-case (rhythm-tree '(1 0)) (rhythm-tree-error (e) (error-position e)))
=> (1)"
  (when length (check-length length))
  (setf value (check-value value))
  (let* ((items (tree-items tree '()))
         (meta (list :rhythm-tree (copy-tree tree))))
    (if (null items)
        (let ((p (if length (phrase silence length) silence)))
          (%make-pattern (pattern-fn p) (append (pattern-meta p) meta) t))
        (leaves-pattern (lay-out items 0 1 (tree-resolver value)) length meta))))

(defun rhythm-tree-of (pattern)
  "Return the rhythm tree PATTERN was made from by RHYTHM-TREE, or nil when
it was made otherwise.

Examples:
(rhythm-tree-of (rhythm-tree '(1 -1 2)))
=> (1 -1 2)
(rhythm-tree-of (seq 1 2))
=> NIL"
  (getf (pattern-meta pattern) :rhythm-tree))

;;; Euclid

(defun bjorklund (k n)
  "Tidal's Bjorklund: a list of N booleans with K true."
  (let ((xs (loop repeat k collect (list t)))
        (ys (loop repeat (- n k) collect (list nil)))
        (i k) (j (- n k)))
    (loop while (> (min i j) 1)
          do (if (> i j)
                 (let ((nxs (mapcar #'append (subseq xs 0 j) ys))
                       (nys (subseq xs j)))
                   (psetf xs nxs ys nys
                          i j j (- i j)))
                 (let ((nxs (mapcar #'append xs (subseq ys 0 i)))
                       (nys (subseq ys i)))
                   (setf xs nxs ys nys
                         j (- j i)))))
    (append (apply #'append xs) (apply #'append ys))))

(defun euclid (k n &key (rotate 0) (value (fields)))
  "Return a pattern of K notes spread as evenly as possible over N equal
steps per cycle (Tidal's Bjorklund), each note one step long with the value
VALUE, by default the empty fields map, so merge fields into them, as in
(!> (euclid 3 8) (fields :freq 48)). ROTATE r starts the sequence at step r.
A negative K gives the complement of (euclid |K| N). K = 0 is silence. K, N
and ROTATE must be integers with N positive and |K| <= N, else PATTERN-ERROR
is signalled.

Examples:
(mapcar #'event-whole-start (query (euclid 3 8) 0 4))
=> (0 3/2 3)
(mapcar #'event-whole-start (query (euclid 3 8 :rotate 2) 0 4))
=> (1/2 2 3)
(mapcar #'event-whole-start (query (euclid -3 8) 0 4))
=> (1/2 1 2 5/2 7/2)
(query (!> (euclid 3 8) (fields :freq 48)) 0 4)
=> (#<EVENT #<FIELDS :FREQ 48> whole [0, 1/2) part [0, 1/2)> #<EVENT #<FIELDS :FREQ 48> whole [3/2, 2) part [3/2, 2)> #<EVENT #<FIELDS :FREQ 48> whole [3, 7/2) part [3, 7/2)>)
(mapcar #'event-value (query (euclid 2 4 :value :hit) 0 4))
=> (:HIT :HIT)
(handler-case (euclid 5 4) (pattern-error () :signalled))
=> :SIGNALLED"
  (unless (and (integerp k) (integerp n) (integerp rotate))
    (error 'pattern-error :value (list k n rotate)
                          :detail "euclid takes integer k, n and rotate"))
  (unless (and (plusp n) (<= (abs k) n))
    (error 'pattern-error :value (list k n)
                          :detail "euclid needs n > 0 and |k| <= n"))
  (setf value (check-value value))
  (if (zerop k)
      silence
      (let* ((base (bjorklund (abs k) n))
             (base (if (minusp k) (mapcar #'not base) base))
             (base (coerce base 'simple-vector))
             (leaves (loop for i below n
                           when (svref base (mod (+ i rotate) n))
                             collect (list (/ i n) (/ (1+ i) n) value))))
        (if leaves (leaves-pattern leaves nil nil) silence))))
