;;;; The NAMI-SYNTAX:SYNTAX readtable: [ ], { }, #{ }, _, #f( ), and brace modifiers.
;;;;
;;;; The standard readtable is never modified: SYNTAX is a copy of it with
;;;; these macro characters added. The reader macros find nami-patterns symbols
;;;; at read time, by package name, so this system does not depend on
;;;; nami-patterns.

(in-package #:nami-syntax)

(defvar *brace-close-sentinel* nil
  "Bound to a unique cons inside READ-BRACE-ELEMENTS so a closing } reached
after a 0-value reader macro (such as #+(or) or #|...|#) ends the brace list
cleanly, while an unmatched } elsewhere still signals READER-ERROR.")

(defun reader-fail (stream control &rest args)
  (error 'sb-int:simple-reader-error
         :stream stream :format-control control :format-arguments args))

(defun nami-symbol (name stream)
  "The nami-patterns symbol NAME, found now; a reader-error when nami-patterns
is not loaded."
  (let ((package (find-package "NAMI-PATTERNS")))
    (unless package
      (reader-fail stream "Cannot read ~A: load nami-patterns before reading with nami-syntax."
                   name))
    (or (find-symbol name package)
        (reader-fail stream "nami-patterns has no symbol ~A." name))))

(defun read-bracket (stream char)
  (declare (ignore char))
  (let ((*brace-close-sentinel* nil))
    (cons 'cl:list (read-delimited-list #\] stream t))))

;;; Modifier parsing inside { } and #{ }

(defun whitespace-char-p (ch)
  (member ch '(#\Space #\Tab #\Newline #\Return #\Page #\Linefeed) :test #'eql))

(defun modifier-delimiter-p (ch)
  (or (null ch)
      (whitespace-char-p ch)
      (find ch "()[]{};\"`',")))

(defun modifier-start-char-p (ch)
  (and ch (find ch "*/@?!(")))

(defun parse-unsigned-integer (string start end)
  (when (< start end)
    (let ((val 0))
      (loop for i from start below end
            for d = (digit-char-p (char string i))
            unless d do (return-from parse-unsigned-integer nil)
            do (setf val (+ (* val 10) d)))
      val)))

(defun parse-unsigned-rational (string start end)
  "Parse an unsigned integer or a/b rational in STRING[START..END), or NIL."
  (when (< start end)
    (let ((slash (position #\/ string :start start :end end)))
      (if slash
          (let ((num (parse-unsigned-integer string start slash))
                (den (parse-unsigned-integer string (1+ slash) end)))
            (when (and num den)
              (if (zerop den) :zero-denominator (/ num den))))
          (parse-unsigned-integer string start end)))))

(defun scan-digits-back (string pos)
  "Return the start index of the run of ASCII digits ending at POS."
  (loop while (and (> pos 0) (digit-char-p (char string (1- pos))))
        do (decf pos))
  pos)

(defun escaped-at-p (string pos)
  "True when character at POS in STRING is preceded by an odd number of backslashes."
  (let ((slashes 0)
        (i (1- pos)))
    (loop while (and (>= i 0) (eql (char string i) #\\))
          do (incf slashes) (decf i))
    (oddp slashes)))

(defun split-modifier-suffix (string stream &key allow-empty-base)
  "Split STRING into (values BASE-STRING MODIFIERS) where MODIFIERS is a list
of (kind arg) pairs in left-to-right order. When ALLOW-EMPTY-BASE is true,
STRING must consist entirely of modifiers (otherwise signals READER-ERROR)."
  (let ((end (length string))
        (mods '()))
    (loop
      (when (zerop end) (return))
      (cond
        ;; Bare ? (degrade-by 1/2), unless escaped with \
        ((and (eql (char string (1- end)) #\?)
              (not (escaped-at-p string (1- end))))
         (when (and (not allow-empty-base) (= end 1))
           (return))
         (push (list :degrade 1/2) mods)
         (decf end))
        ;; Ends with a digit: try rational a/b first, then integer b.
        ((digit-char-p (char string (1- end)))
         (let* ((d2-start (scan-digits-back string end))
                (op-pos nil)
                (arg-start nil))
           ;; Check for rational a/b preceded by an unescaped operator char (*, /, @, ?, !)
           (when (and (> d2-start 1)
                      (eql (char string (1- d2-start)) #\/)
                      (digit-char-p (char string (- d2-start 2))))
             (let ((d1-start (scan-digits-back string (1- d2-start))))
               (when (and (> d1-start (if allow-empty-base 0 1))
                          (find (char string (1- d1-start)) "*/@?!")
                          (not (escaped-at-p string (1- d1-start))))
                 (setf op-pos (1- d1-start)
                       arg-start d1-start))))
           ;; Otherwise check for single integer preceded by an unescaped operator char
           (unless op-pos
             (when (and (> d2-start (if allow-empty-base 0 1))
                        (find (char string (1- d2-start)) "*/@?!")
                        (not (escaped-at-p string (1- d2-start))))
               (setf op-pos (1- d2-start)
                     arg-start d2-start)))
           (unless op-pos
             (return))
           (let* ((op (char string op-pos))
                  (val (parse-unsigned-rational string arg-start end)))
             (when (or (null val) (eq val :zero-denominator))
               (reader-fail stream "Invalid modifier ~S in ~S."
                            (subseq string op-pos end) string))
             (ecase op
               (#\*
                (unless (plusp val)
                  (reader-fail stream "Modifier * requires a positive rational, got ~A." val))
                (push (list :fast val) mods))
               (#\/
                (unless (plusp val)
                  (reader-fail stream "Modifier / requires a positive rational, got ~A." val))
                (push (list :slow val) mods))
               (#\@
                (unless (plusp val)
                  (reader-fail stream "Modifier @ requires a positive rational, got ~A." val))
                (push (list :weight val) mods))
               (#\?
                (unless (and (<= 0 val) (<= val 1))
                  (reader-fail stream "Modifier ? requires a rational in [0, 1], got ~A." val))
                (push (list :degrade val) mods))
               (#\!
                (unless (and (integerp val) (plusp val))
                  (reader-fail stream "Modifier ! requires a positive integer, got ~A." val))
                (push (list :repeat val) mods)))
             (setf end op-pos))))
        (t (return))))
    (when (and allow-empty-base (> end 0))
      (reader-fail stream "Malformed modifier suffix ~S." string))
    (values (subseq string 0 end) mods)))

(defun scan-digits-forward (string pos)
  "Return the end index of the run of ASCII digits starting at POS."
  (let ((len (length string)))
    (loop while (and (< pos len) (digit-char-p (char string pos)))
          do (incf pos))
    pos))

(defun scan-numeric-literal-prefix (string)
  "If STRING starts with a signed integer, ratio (a/b), or float (a.b), return
the end index of the longest such literal prefix; otherwise NIL."
  (let* ((len (length string))
         (i (if (and (> len 0) (find (char string 0) "+-")) 1 0))
         (d1-end (scan-digits-forward string i)))
    (when (> d1-end i)
      (cond
        ;; Ratio: digits/digits (only if denominator is non-zero digits)
        ((and (< d1-end len)
              (eql (char string d1-end) #\/)
              (< (1+ d1-end) len)
              (digit-char-p (char string (1+ d1-end))))
         (let ((d2-end (scan-digits-forward string (1+ d1-end))))
           d2-end))
        ;; Float: digits.digits
        ((and (< d1-end len)
              (eql (char string d1-end) #\.)
              (< (1+ d1-end) len)
              (digit-char-p (char string (1+ d1-end))))
         (scan-digits-forward string (1+ d1-end)))
        ;; Signed or unsigned integer
        (t d1-end)))))

(defun split-token-modifiers (tok stream)
  "Split raw brace token TOK into (values BASE-STR MODS). A signed integer,
ratio, or float literal prefix is never split at / or .."
  (let ((num-end (scan-numeric-literal-prefix tok)))
    (cond
      ((and num-end (= num-end (length tok)))
       (values tok nil))
      ((and num-end (find (char tok num-end) "*/@?!"))
       (multiple-value-bind (empty mods)
           (split-modifier-suffix (subseq tok num-end) stream :allow-empty-base t)
         (declare (ignore empty))
         (values (subseq tok 0 num-end) mods)))
      (t
       (split-modifier-suffix tok stream :allow-empty-base nil)))))

(defun read-base-token (base-str stream)
  "Read BASE-STR as a Lisp atom, turning bare _ into NAMI-PATTERNS:SILENCE."
  (if (string= base-str "_")
      (nami-symbol "SILENCE" stream)
      (handler-case (values (read-from-string base-str))
        (error (c)
          (reader-fail stream "Cannot read brace element ~S: ~A" base-str c)))))

(defun plain-token-start-p (ch)
  "True when CH starts an atom token (symbol, keyword, number, or escaped symbol)
that can be read with READ-CONTIGUOUS-TOKEN before splitting modifiers."
  (not (find ch "()[]{};\"`',#")))

(defun read-contiguous-token (stream)
  "Read characters from STREAM until whitespace or a delimiter, keeping
single-escape (\\c) and multiple-escape (|...|) sequences intact."
  (with-output-to-string (out)
    (loop for ch = (peek-char nil stream nil nil t)
          until (modifier-delimiter-p ch)
          do (cond
               ((eql ch #\\)
                (write-char (read-char stream t nil t) out)
                (let ((esc (read-char stream nil nil t)))
                  (unless esc
                    (reader-fail stream "Unexpected end of file after escape character."))
                  (write-char esc out)))
               ((eql ch #\|)
                (write-char (read-char stream t nil t) out)
                (loop for c = (read-char stream nil nil t)
                      do (unless c
                           (reader-fail stream "Unterminated multiple-escape |...| in braces."))
                         (write-char c out)
                         (cond
                           ((eql c #\\)
                            (let ((esc (read-char stream nil nil t)))
                              (unless esc
                                (reader-fail stream "Unexpected end of file inside |...| escape."))
                              (write-char esc out)))
                           ((eql c #\|)
                            (return)))))
               (t
                (write-char (read-char stream t nil t) out))))))

(defun read-attached-modifiers (stream)
  "Read zero or more modifiers immediately attached (no whitespace) to the
preceding element on STREAM: (k n [r]) Euclid lists and/or */@?! suffixes."
  (let ((mods '()))
    (loop for ch = (peek-char nil stream nil nil t)
          while (modifier-start-char-p ch)
          do (if (eql ch #\()
                 (let ((form (let ((*brace-close-sentinel* nil))
                               (read-preserving-whitespace stream t nil t))))
                   (unless (and (consp form)
                                (null (cdr (last form)))
                                (<= 2 (length form) 3))
                     (reader-fail stream "Euclid modifier expects (k n) or (k n r), got ~S." form))
                   (push (list :euclid form) mods))
                 (let ((tok (read-contiguous-token stream)))
                   (multiple-value-bind (base parsed)
                       (split-modifier-suffix tok stream :allow-empty-base t)
                     (declare (ignore base))
                     (dolist (m parsed)
                       (push m mods))))))
    (nreverse mods)))

(defun apply-element-modifiers (form mods operator stream)
  "Apply MODS (left-to-right) to FORM. Returns (values wrapped-form repeat weight)."
  (let ((cur form)
        (repeat 1)
        (weight nil))
    (dolist (m mods)
      (destructuring-bind (kind arg) m
        (ecase kind
          (:fast
           (setf cur (list (nami-symbol "FAST" stream) arg cur)))
          (:slow
           (setf cur (list (nami-symbol "SLOW" stream) arg cur)))
          (:degrade
           (setf cur (list (nami-symbol "DEGRADE-BY" stream) arg cur)))
          (:euclid
           (destructuring-bind (k n &optional (r 0 r-p)) arg
             (let ((euc (if r-p
                            (list (nami-symbol "EUCLID" stream) k n :rotate r)
                            (list (nami-symbol "EUCLID" stream) k n))))
               (setf cur (list (nami-symbol "COMBINE" stream)
                               '(cl:lambda (a b) (cl:declare (cl:ignore a)) b)
                               euc cur :structure :left)))))
          (:repeat
           (setf repeat (* repeat arg)))
          (:weight
           (when (string= operator "CAT")
             (reader-fail stream "@ weight modifier is not allowed inside #{ } (cat)."))
           (when weight
             (reader-fail stream "Element cannot have more than one @ weight modifier."))
           (setf weight arg)))))
    (values cur repeat weight)))

(defun read-brace-elements (stream operator)
  "Read elements up to the closing brace }, applying top-level _ -> silence and
any attached modifiers. Returns a list of (form . weight-or-nil) entries."
  (let ((*brace-close-sentinel* (cons :brace-close nil))
        (entries '()))
    (loop
      (let ((ch (peek-char t stream t nil t)))
        (cond
          ((eql ch #\})
           (read-char stream t nil t)
           (return (nreverse entries)))
          ((eql ch #\;)
           (read-line stream nil nil))
          ((plain-token-start-p ch)
           (let ((tok (read-contiguous-token stream)))
             (multiple-value-bind (base-str mods)
                 (split-token-modifiers tok stream)
               (let ((base (read-base-token base-str stream))
                     (extra (read-attached-modifiers stream)))
                 (when extra
                   (setf mods (append mods extra)))
                 (multiple-value-bind (form repeat weight)
                     (apply-element-modifiers base mods operator stream)
                   (dotimes (i repeat)
                     (push (cons form weight) entries)))))))
          (t
           (let ((obj (read-preserving-whitespace stream t nil t)))
             (when (eq obj *brace-close-sentinel*)
               (return (nreverse entries)))
             (let ((base (if (and (symbolp obj) (not (keywordp obj))
                                  (string= (symbol-name obj) "_"))
                             (nami-symbol "SILENCE" stream)
                             obj))
                   (mods (read-attached-modifiers stream)))
               (multiple-value-bind (form repeat weight)
                   (apply-element-modifiers base mods operator stream)
                 (dotimes (i repeat)
                   (push (cons form weight) entries)))))))))))

(defun read-brace-form (stream operator)
  "The form for braces whose head is the nami-patterns symbol OPERATOR. Under
*READ-SUPPRESS* (a form skipped by #+ or #-) the elements are read and
skipped, and nil is returned, with no symbol looked up."
  (when *read-suppress*
    (read-delimited-list #\} stream t)
    (return-from read-brace-form nil))
  (let* ((head (nami-symbol operator stream))
         (entries (read-brace-elements stream operator)))
    (cond
      ((null entries)
       (nami-symbol "SILENCE" stream))
      ((some #'cdr entries)
       (cons (nami-symbol "TIMECAT" stream)
             (loop for (form . w) in entries
                   collect (or w 1)
                   collect form)))
      (t
       (cons head (mapcar #'car entries))))))

(defun read-brace (stream char)
  (declare (ignore char))
  (read-brace-form stream "SEQ"))

(defun read-hash-brace (stream char arg)
  (declare (ignore char))
  (when (and arg (not *read-suppress*))
    (reader-fail stream "#{ takes no numeric argument."))
  (read-brace-form stream "CAT"))

(defun quote-instrument (items)
  "ITEMS with the value after each :INSTRUMENT key quoted when it is a symbol
other than a keyword. Only key positions (every other element, from the first)
count as keys."
  (loop for (key value) on items by #'cddr
        for rest on items by #'cddr
        collect key
        when (cdr rest)
          collect (if (and (eq key :instrument)
                           (symbolp value)
                           (not (keywordp value)))
                      (list 'cl:quote value)
                      value)))

(defun read-hash-f (stream char arg)
  "#f(k v ...) reads as (nami-patterns:fields k v ...), with a bare symbol after
:instrument quoted. Under *READ-SUPPRESS* the following form is read and
skipped, and nil is returned."
  (declare (ignore char))
  (when *read-suppress*
    (read stream t nil t)
    (return-from read-hash-f nil))
  (when arg
    (reader-fail stream "#f takes no numeric argument."))
  (unless (eql (peek-char nil stream t nil t) #\()
    (reader-fail stream "#f must be followed by a list, as in #f(:freq 440)."))
  (let* ((head (nami-symbol "FIELDS" stream))
         (items (let ((*brace-close-sentinel* nil))
                  (read-preserving-whitespace stream t nil t))))
    (unless (null (cdr (last items)))
      (reader-fail stream "#f needs a proper list of keys and values, not ~S." items))
    (cons head (quote-instrument items))))

(defun read-closer (stream char)
  (when (and (eql char #\}) *brace-close-sentinel*)
    (return-from read-closer *brace-close-sentinel*))
  (reader-fail stream "Unmatched close character ~S." char))

(named-readtables:defreadtable syntax
  (:merge :standard)
  (:macro-char #\[ 'read-bracket)
  (:macro-char #\] 'read-closer)
  (:macro-char #\{ 'read-brace)
  (:macro-char #\} 'read-closer)
  (:dispatch-macro-char #\# #\{ 'read-hash-brace)
  (:dispatch-macro-char #\# #\f 'read-hash-f))

(setf (documentation 'syntax 'cl:readtable)
      "The nami-syntax readtable: the standard one plus brackets, braces,
silence, #f( ), and brace modifiers. Use it with
(named-readtables:in-readtable nami-syntax:syntax); load nami-patterns first,
because the reader finds its symbols at read time.

[a b c] reads as (list a b c): a list, which plays as a chord.
{a b c} reads as (nami-patterns:seq a b c), and #{a b c} as
(nami-patterns:cat a b c). A _ that is a top-level element of { } or #{ } reads
as nami-patterns:silence; a _ inside a nested form such as (f _) is left alone,
and a nested { } is read by the same rule. {} and #{} read as silence.

Inside { } and #{ }, modifiers attach with no whitespace to atoms and compound
forms: *r is fast, /r is slow (1/2 stays a rational literal; write {1}/2 to
slow a bare integer), ? or ?p is degrade-by (default 1/2), (k n) or (k n r)
with no whitespace before ( is Euclid, !n repeats the element n times, and @w
weights the element in timecat inside { } (unweighted siblings default to 1;
@w inside #{ } signals a reader-error). Pattern modifiers (*, /, ?, (k n [r]))
chain left-to-right, followed by !n and @w.

#f(:freq 440 :amp 0.2) reads as (nami-patterns:fields :freq 440 :amp 0.2), and
the values are evaluated as usual, except that a symbol other than a keyword
given as the value of :instrument is quoted: #f(:instrument tone) reads as
(nami-patterns:fields :instrument 'tone). To take the instrument from a
variable, call fields. #F is the same as #f.
] and } are terminating characters that signal a reader-error when unmatched.
In a form skipped by #+ or #- (read with *READ-SUPPRESS*), braces and #f signal
nothing, even with nami-patterns not loaded or a numeric argument to #{ or #f.

Examples:
[1 2 3]
=> (1 2 3)
(mapcar #'nami-patterns:event-value (nami-patterns:query {1 _ 3} 0 4))
=> (1 3)
(mapcar #'nami-patterns:event-value (nami-patterns:query #{1 2} 0 8))
=> (1 2)
(length (nami-patterns:query {1 {2 3}} 0 4))
=> 3
(length (nami-patterns:query {} 0 4))
=> 0
(mapcar #'nami-patterns:event-value (nami-patterns:query {:a*2 :b} 0 4))
=> (:A :A :B)
(mapcar #'nami-patterns:event-part-end (nami-patterns:query {:a@3 :b} 0 4))
=> (3 4)
(mapcar #'nami-patterns:event-whole-start (nami-patterns:query {:bd(3 8)} 0 4))
=> (0 3/2 3)
#f(:freq (* 2 220) :amp 1/4)
=> #<FIELDS :FREQ 440 :AMP 1/4>
(nami-patterns:field #f(:instrument tone) :instrument)
=> TONE")
