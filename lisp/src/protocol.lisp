(in-package #:nami)

;;;; Wire protocol v8, the Lisp side of engine/core/protocol.odin, which it
;;;; must match byte for byte.
;;;;
;;;; Little-endian, packed (no alignment). Header, 16 bytes: size u32 (whole
;;;; message), type u16, flags u16 (0), request_id u64. Strings are a u16
;;;; byte length followed by UTF-8. Doubles are IEEE 754 binary64 bit
;;;; patterns. Decoding is strict, like the engine's: the size field must
;;;; equal the length, every field must fit and the payload must be consumed
;;;; exactly; anything else signals MALFORMED-MESSAGE.

(defconstant +protocol-version+ 8
  "The version of the wire protocol this client speaks. BOOT sends it in
HELLO, and the engine refuses a client whose version differs from its own
(an ENGINE-ERROR of kind :PROTOCOL-VERSION naming both). Version 6 (array
parameters) gave each parameter of NEW_NODE and SET_PARAM a count of
values; version 7 (random seeds) added SET_SEED and an optional seed to
NEW_NODE; version 8 (stability checks) added the error kind
:LOAD-CHECK-FAILED.

Examples:
+protocol-version+
=> 8")
(defconstant +header-size+ 16)

(defparameter *command-types*
  '((:hello . 1) (:load-synthdef . 2) (:new-node . 3) (:set-param . 4)
    (:free-node . 5) (:render . 6) (:quit . 7) (:status . 8) (:set-seed . 9))
  "Command names and their type codes.")

(defconstant +msg-ok+ 100)
(defconstant +msg-hello-ok+ 101)
(defconstant +msg-error+ 102)
(defconstant +msg-late+ 103)
(defconstant +msg-status-ok+ 104)

(defparameter *error-kinds*
  #(nil :bad-message :protocol-version :load-failed :unknown-synthdef
    :unknown-node :bad-param :not-offline :io-error :invalid-argument :array-pool-full
    :load-check-failed)
  "Error_Kind codes 1..11 as keywords, indexed by code.")

(define-condition malformed-message (error)
  ((reason :initarg :reason :reader malformed-message-reason))
  (:documentation "Signalled by DECODE-REPLY for a message that does not follow
the wire protocol: shorter than its header, a size field that differs from
its length, a truncated or unknown field, invalid UTF-8 or trailing bytes.
The report gives the reason.

Examples:
(handler-case (decode-reply (make-array 3 :element-type '(unsigned-byte 8)))
  (malformed-message (c) (princ-to-string c)))
=> \"Malformed Nami message: 3 bytes is shorter than the 16-byte header\"")
  (:report (lambda (c s) (format s "Malformed Nami message: ~A" (malformed-message-reason c)))))

(defun command-type-code (type)
  "TYPE is a code (1..9) or a keyword such as :SET-PARAM."
  (cond ((and (integerp type) (rassoc type *command-types*)) type)
        ((and (symbolp type) (cdr (assoc type *command-types*))))
        (t (error "Unknown Nami command type ~S." type))))

;;; Doubles <-> bits

(defun double-bits (x)
  "The binary64 bit pattern of X (converted to double-float) as a u64."
  (ldb (byte 64 0) (sb-kernel:double-float-bits (float x 1d0))))

(defun bits-double (u)
  "The double-float whose binary64 bit pattern is the u64 U."
  (let ((hi (ldb (byte 32 32) u)))
    (sb-kernel:make-double-float (if (logbitp 31 hi) (- hi (ash 1 32)) hi)
                                 (ldb (byte 32 0) u))))

;;; Writer. ENCODE-COMMAND sizes the message first, then fills one simple
;;; octet vector in place, so a command conses that vector and nothing else
;;; (a string with a non-ASCII character also conses its UTF-8 octets).
;;; Each PUT- function writes at POS and returns the position after it.

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(declaim (inline put-uint))
(defun put-uint (out pos value nbytes)
  "Writes the NBYTES low bytes of the integer VALUE (two's complement, so a
negative VALUE is written as its unsigned pattern) little-endian at POS."
  (declare (type octets out) (type fixnum pos nbytes) (type integer value))
  (dotimes (i nbytes (+ pos nbytes))
    (setf (aref out (+ pos i)) (ldb (byte 8 (* 8 i)) value))))

(defun put-u8 (out pos v) (check-type v (unsigned-byte 8)) (put-uint out pos v 1))
(defun put-u16 (out pos v) (check-type v (unsigned-byte 16)) (put-uint out pos v 2))
(defun put-u32 (out pos v) (check-type v (unsigned-byte 32)) (put-uint out pos v 4))
(defun put-u64 (out pos v) (check-type v (unsigned-byte 64)) (put-uint out pos v 8))
(defun put-i64 (out pos v) (check-type v (signed-byte 64)) (put-uint out pos v 8))

(defun put-f64 (out pos v)
  "Writes the binary64 bit pattern of the real V (converted to double-float)."
  (check-type v real)
  (let ((d (float v 1d0)))
    (put-uint out (put-uint out pos (sb-kernel:double-float-low-bits d) 4)
              (sb-kernel:double-float-high-bits d) 4)))

(defun wire-string (s)
  "S (a string, or a pathname as its native namestring) as PUT-STR writes it:
S itself when every character is ASCII (so it is written without consing),
else its UTF-8 octets. Signals an error if that is over 65535 bytes."
  (let* ((s (if (pathnamep s) (uiop:native-namestring s) s))
         (w (if (and (stringp s) (every (lambda (c) (< (char-code c) 128)) s))
                s
                (sb-ext:string-to-octets s :external-format :utf-8))))
    (unless (<= (length w) #xffff)
      (error "String of ~D UTF-8 bytes is too long for the wire (max 65535)." (length w)))
    w))

(defun wire-string-size (w)
  "The bytes PUT-STR writes for W (from WIRE-STRING): its u16 length and its bytes."
  (+ 2 (length w)))

(defun put-str (out pos w)
  "Writes W (from WIRE-STRING) as a u16 byte length followed by its UTF-8 bytes."
  (declare (type octets out) (type fixnum pos))
  (let ((n (length w)))
    (setf pos (put-u16 out pos n))
    (etypecase w
      (string (dotimes (i n) (setf (aref out (+ pos i)) (char-code (char w i)))))
      (octets (replace out w :start1 pos)))
    (+ pos n)))

(defun param-value-count (value)
  "The count of values VALUE (a real, or a vector of reals) is on the wire."
  (if (realp value) 1 (length value)))

(defun check-param-value (value)
  "Signals an error unless VALUE is a real or a vector of at most 65535 reals."
  (unless (or (realp value)
              (and (vectorp value) (not (stringp value)) (<= (length value) #xffff)
                   (every #'realp value)))
    (error "A parameter value must be a real or a vector of at most 65535 reals, not ~S." value)))

(defun put-param-values (out pos value)
  "Writes VALUE's count (u16) and its values (f64 each): a real is count 1."
  (if (realp value)
      (put-f64 out (put-u16 out pos 1) value)
      (let ((pos (put-u16 out pos (length value))))
        (loop for x across value do (setf pos (put-f64 out pos x)))
        pos)))

(defun render-format-code (format)
  (case format
    ((0 :f32) 0)
    ((1 :f64) 1)
    (t (error "RENDER format must be 0, 1, :F32 or :F64, not ~S." format))))

(defun encode-command (type request-id &rest fields)
  "Encodes a command as a simple (unsigned-byte 8) vector. TYPE is a code or
keyword; FIELDS are, in order:

  1 :hello          protocol-version
  2 :load-synthdef  entries: a non-empty list of (path descriptor display-name),
                    path a string or pathname, the others strings
  3 :new-node       node-id def-name time frac params [seed]
  4 :set-param      node-id time frac index value
  5 :free-node      node-id time frac
  6 :render         until path format (0 or :f32, 1 or :f64)
  7 :quit
  8 :status
  9 :set-seed       seed

PARAMS is a flat list of alternating parameter index and value, e.g. (0 220).
A VALUE (in PARAMS or SET-PARAM) is a real, sent as one value (count 1), or
a vector of reals, an array parameter's elements, sent as its length (the
count, at most 65535) and the elements: #(400 800) is count 2, #() count 0.
SEED, an (unsigned-byte 64), is NEW_NODE's random seed for the node, or
NIL (the default) for none, so the engine derives it from the global seed;
SET-SEED's is the global seed. TIME is in samples (-1 = as soon as
possible). Every f64 field (frac, value)
accepts any real and is converted to double-float. Conses only the vector
returned (and the UTF-8 octets of a string with a non-ASCII character).
Signals an error for an unknown TYPE, the wrong number of FIELDS or a field
out of range.

Examples:
(encode-command :status 5)
=> #(16 0 0 0 8 0 0 0 5 0 0 0 0 0 0 0)
(length (encode-command :set-param 6 1001 -1 0 0 440))
=> 52
(length (encode-command :set-param 6 1001 -1 0 0 #(400 800 1200)))
=> 68
(length (encode-command :set-seed 7 42))
=> 24"
  (declare (dynamic-extent fields))
  (let* ((code (command-type-code type))
         (arity (ecase code (1 1) (2 1) (3 5) (4 5) (5 3) (6 3) (7 0) (8 0) (9 1))))
    ;; NEW_NODE's seed is optional.
    (unless (or (= (length fields) arity) (and (= code 3) (= (length fields) 6)))
      (error "Command ~S takes ~D field~:P, got ~D: ~S." type arity (length fields)
             (copy-list fields)))
    (check-type request-id (unsigned-byte 64))
    (destructuring-bind (&optional a b c d e seed) fields
      ;; Checked, and the strings prepared, before sizing.
      (case code
        (2 (check-type a cons)
         (unless (and (<= 1 (length a) #xffff)
                      (every (lambda (entry) (and (listp entry) (= (length entry) 3))) a))
           (error "LOAD_SYNTHDEF entries must be a list of 1 to 65535 (path descriptor display-name): ~S." a))
         (setf a (mapcar (lambda (entry) (mapcar #'wire-string entry)) a)))
        (3 (check-type e list)
         (unless (evenp (length e))
           (error "NEW_NODE parameters must alternate index and value: ~S." e))
         (loop for (nil value) on e by #'cddr do (check-param-value value))
         (check-type seed (or null (unsigned-byte 64)))
         (setf b (wire-string b)))
        (9 (check-type a (unsigned-byte 64)))
        (4 (check-param-value e))
        (6 (setf b (wire-string b))))
      (let* ((size (+ +header-size+
                      (ecase code
                        (1 4)
                        (2 (+ 2 (loop for entry in a
                                      sum (loop for w in entry sum (wire-string-size w)))))
                        (3 (+ 8 (wire-string-size b) 8 8 1 8 2
                              (loop for (nil value) on e by #'cddr
                                    sum (+ 4 (* 8 (param-value-count value))))))
                        (4 (+ 28 (* 8 (param-value-count e))))
                        (5 24)
                        (6 (+ 8 (wire-string-size b) 1))
                        ((7 8) 0)
                        (9 8))))
             (out (make-array size :element-type '(unsigned-byte 8)))
             (pos 0))
        (declare (type fixnum pos))
        (setf pos (put-u32 out pos size))
        (setf pos (put-u16 out pos code))
        (setf pos (put-u16 out pos 0))  ; flags
        (setf pos (put-u64 out pos request-id))
        (ecase code
          (1 (setf pos (put-u32 out pos a)))
          (2 (setf pos (put-u16 out pos (length a)))
           (dolist (entry a)
             (dolist (w entry) (setf pos (put-str out pos w)))))
          (3 (setf pos (put-u64 out pos a))
           (setf pos (put-str out pos b))
           (setf pos (put-i64 out pos c))
           (setf pos (put-f64 out pos d))
           (setf pos (put-u8 out pos (if seed 1 0)))
           (setf pos (put-u64 out pos (or seed 0)))
           (setf pos (put-u16 out pos (floor (length e) 2)))
           (loop for (index value) on e by #'cddr
                 do (setf pos (put-u16 out pos index))
                    (setf pos (put-param-values out pos value))))
          (4 (setf pos (put-u64 out pos a))
           (setf pos (put-i64 out pos b))
           (setf pos (put-f64 out pos c))
           (setf pos (put-u16 out pos d))
           (setf pos (put-param-values out pos e)))
          (5 (setf pos (put-u64 out pos a))
           (setf pos (put-i64 out pos b))
           (setf pos (put-f64 out pos c)))
          (6 (setf pos (put-i64 out pos a))
           (setf pos (put-str out pos b))
           (setf pos (put-u8 out pos (render-format-code c))))
          ((7 8))
          (9 (setf pos (put-u64 out pos a))))
        (assert (= pos size))
        out))))

;;; Reader

(defun decode-reply (octets)
  "Decodes one reply message (a vector of octets) into a plist:

  (:type :ok       :request-id r)
  (:type :hello-ok :request-id r :client-id c :protocol-version v
                   :sample-rate f :block-size b :num-outputs n :output-latency l
                   :device-latency d :callback-period p)
  (:type :error    :request-id r :kind k :node-id n :message m)
  (:type :late     :request-id 0 :node-id n :late-by k)
  (:type :status-ok :request-id r :callbacks c :late-callbacks l
                    :likely-underruns u :worst-gap-ns g :oversized-callbacks o
                    :late-events e :late-notifications-dropped d)

KIND is one of :BAD-MESSAGE :PROTOCOL-VERSION :LOAD-FAILED :UNKNOWN-SYNTHDEF
:UNKNOWN-NODE :BAD-PARAM :NOT-OFFLINE :IO-ERROR :INVALID-ARGUMENT
:ARRAY-POOL-FULL :LOAD-CHECK-FAILED. Signals MALFORMED-MESSAGE.

Examples:
(decode-reply (coerce '(16 0 0 0 100 0 0 0 5 0 0 0 0 0 0 0)
                      '(vector (unsigned-byte 8))))
=> (:TYPE :OK :REQUEST-ID 5)"
  (let ((pos 0)
        (len (length octets)))
    (labels ((bad (fmt &rest args)
               (error 'malformed-message :reason (apply #'format nil fmt args)))
             (take (n)
               (when (> (+ pos n) len)
                 (bad "truncated (needs ~D more bytes at offset ~D of ~D)" n pos len))
               (prog1 pos (incf pos n)))
             (uint (n)
               (let ((start (take n)) (v 0))
                 (dotimes (i n v)
                   (setf v (logior v (ash (aref octets (+ start i)) (* 8 i)))))))
             (i64 () (let ((u (uint 8))) (if (logbitp 63 u) (- u (ash 1 64)) u)))
             (f64 () (bits-double (uint 8)))
             (str ()
               (let* ((n (uint 2))
                      (start (take n))
                      (bytes (make-array n :element-type '(unsigned-byte 8))))
                 (replace bytes octets :start2 start :end2 (+ start n))
                 (handler-case (sb-ext:octets-to-string bytes :external-format :utf-8)
                   (error () (bad "string is not valid UTF-8"))))))
      (when (< len +header-size+)
        (bad "~D bytes is shorter than the ~D-byte header" len +header-size+))
      (let ((size (uint 4))
            (type (uint 2))
            (request-id (progn (uint 2) (uint 8))))
        (unless (= size len)
          (bad "size field ~D but ~D bytes" size len))
        (let ((plist
                (cond
                  ((= type +msg-ok+)
                   (list :type :ok :request-id request-id))
                  ((= type +msg-hello-ok+)
                   (list :type :hello-ok :request-id request-id
                         :client-id (uint 2) :protocol-version (uint 4)
                         :sample-rate (f64) :block-size (uint 4)
                         :num-outputs (uint 4) :output-latency (i64)
                         :device-latency (uint 4) :callback-period (uint 4)))
                  ((= type +msg-error+)
                   (let ((code (uint 2)))
                     (unless (<= 1 code (1- (length *error-kinds*)))
                       (bad "unknown error kind ~D" code))
                     (list :type :error :request-id request-id
                           :kind (aref *error-kinds* code) :node-id (uint 8) :message (str))))
                  ((= type +msg-late+)
                   (list :type :late :request-id request-id :node-id (uint 8) :late-by (i64)))
                  ((= type +msg-status-ok+)
                   (list :type :status-ok :request-id request-id
                         :callbacks (uint 8) :late-callbacks (uint 8)
                         :likely-underruns (uint 8) :worst-gap-ns (uint 8)
                         :oversized-callbacks (uint 8) :late-events (uint 8)
                         :late-notifications-dropped (uint 8)))
                  (t (bad "unknown reply type ~D" type)))))
          (unless (= pos len)
            (bad "~D trailing bytes" (- len pos)))
          plist)))))
