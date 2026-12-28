(in-package #:nami-engine/tests)

;;; Wire protocol vectors. The first three are Task 4's (and
;;; engine/core/protocol_test.odin's) vectors; the rest are built by hand from
;;; the field tables in engine/core/protocol.odin.

(defun octets (&rest bytes)
  (make-array (length bytes) :element-type '(unsigned-byte 8) :initial-contents bytes))

(defun octet-equal (a b)
  (and (= (length a) (length b)) (every #'= a b)))

(define-test protocol-vectors
  ;; HELLO, request 1, protocol version 1.
  (true (octet-equal (nami:encode-command 1 1 1)
                     (octets #x14 #x00 #x00 #x00 #x01 #x00 #x00 #x00 #x01 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                             #x01 #x00 #x00 #x00)))
  ;; FREE_NODE, request 7, node #x0001000000000002, time 4000, frac 0.
  (true (octet-equal (nami:encode-command 5 7 #x0001000000000002 4000 0)
                     (octets #x28 #x00 #x00 #x00 #x05 #x00 #x00 #x00 #x07 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                             #x02 #x00 #x00 #x00 #x00 #x00 #x01 #x00
                             #xa0 #x0f #x00 #x00 #x00 #x00 #x00 #x00
                             #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00)))
  ;; NEW_NODE (v7), request 9, node #x0001000000000001, "test-tone", time 100,
  ;; frac 0.5, no seed (has_seed 0, seed 0), one parameter entry (index 0,
  ;; count 1, value 220).
  (true (octet-equal (nami:encode-command 3 9 #x0001000000000001 "test-tone" 100 0.5 '(0 220))
                     (octets #x4a #x00 #x00 #x00 #x03 #x00 #x00 #x00 #x09 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                             #x01 #x00 #x00 #x00 #x00 #x00 #x01 #x00
                             #x09 #x00 #x74 #x65 #x73 #x74 #x2d #x74 #x6f #x6e #x65
                             #x64 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                             #x00 #x00 #x00 #x00 #x00 #x00 #xe0 #x3f
                             #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                             #x01 #x00
                             #x00 #x00 #x01 #x00
                             #x00 #x00 #x00 #x00 #x00 #x80 #x6b #x40))))

(define-test encode-load-synthdef
  ;; Protocol v3: a u16 entry count, then per entry the path, the descriptor
  ;; name and the display name.
  (true (octet-equal (nami:encode-command 2 3 '(("/a.dylib" "h" "x")))
                     (octets #x22 #x00 #x00 #x00 #x02 #x00 #x00 #x00 #x03 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                             #x01 #x00
                             #x08 #x00 #x2f #x61 #x2e #x64 #x79 #x6c #x69 #x62
                             #x01 #x00 #x68
                             #x01 #x00 #x78)))
  (true (octet-equal (nami:encode-command 2 4 '(("/a" "h" "x") ("/a" "i" "y")))
                     (octets #x26 #x00 #x00 #x00 #x02 #x00 #x00 #x00 #x04 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                             #x02 #x00
                             #x02 #x00 #x2f #x61  #x01 #x00 #x68  #x01 #x00 #x78
                             #x02 #x00 #x2f #x61  #x01 #x00 #x69  #x01 #x00 #x79)))
  ;; Keyword type names and pathnames work too.
  (true (octet-equal (nami:encode-command :load-synthdef 3 (list (list #p"/a.dylib" "h" "x")))
                     (nami:encode-command 2 3 '(("/a.dylib" "h" "x")))))
  ;; A v2 message (path and name), no entries, or a short entry is refused.
  (fail (nami:encode-command :load-synthdef 3 "/a.dylib" "x"))
  (fail (nami:encode-command :load-synthdef 3 '()))
  (fail (nami:encode-command :load-synthdef 3 '(("/a.dylib" "x")))))

(define-test protocol-version-8
  (is = 8 nami:+protocol-version+))

(define-test protocol-v6
  ;; NEW_NODE: an array parameter is a vector, its entry index, count, then the
  ;; values; an empty vector is count 0. With a seed (v7): has_seed 1, then
  ;; the seed. The engine's VEC_NEW_NODE_ARRAY (engine/core/protocol_test.odin).
  (true (octet-equal (nami:encode-command :new-node 3 2 "ap" -1 0 (list 1 #(10 20 30) 0 #())
                                          #x0807060504030201)
                     (octets #x57 #x00 #x00 #x00 #x03 #x00 #x00 #x00 #x03 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                             #x02 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                             #x02 #x00 #x61 #x70
                             #xff #xff #xff #xff #xff #xff #xff #xff
                             #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                             #x01
                             #x01 #x02 #x03 #x04 #x05 #x06 #x07 #x08
                             #x02 #x00
                             #x01 #x00 #x03 #x00
                             #x00 #x00 #x00 #x00 #x00 #x00 #x24 #x40
                             #x00 #x00 #x00 #x00 #x00 #x00 #x34 #x40
                             #x00 #x00 #x00 #x00 #x00 #x00 #x3e #x40
                             #x00 #x00 #x00 #x00)))
  ;; SET_PARAM with a vector: count 2. The engine's VEC_SET_PARAM_ARRAY.
  (true (octet-equal (nami:encode-command :set-param 4 2 480 0.25 1 #(5 6))
                     (octets #x3c #x00 #x00 #x00 #x04 #x00 #x00 #x00 #x04 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                             #x02 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                             #xe0 #x01 #x00 #x00 #x00 #x00 #x00 #x00
                             #x00 #x00 #x00 #x00 #x00 #x00 #xd0 #x3f
                             #x01 #x00 #x02 #x00
                             #x00 #x00 #x00 #x00 #x00 #x00 #x14 #x40
                             #x00 #x00 #x00 #x00 #x00 #x00 #x18 #x40)))
  ;; A vector element that is not a real, or more than 65535 values, is refused.
  (fail (nami:encode-command :set-param 4 2 480 0 1 #(5 :x)))
  (fail (nami:encode-command :new-node 3 2 "ap" -1 0 (list 1 (make-array 65536 :initial-element 0d0)))))

(define-test encode-status
  ;; STATUS (type 8), request 5, no payload.
  (true (octet-equal (nami:encode-command :status 5)
                     (octets #x10 #x00 #x00 #x00 #x08 #x00 #x00 #x00 #x05 #x00 #x00 #x00 #x00 #x00 #x00 #x00)))
  (true (octet-equal (nami:encode-command 8 5) (nami:encode-command :status 5)))
  (fail (nami:encode-command :status 5 0)))

(define-test decode-status-ok
  ;; STATUS_OK (type 104), request 5: seven u64 fields.
  (is equal '(:type :status-ok :request-id 5
              :callbacks 1 :late-callbacks 2 :likely-underruns 3 :worst-gap-ns #x0102030405060708
              :oversized-callbacks 5 :late-events 6 :late-notifications-dropped 7)
      (nami:decode-reply
       (octets #x48 #x00 #x00 #x00 #x68 #x00 #x00 #x00 #x05 #x00 #x00 #x00 #x00 #x00 #x00 #x00
               #x01 #x00 #x00 #x00 #x00 #x00 #x00 #x00
               #x02 #x00 #x00 #x00 #x00 #x00 #x00 #x00
               #x03 #x00 #x00 #x00 #x00 #x00 #x00 #x00
               #x08 #x07 #x06 #x05 #x04 #x03 #x02 #x01
               #x05 #x00 #x00 #x00 #x00 #x00 #x00 #x00
               #x06 #x00 #x00 #x00 #x00 #x00 #x00 #x00
               #x07 #x00 #x00 #x00 #x00 #x00 #x00 #x00)))
  ;; One field short is malformed.
  (fail (nami:decode-reply
         (octets #x40 #x00 #x00 #x00 #x68 #x00 #x00 #x00 #x05 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                 #x01 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                 #x02 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                 #x03 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                 #x08 #x07 #x06 #x05 #x04 #x03 #x02 #x01
                 #x05 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                 #x06 #x00 #x00 #x00 #x00 #x00 #x00 #x00))
        'nami:malformed-message))

(define-test encode-new-node-no-params
  (true (octet-equal (nami:encode-command :new-node 2 1 "x" -1 0d0 '())
                     (octets #x36 #x00 #x00 #x00 #x03 #x00 #x00 #x00 #x02 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                             #x01 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                             #x01 #x00 #x78
                             #xff #xff #xff #xff #xff #xff #xff #xff
                             #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                             #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                             #x00 #x00)))
  ;; A seed of NIL is no seed; 0 and 2^64 - 1 are seeds; anything else is
  ;; refused.
  (true (octet-equal (nami:encode-command :new-node 2 1 "x" -1 0d0 '() nil)
                     (nami:encode-command :new-node 2 1 "x" -1 0d0 '())))
  (let ((m (nami:encode-command :new-node 2 1 "x" -1 0d0 '() 0)))
    (is = 1 (aref m 43))
    (true (every #'zerop (subseq m 44 52))))
  (let ((m (nami:encode-command :new-node 2 1 "x" -1 0d0 '() (1- (expt 2 64)))))
    (is = 1 (aref m 43))
    (true (every (lambda (b) (= b 255)) (subseq m 44 52))))
  (fail (nami:encode-command :new-node 2 1 "x" -1 0d0 '() -1))
  (fail (nami:encode-command :new-node 2 1 "x" -1 0d0 '() 1.5)))

(define-test encode-set-seed
  ;; SET_SEED (type 9, v7), request 11, the global seed 2^64 - 1. The
  ;; engine's VEC_SET_SEED.
  (true (octet-equal (nami:encode-command :set-seed 11 (1- (expt 2 64)))
                     (octets #x18 #x00 #x00 #x00 #x09 #x00 #x00 #x00 #x0b #x00 #x00 #x00 #x00 #x00 #x00 #x00
                             #xff #xff #xff #xff #xff #xff #xff #xff)))
  (true (octet-equal (nami:encode-command 9 11 0)
                     (octets #x18 #x00 #x00 #x00 #x09 #x00 #x00 #x00 #x0b #x00 #x00 #x00 #x00 #x00 #x00 #x00
                             #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00)))
  (fail (nami:encode-command :set-seed 11 -1))
  (fail (nami:encode-command :set-seed 11 (expt 2 64)))
  (fail (nami:encode-command :set-seed 11)))

(define-test encode-set-param
  ;; request 2, node #x0001000000000001, time -1, frac 0, index 3, count 1, value 440
  ;; (an integer: the client converts every number it sends to double-float).
  (true (octet-equal (nami:encode-command 4 2 #x0001000000000001 -1 0 3 440)
                     (octets #x34 #x00 #x00 #x00 #x04 #x00 #x00 #x00 #x02 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                             #x01 #x00 #x00 #x00 #x00 #x00 #x01 #x00
                             #xff #xff #xff #xff #xff #xff #xff #xff
                             #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                             #x03 #x00 #x01 #x00
                             #x00 #x00 #x00 #x00 #x00 #x80 #x7b #x40))))

(define-test encode-render
  ;; request 4, until 48000, "o.wav", format 1 (f64).
  (let ((expected (octets #x20 #x00 #x00 #x00 #x06 #x00 #x00 #x00 #x04 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                          #x80 #xbb #x00 #x00 #x00 #x00 #x00 #x00
                          #x05 #x00 #x6f #x2e #x77 #x61 #x76
                          #x01)))
    (true (octet-equal (nami:encode-command 6 4 48000 "o.wav" 1) expected))
    (true (octet-equal (nami:encode-command :render 4 48000 "o.wav" :f64) expected))))

(define-test encode-quit
  (true (octet-equal (nami:encode-command 7 5)
                     (octets #x10 #x00 #x00 #x00 #x07 #x00 #x00 #x00 #x05 #x00 #x00 #x00 #x00 #x00 #x00 #x00))))

(define-test encode-rejects-bad-fields
  (fail (nami:encode-command 1 1))                 ; missing field
  (fail (nami:encode-command 7 1 2))               ; extra field
  (fail (nami:encode-command 99 1))                ; unknown type
  (fail (nami:encode-command 5 1 -2 0 0))          ; node id must be u64
  (fail (nami:encode-command 6 1 0 "x" 2))         ; format 0 or 1
  (fail (nami:encode-command 3 1 1 "x" 0 0 '(0)))  ; odd parameter list
  (fail (nami:encode-command 2 1 (list (list (make-string 70000 :initial-element #\a) "h" "x"))))) ; string > u16

(define-test decode-ok
  (is equal '(:type :ok :request-id 7)
      (nami:decode-reply (octets #x10 #x00 #x00 #x00 #x64 #x00 #x00 #x00 #x07 #x00 #x00 #x00 #x00 #x00 #x00 #x00))))

(define-test decode-hello-ok
  ;; The engine's VEC_HELLO_OK_V6 (engine/core/protocol_test.odin).
  (let ((r (nami:decode-reply
            (octets #x36 #x00 #x00 #x00 #x65 #x00 #x00 #x00 #x01 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                    #x01 #x00                                       ; client_id 1
                    #x06 #x00 #x00 #x00                             ; protocol_version 6
                    #x00 #x00 #x00 #x00 #x00 #x70 #xe7 #x40         ; sample_rate 48000.0
                    #x40 #x00 #x00 #x00                             ; block_size 64
                    #x02 #x00 #x00 #x00                             ; num_outputs 2
                    #x00 #x01 #x00 #x00 #x00 #x00 #x00 #x00         ; output_latency 256
                    #x00 #x02 #x00 #x00                             ; device_latency 512
                    #x00 #x01 #x00 #x00))))                         ; callback_period 256
    (is eq :hello-ok (getf r :type))
    (is = 1 (getf r :request-id))
    (is = 1 (getf r :client-id))
    (is = 6 (getf r :protocol-version))
    (is eql 48000d0 (getf r :sample-rate))
    (is = 64 (getf r :block-size))
    (is = 2 (getf r :num-outputs))
    (is = 256 (getf r :output-latency))
    (is = 512 (getf r :device-latency))
    (is = 256 (getf r :callback-period)))
  ;; A v3 HELLO_OK (no device latency or callback period) is malformed.
  (fail (nami:decode-reply
         (octets #x2e #x00 #x00 #x00 #x65 #x00 #x00 #x00 #x01 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                 #x01 #x00
                 #x03 #x00 #x00 #x00
                 #x00 #x00 #x00 #x00 #x00 #x70 #xe7 #x40
                 #x40 #x00 #x00 #x00
                 #x02 #x00 #x00 #x00
                 #x00 #x01 #x00 #x00 #x00 #x00 #x00 #x00))
        'nami:malformed-message))

(define-test decode-error
  (let ((r (nami:decode-reply
            (octets #x28 #x00 #x00 #x00 #x66 #x00 #x00 #x00 #x09 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                    #x05 #x00
                    #x03 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                    #x0c #x00 #x6e #x6f #x20 #x73 #x75 #x63 #x68 #x20 #x6e #x6f #x64 #x65))))
    (is equal '(:type :error :request-id 9 :kind :unknown-node :node-id 3 :message "no such node") r)))

(define-test decode-invalid-argument-error
  (let ((r (nami:decode-reply
            (octets #x1c #x00 #x00 #x00 #x66 #x00 #x00 #x00 #x09 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                    #x09 #x00
                    #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                    #x00 #x00))))
    (is equal '(:type :error :request-id 9 :kind :invalid-argument :node-id 0 :message "") r)))

(define-test decode-array-pool-full-error
  ;; Kind 10, added within protocol v6.
  (let ((r (nami:decode-reply
            (octets #x1c #x00 #x00 #x00 #x66 #x00 #x00 #x00 #x09 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                    #x0a #x00
                    #x03 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                    #x00 #x00))))
    (is equal '(:type :error :request-id 9 :kind :array-pool-full :node-id 3 :message "") r)))

(define-test decode-load-check-failed-error
  ;; Kind 11 (v8): the node field is the index of the failing LOAD entry. The
  ;; engine's vector (engine/core/protocol_test.odin).
  (let ((r (nami:decode-reply
            (octets #x1f #x00 #x00 #x00 #x66 #x00 #x00 #x00 #x09 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                    #x0b #x00
                    #x02 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                    #x03 #x00 #x62 #x61 #x64))))
    (is equal '(:type :error :request-id 9 :kind :load-check-failed :node-id 2 :message "bad") r)))

(define-test decode-late
  (is equal '(:type :late :request-id 0 :node-id #x0001000000000002 :late-by 37)
      (nami:decode-reply
       (octets #x20 #x00 #x00 #x00 #x67 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
               #x02 #x00 #x00 #x00 #x00 #x00 #x01 #x00
               #x25 #x00 #x00 #x00 #x00 #x00 #x00 #x00))))

(define-test decode-is-strict
  (let ((ok (octets #x10 #x00 #x00 #x00 #x64 #x00 #x00 #x00 #x07 #x00 #x00 #x00 #x00 #x00 #x00 #x00)))
    (fail (nami:decode-reply (subseq ok 0 15)) 'nami:malformed-message)                   ; short header
    (fail (nami:decode-reply (concatenate '(vector (unsigned-byte 8)) ok (octets 0)))   ; size /= length
        'nami:malformed-message))
  ;; OK with a trailing byte that the size field does cover.
  (fail (nami:decode-reply (octets #x11 #x00 #x00 #x00 #x64 #x00 #x00 #x00 #x07 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00))
      'nami:malformed-message)
  ;; LATE missing its last byte (size patched to match).
  (fail (nami:decode-reply (octets #x1f #x00 #x00 #x00 #x67 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                                 #x02 #x00 #x00 #x00 #x00 #x00 #x01 #x00
                                 #x25 #x00 #x00 #x00 #x00 #x00 #x00))
      'nami:malformed-message)
  ;; ERROR with kind 12 (out of range).
  (fail (nami:decode-reply (octets #x1c #x00 #x00 #x00 #x66 #x00 #x00 #x00 #x01 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                                 #x0c #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00))
      'nami:malformed-message)
  ;; Unknown reply type.
  (fail (nami:decode-reply (octets #x10 #x00 #x00 #x00 #x01 #x00 #x00 #x00 #x07 #x00 #x00 #x00 #x00 #x00 #x00 #x00))
      'nami:malformed-message))

;;; Futures

(define-test future-fulfil-await
  (let ((f (nami:make-future)))
    (false (nami:future-done-p f))
    (nami:fulfil f 42)
    (true (nami:future-done-p f))
    (is = 42 (nami:await f :timeout 0))
    ;; The first resolution wins.
    (nami:fulfil f 43)
    (is = 42 (nami:await f))))

(define-test future-fail-await
  (let ((f (nami:make-future)))
    (nami:fail f (make-condition 'nami:engine-error :kind :unknown-node :node-id 3 :message "no such node"))
    (fail (nami:await f) 'nami:engine-error)
    (handler-case (nami:await f)
      (nami:engine-error (e)
        (is eq :unknown-node (nami:engine-error-kind e))
        (is = 3 (nami:engine-error-node-id e))
        (is equal "no such node" (nami:engine-error-message e))))))

(define-test future-await-timeout
  (let ((f (nami:make-future))
        (start (get-internal-real-time)))
    (fail (nami:await f :timeout 0.1) 'nami:future-timeout)
    (let ((elapsed (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
      (true (<= 0.09 elapsed 1)))))

(define-test future-resolved-from-another-thread
  (let ((f (nami:make-future)))
    (bt2:make-thread (lambda () (sleep 0.05) (nami:fulfil f :done)))
    (is eq :done (nami:await f :timeout 2))))
