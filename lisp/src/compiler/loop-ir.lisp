(in-package #:nami)

;;;; Rate classes (spec, compiler stage 2) and the loop IR (stage 7) that
;;;; EMIT-SYNTHDEF prints.
;;;;
;;;; Every node of the graph IR gets a rate class:
;;;;
;;;;   :constant  a :const node
;;;;   :init      depends only on constants and (sample-rate), and is not a
;;;;              :const node: computed once per synthdef, in LOAD
;;;;   :block     depends on a parameter and on nothing :sample: constant
;;;;              between parameter events, computed in UPDATE
;;;;   :sample    depends on an audio input or on state (z1's, fb's or an
;;;;              inlined ugen's state variable), or on the time (sample-time,
;;;;              node-elapsed): computed every sample, in SEGMENT
;;;;
;;;; (:out, :param-range and :load-check nodes have none.) :pack and :chan nodes
;;;; compute nothing (they name channels of other nodes): they get the fastest class of their operands,
;;;; :constant included, and no phase computes them. A ugen is inlined
;;;; (defugen.lisp), so its coefficients are ordinary nodes: init-rate ones are
;;;; computed in LOAD and kept in Shared, block-rate ones in UPDATE and kept in
;;;; the state, and sample-rate ones every sample.
;;;;
;;;; Arithmetic on constants is never folded here: it is init-rate, so the
;;;; emitted code computes it at run time in LOAD, in the order written.

(defparameter *rate-order* '(:constant :init :block :sample))

(defun slower-rate-p (a b)
  "True when rate class A is slower (changes less often) than B."
  (< (position a *rate-order*) (position b *rate-order*)))

(defun combined-rate (rates)
  "The rate class of a computation over values of RATES: the fastest of
them, and at least :init (a computation is never a :constant node)."
  (reduce (lambda (a b) (if (slower-rate-p a b) b a)) rates :initial-value :init))

(defun expression-op-p (op)
  "True when OP is an arithmetic or expression-language IR op computed from
its operands alone (no state)."
  (or (member op '(:+ :- :* :/ :neg
                   ;; Numeric types and integer operations (types.lisp).
                   :convert :mod :rem :logand :logior :logxor :lognot :ash :wrap-bits))
      (and (find op *expression-operators* :key #'third)
           (not (eq op :sample-rate)))))

(defun feedback-op-p (op)
  "True for the IR ops with state of their own: :z1, :fb-var (an fb form's
variable or a ugen's state variable) and :fb (graph.lisp), one sample each,
:delay, a delay line, and :lfb-var and :lfb, a local-feedback's line of d
samples (delays.lisp)."
  (member op '(:z1 :fb-var :fb :delay :lfb-var :lfb)))

(defun param-op-p (op)
  "True for the ops that read a parameter from the state: :param, and an
array parameter's :param-elt (an element) and :param-len (its length)."
  (member op '(:param :param-elt :param-len)))

(defun alias-op-p (op)
  "True for the ops that compute nothing but name channels of other nodes."
  (member op '(:pack :chan)))

(defun node-inputs (node)
  "The node ids NODE (id op . operands) reads: its operands but literals (a
ugen template's :arg, compiled through IR-LOOP-MEMBERS too, has only those). A
runtime loop (LOOP-RUN-OP-P) reads what its body reads from outside the
loop (LOOP-OUTER-READS); a :loop-final node reads its loop."
  (destructuring-bind (op &rest operands) (rest node)
    (case op
      ((:arg :const :param :param-elt :param-len :input :sample-rate :sample-time :node-elapsed
        :fb-var :lfb-var :rng-seed)
       '())
      (:chan (list (first operands)))
      ((:out :param-range :param-default) (rest operands))
      ((:loop-reduce :loop-collect :loop-do :loop-newton) (loop-outer-reads node))
      (:loop-final (list (second operands)))
      (t (node-operand-ids op operands)))))

;;; Runtime loops (loops.lisp). A runtime loop is a :loop node L, the
;;; iteration index, its body (the nodes that read L, directly or through
;;; other nodes of the body, and the state of ugens called with them) and one
;;; node R that runs it: a :loop-reduce, :loop-collect or :loop-do node, or a
;;; SOLVE-NEWTON's :loop-newton (newton.lisp), which lists what the body reads
;;; from outside the loop after its own operands.
;;; The body's nodes are the loop's members: no phase computes them on their
;;; own; R computes them, all of them, on each iteration (emit.lisp).

(defun loop-run-op-p (op)
  "True for the ops of the node that runs a runtime loop."
  (member op '(:loop-reduce :loop-collect :loop-do :loop-newton)))

(defun loop-value-op-p (op)
  "True for the ops that read a runtime loop's result outside it."
  (member op '(:loop-elt :loop-len :loop-final)))

(defun loop-run-loop (node)
  "The id of the :loop node of the runtime loop that NODE (a LOOP-RUN-OP-P
node) runs."
  (destructuring-bind (op &rest operands) (rest node)
    (ecase op
      (:loop-reduce (second operands))
      ((:loop-collect :loop-do :loop-newton) (first operands)))))

(defun loop-outer-reads (node)
  "The ids that the body of the runtime loop NODE runs reads from outside it."
  (destructuring-bind (op &rest operands) (rest node)
    (ecase op
      (:loop-reduce (nthcdr 4 operands))
      (:loop-collect (nthcdr 3 operands))
      (:loop-do (rest operands))
      (:loop-newton (nthcdr (+ 3 (* 2 (third operands))) operands)))))

(defun newton-carries (node)
  "The :loop-carry nodes of the :loop-newton NODE, the elements of its x."
  (subseq node 5 (+ 5 (fifth node))))

(defun newton-steps (node)
  "The ids of the steps of the :loop-newton NODE, one per element of its x."
  (let ((n (fifth node)))
    (subseq node (+ 5 n) (+ 5 n n))))

(defun loop-lane (nodes members l width-of ids lane)
  "What channel LANE of the nodes IDS is computed from: (values body outer),
BODY the channels of loop L's members, ((id channel) ...) in IR order, each a
node that computes something (not :pack and :chan, which are followed) or a
:loop-carry, and OUTER the ids read from outside the loop. NODES are the nodes
and MEMBERS their loops (IR-LOOP-MEMBERS), by id; (FUNCALL WIDTH-OF id) is a
node's width."
  (let ((seen (make-hash-table :test 'equal))
        (body '())
        (outer '()))
    (labels ((visit (id k)
               (let ((key (list id (if (= (funcall width-of id) 1) 0 k))))
                 (unless (gethash key seen)
                   (setf (gethash key seen) t)
                   (destructuring-bind (op &rest operands) (rest (aref nodes id))
                     (cond ((not (eql (aref members id) l)) (pushnew id outer))
                           ((eq op :pack) (visit (nth (second key) operands) 0))
                           ((eq op :chan) (visit (first operands) (second operands)))
                           (t (push key body)
                              (if (eq op :loop-carry)
                                  (visit (second operands) k)
                                  (dolist (o (node-operand-ids op operands)) (visit o k))))))))))
      (dolist (id ids) (visit id lane)))
    (values (sort body (lambda (a b) (or (< (first a) (first b))
                                         (and (= (first a) (first b)) (< (second a) (second b))))))
            outer)))

(defun ir-loop-members (ir)
  "By id, the :loop node whose body each node of IR (a list or vector of
nodes in id order) belongs to, or NIL; the :loop node belongs to itself.
The second value is the id of a node that would belong to two loops, or of
a runtime loop (its :loop or run node) inside another's body, else NIL."
  (let* ((nodes (coerce ir 'vector))
         (members (make-array (length nodes) :initial-element nil))
         (conflict nil)
         (changed t))
    (flet ((join (id loop)
             (let ((old (aref members id)))
               (cond ((null old) (setf (aref members id) loop changed t))
                     ((/= old loop) (setf conflict (or conflict id)))))))
      (loop while changed
            do (setf changed nil)
               (loop for node across nodes
                     do (destructuring-bind (id op &rest operands) node
                          (if (eq op :loop)
                              (join id id)
                              (dolist (o (node-inputs node))
                                (let ((l (aref members o)))
                                  (when l (join id l)))))
                          ;; The state stored by a body's :fb (or :lfb) is the body's.
                          (when (member op '(:fb :lfb))
                            (let ((l (aref members (second operands))))
                              (when l (join (first operands) l)))))))
      (loop for node across nodes
            for (id op . operands) = node
            when (or (and (loop-run-op-p op) (aref members id))
                     (and (eq op :loop) (aref members (first operands))))
              do (setf conflict (or conflict id))))
    (values members conflict)))

(defun loop-member-ids (members l)
  "The ids of the members of loop L, in id order."
  (loop for id below (length members) when (eql (aref members id) l) collect id))

(defun loop-body-outer-reads (members l ir)
  "The ids the members of loop L read from outside it, sorted."
  (let ((nodes (coerce ir 'vector)))
    (sort (remove-duplicates
           (loop for id in (loop-member-ids members l)
                 append (remove-if (lambda (o) (eql (aref members o) l))
                                   (node-inputs (aref nodes id)))))
          #'<)))

(defun live-nodes (ir)
  "By id, whether each node of IR can reach an output, a parameter's range or a
stability check: an :out, :param-range or :load-check node, a node one reads, a
state variable's init, and the store into a state variable that is live."
  ;; The roots are the :out nodes and the :load-check nodes, the only ops with
  ;; an effect beyond their value (a check can refuse the LOAD, whether or not
  ;; the value it guards is used), and the :param-range nodes, whose bounds are
  ;; kept. Any future op with a side effect (a write to a buffer or bus, a send, a random
  ;; generator's draw that others observe) must be added as a root here,
  ;; or SEGMENT will drop it when nothing reads its value.
  (let* ((nodes (coerce ir 'vector))
         (live (make-array (length nodes) :initial-element nil))
         (changed t))
    (flet ((mark (id)
             (unless (aref live id)
               (setf (aref live id) t changed t))))
      (loop for node across nodes
            when (member (second node) '(:out :param-range :param-default :load-check)) do (mark (first node)))
      (loop while changed
            do (setf changed nil)
               (loop for node across nodes
                     for (id op . operands) = node
                     do (when (aref live id)
                          (mapc #'mark (node-inputs node))
                          (when (and (eq op :fb-var) (second operands))
                            (mark (second operands))))
                        (when (and (member op '(:fb :lfb)) (aref live (first operands)))
                          (mark id)))))
    live))

(defun node-rate-classes (ir)
  "A vector of the rate class of each node of IR, by id: :constant, :init,
:block or :sample (NIL for :out, :param-range and :load-check), or :loop for a
member of a runtime loop's body (computed by the node that runs the loop)."
  (let* ((rates (make-array (length ir)))
         (members (ir-loop-members ir))
         ;; The loops whose body has state.
         (stateful (let ((table (make-hash-table)))
                     (dolist (node ir table)
                       (when (and (aref members (first node)) (feedback-op-p (second node)))
                         (setf (gethash (aref members (first node)) table) t))))))
    (dolist (node ir rates)
      (destructuring-bind (id op &rest operands) node
        (declare (ignore operands))
        (flet ((input-rates () (mapcar (lambda (i) (aref rates i)) (node-inputs node))))
          (setf (aref rates id)
                (cond ((aref members id) :loop) ; computed by the node that runs its loop
                      ((loop-run-op-p op)
                       ;; At least block rate (it runs in UPDATE), and
                       ;; sample rate when its body has state.
                       (if (gethash (loop-run-loop node) stateful)
                           :sample
                           (combined-rate (cons :block (input-rates)))))
                      ((loop-value-op-p op) (combined-rate (input-rates)))
                      ((eq op :const) :constant)
                      ((eq op :sample-rate) :init)
                      ((member op '(:param :param-elt :param-len)) :block)
                      ;; Set in START, from the node's seed.
                      ((eq op :rng-seed) :block)
                      ((member op '(:input :sample-time :node-elapsed)) :sample)
                      ((member op '(:out :param-range :param-default :load-check)) nil)
                      ((alias-op-p op)
                       (reduce (lambda (a b) (if (slower-rate-p a b) b a)) (input-rates)))
                      ((feedback-op-p op) :sample)
                      ((expression-op-p op) (combined-rate (input-rates)))
                      (t (error "Unknown IR op ~S." op)))))))))

(defun node-param-deps (ir)
  "A vector of the parameter indices each node of IR depends on, by id."
  (let ((deps (make-array (length ir) :initial-element '())))
    (dolist (node ir deps)
      (setf (aref deps (first node))
            (if (member (second node) '(:param :param-elt :param-len))
                (list (third node))
                (reduce #'union (mapcar (lambda (i) (aref deps i)) (node-inputs node))
                        :initial-value '()))))))

;;; The loop IR. A step is (:value id), computing the value of node ID on
;;; each of its channels. Later stages extend it (per-sample regions).
;;;
;;; A node of width N is N scalar computations, one per channel, except in
;;; a :per-sample region of width N >= 2, where EMIT-SYNTHDEF-BODY packs the
;;; channels into SIMD lanes (when *SIMD* and SIMD-REGION-P, which decides
;;; for regions with a delay, a runtime loop or a local-feedback). Channel k
;;; of node ID is named n<id> when the node is width 1, else n<id>c<k>; its
;;; state is that name, _, prev.
;;;
;;; It also holds the layout of the state and of Shared, as Odin field names
;;; (each of its node's element type, LOOP-IR-FIELD-ELEMENT; the parameters
;;; are f64): the state is p (the parameters), then STATE-FIELDS; Shared is
;;; the initial state image (a whole State), sample_rate, then SHARED-FIELDS.
;;; A field named n<id> (n<id>c<k>) holds node ID's value (channel k), and
;;; n<id>_prev (n<id>c<k>_prev) the state of a :z1 or :fb-var node. The
;;; channels of one variable of a width-N node are N consecutive fields,
;;; channel 0 first, so that they can become one vector of N lanes.

(defstruct (loop-ir (:constructor %make-loop-ir))
  (ir '() :read-only t)                 ; the graph IR
  (nodes #() :read-only t)              ; the graph IR as a vector, by id
  (types #() :read-only t)              ; IR-VALUE-TYPES
  (rates #() :read-only t)              ; NODE-RATE-CLASSES
  (load '() :read-only t)               ; steps computed once in LOAD, in IR order
  (checks '() :read-only t)             ; ids of the :load-check nodes, run after them, in IR order
  (update '() :read-only t)             ; ((param-index ...) (step ...)) groups, see LOWER-TO-LOOP-IR
  (segment '() :read-only t)            ; ids of the :sample nodes, in IR order
  ;; The layout, set by LOWER-TO-LOOP-IR:
  (shared-values '())                   ; ids of the init values kept in Shared (read outside LOAD)
  (node-state-fields '())               ; the state of the nodes in SEGMENT (NODE-STATE-FIELDS), in order
  (regions '())                         ; LOOP-IR-REGIONS's
  (block-value-fields '())              ; the block values, in the state, in UPDATE order
  (state-initial-values '())            ; ((field id k [length]) ...): image fields set to channel K
                                        ; of node ID (a :constant or :init node) in LOAD: the
                                        ; initial values of ugen state variables (every
                                        ; element, for an array field of LENGTH); the rest are 0
  (seeded-fields '())                   ; ((field call word) ...): state fields START sets from the
                                        ; node's seed, the random generators' (:rng-seed nodes)
  (field-elements (make-hash-table :test 'equal)) ; field name -> element type
  ;; Runtime loops (loops.lisp):
  (members #())                         ; IR-LOOP-MEMBERS
  (loop-fields '()))                    ; ((field odin-type) ...): state fields after the others,
                                        ; arrays of a loop's maximum (state per iteration,
                                        ; COLLECT's elements) and COLLECT's lengths

(defun loop-ir-node (lir id)
  (aref (loop-ir-nodes lir) id))

(defun loop-ir-rate (lir id)
  (aref (loop-ir-rates lir) id))

(defun loop-ir-width (lir id)
  (value-type-width (aref (loop-ir-types lir) id)))

(defun loop-ir-member-p (lir id l)
  "True when node ID belongs to the body of runtime loop L."
  (eql (aref (loop-ir-members lir) id) l))

(defun loop-ir-loop-body (lir l)
  "The members of runtime loop L (its :loop node included), in IR order."
  (loop-member-ids (loop-ir-members lir) l))

(defun loop-ir-loop-max (lir l)
  "The maximum count of runtime loop L."
  (fourth (loop-ir-node lir l)))

(defun loop-ir-element (lir id)
  "The element type of node ID (types.lisp)."
  (value-type-element (aref (loop-ir-types lir) id)))

(defun loop-ir-field-element (lir field)
  "The element type of the state or Shared field FIELD (a name)."
  (or (gethash field (loop-ir-field-elements lir))
      (error "No field ~S." field)))

(defun resolve-channel (lir id k)
  "The node and channel that channel K of node ID is, through :pack and
:chan: (values node-id channel), the node computed by a phase or a
parameter, constant or input. A width-1 node is the same on every channel."
  (let ((node (loop-ir-node lir id))
        (k (if (= (loop-ir-width lir id) 1) 0 k)))
    (case (second node)
      (:pack (resolve-channel lir (nth k (cddr node)) 0))
      (:chan (resolve-channel lir (third node) (fourth node)))
      (t (values id k)))))

(defun channel-base (lir id k)
  "The name of channel K of the computed node ID: n<id>, or n<id>c<k> when
the node is wider than 1."
  (if (= (loop-ir-width lir id) 1)
      (format nil "n~D" id)
      (format nil "n~Dc~D" id k)))

(defun node-channel-bases (lir id)
  (loop for k below (loop-ir-width lir id) collect (channel-base lir id k)))

(defun channel-fields (lir id names)
  "The fields of variables NAMES of node ID: per name, one per channel."
  (loop for name in names
        append (mapcar (lambda (base) (format nil "~A_~A" base name)) (node-channel-bases lir id))))

(defun resolved-reads (lir ids)
  "The computed nodes (and parameters, constants and inputs) that reading
the nodes IDS reads, through :pack and :chan."
  (loop for id in ids
        for node = (loop-ir-node lir id)
        append (if (alias-op-p (second node))
                   (resolved-reads lir (node-inputs node))
                   (list id))))

(defun step-reads (lir step)
  "The node ids STEP reads."
  (destructuring-bind (kind id) step
    (ecase kind
      (:value (resolved-reads lir (node-inputs (loop-ir-node lir id)))))))

(defun segment-node-reads (lir id)
  "The node ids the per-sample code of the :sample node ID reads."
  (let ((node (loop-ir-node lir id)))
    (resolved-reads
     lir
     ;; (An :fb node reads its variable: it stores its value there.)
     (cond ((member (second node) '(:input :fb-var :lfb-var)) '())
           (t (node-inputs node))))))

(defun loop-ir-output-reads (lir)
  "The node ids the :out nodes write."
  (resolved-reads lir (loop for node in (loop-ir-ir lir)
                            when (eq (second node) :out) append (cdddr node))))

(defun loop-ir-segment-reads (lir)
  "The node ids SEGMENT reads: by its per-sample code and the outputs."
  (remove-duplicates (append (loop for id in (loop-ir-segment lir)
                                   append (segment-node-reads lir id))
                             (loop-ir-output-reads lir))))

(defun node-state-fields (lir id)
  "The state fields of the :sample node ID, on every channel: the previous
value (prev) of a :z1 or :fb-var node, the write position (pos, an i64) of
a :delay node's line, else none; and one for all channels, the position
n<id>_pos (an i64) of an :lfb-var node's lines. (An :fb or :lfb node's
state is its variable's; a line's samples follow the state,
LOOP-IR-DELAY-LINES and LOOP-IR-FEEDBACK-LINES.)"
  (case (second (loop-ir-node lir id))
    ((:z1 :fb-var) (channel-fields lir id '("prev")))
    (:delay (channel-fields lir id '("pos")))
    (:lfb-var (list (format nil "n~D_pos" id)))))

(defun loop-ir-reads-op-p (lir op)
  "True when SEGMENT computes a node of OP."
  (some (lambda (id) (eq (second (loop-ir-node lir id)) op)) (loop-ir-segment lir)))

(defun loop-ir-delay-lines (lir)
  "The delay lines of LIR (delays.lisp), one per channel of each :delay node
SEGMENT computes, in IR order: ((base kind max) ...), BASE the channel's
name (n<id> or n<id>c<k>), KIND :n, :l or :c and MAX the maximum in
seconds."
  (loop for id in (loop-ir-segment lir)
        for node = (loop-ir-node lir id)
        when (eq (second node) :delay)
          append (mapcar (lambda (base) (list base (third node) (sixth node)))
                         (node-channel-bases lir id))))

(defun loop-ir-feedback-lines (lir)
  "The lines of the local-feedback forms of LIR (delays.lisp), one per
channel of each :lfb-var node SEGMENT computes, in IR order: ((base id d)
...), BASE the channel's name, ID the node and D its delay in samples or
:BLOCK (the block size)."
  (loop for id in (loop-ir-segment lir)
        for node = (loop-ir-node lir id)
        when (eq (second node) :lfb-var)
          append (mapcar (lambda (base) (list base id (fourth node)))
                         (node-channel-bases lir id))))

(defun loop-ir-update-steps (lir)
  (loop for (nil steps) in (loop-ir-update lir) append steps))

(defun loop-ir-state-fields (lir)
  "The state's fields after p, in order."
  (append (loop-ir-node-state-fields lir) (loop-ir-block-value-fields lir)))

(defun loop-ir-shared-fields (lir)
  "Shared's fields after the image and sample_rate, in order."
  (loop for id in (loop-ir-shared-values lir) append (node-channel-bases lir id)))

(defun lower-to-loop-ir (ir &optional notes)
  "The loop IR of the graph IR IR, NOTES being GRAPH-RANGE-NOTES of its graph
(FIND-REGIONS reads :inner; without it no region has that key):

LOAD: the init nodes, in IR order: computed once, into Shared. Then the
stability checks (CHECKS), in IR order, which is the order of the source.

UPDATE: the block nodes (but parameters), grouped by the parameters they
depend on, as ((param-index ...) (step ...)), the indices sorted: a group
is recomputed at start and after an event for one of its parameters. Steps
are in IR order within a group, and groups depending on fewer parameters
come first, so a step's inputs are recomputed before it.

SEGMENT: the sample nodes, in IR order.

The block and sample nodes no output depends on (LIVE-NODES) are left out, as a channel
of a list that is never read."
  (let* ((rates (node-rate-classes ir))
         (live (live-nodes ir))
         (deps (node-param-deps ir))
         (types (ir-value-types ir))
         (nodes (coerce ir 'vector))
         (load '())
         (block-steps '())
         (segment '()))
    (dolist (node ir)
      (destructuring-bind (id op &rest operands) node
        (declare (ignore operands))
        (unless (alias-op-p op)
          (case (aref rates id)
            (:init (push (list :value id) load))
            ;; What nothing reads is left out: a COLLECT's elements (there is one
            ;; per element of its maximum), and with them whatever reads only them.
            ;; (START computes an :rng-seed: LOOP-IR-SEEDED-FIELDS.)
            (:block (when (and (aref live id) (not (param-op-p op)) (not (eq op :rng-seed)))
                      (push (list :value id) block-steps)))
            (:sample (when (aref live id) (push id segment)))))))
    (flet ((step-deps (step)
             (sort (copy-list (aref deps (second step))) #'<)))
      (let ((groups '()))               ; ((deps step ...) ...), newest first
        (dolist (step (nreverse block-steps))
          (let* ((d (step-deps step))
                 (group (assoc d groups :test #'equal)))
            (if group
                (push step (cdr group))
                (push (list d step) groups))))
        (let ((lir (%make-loop-ir
                    :ir ir :nodes nodes :types types
                    :rates rates
                    :load (nreverse load)
                    :checks (loop for (id op) in ir
                                  when (and (eq op :load-check) (aref live id)) collect id)
                    :update (stable-sort (mapcar (lambda (g) (list (first g) (reverse (rest g))))
                                                 (reverse groups))
                                         #'< :key (lambda (g) (length (first g))))
                    :segment (nreverse segment))))
          (setf (loop-ir-members lir) (ir-loop-members ir))
          ;; Init values read outside LOAD, and the bounds of parameters, are
          ;; kept in Shared.
          (setf (loop-ir-shared-values lir)
                (sort (remove-duplicates
                       (remove-if-not (lambda (i) (eq (aref rates i) :init))
                                      (append (loop for step in (loop-ir-update-steps lir)
                                                    append (step-reads lir step))
                                              (loop for node in ir
                                                    when (eq (second node) :param-range)
                                                      append (node-inputs node))
                                              (loop-ir-segment-reads lir))))
                      #'<))
          (setf (loop-ir-regions lir) (find-regions lir (getf notes :inner)))
          ;; The layout.
          (setf (loop-ir-node-state-fields lir)
                (loop for id in (loop-ir-segment lir) append (node-state-fields lir id))
                (loop-ir-block-value-fields lir)
                (loop for (nil id) in (loop-ir-update-steps lir)
                      unless (result-less-p lir id)
                        append (node-channel-bases lir id))
                ;; A state variable (:fb-var w init) starts at INIT on every
                ;; channel: its prev fields in the image.
                (loop-ir-state-initial-values lir)
                (loop for id in (loop-ir-segment lir)
                      for node = (loop-ir-node lir id)
                      when (and (eq (second node) :fb-var) (fourth node)
                                (not (rng-seed-node lir (fourth node))))
                        append (multiple-value-bind (init k) (resolve-channel lir (fourth node) 0)
                                 (mapcar (lambda (field) (list field init k))
                                         (channel-fields lir id '("prev")))))
                ;; A random generator's state word: its image field stays 0.
                (loop-ir-seeded-fields lir)
                (loop for id in (loop-ir-segment lir)
                      for node = (loop-ir-node lir id)
                      for seed = (and (eq (second node) :fb-var) (fourth node)
                                      (rng-seed-node lir (fourth node)))
                      when seed
                        append (mapcar (lambda (field) (list* field (cddr seed)))
                                       (channel-fields lir id '("prev"))))
                ;; Runtime loops: the state of their bodies, per iteration,
                ;; and COLLECT's elements and length.
                (loop-ir-loop-fields lir) (loop-fields lir))
          (setf (loop-ir-state-initial-values lir)
                (append (loop-ir-state-initial-values lir) (loop-initial-values lir)))
          ;; Each field has its node's element type.
          (flet ((note (id fields)
                   (dolist (f fields)
                     (setf (gethash f (loop-ir-field-elements lir)) (loop-ir-element lir id)))))
            (dolist (id (loop-ir-segment lir))
              (if (member (second (loop-ir-node lir id)) '(:delay :lfb-var))
                  ;; A line's write position.
                  (dolist (f (node-state-fields lir id))
                    (setf (gethash f (loop-ir-field-elements lir)) :i64))
                  (note id (node-state-fields lir id))))
            (loop for (nil id) in (loop-ir-update-steps lir)
                  unless (result-less-p lir id)
                    do (note id (node-channel-bases lir id)))
            (dolist (id (loop-ir-shared-values lir))
              (note id (node-channel-bases lir id))))
          lir)))))

(defun rng-seed-node (lir id)
  "Node ID when it is an :rng-seed node, else NIL."
  (let ((node (loop-ir-node lir id)))
    (and (eq (second node) :rng-seed) node)))

(defun result-less-p (lir id)
  "True when node ID is a COLLECT or DO loop, or a SOLVE-NEWTON: it has no value
of its own to keep (COLLECT's are in LOOP-FIELDS, the others' in their carries)."
  (member (second (loop-ir-node lir id)) '(:loop-collect :loop-do :loop-newton)))

(defun loop-ir-loop-runs (lir)
  "The nodes that run runtime loops, in UPDATE or SEGMENT, in IR order."
  (sort (remove-if-not (lambda (id) (loop-run-op-p (second (loop-ir-node lir id))))
                       (append (mapcar #'second (loop-ir-update-steps lir)) (loop-ir-segment lir)))
        #'<))

(defun loop-state-members (lir r)
  "The members of the body of the runtime loop that R runs with state per
iteration: :z1 and :fb-var nodes."
  (remove-if-not (lambda (id) (member (second (loop-ir-node lir id)) '(:z1 :fb-var)))
                 (loop-ir-loop-body lir (loop-run-loop (loop-ir-node lir r)))))

(defun loop-fields (lir)
  "The state fields of the runtime loops of LIR, as ((field odin-type) ...)."
  (loop for r in (loop-ir-loop-runs lir)
        for node = (loop-ir-node lir r)
        for max = (loop-ir-loop-max lir (loop-run-loop node))
        append (loop for m in (loop-state-members lir r)
                     append (mapcar (lambda (field)
                                      (list field (format nil "[~D]~A" max
                                                          (element-odin-type (loop-ir-element lir m)))))
                                    (channel-fields lir m '("prev"))))
        when (eq (second node) :loop-collect)
          append (list (list (format nil "n~D_arr" r)
                             (format nil "[~D]~A" max (element-odin-type (loop-ir-element lir r))))
                       (list (format nil "n~D_len" r) "i64"))))

(defun loop-initial-values (lir)
  "The STATE-INITIAL-VALUES entries of the runtime loops' state variables
that start at a value: (field init k length), every element."
  (loop for r in (loop-ir-loop-runs lir)
        for max = (loop-ir-loop-max lir (loop-run-loop (loop-ir-node lir r)))
        append (loop for m in (loop-state-members lir r)
                     for node = (loop-ir-node lir m)
                     when (and (eq (second node) :fb-var) (fourth node))
                       append (multiple-value-bind (init k) (resolve-channel lir (fourth node) 0)
                                (mapcar (lambda (field) (list field init k max))
                                        (channel-fields lir m '("prev")))))))

;;; Regions (spec, compiler stage 4). The :sample nodes form regions: the
;;; connected components of the graph of :sample nodes and the :sample
;;; nodes they read (through :pack and :chan). Constant, init and block
;;; values a region reads are its inputs, not part of it. Each region is one
;;; fused loop, its state loaded before the loop and stored after it. As
;;; every read between :sample nodes is inside one region, no value crosses
;;; from one region to another: each writes its own outputs.
;;;
;;; A region is :per-sample when it holds a node with state (:z1, :fb-var
;;; or :fb, which an inlined ugen's state is): its samples depend on the one
;;; before. Otherwise it is
;;; :vector (arithmetic, expression operators, libm calls, audio inputs and
;;; time values only), and can be computed several samples at a time; or :chunked when
;;; its only state is local-feedback lines (delays.lisp): it is computed in
;;; chunks of at most d samples, several samples at a time within a chunk.
;;; A region with local-feedback lines also has :chunks t, whatever its
;;; kind: it runs in chunks (one sample at a time within them when
;;; :per-sample).

(defun find-regions (lir &optional inner)
  "The regions of the loop IR LIR, ordered by their first node: each a plist
(:kind k :nodes (id ...) :width w), nodes in IR order, w the widest node's
width, then :loop t when the region runs a runtime loop, :delay t when it
has a delay line, :chunks t when it has a local-feedback line, and :inner t
when it is as wide as a state variable that is a vector inside one channel, one of
the table INNER (GRAPH-INNER). Any of the first three makes a :per-sample region
SIMD across channels only with the last, at least 32 wide (SIMD-REGION-P)."
  (let* ((segment (loop-ir-segment lir))
         (parent (make-hash-table)))
    (labels ((root (id)
               (let ((p (gethash id parent id)))
                 (if (= p id) id (setf (gethash id parent) (root p)))))
             (join (a b)
               (let ((ra (root a)) (rb (root b)))
                 (unless (= ra rb)
                   (setf (gethash (max ra rb) parent) (min ra rb))))))
      (dolist (id segment)
        (setf (gethash id parent) id))
      (dolist (id segment)
        (dolist (r (segment-node-reads lir id))
          (when (eq (loop-ir-rate lir r) :sample)
            (join id r))))
      (let ((groups '()))                 ; ((root id ...) ...), newest first, ids reversed
        (dolist (id segment)
          (let ((group (assoc (root id) groups)))
            (if group
                (push id (cdr group))
                (push (list (root id) id) groups))))
        (loop for (nil . ids) in (sort groups #'< :key #'first)
              for nodes = (reverse ids)
              for loops = (some (lambda (id) (loop-run-op-p (second (loop-ir-node lir id)))) nodes)
              for delays = (some (lambda (id) (eq (second (loop-ir-node lir id)) :delay)) nodes)
              for chunks = (some (lambda (id) (eq (second (loop-ir-node lir id)) :lfb-var)) nodes)
              for state = (some (lambda (id)
                                  (let ((op (second (loop-ir-node lir id))))
                                    (and (feedback-op-p op) (not (member op '(:lfb-var :lfb))))))
                                nodes)
              for width = (reduce #'max nodes :key (lambda (id) (loop-ir-width lir id)))
              ;; A runtime loop makes its region per-sample.
              collect (list* :kind (cond ((or loops state) :per-sample)
                                         (chunks :chunked)
                                         (t :vector))
                             :nodes nodes
                             :width width
                             (append (and loops (list :loop t))
                                     ;; Its lines are scalar code, channel by channel.
                                     (and delays (list :delay t))
                                     ;; It runs in chunks (emit.lisp).
                                     (and chunks (list :chunks t))
                                     (and inner
                                          (some (lambda (id)
                                                  (and (gethash id inner) (= (loop-ir-width lir id) width)))
                                                nodes)
                                          (list :inner t)))))))))

(defun region-kind (region) (getf region :kind))
(defun region-nodes (region) (getf region :nodes))

(defun synthdef-loop-ir (name)
  "The loop IR of synthdef NAME (a symbol, or a synthdef)."
  (let ((synthdef (find-synthdef name)))
    (lower-to-loop-ir (%synthdef-ir synthdef) (%synthdef-range-notes synthdef))))

(defun synthdef-regions (name)
  "The regions of synthdef NAME: a list of (:kind k :nodes (id ...) :width
w), one per connected component of its :sample nodes (graph IR ids, in IR
order), ordered by first node. K is :per-sample when the region holds a
node with state (z1, fb, a delay line or a ugen's state variable), :chunked
when its only state is that of local-feedback forms, else :vector; W is its
widest node's width. Each region is emitted as one fused loop; a :vector
region is vectorised across time (see *VECTORIZE-ACROSS-TIME*), a :chunked
one too, in chunks of at most the local-feedback's delay, and a :per-sample
region of width 2 or more across its channels (see *SIMD*). A region with a
delay line has :DELAY T beside the others, one with a runtime loop :LOOP T and one
with a local-feedback :CHUNKS T: these are computed across their channels only
when they also have :INNER T, that is, when W is the width of a vector that a ugen
keeps inside one channel, as SAW does, rather than the number of channels, and W is
at least 32.

Examples:
(defsynth doc-pair ((freq 220)) (out 0 (list (lf-saw freq) (z1 (lf-saw freq)))))
(mapcar (lambda (region) (list (getf region :kind) (getf region :width)))
        (synthdef-regions 'doc-pair))
=> ((:PER-SAMPLE 1))
(defsynth doc-gain ((amp 1/2)) (out 0 (* amp 3)))
(synthdef-regions 'doc-gain)
=> NIL
(defsynth doc-ringing ((x 1/4)) (out 0 (local-feedback (y :delay 37) (+ x (* 1/2 y)))))
(mapcar (lambda (region) (list (getf region :kind) (getf region :chunks)))
        (synthdef-regions 'doc-ringing))
=> ((:CHUNKED T))"
  (loop-ir-regions (synthdef-loop-ir name)))
