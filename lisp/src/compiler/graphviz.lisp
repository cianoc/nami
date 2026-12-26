(in-package #:nami)

;;;; Graphviz export of the graph IR, for debugging (spec, "Other compiler
;;;; outputs"). It reads the same loop IR the emitter does: the live nodes
;;;; (LIVE-NODES), their rate classes and the regions (LOWER-TO-LOOP-IR).

(defun dot-escape (string)
  "STRING as the inside of a DOT double-quoted string: backslash and quote
escaped, newlines as DOT's \\n."
  (with-output-to-string (out)
    (loop for c across string
          do (case c
               (#\\ (write-string "\\\\" out))
               (#\" (write-string "\\\"" out))
               (#\Newline (write-string "\\n" out))
               (t (write-char c out))))))

(defun dot-node-label (lir node)
  "The label of NODE in LIR: its id and op (with the literal operands of an
:const, :param, :param-elt, :param-len, :input or :rng-seed, the parameter of a
:param-range or :param-default, the element of a :convert, the bit count of a
:wrap-bits and the message of a :load-check), then its width and rate class on a
second line (an :out, :param-range, :param-default or :load-check node has
neither)."
  (destructuring-bind (id op &rest operands) node
    (let ((*print-readably* nil) (*print-pretty* nil) (*read-default-float-format* 'double-float)
          (width (and (aref (loop-ir-types lir) id) (loop-ir-width lir id)))
          (rate (loop-ir-rate lir id)))
      (format nil "~D ~S~{ ~S~}~@[~%w~D~]~@[ ~(~A~)~]"
              id op
              (cond ((member op '(:const :param :param-elt :param-len :input :rng-seed)) operands)
                    ((member op '(:convert :param-range :param-default)) (list (first operands)))
                    ((member op '(:wrap-bits :load-check)) (list (second operands)))
                    ((eq op :lfb-var) (list (second operands))))
              width rate))))

(defun dot-edges (node)
  "The ids NODE reads, for edges: its operand nodes, and a state variable's init."
  (destructuring-bind (op &rest operands) (rest node)
    (append (node-inputs node)
            (when (and (eq op :fb-var) (second operands)) (list (second operands))))))

(defun synthdef-graphviz (name &optional (stream *standard-output*))
  "Writes a Graphviz DOT digraph of the graph IR of synthdef NAME to STREAM,
for debugging, and returns NIL. There is one node line per live node of the
IR (the nodes that can reach an output, the set the emitter compiles; an
unread sample node is left out), labelled with its id, op, width and rate
class, and one edge from each operand to the node that reads it. Each region
(see SYNTHDEF-REGIONS) is a cluster labelled with its kind, holding its
nodes, :input nodes included; the other nodes are at top level. Nodes are in
id order, so the output is the same on every call.

  (defsynth tone ((freq 220d0)) (out 0 (* 0.1d0 (lf-saw freq))))
  (synthdef-graphviz 'tone)
  ;; digraph \"tone\" {
  ;;   node [shape=box];
  ;;   subgraph cluster_0 {
  ;;     label=\"region 0: per-sample\";
  ;;     \"n3\" [label=\"3 :FB-VAR\\nw1 sample\"];
  ;;     ...
  ;;   }
  ;;   \"n0\" [label=\"0 :PARAM 0 \\\"freq\\\" 220.0\\nw1 block\"];
  ;;   ...
  ;;   \"n0\" -> \"n9\";
  ;;   ...
  ;; }

Examples:
(defsynth doc-gain ((amp 1/2)) (out 0 (* amp 3)))
(let ((dot (with-output-to-string (s) (synthdef-graphviz 'doc-gain s))))
  (list (search \"digraph \\\"doc-gain\\\" {\" dot)
        (and (search \":PARAM 0 \\\\\\\"amp\\\\\\\"\" dot) t)
        (and (search \" -> \" dot) t)))
=> (0 T T)"
  (let* ((lir (lower-to-loop-ir (synthdef-ir name)))
         (live (live-nodes (loop-ir-ir lir)))
         (nodes (remove-if-not (lambda (n) (aref live (first n))) (loop-ir-ir lir)))
         (in-region (make-hash-table)))
    (flet ((node-line (node indent)
             (format stream "~A\"n~D\" [label=\"~A\"];~%" indent (first node)
                     (dot-escape (dot-node-label lir node)))))
      (format stream "digraph \"~A\" {~%  node [shape=box];~%"
              (dot-escape (format nil "~(~A~)" name)))
      (loop for region in (loop-ir-regions lir)
            for i from 0
            do (format stream "  subgraph cluster_~D {~%    label=\"~A\";~%" i
                       (dot-escape (format nil "region ~D: ~(~A~)" i (region-kind region))))
               (dolist (id (region-nodes region))
                 (setf (gethash id in-region) t)
                 (node-line (loop-ir-node lir id) "    "))
               (format stream "  }~%"))
      (dolist (node nodes)
        (unless (gethash (first node) in-region)
          (node-line node "  ")))
      (dolist (node nodes)
        (dolist (from (dot-edges node))
          (format stream "  \"n~D\" -> \"n~D\";~%" from (first node)))))
    (format stream "}~%")
    nil))
