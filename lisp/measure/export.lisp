(in-package #:nami-engine/measure)

;;; Export: NumPy .npy and WAV. Planar vectors in.

(defun channel-vectors (v)
  "V (a vector, or a list of vectors) as a list of (simple-array double-float (*))."
  (mapcar (lambda (x) (coerce x '(simple-array double-float (*))))
          (if (listp v) v (list v))))

(defun write-le (stream value bytes)
  (dotimes (i bytes) (write-byte (ldb (byte 8 (* 8 i)) value) stream)))

(defun double-bits (x)
  (logior (ash (ldb (byte 32 0) (sb-kernel:double-float-high-bits x)) 32)
          (sb-kernel:double-float-low-bits x)))

(defun write-npy (path data)
  "Writes DATA, one vector (shape (n,)) or a list of equal-length vectors
(shape (channels, n)), as NumPy .npy version 1.0, dtype <f8, C order, to
PATH, replacing any file there, and returns PATH. Signals HARNESS-ERROR when
the channels differ in length.

Examples:
(let ((path (merge-pathnames \"build/doc-example.npy\" (nami:repository-root))))
  (write-npy path (list (dc 4 1) (dc 4 2)))
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (file-length s)))
=> 192"
  (let* ((multi (and (listp data) (not (null data))))
         (vectors (channel-vectors data))
         (n (length (first vectors)))
         (shape (if multi
                    (format nil "(~D, ~D)" (length vectors) n)
                    (format nil "(~D,)" n)))
         (dict (format nil "{'descr': '<f8', 'fortran_order': False, 'shape': ~A, }" shape))
         ;; magic(6) + version(2) + len(2) + dict + padding + newline = multiple of 64
         (total (* 64 (ceiling (+ 10 (length dict) 1) 64)))
         (hlen (- total 10)))
    (unless (every (lambda (v) (= (length v) n)) vectors)
      (harness-error "write-npy: channels differ in length."))
    (with-open-file (s path :direction :output :if-exists :supersede
                            :element-type '(unsigned-byte 8))
      (write-sequence #(#x93 78 85 77 80 89 1 0) s)
      (write-le s hlen 2)
      (write-sequence (map 'vector #'char-code dict) s)
      (dotimes (i (- hlen (length dict) 1)) (write-byte 32 s))
      (write-byte 10 s)
      (dolist (v vectors)
        (loop for x across v do (write-le s (double-bits x) 8))))
    path))

(defun write-wav (path vectors sr &key (format :f64))
  "Writes planar VECTORS (a vector or a list of equal-length vectors) as an
interleaved IEEE-float WAV (format tag 3), the engine's layout
(engine/core/wav.odin): 56-byte header with a fact chunk, then the samples.
FORMAT is :f64 or :f32 and SR the sample rate (an integer). Replaces any
file at PATH and returns PATH. Signals HARNESS-ERROR when the channels differ
in length.

Examples:
(let ((path (merge-pathnames \"build/doc-example.wav\" (nami:repository-root))))
  (write-wav path (list (dc 4 1) (dc 4 2)) 48000 :format :f32)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (file-length s)))
=> 88"
  (let* ((vectors (channel-vectors vectors))
         (channels (length vectors))
         (frames (length (first vectors)))
         (bps (ecase format (:f64 8) (:f32 4)))
         (data (* frames channels bps)))
    (unless (every (lambda (v) (= (length v) frames)) vectors)
      (harness-error "write-wav: channels differ in length."))
    (with-open-file (s path :direction :output :if-exists :supersede
                            :element-type '(unsigned-byte 8))
      (flet ((tag (str) (write-sequence (map 'vector #'char-code str) s)))
        (tag "RIFF") (write-le s (+ 48 data) 4) (tag "WAVE")
        (tag "fmt ") (write-le s 16 4)
        (write-le s 3 2) (write-le s channels 2) (write-le s sr 4)
        (write-le s (* sr channels bps) 4) (write-le s (* channels bps) 2)
        (write-le s (* 8 bps) 2)
        (tag "fact") (write-le s 4 4) (write-le s frames 4)
        (tag "data") (write-le s data 4))
      (dotimes (i frames)
        (dolist (v vectors)
          (let ((x (aref v i)))
            (ecase format
              (:f64 (write-le s (double-bits x) 8))
              (:f32 (write-le s (ldb (byte 32 0) (sb-kernel:single-float-bits (coerce x 'single-float))) 4)))))))
    path))
