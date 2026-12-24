;;;; The coefficients of SAW and PULSE (lisp/src/compiler/ugen-library-blep.lisp):
;;;; a band-limited step, as a polynomial per output sample. Plain Common Lisp,
;;;; without the engine. To write them into that file again, after a change here:
;;;;
;;;;   sbcl --noinform --non-interactive --load tools/blep-coefficients.lisp \
;;;;        --eval '(nami-blep:write-coefficients)'
;;;;
;;;; The kernel h is a sinc with its cutoff at 0.40625 of the sample rate, 32
;;;; samples long under a Kaiser window of beta 9, at 512 points a sample, made
;;;; minimum-phase through the real cepstrum. Its integral, scaled to end at 1, is
;;;; the step s(t), t from 0 to 32 samples after an edge. K samples after the first
;;;; sample to follow an edge, which it follows by d samples (0 to 1), the step still
;;;; lacks r_k(d) = 1 - s(k + d): for each k from 0 to 31 a polynomial of degree 6 in
;;;; d, the least-squares fit at the 513 points of the kernel.

(defpackage #:nami-blep
  (:use #:cl)
  (:export #:kernel #:coefficients #:write-coefficients))

(in-package #:nami-blep)

(defparameter *cutoff* 0.40625d0 "Of the sample rate.")
(defparameter *taps* 32 "The kernel's length in samples.")
(defparameter *beta* 9d0 "Of the Kaiser window.")
(defparameter *points* 512 "The kernel's points per sample.")
(defparameter *degree* 6 "Of the polynomials.")
(defparameter *fft-size* (expt 2 19) "At least 16 times the kernel's points.")

(deftype dvec () '(simple-array double-float (*)))

(defun dvec (n)
  (make-array n :element-type 'double-float :initial-element 0d0))

(defun fft (re im)
  "The discrete Fourier transform of RE + i IM, in place; their length N is a
power of 2. With the arguments exchanged, N times the inverse."
  (declare (type dvec re im) (optimize speed))
  (let* ((n (length re))
         (cos (dvec (floor n 2)))
         (sin (dvec (floor n 2))))
    (dotimes (k (floor n 2))
      (let ((w (/ (* 2 pi k) n)))
        (setf (aref cos k) (cos w) (aref sin k) (- (sin w)))))
    ;; Bit-reversed order, then the butterflies.
    (let ((j 0))
      (declare (type fixnum j))
      (loop for i of-type fixnum from 0 below (1- n)
            do (when (< i j)
                 (rotatef (aref re i) (aref re j))
                 (rotatef (aref im i) (aref im j)))
               (let ((bit (ash n -1)))
                 (declare (type fixnum bit))
                 (loop while (logtest j bit)
                       do (setf j (logxor j bit) bit (ash bit -1)))
                 (setf j (logior j bit)))))
    (loop for half of-type fixnum = 1 then (* 2 half)
          while (< half n)
          do (let ((stride (floor n (* 2 half))))
               (loop for start of-type fixnum from 0 below n by (* 2 half)
                     do (dotimes (k half)
                          (let* ((a (+ start k))
                                 (b (+ a half))
                                 (c (aref cos (the fixnum (* k stride))))
                                 (s (aref sin (the fixnum (* k stride))))
                                 (x (- (* (aref re b) c) (* (aref im b) s)))
                                 (y (+ (* (aref re b) s) (* (aref im b) c))))
                            (setf (aref re b) (- (aref re a) x)
                                  (aref im b) (- (aref im a) y))
                            (incf (aref re a) x)
                            (incf (aref im a) y))))))
    (values re im)))

(defun bessel-i0 (x)
  "The modified Bessel function I0, by its power series."
  (loop with quarter = (/ (* x x) 4)
        for k from 1
        for term = 1d0 then (/ (* term quarter) (* (1- k) (1- k)))
        for sum = term then (+ sum term)
        until (< term (* 1d-17 sum))
        finally (return sum)))

(defun linear-phase-kernel ()
  "The windowed sinc, from 16 samples before its centre to 16 after."
  (let* ((n (* *taps* *points*))
         (h (dvec (1+ n))))
    (dotimes (i (1+ n) h)
      (let* ((time (/ (- i (/ n 2)) *points*)) ; exact, in samples
             (x (* 2 pi *cutoff* time))
             (u (/ time (/ *taps* 2))))
        (setf (aref h i)
              (* 2 *cutoff* (if (zerop time) 1d0 (/ (sin x) x))
                 (/ (bessel-i0 (* *beta* (sqrt (coerce (- 1 (* u u)) 'double-float))))
                    (bessel-i0 *beta*))))))))

(defun minimum-phase (h)
  "The kernel of H's length and spectrum, but minimum-phase: the cepstrum of the
spectrum's magnitude (at least 1e-9 of its peak), folded onto positive times."
  (let* ((n *fft-size*)
         (re (replace (dvec n) h))
         (im (dvec n)))
    (fft re im)
    (dotimes (i n)
      (setf (aref re i) (sqrt (+ (expt (aref re i) 2) (expt (aref im i) 2)))))
    (let ((floor (* 1d-9 (reduce #'max re))))
      (dotimes (i n)
        (setf (aref re i) (log (max floor (aref re i)))
              (aref im i) 0d0)))
    (fft im re)
    (dotimes (i n)
      (setf (aref re i) (* (/ (aref re i) n) (cond ((or (zerop i) (= i (/ n 2))) 1) ((< i (/ n 2)) 2) (t 0)))
            (aref im i) 0d0))
    (fft re im)
    (dotimes (i n)
      (let ((magnitude (exp (aref re i))) (angle (aref im i)))
        (setf (aref re i) (* magnitude (cos angle))
              (aref im i) (* magnitude (sin angle)))))
    (fft im re)
    (map 'dvec (lambda (x) (/ x n)) (subseq re 0 (length h)))))

(defun kernel ()
  "The kernel, *TAPS* samples of it at *POINTS* points a sample."
  (minimum-phase (linear-phase-kernel)))

(defun step-of (h)
  "H's integral (trapezoids), scaled to end at 1."
  (let ((s (dvec (length h))))
    (loop for i from 1 below (length h)
          do (setf (aref s i) (+ (aref s (1- i)) (/ (+ (aref h (1- i)) (aref h i)) 2))))
    (let ((end (aref s (1- (length s)))))
      (map 'dvec (lambda (x) (/ x end)) s))))

(defun solve (a b)
  "The solution x of A x = B, A a square list of rows: exact, in rationals."
  (let ((rows (mapcar (lambda (row y) (coerce (append row (list y)) 'vector)) a b))
        (n (length b)))
    (setf rows (coerce rows 'vector))
    (dotimes (i n (loop for row across rows collect (aref row n)))
      ;; The matrices here are positive definite: no pivot is 0.
      (let ((pivot (aref (aref rows i) i)))
        (setf (aref rows i) (map 'vector (lambda (x) (/ x pivot)) (aref rows i)))
        (dotimes (j n)
          (unless (= i j)
            (let ((factor (aref (aref rows j) i)))
              (setf (aref rows j) (map 'vector (lambda (x y) (- x (* factor y)))
                                       (aref rows j) (aref rows i))))))))))

(defun fit-polynomial (values)
  "The coefficients, constant first, of the polynomial of *DEGREE* nearest VALUES at
0, 1/*POINTS*, ... 1."
  (let ((points (loop for i to *points* collect (/ i *points*))))
    (flet ((moment (power) (loop for d in points sum (expt d power))))
      (mapcar (lambda (x) (coerce x 'double-float))
              (solve (loop for i to *degree*
                           collect (loop for j to *degree* collect (moment (+ i j))))
                     (loop for i to *degree*
                           collect (loop for d in points
                                         for value in values
                                         sum (* (expt d i) (rational value)))))))))

(defun coefficients ()
  "The coefficients of r_0 to r_31, as a list of 7 lists of 32 double-floats: row j has
those of d^j, one per k."
  (let ((step (step-of (kernel))))
    (apply #'mapcar #'list
           (loop for k below *taps*
                 collect (fit-polynomial (loop for i to *points*
                                               collect (- 1 (aref step (+ (* k *points*) i)))))))))

(defparameter *library*
  (merge-pathnames "../lisp/src/compiler/ugen-library-blep.lisp" (or *load-truename* *compile-file-truename*))
  "The file that holds the coefficients.")

(defun write-coefficients (&optional (path *library*))
  "Writes COEFFICIENTS into the file PATH, in place of the lines between the two that
start with \";; Coefficients:\" and \";; End of the coefficients\"."
  (let* ((lines (with-open-file (in path :external-format :utf-8)
                  (loop for line = (read-line in nil) while line collect line)))
         (start (position-if (lambda (line) (eql 0 (search ";; Coefficients:" line))) lines))
         (end (position-if (lambda (line) (eql 0 (search ";; End of the coefficients" line))) lines))
         (*read-default-float-format* 'single-float))
    (unless (and start end (< start end))
      (error "~A does not have the two lines that enclose the coefficients." path))
    (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
      (format out "~{~A~%~}" (subseq lines 0 (1+ start)))
      (format out "(defparameter *blep-coefficients*~%  '(~{~<(~;~@{~A~^ ~:_~}~;)~:>~^~%    ~})~%  \"~A\")~%"
              (coefficients)
              "The polynomials r_k(d): row j has the coefficients of d^j, for k from 0 to 31.")
      (format out "~{~A~%~}" (nthcdr end lines)))
    path))
