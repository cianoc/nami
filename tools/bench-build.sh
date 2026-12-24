#!/bin/sh
# Best-of-5 wall time (ms) of a clean synthdef build, for an empty library and
# for test-tone, using the exact command build-synthdef runs; then best-of-3
# for 20 distinct synthdefs at 1 job and at the :auto job count (on macOS, at
# both the utility and background QoS clamps), each synthdef in its own
# library; then the batched variants: one library holding the same 20
# synthdefs, the 20 split into K batches built in parallel by
# build-synthdefs :split t (K the :auto job count), and a single evaluation
# built plain and as a batch of one. Fails if SBCL does.
# Usage: tools/bench-build.sh [cache-dir]   (default build/bench-synthdefs)
set -e
cd "$(dirname "$0")/.."
CACHE="${1:-build/bench-synthdefs}"
case "$CACHE" in /*) ;; *) CACHE="$PWD/$CACHE" ;; esac
rm -rf "$CACHE"
mkdir -p "$CACHE"
SBCL="${SBCL:-sbcl}"
OUT="$CACHE.log"
status=0
"$SBCL" --noinform --non-interactive \
  --eval '(asdf:load-asd (merge-pathnames "lisp/nami-engine.asd" (uiop:getcwd)))' \
  --eval '(asdf:load-system :nami-engine)' \
  --eval "(defparameter cl-user::*cache* \"$CACHE/\")" \
  --eval '
(let ((nami:*synthdef-cache-directory* (pathname cl-user::*cache*)))
  (handler-bind ((nami:single-float-literal (function muffle-warning)))
    (nami:defsynth bench-empty ()
      (out 0 0d0))
    (nami:defsynth test-tone ((freq 220) (cutoff 1000) (q 0.707) (amp 0.25))
      (out 0 (list (* amp (lpf (lf-saw freq) cutoff q))
                   (* amp (lpf (lf-saw freq) cutoff q))))))
  (flet ((best (name label &optional (fn (function nami:build-synthdef)))
           (let ((best nil))
             (dotimes (i 5)
               (uiop:delete-directory-tree nami:*synthdef-cache-directory* :validate t :if-does-not-exist :ignore)
               (ensure-directories-exist nami:*synthdef-cache-directory*)
               (let ((start (get-internal-real-time)))
                 (funcall fn name)
                 (let ((ms (round (* 1000 (- (get-internal-real-time) start))
                                  internal-time-units-per-second)))
                   (setf best (if best (min best ms) ms)))))
             (when label (format t "~A: ~D ms~%" label best))
             best)))
    (best (quote bench-empty) "empty")
    (let ((plain (best (quote test-tone) "test-tone"))
          (batched (best (quote test-tone) nil
                         (lambda (name) (nami::%build-batch (list name) :block-size 64)))))
      (format t "single evaluation: plain ~D ms, batched ~D ms~%" plain batched)))
  ;; 20 distinct synthdefs: test-tone scaled by 20 different constants.
  (let ((names (loop for i from 1 to 20
                     for name = (intern (format nil "BENCH-TONE-~D" i) :cl-user)
                     do (eval `(nami:defsynth ,name ((freq 220d0) (cutoff 1000d0) (q 0.707d0) (amp 0.25d0))
                                 (out 0 (list (* ,(* 0.05d0 i) amp (lpf (lf-saw freq) cutoff q))
                                              (* ,(* 0.05d0 i) amp (lpf (lf-saw freq) cutoff q))))))
                     collect name))
        (auto (nami:resolve-compile-jobs (nami:profile-setting :compile-jobs))))
    (flet ((run (jobs label)
             (let ((best nil))
               (dotimes (i 3)
                 (uiop:delete-directory-tree nami:*synthdef-cache-directory* :validate t :if-does-not-exist :ignore)
                 (ensure-directories-exist nami:*synthdef-cache-directory*)
                 (let ((start (get-internal-real-time)))
                   (nami::build-synthdefs-separately names :jobs jobs)
                   (let ((ms (round (* 1000 (- (get-internal-real-time) start))
                                    internal-time-units-per-second)))
                     (setf best (if best (min best ms) ms)))))
               (format t "~A: ~D ms~%" label best))))
      (run 1 "20 synthdefs, 1 job")
      (let ((best nil))
        (dotimes (i 3)
          (uiop:delete-directory-tree nami:*synthdef-cache-directory* :validate t :if-does-not-exist :ignore)
          (ensure-directories-exist nami:*synthdef-cache-directory*)
          (let ((start (get-internal-real-time)))
            (nami::%build-batch names :block-size 64)
            (let ((ms (round (* 1000 (- (get-internal-real-time) start))
                             internal-time-units-per-second)))
              (setf best (if best (min best ms) ms)))))
        (format t "rebuild 20, batched: ~D ms~%" best))
      ;; The 20 split into AUTO batches, built at once (BUILD-SYNTHDEFS :SPLIT T).
      (let ((best nil))
        (dotimes (i 3)
          (uiop:delete-directory-tree nami:*synthdef-cache-directory* :validate t :if-does-not-exist :ignore)
          (ensure-directories-exist nami:*synthdef-cache-directory*)
          (let ((start (get-internal-real-time)))
            (nami:build-synthdefs names :block-size 64 :jobs auto :split t)
            (let ((ms (round (* 1000 (- (get-internal-real-time) start))
                             internal-time-units-per-second)))
              (setf best (if best (min best ms) ms)))))
        (format t "rebuild 20, batched in ~D parallel batches: ~D ms~%" (min auto 20) best))
      (let ((nami::*build-qos* :utility))
        (run auto (format nil "20 synthdefs, ~D jobs~A" auto #+darwin " (utility)" #-darwin "")))
      #+darwin
      (let ((nami::*build-qos* :background))
        (run auto (format nil "20 synthdefs, ~D jobs (background)" auto))))))' \
  --eval '(uiop:quit 0)' > "$OUT" 2>&1 || status=$?
if [ "$status" -ne 0 ]; then
  cat "$OUT" >&2
  rm -rf "$CACHE" "$OUT"
  echo "bench-build: SBCL failed (exit code $status)" >&2
  exit 1
fi
grep -E '^(empty|test-tone|20 synthdefs.*|rebuild 20, batched.*|single evaluation):' "$OUT"
rm -rf "$CACHE" "$OUT"
