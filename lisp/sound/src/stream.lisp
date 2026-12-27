(in-package #:nami-sound)

;;;; Stream processes through the engine harness (APPLY-SYNTH) and offline
;;;; engine render (RENDER-SOUND). Never modifies engine files.

(defun %pad-channel (vec extra-zeros)
  (let* ((n (length vec))
         (out (make-array (+ n extra-zeros) :element-type 'double-float :initial-element 0.0d0)))
    (replace out vec)
    out))

(defun %resolve-harness-library (name block-size simd)
  "Builds NAME as a synthdef (via NAMI:BUILD-SYNTHDEF) or, when NAME is a ugen
(such as LPF or a user DEFUGEN), as a harness wrapper via NAMI:UGEN-TEST-SYNTHDEF.
Returns (values library-pathname hash)."
  (cond
    ((handler-case (progn (engine:synthdef-params name) t) (error () nil))
     (engine:build-synthdef name :block-size block-size :simd simd))
    ((handler-case (and (engine:ugen-metadata name) t) (error () nil))
     (multiple-value-bind (wrapper-name lib-path hash)
         (engine:ugen-test-synthdef name :block-size block-size :simd simd)
       (declare (ignore wrapper-name))
       (values lib-path hash)))
    (t
     (error 'sound-error
            :message (format nil "apply-synth: no synthdef or ugen named ~S is defined." name)))))

(defun apply-synth (sound synthdef &key args (tail 0) region (crossfade *default-crossfade*)
                                     (block-size 64) (simd t))
  "Runs the Nami ugen or synthdef named SYNTHDEF over SOUND (or REGION) offline
through the engine measurement harness (NAMI-ENGINE/MEASURE). Aligns the output
by the synthdef's declared latency (SYNTHDEF-INFO-LATENCY) and extends the
result by TAIL seconds (or NAMI:SAMPLES) for reverb/filter decay.

When SYNTHDEF is a ugen (such as LPF or a user DEFUGEN), it is wrapped with
NAMI:UGEN-TEST-SYNTHDEF. When SYNTHDEF is mono-in/mono-out and SOUND has
multiple channels, each channel is processed independently. Evaluated lazily
as :WHOLE-BUFFER.

Examples (engine):
(nami:defugen sound-doc-gain (in (gain :range (0 4) :default 1)) (* gain in))
(let* ((s (make-sound-from-arrays #(1.0d0 1.0d0 1.0d0 1.0d0) :sample-rate 48000 :format :f64))
       (out (apply-synth s 'sound-doc-gain :args '(:gain 1/4))))
  (aref (aref (sound-samples out) 0) 0))
=> 0.25d0"
  (check-type sound sound)
  (check-type synthdef symbol)
  (if region
      (apply-to-region sound region
                       (lambda (sub)
                         (apply-synth sub synthdef :args args :tail tail
                                                   :block-size block-size :simd simd))
                       :crossfade crossfade)
      (let* ((sr (sound-rate sound))
             (n (sound-frames sound))
             (nch (sound-channels sound))
             (tail-f (time->frames tail sr))
             (out-frames (+ n tail-f)))
        ;; Build & probe metadata up front so output channel count & latency are known
        (multiple-value-bind (lib-path hash)
            (%resolve-harness-library synthdef block-size simd)
          (let ((opened (nami-engine/measure:open-synthdef-library
                         lib-path :sample-rate sr :block-size block-size :hash hash)))
            (multiple-value-bind (num-in num-out latency)
                (unwind-protect
                     (let ((info (find hash (nami-engine/measure:library-defs opened)
                                       :key #'nami-engine/measure:synthdef-info-name
                                       :test #'string=)))
                       (values (nami-engine/measure:synthdef-info-num-in info)
                               (nami-engine/measure:synthdef-info-num-out info)
                               (nami-engine/measure:synthdef-info-latency info)))
                  (nami-engine/measure:close-synthdef-library opened))
              (let* ((per-channel-mono (and (= num-in 1) (= num-out 1) (> nch 1)))
                     (out-ch (if per-channel-mono nch num-out)))
                (unless (or per-channel-mono (= num-in nch) (= num-in 0))
                  (error 'sound-error
                         :message (format nil "apply-synth: synthdef ~S expects ~D input channel~:P, but sound has ~D."
                                          synthdef num-in nch)))
                (make-whole-buffer-sound
                 sound (list :apply-synth synthdef :args args :tail tail-f :latency latency)
                 (list (append (%segment sound 0 n 0
                                         :channel-map (unless (= out-ch nch)
                                                        ;; Any input may reach any output.
                                                        (make-array out-ch :initial-element
                                                                    (loop for c below nch collect c))))
                               (%segment nil 0 tail-f n)))
                 (lambda (parent cancel-check-fn)
                   (%check-cancel cancel-check-fn)
                   (let* ((in-ch (pull-frames parent 0 n :cancel-check-fn cancel-check-fn))
                          (run-frames (+ out-frames latency))
                          (pad (+ tail-f latency))
                          (lib (nami-engine/measure:open-synthdef-library
                                lib-path :sample-rate sr :block-size block-size :hash hash)))
                     (unwind-protect
                          (if per-channel-mono
                              (let ((res (make-array nch)))
                                (dotimes (c nch res)
                                  (%check-cancel cancel-check-fn)
                                  (let* ((padded (list (%pad-channel (aref in-ch c) pad)))
                                         (rendered (first (nami-engine/measure:run-synthdef
                                                           lib :frames run-frames
                                                               :inputs padded
                                                               :args args))))
                                    (setf (aref res c) (subseq rendered latency (+ latency out-frames))))))
                              (let* ((padded (if (= num-in 0)
                                                 nil
                                                 (loop for c below nch
                                                       collect (%pad-channel (aref in-ch c) pad))))
                                     (rendered (nami-engine/measure:run-synthdef
                                                lib :frames run-frames
                                                    :inputs padded
                                                    :args args))
                                     (res (make-array out-ch)))
                                (dotimes (c out-ch res)
                                  (setf (aref res c)
                                        (subseq (nth c rendered) latency (+ latency out-frames))))))
                       (nami-engine/measure:close-synthdef-library lib))))
                 :frames out-frames
                 :channels out-ch))))))))

(defun render-sound (thunk &key (duration 1) (sample-rate 48000) (block-size 64) (format :f32))
  "Renders an offline engine graph by calling THUNK inside NAMI:RENDER-OFFLINE
for DURATION seconds (or NAMI:SAMPLES), loads the rendered audio into an
immutable SOUND, removes the temporary file, and returns the SOUND.

Examples (engine):
(nami:defsynth sound-doc-osc ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((s (render-sound (lambda ()
                         (let ((n (nami:play 'sound-doc-osc :at 0)))
                           (nami:free n :at 1/10)))
                       :duration 1/10 :sample-rate 48000)))
  (list (sound-frames s) (sound-channels s)))
=> (4800 2)"
  (unless (member format '(:f32 :f64))
    (error 'sound-error :message (format nil "Storage format must be :F32 or :F64, got ~S." format)))
  (let* ((tmp (merge-pathnames (format nil "nami-sound-render-~D-~D.wav"
                                       (get-universal-time) (random 1000000))
                               (uiop:temporary-directory)))
         (wav-fmt (if (eq format :f64) :f64 :f32)))
    (unwind-protect
         (progn
           (engine:render-offline thunk tmp
                                  :duration duration
                                  :sample-rate sample-rate
                                  :block-size block-size
                                  :format wav-fmt)
           (let* ((loaded (read-sound tmp :format format))
                  (ch-vec (sound-samples loaded))
                  (ch-list (loop for c below (length ch-vec) collect (aref ch-vec c))))
             (make-sound-from-arrays ch-list
                                     :sample-rate (sound-rate loaded)
                                     :format format
                                     :metadata '(:source :render-offline))))
      (when (probe-file tmp)
        (ignore-errors (delete-file tmp))))))
