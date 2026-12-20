(in-package #:nami-play/tests)

;;; Live :cue handler registry and once-per-window dispatch tests.

(define-test cue-handler-registry
  :parent nami-play/tests
  (let ((action :test-cue-registry-action)
        (fn1 (lambda (cue tl beats pass) (declare (ignore cue tl beats pass)) :one))
        (fn2 (lambda (cue tl beats pass) (declare (ignore cue tl beats pass)) :two)))
    (unwind-protect
         (progn
           (is eq nil (cue-handler action))
           (is eq nil (unregister-cue-handler action))
           (is eq fn1 (register-cue-handler action fn1))
           (is eq fn1 (cue-handler action))
           ;; Re-registering replaces the handler.
           (is eq fn2 (register-cue-handler action fn2))
           (is eq fn2 (cue-handler action))
           ;; Unregistering returns T when removed, NIL when already absent.
           (is eq t (unregister-cue-handler action))
           (is eq nil (cue-handler action))
           (is eq nil (unregister-cue-handler action))
           ;; Non-function handlers signal PLAY-ERROR.
           (fail (register-cue-handler action 'not-a-function) 'play-error)
           (fail (register-cue-handler action :keyword) 'play-error)
           (fail (register-cue-handler action 42) 'play-error)
           (fail (register-cue-handler action nil) 'play-error))
      (unregister-cue-handler action))))

(define-test cue-fires-once-per-window-multiple-players
  :parent nami-play/tests
  (let* ((backend (make-recording-backend))
         (tl (nami-patterns:make-timeline :tempo 120 :name :shared-tl))
         (action :test-once-per-window)
         (fired '()))
    (nami-patterns:timeline-set tl :cue 2 (nami-patterns:make-cue :mark action :data :ok))
    (unwind-protect
         (progn
           (register-cue-handler action
                                 (lambda (cue timeline beats pass)
                                   (push (list (nami-patterns:cue-name cue)
                                               (nami-patterns:cue-data cue)
                                               timeline beats pass)
                                         fired)))
           (with-scheduler (s backend :lookahead 1/5)
             ;; Three players sharing the same timeline.
             (play-pattern 'p1 (nami-patterns:fast 4 (tone 100)) :timeline tl)
             (play-pattern 'p2 (nami-patterns:fast 4 (tone 200)) :timeline tl)
             (play-pattern 'p3 (nami-patterns:fast 4 (tone 300)) :timeline tl)
             ;; Step through [0, 3) beats (1.5 s at 120 bpm).
             (loop for now from 0 to 3/2 by 1/10
                   do (step-at s backend now))
             ;; Fired exactly ONCE, not 3 times!
             (is = 1 (length fired))
             (is equal (list :mark :ok tl 2 0) (first fired))))
      (unregister-cue-handler action))))

(define-test cue-across-loop-passes-and-computed
  :parent nami-play/tests
  (let* ((backend (make-recording-backend))
         (tl (nami-patterns:make-timeline :tempo 120 :name :loop-cue-tl))
         (action :test-loop-cue)
         (fired '()))
    (nami-patterns:set-loop tl 0 4)
    (nami-patterns:timeline-set tl :cue 1 (nami-patterns:make-cue :fixed action :data :hi))
    (nami-patterns:timeline-set tl :cue 3
                                (lambda (snap beat pass)
                                  (declare (ignore snap beat))
                                  (nami-patterns:make-cue :dyn action :data pass))
                                :kind :computed)
    (unwind-protect
         (progn
           (register-cue-handler action
                                 (lambda (cue timeline beats pass)
                                   (declare (ignore timeline))
                                   (push (list (nami-patterns:cue-name cue)
                                               (nami-patterns:cue-data cue)
                                               beats pass)
                                         fired)))
           (with-scheduler (s backend :lookahead 1/5)
             (play-pattern 'p (nami-patterns:fast 4 (tone 100)) :timeline tl)
             ;; 12 beats at 120 bpm = 6 seconds.
             (loop for now from 0 to 6 by 1/10
                   do (step-at s backend now))
             (is equal '((:fixed :hi 1 0)
                         (:dyn 0 3 0)
                         (:fixed :hi 5 1)
                         (:dyn 1 7 1)
                         (:fixed :hi 9 2)
                         (:dyn 2 11 2))
                 (nreverse fired))))
      (unregister-cue-handler action))))

(define-test cue-starts-player-at-exact-cue-beat
  :parent nami-play/tests
  ;; 60 bpm (1 beat = 1 s), lookahead = 1 s -> origin = 1 s, beat B is at 1 + B s.
  ;; Stepping at now = 2 renders [0, 3); stepping at now = 4 renders [3, 5) without stalling.
  ;; Cue at beat 4 inside window [3, 5) starts 'entered (cyclic) and 'phrase-in (phrase) at :at beats!
  (let* ((backend (make-recording-backend))
         (tl (nami-patterns:make-timeline :tempo 60 :name :enter-tl))
         (action :test-cue-enter)
         (results '()))
    (nami-patterns:timeline-set tl :cue 4 (nami-patterns:make-cue :drop action))
    (unwind-protect
         (progn
           (register-cue-handler
            action
            (lambda (cue timeline beats pass)
              (declare (ignore cue pass))
              (push (multiple-value-list
                     (play-pattern 'entered (nami-patterns:fast 4 (tone 200))
                                   :timeline timeline :at beats))
                    results)
              (push (multiple-value-list
                     (play-pattern 'phrase-in
                                   (nami-patterns:phrase
                                    (nami-patterns:fast 2 (nami-patterns:seq (tone 300) (tone 301)))
                                    2)
                                   :timeline timeline :at beats))
                    results)))
           (with-scheduler (s backend :lookahead 1)
             (play-pattern 'base (nami-patterns:fast 4 (tone 100)) :timeline tl)
             ;; Step cleanly through [0, 3) (now = 0, 1, 2, 3 -> horizon = 3 beats)
             (loop for now from 0 to 3 do (step-at s backend now))
             (is equal '() (onsets-for-freq backend 200))
             ;; Step 2: now = 5 -> to = 6 s = beat 5 -> window [3, 5), cue fires at beat 4!
             (step-at s backend 5)
             ;; Both players scheduled at exact beat 4.
             (is equal '((:scheduled 4) (:scheduled 4)) (nreverse results))
             ;; 'entered's first onset MUST be at beat 4 -> 1 + 4 = 5 s
             ;; (NOT beat 3 = 4 s window start, NOT beat 5 = 6 s window end!).
             (is equal '(5) (onsets-for-freq backend 200))
             ;; 'phrase-in's first note (300) is at beat 4 -> 5 s!
             (is equal '(5) (onsets-for-freq backend 300))
             (is equal '() (onsets-for-freq backend 301))
             ;; Step 3: now = 6 -> window [5, 6), 'entered plays beat 5 (6 s) and 'phrase-in plays 301 at beat 5 (6 s).
             (step-at s backend 6)
             (is equal '(5 6) (onsets-for-freq backend 200))
             (is equal '(6) (onsets-for-freq backend 301))))
      (unregister-cue-handler action))))

(define-test cue-stops-player-at-exact-cue-beat
  :parent nami-play/tests
  ;; 60 bpm, lookahead = 1 s -> origin = 1 s, beat B at 1 + B s.
  ;; Window [3, 5) has a cue at beat 4 that stops 'old.
  ;; 'old plays beat 3 (4 s) and does NOT play beat 4 (5 s).
  (let* ((backend (make-recording-backend))
         (tl (nami-patterns:make-timeline :tempo 60 :name :stop-tl))
         (action :test-cue-stop))
    (nami-patterns:timeline-set tl :cue 4 (nami-patterns:make-cue :cut action))
    (unwind-protect
         (progn
           (register-cue-handler action
                                 (lambda (cue timeline beats pass)
                                   (declare (ignore cue timeline beats pass))
                                   (stop-pattern 'old)))
           (with-scheduler (s backend :lookahead 1)
             (play-pattern 'old (nami-patterns:fast 4 (tone 100)) :timeline tl)
             ;; Step cleanly through [0, 3) -> beats 0, 1, 2 at 1, 2, 3 s
             (loop for now from 0 to 3 do (step-at s backend now))
             (is equal '(1 2 3) (onsets-for-freq backend 100))
             ;; Window [3, 5) -> beat 3 (4 s) plays, cue at beat 4 stops 'old, beat 4 (5 s) does NOT play!
             (step-at s backend 5)
             (is equal '(1 2 3 4) (onsets-for-freq backend 100))
             ;; Next window [5, 6) -> still stopped.
             (step-at s backend 6)
             (is equal '(1 2 3 4) (onsets-for-freq backend 100))))
      (unregister-cue-handler action))))

(define-test cue-at-validation
  :parent nami-play/tests
  (let ((backend (make-recording-backend))
        (tl (nami-patterns:make-timeline :tempo 120)))
    (with-scheduler (s backend :lookahead 1/5)
      ;; Float :at -> TIME-NOT-RATIONAL
      (fail (play-pattern 'a (tone 1) :timeline tl :at 2.0) 'nami-patterns:time-not-rational)
      ;; Negative rational -> PLAY-ERROR
      (fail (play-pattern 'a (tone 1) :timeline tl :at -1) 'play-error)
      ;; Non-rational, non-bar-pos -> PLAY-ERROR
      (fail (play-pattern 'a (tone 1) :timeline tl :at :bar) 'play-error)
      ;; bar-pos without :timeline -> PLAY-ERROR
      (fail (play-pattern 'a (tone 1) :at (nami-patterns:bar 2)) 'play-error)
      ;; :at + explicit :quant -> PLAY-ERROR
      (fail (play-pattern 'a (tone 1) :timeline tl :at 4 :quant :bar) 'play-error)
      (fail (play-pattern 'a (tone 1) :timeline tl :at 4 :quant nil) 'play-error)
      ;; Valid bar-pos with :timeline resolves to beat 4.
      (is equal '(:scheduled 4)
          (multiple-value-list (play-pattern 'b (tone 1) :timeline tl :at (nami-patterns:bar 2))))
      ;; Valid rational :at.
      (is equal '(:scheduled 5/2)
          (multiple-value-list (play-pattern 'c (tone 1) :timeline tl :at 5/2))))))

(define-test cue-skipped-on-stall
  :parent nami-play/tests
  ;; 120 bpm (2 beats/s), lookahead 1/5 -> origin 1/5 s, beat B at 1/5 + B/2 s.
  ;; Cue 1 at beat 4 (2.2 s), Cue 2 at beat 10 (5.2 s).
  ;; Jump straight from now = 0 to now = 51/10 (stall skips [0, 49/5), resumes [49/5, 51/5)).
  ;; Cue 1 MUST NOT fire; Cue 2 MUST fire!
  (let* ((backend (make-recording-backend))
         (tl (nami-patterns:make-timeline :tempo 120 :name :stall-cue-tl))
         (action :test-stall-cue)
         (fired '()))
    (nami-patterns:timeline-set tl :cue 4 (nami-patterns:make-cue :missed action))
    (nami-patterns:timeline-set tl :cue 10 (nami-patterns:make-cue :hit action))
    (unwind-protect
         (progn
           (register-cue-handler action
                                 (lambda (cue timeline beats pass)
                                   (declare (ignore timeline pass))
                                   (push (cons (nami-patterns:cue-name cue) beats) fired)))
           (with-scheduler (s backend :lookahead 1/5)
             (play-pattern 'p (nami-patterns:fast 4 (tone 100)) :timeline tl)
             (step-at s backend 0)
             (step-at s backend 51/10)
             (is equal '((:hit . 10)) fired)))
      (unregister-cue-handler action))))

(define-test cue-error-containment-and-logging
  :parent nami-play/tests
  (let* ((backend (make-recording-backend))
         (tl (nami-patterns:make-timeline :tempo 120 :name :err-cue-tl))
         (bad-action :test-cue-boom)
         (ok-action :test-cue-ok)
         (unreg-action :test-cue-unregistered)
         (ok-fired '()))
    ;; Beat 0: invalid non-cue value on :cue lane
    ;; Beat 1: unregistered action
    ;; Beat 2: handler that signals simple-error
    ;; Beat 3: healthy cue that MUST still fire!
    ;; Loop [0, 4) so errors repeat across 2 passes and rate-limiting counts them.
    (nami-patterns:set-loop tl 0 4)
    (nami-patterns:timeline-set tl :cue 0 :not-a-cue)
    (nami-patterns:timeline-set tl :cue 1 (nami-patterns:make-cue :missing unreg-action))
    (nami-patterns:timeline-set tl :cue 2 (nami-patterns:make-cue :boom bad-action))
    (nami-patterns:timeline-set tl :cue 3 (nami-patterns:make-cue :good ok-action))
    (unwind-protect
         (progn
           (register-cue-handler bad-action
                                 (lambda (cue tl beats pass)
                                   (declare (ignore cue tl beats pass))
                                   (error "cue exploded")))
           (register-cue-handler ok-action
                                 (lambda (cue tl beats pass)
                                   (declare (ignore tl))
                                   (push (list (nami-patterns:cue-name cue) beats pass) ok-fired)))
           (with-scheduler (s backend :lookahead 1/5)
             (play-pattern 'p (nami-patterns:fast 4 (tone 100)) :timeline tl)
             ;; Run 2 full passes (8 beats = 4 s).
             (loop for now from 0 to 4 by 1/10
                   do (step-at s backend now))
             ;; Notes were NOT stopped by cue errors (8 beats -> 8 notes).
             (is = 8 (length (recording-notes backend)))
             ;; Healthy cue fired on both passes.
             (is equal '((:good 3 0) (:good 7 1)) (nreverse ok-fired))
             ;; Check rate-limited log counts (each occurred twice: pass 0 and pass 1).
             (let ((counts (log-counts (nami-play::scheduler-log s))))
               (is = 2 (cdr (assoc '(:cue :invalid-value :err-cue-tl) counts :test #'equal)))
               (is = 2 (cdr (assoc (list :cue :unregistered unreg-action) counts :test #'equal)))
               (is = 2 (cdr (assoc (list :cue :boom bad-action 'simple-error) counts :test #'equal))))))
      (unregister-cue-handler bad-action)
      (unregister-cue-handler ok-action))))

(define-test cue-never-fires-offline
  :parent nami-play/tests
  (let* ((tl (nami-patterns:make-timeline :tempo 120))
         (action :test-offline-never)
         (called nil))
    (nami-patterns:timeline-set tl :cue 0 (nami-patterns:make-cue :a action))
    (nami-patterns:timeline-set tl :cue 2 (nami-patterns:make-cue :b action))
    (unwind-protect
         (progn
           (register-cue-handler action
                                 (lambda (cue tl beats pass)
                                   (declare (ignore cue tl beats pass))
                                   (setf called t)))
           (let ((backend (render-offline-recording (nami-patterns:fast 4 (tone 440)) 4 :timeline tl)))
             (is = 4 (length (recording-notes backend)))
             (is eq nil called)))
      (unregister-cue-handler action))))

(define-test cue-derived-timeline
  :parent nami-play/tests
  (let* ((backend (make-recording-backend))
         (parent (nami-patterns:make-timeline :tempo 120 :name :parent-cue-tl))
         (child (nami-patterns:derive-timeline parent :ratio 3/2 :name :child-cue-tl))
         (action :test-derived-cue)
         (fired '()))
    ;; Parent cue at beat 2 fires once on PARENT in parent's beats, even when
    ;; only a player on CHILD is running.
    (nami-patterns:timeline-set parent :cue 2 (nami-patterns:make-cue :hit action))
    (unwind-protect
         (progn
           (register-cue-handler action
                                 (lambda (cue timeline beats pass)
                                   (push (list (nami-patterns:cue-name cue) timeline beats pass) fired)))
           (with-scheduler (s backend :lookahead 1/5)
             (play-pattern 'c (nami-patterns:fast 4 (tone 200)) :timeline child)
             ;; Step to 2 s (parent reaches 4 beats, passing beat 2).
             (loop for now from 0 to 2 by 1/10
                   do (step-at s backend now))
             (is equal (list (list :hit parent 2 0)) fired)))
      (unregister-cue-handler action))))

(define-test cue-ownership-parent-and-derived-child
  :parent nami-play/tests
  ;; 1. Players on BOTH parent P and derived ratio-2 child C, cue ONLY on P at beat 4:
  ;;    P's cue MUST fire ONCE on P at beat 4 (never twice, never on C).
  (let* ((backend (make-recording-backend))
         (parent (nami-patterns:make-timeline :tempo 120 :name :own-parent-both))
         (child (nami-patterns:derive-timeline parent :ratio 2 :name :own-child-both))
         (action :test-cue-ownership-both)
         (fired '()))
    (nami-patterns:timeline-set parent :cue 4 (nami-patterns:make-cue :p-cue action))
    (unwind-protect
         (progn
           (register-cue-handler action
                                 (lambda (cue timeline beats pass)
                                   (push (list (nami-patterns:cue-name cue) timeline beats pass) fired)))
           (with-scheduler (s backend :lookahead 1/5)
             (play-pattern 'p (nami-patterns:fast 4 (tone 100)) :timeline parent)
             (play-pattern 'c (nami-patterns:fast 4 (tone 200)) :timeline child)
             (loop for now from 0 to 3 by 1/10
                   do (step-at s backend now))
             (is = 1 (length fired))
             (is eq parent (second (first fired)))
             (is equal (list :p-cue parent 4 0) (first fired))))
      (unregister-cue-handler action)))
  ;; 2. Players on BOTH parent P and derived ratio-2 child C, cue on P at beat 4
  ;;    AND local cue on C at beat 10:
  ;;    P's cue fires ONCE on P at beat 4; C's local cue fires ONCE on C at beat 10.
  (let* ((backend (make-recording-backend))
         (parent (nami-patterns:make-timeline :tempo 120 :name :own-parent))
         (child (nami-patterns:derive-timeline parent :ratio 2 :name :own-child))
         (action :test-cue-ownership)
         (fired '()))
    (nami-patterns:timeline-set parent :cue 4 (nami-patterns:make-cue :p-cue action))
    (nami-patterns:timeline-set child :cue 10 (nami-patterns:make-cue :c-cue action))
    (unwind-protect
         (progn
           (register-cue-handler action
                                 (lambda (cue timeline beats pass)
                                   (push (list (nami-patterns:cue-name cue) timeline beats pass) fired)))
           (with-scheduler (s backend :lookahead 1/5)
             (play-pattern 'p (nami-patterns:fast 4 (tone 100)) :timeline parent)
             (play-pattern 'c (nami-patterns:fast 4 (tone 200)) :timeline child)
             ;; Step to 3 s: parent reaches 6 beats (passes 4 at 2 s),
             ;; child reaches 12 beats (passes 8 at 2 s and 10 at 5/2 s).
             (loop for now from 0 to 3 by 1/10
                   do (step-at s backend now))
             ;; P's cue at beat 4 = 2 s; C's cue at beat 10 = 5/2 s.
             (is equal (list (list :p-cue parent 4 0)
                             (list :c-cue child 10 0))
                 (nreverse fired))))
      (unregister-cue-handler action)))
  ;; 3. Parent P has NO players of its own; player runs ONLY on derived ratio-2 child C:
  ;;    P's cue at beat 4 still fires ONCE on P at beat 4 (never on C).
  (let* ((backend (make-recording-backend))
         (parent (nami-patterns:make-timeline :tempo 120 :name :own-parent-idle))
         (child (nami-patterns:derive-timeline parent :ratio 2 :name :own-child-only))
         (action :test-cue-ownership-idle-parent)
         (fired '()))
    (nami-patterns:timeline-set parent :cue 4 (nami-patterns:make-cue :p-cue action))
    (unwind-protect
         (progn
           (register-cue-handler action
                                 (lambda (cue timeline beats pass)
                                   (push (list (nami-patterns:cue-name cue) timeline beats pass) fired)))
           (with-scheduler (s backend :lookahead 1/5)
             (play-pattern 'c (nami-patterns:fast 4 (tone 200)) :timeline child)
             (loop for now from 0 to 3 by 1/10
                   do (step-at s backend now))
             (is = 1 (length fired))
             (is eq parent (second (first fired)))
             (is equal (list :p-cue parent 4 0) (first fired))))
      (unregister-cue-handler action))))

(define-test cue-starts-player-on-idle-timeline
  :parent nami-play/tests
  ;; 1. Cue on active tl1 (60 bpm) at beat 2 (= 3 s with lookahead 1 s) starts a
  ;;    34-note phrase on an IDLE derived ratio-2 child tl2 (120 bpm, 8-beat bar)
  ;;    using :at (convert-position tl1 tl2 beats) = beat 4.
  ;;    Cue lands strictly inside window [3/2, 5/2) (time [5/2, 7/2) s).
  ;;    All 34 notes MUST arrive, first note on time at 3 s, 0 late, 0 dropped!
  (let* ((backend (make-recording-backend))
         (tl1 (nami-patterns:make-timeline :tempo 60 :name :idle-src-tl))
         (tl2 (nami-patterns:derive-timeline tl1 :ratio 2 :name :idle-dst-tl))
         (action :test-cue-idle-tl)
         (sched-res nil))
    (nami-patterns:timeline-set tl1 :cue 2 (nami-patterns:make-cue :enter-tl2 action))
    (unwind-protect
         (progn
           (register-cue-handler
            action
            (lambda (cue timeline beats pass)
              (declare (ignore cue pass))
              (setf sched-res
                    (multiple-value-list
                     (play-pattern 'b
                                   (nami-patterns:phrase (nami-patterns:fast 8 (tone 200)) 34)
                                   :timeline tl2
                                   :at (nami-patterns:convert-position timeline tl2 beats))))))
           (with-scheduler (s backend :lookahead 1)
             (play-pattern 'a (nami-patterns:fast 4 (tone 100)) :timeline tl1)
             (step-at s backend 0)   ; to = 1 s: tl1 [0, 0)
             (step-at s backend 1)   ; to = 2 s: tl1 [0, 1)
             (step-at s backend 3/2) ; to = 5/2 s: tl1 [1, 3/2)
             ;; Window [3/2, 5/2) on tl1 (time [5/2, 7/2) s): cue at beat 2 = 3 s!
             (step-at s backend 5/2)
             (is equal '(:scheduled 4) sched-res)
             ;; Step through the rest of the 34-beat phrase on tl2 (34 beats at 120 bpm = 17 s -> ends at 20 s).
             (loop for now from 3 to 21 by 1/2
                   do (step-at s backend now))
             (let ((b-onsets (onsets-for-freq backend 200)))
               (is = 34 (length b-onsets))
               (is = 3 (first b-onsets))
               (is equal (loop for k from 0 below 34 collect (+ 3 (/ k 2))) b-onsets)
               (is equal '(0 0 0) (subseq (multiple-value-list (late-count)) 0 3)))))
      (unregister-cue-handler action)))
  ;; 2. Same scenario with an independent (non-derived) idle timeline tl2 at 120 bpm.
  (let* ((backend (make-recording-backend))
         (tl1 (nami-patterns:make-timeline :tempo 60 :name :idle-indep-src))
         (tl2 (nami-patterns:make-timeline :tempo 120 :name :idle-indep-dst))
         (action :test-cue-idle-indep-tl)
         (sched-res nil))
    (nami-patterns:timeline-set tl1 :cue 2 (nami-patterns:make-cue :enter-indep action))
    (unwind-protect
         (progn
           (register-cue-handler
            action
            (lambda (cue timeline beats pass)
              (declare (ignore cue timeline beats pass))
              (setf sched-res
                    (multiple-value-list
                     (play-pattern 'b
                                   (nami-patterns:phrase (nami-patterns:fast 4 (tone 200)) 34)
                                   :timeline tl2
                                   :at 4)))))
           (with-scheduler (s backend :lookahead 1)
             (play-pattern 'a (nami-patterns:fast 4 (tone 100)) :timeline tl1)
             (step-at s backend 0)
             (step-at s backend 1)
             (step-at s backend 3/2)
             (step-at s backend 5/2)
             (is equal '(:scheduled 4) sched-res)
             (loop for now from 3 to 21 by 1/2
                   do (step-at s backend now))
             (let ((b-onsets (onsets-for-freq backend 200)))
               (is = 34 (length b-onsets))
               (is = 3 (first b-onsets))
               (is equal (loop for k from 0 below 34 collect (+ 3 (/ k 2))) b-onsets)
               (is equal '(0 0 0) (subseq (multiple-value-list (late-count)) 0 3)))))
      (unregister-cue-handler action))))

(define-test cue-stop-all-then-play-preserves-reanchored-clock
  :parent nami-play/tests
  ;; Start tl at 120 bpm, lookahead = 1 s (origin = 1 s).
  ;; Step now = 0, 1 -> horizon = 2 beats at 2 s.
  ;; Edit :tempo at beat 0 to 60 bpm -> re-anchors tl origin to 0 s
  ;; (so beat 2 -> 2 s, beat 3 -> 3 s, beat 4 -> 4 s, beat 5 -> 5 s).
  ;; Cue at beat 4 calls (stop-all-patterns) then (play-pattern 'fresh ... :timeline tl :at beats).
  ;; 'fresh MUST start at beat 4 = 4 s (re-anchored), NOT 5 s!
  (let* ((backend (make-recording-backend))
         (tl (nami-patterns:make-timeline :tempo 120 :name :reanchor-cue-tl))
         (action :test-stop-all-cue)
         (sched-res nil))
    (nami-patterns:timeline-set tl :cue 4 (nami-patterns:make-cue :switch action))
    (unwind-protect
         (progn
           (register-cue-handler
            action
            (lambda (cue timeline beats pass)
              (declare (ignore cue pass))
              (stop-all-patterns)
              (setf sched-res
                    (multiple-value-list
                     (play-pattern 'fresh (nami-patterns:fast 4 (tone 200))
                                   :timeline timeline :at beats)))))
           (with-scheduler (s backend :lookahead 1)
             (play-pattern 'old (nami-patterns:fast 4 (tone 100)) :timeline tl)
             (step-at s backend 0)
             (step-at s backend 1)
             ;; Re-anchor tl at beat 2 (2 s) by editing tempo at beat 0 to 60 bpm.
             (nami-patterns:timeline-set tl :tempo 0 60)
             (step-at s backend 2) ; window [2, 3) -> beat 2 at 2 s
             (step-at s backend 4) ; window [3, 5) -> beat 3 at 3 s, cue at beat 4 (4 s)
             (is equal '(:scheduled 4) sched-res)
             ;; 'old played beats 0, 1 (1, 3/2 s), beat 2 (2 s), beat 3 (3 s) — stopped at beat 4.
             (is equal '(1 3/2 2 3) (onsets-for-freq backend 100))
             ;; 'fresh started at exact re-anchored beat 4 = 4 s!
             (is equal '(4) (onsets-for-freq backend 200))
             ;; Next step [5, 6) -> beat 5 at 5 s.
             (step-at s backend 5)
             (is equal '(4 5) (onsets-for-freq backend 200))))
      (unregister-cue-handler action))))

(define-test cue-starts-player-on-other-timeline-and-default-transport
  :parent nami-play/tests
  ;; tl1 at 60 bpm (1 beat/s), tl2 at 120 bpm (2 beats/s), default at 120 bpm (2 beats/s).
  ;; Lookahead = 1 s -> origin = 1 s.
  ;; Cue on tl1 at beat 2 (= 3 s, where tl2 and default are at beat 4)
  ;; starts 'on-tl2 on tl2 (:quant nil) and 'on-def on default (:quant nil).
  ;; Both MUST start at beat 4 (3 s), NOT clamped to window end beat 6 (4 s)!
  (let* ((backend (make-recording-backend))
         (tl1 (nami-patterns:make-timeline :tempo 60 :name :cross-tl1))
         (tl2 (nami-patterns:make-timeline :tempo 120 :name :cross-tl2))
         (action :test-cross-tl-cue)
         (res-tl2 nil)
         (res-def nil))
    (nami-patterns:timeline-set tl1 :cue 2 (nami-patterns:make-cue :launch action))
    (unwind-protect
         (progn
           (register-cue-handler
            action
            (lambda (cue timeline beats pass)
              (declare (ignore cue timeline beats pass))
              (setf res-tl2 (multiple-value-list
                             (play-pattern 'on-tl2 (nami-patterns:fast 4 (tone 200))
                                           :timeline tl2 :quant nil)))
              (setf res-def (multiple-value-list
                             (play-pattern 'on-def (nami-patterns:fast 4 (tone 300))
                                           :quant nil)))))
           (with-scheduler (s backend :lookahead 1)
             (play-pattern 'p1 (nami-patterns:fast 4 (tone 100)) :timeline tl1)
             (play-pattern 'p2 (nami-patterns:fast 4 (tone 150)) :timeline tl2)
             (step-at s backend 0)
             (step-at s backend 1) ; to = 2 s: tl1 [0, 1), tl2 [0, 2)
             (step-at s backend 3) ; to = 4 s: tl1 [1, 3), tl2 [2, 6), def [2, 6); cue at 3 s (beat 4 on tl2/def)
             (is equal '(:scheduled 4) res-tl2)
             (is equal '(:scheduled 4) res-def)
             ;; Beats 4 and 5 at 3 s and 7/2 s!
             (is equal '(3 7/2) (onsets-for-freq backend 200))
             (is equal '(3 7/2) (onsets-for-freq backend 300))))
      (unregister-cue-handler action))))

(define-test cue-computed-query-error-contained
  :parent nami-play/tests
  (let* ((backend (make-recording-backend))
         (tl (nami-patterns:make-timeline :tempo 120 :name :comp-err-tl)))
    (nami-patterns:timeline-set tl :cue 1
                                (lambda (snap beat pass)
                                  (declare (ignore snap beat pass))
                                  (error "computed cue boom"))
                                :kind :computed)
    (with-scheduler (s backend :lookahead 1/5)
      (play-pattern 'p (nami-patterns:fast 4 (tone 100)) :timeline tl)
      (loop for now from 0 to 2 by 1/10
            do (step-at s backend now))
      ;; Notes still played (4 beats = 4 notes).
      (is = 4 (length (recording-notes backend)))
      ;; Query error logged under (:cue :query :comp-err-tl simple-error).
      (is = 1 (cdr (assoc '(:cue :query :comp-err-tl simple-error)
                          (log-counts (nami-play::scheduler-log s))
                          :test #'equal))))))

(define-test cue-multi-timeline-and-default-transport
  :parent nami-play/tests
  ;; Two timelines with cues in the same step + a default-transport player.
  ;; Lookahead = 1 s (origin = 1 s).
  ;; tl1 (60 bpm): cue at beat 2 (= 3 s).
  ;; tl2 (120 bpm): cue at beat 3 (= 5/2 s).
  ;; Default transport (120 bpm): player 'def plays 1 note per beat.
  (let* ((backend (make-recording-backend))
         (tl1 (nami-patterns:make-timeline :tempo 60 :name :multi-tl1))
         (tl2 (nami-patterns:make-timeline :tempo 120 :name :multi-tl2))
         (action :test-multi-cue)
         (fired '()))
    (nami-patterns:timeline-set tl1 :cue 2 (nami-patterns:make-cue :c1 action))
    (nami-patterns:timeline-set tl2 :cue 3 (nami-patterns:make-cue :c2 action))
    (unwind-protect
         (progn
           (register-cue-handler action
                                 (lambda (cue timeline beats pass)
                                   (declare (ignore timeline pass))
                                   (push (cons (nami-patterns:cue-name cue) beats) fired)))
           (with-scheduler (s backend :lookahead 1)
             (play-pattern 'p1 (nami-patterns:fast 4 (tone 100)) :timeline tl1)
             (play-pattern 'p2 (nami-patterns:fast 4 (tone 200)) :timeline tl2)
             (play-pattern 'def (nami-patterns:fast 4 (tone 300)))
             (step-at s backend 0)
             (step-at s backend 1) ; to = 2 s: def [0, 2) -> 1, 3/2 s
             (step-at s backend 3) ; to = 4 s: def [2, 6) -> 2, 5/2, 3, 7/2 s; cues at 5/2 s (c2) then 3 s (c1)
             ;; Cues fired in chronological order.
             (is equal '((:c2 . 3) (:c1 . 2)) (nreverse fired))
             ;; Default transport player has exact beats 0..5 with no duplicates or drops.
             (is equal '(1 3/2 2 5/2 3 7/2) (onsets-for-freq backend 300))))
      (unregister-cue-handler action))))
