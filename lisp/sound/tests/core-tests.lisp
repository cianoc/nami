(in-package #:nami-sound/tests)

(define-test package-conflict-tests
  :parent nami-sound/tests
  ;; Define a package that :use-s cl, nami, nami-patterns, and nami-sound together
  ;; with zero symbol conflicts.
  (let ((pkg-name (gensym "NAMI-COMBINED-USER-")))
    (unwind-protect
         (let ((pkg (make-package pkg-name :use '(:cl :nami :nami-patterns :nami-sound))))
           (true (packagep pkg)))
      (when (find-package pkg-name)
        (delete-package pkg-name))))
  ;; Also verify no nami-sound export clashes with cl, nami, nami-patterns,
  ;; nami-play, or nami-scales.
  (let ((clashes '())
        (other-pkgs (mapcar #'find-package
                            '("COMMON-LISP" "NAMI" "NAMI-PATTERNS"
                              "NAMI-PLAY" "NAMI-SCALES"))))
    (do-external-symbols (sym (find-package "NAMI-SOUND"))
      (let ((name (symbol-name sym)))
        (dolist (other other-pkgs)
          (multiple-value-bind (found status) (find-symbol name other)
            (when (and (eq status :external) (not (eq found sym)))
              (push (list name (package-name other)) clashes))))))
    (is equal '() clashes)))

(define-test condition-tests
  :parent nami-sound/tests
  (let ((e (make-condition 'sound-error :message "bad input")))
    (true (typep e 'error))
    (is string= "bad input" (sound-error-message e))
    (is string= "bad input" (princ-to-string e)))
  (let ((e (make-condition 'native-library-not-found
                           :library-name "libsndfile"
                           :searched '("/a" "/b")
                           :install-hint "brew install libsndfile")))
    (true (typep e 'sound-error))
    (is string= "libsndfile" (native-library-name e))
    (is equal '("/a" "/b") (native-library-searched e))
    (true (search "libsndfile" (princ-to-string e)))
    (true (search "brew install libsndfile" (princ-to-string e))))
  (let ((e (make-condition 'unsupported-format :format-name :wma :message "no codec")))
    (true (typep e 'sound-error))
    (is eq :wma (unsupported-format-name e))
    (true (search "WMA" (princ-to-string e))))
  (let ((e (make-condition 'invalid-region :region-spec '(10 2) :message "inverted")))
    (true (typep e 'sound-error))
    (is equal '(10 2) (invalid-region-spec e)))
  (let ((e (make-condition 'sound-io-error :path "x.wav" :message "denied")))
    (true (typep e 'sound-error))
    (is string= "x.wav" (sound-io-path e)))
  (let ((e (make-condition 'sound-cancelled)))
    (true (typep e 'sound-error))
    (true (search "cancelled" (princ-to-string e))))
  (let ((w (make-condition 'clipping-warning :count 4 :peak 1.5d0)))
    (true (typep w 'warning))
    (is = 4 (clipping-warning-count w))
    (is = 1.5d0 (clipping-warning-peak w))
    (true (search "4 samples" (princ-to-string w)))))

(define-test sndfile-loader-tests
  :parent nami-sound/tests
  ;; Loading libsndfile succeeds in the dev/CI environment
  (let ((loaded (load-sndfile-library)))
    (true (stringp loaded))
    (true (search "libsndfile" (sndfile-version))))
  ;; Supported formats include all core formats required by S1a
  (let ((fmts (sndfile-supported-formats)))
    (dolist (expected '(:wav :bwf :rf64 :aiff :flac :ogg :mp3))
      (true (member expected fmts)
            "Expected libsndfile to support ~S, got ~S" expected fmts)))
  ;; Missing library signals native-library-not-found with use-library-path restart
  (let ((real-path (load-sndfile-library)))
    (unwind-protect
         (let ((*libsndfile-path* "/nonexistent/path/to/libsndfile.invalid"))
           (fail (load-sndfile-library) native-library-not-found)
           ;; Recovering via use-library-path restart loads the real library
           (let ((recovered
                   (handler-bind ((native-library-not-found
                                    (lambda (c)
                                      (use-library-path real-path c))))
                     (load-sndfile-library))))
             (is string= real-path recovered)))
      ;; Restore default loaded state
      (load-sndfile-library))))
