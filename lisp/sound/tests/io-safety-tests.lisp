(in-package #:nami-sound/tests)

;;;; Paths, and what happens when a write goes wrong: the original file must stay
;;;; as it was, no temporary file may be left, and the error must name the file.

(defun native (path) (uiop:native-namestring path))

(defmacro with-temp-folder ((var) &body body)
  "Runs BODY with VAR bound to the native path of a new folder, deleted afterwards."
  `(let ((,var (format nil "~Anami-sound-test-~D-~D/" (native (uiop:temporary-directory))
                       (sb-posix:getpid) (incf *temp-path-counter*))))
     (sb-posix:mkdir ,var #o700)
     (unwind-protect (progn ,@body)
       (uiop:delete-directory-tree (uiop:parse-native-namestring ,var) :validate t))))

(defun folder-files (folder)
  (sort (mapcar #'file-namestring (uiop:directory-files (uiop:parse-native-namestring folder))) #'string<))

(defmacro with-replacement ((name function) &body body)
  "Runs BODY with the global function NAME replaced. FUNCTION can call ORIGINAL."
  `(let ((original (fdefinition ',name)))
     (declare (ignorable original))
     (unwind-protect (progn (setf (fdefinition ',name) ,function) ,@body)
       (setf (fdefinition ',name) original))))

(defun noise-sound (n &optional (seed 5))
  "N frames of noise that is written at 16 bits without dither."
  (dither (make-sound-from-arrays (code-samples n (sb-ext:seed-random-state seed) 16)
                                  :sample-rate 48000 :format :f64)
          :method :none :bits 16))

(defun write-failure (sound path &rest options)
  "The SOUND-IO-ERROR signalled by writing SOUND to PATH, or NIL."
  (handler-case (progn (apply #'write-sound sound path options) nil)
    (sound-io-error (c) c)))

(defun file-mode (path) (logand #o777 (sb-posix:stat-mode (sb-posix:stat path))))

(define-test path-strings-tests
  :parent nami-sound/tests
  (let ((home (native (user-homedir-pathname))))
    ;; Resolving only: nothing is written to the home folder.
    (is string= (concatenate 'string home "nami-x/t.wav") (nami-sound::%native-path-string "~/nami-x/t.wav"))
    (is string= (concatenate 'string home "a [1]*?.wav") (nami-sound::%native-path-string "~/a [1]*?.wav"))
    (is string= (concatenate 'string home "nami-x/t.wav")
        (nami-sound::%native-path-string #p"~/nami-x/t.wav"))
    (is string= (concatenate 'string home "nami-none/h.wav")
        (handler-case (progn (read-sound "~/nami-none/h.wav") "")
          (sound-io-error (c) (sound-io-path c)))))
  ;; Only a leading ~/ means the home folder.
  (is string= "/tmp/~/t.wav" (nami-sound::%native-path-string "/tmp/~/t.wav"))
  (let ((here (native (uiop:ensure-directory-pathname *default-pathname-defaults*))))
    (is string= (concatenate 'string here "~t.wav") (nami-sound::%native-path-string "~t.wav"))
    (is string= (concatenate 'string here "a/~/t.wav") (nami-sound::%native-path-string "a/~/t.wav"))))

(define-test aiff-padding-frame-tests
  :parent nami-sound/tests
  ;; An AIFF chunk of odd length gets a padding byte, which libsndfile counts as a
  ;; frame in 8-bit mono. Every other combination must have exactly the right count.
  (with-temp-folder (folder)
    (dolist (channels '(1 2 3))
      (dolist (depth '(:pcm8 :pcm16 :pcm24))
        (dolist (n '(1 7 8 255))
          (let ((path (format nil "~A~A-~A-~A.aiff" folder channels depth n))
                (s (make-sound-from-arrays (loop repeat channels collect (code-samples n (sb-ext:seed-random-state n) 8))
                                           :sample-rate 48000 :format :f64)))
            (is eql nil (write-failure (dither s :method :none :bits 8) path :bit-depth depth))
            (let ((back (read-sound path :format :f64))
                  (padded (and (= channels 1) (eq depth :pcm8) (oddp n))))
              (is = (if padded (1+ n) n) (sound-frames back))
              (when (eq depth :pcm8)
                (is equalp (sound-samples s) (sound-samples back :start (fr 0) :end (fr n)))))))))
    ;; The allowance doesn't hide a lost frame.
    (dolist (n '(7 8))
      (let ((nami-sound::*after-write-temp-hook*
              (lambda (tmp) (sb-posix:truncate tmp (- (sb-posix:stat-size (sb-posix:stat tmp)) 4)))))
        (let ((failure (write-failure (noise-sound n) (concatenate 'string folder "short.aiff") :bit-depth :pcm8)))
          (true (and failure (search (format nil "(4/~D frames)" n) (princ-to-string failure)))
                "Expected 4 of ~D frames in ~A" n failure))))))

(define-test failed-writes-leave-the-original-tests
  :parent nami-sound/tests
  (with-temp-folder (folder)
    (let ((original (noise-sound 4000 1)) (new (noise-sound 6000 2)))
      (flet ((check (extension expected-message &optional hook)
               (let ((path (concatenate 'string folder "file." extension)))
                 (write-sound original path :bit-depth :pcm16)
                 (let* ((nami-sound::*after-write-temp-hook* hook)
                        (failure (write-failure new path :bit-depth :pcm16)))
                   (true failure)
                   ;; The error is about the file asked for, not a temporary name.
                   (is string= path (sound-io-path failure))
                   (true (search expected-message (princ-to-string failure))
                         "Expected ~S in ~A" expected-message failure)
                   (is = 0.0d0 (getf (compare-sounds original (read-sound path :format :f64)) :max-abs-diff))
                   (is equal (list (file-namestring path)) (folder-files folder))
                   (delete-file path))))
             (cut-to (bytes-of)
               (lambda (tmp)
                 (sb-posix:truncate tmp (funcall bytes-of (sb-posix:stat-size (sb-posix:stat tmp)))))))
        ;; A full disk: the file still opens, but frames are missing.
        (check "wav" "(1000/6000 frames)" (cut-to (lambda (size) (- size 10000))))
        (check "aiff" "(1000/6000 frames)" (cut-to (lambda (size) (- size 10000))))
        ;; FLAC keeps the frame count in its header, so only reading the end shows it.
        (check "flac" "truncated" (cut-to (lambda (size) (floor size 2))))
        (check "flac" "truncated" (cut-to (lambda (size) (- size 20))))
        ;; Too short to open at all.
        (check "wav" "verification" (cut-to (constantly 12)))
        ;; Short writes and a failing close.
        (with-replacement (nami-sound::%sf-writef-double
                           (lambda (handle buffer frames) (1- (funcall original handle buffer frames))))
          (let ((failure nil))
            (setf failure (write-failure new (concatenate 'string folder "short.wav") :bit-depth :pcm16))
            (true (and failure (search "Short write" (princ-to-string failure))))))
        (is equal '() (folder-files folder))
        (with-replacement (nami-sound::%sf-close
                           (lambda (handle) (funcall original handle) 2))
          (let ((failure (write-failure new (concatenate 'string folder "close.wav") :bit-depth :pcm16)))
            (true (and failure (search "sf_close" (princ-to-string failure))))))
        (is equal '() (folder-files folder))
        ;; An error in the sound itself, while the file is open.
        (let ((broken (nami-sound::make-local-sound new '(:broken) (nami-sound::identity-map new)
                                                    (lambda (in start end)
                                                      (declare (ignore in start end))
                                                      (error 'sound-error :message "broken")))))
          (fail (write-sound broken (concatenate 'string folder "broken.wav")) sound-error))
        (is equal '() (folder-files folder))))))

(define-test temporary-file-tests
  :parent nami-sound/tests
  (with-temp-folder (folder)
    (let* ((s (noise-sound 100 1)) (other (noise-sound 200 2))
           (real-folder (concatenate 'string folder "real/"))
           (link-folder (concatenate 'string folder "links/"))
           (real (concatenate 'string real-folder "a.wav"))
           (link (concatenate 'string link-folder "a.wav"))
           (seen '()))
      (sb-posix:mkdir real-folder #o700)
      (sb-posix:mkdir link-folder #o700)
      (write-sound s real)
      ;; A relative link is relative to the folder it's in, and the temporary file
      ;; goes beside the real one, so that the rename stays on one disk.
      (sb-posix:symlink "../real/a.wav" link)
      (let ((nami-sound::*after-write-temp-hook* (lambda (tmp) (push tmp seen))))
        (write-sound other link))
      (is string= (native (truename real-folder))
          (native (truename (nami-sound::%native-dirname (first seen)))))
      (is = 200 (sound-frames (read-sound real)))
      (is string= "../real/a.wav" (sb-posix:readlink link))
      (is equal '("a.wav") (folder-files real-folder))
      ;; Two writes at once in one folder have files of their own.
      (let ((b (concatenate 'string real-folder "b.wav")) (c (concatenate 'string real-folder "c.wav")))
        (setf seen '())
        (let ((nami-sound::*after-write-temp-hook*
                (lambda (tmp)
                  (push tmp seen)
                  (unless (rest seen) (write-sound other c)))))
          (write-sound s b))
        (is = 2 (length (remove-duplicates seen :test #'string=)))
        (is = 100 (sound-frames (read-sound b)))
        (is = 200 (sound-frames (read-sound c))))
      ;; A file left by a crashed process with the same number is never reused.
      (let* ((next (1+ nami-sound::*atomic-write-counter*))
             (left (format nil "~A.nami-write-~D-~D.tmp" real-folder (sb-posix:getpid) next)))
        (with-open-file (out (uiop:parse-native-namestring left) :direction :output) (write-string "left" out))
        (write-sound s real)
        (is string= "left" (uiop:read-file-string (uiop:parse-native-namestring left)))
        (is = 100 (sound-frames (read-sound real))))
      ;; New audio for a private file is private from the start, and ends with the
      ;; original's mode.
      (dolist (mode '(#o600 #o640 #o666))
        (let ((during nil))
          (sb-posix:chmod real mode)
          (let ((nami-sound::*after-write-temp-hook* (lambda (tmp) (setf during (file-mode tmp)))))
            (write-sound other real))
          (is = 0 (logandc2 during mode) "Mode ~O during the write is wider than ~O" during mode)
          (is = mode (file-mode real))))
      ;; A new file gets the usual mode.
      (let ((new (concatenate 'string real-folder "new.wav")) (mask (sb-posix:umask 0)))
        (sb-posix:umask mask)
        (write-sound s new)
        (is = (logandc2 #o666 mask) (file-mode new)))
      ;; Links that go round in a circle have no file to write.
      (let ((x (concatenate 'string link-folder "x.wav")) (y (concatenate 'string link-folder "y.wav")))
        (sb-posix:symlink "y.wav" x)
        (sb-posix:symlink "x.wav" y)
        (let ((failure (write-failure s x)))
          (true failure)
          (is string= x (sound-io-path failure)))
        (is string= "y.wav" (sb-posix:readlink x))
        (is string= "x.wav" (sb-posix:readlink y)))
      ;; A folder that can't be written to.
      (sb-posix:chmod link-folder #o500)
      (unwind-protect
           (unless (zerop (sb-posix:getuid))
             (let ((path (concatenate 'string link-folder "no.wav")))
               (is string= path (sound-io-path (write-failure s path)))))
        (sb-posix:chmod link-folder #o700)))))

(defun write-wav-with-cues (path cues)
  "Writes a 16-bit WAV of CUES silent frames with a cue point on each."
  (flet ((u32 (n out) (dotimes (i 4) (write-byte (ldb (byte 8 (* 8 i)) n) out)))
         (u16 (n out) (dotimes (i 2) (write-byte (ldb (byte 8 (* 8 i)) n) out)))
         (tag (s out) (loop for c across s do (write-byte (char-code c) out))))
    (with-open-file (out (uiop:parse-native-namestring path) :direction :output :if-exists :supersede
                                                               :element-type '(unsigned-byte 8))
      (let ((data (* 2 cues)) (cue (+ 4 (* 24 cues))))
        (tag "RIFF" out) (u32 (+ 4 24 8 cue 8 data) out) (tag "WAVE" out)
        (tag "fmt " out) (u32 16 out) (u16 1 out) (u16 1 out) (u32 48000 out) (u32 96000 out) (u16 2 out) (u16 16 out)
        (tag "cue " out) (u32 cue out) (u32 cues out)
        (dotimes (i cues) (u32 (1+ i) out) (u32 i out) (tag "data" out) (u32 0 out) (u32 0 out) (u32 i out))
        (tag "data" out) (u32 data out)
        (dotimes (i data) (write-byte 0 out))))))

(define-test reading-more-than-100-cues-warns-tests
  :parent nami-sound/tests
  (with-temp-folder (folder)
    (let ((path (concatenate 'string folder "cues.wav")))
      (write-wav-with-cues path 130)
      (multiple-value-bind (s warnings) (collecting-warnings (read-sound path))
        (is = 100 (length (sound-marks s)))
        (true (some (lambda (w) (search "130 cue points" w)) warnings)))
      (write-wav-with-cues path 100)
      (multiple-value-bind (s warnings) (collecting-warnings (read-sound path))
        (is = 100 (length (sound-marks s)))
        (is equal '() warnings)))))
