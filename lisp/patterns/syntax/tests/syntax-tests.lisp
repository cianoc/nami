;;;; Tests for the nami-syntax readtable.

(defpackage #:nami-syntax/tests
  (:use #:cl #:parachute))

(in-package #:nami-syntax/tests)

(define-test nami-syntax/tests)

(defun rd (string)
  "Read STRING under the nami-syntax readtable, in CL-USER."
  (let ((*readtable* (named-readtables:find-readtable 'nami-syntax:syntax))
        (*package* (find-package "CL-USER")))
    (read-from-string string)))

(defun np (name) (find-symbol name "NAMI-PATTERNS"))

(defun events-of (pattern start end)
  (mapcar #'nami-patterns:event-value (nami-patterns:query pattern start end)))

(define-test brackets
  :parent nami-syntax/tests
  (is equal '(cl:list 1 2 3) (rd "[1 2 3]"))
  (is equal '(cl:list) (rd "[]"))
  (is equal `(cl:list 1 ,(rd "[2 3]")) (rd "[1 [2 3]]")))

(define-test braces
  :parent nami-syntax/tests
  (is equal `(,(np "SEQ") 1 ,(np "SILENCE") 3) (rd "{1 _ 3}"))
  (is equal `(,(np "CAT") 1 2) (rd "#{1 2}"))
  (is equal `(,(np "CAT") 1 ,(np "SILENCE")) (rd "#{1 _}"))
  (is eq (np "SILENCE") (rd "{}"))
  (is eq (np "SILENCE") (rd "#{}"))
  (is equal `(,(np "SEQ") 1 (,(np "SEQ") 2 3)) (rd "{1 {2 3}}")))

(define-test underscore
  :parent nami-syntax/tests
  ;; only a top-level element of braces is replaced
  (is equal `(,(np "SEQ") ,(rd "(f _)") 1) (rd "{(f _) 1}"))
  (is eq (find-symbol "_" "CL-USER") (second (second (rd "{(f _) 1}"))))
  (is equal `(,(np "SEQ") (,(np "SEQ") ,(np "SILENCE") 1) ,(np "SILENCE"))
      (rd "{{_ 1} _}"))
  (is eq (find-symbol "_" "CL-USER") (rd "_"))
  (is equal `(,(np "SEQ") (cl:list ,(find-symbol "_" "CL-USER")))
      (rd "{[_]}")))

(define-test keyword-underscore
  :parent nami-syntax/tests
  ;; a keyword :_ is not silence
  (is equal `(,(np "SEQ") :_ 1) (rd "{:_ 1}"))
  (is eq :_ (second (rd "{:_ 1}")))
  (is equal `(,(np "CAT") :_ ,(np "SILENCE")) (rd "#{:_ _}")))

(define-test symbols-split-at-closers
  :parent nami-syntax/tests
  (is equal `(,(np "SEQ") ,(intern "A" "CL-USER") ,(intern "B" "CL-USER"))
      (rd "{a b}"))
  (is equal `(cl:list ,(intern "X" "CL-USER")) (rd "[x]"))
  (is equal `(,(np "SEQ") ,(intern "A" "CL-USER")) (rd "{a}")))

(define-test hash-brace-argument
  :parent nami-syntax/tests
  (fail (rd "#2{a b}") 'reader-error))

(define-test hash-f
  :parent nami-syntax/tests
  (is equal `(,(np "FIELDS") :freq 440 :amp 0.2) (rd "#f(:freq 440 :amp 0.2)"))
  (is equal `(,(np "FIELDS") :freq 440) (rd "#F(:freq 440)"))
  (is equal `(,(np "FIELDS")) (rd "#f()"))
  ;; values are forms, evaluated as usual
  (is equal `(,(np "FIELDS") :freq (* 2 220) :note ,(intern "X" "CL-USER"))
      (rd "#f(:freq (* 2 220) :note x)"))
  (is eql 440 (nami-patterns:field (eval (rd "#f(:freq (* 2 220))")) :freq))
  ;; brackets inside work as everywhere else
  (is equal `(,(np "FIELDS") :freq (cl:list 110 165)) (rd "#f(:freq [110 165])")))

(define-test hash-f-instrument
  :parent nami-syntax/tests
  (let ((tone (intern "TONE" "CL-USER")))
    (is equal `(,(np "FIELDS") :instrument (quote ,tone) :amp 1/4)
        (rd "#f(:instrument tone :amp 1/4)"))
    (is eq tone (nami-patterns:field (eval (rd "#f(:instrument tone)")) :instrument))
    ;; an explicit quote, a keyword or a form is left as written
    (is equal `(,(np "FIELDS") :instrument (quote ,tone)) (rd "#f(:instrument 'tone)"))
    (is equal `(,(np "FIELDS") :instrument :tone) (rd "#f(:instrument :tone)"))
    (is equal `(,(np "FIELDS") :instrument (,(intern "F" "CL-USER")))
        (rd "#f(:instrument (f))"))
    ;; only the value after :instrument, and only in a key position
    (is equal `(,(np "FIELDS") :freq ,tone) (rd "#f(:freq tone)"))
    (is equal `(,(np "FIELDS") :tag :instrument :x ,tone)
        (rd "#f(:tag :instrument :x tone)"))
    ;; an odd list reads as written; fields signals when it is called
    (is equal `(,(np "FIELDS") :amp 1 :instrument) (rd "#f(:amp 1 :instrument)"))
    (fail (eval (rd "#f(:amp 1 :instrument)")) 'nami-patterns:fields-error)))

(define-test hash-f-errors
  :parent nami-syntax/tests
  (fail (rd "#2f(:a 1)") 'reader-error)
  (fail (rd "#f :a") 'reader-error)
  (fail (rd "#f (:a 1)") 'reader-error)
  (fail (rd "#f(:a . 1)") 'reader-error)
  (fail (rd "#f(:a 1") 'end-of-file))

(define-test read-suppress
  :parent nami-syntax/tests
  ;; A form skipped by #+(or) is read with *READ-SUPPRESS*: nothing signals.
  (is eql 7 (rd "#+(or) {1 _ 2} 7"))
  (is eql 7 (rd "#+(or) #{1 2} 7"))
  (is eql 7 (rd "#+(or) #2{1 2} 7"))
  (is eql 7 (rd "#+(or) [1 {2 #{3}}] 7"))
  (is eql 7 (rd "#+(or) #f(:instrument tone :freq 440) 7"))
  (is eql 7 (rd "#+(or) #2f(:a 1) 7"))
  (is eql 7 (rd "#+(or) #f(:a . 1) 7"))
  ;; Nor when nami-patterns is not loaded (hidden here by a rename).
  (let ((package (find-package "NAMI-PATTERNS")))
    (unwind-protect
         (progn
           (rename-package package "NAMI-PATTERNS-HIDDEN-FOR-A-TEST")
           (is eql 7 (rd "#+(or) {1 _ 2} 7"))
           (is eql 7 (rd "#+(or) #{1 2} 7"))
           (is eql 7 (rd "#+(or) #f(:freq 440) 7"))
           (fail (rd "{1 2}") 'reader-error)
           (fail (rd "#f(:freq 440)") 'reader-error))
      (rename-package package "NAMI-PATTERNS"))))

(define-test evaluation
  :parent nami-syntax/tests
  (let ((p (eval (rd "{60 [64 67]}"))))
    (is = 2 (length (events-of p 0 4)))
    (is equal 60 (first (events-of p 0 4)))
    (true (nami-patterns:tuple-p (second (events-of p 0 4))))
    (is equal '(64 67)
        (nami-patterns:tuple-values (second (events-of p 0 4)))))
  (is = 0 (length (events-of (eval (rd "{}")) 0 4)))
  (is equal '(1 2) (events-of (eval (rd "#{1 2}")) 0 8))
  (is equal '(1 3) (events-of (eval (rd "{1 _ 3}")) 0 4))
  (is equal '(60 64)
      (mapcar (lambda (f) (nami-patterns:field f :note))
              (events-of (eval (rd "{#f(:note 60) #f(:note 64)}")) 0 4))))

(define-test closers
  :parent nami-syntax/tests
  (fail (rd "]") 'reader-error)
  (fail (rd "}") 'reader-error)
  (fail (rd "[1 2") 'end-of-file)
  (fail (rd "{1 2") 'end-of-file)
  (fail (rd "[1 2}") 'reader-error)
  (fail (rd "{1 2]") 'reader-error))

(define-test not-loaded
  :parent nami-syntax/tests
  ;; the package lookup is at read time; hide the package to see the error
  (let ((pkg (find-package "NAMI-PATTERNS")))
    (unwind-protect
         (progn
           (rename-package pkg "NAMI-PATTERNS-HIDDEN")
           (fail (rd "{1 2}") 'reader-error)
           (let ((c (handler-case (rd "{1 2}") (reader-error (c) c))))
             (true (search "nami-patterns" (princ-to-string c)))))
      (rename-package pkg "NAMI-PATTERNS"))))

(define-test standard-readtable-untouched
  :parent nami-syntax/tests
  (let ((*readtable* (copy-readtable nil)) (*package* (find-package "CL-USER")))
    (let ((sym (read-from-string "[1]")))
      (true (symbolp sym))
      (is equal "[1]" (symbol-name sym))
      (is eq sym (find-symbol "[1]" "CL-USER"))))
  (let ((*readtable* (copy-readtable nil)) (*package* (find-package "CL-USER")))
    (is equal "{1}" (symbol-name (read-from-string "{1}"))))
  ;; and the global readtable, which is what everything else uses
  (let ((*package* (find-package "CL-USER")))
    (is equal "[1]" (symbol-name (read-from-string "[1]")))))

(defun file-text (system file)
  (uiop:read-file-string (asdf:system-relative-pathname system file)))

(define-test nothing-depends-on-nami-syntax
  :parent nami-syntax/tests
  (false (search "nami-syntax" (file-text :nami-patterns "nami-patterns.asd")))
  (false (search "nami-syntax" (file-text :nami-patterns "nami-play.asd")))
  (is equal '("named-readtables")
      (asdf:system-depends-on (asdf:find-system :nami-syntax))))

(define-test doc-examples
  :parent nami-syntax/tests
  (is equal '()
      (uiop:symbol-call :nami-patterns/doc-tools :run-doc-examples
                        "nami-syntax" :readtable 'nami-syntax:syntax))
  (is equal '()
      (uiop:symbol-call :nami-patterns/doc-tools :undocumented-exports
                        "NAMI-SYNTAX")))

(define-test modifiers-basic
  :parent nami-syntax/tests
  ;; * (fast)
  (is equal `(,(np "SEQ") (,(np "FAST") 2 :bd) :sn) (rd "{:bd*2 :sn}"))
  (is equal `(,(np "SEQ") (,(np "FAST") 3/2 :bd)) (rd "{:bd*3/2}"))
  ;; / (slow)
  (is equal `(,(np "SEQ") (,(np "SLOW") 2 :a)) (rd "{:a/2}"))
  (is equal `(,(np "SEQ") (,(np "SLOW") 3/2 :a)) (rd "{:a/3/2}"))
  ;; 1/2 stays a rational literal, NOT (slow 2 1)
  (is equal `(,(np "SEQ") 1/2 3/4) (rd "{1/2 3/4}"))
  ;; {1}/2 slows a bare integer
  (is equal `(,(np "SEQ") (,(np "SLOW") 2 (,(np "SEQ") 1))) (rd "{{1}/2}"))
  ;; ? (degrade-by 1/2) and ?p
  (is equal `(,(np "SEQ") (,(np "DEGRADE-BY") 1/2 :hh)) (rd "{:hh?}"))
  (is equal `(,(np "SEQ") (,(np "DEGRADE-BY") 1/4 :hh)) (rd "{:hh?1/4}"))
  ;; !n (repeat)
  (is equal `(,(np "SEQ") :a :a :a :b) (rd "{:a!3 :b}"))
  (is equal `(,(np "CAT") :a :a :b) (rd "#{:a!2 :b}"))
  ;; @w (timecat weight)
  (is equal `(,(np "TIMECAT") 3 :sn 1 :bd) (rd "{:sn@3 :bd}"))
  (is equal `(,(np "TIMECAT") 1 :bd 3/2 :sn) (rd "{:bd :sn@3/2}"))
  ;; _ with modifiers
  (is equal `(,(np "TIMECAT") 3 ,(np "SILENCE") 1 :bd) (rd "{_@3 :bd}"))
  (is equal `(,(np "SEQ") ,(np "SILENCE") ,(np "SILENCE") :bd) (rd "{_!2 :bd}")))

(define-test modifiers-euclid-and-compound
  :parent nami-syntax/tests
  ;; (k n) and (k n r) without whitespace
  (let ((p (eval (rd "{:bd(3 8)}"))))
    (is equal '(:bd :bd :bd) (events-of p 0 4))
    (is equal '(0 3/2 3)
        (mapcar #'nami-patterns:event-whole-start (nami-patterns:query p 0 4))))
  (let ((p (eval (rd "{:bd(3 8 2)}"))))
    (is equal '(1/2 2 3)
        (mapcar #'nami-patterns:event-whole-start (nami-patterns:query p 0 4))))
  ;; With whitespace, (3 8) is a separate element, NOT Euclid!
  (is equal `(,(np "SEQ") :bd (3 8)) (rd "{:bd (3 8)}"))
  ;; Compound forms with modifiers
  (is equal `(,(np "SEQ") (,(np "FAST") 2 (,(np "SEQ") :a :b))) (rd "{{:a :b}*2}"))
  (is equal `(,(np "SEQ") (,(np "DEGRADE-BY") 1/2 (cl:list 60 64))) (rd "{[60 64]?}"))
  (is equal `(,(np "SEQ") (,(np "FAST") 2 (,(np "FIELDS") :freq 440))) (rd "{#f(:freq 440)*2}"))
  ;; Euclid on a sub-pattern
  (let ((p (eval (rd "{{:a :b}(3 8)}"))))
    (is = 3 (length (events-of p 0 4))))
  ;; Numbers and variables with modifiers
  (is equal `(,(np "SEQ") (,(np "FAST") 2 60) (,(np "FAST") 2 ,(intern "KICK" "CL-USER")))
      (rd "{60*2 kick*2}")))

(define-test modifiers-chaining-and-safety
  :parent nami-syntax/tests
  ;; Left-to-right chaining for pattern modifiers, then !n, then @w
  (is equal `(,(np "SEQ") (,(np "DEGRADE-BY") 1/2 (,(np "FAST") 2 :bd)))
      (rd "{:bd*2?}"))
  (is equal `(,(np "SEQ") (,(np "FAST") 2 (,(np "DEGRADE-BY") 1/4 :bd)))
      (rd "{:bd?1/4*2}"))
  (is equal `(,(np "TIMECAT") 3 (,(np "FAST") 2 :bd) 3 (,(np "FAST") 2 :bd) 1 :sn)
      (rd "{:bd*2!2@3 :sn}"))
  ;; Lisp token safety: *foo*, set!, !>, foo/bar stay untouched
  (is equal `(,(np "SEQ") ,(intern "*FOO*" "CL-USER") ,(intern "SET!" "CL-USER") ,(intern "FOO/BAR" "CL-USER"))
      (rd "{*foo* set! foo/bar}"))
  ;; @w inside #{ } signals reader-error
  (fail (rd "#{:a@2 :b}") 'reader-error)
  ;; Invalid modifier arguments signal reader-error
  (fail (rd "{:a*0}") 'reader-error)
  (fail (rd "{:a/0}") 'reader-error)
  (fail (rd "{:a!0}") 'reader-error)
  (fail (rd "{:a@0}") 'reader-error)
  (fail (rd "{:a?2}") 'reader-error)
  (fail (rd "{:a(3)}") 'reader-error)
  (fail (rd "{:a(1 2 3 4)}") 'reader-error)
  (fail (rd "{:a@2@3}") 'reader-error)
  ;; *read-suppress* skips modifiers cleanly without signalling
  (is eql 7 (rd "#+(or) {:bd*2 :sn@3 :hh? :bd(3 8)} 7"))
  (is eql 7 (rd "#+(or) #{:a@2} 7")))

(define-test modifiers-numeric-literals-and-package-symbols
  :parent nami-syntax/tests
  ;; Signed integer, ratio, and float literals are never split at / or .
  (is equal `(,(np "SEQ") (,(np "FAST") 2 1/2)) (rd "{1/2*2}"))
  (is equal `(,(np "SEQ") (,(np "FAST") 2 2/3)) (rd "{2/3*2}"))
  (is equal `(,(np "TIMECAT") 2 3/4 1 :a) (rd "{3/4@2 :a}"))
  (is equal `(,(np "SEQ") (,(np "DEGRADE-BY") 1/2 1/2)) (rd "{1/2?}"))
  (is equal `(,(np "SEQ") (,(np "SLOW") 2 1/2)) (rd "{1/2/2}"))
  (is equal `(,(np "SEQ") (,(np "FAST") 2 1.5)) (rd "{1.5*2}"))
  (is equal `(,(np "SEQ") (,(np "FAST") 2 -1/2)) (rd "{-1/2*2}"))
  (is equal `(,(np "SEQ") (,(np "FAST") 2 -3)) (rd "{-3*2}"))
  ;; Package-qualified symbols read whole before the modifier
  (is equal `(,(np "SEQ") (,(np "SLOW") 2 cl:pi)) (rd "{cl:pi/2}")))

(define-test modifiers-escaped-symbols
  :parent nami-syntax/tests
  ;; Single-escape \ and multiple-escape |...| stay part of the token
  (is equal `(,(np "SEQ") ,(intern "A B" "CL-USER")) (rd "{a\\ b}"))
  (is equal `(,(np "SEQ") (,(np "FAST") 2 ,(intern "A B" "CL-USER"))) (rd "{a\\ b*2}"))
  (is equal `(,(np "SEQ") ,(intern "a b" "CL-USER")) (rd "{|a b|}"))
  (is equal `(,(np "SEQ") (,(np "FAST") 2 ,(intern "a b" "CL-USER"))) (rd "{|a b|*2}"))
  (is equal `(,(np "SEQ") ,(intern "a*2" "CL-USER")) (rd "{|a*2|}"))
  (is equal `(,(np "SEQ") ,(intern "A?" "CL-USER")) (rd "{a\\?}"))
  (is equal `(,(np "SEQ") ,(intern "A*2" "CL-USER")) (rd "{a\\*2}"))
  (is equal `(,(np "SEQ") ,(intern "_" "CL-USER")) (rd "{\\_}"))
  (is equal `(,(np "SEQ") ,(intern "Ab c" "CL-USER")) (rd "{a|b c|}"))
  (fail (rd "{|unterminated}") 'reader-error))
