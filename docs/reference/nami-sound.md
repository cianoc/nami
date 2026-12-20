# nami-sound

Nami sound: offline audio editing, envelopes, analysis, and mastering.

## Functions

### load-sndfile-library

`nil`

Loads libsndfile lazily and resolves its C symbols, returning the loaded
path or soname string. Respects *LIBSNDFILE-PATH* when non-NIL; otherwise
searches standard platform paths. Signals NATIVE-LIBRARY-NOT-FOUND with a
USE-LIBRARY-PATH restart if libsndfile cannot be loaded.

Examples:

```lisp
(stringp (load-sndfile-library))
=> T
```

### sndfile-supported-formats

`nil`

Returns a list of format keywords supported by the loaded libsndfile build
among :WAV, :BWF, :RF64, :AIFF, :FLAC, :OGG, and :MP3.

Examples:

```lisp
(and (member :wav (sndfile-supported-formats)) t)
=> T
```

### sndfile-version

`nil`

Returns the version string reported by the loaded libsndfile library
(e.g. "libsndfile-1.2.2").

Examples:

```lisp
(and (search "libsndfile" (sndfile-version)) t)
=> T
```

### unload-sndfile-library

`nil`

Unloads libsndfile if currently loaded and clears cached foreign pointers.
Safe to call when not loaded. Returns NIL.

Examples:

```lisp
(progn (unload-sndfile-library) (stringp (load-sndfile-library)))
=> T
```

### use-library-path

`(path &optional condition)`

Invokes the active USE-LIBRARY-PATH restart with PATH (a pathname or
namestring), typically from a handler for NATIVE-LIBRARY-NOT-FOUND.

Examples:

```lisp
(handler-bind ((sound-error (lambda (c) (use-library-path "/opt/lib/libsndfile.dylib" c))))
  (restart-case (error 'sound-error :message "missing")
    (use-library-path (p) p)))
=> "/opt/lib/libsndfile.dylib"
```

### write-wav-file

`(path &optional condition)`

Invokes the active WRITE-WAV-FILE restart with PATH (a pathname or
namestring), used by AUDITION on non-macOS platforms to write a WAV file
instead of playing audio.

Examples:

```lisp
(handler-bind ((sound-error (lambda (c) (write-wav-file "/tmp/out.wav" c))))
  (restart-case (error 'sound-error :message "no player")
    (write-wav-file (p) p)))
=> "/tmp/out.wav"
```

## Generic functions

### clipping-warning-count

`(condition)`

Returns the number of clipped samples reported by CLIPPING-WARNING C.

Examples:

```lisp
(clipping-warning-count (make-condition 'clipping-warning :count 12 :peak 1.5d0))
=> 12
```

### clipping-warning-peak

`(condition)`

Returns the peak absolute sample amplitude reported by CLIPPING-WARNING C.

Examples:

```lisp
(clipping-warning-peak (make-condition 'clipping-warning :count 1 :peak 1.25d0))
=> 1.25d0
```

### invalid-region-spec

`(condition)`

Returns the offending region specification from INVALID-REGION condition C.

Examples:

```lisp
(invalid-region-spec (make-condition 'invalid-region :region-spec :missing))
=> :MISSING
```

### native-library-install-hint

`(condition)`

Returns the platform-specific installation hint string for the missing library in C.

Examples:

```lisp
(native-library-install-hint (make-condition 'native-library-not-found :library-name "x" :install-hint "brew install x"))
=> "brew install x"
```

### native-library-name

`(condition)`

Returns the logical name of the missing native library in C.

Examples:

```lisp
(native-library-name (make-condition 'native-library-not-found :library-name "libsndfile"))
=> "libsndfile"
```

### native-library-searched

`(condition)`

Returns the list of paths or sonames tried when loading the library in C.

Examples:

```lisp
(native-library-searched (make-condition 'native-library-not-found :library-name "x" :searched '("a" "b")))
=> ("a" "b")
```

### sound-error-message

`(condition)`

Returns the error message string from SOUND-ERROR condition C.

Examples:

```lisp
(sound-error-message (make-condition 'sound-error :message "oops"))
=> "oops"
```

### sound-io-path

`(condition)`

Returns the file path associated with SOUND-IO-ERROR condition C, or NIL.

Examples:

```lisp
(sound-io-path (make-condition 'sound-io-error :path "a.wav" :message "failed"))
=> "a.wav"
```

### unsupported-format-name

`(condition)`

Returns the unsupported format designator from UNSUPPORTED-FORMAT condition C.

Examples:

```lisp
(unsupported-format-name (make-condition 'unsupported-format :format-name :wma))
=> :WMA
```

## Variables and symbol macros

### *libsndfile-path*

Explicit path or soname for libsndfile loaded by LOAD-SNDFILE-LIBRARY.
When NIL, standard platform locations are searched (/opt/homebrew/lib and
/usr/local/lib on macOS; libsndfile.so.1 on Linux).

Examples:

```lisp
(let ((*libsndfile-path* "/nonexistent/libsndfile.dylib"))
  (handler-case (load-sndfile-library)
    (native-library-not-found (c) (native-library-name c))))
=> "libsndfile"
```

## Conditions

### clipping-warning

Signalled when samples exceed [-1.0, 1.0] during write or conversion,
so precision loss or clipping is never silent.

Examples:

```lisp
(clipping-warning-count (make-condition 'clipping-warning :count 3 :peak 1.25d0))
=> 3
```

### invalid-region

Signalled when a region, span, or selection is malformed or out of bounds.

Examples:

```lisp
(invalid-region-spec (make-condition 'invalid-region :region-spec '(5 2) :message "start > end"))
=> (5 2)
```

### native-library-not-found

Signalled when a required native shared library (such as libsndfile)
cannot be loaded. Readers: NATIVE-LIBRARY-NAME, NATIVE-LIBRARY-SEARCHED,
and NATIVE-LIBRARY-INSTALL-HINT. Loaders establish a USE-LIBRARY-PATH restart.

Examples:

```lisp
(let ((c (make-condition 'native-library-not-found
                         :library-name "libsndfile"
                         :searched '("/no/such.dylib")
                         :install-hint "Install libsndfile.")))
  (native-library-name c))
=> "libsndfile"
```

### sound-cancelled

Signalled by AWAIT-SOUND when a background SOUND-FUTURE was cancelled
via CANCEL-FUTURE before completion.

Examples:

```lisp
(sound-error-message (make-condition 'sound-cancelled))
=> "Sound operation was cancelled."
```

### sound-error

Base condition for all errors signalled by NAMI-SOUND.
SOUND-ERROR-MESSAGE returns the human-readable description.

Examples:

```lisp
(handler-case (error 'sound-error :message "bad audio")
  (sound-error (c) (sound-error-message c)))
=> "bad audio"
```

### sound-io-error

Signalled when reading or writing an audio file fails.

Examples:

```lisp
(sound-io-path (make-condition 'sound-io-error :path "foo.wav" :message "not found"))
=> "foo.wav"
```

### unsupported-format

Signalled when an audio format or codec is not supported by the
loaded libsndfile build or by the requested operation.

Examples:

```lisp
(unsupported-format-name (make-condition 'unsupported-format :format-name :wma))
=> :WMA
```

---

Generated by lisp/tools/reference.lisp; do not edit.
