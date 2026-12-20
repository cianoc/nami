(in-package #:nami)

;;;; Server profiles: named bundles of settings (spec, "Server profiles").
;;;;
;;;; A server's profile is chosen at BOOT (:profile, :overrides). With no
;;;; server running, PROFILE-SETTING answers from *DEFAULT-PROFILE* and
;;;; *PROFILE-OVERRIDES*, so offline builds and tests see the same settings.

(defvar *server-profiles*
  '(:live         (:compile-jobs :auto :propagate :auto)
    :installation (:compile-jobs :auto :propagate :explicit))
  "A plist from profile name to that profile's settings (a plist). Every
profile defines every setting: :COMPILE-JOBS (:AUTO or a positive integer,
the parallel Odin builds) and :PROPAGATE (:AUTO rebuilds a redefined ugen's
dependents at once, :EXPLICIT waits for PROPAGATE-UGEN). BOOT's :PROFILE
names one.

Examples:
(getf (getf *server-profiles* :installation) :propagate)
=> :EXPLICIT")

(defvar *default-profile* :live
  "The profile PROFILE-SETTING uses when no server is running, a key of
*SERVER-PROFILES*.

Examples:
(let ((*server* nil) (*default-profile* :installation))
  (profile-setting :propagate))
=> :EXPLICIT")

(defvar *profile-overrides* '()
  "A plist of settings overriding *DEFAULT-PROFILE* when no server is running.

Examples:
(let ((*server* nil) (*profile-overrides* '(:compile-jobs 2)))
  (profile-setting :compile-jobs))
=> 2")

(defvar *profile-setting-types*
  '(:compile-jobs (or (member :auto) (integer 1))
    ;; Redefining a ugen rebuilds its dependents (:auto), or only records
    ;; the ugen until PROPAGATE-UGEN (:explicit); see propagate.lisp.
    :propagate (member :auto :explicit))
  "A plist from setting to the type of its values.")

(defun profile-names ()
  (loop for (name nil) on *server-profiles* by #'cddr collect name))

(defun profile-settings (profile)
  "The settings plist of PROFILE; an error naming the valid profiles if unknown."
  (let ((cell (and (keywordp profile) (member profile *server-profiles*))))
    (unless (and cell (evenp (position profile *server-profiles*)))
      (error "Unknown server profile ~S; valid profiles: ~{~S~^, ~}."
             profile (profile-names)))
    (second cell)))

(defun check-profile-key (profile key)
  "Signals an error naming the valid settings unless PROFILE defines KEY."
  (let ((valid (loop for (k nil) on (profile-settings profile) by #'cddr collect k)))
    (unless (member key valid)
      (error "Unknown profile setting ~S; valid settings: ~{~S~^, ~}." key valid))))

(defun check-profile-overrides (profile overrides)
  "Signals an error unless OVERRIDES is a plist of settings PROFILE defines,
with values of the right type."
  (progn
    (profile-settings profile)
    (unless (and (listp overrides) (evenp (length overrides)))
      (error "Profile overrides must be a plist, got ~S." overrides))
    (loop for (key nil) on overrides by #'cddr
          do (check-profile-key profile key))
    (loop for (key value) on overrides by #'cddr
          for type = (getf *profile-setting-types* key)
          unless (or (null type) (typep value type))
            do (error "Profile setting ~S must be of type ~S, got ~S." key type value))
    overrides))

(defun profile-setting (key &optional (server *server*))
  "The value of setting KEY for SERVER's profile with its overrides, else for
*DEFAULT-PROFILE* with *PROFILE-OVERRIDES*. An unknown KEY is an error naming
the valid settings. With no live server, *PROFILE-OVERRIDES* is checked as
BOOT checks :overrides: an unknown setting, or a value of the wrong type, is
an error naming that setting.

Examples:
(let ((*server* nil) (*default-profile* :live) (*profile-overrides* '()))
  (profile-setting :propagate))
=> :AUTO
Examples (engine):
(boot :driver :null :profile :installation :overrides '(:compile-jobs 1))
(list (profile-setting :propagate) (profile-setting :compile-jobs))
=> (:EXPLICIT 1)
(quit)"
  (let* ((server (and server (server-alive-p server) server))
         (profile (if server (server-profile server) *default-profile*))
         (overrides (if server (server-profile-overrides server) *profile-overrides*))
         (settings (profile-settings profile)))
    (unless server
      (check-profile-overrides profile overrides))
    (check-profile-key profile key)
    (let ((cell (member key overrides)))
      (if (and cell (evenp (position key overrides)))
          (second cell)
          (getf settings key)))))
