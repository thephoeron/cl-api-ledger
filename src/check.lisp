;;;; src/check.lisp — does a release declare a big enough version bump?

(in-package #:cl-api-ledger)

(defun bump-rank (bump)
  (ecase bump ((nil :none) 0) (:patch 1) (:minor 2) (:major 3)))

(defun required-bump (changes)
  "The largest severity among CHANGES: :MAJOR, :MINOR, :PATCH, or NIL when
nothing was classified. Second value: true when any change is :UNKNOWN."
  (let ((required nil) (unknown nil))
    (dolist (change changes (values required unknown))
      (let ((severity (change-severity change)))
        (cond ((eq severity :unknown) (setf unknown t))
              ((> (bump-rank severity) (bump-rank required))
               (setf required severity)))))))

(defun changes-of (severity changes)
  (remove severity changes :key #'change-severity :test-not #'eq))

(defun report (changes &optional (stream *standard-output*))
  "Print CHANGES grouped by severity, most severe first."
  (dolist (severity '(:major :minor :patch :unknown) (values))
    (let ((group (changes-of severity changes)))
      (when group
        (format stream "~&~@(~A~) (~D):~%" severity (length group))
        (dolist (change group)
          (format stream "  ~A: ~A~%"
                  (or (change-subject change) "?") (change-message change)))))))

(define-condition insufficient-version-bump (error)
  ((changes :initarg :changes :reader bump-changes)
   (required :initarg :required :reader bump-required)
   (declared :initarg :declared :reader bump-declared)
   (old-version :initarg :old-version :reader bump-old-version)
   (new-version :initarg :new-version :reader bump-new-version))
  (:report (lambda (condition stream)
             (if (eq (bump-declared condition) :none)
                 (format stream "Version stayed at ~A, but the API changes need a ~(~A~) bump.~%"
                         (bump-new-version condition) (bump-required condition))
                 (format stream "Version ~A -> ~A is a ~(~A~) bump, but the API changes need a ~(~A~) bump.~%"
                         (bump-old-version condition) (bump-new-version condition)
                         (bump-declared condition) (bump-required condition)))
             (report (changes-of (bump-required condition) (bump-changes condition))
                     stream)))
  (:documentation "The declared version bump is smaller than the API changes require."))

(defun report-unknown (condition stream)
  (format stream "~D API change~:P could not be classified:~%"
          (length (unknown-changes condition)))
  (report (unknown-changes condition) stream))

(define-condition unknown-api-changes (warning)
  ((changes :initarg :changes :reader unknown-changes))
  (:report report-unknown)
  (:documentation "Some changes are :UNKNOWN and need a person to judge them."))

(define-condition unknown-api-changes-error (error)
  ((changes :initarg :changes :reader unknown-changes))
  (:report report-unknown)
  (:documentation "Signalled in place of the warning when UNKNOWN is :ERROR."))

(defun check-ledgers (old new &key (unknown :warn) (zero-major :cargo))
  "Diff ledgers OLD and NEW, and compare the bump their changes require with
the bump from OLD's version to NEW's. Signals INSUFFICIENT-VERSION-BUMP when
the declared bump is too small.

UNKNOWN says what to do about :UNKNOWN changes: :WARN (the default) signals
the warning UNKNOWN-API-CHANGES, :ERROR signals UNKNOWN-API-CHANGES-ERROR,
and :IGNORE does nothing. ZERO-MAJOR is as for DECLARED-BUMP.

Returns the changes, the required bump and the declared bump."
  (check-type unknown (member :warn :error :ignore))
  (let* ((changes (diff-ledgers old new))
         (required (required-bump changes))
         (declared (declared-bump (getf old :version) (getf new :version)
                                  :zero-major zero-major))
         (unknowns (changes-of :unknown changes)))
    (when unknowns
      (ecase unknown
        (:warn (warn 'unknown-api-changes :changes unknowns))
        (:error (error 'unknown-api-changes-error :changes unknowns))
        (:ignore nil)))
    (when (< (bump-rank declared) (bump-rank required))
      (error 'insufficient-version-bump
             :changes changes :required required :declared declared
             :old-version (getf old :version) :new-version (getf new :version)))
    (values changes required declared)))

(defun check (system &key baseline packages (unknown :warn) (zero-major :cargo))
  "Snapshot the ASDF system SYSTEM and check it against BASELINE: a ledger,
or the pathname of one written by WRITE-LEDGER. PACKAGES defaults to the
packages the baseline describes. See CHECK-LEDGERS for the other arguments
and the return values."
  (let* ((old (if (listp baseline) baseline (read-ledger baseline)))
         (new (snapshot system :packages (or packages (getf old :packages)))))
    (check-ledgers old new :unknown unknown :zero-major zero-major)))
