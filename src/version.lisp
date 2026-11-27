;;;; src/version.lisp — what kind of bump a version change declares.
;;;;
;;;; Versions are read and ordered by CL-SEMVER, and must be strictly valid
;;;; under Semantic Versioning 2.0.0.

(in-package #:cl-api-ledger)

(define-condition invalid-version (error)
  ((version :initarg :version :reader invalid-version-version))
  (:report (lambda (condition stream)
             (format stream "~S is not a Semantic Versioning 2.0.0 version. ~
                             It must be MAJOR.MINOR.PATCH, such as \"1.4.0\", with no ~
                             leading zeros; a pre-release (-rc.1) or build (+abc) ~
                             suffix may follow."
                     (invalid-version-version condition)))))

(define-condition version-decreased (error)
  ((old :initarg :old :reader version-decreased-old)
   (new :initarg :new :reader version-decreased-new))
  (:report (lambda (condition stream)
             (format stream "Version went down from ~A to ~A."
                     (version-decreased-old condition)
                     (version-decreased-new condition)))))

(defun parse-version (string)
  "STRING as a CL-SEMVER version object. Signals INVALID-VERSION unless
STRING is a full SemVer version: CL-SEMVER alone would accept \"1.2\"."
  (or (and (stringp string)
           (let ((core (subseq string 0 (position-if (lambda (character)
                                                       (find character "-+"))
                                                     string))))
             (= 2 (count #\. core)))
           (cl-semver:version-string-valid-p string)
           (ignore-errors (cl-semver:read-version-from-string string)))
      (error 'invalid-version :version string)))

(defun pre-release-p (version)
  (let ((pre-release (cl-semver:version-pre-release version)))
    (and pre-release (not (equal pre-release "")))))

(defun declared-bump (old-version new-version &key (zero-major :cargo))
  "The bump that going from OLD-VERSION to NEW-VERSION (strings) declares:
:MAJOR, :MINOR, :PATCH or :NONE. A second value explains special cases.

Precedence is SemVer's: build metadata is ignored and a pre-release sorts
before its normal version. A lower NEW-VERSION signals VERSION-DECREASED.

A pre-release carries no compatibility promise (SemVer item 9), so when
either version is one the result is :MAJOR with second value :PRE-RELEASE.

ZERO-MAJOR chooses the treatment of 0.y.z. With :CARGO, the default, a
change of y counts as :MAJOR and a change of z as :MINOR, and in 0.0.z every
change counts as :MAJOR. With :SEMVER anything may change in 0.y.z (SemVer
item 4), so every increase counts as :MAJOR."
  (check-type zero-major (member :cargo :semver))
  (let ((old (parse-version old-version))
        (new (parse-version new-version)))
    (cond ((cl-semver:version= old new) :none)
          ((cl-semver:version> old new)
           (error 'version-decreased :old old-version :new new-version))
          ((or (pre-release-p old) (pre-release-p new))
           (values :major :pre-release))
          ((/= (cl-semver:version-major old) (cl-semver:version-major new)) :major)
          ((plusp (cl-semver:version-major old))
           (if (/= (cl-semver:version-minor old) (cl-semver:version-minor new))
               :minor
               :patch))
          ((eq zero-major :semver) (values :major :initial-development))
          ((/= (cl-semver:version-minor old) (cl-semver:version-minor new)) :major)
          ((plusp (cl-semver:version-minor old)) :minor)
          (t :major))))
