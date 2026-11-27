;;;; tests/check.lisp

(in-package #:cl-api-ledger/tests)

(defun fixture-check (old-version new-version &rest options)
  "Check the fixture ledgers as if they carried these versions."
  (destructuring-bind (old new) (mapcar #'copy-list (fixture-ledgers))
    (setf (getf old :version) old-version
          (getf new :version) new-version)
    (apply #'ledger:check-ledgers old new options)))

(define-test check
  :parent cl-api-ledger/tests)

(define-test required-bump
  :parent check
  (flet ((changes (&rest severities)
           (mapcar (lambda (severity) (ledger:change severity :test "")) severities)))
    (is eq nil (ledger:required-bump '()))
    (is eq :minor (ledger:required-bump (changes :patch :minor)))
    (is eq :major (ledger:required-bump (changes :minor :major :patch)))
    (is equal '(:patch t)
        (multiple-value-list (ledger:required-bump (changes :unknown :patch))))))

(define-test check-ledgers
  :parent check
  ;; The fixture changes need a major bump.
  (fail (fixture-check "1.0.0" "1.1.0" :unknown :ignore) 'ledger:insufficient-version-bump)
  (fail (fixture-check "0.1.0" "0.1.1" :unknown :ignore) 'ledger:insufficient-version-bump)
  (is equal '(:major :major)
      (rest (multiple-value-list (fixture-check "1.0.0" "2.0.0" :unknown :ignore))))
  (is eq :major (nth-value 2 (fixture-check "0.1.0" "0.2.0" :unknown :ignore)))
  ;; Read literally, SemVer lets 0.y.z change anything.
  (finish (fixture-check "0.1.0" "0.1.1" :unknown :ignore :zero-major :semver))
  ;; A pre-release promises no compatibility.
  (finish (fixture-check "1.0.0" "1.0.1-rc.1" :unknown :ignore))
  ;; Versions must be strict SemVer.
  (fail (fixture-check "1.0" "2.0.0" :unknown :ignore) 'ledger:invalid-version))

(define-test unknown-changes
  :parent check
  ;; A warning by default.
  (let ((warned nil))
    (handler-bind ((ledger:unknown-api-changes
                     (lambda (warning)
                       (setf warned (length (ledger:unknown-changes warning)))
                       (muffle-warning warning))))
      (fixture-check "1.0.0" "2.0.0"))
    (true (and warned (plusp warned))))
  (fail (fixture-check "1.0.0" "2.0.0" :unknown :error) 'ledger:unknown-api-changes-error))

(define-test messages-and-report
  :parent check
  (flet ((failure-text (old-version new-version)
           (handler-case (progn (fixture-check old-version new-version :unknown :ignore) "")
             (ledger:insufficient-version-bump (condition) (princ-to-string condition)))))
    (let ((text (failure-text "1.0.0" "1.0.1")))
      (true (search "Version 1.0.0 -> 1.0.1 is a patch bump, but the API changes need a major bump."
                    text))
      (true (search "CL-API-LEDGER-FIXTURE:GONE: Function removed." text))
      ;; Only the changes that force the bump are listed.
      (false (search "Minor (" text)))
    (true (search "Version stayed at 1.0.0, but the API changes need a major bump."
                  (failure-text "1.0.0" "1.0.0"))))
  (let ((text (with-output-to-string (stream) (ledger:report (fixture-changes) stream))))
    (true (< (search "Major (" text) (search "Minor (" text)
             (search "Patch (" text) (search "Unknown (" text)))))

;;; CHECK through ASDF, with two versions of a small system on disk.

(defun use-demo-version (n)
  "Make ASDF find version N of the LEDGER-DEMO fixture system, not yet loaded."
  (asdf:clear-system "ledger-demo")
  (let ((package (find-package '#:ledger-demo)))
    (when package (delete-package package)))
  (setf asdf:*central-registry*
        (cons (asdf:system-relative-pathname
               "cl-api-ledger" (format nil "tests/systems/v~D/" n))
              (remove-if (lambda (entry)
                           (and (typep entry '(or string pathname))
                                (search "tests/systems/" (namestring entry))))
                         asdf:*central-registry*))))

(define-test check-asdf-system
  :parent check
  (let ((registry asdf:*central-registry*)
        (path (uiop:with-temporary-file (:pathname p :keep t) p)))
    (unwind-protect
         ;; ASDF warns about loading a system while testing another; that
         ;; is exactly what this test has to do.
         (handler-bind ((warning #'muffle-warning))
           (use-demo-version 1)
           (let ((baseline (ledger:snapshot "ledger-demo" :output path)))
             (is equal '("LEDGER-DEMO") (getf baseline :packages))
             (is string= "1.0.0" (getf baseline :version)))
           ;; Unchanged code against its own baseline: nothing to report.
           (is equal '(() nil :none)
               (multiple-value-list (ledger:check "ledger-demo" :baseline path)))
           ;; Version 2 removes FAREWELL but only goes from 1.0.0 to 1.1.0.
           (use-demo-version 2)
           (let ((failure (handler-case
                              (progn (ledger:check "ledger-demo" :baseline path) nil)
                            (ledger:insufficient-version-bump (condition) condition))))
             (true failure)
             (when failure
               (is eq :major (ledger:bump-required failure))
               (is eq :minor (ledger:bump-declared failure))
               (is equal '("LEDGER-DEMO:FAREWELL" "LEDGER-DEMO:GREET")
                   (mapcar #'ledger:change-subject (ledger:bump-changes failure)))
               (is equal '(:entry-removed :keys-added)
                   (mapcar #'ledger:change-kind (ledger:bump-changes failure))))))
      (asdf:clear-system "ledger-demo")
      (let ((package (find-package '#:ledger-demo)))
        (when package (delete-package package)))
      (setf asdf:*central-registry* registry)
      (delete-file path))))
