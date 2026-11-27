;;;; tests/package.lisp

(defpackage #:cl-api-ledger/tests
  (:use #:cl #:parachute)
  (:local-nicknames (#:ledger #:cl-api-ledger)))

(in-package #:cl-api-ledger/tests)

(define-test cl-api-ledger/tests)

;;; The fixture API exists in two versions that define the same package, so
;;; each is loaded into a fresh package and snapshotted in turn.

(defun load-fixture (file version)
  (let ((package (find-package '#:cl-api-ledger-fixture)))
    (when package (delete-package package)))
  (handler-bind ((warning #'muffle-warning))
    (load (asdf:system-relative-pathname
           "cl-api-ledger" (format nil "tests/fixtures/~A" file))))
  (ledger:snapshot-packages '(#:cl-api-ledger-fixture)
                            :system "fixture" :version version))

(defvar *fixture-ledgers* nil)

(defun fixture-ledgers ()
  "The version 1 and version 2 fixture ledgers, built once."
  (or *fixture-ledgers*
      (setf *fixture-ledgers*
            (list (load-fixture "api-v1.lisp" "1.0.0")
                  (load-fixture "api-v2.lisp" "2.0.0")))))

(defun fixture-changes ()
  (apply #'ledger:diff-ledgers (fixture-ledgers)))

(defun fixture-name (name)
  (concatenate 'string "CL-API-LEDGER-FIXTURE:" name))

(defun entry (ledger name role)
  (find-if (lambda (entry)
             (and (string= (getf entry :name) (fixture-name name))
                  (eq (getf entry :role) role)))
           (getf ledger :entries)))

(defun changes-for (name)
  (remove (fixture-name name) (fixture-changes)
          :key #'ledger:change-subject :test-not #'string=))

(defun has (name kind severity)
  "True when the fixture diff has a change of KIND and SEVERITY for NAME."
  (find-if (lambda (change)
             (and (eq (ledger:change-kind change) kind)
                  (eq (ledger:change-severity change) severity)))
           (changes-for name)))
