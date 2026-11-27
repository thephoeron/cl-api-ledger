;;;; tests/fixtures/api-v1.lisp — version 1 of the fixture API.
;;;; Loaded by the tests, not compiled by ASDF. api-v2.lisp replaces the
;;;; whole package with the next version.

(defpackage #:cl-api-ledger-fixture
  (:use #:cl)
  (:export
   ;; unchanged between versions
   #:plain #:frob #:*setting* #:small-int #:widget #:widget-size #:point #:point-x
   #:oops #:oops-code #:place
   ;; changed
   #:gone #:needs-more #:becomes-macro #:becomes-generic #:documented #:with-thing
   #:dispatch #:combined #:*mode* #:+limit+ #:+handle+ #:shape
   #:mixin #:other-mixin #:thing #:thing-size #:morph #:ordered #:record #:payload #:summary))

(in-package #:cl-api-ledger-fixture)

;;; Unchanged

(defun plain (a &optional (b 1) &key c ((:dee d)) &allow-other-keys)
  "A plain function."
  (list a b c d))

(defgeneric frob (x y &key verbose)
  (:documentation "Frob things.")
  (:method-combination progn :most-specific-last))
(defmethod frob progn ((x integer) y &key verbose) (list x y verbose))
(defmethod frob progn ((x (eql :special)) (y string) &key verbose) (list x y verbose))

(defvar *setting* 42 "A setting.")
(deftype small-int () '(integer 0 9))

(defclass base () ((id :initarg :id)))
(defclass widget (base)
  ((size :initarg :size :initarg :width :reader widget-size :type integer)
   (cache :allocation :class)
   (secret :initform nil))
  (:default-initargs :size (+ 1 2))
  (:documentation "A widget."))
(defmethod print-object ((widget widget) stream)
  (print-unreadable-object (widget stream :type t)))
(defmethod helper ((widget widget)) widget) ; internal generic function

(defstruct point x y)
(define-condition oops (error) ((code :initarg :code :reader oops-code)))

(defun place (object) (car object))

;;; Changed in version 2

(defun gone ())
(defun needs-more (a) a)
(defun becomes-macro (x) x)
(defun becomes-generic (x) x)
(defun documented () "Old docs." nil)
(defmacro with-thing ((var &key (size 1)) &body body)
  `(let ((,var ,size)) ,@body))
(defun (setf place) (new object) (setf (car object) new))

(defgeneric dispatch (x))
(defmethod dispatch ((x integer)) x)
(defmethod dispatch ((x string)) x)

(defgeneric combined (x y))
(defmethod combined ((x t) (y t)) nil)

(defvar *mode* :fast)
(defconstant +limit+ 10)
(defconstant +handle+ (make-hash-table))

(defclass shape () ())

(defclass mixin () ())
(defclass other-mixin () ())
(defclass hidden-mixin () ())

(defclass thing (mixin hidden-mixin)
  ((size :initarg :size :reader thing-size :type integer)
   (weight :initarg :weight :type number)
   (label :initarg :label :type string)
   (shared :initarg :shared :allocation :instance)
   (legacy :initarg :legacy)
   (hidden :initform 0 :type integer))
  (:default-initargs :size 1 :weight 2))
(defmethod print-object ((thing thing) stream)
  (print-unreadable-object (thing stream :type t)))

(defclass morph () ())
(defclass ordered (mixin other-mixin) ())
(defclass record () ((payload :initform nil)))

(defgeneric summary (object))
(defmethod summary ((object t)) "something")
(defmethod summary ((object morph)) "a morph")
