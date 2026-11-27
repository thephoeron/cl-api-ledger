;;;; tests/fixtures/api-v2.lisp — version 2 of the fixture API.

(defpackage #:cl-api-ledger-fixture
  (:use #:cl)
  (:export
   ;; unchanged between versions
   #:plain #:frob #:*setting* #:small-int #:widget #:widget-size #:point #:point-x
   #:oops #:oops-code #:place
   ;; changed
   #:added #:needs-more #:becomes-macro #:becomes-generic #:documented #:with-thing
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

;; The SIZE slot moved up to BASE: the same API, so not a change.
(defclass base ()
  ((id :initarg :id)
   (size :initarg :size :initarg :width :reader widget-size :type integer)))
(defclass widget (base)
  ((cache :allocation :class)
   (secret :initform nil))
  (:default-initargs :size (+ 1 2))
  (:documentation "A widget."))
(defmethod print-object ((widget widget) stream)
  (print-unreadable-object (widget stream :type t)))

(defstruct point x y)
(define-condition oops (error) ((code :initarg :code :reader oops-code)))

(defun place (object) (car object))

;;; Changed from version 1

(defun added ())
(defun needs-more (a b) (list a b))
(defmacro becomes-macro (x) x)
(defgeneric becomes-generic (x))
(defmethod becomes-generic (x) x)
(defun documented () "New docs." nil)
(defmacro with-thing ((var &key (size 1)) extra &body body)
  `(let ((,var (list ,size ,extra))) ,@body))
(defun (setf place) (new object index) (setf (nth index object) new))

(defgeneric dispatch (x))
(defmethod dispatch ((x integer)) x)
(defmethod dispatch ((x (eql :new))) x)

(defgeneric combined (x y)
  (:argument-precedence-order y x)
  (:method-combination progn))
(defmethod combined progn ((x t) (y t)) nil)

(defconstant *mode* :fast)
(defconstant +limit+ 11)
(defconstant +handle+ (make-hash-table))

(defstruct shape)

(defclass mixin () ())
(defclass other-mixin () ())

(defclass thing (other-mixin)
  ((size :initarg :size :initarg :extent :reader thing-size :type number)
   (weight :initarg :weight :type integer)
   (label :initarg :label :type symbol)
   (shared :initarg :shared :allocation :class)
   (hidden :initform "" :type string))
  (:default-initargs :weight 3 :extent 4))
(defmethod describe-object ((thing thing) stream)
  (format stream "A thing."))

(defclass morph () () (:metaclass closer-mop:funcallable-standard-class))
(defclass ordered (other-mixin mixin) ())
(defclass record () ())

(defgeneric summary (object))
(defmethod summary ((object t)) "something")
