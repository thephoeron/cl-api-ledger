(defpackage #:ledger-demo (:use #:cl) (:export #:greet #:farewell))
(in-package #:ledger-demo)
(defun greet (name) (format nil "Hello, ~A" name))
(defun farewell (name) (format nil "Bye, ~A" name))
