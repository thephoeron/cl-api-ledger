(defpackage #:ledger-demo (:use #:cl) (:export #:greet))
(in-package #:ledger-demo)
(defun greet (name &key (greeting "Hello")) (format nil "~A, ~A" greeting name))
