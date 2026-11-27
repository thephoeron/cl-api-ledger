;;;; src/change.lisp — one classified difference between two ledgers.

(in-package #:cl-api-ledger)

(defstruct (change (:constructor %make-change (severity kind message)))
  "One API change. SEVERITY is :MAJOR, :MINOR, :PATCH or :UNKNOWN; KIND is a
keyword naming what was detected; SUBJECT is the package-qualified name of
the symbol concerned (filled in by DIFF-LEDGERS); MESSAGE is for people."
  (severity :unknown :type (member :major :minor :patch :unknown))
  (kind nil :type keyword)
  (subject nil :type (or null string))
  (message "" :type string))

(defun change (severity kind control &rest arguments)
  "Make a CHANGE whose message is CONTROL formatted with ARGUMENTS."
  (%make-change severity kind (apply #'format nil control arguments)))
