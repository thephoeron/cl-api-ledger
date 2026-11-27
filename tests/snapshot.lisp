;;;; tests/snapshot.lisp

(in-package #:cl-api-ledger/tests)

(defun v1 () (first (fixture-ledgers)))

(defun slot-named (class-entry name)
  (find (concatenate 'string "CL-API-LEDGER-FIXTURE::" name) (getf class-entry :slots)
        :key (lambda (slot) (getf slot :name)) :test #'string=))

(define-test snapshot
  :parent cl-api-ledger/tests)

(define-test header
  :parent snapshot
  (is eql 1 (getf (v1) :format))
  (is equal '("CL-API-LEDGER-FIXTURE") (getf (v1) :packages))
  (is string= "1.0.0" (getf (v1) :version))
  (true (stringp (getf (v1) :lisp))))

(define-test functions-and-macros
  :parent snapshot
  (let ((plain (entry (v1) "PLAIN" :callable))
        (macro (entry (v1) "WITH-THING" :callable))
        (setter (entry (v1) "PLACE" :setf)))
    (is eq :function (getf plain :kind))
    (is equal '(:required ("A") :optional ("B") :rest nil :key t
                :keys ("C" "DEE") :allow-other-keys t)
        (getf plain :signature))
    (is string= "A plain function." (getf plain :documentation))
    (is eq :macro (getf macro :kind))
    (is equal '(:required ("(destructured)") :optional () :rest t :key nil
                :keys () :allow-other-keys nil)
        (getf macro :signature))
    (true (entry (v1) "PLACE" :callable))
    (is equal '("NEW" "OBJECT") (getf (getf setter :signature) :required))))

(define-test generic-functions
  :parent snapshot
  (let ((frob (entry (v1) "FROB" :callable)))
    (is eq :generic-function (getf frob :kind))
    (is string= "COMMON-LISP:PROGN (:MOST-SPECIFIC-LAST)" (getf frob :method-combination))
    (is equal '("X" "Y") (getf frob :argument-precedence))
    (is equal '((("COMMON-LISP:PROGN") ("(EQL :SPECIAL)" "COMMON-LISP:STRING") nil)
                (("COMMON-LISP:PROGN") ("COMMON-LISP:INTEGER" "COMMON-LISP:T") nil))
        (getf frob :methods)))
  ;; Slot accessor methods say which slot they access.
  (is equal '((() ("CL-API-LEDGER-FIXTURE:WIDGET") "reader of CL-API-LEDGER-FIXTURE::SIZE"))
      (getf (entry (v1) "WIDGET-SIZE" :callable) :methods)))

(define-test variables
  :parent snapshot
  (is string= "A setting." (getf (entry (v1) "*SETTING*" :variable) :documentation))
  (is eq :variable (getf (entry (v1) "*SETTING*" :variable) :kind))
  (is string= "10" (getf (entry (v1) "+LIMIT+" :variable) :value))
  ;; A hash table has no readable printed form.
  (is eq :unreadable (getf (entry (v1) "+HANDLE+" :variable) :value)))

(define-test classes
  :parent snapshot
  (let ((widget (entry (v1) "WIDGET" :type)))
    (is eq :class (getf widget :kind))
    (is string= "COMMON-LISP:STANDARD-CLASS" (getf widget :metaclass))
    (is string= "CL-API-LEDGER-FIXTURE::BASE" (first (getf widget :precedence)))
    (true (find "COMMON-LISP:STANDARD-OBJECT" (getf widget :precedence) :test #'string=))
    (is equal '("KEYWORD:ID" "KEYWORD:SIZE" "KEYWORD:WIDTH") (getf widget :initargs))
    (is equal '(("KEYWORD:SIZE" "(COMMON-LISP:+ 1 2)")) (getf widget :default-initargs))
    ;; Effective slots: SIZE is direct, ID is inherited from BASE.
    (is equal '("KEYWORD:SIZE" "KEYWORD:WIDTH") (getf (slot-named widget "SIZE") :initargs))
    (is string= "COMMON-LISP:INTEGER" (getf (slot-named widget "SIZE") :type))
    (true (getf (slot-named widget "SIZE") :public))
    (true (getf (slot-named widget "ID") :public))
    (is string= ":CLASS" (getf (slot-named widget "CACHE") :allocation))
    ;; No initarg, no exported accessor, no exported name: not public.
    (false (getf (slot-named widget "CACHE") :public))
    (false (getf (slot-named widget "SECRET") :public))
    ;; PRINT-OBJECT is recorded; the method on the internal HELPER is not.
    (is equal '("COMMON-LISP:PRINT-OBJECT (CL-API-LEDGER-FIXTURE:WIDGET COMMON-LISP:T)")
        (getf widget :foreign-methods))))

(define-test structures-conditions-types
  :parent snapshot
  (is eq :structure (getf (entry (v1) "POINT" :type) :kind))
  (true (entry (v1) "POINT-X" :callable))
  (is eq :condition (getf (entry (v1) "OOPS" :type) :kind))
  (is equal '("KEYWORD:CODE") (getf (entry (v1) "OOPS" :type) :initargs))
  (true (find "COMMON-LISP:ERROR" (getf (entry (v1) "OOPS" :type) :precedence)
              :test #'string=))
  (is eq :type (getf (entry (v1) "SMALL-INT" :type) :kind)))

(define-test nothing-unknown
  :parent snapshot
  (false (find-if (lambda (entry) (getf entry :unknown)) (getf (v1) :entries))))

(define-test round-trip
  :parent snapshot
  (let ((path (uiop:with-temporary-file (:pathname p :keep t) p)))
    (unwind-protect
         (progn
           (ledger:write-ledger (v1) path)
           (is equal (v1) (ledger:read-ledger path))
           ;; Plain strings only, no implementation-specific print syntax.
           (false (search "#A(" (uiop:read-file-string path)))
           (false (search "#<" (uiop:read-file-string path))))
      (delete-file path))))
