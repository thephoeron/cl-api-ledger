;;;; tests/diff.lisp

(in-package #:cl-api-ledger/tests)

(define-test diff
  :parent cl-api-ledger/tests)

(define-test unchanged-entries
  :parent diff
  (dolist (name '("PLAIN" "FROB" "*SETTING*" "SMALL-INT" "POINT" "OOPS" "MIXIN"))
    (is equal '() (changes-for name)))
  ;; WIDGET's SIZE slot moved to a superclass and an internal helper method
  ;; went away: neither is visible through the API.
  (is equal '() (changes-for "WIDGET"))
  (is equal '() (changes-for "WIDGET-SIZE"))
  ;; A ledger against itself: only the unreadable constant, whose two
  ;; values cannot be compared, is worth a mention.
  (let ((ledger (first (fixture-ledgers))))
    (is equal '(:constant-unknown)
        (mapcar #'ledger:change-kind (ledger:diff-ledgers ledger ledger)))))

(define-test diff-functions
  :parent diff
  (true (has "GONE" :entry-removed :major))
  (true (has "ADDED" :entry-added :minor))
  (true (has "NEEDS-MORE" :required-added :major))
  (true (has "WITH-THING" :required-added :major))    ; a macro
  (true (has "PLACE" :required-added :major))         ; a setf function
  (is = 1 (length (changes-for "PLACE")))
  (true (has "DOCUMENTED" :documentation-changed :patch))
  (is = 1 (length (changes-for "DOCUMENTED"))))

(define-test diff-kinds
  :parent diff
  ;; An incompatible change of kind is reported once and nothing else is.
  (true (has "BECOMES-MACRO" :kind-changed :major))
  (is = 1 (length (changes-for "BECOMES-MACRO")))
  (true (has "SHAPE" :kind-changed :major))
  (is = 1 (length (changes-for "SHAPE")))
  (true (has "*MODE*" :kind-changed :major))
  ;; Becoming generic only adds extensibility.
  (true (has "BECOMES-GENERIC" :kind-changed :minor)))

(define-test diff-generic-functions
  :parent diff
  (true (has "DISPATCH" :method-removed :major))
  (true (has "DISPATCH" :method-added :minor))
  ;; SUMMARY lost its method on MORPH, but the one on T still applies.
  (true (has "SUMMARY" :method-generalized :unknown))
  (is = 1 (length (changes-for "SUMMARY")))
  (true (has "COMBINED" :method-combination-changed :major))
  (true (has "COMBINED" :argument-precedence-changed :major)))

(define-test diff-constants
  :parent diff
  (true (has "+LIMIT+" :constant-changed :major))
  (true (has "+HANDLE+" :constant-unknown :unknown)))

(define-test diff-classes
  :parent diff
  (true (has "THING" :superclass-removed :major))     ; MIXIN, which is exported
  (true (has "THING" :superclass-added :minor))       ; OTHER-MIXIN
  (false (find-if (lambda (change) (search "HIDDEN-MIXIN" (ledger:change-message change)))
                  (changes-for "THING")))
  (true (has "THING" :initarg-removed :major))
  (true (has "THING" :initarg-added :minor))
  (true (has "THING" :foreign-method-removed :major))
  (true (has "THING" :foreign-method-added :minor))
  (true (has "MORPH" :metaclass-changed :major))
  (true (has "ORDERED" :class-precedence-changed :unknown)))

(define-test diff-default-initargs
  :parent diff
  (true (has "THING" :default-initarg-removed :major))
  (true (has "THING" :default-initarg-changed :major))
  (true (has "THING" :default-initarg-added :major)))

(define-test diff-slots
  :parent diff
  (true (has "THING" :slot-type-widened :minor))
  (true (has "THING" :slot-type-narrowed :major))
  (true (has "THING" :slot-type-changed :unknown))
  (true (has "THING" :slot-allocation-changed :major))
  ;; The private slot HIDDEN changed type too, which is nobody's business.
  (false (find-if (lambda (change) (search "::HIDDEN " (ledger:change-message change)))
                  (changes-for "THING")))
  (true (has "RECORD" :slot-removed :major)))

(define-test unknown-entries
  :parent diff
  (let ((ledger '(:entries ((:name "P:C" :role :type :kind :class :unknown "boom")))))
    (is equal '(:entry-unknown)
        (mapcar #'ledger:change-kind (ledger:diff-ledgers ledger ledger)))))

(define-test custom-rules
  :parent diff
  (let* ((ledger '(:entries ((:name "P:F" :role :callable :kind :function))))
         (ledger:*rules* (list (lambda (old new)
                                 (declare (ignore old new))
                                 (list (ledger:change :patch :custom "Custom.")))))
         (changes (ledger:diff-ledgers ledger ledger)))
    (is equal '(:custom) (mapcar #'ledger:change-kind changes))
    (is string= "P:F" (ledger:change-subject (first changes)))))

(define-test compare-types
  :parent diff
  (is eq :widened (ledger:compare-types "COMMON-LISP:INTEGER" "COMMON-LISP:NUMBER"))
  (is eq :narrowed (ledger:compare-types "COMMON-LISP:NUMBER" "COMMON-LISP:FIXNUM"))
  (is eq :same (ledger:compare-types "(COMMON-LISP:OR COMMON-LISP:INTEGER)"
                                     "COMMON-LISP:INTEGER"))
  (is eq :unknown (ledger:compare-types "COMMON-LISP:STRING" "COMMON-LISP:SYMBOL"))
  (is eq :unknown (ledger:compare-types "NO-SUCH-PACKAGE-XYZ:FOO" "COMMON-LISP:T")))
