;;;; tests/lambda-list.lisp

(in-package #:cl-api-ledger/tests)

(defun kinds (old new)
  "Sorted (severity kind) pairs from comparing lambda lists OLD and NEW."
  (sort (mapcar (lambda (change)
                  (list (ledger:change-severity change) (ledger:change-kind change)))
                (ledger:compare-lambda-lists old new))
        #'string< :key #'second))

(define-test lambda-list
  :parent cl-api-ledger/tests)

(define-test parse
  :parent lambda-list
  (is equal '(:required ("A" "B") :optional ("C" "D") :rest t :key t
              :keys ("E" "EFF" "G") :allow-other-keys t)
      (ledger:parse-lambda-list
       '(a (b integer) &optional c (d 1 d-p) &rest r
         &key e ((:eff f) 2) (g nil) &allow-other-keys &aux (z 3))))
  (is equal '(:required () :optional () :rest nil :key nil :keys () :allow-other-keys nil)
      (ledger:parse-lambda-list '()))
  (is eq :unknown (ledger:parse-lambda-list :unknown)))

(define-test parse-macro
  :parent lambda-list
  (is equal '(:required ("(destructured)" "C") :optional ("D") :rest t :key nil
              :keys () :allow-other-keys nil)
      (ledger:parse-lambda-list
       '(&whole w (a b) c &optional d &body body &environment e) :macro t))
  (is equal '(:required ("A") :optional () :rest t :key nil :keys () :allow-other-keys nil)
      (ledger:parse-lambda-list '(a . more) :macro t)))

(define-test same-calls
  :parent lambda-list
  (is equal '() (kinds '(a &optional b &key c) '(a &optional b &key c)))
  ;; Renaming variables, but not keywords, changes nothing for callers.
  (is equal '() (kinds '(a &optional b &key c) '(x &optional y &key ((:c z)))))
  ;; &REST next to &KEY does not change which calls are accepted.
  (is equal '() (kinds '(a &rest r &key c) '(a &key c)))
  (is equal '() (kinds '(a &rest r) '(a &optional b &rest r))))

(define-test required
  :parent lambda-list
  (is equal '((:major :required-added)) (kinds '(a) '(a b)))
  (is equal '((:minor :required-relaxed)) (kinds '(a b) '(a &optional b)))
  (is equal '((:major :positional-removed) (:minor :required-relaxed))
      (kinds '(a b) '(a))))

(define-test optional
  :parent lambda-list
  (is equal '((:minor :optional-added)) (kinds '(a) '(a &optional b)))
  (is equal '((:major :positional-removed)) (kinds '(a &optional b) '(a)))
  ;; A new optional in front of &KEY would swallow the first keyword.
  (is equal '((:major :keys-shifted)) (kinds '(a &key b) '(a &optional c &key b))))

(define-test rest
  :parent lambda-list
  (is equal '((:major :rest-removed)) (kinds '(a &rest r) '(a)))
  (is equal '((:minor :rest-added)) (kinds '(a) '(a &rest r)))
  (is equal '((:minor :rest-added)) (kinds '(a &key b) '(a &rest r)))
  (is equal '((:major :rest-restricted)) (kinds '(a &rest r) '(a &rest r &key b))))

(define-test keys
  :parent lambda-list
  (is equal '((:minor :key-added)) (kinds '(a &key b) '(a &key b c)))
  (is equal '((:major :key-removed)) (kinds '(a &key b c) '(a &key b)))
  (is equal '((:minor :keys-added)) (kinds '(a) '(a &key b)))
  (is equal '((:major :keys-removed)) (kinds '(a &key b) '(a)))
  (is equal '((:minor :allow-other-keys-added))
      (kinds '(a &key b) '(a &key b &allow-other-keys)))
  (is equal '((:major :allow-other-keys-removed))
      (kinds '(a &key b &allow-other-keys) '(a &key b)))
  ;; Dropping a keyword is harmless once other keys are allowed.
  (is equal '((:minor :allow-other-keys-added))
      (kinds '(a &key b c) '(a &key b &allow-other-keys))))

(define-test unknown-lambda-list
  :parent lambda-list
  (is equal '((:unknown :lambda-list-unknown)) (kinds :unknown '(a)))
  (is equal '((:unknown :lambda-list-unknown)) (kinds '(a) :unknown)))

(define-test messages
  :parent lambda-list
  (is string= "Required parameter added: STREAM."
      (ledger:change-message (first (ledger:compare-lambda-lists '(a) '(a stream))))))
