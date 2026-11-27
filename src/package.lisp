;;;; src/package.lisp

(defpackage #:cl-api-ledger
  (:use #:cl)
  (:export
   ;; changes
   #:change #:change-p #:change-severity #:change-kind #:change-subject #:change-message
   ;; lambda lists
   #:parse-lambda-list #:compare-lambda-lists
   ;; ledgers
   #:snapshot #:snapshot-packages #:write-ledger #:read-ledger
   ;; diffing
   #:diff-ledgers #:compare-types
   #:*rules* #:*removed-severity* #:*added-severity* #:*compatible-kind-changes*
   #:rule-unknown #:rule-signature #:rule-generic-function #:rule-constant
   #:rule-class #:rule-default-initargs #:rule-slots #:rule-documentation
   ;; versions
   #:parse-version #:declared-bump #:invalid-version #:invalid-version-version
   #:version-decreased
   ;; checking
   #:required-bump #:report #:check-ledgers #:check
   #:insufficient-version-bump #:bump-changes #:bump-required #:bump-declared
   #:bump-old-version #:bump-new-version
   #:unknown-api-changes #:unknown-api-changes-error #:unknown-changes))
