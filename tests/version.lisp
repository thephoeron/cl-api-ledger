;;;; tests/version.lisp

(in-package #:cl-api-ledger/tests)

(define-test version
  :parent cl-api-ledger/tests)

(define-test strict-semver-strings
  :parent version
  (dolist (good '("1.2.3" "0.0.1" "10.20.30" "1.2.3-rc.1" "1.2.3+build.5" "1.2.3-rc.1+b"))
    (true (ledger:parse-version good)))
  ;; Not SemVer: too few or too many parts, leading zeros, prefixes, nothing.
  (dolist (bad '("1.2" "1" "1.2.3.4" "01.2.3" "1.2.3-01" "v1.2.3" "1..3" "" nil))
    (fail (ledger:parse-version bad) 'ledger:invalid-version)))

(define-test bumps
  :parent version
  (is eq :none (ledger:declared-bump "1.2.3" "1.2.3"))
  (is eq :patch (ledger:declared-bump "1.2.3" "1.2.4"))
  (is eq :minor (ledger:declared-bump "1.2.3" "1.3.0"))
  (is eq :major (ledger:declared-bump "1.2.3" "2.0.0"))
  (fail (ledger:declared-bump "1.2.3" "1.2.2") 'ledger:version-decreased)
  (fail (ledger:declared-bump "1.2" "1.3.0") 'ledger:invalid-version))

(define-test semver-precedence
  :parent version
  ;; Build metadata is ignored.
  (is eq :none (ledger:declared-bump "1.2.3+a" "1.2.3+b"))
  ;; A pre-release sorts before its normal version...
  (fail (ledger:declared-bump "1.2.3" "1.2.3-rc.1") 'ledger:version-decreased)
  ;; ...and promises no compatibility, in either position.
  (is equal '(:major :pre-release)
      (multiple-value-list (ledger:declared-bump "1.2.3-rc.1" "1.2.3")))
  (is equal '(:major :pre-release)
      (multiple-value-list (ledger:declared-bump "1.2.3-rc.1" "1.2.3-rc.2")))
  (is equal '(:major :pre-release)
      (multiple-value-list (ledger:declared-bump "1.2.3" "1.2.4-beta"))))

(define-test zero-major
  :parent version
  ;; Cargo's convention, the default.
  (is eq :major (ledger:declared-bump "0.2.3" "0.3.0"))
  (is eq :minor (ledger:declared-bump "0.2.3" "0.2.4"))
  (is eq :major (ledger:declared-bump "0.0.3" "0.0.4"))
  (is eq :major (ledger:declared-bump "0.9.0" "1.0.0"))
  ;; SemVer item 4 read literally: anything may change in 0.y.z.
  (is eq :major (ledger:declared-bump "0.2.3" "0.2.4" :zero-major :semver))
  (is eq :patch (ledger:declared-bump "1.2.3" "1.2.4" :zero-major :semver)))
