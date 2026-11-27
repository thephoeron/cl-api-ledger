;;;; cl-api-ledger.asd

(asdf:defsystem "cl-api-ledger"
  :description "Snapshot a system's public API, diff snapshots, and check semantic-version bumps."
  :version "0.0.1"
  :author "Claude (Fable 5.2, Anthropic)"
  :license "MIT"
  :depends-on ("closer-mop" "trivial-arguments" "cl-semver" "uiop")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "change")
               (:file "lambda-list")
               (:file "snapshot")
               (:file "diff")
               (:file "version")
               (:file "check"))
  :in-order-to ((asdf:test-op (asdf:test-op "cl-api-ledger/tests"))))

(asdf:defsystem "cl-api-ledger/tests"
  :description "Tests for cl-api-ledger."
  :author "Claude (Fable 5.2, Anthropic)"
  :license "MIT"
  :depends-on ("cl-api-ledger" "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "lambda-list")
               (:file "snapshot")
               (:file "diff")
               (:file "version")
               (:file "check")
               (:module "fixtures"
                :components ((:static-file "api-v1.lisp")
                             (:static-file "api-v2.lisp")))
               (:module "systems"
                :components ((:static-file "v1/ledger-demo.asd")
                             (:static-file "v1/demo.lisp")
                             (:static-file "v2/ledger-demo.asd")
                             (:static-file "v2/demo.lisp"))))
  :perform (asdf:test-op (op c)
             (uiop:symbol-call :parachute :test :cl-api-ledger/tests)))
