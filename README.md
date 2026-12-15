# cl-api-ledger

Semantic-versioning checks for Common Lisp libraries.

`cl-api-ledger` records the public API of an ASDF system as a plain s-expression file, the *ledger*. It compares two ledgers and classifies every difference as a major, minor or patch change. It can then fail a build when a release's version number has not moved far enough for what changed.

It follows the [Semantic Versioning 2.0.0](https://semver.org/) specification strictly, and reads and orders versions with [cl-semver](https://github.com/cldm/cl-semver). It fills the role that `cargo-semver-checks` plays for Rust and `apidiff` plays for Go.

## Quick start

```lisp
(ql:quickload "cl-api-ledger")

;; 1. When you release, snapshot the API and commit the ledger.
(cl-api-ledger:snapshot "my-lib" :output #p"api/my-lib.ledger")

;; 2. Before the next release, check the current code against it.
(cl-api-ledger:check "my-lib" :baseline #p"api/my-lib.ledger")
;; => the changes, the bump they require, the bump the version declares
;; or signals CL-API-LEDGER:INSUFFICIENT-VERSION-BUMP:
;;   Version 1.0.0 -> 1.1.0 is a minor bump, but the API changes need a major bump.
;;   Major (1):
;;     MY-LIB:FAREWELL: Function removed.
```

To see what changed without checking versions:

```lisp
(cl-api-ledger:report
 (cl-api-ledger:diff-ledgers (cl-api-ledger:read-ledger #p"api/my-lib.ledger")
                             (cl-api-ledger:snapshot "my-lib")))
```

## What a ledger records

For each external symbol of the chosen packages:

- **Functions, macros and setf functions:** the lambda list and docstring. A macro's lambda list is reduced to its call shape: `&body` counts as `&rest`, and a destructuring pattern counts as one argument.
- **Generic functions:** the lambda list, the method combination and its options, the argument precedence order, and every method with its qualifiers and specializers, `eql` specializers included.
- **Classes, structures and conditions:**
  - the metaclass and the class precedence list
  - every slot, inherited ones included, with its initargs, allocation and type, and whether it is public
  - every initarg the class accepts
  - default initargs with their value forms
  - methods specialized on the class in other packages' public generic functions, such as `print-object`
- **Variables and constants:** a constant's value is recorded when it can be printed readably.
- **Types** defined with `deftype`.

`snapshot` loads the system's dependencies first, then takes the packages that appear while the system itself loads. Pass `:packages` to choose them yourself. `check` reuses the baseline's package list.

A ledger holds only strings, keywords, numbers and lists, so it can be read without the library loaded. Committed to version control, its diff in a pull request is an API changelog.

## Classification rules

The rules apply the specification's definitions:

- **Major:** any backward-incompatible change to the public API, changes of behaviour included (item 8).
- **Minor:** new, backward-compatible functionality (item 7).
- **Patch:** a change to documentation alone.
- **Unknown:** anything a ledger cannot decide. The library never guesses.

| Change | Bump |
|---|---|
| Exported entry removed | major |
| Kind changed (function to macro, class to structure, variable to constant, …) | major |
| Required parameter added; positional parameters reduced; `&rest`, the `&key` section, a keyword or `&allow-other-keys` removed | major |
| `&optional` added in front of an existing `&key` (old keyword calls would misparse) | major |
| `&key` added after a bare `&rest` | major |
| Generic function: method removed, method combination changed, argument precedence order changed | major |
| Constant value changed | major |
| Class: metaclass changed, exported superclass removed, initarg removed | major |
| Class: a method on it in another package's public generic function removed | major |
| Default initarg removed, added, or its value form changed | major |
| Public slot: allocation changed, type narrowed; slot with an exported name removed | major |
| Entry added; function became generic | minor |
| Optional parameter, keyword, `&key` section, `&rest` or `&allow-other-keys` added; required parameter made optional | minor |
| Method, exported superclass, initarg, or foreign method added | minor |
| Public slot type widened; slot with an exported name added | minor |
| Documentation changed | patch |
| Method removed while a more general method still applies | unknown |
| Superclasses reordered | unknown |
| Slot type changed in a way `subtypep` cannot order | unknown |
| Constant not printable readably; entry or method combination not introspectable | unknown |

Some of these need a word of explanation:

- **Public slots.** A slot is public when it has an initarg, an exported reader or writer, or an exported name. Other slots are ignored.
- **Readers and writers.** An exported reader or writer is a function of its own, so removing it is reported as a removed function or method.
- **Moving a slot to a superclass** is not a change. Slots are compared as the class's effective slots, and an accessor method replaced by the same accessor on a superclass is recognized.
- **Internal superclasses** are ignored. Only superclasses with exported names count.

### Customizing

The rules are data. `cl-api-ledger:*rules*` is a list of functions. Each is called with the old and new entry for one symbol and returns a list of changes, made with `cl-api-ledger:change`. `*removed-severity*`, `*added-severity*` and `*compatible-kind-changes*` adjust the remaining defaults.

```lisp
;; Treat documentation changes as no change at all.
(let ((cl-api-ledger:*rules* (remove 'cl-api-ledger:rule-documentation
                                     cl-api-ledger:*rules*)))
  (cl-api-ledger:check "my-lib" :baseline #p"api/my-lib.ledger"))

;; A rule of your own.
(defun rule-no-new-macros (old new)
  (declare (ignore old))
  (when (eq (getf new :kind) :macro)
    (list (cl-api-ledger:change :unknown :macro-touched "A macro; review by hand."))))
```

## Version checking

`check` and `check-ledgers` compare the bump the changes require with the bump from the baseline's version to the current one.

**Versions must be strict SemVer.** A version is `MAJOR.MINOR.PATCH` with no leading zeros, optionally followed by a pre-release (`-rc.1`) or build (`+abc`) part. ASDF also allows versions such as `1.2` or `1.2.3.4`; these are not SemVer, and signal `invalid-version`. So does a system with no `:version`.

**Precedence is SemVer's**, as implemented by cl-semver:

- Build metadata is ignored: `1.2.3+a` and `1.2.3+b` are the same version.
- A pre-release sorts before its normal version: `1.2.3-rc.1` is lower than `1.2.3`.
- A version that goes down signals `version-decreased`.

**Pre-releases promise no compatibility** (item 9). When either the baseline or the current version is a pre-release, any API change passes the check. The changes are still returned.

**Below 1.0.0** the specification lets anything change (item 4). By default the check is stricter than that and applies Cargo's convention:

- `0.Y.Z` to `0.Y'.Z'` counts as a major bump.
- `0.Y.Z` to `0.Y.Z'` counts as a minor bump.
- Any change of `0.0.Z` counts as a major bump.

Pass `:zero-major :semver` to apply the specification's literal reading, where every increase below 1.0.0 allows any change.

**Unknown changes** signal the warning `unknown-api-changes` by default. Pass `:unknown :error` to make them fail, or `:unknown :ignore` to skip them.

## Continuous integration

This command exits with status 1 when the bump is too small:

```sh
sbcl --non-interactive \
     --load ~/quicklisp/setup.lisp \
     --eval '(ql:quickload "cl-api-ledger" :silent t)' \
     --eval '(handler-case (cl-api-ledger:check "my-lib" :baseline #p"api/my-lib.ledger")
               (cl-api-ledger:insufficient-version-bump (e)
                 (format *error-output* "~A~%" e)
                 (uiop:quit 1)))'
```

## Portability

The library is portable Common Lisp plus `closer-mop`, `trivial-arguments`, `cl-semver` and `uiop`. It has been tested on SBCL 2.6.10 only. Three pieces of information come from SBCL internals and degrade elsewhere:

| Information | On SBCL | Elsewhere |
|---|---|---|
| Whether a variable is special | exact | `boundp`, so a `defvar` with no value is missed |
| `deftype` names | recorded | not recorded |
| Method combination name and options | recorded | `:unknown`, so changes to it are reported as unknown |

Lambda lists come from `trivial-arguments`. Where an implementation cannot supply one it is recorded as `:unknown` and never reported as a change. Because of these differences, compare ledgers made on the same implementation.

## Known limits

- **Not tracked:** compiler macros, setf expanders (`defsetf`, `define-setf-expander`), symbol macros, exported symbols with no definition, and what function bodies do.
- **Default-initarg values** are compared as printed forms, so `(+ 1 2)` becoming `3` is reported as a change.
- **Unreadable constants** such as hash tables can never be compared, so they are reported as unknown on every check.
- **Reading slot types back** to compare them can intern symbols into packages that already exist in the running image.
- **Structure slots** have no initargs or reader methods to inspect, so a structure is tracked through its exported constructor and accessor functions.

## Running the tests

```lisp
(asdf:test-system "cl-api-ledger")
```

The tests use [Parachute](https://shinmera.github.io/parachute/).

## About this library

`cl-api-ledger` is part of the **Random Lisp Libraries** project: novel, portable Common Lisp libraries that fill gaps in the tools available to Lisp programmers.

It was designed, written and tested by Claude (Fable 5.2, an AI model made by Anthropic), starting from a scheduled task on 2026-11-27. That task asked for a fresh idea for a portable library that no existing Lisp library covers, as a pitch with an implementation plan.

## License

MIT. See [LICENSE](LICENSE).
