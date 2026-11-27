;;;; src/diff.lisp — compare two ledgers and classify each difference.
;;;;
;;;; Severities follow Semantic Versioning 2.0.0. A backward-incompatible
;;;; change to the public API, behaviour included, is :MAJOR (item 8). New
;;;; backward-compatible functionality is :MINOR (item 7). A change to
;;;; documentation alone is :PATCH. What a ledger cannot decide is :UNKNOWN.

(in-package #:cl-api-ledger)

(defparameter *removed-severity* :major
  "Severity of an entry that is in the old ledger but not the new one.")

(defparameter *added-severity* :minor
  "Severity of an entry that is in the new ledger but not the old one.")

(defparameter *compatible-kind-changes* '((:function . :generic-function))
  "Kind changes (OLD . NEW) that only add functionality and so are :MINOR.
Any other change of kind is :MAJOR and ends the comparison of that entry.")

;;; Helpers for rules

(defun both-have (old new indicator)
  (and (get-properties old (list indicator))
       (get-properties new (list indicator))))

(defun set-changes (old new what removed-kind added-kind
                    &key (removed-severity :major) (added-severity :minor))
  "Changes for the strings removed from and added to a set."
  (let ((removed (sort (set-difference old new :test #'string=) #'string<))
        (added (sort (set-difference new old :test #'string=) #'string<)))
    (append (when removed
              (list (change removed-severity removed-kind "~@(~A~) removed: ~{~A~^, ~}."
                            what removed)))
            (when added
              (list (change added-severity added-kind "~@(~A~) added: ~{~A~^, ~}."
                            what added))))))

(defun read-type-specifier (string)
  "The type specifier printed as STRING, or :UNKNOWN. Reading may intern
symbols into packages that already exist in this image."
  (if (stringp string)
      (handler-case
          (with-standard-io-syntax
            (let ((*read-eval* nil) (*package* (find-package '#:cl-user)))
              (values (read-from-string string))))
        (error () :unknown))
      :unknown))

(defun compare-types (old new)
  "Compare two printed type specifiers: :SAME, :WIDENED (NEW accepts more),
:NARROWED (NEW accepts less) or :UNKNOWN."
  (if (equal old new)
      :same
      (let ((old-type (read-type-specifier old))
            (new-type (read-type-specifier new)))
        (if (or (eq old-type :unknown) (eq new-type :unknown))
            :unknown
            (handler-case
                (multiple-value-bind (old-in-new sure-1) (subtypep old-type new-type)
                  (multiple-value-bind (new-in-old sure-2) (subtypep new-type old-type)
                    (cond ((not (and sure-1 sure-2)) :unknown)
                          ((and old-in-new new-in-old) :same)
                          (old-in-new :widened)
                          (new-in-old :narrowed)
                          (t :unknown))))
              (error () :unknown))))))

;;; Rules. A rule takes the old and new entry for one name and role, and
;;; returns a list of CHANGEs. DIFF-LEDGERS fills in their subjects.

(defun rule-unknown (old new)
  (let ((reason (or (getf new :unknown) (getf old :unknown))))
    (when reason
      (list (change :unknown :entry-unknown "Could not be introspected: ~A" reason)))))

(defun rule-signature (old new)
  (when (both-have old new :signature)
    (compare-lambda-lists (getf old :signature) (getf new :signature))))

(defvar *new-entries* nil
  "While DIFF-LEDGERS runs, a table of the new ledger's entries, so a rule
can look up entries other than the pair it was given.")

(defun specializer-covers-p (general specific)
  "True when a parameter specialized on GENERAL accepts everything one
specialized on SPECIFIC does, as far as the new ledger can show."
  (or (string= general specific)
      (string= general "COMMON-LISP:T")
      (let ((class (and *new-entries*
                        (gethash (cons specific :type) *new-entries*))))
        (and class (member general (getf class :precedence) :test #'string=) t))))

(defun covering-method (method candidates)
  "An unqualified method among CANDIDATES that applies wherever the
unqualified METHOD did, or NIL."
  (destructuring-bind (qualifiers specializers &rest ignore) method
    (declare (ignore ignore))
    (unless qualifiers
      (find-if (lambda (candidate)
                 (and (null (first candidate))
                      (= (length (second candidate)) (length specializers))
                      (every #'specializer-covers-p (second candidate) specializers)))
               candidates))))

(defun method-changes (old-methods new-methods)
  "A method that is gone is :MAJOR, unless a more general method still
accepts its arguments. Then it is no change at all when both are accessors
of the same slot (the slot moved to a superclass), and :UNKNOWN otherwise."
  (let ((removed (set-difference old-methods new-methods :test #'equal))
        (added (set-difference new-methods old-methods :test #'equal))
        (gone '()) (generalized '()))
    (flet ((texts (methods)
             (sort (mapcar (lambda (method) (method-text (first method) (second method)))
                           methods)
                   #'string<)))
      (dolist (method removed)
        (let ((cover (covering-method method new-methods)))
          (cond ((null cover) (push method gone))
                ((and (third method) (equal (third method) (third cover)))
                 (setf added (remove cover added :test #'equal)))
                (t (push method generalized)))))
      (append
       (when gone
         (list (change :major :method-removed "Method removed: ~{~A~^, ~}." (texts gone))))
       (when generalized
         (list (change :unknown :method-generalized
                       "Method removed, but a more general one still applies; behaviour may differ: ~{~A~^, ~}."
                       (texts generalized))))
       (when added
         (list (change :minor :method-added "Method added: ~{~A~^, ~}." (texts added))))))))

(defun rule-generic-function (old new)
  (when (both-have old new :methods)
    (append
     (let ((old-combination (getf old :method-combination))
           (new-combination (getf new :method-combination)))
       (cond ((or (eq old-combination :unknown) (eq new-combination :unknown))
              (list (change :unknown :method-combination-unknown
                            "Method combination unavailable; cannot compare.")))
             ((string/= old-combination new-combination)
              (list (change :major :method-combination-changed
                            "Method combination changed from ~A to ~A."
                            old-combination new-combination)))))
     (unless (equal (getf old :argument-precedence) (getf new :argument-precedence))
       (list (change :major :argument-precedence-changed
                     "Argument precedence order changed from ~A to ~A."
                     (getf old :argument-precedence) (getf new :argument-precedence))))
     (method-changes (getf old :methods) (getf new :methods)))))

(defun rule-constant (old new)
  (when (both-have old new :value)
    (let ((old-value (getf old :value)) (new-value (getf new :value)))
      ;; Unreadable first: two unreadable values look alike but may differ.
      (cond ((or (eq old-value :unreadable) (eq new-value :unreadable))
             (list (change :unknown :constant-unknown
                           "Constant value cannot be printed readably; cannot compare.")))
            ((string/= old-value new-value)
             (list (change :major :constant-changed
                           "Constant value changed from ~A to ~A." old-value new-value)))))))

(defun rule-class (old new)
  (when (both-have old new :precedence)
    (let ((old-supers (remove-if-not #'public-id-p (getf old :precedence)))
          (new-supers (remove-if-not #'public-id-p (getf new :precedence))))
      (append
       (unless (equal (getf old :metaclass) (getf new :metaclass))
         (list (change :major :metaclass-changed "Metaclass changed from ~A to ~A."
                       (getf old :metaclass) (getf new :metaclass))))
       (or (set-changes old-supers new-supers
                        "superclass" :superclass-removed :superclass-added)
           (unless (equal old-supers new-supers)
             (list (change :unknown :class-precedence-changed
                           "Superclasses reordered; method dispatch may differ."))))
       (set-changes (getf old :initargs) (getf new :initargs)
                    "initarg" :initarg-removed :initarg-added)
       (set-changes (getf old :foreign-methods) (getf new :foreign-methods)
                    "method on this class" :foreign-method-removed :foreign-method-added)))))

(defun rule-default-initargs (old new)
  "Any change to a default changes what callers who omit the initarg get."
  (when (both-have old new :default-initargs)
    (let ((old-defaults (getf old :default-initargs))
          (new-defaults (getf new :default-initargs))
          (changes '()))
      (loop for (initarg form) in old-defaults
            for match = (assoc initarg new-defaults :test #'string=)
            do (cond ((null match)
                      (push (change :major :default-initarg-removed
                                    "Default initarg removed: ~A." initarg)
                            changes))
                     ((not (equal form (second match)))
                      (push (change :major :default-initarg-changed
                                    "Default for ~A changed from ~A to ~A."
                                    initarg form (second match))
                            changes))))
      (loop for (initarg) in new-defaults
            unless (assoc initarg old-defaults :test #'string=)
              do (push (change :major :default-initarg-added
                               "Default initarg added: ~A." initarg)
                       changes))
      (nreverse changes))))

(defun compare-slot (old-slot new-slot)
  "Changes between two versions of one public slot."
  (let ((name (getf old-slot :name))
        (old-type (getf old-slot :type))
        (new-type (getf new-slot :type)))
    (append
     (unless (equal (getf old-slot :allocation) (getf new-slot :allocation))
       (list (change :major :slot-allocation-changed
                     "Allocation of slot ~A changed from ~A to ~A."
                     name (getf old-slot :allocation) (getf new-slot :allocation))))
     (ecase (compare-types old-type new-type)
       (:same nil)
       (:widened
        (list (change :minor :slot-type-widened
                      "Type of slot ~A widened from ~A to ~A." name old-type new-type)))
       (:narrowed
        (list (change :major :slot-type-narrowed
                      "Type of slot ~A narrowed from ~A to ~A." name old-type new-type)))
       (:unknown
        (list (change :unknown :slot-type-changed
                      "Type of slot ~A changed from ~A to ~A; cannot tell if compatible."
                      name old-type new-type)))))))

(defun rule-slots (old new)
  "Compare public slots. Initargs are covered by RULE-CLASS, and exported
readers and writers by their own function entries."
  (when (both-have old new :slots)
    (flet ((find-slot (name slots)
             (find name slots :key (lambda (slot) (getf slot :name)) :test #'string=)))
      (append
       (loop for old-slot in (getf old :slots)
             for name = (getf old-slot :name)
             for new-slot = (find-slot name (getf new :slots))
             when (getf old-slot :public)
               append (cond ((and new-slot (getf new-slot :public))
                             (compare-slot old-slot new-slot))
                            ((and (null new-slot) (public-id-p name))
                             (list (change :major :slot-removed
                                           "Slot with exported name removed: ~A." name)))))
       (loop for new-slot in (getf new :slots)
             for name = (getf new-slot :name)
             when (and (public-id-p name) (not (find-slot name (getf old :slots))))
               collect (change :minor :slot-added
                               "Slot with exported name added: ~A." name))))))

(defun rule-documentation (old new)
  (unless (equal (getf old :documentation) (getf new :documentation))
    (list (change :patch :documentation-changed "Documentation changed."))))

(defparameter *rules*
  (list 'rule-unknown 'rule-signature 'rule-generic-function 'rule-constant
        'rule-class 'rule-default-initargs 'rule-slots 'rule-documentation)
  "The rules DIFF-LEDGERS applies to each pair of matching entries. Each is
a function of the old and the new entry returning a list of CHANGEs. Add,
remove or replace rules to change how differences are classified.")

;;; The engine

(defun kind-name (kind)
  (substitute #\Space #\- (string-downcase kind)))

(defun entry-key (entry)
  (cons (getf entry :name) (getf entry :role)))

(defun compare-entries (old new)
  (let ((old-kind (getf old :kind)) (new-kind (getf new :kind)))
    (cond ((eq old-kind new-kind)
           (loop for rule in *rules* append (funcall rule old new)))
          ((member (cons old-kind new-kind) *compatible-kind-changes* :test #'equal)
           (cons (change :minor :kind-changed "Changed from ~A to ~A."
                         (kind-name old-kind) (kind-name new-kind))
                 (loop for rule in *rules* append (funcall rule old new))))
          (t
           (list (change :major :kind-changed "Changed from ~A to ~A."
                         (kind-name old-kind) (kind-name new-kind)))))))

(defun diff-ledgers (old new)
  "Compare ledgers OLD and NEW. Returns a list of CHANGEs sorted by subject."
  (let ((old-entries (make-hash-table :test #'equal))
        (new-entries (make-hash-table :test #'equal))
        (changes '()))
    (dolist (entry (getf old :entries))
      (setf (gethash (entry-key entry) old-entries) entry))
    (dolist (entry (getf new :entries))
      (setf (gethash (entry-key entry) new-entries) entry))
    (flet ((note (entry list)
             (dolist (change list)
               (unless (change-subject change)
                 (setf (change-subject change) (getf entry :name)))
               (push change changes))))
      (let ((*new-entries* new-entries))
        (maphash (lambda (key old-entry)
                   (let ((new-entry (gethash key new-entries)))
                     (note old-entry
                           (if new-entry
                               (compare-entries old-entry new-entry)
                               (list (change *removed-severity* :entry-removed
                                             "~@(~A~) removed."
                                             (kind-name (getf old-entry :kind))))))))
                 old-entries))
      (maphash (lambda (key new-entry)
                 (unless (gethash key old-entries)
                   (note new-entry
                         (list (change *added-severity* :entry-added "~@(~A~) added."
                                       (kind-name (getf new-entry :kind)))))))
               new-entries))
    (stable-sort (nreverse changes) #'string< :key #'change-subject)))
