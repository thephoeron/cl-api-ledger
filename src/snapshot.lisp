;;;; src/snapshot.lisp — describe packages as a ledger; read and write it.
;;;;
;;;; A ledger is a plist:
;;;;   (:format 1 :system S :version V :lisp L :packages (P ...) :entries (E ...))
;;;; Each entry is a plist starting (:name "PKG:SYMBOL" :role R :kind K ...).
;;;; The role says which namespace the entry lives in (:callable, :setf,
;;;; :variable or :type); entries are matched across ledgers by name and
;;;; role. Everything in a ledger is a string, keyword, number or list, so it
;;;; reads back without the described packages existing.

(in-package #:cl-api-ledger)

(defparameter *ledger-format* 1)

;;; Names and printed values

(defun external-symbol-p (symbol)
  "True when SYMBOL is external in its home package."
  (let ((package (symbol-package symbol)))
    (and package
         (eq :external (nth-value 1 (find-symbol (symbol-name symbol) package))))))

(defun symbol-id (symbol)
  "\"PACKAGE:NAME\" for an external symbol, \"PACKAGE::NAME\" for an
internal one, \"#:NAME\" for an uninterned one."
  (let ((package (symbol-package symbol)))
    (cond ((null package) (format nil "#:~A" (symbol-name symbol)))
          ((external-symbol-p symbol)
           (format nil "~A:~A" (package-name package) (symbol-name symbol)))
          (t (format nil "~A::~A" (package-name package) (symbol-name symbol))))))

(defun public-id-p (id)
  "True when ID, made by SYMBOL-ID, names an external symbol."
  (and (stringp id) (not (search "::" id)) (not (eql 0 (search "#" id)))))

(defun function-name-symbol (name)
  (if (consp name) (second name) name))

(defun function-name-id (name)
  (if (consp name)
      (format nil "(SETF ~A)" (symbol-id (second name)))
      (symbol-id name)))

(defun printed (object)
  "OBJECT as a string that READ can turn back into an equivalent object, or
:UNREADABLE when it has no such representation."
  (handler-case
      (with-standard-io-syntax
        (let ((*package* (find-package '#:keyword))
              (*read-eval* nil))        ; forbid #.(...) as a way of being "readable"
          ;; First prove the object is readable. This is a real WRITE to a
          ;; discarding stream so no compiler can drop it as unused.
          (write object :stream (make-broadcast-stream) :readably t)
          ;; Then print without *PRINT-READABLY*, which would make some
          ;; implementations spell plain strings in a private syntax.
          (let ((*print-readably* nil))
            (prin1-to-string object))))
    (error () :unreadable)))

(defun class-id (class)
  (let ((name (class-name class)))
    (if (and name (symbolp name) (eq (find-class name nil) class))
        (symbol-id name)
        "#<anonymous class>")))

(defun doc (thing type)
  (ignore-errors (documentation thing type)))

;;; The three things portable Common Lisp cannot tell us

(defun variable-kind (symbol)
  "One of :CONSTANT, :SPECIAL or NIL."
  (cond ((keywordp symbol) nil)
        ((and (constantp symbol) (boundp symbol)) :constant)
        #+sbcl ((member (sb-int:info :variable :kind symbol) '(:special :global)) :special)
        #-sbcl ((boundp symbol) :special)
        (t nil)))

(defun deftype-p (symbol)
  (declare (ignorable symbol))
  #+sbcl (eq (sb-int:info :type :kind symbol) :defined)
  #-sbcl nil)

(defun method-combination-id (generic-function)
  "A string naming the method combination and its options, or :UNKNOWN."
  (let ((combination (c2mop:generic-function-method-combination generic-function)))
    (declare (ignorable combination))
    #+sbcl (format nil "~A~@[ ~A~]"
                   (symbol-id (sb-pcl::method-combination-type-name combination))
                   (let ((options (sb-pcl::method-combination-options combination)))
                     (and options (printed options))))
    #-sbcl :unknown))

;;; Functions, macros and generic functions

(defun arglist (function)
  (handler-case (trivial-arguments:arglist function)
    (error () :unknown)))

(defun specializer-id (specializer)
  (typecase specializer
    (c2mop:eql-specializer
     (format nil "(EQL ~A)" (printed (c2mop:eql-specializer-object specializer))))
    (class (class-id specializer))
    (t (princ-to-string specializer))))

(defun method-text (qualifiers specializers)
  "A method on one line: its qualifiers, then its specializers in parentheses."
  (format nil "~{~A ~}(~{~A~^ ~})" qualifiers specializers))

(defun accessor-id (method)
  "For a slot reader or writer method, a string saying which slot it
accesses; otherwise NIL."
  (when (typep method 'c2mop:standard-accessor-method)
    (format nil "~:[writer~;reader~] of ~A"
            (typep method 'c2mop:standard-reader-method)
            (symbol-id (c2mop:slot-definition-name
                        (c2mop:accessor-method-slot-definition method))))))

(defun method-description (method)
  "A method as a list: its qualifiers, its specializers, and ACCESSOR-ID."
  (list (mapcar #'printed (method-qualifiers method))
        (mapcar #'specializer-id (c2mop:method-specializers method))
        (accessor-id method)))

(defun method-id (method)
  (method-text (mapcar #'printed (method-qualifiers method))
               (mapcar #'specializer-id (c2mop:method-specializers method))))

(defun function-entry (symbol name role)
  "Entry for the function named NAME, which is SYMBOL or (SETF SYMBOL)."
  (let ((function (fdefinition name)))
    (if (typep function 'generic-function)
        (list :name (symbol-id symbol) :role role :kind :generic-function
              :signature (parse-lambda-list
                          (c2mop:generic-function-lambda-list function))
              :method-combination (method-combination-id function)
              :argument-precedence
              (mapcar #'symbol-name
                      (c2mop:generic-function-argument-precedence-order function))
              :methods (sort (mapcar #'method-description
                                     (c2mop:generic-function-methods function))
                             #'string<
                             :key (lambda (method)
                                    (method-text (first method) (second method))))
              :documentation (doc name 'function))
        (list :name (symbol-id symbol) :role role :kind :function
              :signature (parse-lambda-list (arglist function))
              :documentation (doc name 'function)))))

(defun macro-entry (symbol)
  (list :name (symbol-id symbol) :role :callable :kind :macro
        :signature (parse-lambda-list (arglist (macro-function symbol)) :macro t)
        :documentation (doc symbol 'function)))

;;; Classes, structures and conditions

(defun slot-accessor-names (class slot-name)
  "Names of the readers and writers defined for SLOT-NAME anywhere in the
class precedence list of CLASS."
  (loop for ancestor in (c2mop:class-precedence-list class)
        append (loop for slot in (ignore-errors (c2mop:class-direct-slots ancestor))
                     when (eq (c2mop:slot-definition-name slot) slot-name)
                       append (append (c2mop:slot-definition-readers slot)
                                      (c2mop:slot-definition-writers slot)))))

(defun slot-description (class slot)
  "Describe an effective slot. It is public when callers can reach it
through the API: by an initarg, by an exported reader or writer, or because
its name is exported."
  (let ((name (c2mop:slot-definition-name slot))
        (initargs (c2mop:slot-definition-initargs slot)))
    (list :name (symbol-id name)
          :public (and (or initargs
                           (external-symbol-p name)
                           (some (lambda (accessor)
                                   (external-symbol-p (function-name-symbol accessor)))
                                 (slot-accessor-names class name)))
                       t)
          :initargs (sort (mapcar #'symbol-id initargs) #'string<)
          :allocation (printed (c2mop:slot-definition-allocation slot))
          :type (printed (c2mop:slot-definition-type slot)))))

(defun foreign-methods (class own-function-names)
  "Methods specialized on CLASS in public generic functions that are not
themselves entries of this ledger, such as CL:PRINT-OBJECT."
  (sort (loop for method in (c2mop:specializer-direct-methods class)
              for name = (c2mop:generic-function-name
                          (c2mop:method-generic-function method))
              for symbol = (function-name-symbol name)
              when (and (symbolp symbol)
                        (external-symbol-p symbol)
                        (not (member name own-function-names :test #'equal)))
                collect (format nil "~A ~A" (function-name-id name) (method-id method)))
        #'string<))

(defun class-kind (class)
  (cond ((typep class 'structure-class) :structure)
        ((subtypep class 'condition) :condition)
        (t :class)))

(defun class-entry (symbol class own-function-names)
  (handler-case
      (progn
        (c2mop:ensure-finalized class)
        (let ((slots (c2mop:class-slots class)))
          (list :name (symbol-id symbol) :role :type :kind (class-kind class)
                :metaclass (class-id (class-of class))
                :precedence (mapcar #'class-id
                                    (rest (c2mop:class-precedence-list class)))
                :slots (sort (mapcar (lambda (slot) (slot-description class slot)) slots)
                             #'string< :key (lambda (slot) (getf slot :name)))
                :initargs (sort (remove-duplicates
                                 (loop for slot in slots
                                       append (mapcar #'symbol-id
                                                      (c2mop:slot-definition-initargs slot)))
                                 :test #'string=)
                                #'string<)
                :default-initargs
                (sort (loop for (initarg form) in (c2mop:class-default-initargs class)
                            collect (list (symbol-id initarg) (printed form)))
                      #'string< :key #'first)
                :foreign-methods (foreign-methods class own-function-names)
                :documentation (doc class t))))
    (error (condition)
      (list :name (symbol-id symbol) :role :type :kind :class
            :unknown (princ-to-string condition)))))

;;; One symbol, all its entries

(defun symbol-entries (symbol own-function-names)
  (let ((entries '()))
    (cond ((special-operator-p symbol))
          ((macro-function symbol) (push (macro-entry symbol) entries))
          ((fboundp symbol) (push (function-entry symbol symbol :callable) entries)))
    (when (fboundp `(setf ,symbol))
      (push (function-entry symbol `(setf ,symbol) :setf) entries))
    (case (variable-kind symbol)
      (:constant
       (push (list :name (symbol-id symbol) :role :variable :kind :constant
                   :value (printed (symbol-value symbol))
                   :documentation (doc symbol 'variable))
             entries))
      (:special
       (push (list :name (symbol-id symbol) :role :variable :kind :variable
                   :documentation (doc symbol 'variable))
             entries)))
    (let ((class (find-class symbol nil)))
      (cond (class (push (class-entry symbol class own-function-names) entries))
            ((deftype-p symbol)
             (push (list :name (symbol-id symbol) :role :type :kind :type
                         :documentation (doc symbol 'type))
                   entries))))
    entries))

;;; Snapshots

(defun entry< (a b)
  (let ((name-a (getf a :name)) (name-b (getf b :name)))
    (or (string< name-a name-b)
        (and (string= name-a name-b)
             (string< (symbol-name (getf a :role)) (symbol-name (getf b :role)))))))

(defun snapshot-packages (packages &key system version)
  "Return a ledger describing every external symbol of PACKAGES, a list of
package designators. SYSTEM and VERSION are recorded in its header."
  (let* ((packages (mapcar (lambda (designator)
                             (or (find-package designator)
                                 (error "There is no package named ~S." designator)))
                           packages))
         (symbols (let ((seen '()))
                    (dolist (package packages seen)
                      (do-external-symbols (symbol package)
                        (pushnew symbol seen)))))
         (own-function-names (loop for symbol in symbols
                                   when (fboundp symbol) collect symbol
                                   when (fboundp `(setf ,symbol)) collect `(setf ,symbol))))
    (list :format *ledger-format*
          :system system
          :version version
          :lisp (format nil "~A ~A" (lisp-implementation-type)
                        (lisp-implementation-version))
          :packages (sort (mapcar #'package-name packages) #'string<)
          :entries (sort (loop for symbol in symbols
                               append (symbol-entries symbol own-function-names))
                         #'entry<))))

(defun load-dependencies (system)
  "Load what SYSTEM depends on, except other parts of the same project."
  (let ((primary (asdf:primary-system-name system)))
    (dolist (dependency (append (asdf:system-defsystem-depends-on system)
                                (asdf:system-depends-on system)))
      (let ((name (typecase dependency
                    (string dependency)
                    (symbol (string-downcase dependency))
                    (cons (and (eq (first dependency) :version) (second dependency))))))
        (when (and name (string/= (asdf:primary-system-name name) primary))
          (ignore-errors (asdf:load-system name)))))))

(defun snapshot (system &key packages output)
  "Load the ASDF system SYSTEM and return a ledger of its public API.
PACKAGES defaults to the packages that appear while SYSTEM itself loads
(its dependencies are loaded first, so theirs are not counted), or, when it
was already loaded, to the package named like the system. With OUTPUT, also
write the ledger to that file."
  (let* ((system (asdf:find-system system))
         (before (progn (load-dependencies system) (list-all-packages))))
    (asdf:load-system system)
    (let* ((packages
             (or packages
                 (set-difference (list-all-packages) before)
                 (let ((package (find-package
                                 (string-upcase (asdf:component-name system)))))
                   (and package (list package)))
                 (error "Cannot tell which packages ~A defines; pass :PACKAGES."
                        (asdf:component-name system))))
           (ledger (snapshot-packages packages
                                      :system (asdf:component-name system)
                                      :version (asdf:component-version system))))
      (when output (write-ledger ledger output))
      ledger)))

;;; Files

(defun write-ledger (ledger pathname)
  "Write LEDGER to PATHNAME, replacing it. Returns PATHNAME."
  (ensure-directories-exist pathname)
  (with-open-file (stream pathname :direction :output :if-exists :supersede
                                   :external-format :utf-8)
    (with-standard-io-syntax
      (let ((*package* (find-package '#:cl-user))
            (*print-readably* nil)
            (*print-pretty* t)
            (*print-right-margin* 100))
        (format stream ";;;; cl-api-ledger ledger, format ~D. Generated; do not edit.~%"
                *ledger-format*)
        (prin1 ledger stream)
        (terpri stream))))
  pathname)

(defun read-ledger (pathname)
  "Read a ledger written by WRITE-LEDGER."
  (with-open-file (stream pathname :external-format :utf-8)
    (with-standard-io-syntax
      (let* ((*read-eval* nil)
             (*package* (find-package '#:cl-user))
             (ledger (read stream)))
        (unless (and (listp ledger) (eql (getf ledger :format) *ledger-format*))
          (error "~A is not a format-~D cl-api-ledger file." pathname *ledger-format*))
        ledger))))
