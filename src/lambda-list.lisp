;;;; src/lambda-list.lisp — which calls a lambda list accepts, and how that
;;;; set of calls differs between two versions.
;;;;
;;;; A signature is a plist of strings and booleans, so it can be stored in
;;;; a ledger as it is:
;;;;   (:required ("A") :optional ("B") :rest NIL :key T :keys ("C")
;;;;    :allow-other-keys NIL)
;;;; or the keyword :UNKNOWN when the lambda list could not be retrieved.

(in-package #:cl-api-ledger)

(defun parameter-name (spec macro)
  "Name of a required or optional parameter. In a macro lambda list a list
in required position is a destructuring pattern, which has no single name."
  (cond ((symbolp spec) (symbol-name spec))
        ((and (not macro) (symbolp (car spec))) (symbol-name (car spec)))
        (t "(destructured)")))

(defun optional-name (spec)
  (cond ((symbolp spec) (symbol-name spec))
        ((symbolp (car spec)) (symbol-name (car spec)))
        (t "(destructured)")))

(defun keyword-name (spec)
  "Name of the keyword a &KEY parameter spec accepts."
  (cond ((symbolp spec) (symbol-name spec))
        ((consp (car spec)) (symbol-name (caar spec))) ; ((:keyword var) default)
        (t (symbol-name (car spec)))))

(defun parse-lambda-list (lambda-list &key macro)
  "Turn LAMBDA-LIST into a signature. Handles ordinary, generic-function and
specialized lambda lists, and with MACRO true, macro lambda lists: &WHOLE
and &ENVIRONMENT are dropped, &BODY and a dotted tail count as &REST."
  (when (eq lambda-list :unknown)
    (return-from parse-lambda-list :unknown))
  (let ((state :required)
        (required '()) (optional '()) (keys '())
        (rest nil) (key nil) (allow-other-keys nil))
    (do ((tail lambda-list (cdr tail)))
        ((atom tail) (when tail (setf rest t)))
      (let ((item (car tail)))
        (case item
          ((&whole &environment) (setf tail (cdr tail))) ; skip its variable
          (&optional (setf state :optional))
          ((&rest &body) (setf rest t state :ignore))
          (&key (setf key t state :key))
          (&allow-other-keys (setf allow-other-keys t))
          (&aux (setf state :ignore))
          (t (ecase state
               (:required (push (parameter-name item macro) required))
               (:optional (push (optional-name item) optional))
               (:key (push (keyword-name item) keys))
               (:ignore nil))))))
    (list :required (nreverse required) :optional (nreverse optional)
          :rest rest :key key :keys (nreverse keys)
          :allow-other-keys allow-other-keys)))

(defun ensure-signature (thing)
  "THING is a signature, :UNKNOWN, or a raw lambda list."
  (if (or (eq thing :unknown) (and (consp thing) (eq (car thing) :required)))
      thing
      (parse-lambda-list thing)))

(defun tail-kind (signature)
  "What may follow the positional arguments: :ANY (a bare &REST), :KEYS or
:NONE."
  (cond ((getf signature :key) :keys)
        ((getf signature :rest) :any)
        (t :none)))

(defun compare-lambda-lists (old new)
  "List of CHANGEs describing how calls that OLD accepted fare against NEW.
OLD and NEW are lambda lists, signatures or :UNKNOWN. Empty when both accept
exactly the same calls; renaming variables is not a change."
  (let ((old (ensure-signature old))
        (new (ensure-signature new))
        (changes '()))
    (when (or (eq old :unknown) (eq new :unknown))
      (return-from compare-lambda-lists
        (list (change :unknown :lambda-list-unknown
                      "Lambda list unavailable; cannot compare."))))
    (let* ((old-min (length (getf old :required)))
           (new-min (length (getf new :required)))
           (old-max (+ old-min (length (getf old :optional))))
           (new-max (+ new-min (length (getf new :optional))))
           (old-tail (tail-kind old))
           (new-tail (tail-kind new)))
      (flet ((note (&rest arguments) (push (apply #'change arguments) changes))
             (names (strings) (sort (copy-list strings) #'string<)))
        ;; Required arguments.
        (cond ((> new-min old-min)
               (note :major :required-added "Required parameter~P added: ~{~A~^, ~}."
                     (- new-min old-min) (nthcdr old-min (getf new :required))))
              ((< new-min old-min)
               (note :minor :required-relaxed
                     "~D required parameter~:P made optional or removed."
                     (- old-min new-min))))
        ;; Positional capacity. A bare &REST in NEW accepts everything.
        (if (eq new-tail :any)
            (unless (eq old-tail :any)
              (note :minor :rest-added "Now accepts any number of trailing arguments."))
            (cond ((eq old-tail :any)
                   (if (eq new-tail :keys)
                       (note :major :rest-restricted
                             "&KEY added after &REST; arbitrary trailing arguments are no longer accepted.")
                       (note :major :rest-removed
                             "&REST removed; extra arguments are no longer accepted.")))
                  ((< new-max old-max)
                   (note :major :positional-removed
                         "Positional parameters reduced from ~D to ~D." old-max new-max))
                  ((and (> new-max old-max) (eq old-tail :keys))
                   (note :major :keys-shifted
                         "Positional parameters before &KEY grew from ~D to ~D; existing keyword calls would misparse."
                         old-max new-max))
                  (t
                   (let ((added (- new-max (max old-max new-min))))
                     (when (plusp added)
                       (note :minor :optional-added "Optional parameter~P added: ~{~A~^, ~}."
                             added (last (getf new :optional) added)))))))
        ;; Keyword arguments.
        (cond ((and (eq old-tail :keys) (eq new-tail :none))
               (note :major :keys-removed "&KEY section removed."))
              ((and (eq old-tail :none) (eq new-tail :keys))
               (note :minor :keys-added "&KEY section added~@[: ~{~A~^, ~}~]."
                     (names (getf new :keys))))
              ((and (eq old-tail :keys) (eq new-tail :keys))
               (let ((old-keys (getf old :keys)) (new-keys (getf new :keys))
                     (old-open (getf old :allow-other-keys))
                     (new-open (getf new :allow-other-keys)))
                 (unless new-open
                   (when old-open
                     (note :major :allow-other-keys-removed "&ALLOW-OTHER-KEYS removed."))
                   (let ((gone (set-difference old-keys new-keys :test #'string=)))
                     (when gone
                       (note :major :key-removed "Keyword parameter~P removed: ~{~A~^, ~}."
                             (length gone) (names gone)))))
                 (let ((added (set-difference new-keys old-keys :test #'string=)))
                   (when added
                     (note :minor :key-added "Keyword parameter~P added: ~{~A~^, ~}."
                           (length added) (names added))))
                 (when (and new-open (not old-open))
                   (note :minor :allow-other-keys-added "&ALLOW-OTHER-KEYS added.")))))))
    (nreverse changes)))
