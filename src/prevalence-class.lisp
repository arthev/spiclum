(in-package :spiclum)

(defclass prevalence-class (standard-class)
  ()
  (:documentation "Meta-class for persistent objects using prevalence.

Prevalence-class's slot-specifiers accept :KEY and :EQUALITY args.

:KEY must be of type KEYABLE-SLOT-KEY. NIL means the slot in question is *not* used as an index. :UNIQUE means it's a unique key (for all subclasses that share the slot definition). :INDEX means the slot is used for indexing without any uniqueness restraint. :CLASS-UNIQUE means the slot is a unique key, but the uniqueness restraint applies at the level of each direct class, hence different subclasses can each have an instance wih a particular unique value for the slot.

:EQUALITY must be one of the hash-table test functions."))

;;;; 0. Boilerplate

(defmethod c2mop:direct-slot-definition-class ((class prevalence-class)
                                               &rest initargs)
  "Efficiency here could possibly be increased by checking whether
   a normal slot would suffice, by analyzing INITARGS. Complicates
   both this method and COMPUTE-EFFECTIVE-SLOT-DEFINITION, however."
  (declare (ignore initargs))
  (find-class 'keyable-direct-slot))

(defmethod c2mop:effective-slot-definition-class ((class prevalence-class)
                                                  &rest initargs)
  "Efficiency here could possibly be increased by checking whether
   a normal slot would suffice, by analyzing INITARGS. Complicates
   both this method and COMPUTE-EFFECTIVE-SLOT-DEFINITION, however."
  (declare (ignore initargs))
  (find-class 'keyable-effective-slot))

(defmethod c2mop:compute-effective-slot-definition ((class prevalence-class)
                                                    slot-name
                                                    direct-slot-definitions)
  "As for STANDARD-CLASS, but also sets KEY slot of EFFECTIVE-SLOT-DEFINITION"
  (let* ((normal-slot (call-next-method))
         (equality-arg (equality (car direct-slot-definitions)))
         (equality-fn (cond ((functionp equality-arg)
                             equality-arg)
                            ;; Presumably '#'eqtype
                            ((listp equality-arg)
                             (symbol-function (cadr equality-arg)))
                            (t (error "Can't recognise equality-arg: ~S"
                                      equality-arg)))))
    (setf (key normal-slot) (key (car direct-slot-definitions))
          (equality normal-slot) equality-fn)
    normal-slot))

(defmethod c2mop:validate-superclass ((class prevalence-class)
                                      (superclass standard-class))
  "Allow prevalence-classes to inherit from PREVALENCE-OBJECT and code-owned
STANDARD-CLASS mixins (custom non-PREVALENCE-CLASS metaclasses are not
validated)."
  t)

;;;; 1. Prevalencing actions specializing on prevalence-class

(defgeneric acceptable-persistent-slot-value-type-p (value)
  (:documentation "Is VALUE an acceptable slot-value?

The default method checks for an applicable SERIALIZE-OBJECT method."))

(defmethod acceptable-persistent-slot-value-type-p (value)
  (c2mop:compute-applicable-methods-using-classes
   #'serialize-object
   (list (class-of value))))

(defmethod acceptable-persistent-slot-value-type-p ((thunk thunk))
  *loading-world-p*)

(defmethod c2mop:slot-makunbound-using-class ((class prevalence-class)
                                              object
                                              slotd)
  (multiple-value-bind (old-value slot-boundp)
      (guarded-slot-value object (c2mop:slot-definition-name slotd))
    (prog1 (call-next-method)
      (when slot-boundp
        (prevalence-remove-class-slot class slotd old-value object))
      (key-args (class object slotd) serialize :slot-makunbound-using-class))))

(defmethod (setf c2mop:slot-value-using-class) :around (new-value
                                                        (class prevalence-class)
                                                        instance
                                                        slotd)
  "SETFs the NEW-VALUE of INSTANCE for SLOTD, as a transaction.

Must atomatically update indexes and persist as appropriate."
  (assert (acceptable-persistent-slot-value-type-p new-value))
  (multiple-value-bind (old-value slot-boundp)
      (guarded-slot-value instance (c2mop:slot-definition-name slotd))
    (let (;; CLHS specifies that SETF may return multiple values
          (results (multiple-value-list (call-next-method))))
      (with-recursive-locks (prevalence-slot-locks class (list slotd))
        (as-transaction
            ((:do (when slot-boundp
                    (prevalence-remove-class-slot class slotd old-value instance))
              :undo (if slot-boundp
                        (progn (call-next-method old-value class instance slotd)
                               (prevalence-insert-class-slot class slotd old-value instance))
                        (slot-makunbound instance (c2mop:slot-definition-name slotd))))
             (:do (prevalence-insert-class-slot class slotd new-value instance)
              :undo (prevalence-remove-class-slot class slotd new-value instance)))
          (key-args (new-value class instance slotd) serialize :setf-slot-value-using-class)
          (values-list results))))))

(defmethod make-instance ((class prevalence-class) &rest initargs &key)
  "Makes the instance and inserts into the prevalence system as a transaction.

If the transaction fails, remove it and return an error.
Thus, zero references to the object."
  (declare (ignorable class initargs))
  (register-persistent-instance
   (with-ignored-prevalence (call-next-method))))

(defvar *suppress-redefined-instance-methods-p* nil
  "When true during transaction rollback, UPDATE-INSTANCE-FOR-REDEFINED-CLASS
skips CALL-NEXT-METHOD so obsolete wrappers upgrade without re-running failing
initforms or user migration methods.")

(defun eagerly-update-instances (instances)
  "Force CLOS obsolete-instance conversion on INSTANCES after class redefinition.

Note: MAKE-INSTANCES-OBSOLETE only initiates obsoletion and is called by PCL
mid-%UPDATE-SLOTS *before* the new CLASS-SLOTS/wrapper layout is installed on
CLASS or propagated to subclasses. Eagerly touching slots must therefore happen
after ENSURE-CLASS-USING-CLASS (REINITIALIZE-INSTANCE on the class metaobject)
returns, and in its own AS-TRANSACTION step so a failing :initform or
UPDATE-INSTANCE-FOR-REDEFINED-CLASS rolls back the class redefinition."
  (dolist (instance instances)
    (let ((class (class-of instance)))
      (unless (c2mop:class-finalized-p class)
        (c2mop:finalize-inheritance class)))
    (slot-values instance)))

(defmethod c2mop:ensure-class-using-metaclass
    ((metaclass prevalence-class) (class null) name &rest args &key)
  (prog1 (call-next-method)
    (unless (eq name 'prevalence-object)
      (if (not *prevalence-system*)
          (register-initial-class-definition name args)
          (progn
            (register-last-class-definition name args)
            (key-args (name args) serialize :ensure-class-using-metaclass))))))

(defmethod c2mop:ensure-class-using-metaclass
    ((metaclass prevalence-class) (class standard-class) name &rest args &key &allow-other-keys)
  (cond ((eq name 'prevalence-object)
         (call-next-method))
        ((not *prevalence-system*)
         (prog1 (call-next-method)
           (register-initial-class-definition name args)))
        (t
         (with-recursive-locks (reduce #'union
                                       (mapcar #'all-prevalence-slot-locks-for
                                               (all-subclasses class))
                                       :initial-value nil)
           (let* ((instances (find-all class))
                  (slot->value-maps (mapcar #'slot->value-map instances)))
             (as-transaction
                 ((:do (prevalence-remove-instances instances)
                   :undo (prevalence-insert-instances instances))
                  ;; CLASS (being non-nil) should be the return value of CALL-NEXT-METHOD
                  (:do (with-ignored-prevalence (call-next-method))
                   :undo (with-ignored-prevalence
                           (let ((*suppress-redefined-instance-methods-p* t))
                             (apply #'call-next-method metaclass class
                                    (last-class-definition name))
                             (eagerly-update-instances instances)
                             (mapc #'update-instance-for-slot->value-map
                                   instances slot->value-maps))))
                  ;; Force obsolete-instance conversion only after CALL-NEXT-METHOD
                  ;; has finished installing the new slot layouts on CLASS and subclasses.
                  (:do (with-ignored-prevalence
                         (eagerly-update-instances instances))
                   :undo nil)
                  (:do (prevalence-insert-instances instances)
                   :undo (prevalence-remove-instances instances)))
               (key-args (name args) serialize :ensure-class-using-metaclass)
               (register-last-class-definition name args)
               class))))))

(defmethod make-instances-obsolete :around ((class prevalence-class))
  "Transactionally eagerly updates affected instances on standalone calls.

Calls originating inside ENSURE-CLASS-USING-METACLASS run under
WITH-IGNORED-PREVALENCE (*PREVALENCING-P* NIL) mid-%UPDATE-SLOTS and delegate
straight to CALL-NEXT-METHOD; standalone user calls run against finalized slot
layouts and persist resulting per-instance slot diffs as an expanded log
transaction."
  (if (not (and *prevalence-system* *prevalencing-p*))
      (call-next-method)
      (with-recursive-locks (reduce #'union
                                    (mapcar #'all-prevalence-slot-locks-for
                                            (all-subclasses class))
                                    :initial-value nil)
        (let* ((instances (find-all class))
               (slot->value-maps (mapcar #'slot->value-map instances))
               result)
          (as-transaction
              ((:do (prevalence-remove-instances instances)
                :undo (prevalence-insert-instances instances))
               (:do (setf result (with-ignored-prevalence (call-next-method)))
                :undo (with-ignored-prevalence
                        (let ((*suppress-redefined-instance-methods-p* t))
                          (eagerly-update-instances instances)
                          (mapc #'update-instance-for-slot->value-map
                                instances slot->value-maps))))
               (:do (with-ignored-prevalence
                      (eagerly-update-instances instances))
                :undo nil)
               (:do (prevalence-insert-instances instances)
                :undo (prevalence-remove-instances instances)))
            (key-args (class instances slot->value-maps)
                      serialize :make-instances-obsolete)
            result)))))
