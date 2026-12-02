(in-package :spiclum)

;;;; 0. Basic definitions

(defclass keyable-slot (c2mop:standard-slot-definition)
  ((key
    :initarg :key
    :accessor key
    :initform nil
    :documentation
    "Specifies whether a slot is a key. See KEYABLE-SLOT-KEY.")
   (equality
    :initarg :equality
    :accessor equality
    :initform #'eql
    :documentation
    "Specifies how to compare the slot values for equality.
    Used for indexing/keying by the prevalence system.")))

(defun %member-of-legal-keyable-slot-key-values (x)
  (member x '(nil :unique :class-unique :index)))

(deftype keyable-slot-key ()
  '(satisfies %member-of-legal-keyable-slot-key-values))

(defclass keyable-direct-slot (keyable-slot
                               c2mop:standard-direct-slot-definition)
  ())

(defclass keyable-effective-slot (keyable-slot
                                  c2mop:standard-effective-slot-definition)
  ())

(defmethod initialize-instance :before ((slot keyable-slot) &key key allocation &allow-other-keys)
  "Sanity checks KEY.

Methods on INITIALIZE-INSTANCE suffice here because AMOP specifies that
portable programs must not define methods on SHARED-INITIALIZE or
REINITIALIZE-INSTANCE for slot definition metaobjects."
  (check-type key keyable-slot-key)
  (assert (not (and (eq :class allocation) key))))

(defun strip-thunk-type (type)
  "If TYPE is a (OR <type> THUNK) wrapper added by KEYABLE-EFFECTIVE-SLOT,
return the underlying <type>; otherwise return TYPE unchanged."
  (if (and (consp type)
           (eq (car type) 'or)
           (equal (cddr type) '(thunk)))
      (second type)
      type))

(defmethod initialize-instance :around ((slot keyable-effective-slot)
                                        &rest initargs
                                        &key (type t) &allow-other-keys)
  (if (member type '(t thunk))
      (call-next-method)
      (apply #'call-next-method slot
             :type `(or ,type thunk)
             (remove-properties '(:type) initargs))))

;; 1. To enable a persistent object to also inherit from non-persistent ones...

(defmethod key (c2mop:standard-direct-slot-definition)
  nil)

(defmethod equality (c2mop:standard-direct-slot-definition)
  #'eql)

(defun compute-slot-diff-against-slot->value-map (instance map)
  "Returns list of slotds that differ between INSTANCE and MAP, by slot equality fns."
  (remove-if
   (lambda (slotd)
     (let ((slot-name (c2mop:slot-definition-name slotd)))
       (multiple-value-bind (value present-p)
           (gethash slot-name map)
         (multiple-value-bind (slot-value boundp)
             (guarded-slot-value instance slot-name)
           (or (not (or present-p boundp))
               (and present-p boundp
                    (funcall (equality slotd) value slot-value)))))))
   (c2mop:class-slots (class-of instance))))
