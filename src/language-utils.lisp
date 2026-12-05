(in-package :spiclum)

;;;; -1. assorted lisp utils

(defun windows-p ()
  (string= "Win32" (software-type)))

(defmacro prog1-let ((var form) &body body)
  `(let ((,var ,form))
     (prog1 ,var ,@body)))

(defun hash-keys (ht)
  "Returns a list of the keys of HT."
  (loop for key being the hash-keys of ht collect key))

(defun mklist (obj)
  (if (listp obj) obj (list obj)))

(defmacro lwhen ((var pred) &body body)
  "let-when. Bind VAR to val of PRED within body."
  `(let ((,var ,pred))
     (when ,var
       ,@body)))

(defun mapappend (fn &rest seqs)
  (apply #'append (apply #'mapcar fn seqs)))

(defun rfix (fn &rest args)
  "Do a partial function application,
   by fixing the rightmost args as ARGS."
  (lambda (&rest more-args)
    (apply fn (append more-args args))))

(defun lfix (fn &rest args)
  "Do a partial function application,
   by fixing the leftmost args as ARGS."
  (lambda (&rest more-args)
    (apply fn (append args more-args))))

(defun keywordify (arg)
  (intern (ctypecase arg
            (string arg)
            (symbol (symbol-name arg)))
          :keyword))

(defun ignore-args (fn)
  (lambda (&rest args)
    (declare (ignore args))
    (funcall fn)))

(defmacro lif ((var pred) consequent alternative)
  "let-if. Bind VAR to the value of PRED within body."
  `(let ((,var ,pred))
     (if ,var
         ,consequent
         ,alternative)))

(defmacro orf (location value)
  ;; This should be implemented with get-setf-expansion.
  ;; See: http://clhs.lisp.se/Body/f_get_se.htm
  ;; and http://clhs.lisp.se/Body/05_aab.htm
  `(or ,location
       (setf ,location ,value)))

(defun mklist-of-lists (list)
  (if (listp (car list))
      list
      (list list)))

(defun replace-property (property value plist)
  (loop for (prop val) on plist by #'cddr
        if (eq prop property)
          collect property and collect value
        else
          collect prop and collect val))

(defun remove-properties (properties plist)
  (loop for (prop val) on plist by #'cddr
        unless (find prop properties)
          collect prop and collect val))

(define-modify-macro prependf (head)
  (lambda (tail head)
    (append head tail))
  "See https://stackoverflow.com/questions/17908564/what-is-to-append-as-push-is-to-cons-in-lisp")

(defun flatten (tree)
  (if (atom tree)
      (mklist tree)
      (append (flatten (car tree)) (flatten (cdr tree)))))

(defun singlep (obj)
  (and (consp obj) (not (cdr obj))))

;;;; 0. :bordeaux-threads utils

(defun lock-name (lock)
  "Access the name of a lock. :bordeaux-threads doesn't support this."
  #+sbcl
  (sb-thread:mutex-name lock)
  #-sbcl
  (error "Not implemented"))

(defmacro with-recursive-locks (locks &body body)
  "Grab LOCKS (potentially recursively) in alphabetical order, execute BODY."
  `(call-with-recursive-locks
    (sort ,locks #'string< :key #'lock-name)
    (lambda () ,@body)))

(defun call-with-recursive-locks (locks body)
  "Function seam for WITH-RECURSIVE-LOCKS.

Usage of bt:with-recursive-lock-held probably inefficient
compared with bt:acquire-recursive-lock. But :bordeaux-threads
don't support that for SBCL."
  (if (endp locks)
      (funcall body)
      (bt:with-recursive-lock-held ((car locks))
        (call-with-recursive-locks (cdr locks) body))))

;;;; 1. CLOS/MOP utils

(defun safe-slot-value (obj slot)
  (handler-case (slot-value obj slot)
    (unbound-slot (c)
      (declare (ignore c))
      nil)))

(defun slot-values (obj)
  (mapcar (lfix #'safe-slot-value obj)
          (slot-names obj)))

(defun slot-names (obj)
  "Returns a list of the names of the slots of OBJ."
  (mapcar #'closer-mop:slot-definition-name
          (closer-mop:class-slots (class-of obj))))

(defmacro do-bound-slots ((slot-var instance
                           &key
                             (slots nil slots-supplied-p)
                             (value (gensym) value-supplied-p)
                             (name (gensym)))
                          &body body)
  (let ((slots (if slots-supplied-p
                   slots
                   `(c2mop:class-slots (class-of ,instance)))))
    `(dolist (,slot-var ,slots)
       (let ((,name (c2mop:slot-definition-name ,slot-var)))
         (when (slot-boundp ,instance ,name)
           (let ((,value ,(if value-supplied-p
                              `(slot-value ,instance ,name)
                              nil)))
             ,@body))))))

(defun slot-by-name (class name)
  (unless (c2mop:class-finalized-p class)
    (c2mop:finalize-inheritance class))
  (find name (c2mop:class-slots class) :key #'c2mop:slot-definition-name))

(defun slot->value-map (instance)
  "Hash-table of slot-names->values. Unbound slots aren't keyed."
  (prog1-let (hash-table (make-hash-table))
    (do-bound-slots (slotd instance :value slot-value :name slot-name)
      (setf (gethash slot-name hash-table) slot-value))))

(defun update-instance-for-slot->value-map (instance map)
  "Update all of INSTANCE's slot values to match MAP."
  (assert (subsetp (hash-keys map) (slot-names instance)))
  (dolist (slotd (c2mop:class-slots (class-of instance)))
    (let ((slot-name (c2mop:slot-definition-name slotd)))
      (multiple-value-bind (value present-p)
          (gethash slot-name map)
        (if present-p
            (setf (slot-value instance slot-name) value)
            (slot-makunbound instance slot-name))))))

(defun guarded-slot-value (instance slot-name)
  "Like SLOT-VALUE: doesn't error; secondary value indicates whether the slot is bound."
  (if (slot-boundp instance slot-name)
      (values (slot-value instance slot-name) t)
      (values nil nil)))

(defun all-subclasses (class)
  (let ((visited (make-hash-table :test #'eq))
        (result nil))
    (labels ((visit (c)
               (unless (gethash c visited)
                 (setf (gethash c visited) t)
                 (push c result)
                 (mapc #'visit (c2mop:class-direct-subclasses c)))))
      (visit class))
    (nreverse result)))


(defun find-slot-defining-class (class slotd)
  "Find the most specific slot-defining-class by
   searching through CLASS's precedence list until
   the first hit for a direct-slot-definition."
  (check-type slotd c2mop:standard-slot-definition)
  (find-if (rfix #'class-defines-slot-p slotd)
           (c2mop:class-precedence-list class)))

(defun class-defines-slot-p (class slotd)
  (find-if (rfix #'slot-name-equivalence slotd)
           (c2mop:class-direct-slots class)))

(defun slot-name-equivalence (&rest slots)
  (reduce #'eq slots :key #'c2mop:slot-definition-name))

;;;; 2. CLOS/MOP extensions

;; Let's hack the desired symbol for now
(eval-when (:compile-toplevel :load-toplevel :execute)
  (intern "ENSURE-CLASS-USING-METACLASS" 'c2mop)
  (export (find-symbol "ENSURE-CLASS-USING-METACLASS" 'c2mop) 'c2mop)
  (intern "*%ECUC-METHOD*" 'c2mop)
  (export (find-symbol "*%ECUC-METHOD*" 'c2mop) 'c2mop))

(defvar c2mop:*%ecuc-method* nil
  "This holds the next ensure-class-using-class method for use with the
ensure-class-using-metaclass modification of the MOP. Internal implementation detail.")

(defgeneric c2mop:ensure-class-using-metaclass
    (metaclass class name
     &key &allow-other-keys)
  (:documentation "Extend the MOP since ENSURE-CLASS-USING-CLASS doesn't allow specializing on the metaclass.

METACLASS is a prototype of the metaclass."))

(defmethod c2mop:ensure-class-using-class :around
    (class name &rest args &key (metaclass 'standard-class) &allow-other-keys)
  (assert (or (symbolp metaclass) (c2mop:classp metaclass)))
  (let ((metaclass (if (symbolp metaclass) (find-class metaclass) metaclass))
        (c2mop:*%ecuc-method*
          (lambda (class name &rest internal-args &key &allow-other-keys)
            (apply #'call-next-method
                   class
                   name
                   :metaclass metaclass
                   ;; And, so we'll capture implementation-specific extras:
                   (append internal-args args)))))
    (apply #'c2mop:ensure-class-using-metaclass (c2mop:class-prototype metaclass) class name args)))

(defmethod c2mop:ensure-class-using-metaclass
    (metaclass class name
     &rest args &key &allow-other-keys)
  (apply c2mop:*%ecuc-method*
         class
         name
         args))

;;;; 3. Miscellaneous utils

(defmacro as-transaction (actions &body body)
  "Treats ACTIONS like a transaction in attempting to rollback if something goes awry.

ACTIONS is a list of lists on form (:do [form] :undo [form]),
where the :do forms get evaluated in turn. If there's a non-local
exit from AS-TRANSACTION during the evaluation of the :do forms,
the :undo forms get evaluated - starting from the one matching
the last :do form that completed, and going 'up' through ACTIONS,
:undo-ing the most recent :do form to complete first, then the
second-most recent, and so forth.

BODY is whatever to do once the ACTIONS have been carried out.
Non-local exits from BODY do not trigger rollback as above."
  (let* ((gensyms (mapcar (ignore-args #'gensym) actions))
         (success-sym (gensym "success"))
         (dos-and-flags (mapappend (lambda (action gensym)
                                     `(,(getf action :do)
                                       (setf ,gensym t)))
                                   actions gensyms))
         (undos-in-whens (mapcar (lambda (action gensym)
                                   `(when ,gensym ,(getf action :undo)))
                                 (reverse actions) (reverse gensyms))))
    `(let ,`(,@gensyms ,success-sym)
       (unwind-protect
            (progn
              ,@dos-and-flags
              (setf ,success-sym t)
              (handler-bind ((error (lambda (e)
                                      (declare (ignore e))
                                      (setf ,success-sym nil))))
                ,@body))
         (unless ,success-sym
           ,@undos-in-whens)))))

(defparameter +ansi-timestamp-format+
  '((:year 4) #\- (:month 2) #\- (:day 2) #\Space
    (:hour 2) #\: (:min 2) #\: (:sec 2) #\- (:nsec 9))
  "UTC timestamp format with 9-digit nanosecond suffix (safe across pathname-name/pathname-type).")

(defun ANSI-time (&optional (timestamp (local-time:now)))
  "Format TIMESTAMP (a LOCAL-TIME:TIMESTAMP, or universal-time integer)
in UTC as \"YYYY-MM-DD HH:MM:SS-NNNNNNNNN\"."
  (let ((ts (etypecase timestamp
              (local-time:timestamp timestamp)
              (integer (local-time:universal-to-timestamp timestamp)))))
    (local-time:format-timestring nil ts
                                  :format +ansi-timestamp-format+
                                  :timezone local-time:+utc-zone+)))

(defun list-directory-for-type (directory-pathname type)
  (remove-if (complement (lfix #'string= type))
             (uiop/filesystem:directory-files directory-pathname)
             :key #'pathname-type))

(defmacro key-args ((&rest key-args) &rest call)
  "For cases where calls look like e.g. (fn a1 ... an :k1 k1 ... :kn kn).

Now you can just (key-args (k1 k2 ... kn) a1 ... an) instead!"
  (let ((canonicalized (mapappend #'list
                                  (mapcar #'keywordify key-args)
                                  key-args)))
    (append call canonicalized)))
