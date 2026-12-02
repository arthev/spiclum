(in-package :spiclum)

(5am:def-suite :prevalence.unit.mop-methods :in :prevalence.unit)

(5am:in-suite :prevalence.unit.mop-methods)

(5am:test :find-slot-defining-class-finds-expected-classes
  (destructuring-bind (top left right bottom) (hierarchy)
    (flet ((check-findings (slot-defining-class slot-name expected)
             (declare (ignore slot-defining-class))
             (5am:is (equal expected
                            (mapcar (lambda (class)
                                      (let ((slotd (slot-by-name class slot-name)))
                                        (when slotd
                                          (find-slot-defining-class class slotd))))
                                    (hierarchy))))))
      (check-findings top    'pu-top   (list top  top   top   top))
      (check-findings top    'i-top    (list top  top   top   top))
      (check-findings top    'cu-top   (list top  top   top   top))
      (check-findings top    'nil-top  (list top  top   top   top))
      (check-findings left   'pu-left  (list nil  left  nil   left))
      (check-findings left   'middle   (list nil  left  right left))
      (check-findings right  'pu-right (list nil  nil   right right))
      (check-findings right  'middle   (list nil  left  right left))
      (check-findings bottom 'i-bottom (list nil  nil   nil   bottom)))))

(5am:test :prevalence-slot-locks-finds-locks-with-expected-names
  (let* ((*prevalence-system* (test-prevalence-system))
         (bottom (find-class 'bottom)))
    (destructuring-bind (pu-top-lock middle-lock i-bottom-lock)
        (prevalence-slot-locks bottom (mapcar (lfix #'slot-by-name bottom)
                                              '(pu-top middle i-bottom)))
      (5am:is-true (search "TOP PU-TOP"      (lock-name pu-top-lock)))
      (5am:is-true (search "LEFT MIDDLE"     (lock-name middle-lock)))
      (5am:is-true (search "BOTTOM I-BOTTOM" (lock-name i-bottom-lock))))))

(5am:test :prevalence-lookup-class-slot-locates-expected-object
  (with-fixture-system (sample-bottom-1 sample-bottom-2)
    (check-lookup-finds-object sample-bottom-1)
    (check-lookup-finds-object sample-bottom-2)))

(5am:test :setfing-index-keyable-slot-updates-lookups-as-expected
  (with-fixture-system (sb1 sb2)
    (let ((*persisting-p* nil)
          (bottom (find-class 'bottom)))
      (setf (i-bottom sb1) 6)
      (5am:is-true (member sb1
                           (prevalence-lookup-class-slot
                            bottom (slot-by-name bottom 'i-bottom) 6))
                   "sb1 not found under 6 after (setf (i-bottom sb1) 6)")
      (5am:is-true (member sb2
                           (prevalence-lookup-class-slot
                            bottom (slot-by-name bottom 'i-bottom) 5))
                   "sb2 not remaining under 5 after (setf (i-bottom sb1) 6)")
      (5am:is-false (member sb1
                            (prevalence-lookup-class-slot
                             bottom (slot-by-name bottom 'i-bottom) 5))
                    "sb1 remains under 5 after (setf (i-bottom sb1) 6)")
      (setf (i-bottom sb2) 6)
      (5am:is-true (member sb2
                           (prevalence-lookup-class-slot
                            bottom (slot-by-name bottom 'i-bottom) 6))
                   "sb2 not found under 6 after (setf (i-bottom sb2) 6)")
      (5am:is-true (member sb1
                           (prevalence-lookup-class-slot
                            bottom (slot-by-name bottom 'i-bottom) 6))
                   "sb2 not remaining under 6 after (setf (i-bottom sb2) 6)")
      (5am:is-false (member sb2
                            (prevalence-lookup-class-slot
                             bottom (slot-by-name bottom 'i-bottom) 5))
                    "sb2 remains under 5 after (setf (i-bottom sb2) 6)")
      (5am:is (equal '(6)
                     (hash-keys (prevalence-lookup-store 'bottom 'i-bottom)))
              "emptied :index key 5 was not removed from lookup store"))))

(5am:test :setfing-class-unique-keyable-slot-updates-lookups-as-expected
  (with-fixture-system (sb1 _)
    (let ((*persisting-p* nil)
          (bottom (find-class 'bottom)))
      (setf (cu-top sb1) 'big-oof)
      (5am:is-true (eq sb1 (prevalence-lookup-class-slot
                            bottom (slot-by-name bottom 'cu-top) 'big-oof))
                   "sb1 not found under 'big-oof after (setf (cu-top sb1) 'big-oof)")
      (5am:is-false (prevalence-lookup-class-slot
                     bottom (slot-by-name bottom 'cu-top) 'hmm)
                    "something found under 'hmm after (setf (cu-top sb1) 'big-oof)"))))

(5am:test :setfing-precedence-unique-keyable-slot-updates-lookups-as-expected
  (with-fixture-system (sb1 _)
    (let ((*persisting-p* nil)
          (top (find-class 'top)))
      (setf (pu-top sb1) "didgeridoo")
      (5am:is-true (eq sb1 (prevalence-lookup-class-slot
                            top (slot-by-name top 'pu-top) "didgeridoo"))
                   "sb1 not found under \"didgeridoo\" after (setf (pu-top sb1) \"didgeridoo\")")
      (5am:is-false (prevalence-lookup-class-slot
                     top (slot-by-name top 'pu-top) "top")
                    "something found under \"top\" after (setf (pu-top sb1) \"didgeridoo\")"))))

(5am:test :setfing-unique-keyable-slot-throws-appropriate-error1
  (with-fixture-system (sb1 _)
    (let ((*persisting-p* nil))
      (handler-case
          (progn
            (setf (cu-top sb1) 'nei)
            (5am:fail "(setf (cu-top sb1) 'nei) didn't throw expected error!"))
        (non-unique-unique-keys ()
          (5am:pass "(setf (cu-top sb1) 'nei) threw appropriate error, as expected")))
      (handler-case
          (progn
            (setf (pu-top sb1) "tip")
            (5am:fail "(setf (pu-top sb1) \"tip\") didn't throw expected error!"))
        (non-unique-unique-keys ()
          (5am:pass "(setf (pu-top sb1) \"tip\") threw appropriate error, as expected"))))))

(5am:test :setf-to-equality-value-as-before-does-not-interfere
  (with-fixture-system (sb1 _)
    (let ((*persisting-p* nil))
      (dolist (slotd (c2mop:class-slots (class-of sb1)))
        (setf (slot-value sb1 (c2mop:slot-definition-name slotd))
              (slot-value sb1 (c2mop:slot-definition-name slotd))))
      (check-lookup-finds-object sb1))))

(5am:test :make-instance-correctly-inserts-into-prevalence-system
  (with-fixture-system (_1 _2)
    (let* ((*persisting-p* nil)
           (plist *sample-bottom-unoccupied-plist*)
           (bottom (apply #'make-instance 'bottom plist)))
      (check-lookup-finds-object bottom))))

(5am:test :make-instance-with-occupied-values-throws-appropriate-error
  'todo)

(5am:test :reinitialize-instance-correctly-updates-lookups
  (with-fixture-system (sb _)
    (flet ((slot->value-map (obj)
             (mapcar (lambda (slotd)
                       (cons slotd (slot-value sb (c2mop:slot-definition-name slotd))))
                     (c2mop:class-slots (class-of obj)))))
      (let* ((*persisting-p* nil)
             (old-values (slot->value-map sb)))
        (apply #'reinitialize-instance sb (nthcdr 4 *sample-bottom-unoccupied-plist*))
        (5am:is-false (equalp old-values
                              (slot->value-map sb)))
        (check-lookup-finds-object sb)

        (dolist (slotd->value old-values)
          (destructuring-bind (slotd . value) slotd->value
            (when (and (key slotd)
                       (not (funcall (equality slotd)
                                     value
                                     (slot-value sb (c2mop:slot-definition-name slotd)))))
              (5am:is-false (check-lookup-finds-object-slotd-value-p sb slotd value)))))))))

;; Three tests for change-class: One to make sure can be found in appropriate new lookups

(5am:test :change-class-correctly-updates-lookups
  (destructuring-bind (top left right bottom) (hierarchy)
    (declare (ignorable top right bottom))
    (let* ((*prevalence-system* (test-prevalence-system))
           (obj (make-instance 'left :pu-left "initial-pu-left" :middle 'tja :pu-top 5
                                     :i-top 19.0d0 :cu-top 'well :nil-top "didgeridoo"))
           (class/slotd/value-map (list (list (find-slot-defining-class left (slot-by-name left 'pu-left))
                                              (slot-by-name left 'pu-left)
                                              (slot-value obj 'pu-left))
                                        (list (find-slot-defining-class left (slot-by-name left 'middle))
                                              (slot-by-name left 'middle)
                                              (slot-value obj 'middle)))))
      (check-lookup-finds-object obj)
      (change-class obj 'right :pu-right "initial-pu-right")
      (check-lookup-finds-object obj)
      (dolist (mapping class/slotd/value-map)
        (5am:is-false (apply #'prevalence-lookup-class-slot mapping))))))


(5am:test :change-class-correctly-restores-instance-on-error
  (destructuring-bind (top left right bottom) (hierarchy)
    (declare (ignorable top bottom))
    (let* ((*prevalence-system* (test-prevalence-system))
           (left-obj  (make-instance 'left  :pu-left  "leftie" :middle 'tja))
           (right-obj (make-instance 'right :pu-right "right"  :middle 'tja)))
      (handler-case
          (progn (change-class left-obj 'right :middle 'tja)
                 (5am:fail "change-class call didn't throw expected error"))
        (error (error)
          (5am:is (eq 'non-unique-unique-keys
                      (type-of error)))
          (5am:is (eq right-obj
                      (prevalence-lookup-class-slot right (slot-by-name right 'middle) 'tja)))
          (5am:is (eq left-obj
                      (prevalence-lookup-class-slot left (slot-by-name left 'middle) 'tja)))
          (5am:is (eq left-obj
                      (prevalence-lookup-class-slot left (slot-by-name left 'pu-left) "leftie"))))))))

;;;; Let's test class (re)definition

(5am:test :class-definition-registers-in-prevalence-system
  (let ((*prevalence-system* (test-prevalence-system)))
    (ignore-errors (setf (find-class 'class-definition-test-class) nil))
    (5am:is (null (set-exclusive-or
                   '(top left right bottom)
                   (hash-keys (class-definition-store *prevalence-system*)))))
    (eval '(defpclass class-definition-test-class ()
            (a b c)))
    (5am:is (null (set-exclusive-or
                   '(top left right bottom class-definition-test-class)
                   (hash-keys (class-definition-store *prevalence-system*)))))
    (destructuring-bind (name &key direct-slots &allow-other-keys)
        (gethash 'class-definition-test-class (class-definition-store *prevalence-system*))
      (declare (ignorable name))
      (5am:is (null (set-exclusive-or
                     '(a b c)
                     (mapcar (rfix #'getf :name) direct-slots)))))
    (eval '(defpclass class-definition-test-class ()
            (a b c d e)))
    (destructuring-bind (name &key direct-slots &allow-other-keys)
        (gethash 'class-definition-test-class (class-definition-store *prevalence-system*))
      (declare (ignorable name))
      (5am:is (null (set-exclusive-or
                     '(a b c d e)
                     (mapcar (rfix #'getf :name) direct-slots)))))))

(5am:test :class-definition-updates-object-store-indexes
  (let ((*prevalence-system* (test-prevalence-system)))
    (ignore-errors (setf (find-class 'class-definition-test-class) nil))
    (5am:is (null (set-exclusive-or
                   '(top left right bottom)
                   (hash-keys (class-definition-store *prevalence-system*)))))
    (eval '(defpclass class-definition-test-class ()
            ((a :initarg :a :key :index :equality #'equalp)
             (b :initarg :b :key :unique :equality #'equalp)
             (c :initarg :c :key :class-unique :equality #'equalp))))
    (let* ((class (find-class 'class-definition-test-class))
           (instance (make-instance 'class-definition-test-class
                                    :a :a :b :b :c :c))
           (a-slot (slot-by-name class 'a)))
      (check-lookup-finds-object instance)
      (eval '(defpclass class-definition-test-class ()
              ((b :initarg :b :key :unique :equality #'equalp)
               (c :initarg :c :key :class-unique :equality #'equalp)
               (oof :initarg :oof :key :index :equality #'equalp))))
      (5am:is-false (slot-boundp instance 'oof))
      (check-lookup-finds-object instance)
      (5am:is (null (prevalence-lookup-class-slot
                     class a-slot :a))))))


(5am:test :class-definition-errors-on-index-collision
  (let ((*prevalence-system* (test-prevalence-system)))
    (ignore-errors (setf (find-class 'class-definition-test-class) nil))
    (5am:is (null (set-exclusive-or
                   '(top left right bottom)
                   (hash-keys (class-definition-store *prevalence-system*)))))
    (eval '(defpclass class-definition-test-class ()
            ((a :initarg :a))))
    (5am:is (null (set-exclusive-or
                   '(top left right bottom class-definition-test-class)
                   (hash-keys (class-definition-store *prevalence-system*)))))
    (let ((i1 (make-instance 'class-definition-test-class :a 5))
          (i2 (make-instance 'class-definition-test-class :a 5))
          (the-class (find-class 'class-definition-test-class)))
      (check-lookup-finds-object i1)
      (check-lookup-finds-object i2)
      (5am:is (= 2
                 (length
                  (find-all
                   (find-class 'class-definition-test-class)))))
      (handler-case
          (progn
            (eval '(defpclass class-definition-test-class ()
                    ((a :initarg :a
                        :key :unique
                        :equality #'eql))))
            (5am:fail "Expected non-unique-unique keys error, but no error happened."))
        (non-unique-unique-keys ()
          (5am:pass "class redefinition resulted in expected error.")))
      (5am:is (eq the-class
                  (find-class 'class-definition-test-class)))
      (5am:is (null (key
                     (car
                      (c2mop:class-direct-slots
                       (find-class 'class-definition-test-class))))))
      (5am:is (= 2
                 (length
                  (find-all
                   (find-class 'class-definition-test-class))))))))

(5am:test :class-redefinition-works-with-inheritance
  (let ((*prevalence-system* (test-prevalence-system)))
    (ignore-errors (setf (find-class 'a-class) nil))
    (ignore-errors (setf (find-class 'b-class) nil))
    (eval '(defpclass a-class ()
            ((a :initarg :a :key :index :equality #'equalp))))
    (eval '(defpclass b-class (a-class)
            ((b :initarg :b :key :unique :equality #'equalp))))
    (let ((original-a-definition (gethash 'a-class (class-definition-store *prevalence-system*)))
          (i1 (make-instance 'b-class :a 5 :b 2))
          (i2 (make-instance 'b-class :a 5 :b 8)))
      (check-lookup-finds-object i1)
      (check-lookup-finds-object i2)
      (5am:is (= 2
                 (length
                  (find-all
                   (find-class 'a-class)))))
      (5am:is (= 2
                 (length
                  (find-all
                   (find-class 'b-class)))))
      (handler-case
          (progn
            (eval '(defpclass a-class ()
                    ((a :initarg :a :key :unique :equality #'equalp))))
            (5am:fail "Expected non-unique-unique keys error, but no error happened."))
        (non-unique-unique-keys ()
          (5am:pass "class redefinition resulted in expected error.")))
      (5am:is (eq original-a-definition
                  (gethash 'a-class (class-definition-store *prevalence-system*))))
      (5am:is (= 2
                 (length
                  (find-all
                   (find-class 'a-class)))))
      (5am:is (= 2
                 (length
                  (find-all
                   (find-class 'b-class)))))
      (check-lookup-finds-object i1)
      (check-lookup-finds-object i2)
      (setf (slot-value i1 'a) 12)
      (eval '(defpclass a-class ()
              ((a :initarg :a :key :unique :equality #'equalp))))
      (check-lookup-finds-object i1)
      (check-lookup-finds-object i2))))

(5am:test :class-redefinition-adds-slots-to-live-instances
  (let ((*prevalence-system* (test-prevalence-system)))
    (ignore-errors (setf (find-class 'a-class) nil))
    (ignore-errors (setf (find-class 'b-class) nil))
    (eval '(defpclass a-class ()
            ((a :initarg :a :key :unique :equality #'equal))))
    (eval '(defpclass b-class (a-class)
            ((b :initarg :b :key :unique :equality #'equal))))
    (let ((p1 (make-instance 'a-class :a "p1"))
          (c1 (make-instance 'b-class :a "c1" :b "sub1")))
      ;; Adding a new indexed slot with :initform updates both direct and subclass instances
      (eval '(defpclass a-class ()
              ((a :initarg :a :key :unique :equality #'equal)
               (added :initarg :added :initform :default-tag :key :index :equality #'eq))))
      (5am:is (eq :default-tag (slot-value p1 'added)))
      (5am:is (eq :default-tag (slot-value c1 'added)))
      (5am:is (= 2 (length (query :class a-class :where (added :default-tag)))))
      (check-lookup-finds-object p1)
      (check-lookup-finds-object c1)
      ;; Adding a colliding :unique slot rolls back class layout, slots, and indexes cleanly
      (5am:signals non-unique-unique-keys
        (eval '(defpclass a-class ()
                ((a :initarg :a :key :unique :equality #'equal)
                 (added :initarg :added :initform :default-tag :key :index :equality #'eq)
                 (bad-unique :initform :same :key :unique :equality #'eq)))))
      (5am:is-false (slot-by-name (find-class 'a-class) 'bad-unique))
      (5am:is-false (slot-by-name (find-class 'b-class) 'bad-unique))
      (5am:is (eq :default-tag (slot-value p1 'added)))
      (5am:is (eq :default-tag (slot-value c1 'added)))
      (5am:is (= 2 (length (query :class a-class :where (added :default-tag)))))
      (check-lookup-finds-object p1)
      (check-lookup-finds-object c1)
      ;; An error during :initform evaluation on eager update also rolls back the class
      (5am:signals error
        (eval '(defpclass a-class ()
                ((a :initarg :a :key :unique :equality #'equal)
                 (added :initarg :added :initform :default-tag :key :index :equality #'eq)
                 (bad-init :initform (error "initform boom"))))))
      (5am:is-false (slot-by-name (find-class 'a-class) 'bad-init))
      (5am:is-false (slot-by-name (find-class 'b-class) 'bad-init))
      (check-lookup-finds-object p1)
      (check-lookup-finds-object c1))))

(defvar *test-mio-mode* :migrate)

(5am:test :standalone-make-instances-obsolete-updates-indexes-and-rolls-back
  (let ((*prevalence-system* (test-prevalence-system))
        (*test-mio-mode* :migrate))
    (remove-class-from-image 'mio-sub)
    (remove-class-from-image 'mio-base)
    (unwind-protect
         (progn
           (eval '(defpclass mio-base ()
                   ((a :initarg :a :key :unique :equality #'eql)
                    (tag :initarg :tag :key :index :equality #'eq))))
           (eval '(defpclass mio-sub (mio-base)
                   ((b :initarg :b :key :unique :equality #'equal))))
           (let ((p1 (make-instance (find-class 'mio-base) :a 1 :tag :old))
                 (p2 (make-instance (find-class 'mio-base) :a 2 :tag :old))
                 (c1 (make-instance (find-class 'mio-sub) :a 3 :tag :old :b "sub"))
                 (seen 0)
                 (uirc-calls 0)
                 (uirc-method nil))
             (setf uirc-method
                   (eval `(defmethod update-instance-for-redefined-class :after
                              ((inst mio-base) added discarded plist &key)
                            (declare (ignore added discarded plist))
                            (funcall ,(lambda () (incf uirc-calls)))
                            (ecase *test-mio-mode*
                              (:noop nil)
                              (:migrate
                               (incf (slot-value inst 'a) 100)
                               (when (typep inst 'mio-sub)
                                 (slot-makunbound inst 'tag)))
                              (:collide
                               (setf (slot-value inst 'a) :collision))
                              (:mid-loop-error
                               (if (= 1 (funcall ,(lambda () (incf seen))))
                                   (setf (slot-value inst 'a) 999)
                                   (error "mid-loop migration failure")))))))
             (unwind-protect
                  (progn
                    (5am:is (eq 'mio-base (make-instances-obsolete 'mio-base)))
                    (5am:is (= 3 uirc-calls))
                    ;; Queries find updated instances immediately without touching slot-value first
                    (5am:is (eq p1 (query :select :the :class mio-base :where (a 101))))
                    (5am:is (eq p2 (query :select :the :class mio-base :where (a 102))))
                    (5am:is (eq c1 (query :select :the :class mio-base :where (a 103))))
                    (5am:is (null (query :select :the :class mio-base :where (a 1))))
                    (5am:is (= 2 (length (query :class mio-base :where (tag :old)))))
                    (5am:is-false (slot-boundp c1 'tag))
                    (check-lookup-finds-object p1)
                    (check-lookup-finds-object p2)
                    (check-lookup-finds-object c1)
                    ;; 1. Unique collision rolls back all instances and indexes cleanly
                    (let ((*test-mio-mode* :collide))
                      (5am:signals non-unique-unique-keys
                        (make-instances-obsolete 'mio-base)))
                    (5am:is (eq p1 (query :select :the :class mio-base :where (a 101))))
                    (5am:is (eq p2 (query :select :the :class mio-base :where (a 102))))
                    (5am:is (eq c1 (query :select :the :class mio-base :where (a 103))))
                    ;; 2. Mid-loop error on instance #2 upgrades remaining obsolete wrappers
                    ;; without re-triggering the failing method and restores instance #1
                    (let ((*test-mio-mode* :mid-loop-error))
                      (setf seen 0
                            uirc-calls 0)
                      (5am:signals error
                        (make-instances-obsolete 'mio-base))
                      ;; Only #1 and #2 entered the method; #3 was upgraded under suppression
                      (5am:is (= 2 uirc-calls))
                      ;; Even while :mid-loop-error is still active, no instance remains obsolete
                      (5am:is (= 101 (slot-value p1 'a)))
                      (5am:is (= 102 (slot-value p2 'a)))
                      (5am:is (= 103 (slot-value c1 'a))))
                    ;; Subsequent reads, writes, slot-boundp, and queries must NOT re-trigger
                    ;; update-instance-for-redefined-class on any of the rolled-back instances
                    (let ((*test-mio-mode* :noop))
                      (dolist (inst (list p1 p2 c1))
                        (slot-boundp inst 'a)
                        (slot-value inst 'a)
                        (setf (slot-value inst 'tag) :rechecked)
                        (slot-value inst 'tag))
                      (5am:is (= 3 (length (query :class mio-base :where (tag :rechecked)))))
                      (5am:is (= 2 uirc-calls))
                      ;; And a subsequent explicit MIO still fires normally once per instance
                      (make-instances-obsolete 'mio-base)
                      (5am:is (= 5 uirc-calls)))
                    (5am:is (eq p1 (query :select :the :class mio-base :where (a 101))))
                    (5am:is (eq p2 (query :select :the :class mio-base :where (a 102))))
                    (5am:is (eq c1 (query :select :the :class mio-base :where (a 103))))
                    (check-lookup-finds-object p1)
                    (check-lookup-finds-object p2)
                    (check-lookup-finds-object c1))
               (remove-method #'update-instance-for-redefined-class uirc-method))))
      (remove-class-from-image 'mio-sub)
      (remove-class-from-image 'mio-base))))

(5am:test :slot-makunbound-using-class-updates-lookups
  (with-fixture-system (sb _)
    (let ((slotd (slot-by-name (class-of sb) 'pu-left))
          (value (pu-left sb)))
      (5am:is-true (check-lookup-finds-object-slotd-value-p sb slotd value))
      (slot-makunbound sb 'pu-left)
      (5am:is-false (check-lookup-finds-object-slotd-value-p sb slotd value)))))

(deftype test-nullable (tp)
  `(or null ,tp))

(5am:test :typed-slot-effective-type-tolerates-thunks-and-preserves-checks
  (let ((*prevalence-system* (test-prevalence-system))
        (*initial-class-definitions* (make-hash-table)))
    (dolist (cls '(typed-child typed-parent typed-holder typed-forward typed-std-mixin))
      (remove-class-from-image cls))
    (unwind-protect
         (progn
           (funcall
            (compile nil
                     '(lambda ()
                        (locally (declare (optimize (safety 3)))
                          (defclass typed-std-mixin ()
                            ((mixin-ref :initarg :mixin-ref :initform nil
                                        :accessor holder-mixin-ref
                                        :type (or null typed-forward))))
                          (defpclass typed-parent ()
                            ((label :initarg :label :accessor parent-label :type string)))
                          (defpclass typed-child (typed-parent) ())
                          (defpclass typed-holder (typed-std-mixin)
                            ((untyped :initarg :untyped :initform nil :accessor holder-untyped)
                             (direct-ref :initarg :direct-ref :accessor holder-direct-ref
                                         :type typed-parent)
                             (nullable-ref :initarg :nullable-ref :initform nil
                                           :accessor holder-nullable-ref
                                           :type (or null typed-parent))
                             (deftype-ref :initarg :deftype-ref :initform nil
                                          :accessor holder-deftype-ref
                                          :type (test-nullable typed-forward))
                             (non-null-sym :initarg :non-null-sym :initform :ok
                                           :accessor holder-non-null-sym
                                           :type (and symbol (not null)))))
                          (defpclass typed-sub-holder (typed-holder)
                            ((direct-ref :initarg :direct-ref :accessor holder-direct-ref
                                         :type typed-child)))
                          (defpclass typed-forward ()
                            ((back :initarg :back :initform nil :accessor forward-back
                                   :type (or null typed-holder))))))))
           (let* ((holder-cls (find-class 'typed-holder))
                  (sub-cls (find-class 'typed-sub-holder))
                  (untyped-eslot (slot-by-name holder-cls 'untyped))
                  (direct-dslot (find 'direct-ref (c2mop:class-direct-slots holder-cls)
                                      :key #'c2mop:slot-definition-name))
                  (direct-eslot (slot-by-name holder-cls 'direct-ref))
                  (nullable-eslot (slot-by-name holder-cls 'nullable-ref))
                  (mixin-eslot (slot-by-name holder-cls 'mixin-ref))
                  (deftype-eslot (slot-by-name holder-cls 'deftype-ref))
                  (non-null-eslot (slot-by-name holder-cls 'non-null-sym))
                  (narrowed-eslot (slot-by-name sub-cls 'direct-ref)))
             ;; Untyped slots stay T; direct slot definitions & stored class defs stay unpolluted
             (5am:is (eq t (c2mop:slot-definition-type untyped-eslot)))
             (5am:is (eq 'typed-parent (c2mop:slot-definition-type direct-dslot)))
             (destructuring-bind (_ &key direct-slots &allow-other-keys)
                 (gethash 'typed-holder (class-definition-store *prevalence-system*))
               (declare (ignore _))
               (let ((stored-spec (find 'nullable-ref direct-slots :key (rfix #'getf :name))))
                 (5am:is (equal '(or null typed-parent) (getf stored-spec :type)))))
             ;; Effective slot types wrap uniformly as (OR <type> THUNK) and unwrap via STRIP-THUNK-TYPE
             (5am:is (equal '(or typed-parent thunk) (c2mop:slot-definition-type direct-eslot)))
             (5am:is (equal '(or (or null typed-parent) thunk)
                            (c2mop:slot-definition-type nullable-eslot)))
             (5am:is (equal '(or (or null typed-forward) thunk)
                            (c2mop:slot-definition-type mixin-eslot)))
             (5am:is (equal '(or (test-nullable typed-forward) thunk)
                            (c2mop:slot-definition-type deftype-eslot)))
             (5am:is (eq t (strip-thunk-type (c2mop:slot-definition-type untyped-eslot))))
             (5am:is (eq 'typed-parent (strip-thunk-type (c2mop:slot-definition-type direct-eslot))))
             (5am:is (equal '(or null typed-parent)
                            (strip-thunk-type (c2mop:slot-definition-type nullable-eslot))))
             (5am:is (equal '(test-nullable typed-forward)
                            (strip-thunk-type (c2mop:slot-definition-type deftype-eslot))))
             (let ((stripped-narrowed (strip-thunk-type (c2mop:slot-definition-type narrowed-eslot))))
               (5am:is-false (typep (make-instance 'thunk :value (constantly nil))
                                    stripped-narrowed))
               (5am:is-true (and (subtypep stripped-narrowed 'typed-child)
                                 (subtypep 'typed-child stripped-narrowed))))
             (5am:is (eq 'string (strip-thunk-type 'string)))
             (5am:is (equal '(or string integer) (strip-thunk-type '(or string integer))))
             (5am:is (eq 'strip-thunk-type
                         (nth-value 0 (find-symbol "STRIP-THUNK-TYPE" :spiclum))))
             (5am:is (eq :external
                         (nth-value 1 (find-symbol "STRIP-THUNK-TYPE" :spiclum))))
             (let* ((p (make-instance (find-class 'typed-parent) :label "p"))
                    (c (make-instance (find-class 'typed-child) :label "c"))
                    (f (make-instance (find-class 'typed-forward)))
                    (th (make-instance 'thunk :value (constantly c)))
                    (h (make-instance (find-class 'typed-holder) :direct-ref p))
                    (sh (make-instance (find-class 'typed-sub-holder) :direct-ref c)))
               ;; Portable typep checks on effective slot types
               (5am:is-true (typep th (c2mop:slot-definition-type direct-eslot)))
               (5am:is-true (typep th (c2mop:slot-definition-type narrowed-eslot)))
               (5am:is-false (typep p (c2mop:slot-definition-type narrowed-eslot)))
               (5am:is-true (typep c (c2mop:slot-definition-type narrowed-eslot)))
               (5am:is-true (typep th (c2mop:slot-definition-type non-null-eslot)))
               (5am:is-false (typep nil (c2mop:slot-definition-type non-null-eslot)))
               ;; Runtime SBCL slot writes accept THUNKs during deserialization and reject bad values
               (with-ignored-prevalence
                 (setf (slot-value h 'direct-ref) th
                       (slot-value h 'nullable-ref) th
                       (slot-value h 'mixin-ref) th
                       (slot-value h 'deftype-ref) th
                       (slot-value h 'non-null-sym) th
                       (slot-value sh 'direct-ref) th)
                 (setf (slot-value h 'direct-ref) p
                       (slot-value h 'nullable-ref) nil
                       (slot-value h 'mixin-ref) f
                       (slot-value h 'deftype-ref) f
                       (slot-value h 'non-null-sym) :restored
                       (slot-value sh 'direct-ref) c))
               (5am:signals type-error
                 (make-instance (find-class 'typed-parent) :label 123))
               (5am:signals type-error
                 (make-instance (find-class 'typed-sub-holder) :direct-ref p))
               (5am:signals type-error
                 (setf (slot-value h 'direct-ref) "not-a-parent"))
               (5am:signals type-error
                 (setf (slot-value h 'mixin-ref) p))
               (5am:signals type-error
                 (setf (slot-value h 'non-null-sym) nil)))))
      (dolist (cls '(typed-sub-holder typed-holder typed-forward typed-child typed-parent typed-std-mixin))
        (remove-class-from-image cls)))))
