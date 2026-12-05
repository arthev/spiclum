(in-package :spiclum)

(5am:in-suite :prevalence.integration)

(defmacro with-temp-world ((directory-var name-var &key (load-p t))
                           &body body)
  "Isolate *PREVALENCE-SYSTEM* and *INITIAL-CLASS-DEFINITIONS* via local LET
bindings, create a unique temporary world directory and name, provide
\(LIST-WORLD-FILES TYPE), and remove all scratch classes and temp files on exit."
  (let ((prior-subclasses-var (gensym "PRIOR-SUBCLASSES"))
        (tracked-names-var (gensym "TRACKED-NAMES")))
    `(multiple-value-bind (,directory-var ,name-var)
         (make-unique-test-world-spec)
       (let ((*prevalence-system* nil)
             (*initial-class-definitions* (make-hash-table))
             (,prior-subclasses-var
               (copy-list (c2mop:class-direct-subclasses
                           (find-class 'prevalence-object))))
             (,tracked-names-var nil))
         (labels ((list-world-files (type)
                    (list-directory-for-type ,directory-var type))
                  (record-known-classes ()
                    (dolist (k (hash-keys *initial-class-definitions*))
                      (pushnew k ,tracked-names-var))
                    (when *prevalence-system*
                      (dolist (k (hash-keys (class-definition-store *prevalence-system*)))
                        (pushnew k ,tracked-names-var)))))
           (declare (ignorable #'list-world-files))
           (unwind-protect
                (prog1
                    (progn
                      ,@(when load-p
                          `((load-world :directory ,directory-var :name ,name-var)))
                      ,@body)
                  (record-known-classes))
             (record-known-classes)
             (dolist (sub (set-difference
                           (copy-list (c2mop:class-direct-subclasses
                                       (find-class 'prevalence-object)))
                           ,prior-subclasses-var
                           :test #'eq))
               (remove-class-from-image sub))
             (dolist (cls-name ,tracked-names-var)
               (remove-class-from-image cls-name))
             (ignore-errors
               (uiop:delete-directory-tree ,directory-var :validate t))))))))

(5am:test :save/load-world
  (with-temp-world (directory name)
    (5am:is-true (typep *prevalence-system* 'prevalence-system)
                 "*prevalence-system* not bound to a prevalence-system~
                  after loading (empty/non-existent) world")
    (eval '(defpclass some-class ()
             ((a :initarg :a
                 :accessor a
                 :key :unique
                 :equality #'equalp)
              (b :initarg :b
                 :accessor b
                 :key :index
                 :equality #'equalp))))
    (let* ((instance1 (make-instance 'some-class
                                     :a 'yoodle
                                     :b (list 1 2 3 #(1 2 3))))
           (instance2 (make-instance 'some-class
                                     :a instance1
                                     :b (list 1 2 3 #(1 2 3)))))
      (mapc #'check-lookup-finds-object (list instance1 instance2))
      (5am:is-true (singlep (list-world-files *world-filename*)))
      (5am:is-true (singlep (list-world-files *log-filename*)))
      (save-world)
      (5am:is (= 2 (length (list-world-files *world-filename*))))
      (5am:is (= 2 (length (list-world-files *log-filename*))))
      (load-world :directory directory :name name)
      (let ((new-instance1 (find-by-uuid 1))
            (new-instance2 (find-by-uuid 2)))
        (5am:is (not (eq instance1 new-instance1)))
        (5am:is (not (eq instance2 new-instance2)))
        (5am:is (eq (funcall 'a instance1) (funcall 'a new-instance1)))
        (5am:is (equalp (funcall 'b instance1) (funcall 'b new-instance1)))
        (5am:is (equalp (funcall 'b instance2) (funcall 'b new-instance2)))
        (5am:is (eq instance1 (funcall 'a instance2)))
        (5am:is (eq new-instance1 (funcall 'a new-instance2)))))))

(5am:test :prevalent-can-inherit-from-standard
  (with-temp-world (directory name)
    (unwind-protect
         (progn
           (5am:is (zerop (hash-table-count (class-definition-store *prevalence-system*))))
           ;; Code-owned standard-class defined in normal top-down order:
           ;; its own class definition is NOT persisted in class-definition-store,
           ;; while the defpclass subclass and inherited slot values ARE persisted.
           (eval '(defclass some-standard-class ()
                    ((some-slot
                      :accessor some-slot
                      :initarg :some-slot))))
           (5am:is (zerop (hash-table-count (class-definition-store *prevalence-system*))))
           (eval '(defpclass some-prevalent-class (some-standard-class)
                    ((a
                      :initarg :a
                      :accessor a
                      :equality #'equal
                      :key :unique))))
           (5am:is (equal '(some-prevalent-class)
                          (hash-keys (class-definition-store *prevalence-system*))))
           (let ((obj (make-instance (find-class 'some-prevalent-class)
                                     :a '(1 2 3)
                                     :some-slot 'ok)))
             (5am:is (typep obj (find-class 'some-prevalent-class)))
             (5am:is (typep obj (find-class 'some-standard-class)))
             (5am:is (typep obj 'prevalence-object))
             (5am:is (typep (class-of obj) 'prevalence-class))
             (5am:is (= 1 (length (query :class some-prevalent-class))))
             (5am:is (eq obj (car (query :class some-prevalent-class))))
             (5am:is (null (query :class some-standard-class :strict t)))
             (5am:is (eq obj (car (query :class some-prevalent-class
                                         :where (a '(1 2 3))))))
             ;; This isn't a slot lookup but rather a big filter across
             ;; all instances of some-standard-class. Seems I implemented
             ;; a very general search mechanism...
             (5am:is (eq obj (car (query :class some-standard-class
                                         :where (some-slot 'ok))))))
           ;; Keep code-owned some-standard-class loaded, remove persistent subclass, and reload world
           (remove-class-from-image 'some-prevalent-class)
           (setf *prevalence-system* nil)
           (load-world :directory directory :name name)
           (5am:is (equal '(some-prevalent-class)
                          (hash-keys (class-definition-store *prevalence-system*))))
           (let ((objs (query :class some-standard-class)))
             (5am:is (= 1 (length objs)))
             (5am:is (equal '(1 2 3) (funcall 'a (car objs))))
             (5am:is (equal 'ok (funcall 'some-slot (car objs))))))
      (remove-class-from-image 'some-standard-class))))

(5am:test :delete-object-persists-across-load-world
  (with-temp-world (directory name)
    (eval '(defpclass delete-test-class ()
             ((a :initarg :a :accessor a :key :unique :equality #'equal))))
    (let ((inst1 (make-instance (find-class 'delete-test-class) :a "drop-me"))
          (inst2 (make-instance (find-class 'delete-test-class) :a "keep-me")))
      (declare (ignore inst2))
      (delete-object inst1)
      (5am:is (null (query :select :the :class delete-test-class :where (a "drop-me")))))
    ;; Reload directly from transaction log (without save-world)
    (load-world :directory directory :name name)
    (5am:is (null (query :select :the :class delete-test-class :where (a "drop-me"))))
    (5am:is (= 1 (length (query :class delete-test-class))))
    ;; Unique key from deleted object must be reusable after reload
    (let ((inst3 (make-instance (find-class 'delete-test-class) :a "drop-me")))
      (5am:is (eq inst3 (query :select :the :class delete-test-class :where (a "drop-me")))))))

(5am:test :pre-boot-defpclass-rollback-and-save-world
  (with-temp-world (directory name :load-p nil)
    ;; 1. Define hierarchy while *prevalence-system* is NIL (simulating ASDF boot)
    (eval '(defpclass preboot-base ()
             ((k :initarg :k :accessor k :initform nil))))
    (eval '(defpclass preboot-sub (preboot-base)
             ((v :initarg :v :accessor v :initform 1))))
    ;; 2. Boot world: class-definition-store is seeded, so failed live redefinition rolls back
    (load-world :directory directory :name name)
    (5am:is (null (set-exclusive-or
                   '(preboot-base preboot-sub)
                   (hash-keys (class-definition-store *prevalence-system*)))))
    (let ((o1 (make-instance 'preboot-sub :k "dup" :v 10))
          (o2 (make-instance 'preboot-sub :k "dup" :v 20)))
      (declare (ignore o1 o2))
      (5am:signals non-unique-unique-keys
        (eval '(defpclass preboot-base ()
                 ((k :initarg :k :accessor k :initform nil
                     :key :unique :equality #'equal)))))
      (5am:is (= 2 (length (query :class preboot-sub)))))
    ;; 3. Save world: pre-boot classes are emitted superclasses-first into .world
    (save-world)
    (remove-class-from-image 'preboot-sub)
    (remove-class-from-image 'preboot-base)
    (setf *prevalence-system* nil)
    (let ((*initial-class-definitions* (make-hash-table)))
      (load-world :directory directory :name name)
      (5am:is (= 2 (length (query :class preboot-sub)))))))

(5am:test :circular-prevalence-objects
  (with-temp-world (directory name)
    (eval '(defpclass alpha ()
             ((id :initarg :id :accessor alpha-id :key :unique :equality #'equal)
              (partner :initarg :partner :initform nil :accessor alpha-partner
                       :key :index :equality #'eq)
              (betas :initarg :betas :initform nil :accessor alpha-betas
                     :key :index :equality #'equal)
              (note :initarg :note :initform nil :accessor alpha-note))))
    (eval '(defpclass beta ()
             ((id :initarg :id :accessor beta-id :key :unique :equality #'equal)
              (partner :initarg :partner :initform nil :accessor beta-partner
                       :key :index :equality #'eq)
              (alphas :initarg :alphas :initform nil :accessor beta-alphas
                      :key :index :equality #'equal))))
    (let ((reinit-method
            (eval '(defmethod reinitialize-instance :after ((a alpha) &key)
                     (assert (not (thunkp (alpha-partner a))))
                     (assert (every (complement #'thunkp) (alpha-betas a)))))))
      (unwind-protect
           (let ((a1 (make-instance 'alpha :id "a1"))
                 (a2 (make-instance 'alpha :id "a2"))
                 (b1 (make-instance 'beta :id "b1"))
                 (b2 (make-instance 'beta :id "b2")))
             (setf (slot-value a1 'partner) b1
                   (slot-value a1 'betas) (list b1 b2)
                   (slot-value a2 'partner) b1
                   (slot-value a2 'betas) (list b1)
                   (slot-value b1 'partner) a1
                   (slot-value b1 'alphas) (list a1 a2)
                   (slot-value b2 'partner) a1
                   (slot-value b2 'alphas) (list a1))
             (save-world)
             ;; Record a post-snapshot .log transaction that inspects .world-loaded references
             (reinitialize-instance a1 :note :after-snapshot)
             (load-world :directory directory :name name)
             (let ((na1 (query :select :the :class alpha :where (id "a1")))
                   (na2 (query :select :the :class alpha :where (id "a2")))
                   (nb1 (query :select :the :class beta :where (id "b1")))
                   (nb2 (query :select :the :class beta :where (id "b2"))))
               (5am:is (not (eq a1 na1)))
               (5am:is (not (eq b1 nb1)))
               (5am:is (eq :after-snapshot (funcall 'alpha-note na1)))
               ;; Direct and list circular references preserve EQ referentiality
               (5am:is (eq nb1 (funcall 'alpha-partner na1)))
               (5am:is (eq na1 (funcall 'beta-partner nb1)))
               (5am:is (equal (list nb1 nb2) (funcall 'alpha-betas na1)))
               (5am:is (equal (list nb1) (funcall 'alpha-betas na2)))
               (5am:is (equal (list na1 na2) (funcall 'beta-alphas nb1)))
               (5am:is (equal (list na1) (funcall 'beta-alphas nb2)))
               ;; Indexed lookups on forced compound and direct references work
               (5am:is (equal (list na1)
                              (query :class alpha :where (betas (list nb1 nb2)))))
               (5am:is (equal (list nb2)
                              (query :class beta :where (alphas (list na1)))))
               (5am:is (= 2 (length (query :class alpha :where (partner nb1)))))
               ;; No leaked THUNK keys remain in index lookup tables
               (dolist (store (list (prevalence-lookup-store 'alpha 'partner)
                                    (prevalence-lookup-store 'alpha 'betas)
                                    (prevalence-lookup-store 'beta 'partner)
                                    (prevalence-lookup-store 'beta 'alphas)))
                 (5am:is-false (some (lambda (k)
                                       (or (thunkp k)
                                           (and (listp k) (some #'thunkp k))))
                                     (hash-keys store))))))
        (remove-method #'reinitialize-instance reinit-method)))))

(defvar *test-alloc-calls* 0)
(defvar *test-alloc-init-calls* 0)

(5am:test :deserialization-uses-allocate-instance
  (with-temp-world (directory name)
    (let ((*test-alloc-calls* 0)
          (*test-alloc-init-calls* 0))
      (eval '(defpclass alloc-node ()
               ((id :initarg :id :accessor alloc-id :key :unique :equality #'equal)
                (optional :initarg :optional :initform :default-value :accessor alloc-optional)
                (peer :initarg :peer :initform nil :accessor alloc-peer))))
      (let ((init-method
              (eval '(defmethod initialize-instance :after ((n alloc-node) &key)
                       (incf *test-alloc-init-calls*)
                       (when (alloc-peer n)
                         (assert (stringp (alloc-id (alloc-peer n)))))))))
        (unwind-protect
             (let* ((n1 (make-instance 'alloc-node :id "n1"))
                    (n2 (make-instance 'alloc-node :id "n2" :peer n1))
                    (alloc-method
                      (eval '(defmethod allocate-instance :after
                                 ((class (eql (find-class 'alloc-node))) &key)
                               (incf *test-alloc-calls*)))))
               (unwind-protect
                    (progn
                      (setf (slot-value n1 'peer) n2)
                      (slot-makunbound n1 'optional)
                      (5am:is (= 0 *test-alloc-calls*))
                      (5am:is (= 2 *test-alloc-init-calls*))
                      (5am:is-false (slot-boundp n1 'optional))
                      ;; 1. Reload from transaction log alone
                      (load-world :directory directory :name name)
                      (let ((ln1 (query :select :the :class alloc-node :where (id "n1")))
                            (ln2 (query :select :the :class alloc-node :where (id "n2"))))
                        (5am:is (= 2 *test-alloc-calls*))
                        (5am:is (= 2 *test-alloc-init-calls*))
                        (5am:is-false (slot-boundp ln1 'optional))
                        (5am:is (eq :default-value (funcall 'alloc-optional ln2)))
                        (5am:is (eq ln2 (funcall 'alloc-peer ln1)))
                        (5am:is (eq ln1 (funcall 'alloc-peer ln2))))
                      ;; 2. Snapshot to .world (introducing THUNKs) and reload
                      (save-world)
                      (load-world :directory directory :name name)
                      (let ((wn1 (query :select :the :class alloc-node :where (id "n1")))
                            (wn2 (query :select :the :class alloc-node :where (id "n2"))))
                        (5am:is (= 4 *test-alloc-calls*))
                        (5am:is (= 2 *test-alloc-init-calls*))
                        (5am:is-false (slot-boundp wn1 'optional))
                        (5am:is (eq :default-value (funcall 'alloc-optional wn2)))
                        (5am:is (eq wn2 (funcall 'alloc-peer wn1)))
                        (5am:is (eq wn1 (funcall 'alloc-peer wn2)))))
                 (remove-method #'allocate-instance alloc-method)))
          (remove-method #'initialize-instance init-method))))))

(5am:test :class-redefinition-persists-added-slots
  (with-temp-world (directory name)
    (eval '(defpclass evolving-item ()
             ((id :initarg :id :accessor evolving-id :key :unique :equality #'equal))))
    (make-instance 'evolving-item :id "item-1")
    (eval '(defpclass evolving-item ()
             ((id :initarg :id :accessor evolving-id :key :unique :equality #'equal)
              (status :initarg :status :initform :migrated :accessor evolving-status
                      :key :index :equality #'eq))))
    ;; Replay from transaction log (instance created first, then class redefined)
    (load-world :directory directory :name name)
    (let ((reloaded (query :select :the :class evolving-item :where (id "item-1"))))
      (5am:is (eq :migrated (funcall 'evolving-status reloaded)))
      (5am:is (equal (list reloaded)
                     (query :class evolving-item :where (status :migrated)))))))

(5am:test :standalone-make-instances-obsolete-persists-expanded-transaction
  (with-temp-world (directory name)
    (eval '(defpclass migrated-node ()
             ((name :initarg :name :accessor migrated-name :key :unique :equality #'equal)
              (seq :initarg :seq :accessor migrated-seq :key :unique :equality #'eql)
              (score :initarg :score :accessor migrated-score :key :index :equality #'eql)
              (legacy :initarg :legacy :accessor migrated-legacy))))
    (eval '(defpclass migrated-sub (migrated-node) ()))
    ;; Insert in jumbled order across parent and subclass: 4, 1, 5, 3, 2
    (make-instance 'migrated-node :name "n4" :seq 4 :score 40 :legacy "old-4")
    (make-instance 'migrated-sub  :name "n1" :seq 1 :score 10 :legacy "old-1")
    (make-instance 'migrated-node :name "n5" :seq 5 :score 50 :legacy "old-5")
    (make-instance 'migrated-sub  :name "n3" :seq 3 :score 30 :legacy "old-3")
    (make-instance 'migrated-node :name "n2" :seq 2 :score 20 :legacy "old-2")
    ;; Permute :unique seq in closed cycles (1->2->4->1 and 3<->5) so EVERY target
    ;; key is already occupied regardless of serialization order, then remove method
    (let ((uirc-method
            (eval '(defmethod update-instance-for-redefined-class :after
                       ((inst migrated-node) added discarded plist &key)
                     (declare (ignore added discarded plist))
                     (setf (slot-value inst 'seq)
                           (ecase (slot-value inst 'seq)
                             (1 2)
                             (2 4)
                             (4 1)
                             (3 5)
                             (5 3))
                           (slot-value inst 'score) (* 2 (slot-value inst 'score)))
                     (slot-makunbound inst 'legacy)))))
      (unwind-protect
           (make-instances-obsolete 'migrated-node)
        (remove-method #'update-instance-for-redefined-class uirc-method)))
    (let ((log-text (uiop:read-file-string (log-file *prevalence-system*))))
      (5am:is-true (search ";; Begin expanded transaction: MAKE-INSTANCES-OBSOLETE MIGRATED-NODE"
                           log-text))
      (5am:is-true (search ";; End expanded transaction: MAKE-INSTANCES-OBSOLETE MIGRATED-NODE"
                           log-text)))
    ;; Reloading the log vacates old :unique keys before setting permuted ones
    ;; and reproduces the migrated state without the removed method
    (load-world :directory directory :name name)
    (dolist (expected '(("n1" 2 20)
                        ("n2" 4 40)
                        ("n4" 1 80)
                        ("n3" 5 60)
                        ("n5" 3 100)))
      (destructuring-bind (node-name expected-seq expected-score) expected
        (let ((by-name (query :select :the :class migrated-node :where (name node-name)))
              (by-seq  (query :select :the :class migrated-node :where (seq expected-seq))))
          (5am:is-true by-name)
          (5am:is (eq by-name by-seq))
          (5am:is (= expected-score (funcall 'migrated-score by-name)))
          (5am:is-false (slot-boundp by-name 'legacy))
          (5am:is (equal (list by-name)
                         (query :class migrated-node :where (score expected-score)))))))))

(defun valid-typed-node-a-peer-p (obj)
  "Predicate used to test cyclic (SATISFIES ...) slot types across A <-> B."
  (let ((cls-a (find-class 'typed-node-a nil))
        (cls-b (find-class 'typed-node-b nil)))
    (and cls-a
         (typep obj cls-a)
         (or (null (slot-value obj 'partner))
             (and cls-b (typep (slot-value obj 'partner) cls-b))))))

(defvar *test-svuc-after-calls* 0)

(5am:test :typed-slots-survive-world-thunk-deserialization
  (with-temp-world (directory name)
    (let ((*test-svuc-after-calls* 0))
      (remove-class-from-image 'typed-owner-mixin)
      (flet ((define-typed-schema ()
               (funcall
                (compile nil
                         '(lambda ()
                            (locally (declare (optimize (safety 3)))
                              (defclass typed-owner-mixin ()
                                ((owner :initarg :owner :initform nil :accessor node-owner
                                        :type (or null typed-node-b))))
                              (defpclass typed-node-a (typed-owner-mixin)
                                ((id :initarg :id :accessor node-a-id
                                     :key :unique :equality #'equal :type string)
                                 (count :initarg :count :initform 0 :accessor node-a-count
                                        :type (integer 0 *))
                                 (partner :initarg :partner :initform nil :accessor node-a-partner
                                          :key :index :equality #'eq
                                          :type (or null typed-node-b))
                                 (peers :initarg :peers :initform nil :accessor node-a-peers
                                        :type (or null (cons typed-node-b list)))
                                 (shared-featured :initarg :shared-featured :initform nil
                                                  :allocation :class
                                                  :accessor node-a-shared-featured
                                                  :type (or null typed-node-b))))
                              (defpclass typed-node-b ()
                                ((id :initarg :id :accessor node-b-id
                                     :key :unique :equality #'equal :type string)
                                 (primary-a :initarg :primary-a :accessor node-b-primary-a
                                            :key :index :equality #'eq
                                            :type (and typed-node-a
                                                       (satisfies valid-typed-node-a-peer-p)))))))))))
        (unwind-protect
             (progn
               (define-typed-schema)
               (let* ((a1 (make-instance (find-class 'typed-node-a) :id "a1" :count 3))
                      (b1 (make-instance (find-class 'typed-node-b) :id "b1" :primary-a a1)))
                 (setf (slot-value a1 'partner) b1
                       (slot-value a1 'owner) b1
                       (slot-value a1 'peers) (list b1)
                       (slot-value a1 'shared-featured) b1)
                 (5am:signals type-error
                   (make-instance (find-class 'typed-node-a) :id "bad" :count -1))
                 (5am:signals type-error
                   (make-instance (find-class 'typed-node-b) :id "bad-b" :primary-a "not-node-a"))
                 (5am:signals type-error
                   (setf (slot-value a1 'partner) a1))
                 (5am:signals type-error
                   (setf (slot-value a1 'peers) (list "not-node-b")))
                 (5am:signals type-error
                   (setf (slot-value a1 'shared-featured) a1))
                 ;; Failed typed SETF leaves existing indexed value intact
                 (5am:is (eq b1 (slot-value a1 'partner)))
                 (5am:is (equal (list a1)
                                (query :class typed-node-a :where (partner b1))))
                 ;; 1. Snapshot circular typed references (including cyclic SATISFIES, container & :class slots)
                 (save-world)
                 (setf (slot-value a1 'count) 7)
                 (make-instance (find-class 'typed-node-a) :id "a2" :count 9 :partner b1 :peers (list b1))
                 ;; Install a user (SETF SLOT-VALUE-USING-CLASS) :AFTER hook and verify
                 ;; INSTANCIFY + FORCE-ALL-THUNKS do not fire it on .world / .log INSTANCIFY slots,
                 ;; while the explicit .log SETF on A1's COUNT fires it exactly once.
                 (let ((svuc-hook
                         (eval '(defmethod (setf c2mop:slot-value-using-class) :after
                                    (new-value (class prevalence-class) (inst typed-node-a) slotd)
                                  (declare (ignore new-value slotd))
                                  (incf *test-svuc-after-calls*)))))
                   (unwind-protect
                        (progn
                          (setf *test-svuc-after-calls* 0)
                          (load-world :directory directory :name name)
                          (5am:is (= 1 *test-svuc-after-calls*)))
                     (remove-method #'(setf c2mop:slot-value-using-class) svuc-hook)))
                 (let ((ra1 (query :select :the :class typed-node-a :where (id "a1")))
                       (ra2 (query :select :the :class typed-node-a :where (id "a2")))
                       (rb1 (query :select :the :class typed-node-b :where (id "b1"))))
                   (5am:is (not (eq a1 ra1)))
                   (5am:is (= 7 (funcall 'node-a-count ra1)))
                   (5am:is (= 9 (funcall 'node-a-count ra2)))
                   (5am:is (eq rb1 (funcall 'node-a-partner ra1)))
                   (5am:is (eq rb1 (funcall 'node-a-partner ra2)))
                   (5am:is (eq rb1 (funcall 'node-owner ra1)))
                   (5am:is (equal (list rb1) (funcall 'node-a-peers ra1)))
                   (5am:is (equal (list rb1) (funcall 'node-a-peers ra2)))
                   (5am:is (eq rb1 (funcall 'node-a-shared-featured ra1)))
                   (5am:is (eq ra1 (funcall 'node-b-primary-a rb1)))
                   (5am:is (= 2 (length (query :class typed-node-a :where (partner rb1)))))
                   (5am:is (equal (list rb1)
                                  (query :class typed-node-b :where (primary-a ra1))))
                   (5am:signals type-error
                     (setf (slot-value ra1 'owner) ra1))
                   (5am:signals type-error
                     (setf (slot-value ra1 'peers) (list "bad-peer")))
                   (5am:signals type-error
                     (setf (slot-value ra1 'shared-featured) ra1)))
                 ;; 2. Simulate cold ASDF boot: remove classes, re-compile at safety 3 pre-boot, then load-world
                 (remove-class-from-image 'typed-node-b)
                 (remove-class-from-image 'typed-node-a)
                 (remove-class-from-image 'typed-owner-mixin)
                 (setf *prevalence-system* nil)
                 (let ((*initial-class-definitions* (make-hash-table)))
                   (define-typed-schema)
                   (load-world :directory directory :name name)
                   (let ((ca1 (query :select :the :class typed-node-a :where (id "a1")))
                         (ca2 (query :select :the :class typed-node-a :where (id "a2")))
                         (cb1 (query :select :the :class typed-node-b :where (id "b1"))))
                     (5am:is (= 7 (funcall 'node-a-count ca1)))
                     (5am:is (= 9 (funcall 'node-a-count ca2)))
                     (5am:is (eq cb1 (funcall 'node-a-partner ca1)))
                     (5am:is (eq cb1 (funcall 'node-owner ca1)))
                     (5am:is (equal (list cb1) (funcall 'node-a-peers ca1)))
                     (5am:is (equal (list cb1) (funcall 'node-a-peers ca2)))
                     (5am:is (eq cb1 (funcall 'node-a-shared-featured ca1)))
                     (5am:is (eq ca1 (funcall 'node-b-primary-a cb1)))
                     (5am:signals type-error
                       (setf (slot-value cb1 'primary-a) cb1))
                     (5am:signals type-error
                       (setf (slot-value ca1 'shared-featured) ca1))))))
          (remove-class-from-image 'typed-node-b)
          (remove-class-from-image 'typed-node-a)
          (remove-class-from-image 'typed-owner-mixin))))))


(5am:test :submillisecond-save-world-prefix-and-directory-pathname
  (with-temp-world (directory name)
    (eval '(defpclass rapid-node ()
             ((id :initarg :id :accessor rapid-id :key :unique :equality #'equal)
              (rev :initarg :rev :initform 0 :accessor rapid-rev)
              (stamp :initarg :stamp :accessor rapid-stamp :type local-time:timestamp))))
    (let* ((ts0 (local-time:encode-timestamp 111111111 10 20 3 5 12 2026
                                             :timezone local-time:+utc-zone+))
           (n1 (make-instance (find-class 'rapid-node) :id "r1" :rev 1 :stamp ts0)))
      ;; 1. Back-to-back sub-millisecond save-world calls (no sleep) never collide or replay stale logs
      (dotimes (step 4)
        (save-world)
        (setf (slot-value n1 'rev) (+ 2 step)))
      (5am:is (= 5 (length (list-world-files *world-filename*))))
      ;; 2. Sibling worlds whose names share a prefix or superstring in the same directory stay isolated
      (let ((alt-dir (uiop:subpathname directory "relocated/")))
        (unwind-protect
             (progn
               (save-world :name (format nil "~A-snap" name))
               (setf (slot-value n1 'rev) 99)
               (save-world :name (format nil "prefix-~A" name))
               ;; Also verify save-world :directory accepts a directory pathname, namestring, and list
               (save-world :directory alt-dir :name name)
               (save-world :directory (namestring alt-dir) :name name)
               (save-world :directory (pathname-directory alt-dir) :name name)
               ;; Reloading original (DIRECTORY, NAME) ignores "<name>-snap" and "prefix-<name>"
               (load-world :directory directory :name name)
               (let ((reloaded (query :select :the :class rapid-node :where (id "r1"))))
                 (5am:is (= 5 (funcall 'rapid-rev reloaded)))
                 (5am:is (local-time:timestamp= ts0 (funcall 'rapid-stamp reloaded))))
               ;; Reloading relocated directory (via pathname or cons list) finds the 99 snapshot and preserves :device
               (5am:is (equal (pathname-device alt-dir)
                              (pathname-device (resolve-storage-path (pathname-directory alt-dir)
                                                                     name
                                                                     alt-dir))))
               (let ((*default-pathname-defaults* #P""))
                 (load-world :directory (pathname-directory alt-dir) :name name))
               (let ((relocated (query :select :the :class rapid-node :where (id "r1"))))
                 (5am:is (= 99 (funcall 'rapid-rev relocated)))))
          (ignore-errors (uiop:delete-directory-tree alt-dir :validate t)))))))
