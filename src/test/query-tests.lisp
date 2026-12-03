(in-package :spiclum)

(5am:def-suite :prevalence.unit.queries :in :prevalence.unit)

(5am:in-suite :prevalence.unit.queries)

(5am:test :query-test-single-simple-filter
  (with-fixture-system (sb1 sb2)
    (let ((query-results
            (query :class bottom
                   :where (i-bottom 5))))
      (5am:is-true (find sb1 query-results))
      (5am:is-true (find sb2 query-results)))))

(5am:test :query-test-compound-filter
  (with-fixture-system (sb1 sb2)
    (let ((query-results
            (query :class bottom
                   :where (:and (i-bottom 5)
                                (pu-left "hmm")))))
      (5am:is-true (find sb1 query-results))
      (5am:is-false (find sb2 query-results)))
    (let ((query-results
            (query :class bottom
                   :where (:or (middle 'oida)
                               (middle 'neida)))))
      (5am:is-true (find sb1 query-results))
      (5am:is-true (find sb2 query-results)))
    (let ((query-results
            (query :class bottom
                   :where (:not (middle 'oida)))))
      (5am:is-false (find sb1 query-results))
      (5am:is-true (find sb2 query-results)))
    (let ((query-results
            (query :class bottom
                   :where (:not (:or (:and (i-bottom 5)
                                           (pu-left "hmm"))
                                     (:not (middle 'oida)))))))
      (5am:is (eq nil query-results)))))

(5am:test :query-test-select-the
  (with-fixture-system (sb1 sb2)
    (5am:is (eq sb1
                (query :select :the
                       :class bottom
                       :where (:and (i-bottom 5)
                                    (pu-left "hmm")))))))

(5am:test :query-test-no-filter
  (with-fixture-system (sb1 sb2)
    (let ((query-results
            (query :class bottom)))
      (5am:is-true (find sb1 query-results))
      (5am:is-true (find sb2 query-results)))))

(5am:test :query-test-strict-option
  (with-fixture-system (sb1 sb2)
    (let* ((t1 (make-instance 'top
                              :i-top 19
                              :pu-top "typ"
                              :cu-top :moo
                              :nil-top 555))
           (query-results-strict
             (query :class top :strict t :where (i-top 19)))
           (query-results
             (query :class top :where (i-top 19))))
      (5am:is (equalp (list t1)
                      query-results-strict))
      (5am:is (= 3 (length query-results)))
      (5am:is-true (subsetp query-results (list t1 sb1 sb2))))))

(5am:test :query-test-function-filter
  (with-fixture-system (sb1 sb2)
    (let ((query-results
            (query :class bottom
                   :where (i-bottom (lfix #'= 5)))))
      (5am:is-true (find sb1 query-results))
      (5am:is-true (find sb2 query-results)))))

(5am:test :query-test-unbound-slots
  (with-fixture-system (sb1 sb2)
    (let* ((*persisting-p* nil)
           (sparse (make-instance 'bottom :i-bottom 5)))
      ;; Unbound non-indexed slot does not crash value or predicate filters,
      ;; nor falsely match NIL.
      (5am:is (null (set-exclusive-or
                     (list sb1 sb2)
                     (query :class bottom :where (nil-top 55)))))
      (5am:is (null (query :class bottom :where (nil-top nil))))
      (5am:is (null (set-exclusive-or
                     (list sb1 sb2)
                     (query :class bottom :where (nil-top (lfix #'= 55))))))
      ;; Negating a filter matches instances whose slot is unbound.
      (5am:is-true (find sparse (query :class bottom :where (:not (nil-top 55)))))
      ;; Unbound unique slot inside compound filter also skips cleanly.
      (5am:is (equal (list sb1)
                     (query :class bottom :where (:and (i-bottom 5)
                                                       (pu-left "hmm"))))))))

(defun same-set-p (list1 list2)
  (and (= (length list1) (length list2))
       (null (set-exclusive-or list1 list2 :test #'eq))))

(5am:test :query-test-class-filtering-on-inherited-indexed-slots
  (with-fixture-system (sb1 sb2)
    (let* ((*persisting-p* nil)
           (t1 (make-instance 'top
                              :i-top 19
                              :pu-top "only-top"
                              :cu-top 'shared-cu
                              :nil-top 55))
           (t2 (make-instance 'top
                              :i-top 777
                              :pu-top "disjoint-top"))
           (l1 (make-instance 'left
                              :i-top 19
                              :pu-top "only-left"
                              :pu-left "l-only"
                              :middle 'm-left
                              :cu-top 'shared-cu
                              :nil-top 55))
           (r1 (make-instance 'right
                              :i-top 19
                              :pu-top "only-right"
                              :pu-right "r-only"
                              :middle 'm-right
                              :cu-top 'shared-cu
                              :nil-top 55)))
      (declare (ignorable t2))
      (5am:is (same-set-p (list t1 l1 r1 sb1 sb2)
                          (query :class top :where (i-top 19))))
      (5am:is (same-set-p (list t1)
                          (query :class top :strict t :where (i-top 19))))
      ;; Subclass queries on inherited :index slots must never leak superclass or sibling instances.
      (let ((left-results (query :class left :where (i-top 19)))
            (right-results (query :class right :where (i-top 19)))
            (bottom-results (query :class bottom :where (i-top 19))))
        (5am:is (every (rfix #'typep 'left) left-results))
        (5am:is (same-set-p (list l1 sb1 sb2) left-results))
        (5am:is (every (rfix #'typep 'right) right-results))
        (5am:is (same-set-p (list r1 sb1 sb2) right-results))
        (5am:is (every (rfix #'typep 'bottom) bottom-results))
        (5am:is (same-set-p (list sb1 sb2) bottom-results)))
      (5am:is (same-set-p (list l1)
                          (query :class left :strict t :where (i-top 19))))
      (5am:is (same-set-p (list r1)
                          (query :class right :strict t :where (i-top 19))))
      (5am:is (same-set-p (list l1 sb1 sb2)
                          (query :class left :where (:and (i-top 19)
                                                          (nil-top 55)))))
      (5am:is (null (query :class left :where (i-top 777))))
      (5am:is (null (query :class bottom :where (:and (i-top 777)
                                                      (i-bottom 5))))))))

(5am:test :query-test-class-filtering-on-inherited-unique-slots
  (with-fixture-system (sb1 sb2)
    (let* ((*persisting-p* nil)
           (t1 (make-instance 'top
                              :i-top 19
                              :pu-top "only-top"))
           (l1 (make-instance 'left
                              :i-top 19
                              :pu-top "only-left"
                              :pu-left "l-only"
                              :middle 'm-left))
           (r1 (make-instance 'right
                              :i-top 19
                              :pu-top "only-right"
                              :pu-right "r-only"
                              :middle 'm-right)))
      (declare (ignorable t1 r1))
      ;; :select :the on inherited :unique slots must not return superclass or sibling instances.
      (5am:is (null (query :select :the :class left :where (pu-top "only-top"))))
      (5am:is (null (query :select :the :class left :where (pu-top "only-right"))))
      (5am:is (null (query :select :the :class bottom :where (pu-top "only-left"))))
      (5am:is (eq l1 (query :select :the :class left :where (pu-top "only-left"))))
      (5am:is (eq sb1 (query :select :the :class left :where (pu-top "top"))))
      (5am:is (eq sb2 (query :select :the :class right :where (pu-top "tip"))))
      (5am:is (null (query :select :the :class left :strict t :where (pu-top "top"))))
      (5am:is (null (query :class left :where (pu-top "only-right"))))
      (5am:is (equal (list sb1) (query :class left :where (pu-top "top")))))))

(5am:test :query-test-class-unique-and-unfiltered-scoping
  (with-fixture-system (sb1 sb2)
    (let* ((*persisting-p* nil)
           (t1 (make-instance 'top :cu-top 'shared-cu))
           (l1 (make-instance 'left :cu-top 'shared-cu))
           (r1 (make-instance 'right :cu-top 'shared-cu)))
      (setf (cu-top sb1) 'shared-cu)
      (5am:is (same-set-p (list t1 l1 r1 sb1)
                          (query :class top :where (cu-top 'shared-cu))))
      (5am:is (equal (list t1)
                     (query :class top :strict t :where (cu-top 'shared-cu))))
      (5am:is (same-set-p (list l1 sb1)
                          (query :class left :where (cu-top 'shared-cu))))
      (5am:is (equal (list l1)
                     (query :class left :strict t :where (cu-top 'shared-cu))))
      (5am:is (eq r1
                  (query :select :the :class right :strict t :where (cu-top 'shared-cu))))
      ;; Unfiltered (where = nil) queries respect subclass and :strict scoping.
      (5am:is (same-set-p (list l1 sb1 sb2)
                          (query :class left)))
      (5am:is (equal (list l1)
                     (query :class left :strict t)))
      (5am:is (eq r1
                  (query :select :the :class right :strict t))))))

(5am:test :query-test-bound-nil-and-slot-equality
  (with-fixture-system (sb1 sb2)
    (let* ((*persisting-p* nil)
           (sparse (make-instance 'bottom :i-bottom 5))
           (nil-inst (make-instance 'bottom
                                    :i-bottom nil
                                    :pu-left nil
                                    :nil-top nil)))
      (declare (ignorable sparse))
      (5am:is (equal (list nil-inst)
                     (query :class bottom :where (i-bottom nil))))
      (5am:is (eq nil-inst
                  (query :select :the :class bottom :where (pu-left nil))))
      (5am:is (equal (list nil-inst)
                     (query :class bottom :where (nil-top nil))))
      ;; i-top uses #'equalp; pu-left uses #'equal.
      (5am:is (same-set-p (list sb1 sb2)
                          (query :class bottom :where (i-top 19.0d0))))
      (5am:is (eq sb1
                  (query :select :the :class bottom :where (pu-left (copy-seq "hmm")))))
      (5am:is (null (query :select :the :class bottom :where (pu-left "HMM"))))
      (5am:is (null (query :class bottom :where (pu-left "HMM")))))))

(5am:test :query-test-live-mutations-and-call-query
  (with-fixture-system (sb1 sb2)
    (let* ((*persisting-p* nil)
           (l1 (make-instance 'left :i-top 19 :pu-left "mut-l")))
      ;; Functional seam CALL-QUERY defaults :SELECT to :ALL / :STRICT to NIL and accepts class or symbol.
      (5am:is (same-set-p (list sb1 sb2)
                          (call-query :class (find-class 'bottom)
                                      :where '(i-bottom 5))))
      (5am:is (same-set-p (list sb1 sb2)
                          (call-query :class 'bottom
                                      :where '(i-bottom 5))))
      (5am:is (eq l1
                  (call-query :select :the
                              :class 'left
                              :strict t
                              :where '(i-top 19))))
      ;; Live SETF, SLOT-MAKUNBOUND, CHANGE-CLASS, and DELETE-OBJECT update query results.
      (setf (i-top l1) 42)
      (5am:is (equal (list l1) (query :class left :where (i-top 42))))
      (5am:is (same-set-p (list sb1 sb2) (query :class left :where (i-top 19))))
      (slot-makunbound l1 'i-top)
      (5am:is (null (query :class left :where (i-top 42))))
      (change-class l1 'right :pu-right "moved-r" :i-top 19)
      (5am:is (null (query :class left :strict t :where (i-top 19))))
      (5am:is (equal (list l1) (query :class right :strict t :where (i-top 19))))
      (delete-object l1)
      (5am:is (null (query :class right :strict t :where (i-top 19))))
      ;; Malformed filters and invalid CALL-QUERY arguments are rejected cleanly.
      (5am:signals error (call-query :select :invalid :class (find-class 'bottom)))
      (5am:signals error (call-query))
      (5am:signals error (call-query :class 'nonexistent-query-test-class))
      (5am:signals error (call-query :class 42))
      (5am:signals error (call-query :class (find-class 'top)
                                     :strict t
                                     :where '(nonexistent-slot 1)))
      (5am:is-false (well-formed-query-where-p '(:and)))
      (5am:is-false (well-formed-query-where-p '(:or)))
      (5am:is-false (well-formed-query-where-p '(:not (a 1) (b 2))))
      (5am:is-false (well-formed-query-where-p '(:atom)))
      (5am:is-false (well-formed-query-where-p :atom))
      (5am:is-false (well-formed-query-where-p '(a . b)))
      (5am:is-false (well-formed-query-where-p '(nil 1))))))

(5am:test :all-subclasses-deduplicates-diamond-hierarchy
  (destructuring-bind (top left right bottom) (hierarchy)
    (let ((from-top (all-subclasses top))
          (from-left (all-subclasses left))
          (from-bottom (all-subclasses bottom)))
      (5am:is (= 4 (length from-top)))
      (5am:is (null (set-exclusive-or (list top left right bottom) from-top :test #'eq)))
      (5am:is (equal (list left bottom) from-left))
      (5am:is (equal (list bottom) from-bottom)))))
