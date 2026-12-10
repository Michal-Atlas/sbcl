;;;; Tests of FLAT-VECTOR, arrays of structures stored inline

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; While most of SBCL is derived from the CMU CL system, the test
;;;; files (like this one) were written from scratch after the fork
;;;; from CMU CL.
;;;;
;;;; This software is in the public domain and is provided with
;;;; absolutely no warranty. See the COPYING and CREDITS files for
;;;; more information.

#-flat-vector (invoke-restart 'run-tests::skip-file)

(load "compiler-test-util.lisp")

(defstruct fv-point (x 0d0 :type double-float) (y 0d0 :type double-float))

(defstruct fv-boxed a b (c nil :read-only t))

;;; Tagged and raw slots interleaved
(defstruct fv-mixed
  (a nil)
  (w 0 :type sb-ext:word)
  (d 0d0 :type double-float)
  (b nil)
  (s 0f0 :type single-float)
  (sw 0 :type sb-vm:signed-word)
  (cs #c(0f0 0f0) :type (complex single-float))
  (cd #c(0d0 0d0) :type (complex double-float))
  (c nil))

(defstruct (fv-child (:include fv-mixed)) (extra nil))

(defstruct (fv-no-default (:constructor make-fv-no-default (a))) a)

(define-flat-vector-accessors fv-point)
(define-flat-vector-accessors fv-mixed)
(define-flat-vector-accessors fv-boxed)
(define-flat-vector-accessors fv-child)

(defun mixed-instance (i)
  (make-fv-mixed :a (list i) :w (- (ash 1 64) 1 i) :d (+ i 0.5d0) :b (format nil "~D" i)
                 :s (+ i 0.25f0) :sw (- -1 i) :cs (complex (float i 1f0) -1f0)
                 :cd (complex (float i 1d0) -2d0) :c (vector i)))

(defun check-mixed (x i)
  (assert (equal (fv-mixed-a x) (list i)))
  (assert (= (fv-mixed-w x) (- (ash 1 64) 1 i)))
  (assert (= (fv-mixed-d x) (+ i 0.5d0)))
  (assert (string= (fv-mixed-b x) (format nil "~D" i)))
  (assert (= (fv-mixed-s x) (+ i 0.25f0)))
  (assert (= (fv-mixed-sw x) (- -1 i)))
  (assert (= (fv-mixed-cs x) (complex (float i 1f0) -1f0)))
  (assert (= (fv-mixed-cd x) (complex (float i 1d0) -2d0)))
  (assert (equalp (fv-mixed-c x) (vector i)))
  t)

(defun fill-mixed (n)
  (let ((fv (make-flat-vector 'fv-mixed n)))
    (dotimes (i n fv)
      (setf (flat-vector-ref fv i) (mixed-instance i)))))

(defun check-all-mixed (fv)
  (dotimes (i (flat-vector-length fv) t)
    (check-mixed (flat-vector-ref fv i) i)))

(with-test (:name (flat-vector :basics))
  (let ((fv (make-flat-vector 'fv-point 5)))
    (assert (flat-vector-p fv))
    (assert (typep fv 'flat-vector))
    (assert (eq (type-of fv) 'flat-vector))
    (assert (not (typep fv 'vector)))
    (assert (not (flat-vector-p (vector 1 2))))
    (assert (= (flat-vector-length fv) 5))
    (assert (eq (flat-vector-element-type fv) 'fv-point))
    (assert (= (sb-kernel:%flat-vector-stride fv) 2))
    ;; header + length + layout + 10 data words = 13, rounded up to 14
    (assert (= (sb-ext:primitive-object-size fv) (* 14 sb-vm:n-word-bytes)))
    (assert (search "FLAT-VECTOR FV-POINT 5" (princ-to-string fv)))
    (dotimes (i 5)
      (let ((p (flat-vector-ref fv i)))
        (assert (and (= (fv-point-x p) 0d0) (= (fv-point-y p) 0d0)))))))

(with-test (:name (flat-vector :zero-length))
  (let ((fv (make-flat-vector 'fv-mixed 0)))
    (assert (= (flat-vector-length fv) 0))
    (assert (= (sb-ext:primitive-object-size fv) (* 4 sb-vm:n-word-bytes)))
    (assert-error (flat-vector-ref fv 0))))

(with-test (:name (flat-vector :initial-element))
  (let* ((proto (make-fv-boxed :a 1 :b "two" :c 'three))
         (fv (make-flat-vector 'fv-boxed 3 :initial-element proto)))
    (dotimes (i 3)
      (let ((x (flat-vector-ref fv i)))
        (assert (not (eq x proto)))
        (assert (equalp x proto))
        (assert (eq (fv-boxed-b x) (fv-boxed-b proto)))))
    ;; elements are independent
    (setf (fv-boxed-a-at fv 1) 42)
    (assert (eql (fv-boxed-a-at fv 0) 1))
    (assert (eql (fv-boxed-a-at fv 1) 42))
    (assert (eql (fv-boxed-a proto) 1))))

(with-test (:name (flat-vector :copy-in-copy-out))
  (let ((fv (fill-mixed 10)))
    (check-all-mixed fv)
    ;; copy-out gives a fresh instance each time
    (assert (not (eq (flat-vector-ref fv 3) (flat-vector-ref fv 3))))
    (assert (equalp (flat-vector-ref fv 3) (mixed-instance 3)))
    ;; storing doesn't retain the instance
    (let ((x (mixed-instance 99)))
      (setf (flat-vector-ref fv 3) x)
      (setf (fv-mixed-d x) 0d0)
      (assert (= (fv-mixed-d-at fv 3) 99.5d0)))))

(with-test (:name (flat-vector :slot-accessors))
  (let ((fv (fill-mixed 4)))
    (dotimes (i 4)
      (assert (equal (fv-mixed-a-at fv i) (list i)))
      (assert (= (fv-mixed-w-at fv i) (- (ash 1 64) 1 i)))
      (assert (= (fv-mixed-d-at fv i) (+ i 0.5d0)))
      (assert (= (fv-mixed-s-at fv i) (+ i 0.25f0)))
      (assert (= (fv-mixed-sw-at fv i) (- -1 i)))
      (assert (= (fv-mixed-cs-at fv i) (complex (float i 1f0) -1f0)))
      (assert (= (fv-mixed-cd-at fv i) (complex (float i 1d0) -2d0))))
    (setf (fv-mixed-w-at fv 2) most-positive-word
          (fv-mixed-sw-at fv 2) most-negative-fixnum
          (fv-mixed-d-at fv 2) -3.75d0
          (fv-mixed-s-at fv 2) 1.5f0
          (fv-mixed-cs-at fv 2) #c(3f0 4f0)
          (fv-mixed-cd-at fv 2) #c(5d0 6d0)
          (fv-mixed-b-at fv 2) :bee)
    (let ((x (flat-vector-ref fv 2)))
      (assert (= (fv-mixed-w x) most-positive-word))
      (assert (= (fv-mixed-sw x) most-negative-fixnum))
      (assert (= (fv-mixed-d x) -3.75d0))
      (assert (= (fv-mixed-s x) 1.5f0))
      (assert (= (fv-mixed-cs x) #c(3f0 4f0)))
      (assert (= (fv-mixed-cd x) #c(5d0 6d0)))
      (assert (eq (fv-mixed-b x) :bee)))
    ;; neighbours untouched
    (check-mixed (flat-vector-ref fv 1) 1)
    (check-mixed (flat-vector-ref fv 3) 3)
    ;; read-only slots get no writer
    (assert (fboundp 'fv-boxed-c-at))
    (assert (not (fboundp '(setf fv-boxed-c-at))))))

(with-test (:name (flat-vector :slot-by-name))
  (let ((fv (fill-mixed 3)))
    (assert (= (flat-vector-slot fv 1 'd) 1.5d0))
    (assert (= (flat-vector-slot fv 1 "W") (- (ash 1 64) 2)))
    (assert (= (flat-vector-slot fv 2 'cd) #c(2d0 -2d0)))
    (setf (flat-vector-slot fv 1 'd) 7d0
          (flat-vector-slot fv 1 'cs) #c(1f0 2f0)
          (flat-vector-slot fv 1 'a) :x)
    (assert (= (fv-mixed-d-at fv 1) 7d0))
    (assert (= (fv-mixed-cs-at fv 1) #c(1f0 2f0)))
    (assert (eq (fv-mixed-a-at fv 1) :x))
    (assert-error (setf (flat-vector-slot fv 1 'd) 3))
    (assert-error (flat-vector-slot fv 1 'nonexistent))
    (let ((fvb (make-flat-vector 'fv-boxed 1)))
      (assert-error (setf (flat-vector-slot fvb 0 'c) 1)))))

(with-test (:name (flat-vector :inheritance))
  (let ((fv (make-flat-vector 'fv-child 2)))
    (setf (flat-vector-ref fv 1)
          (make-fv-child :a 1 :d 2d0 :extra "extra" :cd #c(1d0 1d0)))
    (assert (equal (fv-child-extra-at fv 1) "extra"))
    (assert (= (fv-child-d-at fv 1) 2d0))
    (assert (typep (flat-vector-ref fv 1) 'fv-child))
    ;; A FV-CHILD is not exactly a FV-MIXED
    (let ((fvm (make-flat-vector 'fv-mixed 1)))
      (assert-error (setf (flat-vector-ref fvm 0) (make-fv-child)))
      (assert-error (fv-mixed-d-at fv 0)))))

(with-test (:name (flat-vector :errors))
  (let ((fv (make-flat-vector 'fv-point 2)))
    (assert-error (flat-vector-ref fv 2))
    (assert-error (fv-point-x-at fv 2))
    (assert-error (setf (fv-point-x-at fv 2) 1d0))
    (assert-error (setf (flat-vector-ref fv 0) (make-fv-boxed)))
    (assert-error (setf (flat-vector-ref fv 0) 3))
    (assert-error (fv-point-x-at (make-flat-vector 'fv-boxed 1) 0))
    (assert-error (flat-vector-length (opaque-identity (vector 1))))
    (assert-error (make-flat-vector 'cons 1))
    (assert-error (make-flat-vector 'no-such-type 1))
    (assert-error (make-flat-vector 'fv-no-default 1))
    (assert-error (make-flat-vector 'fv-point 1 :initial-element (make-fv-boxed)))
    (let ((fv (make-flat-vector 'fv-no-default 2 :initial-element (make-fv-no-default 7))))
      (assert (eql (flat-vector-slot fv 1 'a) 7)))))

;;; GC must keep tagged slot values alive and update them when they move,
;;; and must leave raw words alone even if they look like pointers.
(defvar *fv*)
(defvar *weak*)

(defun install-gc-test-data (n)
  (let ((fv (make-flat-vector 'fv-mixed n)))
    (setf *weak* (make-array n))
    (dotimes (i n)
      (let ((x (mixed-instance i)))
        ;; raw words resembling tagged pointers to a live object
        (setf (fv-mixed-w x) (sb-kernel:get-lisp-obj-address (fv-mixed-a x)))
        (setf (svref *weak* i) (make-weak-pointer (fv-mixed-a x)))
        (setf (flat-vector-ref fv i) x)))
    (setf *fv* fv)
    nil))

(defun check-gc-test-data ()
  (let ((fv *fv*))
    (dotimes (i (flat-vector-length fv) t)
      (let ((a (fv-mixed-a-at fv i)))
        (assert (equal a (list i)))
        (assert (eq (weak-pointer-value (svref *weak* i)) a))
        (assert (= (fv-mixed-d-at fv i) (+ i 0.5d0)))
        (assert (string= (fv-mixed-b-at fv i) (format nil "~D" i)))
        (assert (equalp (fv-mixed-c-at fv i) (vector i)))))))

(defun raw-words-unchanged-p (old-addresses)
  (dotimes (i (flat-vector-length *fv*) t)
    (assert (= (fv-mixed-w-at *fv* i) (aref old-addresses i)))))

(defmacro with-heap-verification (&body body)
  `(let ((old (extern-alien "verify_gens" char)))
     (setf (extern-alien "verify_gens" char) 0)
     (unwind-protect (progn ,@body)
       (setf (extern-alien "verify_gens" char) old))))

(with-test (:name (flat-vector :gc))
  (with-heap-verification
    (dolist (n '(10 1000 100000)) ; the last is a large object
      (install-gc-test-data n)
      (let ((raw (map 'vector (lambda (i) (fv-mixed-w-at *fv* i))
                      (loop for i below n collect i))))
        (gc)
        (check-gc-test-data)
        (raw-words-unchanged-p raw)
        (gc :full t)
        (check-gc-test-data)
        (raw-words-unchanged-p raw)
        (gc :gen 1)
        (check-gc-test-data))
      ;; Raw words holding the addresses of objects must not keep them alive.
      ;; Drop the tagged references but keep the flat vector and its raw words.
      ;; Allow for a few conservative roots on the stack.
      (dotimes (i n)
        (setf (fv-mixed-a-at *fv* i) nil))
      (gc :full t)
      (let ((survivors (count-if #'weak-pointer-value *weak*)))
        (assert (<= survivors 3)))
      (setf *fv* nil))))

;;; A store of a young object into a promoted flat vector must be seen
;;; by the next nursery collection (card marking).
(with-test (:name (flat-vector :old-to-young))
  (with-heap-verification
    (dolist (n '(50 100000))
      (setf *fv* (make-flat-vector 'fv-boxed n))
      (gc :full t)               ; *FV* is now in an old generation
      (dotimes (i n)
        (setf (fv-boxed-a-at *fv* i) (list i 'a)))
      (setf (flat-vector-ref *fv* (1- n)) (make-fv-boxed :a (list :last) :b (list :b)))
      (gc)
      (gc)
      (dotimes (i (1- n))
        (assert (equal (fv-boxed-a-at *fv* i) (list i 'a))))
      (assert (equal (fv-boxed-a-at *fv* (1- n)) (list :last)))
      (assert (equal (fv-boxed-b-at *fv* (1- n)) (list :b))))))

(with-test (:name (flat-vector :heap-walkers))
  (setf *fv* (fill-mixed 20))
  (let ((found nil))
    (sb-vm:map-allocated-objects
     (lambda (obj type size)
       (declare (ignore size))
       (when (eq obj *fv*)
         (assert (= type sb-vm:flat-vector-widetag))
         (setq found t)))
     :all)
    (assert found))
  ;; DO-REFERENCED-OBJECT visits the layout and the tagged slots only
  (let ((refs '())
        (fv *fv*)) ; must be a lexical variable
    (sb-vm::do-referenced-object (fv (lambda (x) (push x refs))))
    (assert (member (sb-kernel:find-layout 'fv-mixed) refs))
    (assert (find '(7) refs :test #'equal))
    (assert (find "7" refs :test #'equal))
    ;; the layout, and slots A, B and C of each element
    (assert (= (length refs) (1+ (* 20 3)))))
  (let ((wp (make-weak-pointer (fv-mixed-c-at *fv* 5))))
    (assert (sb-ext:search-roots wp :criterion :static :print nil))))

(with-test (:name (flat-vector :compiled-accessors-are-inlined))
  (let ((f (compile nil '(lambda (fv i)
                          (declare (optimize speed))
                          (fv-point-x-at fv i)))))
    (assert (not (member 'fv-point-x-at (ctu:find-named-callees f))))
    (assert (= (funcall f (make-flat-vector 'fv-point 1
                                            :initial-element (make-fv-point :x 4d0))
                        0)
               4d0))))
