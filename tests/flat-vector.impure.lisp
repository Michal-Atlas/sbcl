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
    (assert (search "FLAT-VECTOR FV-POINT 5" (let ((*print-array* nil)) (princ-to-string fv))))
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

;;;; Reading and printing: #F(TYPE (:SLOT VALUE ...) ...)

(defun print-fv (fv &rest bindings)
  (progv (loop for (var) on bindings by #'cddr collect var)
      (loop for (nil val) on bindings by #'cddr collect val)
    (let ((*package* (find-package "CL-USER")))
      (prin1-to-string fv))))

(defun round-trip (fv)
  (let* ((string (print-fv fv '*print-readably* t))
         (copy (let ((*package* (find-package "CL-USER")))
                 (read-from-string string))))
    (assert (flat-vector-p copy))
    (assert (not (eq copy fv)))
    (assert (equalp copy fv))
    copy))

(with-test (:name (flat-vector :print))
  (let ((fv (make-flat-vector 'fv-point 2)))
    (setf (fv-point-x-at fv 0) 1d0 (fv-point-y-at fv 0) 2d0)
    (assert (string= (print-fv fv '*print-pretty* nil)
                     "#F(FV-POINT (:X 1.0d0 :Y 2.0d0) (:X 0.0d0 :Y 0.0d0))"))
    (assert (string= (print-fv fv '*print-pretty* t)
                     "#F(FV-POINT (:X 1.0d0 :Y 2.0d0) (:X 0.0d0 :Y 0.0d0))"))
    (dolist (pretty '(nil t))
      (assert (string= (print-fv fv '*print-pretty* pretty '*print-length* 1)
                       "#F(FV-POINT (:X 1.0d0 ...) ...)"))
      (assert (string= (print-fv fv '*print-pretty* pretty '*print-level* 1)
                       "#F(FV-POINT # #)"))
      (assert (string= (print-fv fv '*print-pretty* pretty '*print-level* 0) "#"))
      (assert (search "#<FLAT-VECTOR FV-POINT 2 {"
                      (print-fv fv '*print-pretty* pretty '*print-array* nil)))
      ;; *PRINT-READABLY* overrides *PRINT-ARRAY* and *PRINT-LENGTH*
      (assert (string= (print-fv fv '*print-pretty* pretty '*print-array* nil
                                 '*print-length* 0 '*print-readably* t)
                       "#F(FV-POINT (:X 1.0d0 :Y 2.0d0) (:X 0.0d0 :Y 0.0d0))")))
    (assert (string= (print-fv fv '*print-pretty* t '*print-right-margin* 30)
                     (format nil "#F(FV-POINT~%   (:X 1.0d0 :Y 2.0d0)~%   (:X 0.0d0 :Y 0.0d0))")))
    (assert (string= (print-fv (make-flat-vector 'fv-point 0)) "#F(FV-POINT)"))))

(with-test (:name (flat-vector :print-unreadable-slot))
  (let ((fv (make-flat-vector 'fv-boxed 1 :initial-element (make-fv-boxed :a #'car))))
    (assert-error (print-fv fv '*print-readably* t) print-not-readable)))

(with-test (:name (flat-vector :round-trip))
  (round-trip (make-flat-vector 'fv-point 3))
  (round-trip (make-flat-vector 'fv-point 0))
  (round-trip (fill-mixed 10))
  (let ((fv (make-flat-vector 'fv-child 2)))
    (dotimes (i 2)
      (setf (flat-vector-slot fv i 'a) (list i "x" #\c 1/3)
            (fv-child-extra-at fv i) (vector i)
            (fv-child-d-at fv i) -0.5d0))
    (round-trip fv))
  (check-all-mixed (round-trip (fill-mixed 5)))
  (dolist (pretty '(nil t))
    (let ((*print-pretty* pretty))
      (check-all-mixed (read-from-string (prin1-to-string (fill-mixed 7)))))))

(with-test (:name (flat-vector :read))
  (let ((fv (read-from-string "#f(fv-point (:x 1d0) (:y 2d0) ())")))
    (assert (eq (flat-vector-element-type fv) 'fv-point))
    (assert (= (flat-vector-length fv) 3))
    (assert (equalp (map 'list (lambda (i) (list (fv-point-x-at fv i) (fv-point-y-at fv i)))
                         '(0 1 2))
                    '((1d0 0d0) (0d0 2d0) (0d0 0d0)))))
  ;; numeric argument: pad with the last element, or default elements
  (let ((fv (read-from-string "#3F(fv-point (:x 1d0) (:x 2d0))")))
    (assert (equal (loop for i below 3 collect (fv-point-x-at fv i)) '(1d0 2d0 2d0))))
  (let ((fv (read-from-string "#2F(fv-point)")))
    (assert (= (flat-vector-length fv) 2))
    (assert (= (fv-point-x-at fv 1) 0d0)))
  (assert (= (flat-vector-length (read-from-string "#0F(fv-point)")) 0))
  ;; raw slots
  (let ((fv (read-from-string
             "#F(fv-mixed (:w 18446744073709551615 :sw -5 :s 1.5 :d 2.5d0 :cs #c(1.0 2.0) :cd #c(3d0 4d0)))")))
    (assert (= (fv-mixed-w-at fv 0) (1- (ash 1 64))))
    (assert (= (fv-mixed-sw-at fv 0) -5))
    (assert (= (fv-mixed-s-at fv 0) 1.5f0))
    (assert (= (fv-mixed-d-at fv 0) 2.5d0))
    (assert (= (fv-mixed-cs-at fv 0) #c(1f0 2f0)))
    (assert (= (fv-mixed-cd-at fv 0) #c(3d0 4d0))))
  ;; *READ-SUPPRESS* skips the syntax without looking up the type
  (assert (equal (read-from-string "(#+nil #F(no-such-struct (:a 1)) 3)") '(3)))
  ;; self-evaluating
  (assert (flat-vector-p (eval (read-from-string "#F(fv-point (:x 1d0))")))))

(with-test (:name (flat-vector :read-labels))
  (let ((fv (read-from-string "#F(fv-boxed (:a #1=(q) :b #2=#F(fv-point (:x 1d0))) (:a #1# :b #2#))")))
    (assert (eq (fv-boxed-a-at fv 0) (fv-boxed-a-at fv 1)))
    (assert (equal (fv-boxed-a-at fv 0) '(q)))
    (assert (eq (fv-boxed-b-at fv 0) (fv-boxed-b-at fv 1)))
    (assert (flat-vector-p (fv-boxed-b-at fv 0))))
  ;; a list containing the flat vector which contains it
  (let ((list (read-from-string "#1=(a #F(fv-boxed (:a #1#)))")))
    (assert (eq (fv-boxed-a-at (second list) 0) list)))
  ;; *PRINT-CIRCLE* output reads back with the same sharing
  (let* ((shared (list 1 2))
         (fv (make-flat-vector 'fv-boxed 2 :initial-element (make-fv-boxed :a shared)))
         (string (let ((*print-circle* t)) (print-fv fv)))
         (copy (read-from-string string)))
    (assert (search "#1=" string))
    (assert (eq (fv-boxed-a-at copy 0) (fv-boxed-a-at copy 1)))))

(with-test (:name (flat-vector :read-errors))
  (dolist (string '("#F(no-such-struct)" "#F(cons)" "#F()" "#F fv-point"
                    "#F(fv-point (:x))" "#F(fv-point (:x 1d0 . 2))" "#F(fv-point 3)"
                    "#F(fv-point . 3)" "#1F(fv-point () ())" "#F(fv-no-default (:a 1))"))
    (assert-error (read-from-string string) reader-error))
  (assert-error (read-from-string "#F(fv-point (:z 1))"))
  (assert-error (read-from-string "#F(fv-point (:x 1))") type-error)
  (assert-error (read-from-string "`#F(fv-boxed (:a ,x))") reader-error))

(with-test (:name (flat-vector :equalp))
  (let ((a (fill-mixed 3)) (b (fill-mixed 3)))
    (assert (equalp a b))
    (assert (not (equal a b)))
    (setf (fv-mixed-d-at b 2) 0d0)
    (assert (not (equalp a b)))
    (setf (fv-mixed-d-at b 2) (fv-mixed-d-at a 2)
          (fv-mixed-b-at b 1) (string-upcase (fv-mixed-b-at b 1)))
    (assert (equalp a b))
    (assert (not (equalp a (fill-mixed 2))))
    (assert (not (equalp (make-flat-vector 'fv-mixed 0) (make-flat-vector 'fv-child 0))))
    (assert (not (equalp a (vector 1 2 3))))
    ;; the compiler must not turn EQUALP of FLAT-VECTORs into EQ
    (assert (funcall (checked-compile '(lambda (x y)
                                        (declare (flat-vector x y))
                                        (equalp x y)))
                     a b))
    (let ((h (make-hash-table :test 'equalp)))
      (setf (gethash a h) :found)
      (assert (eq (gethash b h) :found))
      (assert (eq (gethash (read-from-string (prin1-to-string a)) h) :found))
      (assert (null (gethash (fill-mixed 2) h))))))

(with-test (:name (flat-vector :compile-file))
  (with-scratch-file (fasl "fasl")
    (with-scratch-file (source "lisp")
      (with-open-file (s source :direction :output :if-exists :supersede)
        (write-string "
(defun fv-literal-1 () #F(fv-point (:x 1d0 :y -2d0) (:x 3d0)))
(defun fv-literal-2 () #F(fv-boxed (:a #1=(\"str\" 1/2 #\\c) :b #1#)))
(defun fv-literal-3 () #1F(fv-mixed))
(defun fv-literal-4 () '(#F(fv-point)))
" s))
      (with-open-file (s source :direction :output :if-exists :append)
        (let ((*package* (find-package "CL-USER")))
          (format s "(defun fv-literal-5 () ~S)~%" (fill-mixed 4))))
      (compile-file source :output-file fasl)
      (dolist (fn '(fv-literal-1 fv-literal-2 fv-literal-3 fv-literal-4 fv-literal-5))
        (fmakunbound fn))
      (load fasl)))
  (assert (equalp (funcall 'fv-literal-1)
                  (read-from-string "#F(fv-point (:x 1d0 :y -2d0) (:x 3d0))")))
  (let ((fv (funcall 'fv-literal-2)))
    (assert (equal (fv-boxed-a-at fv 0) '("str" 1/2 #\c)))
    (assert (eq (fv-boxed-a-at fv 0) (fv-boxed-b-at fv 0))))
  (assert (equalp (funcall 'fv-literal-3) (make-flat-vector 'fv-mixed 1)))
  (assert (equalp (car (funcall 'fv-literal-4)) (make-flat-vector 'fv-point 0)))
  (check-all-mixed (funcall 'fv-literal-5))
  (assert (eq (funcall 'fv-literal-1) (funcall 'fv-literal-1))))

(with-test (:name (flat-vector :compile))
  (let ((fv (fill-mixed 3)))
    (assert (eq (funcall (compile nil `(lambda () ',fv))) fv))))
