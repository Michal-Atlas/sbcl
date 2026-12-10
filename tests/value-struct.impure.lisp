;;;; Value structures: DEFSTRUCT with the (:VALUE T) option

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is in the public domain and is provided with
;;;; absolutely no warranty. See the COPYING and CREDITS files for
;;;; more information.

(load "compiler-test-util.lisp")

(defstruct (vec2 (:value t))
  (x 0d0 :type double-float)
  (y 0d0 :type double-float))

(defstruct (segment (:value t))
  (a (make-vec2) :type vec2)
  (b (make-vec2) :type vec2)
  (tag nil))

(defstruct body
  (pos (make-vec2) :type vec2)
  (mass 1d0 :type double-float))

(defstruct (sub-body (:include body))
  (vel (make-vec2) :type vec2))

(declaim (inline vec2+ vec2*))
(defun vec2+ (a b)
  (make-vec2 :x (+ (vec2-x a) (vec2-x b)) :y (+ (vec2-y a) (vec2-y b))))
(defun vec2* (a k)
  (declare (double-float k))
  (make-vec2 :x (* k (vec2-x a)) :y (* k (vec2-y a))))

;;;; Definition and runtime behavior

(with-test (:name (:value-struct :classes))
  (let ((classoid (sb-kernel:find-classoid 'vec2)))
    (assert (sb-kernel:value-structure-classoid-p classoid))
    (assert (eq (sb-kernel:classoid-state classoid) :sealed)))
  (assert (typep (class-of (make-vec2)) 'sb-ext:value-structure-class))
  (assert (typep (find-class 'vec2) 'structure-class))
  (assert (typep (make-vec2) 'structure-object))
  (assert (not (typep (find-class 'body) 'sb-ext:value-structure-class))))

(with-test (:name (:value-struct :read-only))
  (assert (fboundp 'vec2-x))
  (assert (not (fboundp '(setf vec2-x))))
  (let ((v (make-vec2 :x 1d0 :y 2d0)))
    (assert (eql (vec2-x (copy-vec2 v)) 1d0))
    (assert (eql (vec2-y v) 2d0))))

(with-test (:name (:value-struct :invalid-definitions))
  (flet ((fails (form)
           (assert (nth-value 1 (ignore-errors (macroexpand-1 form))))))
    (fails '(defstruct (bad1 (:include vec2))))
    (fails '(defstruct (bad2 (:value t) (:type list)) a))
    (fails '(defstruct (bad3 (:value t) (:include body))))))

(with-test (:name (:value-struct :inline-nesting))
  (let ((s (make-segment :a (make-vec2 :x 1d0 :y 2d0)
                         :b (make-vec2 :x 3d0 :y 4d0)
                         :tag :hi)))
    ;; Four leaves and the tag, and no pointer to a VEC2.
    (assert (= (length (sb-kernel:dd-slots (sb-kernel:find-defstruct-description
                                            'segment)))
               5))
    (assert (eql (vec2-y (segment-b s)) 4d0))
    (assert (typep (segment-a s) 'vec2))
    (assert (equalp (segment-a s) (make-vec2 :x 1d0 :y 2d0)))
    (assert (string= (princ-to-string s)
                     "#S(SEGMENT :A #S(VEC2 :X 1.0d0 :Y 2.0d0) :B #S(VEC2 :X 3.0d0 :Y 4.0d0) :TAG HI)"))))

(with-test (:name (:value-struct :inline-in-ordinary-struct))
  (let ((b (make-sub-body :pos (make-vec2 :x 1d0 :y 2d0)
                          :vel (make-vec2 :x 0.5d0 :y 0d0))))
    (setf (body-pos b) (vec2+ (body-pos b) (sub-body-vel b)))
    (assert (eql (vec2-x (body-pos b)) 1.5d0))
    (assert (eql (vec2-y (body-pos b)) 2d0))
    (assert (eql (body-mass b) 1d0))))

;;;; Equality

(defun vec2-eql (a b) (declare (vec2 a b)) (eql a b))
(defun vec2-eql-t (a b) (declare (vec2 a)) (eql a b))

(with-test (:name (:value-struct eql))
  (assert (vec2-eql (make-vec2 :x 1d0) (make-vec2 :x 1d0)))
  (assert (not (vec2-eql (make-vec2 :x 1d0) (make-vec2 :x 2d0))))
  (assert (vec2-eql-t (make-vec2 :x 1d0) (make-vec2 :x 1d0)))
  (assert (not (vec2-eql-t (make-vec2 :x 1d0) 1d0)))
  ;; Like numbers: -0.0 is not EQL to 0.0
  (assert (not (vec2-eql (make-vec2 :x -0d0) (make-vec2 :x 0d0))))
  (assert (equalp (make-vec2 :x 1d0) (make-vec2 :x 1d0))))

(with-test (:name (:value-struct eq :warning))
  (multiple-value-bind (fun failure-p warnings)
      (checked-compile '(lambda (a b) (declare (vec2 a)) (eq a b))
                       :allow-warnings t)
    (assert failure-p)
    (assert (= (length warnings) 1))
    (assert-error (funcall fun (make-vec2) (make-vec2))
                  sb-ext:value-struct-identity-error)))

;;;; Decomposition: no allocation

(defun local-function-args (n)
  (declare (fixnum n))
  (labels ((len2 (v) (+ (* (vec2-x v) (vec2-x v)) (* (vec2-y v) (vec2-y v)))))
    (declare (notinline len2))
    (let ((acc 0d0))
      (declare (double-float acc))
      (dotimes (i n)
        (let ((v (vec2* (make-vec2 :x 3d0 :y 4d0) (float i 1d0))))
          (incf acc (len2 v))))
      ;; A fixnum, so that returning the result doesn't allocate.
      (values (truncate acc)))))

(defun slot-arithmetic (a b)
  (declare (vec2 a b))
  (let ((c (vec2+ a (vec2* b 2d0))))
    (values (truncate (+ (vec2-x c) (vec2-y c))))))

(defun step-body (b)
  (declare (body b))
  (setf (body-pos b) (vec2+ (body-pos b) (vec2* (body-pos b) 0.5d0)))
  nil)

(with-test (:name (:value-struct :results))
  (assert (eql (local-function-args 3) (* 25 (+ 0 1 4))))
  (assert (eql (slot-arithmetic (make-vec2 :x 1d0 :y 1d0) (make-vec2 :x 1d0 :y 2d0))
               8))
  (let ((b (make-body :pos (make-vec2 :x 2d0 :y 4d0))))
    (step-body b)
    (assert (equalp (body-pos b) (make-vec2 :x 3d0 :y 6d0)))))

(with-test (:name (:value-struct :no-consing))
  (let ((a (make-vec2 :x 1d0 :y 1d0))
        (b (make-vec2 :x 1d0 :y 2d0))
        (body (make-body)))
    (ctu:assert-no-consing (local-function-args 100))
    (ctu:assert-no-consing (slot-arithmetic a b))
    (ctu:assert-no-consing (step-body body))
    (ctu:assert-no-consing (vec2-eql a b))))

;;;; Escape

(defvar *saved*)

(with-test (:name (:value-struct :escape))
  (let* ((a (make-vec2 :x 1d0 :y 2d0))
         (list (list (vec2+ a a) (vec2* a 3d0))))
    (setq *saved* (vec2+ a (first list)))
    (sb-ext:gc :full t)
    (assert (equalp list (list (make-vec2 :x 2d0 :y 4d0) (make-vec2 :x 3d0 :y 6d0))))
    (assert (equalp *saved* (make-vec2 :x 3d0 :y 6d0)))))
