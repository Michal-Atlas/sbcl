;;;; Taking value structures apart
;;;;
;;;; A value structure (DEFSTRUCT with the (:VALUE T) option) is immutable,
;;;; sealed, and has no identity. So the compiler may replace an instance by
;;;; its slots ("leaves"), keep those in registers in their natural untagged
;;;; representation, and allocate a fresh instance again only where one is
;;;; needed. Everything here works on IR1:
;;;;
;;;;  * A slot read from an instance that was just allocated reads the value
;;;;    that was stored instead (FORWARD-VALUE-SLOT).
;;;;  * A LET variable bound to a fresh instance, and used only to read
;;;;    slots or to pass to local functions that can take the slots instead,
;;;;    becomes one variable per leaf (MAYBE-SPLIT-VALUE-LET-VARS).
;;;;  * A parameter of a local function (with no external entry point) used
;;;;    the same way becomes one parameter per leaf, so the leaves are passed
;;;;    in registers by the local call convention
;;;;    (MAYBE-SPLIT-VALUE-PARAMS).
;;;;
;;;; Every place that splits a variable rebuilds an instance for each use
;;;; (with %MAKE-VALUE). Rebuilt instances only reach code that reads their
;;;; slots, which FORWARD-VALUE-SLOT folds, or calls that will be split too,
;;;; so no allocation is left behind.

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-C")

(defconstant-eqx +value-slot-readers+
    `(%instance-ref
      ,@(map 'list #'sb-kernel::raw-slot-data-reader-name sb-kernel::*raw-slot-data*))
  #'equal)

;;; If LVAR is (possibly through casts) the result of a call to
;;; %MAKE-STRUCTURE-INSTANCE making a value structure, and is its only use,
;;; return that call and the DD of the structure.
(defun value-struct-allocation (lvar)
  (let ((use (lvar-uses lvar)))
    ;; SPLICE-FUN-ARGS can look through one cast.
    (when (and (cast-p use) (not (cast-type-check use)))
      (setq use (lvar-uses (cast-value use))))
    (when (and (combination-p use)
               (eq (combination-kind use) :known)
               (eq (lvar-fun-name (combination-fun use)) '%make-structure-instance))
      (let ((args (combination-args use)))
        (when (and (constant-lvar-p (first args))
                   (constant-lvar-p (second args)))
          (let ((dd (lvar-value (first args)))
                (specs (lvar-value (second args))))
            (when (and (sb-kernel::defstruct-description-p dd)
                       (dd-value-p dd)
                       (dd-slots dd)
                       ;; Every slot initialized, in DD-SLOTS order.
                       (= (length specs) (length (dd-slots dd)))
                       (every (lambda (spec dsd)
                                (and (eq (car spec) :slot)
                                     (eql (cddr spec) (dsd-index dsd))))
                              specs (dd-slots dd))
                       (not (lvar-dynamic-extent lvar)))
              (values use dd))))))))

;;; Return the position among the leaves of DD of the slot at INDEX.
(defun value-slot-position (dd index)
  (position index (dd-slots dd) :key #'dsd-index))

;;;; Slot reads from fresh instances

;;; (READER (%MAKE-STRUCTURE-INSTANCE DD SPECS . LEAVES) INDEX) => the leaf
(defun forward-value-slot (instance index)
  (multiple-value-bind (allocation dd) (value-struct-allocation instance)
    (unless (and allocation (constant-lvar-p index))
      (give-up-ir1-transform))
    (let ((position (value-slot-position dd (lvar-value index))))
      (unless position
        (give-up-ir1-transform))
      (splice-fun-args instance '%make-structure-instance
                       (lambda (args) (list (nth (+ 2 position) args)))
                       t :any t)
      '(lambda (value index)
        (declare (ignore index))
        value))))

(macrolet ((def ()
             `(progn
                ,@(mapcar (lambda (reader)
                            `(deftransform ,reader ((instance index) * * :important nil)
                               "forward a slot of a value structure"
                               (forward-value-slot instance index)))
                          +value-slot-readers+))))
  (def))

;;;; Variables

;;; Is LVAR (the value of a reference to a variable holding a value
;;; structure of type DD) used in a way that lets the variable be split?
;;; That is: only to read a slot, or as the argument of a local function
;;; whose corresponding parameter can be split too.
(defun value-lvar-use-ok-p (lvar dd visited)
  (let ((dest (lvar-dest lvar)))
    (loop while (and (cast-p dest) (node-lvar dest))
          do (setq lvar (node-lvar dest)
                   dest (lvar-dest lvar)))
    (typecase dest
      (null t)
      (combination
       (let ((args (combination-args dest)))
         (case (combination-kind dest)
           (:known
            (and (eq lvar (first args))
                 (member (lvar-fun-name (combination-fun dest)) +value-slot-readers+)
                 (constant-lvar-p (second args))
                 (value-slot-position dd (lvar-value (second args)))
                 t))
           (:local
            (let ((fun (combination-lambda dest))
                  (position (position lvar args)))
              (and position
                   (value-param-candidate-p fun (nth position (lambda-vars fun))
                                            dd visited))))))))))

;;; Can VAR, a variable holding a value structure of type DD, be replaced
;;; by one variable per leaf?
(defun value-var-splittable-p (var dd visited)
  (and (lambda-var-p var)
       (not (lambda-var-deleted var))
       (not (lambda-var-sets var))
       (not (lambda-var-specvar var))
       (not (leaf-dynamic-extent var))
       (not (lambda-var-explicit-value-cell var))
       (let ((home (lambda-var-home var)))
         (every (lambda (ref)
                  (and (eq (node-component ref) (lambda-component home))
                       (or (not (node-lvar ref))
                           (value-lvar-use-ok-p (node-lvar ref) dd visited))))
                (leaf-refs var)))))

;;; Can parameter VAR of local function FUN be replaced by one parameter per
;;; leaf of DD? All callers must be known local calls.
(defun value-param-candidate-p (fun var dd visited)
  (let ((key (cons fun var)))
    (or (member key visited :test #'equal)
        (and (functional-kind-eq fun nil)
             (not (functional-entry-fun fun))
             (not (lambda-optional-dispatch fun))
             var
             (not (lambda-var-arg-info var))
             (policy (lambda-bind fun) (< debug 2))
             (let ((n (length (lambda-vars fun)))
                   (position (position var (lambda-vars fun)))
                   (type (specifier-type (dd-name dd))))
               (every (lambda (ref)
                        (let ((call (node-dest ref)))
                          (and (combination-p call)
                               (eq (combination-kind call) :local)
                               (eq (lvar-uses (combination-fun call)) ref)
                               (= (length (combination-args call)) n)
                               (let ((arg (nth position (combination-args call))))
                                 (and arg (csubtypep (lvar-type arg) type))))))
                      (leaf-refs fun)))
             (value-var-splittable-p var dd (cons key visited))))))

;;; Make the variables for the leaves of VAR, a variable holding a value
;;; structure of type DD.
(defun make-value-leaf-vars (var dd home)
  (mapcar (lambda (dsd)
            (let ((leaf (make-lambda-var
                         (make-symbol (concatenate 'string
                                                   (string (leaf-source-name var))
                                                   "."
                                                   (string (dsd-name dsd))))
                         :type (specifier-type (dsd-type dsd)))))
              (setf (lambda-var-home leaf) home)
              leaf))
          (dd-slots dd)))

;;; Replace every reference to VAR by a fresh instance made from LEAF-VARS.
;;; The reference itself becomes the reference to the first leaf.
(defun rebuild-value-refs (var dd leaf-vars)
  (dolist (ref (copy-list (leaf-refs var)))
    (cond ((node-lvar ref)
           (filter-lvar (node-lvar ref)
                        (lambda (placeholder)
                          `(%make-value ,(dd-name dd) ,placeholder ,@(rest leaf-vars))))
           ;; :RECKLESSLY derives the type from scratch: the reference
           ;; held a structure and now holds a leaf of a different type.
           (change-ref-leaf ref (first leaf-vars) :recklessly t))
          (t
           (delete-ref ref)
           (unlink-node ref)))))

;;; Replace the variable VAR in the variables of FUN by LEAF-VARS.
(defun replace-lambda-var (fun var leaf-vars)
  (setf (lambda-vars fun)
        (loop for v in (lambda-vars fun)
              if (eq v var) append leaf-vars
              else collect v)))

;;; Called when the arguments of CALL, a call to the LET lambda FUN, change.
;;; Split each variable of FUN bound to a fresh value structure.
(defun maybe-split-value-let-vars (call fun)
  (when (and (functional-kind-eq fun let)
             (policy call (< debug 2)))
    (loop for var in (copy-list (lambda-vars fun))
          for arg in (copy-list (combination-args call))
          do (when arg
               (multiple-value-bind (allocation dd) (value-struct-allocation arg)
                 (when (and allocation
                            (leaf-refs var)
                            (value-var-splittable-p var dd nil))
                   ;; Bind the leaves instead of the instance, then make
                   ;; the references to VAR use them. (In the other order,
                   ;; VAR would have no references for a moment, and its
                   ;; binding could be deleted.)
                   (let ((leaf-vars (make-value-leaf-vars var dd fun)))
                     (splice-fun-args arg '%make-structure-instance #'cddr nil :any t)
                     (replace-lambda-var fun var leaf-vars)
                     (setf (lambda-var-deleted var) t)
                     (rebuild-value-refs var dd leaf-vars)
                     (reoptimize-node call))))))))

;;; Called when the arguments of a local call to FUN change.
;;; Split each parameter of FUN that holds a value structure.
(defun maybe-split-value-params (fun)
  (when (and (functional-kind-eq fun nil)
             (not (functional-entry-fun fun))
             (leaf-refs fun))
    (loop for var in (copy-list (lambda-vars fun))
          for position from 0
          do (let ((dd (value-param-dd fun position)))
               (when (and dd (value-param-candidate-p fun var dd nil))
                 (split-value-param fun var position dd))))))

;;; If argument POSITION of every call to FUN is of a single value structure
;;; type, return its DD.
(defun value-param-dd (fun position)
  (let ((dd nil))
    (dolist (ref (leaf-refs fun) dd)
      (let ((call (node-dest ref)))
        (unless (and (combination-p call)
                     (eq (combination-kind call) :local))
          (return nil))
        (let* ((arg (nth position (combination-args call)))
               (type (and arg (lvar-type arg)))
               (this (and (classoid-p type)
                          (value-structure-classoid-p type)
                          (value-struct-dd (classoid-name type)))))
          (cond ((not this) (return nil))
                ((not dd) (setq dd this))
                ((neq dd this) (return nil))))))))

(defun split-value-param (fun var position dd)
  (let ((calls (mapcar #'node-dest (leaf-refs fun)))
        (rebuilt nil))
    ;; Arguments must be fresh instances to splice their leaves into the
    ;; call. Rebuild any other argument, except references to VAR itself
    ;; (recursive calls), which REBUILD-VALUE-REFS takes care of. Then wait
    ;; to be called again.
    (dolist (call calls)
      (let ((arg (nth position (combination-args call))))
        (unless (or (value-struct-allocation arg)
                    (let ((use (lvar-uses arg)))
                      (and (ref-p use) (eq (ref-leaf use) var))))
          (setq rebuilt t)
          (filter-lvar arg
                       (lambda (placeholder)
                         (let ((temp (gensym "VALUE")))
                           `(let ((,temp (the ,(dd-name dd) ,placeholder)))
                              (%make-value
                               ,(dd-name dd)
                               ,@(mapcar (lambda (dsd)
                                           `(truly-the ,(dsd-type dsd)
                                                       (,(dsd-primitives dsd dd)
                                                        ,temp ,(dsd-index dsd))))
                                         (dd-slots dd))))))))))
    (when rebuilt
      (return-from split-value-param))
    (let ((leaf-vars (make-value-leaf-vars var dd fun)))
      ;; VAR is going away: don't let deleting its references do anything.
      (setf (lambda-var-deleted var) t)
      (rebuild-value-refs var dd leaf-vars)
      (dolist (call calls)
        (let ((arg (nth position (combination-args call))))
          (unless (value-struct-allocation arg)
            ;; Can't happen unless something moved under us: undo nothing,
            ;; just bail out before changing the lambda.
            (bug "Argument of a split value parameter is not a fresh instance"))
          (splice-fun-args arg '%make-structure-instance #'cddr nil :any t)
          (reoptimize-node call)))
      (replace-lambda-var fun var leaf-vars))))

;;;; Equality
;;;;
;;;; A value structure has no identity: the compiler copies, boxes and
;;;; unboxes it freely. So EQL compares the leaves, and EQ is an error when
;;;; either argument is known to be a value structure.

;;; If TYPE is a value structure type, return its DD.
(defun value-type-dd (type)
  (when (value-struct-type-p type)
    (value-struct-dd (classoid-name type))))

;;; (EQL X Y) where X is known to be a value structure of type DD.
(defun value-struct-eql-form (dd x y)
  (let ((name (dd-name dd)))
    `(and (typep ,y ',name)
          (let ((,x (truly-the ,name ,x))
                (,y (truly-the ,name ,y)))
            (and ,@(mapcar (lambda (dsd)
                             (let ((reader (dsd-primitives dsd dd))
                                   (type (dsd-type dsd))
                                   (index (dsd-index dsd)))
                               `(eql (truly-the ,type (,reader ,x ,index))
                                     (truly-the ,type (,reader ,y ,index)))))
                           (dd-slots dd))
                 t)))))

;;; These come before the EQL transform in srctran, which would turn EQL
;;; into EQ for a non-number.
(deftransform eql ((x y) (instance t) * :important nil)
  "compare value structures slot by slot"
  (let ((dd (value-type-dd (lvar-type x))))
    (unless dd (give-up-ir1-transform))
    (value-struct-eql-form dd 'x 'y)))

(deftransform eql ((x y) (t instance) * :important nil)
  "compare value structures slot by slot"
  (let ((dd (value-type-dd (lvar-type y))))
    (unless dd (give-up-ir1-transform))
    (value-struct-eql-form dd 'y 'x)))

(defun value-struct-eq-error (node x y)
  (let ((type (find-if #'value-struct-type-p (list (lvar-type x) (lvar-type y)))))
    (unless type (give-up-ir1-transform))
    (let ((*compiler-error-context* node))
      (compiler-warn "EQ is not defined on value structures (~S has no identity).~
                      ~%Use EQL or EQUALP instead."
                     (classoid-name type)))
    '(error 'value-struct-identity-error :objects (list x y))))

(deftransform eq ((x y) (instance t) * :node node :important nil)
  "signal an error: value structures have no identity"
  (value-struct-eq-error node x y))

(deftransform eq ((x y) (t instance) * :node node :important nil)
  "signal an error: value structures have no identity"
  (value-struct-eq-error node x y))
