;;;; FLAT-VECTOR: arrays of structures stored inline

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-KERNEL")

;;; A FLAT-VECTOR holds a fixed number of elements of one DEFSTRUCT type,
;;; laid out contiguously like a C array of structs. Each element occupies
;;; STRIDE words, being exactly the slot words of an instance of the
;;; structure (without its header), so raw slots stay unboxed.
;;;
;;;   word 0   header: FLAT-VECTOR-WIDETAG, STRIDE in the high 32 bits
;;;   word 1   number of elements (fixnum)
;;;   word 2   the structure's LAYOUT (0 while being allocated)
;;;   word 3+  element I, slot word J is data word I*STRIDE+J
;;;
;;; The GC reads the layout's bitmap to know which data words are tagged.
;;; Elements have no identity: FLAT-VECTOR-REF returns a fresh copy.
;;;
;;; This relies on #+compact-instance-header, where an instance's layout
;;; is in its header and slot word J of an instance is slot index J.
#-compact-instance-header (error "FLAT-VECTOR requires compact instance headers")

(declaim (inline %flat-vector-stride))
(defun %flat-vector-stride (fv)
  (declare (flat-vector fv))
  (truly-the index (ash (get-header-data fv) (- sb-vm:n-widetag-bits 32))))

(defun flat-vector-element-type (fv)
  "Return the name of the structure type whose instances `FV` stores."
  (declare (flat-vector fv))
  (classoid-name (layout-classoid (%flat-vector-layout fv))))

(defun flat-vector-length (fv)
  "Return the number of elements in `FV`."
  (flat-vector-length fv))

;;; Return the layout of the structure named TYPE, or signal an error if
;;; TYPE can not be the element type of a FLAT-VECTOR.
(defun flat-vector-element-layout (type)
  (let ((classoid (find-classoid type nil)))
    (unless (and (structure-classoid-p classoid)
                 (classoid-layout classoid)
                 (csubtypep classoid (specifier-type 'structure-object)))
      (error "~S does not name a structure type that can be stored in a FLAT-VECTOR"
             type))
    (let ((layout (classoid-layout classoid)))
      (when (layout-invalid layout)
        (error "~S has an obsolete layout" type))
      layout)))

;;; Allocate a FLAT-VECTOR of LENGTH elements of the structure described by
;;; LAYOUT. Every data word is 0.
(defun %allocate-flat-vector (layout length)
  (declare (layout layout) (index length))
  (let* ((stride (dd-length (layout-dd layout)))
         (ndata (* length stride)))
    (declare (type (integer 0 #.sb-vm:instance-length-mask) stride))
    (unless (< ndata array-dimension-limit)
      (error "A FLAT-VECTOR of ~D element~:P of type ~S is too large"
             length (layout-classoid-name layout)))
    ;; The header must carry STRIDE from the moment of allocation, as the GC
    ;; needs it to compute the object's size. The vector allocator writes our
    ;; widetag and stride as the header word, and LENGTH as the length slot.
    ;; 1+ for the layout slot. Heap memory is prezeroed.
    (let ((fv (truly-the flat-vector
                         (%primitive sb-vm::allocate-vector-on-heap
                                     #+ubsan nil
                                     (logior sb-vm:flat-vector-widetag (ash stride 32))
                                     length
                                     (truly-the index (1+ ndata))))))
      (%set-flat-vector-layout fv layout)
      fv)))

;;; For heap walkers which SETF the place given by DO-REFERENCED-OBJECT
(defun (setf %flat-vector-ref) (new-value fv index)
  (declare (flat-vector fv) (index index))
  (%flat-vector-set fv index new-value)
  new-value)

(defmacro flat-vector-layout (fv)
  `(truly-the layout (%flat-vector-layout ,fv)))

;;; Signal an error unless INDEX is a valid element index of FV.
(declaim (inline check-flat-vector-index))
(defun check-flat-vector-index (fv index)
  (declare (flat-vector fv) (index index))
  (let ((length (flat-vector-length fv)))
    (unless (< index length)
      (error 'simple-type-error
             :datum index :expected-type `(integer 0 (,length))
             :format-control "Invalid index ~W for ~S, should be a non-negative integer below ~W."
             :format-arguments (list index fv length)))))

;;; Copy the slot words of INSTANCE into element INDEX of FV.
;;; The caller has checked the layout and the index.
(defun %flat-vector-store-instance (fv index instance)
  (declare (flat-vector fv) (index index) (instance instance))
  (let* ((stride (%flat-vector-stride fv))
         (base (* index stride)))
    ;; As in COPY-STRUCTURE, raw words can be moved through descriptor
    ;; registers on x86-64: the GC treats registers conservatively.
    (dotimes (j stride fv)
      (%flat-vector-set fv (+ base j) (%instance-ref instance j)))))

(defun make-flat-vector (type length &key (initial-element nil initial-element-p))
  "Make a FLAT-VECTOR holding LENGTH instances of the structure named TYPE,
stored inline. Every element is initialized as a copy of INITIAL-ELEMENT,
which must be of exactly that type. If INITIAL-ELEMENT is not given, it is
made by calling TYPE's default constructor with no arguments."
  (declare (index length))
  (let* ((layout (flat-vector-element-layout type))
         (template
           (cond (initial-element-p initial-element)
                 ((dd-default-constructor (layout-dd layout))
                  (funcall (dd-default-constructor (layout-dd layout))))
                 (t
                  (error "~S has no default constructor; supply an :INITIAL-ELEMENT"
                         type)))))
    (unless (and (%instancep template) (eq (%instance-layout template) layout))
      (error 'simple-type-error
             :datum template :expected-type type
             :format-control "The initial element ~S is not of type ~S"
             :format-arguments (list template type)))
    (let ((fv (%allocate-flat-vector layout length)))
      (dotimes (i length fv)
        (%flat-vector-store-instance fv i template)))))

(defun flat-vector-ref (fv index)
  "Return a fresh structure instance which is a copy of element INDEX of `FV`."
  (declare (flat-vector fv) (index index))
  (check-flat-vector-index fv index)
  (let* ((layout (flat-vector-layout fv))
         (stride (%flat-vector-stride fv))
         (base (* index stride))
         (instance (%new-instance* layout stride)))
    (dotimes (j stride instance)
      (%instance-set instance j (%flat-vector-ref fv (+ base j))))))

(defun (setf flat-vector-ref) (new-value fv index)
  "Copy the slots of NEW-VALUE, a structure instance of `FV`'s element type,
into element INDEX of `FV`. Return NEW-VALUE."
  (declare (flat-vector fv) (index index))
  (check-flat-vector-index fv index)
  (unless (and (%instancep new-value)
               (eq (%instance-layout new-value) (flat-vector-layout fv)))
    (error 'simple-type-error
           :datum new-value :expected-type (flat-vector-element-type fv)
           :format-control "~S is not of type ~S"
           :format-arguments (list new-value (flat-vector-element-type fv))))
  (%flat-vector-store-instance fv index new-value)
  new-value)

;;;; Access to one slot of one element

;;; Raw slots are accessed through a SAP at the slot's address, so that the
;;; bits are stored exactly as in an instance's raw slot. With-pinned-objects
;;; keeps FV from moving.

(defmacro %flat-vector-slot-sap-ref (fv word-index raw-type)
  (with-unique-names (sap offset)
    (flet ((ref (accessor &optional (byte-offset 0))
             `(,accessor ,sap (+ ,offset ,byte-offset))))
      `(let ((,offset (+ (- (* sb-vm:flat-vector-data-offset sb-vm:n-word-bytes)
                            sb-vm:other-pointer-lowtag)
                         (* ,word-index sb-vm:n-word-bytes))))
         (with-pinned-objects (,fv)
           (let ((,sap (int-sap (get-lisp-obj-address ,fv))))
             ,(ecase raw-type
                (sb-vm:signed-word (ref 'signed-sap-ref-word))
                (single-float (ref 'sap-ref-single))
                (double-float (ref 'sap-ref-double))
                (complex-single-float
                 `(complex ,(ref 'sap-ref-single) ,(ref 'sap-ref-single 4)))
                (complex-double-float
                 `(complex ,(ref 'sap-ref-double) ,(ref 'sap-ref-double 8))))))))))

(defmacro %flat-vector-slot-sap-set (fv word-index raw-type value)
  (with-unique-names (sap offset val)
    (flet ((store (accessor part &optional (byte-offset 0))
             `(setf (,accessor ,sap (+ ,offset ,byte-offset)) ,part)))
      `(let ((,offset (+ (- (* sb-vm:flat-vector-data-offset sb-vm:n-word-bytes)
                            sb-vm:other-pointer-lowtag)
                         (* ,word-index sb-vm:n-word-bytes)))
             (,val ,value))
         (with-pinned-objects (,fv)
           (let ((,sap (int-sap (get-lisp-obj-address ,fv))))
             ,@(ecase raw-type
                 (sb-vm:signed-word (list (store 'signed-sap-ref-word val)))
                 (single-float (list (store 'sap-ref-single val)))
                 (double-float (list (store 'sap-ref-double val)))
                 (complex-single-float
                  (list (store 'sap-ref-single `(realpart ,val))
                        (store 'sap-ref-single `(imagpart ,val) 4)))
                 (complex-double-float
                  (list (store 'sap-ref-double `(realpart ,val))
                        (store 'sap-ref-double `(imagpart ,val) 8))))))
         ,val))))

;;; Read the slot of raw type RAW-TYPE at WORD-INDEX of FV's data.
(defmacro %flat-vector-typed-ref (fv word-index raw-type)
  (case raw-type
    ((t) `(%flat-vector-ref ,fv ,word-index))
    (sb-vm:word `(%flat-vector-raw-ref ,fv ,word-index))
    (t `(%flat-vector-slot-sap-ref ,fv ,word-index ,raw-type))))

(defmacro %flat-vector-typed-set (fv word-index raw-type value)
  (case raw-type
    ((t) (once-only ((value value))
           `(progn (%flat-vector-set ,fv ,word-index ,value) ,value)))
    (sb-vm:word (once-only ((value value))
                  `(progn (%flat-vector-raw-set ,fv ,word-index ,value) ,value)))
    (t `(%flat-vector-slot-sap-set ,fv ,word-index ,raw-type ,value))))

(defun find-flat-vector-slot (fv slot-name)
  (declare (flat-vector fv))
  (let ((dd (layout-dd (flat-vector-layout fv))))
    (or (find slot-name (dd-slots dd) :key #'dsd-name :test #'string=)
        (error "~S has no slot named ~S" (dd-name dd) slot-name))))

(defun flat-vector-slot (fv index slot-name)
  "Return the value of the slot named `SLOT-NAME` (compared by STRING=) of
element INDEX of `FV`, without copying the element. For speed, use the accessors
made by SB-EXT:DEFINE-FLAT-VECTOR-ACCESSORS."
  (declare (flat-vector fv) (index index))
  (check-flat-vector-index fv index)
  (let* ((dsd (find-flat-vector-slot fv slot-name))
         (word-index (+ (* index (%flat-vector-stride fv)) (dsd-index dsd)))
         (raw-type (dsd-raw-type dsd)))
    (macrolet ((dispatch ()
                 `(ecase raw-type
                    ,@(mapcar (lambda (type)
                                `((,type) (%flat-vector-typed-ref fv word-index ,type)))
                              '(t sb-vm:word sb-vm:signed-word single-float double-float
                                complex-single-float complex-double-float)))))
      (dispatch))))

(defun (setf flat-vector-slot) (new-value fv index slot-name)
  "Store NEW-VALUE in the slot named `SLOT-NAME` of element INDEX of `FV`."
  (declare (flat-vector fv) (index index))
  (check-flat-vector-index fv index)
  (let* ((dsd (find-flat-vector-slot fv slot-name))
         (word-index (+ (* index (%flat-vector-stride fv)) (dsd-index dsd)))
         (raw-type (dsd-raw-type dsd)))
    (when (dsd-read-only dsd)
      (error "Slot ~S of ~S is read-only" (dsd-name dsd) (flat-vector-element-type fv)))
    (unless (typep new-value (dsd-type dsd))
      (error 'simple-type-error
             :datum new-value :expected-type (dsd-type dsd)
             :format-control "~S is not of type ~S, the type of slot ~S"
             :format-arguments (list new-value (dsd-type dsd) (dsd-name dsd))))
    (macrolet ((dispatch ()
                 `(ecase raw-type
                    ,@(mapcar (lambda (type)
                                `((,type) (%flat-vector-typed-set fv word-index ,type
                                                                  new-value)))
                              '(t sb-vm:word sb-vm:signed-word single-float double-float
                                complex-single-float complex-double-float)))))
      (dispatch))))

;;; Return the index of the first data word of element INDEX of FV after
;;; checking that FV holds structures of LAYOUT and that INDEX is in bounds.
(declaim (inline %flat-vector-element-base))
(defun %flat-vector-element-base (fv index layout stride)
  (declare (flat-vector fv) (index index stride))
  (unless (eq (%flat-vector-layout fv) layout)
    (error 'simple-type-error
           :datum fv :expected-type `(flat-vector ,(layout-classoid-name layout))
           :format-control "~S does not hold elements of type ~S"
           :format-arguments (list fv (layout-classoid-name layout))))
  (check-flat-vector-index fv index)
  (truly-the index (* index stride)))

(defmacro define-flat-vector-accessors (type &key (suffix "-AT"))
  "Define an inline reader, and a SETF function unless the slot is read-only,
for each slot of the structure TYPE that has an accessor. The name is the
slot accessor's name with `SUFFIX` appended, and the arguments are a
FLAT-VECTOR and an element index. For example, after

    (defstruct point (x 0d0 :type double-float) (y 0d0 :type double-float))
    (define-flat-vector-accessors point)

`(POINT-X-AT FV 3)` reads slot `X` of element 3 of `FV`, and
`(SETF (POINT-X-AT FV 3) 1D0)` writes it. The structure must be defined
when this macro is expanded."
  (let* ((dd (or (find-defstruct-description type nil)
                 (error "~S is not a defined structure type" type)))
         (stride (dd-length dd))
         (layout-form `(load-time-value (flat-vector-element-layout ',type) t))
         (forms '()))
    (dolist (dsd (dd-slots dd))
      (let ((accessor (dsd-accessor-name dsd)))
        (when accessor
          (let ((name (symbolicate accessor suffix))
                (raw-type (dsd-raw-type dsd))
                (slot-type (dsd-type dsd))
                (slot-index (dsd-index dsd)))
            (push `(declaim (inline ,name)) forms)
            (push `(defun ,name (flat-vector index)
                     (declare (flat-vector flat-vector) (index index))
                     (let ((word (+ (%flat-vector-element-base
                                     flat-vector index ,layout-form ,stride)
                                    ,slot-index)))
                       (truly-the ,slot-type
                                  (%flat-vector-typed-ref flat-vector word ,raw-type))))
                  forms)
            (unless (dsd-read-only dsd)
              (push `(declaim (inline (setf ,name))) forms)
              (push `(defun (setf ,name) (new-value flat-vector index)
                       (declare (flat-vector flat-vector) (index index)
                                (type ,slot-type new-value))
                       (let ((word (+ (%flat-vector-element-base
                                       flat-vector index ,layout-form ,stride)
                                      ,slot-index)))
                         (%flat-vector-typed-set flat-vector word ,raw-type new-value)))
                    forms))))))
    `(progn ,@(nreverse forms) ',type)))
