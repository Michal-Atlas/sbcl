;;;; the metaclass of value structures

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.

;;;; This software is in the public domain and is provided with absolutely
;;;; no warranty. See the COPYING and CREDITS files for more information.

(in-package "SB-PCL")

;;; The class of a structure defined with DEFSTRUCT (:VALUE T): immutable,
;;; sealed, and without identity. It is a STRUCTURE-CLASS in every other
;;; respect.
(defclass value-structure-class (structure-class) ()
  (:documentation
   "The metaclass of structures defined by DEFSTRUCT with the (:VALUE T)
option. Their instances are immutable and have no identity: EQL and
EQUALP compare them slot by slot, and EQ on them is an error."))

(defmethod validate-superclass ((class value-structure-class)
                                (superclass structure-class))
  t)
