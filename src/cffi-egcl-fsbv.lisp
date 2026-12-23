;;;; -*- Mode: lisp; indent-tabs-mode: nil -*-
;;;
;;; cffi-egcl-fsbv.lisp --- Structures by value on EGCL.
;;;
;;; Copyright (C) 2026, Anthony Green  <green@moxielogic.com>
;;;
;;; Permission is hereby granted, free of charge, to any person
;;; obtaining a copy of this software and associated documentation
;;; files (the "Software"), to deal in the Software without
;;; restriction, including without limitation the rights to use, copy,
;;; modify, merge, publish, distribute, sublicense, and/or sell copies
;;; of the Software, and to permit persons to whom the Software is
;;; furnished to do so, subject to the following conditions:
;;;
;;; The above copyright notice and this permission notice shall be
;;; included in all copies or substantial portions of the Software.
;;;
;;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
;;; EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
;;; MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
;;; NONINFRINGEMENT.  IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT
;;; HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY,
;;; WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
;;; OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
;;; DEALINGS IN THE SOFTWARE.
;;;

(in-package #:cffi)

;;;
;;; EGCL passes and returns aggregates through
;;; EGCL-FFI:FOREIGN-CALL-BUFFERED, which takes the address of each
;;; argument and the address of storage for the result, and applies the
;;; target ABI's aggregate rules itself.  That replaces what cffi-libffi
;;; does elsewhere, so an EGCL image needs neither libffi nor a C compiler
;;; to call a function that takes or returns a structure by value.
;;;
;;; The runtime lays a structure out itself from a description of its
;;; fields, so the description this file builds is checked against the
;;; layout CFFI computed: same size, same alignment, same field offsets.
;;; A structure whose slots CFFI placed somewhere else — an explicit
;;; :OFFSET or :SIZE, for instance — is reported instead of called, since
;;; inserting padding fields to make the offsets agree would change how
;;; the ABI classifies the structure and quietly call it wrongly.
;;;

(define-condition egcl-aggregate-error (cffi-error simple-error) ()
  (:documentation "Signalled when EGCL cannot describe a foreign
aggregate type to its ABI layer."))

(defun egcl-aggregate-error (format-control &rest format-arguments)
  (error 'egcl-aggregate-error
         :format-control format-control
         :format-arguments format-arguments))

;;;# Describing a type to the runtime

(defun egcl-slot-count (slot)
  "The number of consecutive elements SLOT holds."
  (if (typep slot 'aggregate-struct-slot)
      (slot-count slot)
      1))

(defun egcl-type-descriptor (type)
  "Return the EGCL-FFI type descriptor for the CFFI type TYPE.

Scalars and pointers are keywords; a structure or union is a list of its
fields.  An array becomes its elements in order: the ABI classifies an
array by its elements, and the runtime has no array descriptor."
  (let ((parsed (ensure-parsed-base-type type)))
    (typecase parsed
      (foreign-union-type
       (list* :union (mapcar (lambda (slot)
                               (egcl-slot-descriptor slot parsed))
                             (slots-in-order parsed))))
      (foreign-struct-type
       (egcl-struct-descriptor parsed))
      (foreign-array-type
       (let ((element (egcl-type-descriptor (element-type parsed)))
             (count (reduce #'* (dimensions parsed))))
         (if (= count 1)
             element
             (list* :struct (make-list count :initial-element element)))))
      (t (cffi-sys::egcl-type (canonicalize parsed))))))

(defun egcl-slot-descriptor (slot struct-type)
  "The descriptor for one element of SLOT, checked for describability."
  (handler-case (egcl-type-descriptor (slot-type slot))
    (error (error)
      (egcl-aggregate-error
       "Cannot describe slot ~S of ~S to EGCL's ABI layer: ~A"
       (slot-name slot) (unparse-type struct-type) error))))

(defun egcl-struct-descriptor (type)
  "Describe the structure TYPE as an EGCL-FFI descriptor, or signal a
EGCL-AGGREGATE-ERROR if the runtime would lay it out differently than
CFFI did."
  (let ((fields '())
        (offset 0))
    (dolist (slot (slots-in-order type))
      (let* ((descriptor (egcl-slot-descriptor slot type))
             (count (egcl-slot-count slot))
             (size (egcl-ffi:foreign-type-size descriptor))
             (alignment (egcl-ffi:foreign-type-alignment descriptor))
             (natural (* alignment (ceiling offset alignment))))
        (unless (= natural (slot-offset slot))
          (egcl-aggregate-error
           "Slot ~S of ~S is at offset ~D, but EGCL's ABI layer puts it ~
            at ~D.  EGCL cannot pass or return this type by value."
           (slot-name slot) (unparse-type type) (slot-offset slot) natural))
        (dotimes (i count)
          (push descriptor fields))
        (setf offset (+ natural (* count size)))))
    (let ((descriptor (list* :struct (nreverse fields))))
      (check-egcl-layout descriptor type)
      descriptor)))

(defun check-egcl-layout (descriptor type)
  "Signal an EGCL-AGGREGATE-ERROR unless DESCRIPTOR has the size and
alignment CFFI computed for TYPE."
  (let ((size (egcl-ffi:foreign-type-size descriptor))
        (alignment (egcl-ffi:foreign-type-alignment descriptor)))
    (unless (and (= size (foreign-type-size type))
                 (= alignment (foreign-type-alignment type)))
      (egcl-aggregate-error
       "~S is ~D byte~:P aligned to ~D for CFFI, but ~D byte~:P aligned ~
        to ~D for EGCL's ABI layer.  EGCL cannot pass or return this ~
        type by value."
       (unparse-type type) (foreign-type-size type)
       (foreign-type-alignment type) size alignment))))

;;;# Call plans
;;;
;;; Describing a signature means consing and checking a layout, so the
;;; result is kept, keyed by the signature itself.  Two threads racing to
;;; describe the same signature may both build it and one store wins;
;;; plans are values, so that costs work and nothing else.

(defvar *egcl-call-plans* (make-hash-table :test 'equal)
  "Signature (return-type . argument-types) -> (return-descriptor
. argument-descriptors).")

(defun egcl-call-plan (return-type argument-types)
  "The EGCL-FFI descriptors for a call returning RETURN-TYPE and taking
ARGUMENT-TYPES."
  (let ((signature (cons return-type argument-types)))
    (or (gethash signature *egcl-call-plans*)
        (setf (gethash signature *egcl-call-plans*)
              (cons (if (eql return-type :void)
                        :void
                        (egcl-type-descriptor return-type))
                    (mapcar #'egcl-type-descriptor argument-types))))))

;;;# The call itself

(defun translate-objects-ret (symbols function-arguments types return-type
                              call-form)
  "Like TRANSLATE-OBJECTS, for a call whose result arrives in foreign
storage: a built-in return type is read back here, since
EXPAND-FROM-FOREIGN will not do it for us."
  (translate-objects
   symbols
   function-arguments
   types
   return-type
   (if (or (eql return-type :void)
           (typep (parse-type return-type) 'translatable-foreign-type))
       call-form
       `(mem-ref ,call-form ',(canonicalize-foreign-type return-type)))
   t))

(defun foreign-funcall-form/fsbv-with-egcl (function function-arguments
                                            symbols types return-type
                                            argument-types
                                            &optional pointerp
                                              (library :default))
  "A body for FOREIGN-FUNCALL that calls FUNCTION through EGCL's
aggregate call interface.  Every argument is passed by address, which is
what TRANSLATE-OBJECTS-RET's indirect translation produces."
  (let ((function-form
          (cond (pointerp function)
                ((eq library :default)
                 `(cffi-sys::foreign-function-pointer ,function))
                (t `(or (foreign-symbol-pointer ,function :library ',library)
                        (error "Undefined foreign function ~S in ~S"
                               ,function ',library))))))
    (if (eql return-type :void)
        (translate-objects-ret
         symbols function-arguments types return-type
         `(let ((plan (egcl-call-plan ',return-type ',argument-types)))
            (egcl-ffi:foreign-call-buffered ,function-form (car plan)
                                             (cdr plan) (list ,@symbols)
                                             (null-pointer))
            (values)))
        `(with-foreign-object (result ',return-type)
           ,(translate-objects-ret
             symbols function-arguments types return-type
             `(let ((plan (egcl-call-plan ',return-type ',argument-types)))
                (egcl-ffi:foreign-call-buffered ,function-form (car plan)
                                                 (cdr plan) (list ,@symbols)
                                                 result)))))))

(setf *foreign-structures-by-value* 'foreign-funcall-form/fsbv-with-egcl)
