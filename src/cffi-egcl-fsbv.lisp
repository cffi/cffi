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

(defun egcl-array-descriptor (element count)
  (if (= count 1)
      element
      (cons :struct (make-list count :initial-element element))))

(defun egcl-type-descriptor (type)
  "Return the EGCL-FFI type descriptor for the CFFI type TYPE.

Scalars and pointers are keywords; a structure or union is a list of its
fields.  An array becomes its elements in order: the ABI classifies an
array by its elements, and the runtime has no array descriptor."
  (let ((parsed (ensure-parsed-base-type type)))
    (typecase parsed
      (foreign-union-type
       ;; All members start at offset zero. Repeating an element as
       ;; several members would describe a union of scalars, not an array.
       (let ((descriptor
               (cons :union
                     (loop for slot in (slots-in-order parsed)
                           for element = (egcl-slot-descriptor slot parsed)
                           for count = (egcl-slot-count slot)
                           collect (egcl-array-descriptor element count)))))
         (check-egcl-layout descriptor parsed)
         descriptor))
      (foreign-struct-type
       (egcl-struct-descriptor parsed))
      (foreign-array-type
       (egcl-array-descriptor (egcl-type-descriptor (element-type parsed))
                              (reduce #'* (dimensions parsed))))
      (foreign-type-alias
       (egcl-type-descriptor (actual-type parsed)))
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

;;;# Calls

(defun egcl-bind-argument (arg var type ctype descriptor body)
  ;; The runtime always takes an address. Preserve the dynamic extent
  ;; of translated scalars and accept existing storage for aggregates.
  (let ((parsed (parse-type type))
        (size (egcl-ffi:foreign-type-size descriptor)))
    (with-unique-names (value invoke)
      (if (structure-by-value-p ctype)
          (let ((effective (follow-typedefs parsed)))
            `(let ((,value ,arg))
               (flet ((,invoke (,var) ,body))
                 (declare (dynamic-extent #',invoke))
                 (if (pointerp ,value)
                     (,invoke ,value)
                     (with-foreign-pointer (,var ,size)
                       ,(if (typep effective 'translatable-foreign-type)
                            (expand-into-foreign-memory value effective var)
                            `(translate-into-foreign-memory ,value ,effective ,var))
                       (,invoke ,var))))))
          (expand-to-foreign-dyn
           arg value
           (list `(with-foreign-pointer (,var ,size)
                    (setf (mem-ref ,var ',ctype) ,value)
                    ,body))
           parsed)))))

(defun foreign-funcall-form/fsbv-with-egcl (function function-arguments
                                            symbols types return-type
                                            argument-types
                                            &optional pointerp
                                              (library :default))
  ;; Capture the layout at macroexpansion. A recompiled call must see
  ;; the current definition of every type, including nested aggregates.
  (let* ((target (if pointerp function
                     `(cffi-sys::foreign-function-pointer ,function ',library)))
         (ret (canonicalize-foreign-type return-type))
         (descriptor (egcl-type-descriptor ret))
         (arguments (mapcar #'egcl-type-descriptor argument-types))
         (result (unless (eq ret :void) (gensym "RESULT")))
         (call `(egcl-ffi:foreign-call-buffered
                 ,target ',descriptor ',arguments (list ,@symbols)
                 ,(or result '(null-pointer))))
         (value (gensym "VALUE"))
         ;; Call once even if a translator ignores or repeats its input.
         (body (cond ((null result) `(progn ,call (values)))
                     ((structure-by-value-p ret)
                      `(progn ,call ,(expand-from-foreign result (parse-type return-type))))
                     (t `(progn
                           ,call
                           (let ((,value (mem-ref ,result ',ret)))
                             (declare (ignorable ,value))
                             ,(expand-from-foreign value (parse-type return-type))))))))
    (loop for arg in (reverse function-arguments)
          for var in (reverse symbols)
          for type in (reverse types)
          for ctype in (reverse argument-types)
          for desc in (reverse arguments)
          do (setf body (egcl-bind-argument arg var type ctype desc body)))
    (if result
        `(with-foreign-pointer (,result ,(egcl-ffi:foreign-type-size descriptor))
           ,body)
        body)))

(setf *foreign-structures-by-value* 'foreign-funcall-form/fsbv-with-egcl)
(pushnew :fsbv *features*)

;; Compatibility with existing cffi-libffi callers.
(defctype :sizet :size)
