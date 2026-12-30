;;;; -*- Mode: lisp; indent-tabs-mode: nil -*-
;;;
;;; cffi-miser-fsbv.lisp --- Struct-by-value support for CFFI on Miser.
;;;
;;; Copyright (C) 2026, Miser contributors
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

(defun %miser-struct-descriptor (type)
  "Convert a parsed CFFI FOREIGN-STRUCT-TYPE into a MISER-FFI (:STRUCT ...) descriptor."
  (let ((slots (slots-in-order type))
        (fields '())
        (pos 0))
    (unless slots
      (simple-foreign-type-error (name type) ':struct
                                 "Cannot pass empty structure ~S by value."
                                 (unparse-type type)))
    (dolist (slot slots)
      (let* ((slot-parsed (parse-type (slot-type slot)))
             (field-size (foreign-type-size slot-parsed))
             (count (if (typep slot 'aggregate-struct-slot) (slot-count slot) 1))
             (offset (slot-offset slot))
             (aligned (adjust-for-alignment slot-parsed pos ':normal (null fields))))
        (unless (= offset aligned)
          (simple-foreign-type-error (name type) ':struct
                                     "Cannot pass ~S by value: slot ~S at offset ~D (expected ~D)."
                                     (unparse-type type) (slot-name slot) offset aligned))
        (push (%miser-fsbv-type slot-parsed count t) fields)
        (setq pos (+ offset (* field-size count)))))
    (let* ((natural-size (adjust-for-alignment type pos ':normal t))
           (total-size (foreign-type-size type))
           (descriptor (cons ':struct (nreverse fields))))
      (unless (and (= total-size natural-size)
                   (= (miser-ffi:foreign-type-size descriptor) total-size))
        (simple-foreign-type-error (name type) ':struct
                                   "Cannot pass ~S by value: unsupported size ~D (expected ~D)."
                                   (unparse-type type) total-size natural-size))
      descriptor)))

(defun %miser-fsbv-builtin-type (type in-struct-p)
  "Convert a built-in CFFI type to a MISER-FFI type keyword.
Inside structs, lower :LONG and :UNSIGNED-LONG to fixed-width types so the
descriptor size always matches the layout frozen at macroexpansion time."
  (let ((keyword (type-keyword type)))
    (cond ((not in-struct-p)
           (cffi-sys::%miser-type keyword))
          ((eq keyword ':long)
           (if (= (foreign-type-size type) 8) ':int64 ':int32))
          ((eq keyword ':unsigned-long)
           (if (= (foreign-type-size type) 8) ':uint64 ':uint32))
          (t
           (cffi-sys::%miser-type keyword)))))

(defun %miser-fsbv-type (type &optional (count 1) in-struct-p)
  "Convert a parsed CFFI foreign type into a MISER-FFI type descriptor."
  (typecase type
    ;; Arrays decay to pointers in function signatures, but are inline in
    ;; structures. Combine the dimensions with any :COUNT on the slot.
    (foreign-array-type
     (%miser-fsbv-type (parse-type (element-type type))
                       (* count (reduce #'* (dimensions type)))
                       in-struct-p))
    (foreign-type-alias
     (%miser-fsbv-type (actual-type type) count in-struct-p))
    (t
     (let ((element (etypecase type
                      (foreign-pointer-type ':pointer)
                      (foreign-built-in-type (%miser-fsbv-builtin-type type in-struct-p))
                      (foreign-union-type
                       (simple-foreign-type-error (name type) ':union
                                                  "Passing or returning union ~S by value is not supported."
                                                  (unparse-type type)))
                      (foreign-struct-type (%miser-struct-descriptor type)))))
       (if (= count 1) element (list ':array element count))))))

(defun %miser-bind-argument (arg var type ctype arg-size body)
  ;; MISER-FFI takes scalars directly, but needs the address of each struct.
  (let ((parsed (parse-type type)))
    (unless (structure-by-value-p ctype)
      (return-from %miser-bind-argument
        (expand-to-foreign-dyn arg var (list body) parsed)))
    (let ((effective (follow-typedefs parsed)))
      (with-unique-names (value storage)
        `(let* ((,value ,arg)
                (,storage (unless (pointerp ,value) (%foreign-alloc ,arg-size)))
                (,var (or ,storage ,value)))
           (unwind-protect
                (progn
                  (when ,storage
                    ,(if (typep effective 'translatable-foreign-type)
                         (expand-into-foreign-memory value effective var)
                         `(translate-into-foreign-memory ,value ,effective ,var)))
                  ,body)
             (when ,storage (foreign-free ,storage))))))))

(defun %foreign-funcall-form/miser-fsbv (function function-arguments symbols types
                                         return-type argument-types
                                         &optional pointerp (library ':default))
  (let* ((fn (if pointerp function `(cffi-sys::%resolve-function ',function ',library)))
         (ret (canonicalize-foreign-type return-type))
         (ret-desc (%miser-fsbv-type (parse-type ret)))
         (arg-descs (mapcar (lambda (type) (%miser-fsbv-type (parse-type type)))
                            argument-types))
         (result (when (structure-by-value-p ret) (gensym "RESULT")))
         (signature (cffi-sys::%signature-form ret-desc arg-descs))
         (call `(miser-ffi:foreign-call-vector ,fn ,signature
                                               ,(cffi-sys::%argument-vector-form symbols)
                                               ,@(when result (list result))))
         (form (cond (result
                      (let ((effective (follow-typedefs (parse-type return-type)))
                            (ret-size (miser-ffi:foreign-type-size ret-desc)))
                        `(with-foreign-pointer (,result ,ret-size)
                           ,call
                           ,(if (typep effective 'translatable-foreign-type)
                                (expand-from-foreign result effective)
                                `(translate-from-foreign ,result ,effective)))))
                     ((eq ret ':void) `(progn ,call (values)))
                     (t
                      (let ((value (gensym "RESULT")))
                        `(let ((,value ,call))
                           (declare (ignorable ,value))
                           ,(expand-from-foreign value (parse-type return-type))))))))
    (loop for arg in (reverse function-arguments)
          for var in (reverse symbols)
          for type in (reverse types)
          for ctype in (reverse argument-types)
          for desc in (reverse arg-descs)
          for arg-size = (when (structure-by-value-p ctype)
                           (miser-ffi:foreign-type-size desc))
          do (setf form (%miser-bind-argument arg var type ctype arg-size form)))
    form))

(defvar *miser-default-fsbv-handler*
  (unless (eq *foreign-structures-by-value* '%foreign-funcall-form/miser-fsbv)
    *foreign-structures-by-value*))

(defun %sync-miser-fsbv ()
  (cond ((member ':miser-ffi-full *features*)
         (when (or (null *foreign-structures-by-value*)
                   (eq *foreign-structures-by-value* *miser-default-fsbv-handler*))
           (setf *foreign-structures-by-value* '%foreign-funcall-form/miser-fsbv))
         (pushnew ':fsbv *features*))
        ((eq *foreign-structures-by-value* '%foreign-funcall-form/miser-fsbv)
         (setf *foreign-structures-by-value* *miser-default-fsbv-handler*)
         (setf *features* (remove ':fsbv *features*)))))

(%sync-miser-fsbv)
(pushnew '%sync-miser-fsbv miser-sys:*init-hooks*)

;; DEPRECATED: Retained for compatibility with cffi-libffi callers.
(defctype :sizet :size)
