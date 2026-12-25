;;;; -*- Mode: lisp; indent-tabs-mode: nil -*-
;;;
;;; cffi-miser.lisp --- CFFI-SYS implementation for Miser.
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

(in-package #:cffi-sys)

;;;# Symbol Case

(declaim (inline canonicalize-symbol-name-case))
(defun canonicalize-symbol-name-case (name)
  (declare (type string name))
  (string-upcase name))

;;;# Basic Pointer Operations

(deftype foreign-pointer ()
  'miser-ffi:foreign-pointer)

(declaim (inline pointerp))
(defun pointerp (ptr)
  "Return true if PTR is a foreign pointer."
  (miser-ffi:foreign-pointer-p ptr))

(declaim (inline pointer-eq))
(defun pointer-eq (ptr1 ptr2)
  "Return true if PTR1 and PTR2 point to the same address."
  (miser-ffi:pointer-eq ptr1 ptr2))

(declaim (inline null-pointer))
(defun null-pointer ()
  "Construct and return a null pointer."
  (miser-ffi:null-pointer))

(declaim (inline null-pointer-p))
(defun null-pointer-p (ptr)
  "Return true if PTR is a null pointer."
  (miser-ffi:null-pointer-p ptr))

(declaim (inline inc-pointer))
(defun inc-pointer (ptr offset)
  "Return a pointer pointing OFFSET bytes past PTR."
  (miser-ffi:inc-pointer ptr offset))

(declaim (inline make-pointer))
(defun make-pointer (address)
  "Return a pointer pointing to ADDRESS."
  (miser-ffi:make-foreign-pointer address))

(declaim (inline pointer-address))
(defun pointer-address (ptr)
  "Return the address pointed to by PTR."
  (miser-ffi:foreign-pointer-address ptr))

;;;# Allocation

(declaim (inline %foreign-alloc))
(defun %foreign-alloc (size)
  "Allocate SIZE bytes on the heap and return a pointer."
  (miser-ffi:foreign-alloc size))

(declaim (inline foreign-free))
(defun foreign-free (ptr)
  "Free a PTR allocated by %FOREIGN-ALLOC."
  (miser-ffi:foreign-free ptr))

(defmacro with-foreign-pointer ((var size &optional size-var) &body body)
  "Bind VAR to SIZE bytes of foreign memory during BODY.  The pointer
in VAR is invalid beyond the dynamic extent of BODY.  If SIZE-VAR is
supplied, it will be bound to SIZE during BODY."
  (let ((size-tmp (gensym "SIZE"))
        (ptr (gensym "PTR")))
    `(let* ((,size-tmp ,size)
            (,ptr (%foreign-alloc ,size-tmp)))
       (unwind-protect
            (let ((,var ,ptr)
                  ,@(when size-var `((,size-var ,size-tmp))))
              ,@body)
         (foreign-free ,ptr)))))

;;;# Shareable Vectors

(declaim (inline make-shareable-byte-vector))
(defun make-shareable-byte-vector (size)
  "Create a Lisp vector of SIZE bytes that can be passed to
WITH-POINTER-TO-VECTOR-DATA."
  (make-array size :element-type '(unsigned-byte 8)))

(defmacro with-pointer-to-vector-data ((ptr-var vector) &body body)
  "Bind PTR-VAR to a foreign pointer to the data in VECTOR."
  `(miser-ffi:with-vector-data-pointer (,ptr-var ,vector)
     ,@body))

;;;# Foreign Types and Dereferencing

(defun %miser-type (type-keyword)
  "Convert a CFFI built-in type keyword to a MISER-FFI type keyword.
CFFI treats :CHAR as signed 8-bit on all platforms."
  (case type-keyword
    ((:char) ':int8)
    ((:unsigned-char) ':uint8)
    ((:short) ':int16)
    ((:unsigned-short) ':uint16)
    ((:int) ':int32)
    ((:unsigned-int) ':uint32)
    ((:long) ':long)
    ((:unsigned-long) ':unsigned-long)
    ((:long-long) ':int64)
    ((:unsigned-long-long) ':uint64)
    ((:float) ':float)
    ((:double) ':double)
    ((:pointer) ':pointer)
    ((:void) ':void)
    (otherwise (error "Unsupported CFFI foreign type: ~S." type-keyword))))

(defun %foreign-type-size (type-keyword)
  "Return the size in bytes of a foreign type."
  (miser-ffi:foreign-type-size (%miser-type type-keyword)))

(defun %foreign-type-alignment (type-keyword)
  "Return the alignment in bytes of a foreign type."
  (miser-ffi:foreign-type-alignment (%miser-type type-keyword)))

(defun %mem-ref (ptr type &optional (offset 0))
  "Dereference an object of TYPE at OFFSET bytes from PTR."
  (miser-ffi:foreign-ref ptr (%miser-type type) offset))

(defun %mem-set (value ptr type &optional (offset 0))
  "Store VALUE as TYPE at OFFSET bytes from PTR."
  (setf (miser-ffi:foreign-ref ptr (%miser-type type) offset) value))

;; CFFI's slot and array expanders supply a literal built-in type.
(define-compiler-macro %mem-ref (&whole form ptr type &optional (offset 0))
  (if (keywordp type)
      `(miser-ffi:foreign-ref ,ptr ',(%miser-type type) ,offset)
      form))

(define-compiler-macro %mem-set (&whole form value ptr type &optional (offset 0))
  (if (keywordp type)
      `(funcall #'(setf miser-ffi:foreign-ref) ,value ,ptr ',(%miser-type type) ,offset)
      form))

;;;# Loading and Closing Foreign Libraries

(defun %load-foreign-library (name path)
  "Load a foreign library, signaling SIMPLE-ERROR on failure."
  (declare (ignore name))
  (handler-case (miser-ffi:open-foreign-library path)
    (miser-ffi:foreign-library-error (condition)
      (error "~A" (miser-ffi:foreign-library-error-message condition)))))

(defun %close-foreign-library (handle)
  "Close a foreign library handle."
  (handler-case (miser-ffi:close-foreign-library handle)
    (miser-ffi:foreign-library-error (condition)
      (error "~A" (miser-ffi:foreign-library-error-message condition)))))

(defun native-namestring (pathname)
  (miser-sys:native-namestring pathname))

;;;# Foreign Globals

(defun %foreign-symbol-pointer (name library)
  "Return a pointer to the foreign symbol NAME in LIBRARY, or NIL."
  (cond ((or (null library) (eq library ':default))
         (miser-ffi:foreign-symbol-pointer name))
        ((and library (miser-ffi:foreign-library-p library))
         (and (miser-ffi:foreign-library-open-p library)
              (miser-ffi:foreign-symbol-pointer name :library library)))
        (t nil)))

;;;# Calling Foreign Functions

(defun %resolve-function (name library)
  (or (cffi:foreign-symbol-pointer name :library library)
      (error "Undefined foreign function ~S~@[ in library ~S~]."
             name (unless (eq library ':default) library))))

(defun %parse-funcall-args (args)
  "Split CFFI's alternating (TYPE FORM ... [RETURN-TYPE]) list."
  (let ((return-type ':void)
        (types '())
        (forms '()))
    (loop :while args
          :do (let ((type (pop args)))
                (cond ((null args)
                       (setq return-type (%miser-type type)))
                      (t
                       (push (%miser-type type) types)
                       (push (pop args) forms)))))
    (values (nreverse types) (nreverse forms) return-type)))

(defun %signature-form (result types)
  ;; Signatures are Lisp data, not native call interfaces. Only C long
  ;; changes type code when a world starts on a VM with a different ABI.
  (let ((spec (cons result types)))
    (flet ((signature (spec)
             `(load-time-value (miser-ffi:make-foreign-signature ',(car spec) ',(cdr spec)) t)))
      (let ((narrow (sublis '((:long . :int32) (:unsigned-long . :uint32)) spec)))
        (if (equal narrow spec)
            (signature spec)
            `(if (= 4 (miser-ffi:foreign-type-size ':long))
                 ,(signature narrow)
                 ,(signature (sublis '((:long . :int64) (:unsigned-long . :uint64)) spec))))))))

(defun %argument-vector-form (forms)
  ;; VECTOR also conses an &REST list on Miser. Keep the vector local to
  ;; the call: evaluating an argument can itself make a foreign call.
  (with-unique-names (argv)
    `(let ((,argv (miser-internal/kernel/primitives:%allocate-vector
                   ':simple-vector ,(length forms))))
       ,@(loop for form in forms for i from 0
               collect `(setf (svref ,argv ,i) ,form))
       ,argv)))

(defun %call-form (pointer args &optional fixed-count)
  (multiple-value-bind (types forms result) (%parse-funcall-args args)
    (let* ((signature (%signature-form result types))
           (argv (%argument-vector-form forms))
           (call (if fixed-count
                     `(miser-ffi:foreign-call-var-vector ,pointer ,signature ,fixed-count ,argv)
                     `(miser-ffi:foreign-call-vector ,pointer ,signature ,argv))))
      (if (eq result ':void) `(progn ,call (values)) call))))

(defmacro %foreign-funcall (name args &key (library ':default) convention)
  (declare (ignore convention))
  (%call-form `(%resolve-function ',name ',library) args))

(defmacro %foreign-funcall-pointer (ptr args &key convention)
  (declare (ignore convention))
  (%call-form ptr args))

(defun %variadic-fixed-count (fixed-args varargs)
  "Return the number of fixed arguments to pass to %CALL-FORM. VARARGS ends with
the return type."
  (cond ((plusp (length fixed-args)) (floor (length fixed-args) 2))
        ((rest varargs)
         (error "Variadic calls without fixed arguments are not supported on Miser."))
        (t nil)))

(defmacro %foreign-funcall-varargs (name fixed-args varargs &key (library ':default) convention)
  (declare (ignore convention))
  (%call-form `(%resolve-function ',name ',library) (append fixed-args varargs)
              (%variadic-fixed-count fixed-args varargs)))

(defmacro %foreign-funcall-pointer-varargs (pointer fixed-args varargs &key convention)
  (declare (ignore convention))
  (%call-form pointer (append fixed-args varargs)
              (%variadic-fixed-count fixed-args varargs)))

;;;# Callbacks

(defvar *callbacks* (make-hash-table :test 'eq)
  "Map callback name to (POINTER SIGNATURE-KEY CELL), where CELL holds the
current Lisp callback function so redefinition reuses the trampoline.")

(defun %register-callback (name return-type arg-types function)
  (let* ((miser-ret (%miser-type return-type))
         (miser-args (mapcar #'%miser-type arg-types))
         (sig-key (cons miser-ret miser-args)))
    (miser-ext:with-locked-hash-table (*callbacks*)
      (let ((entry (gethash name *callbacks*)))
        (cond ((and entry
                    (equal (second entry) sig-key)
                    (not (miser-ffi:null-pointer-p (first entry))))
               (setf (car (third entry)) function)
               (first entry))
              (t
               (let* ((cell (cons function nil))
                      (wrapper (lambda (&rest args) (apply (car cell) args)))
                      (sig (miser-ffi:make-foreign-signature miser-ret miser-args))
                      (pointer (miser-ffi:make-foreign-callback wrapper sig)))
                 (setf (gethash name *callbacks*) (list pointer sig-key cell))
                 pointer)))))))

(defmacro %defcallback (name rettype arg-names arg-types body &key convention)
  (declare (ignore convention))
  `(%register-callback ',name ',rettype ',arg-types
                       (lambda ,arg-names ,body)))

(defun %revive-callback-entry (entry)
  (let* ((sig-key (second entry))
         (cell    (third entry))
         (wrapper (lambda (&rest args) (apply (car cell) args)))
         (sig     (miser-ffi:make-foreign-signature (car sig-key) (cdr sig-key)))
         (pointer (miser-ffi:make-foreign-callback wrapper sig)))
    (setf (first entry) pointer)
    pointer))

(defun %callback (name)
  (miser-ext:with-locked-hash-table (*callbacks*)
    (let ((entry (gethash name *callbacks*)))
      (unless entry
        (error "Undefined callback: ~S." name))
      (if (miser-ffi:null-pointer-p (first entry))
          (%revive-callback-entry entry)
          (first entry)))))

(defun %reset-cffi-caches ()
  (when (miser-ffi:foreign-callbacks-supported-p)
    (miser-ext:with-locked-hash-table (*callbacks*)
      (maphash (lambda (name entry)
                 (declare (ignore name))
                 (when (miser-ffi:null-pointer-p (first entry))
                   (%revive-callback-entry entry)))
               *callbacks*))))

(pushnew '%reset-cffi-caches miser-sys:*init-hooks*)
