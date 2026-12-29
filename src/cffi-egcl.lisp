;;;; -*- Mode: lisp; indent-tabs-mode: nil -*-
;;;
;;; cffi-egcl.lisp --- CFFI-SYS implementation for EGCL.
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

(in-package #:cffi-sys)

;;;
;;; EGCL's own foreign interface is EGCL-FFI.  Calls are made through
;;; EGCL-FFI:FOREIGN-CALL, which takes the return type, a list of argument
;;; types and a list of arguments, so this backend builds those lists rather
;;; than emitting a distinct alien stub per call site.  A variadic call passes
;;; the number of fixed arguments so the runtime can apply the C ABI rules for
;;; the variable part.  Structures by value are not part of this file: they go
;;; through EGCL-FFI:FOREIGN-CALL-BUFFERED, installed as CFFI's
;;; *FOREIGN-STRUCTURES-BY-VALUE* hook in cffi-egcl-fsbv.lisp.
;;;

;;;# Symbol Case

(declaim (inline canonicalize-symbol-name-case))
(defun canonicalize-symbol-name-case (name)
  (declare (string name))
  (string-upcase name))

;;;# Foreign Types
;;;
;;; The type keywords EGCL uses for a scalar are not all spelled the way
;;; CFFI spells them, so translate explicitly instead of relying on names
;;; that happen to agree.  An unknown keyword is an error here rather than
;;; a call made with a type the runtime guessed at.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun egcl-type (type)
    "Return the EGCL-FFI type keyword for the canonical CFFI type TYPE."
    (case type
      (:char :char)
      (:unsigned-char :uchar)
      (:short :short)
      (:unsigned-short :ushort)
      (:int :int)
      (:unsigned-int :uint)
      (:long :long)
      (:unsigned-long :ulong)
      (:long-long :long-long)
      (:unsigned-long-long :unsigned-long-long)
      (:float :float)
      (:double :double)
      (:pointer :pointer)
      (:void :void)
      (t (error "~S is not a foreign type EGCL can pass or store." type)))))

(defun %foreign-type-size (type)
  "Return the size in bytes of a foreign type."
  (egcl-ffi:foreign-type-size (egcl-type type)))

(defun %foreign-type-alignment (type)
  "Return the alignment in bytes of a foreign type."
  (egcl-ffi:foreign-type-alignment (egcl-type type)))

;;;# Basic Pointer Operations

(deftype foreign-pointer ()
  'egcl-ffi:foreign-pointer)

(declaim (inline pointerp))
(defun pointerp (ptr)
  "Return true if PTR is a foreign pointer."
  (egcl-ffi:pointerp ptr))

(declaim (inline pointer-eq))
(defun pointer-eq (ptr1 ptr2)
  "Return true if PTR1 and PTR2 point to the same address."
  (egcl-ffi:pointer-eq ptr1 ptr2))

(declaim (inline null-pointer))
(defun null-pointer ()
  "Construct and return a null pointer."
  (egcl-ffi:null-pointer))

(declaim (inline null-pointer-p))
(defun null-pointer-p (ptr)
  "Return true if PTR is a null pointer."
  (egcl-ffi:null-pointer-p ptr))

(declaim (inline inc-pointer))
(defun inc-pointer (ptr offset)
  "Return a pointer pointing OFFSET bytes past PTR."
  (egcl-ffi:inc-pointer ptr offset))

(declaim (inline make-pointer))
(defun make-pointer (address)
  "Return a pointer pointing to ADDRESS."
  (egcl-ffi:make-pointer address))

(declaim (inline pointer-address))
(defun pointer-address (ptr)
  "Return the address pointed to by PTR."
  (egcl-ffi:pointer-address ptr))

;;;# Allocation
;;;
;;; EGCL tracks the allocations it owns: freeing one invalidates every
;;; pointer into it, and it bounds-checks accesses through them.  There is
;;; no foreign stack allocation, so WITH-FOREIGN-POINTER frees on exit.

(declaim (inline %foreign-alloc))
(defun %foreign-alloc (size)
  "Allocate SIZE bytes of foreign memory and return a pointer to it."
  (egcl-ffi:foreign-alloc size))

(declaim (inline foreign-free))
(defun foreign-free (ptr)
  "Free a pointer PTR allocated by %FOREIGN-ALLOC."
  (egcl-ffi:foreign-free ptr))

(defmacro with-foreign-pointer ((var size &optional size-var) &body body)
  "Bind VAR to SIZE bytes of foreign memory during BODY.  The pointer
in VAR is invalid beyond the dynamic extent of BODY.  If SIZE-VAR is
supplied, it will be bound to SIZE during BODY."
  (let ((size-tmp (gensym "SIZE"))
        (ptr (gensym "PTR")))
    ;; Bind the caller's variables in an inner LET so that BODY may begin
    ;; with declarations about them.
    `(let* ((,size-tmp ,size)
            (,ptr (%foreign-alloc ,size-tmp)))
       (unwind-protect
            (let ((,var ,ptr)
                  ,@(when size-var `((,size-var ,size-tmp))))
              ,@body)
         (foreign-free ,ptr)))))

;;;# Shareable Vectors
;;;
;;; EGCL does not pin a Lisp vector for C, so WITH-POINTER-TO-VECTOR-DATA
;;; copies the elements into foreign storage and copies them back when BODY
;;; returns, including on a nonlocal exit.  The pointer is dead afterwards.

(declaim (inline make-shareable-byte-vector))
(defun make-shareable-byte-vector (size)
  "Create a Lisp vector of SIZE bytes that can be passed to
WITH-POINTER-TO-VECTOR-DATA."
  (egcl-ffi:make-shareable-byte-vector size))

(defun vector-element-type (vector)
  "The EGCL-FFI type laid out like the elements of VECTOR."
  (let ((type (array-element-type vector))
        (types '(((unsigned-byte 8) . :uint8) ((signed-byte 8) . :int8)
                 ((unsigned-byte 16) . :uint16) ((signed-byte 16) . :int16)
                 ((unsigned-byte 32) . :uint32) ((signed-byte 32) . :int32)
                 ((unsigned-byte 64) . :uint64) ((signed-byte 64) . :int64)
                 (single-float . :float) (double-float . :double))))
    (loop for (lisp-type . foreign-type) in types
          when (and (subtypep type lisp-type) (subtypep lisp-type type))
            return foreign-type
          finally (error 'type-error :datum vector
                         :expected-type
                         `(or ,@(loop for (element) in types collect `(vector ,element)))))))

(defmacro with-pointer-to-vector-data ((ptr-var vector) &body body)
  "Bind PTR-VAR to a foreign pointer to the data in VECTOR."
  (let ((v (gensym "VECTOR")))
    `(let ((,v ,vector))
       (egcl-ffi:with-pointer-to-vector-data (,ptr-var ,v (vector-element-type ,v))
         ,@body))))

;;;# Dereferencing

(defun %mem-ref (ptr type &optional (offset 0))
  "Dereference an object of TYPE OFFSET bytes from PTR."
  (egcl-ffi:mem-ref ptr (egcl-type type) offset))

(defun %mem-set (value ptr type &optional (offset 0))
  "Set an object of TYPE OFFSET bytes from PTR to VALUE."
  (egcl-ffi:mem-set value ptr (egcl-type type) offset)
  value)

;;; When the type is known at compile time, name the EGCL type then
;;; instead of on every access.
(define-compiler-macro %mem-ref (&whole form ptr type &optional (offset 0))
  (if (constant-form-p type)
      `(egcl-ffi:mem-ref ,ptr ,(egcl-type (constant-form-value type)) ,offset)
      form))

(define-compiler-macro %mem-set (&whole form value ptr type &optional (offset 0))
  (if (constant-form-p type)
      (once-only (value)
        `(progn
           (egcl-ffi:mem-set ,value ,ptr
                              ,(egcl-type (constant-form-value type))
                              ,offset)
           ,value))
      form))

;;;# Foreign Symbols
;;;
;;; A lookup goes through the loader's default scope unless CFFI hands us
;;; the handle of the library to search.  Resolved addresses are cached
;;; because a call site resolves its symbol on every call; closing a
;;; library retires the cache, since its symbols are gone with it.
;;;
;;; A saved image keeps library records and pointers, but their objects
;;; belong to the process that saved it: using one signals an FFI-ERROR.
;;; Each handle therefore carries a byte of foreign memory, which is only
;;; accessible in the process that allocated it, and a cached address
;;; that is no longer usable is a miss.  Neither check depends on when
;;; RESET-FOREIGN-STATE runs among the image's init hooks.

(defstruct (library-handle (:constructor make-library-handle (library)))
  "An EGCL library object and a mark of the process that opened it."
  library
  (mark (egcl-ffi:foreign-alloc 1)))

(defun usable-pointer-p (pointer)
  "True when POINTER is non-null and belongs to this process."
  (handler-case (not (egcl-ffi:null-pointer-p pointer))
    (egcl-ffi:ffi-error () nil)))

(defun live-handle-p (handle)
  "True when HANDLE was opened by this process and not closed."
  (handler-case (progn (egcl-ffi:mem-ref (library-handle-mark handle) :uint8 0) t)
    (egcl-ffi:ffi-error () nil)))

(defvar *symbol-lock* (egcl-thread:make-mutex :name "CFFI symbol cache"))
(defvar *symbol-pointer-cache* (make-hash-table :test 'equal :synchronized t)
  "NAME, or (NAME . HANDLE) for a library's symbol -> pointer.")

(defun %foreign-symbol-pointer (name library)
  "Returns a pointer to a foreign symbol NAME, or NIL if it is not found.
LIBRARY is :DEFAULT, NIL for a library found by its canary, or a handle."
  (let ((scope (cond ((member library '(:default nil)) nil)
                     ((live-handle-p library) (library-handle-library library))
                     (t (return-from %foreign-symbol-pointer nil)))))
    (handler-case (egcl-ffi:foreign-symbol-pointer name scope)
      (egcl-ffi:ffi-error () nil))))

(defun library-scope (library)
  "The scope holding the symbols of the named LIBRARY: its handle, or
:DEFAULT when it has no live one.  As with other backends, a library that
was never loaded, or was found by its canary, uses the process namespace."
  ;; A re-evaluated DEFINE-FOREIGN-LIBRARY keeps the handle but not the
  ;; load state, so the handle alone decides.
  (let ((handle (cffi::foreign-library-handle (cffi::get-foreign-library library))))
    (if (and handle (live-handle-p handle)) handle :default)))

(defun foreign-function-pointer (name library)
  "Resolve a named call in its requested library or the default scope."
  (let* ((scope (if (eq library :default) :default (library-scope library)))
         (key (if (eq scope :default) name (cons name scope))))
    (flet ((cached ()
             (let ((pointer (gethash key *symbol-pointer-cache*)))
               (and pointer (usable-pointer-p pointer) pointer))))
      (or (cached)
          (egcl-thread:with-mutex (*symbol-lock*)
            (or (cached)
                (setf (gethash key *symbol-pointer-cache*)
                      (or (%foreign-symbol-pointer name scope)
                          (error "Undefined foreign function ~S in ~S"
                                 name library)))))))))

(defun reset-foreign-state ()
  "Forget the handles and addresses of the process that saved the image.
An earlier init hook may already have reloaded a library; the live handle
it opened is kept."
  (egcl-thread:with-mutex (*symbol-lock*)
    (clrhash *symbol-pointer-cache*))
  (dolist (library (cffi:list-foreign-libraries :loaded-only nil))
    (let ((handle (cffi::foreign-library-handle library)))
      (when (and handle (not (live-handle-p handle)))
        (setf (cffi::foreign-library-handle library) nil
              (cffi::foreign-library-load-state library) nil)))))

(pushnew 'reset-foreign-state egcl-ext:*init-hooks*)

;;;# Calling Foreign Functions
;;;
;;; ARGS is CFFI's flat (type value type value ... return-type) list.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun foreign-funcall-parse-args (args)
    "Return three values: the EGCL argument types, the argument forms and
the EGCL return type of the call described by ARGS."
    (let ((return-type :void)
          (types '())
          (values '()))
      ;; A trailing type with no value after it is the return type; every
      ;; other element is a type paired with the form for its argument.
      (loop for rest on args by #'cddr
            do (if (cdr rest)
                   (progn (push (egcl-type (first rest)) types)
                          (push (second rest) values))
                   (setf return-type (egcl-type (first rest)))))
      (values (nreverse types) (nreverse values) return-type)))

  (defun check-calling-convention (convention)
    "EGCL's targets have a single C calling convention, so :STDCALL means
the same as :CDECL, as it does for other Lisps outside 32-bit Windows."
    (unless (member convention '(nil :cdecl :default :stdcall))
      (error "EGCL does not support the ~S calling convention." convention))))

;;; A call form: the function pointer comes either from a symbol name or
;;; from a pointer the caller already has.
(defmacro %%foreign-funcall (function-form args &optional fixed-count)
  (multiple-value-bind (types values return-type)
      (foreign-funcall-parse-args args)
    (let ((call `(egcl-ffi:foreign-call ,function-form ,return-type ',types
                                         (list ,@values)
                                         ,@(when fixed-count
                                             (list fixed-count)))))
      ;; A C function returning void returns no value at all.
      (if (eq return-type :void)
          `(progn ,call (values))
          call))))

(defmacro %foreign-funcall (name args &key (library :default) convention)
  "Call the foreign function NAME with ARGS."
  (check-calling-convention convention)
  `(%%foreign-funcall (foreign-function-pointer ,name ',library) ,args))

(defmacro %foreign-funcall-pointer (ptr args &key convention)
  "Call the foreign function at PTR with ARGS."
  (check-calling-convention convention)
  `(%%foreign-funcall ,ptr ,args))

;;; The variadic forms keep the fixed argument count, which the runtime
;;; needs to apply the ABI's rules to the variable arguments.  CFFI has
;;; already promoted the types of the variable part.
(defmacro %foreign-funcall-varargs (name fixed-args varargs
                                    &key (library :default) convention)
  (check-calling-convention convention)
  `(%%foreign-funcall (foreign-function-pointer ,name ',library)
                      ,(append fixed-args varargs)
                      ,(floor (length fixed-args) 2)))

(defmacro %foreign-funcall-pointer-varargs (ptr fixed-args varargs
                                            &key convention)
  (check-calling-convention convention)
  `(%%foreign-funcall ,ptr ,(append fixed-args varargs)
                      ,(floor (length fixed-args) 2)))

;;;# Callbacks
;;;
;;; CFFI requires that redefining a callback keep the pointer C already
;;; holds, so a name's foreign entry is created once and dispatches through
;;; the function currently registered for that name.  A redefinition that
;;; changes the signature needs a new entry, and the old one stays alive:
;;; C may still be holding it, and freeing it under C is not recoverable.

(defvar *callback-lock* (egcl-thread:make-mutex :name "CFFI callback registration"))
(defvar *callbacks* (make-hash-table :test 'eq :synchronized t)
  "Callback name -> (signature function entry), published together.")

(defun %register-callback (name function return-type argument-types)
  (let ((signature (cons return-type argument-types)))
    (egcl-thread:with-mutex (*callback-lock*)
      (let* ((old (gethash name *callbacks*))
             (entry
               (if (and old (equal signature (first old)))
                   (third old)
                   (egcl-ffi:make-callback
                    (lambda (&rest args)
                      (let ((current (gethash name *callbacks*)))
                        (unless (equal signature (first current))
                          (error "Obsolete callback signature for ~S" name))
                        (apply (second current) args)))
                    (egcl-type return-type)
                    (mapcar #'egcl-type argument-types)))))
        (setf (gethash name *callbacks*) (list signature function entry))
        (egcl-ffi:callback-pointer entry)))))

(defmacro %defcallback (name return-type arg-names arg-types body
                        &key convention)
  (check-calling-convention convention)
  `(%register-callback ',name (lambda (,@arg-names) ,body)
                       ',return-type ',arg-types))

(defun %callback (name)
  "Return a pointer to the foreign entry of the callback NAME."
  (let ((callback (third (gethash name *callbacks*))))
    (unless callback
      (error "Undefined callback: ~S" name))
    (egcl-ffi:callback-pointer callback)))

;;;# Loading and Closing Foreign Libraries

(defun %load-foreign-library (name path)
  "Load a foreign library from PATH and return its handle."
  (declare (ignore name))
  (egcl-thread:with-mutex (*symbol-lock*)
    (prog1 (make-library-handle (egcl-ffi:load-foreign-library path))
      (clrhash *symbol-pointer-cache*))))

(defun %close-foreign-library (handle)
  "Close a foreign library, invalidating pointers to its symbols.  A
handle from before the image was saved is already closed."
  (egcl-thread:with-mutex (*symbol-lock*)
    (prog1 (when (live-handle-p handle)
             (prog1 (egcl-ffi:close-foreign-library (library-handle-library handle))
               (egcl-ffi:foreign-free (library-handle-mark handle))))
      (clrhash *symbol-pointer-cache*))))

(defun native-namestring (pathname)
  (namestring pathname))
