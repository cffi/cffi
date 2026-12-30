;;;; -*- Mode: lisp; indent-tabs-mode: nil -*-
;;;
;;; fsbv.lisp --- Tests of foreign structure by value calls.
;;;
;;; Copyright (C) 2011, Liam M. Healy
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

(in-package #:cffi-tests)

;; Requires struct.lisp

(defcfun "sumpair" :int
  (p (:struct struct-pair)))

(defcfun "makepair" (:struct struct-pair)
  (condition :bool))

(defcfun "doublepair" (:struct struct-pair)
  (p (:struct struct-pair)))

(defcfun "prodsumpair" :double
  (p (:struct struct-pair+double)))

(defcfun "doublepairdouble" (:struct struct-pair+double)
  (p (:struct struct-pair+double)))

;;; Call struct by value
(deftest fsbv.1
    (sumpair '(1 . 2))
  3)

;;; See lp#1528719
(deftest fsbv.wfo
    (with-foreign-object (arg '(:struct struct-pair))
      (convert-into-foreign-memory '(40 . 2) '(:struct struct-pair) arg)
      (sumpair arg))
  42)

;;; Call and return struct by value
(deftest fsbv.2
    (doublepair '(1 . 2))
  (2 . 4))

;;; return struct by value
(deftest fsbv.makepair.1
    (makepair nil)
  (-127 . 43))

(deftest fsbv.makepair.2
    (makepair t)
  (-127 . 42))

;;; Call recursive structure by value
(deftest fsbv.3
    (prodsumpair '(pr (a 4 b 5) dbl 2.5d0))
  22.5d0)

;;; Call and return recursive structure by value
(deftest fsbv.4
    (let ((ans (doublepairdouble '(pr (a 4 b 5) dbl 2.5d0))))
      (values (getf (getf ans 'pr) 'a)
              (getf (getf ans 'pr) 'b)
              (getf ans 'dbl)))
  8
  10
  5.0d0)

(defcstruct (struct-with-array :size 6)
  (s1 (:array :char 6)))

(defcfun "zork" :void
  (p (:struct struct-with-array)))

;;; Same function name in two libraries

#-cffi-sys::flat-namespace
(progn
  (defcfun ("ns_sumpair" ns-sumpair1 :library libfsbv) :int
    (p (:struct struct-pair)))
  (defcfun ("ns_sumpair" ns-sumpair2 :library libtest2) :int
    (p (:struct struct-pair)))

  (deftest fsbv.namespace.1
      (values (ns-sumpair1 '(5 . 3)) (ns-sumpair2 '(5 . 3)))
    8 2))

;;; Typedef fsbv test

(defcfun ("sumpair" sumpair2) :int
  (p struct-pair-typedef1))

(deftest fsbv.5
    (sumpair2 '(1 . 2))
  3)

(defcfun "returnpairpointer" (:pointer (:struct struct-pair))
  (ignored (:struct struct-pair)))

(deftest fsbv.return-a-pointer
    (let ((ptr (returnpairpointer '(1 . 2))))
      (+ (foreign-slot-value ptr '(:struct struct-pair) 'a)
         (foreign-slot-value ptr '(:struct struct-pair) 'b)))
  42)

;;; Test ulonglong on no-long-long implementations.

(defcfun "ullsum" :unsigned-long-long
  (a :unsigned-long-long) (b :unsigned-long-long))

(deftest fsbv.6
    (ullsum #x10DEADBEEF #x2300000000)
  #x33DEADBEEF)

;;; Combine structures by value with a string argument
(defcfun "stringlenpair" (:struct struct-pair)
  (s :string)
  (p (:struct struct-pair)))

(deftest fsbv.7
  (stringlenpair "abc" '(1 . 2))
  (3 . 6))

#+miser
(deftest fsbv.string-and-pair
    (let ((fn (foreign-symbol-pointer "stringlenpair" :library 'libfsbv)))
      (flet ((scale (s pair)
               (foreign-funcall-pointer fn ()
                 (:string :encoding :ascii) s
                 (:struct struct-pair) pair
                 (:struct struct-pair))))
        (with-foreign-object (p '(:struct struct-pair))
          (convert-into-foreign-memory '(4 . 5) '(:struct struct-pair) p)
          (with-foreign-string (s "ab" :encoding :ascii)
            (values (scale s '(1 . 2)) (scale "xyz" p) (scale s p))))))
  (2 . 4) (12 . 15) (8 . 10))

;;; Combine structures by value with an enum argument
(defcfun "enumpair" (:int)
  (e numeros)
  (p (:struct struct-pair)))

(deftest fsbv.8
  (enumpair :two '(1 . 2))
  5)

;;; returning struct with bitfield member (bug #1474631)
(defbitfield (struct-bitfield :unsigned-int)
  (:a 1)
  (:b 2))

(defcstruct bitfield-struct
  (b struct-bitfield))

(defcfun "structbitfield" (:struct bitfield-struct)
  (x :unsigned-int))

(defctype struct-bitfield-typedef struct-bitfield)

(defcstruct bitfield-struct.2
  (b struct-bitfield-typedef))

(defcfun ("structbitfield" structbitfield.2) (:struct bitfield-struct.2)
  (x :unsigned-int))

;; these would get stuck in an infinite loop previously
(deftest fsbv.struct-bitfield.0
  (structbitfield 0)
  (b nil))

(deftest fsbv.struct-bitfield.1
  (structbitfield 1)
  (b (:a)))

(deftest fsbv.struct-bitfield.2
  (structbitfield 2)
  (b (:b)))

(deftest fsbv.struct-bitfield.3
  (structbitfield.2 2)
  (b (:b)))

;;; Test for a discrepancy between normal and fsbv return values
(cffi:define-foreign-type int-return-code (cffi::foreign-type-alias)
  ()
  (:default-initargs :actual-type (cffi::parse-type :int))
  (:simple-parser int-return-code))

(defmethod cffi:expand-from-foreign (value (type int-return-code))
  ;; NOTE: strictly speaking it should be
  ;; (cffi:convert-from-foreign ,value :int), but it's irrelevant in this case
  `(let ((return-code ,value))
     (check-type return-code integer)
     return-code))

(defcfun (noargs-with-typedef "noargs") int-return-code)

(deftest fsbv.noargs-with-typedef    ; for reference, not an FSBV call
    (noargs-with-typedef)
  42)

(defcfun (sumpair-with-typedef "sumpair") int-return-code
  (p (:struct struct-pair)))

(deftest (fsbv.return-value-typedef)
    (sumpair-with-typedef '(40 . 2))
  42)

;;; Scalars returned by functions that take structures have to be
;;; translated too.
(defcfun "pairgreaterp" :bool
  (p (:struct struct-pair)))

(deftest fsbv.return-bool
    (values (pairgreaterp '(2 . 1)) (pairgreaterp '(1 . 2)))
  t nil)

;;; Unlike :BOOL, this is not a typedef.
(defcfun ("sumpair" sumpair-boolean) :boolean
  (p (:struct struct-pair)))

(deftest fsbv.return-boolean
    (values (sumpair-boolean '(1 . 2)) (sumpair-boolean '(1 . -1)))
  t nil)

(defcfun ("sumpair" sumpair-enum) numeros
  (p (:struct struct-pair)))

(deftest fsbv.return-enum
    (sumpair-enum '(1 . 2))
  :three)

;;; The callee owns its argument, and must not get at the caller's.
(defcstruct fsbv-large
  (a :double) (b :double) (c :double) (n :int))

(defcfun "largeclobber" :double
  (s (:struct fsbv-large)))

(deftest fsbv.callee-modifies-argument
    (with-foreign-object (s '(:struct fsbv-large))
      (convert-into-foreign-memory '(a 1d0 b 2d0 c 3d0 n 4)
                                   '(:struct fsbv-large) s)
      (values (largeclobber s)
              (foreign-slot-value s '(:struct fsbv-large) 'a)))
  0.0d0 1.0d0)

(deftest fsbv.pointer
    (foreign-funcall-pointer (foreign-symbol-pointer "sumpair") ()
                             (:struct struct-pair) '(1 . 2) :int)
  3)

;;; Other translated types, along with structures.
(defcfun ("sumpair" sumpair-bitfield) bf2
  (p (:struct struct-pair)))

(deftest fsbv.return-bitfield
    (sumpair-bitfield '(1 . 2))
  (one two))

(defcfun "pairstring" :string
  (p (:struct struct-pair)))

(deftest fsbv.return-string
    (pairstring '(1 . 2))
  "1-2")

;;; In terms of a type that is translated as well.
(define-foreign-type fsbv-keyword ()
  ()
  (:actual-type :string)
  (:simple-parser fsbv-keyword))

(defmethod translate-from-foreign (value (type fsbv-keyword))
  (values (intern (foreign-string-to-lisp value) :keyword)))

(defcfun ("pairstring" pairkeyword) fsbv-keyword
  (p (:struct struct-pair)))

(deftest fsbv.return-user-type
    (pairkeyword '(1 . 2))
  :1-2)

(define-foreign-type fsbv-doubled ()
  ()
  (:actual-type :int)
  (:simple-parser fsbv-doubled))

(defmethod translate-to-foreign (value (type fsbv-doubled))
  (* 2 value))

(defcfun "addpair" :int
  (n fsbv-doubled)
  (p (:struct struct-pair)))

(deftest fsbv.user-type
    (addpair 5 '(1 . 2))
  13)

(define-foreign-type fsbv-expanded ()
  ()
  (:actual-type :int)
  (:simple-parser fsbv-expanded))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defmethod expand-to-foreign-dyn (value var body (type fsbv-expanded))
    `(let ((,var (* 3 ,value)))
       ,@body)))

(defcfun ("addpair" addpair-expanded) :int
  (n fsbv-expanded)
  (p (:struct struct-pair)))

(deftest fsbv.expand-to-foreign-dyn
    (addpair-expanded 5 '(1 . 2))
  18)

;;; User-defined types based on structures.
(define-foreign-type fsbv-complex ()
  ()
  (:actual-type :struct struct-pair)
  (:simple-parser fsbv-complex))

(defmethod translate-into-foreign-memory (value (type fsbv-complex) pointer)
  (setf (mem-aref pointer :int 0) (realpart value)
        (mem-aref pointer :int 1) (imagpart value)))

(defmethod translate-from-foreign (pointer (type fsbv-complex))
  (complex (mem-aref pointer :int 0) (mem-aref pointer :int 1)))

(defcfun ("doublepair" doublecomplex) fsbv-complex
  (p fsbv-complex))

(deftest fsbv.user-type-on-structure
    (doublecomplex #c(3 4))
  #c(6 8))

;;; Structures with their own compile-time translation.
(defcstruct (fsbv-into :class fsbv-into)
  (a :int) (b :int))

(defcstruct (fsbv-to :class fsbv-to)
  (a :int) (b :int))

(defvar *fsbv-to* (foreign-alloc :int :count 2))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defmethod expand-into-foreign-memory (value (type fsbv-into) pointer)
    `(setf (mem-aref ,pointer :int 0) (first ,value)
           (mem-aref ,pointer :int 1) (second ,value)))

  (defmethod expand-to-foreign (value (type fsbv-to))
    `(progn
       (setf (mem-aref *fsbv-to* :int 0) ,value
             (mem-aref *fsbv-to* :int 1) ,value)
       *fsbv-to*)))

(defcfun ("sumpair" sumpair-into) :int
  (p (:struct fsbv-into)))

(defcfun ("sumpair" sumpair-to) :int
  (p (:struct fsbv-to)))

(deftest fsbv.expand-into-foreign-memory
    (sumpair-into '(3 4))
  7)

(deftest fsbv.expand-to-foreign
    (sumpair-to 21)
  42)
