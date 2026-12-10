;;;; -*- Mode: lisp; indent-tabs-mode: nil -*-
;;;
;;; cffi-tests.asd --- ASDF system definition for CFFI unit tests.
;;;
;;; Copyright (C) 2005-2006, James Bielman  <jamesjb@jamesjb.com>
;;; Copyright (C) 2005-2011, Luis Oliveira  <loliveira@common-lisp.net>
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

(load-systems "trivial-features" "cffi-grovel")

(defclass c-test-lib (c-source-file)
  ())

(defmethod perform ((o load-op) (c c-test-lib))
  nil)

(defmethod perform ((o load-source-op) (c c-test-lib))
  nil)

(defmethod output-files ((o compile-op) (c c-test-lib))
  (let ((p (component-pathname c)))
    (values
     (list (make-pathname :defaults p :type (asdf/bundle:bundle-pathname-type :object))
           (make-pathname :defaults p :type (asdf/bundle:bundle-pathname-type :shared-library)))
     t)))

(defmethod perform ((o compile-op) (c c-test-lib))
  (let ((cffi-toolchain:*cc-flags* `(,@cffi-toolchain:*cc-flags* "-Wall" "-std=c99" "-pedantic")))
    (destructuring-bind (obj dll) (output-files o c)
      (cffi-toolchain:cc-compile obj (input-files o c))
      (cffi-toolchain:link-shared-library dll (list obj)))))

(defsystem "cffi-tests"
  :description "Unit tests for CFFI."
  ;; bordeaux-threads is only wanted by LOAD-CORE-FOUNDATION, which only
  ;; runs on Darwin -- and it refuses to load on CLISP at all.
  :depends-on ("uiop" "cffi-grovel" "cffi-libffi" #+darwin "bordeaux-threads"
               #-ecl "rt" #+ecl (:require "rt"))
  :components
  ((:module "tests"
    :components
    ((:c-test-lib "libtest")
     (:c-test-lib "libtest2")
     (:c-test-lib "libfsbv")
     (:file "package")
     (:file "bindings" :depends-on ("package" "libtest" "libtest2" "libfsbv"))
     (:file "funcall" :depends-on ("bindings"))
     (:file "defcfun" :depends-on ("bindings"))
     (:file "callbacks" :depends-on ("bindings"))
     (:file "foreign-globals" :depends-on ("package"))
     (:file "memory" :depends-on ("package"))
     (:file "strings" :depends-on ("package"))
     (:file "arrays" :depends-on ("package"))
     (:file "struct" :depends-on ("package"))
     (:file "union" :depends-on ("package"))
     (:file "enum" :depends-on ("package"))
     (:file "fsbv" :depends-on ("bindings" "enum"))
     (:file "misc-types" :depends-on ("bindings"))
     (:file "misc" :depends-on ("bindings"))
     (:file "test-asdf" :depends-on ("package"))
     (:file "grovel" :depends-on ("package")))))
  :perform (test-op (o c) (symbol-call :cffi-tests '#:run-all-cffi-tests)))

;;; The tests of CFFI/C2FFI live in a system of their own, so that
;;; CFFI-TESTS does not need cl-json, cl-ppcre or c2ffi.  Neither does
;;; this one need c2ffi: the spec files generated from c2ffi-test.h are
;;; checked in for the architectures CI runs on (see :TARGET-ARCHS),
;;; and the test that runs c2ffi itself is left out when it isn't
;;; installed.  On any other architecture loading this system needs
;;; c2ffi, to generate the missing spec.
(defsystem "cffi-tests/c2ffi"
  :description "Tests for CFFI/C2FFI."
  :defsystem-depends-on ("cffi/c2ffi")
  :depends-on ("uiop" "alexandria" "cffi" "cffi/c2ffi" "cffi/c2ffi-generator"
               #-ecl "rt" #+ecl (:require "rt"))
  :components
  ((:module "tests/c2ffi"
    :components
    ((:c-test-lib "libc2ffitest")
     (:file "package")
     (:file "library" :depends-on ("package" "libc2ffitest"))
     ;; The generated file loads the foreign library itself when
     ;; :FOREIGN-LIBRARY-NAME and :FOREIGN-LIBRARY-SPEC are given, but
     ;; then the library would need to be on the search path while the
     ;; bindings are being generated, so it's loaded by "library".
     (:cffi/c2ffi-file "c2ffi-test.h"
      :package #:cffi-tests/c2ffi-bindings
      :depends-on ("package" "library")
      :ffi-name-export-predicate "cffi-tests/c2ffi::export-ffi-name-p"
      :exclude-definitions ("^c2ffi_excluded_")
      ;; The specs that are checked in.
      :target-archs ("x86_64-pc-linux-gnu"
                     "i686-pc-linux-gnu"
                     "aarch64-pc-linux-gnu"
                     "aarch64-apple-darwin9"
                     "x86_64-pc-windows-msvc"
                     "aarch64-pc-windows-msvc"))
     (:file "tests" :depends-on ("package" "c2ffi-test.h")))))
  :perform (test-op (o c) (symbol-call :cffi-tests/c2ffi '#:run-c2ffi-tests)))

(defsystem "cffi-tests/example"
  :defsystem-depends-on ("cffi-grovel")
  :entry-point "cffi-example::entry-point"
  :components
  ((:module "examples" :components
     ((:file "package")
      (:cffi-wrapper-file "wrapper-example" :depends-on ("package"))
      (:cffi-grovel-file "grovel-example" :depends-on ("package"))
      (:file "main-example" :depends-on ("package"))))))

;;; vim: ft=lisp et
