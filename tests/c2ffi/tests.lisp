;;;; -*- Mode: lisp; indent-tabs-mode: nil -*-
;;;
;;; tests.lisp --- tests for cffi/c2ffi.
;;;
;;; Copyright (C) 2026, Luis Oliveira  <loliveira@common-lisp.net>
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

(in-package #:cffi-tests/c2ffi)

;;;# A minimal test harness
;;;
;;; Not RT, which CFFI-TESTS uses: RT keeps its tests in one global
;;; list, so loading both systems into one image would make each run
;;; the other's tests.

(defvar *tests* '()
  "The names of the tests, most recently defined first.")

(define-condition test-skipped (condition)
  ((reason :initarg :reason :reader skip-reason))
  (:report (lambda (c s) (write-string (skip-reason c) s))))

(define-condition check-failed (error)
  ((form :initarg :form :reader check-failed-form)
   (values :initarg :values :reader check-failed-values))
  (:report (lambda (c s)
             (format s "~S~%    evaluated to ~{~S~^, ~}"
                     (check-failed-form c) (check-failed-values c)))))

(defmacro deftest (name &body body)
  `(progn
     (setf (get ',name 'test) (lambda () ,@body))
     (pushnew ',name *tests*)
     ',name))

(defun skip (format-control &rest format-arguments)
  (signal 'test-skipped :reason (apply #'format nil format-control
                                       format-arguments))
  ;; Nobody handled it: we're not running under RUN-C2FFI-TESTS.
  (throw 'skip nil))

(defmacro check (form)
  "Signal CHECK-FAILED unless FORM, a call, is true.  Its arguments
are reported on failure."
  (let ((args (loop :repeat (length (rest form)) :collect (gensym))))
    `(let ,(mapcar #'list args (rest form))
       (unless (,(first form) ,@args)
         (error 'check-failed :form ',form :values (list ,@args))))))

(defun run-c2ffi-tests ()
  "Run the tests, report on *STANDARD-OUTPUT*, and return the names of
those that failed."
  (let ((failed '())
        (skipped 0)
        (tests (reverse *tests*)))
    (format t "~&;;; running ~D cffi/c2ffi tests~%" (length tests))
    (dolist (name tests)
      (handler-case
          (progn
            (catch 'skip
              (funcall (get name 'test)))
            (format t "~&  ~A~%" name))
        (test-skipped (c)
          (incf skipped)
          (format t "~&  ~A skipped: ~A~%" name c))
        (error (c)
          (push name failed)
          (format t "~&  ~A FAILED:~%    ~A~%" name c))))
    (format t "~&;;; ~D passed, ~D failed, ~D skipped~%"
            (- (length tests) (length failed) skipped)
            (length failed) skipped)
    (nreverse failed)))

;;;# Helpers

(defparameter *bindings-package* '#:cffi-tests/c2ffi-bindings)

;;; The bindings are only generated after this file is read, and their
;;; names keep the case they have in C, so this file refers to them by
;;; name.
(defun ffi (name &optional (package *bindings-package*))
  (or (find-symbol name package)
      (error "No symbol named ~S in ~A." name package)))

(defun ffi-call (name &rest args)
  (apply (ffi name) args))

(defun ffi-defined-p (name)
  (let ((symbol (find-symbol name *bindings-package*)))
    (and symbol (fboundp symbol))))

(defun header-component ()
  (asdf:find-component "cffi-tests/c2ffi" '("tests/c2ffi" "c2ffi-test.h")))

(defun header-pathname ()
  (asdf:component-pathname (header-component)))

(defun local-spec-pathname ()
  (cffi/c2ffi::find-local-spec (header-pathname)))

(defun same-form-p (form1 form2)
  "Compare forms read from generated files.  The package names in them
are uninterned symbols, so compare those by name."
  (tree-equal form1 form2
              :test (lambda (a b)
                      (or (equal a b)
                          (and (symbolp a) (symbolp b)
                               (null (symbol-package a))
                               (null (symbol-package b))
                               (string= a b))))))

(defun same-forms-p (forms1 forms2)
  "Compare two lists of forms, in any order: c2ffi doesn't always
output the #defines in the same order."
  (and (= (length forms1) (length forms2))
       (every (lambda (form) (member form forms2 :test #'same-form-p))
              forms1)))

(defparameter *scratch-package-name* "CFFI-TESTS/C2FFI-SCRATCH")

(defun read-forms (pathname package)
  (with-open-file (in pathname)
    (with-standard-io-syntax
      (let ((*package* (find-package package))
            (*read-eval* nil))
        (loop :for form := (read in nil in)
              :until (eq form in)
              :collect form)))))

(defun generate-forms (spec-file &rest args)
  "Generate the bindings for SPEC-FILE into a scratch package and file,
passing ARGS on to PROCESS-C2FFI-SPEC-FILE, and return the forms
generated and the text of the file."
  (uiop:with-temporary-file (:pathname output :type "lisp")
    (unwind-protect
         (progn
           (apply #'cffi/c2ffi::process-c2ffi-spec-file
                  spec-file *scratch-package-name* :output output args)
           (values (read-forms output *scratch-package-name*)
                   (uiop:read-file-string output)))
      (when (find-package *scratch-package-name*)
        (delete-package *scratch-package-name*)))))

(defun find-form (operator name forms)
  "Find the form among FORMS that defines NAME, a string, with OPERATOR."
  (find-if (lambda (form)
             (and (consp form)
                  (eq operator (first form))
                  (let ((spec (second form)))
                    ;; A symbol, (lisp-name . options), or for DEFCFUN
                    ;; and DEFCVAR (foreign-name lisp-name . options).
                    (string= name (cond ((atom spec) spec)
                                        ((stringp (first spec)) (second spec))
                                        (t (first spec)))))))
           forms))

;;;# The bindings generated from the checked-in spec file
;;;
;;; These load the bindings that the test system generated through
;;; :CFFI/C2FFI-FILE, and call into libc2ffitest with them.

(deftest constants.integers
  (check (eql 42 (symbol-value (ffi "C2FFI_TEST_INT"))))
  (check (eql -7 (symbol-value (ffi "C2FFI_TEST_NEGATIVE"))))
  ;; The C compiler evaluated the expression.
  (check (eql 85 (symbol-value (ffi "C2FFI_TEST_EXPRESSION")))))

(deftest constants.double
  (let ((value (symbol-value (ffi "C2FFI_TEST_DOUBLE"))))
    (check (typep value 'double-float))
    (check (= 2.5d0 value))))

(deftest constants.skipped
  ;; A #define with no value is not a constant.
  (check (null (find-symbol "C2FFI_TEST_FLAG_ONLY" *bindings-package*))))

(deftest enum
  (let ((color (ffi "c2ffi_color")))
    (check (eql 0 (cffi:foreign-enum-value color (ffi "C2FFI_RED"))))
    (check (eql 5 (cffi:foreign-enum-value color (ffi "C2FFI_GREEN"))))
    (check (eql 6 (cffi:foreign-enum-value color (ffi "C2FFI_BLUE"))))
    (check (eq (ffi "C2FFI_BLUE")
               (ffi-call "c2ffi_next_color" (ffi "C2FFI_GREEN"))))))

(deftest bitfield
  (let ((flags (ffi "c2ffi_flags")))
    (check (eql 5 (cffi:foreign-bitfield-value
                   flags (list (ffi "C2FFI_FLAG_A") (ffi "C2FFI_FLAG_C")))))
    (check (equal (list (ffi "C2FFI_FLAG_B"))
                  (cffi:foreign-bitfield-symbols flags 2)))))

(deftest struct.layout
  (let ((record `(:struct ,(ffi "c2ffi_record"))))
    (check (eql (ffi-call "c2ffi_sizeof_record")
                (cffi:foreign-type-size record)))
    (loop :for (field function) :in '(("value" "c2ffi_offsetof_record_value")
                                      ("count" "c2ffi_offsetof_record_count")
                                      ("where" "c2ffi_offsetof_record_where")
                                      ("samples" "c2ffi_offsetof_record_samples"))
          :do (check (eql (ffi-call function)
                          (cffi:foreign-slot-offset record (ffi field)))))))

(deftest struct.read
  (let ((type `(:struct ,(ffi "c2ffi_record"))))
    (cffi:with-foreign-object (r type)
      (ffi-call "c2ffi_record_fill" r)
      (flet ((slot (name) (cffi:foreign-slot-value r type (ffi name))))
        (check (eql (char-code #\R) (slot "tag")))
        (check (= 0.25d0 (slot "value")))
        (check (eql 300 (slot "count")))
        (let ((where (cffi:foreign-slot-pointer r type (ffi "where")))
              (point `(:struct ,(ffi "c2ffi_point"))))
          (check (eql -1 (cffi:foreign-slot-value where point (ffi "x"))))
          (check (eql 2 (cffi:foreign-slot-value where point (ffi "y")))))
        (let ((samples (cffi:foreign-slot-pointer r type (ffi "samples"))))
          (check (equal '(10 20 30)
                        (loop :for i :below 3
                              :collect (cffi:mem-aref samples :int i)))))))))

(deftest struct.write
  (let ((type `(:struct ,(ffi "c2ffi_record")))
        (point `(:struct ,(ffi "c2ffi_point"))))
    (cffi:with-foreign-object (r type)
      (setf (cffi:foreign-slot-value r type (ffi "tag")) 1
            (cffi:foreign-slot-value r type (ffi "value")) 0.5d0
            (cffi:foreign-slot-value r type (ffi "count")) 1000)
      (let ((where (cffi:foreign-slot-pointer r type (ffi "where"))))
        (setf (cffi:foreign-slot-value where point (ffi "x")) 20
              (cffi:foreign-slot-value where point (ffi "y")) 300))
      (let ((samples (cffi:foreign-slot-pointer r type (ffi "samples"))))
        (dotimes (i 3)
          (setf (cffi:mem-aref samples :int i) (expt 10 (+ i 4)))))
      (check (= 1111321.5d0 (ffi-call "c2ffi_record_checksum" r))))))

(deftest struct.pointer-argument
  (let ((type `(:struct ,(ffi "c2ffi_point"))))
    (cffi:with-foreign-object (p type)
      (setf (cffi:foreign-slot-value p type (ffi "x")) 1
            (cffi:foreign-slot-value p type (ffi "y")) 2)
      (ffi-call "c2ffi_point_translate" p 10 20)
      (check (eql 11 (cffi:foreign-slot-value p type (ffi "x"))))
      (check (eql 22 (cffi:foreign-slot-value p type (ffi "y")))))))

(deftest union
  (check (eql (ffi-call "c2ffi_sizeof_number")
              (cffi:foreign-type-size `(:union ,(ffi "c2ffi_number"))))))

(deftest anonymous-struct
  ;; The typedef names the anonymous struct, which gets a generated name.
  (let ((pair (ffi "c2ffi_pair_t")))
    (check (eql (ffi-call "c2ffi_sizeof_pair") (cffi:foreign-type-size pair)))
    (cffi:with-foreign-object (p pair)
      (setf (cffi:foreign-slot-value p pair (ffi "first")) 3
            (cffi:foreign-slot-value p pair (ffi "second")) 4)
      (check (eql 7 (ffi-call "c2ffi_pair_sum" p))))))

(deftest functions.numbers
  (check (eql 5 (ffi-call "c2ffi_add" 2 3)))
  (check (= 5d0 (ffi-call "c2ffi_scale" 2d0 2.5f0)))
  (check (eql -123456 (ffi-call "c2ffi_long_negate" 123456)))
  (check (eql 17 (ffi-call "c2ffi_typedef_identity" 17))))

(deftest functions.strings
  ;; The default type transformer turns char * into :STRING.
  (check (equal "hello, c2ffi" (ffi-call "c2ffi_greeting")))
  (check (eql 5 (ffi-call "c2ffi_string_length" "hello"))))

(cffi:defcallback multiply :int ((a :int) (b :int))
  (* a b))

(deftest functions.function-pointer
  (check (eql 42 (ffi-call "c2ffi_apply" (cffi:callback multiply) 6 7))))

(deftest functions.variadic
  ;; DEFCFUN makes a macro of a variadic function.
  (check (eql 6 (eval `(,(ffi "c2ffi_sum_ints") 3 :int 1 :int 2 :int 3)))))

(deftest variable
  ;; DEFCVAR defines a symbol macro.
  (let ((counter (ffi "c2ffi_counter")))
    (eval `(setf ,counter 10))
    (check (eql 11 (ffi-call "c2ffi_increment_counter")))
    (check (eql 11 (eval counter)))))

(deftest filters
  ;; Left out by :EXCLUDE-DEFINITIONS.
  (check (not (ffi-defined-p "c2ffi_excluded_function")))
  ;; Inline functions have no symbol to call.
  (check (not (ffi-defined-p "c2ffi_inline_twice"))))

(deftest exports
  ;; Exported by EXPORT-FFI-NAME-P, named by the test system's
  ;; :FFI-NAME-EXPORT-PREDICATE.
  (dolist (name '("c2ffi_add" "c2ffi_record" "c2ffi_counter" "c2ffi_color"))
    (check (eq :external
               (nth-value 1 (find-symbol name *bindings-package*)))))
  (check (eq :internal
             (nth-value 1 (find-symbol "C2FFI_TEST_INT" *bindings-package*)))))

(deftest name-mappings
  (check (equal (cons "c2ffi_add" (ffi "c2ffi_add"))
                (assoc "c2ffi_add" (symbol-value (ffi "+FUNCTION-NAMES+"))
                       :test #'string=)))
  (check (equal (cons "c2ffi_record" (ffi "c2ffi_record"))
                (assoc "c2ffi_record" (symbol-value (ffi "+STRUCT-NAMES+"))
                       :test #'string=))))

;;;# The generator
;;;
;;; These call PROCESS-C2FFI-SPEC-FILE on the local spec file
;;; directly, to try the options that the test system doesn't use.

(deftest generator.include-definition
  (flet ((included-p (name location &key (include-definitions :all)
                                         exclude-definitions
                                         (include-sources :all)
                                         exclude-sources)
           (cffi/c2ffi::include-definition?
            name location
            (cffi/c2ffi::compile-rules include-definitions)
            (cffi/c2ffi::compile-rules exclude-definitions)
            (cffi/c2ffi::compile-rules include-sources)
            (cffi/c2ffi::compile-rules exclude-sources))))
    ;; Everything, by default.
    (check (included-p "foo" "/usr/include/foo.h"))
    (check (not (included-p "foo" "/usr/include/foo.h"
                            :exclude-definitions '("^fo"))))
    (check (not (included-p "foo" "/usr/include/foo.h"
                            :exclude-sources '("^/usr/"))))
    ;; Only what some rule includes, after excluding all sources.
    (check (not (included-p "foo" "/usr/include/foo.h"
                            :exclude-sources :all)))
    (check (included-p "foo" "/home/me/foo.h"
                       :exclude-sources :all
                       :include-sources '("^/home/")))
    (check (included-p "foo" "/usr/include/foo.h"
                       :exclude-sources :all
                       :include-definitions '("^foo$")))
    ;; Including a definition by name beats excluding it.
    (check (included-p "foo" "/usr/include/foo.h"
                       :include-definitions '("^foo$")
                       :exclude-definitions '("^foo$")))))

(deftest generator.name-transformer
  (flet ((lispify (name kind &key &allow-other-keys)
           (if (member kind '(:function :struct :field :argument))
               (string-upcase (substitute #\- #\_ name))
               name)))
    (let ((forms (generate-forms (local-spec-pathname)
                                 :ffi-name-transformer #'lispify)))
      (check (find-form 'cffi:defcfun "C2FFI-ADD" forms))
      (check (equal '("c2ffi_add" "C2FFI-ADD")
                    (mapcar #'string (second (find-form 'cffi:defcfun "C2FFI-ADD" forms)))))
      (check (find-form 'cffi:defcstruct "C2FFI-POINT" forms))
      (check (not (find-form 'cffi:defcfun "c2ffi_add" forms))))))

(deftest generator.type-transformer
  (flet ((no-strings (type context &key &allow-other-keys)
           (declare (ignore context))
           type))
    (let* ((forms (generate-forms (local-spec-pathname)
                                  :ffi-type-transformer #'no-strings))
           (greeting (find-form 'cffi:defcfun "c2ffi_greeting" forms)))
      (check (equal '(:pointer :char) (third greeting))))))

(deftest generator.filters
  (let ((forms (generate-forms (local-spec-pathname)
                               :exclude-sources :all
                               :include-definitions '("^c2ffi_add$"))))
    (check (find-form 'cffi:defcfun "c2ffi_add" forms))
    (check (not (find-form 'cffi:defcfun "c2ffi_scale" forms)))
    (check (not (find-form 'cffi:defcstruct "c2ffi_point" forms)))))

(deftest generator.callback-factory
  (let ((seen 0))
    (flet ((factory (&key &allow-other-keys)
             (values (lambda (form &key &allow-other-keys)
                       (when (eq 'cffi:defcfun (first form))
                         (incf seen))
                       '())
                     (lambda (&key &allow-other-keys)
                       `((defparameter ,(intern "*EPILOGUE*" *scratch-package-name*)
                           ,seen))))))
      (let* ((forms (generate-forms (local-spec-pathname)
                                    :callback-factory #'factory))
             (epilogue (find-form 'defparameter "*EPILOGUE*" forms)))
        (check (< 20 seen))
        (check (eql seen (third epilogue)))))))

(deftest generator.prelude-and-library
  (multiple-value-bind (forms text)
      (generate-forms (local-spec-pathname)
                      :prelude (format nil "~%;;; a prelude~%")
                      :foreign-library-name "cffi-tests/c2ffi::scratch-library"
                      :foreign-library-spec
                      `((t ,(namestring
                             (cffi:foreign-library-pathname 'libc2ffitest))))
                      :emit-generated-name-mappings nil)
    (unwind-protect
         (progn
           (check (search ";;; a prelude" text))
           (check (find-form 'cffi:define-foreign-library "SCRATCH-LIBRARY" forms))
           (check (member '(cffi:use-foreign-library scratch-library) forms
                          :test #'equal))
           (check (not (find-form 'defparameter "+FUNCTION-NAMES+" forms))))
      ;; It was loaded while the bindings were being generated.
      (when (cffi:foreign-library-loaded-p 'scratch-library)
        (cffi:close-foreign-library 'scratch-library)))))

(deftest generator.generate-spec-op
  ;; GENERATE-SPEC on a system reaches its c2ffi files, and only them.
  (let ((components (asdf:required-components
                     "cffi-tests/c2ffi"
                     :other-systems nil
                     :goal-operation 'cffi/c2ffi::generate-spec-op
                     :keep-operation 'cffi/c2ffi::generate-spec-op
                     :keep-component 'cffi/c2ffi:c2ffi-file)))
    (check (equal '("c2ffi-test.h")
                  (mapcar #'asdf:component-name components)))))

(deftest generator.not-needed-when-up-to-date
  ;; The bindings were generated while loading this system, so making
  ;; them again would not need the generator.  (This doesn't look at
  ;; COMPONENT-DEPENDS-ON itself, because ASDF caches what it returns
  ;; for as long as a session lasts, as when TEST-SYSTEM runs this.)
  (check (cffi/c2ffi::generated-lisp-file-up-to-date-p (header-component))))

;;;# Running c2ffi
;;;
;;; Skipped unless the c2ffi executable is found, which the CI job that
;;; builds c2ffi insists on by setting CFFI_TESTS_REQUIRE_C2FFI.

(defun require-c2ffi ()
  (unless (cffi/c2ffi::c2ffi-executable-available?)
    (if (uiop:getenvp "CFFI_TESTS_REQUIRE_C2FFI")
        (error "c2ffi executable ~S not found, but CFFI_TESTS_REQUIRE_C2FFI is set."
               cffi/c2ffi::*c2ffi-executable*)
        (skip "c2ffi executable ~S not found" cffi/c2ffi::*c2ffi-executable*))))

(deftest c2ffi.spec-is-up-to-date
  ;; Regenerate the spec for this architecture from a copy of the header,
  ;; and compare the bindings it makes with those from the checked-in
  ;; one.  Comparing the bindings and not the specs leaves out what
  ;; doesn't matter, like the pathnames in them.
  (require-c2ffi)
  (let ((directory (uiop:subpathname
                    (uiop:temporary-directory)
                    (format nil "cffi-c2ffi-test-~36R/"
                            (random (expt 36 8) (make-random-state t))))))
    (unwind-protect
         (let ((header (uiop:subpathname directory "c2ffi-test.h")))
           (ensure-directories-exist header)
           (uiop:copy-file (header-pathname) header)
           (let* ((cffi/c2ffi::*target-archs* (list (cffi/c2ffi::local-arch)))
                  (spec (cffi/c2ffi::ensure-spec-file-is-up-to-date header)))
             ;; The name mappings are alists made from hash tables.
             (check (same-forms-p (generate-forms (local-spec-pathname)
                                                  :emit-generated-name-mappings nil)
                                  (generate-forms spec
                                                  :emit-generated-name-mappings nil)))))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))
