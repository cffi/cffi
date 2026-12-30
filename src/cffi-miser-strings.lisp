;;;; -*- Mode: lisp; indent-tabs-mode: nil -*-
;;;
;;; cffi-miser-strings.lisp --- Fixed string encodings on Miser.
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

;; Resolve only the selected direction of a known codec when loading the
;; tape. A stripped program then needs neither of the encoding registries.
(defun %fixed-string-call (form function arguments options counter codec env)
  ;; Leave computed keys and repeated :ENCODING arguments alone. Even an
  ;; ignored duplicate can have side effects.
  (unless (and (evenp (length options))
               (loop for (key) on options by #'cddr
                     unless (keywordp key) return nil
                     count (eq key ':encoding) into n
                     finally (return (= n 1))))
    (return-from %fixed-string-call form))
  (let* ((spec (getf options ':encoding))
         (name (and (constantp spec env) (constant-form-value spec env))))
    (unless (and (keywordp name) (gethash name *foreign-string-mappings*))
      (return-from %fixed-string-call form))
    `(,function ,@arguments
       (load-time-value (,counter (lookup-mapping *foreign-string-mappings* ',name)) t)
       (load-time-value (,codec (lookup-mapping *foreign-string-mappings* ',name)) t)
       (load-time-value (null-terminator-len ',name) t)
       ,@(alexandria:remove-from-plist options ':encoding))))

(defun %string-range (string start end)
  (check-type string string)
  ;; Miser strings already hold Unicode characters.
  (with-checked-simple-vector ((s string) (start start) (end end))
    (values s start end)))

(defun %fixed-alloc (string counter encode nul-size &key (null-terminated-p t) (start 0) end)
  (multiple-value-bind (s start end) (%string-range string start end)
    (%allocate-string s start end (funcall counter s start end 0)
                      (if null-terminated-p nul-size 0) encode)))

(defun %fixed-write (string buffer bufsize counter encode nul-size &key (start 0) end offset)
  (multiple-value-bind (s start end) (%string-range string start end)
    (%write-foreign-string s start end (if offset (inc-pointer buffer offset) buffer)
                           bufsize counter encode nul-size)))

(defun %fixed-read (pointer counter decode nul-size
                    &key (offset 0) count (max-chars (1- array-total-size-limit)))
  (unless (null-pointer-p pointer)
    (%decode-string pointer offset (or count (%terminated-length pointer offset nul-size))
                    max-chars counter decode)))

(define-compiler-macro foreign-string-alloc (&whole form string &rest options &environment env)
  (%fixed-string-call form '%fixed-alloc (list string) options 'octet-counter 'encoder env))

(define-compiler-macro lisp-string-to-foreign
    (&whole form string buffer bufsize &rest options &environment env)
  (%fixed-string-call form '%fixed-write (list string buffer bufsize) options
                      'octet-counter 'encoder env))

(define-compiler-macro foreign-string-to-lisp (&whole form pointer &rest options &environment env)
  (%fixed-string-call form '%fixed-read (list pointer) options 'code-point-counter 'decoder env))

(defun %fixed-string-type-p (type)
  (and (member (class-of type) (list (find-class 'foreign-string-type)
                                     (find-class 'foreign-string+ptr-type)))
       (keywordp (encoding type))
       (gethash (encoding type) *foreign-string-mappings*)))

(defmethod expand-to-foreign (value (type foreign-string-type))
  (unless (%fixed-string-type-p type)
    (return-from expand-to-foreign (call-next-method)))
  (once-only (value)
    `(cond ((stringp ,value)
            (values (foreign-string-alloc ,value :encoding ',(encoding type))
                    ,(fst-free-to-foreign-p type)))
           ((pointerp ,value) (values ,value nil))
           (t (error "~A is not a Lisp string or pointer." ,value)))))

(defmethod expand-to-foreign-dyn (value var body (type foreign-string-type))
  (unless (%fixed-string-type-p type)
    (return-from expand-to-foreign-dyn (call-next-method)))
  (with-unique-names (free)
    `(multiple-value-bind (,var ,free) ,(expand-to-foreign value type)
       (unwind-protect (progn ,@body)
         (when ,free (foreign-string-free ,var))))))

(defmethod expand-from-foreign (value (type foreign-string-type))
  (unless (%fixed-string-type-p type)
    (return-from expand-from-foreign (call-next-method)))
  (once-only (value)
    (let* ((decode `(foreign-string-to-lisp ,value :encoding ',(encoding type)))
           (result (if (typep type 'foreign-string+ptr-type)
                       `(list ,decode ,value)
                       `(values ,decode))))
      (if (fst-free-from-foreign-p type)
          `(unwind-protect ,result (foreign-free ,value))
          result))))
