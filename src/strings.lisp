;;;; -*- Mode: lisp; indent-tabs-mode: nil -*-
;;;
;;; strings.lisp --- Operations on foreign strings.
;;;
;;; Copyright (C) 2005-2006, James Bielman  <jamesjb@jamesjb.com>
;;; Copyright (C) 2005-2007, Luis Oliveira  <loliveira@common-lisp.net>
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

;;;# Foreign String Conversion
;;;
;;; Functions for converting NULL-terminated C-strings to Lisp strings
;;; and vice versa.  The string functions accept an ENCODING keyword
;;; argument which is used to specify the encoding to use when
;;; converting to/from foreign strings.

(defvar *default-foreign-encoding* :utf-8
  "Default foreign encoding.")

;;; TODO: refactor, sigh.  Also, this should probably be a function.
(defmacro bget (ptr off &optional (bytes 1) (endianness :ne))
  (let ((big-endian (member endianness
                            '(:be #+big-endian :ne #+little-endian :re))))
    (once-only (ptr off)
      (ecase bytes
        (1 `(mem-ref ,ptr :uint8 ,off))
        (2 (if big-endian
               #+big-endian
               `(mem-ref ,ptr :uint16 ,off)
               #-big-endian
               `(dpb (mem-ref ,ptr :uint8 ,off) (byte 8 8)
                     (mem-ref ,ptr :uint8 (1+ ,off)))
               #+little-endian
               `(mem-ref ,ptr :uint16 ,off)
               #-little-endian
               `(dpb (mem-ref ,ptr :uint8 (1+ ,off)) (byte 8 8)
                     (mem-ref ,ptr :uint8 ,off))))
        (4 (if big-endian
               #+big-endian
               `(mem-ref ,ptr :uint32 ,off)
               #-big-endian
               `(dpb (mem-ref ,ptr :uint8 ,off) (byte 8 24)
                     (dpb (mem-ref ,ptr :uint8 (1+ ,off)) (byte 8 16)
                          (dpb (mem-ref ,ptr :uint8 (+ ,off 2)) (byte 8 8)
                               (mem-ref ,ptr :uint8 (+ ,off 3)))))
               #+little-endian
               `(mem-ref ,ptr :uint32 ,off)
               #-little-endian
               `(dpb (mem-ref ,ptr :uint8 (+ ,off 3)) (byte 8 24)
                     (dpb (mem-ref ,ptr :uint8 (+ ,off 2)) (byte 8 16)
                          (dpb (mem-ref ,ptr :uint8 (1+ ,off)) (byte 8 8)
                               (mem-ref ,ptr :uint8 ,off))))))))))

(defmacro bset (val ptr off &optional (bytes 1) (endianness :ne))
  (let ((big-endian (member endianness
                            '(:be #+big-endian :ne #+little-endian :re))))
    (ecase bytes
      (1 `(setf (mem-ref ,ptr :uint8 ,off) ,val))
      (2 (if big-endian
             #+big-endian
             `(setf (mem-ref ,ptr :uint16 ,off) ,val)
             #-big-endian
             `(setf (mem-ref ,ptr :uint8 (1+ ,off)) (ldb (byte 8 0) ,val)
                    (mem-ref ,ptr :uint8 ,off) (ldb (byte 8 8) ,val))
             #+little-endian
             `(setf (mem-ref ,ptr :uint16 ,off) ,val)
             #-little-endian
             `(setf (mem-ref ,ptr :uint8 ,off) (ldb (byte 8 0) ,val)
                    (mem-ref ,ptr :uint8 (1+ ,off)) (ldb (byte 8 8) ,val))))
      (4 (if big-endian
             #+big-endian
             `(setf (mem-ref ,ptr :uint32 ,off) ,val)
             #-big-endian
             `(setf (mem-ref ,ptr :uint8 (+ 3 ,off)) (ldb (byte 8 0) ,val)
                    (mem-ref ,ptr :uint8 (+ 2 ,off)) (ldb (byte 8 8) ,val)
                    (mem-ref ,ptr :uint8 (1+ ,off)) (ldb (byte 8 16) ,val)
                    (mem-ref ,ptr :uint8 ,off) (ldb (byte 8 24) ,val))
             #+little-endian
             `(setf (mem-ref ,ptr :uint32 ,off) ,val)
             #-little-endian
             `(setf (mem-ref ,ptr :uint8 ,off) (ldb (byte 8 0) ,val)
                    (mem-ref ,ptr :uint8 (1+ ,off)) (ldb (byte 8 8) ,val)
                    (mem-ref ,ptr :uint8 (+ ,off 2)) (ldb (byte 8 16) ,val)
                    (mem-ref ,ptr :uint8 (+ ,off 3)) (ldb (byte 8 24) ,val)))))))

;;; TODO: tackle optimization notes.
(defparameter *foreign-string-mappings*
  (instantiate-concrete-mappings
   ;; :optimize ((speed 3) (debug 0) (compilation-speed 0) (safety 0))
   :octet-seq-getter bget
   :octet-seq-setter bset
   :octet-seq-type foreign-pointer
   :code-point-seq-getter babel::string-get
   :code-point-seq-setter babel::string-set
   :code-point-seq-type babel:simple-unicode-string))

(defun null-terminator-len (encoding)
  (length (enc-nul-encoding (get-character-encoding encoding))))

(defun %write-foreign-string (string start end buffer bufsize counter encode nul-len)
  (assert (plusp bufsize))
  (multiple-value-bind (size end)
      (funcall counter string start end (- bufsize nul-len))
    (funcall encode string start end buffer 0)
    (dotimes (i nul-len)
      (setf (mem-ref buffer :char (+ size i)) 0)))
  buffer)

(defun lisp-string-to-foreign (string buffer bufsize &key (start 0) end offset
                               (encoding *default-foreign-encoding*))
  (check-type string string)
  (when offset
    (setq buffer (inc-pointer buffer offset)))
  (with-checked-simple-vector ((string (coerce string 'babel:unicode-string))
                               (start start) (end end))
    (declare (type simple-string string))
    (let ((mapping (lookup-mapping *foreign-string-mappings* encoding)))
      (%write-foreign-string string start end buffer bufsize
                             (octet-counter mapping) (encoder mapping)
                             (null-terminator-len encoding)))))

;;; Expands into a loop that calculates the length of the foreign
;;; string at PTR plus OFFSET, using ACCESSOR and looking for a null
;;; terminator of LENGTH bytes.
(defmacro %foreign-string-length (ptr offset type length)
  (once-only (ptr offset)
    `(do ((i 0 (+ i ,length)))
         ((zerop (mem-ref ,ptr ,type (+ ,offset i))) i)
       (declare (fixnum i)))))

;;; Return the length in octets of the null terminated foreign string
;;; at POINTER plus OFFSET octets, assumed to be encoded in ENCODING,
;;; a CFFI encoding.  This should be smart enough to look for 8-bit vs
;;; 16-bit null terminators, as appropriate for the encoding.
(defun %terminated-length (pointer offset nul-length)
  (ecase nul-length
    (1 (%foreign-string-length pointer offset :uint8 1))
    (2 (%foreign-string-length pointer offset :uint16 2))
    (4 (%foreign-string-length pointer offset :uint32 4))))

(defun foreign-string-length (pointer &key (encoding *default-foreign-encoding*)
                              (offset 0))
  (%terminated-length pointer offset (null-terminator-len encoding)))

(defun %decode-string (pointer offset count max-chars counter decode)
  (assert (plusp max-chars))
  (multiple-value-bind (size new-end)
      (funcall counter pointer offset (+ offset count) max-chars)
    (let ((string (make-string size :element-type 'babel:unicode-char)))
      (funcall decode pointer offset new-end string 0)
      (values string (- new-end offset)))))

(defun foreign-string-to-lisp (pointer &key (offset 0) count
                               (max-chars (1- array-total-size-limit))
                               (encoding *default-foreign-encoding*))
  "Copy at most COUNT bytes from POINTER plus OFFSET encoded in
ENCODING into a Lisp string and return it.  If POINTER is a null
pointer, NIL is returned."
  (unless (null-pointer-p pointer)
    (let ((count (or count
                     (foreign-string-length
                      pointer :encoding encoding :offset offset)))
          (mapping (lookup-mapping *foreign-string-mappings* encoding)))
      (%decode-string pointer offset count max-chars
                      (code-point-counter mapping) (decoder mapping)))))

;;;# Using Foreign Strings

(defun %allocate-string (string start end count nul-length encode)
  (let* ((length (+ count nul-length))
         (ptr (foreign-alloc :char :count length)))
    (unwind-protect-case ()
        (progn
          (funcall encode string start end ptr 0)
          (dotimes (i nul-length)
            (setf (mem-ref ptr :char (+ count i)) 0)))
      (:abort (foreign-free ptr)))
    (values ptr length)))

(defun foreign-string-alloc (string &key (encoding *default-foreign-encoding*)
                             (null-terminated-p t) (start 0) end)
  "Allocate a foreign string containing Lisp string STRING.
The string must be freed with FOREIGN-STRING-FREE."
  (check-type string string)
  (with-checked-simple-vector ((string (coerce string 'babel:unicode-string))
                               (start start) (end end))
    (declare (type simple-string string))
    (let* ((mapping (lookup-mapping *foreign-string-mappings* encoding))
           (count (funcall (octet-counter mapping) string start end 0))
           (nul-length (if null-terminated-p (null-terminator-len encoding) 0)))
      (%allocate-string string start end count nul-length (encoder mapping)))))

(defun foreign-string-free (ptr)
  "Free a foreign string allocated by FOREIGN-STRING-ALLOC."
  (foreign-free ptr))

(defmacro with-foreign-string ((var-or-vars lisp-string &rest args) &body body)
  "VAR-OR-VARS is not evaluated and should be a list of the form
\(VAR &OPTIONAL BYTE-SIZE-VAR) or just a VAR symbol.  VAR is
bound to a foreign string containing LISP-STRING in BODY.  When
BYTE-SIZE-VAR is specified then bind the C buffer size
\(including the possible null terminator\(s)) to this variable."
  (destructuring-bind (var &optional size-var)
      (ensure-list var-or-vars)
    `(multiple-value-bind (,var ,@(when size-var (list size-var)))
         (foreign-string-alloc ,lisp-string ,@args)
       (unwind-protect
            (progn ,@body)
         (foreign-string-free ,var)))))

(defmacro with-foreign-strings (bindings &body body)
  "See WITH-FOREIGN-STRING's documentation."
  (if bindings
      `(with-foreign-string ,(first bindings)
         (with-foreign-strings ,(rest bindings)
           ,@body))
      `(progn ,@body)))

(defmacro with-foreign-pointer-as-string
    ((var-or-vars size &rest args) &body body)
  "VAR-OR-VARS is not evaluated and should be a list of the form
\(VAR &OPTIONAL SIZE-VAR) or just a VAR symbol.  VAR is bound to
a foreign buffer of size SIZE within BODY.  The return value is
constructed by calling FOREIGN-STRING-TO-LISP on the foreign
buffer along with ARGS." ; fix wording, sigh
  (destructuring-bind (var &optional size-var)
      (ensure-list var-or-vars)
    `(with-foreign-pointer (,var ,size ,size-var)
       (progn
         ,@body
         (values (foreign-string-to-lisp ,var ,@args))))))

;;;# Automatic Conversion of Foreign Strings

(define-foreign-type foreign-string-type ()
  (;; CFFI encoding of this string.
   (encoding :initform nil :initarg :encoding :reader encoding)
   ;; Should we free after translating from foreign?
   (free-from-foreign :initarg :free-from-foreign
                      :reader fst-free-from-foreign-p
                      :initform nil :type boolean)
   ;; Should we free after translating to foreign?
   (free-to-foreign :initarg :free-to-foreign
                    :reader fst-free-to-foreign-p
                    :initform t :type boolean))
  (:actual-type :pointer)
  (:simple-parser :string))

;;; describe me
(defun fst-encoding (type)
  (or (encoding type) *default-foreign-encoding*))

;;; Display the encoding when printing a FOREIGN-STRING-TYPE instance.
(defmethod print-object ((type foreign-string-type) stream)
  (print-unreadable-object (type stream :type t)
    (format stream "~S" (fst-encoding type))))

(defmethod translate-to-foreign ((s string) (type foreign-string-type))
  (values (foreign-string-alloc s :encoding (fst-encoding type))
          (fst-free-to-foreign-p type)))

(defmethod translate-to-foreign (obj (type foreign-string-type))
  (cond
    ((pointerp obj)
     (values obj nil))
    ;; FIXME: we used to support UB8 vectors but not anymore.
    ;; ((typep obj '(array (unsigned-byte 8)))
    ;;  (values (foreign-string-alloc obj) t))
    (t (error "~A is not a Lisp string or pointer." obj))))

(defmethod translate-from-foreign (ptr (type foreign-string-type))
  (unwind-protect
       (values (foreign-string-to-lisp ptr :encoding (fst-encoding type)))
    (when (fst-free-from-foreign-p type)
      (foreign-free ptr))))

(defmethod free-translated-object (ptr (type foreign-string-type) free-p)
  (when free-p
    (foreign-string-free ptr)))

(defmethod expand-to-foreign-dyn-indirect
    (value var body (type foreign-string-type))
  (alexandria:with-gensyms (str)
    (expand-to-foreign-dyn
     value
     str
     (list 
      (expand-to-foreign-dyn-indirect str var body (parse-type :pointer)))
     type)))

;;;# STRING+PTR

(define-foreign-type foreign-string+ptr-type (foreign-string-type)
  ()
  (:simple-parser :string+ptr))

(defmethod translate-from-foreign (value (type foreign-string+ptr-type))
  (list (call-next-method) value))

#+miser
(progn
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
            result)))))
