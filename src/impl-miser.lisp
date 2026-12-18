;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-
;;;
;;; --- Miser implementation
;;;

(in-package :static-vectors)

(defvar *static-vectors* (make-hash-table :test 'eq :synchronized t)
  "Retain vectors until FREE-STATIC-VECTOR because foreign pointers do not
keep them alive.")

(declaim (inline fill-foreign-memory))
(defun fill-foreign-memory (pointer length value)
  "Fill LENGTH octets in foreign memory area POINTER with VALUE."
  (foreign-funcall "memset" :pointer pointer :int value :size length :pointer)
  pointer)

(declaim (inline replace-foreign-memory))
(defun replace-foreign-memory (dst-ptr src-ptr length)
  "Copy LENGTH octets from foreign memory area SRC-PTR to DST-PTR."
  (foreign-funcall "memmove" :pointer dst-ptr :pointer src-ptr :size length :pointer)
  dst-ptr)

(defun %allocate-static-vector (length element-type)
  (let ((upgraded (upgraded-array-element-type element-type)))
    (when (member upgraded '(nil t))
      (error "~S is not a specializable array element type." element-type))
    ;; Editing a UTF-8 string can move its bytes.
    (when (eq upgraded 'character)
      (error "Miser cannot allocate static character vectors."))
    (let ((vector (make-array length :element-type upgraded)))
      (setf (gethash vector *static-vectors*) t)
      vector)))

(declaim (inline static-vector-pointer))
(defun static-vector-pointer (vector &key (offset 0))
  "Return a foreign pointer to the beginning of VECTOR + OFFSET octets.
VECTOR must be a vector created by MAKE-STATIC-VECTOR."
  (check-type offset unsigned-byte)
  (let ((ptr (miser-ffi:vector-data-pointer vector)))
    (if (zerop offset) ptr (inc-pointer ptr offset))))

(declaim (inline free-static-vector))
(defun free-static-vector (vector)
  "Free VECTOR, which must be a vector created by MAKE-STATIC-VECTOR."
  (remhash vector *static-vectors*)
  (values))

(defmacro with-static-vector ((var length &rest args
                               &key (element-type ''(unsigned-byte 8))
                                 initial-contents initial-element)
                              &body body &environment env)
  "Bind VAR to a static vector of length LENGTH and free it on exit from BODY."
  (declare (ignorable element-type initial-contents initial-element))
  (multiple-value-bind (real-element-type length type-spec)
      (canonicalize-args env element-type length)
    (let ((args (copy-list args))
          (vector (gensym "VECTOR")))
      (remf args :element-type)
      `(let ((,vector (make-static-vector ,length ,@args
                                          :element-type ,real-element-type)))
         (unwind-protect
              (let ((,var ,vector))
                (declare (type ,type-spec ,var))
                ,@body)
           (free-static-vector ,vector))))))
