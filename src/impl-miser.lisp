;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-
;;;
;;; --- Miser implementation
;;;

(in-package :static-vectors)

(defvar *static-vectors* (make-hash-table :test 'eq :synchronized t)
  "Pinned static vectors kept alive until FREE-STATIC-VECTOR releases them.")

(defun fill-foreign-memory (pointer length value)
  "Fill LENGTH octets in foreign memory area POINTER with VALUE."
  (check-type length (integer 0 *))
  (let* ((byte (logand value #xFF))
         (word (* byte #x0101010101010101))
         (words (ash length -3))
         (offset 0))
    (dotimes (i words)
      (setf (miser-ffi:foreign-ref pointer ':uint64 offset) word)
      (incf offset 8))
    (loop :while (< offset length)
          :do (setf (miser-ffi:foreign-ref pointer ':uint8 offset) byte)
              (incf offset)))
  pointer)

(defun replace-foreign-memory (dst-ptr src-ptr length)
  "Copy LENGTH octets from foreign memory area SRC-PTR to DST-PTR."
  (check-type length (integer 0 *))
  (let ((dst-addr (miser-ffi:foreign-pointer-address dst-ptr))
        (src-addr (miser-ffi:foreign-pointer-address src-ptr)))
    (cond ((or (zerop length) (= dst-addr src-addr))
           dst-ptr)
          ((and (> dst-addr src-addr) (< dst-addr (+ src-addr length)))
           ;; Overlapping backward copy.
           (let ((offset length))
             (loop :while (>= offset 8)
                   :do (decf offset 8)
                       (setf (miser-ffi:foreign-ref dst-ptr ':uint64 offset)
                             (miser-ffi:foreign-ref src-ptr ':uint64 offset)))
             (loop :while (> offset 0)
                   :do (decf offset)
                       (setf (miser-ffi:foreign-ref dst-ptr ':uint8 offset)
                             (miser-ffi:foreign-ref src-ptr ':uint8 offset)))))
          (t
           ;; Non-overlapping or forward copy.
           (let ((words (ash length -3))
                 (offset 0))
             (dotimes (i words)
               (setf (miser-ffi:foreign-ref dst-ptr ':uint64 offset)
                     (miser-ffi:foreign-ref src-ptr ':uint64 offset))
               (incf offset 8))
             (loop :while (< offset length)
                   :do (setf (miser-ffi:foreign-ref dst-ptr ':uint8 offset)
                             (miser-ffi:foreign-ref src-ptr ':uint8 offset))
                       (incf offset))))))
  dst-ptr)

(defun %allocate-static-vector (length element-type)
  (let ((upgraded (upgraded-array-element-type element-type)))
    (when (member upgraded '(nil t))
      (error "~S is not a specializable array element type." element-type))
    ;; Editing a UTF-8 string can move its bytes even when the string is pinned.
    (when (eq upgraded 'character)
      (error "Miser cannot allocate static character vectors."))
    (let ((vector (make-array length :element-type upgraded)))
      (miser-ffi:with-vector-data-pointer (ptr vector)
        (declare (ignore ptr))
        (setf (gethash vector *static-vectors*) t))
      vector)))

(declaim (inline static-vector-pointer))
(defun static-vector-pointer (vector &key (offset 0))
  "Return a foreign pointer to the beginning of VECTOR + OFFSET octets.
VECTOR must be a vector created by MAKE-STATIC-VECTOR."
  (check-type offset unsigned-byte)
  (miser-ffi:with-vector-data-pointer (ptr vector)
    (cond ((zerop offset) ptr)
          (t (miser-ffi:inc-pointer ptr offset)))))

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
