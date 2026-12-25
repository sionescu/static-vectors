;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-
;;;
;;; --- Foreign memory operations
;;;

(in-package :static-vectors)

(declaim (inline fill-foreign-memory))
(defun fill-foreign-memory (pointer length value)
  "Fill LENGTH octets at POINTER with VALUE and return POINTER.
LENGTH must be a nonnegative integer. If it is zero, no memory is accessed."
  (check-type length unsigned-byte)
  (when (plusp length)
    (%fill-foreign-memory pointer length value))
  pointer)

(declaim (inline replace-foreign-memory))
(defun replace-foreign-memory (dst-ptr src-ptr length)
  "Copy LENGTH octets from SRC-PTR to DST-PTR and return DST-PTR.
LENGTH must be a nonnegative integer. If it is zero or the pointers
refer to the same address, no memory is accessed."
  (check-type length unsigned-byte)
  (unless (or (zerop length) (pointer-eq dst-ptr src-ptr))
    (%replace-foreign-memory dst-ptr src-ptr length))
  dst-ptr)
