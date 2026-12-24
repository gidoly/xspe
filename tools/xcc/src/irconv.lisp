;;;; irconv.lisp - the shared IR: a value of one scalar type as one of another
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A scalar type here is a class (an integer, a float, or a truth value: 0 or 1 in 8 bits), a width code and,
;;;; for an integer, its signedness.

(in-package :xcc)

(defconstant +irk-int+ 0)
(defconstant +irk-float+ 1)
(defconstant +irk-bool+ 2)

(defun ir-converts-p (fk fw fs tk tw1)
  "whether ir-convert writes an instruction from class FK, width FW, signed FS to class TK, width TW1"
  (declare (type (unsigned-byte 32) fk tk) (type (signed-byte 32) fw tw1) (type (unsigned-byte 8) fs))
  (cond ((or (= fk +irk-float+) (= tk +irk-float+))
         (not (and (= fk +irk-float+) (= tk +irk-float+) (= fw tw1))))
        ((= tk +irk-bool+) (/= fk +irk-bool+))
        (t (or (< tw1 fw) (and (> tw1 fw) (= fs 1))))))

(defun ir-convert (r fk fw fs tk tw1 ts s)
  "the value in R, of class FK, width FW and signed FS, as one of class TK, width TW1 and signed TS; S is free.
   An integer to a float goes by its 64-bit value, a float to an integer toward zero at 64 bits and then the
   low bits, anything to a truth value is whether it is not zero."
  (declare (type (unsigned-byte 32) r fk tk s) (type (signed-byte 32) fw tw1) (type (unsigned-byte 8) fs ts))
  (cond ((and (= fk +irk-float+) (= tk +irk-float+))
         (when (/= tw1 fw) (ir-fcvt tw1 r r)))
        ((= tk +irk-float+)
         ;; an integer's value at 64 bits, then rounded
         (when (and (= fs 1) (< fw 3)) (ir-sext fw r r))
         (ir-itof (= fs 1) tw1 r r))
        ((= fk +irk-float+)
         (cond ((= tk +irk-bool+)
                (ir-const32 s 0)
                (ir-fne fw r r s))
               (t
                ;; toward zero at 64 bits, then the type's low bits
                (ir-ftoi (= ts 1) fw r r)
                (when (< tw1 3) (ir-zext tw1 r r)))))
        ((= tk +irk-bool+)
         (unless (= fk +irk-bool+)
           (ir-const32 s 0)
           (ir-ne fw r r s)))
        ((< tw1 fw) (ir-zext tw1 r r))
        ((and (> tw1 fw) (= fs 1))
         (ir-sext fw r r)
         (when (< tw1 3) (ir-zext tw1 r r))))
  0)
