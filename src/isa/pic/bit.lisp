;;;; bit.lisp - Microchip PIC bit-oriented file register instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.pic)

(defpic bcf "00 0100 b:3 f:7"
  (:asm f b)
  (:doc "Bit Clear f")
  (let* ((a (pic-read-file cpu f))
         (mask (logxor #xFF (ash 1 b))))
    (declare (type (unsigned-byte 8) a mask))
    (pic-write-file cpu f (logand a mask))))

(defpic bsf "00 0101 b:3 f:7"
  (:asm f b)
  (:doc "Bit Set f")
  (let ((a (pic-read-file cpu f)))
    (declare (type (unsigned-byte 8) a))
    (pic-write-file cpu f (logior a (ash 1 b)))))

(defpic btfsc "00 0110 b:3 f:7"
  (:asm f b)
  (:doc "Bit Test f, Skip if Clear")
  (when (= (logand (pic-read-file cpu f) (ash 1 b)) 0)
    (setf (pic-skip cpu) 1)))

(defpic btfss "00 0111 b:3 f:7"
  (:asm f b)
  (:doc "Bit Test f, Skip if Set")
  (when (/= (logand (pic-read-file cpu f) (ash 1 b)) 0)
    (setf (pic-skip cpu) 1)))
