;;;; types.lisp - the scalar types every machine description uses.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ctil lowers (unsigned-byte N) / (signed-byte N) to the narrowest C
;;;; integer that holds them, single-float to float and double-float to double.

(in-package :core)

(deftype u1 () '(unsigned-byte 1))
(deftype u2 () '(unsigned-byte 2))
(deftype u3 () '(unsigned-byte 3))
(deftype u4 () '(unsigned-byte 4))
(deftype u5 () '(unsigned-byte 5))
(deftype u6 () '(unsigned-byte 6))
(deftype u7 () '(unsigned-byte 7))
(deftype u8 () '(unsigned-byte 8))
(deftype u16 () '(unsigned-byte 16))
(deftype u24 () '(unsigned-byte 24))
(deftype u32 () '(unsigned-byte 32))
(deftype u64 () '(unsigned-byte 64))
(deftype u128 () '(unsigned-byte 128))
(deftype s8 () '(signed-byte 8))
(deftype s16 () '(signed-byte 16))
(deftype s32 () '(signed-byte 32))
(deftype s64 () '(signed-byte 64))
(deftype f32 () 'single-float)
(deftype f64 () 'double-float)

;; Native host word width for DEFHOST/DEFOS-CALL lowering (default 64; overridden by ctil --word-bits N
;; or CORE:DEFINE-HOST-WORD-BITS for 32-bit i486/DOS, 24-bit S/370, 16-bit 6502, or 60-bit CDC hosts).
;; Under ECL / reference evaluation UWORD and SWORD hold up to 64 bits; ctil lowers them to the active
;; target word width.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *ctil-host-word-bits* 64
    "Default native host word width in bits for DEFHOST/DEFOS-CALL lowering (8..64)."))
(deftype uword () '(unsigned-byte 64))
(deftype sword () '(signed-byte 64))
