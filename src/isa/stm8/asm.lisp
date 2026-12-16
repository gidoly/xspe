;;;; asm.lisp - Big-endian instruction stream emitters for STM8.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.stm8)

(defun stm8-emit8 (addr b0)
  "Emit one byte B0 at 24-bit ADDR; returns ADDR + 1."
  (declare (type u32 addr) (type u8 b0))
  (stm8-wr8 addr b0)
  (logand (+ addr 1) #xFFFFFF))

(defun stm8-emit16 (addr b0 b1)
  "Emit two bytes B0 B1 at 24-bit ADDR; returns ADDR + 2."
  (declare (type u32 addr) (type u8 b0 b1))
  (stm8-wr8 addr b0)
  (stm8-wr8 (+ addr 1) b1)
  (logand (+ addr 2) #xFFFFFF))

(defun stm8-emit24 (addr b0 b1 b2)
  "Emit three bytes B0 B1 B2 at 24-bit ADDR; returns ADDR + 3."
  (declare (type u32 addr) (type u8 b0 b1 b2))
  (stm8-wr8 addr b0)
  (stm8-wr8 (+ addr 1) b1)
  (stm8-wr8 (+ addr 2) b2)
  (logand (+ addr 3) #xFFFFFF))
