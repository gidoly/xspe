;;;; asm.lisp - CRX instruction emitters writing little-endian 16/32/48-bit words.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.crx)

(defun crx-enc16 (cpu addr w0)
  "Emit one 16-bit little-endian CRX instruction halfword W0 at ADDR; returns ADDR + 2."
  (declare (type crx-cpu cpu) (type u32 addr) (type u16 w0))
  (with-isa (crx)
    (set-mem 16 addr w0))
  (wrap 32 (+ addr 2)))

(defun crx-enc32 (cpu addr w0 w1)
  "Emit a 32-bit CRX instruction (W0 then W1) at ADDR; returns ADDR + 4."
  (declare (type crx-cpu cpu) (type u32 addr) (type u16 w0 w1))
  (with-isa (crx)
    (set-mem 16 addr w0)
    (set-mem 16 (wrap 32 (+ addr 2)) w1))
  (wrap 32 (+ addr 4)))

(defun crx-enc48 (cpu addr w0 w1 w2)
  "Emit a 48-bit CRX instruction (W0, W1, W2) at ADDR; returns ADDR + 6."
  (declare (type crx-cpu cpu) (type u32 addr) (type u16 w0 w1 w2))
  (with-isa (crx)
    (set-mem 16 addr w0)
    (set-mem 16 (wrap 32 (+ addr 2)) w1)
    (set-mem 16 (wrap 32 (+ addr 4)) w2))
  (wrap 32 (+ addr 6)))
