;;;; asm.lisp - bundle memory emitters for Transmeta Crusoe VLIW.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.crusoe)

(defun crusoe-emit-u32 (cpu addr w)
  "Emit one 32-bit little-endian word at ADDR and return (+ addr 4)."
  (declare (type crusoe-cpu cpu) (type (unsigned-byte 32) addr w))
  (crusoe-mem-w32 cpu addr w)
  (wrap 32 (+ addr 4)))

(defun crusoe-emit-bundle (cpu addr btype w0 w1 w2 w3)
  "Emit a 64-bit (btype 1..3) or 128-bit (btype 0) bundle at ADDR -> next byte address."
  (declare (type crusoe-cpu cpu)
           (type (unsigned-byte 32) addr w0 w1 w2 w3)
           (type (unsigned-byte 8) btype))
  (crusoe-mem-w32 cpu addr w0)
  (crusoe-mem-w32 cpu (wrap 32 (+ addr 4)) w1)
  (if (= btype 0)
      (progn
        (crusoe-mem-w32 cpu (wrap 32 (+ addr 8)) w2)
        (crusoe-mem-w32 cpu (wrap 32 (+ addr 12)) w3)
        (wrap 32 (+ addr 16)))
      (wrap 32 (+ addr 8))))

(defun crusoe-emit-t0 (cpu addr lsu alu0 alu1 bru commit)
  "Pack and emit a 128-bit type-0 bundle at ADDR -> (+ addr 16)."
  (declare (type crusoe-cpu cpu)
           (type (unsigned-byte 32) addr lsu alu0 alu1 bru)
           (type (unsigned-byte 8) commit))
  (multiple-value-bind (w0 w1 w2 w3) (crusoe-pack-t0 lsu alu0 alu1 bru commit)
    (declare (type (unsigned-byte 32) w0 w1 w2 w3))
    (crusoe-emit-bundle cpu addr 0 w0 w1 w2 w3)))

(defun crusoe-emit-t0-imm32 (cpu addr lsu alu0 alu1 imm32)
  "Pack and emit a 128-bit type-0 long-immediate bundle at ADDR -> (+ addr 16)."
  (declare (type crusoe-cpu cpu)
           (type (unsigned-byte 32) addr lsu alu0 alu1 imm32))
  (multiple-value-bind (w0 w1 w2 w3) (crusoe-pack-t0-imm32 lsu alu0 alu1 imm32)
    (declare (type (unsigned-byte 32) w0 w1 w2 w3))
    (crusoe-emit-bundle cpu addr 0 w0 w1 w2 w3)))

(defun crusoe-emit-t1 (cpu addr lsu alu1 commit)
  "Pack and emit a 64-bit type-1 bundle at ADDR -> (+ addr 8)."
  (declare (type crusoe-cpu cpu)
           (type (unsigned-byte 32) addr lsu alu1)
           (type (unsigned-byte 8) commit))
  (multiple-value-bind (w0 w1 w2 w3) (crusoe-pack-t1 lsu alu1 commit)
    (declare (type (unsigned-byte 32) w0 w1 w2 w3))
    (crusoe-emit-bundle cpu addr 1 w0 w1 w2 w3)))

(defun crusoe-emit-t2 (cpu addr alu0 alu1 commit)
  "Pack and emit a 64-bit type-2 bundle at ADDR -> (+ addr 8)."
  (declare (type crusoe-cpu cpu)
           (type (unsigned-byte 32) addr alu0 alu1)
           (type (unsigned-byte 8) commit))
  (multiple-value-bind (w0 w1 w2 w3) (crusoe-pack-t2 alu0 alu1 commit)
    (declare (type (unsigned-byte 32) w0 w1 w2 w3))
    (crusoe-emit-bundle cpu addr 2 w0 w1 w2 w3)))

(defun crusoe-emit-t2-imm32 (cpu addr alu0 imm32 commit)
  "Pack and emit a 64-bit type-2 long-immediate bundle at ADDR -> (+ addr 8)."
  (declare (type (unsigned-byte 32) addr alu0 imm32)
           (type (unsigned-byte 8) commit))
  (multiple-value-bind (w0 w1 w2 w3) (crusoe-pack-t2-imm32 alu0 imm32 commit)
    (declare (type (unsigned-byte 32) w0 w1 w2 w3))
    (crusoe-emit-bundle cpu addr 2 w0 w1 w2 w3)))

(defun crusoe-emit-t3 (cpu addr alu0 bru commit)
  "Pack and emit a 64-bit type-3 bundle at ADDR -> (+ addr 8)."
  (declare (type crusoe-cpu cpu)
           (type (unsigned-byte 32) addr alu0 bru)
           (type (unsigned-byte 8) commit))
  (multiple-value-bind (w0 w1 w2 w3) (crusoe-pack-t3 alu0 bru commit)
    (declare (type (unsigned-byte 32) w0 w1 w2 w3))
    (crusoe-emit-bundle cpu addr 3 w0 w1 w2 w3)))
