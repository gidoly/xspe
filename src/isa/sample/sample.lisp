;;;; sample.lisp - instructional minimal ISA: state, encodings, semantics, decoder, executor.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Demonstrates how a single declarative ISA description feeds both the
;;;; interpreter and the generalized solver (src/isel/, src/rec/):
;;;;   - DEFISA + DEFSTRUCT state + DEFREGS + DEFEXCEPTIONS + DEFCONTROL + DEFMEM.
;;;;   - DEFINSN bitfield patterns and semantics in the core vocabulary.
;;;;   - DEFINE-DECODER and DEFINE-EXECUTOR decision trees.
;;;;   - ANY ISA that can ever be used as a guest belongs in src/isa/ (even if also a host).

(in-package :isa.sample)

(defconstant +exc-none+ 0)
(defconstant +exc-illegal+ 1)
(defconstant +exc-halt+ 2)

(defisa sample :width 32 :endian :little :state sample-cpu
  :doc "Instructional minimal 32-bit fixed-width RISC sample ISA")

(defstruct (sample-cpu (:conc-name sample-cpu-))
  (r (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (pc 0 :type u32)
  (npc 0 :type u32)
  (exc 0 :type u8))

(defexceptions sample-cpu :place (sample-cpu-exc cpu)
  :kinds ((:illegal +exc-illegal+) (:breakpoint +exc-halt+)))

(defregs sample-cpu
  (gpr :count 16 :width 32 :zero 0 :role :gpr :slot sample-cpu-r))

(defcontrol sample-cpu :pc (sample-cpu-pc cpu) :npc (sample-cpu-npc cpu)
  :addr-width 32 :insn-bytes 4 :rel-base :pc)

(defmem sample-cpu :order :le :addr-width 32)

;;; ---- Instruction encodings and semantics (core vocabulary) --------------------------------

(definsn sample nop "00000000 0000 0000 0000000000000000"
  (:asm "nop")
  (:doc "No operation")
  nil)

(definsn sample addi "00000001 rd:4 rs:4 imm:16"
  (:asm "addi" rd rs (simm imm))
  (:doc "Add sign-extended 16-bit immediate: r[rd] <- r[rs] + sext(imm)")
  (set-reg gpr rd (wrap 32 (+ (reg gpr rs) (sext 16 imm)))))

(definsn sample add "00000010 rd:4 rs1:4 rs2:4 000000000000"
  (:asm "add" rd rs1 rs2)
  (:doc "Add registers: r[rd] <- r[rs1] + r[rs2]")
  (set-reg gpr rd (wrap 32 (+ (reg gpr rs1) (reg gpr rs2)))))

(definsn sample ld "00000011 rd:4 rs:4 imm:16"
  (:asm "ld" rd rs (simm imm))
  (:doc "Load 32-bit little-endian word from r[rs] + sext(imm)")
  (set-reg gpr rd (mem 32 (wrap 32 (+ (reg gpr rs) (sext 16 imm))))))

(definsn sample st "00000100 rs2:4 rs1:4 imm:16"
  (:asm "st" rs2 rs1 (simm imm))
  (:doc "Store 32-bit little-endian word to r[rs1] + sext(imm)")
  (set-mem 32 (wrap 32 (+ (reg gpr rs1) (sext 16 imm))) (reg gpr rs2)))

(definsn sample beq "00000101 rs1:4 rs2:4 off:16"
  (:asm "beq" rs1 rs2 (simm off))
  (:doc "Branch if equal to pc + sext(off) * 4")
  (when (= (reg gpr rs1) (reg gpr rs2))
    (branch-to (pc-rel (* 4 (sext 16 off))))))

(definsn sample halt "00000110 0000 0000 0000000000000000"
  (:asm "halt")
  (:doc "Raise breakpoint/halt exception")
  (raise :breakpoint))

;;; ---- Decoder, executor, step, run ---------------------------------------------------------

(defun sample-illegal (cpu insn)
  (declare (type sample-cpu cpu) (type u32 insn) (ignore insn))
  (with-isa (sample)
    (raise :illegal))
  nil)

(define-decoder sample-decode sample)
(define-executor sample-execute sample :illegal sample-illegal)

(defun sample-step (cpu)
  (declare (type sample-cpu cpu))
  (with-isa (sample)
    (step-begin)
    (let ((insn (mem 32 (sample-cpu-pc cpu))))
      (sample-execute cpu insn))
    (when (= (sample-cpu-exc cpu) +exc-none+)
      (step-end)))
  nil)

(defun sample-run (cpu max-steps)
  (declare (type sample-cpu cpu) (type u64 max-steps))
  (let ((n 0))
    (declare (type u64 n))
    (loop while (and (< n max-steps) (= (sample-cpu-exc cpu) +exc-none+)) do
      (sample-step cpu)
      (setq n (+ n 1)))
    n))
