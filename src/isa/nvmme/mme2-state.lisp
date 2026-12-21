;;;; state.lisp - the MME2's state: 24 registers, the carry, two parameters, two results, the method, a loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The macro unit of the 3D engine from Turing on (TU104; the Switch 2's
;;;; GA10F has it, [SCARLETNX] docs/platforms/nx/ounce.md) runs a macro of
;;;; 96-bit instructions. Each instruction has two ALUs and two outputs
;;;; (src/isa/nvmme/mme2-insn.lisp). Its state, as Mesa's simulator keeps it
;;;; ([MESAMME] mme_tu104_sim.c, struct mme_tu104_sim):
;;;;
;;;;   * 24 registers of 32 bits, R0 to R23 (code 24 is ZERO, not a register)
;;;;   * the carry, 32 bits: ADD's and SUB's carry out (1 or 0), MUL's and
;;;;     MULU's high word, which MULH reads
;;;;   * LOAD0 and LOAD1: the parameters that this instruction took
;;;;   * the result of each ALU, which an output reads (ALU0, ALU1): an ALU
;;;;     that its predicate stops keeps the result before
;;;;   * the method: an output's method (a 3D method's number, 14 bits, as
;;;;     Mesa keeps its byte address in 16 bits) and the increment after each
;;;;     send (4 bits)
;;;;   * the instruction (an index from the macro's start, 16 bits) and the
;;;;     next one; the macro's start in the code (its word)
;;;;   * a loop: the iterations left, its first instruction and its last
;;;;   * ENDING: the instruction before had end-next, so this one is the last
;;;;
;;;; The code, the parameters, the 3D engine's registers and the data RAM
;;;; are outside the unit: (mme2-fetch word), (mme2-param), (mme2-send method
;;;; value), (mme2-state method), (mme2-dread index), (mme2-dwrite index
;;;; value) and (mme2-barrier) reach them, and the engine defines them again
;;;; (src/dev/gpu/nvgpu/macro-mme2.lisp). This file's definitions are for a
;;;; build with no engine: they give 0 and keep nothing.

(in-package :isa.nvmme)

(defisa nvmme :width 96 :endian :little :state mme2
  :doc "the macro unit of the Turing to Ada 3D engine (src/isa/nvmme/README.md)")

(defstruct (mme2 (:conc-name mme2-))
  (r (make-array 24 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (24)))
  (carry 0 :type (unsigned-byte 32))     ; ADD's and SUB's carry out, MUL's and MULU's high word
  (load0 0 :type (unsigned-byte 32))     ; the parameters this instruction took
  (load1 0 :type (unsigned-byte 32))
  (res0 0 :type (unsigned-byte 32))      ; the result of ALU 0 and ALU 1, which the outputs read
  (res1 0 :type (unsigned-byte 32))
  (method 0 :type (unsigned-byte 16))    ; the method of the next send (14 bits)
  (incr 0 :type (unsigned-byte 8))       ; added to it after each send (4 bits)
  (base 0 :type (unsigned-byte 32))      ; the macro's first word in the code
  (ip 0 :type (unsigned-byte 16))        ; the instruction being executed, from the macro's start
  (next 0 :type (unsigned-byte 16))      ; the next one
  (ending 0 :type (unsigned-byte 8))     ; 1: the instruction before had end-next, this one is the last
  (took 0 :type (unsigned-byte 8))       ; 1: a conditional branch was taken; 2: JAL was taken
  (running 0 :type (unsigned-byte 8))    ; 1: a macro runs
  (paused 0 :type (unsigned-byte 8))     ; UNVERIFIED: 1: paused between steps (mme2-pause)
  (loop-count 0 :type (unsigned-byte 32)) ; the iterations of the loop still to run after this one
  (loop-start 0 :type (unsigned-byte 16)) ; the LOOP instruction: the body starts after it
  (loop-end 0 :type (unsigned-byte 16))  ; the body's last instruction
  (steps 0 :type (unsigned-byte 32)))    ; instructions run in this call

;; the instructions one macro call may run, as the Switch's unit (src/isa/nvmme: ScarletNX's MME_STEPS)
(defconstant +mme2-steps+ 5000000)

(defregs mme2
  (gpr :count 24 :width 32 :role :gpr :slot mme2-r)
  (carry :width 32 :slot mme2-carry))
(defcontrol mme2 :pc (mme2-ip cpu) :npc (mme2-next cpu) :addr-width 16 :insn-bytes 1 :rel-base :pc)

;;; ---- what a macro reaches outside the unit -----------------------------------------------------------------

(declaim (notinline mme2-fetch mme2-param mme2-send mme2-state mme2-dread mme2-dwrite mme2-barrier))

(defun mme2-fetch (word)
  "the code's word WORD: the engine defines it again"
  (declare (type (unsigned-byte 32) word) (ignorable word))
  0)

(defun mme2-param ()
  "the call's next parameter: the engine defines it again"
  0)

(defun mme2-send (method value)
  "VALUE to the 3D engine's METHOD (14 bits): the engine defines it again"
  (declare (type (unsigned-byte 32) method value) (ignorable method value))
  nil)

(defun mme2-state (method)
  "the 3D engine's register METHOD (14 bits): the engine defines it again"
  (declare (type (unsigned-byte 32) method) (ignorable method))
  0)

(defun mme2-dread (index)
  "the data RAM's word INDEX (below +mme2-dram-words+): the engine defines it again"
  (declare (type (unsigned-byte 32) index) (ignorable index))
  0)

(defun mme2-dwrite (index value)
  "VALUE to the data RAM's word INDEX (below +mme2-dram-words+): the engine defines it again"
  (declare (type (unsigned-byte 32) index value) (ignorable index value))
  nil)

(defun mme2-barrier ()
  "EXTENDED 0x1000 1: the parameters come from the memory that MME_DMA_READ_FIFOED named; the engine defines it
   again"
  nil)
