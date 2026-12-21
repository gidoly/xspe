;; Two AArch32 models in one build (cmake/models.cmake, src/core/model.lisp): arm946e first, arm7tdmi second, as
;; the DS lists them. Each instruction is defined under both models' ISAs, its body resolved for each model; each
;; model has its own step: ARM-STEP is the first's, (ARM-STEP-OF arm7tdmi cpu) the second's. The same words run on
;; both, from one state each, with what ARMv5TE added defined on the arm946e and UNDEFINED on the arm7tdmi, and
;; the ARMv4 behaviours the arm7tdmi model has (an LDRH from an odd address rotates, a load of the pc does not
;; interwork) where the arm946e has its own. The words are v4t.lisp's and v5.lisp's (llvm-mc).
(in-package :isa.a32)

(defvar *fails* 0)
(defconstant +p+ #x1000)

(defun want (what got expected)
  (format t "~44A ~16,'0X~:[  WRONG, want ~16,'0X~;~]~%" what got (= got expected) expected)
  (unless (= got expected) (incf *fails*)))

(defvar *nine* (make-arm))
(defvar *seven* (make-arm))

;; WORD at +P+ in A32 on CPU, one step of its model (SEVEN: the arm7tdmi)
(defun run-on (cpu seven word)
  (setf (arm-cpsr cpu) #xD3 (arm-exc cpu) 0 (arm-pc cpu) +p+)
  (mem-write 32 +p+ word :le)
  (if seven (arm-step-of arm7tdmi cpu) (arm-step cpu)))

(format t "models ~(~{~A~^ ~}~)~%" (a32-models))
(format t "isas ~(~A ~A ~A / ~A ~A ~A~)~%" (model-isa-of 'arm946e 'a32) (model-isa-of 'arm946e 't32)
        (model-isa-of 'arm946e 't16) (model-isa-of 'arm7tdmi 'a32) (model-isa-of 'arm7tdmi 't32)
        (model-isa-of 'arm7tdmi 't16))

;; clz r0, r1: ARMv5's
(setf (aref (arm-r *nine*) 1) #x00010000 (aref (arm-r *seven*) 1) #x00010000)
(run-on *nine* nil #xE16F0F11)
(want "arm946e clz r0, r1: 15" (aref (arm-r *nine*) 0) 15)
(run-on *seven* t #xE16F0F11)
(want "arm7tdmi clz r0, r1: undefined" (arm-exc *seven*) +exc-illegal+)

;; ldrh r0, [r1] at 0x2001: the arm7tdmi rotates the aligned halfword (:half-rotate)
(mem-write 32 #x2000 #x11223344 :le)
(setf (aref (arm-r *seven*) 1) #x2001)
(run-on *seven* t #xE1D100B0)
(want "arm7tdmi ldrh r0, [r1] (0x2001): rotated" (aref (arm-r *seven*) 0) #x44000033)

;; ldr pc, [r1] of 0x3001: ARMv5 interworks (Thumb at 0x3000), ARMv4 does not (A32 at 0x3000)
(mem-write 32 #x2000 #x3001 :le)
(setf (aref (arm-r *nine*) 1) #x2000 (aref (arm-r *seven*) 1) #x2000)
(run-on *nine* nil #xE591F000)
(want "arm946e ldr pc, [r1] (0x3001): pc" (arm-pc *nine*) #x3000)
(want "  Thumb" (ldb (byte 1 5) (arm-cpsr *nine*)) 1)
(run-on *seven* t #xE591F000)
(want "arm7tdmi ldr pc, [r1] (0x3001): pc" (arm-pc *seven*) #x3000)
(want "  still A32" (ldb (byte 1 5) (arm-cpsr *seven*)) 0)

;; mrc p15, 0, r0, c1, c0, 0: the arm946e's CP15 control register; the arm7tdmi has no CP15
(run-on *seven* t #xEE110F10)
(want "arm7tdmi mrc p15 (control): undefined" (arm-exc *seven*) +exc-illegal+)
(run-on *nine* nil #xEE110F10)
(want "arm946e mrc p15 (control): no exception" (arm-exc *nine*) 0)

;; a macro that reads the model outside an instruction (the recompiler's fetch: no ISA in scope) reads the build's
;; first model, the arm946e, which has no Thumb-2: no halfword starts a 32-bit instruction
(defun first-model-thumb32 (hw) (declare (type (unsigned-byte 16) hw)) (if (thumb32-first-p hw) 1 0))
(want "thumb32-first-p of F000h outside an instruction: 0" (first-model-thumb32 #xF000) 0)

(format t "~A wrong~%" *fails*)
