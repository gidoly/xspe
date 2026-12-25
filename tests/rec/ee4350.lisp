;;;; ee4350.lisp - Deterministic PS2 EE parity test for Issue #4350 (native LWC1/SWC1/FPU)
;;;; and direct RAM instruction fetch in ps2-ee-rec-step.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(defconstant +t-org+  #x00900000)
(defconstant +t-data+ #x00A00000)
(defconstant +t-steps+ 6000)

(defmacro def-ee4350-prog (name len-name &rest forms)
  (let* ((ws (loop for f in forms
                   collect (apply #'isa-encode 'isa.mips::r5900 (car f) (cdr f))))
         (padded (append ws (make-list (- 48 (length ws)) :initial-element 0))))
    `(progn
       (defconstant ,len-name ,(length ws))
       (declaim (type (simple-array u32 (48)) ,name))
       (defparameter ,name (make-array 48 :element-type '(unsigned-byte 32)
                                       :initial-contents ',padded)))))

;; Program 1: LWC1 / SWC1 / FPU arithmetic & compare loop across RAM (r10=00A00000),
;; KSEG0 (r11=80A00000), KSEG1 (r12=A0A00000), uncached (r13=20A00000),
;; uncached-accelerated (r16=30A00000), and scratchpad (r17=70000000).
;; Zero interpreter calls expected (LWC1/SWC1 and all FPU ops run natively).
(def-ee4350-prog *prog-lwc1-fpu* +prog-lwc1-fpu-len+
  ;; Loop (200 iterations, r14 = counter):
  (isa.mips::lwc1  :ft 1 :rs 10 :imm 0)      ; f1 = RAM[0]
  (isa.mips::lwc1  :ft 2 :rs 11 :imm 4)      ; f2 = KSEG0[4]
  (isa.mips::lwc1  :ft 3 :rs 12 :imm 8)      ; f3 = KSEG1[8]
  (isa.mips::lwc1  :ft 4 :rs 13 :imm 12)     ; f4 = UC[12]
  (isa.mips::lwc1  :ft 5 :rs 16 :imm 16)     ; f5 = UCA[16] (in-block I/O)
  (isa.mips::lwc1  :ft 6 :rs 17 :imm 0)      ; f6 = SPR[0]
  (isa.mips::add.s :fd 7 :fs 1 :ft 2)
  (isa.mips::mul.s :fd 8 :fs 3 :ft 4)
  (isa.mips::sub.s :fd 7 :fs 7 :ft 5)
  (isa.mips::add.s :fd 7 :fs 7 :ft 6)
  (isa.mips::add.s :fd 7 :fs 7 :ft 8)
  (isa.mips::c.lt.s :fs 7 :ft 2)
  (isa.mips::bc1t  :offset 2)
  (isa.mips::sll   :rd 0 :rt 0 :sa 0)
  (isa.mips::add.s :fd 7 :fs 7 :ft 1)
  (isa.mips::swc1  :ft 7 :rs 10 :imm 0)
  (isa.mips::swc1  :ft 7 :rs 17 :imm 0)
  (isa.mips::addiu :rt 14 :rs 14 :imm #xFFFF)
  (isa.mips::bne   :rs 14 :rt 0 :offset #xFFED)
  (isa.mips::sll   :rd 0 :rt 0 :sa 0)
  (isa.mips::beq   :rs 0 :rt 0 :offset #xFFFF)
  (isa.mips::sll   :rd 0 :rt 0 :sa 0))

;; Program 2: Direct-stack ($sp = r29) LWC1 + FPU + SWC1 loop
(def-ee4350-prog *prog-lwc1-sp* +prog-lwc1-sp-len+
  (isa.mips::lwc1  :ft 1 :rs 29 :imm 0)
  (isa.mips::lwc1  :ft 2 :rs 29 :imm 4)
  (isa.mips::add.s :fd 3 :fs 1 :ft 2)
  (isa.mips::swc1  :ft 3 :rs 29 :imm 0)
  (isa.mips::addiu :rt 14 :rs 14 :imm #xFFFF)
  (isa.mips::bne   :rs 14 :rt 0 :offset #xFFFA)
  (isa.mips::sll   :rd 0 :rt 0 :sa 0)
  (isa.mips::beq   :rs 0 :rt 0 :offset #xFFFF)
  (isa.mips::sll   :rd 0 :rt 0 :sa 0))

;; Program 3: Misaligned LWC1 -> AdEL (exc 4)
(def-ee4350-prog *prog-lwc1-mis* +prog-lwc1-mis-len+
  (isa.mips::addiu :rt 1 :rs 0 :imm 11)
  (isa.mips::lwc1  :ft 2 :rs 10 :imm 1)
  (isa.mips::addiu :rt 1 :rs 1 :imm 1)
  (isa.mips::beq   :rs 0 :rt 0 :offset #xFFFF)
  (isa.mips::sll   :rd 0 :rt 0 :sa 0))

;; Program 4: Misaligned SWC1 -> AdES (exc 5)
(def-ee4350-prog *prog-swc1-mis* +prog-swc1-mis-len+
  (isa.mips::addiu :rt 1 :rs 0 :imm 22)
  (isa.mips::swc1  :ft 2 :rs 10 :imm 2)
  (isa.mips::addiu :rt 1 :rs 1 :imm 1)
  (isa.mips::beq   :rs 0 :rt 0 :offset #xFFFF)
  (isa.mips::sll   :rd 0 :rt 0 :sa 0))

;; Program 5: Small ALU/branch sequence for direct ps2-ee-rec-step fetch testing
(def-ee4350-prog *prog-step* +prog-step-len+
  (isa.mips::addiu :rt 1 :rs 0 :imm 7)
  (isa.mips::addiu :rt 2 :rs 1 :imm 13)
  (isa.mips::addu  :rd 3 :rs 1 :rt 2)
  (isa.mips::xor   :rd 4 :rs 3 :rt 1)
  (isa.mips::sll   :rd 0 :rt 0 :sa 0))

(declaim (type u32 *t-fails*))
(defparameter *t-fails* 0)

(defun t-reset (pc cu1)
  (declare (type u32 pc cu1))
  (let ((c sys.ps2::*ee*)
        (g (isa.mips::mips-gpr sys.ps2::*ee*))
        (f (isa.mips::mips-fpr sys.ps2::*ee*))
        (c0 (isa.mips::mips-cop0 sys.ps2::*ee*)))
    (dotimes (i 32)
      (setf (aref g i) 0
            (aref f i) 0
            (aref c0 i) 0))
    (setf (aref c0 12) (if (= cu1 1) #x20000000 0)
          (isa.mips::mips-facc c) 0
          (isa.mips::mips-fcr31 c) 0
          (isa.mips::mips-pc c) pc
          (isa.mips::mips-npc c) (wrap 32 (+ pc 4))
          (isa.mips::mips-nnpc c) (wrap 32 (+ pc 8))
          (isa.mips::mips-bd c) 0
          (isa.mips::mips-exc c) 0
          (isa.mips::mips-retired c) 0)
    (setq sys.ps2::*ee-cycles* 0
          sys.ps2::*ee-retired-mark* 0
          sys.ps2::*ee-insns* 0))
  ;; Seed IEEE-754 floats into RAM (+t-data+) and SPR: 1.5, 0.25, 2.0, 0.5, 0.125, 0.75
  (sys.ps2::ram-write32 (+ +t-data+ 0)  #x3FC00000) ; 1.5f
  (sys.ps2::ram-write32 (+ +t-data+ 4)  #x3E800000) ; 0.25f
  (sys.ps2::ram-write32 (+ +t-data+ 8)  #x40000000) ; 2.0f
  (sys.ps2::ram-write32 (+ +t-data+ 12) #x3F000000) ; 0.5f
  (sys.ps2::ram-write32 (+ +t-data+ 16) #x3E000000) ; 0.125f
  (sys.ps2::ram-write32 sys.ps2::+spr-flat+ #x3F400000) ; 0.75f
  (rec-reset)
  (rec-link-forget)
  nil)

(defun t-load-prog (pa arr n)
  (declare (type u32 pa n) (type (simple-array u32 (48)) arr))
  (dotimes (i n)
    (sys.ps2::ram-write32 (+ pa (* i 4)) (aref arr i)))
  nil)

(defun t-mix (h v)
  (declare (type u64 h v))
  (wrap 64 (* (logxor h v) #x100000001B3)))

(defun t-hash ()
  (let ((h #xCBF29CE484222325)
        (c sys.ps2::*ee*)
        (g (isa.mips::mips-gpr sys.ps2::*ee*))
        (f (isa.mips::mips-fpr sys.ps2::*ee*)))
    (declare (type u64 h))
    (dotimes (i 32) (setq h (t-mix h (aref g i))))
    (dotimes (i 32) (setq h (t-mix h (aref f i))))
    (setq h (t-mix h (isa.mips::mips-facc c))
          h (t-mix h (isa.mips::mips-fcr31 c))
          h (t-mix h (isa.mips::mips-pc c))
          h (t-mix h (isa.mips::mips-exc c))
          h (t-mix h (isa.mips::mips-retired c))
          h (t-mix h (sys.ps2::ram-read64 +t-data+))
          h (t-mix h (sys.ps2::ram-read64 sys.ps2::+spr-flat+)))
    h))

(defun t-init (mode)
  (declare (type u32 mode))
  (let ((g (isa.mips::mips-gpr sys.ps2::*ee*)))
    (case mode
      (1 (setf (aref g 10) +t-data+
               (aref g 11) (logior #x80000000 +t-data+)
               (aref g 12) (logior #xA0000000 +t-data+)
               (aref g 13) (logior #x20000000 +t-data+)
               (aref g 16) (logior #x30000000 +t-data+)
               (aref g 17) #x70000000
               (aref g 14) 200))
      (2 (setf (aref g 29) +t-data+
               (aref g 14) 200))
      (t (setf (aref g 10) +t-data+))))
  nil)

(defun t-run-block (label arr n mode cu1 max-calls)
  (declare (type string label) (type (simple-array u32 (48)) arr) (type u32 n mode cu1 max-calls))
  (let ((h-i 0) (h-r 0) (exc-i 0) (exc-r 0) (calls 0))
    (declare (type u64 h-i h-r calls) (type u32 exc-i exc-r))
    (t-reset +t-org+ cu1)
    (t-load-prog +t-org+ arr n)
    (t-init mode)
    (setq *rec-enabled* 0)
    (sys.ps2::cpu-steps sys.ps2::*ee* +t-steps+)
    (setq h-i (t-hash) exc-i (isa.mips::mips-exc sys.ps2::*ee*))
    (t-reset +t-org+ cu1)
    (t-load-prog +t-org+ arr n)
    (t-init mode)
    (let ((c0 *rec-calls-run*))
      (declare (type u64 c0))
      (setq *rec-enabled* 1)
      (sys.ps2::cpu-steps sys.ps2::*ee* +t-steps+)
      (setq calls (- *rec-calls-run* c0)
            h-r (t-hash)
            exc-r (isa.mips::mips-exc sys.ps2::*ee*)))
    (host-write-string label)
    (host-write-string ": hash ") (host-write-hex h-r 16)
    (host-write-string ", exc ") (host-write-udec exc-r)
    (host-write-string ", interpreter calls ") (host-write-udec calls)
    (if (and (= h-i h-r) (= exc-i exc-r) (<= calls max-calls))
        (host-write-string " PASS")
        (progn
          (setq *t-fails* (+ *t-fails* 1))
          (host-write-string " FAIL (interp ") (host-write-hex h-i 16)
          (host-write-string ", exc ") (host-write-udec exc-i)
          (host-write-string ", max-calls ") (host-write-udec max-calls)
          (host-write-string ")")))
    (host-newline))
  nil)

(defun t-run-step (label pc pa steps)
  (declare (type string label) (type u32 pc pa steps))
  (let ((h-i 0) (h-r 0) (exc-i 0) (exc-r 0))
    (declare (type u64 h-i h-r) (type u32 exc-i exc-r))
    (t-reset pc 1)
    (when (/= pa #xFFFFFFFF) (t-load-prog pa *prog-step* +prog-step-len+))
    (dotimes (i steps)
      (when (= (isa.mips::mips-exc sys.ps2::*ee*) 0)
        (isa.mips::r5900-step sys.ps2::*ee*)))
    (setq h-i (t-hash) exc-i (isa.mips::mips-exc sys.ps2::*ee*))
    (t-reset pc 1)
    (when (/= pa #xFFFFFFFF) (t-load-prog pa *prog-step* +prog-step-len+))
    (dotimes (i steps)
      (when (= (isa.mips::mips-exc sys.ps2::*ee*) 0)
        (ps2-ee-rec-step sys.ps2::*ee*)))
    (setq h-r (t-hash) exc-r (isa.mips::mips-exc sys.ps2::*ee*))
    (host-write-string label)
    (host-write-string ": hash ") (host-write-hex h-r 16)
    (host-write-string ", exc ") (host-write-udec exc-r)
    (if (and (= h-i h-r) (= exc-i exc-r))
        (host-write-string " PASS")
        (progn
          (setq *t-fails* (+ *t-fails* 1))
          (host-write-string " FAIL (interp ") (host-write-hex h-i 16)
          (host-write-string ", exc ") (host-write-udec exc-i)
          (host-write-string ")")))
    (host-newline))
  nil)

(define-entry main "main" ()
  (t-run-block "lwc1-fpu-ram" *prog-lwc1-fpu* +prog-lwc1-fpu-len+ 1 1 0)
  (t-run-block "lwc1-stack" *prog-lwc1-sp* +prog-lwc1-sp-len+ 2 1 0)
  (t-run-block "lwc1-cu1-zero" *prog-lwc1-fpu* +prog-lwc1-fpu-len+ 1 0 0)
  (t-run-block "lwc1-misaligned" *prog-lwc1-mis* +prog-lwc1-mis-len+ 3 1 1)
  (t-run-block "swc1-misaligned" *prog-swc1-mis* +prog-swc1-mis-len+ 3 1 1)
  (t-run-step "step-kuseg" #x00900000 #x00900000 5)
  (t-run-step "step-kseg0" #x80900000 #x00900000 5)
  (t-run-step "step-kseg1" #xA0900000 #x00900000 5)
  (t-run-step "step-uc"    #x20900000 #x00900000 5)
  (t-run-step "step-rom"   #xBFC00000 #xFFFFFFFF 3)
  (t-run-step "step-spr"   #x70000000 sys.ps2::+spr-flat+ 5)
  (t-run-step "step-unaligned" #x00900001 #x00900000 1)
  (host-write-string "fails ") (host-write-udec *t-fails*) (host-newline)
  nil)
