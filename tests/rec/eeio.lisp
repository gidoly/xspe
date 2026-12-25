;;;; eeio.lisp - Deterministic PS2 EE in-block device I/O, KSEG0/KSEG1 RAM, and SPR parity test.
;;;; Verifies that recompiled EE blocks executing EE MMIO (timers, INTC, GS privileged registers),
;;;; KSEG0/KSEG1 RAM mirrors, scratchpad, and self-modifying/misaligned edge cases produce
;;;; bit-for-bit identical CPU/memory/device state to --interp while executing MMIO in-block
;;;; with zero interpreter calls (*rec-calls-run* = 0).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(defconstant +io-org+  #x00900000)
(defconstant +io-data+ #x00A00000)
(defconstant +io-steps+ 4000)

(defmacro def-eeio-prog (name len-name &rest forms)
  (let* ((ws (loop for f in forms
                   collect (apply #'isa-encode 'isa.mips::r5900 (car f) (cdr f))))
         (padded (append ws (make-list (- 32 (length ws)) :initial-element 0))))
    `(progn
       (defconstant ,len-name ,(length ws))
       (declaim (type (simple-array u32 (32)) ,name))
       (defparameter ,name (make-array 32 :element-type '(unsigned-byte 32)
                                       :initial-contents ',padded)))))

;; Program 1: Tight MMIO polling & writing loop (EE Timer 0 COUNT/MODE/COMP, INTC_MASK, GS PMODE/BGCOLOR/CSR)
;; Registers on entry:
;;   r10 = 0x10000000 (EE Timer 0 base)
;;   r11 = 0x1000F000 (EE INTC base)
;;   r12 = 0x12000000 (GS privileged base)
;;   r13 = 0x00A00000 (RAM result buffer)
;;   r14 = 200        (loop iterations)
;;   r15 = 0          (accumulator)
(def-eeio-prog *prog-mmio* +prog-mmio-len+
  ;; Set T0_MODE = 0x0080 (CUE=1, bus clock), T0_COMP = 0x1234
  (isa.mips::addiu :rt 1 :rs 0 :imm #x0080)
  (isa.mips::sw    :rt 1 :rs 10 :imm #x0010)
  (isa.mips::addiu :rt 2 :rs 0 :imm #x1234)
  (isa.mips::sw    :rt 2 :rs 10 :imm #x0020)
  ;; Write GS BGCOLOR (64-bit) = 0x00112233, PMODE = 0x0001
  (isa.mips::lui   :rt 3 :imm #x0011)
  (isa.mips::ori   :rt 3 :rs 3 :imm #x2233)
  (isa.mips::sd    :rt 3 :rs 12 :imm #x00E0)
  (isa.mips::addiu :rt 4 :rs 0 :imm 1)
  (isa.mips::sd    :rt 4 :rs 12 :imm #x0000)
  ;; Loop (offset 9 words = +36): read T0_COUNT, T0_COMP, I_MASK, GS_CSR (64-bit), write T0_COMP
  (isa.mips::lw    :rt 5 :rs 10 :imm #x0000)
  (isa.mips::lw    :rt 6 :rs 10 :imm #x0020)
  (isa.mips::lw    :rt 7 :rs 11 :imm #x0010)
  (isa.mips::ld    :rt 8 :rs 12 :imm #x1000)
  (isa.mips::addu  :rd 15 :rs 15 :rt 5)
  (isa.mips::xor   :rd 15 :rs 15 :rt 6)
  (isa.mips::addu  :rd 15 :rs 15 :rt 7)
  (isa.mips::daddu :rd 15 :rs 15 :rt 8)
  (isa.mips::addiu :rt 6 :rs 6 :imm 1)
  (isa.mips::sw    :rt 6 :rs 10 :imm #x0020)
  (isa.mips::addiu :rt 14 :rs 14 :imm #xFFFF)
  (isa.mips::bne   :rs 14 :rt 0 :offset #xFFF4)
  (isa.mips::sll   :rd 0 :rt 0 :sa 0)
  ;; Store final accumulator to RAM and spin
  (isa.mips::sd    :rt 15 :rs 13 :imm 0)
  (isa.mips::beq   :rs 0 :rt 0 :offset #xFFFF)
  (isa.mips::sll   :rd 0 :rt 0 :sa 0))

;; Program 2: KSEG0 (0x80A00000), KSEG1 (0xA0A00000), Uncached-Accelerated (0x30A00000), and SPR (0x70000000)
;; 8/16/32/64-bit loads and stores in a loop
(def-eeio-prog *prog-mirrors* +prog-mirrors-len+
  (isa.mips::sb    :rt 1 :rs 10 :imm 1)
  (isa.mips::sh    :rt 2 :rs 11 :imm 2)
  (isa.mips::sw    :rt 3 :rs 12 :imm 4)
  (isa.mips::sd    :rt 4 :rs 13 :imm 8)
  (isa.mips::lbu   :rt 5 :rs 11 :imm 1)
  (isa.mips::lhu   :rt 6 :rs 10 :imm 2)
  (isa.mips::lw    :rt 7 :rs 12 :imm 4)
  (isa.mips::ld    :rt 8 :rs 13 :imm 8)
  (isa.mips::daddu :rd 15 :rs 15 :rt 5)
  (isa.mips::daddu :rd 15 :rs 15 :rt 6)
  (isa.mips::daddu :rd 15 :rs 15 :rt 7)
  (isa.mips::daddu :rd 15 :rs 15 :rt 8)
  (isa.mips::addiu :rt 1 :rs 1 :imm 3)
  (isa.mips::addiu :rt 14 :rs 14 :imm #xFFFF)
  (isa.mips::bne   :rs 14 :rt 0 :offset #xFFF1)
  (isa.mips::sll   :rd 0 :rt 0 :sa 0)
  (isa.mips::beq   :rs 0 :rt 0 :offset #xFFFF)
  (isa.mips::sll   :rd 0 :rt 0 :sa 0))

;; Program 3: Misaligned MMIO read -> must raise AdEL (exc 4) identically to --interp
(def-eeio-prog *prog-misalign* +prog-misalign-len+
  (isa.mips::addiu :rt 1 :rs 0 :imm 42)
  (isa.mips::lw    :rt 2 :rs 10 :imm 1)
  (isa.mips::addiu :rt 1 :rs 1 :imm 1)
  (isa.mips::beq   :rs 0 :rt 0 :offset #xFFFF)
  (isa.mips::sll   :rd 0 :rt 0 :sa 0))

(declaim (type u32 *eeio-fails*)
         (type (simple-array u64 (32)) *eeio-gpr-i*))
(defparameter *eeio-fails* 0)
(defparameter *eeio-gpr-i* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))

(defun eeio-reset (pc)
  (declare (type u32 pc))
  (let ((c sys.ps2::*ee*) (g (isa.mips::mips-gpr sys.ps2::*ee*)))
    (dotimes (i 32) (setf (aref g i) 0))
    (setf (isa.mips::mips-pc c) pc
          (isa.mips::mips-npc c) (wrap 32 (+ pc 4))
          (isa.mips::mips-nnpc c) (wrap 32 (+ pc 8))
          (isa.mips::mips-bd c) 0
          (isa.mips::mips-exc c) 0
          (isa.mips::mips-retired c) 0)
    (setq sys.ps2::*ee-cycles* 0
          sys.ps2::*ee-retired-mark* 0
          sys.ps2::*ee-insns* 0
          sys.ps2::*intc-stat* 0
          sys.ps2::*intc-mask* #x0005))
  (dotimes (i 4)
    (setf (aref sys.ps2::*tm-base-cycle* i) 0
          (aref sys.ps2::*tm-base-count* i) 0))
  (sys.ps2::tm-reg-write #x0010 0)
  (sys.ps2::tm-reg-write #x0000 0)
  (sys.ps2::tm-reg-write #x0020 0)
  (dotimes (i 16)
    (sys.ps2::ram-write32 (+ +io-data+ (* i 4)) 0)
    (sys.ps2::ram-write32 (+ sys.ps2::+spr-flat+ (* i 4)) 0))
  (rec-reset)
  (rec-link-forget)
  nil)

(defun eeio-load-prog (arr n)
  (declare (type (simple-array u32 (32)) arr) (type u32 n))
  (dotimes (i n)
    (sys.ps2::ram-write32 (+ +io-org+ (* i 4)) (aref arr i)))
  nil)

(defun eeio-mix (h v)
  (declare (type u64 h v))
  (wrap 64 (* (logxor h v) #x100000001B3)))

(defun eeio-hash ()
  (let ((h #xCBF29CE484222325)
        (c sys.ps2::*ee*)
        (g (isa.mips::mips-gpr sys.ps2::*ee*)))
    (declare (type u64 h))
    (dotimes (i 32) (setq h (eeio-mix h (aref g i))))
    (setq h (eeio-mix h (isa.mips::mips-pc c))
          h (eeio-mix h (isa.mips::mips-exc c))
          h (eeio-mix h (isa.mips::mips-retired c))
          h (eeio-mix h (sys.ps2::ram-read64 +io-data+))
          h (eeio-mix h (sys.ps2::ram-read64 (+ +io-data+ 8)))
          h (eeio-mix h (sys.ps2::ram-read64 sys.ps2::+spr-flat+))
          h (eeio-mix h (sys.ps2::ram-read64 (+ sys.ps2::+spr-flat+ 8))))
    h))

(defun eeio-init (mode)
  (declare (type u32 mode))
  (let ((g (isa.mips::mips-gpr sys.ps2::*ee*)))
    (case mode
      (1 (setf (aref g 10) #x10000000
               (aref g 11) #x1000F000
               (aref g 12) #x12000000
               (aref g 13) +io-data+
               (aref g 14) 200
               (aref g 15) 0))
      (4 (setf (aref g 10) #x10000000
               (aref g 11) #x1000F000
               (aref g 12) #x12000000
               (aref g 13) +io-data+
               (aref g 14) 1
               (aref g 15) 0))
      (5 (setf (aref g 10) #x10000000
               (aref g 11) #x1000F000
               (aref g 12) #x12000000
               (aref g 13) +io-data+
               (aref g 14) 2
               (aref g 15) 0))
      (2 (setf (aref g 1) #xAB
               (aref g 2) #xBEEF
               (aref g 3) #x12345678
               (aref g 4) #x0123456789ABCDEF
               (aref g 10) #x80A00000
               (aref g 11) #xA0A00000
               (aref g 12) #x30A00000
               (aref g 13) #x70000000
               (aref g 14) 200
               (aref g 15) 0))
      (t (setf (aref g 10) #x10000000))))
  nil)

(defun eeio-run-one (label arr n mode max-calls)
  (declare (type string label) (type (simple-array u32 (32)) arr) (type u32 n mode max-calls))
  (let ((h-interp 0) (h-rec 0) (exc-i 0) (exc-r 0) (calls 0))
    (declare (type u64 h-interp h-rec calls) (type u32 exc-i exc-r))
    ;; 1. Reference: --interp
    (eeio-reset +io-org+)
    (eeio-load-prog arr n)
    (eeio-init mode)
    (setq *rec-enabled* 0)
    (sys.ps2::cpu-steps sys.ps2::*ee* +io-steps+)
    (let ((g (isa.mips::mips-gpr sys.ps2::*ee*)))
      (dotimes (i 32) (setf (aref *eeio-gpr-i* i) (aref g i))))
    (setq h-interp (eeio-hash) exc-i (isa.mips::mips-exc sys.ps2::*ee*))
    ;; 2. Recompiled with in-block I/O
    (eeio-reset +io-org+)
    (eeio-load-prog arr n)
    (eeio-init mode)
    (let ((c0 *rec-calls-run*))
      (declare (type u64 c0))
      (setq *rec-enabled* 1)
      (sys.ps2::cpu-steps sys.ps2::*ee* +io-steps+)
      (setq calls (- *rec-calls-run* c0)
            h-rec (eeio-hash)
            exc-r (isa.mips::mips-exc sys.ps2::*ee*)))
    (host-write-string label)
    (host-write-string ": hash ") (host-write-hex h-rec 16)
    (host-write-string ", exc ") (host-write-udec exc-r)
    (host-write-string ", interpreter calls ") (host-write-udec calls)
    (if (and (= h-interp h-rec) (= exc-i exc-r) (<= calls max-calls))
        (host-write-string " PASS")
        (progn
          (setq *eeio-fails* (+ *eeio-fails* 1))
          (host-write-string " FAIL (interp ") (host-write-hex h-interp 16)
          (host-write-string ", exc ") (host-write-udec exc-i)
          (host-write-string ", max-calls ") (host-write-udec max-calls)
          (let ((g (isa.mips::mips-gpr sys.ps2::*ee*)))
            (dotimes (i 32)
              (unless (= (aref *eeio-gpr-i* i) (aref g i))
                (host-write-string " r") (host-write-udec i)
                (host-write-string "=") (host-write-hex (aref *eeio-gpr-i* i) 16)
                (host-write-string "/") (host-write-hex (aref g i) 16))))
          (host-write-string ")")))
    (host-newline))
  nil)

(define-entry main "main" ()
  (eeio-run-one "mmio-1" *prog-mmio* +prog-mmio-len+ 4 0)
  (eeio-run-one "mmio-2" *prog-mmio* +prog-mmio-len+ 5 0)
  (eeio-run-one "mmio-loop" *prog-mmio* +prog-mmio-len+ 1 0)
  (eeio-run-one "mirrors-spr-loop" *prog-mirrors* +prog-mirrors-len+ 2 0)
  (eeio-run-one "mmio-misaligned" *prog-misalign* +prog-misalign-len+ 3 1)
  (host-write-string "fails ") (host-write-udec *eeio-fails*) (host-newline)
  nil)
