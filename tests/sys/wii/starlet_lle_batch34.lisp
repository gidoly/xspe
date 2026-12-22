;;;; starlet_lle_batch34.lisp - Wii LLE Batch 34: Hollywood DI DISR/DICVR/DICR
;;;; subword W1C/trigger safety and level-sensitive +HW-IRQ-DI+ re-assertion on
;;;; HW_ARMIRQFLAG W1C (IRQ and FIQ routing).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; 1. DI DISR (#x0D806000) sibling subword write must preserve mask bits without W1C-clearing TCINT.
(arm-bus-write32 #x0D800038 #xFFFFFFFF)
(arm-bus-write32 #x0D80003C sys.gc::+hw-irq-di+)
(arm-bus-write32 #x0D800040 #x00000000)
(setf (aref sys.gc::*di-regs* 0) #x00000018)      ; TCINT | TCINTMASK
(sys.gc::di-update-irq)
(starlet-update-irqs)
(let ((pre-sr (arm-bus-read32 #x0D806000))
      (pre-af (arm-bus-read32 #x0D800038))
      (pre-i  (arm-irq-line *starlet*)))
  (arm-bus-write8 #x0D806001 #x00)                ; byte 1 write must NOT W1C-clear TCINT
  (let ((b1-sr (arm-bus-read32 #x0D806000))
        (b1-af (arm-bus-read32 #x0D800038))
        (b1-i  (arm-irq-line *starlet*)))
    (arm-bus-write8 #x0D806000 #x18)              ; byte 0 W1C TCINT, keep TCINTMASK
    (format t "disr-sub: pre ~8,'0X/~8,'0X/~D b1 ~8,'0X/~8,'0X/~D b0 ~8,'0X~%"
            pre-sr pre-af pre-i
            b1-sr b1-af b1-i
            (arm-bus-read32 #x0D806000))))

;; 2. DI DICVR (#x0D806004) sibling subword write must preserve CVRINTMASK without W1C-clearing CVRINT.
(setf (aref sys.gc::*di-regs* 1) #x00000007)      ; CVR | CVRINTMASK | CVRINT
(sys.gc::di-update-irq)
(let ((pre-cvr (arm-bus-read32 #x0D806004)))
  (arm-bus-write8 #x0D806005 #x00)                ; byte 1 write must NOT W1C-clear CVRINT
  (let ((b1-cvr (arm-bus-read32 #x0D806004)))
    (arm-bus-write8 #x0D806004 #x06)              ; byte 0 W1C CVRINT, keep CVRINTMASK
    (format t "dicvr-sub: pre ~8,'0X b1 ~8,'0X b0 ~8,'0X~%"
            pre-cvr b1-cvr (arm-bus-read32 #x0D806004))))

;; 3. DI DICR (#x0D80601C) sibling subword write must mask out TSTART (bit 0) without re-executing.
(setf (aref sys.gc::*di-regs* 0) #x00000000)
(setf (aref sys.gc::*di-regs* 7) #x00000007)      ; TSTART | DMA | RW
(arm-bus-write8 #x0D80601D #x00)                  ; byte 1 write must preserve DMA|RW and NOT execute
(format t "dicr-sub: after ~8,'0X disr ~8,'0X dierr ~8,'0X~%"
        (arm-bus-read32 #x0D80601C)
        (arm-bus-read32 #x0D806000)
        sys.gc::*di-error*)

;; 4. Level-sensitive +HW-IRQ-DI+ re-assertion on HW_ARMIRQFLAG W1C (DISR -> IRQ line).
(arm-bus-write32 #x0D800038 #xFFFFFFFF)
(arm-bus-write32 #x0D80003C sys.gc::+hw-irq-di+)
(arm-bus-write32 #x0D800040 #x00000000)
(setf (aref sys.gc::*di-regs* 0) #x00000018)      ; TCINT | TCINTMASK
(sys.gc::di-update-irq)
(starlet-update-irqs)
(let ((f0 (arm-bus-read32 #x0D800038))
      (i0 (arm-irq-line *starlet*)))
  (arm-bus-write32 #x0D800038 #xFFFFFFFF)         ; W1C while DISR remains asserted
  (let ((f1 (arm-bus-read32 #x0D800038))
        (i1 (arm-irq-line *starlet*)))
    (arm-bus-write32 #x0D806000 #x00000018)       ; clear TCINT
    (arm-bus-write32 #x0D800038 #xFFFFFFFF)       ; W1C after source cleared
    (format t "di-level-irq: f0 ~8,'0X/~D f1 ~8,'0X/~D f2 ~8,'0X/~D~%"
            f0 i0 f1 i1
            (arm-bus-read32 #x0D800038)
            (arm-irq-line *starlet*))))

;; 5. Level-sensitive +HW-IRQ-DI+ re-assertion on HW_ARMIRQFLAG W1C (DICVR -> FIQ line).
(arm-bus-write32 #x0D80003C #x00000000)
(arm-bus-write32 #x0D800040 sys.gc::+hw-irq-di+)
(setf (aref sys.gc::*di-regs* 1) #x00000007)      ; CVR | CVRINTMASK | CVRINT
(sys.gc::di-update-irq)
(starlet-update-irqs)
(let ((f0 (arm-bus-read32 #x0D800038))
      (q0 (arm-fiq-line *starlet*)))
  (arm-bus-write32 #x0D800038 #xFFFFFFFF)         ; W1C while DICVR remains asserted
  (let ((f1 (arm-bus-read32 #x0D800038))
        (q1 (arm-fiq-line *starlet*)))
    (arm-bus-write32 #x0D806004 #x00000006)       ; clear CVRINT
    (arm-bus-write32 #x0D800038 #xFFFFFFFF)       ; W1C after source cleared
    (format t "di-cvr-fiq: f0 ~8,'0X/~D f1 ~8,'0X/~D f2 ~8,'0X/~D~%"
            f0 q0 f1 q1
            (arm-bus-read32 #x0D800038)
            (arm-fiq-line *starlet*))))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
