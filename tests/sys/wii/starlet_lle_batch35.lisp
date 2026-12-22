;;;; starlet_lle_batch35.lisp - Wii LLE Batch 35: Hollywood EXI CSR/CR subword
;;;; W1C/trigger safety (ch 0..2) and Broadway HW_ARMIRQFLAG W1C level-sensitive
;;;; IRQ re-assertion symmetry.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; 1. EXI0 CSR (#x0D806800) sibling subword write preserves ROMDIS/masks without W1C-clearing status.
(setf (aref sys.gc::*exi-regs* 0) #x0000280F)      ; ROMDIS | EXTINT | TCINT | TCINTMASK | EXIINT | EXIINTMASK
(let ((pre (arm-bus-read32 #x0D806800)))
  (arm-bus-write8 #x0D806802 #x00)                ; byte 2 write must NOT W1C-clear EXTINT/TCINT/EXIINT
  (let ((b2 (arm-bus-read32 #x0D806800)))
    (arm-bus-write8 #x0D806800 #x0D)              ; byte 0 W1C TCINT, keep TCINTMASK|EXIINTMASK
    (format t "exi0-csr: pre ~8,'0X b2 ~8,'0X b0 ~8,'0X~%"
            pre b2 (arm-bus-read32 #x0D806800))))

;; 2. EXI1 CSR (#x0D806814) sibling subword write preserves EXTINTMASK/masks without W1C-clearing status.
(setf (aref sys.gc::*exi-regs* 5) #x00000C0F)      ; EXTINT | EXTINTMASK | TCINT | TCINTMASK | EXIINT | EXIINTMASK
(let ((pre (arm-bus-read32 #x0D806814)))
  (arm-bus-write8 #x0D806816 #x00)                ; byte 2 write must NOT W1C-clear EXTINT/TCINT/EXIINT
  (format t "exi1-csr: pre ~8,'0X b2 ~8,'0X~%"
          pre (arm-bus-read32 #x0D806814)))

;; 3. EXI2 CSR (#x0D806828) sibling subword write preserves masks without W1C-clearing status.
(setf (aref sys.gc::*exi-regs* 10) #x0000000F)     ; TCINT | TCINTMASK | EXIINT | EXIINTMASK
(let ((pre (arm-bus-read32 #x0D806828)))
  (arm-bus-write8 #x0D80682A #x00)                ; byte 2 write must NOT W1C-clear TCINT/EXIINT
  (format t "exi2-csr: pre ~8,'0X b2 ~8,'0X~%"
          pre (arm-bus-read32 #x0D806828)))

;; 4. EXI0 CR (#x0D80680C) sibling subword write masks out TSTART (bit 0) without re-executing.
(setf (aref sys.gc::*exi-regs* 0) #x00000000)
(setf (aref sys.gc::*exi-regs* 3) #x00000037)      ; TLEN=3 | RW=1 | DMA=1 | TSTART=1
(arm-bus-write8 #x0D80680D #x00)                  ; byte 1 write must preserve DMA|RW|TLEN and NOT execute
(format t "exi0-cr: after ~8,'0X csr ~8,'0X~%"
        (arm-bus-read32 #x0D80680C)
        (arm-bus-read32 #x0D806800))

;; 5. Broadway HW_ARMIRQFLAG (#x0D000038) W1C re-asserts level-sensitive DI IRQ via shared helper.
(arm-bus-write32 #x0D800038 #xFFFFFFFF)
(arm-bus-write32 #x0D80003C sys.gc::+hw-irq-di+)
(arm-bus-write32 #x0D800040 #x00000000)
(setf (aref sys.gc::*di-regs* 0) #x00000018)      ; TCINT | TCINTMASK
(sys.gc::di-update-irq)
(starlet-update-irqs)
(let ((f0 (arm-bus-read32 #x0D800038))
      (i0 (arm-irq-line *starlet*)))
  (sys.gc::hw-write32 #x038 #xFFFFFFFF)            ; Broadway W1C while DISR remains asserted
  (starlet-update-irqs)
  (let ((f1 (arm-bus-read32 #x0D800038))
        (i1 (arm-irq-line *starlet*)))
    (arm-bus-write32 #x0D806000 #x00000018)       ; clear TCINT
    (sys.gc::hw-write32 #x038 #xFFFFFFFF)          ; Broadway W1C after source cleared
    (starlet-update-irqs)
    (format t "arm-flag-ppc-w1c: f0 ~8,'0X/~D f1 ~8,'0X/~D f2 ~8,'0X/~D~%"
            f0 i0 f1 i1
            (arm-bus-read32 #x0D800038)
            (arm-irq-line *starlet*))))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
