;;;; starlet_lle_batch30.lisp - Wii LLE Batch 30: subword NAND/AES/SHA control EXEC bit 31 safety,
;;;; AES DMA read/write-protect over boot0 ROM vs HW_SRNPROT bit 5 SRAM mirror & IRQ/FIQ masking,
;;;; MMU arm-bus-read64/write64 page-boundary fault suppression, and HW_RESETS Broadway hold.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; 1. Subword writes to HW_NAND_CTRL (#x10000), HW_AES_CTRL (#x20000), HW_SHA_CTRL (#x30000)
;;    preserve sibling bits while masking bit 31 (EXEC) so no spurious DMA or IRQ triggers.
(arm-bus-write32 #x0D800038 #xFFFFFFFF)
(arm-bus-write32 #x0D80003C sys.gc::+hw-irq-aes+)
(arm-bus-write32 #x0D800040 #x00000000)
(arm-bus-write32 #x0D010000 #x40FF0000)
(arm-bus-write8  #x0D010000 #x05)
(arm-bus-write32 #x0D020000 #x40000000)
(arm-bus-write8  #x0D020000 #x01)
(arm-bus-write32 #x0D030000 #x40000000)
(arm-bus-write8  #x0D030000 #x02)
(format t "crypto-subword: n ~8,'0X a ~8,'0X s ~8,'0X f0 ~8,'0X/~D/~D~%"
        (arm-bus-read32 #x0D010000)
        (arm-bus-read32 #x0D020000)
        (arm-bus-read32 #x0D030000)
        (arm-bus-read32 #x0D800038)
        (arm-irq-line *starlet*)
        (arm-fiq-line *starlet*))

;; 2. AES DMA reads boot0 ROM while HW_BOOT0 bit 12 is clear, fires +hw-irq-aes+ on IRQ vs FIQ,
;;    ignores DMA writes to read-only boot0 ROM, and after bit 12 lockout honors HW_SRNPROT bit 5.
(starlet-boot0-write32 #x00 #x11223344)
(starlet-boot0-write32 #x04 #x55667788)
(starlet-boot0-write32 #x08 #x99AABBCC)
(starlet-boot0-write32 #x0C #xDDEEFF00)
(arm-bus-write32 #x0D020004 #xFFFF0000) ; HW_AES_SRC = boot0 ROM
(arm-bus-write32 #x0D020008 #x00010000) ; HW_AES_DST = MEM1
(arm-bus-write32 #x0D020000 #xC0000000) ; 16-byte copy + IRQ enable (no encrypt)
(let ((r0   (arm-bus-read32 #x00010000))
      (src  (arm-bus-read32 #x0D020004))
      (dst  (arm-bus-read32 #x0D020008))
      (irqf (arm-bus-read32 #x0D800038))
      (il   (arm-irq-line *starlet*))
      (ql   (arm-fiq-line *starlet*)))
  (arm-bus-write32 #x0D80003C #x00000000)
  (arm-bus-write32 #x0D800040 sys.gc::+hw-irq-aes+)
  (let ((fiq-il (arm-irq-line *starlet*))
        (fiq-ql (arm-fiq-line *starlet*)))
    (arm-bus-write32 #x0D800038 sys.gc::+hw-irq-aes+)
    (arm-bus-write32 #x0D800040 #x00000000)
    ;; DMA write to boot0 ROM while HW_BOOT0 bit 12 is clear must be ignored.
    (mem-write 32 #x00010020 #xDEADBEEF :le)
    (arm-bus-write32 #x0D020004 #x00010020)
    (arm-bus-write32 #x0D020008 #xFFFF0000)
    (arm-bus-write32 #x0D020000 #x80000000)
    (let ((b0ro (arm-bus-read32 #xFFFF0000)))
      ;; Lock out boot0 ROM (bit 12 sticky-1); DMA writes now hit low SRAM (HW_SRNPROT bit 5 = 1).
      (arm-bus-write32 #x0D80018C #x1000)
      (arm-bus-write32 #x0D020004 #x00010020)
      (arm-bus-write32 #x0D020008 #xFFFF0000)
      (arm-bus-write32 #x0D020000 #x80000000)
      (let ((lo (starlet-sram-read32 #x00000)))
        ;; Clear HW_SRNPROT bit 5; DMA writes now hit high SRAM (0D410000h).
        (arm-bus-write32 #x0D800060 #xFFFFFFDF)
        (mem-write 32 #x00010020 #xCAFEBABE :le)
        (arm-bus-write32 #x0D020004 #x00010020)
        (arm-bus-write32 #x0D020008 #xFFFF0000)
        (arm-bus-write32 #x0D020000 #x80000000)
        (arm-bus-write32 #x0D800060 #xFFFFFFFF)
        (format t "aes-boot0-dma: r0 ~8,'0X src ~8,'0X dst ~8,'0X irq ~8,'0X/~D/~D fiq ~D/~D b0ro ~8,'0X lo ~8,'0X hi ~8,'0X~%"
                r0 src dst irqf il ql fiq-il fiq-ql b0ro lo (starlet-sram-read32 #x10000))))))

;; 3. MMU 64-bit bus access page-boundary fault suppression:
;;    VA 20000000h -> PA 00200000h (4 KiB RW, domain 0), VA 20001000h unmapped (L2 type 0).
(mem-write 32 #x00100800 #x00104001 :le) ; L1[0x200] -> Coarse L2 at 00104000h (dom 0)
(mem-write 32 #x00104000 #x00200552 :le) ; L2[0x00] -> PA 00200000h, Small page, AP=01 (priv RW)
(mem-write 32 #x00104004 #x00000000 :le) ; L2[0x01] -> unmapped
(mem-write 32 #x00200FFC #x12345678 :le)
(setf (aref (arm-cp15 *starlet*) +cp15-ttbr0+) #x00100000
      (aref (arm-cp15 *starlet*) +cp15-dacr+)  #x55555555
      (aref (arm-cp15 *starlet*) +cp15-control+)
      (logior (aref (arm-cp15 *starlet*) +cp15-control+) 1))
(starlet-tlb-flush)
(let ((r64   (arm-bus-read64 #x20000FFC))
      (f1    *starlet-mmu-faults*)
      (dfsr1 (aref (arm-cp15 *starlet*) +cp15-dfsr+))
      (far1  (aref (arm-cp15 *starlet*) +cp15-far+)))
  (setf (arm-exc *starlet*) 0)
  (arm-bus-write64 #x20001000 #xAABBCCDDEEFF0011)
  (let ((f2    *starlet-mmu-faults*)
        (dfsr2 (aref (arm-cp15 *starlet*) +cp15-dfsr+))
        (far2  (aref (arm-cp15 *starlet*) +cp15-far+)))
    (setf (arm-exc *starlet*) 0
          (aref (arm-cp15 *starlet*) +cp15-control+)
          (logandc2 (aref (arm-cp15 *starlet*) +cp15-control+) 1))
    (starlet-tlb-flush)
    (format t "mmu-bus64-fault: r64 ~16,'0X f1 ~D dfsr1 ~8,'0X far1 ~8,'0X f2 ~D dfsr2 ~8,'0X far2 ~8,'0X~%"
            r64 f1 dfsr1 far1 f2 dfsr2 far2)))

;; 4. HW_RESETS (#x0D800194) active-low RSTB_CPU (bit 4) and SRSTB_CPU (bit 5) hold Broadway
;;    in reset while Starlet executes under starlet-step-dual.
(starlet-sram-write32 #x00000 #xEAFFFFFE) ; B . at FFFF0000h (low SRAM; boot0 disabled)
(setf (arm-pc *starlet*) #xFFFF0000)
(arm-bus-write32 #x0D800194 #xFFFFFFEF)   ; clear RSTB_CPU (bit 4)
(starlet-step-dual 2 1)
(let ((in1 (if (sys.gc::hw-ppc-in-reset-p) 1 0))
      (w1  *starlet-ppc-was-reset*)
      (i1  *starlet-insns*))
  (arm-bus-write32 #x0D800194 #xFFFFFFDF) ; clear SRSTB_CPU (bit 5)
  (starlet-step-dual 1 1)
  (let ((in2 (if (sys.gc::hw-ppc-in-reset-p) 1 0))
        (w2  *starlet-ppc-was-reset*)
        (i2  *starlet-insns*))
    (arm-bus-write32 #x0D800194 #xFFFFFFFF)
    (format t "hw-resets-dual: b4 ~D/~D/~D b5 ~D/~D/~D rel ~D~%"
            in1 w1 i1 in2 w2 i2
            (if (sys.gc::hw-ppc-in-reset-p) 1 0))))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
