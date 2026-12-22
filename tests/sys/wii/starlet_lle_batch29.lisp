;;;; starlet_lle_batch29.lisp - Wii LLE Batch 29: HW_OTP_CMD (#x1EC) subword latch safety,
;;;; MMU page-table walk through boot0 ROM vs HW_SRNPROT bit 5 SRAM mirror, HW_BOOT0 subword
;;;; sticky-1 lockout, and subword HW_ARMIRQMASK / HW_ARMFIQMASK preservation.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; 1. Subword writes to HW_OTP_CMD (#x0D8001EC) do not spuriously re-latch bit 31.
(starlet-set-otp-word 9  #x11223344)
(starlet-set-otp-word 10 #xA1B2C3D4)
(arm-bus-write32 #x0D8001EC #x8000000A) ; latch slot 10
(let ((d0 (arm-bus-read32 #x0D8001F0)))
  (arm-bus-write8 #x0D8001EC #x09)     ; byte 0 write must mask bit 31 and NOT latch slot 9
  (let ((c1 (arm-bus-read32 #x0D8001EC))
        (d1 (arm-bus-read32 #x0D8001F0)))
    (arm-bus-write8 #x0D8001EF #x80)   ; byte 3 write sets bit 31 and latches slot 9
    (let ((c2 (arm-bus-read32 #x0D8001EC))
          (d2 (arm-bus-read32 #x0D8001F0)))
      (arm-bus-write16 #x0D8001EE #x0000) ; upper halfword write clears bit 31 without re-latch
      (format t "otp-subword: d0 ~8,'0X c1 ~8,'0X d1 ~8,'0X c2 ~8,'0X d2 ~8,'0X c3 ~8,'0X d3 ~8,'0X~%"
              d0 c1 d1 c2 d2
              (arm-bus-read32 #x0D8001EC)
              (arm-bus-read32 #x0D8001F0)))))

;; 2. MMU PTW honors HW_BOOT0 bit 12 for FFFF0000h-FFFF0FFFh vs HW_SRNPROT bit 5 for FFFF1000h+.
(starlet-boot0-write32 #x00100 #x12345678)
(starlet-boot0-write32 #x00800 #x00200C02) ; L1[0x200] section: VA 20000000h -> PA 00200000h (dom 0)
(starlet-sram-write32  #x00100 #xAAAAAAAA)
(starlet-sram-write32  #x01000 #xBBBBBBBB)
(starlet-sram-write32  #x11000 #xCCCCCCCC)
(mem-write 32 #x00200000 #xCAFEBABE :le)

(let ((b-lo (starlet-mmu-ptw-read32 #xFFFF0100 *starlet-sram*))
      (s-lo (starlet-mmu-ptw-read32 #xFFFF1000 *starlet-sram*)))
  ;; Translate & read VA 20000000h using L1 table living in boot0 ROM at FFFF0000h.
  (setf (aref (arm-cp15 *starlet*) +cp15-ttbr0+) #xFFFF0000
        (aref (arm-cp15 *starlet*) +cp15-dacr+)  #xFFFFFFFF
        (aref (arm-cp15 *starlet*) +cp15-control+)
        (logior (aref (arm-cp15 *starlet*) +cp15-control+) 1))
  (starlet-tlb-flush)
  (let ((via-boot0 (arm-bus-read32 #x20000000)))
    (setf (aref (arm-cp15 *starlet*) +cp15-control+)
          (logandc2 (aref (arm-cp15 *starlet*) +cp15-control+) 1))
    (starlet-tlb-flush)
    ;; Switch HW_SRNPROT bit 5 off: FFFF0100h stays boot0 ROM, FFFF1000h switches to high SRAM.
    (arm-bus-write32 #x0D800060 #xFFFFFFDF)
    (let ((b-hi (starlet-mmu-ptw-read32 #xFFFF0100 *starlet-sram*))
          (s-hi (starlet-mmu-ptw-read32 #xFFFF1000 *starlet-sram*)))
      ;; Disable boot0 ROM (HW_BOOT0 bit 12 sticky-1) and restore HW_SRNPROT bit 5.
      (arm-bus-write32 #x0D80018C #x1000)
      (arm-bus-write8  #x0D80018D #x00)
      (arm-bus-write32 #x0D800060 #xFFFFFFFF)
      (format t "boot0-ptw: blo ~8,'0X slo ~8,'0X mmu ~8,'0X bhi ~8,'0X shi ~8,'0X sram ~8,'0X b0 ~8,'0X f ~D~%"
              b-lo s-lo via-boot0 b-hi s-hi
              (starlet-mmu-ptw-read32 #xFFFF0100 *starlet-sram*)
              (arm-bus-read32 #x0D80018C)
              *starlet-mmu-faults*))))

;; 3. Subword writes to HW_ARMIRQMASK (#x03C) and HW_ARMFIQMASK (#x040) preserve upper bytes.
(arm-bus-write32 #x0D800038 #xFFFFFFFF)
(arm-bus-write32 #x0D80003C #x12340000)
(arm-bus-write32 #x0D800040 #x56780000)
(arm-bus-write8  #x0D80003C #x02)        ; enable NAND IRQ bit without clobbering 12340000h
(arm-bus-write8  #x0D800040 #x08)        ; enable SHA FIQ bit without clobbering 56780000h
(arm-bus-write32 #x0D010000 #xC0FF0000)  ; NAND Reset + exec + IRQ enable
(let ((f1 (arm-bus-read32 #x0D800038))
      (i1 (arm-irq-line *starlet*))
      (q1 (arm-fiq-line *starlet*)))
  (arm-bus-write32 #x0D030000 #xC0000000) ; SHA 1-block exec + IRQ enable
  (let ((f2 (arm-bus-read32 #x0D800038))
        (i2 (arm-irq-line *starlet*))
        (q2 (arm-fiq-line *starlet*)))
    (arm-bus-write8 #x0D80003C #x00)
    (arm-bus-write8 #x0D800040 #x00)
    (format t "irq-mask-subword: f1 ~8,'0X/~D/~D f2 ~8,'0X/~D/~D m ~8,'0X fm ~8,'0X lines ~D/~D~%"
            f1 i1 q1 f2 i2 q2
            (arm-bus-read32 #x0D80003C)
            (arm-bus-read32 #x0D800040)
            (arm-irq-line *starlet*)
            (arm-fiq-line *starlet*))))
(arm-bus-write32 #x0D800038 #xFFFFFFFF)

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
