;;;; starlet_lle_batch25.lisp - Wii LLE Batch 25: Starlet ARM926EJ-S CP15 c13 FCSE PID MVA
;;;; translation, SWI/UNDEF/FIQ exception vector return with banked SPSR/LR, and SCTLR.V=0 low vectors.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; Disable boot0 ROM so FFFF0000h exposes Starlet SRAM offset 0.
(sys.gc::hw-write32 #x18C #x1000)

;; ARMv5TEJ L1 page table at 00004000h (16 KiB, domain 0 manager):
;;   L1[0x000]: MVA 00000000h -> PA 00000000h (PID 0, 1 MiB section)
;;   L1[0x020]: MVA 02000000h -> PA 00100000h (PID 1, 1 MiB section)
;;   L1[0x040]: MVA 04000000h -> PA 00200000h (PID 2, 1 MiB section)
;;   L1[0x060]: fault (0)                     (PID 3 -> Section Translation Fault)
;;   L1[0x200]: MVA 20000000h -> PA 00300000h (>= 32 MiB, bypasses FCSE)
;;   L1[0xFFF]: MVA FFF00000h -> PA FFF00000h (high vectors / Starlet SRAM)
(mem-write 32 #x00004000 #x00000C02 :le)
(mem-write 32 #x00004080 #x00100C02 :le)
(mem-write 32 #x00004100 #x00200C02 :le)
(mem-write 32 #x00004180 #x00000000 :le)
(mem-write 32 #x00004800 #x00300C02 :le)
(mem-write 32 #x00007FFC #xFFF00C02 :le)

;; Pre-seed physical MEM1 backing words for FCSE PID 0/1/2 and >= 32 MiB bypass check.
(mem-write 32 #x00001000 #xAAAA0000 :le)
(mem-write 32 #x00101000 #xBBBB1111 :le)
(mem-write 32 #x00201000 #xCCCC2222 :le)
(mem-write 32 #x00301000 #xDDDD3333 :le)

;; Low SVC vector at MEM1 00000008h for SCTLR.V=0 test.
(mem-write 32 #x00000008 #xEAFFFFFE :le) ; B .

;; High vector table at FFFF0000h (Starlet SRAM offset 0):
(starlet-sram-write32 #x00 #xEA000006) ; Reset -> B 0x20
(starlet-sram-write32 #x04 #xEA000015) ; UNDEF -> B 0x60
(starlet-sram-write32 #x08 #xEA000018) ; SVC   -> B 0x70
(starlet-sram-write32 #x0C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x10 #xEAFFFFFE) ; DABT  -> B .
(starlet-sram-write32 #x14 #xEAFFFFFE)
(starlet-sram-write32 #x18 #xEAFFFFFE) ; IRQ   -> B .
(starlet-sram-write32 #x1C #xEA00001B) ; FIQ   -> B 0x90

;; Startup at FFFF0020h (8 steps from reset to FFFF003Ch):
(starlet-sram-write32 #x20 #xE59F0058) ; LDR R0, [PC, #0x58] -> 00004000h (TTBR0)
(starlet-sram-write32 #x24 #xEE020F10) ; MCR p15, 0, R0, c2, c0, 0 (TTBR0)
(starlet-sram-write32 #x28 #xE3A00003) ; MOV R0, #3 (dom0 = manager)
(starlet-sram-write32 #x2C #xEE030F10) ; MCR p15, 0, R0, c3, c0, 0 (DACR)
(starlet-sram-write32 #x30 #xEE110F10) ; MRC p15, 0, R0, c1, c0, 0 (SCTLR)
(starlet-sram-write32 #x34 #xE3800001) ; ORR R0, R0, #1 (SCTLR.M = 1)
(starlet-sram-write32 #x38 #xEE010F10) ; MCR p15, 0, R0, c1, c0, 0 (enable MMU)
(starlet-sram-write32 #x3C #xEE0D0F10) ; MCR p15, 0, R0, c13, c0, 0 (FCSE PID write)
(starlet-sram-write32 #x40 #xEE1D1F10) ; MRC p15, 0, R1, c13, c0, 0 (FCSE PID read)

;; SWI / UNDEF probe site at FFFF0048h:
(starlet-sram-write32 #x48 #xEF000000) ; SWI #0
(starlet-sram-write32 #x4C #xE7F000F0) ; UNDEF (permanently undefined ARM encoding)
(starlet-sram-write32 #x50 #xE1A00000) ; NOP

;; UNDEF handler at FFFF0060h:
(starlet-sram-write32 #x60 #xE14F9000) ; MRS R9, SPSR
(starlet-sram-write32 #x64 #xE3A08011) ; MOV R8, #0x11
(starlet-sram-write32 #x68 #xE1B0F00E) ; MOVS PC, LR

;; SVC/SWI handler at FFFF0070h:
(starlet-sram-write32 #x70 #xE14FA000) ; MRS R10, SPSR
(starlet-sram-write32 #x74 #xE3A0B022) ; MOV R11, #0x22
(starlet-sram-write32 #x78 #xE1B0F00E) ; MOVS PC, LR

;; Literal pool at FFFF0080h:
(starlet-sram-write32 #x80 #x00004000) ; TTBR0

;; FIQ handler at FFFF0090h (uses unbanked R5/R6 so caller can inspect after return):
(starlet-sram-write32 #x90 #xE14F5000) ; MRS R5, SPSR
(starlet-sram-write32 #x94 #xE3A06033) ; MOV R6, #0x33
(starlet-sram-write32 #x98 #xE25EF004) ; SUBS PC, LR, #4

;; FIQ probe site at FFFF00A0h:
(starlet-sram-write32 #xA0 #xE1A00000) ; NOP

;; SCTLR.V=0 low-vector switch + SWI probe at FFFF00B0h:
(starlet-sram-write32 #xB0 #xEE110F10) ; MRC p15, 0, R0, c1, c0, 0 (SCTLR)
(starlet-sram-write32 #xB4 #xE3C00A02) ; BIC R0, R0, #0x2000 (SCTLR.V = 0)
(starlet-sram-write32 #xB8 #xEE010F10) ; MCR p15, 0, R0, c1, c0, 0 (apply low vectors)
(starlet-sram-write32 #xBC #xEF000000) ; SWI #0 -> must enter 00000008h

(starlet-step 8)

;; 1. CP15 c13,c0,0 FCSE PID: same VA 00001000h maps PID 0/1/2 without TLB flush; >= 32 MiB bypasses FCSE.
(let ((p0 (arm-bus-read32 #x00001000)))
  (setf (arm-pc *starlet*) #xFFFF003C
        (aref (arm-r *starlet*) 0) #x02000000)
  (starlet-step 2)
  (let ((pid-rd (aref (arm-r *starlet*) 1))
        (p1 (arm-bus-read32 #x00001000)))
    (setf (arm-pc *starlet*) #xFFFF003C
          (aref (arm-r *starlet*) 0) #x04000000)
    (starlet-step 1)
    (let ((p2 (arm-bus-read32 #x00001000))
          (hi (arm-bus-read32 #x20001000)))
      (setf (arm-pc *starlet*) #xFFFF003C
            (aref (arm-r *starlet*) 0) #x00000000)
      (starlet-step 1)
      (let ((p0b (arm-bus-read32 #x00001000)))
        (format t "fcse: p0 ~8,'0X p1 ~8,'0X p2 ~8,'0X hi ~8,'0X p0b ~8,'0X pid ~8,'0X~%"
                p0 p1 p2 hi p0b pid-rd)))))

;; 2. FCSE PID 3 maps VA 00001000h -> MVA 06001000h (unmapped L1[0x060]): DFSR=05h, FAR=MVA.
(setf (arm-pc *starlet*) #xFFFF003C
      (aref (arm-r *starlet*) 0) #x06000000)
(starlet-step 1)
(arm-bus-read32 #x00001000)
(format t "fcse-fault: exc ~D dfsr ~8,'0X far ~8,'0X faults ~D~%"
        (arm-exc *starlet*)
        (aref (arm-cp15 *starlet*) +cp15-dfsr+)
        (aref (arm-cp15 *starlet*) +cp15-far+)
        *starlet-mmu-faults*)
(setf (arm-exc *starlet*) 0
      (aref (arm-cp15 *starlet*) +cp15-fcse+) 0)

;; 3. High-vector SWI and UNDEF entry + banked SPSR/LR restoration to User mode (CPSR=0xD0).
(setf (arm-cpsr *starlet*) #xD0
      (arm-pc *starlet*) #xFFFF0048)
(starlet-step 5)
(format t "hi-swi: pc ~8,'0X cpsr ~8,'0X spsr ~8,'0X tag ~2,'0X~%"
        (arm-pc *starlet*) (arm-cpsr *starlet*)
        (aref (arm-r *starlet*) 10) (aref (arm-r *starlet*) 11))

(starlet-step 5)
(format t "hi-undef: pc ~8,'0X cpsr ~8,'0X spsr ~8,'0X tag ~2,'0X~%"
        (arm-pc *starlet*) (arm-cpsr *starlet*)
        (aref (arm-r *starlet*) 9) (aref (arm-r *starlet*) 8))

;; 4. High-vector FIQ entry via HW_ARMFIQMASK (#x040) + SUBS PC, LR, #4 return.
(setq sys.gc::*hw-arm-irq-flag* 1)
(sys.gc::hw-write32 #x040 1)
(setf (arm-cpsr *starlet*) #x13
      (arm-pc *starlet*) #xFFFF00A0)
(starlet-step 5)
(format t "hi-fiq: pc ~8,'0X cpsr ~8,'0X spsr ~8,'0X tag ~2,'0X~%"
        (arm-pc *starlet*) (arm-cpsr *starlet*)
        (aref (arm-r *starlet*) 5) (aref (arm-r *starlet*) 6))
(sys.gc::hw-write32 #x038 1)
(sys.gc::hw-write32 #x040 0)

;; 5. Real MCR SCTLR clearing V (bit 13) switches vector base to 00000000h; SWI enters 00000008h.
(setf (arm-cpsr *starlet*) #xD3
      (arm-pc *starlet*) #xFFFF00B0)
(starlet-step 4)
(format t "low-vec: vbase ~8,'0X pc ~8,'0X lr ~8,'0X mode ~2,'0X~%"
        (arm-vbase *starlet*)
        (arm-pc *starlet*)
        (aref (arm-r *starlet*) 14)
        (logand (arm-cpsr *starlet*) #x1F))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
