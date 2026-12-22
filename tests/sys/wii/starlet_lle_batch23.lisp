;;;; starlet_lle_batch23.lisp - Wii LLE Batch 23: Starlet ARM926EJ-S MMU client AP/S/R permissions,
;;;; subpage AP isolation, Data Abort (FFFF0010h) and Prefetch Abort (FFFF000Ch) vectors.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; Disable boot0 ROM so FFFF0000h exposes Starlet SRAM offset 0.
(sys.gc::hw-write32 #x18C #x1000)

;; ARMv5TEJ 2-level page tables in MEM1:
;;   L1 table: 00004000h (16 KiB)
;;   L2 table: 00008000h (1 KiB, coarse table for VA 30000000h..300FFFFFh)
(mem-write 32 #x00007FFC #xFFF00C02 :le) ; L1[0xFFF]: VA FFF00000h -> PA FFF00000h (section, dom 0 manager)
(mem-write 32 #x00004800 #x00100422 :le) ; L1[0x200]: VA 20000000h -> PA 00100000h (section, dom 1 client, AP=1)
(mem-write 32 #x00004840 #x00100022 :le) ; L1[0x210]: VA 21000000h -> PA 00100000h (section, dom 1 client, AP=0)
(mem-write 32 #x00004C00 #x00008021 :le) ; L1[0x300]: VA 30000000h -> Coarse L2 00008000h (dom 1 client)

;; L2[0]: 4 KiB small page VA 30000000h -> PA 00200000h (uniform AP=2: priv RW, user RO)
(mem-write 32 #x00008000 #x00200AA2 :le)
;; L2[1]: 4 KiB small page VA 30001000h -> PA 00201000h (uniform AP=0: S=1,R=0 -> priv RO, user none)
(mem-write 32 #x00008004 #x00201002 :le)
;; L2[2]: 4 KiB small page VA 30002000h -> PA 00202000h (non-uniform: sub0=AP3, sub1=AP0, sub2=AP3, sub3=AP3)
(mem-write 32 #x00008008 #x00202F32 :le)

;; Pre-seed physical MEM1 backing words for read-only / subpage tests.
(mem-write 32 #x00201020 #x2468ACE0 :le)
(mem-write 32 #x00202400 #x5A5AA5A5 :le)

;; Vector table at FFFF0000h (Starlet SRAM offset 0):
(starlet-sram-write32 #x00 #xEA000006) ; Reset -> B 0x20
(starlet-sram-write32 #x04 #xEAFFFFFE) ; UNDEF -> B .
(starlet-sram-write32 #x08 #xEAFFFFFE) ; SVC   -> B .
(starlet-sram-write32 #x0C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x10 #xEAFFFFFE) ; DABT  -> B .
(starlet-sram-write32 #x14 #xEAFFFFFE)
(starlet-sram-write32 #x18 #xEAFFFFFE) ; IRQ   -> B .
(starlet-sram-write32 #x1C #xEAFFFFFE) ; FIQ   -> B .

;; Main Starlet program at FFFF0020h:
;; Phase 1 (13 steps total from reset): enable MMU + SCTLR.S=1, DACR=7 (dom0 manager, dom1 client),
;; write/read client AP=1 section VA 20000100h in privileged SVC mode.
(starlet-sram-write32 #x20 #xE59F0058) ; LDR R0, [PC, #0x58] -> 00004000h (TTBR0)
(starlet-sram-write32 #x24 #xEE020F10) ; MCR p15, 0, R0, c2, c0, 0 (TTBR0)
(starlet-sram-write32 #x28 #xE3A00007) ; MOV R0, #7 (dom0 manager, dom1 client)
(starlet-sram-write32 #x2C #xEE030F10) ; MCR p15, 0, R0, c3, c0, 0 (DACR)
(starlet-sram-write32 #x30 #xEE110F10) ; MRC p15, 0, R0, c1, c0, 0 (SCTLR)
(starlet-sram-write32 #x34 #xE3800001) ; ORR R0, R0, #1 (SCTLR.M = 1)
(starlet-sram-write32 #x38 #xE3800C01) ; ORR R0, R0, #0x100 (SCTLR.S = 1)
(starlet-sram-write32 #x3C #xEE010F10) ; MCR p15, 0, R0, c1, c0, 0 (enable MMU + S=1)
(starlet-sram-write32 #x40 #xE59F103C) ; LDR R1, [PC, #0x3C] -> 20000100h (AP=1 section)
(starlet-sram-write32 #x44 #xE59F203C) ; LDR R2, [PC, #0x3C] -> A5A51234h
(starlet-sram-write32 #x48 #xE5812000) ; STR R2, [R1, #0]
(starlet-sram-write32 #x4C #xE5913000) ; LDR R3, [R1, #0]
;; Phase 5 (2 steps): write to client AP=0, S=1, R=0 section VA 21000000h -> Data Abort (DFSR=1Dh)
(starlet-sram-write32 #x50 #xE59F1034) ; LDR R1, [PC, #0x34] -> 21000000h
(starlet-sram-write32 #x54 #xE5812000) ; STR R2, [R1, #0] -> DABT FFFF0010h
;; Phase 6 (3 steps): BLX to unmapped VA 40001000h -> Prefetch Abort (IFSR=05h, PABT FFFF000Ch)
(starlet-sram-write32 #x58 #xE59F0030) ; LDR R0, [PC, #0x30] -> 40001000h
(starlet-sram-write32 #x5C #xE12FFF30) ; BLX R0

;; Literal pool at FFFF0080h:
(starlet-sram-write32 #x80 #x00004000)
(starlet-sram-write32 #x84 #x20000100)
(starlet-sram-write32 #x88 #xA5A51234)
(starlet-sram-write32 #x8C #x21000000)
(starlet-sram-write32 #x90 #x40001000)

;; 1. Client section AP=1: priv R/W succeeds, user read faults (DFSR=1Dh).
(starlet-step 13)
(let ((saved-cpsr (arm-cpsr *starlet*)))
  (setf (arm-cpsr *starlet*) #xD0) ; User mode
  (arm-bus-read32 #x20000100)
  (let ((exc (arm-exc *starlet*))
        (dfsr (aref (arm-cp15 *starlet*) +cp15-dfsr+))
        (far (aref (arm-cp15 *starlet*) +cp15-far+)))
    (setf (arm-exc *starlet*) 0
          (arm-cpsr *starlet*) saved-cpsr)
    (format t "ap-sec: r3 ~8,'0X pa ~8,'0X exc ~D dfsr ~8,'0X far ~8,'0X faults ~D~%"
            (aref (arm-r *starlet*) 3)
            (starlet-phys-read32 #x00100100)
            exc dfsr far *starlet-mmu-faults*)))

;; 2. Client 4 KiB page AP=2 (uniform): priv RW populates TLB, user read hits TLB, user write faults (DFSR=1Fh).
(arm-bus-write32 #x30000010 #x13579BDF)
(let ((saved-cpsr (arm-cpsr *starlet*)))
  (setf (arm-cpsr *starlet*) #xD0) ; User mode
  (let ((uro (arm-bus-read32 #x30000010)))
    (arm-bus-write32 #x30000010 #xBAD0BAD0)
    (let ((exc (arm-exc *starlet*))
          (dfsr (aref (arm-cp15 *starlet*) +cp15-dfsr+))
          (far (aref (arm-cp15 *starlet*) +cp15-far+)))
      (setf (arm-exc *starlet*) 0
            (arm-cpsr *starlet*) saved-cpsr)
      (format t "ap-4k-u: uro ~8,'0X pa ~8,'0X exc ~D dfsr ~8,'0X far ~8,'0X faults ~D~%"
              uro (starlet-phys-read32 #x00200010)
              exc dfsr far *starlet-mmu-faults*))))

;; 3. Client 4 KiB page AP=0 (SCTLR.S=1, R=0): priv read hits & caches TLB, priv write faults (DFSR=1Fh).
(let ((pro (arm-bus-read32 #x30001020)))
  (arm-bus-write32 #x30001020 #xBAD1BAD1)
  (format t "ap-4k-s: pro ~8,'0X exc ~D dfsr ~8,'0X far ~8,'0X faults ~D~%"
          pro
          (arm-exc *starlet*)
          (aref (arm-cp15 *starlet*) +cp15-dfsr+)
          (aref (arm-cp15 *starlet*) +cp15-far+)
          *starlet-mmu-faults*)
  (setf (arm-exc *starlet*) 0))

;; 4. Non-uniform subpage AP (sub0=AP3 RW, sub1=AP0 priv RO): never conflated in TLB.
(arm-bus-write32 #x30002000 #xDEADBEEF)
(let ((s0 (arm-bus-read32 #x30002000))
      (s1 (arm-bus-read32 #x30002400)))
  (arm-bus-write32 #x30002400 #xBAD2BAD2)
  (format t "ap-sub: s0 ~8,'0X s1 ~8,'0X exc ~D dfsr ~8,'0X far ~8,'0X faults ~D~%"
          s0 s1
          (arm-exc *starlet*)
          (aref (arm-cp15 *starlet*) +cp15-dfsr+)
          (aref (arm-cp15 *starlet*) +cp15-far+)
          *starlet-mmu-faults*)
  (setf (arm-exc *starlet*) 0))

;; 5. Real Starlet Data Abort vector (FFFF0010h) on client AP=0 section write.
(starlet-step 2)
(format t "vec-dabt: pc ~8,'0X mode ~2,'0X lr ~8,'0X dfsr ~8,'0X far ~8,'0X faults ~D~%"
        (arm-pc *starlet*)
        (logand (arm-cpsr *starlet*) #x1F)
        (aref (arm-r *starlet*) 14)
        (aref (arm-cp15 *starlet*) +cp15-dfsr+)
        (aref (arm-cp15 *starlet*) +cp15-far+)
        *starlet-mmu-faults*)

;; 6. Real Starlet Prefetch Abort vector (FFFF000Ch) on BLX to unmapped VA 40001000h.
(setf (arm-cpsr *starlet*) #xD3
      (arm-pc *starlet*) #xFFFF0058
      (arm-exc *starlet*) 0)
(starlet-step 3)
(format t "vec-pabt: pc ~8,'0X mode ~2,'0X lr ~8,'0X ifsr ~8,'0X far ~8,'0X faults ~D~%"
        (arm-pc *starlet*)
        (logand (arm-cpsr *starlet*) #x1F)
        (aref (arm-r *starlet*) 14)
        (aref (arm-cp15 *starlet*) +cp15-ifsr+)
        (aref (arm-cp15 *starlet*) +cp15-far+)
        *starlet-mmu-faults*)
(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
