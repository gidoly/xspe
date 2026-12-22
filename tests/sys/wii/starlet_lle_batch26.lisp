;;;; starlet_lle_batch26.lisp - Wii LLE Batch 26: Starlet ARM926EJ-S Fine L1 page table
;;;; (1 KiB tiny pages, no 4 KiB TLB aliasing), Thumb-mode SWI/FIQ exception return with
;;;; FIQ-over-IRQ priority, and CP15 c7,c0,4 WFI stall & wake-on-masked-IRQ.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; Disable boot0 ROM so FFFF0000h exposes Starlet SRAM offset 0.
(sys.gc::hw-write32 #x18C #x1000)

;; ARMv5TEJ page tables in MEM1:
;;   L1[0xFFF] -> 1 MiB section VA FFF00000h -> PA FFF00000h (dom 0 manager)
;;   L1[0x330] -> Fine L2 at 00009000h (dom 1 client, type 3)
;;   L1[0x340] -> Fine L2 at 00009000h (dom 2 no-access, type 3)
(mem-write 32 #x00007FFC #xFFF00C02 :le)
(mem-write 32 #x00004CC0 #x00009023 :le)
(mem-write 32 #x00004D00 #x00009043 :le)

;; Fine L2 entries (4 KiB table, 1 KiB tiny pages inside the same 4 KiB window):
;;   [0]: VA 33000000h..330003FFh -> PA 00240000h (AP=3 RW, tiny type 3)
;;   [1]: VA 33000400h..330007FFh -> PA 00241000h (AP=3 RW, tiny type 3)
;;   [2]: VA 33000800h..33000BFFh -> PA 00242000h (AP=1 priv RW / user none, tiny type 3)
;;   [3]: VA 33000C00h..33000FFFh -> fault (0 -> Page Translation Fault, DFSR=17h)
(mem-write 32 #x00009000 #x00240033 :le)
(mem-write 32 #x00009004 #x00241033 :le)
(mem-write 32 #x00009008 #x00242013 :le)
(mem-write 32 #x0000900C #x00000000 :le)

;; Pre-seed physical MEM1 backing words for 1 KiB tiny pages.
(mem-write 32 #x00240000 #x11223344 :le)
(mem-write 32 #x00241000 #x55667788 :le)
(mem-write 32 #x00242000 #x99AABBCC :le)

;; High vector table at FFFF0000h (Starlet SRAM offset 0):
(starlet-sram-write32 #x00 #xEA000006) ; Reset -> B 0x20
(starlet-sram-write32 #x04 #xEAFFFFFE) ; UNDEF -> B .
(starlet-sram-write32 #x08 #xEA000014) ; SVC   -> B 0x60
(starlet-sram-write32 #x0C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x10 #xEAFFFFFE) ; DABT  -> B .
(starlet-sram-write32 #x14 #xEAFFFFFE)
(starlet-sram-write32 #x18 #xEA000018) ; IRQ   -> B 0x80
(starlet-sram-write32 #x1C #xEA00001B) ; FIQ   -> B 0x90

;; Startup at FFFF0020h (8 steps from reset to enable MMU, PC -> FFFF003Ch):
(starlet-sram-write32 #x20 #xE59F0028) ; LDR R0, [PC, #0x28] -> 00004000h (TTBR0)
(starlet-sram-write32 #x24 #xEE020F10) ; MCR p15, 0, R0, c2, c0, 0 (TTBR0)
(starlet-sram-write32 #x28 #xE3A00007) ; MOV R0, #7 (dom0=mgr, dom1=cli, dom2=noacc)
(starlet-sram-write32 #x2C #xEE030F10) ; MCR p15, 0, R0, c3, c0, 0 (DACR)
(starlet-sram-write32 #x30 #xEE110F10) ; MRC p15, 0, R0, c1, c0, 0 (SCTLR)
(starlet-sram-write32 #x34 #xE3800001) ; ORR R0, R0, #1 (SCTLR.M = 1)
(starlet-sram-write32 #x38 #xEE010F10) ; MCR p15, 0, R0, c1, c0, 0 (enable MMU)
(starlet-sram-write32 #x3C #xEE070F90) ; MCR p15, 0, R0, c7, c0, 4 (WFI)
(starlet-sram-write32 #x40 #xE3A04044) ; MOV R4, #0x44
(starlet-sram-write32 #x44 #xE1A00000) ; NOP
(starlet-sram-write32 #x50 #x00004000) ; literal: TTBR0

;; SVC/SWI handler at FFFF0060h:
(starlet-sram-write32 #x60 #xE14FA000) ; MRS R10, SPSR
(starlet-sram-write32 #x64 #xE3A0B055) ; MOV R11, #0x55
(starlet-sram-write32 #x68 #xE1B0F00E) ; MOVS PC, LR

;; IRQ handler at FFFF0080h (must NOT run when FIQ is also pending):
(starlet-sram-write32 #x80 #xE3A070AA) ; MOV R7, #0xAA
(starlet-sram-write32 #x84 #xE25EF004) ; SUBS PC, LR, #4

;; FIQ handler at FFFF0090h:
(starlet-sram-write32 #x90 #xE14F5000) ; MRS R5, SPSR
(starlet-sram-write32 #x94 #xE3A06066) ; MOV R6, #0x66
(starlet-sram-write32 #x98 #xE25EF004) ; SUBS PC, LR, #4

;; Thumb probe sequence at FFFF0100h (packed LE halfwords):
;;   0x100: DF00  SWI #0
;;   0x102: 2021  MOV R0, #0x21
;;   0x104: 46C0  NOP
;;   0x106: 2142  MOV R1, #0x42
(starlet-sram-write32 #x100 #x2021DF00)
(starlet-sram-write32 #x104 #x214246C0)

(starlet-step 8)

;; 1. Fine L1 table: adjacent 1 KiB tiny pages inside the same 4 KiB window never alias in TLB.
(let ((t0 (arm-bus-read32 #x33000000))
      (t1 (arm-bus-read32 #x33000400))
      (t2 (arm-bus-read32 #x33000800)))
  (arm-bus-write32 #x33000000 #xCAFEBABE)
  (let ((t0-pa (starlet-phys-read32 #x00240000))
        (t1-again (arm-bus-read32 #x33000400)))
    (format t "fine-tiny: t0 ~8,'0X t1 ~8,'0X t2 ~8,'0X pa0 ~8,'0X t1b ~8,'0X~%"
            t0 t1 t2 t0-pa t1-again)))

;; 2. Fine L2 permission fault (AP=1 user read -> DFSR=1Fh), translation fault (DFSR=17h), domain fault (DFSR=2Bh).
(let ((saved-cpsr (arm-cpsr *starlet*)))
  (setf (arm-cpsr *starlet*) #xD0) ; User mode
  (arm-bus-read32 #x33000800)
  (let ((pexc (arm-exc *starlet*))
        (pdfsr (aref (arm-cp15 *starlet*) +cp15-dfsr+))
        (pfar (aref (arm-cp15 *starlet*) +cp15-far+)))
    (setf (arm-exc *starlet*) 0
          (arm-cpsr *starlet*) saved-cpsr)
    (arm-bus-read32 #x33000C00)
    (let ((texc (arm-exc *starlet*))
          (tdfsr (aref (arm-cp15 *starlet*) +cp15-dfsr+))
          (tfar (aref (arm-cp15 *starlet*) +cp15-far+)))
      (setf (arm-exc *starlet*) 0)
      (arm-bus-read32 #x34000000)
      (format t "fine-fault: p ~D/~2,'0X/~8,'0X t ~D/~2,'0X/~8,'0X d ~D/~2,'0X/~8,'0X faults ~D~%"
              pexc pdfsr pfar texc tdfsr tfar
              (arm-exc *starlet*)
              (aref (arm-cp15 *starlet*) +cp15-dfsr+)
              (aref (arm-cp15 *starlet*) +cp15-far+)
              *starlet-mmu-faults*)
      (setf (arm-exc *starlet*) 0))))

;; 3. Thumb-mode SWI #0 -> ARM SVC handler -> MOVS PC, LR preserves T=1 and resumes at FFFF0102h.
(setf (arm-cpsr *starlet*) #xF0 ; User, Thumb (T=1), I=1, F=1
      (arm-pc *starlet*) #xFFFF0100
      (aref (arm-r *starlet*) 0) 0)
(starlet-step 6)
(format t "thumb-swi: pc ~8,'0X cpsr ~8,'0X spsr ~8,'0X r0 ~8,'0X tag ~2,'0X~%"
        (arm-pc *starlet*) (arm-cpsr *starlet*)
        (aref (arm-r *starlet*) 10) (aref (arm-r *starlet*) 0)
        (aref (arm-r *starlet*) 11))

;; 4. Thumb-mode FIQ preempts simultaneous IRQ (both masks set), preserves T=1 on SUBS PC, LR, #4 return.
(setq sys.gc::*hw-arm-irq-flag* 1)
(sys.gc::hw-write32 #x03C 1)
(sys.gc::hw-write32 #x040 1)
(setf (arm-cpsr *starlet*) #x30 ; User, Thumb (T=1), I=0, F=0
      (arm-pc *starlet*) #xFFFF0104
      (aref (arm-r *starlet*) 7) 0)
(starlet-step 5)
(format t "thumb-fiq: pc ~8,'0X cpsr ~8,'0X spsr ~8,'0X tag ~2,'0X irq ~2,'0X~%"
        (arm-pc *starlet*) (arm-cpsr *starlet*)
        (aref (arm-r *starlet*) 5) (aref (arm-r *starlet*) 6)
        (aref (arm-r *starlet*) 7))

;; 5. CP15 c7,c0,4 WFI stalls without incrementing *STARLET-INSNS*, then wakes on masked IRQ without trapping.
(sys.gc::hw-write32 #x038 1)
(sys.gc::hw-write32 #x040 0)
(sys.gc::hw-write32 #x03C 1)
(setf (arm-cpsr *starlet*) #xD3 ; SVC, ARM, I=1, F=1
      (arm-pc *starlet*) #xFFFF003C
      (aref (arm-r *starlet*) 4) 0)
(let ((i0 *starlet-insns*))
  (starlet-step 1)
  (let ((h1 (arm-halted *starlet*))
        (d1 (- *starlet-insns* i0)))
    (starlet-step 3)
    (let ((h2 (arm-halted *starlet*))
          (d2 (- *starlet-insns* i0))
          (pc2 (arm-pc *starlet*)))
      (setq sys.gc::*hw-arm-irq-flag* 1)
      (starlet-step 1)
      (format t "wfi-wake: h ~D->~D->~D insn ~D/~D/~D pc ~8,'0X->~8,'0X r4 ~2,'0X~%"
              h1 h2 (arm-halted *starlet*)
              d1 d2 (- *starlet-insns* i0)
              pc2 (arm-pc *starlet*)
              (aref (arm-r *starlet*) 4)))))

(sys.gc::hw-write32 #x038 1)
(sys.gc::hw-write32 #x03C 0)
(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
