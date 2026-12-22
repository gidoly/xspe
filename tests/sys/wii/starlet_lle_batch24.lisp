;;;; starlet_lle_batch24.lisp - Wii LLE Batch 24: Starlet ARM926EJ-S MMU domain fault/manager,
;;;; SCTLR S/R permission modes, and CP15 c8,c7,1 selective TLB invalidate by MVA (4K/64K/1M).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; Disable boot0 ROM so FFFF0000h exposes Starlet SRAM offset 0.
(sys.gc::hw-write32 #x18C #x1000)

;; ARMv5TEJ 2-level page tables in MEM1:
;;   L1 table:  00004000h (16 KiB)
;;   L2_0:      00008000h (VA 30000000h..300FFFFFh, dom 2)
;;   L2_1:      00008400h (VA 31000000h..310FFFFFh, dom 0)
;;   L2_2:      00008800h (VA 32000000h..320FFFFFh, dom 1)
(mem-write 32 #x00007FFC #xFFF00C02 :le) ; L1[0xFFF]: VA FFF00000h -> PA FFF00000h (section, dom 0)
(mem-write 32 #x00004800 #x00100042 :le) ; L1[0x200]: VA 20000000h -> PA 00100000h (section, dom 2, AP=0)
(mem-write 32 #x00004840 #x00100062 :le) ; L1[0x210]: VA 21000000h -> PA 00100000h (section, dom 3, AP=0)
(mem-write 32 #x00004C00 #x00008041 :le) ; L1[0x300]: Coarse L2_0 00008000h (dom 2)
(mem-write 32 #x00004C40 #x00008401 :le) ; L1[0x310]: Coarse L2_1 00008400h (dom 0)
(mem-write 32 #x00004C80 #x00008821 :le) ; L1[0x320]: Coarse L2_2 00008800h (dom 1)

;; L2_0[0]: 4 KiB small page VA 30000000h -> PA 00200000h (AP=0, uniform)
(mem-write 32 #x00008000 #x00200002 :le)
;; L2_1[0]: fault entry (0) -> Page Translation Fault (DFSR=07h)
(mem-write 32 #x00008400 #x00000000 :le)
;; L2_2[0]: 4 KiB small page VA 32000000h -> PA 00203000h (AP=0, uniform, dom 1)
(mem-write 32 #x00008800 #x00203002 :le)
;; L2_2[0x10..0x1F]: 64 KiB large page VA 32010000h..3201FFFFh -> PA 00210000h (AP=3, uniform, dom 1)
(dotimes (i 16)
  (mem-write 32 (+ #x00008840 (ash i 2)) #x00210FF1 :le))
;; L2_2[0x20]: 4 KiB small page VA 32020000h -> PA 00220000h (AP=3, uniform, dom 1)
(mem-write 32 #x00008880 #x00220FF2 :le)

;; Pre-seed physical MEM1 backing words.
(mem-write 32 #x00203000 #xCAFE0001 :le)
(mem-write 32 #x00209000 #x9999CCCC :le)
(mem-write 32 #x00214000 #x3333DDDD :le)
(mem-write 32 #x00220000 #x1111AAAA :le)
(mem-write 32 #x00221000 #x2222BBBB :le)
(mem-write 32 #x00234000 #x4444EEEE :le)

;; Vector table at FFFF0000h (Starlet SRAM offset 0):
(starlet-sram-write32 #x00 #xEA000006) ; Reset -> B 0x20
(starlet-sram-write32 #x04 #xEAFFFFFE) ; UNDEF -> B .
(starlet-sram-write32 #x08 #xEAFFFFFE) ; SVC   -> B .
(starlet-sram-write32 #x0C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x10 #xEAFFFFFE) ; DABT  -> B .
(starlet-sram-write32 #x14 #xEAFFFFFE)
(starlet-sram-write32 #x18 #xEAFFFFFE) ; IRQ   -> B .
(starlet-sram-write32 #x1C #xEAFFFFFE) ; FIQ   -> B .

;; Startup program at FFFF0020h (8 steps from reset to FFFF003Ch):
(starlet-sram-write32 #x20 #xE59F0018) ; LDR R0, [PC, #0x18] -> 00004000h (TTBR0)
(starlet-sram-write32 #x24 #xEE020F10) ; MCR p15, 0, R0, c2, c0, 0 (TTBR0)
(starlet-sram-write32 #x28 #xE3A00087) ; MOV R0, #0x87 (dom0=mgr, dom1=cli, dom2=noacc, dom3=rsvd)
(starlet-sram-write32 #x2C #xEE030F10) ; MCR p15, 0, R0, c3, c0, 0 (DACR)
(starlet-sram-write32 #x30 #xEE110F10) ; MRC p15, 0, R0, c1, c0, 0 (SCTLR)
(starlet-sram-write32 #x34 #xE3800001) ; ORR R0, R0, #1 (SCTLR.M = 1)
(starlet-sram-write32 #x38 #xEE010F10) ; MCR p15, 0, R0, c1, c0, 0 (enable MMU)
(starlet-sram-write32 #x3C #xEE080F37) ; MCR p15, 0, R0, c8, c7, 1 (invalidate unified TLB by MVA)
(starlet-sram-write32 #x40 #x00004000) ; literal: TTBR0

(starlet-step 8)

;; 1. Domain 2 (no-access): section domain fault (DFSR=29h) and page domain fault (DFSR=2Bh).
(arm-bus-read32 #x20000000)
(let ((sexc (arm-exc *starlet*))
      (sdfsr (aref (arm-cp15 *starlet*) +cp15-dfsr+))
      (sfar (aref (arm-cp15 *starlet*) +cp15-far+)))
  (setf (arm-exc *starlet*) 0)
  (arm-bus-read32 #x30000000)
  (format t "dom-noacc: sexc ~D sdfsr ~8,'0X sfar ~8,'0X pexc ~D pdfsr ~8,'0X pfar ~8,'0X faults ~D~%"
          sexc sdfsr sfar
          (arm-exc *starlet*)
          (aref (arm-cp15 *starlet*) +cp15-dfsr+)
          (aref (arm-cp15 *starlet*) +cp15-far+)
          *starlet-mmu-faults*)
  (setf (arm-exc *starlet*) 0))

;; 2. Domain 3 (reserved): section domain fault (DFSR=39h); dom 0 L2 fault: page translation fault (DFSR=07h).
(arm-bus-read32 #x21000000)
(let ((rexc (arm-exc *starlet*))
      (rdfsr (aref (arm-cp15 *starlet*) +cp15-dfsr+))
      (rfar (aref (arm-cp15 *starlet*) +cp15-far+)))
  (setf (arm-exc *starlet*) 0)
  (arm-bus-read32 #x31000000)
  (format t "dom-rsvd: rexc ~D rdfsr ~8,'0X rfar ~8,'0X texc ~D tdfsr ~8,'0X tfar ~8,'0X faults ~D~%"
          rexc rdfsr rfar
          (arm-exc *starlet*)
          (aref (arm-cp15 *starlet*) +cp15-dfsr+)
          (aref (arm-cp15 *starlet*) +cp15-far+)
          *starlet-mmu-faults*)
  (setf (arm-exc *starlet*) 0))

;; 3. Domain 2 switched to Manager (DACR=37h): User-mode R/W succeeds even with AP=0 on section & 4K page.
(setf (aref (arm-cp15 *starlet*) +cp15-dacr+) #x37)
(arm-cp15-written *starlet* #x0300 #x37)
(let ((saved-cpsr (arm-cpsr *starlet*)))
  (setf (arm-cpsr *starlet*) #xD0) ; User mode
  (arm-bus-write32 #x20000000 #x1234ABCD)
  (arm-bus-write32 #x30000000 #x5678EF01)
  (let ((sr (arm-bus-read32 #x20000000))
        (pr (arm-bus-read32 #x30000000)))
    (setf (arm-cpsr *starlet*) saved-cpsr)
    (format t "dom-mgr: sr ~8,'0X spa ~8,'0X pr ~8,'0X ppa ~8,'0X exc ~D faults ~D~%"
            sr (starlet-phys-read32 #x00100000)
            pr (starlet-phys-read32 #x00200000)
            (arm-exc *starlet*)
            *starlet-mmu-faults*)))

;; 4. SCTLR.S=0, R=1 (bit 9): AP=0 client 4K page allows User read, faults User write (DFSR=1Fh).
;;    SCTLR.S=0, R=0: AP=0 client 4K page faults even Privileged read (DFSR=1Fh).
(let ((base-ctl (logandc2 (aref (arm-cp15 *starlet*) +cp15-control+) #x300)))
  (setf (aref (arm-cp15 *starlet*) +cp15-control+) (logior base-ctl #x200))
  (arm-cp15-written *starlet* #x0100 (logior base-ctl #x200))
  (let ((saved-cpsr (arm-cpsr *starlet*)))
    (setf (arm-cpsr *starlet*) #xD0)
    (let ((ur (arm-bus-read32 #x32000000)))
      (arm-bus-write32 #x32000000 #xBAD0BAD0)
      (let ((uexc (arm-exc *starlet*))
            (udfsr (aref (arm-cp15 *starlet*) +cp15-dfsr+)))
        (setf (arm-exc *starlet*) 0
              (arm-cpsr *starlet*) saved-cpsr
              (aref (arm-cp15 *starlet*) +cp15-control+) base-ctl)
        (arm-cp15-written *starlet* #x0100 base-ctl)
        (arm-bus-read32 #x32000000)
        (format t "sr-mode: ur ~8,'0X uexc ~D udfsr ~8,'0X pexc ~D pdfsr ~8,'0X faults ~D~%"
                ur uexc udfsr
                (arm-exc *starlet*)
                (aref (arm-cp15 *starlet*) +cp15-dfsr+)
                *starlet-mmu-faults*)
        (setf (arm-exc *starlet*) 0)))))

;; 5. Real CP15 c8,c7,1 (MVA invalidate): clears matching 4K page or whole 64K large page, keeps unrelated entry.
(let ((s4k-init (arm-bus-read32 #x32020000))
      (s64k-init (arm-bus-read32 #x32014000)))
  (arm-bus-read32 #x30000000) ; warm TLB slot 0 before remapping L2_0[0]
  ;; Remap L2_2[0x20], L2_2[0x10..0x1F], and L2_0[0] without full flush.
  (mem-write 32 #x00008880 #x00221FF2 :le)
  (dotimes (i 16)
    (mem-write 32 (+ #x00008840 (ash i 2)) #x00230FF1 :le))
  (mem-write 32 #x00008000 #x00209002 :le)
  ;; Invalidate 4K page VA 32020000h via real MCR p15, 0, R0, c8, c7, 1.
  (setf (arm-pc *starlet*) #xFFFF003C
        (aref (arm-r *starlet*) 0) #x32020000)
  (starlet-step 1)
  (let ((s4k-fresh (arm-bus-read32 #x32020000))
        (other-stale1 (arm-bus-read32 #x30000000)))
    ;; Invalidate 64K large page via MVA at its base (32010000h); must clear cached 32014000h slot.
    (setf (arm-pc *starlet*) #xFFFF003C
          (aref (arm-r *starlet*) 0) #x32010000)
    (starlet-step 1)
    (let ((s64k-fresh (arm-bus-read32 #x32014000))
          (other-stale2 (arm-bus-read32 #x30000000)))
      (format t "tlb-mva: 4k ~8,'0X->~8,'0X 64k ~8,'0X->~8,'0X keep ~8,'0X/~8,'0X~%"
              s4k-init s4k-fresh s64k-init s64k-fresh other-stale1 other-stale2))))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
