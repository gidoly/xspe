;;;; starlet_lle_batch27.lisp - Wii LLE Batch 27: Starlet ARM926EJ-S CP15 SCTLR.A data
;;;; alignment faults (DFSR=01h, FAR=MVA, priority over MMU translation fault, Data Abort vector),
;;;; Hollywood HW_IPC_ARMCTRL / HW_ARMIRQFLAG level-triggered doorbell IRQ semantics, and
;;;; HW_SRNPROT bit 5 (SRAM_MIRROR) high-vector mirror switching.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; Disable boot0 ROM so FFFF0000h exposes Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; ARMv5TEJ L1 page table in MEM1 at 00004000h (domain 0 manager):
;;   L1[0x020]: MVA 02000000h -> PA 00100000h (FCSE PID 1 for VA 00000000h..01FFFFFFh)
;;   L1[0x0D8]: MVA 0D800000h -> PA 0D800000h (Hollywood MMIO, >= 32 MiB bypasses FCSE)
;;   L1[0x200]: MVA 20000000h -> PA 00200000h (>= 32 MiB, bypasses FCSE)
;;   L1[0xFFF]: MVA FFF00000h -> PA FFF00000h (high vectors / Starlet SRAM)
(mem-write 32 #x00004080 #x00100C02 :le)
(mem-write 32 #x00004360 #x0D800C02 :le)
(mem-write 32 #x00004800 #x00200C02 :le)
(mem-write 32 #x00007FFC #xFFF00C02 :le)

;; Pre-seed physical MEM1 words.
(mem-write 32 #x00100000 #x11223344 :le)
(mem-write 32 #x00200000 #xAABBCCDD :le)

;; Vector table & code at Starlet SRAM offset 0 (HW_SRNPROT default has bit 5 set -> low 32 KiB).
(starlet-sram-write32 #x00 #xEA000006) ; Reset -> B 0x20
(starlet-sram-write32 #x04 #xEAFFFFFE) ; UNDEF -> B .
(starlet-sram-write32 #x08 #xEAFFFFFE) ; SVC   -> B .
(starlet-sram-write32 #x0C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x10 #xEAFFFFFE) ; DABT  -> B .
(starlet-sram-write32 #x14 #xEAFFFFFE)
(starlet-sram-write32 #x18 #xEAFFFFFE) ; IRQ   -> B .
(starlet-sram-write32 #x1C #xEAFFFFFE) ; FIQ   -> B .

(starlet-sram-write32 #x20 #xE3A00901) ; MOV R0, #0x4000 (TTBR0)
(starlet-sram-write32 #x24 #xEE020F10) ; MCR p15, 0, R0, c2, c0, 0
(starlet-sram-write32 #x28 #xE3A00003) ; MOV R0, #3 (dom0 manager)
(starlet-sram-write32 #x2C #xEE030F10) ; MCR p15, 0, R0, c3, c0, 0
(starlet-sram-write32 #x30 #xE3A00402) ; MOV R0, #0x02000000 (FCSE PID 1)
(starlet-sram-write32 #x34 #xEE0D0F10) ; MCR p15, 0, R0, c13, c0, 0
(starlet-sram-write32 #x38 #xEE110F10) ; MRC p15, 0, R0, c1, c0, 0 (SCTLR)
(starlet-sram-write32 #x3C #xE3800003) ; ORR R0, R0, #3 (SCTLR.M=1 | SCTLR.A=1)
(starlet-sram-write32 #x40 #xEE010F10) ; MCR p15, 0, R0, c1, c0, 0
(starlet-sram-write32 #x44 #xE3A01202) ; MOV R1, #0x20000000
(starlet-sram-write32 #x48 #xE5912003) ; LDR R2, [R1, #3] (unaligned word load -> Data Abort)
(starlet-sram-write32 #x4C #xEAFFFFFE) ; B .

;; 1. With SCTLR.A=0 (default): unaligned 32-bit/16-bit accesses mask low bits with no fault.
(let ((r32 (arm-bus-read32 #x00200002))
      (r16 (arm-bus-read16 #x00200001)))
  (format t "align-off: r32 ~8,'0X r16 ~4,'0X exc ~D faults ~D~%"
          r32 r16 (arm-exc *starlet*) *starlet-mmu-faults*))

;; 2. Step Starlet to enable MMU + SCTLR.A=1 + FCSE PID 1 and execute unaligned LDR -> DABT vector.
(starlet-step 12)
(format t "vec-dabt-align: pc ~8,'0X mode ~2,'0X lr ~8,'0X dfsr ~8,'0X far ~8,'0X faults ~D~%"
        (arm-pc *starlet*)
        (logand (arm-cpsr *starlet*) #x1F)
        (aref (arm-r *starlet*) 14)
        (aref (arm-cp15 *starlet*) +cp15-dfsr+)
        (aref (arm-cp15 *starlet*) +cp15-far+)
        *starlet-mmu-faults*)

;; 3. Direct bus probes with SCTLR.A=1 + FCSE PID 1:
;;    - unaligned read32 at VA 00000002h -> FAR is MVA 02000002h, DFSR=01h
;;    - unaligned write32 at VA 20000001h -> does not corrupt PA 00200000h
;;    - unaligned read16/write16 at VA 20000003h -> DFSR=01h, no corruption
(setf (arm-exc *starlet*) 0)
(arm-bus-read32 #x00000002)
(let ((e1 (arm-exc *starlet*))
      (d1 (aref (arm-cp15 *starlet*) +cp15-dfsr+))
      (f1 (aref (arm-cp15 *starlet*) +cp15-far+)))
  (setf (arm-exc *starlet*) 0)
  (arm-bus-write32 #x20000001 #xDEADBEEF)
  (let ((e2 (arm-exc *starlet*))
        (d2 (aref (arm-cp15 *starlet*) +cp15-dfsr+))
        (f2 (aref (arm-cp15 *starlet*) +cp15-far+))
        (w0 (starlet-phys-read32 #x00200000)))
    (setf (arm-exc *starlet*) 0)
    (arm-bus-read16 #x20000003)
    (let ((e3 (arm-exc *starlet*))
          (d3 (aref (arm-cp15 *starlet*) +cp15-dfsr+))
          (f3 (aref (arm-cp15 *starlet*) +cp15-far+)))
      (setf (arm-exc *starlet*) 0)
      (arm-bus-write16 #x20000003 #xBEEF)
      (format t "align-data: r32 ~D/~2,'0X/~8,'0X w32 ~D/~2,'0X/~8,'0X pa ~8,'0X r16 ~D/~2,'0X/~8,'0X w16 ~D/~2,'0X faults ~D~%"
              e1 d1 f1 e2 d2 f2 w0 e3 d3 f3
              (arm-exc *starlet*)
              (aref (arm-cp15 *starlet*) +cp15-dfsr+)
              *starlet-mmu-faults*)
      (setf (arm-exc *starlet*) 0))))

;; 4. Unaligned 64-bit read/write and priority over MMU translation fault (unmapped VA 40000002h).
(arm-bus-read64 #x20000002)
(let ((d64r (aref (arm-cp15 *starlet*) +cp15-dfsr+))
      (f64r (aref (arm-cp15 *starlet*) +cp15-far+)))
  (setf (arm-exc *starlet*) 0)
  (arm-bus-write64 #x20000001 #x1122334455667788)
  (let ((d64w (aref (arm-cp15 *starlet*) +cp15-dfsr+))
        (w0 (starlet-phys-read32 #x00200000)))
    (setf (arm-exc *starlet*) 0)
    (arm-bus-read32 #x40000002)
    (format t "align-64-pri: r64 ~2,'0X/~8,'0X w64 ~2,'0X pa ~8,'0X unmap ~2,'0X/~8,'0X faults ~D~%"
            d64r f64r d64w w0
            (aref (arm-cp15 *starlet*) +cp15-dfsr+)
            (aref (arm-cp15 *starlet*) +cp15-far+)
            *starlet-mmu-faults*)
    (setf (arm-exc *starlet*) 0)))

;; 5. Hollywood HW_IPC_ARMCTRL / HW_ARMIRQFLAG level-triggered doorbell IRQ semantics:
;;    PPC sets X1 while IY1=0 -> no ARM IRQ; ARM enabling IY1 asserts IPC immediately;
;;    W1C of HW_ARMIRQFLAG while X1 remains set re-asserts IPC; clearing X1 + W1C clears IRQ.
(starlet-set-ipc-lle 1)
(arm-bus-write32 #x0D80003C sys.gc::+hw-irq-ipc+) ; HW_ARMIRQMASK = IPC
(arm-bus-write32 #x0D800038 #xFFFFFFFF)           ; clear any pending flags
(sys.gc::hw-write32 #x004 #x01)                  ; PPC sets X1 while IY1=0
(let ((f0 (arm-bus-read32 #x0D800038))
      (l0 (arm-irq-line *starlet*)))
  (arm-bus-write32 #x0D80000C #x10)              ; ARM enables IY1 (X1 still latched!)
  (let ((f1 (arm-bus-read32 #x0D800038))
        (l1 (arm-irq-line *starlet*)))
    (arm-bus-write32 #x0D800038 sys.gc::+hw-irq-ipc+) ; W1C while X1 still set -> re-asserts!
    (let ((f2 (arm-bus-read32 #x0D800038))
          (l2 (arm-irq-line *starlet*)))
      (arm-bus-write32 #x0D80000C #x11)          ; ARM clears X1 (W1C) while keeping IY1
      (arm-bus-write32 #x0D800038 sys.gc::+hw-irq-ipc+) ; W1C now stays cleared
      (format t "ipc-level: pre ~8,'0X/~D en ~8,'0X/~D reassert ~8,'0X/~D post ~8,'0X/~D~%"
              f0 l0 f1 l1 f2 l2
              (arm-bus-read32 #x0D800038)
              (arm-irq-line *starlet*)))))

;; 6. HW_SRNPROT bit 5 (SRAM_MIRROR): toggle FFFF0000h..FFFF7FFFh between low 32 KiB and high 32 KiB.
(starlet-sram-write32 #x00200 #x11112222)        ; low 32 KiB offset +200h
(starlet-sram-write32 #x10200 #x33334444)        ; high 32 KiB offset +200h (SRAM + 10200h)
(let ((orig (arm-bus-read32 #x0D800060))
      (lo-val (arm-bus-read32 #xFFFF0200)))
  (arm-bus-write32 #x0D800060 (logandc2 orig #x20)) ; clear bit 5 -> high 32 KiB mirror
  (let ((hi-val (arm-bus-read32 #xFFFF0200))
        (ptw-hi (starlet-mmu-ptw-read32 #xFFFF0200 *starlet-sram*)))
    (arm-bus-write32 #x0D800060 (logior orig #x20)) ; restore bit 5 -> low 32 KiB mirror
    (let ((ptw-lo (starlet-mmu-ptw-read32 #xFFFF0200 *starlet-sram*)))
      (format t "srnprot-mirror: lo ~8,'0X hi ~8,'0X ptw-hi ~8,'0X ptw-lo ~8,'0X~%"
              lo-val hi-val ptw-hi ptw-lo))))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
