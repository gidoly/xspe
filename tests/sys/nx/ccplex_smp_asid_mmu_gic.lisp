;;;; ccplex_smp_asid_mmu_gic.lisp - Slice 102 coupled 4-core SMP T210 CCPLEX
;;;; EL3 -> NS EL1h + EL0t user-space processes + split Stage-1 MMU ASID switching
;;;; (TTBR0_EL1 ASIDs, nG=1 user pages, global TTBR1_EL1 kernel, TLBI ASIDE1)
;;;; + GIC-400 SGI/PPI/SPI:
;;;;   1. Cores 0..3 boot Secure EL3 (TZRAM) -> NS EL1h (DRAM) via PMC/CAR/FLOW/SB,
;;;;      with GICD_CTLR=3, GICC_CTLR=3, GICD_IGROUPR0..3, HCR_EL2.RW=1, SCR_EL3.RW|NS.
;;;;   2. Every core enables split Stage-1 MMU (4 KiB granule, T0SZ=T1SZ=25, AS=1
;;;;      for 16-bit ASIDs in TTBR0_EL1, A1=0) and jumps to high-VA kernel space
;;;;      via global TTBR1_EL1 (nG=0).
;;;;   3. Process A (ASID 1) and Process B (ASID 2) share the exact same user VAs:
;;;;      code at 0x0010_0000 (AP=11 RO executable, nG=1, PXN=1, UXN=0) and
;;;;      data at 0x0020_0000 (AP=01 EL0 RW, nG=1, PXN=1, UXN=1), backed by
;;;;      distinct physical pages (A: 0x8020/8021_0000, B: 0x8030/8031_0000).
;;;;   4. Core 0 executes EL0t Process A (ASID 1) -> SVC #0x11, switches TTBR0_EL1
;;;;      to Process B (ASID 2) without a full TLB flush -> SVC #0x22, confirms
;;;;      zero cross-process TLB aliasing, remaps Process A's L3 data page from
;;;;      0x8021_0000 to 0x8022_0000, issues TLBI ASIDE1 (ASID 1) + DSB ISH + ISB,
;;;;      and re-runs Process A (ASID 1) -> SVC #0x12 to verify the remapped PA.
;;;;   5. GIC-400 interrupts: Core 0 broadcasts SGI 5 to Cores 1..3 (waking from
;;;;      WFI), receives CNTP PPI 30, and receives T210 TMR1 SPI 0 (INTID 32).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-smp-asid-mmu-gic
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-smp-asid-mmu-gic)

(defconstant +all+ #xFFFFFFFF)

;; SoC MMIO physical bases
(defconstant +gicd+     #x50041000)
(defconstant +gicc+     #x50042000)
(defconstant +tmr+      #x60005000)
(defconstant +car+      #x60006000)
(defconstant +flow+     #x60007000)
(defconstant +sb+       #x6000C000)
(defconstant +pmc+      #x7000E400)
(defconstant +sysctr+   #x700F0000)
(defconstant +tzram+    #x7C010000)
(defconstant +tzram-s+  #x7C010100)

;; High-VA kernel offset (TTBR1_EL1 maps PA + 0xFFFFFF8000000000)
(defconstant +kva-off+  #xFFFFFF8000000000)

;; Kernel DRAM layout (PA)
(defconstant +el1-c0-pa+    #x80010000)
(defconstant +el1-sec-pa+   #x80010400)
(defconstant +vbar-pa+      #x80012000)
(defconstant +sp-el1-base+  #x80018000) ; per-core 0x1000 stack below SP
(defconstant +sp-el0-pa+    #x8001D000)
(defconstant +shared-pa+    #x80020000)

;; Kernel high VAs
(defconstant +el1-c0-va+    (+ +kva-off+ +el1-c0-pa+))
(defconstant +el1-sec-va+   (+ +kva-off+ +el1-sec-pa+))
(defconstant +vbar-va+      (+ +kva-off+ +vbar-pa+))
(defconstant +shared-va+    (+ +kva-off+ +shared-pa+))
(defconstant +gicd-va+      (+ +kva-off+ +gicd+))
(defconstant +gicc-va+      (+ +kva-off+ +gicc+))
(defconstant +tmr-va+       (+ +kva-off+ +tmr+))

;; Stage-1 page tables (4 KiB aligned in DRAM)
(defconstant +pt-k-l1+      #x80040000) ; TTBR1_EL1 L1 (global kernel)
(defconstant +pt-a-l1+      #x80041000) ; Proc A TTBR0_EL1 L1 (ASID 1)
(defconstant +pt-a-l2+      #x80042000) ; Proc A L2 (for L1[0])
(defconstant +pt-a-l3c+     #x80043000) ; Proc A L3 code (L2[0], idx 256)
(defconstant +pt-a-l3d+     #x80044000) ; Proc A L3 data (L2[1], idx 0)
(defconstant +pt-b-l1+      #x80045000) ; Proc B TTBR0_EL1 L1 (ASID 2)
(defconstant +pt-b-l2+      #x80046000) ; Proc B L2 (for L1[0])
(defconstant +pt-b-l3c+     #x80047000) ; Proc B L3 code (L2[0], idx 256)
(defconstant +pt-b-l3d+     #x80048000) ; Proc B L3 data (L2[1], idx 0)

;; Shared user VAs (identical across Process A and Process B!)
(defconstant +user-code-va+ #x00100000)
(defconstant +user-data-va+ #x00200000)

;; Distinct physical backing pages for Process A and Process B
(defconstant +pa-a-code+    #x80200000)
(defconstant +pa-a-data1+   #x80210000)
(defconstant +pa-a-data2+   #x80220000) ; remap target after TLBI ASIDE1
(defconstant +pa-b-code+    #x80300000)
(defconstant +pa-b-data+    #x80310000)

;; ASIDs and IRQs
(defconstant +asid-a+       1)
(defconstant +asid-b+       2)
(defconstant +sgi-id+       5)
(defconstant +ppi-cntp+     30)
(defconstant +spi-tmr1+     32) ; LIC IRQ 0 -> GIC INTID 32

;; Sentinels
(defconstant +a-init+       #x0000A000)
(defconstant +a-wrote+      #xAAAA0001)
(defconstant +a-remap-val+  #xAAAA0003)
(defconstant +b-init+       #x0000B000)
(defconstant +b-wrote+      #xBBBB0002)
(defconstant +done-c0+      #xCAFE0102)
(defconstant +done-base+    #xCAFE1000)

;; Shared mailbox offsets
(defconstant +mb-sec-ready+   #x00)
(defconstant +mb-sgi-acks+    #x04)
(defconstant +mb-ppi-cnt+     #x08)
(defconstant +mb-spi-cnt+     #x0C)
(defconstant +mb-mpidr+       #x10) ; +4*core (0..3)
(defconstant +mb-sgi-iar+     #x20) ; +4*core (0..3)
(defconstant +mb-ppi-iar+     #x30)
(defconstant +mb-spi-iar+     #x34)
(defconstant +mb-a-seen+      #x38)
(defconstant +mb-b-seen+      #x3C)
(defconstant +mb-a-remap+     #x40)
(defconstant +mb-a-svcs+      #x44)
(defconstant +mb-b-svcs+      #x48)
(defconstant +mb-sec-done+    #x4C)
(defconstant +mb-c0-done+     #x50)
(defconstant +mb-core-done+   #x54) ; +4*core (0..3)
(defconstant +mb-mmu-on+      #x70) ; +4*core (0..3)

;; TCR_EL1: T0SZ=25, T1SZ=25, TG0=4K(0), TG1=4K(2), A1=0(TTBR0), IPS=48b(5), AS=16b(1)
(defconstant +tcr-el1-val+
  (logior #x19 (ash #x19 16) (ash 2 30) (ash 5 32) (ash 1 36)))
;; MAIR_EL1: attr0 = Normal WB RA WA (#xFF), attr1 = Device-nGnRnE (#x04)
(defconstant +mair-el1-val+ #x04FF)

;; Descriptor helpers (ARMv8-A 4 KiB granule)
(defconstant +desc-block+   #x1)
(defconstant +desc-table+   #x3)
(defconstant +desc-page+    #x3)
(defconstant +desc-af+      (ash 1 10))
(defconstant +desc-ng+      (ash 1 11))
(defconstant +desc-sh-ish+  (ash 3 8))
(defconstant +desc-attr-dev+ (ash 1 2)) ; AttrIndx = 1
(defconstant +desc-ap-rw-u+ (ash 1 6))  ; AP=01: EL1/EL0 RW (implies PXN=1)
(defconstant +desc-ap-ro-u+ (ash 3 6))  ; AP=11: EL1/EL0 RO (executable)
(defconstant +desc-pxn+     (ash 1 53))
(defconstant +desc-uxn+     (ash 1 54))

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun r32 (pa) (soc-read32 pa))
(defun w32-mmio (pa v) (soc-write32 pa v +all+))
(defun w64-dram (pa v)
  (dev-dma-write32 pa (logand v +all+))
  (dev-dma-write32 (+ pa 4) (logand (ash v -32) +all+)))

;; Minimal AArch64 instruction encoders
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-strw-reg (rt rn rm)
  (logior #xB8206800 (ash rm 16) (ash rn 5) rt))
(defun a64-strx (rt rn off)
  (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw-reg (rt rn rm)
  (logior #xB8606800 (ash rm 16) (ash rn 5) rt))
(defun a64-mrs-mpidr (rt)      (logior #xD53800A0 rt))
(defun a64-mrs-sctlr-el1 (rt)  (logior #xD5381000 rt))
(defun a64-mrs-esr-el1 (rt)    (logior #xD5385200 rt))
(defun a64-msr-hcr-el2 (rt)    (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)    (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)   (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)    (logior #xD51E4020 rt))
(defun a64-msr-spsr-el1 (rt)   (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)    (logior #xD5184020 rt))
(defun a64-msr-sp-el0 (rt)     (logior #xD5184100 rt))
(defun a64-msr-vbar-el1 (rt)   (logior #xD518C000 rt))
(defun a64-msr-ttbr0-el1 (rt)  (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)  (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)    (logior #xD5182040 rt))
(defun a64-msr-mair-el1 (rt)   (logior #xD518A200 rt))
(defun a64-msr-sctlr-el1 (rt)  (logior #xD5181000 rt))
(defun a64-msr-cntp-tval (rt)  (logior #xD51BE200 rt))
(defun a64-msr-cntp-ctl (rt)   (logior #xD51BE220 rt))
(defun a64-tlbi-aside1 (rt)    (logior #xD5088740 rt))
(defun a64-mov-sp (rt)         (logior #x9100001F (ash rt 5)))
(defun a64-br (rn)             (logior #xD61F0000 (ash rn 5)))
(defun a64-svc (imm16)         (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-and-w-3 (rd rn)     (logior #x12000400 (ash rn 5) rd))
(defun a64-and-w-1 (rd rn)     (logior #x12000000 (ash rn 5) rd))
(defun a64-and-w-3ff (rd rn)   (logior #x12002400 (ash rn 5) rd))
(defun a64-and-w-ffff (rd rn)  (logior #x12003C00 (ash rn 5) rd))
(defun a64-lsl2 (rd rn)        (logior #x531E7400 (ash rn 5) rd))
(defun a64-lsl12 (rd rn)       (logior #x53144C00 (ash rn 5) rd))
(defun a64-add-reg (rd rn rm)  (logior #x8B000000 (ash rm 16) (ash rn 5) rd))
(defun a64-add-imm (rd rn i)   (logior #x11000000 (ash (logand i #xFFF) 10) (ash rn 5) rd))
(defun a64-orr-reg (rd rn rm)  (logior #x2A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmp-imm (rn i)      (logior #x7100001F (ash (logand i #xFFF) 10) (ash rn 5)))
(defun a64-ldxr (rt rn)        (logior #x885F7C00 (ash rn 5) rt))
(defun a64-stxr (rs rt rn)     (logior #x88007C00 (ash rs 16) (ash rn 5) rt))
(defun a64-cbz (rt off)        (logior #x34000000 (ash (logand off #x7FFFF) 5) rt))
(defun a64-cbnz (rt off)       (logior #x35000000 (ash (logand off #x7FFFF) 5) rt))
(defun a64-bcond (cond off)    (logior #x54000000 (ash (logand off #x7FFFF) 5) (logand cond #xF)))
(defun a64-b (off)             (logior #x14000000 (logand off #x3FFFFFF)))

(defconstant +insn-isb+     #xD5033FDF)
(defconstant +insn-dsb-ish+ #xD5033B9F)
(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-wfi+     #xD503207F)
(defconstant +insn-daifclr+ #xD50342FF)
(defconstant +insn-b-self+  #x14000000)

(defvar *emit-pc* 0)
(defvar *emit-dram-p* nil)

(defun emit-at (addr dram-p)
  (setq *emit-pc* addr *emit-dram-p* dram-p))

(defun emit (insn)
  (if *emit-dram-p*
      (dev-dma-write32 *emit-pc* insn)
      (w32-mmio *emit-pc* insn))
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-imm64 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (dotimes (i 3)
    (let* ((hw (+ i 1))
           (part (logand (ash val (* -16 hw)) #xFFFF)))
      (when (/= part 0)
        (emit (a64-movk rd part hw))))))

(defun emit-imm64-fixed (rd val)
  "Always emit 4 instructions (MOVZ + 3 MOVKs) so later patching never shifts offsets."
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (dotimes (i 3)
    (let ((hw (+ i 1)))
      (emit (a64-movk rd (logand (ash val (* -16 hw)) #xFFFF) hw)))))

(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (emit (a64-ldxr val-reg addr-reg))
  (emit (a64-add-imm val-reg val-reg 1))
  (emit (a64-stxr status-reg val-reg addr-reg))
  (emit (a64-cbnz status-reg -3)))

(defun emit-drop-ns-el1h (target-pa)
  (emit-imm32 15 #x80000000)           ; HCR_EL2.RW = 1
  (emit (a64-msr-hcr-el2 15))
  (emit-imm32 15 #x00000401)           ; SCR_EL3.RW=1 | NS=1
  (emit (a64-msr-scr-el3 15))
  (emit-imm32 15 #x000003C5)           ; SPSR_EL3 = EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 15))
  (emit-imm32 15 target-pa)
  (emit (a64-msr-elr-el3 15))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-enable-mmu (ttbr0-with-asid)
  (emit-imm64 15 +mair-el1-val+)
  (emit (a64-msr-mair-el1 15))
  (emit-imm64 15 +tcr-el1-val+)
  (emit (a64-msr-tcr-el1 15))
  (emit-imm64 15 +pt-k-l1+)
  (emit (a64-msr-ttbr1-el1 15))
  (emit-imm64 15 ttbr0-with-asid)
  (emit (a64-msr-ttbr0-el1 15))
  (emit +insn-isb+)
  (emit-imm32 15 #x00000001)           ; SCTLR_EL1.M = 1
  (emit (a64-msr-sctlr-el1 15))
  (emit +insn-isb+))

(defun emit-drop-el0 (entry-va sp-va)
  (emit-imm64 15 sp-va)
  (emit (a64-msr-sp-el0 15))
  (emit-imm32 15 #x000003C0)           ; SPSR_EL1 = EL0t, DAIF masked
  (emit (a64-msr-spsr-el1 15))
  (emit-imm64 15 entry-va)
  (emit (a64-msr-elr-el1 15))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun build-page-tables ()
  ;; Zero all 9 page table pages (4 KiB each)
  (dolist (pt (list +pt-k-l1+ +pt-a-l1+ +pt-a-l2+ +pt-a-l3c+ +pt-a-l3d+
                    +pt-b-l1+ +pt-b-l2+ +pt-b-l3c+ +pt-b-l3d+))
    (dotimes (i 1024)
      (dev-dma-write32 (+ pt (* i 4)) 0)))
  (let ((k-dev  (logior #x40000000 +desc-block+ +desc-attr-dev+ +desc-af+ +desc-pxn+ +desc-uxn+))
        (k-ram  (logior #x80000000 +desc-block+ +desc-sh-ish+ +desc-af+ +desc-uxn+))
        (u-code-a (logior +pa-a-code+  +desc-page+ +desc-sh-ish+ +desc-af+ +desc-ng+ +desc-ap-ro-u+ +desc-pxn+))
        (u-data-a (logior +pa-a-data1+ +desc-page+ +desc-sh-ish+ +desc-af+ +desc-ng+ +desc-ap-rw-u+ +desc-pxn+ +desc-uxn+))
        (u-code-b (logior +pa-b-code+  +desc-page+ +desc-sh-ish+ +desc-af+ +desc-ng+ +desc-ap-ro-u+ +desc-pxn+))
        (u-data-b (logior +pa-b-data+  +desc-page+ +desc-sh-ish+ +desc-af+ +desc-ng+ +desc-ap-rw-u+ +desc-pxn+ +desc-uxn+)))
    ;; Global kernel TTBR1_EL1 (nG=0)
    (w64-dram (+ +pt-k-l1+ 8)  k-dev)  ; 0xFFFFFF80_40000000 -> PA 0x40000000 (Device)
    (w64-dram (+ +pt-k-l1+ 16) k-ram)  ; 0xFFFFFF80_80000000 -> PA 0x80000000 (Normal)
    ;; Process A TTBR0_EL1 (ASID 1): L1[0] -> L2, L1[2] -> kernel-only identity DRAM for MMU-on trampoline
    (w64-dram (+ +pt-a-l1+ 0)  (logior +pt-a-l2+ +desc-table+))
    (w64-dram (+ +pt-a-l1+ 16) k-ram)
    (w64-dram (+ +pt-a-l2+ 0)  (logior +pt-a-l3c+ +desc-table+)) ; 0x00000000..0x001FFFFF
    (w64-dram (+ +pt-a-l2+ 8)  (logior +pt-a-l3d+ +desc-table+)) ; 0x00200000..0x003FFFFF
    (w64-dram (+ +pt-a-l3c+ (* 256 8)) u-code-a)                 ; VA 0x00100000 -> PA 0x80200000
    (w64-dram (+ +pt-a-l3d+ 0)         u-data-a)                 ; VA 0x00200000 -> PA 0x80210000
    ;; Process B TTBR0_EL1 (ASID 2): same user VAs, distinct physical pages!
    (w64-dram (+ +pt-b-l1+ 0)  (logior +pt-b-l2+ +desc-table+))
    (w64-dram (+ +pt-b-l1+ 16) k-ram)
    (w64-dram (+ +pt-b-l2+ 0)  (logior +pt-b-l3c+ +desc-table+))
    (w64-dram (+ +pt-b-l2+ 8)  (logior +pt-b-l3d+ +desc-table+))
    (w64-dram (+ +pt-b-l3c+ (* 256 8)) u-code-b)                 ; VA 0x00100000 -> PA 0x80300000
    (w64-dram (+ +pt-b-l3d+ 0)         u-data-b))                ; VA 0x00200000 -> PA 0x80310000
  ;; Seed initial user data sentinels
  (dev-dma-write32 +pa-a-data1+ +a-init+)
  (dev-dma-write32 +pa-a-data2+ +a-remap-val+)
  (dev-dma-write32 +pa-b-data+  +b-init+))

(defun emit-user-procs ()
  ;; Process A (PA 0x80200000, VA 0x00100000):
  ;;   x0 = mode (0=initial write+SVC #0x11, 1=read-only after remap+SVC #0x12)
  ;;   Reads w1 = [0x00200000], optionally writes +a-wrote+, SVC with w0=old
  (emit-at +pa-a-code+ t)
  (emit-imm64 1 +user-data-va+)
  (emit (a64-ldrw 2 1 0))              ; w2 = [0x200000]
  (let ((cbnz-pc *emit-pc*))
    (emit 0)                           ; placeholder: cbnz w0, mode1
    (emit-imm32 3 +a-wrote+)
    (emit (a64-strw 3 1 0))            ; [0x200000] = +a-wrote+
    (emit (a64-add-imm 0 2 0))         ; w0 = old value
    (emit (a64-svc #x11))
    (emit +insn-b-self+)
    (let ((mode1-pc *emit-pc*))
      (dev-dma-write32 cbnz-pc (a64-cbnz 0 (ash (- mode1-pc cbnz-pc) -2)))
      (emit (a64-add-imm 0 2 0))       ; w0 = remapped value
      (emit (a64-svc #x12))
      (emit +insn-b-self+)))
  ;; Process B (PA 0x80300000, VA 0x00100000):
  ;;   Reads w2 = [0x00200000], writes +b-wrote+, SVC #0x22 with w0=old
  (emit-at +pa-b-code+ t)
  (emit-imm64 1 +user-data-va+)
  (emit (a64-ldrw 2 1 0))
  (emit-imm32 3 +b-wrote+)
  (emit (a64-strw 3 1 0))
  (emit (a64-add-imm 0 2 0))
  (emit (a64-svc #x22))
  (emit +insn-b-self+))

(defun emit-core0-el3 ()
  (emit-at +tzram+ nil)
  ;; GIC-400 Distributor: EnableGrp0|EnableGrp1, all SGIs/PPIs/SPIs 0..95 Group 1
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 3)
  (emit (a64-strw 9 10 #x000))         ; GICD_CTLR = 3
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 10 #x080))         ; GICD_IGROUPR0 (banked CPU 0)
  (emit (a64-strw 9 10 #x084))         ; GICD_IGROUPR1
  (emit (a64-strw 9 10 #x088))         ; GICD_IGROUPR2
  ;; GIC-400 CPU interface: EnableGrp0|EnableGrp1, PMR=0xFF
  (emit-imm32 10 +gicc+)
  (emit-imm32 9 3)
  (emit (a64-strw 9 10 #x000))         ; GICC_CTLR = 3
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 10 #x004))         ; GICC_PMR = 0xFF
  ;; Stage secondary EL3 reset vector (SB_AA64_RESET_LOW/HIGH)
  (emit-imm32 11 +sb+)
  (emit-imm32 9 +tzram-s+)
  (emit (a64-strw 9 11 #x230))
  (emit-imm32 9 0)
  (emit (a64-strw 9 11 #x234))
  ;; Power on CE1 (9), CE2 (10), CE3 (11)
  (emit-imm32 12 +pmc+)
  (dolist (part '(9 10 11))
    (emit-imm32 9 (logior #x100 part))
    (emit (a64-strw 9 12 #x030)))
  ;; Release Cores 1..3 via CAR RST_CPUG_CMPLX_CLR
  (emit-imm32 13 +car+)
  (emit-imm32 9 (logior #xE (ash #xE 16)))
  (emit (a64-strw 9 13 #x454))
  (emit-drop-ns-el1h +el1-c0-pa+))

(defun emit-sec-el3 ()
  (emit-at +tzram-s+ nil)
  ;; Assign each secondary core's banked SGIs/PPIs to Group 1 before dropping to NS
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 10 #x080))         ; GICD_IGROUPR0 (banked CPU n)
  (emit-imm32 10 +gicc+)
  (emit-imm32 9 3)
  (emit (a64-strw 9 10 #x000))         ; GICC_CTLR = 3
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 10 #x004))         ; GICC_PMR = 0xFF
  (emit-drop-ns-el1h +el1-sec-pa+))

(defun emit-vbar (after-svc11-va after-svc22-va after-svc12-va)
  ;; +0x280: Current EL with SPx, IRQ (high VA)
  (emit-at (+ +vbar-pa+ #x280) t)
  (emit-imm64 10 +gicc-va+)
  (emit-imm64 11 +shared-va+)
  (emit (a64-ldrw 12 10 #x0C))         ; w12 = GICC_IAR
  (emit (a64-and-w-3ff 13 12))         ; w13 = INTID
  (emit (a64-mrs-mpidr 14))
  (emit (a64-and-w-3 14 14))           ; w14 = core id
  ;; if INTID == 5 (SGI 5)
  (emit (a64-cmp-imm 13 +sgi-id+))
  (let ((not-sgi *emit-pc*))
    (emit 0)
    (emit (a64-lsl2 15 14))
    (emit (a64-add-imm 15 15 +mb-sgi-iar+))
    (emit (a64-strw-reg 13 11 15))
    (emit (a64-add-imm 15 11 +mb-sgi-acks+))
    (emit-atomic-inc 15 16 17)
    (let ((to-eoi1 *emit-pc*))
      (emit 0)
      (let ((check-ppi *emit-pc*))
        (dev-dma-write32 not-sgi (a64-bcond 1 (ash (- check-ppi not-sgi) -2))) ; B.NE
        ;; if INTID == 30 (CNTP PPI 30)
        (emit (a64-cmp-imm 13 +ppi-cntp+))
        (let ((not-ppi *emit-pc*))
          (emit 0)
          (emit (a64-strw 13 11 +mb-ppi-iar+))
          (emit (a64-ldrw 16 11 +mb-ppi-cnt+))
          (emit (a64-add-imm 16 16 1))
          (emit (a64-strw 16 11 +mb-ppi-cnt+))
          (emit (a64-movz 16 0 0))
          (emit (a64-msr-cntp-ctl 16)) ; disable CNTP
          (let ((to-eoi2 *emit-pc*))
            (emit 0)
            (let ((check-spi *emit-pc*))
              (dev-dma-write32 not-ppi (a64-bcond 1 (ash (- check-spi not-ppi) -2)))
              ;; if INTID == 32 (TMR1 SPI 0)
              (emit (a64-cmp-imm 13 +spi-tmr1+))
              (let ((to-eoi3 *emit-pc*))
                (emit 0)
                (emit (a64-strw 13 11 +mb-spi-iar+))
                (emit (a64-ldrw 16 11 +mb-spi-cnt+))
                (emit (a64-add-imm 16 16 1))
                (emit (a64-strw 16 11 +mb-spi-cnt+))
                (emit-imm64 15 +tmr-va+)
                (emit-imm32 16 #x40000000) ; TMR1_PCR INTR_CLR
                (emit (a64-strw 16 15 #x04))
                (let ((eoi-pc *emit-pc*))
                  (dev-dma-write32 to-eoi1 (a64-b (ash (- eoi-pc to-eoi1) -2)))
                  (dev-dma-write32 to-eoi2 (a64-b (ash (- eoi-pc to-eoi2) -2)))
                  (dev-dma-write32 to-eoi3 (a64-bcond 1 (ash (- eoi-pc to-eoi3) -2)))
                  (emit (a64-strw 12 10 #x10)) ; GICC_EOIR
                  (emit +insn-eret+)))))))))

  ;; +0x400: Lower EL using AArch64, Synchronous (SVC from EL0t)
  (emit-at (+ +vbar-pa+ #x400) t)
  (emit-imm64 11 +shared-va+)
  (emit (a64-mrs-esr-el1 12))
  (emit (a64-and-w-ffff 12 12))        ; w12 = ISS
  ;; SVC #0x11 -> save proc A seen, jump after-svc11-va
  (emit (a64-cmp-imm 12 #x11))
  (let ((not-11 *emit-pc*))
    (emit 0)
    (emit (a64-strw 0 11 +mb-a-seen+))
    (emit (a64-ldrw 13 11 +mb-a-svcs+))
    (emit (a64-add-imm 13 13 1))
    (emit (a64-strw 13 11 +mb-a-svcs+))
    (emit-imm64 14 after-svc11-va)
    (emit (a64-br 14))
    (let ((chk-22 *emit-pc*))
      (dev-dma-write32 not-11 (a64-bcond 1 (ash (- chk-22 not-11) -2)))
      ;; SVC #0x22 -> save proc B seen, jump after-svc22-va
      (emit (a64-cmp-imm 12 #x22))
      (let ((not-22 *emit-pc*))
        (emit 0)
        (emit (a64-strw 0 11 +mb-b-seen+))
        (emit (a64-ldrw 13 11 +mb-b-svcs+))
        (emit (a64-add-imm 13 13 1))
        (emit (a64-strw 13 11 +mb-b-svcs+))
        (emit-imm64 14 after-svc22-va)
        (emit (a64-br 14))
        (let ((chk-12 *emit-pc*))
          (dev-dma-write32 not-22 (a64-bcond 1 (ash (- chk-12 not-22) -2)))
          ;; SVC #0x12 -> save proc A remap seen, jump after-svc12-va
          (emit (a64-cmp-imm 12 #x12))
          (let ((bad *emit-pc*))
            (emit 0)
            (emit (a64-strw 0 11 +mb-a-remap+))
            (emit (a64-ldrw 13 11 +mb-a-svcs+))
            (emit (a64-add-imm 13 13 1))
            (emit (a64-strw 13 11 +mb-a-svcs+))
            (emit-imm64 14 after-svc12-va)
            (emit (a64-br 14))
            (let ((hang *emit-pc*))
              (dev-dma-write32 bad (a64-bcond 1 (ash (- hang bad) -2)))
              (emit +insn-b-self+))))))))

(defun emit-core0-el1 ()
  (let ((after-svc11-va 0)
        (after-svc22-va 0)
        (after-svc12-va 0))
    (emit-at +el1-c0-pa+ t)
    ;; Set up SP_EL1 and enable split Stage-1 MMU with ASID 1 (Process A)
    (emit-imm64 15 (+ +kva-off+ +sp-el1-base+ #x1000))
    (emit (a64-mov-sp 15))
    (emit-enable-mmu (logior (ash +asid-a+ 48) +pt-a-l1+))
    ;; Jump into high-VA kernel space (TTBR1_EL1)
    (let ((br-fix *emit-pc*))
      (emit-imm64-fixed 15 0)
      (emit (a64-br 15))
      (let ((high-pa *emit-pc*))
        ;; Re-patch fixed 4-instruction imm64 with exact high VA
        (let ((high-va (+ +kva-off+ high-pa))
              (saved *emit-pc*))
          (setq *emit-pc* br-fix)
          (emit-imm64-fixed 15 high-va)
          (setq *emit-pc* saved))))
    ;; High-VA Core 0 kernel
    (emit-imm64 15 +vbar-va+)
    (emit (a64-msr-vbar-el1 15))
    (emit-imm64 3 +shared-va+)
    (emit-imm64 10 +gicd-va+)
    ;; Record MPIDR[0] and MMU_ON[0]
    (emit (a64-mrs-mpidr 5))
    (emit (a64-strw 5 3 +mb-mpidr+))
    (emit (a64-mrs-sctlr-el1 5))
    (emit (a64-and-w-1 5 5))
    (emit (a64-strw 5 3 +mb-mmu-on+))
    ;; Enable SGI 5, PPI 30, and SPI 0 (INTID 32, target Core 0) in GICD
    (emit-imm32 9 (logior (ash 1 +sgi-id+) (ash 1 +ppi-cntp+)))
    (emit (a64-strw 9 10 #x100))       ; GICD_ISENABLER0
    (emit-imm32 9 1)
    (emit (a64-strw 9 10 #x104))       ; GICD_ISENABLER1 (INTID 32)
    (emit-imm32 9 1)
    (emit (a64-strw 9 10 #x820))       ; GICD_ITARGETSR8 (INTID 32 -> CPU0)
    ;; Wait for all 3 secondaries to finish MMU init and signal ready
    (let ((wait-sec *emit-pc*))
      (emit (a64-ldrw 6 3 +mb-sec-ready+))
      (emit (a64-cmp-imm 6 3))
      (emit (a64-bcond 1 (ash (- wait-sec *emit-pc*) -2)))) ; B.NE
    ;; Phase 1: run EL0t Process A (ASID 1, mode=0) -> SVC #0x11
    (emit (a64-movz 0 0 0))
    (emit-drop-el0 +user-code-va+ +sp-el0-pa+)
    ;; Phase 2: switch TTBR0_EL1 to Process B (ASID 2) WITHOUT full TLB flush!
    (setq after-svc11-va (+ +kva-off+ *emit-pc*))
    (emit-imm64 15 (logior (ash +asid-b+ 48) +pt-b-l1+))
    (emit (a64-msr-ttbr0-el1 15))
    (emit +insn-isb+)
    (emit-drop-el0 +user-code-va+ +sp-el0-pa+)
    ;; Phase 3: remap Process A's L3 data entry (0x80210000 -> 0x80220000),
    ;; invalidate ASID 1 via TLBI ASIDE1, switch back to Process A (mode=1) -> SVC #0x12
    (setq after-svc22-va (+ +kva-off+ *emit-pc*))
    (emit-imm64 14 (+ +kva-off+ +pt-a-l3d+))
    (emit-imm64 15 (logior +pa-a-data2+ +desc-page+ +desc-sh-ish+ +desc-af+ +desc-ng+ +desc-ap-rw-u+ +desc-pxn+ +desc-uxn+))
    (emit (a64-strx 15 14 0))
    (emit +insn-dsb-ish+)
    (emit-imm64 15 (ash +asid-a+ 48))
    (emit (a64-tlbi-aside1 15))
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit-imm64 15 (logior (ash +asid-a+ 48) +pt-a-l1+))
    (emit (a64-msr-ttbr0-el1 15))
    (emit +insn-isb+)
    (emit (a64-movz 0 1 0))
    (emit-drop-el0 +user-code-va+ +sp-el0-pa+)
    ;; Phase 4: broadcast SGI 5 to Cores 1..3, wait for acks
    (setq after-svc12-va (+ +kva-off+ *emit-pc*))
    (emit-imm64 3 +shared-va+)
    (emit-imm64 10 +gicd-va+)
    (emit-imm32 9 (logior (ash #x0E 16) +sgi-id+))
    (emit (a64-strw 9 10 #xF00))       ; GICD_SGIR
    (let ((wait-sgi *emit-pc*))
      (emit (a64-ldrw 6 3 +mb-sgi-acks+))
      (emit (a64-cmp-imm 6 3))
      (emit (a64-bcond 1 (ash (- wait-sgi *emit-pc*) -2))))
    ;; Phase 5: arm CNTP (PPI 30) and wait until PPI handler increments +mb-ppi-cnt+
    (emit +insn-daifclr+)
    (emit-imm32 9 5)
    (emit (a64-msr-cntp-tval 9))
    (emit-imm32 9 1)
    (emit (a64-msr-cntp-ctl 9))
    (let ((wait-ppi *emit-pc*))
      (emit (a64-ldrw 6 3 +mb-ppi-cnt+))
      (emit (a64-cmp-imm 6 1))
      (let ((done-ppi *emit-pc*))
        (emit 0) ; placeholder B.EQ
        (emit +insn-wfi+)
        (emit (a64-b (ash (- wait-ppi *emit-pc*) -2)))
        (dev-dma-write32 done-ppi (a64-bcond 0 (ash (- *emit-pc* done-ppi) -2)))))
    ;; Phase 6: arm TMR1 (SPI 0 -> INTID 32) and wait until SPI handler increments +mb-spi-cnt+
    (emit-imm64 14 +tmr-va+)
    (emit-imm32 9 #x80000005)
    (emit (a64-strw 9 14 #x00))
    (let ((wait-spi *emit-pc*))
      (emit (a64-ldrw 6 3 +mb-spi-cnt+))
      (emit (a64-cmp-imm 6 1))
      (let ((done-spi *emit-pc*))
        (emit 0) ; placeholder B.EQ
        (emit +insn-wfi+)
        (emit (a64-b (ash (- wait-spi *emit-pc*) -2)))
        (dev-dma-write32 done-spi (a64-bcond 0 (ash (- *emit-pc* done-spi) -2)))))
    ;; Wait for all secondaries to write completion
    (let ((wait-done *emit-pc*))
      (emit (a64-ldrw 6 3 +mb-sec-done+))
      (emit (a64-cmp-imm 6 3))
      (emit (a64-bcond 1 (ash (- wait-done *emit-pc*) -2))))
    (emit-imm32 9 +done-base+)
    (emit (a64-strw 9 3 +mb-core-done+))
    (emit-imm32 9 +done-c0+)
    (emit (a64-strw 9 3 +mb-c0-done+))
    (emit +insn-b-self+)
    ;; Build VBAR with exact resolved continuation VAs
    (emit-vbar after-svc11-va after-svc22-va after-svc12-va)))

(defun emit-sec-el1 ()
  (emit-at +el1-sec-pa+ t)
  ;; Per-core SP_EL1 = +kva-off+ + +sp-el1-base+ + (core+1)*0x1000
  (emit (a64-mrs-mpidr 5))
  (emit (a64-and-w-3 5 5))
  (emit (a64-add-imm 6 5 1))
  (emit (a64-lsl12 6 6))
  (emit-imm64 7 (+ +kva-off+ +sp-el1-base+))
  (emit (a64-add-reg 6 7 6))
  (emit (a64-mov-sp 6))
  ;; Enable split Stage-1 MMU (TTBR1 global kernel, TTBR0 Process B ASID 2)
  (emit-enable-mmu (logior (ash +asid-b+ 48) +pt-b-l1+))
  ;; Jump into high-VA kernel space
  (let ((br-fix *emit-pc*))
    (emit-imm64-fixed 15 0)
    (emit (a64-br 15))
    (let ((high-pa *emit-pc*))
      (let ((high-va (+ +kva-off+ high-pa))
            (saved *emit-pc*))
        (setq *emit-pc* br-fix)
        (emit-imm64-fixed 15 high-va)
        (setq *emit-pc* saved))))
  ;; High-VA secondary kernel
  (emit-imm64 15 +vbar-va+)
  (emit (a64-msr-vbar-el1 15))
  (emit-imm64 3 +shared-va+)
  (emit (a64-mrs-mpidr 5))
  (emit (a64-and-w-3 6 5))             ; w6 = core id (1..3)
  (emit (a64-lsl2 7 6))                ; w7 = 4 * core id
  (emit (a64-add-imm 8 7 +mb-mpidr+))
  (emit (a64-strw-reg 5 3 8))
  (emit (a64-mrs-sctlr-el1 9))
  (emit (a64-and-w-1 9 9))
  (emit (a64-add-imm 8 7 +mb-mmu-on+))
  (emit (a64-strw-reg 9 3 8))
  ;; Secondary cores also enable SGI 5 in their banked GICD_ISENABLER0
  (emit-imm64 10 +gicd-va+)
  (emit-imm32 9 (logior (ash 1 +sgi-id+) (ash 1 +ppi-cntp+)))
  (emit (a64-strw 9 10 #x100))
  ;; Signal ready, unmask IRQ, park in WFI waiting for SGI 5
  (emit (a64-add-imm 8 3 +mb-sec-ready+))
  (emit-atomic-inc 8 9 10)
  (emit +insn-daifclr+)
  (emit +insn-wfi+)
  ;; After SGI 5 EOIR, mark core done and signal sec_done
  (emit-imm32 9 +done-base+)
  (emit (a64-orr-reg 9 9 6))
  (emit (a64-add-imm 8 7 +mb-core-done+))
  (emit (a64-strw-reg 9 3 8))
  (emit (a64-add-imm 8 3 +mb-sec-done+))
  (emit-atomic-inc 8 9 10)
  (emit +insn-b-self+))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  (w32-mmio +sysctr+ 1)
  (dotimes (i 64)
    (dev-dma-write32 (+ +shared-pa+ (* i 4)) 0))
  (build-page-tables)
  (emit-user-procs)
  (emit-core0-el3)
  (emit-sec-el3)
  (emit-core0-el1)
  (emit-sec-el1)

  ;; Power Core 0 partitions (CRAIL=0, C0NC=15, CE0=14) and release Core 0 at EL3
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ +flow+ #x040) 1)        ; FLOW_CTLR_RAM_REPAIR
  (w32-mmio (+ +sb+ #x230) +tzram+)    ; SB_AA64_RESET_LOW
  (w32-mmio (+ +sb+ #x234) 0)          ; SB_AA64_RESET_HIGH
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  ;; Step all 4 cores until completion or timeout
  (let ((steps 0))
    (loop while (and (< steps 6000)
                     (/= (dev-dma-read32 (+ +shared-pa+ +mb-c0-done+)) +done-c0+))
          do (soc-advance 1)
             (ccplex-step)
             (incf steps)))

  (check "all 4 cores online with Stage-1 MMU enabled (SCTLR_EL1.M=1)"
         (list (dev-dma-read32 (+ +shared-pa+ +mb-mmu-on+ 0))
               (dev-dma-read32 (+ +shared-pa+ +mb-mmu-on+ 4))
               (dev-dma-read32 (+ +shared-pa+ +mb-mmu-on+ 8))
               (dev-dma-read32 (+ +shared-pa+ +mb-mmu-on+ 12)))
         '(1 1 1 1))
  (check "all 4 cores reported distinct MPIDR_EL1 affinity IDs"
         (list (dev-dma-read32 (+ +shared-pa+ +mb-mpidr+ 0))
               (dev-dma-read32 (+ +shared-pa+ +mb-mpidr+ 4))
               (dev-dma-read32 (+ +shared-pa+ +mb-mpidr+ 8))
               (dev-dma-read32 (+ +shared-pa+ +mb-mpidr+ 12)))
         '(#x80000000 #x80000001 #x80000002 #x80000003))
  (check "Process A (ASID 1) and Process B (ASID 2) isolated at same user VA"
         (list (dev-dma-read32 (+ +shared-pa+ +mb-a-seen+))
               (dev-dma-read32 (+ +shared-pa+ +mb-b-seen+))
               (dev-dma-read32 +pa-a-data1+)
               (dev-dma-read32 +pa-b-data+))
         (list +a-init+ +b-init+ +a-wrote+ +b-wrote+))
  (check "TLBI ASIDE1 invalidated remapped Process A page without touching Process B"
         (list (dev-dma-read32 (+ +shared-pa+ +mb-a-remap+))
               (dev-dma-read32 (+ +shared-pa+ +mb-a-svcs+))
               (dev-dma-read32 (+ +shared-pa+ +mb-b-svcs+))
               (dev-dma-read32 +pa-b-data+))
         (list +a-remap-val+ 2 1 +b-wrote+))
  (check "GIC-400 delivered SGI 5 to Cores 1..3, CNTP PPI 30 and TMR1 SPI 0 to Core 0"
         (list (dev-dma-read32 (+ +shared-pa+ +mb-sgi-acks+))
               (dev-dma-read32 (+ +shared-pa+ +mb-sgi-iar+ 4))
               (dev-dma-read32 (+ +shared-pa+ +mb-sgi-iar+ 8))
               (dev-dma-read32 (+ +shared-pa+ +mb-sgi-iar+ 12))
               (dev-dma-read32 (+ +shared-pa+ +mb-ppi-cnt+))
               (dev-dma-read32 (+ +shared-pa+ +mb-ppi-iar+))
               (dev-dma-read32 (+ +shared-pa+ +mb-spi-cnt+))
               (dev-dma-read32 (+ +shared-pa+ +mb-spi-iar+)))
         '(3 5 5 5 1 30 1 32))
  (check "all 4 cores wrote completion markers after EL0t/ASID/GIC flow"
         (list (dev-dma-read32 (+ +shared-pa+ +mb-c0-done+))
               (dev-dma-read32 (+ +shared-pa+ +mb-core-done+ 0))
               (dev-dma-read32 (+ +shared-pa+ +mb-core-done+ 4))
               (dev-dma-read32 (+ +shared-pa+ +mb-core-done+ 8))
               (dev-dma-read32 (+ +shared-pa+ +mb-core-done+ 12)))
         (list +done-c0+ +done-base+ (+ +done-base+ 1) (+ +done-base+ 2) (+ +done-base+ 3)))
  (check "no unmapped SoC accesses" *soc-unmapped* 0)
  (format t "nx_ccplex_smp_asid_mmu_gic: all passed~%"))

(run-test)
