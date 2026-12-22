;;;; ccplex_horizon_l1_block_af_epd0.lisp - Slice 152: Horizon Kernel
;;;;   Live 1 GiB L1 Block Descriptor + TCR_EL1.EPD0 Translation-Disable +
;;;;   Access Flag (AF=0) Fault (DFSC=#x0B) Recovery.
;;;;   - Core 0 boots in Secure EL3 (TZRAM +tzram-c0+ = #x7C010000):
;;;;     - Configures HCR_EL2.RW=1, SCR_EL3=#x501, CNTFRQ_EL0=19200000.
;;;;     - ERETs to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Enables 4 KiB-granule split MMU (TTBR0 ASID=1 + TTBR1):
;;;;       - 1 GiB L1 block in TTBR0: VA #x40000000 -> PA #x80000000
;;;;         (L1[1] = #x80000F41, so EL0 VA #x40050000 maps to PA #x80050000).
;;;;       - EL0 L3 page #x00406000 -> PA #x80036000 with AF=0 (bit 10 cleared),
;;;;         seeded with #xAF001520.
;;;;       - Maps TTBR0's L3 table (+pt0-l3-lo+) in TTBR1 (#xFFFFFFFF80042000)
;;;;         so EL1's sync handler can set AF=1 + TLBI VAE1 + ERET retry.
;;;;     - Tests TCR_EL1.EPD0=1 (bit 7): sets EPD0=1 + ISB, runs AT S1E0R
;;;;       #x40050000 -> PAR_EL1.F=1, FST=#x04 (#x0809); then clears EPD0=0 +
;;;;       ISB, re-runs AT S1E0R #x40050000 -> PAR_EL1.F=0, PA=#x80050000.
;;;;     - Drops to NS EL0t (SPSR_EL1=0, SP_EL0, TPIDRRO_EL0=#xC0001520).
;;;;   - NS EL0t:
;;;;     - Reads & writes through the 1 GiB L1 block at VA #x40050000
;;;;       (writes #x1520B10C to PA #x80050000).
;;;;     - Reads #x00406000 (initially AF=0) -> triggers EC=#x24, DFSC=#x0B ->
;;;;       EL1 sets AF=1 + TLBI VAE1 + ERET retry -> EL0 reads #xAF001520.
;;;;     - Invokes SVC #1, writes #xD1520000, and parks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+             #xFFFFFFFF)
(defconstant +car+             #x60006000)
(defconstant +flow+            #x60007000)
(defconstant +sb+              #x6000C000)
(defconstant +pmc-base+        #x7000E400)

;; TZRAM layout (Secure EL3)
(defconstant +tzram-c0+        #x7C010000)
(defconstant +sp-el3-c0+       #x7C013000)

;; Physical DRAM layout (EL1 code shares 4 KiB page #x80010000, slot #x10)
(defconstant +el1-boot-pa+     #x80010000)
(defconstant +el1-high-pa+     #x80010400)
(defconstant +el1-sync-pa+     #x80010800)
(defconstant +vbar-el1-pa+     #x80014000)
(defconstant +sp-el1-pa+       #x80016800)
(defconstant +shared-pa+       #x80020000)

;; EL0 backing physical pages & 1 GiB L1 block base
(defconstant +el0-code-pa+     #x80032000)
(defconstant +el0-stk-pa+      #x80034000)
(defconstant +el0-af-pa+       #x80036000)
(defconstant +el0-l1-blk-pa+   #x80000000)
(defconstant +el0-l1-off+      #x00050000)
(defconstant +el0-l1-off-pa+   (+ +el0-l1-blk-pa+ +el0-l1-off+))

;; Split Stage-1 MMU page tables (4 KiB granule, T0SZ=25, T1SZ=25, AS=0)
(defconstant +pt0-l1+          #x80040000)
(defconstant +pt0-l2-lo+       #x80041000)
(defconstant +pt0-l3-lo+       #x80042000)
(defconstant +pt0-l2-id+       #x80043000)
(defconstant +pt0-l3-id+       #x80044000)
(defconstant +pt1-l1+          #x80060000)
(defconstant +pt1-l2+          #x80061000)
(defconstant +pt1-l3+          #x80062000)
(defconstant +ttbr0-asid1+     #x0001000080040000)

;; Virtual addresses
;;   EL1 TTBR1 maps +pt0-l3-lo+ at +va-pt0-l3-lo+ so EL1 can flip AF=1.
(defconstant +va-el1-high+     #xFFFFFFFF80010400)
(defconstant +va-el1-sync+     #xFFFFFFFF80010800)
(defconstant +va-vbar-el1+     #xFFFFFFFF80014000)
(defconstant +va-sp-el1+       #xFFFFFFFF80016800)
(defconstant +va-shared+       #xFFFFFFFF80020000)
(defconstant +va-pt0-l3-lo+    #xFFFFFFFF80042000)

(defconstant +va-el0-code+     #x0000000000402000)
(defconstant +va-el0-sp+       #x0000000000404F00)
(defconstant +va-el0-shared+   #x0000000000405000)
(defconstant +va-el0-af+       #x0000000000406000)
(defconstant +va-el0-l1-off+   #x0000000040050000)

;; Page-table descriptor attributes (4 KiB granule, SH=3 IS)
;;   +pbe-el0-rw-ng+     (#xF41): L1 block (bits[1:0]=01), AP=01 (EL0 RW), AF=1, nG=1
;;   +pte-el0-rw-ng+     (#xF43): L3 page  (bits[1:0]=11), AP=01 (EL0 RW), AF=1, nG=1
;;   +pte-el0-rw-ng-af0+ (#xB43): L3 page  (bits[1:0]=11), AP=01 (EL0 RW), AF=0, nG=1
(defconstant +pte-table+         #x003)
(defconstant +pte-el1-rw+        #x703)
(defconstant +pte-el1-ro+        #x783)
(defconstant +pbe-el0-rw-ng+     #xF41)
(defconstant +pte-el0-rw-ng+     #xF43)
(defconstant +pte-el0-rw-ng-af0+ #xB43)

;; System register constants (TCR_EL1: T1SZ=25, TG1=4K, T0SZ=25, TG0=4K)
(defconstant +cntfrq-19m2+     19200000)
(defconstant +tcr-val+         #x0000000080190019)
(defconstant +tcr-val-epd0+    #x0000000080190099) ; bit 7 (EPD0=1)
(defconstant +mair-val+        #x00000000000000FF)
(defconstant +sctlr-on+        #x00001005) ; M=1 | C=1 | I=1
(defconstant +scr-el3-ns+      #x00000501) ; RW=1 | HCE=1 | NS=1
(defconstant +hcr-el2-rw+      #x80000000)
(defconstant +spsr-el1h+       #x000003C5)
(defconstant +spsr-el0t+       #x00000000)

;; Expected PAR_EL1 values (RES1 bit 11; on hit: NS=1, SH=3, Attr=#xFF)
(defconstant +par-epd0-fault+  #x0000000000000809) ; F=1, FST=#x04
(defconstant +par-l1-blk-hit+  #xFF00000080050B80) ; PA=#x80050000

;; Test values & sentinels
(defconstant +l1-blk-seed+     #x1520A000)
(defconstant +l1-blk-new+      #x1520B10C)
(defconstant +af-seed+         #xAF001520)
(defconstant +tpidrro-tag+     #xC0001520)
(defconstant +done-mark+       #xD1520000)
(defconstant +fail-mark+       #xBAD15200)

;; Shared RAM mailbox offsets at +shared-pa+ / +va-shared+ / +va-el0-shared+
(defconstant +off-el3-cur+       #x00)
(defconstant +off-el1-cur+       #x04)
(defconstant +off-el0-cur+       #x08)
(defconstant +off-el0-tpidrro+   #x0C)
(defconstant +off-par-epd0-on+   #x10) ; u64 (EPD0=1 -> F=1, FST=#x04)
(defconstant +off-par-epd0-off+  #x18) ; u64 (EPD0=0 -> F=0, PA=#x80050000)
(defconstant +off-l1-blk-rd+     #x20)
(defconstant +off-af-rd+         #x24)
(defconstant +off-af-fault-cnt+  #x28)
(defconstant +off-af-fault-esr+  #x2C)
(defconstant +off-af-fault-far+  #x30) ; u64
(defconstant +off-svc-cnt+       #x38)
(defconstant +off-svc-esr+       #x3C)
(defconstant +off-svc-ret+       #x40)
(defconstant +off-fault-cnt+     #x44)
(defconstant +off-fault-esr+     #x48)
(defconstant +off-done+          #x4C)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

(defun r64 (pa)
  (declare (type u64 pa))
  (logior (r32 pa) (ash (r32 (+ pa 4)) 32)))

(defun w64 (pa v)
  (declare (type u64 pa v))
  (w32 pa (logand v +all+))
  (w32 (+ pa 4) (logand (ash v -32) +all+)))

;; Minimal AArch64 instruction encoders
(defun a64-movz (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp (rt)
  (declare (type u32 rt))
  (logior #x9100001F (ash rt 5)))
(defun a64-addw-imm (rd rn imm)
  (declare (type u32 rd rn imm))
  (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-andw-3f (rd rn)
  (declare (type u32 rd rn))
  (logior #x12001400 (ash rn 5) rd))
(defun a64-orrx (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-lsr-w-26 (rd rn)
  (declare (type u32 rd rn))
  (logior #x531A7C00 (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)
  (declare (type u32 rn imm))
  (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-b (off-words)
  (declare (type integer off-words))
  (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)
  (declare (type integer off-words))
  (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-br (rn)
  (declare (type u32 rn))
  (logior #xD61F0000 (ash rn 5)))
(defun a64-svc (imm16)
  (declare (type u32 imm16))
  (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-strx (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-ldrx (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xF9400000 (ash (ash off -3) 10) (ash rn 5) rt))

(defun a64-msr-cntfrq-el0 (rt)   (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-msr-tpidrro-el0 (rt)  (declare (type u32 rt)) (logior #xD51BD060 rt))
(defun a64-mrs-tpidrro-el0 (rt)  (declare (type u32 rt)) (logior #xD53BD060 rt))
(defun a64-mrs-currentel (rt)    (declare (type u32 rt)) (logior #xD5384240 rt))
(defun a64-msr-sp-el0 (rt)       (declare (type u32 rt)) (logior #xD5184100 rt))

(defun a64-msr-scr-el3 (rt)      (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)      (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-msr-hcr-el2 (rt)      (declare (type u32 rt)) (logior #xD51C1100 rt))

(defun a64-msr-vbar-el1 (rt)     (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-spsr-el1 (rt)     (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)      (declare (type u32 rt)) (logior #xD5184020 rt))
(defun a64-mrs-esr-el1 (rt)      (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-mrs-far-el1 (rt)      (declare (type u32 rt)) (logior #xD5386000 rt))
(defun a64-mrs-par-el1 (rt)      (declare (type u32 rt)) (logior #xD5387400 rt))
(defun a64-msr-mair-el1 (rt)     (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)    (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)    (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)      (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)    (declare (type u32 rt)) (logior #xD5181000 rt))

(defun a64-at-s1e0r (rt)         (declare (type u32 rt)) (logior #xD5087840 rt))
(defun a64-tlbi-vae1 (rt)        (declare (type u32 rt)) (logior #xD5088720 rt))

(defconstant +insn-wfi+     #xD503207F)
(defconstant +insn-dsb-ish+ #xD5033B9F)
(defconstant +insn-isb+     #xD5033FDF)
(defconstant +insn-eret+    #xD69F03E0)

(defparameter *emit-pc* 0)

(defun emit-at (addr)
  (declare (type u64 addr))
  (setq *emit-pc* addr))

(defun emit (insn)
  (declare (type u32 insn))
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (declare (type u32 rd val))
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (declare (type u32 hi))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-imm64 (rd val)
  (declare (type u32 rd) (type u64 val))
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((w1 (logand (ash val -16) #xFFFF))
        (w2 (logand (ash val -32) #xFFFF))
        (w3 (logand (ash val -48) #xFFFF)))
    (declare (type u32 w1 w2 w3))
    (when (/= w1 0) (emit (a64-movk rd w1 1)))
    (when (/= w2 0) (emit (a64-movk rd w2 2)))
    (when (/= w3 0) (emit (a64-movk rd w3 3)))))

(defun patch-b-ne (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b-ne (ash (- target-pa branch-pa) -2))))

(defun emit-fault-park (shared-va esr-insn)
  (declare (type u64 shared-va) (type u32 esr-insn))
  (emit-imm64 10 shared-va)
  (emit (a64-ldrw 11 10 +off-fault-cnt+))
  (emit (a64-addw-imm 11 11 1))
  (emit (a64-strw 11 10 +off-fault-cnt+))
  (emit esr-insn)
  (emit (a64-strw 11 10 +off-fault-esr+))
  (emit +insn-dsb-ish+)
  (emit +insn-wfi+)
  (emit (a64-b -1)))

(defun build-page-tables ()
  (dotimes (i 512)
    (declare (type u32 i))
    (w64 (+ +pt0-l1+    (* i 8)) 0)
    (w64 (+ +pt0-l2-lo+ (* i 8)) 0)
    (w64 (+ +pt0-l3-lo+ (* i 8)) 0)
    (w64 (+ +pt0-l2-id+ (* i 8)) 0)
    (w64 (+ +pt0-l3-id+ (* i 8)) 0)
    (w64 (+ +pt1-l1+    (* i 8)) 0)
    (w64 (+ +pt1-l2+    (* i 8)) 0)
    (w64 (+ +pt1-l3+    (* i 8)) 0))
  ;; TTBR0_EL1 (ASID=1): EL0 code, stack, shared, AF=0 page, and 1 GiB L1 block
  (w64 (+ +pt0-l1+    (* 0 8))    (logior +pt0-l2-lo+     +pte-table+))
  (w64 (+ +pt0-l1+    (* 1 8))    (logior +el0-l1-blk-pa+ +pbe-el0-rw-ng+))
  (w64 (+ +pt0-l2-lo+ (* 2 8))    (logior +pt0-l3-lo+     +pte-table+))
  (w64 (+ +pt0-l3-lo+ (* 2 8))    (logior +el0-code-pa+   +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 4 8))    (logior +el0-stk-pa+    +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 5 8))    (logior +shared-pa+     +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 6 8))    (logior +el0-af-pa+     +pte-el0-rw-ng-af0+))
  ;; Identity stub for enabling MMU
  (w64 (+ +pt0-l1+    (* 2 8))    (logior +pt0-l2-id+   +pte-table+))
  (w64 (+ +pt0-l2-id+ (* 0 8))    (logior +pt0-l3-id+   +pte-table+))
  (w64 (+ +pt0-l3-id+ (* #x10 8)) (logior +el1-boot-pa+ +pte-el1-ro+))
  ;; TTBR1_EL1 (T1SZ=25): kernel high VA #xFFFFFFFF_80000000 is L1[#x1FE]
  (w64 (+ +pt1-l1+ (* #x1FE 8)) (logior +pt1-l2+      +pte-table+))
  (w64 (+ +pt1-l2+ (* 0 8))     (logior +pt1-l3+      +pte-table+))
  (w64 (+ +pt1-l3+ (* #x10 8))  (logior +el1-boot-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x14 8))  (logior +vbar-el1-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x16 8))  (logior #x80016000    +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x20 8))  (logior +shared-pa+   +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x42 8))  (logior +pt0-l3-lo+   +pte-el1-rw+)))

(defun emit-el3 ()
  (emit-at +tzram-c0+)
  (emit-imm32 10 +sp-el3-c0+)
  (emit (a64-mov-sp 10))
  (emit (a64-mrs-currentel 10))
  (emit-imm32 23 +shared-pa+)
  (emit (a64-strw 10 23 +off-el3-cur+))

  ;; Configure timer, HCR_EL2.RW=1, SCR_EL3=#x501, and ERET to NS EL1h
  (emit-imm32 10 +cntfrq-19m2+)
  (emit (a64-msr-cntfrq-el0 10))
  (emit-imm32 10 +hcr-el2-rw+)
  (emit (a64-msr-hcr-el2 10))
  (emit-imm32 10 +scr-el3-ns+)
  (emit (a64-msr-scr-el3 10))
  (emit-imm32 10 +spsr-el1h+)
  (emit (a64-msr-spsr-el3 10))
  (emit-imm32 10 +el1-boot-pa+)
  (emit (a64-msr-elr-el3 10))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-el1 ()
  ;; Identity boot stub: record CurrentEL, enable split MMU
  (emit-at +el1-boot-pa+)
  (emit (a64-mrs-currentel 10))
  (emit-imm32 11 +shared-pa+)
  (emit (a64-strw 10 11 +off-el1-cur+))
  (emit-imm64 0 +mair-val+)
  (emit (a64-msr-mair-el1 0))
  (emit-imm64 0 +tcr-val+)
  (emit (a64-msr-tcr-el1 0))
  (emit-imm64 0 +ttbr0-asid1+)
  (emit (a64-msr-ttbr0-el1 0))
  (emit-imm64 0 +pt1-l1+)
  (emit (a64-msr-ttbr1-el1 0))
  (emit +insn-isb+)
  (emit-imm32 0 +sctlr-on+)
  (emit (a64-msr-sctlr-el1 0))
  (emit +insn-isb+)
  (emit-imm64 5 +va-el1-high+)
  (emit (a64-br 5))

  ;; High-VA EL1h setup: install VBAR_EL1/SP_EL1, test EPD0=1/0 with AT S1E0R, drop to EL0t
  (emit-at +el1-high-pa+)
  (emit-imm64 10 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 10))
  (emit-imm64 10 +va-sp-el1+)
  (emit (a64-mov-sp 10))
  (emit-imm64 12 +va-shared+)

  ;; EPD0=1: TTBR0 walks disabled -> AT S1E0R #x40050000 fails with F=1, FST=#x04
  (emit-imm64 10 +tcr-val-epd0+)
  (emit (a64-msr-tcr-el1 10))
  (emit +insn-isb+)
  (emit-imm64 10 +va-el0-l1-off+)
  (emit (a64-at-s1e0r 10))
  (emit +insn-isb+)
  (emit (a64-mrs-par-el1 11))
  (emit (a64-strx 11 12 +off-par-epd0-on+))

  ;; EPD0=0: TTBR0 walks enabled -> AT S1E0R #x40050000 hits PA #x80050000
  (emit-imm64 10 +tcr-val+)
  (emit (a64-msr-tcr-el1 10))
  (emit +insn-isb+)
  (emit-imm64 10 +va-el0-l1-off+)
  (emit (a64-at-s1e0r 10))
  (emit +insn-isb+)
  (emit (a64-mrs-par-el1 11))
  (emit (a64-strx 11 12 +off-par-epd0-off+))

  (emit-imm64 10 +va-el0-sp+)
  (emit (a64-msr-sp-el0 10))
  (emit-imm32 10 +tpidrro-tag+)
  (emit (a64-msr-tpidrro-el0 10))
  (emit-imm32 10 +spsr-el0t+)
  (emit (a64-msr-spsr-el1 10))
  (emit-imm64 10 +va-el0-code+)
  (emit (a64-msr-elr-el1 10))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; VBAR_EL1: slot 8 (+0x400) -> sync handler; all others fault-park
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el1-pa+ (* slot #x80)))
    (if (= slot 8)
        (progn
          (emit-imm64 10 +va-el1-sync+)
          (emit (a64-br 10)))
        (emit-fault-park +va-shared+ (a64-mrs-esr-el1 11))))

  ;; High-VA EL1 synchronous handler (never unmask IRQ before ERET)
  (emit-at +el1-sync-pa+)
  (let ((b-not-svc 0) (b-not-dabort 0) (b-not-af 0))
    (declare (type u64 b-not-svc b-not-dabort b-not-af))
    (emit (a64-mrs-esr-el1 10))
    (emit-imm64 12 +va-shared+)
    (emit (a64-lsr-w-26 11 10))
    (emit (a64-cmp-w-imm 11 #x15))
    (setq b-not-svc *emit-pc*)
    (emit (a64-b-ne 0))
    ;; SVC #1 handler
    (emit (a64-strw 10 12 +off-svc-esr+))
    (emit (a64-ldrw 13 12 +off-svc-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-svc-cnt+))
    (emit-imm32 0 0)
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit +insn-eret+)

    ;; Check EC == #x24 (EL0 Data Abort) and DFSC == #x0B (AF fault level 3)
    (patch-b-ne b-not-svc *emit-pc*)
    (emit (a64-cmp-w-imm 11 #x24))
    (setq b-not-dabort *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-andw-3f 11 10))
    (emit (a64-cmp-w-imm 11 #x0B))
    (setq b-not-af *emit-pc*)
    (emit (a64-b-ne 0))
    ;; Access Flag fault recovery: record fault, set AF=1 in L3[6], TLBI VAE1, ERET retry
    (emit (a64-strw 10 12 +off-af-fault-esr+))
    (emit (a64-mrs-far-el1 14))
    (emit (a64-strx 14 12 +off-af-fault-far+))
    (emit (a64-ldrw 13 12 +off-af-fault-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-af-fault-cnt+))
    (emit-imm64 13 +va-pt0-l3-lo+)
    (emit (a64-ldrx 14 13 #x30))
    (emit-imm32 15 #x400)
    (emit (a64-orrx 14 14 15))
    (emit (a64-strx 14 13 #x30))
    (emit +insn-dsb-ish+)
    (emit-imm64 15 (ash +va-el0-af+ -12))
    (emit (a64-tlbi-vae1 15))
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit +insn-eret+)

    ;; Unexpected fault
    (patch-b-ne b-not-dabort *emit-pc*)
    (patch-b-ne b-not-af *emit-pc*)
    (emit-fault-park +va-shared+ (a64-mrs-esr-el1 11))))

(defun emit-el0 ()
  ;; Seed 1 GiB L1 block target and AF=0 page
  (w32 +el0-l1-off-pa+ +l1-blk-seed+)
  (w32 +el0-af-pa+     +af-seed+)

  ;; x19 holds +va-el0-shared+ (preserved across sync handler)
  (emit-at +el0-code-pa+)
  (let ((b-fail 0))
    (declare (type u64 b-fail))
    (emit-imm64 19 +va-el0-shared+)
    (emit-imm32 10 0)
    (emit (a64-strw 10 19 +off-el0-cur+))
    (emit (a64-mrs-tpidrro-el0 10))
    (emit (a64-strw 10 19 +off-el0-tpidrro+))

    ;; Read/write through the 1 GiB L1 block at VA #x40050000 -> PA #x80050000
    (emit-imm64 20 +va-el0-l1-off+)
    (emit (a64-ldrw 10 20 0))
    (emit (a64-strw 10 19 +off-l1-blk-rd+))
    (emit-imm32 10 +l1-blk-new+)
    (emit (a64-strw 10 20 0))

    ;; Read #x00406000 (initially AF=0 -> triggers DFSC=#x0B -> EL1 sets AF=1 & retries)
    (emit-imm64 20 +va-el0-af+)
    (emit (a64-ldrw 10 20 0))
    (emit (a64-strw 10 19 +off-af-rd+))

    ;; SVC #1 -> expect x0 == 0
    (emit (a64-svc 1))
    (emit (a64-strw 0 19 +off-svc-ret+))
    (emit (a64-cmp-w-imm 0 0))
    (setq b-fail *emit-pc*)
    (emit (a64-b-ne 0))

    ;; Success marker and park
    (emit-imm32 10 +done-mark+)
    (emit (a64-strw 10 19 +off-done+))
    (emit (a64-b 0))

    ;; Failure marker and park
    (patch-b-ne b-fail *emit-pc*)
    (emit-imm32 10 +fail-mark+)
    (emit (a64-strw 10 19 +off-done+))
    (emit (a64-b 0))))

(defun test-horizon-l1-block-af-epd0 ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  (dotimes (i 64)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0))
  (build-page-tables)
  (emit-el3)
  (emit-el1)
  (emit-el0)

  ;; Power on Core 0 at +tzram-c0+ (Secure EL3: CRAIL=0, C0NC=15, CE0=14)
  (w32 (+ +pmc-base+ #x30) (logior #x100 0))
  (w32 (+ +pmc-base+ #x30) (logior #x100 15))
  (w32 (+ +pmc-base+ #x30) (logior #x100 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram-c0+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 12000)
                     (= (r32 (+ +shared-pa+ +off-done+)) 0))
          do (ccplex-step)
             (setq steps (+ steps 1))))

  (check "completion marker (+done-mark+)"
         (r32 (+ +shared-pa+ +off-done+)) +done-mark+)
  (check "privilege levels visited (EL3=12, EL1=4, EL0=0)"
         (list (r32 (+ +shared-pa+ +off-el3-cur+))
               (r32 (+ +shared-pa+ +off-el1-cur+))
               (r32 (+ +shared-pa+ +off-el0-cur+)))
         '(12 4 0))
  (check "EL0 TPIDRRO_EL0 (#xC0001520)"
         (r32 (+ +shared-pa+ +off-el0-tpidrro+)) +tpidrro-tag+)
  (check "TCR_EL1.EPD0=1 fault (F=1, FST=#x04) and EPD0=0 hit (PA=#x80050000)"
         (list (r64 (+ +shared-pa+ +off-par-epd0-on+))
               (r64 (+ +shared-pa+ +off-par-epd0-off+)))
         (list +par-epd0-fault+ +par-l1-blk-hit+))
  (check "EL0 1 GiB L1 block RW #x40050000 -> PA #x80050000"
         (list (r32 (+ +shared-pa+ +off-l1-blk-rd+))
               (r32 +el0-l1-off-pa+))
         (list +l1-blk-seed+ +l1-blk-new+))
  (check "AF=0 fault recovery (cnt=1, EC=#x24, DFSC=#x0B, FAR=#x00406000, rd=#xAF001520)"
         (list (r32 (+ +shared-pa+ +off-af-fault-cnt+))
               (ash (r32 (+ +shared-pa+ +off-af-fault-esr+)) -26)
               (logand (r32 (+ +shared-pa+ +off-af-fault-esr+)) #x3F)
               (r64 (+ +shared-pa+ +off-af-fault-far+))
               (r32 (+ +shared-pa+ +off-af-rd+)))
         (list 1 #x24 #x0B +va-el0-af+ +af-seed+))
  (check "SVC #1 dispatch (EC=#x15, svc-cnt=1, ret=0)"
         (list (r32 (+ +shared-pa+ +off-svc-cnt+))
               (ash (r32 (+ +shared-pa+ +off-svc-esr+)) -26)
               (r32 (+ +shared-pa+ +off-svc-ret+)))
         '(1 #x15 0))
  (check "zero unexpected faults"
         (list (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-l1-block-af-epd0)
(format t "nx_ccplex_horizon_l1_block_af_epd0: all passed~%")
