;;;; ccplex_horizon_vmalle1_mair_epd1.lisp - Slice 153: Horizon Kernel
;;;;   Live TCR_EL1.EPD1 Translation-Disable + TLBI VMALLE1 Full Flush +
;;;;   MAIR_EL1 Device vs Normal Memory Attributes (PAR_EL1.ATTR).
;;;;   - Core 0 boots in Secure EL3 (TZRAM +tzram-c0+ = #x7C010000):
;;;;     - Configures HCR_EL2.RW=1, SCR_EL3=#x501, CNTFRQ_EL0=19200000.
;;;;     - ERETs to NS EL1h.
;;;;   - NS EL1h (low-VA identity stub, before jumping to TTBR1 high VA):
;;;;     - Configures MAIR_EL1 = #x00000000044400FF:
;;;;       Attr0=#xFF (Normal WBWA), Attr1=#x00 (Device-nGnRnE),
;;;;       Attr2=#x44 (Normal NC),   Attr3=#x04 (Device-nGnRE).
;;;;     - Enables split MMU with TCR_EL1.EPD1=1 (bit 23):
;;;;       AT S1E1R #xFFFFFFFF8003F000 -> PAR_EL1.F=1, FST=#x04 (#x0809).
;;;;     - Clears TCR_EL1.EPD1=0 + ISB:
;;;;       AT S1E1R #xFFFFFFFF8003F000 -> PAR_EL1.F=0, PA=#x8003F000.
;;;;     - Keeps both PAR_EL1 results in x13/x14 and jumps to +va-el1-high+.
;;;;   - NS EL1h (high VA):
;;;;     - Stores EPD1 PAR_EL1 results to shared mailbox.
;;;;     - Runs AT S1E0R on 4 EL0 pages (#x00406000..#x00409000, AttrIndx=0..3,
;;;;       all nG=1, EL0 RW, unique TLB slots #x06..#x09) -> verifies
;;;;       PAR_EL1[63:56] = (#xFF #x00 #x44 #x04) and warms their TLB slots.
;;;;     - Remaps L3[6] (#x00406000) and L3[7] (#x00407000) to new physical
;;;;       pages seeded with #x15301111 and #x15302222 via +va-pt0-l3-lo+,
;;;;       then executes TLBI VMALLE1 (#xD508871F) + DSB ISH + ISB.
;;;;     - Drops to NS EL0t (SPSR_EL1=0, SP_EL0, TPIDRRO_EL0=#xC0001530).
;;;;   - NS EL0t:
;;;;     - Reads #x00406000 (#x15301111) and #x00407000 (#x15302222), proving
;;;;       TLBI VMALLE1 invalidated the stale cached TLB entries.
;;;;     - Invokes SVC #1, writes #xD1530000, and parks.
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

;; EL0 backing physical pages & uncached TTBR1 probe page
(defconstant +el0-code-pa+     #x80032000)
(defconstant +el0-stk-pa+      #x80034000)
(defconstant +el0-m0-pa+       #x80036000)
(defconstant +el0-m1-pa+       #x80037000)
(defconstant +el0-m2-pa+       #x80038000)
(defconstant +el0-m3-pa+       #x80039000)
(defconstant +el0-m0-new-pa+   #x8003A000)
(defconstant +el0-m1-new-pa+   #x8003B000)
(defconstant +epd1-pa+         #x8003F000)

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
;;   EL1 TTBR1 maps +pt0-l3-lo+ at +va-pt0-l3-lo+ so EL1 can remap L3[6..7].
(defconstant +va-el1-high+     #xFFFFFFFF80010400)
(defconstant +va-el1-sync+     #xFFFFFFFF80010800)
(defconstant +va-vbar-el1+     #xFFFFFFFF80014000)
(defconstant +va-sp-el1+       #xFFFFFFFF80016800)
(defconstant +va-shared+       #xFFFFFFFF80020000)
(defconstant +va-epd1+         #xFFFFFFFF8003F000)
(defconstant +va-pt0-l3-lo+    #xFFFFFFFF80042000)

(defconstant +va-el0-code+     #x0000000000402000)
(defconstant +va-el0-sp+       #x0000000000404F00)
(defconstant +va-el0-shared+   #x0000000000405000)
(defconstant +va-el0-m0+       #x0000000000406000)
(defconstant +va-el0-m1+       #x0000000000407000)
(defconstant +va-el0-m2+       #x0000000000408000)
(defconstant +va-el0-m3+       #x0000000000409000)

;; Page-table descriptor attributes (4 KiB granule, SH=3 IS, AF=1, nG=1)
;;   AttrIndx sits in bits [4:2] of the L3 page descriptor.
(defconstant +pte-table+         #x003)
(defconstant +pte-el1-rw+        #x703)
(defconstant +pte-el1-ro+        #x783)
(defconstant +pte-el0-rw-ng+     #xF43)
(defconstant +pte-el0-m0+        (logior +pte-el0-rw-ng+ (ash 0 2))) ; #xF43
(defconstant +pte-el0-m1+        (logior +pte-el0-rw-ng+ (ash 1 2))) ; #xF47
(defconstant +pte-el0-m2+        (logior +pte-el0-rw-ng+ (ash 2 2))) ; #xF4B
(defconstant +pte-el0-m3+        (logior +pte-el0-rw-ng+ (ash 3 2))) ; #xF4F

;; System register constants (TCR_EL1: T1SZ=25, TG1=4K, T0SZ=25, TG0=4K)
(defconstant +cntfrq-19m2+     19200000)
(defconstant +tcr-val+         #x0000000080190019)
(defconstant +tcr-val-epd1+    #x0000000080990019) ; bit 23 (EPD1=1)
(defconstant +mair-val+        #x00000000044400FF) ; Attr0=#xFF,1=#x00,2=#x44,3=#x04
(defconstant +sctlr-on+        #x00001005) ; M=1 | C=1 | I=1
(defconstant +scr-el3-ns+      #x00000501) ; RW=1 | HCE=1 | NS=1
(defconstant +hcr-el2-rw+      #x80000000)
(defconstant +spsr-el1h+       #x000003C5)
(defconstant +spsr-el0t+       #x00000000)

;; Expected PAR_EL1 values (RES1 bit 11; on hit: NS=1, SH=3 -> low 12 bits #xB80)
(defconstant +par-epd1-fault+  #x0000000000000809) ; F=1, FST=#x04
(defconstant +par-epd1-hit+    #xFF0000008003FB80) ; PA=#x8003F000, Attr=#xFF
(defconstant +par-m0-want+     #xFF00000080036B80) ; PA=#x80036000, Attr=#xFF
(defconstant +par-m1-want+     #x0000000080037B80) ; PA=#x80037000, Attr=#x00
(defconstant +par-m2-want+     #x4400000080038B80) ; PA=#x80038000, Attr=#x44
(defconstant +par-m3-want+     #x0400000080039B80) ; PA=#x80039000, Attr=#x04

;; Test values & sentinels
(defconstant +m0-old-seed+     #x15300001)
(defconstant +m1-old-seed+     #x15300002)
(defconstant +m0-new-seed+     #x15301111)
(defconstant +m1-new-seed+     #x15302222)
(defconstant +tpidrro-tag+     #xC0001530)
(defconstant +done-mark+       #xD1530000)
(defconstant +fail-mark+       #xBAD15300)

;; Shared RAM mailbox offsets at +shared-pa+ / +va-shared+ / +va-el0-shared+
(defconstant +off-el3-cur+       #x00)
(defconstant +off-el1-cur+       #x04)
(defconstant +off-el0-cur+       #x08)
(defconstant +off-el0-tpidrro+   #x0C)
(defconstant +off-par-epd1-on+   #x10) ; u64 (EPD1=1 -> F=1, FST=#x04)
(defconstant +off-par-epd1-off+  #x18) ; u64 (EPD1=0 -> F=0, PA=#x8003F000)
(defconstant +off-par-m0+        #x20) ; u64 (Attr0=#xFF)
(defconstant +off-par-m1+        #x28) ; u64 (Attr1=#x00)
(defconstant +off-par-m2+        #x30) ; u64 (Attr2=#x44)
(defconstant +off-par-m3+        #x38) ; u64 (Attr3=#x04)
(defconstant +off-m0-new-rd+     #x40)
(defconstant +off-m1-new-rd+     #x44)
(defconstant +off-svc-cnt+       #x48)
(defconstant +off-svc-esr+       #x4C)
(defconstant +off-svc-ret+       #x50)
(defconstant +off-fault-cnt+     #x54)
(defconstant +off-fault-esr+     #x58)
(defconstant +off-done+          #x5C)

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
(defun a64-mrs-par-el1 (rt)      (declare (type u32 rt)) (logior #xD5387400 rt))
(defun a64-msr-mair-el1 (rt)     (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)    (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)    (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)      (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)    (declare (type u32 rt)) (logior #xD5181000 rt))

(defun a64-at-s1e1r (rt)         (declare (type u32 rt)) (logior #xD5087800 rt))
(defun a64-at-s1e0r (rt)         (declare (type u32 rt)) (logior #xD5087840 rt))

(defconstant +insn-tlbi-vmalle1+ #xD508871F)
(defconstant +insn-wfi+          #xD503207F)
(defconstant +insn-dsb-ish+      #xD5033B9F)
(defconstant +insn-isb+          #xD5033FDF)
(defconstant +insn-eret+         #xD69F03E0)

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
  ;; TTBR0_EL1 (ASID=1): EL0 code, stack, shared, and 4 MAIR test pages (AttrIndx=0..3)
  (w64 (+ +pt0-l1+    (* 0 8)) (logior +pt0-l2-lo+   +pte-table+))
  (w64 (+ +pt0-l2-lo+ (* 2 8)) (logior +pt0-l3-lo+   +pte-table+))
  (w64 (+ +pt0-l3-lo+ (* 2 8)) (logior +el0-code-pa+ +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 4 8)) (logior +el0-stk-pa+  +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 5 8)) (logior +shared-pa+   +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 6 8)) (logior +el0-m0-pa+   +pte-el0-m0+))
  (w64 (+ +pt0-l3-lo+ (* 7 8)) (logior +el0-m1-pa+   +pte-el0-m1+))
  (w64 (+ +pt0-l3-lo+ (* 8 8)) (logior +el0-m2-pa+   +pte-el0-m2+))
  (w64 (+ +pt0-l3-lo+ (* 9 8)) (logior +el0-m3-pa+   +pte-el0-m3+))
  ;; Identity stub for enabling MMU and running EPD1=1/0 check before TTBR1 jump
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
  (w64 (+ +pt1-l3+ (* #x3F 8))  (logior +epd1-pa+     +pte-el1-rw+))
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
  ;; Identity boot stub: record CurrentEL, enable MMU with EPD1=1 first,
  ;; test AT S1E1R on +va-epd1+ with EPD1=1 then EPD1=0 (results in x13/x14),
  ;; then jump to high-VA EL1h (no TTBR1 fetch/access while EPD1=1).
  (emit-at +el1-boot-pa+)
  (emit (a64-mrs-currentel 10))
  (emit-imm32 11 +shared-pa+)
  (emit (a64-strw 10 11 +off-el1-cur+))
  (emit-imm64 0 +mair-val+)
  (emit (a64-msr-mair-el1 0))
  (emit-imm64 0 +tcr-val-epd1+)
  (emit (a64-msr-tcr-el1 0))
  (emit-imm64 0 +ttbr0-asid1+)
  (emit (a64-msr-ttbr0-el1 0))
  (emit-imm64 0 +pt1-l1+)
  (emit (a64-msr-ttbr1-el1 0))
  (emit +insn-isb+)
  (emit-imm32 0 +sctlr-on+)
  (emit (a64-msr-sctlr-el1 0))
  (emit +insn-isb+)

  ;; EPD1=1: TTBR1 walks disabled -> AT S1E1R +va-epd1+ fails with F=1, FST=#x04
  (emit-imm64 10 +va-epd1+)
  (emit (a64-at-s1e1r 10))
  (emit +insn-isb+)
  (emit (a64-mrs-par-el1 13))

  ;; EPD1=0: TTBR1 walks enabled -> AT S1E1R +va-epd1+ hits PA #x8003F000
  (emit-imm64 0 +tcr-val+)
  (emit (a64-msr-tcr-el1 0))
  (emit +insn-isb+)
  (emit-imm64 10 +va-epd1+)
  (emit (a64-at-s1e1r 10))
  (emit +insn-isb+)
  (emit (a64-mrs-par-el1 14))

  (emit-imm64 5 +va-el1-high+)
  (emit (a64-br 5))

  ;; High-VA EL1h setup: install VBAR_EL1/SP_EL1, store EPD1 PAR_EL1, check MAIR
  ;; attrs via AT S1E0R (also warming TLB), remap L3[6..7], TLBI VMALLE1, drop to EL0t.
  (emit-at +el1-high-pa+)
  (emit-imm64 10 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 10))
  (emit-imm64 10 +va-sp-el1+)
  (emit (a64-mov-sp 10))
  (emit-imm64 12 +va-shared+)
  (emit (a64-strx 13 12 +off-par-epd1-on+))
  (emit (a64-strx 14 12 +off-par-epd1-off+))

  ;; Probe all 4 MAIR pages via AT S1E0R -> populates TLB and extracts PAR_EL1[63:56]
  (emit-imm64 10 +va-el0-m0+)
  (emit (a64-at-s1e0r 10))
  (emit +insn-isb+)
  (emit (a64-mrs-par-el1 11))
  (emit (a64-strx 11 12 +off-par-m0+))

  (emit-imm64 10 +va-el0-m1+)
  (emit (a64-at-s1e0r 10))
  (emit +insn-isb+)
  (emit (a64-mrs-par-el1 11))
  (emit (a64-strx 11 12 +off-par-m1+))

  (emit-imm64 10 +va-el0-m2+)
  (emit (a64-at-s1e0r 10))
  (emit +insn-isb+)
  (emit (a64-mrs-par-el1 11))
  (emit (a64-strx 11 12 +off-par-m2+))

  (emit-imm64 10 +va-el0-m3+)
  (emit (a64-at-s1e0r 10))
  (emit +insn-isb+)
  (emit (a64-mrs-par-el1 11))
  (emit (a64-strx 11 12 +off-par-m3+))

  ;; Remap L3[6] (#x00406000) and L3[7] (#x00407000) to new physical pages, then
  ;; invalidate all EL1 regime TLB entries with TLBI VMALLE1 (#xD508871F).
  (emit-imm64 13 +va-pt0-l3-lo+)
  (emit-imm64 14 (logior +el0-m0-new-pa+ +pte-el0-m0+))
  (emit (a64-strx 14 13 #x30))
  (emit-imm64 14 (logior +el0-m1-new-pa+ +pte-el0-m1+))
  (emit (a64-strx 14 13 #x38))
  (emit +insn-dsb-ish+)
  (emit +insn-tlbi-vmalle1+)
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)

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
  (let ((b-not-svc 0))
    (declare (type u64 b-not-svc))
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

    ;; Unexpected fault
    (patch-b-ne b-not-svc *emit-pc*)
    (emit-fault-park +va-shared+ (a64-mrs-esr-el1 11))))

(defun emit-el0 ()
  ;; Seed old and replacement physical pages so stale TLB reads are caught
  (w32 +el0-m0-pa+     +m0-old-seed+)
  (w32 +el0-m1-pa+     +m1-old-seed+)
  (w32 +el0-m0-new-pa+ +m0-new-seed+)
  (w32 +el0-m1-new-pa+ +m1-new-seed+)

  ;; EL0 keeps its live pointers in x19..x21 so EL1 sync (x10..x13) cannot clobber them.
  (emit-at +el0-code-pa+)
  (let ((b-fail 0))
    (declare (type u64 b-fail))
    (emit-imm64 19 +va-el0-shared+)
    (emit-imm32 10 0)
    (emit (a64-strw 10 19 +off-el0-cur+))
    (emit (a64-mrs-tpidrro-el0 10))
    (emit (a64-strw 10 19 +off-el0-tpidrro+))

    ;; Verify TLBI VMALLE1 took effect: read remapped #x00406000 and #x00407000
    (emit-imm64 20 +va-el0-m0+)
    (emit (a64-ldrw 10 20 0))
    (emit (a64-strw 10 19 +off-m0-new-rd+))
    (emit-imm64 21 +va-el0-m1+)
    (emit (a64-ldrw 10 21 0))
    (emit (a64-strw 10 19 +off-m1-new-rd+))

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

(defun test-horizon-vmalle1-mair-epd1 ()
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
  (check "EL0 TPIDRRO_EL0 (#xC0001530)"
         (r32 (+ +shared-pa+ +off-el0-tpidrro+)) +tpidrro-tag+)
  (check "TCR_EL1.EPD1=1 fault (F=1, FST=#x04) and EPD1=0 hit (PA=#x8003F000)"
         (list (r64 (+ +shared-pa+ +off-par-epd1-on+))
               (r64 (+ +shared-pa+ +off-par-epd1-off+)))
         (list +par-epd1-fault+ +par-epd1-hit+))
  (check "MAIR_EL1 PAR_EL1[63:56] attrs (FF 00 44 04)"
         (list (ash (r64 (+ +shared-pa+ +off-par-m0+)) -56)
               (ash (r64 (+ +shared-pa+ +off-par-m1+)) -56)
               (ash (r64 (+ +shared-pa+ +off-par-m2+)) -56)
               (ash (r64 (+ +shared-pa+ +off-par-m3+)) -56))
         '(#xFF #x00 #x44 #x04))
  (check "MAIR_EL1 full PAR_EL1 values (AttrIndx=0..3)"
         (list (r64 (+ +shared-pa+ +off-par-m0+))
               (r64 (+ +shared-pa+ +off-par-m1+))
               (r64 (+ +shared-pa+ +off-par-m2+))
               (r64 (+ +shared-pa+ +off-par-m3+)))
         (list +par-m0-want+ +par-m1-want+ +par-m2-want+ +par-m3-want+))
  (check "TLBI VMALLE1 post-remap EL0 reads (#x15301111, #x15302222)"
         (list (r32 (+ +shared-pa+ +off-m0-new-rd+))
               (r32 (+ +shared-pa+ +off-m1-new-rd+)))
         (list +m0-new-seed+ +m1-new-seed+))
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

(test-horizon-vmalle1-mair-epd1)
(format t "nx_ccplex_horizon_vmalle1_mair_epd1: all passed~%")
