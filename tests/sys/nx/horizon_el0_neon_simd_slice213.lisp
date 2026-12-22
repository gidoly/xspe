;;;; horizon_el0_neon_simd_slice213.lisp - Slice 213: Horizon OS
;;;;   Live EL0t AdvSIMD/NEON Vector Suite:
;;;;   - Core 0 boots in Secure EL3 (TZRAM +tzram-c0+ = #x7C010000):
;;;;     - Configures CNTFRQ_EL0=19200000, HCR_EL2.RW=1, SCR_EL3=#x501.
;;;;     - ERETs to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Enables 4 KiB-granule split MMU (TTBR0 ASID=1 + TTBR1, unique
;;;;       (va >> 12) & #x3F TLB slots).
;;;;     - Enables CPACR_EL1.FPEN=11 (#x300000) + ISB.
;;;;     - Installs tiny 1-instruction B stubs in VBAR_EL1 (+va-vbar-el1+).
;;;;     - Drops to NS EL0t (SPSR_EL1=0, SP_EL0).
;;;;   - NS EL0t:
;;;;     - Part 1: Multi-structure interleaved LD1/ST1, LD2/ST2 (stereo L/R
;;;;       16-bit swap) & LD4/ST4 (RGBA8 -> BGRA8 channel swap).
;;;;     - Part 2: 2-register TBL/TBX table lookup (out-of-range -> 0 / keep),
;;;;       ZIP1/ZIP2, UZP1/UZP2, TRN1/TRN2, EXT, REV64, REV32.
;;;;     - Part 3: Saturating arithmetic SQADD/UQADD/SQSUB/UQSUB/SQDMULH +
;;;;       sticky FPSR.QC (#x08000000) latch & non-saturating clean check.
;;;;     - Part 4: Widening SMULL/SMLAL/UMLAL & narrowing XTN/SQXTN/UQXTN.
;;;;     - Part 5: Across-vector ADDV/SMAXV/SMINV & pairwise ADDP/UMINP/
;;;;       FADDP/FMAXP reductions.
;;;;     - Part 6: Writes +done-mark+ (#xD2130000) and parks.
;;;;   - Verifies zero unexpected EL1 faults and *soc-unmapped* == 0.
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
(defconstant +el1-fault-pa+    #x80010800)
(defconstant +vbar-el1-pa+     #x80014000)
(defconstant +sp-el1-pa+       #x80016800)
(defconstant +shared-pa+       #x80020000)

;; EL0 backing physical pages
(defconstant +el0-code-pa+     #x80032000)
(defconstant +el0-data-pa+     #x80033000)
(defconstant +el0-stk-pa+      #x80034000)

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

;; Virtual addresses (unique (va >> 12) & #x3F TLB slots:
;;   EL0: #x02 (code), #x03 (data), #x04 (stack), #x05 (shared)
;;   EL1: #x10 (boot/high/fault), #x14 (VBAR_EL1), #x16 (SP_EL1), #x20 (shared))
(defconstant +va-el1-high+     #xFFFFFFFF80010400)
(defconstant +va-el1-fault+    #xFFFFFFFF80010800)
(defconstant +va-vbar-el1+     #xFFFFFFFF80014000)
(defconstant +va-sp-el1+       #xFFFFFFFF80016800)
(defconstant +va-shared+       #xFFFFFFFF80020000)

(defconstant +va-el0-code+     #x0000000000402000)
(defconstant +va-el0-data+     #x0000000000403000)
(defconstant +va-el0-sp+       #x0000000000404F00)
(defconstant +va-el0-shared+   #x0000000000405000)

;; Page-table descriptor attributes (4 KiB granule, SH=3 IS, AF=1)
(defconstant +pte-table+       #x003)
(defconstant +pte-el1-rw+      #x703)
(defconstant +pte-el1-ro+      #x783)
(defconstant +pte-el0-rw-ng+   #xF43)
(defconstant +pte-el0-ro-ng+   #xFC3)

;; System register constants
(defconstant +cntfrq-19m2+     19200000)
(defconstant +tcr-val+         #x0000000080190019)
(defconstant +mair-val+        #x00000000000000FF)
(defconstant +sctlr-on+        #x00001005)
(defconstant +scr-el3-ns+      #x00000501) ; RW=1 | HCE=1 | NS=1
(defconstant +hcr-el2-rw+      #x80000000)
(defconstant +spsr-el1h+       #x000003C5)
(defconstant +spsr-el0t+       #x00000000)
(defconstant +cpacr-fpen-on+   #x00300000) ; FPEN = 0b11
(defconstant +fpsr-qc+         #x08000000) ; FPSR.QC bit 27
(defconstant +done-mark+       #xD2130000)

;; EL0 read-only data page (+el0-data-pa+ / +va-el0-data+) offsets (16B aligned)
(defconstant +d-tbl0+          #x000) ; bytes 0x00..0x0F
(defconstant +d-tbl1+          #x010) ; bytes 0x10..0x1F
(defconstant +d-tidx+          #x020) ; TBL/TBX indices (incl. >31)
(defconstant +d-tfill+         #x030) ; all 0xAA for TBX dest
(defconstant +d-perm-a+        #x040) ; [1, 2, 3, 4]
(defconstant +d-perm-b+        #x050) ; [10, 20, 30, 40]
(defconstant +d-rev32-in+      #x060) ; 8x u16
(defconstant +d-sqa-a+         #x070) ; SQADD inputs
(defconstant +d-sqa-b+         #x080)
(defconstant +d-uqa-a+         #x090) ; UQADD inputs
(defconstant +d-uqa-b+         #x0A0)
(defconstant +d-sqs-a+         #x0B0) ; SQSUB inputs
(defconstant +d-sqs-b+         #x0C0)
(defconstant +d-uqs-a+         #x0D0) ; UQSUB inputs
(defconstant +d-uqs-b+         #x0E0)
(defconstant +d-qdm-a+         #x0F0) ; SQDMULH inputs
(defconstant +d-qdm-b+         #x100)
(defconstant +d-nosat-a+       #x110) ; non-saturating SQADD inputs
(defconstant +d-nosat-b+       #x120)
(defconstant +d-sml-a+         #x130) ; 4x s16
(defconstant +d-sml-b+         #x140) ; 4x s16
(defconstant +d-uml-a+         #x150) ; 4x u16
(defconstant +d-uml-b+         #x160) ; 4x u16
(defconstant +d-uml-acc+       #x170) ; 4x u32
(defconstant +d-xtn-in+        #x180) ; 4x u32
(defconstant +d-sqxtn-in+      #x190) ; 4x s32
(defconstant +d-uqxtn-in+      #x1A0) ; 4x u32
(defconstant +d-red-i+         #x1B0) ; [10, -25, 42, -7]
(defconstant +d-red-fp-a+      #x1C0) ; [1.0f, 2.0f, 3.0f, 4.0f]
(defconstant +d-red-fp-b+      #x1D0) ; [10.0f, -5.0f, 7.5f, 2.5f]

;; Shared RAM mailbox (+shared-pa+ / +va-el0-shared+) offsets
;; Part 1: LD4/ST4 RGBA8->BGRA8, LD2/ST2 stereo L/R, LD1/ST1 roundtrip
(defconstant +off-p1-rgba+     #x000) ; 32B input (8 RGBA8 pixels; first 4 populated)
(defconstant +off-p1-bgra+     #x020) ; 32B output
(defconstant +off-p1-st-in+    #x040) ; 16B input (4 stereo L/R 16-bit frames)
(defconstant +off-p1-st-out+   #x050) ; 16B output
(defconstant +off-p1-ld1-in+   #x060) ; 16B input
(defconstant +off-p1-ld1-out+  #x070) ; 16B output

;; Part 2: TBL/TBX & permutes (each 16B)
(defconstant +off-p2-tbl+      #x080)
(defconstant +off-p2-tbx+      #x090)
(defconstant +off-p2-zip1+     #x0A0)
(defconstant +off-p2-zip2+     #x0B0)
(defconstant +off-p2-uzp1+     #x0C0)
(defconstant +off-p2-uzp2+     #x0D0)
(defconstant +off-p2-trn1+     #x0E0)
(defconstant +off-p2-trn2+     #x0F0)
(defconstant +off-p2-ext+      #x100)
(defconstant +off-p2-rev64+    #x110)
(defconstant +off-p2-rev32+    #x120)

;; Part 3: Saturating arithmetic (each 16B) + FPSR.QC readbacks (u32)
(defconstant +off-p3-sqadd+    #x130)
(defconstant +off-p3-uqadd+    #x140)
(defconstant +off-p3-sqsub+    #x150)
(defconstant +off-p3-uqsub+    #x160)
(defconstant +off-p3-sqdmulh+  #x170)
(defconstant +off-p3-qc-clr+   #x180)
(defconstant +off-p3-qc-sqa+   #x184)
(defconstant +off-p3-qc-uqa+   #x188)
(defconstant +off-p3-qc-sqs+   #x18C)
(defconstant +off-p3-qc-uqs+   #x190)
(defconstant +off-p3-qc-qdm+   #x194)
(defconstant +off-p3-qc-nosat+ #x198)

;; Part 4: Widening & Narrowing
(defconstant +off-p4-smull+    #x1A0) ; 16B
(defconstant +off-p4-smlal+    #x1B0) ; 16B
(defconstant +off-p4-umlal+    #x1C0) ; 16B
(defconstant +off-p4-xtn+      #x1D0) ; 16B (low 8B used, upper 8B zero)
(defconstant +off-p4-sqxtn+    #x1E0) ; 16B
(defconstant +off-p4-uqxtn+    #x1F0) ; 16B

;; Part 5: Reductions
(defconstant +off-p5-addv+     #x200) ; u32
(defconstant +off-p5-smaxv+    #x204) ; u32
(defconstant +off-p5-sminv+    #x208) ; u32
(defconstant +off-p5-addp+     #x210) ; 16B
(defconstant +off-p5-uminp+    #x220) ; 16B
(defconstant +off-p5-faddp+    #x230) ; 16B
(defconstant +off-p5-fmaxp+    #x240) ; 16B

;; Bookkeeping
(defconstant +off-el3-cur+     #x280)
(defconstant +off-el1-cur+     #x284)
(defconstant +off-el0-cur+     #x288)
(defconstant +off-fault-cnt+   #x28C)
(defconstant +off-fault-esr+   #x290)
(defconstant +off-done+        #x294)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

(defun w64 (pa v)
  (declare (type u64 pa v))
  (w32 pa (logand v +all+))
  (w32 (+ pa 4) (logand (ash v -32) +all+)))

(defun wvec4 (pa w0 w1 w2 w3)
  (declare (type u64 pa) (type u32 w0 w1 w2 w3))
  (w32 pa w0)
  (w32 (+ pa 4) w1)
  (w32 (+ pa 8) w2)
  (w32 (+ pa 12) w3))

(defun rvec4 (pa)
  (declare (type u64 pa))
  (list (r32 pa) (r32 (+ pa 4)) (r32 (+ pa 8)) (r32 (+ pa 12))))

;; Minimal AArch64 integer & system encoders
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
(defun a64-addx-imm (rd rn imm)
  (declare (type u32 rd rn imm))
  (logior #x91000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-b (off-words)
  (declare (type integer off-words))
  (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-br (rn)
  (declare (type u32 rn))
  (logior #xD61F0000 (ash rn 5)))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))

;; System register encoders
(defun a64-mrs-currentel (rt)   (declare (type u32 rt)) (logior #xD5384240 rt))
(defun a64-msr-sp-el0 (rt)      (declare (type u32 rt)) (logior #xD5184100 rt))
(defun a64-msr-cntfrq-el0 (rt)  (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-msr-scr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-msr-hcr-el2 (rt)     (declare (type u32 rt)) (logior #xD51C1100 rt))
(defun a64-msr-cpacr-el1 (rt)   (declare (type u32 rt)) (logior #xD5181040 rt))
(defun a64-msr-vbar-el1 (rt)    (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-spsr-el1 (rt)    (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)     (declare (type u32 rt)) (logior #xD5184020 rt))
(defun a64-mrs-esr-el1 (rt)     (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-mair-el1 (rt)    (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)   (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)   (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)     (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)   (declare (type u32 rt)) (logior #xD5181000 rt))
(defun a64-mrs-fpsr (rt)        (declare (type u32 rt)) (logior #xD53B4420 rt))
(defun a64-msr-fpsr (rt)        (declare (type u32 rt)) (logior #xD51B4420 rt))

;; SIMD/FP load/store encoders
(defun a64-ldr-q (vt rn off)
  (declare (type u32 vt rn off))
  (logior #x3DC00000 (ash (ash off -4) 10) (ash rn 5) vt))
(defun a64-str-q (vt rn off)
  (declare (type u32 vt rn off))
  (logior #x3D800000 (ash (ash off -4) 10) (ash rn 5) vt))
(defun a64-str-s (st rn off)
  (declare (type u32 st rn off))
  (logior #xBD000000 (ash (ash off -2) 10) (ash rn 5) st))

;; AdvSIMD/NEON encoders (verified against src/isa/arm/a64/gen/enc.lisp)
(defun a64-ld1-mult1 (vt rn size q)
  (declare (type u32 vt rn size q))
  (logior #x0C407000 (ash q 30) (ash size 10) (ash rn 5) vt))
(defun a64-st1-mult1 (vt rn size q)
  (declare (type u32 vt rn size q))
  (logior #x0C007000 (ash q 30) (ash size 10) (ash rn 5) vt))
(defun a64-ld2-mult (vt rn size q)
  (declare (type u32 vt rn size q))
  (logior #x0C408000 (ash q 30) (ash size 10) (ash rn 5) vt))
(defun a64-st2-mult (vt rn size q)
  (declare (type u32 vt rn size q))
  (logior #x0C008000 (ash q 30) (ash size 10) (ash rn 5) vt))
(defun a64-ld4-mult (vt rn size q)
  (declare (type u32 vt rn size q))
  (logior #x0C400000 (ash q 30) (ash size 10) (ash rn 5) vt))
(defun a64-st4-mult (vt rn size q)
  (declare (type u32 vt rn size q))
  (logior #x0C000000 (ash q 30) (ash size 10) (ash rn 5) vt))
(defun a64-orr-vec (vd vn vm q)
  (declare (type u32 vd vn vm q))
  (logior #x0EA01C00 (ash q 30) (ash vm 16) (ash vn 5) vd))
(defun a64-mov-vec (vd vn)
  (declare (type u32 vd vn))
  (a64-orr-vec vd vn vn 1))
(defun a64-tbl (vd vn vm len q)
  (declare (type u32 vd vn vm len q))
  (logior #x0E000000 (ash q 30) (ash vm 16) (ash len 13) (ash vn 5) vd))
(defun a64-tbx (vd vn vm len q)
  (declare (type u32 vd vn vm len q))
  (logior #x0E001000 (ash q 30) (ash vm 16) (ash len 13) (ash vn 5) vd))
(defun a64-zip1 (vd vn vm size q)
  (declare (type u32 vd vn vm size q))
  (logior #x0E003800 (ash q 30) (ash size 22) (ash vm 16) (ash vn 5) vd))
(defun a64-zip2 (vd vn vm size q)
  (declare (type u32 vd vn vm size q))
  (logior #x0E007800 (ash q 30) (ash size 22) (ash vm 16) (ash vn 5) vd))
(defun a64-uzp1 (vd vn vm size q)
  (declare (type u32 vd vn vm size q))
  (logior #x0E001800 (ash q 30) (ash size 22) (ash vm 16) (ash vn 5) vd))
(defun a64-uzp2 (vd vn vm size q)
  (declare (type u32 vd vn vm size q))
  (logior #x0E005800 (ash q 30) (ash size 22) (ash vm 16) (ash vn 5) vd))
(defun a64-trn1 (vd vn vm size q)
  (declare (type u32 vd vn vm size q))
  (logior #x0E002800 (ash q 30) (ash size 22) (ash vm 16) (ash vn 5) vd))
(defun a64-trn2 (vd vn vm size q)
  (declare (type u32 vd vn vm size q))
  (logior #x0E006800 (ash q 30) (ash size 22) (ash vm 16) (ash vn 5) vd))
(defun a64-ext (vd vn vm imm4 q)
  (declare (type u32 vd vn vm imm4 q))
  (logior #x2E000000 (ash q 30) (ash vm 16) (ash imm4 11) (ash vn 5) vd))
(defun a64-rev32 (vd vn size q)
  (declare (type u32 vd vn size q))
  (logior #x2E200800 (ash q 30) (ash size 22) (ash vn 5) vd))
(defun a64-rev64 (vd vn size q)
  (declare (type u32 vd vn size q))
  (logior #x0E200800 (ash q 30) (ash size 22) (ash vn 5) vd))
(defun a64-sqadd (vd vn vm size q)
  (declare (type u32 vd vn vm size q))
  (logior #x0E200C00 (ash q 30) (ash size 22) (ash vm 16) (ash vn 5) vd))
(defun a64-uqadd (vd vn vm size q)
  (declare (type u32 vd vn vm size q))
  (logior #x2E200C00 (ash q 30) (ash size 22) (ash vm 16) (ash vn 5) vd))
(defun a64-sqsub (vd vn vm size q)
  (declare (type u32 vd vn vm size q))
  (logior #x0E202C00 (ash q 30) (ash size 22) (ash vm 16) (ash vn 5) vd))
(defun a64-uqsub (vd vn vm size q)
  (declare (type u32 vd vn vm size q))
  (logior #x2E202C00 (ash q 30) (ash size 22) (ash vm 16) (ash vn 5) vd))
(defun a64-sqdmulh (vd vn vm size q)
  (declare (type u32 vd vn vm size q))
  (logior #x0E20B400 (ash q 30) (ash size 22) (ash vm 16) (ash vn 5) vd))
(defun a64-smull (vd vn vm size q)
  (declare (type u32 vd vn vm size q))
  (logior #x0E20C000 (ash q 30) (ash size 22) (ash vm 16) (ash vn 5) vd))
(defun a64-smlal (vd vn vm size q)
  (declare (type u32 vd vn vm size q))
  (logior #x0E208000 (ash q 30) (ash size 22) (ash vm 16) (ash vn 5) vd))
(defun a64-umlal (vd vn vm size q)
  (declare (type u32 vd vn vm size q))
  (logior #x2E208000 (ash q 30) (ash size 22) (ash vm 16) (ash vn 5) vd))
(defun a64-xtn (vd vn size q)
  (declare (type u32 vd vn size q))
  (logior #x0E212800 (ash q 30) (ash size 22) (ash vn 5) vd))
(defun a64-sqxtn (vd vn size q)
  (declare (type u32 vd vn size q))
  (logior #x0E214800 (ash q 30) (ash size 22) (ash vn 5) vd))
(defun a64-uqxtn (vd vn size q)
  (declare (type u32 vd vn size q))
  (logior #x2E214800 (ash q 30) (ash size 22) (ash vn 5) vd))
(defun a64-addv (vd vn size q)
  (declare (type u32 vd vn size q))
  (logior #x0E31B800 (ash q 30) (ash size 22) (ash vn 5) vd))
(defun a64-smaxv (vd vn size q)
  (declare (type u32 vd vn size q))
  (logior #x0E30A800 (ash q 30) (ash size 22) (ash vn 5) vd))
(defun a64-sminv (vd vn size q)
  (declare (type u32 vd vn size q))
  (logior #x0E31A800 (ash q 30) (ash size 22) (ash vn 5) vd))
(defun a64-addp (vd vn vm size q)
  (declare (type u32 vd vn vm size q))
  (logior #x0E20BC00 (ash q 30) (ash size 22) (ash vm 16) (ash vn 5) vd))
(defun a64-uminp (vd vn vm size q)
  (declare (type u32 vd vn vm size q))
  (logior #x2E20AC00 (ash q 30) (ash size 22) (ash vm 16) (ash vn 5) vd))
(defun a64-faddp (vd vn vm sz q)
  (declare (type u32 vd vn vm sz q))
  (logior #x2E20D400 (ash q 30) (ash sz 22) (ash vm 16) (ash vn 5) vd))
(defun a64-fmaxp (vd vn vm sz q)
  (declare (type u32 vd vn vm sz q))
  (logior #x2E20F400 (ash q 30) (ash sz 22) (ash vm 16) (ash vn 5) vd))

(defconstant +insn-dsb-ish+ #xD5033B9F)
(defconstant +insn-isb+     #xD5033FDF)
(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-wfi+     #xD503207F)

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
  (dolist (hw '(1 2 3))
    (let ((chunk (logand (ash val (* -16 hw)) #xFFFF)))
      (when (/= chunk 0)
        (emit (a64-movk rd chunk hw))))))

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
  ;; TTBR0_EL1 (ASID=1): EL0 code/data/stack/shared + temp EL1 identity page
  (w64 (+ +pt0-l1+    (* 0 8))    (logior +pt0-l2-lo+    +pte-table+))
  (w64 (+ +pt0-l2-lo+ (* 2 8))    (logior +pt0-l3-lo+    +pte-table+))
  (w64 (+ +pt0-l3-lo+ (* 2 8))    (logior +el0-code-pa+  +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 3 8))    (logior +el0-data-pa+  +pte-el0-ro-ng+))
  (w64 (+ +pt0-l3-lo+ (* 4 8))    (logior +el0-stk-pa+   +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 5 8))    (logior +shared-pa+    +pte-el0-rw-ng+))
  (w64 (+ +pt0-l1+    (* 2 8))    (logior +pt0-l2-id+    +pte-table+))
  (w64 (+ +pt0-l2-id+ (* 0 8))    (logior +pt0-l3-id+    +pte-table+))
  (w64 (+ +pt0-l3-id+ (* #x10 8)) (logior +el1-boot-pa+  +pte-el1-ro+))
  ;; TTBR1_EL1 (T1SZ=25): kernel high VA #xFFFFFFFF_80000000 is L1[#x1FE]
  (w64 (+ +pt1-l1+ (* #x1FE 8)) (logior +pt1-l2+      +pte-table+))
  (w64 (+ +pt1-l2+ (* 0 8))     (logior +pt1-l3+      +pte-table+))
  (w64 (+ +pt1-l3+ (* #x10 8))  (logior +el1-boot-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x14 8))  (logior +vbar-el1-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x16 8))  (logior #x80016000    +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x20 8))  (logior +shared-pa+   +pte-el1-rw+)))

(defun populate-data ()
  ;; Part 1 inputs in shared mailbox
  (wvec4 (+ +shared-pa+ +off-p1-rgba+)
         #xFF332211 #xFE665544 #xFD998877 #xFCCCBBAA)
  (wvec4 (+ +shared-pa+ +off-p1-rgba+ 16) 0 0 0 0)
  (wvec4 (+ +shared-pa+ +off-p1-st-in+)
         #x20021001 #x40043003 #x60065005 #x80087007)
  (wvec4 (+ +shared-pa+ +off-p1-ld1-in+)
         #x11223344 #x55667788 #x99AABBCC #xDDEEFF00)

  ;; Part 2 read-only data
  (wvec4 (+ +el0-data-pa+ +d-tbl0+)
         #x03020100 #x07060504 #x0B0A0908 #x0F0E0D0C)
  (wvec4 (+ +el0-data-pa+ +d-tbl1+)
         #x13121110 #x17161514 #x1B1A1918 #x1F1E1D1C)
  ;; indices: [0,15,16,31, 32,255,1,17, 14,30,5,21, 9,25,33,128]
  (wvec4 (+ +el0-data-pa+ +d-tidx+)
         #x1F100F00 #x1101FF20 #x15051E0E #x80211909)
  (wvec4 (+ +el0-data-pa+ +d-tfill+)
         #xAAAAAAAA #xAAAAAAAA #xAAAAAAAA #xAAAAAAAA)
  (wvec4 (+ +el0-data-pa+ +d-perm-a+) 1 2 3 4)
  (wvec4 (+ +el0-data-pa+ +d-perm-b+) 10 20 30 40)
  (wvec4 (+ +el0-data-pa+ +d-rev32-in+)
         #x22221111 #x44443333 #x66665555 #x88887777)

  ;; Part 3 read-only data
  (wvec4 (+ +el0-data-pa+ +d-sqa-a+)
         #x7FFFFFFF #x80000000 #x00000010 #xFFFFFFF0)
  (wvec4 (+ +el0-data-pa+ +d-sqa-b+)
         1 #xFFFFFFFF 5 #xFFFFFFFB)
  (wvec4 (+ +el0-data-pa+ +d-uqa-a+)
         #xFFFFFFFF #xFFFFFFFE 100 0)
  (wvec4 (+ +el0-data-pa+ +d-uqa-b+)
         1 10 50 0)
  (wvec4 (+ +el0-data-pa+ +d-sqs-a+)
         #x80000000 #x7FFFFFFF 10 #xFFFFFFF6)
  (wvec4 (+ +el0-data-pa+ +d-sqs-b+)
         1 #xFFFFFFFF 20 #xFFFFFFEC)
  (wvec4 (+ +el0-data-pa+ +d-uqs-a+)
         0 5 100 50)
  (wvec4 (+ +el0-data-pa+ +d-uqs-b+)
         1 10 20 50)
  (wvec4 (+ +el0-data-pa+ +d-qdm-a+)
         #x80000000 #x40000000 #x40000000 0)
  (wvec4 (+ +el0-data-pa+ +d-qdm-b+)
         #x80000000 #x40000000 #xC0000000 12345)
  (wvec4 (+ +el0-data-pa+ +d-nosat-a+)
         100 200 #xFFFFFFF6 50)
  (wvec4 (+ +el0-data-pa+ +d-nosat-b+)
         10 20 5 #xFFFFFFCE)

  ;; Part 4 read-only data
  ;; v0.4H = [2, -3, 1000, -2000], v1.4H = [3, 4, 2000, -3000]
  (wvec4 (+ +el0-data-pa+ +d-sml-a+) #xFFFD0002 #xF83003E8 0 0)
  (wvec4 (+ +el0-data-pa+ +d-sml-b+) #x00040003 #xF44807D0 0 0)
  ;; v3.4H = [100, 200, 300, 400], v4.4H = [10, 20, 30, 40]
  (wvec4 (+ +el0-data-pa+ +d-uml-a+) #x00C80064 #x0190012C 0 0)
  (wvec4 (+ +el0-data-pa+ +d-uml-b+) #x0014000A #x0028001E 0 0)
  (wvec4 (+ +el0-data-pa+ +d-uml-acc+) 1 2 3 4)
  (wvec4 (+ +el0-data-pa+ +d-xtn-in+)
         #x00010005 #xFFFF8001 #x00007FFF #x0000002A)
  (wvec4 (+ +el0-data-pa+ +d-sqxtn-in+)
         100000 #xFFFE7960 1234 #xFFFFE9D2) ; [100000, -100000, 1234, -5678]
  (wvec4 (+ +el0-data-pa+ +d-uqxtn-in+)
         70000 0 50000 #xFFFFFFFF)

  ;; Part 5 read-only data
  (wvec4 (+ +el0-data-pa+ +d-red-i+)
         10 #xFFFFFFE7 42 #xFFFFFFF9) ; [10, -25, 42, -7]
  (wvec4 (+ +el0-data-pa+ +d-red-fp-a+)
         #x3F800000 #x40000000 #x40400000 #x40800000) ; [1.0, 2.0, 3.0, 4.0]
  (wvec4 (+ +el0-data-pa+ +d-red-fp-b+)
         #x41200000 #xC0A00000 #x40F00000 #x40200000)) ; [10.0, -5.0, 7.5, 2.5]

(defun emit-el3 ()
  (emit-at +tzram-c0+)
  (emit-imm32 10 +sp-el3-c0+)
  (emit (a64-mov-sp 10))
  (emit (a64-mrs-currentel 10))
  (emit-imm32 23 +shared-pa+)
  (emit (a64-strw 10 23 +off-el3-cur+))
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
  ;; Identity boot stub: record CurrentEL, enable split MMU, jump to high VA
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

  ;; High-VA EL1h setup: install VBAR_EL1/SP_EL1, enable CPACR_EL1.FPEN=11, drop to EL0t
  (emit-at +el1-high-pa+)
  (emit-imm64 10 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 10))
  (emit-imm64 10 +va-sp-el1+)
  (emit (a64-mov-sp 10))
  (emit-imm32 10 +cpacr-fpen-on+)
  (emit (a64-msr-cpacr-el1 10))
  (emit +insn-isb+)
  (emit-imm64 10 +va-el0-sp+)
  (emit (a64-msr-sp-el0 10))
  (emit-imm32 10 +spsr-el0t+)
  (emit (a64-msr-spsr-el1 10))
  (emit-imm64 10 +va-el0-code+)
  (emit (a64-msr-elr-el1 10))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; Tiny 1-instruction B stubs in VBAR_EL1 (all 16 slots branch to +va-el1-fault+)
  (dotimes (slot 16)
    (declare (type u32 slot))
    (let ((slot-va (+ +va-vbar-el1+ (* slot #x80))))
      (declare (type u64 slot-va))
      (emit-at (+ +vbar-el1-pa+ (* slot #x80)))
      (emit (a64-b (ash (- +va-el1-fault+ slot-va) -2)))))

  ;; High-VA fault-park handler
  (emit-at +el1-fault-pa+)
  (emit-imm64 10 +va-shared+)
  (emit (a64-ldrw 11 10 +off-fault-cnt+))
  (emit (a64-addw-imm 11 11 1))
  (emit (a64-strw 11 10 +off-fault-cnt+))
  (emit (a64-mrs-esr-el1 11))
  (emit (a64-strw 11 10 +off-fault-esr+))
  (emit +insn-dsb-ish+)
  (emit +insn-wfi+)
  (emit (a64-b -1)))

(defun emit-el0 ()
  (emit-at +el0-code-pa+)
  ;; x19 = EL0 shared mailbox VA, x18 = EL0 read-only data VA
  (emit-imm64 19 +va-el0-shared+)
  (emit-imm64 18 +va-el0-data+)
  ;; Record EL0 privilege level (0)
  (emit-imm32 20 0)
  (emit (a64-strw 20 19 +off-el0-cur+))

  ;; --------------------------------------------------------------------------
  ;; Part 1: Interleaved Load/Store (LD4/ST4 RGBA8->BGRA8, LD2/ST2, LD1/ST1)
  ;; --------------------------------------------------------------------------
  (emit (a64-addx-imm 0 19 +off-p1-rgba+))
  (emit (a64-addx-imm 1 19 +off-p1-bgra+))
  (emit (a64-ld4-mult 0 0 0 0))   ; LD4 {v0.8B..v3.8B}, [x0]
  (emit (a64-mov-vec 4 0))        ; v4 = R
  (emit (a64-mov-vec 0 2))        ; v0 = B
  (emit (a64-mov-vec 2 4))        ; v2 = R
  (emit (a64-st4-mult 0 1 0 0))   ; ST4 {v0.8B..v3.8B}, [x1]

  (emit (a64-addx-imm 0 19 +off-p1-st-in+))
  (emit (a64-addx-imm 1 19 +off-p1-st-out+))
  (emit (a64-ld2-mult 0 0 1 0))   ; LD2 {v0.4H, v1.4H}, [x0]
  (emit (a64-mov-vec 4 0))        ; swap L and R
  (emit (a64-mov-vec 0 1))
  (emit (a64-mov-vec 1 4))
  (emit (a64-st2-mult 0 1 1 0))   ; ST2 {v0.4H, v1.4H}, [x1]

  (emit (a64-addx-imm 0 19 +off-p1-ld1-in+))
  (emit (a64-addx-imm 1 19 +off-p1-ld1-out+))
  (emit (a64-ld1-mult1 0 0 0 1))  ; LD1 {v0.16B}, [x0]
  (emit (a64-st1-mult1 0 1 0 1))  ; ST1 {v0.16B}, [x1]

  ;; --------------------------------------------------------------------------
  ;; Part 2: Table Lookup (TBL/TBX) & Permutes (ZIP/UZP/TRN/EXT/REV64/REV32)
  ;; --------------------------------------------------------------------------
  (emit (a64-ldr-q 0 18 +d-tbl0+))
  (emit (a64-ldr-q 1 18 +d-tbl1+))
  (emit (a64-ldr-q 2 18 +d-tidx+))
  (emit (a64-ldr-q 3 18 +d-tfill+))
  (emit (a64-tbl 4 0 2 1 1))      ; TBL v4.16B, {v0.16B, v1.16B}, v2.16B
  (emit (a64-str-q 4 19 +off-p2-tbl+))
  (emit (a64-tbx 3 0 2 1 1))      ; TBX v3.16B, {v0.16B, v1.16B}, v2.16B
  (emit (a64-str-q 3 19 +off-p2-tbx+))

  (emit (a64-ldr-q 5 18 +d-perm-a+))
  (emit (a64-ldr-q 6 18 +d-perm-b+))
  (emit (a64-zip1 7 5 6 2 1))     (emit (a64-str-q 7 19 +off-p2-zip1+))
  (emit (a64-zip2 8 5 6 2 1))     (emit (a64-str-q 8 19 +off-p2-zip2+))
  (emit (a64-uzp1 9 5 6 2 1))     (emit (a64-str-q 9 19 +off-p2-uzp1+))
  (emit (a64-uzp2 10 5 6 2 1))    (emit (a64-str-q 10 19 +off-p2-uzp2+))
  (emit (a64-trn1 11 5 6 2 1))    (emit (a64-str-q 11 19 +off-p2-trn1+))
  (emit (a64-trn2 12 5 6 2 1))    (emit (a64-str-q 12 19 +off-p2-trn2+))
  (emit (a64-ext 13 5 6 4 1))     (emit (a64-str-q 13 19 +off-p2-ext+))
  (emit (a64-rev64 14 5 2 1))     (emit (a64-str-q 14 19 +off-p2-rev64+))
  (emit (a64-ldr-q 16 18 +d-rev32-in+))
  (emit (a64-rev32 15 16 1 1))    (emit (a64-str-q 15 19 +off-p2-rev32+))

  ;; --------------------------------------------------------------------------
  ;; Part 3: Saturating Arithmetic & FPSR.QC sticky bit (bit 27 = #x08000000)
  ;; --------------------------------------------------------------------------
  ;; Clear FPSR -> 0
  (emit-imm32 10 0)
  (emit (a64-msr-fpsr 10))
  (emit (a64-mrs-fpsr 11))
  (emit (a64-strw 11 19 +off-p3-qc-clr+))

  ;; SQADD.4S (saturates)
  (emit (a64-ldr-q 0 18 +d-sqa-a+))
  (emit (a64-ldr-q 1 18 +d-sqa-b+))
  (emit (a64-sqadd 2 0 1 2 1))
  (emit (a64-str-q 2 19 +off-p3-sqadd+))
  (emit (a64-mrs-fpsr 11))
  (emit (a64-strw 11 19 +off-p3-qc-sqa+))

  ;; UQADD.4S (saturates)
  (emit-imm32 10 0) (emit (a64-msr-fpsr 10))
  (emit (a64-ldr-q 0 18 +d-uqa-a+))
  (emit (a64-ldr-q 1 18 +d-uqa-b+))
  (emit (a64-uqadd 2 0 1 2 1))
  (emit (a64-str-q 2 19 +off-p3-uqadd+))
  (emit (a64-mrs-fpsr 11))
  (emit (a64-strw 11 19 +off-p3-qc-uqa+))

  ;; SQSUB.4S (saturates)
  (emit-imm32 10 0) (emit (a64-msr-fpsr 10))
  (emit (a64-ldr-q 0 18 +d-sqs-a+))
  (emit (a64-ldr-q 1 18 +d-sqs-b+))
  (emit (a64-sqsub 2 0 1 2 1))
  (emit (a64-str-q 2 19 +off-p3-sqsub+))
  (emit (a64-mrs-fpsr 11))
  (emit (a64-strw 11 19 +off-p3-qc-sqs+))

  ;; UQSUB.4S (saturates)
  (emit-imm32 10 0) (emit (a64-msr-fpsr 10))
  (emit (a64-ldr-q 0 18 +d-uqs-a+))
  (emit (a64-ldr-q 1 18 +d-uqs-b+))
  (emit (a64-uqsub 2 0 1 2 1))
  (emit (a64-str-q 2 19 +off-p3-uqsub+))
  (emit (a64-mrs-fpsr 11))
  (emit (a64-strw 11 19 +off-p3-qc-uqs+))

  ;; SQDMULH.4S (saturates on INT32_MIN * INT32_MIN)
  (emit-imm32 10 0) (emit (a64-msr-fpsr 10))
  (emit (a64-ldr-q 0 18 +d-qdm-a+))
  (emit (a64-ldr-q 1 18 +d-qdm-b+))
  (emit (a64-sqdmulh 2 0 1 2 1))
  (emit (a64-str-q 2 19 +off-p3-sqdmulh+))
  (emit (a64-mrs-fpsr 11))
  (emit (a64-strw 11 19 +off-p3-qc-qdm+))

  ;; Non-saturating SQADD.4S leaves FPSR == 0
  (emit-imm32 10 0) (emit (a64-msr-fpsr 10))
  (emit (a64-ldr-q 0 18 +d-nosat-a+))
  (emit (a64-ldr-q 1 18 +d-nosat-b+))
  (emit (a64-sqadd 2 0 1 2 1))
  (emit (a64-mrs-fpsr 11))
  (emit (a64-strw 11 19 +off-p3-qc-nosat+))

  ;; --------------------------------------------------------------------------
  ;; Part 4: Widening (SMULL/SMLAL/UMLAL) & Narrowing (XTN/SQXTN/UQXTN)
  ;; --------------------------------------------------------------------------
  (emit (a64-ldr-q 0 18 +d-sml-a+))
  (emit (a64-ldr-q 1 18 +d-sml-b+))
  (emit (a64-smull 2 0 1 1 0))    ; SMULL v2.4S, v0.4H, v1.4H
  (emit (a64-str-q 2 19 +off-p4-smull+))
  (emit (a64-smlal 2 0 1 1 0))    ; SMLAL v2.4S, v0.4H, v1.4H
  (emit (a64-str-q 2 19 +off-p4-smlal+))

  (emit (a64-ldr-q 3 18 +d-uml-a+))
  (emit (a64-ldr-q 4 18 +d-uml-b+))
  (emit (a64-ldr-q 5 18 +d-uml-acc+))
  (emit (a64-umlal 5 3 4 1 0))    ; UMLAL v5.4S, v3.4H, v4.4H
  (emit (a64-str-q 5 19 +off-p4-umlal+))

  (emit (a64-ldr-q 6 18 +d-xtn-in+))
  (emit (a64-xtn 7 6 1 0))        ; XTN v7.4H, v6.4S
  (emit (a64-str-q 7 19 +off-p4-xtn+))
  (emit (a64-ldr-q 8 18 +d-sqxtn-in+))
  (emit (a64-sqxtn 9 8 1 0))      ; SQXTN v9.4H, v8.4S
  (emit (a64-str-q 9 19 +off-p4-sqxtn+))
  (emit (a64-ldr-q 10 18 +d-uqxtn-in+))
  (emit (a64-uqxtn 11 10 1 0))    ; UQXTN v11.4H, v10.4S
  (emit (a64-str-q 11 19 +off-p4-uqxtn+))

  ;; --------------------------------------------------------------------------
  ;; Part 5: Across-Vector & Pairwise Reductions
  ;; --------------------------------------------------------------------------
  (emit (a64-ldr-q 0 18 +d-red-i+))
  (emit (a64-addv 1 0 2 1))       (emit (a64-str-s 1 19 +off-p5-addv+))
  (emit (a64-smaxv 2 0 2 1))      (emit (a64-str-s 2 19 +off-p5-smaxv+))
  (emit (a64-sminv 3 0 2 1))      (emit (a64-str-s 3 19 +off-p5-sminv+))

  (emit (a64-ldr-q 1 18 +d-perm-a+))
  (emit (a64-ldr-q 2 18 +d-perm-b+))
  (emit (a64-addp 3 1 2 2 1))     (emit (a64-str-q 3 19 +off-p5-addp+))
  (emit (a64-uminp 4 1 2 2 1))    (emit (a64-str-q 4 19 +off-p5-uminp+))

  (emit (a64-ldr-q 5 18 +d-red-fp-a+))
  (emit (a64-ldr-q 6 18 +d-red-fp-b+))
  (emit (a64-faddp 7 5 6 0 1))    (emit (a64-str-q 7 19 +off-p5-faddp+))
  (emit (a64-fmaxp 8 5 6 0 1))    (emit (a64-str-q 8 19 +off-p5-fmaxp+))

  ;; Completion marker and park
  (emit-imm32 20 +done-mark+)
  (emit (a64-strw 20 19 +off-done+))
  (emit (a64-b 0)))

(defun test-horizon-el0-neon-simd-slice213 ()
  (sys.nx.soc:soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)

  ;; Zero shared mailbox page region (1024 bytes)
  (dotimes (i 256)
    (w32 (+ +shared-pa+ (* i 4)) 0))

  (build-page-tables)
  (populate-data)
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
    (loop while (and (< steps 6000)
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
  (check "Part 1: LD4/ST4 RGBA8 -> BGRA8 channel swap"
         (append (rvec4 (+ +shared-pa+ +off-p1-bgra+))
                 (rvec4 (+ +shared-pa+ +off-p1-bgra+ 16)))
         '(#xFF112233 #xFE445566 #xFD778899 #xFCAABBCC 0 0 0 0))
  (check "Part 1: LD2/ST2 stereo L/R 16-bit swap & LD1/ST1 roundtrip"
         (list (rvec4 (+ +shared-pa+ +off-p1-st-out+))
               (rvec4 (+ +shared-pa+ +off-p1-ld1-out+)))
         '((#x10012002 #x30034004 #x50056006 #x70078008)
           (#x11223344 #x55667788 #x99AABBCC #xDDEEFF00)))
  (check "Part 2: 2-reg TBL (out-of-range -> 0) & TBX (keep dest)"
         (list (rvec4 (+ +shared-pa+ +off-p2-tbl+))
               (rvec4 (+ +shared-pa+ +off-p2-tbx+)))
         '((#x1F100F00 #x11010000 #x15051E0E #x00001909)
           (#x1F100F00 #x1101AAAA #x15051E0E #xAAAA1909)))
  (check "Part 2: ZIP1/ZIP2/UZP1/UZP2/TRN1/TRN2/EXT/REV64/REV32"
         (list (rvec4 (+ +shared-pa+ +off-p2-zip1+))
               (rvec4 (+ +shared-pa+ +off-p2-zip2+))
               (rvec4 (+ +shared-pa+ +off-p2-uzp1+))
               (rvec4 (+ +shared-pa+ +off-p2-uzp2+))
               (rvec4 (+ +shared-pa+ +off-p2-trn1+))
               (rvec4 (+ +shared-pa+ +off-p2-trn2+))
               (rvec4 (+ +shared-pa+ +off-p2-ext+))
               (rvec4 (+ +shared-pa+ +off-p2-rev64+))
               (rvec4 (+ +shared-pa+ +off-p2-rev32+)))
         '((1 10 2 20)
           (3 30 4 40)
           (1 3 10 30)
           (2 4 20 40)
           (1 10 3 30)
           (2 20 4 40)
           (2 3 4 10)
           (2 1 4 3)
           (#x11112222 #x33334444 #x55556666 #x77778888)))
  (check "Part 3: SQADD/UQADD/SQSUB/UQSUB/SQDMULH saturation values"
         (list (rvec4 (+ +shared-pa+ +off-p3-sqadd+))
               (rvec4 (+ +shared-pa+ +off-p3-uqadd+))
               (rvec4 (+ +shared-pa+ +off-p3-sqsub+))
               (rvec4 (+ +shared-pa+ +off-p3-uqsub+))
               (rvec4 (+ +shared-pa+ +off-p3-sqdmulh+)))
         '((#x7FFFFFFF #x80000000 #x00000015 #xFFFFFFEB)
           (#xFFFFFFFF #xFFFFFFFF 150 0)
           (#x80000000 #x7FFFFFFF #xFFFFFFF6 10)
           (0 0 80 0)
           (#x7FFFFFFF #x20000000 #xE0000000 0)))
  (check "Part 3: FPSR.QC sticky bit latch & clean non-saturating op"
         (list (r32 (+ +shared-pa+ +off-p3-qc-clr+))
               (r32 (+ +shared-pa+ +off-p3-qc-sqa+))
               (r32 (+ +shared-pa+ +off-p3-qc-uqa+))
               (r32 (+ +shared-pa+ +off-p3-qc-sqs+))
               (r32 (+ +shared-pa+ +off-p3-qc-uqs+))
               (r32 (+ +shared-pa+ +off-p3-qc-qdm+))
               (r32 (+ +shared-pa+ +off-p3-qc-nosat+)))
         (list 0 +fpsr-qc+ +fpsr-qc+ +fpsr-qc+ +fpsr-qc+ +fpsr-qc+ 0))
  (check "Part 4: SMULL/SMLAL/UMLAL widening & XTN/SQXTN/UQXTN narrowing"
         (list (rvec4 (+ +shared-pa+ +off-p4-smull+))
               (rvec4 (+ +shared-pa+ +off-p4-smlal+))
               (rvec4 (+ +shared-pa+ +off-p4-umlal+))
               (rvec4 (+ +shared-pa+ +off-p4-xtn+))
               (rvec4 (+ +shared-pa+ +off-p4-sqxtn+))
               (rvec4 (+ +shared-pa+ +off-p4-uqxtn+)))
         '((6 #xFFFFFFF4 2000000 6000000)
           (12 #xFFFFFFE8 4000000 12000000)
           (1001 4002 9003 16004)
           (#x80010005 #x002A7FFF 0 0)
           (#x80007FFF #xE9D204D2 0 0)
           (#x0000FFFF #xFFFFC350 0 0)))
  (check "Part 5: ADDV/SMAXV/SMINV & ADDP/UMINP/FADDP/FMAXP reductions"
         (list (r32 (+ +shared-pa+ +off-p5-addv+))
               (r32 (+ +shared-pa+ +off-p5-smaxv+))
               (r32 (+ +shared-pa+ +off-p5-sminv+))
               (rvec4 (+ +shared-pa+ +off-p5-addp+))
               (rvec4 (+ +shared-pa+ +off-p5-uminp+))
               (rvec4 (+ +shared-pa+ +off-p5-faddp+))
               (rvec4 (+ +shared-pa+ +off-p5-fmaxp+)))
         '(20 42 #xFFFFFFE7
           (3 7 30 70)
           (1 3 10 30)
           (#x40400000 #x40E00000 #x40A00000 #x41200000)
           (#x40000000 #x40800000 #x41200000 #x40F00000)))
  (check "zero unexpected EL1 faults"
         (list (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-el0-neon-simd-slice213)
(format t "nx_horizon_el0_neon_simd_slice213: all passed~%")
