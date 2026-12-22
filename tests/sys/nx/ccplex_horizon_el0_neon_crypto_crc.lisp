;;;; ccplex_horizon_el0_neon_crypto_crc.lisp - Slice 174: Horizon Kernel
;;;;   Live EL0 128-bit NEON ASIMD (FADD.4S, FMUL.4S, FMLA.4S), ARMv8 Crypto
;;;;   Extensions (AESE/AESMC/AESD/AESIMC, PMULL), and CRC32/CRC32C
;;;;   (CRC32B/W/X, CRC32CB/W/X) with Lazy CPACR_EL1.FPEN Trap Recovery.
;;;;   - Core 0 boots in Secure EL3 (TZRAM +tzram-c0+ = #x7C010000):
;;;;     - Configures CNTFRQ_EL0=19200000, HCR_EL2.RW=1, SCR_EL3=#x501.
;;;;     - ERETs to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Enables 4 KiB-granule split MMU (TTBR0 ASID=1 + TTBR1, unique
;;;;       (va >> 12) & #x3F TLB slots).
;;;;     - Leaves CPACR_EL1.FPEN = 0 initially (traps first NEON/Crypto/FP
;;;;       instruction from EL0 with EC == #x07).
;;;;     - Installs VBAR_EL1 (+va-vbar-el1+):
;;;;       - slot 8 (+0x400): EC == #x07 -> enables CPACR_EL1 = #x300000
;;;;         (FPEN=3) + ISB, increments fpen-cnt, records ESR_EL1, leaves
;;;;         ELR_EL1 unchanged so ERET retries the faulting instruction.
;;;;       - All other slots / ECs: record fault count & ESR_EL1, park.
;;;;     - Drops to NS EL0t (SPSR_EL1=0, SP_EL0).
;;;;   - NS EL0t (never executes MRS CurrentEL; writes 0 to +off-el0-cur+):
;;;;     - Executes LDR Q0, [x19, #0] -> triggers Lazy FP/ASIMD Trap (EC=#x07)
;;;;       -> EL1 enables CPACR_EL1.FPEN=3 and retries cleanly (fpen-cnt == 1).
;;;;     - Runs FADD.4S, FMUL.4S, FMLA.4S on 4x f32 lanes, stores Q2/Q3/Q2.
;;;;     - Runs AESE+AESMC and inverse AESIMC+AESD round-trip (NIST FIPS 197
;;;;       round and exact state ^ key round-trip).
;;;;     - Runs PMULL (64x64 -> 128 carry-less polynomial multiply).
;;;;     - Runs CRC32B/W/X and CRC32CB/W/X (Castagnoli) over known vectors.
;;;;     - Writes +done-mark+ (#xD1740000) and parks.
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

;; EL0 backing physical pages
(defconstant +el0-code-pa+     #x80032000)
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
;;   EL0: #x02 (code), #x04 (stack), #x05 (shared)
;;   EL1: #x10 (boot/high/sync), #x14 (VBAR_EL1), #x16 (SP_EL1), #x20 (shared))
(defconstant +va-el1-high+     #xFFFFFFFF80010400)
(defconstant +va-el1-sync+     #xFFFFFFFF80010800)
(defconstant +va-vbar-el1+     #xFFFFFFFF80014000)
(defconstant +va-sp-el1+       #xFFFFFFFF80016800)
(defconstant +va-shared+       #xFFFFFFFF80020000)

(defconstant +va-el0-code+     #x0000000000402000)
(defconstant +va-el0-sp+       #x0000000000404F00)
(defconstant +va-el0-shared+   #x0000000000405000)

;; Page-table descriptor attributes (4 KiB granule, SH=3 IS, AF=1)
(defconstant +pte-table+       #x003)
(defconstant +pte-el1-rw+      #x703)
(defconstant +pte-el1-ro+      #x783)
(defconstant +pte-el0-rw-ng+   #xF43)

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
(defconstant +done-mark+       #xD1740000)

;; Shared RAM mailbox offsets (16-byte aligned for Q-register accesses)
(defconstant +off-q0-in+         #x000)
(defconstant +off-q1-in+         #x010)
(defconstant +off-aes-state-in+  #x020)
(defconstant +off-aes-key-in+    #x030)
(defconstant +off-zero-in+       #x040)
(defconstant +off-pmull-a-in+    #x050)
(defconstant +off-pmull-b-in+    #x060)

(defconstant +off-fadd-out+      #x080)
(defconstant +off-fmul-out+      #x090)
(defconstant +off-fmla-out+      #x0A0)
(defconstant +off-aesmc-out+     #x0B0)
(defconstant +off-aesrt-out+     #x0C0)
(defconstant +off-pmull-out+     #x0D0)

(defconstant +off-el3-cur+       #x100)
(defconstant +off-el1-cur+       #x104)
(defconstant +off-el0-cur+       #x108)
(defconstant +off-fpen-cnt+      #x10C)
(defconstant +off-fpen-esr+      #x110)
(defconstant +off-crc32b-out+    #x114)
(defconstant +off-crc32w-out+    #x118)
(defconstant +off-crc32x-out+    #x11C)
(defconstant +off-crc32cb-out+   #x120)
(defconstant +off-crc32cw-out+   #x124)
(defconstant +off-crc32cx-out+   #x128)
(defconstant +off-fault-cnt+     #x12C)
(defconstant +off-fault-esr+     #x130)
(defconstant +off-done+          #x134)

;; Python-verified reference vectors
(defconstant +crc-seed+          #xFFFFFFFF)
(defconstant +crc-byte+          #xA5)
(defconstant +crc-word+          #x12345678)
(defconstant +crc-dword+         #x0123456789ABCDEF)
(defconstant +want-crc32b+       #x8B414715)
(defconstant +want-crc32w+       #x5092782D)
(defconstant +want-crc32x+       #xBBC41DB8)
(defconstant +want-crc32cb+      #x3A380D14)
(defconstant +want-crc32cw+      #x4DECE20C)
(defconstant +want-crc32cx+      #x9A4F27DC)

(defconstant +pmull-a+           #x0123456789ABCDEF)
(defconstant +pmull-b+           #xFEDCBA9876543210)
(defconstant +want-pmull-lo+     #x40A0789828C810F0)
(defconstant +want-pmull-hi+     #x00E038D8688850B0)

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

(defun r64 (pa)
  (declare (type u64 pa))
  (logior (r32 pa) (ash (r32 (+ pa 4)) 32)))

(defun w128 (pa w0 w1 w2 w3)
  (declare (type u64 pa) (type u32 w0 w1 w2 w3))
  (w32 pa w0)
  (w32 (+ pa 4) w1)
  (w32 (+ pa 8) w2)
  (w32 (+ pa 12) w3))

(defun r128-list (pa)
  (declare (type u64 pa))
  (list (r32 pa) (r32 (+ pa 4)) (r32 (+ pa 8)) (r32 (+ pa 12))))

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

;; 128-bit NEON / Crypto / CRC32 encoders (verified against src/isa/arm/a64/gen/enc.lisp)
(defun a64-ldr-q (qt rn off)
  (declare (type u32 qt rn off))
  (logior #x3DC00000 (ash (ash off -4) 10) (ash rn 5) qt))
(defun a64-str-q (qt rn off)
  (declare (type u32 qt rn off))
  (logior #x3D800000 (ash (ash off -4) 10) (ash rn 5) qt))
(defun a64-fadd-4s (vd vn vm)
  (declare (type u32 vd vn vm))
  (logior #x4E20D400 (ash vm 16) (ash vn 5) vd))
(defun a64-fmul-4s (vd vn vm)
  (declare (type u32 vd vn vm))
  (logior #x6E20DC00 (ash vm 16) (ash vn 5) vd))
(defun a64-fmla-4s (vd vn vm)
  (declare (type u32 vd vn vm))
  (logior #x4E20CC00 (ash vm 16) (ash vn 5) vd))
(defun a64-aese (vd vn)
  (declare (type u32 vd vn))
  (logior #x4E284800 (ash vn 5) vd))
(defun a64-aesd (vd vn)
  (declare (type u32 vd vn))
  (logior #x4E285800 (ash vn 5) vd))
(defun a64-aesmc (vd vn)
  (declare (type u32 vd vn))
  (logior #x4E286800 (ash vn 5) vd))
(defun a64-aesimc (vd vn)
  (declare (type u32 vd vn))
  (logior #x4E287800 (ash vn 5) vd))
(defun a64-pmull (vd vn vm)
  (declare (type u32 vd vn vm))
  (logior #x0EE0E000 (ash vm 16) (ash vn 5) vd))
(defun a64-crc32b (wd wn wm)
  (declare (type u32 wd wn wm))
  (logior #x1AC04000 (ash wm 16) (ash wn 5) wd))
(defun a64-crc32w (wd wn wm)
  (declare (type u32 wd wn wm))
  (logior #x1AC04800 (ash wm 16) (ash wn 5) wd))
(defun a64-crc32x (wd wn xm)
  (declare (type u32 wd wn xm))
  (logior #x9AC04C00 (ash xm 16) (ash wn 5) wd))
(defun a64-crc32cb (wd wn wm)
  (declare (type u32 wd wn wm))
  (logior #x1AC05000 (ash wm 16) (ash wn 5) wd))
(defun a64-crc32cw (wd wn wm)
  (declare (type u32 wd wn wm))
  (logior #x1AC05800 (ash wm 16) (ash wn 5) wd))
(defun a64-crc32cx (wd wn xm)
  (declare (type u32 wd wn xm))
  (logior #x9AC05C00 (ash xm 16) (ash wn 5) wd))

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
  ;; TTBR0_EL1 (ASID=1): EL0 code/stack/shared + temp EL1 identity page
  (w64 (+ +pt0-l1+    (* 0 8))    (logior +pt0-l2-lo+  +pte-table+))
  (w64 (+ +pt0-l2-lo+ (* 2 8))    (logior +pt0-l3-lo+  +pte-table+))
  (w64 (+ +pt0-l3-lo+ (* 2 8))    (logior +el0-code-pa+ +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 4 8))    (logior +el0-stk-pa+  +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 5 8))    (logior +shared-pa+   +pte-el0-rw-ng+))
  (w64 (+ +pt0-l1+    (* 2 8))    (logior +pt0-l2-id+  +pte-table+))
  (w64 (+ +pt0-l2-id+ (* 0 8))    (logior +pt0-l3-id+  +pte-table+))
  (w64 (+ +pt0-l3-id+ (* #x10 8)) (logior +el1-boot-pa+ +pte-el1-ro+))
  ;; TTBR1_EL1 (T1SZ=25): kernel high VA #xFFFFFFFF_80000000 is L1[#x1FE]
  (w64 (+ +pt1-l1+ (* #x1FE 8)) (logior +pt1-l2+      +pte-table+))
  (w64 (+ +pt1-l2+ (* 0 8))     (logior +pt1-l3+      +pte-table+))
  (w64 (+ +pt1-l3+ (* #x10 8))  (logior +el1-boot-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x14 8))  (logior +vbar-el1-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x16 8))  (logior #x80016000    +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x20 8))  (logior +shared-pa+   +pte-el1-rw+)))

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

  ;; High-VA EL1h setup: install VBAR_EL1/SP_EL1, keep CPACR_EL1.FPEN=0, drop to EL0t
  (emit-at +el1-high-pa+)
  (emit-imm64 10 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 10))
  (emit-imm64 10 +va-sp-el1+)
  (emit (a64-mov-sp 10))
  (emit-imm32 10 0)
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

  ;; VBAR_EL1: slot 8 (+0x400) -> sync handler; all others fault-park
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el1-pa+ (* slot #x80)))
    (if (= slot 8)
        (progn
          (emit-imm64 10 +va-el1-sync+)
          (emit (a64-br 10)))
        (emit-fault-park +va-shared+ (a64-mrs-esr-el1 11))))

  ;; High-VA EL1 sync handler: handle EC == #x07 (Lazy FP/ASIMD Trap)
  (emit-at +el1-sync-pa+)
  (let ((b-not-fp 0))
    (declare (type u64 b-not-fp))
    (emit (a64-mrs-esr-el1 10))
    (emit-imm64 12 +va-shared+)
    (emit (a64-lsr-w-26 11 10))
    (emit (a64-cmp-w-imm 11 #x07))
    (setq b-not-fp *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-strw 10 12 +off-fpen-esr+))
    (emit-imm32 13 +cpacr-fpen-on+)
    (emit (a64-msr-cpacr-el1 13))
    (emit +insn-isb+)
    (emit (a64-ldrw 13 12 +off-fpen-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-fpen-cnt+))
    (emit +insn-eret+)

    (patch-b-ne b-not-fp *emit-pc*)
    (emit-fault-park +va-shared+ (a64-mrs-esr-el1 11))))

(defun emit-el0 ()
  (emit-at +el0-code-pa+)
  ;; x19 = EL0 shared mailbox VA
  (emit-imm64 19 +va-el0-shared+)
  ;; Record EL0 privilege level (0) without executing MRS CurrentEL at EL0
  (emit-imm32 20 0)
  (emit (a64-strw 20 19 +off-el0-cur+))

  ;; 1) First NEON load with CPACR_EL1.FPEN=0 -> triggers EC=#x07 trap & retry
  (emit (a64-ldr-q 0 19 +off-q0-in+))
  (emit (a64-ldr-q 1 19 +off-q1-in+))

  ;; 2) 128-bit NEON ASIMD: FADD.4S, FMUL.4S, FMLA.4S
  (emit (a64-fadd-4s 2 0 1))
  (emit (a64-str-q 2 19 +off-fadd-out+))
  (emit (a64-fmul-4s 3 0 1))
  (emit (a64-str-q 3 19 +off-fmul-out+))
  (emit (a64-fmla-4s 2 0 1))
  (emit (a64-str-q 2 19 +off-fmla-out+))

  ;; 3) ARMv8 Crypto AES round (AESE + AESMC) and inverse round-trip (AESIMC + AESD)
  (emit (a64-ldr-q 4 19 +off-aes-state-in+))
  (emit (a64-ldr-q 5 19 +off-aes-key-in+))
  (emit (a64-ldr-q 6 19 +off-zero-in+))
  (emit (a64-aese 4 5))
  (emit (a64-aesmc 4 4))
  (emit (a64-str-q 4 19 +off-aesmc-out+))
  (emit (a64-aesimc 4 4))
  (emit (a64-aesd 4 6))
  (emit (a64-str-q 4 19 +off-aesrt-out+))

  ;; 4) ARMv8 Crypto PMULL (64x64 -> 128 carry-less polynomial multiply)
  (emit (a64-ldr-q 8 19 +off-pmull-a-in+))
  (emit (a64-ldr-q 9 19 +off-pmull-b-in+))
  (emit (a64-pmull 10 8 9))
  (emit (a64-str-q 10 19 +off-pmull-out+))

  ;; 5) CRC32B/W/X and CRC32CB/W/X (Castagnoli)
  (emit-imm32 20 +crc-seed+)
  (emit-imm32 21 +crc-byte+)
  (emit-imm32 22 +crc-word+)
  (emit-imm64 23 +crc-dword+)

  (emit (a64-crc32b 24 20 21))
  (emit (a64-strw 24 19 +off-crc32b-out+))
  (emit (a64-crc32w 24 20 22))
  (emit (a64-strw 24 19 +off-crc32w-out+))
  (emit (a64-crc32x 24 20 23))
  (emit (a64-strw 24 19 +off-crc32x-out+))

  (emit (a64-crc32cb 24 20 21))
  (emit (a64-strw 24 19 +off-crc32cb-out+))
  (emit (a64-crc32cw 24 20 22))
  (emit (a64-strw 24 19 +off-crc32cw-out+))
  (emit (a64-crc32cx 24 20 23))
  (emit (a64-strw 24 19 +off-crc32cx-out+))

  ;; Completion marker and park
  (emit-imm32 20 +done-mark+)
  (emit (a64-strw 20 19 +off-done+))
  (emit (a64-b 0)))

(defun test-horizon-el0-neon-crypto-crc ()
  (sys.nx.soc:soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)

  ;; Zero shared mailbox page prefix
  (dotimes (i 96)
    (w32 (+ +shared-pa+ (* i 4)) 0))

  ;; Populate input vectors in shared RAM
  (w128 (+ +shared-pa+ +off-q0-in+) #x3F800000 #x40000000 #x40400000 #x40800000) ; [1.0, 2.0, 3.0, 4.0]
  (w128 (+ +shared-pa+ +off-q1-in+) #x3F000000 #x3FC00000 #x40200000 #x40600000) ; [0.5, 1.5, 2.5, 3.5]
  (w128 (+ +shared-pa+ +off-aes-state-in+) #x33221100 #x77665544 #xBBAA9988 #xFFEEDDCC)
  (w128 (+ +shared-pa+ +off-aes-key-in+)   #x03020100 #x07060504 #x0B0A0908 #x0F0E0D0C)
  (w128 (+ +shared-pa+ +off-zero-in+)      0 0 0 0)
  (w64  (+ +shared-pa+ +off-pmull-a-in+)   +pmull-a+)
  (w64  (+ +shared-pa+ +off-pmull-b-in+)   +pmull-b+)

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
    (loop while (and (< steps 4000)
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
  (check "lazy CPACR_EL1.FPEN trap recovery (cnt=1, EC=#x07)"
         (list (r32 (+ +shared-pa+ +off-fpen-cnt+))
               (ash (r32 (+ +shared-pa+ +off-fpen-esr+)) -26))
         '(1 #x07))
  (check "NEON FADD.4S (1.5, 3.5, 5.5, 7.5)"
         (r128-list (+ +shared-pa+ +off-fadd-out+))
         '(#x3FC00000 #x40600000 #x40B00000 #x40F00000))
  (check "NEON FMUL.4S (0.5, 3.0, 7.5, 14.0)"
         (r128-list (+ +shared-pa+ +off-fmul-out+))
         '(#x3F000000 #x40400000 #x40F00000 #x41600000))
  (check "NEON FMLA.4S (2.0, 6.5, 13.0, 21.5)"
         (r128-list (+ +shared-pa+ +off-fmla-out+))
         '(#x40000000 #x40D00000 #x41500000 #x41AC0000))
  (check "AES round (AESE + AESMC)"
         (r128-list (+ +shared-pa+ +off-aesmc-out+))
         '(#x1564725F #x92BCF557 #x293BBEF7 #x1AF9B91D))
  (check "AES inverse round-trip (AESIMC + AESD == state ^ key)"
         (r128-list (+ +shared-pa+ +off-aesrt-out+))
         '(#x30201000 #x70605040 #xB0A09080 #xF0E0D0C0))
  (check "PMULL 64x64->128 carry-less multiply"
         (list (r64 (+ +shared-pa+ +off-pmull-out+))
               (r64 (+ +shared-pa+ +off-pmull-out+ 8)))
         (list +want-pmull-lo+ +want-pmull-hi+))
  (check "CRC32B/CRC32W/CRC32X"
         (list (r32 (+ +shared-pa+ +off-crc32b-out+))
               (r32 (+ +shared-pa+ +off-crc32w-out+))
               (r32 (+ +shared-pa+ +off-crc32x-out+)))
         (list +want-crc32b+ +want-crc32w+ +want-crc32x+))
  (check "CRC32CB/CRC32CW/CRC32CX (Castagnoli)"
         (list (r32 (+ +shared-pa+ +off-crc32cb-out+))
               (r32 (+ +shared-pa+ +off-crc32cw-out+))
               (r32 (+ +shared-pa+ +off-crc32cx-out+)))
         (list +want-crc32cb+ +want-crc32cw+ +want-crc32cx+))
  (check "zero unexpected EL1 faults"
         (list (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-el0-neon-crypto-crc)
(format t "nx_ccplex_horizon_el0_neon_crypto_crc: all passed~%")
