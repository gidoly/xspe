;;;; ccplex_horizon_demand_cow_faults.lisp - Slice 194: Horizon OS EL0
;;;;   Demand-Paging / Copy-on-Write Data Abort (EC=#x24), UXN Instruction
;;;;   Abort (EC=#x20), Unmapped Translation Fault Recovery, and
;;;;   AT S1E0R / AT S1E0W PAR_EL1 Probing.
;;;;   - Core 0 boots in Secure EL3 (SecMon) at TZRAM (+tzram+ = #x7C010000):
;;;;     1. Sets CNTFRQ_EL0=19200000, HCR_EL2.RW=1 (#x80000000), SCR_EL3=#x501,
;;;;        installs VBAR_EL3, and ERETs to NS EL1h at +el1-boot+ (#x80010000).
;;;;   - NS EL1h (Horizon OS memory manager):
;;;;     1. Builds 4 KiB-granule split MMU tables (T0SZ=25, T1SZ=25, AS=0,
;;;;        ASID=1 in TTBR0_EL1[55:48], kernel high-half in TTBR1_EL1) with
;;;;        collision-free 64-entry TLB slots ((va >> 12) & #x3F):
;;;;        - EL0 slots: 0 (code), 1 (stack), 2 (shared mailbox),
;;;;          4 (demand: initially UNMAPPED L3[4]=0),
;;;;          5 (COW: initially RO AP=11 -> +cow-src-pa+),
;;;;          6 (NX data page: UXN=1, AP=01 -> +nx-data-pa+)
;;;;        - EL1 slots: #x07 (+pt0-l3-lo+), #x10 (boot/high),
;;;;          #x14 (VBAR_EL1 + full sync handler at +0x800), #x17 (SP_EL1),
;;;;          #x20 (shared mailbox), #x34 (+demand-pa+), #x35 (+cow-src-pa+),
;;;;          #x36 (+cow-dst-pa+)
;;;;     2. Vector slots (+0x200, +0x280, +0x400, +0x480) are tiny branch
;;;;        stubs (<= 4 insns); full sync handler lives at +vbar-el1-pa+ + #x800.
;;;;     3. ERETs to EL0t to trigger and recover from three live faults:
;;;;        - Fault 1 (Demand Paging): LDR from unmapped VA #x00404000 ->
;;;;          EC=#x24, WnR=0, DFSC=#x07, FAR_EL1=#x00404000. Handler maps L3[4]
;;;;          to +demand-pa+ (#xD00D0194), executes DSB ISHST + TLBI VAE1IS +
;;;;          ISB, and ERETs directly back to the faulting LDR.
;;;;        - Fault 2 (Copy-on-Write): LDR from RO VA #x00405000 succeeds
;;;;          (#xC0FFEE94); STR #xC0FFEE95 faults with EC=#x24, WnR=1,
;;;;          DFSC=#x0F, FAR_EL1=#x00405000. Handler probes AT S1E0R/AT S1E0W
;;;;          (verifying F=1 on write while RO), copies word from +cow-src-pa+
;;;;          to +cow-dst-pa+, remaps L3[5] RW (AP=01), runs DSB ISHST +
;;;;          TLBI VAE1IS + ISB, probes AT S1E0R/AT S1E0W again (verifying F=0
;;;;          with +cow-dst-pa+), and ERETs back to the faulting STR.
;;;;        - Fault 3 (UXN Instruction Abort): BLR to UXN=1 VA #x00406000 ->
;;;;          EC=#x20, IFSC=#x0F, FAR_EL1=#x00406000. Handler records the fault,
;;;;          sets ELR_EL1 := X30, and ERETs safely back to the caller.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+            #xFFFFFFFF)
(defconstant +car+            #x60006000)
(defconstant +flow+           #x60007000)
(defconstant +sb+             #x6000C000)
(defconstant +pmc+            #x7000E400)

;; TZRAM layout
(defconstant +tzram+          #x7C010000)
(defconstant +vbar-el3+       #x7C011000)
(defconstant +sp-el3+         #x7C013000)

;; Physical DRAM layout
(defconstant +el1-boot+       #x80010000)
(defconstant +el1-high-pa+    #x80010400)
(defconstant +vbar-el1-pa+    #x80014000)
(defconstant +el1-sync-pa+    (+ +vbar-el1-pa+ #x800))
(defconstant +sp-el1-pa+      #x80017800)
(defconstant +shared-pa+      #x80020000)

;; Backing physical pages
(defconstant +el0-code-pa+    #x80030000)
(defconstant +el0-stk-pa+     #x80031000)
(defconstant +demand-pa+      #x80034000)
(defconstant +cow-src-pa+     #x80035000)
(defconstant +cow-dst-pa+     #x80036000)
(defconstant +nx-data-pa+     #x80037000)

;; 4 KiB-granule Stage-1 page tables (+pt0-l3-lo+ at #x80047000 -> TLB slot #x07)
(defconstant +pt0-l1+         #x80040000)
(defconstant +pt0-l2-lo+      #x80041000)
(defconstant +pt0-l2-id+      #x80043000)
(defconstant +pt0-l3-id+      #x80044000)
(defconstant +pt0-l3-lo+      #x80047000)
(defconstant +pt1-l1+         #x80048000)
(defconstant +pt1-l2+         #x80049000)
(defconstant +pt1-l3+         #x8004A000)

;; Virtual addresses (unique (va >> 12) & #x3F slots across EL0 & EL1)
;; EL1 slots: #x07, #x10, #x14, #x17, #x20, #x34, #x35, #x36
(defconstant +va-el1-high+    #xFFFFFFFF80010400)
(defconstant +va-vbar-el1+    #xFFFFFFFF80014000)
(defconstant +va-el1-sync+    (+ +va-vbar-el1+ #x800))
(defconstant +va-sp-el1+      #xFFFFFFFF80017800)
(defconstant +va-shared+      #xFFFFFFFF80020000)
(defconstant +va-demand+      #xFFFFFFFF80034000)
(defconstant +va-cow-src+     #xFFFFFFFF80035000)
(defconstant +va-cow-dst+     #xFFFFFFFF80036000)
(defconstant +va-pt0-l3-lo+   #xFFFFFFFF80047000)

;; EL0 slots: 0, 1, 2, 4, 5, 6
(defconstant +va-el0-code+    #x0000000000400000)
(defconstant +va-el0-sp+      #x0000000000401F00)
(defconstant +va-el0-shared+  #x0000000000402000)
(defconstant +va-user-demand+ #x0000000000404000)
(defconstant +va-user-cow+    #x0000000000405000)
(defconstant +va-user-nx+     #x0000000000406000)

;; Page-table descriptor attributes (4 KiB granule, AttrIndx=0 Normal WB, SH=3 IS, AF=1)
(defconstant +pte-table+         #x003)
(defconstant +pte-el1-rw+        #x703) ; AP=00 (EL1 RW), nG=0
(defconstant +pte-el1-ro+        #x783) ; AP=10 (EL1 RO), nG=0
(defconstant +pte-el0-rw-ng+     #xF43) ; AP=01 (EL0 RW), nG=1
(defconstant +pte-el0-ro-ng+     #xFC3) ; AP=11 (EL0 RO), nG=1
(defconstant +pte-el0-rw-uxn-ng+ (logior (ash 1 54) #xF43)) ; UXN=1, AP=01, nG=1

;; ASID-tagged TTBR0_EL1 (8-bit ASID=1 in [55:48] with TCR_EL1.AS=0)
(defconstant +asid-a+         1)
(defconstant +ttbr0-a+        #x0001000080040000)

;; System register constants
(defconstant +cntfrq-19m2+    19200000)
(defconstant +tcr-val+        #x0000000080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, AS=0
(defconstant +mair-val+       #x00000000000000FF) ; AttrIndx0 = Normal WB RA/WA
(defconstant +sctlr-on+       #x00001005)         ; M=1, C=1, I=1
(defconstant +scr-el3-ns+     #x00000501)         ; NS=1, HCE=1, RW=1
(defconstant +hcr-el2-rw+     #x80000000)         ; RW=1

;; Exception syndrome constants
(defconstant +ec-iabt-lo+     #x20) ; Instruction Abort from Lower EL
(defconstant +ec-dabt-lo+     #x24) ; Data Abort from Lower EL
(defconstant +fsc-trans-l3+   #x07) ; Level-3 Translation Fault
(defconstant +fsc-perm-l3+    #x0F) ; Level-3 Permission Fault

;; Expected AT S1E0R / AT S1E0W PAR_EL1 values on VA #x00405000
;; Success: Attr=#xFF [63:56], PA[47:12], RES1 bit 11, NS bit 9, SH=3 [8:7], F=0
;; Fault:   RES1 bit 11, FST=#x0F [6:1], F=1 -> #x81F
(defconstant +par-r-before-want+ (logior (ash #xFF 56) +cow-src-pa+ #xB80))
(defconstant +par-w-before-want+ (logior #x801 (ash +fsc-perm-l3+ 1)))
(defconstant +par-r-after-want+  (logior (ash #xFF 56) +cow-dst-pa+ #xB80))
(defconstant +par-w-after-want+  (logior (ash #xFF 56) +cow-dst-pa+ #xB80))

;; Test payloads & completion sentinel
(defconstant +demand-seed+    #xD00D0194)
(defconstant +cow-old-val+    #xC0FFEE94)
(defconstant +cow-new-val+    #xC0FFEE95)
(defconstant +done-mark+      #xCAFE1940)

;; Shared mailbox offsets at +shared-pa+ / +va-shared+ / +va-el0-shared+
(defconstant +off-done+          #x00)
(defconstant +off-demand-val+    #x04)
(defconstant +off-cow-before+    #x08)
(defconstant +off-cow-after+     #x0C)
(defconstant +off-demand-cnt+    #x10)
(defconstant +off-demand-esr+    #x14)
(defconstant +off-demand-far+    #x18)
(defconstant +off-cow-cnt+       #x20)
(defconstant +off-cow-esr+       #x24)
(defconstant +off-cow-far+       #x28)
(defconstant +off-nx-cnt+        #x30)
(defconstant +off-nx-esr+        #x34)
(defconstant +off-nx-far+        #x38)
(defconstant +off-par-r-before+  #x40)
(defconstant +off-par-w-before+  #x48)
(defconstant +off-par-r-after+   #x50)
(defconstant +off-par-w-after+   #x58)
(defconstant +off-unexp-cnt+     #x60)
(defconstant +off-unexp-esr+     #x64)
(defconstant +off-nx-recovered+  #x68)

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
(defun a64-ubfx-w (rd rn lsb width)
  (declare (type u32 rd rn lsb width))
  (logior #x53000000 (ash lsb 16) (ash (+ lsb width -1) 10) (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)
  (declare (type u32 rn imm))
  (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-cmp-x (rn rm)
  (declare (type u32 rn rm))
  (logior #xEB00001F (ash rm 16) (ash rn 5)))
(defun a64-b (off-words)
  (declare (type integer off-words))
  (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)
  (declare (type integer off-words))
  (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)
  (declare (type integer off-words))
  (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbz-w (rt off-words)
  (declare (type u32 rt) (type integer off-words))
  (logior #x34000000 (ash (logand off-words #x7FFFF) 5) rt))
(defun a64-cbnz-w (rt off-words)
  (declare (type u32 rt) (type integer off-words))
  (logior #x35000000 (ash (logand off-words #x7FFFF) 5) rt))
(defun a64-br (rn)
  (declare (type u32 rn))
  (logior #xD61F0000 (ash rn 5)))
(defun a64-blr (rn)
  (declare (type u32 rn))
  (logior #xD63F0000 (ash rn 5)))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-strx (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-msr-cntfrq-el0 (rt) (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-msr-sp-el0 (rt)     (declare (type u32 rt)) (logior #xD5184100 rt))
(defun a64-msr-vbar-el3 (rt)   (declare (type u32 rt)) (logior #xD51EC000 rt))
(defun a64-msr-vbar-el1 (rt)   (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-scr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-hcr-el2 (rt)    (declare (type u32 rt)) (logior #xD51C1100 rt))
(defun a64-msr-spsr-el3 (rt)   (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-msr-spsr-el1 (rt)   (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)    (declare (type u32 rt)) (logior #xD5184020 rt))
(defun a64-mrs-esr-el1 (rt)    (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-mrs-far-el1 (rt)    (declare (type u32 rt)) (logior #xD5386000 rt))
(defun a64-mrs-par-el1 (rt)    (declare (type u32 rt)) (logior #xD5387400 rt))
(defun a64-msr-mair-el1 (rt)   (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)  (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)  (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)    (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)  (declare (type u32 rt)) (logior #xD5181000 rt))
;; AT S1E0R: SYS #0, C7, C8, #2, Xt  -> #xD5087840 | rt
;; AT S1E0W: SYS #0, C7, C8, #3, Xt  -> #xD5087860 | rt
(defun a64-at-s1e0r (rt)       (declare (type u32 rt)) (logior #xD5087840 rt))
(defun a64-at-s1e0w (rt)       (declare (type u32 rt)) (logior #xD5087860 rt))
;; TLBI VAE1IS: SYS #0, C8, C3, #1, Xt -> #xD5088320 | rt
(defun a64-tlbi-vae1is (rt)    (declare (type u32 rt)) (logior #xD5088320 rt))

(defconstant +insn-dsb-ishst+ #xD5033A9F)
(defconstant +insn-dsb-ish+   #xD5033B9F)
(defconstant +insn-isb+       #xD5033FDF)
(defconstant +insn-eret+      #xD69F03E0)
(defconstant +insn-ret+       #xD65F03C0)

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
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-imm64 (rd val)
  (declare (type u32 rd) (type u64 val))
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((w1 (logand (ash val -16) #xFFFF))
        (w2 (logand (ash val -32) #xFFFF))
        (w3 (logand (ash val -48) #xFFFF)))
    (when (/= w1 0) (emit (a64-movk rd w1 1)))
    (when (/= w2 0) (emit (a64-movk rd w2 2)))
    (when (/= w3 0) (emit (a64-movk rd w3 3)))))

(defun patch-b (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b (ash (- target-pa branch-pa) -2))))

(defun patch-b-eq (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b-eq (ash (- target-pa branch-pa) -2))))

(defun patch-b-ne (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b-ne (ash (- target-pa branch-pa) -2))))

(defun patch-cbz (branch-pa rt target-pa)
  (declare (type u64 branch-pa target-pa) (type u32 rt))
  (w32 branch-pa (a64-cbz-w rt (ash (- target-pa branch-pa) -2))))

(defun patch-cbnz (branch-pa rt target-pa)
  (declare (type u64 branch-pa target-pa) (type u32 rt))
  (w32 branch-pa (a64-cbnz-w rt (ash (- target-pa branch-pa) -2))))

;; Build 4 KiB-granule split Stage-1 translation tables (ASID=1 + kernel TTBR1)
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
  ;; TTBR0_EL1 (ASID=1, nG=1): EL0 slots 0, 1, 2, 4 (unmapped), 5 (RO COW), 6 (UXN)
  (w64 (+ +pt0-l1+    (* 0 8)) (logior +pt0-l2-lo+ +pte-table+))
  (w64 (+ +pt0-l2-lo+ (* 2 8)) (logior +pt0-l3-lo+ +pte-table+))
  (w64 (+ +pt0-l3-lo+ (* 0 8)) (logior +el0-code-pa+ +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 1 8)) (logior +el0-stk-pa+  +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 2 8)) (logior +shared-pa+   +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 4 8)) 0) ; Demand page: initially unmapped
  (w64 (+ +pt0-l3-lo+ (* 5 8)) (logior +cow-src-pa+ +pte-el0-ro-ng+))
  (w64 (+ +pt0-l3-lo+ (* 6 8)) (logior +nx-data-pa+ +pte-el0-rw-uxn-ng+))
  ;; Temporary identity page at #x80010000 for enabling MMU (slot #x10)
  (w64 (+ +pt0-l1+    (* 2 8))    (logior +pt0-l2-id+ +pte-table+))
  (w64 (+ +pt0-l2-id+ (* 0 8))    (logior +pt0-l3-id+ +pte-table+))
  (w64 (+ +pt0-l3-id+ (* #x10 8)) (logior +el1-boot+  +pte-el1-ro+))
  ;; Kernel TTBR1_EL1 (T1SZ=25): VA #xFFFFFFFF_80000000 is L1[#x1FE]
  (w64 (+ +pt1-l1+ (* #x1FE 8)) (logior +pt1-l2+ +pte-table+))
  (w64 (+ +pt1-l2+ (* 0 8))     (logior +pt1-l3+ +pte-table+))
  (w64 (+ +pt1-l3+ (* #x10 8))  (logior +el1-boot+    +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x14 8))  (logior +vbar-el1-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x17 8))  (logior #x80017000    +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x20 8))  (logior +shared-pa+   +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x34 8))  (logior +demand-pa+   +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x35 8))  (logior +cow-src-pa+  +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x36 8))  (logior +cow-dst-pa+  +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x47 8))  (logior +pt0-l3-lo+   +pte-el1-rw+)))

;; Secure EL3 (SecMon) entry: configure timers, HCR_EL2.RW=1, SCR_EL3, ERET to NS EL1h
(defun emit-el3-secmon ()
  (emit-at +tzram+)
  (emit-imm32 0 +sp-el3+)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +cntfrq-19m2+)
  (emit (a64-msr-cntfrq-el0 0))
  (emit-imm32 0 +hcr-el2-rw+)
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 +scr-el3-ns+)
  (emit (a64-msr-scr-el3 0))
  (emit-imm32 0 +vbar-el3+)
  (emit (a64-msr-vbar-el3 0))
  (emit +insn-isb+)
  (emit-imm32 0 #x05) ; NS EL1h
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 +el1-boot+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-eret+)
  ;; Minimal VBAR_EL3 trap stub
  (dolist (off '(#x000 #x200 #x280 #x400 #x480))
    (emit-at (+ +vbar-el3+ off))
    (emit (a64-b 0))))

;; NS EL1h low identity boot: enable 4 KiB split MMU and jump to high-half
(defun emit-el1-boot ()
  (emit-at +el1-boot+)
  (emit-imm64 0 +mair-val+)
  (emit (a64-msr-mair-el1 0))
  (emit-imm64 0 +tcr-val+)
  (emit (a64-msr-tcr-el1 0))
  (emit-imm64 0 +ttbr0-a+)
  (emit (a64-msr-ttbr0-el1 0))
  (emit-imm64 0 +pt1-l1+)
  (emit (a64-msr-ttbr1-el1 0))
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)
  (emit-imm32 0 +sctlr-on+)
  (emit (a64-msr-sctlr-el1 0))
  (emit +insn-isb+)
  (emit-imm64 0 +va-el1-high+)
  (emit (a64-br 0)))

;; NS EL1h high-half init: install SP_EL1, VBAR_EL1, SP_EL0, and ERET to EL0t
(defun emit-el1-high ()
  (emit-at +el1-high-pa+)
  (emit-imm64 0 +va-sp-el1+)
  (emit (a64-mov-sp 0))
  (emit-imm64 0 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 0))
  (emit +insn-isb+)
  (emit-imm64 0 +va-el0-sp+)
  (emit (a64-msr-sp-el0 0))
  (emit-imm32 0 #x00) ; EL0t
  (emit (a64-msr-spsr-el1 0))
  (emit-imm64 0 +va-el0-code+)
  (emit (a64-msr-elr-el1 0))
  (emit +insn-eret+))

;; Tiny VBAR_EL1 vector stubs (<= 4 insns per 128-byte slot)
(defun emit-el1-vectors ()
  (dolist (off '(#x200 #x280 #x480))
    (emit-at (+ +vbar-el1-pa+ off))
    (emit-imm64 8 +va-shared+)
    (emit (a64-mrs-esr-el1 9))
    (emit (a64-strw 9 8 +off-unexp-esr+))
    (emit (a64-b 0)))
  ;; Lower EL Synchronous (+0x400): jump straight to full handler at +0x800
  (emit-at (+ +vbar-el1-pa+ #x400))
  (emit (a64-b (ash (- +el1-sync-pa+ (+ +vbar-el1-pa+ #x400)) -2))))

;; Full NS EL1h synchronous fault handler at +vbar-el1-pa+ + #x800
;; Preserves EL0 registers X20..X24 and X30; uses scratch X8..X15 only.
(defun emit-el1-sync-handler ()
  (let (br-not-dabt br-not-demand br-not-cow br-not-iabt br-not-nx
        lbl-unexp lbl-cow lbl-nx)
    (emit-at +el1-sync-pa+)
    (emit-imm64 8 +va-shared+)
    (emit (a64-mrs-esr-el1 9))          ; W9 = ESR_EL1
    (emit (a64-mrs-far-el1 10))         ; X10 = FAR_EL1
    (emit (a64-ubfx-w 11 9 26 6))       ; W11 = EC

    ;; --- Check Data Abort from Lower EL (EC = #x24) ---
    (emit (a64-cmp-w-imm 11 +ec-dabt-lo+))
    (setq br-not-dabt *emit-pc*)
    (emit 0)

    (emit (a64-ubfx-w 12 9 0 6))        ; W12 = DFSC
    (emit (a64-ubfx-w 13 9 6 1))        ; W13 = WnR

    ;; Fault 1: Demand Paging (DFSC=#x07, WnR=0, FAR=#x00404000)
    (emit (a64-cmp-w-imm 12 +fsc-trans-l3+))
    (setq br-not-demand *emit-pc*)
    (emit 0)
    (emit (a64-cbnz-w 13 0))            ; patch to unexpected if WnR != 0
    (let ((br-demand-wnr (- *emit-pc* 4)))
      (emit-imm64 14 +va-user-demand+)
      (emit (a64-cmp-x 10 14))
      (let ((br-demand-far *emit-pc*))
        (emit 0)
        ;; Record demand fault
        (emit (a64-ldrw 14 8 +off-demand-cnt+))
        (emit (a64-addw-imm 14 14 1))
        (emit (a64-strw 14 8 +off-demand-cnt+))
        (emit (a64-strw 9 8 +off-demand-esr+))
        (emit (a64-strx 10 8 +off-demand-far+))
        ;; Map L3[4] -> +demand-pa+ with EL0 RW nG=1
        (emit-imm64 14 +va-pt0-l3-lo+)
        (emit-imm64 15 (logior +demand-pa+ +pte-el0-rw-ng+))
        (emit (a64-strx 15 14 (* 4 8)))
        (emit +insn-dsb-ishst+)
        (emit-imm64 14 (logior (ash +asid-a+ 48) (ash +va-user-demand+ -12)))
        (emit (a64-tlbi-vae1is 14))
        (emit +insn-dsb-ish+)
        (emit +insn-isb+)
        ;; ERET directly back to faulting LDR (ELR_EL1 unchanged)
        (emit +insn-eret+)

        ;; Fault 2: Copy-on-Write (DFSC=#x0F, WnR=1, FAR=#x00405000)
        (setq lbl-cow *emit-pc*)
        (emit (a64-cmp-w-imm 12 +fsc-perm-l3+))
        (setq br-not-cow *emit-pc*)
        (emit 0)
        (let ((br-cow-wnr *emit-pc*))
          (emit (a64-cbz-w 13 0))       ; patch to unexpected if WnR == 0
          (emit-imm64 14 +va-user-cow+)
          (emit (a64-cmp-x 10 14))
          (let ((br-cow-far *emit-pc*))
            (emit 0)
            ;; Record COW fault
            (emit (a64-ldrw 14 8 +off-cow-cnt+))
            (emit (a64-addw-imm 14 14 1))
            (emit (a64-strw 14 8 +off-cow-cnt+))
            (emit (a64-strw 9 8 +off-cow-esr+))
            (emit (a64-strx 10 8 +off-cow-far+))
            ;; Probe AT S1E0R & AT S1E0W BEFORE COW remap (expect W fault F=1)
            (emit-imm64 14 +va-user-cow+)
            (emit (a64-at-s1e0r 14))
            (emit (a64-mrs-par-el1 15))
            (emit (a64-strx 15 8 +off-par-r-before+))
            (emit (a64-at-s1e0w 14))
            (emit (a64-mrs-par-el1 15))
            (emit (a64-strx 15 8 +off-par-w-before+))
            ;; Copy word from +cow-src-pa+ to +cow-dst-pa+
            (emit-imm64 14 +va-cow-src+)
            (emit (a64-ldrw 15 14 0))
            (emit-imm64 14 +va-cow-dst+)
            (emit (a64-strw 15 14 0))
            ;; Remap L3[5] -> +cow-dst-pa+ with EL0 RW (AP=01, nG=1)
            (emit-imm64 14 +va-pt0-l3-lo+)
            (emit-imm64 15 (logior +cow-dst-pa+ +pte-el0-rw-ng+))
            (emit (a64-strx 15 14 (* 5 8)))
            (emit +insn-dsb-ishst+)
            (emit-imm64 14 (logior (ash +asid-a+ 48) (ash +va-user-cow+ -12)))
            (emit (a64-tlbi-vae1is 14))
            (emit +insn-dsb-ish+)
            (emit +insn-isb+)
            ;; Probe AT S1E0R & AT S1E0W AFTER COW remap (expect both F=0 -> +cow-dst-pa+)
            (emit-imm64 14 +va-user-cow+)
            (emit (a64-at-s1e0r 14))
            (emit (a64-mrs-par-el1 15))
            (emit (a64-strx 15 8 +off-par-r-after+))
            (emit (a64-at-s1e0w 14))
            (emit (a64-mrs-par-el1 15))
            (emit (a64-strx 15 8 +off-par-w-after+))
            ;; ERET directly back to faulting STR (ELR_EL1 unchanged)
            (emit +insn-eret+)

            ;; Fault 3: UXN Instruction Abort (EC=#x20, IFSC=#x0F, FAR=#x00406000)
            (setq lbl-nx *emit-pc*)
            (emit (a64-cmp-w-imm 11 +ec-iabt-lo+))
            (setq br-not-iabt *emit-pc*)
            (emit 0)
            (emit (a64-ubfx-w 12 9 0 6)) ; W12 = IFSC
            (emit (a64-cmp-w-imm 12 +fsc-perm-l3+))
            (setq br-not-nx *emit-pc*)
            (emit 0)
            (emit-imm64 14 +va-user-nx+)
            (emit (a64-cmp-x 10 14))
            (let ((br-nx-far *emit-pc*))
              (emit 0)
              ;; Record UXN abort and recover by setting ELR_EL1 := X30
              (emit (a64-ldrw 14 8 +off-nx-cnt+))
              (emit (a64-addw-imm 14 14 1))
              (emit (a64-strw 14 8 +off-nx-cnt+))
              (emit (a64-strw 9 8 +off-nx-esr+))
              (emit (a64-strx 10 8 +off-nx-far+))
              (emit (a64-msr-elr-el1 30))
              (emit +insn-eret+)

              ;; Unexpected synchronous fault trap
              (setq lbl-unexp *emit-pc*)
              (emit (a64-ldrw 14 8 +off-unexp-cnt+))
              (emit (a64-addw-imm 14 14 1))
              (emit (a64-strw 14 8 +off-unexp-cnt+))
              (emit (a64-strw 9 8 +off-unexp-esr+))
              (emit (a64-b 0))

              ;; Patch all conditional branches
              (patch-b-ne br-not-dabt lbl-nx)
              (patch-b-ne br-not-demand lbl-cow)
              (patch-cbnz br-demand-wnr 13 lbl-unexp)
              (patch-b-ne br-demand-far lbl-unexp)
              (patch-b-ne br-not-cow lbl-unexp)
              (patch-cbz  br-cow-wnr 13 lbl-unexp)
              (patch-b-ne br-cow-far lbl-unexp)
              (patch-b-ne br-not-iabt lbl-unexp)
              (patch-b-ne br-not-nx lbl-unexp)
              (patch-b-ne br-nx-far lbl-unexp))))))))

;; EL0t user payload: trigger demand paging, COW write, and UXN execute faults
(defun emit-el0-user ()
  (emit-at +el0-code-pa+)
  (emit-imm64 20 +va-el0-shared+)
  (emit-imm64 21 +va-user-demand+)
  (emit-imm64 22 +va-user-cow+)
  (emit-imm64 23 +va-user-nx+)
  (emit-imm32 24 +cow-new-val+)
  ;; 1. Demand paging: LDR from unmapped VA #x00404000 (retries after map)
  (emit (a64-ldrw 1 21 0))
  (emit (a64-strw 1 20 +off-demand-val+))
  ;; 2a. COW read: succeeds cleanly from RO shared page (#xC0FFEE94)
  (emit (a64-ldrw 1 22 0))
  (emit (a64-strw 1 20 +off-cow-before+))
  ;; 2b. COW write: faults on RO page, handler copies & remaps RW, retries STR
  (emit (a64-strw 24 22 0))
  (emit (a64-ldrw 1 22 0))
  (emit (a64-strw 1 20 +off-cow-after+))
  ;; 3. UXN execute: BLR to UXN=1 page; handler sets ELR_EL1 := X30
  (emit (a64-blr 23))
  (emit-imm32 1 1)
  (emit (a64-strw 1 20 +off-nx-recovered+))
  ;; Mark completion and spin
  (emit-imm32 1 +done-mark+)
  (emit (a64-strw 1 20 +off-done+))
  (emit +insn-dsb-ish+)
  (emit (a64-b 0)))

(defun test-horizon-demand-cow-faults ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)

  ;; Clear shared mailbox and seed backing pages
  (dotimes (i 32)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0))
  (w32 +demand-pa+  +demand-seed+)
  (w32 +cow-src-pa+ +cow-old-val+)
  (w32 +cow-dst-pa+ 0)
  ;; Put RET at +nx-data-pa+ (must NEVER execute due to UXN=1)
  (w32 +nx-data-pa+ +insn-ret+)

  (build-page-tables)
  (emit-el3-secmon)
  (emit-el1-boot)
  (emit-el1-high)
  (emit-el1-vectors)
  (emit-el1-sync-handler)
  (emit-el0-user)

  ;; Power on Core 0 at +tzram+ (CRAIL -> C0NC -> CE0)
  (w32 (+ +pmc+ #x30) (logior #x100 0))
  (w32 (+ +pmc+ #x30) (logior #x100 15))
  (w32 (+ +pmc+ #x30) (logior #x100 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 2000)
                     (/= (r32 (+ +shared-pa+ +off-done+)) +done-mark+))
          do (ccplex-step)
             (setq steps (+ steps 1))))

  (check "EL0t completed all three fault recoveries cleanly"
         (list (r32 (+ +shared-pa+ +off-done+))
               (r32 (+ +shared-pa+ +off-unexp-cnt+))
               (r32 (+ +shared-pa+ +off-unexp-esr+)))
         (list +done-mark+ 0 0))

  (let ((esr (r32 (+ +shared-pa+ +off-demand-esr+))))
    (check "Fault 1 demand paging EC=#x24 WnR=0 DFSC=#x07 FAR=#x00404000"
           (list (r32 (+ +shared-pa+ +off-demand-cnt+))
                 (logand (ash esr -26) #x3F)
                 (logand (ash esr -6) 1)
                 (logand esr #x3F)
                 (r64 (+ +shared-pa+ +off-demand-far+))
                 (r32 (+ +shared-pa+ +off-demand-val+)))
           (list 1 +ec-dabt-lo+ 0 +fsc-trans-l3+ +va-user-demand+ +demand-seed+)))

  (let ((esr (r32 (+ +shared-pa+ +off-cow-esr+))))
    (check "Fault 2 COW write EC=#x24 WnR=1 DFSC=#x0F FAR=#x00405000"
           (list (r32 (+ +shared-pa+ +off-cow-cnt+))
                 (logand (ash esr -26) #x3F)
                 (logand (ash esr -6) 1)
                 (logand esr #x3F)
                 (r64 (+ +shared-pa+ +off-cow-far+)))
           (list 1 +ec-dabt-lo+ 1 +fsc-perm-l3+ +va-user-cow+)))

  (check "COW preserved shared source page and wrote private copy"
         (list (r32 (+ +shared-pa+ +off-cow-before+))
               (r32 (+ +shared-pa+ +off-cow-after+))
               (r32 +cow-src-pa+)
               (r32 +cow-dst-pa+))
         (list +cow-old-val+ +cow-new-val+ +cow-old-val+ +cow-new-val+))

  (check "AT S1E0R/S1E0W PAR_EL1 before and after COW remap"
         (list (r64 (+ +shared-pa+ +off-par-r-before+))
               (r64 (+ +shared-pa+ +off-par-w-before+))
               (r64 (+ +shared-pa+ +off-par-r-after+))
               (r64 (+ +shared-pa+ +off-par-w-after+)))
         (list +par-r-before-want+ +par-w-before-want+
               +par-r-after-want+  +par-w-after-want+))

  (let ((esr (r32 (+ +shared-pa+ +off-nx-esr+))))
    (check "Fault 3 UXN instruction abort EC=#x20 IFSC=#x0F FAR=#x00406000 recovered"
           (list (r32 (+ +shared-pa+ +off-nx-cnt+))
                 (logand (ash esr -26) #x3F)
                 (logand esr #x3F)
                 (r64 (+ +shared-pa+ +off-nx-far+))
                 (r32 (+ +shared-pa+ +off-nx-recovered+)))
           (list 1 +ec-iabt-lo+ +fsc-perm-l3+ +va-user-nx+ 1)))

  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-demand-cow-faults)
(format t "nx_ccplex_horizon_demand_cow_faults: all passed~%")
