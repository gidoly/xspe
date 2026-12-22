;;;; ccplex_horizon_milestone_slice195.lisp - Grand Milestone Slice 195:
;;;;   Unified Switch Cold-Boot & Dual-Core SMP Horizon OS Kernel Stack
;;;;   (unifying Slices 191-194 in one live end-to-end test):
;;;;   - Stage 1 (BPMP ARM7TDMI + Security Engine):
;;;;     Reads FUSE_SKU_INFO (#x83), sticky-locks PMC_SCRATCH0 (#x5EC01951),
;;;;     AES-128-CBC encrypts/decrypts synthetic Package2 ("PK21") via SE
;;;;     keyslot 10 into DRAM #x80090000, computes SE SHA-256 digest, writes
;;;;     handoff header + digest to IRAM #x40020000, locks keyslot 10 to
;;;;     Secure/EL3-only (KEYTABLE_ACCESS[10] = #x7C), and releases CCPLEX
;;;;     Core 0 at Secure EL3 (#x7C010000).
;;;;   - Stage 2 (Secure EL3 SecMon SMC):
;;;;     Core 0 verifies BPMP handoff, Package2 magic, SHA-256 digest, and
;;;;     locked keyslot 10; installs VBAR_EL3 SMC dispatcher (x16..x25);
;;;;     configures GICv2 Group 1 & SYSCTR; drops to NS EL1h with 4 KiB split
;;;;     MMU (TTBR0 ASID=1, TTBR1 kernel). Core 0 EL1h invokes SMC #0
;;;;     (smcGetConfig #xC3000001 and smcDecryptAes #xC3000008 via locked
;;;;     keyslot 10) and verifies SecMon results.
;;;;   - Stage 3 (Horizon EL0t Demand-Paging & COW + AT S1E0W):
;;;;     Core 0 drops to EL0t (Process A, ASID=1), triggers live demand-page
;;;;     fault (EC=#x24, WnR=0, DFSC=#x07, FAR=#x00404000) and live COW write
;;;;     fault (EC=#x24, WnR=1, DFSC=#x0F, FAR=#x00405000) with AT S1E0W
;;;;     PAR_EL1 verification before/after remap, preserving shared source page.
;;;;   - Stage 4 (ASID 1 <-> ASID 2 Synchronous IPC):
;;;;     Process A (ASID=1) calls SVC #x21 (SendSyncRequest) -> EL1h switches
;;;;     TTBR0_EL1 to Process B (ASID=2) -> Process B verifies isolated VA
;;;;     #x00400000 (reads 0), computes reply req0 ^ req1 (#x00007411), calls
;;;;     SVC #x43 (ReplyAndReceive) -> EL1h switches back to Process A.
;;;;   - Stage 5 (Dual-Core SMP TLBI VAE1IS Shootdown + SGI 2 + CNTV PPI 27):
;;;;     Core 1 boots EL3 -> NS EL1h -> EL0t, warms TLB on VA #x00409000
;;;;     (#x11110195), signals ready via STLR; Core 0 takes a live CNTV PPI 27
;;;;     timer tick (via soc-advance 10), calls SVC #x04 to remap L3[9] to
;;;;     #x22220195 under LDAXR/STLXR spinlock, runs DSB ISHST + TLBI VAE1IS +
;;;;     DSB ISH + ISB, sends GICv2 SGI 2 to Core 1; Core 1 acknowledges
;;;;     GICC_IAR == 2 and re-reads #x22220195.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-horizon-milestone-slice195
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-ccplex-horizon-milestone-slice195)

(defun check (label got want)
  (if (equal got want)
      (progn (host-write-string "ok ") (host-write-string label) (host-newline))
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+              #xFFFFFFFF)

;; Peripherals
(defconstant +car+              #x60006000)
(defconstant +flow+             #x60007000)
(defconstant +sb+               #x6000C000)
(defconstant +pmc+              #x7000E400)
(defconstant +fuse+             #x7000F800)
(defconstant +se+               #x70012000)
(defconstant +gicd+             #x50041000)
(defconstant +gicc+             #x50042000)
(defconstant +sysctr+           #x700F0000)

;; IRAM layout (BPMP)
(defconstant +iram-code+        #x40010000)
(defconstant +iram-lit+         #x40010800)
(defconstant +iram-out+         #x40010A00)
(defconstant +iram-handoff+     #x40020000)
(defconstant +iram-ll-in+       #x40020100)
(defconstant +iram-ll-out+      #x40020120)
(defconstant +iram-pkg2-plain+  #x40020200)
(defconstant +iram-pkg2-ct+     #x40020240)

;; TZRAM layout (Secure EL3 SecMon)
(defconstant +tzram-c0+         #x7C010000)
(defconstant +tzram-c1+         #x7C010400)
(defconstant +vbar-el3+         #x7C011000)
(defconstant +el3-smc-handler+  #x7C012000)
(defconstant +sp-el3-c0+        #x7C013000)
(defconstant +sp-el3-c1+        #x7C014000)

;; Physical DRAM layout
(defconstant +el1-c0-boot+      #x80010000)
(defconstant +el1-c1-boot+      #x80010400)
(defconstant +el1-c0-high+      #x80010800)
(defconstant +el1-c1-high+      #x80010A00)
(defconstant +vbar-el1-pa+      #x80014000)
;; Full handlers well past the 16 x 128B vector table (+0x800 and +0xC00)
(defconstant +el1-sync-pa+      (+ +vbar-el1-pa+ #x800))
(defconstant +el1-irq-pa+       (+ +vbar-el1-pa+ #xC00))
(defconstant +sp-el1-c0-pa+     #x80017800)
(defconstant +sp-el1-c1-pa+     #x80018800)
(defconstant +shared-pa+        #x80020000)
(defconstant +se-in-ll+         #x80021000)
(defconstant +se-out-ll+        #x80021040)
(defconstant +pkg2-dram+        #x80090000)

;; Process A (ASID=1), demand/COW, and SMP backing physical pages
(defconstant +proc-a-data-pa+   #x80030000)
(defconstant +proc-a-code-pa+   #x80031000)
(defconstant +proc-a-tls-pa+    #x80032000)
(defconstant +proc-a-stk-pa+    #x80033000)
(defconstant +demand-pa+        #x80034000)
(defconstant +cow-src-pa+       #x80035000)
(defconstant +cow-dst-pa+       #x80036000)
(defconstant +smp-old-pa+       #x80037000)
(defconstant +smp-new-pa+       #x80038000)
(defconstant +el0-c1-code-pa+   #x80039000)
(defconstant +el0-c1-stk-pa+    #x8003A000)

;; Process B (ASID=2) physical pages
(defconstant +proc-b-data-pa+   #x80040000)
(defconstant +proc-b-code-pa+   #x80041000)
(defconstant +proc-b-tls-pa+    #x80042000)
(defconstant +proc-b-stk-pa+    #x80043000)

;; Split Stage-1 MMU page tables (4 KiB granule, T0SZ=25, T1SZ=25, AS=0)
(defconstant +pt0a-l1+          #x80050000)
(defconstant +pt0a-l2-lo+       #x80051000)
(defconstant +pt0a-l3-lo+       #x80052000)
(defconstant +pt0a-l2-id+       #x80053000)
(defconstant +pt0a-l3-id+       #x80054000)
(defconstant +pt0b-l1+          #x80058000)
(defconstant +pt0b-l2-lo+       #x80059000)
(defconstant +pt0b-l3-lo+       #x8005A000)
(defconstant +pt1-l1+           #x80060000)
(defconstant +pt1-l2+           #x80061000)
(defconstant +pt1-l3+           #x80062000)

(defconstant +asid-a+           1)
(defconstant +asid-b+           2)
(defconstant +ttbr0-a+          #x0001000080050000)
(defconstant +ttbr0-b+          #x0002000080058000)

;; EL1 TTBR1 Virtual Addresses (unique (va >> 12) & #x3F slots:
;;   #x10, #x14, #x17, #x18, #x20, #x21, #x22, #x23, #x24, #x25, #x26, #x27, #x28)
(defconstant +va-el1-c0-high+   #xFFFFFFFF80010800)
(defconstant +va-el1-c1-high+   #xFFFFFFFF80010A00)
(defconstant +va-vbar-el1+      #xFFFFFFFF80014000)
(defconstant +va-el1-sync+      (+ +va-vbar-el1+ #x800))
(defconstant +va-el1-irq+       (+ +va-vbar-el1+ #xC00))
(defconstant +va-sp-el1-c0+     #xFFFFFFFF80017800)
(defconstant +va-sp-el1-c1+     #xFFFFFFFF80018800)
(defconstant +va-shared+        #xFFFFFFFF80020000)
(defconstant +va-gicd+          #xFFFFFFFF80021000)
(defconstant +va-gicc+          #xFFFFFFFF80022000)
(defconstant +va-pt0a-l3-lo+    #xFFFFFFFF80023000)
(defconstant +va-proc-a-tls+    #xFFFFFFFF80024000)
(defconstant +va-proc-b-tls+    #xFFFFFFFF80025000)
(defconstant +va-demand+        #xFFFFFFFF80026000)
(defconstant +va-cow-src+       #xFFFFFFFF80027000)
(defconstant +va-cow-dst+       #xFFFFFFFF80028000)

;; EL0 TTBR0 Virtual Addresses (unique slots: #x00..#x0B, zero overlap with EL1)
(defconstant +va-user-data+     #x0000000000400000)
(defconstant +va-user-code+     #x0000000000401000)
(defconstant +va-proc-a-tls-u+  #x0000000000402000)
(defconstant +va-proc-a-sp+     #x0000000000403F00)
(defconstant +va-user-demand+   #x0000000000404000)
(defconstant +va-user-cow+      #x0000000000405000)
(defconstant +va-proc-b-tls-u+  #x0000000000406000)
(defconstant +va-el0-shared+    #x0000000000407000)
(defconstant +va-proc-b-sp+     #x0000000000408F00)
(defconstant +va-smp-target+    #x0000000000409000)
(defconstant +va-el0-c1-code+   #x000000000040A000)
(defconstant +va-el0-c1-sp+     #x000000000040BF00)

;; Page-table descriptor attributes (4 KiB granule, SH=3 IS, AF=1)
(defconstant +pte-table+        #x003)
(defconstant +pte-el1-rw+       #x703) ; AttrIndx=0 Normal WB, AP=00, nG=0
(defconstant +pte-el1-ro+       #x783) ; AttrIndx=0 Normal WB, AP=10, nG=0
(defconstant +pte-el1-dev+      #x707) ; AttrIndx=1 Device-nGnRnE, AP=00, nG=0
(defconstant +pte-el0-rw-ng+    #xF43) ; AttrIndx=0 Normal WB, AP=01, nG=1
(defconstant +pte-el0-ro-ng+    #xFC3) ; AttrIndx=0 Normal WB, AP=11, nG=1

;; System register constants
(defconstant +cntfrq-19m2+      19200000)
(defconstant +tcr-val+          #x0000000080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, AS=0
(defconstant +mair-val+         #x00000000000000FF) ; AttrIndx0=WB, AttrIndx1=Device-nGnRnE
(defconstant +sctlr-on+         #x00001005)         ; M=1, C=1, I=1
(defconstant +scr-el3-ns+       #x00000501)         ; RW=1 | HCE=1 | NS=1
(defconstant +hcr-el2-rw+       #x80000000)         ; RW=1
(defconstant +spsr-el1h+        #x000003C5)
(defconstant +spsr-el0t-mask+   #x000003C0)
(defconstant +spsr-el0t-irq+    #x00000340)

;; SecMon SMC / SE constants
(defconstant +smc-get-config+   #xC3000001)
(defconstant +smc-decrypt-aes+  #xC3000008)
(defconstant +keyslot+          10)
(defconstant +se-kta10+         #x2AC)

;; Exception / Interrupt constants
(defconstant +ec-svc-a64+       #x15)
(defconstant +ec-dabt-lo+       #x24)
(defconstant +fsc-trans-l3+     #x07)
(defconstant +fsc-perm-l3+      #x0F)
(defconstant +sgi-2+            2)
(defconstant +ppi-cntv+         27)

;; Protocol markers & values
(defconstant +handoff-magic+    #xB1950001)
(defconstant +pmc-scratch-val+  #x5EC01951)
(defconstant +fuse-sku-want+    #x83)
(defconstant +bpmp-done-mark+   #xB195D00E)
(defconstant +demand-seed+      #xD00D0195)
(defconstant +cow-old-val+      #xC0FFEE95)
(defconstant +cow-new-val+      #xC0FFEE96)
(defconstant +proc-a-mark+      #xAAAA0195)
(defconstant +proc-b-mark+      #xBBBB0195)
(defconstant +ipc-req0+         #x1920CAFE)
(defconstant +ipc-req1+         #x1920BEEF)
(defconstant +ipc-reply+        #x00007411)
(defconstant +smp-old-val+      #x11110195)
(defconstant +smp-new-val+      #x22220195)
(defconstant +done-c0+          #xC0DE0195)
(defconstant +done-c1+          #xC1DE0195)

;; Shared mailbox offsets at +shared-pa+ / +va-shared+ / +va-el0-shared+
(defconstant +off-secmon-ok+     #x00)
(defconstant +off-kta-el3+       #x04)
(defconstant +off-cfg-ret+       #x08)
(defconstant +off-aes-int+       #x0C)
(defconstant +off-aes-err+       #x10)
(defconstant +off-smc-cfg-cnt+   #x14)
(defconstant +off-smc-aes-cnt+   #x18)
(defconstant +off-stage4-done+   #x1C)
(defconstant +off-demand-cnt+    #x20)
(defconstant +off-demand-esr+    #x24)
(defconstant +off-demand-val+    #x28)
(defconstant +off-cow-cnt+       #x2C)
(defconstant +off-cow-esr+       #x30)
(defconstant +off-cow-before+    #x34)
(defconstant +off-cow-after+     #x38)
(defconstant +off-b-iso-read+    #x3C)
(defconstant +off-a-keep-read+   #x40)
(defconstant +off-ipc-reply+     #x44)
(defconstant +off-asid-sw-cnt+   #x48)
(defconstant +off-c1-warm+       #x4C)
(defconstant +off-c1-ready+      #x50)
(defconstant +off-c0-svc4+       #x54)
(defconstant +off-spinlock+      #x58)
(defconstant +off-c1-sgi2+       #x5C)
(defconstant +off-sgi2-iar+      #x60)
(defconstant +off-c1-after+      #x64)
(defconstant +off-cntv-ticks+    #x68)
(defconstant +off-cntv-iar+      #x6C)
(defconstant +off-c0-done+       #x70)
(defconstant +off-c1-done+       #x74)
(defconstant +off-fault-cnt+     #x78)
(defconstant +off-fault-esr+     #x7C)
(defconstant +off-par-w-before+  #x80) ; 64-bit
(defconstant +off-par-w-after+   #x88) ; 64-bit
(defconstant +off-demand-far+    #x90) ; 64-bit
(defconstant +off-cow-far+       #x98) ; 64-bit
(defconstant +off-saved-a-elr+   #xA0) ; 64-bit
(defconstant +off-saved-a-sp+    #xA8) ; 64-bit
(defconstant +off-saved-a-x0+    #xB0) ; 64-bit
(defconstant +off-saved-a-x1+    #xB8) ; 64-bit
(defconstant +off-saved-a-x2+    #xC0) ; 64-bit
(defconstant +off-saved-a-x3+    #xC8) ; 64-bit
(defconstant +off-saved-a-x20+   #xD0) ; 64-bit
(defconstant +off-saved-a-x21+   #xD8) ; 64-bit
(defconstant +off-smc-aes-in+    #xE0) ; 16 bytes
(defconstant +off-smc-aes-out+   #xF0) ; 16 bytes

;; Synthetic 32-byte Package2 payload ("PK21") & FIPS 180-4 SHA-256 reference
(defparameter *pkg2-words*
  (list #x31324B50 #x00010000 #x80090000 #x00000020
        #xCAFEBABE #x5EC0DE11 #x01020304 #x89ABCDEF))

(defparameter *pkg2-sha256*
  (list #x1B73C606 #x65167425 #x8BC05706 #xA0F5F051
        #xAEE1F322 #x146970ED #x00B2C93F #x208BA127))

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))
(defun w64 (pa v)
  (w32 pa (logand v +all+))
  (w32 (+ pa 4) (logand (ash v -32) +all+)))
(defun r64 (pa)
  (logior (r32 pa) (ash (r32 (+ pa 4)) 32)))
(defun get-out (i) (r32 (+ +iram-out+ (* 4 i))))

;;; ---- Minimal ARMv4T emitter (BPMP) ----------------------------------------

(defun arm-ldr (rd rn off) (logior #xE5900000 (ash rn 16) (ash rd 12) off))
(defun arm-str (rd rn off) (logior #xE5800000 (ash rn 16) (ash rd 12) off))
(defun arm-cmp (rn rm)     (logior #xE1500000 (ash rn 16) rm))
(defun arm-add-imm (rd rn imm8)
  (logior #xE2800000 (ash rn 16) (ash rd 12) (logand imm8 #xFF)))

(defvar *arm-pc* 0)

(defun arm-emit (insn)
  (w32 *arm-pc* insn)
  (setq *arm-pc* (+ *arm-pc* 4))
  nil)

(defun arm-begin ()
  (setq *arm-pc* +iram-code+)
  (arm-emit #xE3A00101) ; MOV R0, #0x40000000
  (arm-emit #xE3800801) ; ORR R0, R0, #0x00010000
  (arm-emit #xE3800C08) ; ORR R0, R0, #0x00000800
  nil)

(defun arm-store-lit (addr-idx val-idx)
  (arm-emit (arm-ldr 1 0 (* 4 addr-idx)))
  (arm-emit (arm-ldr 2 0 (* 4 val-idx)))
  (arm-emit (arm-str 2 1 0)))

(defun arm-read-to-out (addr-idx out-idx)
  (arm-emit (arm-ldr 1 0 (* 4 addr-idx)))
  (arm-emit (arm-ldr 2 1 0))
  (arm-emit (arm-str 2 0 (+ #x200 (* 4 out-idx)))))

(defun put-lits (vals)
  (loop for v in vals for i from 0 do (w32 (+ +iram-lit+ (* 4 i)) v)))

;;; ---- Minimal AArch64 emitter (CCPLEX) -------------------------------------

(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp (rt)       (logior #x9100001F (ash rt 5)))
(defun a64-addw-imm (rd rn imm)
  (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-ubfx-w (rd rn lsb width)
  (logior #x53000000 (ash lsb 16) (ash (+ lsb width -1) 10) (ash rn 5) rd))
(defun a64-lsr-w-26 (rd rn)  (logior #x531A7C00 (ash rn 5) rd))
(defun a64-orr-w-reg (rd rn rm) (logior #x2A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-x-reg (rd rn rm) (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-eor-w (rd rn rm)  (logior #x4A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-and-w-3ff (rd rn) (logior #x12002400 (ash rn 5) rd))
(defun a64-and-w-ffff (rd rn)(logior #x12003C00 (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)
  (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-cmp-w-reg (rn rm) (logior #x6B00001F (ash rm 16) (ash rn 5)))
(defun a64-cmp-x (rn rm)     (logior #xEB00001F (ash rm 16) (ash rn 5)))
(defun a64-b (off-words)     (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)  (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)  (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbz-w (rt off-words)
  (logior #x34000000 (ash (logand off-words #x7FFFF) 5) rt))
(defun a64-cbnz-w (rt off-words)
  (logior #x35000000 (ash (logand off-words #x7FFFF) 5) rt))
(defun a64-br (rn)           (logior #xD61F0000 (ash rn 5)))
(defun a64-svc (imm16)       (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-smc (imm16)       (logior #xD4000003 (ash (logand imm16 #xFFFF) 5)))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-strx (rt rn off)
  (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-ldrx (rt rn off)
  (logior #xF9400000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)   (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)(logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-stlr-w (rt rn)    (logior #x889FFC00 (ash rn 5) rt))
(defun a64-msr-cntfrq-el0 (rt)  (logior #xD51BE000 rt))
(defun a64-msr-cntv-tval-el0 (rt) (logior #xD51BE300 rt))
(defun a64-msr-cntv-ctl-el0 (rt)  (logior #xD51BE320 rt))
(defun a64-msr-tpidrro-el0 (rt) (logior #xD51BD060 rt))
(defun a64-mrs-tpidrro-el0 (rt) (logior #xD53BD060 rt))
(defun a64-msr-sp-el0 (rt)      (logior #xD5184100 rt))
(defun a64-mrs-sp-el0 (rt)      (logior #xD5384100 rt))
(defun a64-msr-vbar-el3 (rt)    (logior #xD51EC000 rt))
(defun a64-msr-scr-el3 (rt)     (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)    (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)     (logior #xD51E4020 rt))
(defun a64-mrs-esr-el3 (rt)     (logior #xD53E5200 rt))
(defun a64-msr-hcr-el2 (rt)     (logior #xD51C1100 rt))
(defun a64-msr-vbar-el1 (rt)    (logior #xD518C000 rt))
(defun a64-msr-spsr-el1 (rt)    (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)     (logior #xD5184020 rt))
(defun a64-mrs-elr-el1 (rt)     (logior #xD5384020 rt))
(defun a64-mrs-esr-el1 (rt)     (logior #xD5385200 rt))
(defun a64-mrs-far-el1 (rt)     (logior #xD5386000 rt))
(defun a64-mrs-par-el1 (rt)     (logior #xD5387400 rt))
(defun a64-msr-mair-el1 (rt)    (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)   (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)   (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)     (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)   (logior #xD5181000 rt))
(defun a64-at-s1e0r (rt)        (logior #xD5087840 rt))
(defun a64-at-s1e0w (rt)        (logior #xD5087860 rt))
(defun a64-tlbi-vae1is (rt)     (logior #xD5088320 rt))

(defconstant +insn-dsb-ishst+ #xD5033A9F)
(defconstant +insn-dsb-ish+   #xD5033B9F)
(defconstant +insn-isb+       #xD5033FDF)
(defconstant +insn-eret+      #xD69F03E0)
(defconstant +insn-wfi+       #xD503207F)

(defparameter *emit-pc* 0)
(defparameter *emit-dram-p* nil)

(defun emit-at (addr dram-p)
  (setq *emit-pc* addr *emit-dram-p* dram-p))

(defun emit (insn)
  (if *emit-dram-p*
      (dev-dma-write32 *emit-pc* insn)
      (w32 *emit-pc* insn))
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-imm64 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((w1 (logand (ash val -16) #xFFFF))
        (w2 (logand (ash val -32) #xFFFF))
        (w3 (logand (ash val -48) #xFFFF)))
    (when (/= w1 0) (emit (a64-movk rd w1 1)))
    (when (/= w2 0) (emit (a64-movk rd w2 2)))
    (when (/= w3 0) (emit (a64-movk rd w3 3)))))

(defun emit-mmio-w32 (scratch-reg base-reg off val)
  (emit-imm32 scratch-reg val)
  (emit (a64-strw scratch-reg base-reg off)))

(defun patch-b (branch-pa target-pa)
  (let ((insn (a64-b (ash (- target-pa branch-pa) -2))))
    (if *emit-dram-p*
        (dev-dma-write32 branch-pa insn)
        (w32 branch-pa insn))))

(defun patch-b-eq (branch-pa target-pa)
  (let ((insn (a64-b-eq (ash (- target-pa branch-pa) -2))))
    (if *emit-dram-p*
        (dev-dma-write32 branch-pa insn)
        (w32 branch-pa insn))))

(defun patch-b-ne (branch-pa target-pa)
  (let ((insn (a64-b-ne (ash (- target-pa branch-pa) -2))))
    (if *emit-dram-p*
        (dev-dma-write32 branch-pa insn)
        (w32 branch-pa insn))))

(defun patch-cbz (branch-pa rt target-pa)
  (let ((insn (a64-cbz-w rt (ash (- target-pa branch-pa) -2))))
    (if *emit-dram-p*
        (dev-dma-write32 branch-pa insn)
        (w32 branch-pa insn))))

(defun patch-cbnz (branch-pa rt target-pa)
  (let ((insn (a64-cbnz-w rt (ash (- target-pa branch-pa) -2))))
    (if *emit-dram-p*
        (dev-dma-write32 branch-pa insn)
        (w32 branch-pa insn))))

(defun emit-fault-park (shared-addr is-va esr-insn r-base r-tmp)
  (if is-va
      (emit-imm64 r-base shared-addr)
      (emit-imm32 r-base (logand shared-addr +all+)))
  (emit (a64-ldrw r-tmp r-base +off-fault-cnt+))
  (emit (a64-addw-imm r-tmp r-tmp 1))
  (emit (a64-strw r-tmp r-base +off-fault-cnt+))
  (emit esr-insn)
  (emit (a64-strw r-tmp r-base +off-fault-esr+))
  (emit +insn-dsb-ish+)
  (emit +insn-wfi+)
  (emit (a64-b -1)))

;;; ---- Stage-1 4 KiB Split Page Tables --------------------------------------

(defun build-page-tables ()
  (dotimes (i 512)
    (w64 (+ +pt0a-l1+    (* i 8)) 0)
    (w64 (+ +pt0a-l2-lo+ (* i 8)) 0)
    (w64 (+ +pt0a-l3-lo+ (* i 8)) 0)
    (w64 (+ +pt0a-l2-id+ (* i 8)) 0)
    (w64 (+ +pt0a-l3-id+ (* i 8)) 0)
    (w64 (+ +pt0b-l1+    (* i 8)) 0)
    (w64 (+ +pt0b-l2-lo+ (* i 8)) 0)
    (w64 (+ +pt0b-l3-lo+ (* i 8)) 0)
    (w64 (+ +pt1-l1+     (* i 8)) 0)
    (w64 (+ +pt1-l2+     (* i 8)) 0)
    (w64 (+ +pt1-l3+     (* i 8)) 0))
  ;; TTBR0_EL1 Process A (ASID=1) + Core 1 EL0 + boot identity page
  (w64 (+ +pt0a-l1+    (* 0 8))    (logior +pt0a-l2-lo+     +pte-table+))
  (w64 (+ +pt0a-l2-lo+ (* 2 8))    (logior +pt0a-l3-lo+     +pte-table+))
  (w64 (+ +pt0a-l3-lo+ (* #x0 8))  (logior +proc-a-data-pa+ +pte-el0-rw-ng+))
  (w64 (+ +pt0a-l3-lo+ (* #x1 8))  (logior +proc-a-code-pa+ +pte-el0-rw-ng+))
  (w64 (+ +pt0a-l3-lo+ (* #x2 8))  (logior +proc-a-tls-pa+  +pte-el0-rw-ng+))
  (w64 (+ +pt0a-l3-lo+ (* #x3 8))  (logior +proc-a-stk-pa+  +pte-el0-rw-ng+))
  ;; L3[4] left 0 (unmapped) for live demand-page fault (DFSC=#x07)
  ;; L3[5] mapped RO (AP=11) for live COW write fault (DFSC=#x0F)
  (w64 (+ +pt0a-l3-lo+ (* #x5 8))  (logior +cow-src-pa+     +pte-el0-ro-ng+))
  (w64 (+ +pt0a-l3-lo+ (* #x7 8))  (logior +shared-pa+      +pte-el0-rw-ng+))
  (w64 (+ +pt0a-l3-lo+ (* #x9 8))  (logior +smp-old-pa+     +pte-el0-rw-ng+))
  (w64 (+ +pt0a-l3-lo+ (* #xA 8))  (logior +el0-c1-code-pa+ +pte-el0-rw-ng+))
  (w64 (+ +pt0a-l3-lo+ (* #xB 8))  (logior +el0-c1-stk-pa+  +pte-el0-rw-ng+))
  (w64 (+ +pt0a-l1+    (* 2 8))    (logior +pt0a-l2-id+     +pte-table+))
  (w64 (+ +pt0a-l2-id+ (* 0 8))    (logior +pt0a-l3-id+     +pte-table+))
  (w64 (+ +pt0a-l3-id+ (* #x10 8)) (logior +el1-c0-boot+    +pte-el1-ro+))
  ;; TTBR0_EL1 Process B (ASID=2): isolated VA #x00400000 -> +proc-b-data-pa+
  (w64 (+ +pt0b-l1+    (* 0 8))    (logior +pt0b-l2-lo+     +pte-table+))
  (w64 (+ +pt0b-l2-lo+ (* 2 8))    (logior +pt0b-l3-lo+     +pte-table+))
  (w64 (+ +pt0b-l3-lo+ (* #x0 8))  (logior +proc-b-data-pa+ +pte-el0-rw-ng+))
  (w64 (+ +pt0b-l3-lo+ (* #x1 8))  (logior +proc-b-code-pa+ +pte-el0-rw-ng+))
  (w64 (+ +pt0b-l3-lo+ (* #x6 8))  (logior +proc-b-tls-pa+  +pte-el0-rw-ng+))
  (w64 (+ +pt0b-l3-lo+ (* #x8 8))  (logior +proc-b-stk-pa+  +pte-el0-rw-ng+))
  ;; TTBR1_EL1 (T1SZ=25): high-half kernel aliases (all unique TLB slots)
  (w64 (+ +pt1-l1+ (* #x1FE 8)) (logior +pt1-l2+          +pte-table+))
  (w64 (+ +pt1-l2+ (* 0 8))     (logior +pt1-l3+          +pte-table+))
  (w64 (+ +pt1-l3+ (* #x10 8))  (logior +el1-c0-boot+     +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x14 8))  (logior +vbar-el1-pa+     +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x17 8))  (logior #x80017000        +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x18 8))  (logior #x80018000        +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x20 8))  (logior +shared-pa+       +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x21 8))  (logior +gicd+            +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x22 8))  (logior +gicc+            +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x23 8))  (logior +pt0a-l3-lo+      +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x24 8))  (logior +proc-a-tls-pa+   +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x25 8))  (logior +proc-b-tls-pa+   +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x26 8))  (logior +demand-pa+       +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x27 8))  (logior +cow-src-pa+      +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x28 8))  (logior +cow-dst-pa+      +pte-el1-rw+)))

;;; ---- Secure EL3 SecMon (TZRAM #x7C010000 / #x7C010400) --------------------

(defun emit-el3-c0 ()
  (emit-at +tzram-c0+ nil)
  (let ((b-f1 0) (b-f2 0) (b-f3 0) (b-f4 0) (b-f5 0) (b-f6 0) (b-fail 0))
    (emit-imm32 16 +sp-el3-c0+)
    (emit (a64-mov-sp 16))
    (emit-imm32 16 +vbar-el3+)
    (emit (a64-msr-vbar-el3 16))
    (emit-imm32 23 +shared-pa+)
    ;; Record locked SE KEYTABLE_ACCESS[10] seen by EL3
    (emit-imm32 22 +se+)
    (emit (a64-ldrw 16 22 +se-kta10+))
    (emit (a64-strw 16 23 +off-kta-el3+))
    ;; Verify BPMP handoff header + FUSE + PMC + Package2 magic + SHA-256
    (emit-imm32 21 +iram-handoff+)
    (emit (a64-ldrw 16 21 #x00))
    (emit-imm32 17 +handoff-magic+)
    (emit (a64-cmp-w-reg 16 17))
    (setq b-f1 *emit-pc*) (emit (a64-b-ne 0))
    (emit (a64-ldrw 16 21 #x04))
    (emit-imm32 17 +fuse-sku-want+)
    (emit (a64-cmp-w-reg 16 17))
    (setq b-f2 *emit-pc*) (emit (a64-b-ne 0))
    (emit (a64-ldrw 16 21 #x08))
    (emit-imm32 17 +pmc-scratch-val+)
    (emit (a64-cmp-w-reg 16 17))
    (setq b-f3 *emit-pc*) (emit (a64-b-ne 0))
    (emit-imm32 20 +pkg2-dram+)
    (emit (a64-ldrw 16 20 #x00))
    (emit-imm32 17 (first *pkg2-words*))
    (emit (a64-cmp-w-reg 16 17))
    (setq b-f4 *emit-pc*) (emit (a64-b-ne 0))
    (emit (a64-ldrw 16 21 #x10))
    (emit-imm32 17 (first *pkg2-sha256*))
    (emit (a64-cmp-w-reg 16 17))
    (setq b-f5 *emit-pc*) (emit (a64-b-ne 0))
    (emit (a64-ldrw 16 21 #x2C))
    (emit-imm32 17 (nth 7 *pkg2-sha256*))
    (emit (a64-cmp-w-reg 16 17))
    (setq b-f6 *emit-pc*) (emit (a64-b-ne 0))
    ;; Mark SecMon OK and configure GICv2 Group 1 NS + SYSCTR
    (emit-imm32 16 1)
    (emit (a64-strw 16 23 +off-secmon-ok+))
    (emit-imm32 16 +sysctr+)
    (emit-mmio-w32 17 16 #x000 1)
    (emit-imm32 16 +gicd+)
    (emit-mmio-w32 17 16 #x080 +all+)
    (emit-mmio-w32 17 16 #x000 3)
    (emit-imm32 16 +gicc+)
    (emit-mmio-w32 17 16 #x004 #xFF)
    (emit-mmio-w32 17 16 #x000 3)
    ;; Drop to NS EL1h
    (emit-imm32 16 +cntfrq-19m2+)
    (emit (a64-msr-cntfrq-el0 16))
    (emit-imm32 16 +hcr-el2-rw+)
    (emit (a64-msr-hcr-el2 16))
    (emit-imm32 16 +scr-el3-ns+)
    (emit (a64-msr-scr-el3 16))
    (emit-imm32 16 +spsr-el1h+)
    (emit (a64-msr-spsr-el3 16))
    (emit-imm32 16 +el1-c0-boot+)
    (emit (a64-msr-elr-el3 16))
    (emit +insn-isb+)
    (emit +insn-eret+)
    (setq b-fail *emit-pc*)
    (patch-b-ne b-f1 b-fail) (patch-b-ne b-f2 b-fail)
    (patch-b-ne b-f3 b-fail) (patch-b-ne b-f4 b-fail)
    (patch-b-ne b-f5 b-fail) (patch-b-ne b-f6 b-fail)
    (emit-fault-park +shared-pa+ nil (a64-mrs-esr-el3 17) 16 17)))

(defun emit-el3-c1 ()
  (emit-at +tzram-c1+ nil)
  (emit-imm32 16 +sp-el3-c1+)
  (emit (a64-mov-sp 16))
  (emit-imm32 16 +vbar-el3+)
  (emit (a64-msr-vbar-el3 16))
  (emit-imm32 16 +gicd+)
  (emit-mmio-w32 17 16 #x080 +all+)
  (emit-mmio-w32 17 16 #x000 3)
  (emit-imm32 16 +gicc+)
  (emit-mmio-w32 17 16 #x004 #xFF)
  (emit-mmio-w32 17 16 #x000 3)
  (emit-imm32 16 +cntfrq-19m2+)
  (emit (a64-msr-cntfrq-el0 16))
  (emit-imm32 16 +hcr-el2-rw+)
  (emit (a64-msr-hcr-el2 16))
  (emit-imm32 16 +scr-el3-ns+)
  (emit (a64-msr-scr-el3 16))
  (emit-imm32 16 +spsr-el1h+)
  (emit (a64-msr-spsr-el3 16))
  (emit-imm32 16 +el1-c1-boot+)
  (emit (a64-msr-elr-el3 16))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-el3-vectors-and-smc ()
  (dotimes (slot 16)
    (emit-at (+ +vbar-el3+ (* slot #x80)) nil)
    (if (= slot 8)
        (progn
          (emit-imm32 16 +el3-smc-handler+)
          (emit (a64-br 16)))
        (emit-fault-park +shared-pa+ nil (a64-mrs-esr-el3 17) 16 17)))
  ;; Live EL3 SMC handler (strictly x16..x25)
  (emit-at +el3-smc-handler+ nil)
  (let ((b-bad-ec 0) (b-not-cfg 0) (b-not-aes 0))
    (emit (a64-mrs-esr-el3 16))
    (emit-imm32 23 +shared-pa+)
    (emit (a64-lsr-w-26 17 16))
    (emit (a64-cmp-w-imm 17 #x17))
    (setq b-bad-ec *emit-pc*) (emit (a64-b-ne 0))
    (emit (a64-orr-w-reg 16 0 0))
    (emit (a64-orr-x-reg 17 1 1))
    (emit (a64-orr-x-reg 18 2 2))
    (emit-imm32 22 +se+)
    (emit-imm32 24 +se-in-ll+)
    (emit-imm32 25 +se-out-ll+)
    ;; SMC #xC3000001 (smcGetConfig): read FUSE_SKU_INFO -> w0
    (emit-imm32 20 +smc-get-config+)
    (emit (a64-cmp-w-reg 16 20))
    (setq b-not-cfg *emit-pc*) (emit (a64-b-ne 0))
    (emit-imm32 21 (+ +fuse+ #x110))
    (emit (a64-ldrw 0 21 0))
    (emit (a64-ldrw 20 23 +off-smc-cfg-cnt+))
    (emit (a64-addw-imm 20 20 1))
    (emit (a64-strw 20 23 +off-smc-cfg-cnt+))
    (emit +insn-eret+)
    ;; SMC #xC3000008 (smcDecryptAes): SE AES-128-CBC decrypt via locked keyslot 10
    (patch-b-ne b-not-cfg *emit-pc*)
    (emit-imm32 20 +smc-decrypt-aes+)
    (emit (a64-cmp-w-reg 16 20))
    (setq b-not-aes *emit-pc*) (emit (a64-b-ne 0))
    (emit-mmio-w32 20 24 0 0)
    (emit (a64-strw 17 24 4))
    (emit-mmio-w32 20 24 8 16)
    (emit-mmio-w32 20 25 0 0)
    (emit (a64-strw 18 25 4))
    (emit-mmio-w32 20 25 8 16)
    (emit-mmio-w32 20 22 #x010 #x1001A)
    (emit-mmio-w32 20 22 #x804 #x4)
    (emit-mmio-w32 20 22 #x014 (ash 1 8))
    (emit-mmio-w32 20 22 #x304 (logior (ash +keyslot+ 24) (ash 3 5) (ash 3 1)))
    (emit-mmio-w32 20 22 #x318 0)
    (emit-mmio-w32 20 22 #x018 +se-in-ll+)
    (emit-mmio-w32 20 22 #x024 +se-out-ll+)
    (emit-mmio-w32 20 22 #x008 1)
    (emit (a64-ldrw 20 22 #x010))
    (emit (a64-strw 20 23 +off-aes-int+))
    (emit (a64-ldrw 20 22 #x804))
    (emit (a64-strw 20 23 +off-aes-err+))
    (emit (a64-ldrw 20 23 +off-smc-aes-cnt+))
    (emit (a64-addw-imm 20 20 1))
    (emit (a64-strw 20 23 +off-smc-aes-cnt+))
    (emit-imm32 0 0)
    (emit +insn-eret+)
    (let ((bad-pa *emit-pc*))
      (patch-b-ne b-bad-ec bad-pa)
      (patch-b-ne b-not-aes bad-pa)
      (emit-fault-park +shared-pa+ nil (a64-mrs-esr-el3 17) 16 17))))

;;; ---- NS EL1h Horizon Kernel -----------------------------------------------

(defun emit-el1-boot (pa high-va)
  (emit-at pa t)
  (emit-imm64 0 +mair-val+)
  (emit (a64-msr-mair-el1 0))
  (emit-imm64 0 +tcr-val+)
  (emit (a64-msr-tcr-el1 0))
  (emit-imm64 0 +ttbr0-a+)
  (emit (a64-msr-ttbr0-el1 0))
  (emit-imm64 0 +pt1-l1+)
  (emit (a64-msr-ttbr1-el1 0))
  (emit +insn-isb+)
  (emit-imm32 0 +sctlr-on+)
  (emit (a64-msr-sctlr-el1 0))
  (emit +insn-isb+)
  (emit-imm64 5 high-va)
  (emit (a64-br 5)))

(defun emit-el1-c0-high ()
  (emit-at +el1-c0-high+ t)
  (emit-imm64 10 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 10))
  (emit-imm64 10 +va-sp-el1-c0+)
  (emit (a64-mov-sp 10))
  (emit +insn-isb+)
  ;; Stage 2: invoke EL3 SecMon SMCs directly from NS EL1h
  (emit-imm64 12 +va-shared+)
  (emit-imm32 0 +smc-get-config+)
  (emit (a64-smc 0))
  (emit (a64-strw 0 12 +off-cfg-ret+))
  (emit-imm32 0 +smc-decrypt-aes+)
  (emit-imm32 1 (+ +shared-pa+ +off-smc-aes-in+))
  (emit-imm32 2 (+ +shared-pa+ +off-smc-aes-out+))
  (emit (a64-smc 0))
  ;; Enable banked SGI 2 + PPI 27 on Core 0
  (emit-imm64 8 +va-gicd+)
  (emit-imm32 9 (logior (ash 1 +sgi-2+) (ash 1 +ppi-cntv+)))
  (emit (a64-strw 9 8 #x100))
  (emit-imm32 9 3)
  (emit (a64-strw 9 8 #x000))
  (emit-imm64 8 +va-gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))
  (emit-imm32 9 3)
  (emit (a64-strw 9 8 #x000))
  ;; Drop to EL0t Process A (ASID=1), IRQ masked during Stages 3-4
  (emit-imm64 10 +va-proc-a-sp+)
  (emit (a64-msr-sp-el0 10))
  (emit-imm64 10 +va-proc-a-tls-u+)
  (emit (a64-msr-tpidrro-el0 10))
  (emit-imm32 10 +spsr-el0t-mask+)
  (emit (a64-msr-spsr-el1 10))
  (emit-imm64 10 +va-user-code+)
  (emit (a64-msr-elr-el1 10))
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-el1-c1-high ()
  (emit-at +el1-c1-high+ t)
  (emit-imm64 10 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 10))
  (emit-imm64 10 +va-sp-el1-c1+)
  (emit (a64-mov-sp 10))
  ;; Enable banked SGI 2 on Core 1
  (emit-imm64 8 +va-gicd+)
  (emit-imm32 9 (ash 1 +sgi-2+))
  (emit (a64-strw 9 8 #x100))
  (emit-imm32 9 3)
  (emit (a64-strw 9 8 #x000))
  (emit-imm64 8 +va-gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))
  (emit-imm32 9 3)
  (emit (a64-strw 9 8 #x000))
  ;; Drop to Core 1 EL0t with IRQ unmasked
  (emit-imm64 10 +va-el0-c1-sp+)
  (emit (a64-msr-sp-el0 10))
  (emit-imm32 10 0)
  (emit (a64-msr-spsr-el1 10))
  (emit-imm64 10 +va-el0-c1-code+)
  (emit (a64-msr-elr-el1 10))
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)
  (emit +insn-eret+))

;; Tiny vector table slots (<= 16 insns each); full handlers at +0x800 and +0xC00
(defun emit-el1-vectors ()
  (dotimes (slot 16)
    (let ((slot-pa (+ +vbar-el1-pa+ (* slot #x80))))
      (emit-at slot-pa t)
      (cond
        ((or (= slot 4) (= slot 8))
         (emit (a64-b (ash (- +el1-sync-pa+ slot-pa) -2))))
        ((or (= slot 5) (= slot 9))
         (emit (a64-b (ash (- +el1-irq-pa+ slot-pa) -2))))
        (t
         (emit-fault-park +va-shared+ t (a64-mrs-esr-el1 11) 10 11))))))

;; Full NS EL1h synchronous handler at +vbar-el1-pa+ + #x800
;; Handles: Demand-page (DFSC=#x07), COW write (DFSC=#x0F + AT S1E0W),
;;          SVC #x21 (ASID 1 -> 2), SVC #x43 (ASID 2 -> 1 + arm CNTV PPI 27),
;;          SVC #x04 (SMP spinlock + remap L3[9] + TLBI VAE1IS + GICD_SGIR SGI 2).
(defun emit-el1-sync-handler ()
  (let (br-not-dabt br-not-demand br-demand-wnr br-demand-far
        br-not-cow br-cow-wnr br-cow-far
        br-not-svc br-svc21 br-svc43 br-svc04
        lbl-cow lbl-svc lbl-svc21 lbl-svc43 lbl-svc04 lbl-lock lbl-fault)
    (emit-at +el1-sync-pa+ t)
    (emit-imm64 8 +va-shared+)
    (emit (a64-mrs-esr-el1 9))          ; W9 = ESR_EL1
    (emit (a64-mrs-far-el1 10))         ; X10 = FAR_EL1
    (emit (a64-ubfx-w 11 9 26 6))       ; W11 = EC

    ;; Check Data Abort from Lower EL (EC = #x24)
    (emit (a64-cmp-w-imm 11 +ec-dabt-lo+))
    (setq br-not-dabt *emit-pc*) (emit 0)
    (emit (a64-ubfx-w 12 9 0 6))        ; W12 = DFSC
    (emit (a64-ubfx-w 13 9 6 1))        ; W13 = WnR

    ;; Fault 1: Demand Paging (DFSC=#x07, WnR=0, FAR=#x00404000)
    (emit (a64-cmp-w-imm 12 +fsc-trans-l3+))
    (setq br-not-demand *emit-pc*) (emit 0)
    (setq br-demand-wnr *emit-pc*) (emit 0)
    (emit-imm64 14 +va-user-demand+)
    (emit (a64-cmp-x 10 14))
    (setq br-demand-far *emit-pc*) (emit 0)
    (emit (a64-ldrw 14 8 +off-demand-cnt+))
    (emit (a64-addw-imm 14 14 1))
    (emit (a64-strw 14 8 +off-demand-cnt+))
    (emit (a64-strw 9 8 +off-demand-esr+))
    (emit (a64-strx 10 8 +off-demand-far+))
    (emit-imm64 14 +va-pt0a-l3-lo+)
    (emit-imm64 15 (logior +demand-pa+ +pte-el0-rw-ng+))
    (emit (a64-strx 15 14 (* 4 8)))
    (emit +insn-dsb-ishst+)
    (emit-imm64 14 (logior (ash +asid-a+ 48) (ash +va-user-demand+ -12)))
    (emit (a64-tlbi-vae1is 14))
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit +insn-eret+)

    ;; Fault 2: COW Write (DFSC=#x0F, WnR=1, FAR=#x00405000)
    (setq lbl-cow *emit-pc*)
    (emit (a64-cmp-w-imm 12 +fsc-perm-l3+))
    (setq br-not-cow *emit-pc*) (emit 0)
    (setq br-cow-wnr *emit-pc*) (emit 0)
    (emit-imm64 14 +va-user-cow+)
    (emit (a64-cmp-x 10 14))
    (setq br-cow-far *emit-pc*) (emit 0)
    (emit (a64-ldrw 14 8 +off-cow-cnt+))
    (emit (a64-addw-imm 14 14 1))
    (emit (a64-strw 14 8 +off-cow-cnt+))
    (emit (a64-strw 9 8 +off-cow-esr+))
    (emit (a64-strx 10 8 +off-cow-far+))
    ;; Probe AT S1E0W BEFORE remap (expect F=1)
    (emit-imm64 14 +va-user-cow+)
    (emit (a64-at-s1e0w 14))
    (emit (a64-mrs-par-el1 15))
    (emit (a64-strx 15 8 +off-par-w-before+))
    ;; Copy word from +cow-src-pa+ to +cow-dst-pa+
    (emit-imm64 14 +va-cow-src+)
    (emit (a64-ldrw 15 14 0))
    (emit-imm64 14 +va-cow-dst+)
    (emit (a64-strw 15 14 0))
    ;; Remap L3[5] -> +cow-dst-pa+ RW (AP=01, nG=1)
    (emit-imm64 14 +va-pt0a-l3-lo+)
    (emit-imm64 15 (logior +cow-dst-pa+ +pte-el0-rw-ng+))
    (emit (a64-strx 15 14 (* 5 8)))
    (emit +insn-dsb-ishst+)
    (emit-imm64 14 (logior (ash +asid-a+ 48) (ash +va-user-cow+ -12)))
    (emit (a64-tlbi-vae1is 14))
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    ;; Probe AT S1E0W AFTER remap (expect F=0, PA=+cow-dst-pa+)
    (emit-imm64 14 +va-user-cow+)
    (emit (a64-at-s1e0w 14))
    (emit (a64-mrs-par-el1 15))
    (emit (a64-strx 15 8 +off-par-w-after+))
    (emit +insn-eret+)

    ;; Check SVC from AArch64 (EC = #x15)
    (setq lbl-svc *emit-pc*)
    (emit (a64-cmp-w-imm 11 +ec-svc-a64+))
    (setq br-not-svc *emit-pc*) (emit 0)
    (emit (a64-and-w-ffff 12 9))        ; W12 = SVC imm16
    (emit (a64-cmp-w-imm 12 #x21))
    (setq br-svc21 *emit-pc*) (emit 0)
    (emit (a64-cmp-w-imm 12 #x43))
    (setq br-svc43 *emit-pc*) (emit 0)
    (emit (a64-cmp-w-imm 12 #x04))
    (setq br-svc04 *emit-pc*) (emit 0)

    ;; Unexpected exception/fault
    (setq lbl-fault *emit-pc*)
    (emit (a64-ldrw 12 8 +off-fault-cnt+))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw 12 8 +off-fault-cnt+))
    (emit (a64-strw 9 8 +off-fault-esr+))
    (emit +insn-dsb-ish+)
    (emit +insn-wfi+)
    (emit (a64-b -1))

    ;; SVC #x21 (SendSyncRequest): Process A (ASID=1) -> Process B (ASID=2)
    (setq lbl-svc21 *emit-pc*)
    (emit-imm32 12 1)
    (emit (a64-strw 12 8 +off-asid-sw-cnt+))
    (emit (a64-mrs-elr-el1 12))
    (emit (a64-strx 12 8 +off-saved-a-elr+))
    (emit (a64-mrs-sp-el0 12))
    (emit (a64-strx 12 8 +off-saved-a-sp+))
    (emit (a64-strx 0  8 +off-saved-a-x0+))
    (emit (a64-strx 1  8 +off-saved-a-x1+))
    (emit (a64-strx 2  8 +off-saved-a-x2+))
    (emit (a64-strx 3  8 +off-saved-a-x3+))
    (emit (a64-strx 20 8 +off-saved-a-x20+))
    (emit (a64-strx 21 8 +off-saved-a-x21+))
    ;; Copy req0, req1 from Process A TLS -> Process B TLS
    (emit-imm64 13 +va-proc-a-tls+)
    (emit-imm64 14 +va-proc-b-tls+)
    (emit (a64-ldrw 15 13 #x00))
    (emit (a64-strw 15 14 #x00))
    (emit (a64-ldrw 15 13 #x04))
    (emit (a64-strw 15 14 #x04))
    ;; Switch TTBR0_EL1 to Process B (ASID=2)
    (emit-imm64 12 +ttbr0-b+)
    (emit (a64-msr-ttbr0-el1 12))
    (emit +insn-isb+)
    (emit-imm64 12 +va-proc-b-sp+)
    (emit (a64-msr-sp-el0 12))
    (emit-imm64 12 +va-proc-b-tls-u+)
    (emit (a64-msr-tpidrro-el0 12))
    (emit-imm32 12 +spsr-el0t-mask+)
    (emit (a64-msr-spsr-el1 12))
    (emit-imm64 12 +va-user-code+)
    (emit (a64-msr-elr-el1 12))
    (emit +insn-isb+)
    (emit +insn-eret+)

    ;; SVC #x43 (ReplyAndReceive): Process B (ASID=2) -> Process A (ASID=1)
    (setq lbl-svc43 *emit-pc*)
    (emit-imm32 12 2)
    (emit (a64-strw 12 8 +off-asid-sw-cnt+))
    (emit-imm64 13 +va-proc-a-tls+)
    (emit-imm64 14 +va-proc-b-tls+)
    (emit (a64-ldrw 15 14 #x08))
    (emit (a64-strw 15 13 #x08))
    (emit (a64-strw 15 8 +off-ipc-reply+))
    (emit (a64-ldrw 15 14 #x0C))
    (emit (a64-strw 15 8 +off-b-iso-read+))
    ;; Switch TTBR0_EL1 back to Process A (ASID=1)
    (emit-imm64 12 +ttbr0-a+)
    (emit (a64-msr-ttbr0-el1 12))
    (emit +insn-isb+)
    (emit (a64-ldrx 12 8 +off-saved-a-elr+))
    (emit (a64-msr-elr-el1 12))
    (emit (a64-ldrx 12 8 +off-saved-a-sp+))
    (emit (a64-msr-sp-el0 12))
    (emit-imm64 12 +va-proc-a-tls-u+)
    (emit (a64-msr-tpidrro-el0 12))
    (emit (a64-ldrx 0  8 +off-saved-a-x0+))
    (emit (a64-ldrx 1  8 +off-saved-a-x1+))
    (emit (a64-ldrx 2  8 +off-saved-a-x2+))
    (emit (a64-ldrx 3  8 +off-saved-a-x3+))
    (emit (a64-ldrx 20 8 +off-saved-a-x20+))
    (emit (a64-ldrx 21 8 +off-saved-a-x21+))
    ;; Arm CNTV PPI 27 and unmask IRQ for Stage 5
    (emit-imm32 12 50)
    (emit (a64-msr-cntv-tval-el0 12))
    (emit-imm32 12 1)
    (emit (a64-msr-cntv-ctl-el0 12))
    (emit-imm32 12 +spsr-el0t-irq+)
    (emit (a64-msr-spsr-el1 12))
    (emit +insn-isb+)
    (emit +insn-eret+)

    ;; SVC #x04 (Core 0 SMP shootdown): spinlock -> remap L3[9] -> TLBI VAE1IS -> SGI 2
    (setq lbl-svc04 *emit-pc*)
    (emit-imm64 10 (+ +va-shared+ +off-spinlock+))
    (setq lbl-lock *emit-pc*)
    (emit (a64-ldaxr-w 11 10))
    (emit (a64-cbnz-w 11 (ash (- lbl-lock *emit-pc*) -2)))
    (emit-imm32 12 1)
    (emit (a64-stlxr-w 13 12 10))
    (emit (a64-cbnz-w 13 (ash (- lbl-lock *emit-pc*) -2)))
    (emit-imm64 12 +va-pt0a-l3-lo+)
    (emit-imm64 13 (logior +smp-new-pa+ +pte-el0-rw-ng+))
    (emit (a64-strx 13 12 (* 9 8)))
    (emit +insn-dsb-ishst+)
    (emit-imm64 13 (logior (ash +asid-a+ 48) (ash +va-smp-target+ -12)))
    (emit (a64-tlbi-vae1is 13))
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit-imm32 12 0)
    (emit (a64-stlr-w 12 10))
    (emit (a64-ldrw 12 8 +off-c0-svc4+))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw 12 8 +off-c0-svc4+))
    ;; Send GICv2 SGI 2 (Group 1 NS) to Core 1 (TargetList = 1 << 1)
    (emit-imm64 15 +va-gicd+)
    (emit-imm32 13 (logior (ash 2 16) (ash 1 15) +sgi-2+))
    (emit (a64-strw 13 15 #xF00))
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit +insn-eret+)

    (patch-b-ne br-not-dabt   lbl-svc)
    (patch-b-ne br-not-demand lbl-cow)
    (patch-cbnz br-demand-wnr 13 lbl-fault)
    (patch-b-ne br-demand-far lbl-fault)
    (patch-b-ne br-not-cow    lbl-fault)
    (patch-cbz  br-cow-wnr    13 lbl-fault)
    (patch-b-ne br-cow-far    lbl-fault)
    (patch-b-ne br-not-svc    lbl-fault)
    (patch-b-eq br-svc21      lbl-svc21)
    (patch-b-eq br-svc43      lbl-svc43)
    (patch-b-eq br-svc04      lbl-svc04)))

;; Full NS EL1h IRQ handler at +vbar-el1-pa+ + #xC00
;; Handles SGI 2 (Core 1 shootdown wakeup) and PPI 27 (Core 0 CNTV timer tick)
(defun emit-el1-irq-handler ()
  (let (br-spurious br-not-sgi2 br-not-ppi27 lbl-eoir lbl-done)
    (emit-at +el1-irq-pa+ t)
    (emit-imm64 10 +va-gicc+)
    (emit-imm64 14 +va-shared+)
    (emit (a64-ldrw 11 10 #x00C))       ; W11 = GICC_IAR
    (emit (a64-cmp-w-imm 11 1023))
    (setq br-spurious *emit-pc*) (emit 0)
    (emit (a64-and-w-3ff 12 11))        ; W12 = INTID
    ;; SGI 2?
    (emit (a64-cmp-w-imm 12 +sgi-2+))
    (setq br-not-sgi2 *emit-pc*) (emit 0)
    (emit (a64-strw 12 14 +off-sgi2-iar+))
    (emit (a64-ldrw 13 14 +off-c1-sgi2+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 14 +off-c1-sgi2+))
    (setq lbl-eoir *emit-pc*)
    (emit (a64-strw 11 10 #x010))       ; GICC_EOIR
    (setq lbl-done *emit-pc*)
    (emit +insn-dsb-ish+)
    (emit +insn-eret+)
    ;; PPI 27?
    (patch-b-ne br-not-sgi2 *emit-pc*)
    (emit (a64-cmp-w-imm 12 +ppi-cntv+))
    (setq br-not-ppi27 *emit-pc*) (emit 0)
    (emit (a64-strw 12 14 +off-cntv-iar+))
    (emit (a64-ldrw 13 14 +off-cntv-ticks+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 14 +off-cntv-ticks+))
    (emit-imm32 13 0)
    (emit (a64-msr-cntv-ctl-el0 13))    ; stop asserting PPI 27
    (emit (a64-b (ash (- lbl-eoir *emit-pc*) -2)))
    ;; Unexpected INTID -> EOI and ERET (or fault count)
    (patch-b-ne br-not-ppi27 *emit-pc*)
    (emit (a64-ldrw 13 14 +off-fault-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 14 +off-fault-cnt+))
    (emit (a64-b (ash (- lbl-eoir *emit-pc*) -2)))
    (patch-b-eq br-spurious lbl-done)))

;;; ---- EL0t User Programs ---------------------------------------------------

(defun emit-proc-a ()
  (let (lbl-wait-c1 lbl-wait-cntv)
    (emit-at +proc-a-code-pa+ t)
    (emit-imm64 20 +va-el0-shared+)
    ;; Stage 3a: Demand-page read at unmapped VA #x00404000
    (emit-imm64 21 +va-user-demand+)
    (emit (a64-ldrw 1 21 0))
    (emit (a64-strw 1 20 +off-demand-val+))
    ;; Stage 3b: COW read then write at RO VA #x00405000
    (emit-imm64 21 +va-user-cow+)
    (emit (a64-ldrw 1 21 0))
    (emit (a64-strw 1 20 +off-cow-before+))
    (emit-imm32 2 +cow-new-val+)
    (emit (a64-strw 2 21 0))
    (emit (a64-ldrw 1 21 0))
    (emit (a64-strw 1 20 +off-cow-after+))
    ;; Stage 4: ASID 1 -> ASID 2 synchronous IPC
    (emit-imm64 21 +va-user-data+)
    (emit-imm32 2 +proc-a-mark+)
    (emit (a64-strw 2 21 0))
    (emit (a64-mrs-tpidrro-el0 3))
    (emit-imm32 4 +ipc-req0+)
    (emit (a64-strw 4 3 #x00))
    (emit-imm32 4 +ipc-req1+)
    (emit (a64-strw 4 3 #x04))
    (emit (a64-svc #x21))
    ;; Resumed from Process B with CNTV PPI 27 armed & IRQ unmasked
    (emit (a64-ldrw 1 21 0))
    (emit (a64-strw 1 20 +off-a-keep-read+))
    ;; Signal Stage 4 done so BPMP finishes cleanly
    (emit-imm32 4 1)
    (emit (a64-strw 4 20 +off-stage4-done+))
    ;; Stage 5: wait for CNTV PPI 27 tick and Core 1 ready
    (setq lbl-wait-cntv *emit-pc*)
    (emit (a64-ldrw 4 20 +off-cntv-ticks+))
    (emit (a64-cbz-w 4 (ash (- lbl-wait-cntv *emit-pc*) -2)))
    (setq lbl-wait-c1 *emit-pc*)
    (emit (a64-ldrw 4 20 +off-c1-ready+))
    (emit (a64-cbz-w 4 (ash (- lbl-wait-c1 *emit-pc*) -2)))
    ;; Trigger SMP TLBI VAE1IS shootdown + GICv2 SGI 2
    (emit (a64-svc #x04))
    (emit-imm32 3 +done-c0+)
    (emit (a64-strw 3 20 +off-c0-done+))
    (emit +insn-dsb-ish+)
    (emit (a64-b 0))))

(defun emit-proc-b ()
  (emit-at +proc-b-code-pa+ t)
  (emit-imm64 1 +va-user-data+)
  (emit (a64-ldrw 0 1 0))
  (emit-imm32 2 +proc-b-mark+)
  (emit (a64-strw 2 1 0))
  (emit (a64-mrs-tpidrro-el0 3))
  (emit (a64-strw 0 3 #x0C))
  (emit (a64-ldrw 4 3 #x00))
  (emit (a64-ldrw 5 3 #x04))
  (emit (a64-eor-w 6 4 5))
  (emit (a64-strw 6 3 #x08))
  (emit (a64-svc #x43))
  (emit (a64-b 0)))

(defun emit-el0-c1 ()
  (let (lbl-wait-sgi)
    (emit-at +el0-c1-code-pa+ t)
    (emit-imm64 20 +va-el0-shared+)
    (emit-imm64 21 +va-smp-target+)
    ;; Warm Core 1 TLB with VA #x00409000 -> +smp-old-pa+ (#x11110195)
    (emit (a64-ldrw 1 21 0))
    (emit (a64-strw 1 20 +off-c1-warm+))
    ;; Signal ready using STLR
    (emit-imm64 19 (+ +va-el0-shared+ +off-c1-ready+))
    (emit-imm32 3 1)
    (emit (a64-stlr-w 3 19))
    ;; Wait for GICv2 SGI 2 IRQ
    (setq lbl-wait-sgi *emit-pc*)
    (emit (a64-ldrw 9 20 +off-c1-sgi2+))
    (emit (a64-cbz-w 9 (ash (- lbl-wait-sgi *emit-pc*) -2)))
    ;; Re-read VA #x00409000: must observe +smp-new-val+ (#x22220195)
    (emit (a64-ldrw 1 21 0))
    (emit (a64-strw 1 20 +off-c1-after+))
    (emit-imm32 3 +done-c1+)
    (emit (a64-strw 3 20 +off-c1-done+))
    (emit +insn-dsb-ish+)
    (emit (a64-b 0))))

;;; ---- BPMP ARMv4T Cold-Boot & Package2 SE Decrypt --------------------------

(defun emit-bpmp-pkg1-boot ()
  (put-lits (list (+ +fuse+ #x110)                  ;  0: FUSE_SKU_INFO
                  (+ +pmc+ #x050)                   ;  1: PMC_SCRATCH0
                  +pmc-scratch-val+                 ;  2: scratch token
                  (+ +pmc+ #x004)                   ;  3: PMC_SEC_DISABLE
                  1                                 ;  4: bit 0 / OP_START
                  #xDEADDEAD                        ;  5: denied overwrite val
                  (+ +pmc+ #x0F4)                   ;  6: PMC_CRYPTO_OP
                  0                                 ;  7: 0
                  (+ +se+ #x00C)                    ;  8: SE_INT_ENABLE
                  #x10                              ;  9: OP_DONE bit 4
                  (+ +se+ #x010)                    ; 10: SE_INT_STATUS
                  +all+                             ; 11: W1C mask
                  (+ +se+ #x014)                    ; 12: SE_CONFIG
                  (+ +se+ #x018)                    ; 13: SE_IN_LL_ADDR
                  (+ +se+ #x024)                    ; 14: SE_OUT_LL_ADDR
                  (+ +se+ #x008)                    ; 15: SE_OPERATION
                  (+ +se+ #x304)                    ; 16: SE_CRYPTO_CONFIG
                  (+ +se+ #x318)                    ; 17: SE_CRYPTO_LAST_BLOCK
                  (+ +se+ #x31C)                    ; 18: SE_CRYPTO_KEYTABLE_ADDR
                  (+ +se+ #x320)                    ; 19: SE_CRYPTO_KEYTABLE_DATA
                  #x00001000                        ; 20: SE_CONFIG AES-128 enc
                  #x0A000144                        ; 21: SE_CRYPTO_CONFIG CBC enc slot 10
                  #x00000100                        ; 22: SE_CONFIG AES-128 dec
                  #x0A000066                        ; 23: SE_CRYPTO_CONFIG CBC dec slot 10
                  #x05003000                        ; 24: SE_CONFIG SHA-256
                  (+ +se+ #x200)                    ; 25: SE_SHA_CONFIG
                  (+ +se+ #x204)                    ; 26: SE_SHA_MSG_LENGTH_0
                  (+ +se+ #x208)                    ; 27: SE_SHA_MSG_LENGTH_1
                  (+ +se+ #x214)                    ; 28: SE_SHA_MSG_LEFT_0
                  (+ +se+ #x218)                    ; 29: SE_SHA_MSG_LEFT_1
                  256                               ; 30: 32 bytes in bits
                  +iram-ll-in+                      ; 31: IN_LL addr
                  +iram-ll-out+                     ; 32: OUT_LL addr
                  (+ +iram-ll-in+ 4)                ; 33: IN_LL.buf_addr
                  (+ +iram-ll-out+ 4)               ; 34: OUT_LL.buf_addr
                  +iram-pkg2-ct+                    ; 35: Package2 ciphertext addr
                  +pkg2-dram+                       ; 36: Package2 DRAM dest
                  (+ +se+ #x030)                    ; 37: SE_HASH_RESULT_0
                  +iram-handoff+                    ; 38: IRAM handoff header
                  +handoff-magic+                   ; 39: handoff magic
                  (+ +shared-pa+ +off-smc-aes-in+)  ; 40: EL0 AES input buffer
                  (+ +se+ #x280)                    ; 41: SE_CRYPTO_SECURITY_PERKEY
                  #xFBFF                            ; 42: clear bit 10 (EL3-only)
                  (+ +se+ #x2AC)                    ; 43: SE_CRYPTO_KEYTABLE_ACCESS[10]
                  #x7C                              ; 44: clear KEYREAD/UPDATE, keep KEYUSE
                  (+ +sb+ #x230)                    ; 45: SB_AA64_RESET_LOW
                  (logior +tzram-c0+ 1)             ; 46: Core 0 EL3 reset vector
                  (+ +sb+ #x234)                    ; 47: SB_AA64_RESET_HIGH
                  (+ +sb+ #x200)                    ; 48: SB_CSR
                  2                                 ; 49: NS_RST_VEC_WR_DIS
                  (+ +flow+ #x040)                  ; 50: FLOW_CTLR_RAM_REPAIR
                  (+ +pmc+ #x030)                   ; 51: PMC_PWRGATE_TOGGLE
                  #x100                             ; 52: CRAIL (0)
                  #x10F                             ; 53: C0NC (15)
                  #x10E                             ; 54: CE0 (14)
                  (+ +pmc+ #x034)                   ; 55: PMC_REMOVE_CLAMPING_CMD
                  (logior 1 (ash 1 15) (ash 1 14))  ; 56: clamp mask
                  (+ +car+ #x454)                   ; 57: RST_CPUG_CMPLX_CLR
                  (logior 1 (ash 1 16) (ash 1 29))  ; 58: Core 0 reset clear mask
                  (+ +shared-pa+ +off-stage4-done+) ; 59: Core 0 Stage 4 done mailbox
                  1                                 ; 60: Stage 4 done flag
                  #xA0                              ; 61: keyslot 10 word 0 sel
                  #xA8                              ; 62: keyslot 10 IV word 0 sel
                  +bpmp-done-mark+))                ; 63: BPMP done marker

  (arm-begin)
  (arm-read-to-out 0 0)
  (arm-emit (arm-ldr 1 0 (* 4 38)))
  (arm-emit (arm-ldr 2 0 (+ #x200 (* 4 0))))
  (arm-emit (arm-str 2 1 #x04))
  (arm-store-lit 1 2)
  (arm-store-lit 3 4)
  (arm-store-lit 1 5)
  (arm-read-to-out 1 1)
  (arm-emit (arm-ldr 1 0 (* 4 38)))
  (arm-emit (arm-ldr 2 0 (+ #x200 (* 4 1))))
  (arm-emit (arm-str 2 1 #x08))
  (arm-store-lit 6 7)
  (arm-store-lit 8 9)
  ;; Load AES-128 key into keyslot 10
  (arm-emit (arm-ldr 1 0 (* 4 18)))
  (arm-emit (arm-ldr 2 0 (* 4 19)))
  (arm-emit (arm-ldr 3 0 (* 4 61)))
  (loop for kw in '(#x00010203 #x04050607 #x08090A0B #x0C0D0E0F)
        for i from 0 do
          (w32 (+ +iram-lit+ (* 4 (+ 64 i))) kw)
          (arm-emit (arm-str 3 1 0))
          (arm-emit (arm-ldr 4 0 (* 4 (+ 64 i))))
          (arm-emit (arm-str 4 2 0))
          (arm-emit (arm-add-imm 3 3 1)))
  ;; Load AES-128-CBC IV into keyslot 10
  (arm-emit (arm-ldr 3 0 (* 4 62)))
  (loop for ivw in '(#x10111213 #x14151617 #x18191A1B #x1C1D1E1F)
        for i from 0 do
          (w32 (+ +iram-lit+ (* 4 (+ 68 i))) ivw)
          (arm-emit (arm-str 3 1 0))
          (arm-emit (arm-ldr 4 0 (* 4 (+ 68 i))))
          (arm-emit (arm-str 4 2 0))
          (arm-emit (arm-add-imm 3 3 1)))
  ;; AES-128-CBC encrypt -> +iram-pkg2-ct+
  (arm-store-lit 10 11) (arm-store-lit 13 31) (arm-store-lit 14 32)
  (arm-store-lit 12 20) (arm-store-lit 16 21) (arm-store-lit 17 4)
  (arm-store-lit 15 4)  (arm-read-to-out 10 2)
  ;; AES-128-CBC decrypt -> DRAM +pkg2-dram+
  (arm-store-lit 33 35) (arm-store-lit 34 36) (arm-store-lit 10 11)
  (arm-store-lit 12 22) (arm-store-lit 16 23) (arm-store-lit 17 4)
  (arm-store-lit 15 4)  (arm-read-to-out 10 3)
  ;; SHA-256 over DRAM +pkg2-dram+
  (arm-store-lit 33 36) (arm-store-lit 10 11) (arm-store-lit 12 24)
  (arm-store-lit 25 4)  (arm-store-lit 26 30) (arm-store-lit 27 7)
  (arm-store-lit 28 30) (arm-store-lit 29 7)  (arm-store-lit 15 4)
  (arm-read-to-out 10 4)
  ;; Copy SHA-256 digest into +iram-handoff+ + #x10..#x2C
  (arm-emit (arm-ldr 1 0 (* 4 37)))
  (arm-emit (arm-ldr 2 0 (* 4 38)))
  (dotimes (i 8)
    (arm-emit (arm-ldr 3 1 (* 4 i)))
    (arm-emit (arm-str 3 2 (+ #x10 (* 4 i)))))
  ;; Copy ciphertext block 0 into +shared-pa+ + +off-smc-aes-in+
  (arm-emit (arm-ldr 1 0 (* 4 35)))
  (arm-emit (arm-ldr 2 0 (* 4 40)))
  (dotimes (i 4)
    (arm-emit (arm-ldr 3 1 (* 4 i)))
    (arm-emit (arm-str 3 2 (* 4 i))))
  ;; Write handoff header
  (arm-emit (arm-ldr 1 0 (* 4 38)))
  (arm-emit (arm-ldr 2 0 (* 4 39)))
  (arm-emit (arm-str 2 1 #x00))
  (arm-emit (arm-ldr 2 0 (* 4 36)))
  (arm-emit (arm-str 2 1 #x0C))
  (arm-emit (arm-ldr 2 0 (+ #x200 (* 4 4))))
  (arm-emit (arm-str 2 1 #x30))
  ;; Lock keyslot 10 to Secure/EL3-only
  (arm-store-lit 41 42)
  (arm-store-lit 43 44)
  ;; Release CCPLEX Core 0 at Secure EL3 (+tzram-c0+)
  (arm-store-lit 45 46) (arm-store-lit 47 7)  (arm-store-lit 48 49)
  (arm-store-lit 50 4)  (arm-store-lit 51 52) (arm-store-lit 51 53)
  (arm-store-lit 51 54) (arm-store-lit 55 56) (arm-store-lit 57 58)
  ;; Poll +off-stage4-done+ until Core 0 finishes Stages 2-4
  (arm-emit (arm-ldr 1 0 (* 4 59)))
  (arm-emit (arm-ldr 2 0 (* 4 60)))
  (arm-emit (arm-ldr 3 1 0))
  (arm-emit (arm-cmp 3 2))
  (arm-emit #x1AFFFFFC)
  (arm-emit (arm-ldr 4 0 (* 4 63)))
  (arm-emit (arm-str 4 0 (+ #x200 (* 4 5))))
  (arm-emit #xEAFFFFFE))

;;; ---- Test Harness ---------------------------------------------------------

(defun test-horizon-milestone-slice195 ()
  (soc-reset)
  (dotimes (i 64)
    (dev-dma-write32 (+ +shared-pa+ (* i 4)) 0))
  ;; Seed Package2 plaintext, SE linked lists, and Stage 3-5 backing pages
  (loop for w in *pkg2-words* for i from 0 do (w32 (+ +iram-pkg2-plain+ (* 4 i)) w))
  (w32 (+ +iram-ll-in+ 0) 0)
  (w32 (+ +iram-ll-in+ 4) +iram-pkg2-plain+)
  (w32 (+ +iram-ll-in+ 8) 32)
  (w32 (+ +iram-ll-out+ 0) 0)
  (w32 (+ +iram-ll-out+ 4) +iram-pkg2-ct+)
  (w32 (+ +iram-ll-out+ 8) 32)
  (w32 +proc-a-data-pa+ 0)
  (w32 +proc-b-data-pa+ 0)
  (w32 +demand-pa+  +demand-seed+)
  (w32 +cow-src-pa+ +cow-old-val+)
  (w32 +cow-dst-pa+ 0)
  (w32 +smp-old-pa+ +smp-old-val+)
  (w32 +smp-new-pa+ +smp-new-val+)

  (build-page-tables)
  (emit-el3-c0)
  (emit-el3-c1)
  (emit-el3-vectors-and-smc)
  (emit-el1-boot +el1-c0-boot+ +va-el1-c0-high+)
  (emit-el1-boot +el1-c1-boot+ +va-el1-c1-high+)
  (emit-el1-c0-high)
  (emit-el1-c1-high)
  (emit-el1-vectors)
  (emit-el1-sync-handler)
  (emit-el1-irq-handler)
  (emit-proc-a)
  (emit-proc-b)
  (emit-el0-c1)
  (emit-bpmp-pkg1-boot)

  ;; Phase 1: BPMP cold-boot -> SE Package2 -> lock slot 10 -> Core 0 Stages 2-4
  (nx-cpu-direct-reset)
  (bpmp-run-frame 8000)

  ;; Phase 2: release Core 1 at +tzram-c1+, advance SoC timer for CNTV PPI 27
  (w32 (+ +sb+ #x230) +tzram-c1+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +pmc+ #x30) (logior #x100 9))
  (w32 (+ +car+ #x454) (logior 2 (ash 1 17) (ash 1 29)))
  (soc-advance 10)

  (let ((steps 0))
    (loop while (and (< steps 6000)
                     (or (/= (r32 (+ +shared-pa+ +off-c0-done+)) +done-c0+)
                         (/= (r32 (+ +shared-pa+ +off-c1-done+)) +done-c1+)))
          do (ccplex-step)
             (setq steps (+ steps 1))))

  (check "Stage 1 BPMP Package2 SE decrypt, SHA-256 and locked keyslot 10"
         (list (get-out 0) (get-out 1) (get-out 2) (get-out 3) (get-out 4)
               (get-out 5)
               (r32 (+ +iram-handoff+ #x10))
               (r32 (+ +shared-pa+ +off-kta-el3+)))
         (list +fuse-sku-want+ +pmc-scratch-val+ #x1A #x1A #x1A
               +bpmp-done-mark+
               (first *pkg2-sha256*)
               #x7C))

  (check "Stage 2 EL3 SecMon SMC getConfig and locked-slot AES decrypt"
         (list (r32 (+ +shared-pa+ +off-secmon-ok+))
               (r32 (+ +shared-pa+ +off-smc-cfg-cnt+))
               (r32 (+ +shared-pa+ +off-smc-aes-cnt+))
               (r32 (+ +shared-pa+ +off-cfg-ret+))
               (r32 (+ +shared-pa+ +off-aes-int+))
               (r32 (+ +shared-pa+ +off-aes-err+))
               (r32 (+ +shared-pa+ +off-smc-aes-out+)))
         (list 1 1 1 +fuse-sku-want+ #x1A 0 (first *pkg2-words*)))

  (let ((d-esr (r32 (+ +shared-pa+ +off-demand-esr+)))
        (c-esr (r32 (+ +shared-pa+ +off-cow-esr+)))
        (pw-b  (r64 (+ +shared-pa+ +off-par-w-before+)))
        (pw-a  (r64 (+ +shared-pa+ +off-par-w-after+))))
    (check "Stage 3 demand-page, COW fault and AT S1E0W PAR_EL1 verification"
           (list (r32 (+ +shared-pa+ +off-demand-cnt+))
                 (logand d-esr #x3F)
                 (r32 (+ +shared-pa+ +off-demand-val+))
                 (r32 (+ +shared-pa+ +off-cow-cnt+))
                 (logand c-esr #x3F)
                 (r32 (+ +shared-pa+ +off-cow-before+))
                 (r32 (+ +shared-pa+ +off-cow-after+))
                 (r32 +cow-src-pa+)
                 (r32 +cow-dst-pa+)
                 (logand pw-b 1)
                 (logand pw-a 1)
                 (logand pw-a #xFFFFFFFFF000))
           (list 1 +fsc-trans-l3+ +demand-seed+
                 1 +fsc-perm-l3+ +cow-old-val+ +cow-new-val+
                 +cow-old-val+ +cow-new-val+
                 1 0 +cow-dst-pa+)))

  (check "Stage 4 ASID 1 <-> ASID 2 isolation and synchronous IPC"
         (list (r32 (+ +shared-pa+ +off-asid-sw-cnt+))
               (r32 (+ +shared-pa+ +off-b-iso-read+))
               (r32 (+ +shared-pa+ +off-a-keep-read+))
               (r32 (+ +shared-pa+ +off-ipc-reply+))
               (r32 +proc-a-data-pa+)
               (r32 +proc-b-data-pa+))
         (list 2 0 +proc-a-mark+ +ipc-reply+ +proc-a-mark+ +proc-b-mark+))

  (check "Stage 5 SMP TLBI VAE1IS shootdown, GICv2 SGI 2 and CNTV PPI 27"
         (list (r32 (+ +shared-pa+ +off-c1-warm+))
               (r32 (+ +shared-pa+ +off-c1-ready+))
               (r32 (+ +shared-pa+ +off-c0-svc4+))
               (r32 (+ +shared-pa+ +off-spinlock+))
               (r32 (+ +shared-pa+ +off-c1-sgi2+))
               (r32 (+ +shared-pa+ +off-sgi2-iar+))
               (r32 (+ +shared-pa+ +off-c1-after+))
               (r32 (+ +shared-pa+ +off-cntv-ticks+))
               (r32 (+ +shared-pa+ +off-cntv-iar+)))
         (list +smp-old-val+ 1 1 0 1 +sgi-2+ +smp-new-val+ 1 +ppi-cntv+))

  (check "both cores completed with zero unexpected faults"
         (list (r32 (+ +shared-pa+ +off-c0-done+))
               (r32 (+ +shared-pa+ +off-c1-done+))
               (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         (list +done-c0+ +done-c1+ 0 0))

  (check "no unmapped SoC accesses"
         sys.nx.soc::*soc-unmapped*
         0)
  (host-write-string "nx_ccplex_horizon_milestone_slice195: all passed")
  (host-newline))

(test-horizon-milestone-slice195)
