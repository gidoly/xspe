;;;; ccplex_bpmp_pkg1_secmon_horizon_chain.lisp - Slice 191: Coupled Switch
;;;;   Package1 / SecMon / Horizon Boot Chain Integration Test:
;;;;   1. BPMP (ARM7TDMI at IRAM #x40010000):
;;;;      - Reads FUSE_SKU_INFO (#x7000F910 -> #x83) and writes/sticky-locks
;;;;        PMC_SCRATCH0 (#x7000E450 = #x5EC01911 via SEC_DISABLE bit 0).
;;;;      - Uses SE (#x70012000) keyslot 10 to AES-128-CBC encrypt a 32-byte
;;;;        synthetic Package2 payload ("PK21"), decrypt it into DRAM #x80090000,
;;;;        and compute its SE SHA-256 digest.
;;;;      - Writes the handoff header + digest to IRAM #x40020000, copies the
;;;;        first AES-128-CBC ciphertext block to +shared-pa+ + +off-smc-aes-in+,
;;;;        locks keyslot 10 to Secure/EL3-only (PERKEY bit 10 = 0,
;;;;        KEYTABLE_ACCESS[10] = #x7C), releases CCPLEX Core 0 at Secure EL3
;;;;        (#x7C010000), and polls until Horizon EL0 signals completion.
;;;;   2. Secure EL3 SecMon (#x7C010000):
;;;;      - Verifies BPMP's handoff header, FUSE/PMC values, decrypted Package2
;;;;        magic ("PK21") in DRAM #x80090000, and SHA-256 digest words.
;;;;      - Installs VBAR_EL3 with a live SMC dispatcher (SMC #1, func ID in w0)
;;;;        using strictly x16..x25:
;;;;        - #xC3000001 (smcGetConfig): reads FUSE_SKU_INFO (#x83).
;;;;        - #xC3000006 (smcGenerateRandomBytes): runs hardware SE RNG (16 B).
;;;;        - #xC3000008 (smcDecryptAes): runs hardware SE AES-128-CBC decrypt
;;;;          with the locked EL3-only keyslot 10.
;;;;      - Drops to NS EL1h (Horizon Kernel, 4K split MMU) -> NS EL0t.
;;;;   3. NS EL1h Horizon Kernel + NS EL0t Userland:
;;;;      - EL0 issues SVC #1 (get config -> EL1 SMC #xC3000001),
;;;;        SVC #2 (get random bytes -> EL1 SMC #xC3000006 SE RNG), and
;;;;        SVC #3 (decrypt user buffer -> EL1 SMC #xC3000008 SE AES decrypt).
;;;;      - Verifies all three EL0 -> EL1 SVC -> EL3 SMC -> Hardware SE
;;;;        round-trips, BPMP Package2 SHA-256 integrity, zero unexpected faults,
;;;;        and zero unmapped SoC accesses.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-bpmp-pkg1-secmon-horizon-chain
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-ccplex-bpmp-pkg1-secmon-horizon-chain)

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
(defconstant +vbar-el3+         #x7C011000)
(defconstant +el3-smc-handler+  #x7C012000)
(defconstant +sp-el3-c0+        #x7C013000)

;; Physical DRAM layout
(defconstant +el1-boot-pa+      #x80010000)
(defconstant +el1-high-pa+      #x80010400)
(defconstant +el1-svc-pa+       #x80010800)
(defconstant +vbar-el1-pa+      #x80014000)
(defconstant +sp-el1-pa+        #x80016800)
(defconstant +shared-pa+        #x80020000)
(defconstant +se-in-ll+         #x80021000)
(defconstant +se-out-ll+        #x80021040)
(defconstant +el0-code-pa+      #x80032000)
(defconstant +el0-stk-pa+       #x80034000)
(defconstant +pkg2-dram+        #x80090000)

;; Split Stage-1 MMU page tables (4 KiB granule, T0SZ=25, T1SZ=25, AS=0)
(defconstant +pt0-l1+           #x80040000)
(defconstant +pt0-l2-lo+        #x80041000)
(defconstant +pt0-l3-lo+        #x80042000)
(defconstant +pt0-l2-id+        #x80043000)
(defconstant +pt0-l3-id+        #x80044000)
(defconstant +pt1-l1+           #x80060000)
(defconstant +pt1-l2+           #x80061000)
(defconstant +pt1-l3+           #x80062000)
(defconstant +ttbr0-asid1+      #x0001000080040000)

;; Virtual addresses (unique (va >> 12) & #x3F TLB slots:
;;   EL0: #x02 (code), #x04 (stack), #x05 (shared)
;;   EL1: #x10 (boot/high/svc), #x14 (VBAR_EL1), #x16 (SP_EL1), #x20 (shared))
(defconstant +va-el1-high+      #xFFFFFFFF80010400)
(defconstant +va-el1-svc+       #xFFFFFFFF80010800)
(defconstant +va-vbar-el1+      #xFFFFFFFF80014000)
(defconstant +va-sp-el1+        #xFFFFFFFF80016800)
(defconstant +va-shared+        #xFFFFFFFF80020000)

(defconstant +va-el0-code+      #x0000000000402000)
(defconstant +va-el0-sp+        #x0000000000404F00)
(defconstant +va-el0-shared+    #x0000000000405000)

;; Page-table descriptor attributes (4 KiB granule, SH=3 IS, AF=1)
(defconstant +pte-table+        #x003)
(defconstant +pte-el1-rw+       #x703)
(defconstant +pte-el1-ro+       #x783)
(defconstant +pte-el0-rw-ng+    #xF43)

;; System register constants
(defconstant +cntfrq-19m2+      19200000)
(defconstant +tcr-val+          #x0000000080190019)
(defconstant +mair-val+         #x00000000000000FF)
(defconstant +sctlr-on+         #x00001005)
(defconstant +scr-el3-ns+       #x00000501) ; RW=1 | HCE=1 | NS=1
(defconstant +hcr-el2-rw+       #x80000000)
(defconstant +spsr-el1h+        #x000003C5)
(defconstant +spsr-el0t+        #x00000000)

;; SecMon SMC function IDs
(defconstant +smc-get-config+   #xC3000001)
(defconstant +smc-gen-random+   #xC3000006)
(defconstant +smc-decrypt-aes+  #xC3000008)

;; SE constants
(defconstant +keyslot+          10)
(defconstant +se-kta10+         #x2AC) ; SE_CRYPTO_KEYTABLE_ACCESS[10]

;; Sentinels and expected values
(defconstant +handoff-magic+    #xB1910001)
(defconstant +pmc-scratch-val+  #x5EC01911)
(defconstant +fuse-sku-want+    #x83)
(defconstant +tpidrro-tag+      #xC0001910)
(defconstant +done-mark+        #xD1910000)
(defconstant +fail-mark+        #xBAD19100)
(defconstant +bpmp-done-mark+   #xB191D00E)

;; Shared RAM mailbox offsets at +shared-pa+ / +va-shared+ / +va-el0-shared+
(defconstant +off-el3-cur+      #x00)
(defconstant +off-el1-cur+      #x04)
(defconstant +off-el0-cur+      #x08)
(defconstant +off-secmon-ok+    #x0C)
(defconstant +off-kta-el3+      #x10)
(defconstant +off-svc-cnt+      #x14)
(defconstant +off-smc-cfg-cnt+  #x18)
(defconstant +off-smc-rng-cnt+  #x1C)
(defconstant +off-smc-aes-cnt+  #x20)
(defconstant +off-esr-el1+      #x24)
(defconstant +off-esr-el3+      #x28)
(defconstant +off-el0-tpidrro+  #x2C)
(defconstant +off-rng-int+      #x30)
(defconstant +off-aes-int+      #x34)
(defconstant +off-aes-err+      #x38)
(defconstant +off-fault-cnt+    #x3C)
(defconstant +off-fault-esr+    #x40)
(defconstant +off-cfg-ret+      #x44)
(defconstant +off-rng-svc-ret+  #x48)
(defconstant +off-aes-svc-ret+  #x4C)
(defconstant +off-done+         #x50)

;; Shared crypto buffers inside +shared-pa+ page
(defconstant +off-rng-out+      #x80) ; 16 bytes (4 words)
(defconstant +off-smc-aes-in+   #x90) ; 16 bytes (first Package2 ciphertext block)
(defconstant +off-smc-aes-out+  #xA0) ; 16 bytes (decrypted block 0 -> "PK21"...)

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
  ;; R0 = +iram-lit+ (#x40010800)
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
(defun a64-add-x-reg (rd rn rm) (logior #x8B000000 (ash rm 16) (ash rn 5) rd))
(defun a64-sub-x-reg (rd rn rm) (logior #xCB000000 (ash rm 16) (ash rn 5) rd))
(defun a64-and-w-reg (rd rn rm) (logior #x0A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-w-reg (rd rn rm) (logior #x2A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-x-reg (rd rn rm) (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-lsr-w-26 (rd rn)     (logior #x531A7C00 (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)
  (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-cmp-w-reg (rn rm)    (logior #x6B00001F (ash rm 16) (ash rn 5)))
(defun a64-b (off-words)        (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)
  (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-br (rn)              (logior #xD61F0000 (ash rn 5)))
(defun a64-svc (imm16)          (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-smc (imm16)          (logior #xD4000003 (ash (logand imm16 #xFFFF) 5)))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))

(defun a64-msr-cntfrq-el0 (rt)  (logior #xD51BE000 rt))
(defun a64-msr-tpidrro-el0 (rt) (logior #xD51BD060 rt))
(defun a64-mrs-tpidrro-el0 (rt) (logior #xD53BD060 rt))
(defun a64-mrs-currentel (rt)   (logior #xD5384240 rt))
(defun a64-msr-sp-el0 (rt)      (logior #xD5184100 rt))
(defun a64-msr-vbar-el3 (rt)    (logior #xD51EC000 rt))
(defun a64-msr-scr-el3 (rt)     (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)    (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)     (logior #xD51E4020 rt))
(defun a64-mrs-esr-el3 (rt)     (logior #xD53E5200 rt))
(defun a64-msr-hcr-el2 (rt)     (logior #xD51C1100 rt))
(defun a64-msr-vbar-el1 (rt)    (logior #xD518C000 rt))
(defun a64-msr-spsr-el1 (rt)    (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)     (logior #xD5184020 rt))
(defun a64-mrs-esr-el1 (rt)     (logior #xD5385200 rt))
(defun a64-msr-mair-el1 (rt)    (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)   (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)   (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)     (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)   (logior #xD5181000 rt))

(defconstant +insn-dsb-ish+ #xD5033B9F)
(defconstant +insn-isb+     #xD5033FDF)
(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-wfi+     #xD503207F)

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

(defun patch-b-ne (branch-pa target-pa)
  (let ((insn (a64-b-ne (ash (- target-pa branch-pa) -2))))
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
    (w64 (+ +pt0-l1+    (* i 8)) 0)
    (w64 (+ +pt0-l2-lo+ (* i 8)) 0)
    (w64 (+ +pt0-l3-lo+ (* i 8)) 0)
    (w64 (+ +pt0-l2-id+ (* i 8)) 0)
    (w64 (+ +pt0-l3-id+ (* i 8)) 0)
    (w64 (+ +pt1-l1+    (* i 8)) 0)
    (w64 (+ +pt1-l2+    (* i 8)) 0)
    (w64 (+ +pt1-l3+    (* i 8)) 0))
  ;; TTBR0_EL1 (ASID=1): EL0 code/stack/shared + temporary EL1 identity page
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

;;; ---- Secure EL3 SecMon (TZRAM #x7C010000) ---------------------------------

(defun emit-el3 ()
  (emit-at +tzram-c0+ nil)
  (let ((b-f1 0) (b-f2 0) (b-f3 0) (b-f4 0) (b-f5 0) (b-f6 0) (b-ok 0))
    (emit-imm32 16 +sp-el3-c0+)
    (emit (a64-mov-sp 16))
    (emit-imm32 16 +vbar-el3+)
    (emit (a64-msr-vbar-el3 16))
    (emit-imm32 23 +shared-pa+)
    (emit (a64-mrs-currentel 16))
    (emit (a64-strw 16 23 +off-el3-cur+))

    ;; Record locked SE KEYTABLE_ACCESS[10] seen by EL3
    (emit-imm32 22 +se+)
    (emit (a64-ldrw 16 22 +se-kta10+))
    (emit (a64-strw 16 23 +off-kta-el3+))

    ;; Verify BPMP handoff header + decrypted Package2 magic + SHA-256 digest
    (emit-imm32 21 +iram-handoff+)
    (emit (a64-ldrw 16 21 #x00))
    (emit-imm32 17 +handoff-magic+)
    (emit (a64-cmp-w-reg 16 17))
    (setq b-f1 *emit-pc*)
    (emit (a64-b-ne 0))

    (emit (a64-ldrw 16 21 #x04))
    (emit-imm32 17 +fuse-sku-want+)
    (emit (a64-cmp-w-reg 16 17))
    (setq b-f2 *emit-pc*)
    (emit (a64-b-ne 0))

    (emit (a64-ldrw 16 21 #x08))
    (emit-imm32 17 +pmc-scratch-val+)
    (emit (a64-cmp-w-reg 16 17))
    (setq b-f3 *emit-pc*)
    (emit (a64-b-ne 0))

    ;; Verify decrypted Package2 magic "PK21" in DRAM #x80090000
    (emit-imm32 20 +pkg2-dram+)
    (emit (a64-ldrw 16 20 #x00))
    (emit-imm32 17 (first *pkg2-words*))
    (emit (a64-cmp-w-reg 16 17))
    (setq b-f4 *emit-pc*)
    (emit (a64-b-ne 0))

    ;; Verify first and last SHA-256 digest words in IRAM handoff
    (emit (a64-ldrw 16 21 #x10))
    (emit-imm32 17 (first *pkg2-sha256*))
    (emit (a64-cmp-w-reg 16 17))
    (setq b-f5 *emit-pc*)
    (emit (a64-b-ne 0))

    (emit (a64-ldrw 16 21 #x2C))
    (emit-imm32 17 (nth 7 *pkg2-sha256*))
    (emit (a64-cmp-w-reg 16 17))
    (setq b-f6 *emit-pc*)
    (emit (a64-b-ne 0))

    ;; Mark SecMon verification success and drop to NS EL1h
    (emit-imm32 16 1)
    (emit (a64-strw 16 23 +off-secmon-ok+))
    (emit-imm32 16 +cntfrq-19m2+)
    (emit (a64-msr-cntfrq-el0 16))
    (emit-imm32 16 +hcr-el2-rw+)
    (emit (a64-msr-hcr-el2 16))
    (emit-imm32 16 +scr-el3-ns+)
    (emit (a64-msr-scr-el3 16))
    (emit-imm32 16 +spsr-el1h+)
    (emit (a64-msr-spsr-el3 16))
    (emit-imm32 16 +el1-boot-pa+)
    (emit (a64-msr-elr-el3 16))
    (emit +insn-isb+)
    (emit +insn-eret+)

    (setq b-ok *emit-pc*)
    (patch-b-ne b-f1 b-ok)
    (patch-b-ne b-f2 b-ok)
    (patch-b-ne b-f3 b-ok)
    (patch-b-ne b-f4 b-ok)
    (patch-b-ne b-f5 b-ok)
    (patch-b-ne b-f6 b-ok)
    (emit-fault-park +shared-pa+ nil (a64-mrs-esr-el3 17) 16 17))

  ;; VBAR_EL3: slot 8 (+0x400) dispatches to +el3-smc-handler+
  (dotimes (slot 16)
    (emit-at (+ +vbar-el3+ (* slot #x80)) nil)
    (if (= slot 8)
        (progn
          (emit-imm32 16 +el3-smc-handler+)
          (emit (a64-br 16)))
        (emit-fault-park +shared-pa+ nil (a64-mrs-esr-el3 17) 16 17)))

  ;; Live EL3 SMC handler (strictly uses x16..x25; never touches EL1 x10..x15!)
  (emit-at +el3-smc-handler+ nil)
  (let ((b-bad-ec 0) (b-not-cfg 0) (b-not-rng 0) (b-not-aes 0))
    (emit (a64-mrs-esr-el3 16))
    (emit-imm32 23 +shared-pa+)
    (emit (a64-strw 16 23 +off-esr-el3+))
    (emit (a64-lsr-w-26 17 16))
    (emit (a64-cmp-w-imm 17 #x17))
    (setq b-bad-ec *emit-pc*)
    (emit (a64-b-ne 0))

    ;; Save SMC function ID (w0) and args (x1, x2) into x16, x17, x18
    (emit (a64-orr-w-reg 16 0 0))
    (emit (a64-orr-x-reg 17 1 1))
    (emit (a64-orr-x-reg 18 2 2))
    (emit-imm32 22 +se+)
    (emit-imm32 24 +se-in-ll+)
    (emit-imm32 25 +se-out-ll+)

    ;; SMC #xC3000001 (smcGetConfig): read FUSE_SKU_INFO -> w0
    (emit-imm32 20 +smc-get-config+)
    (emit (a64-cmp-w-reg 16 20))
    (setq b-not-cfg *emit-pc*)
    (emit (a64-b-ne 0))
    (emit-imm32 21 (+ +fuse+ #x110))
    (emit (a64-ldrw 0 21 0))
    (emit (a64-ldrw 20 23 +off-smc-cfg-cnt+))
    (emit (a64-addw-imm 20 20 1))
    (emit (a64-strw 20 23 +off-smc-cfg-cnt+))
    (emit +insn-eret+)

    ;; SMC #xC3000006 (smcGenerateRandomBytes): SE RNG 16 bytes -> dst_pa (x17)
    (patch-b-ne b-not-cfg *emit-pc*)
    (emit-imm32 20 +smc-gen-random+)
    (emit (a64-cmp-w-reg 16 20))
    (setq b-not-rng *emit-pc*)
    (emit (a64-b-ne 0))
    (emit-mmio-w32 20 25 0 0)
    (emit (a64-strw 17 25 4))
    (emit-mmio-w32 20 25 8 16)
    (emit-mmio-w32 20 22 #x010 #x1001A)     ; W1C INT_STATUS
    (emit-mmio-w32 20 22 #x014 (ash 2 12))  ; ALG_RNG, dst=memory
    (emit-mmio-w32 20 22 #x304 0)
    (emit-mmio-w32 20 22 #x318 0)           ; 1 block (16 bytes)
    (emit-mmio-w32 20 22 #x024 +se-out-ll+)
    (emit-mmio-w32 20 22 #x008 1)           ; START
    (emit (a64-ldrw 20 22 #x010))
    (emit (a64-strw 20 23 +off-rng-int+))
    (emit (a64-ldrw 20 23 +off-smc-rng-cnt+))
    (emit (a64-addw-imm 20 20 1))
    (emit (a64-strw 20 23 +off-smc-rng-cnt+))
    (emit-imm32 0 0)
    (emit +insn-eret+)

    ;; SMC #xC3000008 (smcDecryptAes): SE AES-128-CBC decrypt src(x17)->dst(x18)
    ;; using the locked EL3-only keyslot 10
    (patch-b-ne b-not-rng *emit-pc*)
    (emit-imm32 20 +smc-decrypt-aes+)
    (emit (a64-cmp-w-reg 16 20))
    (setq b-not-aes *emit-pc*)
    (emit (a64-b-ne 0))
    (emit-mmio-w32 20 24 0 0)
    (emit (a64-strw 17 24 4))
    (emit-mmio-w32 20 24 8 16)
    (emit-mmio-w32 20 25 0 0)
    (emit (a64-strw 18 25 4))
    (emit-mmio-w32 20 25 8 16)
    (emit-mmio-w32 20 22 #x010 #x1001A)     ; W1C INT_STATUS
    (emit-mmio-w32 20 22 #x804 #x4)         ; W1C ERR_STATUS
    (emit-mmio-w32 20 22 #x014 (ash 1 8))   ; AES-128 decrypt, dst=memory
    (emit-mmio-w32 20 22 #x304 (logior (ash +keyslot+ 24) (ash 3 5) (ash 3 1)))
    (emit-mmio-w32 20 22 #x318 0)           ; 1 block (16 bytes)
    (emit-mmio-w32 20 22 #x018 +se-in-ll+)
    (emit-mmio-w32 20 22 #x024 +se-out-ll+)
    (emit-mmio-w32 20 22 #x008 1)           ; START
    (emit (a64-ldrw 20 22 #x010))
    (emit (a64-strw 20 23 +off-aes-int+))
    (emit (a64-ldrw 20 22 #x804))
    (emit (a64-strw 20 23 +off-aes-err+))
    (emit (a64-ldrw 20 23 +off-smc-aes-cnt+))
    (emit (a64-addw-imm 20 20 1))
    (emit (a64-strw 20 23 +off-smc-aes-cnt+))
    (emit-imm32 0 0)
    (emit +insn-eret+)

    ;; Unexpected EC or SMC function ID
    (let ((bad-pa *emit-pc*))
      (patch-b-ne b-bad-ec bad-pa)
      (patch-b-ne b-not-aes bad-pa)
      (emit-fault-park +shared-pa+ nil (a64-mrs-esr-el3 17) 16 17))))

;;; ---- NS EL1h Horizon Kernel -----------------------------------------------

(defun emit-el1 ()
  (emit-at +el1-boot-pa+ t)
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

  (emit-at +el1-high-pa+ t)
  (emit-imm64 10 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 10))
  (emit-imm64 10 +va-sp-el1+)
  (emit (a64-mov-sp 10))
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

  ;; VBAR_EL1: slot 8 (+0x400) dispatches to high-VA SVC handler
  (dotimes (slot 16)
    (emit-at (+ +vbar-el1-pa+ (* slot #x80)) t)
    (if (= slot 8)
        (progn
          (emit-imm64 10 +va-el1-svc+)
          (emit (a64-br 10)))
        (emit-fault-park +va-shared+ t (a64-mrs-esr-el1 11) 10 11)))

  ;; High-VA EL1 SVC handler (uses x10..x15; reloads x12 after SMC; IRQs stay masked)
  (emit-at +el1-svc-pa+ t)
  (let ((b-bad-ec 0) (b-not-1 0) (b-not-2 0) (b-not-3 0)
        (b-done-1 0) (b-done-2 0))
    (emit (a64-mrs-esr-el1 10))
    (emit-imm64 12 +va-shared+)
    (emit (a64-strw 10 12 +off-esr-el1+))
    (emit (a64-lsr-w-26 11 10))
    (emit (a64-cmp-w-imm 11 #x15))
    (setq b-bad-ec *emit-pc*)
    (emit (a64-b-ne 0))

    (emit-imm32 13 #xFFFF)
    (emit (a64-and-w-reg 11 10 13))
    (emit-imm64 14 +va-el0-shared+)
    (emit-imm32 15 +shared-pa+)

    ;; SVC #1: GetConfig -> SMC #xC3000001
    (emit (a64-cmp-w-imm 11 1))
    (setq b-not-1 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit-imm32 0 +smc-get-config+)
    (emit (a64-smc 1))
    (setq b-done-1 *emit-pc*)
    (emit (a64-b 0))

    ;; SVC #2: GetRandomBytes(dst_va=x0) -> SMC #xC3000006(dst_pa=x1)
    (patch-b-ne b-not-1 *emit-pc*)
    (emit (a64-cmp-w-imm 11 2))
    (setq b-not-2 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-sub-x-reg 1 0 14))
    (emit (a64-add-x-reg 1 1 15))
    (emit-imm32 0 +smc-gen-random+)
    (emit (a64-smc 1))
    (setq b-done-2 *emit-pc*)
    (emit (a64-b 0))

    ;; SVC #3: DecryptAes(src_va=x0, dst_va=x1) -> SMC #xC3000008(src_pa=x1, dst_pa=x2)
    (patch-b-ne b-not-2 *emit-pc*)
    (emit (a64-cmp-w-imm 11 3))
    (setq b-not-3 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-sub-x-reg 2 1 14))
    (emit (a64-add-x-reg 2 2 15))
    (emit (a64-sub-x-reg 1 0 14))
    (emit (a64-add-x-reg 1 1 15))
    (emit-imm32 0 +smc-decrypt-aes+)
    (emit (a64-smc 1))

    ;; Reload x12 after SMC, increment svc-cnt, ERET to EL0t
    (patch-b b-done-1 *emit-pc*)
    (patch-b b-done-2 *emit-pc*)
    (emit-imm64 12 +va-shared+)
    (emit (a64-ldrw 11 12 +off-svc-cnt+))
    (emit (a64-addw-imm 11 11 1))
    (emit (a64-strw 11 12 +off-svc-cnt+))
    (emit +insn-eret+)

    (let ((bad-pa *emit-pc*))
      (patch-b-ne b-bad-ec bad-pa)
      (patch-b-ne b-not-3 bad-pa)
      (emit-fault-park +va-shared+ t (a64-mrs-esr-el1 11) 10 11))))

;;; ---- NS EL0t Horizon Userland ---------------------------------------------

(defun emit-el0 ()
  (emit-at +el0-code-pa+ t)
  (let ((b-f1 0) (b-f2 0) (b-f3 0) (b-f4 0) (b-f5 0))
    (emit-imm64 12 +va-el0-shared+)
    (emit-imm32 10 0)
    (emit (a64-strw 10 12 +off-el0-cur+))
    (emit (a64-mrs-tpidrro-el0 10))
    (emit (a64-strw 10 12 +off-el0-tpidrro+))

    ;; SVC #1: smcGetConfig -> expect FUSE_SKU_INFO (#x83)
    (emit (a64-svc 1))
    (emit-imm64 12 +va-el0-shared+)
    (emit (a64-strw 0 12 +off-cfg-ret+))
    (emit-imm32 8 +fuse-sku-want+)
    (emit (a64-cmp-w-reg 0 8))
    (setq b-f1 *emit-pc*)
    (emit (a64-b-ne 0))

    ;; SVC #2: smcGenerateRandomBytes (SE RNG, 16 bytes)
    (emit-imm64 0 (+ +va-el0-shared+ +off-rng-out+))
    (emit (a64-svc 2))
    (emit-imm64 12 +va-el0-shared+)
    (emit (a64-strw 0 12 +off-rng-svc-ret+))
    (emit-imm32 8 0)
    (emit (a64-cmp-w-reg 0 8))
    (setq b-f2 *emit-pc*)
    (emit (a64-b-ne 0))

    ;; SVC #3: smcDecryptAes (SE AES-128-CBC decrypt with locked slot 10)
    (emit-imm64 0 (+ +va-el0-shared+ +off-smc-aes-in+))
    (emit-imm64 1 (+ +va-el0-shared+ +off-smc-aes-out+))
    (emit (a64-svc 3))
    (emit-imm64 12 +va-el0-shared+)
    (emit (a64-strw 0 12 +off-aes-svc-ret+))
    (emit-imm32 8 0)
    (emit (a64-cmp-w-reg 0 8))
    (setq b-f3 *emit-pc*)
    (emit (a64-b-ne 0))

    ;; Verify decrypted Package2 block 0 words 0 ("PK21") and 3 (#x20)
    (emit (a64-ldrw 9 12 +off-smc-aes-out+))
    (emit-imm32 8 (first *pkg2-words*))
    (emit (a64-cmp-w-reg 9 8))
    (setq b-f4 *emit-pc*)
    (emit (a64-b-ne 0))

    (emit (a64-ldrw 9 12 (+ +off-smc-aes-out+ 12)))
    (emit-imm32 8 (nth 3 *pkg2-words*))
    (emit (a64-cmp-w-reg 9 8))
    (setq b-f5 *emit-pc*)
    (emit (a64-b-ne 0))

    ;; Success marker and park
    (emit-imm32 10 +done-mark+)
    (emit (a64-strw 10 12 +off-done+))
    (emit (a64-b 0))

    ;; Failure marker and park
    (let ((fail-pa *emit-pc*))
      (patch-b-ne b-f1 fail-pa)
      (patch-b-ne b-f2 fail-pa)
      (patch-b-ne b-f3 fail-pa)
      (patch-b-ne b-f4 fail-pa)
      (patch-b-ne b-f5 fail-pa)
      (emit-imm32 10 +fail-mark+)
      (emit (a64-strw 10 12 +off-done+))
      (emit (a64-b 0)))))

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
                  (+ +shared-pa+ +off-done+)        ; 59: EL0 done mailbox
                  +done-mark+                       ; 60: EL0 done marker
                  #xA0                              ; 61: keyslot 10 word 0 sel
                  #xA8                              ; 62: keyslot 10 IV word 0 sel
                  +bpmp-done-mark+))                ; 63: BPMP done marker

  (arm-begin)
  ;; Read FUSE_SKU_INFO -> out[0], handoff[+0x04]
  (arm-read-to-out 0 0)
  (arm-emit (arm-ldr 1 0 (* 4 38))) ; R1 = +iram-handoff+
  (arm-emit (arm-ldr 2 0 (+ #x200 (* 4 0))))
  (arm-emit (arm-str 2 1 #x04))

  ;; Write & sticky-lock PMC_SCRATCH0, attempt denied overwrite -> out[1], handoff[+0x08]
  (arm-store-lit 1 2)         ; PMC_SCRATCH0 = +pmc-scratch-val+
  (arm-store-lit 3 4)         ; PMC_SEC_DISABLE = 1
  (arm-store-lit 1 5)         ; denied overwrite
  (arm-read-to-out 1 1)
  (arm-emit (arm-ldr 1 0 (* 4 38)))
  (arm-emit (arm-ldr 2 0 (+ #x200 (* 4 1))))
  (arm-emit (arm-str 2 1 #x08))

  ;; Enable crypto and SE OP_DONE interrupt
  (arm-store-lit 6 7)         ; PMC_CRYPTO_OP = 0
  (arm-store-lit 8 9)         ; SE_INT_ENABLE = OP_DONE

  ;; Load AES-128 key into keyslot 10 words 0..3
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

  ;; Load AES-128-CBC IV into keyslot 10 words 8..11
  (arm-emit (arm-ldr 3 0 (* 4 62)))
  (loop for ivw in '(#x10111213 #x14151617 #x18191A1B #x1C1D1E1F)
        for i from 0 do
          (w32 (+ +iram-lit+ (* 4 (+ 68 i))) ivw)
          (arm-emit (arm-str 3 1 0))
          (arm-emit (arm-ldr 4 0 (* 4 (+ 68 i))))
          (arm-emit (arm-str 4 2 0))
          (arm-emit (arm-add-imm 3 3 1)))

  ;; Step 1: AES-128-CBC encrypt Package2 plaintext -> +iram-pkg2-ct+ (2 blocks)
  (arm-store-lit 10 11)
  (arm-store-lit 13 31)
  (arm-store-lit 14 32)
  (arm-store-lit 12 20)
  (arm-store-lit 16 21)
  (arm-store-lit 17 4)
  (arm-store-lit 15 4)
  (arm-read-to-out 10 2)

  ;; Step 2: AES-128-CBC decrypt +iram-pkg2-ct+ -> DRAM +pkg2-dram+ (2 blocks)
  (arm-store-lit 33 35)
  (arm-store-lit 34 36)
  (arm-store-lit 10 11)
  (arm-store-lit 12 22)
  (arm-store-lit 16 23)
  (arm-store-lit 17 4)
  (arm-store-lit 15 4)
  (arm-read-to-out 10 3)

  ;; Step 3: SHA-256 over decrypted Package2 in DRAM +pkg2-dram+ (32 B = 256 bits)
  (arm-store-lit 33 36)
  (arm-store-lit 10 11)
  (arm-store-lit 12 24)
  (arm-store-lit 25 4)
  (arm-store-lit 26 30)
  (arm-store-lit 27 7)
  (arm-store-lit 28 30)
  (arm-store-lit 29 7)
  (arm-store-lit 15 4)
  (arm-read-to-out 10 4)

  ;; Copy 8 SHA-256 digest words into +iram-handoff+ + #x10..#x2C
  (arm-emit (arm-ldr 1 0 (* 4 37)))
  (arm-emit (arm-ldr 2 0 (* 4 38)))
  (dotimes (i 8)
    (arm-emit (arm-ldr 3 1 (* 4 i)))
    (arm-emit (arm-str 3 2 (+ #x10 (* 4 i)))))

  ;; Copy first 16-byte ciphertext block into +shared-pa+ + +off-smc-aes-in+
  (arm-emit (arm-ldr 1 0 (* 4 35)))
  (arm-emit (arm-ldr 2 0 (* 4 40)))
  (dotimes (i 4)
    (arm-emit (arm-ldr 3 1 (* 4 i)))
    (arm-emit (arm-str 3 2 (* 4 i))))

  ;; Write handoff magic, Package2 PA, and SE status to +iram-handoff+
  (arm-emit (arm-ldr 1 0 (* 4 38)))
  (arm-emit (arm-ldr 2 0 (* 4 39)))
  (arm-emit (arm-str 2 1 #x00))
  (arm-emit (arm-ldr 2 0 (* 4 36)))
  (arm-emit (arm-str 2 1 #x0C))
  (arm-emit (arm-ldr 2 0 (+ #x200 (* 4 4))))
  (arm-emit (arm-str 2 1 #x30))

  ;; Lock SE keyslot 10 to Secure/EL3-only (clear PERKEY bit 10, clear KEYREAD/UPDATE)
  (arm-store-lit 41 42)
  (arm-store-lit 43 44)

  ;; Release CCPLEX Core 0 at Secure EL3 (+tzram-c0+)
  (arm-store-lit 45 46)
  (arm-store-lit 47 7)
  (arm-store-lit 48 49)
  (arm-store-lit 50 4)
  (arm-store-lit 51 52)
  (arm-store-lit 51 53)
  (arm-store-lit 51 54)
  (arm-store-lit 55 56)
  (arm-store-lit 57 58)

  ;; Poll +shared-pa+ + +off-done+ until Horizon EL0 writes +done-mark+
  (arm-emit (arm-ldr 1 0 (* 4 59)))
  (arm-emit (arm-ldr 2 0 (* 4 60)))
  (arm-emit (arm-ldr 3 1 0))
  (arm-emit (arm-cmp 3 2))
  (arm-emit #x1AFFFFFC)       ; BNE back to LDR R3, [R1]
  (arm-emit (arm-ldr 4 0 (* 4 63)))
  (arm-emit (arm-str 4 0 (+ #x200 (* 4 5)))) ; out[5] = +bpmp-done-mark+
  (arm-emit #xEAFFFFFE))      ; B .

;;; ---- Test Harness ---------------------------------------------------------

(defun test-bpmp-pkg1-secmon-horizon-chain ()
  (soc-reset)
  (dotimes (i 64)
    (dev-dma-write32 (+ +shared-pa+ (* i 4)) 0))
  ;; Stage synthetic 32-byte Package2 plaintext and SE linked lists in IRAM
  (loop for w in *pkg2-words* for i from 0 do (w32 (+ +iram-pkg2-plain+ (* 4 i)) w))
  (w32 (+ +iram-ll-in+ 0) 0)
  (w32 (+ +iram-ll-in+ 4) +iram-pkg2-plain+)
  (w32 (+ +iram-ll-in+ 8) 32)
  (w32 (+ +iram-ll-out+ 0) 0)
  (w32 (+ +iram-ll-out+ 4) +iram-pkg2-ct+)
  (w32 (+ +iram-ll-out+ 8) 32)

  (build-page-tables)
  (emit-el3)
  (emit-el1)
  (emit-el0)
  (emit-bpmp-pkg1-boot)

  (nx-cpu-direct-reset)
  (bpmp-run-frame 16000)

  (check "BPMP verified FUSE_SKU_INFO and sticky-locked PMC_SCRATCH0"
         (list (get-out 0) (get-out 1))
         (list +fuse-sku-want+ +pmc-scratch-val+))
  (check "BPMP SE Package2 encrypt/decrypt/SHA-256 reported OP_DONE"
         (list (get-out 2) (get-out 3) (get-out 4))
         (list #x1A #x1A #x1A))
  (check "decrypted Package2 in DRAM #x80090000 matches plaintext"
         (loop for i below 8 collect (dev-dma-read32 (+ +pkg2-dram+ (* 4 i))))
         *pkg2-words*)
  (check "BPMP IRAM handoff SHA-256 matches FIPS 180-4 reference"
         (loop for i below 8 collect (r32 (+ +iram-handoff+ #x10 (* 4 i))))
         *pkg2-sha256*)
  (check "SecMon EL3 verified handoff, Package2 magic, and locked slot 10"
         (list (dev-dma-read32 (+ +shared-pa+ +off-el3-cur+))
               (dev-dma-read32 (+ +shared-pa+ +off-secmon-ok+))
               (dev-dma-read32 (+ +shared-pa+ +off-kta-el3+)))
         (list #x0C 1 #x7C))
  (check "exception transitions EL3 -> EL1h -> EL0t with TPIDRRO_EL0"
         (list (dev-dma-read32 (+ +shared-pa+ +off-el1-cur+))
               (dev-dma-read32 (+ +shared-pa+ +off-el0-cur+))
               (dev-dma-read32 (+ +shared-pa+ +off-el0-tpidrro+)))
         (list #x04 0 +tpidrro-tag+))
  (check "EL0 -> EL1 SVC -> EL3 SMC counts (3 SVCs: cfg=1, rng=1, aes=1)"
         (list (dev-dma-read32 (+ +shared-pa+ +off-svc-cnt+))
               (dev-dma-read32 (+ +shared-pa+ +off-smc-cfg-cnt+))
               (dev-dma-read32 (+ +shared-pa+ +off-smc-rng-cnt+))
               (dev-dma-read32 (+ +shared-pa+ +off-smc-aes-cnt+)))
         (list 3 1 1 1))
  (check "SVC #1 -> SMC #xC3000001 returned FUSE_SKU_INFO #x83"
         (dev-dma-read32 (+ +shared-pa+ +off-cfg-ret+))
         +fuse-sku-want+)
  (let ((rng-words (loop for i below 4
                         collect (dev-dma-read32 (+ +shared-pa+ +off-rng-out+ (* 4 i))))))
    (check "SVC #2 -> SMC #xC3000006 returned non-zero SE RNG bytes"
           (list (dev-dma-read32 (+ +shared-pa+ +off-rng-svc-ret+))
                 (dev-dma-read32 (+ +shared-pa+ +off-rng-int+))
                 (not (equal rng-words '(0 0 0 0))))
           (list 0 #x1A t)))
  (check "SVC #3 -> SMC #xC3000008 decrypted Package2 block 0 via locked slot 10"
         (list (dev-dma-read32 (+ +shared-pa+ +off-aes-svc-ret+))
               (dev-dma-read32 (+ +shared-pa+ +off-aes-int+))
               (dev-dma-read32 (+ +shared-pa+ +off-aes-err+))
               (loop for i below 4
                     collect (dev-dma-read32 (+ +shared-pa+ +off-smc-aes-out+ (* 4 i)))))
         (list 0 #x1A 0 (subseq *pkg2-words* 0 4)))
  (check "Horizon EL0 and BPMP both reached completion markers"
         (list (dev-dma-read32 (+ +shared-pa+ +off-done+))
               (get-out 5))
         (list +done-mark+ +bpmp-done-mark+))
  (check "zero unexpected EL3/EL1 faults"
         (dev-dma-read32 (+ +shared-pa+ +off-fault-cnt+))
         0)
  (check "no unmapped SoC accesses"
         sys.nx.soc::*soc-unmapped*
         0)
  (host-write-string "nx_ccplex_bpmp_pkg1_secmon_horizon_chain: all passed")
  (host-newline))

(test-bpmp-pkg1-secmon-horizon-chain)
