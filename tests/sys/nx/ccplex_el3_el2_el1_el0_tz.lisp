;;;; ccplex_el3_el2_el1_el0_tz.lisp - Slice 100 full 4-privilege-level T210
;;;; CCPLEX Core 0 LLE boot & trap-chain test:
;;;;   1. Secure EL3 (TZRAM) -> NS EL2h (DRAM) -> NS EL1h (DRAM, high-VA MMU)
;;;;      -> NS EL0t (DRAM, low-VA MMU) coldboot handoff.
;;;;   2. TrustZone access control: SE_TZRAM_SECURITY, MC_SECURITY_CFG0/1/3
;;;;      (TZDRAM lock), and SE_CRYPTO_SECURITY_PERKEY (keyslot 0 secure-only,
;;;;      keyslot 1 NS-accessible). NS RAZ/WI verified from live NS EL1h.
;;;;   3. Split Stage-1 MMU (TTBR0_EL1 + TTBR1_EL1, 4 KiB granule, 1 GiB blocks,
;;;;      T0SZ=25, T1SZ=25, AP=01 user vs AP=00 kernel-only).
;;;;   4. 3-hop synchronous trap & ERET chain:
;;;;      EL0t SVC #0x11 -> EL1h (VBAR_EL1+0x400, high VA)
;;;;      -> HVC #0x22   -> EL2h (VBAR_EL2+0x400)
;;;;      -> SMC #0x33   -> EL3  (VBAR_EL3+0x400, TZRAM)
;;;;      -> ERET -> EL2h -> ERET -> EL1h -> ERET -> EL0t -> SVC #0x99 (exit).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-el3-el2-el1-el0-tz
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-el3-el2-el1-el0-tz)

(defconstant +all+ #xFFFFFFFF)

;; SoC MMIO bases
(defconstant +gicd+  #x50041000)
(defconstant +gicc+  #x50042000)
(defconstant +car+   #x60006000)
(defconstant +flow+  #x60007000)
(defconstant +sb+    #x6000C000)
(defconstant +pmc+   #x7000E400)
(defconstant +se+    #x70012000)
(defconstant +mc+    #x70019000)
(defconstant +tzram+ #x7C010000)

;; TZRAM layout (Secure EL3)
(defconstant +el3-entry+    #x7C010000)
(defconstant +vbar-el3+     #x7C011000)
(defconstant +tzram-secret+ #x7C014000)

;; DRAM layout
(defconstant +el2-entry+    #x80010000)
(defconstant +vbar-el2+     #x80011000)
(defconstant +el1-entry+    #x80012000)
(defconstant +el1-high-off+ #x80013000) ; PA 0x80013000
(defconstant +vbar-el1-pa+  #x80014000)
(defconstant +el0-entry+    #x80016000)
(defconstant +sp-el0+       #x80019000)
(defconstant +sp-el1-va+    #xFFFFFF808001A000)
(defconstant +el1-high-va+  #xFFFFFF8080013000)
(defconstant +vbar-el1-va+  #xFFFFFF8080014000)

;; Shared mailbox (PA 0x80020000, kernel VA 0xFFFFFF8080020000)
(defconstant +shared-pa+    #x80020000)
(defconstant +shared-va+    #xFFFFFF8080020000)

;; Stage-1 MMU tables (TTBR0 = user, TTBR1 = kernel)
(defconstant +ttbr0-pa+     #x80040000)
(defconstant +ttbr1-pa+     #x80041000)

;; Secure TZDRAM carveout [0x80100000, 0x80200000)
(defconstant +tzdram-base+  #x80100000)

;; Sentinels
(defconstant +tzram-magic+   #xCAFEBABE)
(defconstant +tzdram-magic+  #xDEAD5EC0)
(defconstant +se-key0-magic+ #x5EC0FEED)
(defconstant +se-key1-magic+ #x11223344)
(defconstant +done-mark+     #xBEEF0100)

;; Shared mailbox word offsets
(defconstant +mb-el2-cur+      #x00) ; CurrentEL seen in EL2h
(defconstant +mb-el1-cur+      #x04) ; CurrentEL seen in EL1h
(defconstant +mb-el0-cur+      #x08) ; CurrentEL seen in EL0t (saved via x1 before SVC? no, direct write)
(defconstant +mb-ns-tzram+     #x0C) ; NS read of TZRAM (expect 0)
(defconstant +mb-ns-tzdram+    #x10) ; NS read of TZDRAM (expect 0)
(defconstant +mb-ns-key0+      #x14) ; NS read of SE keyslot 0 (expect 0)
(defconstant +mb-ns-key1+      #x18) ; NS read of SE keyslot 1 (expect +se-key1-magic+)
(defconstant +mb-esr-el1+      #x1C) ; ESR_EL1 for SVC #0x11
(defconstant +mb-esr-el2+      #x20) ; ESR_EL2 for HVC #0x22
(defconstant +mb-esr-el3+      #x24) ; ESR_EL3 for SMC #0x33
(defconstant +mb-el3-tzram+    #x28) ; Secure EL3 re-read of TZRAM secret
(defconstant +mb-el3-tzdram+   #x2C) ; Secure EL3 re-read of TZDRAM secret
(defconstant +mb-el3-key0+     #x30) ; Secure EL3 re-read of SE keyslot 0
(defconstant +mb-el2-post-smc+ #x34) ; x0 seen in EL2h after SMC return
(defconstant +mb-el1-post-hvc+ #x38) ; x0 seen in EL1h after HVC return
(defconstant +mb-el0-result+   #x3C) ; x0 seen in EL0t after SVC return
(defconstant +mb-done+         #x40) ; +done-mark+
(defconstant +mb-gic-ok+       #x44) ; GICD_CTLR | (GICC_CTLR << 8) seen in EL3

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun r32 (pa) (soc-read32 pa))
(defun w32 (pa v) (soc-write32 pa v +all+))
(defun w64 (pa v)
  (dev-dma-write32 pa (logand v +all+))
  (dev-dma-write32 (+ pa 4) (logand (ash v -32) +all+)))

;; Minimal AArch64 assembler
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-add-imm (rd rn imm12)
  (logior #x91000000 (ash (logand imm12 #xFFF) 10) (ash rn 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-and-w-ffff (rd rn)
  (logior #x12003C00 (ash rn 5) rd))
(defun a64-subs-wzr-imm (rn imm12)
  (logior #x71000000 (ash (logand imm12 #xFFF) 10) (ash rn 5) 31))
(defun a64-beq (off-insns)
  (logior #x54000000 (ash (logand off-insns #x7FFFF) 5) 0))
(defun a64-b (off-insns)
  (logior #x14000000 (logand off-insns #x3FFFFFF)))
(defun a64-br (rn)
  (logior #xD61F0000 (ash rn 5)))
(defun a64-orr-x-1 (rd rn)
  (logior #xB2400000 (ash rn 5) rd))
(defun a64-svc (imm16)
  (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-hvc (imm16)
  (logior #xD4000002 (ash (logand imm16 #xFFFF) 5)))
(defun a64-smc (imm16)
  (logior #xD4000003 (ash (logand imm16 #xFFFF) 5)))

(defconstant +insn-isb+  #xD5033FDF)
(defconstant +insn-wfi+  #xD503207F)
(defconstant +insn-eret+ #xD69F03E0)

(defun a64-msr-scr-el3 (rt)   (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)  (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)   (logior #xD51E4020 rt))
(defun a64-msr-vbar-el3 (rt)  (logior #xD51EC000 rt))
(defun a64-mrs-esr-el3 (rt)   (logior #xD53E5200 rt))

(defun a64-msr-hcr-el2 (rt)   (logior #xD51C1100 rt))
(defun a64-msr-spsr-el2 (rt)  (logior #xD51C4000 rt))
(defun a64-msr-elr-el2 (rt)   (logior #xD51C4020 rt))
(defun a64-msr-vbar-el2 (rt)  (logior #xD51CC000 rt))
(defun a64-mrs-esr-el2 (rt)   (logior #xD53C5200 rt))

(defun a64-msr-mair-el1 (rt)  (logior #xD518A200 rt))
(defun a64-msr-tcr-el1 (rt)   (logior #xD5182040 rt))
(defun a64-msr-ttbr0-el1 (rt) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt) (logior #xD5182020 rt))
(defun a64-msr-sctlr-el1 (rt) (logior #xD5181000 rt))
(defun a64-mrs-sctlr-el1 (rt) (logior #xD5381000 rt))
(defun a64-msr-vbar-el1 (rt)  (logior #xD518C000 rt))
(defun a64-msr-spsr-el1 (rt)  (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)   (logior #xD5184020 rt))
(defun a64-msr-sp-el0 (rt)    (logior #xD5184100 rt))
(defun a64-mrs-esr-el1 (rt)   (logior #xD5385200 rt))
(defun a64-mrs-currentel (rt) (logior #xD5384240 rt))

(defvar *emit-pc* 0)
(defvar *emit-dram-p* nil)

(defun emit-at (addr dram-p)
  (setq *emit-pc* addr *emit-dram-p* dram-p))

(defun emit (insn)
  (if *emit-dram-p*
      (dev-dma-write32 *emit-pc* insn)
      (w32 *emit-pc* insn))
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (let ((lo (logand val #xFFFF))
        (hi (logand (ash val -16) #xFFFF)))
    (emit (a64-movz rd lo 0))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-imm64 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((h1 (logand (ash val -16) #xFFFF))
        (h2 (logand (ash val -32) #xFFFF))
        (h3 (logand (ash val -48) #xFFFF)))
    (when (/= h1 0) (emit (a64-movk rd h1 1)))
    (when (/= h2 0) (emit (a64-movk rd h2 2)))
    (when (/= h3 0) (emit (a64-movk rd h3 3)))))

(defun emit-w32 (base off val)
  (emit-imm32 10 base)
  (emit-imm32 11 val)
  (emit (a64-strw 11 10 off)))

(defun emit-save-r32 (base off mb-addr mb-off)
  (emit-imm32 10 base)
  (emit (a64-ldrw 11 10 off))
  (emit-imm64 12 mb-addr)
  (emit (a64-strw 11 12 mb-off)))

(defun build-el3 ()
  ;; Entry at TZRAM 0x7C010000
  (emit-at +el3-entry+ nil)
  (emit-imm32 10 +vbar-el3+)
  (emit (a64-msr-vbar-el3 10))
  (emit +insn-isb+)

  ;; Write secrets to TZRAM and TZDRAM
  (emit-w32 +tzram-secret+ 0 +tzram-magic+)
  (emit-w32 +tzdram-base+  0 +tzdram-magic+)

  ;; Program SE keyslot 0 (secure-only) and keyslot 1 (NS-accessible)
  (emit-w32 +se+ #x31C #x00)
  (emit-w32 +se+ #x320 +se-key0-magic+)
  (emit-w32 +se+ #x31C #x10)
  (emit-w32 +se+ #x320 +se-key1-magic+)
  ;; Clear bit 0 of SE_CRYPTO_SECURITY_PERKEY (sticky-0) -> keyslot 0 is Secure-only
  (emit-w32 +se+ #x280 #xFFFE)
  ;; Lock SE_TZRAM_SECURITY bit 0 = 1 (already 1 at reset, write explicitly)
  (emit-w32 +se+ #x004 #x1)

  ;; Lock MC TZDRAM carveout [0x80100000, 0x80200000) and MC_SECURITY_CFG3
  (emit-w32 +mc+ #x070 +tzdram-base+)
  (emit-w32 +mc+ #x074 1)
  (emit-w32 +mc+ #x9BC 1)

  ;; Enable GIC-400 Group 0 & Group 1 in Secure EL3 before dropping to NS
  (emit-w32 +gicd+ #x000 3)
  (emit-w32 +gicc+ #x000 3)
  (emit-save-r32 +gicd+ #x000 +shared-pa+ +mb-gic-ok+)
  (emit-save-r32 +gicc+ #x000 +shared-pa+ (+ +mb-gic-ok+ 4))

  ;; Drop Secure EL3 -> NS EL2h: SCR_EL3 = RW(10) | HCE(8) | NS(0) = 0x501
  (emit-imm32 10 #x501)
  (emit (a64-msr-scr-el3 10))
  ;; SPSR_EL3 = EL2h (9) | DAIF masked (0x3C0) = 0x3C9
  (emit-imm32 10 #x3C9)
  (emit (a64-msr-spsr-el3 10))
  (emit-imm32 10 +el2-entry+)
  (emit (a64-msr-elr-el3 10))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; VBAR_EL3 + 0x400: lower-EL AArch64 synchronous (SMC #0x33 from EL2h)
  (emit-at (+ +vbar-el3+ #x400) nil)
  (emit (a64-mrs-esr-el3 10))
  (emit-imm32 11 +shared-pa+)
  (emit (a64-strw 10 11 +mb-esr-el3+))
  ;; Re-read TZRAM, TZDRAM, and SE keyslot 0 secrets from Secure EL3
  (emit-save-r32 +tzram-secret+ 0 +shared-pa+ +mb-el3-tzram+)
  (emit-save-r32 +tzdram-base+  0 +shared-pa+ +mb-el3-tzdram+)
  (emit-w32 +se+ #x31C #x00)
  (emit-save-r32 +se+ #x320 +shared-pa+ +mb-el3-key0+)
  ;; Transform x0: +0x0004 (0x1230 -> 0x1234) and ERET to NS EL2h
  (emit (a64-add-imm 0 0 #x004))
  (emit +insn-eret+))

(defun build-el2 ()
  ;; Entry at DRAM 0x80010000 (NS EL2h)
  (emit-at +el2-entry+ t)
  (emit-imm32 10 +vbar-el2+)
  (emit (a64-msr-vbar-el2 10))
  (emit (a64-mrs-currentel 10))
  (emit-imm32 11 +shared-pa+)
  (emit (a64-strw 10 11 +mb-el2-cur+))

  ;; HCR_EL2.RW = 1 (bit 31) -> EL1 is AArch64
  (emit-imm32 10 #x80000000)
  (emit (a64-msr-hcr-el2 10))

  ;; Drop NS EL2h -> NS EL1h: SPSR_EL2 = EL1h (5) | DAIF masked (0x3C0) = 0x3C5
  (emit-imm32 10 #x3C5)
  (emit (a64-msr-spsr-el2 10))
  (emit-imm32 10 +el1-entry+)
  (emit (a64-msr-elr-el2 10))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; VBAR_EL2 + 0x400: lower-EL AArch64 synchronous (HVC #0x22 from EL1h)
  (emit-at (+ +vbar-el2+ #x400) t)
  (emit (a64-mrs-esr-el2 10))
  (emit-imm32 11 +shared-pa+)
  (emit (a64-strw 10 11 +mb-esr-el2+))
  ;; Transform x0: +0x0030 (0x1200 -> 0x1230), invoke SMC #0x33 -> Secure EL3
  (emit (a64-add-imm 0 0 #x030))
  (emit (a64-smc #x33))
  ;; Back from EL3: record returned x0 (0x1234) and ERET to NS EL1h
  (emit-imm32 11 +shared-pa+)
  (emit (a64-strw 0 11 +mb-el2-post-smc+))
  (emit +insn-eret+))

(defun build-el1 ()
  ;; Entry at DRAM 0x80012000 (NS EL1h, MMU off)
  (emit-at +el1-entry+ t)
  (emit (a64-mrs-currentel 10))
  (emit-imm32 11 +shared-pa+)
  (emit (a64-strw 10 11 +mb-el1-cur+))

  ;; Probe TrustZone RAZ/WI from live NS EL1h before turning MMU on
  (emit-save-r32 +tzram-secret+ 0 +shared-pa+ +mb-ns-tzram+)
  (emit-w32 +tzram-secret+ 0 #xBAD00001)
  (emit-save-r32 +tzdram-base+  0 +shared-pa+ +mb-ns-tzdram+)
  (emit-w32 +tzdram-base+  0 #xBAD00002)

  ;; Probe SE keyslot 0 (secure-only -> RAZ/WI) and keyslot 1 (NS -> readable)
  (emit-w32 +se+ #x31C #x00)
  (emit-save-r32 +se+ #x320 +shared-pa+ +mb-ns-key0+)
  (emit-w32 +se+ #x320 #xBAD0BEEF)
  (emit-w32 +se+ #x31C #x10)
  (emit-save-r32 +se+ #x320 +shared-pa+ +mb-ns-key1+)
  ;; Attempt to unlock SE_CRYPTO_SECURITY_PERKEY from NS (must be ignored)
  (emit-w32 +se+ #x280 #xFFFF)

  ;; Enable split Stage-1 MMU (TTBR0_EL1 + TTBR1_EL1, T0SZ=25, T1SZ=25, 4 KiB granule)
  (emit-imm32 10 #xFF00)
  (emit (a64-msr-mair-el1 10))
  (emit-imm32 10 #x80190019)
  (emit (a64-msr-tcr-el1 10))
  (emit-imm32 10 +ttbr0-pa+)
  (emit (a64-msr-ttbr0-el1 10))
  (emit-imm32 10 +ttbr1-pa+)
  (emit (a64-msr-ttbr1-el1 10))
  (emit +insn-isb+)
  (emit (a64-mrs-sctlr-el1 10))
  (emit (a64-orr-x-1 10 10))
  (emit (a64-msr-sctlr-el1 10))
  (emit +insn-isb+)

  ;; Branch into high-VA EL1h trampoline via TTBR1_EL1
  (emit-imm64 10 +el1-high-va+)
  (emit (a64-br 10))

  ;; High-VA EL1h setup (PA 0x80013000, VA 0xFFFFFF80_80013000)
  (emit-at +el1-high-off+ t)
  (emit-imm64 10 +vbar-el1-va+)
  (emit (a64-msr-vbar-el1 10))
  (emit-imm64 10 +sp-el1-va+)
  (emit (a64-add-imm 31 10 0))       ; MOV SP, X10 (SP_EL1)
  (emit-imm32 10 +sp-el0+)
  (emit (a64-msr-sp-el0 10))
  ;; Drop NS EL1h -> NS EL0t: SPSR_EL1 = EL0t (0) | DAIF masked (0x3C0) = 0x3C0
  (emit-imm32 10 #x3C0)
  (emit (a64-msr-spsr-el1 10))
  (emit-imm32 10 +el0-entry+)
  (emit (a64-msr-elr-el1 10))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun build-el1-vector ()
  "Emit VBAR_EL1+0x400 lower-EL AArch64 sync handler with exact B.EQ offset."
  (let ((base (+ +vbar-el1-pa+ #x400)))
    ;; Build SVC #0x11 body at base+16
    (setq *emit-pc* (+ base 16) *emit-dram-p* t)
    (emit-imm64 12 +shared-va+)
    (emit (a64-strw 10 12 +mb-esr-el1+))
    (emit (a64-add-imm 0 0 #x200))
    (emit (a64-hvc #x22))
    (emit-imm64 12 +shared-va+)
    (emit (a64-strw 0 12 +mb-el1-post-hvc+))
    (emit +insn-eret+)
    (let ((exit-pa *emit-pc*))
      ;; Build exit body (SVC #0x99) at exit-pa
      (emit-imm64 12 +shared-va+)
      (emit-imm32 13 +done-mark+)
      (emit (a64-strw 13 12 +mb-done+))
      (emit +insn-wfi+)
      (emit (a64-b -1))
      ;; Emit header at base with exact B.EQ offset from base+12 to exit-pa
      (emit-at base t)
      (emit (a64-mrs-esr-el1 10))
      (emit (a64-and-w-ffff 11 10))
      (emit (a64-subs-wzr-imm 11 #x99))
      (emit (a64-beq (ash (- exit-pa (+ base 12)) -2))))))

(defun build-el0 ()
  ;; Entry at DRAM 0x80016000 (NS EL0t, low-VA TTBR0_EL1)
  (emit-at +el0-entry+ t)
  ;; Record CurrentEL? (MRS CurrentEL is EL1+ only; EL0 skips it)
  ;; Seed x0 = 0x1000 and fire SVC #0x11 -> EL1h -> HVC #0x22 -> EL2h -> SMC #0x33 -> EL3
  (emit-imm32 0 #x1000)
  (emit (a64-svc #x11))
  ;; Store final returned x0 (expect 0x1234) into shared mailbox via EL0-RW alias VA 0xC0020000
  (emit-imm32 11 (+ #x40000000 +shared-pa+))
  (emit (a64-strw 0 11 +mb-el0-result+))
  ;; Exit cleanly via SVC #0x99
  (emit (a64-svc #x99))
  (emit (a64-b -1)))

(defun setup-mmu-tables ()
  ;; TTBR0_EL1 (user): 1 GiB blocks
  ;;   entry 2 (0x80000000 -> PA 0x80000000): AP=11 RO EL1+EL0 (executable at EL1 & EL0!), AF=1, AttrIndx=1
  ;;   entry 3 (0xC0000000 -> PA 0x80000000): AP=01 RW EL1+EL0 (EL0 data/mailbox alias), AF=1, AttrIndx=1
  (w64 (+ +ttbr0-pa+ 16) #x800004C5)
  (w64 (+ +ttbr0-pa+ 24) #x80000445)
  ;; TTBR1_EL1 (kernel): 1 GiB blocks
  ;;   entry 1 (0xFFFFFF80_40000000..): AP=00 EL1-only RW, AF=1, AttrIndx=1
  ;;   entry 2 (0xFFFFFF80_80000000..): AP=00 EL1-only RW, AF=1, AttrIndx=1
  (w64 (+ +ttbr1-pa+ 8)  #x40000405)
  (w64 (+ +ttbr1-pa+ 16) #x80000405))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (dotimes (i 32)
    (dev-dma-write32 (+ +shared-pa+ (* i 4)) 0))
  (setup-mmu-tables)
  (build-el3)
  (build-el2)
  (build-el1)
  (build-el1-vector)
  (build-el0)

  ;; Power on CCPLEX Core 0 and release from reset at TZRAM (Secure EL3)
  (dolist (p '(0 15 14))
    (w32 (+ +pmc+ #x30) (logior #x100 p)))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +el3-entry+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (dotimes (i 4000)
    (declare (ignore i))
    (when (= (dev-dma-read32 (+ +shared-pa+ +mb-done+)) +done-mark+)
      (return))
    (ccplex-step))

  (check "completion marker (+done-mark+)"
         (dev-dma-read32 (+ +shared-pa+ +mb-done+)) +done-mark+)
  (check "EL3 enabled GICD_CTLR=3 and GICC_CTLR=3"
         (list (dev-dma-read32 (+ +shared-pa+ +mb-gic-ok+))
               (dev-dma-read32 (+ +shared-pa+ (+ +mb-gic-ok+ 4))))
         '(3 3))
  (check "4-EL boot reached NS EL2h (CurrentEL=0x8) and NS EL1h (CurrentEL=0x4)"
         (list (dev-dma-read32 (+ +shared-pa+ +mb-el2-cur+))
               (dev-dma-read32 (+ +shared-pa+ +mb-el1-cur+)))
         '(8 4))
  (check "NS reads of TZRAM, TZDRAM, and SE keyslot 0 are RAZ"
         (list (dev-dma-read32 (+ +shared-pa+ +mb-ns-tzram+))
               (dev-dma-read32 (+ +shared-pa+ +mb-ns-tzdram+))
               (dev-dma-read32 (+ +shared-pa+ +mb-ns-key0+)))
         '(0 0 0))
  (check "NS read of SE keyslot 1 succeeds"
         (dev-dma-read32 (+ +shared-pa+ +mb-ns-key1+)) +se-key1-magic+)
  (check "TrustZone denied counters (TZRAM=2, TZDRAM=2)"
         (list sys.nx.soc::*soc-tzram-denied* sys.nx.soc::*soc-tzdram-denied*)
         '(2 2))
  (check "trap chain ESR ECs (SVC=0x15, HVC=0x16, SMC=0x17)"
         (list (ash (dev-dma-read32 (+ +shared-pa+ +mb-esr-el1+)) -26)
               (ash (dev-dma-read32 (+ +shared-pa+ +mb-esr-el2+)) -26)
               (ash (dev-dma-read32 (+ +shared-pa+ +mb-esr-el3+)) -26))
         '(#x15 #x16 #x17))
  (check "trap chain ESR ISS values (0x11, 0x22, 0x33)"
         (list (logand (dev-dma-read32 (+ +shared-pa+ +mb-esr-el1+)) #xFFFF)
               (logand (dev-dma-read32 (+ +shared-pa+ +mb-esr-el2+)) #xFFFF)
               (logand (dev-dma-read32 (+ +shared-pa+ +mb-esr-el3+)) #xFFFF))
         '(#x11 #x22 #x33))
  (check "Secure EL3 secrets intact after NS tamper attempts"
         (list (dev-dma-read32 (+ +shared-pa+ +mb-el3-tzram+))
               (dev-dma-read32 (+ +shared-pa+ +mb-el3-tzdram+))
               (dev-dma-read32 (+ +shared-pa+ +mb-el3-key0+)))
         (list +tzram-magic+ +tzdram-magic+ +se-key0-magic+))
  (check "x0 propagated cleanly back across EL3->EL2h->EL1h->EL0t (0x1234)"
         (list (dev-dma-read32 (+ +shared-pa+ +mb-el2-post-smc+))
               (dev-dma-read32 (+ +shared-pa+ +mb-el1-post-hvc+))
               (dev-dma-read32 (+ +shared-pa+ +mb-el0-result+)))
         '(#x1234 #x1234 #x1234))
  (check "no unmapped SoC accesses" *soc-unmapped* 0)
  (format t "nx_ccplex_el3_el2_el1_el0_tz: all passed~%"))

(run-test)
