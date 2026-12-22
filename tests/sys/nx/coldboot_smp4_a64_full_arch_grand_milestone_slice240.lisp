;;;; coldboot_smp4_a64_full_arch_grand_milestone_slice240.lisp - Switch/NX LLE
;;;; Grand Milestone Slice 240:
;;;;   Unified 4-Core SMP Full AArch64 Architecture Grand Milestone combining
;;;;   Slices 236-239 in ONE live 4-core cold-boot run (BPMP -> EL3 -> EL2 -> EL1h -> EL0t):
;;;;   - Pillar 1 (Slice 236 — EL3 Secure Monitor):
;;;;       Real VBAR_EL3 (+0x400 Sync, +0x500 FIQ) + per-core TPIDR_EL3 in TZRAM,
;;;;       live SMC #0x101 (EL2), #0x102 atomic secure counter across all 4 cores
;;;;       (1..4), #0x103 derived token, SCR_EL3.FIQ=1 routing Group 0 CNTPS PPI 29
;;;;       FIQ to VBAR_EL3+0x500 (Core 0, GICC_IAR read before clearing CNTPS_CTL),
;;;;       and SCR_EL3.SMD=1 trapping SMC as UNDEF (EC=#x00) at EL1h and EL2h.
;;;;   - Pillar 2 (Slice 237 — Self-Hosted Debug, PMU & DC ZVA):
;;;;       Stage-1 L3 identity MMU (EL1 AP=00 #x703, EL0/shared AP=01 #x743),
;;;;       DCZID_EL0=4 + DC ZVA zeroing 4 per-core 64-byte buffers, per-core
;;;;       TPIDR_EL2/EL1/RO/EL0 isolation + EL0 write trap on TPIDRRO_EL0 (EC=#x00),
;;;;       live PMCCNTR_EL0 delta across 8 NOPs, BRK #0x240, HW breakpoint/watchpoint,
;;;;       and SW single-step (Core 0).
;;;;   - Pillar 3 (Slice 238 — Crypto Extensions & WFE/SEV):
;;;;       Core 0: FIPS-197 AES-128 encrypt+decrypt round-trip + DMB SY + SEV wake.
;;;;       Core 1: FIPS 180-4 SHA-256('abc') compression.
;;;;       Core 2: PMULL/PMULL2 + CRC32/CRC32C (b/h/w/x).
;;;;       Core 3: SEVL/WFE wake handshake waiting for Core 0 SEV + SHA-1('abc').
;;;;   - Pillar 4 (Slice 239 — AdvSIMD/NEON):
;;;;       Core 0: LD4/ST4 (16B RGBA de-interleave & re-interleave in DRAM).
;;;;       Core 1: TBL (1-reg & 2-reg) + TBX (out-of-range lanes preserved).
;;;;       Core 2: ZIP1/ADDP/ADDV (4S).
;;;;       Core 3: SQADD (4S saturating edges + FPSR.QC sticky bit) + FMLA (4S).
;;;;   - Completion:
;;;;       PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2400000, mb-unexp-cnt=0,
;;;;       sys.nx.soc::*soc-unmapped*=0.
;;;;
;;;; Note: Never reads MPIDR_EL1 from EL0 (core ID is passed in X19 from EL1).
;;;;
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-coldboot-smp4-a64-full-arch-grand-milestone-slice240
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-smp4-a64-full-arch-grand-milestone-slice240)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~a~%" label)
      (progn (format t "FAIL ~a: got ~s want ~s~%" label got want) (fail))))

;; Hardware addresses
(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +gicd+          #x50041000)
(defconstant +gicc+          #x50042000)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +pmc+           #x7000E400)
(defconstant +pmc-toggle+    #x7000E430)
(defconstant +sysctr+        #x700F0000)

;; TZRAM Secure EL3 layout
(defconstant +tzram+         #x7C010000)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +el3-sync+      #x7C011800)
(defconstant +el3-fiq+       #x7C011B80)
(defconstant +el3-unexp+     #x7C011C80)
(defconstant +sec-ctx-base+  #x7C012000) ; #x100 bytes/core -> TPIDR_EL3
(defconstant +sec-counter+   #x7C012400) ; atomic secure counter in TZRAM
(defconstant +sp3-base+      #x7C013000) ; 4 cores: #x7C013000..#x7C016000

;; DRAM layout (identity-mapped L1 -> L2 -> L3 4 KiB page tables)
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-sync-el1h+ #x80014800)
(defconstant +el1-sync-el0t+ #x80014B00)
(defconstant +el1-unexp+     #x80015000)
(defconstant +sp1-base+      #x80016800) ; 4 cores: #x80016800..#x80019800
(defconstant +shared+        #x80020000)
(defconstant +data-base+     #x80021000) ; crypto + NEON input tables
(defconstant +zva-buf+       #x80021800) ; 4 x 64-byte aligned DC ZVA buffers
(defconstant +wp-buf+        #x80021A00) ; 4 x 8-byte HW watchpoint targets
(defconstant +out-base+      #x80022000) ; crypto + NEON output buffers
(defconstant +vbar-el2+      #x80050000)
(defconstant +el2-sync-el2h+ #x80050800)
(defconstant +el2-sync-el1h+ #x80050900)
(defconstant +el2-unexp+     #x80050B00)
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800) ; 4 cores: #x80054800..#x80057800
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211800) ; 4 cores: #x80211800..#x80214800

;; Input table offsets from +data-base+
(defconstant +in-aes-pt+     #x000) ; 16 bytes
(defconstant +in-aes-rk+     #x010) ; 11 * 16 = 176 bytes (#x010..#x0BF)
(defconstant +in-sha256-h+   #x100) ; 32 bytes (H0..H7)
(defconstant +in-sha256-msg+ #x120) ; 64 bytes (16 uint32 words)
(defconstant +in-sha256-k+   #x160) ; 256 bytes (64 uint32 words)
(defconstant +in-pmull-a+    #x260) ; 16 bytes
(defconstant +in-pmull-b+    #x270) ; 16 bytes
(defconstant +in-sha1-h+     #x280) ; 16 bytes (H0..H3) + H4 at #x290
(defconstant +in-sha1-msg+   #x2A0) ; 64 bytes (16 uint32 words)
(defconstant +in-sha1-k+     #x2E0) ; 16 bytes (4 uint32 words)
(defconstant +in-rgba+       #x300) ; 64 bytes (16 RGBA pixels)
(defconstant +in-tbl0+       #x340) ; 16 bytes
(defconstant +in-tbl1+       #x350) ; 16 bytes
(defconstant +in-idx1+       #x360) ; 16 bytes
(defconstant +in-idx2+       #x370) ; 16 bytes
(defconstant +in-tbx-seed+   #x380) ; 16 bytes
(defconstant +in-perm-a+     #x390) ; 16 bytes
(defconstant +in-perm-b+     #x3A0) ; 16 bytes
(defconstant +in-sqadd-a+    #x3B0) ; 16 bytes
(defconstant +in-sqadd-b+    #x3C0) ; 16 bytes
(defconstant +in-fp-c+       #x3D0) ; 16 bytes
(defconstant +in-fp-x+       #x3E0) ; 16 bytes
(defconstant +in-fp-y+       #x3F0) ; 16 bytes

;; Output buffer offsets from +out-base+
(defconstant +out-aes-ct+    #x000) ; 16 bytes (Core 0)
(defconstant +out-aes-pt+    #x010) ; 16 bytes (Core 0)
(defconstant +out-sha256+    #x020) ; 32 bytes (Core 1)
(defconstant +out-pmull-lo+  #x040) ; 16 bytes (Core 2)
(defconstant +out-pmull-hi+  #x050) ; 16 bytes (Core 2)
(defconstant +out-crc32+     #x060) ; 16 bytes (Core 2)
(defconstant +out-crc32c+    #x070) ; 16 bytes (Core 2)
(defconstant +out-sha1+      #x080) ; 20 bytes (Core 3)
(defconstant +out-rgba-r+    #x0A0) ; 16 bytes (Core 0)
(defconstant +out-rgba-g+    #x0B0) ; 16 bytes (Core 0)
(defconstant +out-rgba-b+    #x0C0) ; 16 bytes (Core 0)
(defconstant +out-rgba-a+    #x0D0) ; 16 bytes (Core 0)
(defconstant +out-st4+       #x0E0) ; 64 bytes (Core 0)
(defconstant +out-tbl1+      #x120) ; 16 bytes (Core 1)
(defconstant +out-tbl2+      #x130) ; 16 bytes (Core 1)
(defconstant +out-tbx1+      #x140) ; 16 bytes (Core 1)
(defconstant +out-zip1+      #x150) ; 16 bytes (Core 2)
(defconstant +out-addp+      #x160) ; 16 bytes (Core 2)
(defconstant +out-addv+      #x170) ; 4 bytes  (Core 2)
(defconstant +out-sqadd+     #x180) ; 16 bytes (Core 3)
(defconstant +out-fmla+      #x190) ; 16 bytes (Core 3)

;; Control register constants
(defconstant +scr-el3-init+  #x505)      ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +scr-smd-bit+   #x80)       ; SMD(7)
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)

;; Protocol constants
(defconstant +boot-seed+       #xB2400004)
(defconstant +done-mark+       #xD2400000)
(defconstant +sec-tok-base+    #x5EC00000)
(defconstant +smc-cfg-magic+   #xCAFE0240)
(defconstant +smc-rnd-magic+   #xA5A50240)
(defconstant +tpidr-el2-base+  #x20002400) ; low nibble 0 for OR with core_id 0..3
(defconstant +tpidr-el1-base+  #x10002400)
(defconstant +tpidrro-el0-base+ #x50002400)
(defconstant +tpidr-el0-base+  #x70002400)
(defconstant +wp-val+          #xCAFEBABE)
(defconstant +swstep-init+     #x1000)
(defconstant +sev-magic+       #x5E70C0DE)
(defconstant +fpsr-qc-bit+     #x08000000) ; FPSR.QC (bit 27)

;; SMC / HVC / BRK / SVC immediates
(defconstant +smc-fn-cfg+      #xC2000001)
(defconstant +smc-fn-inc+      #xC2000002)
(defconstant +smc-fn-rnd+      #xC2000003)
(defconstant +smc-fn-smd+      #xC2000004)
(defconstant +smc-fn-arm+      #xC2000006)
(defconstant +smc-imm-cfg+     #x101)
(defconstant +smc-imm-inc+     #x102)
(defconstant +smc-imm-rnd+     #x103)
(defconstant +smc-imm-smd+     #x104)
(defconstant +smc-imm-blk+     #x105)
(defconstant +smc-imm-arm+     #x106)
(defconstant +hvc-smd-el2+     #x240)
(defconstant +brk-el0-imm+     #x240)
(defconstant +svc-imm-step+    #x55)
(defconstant +svc-imm-done+    #x7F)

;; Expected ESR values (IL=1 bit 25 set)
(defconstant +esr-undef+       #x02000000) ; EC=0x00, IL=1, ISS=0
(defconstant +esr-svc-done+    #x5600007F) ; EC=0x15, IL=1, imm16=0x07F
(defconstant +esr-hvc-240+     #x5A000240) ; EC=0x16, IL=1, imm16=0x240
(defconstant +esr-smc-102+     #x5E000102) ; EC=0x17, IL=1, imm16=0x102
(defconstant +esr-hw-bp+       #xC2000022) ; EC=0x30, IL=1, ISS=0x22
(defconstant +esr-sw-step+     #xCB000022) ; EC=0x32, IL=1, ISS=0x01000022
(defconstant +esr-hw-wp-w+     #xD2000062) ; EC=0x34, IL=1, ISS=0x62
(defconstant +esr-brk-el0+     #xF2000240) ; EC=0x3C, IL=1, imm16=0x240

;; Per-core secure context offsets (at +sec-ctx-base+ + core_id * #x100)
(defconstant +ctx-core-id+     #x00)
(defconstant +ctx-smc-cnt+     #x04)
(defconstant +ctx-last-imm+    #x08)
(defconstant +ctx-token+       #x0C)

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+         #x000) ; 4 words
(defconstant +mb-el2-cur+         #x010) ; 4 words
(defconstant +mb-el1-cur+         #x020) ; 4 words
(defconstant +mb-el0-seen+        #x030) ; 4 words
(defconstant +mb-el0-spsr+        #x040) ; 4 words
(defconstant +mb-done-esr+        #x050) ; 4 words
;; Pillar 1 (EL3)
(defconstant +mb-el2-r1+          #x060) ; 4 words (token from EL2 SMC)
(defconstant +mb-el1-r1+          #x070) ; 4 words (derived token from EL1 SMC)
(defconstant +mb-el1-r3+          #x080) ; 4 words (unique seq 1..4)
(defconstant +mb-esr-smc102+      #x090)
(defconstant +mb-sec-cnt-mirror+  #x094)
(defconstant +mb-smc-phase-done+  #x098)
(defconstant +mb-el3-fiq-cnt+     #x09C)
(defconstant +mb-el3-fiq-iar+     #x0A0)
(defconstant +mb-el3-fiq-tpidr+   #x0A4)
(defconstant +mb-el1-smd-cnt+     #x0A8)
(defconstant +mb-el1-smd-esr+     #x0AC)
(defconstant +mb-hvc240-cnt+      #x0B0)
(defconstant +mb-hvc240-esr+      #x0B4)
(defconstant +mb-el2-smd-cnt+     #x0B8)
(defconstant +mb-el2-smd-esr+     #x0BC)
;; Pillar 2 (Debug/PMU/DC ZVA)
(defconstant +mb-tpidr-el2+       #x0C0) ; 4 words
(defconstant +mb-tpidr-el1+       #x0D0) ; 4 words
(defconstant +mb-tpidrro-el0+     #x0E0) ; 4 words
(defconstant +mb-tpidr-el0+       #x0F0) ; 4 words
(defconstant +mb-tpidrro-trap-esr+ #x100) ; 4 words
(defconstant +mb-tpidrro-trap-cnt+ #x110) ; 4 words
(defconstant +mb-dczid+           #x120) ; 4 words
(defconstant +mb-pmccntr-delta+   #x130) ; 4 words
(defconstant +mb-hwbp-esr+        #x140)
(defconstant +mb-hwbp-elr-ok+     #x144)
(defconstant +mb-hwwp-esr+        #x148)
(defconstant +mb-hwwp-far+        #x14C)
(defconstant +mb-el0-brk-esr+     #x150)
(defconstant +mb-swstep-start+    #x154)
(defconstant +mb-swstep-esr+      #x158)
(defconstant +mb-swstep-spsr+     #x15C)
(defconstant +mb-swstep-elr-ok+   #x160)
(defconstant +mb-swstep-val+      #x164)
;; Pillar 3 (Crypto/WFE)
(defconstant +mb-c3-wfe-ready+    #x170)
(defconstant +mb-c0-go+           #x174)
(defconstant +mb-c3-go-seen+      #x178)
(defconstant +mb-c0-aes-done+     #x17C)
(defconstant +mb-c1-sha-done+     #x180)
(defconstant +mb-c2-crc-done+     #x184)
(defconstant +mb-c3-sha-done+     #x188)
;; Pillar 4 (NEON)
(defconstant +mb-c0-neon-done+    #x18C)
(defconstant +mb-c1-neon-done+    #x190)
(defconstant +mb-c2-neon-done+    #x194)
(defconstant +mb-c3-neon-done+    #x198)
(defconstant +mb-c3-fpsr-pre+     #x19C)
(defconstant +mb-c3-fpsr-post+    #x1A0)
;; Completion / errors
(defconstant +mb-svc-done-cnt+    #x1D0)
(defconstant +mb-done-flag+       #x1D4)
(defconstant +mb-unexp-cnt+       #x1D8)
(defconstant +mb-unexp-esr+       #x1DC)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

(defun r32-range (base n)
  (loop for i below n collect (r32 (+ base (* i 4)))))

(defun put-words (base words)
  (let ((off 0))
    (declare (type u64 base) (type u32 off))
    (dolist (w words)
      (w32 (+ base off) w)
      (setq off (+ off 4)))))

;; ARM7TDMI encoders
(defun arm-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defconstant +arm-b-self+ #xEAFFFFFE)

;; AArch64 scalar & system encoders
(defun a64-nop ()                 #xD503201F)
(defun a64-wfe ()                 #xD503205F)
(defun a64-sev ()                 #xD503209F)
(defun a64-sevl ()                #xD50320BF)
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-dmb-sy ()              #xD5033FBF)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-hvc (imm16)            (logior #xD4000002 (ash (logand imm16 #xFFFF) 5)))
(defun a64-smc (imm16)            (logior #xD4000003 (ash (logand imm16 #xFFFF) 5)))
(defun a64-brk (imm16)            (logior #xD4200000 (ash (logand imm16 #xFFFF) 5)))
(defun a64-dc-zva (rt)            (logior #xD50B7420 (logand rt 31)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)       (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbz-w (rt off-w)       (logior #x34000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-x-x (rd rm)        (logior #xAA0003E0 (ash rm 16) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-sub-x (rd rn rm)       (logior #xCB000000 (ash rm 16) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-and-x (rd rn rm)       (logior #x8A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-x (rd rn rm)       (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-eor-x (rd rn rm)       (logior #xCA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-lsr-x (rd rn sh)       (logior #xD340FC00 (ash (logand sh 63) 16) (ash rn 5) rd))
(defun a64-cmp-x (rn rm)          (logior #xEB00001F (ash rm 16) (ash rn 5)))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-ldrw (rt rn off)       (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)       (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)        (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)     (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))

;; AArch64 FP/SIMD, Crypto, PMULL, CRC32 & NEON encoders
(defun a64-ldr-q (rt rn off)      (logior #x3DC00000 (ash (logand (ash off -4) #xFFF) 10) (ash rn 5) rt))
(defun a64-str-q (rt rn off)      (logior #x3D800000 (ash (logand (ash off -4) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldr-s (rt rn off)      (logior #xBD400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-str-s (rt rn off)      (logior #xBD000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-orr-v16b (rd rn rm)    (logior #x4EA01C00 (ash rm 16) (ash rn 5) rd))
(defun a64-mov-v16b (rd rn)       (a64-orr-v16b rd rn rn))
(defun a64-eor-v16b (rd rn rm)    (logior #x6E201C00 (ash rm 16) (ash rn 5) rd))
(defun a64-add-v4s (rd rn rm)     (logior #x4EA08400 (ash rm 16) (ash rn 5) rd))
(defun a64-dup-v4s (rd rn)        (logior #x4E040C00 (ash rn 5) rd))

(defun a64-aese (rd rn)           (logior #x4E284800 (ash rn 5) rd))
(defun a64-aesd (rd rn)           (logior #x4E285800 (ash rn 5) rd))
(defun a64-aesmc (rd rn)          (logior #x4E286800 (ash rn 5) rd))
(defun a64-aesimc (rd rn)         (logior #x4E287800 (ash rn 5) rd))
(defun a64-sha256h (rd rn rm)     (logior #x5E004000 (ash rm 16) (ash rn 5) rd))
(defun a64-sha256h2 (rd rn rm)    (logior #x5E005000 (ash rm 16) (ash rn 5) rd))
(defun a64-sha256su0 (rd rn)      (logior #x5E282800 (ash rn 5) rd))
(defun a64-sha256su1 (rd rn rm)   (logior #x5E006000 (ash rm 16) (ash rn 5) rd))
(defun a64-sha1c (rd rn rm)       (logior #x5E000000 (ash rm 16) (ash rn 5) rd))
(defun a64-sha1p (rd rn rm)       (logior #x5E001000 (ash rm 16) (ash rn 5) rd))
(defun a64-sha1m (rd rn rm)       (logior #x5E002000 (ash rm 16) (ash rn 5) rd))
(defun a64-sha1h (rd rn)          (logior #x5E280800 (ash rn 5) rd))
(defun a64-sha1su0 (rd rn rm)     (logior #x5E003000 (ash rm 16) (ash rn 5) rd))
(defun a64-sha1su1 (rd rn)        (logior #x5E281800 (ash rn 5) rd))
(defun a64-pmull (rd rn rm)       (logior #x0EE0E000 (ash rm 16) (ash rn 5) rd))
(defun a64-pmull2 (rd rn rm)      (logior #x4EE0E000 (ash rm 16) (ash rn 5) rd))
(defun a64-crc32 (rd rn rm sz)    (logior #x1AC04000 (ash rm 16) (ash (logand sz 3) 10) (ash rn 5) rd))
(defun a64-crc32x (rd rn rm)      (logior #x9AC04C00 (ash rm 16) (ash rn 5) rd))
(defun a64-crc32c (rd rn rm sz)   (logior #x1AC05000 (ash rm 16) (ash (logand sz 3) 10) (ash rn 5) rd))
(defun a64-crc32cx (rd rn rm)     (logior #x9AC05C00 (ash rm 16) (ash rn 5) rd))

(defun a64-ld4-16b (rt rn)        (logior #x4C400000 (ash rn 5) rt))
(defun a64-st4-16b (rt rn)        (logior #x4C000000 (ash rn 5) rt))
(defun a64-tbl-16b (rd rn rm len) (logior #x4E000000 (ash rm 16) (ash (logand len 3) 13) (ash rn 5) rd))
(defun a64-tbx-16b (rd rn rm len) (logior #x4E001000 (ash rm 16) (ash (logand len 3) 13) (ash rn 5) rd))
(defun a64-zip1-4s (rd rn rm)     (logior #x4E803800 (ash rm 16) (ash rn 5) rd))
(defun a64-addp-4s (rd rn rm)     (logior #x4EA0BC00 (ash rm 16) (ash rn 5) rd))
(defun a64-addv-4s (rd rn)        (logior #x4EB1B800 (ash rn 5) rd))
(defun a64-sqadd-4s (rd rn rm)    (logior #x4EA00C00 (ash rm 16) (ash rn 5) rd))
(defun a64-fmla-4s (rd rn rm)     (logior #x4E20CC00 (ash rm 16) (ash rn 5) rd))

;; Emitters
(defvar *emit-pc* 0)
(declaim (type u64 *emit-pc*))
(defvar *el0-hwbp-addr* 0)
(declaim (type u64 *el0-hwbp-addr*))

(defun emit-at (addr)
  (declare (type u64 addr))
  (setq *emit-pc* addr))

(defun patch32 (addr insn)
  (declare (type u64 addr) (type u32 insn))
  (w32 addr insn))

(defun emit (insn)
  (declare (type u32 insn))
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (declare (type u32 rd val))
  (let ((lo (logand val #xFFFF))
        (hi (logand (ash val -16) #xFFFF)))
    (emit (a64-movz rd lo 0))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-imm64 (rd val)
  (declare (type u32 rd) (type u64 val))
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((h1 (logand (ash val -16) #xFFFF))
        (h2 (logand (ash val -32) #xFFFF))
        (h3 (logand (ash val -48) #xFFFF)))
    (when (/= h1 0) (emit (a64-movk rd h1 1)))
    (when (/= h2 0) (emit (a64-movk rd h2 2)))
    (when (/= h3 0) (emit (a64-movk rd h3 3)))))

(defun emit-wait-eq (base-reg off val)
  (declare (type u32 base-reg off val))
  (let ((lbl *emit-pc*))
    (emit (a64-ldrw 9 base-reg off))
    (emit (a64-cmp-w-imm 9 val))
    (emit (a64-b-ne (ash (- lbl *emit-pc*) -2)))))

(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (declare (type u32 addr-reg val-reg status-reg))
  (let ((lbl *emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- lbl *emit-pc*) -2)))))

(defun emit-bpmp-store-lit (addr-idx val-idx)
  (declare (type u32 addr-idx val-idx))
  (emit (arm-ldr 1 0 (* 4 addr-idx)))
  (emit (arm-ldr 2 0 (* 4 val-idx)))
  (emit (arm-str 2 1 0)))

(defun put-bpmp-lits (vals)
  (let ((i 0))
    (declare (type u32 i))
    (dolist (v vals)
      (w32 (+ +iram-lit+ (* 4 i)) v)
      (setq i (+ i 1)))))

(defun emit-vec-branch (base off target)
  (let ((pc (+ base off)))
    (w32 pc (a64-b (ash (- target pc) -2)))))

(defun emit-unexp-handler (addr esr-op1)
  (emit-at addr)
  (emit-imm32 24 (+ +shared+ +mb-unexp-cnt+))
  (emit-atomic-inc 24 25 26)
  (emit (a64-mrs 3 esr-op1 5 2 0 25))
  (emit-imm32 24 +shared+)
  (emit (a64-strw 25 24 +mb-unexp-esr+))
  (emit (a64-b 0)))

;; Stage 0: Populate crypto + NEON input tables in DRAM
(defun init-inputs ()
  ;; AES-128 FIPS-197 Appendix B plaintext & 11 round keys
  (put-words (+ +data-base+ +in-aes-pt+)
             '(#xA8F64332 #x8D305A88 #xA2983131 #x340737E0))
  (put-words (+ +data-base+ +in-aes-rk+)
             '(#x16157E2B #xA6D2AE28 #x8815F7AB #x3C4FCF09
               #x17FEFAA0 #xB12C5488 #x3939A323 #x05766C2A
               #xF295C2F2 #x43B9967A #x7A803559 #x7FF65973
               #x7D47803D #x3EFE1647 #x447E231E #x3B887A6D
               #x41A544EF #x7F5B52A8 #x3B2571B6 #x00AD0BDB
               #xF8C6D1D4 #x879D837C #xBCB8F2CA #xBC15F911
               #x7AA3886D #xFD3E0B11 #x4186F9DB #xFD9300CA
               #x0EF7544E #xF3C95F5F #xB24FA684 #x4FDCA64E
               #x2173D2EA #xD2BA8DB5 #x60F52B31 #x2F298D7F
               #xF36677AC #x21DCFA19 #x4129D128 #x6E005C57
               #xA8F914D0 #x8925EEC9 #xC80C3FE1 #xA60C63B6))
  ;; SHA-256 initial state & "abc" block & K[0..63]
  (put-words (+ +data-base+ +in-sha256-h+)
             '(#x6A09E667 #xBB67AE85 #x3C6EF372 #xA54FF53A
               #x510E527F #x9B05688C #x1F83D9AB #x5BE0CD19))
  (let ((abc-block '(#x61626380 #x00000000 #x00000000 #x00000000
                     #x00000000 #x00000000 #x00000000 #x00000000
                     #x00000000 #x00000000 #x00000000 #x00000000
                     #x00000000 #x00000000 #x00000000 #x00000018)))
    (put-words (+ +data-base+ +in-sha256-msg+) abc-block)
    (put-words (+ +data-base+ +in-sha1-msg+) abc-block))
  (put-words (+ +data-base+ +in-sha256-k+)
             '(#x428A2F98 #x71374491 #xB5C0FBCF #xE9B5DBA5
               #x3956C25B #x59F111F1 #x923F82A4 #xAB1C5ED5
               #xD807AA98 #x12835B01 #x243185BE #x550C7DC3
               #x72BE5D74 #x80DEB1FE #x9BDC06A7 #xC19BF174
               #xE49B69C1 #xEFBE4786 #x0FC19DC6 #x240CA1CC
               #x2DE92C6F #x4A7484AA #x5CB0A9DC #x76F988DA
               #x983E5152 #xA831C66D #xB00327C8 #xBF597FC7
               #xC6E00BF3 #xD5A79147 #x06CA6351 #x14292967
               #x27B70A85 #x2E1B2138 #x4D2C6DFC #x53380D13
               #x650A7354 #x766A0ABB #x81C2C92E #x92722C85
               #xA2BFE8A1 #xA81A664B #xC24B8B70 #xC76C51A3
               #xD192E819 #xD6990624 #xF40E3585 #x106AA070
               #x19A4C116 #x1E376C08 #x2748774C #x34B0BCB5
               #x391C0CB3 #x4ED8AA4A #x5B9CCA4F #x682E6FF3
               #x748F82EE #x78A5636F #x84C87814 #x8CC70208
               #x90BEFFFA #xA4506CEB #xBEF9A3F7 #xC67178F2))
  ;; PMULL operands & SHA-1 initial state/K
  (put-words (+ +data-base+ +in-pmull-a+)
             '(#x89ABCDEF #x01234567 #xEF8A2C3B #x66E94BD4))
  (put-words (+ +data-base+ +in-pmull-b+)
             '(#x76543210 #xFEDCBA98 #xCA342B2E #x884CFA59))
  (put-words (+ +data-base+ +in-sha1-h+)
             '(#x67452301 #xEFCDAB89 #x98BADCFE #x10325476 #xC3D2E1F0))
  (put-words (+ +data-base+ +in-sha1-k+)
             '(#x5A827999 #x6ED9EBA1 #x8F1BBCDC #xCA62C1D6))
  ;; NEON inputs (LD4/ST4 RGBA, TBL/TBX, ZIP1/ADDP/ADDV, SQADD, FMLA)
  (put-words (+ +data-base+ +in-rgba+)
             '(#xC0804010 #xC1814111 #xC2824212 #xC3834313
               #xC4844414 #xC5854515 #xC6864616 #xC7874717
               #xC8884818 #xC9894919 #xCA8A4A1A #xCB8B4B1B
               #xCC8C4C1C #xCD8D4D1D #xCE8E4E1E #xCF8F4F1F))
  (put-words (+ +data-base+ +in-tbl0+)
             '(#xA3A2A1A0 #xA7A6A5A4 #xABAAA9A8 #xAFAEADAC))
  (put-words (+ +data-base+ +in-tbl1+)
             '(#xB3B2B1B0 #xB7B6B5B4 #xBBBAB9B8 #xBFBEBDBC))
  (put-words (+ +data-base+ +in-idx1+)
             '(#x0710000F #x0E0103FF #x080C0511 #x060A1302))
  (put-words (+ +data-base+ +in-idx2+)
             '(#x0F101F00 #xC80B1420 #x051E1101 #x09210C19))
  (put-words (+ +data-base+ +in-tbx-seed+)
             '(#x53525150 #x57565554 #x5B5A5958 #x5F5E5D5C))
  (put-words (+ +data-base+ +in-perm-a+)
             '(#x0000000A #x00000014 #x0000001E #x00000028))
  (put-words (+ +data-base+ +in-perm-b+)
             '(#x00000064 #x000000C8 #x0000012C #x00000190))
  (put-words (+ +data-base+ +in-sqadd-a+)
             '(#x7FFFFFFF #x80000000 #x7FFFFFFF #xFFFFFFF6))
  (put-words (+ +data-base+ +in-sqadd-b+)
             '(#x00000001 #xFFFFFFFF #x00000000 #x00000003))
  (put-words (+ +data-base+ +in-fp-c+)
             '(#x3F800000 #x40000000 #xC0400000 #x3F000000))
  (put-words (+ +data-base+ +in-fp-x+)
             '(#x40000000 #x40400000 #x40800000 #x3FC00000))
  (put-words (+ +data-base+ +in-fp-y+)
             '(#x40A00000 #xBF800000 #x40000000 #x40000000)))

;; Stage 1: BPMP ARM7TDMI live code (Slice 238's exact sequence)
(defun emit-bpmp-program ()
  (put-bpmp-lits (list (+ +pmc+ #x050)                  ; 0: PMC_SCRATCH0
                       +boot-seed+                      ; 1: boot seed
                       (+ +flow+ #x40)                  ; 2: FLOW_CTLR_RAM_REPAIR
                       1                                ; 3: 1
                       +pmc-toggle+                     ; 4: PMC_PWRGATE_TOGGLE (+pmc+ #x030)
                       #x100                            ; 5: CRAIL (0)
                       #x10F                            ; 6: C0NC (15)
                       #x10E                            ; 7: CE0 (14)
                       (+ +sb+ #x30)                    ; 8: SB_AA64_RESET_LOW
                       (logior +tzram+ 1)               ; 9: TZRAM | 1
                       (+ +sb+ #x34)                    ; 10: SB_AA64_RESET_HIGH
                       0                                ; 11: 0
                       (+ +car+ #x454)                  ; 12: RST_CPUG_CMPLX_CLR
                       (logior 1 (ash 1 16) (ash 1 29)) ; 13: release Core 0
                       (+ +flow+ #x04)                  ; 14: FLOW_CTLR_HALT_COP_EVENTS
                       #x40000000))                     ; 15: HALT mode 2
  (emit-at +iram-code+)
  (emit #xE3A00101)                                     ; MOV R0, #0x40000000
  (emit #xE3800801)                                     ; ORR R0, R0, #0x00010000
  (emit #xE3800C08)                                     ; ORR R0, R0, #0x00000800
  (emit-bpmp-store-lit 0 1)
  (emit-bpmp-store-lit 2 3)
  (emit-bpmp-store-lit 4 5)
  (emit-bpmp-store-lit 4 6)
  (emit-bpmp-store-lit 4 7)
  (emit-bpmp-store-lit 8 9)
  (emit-bpmp-store-lit 10 11)
  (emit-bpmp-store-lit 12 13)
  (emit-bpmp-store-lit 14 15)
  (emit +arm-b-self+))

;; Stage 2a: 4-Core CCPLEX Secure EL3 Monitor (+tzram+) & VBAR_EL3 (+vbar-el3+)
(defun emit-ccplex-el3 ()
  (emit-at +tzram+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp3-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el3-cur+))                   ; CurrentEL = 12
  (emit-imm32 9 +vbar-el3+)
  (emit (a64-msr 3 6 12 0 0 9))                         ; VBAR_EL3
  (emit-imm32 9 0)
  (emit (a64-msr 3 6 1 1 2 9))                          ; CPTR_EL3 = 0 (FP/SIMD/Crypto enabled)
  (emit (a64-msr 3 6 1 3 1 9))                          ; MDCR_EL3 = 0
  (emit-imm32 9 19200000)
  (emit (a64-msr 3 3 14 0 0 9))                         ; CNTFRQ_EL0
  (emit-imm32 9 3)
  (emit (a64-msr 3 4 14 1 0 9))                         ; CNTHCTL_EL2 = 3
  ;; Initialize per-core secure context struct and TPIDR_EL3
  (emit-imm32 22 +sec-ctx-base+)
  (emit (a64-add-x-lsl 22 22 19 8))
  (emit (a64-strw 19 22 +ctx-core-id+))
  (emit-imm32 9 0)
  (emit (a64-strw 9 22 +ctx-smc-cnt+))
  (emit (a64-strw 9 22 +ctx-last-imm+))
  (emit-imm32 9 +sec-tok-base+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-strw 9 22 +ctx-token+))
  (emit (a64-msr 3 6 13 0 2 22))                        ; TPIDR_EL3
  (emit-imm32 9 +scr-el3-init+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3 = RW | HCE | FIQ | NS
  ;; Core 0 configures GICv2 (PPI 29 CNTPS = Group 0 FIQ) and wakes Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    (emit-imm32 8 +gicd+)
    (emit-imm32 9 #xDFFFFFFF)
    (emit (a64-strw 9 8 #x080))                         ; GICD_IGROUPR0 (bit 29 = Group 0)
    (emit-imm32 9 3)
    (emit (a64-strw 9 8 #x000))                         ; GICD_CTLR
    (emit-imm32 9 (ash 1 29))
    (emit (a64-strw 9 8 #x100))                         ; GICD_ISENABLER0 (PPI 29)
    (emit-imm32 8 +gicc+)
    (emit-imm32 9 #xFF)
    (emit (a64-strw 9 8 #x004))                         ; GICC_PMR
    (emit-imm32 9 #x0B)
    (emit (a64-strw 9 8 #x000))                         ; GICC_CTLR (FIQEn|Grp1|Grp0)
    (emit-imm32 11 +sysctr+)
    (emit-imm32 9 1)
    (emit (a64-strw 9 11 0))
    (emit-imm32 11 +pmc-toggle+)
    (emit-imm32 9 #x109) (emit (a64-strw 9 11 0))       ; CE1
    (emit-imm32 9 #x10A) (emit (a64-strw 9 11 0))       ; CE2
    (emit-imm32 9 #x10B) (emit (a64-strw 9 11 0))       ; CE3
    (emit-imm32 11 (+ +sb+ #x30))
    (emit-imm32 9 +tzram+) (emit (a64-strw 9 11 0))
    (emit-imm32 9 0)       (emit (a64-strw 9 11 4))
    (emit-imm32 11 (+ +car+ #x454))
    (emit-imm32 9 +rel-sec-mask+) (emit (a64-strw 9 11 0))
    (emit (a64-dsb-ish))
    (let ((lbl *emit-pc*))
      (patch32 b-sec (a64-b-ne (ash (- lbl b-sec) -2)))))
  (emit-imm32 9 #x3C9)
  (emit (a64-msr 3 6 4 0 0 9))                          ; SPSR_EL3 = EL2h
  (emit-imm32 9 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 9))                          ; ELR_EL3 = +el2-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL3 vectors
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x480 #x580))
    (emit-vec-branch +vbar-el3+ off +el3-unexp+))
  (emit-vec-branch +vbar-el3+ #x400 +el3-sync+)
  (emit-vec-branch +vbar-el3+ #x500 +el3-fiq+)
  (emit-unexp-handler +el3-unexp+ 6)

  ;; EL3 Lower-EL Sync handler (SMC dispatch; preserves X4..X23)
  (emit-at +el3-sync+)
  (emit (a64-mrs 3 6 13 0 2 24))                        ; X24 = TPIDR_EL3
  (emit (a64-mrs 3 6 5 2 0 25))                         ; X25 = ESR_EL3
  (emit-imm32 26 #xFFFF)
  (emit (a64-and-x 26 25 26))                           ; X26 = imm16
  (emit (a64-ldrw 27 24 +ctx-smc-cnt+))
  (emit (a64-add-w-imm 27 27 1))
  (emit (a64-strw 27 24 +ctx-smc-cnt+))
  (emit (a64-strw 26 24 +ctx-last-imm+))
  (emit-imm32 28 +shared+)

  ;; SMC #0x101 (get-config from EL2)
  (emit (a64-cmp-w-imm 26 +smc-imm-cfg+))
  (let ((b-next *emit-pc*))
    (emit 0)
    (emit-imm32 0 0)
    (emit (a64-ldrw 1 24 +ctx-token+))
    (emit-imm32 2 +smc-cfg-magic+)
    (emit (a64-ldrw 3 24 +ctx-core-id+))
    (emit (a64-eret))
    (let ((lbl *emit-pc*)) (patch32 b-next (a64-b-ne (ash (- lbl b-next) -2)))))

  ;; SMC #0x102 (atomic secure counter inc from EL1h)
  (emit (a64-cmp-w-imm 26 +smc-imm-inc+))
  (let ((b-next *emit-pc*))
    (emit 0)
    (emit (a64-strw 25 28 +mb-esr-smc102+))
    (emit-imm32 27 +sec-counter+)
    (emit-atomic-inc 27 3 29)
    (emit (a64-strw 3 28 +mb-sec-cnt-mirror+))
    (emit-imm32 0 0)
    (emit (a64-ldrw 1 24 +ctx-token+))
    (emit-imm32 2 +smc-cfg-magic+)
    (emit (a64-eret))
    (let ((lbl *emit-pc*)) (patch32 b-next (a64-b-ne (ash (- lbl b-next) -2)))))

  ;; SMC #0x103 (derived token from EL1h)
  (emit (a64-cmp-w-imm 26 +smc-imm-rnd+))
  (let ((b-next *emit-pc*))
    (emit 0)
    (emit-imm32 0 0)
    (emit (a64-ldrw 27 24 +ctx-token+))
    (emit-imm32 2 +smc-rnd-magic+)
    (emit (a64-eor-x 1 27 2))
    (emit (a64-ldrw 3 24 +ctx-core-id+))
    (emit (a64-eret))
    (let ((lbl *emit-pc*)) (patch32 b-next (a64-b-ne (ash (- lbl b-next) -2)))))

  ;; SMC #0x106 (arm CNTPS secure timer PPI 29)
  (emit (a64-cmp-w-imm 26 +smc-imm-arm+))
  (let ((b-next *emit-pc*))
    (emit 0)
    (emit-imm32 27 10)
    (emit (a64-msr 3 7 14 2 0 27))                      ; CNTPS_TVAL_EL1 = 10
    (emit-imm32 27 1)
    (emit (a64-msr 3 7 14 2 1 27))                      ; CNTPS_CTL_EL1 = ENABLE
    (emit-imm32 0 0)
    (emit (a64-eret))
    (let ((lbl *emit-pc*)) (patch32 b-next (a64-b-ne (ash (- lbl b-next) -2)))))

  ;; SMC #0x104 (set SCR_EL3.SMD = 1)
  (emit (a64-cmp-w-imm 26 +smc-imm-smd+))
  (let ((b-next *emit-pc*))
    (emit 0)
    (emit (a64-mrs 3 6 1 1 0 27))
    (emit-imm32 29 +scr-smd-bit+)
    (emit (a64-orr-x 27 27 29))
    (emit (a64-msr 3 6 1 1 0 27))
    (emit (a64-isb))
    (emit-imm32 0 0)
    (emit (a64-eret))
    (let ((lbl *emit-pc*)) (patch32 b-next (a64-b-ne (ash (- lbl b-next) -2)))))

  ;; Unknown SMC -> unexpected fault
  (emit-imm32 24 (+ +shared+ +mb-unexp-cnt+))
  (emit-atomic-inc 24 27 29)
  (emit (a64-strw 25 28 +mb-unexp-esr+))
  (emit (a64-eret))

  ;; EL3 FIQ handler: ALWAYS read GICC_IAR before clearing level-sensitive CNTPS
  (emit-at +el3-fiq+)
  (emit-imm32 25 +gicc+)
  (emit (a64-ldrw 26 25 #x00C))                         ; GICC_IAR
  (emit-imm32 24 0)
  (emit (a64-msr 3 7 14 2 1 24))                        ; CNTPS_CTL_EL1 = 0
  (emit (a64-strw 26 25 #x010))                         ; GICC_EOIR
  (emit-imm32 24 (+ +shared+ +mb-el3-fiq-cnt+))
  (emit-atomic-inc 24 27 28)
  (emit-imm32 24 +shared+)
  (emit (a64-strw 26 24 +mb-el3-fiq-iar+))
  (emit (a64-mrs 3 6 13 0 2 27))                        ; TPIDR_EL3
  (emit (a64-strw 27 24 +mb-el3-fiq-tpidr+))
  (emit (a64-eret)))

;; Stage 2b: 4-Core NS EL2 (+el2-entry+ & +vbar-el2+)
(defun emit-ccplex-el2 ()
  (emit-at +el2-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp2-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el2-cur+))                   ; CurrentEL = 8
  (emit-imm32 9 +vbar-el2+)
  (emit (a64-msr 3 4 12 0 0 9))                         ; VBAR_EL2
  (emit-imm32 9 #x80000000)
  (emit (a64-msr 3 4 1 1 0 9))                          ; HCR_EL2.RW = 1
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 1 1 1 9))                          ; MDCR_EL2 = 0 (debug to EL1)
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2 = 0 (FP/SIMD/Crypto)
  ;; Per-core TPIDR_EL2
  (emit-imm32 9 +tpidr-el2-base+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-msr 3 4 13 0 2 9))
  (emit (a64-mrs 3 4 13 0 2 10))
  (emit (a64-strw 10 21 +mb-tpidr-el2+))
  ;; EL2 SMC #0x101 (get-config)
  (emit-imm32 0 +smc-fn-cfg+)
  (emit (a64-mov-x-x 1 19))
  (emit (a64-smc +smc-imm-cfg+))
  (emit (a64-strw 1 21 +mb-el2-r1+))
  ;; Drop to EL1h
  (emit-imm32 9 #x3C5)
  (emit (a64-msr 3 4 4 0 0 9))                          ; SPSR_EL2 = EL1h
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))                          ; ELR_EL2 = +el1-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL2 vectors
  (dolist (off '(#x000 #x080 #x100 #x180 #x280 #x300 #x380 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el2+ off +el2-unexp+))
  (emit-vec-branch +vbar-el2+ #x200 +el2-sync-el2h+)
  (emit-vec-branch +vbar-el2+ #x400 +el2-sync-el1h+)
  (emit-unexp-handler +el2-unexp+ 4)

  ;; EL2h Sync handler: catches SMC #0x105 UNDEF when SCR_EL3.SMD=1
  (emit-at +el2-sync-el2h+)
  (emit (a64-mrs 3 4 5 2 0 25))                         ; ESR_EL2
  (emit-imm32 24 +shared+)
  (emit (a64-strw 25 24 +mb-el2-smd-esr+))
  (emit-imm32 24 (+ +shared+ +mb-el2-smd-cnt+))
  (emit-atomic-inc 24 26 27)
  (emit (a64-mrs 3 4 4 0 1 25))                         ; ELR_EL2
  (emit (a64-add-x-imm 25 25 4))
  (emit (a64-msr 3 4 4 0 1 25))
  (emit (a64-eret))

  ;; EL1h -> EL2 Sync handler: catches HVC #0x240, tests blocked SMC at EL2
  (emit-at +el2-sync-el1h+)
  (emit (a64-mrs 3 4 5 2 0 25))                         ; ESR_EL2
  (emit-imm32 24 +shared+)
  (emit (a64-strw 25 24 +mb-hvc240-esr+))
  (emit-imm32 24 (+ +shared+ +mb-hvc240-cnt+))
  (emit-atomic-inc 24 26 27)
  (emit (a64-mrs 3 4 4 0 1 22))
  (emit (a64-mrs 3 4 4 0 0 23))
  (emit (a64-smc +smc-imm-blk+))                        ; traps to +el2-sync-el2h+
  (emit (a64-msr 3 4 4 0 1 22))
  (emit (a64-msr 3 4 4 0 0 23))
  (emit (a64-eret)))

;; Pillar 3 & 4 per-core EL0 workloads
(defun emit-core0-work ()
  (emit-imm32 22 +data-base+)
  (emit-imm32 23 +out-base+)
  ;; Pillar 3: AES-128 FIPS-197 encrypt + decrypt round-trip
  (emit (a64-ldr-q 0 22 +in-aes-pt+))
  (dotimes (r 11)
    (emit (a64-ldr-q (+ 1 r) 22 (+ +in-aes-rk+ (* r 16)))))
  (dotimes (r 9)
    (emit (a64-aese 0 (+ 1 r)))
    (emit (a64-aesmc 0 0)))
  (emit (a64-aese 0 10))
  (emit (a64-eor-v16b 0 0 11))
  (emit (a64-str-q 0 23 +out-aes-ct+))
  (emit (a64-aesd 0 11))
  (emit (a64-aesimc 0 0))
  (loop for r from 9 downto 2 do
    (emit (a64-aesimc 12 (+ 1 r)))
    (emit (a64-aesd 0 12))
    (emit (a64-aesimc 0 0)))
  (emit (a64-aesimc 12 2))
  (emit (a64-aesd 0 12))
  (emit (a64-eor-v16b 0 0 1))
  (emit (a64-str-q 0 23 +out-aes-pt+))
  (emit-imm32 9 1)
  (emit (a64-strw 9 20 +mb-c0-aes-done+))
  ;; Signal Core 3 via DMB SY + SEV
  (let ((wait-lbl *emit-pc*))
    (emit (a64-ldrw 9 20 +mb-c3-wfe-ready+))
    (emit (a64-cbz-w 9 (ash (- wait-lbl *emit-pc*) -2))))
  (emit-imm32 9 +sev-magic+)
  (emit (a64-strw 9 20 +mb-c0-go+))
  (emit (a64-dmb-sy))
  (emit (a64-sev))
  ;; Pillar 4: LD4/ST4.16B RGBA de-interleave & re-interleave
  (emit (a64-add-x-imm 24 22 +in-rgba+))
  (emit (a64-add-x-imm 25 23 +out-st4+))
  (emit (a64-ld4-16b 4 24))
  (emit (a64-str-q 4 23 +out-rgba-r+))
  (emit (a64-str-q 5 23 +out-rgba-g+))
  (emit (a64-str-q 6 23 +out-rgba-b+))
  (emit (a64-str-q 7 23 +out-rgba-a+))
  (emit (a64-st4-16b 4 25))
  (emit-imm32 9 1)
  (emit (a64-strw 9 20 +mb-c0-neon-done+)))

(defun emit-core1-work ()
  (emit-imm32 22 +data-base+)
  (emit-imm32 23 +out-base+)
  ;; Pillar 3: SHA-256('abc') compression
  (emit (a64-ldr-q 0 22 +in-sha256-h+))
  (emit (a64-ldr-q 1 22 (+ +in-sha256-h+ 16)))
  (emit (a64-mov-v16b 2 0))
  (emit (a64-mov-v16b 3 1))
  (dotimes (i 4)
    (emit (a64-ldr-q (+ 4 i) 22 (+ +in-sha256-msg+ (* i 16)))))
  (dotimes (r 16)
    (let* ((w0 (+ 4 (mod r 4)))
           (w1 (+ 4 (mod (+ r 1) 4)))
           (w2 (+ 4 (mod (+ r 2) 4)))
           (w3 (+ 4 (mod (+ r 3) 4))))
      (emit (a64-ldr-q 8 22 (+ +in-sha256-k+ (* r 16))))
      (emit (a64-add-v4s 8 8 w0))
      (emit (a64-mov-v16b 9 2))
      (emit (a64-sha256h 2 3 8))
      (emit (a64-sha256h2 3 9 8))
      (when (< r 12)
        (emit (a64-sha256su0 w0 w1))
        (emit (a64-sha256su1 w0 w2 w3)))))
  (emit (a64-add-v4s 0 0 2))
  (emit (a64-add-v4s 1 1 3))
  (emit (a64-str-q 0 23 +out-sha256+))
  (emit (a64-str-q 1 23 (+ +out-sha256+ 16)))
  (emit-imm32 9 1)
  (emit (a64-strw 9 20 +mb-c1-sha-done+))
  ;; Pillar 4: TBL (1-reg & 2-reg) + TBX (OOR lanes preserved)
  (emit (a64-ldr-q 2 22 +in-tbl0+))
  (emit (a64-ldr-q 3 22 +in-tbl1+))
  (emit (a64-ldr-q 4 22 +in-idx1+))
  (emit (a64-ldr-q 5 22 +in-idx2+))
  (emit (a64-ldr-q 8 22 +in-tbx-seed+))
  (emit (a64-tbl-16b 6 2 4 0))
  (emit (a64-tbl-16b 7 2 5 1))
  (emit (a64-tbx-16b 8 2 4 0))
  (emit (a64-str-q 6 23 +out-tbl1+))
  (emit (a64-str-q 7 23 +out-tbl2+))
  (emit (a64-str-q 8 23 +out-tbx1+))
  (emit-imm32 9 1)
  (emit (a64-strw 9 20 +mb-c1-neon-done+)))

(defun emit-core2-work ()
  (emit-imm32 22 +data-base+)
  (emit-imm32 23 +out-base+)
  ;; Pillar 3: PMULL/PMULL2 + CRC32/CRC32C b/h/w/x
  (emit (a64-ldr-q 0 22 +in-pmull-a+))
  (emit (a64-ldr-q 1 22 +in-pmull-b+))
  (emit (a64-pmull 2 0 1))
  (emit (a64-pmull2 3 0 1))
  (emit (a64-str-q 2 23 +out-pmull-lo+))
  (emit (a64-str-q 3 23 +out-pmull-hi+))
  (emit-imm32 10 #xFFFFFFFF)
  (emit-imm32 11 #xA5)
  (emit (a64-crc32 10 10 11 0))
  (emit (a64-strw 10 23 +out-crc32+))
  (emit-imm32 11 #xBEEF)
  (emit (a64-crc32 10 10 11 1))
  (emit (a64-strw 10 23 (+ +out-crc32+ 4)))
  (emit-imm32 11 #xDEADBEEF)
  (emit (a64-crc32 10 10 11 2))
  (emit (a64-strw 10 23 (+ +out-crc32+ 8)))
  (emit-imm64 11 #x0123456789ABCDEF)
  (emit (a64-crc32x 10 10 11))
  (emit (a64-strw 10 23 (+ +out-crc32+ 12)))
  (emit-imm32 10 #xFFFFFFFF)
  (emit-imm32 11 #xA5)
  (emit (a64-crc32c 10 10 11 0))
  (emit (a64-strw 10 23 +out-crc32c+))
  (emit-imm32 11 #xBEEF)
  (emit (a64-crc32c 10 10 11 1))
  (emit (a64-strw 10 23 (+ +out-crc32c+ 4)))
  (emit-imm32 11 #xDEADBEEF)
  (emit (a64-crc32c 10 10 11 2))
  (emit (a64-strw 10 23 (+ +out-crc32c+ 8)))
  (emit-imm64 11 #x0123456789ABCDEF)
  (emit (a64-crc32cx 10 10 11))
  (emit (a64-strw 10 23 (+ +out-crc32c+ 12)))
  (emit-imm32 9 1)
  (emit (a64-strw 9 20 +mb-c2-crc-done+))
  ;; Pillar 4: ZIP1/ADDP/ADDV (4S)
  (emit (a64-ldr-q 0 22 +in-perm-a+))
  (emit (a64-ldr-q 1 22 +in-perm-b+))
  (emit (a64-zip1-4s 4 0 1))
  (emit (a64-addp-4s 5 0 1))
  (emit (a64-addv-4s 6 0))
  (emit (a64-str-q 4 23 +out-zip1+))
  (emit (a64-str-q 5 23 +out-addp+))
  (emit (a64-str-s 6 23 +out-addv+))
  (emit-imm32 9 1)
  (emit (a64-strw 9 20 +mb-c2-neon-done+)))

(defun emit-core3-work ()
  ;; Pillar 3: SEVL/WFE wait for Core 0 SEV, then SHA-1('abc')
  (emit-imm32 9 1)
  (emit (a64-strw 9 20 +mb-c3-wfe-ready+))
  (emit (a64-dmb-sy))
  (emit (a64-sevl))
  (emit (a64-wfe))
  (let ((loop-lbl *emit-pc*))
    (emit (a64-ldrw 9 20 +mb-c0-go+))
    (let ((b-got *emit-pc*))
      (emit 0)
      (emit (a64-wfe))
      (emit (a64-b (ash (- loop-lbl *emit-pc*) -2)))
      (let ((got-lbl *emit-pc*))
        (patch32 b-got (a64-cbnz-w 9 (ash (- got-lbl b-got) -2))))))
  (emit (a64-strw 9 20 +mb-c3-go-seen+))
  (emit-imm32 22 +data-base+)
  (emit-imm32 23 +out-base+)
  (emit (a64-ldr-q 0 22 +in-sha1-h+))
  (emit (a64-ldr-s 1 22 (+ +in-sha1-h+ 16)))
  (emit (a64-mov-v16b 2 0))
  (emit (a64-mov-v16b 3 1))
  (dotimes (i 4)
    (emit (a64-ldr-q (+ 4 i) 22 (+ +in-sha1-msg+ (* i 16)))))
  (dotimes (g 4)
    (emit (a64-ldrw 9 22 (+ +in-sha1-k+ (* g 4))))
    (emit (a64-dup-v4s (+ 12 g) 9)))
  (dotimes (r 20)
    (let* ((w0 (+ 4 (mod r 4)))
           (w1 (+ 4 (mod (+ r 1) 4)))
           (w2 (+ 4 (mod (+ r 2) 4)))
           (w3 (+ 4 (mod (+ r 3) 4)))
           (kreg (+ 12 (floor r 5))))
      (emit (a64-add-v4s 8 w0 kreg))
      (emit (a64-mov-v16b 9 3))
      (emit (a64-sha1h 3 2))
      (cond ((< r 5)  (emit (a64-sha1c 2 9 8)))
            ((< r 10) (emit (a64-sha1p 2 9 8)))
            ((< r 15) (emit (a64-sha1m 2 9 8)))
            (t        (emit (a64-sha1p 2 9 8))))
      (when (< r 16)
        (emit (a64-sha1su0 w0 w1 w2))
        (emit (a64-sha1su1 w0 w3)))))
  (emit (a64-add-v4s 0 0 2))
  (emit (a64-add-v4s 1 1 3))
  (emit (a64-str-q 0 23 +out-sha1+))
  (emit (a64-str-s 1 23 (+ +out-sha1+ 16)))
  (emit-imm32 9 1)
  (emit (a64-strw 9 20 +mb-c3-sha-done+))
  ;; Pillar 4: SQADD + FPSR.QC sticky bit + FMLA (4S)
  (emit (a64-msr 3 3 4 4 1 31))                         ; MSR FPSR, XZR
  (emit (a64-mrs 3 3 4 4 1 9))
  (emit (a64-strw 9 20 +mb-c3-fpsr-pre+))
  (emit (a64-ldr-q 0 22 +in-sqadd-a+))
  (emit (a64-ldr-q 1 22 +in-sqadd-b+))
  (emit (a64-sqadd-4s 2 0 1))
  (emit (a64-str-q 2 23 +out-sqadd+))
  (emit (a64-mrs 3 3 4 4 1 9))
  (emit (a64-strw 9 20 +mb-c3-fpsr-post+))
  (emit (a64-ldr-q 12 22 +in-fp-c+))
  (emit (a64-ldr-q 13 22 +in-fp-x+))
  (emit (a64-ldr-q 14 22 +in-fp-y+))
  (emit (a64-mov-v16b 16 12))
  (emit (a64-fmla-4s 16 13 14))
  (emit (a64-str-q 16 23 +out-fmla+))
  (emit-imm32 9 1)
  (emit (a64-strw 9 20 +mb-c3-neon-done+)))

;; Stage 3: 4-Core EL0t (+el0-entry+, X19 holds core_id; NEVER reads MPIDR_EL1)
;; Emitted before EL1 so *el0-hwbp-addr* is captured for DBGBVR0_EL1.
(defun emit-ccplex-el0 ()
  (emit-at +el0-entry+)
  (emit-imm32 0 +sp0-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit-imm32 9 1)
  (emit (a64-strw 9 21 +mb-el0-seen+))

  ;; Pillar 2 (all 4 cores): TPIDRRO_EL0 read, TPIDR_EL0 RW, TPIDRRO write trap
  (emit (a64-mrs 3 3 13 0 3 9))
  (emit (a64-strw 9 21 +mb-tpidrro-el0+))
  (emit-imm32 9 +tpidr-el0-base+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-msr 3 3 13 0 2 9))
  (emit (a64-mrs 3 3 13 0 2 10))
  (emit (a64-strw 10 21 +mb-tpidr-el0+))
  (emit (a64-msr 3 3 13 0 3 9))                         ; illegal EL0 write -> EC=#x00

  ;; Pillar 2 (all 4 cores): DCZID_EL0 & DC ZVA on per-core 64-byte buffer
  (emit (a64-mrs 3 3 0 0 7 9))
  (emit (a64-strw 9 21 +mb-dczid+))
  (emit-imm32 9 +zva-buf+)
  (emit (a64-add-x-lsl 9 9 19 6))
  (emit (a64-dc-zva 9))
  (emit (a64-dsb-ish))

  ;; Pillar 2 (all 4 cores): PMCCNTR_EL0 delta across 8 NOPs
  (emit (a64-mrs 3 3 9 13 0 10))
  (dotimes (_ 8) (emit (a64-nop)))
  (emit (a64-mrs 3 3 9 13 0 11))
  (emit (a64-sub-x 11 11 10))
  (emit (a64-strw 11 21 +mb-pmccntr-delta+))

  ;; Pillar 2 (Core 0 only): HW BP, HW WP, BRK #0x240, SW single-step
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-skip-dbg *emit-pc*))
    (emit 0)
    (setq *el0-hwbp-addr* *emit-pc*)
    (emit (a64-nop))                                    ; HW breakpoint (EC=#x30)
    (emit-imm32 9 +wp-buf+)
    (emit-imm32 10 +wp-val+)
    (emit (a64-strw 10 9 0))                            ; HW watchpoint (EC=#x34)
    (emit (a64-brk +brk-el0-imm+))                      ; BRK #0x240 (EC=#x3C)
    (emit-imm32 9 +swstep-init+)
    (emit (a64-svc +svc-imm-step+))                     ; arm SW single-step
    (emit (a64-add-w-imm 9 9 1))                        ; single-stepped!
    (emit (a64-strw 9 20 +mb-swstep-val+))
    (let ((lbl *emit-pc*))
      (patch32 b-skip-dbg (a64-b-ne (ash (- lbl b-skip-dbg) -2)))))

  ;; Pillars 3 & 4 per-core dispatch (using X19)
  (let ((b0 0) (b1 0) (b2 0) (done-patches nil))
    (emit (a64-cmp-w-imm 19 0))
    (setq b0 *emit-pc*) (emit 0)
    (emit (a64-cmp-w-imm 19 1))
    (setq b1 *emit-pc*) (emit 0)
    (emit (a64-cmp-w-imm 19 2))
    (setq b2 *emit-pc*) (emit 0)
    ;; Core 3 falls through
    (emit-core3-work)
    (push *emit-pc* done-patches) (emit 0)
    ;; Core 0
    (patch32 b0 (a64-b-eq (ash (- *emit-pc* b0) -2)))
    (emit-core0-work)
    (push *emit-pc* done-patches) (emit 0)
    ;; Core 1
    (patch32 b1 (a64-b-eq (ash (- *emit-pc* b1) -2)))
    (emit-core1-work)
    (push *emit-pc* done-patches) (emit 0)
    ;; Core 2
    (patch32 b2 (a64-b-eq (ash (- *emit-pc* b2) -2)))
    (emit-core2-work)
    (let ((exit-lbl *emit-pc*))
      (dolist (p done-patches)
        (patch32 p (a64-b (ash (- exit-lbl p) -2))))))

  (emit (a64-svc +svc-imm-done+))
  (emit (a64-b 0)))

;; Stage 4: 4-Core CCPLEX EL1h (+el1-entry+) & VBAR_EL1 (+vbar-el1+)
(defun emit-ccplex-el1 ()
  (emit-at +el1-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp1-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit-imm32 9 +vbar-el1+)
  (emit (a64-msr 3 0 12 0 0 9))                         ; VBAR_EL1
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el1-cur+))                   ; CurrentEL = 4

  ;; Stage-1 L3 identity MMU (EL1 AP=00 #x703, EL0/shared AP=01 #x743)
  (emit-imm32 9 #x000000FF)
  (emit (a64-msr 3 0 10 2 0 9))                         ; MAIR_EL1
  (emit-imm32 9 #x00000019)
  (emit (a64-msr 3 0 2 0 2 9))                          ; TCR_EL1: T0SZ=25
  (emit-imm32 9 #x80024000)
  (emit (a64-msr 3 0 2 0 0 9))                          ; TTBR0_EL1
  ;; CPACR_EL1.FPEN = 3 (#x300000)
  (emit-imm32 9 #x300000)
  (emit (a64-msr 3 0 1 0 2 9))
  ;; SCTLR_EL1 = nTWE(18) | DZE(14) | C(2) | M(0) (#x44005)
  (emit-imm32 9 #x44005)
  (emit (a64-msr 3 0 1 0 0 9))
  (emit (a64-isb))

  ;; Enable EL0 timers & PMU + per-core TPIDR_EL1 / TPIDRRO_EL0
  (emit-imm32 9 3)
  (emit (a64-msr 3 0 14 1 0 9))                         ; CNTKCTL_EL1 = 3
  (emit-imm32 9 1)
  (emit (a64-msr 3 3 9 14 0 9))                         ; PMUSERENR_EL0 = 1
  (emit-imm32 9 +tpidr-el1-base+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-msr 3 0 13 0 4 9))                         ; TPIDR_EL1
  (emit (a64-mrs 3 0 13 0 4 10))
  (emit (a64-strw 10 21 +mb-tpidr-el1+))
  (emit-imm32 9 +tpidrro-el0-base+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-msr 3 3 13 0 3 9))                         ; TPIDRRO_EL0
  (emit (a64-isb))

  ;; Pillar 1: All 4 cores issue SMC #0x102 (atomic counter) & #0x103 (token)
  (emit-imm32 0 +smc-fn-inc+)
  (emit (a64-smc +smc-imm-inc+))
  (emit (a64-strw 3 21 +mb-el1-r3+))
  (emit-imm32 0 +smc-fn-rnd+)
  (emit (a64-smc +smc-imm-rnd+))
  (emit (a64-strw 1 21 +mb-el1-r1+))
  (emit-imm32 8 (+ +shared+ +mb-smc-phase-done+))
  (emit-atomic-inc 8 9 10)
  (emit-wait-eq 20 +mb-smc-phase-done+ 4)

  ;; Core 0 only: CNTPS FIQ + SCR_EL3.SMD=1 traps + arm HW BP/WP
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-not0 *emit-pc*))
    (emit 0)
    (emit-imm32 0 +smc-fn-arm+)
    (emit (a64-smc +smc-imm-arm+))
    (emit-wait-eq 20 +mb-el3-fiq-cnt+ 1)
    (emit-imm32 0 +smc-fn-smd+)
    (emit (a64-smc +smc-imm-smd+))
    (emit (a64-smc +smc-imm-blk+))                      ; trapped at EL1h (EC=#x00)
    (emit (a64-hvc +hvc-smd-el2+))                      ; trapped at EL2h (EC=#x00)
    ;; Arm HW breakpoint 0 & HW watchpoint 0 for Core 0 EL0t
    (emit-imm32 9 *el0-hwbp-addr*)
    (emit (a64-msr 2 0 0 0 4 9))                        ; DBGBVR0_EL1
    (emit-imm32 9 #x1E5)
    (emit (a64-msr 2 0 0 0 5 9))                        ; DBGBCR0_EL1
    (emit-imm32 9 +wp-buf+)
    (emit (a64-msr 2 0 0 0 6 9))                        ; DBGWVR0_EL1
    (emit-imm32 9 #x1FFD)
    (emit (a64-msr 2 0 0 0 7 9))                        ; DBGWCR0_EL1
    (emit-imm32 9 #x8000)
    (emit (a64-msr 2 0 0 2 2 9))                        ; MDSCR_EL1.MDE = 1
    (let ((lbl *emit-pc*))
      (patch32 b-not0 (a64-b-ne (ash (- lbl b-not0) -2)))))

  ;; Arm PMU on all 4 cores
  (emit-imm32 9 5)
  (emit (a64-msr 3 3 9 12 0 9))                         ; PMCR_EL0 = E | C
  (emit-imm32 9 #x80000000)
  (emit (a64-msr 3 3 9 12 1 9))                         ; PMCNTENSET_EL0

  ;; Drop to EL0t with X19 holding core_id
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = EL0t
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))                          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL1 vectors
  (dolist (off '(#x000 #x080 #x100 #x180 #x280 #x300 #x380 #x480 #x500 #x580 #x600 #x680 #x700 #x780))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x200 +el1-sync-el1h+)
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)
  (emit-unexp-handler +el1-unexp+ 0)

  ;; EL1h Sync handler: catches SMC #0x105 UNDEF when SCR_EL3.SMD=1
  (emit-at +el1-sync-el1h+)
  (emit (a64-mrs 3 0 5 2 0 25))
  (emit-imm32 24 +shared+)
  (emit (a64-strw 25 24 +mb-el1-smd-esr+))
  (emit-imm32 24 (+ +shared+ +mb-el1-smd-cnt+))
  (emit-atomic-inc 24 26 27)
  (emit (a64-mrs 3 0 4 0 1 25))
  (emit (a64-add-x-imm 25 25 4))
  (emit (a64-msr 3 0 4 0 1 25))
  (emit (a64-eret))

  ;; EL0t Sync handler: uses X24..X29 only (preserves EL0 X0..X23)
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 0 0 5 24))
  (emit (a64-and-w-3 24 24))
  (emit-imm32 25 +shared+)
  (emit (a64-add-x-lsl 26 25 24 2))
  (emit (a64-mrs 3 0 5 2 0 27))                         ; ESR_EL1
  (emit (a64-lsr-x 28 27 26))                           ; EC

  ;; EC == #x00: illegal EL0 write to TPIDRRO_EL0
  (emit (a64-cmp-w-imm 28 #x00))
  (let ((b-next *emit-pc*))
    (emit 0)
    (emit (a64-strw 27 26 +mb-tpidrro-trap-esr+))
    (emit (a64-ldrw 29 26 +mb-tpidrro-trap-cnt+))
    (emit (a64-add-w-imm 29 29 1))
    (emit (a64-strw 29 26 +mb-tpidrro-trap-cnt+))
    (emit (a64-mrs 3 0 4 0 1 29))
    (emit (a64-add-x-imm 29 29 4))
    (emit (a64-msr 3 0 4 0 1 29))
    (emit (a64-eret))
    (let ((lbl *emit-pc*)) (patch32 b-next (a64-b-ne (ash (- lbl b-next) -2)))))

  ;; EC == #x30: Hardware breakpoint
  (emit (a64-cmp-w-imm 28 #x30))
  (let ((b-next *emit-pc*))
    (emit 0)
    (emit (a64-strw 27 25 +mb-hwbp-esr+))
    (emit (a64-mrs 3 0 4 0 1 29))
    (emit-imm32 28 *el0-hwbp-addr*)
    (emit (a64-cmp-x 29 28))
    (let ((b-bad *emit-pc*))
      (emit 0)
      (emit-imm32 29 1)
      (emit (a64-strw 29 25 +mb-hwbp-elr-ok+))
      (let ((lbl *emit-pc*)) (patch32 b-bad (a64-b-ne (ash (- lbl b-bad) -2)))))
    (emit-imm32 29 0)
    (emit (a64-msr 2 0 0 0 5 29))                         ; disable DBGBCR0_EL1
    (emit (a64-eret))
    (let ((lbl *emit-pc*)) (patch32 b-next (a64-b-ne (ash (- lbl b-next) -2)))))

  ;; EC == #x34: Hardware watchpoint
  (emit (a64-cmp-w-imm 28 #x34))
  (let ((b-next *emit-pc*))
    (emit 0)
    (emit (a64-strw 27 25 +mb-hwwp-esr+))
    (emit (a64-mrs 3 0 6 0 0 29))
    (emit (a64-strw 29 25 +mb-hwwp-far+))
    (emit-imm32 29 0)
    (emit (a64-msr 2 0 0 0 7 29))                         ; disable DBGWCR0_EL1
    (emit (a64-eret))
    (let ((lbl *emit-pc*)) (patch32 b-next (a64-b-ne (ash (- lbl b-next) -2)))))

  ;; EC == #x3C: BRK #0x240 from EL0t
  (emit (a64-cmp-w-imm 28 #x3C))
  (let ((b-next *emit-pc*))
    (emit 0)
    (emit (a64-strw 27 25 +mb-el0-brk-esr+))
    (emit (a64-mrs 3 0 4 0 1 29))
    (emit (a64-add-x-imm 29 29 4))
    (emit (a64-msr 3 0 4 0 1 29))
    (emit (a64-eret))
    (let ((lbl *emit-pc*)) (patch32 b-next (a64-b-ne (ash (- lbl b-next) -2)))))

  ;; EC == #x32: Software single-step exception
  (emit (a64-cmp-w-imm 28 #x32))
  (let ((b-next *emit-pc*))
    (emit 0)
    (emit (a64-strw 27 25 +mb-swstep-esr+))
    (emit (a64-mrs 3 0 4 0 0 29))
    (emit (a64-strw 29 25 +mb-swstep-spsr+))
    (emit (a64-mrs 3 0 4 0 1 29))
    (emit (a64-ldrw 28 25 +mb-swstep-start+))
    (emit (a64-add-x-imm 28 28 4))
    (emit (a64-cmp-x 29 28))
    (let ((b-bad *emit-pc*))
      (emit 0)
      (emit-imm32 29 1)
      (emit (a64-strw 29 25 +mb-swstep-elr-ok+))
      (let ((lbl *emit-pc*)) (patch32 b-bad (a64-b-ne (ash (- lbl b-bad) -2)))))
    (emit-imm32 29 0)
    (emit (a64-msr 2 0 0 2 2 29))                         ; MDSCR_EL1 = 0
    (emit (a64-msr 3 0 4 0 0 29))                         ; SPSR_EL1 = 0 (EL0t)
    (emit (a64-eret))
    (let ((lbl *emit-pc*)) (patch32 b-next (a64-b-ne (ash (- lbl b-next) -2)))))

  ;; EC == #x15: SVC (#x55 = arm SW step, #x7F = completion barrier)
  (emit (a64-cmp-w-imm 28 #x15))
  (let ((b-unexp *emit-pc*))
    (emit 0)
    (emit-imm32 29 #xFFFF)
    (emit (a64-and-x 29 27 29))
    (emit (a64-cmp-w-imm 29 +svc-imm-step+))
    (let ((b-not-step *emit-pc*))
      (emit 0)
      (emit (a64-mrs 3 0 4 0 1 29))
      (emit (a64-strw 29 25 +mb-swstep-start+))
      (emit-imm32 29 1)
      (emit (a64-msr 2 0 0 2 2 29))                       ; MDSCR_EL1.SS = 1
      (emit (a64-movz 29 #x20 1))                         ; SPSR_EL1 = #x200000 (SS=1)
      (emit (a64-msr 3 0 4 0 0 29))
      (emit (a64-eret))
      (let ((lbl *emit-pc*)) (patch32 b-not-step (a64-b-ne (ash (- lbl b-not-step) -2)))))
    (emit (a64-cmp-w-imm 29 +svc-imm-done+))
    (let ((b-not-done *emit-pc*))
      (emit 0)
      (emit (a64-mrs 3 0 4 0 0 29))
      (emit (a64-strw 29 26 +mb-el0-spsr+))
      (emit (a64-strw 27 26 +mb-done-esr+))
      (emit-imm32 24 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 24 27 28)
      (emit (a64-cmp-w-imm 27 4))
      (let ((b-not4 *emit-pc*))
        (emit 0)
        (emit-imm32 24 +pmc+)
        (emit-imm32 27 4)
        (emit (a64-strw 27 24 #x05C))                     ; PMC_SCRATCH3 = 4
        (emit-imm32 27 +done-mark+)
        (emit (a64-strw 27 24 #x060))                     ; PMC_SCRATCH4 = #xD2400000
        (emit-imm32 27 1)
        (emit (a64-strw 27 25 +mb-done-flag+))
        (let ((lbl *emit-pc*)) (patch32 b-not4 (a64-b-ne (ash (- lbl b-not4) -2)))))
      (emit (a64-b 0))
      (let ((lbl *emit-pc*)) (patch32 b-not-done (a64-b-ne (ash (- lbl b-not-done) -2)))))
    (let ((lbl *emit-pc*)) (patch32 b-unexp (a64-b-ne (ash (- lbl b-unexp) -2)))))
  (emit (a64-b (ash (- +el1-unexp+ *emit-pc*) -2))))

(defun run-test ()
  (soc-reset)
  (setq sys.nx.soc::*soc-unmapped* 0)
  (dotimes (i 256) (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (i 128) (w32 (+ +out-base+ (* i 4)) 0))
  (w32 +sec-counter+ 0)
  ;; Fill 4 x 64-byte DC ZVA buffers with #xDEADBEEF
  (dotimes (c 4)
    (dotimes (w 16)
      (w32 (+ +zva-buf+ (* c #x40) (* w 4)) #xDEADBEEF)))
  ;; Fill Core 0 watchpoint target with sentinel
  (w32 +wp-buf+ #x11223344)
  (w32 (+ +wp-buf+ 4) 0)
  ;; Sentinels so 0 values are proven written live
  (dotimes (c 4)
    (w32 (+ +shared+ +mb-el0-spsr+ (* c 4)) #xDEAD))
  (w32 (+ +shared+ +mb-swstep-spsr+) #xDEAD)
  ;; Stage-1 identity L1 -> L2 -> L3 4 KiB page tables (Slice 237 layout)
  ;;   L1[1] -> 0x40000000..0x7FFFFFFF (Device MMIO/TZRAM, 1GB block)
  ;;   L1[2] -> L2 (#x80025000):
  ;;     L2[0] -> L3_el1 (#x80026000):
  ;;       idx 16..31 (0x80010000..0x8001FFFF): Normal EL1 RWX (AP=00, #x703)
  ;;       idx 32..35 (0x80020000..0x80023FFF): Normal EL0+EL1 RW (AP=01, #x743)
  ;;       idx 80..95 (0x80050000..0x8005FFFF): Normal EL1 RWX (AP=00, #x703)
  ;;     L2[1] -> L3_el0 (#x80027000):
  ;;       idx 0..31 (0x80200000..0x8021FFFF): Normal EL0+EL1 RWX (AP=01, #x743)
  (dotimes (i 512)
    (w32 (+ #x80024000 (* i 8)) 0) (w32 (+ #x80024000 (* i 8) 4) 0)
    (w32 (+ #x80025000 (* i 8)) 0) (w32 (+ #x80025000 (* i 8) 4) 0)
    (w32 (+ #x80026000 (* i 8)) 0) (w32 (+ #x80026000 (* i 8) 4) 0)
    (w32 (+ #x80027000 (* i 8)) 0) (w32 (+ #x80027000 (* i 8) 4) 0))
  (w32 #x80024008 #x40000405) (w32 #x8002400C 0)
  (w32 #x80024010 #x80025003) (w32 #x80024014 0)
  (w32 #x80025000 #x80026003) (w32 #x80025004 0)
  (w32 #x80025008 #x80027003) (w32 #x8002500C 0)
  (loop for idx from 16 to 31
        for pa = (+ #x80000000 (* idx #x1000))
        do (w32 (+ #x80026000 (* idx 8)) (logior pa #x703))
           (w32 (+ #x80026000 (* idx 8) 4) 0))
  (loop for idx from 32 to 35
        for pa = (+ #x80000000 (* idx #x1000))
        do (w32 (+ #x80026000 (* idx 8)) (logior pa #x743))
           (w32 (+ #x80026000 (* idx 8) 4) 0))
  (loop for idx from 80 to 95
        for pa = (+ #x80000000 (* idx #x1000))
        do (w32 (+ #x80026000 (* idx 8)) (logior pa #x703))
           (w32 (+ #x80026000 (* idx 8) 4) 0))
  (loop for idx from 0 to 31
        for pa = (+ #x80200000 (* idx #x1000))
        do (w32 (+ #x80027000 (* idx 8)) (logior pa #x743))
           (w32 (+ #x80027000 (* idx 8) 4) 0))
  (init-inputs)
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-ccplex-el0)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 80000)

  (check "BPMP wrote boot seed, woke CCPLEX Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))

  (check "All 4 cores booted EL3 -> EL2 -> EL1h -> EL0t with TPIDR_EL3/EL2/EL1/EL0 isolation"
         (list (r32-range (+ +shared+ +mb-el3-cur+) 4)
               (r32-range (+ +shared+ +mb-el2-cur+) 4)
               (r32-range (+ +shared+ +mb-el1-cur+) 4)
               (r32-range (+ +shared+ +mb-el0-seen+) 4)
               (list (r32 (+ +sec-ctx-base+ #x000 +ctx-core-id+))
                     (r32 (+ +sec-ctx-base+ #x100 +ctx-core-id+))
                     (r32 (+ +sec-ctx-base+ #x200 +ctx-core-id+))
                     (r32 (+ +sec-ctx-base+ #x300 +ctx-core-id+)))
               (r32-range (+ +shared+ +mb-tpidr-el2+) 4)
               (r32-range (+ +shared+ +mb-tpidr-el1+) 4)
               (r32-range (+ +shared+ +mb-tpidrro-el0+) 4)
               (r32-range (+ +shared+ +mb-tpidr-el0+) 4))
         (list '(12 12 12 12) '(8 8 8 8) '(4 4 4 4) '(1 1 1 1) '(0 1 2 3)
               (list (+ +tpidr-el2-base+ 0) (+ +tpidr-el2-base+ 1)
                     (+ +tpidr-el2-base+ 2) (+ +tpidr-el2-base+ 3))
               (list (+ +tpidr-el1-base+ 0) (+ +tpidr-el1-base+ 1)
                     (+ +tpidr-el1-base+ 2) (+ +tpidr-el1-base+ 3))
               (list (+ +tpidrro-el0-base+ 0) (+ +tpidrro-el0-base+ 1)
                     (+ +tpidrro-el0-base+ 2) (+ +tpidrro-el0-base+ 3))
               (list (+ +tpidr-el0-base+ 0) (+ +tpidr-el0-base+ 1)
                     (+ +tpidr-el0-base+ 2) (+ +tpidr-el0-base+ 3))))

  (check "Pillar 1 (EL3): SMC atomic counter, CNTPS PPI 29 FIQ, and SCR_EL3.SMD=1 traps"
         (list (r32-range (+ +shared+ +mb-el2-r1+) 4)
               (r32-range (+ +shared+ +mb-el1-r1+) 4)
               (r32 (+ +shared+ +mb-esr-smc102+))
               (r32 +sec-counter+)
               (r32 (+ +shared+ +mb-sec-cnt-mirror+))
               (r32 (+ +shared+ +mb-smc-phase-done+))
               (r32 (+ +shared+ +mb-el3-fiq-cnt+))
               (r32 (+ +shared+ +mb-el3-fiq-iar+))
               (r32 (+ +shared+ +mb-el3-fiq-tpidr+))
               (r32 (+ +shared+ +mb-el1-smd-cnt+))
               (r32 (+ +shared+ +mb-el1-smd-esr+))
               (r32 (+ +shared+ +mb-hvc240-cnt+))
               (r32 (+ +shared+ +mb-hvc240-esr+))
               (r32 (+ +shared+ +mb-el2-smd-cnt+))
               (r32 (+ +shared+ +mb-el2-smd-esr+)))
         (list (list (+ +sec-tok-base+ 0) (+ +sec-tok-base+ 1)
                     (+ +sec-tok-base+ 2) (+ +sec-tok-base+ 3))
               (list (logxor (+ +sec-tok-base+ 0) +smc-rnd-magic+)
                     (logxor (+ +sec-tok-base+ 1) +smc-rnd-magic+)
                     (logxor (+ +sec-tok-base+ 2) +smc-rnd-magic+)
                     (logxor (+ +sec-tok-base+ 3) +smc-rnd-magic+))
               +esr-smc-102+ 4 4 4
               1 29 +sec-ctx-base+
               1 +esr-undef+ 1 +esr-hvc-240+ 1 +esr-undef+))

  (check "Pillar 2 (Debug/PMU): DC ZVA, TPIDRRO trap, PMCCNTR delta, BRK #0x240, HW BP/WP & SW step"
         (list (r32-range (+ +shared+ +mb-dczid+) 4)
               (every (lambda (x) (= x 0)) (r32-range +zva-buf+ 64))
               (r32-range (+ +shared+ +mb-tpidrro-trap-cnt+) 4)
               (r32-range (+ +shared+ +mb-tpidrro-trap-esr+) 4)
               (every (lambda (x) (> x 0)) (r32-range (+ +shared+ +mb-pmccntr-delta+) 4))
               (r32 (+ +shared+ +mb-el0-brk-esr+))
               (r32 (+ +shared+ +mb-hwbp-esr+))
               (r32 (+ +shared+ +mb-hwbp-elr-ok+))
               (r32 (+ +shared+ +mb-hwwp-esr+))
               (r32 (+ +shared+ +mb-hwwp-far+))
               (r32 +wp-buf+)
               (r32 (+ +shared+ +mb-swstep-esr+))
               (logand (r32 (+ +shared+ +mb-swstep-spsr+)) #x00200000)
               (r32 (+ +shared+ +mb-swstep-elr-ok+))
               (r32 (+ +shared+ +mb-swstep-val+)))
         (list '(4 4 4 4) t '(1 1 1 1)
               (list +esr-undef+ +esr-undef+ +esr-undef+ +esr-undef+)
               t +esr-brk-el0+ +esr-hw-bp+ 1 +esr-hw-wp-w+ +wp-buf+ +wp-val+
               +esr-sw-step+ 0 1 (+ +swstep-init+ 1)))

  (check "Pillar 3 (Crypto/WFE): AES-128, SHA-256, PMULL+CRC32/C, WFE/SEV wake, and SHA-1"
         (list (r32 (+ +shared+ +mb-c0-aes-done+))
               (r32-range (+ +out-base+ +out-aes-ct+) 4)
               (r32-range (+ +out-base+ +out-aes-pt+) 4)
               (r32 (+ +shared+ +mb-c1-sha-done+))
               (r32-range (+ +out-base+ +out-sha256+) 8)
               (r32 (+ +shared+ +mb-c2-crc-done+))
               (r32-range (+ +out-base+ +out-pmull-lo+) 4)
               (r32-range (+ +out-base+ +out-pmull-hi+) 4)
               (r32-range (+ +out-base+ +out-crc32+) 4)
               (r32-range (+ +out-base+ +out-crc32c+) 4)
               (r32 (+ +shared+ +mb-c3-wfe-ready+))
               (r32 (+ +shared+ +mb-c0-go+))
               (r32 (+ +shared+ +mb-c3-go-seen+))
               (r32 (+ +shared+ +mb-c3-sha-done+))
               (r32-range (+ +out-base+ +out-sha1+) 5))
         (list 1
               '(#x1D842539 #xFB09DC02 #x978511DC #x320B6A19)
               '(#xA8F64332 #x8D305A88 #xA2983131 #x340737E0)
               1
               '(#xBA7816BF #x8F01CFEA #x414140DE #x5DAE2223
                 #xB00361A3 #x96177A9C #xB410FF61 #xF20015AD)
               1
               '(#x28C810F0 #x40A07898 #x688850B0 #x00E038D8)
               '(#x7C86FB22 #x7F800A0B #x2A3DE384 #x3058DA92)
               '(#x8B414715 #x2A32C8CE #x04FB7C69 #x4FA073FB)
               '(#x3A380D14 #x4C2CFE5A #x96119975 #x030F9975)
               1 +sev-magic+ +sev-magic+ 1
               '(#xA9993E36 #x4706816A #xBA3E2571 #x7850C26C #x9CD0D89D)))

  (check "Pillar 4 (NEON): LD4/ST4 RGBA, TBL/TBX, ZIP1/ADDP/ADDV, SQADD/FPSR.QC, and FMLA"
         (list (r32 (+ +shared+ +mb-c0-neon-done+))
               (r32-range (+ +out-base+ +out-rgba-r+) 4)
               (r32-range (+ +out-base+ +out-rgba-g+) 4)
               (r32-range (+ +out-base+ +out-rgba-b+) 4)
               (r32-range (+ +out-base+ +out-rgba-a+) 4)
               (r32-range (+ +out-base+ +out-st4+) 16)
               (r32 (+ +shared+ +mb-c1-neon-done+))
               (r32-range (+ +out-base+ +out-tbl1+) 4)
               (r32-range (+ +out-base+ +out-tbl2+) 4)
               (r32-range (+ +out-base+ +out-tbx1+) 4)
               (r32 (+ +shared+ +mb-c2-neon-done+))
               (r32-range (+ +out-base+ +out-zip1+) 4)
               (r32-range (+ +out-base+ +out-addp+) 4)
               (r32 (+ +out-base+ +out-addv+))
               (r32 (+ +shared+ +mb-c3-neon-done+))
               (logand (r32 (+ +shared+ +mb-c3-fpsr-pre+)) +fpsr-qc-bit+)
               (logand (r32 (+ +shared+ +mb-c3-fpsr-post+)) +fpsr-qc-bit+)
               (r32-range (+ +out-base+ +out-sqadd+) 4)
               (r32-range (+ +out-base+ +out-fmla+) 4))
         (list 1
               '(#x13121110 #x17161514 #x1B1A1918 #x1F1E1D1C)
               '(#x43424140 #x47464544 #x4B4A4948 #x4F4E4D4C)
               '(#x83828180 #x87868584 #x8B8A8988 #x8F8E8D8C)
               '(#xC3C2C1C0 #xC7C6C5C4 #xCBCAC9C8 #xCFCECDCC)
               '(#xC0804010 #xC1814111 #xC2824212 #xC3834313
                 #xC4844414 #xC5854515 #xC6864616 #xC7874717
                 #xC8884818 #xC9894919 #xCA8A4A1A #xCB8B4B1B
                 #xCC8C4C1C #xCD8D4D1D #xCE8E4E1E #xCF8F4F1F)
               1
               '(#xA700A0AF #xAEA1A300 #xA8ACA500 #xA6AA00A2)
               '(#xAFB0BFA0 #x00ABB400 #xA5BEB1A1 #xA900ACB9)
               '(#xA752A0AF #xAEA1A354 #xA8ACA558 #xA6AA5DA2)
               1
               '(#x0000000A #x00000064 #x00000014 #x000000C8)
               '(#x0000001E #x00000046 #x0000012C #x000002BC)
               #x00000064
               1 0 +fpsr-qc-bit+
               '(#x7FFFFFFF #x80000000 #x7FFFFFFF #xFFFFFFF9)
               '(#x41300000 #xBF800000 #x40A00000 #x40600000)))

  (check "PMC_SCRATCH3/4 completion marker, zero unexpected faults, and no unmapped SoC"
         (list (logand (r32 (+ +shared+ +mb-el0-spsr+ 0)) #x0FFFFFFF)
               (logand (r32 (+ +shared+ +mb-el0-spsr+ 4)) #x0FFFFFFF)
               (logand (r32 (+ +shared+ +mb-el0-spsr+ 8)) #x0FFFFFFF)
               (logand (r32 (+ +shared+ +mb-el0-spsr+ 12)) #x0FFFFFFF)
               (r32-range (+ +shared+ +mb-done-esr+) 4)
               (r32 (+ +shared+ +mb-svc-done-cnt+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               (r32 (+ +shared+ +mb-unexp-esr+))
               sys.nx.soc::*soc-unmapped*)
         (list 0 0 0 0
               (list +esr-svc-done+ +esr-svc-done+ +esr-svc-done+ +esr-svc-done+)
               4 4 +done-mark+ 1 0 0 0))

  (format t "nx_coldboot_smp4_a64_full_arch_grand_milestone_slice240: all passed~%"))

(run-test)
