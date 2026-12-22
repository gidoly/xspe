;;;; coldboot_smp4_pkg1_exosphere_horizon_crypto_neon_ipc_milestone_slice270.lisp - Slice 270:
;;;;   Grand Milestone Live 4-Core SMP Switch/NX LLE Cold-Boot Execution (Unifies Slices 266-269)
;;;;   1) BPMP Package1 Loader (ARM7TDMI):
;;;;      - Reads Tegra X1 FUSE_FUSECTRL / FUSE_SKU_INFO / FUSE_RESERVED_ODM4 (#x7000F800).
;;;;      - Writes "PKG1"/"PKG2" + boot seed (#xB2700004) to IRAM mailbox & PMC_SCRATCH0,
;;;;        wakes CCPLEX Core 0, halts.
;;;;   2) 4-Core CCPLEX Exosphere EL3 Secure Monitor (VBAR_EL3 + SMC #0 dispatcher):
;;;;      - Core 0 verifies Package2 AES-128 (AESE/AESMC + AESD/AESIMC), SHA-256
;;;;        (SHA256H/H2/SU0/SU1), CRC32/CRC32C (B/H/W/X), and PMULL/PMULL2 (8B/1D)
;;;;        before setting PMC_SCRATCH1 and releasing Cores 1..3 (CE1/CE2/CE3 = #x109/#x10A/#x10B).
;;;;      - VBAR_EL3 + #x400 dispatches SMCs #xC3000001 (SmcGetConfig),
;;;;        #xC3000004 (SmcGenerateRandomBytes), and #xC3000006 (SmcReadWriteRegister).
;;;;   3) 4-Core Horizon EL1 Kernel (VBAR_EL1 + Stage-1 L3 Identity MMU + GICv2 + NEON):
;;;;      - All 4 cores drop EL3 -> EL2h -> EL1h, enable FP/SIMD (CPACR_EL1=#x00300000) and
;;;;        Stage-1 MMU (GICD/GICC/PMC/FUSE + shared + TLS + EL0 pages).
;;;;      - Call all 3 Exosphere SMCs from EL1h.
;;;;      - Run per-core NEON permute/FP-convert/reductions (TBL/TBX/EXT, ZIP/UZP/TRN,
;;;;        DUP/INS/UMOV/SMOV, SCVTF/UCVTF/FCVT*, FADDP/ADDP/ADDV/SMAXV/SMINV/UMAXV/UMINV).
;;;;      - Set distinct per-core TPIDRRO_EL0 TLS pages (+tls-base+ + core_id * #x200).
;;;;   4) 4-Core Horizon EL0t IPC (SendSyncRequest) + Futex + SVC #0x07 ExitProcess:
;;;;      - Core 0 serves GICv2 SGI #3 IPC requests from Cores 1..3 (SFCI -> SFCO in client
;;;;        TPIDRRO_EL0 TLS buffers via SVC #0x21).
;;;;      - All 4 cores verify LDAXR -> CLREX -> STLXR (status 1), atomically increment a
;;;;        shared EL0t futex counter 16 times each (64), exit via SVC #0x07, atomically
;;;;        increment PMC_SCRATCH3 to 4, write PMC_SCRATCH4 = #xD2700000, zero unexpected
;;;;        faults, *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-smp4-milestone-slice270
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-milestone-slice270)

(defvar *fails* 0)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn
        (incf *fails*)
        (format t "FAIL ~A: got ~S want ~S~%" label got want))))

;; Hardware / SoC physical addresses
(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +iram-mbox+     #x4001F000)
(defconstant +gicd+          #x50041000)
(defconstant +gicc+          #x50042000)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +pmc+           #x7000E400)
(defconstant +pmc-toggle+    #x7000E430)
(defconstant +fuse+          #x7000F800)

;; TZRAM layout (Exosphere EL3)
(defconstant +tzram+         #x7C010000)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +el3-sync+      #x7C011800)
(defconstant +el3-unexp+     #x7C011C00)
(defconstant +sp3-base+      #x7C013000)

;; DRAM layout (Horizon NS EL2 / EL1 / EL0)
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-irq+       #x80014600)
(defconstant +el1-sync-el0t+ #x80014800)
(defconstant +el1-unexp+     #x80014F00)
(defconstant +sp1-base+      #x80016800)
(defconstant +shared+        #x80020000) ; L3[32] AP=01 (EL1/EL0 RW)
(defconstant +res-base+      #x80020400) ; +shared+ + #x400, 4 cores x #x100 (EL0t records)
(defconstant +pkg2-res+      #x80020800) ; +shared+ + #x800, Core 0 EL3 Package2 crypto outputs
(defconstant +tls-base+      #x80021000) ; L3[33] AP=01 (EL1/EL0 RW), 4 cores x #x200
(defconstant +in-pkg2-base+  #x80022000) ; Package2 crypto inputs (EL1/EL3)
(defconstant +in-neon-base+  #x80022400) ; 4 cores x #x100 NEON inputs
(defconstant +neon-res-base+ #x80022800) ; 4 cores x #x100 NEON outputs (EL1 RW)

;; Stage-1 4 KiB identity page tables
(defconstant +pt-l1+         #x80024000)
(defconstant +pt-l2-dev+     #x80025000)
(defconstant +pt-l3-pmc+     #x80026000)
(defconstant +pt-l2-dram+    #x80027000)
(defconstant +pt-l3-d0+      #x80028000)
(defconstant +pt-l3-d1+      #x80029000)
(defconstant +pt-l3-gic+     #x8002A000)

(defconstant +pte-table+     #x003)
(defconstant +pte-el1-rw+    #x703)      ; Normal WB, AP=00 (EL1 RW)
(defconstant +pte-el0-rw+    #x743)      ; Normal WB, AP=01 (EL1/EL0 RW)
(defconstant +pte-el1-dev+   #x707)      ; Device-nGnRnE, AP=00

;; EL2 / EL0 layout
(defconstant +vbar-el2+      #x80050000)
(defconstant +el2-unexp+     #x80050A00)
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800)
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211800)

;; Control register & protocol constants
(defconstant +scr-el3-ns+    #x505)      ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +tcr-val+       #x0000001080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, AS=1
(defconstant +mair-val+      #x00000000000000FF) ; AttrIndx0=Normal WB, AttrIndx1=Device-nGnRnE
(defconstant +sctlr-on+      #x00001005) ; I(12) | C(2) | M(0)
(defconstant +cpacr-fpen+    #x00300000) ; FPEN=11
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)
(defconstant +sgi-en-all+    #x0000FFFF) ; SGIs 0..15
(defconstant +sgir-core0-3+  #x00018003) ; target list CPU0, NSATT=1, INTID=3

(defconstant +pkg1-magic+    #x504B4731) ; "PKG1"
(defconstant +pkg2-magic+    #x504B4732) ; "PKG2"
(defconstant +boot-seed+     #xB2700004)
(defconstant +pkg2-ok-mark+  #xE2700001)
(defconstant +done-mark+     #xD2700000)

;; Exosphere SMC IDs
(defconstant +smc-get-cfg+   #xC3000001)
(defconstant +smc-gen-rng+   #xC3000004)
(defconstant +smc-rw-reg+    #xC3000006)
(defconstant +cfg-base+      #x00010000)
(defconstant +rng-base+      #x52414E00)

;; Horizon IPC CMIF / SFM constants
(defconstant +svc-exit+      #x07)
(defconstant +svc-sendsync+  #x21)
(defconstant +esr-svc-exit+  #x56000007)
(defconstant +sfci-magic+    #x49434653) ; "SFCI"
(defconstant +sfco-magic+    #x4F434653) ; "SFCO"
(defconstant +ipc-cmd-base+  #x00000100)
(defconstant +ipc-arg-base+  #xCAFE0000)
(defconstant +ipc-xor-key+   #x534D3030) ; "SM00"
(defconstant +done-magic+    #x49504300) ; "IPC\0"
(defconstant +futex-iters+   16)

;; TLS IPC buffer offsets (+tls-base+ + core_id * #x200)
(defconstant +tls-magic+     #x00)
(defconstant +tls-cmd-res+   #x04)
(defconstant +tls-arg-val+   #x08)

;; Shared mailbox offsets (+shared+, #x000..#x1FF)
(defconstant +mb-el3-cur+       #x000) ; 4 words
(defconstant +mb-el2-cur+       #x010) ; 4 words
(defconstant +mb-el1-cur+       #x020) ; 4 words
(defconstant +mb-el0-spsr+      #x030) ; 4 words
(defconstant +mb-done-esr+      #x040) ; 4 words
(defconstant +mb-cpacr-el1+     #x050) ; 4 words
(defconstant +mb-svc-done-cnt+  #x060) ; scalar
(defconstant +mb-done-flag+     #x064) ; scalar
(defconstant +mb-unexp-cnt+     #x068) ; scalar
(defconstant +mb-unexp-esr+     #x06C) ; scalar
(defconstant +mb-unexp-el+      #x070) ; scalar
(defconstant +mb-pkg1-magic+    #x074) ; scalar
(defconstant +mb-pkg2-magic+    #x078) ; scalar
(defconstant +mb-fuse-sku+      #x07C) ; scalar
(defconstant +mb-boot-seed+     #x080) ; scalar
(defconstant +mb-pkg2-ok+       #x084) ; scalar
(defconstant +mb-sgi-cnt+       #x088) ; scalar
(defconstant +mb-sgi-last-iar+  #x08C) ; scalar
(defconstant +mb-el1-tls+       #x090) ; 4 words
(defconstant +mb-smc1-st+       #x0A0) ; 4 words
(defconstant +mb-smc1-val+      #x0B0) ; 4 words
(defconstant +mb-smc4-st+       #x0C0) ; 4 words
(defconstant +mb-smc4-val+      #x0D0) ; 4 words
(defconstant +mb-smc6-st+       #x0E0) ; 4 words
(defconstant +mb-smc6-val+      #x0F0) ; 4 words
(defconstant +mb-ring-lock+     #x100) ; scalar
(defconstant +mb-ring-head+     #x104) ; scalar
(defconstant +mb-ring-tail+     #x108) ; scalar
(defconstant +mb-ipc-processed+ #x10C) ; scalar
(defconstant +mb-ring-buf+      #x110) ; 4 words
(defconstant +mb-reply-ready+   #x120) ; 4 words
(defconstant +mb-srv-cmd+       #x130) ; 4 words
(defconstant +mb-srv-reply+     #x140) ; 4 words
(defconstant +mb-futex-cnt+     #x150) ; scalar
(defconstant +mb-clrex-scratch+ #x154) ; scalar
(defconstant +mb-unexp-iar+     #x158) ; scalar
(defconstant +mb-unexp-iar-cnt+ #x15C) ; scalar
(defconstant +mb-addv-4s+       #x160) ; 4 words

;; Package2 crypto inputs (+in-pkg2-base+)
(defconstant +in-aes-pt+     #x000) ; 16B
(defconstant +in-aes-rk+     #x010) ; 11 x 16B = #xB0 (#x010..#x0BF)
(defconstant +in-sha-h0+     #x0C0) ; 16B
(defconstant +in-sha-h1+     #x0D0) ; 16B
(defconstant +in-sha-m0+     #x0E0) ; 16B
(defconstant +in-sha-m1+     #x0F0) ; 16B
(defconstant +in-sha-m2+     #x100) ; 16B
(defconstant +in-sha-m3+     #x110) ; 16B
(defconstant +in-sha-k0+     #x120) ; 16B
(defconstant +in-sha-k1+     #x130) ; 16B
(defconstant +in-crc+        #x140) ; #x20: seed, vb, vh, vw, vx_lo, vx_hi
(defconstant +in-pmull-a+    #x160) ; 16B
(defconstant +in-pmull-b+    #x170) ; 16B

;; Package2 crypto outputs (+pkg2-res+)
(defconstant +p2-crc32+      #x00) ; 4 words: b, h, w, x
(defconstant +p2-crc32c+     #x10) ; 4 words: cb, ch, cw, cx
(defconstant +p2-pmull-8b+   #x20) ; 16B
(defconstant +p2-pmull2-8b+  #x30) ; 16B
(defconstant +p2-pmull-1d+   #x40) ; 16B
(defconstant +p2-pmull2-1d+  #x50) ; 16B
(defconstant +p2-aes-ct+     #x60) ; 16B
(defconstant +p2-aes-pt+     #x70) ; 16B
(defconstant +p2-sha-s0+     #x80) ; 16B
(defconstant +p2-sha-s1+     #x90) ; 16B
(defconstant +p2-sha-wn+     #xA0) ; 16B

;; Per-core NEON input offsets (+in-neon-base+ + core_id * #x100)
(defconstant +in-v0+         #x00)
(defconstant +in-v1+         #x10)
(defconstant +in-idx1+       #x20)
(defconstant +in-idx2+       #x30)
(defconstant +in-tbx-dst+    #x40)
(defconstant +in-vmov+       #x50)
(defconstant +in-si+         #x60)
(defconstant +in-ui+         #x70)
(defconstant +in-fp-a+       #x80)
(defconstant +in-fp-b+       #x90)
(defconstant +in-red+        #xA0)
(defconstant +in-dup-w+      #xB0)
(defconstant +in-ins-w+      #xB4)

;; Per-core NEON output offsets (+neon-res-base+ + core_id * #x100)
(defconstant +out-tbl1+      #x00)
(defconstant +out-tbl2+      #x10)
(defconstant +out-tbx1+      #x20)
(defconstant +out-ext5+      #x30)
(defconstant +out-perm4s+    #x40)
(defconstant +out-perm8h+    #x50)
(defconstant +out-dup-ins+   #x60)
(defconstant +out-dup-b-elt+ #x70)
(defconstant +out-umov-smov+ #x80)
(defconstant +out-scvtf+     #x90)
(defconstant +out-ucvtf+     #xA0)
(defconstant +out-fcvtz+     #xB0)
(defconstant +out-fcvtnmp+   #xC0)
(defconstant +out-faddp+     #xD0)
(defconstant +out-addp+      #xE0)
(defconstant +out-red+       #xF0)

;; Per-core EL0t completion record offsets (+res-base+ + core_id * #x100)
(defconstant +rec-tls-ptr+    #x00)
(defconstant +rec-svc-st+     #x04)
(defconstant +rec-sfco-magic+ #x08)
(defconstant +rec-sfco-res+   #x0C)
(defconstant +rec-sfco-val+   #x10)
(defconstant +rec-clrex-st+   #x14)
(defconstant +rec-magic+      #x18)
(defconstant +rec-core-id+    #x1C)

;; Memory helpers
(defun r32 (pa)     (logand (soc-read32 pa) #xFFFFFFFF))
(defun w32 (pa val) (soc-write32 pa (logand val #xFFFFFFFF) +all+))
(defun w64 (pa val)
  (w32 pa (logand val #xFFFFFFFF))
  (w32 (+ pa 4) (logand (ash val -32) #xFFFFFFFF)))
(defun put-u32s (base vals)
  (let ((off 0))
    (dolist (v vals)
      (w32 (+ base off) v)
      (incf off 4))))
(defun put-bytes-as-u32s (base bytes)
  (let ((off 0) (rem bytes))
    (loop while rem do
      (let ((w (logior (or (first rem) 0)
                       (ash (or (second rem) 0) 8)
                       (ash (or (third rem) 0) 16)
                       (ash (or (fourth rem) 0) 24))))
        (w32 (+ base off) w)
        (incf off 4)
        (setq rem (cddddr rem))))))
(defun read-vec4 (base)
  (list (r32 base) (r32 (+ base 4)) (r32 (+ base 8)) (r32 (+ base 12))))

;; ARM7TDMI helpers
(defconstant +arm-b-self+ #xEAFFFFFE)
(defun arm-ldr (rd rn off) (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off) (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))

;; AArch64 core encoders
(defun a64-wfi ()                 #xD503207F)
(defun a64-clrex ()               #xD5033F5F)
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-tlbi-vmalle1 ()        #xD508871F)
(defun a64-eret ()                #xD69F03E0)
(defun a64-msr-daifset (imm4)     (logior #xD50340DF (ash (logand imm4 #xF) 8)))
(defun a64-msr-daifclr (imm4)     (logior #xD50340FF (ash (logand imm4 #xF) 8)))
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-smc (imm16)            (logior #xD4000003 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)       (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-hs (off-words)       (logior #x54000002 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbz-w (rt off-w)       (logior #x34000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-sub-w-imm (rd rn im)   (logior #x51000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-and-w-3ff (rd rn)      (logior #x12002400 (ash rn 5) rd))
(defun a64-and-x (rd rn rm)       (logior #x8A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-x (rd rn rm)       (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-eor-x (rd rn rm)       (logior #xCA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-cmp-w (rn rm)          (logior #x6B00001F (ash rm 16) (ash rn 5)))
(defun a64-cmp-x (rn rm)          (logior #xEB00001F (ash rm 16) (ash rn 5)))
(defun a64-lsr-x-imm (rd rn sh)   (logior #xD340FC00 (ash (logand sh 63) 16) (ash rn 5) rd))
(defun a64-lsl-x-imm (rd rn sh)
  (let ((immr (logand (- 64 sh) 63))
        (imms (- 63 sh)))
    (logior #xD3400000 (ash immr 16) (ash imms 10) (ash rn 5) rd)))
(defun a64-ldrw (rt rn off)       (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldrx (rt rn off)       (logior #xF9400000 (ash (logand (ash off -3) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)       (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)        (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)     (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8)
          (ash (logand op2 7) 5) (logand rt 31)))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8)
          (ash (logand op2 7) 5) (logand rt 31)))

;; AdvSIMD / CRC32 / PMULL / AES / SHA-256 encoders (verified vs Slices 266-268)
(defun a64-ldr-q (rt rn off)      (logior #x3DC00000 (ash (logand (ash off -4) #xFFF) 10) (ash rn 5) rt))
(defun a64-str-q (rt rn off)      (logior #x3D800000 (ash (logand (ash off -4) #xFFF) 10) (ash rn 5) rt))
(defun a64-orr-v16b (rd rn rm)    (logior #x4EA01C00 (ash rm 16) (ash rn 5) rd))
(defun a64-mov-v16b (rd rn)       (a64-orr-v16b rd rn rn))
(defun a64-eor-v16b (rd rn rm)    (logior #x6E201C00 (ash rm 16) (ash rn 5) rd))
(defun a64-add-v4s (rd rn rm)     (logior #x4EA08400 (ash rm 16) (ash rn 5) rd))
(defun a64-crc32 (rd rn rm sz)    (logior #x1AC04000 (ash rm 16) (ash (logand sz 3) 10) (ash rn 5) rd))
(defun a64-crc32x (rd rn rm)      (logior #x9AC04C00 (ash rm 16) (ash rn 5) rd))
(defun a64-crc32c (rd rn rm sz)   (logior #x1AC05000 (ash rm 16) (ash (logand sz 3) 10) (ash rn 5) rd))
(defun a64-crc32cx (rd rn rm)     (logior #x9AC05C00 (ash rm 16) (ash rn 5) rd))
(defun a64-pmull-8b (rd rn rm)    (logior #x0E20E000 (ash rm 16) (ash rn 5) rd))
(defun a64-pmull2-8b (rd rn rm)   (logior #x4E20E000 (ash rm 16) (ash rn 5) rd))
(defun a64-pmull-1d (rd rn rm)    (logior #x0EE0E000 (ash rm 16) (ash rn 5) rd))
(defun a64-pmull2-1d (rd rn rm)   (logior #x4EE0E000 (ash rm 16) (ash rn 5) rd))
(defun a64-aese (rd rn)           (logior #x4E284800 (ash rn 5) rd))
(defun a64-aesd (rd rn)           (logior #x4E285800 (ash rn 5) rd))
(defun a64-aesmc (rd rn)          (logior #x4E286800 (ash rn 5) rd))
(defun a64-aesimc (rd rn)         (logior #x4E287800 (ash rn 5) rd))
(defun a64-sha256h (rd rn rm)     (logior #x5E004000 (ash rm 16) (ash rn 5) rd))
(defun a64-sha256h2 (rd rn rm)    (logior #x5E005000 (ash rm 16) (ash rn 5) rd))
(defun a64-sha256su0 (rd rn)      (logior #x5E282800 (ash rn 5) rd))
(defun a64-sha256su1 (rd rn rm)   (logior #x5E006000 (ash rm 16) (ash rn 5) rd))

;; AdvSIMD Permute / Table / FP-Convert / Reduction encoders (verified vs Slice 267)
(defun a64-tbl-16b (rd rn rm nregs)
  (logior #x4E000000 (ash rm 16) (ash (logand (1- nregs) 3) 13) (ash rn 5) rd))
(defun a64-tbx-16b (rd rn rm nregs)
  (logior #x4E001000 (ash rm 16) (ash (logand (1- nregs) 3) 13) (ash rn 5) rd))
(defun a64-ext-16b (rd rn rm imm4)
  (logior #x6E000000 (ash rm 16) (ash (logand imm4 #xF) 11) (ash rn 5) rd))
(defun a64-zip1 (rd rn rm sz)     (logior #x4E003800 (ash (logand sz 3) 22) (ash rm 16) (ash rn 5) rd))
(defun a64-zip2 (rd rn rm sz)     (logior #x4E007800 (ash (logand sz 3) 22) (ash rm 16) (ash rn 5) rd))
(defun a64-uzp1 (rd rn rm sz)     (logior #x4E001800 (ash (logand sz 3) 22) (ash rm 16) (ash rn 5) rd))
(defun a64-uzp2 (rd rn rm sz)     (logior #x4E005800 (ash (logand sz 3) 22) (ash rm 16) (ash rn 5) rd))
(defun a64-trn1 (rd rn rm sz)     (logior #x4E002800 (ash (logand sz 3) 22) (ash rm 16) (ash rn 5) rd))
(defun a64-trn2 (rd rn rm sz)     (logior #x4E006800 (ash (logand sz 3) 22) (ash rm 16) (ash rn 5) rd))
(defun a64-dup-gen-16b (rd rn imm5)
  (logior #x4E000C00 (ash (logand imm5 #x1F) 16) (ash rn 5) rd))
(defun a64-dup-elt-16b (rd rn imm5)
  (logior #x4E000400 (ash (logand imm5 #x1F) 16) (ash rn 5) rd))
(defun a64-ins-gen (rd rn imm5)
  (logior #x4E001C00 (ash (logand imm5 #x1F) 16) (ash rn 5) rd))
(defun a64-ins-elt (rd rn imm5 imm4)
  (logior #x6E000400 (ash (logand imm5 #x1F) 16) (ash (logand imm4 #xF) 11) (ash rn 5) rd))
(defun a64-umov-w (rd rn imm5)
  (logior #x0E003C00 (ash (logand imm5 #x1F) 16) (ash rn 5) rd))
(defun a64-smov-w (rd rn imm5)
  (logior #x0E002C00 (ash (logand imm5 #x1F) 16) (ash rn 5) rd))
(defun a64-scvtf-4s (rd rn)       (logior #x4E21D800 (ash rn 5) rd))
(defun a64-ucvtf-4s (rd rn)       (logior #x6E21D800 (ash rn 5) rd))
(defun a64-fcvtzs-4s (rd rn)      (logior #x4EA1B800 (ash rn 5) rd))
(defun a64-fcvtzu-4s (rd rn)      (logior #x6EA1B800 (ash rn 5) rd))
(defun a64-fcvtns-4s (rd rn)      (logior #x4E21A800 (ash rn 5) rd))
(defun a64-fcvtms-4s (rd rn)      (logior #x4E21B800 (ash rn 5) rd))
(defun a64-fcvtps-4s (rd rn)      (logior #x4EA1A800 (ash rn 5) rd))
(defun a64-faddp-4s (rd rn rm)    (logior #x6E20D400 (ash rm 16) (ash rn 5) rd))
(defun a64-addp-4s (rd rn rm)     (logior #x4EA0BC00 (ash rm 16) (ash rn 5) rd))
(defun a64-addv-4s (rd rn)        (logior #x4EB1B800 (ash rn 5) rd))
(defun a64-smaxv-4s (rd rn)       (logior #x4EB0A800 (ash rn 5) rd))
(defun a64-sminv-4s (rd rn)       (logior #x4EB1A800 (ash rn 5) rd))
(defun a64-umaxv-4s (rd rn)       (logior #x6EB0A800 (ash rn 5) rd))
(defun a64-uminv-4s (rd rn)       (logior #x6EB1A800 (ash rn 5) rd))

;; Emitter
(defvar *emit-pc* 0)
(defun emit-at (addr) (setq *emit-pc* addr))
(defun patch32 (addr insn) (w32 addr insn))
(defun emit (insn)
  (w32 *emit-pc* insn)
  (incf *emit-pc* 4))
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
(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (let ((loop *emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop *emit-pc*) -2)))))
(defun emit-lock-acquire (lock-addr-reg tmp-val-reg tmp-st-reg)
  (let ((loop *emit-pc*))
    (emit (a64-ldaxr-w tmp-val-reg lock-addr-reg))
    (emit (a64-cbnz-w tmp-val-reg (ash (- loop *emit-pc*) -2)))
    (emit-imm32 tmp-val-reg 1)
    (emit (a64-stlxr-w tmp-st-reg tmp-val-reg lock-addr-reg))
    (emit (a64-cbnz-w tmp-st-reg (ash (- loop *emit-pc*) -2)))))
(defun emit-bpmp-store-lit (addr-idx val-idx)
  (emit (arm-ldr 1 0 (* addr-idx 4)))
  (emit (arm-ldr 2 0 (* val-idx 4)))
  (emit (arm-str 2 1 0)))
(defun emit-bpmp-copy-reg (src-idx base-reg dst-off)
  (emit (arm-ldr 1 0 (* src-idx 4)))
  (emit (arm-ldr 2 1 0))
  (emit (arm-str 2 base-reg dst-off)))
(defun put-bpmp-lits (vals)
  (let ((addr +iram-lit+))
    (dolist (v vals)
      (w32 addr v)
      (incf addr 4))))
(defun emit-vec-branch (base off target)
  (let ((va (+ base off)))
    (w32 va (a64-b (ash (- target va) -2)))))
(defun emit-unexp-handler (addr el-tag)
  (emit-at addr)
  (emit-imm32 24 +shared+)
  (emit-imm32 26 (+ +shared+ +mb-unexp-cnt+))
  (emit-atomic-inc 26 27 28)
  (emit (a64-mrs 3 el-tag 5 2 0 25))
  (emit (a64-strw 25 24 +mb-unexp-esr+))
  (emit-imm32 25 el-tag)
  (emit (a64-strw 25 24 +mb-unexp-el+))
  (emit (a64-b 0)))

;; Seed Package2 crypto payload & keys + per-core NEON inputs
(defun seed-inputs ()
  ;; Package2 AES-128 FIPS-197 Appendix B plaintext & 11 round keys
  (put-u32s (+ +in-pkg2-base+ +in-aes-pt+) '(#xA8F64332 #x8D305A88 #xA2983131 #x340737E0))
  (put-u32s (+ +in-pkg2-base+ +in-aes-rk+)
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
  ;; Package2 SHA-256 initial state & "abc" block + K[0..7]
  (put-u32s (+ +in-pkg2-base+ +in-sha-h0+) '(#x6A09E667 #xBB67AE85 #x3C6EF372 #xA54FF53A))
  (put-u32s (+ +in-pkg2-base+ +in-sha-h1+) '(#x510E527F #x9B05688C #x1F83D9AB #x5BE0CD19))
  (put-u32s (+ +in-pkg2-base+ +in-sha-m0+) '(#x61626380 #x00000000 #x00000000 #x00000000))
  (put-u32s (+ +in-pkg2-base+ +in-sha-m1+) '(#x00000000 #x00000000 #x00000000 #x00000000))
  (put-u32s (+ +in-pkg2-base+ +in-sha-m2+) '(#x00000000 #x00000000 #x00000000 #x00000000))
  (put-u32s (+ +in-pkg2-base+ +in-sha-m3+) '(#x00000000 #x00000000 #x00000000 #x00000018))
  (put-u32s (+ +in-pkg2-base+ +in-sha-k0+) '(#x428A2F98 #x71374491 #xB5C0FBCF #xE9B5DBA5))
  (put-u32s (+ +in-pkg2-base+ +in-sha-k1+) '(#x3956C25B #x59F111F1 #x923F82A4 #xAB1C5ED5))
  ;; Package2 CRC32/CRC32C input (Slice 266 Core 0 vector)
  (put-u32s (+ +in-pkg2-base+ +in-crc+)
            (list #xA5000266 #x5A #xBEEF #xCAFEBABE
                  #x89ABCDEF #x01234567))
  ;; Package2 PMULL/PMULL2 inputs (Slice 266 vector)
  (put-u32s (+ +in-pkg2-base+ +in-pmull-a+) '(#xC3D2E1F0 #x8796A5B4 #x4B5A6978 #x0F1E2D3C))
  (put-u32s (+ +in-pkg2-base+ +in-pmull-b+) '(#xDDEEFF01 #x99AABBCC #x55667788 #x11223344))
  ;; Per-core NEON inputs (Slice 267 vectors)
  (let ((fp-a-tbl '((#x40200000 #xC0200000 #x3FE00000 #xBFA00000)
                    (#x40600000 #xC0600000 #x40300000 #xC0100000)
                    (#x40900000 #xC0900000 #x40700000 #xC0500000)
                    (#x40B00000 #xC0B00000 #x40980000 #xC0880000)))
        (fp-b-tbl '((#x3FA00000 #x40300000 #xBF000000 #x40900000)
                    (#x40100000 #x40300000 #xBF000000 #x40B00000)
                    (#x40500000 #x40300000 #xBF000000 #x40D00000)
                    (#x40880000 #x40300000 #xBF000000 #x40F00000))))
    (dotimes (c 4)
      (let ((base (+ +in-neon-base+ (* c #x100))))
        (put-u32s (+ base +in-v0+)
                  (list (logand (+ #x10203040 (* c #x01010101)) #xFFFFFFFF)
                        (logand (logxor #x55667788 (* c #x11002200)) #xFFFFFFFF)
                        (logand (+ #x9AABBCCD (* c #x00100101)) #xFFFFFFFF)
                        (logand (logxor #xDDEEFF00 (* c #x03050709)) #xFFFFFFFF)))
        (put-u32s (+ base +in-v1+)
                  (list (logand (+ #x01020304 (* c #x02020202)) #xFFFFFFFF)
                        (logand (+ #xA1B2C3D4 (* c #x01000100)) #xFFFFFFFF)
                        (logand (logxor #xF0E0D0C0 (* c #x01030507)) #xFFFFFFFF)
                        (logand (+ #x78563412 (* c #x10203040)) #xFFFFFFFF)))
        (put-bytes-as-u32s (+ base +in-idx1+)
                           (loop for i from 0 below 16 collect (logand (+ (* i 3) c) #x17)))
        (put-bytes-as-u32s (+ base +in-idx2+)
                           (loop for i from 0 below 16 collect (mod (+ (* i 5) c) 40)))
        (put-bytes-as-u32s (+ base +in-tbx-dst+)
                           (loop for i from 0 below 16 collect (logand (+ #xC0 i (* c 7)) #xFF)))
        (put-u32s (+ base +in-vmov+)
                  (list (logior #x00112233 (ash (+ #xB0 c) 24))
                        (+ #xE120 c)
                        #x44556677
                        #x8899AABB))
        (put-u32s (+ base +in-si+)
                  (list (logand (- -7 c) #xFFFFFFFF)
                        0
                        (+ 12 c)
                        (logand (- -100 c) #xFFFFFFFF)))
        (put-u32s (+ base +in-ui+)
                  (list #x80000000 (+ 100 c) 0 (+ 250000 c)))
        (put-u32s (+ base +in-fp-a+) (nth c fp-a-tbl))
        (put-u32s (+ base +in-fp-b+) (nth c fp-b-tbl))
        (put-u32s (+ base +in-red+)
                  (list (logand (- -10 c) #xFFFFFFFF)
                        (+ 55 (* c 3))
                        (+ #x80000100 c)
                        (+ 7 c)))
        (w32 (+ base +in-dup-w+) (logand (+ #x13579BDF (* c #x01010101)) #xFFFFFFFF))
        (w32 (+ base +in-ins-w+) (logand (logxor #xCAFEBABE (* c #x1111)) #xFFFFFFFF))))))

;; Stage-1 4 KiB identity page tables (GICD/GICC/PMC/FUSE Device #x707; EL1 #x703; EL0 #x743)
(defun build-page-tables ()
  (dolist (pg (list +pt-l1+ +pt-l2-dev+ +pt-l3-pmc+ +pt-l2-dram+ +pt-l3-d0+ +pt-l3-d1+ +pt-l3-gic+))
    (dotimes (i 1024)
      (w32 (+ pg (* i 4)) 0)))
  (w64 (+ +pt-l1+ (* 1 8)) (logior +pt-l2-dev+ +pte-table+))
  (w64 (+ +pt-l1+ (* 2 8)) (logior +pt-l2-dram+ +pte-table+))
  ;; Device: GICD (#x50041000) & GICC (#x50042000) -> L1[1], L2[128], L3[65/66]
  (w64 (+ +pt-l2-dev+ (* 128 8)) (logior +pt-l3-gic+ +pte-table+))
  (w64 (+ +pt-l3-gic+ (* 65 8))  (logior +gicd+ +pte-el1-dev+))
  (w64 (+ +pt-l3-gic+ (* 66 8))  (logior +gicc+ +pte-el1-dev+))
  ;; Device: PMC (#x7000E000) & FUSE (#x7000F000) -> L1[1], L2[384], L3[14/15]
  (w64 (+ +pt-l2-dev+ (* 384 8)) (logior +pt-l3-pmc+ +pte-table+))
  (w64 (+ +pt-l3-pmc+ (* 14 8))  (logior #x7000E000 +pte-el1-dev+))
  (w64 (+ +pt-l3-pmc+ (* 15 8))  (logior #x7000F000 +pte-el1-dev+))
  ;; DRAM L2
  (w64 (+ +pt-l2-dram+ (* 0 8)) (logior +pt-l3-d0+ +pte-table+))
  (w64 (+ +pt-l2-dram+ (* 1 8)) (logior +pt-l3-d1+ +pte-table+))
  ;; L3 d0: AP=00 (#x703) everywhere except +shared+ (#x20) and +tls-base+ (#x21) = AP=01 (#x743)
  (dotimes (i 512)
    (w64 (+ +pt-l3-d0+ (* i 8)) (logior (+ #x80000000 (ash i 12)) +pte-el1-rw+)))
  (w64 (+ +pt-l3-d0+ (* #x20 8)) (logior +shared+ +pte-el0-rw+))
  (w64 (+ +pt-l3-d0+ (* #x21 8)) (logior +tls-base+ +pte-el0-rw+))
  ;; L3 d1: AP=01 (#x743) everywhere for EL0 code and stacks
  (dotimes (i 512)
    (w64 (+ +pt-l3-d1+ (* i 8)) (logior (+ #x80200000 (ash i 12)) +pte-el0-rw+))))

;; Stage 1: BPMP ARM7TDMI Package1 loader in IRAM
(defun emit-bpmp-program ()
  (put-bpmp-lits (list +iram-mbox+                      ; 0: +iram-mbox+
                       (+ +fuse+ #x000)                 ; 1: FUSE_FUSECTRL
                       (+ +fuse+ #x110)                 ; 2: FUSE_SKU_INFO
                       (+ +fuse+ #x1D8)                 ; 3: FUSE_RESERVED_ODM4
                       +pkg1-magic+                     ; 4: "PKG1"
                       +pkg2-magic+                     ; 5: "PKG2"
                       +boot-seed+                      ; 6: boot seed
                       (+ +pmc+ #x050)                  ; 7: PMC_SCRATCH0
                       (+ +flow+ #x40)                  ; 8: FLOW_CTLR_RAM_REPAIR
                       1                                ; 9: 1
                       +pmc-toggle+                     ; 10: PMC_PWRGATE_TOGGLE
                       #x100                            ; 11: CRAIL (0)
                       #x10F                            ; 12: C0NC (15)
                       #x10E                            ; 13: CE0 (14)
                       (+ +sb+ #x30)                    ; 14: SB_AA64_RESET_LOW
                       (logior +tzram+ 1)               ; 15: TZRAM | 1
                       (+ +sb+ #x34)                    ; 16: SB_AA64_RESET_HIGH
                       0                                ; 17: 0
                       (+ +car+ #x454)                  ; 18: RST_CPUG_CMPLX_CLR
                       (logior 1 (ash 1 16) (ash 1 29)) ; 19: release Core 0
                       (+ +flow+ #x04)                  ; 20: FLOW_CTLR_HALT_COP_EVENTS
                       #x40000000))                     ; 21: HALT mode 2
  (emit-at +iram-code+)
  ;; R0 = +iram-lit+ (#x40010800), R4 = +iram-mbox+ (#x4001F000)
  (emit #xE3A00101)
  (emit #xE3800801)
  (emit #xE3800C08)
  (emit (arm-ldr 4 0 (* 0 4)))
  ;; Read Tegra X1 FUSE registers into IRAM Package1 mailbox
  (emit-bpmp-copy-reg 1 4 #x00)                         ; mbox[0x00] = FUSE_FUSECTRL
  (emit-bpmp-copy-reg 2 4 #x04)                         ; mbox[0x04] = FUSE_SKU_INFO
  (emit-bpmp-copy-reg 3 4 #x08)                         ; mbox[0x08] = FUSE_RESERVED_ODM4
  ;; Write Package1/Package2 boot descriptor + boot seed
  (emit (arm-ldr 2 0 (* 4 4))) (emit (arm-str 2 4 #x0C)) ; mbox[0x0C] = "PKG1"
  (emit (arm-ldr 2 0 (* 5 4))) (emit (arm-str 2 4 #x10)) ; mbox[0x10] = "PKG2"
  (emit (arm-ldr 2 0 (* 6 4))) (emit (arm-str 2 4 #x14)) ; mbox[0x14] = boot seed
  (emit-bpmp-store-lit 7 6)                              ; PMC_SCRATCH0 = boot seed
  ;; Power up CCPLEX Core 0 and halt BPMP
  (emit-bpmp-store-lit 8 9)
  (emit-bpmp-store-lit 10 11)
  (emit-bpmp-store-lit 10 12)
  (emit-bpmp-store-lit 10 13)
  (emit-bpmp-store-lit 14 15)
  (emit-bpmp-store-lit 16 17)
  (emit-bpmp-store-lit 18 19)
  (emit-bpmp-store-lit 20 21)
  (emit +arm-b-self+))

;; Stage 2a: 4-Core CCPLEX Exosphere EL3 Secure Monitor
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
  (emit (a64-msr 3 6 1 1 2 9))                          ; CPTR_EL3 = 0 (enable FP/Crypto)
  (emit-imm32 9 +scr-el3-ns+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3 = #x505
  (emit (a64-isb))

  ;; Per-core banked GICv2 Group 1 NS setup
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))                           ; GICD_IGROUPR0 = Group 1 NS
  (emit-imm32 10 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 10 #x004))                          ; GICC_PMR = 0xFF
  (emit-imm32 9 3)
  (emit (a64-strw 9 10 #x000))                          ; GICC_CTLR = EnableGrp0 | EnableGrp1

  ;; Core 0 verifies Package2 (AES-128 + SHA-256 + CRC32/CRC32C + PMULL/PMULL2) BEFORE waking Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    ;; Enable GICD globally
    (emit-imm32 9 +all+)
    (emit (a64-strw 9 8 #x084))                         ; GICD_IGROUPR1 = Group 1 NS
    (emit-imm32 9 3)
    (emit (a64-strw 9 8 #x000))                         ; GICD_CTLR = 3
    ;; Read Package1/Package2 mailbox from IRAM into shared DRAM
    (emit-imm32 22 +iram-mbox+)
    (emit (a64-ldrw 9 22 #x04)) (emit (a64-strw 9 20 +mb-fuse-sku+))
    (emit (a64-ldrw 9 22 #x0C)) (emit (a64-strw 9 20 +mb-pkg1-magic+))
    (emit (a64-ldrw 9 22 #x10)) (emit (a64-strw 9 20 +mb-pkg2-magic+))
    (emit (a64-ldrw 9 22 #x14)) (emit (a64-strw 9 20 +mb-boot-seed+))
    ;; X23 = +in-pkg2-base+, X24 = +pkg2-res+
    (emit-imm32 23 +in-pkg2-base+)
    (emit-imm32 24 +pkg2-res+)
    ;; 1) CRC32B/H/W/X & CRC32CB/H/W/X
    (emit (a64-ldrw 10 23 (+ +in-crc+ #x00)))
    (emit (a64-ldrw 11 23 (+ +in-crc+ #x04)))
    (emit (a64-ldrw 12 23 (+ +in-crc+ #x08)))
    (emit (a64-ldrw 13 23 (+ +in-crc+ #x0C)))
    (emit (a64-ldrx 14 23 (+ +in-crc+ #x10)))
    (emit (a64-crc32 15 10 11 0))  (emit (a64-strw 15 24 (+ +p2-crc32+ 0)))
    (emit (a64-crc32 15 15 12 1))  (emit (a64-strw 15 24 (+ +p2-crc32+ 4)))
    (emit (a64-crc32 15 15 13 2))  (emit (a64-strw 15 24 (+ +p2-crc32+ 8)))
    (emit (a64-crc32x 15 15 14))   (emit (a64-strw 15 24 (+ +p2-crc32+ 12)))
    (emit (a64-crc32c 15 10 11 0)) (emit (a64-strw 15 24 (+ +p2-crc32c+ 0)))
    (emit (a64-crc32c 15 15 12 1)) (emit (a64-strw 15 24 (+ +p2-crc32c+ 4)))
    (emit (a64-crc32c 15 15 13 2)) (emit (a64-strw 15 24 (+ +p2-crc32c+ 8)))
    (emit (a64-crc32cx 15 15 14))  (emit (a64-strw 15 24 (+ +p2-crc32c+ 12)))
    ;; 2) PMULL / PMULL2 (8B->8H, 16B->8H, 1D->1Q, 2D->1Q)
    (emit (a64-ldr-q 0 23 +in-pmull-a+))
    (emit (a64-ldr-q 1 23 +in-pmull-b+))
    (emit (a64-pmull-8b 2 0 1))    (emit (a64-str-q 2 24 +p2-pmull-8b+))
    (emit (a64-pmull2-8b 3 0 1))   (emit (a64-str-q 3 24 +p2-pmull2-8b+))
    (emit (a64-pmull-1d 4 0 1))    (emit (a64-str-q 4 24 +p2-pmull-1d+))
    (emit (a64-pmull2-1d 5 0 1))   (emit (a64-str-q 5 24 +p2-pmull2-1d+))
    ;; 3) AES-128 encrypt (AESE/AESMC) + decrypt (AESD/AESIMC)
    (emit (a64-ldr-q 0 23 +in-aes-pt+))
    (dotimes (r 9)
      (emit (a64-ldr-q 1 23 (+ +in-aes-rk+ (* r 16))))
      (emit (a64-aese 0 1))
      (emit (a64-aesmc 0 0)))
    (emit (a64-ldr-q 1 23 (+ +in-aes-rk+ (* 9 16))))
    (emit (a64-aese 0 1))
    (emit (a64-ldr-q 1 23 (+ +in-aes-rk+ (* 10 16))))
    (emit (a64-eor-v16b 0 0 1))
    (emit (a64-str-q 0 24 +p2-aes-ct+))
    (emit (a64-ldr-q 1 23 (+ +in-aes-rk+ (* 10 16))))
    (emit (a64-aesd 0 1))
    (emit (a64-aesimc 0 0))
    (loop for r from 9 downto 2 do
      (emit (a64-ldr-q 1 23 (+ +in-aes-rk+ (* r 16))))
      (emit (a64-aesimc 1 1))
      (emit (a64-aesd 0 1))
      (emit (a64-aesimc 0 0)))
    (emit (a64-ldr-q 1 23 (+ +in-aes-rk+ (* 1 16))))
    (emit (a64-aesimc 1 1))
    (emit (a64-aesd 0 1))
    (emit (a64-ldr-q 1 23 (+ +in-aes-rk+ 0)))
    (emit (a64-eor-v16b 0 0 1))
    (emit (a64-str-q 0 24 +p2-aes-pt+))
    ;; 4) SHA-256 (SHA256H / SHA256H2 / SHA256SU0 / SHA256SU1)
    (emit (a64-ldr-q 0 23 +in-sha-h0+))
    (emit (a64-ldr-q 1 23 +in-sha-h1+))
    (emit (a64-ldr-q 2 23 +in-sha-m0+))
    (emit (a64-ldr-q 3 23 +in-sha-m1+))
    (emit (a64-ldr-q 4 23 +in-sha-m2+))
    (emit (a64-ldr-q 5 23 +in-sha-m3+))
    (emit (a64-ldr-q 6 23 +in-sha-k0+))
    (emit (a64-ldr-q 7 23 +in-sha-k1+))
    (emit (a64-add-v4s 8 2 6))
    (emit (a64-mov-v16b 9 0))
    (emit (a64-sha256h 0 1 8))
    (emit (a64-sha256h2 1 9 8))
    (emit (a64-mov-v16b 10 2))
    (emit (a64-sha256su0 10 3))
    (emit (a64-sha256su1 10 4 5))
    (emit (a64-str-q 10 24 +p2-sha-wn+))
    (emit (a64-add-v4s 8 10 7))
    (emit (a64-mov-v16b 9 0))
    (emit (a64-sha256h 0 1 8))
    (emit (a64-sha256h2 1 9 8))
    (emit (a64-str-q 0 24 +p2-sha-s0+))
    (emit (a64-str-q 1 24 +p2-sha-s1+))
    ;; Mark Package2 verified in PMC_SCRATCH1 & mailbox
    (emit-imm32 11 +pmc+)
    (emit-imm32 9 +pkg2-ok-mark+) (emit (a64-strw 9 11 #x054)) ; PMC_SCRATCH1
    (emit-imm32 9 1)              (emit (a64-strw 9 20 +mb-pkg2-ok+))
    ;; Release secondary cores 1..3 via PMC powergate (CE1/CE2/CE3 = #x109/#x10A/#x10B) + SB + CAR
    (emit-imm32 11 +pmc-toggle+)
    (emit-imm32 9 #x109) (emit (a64-strw 9 11 0))
    (emit-imm32 9 #x10A) (emit (a64-strw 9 11 0))
    (emit-imm32 9 #x10B) (emit (a64-strw 9 11 0))
    (emit-imm32 11 (+ +sb+ #x30))
    (emit-imm32 9 +tzram+) (emit (a64-strw 9 11 0))
    (emit-imm32 9 0)       (emit (a64-strw 9 11 4))
    (emit-imm32 11 (+ +car+ #x454))
    (emit-imm32 9 +rel-sec-mask+) (emit (a64-strw 9 11 0))
    (emit (a64-dsb-ish))
    (patch32 b-sec (a64-b-ne (ash (- *emit-pc* b-sec) -2))))

  ;; Drop EL3 -> NS EL2h
  (emit-imm32 9 #x3C9)
  (emit (a64-msr 3 6 4 0 0 9))
  (emit-imm32 9 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 9))
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL3 vectors
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el3+ off +el3-unexp+))
  (emit-vec-branch +vbar-el3+ #x400 +el3-sync+)
  (emit-unexp-handler +el3-unexp+ 6)

  ;; Exosphere EL3 Lower-EL AArch64 Sync handler (SMC #0 dispatcher)
  (emit-at +el3-sync+)
  (emit (a64-mrs 3 6 5 2 0 25))                         ; ESR_EL3
  (emit (a64-lsr-x-imm 26 25 26))                       ; EC
  (emit (a64-cmp-w-imm 26 #x17))                        ; SMC64
  (let ((b-bad-ec *emit-pc*)) (emit 0)
    (emit-imm32 23 #xFFFF)
    (emit (a64-and-x 26 25 23))                         ; imm16
    (emit (a64-cmp-w-imm 26 0))                         ; SMC #0
    (let ((b-bad-imm *emit-pc*)) (emit 0)
      (emit (a64-mrs 3 0 0 0 5 24))                     ; X24 = core_id
      (emit (a64-and-w-3 24 24))
      ;; 1) SmcGetConfig (#xC3000001)
      (emit-imm32 27 +smc-get-cfg+)
      (emit (a64-cmp-x 0 27))
      (let ((b-not-cfg *emit-pc*)) (emit 0)
        (emit-imm32 1 +cfg-base+)
        (emit (a64-orr-x 1 1 24))
        (emit-imm32 0 0)
        (emit (a64-eret))
        (patch32 b-not-cfg (a64-b-ne (ash (- *emit-pc* b-not-cfg) -2))))
      ;; 2) SmcGenerateRandomBytes (#xC3000004)
      (emit-imm32 27 +smc-gen-rng+)
      (emit (a64-cmp-x 0 27))
      (let ((b-not-rng *emit-pc*)) (emit 0)
        (emit-imm32 1 +rng-base+)
        (emit (a64-lsl-x-imm 28 24 4))
        (emit (a64-add-x-lsl 27 24 28 0))
        (emit (a64-lsl-x-imm 28 24 8))
        (emit (a64-add-x-lsl 27 27 28 0))
        (emit (a64-lsl-x-imm 28 24 12))
        (emit (a64-add-x-lsl 27 27 28 0))
        (emit (a64-eor-x 1 1 27))
        (emit-imm32 0 0)
        (emit (a64-eret))
        (patch32 b-not-rng (a64-b-ne (ash (- *emit-pc* b-not-rng) -2))))
      ;; 3) SmcReadWriteRegister (#xC3000006)
      (emit-imm32 27 +smc-rw-reg+)
      (emit (a64-cmp-x 0 27))
      (let ((b-not-rw *emit-pc*)) (emit 0)
        (emit-imm32 28 +pmc+)
        (emit (a64-ldrw 1 28 #x050))                    ; PMC_SCRATCH0 (#xB2700004)
        (emit (a64-eor-x 1 1 24))
        (emit-imm32 0 0)
        (emit (a64-eret))
        (patch32 b-not-rw (a64-b-ne (ash (- *emit-pc* b-not-rw) -2))))
      (emit (a64-b (ash (- +el3-unexp+ *emit-pc*) -2)))
      (patch32 b-bad-imm (a64-b-ne (ash (- +el3-unexp+ b-bad-imm) -2))))
    (patch32 b-bad-ec (a64-b-ne (ash (- +el3-unexp+ b-bad-ec) -2)))))

;; Stage 2b: 4-Core NS EL2 -> NS EL1h
(defun emit-ccplex-el2 ()
  (emit-at +el2-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp2-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el2-cur+))                   ; CurrentEL = 8
  (emit-imm32 9 +vbar-el2+)
  (emit (a64-msr 3 4 12 0 0 9))
  (emit-imm32 9 #x80000000)                             ; HCR_EL2.RW = 1
  (emit (a64-msr 3 4 1 1 0 9))
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2 = 0
  (emit (a64-isb))
  (emit-imm32 9 #x3C5)                                  ; EL1h, DAIF masked
  (emit (a64-msr 3 4 4 0 0 9))
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))
  (emit (a64-isb))
  (emit (a64-eret))

  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el2+ off +el2-unexp+))
  (emit-unexp-handler +el2-unexp+ 4))

;; Stage 2d: 4-Core EL0t (NO MPIDR_EL1 read in EL0! core_id in X0, res_ptr in X1)
(defun emit-ccplex-el0 ()
  (emit-at +el0-entry+)
  (emit (a64-add-x-imm 19 0 0))                         ; X19 = core_id
  (emit (a64-add-x-imm 20 1 0))                         ; X20 = +res-base+ + core_id * #x100
  ;; Read per-core TLS pointer via TPIDRRO_EL0
  (emit (a64-mrs 3 3 13 0 3 21))                        ; X21 = TPIDRRO_EL0
  (emit (a64-strw 21 20 +rec-tls-ptr+))

  ;; Core 0 skips IPC client request (it ran as the IPC server in EL1h)
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-core0 *emit-pc*))
    (emit 0)
    (emit-imm32 2 +sfci-magic+)
    (emit (a64-strw 2 21 +tls-magic+))
    (emit-imm32 2 +ipc-cmd-base+)
    (emit (a64-add-x-lsl 2 2 19 0))                     ; cmd_id = #x100 + core_id
    (emit (a64-strw 2 21 +tls-cmd-res+))
    (emit-imm32 2 +ipc-arg-base+)
    (emit (a64-orr-x 2 2 19))                           ; arg = #xCAFE0000 | core_id
    (emit (a64-strw 2 21 +tls-arg-val+))
    (emit (a64-dsb-ish))
    ;; SVC #0x21 (SendSyncRequest)
    (emit (a64-svc +svc-sendsync+))
    (emit (a64-strw 0 20 +rec-svc-st+))
    ;; Read CMIF/SFCO reply from TLS buffer
    (emit (a64-ldrw 2 21 +tls-magic+))
    (emit (a64-strw 2 20 +rec-sfco-magic+))
    (emit (a64-ldrw 2 21 +tls-cmd-res+))
    (emit (a64-strw 2 20 +rec-sfco-res+))
    (emit (a64-ldrw 2 21 +tls-arg-val+))
    (emit (a64-strw 2 20 +rec-sfco-val+))
    (patch32 b-core0 (a64-b-eq (ash (- *emit-pc* b-core0) -2))))

  ;; All 4 cores: EL0t CLREX verification (LDAXR -> CLREX -> STLXR must fail with status 1)
  (emit-imm32 4 (+ +shared+ +mb-clrex-scratch+))
  (emit (a64-ldaxr-w 2 4))
  (emit (a64-clrex))
  (emit-imm32 5 #x55AA)
  (emit (a64-stlxr-w 3 5 4))
  (emit (a64-strw 3 20 +rec-clrex-st+))

  ;; All 4 cores: 16 iterations of LDAXR/STLXR atomic increment on shared futex counter (4x16=64)
  (emit-imm32 4 (+ +shared+ +mb-futex-cnt+))
  (emit-imm32 7 +futex-iters+)
  (let ((loop *emit-pc*))
    (emit-atomic-inc 4 5 6)
    (emit (a64-sub-w-imm 7 7 1))
    (emit (a64-cbnz-w 7 (ash (- loop *emit-pc*) -2))))

  ;; Completion record + SVC #0x07 (ExitProcess)
  (emit-imm32 9 +done-magic+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-strw 9 20 +rec-magic+))
  (emit (a64-strw 19 20 +rec-core-id+))
  (emit (a64-svc +svc-exit+))
  (emit (a64-b 0)))

;; Stage 2c: 4-Core Horizon EL1 Kernel (MMU + Exosphere SMCs + NEON + TPIDRRO_EL0 + IPC Server)
(defun emit-ccplex-el1 ()
  (emit-at +el1-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp1-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 0 +sp0-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-msr 3 0 4 1 0 0))                          ; SP_EL0
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el1-cur+))                   ; CurrentEL = 4
  (emit-imm32 9 +vbar-el1+)
  (emit (a64-msr 3 0 12 0 0 9))                         ; VBAR_EL1
  ;; Enable FP/SIMD
  (emit-imm32 9 +cpacr-fpen+)
  (emit (a64-msr 3 0 1 0 2 9))
  (emit (a64-isb))
  (emit (a64-mrs 3 0 1 0 2 9))
  (emit (a64-strw 9 21 +mb-cpacr-el1+))
  ;; Enable banked SGIs 0..15 in GICD_ISENABLER0
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +sgi-en-all+)
  (emit (a64-strw 9 8 #x100))
  (emit (a64-dsb-ish))

  ;; Enable Stage-1 L3 Identity MMU
  (emit-imm64 9 +mair-val+)
  (emit (a64-msr 3 0 10 2 0 9))
  (emit-imm64 9 +tcr-val+)
  (emit (a64-msr 3 0 2 0 2 9))
  (emit-imm32 9 +pt-l1+)
  (emit (a64-msr 3 0 2 0 0 9))
  (emit (a64-tlbi-vmalle1))
  (emit (a64-dsb-ish))
  (emit (a64-isb))
  (emit-imm32 9 +sctlr-on+)
  (emit (a64-msr 3 0 1 0 0 9))
  (emit (a64-isb))

  ;; Call all 3 Exosphere EL3 SMCs from EL1h
  (emit-imm32 0 +smc-get-cfg+)
  (emit (a64-smc 0))
  (emit (a64-strw 0 21 +mb-smc1-st+))
  (emit (a64-strw 1 21 +mb-smc1-val+))
  (emit-imm32 0 +smc-gen-rng+)
  (emit (a64-smc 0))
  (emit (a64-strw 0 21 +mb-smc4-st+))
  (emit (a64-strw 1 21 +mb-smc4-val+))
  (emit-imm32 0 +smc-rw-reg+)
  (emit (a64-smc 0))
  (emit (a64-strw 0 21 +mb-smc6-st+))
  (emit (a64-strw 1 21 +mb-smc6-val+))

  ;; Per-core NEON permute / FP-convert / reduction suite (Slice 267)
  (emit-imm32 22 +neon-res-base+)
  (emit (a64-add-x-lsl 22 22 19 8))
  (emit-imm32 23 +in-neon-base+)
  (emit (a64-add-x-lsl 23 23 19 8))
  (emit (a64-ldr-q 0 23 +in-v0+))
  (emit (a64-ldr-q 1 23 +in-v1+))
  (emit (a64-ldr-q 2 23 +in-idx1+))
  (emit (a64-ldr-q 3 23 +in-idx2+))
  (emit (a64-ldr-q 4 23 +in-tbx-dst+))
  (emit (a64-ldr-q 5 23 +in-si+))
  (emit (a64-ldr-q 6 23 +in-ui+))
  (emit (a64-ldr-q 7 23 +in-fp-a+))
  (emit (a64-ldr-q 8 23 +in-fp-b+))
  (emit (a64-ldr-q 9 23 +in-red+))

  (emit (a64-tbl-16b 10 0 2 1))  (emit (a64-str-q 10 22 +out-tbl1+))
  (emit (a64-tbl-16b 11 0 3 2))  (emit (a64-str-q 11 22 +out-tbl2+))
  (emit (a64-tbx-16b 4 0 2 1))   (emit (a64-str-q 4 22 +out-tbx1+))
  (emit (a64-ext-16b 12 0 1 5))  (emit (a64-str-q 12 22 +out-ext5+))

  (emit (a64-eor-v16b 13 13 13))
  (dolist (op (list #'a64-zip1 #'a64-zip2 #'a64-uzp1 #'a64-uzp2 #'a64-trn1 #'a64-trn2))
    (emit (funcall op 14 0 1 2))
    (emit (a64-add-v4s 13 13 13))
    (emit (a64-eor-v16b 13 13 14)))
  (emit (a64-str-q 13 22 +out-perm4s+))

  (emit (a64-eor-v16b 13 13 13))
  (dolist (op (list #'a64-zip1 #'a64-zip2 #'a64-uzp1 #'a64-uzp2 #'a64-trn1 #'a64-trn2))
    (emit (funcall op 14 0 1 1))
    (emit (a64-add-v4s 13 13 13))
    (emit (a64-eor-v16b 13 13 14)))
  (emit (a64-str-q 13 22 +out-perm8h+))

  (emit (a64-ldrw 10 23 +in-dup-w+))
  (emit (a64-ldrw 11 23 +in-ins-w+))
  (emit (a64-dup-gen-16b 15 10 #b00100))
  (emit (a64-ins-gen 15 11 #b01100))
  (emit (a64-ins-elt 15 1 #b11100 #b0000))
  (emit (a64-str-q 15 22 +out-dup-ins+))

  (emit (a64-dup-gen-16b 16 10 #b00001))
  (emit (a64-dup-elt-16b 17 0 #b10100))
  (emit (a64-add-v4s 16 16 16))
  (emit (a64-eor-v16b 16 16 17))
  (emit (a64-str-q 16 22 +out-dup-b-elt+))

  (emit (a64-ldr-q 18 23 +in-vmov+))
  (emit (a64-umov-w 12 18 #b00111))
  (emit (a64-smov-w 13 18 #b00111))
  (emit (a64-umov-w 14 18 #b01010))
  (emit (a64-smov-w 15 18 #b01010))
  (emit (a64-strw 12 22 (+ +out-umov-smov+ 0)))
  (emit (a64-strw 13 22 (+ +out-umov-smov+ 4)))
  (emit (a64-strw 14 22 (+ +out-umov-smov+ 8)))
  (emit (a64-strw 15 22 (+ +out-umov-smov+ 12)))

  (emit (a64-scvtf-4s 19 5))   (emit (a64-str-q 19 22 +out-scvtf+))
  (emit (a64-ucvtf-4s 20 6))   (emit (a64-str-q 20 22 +out-ucvtf+))
  (emit (a64-fcvtzs-4s 21 7))
  (emit (a64-fcvtzu-4s 22 7))
  (emit (a64-add-v4s 21 21 21))
  (emit (a64-eor-v16b 21 21 22))
  (emit (a64-str-q 21 22 +out-fcvtz+))

  (emit (a64-fcvtns-4s 23 7))
  (emit (a64-fcvtms-4s 24 7))
  (emit (a64-fcvtps-4s 25 7))
  (emit (a64-add-v4s 23 23 23))
  (emit (a64-eor-v16b 23 23 24))
  (emit (a64-add-v4s 23 23 25))
  (emit (a64-str-q 23 22 +out-fcvtnmp+))

  (emit (a64-faddp-4s 26 7 8)) (emit (a64-str-q 26 22 +out-faddp+))
  (emit (a64-addp-4s 27 0 1))  (emit (a64-str-q 27 22 +out-addp+))
  (emit (a64-addv-4s 28 0))
  (emit (a64-umov-w 12 28 #b00100))
  (emit (a64-strw 12 21 +mb-addv-4s+))
  (emit (a64-smaxv-4s 28 9))   (emit (a64-umov-w 12 28 #b00100)) (emit (a64-strw 12 22 (+ +out-red+ 0)))
  (emit (a64-sminv-4s 28 9))   (emit (a64-umov-w 12 28 #b00100)) (emit (a64-strw 12 22 (+ +out-red+ 4)))
  (emit (a64-umaxv-4s 28 9))   (emit (a64-umov-w 12 28 #b00100)) (emit (a64-strw 12 22 (+ +out-red+ 8)))
  (emit (a64-uminv-4s 28 9))   (emit (a64-umov-w 12 28 #b00100)) (emit (a64-strw 12 22 (+ +out-red+ 12)))

  ;; Set per-core TPIDRRO_EL0 = +tls-base+ + core_id * #x200
  (emit-imm32 9 +tls-base+)
  (emit (a64-add-x-lsl 9 9 19 9))
  (emit (a64-msr 3 3 13 0 3 9))                         ; TPIDRRO_EL0
  (emit (a64-mrs 3 3 13 0 3 9))
  (emit (a64-strw 9 21 +mb-el1-tls+))

  ;; Core 0 acts as Horizon IPC Server in EL1h (uses X19..X23 + X0..X8; IRQ uses X10..X15)
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-client *emit-pc*))
    (emit 0)
    (emit-imm32 21 +tls-base+)
    (emit-imm32 22 0)                                   ; processed count (0..3)
    (emit-imm32 23 0)                                   ; ring_tail (0..3)
    (emit (a64-msr-daifclr 2))                          ; unmask IRQs for SGI #3 wake
    (let ((srv-loop *emit-pc*))
      (let ((drain-loop *emit-pc*))
        (emit (a64-ldrw 0 20 +mb-ring-head+))
        (emit (a64-cmp-w 23 0))
        (let ((b-empty *emit-pc*))
          (emit 0)
          (emit (a64-add-x-imm 1 20 +mb-ring-buf+))
          (emit (a64-add-x-lsl 1 1 23 2))
          (emit (a64-ldrw 2 1 0))
          (emit (a64-add-w-imm 23 23 1))
          (emit (a64-strw 23 20 +mb-ring-tail+))
          (emit (a64-add-x-lsl 3 21 2 9))
          (emit (a64-ldrw 4 3 +tls-magic+))
          (emit (a64-ldrw 5 3 +tls-cmd-res+))
          (emit (a64-ldrw 6 3 +tls-arg-val+))
          (emit-imm32 7 +sfci-magic+)
          (emit (a64-cmp-w 4 7))
          (let ((b-bad *emit-pc*))
            (emit 0)
            (emit-imm32 7 +sfco-magic+)
            (emit (a64-strw 7 3 +tls-magic+))
            (emit-imm32 7 0)
            (emit (a64-strw 7 3 +tls-cmd-res+))
            (emit-imm32 7 +ipc-xor-key+)
            (emit (a64-eor-x 7 6 7))
            (emit (a64-strw 7 3 +tls-arg-val+))
            (emit (a64-add-x-lsl 8 20 2 2))
            (emit (a64-strw 5 8 +mb-srv-cmd+))
            (emit (a64-strw 7 8 +mb-srv-reply+))
            (emit (a64-dsb-ish))
            (emit-imm32 7 1)
            (emit (a64-strw 7 8 +mb-reply-ready+))
            (emit (a64-add-w-imm 22 22 1))
            (emit (a64-strw 22 20 +mb-ipc-processed+))
            (emit (a64-b (ash (- drain-loop *emit-pc*) -2)))
            (patch32 b-bad (a64-b-ne (ash (- +el1-unexp+ b-bad) -2))))
          (patch32 b-empty (a64-b-hs (ash (- *emit-pc* b-empty) -2))))
        (emit (a64-cmp-w-imm 22 3))
        (let ((b-done *emit-pc*))
          (emit 0)
          (emit (a64-wfi))
          (emit (a64-b (ash (- srv-loop *emit-pc*) -2)))
          (patch32 b-done (a64-b-hs (ash (- *emit-pc* b-done) -2))))))
    (emit (a64-msr-daifset 2))
    (patch32 b-client (a64-b-ne (ash (- *emit-pc* b-client) -2))))

  ;; Drop EL1h -> EL0t with X0 = core_id, X1 = +res-base+ + core_id * #x100
  (emit (a64-add-x-imm 0 19 0))
  (emit-imm32 1 +res-base+)
  (emit (a64-add-x-lsl 1 1 19 8))
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = EL0t
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))                          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL1 vectors
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x300 #x380 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x280 +el1-irq+)
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)
  (emit-unexp-handler +el1-unexp+ 0)

  ;; EL1h IRQ handler (Core 0 SGI #3 wake; uses X10..X15 only)
  (emit-at +el1-irq+)
  (emit-imm32 11 +shared+)
  (emit-imm32 13 +gicc+)
  (emit (a64-ldrw 14 13 #x00C))                         ; GICC_IAR
  (emit (a64-and-w-3ff 15 14))
  (emit (a64-cmp-w-imm 15 3))
  (let ((b-unexp-irq *emit-pc*))
    (emit 0)
    (emit (a64-strw 14 11 +mb-sgi-last-iar+))
    (emit (a64-ldrw 15 11 +mb-sgi-cnt+))
    (emit (a64-add-w-imm 15 15 1))
    (emit (a64-strw 15 11 +mb-sgi-cnt+))
    (let ((b-eoi *emit-pc*))
      (emit 0)
      (patch32 b-unexp-irq (a64-b-ne (ash (- *emit-pc* b-unexp-irq) -2)))
      (emit (a64-strw 14 11 +mb-unexp-iar+))
      (emit (a64-ldrw 15 11 +mb-unexp-iar-cnt+))
      (emit (a64-add-w-imm 15 15 1))
      (emit (a64-strw 15 11 +mb-unexp-iar-cnt+))
      (patch32 b-eoi (a64-b (ash (- *emit-pc* b-eoi) -2)))))
  (emit (a64-strw 14 13 #x010))                         ; GICC_EOIR
  (emit (a64-dsb-ish))
  (emit (a64-isb))
  (emit (a64-eret))

  ;; Horizon EL1 SVC Dispatcher (uses X23..X29 only; preserves EL0t X19..X22)
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 0 0 5 24))
  (emit (a64-and-w-3 24 24))
  (emit-imm32 25 +shared+)
  (emit (a64-add-x-lsl 26 25 24 2))
  (emit (a64-mrs 3 0 5 2 0 27))                         ; ESR_EL1
  (emit (a64-lsr-x-imm 28 27 26))                       ; EC
  (emit (a64-cmp-w-imm 28 #x15))                        ; SVC64
  (let ((b-unexp *emit-pc*)) (emit 0)
    (emit-imm32 23 #xFFFF)
    (emit (a64-and-x 28 27 23))
    ;; SVC #0x21: SendSyncRequest
    (emit (a64-cmp-w-imm 28 +svc-sendsync+))
    (let ((b-not-ipc *emit-pc*)) (emit 0)
      (emit-imm32 23 (+ +shared+ +mb-ring-lock+))
      (emit-lock-acquire 23 27 28)
      (emit (a64-ldrw 27 25 +mb-ring-head+))
      (emit (a64-add-x-imm 28 25 +mb-ring-buf+))
      (emit (a64-add-x-lsl 28 28 27 2))
      (emit (a64-strw 24 28 0))
      (emit (a64-add-w-imm 27 27 1))
      (emit (a64-strw 27 25 +mb-ring-head+))
      (emit (a64-dsb-ish))
      (emit-imm32 27 0)
      (emit (a64-strw 27 23 0))
      (emit (a64-dsb-ish))
      (emit-imm32 27 +gicd+)
      (emit-imm32 28 +sgir-core0-3+)
      (emit (a64-strw 28 27 #xF00))                     ; GICD_SGIR
      (emit (a64-dsb-ish))
      (let ((wait-loop *emit-pc*))
        (emit (a64-ldrw 27 26 +mb-reply-ready+))
        (emit (a64-cbz-w 27 (ash (- wait-loop *emit-pc*) -2))))
      (emit-imm32 0 0)
      (emit (a64-eret))
      (patch32 b-not-ipc (a64-b-ne (ash (- *emit-pc* b-not-ipc) -2))))
    ;; SVC #0x07: ExitProcess
    (emit (a64-cmp-w-imm 28 +svc-exit+))
    (let ((b-unexp2 *emit-pc*)) (emit 0)
      (emit (a64-mrs 3 0 4 0 0 29))
      (emit-imm32 23 #x0FFFFFFF)
      (emit (a64-and-x 29 29 23))
      (emit (a64-strw 29 26 +mb-el0-spsr+))
      (emit (a64-strw 27 26 +mb-done-esr+))
      (emit-imm32 24 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 24 27 28)
      (emit (a64-cmp-w-imm 27 4))
      (let ((b-not4 *emit-pc*)) (emit 0)
        (emit-imm32 24 +pmc+)
        (emit-imm32 27 4)
        (emit (a64-strw 27 24 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 27 +done-mark+)
        (emit (a64-strw 27 24 #x060))                   ; PMC_SCRATCH4 = #xD2700000
        (emit-imm32 27 1)
        (emit (a64-strw 27 25 +mb-done-flag+))
        (patch32 b-not4 (a64-b-ne (ash (- *emit-pc* b-not4) -2))))
      (emit (a64-b 0))
      (patch32 b-unexp2 (a64-b-ne (ash (- +el1-unexp+ b-unexp2) -2))))
    (patch32 b-unexp (a64-b-ne (ash (- +el1-unexp+ b-unexp) -2)))))

(defun run-test ()
  (soc-reset)
  (dotimes (i 128) (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (i 256) (w32 (+ +res-base+ (* i 4)) 0))
  (dotimes (i 64)  (w32 (+ +pkg2-res+ (* i 4)) 0))
  (dotimes (i 512) (w32 (+ +tls-base+ (* i 4)) 0))
  (dotimes (i 256) (w32 (+ +neon-res-base+ (* i 4)) 0))
  (dotimes (c 4)
    (w32 (+ +shared+ +mb-el0-spsr+ (* c 4)) #xDEAD))
  (seed-inputs)
  (build-page-tables)
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-ccplex-el0)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 120000)

  (check "BPMP Package1 read FUSE, wrote PKG1/PKG2 mailbox & boot seed, woke Core 0, halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +iram-mbox+ #x00))
               (r32 (+ +iram-mbox+ #x04))
               (r32 (+ +iram-mbox+ #x08))
               (r32 (+ +iram-mbox+ #x0C))
               (r32 (+ +iram-mbox+ #x10))
               (r32 (+ +pmc+ #x050)))
         (list t t 1
               #x00040000 #x83 #x204
               +pkg1-magic+ +pkg2-magic+ +boot-seed+))

  (check "Exosphere EL3 verified Package2 AES-128, SHA-256, CRC32/C, PMULL before releasing Cores 1..3"
         (list (r32 (+ +shared+ +mb-pkg1-magic+))
               (r32 (+ +shared+ +mb-pkg2-magic+))
               (r32 (+ +shared+ +mb-fuse-sku+))
               (r32 (+ +shared+ +mb-boot-seed+))
               (r32 (+ +shared+ +mb-pkg2-ok+))
               (r32 (+ +pmc+ #x054))
               (equal (read-vec4 (+ +pkg2-res+ +p2-crc32+))     '(#x2FCA7C85 #xEA780F7B #xD4B13DCA #xAE28BB0A))
               (equal (read-vec4 (+ +pkg2-res+ +p2-crc32c+))    '(#x7D058663 #x926734E6 #x470DE006 #x4A9BB822))
               (equal (read-vec4 (+ +pkg2-res+ +p2-pmull-8b+))  '(#x5F5F00F0 #x58A743BC #x48B77070 #x4F4F5C5C))
               (equal (read-vec4 (+ +pkg2-res+ +p2-pmull2-8b+)) '(#x10EF3FC0 #x17171C1C #x07070FF0 #x00FF03FC))
               (equal (read-vec4 (+ +pkg2-res+ +p2-pmull-1d+))  '(#x937DB1F0 #x2F3E0DE4 #xB758B7D7 #x4F5F4F87))
               (equal (read-vec4 (+ +pkg2-res+ +p2-pmull2-1d+)) '(#x1F0F1FC0 #xE708E7D0 #xF8F8F817 #x00FF0007))
               (equal (read-vec4 (+ +pkg2-res+ +p2-aes-ct+))    '(#x1D842539 #xFB09DC02 #x978511DC #x320B6A19))
               (equal (read-vec4 (+ +pkg2-res+ +p2-aes-pt+))    '(#xA8F64332 #x8D305A88 #xA2983131 #x340737E0))
               (equal (read-vec4 (+ +pkg2-res+ +p2-sha-s0+))    '(#x5968252A #x6154BED6 #x38A8F88A #x65A2FDEA))
               (equal (read-vec4 (+ +pkg2-res+ +p2-sha-s1+))    '(#x90FAA231 #xCADD360C #xCF849E56 #xA51005C5))
               (equal (read-vec4 (+ +pkg2-res+ +p2-sha-wn+))    '(#x61626380 #x000F0000 #x7DA86405 #x600003C6)))
         (list +pkg1-magic+ +pkg2-magic+ #x83 +boot-seed+ 1 +pkg2-ok-mark+
               t t t t t t t t t t t))

  (check "All 4 cores booted EL3 -> EL2h -> EL1h with CPACR_EL1 FPEN=11 and distinct TPIDRRO_EL0"
         (list (r32 (+ +shared+ +mb-el3-cur+ 0)) (r32 (+ +shared+ +mb-el3-cur+ 4))
               (r32 (+ +shared+ +mb-el3-cur+ 8)) (r32 (+ +shared+ +mb-el3-cur+ 12))
               (r32 (+ +shared+ +mb-el2-cur+ 0)) (r32 (+ +shared+ +mb-el2-cur+ 4))
               (r32 (+ +shared+ +mb-el2-cur+ 8)) (r32 (+ +shared+ +mb-el2-cur+ 12))
               (r32 (+ +shared+ +mb-el1-cur+ 0)) (r32 (+ +shared+ +mb-el1-cur+ 4))
               (r32 (+ +shared+ +mb-el1-cur+ 8)) (r32 (+ +shared+ +mb-el1-cur+ 12))
               (r32 (+ +shared+ +mb-cpacr-el1+ 0)) (r32 (+ +shared+ +mb-cpacr-el1+ 4))
               (r32 (+ +shared+ +mb-cpacr-el1+ 8)) (r32 (+ +shared+ +mb-cpacr-el1+ 12))
               (r32 (+ +shared+ +mb-el1-tls+ 0)) (r32 (+ +shared+ +mb-el1-tls+ 4))
               (r32 (+ +shared+ +mb-el1-tls+ 8)) (r32 (+ +shared+ +mb-el1-tls+ 12)))
         (list 12 12 12 12
               8 8 8 8
               4 4 4 4
               +cpacr-fpen+ +cpacr-fpen+ +cpacr-fpen+ +cpacr-fpen+
               (+ +tls-base+ #x000) (+ +tls-base+ #x200)
               (+ +tls-base+ #x400) (+ +tls-base+ #x600)))

  (check "4-core EL1h Exosphere SMCs (#xC3000001/#xC3000004/#xC3000006) returned exact values"
         (list (read-vec4 (+ +shared+ +mb-smc1-st+))
               (read-vec4 (+ +shared+ +mb-smc1-val+))
               (read-vec4 (+ +shared+ +mb-smc4-st+))
               (read-vec4 (+ +shared+ +mb-smc4-val+))
               (read-vec4 (+ +shared+ +mb-smc6-st+))
               (read-vec4 (+ +shared+ +mb-smc6-val+)))
         (list '(0 0 0 0)
               '(#x00010000 #x00010001 #x00010002 #x00010003)
               '(0 0 0 0)
               '(#x52414E00 #x52415F11 #x52416C22 #x52417D33)
               '(0 0 0 0)
               (list (logxor +boot-seed+ 0) (logxor +boot-seed+ 1)
                     (logxor +boot-seed+ 2) (logxor +boot-seed+ 3))))

  (let ((want-tbl1    '((#x30661040 #x00005588 #x30000000 #x77205588)
                        (#x21448831 #x00000055 #x21000000 #x66114155)
                        (#x12423322 #x00000066 #x12420000 #x77883266)
                        (#x88336613 #x00000066 #x88330000 #x00112366)))
        (want-tbl2    '((#xDDAB7740 #x0056D0D4 #xDDAB7740 #x0056D0D4)
                        (#x069A6631 #x0088E3C4 #x069A6631 #x0088E3C4)
                        (#x07127722 #x0000F2B2 #x07127722 #x0000F2B2)
                        (#x08EAD013 #x0000D2A4 #x08EAD013 #x0000D2A4)))
        (want-tbx1    '((#x30661040 #xC7C65588 #x30CAC9C8 #x77205588)
                        (#x21448831 #xCECDCC55 #x21D1D0CF #x66114155)
                        (#x12423322 #xD5D4D366 #x1242D7D6 #x77883266)
                        (#x88336613 #xDCDBDA66 #x8833DEDD #xE4112366)))
        (want-ext5    '((#xCD556677 #x009AABBC #x04DDEEFF #xD4010203)
                        (#xCE446655 #x099ABBBD #x06DEEBF8 #xD4030405)
                        (#xCF776633 #x129ACBBE #x08DBE4F1 #xD4050607)
                        (#xD0666611 #x1B9ADBBF #x0AD4E1EA #xD4070809)))
        (want-p4      '((#x0F038FF8 #x2F1DB334 #x144390EA #x4CF2F87A)
                        (#x71291FE2 #x74753C3C #x1B028965 #x14482F0C)
                        (#xF756AF8C #x9EDDB414 #x1A01C3BC #x77065696)
                        (#x897C3E56 #xF0645E3C #xC901560B #x6FC40138)))
        (want-p8      '((#x825E76F0 #x87EE9802 #xF2A8FE19 #xE299144E)
                        (#x486C49EF #xEE42E47A #x29A1F497 #x92BB253D)
                        (#x0722088E #x41B665D2 #x14BAAB2D #x885D76A8)
                        (#xDCD83651 #xF5DA194A #x7F8621BB #xB87FB30B)))
        (want-di      '((#x13579BDF #xCAFEBABE #x13579BDF #x01020304)
                        (#x14589CE0 #xCAFEABAF #x14589CE0 #x03040506)
                        (#x15599DE1 #xCAFE989C #x15599DE1 #x05060708)
                        (#x165A9EE2 #xCAFE898D #x165A9EE2 #x0708090A)))
        (want-dbe     '((#x25140373 #x25140373 #x25140373 #x25140373)
                        (#x5B7A7C0E #x5B7A7C0E #x5B7A7C0E #x5B7A7C0E)
                        (#x59087D0D #x59087D0D #x59087D0D #x59087D0D)
                        (#x5F1E7A14 #x5F1E7A14 #x5F1E7A14 #x5F1E7A14)))
        (want-mov     '((#x000000B0 #xFFFFFFB0 #x0000E120 #xFFFFE120)
                        (#x000000B1 #xFFFFFFB1 #x0000E121 #xFFFFE121)
                        (#x000000B2 #xFFFFFFB2 #x0000E122 #xFFFFE122)
                        (#x000000B3 #xFFFFFFB3 #x0000E123 #xFFFFE123)))
        (want-scvtf   '((#xC0E00000 #x00000000 #x41400000 #xC2C80000)
                        (#xC1000000 #x00000000 #x41500000 #xC2CA0000)
                        (#xC1100000 #x00000000 #x41600000 #xC2CC0000)
                        (#xC1200000 #x00000000 #x41700000 #xC2CE0000)))
        (want-ucvtf   '((#x4F000000 #x42C80000 #x00000000 #x48742400)
                        (#x4F000000 #x42CA0000 #x00000000 #x48742440)
                        (#x4F000000 #x42CC0000 #x00000000 #x48742480)
                        (#x4F000000 #x42CE0000 #x00000000 #x487424C0)))
        (want-fcvtz   '((#x00000006 #xFFFFFFFC #x00000003 #xFFFFFFFE)
                        (#x00000005 #xFFFFFFFA #x00000006 #xFFFFFFFC)
                        (#x0000000C #xFFFFFFF8 #x00000005 #xFFFFFFFA)
                        (#x0000000F #xFFFFFFF6 #x0000000C #xFFFFFFF8)))
        (want-fcvtnmp '((#x00000009 #xFFFFFFFF #x00000007 #xFFFFFFFF)
                        (#x0000000F #x00000001 #x00000007 #xFFFFFFFF)
                        (#x00000011 #xFFFFFFFF #x0000000F #x00000003)
                        (#x0000000F #x00000009 #x00000013 #xFFFFFFFF)))
        (want-faddp   '((#x00000000 #x3F000000 #x40800000 #x40800000)
                        (#x00000000 #x3F000000 #x40A00000 #x40A00000)
                        (#x00000000 #x3F000000 #x40C00000 #x40C00000)
                        (#x00000000 #x3F000000 #x40E00000 #x40E00000)))
        (want-addp    '((#x6586A7C8 #x789ABBCD #xA2B4C6D8 #x693704D2)
                        (#x558786C9 #x79A7B5D7 #xA5B6C9DA #x7A5A3A19)
                        (#x898865CA #x76B0AFE1 #xA8B8CCDC #x8B7D6F60)
                        (#x798944CB #x6FBDA9EB #xABBACFDE #x9CA0A4A7)))
        (want-red     '((#x00000037 #x80000100 #xFFFFFFF6 #x00000007)
                        (#x0000003A #x80000101 #xFFFFFFF5 #x00000008)
                        (#x0000003D #x80000102 #xFFFFFFF4 #x00000009)
                        (#x00000040 #x80000103 #xFFFFFFF3 #x0000000A)))
        (want-addv    '(#xDE216395 #xCF2F3CA0 #x003915AB #xE946EEB6))
        (ok t))
    (dotimes (c 4)
      (let ((rb (+ +neon-res-base+ (* c #x100))))
        (when (or (not (equal (read-vec4 (+ rb +out-tbl1+))      (nth c want-tbl1)))
                  (not (equal (read-vec4 (+ rb +out-tbl2+))      (nth c want-tbl2)))
                  (not (equal (read-vec4 (+ rb +out-tbx1+))      (nth c want-tbx1)))
                  (not (equal (read-vec4 (+ rb +out-ext5+))      (nth c want-ext5)))
                  (not (equal (read-vec4 (+ rb +out-perm4s+))    (nth c want-p4)))
                  (not (equal (read-vec4 (+ rb +out-perm8h+))    (nth c want-p8)))
                  (not (equal (read-vec4 (+ rb +out-dup-ins+))   (nth c want-di)))
                  (not (equal (read-vec4 (+ rb +out-dup-b-elt+)) (nth c want-dbe)))
                  (not (equal (read-vec4 (+ rb +out-umov-smov+)) (nth c want-mov)))
                  (not (equal (read-vec4 (+ rb +out-scvtf+))     (nth c want-scvtf)))
                  (not (equal (read-vec4 (+ rb +out-ucvtf+))     (nth c want-ucvtf)))
                  (not (equal (read-vec4 (+ rb +out-fcvtz+))     (nth c want-fcvtz)))
                  (not (equal (read-vec4 (+ rb +out-fcvtnmp+))   (nth c want-fcvtnmp)))
                  (not (equal (read-vec4 (+ rb +out-faddp+))     (nth c want-faddp)))
                  (not (equal (read-vec4 (+ rb +out-addp+))      (nth c want-addp)))
                  (not (equal (read-vec4 (+ rb +out-red+))       (nth c want-red)))
                  (/= (r32 (+ +shared+ +mb-addv-4s+ (* c 4))) (nth c want-addv)))
          (setq ok nil))))
    (check "4-core NEON TBL/TBX/EXT, ZIP/UZP/TRN, DUP/INS/UMOV/SMOV, SCVTF/FCVT*, reductions" ok t))

  (check "Core 0 woke from WFI on GICv2 SGI #3 and served all 3 SFCI/SFCO IPC requests"
         (list (>= (r32 (+ +shared+ +mb-sgi-cnt+)) 1)
               (logand (r32 (+ +shared+ +mb-sgi-last-iar+)) #x3FF)
               (r32 (+ +shared+ +mb-unexp-iar-cnt+))
               (r32 (+ +shared+ +mb-ring-head+))
               (r32 (+ +shared+ +mb-ring-tail+))
               (r32 (+ +shared+ +mb-ipc-processed+))
               (r32 (+ +shared+ +mb-ring-lock+))
               (r32 (+ +shared+ +mb-reply-ready+ 4))
               (r32 (+ +shared+ +mb-reply-ready+ 8))
               (r32 (+ +shared+ +mb-reply-ready+ 12))
               (r32 (+ +shared+ +mb-srv-cmd+ 4))
               (r32 (+ +shared+ +mb-srv-cmd+ 8))
               (r32 (+ +shared+ +mb-srv-cmd+ 12))
               (r32 (+ +shared+ +mb-srv-reply+ 4))
               (r32 (+ +shared+ +mb-srv-reply+ 8))
               (r32 (+ +shared+ +mb-srv-reply+ 12)))
         (list t 3 0
               3 3 3 0
               1 1 1
               (+ +ipc-cmd-base+ 1) (+ +ipc-cmd-base+ 2) (+ +ipc-cmd-base+ 3)
               (logxor (logior +ipc-arg-base+ 1) +ipc-xor-key+)
               (logxor (logior +ipc-arg-base+ 2) +ipc-xor-key+)
               (logxor (logior +ipc-arg-base+ 3) +ipc-xor-key+)))

  (let ((ok t))
    (dotimes (c 4)
      (let ((rb (+ +res-base+ (* c #x100))))
        (when (or (/= (r32 (+ rb +rec-tls-ptr+)) (+ +tls-base+ (* c #x200)))
                  (/= (r32 (+ rb +rec-clrex-st+)) 1)
                  (/= (r32 (+ rb +rec-magic+)) (logior +done-magic+ c))
                  (/= (r32 (+ rb +rec-core-id+)) c))
          (setq ok nil))
        (when (> c 0)
          (when (or (/= (r32 (+ rb +rec-svc-st+)) 0)
                    (/= (r32 (+ rb +rec-sfco-magic+)) +sfco-magic+)
                    (/= (r32 (+ rb +rec-sfco-res+)) 0)
                    (/= (r32 (+ rb +rec-sfco-val+))
                        (logxor (logior +ipc-arg-base+ c) +ipc-xor-key+)))
            (setq ok nil)))))
    (check "EL0t TPIDRRO_EL0, SFCO replies, CLREX clear, and completion records" ok t))

  (check "4-core EL0t futex counter (64), SVC #0x07 ExitProcess, PMC_SCRATCH3/4, zero faults"
         (list (r32 (+ +shared+ +mb-futex-cnt+))
               (r32 (+ +shared+ +mb-el0-spsr+ 0)) (r32 (+ +shared+ +mb-el0-spsr+ 4))
               (r32 (+ +shared+ +mb-el0-spsr+ 8)) (r32 (+ +shared+ +mb-el0-spsr+ 12))
               (r32 (+ +shared+ +mb-done-esr+ 0)) (r32 (+ +shared+ +mb-done-esr+ 4))
               (r32 (+ +shared+ +mb-done-esr+ 8)) (r32 (+ +shared+ +mb-done-esr+ 12))
               (r32 (+ +shared+ +mb-svc-done-cnt+))
               (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               (r32 (+ +shared+ +mb-unexp-esr+))
               *soc-unmapped*)
         (list 64
               0 0 0 0
               +esr-svc-exit+ +esr-svc-exit+ +esr-svc-exit+ +esr-svc-exit+
               4 1 4 +done-mark+
               0 0 0))

  (when (zerop *fails*)
    (format t "nx_coldboot_smp4_pkg1_exosphere_horizon_crypto_neon_ipc_milestone_slice270: all passed~%")))

(run-test)
