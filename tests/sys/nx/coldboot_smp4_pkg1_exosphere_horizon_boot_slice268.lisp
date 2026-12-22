;;;; coldboot_smp4_pkg1_exosphere_horizon_boot_slice268.lisp - Slice 268:
;;;;   Live 4-Core SMP Switch/NX LLE Cold-Boot Chain:
;;;;   BPMP Package1 Loader -> Exosphere EL3 Secure Monitor -> Horizon EL1 Kernel -> EL0t Sysmodule
;;;;   1) BPMP (ARM7TDMI) reads Tegra X1 FUSE registers (#x7000F800), writes Package1/Package2
;;;;      boot descriptor & boot seed (#xB2680004) into IRAM mailbox & PMC_SCRATCH0, wakes Core 0, halts.
;;;;   2) 4-Core CCPLEX Exosphere EL3 Secure Monitor (VBAR_EL3 + SMC #0 dispatcher):
;;;;      - Core 0 verifies Package2 SHA-256 (SHA256H/H2/SU0/SU1) and AES-128 (AESE/AESMC + AESD/AESIMC)
;;;;        before releasing secondary cores 1..3 via PMC powergate (CE1/CE2/CE3 = #x109/#x10A/#x10B).
;;;;      - Handles SMC #0 for #xC3000001 (SmcGetConfig), #xC3000004 (SmcGenerateRandomBytes),
;;;;        and #xC3000006 (SmcReadWriteRegister / secure scratch verification).
;;;;   3) 4-Core Horizon EL1 Kernel (VBAR_EL1 + Stage-1 L3 Identity MMU):
;;;;      - Invokes all 3 Exosphere SMCs from EL1h and records exact X0/X1 results.
;;;;      - Dispatches EL0t SVCs: #x01 (SetHeapSize), #x29 (GetInfo), #x07 (ExitProcess).
;;;;   4) 4-Core EL0t Sysmodule (no MPIDR_EL1 read in EL0!):
;;;;      - Calls SVC #0x01 and SVC #0x29, writes completion record to +shared+ + #x400 + core_id * #x100,
;;;;        completes cleanly via SVC #0x07, PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2680000,
;;;;        zero unexpected faults, zero unmapped SoC accesses.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-smp4-pkg1-exo-horizon-slice268
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-pkg1-exo-horizon-slice268)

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
(defconstant +el1-sync-el0t+ #x80014800)
(defconstant +el1-unexp+     #x80014F00)
(defconstant +sp1-base+      #x80016800)
(defconstant +shared+        #x80020000)
(defconstant +res-base+      #x80020400) ; +shared+ + #x400, 4 cores x #x100
(defconstant +data-base+     #x80022000)

;; Stage-1 4 KiB identity page tables
(defconstant +pt-l1+         #x80024000)
(defconstant +pt-l2-dev+     #x80025000)
(defconstant +pt-l3-pmc+     #x80026000)
(defconstant +pt-l2-dram+    #x80027000)
(defconstant +pt-l3-d0+      #x80028000)
(defconstant +pt-l3-d1+      #x80029000)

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

(defconstant +pkg1-magic+    #x504B4731) ; "PKG1"
(defconstant +pkg2-magic+    #x504B4732) ; "PKG2"
(defconstant +boot-seed+     #xB2680004)
(defconstant +pkg2-ok-mark+  #xE2680001)
(defconstant +done-mark+     #xD2680000)

;; Exosphere SMC IDs
(defconstant +smc-get-cfg+   #xC3000001)
(defconstant +smc-gen-rng+   #xC3000004)
(defconstant +smc-rw-reg+    #xC3000006)
(defconstant +cfg-base+      #x00010000)
(defconstant +rng-base+      #x52414E00)

;; Horizon SVC numbers
(defconstant +svc-heap+      #x01)
(defconstant +svc-exit+      #x07)
(defconstant +svc-getinfo+   #x29)
(defconstant +esr-svc-exit+  #x56000007)
(defconstant +heap-base+     #x20000000)
(defconstant +info-base+     #x484F5200) ; "HOR\0"
(defconstant +sys-magic+     #x53595300) ; "SYS\0"

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+      #x000)
(defconstant +mb-el2-cur+      #x010)
(defconstant +mb-el1-cur+      #x020)
(defconstant +mb-el0-spsr+     #x030)
(defconstant +mb-done-esr+     #x040)
(defconstant +mb-cpacr-el1+    #x050)
(defconstant +mb-svc-done-cnt+ #x060) ; scalar
(defconstant +mb-done-flag+    #x064) ; scalar
(defconstant +mb-unexp-cnt+    #x068) ; scalar
(defconstant +mb-unexp-esr+    #x06C) ; scalar
(defconstant +mb-unexp-el+     #x070) ; scalar
(defconstant +mb-pkg1-magic+   #x074) ; scalar
(defconstant +mb-pkg2-magic+   #x078) ; scalar
(defconstant +mb-fuse-sku+     #x07C) ; scalar
(defconstant +mb-boot-seed+    #x080) ; scalar
(defconstant +mb-pkg2-ok+      #x084) ; scalar
(defconstant +mb-smc1-st+      #x090) ; 4 words
(defconstant +mb-smc1-val+     #x0A0) ; 4 words
(defconstant +mb-smc4-st+      #x0B0) ; 4 words
(defconstant +mb-smc4-val+     #x0C0) ; 4 words
(defconstant +mb-smc6-st+      #x0D0) ; 4 words
(defconstant +mb-smc6-val+     #x0E0) ; 4 words
(defconstant +mb-pkg2-sha-s0+  #x100) ; 16B
(defconstant +mb-pkg2-sha-s1+  #x110) ; 16B
(defconstant +mb-pkg2-sha-wn+  #x120) ; 16B
(defconstant +mb-pkg2-aes-ct+  #x130) ; 16B
(defconstant +mb-pkg2-aes-pt+  #x140) ; 16B

;; Package2 crypto inputs (+data-base+)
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

;; Per-core EL0t completion record offsets (+res-base+ + core_id * #x100)
(defconstant +rec-heap-st+   #x00)
(defconstant +rec-heap-val+  #x04)
(defconstant +rec-info-st+   #x08)
(defconstant +rec-info-val+  #x0C)
(defconstant +rec-magic+     #x10)
(defconstant +rec-core-id+   #x14)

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
(defun read-vec4 (base)
  (list (r32 base) (r32 (+ base 4)) (r32 (+ base 8)) (r32 (+ base 12))))

;; ARM7TDMI helpers
(defconstant +arm-b-self+ #xEAFFFFFE)
(defun arm-ldr (rd rn off) (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off) (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))

;; AArch64 encoders
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-tlbi-vmalle1 ()        #xD508871F)
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-smc (imm16)            (logior #xD4000003 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-and-x (rd rn rm)       (logior #x8A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-x (rd rn rm)       (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-eor-x (rd rn rm)       (logior #xCA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-cmp-x (rn rm)          (logior #xEB00001F (ash rm 16) (ash rn 5)))
(defun a64-lsr-x-imm (rd rn sh)   (logior #xD340FC00 (ash (logand sh 63) 16) (ash rn 5) rd))
(defun a64-lsl-x-imm (rd rn sh)
  (let ((immr (logand (- 64 sh) 63))
        (imms (- 63 sh)))
    (logior #xD3400000 (ash immr 16) (ash imms 10) (ash rn 5) rd)))
(defun a64-ldrw (rt rn off)       (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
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

;; AdvSIMD / AES / SHA-256 encoders (verified vs Slice 266)
(defun a64-ldr-q (rt rn off)      (logior #x3DC00000 (ash (logand (ash off -4) #xFFF) 10) (ash rn 5) rt))
(defun a64-str-q (rt rn off)      (logior #x3D800000 (ash (logand (ash off -4) #xFFF) 10) (ash rn 5) rt))
(defun a64-orr-v16b (rd rn rm)    (logior #x4EA01C00 (ash rm 16) (ash rn 5) rd))
(defun a64-mov-v16b (rd rn)       (a64-orr-v16b rd rn rn))
(defun a64-eor-v16b (rd rn rm)    (logior #x6E201C00 (ash rm 16) (ash rn 5) rd))
(defun a64-add-v4s (rd rn rm)     (logior #x4EA08400 (ash rm 16) (ash rn 5) rd))
(defun a64-aese (rd rn)           (logior #x4E284800 (ash rn 5) rd))
(defun a64-aesd (rd rn)           (logior #x4E285800 (ash rn 5) rd))
(defun a64-aesmc (rd rn)          (logior #x4E286800 (ash rn 5) rd))
(defun a64-aesimc (rd rn)         (logior #x4E287800 (ash rn 5) rd))
(defun a64-sha256h (rd rn rm)     (logior #x5E004000 (ash rm 16) (ash rn 5) rd))
(defun a64-sha256h2 (rd rn rm)    (logior #x5E005000 (ash rm 16) (ash rn 5) rd))
(defun a64-sha256su0 (rd rn)      (logior #x5E282800 (ash rn 5) rd))
(defun a64-sha256su1 (rd rn rm)   (logior #x5E006000 (ash rm 16) (ash rn 5) rd))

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

;; Seed Package2 crypto payload & keys in DRAM (+data-base+)
(defun seed-inputs ()
  ;; AES-128 FIPS-197 Appendix B plaintext & 11 round keys (LE 32-bit words)
  (put-u32s (+ +data-base+ +in-aes-pt+)  '(#xA8F64332 #x8D305A88 #xA2983131 #x340737E0))
  (put-u32s (+ +data-base+ +in-aes-rk+)
            '(#x16157E2B #xA6D2AE28 #x8815F7AB #x3C4FCF09   ; RK0
              #x17FEFAA0 #xB12C5488 #x3939A323 #x05766C2A   ; RK1
              #xF295C2F2 #x43B9967A #x7A803559 #x7FF65973   ; RK2
              #x7D47803D #x3EFE1647 #x447E231E #x3B887A6D   ; RK3
              #x41A544EF #x7F5B52A8 #x3B2571B6 #x00AD0BDB   ; RK4
              #xF8C6D1D4 #x879D837C #xBCB8F2CA #xBC15F911   ; RK5
              #x7AA3886D #xFD3E0B11 #x4186F9DB #xFD9300CA   ; RK6
              #x0EF7544E #xF3C95F5F #xB24FA684 #x4FDCA64E   ; RK7
              #x2173D2EA #xD2BA8DB5 #x60F52B31 #x2F298D7F   ; RK8
              #xF36677AC #x21DCFA19 #x4129D128 #x6E005C57   ; RK9
              #xA8F914D0 #x8925EEC9 #xC80C3FE1 #xA60C63B6)) ; RK10
  ;; SHA-256 initial state & "abc" block + K[0..7]
  (put-u32s (+ +data-base+ +in-sha-h0+) '(#x6A09E667 #xBB67AE85 #x3C6EF372 #xA54FF53A))
  (put-u32s (+ +data-base+ +in-sha-h1+) '(#x510E527F #x9B05688C #x1F83D9AB #x5BE0CD19))
  (put-u32s (+ +data-base+ +in-sha-m0+) '(#x61626380 #x00000000 #x00000000 #x00000000))
  (put-u32s (+ +data-base+ +in-sha-m1+) '(#x00000000 #x00000000 #x00000000 #x00000000))
  (put-u32s (+ +data-base+ +in-sha-m2+) '(#x00000000 #x00000000 #x00000000 #x00000000))
  (put-u32s (+ +data-base+ +in-sha-m3+) '(#x00000000 #x00000000 #x00000000 #x00000018))
  (put-u32s (+ +data-base+ +in-sha-k0+) '(#x428A2F98 #x71374491 #xB5C0FBCF #xE9B5DBA5))
  (put-u32s (+ +data-base+ +in-sha-k1+) '(#x3956C25B #x59F111F1 #x923F82A4 #xAB1C5ED5)))

;; Stage-1 4 KiB identity page tables (PMC/FUSE Device #x707; EL1 #x703; EL0 #x743)
(defun build-page-tables ()
  (dolist (pg (list +pt-l1+ +pt-l2-dev+ +pt-l3-pmc+ +pt-l2-dram+ +pt-l3-d0+ +pt-l3-d1+))
    (dotimes (i 1024)
      (w32 (+ pg (* i 4)) 0)))
  (w64 (+ +pt-l1+ (* 1 8)) (logior +pt-l2-dev+ +pte-table+))
  (w64 (+ +pt-l1+ (* 2 8)) (logior +pt-l2-dram+ +pte-table+))
  ;; Device: PMC (#x7000E000) & FUSE (#x7000F000) -> L1[1], L2[384], L3[14/15]
  (w64 (+ +pt-l2-dev+ (* 384 8)) (logior +pt-l3-pmc+ +pte-table+))
  (w64 (+ +pt-l3-pmc+ (* 14 8))  (logior #x7000E000 +pte-el1-dev+))
  (w64 (+ +pt-l3-pmc+ (* 15 8))  (logior #x7000F000 +pte-el1-dev+))
  ;; DRAM L2
  (w64 (+ +pt-l2-dram+ (* 0 8)) (logior +pt-l3-d0+ +pte-table+))
  (w64 (+ +pt-l2-dram+ (* 1 8)) (logior +pt-l3-d1+ +pte-table+))
  ;; L3 d0: AP=00 (#x703) everywhere except +shared+/+res-base+ (#x20) = AP=01 (#x743)
  (dotimes (i 512)
    (w64 (+ +pt-l3-d0+ (* i 8)) (logior (+ #x80000000 (ash i 12)) +pte-el1-rw+)))
  (w64 (+ +pt-l3-d0+ (* #x20 8)) (logior +shared+ +pte-el0-rw+))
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

;; Stage 2a: 4-Core CCPLEX Exosphere-Style EL3 Secure Monitor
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

  ;; Core 0 verifies Package1/Package2 (SHA-256 + AES-128) BEFORE waking Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    ;; Read Package1/Package2 mailbox from IRAM into shared DRAM
    (emit-imm32 22 +iram-mbox+)
    (emit (a64-ldrw 9 22 #x04)) (emit (a64-strw 9 20 +mb-fuse-sku+))
    (emit (a64-ldrw 9 22 #x0C)) (emit (a64-strw 9 20 +mb-pkg1-magic+))
    (emit (a64-ldrw 9 22 #x10)) (emit (a64-strw 9 20 +mb-pkg2-magic+))
    (emit (a64-ldrw 9 22 #x14)) (emit (a64-strw 9 20 +mb-boot-seed+))
    ;; Package2 AES-128 encrypt (AESE/AESMC) + decrypt (AESD/AESIMC)
    (emit-imm32 23 +data-base+)
    (emit (a64-ldr-q 0 23 +in-aes-pt+))
    (dotimes (r 9)
      (emit (a64-ldr-q 1 23 (+ +in-aes-rk+ (* r 16))))
      (emit (a64-aese 0 1))
      (emit (a64-aesmc 0 0)))
    (emit (a64-ldr-q 1 23 (+ +in-aes-rk+ (* 9 16))))
    (emit (a64-aese 0 1))
    (emit (a64-ldr-q 1 23 (+ +in-aes-rk+ (* 10 16))))
    (emit (a64-eor-v16b 0 0 1))
    (emit (a64-str-q 0 20 +mb-pkg2-aes-ct+))
    ;; Equivalent inverse cipher decrypt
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
    (emit (a64-str-q 0 20 +mb-pkg2-aes-pt+))
    ;; Package2 SHA-256 (SHA256H / SHA256H2 / SHA256SU0 / SHA256SU1)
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
    (emit (a64-str-q 10 20 +mb-pkg2-sha-wn+))
    (emit (a64-add-v4s 8 10 7))
    (emit (a64-mov-v16b 9 0))
    (emit (a64-sha256h 0 1 8))
    (emit (a64-sha256h2 1 9 8))
    (emit (a64-str-q 0 20 +mb-pkg2-sha-s0+))
    (emit (a64-str-q 1 20 +mb-pkg2-sha-s1+))
    ;; Mark Package2 verified in PMC_SCRATCH1 & mailbox
    (emit-imm32 11 +pmc+)
    (emit-imm32 9 +pkg2-ok-mark+) (emit (a64-strw 9 11 #x054)) ; PMC_SCRATCH1
    (emit-imm32 9 1)              (emit (a64-strw 9 20 +mb-pkg2-ok+))
    ;; Release secondary cores 1..3 via PMC powergate + SB + CAR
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
        (emit (a64-orr-x 1 1 24))                       ; #x00010000 | core_id
        (emit-imm32 0 0)
        (emit (a64-eret))
        (patch32 b-not-cfg (a64-b-ne (ash (- *emit-pc* b-not-cfg) -2))))
      ;; 2) SmcGenerateRandomBytes (#xC3000004)
      (emit-imm32 27 +smc-gen-rng+)
      (emit (a64-cmp-x 0 27))
      (let ((b-not-rng *emit-pc*)) (emit 0)
        (emit-imm32 1 +rng-base+)
        ;; Build core_id * #x1111 cleanly via shifts: c + (c<<4) + (c<<8) + (c<<12)
        (emit (a64-lsl-x-imm 28 24 4))
        (emit (a64-add-x-lsl 27 24 28 0))
        (emit (a64-lsl-x-imm 28 24 8))
        (emit (a64-add-x-lsl 27 27 28 0))
        (emit (a64-lsl-x-imm 28 24 12))
        (emit (a64-add-x-lsl 27 27 28 0))
        (emit (a64-eor-x 1 1 27))                       ; #x52414E00 ^ (core_id * #x1111)
        (emit-imm32 0 0)
        (emit (a64-eret))
        (patch32 b-not-rng (a64-b-ne (ash (- *emit-pc* b-not-rng) -2))))
      ;; 3) SmcReadWriteRegister (#xC3000006)
      (emit-imm32 27 +smc-rw-reg+)
      (emit (a64-cmp-x 0 27))
      (let ((b-not-rw *emit-pc*)) (emit 0)
        (emit-imm32 28 +pmc+)
        (emit (a64-ldrw 1 28 #x050))                    ; PMC_SCRATCH0 (#xB2680004)
        (emit (a64-eor-x 1 1 24))                       ; tag with core_id
        (emit-imm32 0 0)
        (emit (a64-eret))
        (patch32 b-not-rw (a64-b-ne (ash (- *emit-pc* b-not-rw) -2))))
      ;; Unknown SMC ID -> unexpected fault
      (emit (a64-b (ash (- +el3-unexp+ *emit-pc*) -2)))
      (patch32 b-bad-imm (a64-b-ne (ash (- +el3-unexp+ b-bad-imm) -2))))
    (patch32 b-bad-ec (a64-b-ne (ash (- +el3-unexp+ b-bad-ec) -2)))))

;; Stage 2b: 4-Core NS EL2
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

;; Stage 2d: 4-Core EL0t Sysmodule (NO MPIDR_EL1 read in EL0! core_id in X0, res_ptr in X1)
(defun emit-ccplex-el0 ()
  (emit-at +el0-entry+)
  (emit (a64-add-x-imm 19 0 0))                         ; X19 = core_id
  (emit (a64-add-x-imm 20 1 0))                         ; X20 = +res-base+ + core_id * #x100
  ;; SVC #0x01 (SetHeapSize)
  (emit (a64-svc +svc-heap+))
  (emit (a64-strw 0 20 +rec-heap-st+))
  (emit (a64-strw 1 20 +rec-heap-val+))
  ;; SVC #0x29 (GetInfo)
  (emit (a64-svc +svc-getinfo+))
  (emit (a64-strw 0 20 +rec-info-st+))
  (emit (a64-strw 1 20 +rec-info-val+))
  ;; Write per-core completion record
  (emit-imm32 9 +sys-magic+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-strw 9 20 +rec-magic+))
  (emit (a64-strw 19 20 +rec-core-id+))
  ;; SVC #0x07 (ExitProcess)
  (emit (a64-svc +svc-exit+))
  (emit (a64-b 0)))

;; Stage 2c: 4-Core Horizon EL1 Kernel (Stage-1 MMU + Exosphere SMCs + Horizon SVC dispatcher)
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

  ;; Invoke all 3 Exosphere EL3 SMCs from EL1h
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
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)
  (emit-unexp-handler +el1-unexp+ 0)

  ;; Horizon EL1 SVC Dispatcher (uses X23..X29 only; preserves EL0t X19/X20!)
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 0 0 5 24))                         ; X24 = core_id (safe in EL1)
  (emit (a64-and-w-3 24 24))
  (emit-imm32 25 +shared+)
  (emit (a64-add-x-lsl 26 25 24 2))
  (emit (a64-mrs 3 0 5 2 0 27))                         ; ESR_EL1
  (emit (a64-lsr-x-imm 28 27 26))                       ; EC
  (emit (a64-cmp-w-imm 28 #x15))                        ; SVC64
  (let ((b-unexp *emit-pc*)) (emit 0)
    (emit-imm32 23 #xFFFF)
    (emit (a64-and-x 28 27 23))                         ; imm16
    ;; SVC #0x01: SetHeapSize -> X0=0, X1=#x20000000 + core_id * #x100000
    (emit (a64-cmp-w-imm 28 +svc-heap+))
    (let ((b-not-heap *emit-pc*)) (emit 0)
      (emit-imm32 1 +heap-base+)
      (emit (a64-add-x-lsl 1 1 24 20))                  ; core_id << 20 = core_id * #x100000
      (emit-imm32 0 0)
      (emit (a64-eret))
      (patch32 b-not-heap (a64-b-ne (ash (- *emit-pc* b-not-heap) -2))))
    ;; SVC #0x29: GetInfo -> X0=0, X1=#x484F5200 | core_id
    (emit (a64-cmp-w-imm 28 +svc-getinfo+))
    (let ((b-not-info *emit-pc*)) (emit 0)
      (emit-imm32 1 +info-base+)
      (emit (a64-orr-x 1 1 24))
      (emit-imm32 0 0)
      (emit (a64-eret))
      (patch32 b-not-info (a64-b-ne (ash (- *emit-pc* b-not-info) -2))))
    ;; SVC #0x07: ExitProcess -> clean per-core completion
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
        (emit (a64-strw 27 24 #x060))                   ; PMC_SCRATCH4 = #xD2680000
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
  (bpmp-run-frame 80000)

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

  (check "Exosphere EL3 verified Package2 SHA-256 + AES-128 before releasing Cores 1..3"
         (list (r32 (+ +shared+ +mb-pkg1-magic+))
               (r32 (+ +shared+ +mb-pkg2-magic+))
               (r32 (+ +shared+ +mb-fuse-sku+))
               (r32 (+ +shared+ +mb-boot-seed+))
               (r32 (+ +shared+ +mb-pkg2-ok+))
               (r32 (+ +pmc+ #x054))
               (equal (read-vec4 (+ +shared+ +mb-pkg2-aes-ct+)) '(#x1D842539 #xFB09DC02 #x978511DC #x320B6A19))
               (equal (read-vec4 (+ +shared+ +mb-pkg2-aes-pt+)) '(#xA8F64332 #x8D305A88 #xA2983131 #x340737E0))
               (equal (read-vec4 (+ +shared+ +mb-pkg2-sha-s0+)) '(#x5968252A #x6154BED6 #x38A8F88A #x65A2FDEA))
               (equal (read-vec4 (+ +shared+ +mb-pkg2-sha-s1+)) '(#x90FAA231 #xCADD360C #xCF849E56 #xA51005C5))
               (equal (read-vec4 (+ +shared+ +mb-pkg2-sha-wn+)) '(#x61626380 #x000F0000 #x7DA86405 #x600003C6)))
         (list +pkg1-magic+ +pkg2-magic+ #x83 +boot-seed+ 1 +pkg2-ok-mark+ t t t t t))

  (check "All 4 cores booted EL3 -> EL2h -> EL1h with CPACR_EL1 FPEN=11"
         (list (r32 (+ +shared+ +mb-el3-cur+ 0)) (r32 (+ +shared+ +mb-el3-cur+ 4))
               (r32 (+ +shared+ +mb-el3-cur+ 8)) (r32 (+ +shared+ +mb-el3-cur+ 12))
               (r32 (+ +shared+ +mb-el2-cur+ 0)) (r32 (+ +shared+ +mb-el2-cur+ 4))
               (r32 (+ +shared+ +mb-el2-cur+ 8)) (r32 (+ +shared+ +mb-el2-cur+ 12))
               (r32 (+ +shared+ +mb-el1-cur+ 0)) (r32 (+ +shared+ +mb-el1-cur+ 4))
               (r32 (+ +shared+ +mb-el1-cur+ 8)) (r32 (+ +shared+ +mb-el1-cur+ 12))
               (r32 (+ +shared+ +mb-cpacr-el1+ 0)) (r32 (+ +shared+ +mb-cpacr-el1+ 4))
               (r32 (+ +shared+ +mb-cpacr-el1+ 8)) (r32 (+ +shared+ +mb-cpacr-el1+ 12)))
         (list 12 12 12 12
               8 8 8 8
               4 4 4 4
               +cpacr-fpen+ +cpacr-fpen+ +cpacr-fpen+ +cpacr-fpen+))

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

  (let ((ok t))
    (dotimes (c 4)
      (let ((rb (+ +res-base+ (* c #x100))))
        (when (or (/= (r32 (+ rb +rec-heap-st+)) 0)
                  (/= (r32 (+ rb +rec-heap-val+)) (+ +heap-base+ (* c #x100000)))
                  (/= (r32 (+ rb +rec-info-st+)) 0)
                  (/= (r32 (+ rb +rec-info-val+)) (logior +info-base+ c))
                  (/= (r32 (+ rb +rec-magic+)) (logior +sys-magic+ c))
                  (/= (r32 (+ rb +rec-core-id+)) c))
          (setq ok nil))))
    (check "4-core EL0t Sysmodule SVC #0x01/#x29 & completion records" ok t))

  (check "EL0t SVC #0x07 ExitProcess, PMC_SCRATCH3/4 marker, zero faults, no unmapped SoC"
         (list (r32 (+ +shared+ +mb-el0-spsr+ 0)) (r32 (+ +shared+ +mb-el0-spsr+ 4))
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
         (list 0 0 0 0
               +esr-svc-exit+ +esr-svc-exit+ +esr-svc-exit+ +esr-svc-exit+
               4 1 4 +done-mark+
               0 0 0))

  (when (zerop *fails*)
    (format t "nx_coldboot_smp4_pkg1_exosphere_horizon_boot_slice268: all passed~%")))

(run-test)
