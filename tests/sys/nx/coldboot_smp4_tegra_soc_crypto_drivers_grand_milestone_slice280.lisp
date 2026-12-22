;;;; coldboot_smp4_tegra_soc_crypto_drivers_grand_milestone_slice280.lisp -
;;;;   Grand Milestone Slice 280: Unified Live 4-Core SMP Switch/NX Tegra X1
;;;;   SoC & Hardware Crypto Driver Cold-Boot Execution (Unifying Slices 276-279)
;;;;   1) BPMP (ARM7TDMI) writes boot seed (#xB2800004) to PMC_SCRATCH0, wakes Core 0, halts.
;;;;   2) All 4 CCPLEX cores boot EL3 (GICv2 + SYSCTR) -> NS EL2h -> EL1h with
;;;;      Stage-1 4 KiB MMU enabled mapping Device MMIO (AP=00 EL1-only):
;;;;        - HOST1X (#x50003000), GICD (#x50041000), GICC (#x50042000)
;;;;        - TMR (#x60005000), CAR (#x60006000), FLOW_CTLR (#x60007000), GPIO (#x6000D000)
;;;;        - UARTA (#x70006000), I2C1 (#x7000C000), I2C5 (#x7000D000),
;;;;          PMC/RTC (#x7000E000), FUSE (#x7000F000), SE (#x70012000),
;;;;          MC (#x70019000), SDMMC4 (#x700B0000)
;;;;   3) Horizon EL1 VBAR_EL1 + #x400 exposes unified live Tegra X1 driver SVCs:
;;;;      - SVC #0x30 NvHostSyncptIncr (Slice 276): per-core syncpts 0..3 (4 each)
;;;;                  + shared syncpt 4 (16 total).
;;;;      - SVC #0x32 SeAesCbcAndSha256 (Slice 277): spinlock-serialized live Tegra SE
;;;;                  AES-128-CBC encrypt/decrypt round-trip + SHA-256 (SE_HASH_RESULT_0..7)
;;;;                  + SE RNG (4 distinct non-zero words across cores).
;;;;      - SVC #0x35 SeAesCtrAndEcb (Slice 278): spinlock-serialized live Tegra SE
;;;;                  AES-128-CTR + AES-128-ECB round-trips.
;;;;      - SVC #0x38 SocFullBusProbe (Slices 276-279): spinlock-serialized live probe of
;;;;                  SDMMC4, UARTA, I2C1/I2C5, MC, FLOW_CTLR, CAR, GPIO, FUSE, RTC, TMRUS.
;;;;      - SVC #0x07 ExitProcess: per-core completion records in +shared+ + #x400 + core_id * #x100,
;;;;                  atomic PMC_SCRATCH3 = 4, PMC_SCRATCH4 = #xD2800000, zero unexpected faults,
;;;;                  *soc-unmapped* == 0.
;;;;   4) All 4 cores in EL0t (no MPIDR_EL1 read in EL0t; core_id passed in X0).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-smp4-tegra-soc-crypto-drivers-grand-milestone-slice280
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-tegra-soc-crypto-drivers-grand-milestone-slice280)

(defvar *s280-fails* 0)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn
        (incf *s280-fails*)
        (format t "FAIL ~A: got ~S want ~S~%" label got want))))

;; Hardware / SoC physical addresses
(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +host1x-p3+     #x50003000) ; SYNCPT_CPU_INCR_0 (#x060), SYNCPT_0 (#x080)
(defconstant +gicd+          #x50041000)
(defconstant +gicc+          #x50042000)
(defconstant +tmr+           #x60005000) ; TMRUS_CNTR_1US (#x010)
(defconstant +car+           #x60006000) ; OSC_CTRL (#x050), PLLU_BASE (#x0C0), DVFS_REF (#x62C)
(defconstant +flow+          #x60007000) ; HALT_COP_EVENTS (#x004), RAM_REPAIR (#x040)
(defconstant +sb+            #x6000C200)
(defconstant +gpio+          #x6000D000) ; Port X IN (#x53C), Port Y IN (#x630), Port Z IN (#x634)
(defconstant +uarta+         #x70006000) ; LSR (#x014), SPR (#x01C)
(defconstant +i2c1+          #x7000C000) ; SL_CNFG (#x020), FIFO_STATUS (#x060)
(defconstant +i2c5+          #x7000D000) ; BUS_CLEAR_CONFIG (#x084)
(defconstant +pmc-page+      #x7000E000) ; RTC (#x000..), PMC (#x400..)
(defconstant +rtc+           #x7000E000) ; BUSY (#x004), SEC (#x008), SHADOW (#x00C), MS (#x010)
(defconstant +pmc+           #x7000E400)
(defconstant +pmc-toggle+    #x7000E430)
(defconstant +fuse-page+     #x7000F000)
(defconstant +fuse+          #x7000F800) ; CTRL (#x000), SKU_INFO (#x110), ODM4 (#x1D8)
(defconstant +se+            #x70012000) ; OP (#x008), INT (#x010), CFG (#x014), ERR (#x804)
(defconstant +mc+            #x70019000) ; EMEM_CFG (#x050), CLIENT_HOTRESET_STATUS (#x204)
(defconstant +sdmmc-page+    #x700B0000)
(defconstant +sdmmc4+        #x700B0600) ; CAPABILITIES (#x040/#x044), VER (#x0FC), AUTO_CAL (#x1EC)
(defconstant +sysctr+        #x700F0000)

;; TZRAM layout (EL3)
(defconstant +tzram+         #x7C010000)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +el3-unexp+     #x7C011C00)
(defconstant +sp3-base+      #x7C013000)

;; DRAM layout (NS EL2 / EL1 / EL0)
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-irq-spx+   #x80014600) ; VBAR_EL1 + #x280 / #x480
(defconstant +el1-sync-el0t+ #x80014800) ; VBAR_EL1 + #x400 (SVC from EL0t)
(defconstant +el1-unexp+     #x80016000) ; generous room for unified SVC handlers
(defconstant +sp1-base+      #x80018000)
(defconstant +shared+        #x80020000) ; L3[#x20] AP=01 (EL1/EL0 RW)
(defconstant +res-base+      #x80020400) ; +shared+ + #x400, 4 cores x #x100
(defconstant +pt-base+       #x80020800) ; 4 cores x 16B input plaintexts (in +shared+)
(defconstant +rtc-res-base+  #x80020900) ; 4 cores x #x20 (RTC + TMRUS probe results)
(defconstant +bus-res-base+  #x80020980) ; 4 cores x #x80 (SDMMC4/UARTA/I2C/MC/FLOW/CAR/GPIO/FUSE)
(defconstant +tls-base+      #x80021000) ; L3[#x21] AP=01 (EL1/EL0 RW), 4 cores x #x200
(defconstant +kdata+         #x80030000) ; L3[#x30] AP=00 (EL1-only RW)

;; Kernel data offsets (+kdata+)
(defconstant +kd-h1x-lock+   #x000)
(defconstant +kd-se-lock+    #x004)
(defconstant +kd-drv-lock+   #x008)
(defconstant +kd-se-key+     #x010) ; 16B AES-128 key
(defconstant +kd-se-iv+      #x020) ; 16B AES-128-CBC IV
(defconstant +kd-se-ctr+     #x030) ; 16B AES-128-CTR initial counter
(defconstant +kd-se-ll-in+   #x100) ; 12B SE input LL descriptor
(defconstant +kd-se-ll-out+  #x120) ; 12B SE output LL descriptor
(defconstant +kd-se-in-buf+  #x140) ; 16B EL1 staging input
(defconstant +kd-se-ct-buf+  #x160) ; 16B EL1 staging ciphertext
(defconstant +kd-se-pt-buf+  #x180) ; 16B EL1 staging recovered plaintext
(defconstant +kd-se-rng-buf+ #x1A0) ; 16B EL1 staging RNG output

;; Shared Stage-1 4 KiB page tables
(defconstant +pt-l1+         #x80024000)
(defconstant +pt-l2-dev+     #x80025000)
(defconstant +pt-l3-pmc+     #x80026000) ; #x70000000..#x701FFFFF
(defconstant +pt-l2-dram+    #x80027000)
(defconstant +pt-l3-d0+      #x80028000) ; #x80000000..#x801FFFFF
(defconstant +pt-l3-d1+      #x80029000) ; #x80200000..#x803FFFFF
(defconstant +pt-l3-gic+     #x8002A000) ; #x50000000..#x501FFFFF (HOST1X, GICD, GICC)
(defconstant +pt-l3-ppsb+    #x8002B000) ; #x60000000..#x601FFFFF (TMR, CAR, FLOW_CTLR, GPIO)

;; PTE attributes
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
(defconstant +sp0-base+      #x80211000) ; stride #x2000 per core

;; Control register & GIC constants
(defconstant +scr-el3-ns+    #x505)      ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +tcr-val+       #x0000000080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K
(defconstant +mair-val+      #x00000000000000FF) ; AttrIndx0=Normal WB, AttrIndx1=Device-nGnRnE
(defconstant +sctlr-on+      #x00001005) ; I(12) | C(2) | M(0)
(defconstant +cpacr-fpen+    #x00300000) ; FPEN=11
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)

(defconstant +isenabler0+    #x08000010) ; PPI 27 (CNTV) | SGI #4
(defconstant +iprio-r1+      #x00000020) ; ID 4 (SGI #4) = #x20
(defconstant +iprio-r6+      #x20000000) ; ID 27 (CNTV) = #x20

;; Test constants
(defconstant +boot-seed+     #xB2800004)
(defconstant +done-mark+     #xD2800000)
(defconstant +done-magic+    #x53323800) ; "S28\0"
(defconstant +shared-syncpt+ 4)
(defconstant +iters+         4)
(defconstant +rtc-base-sec+  #x65000000)
(defconstant +uart-spr-pat+  #x000000A5)
(defconstant +se-int-done+   #x10)       ; SE_INT_STATUS.OP_DONE (bit 4)
(defconstant +se-int-w1c+    #x1A)       ; IN_DONE | OUT_DONE | OP_DONE

;; Expected live Tegra X1 register values (verified against Slices 276-279)
(defconstant +want-sdmmc-cap0+  #x376CD08C)
(defconstant +want-sdmmc-cap1+  #x10002F73)
(defconstant +want-sdmmc-ver+   #x03030000)
(defconstant +want-sdmmc-acal+  #x00001010)
(defconstant +want-uart-lsr+    #x00000260)
(defconstant +want-i2c1-slcfg+  #x00000004)
(defconstant +want-i2c1-fstat+  #x00000080)
(defconstant +want-i2c5-bclr+   #x00090004)
(defconstant +want-mc-emem+     #x00001000)
(defconstant +want-mc-hrstat+   #xE05ECBCF)
(defconstant +want-flow-cop+    #x40000000)
(defconstant +want-flow-repair+ #x00000003)
(defconstant +want-car-osc+     #x50000000)
(defconstant +want-car-pllu+    #x48011902)
(defconstant +want-car-dvfs+    #xD0000000)
(defconstant +want-gpio-x+      #xE0)
(defconstant +want-gpio-y+      #x01)
(defconstant +want-gpio-z+      #x02)
(defconstant +want-fuse-sku+    #x83)
(defconstant +want-fuse-odm4+   #x204)
(defconstant +want-fuse-ctrl+   #x00040000)
(defconstant +want-ctr-next-w3+ #x00FFFDFC)

;; SE configuration constants (verified against src/dev/soc/tegra/se.lisp)
(defconstant +se-cfg-aes-enc+    #x00001000) ; enc_alg=1 (AES), enc_mode=0 (128), dst=0 (mem)
(defconstant +se-cfg-aes-dec+    #x00000100) ; dec_alg=1 (AES), dec_mode=0 (128), dst=0 (mem)
(defconstant +se-cfg-sha256+     #x05003004) ; enc_mode=5 (SHA-256), enc_alg=3 (SHA), dst=1 (hash regs)
(defconstant +se-cfg-rng+        #x00002000) ; enc_alg=2 (RNG), dst=0 (mem)
(defconstant +se-crypto-cbc-enc+ #x00000144) ; enc=1, iv_sel=0, vct=2, input=0, xor=2 (before)
(defconstant +se-crypto-cbc-dec+ #x00000066) ; enc=0, iv_sel=0, vct=3, input=0, xor=3 (after)
(defconstant +se-crypto-ctr+     #x0000091E) ; ctr_inc=1, enc=1, input=3, xor=3
(defconstant +se-crypto-ecb-enc+ #x00000100) ; enc=1, input=0, xor=0
(defconstant +se-crypto-ecb-dec+ #x00000000) ; enc=0, input=0, xor=0

;; NIST SP 800-38A & FIPS 180-4 vectors (all globals prefixed *s280-*)
(defparameter *s280-aes-key* '(#x16157E2B #xA6D2AE28 #x8815F7AB #x3C4FCF09))
(defparameter *s280-aes-iv*  '(#x03020100 #x07060504 #x0B0A0908 #x0F0E0D0C))
(defparameter *s280-aes-ctr* '(#xF3F2F1F0 #xF7F6F5F4 #xFBFAF9F8 #xFFFEFDFC))
(defparameter *s280-core-pts*
  '((#xE2BEC16B #x969F402E #x117E3DE9 #x2A179373)
    (#xE2BEC16A #x969F402E #x117E3DE9 #x2A179373)
    (#xE2BEC169 #x969F402E #x117E3DE9 #x2A179373)
    (#xE2BEC168 #x969F402E #x117E3DE9 #x2A179373)))
(defparameter *s280-cbc-cts*
  '((#xACAB4976 #x46B21981 #x9B8EE9CE #x7D19E912)
    (#x3DFD4989 #x904E1E6D #xC1BE130B #xA665C010)
    (#xE0BB3D2F #xDB85F965 #xC1FFD443 #x7CF94F11)
    (#x7E49706D #x85D9C7BD #x059E6220 #x96B548A1)))
(defparameter *s280-ctr-cts*
  '((#x91614D87 #x26E320B6 #x6468EF1B #xCEB60D99)
    (#x91614D86 #x26E320B6 #x6468EF1B #xCEB60D99)
    (#x91614D85 #x26E320B6 #x6468EF1B #xCEB60D99)
    (#x91614D84 #x26E320B6 #x6468EF1B #xCEB60D99)))
(defparameter *s280-ecb-cts*
  '((#xB47BD73A #x60367A0D #xF3CA9EA8 #x97EF6624)
    (#x1A587907 #xA1384031 #xFDCA2634 #xD921A29E)
    (#x80693CCA #x376D3AFE #x621C003E #x310D7369)
    (#x843D5DCD #x53355F50 #x177C8428 #x8B2468C7)))
(defparameter *s280-core-shas*
  '((#xA063DF83 #xA8C28A49 #xDAF4AEBA #x0E29EE7B #x2177E851 #x1072944C #x3D299CF7 #x7DC83E7A)
    (#xBA7DD6C4 #x18739251 #x3B36E0E1 #x5B61BDDE #xA0FA8476 #xCD2FE6AA #xEC558EF5 #x41C1D51B)
    (#x41F57850 #x9B7527D4 #x7E9141EE #xFAC71D3D #x6F1A0A9A #xDBD0297B #x9714A96F #x62683575)
    (#xAF958AD1 #x55F37102 #x1D40DA44 #xD735CD32 #x8BD14C81 #x88E9A179 #x1FDFAB17 #x6A9DA698)))

;; Horizon unified driver SVCs
(defconstant +svc-exit+        #x07)
(defconstant +svc-h1x-incr+    #x30)
(defconstant +svc-se-cbc-sha+  #x32)
(defconstant +svc-se-ctr-ecb+  #x35)
(defconstant +svc-soc-probe+   #x38)

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+       #x000) ; 4 words
(defconstant +mb-el2-cur+       #x010) ; 4 words
(defconstant +mb-el1-cur+       #x020) ; 4 words
(defconstant +mb-h1x-cnt+       #x040) ; scalar: SVC #0x30 calls (expect 32)
(defconstant +mb-cbc-sha-cnt+   #x044) ; scalar: SVC #0x32 calls (expect 4)
(defconstant +mb-ctr-ecb-cnt+   #x048) ; scalar: SVC #0x35 calls (expect 4)
(defconstant +mb-probe-cnt+     #x04C) ; scalar: SVC #0x38 calls (expect 4)
(defconstant +mb-svc-done-cnt+  #x060) ; scalar
(defconstant +mb-done-flag+     #x064) ; scalar
(defconstant +mb-unexp-cnt+     #x068) ; scalar
(defconstant +mb-unexp-esr+     #x06C) ; scalar
(defconstant +mb-unexp-el+      #x070) ; scalar
(defconstant +mb-bar-done+      #x0FC) ; scalar

;; Per-core completion record offsets (+res-base+ + core_id * #x100)
(defconstant +rec-own-last+     #x00)
(defconstant +rec-shr-last+     #x04)
(defconstant +rec-iters+        #x08)
(defconstant +rec-magic+        #x0C)  ; #x53323800 | core_id
(defconstant +rec-core-id+      #x10)
(defconstant +rec-cbc-ct+       #x14)  ; 4 words
(defconstant +rec-cbc-dec+      #x24)  ; 4 words
(defconstant +rec-sha+          #x34)  ; 8 words
(defconstant +rec-rng0+         #x54)
(defconstant +rec-cbc-enc-int+  #x58)
(defconstant +rec-cbc-enc-err+  #x5C)
(defconstant +rec-cbc-dec-int+  #x60)
(defconstant +rec-cbc-dec-err+  #x64)
(defconstant +rec-sha-int+      #x68)
(defconstant +rec-sha-err+      #x6C)
(defconstant +rec-rng-int+      #x70)
(defconstant +rec-rng-err+      #x74)
(defconstant +rec-ctr-ct+       #x78)  ; 4 words
(defconstant +rec-ctr-dec+      #x88)  ; 4 words
(defconstant +rec-ecb-ct+       #x98)  ; 4 words
(defconstant +rec-ecb-dec+      #xA8)  ; 4 words
(defconstant +rec-ctr-w3+       #xB8)
(defconstant +rec-ctr-enc-int+  #xBC)
(defconstant +rec-ctr-enc-err+  #xC0)
(defconstant +rec-ctr-dec-int+  #xC4)
(defconstant +rec-ctr-dec-err+  #xC8)
(defconstant +rec-ecb-enc-int+  #xCC)
(defconstant +rec-ecb-enc-err+  #xD0)
(defconstant +rec-ecb-dec-int+  #xD4)
(defconstant +rec-ecb-dec-err+  #xD8)

;; Per-core RTC + TMRUS probe offsets (+rtc-res-base+ + core_id * #x20)
(defconstant +rtc-busy+         #x00)
(defconstant +rtc-sec+          #x04)
(defconstant +rtc-shadow+       #x08)
(defconstant +rtc-ms+           #x0C)
(defconstant +rtc-tmrus+        #x10)

;; Per-core SoC bus probe offsets (+bus-res-base+ + core_id * #x80)
(defconstant +bus-sdmmc-cap0+   #x00)
(defconstant +bus-sdmmc-cap1+   #x04)
(defconstant +bus-sdmmc-ver+    #x08)
(defconstant +bus-sdmmc-acal+   #x0C)
(defconstant +bus-uart-spr+     #x10)
(defconstant +bus-uart-lsr+     #x14)
(defconstant +bus-i2c1-slcfg+   #x18)
(defconstant +bus-i2c1-fstat+   #x1C)
(defconstant +bus-i2c5-bclr+    #x20)
(defconstant +bus-mc-emem+      #x24)
(defconstant +bus-mc-hrstat+    #x28)
(defconstant +bus-flow-cop+     #x2C)
(defconstant +bus-flow-repair+  #x30)
(defconstant +bus-car-osc+      #x34)
(defconstant +bus-car-pllu+     #x38)
(defconstant +bus-car-dvfs+     #x3C)
(defconstant +bus-gpio-x+       #x40)
(defconstant +bus-gpio-y+       #x44)
(defconstant +bus-gpio-z+       #x48)
(defconstant +bus-fuse-sku+     #x4C)
(defconstant +bus-fuse-odm4+    #x50)
(defconstant +bus-fuse-ctrl+    #x54)

;; Memory helpers
(defun r32 (pa)     (logand (soc-read32 pa) #xFFFFFFFF))
(defun w32 (pa val) (soc-write32 pa (logand val #xFFFFFFFF) +all+))
(defun w64 (pa val)
  (w32 pa (logand val #xFFFFFFFF))
  (w32 (+ pa 4) (logand (ash val -32) #xFFFFFFFF)))
(defun read-words (base n)
  (let ((acc nil))
    (dotimes (i n (nreverse acc))
      (push (r32 (+ base (* i 4))) acc))))

;; ARM7TDMI helpers
(defconstant +arm-b-self+ #xEAFFFFFE)
(defun arm-ldr (rd rn off) (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off) (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))

;; AArch64 encoders
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-wfe ()                 #xD503205F)
(defun a64-sev ()                 #xD503209F)
(defun a64-tlbi-vmalle1 ()        #xD508871F)
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-cs (off-words)       (logior #x54000002 (ash (logand off-words #x7FFFF) 5)))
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
(defun a64-lslv-w (rd rn rm)      (logior #x1AC02000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-ubfm-x (rd rn ir is)
  (logior #xD3400000 (ash (logand ir #x3F) 16) (ash (logand is #x3F) 10) (ash rn 5) rd))
(defun a64-ubfx-x (rd rn lsb w)   (a64-ubfm-x rd rn lsb (+ lsb w -1)))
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

;; Emitter
(defvar *s280-emit-pc* 0)
(defun emit-at (addr) (setq *s280-emit-pc* addr))
(defun patch32 (addr insn) (w32 addr insn))
(defun emit (insn)
  (w32 *s280-emit-pc* insn)
  (incf *s280-emit-pc* 4))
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
(defun emit-copy-words (dst-reg src-reg n tmp-reg)
  (dotimes (i n)
    (let ((off (* i 4)))
      (emit (a64-ldrw tmp-reg src-reg off))
      (emit (a64-strw tmp-reg dst-reg off)))))
(defun emit-load-se-key (se-reg tmp1 tmp2)
  (emit-imm32 tmp1 (+ +kdata+ +kd-se-key+))
  (dotimes (w 4)
    (emit-imm32 tmp2 w)
    (emit (a64-strw tmp2 se-reg #x31C))                 ; SE_CRYPTO_KEYTABLE_ADDR
    (emit (a64-ldrw tmp2 tmp1 (* w 4)))
    (emit (a64-strw tmp2 se-reg #x320))))               ; SE_CRYPTO_KEYTABLE_DATA
(defun emit-load-se-ctr-from (se-reg src-addr tmp1 tmp2)
  (emit-imm32 tmp1 src-addr)
  (dotimes (w 4)
    (emit (a64-ldrw tmp2 tmp1 (* w 4)))
    (emit (a64-strw tmp2 se-reg (+ #x308 (* w 4))))))   ; SE_CRYPTO_LINEAR_CTR_0..3
(defun emit-se-ll-setup (se-reg in-addr out-addr tmp1 tmp2)
  (emit-imm32 tmp1 (+ +kdata+ +kd-se-ll-in+))
  (emit-imm32 tmp2 in-addr)
  (emit (a64-strw tmp2 tmp1 4))
  (emit (a64-strw tmp1 se-reg #x018))                   ; SE_IN_LL_ADDR
  (emit-imm32 tmp1 (+ +kdata+ +kd-se-ll-out+))
  (emit-imm32 tmp2 out-addr)
  (emit (a64-strw tmp2 tmp1 4))
  (emit (a64-strw tmp1 se-reg #x024)))                  ; SE_OUT_LL_ADDR
(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (let ((loop *s280-emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop *s280-emit-pc*) -2)))))
(defun emit-spin-lock (lock-addr-reg tmp-reg status-reg)
  (let ((acq *s280-emit-pc*))
    (emit (a64-ldaxr-w tmp-reg lock-addr-reg))
    (emit (a64-cbnz-w tmp-reg 0))
    (let ((b-wait (- *s280-emit-pc* 4)))
      (emit-imm32 tmp-reg 1)
      (emit (a64-stlxr-w status-reg tmp-reg lock-addr-reg))
      (emit (a64-cbnz-w status-reg (ash (- acq *s280-emit-pc*) -2)))
      (let ((b-done *s280-emit-pc*)) (emit 0)
        (patch32 b-wait (a64-cbnz-w tmp-reg (ash (- *s280-emit-pc* b-wait) -2)))
        (emit (a64-wfe))
        (emit (a64-b (ash (- acq *s280-emit-pc*) -2)))
        (patch32 b-done (a64-b (ash (- *s280-emit-pc* b-done) -2)))))))
(defun emit-spin-unlock (lock-addr-reg tmp-reg status-reg)
  (let ((rel *s280-emit-pc*))
    (emit (a64-ldaxr-w tmp-reg lock-addr-reg))
    (emit (a64-stlxr-w status-reg 31 lock-addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- rel *s280-emit-pc*) -2))))
  (emit (a64-dsb-ish))
  (emit (a64-sev)))
(defun emit-barrier (mb-off)
  (emit-imm32 9 (+ +shared+ mb-off))
  (emit-atomic-inc 9 10 11)
  (emit (a64-dsb-ish))
  (let ((spin *s280-emit-pc*))
    (emit (a64-ldrw 10 9 0))
    (emit (a64-cmp-w-imm 10 4))
    (emit (a64-b-ne (ash (- spin *s280-emit-pc*) -2)))))
(defun emit-bpmp-store-lit (addr-idx val-idx)
  (emit (arm-ldr 1 0 (* addr-idx 4)))
  (emit (arm-ldr 2 0 (* val-idx 4)))
  (emit (arm-str 2 1 0)))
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

;; Shared Stage-1 4 KiB identity page tables (all 15 Device MMIO pages EL1-only AP=00)
(defun build-page-tables ()
  (dolist (pg (list +pt-l1+ +pt-l2-dev+ +pt-l3-pmc+ +pt-l2-dram+
                    +pt-l3-d0+ +pt-l3-d1+ +pt-l3-gic+ +pt-l3-ppsb+))
    (dotimes (i 1024)
      (w32 (+ pg (* i 4)) 0)))
  (w64 (+ +pt-l1+ (* 1 8)) (logior +pt-l2-dev+ +pte-table+))
  (w64 (+ +pt-l1+ (* 2 8)) (logior +pt-l2-dram+ +pte-table+))
  ;; Device: HOST1X (#x50003000), GICD (#x50041000), GICC (#x50042000)
  (w64 (+ +pt-l2-dev+ (* 128 8)) (logior +pt-l3-gic+ +pte-table+))
  (w64 (+ +pt-l3-gic+ (* 3 8))   (logior +host1x-p3+ +pte-el1-dev+))
  (w64 (+ +pt-l3-gic+ (* 65 8))  (logior +gicd+ +pte-el1-dev+))
  (w64 (+ +pt-l3-gic+ (* 66 8))  (logior +gicc+ +pte-el1-dev+))
  ;; Device: TMR (#x60005000), CAR (#x60006000), FLOW_CTLR (#x60007000), GPIO (#x6000D000)
  (w64 (+ +pt-l2-dev+ (* 256 8)) (logior +pt-l3-ppsb+ +pte-table+))
  (w64 (+ +pt-l3-ppsb+ (* 5 8))  (logior +tmr+ +pte-el1-dev+))
  (w64 (+ +pt-l3-ppsb+ (* 6 8))  (logior +car+ +pte-el1-dev+))
  (w64 (+ +pt-l3-ppsb+ (* 7 8))  (logior +flow+ +pte-el1-dev+))
  (w64 (+ +pt-l3-ppsb+ (* 13 8)) (logior +gpio+ +pte-el1-dev+))
  ;; Device: UARTA (#x70006000), I2C1 (#x7000C000), I2C5 (#x7000D000),
  ;;         PMC/RTC (#x7000E000), FUSE (#x7000F000), SE (#x70012000),
  ;;         MC (#x70019000), SDMMC4 (#x700B0000)
  (w64 (+ +pt-l2-dev+ (* 384 8))   (logior +pt-l3-pmc+ +pte-table+))
  (w64 (+ +pt-l3-pmc+ (* 6 8))     (logior +uarta+ +pte-el1-dev+))
  (w64 (+ +pt-l3-pmc+ (* 12 8))    (logior +i2c1+ +pte-el1-dev+))
  (w64 (+ +pt-l3-pmc+ (* 13 8))    (logior +i2c5+ +pte-el1-dev+))
  (w64 (+ +pt-l3-pmc+ (* 14 8))    (logior +pmc-page+ +pte-el1-dev+))
  (w64 (+ +pt-l3-pmc+ (* 15 8))    (logior +fuse-page+ +pte-el1-dev+))
  (w64 (+ +pt-l3-pmc+ (* 18 8))    (logior +se+ +pte-el1-dev+))
  (w64 (+ +pt-l3-pmc+ (* 25 8))    (logior +mc+ +pte-el1-dev+))
  (w64 (+ +pt-l3-pmc+ (* #xB0 8))  (logior +sdmmc-page+ +pte-el1-dev+))
  ;; DRAM d0/d1
  (w64 (+ +pt-l2-dram+ (* 0 8)) (logior +pt-l3-d0+ +pte-table+))
  (w64 (+ +pt-l2-dram+ (* 1 8)) (logior +pt-l3-d1+ +pte-table+))
  (dotimes (i 512)
    (w64 (+ +pt-l3-d0+ (* i 8)) (logior (+ #x80000000 (ash i 12)) +pte-el1-rw+))
    (w64 (+ +pt-l3-d1+ (* i 8)) (logior (+ #x80200000 (ash i 12)) +pte-el0-rw+)))
  ;; User RW pages in d0: +shared+ and +tls-base+ (+kdata+ stays EL1-only AP=00!)
  (w64 (+ +pt-l3-d0+ (* #x20 8)) (logior +shared+ +pte-el0-rw+))
  (w64 (+ +pt-l3-d0+ (* #x21 8)) (logior +tls-base+ +pte-el0-rw+)))

;; Stage 1: BPMP ARM7TDMI wakes CCPLEX Core 0 and halts
(defun emit-bpmp-program ()
  (put-bpmp-lits (list (+ +pmc+ #x050)                  ; 0: PMC_SCRATCH0
                       +boot-seed+                      ; 1: boot seed
                       (+ +flow+ #x40)                  ; 2: FLOW_CTLR_RAM_REPAIR
                       1                                ; 3: 1
                       +pmc-toggle+                     ; 4: PMC_PWRGATE_TOGGLE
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
  ;; R0 = +iram-lit+ (#x40010800)
  (emit #xE3A00101)
  (emit #xE3800801)
  (emit #xE3800C08)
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

;; Stage 2a: 4-Core EL3 (GICv2 + SYSCTR + release Cores 1..3 -> NS EL2h)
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
  (emit (a64-msr 3 6 12 0 0 9))
  (emit-imm32 9 0)
  (emit (a64-msr 3 6 1 1 2 9))                          ; CPTR_EL3 = 0
  (emit-imm32 9 +scr-el3-ns+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3 = #x505
  (emit (a64-isb))

  ;; Core 0 enables GICD, SYSCTR, and releases Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *s280-emit-pc*))
    (emit 0)
    (emit-imm32 8 +gicd+)
    (emit-imm32 9 3)
    (emit (a64-strw 9 8 #x000))
    (emit-imm32 11 +sysctr+)
    (emit-imm32 9 1)
    (emit (a64-strw 9 11 0))                            ; SYSCTR enable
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
    (patch32 b-sec (a64-b-ne (ash (- *s280-emit-pc* b-sec) -2))))

  ;; Per-core banked GICv2 config & GICC enable
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))
  (emit-imm32 9 +isenabler0+)
  (emit (a64-strw 9 8 #x100))
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))
  (emit-imm32 9 #x0B)
  (emit (a64-strw 9 8 #x000))

  ;; Drop EL3 -> NS EL2h
  (emit-imm32 9 #x3C9)
  (emit (a64-msr 3 6 4 0 0 9))
  (emit-imm32 9 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 9))
  (emit (a64-isb))
  (emit (a64-eret))

  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el3+ off +el3-unexp+))
  (emit-unexp-handler +el3-unexp+ 6))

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
  (emit-imm32 9 (ash 1 31))                             ; HCR_EL2.RW = 1
  (emit (a64-msr 3 4 1 1 0 9))
  (emit-imm32 9 3)
  (emit (a64-msr 3 4 14 1 0 9))                         ; CNTHCTL_EL2
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 14 0 3 9))                         ; CNTVOFF_EL2 = 0
  (emit-imm32 9 #x3C5)
  (emit (a64-msr 3 4 4 0 0 9))
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))
  (emit (a64-isb))
  (emit (a64-eret))

  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el2+ off +el2-unexp+))
  (emit-unexp-handler +el2-unexp+ 4))

;; Stage 3: 4-Core EL0t user (no MPIDR_EL1 read; core_id passed in X0)
(defun emit-el0-user ()
  (emit-at +el0-entry+)
  (emit (a64-add-x-imm 19 0 0))                         ; X19 = core_id
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +res-base+)
  (emit (a64-add-x-lsl 21 21 19 8))                     ; X21 = &res[core_id]

  ;; 1) SVC #0x30: Host1x syncpoints 0..3 (4 each) + shared syncpoint 4 (16 total)
  (dotimes (it +iters+)
    (declare (ignore it))
    (emit (a64-add-x-imm 0 19 0))
    (emit (a64-svc +svc-h1x-incr+))
    (emit (a64-strw 0 21 +rec-own-last+))
    (emit-imm32 0 +shared-syncpt+)
    (emit (a64-svc +svc-h1x-incr+))
    (emit (a64-strw 0 21 +rec-shr-last+)))
  (emit-imm32 9 +iters+)
  (emit (a64-strw 9 21 +rec-iters+))

  ;; 2) SVC #0x32: SeAesCbcAndSha256(pt, cbc_ct, cbc_dec, sha) -> X0..X8
  (emit-imm32 9 +pt-base+)
  (emit (a64-add-x-lsl 0 9 19 4))
  (emit (a64-add-x-imm 1 21 +rec-cbc-ct+))
  (emit (a64-add-x-imm 2 21 +rec-cbc-dec+))
  (emit (a64-add-x-imm 3 21 +rec-sha+))
  (emit (a64-svc +svc-se-cbc-sha+))
  (emit (a64-strw 0 21 +rec-rng0+))
  (emit (a64-strw 1 21 +rec-sha-int+))
  (emit (a64-strw 2 21 +rec-sha-err+))
  (emit (a64-strw 3 21 +rec-rng-int+))
  (emit (a64-strw 4 21 +rec-cbc-enc-int+))
  (emit (a64-strw 5 21 +rec-cbc-enc-err+))
  (emit (a64-strw 6 21 +rec-cbc-dec-int+))
  (emit (a64-strw 7 21 +rec-cbc-dec-err+))
  (emit (a64-strw 8 21 +rec-rng-err+))

  ;; 3) SVC #0x35: SeAesCtrAndEcb(pt, ctr_ct, ctr_dec, ecb_ct, ecb_dec) -> X0..X8
  (emit-imm32 9 +pt-base+)
  (emit (a64-add-x-lsl 0 9 19 4))
  (emit (a64-add-x-imm 1 21 +rec-ctr-ct+))
  (emit (a64-add-x-imm 2 21 +rec-ctr-dec+))
  (emit (a64-add-x-imm 3 21 +rec-ecb-ct+))
  (emit (a64-add-x-imm 4 21 +rec-ecb-dec+))
  (emit (a64-svc +svc-se-ctr-ecb+))
  (emit (a64-strw 0 21 +rec-ctr-w3+))
  (emit (a64-strw 1 21 +rec-ctr-dec-int+))
  (emit (a64-strw 2 21 +rec-ctr-dec-err+))
  (emit (a64-strw 3 21 +rec-ecb-dec-int+))
  (emit (a64-strw 4 21 +rec-ecb-dec-err+))
  (emit (a64-strw 5 21 +rec-ctr-enc-int+))
  (emit (a64-strw 6 21 +rec-ctr-enc-err+))
  (emit (a64-strw 7 21 +rec-ecb-enc-int+))
  (emit (a64-strw 8 21 +rec-ecb-enc-err+))

  ;; 4) SVC #0x38: SocFullBusProbe(bus_out, rtc_out)
  (emit-imm32 9 +bus-res-base+)
  (emit (a64-add-x-lsl 0 9 19 7))                       ; stride #x80
  (emit-imm32 9 +rtc-res-base+)
  (emit (a64-add-x-lsl 1 9 19 5))                       ; stride #x20
  (emit (a64-svc +svc-soc-probe+))

  (emit-barrier +mb-bar-done+)

  ;; Record magic, core_id, and exit via SVC #0x07
  (emit-imm32 9 +done-magic+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-strw 9 21 +rec-magic+))
  (emit (a64-strw 19 21 +rec-core-id+))
  (emit (a64-svc +svc-exit+))
  (emit (a64-b 0)))

;; Stage 2c: 4-Core Horizon EL1 Kernel (Unified Slices 276-279 Driver SVCs)
(defun emit-ccplex-el1 ()
  (emit-at +el1-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp1-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el1-cur+))                   ; CurrentEL = 4
  (emit-imm32 9 +vbar-el1+)
  (emit (a64-msr 3 0 12 0 0 9))                         ; VBAR_EL1
  (emit-imm32 9 +cpacr-fpen+)
  (emit (a64-msr 3 0 1 0 2 9))                          ; CPACR_EL1
  (emit-imm32 9 1)
  (emit (a64-msr 3 0 14 1 0 9))                         ; CNTKCTL_EL1.EL0PCTEN = 1

  ;; Enable Stage-1 MMU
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

  ;; NS GICv2 per-core interface
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +iprio-r1+)
  (emit (a64-strw 9 8 #x404))
  (emit-imm32 9 +iprio-r6+)
  (emit (a64-strw 9 8 #x418))

  ;; Per-core TPIDRRO_EL0 & SP_EL0, pass X0 = core_id, ERET to EL0t
  (emit-imm32 9 +tls-base+)
  (emit (a64-add-x-lsl 9 9 19 9))
  (emit (a64-msr 3 3 13 0 3 9))
  (emit-imm32 9 +sp0-base+)
  (emit (a64-add-x-lsl 9 9 19 13))
  (emit (a64-msr 3 0 4 1 0 9))
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = EL0t, DAIF unmasked
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))
  (emit (a64-add-x-imm 0 19 0))                         ; X0 = core_id
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL1 vectors
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x300 #x380 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x280 +el1-irq-spx+)
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)
  (emit-vec-branch +vbar-el1+ #x480 +el1-irq-spx+)
  (emit-unexp-handler +el1-unexp+ 0)

  ;; Spurious-safe SPx IRQ handler (VBAR_EL1 + #x280 / #x480)
  (emit-at +el1-irq-spx+)
  (emit-imm32 26 +gicc+)
  (emit (a64-ldrw 27 26 #x00C))
  (emit-imm32 28 #x3FF)
  (emit (a64-and-x 28 27 28))
  (emit (a64-cmp-w-imm 28 #x3FF))
  (let ((b-unexp-irq *s280-emit-pc*)) (emit 0)
    (emit (a64-eret))
    (patch32 b-unexp-irq (a64-b-ne (ash (- +el1-unexp+ b-unexp-irq) -2))))

  ;; ------------------------------------------------------------------
  ;; Lower-EL Sync Handler (VBAR_EL1 + #x400):
  ;;   SVC #0x30 (Host1x), #0x32 (CBC+SHA256+RNG), #0x35 (CTR+ECB),
  ;;   #0x38 (Full SoC Bus Probe), #0x07 (ExitProcess).
  ;; Preserves X19..X23 across all SVCs!
  ;; ------------------------------------------------------------------
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 14))                         ; X14 = ESR_EL1
  (emit (a64-ubfx-x 15 14 26 6))                        ; EC
  (emit (a64-cmp-w-imm 15 #x15))                        ; SVC64
  (let ((b-unexp *s280-emit-pc*)) (emit 0)
    (emit (a64-ubfx-x 15 14 0 16))                      ; imm16

    ;; SVC #0x30: NvHostSyncptIncr(X0 = syncpt_id < 32) -> X0 = new value
    (emit (a64-cmp-w-imm 15 +svc-h1x-incr+))
    (let ((b-next *s280-emit-pc*)) (emit 0)
      (emit (a64-cmp-w-imm 0 32))
      (let ((b-oob *s280-emit-pc*)) (emit 0)
        (emit-imm32 9 (+ +kdata+ +kd-h1x-lock+))
        (emit-spin-lock 9 10 11)
        (emit-imm32 10 +host1x-p3+)
        (emit-imm32 11 1)
        (emit (a64-lslv-w 11 11 0))                     ; W11 = 1 << syncpt_id
        (emit (a64-strw 11 10 #x060))                   ; HOST1X_SYNC_SYNCPT_CPU_INCR_0
        (emit (a64-add-x-lsl 12 10 0 2))                ; X12 = +host1x-p3+ + 4 * syncpt_id
        (emit (a64-ldrw 0 12 #x080))                    ; W0 = SYNCPT_n
        (emit-imm32 13 (+ +shared+ +mb-h1x-cnt+))
        (emit-atomic-inc 13 14 15)
        (emit-spin-unlock 9 10 11)
        (emit (a64-eret))
        (patch32 b-oob (a64-b-cs (ash (- +el1-unexp+ b-oob) -2))))
      (patch32 b-next (a64-b-ne (ash (- *s280-emit-pc* b-next) -2))))

    ;; SVC #0x32: SeAesCbcAndSha256(X0=pt, X1=cbc_ct, X2=cbc_dec, X3=sha)
    ;;   -> X0=rng0, X1=sha_int, X2=sha_err, X3=rng_int,
    ;;      X4=cbc_enc_int, X5=cbc_enc_err, X6=cbc_dec_int, X7=cbc_dec_err, X8=rng_err
    (emit (a64-cmp-w-imm 15 +svc-se-cbc-sha+))
    (let ((b-next *s280-emit-pc*)) (emit 0)
      (emit-imm32 9 (+ +kdata+ +kd-se-lock+))
      (emit-spin-lock 9 10 11)
      (emit-imm32 10 +se+)
      ;; Copy 16B plaintext from EL0 [X0] into EL1 staging buffer
      (emit-imm32 11 (+ +kdata+ +kd-se-in-buf+))
      (emit-copy-words 11 0 4 12)
      ;; Load AES-128 key & original IV (keytable slot 0 words 8..11)
      (emit-load-se-key 10 11 12)
      (emit-imm32 11 (+ +kdata+ +kd-se-iv+))
      (dotimes (w 4)
        (emit-imm32 12 (+ 8 w))
        (emit (a64-strw 12 10 #x31C))
        (emit (a64-ldrw 12 11 (* w 4)))
        (emit (a64-strw 12 10 #x320)))
      ;; AES-128-CBC encrypt: in-buf -> ct-buf -> [X1]
      (emit-se-ll-setup 10 (+ +kdata+ +kd-se-in-buf+) (+ +kdata+ +kd-se-ct-buf+) 11 12)
      (emit-imm32 12 +se-cfg-aes-enc+)
      (emit (a64-strw 12 10 #x014))
      (emit-imm32 12 +se-crypto-cbc-enc+)
      (emit (a64-strw 12 10 #x304))
      (emit-imm32 12 0)
      (emit (a64-strw 12 10 #x318))
      (emit-imm32 12 1)
      (emit (a64-strw 12 10 #x008))
      (emit (a64-ldrw 4 10 #x010))                      ; W4 = cbc_enc_int
      (emit (a64-ldrw 5 10 #x804))                      ; W5 = cbc_enc_err
      (emit-imm32 12 +se-int-w1c+)
      (emit (a64-strw 12 10 #x010))
      (emit-imm32 11 (+ +kdata+ +kd-se-ct-buf+))
      (emit-copy-words 1 11 4 12)
      ;; AES-128-CBC decrypt: ct-buf -> pt-buf -> [X2]
      (emit-se-ll-setup 10 (+ +kdata+ +kd-se-ct-buf+) (+ +kdata+ +kd-se-pt-buf+) 11 12)
      (emit-imm32 12 +se-cfg-aes-dec+)
      (emit (a64-strw 12 10 #x014))
      (emit-imm32 12 +se-crypto-cbc-dec+)
      (emit (a64-strw 12 10 #x304))
      (emit-imm32 12 0)
      (emit (a64-strw 12 10 #x318))
      (emit-imm32 12 1)
      (emit (a64-strw 12 10 #x008))
      (emit (a64-ldrw 6 10 #x010))                      ; W6 = cbc_dec_int
      (emit (a64-ldrw 7 10 #x804))                      ; W7 = cbc_dec_err
      (emit-imm32 12 +se-int-w1c+)
      (emit (a64-strw 12 10 #x010))
      (emit-imm32 11 (+ +kdata+ +kd-se-pt-buf+))
      (emit-copy-words 2 11 4 12)
      ;; SHA-256 on in-buf (128 bits) -> SE_HASH_RESULT_0..7 -> [X3]
      (emit-imm32 12 +se-cfg-sha256+)
      (emit (a64-strw 12 10 #x014))
      (emit-imm32 12 1)
      (emit (a64-strw 12 10 #x200))                     ; SE_SHA_CONFIG = INIT
      (emit-imm32 12 128)
      (emit (a64-strw 12 10 #x204))                     ; SE_SHA_MSG_LENGTH_0 = 128
      (emit (a64-strw 12 10 #x214))                     ; SE_SHA_MSG_LEFT_0   = 128
      (emit-imm32 12 0)
      (emit (a64-strw 12 10 #x208))                     ; SE_SHA_MSG_LENGTH_1 = 0
      (emit (a64-strw 12 10 #x218))                     ; SE_SHA_MSG_LEFT_1   = 0
      (emit-imm32 11 (+ +kdata+ +kd-se-ll-in+))
      (emit-imm32 12 (+ +kdata+ +kd-se-in-buf+))
      (emit (a64-strw 12 11 4))
      (emit (a64-strw 11 10 #x018))                     ; SE_IN_LL_ADDR
      (emit-imm32 12 1)
      (emit (a64-strw 12 10 #x008))
      (emit (a64-ldrw 1 10 #x010))                      ; W1 = sha_int
      (emit (a64-ldrw 2 10 #x804))                      ; W2 = sha_err
      (emit-imm32 12 +se-int-w1c+)
      (emit (a64-strw 12 10 #x010))
      (dotimes (i 8)
        (let ((off (* i 4)))
          (emit (a64-ldrw 12 10 (+ #x030 off)))
          (emit (a64-strw 12 3 off))))
      ;; SE RNG -> rng0 in W0, rng_int in W3, rng_err in W8
      (emit-imm32 12 +se-cfg-rng+)
      (emit (a64-strw 12 10 #x014))
      (emit-imm32 12 0)
      (emit (a64-strw 12 10 #x304))                     ; SE_CRYPTO_CONFIG = 0
      (emit (a64-strw 12 10 #x318))                     ; SE_CRYPTO_LAST_BLOCK = 0
      (emit (a64-strw 12 10 #x018))                     ; SE_IN_LL_ADDR = 0
      (emit-imm32 11 (+ +kdata+ +kd-se-ll-out+))
      (emit-imm32 12 (+ +kdata+ +kd-se-rng-buf+))
      (emit (a64-strw 12 11 4))
      (emit (a64-strw 11 10 #x024))                     ; SE_OUT_LL_ADDR
      (emit-imm32 12 1)
      (emit (a64-strw 12 10 #x008))
      (emit (a64-ldrw 3 10 #x010))                      ; W3 = rng_int
      (emit (a64-ldrw 8 10 #x804))                      ; W8 = rng_err
      (emit-imm32 12 +se-int-w1c+)
      (emit (a64-strw 12 10 #x010))
      (emit-imm32 12 (+ +kdata+ +kd-se-rng-buf+))
      (emit (a64-ldrw 0 12 0))                          ; W0 = rng0
      (emit-imm32 13 (+ +shared+ +mb-cbc-sha-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit-spin-unlock 9 10 11)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s280-emit-pc* b-next) -2))))

    ;; SVC #0x35: SeAesCtrAndEcb(X0=pt, X1=ctr_ct, X2=ctr_dec, X3=ecb_ct, X4=ecb_dec)
    ;;   -> X0=ctr_w3, X1=ctr_dec_int, X2=ctr_dec_err, X3=ecb_dec_int, X4=ecb_dec_err,
    ;;      X5=ctr_enc_int, X6=ctr_enc_err, X7=ecb_enc_int, X8=ecb_enc_err
    (emit (a64-cmp-w-imm 15 +svc-se-ctr-ecb+))
    (let ((b-next *s280-emit-pc*)) (emit 0)
      (emit-imm32 9 (+ +kdata+ +kd-se-lock+))
      (emit-spin-lock 9 10 11)
      (emit-imm32 10 +se+)
      ;; Copy 16B plaintext from EL0 [X0] into EL1 staging buffer
      (emit-imm32 11 (+ +kdata+ +kd-se-in-buf+))
      (emit-copy-words 11 0 4 12)
      ;; Load AES-128 key & initial linear counter
      (emit-load-se-key 10 11 12)
      (emit-load-se-ctr-from 10 (+ +kdata+ +kd-se-ctr+) 11 12)
      ;; AES-128-CTR encrypt: in-buf -> ct-buf -> [X1]
      (emit-se-ll-setup 10 (+ +kdata+ +kd-se-in-buf+) (+ +kdata+ +kd-se-ct-buf+) 11 12)
      (emit-imm32 12 +se-cfg-aes-enc+)
      (emit (a64-strw 12 10 #x014))
      (emit-imm32 12 +se-crypto-ctr+)
      (emit (a64-strw 12 10 #x304))
      (emit-imm32 12 0)
      (emit (a64-strw 12 10 #x318))
      (emit-imm32 12 1)
      (emit (a64-strw 12 10 #x008))
      (emit (a64-ldrw 5 10 #x010))                      ; W5 = ctr_enc_int
      (emit (a64-ldrw 6 10 #x804))                      ; W6 = ctr_enc_err
      (emit (a64-ldrw 0 10 #x314))                      ; W0 = incremented CTR word 3
      (emit-imm32 12 +se-int-w1c+)
      (emit (a64-strw 12 10 #x010))
      (emit-imm32 11 (+ +kdata+ +kd-se-ct-buf+))
      (emit-copy-words 1 11 4 12)
      ;; Reload CTR & AES-128-CTR decrypt: ct-buf -> pt-buf -> [X2]
      (emit-load-se-ctr-from 10 (+ +kdata+ +kd-se-ctr+) 11 12)
      (emit-se-ll-setup 10 (+ +kdata+ +kd-se-ct-buf+) (+ +kdata+ +kd-se-pt-buf+) 11 12)
      (emit-imm32 12 +se-cfg-aes-enc+)
      (emit (a64-strw 12 10 #x014))
      (emit-imm32 12 +se-crypto-ctr+)
      (emit (a64-strw 12 10 #x304))
      (emit-imm32 12 0)
      (emit (a64-strw 12 10 #x318))
      (emit-imm32 12 1)
      (emit (a64-strw 12 10 #x008))
      (emit-imm32 11 (+ +kdata+ +kd-se-pt-buf+))
      (emit-copy-words 2 11 4 12)
      (emit (a64-ldrw 1 10 #x010))                      ; W1 = ctr_dec_int
      (emit (a64-ldrw 2 10 #x804))                      ; W2 = ctr_dec_err
      (emit-imm32 12 +se-int-w1c+)
      (emit (a64-strw 12 10 #x010))
      ;; AES-128-ECB encrypt: in-buf -> ct-buf -> [X3]
      (emit-se-ll-setup 10 (+ +kdata+ +kd-se-in-buf+) (+ +kdata+ +kd-se-ct-buf+) 11 12)
      (emit-imm32 12 +se-cfg-aes-enc+)
      (emit (a64-strw 12 10 #x014))
      (emit-imm32 12 +se-crypto-ecb-enc+)
      (emit (a64-strw 12 10 #x304))
      (emit-imm32 12 0)
      (emit (a64-strw 12 10 #x318))
      (emit-imm32 12 1)
      (emit (a64-strw 12 10 #x008))
      (emit (a64-ldrw 7 10 #x010))                      ; W7 = ecb_enc_int
      (emit (a64-ldrw 8 10 #x804))                      ; W8 = ecb_enc_err
      (emit-imm32 12 +se-int-w1c+)
      (emit (a64-strw 12 10 #x010))
      (emit-imm32 11 (+ +kdata+ +kd-se-ct-buf+))
      (emit-copy-words 3 11 4 12)
      ;; AES-128-ECB decrypt: ct-buf -> pt-buf -> [X4]
      (emit-se-ll-setup 10 (+ +kdata+ +kd-se-ct-buf+) (+ +kdata+ +kd-se-pt-buf+) 11 12)
      (emit-imm32 12 +se-cfg-aes-dec+)
      (emit (a64-strw 12 10 #x014))
      (emit-imm32 12 +se-crypto-ecb-dec+)
      (emit (a64-strw 12 10 #x304))
      (emit-imm32 12 0)
      (emit (a64-strw 12 10 #x318))
      (emit-imm32 12 1)
      (emit (a64-strw 12 10 #x008))
      (emit-imm32 11 (+ +kdata+ +kd-se-pt-buf+))
      (emit-copy-words 4 11 4 12)
      (emit (a64-ldrw 3 10 #x010))                      ; W3 = ecb_dec_int
      (emit (a64-ldrw 4 10 #x804))                      ; W4 = ecb_dec_err
      (emit-imm32 12 +se-int-w1c+)
      (emit (a64-strw 12 10 #x010))
      (emit-imm32 13 (+ +shared+ +mb-ctr-ecb-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit-spin-unlock 9 10 11)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s280-emit-pc* b-next) -2))))

    ;; SVC #0x38: SocFullBusProbe(X0=bus_out, X1=rtc_out)
    ;; Probes SDMMC4, UARTA, I2C1, I2C5, MC, FLOW_CTLR, CAR, GPIO, FUSE, RTC, TMRUS
    (emit (a64-cmp-w-imm 15 +svc-soc-probe+))
    (let ((b-next *s280-emit-pc*)) (emit 0)
      (emit-imm32 9 (+ +kdata+ +kd-drv-lock+))
      (emit-spin-lock 9 10 11)
      ;; SDMMC4 (#x700B0600)
      (emit-imm32 10 +sdmmc4+)
      (emit (a64-ldrw 12 10 #x040)) (emit (a64-strw 12 0 +bus-sdmmc-cap0+))
      (emit (a64-ldrw 12 10 #x044)) (emit (a64-strw 12 0 +bus-sdmmc-cap1+))
      (emit (a64-ldrw 12 10 #x0FC)) (emit (a64-strw 12 0 +bus-sdmmc-ver+))
      (emit (a64-ldrw 12 10 #x1EC)) (emit (a64-strw 12 0 +bus-sdmmc-acal+))
      ;; UARTA (#x70006000): SPR R/W (#x01C) + LSR (#x014)
      (emit-imm32 10 +uarta+)
      (emit-imm32 11 +uart-spr-pat+)
      (emit (a64-strw 11 10 #x01C))
      (emit (a64-ldrw 12 10 #x01C)) (emit (a64-strw 12 0 +bus-uart-spr+))
      (emit (a64-ldrw 12 10 #x014)) (emit (a64-strw 12 0 +bus-uart-lsr+))
      ;; I2C1 (#x7000C000) & I2C5 (#x7000D000)
      (emit-imm32 10 +i2c1+)
      (emit (a64-ldrw 12 10 #x020)) (emit (a64-strw 12 0 +bus-i2c1-slcfg+))
      (emit (a64-ldrw 12 10 #x060)) (emit (a64-strw 12 0 +bus-i2c1-fstat+))
      (emit-imm32 10 +i2c5+)
      (emit (a64-ldrw 12 10 #x084)) (emit (a64-strw 12 0 +bus-i2c5-bclr+))
      ;; MC (#x70019000)
      (emit-imm32 10 +mc+)
      (emit (a64-ldrw 12 10 #x050)) (emit (a64-strw 12 0 +bus-mc-emem+))
      (emit (a64-ldrw 12 10 #x204)) (emit (a64-strw 12 0 +bus-mc-hrstat+))
      ;; FLOW_CTLR (#x60007000)
      (emit-imm32 10 +flow+)
      (emit (a64-ldrw 12 10 #x004)) (emit (a64-strw 12 0 +bus-flow-cop+))
      (emit (a64-ldrw 12 10 #x040)) (emit (a64-strw 12 0 +bus-flow-repair+))
      ;; CAR (#x60006000)
      (emit-imm32 10 +car+)
      (emit (a64-ldrw 12 10 #x050)) (emit (a64-strw 12 0 +bus-car-osc+))
      (emit (a64-ldrw 12 10 #x0C0)) (emit (a64-strw 12 0 +bus-car-pllu+))
      (emit (a64-ldrw 12 10 #x62C)) (emit (a64-strw 12 0 +bus-car-dvfs+))
      ;; GPIO (#x6000D000)
      (emit-imm32 10 +gpio+)
      (emit (a64-ldrw 12 10 #x53C)) (emit (a64-strw 12 0 +bus-gpio-x+))
      (emit (a64-ldrw 12 10 #x630)) (emit (a64-strw 12 0 +bus-gpio-y+))
      (emit (a64-ldrw 12 10 #x634)) (emit (a64-strw 12 0 +bus-gpio-z+))
      ;; FUSE (#x7000F800)
      (emit-imm32 10 +fuse+)
      (emit (a64-ldrw 12 10 #x110)) (emit (a64-strw 12 0 +bus-fuse-sku+))
      (emit (a64-ldrw 12 10 #x1D8)) (emit (a64-strw 12 0 +bus-fuse-odm4+))
      (emit (a64-ldrw 12 10 #x000)) (emit (a64-strw 12 0 +bus-fuse-ctrl+))
      ;; RTC (#x7000E000) & TMRUS (#x60005000)
      (emit-imm32 10 +rtc+)
      (emit (a64-ldrw 12 10 #x004)) (emit (a64-strw 12 1 +rtc-busy+))
      (emit (a64-ldrw 12 10 #x010)) (emit (a64-strw 12 1 +rtc-ms+))     ; latches shadow
      (emit (a64-ldrw 12 10 #x00C)) (emit (a64-strw 12 1 +rtc-shadow+))
      (emit (a64-ldrw 12 10 #x008)) (emit (a64-strw 12 1 +rtc-sec+))
      (emit-imm32 10 +tmr+)
      (emit (a64-ldrw 12 10 #x010)) (emit (a64-strw 12 1 +rtc-tmrus+))
      (emit-imm32 13 (+ +shared+ +mb-probe-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit-spin-unlock 9 10 11)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s280-emit-pc* b-next) -2))))

    ;; SVC #0x07: ExitProcess
    (emit (a64-cmp-w-imm 15 +svc-exit+))
    (let ((b-unexp2 *s280-emit-pc*)) (emit 0)
      (emit-imm32 13 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit (a64-cmp-w-imm 14 4))
      (let ((b-not4 *s280-emit-pc*)) (emit 0)
        (emit-imm32 13 +pmc+)
        (emit-imm32 14 4)
        (emit (a64-strw 14 13 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 14 +done-mark+)
        (emit (a64-strw 14 13 #x060))                   ; PMC_SCRATCH4 = #xD2800000
        (emit-imm32 13 +shared+)
        (emit-imm32 14 1)
        (emit (a64-strw 14 13 +mb-done-flag+))
        (patch32 b-not4 (a64-b-ne (ash (- *s280-emit-pc* b-not4) -2))))
      (emit (a64-b 0))
      (patch32 b-unexp2 (a64-b-ne (ash (- +el1-unexp+ b-unexp2) -2))))
    (patch32 b-unexp (a64-b-ne (ash (- +el1-unexp+ b-unexp) -2)))))

(defun run-test ()
  (soc-reset)
  (dotimes (i 1024) (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (i 512)  (w32 (+ +tls-base+ (* i 4)) 0))
  (dotimes (i 128)  (w32 (+ +kdata+ (* i 4)) 0))
  ;; Seed live Tegra X1 RTC seconds
  (w32 (+ +rtc+ #x08) +rtc-base-sec+)
  ;; Populate AES-128 key, CBC IV, and CTR initial counter in EL1-only +kdata+
  (dotimes (w 4)
    (w32 (+ +kdata+ +kd-se-key+ (* w 4)) (nth w *s280-aes-key*))
    (w32 (+ +kdata+ +kd-se-iv+  (* w 4)) (nth w *s280-aes-iv*))
    (w32 (+ +kdata+ +kd-se-ctr+ (* w 4)) (nth w *s280-aes-ctr*)))
  ;; Initialize SE linked-list descriptors: {count-1=0, addr=..., size=16}
  (w32 (+ +kdata+ +kd-se-ll-in+  0) 0)
  (w32 (+ +kdata+ +kd-se-ll-in+  4) (+ +kdata+ +kd-se-in-buf+))
  (w32 (+ +kdata+ +kd-se-ll-in+  8) 16)
  (w32 (+ +kdata+ +kd-se-ll-out+ 0) 0)
  (w32 (+ +kdata+ +kd-se-ll-out+ 4) (+ +kdata+ +kd-se-ct-buf+))
  (w32 (+ +kdata+ +kd-se-ll-out+ 8) 16)
  ;; Populate per-core 16-byte plaintexts in +pt-base+
  (dotimes (c 4)
    (let ((pt (nth c *s280-core-pts*))
          (base (+ +pt-base+ (* c 16))))
      (dotimes (w 4)
        (w32 (+ base (* w 4)) (nth w pt)))))
  (build-page-tables)
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-el0-user)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 400000)

  (check "BPMP wrote boot seed, woke Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))

  (check "All 4 cores booted EL3 -> EL2h -> EL1h"
         (list (r32 (+ +shared+ +mb-el3-cur+ 0)) (r32 (+ +shared+ +mb-el3-cur+ 4))
               (r32 (+ +shared+ +mb-el3-cur+ 8)) (r32 (+ +shared+ +mb-el3-cur+ 12))
               (r32 (+ +shared+ +mb-el2-cur+ 0)) (r32 (+ +shared+ +mb-el2-cur+ 4))
               (r32 (+ +shared+ +mb-el2-cur+ 8)) (r32 (+ +shared+ +mb-el2-cur+ 12))
               (r32 (+ +shared+ +mb-el1-cur+ 0)) (r32 (+ +shared+ +mb-el1-cur+ 4))
               (r32 (+ +shared+ +mb-el1-cur+ 8)) (r32 (+ +shared+ +mb-el1-cur+ 12)))
         (list 12 12 12 12
               8 8 8 8
               4 4 4 4))

  ;; 1) Host1x syncpoints (SVC #0x30)
  (let ((ok t))
    (dotimes (c 4)
      (let ((rb (+ +res-base+ (* c #x100))))
        (when (or (/= (r32 (+ rb +rec-own-last+)) +iters+)
                  (< (r32 (+ rb +rec-shr-last+)) 1)
                  (> (r32 (+ rb +rec-shr-last+)) 16)
                  (/= (r32 (+ rb +rec-iters+)) +iters+)
                  (/= (r32 (+ rb +rec-magic+)) (logior +done-magic+ c))
                  (/= (r32 (+ rb +rec-core-id+)) c))
          (setq ok nil))))
    (check "Host1x syncpts (SVC #0x30): per-core=4x4, shared[4]=16, calls=32"
           (list ok
                 (r32 (+ +host1x-p3+ #x080 0))
                 (r32 (+ +host1x-p3+ #x080 4))
                 (r32 (+ +host1x-p3+ #x080 8))
                 (r32 (+ +host1x-p3+ #x080 12))
                 (r32 (+ +host1x-p3+ #x080 16))
                 (r32 (+ +shared+ +mb-h1x-cnt+)))
           (list t 4 4 4 4 16 32)))

  ;; 2) SE AES-128-CBC + SHA-256 + RNG (SVC #0x32)
  (let ((ok t)
        (rngs nil))
    (dotimes (c 4)
      (let* ((rb (+ +res-base+ (* c #x100)))
             (cbc-ct (read-words (+ rb +rec-cbc-ct+) 4))
             (cbc-dec (read-words (+ rb +rec-cbc-dec+) 4))
             (sha (read-words (+ rb +rec-sha+) 8))
             (rng0 (r32 (+ rb +rec-rng0+))))
        (when (or (not (equal cbc-ct (nth c *s280-cbc-cts*)))
                  (not (equal cbc-dec (nth c *s280-core-pts*)))
                  (not (equal sha (nth c *s280-core-shas*)))
                  (zerop rng0)
                  (member rng0 rngs)
                  (zerop (logand (r32 (+ rb +rec-cbc-enc-int+)) +se-int-done+))
                  (/= (r32 (+ rb +rec-cbc-enc-err+)) 0)
                  (zerop (logand (r32 (+ rb +rec-cbc-dec-int+)) +se-int-done+))
                  (/= (r32 (+ rb +rec-cbc-dec-err+)) 0)
                  (zerop (logand (r32 (+ rb +rec-sha-int+)) +se-int-done+))
                  (/= (r32 (+ rb +rec-sha-err+)) 0)
                  (zerop (logand (r32 (+ rb +rec-rng-int+)) +se-int-done+))
                  (/= (r32 (+ rb +rec-rng-err+)) 0))
          (setq ok nil))
        (push rng0 rngs)))
    (check "Tegra SE AES-128-CBC + SHA-256 + RNG (SVC #0x32) bit-exact on all 4 cores"
           (list ok (r32 (+ +shared+ +mb-cbc-sha-cnt+)) (length rngs))
           (list t 4 4)))

  ;; 3) SE AES-128-CTR + AES-128-ECB (SVC #0x35)
  (let ((ok t))
    (dotimes (c 4)
      (let* ((rb (+ +res-base+ (* c #x100)))
             (ctr-ct (read-words (+ rb +rec-ctr-ct+) 4))
             (ctr-dec (read-words (+ rb +rec-ctr-dec+) 4))
             (ecb-ct (read-words (+ rb +rec-ecb-ct+) 4))
             (ecb-dec (read-words (+ rb +rec-ecb-dec+) 4))
             (ctr-w3 (r32 (+ rb +rec-ctr-w3+))))
        (when (or (not (equal ctr-ct (nth c *s280-ctr-cts*)))
                  (not (equal ctr-dec (nth c *s280-core-pts*)))
                  (not (equal ecb-ct (nth c *s280-ecb-cts*)))
                  (not (equal ecb-dec (nth c *s280-core-pts*)))
                  (/= ctr-w3 +want-ctr-next-w3+)
                  (zerop (logand (r32 (+ rb +rec-ctr-enc-int+)) +se-int-done+))
                  (/= (r32 (+ rb +rec-ctr-enc-err+)) 0)
                  (zerop (logand (r32 (+ rb +rec-ctr-dec-int+)) +se-int-done+))
                  (/= (r32 (+ rb +rec-ctr-dec-err+)) 0)
                  (zerop (logand (r32 (+ rb +rec-ecb-enc-int+)) +se-int-done+))
                  (/= (r32 (+ rb +rec-ecb-enc-err+)) 0)
                  (zerop (logand (r32 (+ rb +rec-ecb-dec-int+)) +se-int-done+))
                  (/= (r32 (+ rb +rec-ecb-dec-err+)) 0))
          (setq ok nil))))
    (check "Tegra SE AES-128-CTR + AES-128-ECB (SVC #0x35) bit-exact on all 4 cores"
           (list ok (r32 (+ +shared+ +mb-ctr-ecb-cnt+)))
           (list t 4)))

  ;; 4) Full SoC bus probe: SDMMC4, UARTA, I2C1/5, MC, FLOW_CTLR, CAR, GPIO, FUSE, RTC, TMRUS (SVC #0x38)
  (let ((ok t))
    (dotimes (c 4)
      (let* ((bb (+ +bus-res-base+ (* c #x80)))
             (rtcb (+ +rtc-res-base+ (* c #x20))))
        (when (or (/= (r32 (+ bb +bus-sdmmc-cap0+))  +want-sdmmc-cap0+)
                  (/= (r32 (+ bb +bus-sdmmc-cap1+))  +want-sdmmc-cap1+)
                  (/= (r32 (+ bb +bus-sdmmc-ver+))   +want-sdmmc-ver+)
                  (/= (r32 (+ bb +bus-sdmmc-acal+))  +want-sdmmc-acal+)
                  (/= (r32 (+ bb +bus-uart-spr+))    +uart-spr-pat+)
                  (/= (r32 (+ bb +bus-uart-lsr+))    +want-uart-lsr+)
                  (/= (r32 (+ bb +bus-i2c1-slcfg+))  +want-i2c1-slcfg+)
                  (/= (r32 (+ bb +bus-i2c1-fstat+))  +want-i2c1-fstat+)
                  (/= (r32 (+ bb +bus-i2c5-bclr+))   +want-i2c5-bclr+)
                  (/= (r32 (+ bb +bus-mc-emem+))     +want-mc-emem+)
                  (/= (r32 (+ bb +bus-mc-hrstat+))   +want-mc-hrstat+)
                  (/= (r32 (+ bb +bus-flow-cop+))    +want-flow-cop+)
                  (/= (r32 (+ bb +bus-flow-repair+)) +want-flow-repair+)
                  (/= (r32 (+ bb +bus-car-osc+))     +want-car-osc+)
                  (/= (r32 (+ bb +bus-car-pllu+))    +want-car-pllu+)
                  (/= (r32 (+ bb +bus-car-dvfs+))    +want-car-dvfs+)
                  (/= (r32 (+ bb +bus-gpio-x+))      +want-gpio-x+)
                  (/= (r32 (+ bb +bus-gpio-y+))      +want-gpio-y+)
                  (/= (r32 (+ bb +bus-gpio-z+))      +want-gpio-z+)
                  (/= (r32 (+ bb +bus-fuse-sku+))    +want-fuse-sku+)
                  (/= (r32 (+ bb +bus-fuse-odm4+))   +want-fuse-odm4+)
                  (/= (r32 (+ bb +bus-fuse-ctrl+))   +want-fuse-ctrl+)
                  (/= (r32 (+ rtcb +rtc-busy+))      0)
                  (<  (r32 (+ rtcb +rtc-sec+))       +rtc-base-sec+)
                  (<  (r32 (+ rtcb +rtc-shadow+))    +rtc-base-sec+)
                  (>= (r32 (+ rtcb +rtc-ms+))        1000)
                  (not (>= (r32 (+ rtcb +rtc-tmrus+)) 0)))
          (setq ok nil))))
    (check "Tegra SoC full bus probe (SVC #0x38) verified on all 4 cores"
           (list ok (r32 (+ +shared+ +mb-probe-cnt+)))
           (list t 4)))

  (check "4-core ExitProcess, PMC_SCRATCH3/4, zero unexpected faults"
         (list (r32 (+ +shared+ +mb-svc-done-cnt+))
               (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               (r32 (+ +shared+ +mb-unexp-esr+))
               *soc-unmapped*)
         (list 4 1 4 +done-mark+
               0 0 0))

  (when (zerop *s280-fails*)
    (format t "nx_coldboot_smp4_tegra_soc_crypto_drivers_grand_milestone_slice280: all passed~%")))

(run-test)
