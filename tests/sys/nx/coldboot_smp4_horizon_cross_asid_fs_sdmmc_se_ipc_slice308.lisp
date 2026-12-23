;;;; coldboot_smp4_horizon_cross_asid_fs_sdmmc_se_ipc_slice308.lisp - Slice 308:
;;;;   4-Core Horizon Cross-ASID "fs:" Sysmodule (ASID=1) <-> Client App (ASID=2)
;;;;   IPC Backed by Live Tegra X1 SDMMC4 eMMC Sector I/O + Hardware SE Crypto
;;;;
;;;;   Phase 2 Switch/NX LLE (builds on Slice 306 + Slice 307):
;;;;     - BPMP writes boot seed #xB3080004 to PMC_SCRATCH0, wakes CCPLEX Core 0, halts.
;;;;     - All 4 cores boot EL3 -> EL2h (per-core CNTVOFF_EL2) -> EL1h -> EL0t.
;;;;     - Strict dual-ASID Device MMIO + SharedMemory isolation:
;;;;       - Parent/"fs:" Sysmodule (ASID=1, Core 0) maps Tegra X1 RTC/PMC (#x7000E000),
;;;;         SE (#x70012000), and SDMMC4 (#x700B0000) EL1-only (+pte-el1-dev+).
;;;;       - Child/Client App (ASID=2, Cores 1..3) leaves RTC/PMC (#x7000E000),
;;;;         SE (#x70012000), and SDMMC4 (#x700B0000) strictly UNMAPPED (0).
;;;;       - SharedMemory (#x00060001, backing PA #x80059000) is mapped at DISTINCT VAs:
;;;;         #x80038000 in ASID=1 and #x8003D000 in ASID=2, starting 0 and ending 0.
;;;;     - Cross-ASID "fs:" IPC backed by live Tegra X1 SE + SDMMC4 eMMC:
;;;;       - Synthetic eMMC attached to SDMMC4 (#x700B0600) in TRAN state with write overlay.
;;;;       - Core 0 writes seed #x5A5A0308 to #x80038000, calls StartProcess (SGI #7).
;;;;       - Cores 1..3 (ASID=2) copy their 16B NIST SP 800-38A plaintext into their
;;;;         SharedMemory slot (#x8003D000 + core_id * #x40), connect to "fs:" (SVC #0x1F),
;;;;         and send an IPC request via SVC #0x21 (SGI #3) with core_id and LBA (16+core_id).
;;;;       - Core 0 ("fs:", ASID=1) receives via SVC #0x43 ReplyAndReceive and invokes
;;;;         EL1-only SVC #0x32 FsSdmmcSeSectorOp(slot_va, core_id, lba):
;;;;         1. SE AES-128-CBC encrypt plaintext -> ciphertext (key/IV via #x31C/#x320).
;;;;         2. SDMMC4 CMD24 SDMA single-block write of 512B sector (ct + magic + lba) to LBA.
;;;;         3. Zeroes readback buffer, then SDMMC4 CMD17 SDMA single-block read from LBA.
;;;;         4. SE AES-128-CBC decrypt readback ciphertext -> verifies full round-trip PT.
;;;;         5. SE SHA-256 over readback ciphertext -> writes 32B digest (+#x20) and 16B ct
;;;;            (+#x10) into the client's SharedMemory slot, returns "SFCO" reply.
;;;;       - Clients verify ct0/sha0 in both "SFCO" reply and ASID=2 SharedMemory slot,
;;;;         close sessions, barrier, unmap #x8003D000, verify monotonic CNTVCT_EL0,
;;;;         and exit via SVC #0x07; Core 0 unmaps #x80038000, closes #x000B0001, and exits.
;;;;     - SVC #0x07 switches TTBR0_EL1 to ASID=1 (+pt-l1-parent+) before the 4th core writes
;;;;       PMC_SCRATCH3/4, so #x7000E000 stays strictly unmapped (0) in ASID=2.
;;;;
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test-nx-smp4-horizon-cross-asid-fs-sdmmc-se-ipc-slice308
  (:use :cl :core :lib :dev.soc.tegra :dev.storage.sdhci :dev.storage.sdcard :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-horizon-cross-asid-fs-sdmmc-se-ipc-slice308)

(defvar *s308-fails* 0)
(defun check (label got want)
  (if (equal got want)
      (format t "ok ~a~%" label)
      (progn
        (incf *s308-fails*)
        (format t "FAIL ~a: got=~s want=~s~%" label got want))))

;; Hardware / memory map
(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +gicd+          #x50041000)
(defconstant +gicc+          #x50042000)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +rtc+           #x7000E000) ; RTC (shares #x7000E000 page, ASID=1 EL1-only!)
(defconstant +pmc+           #x7000E400) ; PMC (shares #x7000E000 page, ASID=1 EL1-only!)
(defconstant +pmc-toggle+    #x7000E430)
(defconstant +se+            #x70012000) ; Tegra X1 Security Engine (ASID=1 EL1-only!)
(defconstant +sdmmc-page+    #x700B0000) ; SDMMC1-4 MMIO page (ASID=1 EL1-only!)
(defconstant +sdmmc4+        #x700B0600) ; SDMMC4 eMMC host controller
(defconstant +sysctr+        #x700F0000)

;; Secure EL3 (TZRAM)
(defconstant +tzram+         #x7C010000)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +el3-unexp+     #x7C011C00)
(defconstant +sp3-base+      #x7C013000)

;; Non-secure EL1 & shared DRAM
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-irq-spx+   #x80014600) ; VBAR_EL1 + #x280 / #x480
(defconstant +el1-sync-el0t+ #x80014800) ; VBAR_EL1 + #x400 (SVC from EL0t)
(defconstant +el1-unexp+     #x80016F00)
(defconstant +sp1-base+      #x80019000)
(defconstant +shared+        #x80020000) ; L3[#x20] AP=01 (EL1/EL0 RW)
(defconstant +res-base+      #x80020400) ; +shared+ + #x400, 4 cores x #x100
(defconstant +pt-base+       #x80020800) ; pre-seeded 16B plaintexts (4 cores x 16B)
(defconstant +tls-base+      #x80021000) ; L3[#x21] AP=01 (EL1/EL0 RW), 4 cores x #x200

;; Separate Stage-1 device & DRAM page tables for ASID=1 (fs:) vs ASID=2 (Client)
(defconstant +pt-l1-parent+     #x80024000)
(defconstant +pt-l2-dev-parent+ #x80025000)
(defconstant +pt-l3-pmc-parent+ #x80026000) ; L3[#x0E]=RTC/PMC, L3[#x12]=SE, L3[#xB0]=SDMMC4
(defconstant +pt-l2-parent+     #x80027000)
(defconstant +pt-l3d0-parent+   #x80028000)
(defconstant +pt-l3-d1+         #x80029000)
(defconstant +pt-l3-gic+        #x8002A000) ; L3[#x41]=GICD, L3[#x42]=GICC (shared)
(defconstant +pt-l1-child+      #x8002B000)
(defconstant +pt-l2-child+      #x8002C000)
(defconstant +pt-l3d0-child+    #x8002D000)
(defconstant +pt-l2-dev-child+  #x8002E000)
(defconstant +pt-l3-pmc-child+  #x8002F000) ; Child: L3[#x0E]=0, L3[#x12]=0, L3[#xB0]=0

;; Cross-Process SharedMemory (DIFFERENT VAs -> SAME PA #x80059000)
(defconstant +srv-shm-l3+    #x38)
(defconstant +cli-shm-l3+    #x3D)
(defconstant +srv-shm-va+    #x80038000) ; Mapped ONLY in ASID=1 ("fs:")
(defconstant +cli-shm-va+    #x8003D000) ; Mapped ONLY in ASID=2 (Client)
(defconstant +shm-pa+        #x80059000) ; Backing physical page

;; Per-client SharedMemory slot offsets (relative to shm_va + core_id * #x40)
(defconstant +slot-pt-off+   #x00)      ; 16B plaintext (written by client)
(defconstant +slot-ct-off+   #x10)      ; 16B AES-128-CBC ciphertext (read back from SDMMC4)
(defconstant +slot-sha-off+  #x20)      ; 32B SHA-256(ct) digest (computed over SDMMC4 readback)

;; EL1-only kernel data & SDMA sector buffers (+kdata+, 4 KiB page #x80040000..#x80040FFF)
(defconstant +kdata+         #x80040000) ; L3[#x40] AP=00 (EL1-only RW)

;; PTE attributes
(defconstant +pte-table+     #x003)
(defconstant +pte-el1-rw+    #x703)      ; Normal WB, AP=00 (EL1 RW)
(defconstant +pte-el0-rw+    #x743)      ; Normal WB, AP=01 (EL1/EL0 RW)
(defconstant +pte-el0-ng-rw+ #xF43)      ; Normal WB, nG=1, AP=01 (per-ASID EL1/EL0 RW)
(defconstant +pte-el1-dev+   #x707)      ; Device-nGnRnE, AP=00

;; EL2 & EL0
(defconstant +vbar-el2+      #x80060000)
(defconstant +el2-unexp+     #x80060A00)
(defconstant +el2-entry+     #x80062000)
(defconstant +sp2-base+      #x80064800)
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211000) ; stride #x2000 per core

;; System constants
(defconstant +scr-el3-ns+    #x505)              ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +tcr-val+       #x0000001080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, AS=1 (16-bit ASID)
(defconstant +mair-val+      #x00000000000000FF) ; AttrIndx0=Normal WB, AttrIndx1=Device-nGnRnE
(defconstant +sctlr-on+      #x00001005)         ; I(12) | C(2) | M(0)
(defconstant +cpacr-fpen+    #x00300000)         ; FPEN=11
(defconstant +rel-sec-mask+  #x200E000E)         ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)

;; GICv2 SGI #3 (IPC to Core 0) & SGI #7 (StartProcess to Cores 1..3)
(defconstant +sgi-ipc+       3)
(defconstant +sgi-start+     7)
(defconstant +isenabler0+    #x00000088) ; SGI #3 & SGI #7
(defconstant +iprio-r0+      #x20000000) ; ID 3 (SGI #3) = #x20
(defconstant +iprio-r1+      #x20000000) ; ID 7 (SGI #7) = #x20
(defconstant +sgir-core0-3+  #x00018003) ; TargetList=CPU0 (0x1), NSATT=1, INTID=3
(defconstant +sgir-sec-7+    #x000E8007) ; TargetList=CPU1..3 (0xE), NSATT=1, INTID=7

;; Test markers & Horizon constants
(defconstant +boot-seed+     #xB3080004)
(defconstant +done-mark+     #xD3080000)
(defconstant +done-magic+    #x46533800) ; "FS8\0"
(defconstant +shm-seed-val+  #x5A5A0308)
(defconstant +port-fs+       #x003A7366) ; "fs:\0"
(defconstant +sector-magic+  #x46533330) ; "FS30" tag stored alongside ciphertext in eMMC
(defconstant +lba-base+      16)         ; Cores 1..3 write/read LBAs 17, 18, 19
(defconstant +sess-hdl-base+ #x00010000) ; atomic inc yields #x00010001..#x00010003
(defconstant +shm-handle+    #x00060001)
(defconstant +shm-size+      #x1000)
(defconstant +proc-handle+   #x000B0001)
(defconstant +sfci-magic+    #x49434653) ; "SFCI"
(defconstant +sfco-magic+    #x4F434653) ; "SFCO"

(defconstant +res-ok+        #x0000)
(defconstant +res-inv-arg+   #xE001)
(defconstant +res-inv-hdl+   #xE401)
(defconstant +res-inv-state+ #xE601)

(defconstant +parent-pid+    1)
(defconstant +child-pid+     2)
(defconstant +parent-asid+   1)
(defconstant +child-asid+    2)
(defconstant +main-prio+     44)
(defconstant +stack-size+    #x1000)
(defconstant +proc-state-created+ 0)
(defconstant +proc-state-running+ 1)

;; SDMMC4 command words
(defconstant +sd-blk-512x1+  #x00010200) ; 1 block x 512 bytes
(defconstant +sd-cmd24-sdma+ (logior (ash 24 24) (ash 1 21) (ash 2 16) #x0001)) ; Write single block, R1, SDMA
(defconstant +sd-cmd17-sdma+ (logior (ash 17 24) (ash 1 21) (ash 2 16) #x0011)) ; Read single block, R1, SDMA
(defconstant +sd-int-ok+     #x00000003) ; CMD_COMPLETE | XFER_COMPLETE

;; Tegra X1 SE configuration constants (verified in Slice 306)
(defconstant +se-int-done+       #x10)       ; SE_INT_STATUS.OP_DONE (bit 4)
(defconstant +se-int-w1c+        #x1A)       ; IN_DONE | OUT_DONE | OP_DONE
(defconstant +se-cfg-aes-enc+    #x00001000) ; enc_alg=1 (AES), enc_mode=0 (128), dst=0 (mem)
(defconstant +se-cfg-aes-dec+    #x00000100) ; dec_alg=1 (AES), dec_mode=0 (128), dst=0 (mem)
(defconstant +se-cfg-sha256+     #x05003004) ; enc_mode=5 (SHA-256), enc_alg=3 (SHA), dst=1 (hash regs)
(defconstant +se-crypto-cbc-enc+ #x00000144) ; enc=1, iv_sel=0, vct=2, input=0, xor=2 (before)
(defconstant +se-crypto-cbc-dec+ #x00000066) ; enc=0, iv_sel=0, vct=3, input=0, xor=3 (after)

;; NIST SP 800-38A F.2.1 AES-128-CBC vectors + Python hashlib.sha256(ct) (from Slice 306)
(defparameter *s308-aes-key* '(#x16157E2B #xA6D2AE28 #x8815F7AB #x3C4FCF09))
(defparameter *s308-aes-iv*  '(#x03020100 #x07060504 #x0B0A0908 #x0F0E0D0C))
(defparameter *s308-core-pts*
  '((#xE2BEC16B #x969F402E #x117E3DE9 #x2A179373)
    (#xE2BEC16A #x969F402E #x117E3DE9 #x2A179373)
    (#xE2BEC169 #x969F402E #x117E3DE9 #x2A179373)
    (#xE2BEC168 #x969F402E #x117E3DE9 #x2A179373)))
(defparameter *s308-core-cts*
  '((#xACAB4976 #x46B21981 #x9B8EE9CE #x7D19E912)
    (#x3DFD4989 #x904E1E6D #xC1BE130B #xA665C010)
    (#xE0BB3D2F #xDB85F965 #xC1FFD443 #x7CF94F11)
    (#x7E49706D #x85D9C7BD #x059E6220 #x96B548A1)))
(defparameter *s308-core-shas*
  '((#x6CACF783 #x6652AE5C #x2CFF8F4F #xB4E82BF9 #xF08D3C37 #x74F6D4EE #x91A3F0CB #xE8B5E75C)
    (#x78D7FF4B #xC4BBB174 #x4367F8CF #xC4583D7F #x2C5DB1A1 #x6A48DBDA #x3B170649 #xB508374D)
    (#x48FAB27A #x6B73E671 #xB39AE4B2 #x1F9D49A1 #x282C5D7B #x8EC5249E #x6558FDB9 #x0AD336B8)
    (#xAC6D77A8 #xDB7B1F4F #x1C8D18D7 #x40CB10EC #x72A2027B #xEA3837EA #xEF8FEA1F #xB61B9254)))

;; TLS IPC buffer offsets (relative to TPIDRRO_EL0)
(defconstant +tls-magic+     #x00)
(defconstant +tls-cmd-res+   #x04)
(defconstant +tls-arg-val+   #x08)

;; SVCs
(defconstant +svc-exit+            #x07)
(defconstant +svc-procnum+         #x10)
(defconstant +svc-map-shm+         #x13)
(defconstant +svc-unmap-shm+       #x14)
(defconstant +svc-close-hdl+       #x16)
(defconstant +svc-wait-sync+       #x18)
(defconstant +svc-connect-port+    #x1F)
(defconstant +svc-send-sync+       #x21)
(defconstant +svc-fs-sdmmc-se-op+  #x32) ; ASID=1 Core 0 only: SE enc -> SDMMC4 CMD24 -> CMD17 -> SE dec + SHA-256
(defconstant +svc-reply-and-rcv+   #x43)
(defconstant +svc-create-proc+     #x79)
(defconstant +svc-start-proc+      #x7A)

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+         #x000) ; 4 words
(defconstant +mb-el2-cur+         #x010) ; 4 words
(defconstant +mb-el1-cur+         #x020) ; 4 words
(defconstant +mb-el1-tls+         #x030) ; 4 words
(defconstant +mb-cntvoff-exp+     #x040) ; 4 words
(defconstant +mb-ring-lock+       #x050)
(defconstant +mb-ring-head+       #x054)
(defconstant +mb-ring-tail+       #x058)
(defconstant +mb-ipc-processed+   #x05C) ; expect 3
(defconstant +mb-sgi3-cnt+        #x060)
(defconstant +mb-sgi3-last-iar+   #x064)
(defconstant +mb-sgi7-cnt+        #x068)
(defconstant +mb-sgi7-last-iar+   #x06C)
(defconstant +mb-svc-done-cnt+    #x070) ; expect 4
(defconstant +mb-done-flag+       #x074)
(defconstant +mb-unexp-cnt+       #x078)
(defconstant +mb-unexp-esr+       #x07C)
(defconstant +mb-unexp-el+        #x080)
(defconstant +mb-procnum-cnt+     #x084) ; expect 4
(defconstant +mb-create-proc-cnt+ #x088) ; expect 1
(defconstant +mb-start-proc-cnt+  #x08C) ; expect 1
(defconstant +mb-map-shm-cnt+     #x090) ; expect 4
(defconstant +mb-unmap-shm-cnt+   #x094) ; expect 4
(defconstant +mb-conn-cnt+        #x098) ; expect 3
(defconstant +mb-sync-cnt+        #x09C) ; expect 3
(defconstant +mb-rr-cnt+          #x0A0) ; expect 4
(defconstant +mb-close-sess-cnt+  #x0A4) ; expect 3
(defconstant +mb-close-proc-cnt+  #x0A8) ; expect 1
(defconstant +mb-cli-done-ipc+    #x0AC) ; barrier before clients unmap #x8003D000
(defconstant +mb-parent-asid+     #x0B0) ; 4 words
(defconstant +mb-child-asid+      #x0C0) ; 4 words
(defconstant +mb-reply-ready+     #x0D0) ; 4 words
(defconstant +mb-ring-buf+        #x0E0) ; 4 words (client core_id)
(defconstant +mb-ring-hdl+        #x0F0) ; 4 words (client session handle)
(defconstant +mb-srv-pte-lo+      #x100)
(defconstant +mb-srv-pte-hi+      #x104)
(defconstant +mb-cli-pte-lo+      #x108)
(defconstant +mb-cli-pte-hi+      #x10C)
(defconstant +mb-fs-ops-cnt+      #x110) ; expect 3
(defconstant +mb-srv-ct0+         #x120) ; 4 words: ct0 returned to Core 0
(defconstant +mb-srv-sha0+        #x130) ; 4 words: sha0 returned to Core 0
(defconstant +mb-dec-buf+         #x140) ; 4 x 16B: SE AES-128-CBC recovered plaintexts from SDMMC readback
(defconstant +mb-fs-status+       #x180) ; 4 x 32B: [enc_int, enc_err, wr_int, rd_int, dec_int, dec_err, sha_int, sha_err]
(defconstant +mb-rd-meta+         #x200) ; 4 x 8B:  [rd_magic, rd_lba] read back from SDMMC4 CMD17

;; Per-core result record offsets (+res-base+ + core_id * #x100)
(defconstant +rec-procnum-ok+      #x00)
(defconstant +rec-done-magic+      #x04)
;; Core 0 ("fs:" Server, ASID=1)
(defconstant +rec-c0-create-res+   #x10)
(defconstant +rec-c0-proc-hdl+     #x14)
(defconstant +rec-c0-map-res+      #x18)
(defconstant +rec-c0-start-res+    #x1C)
(defconstant +rec-c0-served+       #x20)
(defconstant +rec-c0-bad-sfci+     #x24)
(defconstant +rec-c0-final-rr-res+ #x28)
(defconstant +rec-c0-unmap-res+    #x2C)
(defconstant +rec-c0-close-res+    #x30)
(defconstant +rec-c0-op-res+       #x34)
;; Cores 1..3 (Clients, ASID=2)
(defconstant +rec-sec-start-wres+  #x40)
(defconstant +rec-sec-map-res+     #x44)
(defconstant +rec-sec-seed-seen+   #x48)
(defconstant +rec-sec-conn-res+    #x4C)
(defconstant +rec-sec-sess-hdl+    #x50)
(defconstant +rec-sec-sync-res+    #x54)
(defconstant +rec-sec-sfco-magic+  #x58)
(defconstant +rec-sec-sfco-sha0+   #x5C) ; tls-cmd-res = sha0
(defconstant +rec-sec-sfco-ct0+    #x60) ; tls-arg-val = ct0
(defconstant +rec-sec-close-res+   #x64)
(defconstant +rec-sec-unmap-res+   #x68)
(defconstant +rec-sec-tick-ok+     #x6C)
(defconstant +rec-sec-slot-ct0+    #x70) ; ct[0] read from Client VA #x8003D000 + core*#x40 + #x10
(defconstant +rec-sec-slot-sha0+   #x74) ; sha[0] read from Client VA #x8003D000 + core*#x40 + #x20

;; EL1-only kernel state (+kdata+, #x80040000..#x80040FFF)
(defconstant +k-proc-open+    #x000)
(defconstant +k-proc-pid+     #x004)
(defconstant +k-proc-asid+    #x008)
(defconstant +k-proc-state+   #x00C)
(defconstant +k-proc-prio+    #x010)
(defconstant +k-proc-stack+   #x014)
(defconstant +k-port-name+    #x020)
(defconstant +k-port-valid+   #x024)
(defconstant +k-next-handle+  #x028)
(defconstant +k-sess-table+   #x040) ; 4 slots x 16 bytes
(defconstant +k-fs-lock+      #x100)
(defconstant +k-se-key+       #x120) ; 16B
(defconstant +k-se-iv+        #x130) ; 16B
(defconstant +k-se-in-buf+    #x140) ; 16B
(defconstant +k-se-ct-buf+    #x150) ; 16B
(defconstant +k-se-pt-buf+    #x160) ; 16B
(defconstant +k-se-ll-in+     #x180) ; 12B: {count-1=0, addr, size=16}
(defconstant +k-se-ll-out+    #x190) ; 12B: {count-1=0, addr, size=16}
(defconstant +k-dma-wr-buf+   #x400) ; 512B SDMA write sector buffer
(defconstant +k-dma-rd-buf+   #x600) ; 512B SDMA readback sector buffer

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
(defun a64-wfi ()                 #xD503207F)
(defun a64-wfe ()                 #xD503205F)
(defun a64-sev ()                 #xD503209F)
(defun a64-daifclr-irq ()         #xD50342FF) ; MSR DAIFClr, #2
(defun a64-daifset-irq ()         #xD50342DF) ; MSR DAIFSet, #2
(defun a64-tlbi-vmalle1 ()        #xD508871F)
(defun a64-tlbi-aside1is (rt)     (logior #xD5088340 (logand rt 31)))
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)       (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-cc (off-words)       (logior #x54000003 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-hi (off-words)       (logior #x54000008 (ash (logand off-words #x7FFFF) 5)))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-cbz-w (rt off-w)       (logior #x34000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-and-x (rd rn rm)       (logior #x8A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-x (rd rn rm)       (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-cmp-w (rn rm)          (logior #x6B00001F (ash rm 16) (ash rn 5)))
(defun a64-cmp-x (rn rm)          (logior #xEB00001F (ash rm 16) (ash rn 5)))
(defun a64-ubfm-x (rd rn ir is)
  (logior #xD3400000 (ash (logand ir 63) 16) (ash (logand is 63) 10) (ash rn 5) rd))
(defun a64-lsr-x-imm (rd rn sh)   (a64-ubfm-x rd rn sh 63))
(defun a64-lsl-x-imm (rd rn sh)   (a64-ubfm-x rd rn (logand (- sh) 63) (- 63 sh)))
(defun a64-ldrw (rt rn off)       (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)       (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw-reg (rt rn rm)    (logior #xB8206800 (ash rm 16) (ash rn 5) rt))
(defun a64-strx (rt rn off)       (logior #xF9000000 (ash (logand (ash off -3) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)        (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)     (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000
          (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8)
          (ash (logand op2 7) 5) (logand rt 31)))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000
          (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8)
          (ash (logand op2 7) 5) (logand rt 31)))

;; Emitter
(defvar *s308-emit-pc* 0)
(defun emit-at (addr) (setq *s308-emit-pc* addr))
(defun patch32 (addr insn) (w32 addr insn))
(defun emit (insn)
  (w32 *s308-emit-pc* insn)
  (incf *s308-emit-pc* 4))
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
(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (let ((loop *s308-emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop *s308-emit-pc*) -2)))))
(defun emit-lock-acquire (addr-reg val-reg status-reg)
  (let ((loop *s308-emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-cbnz-w val-reg (ash (- loop *s308-emit-pc*) -2)))
    (emit-imm32 val-reg 1)
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop *s308-emit-pc*) -2)))))
(defun emit-spin-lock (lock-addr-reg tmp-reg status-reg)
  (let ((acq *s308-emit-pc*))
    (emit (a64-ldaxr-w tmp-reg lock-addr-reg))
    (emit (a64-cbnz-w tmp-reg 0))
    (let ((b-wait (- *s308-emit-pc* 4)))
      (emit-imm32 tmp-reg 1)
      (emit (a64-stlxr-w status-reg tmp-reg lock-addr-reg))
      (emit (a64-cbnz-w status-reg (ash (- acq *s308-emit-pc*) -2)))
      (let ((b-done *s308-emit-pc*)) (emit 0)
        (patch32 b-wait (a64-cbnz-w tmp-reg (ash (- *s308-emit-pc* b-wait) -2)))
        (emit (a64-wfe))
        (emit (a64-b (ash (- acq *s308-emit-pc*) -2)))
        (patch32 b-done (a64-b (ash (- *s308-emit-pc* b-done) -2)))))))
(defun emit-spin-unlock (lock-addr-reg tmp-reg status-reg)
  (let ((rel *s308-emit-pc*))
    (emit (a64-ldaxr-w tmp-reg lock-addr-reg))
    (emit (a64-stlxr-w status-reg 31 lock-addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- rel *s308-emit-pc*) -2))))
  (emit (a64-dsb-ish))
  (emit (a64-sev)))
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

;; Attach synthetic writable eMMC to SDMMC4 (#x700B0600) and put card in TRAN state
(defun attach-synthetic-emmc ()
  (let* ((card (sdhci-card sys.nx.soc::*sdmmc4*))
         (med (dev.storage.sdcard::sd-med card)))
    (setf (dev.storage.blk::blk-file med) 0
          (dev.storage.blk::blk-bs med) 512
          (dev.storage.blk::blk-bytes med) (* 3 8192 512)
          (dev.storage.blk::blk-sparse med) 0
          (dev.storage.blk::blk-ovf med) -1
          (dev.storage.blk::blk-overlay med) sys.nx.soc::+sd-overlay-base+
          (sd-mmc card) 1
          (sd-window card) 0
          (sd-blocks card) 8192)
    (dev.storage.sdcard::sd-mmc-power-up card)
    ;; Clear overlay bitmap & initial sectors
    (dotimes (i 256)
      (wmem-write 8 (+ sys.nx.soc::+sd-overlay-base+ dev.storage.blk::+blk-overlay-map+ i) 0))
    ;; Assert host bus power & clock BEFORE card init so Core 0 EL1's HOST_CONTROL write
    ;; does not trigger a 0->1 sd-power-up reset back from TRAN to IDLE state.
    (w32 (+ +sdmmc4+ #x28) #x00000100)
    (w32 (+ +sdmmc4+ #x2C) #x00000005)
    ;; Put card into TRAN state: CMD1 -> CMD2 -> CMD3 -> CMD7
    (sd-command card 1 #x40FF8080)
    (sd-command card 2 0)
    (sd-command card 3 (ash 1 16))
    (sd-command card 7 (ash 1 16))
    card))

;; Build distinct Parent (ASID=1, "fs:" WITH RTC/PMC, SE, SDMMC4) and
;; Child (ASID=2, Client App WITHOUT RTC/PMC, SE, SDMMC4) Stage-1 4 KiB page tables.
(defun build-page-tables ()
  (dolist (pg (list +pt-l1-parent+ +pt-l2-dev-parent+ +pt-l3-pmc-parent+
                    +pt-l2-parent+ +pt-l3d0-parent+
                    +pt-l3-d1+ +pt-l3-gic+
                    +pt-l1-child+ +pt-l2-dev-child+ +pt-l3-pmc-child+
                    +pt-l2-child+ +pt-l3d0-child+))
    (dotimes (i 1024)
      (w32 (+ pg (* i 4)) 0)))
  ;; Shared GICD (#x50041000) & GICC (#x50042000)
  (w64 (+ +pt-l3-gic+ (* 65 8)) (logior +gicd+ +pte-el1-dev+))
  (w64 (+ +pt-l3-gic+ (* 66 8)) (logior +gicc+ +pte-el1-dev+))
  ;; Parent (ASID=1) Device MMIO: RTC/PMC (#x7000E000), SE (#x70012000), SDMMC4 (#x700B0000)
  (w64 (+ +pt-l2-dev-parent+ (* 128 8)) (logior +pt-l3-gic+ +pte-table+))
  (w64 (+ +pt-l2-dev-parent+ (* 384 8)) (logior +pt-l3-pmc-parent+ +pte-table+))
  (w64 (+ +pt-l3-pmc-parent+ (* #x0E 8)) (logior +rtc+ +pte-el1-dev+))
  (w64 (+ +pt-l3-pmc-parent+ (* #x12 8)) (logior +se+ +pte-el1-dev+))
  (w64 (+ +pt-l3-pmc-parent+ (* #xB0 8)) (logior +sdmmc-page+ +pte-el1-dev+))
  ;; Child (ASID=2) Device MMIO: GICD & GICC ONLY
  ;; RTC/PMC (L3[#x0E]), SE (L3[#x12]), and SDMMC4 (L3[#xB0]) are strictly 0!
  (w64 (+ +pt-l2-dev-child+ (* 128 8)) (logior +pt-l3-gic+ +pte-table+))
  (w64 (+ +pt-l2-dev-child+ (* 384 8)) (logior +pt-l3-pmc-child+ +pte-table+))
  (w64 (+ +pt-l3-pmc-child+ (* #x0E 8)) 0)
  (w64 (+ +pt-l3-pmc-child+ (* #x12 8)) 0)
  (w64 (+ +pt-l3-pmc-child+ (* #xB0 8)) 0)
  ;; L3 d1: AP=01 (#x743) everywhere for EL0 code and stacks
  (dotimes (i 512)
    (w64 (+ +pt-l3-d1+ (* i 8)) (logior (+ #x80200000 (ash i 12)) +pte-el0-rw+)))
  ;; Populate both Parent and Child L1/L2/L3-d0 tables
  (dolist (tbl (list (list +pt-l1-parent+ +pt-l2-dev-parent+ +pt-l2-parent+ +pt-l3d0-parent+)
                     (list +pt-l1-child+  +pt-l2-dev-child+  +pt-l2-child+  +pt-l3d0-child+)))
    (let ((l1     (first tbl))
          (l2dev  (second tbl))
          (l2d    (third tbl))
          (l3d0   (fourth tbl)))
      (w64 (+ l1 (* 1 8)) (logior l2dev +pte-table+))
      (w64 (+ l1 (* 2 8)) (logior l2d +pte-table+))
      (w64 (+ l2d (* 0 8)) (logior l3d0 +pte-table+))
      (w64 (+ l2d (* 1 8)) (logior +pt-l3-d1+ +pte-table+))
      (dotimes (i 512)
        (w64 (+ l3d0 (* i 8)) (logior (+ #x80000000 (ash i 12)) +pte-el1-rw+)))
      ;; Shared mailbox & TLS pages (EL0 RW)
      (w64 (+ l3d0 (* #x20 8)) (logior +shared+ +pte-el0-rw+))
      (w64 (+ l3d0 (* #x21 8)) (logior +tls-base+ +pte-el0-rw+))
      ;; Cross-ASID SharedMemory slots start strictly UNMAPPED (0) in both address spaces
      (w64 (+ l3d0 (* +srv-shm-l3+ 8)) 0)
      (w64 (+ l3d0 (* +cli-shm-l3+ 8)) 0))))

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

;; Stage 2a: 4-Core EL3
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
  (let ((b-sec *s308-emit-pc*))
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
    (patch32 b-sec (a64-b-ne (ash (- *s308-emit-pc* b-sec) -2))))

  ;; Per-core banked GICv2 SGI #3 & #7 config & GICC enable
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))
  (emit-imm32 9 +isenabler0+)
  (emit (a64-strw 9 8 #x100))                           ; GICD_ISENABLER0 = #x88 (SGI #3 & #7)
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
  (emit-imm32 9 #x80000000)                             ; HCR_EL2.RW = 1
  (emit (a64-msr 3 4 1 1 0 9))
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2 = 0
  ;; Distinct per-core CNTVOFF_EL2 = (core_id + 1) * #x1000
  (emit (a64-add-x-imm 9 19 1))
  (emit (a64-lsl-x-imm 9 9 12))
  (emit (a64-msr 3 4 14 0 3 9))                         ; CNTVOFF_EL2
  (emit (a64-strw 9 21 +mb-cntvoff-exp+))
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

;; Stage 3: 4-Core EL0t Program (NO MPIDR_EL1 read in EL0t!)
;; Preserves X19..X24 across SVCs (X25..X28 reserved for IRQ handler).
(defun emit-el0-user ()
  (emit-at +el0-entry+)
  (emit (a64-svc +svc-procnum+))
  (emit (a64-add-x-imm 19 0 0))                         ; X19 = core_id
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +res-base+)
  (emit (a64-add-x-lsl 21 21 19 8))                     ; X21 = &res[core_id]
  (emit (a64-mrs 3 3 13 0 3 22))                        ; X22 = TPIDRRO_EL0
  (emit-imm32 9 1)
  (emit (a64-strw 9 21 +rec-procnum-ok+))

  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *s308-emit-pc*)) (emit 0)

    ;; ------------------------------------------------------------
    ;; CORE 0: "fs:" Sysmodule (PID=1, ASID=1, VA #x80038000, SE & SDMMC4 mapped)
    ;; ------------------------------------------------------------
    ;; 1. CreateProcess(pid=2, asid=2) -> X0=res, X1=proc_handle
    (emit-imm32 0 +child-pid+)
    (emit-imm32 1 +child-asid+)
    (emit (a64-svc +svc-create-proc+))
    (emit (a64-strw 0 21 +rec-c0-create-res+))
    (emit (a64-strw 1 21 +rec-c0-proc-hdl+))
    (emit (a64-add-x-imm 23 1 0))

    ;; 2. MapSharedMemory(#x00060001, #x80038000, #x1000, RW=3) in ASID=1
    (emit-imm32 0 +shm-handle+)
    (emit-imm32 1 +srv-shm-va+)
    (emit-imm32 2 +shm-size+)
    (emit-imm32 3 3)
    (emit (a64-svc +svc-map-shm+))
    (emit (a64-strw 0 21 +rec-c0-map-res+))

    ;; 3. Write #x5A5A0308 to Server VA #x80038000 (PA #x80059000)
    (emit-imm32 24 +srv-shm-va+)
    (emit-imm32 9 +shm-seed-val+)
    (emit (a64-strw 9 24 0))
    (emit (a64-dsb-ish))

    ;; 4. StartProcess(proc_handle, main_prio=44, stack_size=#x1000) -> wakes Cores 1..3 (SGI #7)
    (emit (a64-add-x-imm 0 23 0))
    (emit-imm32 1 +main-prio+)
    (emit-imm32 2 +stack-size+)
    (emit (a64-svc +svc-start-proc+))
    (emit (a64-strw 0 21 +rec-c0-start-res+))

    ;; Reuse X23 as reply_target_handle
    (emit-imm32 23 0)

    ;; 5. "fs:" IPC Server Loop via SVC #0x43 ReplyAndReceive + SVC #0x32 FsSdmmcSeSectorOp
    (let ((srv-loop *s308-emit-pc*))
      (emit (a64-add-x-imm 0 23 0))                     ; X0 = reply_target_handle
      (emit-imm32 1 0)                                  ; X1 = no_wait (0 = block)
      (emit (a64-svc +svc-reply-and-rcv+))
      (emit (a64-add-x-imm 23 1 0))                     ; X23 = client session handle
      ;; Read "SFCI" request from Core 0's own TPIDRRO_EL0 TLS
      (emit (a64-ldrw 9 22 +tls-magic+))
      (emit (a64-ldrw 10 22 +tls-cmd-res+))             ; W10 = client core_id (1..3)
      (emit (a64-ldrw 13 22 +tls-arg-val+))             ; W13 = lba (17, 18, 19)
      (emit-imm32 11 +sfci-magic+)
      (emit (a64-cmp-w 9 11))
      (let ((b-sfci-ok *s308-emit-pc*)) (emit 0)
        (emit (a64-ldrw 12 21 +rec-c0-bad-sfci+))
        (emit (a64-add-w-imm 12 12 1))
        (emit (a64-strw 12 21 +rec-c0-bad-sfci+))
        (patch32 b-sfci-ok (a64-b-eq (ash (- *s308-emit-pc* b-sfci-ok) -2))))
      ;; Invoke live Tegra X1 SE + SDMMC4 sector op: SVC #0x32(slot_va, core_id, lba)
      (emit (a64-add-x-lsl 0 24 10 6))                  ; X0 = #x80038000 + core_id * #x40
      (emit (a64-add-x-imm 1 10 0))                     ; X1 = core_id (1..3)
      (emit (a64-add-x-imm 2 13 0))                     ; X2 = lba (17, 18, 19)
      (emit (a64-svc +svc-fs-sdmmc-se-op+))
      ;; Record SVC result and server-side observations (X6 = ct0, X7 = sha0)
      (emit (a64-strw 0 21 +rec-c0-op-res+))
      (emit (a64-ldrw 10 22 +tls-cmd-res+))             ; reload core_id from TLS (never trust X10 across SVC)
      (emit (a64-lsl-x-imm 12 10 2))                    ; byte offset = core_id * 4
      (emit (a64-add-x-imm 14 20 +mb-srv-ct0+))
      (emit (a64-strw-reg 6 14 12))
      (emit (a64-add-x-imm 14 20 +mb-srv-sha0+))
      (emit (a64-strw-reg 7 14 12))
      ;; Write "SFCO" reply into Core 0's own TLS: tls-cmd-res = sha0, tls-arg-val = ct0
      (emit-imm32 11 +sfco-magic+)
      (emit (a64-strw 11 22 +tls-magic+))
      (emit (a64-strw 7 22 +tls-cmd-res+))
      (emit (a64-strw 6 22 +tls-arg-val+))
      (emit (a64-dsb-ish))
      ;; Loop until 3 clients served
      (emit (a64-ldrw 12 21 +rec-c0-served+))
      (emit (a64-add-w-imm 12 12 1))
      (emit (a64-strw 12 21 +rec-c0-served+))
      (emit (a64-cmp-w-imm 12 3))
      (emit (a64-b-cc (ash (- srv-loop *s308-emit-pc*) -2))))

    ;; 6. Final SVC #0x43 (no_wait=1) to deliver the 3rd reply
    (emit (a64-add-x-imm 0 23 0))
    (emit-imm32 1 1)
    (emit (a64-svc +svc-reply-and-rcv+))
    (emit (a64-strw 0 21 +rec-c0-final-rr-res+))

    ;; 7. UnmapSharedMemory(#x00060001, #x80038000, #x1000) in ASID=1
    (emit-imm32 0 +shm-handle+)
    (emit-imm32 1 +srv-shm-va+)
    (emit-imm32 2 +shm-size+)
    (emit (a64-svc +svc-unmap-shm+))
    (emit (a64-strw 0 21 +rec-c0-unmap-res+))

    ;; 8. CloseHandle(proc_handle)
    (emit (a64-ldrw 0 21 +rec-c0-proc-hdl+))
    (emit (a64-svc +svc-close-hdl+))
    (emit (a64-strw 0 21 +rec-c0-close-res+))

    ;; 9. Done magic & ExitProcess
    (emit-imm32 9 +done-magic+)
    (emit (a64-strw 9 21 +rec-done-magic+))
    (emit (a64-svc +svc-exit+))
    (emit (a64-b 0))

    ;; ------------------------------------------------------------
    ;; CORES 1..3: Client App (PID=2, ASID=2, VA #x8003D000, SE/SDMMC4 UNMAPPED)
    ;; ------------------------------------------------------------
    (patch32 b-sec (a64-b-ne (ash (- *s308-emit-pc* b-sec) -2)))

    ;; 1. Wait for StartProcess (SGI #7); EL1 switches TTBR0_EL1 to ASID=2 + TLBI ASIDE1IS
    (emit-imm32 0 0)
    (emit-imm32 1 1)
    (emit (a64-svc +svc-wait-sync+))
    (emit (a64-strw 0 21 +rec-sec-start-wres+))

    ;; 2. MapSharedMemory(#x00060001, #x8003D000, #x1000, RW=3) in ASID=2
    (emit-imm32 0 +shm-handle+)
    (emit-imm32 1 +cli-shm-va+)
    (emit-imm32 2 +shm-size+)
    (emit-imm32 3 3)
    (emit (a64-svc +svc-map-shm+))
    (emit (a64-strw 0 21 +rec-sec-map-res+))

    ;; 3. Read Server's #x5A5A0308 seed from #x8003D000
    (emit-imm32 24 +cli-shm-va+)
    (emit (a64-ldrw 9 24 0))
    (emit (a64-strw 9 21 +rec-sec-seed-seen+))
    (emit (a64-dsb-ish))

    ;; 4. Copy this client's 16B plaintext from +pt-base+ + core_id*16 into slot[#x00..#x0F]
    (emit-imm32 10 +pt-base+)
    (emit (a64-add-x-lsl 10 10 19 4))                   ; &pt[core_id]
    (emit (a64-add-x-lsl 11 24 19 6))                   ; &slot[core_id]
    (emit-copy-words 11 10 4 12)
    (emit (a64-dsb-ish))

    ;; 5. ConnectToNamedPort("fs:\0") -> X0=res, X1=session_handle
    (emit-imm32 0 +port-fs+)
    (emit (a64-svc +svc-connect-port+))
    (emit (a64-strw 0 21 +rec-sec-conn-res+))
    (emit (a64-strw 1 21 +rec-sec-sess-hdl+))
    (emit (a64-add-x-imm 23 1 0))

    ;; 6. Write CMIF/"SFCI" request: core_id and lba = +lba-base+ + core_id (17, 18, 19)
    (emit-imm32 9 +sfci-magic+)
    (emit (a64-strw 9 22 +tls-magic+))
    (emit (a64-strw 19 22 +tls-cmd-res+))              ; core_id = 1, 2, 3
    (emit (a64-add-w-imm 9 19 +lba-base+))              ; lba = 17, 18, 19
    (emit (a64-strw 9 22 +tls-arg-val+))
    (emit (a64-dsb-ish))
    (emit (a64-add-x-imm 0 23 0))
    (emit (a64-svc +svc-send-sync+))
    (emit (a64-strw 0 21 +rec-sec-sync-res+))

    ;; 7. Capture Server's CMIF/"SFCO" reply (sha0, ct0) AND read SharedMemory slot
    (emit (a64-ldrw 9 22 +tls-magic+))
    (emit (a64-strw 9 21 +rec-sec-sfco-magic+))
    (emit (a64-ldrw 9 22 +tls-cmd-res+))
    (emit (a64-strw 9 21 +rec-sec-sfco-sha0+))
    (emit (a64-ldrw 9 22 +tls-arg-val+))
    (emit (a64-strw 9 21 +rec-sec-sfco-ct0+))
    (emit (a64-add-x-lsl 12 24 19 6))                   ; &slot[core_id]
    (emit (a64-ldrw 9 12 +slot-ct-off+))
    (emit (a64-strw 9 21 +rec-sec-slot-ct0+))
    (emit (a64-ldrw 9 12 +slot-sha-off+))
    (emit (a64-strw 9 21 +rec-sec-slot-sha0+))

    ;; 8. CloseHandle(session_handle)
    (emit (a64-add-x-imm 0 23 0))
    (emit (a64-svc +svc-close-hdl+))
    (emit (a64-strw 0 21 +rec-sec-close-res+))

    ;; 9. Synchronize all 3 clients before unmapping shared ASID=2 VA #x8003D000
    (emit-imm32 11 (+ +shared+ +mb-cli-done-ipc+))
    (emit-atomic-inc 11 12 13)
    (emit (a64-dsb-ish))
    (let ((spin-cli *s308-emit-pc*))
      (emit (a64-ldrw 9 20 +mb-cli-done-ipc+))
      (emit (a64-cmp-w-imm 9 3))
      (emit (a64-b-ne (ash (- spin-cli *s308-emit-pc*) -2))))

    ;; 10. UnmapSharedMemory(#x00060001, #x8003D000, #x1000) in ASID=2
    (emit-imm32 0 +shm-handle+)
    (emit-imm32 1 +cli-shm-va+)
    (emit-imm32 2 +shm-size+)
    (emit (a64-svc +svc-unmap-shm+))
    (emit (a64-strw 0 21 +rec-sec-unmap-res+))

    ;; 11. Verify monotonic CNTVCT_EL0
    (emit (a64-mrs 3 3 14 0 2 9))
    (emit (a64-isb))
    (emit (a64-mrs 3 3 14 0 2 10))
    (emit (a64-cmp-x 10 9))
    (let ((b-tbad *s308-emit-pc*)) (emit 0)
      (emit-imm32 11 1)
      (emit (a64-strw 11 21 +rec-sec-tick-ok+))
      (patch32 b-tbad (a64-b-cc (ash (- *s308-emit-pc* b-tbad) -2))))

    ;; 12. Done magic & ExitProcess
    (emit-imm32 9 +done-magic+)
    (emit (a64-orr-x 9 9 19))
    (emit (a64-strw 9 21 +rec-done-magic+))
    (emit (a64-svc +svc-exit+))
    (emit (a64-b 0))))

;; Stage 2c: 4-Core Horizon EL1 Kernel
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
  (emit-imm32 9 3)
  (emit (a64-msr 3 0 14 1 0 9))                         ; CNTKCTL_EL1 = 3

  ;; Enable Stage-1 MMU in Parent address space (ASID = 1, SE & SDMMC4 mapped EL1-only)
  (emit-imm64 9 +mair-val+)
  (emit (a64-msr 3 0 10 2 0 9))
  (emit-imm64 9 +tcr-val+)
  (emit (a64-msr 3 0 2 0 2 9))
  (emit-imm64 9 (logior (ash +parent-asid+ 48) +pt-l1-parent+))
  (emit (a64-msr 3 0 2 0 0 9))
  (emit (a64-tlbi-vmalle1))
  (emit (a64-dsb-ish))
  (emit (a64-isb))
  (emit-imm32 9 +sctlr-on+)
  (emit (a64-msr 3 0 1 0 0 9))
  (emit (a64-isb))

  ;; Record initial ASID=1 from TTBR0_EL1[63:48]
  (emit (a64-mrs 3 0 2 0 0 9))
  (emit (a64-lsr-x-imm 9 9 48))
  (emit (a64-strw 9 21 +mb-parent-asid+))

  ;; NS GICv2 per-core interface + SGI #3 & #7 priority (#x20)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +iprio-r0+)
  (emit (a64-strw 9 8 #x400))                           ; GICD_IPRIORITYR0: SGI #3 = #x20
  (emit-imm32 9 +iprio-r1+)
  (emit (a64-strw 9 8 #x404))                           ; GICD_IPRIORITYR1: SGI #7 = #x20

  ;; Core 0 initializes named port "fs:\0", handle allocator, and SDMMC4 host controller
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *s308-emit-pc*)) (emit 0)
    (emit-imm32 9 +kdata+)
    (emit-imm32 10 +port-fs+)
    (emit (a64-strw 10 9 +k-port-name+))
    (emit-imm32 10 1)
    (emit (a64-strw 10 9 +k-port-valid+))
    (emit-imm32 10 +sess-hdl-base+)
    (emit (a64-strw 10 9 +k-next-handle+))
    ;; Configure SDMMC4 (#x700B0600): bus power, SDMA, internal + SD clock, CMD/XFER IRQs
    (emit-imm32 9 +sdmmc4+)
    (emit-imm32 10 #x00000100)
    (emit (a64-strw 10 9 #x28))                         ; HOST_CONTROL: bus power, SDMA (00b)
    (emit-imm32 10 #x00000005)
    (emit (a64-strw 10 9 #x2C))                         ; CLOCK_CONTROL: internal + SD clock
    (emit-imm32 10 #x00000003)
    (emit (a64-strw 10 9 #x34))                         ; INT_ENABLE: CMD_COMPLETE | XFER_COMPLETE
    (emit (a64-strw 10 9 #x38))                         ; SIGNAL_ENABLE: CMD_COMPLETE | XFER_COMPLETE
    (emit (a64-dsb-ish))
    (patch32 b-sec (a64-b-ne (ash (- *s308-emit-pc* b-sec) -2))))

  ;; Per-core TPIDRRO_EL0 & SP_EL0
  (emit-imm32 9 +tls-base+)
  (emit (a64-add-x-lsl 9 9 19 9))
  (emit (a64-msr 3 3 13 0 3 9))
  (emit (a64-strw 9 21 +mb-el1-tls+))
  (emit-imm32 9 +sp0-base+)
  (emit (a64-add-x-lsl 9 9 19 13))
  (emit (a64-msr 3 0 4 1 0 9))

  ;; Drop EL1h -> EL0t (all 4 cores)
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL1 vectors (both #x280 and #x480 route to +el1-irq-spx+)
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x300 #x380 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x280 +el1-irq-spx+)
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)
  (emit-vec-branch +vbar-el1+ #x480 +el1-irq-spx+)
  (emit-unexp-handler +el1-unexp+ 0)

  ;; Spurious-safe IRQ Handler (uses X25..X28 only)
  (emit-at +el1-irq-spx+)
  (emit-imm32 25 +shared+)
  (emit-imm32 26 +gicc+)
  (emit (a64-ldrw 27 26 #x00C))                         ; W27 = GICC_IAR
  (emit-imm32 28 #x3FF)
  (emit (a64-and-x 28 27 28))                           ; W28 = INTID

  ;; SGI #3 (IPC wakeup to Core 0)
  (emit (a64-cmp-w-imm 28 +sgi-ipc+))
  (let ((b-not3 *s308-emit-pc*)) (emit 0)
    (emit (a64-strw 27 25 +mb-sgi3-last-iar+))
    (emit (a64-strw 27 26 #x010))
    (emit (a64-add-x-imm 26 25 +mb-sgi3-cnt+))
    (emit-atomic-inc 26 27 28)
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b-not3 (a64-b-ne (ash (- *s308-emit-pc* b-not3) -2))))

  ;; SGI #7 (StartProcess wakeup to Cores 1..3)
  (emit (a64-cmp-w-imm 28 +sgi-start+))
  (let ((b-not7 *s308-emit-pc*)) (emit 0)
    (emit (a64-strw 27 25 +mb-sgi7-last-iar+))
    (emit (a64-strw 27 26 #x010))
    (emit (a64-add-x-imm 26 25 +mb-sgi7-cnt+))
    (emit-atomic-inc 26 27 28)
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b-not7 (a64-b-ne (ash (- *s308-emit-pc* b-not7) -2))))

  ;; Ignore spurious GICv2 IAR (INTID = 1023 / #x3FF)
  (emit (a64-cmp-w-imm 28 #x3FF))
  (let ((b-unexp-irq *s308-emit-pc*)) (emit 0)
    (emit (a64-eret))
    (patch32 b-unexp-irq (a64-b-ne (ash (- +el1-unexp+ b-unexp-irq) -2))))

  ;; ------------------------------------------------------------------
  ;; Lower-EL Sync Handler (VBAR_EL1 + #x400)
  ;; Uses X9..X18 (and X0..X7 for SVC returns); preserves EL0t X19..X24!
  ;; ------------------------------------------------------------------
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 14))                         ; X14 = ESR_EL1
  (emit (a64-lsr-x-imm 15 14 26))                       ; W15 = EC
  (emit (a64-cmp-w-imm 15 #x15))                        ; SVC64
  (let ((b-unexp *s308-emit-pc*)) (emit 0)
    (emit-imm32 15 #xFFFF)
    (emit (a64-and-x 15 14 15))                         ; W15 = imm16

    ;; SVC #0x10: GetCurrentProcessorNumber() -> X0 = core_id
    (emit (a64-cmp-w-imm 15 +svc-procnum+))
    (let ((b-next *s308-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-procnum-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit (a64-mrs 3 0 0 0 5 0))
      (emit (a64-and-w-3 0 0))
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s308-emit-pc* b-next) -2))))

    ;; SVC #0x32: FsSdmmcSeSectorOp(X0=slot_va, X1=core_id, X2=lba) -> X0=res, X6=ct0, X7=sha0
    ;;   ONLY permitted in ASID=1 (Core 0, where SE #x70012000 & SDMMC4 #x700B0600 are mapped).
    ;;   1. SE AES-128-CBC encrypt plaintext -> ciphertext
    ;;   2. SDMMC4 CMD24 SDMA single-block write (512B sector: ct + magic + lba) -> LBA
    ;;   3. Zero readback buffer, then SDMMC4 CMD17 SDMA single-block read <- LBA
    ;;   4. SE AES-128-CBC decrypt readback ciphertext -> recover plaintext
    ;;   5. SE SHA-256 over readback ciphertext -> write ct (+#x10) & sha (+#x20) to slot_va
    (emit (a64-cmp-w-imm 15 +svc-fs-sdmmc-se-op+))
    (let ((b-next *s308-emit-pc*)) (emit 0)
      (emit (a64-mrs 3 0 0 0 5 14))
      (emit (a64-and-w-3 14 14))
      (emit (a64-cbnz-w 14 0))
      (let ((b-not-c0 (- *s308-emit-pc* 4)))
        (emit-imm32 9 (+ +kdata+ +k-fs-lock+))
        (emit-spin-lock 9 10 11)
        ;; Save SVC args in X16=slot_va, X17=core_id, X18=lba (no IRQ unmask/WFI inside this handler)
        (emit (a64-add-x-imm 16 0 0))
        (emit (a64-add-x-imm 17 1 0))
        (emit (a64-add-x-imm 18 2 0))

        (emit-imm32 10 +se+)
        ;; Copy 16B plaintext from [slot_va + #x00] to EL1-only in-buf
        (emit-imm32 11 (+ +kdata+ +k-se-in-buf+))
        (emit-copy-words 11 16 4 12)
        ;; Load AES-128 key into SE keytable slot 0 words 0..3 (#x31C / #x320)
        (emit-imm32 11 (+ +kdata+ +k-se-key+))
        (dotimes (w 4)
          (emit-imm32 12 w)
          (emit (a64-strw 12 10 #x31C))
          (emit (a64-ldrw 13 11 (* w 4)))
          (emit (a64-strw 13 10 #x320)))
        ;; Load AES-128 CBC IV into SE keytable slot 0 words 8..11
        (emit-imm32 11 (+ +kdata+ +k-se-iv+))
        (dotimes (w 4)
          (emit-imm32 12 (+ 8 w))
          (emit (a64-strw 12 10 #x31C))
          (emit (a64-ldrw 13 11 (* w 4)))
          (emit (a64-strw 13 10 #x320)))

        ;; (1) SE AES-128-CBC encrypt: in-buf -> ct-buf
        (emit-imm32 11 (+ +kdata+ +k-se-ll-in+))
        (emit-imm32 12 (+ +kdata+ +k-se-in-buf+))
        (emit (a64-strw 12 11 4))
        (emit (a64-strw 11 10 #x018))                   ; SE_IN_LL_ADDR
        (emit-imm32 11 (+ +kdata+ +k-se-ll-out+))
        (emit-imm32 12 (+ +kdata+ +k-se-ct-buf+))
        (emit (a64-strw 12 11 4))
        (emit (a64-strw 11 10 #x024))                   ; SE_OUT_LL_ADDR
        (emit-imm32 12 +se-cfg-aes-enc+)
        (emit (a64-strw 12 10 #x014))                   ; SE_CONFIG
        (emit-imm32 12 +se-crypto-cbc-enc+)
        (emit (a64-strw 12 10 #x304))                   ; SE_CRYPTO_CONFIG
        (emit-imm32 12 0)
        (emit (a64-strw 12 10 #x318))                   ; SE_CRYPTO_LAST_BLOCK = 0
        (emit-imm32 12 1)
        (emit (a64-strw 12 10 #x008))                   ; SE_OPERATION = START
        (emit (a64-ldrw 4 10 #x010))                    ; W4 = enc SE_INT_STATUS
        (emit (a64-ldrw 5 10 #x804))                    ; W5 = enc SE_ERR_STATUS
        (emit-imm32 12 +se-int-w1c+)
        (emit (a64-strw 12 10 #x010))                   ; W1C SE_INT_STATUS
        ;; Record enc_int, enc_err in +mb-fs-status+ + core_id * 32
        (emit-imm32 13 (+ +shared+ +mb-fs-status+))
        (emit (a64-add-x-lsl 13 13 17 5))
        (emit (a64-strw 4 13 #x00))
        (emit (a64-strw 5 13 #x04))

        ;; (2) Stage 512B sector in +k-dma-wr-buf+: [ct(16B), sector-magic, lba]
        (emit-imm32 14 (+ +kdata+ +k-dma-wr-buf+))
        (emit-imm32 11 (+ +kdata+ +k-se-ct-buf+))
        (emit-copy-words 14 11 4 12)
        (emit-imm32 12 +sector-magic+)
        (emit (a64-strw 12 14 #x10))
        (emit (a64-strw 18 14 #x14))
        (emit (a64-dsb-ish))

        ;; SDMMC4 CMD24 SDMA single-block write to LBA (X18)
        (emit-imm32 15 +sdmmc4+)
        (emit-imm32 12 +sd-blk-512x1+)
        (emit (a64-strw 12 15 #x04))                    ; BLKSIZE = 512, BLKCNT = 1
        (emit (a64-strw 14 15 #x00))                    ; SDMA_ADDR = +k-dma-wr-buf+
        (emit (a64-strw 18 15 #x08))                    ; ARG = lba
        (emit-imm32 12 +sd-cmd24-sdma+)
        (emit (a64-strw 12 15 #x0C))                    ; CMD24 write
        (emit (a64-ldrw 4 15 #x30))                     ; W4 = wr INT_STATUS
        (emit-imm32 12 +sd-int-ok+)
        (emit (a64-strw 12 15 #x30))                    ; W1C CMD_COMPLETE | XFER_COMPLETE
        (emit (a64-strw 4 13 #x08))                     ; save wr_int

        ;; (3) Zero readback buffer header, then SDMMC4 CMD17 SDMA single-block read from LBA
        (emit-imm32 14 (+ +kdata+ +k-dma-rd-buf+))
        (dotimes (i 8)
          (emit (a64-strw 31 14 (* i 4))))
        (emit (a64-dsb-ish))
        (emit-imm32 12 +sd-blk-512x1+)
        (emit (a64-strw 12 15 #x04))                    ; BLKSIZE = 512, BLKCNT = 1
        (emit (a64-strw 14 15 #x00))                    ; SDMA_ADDR = +k-dma-rd-buf+
        (emit (a64-strw 18 15 #x08))                    ; ARG = lba
        (emit-imm32 12 +sd-cmd17-sdma+)
        (emit (a64-strw 12 15 #x0C))                    ; CMD17 read
        (emit (a64-ldrw 5 15 #x30))                     ; W5 = rd INT_STATUS
        (emit-imm32 12 +sd-int-ok+)
        (emit (a64-strw 12 15 #x30))                    ; W1C CMD_COMPLETE | XFER_COMPLETE
        (emit (a64-strw 5 13 #x0C))                     ; save rd_int

        ;; Record readback metadata [rd_magic, rd_lba] in +mb-rd-meta+ + core_id * 8
        (emit-imm32 11 (+ +shared+ +mb-rd-meta+))
        (emit (a64-add-x-lsl 11 11 17 3))
        (emit (a64-ldrw 12 14 #x10))
        (emit (a64-strw 12 11 #x00))
        (emit (a64-ldrw 12 14 #x14))
        (emit (a64-strw 12 11 #x04))

        ;; Copy 16B SDMMC readback ciphertext to [slot_va + #x10]
        (emit (a64-add-x-imm 15 16 +slot-ct-off+))
        (emit-copy-words 15 14 4 12)

        ;; (4) SE AES-128-CBC decrypt READBACK ciphertext: dma-rd-buf -> pt-buf
        (emit-imm32 11 (+ +kdata+ +k-se-ll-in+))
        (emit (a64-strw 14 11 4))                       ; input = +k-dma-rd-buf+
        (emit (a64-strw 11 10 #x018))
        (emit-imm32 11 (+ +kdata+ +k-se-ll-out+))
        (emit-imm32 12 (+ +kdata+ +k-se-pt-buf+))
        (emit (a64-strw 12 11 4))
        (emit (a64-strw 11 10 #x024))
        (emit-imm32 12 +se-cfg-aes-dec+)
        (emit (a64-strw 12 10 #x014))
        (emit-imm32 12 +se-crypto-cbc-dec+)
        (emit (a64-strw 12 10 #x304))
        (emit-imm32 12 0)
        (emit (a64-strw 12 10 #x318))
        (emit-imm32 12 1)
        (emit (a64-strw 12 10 #x008))
        (emit (a64-ldrw 4 10 #x010))                    ; W4 = dec SE_INT_STATUS
        (emit (a64-ldrw 5 10 #x804))                    ; W5 = dec SE_ERR_STATUS
        (emit-imm32 12 +se-int-w1c+)
        (emit (a64-strw 12 10 #x010))
        (emit (a64-strw 4 13 #x10))                     ; save dec_int
        (emit (a64-strw 5 13 #x14))                     ; save dec_err
        ;; Copy recovered 16B plaintext into +mb-dec-buf+ + core_id * 16
        (emit-imm32 11 (+ +kdata+ +k-se-pt-buf+))
        (emit-imm32 15 (+ +shared+ +mb-dec-buf+))
        (emit (a64-add-x-lsl 15 15 17 4))
        (emit-copy-words 15 11 4 12)

        ;; (5) SE SHA-256 over the 16-byte READBACK CIPHERTEXT (dma-rd-buf, 128 bits)
        (emit-imm32 12 +se-cfg-sha256+)
        (emit (a64-strw 12 10 #x014))                   ; SE_CONFIG
        (emit-imm32 12 1)
        (emit (a64-strw 12 10 #x200))                   ; SE_SHA_CONFIG = INIT
        (emit-imm32 12 128)
        (emit (a64-strw 12 10 #x204))                   ; SE_SHA_MSG_LENGTH_0 = 128 bits
        (emit (a64-strw 12 10 #x214))                   ; SE_SHA_MSG_LEFT_0   = 128 bits
        (emit-imm32 12 0)
        (emit (a64-strw 12 10 #x208))
        (emit (a64-strw 12 10 #x218))
        (emit-imm32 11 (+ +kdata+ +k-se-ll-in+))
        (emit (a64-strw 14 11 4))                       ; input = +k-dma-rd-buf+
        (emit (a64-strw 11 10 #x018))                   ; SE_IN_LL_ADDR
        (emit-imm32 12 1)
        (emit (a64-strw 12 10 #x008))                   ; SE_OPERATION = START
        (emit (a64-ldrw 4 10 #x010))                    ; W4 = sha SE_INT_STATUS
        (emit (a64-ldrw 5 10 #x804))                    ; W5 = sha SE_ERR_STATUS
        (emit-imm32 12 +se-int-w1c+)
        (emit (a64-strw 12 10 #x010))
        (emit (a64-strw 4 13 #x18))                     ; save sha_int
        (emit (a64-strw 5 13 #x1C))                     ; save sha_err

        ;; Copy SE_HASH_RESULT_0..7 (#x030..#x04C) to [slot_va + #x20..#x3C]
        (emit (a64-add-x-imm 15 16 +slot-sha-off+))
        (dotimes (i 8)
          (let ((off (* i 4)))
            (emit (a64-ldrw 12 10 (+ #x030 off)))
            (emit (a64-strw 12 15 off))))

        ;; Return values: W6 = ct0 (from readback buffer), W7 = sha0, W0 = +res-ok+
        (emit (a64-ldrw 6 14 0))
        (emit (a64-ldrw 7 10 #x030))
        (emit-imm32 13 (+ +shared+ +mb-fs-ops-cnt+))
        (emit-atomic-inc 13 14 15)
        (emit (a64-dsb-ish))
        (emit-spin-unlock 9 10 11)
        (emit-imm32 0 +res-ok+)
        (emit (a64-eret))
        (patch32 b-not-c0 (a64-cbnz-w 14 (ash (- *s308-emit-pc* b-not-c0) -2)))
        (emit-imm32 0 +res-inv-state+)
        (emit-imm32 6 0)
        (emit-imm32 7 0)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s308-emit-pc* b-next) -2))))

    ;; SVC #0x79: CreateProcess(pid=W0, asid=W1) -> X0=res, X1=handle
    (emit (a64-cmp-w-imm 15 +svc-create-proc+))
    (let ((b-next *s308-emit-pc*)) (emit 0)
      (emit-imm32 10 +kdata+)
      (emit (a64-ldrw 12 10 +k-proc-open+))
      (emit (a64-cbnz-w 12 0))
      (let ((b-busy (- *s308-emit-pc* 4)))
        (emit-imm32 11 1)
        (emit (a64-strw 11 10 +k-proc-open+))
        (emit (a64-strw 0 10 +k-proc-pid+))
        (emit (a64-strw 1 10 +k-proc-asid+))
        (emit-imm32 11 +proc-state-created+)
        (emit (a64-strw 11 10 +k-proc-state+))
        (emit (a64-dsb-ish))
        (emit-imm32 11 (+ +shared+ +mb-create-proc-cnt+))
        (emit-atomic-inc 11 12 13)
        (emit-imm32 0 +res-ok+)
        (emit-imm32 1 +proc-handle+)
        (emit (a64-eret))
        (patch32 b-busy (a64-cbnz-w 12 (ash (- *s308-emit-pc* b-busy) -2)))
        (emit-imm32 0 +res-inv-state+)
        (emit-imm32 1 0)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s308-emit-pc* b-next) -2))))

    ;; SVC #0x7A: StartProcess(hdl=W0, main_prio=W1, stack_size=W2) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-start-proc+))
    (let ((b-next *s308-emit-pc*)) (emit 0)
      (emit-imm32 12 +proc-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s308-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit (a64-ldrw 12 10 +k-proc-state+))
        (emit (a64-cbnz-w 12 0))
        (let ((b-state (- *s308-emit-pc* 4)))
          (emit (a64-strw 1 10 +k-proc-prio+))
          (emit (a64-strw 2 10 +k-proc-stack+))
          (emit-imm32 11 +proc-state-running+)
          (emit (a64-strw 11 10 +k-proc-state+))
          (emit (a64-dsb-ish))
          (emit-imm32 11 (+ +shared+ +mb-start-proc-cnt+))
          (emit-atomic-inc 11 12 13)
          (emit-imm32 11 +gicd+)
          (emit-imm32 12 +sgir-sec-7+)
          (emit (a64-strw 12 11 #xF00))
          (emit (a64-dsb-ish))
          (emit-imm32 0 +res-ok+)
          (emit (a64-eret))
          (patch32 b-state (a64-cbnz-w 12 (ash (- *s308-emit-pc* b-state) -2)))
          (emit-imm32 0 +res-inv-state+)
          (emit (a64-eret)))
        (patch32 b-bad (a64-b-ne (ash (- *s308-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s308-emit-pc* b-next) -2))))

    ;; SVC #0x13: MapSharedMemory(hdl=W0, va=X1, size=X2, perm=W3) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-map-shm+))
    (let ((b-next *s308-emit-pc*)) (emit 0)
      (emit-imm32 12 +shm-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad-hdl *s308-emit-pc*)) (emit 0)
        (emit-imm32 12 +shm-size+)
        (emit (a64-cmp-w 2 12))
        (let ((b-bad-sz *s308-emit-pc*)) (emit 0)
          (emit (a64-mrs 3 0 0 0 5 14))
          (emit (a64-and-w-3 14 14))
          (emit (a64-cbnz-w 14 0))
          (let ((b-cli (- *s308-emit-pc* 4)))
            ;; Server (ASID=1): va must be #x80038000
            (emit-imm32 12 +srv-shm-va+)
            (emit (a64-cmp-w 1 12))
            (let ((b-bad-s *s308-emit-pc*)) (emit 0)
              (emit-imm32 11 (+ +pt-l3d0-parent+ (* +srv-shm-l3+ 8)))
              (emit-imm64 12 (logior +shm-pa+ +pte-el0-ng-rw+))
              (emit (a64-strx 12 11 0))
              (emit (a64-dsb-ish))
              (emit-imm64 11 (ash +parent-asid+ 48))
              (emit (a64-tlbi-aside1is 11))
              (emit (a64-dsb-ish))
              (emit (a64-isb))
              (emit-imm32 10 +shared+)
              (emit (a64-strw 12 10 +mb-srv-pte-lo+))
              (emit (a64-lsr-x-imm 13 12 32))
              (emit (a64-strw 13 10 +mb-srv-pte-hi+))
              (emit-imm32 11 (+ +shared+ +mb-map-shm-cnt+))
              (emit-atomic-inc 11 12 13)
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-bad-s (a64-b-ne (ash (- *s308-emit-pc* b-bad-s) -2)))
              (emit-imm32 0 +res-inv-arg+)
              (emit (a64-eret)))
            ;; Client (ASID=2): va must be #x8003D000
            (patch32 b-cli (a64-cbnz-w 14 (ash (- *s308-emit-pc* b-cli) -2)))
            (emit-imm32 12 +cli-shm-va+)
            (emit (a64-cmp-w 1 12))
            (let ((b-bad-c *s308-emit-pc*)) (emit 0)
              (emit-imm32 11 (+ +pt-l3d0-child+ (* +cli-shm-l3+ 8)))
              (emit-imm64 12 (logior +shm-pa+ +pte-el0-ng-rw+))
              (emit (a64-strx 12 11 0))
              (emit (a64-dsb-ish))
              (emit-imm64 11 (ash +child-asid+ 48))
              (emit (a64-tlbi-aside1is 11))
              (emit (a64-dsb-ish))
              (emit (a64-isb))
              (emit-imm32 10 +shared+)
              (emit (a64-strw 12 10 +mb-cli-pte-lo+))
              (emit (a64-lsr-x-imm 13 12 32))
              (emit (a64-strw 13 10 +mb-cli-pte-hi+))
              (emit-imm32 11 (+ +shared+ +mb-map-shm-cnt+))
              (emit-atomic-inc 11 12 13)
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-bad-c (a64-b-ne (ash (- *s308-emit-pc* b-bad-c) -2)))))
          (patch32 b-bad-sz (a64-b-ne (ash (- *s308-emit-pc* b-bad-sz) -2)))
          (emit-imm32 0 +res-inv-arg+)
          (emit (a64-eret)))
        (patch32 b-bad-hdl (a64-b-ne (ash (- *s308-emit-pc* b-bad-hdl) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s308-emit-pc* b-next) -2))))

    ;; SVC #0x14: UnmapSharedMemory(hdl=W0, va=X1, size=X2) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-unmap-shm+))
    (let ((b-next *s308-emit-pc*)) (emit 0)
      (emit-imm32 12 +shm-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad-hdl *s308-emit-pc*)) (emit 0)
        (emit-imm32 12 +shm-size+)
        (emit (a64-cmp-w 2 12))
        (let ((b-bad-sz *s308-emit-pc*)) (emit 0)
          (emit (a64-mrs 3 0 0 0 5 14))
          (emit (a64-and-w-3 14 14))
          (emit (a64-cbnz-w 14 0))
          (let ((b-cli (- *s308-emit-pc* 4)))
            ;; Server (ASID=1): unmap L3[#x38]
            (emit-imm32 12 +srv-shm-va+)
            (emit (a64-cmp-w 1 12))
            (let ((b-bad-s *s308-emit-pc*)) (emit 0)
              (emit-imm32 11 (+ +pt-l3d0-parent+ (* +srv-shm-l3+ 8)))
              (emit-imm32 12 0)
              (emit (a64-strx 12 11 0))
              (emit (a64-dsb-ish))
              (emit-imm64 11 (ash +parent-asid+ 48))
              (emit (a64-tlbi-aside1is 11))
              (emit (a64-dsb-ish))
              (emit (a64-isb))
              (emit-imm32 11 (+ +shared+ +mb-unmap-shm-cnt+))
              (emit-atomic-inc 11 12 13)
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-bad-s (a64-b-ne (ash (- *s308-emit-pc* b-bad-s) -2)))
              (emit-imm32 0 +res-inv-arg+)
              (emit (a64-eret)))
            ;; Client (ASID=2): unmap L3[#x3D]
            (patch32 b-cli (a64-cbnz-w 14 (ash (- *s308-emit-pc* b-cli) -2)))
            (emit-imm32 12 +cli-shm-va+)
            (emit (a64-cmp-w 1 12))
            (let ((b-bad-c *s308-emit-pc*)) (emit 0)
              (emit-imm32 11 (+ +pt-l3d0-child+ (* +cli-shm-l3+ 8)))
              (emit-imm32 12 0)
              (emit (a64-strx 12 11 0))
              (emit (a64-dsb-ish))
              (emit-imm64 11 (ash +child-asid+ 48))
              (emit (a64-tlbi-aside1is 11))
              (emit (a64-dsb-ish))
              (emit (a64-isb))
              (emit-imm32 11 (+ +shared+ +mb-unmap-shm-cnt+))
              (emit-atomic-inc 11 12 13)
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-bad-c (a64-b-ne (ash (- *s308-emit-pc* b-bad-c) -2)))))
          (patch32 b-bad-sz (a64-b-ne (ash (- *s308-emit-pc* b-bad-sz) -2)))
          (emit-imm32 0 +res-inv-arg+)
          (emit (a64-eret)))
        (patch32 b-bad-hdl (a64-b-ne (ash (- *s308-emit-pc* b-bad-hdl) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s308-emit-pc* b-next) -2))))

    ;; SVC #0x1F: ConnectToNamedPort(name_u32 = W0) -> X0=res, X1=session_handle
    (emit (a64-cmp-w-imm 15 +svc-connect-port+))
    (let ((b-next *s308-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-conn-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 10 +kdata+)
      (emit (a64-ldrw 12 10 +k-port-valid+))
      (emit (a64-cbz-w 12 0))
      (let ((b-inv1 (- *s308-emit-pc* 4)))
        (emit (a64-ldrw 12 10 +k-port-name+))
        (emit (a64-cmp-w 0 12))
        (let ((b-inv2 *s308-emit-pc*)) (emit 0)
          (emit-imm32 11 (+ +kdata+ +k-next-handle+))
          (emit-atomic-inc 11 12 13)
          (emit (a64-and-w-3 13 12))
          (emit-imm32 10 (+ +kdata+ +k-sess-table+))
          (emit (a64-add-x-lsl 10 10 13 4))
          (emit (a64-strw 12 10 #x00))
          (emit (a64-mrs 3 0 0 0 5 14))
          (emit (a64-and-w-3 14 14))
          (emit (a64-strw 14 10 #x04))
          (emit-imm32 14 1)
          (emit (a64-strw 14 10 #x08))
          (emit-imm32 14 0)
          (emit (a64-strw 14 10 #x0C))
          (emit (a64-dsb-ish))
          (emit-imm32 0 +res-ok+)
          (emit (a64-add-x-imm 1 12 0))
          (emit (a64-eret))
          (patch32 b-inv1 (a64-cbz-w 12 (ash (- *s308-emit-pc* b-inv1) -2)))
          (patch32 b-inv2 (a64-b-ne (ash (- *s308-emit-pc* b-inv2) -2)))
          (emit-imm32 0 +res-inv-hdl+)
          (emit-imm32 1 0)
          (emit (a64-eret))))
      (patch32 b-next (a64-b-ne (ash (- *s308-emit-pc* b-next) -2))))

    ;; SVC #0x21: SendSyncRequest(handle = W0) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-send-sync+))
    (let ((b-next *s308-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-sync-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 12 (+ +sess-hdl-base+ 1))
      (emit (a64-cmp-w 0 12))
      (let ((b-bad1 *s308-emit-pc*)) (emit 0)
        (emit-imm32 12 (+ +sess-hdl-base+ 3))
        (emit (a64-cmp-w 0 12))
        (let ((b-bad2 *s308-emit-pc*)) (emit 0)
          (emit (a64-and-w-3 13 0))
          (emit-imm32 10 (+ +kdata+ +k-sess-table+))
          (emit (a64-add-x-lsl 10 10 13 4))
          (emit (a64-ldrw 12 10 #x00))
          (emit (a64-cmp-w 12 0))
          (let ((b-bad3 *s308-emit-pc*)) (emit 0)
            (emit (a64-ldrw 12 10 #x08))
            (emit (a64-cbz-w 12 0))
            (let ((b-bad4 (- *s308-emit-pc* 4)))
              (emit (a64-ldrw 12 10 #x0C))
              (emit (a64-add-w-imm 12 12 1))
              (emit (a64-strw 12 10 #x0C))
              ;; Enqueue (core_id, handle) under ring lock & fire SGI #3 to Core 0
              (emit (a64-mrs 3 0 0 0 5 14))
              (emit (a64-and-w-3 14 14))
              (emit-imm32 11 (+ +shared+ +mb-ring-lock+))
              (emit-lock-acquire 11 12 13)
              (emit-imm32 10 +shared+)
              (emit (a64-ldrw 12 10 +mb-ring-head+))
              (emit (a64-add-x-imm 13 10 +mb-ring-buf+))
              (emit (a64-add-x-lsl 13 13 12 2))
              (emit (a64-strw 14 13 0))
              (emit (a64-add-x-imm 13 10 +mb-ring-hdl+))
              (emit (a64-add-x-lsl 13 13 12 2))
              (emit (a64-strw 0 13 0))
              (emit (a64-add-w-imm 12 12 1))
              (emit (a64-strw 12 10 +mb-ring-head+))
              (emit (a64-dsb-ish))
              (emit-imm32 12 0)
              (emit (a64-strw 12 11 0))
              (emit (a64-dsb-ish))
              (emit-imm32 11 +gicd+)
              (emit-imm32 12 +sgir-core0-3+)
              (emit (a64-strw 12 11 #xF00))
              (emit (a64-dsb-ish))
              ;; Wait for reply_ready[core_id] == 1
              (emit (a64-add-x-lsl 13 10 14 2))
              (let ((wait-rep *s308-emit-pc*))
                (emit (a64-ldrw 12 13 +mb-reply-ready+))
                (emit (a64-cbz-w 12 (ash (- wait-rep *s308-emit-pc*) -2))))
              (emit (a64-dsb-ish))
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-bad1 (a64-b-cc (ash (- *s308-emit-pc* b-bad1) -2)))
              (patch32 b-bad2 (a64-b-hi (ash (- *s308-emit-pc* b-bad2) -2)))
              (patch32 b-bad3 (a64-b-ne (ash (- *s308-emit-pc* b-bad3) -2)))
              (patch32 b-bad4 (a64-cbz-w 12 (ash (- *s308-emit-pc* b-bad4) -2)))
              (emit-imm32 0 +res-inv-hdl+)
              (emit (a64-eret))))))
      (patch32 b-next (a64-b-ne (ash (- *s308-emit-pc* b-next) -2))))

    ;; SVC #0x43: ReplyAndReceive(reply_target_handle = W0, no_wait = W1) -> X0=res, X1=client_hdl
    (emit (a64-cmp-w-imm 15 +svc-reply-and-rcv+))
    (let ((b-next *s308-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-rr-cnt+))
      (emit-atomic-inc 11 12 13)
      ;; 1) Reply stage: if W0 != 0, copy Core 0 TLS -> client TLS
      (emit (a64-cbz-w 0 0))
      (let ((b-no-reply (- *s308-emit-pc* 4)))
        (emit-imm32 12 (+ +sess-hdl-base+ 1))
        (emit (a64-cmp-w 0 12))
        (let ((b-bad1 *s308-emit-pc*)) (emit 0)
          (emit-imm32 12 (+ +sess-hdl-base+ 3))
          (emit (a64-cmp-w 0 12))
          (let ((b-bad2 *s308-emit-pc*)) (emit 0)
            (emit (a64-and-w-3 13 0))
            (emit-imm32 10 (+ +kdata+ +k-sess-table+))
            (emit (a64-add-x-lsl 10 10 13 4))
            (emit (a64-ldrw 12 10 #x00))
            (emit (a64-cmp-w 12 0))
            (let ((b-bad3 *s308-emit-pc*)) (emit 0)
              (emit (a64-ldrw 14 10 #x04))
              (emit-imm32 11 +tls-base+)
              (emit (a64-add-x-lsl 12 11 14 9))
              (emit (a64-ldrw 13 11 +tls-magic+))
              (emit (a64-strw 13 12 +tls-magic+))
              (emit (a64-ldrw 13 11 +tls-cmd-res+))
              (emit (a64-strw 13 12 +tls-cmd-res+))
              (emit (a64-ldrw 13 11 +tls-arg-val+))
              (emit (a64-strw 13 12 +tls-arg-val+))
              (emit-imm32 10 +shared+)
              (emit (a64-add-x-lsl 15 10 14 2))
              (emit (a64-dsb-ish))
              (emit-imm32 13 1)
              (emit (a64-strw 13 15 +mb-reply-ready+))
              (emit (a64-ldrw 13 10 +mb-ipc-processed+))
              (emit (a64-add-w-imm 13 13 1))
              (emit (a64-strw 13 10 +mb-ipc-processed+))
              (emit (a64-dsb-ish))
              (let ((b-after-reply *s308-emit-pc*)) (emit 0)
                (patch32 b-bad1 (a64-b-cc (ash (- *s308-emit-pc* b-bad1) -2)))
                (patch32 b-bad2 (a64-b-hi (ash (- *s308-emit-pc* b-bad2) -2)))
                (patch32 b-bad3 (a64-b-ne (ash (- *s308-emit-pc* b-bad3) -2)))
                (emit-imm32 0 +res-inv-hdl+)
                (emit-imm32 1 0)
                (emit (a64-eret))
                (patch32 b-after-reply (a64-b (ash (- *s308-emit-pc* b-after-reply) -2)))))))
        (patch32 b-no-reply (a64-cbz-w 0 (ash (- *s308-emit-pc* b-no-reply) -2))))
      ;; 2) If no_wait != 0, return immediately
      (emit (a64-cbz-w 1 0))
      (let ((b-do-rcv (- *s308-emit-pc* 4)))
        (emit-imm32 0 +res-ok+)
        (emit-imm32 1 0)
        (emit (a64-eret))
        (patch32 b-do-rcv (a64-cbz-w 1 (ash (- *s308-emit-pc* b-do-rcv) -2))))
      ;; 3) Receive stage: save/restore ELR_EL1 & SPSR_EL1 around DAIFClr #2 / WFI
      (emit-imm32 10 +shared+)
      (emit (a64-mrs 3 0 4 0 1 17))
      (emit (a64-mrs 3 0 4 0 0 18))
      (emit (a64-daifclr-irq))
      (let ((wait-req *s308-emit-pc*))
        (emit (a64-ldrw 12 10 +mb-ring-head+))
        (emit (a64-ldrw 13 10 +mb-ring-tail+))
        (emit (a64-cmp-w 13 12))
        (let ((b-have-req *s308-emit-pc*)) (emit 0)
          (emit (a64-wfi))
          (emit (a64-b (ash (- wait-req *s308-emit-pc*) -2)))
          (patch32 b-have-req (a64-b-cc (ash (- *s308-emit-pc* b-have-req) -2)))))
      (emit (a64-daifset-irq))
      (emit (a64-msr 3 0 4 0 1 17))
      (emit (a64-msr 3 0 4 0 0 18))
      ;; Pop (req_core, req_handle) and copy client TLS -> Core 0 TLS
      (emit (a64-ldrw 13 10 +mb-ring-tail+))
      (emit (a64-add-x-imm 14 10 +mb-ring-buf+))
      (emit (a64-add-x-lsl 14 14 13 2))
      (emit (a64-ldrw 14 14 0))
      (emit (a64-add-x-imm 15 10 +mb-ring-hdl+))
      (emit (a64-add-x-lsl 15 15 13 2))
      (emit (a64-ldrw 1 15 0))
      (emit (a64-add-w-imm 13 13 1))
      (emit (a64-strw 13 10 +mb-ring-tail+))
      (emit-imm32 11 +tls-base+)
      (emit (a64-add-x-lsl 12 11 14 9))
      (emit (a64-ldrw 13 12 +tls-magic+))
      (emit (a64-strw 13 11 +tls-magic+))
      (emit (a64-ldrw 13 12 +tls-cmd-res+))
      (emit (a64-strw 13 11 +tls-cmd-res+))
      (emit (a64-ldrw 13 12 +tls-arg-val+))
      (emit (a64-strw 13 11 +tls-arg-val+))
      (emit (a64-dsb-ish))
      (emit-imm32 0 +res-ok+)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s308-emit-pc* b-next) -2))))

    ;; SVC #0x16: CloseHandle(hdl=W0) -> handles proc_handle AND session handles
    (emit (a64-cmp-w-imm 15 +svc-close-hdl+))
    (let ((b-next *s308-emit-pc*)) (emit 0)
      (emit-imm32 12 +proc-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-not-proc *s308-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit (a64-ldrw 12 10 +k-proc-open+))
        (emit (a64-cbz-w 12 0))
        (let ((b-pclosed (- *s308-emit-pc* 4)))
          (emit-imm32 11 0)
          (emit (a64-strw 11 10 +k-proc-open+))
          (emit-imm32 11 (+ +shared+ +mb-close-proc-cnt+))
          (emit-atomic-inc 11 12 13)
          (emit-imm32 0 +res-ok+)
          (emit (a64-eret))
          (patch32 b-pclosed (a64-cbz-w 12 (ash (- *s308-emit-pc* b-pclosed) -2)))
          (emit-imm32 0 +res-inv-hdl+)
          (emit (a64-eret)))
        (patch32 b-not-proc (a64-b-ne (ash (- *s308-emit-pc* b-not-proc) -2))))
      (emit-imm32 12 (+ +sess-hdl-base+ 1))
      (emit (a64-cmp-w 0 12))
      (let ((b-bad1 *s308-emit-pc*)) (emit 0)
        (emit-imm32 12 (+ +sess-hdl-base+ 3))
        (emit (a64-cmp-w 0 12))
        (let ((b-bad2 *s308-emit-pc*)) (emit 0)
          (emit (a64-and-w-3 13 0))
          (emit-imm32 10 (+ +kdata+ +k-sess-table+))
          (emit (a64-add-x-lsl 10 10 13 4))
          (emit (a64-ldrw 12 10 #x00))
          (emit (a64-cmp-w 12 0))
          (let ((b-bad3 *s308-emit-pc*)) (emit 0)
            (emit (a64-ldrw 12 10 #x08))
            (emit (a64-cbz-w 12 0))
            (let ((b-bad4 (- *s308-emit-pc* 4)))
              (emit-imm32 11 0)
              (emit (a64-strw 11 10 #x08))
              (emit-imm32 11 (+ +shared+ +mb-close-sess-cnt+))
              (emit-atomic-inc 11 12 13)
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-bad1 (a64-b-cc (ash (- *s308-emit-pc* b-bad1) -2)))
              (patch32 b-bad2 (a64-b-hi (ash (- *s308-emit-pc* b-bad2) -2)))
              (patch32 b-bad3 (a64-b-ne (ash (- *s308-emit-pc* b-bad3) -2)))
              (patch32 b-bad4 (a64-cbz-w 12 (ash (- *s308-emit-pc* b-bad4) -2)))
              (emit-imm32 0 +res-inv-hdl+)
              (emit (a64-eret))))))
      (patch32 b-next (a64-b-ne (ash (- *s308-emit-pc* b-next) -2))))

    ;; SVC #0x18: WaitSynchronization(mode=0: StartProcess via SGI #7 -> switch TTBR0_EL1 to ASID=2)
    (emit (a64-cmp-w-imm 15 +svc-wait-sync+))
    (let ((b-next *s308-emit-pc*)) (emit 0)
      (emit-imm32 10 +kdata+)
      (emit (a64-mrs 3 0 4 0 1 17))
      (emit (a64-mrs 3 0 4 0 0 18))
      (emit (a64-daifclr-irq))
      (let ((wait0 *s308-emit-pc*))
        (emit (a64-ldrw 12 10 +k-proc-state+))
        (emit (a64-cbnz-w 12 0))
        (let ((b-woke0 (- *s308-emit-pc* 4)))
          (emit (a64-wfi))
          (emit (a64-b (ash (- wait0 *s308-emit-pc*) -2)))
          (patch32 b-woke0 (a64-cbnz-w 12 (ash (- *s308-emit-pc* b-woke0) -2)))))
      (emit (a64-daifset-irq))
      (emit (a64-msr 3 0 4 0 1 17))
      (emit (a64-msr 3 0 4 0 0 18))
      ;; Switch this core's TTBR0_EL1 to Child (ASID=2, SE/SDMMC4 UNMAPPED) + TLBI ASIDE1IS
      (emit-imm64 11 (logior (ash +child-asid+ 48) +pt-l1-child+))
      (emit (a64-msr 3 0 2 0 0 11))
      (emit (a64-dsb-ish))
      (emit-imm64 11 (ash +child-asid+ 48))
      (emit (a64-tlbi-aside1is 11))
      (emit (a64-dsb-ish))
      (emit (a64-isb))
      ;; Record confirmed ASID=2 from TTBR0_EL1[63:48]
      (emit (a64-mrs 3 0 2 0 0 11))
      (emit (a64-lsr-x-imm 11 11 48))
      (emit (a64-mrs 3 0 0 0 5 12))
      (emit (a64-and-w-3 12 12))
      (emit-imm32 13 +shared+)
      (emit (a64-add-x-lsl 13 13 12 2))
      (emit (a64-strw 11 13 +mb-child-asid+))
      (emit-imm32 0 +res-ok+)
      (emit-imm32 1 0)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s308-emit-pc* b-next) -2))))

    ;; SVC #0x07: ExitProcess
    (emit (a64-cmp-w-imm 15 +svc-exit+))
    (let ((b-unexp2 *s308-emit-pc*)) (emit 0)
      (emit-imm32 13 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit (a64-cmp-w-imm 14 4))
      (let ((b-not4 *s308-emit-pc*)) (emit 0)
        ;; Switch TTBR0_EL1 to ASID=1 (+pt-l1-parent+) so PMC (#x7000E400) is always mapped
        ;; even when a client core in ASID=2 (#x7000E000 strictly 0) is the 4th core to exit.
        (emit-imm64 11 (logior (ash +parent-asid+ 48) +pt-l1-parent+))
        (emit (a64-msr 3 0 2 0 0 11))
        (emit (a64-dsb-ish))
        (emit (a64-tlbi-vmalle1))
        (emit (a64-dsb-ish))
        (emit (a64-isb))
        (emit-imm32 13 +pmc+)
        (emit-imm32 14 4)
        (emit (a64-strw 14 13 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 14 +done-mark+)
        (emit (a64-strw 14 13 #x060))                   ; PMC_SCRATCH4 = #xD3080000
        (emit-imm32 13 +shared+)
        (emit-imm32 14 1)
        (emit (a64-strw 14 13 +mb-done-flag+))
        (patch32 b-not4 (a64-b-ne (ash (- *s308-emit-pc* b-not4) -2))))
      (emit (a64-b 0))
      (patch32 b-unexp2 (a64-b-ne (ash (- +el1-unexp+ b-unexp2) -2))))
    (patch32 b-unexp (a64-b-ne (ash (- +el1-unexp+ b-unexp) -2)))))

(defun run-test ()
  (soc-reset)
  (dotimes (i 160)  (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (i 256)  (w32 (+ +res-base+ (* i 4)) 0))
  (dotimes (i 512)  (w32 (+ +tls-base+ (* i 4)) 0))
  (dotimes (i 512)  (w32 (+ +kdata+ (* i 4)) 0))
  (dotimes (i 1024) (w32 (+ +shm-pa+ (* i 4)) 0))
  ;; Attach synthetic writable eMMC to SDMMC4 in TRAN state
  (attach-synthetic-emmc)
  ;; Populate AES-128 key & IV in EL1-only +kdata+
  (dotimes (w 4)
    (w32 (+ +kdata+ +k-se-key+ (* w 4)) (nth w *s308-aes-key*))
    (w32 (+ +kdata+ +k-se-iv+  (* w 4)) (nth w *s308-aes-iv*)))
  ;; Initialize SE linked-list descriptors: {count-1=0, addr, size=16}
  (w32 (+ +kdata+ +k-se-ll-in+  0) 0)
  (w32 (+ +kdata+ +k-se-ll-in+  4) (+ +kdata+ +k-se-in-buf+))
  (w32 (+ +kdata+ +k-se-ll-in+  8) 16)
  (w32 (+ +kdata+ +k-se-ll-out+ 0) 0)
  (w32 (+ +kdata+ +k-se-ll-out+ 4) (+ +kdata+ +k-se-ct-buf+))
  (w32 (+ +kdata+ +k-se-ll-out+ 8) 16)
  ;; Pre-seed per-core 16-byte plaintexts in +pt-base+
  (dotimes (c 4)
    (let ((pt (nth c *s308-core-pts*))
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
  (bpmp-run-frame 1400000)

  (check "BPMP wrote boot seed, woke Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))

  (check "All 4 cores booted EL3 -> EL2h (CNTVOFF_EL2) -> EL1h with ASID=1/2 and distinct TPIDRRO_EL0"
         (list (r32 (+ +shared+ +mb-el3-cur+ 0)) (r32 (+ +shared+ +mb-el3-cur+ 4))
               (r32 (+ +shared+ +mb-el3-cur+ 8)) (r32 (+ +shared+ +mb-el3-cur+ 12))
               (r32 (+ +shared+ +mb-el2-cur+ 0)) (r32 (+ +shared+ +mb-el2-cur+ 4))
               (r32 (+ +shared+ +mb-el2-cur+ 8)) (r32 (+ +shared+ +mb-el2-cur+ 12))
               (r32 (+ +shared+ +mb-el1-cur+ 0)) (r32 (+ +shared+ +mb-el1-cur+ 4))
               (r32 (+ +shared+ +mb-el1-cur+ 8)) (r32 (+ +shared+ +mb-el1-cur+ 12))
               (r32 (+ +shared+ +mb-parent-asid+ 0)) (r32 (+ +shared+ +mb-parent-asid+ 4))
               (r32 (+ +shared+ +mb-parent-asid+ 8)) (r32 (+ +shared+ +mb-parent-asid+ 12))
               (r32 (+ +shared+ +mb-child-asid+ 4))
               (r32 (+ +shared+ +mb-child-asid+ 8))
               (r32 (+ +shared+ +mb-child-asid+ 12))
               (r32 (+ +shared+ +mb-el1-tls+ 0)) (r32 (+ +shared+ +mb-el1-tls+ 4))
               (r32 (+ +shared+ +mb-el1-tls+ 8)) (r32 (+ +shared+ +mb-el1-tls+ 12))
               (r32 (+ +shared+ +mb-cntvoff-exp+ 0)) (r32 (+ +shared+ +mb-cntvoff-exp+ 4))
               (r32 (+ +shared+ +mb-cntvoff-exp+ 8)) (r32 (+ +shared+ +mb-cntvoff-exp+ 12)))
         (list 12 12 12 12
               8 8 8 8
               4 4 4 4
               1 1 1 1
               2 2 2
               +tls-base+ (+ +tls-base+ #x200) (+ +tls-base+ #x400) (+ +tls-base+ #x600)
               #x1000 #x2000 #x3000 #x4000))

  (let ((r0 +res-base+)
        (r1 (+ +res-base+ #x100))
        (r2 (+ +res-base+ #x200))
        (r3 (+ +res-base+ #x300))
        (want-pte (logior +shm-pa+ +pte-el0-ng-rw+))
        (want-rtc-pte (logior +rtc+ +pte-el1-dev+))
        (want-se-pte (logior +se+ +pte-el1-dev+))
        (want-sd-pte (logior +sdmmc-page+ +pte-el1-dev+)))
    (check "ASID=1 RTC/SE/SDMMC4 mapped, ASID=2 unmapped, cross-ASID SharedMemory lifecycle clean"
           (list (r32 (+ +pt-l3-pmc-parent+ (* #x0E 8))) (r32 (+ +pt-l3-pmc-parent+ (* #x0E 8) 4))
                 (r32 (+ +pt-l3-pmc-child+  (* #x0E 8))) (r32 (+ +pt-l3-pmc-child+  (* #x0E 8) 4))
                 (r32 (+ +pt-l3-pmc-parent+ (* #x12 8))) (r32 (+ +pt-l3-pmc-parent+ (* #x12 8) 4))
                 (r32 (+ +pt-l3-pmc-child+  (* #x12 8))) (r32 (+ +pt-l3-pmc-child+  (* #x12 8) 4))
                 (r32 (+ +pt-l3-pmc-parent+ (* #xB0 8))) (r32 (+ +pt-l3-pmc-parent+ (* #xB0 8) 4))
                 (r32 (+ +pt-l3-pmc-child+  (* #xB0 8))) (r32 (+ +pt-l3-pmc-child+  (* #xB0 8) 4))
                 (r32 (+ r0 +rec-c0-create-res+))
                 (r32 (+ r0 +rec-c0-proc-hdl+))
                 (r32 (+ r0 +rec-c0-map-res+))
                 (r32 (+ r0 +rec-c0-start-res+))
                 (r32 (+ r0 +rec-c0-unmap-res+))
                 (r32 (+ r0 +rec-c0-close-res+))
                 (r32 (+ r1 +rec-sec-start-wres+)) (r32 (+ r2 +rec-sec-start-wres+)) (r32 (+ r3 +rec-sec-start-wres+))
                 (r32 (+ r1 +rec-sec-map-res+))    (r32 (+ r2 +rec-sec-map-res+))    (r32 (+ r3 +rec-sec-map-res+))
                 (r32 (+ r1 +rec-sec-seed-seen+))  (r32 (+ r2 +rec-sec-seed-seen+))  (r32 (+ r3 +rec-sec-seed-seen+))
                 (r32 (+ r1 +rec-sec-unmap-res+))  (r32 (+ r2 +rec-sec-unmap-res+))  (r32 (+ r3 +rec-sec-unmap-res+))
                 (r32 (+ +shared+ +mb-srv-pte-lo+)) (r32 (+ +shared+ +mb-srv-pte-hi+))
                 (r32 (+ +shared+ +mb-cli-pte-lo+)) (r32 (+ +shared+ +mb-cli-pte-hi+))
                 (r32 (+ +pt-l3d0-parent+ (* +srv-shm-l3+ 8))) (r32 (+ +pt-l3d0-parent+ (* +srv-shm-l3+ 8) 4))
                 (r32 (+ +pt-l3d0-parent+ (* +cli-shm-l3+ 8))) (r32 (+ +pt-l3d0-parent+ (* +cli-shm-l3+ 8) 4))
                 (r32 (+ +pt-l3d0-child+  (* +srv-shm-l3+ 8))) (r32 (+ +pt-l3d0-child+  (* +srv-shm-l3+ 8) 4))
                 (r32 (+ +pt-l3d0-child+  (* +cli-shm-l3+ 8))) (r32 (+ +pt-l3d0-child+  (* +cli-shm-l3+ 8) 4))
                 (r32 +shm-pa+)
                 (r32 (+ +shared+ +mb-map-shm-cnt+))
                 (r32 (+ +shared+ +mb-unmap-shm-cnt+)))
           (list (logand want-rtc-pte #xFFFFFFFF) 0
                 0 0
                 (logand want-se-pte #xFFFFFFFF) 0
                 0 0
                 (logand want-sd-pte #xFFFFFFFF) 0
                 0 0
                 +res-ok+ +proc-handle+ +res-ok+ +res-ok+ +res-ok+ +res-ok+
                 +res-ok+ +res-ok+ +res-ok+
                 +res-ok+ +res-ok+ +res-ok+
                 +shm-seed-val+ +shm-seed-val+ +shm-seed-val+
                 +res-ok+ +res-ok+ +res-ok+
                 (logand want-pte #xFFFFFFFF) 0
                 (logand want-pte #xFFFFFFFF) 0
                 0 0
                 0 0
                 0 0
                 0 0
                 +shm-seed-val+
                 4 4))

    (let ((fs-ok t))
      (dolist (c '(1 2 3))
        (let* ((want-pt  (nth c *s308-core-pts*))
               (want-ct  (nth c *s308-core-cts*))
               (want-sha (nth c *s308-core-shas*))
               (want-lba (+ +lba-base+ c))
               (slot (+ +shm-pa+ (* c #x40)))
               (rc (+ +res-base+ (* c #x100)))
               (st (+ +shared+ +mb-fs-status+ (* c 32)))
               (meta (+ +shared+ +mb-rd-meta+ (* c 8)))
               (got-ct  (read-words (+ slot +slot-ct-off+) 4))
               (got-sha (read-words (+ slot +slot-sha-off+) 8))
               (got-dec (read-words (+ +shared+ +mb-dec-buf+ (* c 16)) 4))
               (got-st  (read-words st 8)))
          (when (or (not (equal got-ct want-ct))
                    (not (equal got-sha want-sha))
                    (not (equal got-dec want-pt))
                    (not (equal got-st (list +se-int-w1c+ 0 +sd-int-ok+ +sd-int-ok+
                                             +se-int-w1c+ 0 +se-int-w1c+ 0)))
                    (/= (r32 (+ meta 0)) +sector-magic+)
                    (/= (r32 (+ meta 4)) want-lba)
                    (/= (r32 (+ +shared+ +mb-srv-ct0+ (* c 4))) (first want-ct))
                    (/= (r32 (+ +shared+ +mb-srv-sha0+ (* c 4))) (first want-sha))
                    (/= (r32 (+ rc +rec-sec-sfco-magic+)) +sfco-magic+)
                    (/= (r32 (+ rc +rec-sec-sfco-ct0+)) (first want-ct))
                    (/= (r32 (+ rc +rec-sec-sfco-sha0+)) (first want-sha))
                    (/= (r32 (+ rc +rec-sec-slot-ct0+)) (first want-ct))
                    (/= (r32 (+ rc +rec-sec-slot-sha0+)) (first want-sha)))
            (setq fs-ok nil))))
      (check "Cross-ASID fs: IPC + live SDMMC4 CMD24/CMD17 & SE AES-128-CBC RT + SHA-256(ct) bit-exact"
             (list fs-ok
                   (r32 (+ r0 +rec-c0-served+))
                   (r32 (+ r0 +rec-c0-bad-sfci+))
                   (r32 (+ r0 +rec-c0-op-res+))
                   (r32 (+ r0 +rec-c0-final-rr-res+))
                   (r32 (+ +shared+ +mb-ipc-processed+))
                   (r32 (+ +shared+ +mb-fs-ops-cnt+))
                   (r32 (+ +shared+ +mb-conn-cnt+))
                   (r32 (+ +shared+ +mb-sync-cnt+))
                   (r32 (+ +shared+ +mb-rr-cnt+))
                   (r32 (+ +shared+ +mb-close-sess-cnt+))
                   (r32 (+ +shared+ +mb-close-proc-cnt+))
                   (r32 (+ r1 +rec-sec-conn-res+))  (r32 (+ r2 +rec-sec-conn-res+))  (r32 (+ r3 +rec-sec-conn-res+))
                   (r32 (+ r1 +rec-sec-sync-res+))  (r32 (+ r2 +rec-sec-sync-res+))  (r32 (+ r3 +rec-sec-sync-res+))
                   (r32 (+ r1 +rec-sec-close-res+)) (r32 (+ r2 +rec-sec-close-res+)) (r32 (+ r3 +rec-sec-close-res+))
                   (r32 (+ r1 +rec-sec-tick-ok+))   (r32 (+ r2 +rec-sec-tick-ok+))   (r32 (+ r3 +rec-sec-tick-ok+))
                   (>= (r32 (+ +shared+ +mb-sgi3-cnt+)) 1)
                   (>= (r32 (+ +shared+ +mb-sgi7-cnt+)) 1)
                   (r32 (+ r0 +rec-procnum-ok+)) (r32 (+ r1 +rec-procnum-ok+))
                   (r32 (+ r2 +rec-procnum-ok+)) (r32 (+ r3 +rec-procnum-ok+))
                   (r32 (+ r0 +rec-done-magic+)) (r32 (+ r1 +rec-done-magic+))
                   (r32 (+ r2 +rec-done-magic+)) (r32 (+ r3 +rec-done-magic+)))
             (list t
                   3 0 +res-ok+ +res-ok+
                   3 3 3 3 4 3 1
                   +res-ok+ +res-ok+ +res-ok+
                   +res-ok+ +res-ok+ +res-ok+
                   +res-ok+ +res-ok+ +res-ok+
                   1 1 1
                   t t
                   1 1 1 1
                   +done-magic+ (logior +done-magic+ 1)
                   (logior +done-magic+ 2) (logior +done-magic+ 3)))))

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

  (when (zerop *s308-fails*)
    (format t "nx_coldboot_smp4_horizon_cross_asid_fs_sdmmc_se_ipc_slice308: all passed~%")))

(run-test)
