;;;; coldboot_smp4_horizon_cross_asid_ldr_smc_jit_ipc_slice309.lisp - Slice 309:
;;;;   4-Core Horizon OS Cross-ASID "ldr:" Sysmodule (ASID=1) <-> Client App (ASID=2)
;;;;   IPC Backed by Real EL3 Secure Monitor (SMC #0) + Live Tegra X1 FUSE & SE SHA-256
;;;;   + Dual-Alias RW/RX CodeMemory AArch64 JIT Loading & Execution.
;;;;
;;;; Architecture:
;;;;   - BPMP (ARM7TDMI) writes boot seed #xB3090004 to PMC_SCRATCH0, wakes Core 0, halts.
;;;;   - All 4 CCPLEX cores boot EL3 -> NS EL2h (distinct CNTVOFF_EL2) -> NS EL1h -> EL0t.
;;;;   - Distinct Stage-1 translation tables:
;;;;       * ASID=1 (Parent, Core 0 "ldr:" sysmodule):
;;;;           - Device MMIO: GICD, GICC, RTC/PMC (#x7000E000), FUSE (#x7000F000), SE (#x70012000)
;;;;           - SharedMemory RW alias: #x80038000 -> PA #x80059000 (nG=1, AP=01 RW)
;;;;           - CodeMemory RW alias:   #x8003B000 -> PA #x80056000 (nG=1, AP=01 RW, UXN=1)
;;;;       * ASID=2 (Child, Cores 1..3 Client App):
;;;;           - Device MMIO: GICD & GICC ONLY (RTC/PMC, FUSE, SE strictly 0 / unmapped!)
;;;;           - SharedMemory RW alias: #x8003D000 -> PA #x80059000 (nG=1, AP=01 RW)
;;;;           - CodeMemory RX alias:   #x8003C000 -> PA #x80056000 (nG=1, AP=11 RO, UXN=0)
;;;;   - Real EL3 Secure Monitor (VBAR_EL3 + #x400, EC = #x17):
;;;;       * SMC #0 fn=1 (smcGetConfig): reads live PMC_SCRATCH0 + FUSE SKU/ODM4/CTRL,
;;;;         increments EL3 smc_cnt & smc_cfg_cnt, returns via ERET.
;;;;       * SMC #0 fn=2 (smcHashCheck): invokes live Tegra X1 SE SHA-256 over the
;;;;         16-byte AArch64 JIT stub, writes 32B digest to SharedMemory slot,
;;;;         increments EL3 smc_cnt & smc_hash_cnt, returns sha0 + smc_cnt via ERET.
;;;;   - Cross-ASID "ldr:" IPC flow:
;;;;       * Core 0 writes a 4-instruction (16B) AArch64 JIT stub into RW alias #x8003B000.
;;;;       * Cores 1..3 connect to "ldr:\0" (SVC #0x1F) and send "SFCI" (SVC #0x21).
;;;;       * Core 0 receives (SVC #0x43), invokes SVC #0x32 -> EL3 SMC #0 fn=1 + fn=2
;;;;         to attest the JIT stub via live SE SHA-256 + FUSE config, maps the verified
;;;;         CodeMemory RX alias into ASID=2 (L3[#x3C], AP=11, UXN=0 + IC IALLU + TLBI),
;;;;         and replies "SFCO" with sha0 & smc_cnt.
;;;;       * Cores 1..3 execute the attested JIT stub via BLR #x8003C000 (W0=core_id,
;;;;         W1=#x0309, W2=sha0), verify per-core computed output + FUSE + SHA-256 digest,
;;;;         close sessions, unmap SharedMemory & CodeMemory, and ExitProcess (SVC #0x07).

(defpackage :test-nx-smp4-horizon-cross-asid-ldr-smc-jit-ipc-slice309
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-horizon-cross-asid-ldr-smc-jit-ipc-slice309)

(defvar *s309-fails* 0)
(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn
        (incf *s309-fails*)
        (format t "FAIL ~A: got ~S want ~S~%" label got want))))

;; Physical / MMIO addresses
(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +gicd+          #x50041000)
(defconstant +gicc+          #x50042000)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +rtc+           #x7000E000) ; RTC (shares #x7000E000 page, ASID=1 EL1-only)
(defconstant +pmc+           #x7000E400) ; PMC (shares #x7000E000 page, ASID=1 EL1-only)
(defconstant +pmc-toggle+    #x7000E430)
(defconstant +fuse-page+     #x7000F000) ; FUSE page (ASID=1 EL1-only)
(defconstant +fuse+          #x7000F800) ; CTRL (#x000), SKU_INFO (#x110), ODM4 (#x1D8)
(defconstant +se+            #x70012000) ; Tegra X1 Security Engine (ASID=1 EL1-only)
(defconstant +sysctr+        #x700F0000)

;; TZRAM (EL3 Secure Monitor)
(defconstant +tzram+         #x7C010000)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +el3-smc-entry+ #x7C011800) ; VBAR_EL3 + #x400 (lower-EL AArch64 sync)
(defconstant +el3-unexp+     #x7C011C00)
(defconstant +sp3-base+      #x7C013000)

;; EL1 kernel & shared memory
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-irq-spx+   #x80014600) ; VBAR_EL1 + #x280 / #x480
(defconstant +el1-sync-el0t+ #x80014800) ; VBAR_EL1 + #x400 (SVC from EL0t)
(defconstant +el1-unexp+     #x80016F00)
(defconstant +sp1-base+      #x80019000)
(defconstant +shared+        #x80020000) ; L3[#x20] AP=01 (EL1/EL0 RW)
(defconstant +res-base+      #x80020400) ; +shared+ + #x400, 4 cores x #x100
(defconstant +tls-base+      #x80021000) ; L3[#x21] AP=01 (EL1/EL0 RW), 4 cores x #x200

;; Page tables (distinct ASID=1 Parent vs ASID=2 Child)
(defconstant +pt-l1-parent+     #x80024000)
(defconstant +pt-l2-dev-parent+ #x80025000)
(defconstant +pt-l3-pmc-parent+ #x80026000) ; L3[#x0E]=RTC/PMC, L3[#x0F]=FUSE, L3[#x12]=SE
(defconstant +pt-l2-parent+     #x80027000)
(defconstant +pt-l3d0-parent+   #x80028000)
(defconstant +pt-l3-d1+         #x80029000)
(defconstant +pt-l3-gic+        #x8002A000) ; L3[#x41]=GICD, L3[#x42]=GICC (shared)
(defconstant +pt-l1-child+      #x8002B000)
(defconstant +pt-l2-child+      #x8002C000)
(defconstant +pt-l3d0-child+    #x8002D000)
(defconstant +pt-l2-dev-child+  #x8002E000)
(defconstant +pt-l3-pmc-child+  #x8002F000) ; Child: L3[#x0E]=0, L3[#x0F]=0, L3[#x12]=0

;; Cross-ASID SharedMemory (one backing PA, distinct VAs per ASID)
(defconstant +srv-shm-l3+    #x38)
(defconstant +cli-shm-l3+    #x3D)
(defconstant +srv-shm-va+    #x80038000) ; Mapped ONLY in ASID=1 ("ldr:")
(defconstant +cli-shm-va+    #x8003D000) ; Mapped ONLY in ASID=2 (Client)
(defconstant +shm-pa+        #x80059000) ; Backing physical page

;; Dual-alias CodeMemory for AArch64 JIT (one backing PA, RW UXN=1 in ASID=1, RX UXN=0 in ASID=2)
(defconstant +cmem-rw-l3+    #x3B)
(defconstant +cmem-rx-l3+    #x3C)
(defconstant +cmem-rw-va+    #x8003B000) ; Mapped ONLY in ASID=1 (Owner RW, UXN=1)
(defconstant +cmem-rx-va+    #x8003C000) ; Mapped ONLY in ASID=2 (Slave RX, UXN=0)
(defconstant +cmem-pa+       #x80056000) ; 4 KiB backing physical page for JIT stub

;; Per-client SharedMemory slot offsets (+shm-pa+ + core_id * #x40)
(defconstant +slot-seed-off+ #x00)      ; PMC_SCRATCH0 boot seed from EL3 smcGetConfig
(defconstant +slot-sku-off+  #x04)      ; FUSE_SKU_INFO (#x83)
(defconstant +slot-odm4-off+ #x08)      ; FUSE_RESERVED_ODM4 (#x204)
(defconstant +slot-ctrl-off+ #x0C)      ; FUSE_FUSECTRL (#x00040000)
(defconstant +slot-smc-off+  #x10)      ; EL3 smc_cnt returned by smcHashCheck
(defconstant +slot-sha-off+  #x20)      ; 32B SE SHA-256(jit_stub) digest

;; EL1-only kernel data
(defconstant +kdata+         #x80040000) ; L3[#x40] AP=00 (EL1-only RW)

;; PTE attributes
(defconstant +pte-table+     #x003)
(defconstant +pte-el1-rw+    #x703)      ; Normal WB, AP=00 (EL1 RW)
(defconstant +pte-el0-rw+    #x743)      ; Normal WB, AP=01 (EL1/EL0 RW)
(defconstant +pte-el0-ng-rw+ #xF43)      ; Normal WB, nG=1, AP=01 (per-ASID EL1/EL0 RW)
(defconstant +pte-el0-ng-ro+ #xFC3)      ; Normal WB, nG=1, AP=11 (per-ASID EL1/EL0 RO)
(defconstant +pte-el1-dev+   #x707)      ; Device-nGnRnE, AP=00
(defconstant +pte-uxn-hi+    #x00400000) ; Bit 54 (UXN) in high 32-bit word

;; EL2 & EL0 addresses
(defconstant +vbar-el2+      #x80060000)
(defconstant +el2-unexp+     #x80060A00)
(defconstant +el2-entry+     #x80062000)
(defconstant +sp2-base+      #x80064800)
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211000) ; stride #x2000 per core

;; System register values
(defconstant +scr-el3-ns+    #x505)              ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +tcr-val+       #x0000001080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, AS=1
(defconstant +mair-val+      #x00000000000000FF) ; AttrIndx0=Normal WB, AttrIndx1=Device-nGnRnE
(defconstant +sctlr-on+      #x00001005)         ; I(12) | C(2) | M(0)
(defconstant +cpacr-fpen+    #x00300000)         ; FPEN=11
(defconstant +rel-sec-mask+  #x200E000E)         ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)

;; GICv2 SGIs
(defconstant +sgi-ipc+       3)
(defconstant +sgi-start+     7)
(defconstant +isenabler0+    #x00000088) ; SGI #3 & SGI #7
(defconstant +iprio-r0+      #x20000000) ; ID 3 (SGI #3) = #x20
(defconstant +iprio-r1+      #x20000000) ; ID 7 (SGI #7) = #x20
(defconstant +sgir-core0-3+  #x00018003) ; TargetList=CPU0 (0x1), NSATT=1, INTID=3
(defconstant +sgir-sec-7+    #x000E8007) ; TargetList=CPU1..3 (0xE), NSATT=1, INTID=7

;; Test constants
(defconstant +boot-seed+     #xB3090004)
(defconstant +done-mark+     #xD3090000)
(defconstant +done-magic+    #x4C443900) ; "LD9\0"
(defconstant +shm-seed-val+  #x5A5A0309)
(defconstant +port-ldr+      #x3A72646C) ; "ldr:"
(defconstant +jit-tag+       #x0309)
(defconstant +sess-hdl-base+ #x00010000) ; atomic inc yields #x00010001..#x00010003
(defconstant +shm-handle+    #x00060001)
(defconstant +cmem-handle+   #x00090001)
(defconstant +proc-handle+   #x000B0001)
(defconstant +shm-size+      #x1000)
(defconstant +page-size+     #x1000)
(defconstant +sfci-magic+    #x49434653) ; "SFCI"
(defconstant +sfco-magic+    #x4F434653) ; "SFCO"

;; CodeMemory operations & permissions
(defconstant +cmem-op-map-owner+   0)
(defconstant +cmem-op-map-slave+   1)
(defconstant +cmem-op-unmap-owner+ 2)
(defconstant +cmem-op-unmap-slave+ 3)
(defconstant +perm-rw+             3)
(defconstant +perm-rx+             5)

;; Expected Tegra X1 FUSE hardware values (verified in Slice 307)
(defconstant +fuse-ctrl-ok+  #x00040000)
(defconstant +fuse-sku-want+ #x83)
(defconstant +fuse-odm4-want+ #x204)

;; Tegra X1 SE SHA-256 constants (verified in Slices 306 & 308)
(defconstant +se-int-w1c+    #x1A)       ; IN_DONE | OUT_DONE | OP_DONE
(defconstant +se-cfg-sha256+ #x05003004) ; enc_mode=5 (SHA-256), enc_alg=3 (SHA), dst=1 (hash regs)

;; 4-instruction (16-byte) AArch64 JIT stub:
;;   0x00: ADD W0, W0, W1   (#x0B010000)  ; W0 = core_id + jit_tag
;;   0x04: ADD W0, W0, W2   (#x0B020000)  ; W0 = (core_id + jit_tag + sha0) mod 2^32
;;   0x08: NOP              (#xD503201F)
;;   0x0C: RET              (#xD65F03C0)
(defconstant +jit-insn0+ #x0B010000)
(defconstant +jit-insn1+ #x0B020000)
(defconstant +jit-insn2+ #xD503201F)
(defconstant +jit-insn3+ #xD65F03C0)
;; Expected big-endian SE_HASH_RESULT_0..7 for the 16B JIT stub (Python hashlib.sha256)
(defparameter *s309-jit-sha*
  '(#x1F81B852 #x0D28F5E0 #x508A07B1 #xFC0D71FE #xBD6974C6 #x86F7C332 #xF86F41A8 #x3EF73362))
(defconstant +jit-sha0+ #x1F81B852)

;; Results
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

;; EL3 Secure Monitor SMC function IDs
(defconstant +smc-get-config+  1) ; returns (res, boot_seed, fuse_sku, fuse_odm4, fuse_ctrl, smc_cnt)
(defconstant +smc-hash-check+  2) ; args (core_id, payload_pa) -> live SE SHA-256 -> (res, sha0, smc_cnt, se_int)

;; TLS IPC buffer offsets (relative to TPIDRRO_EL0)
(defconstant +tls-magic+     #x00)
(defconstant +tls-cmd-res+   #x04)
(defconstant +tls-arg-val+   #x08)

;; SVCs
(defconstant +svc-exit+          #x07)
(defconstant +svc-procnum+       #x10)
(defconstant +svc-map-shm+       #x13)
(defconstant +svc-unmap-shm+     #x14)
(defconstant +svc-close-hdl+     #x16)
(defconstant +svc-wait-sync+     #x18)
(defconstant +svc-connect-port+  #x1F)
(defconstant +svc-send-sync+     #x21)
(defconstant +svc-ldr-attest+    #x32) ; ASID=1 Core 0 only: copy 16B JIT stub -> EL3 SMC #0 (fn=1,2)
(defconstant +svc-reply-and-rcv+ #x43)
(defconstant +svc-ctrl-cmem+     #x4C) ; ControlCodeMemory dual-alias RW/RX
(defconstant +svc-create-proc+   #x79)
(defconstant +svc-start-proc+    #x7A)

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
(defconstant +mb-cli-done-ipc+    #x0AC) ; barrier before clients unmap
(defconstant +mb-parent-asid+     #x0B0) ; 4 words
(defconstant +mb-child-asid+      #x0C0) ; 4 words
(defconstant +mb-reply-ready+     #x0D0) ; 4 words
(defconstant +mb-ring-buf+        #x0E0) ; 4 words (client core_id)
(defconstant +mb-ring-hdl+        #x0F0) ; 4 words (client session handle)
(defconstant +mb-srv-pte-lo+      #x100)
(defconstant +mb-srv-pte-hi+      #x104)
(defconstant +mb-cli-pte-lo+      #x108)
(defconstant +mb-cli-pte-hi+      #x10C)
(defconstant +mb-ldr-ops-cnt+     #x110) ; expect 3
(defconstant +mb-cmem-rw-pte-lo+  #x114)
(defconstant +mb-cmem-rw-pte-hi+  #x118)
(defconstant +mb-cmem-rx-pte-lo+  #x11C)
(defconstant +mb-cmem-rx-pte-hi+  #x120)
(defconstant +mb-cmem-ctrl-cnt+   #x124) ; expect 4 (MapOwner, MapSlave, UnmapSlave, UnmapOwner)
(defconstant +mb-srv-sha0+        #x130) ; 4 words: sha0 returned to Core 0
(defconstant +mb-srv-smc+         #x140) ; 4 words: smc_cnt returned to Core 0
(defconstant +mb-smc-cnt+         #x150) ; expect 6 (3 x fn=1 + 3 x fn=2)
(defconstant +mb-smc-cfg-cnt+     #x154) ; expect 3
(defconstant +mb-smc-hash-cnt+    #x158) ; expect 3
(defconstant +mb-esr-el3+         #x15C) ; expect EC = #x17 in bits [31:26]
(defconstant +mb-smc-el+          #x160) ; expect 12 (EL3)
(defconstant +mb-se-status+       #x164) ; expect +se-int-w1c+ (#x1A)
(defconstant +mb-se-err+          #x168) ; expect 0

;; Per-core result record offsets (+res-base+ + core_id * #x100)
(defconstant +rec-procnum-ok+      #x00)
(defconstant +rec-done-magic+      #x04)
;; Core 0 ("ldr:" Server, ASID=1)
(defconstant +rec-c0-create-res+   #x10)
(defconstant +rec-c0-proc-hdl+     #x14)
(defconstant +rec-c0-map-res+      #x18)
(defconstant +rec-c0-own-mres+     #x1C)
(defconstant +rec-c0-start-res+    #x20)
(defconstant +rec-c0-served+       #x24)
(defconstant +rec-c0-bad-sfci+     #x28)
(defconstant +rec-c0-op-res+       #x2C)
(defconstant +rec-c0-slv-mres+     #x30)
(defconstant +rec-c0-final-rr-res+ #x34)
(defconstant +rec-c0-slv-ures+     #x38)
(defconstant +rec-c0-own-ures+     #x3C)
(defconstant +rec-c0-unmap-res+    #x40)
(defconstant +rec-c0-close-res+    #x44)
;; Cores 1..3 (Clients, ASID=2)
(defconstant +rec-sec-start-wres+  #x40)
(defconstant +rec-sec-map-res+     #x44)
(defconstant +rec-sec-seed-seen+   #x48)
(defconstant +rec-sec-conn-res+    #x4C)
(defconstant +rec-sec-sess-hdl+    #x50)
(defconstant +rec-sec-sync-res+    #x54)
(defconstant +rec-sec-sfco-magic+  #x58)
(defconstant +rec-sec-sfco-sha0+   #x5C)
(defconstant +rec-sec-sfco-smc+    #x60)
(defconstant +rec-sec-jit-ret+     #x64)
(defconstant +rec-sec-close-res+   #x68)
(defconstant +rec-sec-unmap-res+   #x6C)
(defconstant +rec-sec-tick-ok+     #x70)
(defconstant +rec-sec-slot-seed+   #x74)
(defconstant +rec-sec-slot-sku+    #x78)
(defconstant +rec-sec-slot-odm4+   #x7C)
(defconstant +rec-sec-slot-ctrl+   #x80)
(defconstant +rec-sec-slot-smc+    #x84)
(defconstant +rec-sec-slot-sha0+   #x88)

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
(defconstant +k-ldr-lock+     #x100)
(defconstant +k-se-in-buf+    #x140) ; 16B copy of AArch64 JIT stub for SE SHA-256
(defconstant +k-se-ll-in+     #x180) ; 12B: {count-1=0, addr, size=16}

;; Memory helpers
(defun r32 (pa)     (logand (soc-read32 pa) #xFFFFFFFF))
(defun w32 (pa val) (soc-write32 pa (logand val #xFFFFFFFF) +all+))
(defun w64 (pa val)
  (w32 pa (logand val #xFFFFFFFF))
  (w32 (+ pa 4) (logand (ash val -32) #xFFFFFFFF)))
(defun read-words (base n)
  (let ((out nil))
    (dotimes (i n (nreverse out))
      (push (r32 (+ base (* i 4))) out))))

;; ARM32 (BPMP)
(defconstant +arm-b-self+ #xEAFFFFFE)
(defun arm-ldr (rd rn off) (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off) (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))

;; AArch64 encoders
(defun a64-nop ()                 #xD503201F)
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-wfi ()                 #xD503207F)
(defun a64-wfe ()                 #xD503205F)
(defun a64-sev ()                 #xD503209F)
(defun a64-daifclr-irq ()         #xD50342FF) ; MSR DAIFClr, #2
(defun a64-daifset-irq ()         #xD50342DF) ; MSR DAIFSet, #2
(defun a64-ic-iallu ()            #xD508751F) ; IC IALLU
(defun a64-tlbi-vmalle1 ()        #xD508871F)
(defun a64-tlbi-vae1is (rt)       (logior #xD5088320 (logand rt 31)))
(defun a64-tlbi-aside1is (rt)     (logior #xD5088340 (logand rt 31)))
(defun a64-blr (rn)               (logior #xD63F0000 (ash (logand rn 31) 5)))
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-smc (imm16)            (logior #xD4000003 (ash (logand imm16 #xFFFF) 5)))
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
(defun a64-lsr-w-imm (rd rn sh)
  (logior #x53007C00 (ash (logand sh 31) 16) (ash rn 5) rd))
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

;; Emitter helpers
(defvar *s309-emit-pc* 0)
(defun emit-at (addr) (setq *s309-emit-pc* addr))
(defun patch32 (addr insn) (w32 addr insn))
(defun emit (insn)
  (w32 *s309-emit-pc* insn)
  (incf *s309-emit-pc* 4))
(defun emit-imm32 (rd val)
  (let ((v (logand val #xFFFFFFFF)))
    (emit (a64-movz rd (logand v #xFFFF) 0))
    (let ((hi (logand (ash v -16) #xFFFF)))
      (when (/= hi 0)
        (emit (a64-movk rd hi 1))))))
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
  (let ((loop-pc *s309-emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop-pc *s309-emit-pc*) -2)))))
(defun emit-lock-acquire (addr-reg val-reg status-reg)
  (let ((loop-pc *s309-emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-cbnz-w val-reg (ash (- loop-pc *s309-emit-pc*) -2)))
    (emit-imm32 val-reg 1)
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop-pc *s309-emit-pc*) -2)))))
(defun emit-spin-lock (lock-addr-reg tmp-reg status-reg)
  (let ((retry *s309-emit-pc*))
    (emit (a64-ldaxr-w tmp-reg lock-addr-reg))
    (emit (a64-cbz-w tmp-reg 0))
    (let ((b-try (- *s309-emit-pc* 4)))
      (emit (a64-wfe))
      (emit (a64-b (ash (- retry *s309-emit-pc*) -2)))
      (patch32 b-try (a64-cbz-w tmp-reg (ash (- *s309-emit-pc* b-try) -2))))
    (emit-imm32 tmp-reg 1)
    (emit (a64-stlxr-w status-reg tmp-reg lock-addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- retry *s309-emit-pc*) -2)))))
(defun emit-spin-unlock (lock-addr-reg tmp-reg status-reg)
  (declare (ignore status-reg))
  (emit (a64-dsb-ish))
  (emit-imm32 tmp-reg 0)
  (emit (a64-strw tmp-reg lock-addr-reg 0))
  (emit (a64-dsb-ish))
  (emit (a64-sev)))
(defun emit-bpmp-store-lit (addr-idx val-idx)
  (emit (arm-ldr 1 0 (* addr-idx 4)))
  (emit (arm-ldr 2 0 (* val-idx 4)))
  (emit (arm-str 2 1 0)))
(defun put-bpmp-lits (vals)
  (let ((i 0))
    (dolist (v vals)
      (w32 (+ +iram-lit+ (* i 4)) v)
      (incf i))))
(defun emit-vec-branch (base off target)
  (emit-at (+ base off))
  (emit (a64-b (ash (- target (+ base off)) -2))))
(defun emit-unexp-handler (addr el-tag)
  (emit-at addr)
  (emit-imm32 10 +shared+)
  (emit-imm32 11 1)
  (emit (a64-strw 11 10 +mb-unexp-cnt+))
  (emit-imm32 11 el-tag)
  (emit (a64-strw 11 10 +mb-unexp-el+))
  (emit (a64-mrs 3 (ash el-tag -1) 5 2 0 11))
  (emit (a64-strw 11 10 +mb-unexp-esr+))
  (emit (a64-b 0)))

;; Build distinct Parent (ASID=1, "ldr:") and Child (ASID=2, Client) Stage-1 page tables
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
  ;; Parent (ASID=1) Device MMIO: RTC/PMC (#x7000E000), FUSE (#x7000F000), SE (#x70012000)
  (w64 (+ +pt-l2-dev-parent+ (* 128 8)) (logior +pt-l3-gic+ +pte-table+))
  (w64 (+ +pt-l2-dev-parent+ (* 384 8)) (logior +pt-l3-pmc-parent+ +pte-table+))
  (w64 (+ +pt-l3-pmc-parent+ (* #x0E 8)) (logior +rtc+ +pte-el1-dev+))
  (w64 (+ +pt-l3-pmc-parent+ (* #x0F 8)) (logior +fuse-page+ +pte-el1-dev+))
  (w64 (+ +pt-l3-pmc-parent+ (* #x12 8)) (logior +se+ +pte-el1-dev+))
  ;; Child (ASID=2) Device MMIO: GICD & GICC ONLY
  ;; RTC/PMC (L3[#x0E]), FUSE (L3[#x0F]), and SE (L3[#x12]) are strictly 0!
  (w64 (+ +pt-l2-dev-child+ (* 128 8)) (logior +pt-l3-gic+ +pte-table+))
  (w64 (+ +pt-l2-dev-child+ (* 384 8)) (logior +pt-l3-pmc-child+ +pte-table+))
  (w64 (+ +pt-l3-pmc-child+ (* #x0E 8)) 0)
  (w64 (+ +pt-l3-pmc-child+ (* #x0F 8)) 0)
  (w64 (+ +pt-l3-pmc-child+ (* #x12 8)) 0)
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
      ;; Cross-ASID SharedMemory & CodeMemory slots start strictly UNMAPPED (0)
      (w64 (+ l3d0 (* +srv-shm-l3+ 8)) 0)
      (w64 (+ l3d0 (* +cli-shm-l3+ 8)) 0)
      (w64 (+ l3d0 (* +cmem-rw-l3+ 8)) 0)
      (w64 (+ l3d0 (* +cmem-rx-l3+ 8)) 0))))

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

;; Stage 2a: 4-Core EL3 + Real Secure Monitor (SMC #0, EC = #x17)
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
  (let ((b-sec *s309-emit-pc*))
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
    (patch32 b-sec (a64-b-ne (ash (- *s309-emit-pc* b-sec) -2))))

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

  ;; VBAR_EL3 vectors: +0x400 handles SMC #0 (EC = #x17); all others park
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el3+ off +el3-unexp+))
  (emit-vec-branch +vbar-el3+ #x400 +el3-smc-entry+)
  (emit-unexp-handler +el3-unexp+ 6)

  ;; EL3 Secure Monitor SMC #0 Handler (physical addressing, MMU off)
  ;; Preserves X19..X24; uses X10..X15 as scratch, X0..X5 as args/return.
  (emit-at +el3-smc-entry+)
  (emit (a64-mrs 3 6 5 2 0 10))                         ; X10 = ESR_EL3
  (emit-imm32 12 +shared+)
  (emit (a64-strw 10 12 +mb-esr-el3+))
  (emit (a64-mrs 3 0 4 2 2 11))                         ; CurrentEL = 12 (EL3)
  (emit (a64-strw 11 12 +mb-smc-el+))
  (emit (a64-lsr-w-imm 11 10 26))                       ; W11 = EC = ESR_EL3[31:26]
  (emit (a64-cmp-w-imm 11 #x17))                        ; EC == SMC64?
  (let ((b-bad-ec *s309-emit-pc*)) (emit 0)

    ;; fn=1: smcGetConfig() -> W0=res, W1=boot_seed, W2=fuse_sku, W3=fuse_odm4, W4=fuse_ctrl, W5=smc_cnt
    (emit (a64-cmp-w-imm 0 +smc-get-config+))
    (let ((b-not1 *s309-emit-pc*)) (emit 0)
      (emit-imm32 10 +pmc+)
      (emit (a64-ldrw 1 10 #x050))                      ; W1 = PMC_SCRATCH0 (boot seed)
      (emit-imm32 10 +fuse+)
      (emit (a64-ldrw 2 10 #x110))                      ; W2 = FUSE_SKU_INFO (#x83)
      (emit (a64-ldrw 3 10 #x1D8))                      ; W3 = FUSE_RESERVED_ODM4 (#x204)
      (emit (a64-ldrw 4 10 #x000))                      ; W4 = FUSE_FUSECTRL (#x00040000)
      (emit-imm32 13 (+ +shared+ +mb-smc-cfg-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit-imm32 13 (+ +shared+ +mb-smc-cnt+))
      (emit-atomic-inc 13 5 15)                         ; W5 = new smc_cnt
      (emit (a64-dsb-ish))
      (emit-imm32 0 +res-ok+)
      (emit (a64-eret))
      (patch32 b-not1 (a64-b-ne (ash (- *s309-emit-pc* b-not1) -2))))

    ;; fn=2: smcHashCheck(W1=core_id, W2=payload_pa) -> live SE SHA-256 -> W0=res, W1=sha0, W2=smc_cnt, W3=se_int
    (emit (a64-cmp-w-imm 0 +smc-hash-check+))
    (let ((b-not2 *s309-emit-pc*)) (emit 0)
      (emit-imm32 10 +se+)
      (emit-imm32 11 +se-cfg-sha256+)
      (emit (a64-strw 11 10 #x014))                     ; SE_CONFIG = SHA-256 -> hash regs
      (emit-imm32 11 1)
      (emit (a64-strw 11 10 #x200))                     ; SE_SHA_CONFIG = INIT
      (emit-imm32 11 128)
      (emit (a64-strw 11 10 #x204))                     ; SE_SHA_MSG_LENGTH_0 = 128 bits (16B)
      (emit (a64-strw 11 10 #x214))                     ; SE_SHA_MSG_LEFT_0   = 128 bits (16B)
      (emit-imm32 11 0)
      (emit (a64-strw 11 10 #x208))
      (emit (a64-strw 11 10 #x218))
      (emit-imm32 11 (+ +kdata+ +k-se-ll-in+))
      (emit (a64-strw 2 11 4))                          ; ll_in.addr = payload_pa
      (emit (a64-strw 11 10 #x018))                     ; SE_IN_LL_ADDR
      (emit-imm32 11 1)
      (emit (a64-strw 11 10 #x008))                     ; SE_OPERATION = START
      (emit (a64-ldrw 3 10 #x010))                      ; W3 = SE_INT_STATUS (expect #x1A)
      (emit (a64-ldrw 14 10 #x804))                     ; W14 = SE_ERR_STATUS (expect 0)
      (emit-imm32 11 +se-int-w1c+)
      (emit (a64-strw 11 10 #x010))                     ; W1C SE_INT_STATUS
      (emit (a64-strw 3 12 +mb-se-status+))
      (emit (a64-strw 14 12 +mb-se-err+))
      ;; Copy SE_HASH_RESULT_0..7 (#x030..#x04C) to +shm-pa+ + core_id*#x40 + +slot-sha-off+
      (emit-imm32 15 +shm-pa+)
      (emit (a64-add-x-lsl 15 15 1 6))
      (emit (a64-add-x-imm 15 15 +slot-sha-off+))
      (dotimes (i 8)
        (let ((off (* i 4)))
          (emit (a64-ldrw 14 10 (+ #x030 off)))
          (emit (a64-strw 14 15 off))))
      (emit (a64-ldrw 1 10 #x030))                      ; W1 = sha0 (SE_HASH_RESULT_0)
      (emit-imm32 13 (+ +shared+ +mb-smc-hash-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit-imm32 13 (+ +shared+ +mb-smc-cnt+))
      (emit-atomic-inc 13 2 15)                         ; W2 = new smc_cnt
      (emit (a64-dsb-ish))
      (emit-imm32 0 +res-ok+)
      (emit (a64-eret))
      (patch32 b-not2 (a64-b-ne (ash (- *s309-emit-pc* b-not2) -2))))

    ;; Unknown SMC function ID
    (emit-imm32 0 +res-inv-arg+)
    (emit (a64-eret))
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
  (let ((b-sec *s309-emit-pc*)) (emit 0)

    ;; ------------------------------------------------------------
    ;; CORE 0: "ldr:" Sysmodule (PID=1, ASID=1, VA #x80038000 / #x8003B000 RW)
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
    (emit-imm32 3 +perm-rw+)
    (emit (a64-svc +svc-map-shm+))
    (emit (a64-strw 0 21 +rec-c0-map-res+))

    ;; 3. ControlCodeMemory(MapOwner=0, #x8003B000, #x1000, RW=3) in ASID=1 (UXN=1)
    (emit-imm32 0 +cmem-handle+)
    (emit-imm32 1 +cmem-op-map-owner+)
    (emit-imm32 2 +cmem-rw-va+)
    (emit-imm32 3 +page-size+)
    (emit-imm32 4 +perm-rw+)
    (emit (a64-svc +svc-ctrl-cmem+))
    (emit (a64-strw 0 21 +rec-c0-own-mres+))

    ;; 4. Write SharedMemory seed + 4-instruction (16B) AArch64 JIT stub to RW alias
    (emit-imm32 24 +srv-shm-va+)
    (emit-imm32 9 +shm-seed-val+)
    (emit (a64-strw 9 24 0))
    (emit-imm32 10 +cmem-rw-va+)
    (emit-imm32 9 +jit-insn0+) (emit (a64-strw 9 10 0))
    (emit-imm32 9 +jit-insn1+) (emit (a64-strw 9 10 4))
    (emit-imm32 9 +jit-insn2+) (emit (a64-strw 9 10 8))
    (emit-imm32 9 +jit-insn3+) (emit (a64-strw 9 10 12))
    (emit (a64-dsb-ish))

    ;; 5. StartProcess(proc_handle, main_prio=44, stack_size=#x1000) -> wakes Cores 1..3 (SGI #7)
    (emit (a64-add-x-imm 0 23 0))
    (emit-imm32 1 +main-prio+)
    (emit-imm32 2 +stack-size+)
    (emit (a64-svc +svc-start-proc+))
    (emit (a64-strw 0 21 +rec-c0-start-res+))

    ;; Reuse X23 as reply_target_handle
    (emit-imm32 23 0)

    ;; 6. "ldr:" IPC Server Loop via SVC #0x43 ReplyAndReceive + SVC #0x32 (EL3 SMC #0)
    (let ((srv-loop *s309-emit-pc*))
      (emit (a64-add-x-imm 0 23 0))
      (emit-imm32 1 0)
      (emit (a64-svc +svc-reply-and-rcv+))
      (emit (a64-add-x-imm 23 1 0))                     ; X23 = client session handle
      ;; Read "SFCI" request from Core 0's own TPIDRRO_EL0 TLS
      (emit (a64-ldrw 9 22 +tls-magic+))
      (emit (a64-ldrw 10 22 +tls-cmd-res+))             ; W10 = client core_id (1..3)
      (emit-imm32 11 +sfci-magic+)
      (emit (a64-cmp-w 9 11))
      (let ((b-sfci-ok *s309-emit-pc*)) (emit 0)
        (emit (a64-ldrw 12 21 +rec-c0-bad-sfci+))
        (emit (a64-add-w-imm 12 12 1))
        (emit (a64-strw 12 21 +rec-c0-bad-sfci+))
        (patch32 b-sfci-ok (a64-b-eq (ash (- *s309-emit-pc* b-sfci-ok) -2))))
      ;; Invoke SVC #0x32(slot_va, core_id) -> EL3 SMC #0 fn=1 (FUSE/seed) & fn=2 (SE SHA-256)
      (emit (a64-add-x-lsl 0 24 10 6))                  ; X0 = #x80038000 + core_id * #x40
      (emit (a64-add-x-imm 1 10 0))                     ; X1 = core_id (1..3)
      (emit (a64-svc +svc-ldr-attest+))
      (emit (a64-strw 0 21 +rec-c0-op-res+))
      ;; Reload core_id from TLS (never trust X10 across SVC)
      (emit (a64-ldrw 10 22 +tls-cmd-res+))
      (emit (a64-lsl-x-imm 12 10 2))
      (emit (a64-add-x-imm 14 20 +mb-srv-sha0+))
      (emit (a64-strw-reg 6 14 12))                     ; W6 = sha0
      (emit (a64-add-x-imm 14 20 +mb-srv-smc+))
      (emit (a64-strw-reg 7 14 12))                     ; W7 = smc_cnt
      ;; On first attested request, map verified CodeMemory RX alias into ASID=2 (L3[#x3C], UXN=0)
      (emit (a64-ldrw 12 21 +rec-c0-served+))
      (emit (a64-cbnz-w 12 0))
      (let ((b-already-mapped (- *s309-emit-pc* 4)))
        (emit-imm32 0 +cmem-handle+)
        (emit-imm32 1 +cmem-op-map-slave+)
        (emit-imm32 2 +cmem-rx-va+)
        (emit-imm32 3 +page-size+)
        (emit-imm32 4 +perm-rx+)
        (emit (a64-svc +svc-ctrl-cmem+))
        (emit (a64-strw 0 21 +rec-c0-slv-mres+))
        ;; Reload sha0 & smc_cnt from shared mailbox after SVC
        (emit (a64-ldrw 14 22 +tls-cmd-res+))
        (emit (a64-add-x-lsl 15 20 14 2))
        (emit (a64-ldrw 6 15 +mb-srv-sha0+))
        (emit (a64-ldrw 7 15 +mb-srv-smc+))
        (patch32 b-already-mapped (a64-cbnz-w 12 (ash (- *s309-emit-pc* b-already-mapped) -2))))
      ;; Write "SFCO" reply into Core 0's own TLS: tls-cmd-res = sha0, tls-arg-val = smc_cnt
      (emit-imm32 11 +sfco-magic+)
      (emit (a64-strw 11 22 +tls-magic+))
      (emit (a64-strw 6 22 +tls-cmd-res+))
      (emit (a64-strw 7 22 +tls-arg-val+))
      (emit (a64-dsb-ish))
      ;; Loop until 3 clients served
      (emit (a64-ldrw 12 21 +rec-c0-served+))
      (emit (a64-add-w-imm 12 12 1))
      (emit (a64-strw 12 21 +rec-c0-served+))
      (emit (a64-cmp-w-imm 12 3))
      (emit (a64-b-cc (ash (- srv-loop *s309-emit-pc*) -2))))

    ;; 7. Final SVC #0x43 (no_wait=1) to deliver the 3rd reply
    (emit (a64-add-x-imm 0 23 0))
    (emit-imm32 1 1)
    (emit (a64-svc +svc-reply-and-rcv+))
    (emit (a64-strw 0 21 +rec-c0-final-rr-res+))

    ;; 8. Wait for all 3 clients to finish IPC + RX JIT execution before unmapping
    (let ((wait-cli *s309-emit-pc*))
      (emit (a64-ldrw 9 20 +mb-cli-done-ipc+))
      (emit (a64-cmp-w-imm 9 3))
      (emit (a64-b-ne (ash (- wait-cli *s309-emit-pc*) -2))))
    (emit (a64-dsb-ish))

    ;; 9. UnmapSlave (ASID=2 RX alias) & UnmapOwner (ASID=1 RW alias)
    (emit-imm32 0 +cmem-handle+)
    (emit-imm32 1 +cmem-op-unmap-slave+)
    (emit-imm32 2 +cmem-rx-va+)
    (emit-imm32 3 +page-size+)
    (emit-imm32 4 0)
    (emit (a64-svc +svc-ctrl-cmem+))
    (emit (a64-strw 0 21 +rec-c0-slv-ures+))

    (emit-imm32 0 +cmem-handle+)
    (emit-imm32 1 +cmem-op-unmap-owner+)
    (emit-imm32 2 +cmem-rw-va+)
    (emit-imm32 3 +page-size+)
    (emit-imm32 4 0)
    (emit (a64-svc +svc-ctrl-cmem+))
    (emit (a64-strw 0 21 +rec-c0-own-ures+))

    ;; 10. UnmapSharedMemory(#x00060001, #x80038000, #x1000) in ASID=1
    (emit-imm32 0 +shm-handle+)
    (emit-imm32 1 +srv-shm-va+)
    (emit-imm32 2 +shm-size+)
    (emit (a64-svc +svc-unmap-shm+))
    (emit (a64-strw 0 21 +rec-c0-unmap-res+))

    ;; 11. CloseHandle(proc_handle)
    (emit (a64-ldrw 0 21 +rec-c0-proc-hdl+))
    (emit (a64-svc +svc-close-hdl+))
    (emit (a64-strw 0 21 +rec-c0-close-res+))

    ;; 12. Done magic & ExitProcess
    (emit-imm32 9 +done-magic+)
    (emit (a64-strw 9 21 +rec-done-magic+))
    (emit (a64-svc +svc-exit+))
    (emit (a64-b 0))

    ;; ------------------------------------------------------------
    ;; CORES 1..3: Client App (PID=2, ASID=2, VA #x8003D000 RW / #x8003C000 RX)
    ;; ------------------------------------------------------------
    (patch32 b-sec (a64-b-ne (ash (- *s309-emit-pc* b-sec) -2)))

    ;; 1. Wait for StartProcess (SGI #7); EL1 switches TTBR0_EL1 to ASID=2 + TLBI ASIDE1IS
    (emit-imm32 0 0)
    (emit-imm32 1 1)
    (emit (a64-svc +svc-wait-sync+))
    (emit (a64-strw 0 21 +rec-sec-start-wres+))

    ;; 2. MapSharedMemory(#x00060001, #x8003D000, #x1000, RW=3) in ASID=2
    (emit-imm32 0 +shm-handle+)
    (emit-imm32 1 +cli-shm-va+)
    (emit-imm32 2 +shm-size+)
    (emit-imm32 3 +perm-rw+)
    (emit (a64-svc +svc-map-shm+))
    (emit (a64-strw 0 21 +rec-sec-map-res+))

    ;; 3. Read Server's #x5A5A0309 seed from #x8003D000
    (emit-imm32 24 +cli-shm-va+)
    (emit (a64-ldrw 9 24 0))
    (emit (a64-strw 9 21 +rec-sec-seed-seen+))
    (emit (a64-dsb-ish))

    ;; 4. ConnectToNamedPort("ldr:") -> X0=res, X1=session_handle
    (emit-imm32 0 +port-ldr+)
    (emit (a64-svc +svc-connect-port+))
    (emit (a64-strw 0 21 +rec-sec-conn-res+))
    (emit (a64-strw 1 21 +rec-sec-sess-hdl+))
    (emit (a64-add-x-imm 23 1 0))

    ;; 5. Write CMIF/"SFCI" request: core_id and jit_tag = #x0309
    (emit-imm32 9 +sfci-magic+)
    (emit (a64-strw 9 22 +tls-magic+))
    (emit (a64-strw 19 22 +tls-cmd-res+))
    (emit-imm32 9 +jit-tag+)
    (emit (a64-strw 9 22 +tls-arg-val+))
    (emit (a64-dsb-ish))
    (emit (a64-add-x-imm 0 23 0))
    (emit (a64-svc +svc-send-sync+))
    (emit (a64-strw 0 21 +rec-sec-sync-res+))

    ;; 6. Capture Server's CMIF/"SFCO" reply (sha0, smc_cnt) & SharedMemory slot
    (emit (a64-ldrw 9 22 +tls-magic+))
    (emit (a64-strw 9 21 +rec-sec-sfco-magic+))
    (emit (a64-ldrw 2 22 +tls-cmd-res+))                ; W2 = sha0
    (emit (a64-strw 2 21 +rec-sec-sfco-sha0+))
    (emit (a64-ldrw 9 22 +tls-arg-val+))
    (emit (a64-strw 9 21 +rec-sec-sfco-smc+))
    (emit (a64-add-x-lsl 12 24 19 6))                   ; &slot[core_id]
    (emit (a64-ldrw 9 12 +slot-seed-off+)) (emit (a64-strw 9 21 +rec-sec-slot-seed+))
    (emit (a64-ldrw 9 12 +slot-sku-off+))  (emit (a64-strw 9 21 +rec-sec-slot-sku+))
    (emit (a64-ldrw 9 12 +slot-odm4-off+)) (emit (a64-strw 9 21 +rec-sec-slot-odm4+))
    (emit (a64-ldrw 9 12 +slot-ctrl-off+)) (emit (a64-strw 9 21 +rec-sec-slot-ctrl+))
    (emit (a64-ldrw 9 12 +slot-smc-off+))  (emit (a64-strw 9 21 +rec-sec-slot-smc+))
    (emit (a64-ldrw 9 12 +slot-sha-off+))  (emit (a64-strw 9 21 +rec-sec-slot-sha0+))

    ;; 7. Execute attested AArch64 JIT stub via ASID=2 RX alias #x8003C000
    ;;    W0 = core_id, W1 = #x0309, W2 = sha0 -> W0 = (core_id + #x0309 + sha0) mod 2^32
    (emit (a64-add-x-imm 0 19 0))
    (emit-imm32 1 +jit-tag+)
    (emit-imm32 10 +cmem-rx-va+)
    (emit (a64-blr 10))
    (emit (a64-strw 0 21 +rec-sec-jit-ret+))

    ;; 8. CloseHandle(session_handle)
    (emit (a64-add-x-imm 0 23 0))
    (emit (a64-svc +svc-close-hdl+))
    (emit (a64-strw 0 21 +rec-sec-close-res+))

    ;; 9. Synchronize all 3 clients before unmapping shared ASID=2 VA #x8003D000
    (emit-imm32 11 (+ +shared+ +mb-cli-done-ipc+))
    (emit-atomic-inc 11 12 13)
    (emit (a64-dsb-ish))
    (let ((spin-cli *s309-emit-pc*))
      (emit (a64-ldrw 9 20 +mb-cli-done-ipc+))
      (emit (a64-cmp-w-imm 9 3))
      (emit (a64-b-ne (ash (- spin-cli *s309-emit-pc*) -2))))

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
    (let ((b-tbad *s309-emit-pc*)) (emit 0)
      (emit-imm32 11 1)
      (emit (a64-strw 11 21 +rec-sec-tick-ok+))
      (patch32 b-tbad (a64-b-cc (ash (- *s309-emit-pc* b-tbad) -2))))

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

  ;; Enable Stage-1 MMU in Parent address space (ASID = 1)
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

  ;; Core 0 initializes named port "ldr:" and handle allocator
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *s309-emit-pc*)) (emit 0)
    (emit-imm32 9 +kdata+)
    (emit-imm32 10 +port-ldr+)
    (emit (a64-strw 10 9 +k-port-name+))
    (emit-imm32 10 1)
    (emit (a64-strw 10 9 +k-port-valid+))
    (emit-imm32 10 +sess-hdl-base+)
    (emit (a64-strw 10 9 +k-next-handle+))
    (emit (a64-dsb-ish))
    (patch32 b-sec (a64-b-ne (ash (- *s309-emit-pc* b-sec) -2))))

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

  ;; VBAR_EL1 vectors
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
  (emit (a64-ldrw 27 26 #x00C))
  (emit-imm32 28 #x3FF)
  (emit (a64-and-x 28 27 28))

  ;; SGI #3 (IPC wakeup to Core 0)
  (emit (a64-cmp-w-imm 28 +sgi-ipc+))
  (let ((b-not3 *s309-emit-pc*)) (emit 0)
    (emit (a64-strw 27 25 +mb-sgi3-last-iar+))
    (emit (a64-strw 27 26 #x010))
    (emit (a64-add-x-imm 26 25 +mb-sgi3-cnt+))
    (emit-atomic-inc 26 27 28)
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b-not3 (a64-b-ne (ash (- *s309-emit-pc* b-not3) -2))))

  ;; SGI #7 (StartProcess wakeup to Cores 1..3)
  (emit (a64-cmp-w-imm 28 +sgi-start+))
  (let ((b-spur *s309-emit-pc*)) (emit 0)
    (emit (a64-strw 27 25 +mb-sgi7-last-iar+))
    (emit (a64-strw 27 26 #x010))
    (emit (a64-add-x-imm 26 25 +mb-sgi7-cnt+))
    (emit-atomic-inc 26 27 28)
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b-spur (a64-b-ne (ash (- *s309-emit-pc* b-spur) -2))))
  (emit (a64-eret))

  ;; EL1 Synchronous Exception from EL0t (SVCs)
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 14))                         ; ESR_EL1
  (emit (a64-lsr-x-imm 15 14 26))
  (emit (a64-cmp-w-imm 15 #x15))                        ; SVC64?
  (let ((b-unexp *s309-emit-pc*)) (emit 0)
    (emit-imm32 15 #xFFFF)
    (emit (a64-and-x 15 14 15))                         ; W15 = SVC imm16

    ;; SVC #0x10: GetCurrentProcessorNumber() -> X0 = core_id
    (emit (a64-cmp-w-imm 15 +svc-procnum+))
    (let ((b-next *s309-emit-pc*)) (emit 0)
      (emit (a64-mrs 3 0 0 0 5 0))
      (emit (a64-and-w-3 0 0))
      (emit-imm32 13 (+ +shared+ +mb-procnum-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s309-emit-pc* b-next) -2))))

    ;; SVC #0x32: LdrAttest(X0=slot_va, X1=core_id) -> X0=res, X6=sha0, X7=smc_cnt
    ;; ASID=1 Core 0 only: copies 16B JIT stub from RW alias -> invokes EL3 SMC #0 fn=1 & fn=2
    (emit (a64-cmp-w-imm 15 +svc-ldr-attest+))
    (let ((b-next *s309-emit-pc*)) (emit 0)
      (emit (a64-mrs 3 0 0 0 5 14))
      (emit (a64-and-w-3 14 14))
      (emit (a64-cbnz-w 14 0))
      (let ((b-not-c0 (- *s309-emit-pc* 4)))
        ;; Save args in callee-saved? No, use +kdata+ scratch and reload after SMC #0
        ;; Note: X19..X24 are callee-saved, X0..X7 pass SMC args/results, never trust X9..X18 across SMC.
        (emit-imm32 9 (+ +kdata+ +k-ldr-lock+))
        (emit-spin-lock 9 10 11)
        ;; Copy 16B AArch64 JIT stub from ASID=1 RW alias #x8003B000 -> +kdata+ + +k-se-in-buf+
        (emit-imm32 10 +cmem-rw-va+)
        (emit-imm32 11 (+ +kdata+ +k-se-in-buf+))
        (emit-copy-words 11 10 4 12)
        ;; Save core_id (W1) into X2? Better: stash core_id & slot_va in X6/X7? SMC #0 uses X0..X5 only!
        (emit (a64-add-x-imm 6 0 0))                    ; X6 = slot_va (preserved across SMC #0)
        (emit (a64-add-x-imm 7 1 0))                    ; X7 = core_id (preserved across SMC #0)
        ;; (1) EL3 SMC #0 fn=1 (smcGetConfig): live PMC_SCRATCH0 + FUSE SKU/ODM4/CTRL
        (emit-imm32 0 +smc-get-config+)
        (emit (a64-smc 0))
        ;; Store smcGetConfig results directly into SharedMemory slot_va (X6)
        (emit (a64-strw 1 6 +slot-seed-off+))           ; boot_seed
        (emit (a64-strw 2 6 +slot-sku-off+))            ; fuse_sku
        (emit (a64-strw 3 6 +slot-odm4-off+))           ; fuse_odm4
        (emit (a64-strw 4 6 +slot-ctrl-off+))           ; fuse_ctrl
        ;; (2) EL3 SMC #0 fn=2 (smcHashCheck): live SE SHA-256 over 16B JIT stub
        (emit-imm32 0 +smc-hash-check+)
        (emit (a64-add-x-imm 1 7 0))                    ; W1 = core_id
        (emit-imm32 2 (+ +kdata+ +k-se-in-buf+))        ; W2 = payload_pa
        (emit (a64-smc 0))
        ;; Store smc_cnt (W2) into SharedMemory slot_va (X6)
        (emit (a64-strw 2 6 +slot-smc-off+))
        ;; Return values: W0 = +res-ok+, W6 = sha0 (W1), W7 = smc_cnt (W2)
        (emit (a64-add-x-imm 6 1 0))
        (emit (a64-add-x-imm 7 2 0))
        (emit-imm32 13 (+ +shared+ +mb-ldr-ops-cnt+))
        (emit-atomic-inc 13 14 15)
        (emit (a64-dsb-ish))
        (emit-imm32 9 (+ +kdata+ +k-ldr-lock+))
        (emit-spin-unlock 9 10 11)
        (emit-imm32 0 +res-ok+)
        (emit (a64-eret))
        (patch32 b-not-c0 (a64-cbnz-w 14 (ash (- *s309-emit-pc* b-not-c0) -2)))
        (emit-imm32 0 +res-inv-state+)
        (emit-imm32 6 0)
        (emit-imm32 7 0)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s309-emit-pc* b-next) -2))))

    ;; SVC #0x4C: ControlCodeMemory(handle=W0, op=W1, addr=W2, size=W3, perm=W4) -> X0=res
    ;;   op=0 (MapOwner):   ASID=1 +pt-l3d0-parent+ L3[#x3B] = RW, nG=1, UXN=1
    ;;   op=1 (MapSlave):   ASID=2 +pt-l3d0-child+  L3[#x3C] = RO, nG=1, UXN=0 + IC IALLU + TLBI
    ;;   op=2 (UnmapOwner): ASID=1 +pt-l3d0-parent+ L3[#x3B] = 0
    ;;   op=3 (UnmapSlave): ASID=2 +pt-l3d0-child+  L3[#x3C] = 0
    (emit (a64-cmp-w-imm 15 +svc-ctrl-cmem+))
    (let ((b-next *s309-emit-pc*)) (emit 0)
      (emit-imm32 12 +cmem-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad-hdl *s309-emit-pc*)) (emit 0)
        (emit-imm32 12 +page-size+)
        (emit (a64-cmp-w 3 12))
        (let ((b-bad-sz *s309-emit-pc*)) (emit 0)

          ;; op == 0: MapOwner RW (nG=1, AP=01, UXN=1) in Parent L3[#x3B]
          (emit (a64-cmp-w-imm 1 +cmem-op-map-owner+))
          (let ((b-not0 *s309-emit-pc*)) (emit 0)
            (emit-imm32 10 (+ +pt-l3d0-parent+ (* +cmem-rw-l3+ 8)))
            (emit-imm32 11 (logior +cmem-pa+ +pte-el0-ng-rw+))
            (emit-imm32 12 +pte-uxn-hi+)
            (emit (a64-strw 11 10 0))
            (emit (a64-strw 12 10 4))
            (emit-imm32 13 +shared+)
            (emit (a64-strw 11 13 +mb-cmem-rw-pte-lo+))
            (emit (a64-strw 12 13 +mb-cmem-rw-pte-hi+))
            (emit (a64-dsb-ish))
            (emit-imm32 11 (ash +cmem-rw-va+ -12))
            (emit (a64-tlbi-vae1is 11))
            (emit (a64-dsb-ish))
            (emit (a64-isb))
            (emit-imm32 13 (+ +shared+ +mb-cmem-ctrl-cnt+))
            (emit-atomic-inc 13 14 15)
            (emit-imm32 0 +res-ok+)
            (emit (a64-eret))
            (patch32 b-not0 (a64-b-ne (ash (- *s309-emit-pc* b-not0) -2))))

          ;; op == 1: MapSlave RX (nG=1, AP=11, UXN=0) in Child L3[#x3C]
          (emit (a64-cmp-w-imm 1 +cmem-op-map-slave+))
          (let ((b-not1 *s309-emit-pc*)) (emit 0)
            (emit-imm32 10 (+ +pt-l3d0-child+ (* +cmem-rx-l3+ 8)))
            (emit-imm32 11 (logior +cmem-pa+ +pte-el0-ng-ro+))
            (emit-imm32 12 0)                           ; UXN=0 (executable)
            (emit (a64-strw 11 10 0))
            (emit (a64-strw 12 10 4))
            (emit-imm32 13 +shared+)
            (emit (a64-strw 11 13 +mb-cmem-rx-pte-lo+))
            (emit (a64-strw 12 13 +mb-cmem-rx-pte-hi+))
            (emit (a64-dsb-ish))
            (emit (a64-ic-iallu))
            (emit (a64-tlbi-vmalle1))
            (emit (a64-dsb-ish))
            (emit (a64-isb))
            (emit-imm32 13 (+ +shared+ +mb-cmem-ctrl-cnt+))
            (emit-atomic-inc 13 14 15)
            (emit-imm32 0 +res-ok+)
            (emit (a64-eret))
            (patch32 b-not1 (a64-b-ne (ash (- *s309-emit-pc* b-not1) -2))))

          ;; op == 2: UnmapOwner in Parent L3[#x3B]
          (emit (a64-cmp-w-imm 1 +cmem-op-unmap-owner+))
          (let ((b-not2 *s309-emit-pc*)) (emit 0)
            (emit-imm32 10 (+ +pt-l3d0-parent+ (* +cmem-rw-l3+ 8)))
            (emit-imm32 11 0)
            (emit (a64-strw 11 10 0))
            (emit (a64-strw 11 10 4))
            (emit (a64-dsb-ish))
            (emit-imm32 11 (ash +cmem-rw-va+ -12))
            (emit (a64-tlbi-vae1is 11))
            (emit (a64-dsb-ish))
            (emit (a64-isb))
            (emit-imm32 13 (+ +shared+ +mb-cmem-ctrl-cnt+))
            (emit-atomic-inc 13 14 15)
            (emit-imm32 0 +res-ok+)
            (emit (a64-eret))
            (patch32 b-not2 (a64-b-ne (ash (- *s309-emit-pc* b-not2) -2))))

          ;; op == 3: UnmapSlave in Child L3[#x3C]
          (emit (a64-cmp-w-imm 1 +cmem-op-unmap-slave+))
          (let ((b-bad-op *s309-emit-pc*)) (emit 0)
            (emit-imm32 10 (+ +pt-l3d0-child+ (* +cmem-rx-l3+ 8)))
            (emit-imm32 11 0)
            (emit (a64-strw 11 10 0))
            (emit (a64-strw 11 10 4))
            (emit (a64-dsb-ish))
            (emit (a64-tlbi-vmalle1))
            (emit (a64-dsb-ish))
            (emit (a64-isb))
            (emit-imm32 13 (+ +shared+ +mb-cmem-ctrl-cnt+))
            (emit-atomic-inc 13 14 15)
            (emit-imm32 0 +res-ok+)
            (emit (a64-eret))
            (patch32 b-bad-op (a64-b-ne (ash (- *s309-emit-pc* b-bad-op) -2)))
            (patch32 b-bad-sz (a64-b-ne (ash (- *s309-emit-pc* b-bad-sz) -2)))
            (emit-imm32 0 +res-inv-arg+)
            (emit (a64-eret))))
        (patch32 b-bad-hdl (a64-b-ne (ash (- *s309-emit-pc* b-bad-hdl) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s309-emit-pc* b-next) -2))))

    ;; SVC #0x79: CreateProcess(pid=W0, asid=W1) -> X0=res, X1=handle
    (emit (a64-cmp-w-imm 15 +svc-create-proc+))
    (let ((b-next *s309-emit-pc*)) (emit 0)
      (emit-imm32 10 +kdata+)
      (emit (a64-ldrw 12 10 +k-proc-open+))
      (emit (a64-cbnz-w 12 0))
      (let ((b-bad (- *s309-emit-pc* 4)))
        (emit-imm32 12 1)
        (emit (a64-strw 12 10 +k-proc-open+))
        (emit (a64-strw 0 10 +k-proc-pid+))
        (emit (a64-strw 1 10 +k-proc-asid+))
        (emit-imm32 12 +proc-state-created+)
        (emit (a64-strw 12 10 +k-proc-state+))
        (emit (a64-dsb-ish))
        (emit-imm32 13 (+ +shared+ +mb-create-proc-cnt+))
        (emit-atomic-inc 13 14 15)
        (emit-imm32 0 +res-ok+)
        (emit-imm32 1 +proc-handle+)
        (emit (a64-eret))
        (patch32 b-bad (a64-cbnz-w 12 (ash (- *s309-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-state+)
        (emit-imm32 1 0)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s309-emit-pc* b-next) -2))))

    ;; SVC #0x7A: StartProcess(hdl=W0, main_prio=W1, stack_size=W2) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-start-proc+))
    (let ((b-next *s309-emit-pc*)) (emit 0)
      (emit-imm32 12 +proc-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad-hdl *s309-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit (a64-ldrw 12 10 +k-proc-open+))
        (emit (a64-cbz-w 12 0))
        (let ((b-bad-st (- *s309-emit-pc* 4)))
          (emit (a64-strw 1 10 +k-proc-prio+))
          (emit (a64-strw 2 10 +k-proc-stack+))
          (emit-imm32 12 +proc-state-running+)
          (emit (a64-strw 12 10 +k-proc-state+))
          (emit (a64-dsb-ish))
          (emit-imm32 13 (+ +shared+ +mb-start-proc-cnt+))
          (emit-atomic-inc 13 14 15)
          ;; Wake Cores 1..3 via SGI #7
          (emit-imm32 13 +gicd+)
          (emit-imm32 14 +sgir-sec-7+)
          (emit (a64-strw 14 13 #xF00))
          (emit (a64-dsb-ish))
          (emit-imm32 0 +res-ok+)
          (emit (a64-eret))
          (patch32 b-bad-st (a64-cbz-w 12 (ash (- *s309-emit-pc* b-bad-st) -2)))
          (emit-imm32 0 +res-inv-state+)
          (emit (a64-eret)))
        (patch32 b-bad-hdl (a64-b-ne (ash (- *s309-emit-pc* b-bad-hdl) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s309-emit-pc* b-next) -2))))

    ;; SVC #0x13: MapSharedMemory(hdl=W0, va=X1, size=X2, perm=W3) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-map-shm+))
    (let ((b-next *s309-emit-pc*)) (emit 0)
      (emit-imm32 12 +shm-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad-hdl *s309-emit-pc*)) (emit 0)
        (emit-imm32 12 +shm-size+)
        (emit (a64-cmp-w 2 12))
        (let ((b-bad-sz *s309-emit-pc*)) (emit 0)
          (emit (a64-mrs 3 0 0 0 5 14))
          (emit (a64-and-w-3 14 14))
          (emit (a64-cbnz-w 14 0))
          (let ((b-cli (- *s309-emit-pc* 4)))
            ;; Core 0 (ASID=1): map +srv-shm-va+ (#x80038000) in +pt-l3d0-parent+
            (emit-imm32 12 +srv-shm-va+)
            (emit (a64-cmp-w 1 12))
            (let ((b-bad-va0 *s309-emit-pc*)) (emit 0)
              (emit-imm32 10 (+ +pt-l3d0-parent+ (* +srv-shm-l3+ 8)))
              (emit-imm32 11 (logior +shm-pa+ +pte-el0-ng-rw+))
              (emit-imm32 12 0)
              (emit (a64-strw 11 10 0))
              (emit (a64-strw 12 10 4))
              (emit-imm32 13 +shared+)
              (emit (a64-strw 11 13 +mb-srv-pte-lo+))
              (emit (a64-strw 12 13 +mb-srv-pte-hi+))
              (emit (a64-dsb-ish))
              (emit-imm64 11 (ash +parent-asid+ 48))
              (emit (a64-tlbi-aside1is 11))
              (emit (a64-dsb-ish))
              (emit (a64-isb))
              (emit-imm32 13 (+ +shared+ +mb-map-shm-cnt+))
              (emit-atomic-inc 13 14 15)
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-bad-va0 (a64-b-ne (ash (- *s309-emit-pc* b-bad-va0) -2)))
              (emit-imm32 0 +res-inv-arg+)
              (emit (a64-eret)))
            ;; Cores 1..3 (ASID=2): map +cli-shm-va+ (#x8003D000) in +pt-l3d0-child+
            (patch32 b-cli (a64-cbnz-w 14 (ash (- *s309-emit-pc* b-cli) -2)))
            (emit-imm32 12 +cli-shm-va+)
            (emit (a64-cmp-w 1 12))
            (let ((b-bad-va1 *s309-emit-pc*)) (emit 0)
              (emit-imm32 10 (+ +pt-l3d0-child+ (* +cli-shm-l3+ 8)))
              (emit-imm32 11 (logior +shm-pa+ +pte-el0-ng-rw+))
              (emit-imm32 12 0)
              (emit (a64-strw 11 10 0))
              (emit (a64-strw 12 10 4))
              (emit-imm32 13 +shared+)
              (emit (a64-strw 11 13 +mb-cli-pte-lo+))
              (emit (a64-strw 12 13 +mb-cli-pte-hi+))
              (emit (a64-dsb-ish))
              (emit-imm64 11 (ash +child-asid+ 48))
              (emit (a64-tlbi-aside1is 11))
              (emit (a64-dsb-ish))
              (emit (a64-isb))
              (emit-imm32 13 (+ +shared+ +mb-map-shm-cnt+))
              (emit-atomic-inc 13 14 15)
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-bad-va1 (a64-b-ne (ash (- *s309-emit-pc* b-bad-va1) -2)))))
          (patch32 b-bad-sz (a64-b-ne (ash (- *s309-emit-pc* b-bad-sz) -2)))
          (emit-imm32 0 +res-inv-arg+)
          (emit (a64-eret)))
        (patch32 b-bad-hdl (a64-b-ne (ash (- *s309-emit-pc* b-bad-hdl) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s309-emit-pc* b-next) -2))))

    ;; SVC #0x14: UnmapSharedMemory(hdl=W0, va=X1, size=X2) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-unmap-shm+))
    (let ((b-next *s309-emit-pc*)) (emit 0)
      (emit-imm32 12 +shm-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad-hdl *s309-emit-pc*)) (emit 0)
        (emit-imm32 12 +shm-size+)
        (emit (a64-cmp-w 2 12))
        (let ((b-bad-sz *s309-emit-pc*)) (emit 0)
          (emit (a64-mrs 3 0 0 0 5 14))
          (emit (a64-and-w-3 14 14))
          (emit (a64-cbnz-w 14 0))
          (let ((b-cli (- *s309-emit-pc* 4)))
            (emit-imm32 12 +srv-shm-va+)
            (emit (a64-cmp-w 1 12))
            (let ((b-bad-va0 *s309-emit-pc*)) (emit 0)
              (emit-imm32 10 (+ +pt-l3d0-parent+ (* +srv-shm-l3+ 8)))
              (emit-imm32 11 0)
              (emit (a64-strw 11 10 0))
              (emit (a64-strw 11 10 4))
              (emit (a64-dsb-ish))
              (emit-imm64 11 (ash +parent-asid+ 48))
              (emit (a64-tlbi-aside1is 11))
              (emit (a64-dsb-ish))
              (emit (a64-isb))
              (emit-imm32 13 (+ +shared+ +mb-unmap-shm-cnt+))
              (emit-atomic-inc 13 14 15)
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-bad-va0 (a64-b-ne (ash (- *s309-emit-pc* b-bad-va0) -2)))
              (emit-imm32 0 +res-inv-arg+)
              (emit (a64-eret)))
            (patch32 b-cli (a64-cbnz-w 14 (ash (- *s309-emit-pc* b-cli) -2)))
            (emit-imm32 12 +cli-shm-va+)
            (emit (a64-cmp-w 1 12))
            (let ((b-bad-va1 *s309-emit-pc*)) (emit 0)
              (emit-imm32 10 (+ +pt-l3d0-child+ (* +cli-shm-l3+ 8)))
              (emit-imm32 11 0)
              (emit (a64-strw 11 10 0))
              (emit (a64-strw 11 10 4))
              (emit (a64-dsb-ish))
              (emit-imm64 11 (ash +child-asid+ 48))
              (emit (a64-tlbi-aside1is 11))
              (emit (a64-dsb-ish))
              (emit (a64-isb))
              (emit-imm32 13 (+ +shared+ +mb-unmap-shm-cnt+))
              (emit-atomic-inc 13 14 15)
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-bad-va1 (a64-b-ne (ash (- *s309-emit-pc* b-bad-va1) -2)))))
          (patch32 b-bad-sz (a64-b-ne (ash (- *s309-emit-pc* b-bad-sz) -2)))
          (emit-imm32 0 +res-inv-arg+)
          (emit (a64-eret)))
        (patch32 b-bad-hdl (a64-b-ne (ash (- *s309-emit-pc* b-bad-hdl) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s309-emit-pc* b-next) -2))))

    ;; SVC #0x1F: ConnectToNamedPort(name_u32 = W0) -> X0=res, X1=session_handle
    (emit (a64-cmp-w-imm 15 +svc-connect-port+))
    (let ((b-next *s309-emit-pc*)) (emit 0)
      (emit-imm32 10 +kdata+)
      (emit (a64-ldrw 11 10 +k-port-valid+))
      (emit (a64-cbz-w 11 0))
      (let ((b-bad (- *s309-emit-pc* 4)))
        (emit (a64-ldrw 11 10 +k-port-name+))
        (emit (a64-cmp-w 0 11))
        (let ((b-bad2 *s309-emit-pc*)) (emit 0)
          (emit (a64-add-x-imm 12 10 +k-next-handle+))
          (emit-atomic-inc 12 1 13)                     ; W1 = unique session handle
          (emit (a64-mrs 3 0 0 0 5 14))
          (emit (a64-and-w-3 14 14))
          (emit (a64-add-x-imm 12 10 +k-sess-table+))
          (emit (a64-add-x-lsl 12 12 14 4))
          (emit (a64-strw 1 12 0))
          (emit-imm32 13 1)
          (emit (a64-strw 13 12 4))
          (emit (a64-strw 14 12 8))
          (emit (a64-dsb-ish))
          (emit-imm32 13 (+ +shared+ +mb-conn-cnt+))
          (emit-atomic-inc 13 14 15)
          (emit-imm32 0 +res-ok+)
          (emit (a64-eret))
          (patch32 b-bad2 (a64-b-ne (ash (- *s309-emit-pc* b-bad2) -2))))
        (patch32 b-bad (a64-cbz-w 11 (ash (- *s309-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-arg+)
        (emit-imm32 1 0)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s309-emit-pc* b-next) -2))))

    ;; SVC #0x21: SendSyncRequest(handle = W0) -> X0=res
    ;; Enqueues request, sends SGI #3 to Core 0, waits for reply, flushes I-cache/TLB for RX alias!
    (emit (a64-cmp-w-imm 15 +svc-send-sync+))
    (let ((b-next *s309-emit-pc*)) (emit 0)
      (emit (a64-mrs 3 0 0 0 5 14))
      (emit (a64-and-w-3 14 14))
      (emit-imm32 10 +kdata+)
      (emit (a64-add-x-imm 12 10 +k-sess-table+))
      (emit (a64-add-x-lsl 12 12 14 4))
      (emit (a64-ldrw 11 12 4))
      (emit (a64-cbz-w 11 0))
      (let ((b-bad (- *s309-emit-pc* 4)))
        (emit (a64-ldrw 11 12 0))
        (emit (a64-cmp-w 0 11))
        (let ((b-bad2 *s309-emit-pc*)) (emit 0)
          (emit-imm32 13 (+ +shared+ +mb-sync-cnt+))
          (emit-atomic-inc 13 11 15)
          ;; Acquire ring lock
          (emit-imm32 10 +shared+)
          (emit (a64-add-x-imm 11 10 +mb-ring-lock+))
          (emit-lock-acquire 11 12 13)
          ;; Enqueue (core_id, session_handle)
          (emit (a64-ldrw 12 10 +mb-ring-head+))
          (emit (a64-and-w-3 13 12))
          (emit (a64-add-x-lsl 15 10 13 2))
          (emit (a64-strw 14 15 +mb-ring-buf+))
          (emit (a64-strw 0 15 +mb-ring-hdl+))
          (emit (a64-add-w-imm 12 12 1))
          (emit (a64-strw 12 10 +mb-ring-head+))
          (emit (a64-dsb-ish))
          ;; Release ring lock
          (emit-imm32 12 0)
          (emit (a64-strw 12 11 0))
          (emit (a64-dsb-ish))
          ;; Send SGI #3 to Core 0
          (emit-imm32 11 +gicd+)
          (emit-imm32 12 +sgir-core0-3+)
          (emit (a64-strw 12 11 #xF00))
          (emit (a64-dsb-ish))
          ;; Wait for Core 0's reply
          (emit (a64-add-x-lsl 15 10 14 2))
          (let ((wait-rep *s309-emit-pc*))
            (emit (a64-ldrw 12 15 +mb-reply-ready+))
            (emit (a64-cbz-w 12 (ash (- wait-rep *s309-emit-pc*) -2))))
          (emit-imm32 12 0)
          (emit (a64-strw 12 15 +mb-reply-ready+))
          ;; Ensure client core sees newly-mapped ASID=2 RX CodeMemory alias (#x8003C000)
          (emit (a64-dsb-ish))
          (emit (a64-ic-iallu))
          (emit (a64-tlbi-vmalle1))
          (emit (a64-dsb-ish))
          (emit (a64-isb))
          (emit-imm32 0 +res-ok+)
          (emit (a64-eret))
          (patch32 b-bad2 (a64-b-ne (ash (- *s309-emit-pc* b-bad2) -2))))
        (patch32 b-bad (a64-cbz-w 11 (ash (- *s309-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s309-emit-pc* b-next) -2))))

    ;; SVC #0x43: ReplyAndReceive(reply_target_handle = W0, no_wait = W1) -> X0=res, X1=client_hdl
    (emit (a64-cmp-w-imm 15 +svc-reply-and-rcv+))
    (let ((b-next *s309-emit-pc*)) (emit 0)
      (emit-imm32 13 (+ +shared+ +mb-rr-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit-imm32 10 +shared+)
      ;; If reply_target_handle != 0, copy Core 0's TLS -> matching client's TLS & wake client
      (emit (a64-cbz-w 0 0))
      (let ((b-no-rep (- *s309-emit-pc* 4)))
        (emit-imm32 12 (+ +kdata+ +k-sess-table+))
        (dotimes (slot 4)
          (when (> slot 0)
            (let ((off (* slot 16)))
              (emit (a64-ldrw 11 12 (+ off 4)))
              (emit (a64-cbz-w 11 0))
              (let ((b-skip1 (- *s309-emit-pc* 4)))
                (emit (a64-ldrw 11 12 off))
                (emit (a64-cmp-w 0 11))
                (let ((b-skip2 *s309-emit-pc*)) (emit 0)
                  (emit-imm32 13 +tls-base+)
                  (emit-imm32 14 (+ +tls-base+ (* slot #x200)))
                  (emit-copy-words 14 13 3 15)
                  (emit (a64-dsb-ish))
                  (emit-imm32 15 1)
                  (emit (a64-strw 15 10 (+ +mb-reply-ready+ (* slot 4))))
                  (emit-imm32 14 (+ +shared+ +mb-ipc-processed+))
                  (emit-atomic-inc 14 15 11)
                  (emit (a64-dsb-ish))
                  (patch32 b-skip2 (a64-b-ne (ash (- *s309-emit-pc* b-skip2) -2))))
                (patch32 b-skip1 (a64-cbz-w 11 (ash (- *s309-emit-pc* b-skip1) -2)))))))
        (patch32 b-no-rep (a64-cbz-w 0 (ash (- *s309-emit-pc* b-no-rep) -2))))
      ;; If no_wait != 0, return immediately
      (emit (a64-cbz-w 1 0))
      (let ((b-wait (- *s309-emit-pc* 4)))
        (emit-imm32 0 +res-ok+)
        (emit-imm32 1 0)
        (emit (a64-eret))
        (patch32 b-wait (a64-cbz-w 1 (ash (- *s309-emit-pc* b-wait) -2))))
      ;; Receive: save/restore ELR_EL1 & SPSR_EL1 around DAIFClr #2 / WFI
      (emit (a64-mrs 3 0 4 0 1 17))
      (emit (a64-mrs 3 0 4 0 0 18))
      (emit (a64-daifclr-irq))
      (let ((rcv-loop *s309-emit-pc*))
        (emit (a64-ldrw 11 10 +mb-ring-tail+))
        (emit (a64-ldrw 12 10 +mb-ring-head+))
        (emit (a64-cmp-w 11 12))
        (let ((b-got *s309-emit-pc*)) (emit 0)
          (emit (a64-wfi))
          (emit (a64-b (ash (- rcv-loop *s309-emit-pc*) -2)))
          (patch32 b-got (a64-b-ne (ash (- *s309-emit-pc* b-got) -2)))))
      (emit (a64-daifset-irq))
      (emit (a64-msr 3 0 4 0 1 17))
      (emit (a64-msr 3 0 4 0 0 18))
      ;; Dequeue (client_core, client_hdl), copy client TLS -> Core 0 TLS
      (emit (a64-ldrw 11 10 +mb-ring-tail+))
      (emit (a64-and-w-3 12 11))
      (emit (a64-add-x-lsl 13 10 12 2))
      (emit (a64-ldrw 14 13 +mb-ring-buf+))
      (emit (a64-ldrw 1 13 +mb-ring-hdl+))
      (emit (a64-add-w-imm 11 11 1))
      (emit (a64-strw 11 10 +mb-ring-tail+))
      (emit-imm32 13 +tls-base+)
      (emit (a64-add-x-lsl 12 13 14 9))
      (emit-copy-words 13 12 3 15)
      (emit (a64-dsb-ish))
      (emit-imm32 0 +res-ok+)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s309-emit-pc* b-next) -2))))

    ;; SVC #0x16: CloseHandle(hdl=W0) -> handles proc_handle AND session handles
    (emit (a64-cmp-w-imm 15 +svc-close-hdl+))
    (let ((b-next *s309-emit-pc*)) (emit 0)
      (emit-imm32 12 +proc-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-not-proc *s309-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit-imm32 11 0)
        (emit (a64-strw 11 10 +k-proc-open+))
        (emit-imm32 13 (+ +shared+ +mb-close-proc-cnt+))
        (emit-atomic-inc 13 14 15)
        (emit-imm32 0 +res-ok+)
        (emit (a64-eret))
        (patch32 b-not-proc (a64-b-ne (ash (- *s309-emit-pc* b-not-proc) -2))))
      (emit (a64-mrs 3 0 0 0 5 14))
      (emit (a64-and-w-3 14 14))
      (emit-imm32 10 +kdata+)
      (emit (a64-add-x-imm 12 10 +k-sess-table+))
      (emit (a64-add-x-lsl 12 12 14 4))
      (emit (a64-ldrw 11 12 4))
      (emit (a64-cbz-w 11 0))
      (let ((b-bad (- *s309-emit-pc* 4)))
        (emit (a64-ldrw 11 12 0))
        (emit (a64-cmp-w 0 11))
        (let ((b-bad2 *s309-emit-pc*)) (emit 0)
          (emit-imm32 11 0)
          (emit (a64-strw 11 12 0))
          (emit (a64-strw 11 12 4))
          (emit-imm32 13 (+ +shared+ +mb-close-sess-cnt+))
          (emit-atomic-inc 13 14 15)
          (emit-imm32 0 +res-ok+)
          (emit (a64-eret))
          (patch32 b-bad2 (a64-b-ne (ash (- *s309-emit-pc* b-bad2) -2))))
        (patch32 b-bad (a64-cbz-w 11 (ash (- *s309-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s309-emit-pc* b-next) -2))))

    ;; SVC #0x18: WaitSynchronization(mode=0: StartProcess via SGI #7 -> switch TTBR0_EL1 to ASID=2)
    (emit (a64-cmp-w-imm 15 +svc-wait-sync+))
    (let ((b-next *s309-emit-pc*)) (emit 0)
      (emit-imm32 10 +kdata+)
      ;; Save/restore ELR_EL1 & SPSR_EL1 around DAIFClr #2 / WFI
      (emit (a64-mrs 3 0 4 0 1 17))
      (emit (a64-mrs 3 0 4 0 0 18))
      (emit (a64-daifclr-irq))
      (let ((wait-start *s309-emit-pc*))
        (emit (a64-ldrw 11 10 +k-proc-state+))
        (emit (a64-cmp-w-imm 11 +proc-state-running+))
        (let ((b-started *s309-emit-pc*)) (emit 0)
          (emit (a64-wfi))
          (emit (a64-b (ash (- wait-start *s309-emit-pc*) -2)))
          (patch32 b-started (a64-b-eq (ash (- *s309-emit-pc* b-started) -2)))))
      (emit (a64-daifset-irq))
      (emit (a64-msr 3 0 4 0 1 17))
      (emit (a64-msr 3 0 4 0 0 18))
      ;; Switch Cores 1..3 TTBR0_EL1 to Child process address space (ASID = 2)
      (emit-imm64 11 (logior (ash +child-asid+ 48) +pt-l1-child+))
      (emit (a64-msr 3 0 2 0 0 11))
      (emit (a64-dsb-ish))
      (emit-imm64 11 (ash +child-asid+ 48))
      (emit (a64-tlbi-aside1is 11))
      (emit (a64-tlbi-vmalle1))
      (emit (a64-dsb-ish))
      (emit (a64-isb))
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
      (patch32 b-next (a64-b-ne (ash (- *s309-emit-pc* b-next) -2))))

    ;; SVC #0x07: ExitProcess
    (emit (a64-cmp-w-imm 15 +svc-exit+))
    (let ((b-unexp2 *s309-emit-pc*)) (emit 0)
      (emit-imm32 13 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit (a64-cmp-w-imm 14 4))
      (let ((b-not4 *s309-emit-pc*)) (emit 0)
        ;; Switch TTBR0_EL1 to ASID=1 (+pt-l1-parent+) so PMC (#x7000E400) is always mapped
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
        (emit (a64-strw 14 13 #x060))                   ; PMC_SCRATCH4 = #xD3090000
        (emit-imm32 13 +shared+)
        (emit-imm32 14 1)
        (emit (a64-strw 14 13 +mb-done-flag+))
        (patch32 b-not4 (a64-b-ne (ash (- *s309-emit-pc* b-not4) -2))))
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
  (dotimes (i 1024) (w32 (+ +cmem-pa+ (* i 4)) 0))
  ;; Initialize SE linked-list input descriptor: {count-1=0, addr, size=16}
  (w32 (+ +kdata+ +k-se-ll-in+  0) 0)
  (w32 (+ +kdata+ +k-se-ll-in+  4) (+ +kdata+ +k-se-in-buf+))
  (w32 (+ +kdata+ +k-se-ll-in+  8) 16)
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
        (want-shm-pte (logior +shm-pa+ +pte-el0-ng-rw+))
        (want-rw-pte  (logior +cmem-pa+ +pte-el0-ng-rw+))
        (want-rx-pte  (logior +cmem-pa+ +pte-el0-ng-ro+))
        (want-rtc-pte (logior +rtc+ +pte-el1-dev+))
        (want-fuse-pte (logior +fuse-page+ +pte-el1-dev+))
        (want-se-pte  (logior +se+ +pte-el1-dev+)))
    (check "ASID=1 RTC/FUSE/SE mapped, ASID=2 unmapped, SharedMemory + CodeMemory dual-alias RW/RX clean"
           (list (r32 (+ +pt-l3-pmc-parent+ (* #x0E 8))) (r32 (+ +pt-l3-pmc-parent+ (* #x0E 8) 4))
                 (r32 (+ +pt-l3-pmc-child+  (* #x0E 8))) (r32 (+ +pt-l3-pmc-child+  (* #x0E 8) 4))
                 (r32 (+ +pt-l3-pmc-parent+ (* #x0F 8))) (r32 (+ +pt-l3-pmc-parent+ (* #x0F 8) 4))
                 (r32 (+ +pt-l3-pmc-child+  (* #x0F 8))) (r32 (+ +pt-l3-pmc-child+  (* #x0F 8) 4))
                 (r32 (+ +pt-l3-pmc-parent+ (* #x12 8))) (r32 (+ +pt-l3-pmc-parent+ (* #x12 8) 4))
                 (r32 (+ +pt-l3-pmc-child+  (* #x12 8))) (r32 (+ +pt-l3-pmc-child+  (* #x12 8) 4))
                 (r32 (+ r0 +rec-c0-create-res+))
                 (r32 (+ r0 +rec-c0-proc-hdl+))
                 (r32 (+ r0 +rec-c0-map-res+))
                 (r32 (+ r0 +rec-c0-own-mres+))
                 (r32 (+ r0 +rec-c0-start-res+))
                 (r32 (+ r0 +rec-c0-slv-mres+))
                 (r32 (+ r0 +rec-c0-slv-ures+))
                 (r32 (+ r0 +rec-c0-own-ures+))
                 (r32 (+ r0 +rec-c0-unmap-res+))
                 (r32 (+ r0 +rec-c0-close-res+))
                 (r32 (+ r1 +rec-sec-start-wres+)) (r32 (+ r2 +rec-sec-start-wres+)) (r32 (+ r3 +rec-sec-start-wres+))
                 (r32 (+ r1 +rec-sec-map-res+))    (r32 (+ r2 +rec-sec-map-res+))    (r32 (+ r3 +rec-sec-map-res+))
                 (r32 (+ r1 +rec-sec-seed-seen+))  (r32 (+ r2 +rec-sec-seed-seen+))  (r32 (+ r3 +rec-sec-seed-seen+))
                 (r32 (+ r1 +rec-sec-unmap-res+))  (r32 (+ r2 +rec-sec-unmap-res+))  (r32 (+ r3 +rec-sec-unmap-res+))
                 (r32 (+ +shared+ +mb-srv-pte-lo+)) (r32 (+ +shared+ +mb-srv-pte-hi+))
                 (r32 (+ +shared+ +mb-cli-pte-lo+)) (r32 (+ +shared+ +mb-cli-pte-hi+))
                 (r32 (+ +shared+ +mb-cmem-rw-pte-lo+)) (r32 (+ +shared+ +mb-cmem-rw-pte-hi+))
                 (r32 (+ +shared+ +mb-cmem-rx-pte-lo+)) (r32 (+ +shared+ +mb-cmem-rx-pte-hi+))
                 (r32 (+ +pt-l3d0-parent+ (* +srv-shm-l3+ 8))) (r32 (+ +pt-l3d0-parent+ (* +srv-shm-l3+ 8) 4))
                 (r32 (+ +pt-l3d0-child+  (* +cli-shm-l3+ 8))) (r32 (+ +pt-l3d0-child+  (* +cli-shm-l3+ 8) 4))
                 (r32 (+ +pt-l3d0-parent+ (* +cmem-rw-l3+ 8))) (r32 (+ +pt-l3d0-parent+ (* +cmem-rw-l3+ 8) 4))
                 (r32 (+ +pt-l3d0-child+  (* +cmem-rx-l3+ 8))) (r32 (+ +pt-l3d0-child+  (* +cmem-rx-l3+ 8) 4))
                 (r32 +shm-pa+)
                 (r32 (+ +shared+ +mb-map-shm-cnt+))
                 (r32 (+ +shared+ +mb-unmap-shm-cnt+))
                 (r32 (+ +shared+ +mb-cmem-ctrl-cnt+)))
           (list (logand want-rtc-pte #xFFFFFFFF) 0
                 0 0
                 (logand want-fuse-pte #xFFFFFFFF) 0
                 0 0
                 (logand want-se-pte #xFFFFFFFF) 0
                 0 0
                 +res-ok+ +proc-handle+ +res-ok+ +res-ok+ +res-ok+ +res-ok+ +res-ok+ +res-ok+ +res-ok+ +res-ok+
                 +res-ok+ +res-ok+ +res-ok+
                 +res-ok+ +res-ok+ +res-ok+
                 +shm-seed-val+ +shm-seed-val+ +shm-seed-val+
                 +res-ok+ +res-ok+ +res-ok+
                 (logand want-shm-pte #xFFFFFFFF) 0
                 (logand want-shm-pte #xFFFFFFFF) 0
                 (logand want-rw-pte #xFFFFFFFF) +pte-uxn-hi+
                 (logand want-rx-pte #xFFFFFFFF) 0
                 0 0
                 0 0
                 0 0
                 0 0
                 +shm-seed-val+
                 4 4 4))

    (let ((ldr-ok t))
      (dolist (c '(1 2 3))
        (let* ((slot (+ +shm-pa+ (* c #x40)))
               (rc (+ +res-base+ (* c #x100)))
               (got-sha (read-words (+ slot +slot-sha-off+) 8))
               (want-jit (logand (+ c +jit-tag+ +jit-sha0+) #xFFFFFFFF))
               (smc-slot (r32 (+ slot +slot-smc-off+))))
          (when (or (not (equal got-sha *s309-jit-sha*))
                    (/= (r32 (+ slot +slot-seed-off+)) +boot-seed+)
                    (/= (r32 (+ slot +slot-sku-off+)) +fuse-sku-want+)
                    (/= (r32 (+ slot +slot-odm4-off+)) +fuse-odm4-want+)
                    (/= (r32 (+ slot +slot-ctrl-off+)) +fuse-ctrl-ok+)
                    (not (member smc-slot '(2 4 6)))
                    (/= (r32 (+ +shared+ +mb-srv-sha0+ (* c 4))) +jit-sha0+)
                    (/= (r32 (+ +shared+ +mb-srv-smc+ (* c 4))) smc-slot)
                    (/= (r32 (+ rc +rec-sec-sfco-magic+)) +sfco-magic+)
                    (/= (r32 (+ rc +rec-sec-sfco-sha0+)) +jit-sha0+)
                    (/= (r32 (+ rc +rec-sec-sfco-smc+)) smc-slot)
                    (/= (r32 (+ rc +rec-sec-slot-seed+)) +boot-seed+)
                    (/= (r32 (+ rc +rec-sec-slot-sku+)) +fuse-sku-want+)
                    (/= (r32 (+ rc +rec-sec-slot-odm4+)) +fuse-odm4-want+)
                    (/= (r32 (+ rc +rec-sec-slot-ctrl+)) +fuse-ctrl-ok+)
                    (/= (r32 (+ rc +rec-sec-slot-smc+)) smc-slot)
                    (/= (r32 (+ rc +rec-sec-slot-sha0+)) +jit-sha0+)
                    (/= (r32 (+ rc +rec-sec-jit-ret+)) want-jit))
            (setq ldr-ok nil))))
      (check "Cross-ASID ldr: IPC + EL3 SMC #0 (FUSE + live SE SHA-256) + ASID=2 RX JIT execution verified"
             (list ldr-ok
                   (ash (r32 (+ +shared+ +mb-esr-el3+)) -26)
                   (r32 (+ +shared+ +mb-smc-el+))
                   (r32 (+ +shared+ +mb-smc-cnt+))
                   (r32 (+ +shared+ +mb-smc-cfg-cnt+))
                   (r32 (+ +shared+ +mb-smc-hash-cnt+))
                   (r32 (+ +shared+ +mb-se-status+))
                   (r32 (+ +shared+ +mb-se-err+))
                   (r32 (+ r0 +rec-c0-served+))
                   (r32 (+ r0 +rec-c0-bad-sfci+))
                   (r32 (+ r0 +rec-c0-op-res+))
                   (r32 (+ r0 +rec-c0-final-rr-res+))
                   (r32 (+ +shared+ +mb-ipc-processed+))
                   (r32 (+ +shared+ +mb-ldr-ops-cnt+))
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
                   #x17 12 6 3 3 +se-int-w1c+ 0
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

  (when (zerop *s309-fails*)
    (format t "nx_coldboot_smp4_horizon_cross_asid_ldr_smc_jit_ipc_slice309: all passed~%")))

(run-test)
