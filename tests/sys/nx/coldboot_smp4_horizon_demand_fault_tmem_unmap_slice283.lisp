;;;; coldboot_smp4_horizon_demand_fault_tmem_unmap_slice283.lisp - Slice 283:
;;;;   Live 4-Core SMP Switch/NX LLE Horizon OS Demand-Zero L3 Translation Fault
;;;;   (EC=#x24, DFSC=#x07, ESR_EL1=#x92000047) + SVC #0x26 MapTransferMemory
;;;;   + SVC #0x27 UnmapTransferMemory + TLBI VAE1IS
;;;;   1) BPMP (ARM7TDMI) writes boot seed (#xB2830004) to PMC_SCRATCH0, wakes Core 0, halts.
;;;;   2) Each of the 4 CCPLEX cores boots EL3 -> EL2h -> EL1h with its OWN L1/L2/L3 page tables
;;;;      and distinct TTBR0_EL1 tagged with ASID = core_id + 1 (1..4 in TTBR0_EL1[63:48]).
;;;;      Both +user-heap-va+ (#x80043000, L3[#x43]) and +user-tmem-va+ (#x80044000, L3[#x44])
;;;;      start UNMAPPED (0).
;;;;   3) Step A (Live Demand-Zero L3 Translation Fault): Each core enters EL0t and executes
;;;;      STR W3, [X2] (#x48454100 | core_id -> #x80043000). The store traps to VBAR_EL1 + #x400
;;;;      with EC=#x24, DFSC=#x07 (ESR_EL1=#x92000047), FAR_EL1=#x80043000. The EL1 handler
;;;;      maps that core's zeroed physical heap page (+heap-pa-base+ + core_id * #x1000) with
;;;;      #xF43 (nG=1, SH=3, AF=1, AP=01, UXN=0), runs DSB ISH + TLBI VAE1IS + DSB ISH + ISB,
;;;;      and ERETs directly to the SAME ELR_EL1 so the STR re-executes cleanly with zero second
;;;;      fault. EL0t reads back #x48454100 | core_id.
;;;;   4) Step B (SVC #0x26 MapTransferMemory / SVC #0x27 UnmapTransferMemory):
;;;;      Core 0 maps +user-tmem-va+ (#x80044000) to +tmem-pa+ via SVC #0x26, writes
;;;;      #x544D454D ("TMEM"), reads it back, unmaps via SVC #0x27 (L3[#x44]=0 + TLBI VAE1IS),
;;;;      and signals +mb-tmem-ready+=1. Cores 1..3 then map +user-tmem-va+ via SVC #0x26,
;;;;      read #x544D454D cleanly, and unmap via SVC #0x27.
;;;;   5) Step C (Clean Exit): All 4 cores write per-core verification records to
;;;;      +res-base+ + core_id * #x100, exit via SVC #0x07 (PMC_SCRATCH3=4,
;;;;      PMC_SCRATCH4=#xD2830000, zero unexpected faults, *soc-unmapped*=0).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-smp4-horizon-demand-fault-tmem-unmap-slice283
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-horizon-demand-fault-tmem-unmap-slice283)

(defvar *s283-fails* 0)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn
        (incf *s283-fails*)
        (format t "FAIL ~A: got ~S want ~S~%" label got want))))

;; Hardware / SoC physical addresses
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

;; TZRAM layout (EL3)
(defconstant +tzram+         #x7C010000)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +el3-unexp+     #x7C011C00)
(defconstant +sp3-base+      #x7C013000)

;; DRAM layout (NS EL2 / EL1 / EL0)
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-sync-el0t+ #x80014800)
(defconstant +el1-unexp+     #x80014F00)
(defconstant +sp1-base+      #x80016800)
(defconstant +shared+        #x80020000) ; L3[#x20] AP=01 (EL1/EL0 RW)
(defconstant +res-base+      #x80020400) ; +shared+ + #x400, 4 cores x #x100
(defconstant +tls-base+      #x80021000) ; L3[#x21] AP=01 (EL1/EL0 RW), 4 cores x #x200

;; Shared Stage-1 4 KiB page tables
(defconstant +pt-l2-dev+     #x80025000)
(defconstant +pt-l3-pmc+     #x80026000)
(defconstant +pt-l3-d1+      #x80029000)
(defconstant +pt-l3-gic+     #x8002A000)

;; Per-process Stage-1 4 KiB page tables (4 cores, stride #x1000 each)
(defconstant +pt-l1-base+    #x80030000) ; #x80030000..#x80033000
(defconstant +pt-l2d-base+   #x80034000) ; #x80034000..#x80037000
(defconstant +pt-l3d0-base+  #x80038000) ; #x80038000..#x8003B000

;; User virtual addresses (both start UNMAPPED)
(defconstant +user-heap-va+  #x80043000) ; L3[#x43] -> demand-zero mapped on EC=#x24 DFSC=#x07
(defconstant +heap-l3-idx+   #x43)
(defconstant +user-tmem-va+  #x80044000) ; L3[#x44] -> SVC #0x26 / SVC #0x27
(defconstant +tmem-l3-idx+   #x44)

;; Physical backing pages
(defconstant +heap-pa-base+  #x80060000) ; #x80060000..#x80063000 (4 zeroed per-core heap pages)
(defconstant +tmem-pa+       #x80064000) ; shared TransferMemory backing page

;; PTE attributes (verified against src/isa/arm/a64/mmu.lisp)
(defconstant +pte-table+     #x003)
(defconstant +pte-el1-rw+    #x703)      ; Normal WB, AP[2:1]=00 (EL1 RW)
(defconstant +pte-el0-rw+    #x743)      ; Normal WB, AP[2:1]=01 (EL1/EL0 RW)
(defconstant +pte-el0-ng-rw+ #xF43)      ; nG=1, SH=3, AF=1, AP=01, UXN=0
(defconstant +pte-el1-dev+   #x707)      ; Device-nGnRnE, AP[2:1]=00

;; EL2 / EL0 layout
(defconstant +vbar-el2+      #x80050000)
(defconstant +el2-unexp+     #x80050A00)
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800)
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211800)

;; Control register & protocol constants
(defconstant +scr-el3-ns+    #x505)              ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +tcr-val+       #x0000001080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, AS=1 (16-bit ASID)
(defconstant +mair-val+      #x00000000000000FF) ; AttrIndx0=Normal WB, AttrIndx1=Device-nGnRnE
(defconstant +sctlr-on+      #x00001005)         ; I(12) | C(2) | M(0)
(defconstant +cpacr-fpen+    #x00300000)         ; FPEN=11
(defconstant +rel-sec-mask+  #x200E000E)         ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)

(defconstant +boot-seed+     #xB2830004)
(defconstant +done-mark+     #xD2830000)
(defconstant +heap-val-base+ #x48454100)         ; #x48454100 | core_id
(defconstant +tmem-magic+    #x544D454D)         ; "TMEM"
(defconstant +done-magic+    #x534D5000)         ; "SMP\0"

;; Horizon SVCs & expected ESR values
(defconstant +svc-map-tmem+   #x26)
(defconstant +svc-unmap-tmem+ #x27)
(defconstant +svc-exit+       #x07)
(defconstant +esr-svc-exit+   #x56000007)
(defconstant +esr-dfault-l3+  #x92000047)        ; EC=#x24, IL=1, WnR=1, DFSC=#x07

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+        #x000) ; 4 words
(defconstant +mb-el2-cur+        #x010) ; 4 words
(defconstant +mb-el1-cur+        #x020) ; 4 words
(defconstant +mb-el0-spsr+       #x030) ; 4 words
(defconstant +mb-done-esr+       #x040) ; 4 words
(defconstant +mb-el1-tls+        #x050) ; 4 words
(defconstant +mb-svc-done-cnt+   #x060) ; scalar
(defconstant +mb-done-flag+      #x064) ; scalar
(defconstant +mb-unexp-cnt+      #x068) ; scalar
(defconstant +mb-unexp-esr+      #x06C) ; scalar
(defconstant +mb-unexp-el+       #x070) ; scalar
(defconstant +mb-svc26-cnt+      #x074) ; scalar count of SVC #0x26 calls (expected 4)
(defconstant +mb-svc27-cnt+      #x078) ; scalar count of SVC #0x27 calls (expected 4)
(defconstant +mb-dfault-total+   #x07C) ; scalar count of recovered demand faults (expected 4)
(defconstant +mb-el1-asid+       #x080) ; 4 words (ASID=1..4)
(defconstant +mb-heap-pte-lo+    #x090) ; 4 words (L3[#x43] low 32 bits after demand fault)
(defconstant +mb-heap-pte-hi+    #x0A0) ; 4 words (L3[#x43] high 32 bits after demand fault)
(defconstant +mb-dfault-cnt+     #x0B0) ; 4 words
(defconstant +mb-dfault-esr+     #x0C0) ; 4 words
(defconstant +mb-dfault-far+     #x0D0) ; 4 words
(defconstant +mb-dfault-elr+     #x0E0) ; 4 words
(defconstant +mb-tmem-map-pte+   #x0F0) ; 4 words (L3[#x44] low 32 bits after SVC #0x26)
(defconstant +mb-tmem-unmap-pte+ #x100) ; 4 words (L3[#x44] low 32 bits after SVC #0x27)
(defconstant +mb-tmem-ready+     #x110) ; scalar handshake (Core 0 -> Cores 1..3)

;; Per-core EL0t completion record offsets (+res-base+ + core_id * #x100)
(defconstant +rec-tls-ptr+    #x00)
(defconstant +rec-heap-val+   #x04)
(defconstant +rec-svc26-st+   #x08)
(defconstant +rec-tmem-val+   #x0C)
(defconstant +rec-svc27-st+   #x10)
(defconstant +rec-dfault-cnt+ #x14)
(defconstant +rec-dfault-esr+ #x18)
(defconstant +rec-dfault-far+ #x1C)
(defconstant +rec-magic+      #x20)
(defconstant +rec-core-id+    #x24)

;; Memory helpers
(defun r32 (pa)     (logand (soc-read32 pa) #xFFFFFFFF))
(defun w32 (pa val) (soc-write32 pa (logand val #xFFFFFFFF) +all+))
(defun w64 (pa val)
  (w32 pa (logand val #xFFFFFFFF))
  (w32 (+ pa 4) (logand (ash val -32) #xFFFFFFFF)))

;; ARM7TDMI helpers
(defconstant +arm-b-self+ #xEAFFFFFE)
(defun arm-ldr (rd rn off) (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off) (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))

;; AArch64 encoders
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-tlbi-vmalle1 ()        #xD508871F)
(defun a64-tlbi-vae1is (rt)       (logior #xD5088320 (logand rt 31)))
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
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

;; Emitter
(defvar *s283-emit-pc* 0)
(defun emit-at (addr) (setq *s283-emit-pc* addr))
(defun patch32 (addr insn) (w32 addr insn))
(defun emit (insn)
  (w32 *s283-emit-pc* insn)
  (incf *s283-emit-pc* 4))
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
  (let ((loop *s283-emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop *s283-emit-pc*) -2)))))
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

;; Build 4 distinct per-process Stage-1 4 KiB page tables (shared device & d1 tables)
(defun build-page-tables ()
  (dolist (pg (list +pt-l2-dev+ +pt-l3-pmc+ +pt-l3-d1+ +pt-l3-gic+))
    (dotimes (i 1024)
      (w32 (+ pg (* i 4)) 0)))
  ;; Device: GICD (#x50041000) & GICC (#x50042000) -> L1[1], L2[128], L3[65/66]
  (w64 (+ +pt-l2-dev+ (* 128 8)) (logior +pt-l3-gic+ +pte-table+))
  (w64 (+ +pt-l3-gic+ (* 65 8))  (logior +gicd+ +pte-el1-dev+))
  (w64 (+ +pt-l3-gic+ (* 66 8))  (logior +gicc+ +pte-el1-dev+))
  ;; Device: PMC (#x7000E000) -> L1[1], L2[384], L3[14]
  (w64 (+ +pt-l2-dev+ (* 384 8)) (logior +pt-l3-pmc+ +pte-table+))
  (w64 (+ +pt-l3-pmc+ (* 14 8))  (logior #x7000E000 +pte-el1-dev+))
  ;; L3 d1: AP=01 (#x743) everywhere for EL0 code and stacks
  (dotimes (i 512)
    (w64 (+ +pt-l3-d1+ (* i 8)) (logior (+ #x80200000 (ash i 12)) +pte-el0-rw+)))
  ;; Per-process L1 / L2-DRAM / L3-d0 tables (4 distinct address spaces)
  (dotimes (c 4)
    (let ((l1   (+ +pt-l1-base+   (* c #x1000)))
          (l2d  (+ +pt-l2d-base+  (* c #x1000)))
          (l3d0 (+ +pt-l3d0-base+ (* c #x1000))))
      (dolist (pg (list l1 l2d l3d0))
        (dotimes (i 1024)
          (w32 (+ pg (* i 4)) 0)))
      (w64 (+ l1 (* 1 8)) (logior +pt-l2-dev+ +pte-table+))
      (w64 (+ l1 (* 2 8)) (logior l2d +pte-table+))
      (w64 (+ l2d (* 0 8)) (logior l3d0 +pte-table+))
      (w64 (+ l2d (* 1 8)) (logior +pt-l3-d1+ +pte-table+))
      ;; Identity map d0 as EL1 RW (#x703)
      (dotimes (i 512)
        (w64 (+ l3d0 (* i 8)) (logior (+ #x80000000 (ash i 12)) +pte-el1-rw+)))
      ;; +shared+ (#x20) and +tls-base+ (#x21): EL0 RW (#x743)
      (w64 (+ l3d0 (* #x20 8)) (logior +shared+ +pte-el0-rw+))
      (w64 (+ l3d0 (* #x21 8)) (logior +tls-base+ +pte-el0-rw+))
      ;; +user-heap-va+ (#x80043000, L3[#x43]): UNMAPPED (0) for live demand-zero fault
      (w64 (+ l3d0 (* +heap-l3-idx+ 8)) 0)
      ;; +user-tmem-va+ (#x80044000, L3[#x44]): UNMAPPED (0) until SVC #0x26
      (w64 (+ l3d0 (* +tmem-l3-idx+ 8)) 0))))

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
  (emit-bpmp-store-lit 0 1)                             ; PMC_SCRATCH0 = boot seed
  (emit-bpmp-store-lit 2 3)
  (emit-bpmp-store-lit 4 5)
  (emit-bpmp-store-lit 4 6)
  (emit-bpmp-store-lit 4 7)
  (emit-bpmp-store-lit 8 9)
  (emit-bpmp-store-lit 10 11)
  (emit-bpmp-store-lit 12 13)
  (emit-bpmp-store-lit 14 15)
  (emit +arm-b-self+))

;; Stage 2a: 4-Core EL3 (release Cores 1..3 + drop to NS EL2h)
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

  ;; Core 0 releases Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *s283-emit-pc*))
    (emit 0)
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
    (patch32 b-sec (a64-b-ne (ash (- *s283-emit-pc* b-sec) -2))))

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

  ;; Step A: Demand-Zero L3 Translation Fault on +user-heap-va+ (#x80043000)
  ;; STR traps with EC=#x24, DFSC=#x07 (ESR_EL1=#x92000047).
  ;; EL1 maps L3[#x43] and ERETs to the SAME ELR_EL1, re-executing this STR cleanly!
  (emit-imm32 2 +user-heap-va+)
  (emit-imm32 3 +heap-val-base+)
  (emit (a64-orr-x 3 3 19))                             ; W3 = #x48454100 | core_id
  (emit (a64-strw 3 2 0))                               ; triggers demand fault once, succeeds on retry
  (emit (a64-ldrw 4 2 0))                               ; read back from freshly faulted-in page
  (emit (a64-strw 4 20 +rec-heap-val+))

  ;; Step B: TransferMemory SVC #0x26 (Map) & SVC #0x27 (Unmap)
  ;; Core 0 maps, writes #x544D454D, reads back, unmaps, signals +mb-tmem-ready+=1.
  ;; Cores 1..3 wait for +mb-tmem-ready+=1, map, read #x544D454D, and unmap.
  (emit-imm32 22 +shared+)
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *s283-emit-pc*)) (emit 0)
    ;; Core 0 path
    (emit-imm32 0 +user-tmem-va+)
    (emit-imm32 1 +tmem-pa+)
    (emit (a64-svc +svc-map-tmem+))
    (emit (a64-strw 0 20 +rec-svc26-st+))
    (emit-imm32 2 +user-tmem-va+)
    (emit-imm32 5 +tmem-magic+)
    (emit (a64-strw 5 2 0))
    (emit (a64-dsb-ish))
    (emit (a64-ldrw 6 2 0))
    (emit (a64-strw 6 20 +rec-tmem-val+))
    (emit-imm32 0 +user-tmem-va+)
    (emit (a64-svc +svc-unmap-tmem+))
    (emit (a64-strw 0 20 +rec-svc27-st+))
    (emit (a64-dsb-ish))
    (emit-imm32 9 1)
    (emit (a64-strw 9 22 +mb-tmem-ready+))
    (emit (a64-dsb-ish))
    (let ((b-after-tmem *s283-emit-pc*)) (emit 0)
      ;; Cores 1..3 path: wait until Core 0 finishes map/write/unmap
      (patch32 b-sec (a64-b-ne (ash (- *s283-emit-pc* b-sec) -2)))
      (let ((wait-loop *s283-emit-pc*))
        (emit (a64-ldrw 9 22 +mb-tmem-ready+))
        (emit (a64-cmp-w-imm 9 1))
        (emit (a64-b-ne (ash (- wait-loop *s283-emit-pc*) -2))))
      (emit-imm32 0 +user-tmem-va+)
      (emit-imm32 1 +tmem-pa+)
      (emit (a64-svc +svc-map-tmem+))
      (emit (a64-strw 0 20 +rec-svc26-st+))
      (emit-imm32 2 +user-tmem-va+)
      (emit (a64-ldrw 6 2 0))
      (emit (a64-strw 6 20 +rec-tmem-val+))
      (emit-imm32 0 +user-tmem-va+)
      (emit (a64-svc +svc-unmap-tmem+))
      (emit (a64-strw 0 20 +rec-svc27-st+))
      (patch32 b-after-tmem (a64-b (ash (- *s283-emit-pc* b-after-tmem) -2)))))

  ;; Step C: Copy per-core demand-fault summary into +res-base+ record and exit via SVC #0x07
  (emit (a64-add-x-lsl 22 22 19 2))
  (emit (a64-ldrw 9 22 +mb-dfault-cnt+))
  (emit (a64-strw 9 20 +rec-dfault-cnt+))
  (emit (a64-ldrw 9 22 +mb-dfault-esr+))
  (emit (a64-strw 9 20 +rec-dfault-esr+))
  (emit (a64-ldrw 9 22 +mb-dfault-far+))
  (emit (a64-strw 9 20 +rec-dfault-far+))
  (emit-imm32 9 +done-magic+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-strw 9 20 +rec-magic+))
  (emit (a64-strw 19 20 +rec-core-id+))
  (emit (a64-svc +svc-exit+))
  (emit (a64-b 0)))

;; Stage 2c: 4-Core Horizon EL1 Kernel (per-core TTBR0_EL1 + ASID=1..4 + EC=#x24 + SVC #0x26/#0x27/#0x07)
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

  ;; Enable Stage-1 MMU with per-process TTBR0_EL1 = ((core_id + 1) << 48) | (+pt-l1-base+ + core_id * #x1000)
  (emit-imm64 9 +mair-val+)
  (emit (a64-msr 3 0 10 2 0 9))
  (emit-imm64 9 +tcr-val+)
  (emit (a64-msr 3 0 2 0 2 9))
  (emit (a64-add-w-imm 10 19 1))                        ; W10 = ASID (1..4)
  (emit (a64-lsl-x-imm 10 10 48))                       ; X10 = ASID << 48
  (emit-imm32 9 +pt-l1-base+)
  (emit (a64-add-x-lsl 9 9 19 12))                      ; X9 = per-core L1 PA
  (emit (a64-orr-x 9 9 10))                             ; X9 = (ASID << 48) | L1 PA
  (emit (a64-msr 3 0 2 0 0 9))                          ; TTBR0_EL1
  (emit (a64-tlbi-vmalle1))
  (emit (a64-dsb-ish))
  (emit (a64-isb))
  (emit-imm32 9 +sctlr-on+)
  (emit (a64-msr 3 0 1 0 0 9))
  (emit (a64-isb))

  ;; Record confirmed ASID from TTBR0_EL1[63:48]
  (emit (a64-mrs 3 0 2 0 0 9))
  (emit (a64-lsr-x-imm 9 9 48))
  (emit (a64-strw 9 21 +mb-el1-asid+))

  ;; Set per-core TPIDRRO_EL0 = +tls-base+ + core_id * #x200
  (emit-imm32 9 +tls-base+)
  (emit (a64-add-x-lsl 9 9 19 9))
  (emit (a64-msr 3 3 13 0 3 9))
  (emit (a64-mrs 3 3 13 0 3 9))
  (emit (a64-strw 9 21 +mb-el1-tls+))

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

  ;; Horizon EL1 Sync Dispatcher from EL0t (preserves EL0t X2, X3, X19..X22!)
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 0 0 5 24))                         ; X24 = core_id
  (emit (a64-and-w-3 24 24))
  (emit-imm32 25 +shared+)
  (emit (a64-add-x-lsl 26 25 24 2))                     ; X26 = +shared+ + core_id * 4
  (emit (a64-mrs 3 0 5 2 0 27))                         ; X27 = ESR_EL1
  (emit (a64-lsr-x-imm 28 27 26))                       ; X28 = EC

  ;; Handle EC=#x24: Data Abort from lower EL (Demand-Zero L3 Translation Fault DFSC=#x07)
  (emit (a64-cmp-w-imm 28 #x24))
  (let ((b-not-dabt *s283-emit-pc*)) (emit 0)
    (emit (a64-mrs 3 0 6 0 0 29))                       ; X29 = FAR_EL1
    (emit-imm32 23 +user-heap-va+)
    (emit (a64-cmp-x 29 23))
    (let ((b-bad-far *s283-emit-pc*)) (emit 0)
      (emit-imm32 23 +esr-dfault-l3+)
      (emit (a64-cmp-x 27 23))
      (let ((b-bad-esr *s283-emit-pc*)) (emit 0)
        (emit (a64-strw 29 26 +mb-dfault-far+))
        (emit (a64-strw 27 26 +mb-dfault-esr+))
        (emit (a64-mrs 3 0 4 0 1 29))                   ; X29 = ELR_EL1
        (emit (a64-strw 29 26 +mb-dfault-elr+))
        (emit (a64-ldrw 28 26 +mb-dfault-cnt+))
        (emit (a64-add-w-imm 28 28 1))
        (emit (a64-strw 28 26 +mb-dfault-cnt+))
        (emit (a64-cmp-w-imm 28 1))                     ; only 1 expected fault per core
        (let ((b-double *s283-emit-pc*)) (emit 0)
          ;; Map core's L3[#x43] = (+heap-pa-base+ + core_id << 12) | +pte-el0-ng-rw+
          (emit-imm32 27 +pte-el0-ng-rw+)
          (emit-imm32 28 +heap-pa-base+)
          (emit (a64-add-x-lsl 28 28 24 12))
          (emit (a64-orr-x 27 28 27))
          (emit-imm32 28 +pt-l3d0-base+)
          (emit (a64-add-x-lsl 28 28 24 12))
          (emit-imm32 23 (* +heap-l3-idx+ 8))
          (emit (a64-add-x-lsl 28 28 23 0))
          (emit (a64-strw 27 28 0))
          (emit (a64-movz 29 0 0))
          (emit (a64-strw 29 28 4))
          (emit (a64-strw 27 26 +mb-heap-pte-lo+))
          (emit (a64-strw 29 26 +mb-heap-pte-hi+))
          ;; DSB ISH + TLBI VAE1IS ((asid << 48) | (va >> 12)) + DSB ISH + ISB
          (emit (a64-dsb-ish))
          (emit (a64-add-w-imm 27 24 1))                ; ASID = core_id + 1
          (emit (a64-lsl-x-imm 27 27 48))               ; ASID << 48
          (emit-imm32 28 (ash +user-heap-va+ -12))      ; va >> 12
          (emit (a64-orr-x 27 27 28))
          (emit (a64-tlbi-vae1is 27))
          (emit (a64-dsb-ish))
          (emit (a64-isb))
          (emit-imm32 23 (+ +shared+ +mb-dfault-total+))
          (emit-atomic-inc 23 27 28)
          ;; ERET directly to the SAME ELR_EL1 to re-execute the faulting STR
          (emit (a64-eret))
          (patch32 b-double (a64-b-ne (ash (- +el1-unexp+ b-double) -2))))
        (patch32 b-bad-esr (a64-b-ne (ash (- +el1-unexp+ b-bad-esr) -2))))
      (patch32 b-bad-far (a64-b-ne (ash (- +el1-unexp+ b-bad-far) -2))))
    (patch32 b-not-dabt (a64-b-ne (ash (- *s283-emit-pc* b-not-dabt) -2))))

  ;; Otherwise must be EC=#x15 (SVC64)
  (emit (a64-cmp-w-imm 28 #x15))
  (let ((b-unexp *s283-emit-pc*)) (emit 0)
    (emit-imm32 23 #xFFFF)
    (emit (a64-and-x 28 27 23))                         ; imm16

    ;; SVC #0x26: MapTransferMemory(X0=va, X1=pa)
    (emit (a64-cmp-w-imm 28 +svc-map-tmem+))
    (let ((b-not-map *s283-emit-pc*)) (emit 0)
      (emit-imm32 23 +user-tmem-va+)
      (emit (a64-cmp-x 0 23))
      (let ((b-bad-va *s283-emit-pc*)) (emit 0)
        (emit-imm32 23 +tmem-pa+)
        (emit (a64-cmp-x 1 23))
        (let ((b-bad-pa *s283-emit-pc*)) (emit 0)
          ;; Map L3[#x44] = pa | +pte-el0-ng-rw+
          (emit-imm32 27 +pte-el0-ng-rw+)
          (emit (a64-orr-x 27 1 27))
          (emit-imm32 28 +pt-l3d0-base+)
          (emit (a64-add-x-lsl 28 28 24 12))
          (emit-imm32 23 (* +tmem-l3-idx+ 8))
          (emit (a64-add-x-lsl 28 28 23 0))
          (emit (a64-strw 27 28 0))
          (emit (a64-movz 29 0 0))
          (emit (a64-strw 29 28 4))
          (emit (a64-strw 27 26 +mb-tmem-map-pte+))
          ;; DSB ISH + TLBI VAE1IS + DSB ISH + ISB
          (emit (a64-dsb-ish))
          (emit (a64-add-w-imm 27 24 1))
          (emit (a64-lsl-x-imm 27 27 48))
          (emit (a64-lsr-x-imm 28 0 12))
          (emit (a64-orr-x 27 27 28))
          (emit (a64-tlbi-vae1is 27))
          (emit (a64-dsb-ish))
          (emit (a64-isb))
          (emit-imm32 23 (+ +shared+ +mb-svc26-cnt+))
          (emit-atomic-inc 23 27 28)
          (emit-imm32 0 0)
          (emit (a64-eret))
          (patch32 b-bad-pa (a64-b-ne (ash (- +el1-unexp+ b-bad-pa) -2))))
        (patch32 b-bad-va (a64-b-ne (ash (- +el1-unexp+ b-bad-va) -2))))
      (patch32 b-not-map (a64-b-ne (ash (- *s283-emit-pc* b-not-map) -2))))

    ;; SVC #0x27: UnmapTransferMemory(X0=va)
    (emit (a64-cmp-w-imm 28 +svc-unmap-tmem+))
    (let ((b-not-unmap *s283-emit-pc*)) (emit 0)
      (emit-imm32 23 +user-tmem-va+)
      (emit (a64-cmp-x 0 23))
      (let ((b-bad-uva *s283-emit-pc*)) (emit 0)
        ;; Clear L3[#x44] = 0
        (emit-imm32 28 +pt-l3d0-base+)
        (emit (a64-add-x-lsl 28 28 24 12))
        (emit-imm32 23 (* +tmem-l3-idx+ 8))
        (emit (a64-add-x-lsl 28 28 23 0))
        (emit (a64-movz 29 0 0))
        (emit (a64-strw 29 28 0))
        (emit (a64-strw 29 28 4))
        (emit (a64-strw 29 26 +mb-tmem-unmap-pte+))
        ;; DSB ISH + TLBI VAE1IS + DSB ISH + ISB
        (emit (a64-dsb-ish))
        (emit (a64-add-w-imm 27 24 1))
        (emit (a64-lsl-x-imm 27 27 48))
        (emit (a64-lsr-x-imm 28 0 12))
        (emit (a64-orr-x 27 27 28))
        (emit (a64-tlbi-vae1is 27))
        (emit (a64-dsb-ish))
        (emit (a64-isb))
        (emit-imm32 23 (+ +shared+ +mb-svc27-cnt+))
        (emit-atomic-inc 23 27 28)
        (emit-imm32 0 0)
        (emit (a64-eret))
        (patch32 b-bad-uva (a64-b-ne (ash (- +el1-unexp+ b-bad-uva) -2))))
      (patch32 b-not-unmap (a64-b-ne (ash (- *s283-emit-pc* b-not-unmap) -2))))

    ;; SVC #0x07: ExitProcess -> clean per-core completion
    (emit (a64-cmp-w-imm 28 +svc-exit+))
    (let ((b-unexp2 *s283-emit-pc*)) (emit 0)
      (emit (a64-mrs 3 0 4 0 0 29))
      (emit-imm32 23 #x0FFFFFFF)
      (emit (a64-and-x 29 29 23))
      (emit (a64-strw 29 26 +mb-el0-spsr+))
      (emit (a64-strw 27 26 +mb-done-esr+))
      (emit-imm32 24 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 24 27 28)
      (emit (a64-cmp-w-imm 27 4))
      (let ((b-not4 *s283-emit-pc*)) (emit 0)
        (emit-imm32 24 +pmc+)
        (emit-imm32 27 4)
        (emit (a64-strw 27 24 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 27 +done-mark+)
        (emit (a64-strw 27 24 #x060))                   ; PMC_SCRATCH4 = #xD2830000
        (emit-imm32 27 1)
        (emit (a64-strw 27 25 +mb-done-flag+))
        (patch32 b-not4 (a64-b-ne (ash (- *s283-emit-pc* b-not4) -2))))
      (emit (a64-b 0))
      (patch32 b-unexp2 (a64-b-ne (ash (- +el1-unexp+ b-unexp2) -2))))
    (patch32 b-unexp (a64-b-ne (ash (- +el1-unexp+ b-unexp) -2)))))

(defun run-test ()
  (soc-reset)
  (dotimes (i 128) (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (i 256) (w32 (+ +res-base+ (* i 4)) 0))
  (dotimes (i 512) (w32 (+ +tls-base+ (* i 4)) 0))
  (dotimes (i 1024) (w32 (+ +tmem-pa+ (* i 4)) 0))
  (dotimes (c 4)
    (w32 (+ +shared+ +mb-el0-spsr+ (* c 4)) #xDEAD)
    (w32 (+ +shared+ +mb-tmem-unmap-pte+ (* c 4)) #xDEAD)
    (dotimes (i 1024)
      (w32 (+ +heap-pa-base+ (* c #x1000) (* i 4)) 0)))
  (build-page-tables)
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-ccplex-el0)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 120000)

  (check "BPMP wrote boot seed, woke Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))

  (check "All 4 cores booted EL3 -> EL2h -> EL1h with distinct ASID=1..4 and TLS pages"
         (list (r32 (+ +shared+ +mb-el3-cur+ 0)) (r32 (+ +shared+ +mb-el3-cur+ 4))
               (r32 (+ +shared+ +mb-el3-cur+ 8)) (r32 (+ +shared+ +mb-el3-cur+ 12))
               (r32 (+ +shared+ +mb-el2-cur+ 0)) (r32 (+ +shared+ +mb-el2-cur+ 4))
               (r32 (+ +shared+ +mb-el2-cur+ 8)) (r32 (+ +shared+ +mb-el2-cur+ 12))
               (r32 (+ +shared+ +mb-el1-cur+ 0)) (r32 (+ +shared+ +mb-el1-cur+ 4))
               (r32 (+ +shared+ +mb-el1-cur+ 8)) (r32 (+ +shared+ +mb-el1-cur+ 12))
               (r32 (+ +shared+ +mb-el1-asid+ 0)) (r32 (+ +shared+ +mb-el1-asid+ 4))
               (r32 (+ +shared+ +mb-el1-asid+ 8)) (r32 (+ +shared+ +mb-el1-asid+ 12))
               (r32 (+ +shared+ +mb-el1-tls+ 0)) (r32 (+ +shared+ +mb-el1-tls+ 4))
               (r32 (+ +shared+ +mb-el1-tls+ 8)) (r32 (+ +shared+ +mb-el1-tls+ 12)))
         (list 12 12 12 12
               8 8 8 8
               4 4 4 4
               1 2 3 4
               (+ +tls-base+ #x000) (+ +tls-base+ #x200)
               (+ +tls-base+ #x400) (+ +tls-base+ #x600)))

  (let ((ok-pte t))
    (dotimes (c 4)
      (let ((pa (+ +heap-pa-base+ (* c #x1000))))
        (when (or (/= (r32 (+ +shared+ +mb-heap-pte-lo+ (* c 4))) (logior pa +pte-el0-ng-rw+))
                  (/= (r32 (+ +shared+ +mb-heap-pte-hi+ (* c 4))) 0))
          (setq ok-pte nil))))
    (check "Live Demand-Zero L3 Translation Fault EC=#x24 DFSC=#x07 re-executed STR cleanly across 4 cores"
           (list (r32 (+ +shared+ +mb-dfault-total+))
                 (r32 (+ +shared+ +mb-dfault-cnt+ 0)) (r32 (+ +shared+ +mb-dfault-cnt+ 4))
                 (r32 (+ +shared+ +mb-dfault-cnt+ 8)) (r32 (+ +shared+ +mb-dfault-cnt+ 12))
                 (r32 (+ +shared+ +mb-dfault-esr+ 0)) (r32 (+ +shared+ +mb-dfault-esr+ 4))
                 (r32 (+ +shared+ +mb-dfault-esr+ 8)) (r32 (+ +shared+ +mb-dfault-esr+ 12))
                 (r32 (+ +shared+ +mb-dfault-far+ 0)) (r32 (+ +shared+ +mb-dfault-far+ 4))
                 (r32 (+ +shared+ +mb-dfault-far+ 8)) (r32 (+ +shared+ +mb-dfault-far+ 12))
                 ok-pte)
           (list 4
                 1 1 1 1
                 +esr-dfault-l3+ +esr-dfault-l3+ +esr-dfault-l3+ +esr-dfault-l3+
                 +user-heap-va+ +user-heap-va+ +user-heap-va+ +user-heap-va+
                 t)))

  (let ((ok-tmem t))
    (dotimes (c 4)
      (let ((l3d0 (+ +pt-l3d0-base+ (* c #x1000))))
        (when (or (/= (r32 (+ +shared+ +mb-tmem-map-pte+ (* c 4))) (logior +tmem-pa+ +pte-el0-ng-rw+))
                  (/= (r32 (+ +shared+ +mb-tmem-unmap-pte+ (* c 4))) 0)
                  (/= (r32 (+ l3d0 (* +tmem-l3-idx+ 8))) 0)
                  (/= (r32 (+ l3d0 (* +tmem-l3-idx+ 8) 4)) 0))
          (setq ok-tmem nil))))
    (check "SVC #0x26 MapTransferMemory and SVC #0x27 UnmapTransferMemory with TLBI VAE1IS across 4 cores"
           (list (r32 (+ +shared+ +mb-svc26-cnt+))
                 (r32 (+ +shared+ +mb-svc27-cnt+))
                 (r32 (+ +shared+ +mb-tmem-ready+))
                 (r32 +tmem-pa+)
                 ok-tmem)
           (list 4 4 1 +tmem-magic+ t)))

  (let ((ok t))
    (dotimes (c 4)
      (let ((rb (+ +res-base+ (* c #x100)))
            (pa (+ +heap-pa-base+ (* c #x1000))))
        (when (or (/= (r32 (+ rb +rec-tls-ptr+)) (+ +tls-base+ (* c #x200)))
                  (/= (r32 (+ rb +rec-heap-val+)) (logior +heap-val-base+ c))
                  (/= (r32 pa) (logior +heap-val-base+ c))
                  (/= (r32 (+ rb +rec-svc26-st+)) 0)
                  (/= (r32 (+ rb +rec-tmem-val+)) +tmem-magic+)
                  (/= (r32 (+ rb +rec-svc27-st+)) 0)
                  (/= (r32 (+ rb +rec-dfault-cnt+)) 1)
                  (/= (r32 (+ rb +rec-dfault-esr+)) +esr-dfault-l3+)
                  (/= (r32 (+ rb +rec-dfault-far+)) +user-heap-va+)
                  (/= (r32 (+ rb +rec-magic+)) (logior +done-magic+ c))
                  (/= (r32 (+ rb +rec-core-id+)) c))
          (setq ok nil))))
    (check "Per-core EL0t verification records match heap demand-zero and TransferMemory values" ok t))

  (check "4-core SVC #0x07 ExitProcess, PMC_SCRATCH3/4, zero faults"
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

  (when (zerop *s283-fails*)
    (format t "nx_coldboot_smp4_horizon_demand_fault_tmem_unmap_slice283: all passed~%")))

(run-test)
