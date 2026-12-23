;;;; Phase 2 Switch/NX LLE -- Slice 297:
;;;; 4-Core Horizon SharedMemory RO vs RW Enforcement + Live EL0t Write Permission
;;;; Fault (EC=#x24, WnR=1, DFSC=#x0F) Recovery + SVC #0x06 QueryMemory +
;;;; TransferMemory (SVC #0x15 / #0x51 / #0x52 / #0x16):
;;;;   1) BPMP ARM7TDMI writes boot seed to PMC_SCRATCH0, powers CRAIL/C0NC/CE0,
;;;;      releases CCPLEX Core 0, and halts in FLOW_CTLR.
;;;;   2) All 4 CCPLEX cores boot EL3 -> NS EL2h (distinct CNTVOFF_EL2) -> NS EL1h
;;;;      (Stage-1 MMU + CNTKCTL_EL1=3 + distinct TPIDRRO_EL0) -> EL0t.
;;;;   3) Core 0 maps SharedMemory #x00060001 RW (perm=3, AP=01) at #x80038000
;;;;      (2 pages), writes #x5A5A2970 / #x5A5A2971, unmaps (SVC #0x14), then
;;;;      re-maps #x00060001 RO (perm=1, AP=11) at #x80038000 + TLBI VAE1IS.
;;;;   4) Core 0 calls SVC #0x06 QueryMemory on #x80038000 -> perm==1 (RO),
;;;;      state==6 (Shared).
;;;;   5) Core 0 reads #x5A5A2970 / #x5A5A2971 cleanly, then attempts a live EL0t
;;;;      STR #xBAD00297 to #x80038000 -> traps to EL1 Data Abort (EC=#x24, WnR=1,
;;;;      DFSC=#x0F, FAR_EL1==#x80038000). EL1 logs the fault, advances ELR_EL1 += 4,
;;;;      and returns to EL0t; Core 0 confirms #x80038000 still holds #x5A5A2970.
;;;;   6) Core 0 creates TransferMemory #x00080001 backed by PA #x80056000 (1 page,
;;;;      SVC #0x15), maps it RW at #x8003A000 (SVC #0x51), queries #x8003A000
;;;;      (SVC #0x06 -> perm==3, state==13 Transfer), writes #x7E570297, and wakes
;;;;      Cores 1..3 via SGI #7 (SVC #0x19 SignalEvent).
;;;;   7) Cores 1..3 wake from SVC #0x18 WaitSynchronization, verify #x5A5A2970 /
;;;;      #x5A5A2971 from RO SharedMemory, #x7E570297 from TransferMemory, and
;;;;      monotonic CNTVCT_EL0 ticks, then signal completion.
;;;;   8) Core 0 unmaps TransferMemory (SVC #0x52), unmaps SharedMemory (SVC #0x14),
;;;;      and closes #x00080001 (SVC #0x16), verifying all unmapped L3 PTEs == 0.
;;;;   9) All 4 cores exit via SVC #0x07 ExitProcess; PMC_SCRATCH3=4,
;;;;      PMC_SCRATCH4=#xD2970000, zero unexpected faults, *soc-unmapped* == 0.

(defpackage :test-nx-smp4-horizon-shm-ro-fault-querymem-tmem-slice297
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-horizon-shm-ro-fault-querymem-tmem-slice297)

(defvar *s297-fails* 0)
(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn
        (incf *s297-fails*)
        (format t "FAIL ~A: got ~S want ~S~%" label got want))))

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

;; TZRAM / EL3
(defconstant +tzram+         #x7C010000)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +el3-unexp+     #x7C011C00)
(defconstant +sp3-base+      #x7C013000)

;; DRAM: EL1, shared state, page tables, EL2, EL0
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-irq-spx+   #x80014600) ; VBAR_EL1 + #x280 / #x480
(defconstant +el1-sync-el0t+ #x80014800) ; VBAR_EL1 + #x400 (SVC / DABT from EL0t)
(defconstant +el1-unexp+     #x80016F00)
(defconstant +sp1-base+      #x80019000)
(defconstant +shared+        #x80020000) ; L3[#x20] AP=01 (EL1/EL0 RW)
(defconstant +res-base+      #x80020400) ; +shared+ + #x400, 4 cores x #x100
(defconstant +tls-base+      #x80021000) ; L3[#x21] AP=01 (EL1/EL0 RW), 4 cores x #x200

;; Shared Stage-1 4 KiB identity page tables
(defconstant +pt-l1+         #x80024000)
(defconstant +pt-l2-dev+     #x80025000)
(defconstant +pt-l3-pmc+     #x80026000)
(defconstant +pt-l2-dram+    #x80027000)
(defconstant +pt-l3-d0+      #x80028000)
(defconstant +pt-l3-d1+      #x80029000)
(defconstant +pt-l3-gic+     #x8002A000)

;; Dynamic VA windows in d0 (start unmapped = 0)
(defconstant +shm-va+        #x80038000) ; L3[#x38], L3[#x39] (2 pages)
(defconstant +shm-l3-idx+    #x38)
(defconstant +tmem-va+       #x8003A000) ; L3[#x3A] (1 page)
(defconstant +tmem-l3-idx+   #x3A)
(defconstant +kdata+         #x80040000) ; L3[#x40] AP=00 (EL1-only RW)
(defconstant +shm-pa+        #x80054000) ; 2 x 4 KiB pages: #x80054000, #x80055000
(defconstant +tmem-pa+       #x80056000) ; 1 x 4 KiB page:  #x80056000

;; Stage-1 PTE descriptors
(defconstant +pte-table+     #x003)
(defconstant +pte-el1-rw+    #x703)      ; Normal WB, AP=00 (EL1 RW)
(defconstant +pte-el0-rw+    #x743)      ; Normal WB, AP=01 (EL1/EL0 RW)
(defconstant +pte-el0-ro+    #x7C3)      ; Normal WB, AP=11 (EL1/EL0 RO)
(defconstant +pte-el1-dev+   #x707)      ; Device-nGnRnE, AP=00

;; EL2 / EL0 code & stacks
(defconstant +vbar-el2+      #x80060000)
(defconstant +el2-unexp+     #x80060A00)
(defconstant +el2-entry+     #x80062000)
(defconstant +sp2-base+      #x80064800)
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211000) ; stride #x2000 per core

;; System registers & constants
(defconstant +scr-el3-ns+    #x505)      ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +tcr-val+       #x0000000080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K
(defconstant +mair-val+      #x00000000000000FF) ; AttrIndx0=Normal WB, AttrIndx1=Device-nGnRnE
(defconstant +sctlr-on+      #x00001005) ; I(12) | C(2) | M(0)
(defconstant +cpacr-fpen+    #x00300000) ; FPEN=11
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)

(defconstant +sgi-evt-sig+   7)
(defconstant +isenabler0+    #x00000080) ; SGI #7
(defconstant +iprio-r1+      #x20000000) ; ID 7 (SGI #7) = #x20
(defconstant +sgir-sec-7+    #x000E8007) ; TargetList=CPU1..3 (0xE), NSATT=1, INTID=7

(defconstant +boot-seed+     #xB2970004)
(defconstant +done-mark+     #xD2970000)
(defconstant +done-magic+    #x524F5400) ; "ROT\0"
(defconstant +res-ok+        #x0000)
(defconstant +res-inv-arg+   #xE001)
(defconstant +res-inv-hdl+   #xE401)
(defconstant +res-timed-out+ #xEA01)

;; Horizon memory states & permissions
(defconstant +memstate-shared+   6)
(defconstant +memstate-transfer+ 13)
(defconstant +perm-ro+           1)
(defconstant +perm-rw+           3)

;; Expected ESR_EL1 for EL0t write permission fault on Level 3 page
(defconstant +esr-dabt-ro-wr+    #x9200004F) ; EC=#x24, IL=1, WnR=1, DFSC=#x0F

;; Handles & patterns
(defconstant +shm-handle+    #x00060001)
(defconstant +evt-handle+    #x00070001)
(defconstant +tmem-handle+   #x00080001)
(defconstant +page-size+     #x1000)
(defconstant +shm-size+      #x2000)
(defconstant +tmem-size+     #x1000)
(defconstant +shm-pat0+      #x5A5A2970)
(defconstant +shm-pat1+      #x5A5A2971)
(defconstant +bad-write+     #xBAD00297)
(defconstant +tmem-pat+      #x7E570297)

;; Horizon SVCs
(defconstant +svc-query-mem+   #x06)
(defconstant +svc-exit+        #x07)
(defconstant +svc-procnum+     #x10)
(defconstant +svc-map-shm+     #x13)
(defconstant +svc-unmap-shm+   #x14)
(defconstant +svc-create-tmem+ #x15)
(defconstant +svc-close-hdl+   #x16)
(defconstant +svc-create-evt+  #x17)
(defconstant +svc-wait-sync+   #x18)
(defconstant +svc-signal-evt+  #x19)
(defconstant +svc-get-tick+    #x1E)
(defconstant +svc-map-tmem+    #x51)
(defconstant +svc-unmap-tmem+  #x52)

;; EL1-private kernel table (+kdata+)
(defconstant +k-evt-sig+       #x00)
(defconstant +k-shm-mapped+    #x04)
(defconstant +k-shm-perm+      #x08)
(defconstant +k-tmem-created+  #x0C)
(defconstant +k-tmem-mapped+   #x10)
(defconstant +k-tmem-perm+     #x14)

;; Shared mailbox (+shared+ = #x80020000)
(defconstant +mb-el3-cur+       #x000) ; 4 words
(defconstant +mb-el2-cur+       #x010) ; 4 words
(defconstant +mb-el1-cur+       #x020) ; 4 words
(defconstant +mb-el1-tls+       #x030) ; 4 words
(defconstant +mb-cntvoff-exp+   #x040) ; 4 words
(defconstant +mb-svc-done-cnt+  #x050)
(defconstant +mb-done-flag+     #x054)
(defconstant +mb-unexp-cnt+     #x058)
(defconstant +mb-unexp-esr+     #x05C)
(defconstant +mb-unexp-el+      #x060)
(defconstant +mb-sgi7-cnt+      #x064)
(defconstant +mb-sgi7-last-iar+ #x068)
(defconstant +mb-procnum-cnt+   #x06C)
(defconstant +mb-shm-ready+     #x070)
(defconstant +mb-sec-verified+  #x074)
(defconstant +mb-map-shm-cnt+   #x078)
(defconstant +mb-unmap-shm-cnt+ #x07C)
(defconstant +mb-shm-pte0+      #x080)
(defconstant +mb-shm-pte1+      #x084)
(defconstant +mb-shm-unmap-or+  #x088)
(defconstant +mb-ro-fault-cnt+  #x090)
(defconstant +mb-ro-fault-far+  #x094)
(defconstant +mb-ro-fault-esr+  #x098)
(defconstant +mb-query-cnt+     #x09C)
(defconstant +mb-tmem-create+   #x0A0)
(defconstant +mb-tmem-map+      #x0A4)
(defconstant +mb-tmem-unmap+    #x0A8)
(defconstant +mb-tmem-close+    #x0AC)
(defconstant +mb-tmem-pte+      #x0B0)
(defconstant +mb-tmem-unmap-or+ #x0B4)

;; Per-core EL0t result record (+res-base+ + core_id * #x100)
(defconstant +rec-procnum+       #x00)
(defconstant +rec-procnum-ok+    #x04)
(defconstant +rec-done-magic+    #x08)
;; Core 0 fields
(defconstant +rec-c0-shm-rw-res+ #x10)
(defconstant +rec-c0-shm-u1-res+ #x14)
(defconstant +rec-c0-shm-ro-res+ #x18)
(defconstant +rec-c0-shm-rd0+    #x1C)
(defconstant +rec-c0-shm-rd1+    #x20)
(defconstant +rec-c0-shm-after+  #x24)
(defconstant +rec-c0-q1-res+     #x28)
(defconstant +rec-c0-tmem-cres+  #x2C)
(defconstant +rec-c0-tmem-hdl+   #x30)
(defconstant +rec-c0-tmem-mres+  #x34)
(defconstant +rec-c0-q2-res+     #x38)
(defconstant +rec-c0-tmem-ures+  #x3C)
(defconstant +rec-c0-shm-u2-res+ #x40)
(defconstant +rec-c0-tmem-clres+ #x44)
;; MemoryInfo output buffers in res[0] (4 words: base, size, state, perm)
(defconstant +rec-c0-mi1+        #x80)
(defconstant +rec-c0-mi2+        #x90)
;; Cores 1..3 fields
(defconstant +rec-sec-wait-res+  #x10)
(defconstant +rec-sec-shm-rd0+   #x14)
(defconstant +rec-sec-shm-rd1+   #x18)
(defconstant +rec-sec-tmem-rd+   #x1C)
(defconstant +rec-sec-t0+        #x20)
(defconstant +rec-sec-t1+        #x24)
(defconstant +rec-sec-tick-ok+   #x28)

;; Helpers
(defun r32 (pa)     (logand (soc-read32 pa) #xFFFFFFFF))
(defun w32 (pa val) (soc-write32 pa (logand val #xFFFFFFFF) +all+))
(defun w64 (pa val)
  (w32 pa (logand val #xFFFFFFFF))
  (w32 (+ pa 4) (logand (ash val -32) #xFFFFFFFF)))

;; ARM32 helpers (BPMP)
(defconstant +arm-b-self+ #xEAFFFFFE)
(defun arm-ldr (rd rn off) (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off) (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))

;; A64 encoders
(defun a64-nop ()                 #xD503201F)
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-wfi ()                 #xD503207F)
(defun a64-daifclr-irq ()         #xD50342FF) ; MSR DAIFClr, #2
(defun a64-daifset-irq ()         #xD50342DF) ; MSR DAIFSet, #2
(defun a64-tlbi-vmalle1 ()        #xD508871F)
(defun a64-tlbi-vae1is (rt)       (logior #xD5088320 (logand rt 31)))
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-cc (off-words)       (logior #x54000003 (ash (logand off-words #x7FFFF) 5)))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-cbz-w (rt off-w)       (logior #x34000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-sub-x (rd rn rm)       (logior #xCB000000 (ash rm 16) (ash rn 5) rd))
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
(defvar *s297-emit-pc* 0)
(defun emit-at (addr) (setq *s297-emit-pc* addr))
(defun patch32 (addr insn) (w32 addr insn))
(defun emit (insn)
  (w32 *s297-emit-pc* insn)
  (incf *s297-emit-pc* 4))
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
  (let ((loop *s297-emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop *s297-emit-pc*) -2)))))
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

;; Shared Stage-1 4 KiB identity page tables (copied verbatim from slice294 + tmem unmapped)
(defun build-page-tables ()
  (dolist (pg (list +pt-l1+ +pt-l2-dev+ +pt-l3-pmc+ +pt-l2-dram+ +pt-l3-d0+ +pt-l3-d1+ +pt-l3-gic+))
    (dotimes (i 1024)
      (w32 (+ pg (* i 4)) 0)))
  (w64 (+ +pt-l1+ (* 1 8)) (logior +pt-l2-dev+ +pte-table+))
  (w64 (+ +pt-l1+ (* 2 8)) (logior +pt-l2-dram+ +pte-table+))
  ;; Device: GICD (#x50041000) & GICC (#x50042000)
  (w64 (+ +pt-l2-dev+ (* 128 8)) (logior +pt-l3-gic+ +pte-table+))
  (w64 (+ +pt-l3-gic+ (* 65 8))  (logior +gicd+ +pte-el1-dev+))
  (w64 (+ +pt-l3-gic+ (* 66 8))  (logior +gicc+ +pte-el1-dev+))
  ;; Device: PMC (#x7000E000)
  (w64 (+ +pt-l2-dev+ (* 384 8)) (logior +pt-l3-pmc+ +pte-table+))
  (w64 (+ +pt-l3-pmc+ (* 14 8))  (logior #x7000E000 +pte-el1-dev+))
  ;; DRAM d0/d1
  (w64 (+ +pt-l2-dram+ (* 0 8)) (logior +pt-l3-d0+ +pte-table+))
  (w64 (+ +pt-l2-dram+ (* 1 8)) (logior +pt-l3-d1+ +pte-table+))
  (dotimes (i 512)
    (w64 (+ +pt-l3-d0+ (* i 8)) (logior (+ #x80000000 (ash i 12)) +pte-el1-rw+))
    (w64 (+ +pt-l3-d1+ (* i 8)) (logior (+ #x80200000 (ash i 12)) +pte-el0-rw+)))
  ;; User RW pages in d0: +shared+ and +tls-base+ (+kdata+ at #x40 stays EL1-only AP=00!)
  (w64 (+ +pt-l3-d0+ (* #x20 8)) (logior +shared+ +pte-el0-rw+))
  (w64 (+ +pt-l3-d0+ (* #x21 8)) (logior +tls-base+ +pte-el0-rw+))
  ;; Dynamic SharedMemory (#x80038000..#x80039FFF) and TransferMemory (#x8003A000) start unmapped!
  (w64 (+ +pt-l3-d0+ (* #x38 8)) 0)
  (w64 (+ +pt-l3-d0+ (* #x39 8)) 0)
  (w64 (+ +pt-l3-d0+ (* #x3A 8)) 0))

;; Stage 1: BPMP ARM7TDMI wakes CCPLEX Core 0 and halts (verbatim from slice294)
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

;; Stage 2a: 4-Core EL3 (verbatim from slice294)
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
  (let ((b-sec *s297-emit-pc*))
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
    (patch32 b-sec (a64-b-ne (ash (- *s297-emit-pc* b-sec) -2))))

  ;; Per-core banked GICv2 SGI #7 config & GICC enable
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))
  (emit-imm32 9 +isenabler0+)
  (emit (a64-strw 9 8 #x100))                           ; GICD_ISENABLER0 = SGI #7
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

;; Stage 2b: 4-Core NS EL2 -> NS EL1h (verbatim from slice294)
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
;; Uses X19..X23 ONLY across SVCs (X25..X28 reserved for IRQ handler).
(defun emit-el0-user ()
  (emit-at +el0-entry+)
  ;; 1) All 4 cores call SVC #0x10 GetCurrentProcessorNumber
  (emit (a64-svc +svc-procnum+))
  (emit (a64-add-x-imm 19 0 0))                         ; X19 = core_id from SVC #0x10
  ;; Verify against TPIDRRO_EL0 (programmed by EL1 as +tls-base+ + core_id * #x200)
  (emit (a64-mrs 3 3 13 0 3 9))
  (emit-imm32 10 +tls-base+)
  (emit (a64-sub-x 9 9 10))
  (emit (a64-lsr-x-imm 9 9 9))                          ; W9 = expected core_id (0..3)
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +res-base+)
  (emit (a64-add-x-lsl 21 21 19 8))                     ; X21 = &res[core_id]
  (emit (a64-strw 19 21 +rec-procnum+))
  (emit (a64-cmp-w 19 9))
  (let ((b-bad *s297-emit-pc*)) (emit 0)
    (emit-imm32 9 1)
    (emit (a64-strw 9 21 +rec-procnum-ok+))
    (patch32 b-bad (a64-b-ne (ash (- *s297-emit-pc* b-bad) -2))))

  ;; Split Core 0 vs Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *s297-emit-pc*)) (emit 0)

    ;; ------------------------------------------------------------
    ;; CORE 0: SharedMemory RW -> RO + Fault Recovery -> QueryMemory
    ;;         -> TransferMemory Create/Map/Query -> Wake -> Unmap/Close
    ;; ------------------------------------------------------------
    ;; Step A: MapSharedMemory RW (perm=3) at #x80038000 (2 pages)
    (emit-imm32 0 +shm-handle+)
    (emit-imm32 1 +shm-va+)
    (emit-imm32 2 +shm-size+)
    (emit-imm32 3 +perm-rw+)
    (emit (a64-svc +svc-map-shm+))
    (emit (a64-strw 0 21 +rec-c0-shm-rw-res+))

    ;; Write #x5A5A2970 / #x5A5A2971 to RW mapping
    (emit-imm32 10 +shm-va+)
    (emit-imm32 9 +shm-pat0+)
    (emit (a64-strw 9 10 0))
    (emit-imm32 10 (+ +shm-va+ +page-size+))
    (emit-imm32 9 +shm-pat1+)
    (emit (a64-strw 9 10 0))
    (emit (a64-dsb-ish))

    ;; Unmap SharedMemory (SVC #0x14)
    (emit-imm32 0 +shm-handle+)
    (emit-imm32 1 +shm-va+)
    (emit-imm32 2 +shm-size+)
    (emit (a64-svc +svc-unmap-shm+))
    (emit (a64-strw 0 21 +rec-c0-shm-u1-res+))

    ;; Step B: Re-map SharedMemory RO (perm=1) at #x80038000 (2 pages)
    (emit-imm32 0 +shm-handle+)
    (emit-imm32 1 +shm-va+)
    (emit-imm32 2 +shm-size+)
    (emit-imm32 3 +perm-ro+)
    (emit (a64-svc +svc-map-shm+))
    (emit (a64-strw 0 21 +rec-c0-shm-ro-res+))

    ;; QueryMemory on #x80038000 -> expect perm==1 (RO), state==6 (Shared)
    (emit (a64-add-x-imm 0 21 +rec-c0-mi1+))
    (emit-imm32 1 0)
    (emit-imm32 2 +shm-va+)
    (emit (a64-svc +svc-query-mem+))
    (emit (a64-strw 0 21 +rec-c0-q1-res+))

    ;; Read #x5A5A2970 / #x5A5A2971 cleanly from RO mapping
    (emit-imm32 10 +shm-va+)
    (emit (a64-ldrw 9 10 0))
    (emit (a64-strw 9 21 +rec-c0-shm-rd0+))
    (emit-imm32 10 (+ +shm-va+ +page-size+))
    (emit (a64-ldrw 9 10 0))
    (emit (a64-strw 9 21 +rec-c0-shm-rd1+))

    ;; Attempt live EL0t STR to RO #x80038000 -> traps EC=#x24 WnR=1 DFSC=#x0F!
    ;; EL1 logs fault and advances ELR_EL1 += 4 to skip this STR.
    (emit-imm32 10 +shm-va+)
    (emit-imm32 9 +bad-write+)
    (emit (a64-strw 9 10 0))                            ; <-- FAULTING INSTRUCTION
    (emit (a64-dsb-ish))

    ;; Verify #x80038000 still holds #x5A5A2970 unchanged
    (emit-imm32 10 +shm-va+)
    (emit (a64-ldrw 9 10 0))
    (emit (a64-strw 9 21 +rec-c0-shm-after+))

    ;; Step C: CreateTransferMemory(addr=#x80056000, size=#x1000, perm=3)
    (emit-imm32 0 +tmem-pa+)
    (emit-imm32 1 +tmem-size+)
    (emit-imm32 2 +perm-rw+)
    (emit (a64-svc +svc-create-tmem+))
    (emit (a64-strw 0 21 +rec-c0-tmem-cres+))
    (emit (a64-strw 1 21 +rec-c0-tmem-hdl+))
    (emit (a64-add-x-imm 22 1 0))                       ; X22 = tmem handle (preserved across SVCs)

    ;; MapTransferMemory(handle=W22, addr=#x8003A000, size=#x1000, perm=3)
    (emit (a64-add-x-imm 0 22 0))
    (emit-imm32 1 +tmem-va+)
    (emit-imm32 2 +tmem-size+)
    (emit-imm32 3 +perm-rw+)
    (emit (a64-svc +svc-map-tmem+))
    (emit (a64-strw 0 21 +rec-c0-tmem-mres+))

    ;; QueryMemory on #x8003A000 -> expect perm==3 (RW), state==13 (Transfer)
    (emit (a64-add-x-imm 0 21 +rec-c0-mi2+))
    (emit-imm32 1 0)
    (emit-imm32 2 +tmem-va+)
    (emit (a64-svc +svc-query-mem+))
    (emit (a64-strw 0 21 +rec-c0-q2-res+))

    ;; Write #x7E570297 to TransferMemory
    (emit-imm32 10 +tmem-va+)
    (emit-imm32 9 +tmem-pat+)
    (emit (a64-strw 9 10 0))
    (emit (a64-dsb-ish))

    ;; Publish ready flag & wake Cores 1..3 via SVC #0x19 SignalEvent (SGI #7)
    (emit-imm32 9 1)
    (emit (a64-strw 9 20 +mb-shm-ready+))
    (emit (a64-dsb-ish))
    (emit-imm32 0 +evt-handle+)
    (emit (a64-svc +svc-signal-evt+))

    ;; Step D: Wait until all 3 secondary cores finish reading before unmapping
    (let ((wait-sec *s297-emit-pc*))
      (emit (a64-ldrw 9 20 +mb-sec-verified+))
      (emit (a64-cmp-w-imm 9 3))
      (emit (a64-b-ne (ash (- wait-sec *s297-emit-pc*) -2))))
    (emit (a64-dsb-ish))

    ;; UnmapTransferMemory (SVC #0x52)
    (emit (a64-add-x-imm 0 22 0))
    (emit-imm32 1 +tmem-va+)
    (emit-imm32 2 +tmem-size+)
    (emit (a64-svc +svc-unmap-tmem+))
    (emit (a64-strw 0 21 +rec-c0-tmem-ures+))

    ;; UnmapSharedMemory (SVC #0x14)
    (emit-imm32 0 +shm-handle+)
    (emit-imm32 1 +shm-va+)
    (emit-imm32 2 +shm-size+)
    (emit (a64-svc +svc-unmap-shm+))
    (emit (a64-strw 0 21 +rec-c0-shm-u2-res+))

    ;; CloseHandle (SVC #0x16) on TransferMemory handle
    (emit (a64-add-x-imm 0 22 0))
    (emit (a64-svc +svc-close-hdl+))
    (emit (a64-strw 0 21 +rec-c0-tmem-clres+))

    ;; Mark Core 0 done and exit
    (emit-imm32 9 +done-magic+)
    (emit (a64-strw 9 21 +rec-done-magic+))
    (emit (a64-svc +svc-exit+))
    (emit (a64-b 0))

    ;; ------------------------------------------------------------
    ;; CORES 1..3: Wait via SGI #7, verify RO Shm + RW Tmem + ticks
    ;; ------------------------------------------------------------
    (patch32 b-sec (a64-b-ne (ash (- *s297-emit-pc* b-sec) -2))))
  (emit-imm32 0 +evt-handle+)
  (emit-imm32 1 1)                                      ; blocking wait (SGI #7 wakeup)
  (emit (a64-svc +svc-wait-sync+))
  (emit (a64-strw 0 21 +rec-sec-wait-res+))

  ;; Read both pages of RO SharedMemory
  (emit-imm32 10 +shm-va+)
  (emit (a64-ldrw 9 10 0))
  (emit (a64-strw 9 21 +rec-sec-shm-rd0+))
  (emit-imm32 10 (+ +shm-va+ +page-size+))
  (emit (a64-ldrw 9 10 0))
  (emit (a64-strw 9 21 +rec-sec-shm-rd1+))

  ;; Read TransferMemory
  (emit-imm32 10 +tmem-va+)
  (emit (a64-ldrw 9 10 0))
  (emit (a64-strw 9 21 +rec-sec-tmem-rd+))

  ;; Read monotonic CNTVCT_EL0 twice directly from EL0t (enabled by CNTKCTL_EL1=3)
  (emit (a64-mrs 3 3 14 0 2 22))                        ; X22 = t0
  (emit (a64-strw 22 21 +rec-sec-t0+))
  (emit (a64-nop))
  (emit (a64-nop))
  (emit (a64-mrs 3 3 14 0 2 23))                        ; X23 = t1
  (emit (a64-strw 23 21 +rec-sec-t1+))
  (emit (a64-cmp-x 23 22))
  (let ((b-bad-t *s297-emit-pc*)) (emit 0)
    (emit-imm32 9 1)
    (emit (a64-strw 9 21 +rec-sec-tick-ok+))
    (patch32 b-bad-t (a64-b-cc (ash (- *s297-emit-pc* b-bad-t) -2))))

  ;; Signal Core 0 that secondary core finished reading
  (emit-imm32 10 (+ +shared+ +mb-sec-verified+))
  (emit-atomic-inc 10 11 12)
  (emit (a64-dsb-ish))

  ;; Done magic = +done-magic+ | core_id
  (emit-imm32 9 +done-magic+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-strw 9 21 +rec-done-magic+))
  (emit (a64-svc +svc-exit+))
  (emit (a64-b 0)))

;; Stage 2c: 4-Core Horizon EL1 Kernel (Stage-1 MMU + GICv2 SGI #7 + SVCs + EC=#x24 DABT recovery)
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
  (emit (a64-msr 3 0 14 1 0 9))                         ; CNTKCTL_EL1 (EL0VCTEN | EL0PCTEN)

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

  ;; NS GICv2 per-core interface + SGI #7 priority (#x20)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +iprio-r1+)
  (emit (a64-strw 9 8 #x404))                           ; GICD_IPRIORITYR1: SGI #7 = #x20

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
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = EL0t, DAIF unmasked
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

  ;; ------------------------------------------------------------------
  ;; Current-EL SPx / Lower-EL IRQ Handler (VBAR_EL1 + #x280 / #x480)
  ;; Uses X25..X28 ONLY so EL0t / EL1 SVC registers are untouched!
  ;; ------------------------------------------------------------------
  (emit-at +el1-irq-spx+)
  (emit-imm32 25 +shared+)
  (emit-imm32 26 +gicc+)
  (emit (a64-ldrw 27 26 #x00C))                         ; W27 = GICC_IAR
  (emit-imm32 28 #x3FF)
  (emit (a64-and-x 28 27 28))                           ; W28 = INTID

  ;; SGI #7 (Event signal wakeup)
  (emit (a64-cmp-w-imm 28 +sgi-evt-sig+))
  (let ((b-not7 *s297-emit-pc*)) (emit 0)
    (emit (a64-strw 27 25 +mb-sgi7-last-iar+))
    (emit (a64-strw 27 26 #x010))                       ; GICC_EOIR = IAR
    (emit (a64-add-x-imm 26 25 +mb-sgi7-cnt+))
    (emit-atomic-inc 26 27 28)
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b-not7 (a64-b-ne (ash (- *s297-emit-pc* b-not7) -2))))

  ;; Ignore spurious GICv2 IAR (INTID = 1023 / #x3FF)
  (emit (a64-cmp-w-imm 28 #x3FF))
  (let ((b-unexp-irq *s297-emit-pc*)) (emit 0)
    (emit (a64-eret))
    (patch32 b-unexp-irq (a64-b-ne (ash (- +el1-unexp+ b-unexp-irq) -2))))

  ;; ------------------------------------------------------------------
  ;; Lower-EL Sync Handler (VBAR_EL1 + #x400)
  ;; Uses X9..X18 only; preserves EL0t X19..X23 across all SVCs/faults!
  ;; ------------------------------------------------------------------
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 14))                         ; X14 = ESR_EL1
  (emit (a64-lsr-x-imm 15 14 26))                       ; W15 = EC

  ;; Handle EC=#x24: Data Abort from lower EL (RO write permission fault recovery)
  (emit (a64-cmp-w-imm 15 #x24))
  (let ((b-not-dabt *s297-emit-pc*)) (emit 0)
    (emit-imm32 10 +shared+)
    (emit (a64-mrs 3 0 6 0 0 11))                       ; X11 = FAR_EL1
    (emit (a64-strw 11 10 +mb-ro-fault-far+))
    (emit (a64-strw 14 10 +mb-ro-fault-esr+))
    (emit-imm32 12 (+ +shared+ +mb-ro-fault-cnt+))
    (emit-atomic-inc 12 13 16)
    ;; Guard: only 1 expected RO fault
    (emit (a64-cmp-w-imm 13 1))
    (let ((b-double *s297-emit-pc*)) (emit 0)
      (emit (a64-mrs 3 0 4 0 1 11))                     ; ELR_EL1 += 4 (skip faulting STR)
      (emit (a64-add-x-imm 11 11 4))
      (emit (a64-msr 3 0 4 0 1 11))
      (emit (a64-isb))
      (emit (a64-eret))
      (patch32 b-double (a64-b-ne (ash (- +el1-unexp+ b-double) -2))))
    (patch32 b-not-dabt (a64-b-ne (ash (- *s297-emit-pc* b-not-dabt) -2))))

  ;; Otherwise must be EC=#x15 (SVC64)
  (emit (a64-cmp-w-imm 15 #x15))
  (let ((b-unexp *s297-emit-pc*)) (emit 0)
    (emit-imm32 15 #xFFFF)
    (emit (a64-and-x 15 14 15))                         ; W15 = imm16

    ;; SVC #0x10: GetCurrentProcessorNumber() -> X0 = core_id
    (emit (a64-cmp-w-imm 15 +svc-procnum+))
    (let ((b-next *s297-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-procnum-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit (a64-mrs 3 0 0 0 5 0))                      ; MPIDR_EL1
      (emit (a64-and-w-3 0 0))                          ; core_id = 0..3
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s297-emit-pc* b-next) -2))))

    ;; SVC #0x06: QueryMemory(out=X0, page_info=X1, addr=W2) -> X0=res, writes MemoryInfo[0..3]
    (emit (a64-cmp-w-imm 15 +svc-query-mem+))
    (let ((b-next *s297-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-query-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 10 +kdata+)
      ;; Check if addr == +shm-va+
      (emit-imm32 12 +shm-va+)
      (emit (a64-cmp-w 2 12))
      (let ((b-not-shm *s297-emit-pc*)) (emit 0)
        (emit (a64-strw 12 0 0))                        ; base = +shm-va+
        (emit-imm32 12 +shm-size+)
        (emit (a64-strw 12 0 4))                        ; size = #x2000
        (emit-imm32 12 +memstate-shared+)
        (emit (a64-strw 12 0 8))                        ; state = 6 (Shared)
        (emit (a64-ldrw 12 10 +k-shm-perm+))
        (emit (a64-strw 12 0 12))                       ; perm
        (emit-imm32 0 +res-ok+)
        (emit (a64-eret))
        (patch32 b-not-shm (a64-b-ne (ash (- *s297-emit-pc* b-not-shm) -2))))
      ;; Check if addr == +tmem-va+
      (emit-imm32 12 +tmem-va+)
      (emit (a64-cmp-w 2 12))
      (let ((b-bad *s297-emit-pc*)) (emit 0)
        (emit (a64-strw 12 0 0))                        ; base = +tmem-va+
        (emit-imm32 12 +tmem-size+)
        (emit (a64-strw 12 0 4))                        ; size = #x1000
        (emit-imm32 12 +memstate-transfer+)
        (emit (a64-strw 12 0 8))                        ; state = 13 (Transfer)
        (emit (a64-ldrw 12 10 +k-tmem-perm+))
        (emit (a64-strw 12 0 12))                       ; perm
        (emit-imm32 0 +res-ok+)
        (emit (a64-eret))
        (patch32 b-bad (a64-b-ne (ash (- *s297-emit-pc* b-bad) -2))))
      (emit-imm32 0 +res-inv-arg+)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s297-emit-pc* b-next) -2))))

    ;; SVC #0x13: MapSharedMemory(handle=W0, addr=W1, size=W2, perm=W3) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-map-shm+))
    (let ((b-next *s297-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-map-shm-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 12 +shm-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad1 *s297-emit-pc*)) (emit 0)
        (emit-imm32 12 +shm-va+)
        (emit (a64-cmp-w 1 12))
        (let ((b-bad2 *s297-emit-pc*)) (emit 0)
          (emit-imm32 12 +shm-size+)
          (emit (a64-cmp-w 2 12))
          (let ((b-bad3 *s297-emit-pc*)) (emit 0)
            ;; Select PTE attributes: RW=3 -> +pte-el0-rw+, RO=1 -> +pte-el0-ro+
            (emit (a64-cmp-w-imm 3 +perm-rw+))
            (let ((b-not-rw *s297-emit-pc*)) (emit 0)
              (emit-imm32 16 +pte-el0-rw+)
              (let ((b-do-map *s297-emit-pc*)) (emit 0)
                (patch32 b-not-rw (a64-b-ne (ash (- *s297-emit-pc* b-not-rw) -2)))
                (emit (a64-cmp-w-imm 3 +perm-ro+))
                (let ((b-bad4 *s297-emit-pc*)) (emit 0)
                  (emit-imm32 16 +pte-el0-ro+)
                  (patch32 b-do-map (a64-b (ash (- *s297-emit-pc* b-do-map) -2)))
                  ;; Map L3[#x38] = #x80054000 | W16, L3[#x39] = #x80055000 | W16
                  (emit-imm32 10 (+ +pt-l3-d0+ (* +shm-l3-idx+ 8)))
                  (emit-imm32 11 +shm-pa+)
                  (emit (a64-orr-x 11 11 16))
                  (emit (a64-strw 11 10 0))
                  (emit-imm32 12 0)
                  (emit (a64-strw 12 10 4))
                  (emit-imm32 13 (+ +shared+ +mb-shm-pte0+))
                  (emit (a64-strw 11 13 0))
                  (emit-imm32 11 (+ +shm-pa+ +page-size+))
                  (emit (a64-orr-x 11 11 16))
                  (emit (a64-strw 11 10 8))
                  (emit (a64-strw 12 10 12))
                  (emit-imm32 13 (+ +shared+ +mb-shm-pte1+))
                  (emit (a64-strw 11 13 0))
                  ;; DSB ISH + TLBI VAE1IS for both pages + DSB ISH + ISB
                  (emit (a64-dsb-ish))
                  (emit-imm32 11 (ash +shm-va+ -12))
                  (emit (a64-tlbi-vae1is 11))
                  (emit-imm32 11 (ash (+ +shm-va+ +page-size+) -12))
                  (emit (a64-tlbi-vae1is 11))
                  (emit (a64-dsb-ish))
                  (emit (a64-isb))
                  (emit-imm32 10 +kdata+)
                  (emit-imm32 11 1)
                  (emit (a64-strw 11 10 +k-shm-mapped+))
                  (emit (a64-strw 3 10 +k-shm-perm+))
                  (emit-imm32 0 +res-ok+)
                  (emit (a64-eret))
                  (patch32 b-bad1 (a64-b-ne (ash (- *s297-emit-pc* b-bad1) -2)))
                  (patch32 b-bad2 (a64-b-ne (ash (- *s297-emit-pc* b-bad2) -2)))
                  (patch32 b-bad3 (a64-b-ne (ash (- *s297-emit-pc* b-bad3) -2)))
                  (patch32 b-bad4 (a64-b-ne (ash (- *s297-emit-pc* b-bad4) -2)))
                  (emit-imm32 0 +res-inv-arg+)
                  (emit (a64-eret))))))))
      (patch32 b-next (a64-b-ne (ash (- *s297-emit-pc* b-next) -2))))

    ;; SVC #0x14: UnmapSharedMemory(handle=W0, addr=W1, size=W2) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-unmap-shm+))
    (let ((b-next *s297-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-unmap-shm-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 12 +shm-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad1 *s297-emit-pc*)) (emit 0)
        (emit-imm32 12 +shm-va+)
        (emit (a64-cmp-w 1 12))
        (let ((b-bad2 *s297-emit-pc*)) (emit 0)
          (emit-imm32 12 +shm-size+)
          (emit (a64-cmp-w 2 12))
          (let ((b-bad3 *s297-emit-pc*)) (emit 0)
            ;; Clear L3[#x38] = 0 and L3[#x39] = 0
            (emit-imm32 10 (+ +pt-l3-d0+ (* +shm-l3-idx+ 8)))
            (emit-imm32 11 0)
            (emit (a64-strw 11 10 0))
            (emit (a64-strw 11 10 4))
            (emit (a64-strw 11 10 8))
            (emit (a64-strw 11 10 12))
            ;; DSB ISH + TLBI VAE1IS for both pages + DSB ISH + ISB
            (emit (a64-dsb-ish))
            (emit-imm32 11 (ash +shm-va+ -12))
            (emit (a64-tlbi-vae1is 11))
            (emit-imm32 11 (ash (+ +shm-va+ +page-size+) -12))
            (emit (a64-tlbi-vae1is 11))
            (emit (a64-dsb-ish))
            (emit (a64-isb))
            ;; Verify both PTEs ORed == 0
            (emit (a64-ldrw 11 10 0))
            (emit (a64-ldrw 12 10 4))
            (emit (a64-orr-x 11 11 12))
            (emit (a64-ldrw 12 10 8))
            (emit (a64-orr-x 11 11 12))
            (emit (a64-ldrw 12 10 12))
            (emit (a64-orr-x 11 11 12))
            (emit-imm32 13 (+ +shared+ +mb-shm-unmap-or+))
            (emit (a64-strw 11 13 0))
            (emit-imm32 10 +kdata+)
            (emit-imm32 11 0)
            (emit (a64-strw 11 10 +k-shm-mapped+))
            (emit (a64-strw 11 10 +k-shm-perm+))
            (emit-imm32 0 +res-ok+)
            (emit (a64-eret))
            (patch32 b-bad1 (a64-b-ne (ash (- *s297-emit-pc* b-bad1) -2)))
            (patch32 b-bad2 (a64-b-ne (ash (- *s297-emit-pc* b-bad2) -2)))
            (patch32 b-bad3 (a64-b-ne (ash (- *s297-emit-pc* b-bad3) -2)))
            (emit-imm32 0 +res-inv-arg+)
            (emit (a64-eret)))))
      (patch32 b-next (a64-b-ne (ash (- *s297-emit-pc* b-next) -2))))

    ;; SVC #0x15: CreateTransferMemory(addr=W0, size=W1, perm=W2) -> X0=res, X1=handle
    (emit (a64-cmp-w-imm 15 +svc-create-tmem+))
    (let ((b-next *s297-emit-pc*)) (emit 0)
      (emit-imm32 12 +tmem-pa+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad1 *s297-emit-pc*)) (emit 0)
        (emit-imm32 12 +tmem-size+)
        (emit (a64-cmp-w 1 12))
        (let ((b-bad2 *s297-emit-pc*)) (emit 0)
          (emit (a64-cmp-w-imm 2 +perm-rw+))
          (let ((b-bad3 *s297-emit-pc*)) (emit 0)
            (emit-imm32 10 +kdata+)
            (emit-imm32 11 1)
            (emit (a64-strw 11 10 +k-tmem-created+))
            (emit-imm32 11 (+ +shared+ +mb-tmem-create+))
            (emit-atomic-inc 11 12 13)
            (emit-imm32 0 +res-ok+)
            (emit-imm32 1 +tmem-handle+)
            (emit (a64-eret))
            (patch32 b-bad1 (a64-b-ne (ash (- *s297-emit-pc* b-bad1) -2)))
            (patch32 b-bad2 (a64-b-ne (ash (- *s297-emit-pc* b-bad2) -2)))
            (patch32 b-bad3 (a64-b-ne (ash (- *s297-emit-pc* b-bad3) -2)))
            (emit-imm32 0 +res-inv-arg+)
            (emit-imm32 1 0)
            (emit (a64-eret)))))
      (patch32 b-next (a64-b-ne (ash (- *s297-emit-pc* b-next) -2))))

    ;; SVC #0x51: MapTransferMemory(handle=W0, addr=W1, size=W2, perm=W3) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-map-tmem+))
    (let ((b-next *s297-emit-pc*)) (emit 0)
      (emit-imm32 12 +tmem-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad1 *s297-emit-pc*)) (emit 0)
        (emit-imm32 12 +tmem-va+)
        (emit (a64-cmp-w 1 12))
        (let ((b-bad2 *s297-emit-pc*)) (emit 0)
          (emit-imm32 12 +tmem-size+)
          (emit (a64-cmp-w 2 12))
          (let ((b-bad3 *s297-emit-pc*)) (emit 0)
            (emit (a64-cmp-w-imm 3 +perm-rw+))
            (let ((b-bad4 *s297-emit-pc*)) (emit 0)
              (emit-imm32 10 (+ +pt-l3-d0+ (* +tmem-l3-idx+ 8)))
              (emit-imm32 11 (logior +tmem-pa+ +pte-el0-rw+))
              (emit (a64-strw 11 10 0))
              (emit-imm32 12 0)
              (emit (a64-strw 12 10 4))
              (emit-imm32 13 (+ +shared+ +mb-tmem-pte+))
              (emit (a64-strw 11 13 0))
              (emit (a64-dsb-ish))
              (emit-imm32 11 (ash +tmem-va+ -12))
              (emit (a64-tlbi-vae1is 11))
              (emit (a64-dsb-ish))
              (emit (a64-isb))
              (emit-imm32 10 +kdata+)
              (emit-imm32 11 1)
              (emit (a64-strw 11 10 +k-tmem-mapped+))
              (emit (a64-strw 3 10 +k-tmem-perm+))
              (emit-imm32 11 (+ +shared+ +mb-tmem-map+))
              (emit-atomic-inc 11 12 13)
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-bad1 (a64-b-ne (ash (- *s297-emit-pc* b-bad1) -2)))
              (patch32 b-bad2 (a64-b-ne (ash (- *s297-emit-pc* b-bad2) -2)))
              (patch32 b-bad3 (a64-b-ne (ash (- *s297-emit-pc* b-bad3) -2)))
              (patch32 b-bad4 (a64-b-ne (ash (- *s297-emit-pc* b-bad4) -2)))
              (emit-imm32 0 +res-inv-arg+)
              (emit (a64-eret))))))
      (patch32 b-next (a64-b-ne (ash (- *s297-emit-pc* b-next) -2))))

    ;; SVC #0x52: UnmapTransferMemory(handle=W0, addr=W1, size=W2) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-unmap-tmem+))
    (let ((b-next *s297-emit-pc*)) (emit 0)
      (emit-imm32 12 +tmem-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad1 *s297-emit-pc*)) (emit 0)
        (emit-imm32 12 +tmem-va+)
        (emit (a64-cmp-w 1 12))
        (let ((b-bad2 *s297-emit-pc*)) (emit 0)
          (emit-imm32 12 +tmem-size+)
          (emit (a64-cmp-w 2 12))
          (let ((b-bad3 *s297-emit-pc*)) (emit 0)
            (emit-imm32 10 (+ +pt-l3-d0+ (* +tmem-l3-idx+ 8)))
            (emit-imm32 11 0)
            (emit (a64-strw 11 10 0))
            (emit (a64-strw 11 10 4))
            (emit (a64-dsb-ish))
            (emit-imm32 11 (ash +tmem-va+ -12))
            (emit (a64-tlbi-vae1is 11))
            (emit (a64-dsb-ish))
            (emit (a64-isb))
            (emit (a64-ldrw 11 10 0))
            (emit (a64-ldrw 12 10 4))
            (emit (a64-orr-x 11 11 12))
            (emit-imm32 13 (+ +shared+ +mb-tmem-unmap-or+))
            (emit (a64-strw 11 13 0))
            (emit-imm32 10 +kdata+)
            (emit-imm32 11 0)
            (emit (a64-strw 11 10 +k-tmem-mapped+))
            (emit (a64-strw 11 10 +k-tmem-perm+))
            (emit-imm32 11 (+ +shared+ +mb-tmem-unmap+))
            (emit-atomic-inc 11 12 13)
            (emit-imm32 0 +res-ok+)
            (emit (a64-eret))
            (patch32 b-bad1 (a64-b-ne (ash (- *s297-emit-pc* b-bad1) -2)))
            (patch32 b-bad2 (a64-b-ne (ash (- *s297-emit-pc* b-bad2) -2)))
            (patch32 b-bad3 (a64-b-ne (ash (- *s297-emit-pc* b-bad3) -2)))
            (emit-imm32 0 +res-inv-arg+)
            (emit (a64-eret)))))
      (patch32 b-next (a64-b-ne (ash (- *s297-emit-pc* b-next) -2))))

    ;; SVC #0x16: CloseHandle(handle=W0) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-close-hdl+))
    (let ((b-next *s297-emit-pc*)) (emit 0)
      (emit-imm32 12 +tmem-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s297-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit-imm32 11 0)
        (emit (a64-strw 11 10 +k-tmem-created+))
        (emit-imm32 11 (+ +shared+ +mb-tmem-close+))
        (emit-atomic-inc 11 12 13)
        (emit-imm32 0 +res-ok+)
        (emit (a64-eret))
        (patch32 b-bad (a64-b-ne (ash (- *s297-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s297-emit-pc* b-next) -2))))

    ;; SVC #0x19: SignalEvent(handle=W0) -> X0=res (broadcasts SGI #7 to Cores 1..3)
    (emit (a64-cmp-w-imm 15 +svc-signal-evt+))
    (let ((b-next *s297-emit-pc*)) (emit 0)
      (emit-imm32 12 +evt-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s297-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit-imm32 11 1)
        (emit (a64-strw 11 10 +k-evt-sig+))
        (emit (a64-dsb-ish))
        ;; Broadcast SGI #7 to Cores 1..3
        (emit-imm32 11 +gicd+)
        (emit-imm32 12 +sgir-sec-7+)
        (emit (a64-strw 12 11 #xF00))
        (emit (a64-dsb-ish))
        (emit-imm32 0 +res-ok+)
        (emit (a64-eret))
        (patch32 b-bad (a64-b-ne (ash (- *s297-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s297-emit-pc* b-next) -2))))

    ;; SVC #0x18: WaitSynchronization(handle=W0, timeout=W1) -> X0=res, X1=idx
    (emit (a64-cmp-w-imm 15 +svc-wait-sync+))
    (let ((b-next *s297-emit-pc*)) (emit 0)
      (emit-imm32 12 +evt-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s297-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit (a64-cbnz-w 1 0))
        (let ((b-block (- *s297-emit-pc* 4)))
          (emit (a64-ldrw 12 10 +k-evt-sig+))
          (emit (a64-cbz-w 12 0))
          (let ((b-to (- *s297-emit-pc* 4)))
            (emit-imm32 0 +res-ok+)
            (emit-imm32 1 0)
            (emit (a64-eret))
            (patch32 b-to (a64-cbz-w 12 (ash (- *s297-emit-pc* b-to) -2)))
            (emit-imm32 0 +res-timed-out+)
            (emit-imm32 1 0)
            (emit (a64-eret)))
          ;; Blocking wait (Cores 1..3 wait for both evt.signaled and shm_ready via SGI #7)
          (patch32 b-block (a64-cbnz-w 1 (ash (- *s297-emit-pc* b-block) -2))))
        (emit (a64-mrs 3 0 4 0 1 17))                   ; save ELR_EL1
        (emit (a64-mrs 3 0 4 0 0 18))                   ; save SPSR_EL1
        (emit (a64-daifclr-irq))
        (emit-imm32 11 +shared+)
        (let ((wait-sig *s297-emit-pc*))
          (emit (a64-ldrw 12 11 +mb-shm-ready+))
          (emit (a64-cbz-w 12 0))
          (let ((b-sleep1 (- *s297-emit-pc* 4)))
            (emit (a64-ldrw 12 10 +k-evt-sig+))
            (emit (a64-cbnz-w 12 0))
            (let ((b-woke (- *s297-emit-pc* 4)))
              (patch32 b-sleep1 (a64-cbz-w 12 (ash (- *s297-emit-pc* b-sleep1) -2)))
              (emit (a64-wfi))
              (emit (a64-b (ash (- wait-sig *s297-emit-pc*) -2)))
              (patch32 b-woke (a64-cbnz-w 12 (ash (- *s297-emit-pc* b-woke) -2))))))
        (emit (a64-daifset-irq))
        (emit (a64-msr 3 0 4 0 1 17))                   ; restore ELR_EL1
        (emit (a64-msr 3 0 4 0 0 18))                   ; restore SPSR_EL1
        (emit (a64-dsb-ish))
        (emit-imm32 0 +res-ok+)
        (emit-imm32 1 0)
        (emit (a64-eret))
        (patch32 b-bad (a64-b-ne (ash (- *s297-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit-imm32 1 0)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s297-emit-pc* b-next) -2))))

    ;; SVC #0x07: ExitProcess
    (emit (a64-cmp-w-imm 15 +svc-exit+))
    (let ((b-unexp2 *s297-emit-pc*)) (emit 0)
      (emit-imm32 13 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit (a64-cmp-w-imm 14 4))
      (let ((b-not4 *s297-emit-pc*)) (emit 0)
        (emit-imm32 13 +pmc+)
        (emit-imm32 14 4)
        (emit (a64-strw 14 13 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 14 +done-mark+)
        (emit (a64-strw 14 13 #x060))                   ; PMC_SCRATCH4 = #xD2970000
        (emit-imm32 13 +shared+)
        (emit-imm32 14 1)
        (emit (a64-strw 14 13 +mb-done-flag+))
        (patch32 b-not4 (a64-b-ne (ash (- *s297-emit-pc* b-not4) -2))))
      (emit (a64-b 0))
      (patch32 b-unexp2 (a64-b-ne (ash (- +el1-unexp+ b-unexp2) -2))))
    (patch32 b-unexp (a64-b-ne (ash (- +el1-unexp+ b-unexp) -2)))))

(defun run-test ()
  (soc-reset)
  (dotimes (i 128) (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (i 256) (w32 (+ +res-base+ (* i 4)) 0))
  (dotimes (i 512) (w32 (+ +tls-base+ (* i 4)) 0))
  (dotimes (i 128) (w32 (+ +kdata+ (* i 4)) 0))
  (dotimes (i 2048) (w32 (+ +shm-pa+ (* i 4)) 0))
  (dotimes (i 1024) (w32 (+ +tmem-pa+ (* i 4)) 0))
  (build-page-tables)
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-el0-user)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 500000)

  (check "BPMP wrote boot seed, woke Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))

  (check "All 4 cores booted EL3 -> EL2h (CNTVOFF_EL2) -> EL1h with distinct TPIDRRO_EL0"
         (list (r32 (+ +shared+ +mb-el3-cur+ 0)) (r32 (+ +shared+ +mb-el3-cur+ 4))
               (r32 (+ +shared+ +mb-el3-cur+ 8)) (r32 (+ +shared+ +mb-el3-cur+ 12))
               (r32 (+ +shared+ +mb-el2-cur+ 0)) (r32 (+ +shared+ +mb-el2-cur+ 4))
               (r32 (+ +shared+ +mb-el2-cur+ 8)) (r32 (+ +shared+ +mb-el2-cur+ 12))
               (r32 (+ +shared+ +mb-el1-cur+ 0)) (r32 (+ +shared+ +mb-el1-cur+ 4))
               (r32 (+ +shared+ +mb-el1-cur+ 8)) (r32 (+ +shared+ +mb-el1-cur+ 12))
               (r32 (+ +shared+ +mb-el1-tls+ 0)) (r32 (+ +shared+ +mb-el1-tls+ 4))
               (r32 (+ +shared+ +mb-el1-tls+ 8)) (r32 (+ +shared+ +mb-el1-tls+ 12))
               (r32 (+ +shared+ +mb-cntvoff-exp+ 0)) (r32 (+ +shared+ +mb-cntvoff-exp+ 4))
               (r32 (+ +shared+ +mb-cntvoff-exp+ 8)) (r32 (+ +shared+ +mb-cntvoff-exp+ 12)))
         (list 12 12 12 12
               8 8 8 8
               4 4 4 4
               +tls-base+ (+ +tls-base+ #x200) (+ +tls-base+ #x400) (+ +tls-base+ #x600)
               #x1000 #x2000 #x3000 #x4000))

  (let ((r0 +res-base+)
        (r1 (+ +res-base+ #x100))
        (r2 (+ +res-base+ #x200))
        (r3 (+ +res-base+ #x300)))
    (check "SharedMemory RW->RO enforcement, QueryMemory (state=6, perm=1), live EL0t DABT EC=#x24 DFSC=#x0F recovery"
           (list (r32 (+ r0 +rec-c0-shm-rw-res+))
                 (r32 (+ r0 +rec-c0-shm-u1-res+))
                 (r32 (+ r0 +rec-c0-shm-ro-res+))
                 (r32 (+ r0 +rec-c0-q1-res+))
                 (r32 (+ r0 +rec-c0-mi1+ 0))
                 (r32 (+ r0 +rec-c0-mi1+ 4))
                 (r32 (+ r0 +rec-c0-mi1+ 8))
                 (r32 (+ r0 +rec-c0-mi1+ 12))
                 (r32 (+ r0 +rec-c0-shm-rd0+))
                 (r32 (+ r0 +rec-c0-shm-rd1+))
                 (r32 (+ r0 +rec-c0-shm-after+))
                 (r32 (+ +shared+ +mb-ro-fault-cnt+))
                 (r32 (+ +shared+ +mb-ro-fault-far+))
                 (r32 (+ +shared+ +mb-ro-fault-esr+))
                 (r32 (+ +shared+ +mb-shm-pte0+))
                 (r32 (+ +shared+ +mb-shm-pte1+))
                 (r32 (+ +shared+ +mb-map-shm-cnt+))
                 (r32 (+ +shared+ +mb-unmap-shm-cnt+)))
           (list +res-ok+ +res-ok+ +res-ok+ +res-ok+
                 +shm-va+ +shm-size+ +memstate-shared+ +perm-ro+
                 +shm-pat0+ +shm-pat1+ +shm-pat0+
                 1 +shm-va+ +esr-dabt-ro-wr+
                 (logior +shm-pa+ +pte-el0-ro+)
                 (logior (+ +shm-pa+ +page-size+) +pte-el0-ro+)
                 2 2))

    (check "TransferMemory Create/Map/QueryMemory (state=13, perm=3), 4-core SGI #7 verify, unmap/close PTE teardown"
           (list (r32 (+ r0 +rec-c0-tmem-cres+))
                 (r32 (+ r0 +rec-c0-tmem-hdl+))
                 (r32 (+ r0 +rec-c0-tmem-mres+))
                 (r32 (+ r0 +rec-c0-q2-res+))
                 (r32 (+ r0 +rec-c0-mi2+ 0))
                 (r32 (+ r0 +rec-c0-mi2+ 4))
                 (r32 (+ r0 +rec-c0-mi2+ 8))
                 (r32 (+ r0 +rec-c0-mi2+ 12))
                 (r32 (+ r0 +rec-c0-tmem-ures+))
                 (r32 (+ r0 +rec-c0-shm-u2-res+))
                 (r32 (+ r0 +rec-c0-tmem-clres+))
                 (r32 (+ +shared+ +mb-query-cnt+))
                 (r32 (+ +shared+ +mb-tmem-create+))
                 (r32 (+ +shared+ +mb-tmem-map+))
                 (r32 (+ +shared+ +mb-tmem-unmap+))
                 (r32 (+ +shared+ +mb-tmem-close+))
                 (r32 (+ +shared+ +mb-tmem-pte+))
                 (r32 (+ +shared+ +mb-tmem-unmap-or+))
                 (r32 (+ +shared+ +mb-shm-unmap-or+))
                 (r32 (+ +pt-l3-d0+ (* #x38 8)))
                 (r32 (+ +pt-l3-d0+ (* #x39 8)))
                 (r32 (+ +pt-l3-d0+ (* #x3A 8)))
                 (r32 (+ r1 +rec-sec-wait-res+)) (r32 (+ r2 +rec-sec-wait-res+)) (r32 (+ r3 +rec-sec-wait-res+))
                 (r32 (+ r1 +rec-sec-shm-rd0+)) (r32 (+ r2 +rec-sec-shm-rd0+)) (r32 (+ r3 +rec-sec-shm-rd0+))
                 (r32 (+ r1 +rec-sec-shm-rd1+)) (r32 (+ r2 +rec-sec-shm-rd1+)) (r32 (+ r3 +rec-sec-shm-rd1+))
                 (r32 (+ r1 +rec-sec-tmem-rd+)) (r32 (+ r2 +rec-sec-tmem-rd+)) (r32 (+ r3 +rec-sec-tmem-rd+))
                 (r32 (+ r1 +rec-sec-tick-ok+)) (r32 (+ r2 +rec-sec-tick-ok+)) (r32 (+ r3 +rec-sec-tick-ok+))
                 (>= (r32 (+ +shared+ +mb-sgi7-cnt+)) 1)
                 (r32 (+ +shared+ +mb-sec-verified+))
                 (r32 (+ r0 +rec-procnum-ok+)) (r32 (+ r1 +rec-procnum-ok+))
                 (r32 (+ r2 +rec-procnum-ok+)) (r32 (+ r3 +rec-procnum-ok+))
                 (r32 (+ r0 +rec-done-magic+)) (r32 (+ r1 +rec-done-magic+))
                 (r32 (+ r2 +rec-done-magic+)) (r32 (+ r3 +rec-done-magic+)))
           (list +res-ok+ +tmem-handle+ +res-ok+ +res-ok+
                 +tmem-va+ +tmem-size+ +memstate-transfer+ +perm-rw+
                 +res-ok+ +res-ok+ +res-ok+
                 2 1 1 1 1
                 (logior +tmem-pa+ +pte-el0-rw+)
                 0 0 0 0 0
                 +res-ok+ +res-ok+ +res-ok+
                 +shm-pat0+ +shm-pat0+ +shm-pat0+
                 +shm-pat1+ +shm-pat1+ +shm-pat1+
                 +tmem-pat+ +tmem-pat+ +tmem-pat+
                 1 1 1
                 t 3
                 1 1 1 1
                 +done-magic+ (logior +done-magic+ 1)
                 (logior +done-magic+ 2) (logior +done-magic+ 3))))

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

  (when (zerop *s297-fails*)
    (format t "nx_coldboot_smp4_horizon_shm_ro_fault_querymem_tmem_slice297: all passed~%")))

(run-test)
