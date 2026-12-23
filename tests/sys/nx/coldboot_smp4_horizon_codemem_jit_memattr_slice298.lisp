;;;; Phase 2 Switch/NX LLE -- Slice 298:
;;;; 4-Core Horizon CodeMemory (SVC #0x4B CreateCodeMemory / SVC #0x4C ControlCodeMemory)
;;;; MapOwner RW + MapSlave RX (same PA) + Live 4-Core BLR JIT Execution +
;;;; SVC #0x03 SetMemoryAttribute + SVC #0x06 QueryMemory:
;;;;   1) BPMP ARM7TDMI writes boot seed to PMC_SCRATCH0, powers CRAIL/C0NC/CE0,
;;;;      releases CCPLEX Core 0, and halts in FLOW_CTLR.
;;;;   2) All 4 CCPLEX cores boot EL3 -> NS EL2h (distinct CNTVOFF_EL2) -> NS EL1h
;;;;      (Stage-1 MMU + CNTKCTL_EL1=3 + distinct TPIDRRO_EL0) -> EL0t.
;;;;   3) Core 0 creates CodeMemory #x00090001 backed by PA #x80056000 (1 page,
;;;;      SVC #0x4B), maps Owner RW (op=0, perm=3, AP=01, UXN=1) at #x8003B000
;;;;      (SVC #0x4C + TLBI VAE1IS), writes a live 3-instruction AArch64 JIT
;;;;      function (ADD W0, W0, W1; ADD W0, W0, #0x100; RET) into #x8003B000.
;;;;   4) Core 0 maps Slave RX (op=1, perm=5, AP=11, UXN=0) at #x8003C000 pointing
;;;;      to the same PA #x80056000 (SVC #0x4C + IC IALLU + TLBI VAE1IS).
;;;;   5) Core 0 queries #x8003C000 (SVC #0x06 QueryMemory) -> state=19 (CodeOut),
;;;;      attr=0, perm=5 (RX).
;;;;   6) Core 0 wakes Cores 1..3 via SGI #7 (SVC #0x19 SignalEvent). All 4 cores
;;;;      execute live BLR to #x8003C000 with W0=#x1000+core_id, W1=#x0298 and
;;;;      verify exact return values (#x1398..#x139B) + monotonic CNTVCT_EL0.
;;;;   7) Core 0 unmaps Slave (op=3) and Owner (op=2) via SVC #0x4C and closes
;;;;      #x00090001 (SVC #0x16), verifying L3[#x3B]/L3[#x3C] PTEs == 0.
;;;;   8) Core 0 sets IsUncached (mask=8, attr=8) on heap page #x80030000 via
;;;;      SVC #0x03 SetMemoryAttribute, verifies negative unaligned addr returns
;;;;      #xE001, and queries #x80030000 -> state=5, attr=8, perm=3.
;;;;   9) All 4 cores exit via SVC #0x07 ExitProcess; PMC_SCRATCH3=4,
;;;;      PMC_SCRATCH4=#xD2980000, zero unexpected faults, *soc-unmapped* == 0.

(defpackage :test-nx-smp4-horizon-codemem-jit-memattr-slice298
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-horizon-codemem-jit-memattr-slice298)

(defvar *s298-fails* 0)
(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn
        (incf *s298-fails*)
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
(defconstant +el1-sync-el0t+ #x80014800) ; VBAR_EL1 + #x400 (SVC from EL0t)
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

;; Heap & dynamic CodeMemory VA windows in d0
(defconstant +heap-va+         #x80030000) ; L3[#x30] mapped EL0 RW
(defconstant +heap-bad-va+     #x80030123) ; unaligned negative test addr
(defconstant +cmem-own-va+     #x8003B000) ; L3[#x3B] starts unmapped = 0 (Owner RW UXN=1)
(defconstant +cmem-own-l3-idx+ #x3B)
(defconstant +cmem-slv-va+     #x8003C000) ; L3[#x3C] starts unmapped = 0 (Slave RX UXN=0)
(defconstant +cmem-slv-l3-idx+ #x3C)
(defconstant +kdata+           #x80040000) ; L3[#x40] AP=00 (EL1-only RW)
(defconstant +cmem-pa+         #x80056000) ; 1 x 4 KiB backing page for both aliases

;; Stage-1 PTE descriptors
(defconstant +pte-table+     #x003)
(defconstant +pte-el1-rw+    #x703)       ; Normal WB, AP=00 (EL1 RW)
(defconstant +pte-el0-rw+    #x743)       ; Normal WB, AP=01 (EL1/EL0 RW)
(defconstant +pte-el0-ro+    #x7C3)       ; Normal WB, AP=11 (EL1/EL0 RO)
(defconstant +pte-el1-dev+   #x707)       ; Device-nGnRnE, AP=00
(defconstant +pte-uxn-hi+    #x00400000)  ; Bit 54 (UXN) in high 32-bit word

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

(defconstant +boot-seed+     #xB2980004)
(defconstant +done-mark+     #xD2980000)
(defconstant +done-magic+    #x4A495400) ; "JIT\0"
(defconstant +res-ok+        #x0000)
(defconstant +res-inv-arg+   #xE001)
(defconstant +res-inv-hdl+   #xE401)
(defconstant +res-timed-out+ #xEA01)

;; Horizon memory states, attributes, permissions
(defconstant +memstate-normal+   5)
(defconstant +memstate-codeout+  19)
(defconstant +attr-uncached+     8)
(defconstant +perm-rw+           3)
(defconstant +perm-rx+           5)

;; Handles & JIT parameters
(defconstant +evt-handle+    #x00070001)
(defconstant +cmem-handle+   #x00090001)
(defconstant +page-size+     #x1000)
(defconstant +jit-arg0-base+ #x1000)
(defconstant +jit-arg1+      #x0298)
(defconstant +jit-ret-base+  #x1398) ; (#x1000 + core_id) + #x0298 + #x0100

;; ControlCodeMemory operations
(defconstant +cmem-op-map-owner+   0)
(defconstant +cmem-op-map-slave+   1)
(defconstant +cmem-op-unmap-owner+ 2)
(defconstant +cmem-op-unmap-slave+ 3)

;; Live 3-instruction AArch64 JIT payload
(defconstant +jit-insn0+ #x0B010000) ; ADD W0, W0, W1
(defconstant +jit-insn1+ #x11040000) ; ADD W0, W0, #0x100
(defconstant +jit-insn2+ #xD65F03C0) ; RET

;; Horizon SVCs
(defconstant +svc-set-mem-attr+ #x03)
(defconstant +svc-query-mem+    #x06)
(defconstant +svc-exit+         #x07)
(defconstant +svc-procnum+      #x10)
(defconstant +svc-close-hdl+    #x16)
(defconstant +svc-wait-sync+    #x18)
(defconstant +svc-signal-evt+   #x19)
(defconstant +svc-create-cmem+  #x4B)
(defconstant +svc-ctrl-cmem+    #x4C)

;; EL1-private kernel table (+kdata+)
(defconstant +k-evt-sig+       #x00)
(defconstant +k-cmem-created+  #x04)
(defconstant +k-cmem-own-map+  #x08)
(defconstant +k-cmem-slv-map+  #x0C)
(defconstant +k-cmem-slv-perm+ #x10)
(defconstant +k-heap-attr+     #x14)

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
(defconstant +mb-jit-ready+     #x070)
(defconstant +mb-sec-verified+  #x074)
(defconstant +mb-cmem-create+   #x078)
(defconstant +mb-cmem-ctrl+     #x07C)
(defconstant +mb-cmem-close+    #x080)
(defconstant +mb-cmem-own-pte+  #x084)
(defconstant +mb-cmem-own-hi+   #x088)
(defconstant +mb-cmem-slv-pte+  #x08C)
(defconstant +mb-cmem-slv-hi+   #x090)
(defconstant +mb-cmem-unmap-or+ #x094)
(defconstant +mb-query-cnt+     #x098)
(defconstant +mb-memattr-cnt+   #x09C)

;; Per-core EL0t result record (+res-base+ + core_id * #x100)
(defconstant +rec-procnum+        #x00)
(defconstant +rec-procnum-ok+     #x04)
(defconstant +rec-done-magic+     #x08)
(defconstant +rec-jit-ret+        #x0C)
;; Core 0 fields
(defconstant +rec-c0-cmem-cres+   #x10)
(defconstant +rec-c0-cmem-hdl+    #x14)
(defconstant +rec-c0-own-mres+    #x18)
(defconstant +rec-c0-slv-mres+    #x1C)
(defconstant +rec-c0-q1-res+      #x20)
(defconstant +rec-c0-slv-ures+    #x24)
(defconstant +rec-c0-own-ures+    #x28)
(defconstant +rec-c0-clres+       #x2C)
(defconstant +rec-c0-attr-ok-res+ #x30)
(defconstant +rec-c0-attr-bad-r+  #x34)
(defconstant +rec-c0-q2-res+      #x38)
;; MemoryInfo output buffers in res[0] (5 words: base, size, state, attr, perm)
(defconstant +rec-c0-mi1+         #x80)
(defconstant +rec-c0-mi2+         #xA0)
;; Cores 1..3 fields
(defconstant +rec-sec-wait-res+   #x10)
(defconstant +rec-sec-t0+         #x14)
(defconstant +rec-sec-t1+         #x18)
(defconstant +rec-sec-tick-ok+    #x1C)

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
(defun a64-ic-iallu ()            #xD508751F) ; IC IALLU
(defun a64-tlbi-vmalle1 ()        #xD508871F)
(defun a64-tlbi-vae1is (rt)       (logior #xD5088320 (logand rt 31)))
(defun a64-blr (rn)               (logior #xD63F0000 (ash (logand rn 31) 5)))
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
(defun a64-and-w-fff (rd rn)      (logior #x12002C00 (ash rn 5) rd)) ; AND Wd, Wn, #0xFFF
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
(defvar *s298-emit-pc* 0)
(defun emit-at (addr) (setq *s298-emit-pc* addr))
(defun patch32 (addr insn) (w32 addr insn))
(defun emit (insn)
  (w32 *s298-emit-pc* insn)
  (incf *s298-emit-pc* 4))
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
  (let ((loop *s298-emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop *s298-emit-pc*) -2)))))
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

;; Shared Stage-1 4 KiB identity page tables (verbatim from slice297 + heap & cmem windows)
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
  ;; User RW pages in d0: +shared+, +tls-base+, and heap #x80030000 (+kdata+ at #x40 stays EL1-only!)
  (w64 (+ +pt-l3-d0+ (* #x20 8)) (logior +shared+ +pte-el0-rw+))
  (w64 (+ +pt-l3-d0+ (* #x21 8)) (logior +tls-base+ +pte-el0-rw+))
  (w64 (+ +pt-l3-d0+ (* #x30 8)) (logior +heap-va+ +pte-el0-rw+))
  ;; Dynamic CodeMemory Owner (#x8003B000) and Slave (#x8003C000) start unmapped!
  (w64 (+ +pt-l3-d0+ (* #x3B 8)) 0)
  (w64 (+ +pt-l3-d0+ (* #x3C 8)) 0))

;; Stage 1: BPMP ARM7TDMI wakes CCPLEX Core 0 and halts (verbatim from slice297)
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

;; Stage 2a: 4-Core EL3 (verbatim from slice297)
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
  (let ((b-sec *s298-emit-pc*))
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
    (patch32 b-sec (a64-b-ne (ash (- *s298-emit-pc* b-sec) -2))))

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

;; Stage 2b: 4-Core NS EL2 -> NS EL1h (verbatim from slice297)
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
;; Uses X19..X23 ONLY across SVCs and BLR (X25..X28 reserved for IRQ handler).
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
  (let ((b-bad *s298-emit-pc*)) (emit 0)
    (emit-imm32 9 1)
    (emit (a64-strw 9 21 +rec-procnum-ok+))
    (patch32 b-bad (a64-b-ne (ash (- *s298-emit-pc* b-bad) -2))))

  ;; Split Core 0 vs Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *s298-emit-pc*)) (emit 0)

    ;; ------------------------------------------------------------
    ;; CORE 0: CodeMemory Create/MapOwner RW/Write JIT/MapSlave RX
    ;;         -> QueryMemory -> Wake -> Live BLR -> Wait -> Unmap/Close
    ;;         -> SetMemoryAttribute (pos+neg) -> QueryMemory
    ;; ------------------------------------------------------------
    ;; Step A: CreateCodeMemory(src_addr=#x80056000, size=#x1000)
    (emit-imm32 0 +cmem-pa+)
    (emit-imm32 1 +page-size+)
    (emit (a64-svc +svc-create-cmem+))
    (emit (a64-strw 0 21 +rec-c0-cmem-cres+))
    (emit (a64-strw 1 21 +rec-c0-cmem-hdl+))
    (emit (a64-add-x-imm 22 1 0))                       ; X22 = cmem handle

    ;; MapOwner RW (op=0, addr=#x8003B000, size=#x1000, perm=3)
    (emit (a64-add-x-imm 0 22 0))
    (emit-imm32 1 +cmem-op-map-owner+)
    (emit-imm32 2 +cmem-own-va+)
    (emit-imm32 3 +page-size+)
    (emit-imm32 4 +perm-rw+)
    (emit (a64-svc +svc-ctrl-cmem+))
    (emit (a64-strw 0 21 +rec-c0-own-mres+))

    ;; Write live 3-instruction AArch64 JIT payload to Owner RW window #x8003B000
    (emit-imm32 10 +cmem-own-va+)
    (emit-imm32 9 +jit-insn0+)
    (emit (a64-strw 9 10 0))
    (emit-imm32 9 +jit-insn1+)
    (emit (a64-strw 9 10 4))
    (emit-imm32 9 +jit-insn2+)
    (emit (a64-strw 9 10 8))
    (emit (a64-dsb-ish))

    ;; MapSlave RX (op=1, addr=#x8003C000, size=#x1000, perm=5) pointing to SAME PA
    (emit (a64-add-x-imm 0 22 0))
    (emit-imm32 1 +cmem-op-map-slave+)
    (emit-imm32 2 +cmem-slv-va+)
    (emit-imm32 3 +page-size+)
    (emit-imm32 4 +perm-rx+)
    (emit (a64-svc +svc-ctrl-cmem+))
    (emit (a64-strw 0 21 +rec-c0-slv-mres+))

    ;; QueryMemory #1 on #x8003C000 -> expect state=19 (CodeOut), attr=0, perm=5 (RX)
    (emit (a64-add-x-imm 0 21 +rec-c0-mi1+))
    (emit-imm32 1 0)
    (emit-imm32 2 +cmem-slv-va+)
    (emit (a64-svc +svc-query-mem+))
    (emit (a64-strw 0 21 +rec-c0-q1-res+))

    ;; Publish ready flag & wake Cores 1..3 via SVC #0x19 SignalEvent (SGI #7)
    (emit-imm32 9 1)
    (emit (a64-strw 9 20 +mb-jit-ready+))
    (emit (a64-dsb-ish))
    (emit-imm32 0 +evt-handle+)
    (emit (a64-svc +svc-signal-evt+))

    ;; Core 0 executes live BLR to Slave RX JIT page #x8003C000
    (emit-imm32 0 +jit-arg0-base+)                      ; W0 = #x1000 + 0
    (emit-imm32 1 +jit-arg1+)                           ; W1 = #x0298
    (emit-imm32 10 +cmem-slv-va+)
    (emit (a64-blr 10))
    (emit (a64-strw 0 21 +rec-jit-ret+))

    ;; Wait for Cores 1..3 to finish executing JIT + verifying ticks before unmapping
    (let ((wait-sec *s298-emit-pc*))
      (emit (a64-ldrw 9 20 +mb-sec-verified+))
      (emit (a64-cmp-w-imm 9 3))
      (emit (a64-b-ne (ash (- wait-sec *s298-emit-pc*) -2))))
    (emit (a64-dsb-ish))

    ;; UnmapSlave (op=3, addr=#x8003C000, size=#x1000, perm=0)
    (emit (a64-add-x-imm 0 22 0))
    (emit-imm32 1 +cmem-op-unmap-slave+)
    (emit-imm32 2 +cmem-slv-va+)
    (emit-imm32 3 +page-size+)
    (emit-imm32 4 0)
    (emit (a64-svc +svc-ctrl-cmem+))
    (emit (a64-strw 0 21 +rec-c0-slv-ures+))

    ;; UnmapOwner (op=2, addr=#x8003B000, size=#x1000, perm=0)
    (emit (a64-add-x-imm 0 22 0))
    (emit-imm32 1 +cmem-op-unmap-owner+)
    (emit-imm32 2 +cmem-own-va+)
    (emit-imm32 3 +page-size+)
    (emit-imm32 4 0)
    (emit (a64-svc +svc-ctrl-cmem+))
    (emit (a64-strw 0 21 +rec-c0-own-ures+))

    ;; CloseHandle (SVC #0x16) on CodeMemory handle #x00090001
    (emit (a64-add-x-imm 0 22 0))
    (emit (a64-svc +svc-close-hdl+))
    (emit (a64-strw 0 21 +rec-c0-clres+))

    ;; Step B: SetMemoryAttribute (positive: aligned #x80030000, mask=8, attr=8)
    (emit-imm32 0 +heap-va+)
    (emit-imm32 1 +page-size+)
    (emit-imm32 2 +attr-uncached+)
    (emit-imm32 3 +attr-uncached+)
    (emit (a64-svc +svc-set-mem-attr+))
    (emit (a64-strw 0 21 +rec-c0-attr-ok-res+))

    ;; SetMemoryAttribute (negative: unaligned #x80030123 -> expect #xE001)
    (emit-imm32 0 +heap-bad-va+)
    (emit-imm32 1 +page-size+)
    (emit-imm32 2 +attr-uncached+)
    (emit-imm32 3 +attr-uncached+)
    (emit (a64-svc +svc-set-mem-attr+))
    (emit (a64-strw 0 21 +rec-c0-attr-bad-r+))

    ;; QueryMemory #2 on #x80030000 -> expect state=5 (Normal), attr=8, perm=3 (RW)
    (emit (a64-add-x-imm 0 21 +rec-c0-mi2+))
    (emit-imm32 1 0)
    (emit-imm32 2 +heap-va+)
    (emit (a64-svc +svc-query-mem+))
    (emit (a64-strw 0 21 +rec-c0-q2-res+))

    ;; Mark Core 0 done and exit
    (emit-imm32 9 +done-magic+)
    (emit (a64-strw 9 21 +rec-done-magic+))
    (emit (a64-svc +svc-exit+))
    (emit (a64-b 0))

    ;; ------------------------------------------------------------
    ;; CORES 1..3: Wait via SGI #7, execute live BLR JIT, verify ticks
    ;; ------------------------------------------------------------
    (patch32 b-sec (a64-b-ne (ash (- *s298-emit-pc* b-sec) -2))))
  (emit-imm32 0 +evt-handle+)
  (emit-imm32 1 1)                                      ; blocking wait (SGI #7 wakeup)
  (emit (a64-svc +svc-wait-sync+))
  (emit (a64-strw 0 21 +rec-sec-wait-res+))

  ;; Execute live BLR to Slave RX JIT page #x8003C000
  (emit-imm32 0 +jit-arg0-base+)
  (emit (a64-add-x-lsl 0 0 19 0))                       ; W0 = #x1000 + core_id
  (emit-imm32 1 +jit-arg1+)                             ; W1 = #x0298
  (emit-imm32 10 +cmem-slv-va+)
  (emit (a64-blr 10))
  (emit (a64-strw 0 21 +rec-jit-ret+))

  ;; Read monotonic CNTVCT_EL0 twice directly from EL0t (enabled by CNTKCTL_EL1=3)
  (emit (a64-mrs 3 3 14 0 2 22))                        ; X22 = t0
  (emit (a64-strw 22 21 +rec-sec-t0+))
  (emit (a64-nop))
  (emit (a64-nop))
  (emit (a64-mrs 3 3 14 0 2 23))                        ; X23 = t1
  (emit (a64-strw 23 21 +rec-sec-t1+))
  (emit (a64-cmp-x 23 22))
  (let ((b-bad-t *s298-emit-pc*)) (emit 0)
    (emit-imm32 9 1)
    (emit (a64-strw 9 21 +rec-sec-tick-ok+))
    (patch32 b-bad-t (a64-b-cc (ash (- *s298-emit-pc* b-bad-t) -2))))

  ;; Signal Core 0 that secondary core finished JIT execution
  (emit-imm32 10 (+ +shared+ +mb-sec-verified+))
  (emit-atomic-inc 10 11 12)
  (emit (a64-dsb-ish))

  ;; Done magic = +done-magic+ | core_id
  (emit-imm32 9 +done-magic+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-strw 9 21 +rec-done-magic+))
  (emit (a64-svc +svc-exit+))
  (emit (a64-b 0)))

;; Stage 2c: 4-Core Horizon EL1 Kernel (Stage-1 MMU + GICv2 SGI #7 + CodeMemory/MemAttr SVCs)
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
  (let ((b-not7 *s298-emit-pc*)) (emit 0)
    (emit (a64-strw 27 25 +mb-sgi7-last-iar+))
    (emit (a64-strw 27 26 #x010))                       ; GICC_EOIR = IAR
    (emit (a64-add-x-imm 26 25 +mb-sgi7-cnt+))
    (emit-atomic-inc 26 27 28)
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b-not7 (a64-b-ne (ash (- *s298-emit-pc* b-not7) -2))))

  ;; Ignore spurious GICv2 IAR (INTID = 1023 / #x3FF)
  (emit (a64-cmp-w-imm 28 #x3FF))
  (let ((b-unexp-irq *s298-emit-pc*)) (emit 0)
    (emit (a64-eret))
    (patch32 b-unexp-irq (a64-b-ne (ash (- +el1-unexp+ b-unexp-irq) -2))))

  ;; ------------------------------------------------------------------
  ;; Lower-EL Sync Handler (VBAR_EL1 + #x400)
  ;; Uses X9..X18 only; preserves EL0t X19..X23 across all SVCs!
  ;; ------------------------------------------------------------------
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 14))                         ; X14 = ESR_EL1
  (emit (a64-lsr-x-imm 15 14 26))                       ; W15 = EC
  (emit (a64-cmp-w-imm 15 #x15))                        ; Must be SVC64
  (let ((b-unexp *s298-emit-pc*)) (emit 0)
    (emit-imm32 15 #xFFFF)
    (emit (a64-and-x 15 14 15))                         ; W15 = imm16

    ;; SVC #0x10: GetCurrentProcessorNumber() -> X0 = core_id
    (emit (a64-cmp-w-imm 15 +svc-procnum+))
    (let ((b-next *s298-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-procnum-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit (a64-mrs 3 0 0 0 5 0))                      ; MPIDR_EL1
      (emit (a64-and-w-3 0 0))                          ; core_id = 0..3
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s298-emit-pc* b-next) -2))))

    ;; SVC #0x03: SetMemoryAttribute(addr=W0, size=W1, mask=W2, attr=W3) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-set-mem-attr+))
    (let ((b-next *s298-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-memattr-cnt+))
      (emit-atomic-inc 11 12 13)
      ;; Verify 4 KiB page alignment on addr and size
      (emit (a64-and-w-fff 12 0))
      (emit (a64-cbnz-w 12 0))
      (let ((b-bad1 (- *s298-emit-pc* 4)))
        (emit (a64-and-w-fff 12 1))
        (emit (a64-cbnz-w 12 0))
        (let ((b-bad2 (- *s298-emit-pc* 4)))
          (emit-imm32 12 +heap-va+)
          (emit (a64-cmp-w 0 12))
          (let ((b-bad3 *s298-emit-pc*)) (emit 0)
            (emit-imm32 12 +page-size+)
            (emit (a64-cmp-w 1 12))
            (let ((b-bad4 *s298-emit-pc*)) (emit 0)
              (emit-imm32 10 +kdata+)
              (emit (a64-and-x 11 3 2))                 ; attr & mask
              (emit (a64-strw 11 10 +k-heap-attr+))
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-bad1 (a64-cbnz-w 12 (ash (- *s298-emit-pc* b-bad1) -2)))
              (patch32 b-bad2 (a64-cbnz-w 12 (ash (- *s298-emit-pc* b-bad2) -2)))
              (patch32 b-bad3 (a64-b-ne (ash (- *s298-emit-pc* b-bad3) -2)))
              (patch32 b-bad4 (a64-b-ne (ash (- *s298-emit-pc* b-bad4) -2)))
              (emit-imm32 0 +res-inv-arg+)
              (emit (a64-eret))))))
      (patch32 b-next (a64-b-ne (ash (- *s298-emit-pc* b-next) -2))))

    ;; SVC #0x06: QueryMemory(out=X0, page_info=X1, addr=W2) -> X0=res
    ;; Writes 5 words to *out: base, size, state, attr, perm
    (emit (a64-cmp-w-imm 15 +svc-query-mem+))
    (let ((b-next *s298-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-query-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 10 +kdata+)
      ;; Check +cmem-slv-va+ (#x8003C000) -> state=19 (CodeOut), attr=0, perm=5 (RX)
      (emit-imm32 12 +cmem-slv-va+)
      (emit (a64-cmp-w 2 12))
      (let ((b-not-slv *s298-emit-pc*)) (emit 0)
        (emit (a64-strw 12 0 0))                        ; base
        (emit-imm32 12 +page-size+)
        (emit (a64-strw 12 0 4))                        ; size
        (emit-imm32 12 +memstate-codeout+)
        (emit (a64-strw 12 0 8))                        ; state = 19 (CodeOut)
        (emit-imm32 12 0)
        (emit (a64-strw 12 0 12))                       ; attr = 0
        (emit (a64-ldrw 12 10 +k-cmem-slv-perm+))
        (emit (a64-strw 12 0 16))                       ; perm = 5 (RX)
        (emit-imm32 0 +res-ok+)
        (emit (a64-eret))
        (patch32 b-not-slv (a64-b-ne (ash (- *s298-emit-pc* b-not-slv) -2))))
      ;; Check +heap-va+ (#x80030000) -> state=5 (Normal), attr=k-heap-attr, perm=3 (RW)
      (emit-imm32 12 +heap-va+)
      (emit (a64-cmp-w 2 12))
      (let ((b-bad *s298-emit-pc*)) (emit 0)
        (emit (a64-strw 12 0 0))                        ; base
        (emit-imm32 12 +page-size+)
        (emit (a64-strw 12 0 4))                        ; size
        (emit-imm32 12 +memstate-normal+)
        (emit (a64-strw 12 0 8))                        ; state = 5 (Normal)
        (emit (a64-ldrw 12 10 +k-heap-attr+))
        (emit (a64-strw 12 0 12))                       ; attr = 8 (IsUncached)
        (emit-imm32 12 +perm-rw+)
        (emit (a64-strw 12 0 16))                       ; perm = 3 (RW)
        (emit-imm32 0 +res-ok+)
        (emit (a64-eret))
        (patch32 b-bad (a64-b-ne (ash (- *s298-emit-pc* b-bad) -2))))
      (emit-imm32 0 +res-inv-arg+)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s298-emit-pc* b-next) -2))))

    ;; SVC #0x4B: CreateCodeMemory(src_addr=W0, size=W1) -> X0=res, X1=handle
    (emit (a64-cmp-w-imm 15 +svc-create-cmem+))
    (let ((b-next *s298-emit-pc*)) (emit 0)
      (emit-imm32 12 +cmem-pa+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad1 *s298-emit-pc*)) (emit 0)
        (emit-imm32 12 +page-size+)
        (emit (a64-cmp-w 1 12))
        (let ((b-bad2 *s298-emit-pc*)) (emit 0)
          (emit-imm32 10 +kdata+)
          (emit-imm32 11 1)
          (emit (a64-strw 11 10 +k-cmem-created+))
          (emit-imm32 11 (+ +shared+ +mb-cmem-create+))
          (emit-atomic-inc 11 12 13)
          (emit-imm32 0 +res-ok+)
          (emit-imm32 1 +cmem-handle+)
          (emit (a64-eret))
          (patch32 b-bad1 (a64-b-ne (ash (- *s298-emit-pc* b-bad1) -2)))
          (patch32 b-bad2 (a64-b-ne (ash (- *s298-emit-pc* b-bad2) -2)))
          (emit-imm32 0 +res-inv-arg+)
          (emit-imm32 1 0)
          (emit (a64-eret))))
      (patch32 b-next (a64-b-ne (ash (- *s298-emit-pc* b-next) -2))))

    ;; SVC #0x4C: ControlCodeMemory(handle=W0, op=W1, addr=W2, size=W3, perm=W4) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-ctrl-cmem+))
    (let ((b-next *s298-emit-pc*)) (emit 0)
      (emit-imm32 12 +cmem-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad-hdl *s298-emit-pc*)) (emit 0)
        (emit-imm32 12 +page-size+)
        (emit (a64-cmp-w 3 12))
        (let ((b-bad-sz *s298-emit-pc*)) (emit 0)

          ;; op == 0: MapOwner RW (AP=01, UXN=1) at +cmem-own-va+ -> +cmem-pa+
          (emit (a64-cmp-w-imm 1 +cmem-op-map-owner+))
          (let ((b-not0 *s298-emit-pc*)) (emit 0)
            (emit-imm32 12 +cmem-own-va+)
            (emit (a64-cmp-w 2 12))
            (let ((b-bad0a *s298-emit-pc*)) (emit 0)
              (emit (a64-cmp-w-imm 4 +perm-rw+))
              (let ((b-bad0b *s298-emit-pc*)) (emit 0)
                (emit-imm32 10 (+ +pt-l3-d0+ (* +cmem-own-l3-idx+ 8)))
                (emit-imm32 11 (logior +cmem-pa+ +pte-el0-rw+))
                (emit-imm32 12 +pte-uxn-hi+)
                (emit (a64-strw 11 10 0))
                (emit (a64-strw 12 10 4))
                (emit-imm32 13 (+ +shared+ +mb-cmem-own-pte+))
                (emit (a64-strw 11 13 0))
                (emit-imm32 13 (+ +shared+ +mb-cmem-own-hi+))
                (emit (a64-strw 12 13 0))
                (emit (a64-dsb-ish))
                (emit-imm32 11 (ash +cmem-own-va+ -12))
                (emit (a64-tlbi-vae1is 11))
                (emit (a64-dsb-ish))
                (emit (a64-isb))
                (emit-imm32 10 +kdata+)
                (emit-imm32 11 1)
                (emit (a64-strw 11 10 +k-cmem-own-map+))
                (emit-imm32 11 (+ +shared+ +mb-cmem-ctrl+))
                (emit-atomic-inc 11 12 13)
                (emit-imm32 0 +res-ok+)
                (emit (a64-eret))
                (patch32 b-bad0a (a64-b-ne (ash (- *s298-emit-pc* b-bad0a) -2)))
                (patch32 b-bad0b (a64-b-ne (ash (- *s298-emit-pc* b-bad0b) -2)))
                (emit-imm32 0 +res-inv-arg+)
                (emit (a64-eret))))
            (patch32 b-not0 (a64-b-ne (ash (- *s298-emit-pc* b-not0) -2))))

          ;; op == 1: MapSlave RX (AP=11, UXN=0) at +cmem-slv-va+ -> +cmem-pa+
          (emit (a64-cmp-w-imm 1 +cmem-op-map-slave+))
          (let ((b-not1 *s298-emit-pc*)) (emit 0)
            (emit-imm32 12 +cmem-slv-va+)
            (emit (a64-cmp-w 2 12))
            (let ((b-bad1a *s298-emit-pc*)) (emit 0)
              (emit (a64-cmp-w-imm 4 +perm-rx+))
              (let ((b-bad1b *s298-emit-pc*)) (emit 0)
                (emit-imm32 10 (+ +pt-l3-d0+ (* +cmem-slv-l3-idx+ 8)))
                (emit-imm32 11 (logior +cmem-pa+ +pte-el0-ro+))
                (emit-imm32 12 0)                       ; UXN=0 (executable)
                (emit (a64-strw 11 10 0))
                (emit (a64-strw 12 10 4))
                (emit-imm32 13 (+ +shared+ +mb-cmem-slv-pte+))
                (emit (a64-strw 11 13 0))
                (emit-imm32 13 (+ +shared+ +mb-cmem-slv-hi+))
                (emit (a64-strw 12 13 0))
                (emit (a64-dsb-ish))
                (emit (a64-ic-iallu))
                (emit-imm32 11 (ash +cmem-slv-va+ -12))
                (emit (a64-tlbi-vae1is 11))
                (emit (a64-dsb-ish))
                (emit (a64-isb))
                (emit-imm32 10 +kdata+)
                (emit-imm32 11 1)
                (emit (a64-strw 11 10 +k-cmem-slv-map+))
                (emit (a64-strw 4 10 +k-cmem-slv-perm+))
                (emit-imm32 11 (+ +shared+ +mb-cmem-ctrl+))
                (emit-atomic-inc 11 12 13)
                (emit-imm32 0 +res-ok+)
                (emit (a64-eret))
                (patch32 b-bad1a (a64-b-ne (ash (- *s298-emit-pc* b-bad1a) -2)))
                (patch32 b-bad1b (a64-b-ne (ash (- *s298-emit-pc* b-bad1b) -2)))
                (emit-imm32 0 +res-inv-arg+)
                (emit (a64-eret))))
            (patch32 b-not1 (a64-b-ne (ash (- *s298-emit-pc* b-not1) -2))))

          ;; op == 2: UnmapOwner at +cmem-own-va+
          (emit (a64-cmp-w-imm 1 +cmem-op-unmap-owner+))
          (let ((b-not2 *s298-emit-pc*)) (emit 0)
            (emit-imm32 12 +cmem-own-va+)
            (emit (a64-cmp-w 2 12))
            (let ((b-bad2a *s298-emit-pc*)) (emit 0)
              (emit-imm32 10 (+ +pt-l3-d0+ (* +cmem-own-l3-idx+ 8)))
              (emit-imm32 11 0)
              (emit (a64-strw 11 10 0))
              (emit (a64-strw 11 10 4))
              (emit (a64-dsb-ish))
              (emit-imm32 11 (ash +cmem-own-va+ -12))
              (emit (a64-tlbi-vae1is 11))
              (emit (a64-dsb-ish))
              (emit (a64-isb))
              ;; Accumulate OR of L3[#x3B] words into +mb-cmem-unmap-or+
              (emit (a64-ldrw 11 10 0))
              (emit (a64-ldrw 12 10 4))
              (emit (a64-orr-x 11 11 12))
              (emit-imm32 13 (+ +shared+ +mb-cmem-unmap-or+))
              (emit (a64-ldrw 12 13 0))
              (emit (a64-orr-x 11 11 12))
              (emit (a64-strw 11 13 0))
              (emit-imm32 10 +kdata+)
              (emit-imm32 11 0)
              (emit (a64-strw 11 10 +k-cmem-own-map+))
              (emit-imm32 11 (+ +shared+ +mb-cmem-ctrl+))
              (emit-atomic-inc 11 12 13)
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-bad2a (a64-b-ne (ash (- *s298-emit-pc* b-bad2a) -2)))
              (emit-imm32 0 +res-inv-arg+)
              (emit (a64-eret)))
            (patch32 b-not2 (a64-b-ne (ash (- *s298-emit-pc* b-not2) -2))))

          ;; op == 3: UnmapSlave at +cmem-slv-va+
          (emit (a64-cmp-w-imm 1 +cmem-op-unmap-slave+))
          (let ((b-bad-op *s298-emit-pc*)) (emit 0)
            (emit-imm32 12 +cmem-slv-va+)
            (emit (a64-cmp-w 2 12))
            (let ((b-bad3a *s298-emit-pc*)) (emit 0)
              (emit-imm32 10 (+ +pt-l3-d0+ (* +cmem-slv-l3-idx+ 8)))
              (emit-imm32 11 0)
              (emit (a64-strw 11 10 0))
              (emit (a64-strw 11 10 4))
              (emit (a64-dsb-ish))
              (emit-imm32 11 (ash +cmem-slv-va+ -12))
              (emit (a64-tlbi-vae1is 11))
              (emit (a64-dsb-ish))
              (emit (a64-isb))
              ;; Accumulate OR of L3[#x3C] words into +mb-cmem-unmap-or+
              (emit (a64-ldrw 11 10 0))
              (emit (a64-ldrw 12 10 4))
              (emit (a64-orr-x 11 11 12))
              (emit-imm32 13 (+ +shared+ +mb-cmem-unmap-or+))
              (emit (a64-ldrw 12 13 0))
              (emit (a64-orr-x 11 11 12))
              (emit (a64-strw 11 13 0))
              (emit-imm32 10 +kdata+)
              (emit-imm32 11 0)
              (emit (a64-strw 11 10 +k-cmem-slv-map+))
              (emit (a64-strw 11 10 +k-cmem-slv-perm+))
              (emit-imm32 11 (+ +shared+ +mb-cmem-ctrl+))
              (emit-atomic-inc 11 12 13)
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-bad3a (a64-b-ne (ash (- *s298-emit-pc* b-bad3a) -2)))
              (patch32 b-bad-op (a64-b-ne (ash (- *s298-emit-pc* b-bad-op) -2)))
              (patch32 b-bad-sz (a64-b-ne (ash (- *s298-emit-pc* b-bad-sz) -2)))
              (emit-imm32 0 +res-inv-arg+)
              (emit (a64-eret)))))
        (patch32 b-bad-hdl (a64-b-ne (ash (- *s298-emit-pc* b-bad-hdl) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s298-emit-pc* b-next) -2))))

    ;; SVC #0x16: CloseHandle(handle=W0) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-close-hdl+))
    (let ((b-next *s298-emit-pc*)) (emit 0)
      (emit-imm32 12 +cmem-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s298-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit-imm32 11 0)
        (emit (a64-strw 11 10 +k-cmem-created+))
        (emit-imm32 11 (+ +shared+ +mb-cmem-close+))
        (emit-atomic-inc 11 12 13)
        (emit-imm32 0 +res-ok+)
        (emit (a64-eret))
        (patch32 b-bad (a64-b-ne (ash (- *s298-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s298-emit-pc* b-next) -2))))

    ;; SVC #0x19: SignalEvent(handle=W0) -> X0=res (broadcasts SGI #7 to Cores 1..3)
    (emit (a64-cmp-w-imm 15 +svc-signal-evt+))
    (let ((b-next *s298-emit-pc*)) (emit 0)
      (emit-imm32 12 +evt-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s298-emit-pc*)) (emit 0)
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
        (patch32 b-bad (a64-b-ne (ash (- *s298-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s298-emit-pc* b-next) -2))))

    ;; SVC #0x18: WaitSynchronization(handle=W0, timeout=W1) -> X0=res, X1=idx
    (emit (a64-cmp-w-imm 15 +svc-wait-sync+))
    (let ((b-next *s298-emit-pc*)) (emit 0)
      (emit-imm32 12 +evt-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s298-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit (a64-cbnz-w 1 0))
        (let ((b-block (- *s298-emit-pc* 4)))
          (emit (a64-ldrw 12 10 +k-evt-sig+))
          (emit (a64-cbz-w 12 0))
          (let ((b-to (- *s298-emit-pc* 4)))
            (emit-imm32 0 +res-ok+)
            (emit-imm32 1 0)
            (emit (a64-eret))
            (patch32 b-to (a64-cbz-w 12 (ash (- *s298-emit-pc* b-to) -2)))
            (emit-imm32 0 +res-timed-out+)
            (emit-imm32 1 0)
            (emit (a64-eret)))
          ;; Blocking wait (Cores 1..3 wait for both evt.signaled and jit_ready via SGI #7)
          (patch32 b-block (a64-cbnz-w 1 (ash (- *s298-emit-pc* b-block) -2))))
        (emit (a64-mrs 3 0 4 0 1 17))                   ; save ELR_EL1
        (emit (a64-mrs 3 0 4 0 0 18))                   ; save SPSR_EL1
        (emit (a64-daifclr-irq))
        (emit-imm32 11 +shared+)
        (let ((wait-sig *s298-emit-pc*))
          (emit (a64-ldrw 12 11 +mb-jit-ready+))
          (emit (a64-cbz-w 12 0))
          (let ((b-sleep1 (- *s298-emit-pc* 4)))
            (emit (a64-ldrw 12 10 +k-evt-sig+))
            (emit (a64-cbnz-w 12 0))
            (let ((b-woke (- *s298-emit-pc* 4)))
              (patch32 b-sleep1 (a64-cbz-w 12 (ash (- *s298-emit-pc* b-sleep1) -2)))
              (emit (a64-wfi))
              (emit (a64-b (ash (- wait-sig *s298-emit-pc*) -2)))
              (patch32 b-woke (a64-cbnz-w 12 (ash (- *s298-emit-pc* b-woke) -2))))))
        (emit (a64-daifset-irq))
        (emit (a64-msr 3 0 4 0 1 17))                   ; restore ELR_EL1
        (emit (a64-msr 3 0 4 0 0 18))                   ; restore SPSR_EL1
        (emit (a64-dsb-ish))
        (emit-imm32 0 +res-ok+)
        (emit-imm32 1 0)
        (emit (a64-eret))
        (patch32 b-bad (a64-b-ne (ash (- *s298-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit-imm32 1 0)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s298-emit-pc* b-next) -2))))

    ;; SVC #0x07: ExitProcess
    (emit (a64-cmp-w-imm 15 +svc-exit+))
    (let ((b-unexp2 *s298-emit-pc*)) (emit 0)
      (emit-imm32 13 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit (a64-cmp-w-imm 14 4))
      (let ((b-not4 *s298-emit-pc*)) (emit 0)
        (emit-imm32 13 +pmc+)
        (emit-imm32 14 4)
        (emit (a64-strw 14 13 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 14 +done-mark+)
        (emit (a64-strw 14 13 #x060))                   ; PMC_SCRATCH4 = #xD2980000
        (emit-imm32 13 +shared+)
        (emit-imm32 14 1)
        (emit (a64-strw 14 13 +mb-done-flag+))
        (patch32 b-not4 (a64-b-ne (ash (- *s298-emit-pc* b-not4) -2))))
      (emit (a64-b 0))
      (patch32 b-unexp2 (a64-b-ne (ash (- +el1-unexp+ b-unexp2) -2))))
    (patch32 b-unexp (a64-b-ne (ash (- +el1-unexp+ b-unexp) -2)))))

(defun run-test ()
  (soc-reset)
  (dotimes (i 128) (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (i 256) (w32 (+ +res-base+ (* i 4)) 0))
  (dotimes (i 512) (w32 (+ +tls-base+ (* i 4)) 0))
  (dotimes (i 128) (w32 (+ +kdata+ (* i 4)) 0))
  (dotimes (i 1024) (w32 (+ +cmem-pa+ (* i 4)) 0))
  (dotimes (i 1024) (w32 (+ +heap-va+ (* i 4)) 0))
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
    (check "CodeMemory Create/MapOwner RW/MapSlave RX, QueryMemory (state=19, perm=5), 4-core live BLR JIT & teardown"
           (list (r32 (+ r0 +rec-c0-cmem-cres+))
                 (r32 (+ r0 +rec-c0-cmem-hdl+))
                 (r32 (+ r0 +rec-c0-own-mres+))
                 (r32 (+ r0 +rec-c0-slv-mres+))
                 (r32 (+ r0 +rec-c0-q1-res+))
                 (r32 (+ r0 +rec-c0-mi1+ 0))
                 (r32 (+ r0 +rec-c0-mi1+ 4))
                 (r32 (+ r0 +rec-c0-mi1+ 8))
                 (r32 (+ r0 +rec-c0-mi1+ 12))
                 (r32 (+ r0 +rec-c0-mi1+ 16))
                 (r32 (+ +shared+ +mb-cmem-own-pte+))
                 (r32 (+ +shared+ +mb-cmem-own-hi+))
                 (r32 (+ +shared+ +mb-cmem-slv-pte+))
                 (r32 (+ +shared+ +mb-cmem-slv-hi+))
                 (r32 (+ r0 +rec-jit-ret+))
                 (r32 (+ r1 +rec-jit-ret+))
                 (r32 (+ r2 +rec-jit-ret+))
                 (r32 (+ r3 +rec-jit-ret+))
                 (r32 (+ r1 +rec-sec-wait-res+)) (r32 (+ r2 +rec-sec-wait-res+)) (r32 (+ r3 +rec-sec-wait-res+))
                 (r32 (+ r1 +rec-sec-tick-ok+)) (r32 (+ r2 +rec-sec-tick-ok+)) (r32 (+ r3 +rec-sec-tick-ok+))
                 (>= (r32 (+ +shared+ +mb-sgi7-cnt+)) 1)
                 (r32 (+ +shared+ +mb-sec-verified+))
                 (r32 (+ r0 +rec-c0-slv-ures+))
                 (r32 (+ r0 +rec-c0-own-ures+))
                 (r32 (+ r0 +rec-c0-clres+))
                 (r32 (+ +shared+ +mb-cmem-create+))
                 (r32 (+ +shared+ +mb-cmem-ctrl+))
                 (r32 (+ +shared+ +mb-cmem-close+))
                 (r32 (+ +shared+ +mb-cmem-unmap-or+))
                 (r32 (+ +pt-l3-d0+ (* #x3B 8)))
                 (r32 (+ +pt-l3-d0+ (* #x3C 8)))
                 (r32 (+ r0 +rec-procnum-ok+)) (r32 (+ r1 +rec-procnum-ok+))
                 (r32 (+ r2 +rec-procnum-ok+)) (r32 (+ r3 +rec-procnum-ok+))
                 (r32 (+ r0 +rec-done-magic+)) (r32 (+ r1 +rec-done-magic+))
                 (r32 (+ r2 +rec-done-magic+)) (r32 (+ r3 +rec-done-magic+)))
           (list +res-ok+ +cmem-handle+ +res-ok+ +res-ok+ +res-ok+
                 +cmem-slv-va+ +page-size+ +memstate-codeout+ 0 +perm-rx+
                 (logior +cmem-pa+ +pte-el0-rw+) +pte-uxn-hi+
                 (logior +cmem-pa+ +pte-el0-ro+) 0
                 +jit-ret-base+ (+ +jit-ret-base+ 1) (+ +jit-ret-base+ 2) (+ +jit-ret-base+ 3)
                 +res-ok+ +res-ok+ +res-ok+
                 1 1 1
                 t 3
                 +res-ok+ +res-ok+ +res-ok+
                 1 4 1 0 0 0
                 1 1 1 1
                 +done-magic+ (logior +done-magic+ 1)
                 (logior +done-magic+ 2) (logior +done-magic+ 3)))

    (check "SetMemoryAttribute IsUncached (attr=8) + unaligned negative (#xE001) + QueryMemory"
           (list (r32 (+ r0 +rec-c0-attr-ok-res+))
                 (r32 (+ r0 +rec-c0-attr-bad-r+))
                 (r32 (+ r0 +rec-c0-q2-res+))
                 (r32 (+ r0 +rec-c0-mi2+ 0))
                 (r32 (+ r0 +rec-c0-mi2+ 4))
                 (r32 (+ r0 +rec-c0-mi2+ 8))
                 (r32 (+ r0 +rec-c0-mi2+ 12))
                 (r32 (+ r0 +rec-c0-mi2+ 16))
                 (r32 (+ +shared+ +mb-memattr-cnt+))
                 (r32 (+ +shared+ +mb-query-cnt+)))
           (list +res-ok+ +res-inv-arg+ +res-ok+
                 +heap-va+ +page-size+ +memstate-normal+ +attr-uncached+ +perm-rw+
                 2 2)))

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

  (when (zerop *s298-fails*)
    (format t "nx_coldboot_smp4_horizon_codemem_jit_memattr_slice298: all passed~%")))

(run-test)
