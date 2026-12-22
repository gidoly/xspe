;;;; coldboot_smp4_pmu_user_trap_tpidrro_dczva_slice263.lisp - Slice 263:
;;;;   Live 4-Core SMP BPMP -> CCPLEX EL3 -> EL2h -> EL1h -> EL0t
;;;;   PMU User Trap & Enable, TPIDRRO/TPIDR Isolation, Stage-1 L3 MMU & EL0t DC ZVA
;;;;   1) 4-Core SMP PMU (PMCR_EL0, PMCNTENSET_EL0, PMCCNTR_EL0, PMUSERENR_EL0):
;;;;      - In EL1h on all 4 cores: enable PMCR_EL0.E=1 and PMCNTENSET_EL0 bit 31
;;;;        (#x80000000), set PMUSERENR_EL0=0 (user access disabled), set
;;;;        TPIDRRO_EL0=#x52630000+core, TPIDR_EL0=#x72630000+core, SCTLR_EL1.DZE=1.
;;;;      - In EL0t (no MPIDR_EL1 read in EL0; core_id passed in X2):
;;;;        * MRS X9, PMCCNTR_EL0 while PMUSERENR_EL0=0 traps to VBAR_EL1+0x400
;;;;          (EC=#x18, ESR_EL1=#x6230E53B); handler records ESR_EL1, sets
;;;;          PMUSERENR_EL0=5 (EN|CR), ISB, and ERETs to re-execute MRS.
;;;;        * Reads PMCCNTR_EL0 twice across a short NOP loop; verifies cnt2 > cnt1.
;;;;        * Reads TPIDRRO_EL0 (#x52630000+core), attempts MSR TPIDRRO_EL0, X9 ->
;;;;          traps to VBAR_EL1+0x400 (EC=#x00, ESR_EL1=#x02000000 per repo sys.lisp
;;;;          :el0-tpidrro rule `(raise :illegal)`); handler skips (ELR_EL1 += 4),
;;;;          TPIDRRO_EL0 stays intact.
;;;;        * Verifies initial TPIDR_EL0 (#x72630000+core), writes & reads back
;;;;          #x92630000+core in EL0t.
;;;;   2) Stage-1 L3 Identity MMU + EL0t DC ZVA (DCZID_EL0):
;;;;      - AP=00 (#x703) on EL1 pages, AP=01 (#x743) on EL0/shared/zva pages,
;;;;        Device-nGnRnE (#x707) on PMC (#x7000E000).
;;;;      - DCZID_EL0 reports 4 (BS=4, DZP=0 with SCTLR_EL1.DZE=1).
;;;;      - Seeds per-core 64-byte aligned block with #xDEADBEEF, executes DC ZVA
;;;;        from EL0t, and verifies all 16 words per core (64 words total) are zeroed.
;;;;   3) Clean EL0t SVC #0x7F completion, PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2630000,
;;;;      zero unexpected faults, and zero unmapped SoC accesses.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-coldboot-smp4-pmu-user-trap-tpidrro-dczva-slice263
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-smp4-pmu-user-trap-tpidrro-dczva-slice263)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn (format t "FAIL ~A: got ~S want ~S~%" label got want)
             (error "slice263 check failed"))))

(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +pmc+           #x7000E400)
(defconstant +pmc-toggle+    #x7000E430)

;; TZRAM Secure EL3 layout
(defconstant +tzram+         #x7C010000)
(defconstant +sp3-base+      #x7C013000) ; 4 cores: #x7C013000..#x7C016000

;; DRAM layout (NS EL2 / EL1 / EL0)
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-sync-el0t+ #x80014800)
(defconstant +el1-unexp+     #x80014C00)
(defconstant +sp1-base+      #x80016800) ; 4 cores: #x80016800..#x80019800
(defconstant +shared+        #x80020000) ; L3 d0[#x20] -> AP=01 (#x743)
(defconstant +zva-buf+       #x80021000) ; L3 d0[#x21] -> AP=01 (#x743), 4 x 64B

;; Stage-1 4 KiB Identity Page Tables (T0SZ=25, TG0=4K)
(defconstant +pt-l1+         #x80040000)
(defconstant +pt-l2-dev+     #x80041000) ; 0x40000000..0x7FFFFFFF
(defconstant +pt-l3-pmc+     #x80042000) ; 0x70000000..0x701FFFFF
(defconstant +pt-l2-dram+    #x80043000) ; 0x80000000..0xBFFFFFFF
(defconstant +pt-l3-d0+      #x80044000) ; 0x80000000..0x801FFFFF
(defconstant +pt-l3-d1+      #x80045000) ; 0x80200000..0x803FFFFF

;; EL2 / EL0 layout
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800) ; 4 cores: #x80054800..#x80057800
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211800) ; 4 cores: #x80211800..#x80214800

;; Stage-1 descriptor attributes (4 KiB granule, SH=3 IS, AF=1)
(defconstant +pte-table+     #x003)
(defconstant +pte-el1-rw+    #x703)      ; AttrIndx=0 Normal WB, AP=00, nG=0
(defconstant +pte-el1-dev+   #x707)      ; AttrIndx=1 Device-nGnRnE, AP=00, nG=0
(defconstant +pte-el0-rw+    #x743)      ; AttrIndx=0 Normal WB, AP=01, nG=0

;; MMU / control register constants
(defconstant +tcr-val+       #x0000001080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, AS=1
(defconstant +mair-val+      #x00000000000000FF) ; AttrIndx0=Normal WB, AttrIndx1=Device-nGnRnE
(defconstant +sctlr-on-dze+  #x00005005)         ; DZE(14) | I(12) | C(2) | M(0)
(defconstant +scr-el3-init+  #x501)              ; RW(10) | HCE(8) | NS(0)
(defconstant +rel-sec-mask+  #x200E000E)         ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)

;; Test protocol constants
(defconstant +boot-seed+     #xB2630004)
(defconstant +done-mark+     #xD2630000)
(defconstant +tpidrro-base+  #x52630000)
(defconstant +tpidr-init+    #x72630000)
(defconstant +tpidr-el0-new+ #x92630000)
(defconstant +tpidr-clobber+ #xBAD02630)
(defconstant +zva-seed+      #xDEADBEEF)
(defconstant +svc-imm-done+  #x7F)

;; Expected ESR values (IL=1 bit 25 set by a64-take)
(defconstant +esr-undef+       #x02000000) ; EC=0x00, IL=1, ISS=0 (EL0 MSR TPIDRRO_EL0)
(defconstant +esr-svc-done+    #x5600007F) ; EC=0x15, IL=1, imm16=0x07F
(defconstant +esr-pmccntr-mrs+ #x6230E53B) ; EC=0x18, IL=1, MRS X9, PMCCNTR_EL0

;; Shared mailbox offsets (+shared+, 4 words = 16 bytes per per-core array)
(defconstant +mb-el3-cur+          #x000)
(defconstant +mb-el2-cur+          #x010)
(defconstant +mb-el1-cur+          #x020)
(defconstant +mb-el0-seen+         #x030)
(defconstant +mb-el0-spsr+         #x040)
(defconstant +mb-done-esr+         #x050)
(defconstant +mb-pmu-trap-esr+     #x060)
(defconstant +mb-pmu-trap-cnt+     #x070)
(defconstant +mb-pmuserenr-el0+    #x080)
(defconstant +mb-pmccntr-c1+       #x090)
(defconstant +mb-pmccntr-c2+       #x0A0)
(defconstant +mb-pmccntr-delta+    #x0B0)
(defconstant +mb-tpidrro-read+     #x0C0)
(defconstant +mb-tpidrro-trap-esr+ #x0D0)
(defconstant +mb-tpidrro-trap-cnt+ #x0E0)
(defconstant +mb-tpidrro-after+    #x0F0)
(defconstant +mb-tpidr-init+       #x100)
(defconstant +mb-tpidr-after+      #x110)
(defconstant +mb-dczid-el0+        #x120)
(defconstant +mb-svc-done-cnt+     #x130)
(defconstant +mb-done-flag+        #x134)
(defconstant +mb-unexp-cnt+        #x138)
(defconstant +mb-unexp-esr+        #x13C)

(defun w32 (pa val)
  (declare (type u64 pa) (type u32 val))
  (soc-write32 pa (logand val #xFFFFFFFF) +all+))

(defun w64 (pa val)
  (declare (type u64 pa val))
  (w32 pa (logand val #xFFFFFFFF))
  (w32 (+ pa 4) (logand (ash val -32) #xFFFFFFFF)))

(defun r32 (pa)
  (declare (type u64 pa))
  (logand (soc-read32 pa) #xFFFFFFFF))

;; ARM7TDMI encoders
(defun arm-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defconstant +arm-b-self+ #xEAFFFFFE)

;; AArch64 encoders
(defun a64-nop ()                 #xD503201F)
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-tlbi-vmalle1 ()        #xD508871F)
(defun a64-dc-zva (rt)            (logior #xD50B7420 (logand rt 31)))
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
(defun a64-sub-x (rd rn rm)       (logior #xCB000000 (ash rm 16) (ash rn 5) rd))
(defun a64-lsr-x-imm (rd rn sh)   (logior #xD340FC00 (ash (logand sh 63) 16) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-and-x (rd rn rm)       (logior #x8A000000 (ash rm 16) (ash rn 5) rd))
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

;; Emitters
(defvar *emit-pc* 0)
(declaim (type u64 *emit-pc*))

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
  (let ((h0 (logand val #xFFFF))
        (h1 (logand (ash val -16) #xFFFF))
        (h2 (logand (ash val -32) #xFFFF))
        (h3 (logand (ash val -48) #xFFFF)))
    (emit (a64-movz rd h0 0))
    (when (/= h1 0) (emit (a64-movk rd h1 1)))
    (when (/= h2 0) (emit (a64-movk rd h2 2)))
    (when (/= h3 0) (emit (a64-movk rd h3 3)))))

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

(defun emit-unexp-handler (addr)
  (emit-at addr)
  (emit-imm32 24 (+ +shared+ +mb-unexp-cnt+))
  (emit-atomic-inc 24 25 26)
  (emit (a64-mrs 3 0 5 2 0 25))                         ; ESR_EL1
  (emit-imm32 24 +shared+)
  (emit (a64-strw 25 24 +mb-unexp-esr+))
  (emit (a64-b 0)))

;; Stage-1 4 KiB identity page tables
(defun build-page-tables ()
  (dolist (pg (list +pt-l1+ +pt-l2-dev+ +pt-l3-pmc+ +pt-l2-dram+ +pt-l3-d0+ +pt-l3-d1+))
    (dotimes (i 1024)
      (w32 (+ pg (* i 4)) 0)))
  ;; L1[1] -> device L2 (0x40000000..0x7FFFFFFF), L1[2] -> DRAM L2 (0x80000000..0xBFFFFFFF)
  (w64 (+ +pt-l1+ (* 1 8)) (logior +pt-l2-dev+ +pte-table+))
  (w64 (+ +pt-l1+ (* 2 8)) (logior +pt-l2-dram+ +pte-table+))
  ;; Device mapping: PMC (#x7000E000) -> L1[1], L2[384], L3[14]
  (w64 (+ +pt-l2-dev+ (* 384 8)) (logior +pt-l3-pmc+ +pte-table+))
  (w64 (+ +pt-l3-pmc+ (* 14 8)) (logior #x7000E000 +pte-el1-dev+))
  ;; DRAM L2: [0] = 0x80000000..0x801FFFFF, [1] = 0x80200000..0x803FFFFF
  (w64 (+ +pt-l2-dram+ (* 0 8)) (logior +pt-l3-d0+ +pte-table+))
  (w64 (+ +pt-l2-dram+ (* 1 8)) (logior +pt-l3-d1+ +pte-table+))
  ;; L3 d0: AP=00 (#x703) everywhere except +shared+ (#x20) and +zva-buf+ (#x21) = AP=01 (#x743)
  (dotimes (i 512)
    (w64 (+ +pt-l3-d0+ (* i 8)) (logior (+ #x80000000 (ash i 12)) +pte-el1-rw+)))
  (w64 (+ +pt-l3-d0+ (* #x20 8)) (logior +shared+ +pte-el0-rw+))
  (w64 (+ +pt-l3-d0+ (* #x21 8)) (logior +zva-buf+ +pte-el0-rw+))
  ;; L3 d1: AP=01 (#x743) everywhere for EL0 code and stacks
  (dotimes (i 512)
    (w64 (+ +pt-l3-d1+ (* i 8)) (logior (+ #x80200000 (ash i 12)) +pte-el0-rw+))))

;; Stage 1: BPMP ARM7TDMI live code in IRAM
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

;; Stage 2a: 4-Core CCPLEX EL3 (+tzram+) -> EL2h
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
  (emit-imm32 9 0)
  (emit (a64-msr 3 6 1 1 2 9))                          ; CPTR_EL3 = 0
  (emit (a64-msr 3 6 1 3 1 9))                          ; MDCR_EL3 = 0
  (emit-imm32 9 +scr-el3-init+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3 = RW | HCE | NS
  (emit (a64-isb))
  ;; Core 0 wakes secondary CCPLEX cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    (emit-imm32 8 +pmc-toggle+)
    (dolist (p '(#x109 #x10A #x10B))                    ; CE1, CE2, CE3
      (emit-imm32 9 p)
      (emit (a64-strw 9 8 0)))
    (emit-imm32 8 (+ +car+ #x454))
    (emit-imm32 9 +rel-sec-mask+)
    (emit (a64-strw 9 8 0))
    (emit (a64-dsb-ish))
    (let ((lbl *emit-pc*))
      (patch32 b-sec (a64-b-ne (ash (- lbl b-sec) -2)))))
  (emit-imm32 9 #x3C9)                                  ; EL2h, DAIF masked
  (emit (a64-msr 3 6 4 0 0 9))                          ; SPSR_EL3
  (emit-imm32 9 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 9))                          ; ELR_EL3
  (emit (a64-eret)))

;; Stage 2b: 4-Core CCPLEX EL2h (+el2-entry+) -> EL1h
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
  (emit-imm32 9 #x80000000)                             ; HCR_EL2.RW = 1 (EL1 AArch64)
  (emit (a64-msr 3 4 1 1 0 9))                          ; HCR_EL2
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 1 1 1 9))                          ; MDCR_EL2 = 0
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2 = 0
  (emit-imm32 9 3)
  (emit (a64-msr 3 4 14 1 0 9))                         ; CNTHCTL_EL2 = 3
  (emit (a64-isb))
  (emit-imm32 9 #x3C5)                                  ; EL1h, DAIF masked
  (emit (a64-msr 3 4 4 0 0 9))                          ; SPSR_EL2
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))                          ; ELR_EL2
  (emit (a64-eret)))

;; Stage 4: 4-Core EL0t (+el0-entry+)
;; Enters with X0 = zva_addr, X1 = +shared+, X2 = core_id (no MPIDR_EL1 read in EL0)
(defun emit-ccplex-el0 ()
  (emit-at +el0-entry+)
  (emit (a64-add-x-imm 19 0 0))                         ; X19 = zva_addr
  (emit (a64-add-x-imm 20 1 0))                         ; X20 = +shared+
  (emit (a64-add-x-imm 21 2 0))                         ; X21 = core_id
  (emit (a64-add-x-lsl 22 20 21 2))                     ; X22 = +shared+ + core_id*4
  (emit-imm32 9 1)
  (emit (a64-strw 9 22 +mb-el0-seen+))
  ;; 1) MRS X9, PMCCNTR_EL0 while PMUSERENR_EL0=0 -> traps EC=#x18; handler sets EN|CR=5 & ERETs
  (emit (a64-mrs 3 3 9 13 0 9))
  (emit (a64-mrs 3 3 9 14 0 9))                         ; read back PMUSERENR_EL0 (=5)
  (emit (a64-strw 9 22 +mb-pmuserenr-el0+))
  ;; 2) Read PMCCNTR_EL0 twice across a short loop -> cnt2 > cnt1
  (emit (a64-mrs 3 3 9 13 0 10))                        ; X10 = cnt1
  (dotimes (i 8) (emit (a64-nop)))
  (emit (a64-mrs 3 3 9 13 0 11))                        ; X11 = cnt2
  (emit (a64-sub-x 12 11 10))                           ; X12 = cnt2 - cnt1
  (emit (a64-strw 10 22 +mb-pmccntr-c1+))
  (emit (a64-strw 11 22 +mb-pmccntr-c2+))
  (emit (a64-strw 12 22 +mb-pmccntr-delta+))
  ;; 3) Read TPIDRRO_EL0, attempt write (traps EC=#x00, handler skips), re-read intact
  (emit (a64-mrs 3 3 13 0 3 9))
  (emit (a64-strw 9 22 +mb-tpidrro-read+))
  (emit-imm32 9 +tpidr-clobber+)
  (emit (a64-msr 3 3 13 0 3 9))                         ; traps EC=#x00, skipped
  (emit (a64-mrs 3 3 13 0 3 9))
  (emit (a64-strw 9 22 +mb-tpidrro-after+))
  ;; 4) Verify initial TPIDR_EL0, write & read back new value
  (emit (a64-mrs 3 3 13 0 2 9))
  (emit (a64-strw 9 22 +mb-tpidr-init+))
  (emit-imm32 9 +tpidr-el0-new+)
  (emit (a64-add-x-lsl 9 9 21 0))                       ; #x92630000 + core_id
  (emit (a64-msr 3 3 13 0 2 9))
  (emit (a64-mrs 3 3 13 0 2 9))
  (emit (a64-strw 9 22 +mb-tpidr-after+))
  ;; 5) Read DCZID_EL0 (=4) and execute DC ZVA on per-core 64B aligned block
  (emit (a64-mrs 3 3 0 0 7 9))
  (emit (a64-strw 9 22 +mb-dczid-el0+))
  (emit (a64-dc-zva 19))
  (emit (a64-dsb-ish))
  ;; Completion
  (emit (a64-svc +svc-imm-done+))
  (emit (a64-b 0)))

;; Stage 3: 4-Core CCPLEX EL1h (+el1-entry+) & VBAR_EL1 (+vbar-el1+)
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
  ;; Enable PMU counters with user access initially disabled
  (emit-imm32 9 1)
  (emit (a64-msr 3 3 9 12 0 9))                         ; PMCR_EL0.E = 1
  (emit-imm32 9 #x80000000)
  (emit (a64-msr 3 3 9 12 1 9))                         ; PMCNTENSET_EL0 bit 31
  (emit-imm32 9 0)
  (emit (a64-msr 3 3 9 14 0 9))                         ; PMUSERENR_EL0 = 0
  ;; Set per-core TPIDRRO_EL0 and TPIDR_EL0
  (emit-imm32 9 +tpidrro-base+)
  (emit (a64-add-x-lsl 9 9 19 0))
  (emit (a64-msr 3 3 13 0 3 9))                         ; TPIDRRO_EL0
  (emit-imm32 9 +tpidr-init+)
  (emit (a64-add-x-lsl 9 9 19 0))
  (emit (a64-msr 3 3 13 0 2 9))                         ; TPIDR_EL0
  ;; Enable Stage-1 L3 identity MMU with SCTLR_EL1.DZE=1
  (emit-imm64 9 +mair-val+)
  (emit (a64-msr 3 0 10 2 0 9))                         ; MAIR_EL1
  (emit-imm64 9 +tcr-val+)
  (emit (a64-msr 3 0 2 0 2 9))                          ; TCR_EL1
  (emit-imm32 9 +pt-l1+)
  (emit (a64-msr 3 0 2 0 0 9))                          ; TTBR0_EL1
  (emit (a64-tlbi-vmalle1))
  (emit (a64-dsb-ish))
  (emit (a64-isb))
  (emit-imm32 9 +sctlr-on-dze+)
  (emit (a64-msr 3 0 1 0 0 9))                          ; SCTLR_EL1 = M|C|I|DZE
  (emit (a64-isb))
  ;; Pass (zva_addr, +shared+, core_id) in X0, X1, X2
  (emit-imm32 0 +zva-buf+)
  (emit (a64-add-x-lsl 0 0 19 6))                       ; +zva-buf+ + core_id * 64
  (emit (a64-add-x-imm 1 20 0))
  (emit (a64-add-x-imm 2 19 0))
  ;; Drop to EL0t (SPSR_EL1 = 0)
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))                          ; ELR_EL1
  (emit (a64-eret))

  ;; Vector table: unexpected everywhere except Lower EL AArch64 sync (+0x400)
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380
                 #x480 #x500 #x580 #x600 #x680 #x700 #x780))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)
  (emit-unexp-handler +el1-unexp+)

  ;; EL1h handler for Lower EL AArch64 synchronous exceptions (VBAR_EL1+0x400)
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 0 0 5 24))                         ; X24 = core_id (EL1h)
  (emit (a64-and-w-3 24 24))
  (emit-imm32 25 +shared+)
  (emit (a64-add-x-lsl 26 25 24 2))                     ; X26 = +shared+ + core_id*4
  (emit (a64-mrs 3 0 5 2 0 27))                         ; X27 = ESR_EL1
  (emit (a64-lsr-x-imm 28 27 26))                       ; X28 = EC

  ;; Dispatch EC == #x18 (trapped MRS PMCCNTR_EL0) -> enable PMUSERENR_EL0=5 & re-execute
  (emit (a64-cmp-w-imm 28 #x18))
  (let ((b-not-sys *emit-pc*))
    (emit 0)
    (emit (a64-strw 27 26 +mb-pmu-trap-esr+))
    (emit (a64-ldrw 29 26 +mb-pmu-trap-cnt+))
    (emit (a64-add-w-imm 29 29 1))
    (emit (a64-strw 29 26 +mb-pmu-trap-cnt+))
    (emit-imm32 29 5)                                   ; EN(0) | CR(2)
    (emit (a64-msr 3 3 9 14 0 29))                      ; PMUSERENR_EL0 = 5
    (emit (a64-isb))
    (emit (a64-eret))
    (let ((lbl *emit-pc*))
      (patch32 b-not-sys (a64-b-ne (ash (- lbl b-not-sys) -2)))))

  ;; Dispatch EC == #x00 (UNDEF: EL0 MSR TPIDRRO_EL0) -> record & skip ELR_EL1 += 4
  (emit (a64-cmp-w-imm 28 #x00))
  (let ((b-not-undef *emit-pc*))
    (emit 0)
    (emit (a64-strw 27 26 +mb-tpidrro-trap-esr+))
    (emit (a64-ldrw 29 26 +mb-tpidrro-trap-cnt+))
    (emit (a64-add-w-imm 29 29 1))
    (emit (a64-strw 29 26 +mb-tpidrro-trap-cnt+))
    (emit (a64-mrs 3 0 4 0 1 29))                       ; ELR_EL1 += 4
    (emit (a64-add-x-imm 29 29 4))
    (emit (a64-msr 3 0 4 0 1 29))
    (emit (a64-eret))
    (let ((lbl *emit-pc*))
      (patch32 b-not-undef (a64-b-ne (ash (- lbl b-not-undef) -2)))))

  ;; Dispatch EC == #x15 (SVC #0x7F completion)
  (emit (a64-cmp-w-imm 28 #x15))
  (let ((b-not-svc *emit-pc*))
    (emit 0)
    (emit-imm32 23 #xFFFF)
    (emit (a64-and-x 28 27 23))                         ; X28 = imm16
    (emit (a64-cmp-w-imm 28 +svc-imm-done+))
    (let ((b-not-7f *emit-pc*))
      (emit 0)
      (emit (a64-mrs 3 0 4 0 0 29))                     ; SPSR_EL1
      (emit-imm32 23 #x0FFFFFFF)
      (emit (a64-and-x 29 29 23))
      (emit (a64-strw 29 26 +mb-el0-spsr+))
      (emit (a64-strw 27 26 +mb-done-esr+))
      (emit-imm32 24 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 24 27 28)
      (emit (a64-cmp-w-imm 27 4))
      (let ((b-not4 *emit-pc*))
        (emit 0)
        (emit-imm32 24 +pmc+)
        (emit-imm32 27 4)
        (emit (a64-strw 27 24 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 27 +done-mark+)
        (emit (a64-strw 27 24 #x060))                   ; PMC_SCRATCH4 = #xD2630000
        (emit-imm32 27 1)
        (emit (a64-strw 27 25 +mb-done-flag+))
        (let ((lbl *emit-pc*))
          (patch32 b-not4 (a64-b-ne (ash (- lbl b-not4) -2)))))
      (emit (a64-b 0))
      (let ((lbl *emit-pc*))
        (patch32 b-not-7f (a64-b-ne (ash (- lbl b-not-7f) -2)))))
    (let ((lbl *emit-pc*))
      (patch32 b-not-svc (a64-b-ne (ash (- lbl b-not-svc) -2)))))

  ;; Unexpected EC fallback
  (emit (a64-b (ash (- +el1-unexp+ *emit-pc*) -2))))

(defun run-test ()
  (soc-reset)
  (dotimes (i 96)
    (w32 (+ +shared+ (* i 4)) 0))
  ;; Seed 4 x 64-byte aligned DC ZVA blocks with #xDEADBEEF
  (dotimes (i 64)
    (w32 (+ +zva-buf+ (* i 4)) +zva-seed+))
  ;; Sentinel so 0-valued SPSR check is proven written live
  (dotimes (c 4)
    (w32 (+ +shared+ +mb-el0-spsr+ (* c 4)) #xDEAD))
  (build-page-tables)
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-ccplex-el0)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 40000)
  (check "BPMP wrote boot seed, woke CCPLEX Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))
  (check "All 4 cores booted EL3 -> EL2h -> EL1h -> EL0t"
         (list (r32 (+ +shared+ +mb-el3-cur+ 0))
               (r32 (+ +shared+ +mb-el3-cur+ 4))
               (r32 (+ +shared+ +mb-el3-cur+ 8))
               (r32 (+ +shared+ +mb-el3-cur+ 12))
               (r32 (+ +shared+ +mb-el2-cur+ 0))
               (r32 (+ +shared+ +mb-el2-cur+ 4))
               (r32 (+ +shared+ +mb-el2-cur+ 8))
               (r32 (+ +shared+ +mb-el2-cur+ 12))
               (r32 (+ +shared+ +mb-el1-cur+ 0))
               (r32 (+ +shared+ +mb-el1-cur+ 4))
               (r32 (+ +shared+ +mb-el1-cur+ 8))
               (r32 (+ +shared+ +mb-el1-cur+ 12))
               (r32 (+ +shared+ +mb-el0-seen+ 0))
               (r32 (+ +shared+ +mb-el0-seen+ 4))
               (r32 (+ +shared+ +mb-el0-seen+ 8))
               (r32 (+ +shared+ +mb-el0-seen+ 12)))
         (list 12 12 12 12
               8 8 8 8
               4 4 4 4
               1 1 1 1))
  (check "EL0t PMCCNTR_EL0 trapped EC=#x18, enabled PMUSERENR_EL0=5, and progressed"
         (list (r32 (+ +shared+ +mb-pmu-trap-esr+ 0))
               (r32 (+ +shared+ +mb-pmu-trap-esr+ 4))
               (r32 (+ +shared+ +mb-pmu-trap-esr+ 8))
               (r32 (+ +shared+ +mb-pmu-trap-esr+ 12))
               (r32 (+ +shared+ +mb-pmu-trap-cnt+ 0))
               (r32 (+ +shared+ +mb-pmu-trap-cnt+ 4))
               (r32 (+ +shared+ +mb-pmu-trap-cnt+ 8))
               (r32 (+ +shared+ +mb-pmu-trap-cnt+ 12))
               (r32 (+ +shared+ +mb-pmuserenr-el0+ 0))
               (r32 (+ +shared+ +mb-pmuserenr-el0+ 4))
               (r32 (+ +shared+ +mb-pmuserenr-el0+ 8))
               (r32 (+ +shared+ +mb-pmuserenr-el0+ 12))
               (> (r32 (+ +shared+ +mb-pmccntr-c2+ 0)) (r32 (+ +shared+ +mb-pmccntr-c1+ 0)))
               (> (r32 (+ +shared+ +mb-pmccntr-c2+ 4)) (r32 (+ +shared+ +mb-pmccntr-c1+ 4)))
               (> (r32 (+ +shared+ +mb-pmccntr-c2+ 8)) (r32 (+ +shared+ +mb-pmccntr-c1+ 8)))
               (> (r32 (+ +shared+ +mb-pmccntr-c2+ 12)) (r32 (+ +shared+ +mb-pmccntr-c1+ 12))))
         (list +esr-pmccntr-mrs+ +esr-pmccntr-mrs+ +esr-pmccntr-mrs+ +esr-pmccntr-mrs+
               1 1 1 1
               5 5 5 5
               t t t t))
  (check "EL0t TPIDRRO_EL0 write trapped EC=#x00 and stayed intact; TPIDR_EL0 RW verified"
         (list (r32 (+ +shared+ +mb-tpidrro-read+ 0))
               (r32 (+ +shared+ +mb-tpidrro-read+ 4))
               (r32 (+ +shared+ +mb-tpidrro-read+ 8))
               (r32 (+ +shared+ +mb-tpidrro-read+ 12))
               (r32 (+ +shared+ +mb-tpidrro-trap-esr+ 0))
               (r32 (+ +shared+ +mb-tpidrro-trap-esr+ 4))
               (r32 (+ +shared+ +mb-tpidrro-trap-esr+ 8))
               (r32 (+ +shared+ +mb-tpidrro-trap-esr+ 12))
               (r32 (+ +shared+ +mb-tpidrro-trap-cnt+ 0))
               (r32 (+ +shared+ +mb-tpidrro-trap-cnt+ 4))
               (r32 (+ +shared+ +mb-tpidrro-trap-cnt+ 8))
               (r32 (+ +shared+ +mb-tpidrro-trap-cnt+ 12))
               (r32 (+ +shared+ +mb-tpidrro-after+ 0))
               (r32 (+ +shared+ +mb-tpidrro-after+ 4))
               (r32 (+ +shared+ +mb-tpidrro-after+ 8))
               (r32 (+ +shared+ +mb-tpidrro-after+ 12))
               (r32 (+ +shared+ +mb-tpidr-init+ 0))
               (r32 (+ +shared+ +mb-tpidr-init+ 4))
               (r32 (+ +shared+ +mb-tpidr-init+ 8))
               (r32 (+ +shared+ +mb-tpidr-init+ 12))
               (r32 (+ +shared+ +mb-tpidr-after+ 0))
               (r32 (+ +shared+ +mb-tpidr-after+ 4))
               (r32 (+ +shared+ +mb-tpidr-after+ 8))
               (r32 (+ +shared+ +mb-tpidr-after+ 12)))
         (list (+ +tpidrro-base+ 0) (+ +tpidrro-base+ 1) (+ +tpidrro-base+ 2) (+ +tpidrro-base+ 3)
               +esr-undef+ +esr-undef+ +esr-undef+ +esr-undef+
               1 1 1 1
               (+ +tpidrro-base+ 0) (+ +tpidrro-base+ 1) (+ +tpidrro-base+ 2) (+ +tpidrro-base+ 3)
               (+ +tpidr-init+ 0) (+ +tpidr-init+ 1) (+ +tpidr-init+ 2) (+ +tpidr-init+ 3)
               (+ +tpidr-el0-new+ 0) (+ +tpidr-el0-new+ 1) (+ +tpidr-el0-new+ 2) (+ +tpidr-el0-new+ 3)))
  (let ((nonzero 0))
    (dotimes (i 64)
      (when (/= (r32 (+ +zva-buf+ (* i 4))) 0)
        (setq nonzero (+ nonzero 1))))
    (check "Stage-1 L3 MMU + EL0t DC ZVA zeroed 4 x 64-byte blocks (DCZID_EL0=4)"
           (list (r32 (+ +shared+ +mb-dczid-el0+ 0))
                 (r32 (+ +shared+ +mb-dczid-el0+ 4))
                 (r32 (+ +shared+ +mb-dczid-el0+ 8))
                 (r32 (+ +shared+ +mb-dczid-el0+ 12))
                 nonzero)
           (list 4 4 4 4 0)))
  (check "PMC_SCRATCH3/4 completion marker, zero unexpected faults, and no unmapped SoC"
         (list (r32 (+ +shared+ +mb-el0-spsr+ 0))
               (r32 (+ +shared+ +mb-el0-spsr+ 4))
               (r32 (+ +shared+ +mb-el0-spsr+ 8))
               (r32 (+ +shared+ +mb-el0-spsr+ 12))
               (r32 (+ +shared+ +mb-done-esr+ 0))
               (r32 (+ +shared+ +mb-done-esr+ 4))
               (r32 (+ +shared+ +mb-done-esr+ 8))
               (r32 (+ +shared+ +mb-done-esr+ 12))
               (r32 (+ +shared+ +mb-svc-done-cnt+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               (r32 (+ +shared+ +mb-unexp-esr+))
               sys.nx.soc::*soc-unmapped*)
         (list 0 0 0 0
               +esr-svc-done+ +esr-svc-done+ +esr-svc-done+ +esr-svc-done+
               4 4 +done-mark+ 1 0 0 0))
  (format t "nx_coldboot_smp4_pmu_user_trap_tpidrro_dczva_slice263: all passed~%"))

(run-test)
