;;;; bpmp_horizon_el0_cold_boot.lisp - Milestone Slice 140: Coupled Live BPMP (ARM7TDMI) ->
;;;;   CCPLEX Core 0 Secure EL3 SecMon -> NS EL1h Split-MMU Horizon Kernel -> NS EL0t Userland
;;;;   Full Cold-Boot Chain.
;;;;   - Stage 1 (BPMP ARM7TDMI at IRAM #x40010000): acquires RES_SEMA bit 0, writes handoff
;;;;     magic #xB1400001 to IRAM mailbox #x40020000, runs FLOW_CTLR_RAM_REPAIR, powers up
;;;;     CRAIL/C0NC/CE0, programs SB_AA64_RESET_LOW/HIGH to #x7C010000 | 1, releases CCPLEX
;;;;     Core 0 via CAR RST_CPUG_CMPLX_CLR, polls IRAM mailbox #x40020004 for EL0 completion
;;;;     magic #xD1400000, writes BPMP completion marker #xB140D00E to #x40020008, releases
;;;;     RES_SEMA bit 0, and halts via FLOW_CTLR_HALT_COP_EVENTS.
;;;;   - Stage 2 (CCPLEX Core 0 Secure EL3 SecMon at #x7C010000): reads BPMP handoff magic
;;;;     from IRAM mailbox #x40020000, sticky-locks SE keyslot 0 to #x7C, installs VBAR_EL3
;;;;     with SMC #1 handler (returns x0 ^ #xE3140000, increments smc-cnt, ERET), configures
;;;;     GICD_IGROUPR0..3=#xFFFFFFFF, GICD_CTLR=#x3, GICC_PMR=#xFF, GICC_CTLR=#x3,
;;;;     CNTFRQ_EL0=19200000, HCR_EL2.RW=1, SCR_EL3=#x501, and ERETs to NS EL1h.
;;;;   - Stage 3 (CCPLEX Core 0 NS EL1h Horizon Kernel): enables 4 KiB-granule split MMU
;;;;     (TTBR0 ASID=1 + TTBR1, collision-free (va >> 12) & #x3F TLB slots; maps GICD, GICC,
;;;;     IRAM #x40020000, and DC-A #x54200000 in TTBR1), enables GICv2 SPI 73 (DC VBlank,
;;;;     INTID 105), installs VBAR_EL1 with SVC handler (SVC #1 nests SMC #1 to EL3; SVC #2
;;;;     enables DC VBlank; SVC #3 writes #xD1400000 to IRAM mailbox #x40020004) and IRQ
;;;;     handler (CMP w11, #1023; B.EQ, acks DC VBlank + GICC_EOIR, increments vblank-cnt),
;;;;     and drops to NS EL0t (SPSR_EL1=0, IRQ unmasked, SP_EL0, TPIDRRO_EL0=#xC0001400).
;;;;   - Stage 4 (CCPLEX Core 0 NS EL0t Userland): calls SVC #1 (x0=#x00001400) -> verifies
;;;;     x0==#xE3141400, calls SVC #2 -> spins until vblank-cnt==1 (no WFI), calls SVC #3
;;;;     (x0=#xD1400000) to notify BPMP, writes #xD1400000 to shared RAM, and parks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-bpmp-horizon-el0-cold-boot
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-bpmp-horizon-el0-cold-boot)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+             #xFFFFFFFF)
(defconstant +iram-code+       #x40010000)
(defconstant +iram-lit+        #x40010800)
(defconstant +iram-mbox+       #x40020000)
(defconstant +gicd+            #x50041000)
(defconstant +gicc+            #x50042000)
(defconstant +dc+              #x54200000)
(defconstant +res-sema+        #x60001000)
(defconstant +car+             #x60006000)
(defconstant +flow+            #x60007000)
(defconstant +sb+              #x6000C200)
(defconstant +pmc+             #x7000E400)
(defconstant +se+              #x70012000)

;; TZRAM layout (Secure EL3)
(defconstant +tzram-c0+        #x7C010000)
(defconstant +vbar-el3+        #x7C011000)
(defconstant +el3-smc-handler+ #x7C012000)
(defconstant +sp-el3-c0+       #x7C013000)

;; Physical DRAM layout (EL1 code shares 4 KiB page #x80010000, slot #x10)
(defconstant +el1-boot-pa+     #x80010000)
(defconstant +el1-high-pa+     #x80010400)
(defconstant +el1-svc-pa+      #x80010800)
(defconstant +el1-irq-pa+      #x80010C00)
(defconstant +vbar-el1-pa+     #x80014000)
(defconstant +sp-el1-pa+       #x80016800)
(defconstant +shared-pa+       #x80020000)

;; EL0 backing physical pages
(defconstant +el0-code-pa+     #x80032000)
(defconstant +el0-stk-pa+      #x80034000)

;; Split Stage-1 MMU page tables (4 KiB granule, T0SZ=25, T1SZ=25, AS=0)
(defconstant +pt0-l1+          #x80040000)
(defconstant +pt0-l2-lo+       #x80041000)
(defconstant +pt0-l3-lo+       #x80042000)
(defconstant +pt0-l2-id+       #x80043000)
(defconstant +pt0-l3-id+       #x80044000)
(defconstant +pt1-l1+          #x80060000)
(defconstant +pt1-l2+          #x80061000)
(defconstant +pt1-l3+          #x80062000)
(defconstant +ttbr0-asid1+     #x0001000080040000)

;; Virtual addresses (unique (va >> 12) & #x3F TLB slots:
;;   EL0: #x02 (code), #x04 (stack), #x05 (shared)
;;   EL1: #x10 (boot/high/svc/irq), #x14 (VBAR_EL1), #x16 (SP_EL1),
;;        #x20 (shared), #x21 (GICD), #x22 (GICC), #x23 (IRAM mbox), #x24 (DC-A))
(defconstant +va-el1-high+     #xFFFFFFFF80010400)
(defconstant +va-el1-svc+      #xFFFFFFFF80010800)
(defconstant +va-el1-irq+      #xFFFFFFFF80010C00)
(defconstant +va-vbar-el1+     #xFFFFFFFF80014000)
(defconstant +va-sp-el1+       #xFFFFFFFF80016800)
(defconstant +va-shared+       #xFFFFFFFF80020000)
(defconstant +va-gicd+         #xFFFFFFFF80021000)
(defconstant +va-gicc+         #xFFFFFFFF80022000)
(defconstant +va-iram-mbox+    #xFFFFFFFF80023000)
(defconstant +va-dc+           #xFFFFFFFF80024000)

(defconstant +va-el0-code+     #x0000000000402000)
(defconstant +va-el0-sp+       #x0000000000404F00)
(defconstant +va-el0-shared+   #x0000000000405000)

;; Page-table descriptor attributes (4 KiB granule, SH=3 IS, AF=1)
(defconstant +pte-table+       #x003)
(defconstant +pte-el1-rw+      #x703)
(defconstant +pte-el1-ro+      #x783)
(defconstant +pte-el1-dev+     #x703)
(defconstant +pte-el0-rw-ng+   #xF43)

;; System register constants
(defconstant +cntfrq-19m2+     19200000)
(defconstant +tcr-val+         #x0000000080190019)
(defconstant +mair-val+        #x00000000000000FF)
(defconstant +sctlr-on+        #x00001005)
(defconstant +scr-el3-ns+      #x00000501) ; RW=1 | HCE=1 | NS=1
(defconstant +hcr-el2-rw+      #x80000000)
(defconstant +spsr-el1h+       #x000003C5)
(defconstant +spsr-el0t+       #x00000000)

;; Device constants
(defconstant +se-kta0+         #x284)     ; SE_CRYPTO_KEYTABLE_ACCESS[0]
(defconstant +dc-cmd-disp+     #xC8)      ; DC_CMD_DISPLAY_COMMAND (word #x32)
(defconstant +dc-int-stat+     #xDC)      ; DC_CMD_INT_STATUS (word #x37)
(defconstant +dc-int-en+       #xE4)      ; DC_CMD_INT_ENABLE (word #x39)
(defconstant +dc-vblank-intid+ 105)       ; SPI 73 = INTID 105

;; Protocol magics & sentinels
(defconstant +bpmp-handoff+    #xB1400001)
(defconstant +bpmp-done+       #xB140D00E)
(defconstant +el0-done+        #xD1400000)
(defconstant +smc-arg+         #x00001400)
(defconstant +smc-xor-key+     #xE3140000)
(defconstant +smc-expect+      #xE3141400)
(defconstant +tpidrro-tag+     #xC0001400)
(defconstant +fail-mark+       #xBAD14000)

;; Shared RAM offsets (+shared-pa+ / +va-shared+ / +va-el0-shared+)
(defconstant +off-el3-cur+     #x00)
(defconstant +off-el1-cur+     #x04)
(defconstant +off-el0-cur+     #x08)
(defconstant +off-el3-handoff+ #x0C)
(defconstant +off-se-lock1+    #x10)
(defconstant +off-se-lock2+    #x14)
(defconstant +off-esr-el3+     #x18)
(defconstant +off-esr-el1+     #x1C)
(defconstant +off-svc-cnt+     #x20)
(defconstant +off-smc-cnt+     #x24)
(defconstant +off-smc-reply+   #x28)
(defconstant +off-dc-req+      #x2C)
(defconstant +off-vblank-cnt+  #x30)
(defconstant +off-vblank-iar+  #x34)
(defconstant +off-dc-intsts+   #x38)
(defconstant +off-el0-tpidrro+ #x3C)
(defconstant +off-el0-done+    #x40)
(defconstant +off-fault-cnt+   #x44)
(defconstant +off-fault-esr+   #x48)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun w64 (pa v)
  (declare (type u64 pa v))
  (w32 pa (logand v +all+))
  (w32 (+ pa 4) (logand (ash v -32) +all+)))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

;; ARM7TDMI instruction encoders
(defun arm-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-cmp (rn rm)
  (declare (type u32 rn rm))
  (logior #xE1500000 (ash rn 16) rm))
(defun arm-b-ne-to (from target)
  (declare (type u64 from target))
  (logior #x1A000000 (logand (ash (- target (+ from 8)) -2) #xFFFFFF)))

(defconstant +arm-b-self+ #xEAFFFFFE)

;; AArch64 instruction encoders
(defun a64-movz (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-addw-imm (rd rn imm12)
  (declare (type u32 rd rn imm12))
  (logior #x11000000 (ash (logand imm12 #xFFF) 10) (ash rn 5) rd))
(defun a64-and-w-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x0A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-eor-w-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x4A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-lsr-w-26 (rd rn)
  (declare (type u32 rd rn))
  (logior #x531A7C00 (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm12)
  (declare (type u32 rn imm12))
  (logior #x7100001F (ash (logand imm12 #xFFF) 10) (ash rn 5)))
(defun a64-cmp-w-reg (rn rm)
  (declare (type u32 rn rm))
  (logior #x6B00001F (ash rm 16) (ash rn 5)))
(defun a64-mov-sp (rt)
  (declare (type u32 rt))
  (logior #x9100001F (ash rt 5)))
(defun a64-b (off)
  (declare (type fixnum off))
  (logior #x14000000 (logand off #x3FFFFFF)))
(defun a64-b-eq (off)
  (declare (type fixnum off))
  (logior #x54000000 (ash (logand off #x7FFFF) 5) 0))
(defun a64-b-ne (off)
  (declare (type fixnum off))
  (logior #x54000000 (ash (logand off #x7FFFF) 5) 1))
(defun a64-br (rn)
  (declare (type u32 rn))
  (logior #xD61F0000 (ash rn 5)))
(defun a64-svc (imm16)
  (declare (type u32 imm16))
  (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-smc (imm16)
  (declare (type u32 imm16))
  (logior #xD4000003 (ash (logand imm16 #xFFFF) 5)))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))

(defun a64-msr-cntfrq-el0 (rt)  (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-msr-tpidrro-el0 (rt) (declare (type u32 rt)) (logior #xD51BD060 rt))
(defun a64-mrs-tpidrro-el0 (rt) (declare (type u32 rt)) (logior #xD53BD060 rt))
(defun a64-mrs-currentel (rt)   (declare (type u32 rt)) (logior #xD5384240 rt))
(defun a64-msr-sp-el0 (rt)      (declare (type u32 rt)) (logior #xD5184100 rt))

(defun a64-msr-vbar-el3 (rt)    (declare (type u32 rt)) (logior #xD51EC000 rt))
(defun a64-msr-scr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-mrs-esr-el3 (rt)     (declare (type u32 rt)) (logior #xD53E5200 rt))
(defun a64-msr-hcr-el2 (rt)     (declare (type u32 rt)) (logior #xD51C1100 rt))

(defun a64-msr-vbar-el1 (rt)    (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-spsr-el1 (rt)    (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)     (declare (type u32 rt)) (logior #xD5184020 rt))
(defun a64-mrs-esr-el1 (rt)     (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-mair-el1 (rt)    (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)   (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)   (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)     (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)   (declare (type u32 rt)) (logior #xD5181000 rt))

(defconstant +insn-dsb-ish+ #xD5033B9F)
(defconstant +insn-isb+     #xD5033FDF)
(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-wfi+     #xD503207F)

(defparameter *emit-pc* 0)

(defun emit-at (addr)
  (declare (type u64 addr))
  (setq *emit-pc* addr))

(defun emit (insn)
  (declare (type u32 insn))
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (declare (type u32 rd val))
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (declare (type u32 hi))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-imm64 (rd val)
  (declare (type u32 rd) (type u64 val))
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((w1 (logand (ash val -16) #xFFFF))
        (w2 (logand (ash val -32) #xFFFF))
        (w3 (logand (ash val -48) #xFFFF)))
    (declare (type u32 w1 w2 w3))
    (when (/= w1 0) (emit (a64-movk rd w1 1)))
    (when (/= w2 0) (emit (a64-movk rd w2 2)))
    (when (/= w3 0) (emit (a64-movk rd w3 3)))))

(defun emit-mmio-w32 (base-reg off val)
  (declare (type u32 base-reg off val))
  (emit-imm32 13 val)
  (emit (a64-strw 13 base-reg off)))

(defun patch-b (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b (ash (- target-pa branch-pa) -2))))

(defun patch-b-eq (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b-eq (ash (- target-pa branch-pa) -2))))

(defun patch-b-ne (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b-ne (ash (- target-pa branch-pa) -2))))

(defun emit-fault-park (shared-addr is-va esr-insn)
  (declare (type u64 shared-addr) (type boolean is-va) (type u32 esr-insn))
  (if is-va
      (emit-imm64 10 shared-addr)
      (emit-imm32 10 (logand shared-addr +all+)))
  (emit (a64-ldrw 11 10 +off-fault-cnt+))
  (emit (a64-addw-imm 11 11 1))
  (emit (a64-strw 11 10 +off-fault-cnt+))
  (emit esr-insn)
  (emit (a64-strw 11 10 +off-fault-esr+))
  (emit +insn-dsb-ish+)
  (emit +insn-wfi+)
  (emit (a64-b -1)))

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

;; Stage 1 (BPMP ARM7TDMI in IRAM)
(defun emit-bpmp-program ()
  (put-bpmp-lits (list (+ +res-sema+ #x04)              ; 0: SHRD_SMP_SET
                       (+ +res-sema+ #x08)              ; 1: SHRD_SMP_CLR
                       1                                ; 2: semaphore bit 0
                       +iram-mbox+                      ; 3: IRAM mbox +0 (handoff)
                       +bpmp-handoff+                   ; 4: #xB1400001
                       (+ +flow+ #x40)                  ; 5: FLOW_CTLR_RAM_REPAIR
                       (+ +pmc+ #x30)                   ; 6: PMC_PWRGATE_TOGGLE
                       #x100                            ; 7: CRAIL
                       #x10F                            ; 8: C0NC
                       #x10E                            ; 9: CE0
                       (+ +sb+ #x30)                    ; 10: SB_AA64_RESET_LOW
                       (logior +tzram-c0+ 1)            ; 11: TZRAM | 1
                       (+ +sb+ #x34)                    ; 12: SB_AA64_RESET_HIGH
                       0                                ; 13: 0
                       (+ +car+ #x454)                  ; 14: RST_CPUG_CMPLX_CLR
                       (logior 1 (ash 1 16) (ash 1 29)) ; 15: release CPU0
                       (+ +iram-mbox+ #x04)             ; 16: IRAM mbox +4 (EL0 done)
                       +el0-done+                       ; 17: #xD1400000
                       (+ +iram-mbox+ #x08)             ; 18: IRAM mbox +8 (BPMP done)
                       +bpmp-done+                      ; 19: #xB140D00E
                       (+ +flow+ #x04)                  ; 20: FLOW_CTLR_HALT_COP_EVENTS
                       #x40000000))                     ; 21: HALT mode 2
  (emit-at +iram-code+)
  ;; R0 = +iram-lit+ (#x40010800)
  (emit #xE3A00101)                     ; MOV R0, #0x40000000
  (emit #xE3800801)                     ; ORR R0, R0, #0x00010000
  (emit #xE3800C08)                     ; ORR R0, R0, #0x00000800
  ;; Acquire RES_SEMA bit 0 and publish handoff magic
  (emit-bpmp-store-lit 0 2)             ; SHRD_SMP_SET = 1
  (emit-bpmp-store-lit 3 4)             ; *#x40020000 = #xB1400001
  ;; Power up CCPLEX Core 0 and release from reset
  (emit-bpmp-store-lit 5 2)             ; FLOW_CTLR_RAM_REPAIR = 1
  (emit-bpmp-store-lit 6 7)             ; power on CRAIL
  (emit-bpmp-store-lit 6 8)             ; power on C0NC
  (emit-bpmp-store-lit 6 9)             ; power on CE0
  (emit-bpmp-store-lit 10 11)           ; SB_AA64_RESET_LOW = TZRAM | 1
  (emit-bpmp-store-lit 12 13)           ; SB_AA64_RESET_HIGH = 0
  (emit-bpmp-store-lit 14 15)           ; CAR RST_CPUG_CMPLX_CLR = release CPU0
  ;; Poll IRAM mailbox +4 until EL0 completion magic (#xD1400000)
  (emit (arm-ldr 1 0 (* 4 16)))         ; R1 = #x40020004
  (emit (arm-ldr 3 0 (* 4 17)))         ; R3 = #xD1400000
  (let ((poll-pc *emit-pc*))
    (declare (type u64 poll-pc))
    (emit (arm-ldr 2 1 0))              ; R2 = *#x40020004
    (emit (arm-cmp 2 3))                ; CMP R2, R3
    (emit (arm-b-ne-to *emit-pc* poll-pc)))
  ;; Write BPMP completion marker, release RES_SEMA bit 0, halt COP, park
  (emit-bpmp-store-lit 18 19)           ; *#x40020008 = #xB140D00E
  (emit-bpmp-store-lit 1 2)             ; SHRD_SMP_CLR = 1
  (emit-bpmp-store-lit 20 21)           ; FLOW_CTLR_HALT_COP_EVENTS = #x40000000
  (emit +arm-b-self+))

(defun build-page-tables ()
  (dotimes (i 512)
    (declare (type u32 i))
    (w64 (+ +pt0-l1+    (* i 8)) 0)
    (w64 (+ +pt0-l2-lo+ (* i 8)) 0)
    (w64 (+ +pt0-l3-lo+ (* i 8)) 0)
    (w64 (+ +pt0-l2-id+ (* i 8)) 0)
    (w64 (+ +pt0-l3-id+ (* i 8)) 0)
    (w64 (+ +pt1-l1+    (* i 8)) 0)
    (w64 (+ +pt1-l2+    (* i 8)) 0)
    (w64 (+ +pt1-l3+    (* i 8)) 0))
  ;; TTBR0_EL1 (ASID=1): EL0 code/stack/shared + temporary EL1 identity page
  (w64 (+ +pt0-l1+    (* 0 8))    (logior +pt0-l2-lo+  +pte-table+))
  (w64 (+ +pt0-l2-lo+ (* 2 8))    (logior +pt0-l3-lo+  +pte-table+))
  (w64 (+ +pt0-l3-lo+ (* 2 8))    (logior +el0-code-pa+ +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 4 8))    (logior +el0-stk-pa+  +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 5 8))    (logior +shared-pa+   +pte-el0-rw-ng+))
  (w64 (+ +pt0-l1+    (* 2 8))    (logior +pt0-l2-id+  +pte-table+))
  (w64 (+ +pt0-l2-id+ (* 0 8))    (logior +pt0-l3-id+  +pte-table+))
  (w64 (+ +pt0-l3-id+ (* #x10 8)) (logior +el1-boot-pa+ +pte-el1-ro+))
  ;; TTBR1_EL1 (T1SZ=25): kernel high VA #xFFFFFFFF_80000000 is L1[#x1FE]
  (w64 (+ +pt1-l1+ (* #x1FE 8)) (logior +pt1-l2+      +pte-table+))
  (w64 (+ +pt1-l2+ (* 0 8))     (logior +pt1-l3+      +pte-table+))
  (w64 (+ +pt1-l3+ (* #x10 8))  (logior +el1-boot-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x14 8))  (logior +vbar-el1-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x16 8))  (logior #x80016000    +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x20 8))  (logior +shared-pa+   +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x21 8))  (logior +gicd+        +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x22 8))  (logior +gicc+        +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x23 8))  (logior +iram-mbox+   +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x24 8))  (logior +dc+          +pte-el1-dev+)))

;; Stage 2: CCPLEX Core 0 Secure EL3 SecMon at +tzram-c0+
(defun emit-el3 ()
  (emit-at +tzram-c0+)
  (emit-imm32 10 +sp-el3-c0+)
  (emit (a64-mov-sp 10))
  (emit-imm32 23 +shared-pa+)
  (emit (a64-mrs-currentel 10))
  (emit (a64-strw 10 23 +off-el3-cur+))
  ;; Read BPMP handoff magic from IRAM mailbox #x40020000
  (emit-imm32 10 +iram-mbox+)
  (emit (a64-ldrw 11 10 0))
  (emit (a64-strw 11 23 +off-el3-handoff+))
  ;; Sticky-lock SE keyslot 0 to #x7C and verify sticky write #x7F
  (emit-imm32 19 +se+)
  (emit-mmio-w32 19 +se-kta0+ #x7C)
  (emit (a64-ldrw 11 19 +se-kta0+))
  (emit (a64-strw 11 23 +off-se-lock1+))
  (emit-mmio-w32 19 +se-kta0+ #x7F)
  (emit (a64-ldrw 11 19 +se-kta0+))
  (emit (a64-strw 11 23 +off-se-lock2+))
  ;; Install VBAR_EL3
  (emit-imm32 10 +vbar-el3+)
  (emit (a64-msr-vbar-el3 10))
  ;; Configure GICv2 Secure distributor/CPU interface: Group 1, CTLR=3, PMR=#xFF
  (emit-imm32 21 +gicd+)
  (emit-imm32 22 +gicc+)
  (emit-mmio-w32 21 #x080 #xFFFFFFFF)
  (emit-mmio-w32 21 #x084 #xFFFFFFFF)
  (emit-mmio-w32 21 #x088 #xFFFFFFFF)
  (emit-mmio-w32 21 #x08C #xFFFFFFFF)
  (emit-mmio-w32 21 #x000 #x00000003)
  (emit-mmio-w32 22 #x004 #x000000FF)
  (emit-mmio-w32 22 #x000 #x00000003)
  ;; CNTFRQ_EL0, HCR_EL2.RW=1, SCR_EL3=#x501, ERET to NS EL1h
  (emit-imm32 10 +cntfrq-19m2+)
  (emit (a64-msr-cntfrq-el0 10))
  (emit-imm32 10 +hcr-el2-rw+)
  (emit (a64-msr-hcr-el2 10))
  (emit-imm32 10 +scr-el3-ns+)
  (emit (a64-msr-scr-el3 10))
  (emit-imm32 10 +spsr-el1h+)
  (emit (a64-msr-spsr-el3 10))
  (emit-imm32 10 +el1-boot-pa+)
  (emit (a64-msr-elr-el3 10))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; VBAR_EL3: slot 8 (+0x400) -> SMC handler
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el3+ (* slot #x80)))
    (if (= slot 8)
        (progn
          (emit-imm32 10 +el3-smc-handler+)
          (emit (a64-br 10)))
        (emit-fault-park +shared-pa+ nil (a64-mrs-esr-el3 11))))

  ;; EL3 SMC handler (EC == #x17, SMC #1 returns x0 ^ #xE3140000)
  (emit-at +el3-smc-handler+)
  (let ((b-bad-ec 0) (b-bad-imm 0))
    (declare (type u64 b-bad-ec b-bad-imm))
    (emit (a64-mrs-esr-el3 10))
    (emit-imm32 12 +shared-pa+)
    (emit (a64-strw 10 12 +off-esr-el3+))
    (emit (a64-lsr-w-26 11 10))
    (emit (a64-cmp-w-imm 11 #x17))
    (setq b-bad-ec *emit-pc*)
    (emit (a64-b-ne 0))
    (emit-imm32 13 #xFFFF)
    (emit (a64-and-w-reg 11 10 13))
    (emit (a64-cmp-w-imm 11 1))
    (setq b-bad-imm *emit-pc*)
    (emit (a64-b-ne 0))
    ;; Return x0 ^ #xE3140000, increment smc-cnt, ERET
    (emit-imm32 13 +smc-xor-key+)
    (emit (a64-eor-w-reg 0 0 13))
    (emit (a64-ldrw 13 12 +off-smc-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-smc-cnt+))
    (emit +insn-eret+)
    (let ((bad-pa *emit-pc*))
      (declare (type u64 bad-pa))
      (patch-b-ne b-bad-ec bad-pa)
      (patch-b-ne b-bad-imm bad-pa)
      (emit-fault-park +shared-pa+ nil (a64-mrs-esr-el3 11)))))

;; Stage 3: CCPLEX Core 0 NS EL1h Horizon Kernel
(defun emit-el1 ()
  ;; Low-PA trampoline: enable split MMU and jump to high VA
  (emit-at +el1-boot-pa+)
  (emit-imm64 10 +mair-val+)
  (emit (a64-msr-mair-el1 10))
  (emit-imm64 10 +tcr-val+)
  (emit (a64-msr-tcr-el1 10))
  (emit-imm64 10 +ttbr0-asid1+)
  (emit (a64-msr-ttbr0-el1 10))
  (emit-imm64 10 +pt1-l1+)
  (emit (a64-msr-ttbr1-el1 10))
  (emit +insn-isb+)
  (emit-imm32 10 +sctlr-on+)
  (emit (a64-msr-sctlr-el1 10))
  (emit +insn-isb+)
  (emit-imm64 10 +va-el1-high+)
  (emit (a64-br 10))

  ;; High-VA EL1 init
  (emit-at +el1-high-pa+)
  (emit-imm64 10 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 10))
  (emit-imm64 10 +va-sp-el1+)
  (emit (a64-mov-sp 10))
  (emit-imm64 12 +va-shared+)
  (emit (a64-mrs-currentel 10))
  (emit (a64-strw 10 12 +off-el1-cur+))
  ;; Enable GICv2 SPI 73 (INTID 105 = 32*3 + 9) -> CPU 0
  (emit-imm64 16 +va-gicd+)
  (emit-mmio-w32 16 #x10C (ash 1 9))
  (emit-mmio-w32 16 #x868 (ash 1 8))
  ;; Drop to NS EL0t (SPSR_EL1=0, IRQ unmasked)
  (emit-imm64 10 +va-el0-sp+)
  (emit (a64-msr-sp-el0 10))
  (emit-imm32 10 +tpidrro-tag+)
  (emit (a64-msr-tpidrro-el0 10))
  (emit-imm32 10 +spsr-el0t+)
  (emit (a64-msr-spsr-el1 10))
  (emit-imm64 10 +va-el0-code+)
  (emit (a64-msr-elr-el1 10))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; VBAR_EL1: slot 8 (+0x400) -> SVC; slots 5 (+0x280) & 9 (+0x480) -> IRQ
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el1-pa+ (* slot #x80)))
    (cond
      ((= slot 8)
       (emit-imm64 10 +va-el1-svc+)
       (emit (a64-br 10)))
      ((or (= slot 5) (= slot 9))
       (emit-imm64 11 +va-el1-irq+)
       (emit (a64-br 11)))
      (t
       (emit-fault-park +va-shared+ t (a64-mrs-esr-el1 11)))))

  ;; High-VA EL1 SVC handler (EC == #x15; never unmask IRQ before ERET)
  (emit-at +el1-svc-pa+)
  (let ((b-bad-ec 0) (b-not-1 0) (b-not-2 0) (b-not-3 0)
        (b-done-1 0) (b-done-2 0))
    (declare (type u64 b-bad-ec b-not-1 b-not-2 b-not-3 b-done-1 b-done-2))
    (emit (a64-mrs-esr-el1 10))
    (emit-imm64 12 +va-shared+)
    (emit (a64-strw 10 12 +off-esr-el1+))
    (emit (a64-lsr-w-26 11 10))
    (emit (a64-cmp-w-imm 11 #x15))
    (setq b-bad-ec *emit-pc*)
    (emit (a64-b-ne 0))
    (emit-imm32 13 #xFFFF)
    (emit (a64-and-w-reg 11 10 13))

    ;; SVC #1: nest SMC #1 to EL3 SecMon (preserves x0 return value)
    (emit (a64-cmp-w-imm 11 1))
    (setq b-not-1 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-smc 1))
    (emit-imm64 12 +va-shared+)
    (emit (a64-ldrw 13 12 +off-svc-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-svc-cnt+))
    (setq b-done-1 *emit-pc*)
    (emit (a64-b 0))

    ;; SVC #2: enable DC-A C_DISPLAY + V_BLANK/FRAME_END IRQ and signal dc-req
    (patch-b-ne b-not-1 *emit-pc*)
    (emit (a64-cmp-w-imm 11 2))
    (setq b-not-2 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit-imm64 16 +va-dc+)
    (emit-mmio-w32 16 +dc-cmd-disp+ #x20)
    (emit-mmio-w32 16 +dc-int-en+ #x06)
    (emit-mmio-w32 12 +off-dc-req+ 1)
    (emit (a64-ldrw 13 12 +off-svc-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-svc-cnt+))
    (emit-imm32 0 0)
    (setq b-done-2 *emit-pc*)
    (emit (a64-b 0))

    ;; SVC #3: write EL0 done magic (x0) to IRAM mailbox #x40020004 for BPMP
    (patch-b-ne b-not-2 *emit-pc*)
    (emit (a64-cmp-w-imm 11 3))
    (setq b-not-3 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit-imm64 16 +va-iram-mbox+)
    (emit (a64-strw 0 16 #x04))
    (emit (a64-ldrw 13 12 +off-svc-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-svc-cnt+))
    (emit-imm32 0 0)

    (let ((eret-pa *emit-pc*))
      (declare (type u64 eret-pa))
      (patch-b b-done-1 eret-pa)
      (patch-b b-done-2 eret-pa)
      (emit +insn-eret+))

    (let ((bad-pa *emit-pc*))
      (declare (type u64 bad-pa))
      (patch-b-ne b-bad-ec bad-pa)
      (patch-b-ne b-not-3 bad-pa)
      (emit-fault-park +va-shared+ t (a64-mrs-esr-el1 11))))

  ;; High-VA EL1 IRQ handler (uses w11 + x25..x29, preserves EL0 x0..x10 / x19)
  (emit-at +el1-irq-pa+)
  (let ((b-spur 0) (b-unexp 0) (b-eoir 0))
    (declare (type u64 b-spur b-unexp b-eoir))
    (emit-imm64 28 +va-gicc+)
    (emit-imm64 29 +va-shared+)
    (emit (a64-ldrw 11 28 #x0C))        ; w11 = GICC_IAR
    (emit (a64-cmp-w-imm 11 1023))      ; spurious check
    (setq b-spur *emit-pc*)
    (emit (a64-b-eq 0))
    (emit (a64-cmp-w-imm 11 +dc-vblank-intid+))
    (setq b-unexp *emit-pc*)
    (emit (a64-b-ne 0))
    ;; DC VBlank (SPI 73, INTID 105): record IAR, increment count, W1C DC INT_STATUS
    (emit (a64-strw 11 29 +off-vblank-iar+))
    (emit (a64-ldrw 26 29 +off-vblank-cnt+))
    (emit (a64-addw-imm 26 26 1))
    (emit (a64-strw 26 29 +off-vblank-cnt+))
    (emit-imm64 26 +va-dc+)
    (emit (a64-ldrw 25 26 +dc-int-stat+))
    (emit (a64-strw 25 26 +dc-int-stat+))
    (emit (a64-strw 25 29 +off-dc-intsts+))
    (setq b-eoir *emit-pc*)
    (emit (a64-b 0))
    ;; Unexpected INTID
    (patch-b-ne b-unexp *emit-pc*)
    (emit (a64-ldrw 26 29 +off-fault-cnt+))
    (emit (a64-addw-imm 26 26 1))
    (emit (a64-strw 26 29 +off-fault-cnt+))
    (emit (a64-strw 11 29 +off-fault-esr+))
    ;; EOIR with full w11
    (patch-b b-eoir *emit-pc*)
    (emit (a64-strw 11 28 #x10))
    (patch-b-eq b-spur *emit-pc*)
    (emit +insn-eret+)))

;; Stage 4: CCPLEX Core 0 NS EL0t Userland
(defun emit-el0 ()
  (emit-at +el0-code-pa+)
  (let ((loop-spin 0) (b-fail 0))
    (declare (type u64 loop-spin b-fail))
    (emit-imm64 19 +va-el0-shared+)
    (emit-imm32 10 0)
    (emit (a64-strw 10 19 +off-el0-cur+))
    (emit (a64-mrs-tpidrro-el0 10))
    (emit (a64-strw 10 19 +off-el0-tpidrro+))
    ;; SVC #1 -> EL1 -> SMC #1 -> EL3 -> check x0 == #xE3141400
    (emit-imm32 0 +smc-arg+)
    (emit (a64-svc 1))
    (emit (a64-strw 0 19 +off-smc-reply+))
    (emit-imm32 1 +smc-expect+)
    (emit (a64-cmp-w-reg 0 1))
    (setq b-fail *emit-pc*)
    (emit (a64-b-ne 0))
    ;; SVC #2 -> enable DC VBlank, spin until vblank-cnt == 1 (no WFI)
    (emit (a64-svc 2))
    (setq loop-spin *emit-pc*)
    (emit (a64-ldrw 2 19 +off-vblank-cnt+))
    (emit (a64-cmp-w-imm 2 1))
    (emit (a64-b-ne (ash (- loop-spin *emit-pc*) -2)))
    ;; SVC #3 -> signal EL0 done (#xD1400000) to IRAM mailbox #x40020004 for BPMP
    (emit-imm32 0 +el0-done+)
    (emit (a64-svc 3))
    (emit-imm32 2 +el0-done+)
    (emit (a64-strw 2 19 +off-el0-done+))
    (emit (a64-b 0))
    ;; Failure path
    (patch-b-ne b-fail *emit-pc*)
    (emit-imm32 2 +fail-mark+)
    (emit (a64-strw 2 19 +off-el0-done+))
    (emit (a64-b 0))))

(defun run-test ()
  (soc-reset)
  (dotimes (i 32)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0))
  (dotimes (i 4)
    (declare (type u32 i))
    (w32 (+ +iram-mbox+ (* i 4)) 0))
  (build-page-tables)
  (emit-bpmp-program)
  (emit-el3)
  (emit-el1)
  (emit-el0)
  (bpmp-reset +iram-code+)
  ;; Coupled bounded stepping loop: BPMP + CCPLEX together until BOTH complete
  (let ((steps 0) (dc-fired 0))
    (declare (type u32 steps dc-fired))
    (loop while (and (< steps 3000)
                     (not (and (= (r32 (+ +iram-mbox+ #x08)) +bpmp-done+)
                               (= (sys.nx.soc::flow-cop-halted-p) 1)
                               (= (r32 (+ +shared-pa+ +off-el0-done+)) +el0-done+))))
          do (sys.nx.bpmp:bpmp-sync-lines)
             (when (= (sys.nx.soc::flow-cop-halted-p) 0)
               (isa.a32::arm-step-of isa.a32::arm7tdmi sys.nx.bpmp::*bpmp*))
             (sys.nx.ccplex::ccplex-step)
             (when (and (= dc-fired 0) (= (r32 (+ +shared-pa+ +off-dc-req+)) 1))
               (setq dc-fired 1)
               (sys.nx.soc::soc-advance sys.nx.soc::+frame-us+)
               (sys.nx.soc::soc-irqs))
             (setq steps (+ steps 1))))
  (sys.nx.soc::soc-irqs)
  (check "BPMP handoff magic, RES_SEMA, and completion marker matched"
         (list (r32 +iram-mbox+)
               (r32 (+ +shared-pa+ +off-el3-handoff+))
               (r32 (+ +iram-mbox+ #x04))
               (r32 (+ +iram-mbox+ #x08))
               (r32 +res-sema+)
               (sys.nx.soc::flow-cop-halted-p))
         (list +bpmp-handoff+ +bpmp-handoff+ +el0-done+ +bpmp-done+ 0 1))
  (check "privilege levels visited (EL3=12, EL1=4, EL0=0)"
         (list (r32 (+ +shared-pa+ +off-el3-cur+))
               (r32 (+ +shared-pa+ +off-el1-cur+))
               (r32 (+ +shared-pa+ +off-el0-cur+))
               (sys.nx.ccplex::a64-el (aref sys.nx.ccplex::*ccplex* 0)))
         '(12 4 0 0))
  (check "SE keyslot 0 sticky lock (#x7C) persisted"
         (list (r32 (+ +shared-pa+ +off-se-lock1+))
               (r32 (+ +shared-pa+ +off-se-lock2+))
               (r32 (+ +se+ +se-kta0+)))
         '(#x7C #x7C #x7C))
  (check "SVC/SMC counts, ECs, and nested SMC reply matched"
         (list (r32 (+ +shared-pa+ +off-svc-cnt+))
               (r32 (+ +shared-pa+ +off-smc-cnt+))
               (logand (ash (r32 (+ +shared-pa+ +off-esr-el1+)) -26) #x3F)
               (logand (ash (r32 (+ +shared-pa+ +off-esr-el3+)) -26) #x3F)
               (r32 (+ +shared-pa+ +off-smc-reply+)))
         (list 3 1 #x15 #x17 +smc-expect+))
  (check "DC VBlank SPI 73 (INTID 105) acked and cleared"
         (list (r32 (+ +shared-pa+ +off-vblank-cnt+))
               (r32 (+ +shared-pa+ +off-vblank-iar+))
               (logand (r32 (+ +shared-pa+ +off-dc-intsts+)) #x06)
               (logand (r32 (+ +dc+ +dc-int-stat+)) #x06))
         '(1 105 #x06 0))
  (check "TPIDRRO_EL0 preserved in EL0 and EL0 done marker set"
         (list (r32 (+ +shared-pa+ +off-el0-tpidrro+))
               (r32 (+ +shared-pa+ +off-el0-done+)))
         (list +tpidrro-tag+ +el0-done+))
  (check "zero unexpected faults and gic-irq == 0"
         (list (r32 (+ +shared-pa+ +off-fault-cnt+))
               (dev.irq.gic:gic-irq sys.nx.soc::*gic* 0))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(run-test)
(format t "nx_bpmp_horizon_el0_cold_boot: all passed~%")
