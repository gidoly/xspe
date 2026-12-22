;;;; ccplex_bpmp_coldboot_smp.lisp - Coupled BPMP (ARM7TDMI bpmp-run-frame) ->
;;;; CCPLEX (AArch64 ccplex-step) coldboot bring-up: BPMP checks MC_EMEM_CFG,
;;;; acquires RES_SEMA/ARB_SEMA, stages IRAM/TZRAM handoff mailbox, sets and locks
;;;; SB_AA64_RESET_LOW/HIGH with NS_RST_VEC_WR_DIS, powers on CRAIL/C0NC/CE0 via
;;;; PMC_PWRGATE_TOGGLE + CAR RST_CPUG_CMPLX_CLR, polls for SMP4 completion;
;;;; CCPLEX Core 0 boots at EL3, configures GICD_IGROUPR0 in Secure EL3, brings
;;;; up secondary Cores 1..3 via PMC/SB/CAR, verifies NS write lock on SB, sends
;;;; GICD_SGIR SGI 5 IPI to wake Cores 1..3 from WFI with GICC_IAR/EOIR and
;;;; LDXR/STXR counters, and notifies BPMP to release semaphores.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-bpmp-coldboot-smp
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-ccplex-bpmp-coldboot-smp)

(defconstant +all+        #xFFFFFFFF)
(defconstant +iram-code+  #x40010000)
(defconstant +iram-lit+   #x40010800)
(defconstant +iram-out+   #x40010900)
(defconstant +iram-mbox+  #x40020000)
(defconstant +res-sema+   #x60001000)
(defconstant +arb-sema+   #x60002000)
(defconstant +car+        #x60006000)
(defconstant +flow+       #x60007000)
(defconstant +sb+         #x6000C000)
(defconstant +pmc+        #x7000E400)
(defconstant +mc-emem+    #x70019050)
(defconstant +gicd+       #x50041000)
(defconstant +gicc+       #x50042000)
(defconstant +tzram+      #x7C010000)
(defconstant +tzram-sec+  #x7C010100)
(defconstant +tzram-mbox+ #x7C01F000)

;; DRAM layout (NS EL1h code, per-core VBAR/SP, shared state)
(defconstant +el1-core0+  #x80010000)
(defconstant +el1-sec+    #x80010200)
(defconstant +vbar-base+  #x80012000)
(defconstant +sp-base+    #x80018000)
(defconstant +shared+     #x80020000)

(defconstant +sgi-id+     5)
(defconstant +done-base+  #xCAFE0000)
(defconstant +boot-magic+ #xB007C0DE)
(defconstant +tz-magic+   #x7E57C0DE)
(defconstant +smp-done+   #x534D5034) ; "SMP4"

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

(defun check (label got want)
  (if (equal got want)
      (progn (host-write-string "ok ") (host-write-string label) (host-newline))
      (error "FAIL ~A: got ~S, want ~S" label got want)))

;;; ---- Minimal ARMv4T emitter (BPMP) ----------------------------------------

(defun arm-ldr (rd rn off) (logior #xE5900000 (ash rn 16) (ash rd 12) off))
(defun arm-str (rd rn off) (logior #xE5800000 (ash rn 16) (ash rd 12) off))
(defun arm-cmp (rn rm)     (logior #xE1500000 (ash rn 16) rm))

(defvar *arm-pc* 0)
(defvar *arm-n* 0)

(defun arm-begin ()
  (setq *arm-pc* +iram-code+ *arm-n* 0)
  ;; Load R0 = #x40010800 (+iram-lit+)
  (arm-emit #xE3A00101) ; MOV R0, #0x40000000
  (arm-emit #xE3800801) ; ORR R0, R0, #0x00010000
  (arm-emit #xE3800C08) ; ORR R0, R0, #0x00000800
  nil)

(defun arm-emit (insn)
  (w32 *arm-pc* insn)
  (setq *arm-pc* (+ *arm-pc* 4) *arm-n* (+ *arm-n* 1))
  nil)

(defun arm-store-lit (addr-idx val-idx)
  (arm-emit (arm-ldr 1 0 (* 4 addr-idx)))
  (arm-emit (arm-ldr 2 0 (* 4 val-idx)))
  (arm-emit (arm-str 2 1 0)))

(defun arm-read-to-out (addr-idx out-idx)
  (arm-emit (arm-ldr 1 0 (* 4 addr-idx)))
  (arm-emit (arm-ldr 2 1 0))
  (arm-emit (arm-str 2 0 (+ #x100 (* 4 out-idx)))))

(defun put-lits (vals)
  (loop for v in vals for i from 0 do (w32 (+ +iram-lit+ (* 4 i)) v)))

(defun get-out (i) (r32 (+ +iram-out+ (* 4 i))))

;;; ---- Minimal AArch64 emitter (CCPLEX) -------------------------------------

(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-strw-reg (rt rn rm)
  (logior #xB8206800 (ash rm 16) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw-reg (rt rn rm)
  (logior #xB8606800 (ash rm 16) (ash rn 5) rt))
(defun a64-mrs-mpidr (rt)     (logior #xD53800A0 rt))
(defun a64-msr-hcr-el2 (rt)   (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)   (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)  (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)   (logior #xD51E4020 rt))
(defun a64-msr-vbar-el1 (rt)  (logior #xD518C000 rt))
(defun a64-mov-sp (rt)        (logior #x9100001F (ash rt 5)))
(defun a64-and-imm3 (rd rn)   (logior #x12000400 (ash rn 5) rd))
(defun a64-and-imm3ff (rd rn) (logior #x12002400 (ash rn 5) rd))
(defun a64-lsl2 (rd rn)       (logior #x531E7400 (ash rn 5) rd))
(defun a64-lsl11 (rd rn)      (logior #x53155000 (ash rn 5) rd))
(defun a64-lsl12 (rd rn)      (logior #x53144C00 (ash rn 5) rd))
(defun a64-add-reg (rd rn rm) (logior #x8B000000 (ash rm 16) (ash rn 5) rd))
(defun a64-add-imm (rd rn i)  (logior #x11000000 (ash (logand i #xFFF) 10) (ash rn 5) rd))
(defun a64-orr-reg (rd rn rm) (logior #x2A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmp-imm (rn i)     (logior #x7100001F (ash (logand i #xFFF) 10) (ash rn 5)))
(defun a64-ldxr (rt rn)       (logior #x885F7C00 (ash rn 5) rt))
(defun a64-stxr (rs rt rn)    (logior #x88007C00 (ash rs 16) (ash rn 5) rt))
(defun a64-cbnz (rt off)      (logior #x35000000 (ash (logand off #x7FFFF) 5) rt))
(defun a64-bcond (cond off)   (logior #x54000000 (ash (logand off #x7FFFF) 5) (logand cond #xF)))

(defconstant +insn-isb+     #xD5033FDF)
(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-wfi+     #xD503207F)
(defconstant +insn-daifclr+ #xD50342FF) ; MSR DAIFClr, #2 (unmask IRQ)
(defconstant +insn-b-self+  #x14000000)

(defvar *emit-pc* 0)
(defvar *emit-dram-p* nil)

(defun emit-at (addr dram-p)
  (setq *emit-pc* addr *emit-dram-p* dram-p))

(defun emit (insn)
  (if *emit-dram-p*
      (dev-dma-write32 *emit-pc* insn)
      (w32 *emit-pc* insn))
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-drop-ns-el1h (target-pa)
  (emit-imm32 15 #x80000000)             ; HCR_EL2.RW = 1
  (emit (a64-msr-hcr-el2 15))
  (emit-imm32 15 #x00000401)             ; SCR_EL3.RW=1 | NS=1
  (emit (a64-msr-scr-el3 15))
  (emit-imm32 15 #x000003C5)             ; SPSR_EL3 = EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 15))
  (emit-imm32 15 target-pa)
  (emit (a64-msr-elr-el3 15))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (emit (a64-ldxr val-reg addr-reg))
  (emit (a64-add-imm val-reg val-reg 1))
  (emit (a64-stxr status-reg val-reg addr-reg))
  (emit (a64-cbnz status-reg -3)))

;;; ---- CCPLEX program images ------------------------------------------------

(defun emit-core0-el3 ()
  (emit-at +tzram+ nil)
  ;; Read BPMP handoff sentinels from TZRAM and IRAM into shared DRAM
  (emit-imm32 3 +shared+)
  (emit-imm32 4 +tzram-mbox+)
  (emit (a64-ldrw 5 4 #x00))
  (emit (a64-strw 5 3 #x10))             ; shared[+0x10] = TZRAM handoff sentinel
  (emit-imm32 4 +iram-mbox+)
  (emit (a64-ldrw 5 4 #x00))
  (emit (a64-strw 5 3 #x14))             ; shared[+0x14] = IRAM mbox boot magic
  ;; Configure GIC-400 Distributor & Core 0 banked Group 1 SGIs/PPIs in Secure EL3
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 3)
  (emit (a64-strw 9 10 #x000))           ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-imm32 9 #xFFFFFFFF)
  (emit (a64-strw 9 10 #x080))           ; GICD_IGROUPR0 = all Group 1 (banked CPU 0)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))            ; GICC_PMR = 0xFF (Secure unlocks NS PMR writes)
  ;; Update secondary EL3 reset vector in Secure EL3 (allowed even with NS_RST_VEC_WR_DIS)
  (emit-imm32 11 +sb+)
  (emit-imm32 9 +tzram-sec+)
  (emit (a64-strw 9 11 #x230))           ; SB_AA64_RESET_LOW
  (emit-imm32 9 0)
  (emit (a64-strw 9 11 #x234))           ; SB_AA64_RESET_HIGH
  ;; Power on CE1 (9), CE2 (10), CE3 (11) and remove clamps
  (emit-imm32 12 +pmc+)
  (dolist (part '(9 10 11))
    (emit-imm32 9 (logior #x100 part))
    (emit (a64-strw 9 12 #x030)))        ; PMC_PWRGATE_TOGGLE
  (emit-imm32 9 (logior (ash 1 9) (ash 1 10) (ash 1 11)))
  (emit (a64-strw 9 12 #x034))           ; PMC_REMOVE_CLAMPING_CMD
  ;; Release Cores 1..3 via CAR RST_CPUG_CMPLX_CLR
  (emit-imm32 13 +car+)
  (emit-imm32 9 (logior #xE (ash #xE 16)))
  (emit (a64-strw 9 13 #x454))
  ;; Drop Core 0 to NS EL1h
  (emit-drop-ns-el1h +el1-core0+))

(defun emit-sec-el3 ()
  (emit-at +tzram-sec+ nil)
  ;; Assign each secondary core's banked SGIs/PPIs to Group 1 in Secure EL3
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 #xFFFFFFFF)
  (emit (a64-strw 9 10 #x080))           ; GICD_IGROUPR0 = all Group 1 (banked CPU n)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))            ; GICC_PMR = 0xFF (Secure unlocks NS PMR writes)
  (emit-drop-ns-el1h +el1-sec+))

(defun emit-core0-el1 ()
  (emit-at +el1-core0+ t)
  (emit-imm32 3 +shared+)
  ;; Publish Core 0 MPIDR_EL1
  (emit (a64-mrs-mpidr 0))
  (emit (a64-strw 0 3 #x00))
  ;; Attempt NS write to SB_AA64_RESET_LOW (must be blocked by NS_RST_VEC_WR_DIS)
  (emit-imm32 11 +sb+)
  (emit-imm32 9 #xDEAD0000)
  (emit (a64-strw 9 11 #x230))
  ;; Enable Core 0 GIC-400 CPU interface (Group 1)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))            ; GICC_PMR = 0xFF
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))            ; GICC_CTLR = 1
  (emit-imm32 10 +gicd+)
  ;; Wait until all 3 secondary cores are ready in NS EL1h
  (emit (a64-ldrw 6 3 #x20))
  (emit (a64-cmp-imm 6 3))
  (emit (a64-bcond 1 -2))                ; B.NE -2
  ;; Broadcast SGI 5 to Cores 1, 2, 3
  (emit-imm32 9 (logior (ash #xE 16) +sgi-id+))
  (emit (a64-strw 9 10 #xF00))           ; GICD_SGIR
  ;; Wait until all 3 secondary cores acknowledge SGI 5
  (emit (a64-ldrw 6 3 #x24))
  (emit (a64-cmp-imm 6 3))
  (emit (a64-bcond 1 -2))                ; B.NE -2
  ;; Write Core 0 completion marker and signal BPMP via IRAM mailbox
  (emit-imm32 9 +done-base+)
  (emit (a64-strw 9 3 #x80))
  (emit-imm32 4 +iram-mbox+)
  (emit-imm32 9 +smp-done+)
  (emit (a64-strw 9 4 #x10))
  (emit +insn-b-self+))

(defun emit-sec-el1 ()
  (emit-at +el1-sec+ t)
  ;; x0 = MPIDR_EL1, w1 = core_id (1..3), w2 = core_id * 4
  (emit (a64-mrs-mpidr 0))
  (emit (a64-and-imm3 1 0))
  (emit (a64-lsl2 2 1))
  ;; Install per-core VBAR_EL1 = +vbar-base+ + core_id * #x800
  (emit (a64-lsl11 4 1))
  (emit-imm32 15 +vbar-base+)
  (emit (a64-add-reg 15 15 4))
  (emit (a64-msr-vbar-el1 15))
  ;; Install per-core SP_EL1 = +sp-base+ + core_id * #x1000
  (emit (a64-lsl12 4 1))
  (emit-imm32 15 +sp-base+)
  (emit (a64-add-reg 15 15 4))
  (emit (a64-mov-sp 15))
  ;; Publish MPIDR_EL1
  (emit-imm32 3 +shared+)
  (emit (a64-strw-reg 0 3 2))
  ;; Enable per-core GIC-400 CPU interface and SGI 5
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))            ; GICC_PMR = 0xFF
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))            ; GICC_CTLR = 1 (Group 1)
  (emit-imm32 10 +gicd+)
  (emit-imm32 9 (ash 1 +sgi-id+))
  (emit (a64-strw 9 10 #x100))           ; GICD_ISENABLER0
  ;; Unmask IRQ and atomically signal ready before entering WFI
  (emit +insn-daifclr+)
  (emit-imm32 5 (+ +shared+ #x20))
  (emit-atomic-inc 5 6 7)
  (emit +insn-wfi+)
  ;; After SGI 5 wakes core, write per-core completion marker and park
  (emit-imm32 9 +done-base+)
  (emit (a64-orr-reg 9 9 1))
  (emit-imm32 12 (+ +shared+ #x80))
  (emit (a64-strw-reg 9 12 2))
  (emit +insn-b-self+))

(defun emit-sec-irq (core-id)
  (emit-at (+ +vbar-base+ (* core-id #x800) #x280) t)
  (emit (a64-mrs-mpidr 0))
  (emit (a64-and-imm3 1 0))
  (emit (a64-lsl2 2 1))
  (emit-imm32 8 +gicc+)
  (emit (a64-ldrw 11 8 #x00C))           ; w11 = GICC_IAR
  (emit-imm32 12 (+ +shared+ #x40))
  (emit (a64-strw-reg 11 12 2))          ; record IAR
  ;; Verify INTID == +sgi-id+ before incrementing counters
  (emit (a64-and-imm3ff 13 11))
  (emit (a64-cmp-imm 13 +sgi-id+))
  ;; Skip 11 insns (to pc + 12*4 = GICC_EOIR) if INTID != +sgi-id+
  (emit (a64-bcond 1 12))
  (emit-imm32 12 (+ +shared+ #x60))      ; +1, +2
  (emit (a64-ldrw-reg 14 12 2))          ; +3
  (emit (a64-add-imm 14 14 1))           ; +4
  (emit (a64-strw-reg 14 12 2))          ; +5
  (emit-imm32 5 (+ +shared+ #x24))       ; +6, +7
  (emit-atomic-inc 5 6 7)                ; +8, +9, +10, +11
  (emit (a64-strw 11 8 #x010))           ; +12: GICC_EOIR
  (emit +insn-eret+))

;;; ---- BPMP coldboot stub ---------------------------------------------------

(defun emit-bpmp-coldboot ()
  (put-lits (list +mc-emem+                          ; 0: MC_EMEM_CFG
                  (+ +res-sema+ #x00)                ; 1: RES_SEMA.SHRD_SMP_STA
                  (+ +res-sema+ #x04)                ; 2: RES_SEMA.SHRD_SMP_SET
                  (+ +res-sema+ #x08)                ; 3: RES_SEMA.SHRD_SMP_CLR
                  1                                  ; 4: bit 0 mask
                  (+ +arb-sema+ #x00)                ; 5: ARB_SEMA.SMP_GNT_ST
                  (+ +arb-sema+ #x04)                ; 6: ARB_SEMA.SMP_GNT_GET
                  (+ +arb-sema+ #x08)                ; 7: ARB_SEMA.SMP_GNT_PUT
                  +iram-mbox+                        ; 8: IRAM mbox[0]
                  +boot-magic+                       ; 9: boot magic
                  (+ +iram-mbox+ #x04)               ; 10: IRAM mbox[1]
                  4                                  ; 11: core count
                  (+ +iram-mbox+ #x10)               ; 12: IRAM mbox[4] (done)
                  +smp-done+                         ; 13: "SMP4"
                  +tzram-mbox+                       ; 14: TZRAM handoff addr
                  +tz-magic+                         ; 15: TZRAM handoff magic
                  (+ +sb+ #x230)                     ; 16: SB_AA64_RESET_LOW
                  (logior +tzram+ 1)                 ; 17: Core 0 EL3 reset vector
                  (+ +sb+ #x234)                     ; 18: SB_AA64_RESET_HIGH
                  0                                  ; 19: 0
                  (+ +sb+ #x200)                     ; 20: SB_CSR
                  2                                  ; 21: NS_RST_VEC_WR_DIS
                  (+ +pmc+ #x030)                    ; 22: PMC_PWRGATE_TOGGLE
                  #x100                              ; 23: CRAIL (0)
                  #x10F                              ; 24: C0NC (15)
                  #x10E                              ; 25: CE0 (14)
                  (+ +pmc+ #x034)                    ; 26: PMC_REMOVE_CLAMPING_CMD
                  (logior 1 (ash 1 15) (ash 1 14))   ; 27: CRAIL|C0NC|CE0 clamp mask
                  (+ +pmc+ #x038)                    ; 28: PMC_PWRGATE_STATUS
                  (+ +car+ #x454)                    ; 29: RST_CPUG_CMPLX_CLR
                  (logior 1 (ash 1 16) (ash 1 29))   ; 30: Core 0 reset clear mask
                  (+ +flow+ #x040)                   ; 31: FLOW_CTLR_RAM_REPAIR
                  (+ +res-sema+ #x10)                ; 32: RES_SEMA.INBOX
                  #x12345678))                       ; 33: INBOX tag
  (arm-begin)
  (arm-read-to-out 0 0)       ; out[0] = MC_EMEM_CFG (4096)
  (arm-store-lit 2 4)         ; RES_SEMA.SHRD_SMP_SET = 1
  (arm-store-lit 32 33)       ; RES_SEMA.INBOX = #x12345678
  (arm-read-to-out 1 1)       ; out[1] = RES_SEMA.SHRD_SMP_STA (1)
  (arm-store-lit 6 4)         ; ARB_SEMA.SMP_GNT_GET = 1
  (arm-read-to-out 5 2)       ; out[2] = ARB_SEMA.SMP_GNT_ST (1)
  (arm-store-lit 8 9)         ; IRAM mbox[0] = +boot-magic+
  (arm-store-lit 10 11)       ; IRAM mbox[1] = 4
  (arm-store-lit 14 15)       ; TZRAM mbox[0] = +tz-magic+
  (arm-store-lit 16 17)       ; SB_AA64_RESET_LOW = +tzram+ | 1
  (arm-store-lit 18 19)       ; SB_AA64_RESET_HIGH = 0
  (arm-store-lit 20 21)       ; SB_CSR = NS_RST_VEC_WR_DIS (bit 1)
  (arm-store-lit 31 4)        ; FLOW_CTLR_RAM_REPAIR = 1
  (arm-store-lit 22 23)       ; PMC_PWRGATE_TOGGLE = CRAIL
  (arm-store-lit 22 24)       ; PMC_PWRGATE_TOGGLE = C0NC
  (arm-store-lit 22 25)       ; PMC_PWRGATE_TOGGLE = CE0
  (arm-store-lit 26 27)       ; PMC_REMOVE_CLAMPING_CMD = CRAIL|C0NC|CE0
  (arm-read-to-out 28 3)      ; out[3] = PMC_PWRGATE_STATUS
  (arm-store-lit 29 30)       ; RST_CPUG_CMPLX_CLR = Core 0
  ;; Poll IRAM mbox[4] until CCPLEX Core 0 writes "SMP4"
  (arm-emit (arm-ldr 1 0 (* 4 12)))
  (arm-emit (arm-ldr 2 0 (* 4 13)))
  (arm-emit (arm-ldr 3 1 0))
  (arm-emit (arm-cmp 3 2))
  (arm-emit #x1AFFFFFC)       ; BNE -4 (back to LDR R3, [R1])
  ;; Record observed SMP4 word, release semaphores, and park
  (arm-emit (arm-str 3 0 (+ #x100 (* 4 4)))) ; out[4] = "SMP4"
  (arm-store-lit 3 4)         ; RES_SEMA.SHRD_SMP_CLR = 1
  (arm-read-to-out 1 5)       ; out[5] = RES_SEMA.SHRD_SMP_STA (0)
  (arm-store-lit 7 4)         ; ARB_SEMA.SMP_GNT_PUT = 1
  (arm-read-to-out 5 6)       ; out[6] = ARB_SEMA.SMP_GNT_ST (0)
  (arm-emit #xEAFFFFFE))      ; B .

(defun test-bpmp-ccplex-coldboot-smp ()
  (soc-reset)
  (emit-core0-el3)
  (emit-sec-el3)
  (emit-core0-el1)
  (emit-sec-el1)
  (dolist (core '(1 2 3))
    (emit-sec-irq core))
  (emit-bpmp-coldboot)
  (nx-cpu-direct-reset)
  ;; Run coupled BPMP (ARM7TDMI) + CCPLEX (4x A57) in lockstep
  (bpmp-run-frame 4000)

  (check "BPMP read MC_EMEM_CFG=4096 and acquired RES_SEMA/ARB_SEMA"
         (list (get-out 0) (get-out 1) (get-out 2) (r32 (+ +res-sema+ #x10)))
         (list 4096 1 1 #x12345678))
  (check "BPMP powered on CRAIL/C0NC/CE0 and observed FLOW RAM_REPAIR done"
         (list (logand (get-out 3) #xC001) (logand (r32 (+ +flow+ #x040)) 2))
         (list #xC001 2))
  (check "CCPLEX Core 0 received TZRAM and IRAM handoff sentinels"
         (list (dev-dma-read32 (+ +shared+ #x10)) (dev-dma-read32 (+ +shared+ #x14)))
         (list +tz-magic+ +boot-magic+))
  (check "SB_CSR.NS_RST_VEC_WR_DIS allowed Secure EL3 update and blocked NS EL1h write"
         (r32 (+ +sb+ #x230))
         +tzram-sec+)
  (check "all 4 cores published MPIDR_EL1"
         (list (dev-dma-read32 (+ +shared+ #x00))
               (dev-dma-read32 (+ +shared+ #x04))
               (dev-dma-read32 (+ +shared+ #x08))
               (dev-dma-read32 (+ +shared+ #x0C)))
         (list #x80000000 #x80000001 #x80000002 #x80000003))
  (check "secondary cores 1-3 reached NS EL1h, handled SGI 5, and incremented LDXR/STXR counters"
         (list (dev-dma-read32 (+ +shared+ #x20))
               (dev-dma-read32 (+ +shared+ #x24))
               (dev-dma-read32 (+ +shared+ #x44))
               (dev-dma-read32 (+ +shared+ #x48))
               (dev-dma-read32 (+ +shared+ #x4C)))
         (list 3 3 +sgi-id+ +sgi-id+ +sgi-id+))
  (check "all 4 cores wrote completion markers"
         (list (dev-dma-read32 (+ +shared+ #x80))
               (dev-dma-read32 (+ +shared+ #x84))
               (dev-dma-read32 (+ +shared+ #x88))
               (dev-dma-read32 (+ +shared+ #x8C)))
         (list +done-base+ (+ +done-base+ 1) (+ +done-base+ 2) (+ +done-base+ 3)))
  (check "BPMP observed SMP4 completion and released RES_SEMA/ARB_SEMA"
         (list (get-out 4) (get-out 5) (get-out 6))
         (list +smp-done+ 0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0)
  (host-write-string "nx_ccplex_bpmp_coldboot_smp: all passed")
  (host-newline))

(test-bpmp-ccplex-coldboot-smp)
