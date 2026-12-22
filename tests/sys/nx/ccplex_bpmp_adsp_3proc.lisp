;;;; ccplex_bpmp_adsp_3proc.lisp - Coupled BPMP (ARM7TDMI) + ADSP (Cortex-A9) +
;;;; CCPLEX Core 0 (AArch64) 3-processor handshake via bpmp-run-frame:
;;;;   1. BPMP writes IRAM handoff sentinel, configures MC SMMU APE_ASID (ASID 5)
;;;;      for ADSP DRAM access, arms/clocks/releases ADSP from CAR, powers on
;;;;      CRAIL/C0NC/CE0 via PMC, sets SB_AA64_RESET_LOW/HIGH, releases CCPLEX
;;;;      Core 0 via CAR, and polls IRAM mailbox for TRI3 completion.
;;;;   2. ADSP boots from AMC EVP into ARAM, waits in WFI for AMISC MBOX0 doorbell,
;;;;      reads input word from DRAM through MC_SMMU_APE_ASID, XORs with
;;;;      0x00FF00FF, writes response + saved MBOX0 back through SMMU, clears
;;;;      MBOX0, and rings MBOX1 (0x8000CAFE) raising AGIC SPI 33 -> APE_INT1
;;;;      -> CCPLEX GIC SPI 102 (INTID 134).
;;;;   3. CCPLEX Core 0 boots in Secure EL3, configures GICD_IGROUPR4 (Group 1
;;;;      for INTID 134) and AGIC routing, drops to NS EL1h, verifies BPMP IRAM
;;;;      sentinel, observes ADSP_STATUS.WFI, rings MBOX0 (0x8000BEEF), handles
;;;;      IRQ 134 via VBAR_EL1+0x280 trampoline, verifies ADSP SMMU-translated
;;;;      DRAM results, acks AGIC + GIC, and writes TRI3 completion to IRAM for
;;;;      BPMP.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-bpmp-adsp-3proc
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.adsp :sys.nx.bpmp))
(in-package :test-nx-ccplex-bpmp-adsp-3proc)

(defconstant +all+        #xFFFFFFFF)

;; BPMP IRAM layout
(defconstant +iram-code+  #x40010000)
(defconstant +iram-lit+   #x40010800)
(defconstant +iram-out+   #x40010900)
(defconstant +iram-mbox+  #x40020000)

;; SoC MMIO bases
(defconstant +car+        #x60006000)
(defconstant +flow+       #x60007000)
(defconstant +sb+         #x6000C000)
(defconstant +pmc+        #x7000E400)
(defconstant +mc+         #x70019000)
(defconstant +gicd+       #x50041000)
(defconstant +gicc+       #x50042000)
(defconstant +amisc+      #x702EC000)
(defconstant +amc+        #x702EF000)
(defconstant +agicd+      #x702F9000)
(defconstant +agicc0+     #x702FA000)
(defconstant +tzram+      #x7C010000)

;; MC SMMU offsets
(defconstant +mc-smmu-config+   #x010)
(defconstant +mc-smmu-ptb-asid+ #x01C)
(defconstant +mc-smmu-ptb-data+ #x020)
(defconstant +mc-smmu-ape-asid+ #xAB8)

;; DRAM layout
(defconstant +el1-core0+  #x80010000)
(defconstant +vbar-base+  #x80012000)
(defconstant +irq-tramp+  #x80012280) ; VBAR_EL1 + 0x280 (EL1h IRQ slot)
(defconstant +irq-body+   #x80012800)
(defconstant +sp-el1+     #x80018000)
(defconstant +res-base+   #x80020000)
(defconstant +smmu-pd+    #x80040000)
(defconstant +smmu-pt+    #x80041000)
(defconstant +pa-rw+      #x80050000)

;; ADSP IOVA (mapped via MC_SMMU_APE_ASID ASID 5 -> +pa-rw+)
(defconstant +iova-rw+    #x20000000)

;; Sentinels / payloads
(defconstant +boot-magic+ #xB007C0DE)
(defconstant +mbox0-msg+  #x8000BEEF)
(defconstant +mbox1-msg+  #x8000CAFE)
(defconstant +req-word+   #x12345678)
(defconstant +xor-mask+   #x00FF00FF)
(defconstant +resp-word+  #x12CB5687)
(defconstant +tri-done+   #x54524933) ; "TRI3"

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

(defun arm-emit (insn)
  (w32 *arm-pc* insn)
  (setq *arm-pc* (+ *arm-pc* 4))
  nil)

(defun arm-begin ()
  (setq *arm-pc* +iram-code+)
  ;; R0 = #x40010800 (+iram-lit+)
  (arm-emit #xE3A00101) ; MOV R0, #0x40000000
  (arm-emit #xE3800801) ; ORR R0, R0, #0x00010000
  (arm-emit #xE3800C08) ; ORR R0, R0, #0x00000800
  nil)

(defun arm-store-lit (addr-idx val-idx)
  (arm-emit (arm-ldr 1 0 (* 4 addr-idx)))
  (arm-emit (arm-ldr 2 0 (* 4 val-idx)))
  (arm-emit (arm-str 2 1 0)))

(defun put-lits (vals)
  (loop for v in vals for i from 0 do (w32 (+ +iram-lit+ (* 4 i)) v)))

;;; ---- Minimal ARMv7 emitter (ADSP Cortex-A9 in ARAM) -----------------------

(defun a32-movw (rd imm16)
  (logior #xE3000000 (ash (ldb (byte 4 12) imm16) 16) (ash rd 12) (logand imm16 #xFFF)))
(defun a32-movt (rd imm16)
  (logior #xE3400000 (ash (ldb (byte 4 12) imm16) 16) (ash rd 12) (logand imm16 #xFFF)))
(defun a32-ldr-imm (rt rn off)
  (logior #xE5900000 (ash rn 16) (ash rt 12) (logand off #xFFF)))
(defun a32-str-imm (rt rn off)
  (logior #xE5800000 (ash rn 16) (ash rt 12) (logand off #xFFF)))
(defun a32-eor-reg (rd rn rm)
  (logior #xE0200000 (ash rn 16) (ash rd 12) rm))

;;; ---- Minimal AArch64 emitter (CCPLEX Core 0) ------------------------------

(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-b (from-pa to-pa)
  (logior #x14000000 (logand (ash (- to-pa from-pa) -2) #x03FFFFFF)))
(defun a64-cbz (rt off-bytes)
  (logior #x34000000 (ash (logand (ash off-bytes -2) #x7FFFF) 5) rt))
(defun a64-tbz (rt bit off-bytes)
  (logior #x36000000
          (ash (ldb (byte 1 5) bit) 31)
          (ash (ldb (byte 5 0) bit) 19)
          (ash (logand (ash off-bytes -2) #x3FFF) 5)
          rt))

(defvar *emit-pc* 0)

(defun emit (insn)
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4))
  nil)

(defun emit-imm32 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1))))
  nil)

(defun emit-w32 (off val)
  (emit-imm32 1 val)
  (emit (a64-strw 1 0 off)))

;;; ---- SMMU setup (DRAM page tables + input payload) ------------------------

(defun setup-smmu-tables ()
  (dev-dma-write32 (+ +smmu-pd+ (* 4 (ldb (byte 10 22) +iova-rw+)))
                   (logior #xF0000000 (ash +smmu-pt+ -12))) ; R/W/NS/TABLE
  (dev-dma-write32 +smmu-pt+ (logior #xE0000000 (ash +pa-rw+ -12))) ; RW
  (dev-dma-write32 (+ +smmu-pt+ 4) 0) ; unmapped
  (dev-dma-write32 +pa-rw+ +req-word+)
  (dev-dma-write32 (+ +pa-rw+ 4) 0)
  (dev-dma-write32 (+ +pa-rw+ 8) 0)
  nil)

;;; ---- Stage ADSP ARMv7 firmware in ARAM via AMC aperture -------------------

(defun emit-adsp-program ()
  (w32 (+ +amc+ #x700) #xE59FF018) ; EVP reset: LDR PC, [PC, #0x18] -> 0x20
  (w32 (+ +amc+ #x720) #x00401000) ; RESET_VEC -> ARAM 0x00401000
  (w32 (+ +amc+ #x028) #x00401000) ; APERTURE_BASE -> ARAM 0x1000
  (setq *emit-pc* (+ +amc+ #x800))
  (emit #xE320F003)                ; 0x00: WFI (wait for MBOX0 full IRQ from CCPLEX)
  (emit (a32-movw 2 #xC000))       ; 0x04: r2 = 0x702EC000 (AMISC)
  (emit (a32-movt 2 #x702E))       ; 0x08
  (emit (a32-ldr-imm 3 2 #x58))    ; 0x0C: r3 = MBOX0 (0x8000BEEF)
  (emit (a32-movw 4 0))            ; 0x10: r4 = 0
  (emit (a32-str-imm 4 2 #x58))    ; 0x14: clear MBOX0 TAG
  (emit (a32-movw 0 #x0000))       ; 0x18: r0 = +iova-rw+ (0x20000000)
  (emit (a32-movt 0 #x2000))       ; 0x1C
  (emit (a32-ldr-imm 1 0 #x00))    ; 0x20: r1 = [IOVA +0] (0x12345678 via SMMU)
  (emit (a32-movw 5 #x00FF))       ; 0x24: r5 = 0x00FF00FF
  (emit (a32-movt 5 #x00FF))       ; 0x28
  (emit (a32-eor-reg 1 1 5))       ; 0x2C: r1 = r1 ^ 0x00FF00FF (0x12CB5687)
  (emit (a32-str-imm 1 0 #x04))    ; 0x30: [IOVA +4] = response word via SMMU
  (emit (a32-str-imm 3 0 #x08))    ; 0x34: [IOVA +8] = saved MBOX0 word via SMMU
  (emit (a32-movw 6 #xCAFE))       ; 0x38: r6 = 0x8000CAFE
  (emit (a32-movt 6 #x8000))       ; 0x3C
  (emit (a32-str-imm 6 2 #x5C))    ; 0x40: MBOX1 <- 0x8000CAFE (raises SPI 102)
  (emit #xEAFFFFFE)                ; 0x44: B .
  nil)

;;; ---- Stage CCPLEX Core 0 Secure EL3 -> NS EL1h + IRQ handler --------------

(defun emit-ccplex-programs ()
  ;; Secure EL3 at +tzram+: configure GIC-400 (GICD_IGROUPR4 for INTID 134) & AGIC, drop to NS EL1h.
  (setq *emit-pc* +tzram+)
  (emit-imm32 0 +gicd+)
  (emit-w32 #x090 (ash 1 6))       ; GICD_IGROUPR4: INTID 134 (SPI 102) -> Group 1 (NS)
  (emit-w32 #x110 (ash 1 6))       ; GICD_ISENABLER4: enable INTID 134
  (emit-w32 #x884 #x00010000)      ; GICD_ITARGETSR33: INTID 134 -> CPU 0
  (emit-w32 #x000 3)               ; GICD_CTLR: EnableGrp0 | EnableGrp1
  (emit-imm32 0 +gicc+)
  (emit-w32 #x000 3)               ; GICC_CTLR: EnableGrp0 | EnableGrp1
  (emit-w32 #x004 #xF0)            ; GICC_PMR
  ;; Configure AGIC: ID 64 (SPI 32, MBOX0 full) -> CPU 1 (ADSP), ID 65 (SPI 33, MBOX1 full) -> CPU 0 (CCPLEX).
  (emit-imm32 0 +agicd+)
  (emit-w32 #x000 3)               ; AGICD_CTLR
  (emit-w32 #x108 #x03)            ; AGICD_ISENABLER2 (IDs 64, 65)
  (emit-w32 #x840 #x00000102)      ; AGICD_ITARGETSR16
  (emit-imm32 0 +agicc0+)
  (emit-w32 #x000 3)               ; AGICC0_CTLR
  (emit-w32 #x004 #xF8)            ; AGICC0_PMR
  ;; Drop to NS EL1h at +el1-core0+.
  (emit-imm32 0 #x00000401)       ; SCR_EL3: RW=1, NS=1
  (emit #xD51E1100)                ; msr scr_el3, x0
  (emit-imm32 0 #x80000000)       ; HCR_EL2: RW=1
  (emit #xD51C1100)                ; msr hcr_el2, x0
  (emit-imm32 0 #x3C5)             ; SPSR_EL3: EL1h, DAIF masked
  (emit #xD51E4000)                ; msr spsr_el3, x0
  (emit-imm32 0 +el1-core0+)
  (emit #xD51E4020)                ; msr elr_el3, x0
  (emit #xD5033FDF)                ; isb
  (emit #xD69F03E0)                ; eret

  ;; NS EL1h at +el1-core0+.
  (setq *emit-pc* +el1-core0+)
  (emit-imm32 0 +vbar-base+)
  (emit #xD518C000)                ; msr vbar_el1, x0
  (emit-imm32 0 +sp-el1+)
  (emit #x9100001F)                ; mov sp, x0
  ;; Read BPMP IRAM mailbox sentinel and stash at [+res-base+ + #x20]
  (emit-imm32 10 +res-base+)
  (emit-imm32 0 +iram-mbox+)
  (emit (a64-ldrw 1 0 #x00))
  (emit (a64-strw 1 10 #x20))
  ;; Poll AMISC ADSP_STATUS bit 30 (STANDBYWFI) until ADSP enters WFI
  (emit-imm32 0 +amisc+)
  (emit (a64-ldrw 1 0 #x14))
  (emit (a64-tbz 1 30 -4))
  (emit (a64-strw 1 10 #x24))      ; save ADSP_STATUS
  ;; Ring MBOX0 <- 0x8000BEEF to wake ADSP via AGIC CPU1 IRQ
  (emit-w32 #x58 +mbox0-msg+)
  ;; Unmask IRQ and wait for IRQ handler done flag at [+res-base+ + #x14]
  (emit #xD50342FF)                ; msr daifclr, #2
  (emit (a64-ldrw 1 10 #x14))
  (emit (a64-cbz 1 -4))
  ;; Publish TRI3 completion to IRAM mailbox for BPMP and to +res-base+ + #x28
  (emit-imm32 0 +iram-mbox+)
  (emit-imm32 1 +tri-done+)
  (emit (a64-strw 1 0 #x04))
  (emit (a64-strw 1 10 #x28))
  (emit #x14000000)                ; b .

  ;; 1-insn B trampoline at VBAR_EL1 + 0x280 -> +irq-body+
  (w32 +irq-tramp+ (a64-b +irq-tramp+ +irq-body+))

  ;; NS EL1h IRQ handler at +irq-body+
  (setq *emit-pc* +irq-body+)
  (emit-imm32 10 +res-base+)
  (emit-imm32 11 +gicc+)
  (emit (a64-ldrw 12 11 #x0C))     ; w12 = GICC_IAR (134)
  (emit (a64-strw 12 10 #x00))
  (emit-imm32 13 +agicc0+)
  (emit (a64-ldrw 14 13 #x0C))     ; w14 = AGIC CPU0_IAR (65)
  (emit (a64-strw 14 10 #x04))
  (emit-imm32 15 +amisc+)
  (emit (a64-ldrw 16 15 #x5C))     ; w16 = MBOX1 (0x8000CAFE)
  (emit (a64-strw 16 10 #x08))
  (emit (a64-strw 31 15 #x5C))     ; clear MBOX1 TAG
  (emit-imm32 17 +pa-rw+)
  (emit (a64-ldrw 18 17 #x04))     ; w18 = ADSP SMMU-written response
  (emit (a64-strw 18 10 #x0C))
  (emit (a64-ldrw 19 17 #x08))     ; w19 = ADSP SMMU-written saved MBOX0
  (emit (a64-strw 19 10 #x10))
  (emit (a64-strw 14 13 #x10))     ; AGIC CPU0_EOIR
  (emit (a64-strw 12 11 #x10))     ; GICC_EOIR
  (emit-imm32 20 1)
  (emit (a64-strw 20 10 #x14))     ; done flag = 1
  (emit #xD69F03E0)                ; eret
  nil)

;;; ---- Stage BPMP ARM7TDMI boot program in IRAM -----------------------------

(defun emit-bpmp-program ()
  (put-lits (list
             +iram-mbox+                        ; 0
             +boot-magic+                       ; 1
             (+ +mc+ +mc-smmu-ptb-asid+)        ; 2
             5                                  ; 3
             (+ +mc+ +mc-smmu-ptb-data+)        ; 4
             (logior #xE0000000 (ash +smmu-pd+ -12)) ; 5
             (+ +mc+ +mc-smmu-config+)          ; 6
             1                                  ; 7
             (+ +mc+ +mc-smmu-ape-asid+)        ; 8
             #x80000005                         ; 9
             (+ +car+ #x2A8)                    ; 10 RST_DEVICES_Y_SET
             #x80                               ; 11
             (+ +car+ #x29C)                    ; 12 CLK_OUT_ENB_Y_SET
             (+ +car+ #x2AC)                    ; 13 RST_DEVICES_Y_CLR
             (+ +pmc+ #x30)                     ; 14 PMC_PWRGATE_TOGGLE
             #x100                              ; 15 CRAIL
             #x10F                              ; 16 C0NC
             #x10E                              ; 17 CE0
             (+ +flow+ #x40)                    ; 18 FLOW_CTLR_RAM_REPAIR
             (+ +sb+ #x230)                     ; 19 SB_AA64_RESET_LOW
             +tzram+                            ; 20
             (+ +sb+ #x234)                     ; 21 SB_AA64_RESET_HIGH
             0                                  ; 22
             (+ +car+ #x454)                    ; 23 RST_CPUG_CMPLX_CLR
             (logior 1 (ash 1 16) (ash 1 29))   ; 24 Core 0
             (+ +iram-mbox+ 4)                  ; 25 poll word
             +tri-done+                         ; 26 "TRI3"
             +iram-out+))                       ; 27 output word
  (arm-begin)
  ;; 1. Write IRAM handoff sentinel for CCPLEX
  (arm-store-lit 0 1)
  ;; 2. Configure MC SMMU APE_ASID (ASID 5)
  (arm-store-lit 2 3)
  (arm-store-lit 4 5)
  (arm-store-lit 6 7)
  (arm-store-lit 8 9)
  ;; 3. Arm, clock, and release ADSP Cortex-A9 from CAR
  (arm-store-lit 10 11)
  (arm-store-lit 12 11)
  (arm-store-lit 13 11)
  ;; 4. Power on CRAIL/C0NC/CE0, set SB_AA64_RESET, release CCPLEX Core 0
  (arm-store-lit 14 15)
  (arm-store-lit 14 16)
  (arm-store-lit 14 17)
  (arm-store-lit 18 7)
  (arm-store-lit 19 20)
  (arm-store-lit 21 22)
  (arm-store-lit 23 24)
  ;; 5. Poll IRAM mailbox +4 for TRI3 completion from CCPLEX
  (arm-emit (arm-ldr 1 0 (* 4 25)))
  (arm-emit (arm-ldr 2 0 (* 4 26)))
  (arm-emit (arm-ldr 3 1 0))
  (arm-emit (arm-cmp 3 2))
  (arm-emit #x1AFFFFFC) ; BNE -16 bytes
  ;; 6. Record TRI3 completion in +iram-out+ and halt in B .
  (arm-emit (arm-ldr 4 0 (* 4 27)))
  (arm-emit (arm-str 3 4 0))
  (arm-emit #xEAFFFFFE)
  nil)

;;; ---- Main test ------------------------------------------------------------

(defun run-test ()
  (soc-reset)
  (bpmp-reset +iram-code+)
  (setq *soc-cpu* 0 *soc-ns* 0)
  ;; AGIC CPU1 banked registers (not directly addressable by CPU0 MMIO).
  (dev.irq.gic:gic-cpu-write *agic* 1 0 #x00 3 +all+)
  (dev.irq.gic:gic-cpu-write *agic* 1 0 #x04 #xF8 +all+)

  (setup-smmu-tables)
  (emit-adsp-program)
  (emit-ccplex-programs)
  (emit-bpmp-program)

  ;; Run all 3 processors in lockstep through bpmp-run-frame.
  (bpmp-run-frame 8000)

  (check "BPMP staged IRAM mailbox, SMMU APE_ASID, ADSP, and CCPLEX Core 0"
         (list (r32 +iram-mbox+)
               (r32 (+ +mc+ +mc-smmu-config+))
               (r32 (+ +mc+ +mc-smmu-ape-asid+))
               sys.nx.adsp::*adsp-run*
               (logand sys.nx.ccplex::*ccplex-on* 1))
         (list +boot-magic+ 1 #x80000005 1 1))

  (check "ADSP executed ARMv7 code from ARAM via SMMU APE_ASID DRAM translation"
         (list (dev-dma-read32 (+ +pa-rw+ 4))
               (dev-dma-read32 (+ +pa-rw+ 8))
               (r32 (+ +amisc+ #x58)))
         (list +resp-word+ +mbox0-msg+ 0))

  (check "CCPLEX Core 0 took APE_INT1 (SPI 102 / INTID 134) from AGIC MBOX1 in NS EL1h"
         (list (dev-dma-read32 (+ +res-base+ #x00))
               (dev-dma-read32 (+ +res-base+ #x04))
               (dev-dma-read32 (+ +res-base+ #x08))
               (dev-dma-read32 (+ +res-base+ #x0C))
               (dev-dma-read32 (+ +res-base+ #x10))
               (dev-dma-read32 (+ +res-base+ #x14))
               (dev-dma-read32 (+ +res-base+ #x20))
               (dev-dma-read32 (+ +res-base+ #x24)))
         (list 134 65 +mbox1-msg+ +resp-word+ +mbox0-msg+ 1 +boot-magic+ #xC0000000))

  (check "BPMP observed TRI3 3-processor handshake completion"
         (list (r32 (+ +iram-mbox+ 4))
               (r32 +iram-out+)
               (dev-dma-read32 (+ +res-base+ #x28)))
         (list +tri-done+ +tri-done+ +tri-done+))

  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0)
  (host-write-string "nx_ccplex_bpmp_adsp_3proc: all passed")
  (host-newline))

(run-test)
