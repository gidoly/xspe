;;;; ccplex_ape_adsp_mailbox_irq.lisp - T210 CCPLEX EL1 <-> APE/ADSP Cortex-A9
;;;; shared ARAM ring, AMISC mailbox 0/1 handoff, AGIC -> CCPLEX GIC SPI 102 (APE_INT1,
;;;; IRQ 134) EL1 IRQ vector via 1-insn B trampoline, AMISC shared semaphore, and ADMA
;;;; channel/global INT_SET/CLEAR round-trip.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun isa.a32:arm-bus-read8 (a) (declare (type u32 a)) (sys.nx.adsp:adsp-read-any a 1))
(defun isa.a32:arm-bus-read16 (a) (declare (type u32 a)) (sys.nx.adsp:adsp-read-any a 2))
(defun isa.a32:arm-bus-read32 (a) (declare (type u32 a)) (sys.nx.adsp:adsp-read-any a 4))
(defun isa.a32:arm-bus-read64 (a)
  (declare (type u32 a))
  (logior (sys.nx.adsp:adsp-read-any a 4)
          (ash (sys.nx.adsp:adsp-read-any (wrap 32 (+ a 4)) 4) 32)))
(defun isa.a32:arm-bus-write8 (a v) (declare (type u32 a) (type u8 v)) (sys.nx.adsp:adsp-write-any a 1 v) nil)
(defun isa.a32:arm-bus-write16 (a v) (declare (type u32 a) (type u16 v)) (sys.nx.adsp:adsp-write-any a 2 v) nil)
(defun isa.a32:arm-bus-write32 (a v) (declare (type u32 a v)) (sys.nx.adsp:adsp-write-any a 4 v) nil)
(defun isa.a32:arm-bus-write64 (a v)
  (declare (type u32 a) (type u64 v))
  (sys.nx.adsp:adsp-write-any a 4 (ldb (byte 32 0) v))
  (sys.nx.adsp:adsp-write-any (wrap 32 (+ a 4)) 4 (ldb (byte 32 32) v))
  nil)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+        #xFFFFFFFF)
(defconstant +car+        #x60006000)
(defconstant +flow+       #x60007000)
(defconstant +sb+         #x6000C000)
(defconstant +pmc+        #x7000E400)
(defconstant +gicd+       #x50041000)
(defconstant +gicc+       #x50042000)
(defconstant +adma+       #x702E2000)
(defconstant +amisc+      #x702EC000)
(defconstant +amc+        #x702EF000)
(defconstant +agicd+      #x702F9000)
(defconstant +agicc0+     #x702FA000)
(defconstant +tzram+      #x7C010000)
(defconstant +vbar+       #x7C010800)
(defconstant +irq-tramp+  #x7C010A80) ; VBAR_EL1 + 0x280 (EL1h IRQ slot)
(defconstant +irq-body+   #x7C010E00) ; full handler outside 128-byte slot
(defconstant +res-base+   #x80002000) ; DRAM result mailbox for IRQ handler
(defconstant +sp-el1+     #x80008000)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

;; Minimal AArch64 encoders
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

;; Minimal ARMv7 encoders (for ADSP Cortex-A9 in ARAM)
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

(defvar *emit-pc* 0)
(defun emit (insn)
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4)))
(defun emit-imm32 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))
(defun emit-w32 (off val)
  (emit-imm32 1 val)
  (emit (a64-strw 1 0 off)))
(defun emit-r32 (rd off)
  (emit (a64-ldrw rd 0 off)))

(defun emit-el3-to-el1 (target-pa)
  ;; SCR_EL3.RW=1, NS=0 (0x400) so EL1 runs from TZRAM.
  (emit #xD2808000) ; movz x0, #0x400
  (emit #xD51E1100) ; msr scr_el3, x0
  (emit #xD28078A0) ; movz x0, #0x3C5 (EL1h, DAIF masked)
  (emit #xD51E4000) ; msr spsr_el3, x0
  (emit-imm32 0 target-pa)
  (emit #xD51E4020) ; msr elr_el3, x0
  (emit #xD5033FDF) ; isb
  (emit #xD69F03E0)) ; eret

(defun power-on-parts (parts)
  (dolist (p parts) (w32 (+ +pmc+ #x30) (logior #x100 p))))

(defun release-ccplex-core0 ()
  (power-on-parts '(0 15 14))
  (w32 (+ +flow+ #x040) 1)     ; FLOW_CTLR_RAM_REPAIR
  (w32 (+ +sb+ #x230) +tzram+) ; SB_AA64_RESET_LOW
  (w32 (+ +sb+ #x234) 0)       ; SB_AA64_RESET_HIGH
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29))))

(defun test-ccplex-ape-adsp-mailbox-irq ()
  (soc-reset)
  (ccplex-reset)
  (sys.nx.adsp:adsp-power-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)

  ;; 1. Configure CCPLEX GIC-400 for APE_INT1 (SPI 102, ID 134 -> ISENABLER4 bit 6, ITARGETSR33 byte 2 -> CPU 0).
  (w32 (+ +gicd+ #x000) 1)
  (w32 (+ +gicd+ #x110) (ash 1 6))
  (soc-write32 (+ +gicd+ #x884) #x00010000 #x00FF0000)
  (w32 (+ +gicc+ #x000) 1)
  (w32 (+ +gicc+ #x004) #xF0)

  ;; 2. Configure AGIC:
  ;;    ID 64 (SPI 32, MBOX0 full) -> CPU 1 (ADSP)
  ;;    ID 65 (SPI 33, MBOX1 full) -> CPU 0 (CCPLEX)
  (w32 (+ +agicd+ #x000) 3)
  (w32 (+ +agicd+ #x108) #x03)
  (soc-write32 (+ +agicd+ #x840) #x00000102 #x0000FFFF)
  (w32 (+ +agicc0+ #x000) 3)
  (w32 (+ +agicc0+ #x004) #xF8)
  (dev.irq.gic:gic-cpu-write *agic* 1 0 #x00 3 +all+)
  (dev.irq.gic:gic-cpu-write *agic* 1 0 #x04 #xF8 +all+)

  ;; 3. Load ADSP Cortex-A9 program into ARAM 0x0040_1000 via AMC aperture.
  (w32 (+ +amc+ #x700) #xE59FF018) ; EVP reset: LDR PC, [PC, #0x18] -> 0x20
  (w32 (+ +amc+ #x720) #x00401000) ; RESET_VEC -> ARAM 0x0040_1000
  (w32 (+ +amc+ #x028) #x00401000) ; APERTURE_BASE -> ARAM 0x1000
  (setq *emit-pc* (+ +amc+ #x800))
  (emit #xE320F003)                ; 0x00: WFI (wait for MBOX0 full IRQ from CCPLEX)
  (emit (a32-movw 0 #x1100))       ; 0x04: r0 = ARAM ring base 0x0040_1100
  (emit (a32-movt 0 #x0040))       ; 0x08
  (emit (a32-ldr-imm 1 0 #x00))    ; 0x0C: r1 = ring[0] (request payload)
  (emit (a32-movw 2 #xC000))       ; 0x10: r2 = AMISC 0x702EC000
  (emit (a32-movt 2 #x702E))       ; 0x14
  (emit (a32-ldr-imm 3 2 #x58))    ; 0x18: r3 = MBOX0
  (emit (a32-movw 4 #x0000))       ; 0x1C: r4 = 0
  (emit (a32-str-imm 4 2 #x58))    ; 0x20: clear MBOX0 TAG (deassert ADSP IRQ)
  (emit (a32-movw 5 #x00FF))       ; 0x24: r5 = 0x00FF00FF
  (emit (a32-movt 5 #x00FF))       ; 0x28
  (emit (a32-eor-reg 1 1 5))       ; 0x2C: r1 = payload ^ 0x00FF00FF
  (emit (a32-str-imm 1 0 #x04))    ; 0x30: ring[1] = response payload
  (emit (a32-str-imm 3 0 #x08))    ; 0x34: ring[2] = saved MBOX0 word
  (emit (a32-movw 6 #xCAFE))       ; 0x38: r6 = 0x8000CAFE
  (emit (a32-movt 6 #x8000))       ; 0x3C
  (emit (a32-str-imm 6 2 #x5C))    ; 0x40: MBOX1 <- 0x8000CAFE (raises CCPLEX SPI 102)
  (emit #xEAFFFFFE)                ; 0x44: B .

  ;; 4. Load CCPLEX EL3 -> EL1h program + 1-insn B trampoline at VBAR_EL1+0x280.
  (setq *emit-pc* +tzram+)
  (emit-el3-to-el1 (+ +tzram+ #x40))

  (setq *emit-pc* (+ +tzram+ #x40))
  (emit-imm32 0 +vbar+)
  (emit #xD518C000)                ; msr vbar_el1, x0
  (emit-imm32 0 +sp-el1+)
  (emit #x9100001F)                ; mov sp, x0
  ;; AMISC shared semaphore set/read/clear
  (emit-imm32 0 +amisc+)
  (emit-w32 #x20 #x05)             ; SHRD_SMP_STA_SET = 0x05
  (emit-r32 2 #x1C)                ; x2 = 0x05
  (emit-w32 #x24 #x01)             ; SHRD_SMP_STA_CLR = 0x01
  (emit-r32 3 #x1C)                ; x3 = 0x04
  ;; ADMA channel 0 INT_SET -> check CH0/GLOBAL status -> INT_CLEAR
  (emit-imm32 0 +adma+)
  (emit-w32 #x14 1)                ; ADMA_CH0_INT_SET
  (emit-r32 4 #x10)                ; x4 = CH0_INT_STATUS (1)
  (emit-r32 5 #xC20)               ; x5 = GLOBAL_INT_STATUS (1)
  (emit-w32 #x18 1)                ; ADMA_CH0_INT_CLEAR
  (emit-r32 6 #x10)                ; x6 = CH0_INT_STATUS (0)
  (emit-r32 7 #xC20)               ; x7 = GLOBAL_INT_STATUS (0)
  ;; Write ARAM ring[0] request payload and ring MBOX0 to wake ADSP
  (emit-imm32 0 +amc+)
  (emit-w32 #x028 #x00401000)      ; APERTURE_BASE -> ARAM 0x1000
  (emit-w32 #x900 #x12345678)      ; ring[0] = 0x12345678
  (emit-imm32 0 +amisc+)
  (emit-w32 #x58 #x8000BEEF)       ; MBOX0 <- 0x8000BEEF (TAG=1 -> wakes ADSP)
  (emit #xD50342FF)                ; msr daifclr, #2 (unmask IRQ)
  (emit #x14000000)                ; b . (wait for ADSP MBOX1 -> SPI 102 IRQ)

  ;; 1-insn B trampoline at VBAR_EL1 + 0x280 -> +irq-body+
  (w32 +irq-tramp+ (a64-b +irq-tramp+ +irq-body+))

  ;; Full EL1h IRQ handler at +irq-body+
  (setq *emit-pc* +irq-body+)
  (emit-imm32 10 +res-base+)
  (emit-imm32 11 +gicc+)
  (emit (a64-ldrw 12 11 #x0C))     ; w12 = CCPLEX GICC_IAR (134)
  (emit (a64-strw 12 10 #x00))
  (emit-imm32 13 +agicc0+)
  (emit (a64-ldrw 14 13 #x0C))     ; w14 = AGIC CPU0_IAR (65)
  (emit (a64-strw 14 10 #x04))
  (emit-imm32 15 +amisc+)
  (emit (a64-ldrw 16 15 #x5C))     ; w16 = MBOX1 (0x8000CAFE)
  (emit (a64-strw 16 10 #x08))
  (emit (a64-strw 31 15 #x5C))     ; clear MBOX1 TAG (0)
  (emit-imm32 17 +amc+)
  (emit-imm32 18 #x00401000)
  (emit (a64-strw 18 17 #x28))     ; APERTURE_BASE = 0x00401000
  (emit (a64-ldrw 19 17 #x904))    ; w19 = ring[1] (0x12CB5687)
  (emit (a64-strw 19 10 #x0C))
  (emit (a64-ldrw 20 17 #x908))    ; w20 = ring[2] (0x8000BEEF)
  (emit (a64-strw 20 10 #x10))
  (emit (a64-strw 14 13 #x10))     ; AGIC CPU0_EOIR
  (emit (a64-strw 12 11 #x10))     ; CCPLEX GICC_EOIR
  (emit-imm32 21 1)
  (emit (a64-strw 21 10 #x14))     ; done flag = 1
  (emit #xD69F03E0)                ; eret

  ;; 5. Release ADSP from CAR into WFI.
  (w32 (+ +car+ #x2A8) #x80)
  (sys.nx.adsp:adsp-step)
  (w32 (+ +car+ #x29C) #x80)
  (w32 (+ +car+ #x2AC) #x80)
  (dotimes (i 3) (sys.nx.adsp:adsp-step))
  (check "ADSP entered WFI waiting for CCPLEX mailbox 0"
         (list (isa.a32:arm-halted sys.nx.adsp:*adsp*)
               (isa.a32:arm-pc sys.nx.adsp:*adsp*)
               (r32 (+ +amisc+ #x14)))
         '(1 #x00401004 #xC0000000))

  ;; 6. Release CCPLEX core 0, run EL3->EL1 setup through MBOX0 doorbell.
  (release-ccplex-core0)
  (dotimes (i 55) (ccplex-step))
  (let ((c (aref *ccplex* 0)))
    (check "CCPLEX EL1 AMISC semaphore set/clear and ADMA INT_SET/CLEAR sync"
           (list (a64-el c)
                 (aref (a64-x c) 2) (aref (a64-x c) 3)
                 (aref (a64-x c) 4) (aref (a64-x c) 5)
                 (aref (a64-x c) 6) (aref (a64-x c) 7))
           '(1 5 4 1 1 0 0)))
  (check "CCPLEX MBOX0 woke AGIC CPU1 IRQ line for ADSP"
         (dev.irq.gic:gic-irq *agic* 1) 1)

  ;; 7. Run ADSP post-WFI: processes ARAM ring[0], clears MBOX0, writes ring[1], rings MBOX1.
  (dotimes (i 22) (sys.nx.adsp:adsp-step))
  (check "ADSP processed ARAM ring and raised CCPLEX GIC SPI 102 (APE_INT1)"
         (list (isa.a32:arm-halted sys.nx.adsp:*adsp*)
               (dev.irq.gic:gic-irq *agic* 1)
               (dev.irq.gic:gic-irq *agic* 0)
               (dev.irq.gic:gic-irq *gic* 0))
         '(0 0 1 1))

  ;; 8. CCPLEX takes IRQ via VBAR_EL1+0x280 trampoline -> +irq-body+, acks AGIC+GIC, ERETs.
  (ccplex-step)
  (check "CCPLEX EL1h entered VBAR_EL1+0x280 trampoline"
         (list (a64-el (aref *ccplex* 0))
               (a64-pc (aref *ccplex* 0)))
         '(1 #x7C010A80))
  (dotimes (i 35) (ccplex-step))
  (check "CCPLEX EL1h IRQ handler verified mailbox/ARAM round-trip and acked AGIC+GIC"
         (list (r32 (+ +res-base+ #x00))
               (r32 (+ +res-base+ #x04))
               (r32 (+ +res-base+ #x08))
               (r32 (+ +res-base+ #x0C))
               (r32 (+ +res-base+ #x10))
               (r32 (+ +res-base+ #x14))
               (dev.irq.gic:gic-irq *agic* 0)
               (dev.irq.gic:gic-irq *gic* 0))
         '(134 65 #x8000CAFE #x12CB5687 #x8000BEEF 1 0 0))
  (check "no unmapped SoC accesses" *soc-unmapped* 0))

(test-ccplex-ape-adsp-mailbox-irq)
(format t "nx_ccplex_ape_adsp_mailbox_irq: all passed~%")
