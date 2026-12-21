;;;; adsp_wfi_l2c.lisp - ADSP Cortex-A9 ARAM execution, WFI idle/wake via APE mailbox IRQ, PL310 L2C, and reset cleanup (lle).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test-nx-adsp-wfi-l2c
  (:use :cl :core :lib :dev :dev.irq.gic :isa.a32 :sys.nx.soc :sys.nx.adsp))
(in-package :test-nx-adsp-wfi-l2c)

(defun isa.a32:arm-bus-read8 (a) (declare (type u32 a)) (adsp-read-any a 1))
(defun isa.a32:arm-bus-read16 (a) (declare (type u32 a)) (adsp-read-any a 2))
(defun isa.a32:arm-bus-read32 (a) (declare (type u32 a)) (adsp-read-any a 4))
(defun isa.a32:arm-bus-read64 (a)
  (declare (type u32 a))
  (logior (adsp-read-any a 4) (ash (adsp-read-any (wrap 32 (+ a 4)) 4) 32)))
(defun isa.a32:arm-bus-write8 (a v) (declare (type u32 a) (type u8 v)) (adsp-write-any a 1 v) nil)
(defun isa.a32:arm-bus-write16 (a v) (declare (type u32 a) (type u16 v)) (adsp-write-any a 2 v) nil)
(defun isa.a32:arm-bus-write32 (a v) (declare (type u32 a v)) (adsp-write-any a 4 v) nil)
(defun isa.a32:arm-bus-write64 (a v)
  (declare (type u32 a) (type u64 v))
  (adsp-write-any a 4 (ldb (byte 32 0) v))
  (adsp-write-any (wrap 32 (+ a 4)) 4 (ldb (byte 32 32) v))
  nil)

(defconstant +all+ #xFFFFFFFF)
(defun check (label got want)
  (if (equal got want)
      (progn (host-write-string "ok ") (host-write-string label) (host-newline))
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(soc-reset)
(adsp-power-reset)

;; 1. Load ARM program into ARAM via AMC aperture (0x0040_1000) and enter WFI
(soc-write32 #x702EF700 #xE59FF018 +all+)                         ; EVP reset: LDR PC, [PC, #0x18] -> 0x20
(soc-write32 #x702EF720 #x00401000 +all+)                         ; RESET_VEC -> ARAM 0x0040_1000
(soc-write32 #x702EF028 #x00401000 +all+)                         ; APERTURE_BASE -> ARAM 0x1000
(soc-write32 #x702EF800 #xE3040321 +all+)                         ; MOVW R0, #0x4321
(soc-write32 #x702EF804 #xE3410234 +all+)                         ; MOVT R0, #0x1234
(soc-write32 #x702EF808 #xE58F0014 +all+)                         ; STR  R0, [PC, #0x14] -> #x00401024
(soc-write32 #x702EF80C #xE320F003 +all+)                         ; WFI
(soc-write32 #x702EF810 #xE3081765 +all+)                         ; MOVW R1, #0x8765
(soc-write32 #x702EF814 #xE3451678 +all+)                         ; MOVT R1, #0x5678
(soc-write32 #x702EF818 #xE58F100C +all+)                         ; STR  R1, [PC, #0x0C] -> #x0040102C
(soc-write32 #x702EF81C #xEAFFFFFE +all+)                         ; B .

;; Release ADSP from CAR: assert reset while stepping once, enable clock, deassert reset
(soc-write32 #x600062A8 #x80 +all+)
(adsp-step)
(soc-write32 #x6000629C #x80 +all+)
(soc-write32 #x600062AC #x80 +all+)
(dotimes (i 5) (adsp-step))
(check "adsp wfi enter: stores pre-WFI word, sets halted, raises ADSP_STATUS and AGIC SPI 84"
       (list (soc-read32 #x702EF824)
             (arm-halted *adsp*)
             (arm-pc *adsp*)
             (soc-read32 #x702EC014)
             (logbitp 20 (gic-dist-read *agic* 0 0 #x20C)))
       '(#x12344321 1 #x00401010 #xC0000000 t))

;; Idle steps while no IRQ is asserted do not advance PC or leave WFI
(dotimes (i 3) (adsp-step))
(check "adsp wfi idle: stays halted at same PC without executing post-WFI store"
       (list (arm-halted *adsp*)
             (arm-pc *adsp*)
             (soc-read32 #x702EF82C))
       '(1 #x00401010 0))

;; 2. Wake ADSP from WFI via APE shared mailbox 1 full IRQ (SPI 33 -> AGIC ID 65 -> CPU interface 1)
(soc-write32 #x702F9000 3 +all+)                                 ; AGIC GICD_CTLR
(soc-write32 #x702F9108 #x02 +all+)                               ; enable AGIC ID 65 (mailbox 1 full)
(soc-write32 #x702F9840 #x00000200 #x0000FF00)                    ; target AGIC ID 65 -> CPU 1 (ADSP)
(gic-cpu-write *agic* 1 0 #x00 3 +all+)                           ; AGIC CPU1 GICC_CTLR
(gic-cpu-write *agic* 1 0 #x04 #xF8 +all+)                        ; AGIC CPU1 GICC_PMR
(soc-write32 #x702EC05C #x8000CAFE +all+)                         ; MBOX1 TAG=1 (full)
(check "ape mbox1: TAG=1 raises AGIC CPU1 IRQ"
       (list (logbitp 1 (gic-dist-read *agic* 0 0 #x208))
             (gic-irq *agic* 1))
       '(t 1))

;; Step wakes ADSP (bypassing disabled ADSP GIC CPU0) and runs post-WFI instructions
(dotimes (i 3) (adsp-step))
(check "adsp wfi wake: clears halted, resumes post-WFI store, clears ADSP_STATUS and AGIC SPI 84"
       (list (arm-halted *adsp*)
             (arm-pc *adsp*)
             (soc-read32 #x702EF82C)
             (soc-read32 #x702EC014)
             (logbitp 20 (gic-dist-read *agic* 0 0 #x20C)))
       '(0 #x0040101C #x56788765 #x80000000 nil))

(soc-write32 #x702EC05C 0 +all+)                                  ; clear MBOX1 TAG
(check "ape mbox1: TAG=0 deasserts AGIC CPU1 IRQ"
       (gic-irq *agic* 1) 0)

;; 3. PL310 L2C (0x00C0_2000..0x00C0_2FFF): RO ID/type, CTRL enable/disable, AUX_CTRL R/W, self-clearing maintenance
(adsp-write-any #x00C02000 4 #x12345678)
(adsp-write-any #x00C02004 4 #x87654321)
(check "pl310 ro: CACHE_ID and CACHE_TYPE ignore writes"
       (list (adsp-read-any #x00C02000 4)
             (adsp-read-any #x00C02004 4))
       '(#x410000C9 #x9E440440))

(adsp-write-any #x00C02100 4 1)
(let ((en (adsp-read-any #x00C02100 4)))
  (adsp-write-any #x00C02100 4 0)
  (check "pl310 ctrl: enable and disable"
         (list en (adsp-read-any #x00C02100 4))
         '(1 0)))

(adsp-write-any #x00C02104 4 #x72060000)
(let ((aux1 (adsp-read-any #x00C02104 4)))
  (adsp-write-any #x00C02104 4 #x02020000)
  (check "pl310 aux_ctrl: read-write"
         (list aux1 (adsp-read-any #x00C02104 4))
         '(#x72060000 #x02020000)))

(adsp-write-any #x00C02730 4 1)                                   ; CACHE_SYNC
(adsp-write-any #x00C02770 4 #x80000000)                          ; INV_PA
(adsp-write-any #x00C0277C 4 #xFF)                                ; INV_WAY
(adsp-write-any #x00C027B0 4 #x80000000)                          ; CLEAN_PA
(adsp-write-any #x00C027BC 4 #xFF)                                ; CLEAN_WAY
(adsp-write-any #x00C027F0 4 #x80000000)                          ; CLEAN_INV_PA
(adsp-write-any #x00C027FC 4 #xFF)                                ; CLEAN_INV_WAY
(check "pl310 maint: sync and way/pa maintenance self-clear to 0"
       (list (adsp-read-any #x00C02730 4)
             (adsp-read-any #x00C02770 4)
             (adsp-read-any #x00C0277C 4)
             (adsp-read-any #x00C027B0 4)
             (adsp-read-any #x00C027BC 4)
             (adsp-read-any #x00C027F0 4)
             (adsp-read-any #x00C027FC 4))
       '(0 0 0 0 0 0 0))

;; 4. Reset cleanup and zero unmapped accesses
(adsp-reset)
(check "adsp-reset: clears pc, halted, irq line, and WFI status"
       (list (arm-pc *adsp*)
             (arm-halted *adsp*)
             (arm-irq-line *adsp*)
             (soc-read32 #x702EC014))
       '(0 0 0 #x80000000))

(soc-reset)
(adsp-power-reset)
(check "soc-reset: clears PL310 config, keeps ID/type, resets insns, zero unmapped"
       (list (adsp-read-any #x00C02100 4)
             (adsp-read-any #x00C02104 4)
             (adsp-read-any #x00C02000 4)
             (adsp-read-any #x00C02004 4)
             *adsp-insns*
             *soc-unmapped*)
       '(0 0 #x410000C9 #x9E440440 0 0))
