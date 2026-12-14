;;;; adsp.lisp - the T210 APE (AMISC, AMC, ARAM, AGIC) and its Cortex-A9 ADSP (lle): reset, mailboxes,
;;;; semaphores, TSC, execution, WFI, and timers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test-nx-adsp
  (:use :cl :core :lib :dev :dev.irq.gic :isa.a32 :sys.nx.soc :sys.nx.adsp))
(in-package :test-nx-adsp)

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

;; 1. Reset state: empty mailbox SPIs (36..39 -> IDs 68..71 -> GICD_ISPENDR2 bits 7:4), WFI clear, PL310 ID
(check "ape reset: mailbox empty SPIs raised in AGIC"
       (logand (gic-dist-read *agic* 0 0 #x208) #xFF) #xF0)
(check "ape reset: ADSP_STATUS not in WFI"
       (soc-read32 #x702EC014) #x80000000)
(check "adsp pl310: ID and cache type"
       (list (sys.nx.adsp::pl310-read #x00) (sys.nx.adsp::pl310-read #x04))
       '(#x410000C9 #x9E440440))

;; 2. Shared mailboxes + AGIC -> CCPLEX GIC SPI 102 (ID 134 -> GICD_ISPENDR4 bit 6)
(soc-write32 #x702F9000 3 +all+)                                 ; AGIC GICD_CTLR
(soc-write32 #x702F9108 #x01 +all+)                               ; enable AGIC ID 64 (mailbox 0 full)
(soc-write32 #x702F9840 #x01 +all+)                               ; target AGIC ID 64 -> CPU 0 (CCPLEX)
(soc-write32 #x702FA000 3 +all+)                                 ; AGIC CPU0 GICC_CTLR
(soc-write32 #x702FA004 #xF8 +all+)                               ; AGIC CPU0 GICC_PMR
(soc-write32 #x702EC058 #x80000001 +all+)                         ; MBOX0 TAG=1 (full)
(check "ape mailbox: TAG=1 sets full SPI and forwards AGIC -> CCPLEX SPI 102"
       (list (logand (gic-dist-read *agic* 0 0 #x208) #xFF)
             (logbitp 6 (gic-dist-read *gic* 0 0 #x210)))
       '(#xE1 t))
(soc-write32 #x702EC058 0 +all+)                                  ; clear MBOX0 TAG
(check "ape mailbox: TAG=0 restores empty SPI and clears CCPLEX SPI 102"
       (list (logand (gic-dist-read *agic* 0 0 #x208) #xFF)
             (logbitp 6 (gic-dist-read *gic* 0 0 #x210)))
       '(#xF0 nil))

;; 3. Arbitrated hardware semaphores + 56-bit TSC latch
(soc-write32 #x702EC02C 1 +all+)                                  ; CPU requests semaphore 0
(soc-write32 #x702EC038 1 +all+)                                  ; ADSP requests semaphore 0 (contended)
(check "ape sema: CPU owns sem 0, ADSP request queued"
       (list (soc-read32 #x702EC028) (soc-read32 #x702EC034) (soc-read32 #x702EC040))
       '(1 0 1))
(soc-write32 #x702EC030 1 +all+)                                  ; CPU releases semaphore 0
(check "ape sema: release passes ownership to waiting ADSP"
       (list (soc-read32 #x702EC028) (soc-read32 #x702EC034) (soc-read32 #x702EC040))
       '(0 1 0))

(soc-write32 #x700F0000 1 +all+)                                  ; SysCtr0 enable
(soc-advance 1000)                                                ; 19200 counts
(let ((hi (soc-read32 #x702EC048))
      (latched (logbitp 31 (soc-read32 #x702EC04C)))
      (lo (soc-read32 #x702EC048))
      (cleared (logbitp 31 (soc-read32 #x702EC04C))))
  (check "ape TSC: high-then-low latch sequence" (list hi latched lo cleared) '(0 t 19200 nil)))

;; 4. AMC EVP + ARAM aperture + ADSP A32 execution + WFI + CAR hold-in-reset
(soc-write32 #x702EF700 #xE59FF018 +all+)                         ; EVP reset: LDR PC, [PC, #0x18] -> 0x20
(soc-write32 #x702EF720 #x00401000 +all+)                         ; RESET_VEC -> ARAM 0x1000
(soc-write32 #x702EF028 #x00401000 +all+)                         ; APERTURE_BASE -> ARAM 0x1000
(soc-write32 #x702EF800 #xE3010234 +all+)                         ; MOVW R0, #0x1234
(soc-write32 #x702EF804 #xE34A0BCD +all+)                         ; MOVT R0, #0xABCD
(soc-write32 #x702EF808 #xE58F0010 +all+)                         ; STR  R0, [PC, #0x10] -> #x00401020
(soc-write32 #x702EF80C #xE320F003 +all+)                         ; WFI
(soc-write32 #x702EF810 #xEAFFFFFE +all+)                         ; B .

;; Release ADSP from CAR: hold RST_DEV_Y_SET bit 7 while stepping once, enable CLK_OUT_ENB_Y_SET bit 7, clear RST_DEV_Y_CLR
(soc-write32 #x600062A8 #x80 +all+)
(adsp-step)
(soc-write32 #x6000629C #x80 +all+)
(soc-write32 #x600062AC #x80 +all+)
(dotimes (i 5) (adsp-step))
(check "adsp exec: ARAM store via MOVW/MOVT/STR + WFI raises ADSP_STATUS and AGIC SPI 84"
       (list (soc-read32 #x702EF820)
             (arm-halted *adsp*)
             (soc-read32 #x702EC014)
             (logbitp 20 (gic-dist-read *agic* 0 0 #x20C)))
       '(#xABCD1234 1 #xC0000000 t))

;; Private timer tick while halted: triggers PPI 29 on ADSP GIC
(adsp-write-any #x00C00600 4 0)                                   ; counter = 0 (expires on first tick)
(adsp-write-any #x00C00608 4 5)                                   ; enable + IRQ enable
(adsp-step)                                                       ; tick -> status=1, lines raised next step
(sys.nx.adsp::adsp-lines)
(check "adsp ptmr: expires and asserts ADSP GIC PPI 29"
       (list (adsp-read-any #x00C0060C 4)
             (logbitp 29 (gic-dist-read *adsp-gic* 0 0 #x200)))
       '(1 t))

;; ADSP can read/write AMISC mailboxes (702C_0000h..702F_FFFFh); Private Watchdog triggers PPI 30
(adsp-write-any #x702EC058 4 #x80001234)
(adsp-write-any #x00C00620 4 0)                                   ; watchdog counter = 0
(adsp-write-any #x00C00628 4 5)                                   ; enable + IRQ enable
(adsp-step)
(sys.nx.adsp::adsp-lines)
(check "adsp AMISC mailbox + private watchdog PPI 30"
       (list (adsp-read-any #x702EC058 4)
             (adsp-read-any #x00C0062C 4)
             (logbitp 30 (gic-dist-read *adsp-gic* 0 0 #x200)))
       '(#x80001234 1 t))

;; Holding ADSP back in reset clears ADSP_STATUS WFI bit and AGIC SPI 84
(soc-write32 #x600062A8 #x80 +all+)
(adsp-step)
(check "adsp hold in reset: clears ADSP_STATUS WFI bit and AGIC SPI 84"
       (list (soc-read32 #x702EC014)
             (logbitp 20 (gic-dist-read *agic* 0 0 #x20C)))
       '(#x80000000 nil))

(adsp-power-reset)
(check "adsp-power-reset resets instruction count and watchdog status"
       (list *adsp-insns* (adsp-read-any #x00C0062C 4)) '(0 0))
