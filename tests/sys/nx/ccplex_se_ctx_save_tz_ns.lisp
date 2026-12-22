;;;; ccplex_se_ctx_save_tz_ns.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying uncovered Security Engine (7001_2000h) and TrustZone paths from guest code:
;;;;   1. PMC_CRYPTO_OP (7000_E4F4h bit 0) gating SE_OPERATION (7001_2008h) in soc-write32.
;;;;   2. SE CTX_SAVE (SE_OPERATION = 2) from Secure EL3 across all five supported sources:
;;;;      SRC=6 (SRK zero block), SRC=0 (MEM via IN_LL/OUT_LL), SRC=2 (AES KEYTABLE),
;;;;      SRC=1 (STICKY_BITS header & keyslot access words), and SRC=4 (RSA KEYTABLE),
;;;;      plus GIC SPI 58 (INTID 90) pending via SE_INT_ENABLE / SE_INT_STATUS (W1C).
;;;;   3. TrustZone Secure EL3 -> NS EL1h isolation on SE and TZRAM:
;;;;      - SE_TZRAM_SECURITY (004h bit 0) denies NS TZRAM reads/writes and increments
;;;;        *soc-tzram-denied*.
;;;;      - SE_CRYPTO_SECURITY_PERKEY (280h) hides/protects Secure-only AES slot 0 while
;;;;        allowing NS read/write on slot 5.
;;;;      - SE_RSA_SECURITY_PERKEY (40Ch) hides Secure-only RSA slot 0 and access reg.
;;;;      - NS writes to Secure-only sticky registers (000h, 004h, 280h) are ignored.
;;;;      - NS CTX_SAVE (SE_OPERATION = 2) fails with ERR_STAT (10010h) / ERR_STATUS (4h).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+          #xFFFFFFFF)
(defconstant +car+          #x60006000)
(defconstant +flow+         #x60007000)
(defconstant +sb+           #x6000C000)
(defconstant +gicd+         #x50041000)
(defconstant +gicc+         #x50042000)
(defconstant +pmc+          #x7000E400)
(defconstant +se+           #x70012000)
(defconstant +tzram+        #x7C010000)
(defconstant +tzram-cookie+ #x7C010F00)

;; DRAM layout (identity-mapped PA)
(defconstant +el1-code+     #x80010000)
(defconstant +shared+       #x80020000)
(defconstant +se-in-ll+     #x80030000)
(defconstant +se-out-ll+    #x80030020)
(defconstant +se-out-base+  #x80030100) ; 8 x 16-byte ciphertext slots
(defconstant +se-in-zero+   #x80030200) ; 16 zero bytes
(defconstant +se-in-slot5+  #x80030220) ; 16 bytes matching AES keyslot 5 words 0..3

(defconstant +cookie-val+   #x5EC0CAFE)
(defconstant +done-mark+    #xBEEF0087)
(defconstant +spi58-bit+    #x04000000) ; GIC INTID 90 (SPI 58) in bank 2

(defun w32-mmio (pa v) (soc-write32 pa v +all+))

;; Minimal AArch64 encoders
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-msr-hcr-el2 (rt)  (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)  (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)  (logior #xD51E4020 rt))

(defconstant +insn-isb+  #xD5033FDF)
(defconstant +insn-eret+ #xD69F03E0)
(defconstant +insn-wfi+  #xD503207F)

(defvar *emit-pc* 0)
(defvar *emit-dram-p* nil)

(defun emit-at (addr dram-p)
  (setq *emit-pc* addr *emit-dram-p* dram-p))

(defun emit (insn)
  (if *emit-dram-p*
      (dev-dma-write32 *emit-pc* insn)
      (w32-mmio *emit-pc* insn))
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (let ((lo (logand val #xFFFF))
        (hi (logand (ash val -16) #xFFFF)))
    (emit (a64-movz rd lo 0))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-mmio-w32 (base-reg off val)
  (emit-imm32 1 val)
  (emit (a64-strw 1 base-reg off)))

(defun emit-ctx-save (cfg out-addr save-stat-off save-pend-off)
  ;; Point OUT_LL descriptor buffer address to out-addr
  (emit-imm32 1 out-addr)
  (emit (a64-strw 1 22 #x04))
  ;; Clear SE_INT_STATUS (W1C)
  (emit-mmio-w32 19 #x010 +all+)
  ;; Program SE_CTX_SAVE_CONFIG and trigger SE_OPERATION = 2 (CTX_SAVE)
  (emit-mmio-w32 19 #x070 cfg)
  (emit-mmio-w32 19 #x008 2)
  ;; Save SE_INT_STATUS (and optional GICD_ISPENDR2)
  (emit (a64-ldrw 2 19 #x010))
  (emit (a64-strw 2 20 save-stat-off))
  (when save-pend-off
    (emit (a64-ldrw 2 17 #x208))
    (emit (a64-strw 2 20 save-pend-off))))

(defun read-block16 (pa)
  (list (dev-dma-read32 pa)
        (dev-dma-read32 (+ pa 4))
        (dev-dma-read32 (+ pa 8))
        (dev-dma-read32 (+ pa 12))))

(defun nonzero-block-p (blk)
  (not (equal blk '(0 0 0 0))))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)

  ;; Pre-populate SE linked-list descriptors and plaintext buffers in DRAM
  (dev-dma-write32 +se-in-ll+ 0)              ; 1 entry
  (dev-dma-write32 (+ +se-in-ll+ 4) +se-in-zero+)
  (dev-dma-write32 (+ +se-in-ll+ 8) 16)
  (dev-dma-write32 +se-out-ll+ 0)             ; 1 entry
  (dev-dma-write32 (+ +se-out-ll+ 4) +se-out-base+)
  (dev-dma-write32 (+ +se-out-ll+ 8) 16)
  (dotimes (i 4)
    (dev-dma-write32 (+ +se-in-zero+ (* 4 i)) 0)
    (dev-dma-write32 (+ +se-in-slot5+ (* 4 i)) (+ #x55550000 i)))

  ;; --- Secure EL3 program in TZRAM (+tzram+) ---
  (emit-at +tzram+ nil)
  (emit-imm32 17 +gicd+)          ; x17 = GICD
  (emit-imm32 18 +gicc+)          ; x18 = GICC
  (emit-imm32 19 +se+)            ; x19 = SE
  (emit-imm32 20 +shared+)        ; x20 = shared DRAM results
  (emit-imm32 21 +se-in-ll+)      ; x21 = IN_LL
  (emit-imm32 22 +se-out-ll+)     ; x22 = OUT_LL
  (emit-imm32 23 +pmc+)           ; x23 = PMC
  (emit-imm32 24 +tzram-cookie+)  ; x24 = TZRAM cookie

  ;; Configure GIC in Secure EL3 BEFORE setting SCR_EL3.NS = 1
  (emit-mmio-w32 17 #x000 3)               ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-mmio-w32 17 #x088 +spi58-bit+)     ; GICD_IGROUPR2: SPI 58 (INTID 90) Group 1 (NS)
  (emit-mmio-w32 17 #x108 +spi58-bit+)     ; GICD_ISENABLER2: enable SPI 58
  (emit-mmio-w32 17 #x858 #x00010000)      ; GICD_ITARGETSR22 byte 2 (INTID 90) -> Core 0
  (emit-mmio-w32 18 #x004 #xFF)            ; GICC_PMR = 0xFF
  (emit-mmio-w32 18 #x000 3)               ; GICC_CTLR = EnableGrp0 | EnableGrp1

  ;; Enable SE ERR_STAT (16) and OP_DONE (4) interrupts
  (emit-mmio-w32 19 #x00C #x00010010)
  ;; Program IN_LL and OUT_LL base pointers
  (emit (a64-strw 21 19 #x018))
  (emit (a64-strw 22 19 #x024))

  ;; Load Secure AES slot 0 words 0..3 and NS-allowed AES slot 5 words 0..3
  (dotimes (w 4)
    (emit-mmio-w32 19 #x31C (logior (ash 0 4) w))
    (emit-mmio-w32 19 #x320 (+ #x11110000 w)))
  (dotimes (w 4)
    (emit-mmio-w32 19 #x31C (logior (ash 5 4) w))
    (emit-mmio-w32 19 #x320 (+ #x55550000 w)))

  ;; Load Secure RSA slot 0 exponent words 0..3 (ty=0) and modulus words 0..3 (ty=1 at bit 6)
  (dotimes (w 4)
    (emit-mmio-w32 19 #x420 w)
    (emit-mmio-w32 19 #x424 (+ #xBB000001 w))
    (emit-mmio-w32 19 #x420 (logior #x40 w))
    (emit-mmio-w32 19 #x424 (+ #xAA000001 w)))

  ;; Lock AES slot 0 Secure-only (keep slot 5 NS) and RSA slot 0 Secure-only
  (emit-mmio-w32 19 #x280 #xFFFE)
  (emit-mmio-w32 19 #x40C #x0002)

  ;; Write TZRAM cookie (SE_TZRAM_SECURITY bit 0 defaults to 1 = locked)
  (emit-mmio-w32 24 0 +cookie-val+)

  ;; Part 1: PMC_CRYPTO_OP (7000_E4F4h bit 0) gates SE_OPERATION (7001_2008h)
  (emit-mmio-w32 23 #x0F4 1)               ; disable SE ops via PMC_CRYPTO_OP
  (emit-mmio-w32 19 #x010 +all+)           ; clear SE_INT_STATUS
  (emit-mmio-w32 19 #x070 #xC0000000)      ; SRC = 6 (SRK zero block)
  (emit-mmio-w32 19 #x008 2)               ; dropped!
  (emit (a64-ldrw 2 19 #x010))
  (emit (a64-strw 2 20 #x04))              ; [shared+04] = 0
  (emit-mmio-w32 23 #x0F4 0)               ; re-enable SE ops

  ;; Part 2: SE CTX_SAVE across SRC=6, 0, 2, 1 (hdr & sticky), 4 (RSA)
  ;; SRC=6 -> out+00 (also verify GICD_ISPENDR2 bit 26 asserts SPI 58 / INTID 90)
  (emit-ctx-save #xC0000000 (+ +se-out-base+ #x00) #x08 #x0C)

  ;; SRC=0 (MEM with 16 zero bytes) -> out+10 (must match SRC=6)
  (emit-ctx-save #x00000000 (+ +se-out-base+ #x10) #x10 nil)

  ;; SRC=2 (KEYTABLE kidx=5, wq=0) -> out+20
  (emit-ctx-save #x45000000 (+ +se-out-base+ #x20) #x14 nil)

  ;; SRC=0 (MEM with slot 5 words 0..3) -> out+30 (must match SRC=2)
  (emit-imm32 1 +se-in-slot5+)
  (emit (a64-strw 1 21 #x04))
  (emit-ctx-save #x00000000 (+ +se-out-base+ #x30) #x18 nil)

  ;; SRC=1 (STICKY_BITS wq=0 header and wq=1 slot sticky words) -> out+40, out+50
  (emit-ctx-save #x20000000 (+ +se-out-base+ #x40) #x1C nil)
  (emit-ctx-save #x20001000 (+ +se-out-base+ #x50) #x20 nil)

  ;; SRC=4 (RSA_KEYTABLE kidx=0, rsa_wq=0) -> out+60
  (emit-ctx-save #x80000000 (+ +se-out-base+ #x60) #x24 nil)

  ;; SRC=6 repeated -> out+70 (determinism check vs out+00)
  (emit-ctx-save #xC0000000 (+ +se-out-base+ #x70) #x28 nil)

  ;; Clear SE_INT_STATUS before dropping to NS EL1h
  (emit-mmio-w32 19 #x010 +all+)

  ;; Transition Secure EL3 -> NS EL1h in DRAM
  (emit-imm32 0 #x80000000)                 ; HCR_EL2.RW = 1
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 #x00000401)                 ; SCR_EL3.RW | NS
  (emit (a64-msr-scr-el3 0))
  (emit-imm32 0 #x000003C5)                 ; SPSR_EL3 = EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 +el1-code+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; --- NS EL1h program in DRAM (+el1-code+) ---
  (emit-at +el1-code+ t)

  ;; Part 3a: TZRAM read/write denial when SE_TZRAM_SECURITY bit 0 = 1
  (emit (a64-ldrw 2 24 0))
  (emit (a64-strw 2 20 #x2C))              ; [shared+2C] = 0 (denied read)
  (emit-mmio-w32 24 0 #xDEADBEEF)          ; denied write (dropped)

  ;; Part 3b: Secure AES slot 0 and access word hidden in NS
  (emit-mmio-w32 19 #x31C #x00)            ; slot 0 word 0
  (emit (a64-ldrw 2 19 #x320))
  (emit (a64-strw 2 20 #x30))              ; [shared+30] = 0
  (emit (a64-ldrw 2 19 #x284))             ; slot 0 KEYTABLE_ACCESS
  (emit (a64-strw 2 20 #x34))              ; [shared+34] = 0

  ;; Part 3c: Secure RSA slot 0 and access word hidden in NS
  (emit-mmio-w32 19 #x420 #x40)            ; RSA slot 0 modulus word 0
  (emit (a64-ldrw 2 19 #x424))
  (emit (a64-strw 2 20 #x38))              ; [shared+38] = 0
  (emit (a64-ldrw 2 19 #x410))             ; RSA slot 0 KEYTABLE_ACCESS
  (emit (a64-strw 2 20 #x3C))              ; [shared+3C] = 0

  ;; Part 3d: NS-allowed AES slot 5 read/write succeeds
  (emit-mmio-w32 19 #x31C #x50)            ; slot 5 word 0
  (emit (a64-ldrw 2 19 #x320))
  (emit (a64-strw 2 20 #x40))              ; [shared+40] = #x55550000
  (emit-mmio-w32 19 #x320 #x55AA55AA)
  (emit (a64-ldrw 2 19 #x320))
  (emit (a64-strw 2 20 #x44))              ; [shared+44] = #x55AA55AA

  ;; Part 3e: NS writes to Secure-only sticky regs are ignored
  (emit-mmio-w32 19 #x000 0)               ; SE_SE_SECURITY
  (emit-mmio-w32 19 #x004 0)               ; SE_TZRAM_SECURITY
  (emit-mmio-w32 19 #x280 0)               ; SE_CRYPTO_SECURITY_PERKEY

  ;; Part 3f: NS CTX_SAVE fails with ERR_STAT | OP_DONE (10010h) and ERR_STATUS (4h)
  (emit-mmio-w32 19 #x070 #xC0000000)
  (emit-mmio-w32 19 #x008 2)
  (emit (a64-ldrw 2 19 #x010))
  (emit (a64-strw 2 20 #x48))              ; [shared+48] = #x00010010
  (emit (a64-ldrw 2 19 #x804))
  (emit (a64-strw 2 20 #x4C))              ; [shared+4C] = #x00000004

  ;; Completion marker + exit WFI
  (emit-imm32 1 +done-mark+)
  (emit (a64-strw 1 20 #x00))
  (emit +insn-wfi+)

  ;; Power on CCPLEX Core 0 via PMC, FLOW, SB, CAR
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ +flow+ #x040) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (dotimes (i 2500)
    (ccplex-step)
    (when (= (dev-dma-read32 +shared+) +done-mark+)
      (return)))

  (check "completion marker" (dev-dma-read32 +shared+) +done-mark+)
  (check "PMC_CRYPTO_OP gates SE_OPERATION" (dev-dma-read32 (+ +shared+ #x04)) 0)
  (check "SE CTX_SAVE status and GIC SPI 58 pending"
         (list (dev-dma-read32 (+ +shared+ #x08))
               (logand (dev-dma-read32 (+ +shared+ #x0C)) +spi58-bit+)
               (dev-dma-read32 (+ +shared+ #x10))
               (dev-dma-read32 (+ +shared+ #x14))
               (dev-dma-read32 (+ +shared+ #x18))
               (dev-dma-read32 (+ +shared+ #x1C))
               (dev-dma-read32 (+ +shared+ #x20))
               (dev-dma-read32 (+ +shared+ #x24))
               (dev-dma-read32 (+ +shared+ #x28)))
         (list #x1A +spi58-bit+ #x1A #x1A #x1A #x1A #x1A #x1A #x1A))

  (let ((b-srk    (read-block16 (+ +se-out-base+ #x00)))
        (b-zero   (read-block16 (+ +se-out-base+ #x10)))
        (b-slot5  (read-block16 (+ +se-out-base+ #x20)))
        (b-mem5   (read-block16 (+ +se-out-base+ #x30)))
        (b-stk0   (read-block16 (+ +se-out-base+ #x40)))
        (b-stk1   (read-block16 (+ +se-out-base+ #x50)))
        (b-rsa0   (read-block16 (+ +se-out-base+ #x60)))
        (b-srk2   (read-block16 (+ +se-out-base+ #x70))))
    (check "CTX_SAVE SRC=6 matches SRC=0 zero block and is deterministic"
           (list (nonzero-block-p b-srk)
                 (equal b-srk b-zero)
                 (equal b-srk b-srk2))
           '(t t t))
    (check "CTX_SAVE SRC=2 slot 5 matches SRC=0 MEM block"
           (list (nonzero-block-p b-slot5)
                 (equal b-slot5 b-mem5)
                 (not (equal b-slot5 b-srk)))
           '(t t t))
    (check "CTX_SAVE SRC=1 sticky and SRC=4 RSA produce distinct non-zero blocks"
           (list (nonzero-block-p b-stk0)
                 (nonzero-block-p b-stk1)
                 (nonzero-block-p b-rsa0)
                 (not (equal b-stk0 b-srk))
                 (not (equal b-stk1 b-stk0))
                 (not (equal b-rsa0 b-srk)))
           '(t t t t t t)))

  (check "NS TZRAM denied and cookie preserved"
         (list (dev-dma-read32 (+ +shared+ #x2C))
               sys.nx.soc::*soc-tzram-denied*
               (dev-dma-read32 +tzram-cookie+))
         (list 0 2 +cookie-val+))
  (check "NS hides Secure AES/RSA slot 0 and allows AES slot 5"
         (list (dev-dma-read32 (+ +shared+ #x30))
               (dev-dma-read32 (+ +shared+ #x34))
               (dev-dma-read32 (+ +shared+ #x38))
               (dev-dma-read32 (+ +shared+ #x3C))
               (dev-dma-read32 (+ +shared+ #x40))
               (dev-dma-read32 (+ +shared+ #x44)))
         '(0 0 0 0 #x55550000 #x55AA55AA))
  (check "NS sticky writes ignored and NS CTX_SAVE rejected"
         (list (dev-dma-read32 (+ +shared+ #x48))
               (dev-dma-read32 (+ +shared+ #x4C))
               (dev-reg sys.nx.soc::*se* #x000)
               (dev-reg sys.nx.soc::*se* #x004)
               (dev-reg sys.nx.soc::*se* #x280))
         '(#x00010010 #x00000004 #x00010005 #x00000001 #x0000FFFE))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0)
  (format t "nx_ccplex_se_ctx_save_tz_ns: all passed~%"))

(run-test)
