;;;; ccplex_se_irq.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying Security Engine (7001_2000h, GIC SPI 58 / INTID 90, LIC bank 1 bit 26)
;;;; synchronous IRQ propagation without host soc-irqs calls, masked INT_STATUS latching,
;;;; W1C clearing before GICC_EOIR, and AES-128 ECB encrypt->decrypt round-trip via two IRQs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+   #xFFFFFFFF)
(defconstant +car+   #x60006000)
(defconstant +flow+  #x60007000)
(defconstant +sb+    #x6000C000)
(defconstant +lic+   #x60004000)
(defconstant +pmc+   #x7000E400)
(defconstant +se+    #x70012000)
(defconstant +gicd+  #x50041000)
(defconstant +gicc+  #x50042000)
(defconstant +tzram+ #x7C010000)

;; Security Engine register byte offsets (UNVERIFIED live boot)
(defconstant +se-op+        #x008) ; OPERATION (1=START)
(defconstant +se-int-en+    #x00C) ; INT_ENABLE
(defconstant +se-int-sts+   #x010) ; INT_STATUS (W1C: bit 1 IN_DONE, bit 3 OUT_DONE, bit 4 OP_DONE)
(defconstant +se-cfg+       #x014) ; CONFIG (enc-alg=1 AES in bits 15:12, dec-alg=1 AES in bits 11:8)
(defconstant +se-in-ll+     #x018) ; IN_LL_ADDR
(defconstant +se-out-ll+    #x024) ; OUT_LL_ADDR
(defconstant +se-cryp-cfg+  #x304) ; CRYPTO_CONFIG (bit 8 = encrypt)
(defconstant +se-last-blk+  #x318) ; CRYPTO_LAST_BLOCK (0 = 1 block)
(defconstant +se-kt-addr+   #x31C) ; CRYPTO_KEYTABLE_ADDR
(defconstant +se-kt-data+   #x320) ; CRYPTO_KEYTABLE_DATA

;; T210 GIC-400 INTID (32 + SPI 58 = 90 -> ISENABLER2 bit 26; UNVERIFIED live boot)
(defconstant +irq-se+ 90)

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared state, IRQ log, SE DMA buffers)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)
(defconstant +irq-log+   #x80020100)
(defconstant +in-ll+     #x80100000)
(defconstant +out-ll+    #x80100100)
(defconstant +pt-buf+    #x80100200)
(defconstant +ct-buf+    #x80100300)
(defconstant +dec-in-ll+ #x80100400)
(defconstant +dec-out-ll+ #x80100500)
(defconstant +dec-buf+   #x80100600)

(defconstant +done-mark+ #xBEEF0073)

(defun w32-mmio (pa v) (soc-write32 pa v +all+))
(defun r32-mmio (pa) (soc-read32 pa))

;; Minimal AArch64 instruction encoders
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-strw-idx (rt rn rm)
  ;; STR Wt, [Xn, Xm, LSL #2]
  (logior #xB8207800 (ash rm 16) (ash rn 5) rt))
(defun a64-msr-hcr-el2 (rt)  (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)  (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)  (logior #xD51E4020 rt))
(defun a64-msr-vbar-el1 (rt) (logior #xD518C000 rt))
(defun a64-mov-sp (rt)       (logior #x9100001F (ash rt 5)))
(defun a64-and-imm3ff (rd rn) (logior #x12002400 (ash rn 5) rd))
(defun a64-add-imm (rd rn i) (logior #x11000000 (ash (logand i #xFFF) 10) (ash rn 5) rd))
(defun a64-cmp-imm (rn i)    (logior #x7100001F (ash (logand i #xFFF) 10) (ash rn 5)))
(defun a64-bcond (cond off)  (logior #x54000000 (ash (logand off #x7FFFF) 5) (logand cond #xF)))
(defun a64-b (off)           (logior #x14000000 (logand off #x3FFFFFF)))

(defconstant +insn-nop+     #xD503201F)
(defconstant +insn-isb+     #xD5033FDF)
(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-daifclr+ #xD50342FF) ; MSR DAIFClr, #2 (unmask IRQ)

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

(defun emit-mmio-w32 (base off val)
  (emit-imm32 0 base)
  (emit-imm32 1 val)
  (emit (a64-strw 1 0 off)))

(defun emit-se-key-w (slot word val)
  (emit-mmio-w32 +se+ +se-kt-addr+ (logior (ash slot 4) word))
  (emit-mmio-w32 +se+ +se-kt-data+ val))

(defun emit-poll-shared-nz (off)
  (emit-imm32 0 +shared+)
  (let ((loop-pc *emit-pc*))
    (emit (a64-ldrw 1 0 off))
    (emit (a64-cmp-imm 1 0))
    (emit (a64-bcond 0 (ash (- loop-pc *emit-pc*) -2))))) ; B.EQ loop-pc

(defun emit-el3-stub ()
  (emit-at +tzram+ nil)
  ;; Configure GIC-400 Group 1 in Secure EL3 (while SCR_EL3.NS == 0!) before dropping to NS EL1h
  (emit-mmio-w32 +gicd+ #x000 #x00000003) ; GICD_CTLR: EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicd+ #x088 #xFFFFFFFF) ; IGROUPR2: INTID 64..95 (SE=90)
  (emit-mmio-w32 +gicd+ #x108 #x04000000) ; ISENABLER2: bit 26 (SE SPI 58 / INTID 90)
  (emit-mmio-w32 +gicd+ #x858 #x01010101) ; ITARGETSR22 (INTIDs 88..91 -> CPU0)
  (emit-mmio-w32 +gicc+ #x004 #x000000FF) ; GICC_PMR = 0xFF
  (emit-mmio-w32 +gicc+ #x000 #x00000003) ; GICC_CTLR: EnableGrp0 | EnableGrp1
  ;; Set HCR_EL2.RW = 1 (bit 31) and SCR_EL3.RW = 1 (bit 10) + NS = 1 (bit 0)
  (emit-imm32 0 #x80000000)
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 #x00000401)
  (emit (a64-msr-scr-el3 0))
  (emit +insn-isb+)
  ;; Drop to NS EL1h at +el1-code+ with DAIF masked
  (emit-imm32 0 #x000003C5)
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 +el1-code+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-eret+))

(defun emit-vbar-irq-handler ()
  ;; Install branch from VBAR_EL1 + 0x280 (Current EL with SPx, IRQ) -> +0x400
  (emit-at (+ +vbar-base+ #x280) t)
  (emit (a64-b (ash (- #x400 #x280) -2)))
  ;; Handler body at VBAR_EL1 + 0x400
  (emit-at (+ +vbar-base+ #x400) t)
  ;; x10 = GICC, w11 = GICC_IAR, w12 = INTID (bits 9:0)
  (emit-imm32 10 +gicc+)
  (emit (a64-ldrw 11 10 #x0C))
  (emit (a64-and-imm3ff 12 11))
  ;; x13 = +shared+, x14 = +irq-log+, w15 = old IRQ count
  (emit-imm32 13 +shared+)
  (emit-imm32 14 +irq-log+)
  (emit (a64-ldrw 15 13 #x04))
  (emit (a64-strw-idx 12 14 15))
  (emit (a64-add-imm 15 15 1))
  (emit (a64-strw 15 13 #x04))

  ;; Only process SE (INTID 90)
  (emit (a64-cmp-imm 12 +irq-se+))
  (let ((skip-se *emit-pc*))
    (emit 0)
    (emit-imm32 16 +se+)
    (emit-imm32 18 +gicd+)
    ;; First IRQ (new count == 1): OP_DONE from masked AES-128 ECB encrypt
    (emit (a64-cmp-imm 15 1))
    (let ((not-first *emit-pc*))
      (emit 0)
      (emit (a64-ldrw 17 16 +se-int-sts+))
      (emit (a64-strw 17 13 #x10))           ; shared+0x10 = first SE INT_STATUS
      (emit (a64-strw 17 16 +se-int-sts+))   ; W1C clears -> se-sync-irq clears SPI 58
      (emit (a64-ldrw 19 18 #x208))          ; sample GICD_ISPENDR2 before EOIR
      (emit (a64-strw 19 13 #x14))           ; shared+0x14 = GICD_ISPENDR2 after W1C #1
      (let ((after-first *emit-pc*))
        (dev-dma-write32 not-first (a64-bcond 1 (ash (- after-first not-first) -2)))))

    ;; Second IRQ (new count == 2): OP_DONE from AES-128 ECB decrypt
    (emit (a64-cmp-imm 15 2))
    (let ((not-second *emit-pc*))
      (emit 0)
      (emit (a64-ldrw 17 16 +se-int-sts+))
      (emit (a64-strw 17 13 #x18))           ; shared+0x18 = second SE INT_STATUS
      (emit (a64-strw 17 16 +se-int-sts+))   ; W1C clears -> se-sync-irq clears SPI 58
      (emit (a64-ldrw 19 18 #x208))          ; sample GICD_ISPENDR2 before EOIR
      (emit (a64-strw 19 13 #x1C))           ; shared+0x1C = GICD_ISPENDR2 after W1C #2
      (let ((after-second *emit-pc*))
        (dev-dma-write32 not-second (a64-bcond 1 (ash (- after-second not-second) -2)))))

    (let ((after-se *emit-pc*))
      (dev-dma-write32 skip-se (a64-bcond 1 (ash (- after-se skip-se) -2)))))

  ;; GICC_EOIR <- w11, ERET
  (emit (a64-strw 11 10 #x10))
  (emit +insn-eret+))

(defun emit-el1-program ()
  (emit-at +el1-code+ t)
  ;; Set SP_EL1 and VBAR_EL1
  (emit-imm32 0 +sp-base+)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +vbar-base+)
  (emit (a64-msr-vbar-el1 0))
  (emit +insn-isb+)
  (emit +insn-daifclr+)

  ;; Phase 1: SE AES-128 ECB encrypt with INT_ENABLE=0 (masked)
  (emit-mmio-w32 +se+ +se-int-en+ 0)
  (emit-se-key-w 0 0 #x03020100)
  (emit-se-key-w 0 1 #x07060504)
  (emit-se-key-w 0 2 #x0B0A0908)
  (emit-se-key-w 0 3 #x0F0E0D0C)
  (emit-mmio-w32 +se+ +se-cfg+      (ash 1 12)) ; ALG_AES 128-bit encrypt, dst=memory
  (emit-mmio-w32 +se+ +se-cryp-cfg+ (ash 1 8))  ; slot=0, enc=1, ECB
  (emit-mmio-w32 +se+ +se-last-blk+ 0)          ; 1 block
  (emit-mmio-w32 +se+ +se-in-ll+    +in-ll+)
  (emit-mmio-w32 +se+ +se-out-ll+   +out-ll+)
  (emit-mmio-w32 +se+ +se-op+       1)          ; START
  (emit-mmio-w32 +shared+ #x00 1)
  (emit-poll-shared-nz #x30)

  ;; Phase 2: Unmask SE_INT_ENABLE=OP_DONE (bit 4) -> immediate synchronous SPI 58 / INTID 90
  (emit-mmio-w32 +se+ +se-int-en+ #x10)
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)

  ;; Phase 3: AES-128 ECB decrypt with INT_ENABLE=OP_DONE still enabled -> second synchronous IRQ
  (emit-mmio-w32 +se+ +se-cfg+      (ash 1 8))  ; ALG_AES 128-bit decrypt, dst=memory
  (emit-mmio-w32 +se+ +se-cryp-cfg+ 0)          ; slot=0, enc=0, ECB
  (emit-mmio-w32 +se+ +se-last-blk+ 0)          ; 1 block
  (emit-mmio-w32 +se+ +se-in-ll+    +dec-in-ll+)
  (emit-mmio-w32 +se+ +se-out-ll+   +dec-out-ll+)
  (emit-mmio-w32 +se+ +se-op+       1)          ; START
  (emit +insn-nop+)
  (emit +insn-nop+)
  (emit +insn-nop+)

  ;; Exit
  (emit-mmio-w32 +shared+ #x00 +done-mark+)
  (emit #xD503207F)) ; WFI

(defun write-ll (addr buf-addr nbytes)
  (dev-dma-write32 (+ addr 0) 0)
  (dev-dma-write32 (+ addr 4) buf-addr)
  (dev-dma-write32 (+ addr 8) nbytes))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (dotimes (i 128) (dev-dma-write32 (+ +shared+ (* i 4)) 0))

  (let ((pt '(#x33221100 #x77665544 #xBBAA9988 #xFFEEDDCC)))
    (loop for w in pt for i from 0 do (dev-dma-write32 (+ +pt-buf+ (* i 4)) w))
    (dotimes (i 4)
      (dev-dma-write32 (+ +ct-buf+ (* i 4)) 0)
      (dev-dma-write32 (+ +dec-buf+ (* i 4)) 0))
    (write-ll +in-ll+ +pt-buf+ 16)
    (write-ll +out-ll+ +ct-buf+ 16)
    (write-ll +dec-in-ll+ +ct-buf+ 16)
    (write-ll +dec-out-ll+ +dec-buf+ 16)

    (emit-el3-stub)
    (emit-vbar-irq-handler)
    (emit-el1-program)

    ;; Power on Core 0 and release from reset at TZRAM (Secure EL3)
    (dolist (p '(0 15 14))
      (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
    (w32-mmio (+ +flow+ #x040) 1)
    (w32-mmio (+ +sb+ #x230) +tzram+)
    (w32-mmio (+ +sb+ #x234) 0)
    (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

    (let ((c0 (aref *ccplex* 0))
          (phase1-done nil))
      (dotimes (i 4000)
        (declare (ignore i))
        (let ((st (dev-dma-read32 (+ +shared+ #x00))))
          (when (and (not phase1-done) (= st 1))
            (setq phase1-done t)
            (let ((ct (loop for k below 4 collect (dev-dma-read32 (+ +ct-buf+ (* k 4))))))
              (check "SE AES-128 ECB encrypt wrote non-plaintext ciphertext"
                     (not (equal ct pt)) t))
            (check "SE masked INT_STATUS latched IN_DONE|OUT_DONE|OP_DONE"
                   (r32-mmio (+ +se+ +se-int-sts+)) #x1A)
            (check "SE masked does not assert dev-irq, LIC, or GIC SPI 58"
                   (list (dev-irq sys.nx.soc::*se*)
                         (ldb (byte 1 26) (r32-mmio (+ +gicd+ #x208)))
                         (ldb (byte 1 26) (r32-mmio (+ +lic+ #x110)))
                         (dev-dma-read32 (+ +shared+ #x04)))
                   '(0 0 0 0))
            (dev-dma-write32 (+ +shared+ #x30) 1))
          (when (and (= st +done-mark+) (/= (a64-wait c0) 0))
            (return)))
        (ccplex-step)))

    (let ((dec (loop for k below 4 collect (dev-dma-read32 (+ +dec-buf+ (* k 4))))))
      (check "SE AES-128 ECB decrypt recovered plaintext" dec pt)))

  (check "completion marker" (dev-dma-read32 (+ +shared+ #x00)) +done-mark+)
  (check "IRQ count (encrypt + decrypt)" (dev-dma-read32 (+ +shared+ #x04)) 2)
  (check "IRQ 0 was SE SPI 58 (INTID 90)" (dev-dma-read32 (+ +irq-log+ #x00)) +irq-se+)
  (check "IRQ 1 was SE SPI 58 (INTID 90)" (dev-dma-read32 (+ +irq-log+ #x04)) +irq-se+)
  (check "SE INT_STATUS observed on IRQ 0" (dev-dma-read32 (+ +shared+ #x10)) #x1A)
  (check "se-sync-irq cleared GICD_ISPENDR2 bit 26 before EOIR #1"
         (ldb (byte 1 26) (dev-dma-read32 (+ +shared+ #x14))) 0)
  (check "SE INT_STATUS observed on IRQ 1" (dev-dma-read32 (+ +shared+ #x18)) #x1A)
  (check "se-sync-irq cleared GICD_ISPENDR2 bit 26 before EOIR #2"
         (ldb (byte 1 26) (dev-dma-read32 (+ +shared+ #x1C))) 0)
  (check "SE IRQ line, LIC, and GIC SPI 58 cleared"
         (list (dev-irq sys.nx.soc::*se*)
               (ldb (byte 1 26) (r32-mmio (+ +gicd+ #x208)))
               (ldb (byte 1 26) (r32-mmio (+ +lic+ #x110))))
         '(0 0 0))
  (check "unmapped MMIO count" *soc-unmapped* 0)
  (format t "nx_ccplex_se_irq: all passed~%"))

(run-test)
