;;;; ccplex_sdmmc_emmc_dma_gpt_boot.lisp - T210 CCPLEX A57 EL1 multi-block SDMMC4 eMMC
;;;; DMA read of a synthetic GPT header ("EFI PART"), partition entry, and PK21 payload sector
;;;; into DRAM via CMD18 + SDMA + Auto CMD12, with GIC SPI 31 assertion and W1C clear.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-sdmmc-emmc-dma-gpt-boot
  (:use :cl :core :lib :dev :dev.soc.tegra :dev.storage.sdcard :dev.storage.sdhci
        :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-sdmmc-emmc-dma-gpt-boot)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+           #xFFFFFFFF)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C000)
(defconstant +pmc+           #x7000E400)
(defconstant +sdmmc4+        #x700B0600)
(defconstant +tzram+         #x7C010000)
(defconstant +el1-entry+     #x7C010200)
(defconstant +dram-dma+      #x80200000)
(defconstant +gicd-ispendr1+ #x50041204)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

(defun read-words (pa count)
  (loop for i below count collect (dev-dma-read32 (+ pa (* 4 i)))))

(defun write-words (pa words)
  (loop for w in words for i from 0 do (dev-dma-write32 (+ pa (* 4 i)) w)))

;; Minimal AArch64 instruction encoders (matched against ccplex_sdmmc_boot / ccplex_pkg1_pkg2_boot).
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))

(defvar *emit-pc* 0)
(defvar *emit-n* 0)

(defun emit-begin (base)
  (setq *emit-pc* base *emit-n* 0))

(defun emit (insn)
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4) *emit-n* (+ *emit-n* 1)))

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

(defun emit-el3-drop-to-el1 (entry)
  ;; Keep SCR_EL3.NS=0, RW=1 (0x400) so EL1 executes from TZRAM cleanly.
  (emit-begin +tzram+)
  (emit #xD2808000)                  ; movz x0, #0x400
  (emit #xD51E1100)                  ; msr scr_el3, x0
  (emit #xD28078A0)                  ; movz x0, #0x3C5 (EL1h, DAIF masked)
  (emit #xD51E4000)                  ; msr spsr_el3, x0
  (emit-imm32 0 entry)
  (emit #xD51E4020)                  ; msr elr_el3, x0
  (emit #xD69F03E0)                  ; eret
  *emit-n*)

(defun power-on-parts (parts)
  (dolist (p parts) (w32 (+ +pmc+ #x30) (logior #x100 p))))

(defvar *ccplex-powered* nil)

(defun run-a64 (steps)
  (unless *ccplex-powered*
    (power-on-parts '(0 15 14))
    (w32 (+ +flow+ #x040) 1)         ; FLOW_CTLR_RAM_REPAIR
    (w32 (+ +sb+ #x230) +tzram+)     ; SB_AA64_RESET_LOW
    (w32 (+ +sb+ #x234) 0)           ; SB_AA64_RESET_HIGH
    (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
    (setq *ccplex-powered* t))
  (dotimes (i steps) (ccplex-step)))

(defun reset-for-a64 ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0 *ccplex-powered* nil))

(defun seed-overlay-sector (blk words)
  (let ((base (+ sys.nx.soc::+sd-overlay-base+ (* blk 512))))
    (dotimes (i 512) (wmem-write 8 (+ base i) 0))
    (loop for w in words for wi from 0 do
      (dotimes (bi 4)
        (wmem-write 8 (+ base (* wi 4) bi) (ldb (byte 8 (* 8 bi)) w))))))

(defun attach-gpt-emmc (gpt-hdr gpt-ent payload)
  (let* ((card (sdhci-card sys.nx.soc::*sdmmc4*))
         (med (dev.storage.sdcard::sd-med card)))
    (setf (dev.storage.blk::blk-file med) 0
          (dev.storage.blk::blk-bs med) 512
          (dev.storage.blk::blk-bytes med) (* 3 8192 512)
          (dev.storage.blk::blk-sparse med) 0
          (dev.storage.blk::blk-ovf med) -1
          (dev.storage.blk::blk-overlay med) sys.nx.soc::+sd-overlay-base+
          (sd-mmc card) 1
          (sd-window card) 0
          (sd-blocks card) 8192)
    (dev.storage.sdcard::sd-mmc-power-up card)
    (seed-overlay-sector 0 gpt-hdr)
    (seed-overlay-sector 1 gpt-ent)
    (seed-overlay-sector 2 payload)
    ;; Mark overlay blocks 0, 1, 2 as written (bits 0..2 = 0x07)
    (wmem-write 8 (+ sys.nx.soc::+sd-overlay-base+ dev.storage.blk::+blk-overlay-map+) #x07)
    ;; Assert host bus power & clock before card init so EL1's HOST_CONTROL write does not trigger 0->1 sd-power-up reset
    (w32 (+ +sdmmc4+ #x28) #x00000100)
    (w32 (+ +sdmmc4+ #x2C) #x00000005)
    ;; Put card in TRAN state and select BOOT0 partition for CMD18 (EXT_CSD[179] = 0x49)
    (sd-command card 1 #x40FF8080)
    (sd-command card 2 0)
    (sd-command card 3 (ash 1 16))
    (sd-command card 7 (ash 1 16))
    (sd-command card 6 (logior (ash 3 24) (ash 179 16) (ash #x49 8)))
    card))

(defun test-sdmmc4-emmc-dma-gpt-boot ()
  (reset-for-a64)
  (let ((gpt-hdr '(#x20494645 #x54524150 #x00010000 #x0000005C))  ; "EFI PART", rev 1.0, size 92
        (gpt-ent '(#x4E584750 #x00000002 #x00000002 #x00000000))  ; "NXPG", first LBA 2, last LBA 2
        (payload '(#x504B3231 #x80200000 #x00000001 #xCAFEBABE))) ; "PK21", entry, ver 1, cookie
    (attach-gpt-emmc gpt-hdr gpt-ent payload)
    ;; Clear DRAM DMA destination (3 sectors x 512 bytes)
    (write-words +dram-dma+ '(0 0 0 0))
    (write-words (+ +dram-dma+ 512) '(0 0 0 0))
    (write-words (+ +dram-dma+ 1024) '(0 0 0 0))
    ;; Stage EL3 -> EL1h drop and EL1 SDMMC4 CMD18 multi-block SDMA read
    (let ((el3-n (emit-el3-drop-to-el1 +el1-entry+)))
      (emit-begin +el1-entry+)
      (emit-imm32 0 +sdmmc4+)
      (emit-w32 #x28 #x00000100)                 ; HOST_CONTROL: bus power, SDMA
      (emit-w32 #x2C #x00000005)                 ; CLOCK_CONTROL: internal + SD clock
      (emit-w32 #x34 #x00000003)                 ; INT_ENABLE: CMD_COMPLETE | XFER_COMPLETE
      (emit-w32 #x38 #x00000003)                 ; SIGNAL_ENABLE: CMD_COMPLETE | XFER_COMPLETE
      (emit-w32 #x00 +dram-dma+)                 ; SDMA_SYS_ADDR
      (emit-w32 #x04 (logior (ash 3 16) 512))    ; BLOCK_COUNT=3, BLOCK_SIZE=512
      (emit-w32 #x08 0)                          ; ARGUMENT: start block 0
      (emit-w32 #x0C #x123A0037)                 ; CMD18 + DATA + R1, TRNMOD=DMA|BCNT|ACMD12|RD|MULTI
      (emit-r32 2 #x30)                          ; x2 = INT_STATUS before W1C
      (emit-r32 3 #x04)                          ; x3 = BLOCK_COUNT/SIZE after DMA
      (emit #x14000000)                          ; b .
      (run-a64 (+ el3-n *emit-n* 2)))
    (sys.nx.soc::soc-irqs)
    (let ((c0 (aref *ccplex* 0)))
      (check "CCPLEX EL1 SDMMC4 CMD18 DMA reads GPT header (EFI PART) to DRAM"
             (read-words +dram-dma+ 4)
             gpt-hdr)
      (check "CCPLEX EL1 SDMMC4 DMA reads GPT partition entry and PK21 payload to DRAM"
             (list (read-words (+ +dram-dma+ 512) 4)
                   (read-words (+ +dram-dma+ 1024) 4))
             (list gpt-ent payload))
      (check "CCPLEX EL1 SDMMC4 XFER_COMPLETE asserts GIC SPI 31 and decrements BLKCNT to 0"
             (list (ldb (byte 1 0) (aref (isa.a64:a64-x c0) 2))
                   (ldb (byte 1 1) (aref (isa.a64:a64-x c0) 2))
                   (ldb (byte 16 16) (aref (isa.a64:a64-x c0) 3))
                   (ldb (byte 1 31) (r32 +gicd-ispendr1+)))
             '(1 1 0 1)))
    ;; W1C clear INT_STATUS from EL1 and verify GIC SPI 31 deasserts
    (ccplex-reset)
    (setq *soc-cpu* 0 *soc-ns* 0)
    (let ((el3-n (emit-el3-drop-to-el1 +el1-entry+)))
      (emit-begin +el1-entry+)
      (emit-imm32 0 +sdmmc4+)
      (emit-w32 #x30 #x00000003)                 ; W1C CMD_COMPLETE | XFER_COMPLETE
      (emit-r32 2 #x30)                          ; x2 = INT_STATUS after W1C
      (emit #x14000000)                          ; b .
      (run-a64 (+ el3-n *emit-n* 2)))
    (sys.nx.soc::soc-irqs)
    (let ((c0 (aref *ccplex* 0)))
      (check "CCPLEX EL1 SDMMC4 W1C clears INT_STATUS and GIC SPI 31"
             (list (ldb (byte 1 1) (aref (isa.a64:a64-x c0) 2))
                   (ldb (byte 1 31) (r32 +gicd-ispendr1+)))
             '(0 0)))
    (check "no unmapped SoC accesses" *soc-unmapped* 0)))

(test-sdmmc4-emmc-dma-gpt-boot)
(format t "nx_ccplex_sdmmc_emmc_dma_gpt_boot: all passed~%")
