;;;; ccplex_sdmmc_boot.lisp - T210 CCPLEX A57 SDMMC4 (0x700B0600 eMMC) & SDMMC1 (0x700B0000)
;;;; block read DMA (DRAM/IRAM), command/response, and GIC SPI / LIC IRQ bringup test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-sdmmc-boot
  (:use :cl :core :lib :dev :dev.soc.tegra :dev.storage.sdcard :dev.storage.sdhci
        :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-sdmmc-boot)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+   #xFFFFFFFF)
(defconstant +car+   #x60006000)
(defconstant +flow+  #x60007000)
(defconstant +sb+    #x6000C000)
(defconstant +pmc+   #x7000E400)
(defconstant +sdmmc1+ #x700B0000)
(defconstant +sdmmc4+ #x700B0600)
(defconstant +tzram+ #x7C010000)
(defconstant +dram-dma+ #x80200000)
(defconstant +iram-dma+ #x40020000)
(defconstant +gicd-ispendr1+ #x50041204)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

(defun read-words (pa count)
  (loop for i below count collect (dev-dma-read32 (+ pa (* 4 i)))))

(defun write-words (pa words)
  (loop for w in words for i from 0 do (dev-dma-write32 (+ pa (* 4 i)) w)))

;; Minimal AArch64 instruction encoders (matched against ccplex_bpmp_sync / ccplex_mmu_fault).
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-strh (rt rn off)
  (logior #x79000000 (ash (ash off -1) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))

(defvar *emit-pc* 0)
(defvar *emit-n* 0)

(defun emit-begin ()
  (setq *emit-pc* +tzram+ *emit-n* 0))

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

(defun emit-w16 (off val)
  (emit-imm32 1 val)
  (emit (a64-strh 1 0 off)))

(defun emit-r32 (rd off)
  (emit (a64-ldrw rd 0 off)))

(defun power-on-parts (parts)
  (dolist (p parts) (w32 (+ +pmc+ #x30) (logior #x100 p))))

(defvar *ccplex-powered* nil)

(defun emit-run-a64 ()
  (emit #x14000000) ; b .
  (unless *ccplex-powered*
    (power-on-parts '(0 15 14))
    (w32 (+ +flow+ #x040) 1)     ; FLOW_CTLR_RAM_REPAIR
    (w32 (+ +sb+ #x230) +tzram+) ; SB_AA64_RESET_LOW
    (w32 (+ +sb+ #x234) 0)       ; SB_AA64_RESET_HIGH
    (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
    (setq *ccplex-powered* t))
  (dotimes (i (+ *emit-n* 2)) (ccplex-step)))

(defun reset-for-a64 ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0 *ccplex-powered* nil))

(defun attach-synthetic-emmc ()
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
    ;; Seed BOOT0 sector 0 (overlay block 0) with a synthetic BCT signature
    (dotimes (i 512) (wmem-write 8 (+ sys.nx.soc::+sd-overlay-base+ i) 0))
    (let ((bct '(#x53424354 #x00000210 #xDEADBEEF #xCAFEBABE)))
      (loop for w in bct for wi from 0 do
        (dotimes (bi 4)
          (wmem-write 8 (+ sys.nx.soc::+sd-overlay-base+ (* wi 4) bi) (ldb (byte 8 (* 8 bi)) w)))))
    ;; Mark overlay block 0 as written
    (wmem-write 8 (+ sys.nx.soc::+sd-overlay-base+ dev.storage.blk::+blk-overlay-map+) 1)
    card))

(defun switch-ext-csd (card byte-idx val)
  ;; Put card into TRAN state via CMD1 -> CMD2 -> CMD3 -> CMD7, then CMD6 SWITCH (access=3 write byte)
  (sd-command card 1 #x40FF8080)
  (sd-command card 2 0)
  (sd-command card 3 (ash 1 16))
  (sd-command card 7 (ash 1 16))
  (sd-command card 6 (logior (ash 3 24) (ash byte-idx 16) (ash val 8))))

(defun run-sdmmc4-boot-dma (dma-pa label)
  (reset-for-a64)
  (let ((card (attach-synthetic-emmc)))
    (write-words dma-pa '(0 0 0 0))
    (switch-ext-csd card 179 #x48) ; BOOT_ACK=1, BOOT0
    (emit-begin)
    (emit-imm32 0 +sdmmc4+)
    (emit-w32 #x28 #x00000100)              ; HOST_CONTROL: bus power, SDMA
    (emit-w32 #x2C #x00000005)              ; CLOCK_CONTROL: internal + SD clock
    (emit-w32 #x34 #x00000003)              ; INT_ENABLE: CMD_COMPLETE | XFER_COMPLETE
    (emit-w32 #x38 #x00000003)              ; SIGNAL_ENABLE: CMD_COMPLETE | XFER_COMPLETE
    (emit-w32 #x00 dma-pa)                  ; SDMA_SYS_ADDR
    (emit-w32 #x04 (logior (ash 1 16) 512)) ; BLOCK_COUNT=1, BLOCK_SIZE=512
    (emit-w16 #x0C #x0011)                  ; TRNMOD only: read + DMA enable
    (emit-w32 #x104 #x00000011)             ; VENDOR_BOOT_CNTRL: BOOT_EN + config bit 4
    (emit-r32 2 #x104)                      ; x2 = VENDOR_BOOT_CNTRL after BOOT_EN self-clear
    (emit-r32 3 #x30)                       ; x3 = INT_STATUS before W1C
    (emit-run-a64)
    (sys.nx.soc::soc-irqs)
    (let ((c0 (aref *ccplex* 0)))
      (check (concatenate 'string "CCPLEX A57 SDMMC4 BOOT_EN self-clears (" label ")")
             (aref (isa.a64:a64-x c0) 2) #x00000010)
      (check (concatenate 'string "CCPLEX A57 SDMMC4 DMA streams BOOT0 BCT to " label)
             (read-words dma-pa 4)
             '(#x53424354 #x00000210 #xDEADBEEF #xCAFEBABE))
      (check (concatenate 'string "CCPLEX A57 SDMMC4 XFER_COMPLETE asserts GIC SPI 31 (" label ")")
             (list (ldb (byte 1 1) (aref (isa.a64:a64-x c0) 3))
                   (ldb (byte 1 31) (r32 +gicd-ispendr1+)))
             '(1 1)))
    ;; W1C clear INT_STATUS from CCPLEX A57 and verify GIC SPI 31 deasserts
    (ccplex-reset)
    (setq *soc-cpu* 0 *soc-ns* 0)
    (emit-begin)
    (emit-imm32 0 +sdmmc4+)
    (emit-w32 #x30 #x00000003)              ; W1C CMD_COMPLETE | XFER_COMPLETE
    (emit-r32 2 #x30)                       ; x2 = INT_STATUS after W1C
    (emit-run-a64)
    (sys.nx.soc::soc-irqs)
    (let ((c0 (aref *ccplex* 0)))
      (check (concatenate 'string "CCPLEX A57 SDMMC4 W1C clears INT_STATUS and GIC SPI 31 (" label ")")
             (list (ldb (byte 1 1) (aref (isa.a64:a64-x c0) 2))
                   (ldb (byte 1 31) (r32 +gicd-ispendr1+)))
             '(0 0)))))

(defun test-ccplex-sdmmc1-cmd-irq ()
  (reset-for-a64)
  (emit-begin)
  (emit-imm32 0 +sdmmc1+)
  (emit-r32 2 #x40)                         ; x2 = CAPABILITIES
  (emit-r32 3 #xFC)                         ; x3 = HOST_VERSION
  (emit-w32 #x2C #x00000001)                ; INTERNAL_CLOCK_EN
  (emit-r32 4 #x2C)                         ; x4 = CLOCK_CONTROL (STABLE bit 1)
  (emit-w32 #x34 #x00018001)                ; INT_ENABLE: CMD_COMPLETE | ERR_INT | CMD_TIMEOUT
  (emit-w32 #x38 #x00018001)                ; SIGNAL_ENABLE
  (emit-w32 #x0C #x00000000)                ; CMD0 without power/SD clock -> CMD_TIMEOUT
  (emit-r32 5 #x30)                         ; x5 = INT_STATUS before W1C
  (emit-run-a64)
  (sys.nx.soc::soc-irqs)
  (let ((c0 (aref *ccplex* 0)))
    (check "CCPLEX A57 SDMMC1 CAPABILITIES, HOST_VERSION, and clock stable"
           (list (aref (isa.a64:a64-x c0) 2)
                 (aref (isa.a64:a64-x c0) 3)
                 (ldb (byte 1 1) (aref (isa.a64:a64-x c0) 4)))
           '(#x376CD08C #x03030000 1))
    (check "CCPLEX A57 SDMMC1 CMD_TIMEOUT asserts GIC SPI 14 and LIC bank 0 bit 14"
           (list (ldb (byte 1 16) (aref (isa.a64:a64-x c0) 5))
                 (ldb (byte 1 15) (aref (isa.a64:a64-x c0) 5))
                 (ldb (byte 1 14) (r32 +gicd-ispendr1+))
                 (ldb (byte 1 14) (aref sys.nx.soc::*lic-isr* 0)))
           '(1 1 1 1)))
  ;; W1C clear CMD_TIMEOUT from CCPLEX A57 and verify IRQ deasserts
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  (emit-begin)
  (emit-imm32 0 +sdmmc1+)
  (emit-w32 #x30 #x00010000)                ; W1C CMD_TIMEOUT
  (emit-r32 2 #x30)
  (emit-run-a64)
  (sys.nx.soc::soc-irqs)
  (let ((c0 (aref *ccplex* 0)))
    (check "CCPLEX A57 SDMMC1 W1C clears INT_STATUS, GIC SPI 14, and LIC bank 0 bit 14"
           (list (ldb (byte 1 16) (aref (isa.a64:a64-x c0) 2))
                 (ldb (byte 1 15) (aref (isa.a64:a64-x c0) 2))
                 (ldb (byte 1 14) (r32 +gicd-ispendr1+))
                 (ldb (byte 1 14) (aref sys.nx.soc::*lic-isr* 0)))
           '(0 0 0 0)))
  (check "no unmapped SoC accesses" *soc-unmapped* 0))

(run-sdmmc4-boot-dma +dram-dma+ "DRAM")
(run-sdmmc4-boot-dma +iram-dma+ "IRAM")
(test-ccplex-sdmmc1-cmd-irq)
(format t "nx_ccplex_sdmmc_boot: all passed~%")
