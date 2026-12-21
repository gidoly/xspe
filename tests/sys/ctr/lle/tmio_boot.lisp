;;;; tmio_boot.lisp - Unit tests for 3DS LLE TMIO eMMC NAND, NDMA FIFO/FILL modes, and cold-boot reset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail*))
(defparameter *fail* 0)

(defun check-eq (code got exp)
  (declare (type u32 code got exp))
  (unless (= got exp)
    (say 0 "FAIL #" (udec code) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *fail* (+ *fail* 1)))
  nil)

(defun tmio-send-cmd (cmd arg)
  (declare (type u16 cmd) (type u32 arg))
  (lle-write32 1 #x10006004 arg)
  (lle-write16 1 #x10006000 cmd)
  nil)

(defun test-tmio-nand-ndma ()
  ;; Build synthetic 2-sector eMMC NAND image at staging address #x20004000:
  ;;   sector 0 (0x000): "NCSD" (#x4453434E LE)
  ;;   sector 1 (0x200): "FIRM" (#x4D524946 LE)
  (let ((img #x20004000))
    (declare (type u32 img))
    (dotimes (i 256) (mem-write 32 (+ img (* i 4)) 0 :le))
    (mem-write 32 img #x4453434E :le)
    (mem-write 32 (+ img #x200) #x4D524946 :le)
    (tmio-load-nand img #x400))

  ;; Select port 1 (eMMC NAND), unmask IRQ9 #16 and TMIO SDIR_MASK0/1
  (lle-write32 1 #x10001000 #x00010001) ; IE: TMIO (bit 16) + NDMA ch0 (bit 0)
  (lle-write16 1 #x10006002 1)          ; SDPORTSEL = 1 (eMMC NAND)
  (lle-write16 1 #x10006020 0)          ; SDIR_MASK0 = unmask all
  (lle-write16 1 #x10006022 0)          ; SDIR_MASK1 = unmask all

  ;; Card init sequence: CMD0, CMD1 (OCR), CMD2, CMD3, CMD7, CMD16 (512B)
  (tmio-send-cmd 0 0)
  (check-eq 1 (logand (lle-read16 1 #x1000601C) 1) 1) ; CMD_RESP_END
  (check-eq 2 (logand *irq9-if* (ash 1 16)) (ash 1 16))

  (tmio-send-cmd 1 #x40FF8000)
  (check-eq 3 (lle-read32 1 #x1000600C) #xC0FF8080) ; OCR

  (tmio-send-cmd 2 0)
  (tmio-send-cmd 3 #x00010000)
  (tmio-send-cmd 7 #x00010000)
  (tmio-send-cmd 16 512)

  ;; Enable 32-bit FIFO mode for 2 x 512B blocks and issue CMD18 at LBA 0
  (lle-write32 1 #x10006100 #x0002) ; DATA32_CTL: bit 1 = 32-bit mode
  (lle-write32 1 #x10006104 512)    ; DATA32_BLK_LEN
  (lle-write32 1 #x10006108 2)      ; DATA32_BLK_CNT
  (tmio-send-cmd 18 0)
  (check-eq 4 (logand (lle-read16 1 #x1000601E) #x0100) #x0100) ; RXRDY

  ;; Clear IRQ9 pending flags before NDMA transfer
  (lle-write32 1 #x10001004 #x00010001)

  ;; NDMA ch0: src=fixed (DATA32_FIFO #x1000610C), dst=inc (ARM9 WRAM #x08002000),
  ;;           256 words (1024 B), START (bit 31) | IRQ_EN (bit 30) | src=2 (bits 14:13)
  (lle-write32 1 #x10002004 #x1000610C) ; SAD
  (lle-write32 1 #x10002008 #x08002000) ; DAD
  (lle-write32 1 #x10002010 256)        ; WCNT
  (lle-write32 1 #x1000201C #xC0004000) ; START | IRQ_EN | src=fixed | dst=inc

  ;; Verify NAND sectors landed in ARM9 WRAM
  (check-eq 5 (lle-read32 1 #x08002000) #x4453434E) ; NCSD
  (check-eq 6 (lle-read32 1 #x08002200) #x4D524946) ; FIRM

  ;; Verify TMIO DATA_END (bit 2) and both IRQ9 #16 (TMIO) and #0 (NDMA ch0)
  (check-eq 7 (logand (lle-read16 1 #x1000601C) #x0004) #x0004)
  (check-eq 8 (logand *irq9-if* (ash 1 16)) (ash 1 16))
  (check-eq 9 (logand *irq9-if* 1) 1)
  nil)

(defun test-ndma-fill ()
  ;; NDMA ch1 FILL mode: src=3 (bits 14:13), dst=0 (inc), 4 words from FILL (#x10002034)
  (lle-write32 1 #x10002024 #x08003000) ; ch1 DAD (+0x24)
  (lle-write32 1 #x1000202C 4)          ; ch1 WCNT (+0x2C)
  (lle-write32 1 #x10002034 #xDEADBEEF) ; ch1 FILL (+0x34)
  (lle-write32 1 #x10002038 #x80006000) ; ch1 CNT: START | src=fill | dst=inc
  (check-eq 10 (lle-read32 1 #x08003000) #xDEADBEEF)
  (check-eq 11 (lle-read32 1 #x0800300C) #xDEADBEEF)
  nil)

(defun test-coldboot-reset ()
  (lle-coldboot-reset)
  (check-eq 20 (arm-pc *arm9*) #xFFFF0000)
  (check-eq 21 (arm-cpsr *arm9*) #xD3)
  (check-eq 22 (arm-pc *arm11-0*) #xFFFF0000)
  (check-eq 23 (arm-cpsr *arm11-0*) #xD3)
  (check-eq 24 (arm-pc *arm11-1*) #xFFFF0000)
  (check-eq 25 (arm-cpsr *arm11-1*) #xD3)
  ;; Verify TMIO1 (#x10007000) raises ARM9 IRQ 18 (not 16)
  (lle-write32 1 #x10001004 #xFFFFFFFF)
  (lle-write32 1 #x10001000 (ash 1 18))
  (lle-write16 1 #x10007020 0)
  (lle-write16 1 #x10007022 0)
  (lle-write32 1 #x10007004 0)
  (lle-write16 1 #x10007000 0)
  (check-eq 26 (logand *irq9-if* (ash 1 18)) (ash 1 18))
  (check-eq 27 (logand *irq9-if* (ash 1 16)) 0)
  (lle-write32 1 #x10001004 (ash 1 18))
  nil)

(defun run-tmio-boot-tests ()
  (lle-reset)
  (setq *fail* 0)
  (test-tmio-nand-ndma)
  (test-ndma-fill)
  (test-coldboot-reset)
  (say 0 "ctr_lle_tmio_boot: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (run-tmio-boot-tests) 0)
  (error "ctr_lle_tmio_boot failed"))
