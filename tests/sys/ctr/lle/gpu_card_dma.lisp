;;;; gpu_card_dma.lisp - Unit tests for 3DS LLE PICA200 GIC SPIs (#x2C..#x2F), cmdlist DMA, and NTRCARD/CTRCARD ROM + NDMA modes 4/5.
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

(defun gic-enable-spi (id)
  (declare (type u32 id))
  (let* ((word (ash id -5))
         (bit  (logand id 31))
         (tw   (logand id #xFFFFFFFC))
         (tb   (* (logand id 3) 8)))
    (declare (type u32 word bit tw tb))
    (lle-write32 0 #x17E01000 1)
    (lle-write32 0 (+ #x17E01100 (* word 4)) (ash 1 bit))
    (lle-write32 0 (+ #x17E01800 tw) (logior (lle-read32 0 (+ #x17E01800 tw)) (ash 1 tb)))
    (lle-write32 0 #x17E00104 #xF0)
    (lle-write32 0 #x17E00100 1))
  nil)

(defun ndma-reg (ch off)
  (declare (type u32 ch off))
  (+ #x10002004 (* ch #x1C) off))

(defun test-n3ds-fcram-paddr ()
  (lle-reset)
  ;; LLE identity FCRAM maps New3DS extended FCRAM (#x28000000..#x2FFFFFFF) to identity paddr
  (check-eq 1 (ctr-paddr->vaddr #x18000000) #x1F000000)
  (check-eq 2 (ctr-paddr->vaddr #x20000000) #x20000000)
  (check-eq 3 (ctr-paddr->vaddr #x28000000) #x28000000)
  (check-eq 4 (ctr-paddr->vaddr #x2FFFFFFC) #x2FFFFFFC)
  nil)

(defun test-pica-spis-and-cmdlist ()
  (lle-reset)
  (gic-enable-spi #x2C)
  (gic-enable-spi #x2D)
  (gic-enable-spi #x2E)
  (gic-enable-spi #x2F)

  ;; PSC0 (#x2C): fill up to exact end of VRAM (#x18600000)
  (lle-write32 0 #x185FFF00 0)
  (lle-write32 0 #x185FFFFC 0)
  (lle-write32 0 #x10400010 (ash #x185FFF00 -3))
  (lle-write32 0 #x10400014 (ash #x18600000 -3))
  (lle-write32 0 #x10400018 #x11223344)
  (lle-write32 0 #x1040001C #x00000201) ; 32-bit fill + trigger
  (check-eq 10 (lle-read32 0 #x185FFF00) #x11223344)
  (check-eq 11 (lle-read32 0 #x185FFFFC) #x11223344)
  (check-eq 12 (logand (lle-read32 0 #x1040001C) 3) 2)
  (check-eq 13 (logand *gpu-irq-latch* #x01) #x01)
  (let ((iar (lle-read32 0 #x17E0010C)))
    (declare (type u32 iar))
    (check-eq 14 iar #x2C)
    (lle-write32 0 #x17E00110 iar))
  ;; Ack PSC0 by clearing bit 1
  (lle-write32 0 #x1040001C 0)
  (check-eq 15 (logand *gpu-irq-latch* #x01) 0)
  (check-eq 16 (lle-read32 0 #x17E0010C) 1023)

  ;; PSC1 (#x2D): fill FCRAM [#x20004000, #x20004020)
  (lle-write32 0 #x20004000 0)
  (lle-write32 0 #x2000401C 0)
  (lle-write32 0 #x10400020 (ash #x20004000 -3))
  (lle-write32 0 #x10400024 (ash #x20004020 -3))
  (lle-write32 0 #x10400028 #x55667788)
  (lle-write32 0 #x1040002C #x00000201)
  (check-eq 20 (lle-read32 0 #x20004000) #x55667788)
  (check-eq 21 (lle-read32 0 #x2000401C) #x55667788)
  (let ((iar (lle-read32 0 #x17E0010C)))
    (declare (type u32 iar))
    (check-eq 22 iar #x2D)
    (lle-write32 0 #x17E00110 iar))
  (lle-write32 0 #x1040002C 0)
  (check-eq 23 (logand *gpu-irq-latch* #x02) 0)
  (check-eq 24 (lle-read32 0 #x17E0010C) 1023)

  ;; PPF (#x2E): TextureCopy 32 bytes from #x20004100 to #x20004200
  (dotimes (i 8)
    (lle-write32 0 (+ #x20004100 (* i 4)) (+ #xCAFE0000 i))
    (lle-write32 0 (+ #x20004200 (* i 4)) 0))
  (lle-write32 0 #x10400C00 (ash #x20004100 -3))
  (lle-write32 0 #x10400C04 (ash #x20004200 -3))
  (lle-write32 0 #x10400C10 #x00000008) ; bit 3 = texture copy
  (lle-write32 0 #x10400C20 32)
  (lle-write32 0 #x10400C24 0)
  (lle-write32 0 #x10400C28 0)
  (lle-write32 0 #x10400C18 1)
  (check-eq 30 (lle-read32 0 #x20004200) #xCAFE0000)
  (check-eq 31 (lle-read32 0 #x2000421C) #xCAFE0007)
  (let ((iar (lle-read32 0 #x17E0010C)))
    (declare (type u32 iar))
    (check-eq 32 iar #x2E)
    (lle-write32 0 #x17E00110 iar))
  (lle-write32 0 #x10400C18 0)
  (check-eq 33 (logand *gpu-irq-latch* #x10) 0)
  (check-eq 34 (lle-read32 0 #x17E0010C) 1023)

  ;; P3D (#x2F): direct GPUREG_IRQ_REQ (#x10401040) + GPUREG_IRQ_ACK (#x10401044)
  (lle-write32 0 #x10401080 #x00000042) ; IRQ_CMP
  (lle-write32 0 #x10401040 #x00000042) ; IRQ_REQ
  (check-eq 40 (logand *gpu-irq-latch* #x20) #x20)
  (let ((iar (lle-read32 0 #x17E0010C)))
    (declare (type u32 iar))
    (check-eq 41 iar #x2F)
    (lle-write32 0 #x17E00110 iar))
  (lle-write32 0 #x10401044 1) ; IRQ_ACK
  (check-eq 42 (logand *gpu-irq-latch* #x20) 0)
  (check-eq 43 (lle-read32 0 #x17E0010C) 1023)

  ;; P3D (#x2F): command-list DMA via CMDBUF_TRIGGER0 (#x104018F0)
  (lle-write32 0 #x10401080 #x00000077) ; IRQ_CMP
  (lle-write32 0 #x20004300 #x00000077) ; param for reg #x010 (IRQ_REQ)
  (lle-write32 0 #x20004304 #x000F0010) ; header: id=#x010, mask=#xF, count=0
  (lle-write32 0 #x20004308 0)
  (lle-write32 0 #x2000430C #x000F0000)
  (lle-write32 0 #x104018E0 2)                   ; CMDBUF_SIZE0 = 2 * 8 = 16 bytes
  (lle-write32 0 #x104018E8 (ash #x20004300 -3)) ; CMDBUF_ADDR0
  (lle-write32 0 #x104018F0 1)                   ; CMDBUF_TRIGGER0
  (check-eq 44 (logand *gpu-irq-latch* #x20) #x20)
  (let ((iar (lle-read32 0 #x17E0010C)))
    (declare (type u32 iar))
    (check-eq 45 iar #x2F)
    (lle-write32 0 #x17E00110 iar))
  (lle-write32 0 #x10401044 1)
  (check-eq 46 (logand *gpu-irq-latch* #x20) 0)
  (check-eq 47 (lle-read32 0 #x17E0010C) 1023)
  nil)

(defun test-ntrcard-and-ndma4 ()
  (lle-reset)
  ;; Prepare 2048-byte test ROM in FCRAM #x20005000
  (dotimes (i 512)
    (lle-write32 0 (+ #x20005000 (* i 4)) (+ #xAA000000 i)))
  (check-eq 50 (card-load-rom #x20005000 2048 0) 2048)
  (card-set-chip-id #x12345678)

  ;; Enable AUXSPICNT + IRQ bit 14
  (lle-write16 1 #x10004000 #xC000)
  (lle-write32 1 #x10001004 #xFFFFFFFF)

  ;; Chip ID (#x90)
  (lle-write32 1 #x10004008 #x00000090)
  (lle-write32 1 #x1000400C 0)
  (lle-write32 1 #x10004004 #xA7000000) ; start + blk=7 (1 word)
  (check-eq 51 (if (logbitp 23 (lle-read32 1 #x10004004)) 1 0) 1)
  (check-eq 52 (lle-read32 1 #x10004010) #x12345678)
  (check-eq 53 (if (logbitp 23 (lle-read32 1 #x10004004)) 1 0) 0)
  (check-eq 54 (if (logbitp 23 *irq9-if*) 1 0) 1)

  ;; Header read (#x00, 512 bytes = blk=1) via CPU polling
  (lle-write32 1 #x10001004 #xFFFFFFFF)
  (lle-write32 1 #x10004008 0)
  (lle-write32 1 #x1000400C 0)
  (lle-write32 1 #x10004004 #xA1000000)
  (let ((first 0) (last 0))
    (declare (type u32 first last))
    (dotimes (i 128)
      (let ((w (lle-read32 1 #x10004010)))
        (declare (type u32 w))
        (when (= i 0) (setq first w))
        (when (= i 127) (setq last w))))
    (check-eq 55 first #xAA000000)
    (check-eq 56 last #xAA00007F))
  (check-eq 57 (if (logbitp 23 (lle-read32 1 #x10004004)) 1 0) 0)
  (check-eq 58 (if (logbitp 23 *irq9-if*) 1 0) 1)

  ;; Offset read (#xB7, offset #x00000400 = word 256) via NDMA mode 4
  (dotimes (i 128) (lle-write32 1 (+ #x08003000 (* i 4)) 0))
  (lle-write32 1 #x10001004 #xFFFFFFFF)
  (lle-write32 1 #x10002000 1) ; NDMA GCNT enable
  (lle-write32 1 (ndma-reg 0 #x00) #x10004010) ; SAD = NTRCARD FIFO
  (lle-write32 1 (ndma-reg 0 #x04) #x08003000) ; DAD
  (lle-write32 1 (ndma-reg 0 #x08) 128)        ; TCNT
  (lle-write32 1 (ndma-reg 0 #x0C) 128)        ; WCNT
  (lle-write32 1 (ndma-reg 0 #x18) #xC4004000) ; ENABLE | IRQ_EN | MODE=4 | SRC_FIXED
  (lle-write32 1 #x10004008 #x040000B7)        ; CMD[0]=#xB7, CMD[1..3]=00 00 04
  (lle-write32 1 #x1000400C #x00000000)        ; CMD[4]=00 -> BE offset #x00000400
  (lle-write32 1 #x10004004 #xA1000000)        ; start + 512B block
  (check-eq 60 (lle-read32 1 #x08003000) #xAA000100)
  (check-eq 61 (lle-read32 1 #x080031FC) #xAA00017F)
  (check-eq 62 (if (logbitp 31 (lle-read32 1 (ndma-reg 0 #x18))) 1 0) 0)
  (check-eq 63 (if (logbitp 23 (lle-read32 1 #x10004004)) 1 0) 0)
  (check-eq 64 (if (logbitp 0 *irq9-if*) 1 0) 1)
  (check-eq 65 (if (logbitp 23 *irq9-if*) 1 0) 1)
  nil)

(defun test-ctrcard-and-ndma5 ()
  (lle-reset)
  (gic-enable-spi #x4E)
  (dotimes (i 512)
    (lle-write32 0 (+ #x20005000 (* i 4)) (+ #xBB000000 i)))
  (check-eq 70 (card-load-rom #x20005000 2048 1) 2048)
  (card-set-chip-id #xDEADBEEF)

  ;; Chip ID (#x82) via CARDCMD[0..3] (#x10164020) and CARDFIFO (#x10164030) + GIC SPI #x4E
  (lle-write32 1 #x10001004 #xFFFFFFFF)
  (lle-write32 0 #x10164020 #x82000000)
  (lle-write32 0 #x10164024 0)
  (lle-write32 0 #x10164028 0)
  (lle-write32 0 #x1016402C 0)
  (check-eq 71 (lle-read32 0 #x10164020) #x82000000)
  (lle-write32 0 #x10164000 #xC0000000) ; START | IRQ_EN
  (check-eq 72 (if (logbitp 27 (lle-read32 0 #x10164000)) 1 0) 1)
  (check-eq 73 (if (logbitp 23 *irq9-if*) 1 0) 1)
  (let ((iar (lle-read32 0 #x17E0010C)))
    (declare (type u32 iar))
    (check-eq 74 iar #x4E)
    (lle-write32 0 #x17E00110 iar))
  (check-eq 75 (lle-read32 0 #x10164030) #xDEADBEEF)
  (check-eq 76 (if (logbitp 27 (lle-read32 0 #x10164000)) 1 0) 0)
  (check-eq 77 (lle-read32 0 #x17E0010C) 1023)

  ;; 512-byte sector read (#xBF, byte offset #x00000200 = word 128) via NDMA mode 5
  (dotimes (i 128) (lle-write32 1 (+ #x08004000 (* i 4)) 0))
  (lle-write32 1 #x10001004 #xFFFFFFFF)
  (lle-write32 1 #x10002000 1) ; NDMA GCNT enable
  (lle-write32 1 (ndma-reg 1 #x00) #x10164030) ; SAD = CTRCARD FIFO
  (lle-write32 1 (ndma-reg 1 #x04) #x08004000) ; DAD
  (lle-write32 1 (ndma-reg 1 #x08) 128)        ; TCNT
  (lle-write32 1 (ndma-reg 1 #x0C) 128)        ; WCNT
  (lle-write32 1 (ndma-reg 1 #x18) #xC5004000) ; ENABLE | IRQ_EN | MODE=5 | SRC_FIXED
  (lle-write32 0 #x10164020 #xBF000002)        ; CMD[0]=#xBF, CMD[1..3]=00 00 02
  (lle-write32 0 #x10164024 #x00000000)        ; CMD[4]=00 -> BE offset #x00000200
  (lle-write32 0 #x10164000 #xC0000000)        ; START | IRQ_EN
  (check-eq 80 (lle-read32 1 #x08004000) #xBB000080)
  (check-eq 81 (lle-read32 1 #x080041FC) #xBB0000FF)
  (check-eq 82 (if (logbitp 31 (lle-read32 1 (ndma-reg 1 #x18))) 1 0) 0)
  (check-eq 83 (if (logbitp 27 (lle-read32 0 #x10164000)) 1 0) 0)
  (check-eq 84 (if (logbitp 1 *irq9-if*) 1 0) 1)
  (check-eq 85 (if (logbitp 23 *irq9-if*) 1 0) 1)

  ;; Eject card -> FIFOs return #xFFFFFFFF
  (card-eject)
  (check-eq 86 (lle-read32 0 #x10164030) #xFFFFFFFF)
  (check-eq 87 (lle-read32 1 #x10004010) #xFFFFFFFF)
  nil)

(defun run-gpu-card-dma-tests ()
  (setq *fail* 0)
  (test-n3ds-fcram-paddr)
  (test-pica-spis-and-cmdlist)
  (test-ntrcard-and-ndma4)
  (test-ctrcard-and-ndma5)
  (say 0 "ctr_lle_gpu_card_dma: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (run-gpu-card-dma-tests) 0)
  (error "ctr_lle_gpu_card_dma failed"))
