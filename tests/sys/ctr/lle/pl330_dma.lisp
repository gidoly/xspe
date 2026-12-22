;;;; pl330_dma.lisp - Unit tests for 3DS LLE PL330 CDMA0/CDMA1/XDMA bus-width FIFO transfers,
;;;;                  2D stride/zero opcodes (DMAADDH/DMAADNH/DMASTZ/DMALDP/DMASTP/DMALPEND),
;;;;                  per-channel debug registers (CPCn/SARn/DARn/CCRn), and INTEN level-IRQ sync.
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

(defun pl330-emit (arm9-p addr val)
  (declare (type u8 arm9-p val) (type u32 addr))
  (lle-write8 arm9-p addr val)
  (wrap 32 (+ addr 1)))

(defun pl330-emit-mov (arm9-p addr rd imm)
  (declare (type u8 arm9-p rd) (type u32 addr imm))
  (let ((p addr))
    (declare (type u32 p))
    (setq p (pl330-emit arm9-p p #xBC))
    (setq p (pl330-emit arm9-p p rd))
    (setq p (pl330-emit arm9-p p (logand imm #xFF)))
    (setq p (pl330-emit arm9-p p (logand (ash imm -8) #xFF)))
    (setq p (pl330-emit arm9-p p (logand (ash imm -16) #xFF)))
    (setq p (pl330-emit arm9-p p (logand (ash imm -24) #xFF)))
    p))

(defun gic-enable-spi (id)
  (declare (type u32 id))
  (let* ((word (ash id -5))
         (bit  (logand id 31))
         (tw   (logand id #xFFFFFFFC))
         (tb   (* (logand id 3) 8)))
    (declare (type u32 word bit tw tb))
    (lle-write32 0 #x17E01000 1)
    (lle-write32 0 (+ #x17E01100 (* word 4)) (ash 1 bit))
    (lle-write32 0 (+ #x17E01800 tw) (ash 1 tb))
    (lle-write32 0 #x17E00104 #xF0)
    (lle-write32 0 #x17E00100 1))
  nil)

(defun test-pl330-xdma-aes-fifo ()
  ;; ARM9 XDMA transferring 32-bit beats to AES_WRFIFO (#x10009008) and from AES_RDFIFO (#x1000900C)
  (lle-reset)
  ;; Load AES key into slot #x2D
  (lle-write8 1 #x10009011 #x2D)
  (lle-write32 1 #x10009100 #x6F0428BB)
  (lle-write32 1 #x10009100 #x6F0D25CC)
  (lle-write32 1 #x10009100 #x588B7C84)
  (lle-write32 1 #x10009100 #xDA80F7F3)
  (lle-write8 1 #x10009010 #x2D)
  ;; Compute reference ECB ciphertext via direct 32-bit CPU MMIO
  (lle-write32 1 #x10009000 #x38000C00) ; ECB encrypt + flush FIFOs
  (lle-write32 1 #x10009008 #x00112233)
  (lle-write32 1 #x10009008 #x44556677)
  (lle-write32 1 #x10009008 #x8899AABB)
  (lle-write32 1 #x10009008 #xCCDDEEFF)
  (let ((e0 (lle-read32 1 #x1000900C))
        (e1 (lle-read32 1 #x1000900C))
        (e2 (lle-read32 1 #x1000900C))
        (e3 (lle-read32 1 #x1000900C))
        (end-pc 0))
    (declare (type u32 e0 e1 e2 e3 end-pc))
    ;; Place plaintext in ARM9 WRAM #x08001000 and zero output #x08001100
    (lle-write32 1 #x08001000 #x00112233)
    (lle-write32 1 #x08001004 #x44556677)
    (lle-write32 1 #x08001008 #x8899AABB)
    (lle-write32 1 #x0800100C #xCCDDEEFF)
    (dotimes (i 4)
      (lle-write32 1 (+ #x08001100 (* i 4)) 0))
    (lle-write32 1 #x10009000 #x38000C00) ; reset FIFOs
    ;; Assemble XDMA program at #x08001200 using peripheral opcodes + barriers
    (let ((p #x08001200))
      (declare (type u32 p))
      ;; DMAFLUSHP 0
      (setq p (pl330-emit 1 p #x35)) (setq p (pl330-emit 1 p #x00))
      ;; Phase A: WRAM -> AES_WRFIFO (src_inc=1, dst_inc=0, bsz=4, blen=4)
      (setq p (pl330-emit-mov 1 p 0 #x08001000))
      (setq p (pl330-emit-mov 1 p 1 #x000D0035))
      (setq p (pl330-emit-mov 1 p 2 #x10009008))
      (setq p (pl330-emit 1 p #x30)) (setq p (pl330-emit 1 p #x00)) ; DMAWFP 0
      (setq p (pl330-emit 1 p #x04))                               ; DMALD
      (setq p (pl330-emit 1 p #x29)) (setq p (pl330-emit 1 p #x00)) ; DMASTPS 0
      (setq p (pl330-emit 1 p #x13))                               ; DMAWMB
      ;; Phase B: AES_RDFIFO -> WRAM (src_inc=0, dst_inc=1, bsz=4, blen=4)
      (setq p (pl330-emit-mov 1 p 0 #x1000900C))
      (setq p (pl330-emit-mov 1 p 1 #x000D4034))
      (setq p (pl330-emit-mov 1 p 2 #x08001100))
      (setq p (pl330-emit 1 p #x25)) (setq p (pl330-emit 1 p #x08)) ; DMALDPS 1
      (setq p (pl330-emit 1 p #x12))                               ; DMARMB
      (setq p (pl330-emit 1 p #x08))                               ; DMAST
      (setq p (pl330-emit 1 p #x18))                               ; DMANOP
      (setq end-pc p)
      (setq p (pl330-emit 1 p #x00)))                              ; DMAEND
    ;; Launch XDMA channel 2
    (lle-write32 1 #x1000CD08 #x02A00000)
    (lle-write32 1 #x1000CD0C #x08001200)
    (lle-write32 1 #x1000CD04 0)
    ;; Ciphertext from XDMA must match CPU reference word-for-word
    (check-eq 1 (lle-read32 1 #x08001100) e0)
    (check-eq 2 (lle-read32 1 #x08001104) e1)
    (check-eq 3 (lle-read32 1 #x08001108) e2)
    (check-eq 4 (lle-read32 1 #x0800110C) e3)
    ;; Per-channel debug registers (SAR2/DAR2/CCR2/CPC2)
    (check-eq 5 (lle-read32 1 #x1000C440) #x1000900C)
    (check-eq 6 (lle-read32 1 #x1000C444) #x08001110)
    (check-eq 7 (lle-read32 1 #x1000C448) #x000D4034)
    (check-eq 8 (lle-read32 1 #x1000C114) end-pc)
    ;; Channel-thread DMAKILL (bit 0 = 1, ch = 2) clears CPC2 without clearing DPC
    (lle-write32 1 #x1000CD08 #x00010201)
    (lle-write32 1 #x1000CD04 0)
    (check-eq 9  (lle-read32 1 #x1000C114) 0)
    (check-eq 10 (lle-read32 1 #x1000C004) end-pc))
  nil)

(defun test-pl330-2d-stride-and-zero ()
  ;; ARM11 CDMA0 (#x10200000): DMAADDH, DMAADNH, DMASTZ, DMALPEND burst (#x3B)
  (lle-reset)
  (lle-write32 0 #x1FF81000 #x11223344)
  (lle-write32 0 #x1FF81010 #x55667788)
  (dotimes (i 8)
    (lle-write32 0 (+ #x1FF81100 (* i 4)) #xDEADBEEF))
  (let ((p #x1FF81200))
    (declare (type u32 p))
    (setq p (pl330-emit-mov 0 p 0 #x1FF81000))
    (setq p (pl330-emit-mov 0 p 1 #x00014005)) ; src_inc=1, dst_inc=1, 4B x 1
    (setq p (pl330-emit-mov 0 p 2 #x1FF81100))
    (setq p (pl330-emit 0 p #x20)) (setq p (pl330-emit 0 p #x01)) ; DMALP lc0, 1 (2 iters)
    ;; Loop body (8 bytes): DMALD (1), DMAST (1), DMAADDH SAR,12 (3), DMAADDH DAR,4 (3)
    (setq p (pl330-emit 0 p #x04))
    (setq p (pl330-emit 0 p #x08))
    (setq p (pl330-emit 0 p #x54)) (setq p (pl330-emit 0 p #x0C)) (setq p (pl330-emit 0 p #x00))
    (setq p (pl330-emit 0 p #x56)) (setq p (pl330-emit 0 p #x04)) (setq p (pl330-emit 0 p #x00))
    (setq p (pl330-emit 0 p #x3B)) (setq p (pl330-emit 0 p #x08)) ; DMALPEND lc0 (burst), back=8
    ;; Step DAR back by 12 (#xFFF4 -> #x1FF81104) and zero-fill 4 bytes with DMASTZ
    (setq p (pl330-emit 0 p #x5E)) (setq p (pl330-emit 0 p #xF4)) (setq p (pl330-emit 0 p #xFF))
    (setq p (pl330-emit 0 p #x0C)) ; DMASTZ
    (setq p (pl330-emit 0 p #x00))) ; DMAEND
  ;; Launch CDMA0 channel 1
  (lle-write32 0 #x10200D08 #x01A00000)
  (lle-write32 0 #x10200D0C #x1FF81200)
  (lle-write32 0 #x10200D04 0)
  (check-eq 20 (lle-read32 0 #x1FF81100) #x11223344)
  (check-eq 21 (lle-read32 0 #x1FF81104) #x00000000)
  (check-eq 22 (lle-read32 0 #x1FF81108) #x55667788)
  (check-eq 23 (lle-read32 0 #x1FF8110C) #xDEADBEEF)
  ;; Verify final channel 1 SAR/DAR
  (check-eq 24 (lle-read32 0 #x10200420) #x1FF81020)
  (check-eq 25 (lle-read32 0 #x10200424) #x1FF81108)
  nil)

(defun test-cdma-inten-level-irq ()
  ;; ARM11 CDMA1 (#x10206000) event 3 -> GIC SPI #x4B (#x48 + 3)
  (lle-reset)
  (gic-enable-spi #x4B)
  (lle-write8 0 #x1FF81300 #x00) ; DMAEND only
  ;; DMAGO non-secure (#xA2) on ch 3 sets INT_EVENT_RIS bit 3 while INTEN=0
  (lle-write32 0 #x10206D08 #x03A20000)
  (lle-write32 0 #x10206D0C #x1FF81300)
  (lle-write32 0 #x10206D04 0)
  (check-eq 30 (lle-read32 0 #x10206024) #x08)
  (check-eq 31 (lle-read32 0 #x10206028) #x00)
  (check-eq 32 (arm-irq-line *arm11-0*) 0)
  ;; Enabling INTEN bit 3 must immediately assert GIC SPI #x4B
  (lle-write32 0 #x10206020 #x08)
  (check-eq 33 (lle-read32 0 #x10206028) #x08)
  (check-eq 34 (arm-irq-line *arm11-0*) 1)
  ;; Masking INTEN back to 0 must de-assert level-sensitive GIC SPI #x4B
  (lle-write32 0 #x10206020 #x00)
  (check-eq 35 (arm-irq-line *arm11-0*) 0)
  ;; Re-enable INTEN, then clear via INTCLR
  (lle-write32 0 #x10206020 #x08)
  (check-eq 36 (arm-irq-line *arm11-0*) 1)
  (lle-write32 0 #x1020602C #x08)
  (check-eq 37 (lle-read32 0 #x10206024) #x00)
  (check-eq 38 (arm-irq-line *arm11-0*) 0)
  ;; DMAGO (#xA2) with INTEN already enabled must assert GIC SPI #x4B immediately
  (lle-write32 0 #x10206D08 #x03A20000)
  (lle-write32 0 #x10206D0C #x1FF81300)
  (lle-write32 0 #x10206D04 0)
  (check-eq 39 (arm-irq-line *arm11-0*) 1)
  nil)

(defun test-pl330-halfword-and-bsz-clamp ()
  ;; 16-bit halfword beats (bsz=2, blen=2) and reserved bsz=7 clamped to 16B
  (lle-reset)
  (lle-write32 0 #x1FF81400 #xCAFEBABE)
  (lle-write32 0 #x1FF81410 0)
  (let ((p #x1FF81500))
    (declare (type u32 p))
    ;; CCR: src_inc=1, src_bsz=1(2B), src_blen=1(2 beats), dst_inc=1, dst_bsz=1(2B), dst_blen=1(2 beats)
    ;; = #x0004C013
    (setq p (pl330-emit-mov 0 p 0 #x1FF81400))
    (setq p (pl330-emit-mov 0 p 1 #x0004C013))
    (setq p (pl330-emit-mov 0 p 2 #x1FF81410))
    (setq p (pl330-emit 0 p #x04))
    (setq p (pl330-emit 0 p #x08))
    (setq p (pl330-emit 0 p #x00)))
  (lle-write32 0 #x10200D08 #x00A00000)
  (lle-write32 0 #x10200D0C #x1FF81500)
  (lle-write32 0 #x10200D04 0)
  (check-eq 40 (lle-read32 0 #x1FF81410) #xCAFEBABE)
  ;; Reserved bsz=7 (clamped to 16B): 1 beat = 16 bytes
  (lle-write32 0 #x1FF81420 #x01020304)
  (lle-write32 0 #x1FF81424 #x05060708)
  (lle-write32 0 #x1FF81428 #x090A0B0C)
  (lle-write32 0 #x1FF8142C #x0D0E0F10)
  (dotimes (i 4) (lle-write32 0 (+ #x1FF81440 (* i 4)) 0))
  (let ((p #x1FF81540))
    (declare (type u32 p))
    ;; CCR: src_inc=1, src_bsz=7(clamped 16B), src_blen=0(1 beat), dst_inc=1, dst_bsz=7(clamped 16B), dst_blen=0(1 beat)
    ;; = #x0003C00F
    (setq p (pl330-emit-mov 0 p 0 #x1FF81420))
    (setq p (pl330-emit-mov 0 p 1 #x0003C00F))
    (setq p (pl330-emit-mov 0 p 2 #x1FF81440))
    (setq p (pl330-emit 0 p #x04))
    (setq p (pl330-emit 0 p #x08))
    (setq p (pl330-emit 0 p #x00)))
  (lle-write32 0 #x10200D08 #x04A00000)
  (lle-write32 0 #x10200D0C #x1FF81540)
  (lle-write32 0 #x10200D04 0)
  (check-eq 41 (lle-read32 0 #x1FF81440) #x01020304)
  (check-eq 42 (lle-read32 0 #x1FF81444) #x05060708)
  (check-eq 43 (lle-read32 0 #x1FF81448) #x090A0B0C)
  (check-eq 44 (lle-read32 0 #x1FF8144C) #x0D0E0F10)
  (check-eq 45 (lle-read32 0 #x10200480) #x1FF81430) ; SAR4 advanced by 16
  (check-eq 46 (lle-read32 0 #x10200484) #x1FF81450) ; DAR4 advanced by 16
  nil)

(defun run-pl330-dma-tests ()
  (setq *fail* 0)
  (test-pl330-xdma-aes-fifo)
  (test-pl330-2d-stride-and-zero)
  (test-cdma-inten-level-irq)
  (test-pl330-halfword-and-bsz-clamp)
  (say 0 "ctr_lle_pl330_dma: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (run-pl330-dma-tests) 0)
  (error "ctr_lle_pl330_dma failed"))
