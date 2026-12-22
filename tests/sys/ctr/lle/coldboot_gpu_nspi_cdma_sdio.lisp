;;;; coldboot_gpu_nspi_cdma_sdio.lisp - Unit tests for 3DS LLE Batch 23:
;;;;   - Full Coldboot chain: Boot9/Boot11 -> OTP -> AES keyslot scrambler -> TMIO0 NAND FIRM ->
;;;;     AES-128-CTR decrypt -> SYSPROT9/11 lockout -> lle-verify-and-load-firm-mem -> dual-CPU exec
;;;;   - PICA200 GX MemoryFill partial-trigger IRQ fix & DisplayTransfer out-of-bounds input guard
;;;;   - NSPI_AUTOPOLL (+0x14) NVRAM RDSR bit match/timeout & GIC SPI #x58 IRQ
;;;;   - PL330 CDMA0 non-secure DMAGO (#xA2) fault-suppression fix (no spurious INT_RIS/IRQ on fault)
;;;;   - TMIO2 SDIO Function 0 FBR1 (#x100..#x1FF) isolation from CCCR (#x00..#xFF) & I/O Abort reset
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail*))
(defparameter *fail* 0)

(defun check-eq (id got exp)
  (declare (type u32 id got exp))
  (when (/= got exp)
    (say 0 "FAIL #" (udec id) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *fail* (+ *fail* 1)))
  nil)

(defun gic-enable-spi0 (id)
  (declare (type u32 id))
  (let* ((word (ash id -5))
         (bit  (logand id 31))
         (tw   (logand id #xFFFFFFFC))
         (tb   (* (logand id 3) 8)))
    (declare (type u32 word bit tw tb))
    (setq *bus-master* 0)
    (lle-write32 0 #x17E01000 1)
    (lle-write32 0 (+ #x17E01100 (* word 4)) (ash 1 bit))
    (lle-write32 0 (+ #x17E01800 tw)
                 (logior (lle-read32 0 (+ #x17E01800 tw)) (ash 1 tb)))
    (lle-write32 0 #x17E00104 #xF0)
    (lle-write32 0 #x17E00100 1))
  nil)

(defun sdio2-cmd52 (rw fn raw addr wdata)
  "Issue CMD52 on TMIO2 (#x10122000) and return R5 response low byte."
  (declare (type u32 rw fn raw addr wdata))
  (let ((arg (logior (ash (logand rw 1) 31)
                     (ash (logand fn 7) 28)
                     (ash (logand raw 1) 27)
                     (ash (logand addr #x1FFFF) 9)
                     (logand wdata #xFF))))
    (declare (type u32 arg))
    (lle-write16 0 #x10122004 (logand arg #xFFFF))
    (lle-write16 0 #x10122006 (logand (ash arg -16) #xFFFF))
    (lle-write16 0 #x10122000 52)
    (logand (lle-read16 0 #x1012200C) #xFF)))

(defun test-coldboot-nand-aes-firm-chain ()
  (lle-reset)
  (lle-coldboot-reset)
  ;; 1) Verify coldboot HIVECS reset state and Boot9/Boot11 execution
  (check-eq 1 (arm-pc *arm9*) #xFFFF0000)
  (check-eq 2 (arm-pc *arm11-0*) #xFFFF0000)
  (check-eq 3 (arm-cpsr *arm9*) #xD3)
  (check-eq 4 *arm11-1-awake* 1)
  ;; Boot9 at +boot9+: mov r4, #0x9B; b .
  (mem-write 32 (+ +boot9+ #x00) #xE3A0409B :le)
  (mem-write 32 (+ +boot9+ #x04) #xEAFFFFFE :le)
  (mem-write 32 (+ +boot9+ #x8000) #xB900CAFE :le)
  ;; Boot11 at +boot11+: mov r5, #0x1B; b .
  (mem-write 32 (+ +boot11+ #x00) #xE3A0501B :le)
  (mem-write 32 (+ +boot11+ #x04) #xEAFFFFFE :le)
  (mem-write 32 (+ +boot11+ #x8000) #xB110BEEF :le)
  (lle-step)
  (lle-step)
  (check-eq 5 (aref (arm-r *arm9*) 4) #x9B)
  (check-eq 6 (aref (arm-r *arm11-0*) 5) #x1B)
  (check-eq 7 (aref (arm-r *arm11-1*) 5) #x1B)
  ;; 2) Seed OTP KeyX, load KeyX+KeyY into AES slot #x11 (triggers 3DS hardware keyslot scrambler)
  (mem-write 32 (+ +otp+  0) #x11223344 :le)
  (mem-write 32 (+ +otp+  4) #x55667788 :le)
  (mem-write 32 (+ +otp+  8) #x99AABBCC :le)
  (mem-write 32 (+ +otp+ 12) #xDDEEFF00 :le)
  (lle-write8  1 #x10009011 #x91) ; slot #x11, flush key FIFOs
  (lle-write32 1 #x10009104 (lle-read32 1 #x10012000))
  (lle-write32 1 #x10009104 (lle-read32 1 #x10012004))
  (lle-write32 1 #x10009104 (lle-read32 1 #x10012008))
  (lle-write32 1 #x10009104 (lle-read32 1 #x1001200C))
  (lle-write32 1 #x10009108 #x01020304)
  (lle-write32 1 #x10009108 #x05060708)
  (lle-write32 1 #x10009108 #x090A0B0C)
  (lle-write32 1 #x10009108 #x0D0E0F10)
  (lle-write8  1 #x10009010 #x11)
  ;; 3) Build a valid 2-section FIRM image (#x240 bytes) in FCRAM #x20010000
  (let ((src #x20010000)
        (enc #x20011000)
        (raw #x20020000)
        (dec #x20021000)
        (sz  #x240))
    (declare (type u32 src enc raw dec sz))
    (dotimes (i (ash sz -2))
      (mem-write 32 (+ src (* i 4)) 0 :le)
      (mem-write 32 (+ enc (* i 4)) 0 :le)
      (mem-write 32 (+ raw (* i 4)) 0 :le)
      (mem-write 32 (+ dec (* i 4)) 0 :le))
    (mem-write 32 (+ src #x00) #x4D524946 :le) ; "FIRM"
    (mem-write 32 (+ src #x08) #x1FF80100 :le) ; ARM11 entry
    (mem-write 32 (+ src #x0C) #x08006000 :le) ; ARM9 entry
    ;; Section 0 (ARM11): off=#x200, addr=#x1FF80100, size=32, copy-method=2
    (mem-write 32 (+ src #x40) #x00000200 :le)
    (mem-write 32 (+ src #x44) #x1FF80100 :le)
    (mem-write 32 (+ src #x48) 32 :le)
    (mem-write 32 (+ src #x4C) 2 :le)
    ;; Section 1 (ARM9): off=#x220, addr=#x08006000, size=32, copy-method=1
    (mem-write 32 (+ src #x70) #x00000220 :le)
    (mem-write 32 (+ src #x74) #x08006000 :le)
    (mem-write 32 (+ src #x78) 32 :le)
    (mem-write 32 (+ src #x7C) 1 :le)
    ;; ARM11 payload: mov r7, #0x42; b .
    (mem-write 32 (+ src #x200) #xE3A07042 :le)
    (mem-write 32 (+ src #x204) #xEAFFFFFE :le)
    ;; ARM9 payload: mov r8, #0x77; b .
    (mem-write 32 (+ src #x220) #xE3A08077 :le)
    (mem-write 32 (+ src #x224) #xEAFFFFFE :le)
    ;; SHA-256 of section 0 (32 bytes) -> header +0x50 (BE)
    (lle-write32 1 #x1000A000 #x00000009)
    (dotimes (i 8) (lle-write32 1 #x1000A080 (mem-read 32 (+ src #x200 (* i 4)) :le)))
    (lle-write32 1 #x1000A000 #x0000000A)
    (dotimes (wi 8)
      (mem-write 32 (+ src #x50 (* wi 4)) (lle-read32 1 (+ #x1000A040 (* wi 4))) :be))
    ;; SHA-256 of section 1 (32 bytes) -> header +0x80 (BE)
    (lle-write32 1 #x1000A000 #x00000009)
    (dotimes (i 8) (lle-write32 1 #x1000A080 (mem-read 32 (+ src #x220 (* i 4)) :le)))
    (lle-write32 1 #x1000A000 #x0000000A)
    (dotimes (wi 8)
      (mem-write 32 (+ src #x80 (* wi 4)) (lle-read32 1 (+ #x1000A040 (* wi 4))) :be))
    ;; 4) Encrypt FIRM via AES-128-CTR (mode 3, 36 blocks) and write into TMIO0 NAND LBA 0..1
    (lle-write32 1 #x10009020 #x01020304)
    (lle-write32 1 #x10009024 #x05060708)
    (lle-write32 1 #x10009028 #x090A0B0C)
    (lle-write32 1 #x1000902C #x00000001)
    (lle-write32 1 #x10009004 (ash 36 16))
    (lle-write32 1 #x10009000 #x98C00C00) ; START | mode=3 (CTR) | IN_BE | OUT_BE | flush
    (dotimes (blk 36)
      (dotimes (w 4)
        (lle-write32 1 #x10009008 (mem-read 32 (+ src (* blk 16) (* w 4)) :le)))
      (dotimes (w 4)
        (mem-write 32 (+ enc (* blk 16) (* w 4)) (lle-read32 1 #x1000900C) :le)))
    (tmio-nand-clear)
    (dotimes (i 1024)
      (tmio-nand-write-byte i (if (< i sz) (mem-read 8 (+ enc i)) 0)))
    ;; 5) Read encrypted FIRM from TMIO0 NAND (port 1, CMD18, 2 sectors, 32-bit FIFO)
    (lle-write16 1 #x10006002 1)         ; SD_PORTSEL = port 1 (NAND)
    (lle-write16 1 #x1000600A 2)         ; SD_BLKCNT = 2
    (lle-write16 1 #x10006026 512)       ; SD_BLKLEN = 512
    (lle-write16 1 #x10006100 #x0002)    ; SD_DATA32_CTL: 32-bit FIFO enable
    (lle-write16 1 #x10006104 512)       ; SD_DATA32_BLKLEN = 512
    (lle-write16 1 #x10006108 2)         ; SD_DATA32_BLKCNT = 2
    (lle-write16 1 #x10006004 0)         ; ARG = LBA 0
    (lle-write16 1 #x10006006 0)
    (lle-write16 1 #x10006000 18)        ; CMD18 READ_MULTIPLE_BLOCK
    (dotimes (w 256)
      (let ((word (lle-read32 1 #x1000610C)))
        (declare (type u32 word))
        (when (< (* w 4) sz)
          (mem-write 32 (+ raw (* w 4)) word :le))))
    (check-eq 8 (lle-read16 1 #x10006108) 0)
    ;; 6) Decrypt FIRM via AES-128-CTR (mode 2, same keyslot #x11 & IV)
    (lle-write32 1 #x10009020 #x01020304)
    (lle-write32 1 #x10009024 #x05060708)
    (lle-write32 1 #x10009028 #x090A0B0C)
    (lle-write32 1 #x1000902C #x00000001)
    (lle-write32 1 #x10009004 (ash 36 16))
    (lle-write32 1 #x10009000 #x90C00C00) ; START | mode=2 (CTR) | IN_BE | OUT_BE | flush
    (dotimes (blk 36)
      (dotimes (w 4)
        (lle-write32 1 #x10009008 (mem-read 32 (+ raw (* blk 16) (* w 4)) :le)))
      (dotimes (w 4)
        (mem-write 32 (+ dec (* blk 16) (* w 4)) (lle-read32 1 #x1000900C) :le)))
    (check-eq 9 (mem-read 32 dec :le) #x4D524946)
    ;; 7) Lock out OTP & upper Boot9/Boot11 via CFG9_SYSPROT9/SYSPROT11
    (lle-write8 1 #x10000000 #x03)
    (lle-write8 1 #x10000001 #x01)
    (let ((u0 *lle-unmapped*))
      (declare (type u64 u0))
      (check-eq 10 (lle-read32 1 #x10012000) 0)
      (check-eq 11 (lle-read32 1 #xFFFF8000) 0)
      (check-eq 12 (lle-read32 0 #xFFFF8000) 0)
      (check-eq 13 (if (= (- *lle-unmapped* u0) 3) 1 0) 1))
    ;; 8) Tampered FIRM is atomically rejected by lle-verify-and-load-firm-mem (RAM untouched)
    (lle-write32 0 #x1FF80100 #xDEADC0DE)
    (lle-write32 1 #x08006000 #xBAD0F00D)
    (mem-write 8 (+ dec #x200) (logxor (mem-read 8 (+ dec #x200)) #x01))
    (check-eq 14 (lle-verify-and-load-firm-mem dec sz) 0)
    (check-eq 15 (lle-read32 0 #x1FF80100) #xDEADC0DE)
    (check-eq 16 (lle-read32 1 #x08006000) #xBAD0F00D)
    ;; 9) Restore byte -> verify+load succeeds and dual-CPU executes FIRM payloads
    (mem-write 8 (+ dec #x200) (logxor (mem-read 8 (+ dec #x200)) #x01))
    (check-eq 17 (lle-verify-and-load-firm-mem dec sz) 1)
    (check-eq 18 (arm-pc *arm11-0*) #x1FF80100)
    (check-eq 19 (arm-pc *arm9*) #x08006000)
    (check-eq 20 (lle-read32 1 #x10010000) 1) ; CFG9_BOOTENV = 1
    (lle-step)
    (lle-step)
    (check-eq 21 (aref (arm-r *arm11-0*) 7) #x42)
    (check-eq 22 (aref (arm-r *arm9*) 8) #x77))
  nil)

(defun test-pica200-gx-fill-irq-and-transfer-bounds ()
  (lle-reset)
  ;; 1) GX cmd 2 MemoryFill: a1!=0 & a4!=0, only region 1 triggers (bit 0=1, bit 16=0) -> must raise PSC0 IRQ (1)
  (let ((cmd #x20030000)
        (r1  #x20030100)
        (r2  #x20030200))
    (declare (type u32 cmd r1 r2))
    (dotimes (i 4)
      (mem-write 32 (+ r1 (* i 4)) #x11111111 :le)
      (mem-write 32 (+ r2 (* i 4)) #x22222222 :le))
    (mem-write 32 (+ cmd  0) 2 :le)          ; GX MemoryFill
    (mem-write 32 (+ cmd  4) r1 :le)         ; a1 = start1
    (mem-write 32 (+ cmd  8) #xCAFEBABE :le) ; a2 = value1
    (mem-write 32 (+ cmd 12) (+ r1 16) :le)  ; a3 = end1
    (mem-write 32 (+ cmd 16) r2 :le)         ; a4 = start2 (non-zero!)
    (mem-write 32 (+ cmd 20) #x55667788 :le) ; a5 = value2
    (mem-write 32 (+ cmd 24) (+ r2 16) :le)  ; a6 = end2
    (mem-write 32 (+ cmd 28) #x02000201 :le) ; a7: region1=32bit+trigger, region2=32bit NO trigger
    (check-eq 30 (ctr-gx-run cmd) 1)
    (check-eq 31 (mem-read 32 r1 :le) #xCAFEBABE)
    (check-eq 32 (mem-read 32 r2 :le) #x22222222)
    ;; Both triggered -> still raises PSC0 once (1) and fills both regions
    (mem-write 32 (+ cmd 28) #x02010201 :le)
    (check-eq 33 (ctr-gx-run cmd) 1)
    (check-eq 34 (mem-read 32 r2 :le) #x55667788))
  ;; 2) DisplayTransfer linear-to-linear with outsize (4x4) > insize (2x2): out-of-bounds pixels preserved
  (let ((in-buf  #x20031000)
        (out-buf #x20031100)
        (cmd     #x20031200))
    (declare (type u32 in-buf out-buf cmd))
    (mem-write 32 (+ in-buf  0) #xFF010203 :le)
    (mem-write 32 (+ in-buf  4) #xFF040506 :le)
    (mem-write 32 (+ in-buf  8) #xFF070809 :le)
    (mem-write 32 (+ in-buf 12) #xFF0A0B0C :le)
    (dotimes (i 16)
      (mem-write 32 (+ out-buf (* i 4)) #xDEADBEEF :le))
    (mem-write 32 (+ cmd  0) 3 :le)          ; GX DisplayTransfer
    (mem-write 32 (+ cmd  4) in-buf :le)
    (mem-write 32 (+ cmd  8) out-buf :le)
    (mem-write 32 (+ cmd 12) #x00020002 :le) ; insize = 2x2
    (mem-write 32 (+ cmd 16) #x00040004 :le) ; outsize = 4x4
    (mem-write 32 (+ cmd 20) #x00000022 :le) ; bit 1 (linear) | bit 5 (no-swizzle), RGBA8888->RGBA8888
    (mem-write 32 (+ cmd 24) 0 :le)
    (mem-write 32 (+ cmd 28) 0 :le)
    (check-eq 35 (ctr-gx-run cmd) #x10)
    ;; (0,0) and (1,0) copied; (2,0) and (0,2) untouched (#xDEADBEEF)
    (check-eq 36 (mem-read 32 (+ out-buf  0) :le) #xFF010203)
    (check-eq 37 (mem-read 32 (+ out-buf  4) :le) #xFF040506)
    (check-eq 38 (mem-read 32 (+ out-buf  8) :le) #xDEADBEEF)
    (check-eq 39 (mem-read 32 (+ out-buf 32) :le) #xDEADBEEF))
  nil)

(defun test-nspi-autopoll-nvram-irq ()
  (lle-reset)
  (gic-enable-spi0 #x58) ; NSPI bus 1 (#x10142000) GIC SPI #x58
  ;; Select NVRAM (bus 1, dev 1 = bits 7:6 = 1 -> #x40), unmask INT_MASK bits 1|2 (0 = unmasked)
  (lle-write32 0 #x10142018 #x00000009)
  (lle-write32 0 #x1014201C #x000000FF)
  ;; Send WREN (#x06) so NVRAM SR has WEL=1 (bit 1), WIP=0 (bit 0)
  (lle-write32 0 #x10142008 1)
  (lle-write32 0 #x10142000 #x0000A040)
  (lle-write8  0 #x1014200C #x06)
  (lle-write32 0 #x10142004 1)
  (lle-write32 0 #x1014201C #x000000FF)
  ;; 1) Autopoll RDSR (#x05) bit 0 (WIP) == 0 -> match -> INT_STAT bit 1 (#x02) + SPI #x58
  (lle-write32 0 #x10142014 #x80000005)
  (check-eq 40 (logand (lle-read32 0 #x10142014) #x80000000) 0)
  (check-eq 41 (lle-read32 0 #x1014201C) #x00000002)
  (let ((iar (lle-read32 0 #x17E0010C)))
    (declare (type u32 iar))
    (check-eq 42 (logand iar #x3FF) #x58)
    (lle-write32 0 #x1014201C #x00000002)
    (lle-write32 0 #x17E00110 iar))
  ;; 2) Autopoll RDSR (#x05) bit 1 (WEL) == 0 while WEL=1 -> timeout -> INT_STAT bit 2 (#x04) + SPI #x58
  (lle-write32 0 #x10142014 #x80000105)
  (check-eq 43 (lle-read32 0 #x1014201C) #x00000004)
  (let ((iar (lle-read32 0 #x17E0010C)))
    (declare (type u32 iar))
    (check-eq 44 (logand iar #x3FF) #x58)
    (lle-write32 0 #x1014201C #x00000004)
    (lle-write32 0 #x17E00110 iar))
  ;; 3) Send WRDI (#x04) to clear WEL, re-poll bit 1 == 0 -> now matches (#x02)
  (lle-write32 0 #x10142008 1)
  (lle-write32 0 #x10142000 #x0000A040)
  (lle-write8  0 #x1014200C #x04)
  (lle-write32 0 #x10142004 1)
  (lle-write32 0 #x1014201C #x000000FF)
  (lle-write32 0 #x10142014 #x80000105)
  (check-eq 45 (lle-read32 0 #x1014201C) #x00000002)
  nil)

(defun test-pl330-dmago-a2-fault-no-irq ()
  (lle-reset)
  (gic-enable-spi0 #x42) ; CDMA0 channel 2 = GIC SPI #x42
  (lle-write32 0 #x10200020 #x00000004) ; INTEN bit 2
  ;; Undefined PL330 opcode #xFF at #x20050000
  (lle-write8 0 #x20050000 #xFF)
  ;; Non-secure DMAGO (#xA2) on channel 2 -> faults, must NOT set INT_RIS or raise SPI #x42
  (lle-write32 0 #x10200D08 #x02A20000)
  (lle-write32 0 #x10200D0C #x20050000)
  (lle-write32 0 #x10200D04 0)
  (check-eq 50 (lle-read32 0 #x10200034) #x00000004) ; FSRC bit 2
  (check-eq 51 (lle-read32 0 #x10200048) #x00000001) ; FTR2 UNDEF_INSTR
  (check-eq 52 (lle-read32 0 #x10200110) #x0000000F) ; CSR2 Faulting
  (check-eq 53 (lle-read32 0 #x10200024) #x00000000) ; INT_RIS stays 0
  (check-eq 54 (logand (lle-read32 0 #x17E0010C) #x3FF) #x3FF) ; no spurious GIC IRQ
  ;; Channel DMAKILL clears fault, then valid DMAEND (#x00) with DMAGO #xA2 DOES raise INT_RIS & SPI #x42
  (lle-write32 0 #x10200D08 #x00010201)
  (lle-write32 0 #x10200D04 0)
  (check-eq 55 (lle-read32 0 #x10200034) 0)
  (lle-write8 0 #x20050000 #x00) ; DMAEND
  (lle-write32 0 #x10200D08 #x02A20000)
  (lle-write32 0 #x10200D0C #x20050000)
  (lle-write32 0 #x10200D04 0)
  (check-eq 56 (lle-read32 0 #x10200034) 0)
  (check-eq 57 (lle-read32 0 #x10200024) #x00000004)
  (let ((iar (lle-read32 0 #x17E0010C)))
    (declare (type u32 iar))
    (check-eq 58 (logand iar #x3FF) #x42)
    (lle-write32 0 #x1020002C #x00000004)
    (lle-write32 0 #x17E00110 iar))
  nil)

(defun test-tmio-sdio-fbr1-isolation ()
  (lle-reset)
  ;; Set CCCR #x02 (I/O Enable = #x02) and #x04 (Int Enable = #x03) on TMIO2
  (sdio2-cmd52 1 0 0 #x02 #x02)
  (sdio2-cmd52 1 0 0 #x04 #x03)
  (check-eq 60 (sdio2-cmd52 0 0 0 #x02 0) #x02)
  (check-eq 61 (sdio2-cmd52 0 0 0 #x03 0) #x02) ; I/O Ready mirrors I/O Enable
  ;; Write FBR1 #x102, #x106 (must NOT trigger CCCR I/O Abort!), #x110/#x111 (FN1 blksize), and RO #x100
  (sdio2-cmd52 1 0 0 #x100 #xFF)
  (sdio2-cmd52 1 0 0 #x102 #x5A)
  (sdio2-cmd52 1 0 0 #x106 #x08)
  (sdio2-cmd52 1 0 0 #x110 #x00)
  (sdio2-cmd52 1 0 0 #x111 #x02)
  ;; Verify CCCR is intact and FBR1 holds its own values
  (check-eq 62 (sdio2-cmd52 0 0 0 #x02 0) #x02)
  (check-eq 63 (sdio2-cmd52 0 0 0 #x04 0) #x03)
  (check-eq 64 (sdio2-cmd52 0 0 0 #x100 0) #x00) ; RO
  (check-eq 65 (sdio2-cmd52 0 0 0 #x102 0) #x5A)
  (check-eq 66 (sdio2-cmd52 0 0 0 #x110 0) #x00)
  (check-eq 67 (sdio2-cmd52 0 0 0 #x111 0) #x02)
  ;; CCCR #x06 I/O Abort RES clears both CCCR and FBR1
  (sdio2-cmd52 1 0 0 #x06 #x08)
  (check-eq 68 (sdio2-cmd52 0 0 0 #x02 0) #x00)
  (check-eq 69 (sdio2-cmd52 0 0 0 #x102 0) #x00)
  (check-eq 70 (sdio2-cmd52 0 0 0 #x111 0) #x00)
  nil)

(defun main ()
  (setq *fail* 0)
  (test-coldboot-nand-aes-firm-chain)
  (test-pica200-gx-fill-irq-and-transfer-bounds)
  (test-nspi-autopoll-nvram-irq)
  (test-pl330-dmago-a2-fault-no-irq)
  (test-tmio-sdio-fbr1-isolation)
  (say 0 "ctr_lle_coldboot_gpu_nspi_cdma_sdio: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (main) 0)
  (error "ctr_lle_coldboot_gpu_nspi_cdma_sdio failed"))
