;;;; emmc_boot.lisp - tests of JEDEC eMMC hardware boot mode, SDMMC VENDOR_BOOT_CNTRL, and SE CMAC/RSA verification.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +sdmmc4+ #x700B0600)
(defconstant +se+ #x70012000)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

(defun se-key-w (slot word v)
  (w32 (+ +se+ #x31C) (logior (ash slot 4) word))
  (w32 (+ +se+ #x320) v))

(defun se-rsa-w (slot ty word v)
  (w32 (+ +se+ #x420) (logior (ash slot 7) (ash ty 6) word))
  (w32 (+ +se+ #x424) v))

(defun se-ll (ll-pa buf-pa size)
  (dev-dma-write32 ll-pa 0)
  (dev-dma-write32 (+ ll-pa 4) buf-pa)
  (dev-dma-write32 (+ ll-pa 8) size))

(defun read-words (pa count)
  (loop for i below count collect (dev-dma-read32 (+ pa (* 4 i)))))

(defun write-words (pa words)
  (loop for w in words for i from 0 do (dev-dma-write32 (+ pa (* 4 i)) w)))

(defun attach-synthetic-emmc ()
  (let* ((card (sdhci-card *sdmmc4*))
         (med (dev.storage.sdcard::sd-med card)))
    (setf (dev.storage.blk::blk-file med) 0
          (dev.storage.blk::blk-bs med) 512
          (dev.storage.blk::blk-bytes med) (* 3 8192 512)
          (dev.storage.blk::blk-sparse med) 0
          (dev.storage.blk::blk-ovf med) -1
          (dev.storage.blk::blk-overlay med) +sd-overlay-base+
          (sd-mmc card) 1
          (sd-window card) 0
          (sd-blocks card) 8192)
    (dev.storage.sdcard::sd-mmc-power-up card)
    ;; Seed BOOT0 sector 0 (overlay block 0) with a synthetic BCT signature
    (dotimes (i 512) (wmem-write 8 (+ +sd-overlay-base+ i) 0))
    (let ((bct '(#x53424354 #x00000210 #xDEADBEEF #xCAFEBABE)))
      (loop for w in bct for wi from 0 do
        (dotimes (bi 4)
          (wmem-write 8 (+ +sd-overlay-base+ (* wi 4) bi) (ldb (byte 8 (* 8 bi)) w)))))
    ;; Mark overlay block 0 as written
    (wmem-write 8 (+ +sd-overlay-base+ dev.storage.blk::+blk-overlay-map+) 1)
    card))

(defun switch-ext-csd (card byte-idx val)
  ;; Put card into TRAN state via CMD1 -> CMD2 -> CMD3 -> CMD7, then issue CMD6 SWITCH (access=3 write byte)
  (sd-command card 1 #x40FF8080)
  (sd-command card 2 0)
  (sd-command card 3 (ash 1 16))
  (sd-command card 7 (ash 1 16))
  (sd-command card 6 (logior (ash 3 24) (ash byte-idx 16) (ash val 8))))

(defun test-emmc-alt-boot ()
  (soc-reset)
  (let ((card (attach-synthetic-emmc)))
    ;; Default EXT_CSD[179] is 0
    (check "eMMC default EXT_CSD[179] is 0" (aref (sd-ext card) 179) 0)
    ;; Configure EXT_CSD[179] = #x48 (BOOT_ACK=1, BOOT_PARTITION_ENABLE=1 BOOT0)
    (switch-ext-csd card 179 #x48)
    (check "eMMC CMD6 sets EXT_CSD[179] to #x48 (BOOT0)" (aref (sd-ext card) 179) #x48)
    ;; Issue CMD0 #xFFFFFFFA (JEDEC Alternative Boot Operation)
    (sd-command card 0 #xFFFFFFFA)
    (check "eMMC CMD0 #xFFFFFFFA enters BOOT0 boot-stream mode"
           (list (sd-boot card) (sd-part card) (sd-state card) (sd-src card))
           (list 1 1 +sd-data+ +sd-src-blocks+))
    ;; Read BOOT0 block 0 into stage buffer and verify synthetic BCT signature
    (let ((ea (stage-alloc 512)))
      (check "eMMC BOOT0 block 0 read returns 512 bytes" (sd-data-read card ea) 512)
      (check "eMMC BOOT0 block 0 contains synthetic BCT signature"
             (loop for i below 4 collect (mem-read 32 (+ ea (* i 4)) :le))
             '(#x53424354 #x00000210 #xDEADBEEF #xCAFEBABE)))
    ;; Exit boot-stream mode via CMD0 #x00000000
    (sd-command card 0 #x00000000)
    (check "eMMC CMD0 #x00000000 exits boot-stream mode to idle"
           (list (sd-boot card) (sd-part card) (sd-state card) (sd-src card))
           (list 0 0 +sd-idle+ +sd-src-none+))
    ;; Configure EXT_CSD[179] = #x50 (BOOT_ACK=1, BOOT_PARTITION_ENABLE=2 BOOT1) and verify Pre-Idle exit
    (switch-ext-csd card 179 #x50)
    (sd-command card 0 #xFFFFFFFA)
    (check "eMMC CMD0 #xFFFFFFFA selects BOOT1 when EXT_CSD[179]=#x50"
           (list (sd-boot card) (sd-part card) (sd-state card))
           (list 1 2 +sd-data+))
    (sd-command card 0 #xF0F0F0F0)
    (check "eMMC CMD0 #xF0F0F0F0 exits boot-stream mode to idle"
           (list (sd-boot card) (sd-part card) (sd-state card))
           (list 0 0 +sd-idle+))))

(defun test-vendor-boot-cntrl ()
  (soc-reset)
  (let ((card (attach-synthetic-emmc))
        (dma-pa #x80200000))
    (write-words dma-pa '(0 0 0 0))
    (switch-ext-csd card 179 #x48)
    ;; VENDOR_BOOT_CNTRL (#x104) preserves non-BOOT_EN config bits
    (w32 (+ +sdmmc4+ #x104) #x00000010)
    (check "SDMMC4 VENDOR_BOOT_CNTRL retains config bits"
           (r32 (+ +sdmmc4+ #x104))
           #x00000010)
    ;; Configure SDMA transfer of 1x 512-byte boot block to dma-pa
    (w32 (+ +sdmmc4+ #x28) #x00000100) ; bus power, SDMA
    (w32 (+ +sdmmc4+ #x2C) #x00000005) ; internal clock + SD clock
    (w32 (+ +sdmmc4+ #x00) dma-pa)     ; SDMA system address
    (w32 (+ +sdmmc4+ #x04) (logior (ash 1 16) 512))
    (soc-write32 (+ +sdmmc4+ #x0C) #x00000011 #x0000FFFF) ; TRNMOD only: read + DMA enable (do not trigger CMD at #x0E)
    ;; Trigger VENDOR_BOOT_CNTRL.BOOT_EN (bit 0)
    (w32 (+ +sdmmc4+ #x104) #x00000011)
    (check "SDMMC4 VENDOR_BOOT_CNTRL BOOT_EN self-clears"
           (r32 (+ +sdmmc4+ #x104))
           #x00000010)
    (check "SDMMC4 VENDOR_BOOT_CNTRL streams BOOT0 block 0 via DMA"
           (read-words dma-pa 4)
           '(#x53424354 #x00000210 #xDEADBEEF #xCAFEBABE))))

(defun test-vendor-boot-cntrl-pio ()
  (soc-reset)
  (let ((card (attach-synthetic-emmc)))
    (switch-ext-csd card 179 #x48)
    ;; Configure PIO boot transfer of 1x 512-byte boot block (DMA=0)
    (w32 (+ +sdmmc4+ #x28) #x00000100) ; bus power
    (w32 (+ +sdmmc4+ #x2C) #x00000005) ; internal clock + SD clock
    (w32 (+ +sdmmc4+ #x34) #x00000023) ; enable CMD_COMPLETE | XFER_COMPLETE | BUFFER_READ_READY
    (w32 (+ +sdmmc4+ #x04) (logior (ash 1 16) 512))
    (soc-write32 (+ +sdmmc4+ #x0C) #x00000010 #x0000FFFF) ; TRNMOD only: read, DMA=0 (PIO)
    ;; Trigger VENDOR_BOOT_CNTRL.BOOT_EN (bit 0)
    (w32 (+ +sdmmc4+ #x104) #x00000011)
    (check "SDMMC4 PIO boot sets BUFFER_READ_ENABLE and BUFFER_READ_READY"
           (list (if (logbitp 11 (r32 (+ +sdmmc4+ #x24))) 1 0)
                 (if (logbitp 5 (r32 (+ +sdmmc4+ #x30))) 1 0))
           '(1 1))
    (let ((head nil))
      (dotimes (i 128)
        (let ((w (r32 (+ +sdmmc4+ #x20))))
          (when (< i 4) (push w head))))
      (check "SDMMC4 VENDOR_BOOT_CNTRL streams BOOT0 block 0 via PIO"
             (nreverse head)
             '(#x53424354 #x00000210 #xDEADBEEF #xCAFEBABE)))
    (check "SDMMC4 PIO boot completes with BUFFER_READ_ENABLE=0 and TRANSFER_COMPLETE=1"
           (list (if (logbitp 11 (r32 (+ +sdmmc4+ #x24))) 1 0)
                 (if (logbitp 1 (r32 (+ +sdmmc4+ #x30))) 1 0))
           '(0 1))))

(defun test-usb1-rcm-diag ()
  (soc-reset)
  (check "USB1 RCM latch starts at 0" *usb1-rcm-entered* 0)
  (w32 #x7D000140 1)
  (check "USB1 USBCMD.RUN without iROM loaded does not latch RCM" *usb1-rcm-entered* 0)
  (setq *soc-irom-loaded* 1)
  (w32 #x7D000140 1)
  (check "USB1 USBCMD.RUN under iROM coldboot latches RCM" *usb1-rcm-entered* 1)
  (soc-reset)
  (check "soc-reset clears USB1 RCM latch" *usb1-rcm-entered* 0))

(defun test-se-cmac-nist ()
  ;; NIST SP 800-38B Example 2: 16-byte single block (M ^ K1)
  (soc-reset)
  (let ((key   '(#x16157E2B #xA6D2AE28 #x8815F7AB #x3C4FCF09))
        (m-k1  '(#xFA682F90 #xF0AC311B #x9E9EB895 #xF4BFA501))
        (want  '(#xB4160A07 #x44414D6B #x9DDD9BF7 #x7C284AD0)))
    (loop for w in key for i from 0 do (se-key-w 0 i w))
    (dotimes (i 4) (se-key-w 0 (+ 8 i) 0)) ; zero IV
    (write-words #x80100200 m-k1)
    (se-ll #x80100000 #x80100200 16)
    (w32 (+ +se+ #x014) (logior (ash 1 12) (ash 1 2))) ; ALG_AES, 128-bit, dst=HASH_REG
    (w32 (+ +se+ #x304) (logior (ash 1 8) (ash 2 5) (ash 2 1) 1)) ; enc=1, vct=2, xor=2, HASH_ENABLE=1
    (w32 (+ +se+ #x318) 0) ; 1 block
    (w32 (+ +se+ #x018) #x80100000)
    (w32 (+ +se+ #x008) 1)
    (check "SE AES-128-CMAC matches NIST SP 800-38B vector"
           (loop for i below 4 collect (r32 (+ +se+ #x030 (* 4 i))))
           want)))

(defun test-se-rsa2048-e3 ()
  ;; RSA-2048 small-exponent verification: N = 2^2047 + 1, E = 3, m = 2^683
  ;; m^3 = 2^2049 = 4 * 2^2047 = 4 * (N - 1) == N - 4 = 2^2047 - 3 (mod N)
  (soc-reset)
  (dotimes (i 64)
    (se-rsa-w 0 0 i (if (= i 0) 3 0))
    (se-rsa-w 0 1 i (cond ((= i 0) 1) ((= i 63) #x80000000) (t 0))))
  ;; Zero 256-byte big-endian input buffer at #x80100200, then set m = 2^683 (word 21 = #x00000800)
  (dotimes (i 64) (dev-dma-write32 (+ #x80100200 (* 4 i)) 0))
  (dev-dma-write32 (+ #x80100200 (* 4 42)) #x00080000)
  (se-ll #x80100000 #x80100200 256)
  (w32 (+ +se+ #x400) 0) ; slot 0
  (w32 (+ +se+ #x404) 3) ; 2048-bit modulus (64 words)
  (w32 (+ +se+ #x408) 1) ; 1-word exponent
  (w32 (+ +se+ #x014) (logior (ash 4 12) (ash 4 2))) ; ALG_RSA, dst=RSA_REG
  (w32 (+ +se+ #x018) #x80100000)
  (w32 (+ +se+ #x008) 1)
  (let ((want (loop for i below 64 collect
                    (cond ((= i 0) #xFFFFFFFD)
                          ((= i 63) #x7FFFFFFF)
                          (t #xFFFFFFFF)))))
    (check "SE RSA-2048 m^3 mod N matches exact wrap-around vector"
           (loop for i below 64 collect (r32 (+ +se+ #x428 (* 4 i))))
           want))
  (check "nx_emmc_boot unmapped count is 0" *soc-unmapped* 0))

(test-emmc-alt-boot)
(test-vendor-boot-cntrl)
(test-vendor-boot-cntrl-pio)
(test-usb1-rcm-diag)
(test-se-cmac-nist)
(test-se-rsa2048-e3)
(format t "nx_emmc_boot: all passed~%")
