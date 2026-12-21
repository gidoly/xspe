;;;; tmio_sd.lisp - Unit tests for 3DS LLE TMIO SD/SDHC/SDSC, eMMC EXT_CSD, STOP/SOFT_RESET, and hotplug.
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

(defun tmio0-cmd (cmd arg)
  (declare (type u16 cmd) (type u32 arg))
  (lle-write32 1 #x10006004 arg)
  (lle-write16 1 #x10006000 cmd)
  nil)

(defun test-sdhc-init ()
  ;; Port 0 (SD), unmask TMIO IRQs
  (lle-write16 1 #x10006002 0)
  (lle-write16 1 #x10006020 0)
  (lle-write16 1 #x10006022 0)
  ;; Live status bits: CARD_PRESENT (b5) | WRITE_PROTECT (b7) | DAT0_HIGH (b8) = #x01A0
  (check-eq 1 (logand (lle-read16 1 #x1000601C) #x01A0) #x01A0)

  ;; CMD0: Go Idle
  (tmio0-cmd 0 0)
  (check-eq 2 (lle-read32 1 #x1000600C) 0)
  (check-eq 3 (logand (lle-read16 1 #x1000601C) 1) 1)

  ;; CMD8: SD SEND_IF_COND (R7 echoes arg[11:0], no data)
  (tmio0-cmd 8 #x000001AA)
  (check-eq 4 (lle-read32 1 #x1000600C) #x000001AA)
  (check-eq 5 (logand (lle-read16 1 #x1000601E) #x0100) 0)

  ;; CMD55 + ACMD41 (HCS=1 -> SDHC OCR #xC0FF8000)
  (tmio0-cmd 55 0)
  (check-eq 6 (lle-read32 1 #x1000600C) #x00000920)
  (tmio0-cmd 41 #x40FF8000)
  (check-eq 7 (lle-read32 1 #x1000600C) #xC0FF8000)

  ;; Direct TMIO bit-6 ACMD41 (#x0040 | 41 = #x0069) without prior CMD55
  (tmio0-cmd #x0069 #x40FF8000)
  (check-eq 8 (lle-read32 1 #x1000600C) #xC0FF8000)

  ;; CMD2: SD CID
  (tmio0-cmd 2 0)
  (check-eq 9  (lle-read32 1 #x1000600C) #x53444843)
  (check-eq 10 (lle-read32 1 #x10006010) #x33445300)
  (check-eq 11 (lle-read32 1 #x10006014) #x01020304)
  (check-eq 12 (lle-read32 1 #x10006018) #x00534430)

  ;; CMD3: SD publishes RCA #x1234
  (tmio0-cmd 3 0)
  (check-eq 13 (lle-read32 1 #x1000600C) #x12340000)

  ;; CMD9: SDHC CSD v2.0
  (tmio0-cmd 9 #x12340000)
  (check-eq 14 (lle-read32 1 #x1000600C) #x0A400000)
  (check-eq 15 (logand (ash (lle-read32 1 #x10006010) -8) #x3FFFFF) 1)
  (check-eq 16 (lle-read32 1 #x10006014) #x325B5900)
  (check-eq 17 (lle-read32 1 #x10006018) #x00400E00)

  ;; CMD7: Select card
  (tmio0-cmd 7 #x12340000)
  (check-eq 18 (lle-read32 1 #x1000600C) #x00000900)

  ;; ACMD51 (bit-6 #x0073): 8-byte SCR via 16-bit FIFO (#x30)
  (lle-write16 1 #x1000601C #xFFFB) ; clear DATA_END
  (tmio0-cmd #x0073 0)
  (check-eq 19 (lle-read32 1 #x1000600C) #x00000920)
  (check-eq 20 (logand (lle-read16 1 #x1000601E) #x0100) #x0100) ; RXRDY
  (check-eq 21 (lle-read16 1 #x10006030) #x3502) ; bytes 0..1: #x02 #x35
  (check-eq 22 (lle-read16 1 #x10006030) 0)
  (check-eq 23 (lle-read16 1 #x10006030) 0)
  (check-eq 24 (lle-read16 1 #x10006030) 0)
  (check-eq 25 (logand (lle-read16 1 #x1000601E) #x0100) 0)      ; RXRDY cleared
  (check-eq 26 (logand (lle-read16 1 #x1000601C) #x0004) #x0004) ; DATA_END

  ;; ACMD6 (SET_BUS_WIDTH) & ACMD42
  (tmio0-cmd #x0046 2)
  (check-eq 27 (lle-read32 1 #x1000600C) #x00000920)
  (tmio0-cmd #x006A 0)
  (check-eq 28 (lle-read32 1 #x1000600C) #x00000920)

  ;; CMD6 (SD SWITCH_FUNC): 64-byte status block
  (lle-write16 1 #x1000601C #xFFFB)
  (tmio0-cmd 6 #x80FFFFF1)
  (check-eq 29 (lle-read32 1 #x1000600C) #x00000900)
  (check-eq 30 (logand (lle-read16 1 #x1000601E) #x0100) #x0100)
  (let ((w0 0) (w6 0) (w8 0))
    (declare (type u32 w0 w6 w8))
    (dotimes (i 32)
      (let ((w (lle-read16 1 #x10006030)))
        (declare (type u32 w))
        (when (= i 0) (setq w0 w))
        (when (= i 6) (setq w6 w))
        (when (= i 8) (setq w8 w))))
    (check-eq 31 w0 #x0100) ; [0]=#x00, [1]=#x01
    (check-eq 32 w6 #x0300) ; [12]=#x00, [13]=#x03
    (check-eq 33 w8 #x0001)) ; [16]=(logand arg #xF)=1
  (check-eq 34 (logand (lle-read16 1 #x1000601E) #x0100) 0)
  (check-eq 35 (logand (lle-read16 1 #x1000601C) #x0004) #x0004)
  nil)

(defun test-port-isolation-and-ext-csd ()
  (tmio-sd-clear)
  (tmio-nand-clear)
  ;; Stage synthetic 2-sector SD image at #x20004000 and 2-sector NAND image at #x20005000
  (let ((sd-img #x20004000)
        (nd-img #x20005000))
    (declare (type u32 sd-img nd-img))
    (dotimes (i 256)
      (mem-write 32 (+ sd-img (* i 4)) 0 :le)
      (mem-write 32 (+ nd-img (* i 4)) 0 :le))
    (mem-write 32 sd-img #x30534443 :le)          ; SD sector 0
    (mem-write 32 (+ sd-img #x200) #x31534443 :le) ; SD sector 1
    (mem-write 32 nd-img #x4453434E :le)          ; NAND sector 0 ("NCSD")
    (tmio-load-sd sd-img #x400)
    (tmio-load-nand nd-img #x400))

  ;; Enable 32-bit FIFO mode (1 x 512B)
  (lle-write32 1 #x10006100 #x0002)
  (lle-write32 1 #x10006104 512)
  (lle-write32 1 #x10006108 1)

  ;; Port 0 (SD): read sector 0, write sector 2, read back sector 2
  (lle-write16 1 #x10006002 0)
  (tmio0-cmd 17 0)
  (let ((first 0))
    (declare (type u32 first))
    (dotimes (i 128)
      (let ((w (lle-read32 1 #x1000610C)))
        (declare (type u32 w))
        (when (= i 0) (setq first w))))
    (check-eq 40 first #x30534443))

  (tmio0-cmd 24 2)
  (check-eq 41 (logand (lle-read16 1 #x1000601E) #x0200) #x0200) ; TXRQ
  (dotimes (i 128)
    (lle-write32 1 #x1000610C (if (= i 0) #xCAFEBABE 0)))
  (check-eq 42 (logand (lle-read16 1 #x1000601E) #x0200) 0)

  (tmio0-cmd 17 2)
  (let ((first 0))
    (declare (type u32 first))
    (dotimes (i 128)
      (let ((w (lle-read32 1 #x1000610C)))
        (declare (type u32 w))
        (when (= i 0) (setq first w))))
    (check-eq 43 first #xCAFEBABE))

  ;; Switch to Port 1 (eMMC): verify CID, RCA, CMD6 no-data, NAND isolation, and CMD8 EXT_CSD
  (lle-write16 1 #x10006002 1)
  (tmio0-cmd 1 #x40FF8000)
  (check-eq 44 (lle-read32 1 #x1000600C) #xC0FF8080)
  (tmio0-cmd 2 0)
  (check-eq 45 (lle-read32 1 #x1000600C) #x12345678)
  (tmio0-cmd 3 #x00020000)
  (check-eq 46 (lle-read32 1 #x1000600C) #x00020000)
  (tmio0-cmd 6 #x03B70200)
  (check-eq 47 (lle-read32 1 #x1000600C) #x00000900)
  (check-eq 48 (logand (lle-read16 1 #x1000601E) #x0100) 0) ; eMMC CMD6 has no data

  (tmio0-cmd 17 0)
  (let ((first 0))
    (declare (type u32 first))
    (dotimes (i 128)
      (let ((w (lle-read32 1 #x1000610C)))
        (declare (type u32 w))
        (when (= i 0) (setq first w))))
    (check-eq 49 first #x4453434E))

  ;; eMMC CMD8 (SEND_EXT_CSD): 512 bytes via DATA32 FIFO
  (lle-write16 1 #x1000601C #xFFFB)
  (tmio0-cmd 8 0)
  (check-eq 50 (lle-read32 1 #x1000600C) #x00000900)
  (check-eq 51 (logand (lle-read16 1 #x1000601E) #x0100) #x0100)
  (let ((w48 0) (w49 0) (w53 0))
    (declare (type u32 w48 w49 w53))
    (dotimes (i 128)
      (let ((w (lle-read32 1 #x1000610C)))
        (declare (type u32 w))
        (when (= i 48) (setq w48 w))
        (when (= i 49) (setq w49 w))
        (when (= i 53) (setq w53 w))))
    (check-eq 52 (logand w48 #xFF) 5)    ; [192] EXT_CSD_REV = 5
    (check-eq 53 (logand w49 #xFF) #x07) ; [196] CARD_TYPE = #x07
    (check-eq 54 w53 2048))              ; [212..215] SEC_COUNT = 2048
  (check-eq 55 (logand (lle-read16 1 #x1000601E) #x0100) 0)
  (check-eq 56 (logand (lle-read16 1 #x1000601C) #x0004) #x0004)
  nil)

(defun test-sdsc-byte-addr ()
  ;; Switch to Port 0 (SD) and init as SDSC (HCS=0)
  (lle-write16 1 #x10006002 0)
  (tmio0-cmd 55 0)
  (tmio0-cmd 41 #x00FF8000)
  (check-eq 60 (lle-read32 1 #x1000600C) #x80FF8000) ; CCS=0 (SDSC)

  ;; CMD17 with byte offset #x200 reads SD sector 1 (#x31534443)
  (tmio0-cmd 17 #x200)
  (let ((first 0))
    (declare (type u32 first))
    (dotimes (i 128)
      (let ((w (lle-read32 1 #x1000610C)))
        (declare (type u32 w))
        (when (= i 0) (setq first w))))
    (check-eq 61 first #x31534443))

  ;; Restore SDHC (HCS=1)
  (tmio0-cmd #x0069 #x40FF8000)
  (check-eq 62 (lle-read32 1 #x1000600C) #xC0FF8000)
  nil)

(defun test-stop-and-soft-reset ()
  ;; SD_STOP AUTO_STOP_EN (#x0100) + STOP (#x0001) abort
  (lle-write16 1 #x10006002 0)
  (lle-write16 1 #x10006008 #x0100)
  (check-eq 70 (lle-read16 1 #x10006008) #x0100)

  (lle-write16 1 #x1000601C #xFFFB) ; clear DATA_END
  (tmio0-cmd 17 0)
  (check-eq 71 (logand (lle-read16 1 #x1000601E) #x0100) #x0100) ; RXRDY active
  (lle-write32 1 #x10001004 #xFFFFFFFF)
  (lle-write32 1 #x10001000 (ash 1 16))
  (lle-write16 1 #x10006008 #x0101) ; STOP + AUTO_STOP_EN
  (check-eq 72 (logand (lle-read16 1 #x1000601E) #x0100) 0)      ; RXRDY cleared
  (check-eq 73 (logand (lle-read16 1 #x1000601C) #x0004) #x0004) ; DATA_END set
  (check-eq 74 (logand *irq9-if* (ash 1 16)) (ash 1 16))
  (check-eq 75 (lle-read16 1 #x10006008) #x0100) ; AUTO_STOP_EN preserved

  ;; SD_SOFT_RESET (#xE0): bit 0 == 0 resets FSM, preserves portsel & NAND/SD buffers
  (check-eq 76 (lle-read16 1 #x100060E0) 1)
  (lle-write16 1 #x10006002 1) ; select port 1 (eMMC)
  (tmio0-cmd 17 0)            ; arm RXRDY
  (tmio0-cmd 55 0)            ; arm app-cmd
  (check-eq 77 (logand (lle-read16 1 #x1000601E) #x0100) #x0100)
  (lle-write16 1 #x100060E0 0) ; assert soft reset
  (check-eq 78 (lle-read16 1 #x100060E0) 0)
  (check-eq 79 (logand (lle-read16 1 #x1000601E) #x0300) 0)      ; RXRDY/TXRQ cleared
  (check-eq 80 (logand (lle-read16 1 #x1000601C) #x001D) 0)      ; latchable stat0 cleared
  (check-eq 81 (logand (lle-read16 1 #x1000601C) #x01A0) #x01A0) ; live stat0 refreshed
  (check-eq 82 (lle-read16 1 #x10006002) 1)                      ; portsel preserved
  (lle-write16 1 #x100060E0 1) ; release soft reset
  (check-eq 83 (lle-read16 1 #x100060E0) 1)

  ;; Verify NAND image survived soft reset
  (tmio0-cmd 17 0)
  (let ((first 0))
    (declare (type u32 first))
    (dotimes (i 128)
      (let ((w (lle-read32 1 #x1000610C)))
        (declare (type u32 w))
        (when (= i 0) (setq first w))))
    (check-eq 84 first #x4453434E))
  nil)

(defun test-hotplug-and-timeout ()
  ;; Switch to port 0 (SD), start a transfer, then eject SD card
  (lle-write16 1 #x10006002 0)
  (lle-write16 1 #x1000601C 0) ; clear latchable stat0
  (lle-write16 1 #x1000601E 0) ; clear stat1
  (tmio0-cmd 17 0)
  (check-eq 90 (logand (lle-read16 1 #x1000601E) #x0100) #x0100)
  (lle-write32 1 #x10001004 #xFFFFFFFF)
  (lle-write32 1 #x10001000 (ash 1 16))

  ;; Eject SD card (1 -> 0): CARD_REMOVE, abort transfer, CARD_PRESENT/WP=0, IRQ9 #16
  (tmio-sd-set-inserted 0)
  (check-eq 91 *tmio-sd-inserted* 0)
  (check-eq 92 (logand (lle-read16 1 #x1000601C) #x0008) #x0008) ; CARD_REMOVE
  (check-eq 93 (logand (lle-read16 1 #x1000601C) #x00A0) 0)      ; CARD_PRESENT=0, WP=0
  (check-eq 94 (logand (lle-read16 1 #x1000601C) #x0100) #x0100) ; DAT0_HIGH=1
  (check-eq 95 (logand (lle-read16 1 #x1000601E) #x0100) 0)      ; transfer aborted
  (check-eq 96 (logand *irq9-if* (ash 1 16)) (ash 1 16))

  ;; Command on ejected SD port 0 sets CMD_TIMEOUT (b6) and does NOT set CMD_RESP_END
  (lle-write16 1 #x1000601C 0)
  (lle-write16 1 #x1000601E 0)
  (lle-write32 1 #x10001004 #xFFFFFFFF)
  (tmio0-cmd 0 0)
  (check-eq 97  (logand (lle-read16 1 #x1000601E) #x0040) #x0040) ; CMD_TIMEOUT
  (check-eq 98  (logand (lle-read16 1 #x1000601C) #x0001) 0)      ; no CMD_RESP_END
  (check-eq 99  (logand *irq9-if* (ash 1 16)) (ash 1 16))

  ;; Port 1 (eMMC) remains present and responsive while SD is ejected
  (lle-write16 1 #x10006002 1)
  (check-eq 100 (logand (lle-read16 1 #x1000601C) #x00A0) #x00A0)
  (lle-write16 1 #x1000601E 0)
  (tmio0-cmd 0 0)
  (check-eq 101 (logand (lle-read16 1 #x1000601C) #x0001) #x0001)
  (check-eq 102 (logand (lle-read16 1 #x1000601E) #x0040) 0)

  ;; Re-insert SD card (0 -> 1): CARD_INSERT, CARD_PRESENT/WP=1, IRQ9 #16
  (lle-write16 1 #x10006002 0)
  (lle-write16 1 #x1000601C 0)
  (lle-write32 1 #x10001004 #xFFFFFFFF)
  (tmio-sd-set-inserted 1)
  (check-eq 103 *tmio-sd-inserted* 1)
  (check-eq 104 (logand (lle-read16 1 #x1000601C) #x0010) #x0010) ; CARD_INSERT
  (check-eq 105 (logand (lle-read16 1 #x1000601C) #x00A0) #x00A0) ; CARD_PRESENT=1, WP=1
  (check-eq 106 (logand *irq9-if* (ash 1 16)) (ash 1 16))
  nil)

(defun run-tmio-sd-tests ()
  (lle-reset)
  (setq *fail* 0)
  (test-sdhc-init)
  (test-port-isolation-and-ext-csd)
  (test-sdsc-byte-addr)
  (test-stop-and-soft-reset)
  (test-hotplug-and-timeout)
  (say 0 "ctr_lle_tmio_sd: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (run-tmio-sd-tests) 0)
  (error "ctr_lle_tmio_sd failed"))
