;;;; pdc_pl330_tmio_aes_l2c.lisp - Unit tests for 3DS LLE Batch 15:
;;;;   - PDC extended display timing/border/BG registers & dynamic HCOUNT/VCOUNT wrap
;;;;   - PL330 (CDMA0/XDMA) FSRC/FTR/CSR fault latching & DMAKILL fault recovery
;;;;   - TMIO SD_ERR_STAT0/1, SD_VERSION, CMD23 SET_BLOCK_COUNT, & card state machine
;;;;   - AES legacy DSi/TWL keyslot subword lane RMW & word-3 MSB scramble gating
;;;;   - New3DS L2C-310 ECNTR overflow -> GIC SPI #x76 & MPCore dual-core timer isolation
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

(defun test-pdc-timing-and-colors ()
  (lle-reset)
  ;; Reset state: PDC0/PDC1 timing, FB_CTRL, BORDER, BG are zero
  (check-eq 1 (lle-read32 0 #x10400400) 0)
  (check-eq 2 (lle-read32 0 #x10400420) 0)
  (check-eq 3 (lle-read32 0 #x10400458) 0)
  (check-eq 4 (lle-read32 0 #x10400460) 0)
  (check-eq 5 (lle-read32 0 #x10400464) 0)
  (check-eq 6 (lle-read32 0 #x10400500) 0)
  (check-eq 7 (lle-read32 0 #x10400564) 0)

  ;; Program PDC0 HTOTAL=400 (#x190), VTOTAL=256 (#x100), FB_CTRL=5, BORDER via byte lanes
  (lle-write32 0 #x10400400 #x00000190)
  (lle-write16 0 #x10400420 #x0100)
  (lle-write32 0 #x10400458 #x00000005)
  (lle-write8  0 #x10400460 #x34)
  (lle-write8  0 #x10400461 #x12)
  (lle-write8  0 #x10400462 #x56)
  (lle-write32 0 #x10400564 #x00AABBCC)
  (check-eq 8  (lle-read32 0 #x10400400) #x00000190)
  (check-eq 9  (lle-read32 0 #x10400420) #x00000100)
  (check-eq 10 (lle-read32 0 #x10400458) #x00000005)
  (check-eq 11 (lle-read32 0 #x10400460) #x00561234)
  (check-eq 12 (lle-read16 0 #x10400460) #x1234)
  (check-eq 13 (lle-read8  0 #x10400462) #x56)
  (check-eq 14 (lle-read32 0 #x10400464) 0)
  (check-eq 15 (lle-read32 0 #x10400564) #x00AABBCC)

  ;; Dynamic VCOUNT wrap: at elapsed >= +frame-ticks+, PDC0 clamps to VTOTAL-1 (255), PDC1 to default 412
  (setq *lle-ticks* (+ +frame-ticks+ 10))
  (check-eq 16 (lle-read32 0 #x10400454) 255)
  (check-eq 17 (lle-read32 0 #x10400554) 412)
  ;; Dynamic HCOUNT bound: PDC0 HTOTAL=400 -> HCOUNT in 0..399
  (check-eq 18 (if (< (lle-read32 0 #x10400450) 400) 1 0) 1)

  ;; Reset clears extended PDC registers
  (lle-reset)
  (check-eq 19 (lle-read32 0 #x10400400) 0)
  (check-eq 20 (lle-read32 0 #x10400460) 0)
  (check-eq 21 (lle-read32 0 #x10400564) 0)
  nil)

(defun test-pl330-fault-and-dmakill ()
  (lle-reset)
  ;; Initial fault registers are zero
  (check-eq 30 (lle-read32 0 #x10200034) 0)
  (check-eq 31 (lle-read32 0 #x10200048) 0)
  (check-eq 32 (lle-read32 0 #x10200110) 0)

  ;; Place undefined PL330 opcode #xFF at #x20050000 and launch CDMA0 channel 2 via DMAGO
  (lle-write8  0 #x20050000 #xFF)
  (lle-write32 0 #x10200D08 #x02A00000) ; DMAGO ch=2
  (lle-write32 0 #x10200D0C #x20050000)
  (lle-write32 0 #x10200D04 0)
  (check-eq 33 (lle-read32 0 #x10200034) #x00000004) ; FSRC bit 2
  (check-eq 34 (lle-read32 0 #x10200048) #x00000001) ; FTR2 UNDEF_INSTR
  (check-eq 35 (lle-read32 0 #x10200110) #x0000000F) ; CSR2 Faulting
  (check-eq 36 (lle-read32 0 #x10200114) #x20050000) ; CPC2
  (check-eq 37 (lle-read8  0 #x10200034) #x04)
  (check-eq 38 (lle-read16 0 #x10200110) #x000F)
  (check-eq 39 (lle-read32 0 #x1020004C) 0)          ; FTR3 clean
  (check-eq 40 (lle-read32 0 #x10200118) 0)          ; CSR3 clean

  ;; Channel DMAKILL (op=#x01, bit0=1, ch=2 -> #x00010201) clears ch 2 fault state
  (lle-write32 0 #x10200D08 #x00010201)
  (lle-write32 0 #x10200D04 0)
  (check-eq 41 (lle-read32 0 #x10200034) 0)
  (check-eq 42 (lle-read32 0 #x10200048) 0)
  (check-eq 43 (lle-read32 0 #x10200110) 0)
  (check-eq 44 (lle-read32 0 #x10200114) 0)

  ;; ARM9 XDMA (#x1000C000): fault ch 0 and ch 1, then manager DMAKILL clears both
  (lle-write8  1 #x20050010 #xFE)
  (lle-write32 1 #x1000CD08 #x00A00000) ; DMAGO ch=0
  (lle-write32 1 #x1000CD0C #x20050010)
  (lle-write32 1 #x1000CD04 0)
  (lle-write32 1 #x1000CD08 #x01A00000) ; DMAGO ch=1
  (lle-write32 1 #x1000CD0C #x20050010)
  (lle-write32 1 #x1000CD04 0)
  (check-eq 45 (lle-read32 1 #x1000C034) #x00000003)
  (check-eq 46 (lle-read32 1 #x1000C040) 1)
  (check-eq 47 (lle-read32 1 #x1000C044) 1)
  (lle-write32 1 #x1000CD08 #x00010000) ; manager DMAKILL
  (lle-write32 1 #x1000CD04 0)
  (check-eq 48 (lle-read32 1 #x1000C034) 0)
  (check-eq 49 (lle-read32 1 #x1000C040) 0)
  (check-eq 50 (lle-read32 1 #x1000C044) 0)
  (check-eq 51 (lle-read32 1 #x1000C100) 0)
  nil)

(defun test-tmio-state-cmd23-errstat ()
  (lle-reset)
  ;; SD_VERSION (#xE2) and initial SD_ERR_STAT0/1 (#x34/#x36)
  (check-eq 60 (lle-read16 1 #x100060E2) #x490C)
  (check-eq 61 (lle-read16 1 #x10006034) 0)
  (check-eq 62 (lle-read16 1 #x10006036) 0)

  ;; Card state machine via CMD13 (initial TRAN=4 -> #x900)
  (lle-write16 1 #x10006000 13)
  (check-eq 63 (lle-read32 1 #x1000600C) #x00000900)
  ;; CMD0 -> IDLE (0 -> #x100)
  (lle-write16 1 #x10006000 0)
  (lle-write16 1 #x10006000 13)
  (check-eq 64 (lle-read32 1 #x1000600C) #x00000100)
  ;; CMD3 -> STBY (3 -> #x700)
  (lle-write16 1 #x10006000 3)
  (lle-write16 1 #x10006000 13)
  (check-eq 65 (lle-read32 1 #x1000600C) #x00000700)
  ;; CMD7 (RCA=#x12340000) -> TRAN (4 -> #x900)
  (lle-write16 1 #x10006004 0)
  (lle-write16 1 #x10006006 #x1234)
  (lle-write16 1 #x10006000 7)
  (lle-write16 1 #x10006000 13)
  (check-eq 66 (lle-read32 1 #x1000600C) #x00000900)
  ;; CMD7 (RCA=0) -> STBY (3 -> #x700), then re-select TRAN
  (lle-write16 1 #x10006006 0)
  (lle-write16 1 #x10006000 7)
  (lle-write16 1 #x10006000 13)
  (check-eq 67 (lle-read32 1 #x1000600C) #x00000700)
  (lle-write16 1 #x10006006 #x1234)
  (lle-write16 1 #x10006000 7)

  ;; CMD23 SET_BLOCK_COUNT latches SD_BLKCNT & SD_DATA32_BLKCNT
  (lle-write16 1 #x10006100 2) ; DATA32 enable
  (lle-write16 1 #x10006004 3)
  (lle-write16 1 #x10006006 0)
  (lle-write16 1 #x10006000 23)
  (check-eq 68 (lle-read16 1 #x1000600A) 3)
  (check-eq 69 (lle-read32 1 #x10006108) 3)

  ;; CMD18 -> DATA (5 -> #xB00), CMD12 -> TRAN (4 -> #x900)
  (lle-write16 1 #x10006004 0)
  (lle-write16 1 #x10006000 18)
  (lle-write16 1 #x10006000 13)
  (check-eq 70 (lle-read32 1 #x1000600C) #x00000B00)
  (lle-write16 1 #x10006000 12)
  (lle-write16 1 #x10006000 13)
  (check-eq 71 (lle-read32 1 #x1000600C) #x00000900)

  ;; FIFO underrun/overrun latch SD_ERR_STAT1 bits 4/5, W0C clear, SWRST clear
  (lle-read16 1 #x10006030)
  (check-eq 72 (lle-read16 1 #x10006036) #x0010)
  (lle-write16 1 #x10006030 #x1234)
  (check-eq 73 (lle-read16 1 #x10006036) #x0030)
  (lle-write16 1 #x10006036 #xFFEF) ; W0C bit 4
  (check-eq 74 (lle-read16 1 #x10006036) #x0020)
  (lle-write16 1 #x100060E0 0)      ; SD_SWRST clears err1
  (check-eq 75 (lle-read16 1 #x10006036) 0)

  ;; Missing SD CMD_TIMEOUT latches SD_ERR_STAT1 bit 6 (#x0040)
  (tmio-sd-set-absent-quiet)
  (lle-write16 1 #x10006000 13)
  (check-eq 76 (lle-read16 1 #x10006036) #x0040)
  (tmio-sd-set-inserted 1)
  nil)

(defun test-aes-legacy-subword-keyslots ()
  (lle-reset)
  ;; Populate slot 0 KeyX (#x10009050..#x5F) using 32-bit, 16-bit, and 8-bit lane writes
  (lle-write32 1 #x10009050 #x01020304)
  (lle-write16 1 #x10009054 #x0708)
  (lle-write16 1 #x10009056 #x0506)
  (lle-write8  1 #x10009058 #x0C)
  (lle-write8  1 #x10009059 #x0B)
  (lle-write8  1 #x1000905A #x0A)
  (lle-write8  1 #x1000905B #x09)
  (lle-write32 1 #x1000905C #x0D0E0F10)
  (check-eq 80 (aes-load-slot-word-be *aes-keyx* 0 0) #x01020304)
  (check-eq 81 (aes-load-slot-word-be *aes-keyx* 0 1) #x05060708)
  (check-eq 82 (aes-load-slot-word-be *aes-keyx* 0 2) #x090A0B0C)
  (check-eq 83 (aes-load-slot-word-be *aes-keyx* 0 3) #x0D0E0F10)

  ;; Reference slot 1 via full 32-bit writes (#x10009080 KeyX, #x10009090 KeyY)
  (lle-write32 1 #x10009080 #x01020304)
  (lle-write32 1 #x10009084 #x05060708)
  (lle-write32 1 #x10009088 #x090A0B0C)
  (lle-write32 1 #x1000908C #x0D0E0F10)
  (lle-write32 1 #x10009090 #x11121314)
  (lle-write32 1 #x10009094 #x15161718)
  (lle-write32 1 #x10009098 #x191A1B1C)
  (lle-write32 1 #x1000909C #x1D1E1F20)

  ;; Sentinel in slot 0 Normal key (#x10009040)
  (lle-write32 1 #x10009040 #xDEADBEEF)
  ;; Write slot 0 KeyY (#x10009060..#x6F), finishing word 3 byte-by-byte
  (lle-write32 1 #x10009060 #x11121314)
  (lle-write32 1 #x10009064 #x15161718)
  (lle-write32 1 #x10009068 #x191A1B1C)
  (lle-write8  1 #x1000906C #x20)
  (lle-write8  1 #x1000906D #x1F)
  (lle-write8  1 #x1000906E #x1E)
  ;; Scramble must NOT fire until word 3 MSB byte (#x1000906F) is written
  (check-eq 84 (aes-load-slot-word-be *aes-keys* 0 0) #xDEADBEEF)
  (lle-write8  1 #x1000906F #x1D)
  ;; Now slot 0 scrambled Normal key must match reference slot 1
  (check-eq 85 (aes-load-slot-word-be *aes-keys* 0 0) (aes-load-slot-word-be *aes-keys* 1 0))
  (check-eq 86 (aes-load-slot-word-be *aes-keys* 0 1) (aes-load-slot-word-be *aes-keys* 1 1))
  (check-eq 87 (aes-load-slot-word-be *aes-keys* 0 2) (aes-load-slot-word-be *aes-keys* 1 2))
  (check-eq 88 (aes-load-slot-word-be *aes-keys* 0 3) (aes-load-slot-word-be *aes-keys* 1 3))

  ;; Direct Normal key subword RMW preserves untouched lanes
  (lle-write32 1 #x10009040 #x11223344)
  (lle-write8  1 #x10009041 #xAA)
  (check-eq 89 (aes-load-slot-word-be *aes-keys* 0 0) #x1122AA44)
  nil)

(defun test-l2c-evcnt-spi76-and-mpcore-dual-timers ()
  (lle-reset)
  ;; Enable New3DS SOCINFO bit 2 so L2C-310 (#x17E10000) is active
  (lle-write32 0 #x10140FFC #x00000005)
  ;; Enable GIC distributor + CPU0 + SPI #x76 (118 -> reg 3 bit 22 = #x00400000)
  (lle-write32 0 #x17E01000 1)
  (lle-write32 0 #x17E00100 1)
  (lle-write32 0 #x17E00104 #xFF)
  (lle-write32 0 #x17E0110C #x00400000)

  ;; Enable L2C INT_MASK bit 0, EV_CFG0 int enable, EV_CTRL enable
  (lle-write32 0 #x17E10214 1)
  (lle-write32 0 #x17E10208 1)
  (lle-write32 0 #x17E10200 1)
  (lle-write32 0 #x17E10210 #xFFFFFFFE)
  (check-eq 90 (lle-read32 0 #x17E1021C) 0)
  (check-eq 91 (logand (lle-read32 0 #x17E0120C) #x00400000) 0)

  ;; Saturate EV_VAL0 to #xFFFFFFFF -> raises ECNTR (bit 0) -> SPI #x76 pending
  (lle-write32 0 #x17E10210 #xFFFFFFFF)
  (check-eq 92 (lle-read32 0 #x17E1021C) 1)
  (check-eq 93 (lle-read32 0 #x17E10218) 1)
  (check-eq 94 (logand (lle-read32 0 #x17E0120C) #x00400000) #x00400000)

  ;; Clear via INT_CLEAR (#x220) -> deasserts SPI #x76
  (lle-write32 0 #x17E10220 1)
  (check-eq 95 (lle-read32 0 #x17E1021C) 0)
  (check-eq 96 (lle-read32 0 #x17E10218) 0)
  (check-eq 97 (logand (lle-read32 0 #x17E0120C) #x00400000) 0)

  ;; MPCore Core 0 vs Core 1 private timer isolation
  (setq *bus-master* 0)
  (lle-write32 0 #x17E00600 10)
  (lle-write32 0 #x17E00608 5) ; ENABLE | IRQ_EN (one-shot)
  (setq *bus-master* 1)
  (lle-write32 0 #x17E00600 100)
  (lle-write32 0 #x17E00608 5)
  (setq *bus-master* 0)
  (check-eq 98  (lle-read32 0 #x17E00600) 10)
  (lle-priv-timer-tick 15)
  (check-eq 99  (lle-read32 0 #x17E0060C) 1) ; Core 0 expired
  (check-eq 100 (lle-read32 0 #x17E00604) 0)
  (setq *bus-master* 1)
  (check-eq 101 (lle-read32 0 #x17E00600) 100)
  (check-eq 102 (lle-read32 0 #x17E0060C) 0) ; Core 1 untouched
  (check-eq 103 (lle-read32 0 #x17E00604) 100)
  (setq *bus-master* 0)
  nil)

(defun main ()
  (setq *fail* 0)
  (test-pdc-timing-and-colors)
  (test-pl330-fault-and-dmakill)
  (test-tmio-state-cmd23-errstat)
  (test-aes-legacy-subword-keyslots)
  (test-l2c-evcnt-spi76-and-mpcore-dual-timers)
  (say 0 "ctr_lle_pdc_pl330_tmio_aes_l2c: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (main) 0)
  (error "ctr_lle_pdc_pl330_tmio_aes_l2c failed"))
