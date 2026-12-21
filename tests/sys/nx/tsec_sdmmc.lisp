;;;; tsec_sdmmc.lisp - tests of T210 CAR (6000_6000h), SDMMC1 (700B_0000h), TSEC (5450_0000h), and XUSB (7009_0000h).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +car+ #x60006000)
(defconstant +sdmmc1+ #x700B0000)
(defconstant +tsec+ #x54500000)
(defconstant +xusb-xhci+ #x70090000)
(defconstant +xusb-hipfs+ #x70099000)
(defconstant +xusb-padctl+ #x7009F000)
(defconstant +gicd-ispendr1+ #x50041204)

(defun w32 (pa v) (soc-write32 pa v +all+))

(defun test-car ()
  (soc-reset)
  ;; PLLC_BASE (#x80): enabling bit 30 asserts LOCK (bit 27); disabling clears LOCK
  (w32 (+ +car+ #x80) (ash 1 30))
  (check "CAR PLLC_BASE ENABLE sets LOCK bit 27"
         (list (ldb (byte 1 30) (soc-read32 (+ +car+ #x80)))
               (ldb (byte 1 27) (soc-read32 (+ +car+ #x80))))
         '(1 1))
  (w32 (+ +car+ #x80) 0)
  (check "CAR PLLC_BASE disable clears LOCK bit 27"
         (ldb (byte 1 27) (soc-read32 (+ +car+ #x80)))
         0)
  ;; CLK_ENB_L_SET (#x320) / CLK_ENB_L_CLR (#x324) alias to CLK_OUT_ENB_L (#x010)
  (w32 (+ +car+ #x320) #x00000005)
  (w32 (+ +car+ #x320) #x00000010)
  (check "CAR CLK_ENB_L_SET sets bits without clobbering existing bits"
         (soc-read32 (+ +car+ #x010))
         #x00000015)
  (w32 (+ +car+ #x324) #x00000004)
  (check "CAR CLK_ENB_L_CLR clears only specified bits and SET aliases readback"
         (list (soc-read32 (+ +car+ #x010))
               (soc-read32 (+ +car+ #x320)))
         '(#x00000011 #x00000011))
  (check "CAR test unmapped count is 0" *soc-unmapped* 0))

(defun test-sdmmc1 ()
  (soc-reset)
  (check "SDMMC1 CAPABILITIES and HOST_VERSION non-zero at reset"
         (list (soc-read32 (+ +sdmmc1+ #x40))
               (soc-read32 (+ +sdmmc1+ #xFC)))
         '(#x376CD08C #x03030000))
  ;; INTERNAL_CLOCK_EN (bit 0) -> INTERNAL_CLOCK_STABLE (bit 1)
  (w32 (+ +sdmmc1+ #x2C) #x00000001)
  (check "SDMMC1 INTERNAL_CLOCK_EN sets INTERNAL_CLOCK_STABLE"
         (list (ldb (byte 1 0) (soc-read32 (+ +sdmmc1+ #x2C)))
               (ldb (byte 1 1) (soc-read32 (+ +sdmmc1+ #x2C))))
         '(1 1))
  ;; SW_RESET_ALL (bit 24 of #x2C) self-clears and preserves CAPABILITIES/HOST_VERSION
  (w32 (+ +sdmmc1+ #x2C) #x01000000)
  (check "SDMMC1 SW_RESET_ALL self-clears and preserves CAPABILITIES"
         (list (ldb (byte 1 24) (soc-read32 (+ +sdmmc1+ #x2C)))
               (soc-read32 (+ +sdmmc1+ #x40)))
         '(0 #x376CD08C))
  ;; Enable CMD_COMPLETE (bit 0), ERR_INT (bit 15), and CMD_TIMEOUT (bit 16)
  (w32 (+ +sdmmc1+ #x34) #x00018001)
  (w32 (+ +sdmmc1+ #x38) #x00018001)
  ;; Issuing a command without power/clock raises CMD_TIMEOUT + ERR_INT -> GIC SPI 14 & LIC bank 0 bit 14
  (w32 (+ +sdmmc1+ #x0C) #x00000000)
  (soc-irqs)
  (check "SDMMC1 IRQ asserts GIC SPI 14 (IRQ 46) and LIC bank 0 bit 14"
         (list (ldb (byte 1 16) (soc-read32 (+ +sdmmc1+ #x30)))
               (ldb (byte 1 15) (soc-read32 (+ +sdmmc1+ #x30)))
               (ldb (byte 1 14) (soc-read32 +gicd-ispendr1+))
               (ldb (byte 1 14) (aref *lic-isr* 0)))
         '(1 1 1 1))
  ;; W1C clear CMD_TIMEOUT deasserts ERR_INT, GIC SPI 14, and LIC bank 0 bit 14
  (w32 (+ +sdmmc1+ #x30) #x00010000)
  (soc-irqs)
  (check "SDMMC1 W1C clears IRQ, GIC SPI 14, and LIC bank 0 bit 14"
         (list (ldb (byte 1 16) (soc-read32 (+ +sdmmc1+ #x30)))
               (ldb (byte 1 15) (soc-read32 (+ +sdmmc1+ #x30)))
               (ldb (byte 1 14) (soc-read32 +gicd-ispendr1+))
               (ldb (byte 1 14) (aref *lic-isr* 0)))
         '(0 0 0 0))
  (check "SDMMC1 test unmapped count is 0" *soc-unmapped* 0))

(defun test-tsec ()
  (soc-reset)
  (w32 (+ +tsec+ #x1040) #xCAFEBABE)
  (w32 (+ +tsec+ #x1044) #x12345678)
  (check "TSEC MAILBOX0/1 read back written values"
         (list (soc-read32 (+ +tsec+ #x1040))
               (soc-read32 (+ +tsec+ #x1044)))
         '(#xCAFEBABE #x12345678))
  (check "TSEC FALCON_IDLESTATE is 0 and DMATRFCMD IDLE bit is 1"
         (list (soc-read32 (+ +tsec+ #x104C))
               (ldb (byte 1 1) (soc-read32 (+ +tsec+ #x1118))))
         '(0 1))
  (w32 (+ +tsec+ #x1010) #x00000010)
  (w32 (+ +tsec+ #x1000) #x00000010)
  (check "TSEC IRQMSET/IRQSSET assert dev-irq"
         (list (soc-read32 (+ +tsec+ #x1008))
               (soc-read32 (+ +tsec+ #x1018))
               (dev-irq *tsec*))
         '(#x10 #x10 1))
  (w32 (+ +tsec+ #x1004) #x00000010)
  (check "TSEC IRQSCLR clears IRQSTAT and dev-irq"
         (list (soc-read32 (+ +tsec+ #x1008))
               (dev-irq *tsec*))
         '(0 0))
  (check "TSEC test unmapped count is 0" *soc-unmapped* 0))

(defun test-xusb ()
  (soc-reset)
  ;; Host IPFS CONFIGURATION (#x180) reports idle bits (18, 17, 11, 10, 9 -> #x60E00)
  (check "XUSB host IPFS CONFIGURATION reports idle bits"
         (logand (soc-read32 (+ +xusb-hipfs+ #x180)) #x60E00)
         #x60E00)
  ;; PADCTL UPHY_PLL_P0_CTL_1 (#x360): ENABLE (bit 3) drives LOCKDET_STATUS (bit 15)
  (w32 (+ +xusb-padctl+ #x360) (ash 1 3))
  (check "XUSB PADCTL UPHY PLL P0 LOCKDET follows ENABLE"
         (list (ldb (byte 1 3) (soc-read32 (+ +xusb-padctl+ #x360)))
               (ldb (byte 1 15) (soc-read32 (+ +xusb-padctl+ #x360))))
         '(1 1))
  ;; xHCI USBCMD.HCRST (bit 1 of #x20) completes immediately and sets USBSTS=#x801, PAGESIZE=1
  (w32 (+ +xusb-xhci+ #x20) #x00000002)
  (check "XUSB xHCI HCRST self-clears and resets USBSTS/PAGESIZE"
         (list (soc-read32 (+ +xusb-xhci+ #x20))
               (soc-read32 (+ +xusb-xhci+ #x24))
               (soc-read32 (+ +xusb-xhci+ #x28)))
         '(0 #x801 1))
  (check "XUSB test unmapped count is 0" *soc-unmapped* 0))

(test-car)
(test-sdmmc1)
(test-tsec)
(test-xusb)
(format t "nx_tsec_sdmmc: all passed~%")
