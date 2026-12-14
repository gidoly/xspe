;;;; soc.lisp - tests of the T210's CCPLEX blocks on the bus (src/sys/nx/soc), in the order fusee drives them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; No CPU: physical accesses through SOC-READ32 and SOC-WRITE32 as [AMS]
;;;; fusee_cpu.cpp's SetupCpu and StartCpu make them (the power partitions,
;;;; RAM repair, the reset vector, the resets), and EnableTsc's SysCtr0
;;;; writes. The expected values: the register semantics soc.lisp states,
;;;; worked out by hand (19.2 MHz: 19 200 counts in 1 000 µs).

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defun w32 (pa v) (soc-write32 pa v +all+))

(defun power-on (part)
  (w32 #x7000E430 (logior #x100 part)))

(defun test-cpu-start ()
  (soc-reset)
  (check "at power on, core 0 is held" (soc-cpu-running 0) 0)
  (power-on 0) (power-on 15) (power-on 14)
  (check "PWRGATE_STATUS: CRAIL, C0NC, CE0 on" (soc-read32 #x7000E438) (logior 1 (ash 1 15) (ash 1 14)))
  (check "PWRGATE_TOGGLE: START reads 0" (logand (soc-read32 #x7000E430) #x100) 0)
  (w32 #x60007040 1)
  (check "FLOW RAM_REPAIR: STS done" (soc-read32 #x60007040) 3)
  (w32 #x6000C230 #x40030001)
  (w32 #x6000C234 0)
  (check "SB_AA64_RESET_LOW/HIGH: the reset vector, bit 0 not part of it" (soc-cpu-reset-vector) #x40030000)
  (w32 #x60006454 (ash 1 29))
  (check "NONCPURESET cleared: core 0 still held" (soc-cpu-running 0) 0)
  (w32 #x60006454 (logior 1 (ash 1 16) (ash 1 30) (ash 1 24)))
  (check "CPURESET0, CORERESET0 cleared: core 0 runs, core 1 held" (list (soc-cpu-running 0) (soc-cpu-running 1)) '(1 0))
  (w32 #x60006450 1)
  (check "RST_CPUG_CMPLX_SET CPURESET0: held again" (list (soc-cpu-running 0) (soc-read32 #x60006450))
         '(0 #x9EFEFFFF))
  (w32 #x60006454 2) (w32 #x60006454 (ash 1 17))
  (check "core 1 out of reset without CE1: not running" (soc-cpu-running 1) 0)
  (power-on 9)
  (check "CE1 on: core 1 runs" (soc-cpu-running 1) 1)
  (power-on 9)
  (check "a second toggle of CE1 turns it off" (soc-cpu-running 1) 0)
  ;; Repeated soc-reset resets GPIO and re-attaches I2C PMIC/RTC cleanly
  (w32 #x6000D080 #xF)
  (soc-reset)
  (check "repeated soc-reset clears GPIO config and preserves PMIC/RTC on I2C5"
         (list (soc-read32 #x6000D080) (< (i2c-find (ti2c-bus *i2c5*) #x3C) 255)
               (< (i2c-find (ti2c-bus *i2c5*) #x68) 255))
         '(0 t t)))

(defun test-sysctr ()
  (soc-reset)
  (w32 #x700F0020 19200000)
  (w32 #x700F0008 1000)
  (w32 #x700F000C 2)
  (soc-advance 500)
  (check "disabled: the count holds" (list (soc-read32 #x700F0008) (soc-read32 #x700F000C)) '(1000 2))
  (w32 #x700F0000 3)
  (soc-advance 1000)
  (check "enabled for 1000 us: 19200 counts" (soc-counter) (+ (ash 2 32) 1000 19200))
  (w32 #x700F0000 0)
  (soc-advance 1000)
  (check "disabled again: the count holds" (soc-read32 #x700F0008) 20200)
  (check "CNTFID0 holds the frequency written" (soc-read32 #x700F0020) 19200000))

(defun test-gic-window ()
  (soc-reset)
  (setq *soc-cpu* 2)
  (check "GICD_ITARGETSR0 through the bus: the accessing CPU's bit" (soc-read32 #x5004181C) #x04040404)
  (setq *soc-cpu* 0)
  (w32 #x50042004 #x80)
  (setq *soc-ns* 1)
  (check "GICC_PMR 80h read non-secure: shifted left, 0" (soc-read32 #x50042004) 0)
  (setq *soc-ns* 0)
  (check "GICC_PMR secure" (soc-read32 #x50042004) #x80)
  (check "GICC_IIDR: the GIC-400's" (soc-read32 #x500420FC) #x0202143B))

(defun test-car-plle ()
  (soc-reset)
  (w32 #x600060EC #x1)
  (check "CAR PLLE_MISC: unlocked while PLLE_BASE disabled" (logbitp 11 (soc-read32 #x600060EC)) nil)
  (w32 #x600060E8 #x80000000)
  (check "CAR PLLE_MISC: PLLE_LOCK set when PLLE_BASE enabled" (logbitp 11 (soc-read32 #x600060EC)) t)
  ;; CAR CLK_ENB_L_SET/CLR (#x320/#x324) and PLLC (#x80) lock bit 27
  (w32 #x60006320 #x100)
  (let ((after-set (logbitp 8 (soc-read32 #x60006010))))
    (w32 #x60006324 #x100)
    (check "CAR CLK_ENB_L SET/CLR toggles CLK_OUT_ENB_L"
           (list after-set (logbitp 8 (soc-read32 #x60006010)))
           '(t nil)))
  (w32 #x60006080 (ash 1 30))
  (check "CAR PLLC_BASE enable sets LOCK bit 27" (logbitp 27 (soc-read32 #x60006080)) t))

(defun test-mc-xusb ()
  "MC hotreset status, XUSB PORTSC reset clears without device, XUSB device EP_STCHG tracking"
  (soc-reset)
  (check "MC CLIENT_HOTRESET_STATUS/1 read expected reset masks"
         (list (soc-read32 #x70019204) (soc-read32 #x70019974))
         '(#xE05ECBCF #x39E7))
  ;; XUSB PORTSC port 0 (#x420) and port 1 (#x430) share reset template; WPR/PR clear when CCS=0
  (let ((p0-before (soc-read32 #x70090420))
        (p1-before (soc-read32 #x70090430)))
    (w32 #x70090420 #x80000010)
    (check "XUSB PORTSC port 0..1 template match and WPR/PR clear at once with no device"
           (list (= p0-before p1-before)
                 (logand (soc-read32 #x70090420) #x80000010)
                 (= p1-before (soc-read32 #x70090430)))
           '(t 0 t)))
  ;; XUSB device controller EP_HALT (#x50) toggles EP_STCHG (#x5C)
  (w32 #x700D0050 #xA)
  (check "XUSB device EP_HALT change latches EP_STCHG" (logand (soc-read32 #x700D005C) #xA) #xA))

(defun test-tzram ()
  (soc-reset)
  (w32 #x7C01FFFC #xC0FFEE11)
  (soc-write #x7C010001 1 #xAB)
  (check "TZRAM: memory, not a device page" (list (soc-read32 #x7C01FFFC) (soc-read #x7C010001 1) *soc-unmapped*)
         '(#xC0FFEE11 #xAB 0)))

(defun test-irq-lines ()
  "the SE's interrupt (Exosphère's id 90, SPI 58) at the GIC: pending after a microsecond, gone when cleared"
  (soc-reset)
  (w32 #x7001200C #x10)                       ; INT_ENABLE: OP_DONE
  (w32 #x70012014 #x200C)                     ; CONFIG: RNG to the SRK
  (w32 #x70012304 #x8)                        ; CRYPTO_CONFIG: the random input
  (w32 #x70012008 1)                          ; OPERATION: START
  (check "before the microsecond: not pending" (logbitp 26 (soc-read32 #x50041208)) nil)
  (soc-advance 1)
  (check "GICD_ISPENDR2 bit 26: id 90 pending" (logbitp 26 (soc-read32 #x50041208)) t)
  (w32 #x70012010 #x10)                       ; INT_STATUS: OP_DONE cleared
  (soc-advance 1)
  (check "cleared: the level line low, not pending" (logbitp 26 (soc-read32 #x50041208)) nil))

(defun test-spi4 ()
  "SPI1-4 at 7000_D400h + 200h each ([T210TRM] 2.1), the six-axis sensor on SPI4's chip select 0, its interrupt
   93 (interrupt id 125, [T210TRM] 3.2 Table 9) at the GIC"
  (soc-reset)
  (check "SPI1 and SPI4: FIFO_STATUS at its reset value"
         (list (soc-read32 #x7000D414) (soc-read32 #x7000DA14) *soc-unmapped*) '(#x00400005 #x00400005 0))
  (w32 #x7000DA0C #x20)                       ; TIMING2: CS0 active between packets
  (w32 #x7000DA20 #x20000000)                 ; DMA_CTL: IE_RX
  (w32 #x7000DB08 #x8F)                       ; TX_FIFO: read WHO_AM_I
  (w32 #x7000DB08 0)
  (w32 #x7000DA24 1)                          ; two packets
  (w32 #x7000DA00 #xC0401807)                 ; PIO, master, CS0 by hardware, Tx_EN, Rx_EN, 8 bits
  (check "SPI4: the sensor's WHO_AM_I (69h) in the RX FIFO" (list (soc-read32 #x7000DB88) (soc-read32 #x7000DB88))
         '(#xFF #x69))
  (soc-advance 1)
  (check "GICD_ISPENDR3 bit 29: id 125 pending" (logbitp 29 (soc-read32 #x5004120C)) t)
  (w32 #x7000DA10 #x40FF0000)                 ; RDY cleared
  (soc-advance 1)
  (check "RDY cleared: not pending" (logbitp 29 (soc-read32 #x5004120C)) nil))

(defun test-smmu-clients ()
  "the SE and SDMMC1 as the MC's SMMU clients (MC at 7001_9000h): ASID 5's directory at 8010_0000h, its entry 200h
   a table at 8010_1000h whose entry 3 maps 8000_3000h to 8023_4000h; SE_ASID (ABCh) and SDMMC1A_ASID (A94h) ASID 5"
  (soc-reset)
  (dev-dma-write32 (+ #x80100000 (* 4 #x200)) (logior #xF0000000 (ash #x80101000 -12)))
  (dev-dma-write32 (+ #x80101000 (* 4 3)) (logior #xE0000000 (ash #x80234000 -12)))
  (w32 #x7001901C 5)
  (w32 #x70019020 (logior #xE0000000 (ash #x80100000 -12)))
  (w32 #x70019ABC (logior #x80000000 5))
  (w32 #x70019A94 (logior #x80000000 #x05050505))
  (check "smmu off: the SE's address physical" (dev.soc.tegra:tse-iova *se* #x80003010) #x80003010)
  (w32 #x70019010 1)
  (check "the SE's linked list address translated (spl's device space)" (dev.soc.tegra:tse-iova *se* #x80003010) #x80234010)
  (check "the SE's address below DRAM (TZRAM) as it is" (dev.soc.tegra:tse-iova *se* #x7C010040) #x7C010040)
  (check "SDMMC1's DMA address translated" (sdhci-iova *sdmmc1* #x80003010) #x80234010)
  (check "SDMMC2 (its ASID register clear) not translated" (sdhci-iova *sdmmc2* #x80003010) #x80003010))

(defun keys-file (name text)
  "the keys file TEXT as the host file NAME -> its name's flat address"
  (let ((ea (stage-alloc 64)))
    (ref-host-file-put name (map 'list #'char-code text))
    (loop for ch across name for k from 0 do (mem-write 8 (+ ea k) (char-code ch)))
    ea))

(defun test-sbk ()
  "key slot 14 (the SBK) from --keys' secure_boot_key, zeros without one"
  (soc-reset)
  (let ((nl (string #\Newline)))
    (nx-load-keys (keys-file "/test/a.keys" (concatenate 'string "secure_boot_key = 000102030405060708090a0b0c0d0e0f" nl)) 12)
    (check "secure_boot_key: slot 14's words" (loop for i below 4 collect (aref (tse-keys *se*) (+ (* 16 14) i)))
           '(#x03020100 #x07060504 #x0B0A0908 #x0F0E0D0C))
    (nx-load-keys (keys-file "/test/b.keys" (concatenate 'string "tsec_key = 000102030405060708090a0b0c0d0e0f" nl)) 12)
    (check "no secure_boot_key: slot 14 zeros" (loop for i below 4 collect (aref (tse-keys *se*) (+ (* 16 14) i)))
           '(0 0 0 0))))

(defun test-uartd-bt ()
  "UART-A to E at 7000_6000h + 0, 40h, 200h, 300h, 400h ([T210TRM] 2.1); the Bluetooth controller on UART-D, its
   reset on PH4 as Horizon's Bus sysmodule drives it (the masked CNF, OE and OUT registers of port H), its
   interrupt 90 (interrupt id 122, [T210TRM] 3.2 Table 9) at the GIC"
  (soc-reset)
  (check "UART-A and UART-D: LSR 260h, IIR 1 at reset" (list (soc-read32 #x70006014) (soc-read32 #x70006314)
                                                             (soc-read32 #x70006308) *soc-unmapped*)
         '(#x260 #x260 1 0))
  (check "PH4 low at reset: the controller held, its RTS down: UART-D's MSR CTS 0" (logand (soc-read32 #x70006318) #x10) 0)
  (w32 #x6000D18C #x1010)                     ; CNF: PH4 a GPIO
  (w32 #x6000D19C #x1010)                     ; OE: driven
  (w32 #x6000D1AC #x1000)                     ; OUT: low
  (w32 #x6000D1AC #x1010)                     ; OUT: high, the reset released
  (check "PH4 high: CTS up, its change seen (DCTS)" (logand (soc-read32 #x70006318) #x11) #x11)
  ;; Bus's OpenPort on UART-D
  (dolist (a '((#x0C #x80) (#x00 1) (#x04 0) (#x0C 3) (#x10 #x60) (#x08 #x4F) (#x20 0) (#x04 #x31)))
    (w32 (+ #x70006300 (car a)) (cadr a)))
  (dolist (b '(1 3 #x0C 0)) (w32 #x70006300 b))     ; HCI_Reset
  (check "the answer at the RX trigger: IIR 44h" (soc-read32 #x70006308) #x44)
  (soc-advance 1)
  (check "GICD_ISPENDR3 bit 26: id 122 pending" (logbitp 26 (soc-read32 #x5004120C)) t)
  (check "HCI_Reset's Command Complete read from RBR" (loop repeat 7 collect (soc-read32 #x70006300))
         '(4 #x0E 4 1 3 #x0C 0))
  (soc-advance 1)
  (check "the FIFO read: the line low, not pending" (logbitp 26 (soc-read32 #x5004120C)) nil)
  (dolist (b '(#x4F #x4B #x0A)) (w32 #x70006000 b)))  ; "OK" on UART-A's console

(defun test-apbdma-uartd ()
  "Bus's HCI_Reset by the APB DMA (6002_0000h): channel 0, memory to UART-D's THR a byte at a time, paced by
   UART-D's request (19), once, its interrupt to the CPU; channel 0's line 104 (interrupt id 136, [FREEBSDDT]).
   The registers' reset values from [T210TRM] 21.2.6; the SMMU off: the memory address physical"
  (soc-reset)
  (check "AHB_SEQ 26000000h, APB_SEQ 20010000h at reset" (list (soc-read32 #x60021014) (soc-read32 #x6002101C))
         '(#x26000000 #x20010000))
  (w32 #x6000D18C #x1010) (w32 #x6000D19C #x1010) (w32 #x6000D1AC #x1010)
  (dolist (a '((#x0C #x80) (#x00 1) (#x04 0) (#x0C 3) (#x10 #x60) (#x08 #x4F) (#x20 0) (#x04 #x31)))
    (w32 (+ #x70006300 (car a)) (cadr a)))
  (dev-dma-write32 #x80000000 #x000C0301)          ; 01 03 0C 00
  (w32 #x60020000 #x80000000)                      ; GEN
  (w32 #x60020020 #xFFFFFFFF)                      ; IRQ_MASK_SET
  (w32 #x60021000 #x58330000)                      ; IE_EOC, DIR, ONCE, FLOW, REQ_SEL 19
  (w32 #x60021014 #xA4000000) (w32 #x60021010 #x80000000) (w32 #x6002101C #x00010000)
  (w32 #x60021018 #x70006300) (w32 #x60021020 0)
  (w32 #x60021000 #xD8330000)                      ; ENB
  (check "the block moved: ENB cleared (ONCE), STA ISE_EOC, 4 bytes moved, no channel busy"
         (list (soc-read32 #x60021000) (soc-read32 #x60021004) (soc-read32 #x60021008) (soc-read32 #x60020004))
         '(#x58330000 #x40000000 4 0))
  (check "IRQ_STA_CPU: channel 0" (soc-read32 #x60020014) 1)
  (soc-advance 1)
  (check "GICD_ISPENDR4 bit 8: id 136 pending" (logbitp 8 (soc-read32 #x50041210)) t)
  (check "HCI_Reset reached the controller: its Command Complete in UART-D's RX FIFO"
         (loop repeat 7 collect (soc-read32 #x70006300)) '(4 #x0E 4 1 3 #x0C 0))
  (w32 #x60021004 #x40000000)
  (soc-advance 1)
  (check "ISE_EOC written 1: cleared, the line low" (list (soc-read32 #x60021004) (logbitp 8 (soc-read32 #x50041210)))
         '(0 nil))
  ;; device to memory: channel 1 takes the answer to a second HCI_Reset, 4 bytes at UART-D's RX trigger
  (w32 #x60021040 #x40330000)                      ; IE_EOC, FLOW, REQ_SEL 19, device to memory, many blocks
  (w32 #x60021054 #xA4000000) (w32 #x60021050 #x80001000) (w32 #x6002105C #x00010000)
  (w32 #x60021058 #x70006300) (w32 #x60021060 0)
  (w32 #x60021040 #xC0330000)
  (dolist (b '(1 3 #x0C 0)) (w32 #x70006300 b))
  (soc-advance 1)
  (check "the first 4 bytes in memory, the block again (not ONCE): ENB kept; STA BSY, ISE_EOC, PING_PONG_STA"
         (list (dev-dma-read32 #x80001000) (soc-read32 #x60021040) (soc-read32 #x60021044))
         '(#x01040E04 #xC0330000 #xD0000000))
  (w32 #x6002104C #x80000000)
  (check "CSRE's CHANNEL_PAUSE: STA CHANNEL_PAUSE, no burst in progress (DMA_ACTIVITY 0)" (soc-read32 #x60021044)
         #xD4000000)
  (check "3 bytes below the trigger: left in the FIFO for PIO" (loop repeat 3 collect (soc-read32 #x70006300))
         '(3 #x0C 0)))

(defun test-se-modes ()
  "Tegra SE AES-192 ECB encrypt/decrypt (FIPS-197 Appendix C.2) and SHA-224 (FIPS 180-4)"
  (soc-reset)
  ;; Load 192-bit key 00010203..17 into slot 0
  (let ((kwords '(#x03020100 #x07060504 #x0B0A0908 #x0F0E0D0C #x13121110 #x17161514)))
    (loop for kw in kwords for w from 0 do
      (w32 #x7001231C w)
      (w32 #x70012320 kw)))
  ;; Input linked list at 0x8000_0000 (16 bytes), output linked list at 0x8000_0100
  (dev-dma-write32 #x80000000 0)
  (dev-dma-write32 #x80000004 #x80000200)
  (dev-dma-write32 #x80000008 16)
  (dev-dma-write32 #x80000100 0)
  (dev-dma-write32 #x80000104 #x80000300)
  (dev-dma-write32 #x80000108 16)
  (dev-dma-write32 #x80000200 #x33221100)
  (dev-dma-write32 #x80000204 #x77665544)
  (dev-dma-write32 #x80000208 #xBBAA9988)
  (dev-dma-write32 #x8000020C #xFFEEDDCC)
  ;; CONFIG: enc_mode=1 (192-bit, bits 31:24), enc_alg=1 (AES, bits 15:12), dst=0 (memory)
  (w32 #x70012014 (logior (ash 1 24) (ash 1 12)))
  ;; CRYPTO_CONFIG: slot 0, enc=1 (bit 8)
  (w32 #x70012304 (ash 1 8))
  (w32 #x70012318 0)
  (w32 #x70012018 #x80000000)
  (w32 #x70012024 #x80000100)
  (w32 #x70012008 1)
  (check "SE AES-192 ECB encrypt matches FIPS-197 C.2"
         (list (dev-dma-read32 #x80000300) (dev-dma-read32 #x80000304)
               (dev-dma-read32 #x80000308) (dev-dma-read32 #x8000030C))
         '(#xA47CA9DD #xE0DF4C86 #xA070AF6E #x91710DEC))
  ;; Decrypt back
  (dev-dma-write32 #x80000004 #x80000300)
  (dev-dma-write32 #x80000104 #x80000400)
  (w32 #x70012014 (logior (ash 1 16) (ash 1 8)))
  (w32 #x70012304 0)
  (w32 #x70012008 1)
  (check "SE AES-192 ECB decrypt recovers plaintext"
         (list (dev-dma-read32 #x80000400) (dev-dma-read32 #x80000404)
               (dev-dma-read32 #x80000408) (dev-dma-read32 #x8000040C))
         '(#x33221100 #x77665544 #xBBAA9988 #xFFEEDDCC))
  ;; SHA-224 of "abc" (3 bytes = 24 bits)
  (dev-dma-write32 #x80000000 0)
  (dev-dma-write32 #x80000004 #x80000200)
  (dev-dma-write32 #x80000008 3)
  (dev-dma-write32 #x80000200 #x00636261)
  (w32 #x70012014 (logior (ash 4 24) (ash 3 12) (ash 1 2)))
  (w32 #x70012200 1)
  (w32 #x70012204 24) (w32 #x70012208 0)
  (w32 #x70012214 24) (w32 #x70012218 0)
  (w32 #x70012018 #x80000000)
  (w32 #x70012008 1)
  (check "SE SHA-224(\"abc\") matches FIPS 180-4"
         (loop for i below 8 collect (soc-read32 (+ #x70012030 (* 4 i))))
         '(#x23097D22 #x3405D822 #x8642A477 #xBDA255B3 #x2AADBCE4 #xBDA0B3F7 #xE36C9DA7 0)))

(test-cpu-start)
(test-irq-lines)
(test-spi4)
(test-uartd-bt)
(test-apbdma-uartd)
(test-smmu-clients)
(test-sbk)
(test-tzram)
(test-sysctr)
(test-gic-window)
(test-car-plle)
(test-mc-xusb)
(test-se-modes)
(format t "nx_soc: all passed~%")
