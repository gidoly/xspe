;;;; starlet_lle_batch40.lisp - Wii LLE Batch 40: Hollywood SDHC0/SDHC1 dual-channel
;;;; isolation & multi-block SDMA via Starlet SRAM, OHCI0/OHCI1 interrupt enable/disable
;;;; W1S/W1C & MIE gating, HW_GPIO DIR muxing & INTFLAG W1C, and Starlet CP15 SCTLR.B
;;;; big-endian bus byte-order swap with HW_SRNPROT SRAM mirror switching.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; 1. Hollywood SDHC0/SDHC1 (#x0D070000/#x0D080000): dual-channel isolation, CLOCK_CTRL
;;    bit 0->1 internal clock stable mirror, INT_STATUS_EN/INT_SIGNAL_EN gating, CMD8 R7
;;    echo, RO RESP0/PRESENT_STATE/CAPS/HOST_VER guards, multi-block SDMA roundtrip
;;    (Starlet SRAM -> SD1 -> MEM1), and SW_RESET_ALL wipe & IRQ drop.
;; UNVERIFIED against live Hollywood hardware.
(arm-bus-write32 #x0D070034 #x00000003)
(arm-bus-write32 #x0D070038 #x00000003)
(arm-bus-write32 #x0D07002C #x00000101)
(let ((s0-clk (arm-bus-read32 #x0D07002C)))
  ;; Seed 1024 bytes in Starlet SRAM #x0D400400..#x0D4007FF.
  (dotimes (i 1024)
    (arm-bus-write8 (+ #x0D400400 i) (logand (+ #x30 i) #xFF)))
  ;; SD1: INT_STATUS_EN = CMD_COMPLETE only (bit 0), INT_SIGNAL_EN = 0 (masked).
  (arm-bus-write32 #x0D080034 #x00000001)
  (arm-bus-write32 #x0D080038 #x00000000)
  (arm-bus-write32 #x0D080008 #x000001AA) ; ARGUMENT for CMD8
  (arm-bus-write32 #x0D08000C #x08000000) ; CMD8 SEND_IF_COND
  (let ((cmd8-r0 (arm-bus-read32 #x0D080010))
        (cmd8-st (arm-bus-read32 #x0D080030))
        (cmd8-iq (if (/= (logand (arm-bus-read32 #x0D800038) sys.gc::+hw-irq-sd1+) 0) 1 0)))
    ;; Verify RO guards on RESP0, PRESENT_STATE, CAPS, HOST_VER.
    (arm-bus-write32 #x0D080010 #xDEADBEEF)
    (arm-bus-write32 #x0D080024 #xDEADBEEF)
    (arm-bus-write32 #x0D080040 #xDEADBEEF)
    (arm-bus-write32 #x0D0800FC #xDEADBEEF)
    (let ((ro-ok (if (and (= (arm-bus-read32 #x0D080010) #x000001AA)
                          (= (arm-bus-read32 #x0D080024) #x00000000)
                          (= (arm-bus-read32 #x0D080040) sys.gc::+sdhc-caps+)
                          (= (arm-bus-read32 #x0D0800FC) #x00000000))
                     1 0)))
      ;; Ack CMD_COMPLETE, enable CMD|XFER in both status & signal enable.
      (arm-bus-write32 #x0D080030 #x00000003)
      (arm-bus-write32 #x0D080034 #x00000003)
      (arm-bus-write32 #x0D080038 #x00000003)
      ;; Multi-block SDMA write: 2 x 512 bytes from Starlet SRAM #x0D400400 -> SD1 sector 2.
      (arm-bus-write32 #x0D080000 #x0D400400)
      (arm-bus-write32 #x0D080004 #x00020200)
      (arm-bus-write32 #x0D080008 #x00000002)
      (arm-bus-write32 #x0D08000C #x19200003) ; CMD25, DATA_PRESENT|MULTI_BLK|DMA_EN
      (let ((w-sys (arm-bus-read32 #x0D080000))
            (w-blk (arm-bus-read32 #x0D080004))
            (w-sts (arm-bus-read32 #x0D080030))
            (w-r0  (arm-bus-read32 #x0D080010))
            (w-iq  (if (and (/= (logand (arm-bus-read32 #x0D800030) sys.gc::+hw-irq-sd1+) 0)
                            (/= (logand (arm-bus-read32 #x0D800038) sys.gc::+hw-irq-sd1+) 0))
                       1 0))
            (iso0  (if (= (logand (arm-bus-read32 #x0D800038) sys.gc::+hw-irq-sd0+) 0) 1 0)))
        ;; Multi-block SDMA read back: SD1 sector 2 -> MEM1 #x00012000.
        (arm-bus-write32 #x0D080030 #x00000003)
        (arm-bus-write32 #x0D080000 #x00012000)
        (arm-bus-write32 #x0D080004 #x00020200)
        (arm-bus-write32 #x0D080008 #x00000002)
        (arm-bus-write32 #x0D08000C #x12200013) ; CMD18, DATA_PRESENT|DIR_READ|MULTI_BLK|DMA_EN
        (let ((eq 1))
          (dotimes (i 1024)
            (when (/= (arm-bus-read8 (+ #x00012000 i)) (logand (+ #x30 i) #xFF))
              (setq eq 0)))
          ;; SW_RESET_ALL on SD1 wipes SD1 regs and drops +HW-IRQ-SD1+ without touching SD0.
          (arm-bus-write32 #x0D08002C #x01000000)
          (let ((rst-ok (if (and (= (arm-bus-read32 #x0D080000) 0)
                                 (= (arm-bus-read32 #x0D080030) 0)
                                 (= (arm-bus-read32 #x0D080034) 0)
                                 (= (arm-bus-read32 #x0D080038) 0)
                                 (= (logand (arm-bus-read32 #x0D800038) sys.gc::+hw-irq-sd1+) 0)
                                 (= (arm-bus-read32 #x0D07002C) #x00000103))
                            1 0)))
            (format t "sdhc-dual: s0clk ~8,'0X c8 ~8,'0X/~8,'0X/~D ro ~D w ~8,'0X/~8,'0X/~8,'0X/~8,'0X iq ~D iso ~D eq ~D rst ~D~%"
                    s0-clk cmd8-r0 cmd8-st cmd8-iq ro-ok w-sys w-blk w-sts w-r0 w-iq iso0 eq rst-ok)))))))

;; 2. Hollywood OHCI0/OHCI1 (#x0D050000/#x0D060000): HcInterruptEnable W1S vs
;;    HcInterruptDisable W1C, MIE (bit 31) global gating, and per-channel HCR isolation.
;; UNVERIFIED against live Hollywood hardware.
(setf (aref sys.gc::*hw-ohci-intsts* 0) #x00000004
      (aref sys.gc::*hw-ohci-intsts* 1) #x00000002)
(arm-bus-write32 #x0D050010 #x00000004) ; enable SF, MIE=0
(let ((e0 (arm-bus-read32 #x0D050010))
      (q0 (if (/= (logand (arm-bus-read32 #x0D800038) sys.gc::+hw-irq-ohci0+) 0) 1 0)))
  (arm-bus-write32 #x0D050010 #x80000001) ; W1S MIE + SO
  (let ((e1 (arm-bus-read32 #x0D050010))
        (q1 (if (/= (logand (arm-bus-read32 #x0D800038) sys.gc::+hw-irq-ohci0+) 0) 1 0)))
    (arm-bus-write32 #x0D050014 #x00000001) ; W1C SO only
    (let ((e2 (arm-bus-read32 #x0D050010))
          (q2 (if (/= (logand (arm-bus-read32 #x0D800038) sys.gc::+hw-irq-ohci0+) 0) 1 0)))
      (arm-bus-write32 #x0D050014 #x80000000) ; W1C MIE
      (let ((e3 (arm-bus-read32 #x0D050010))
            (q3 (if (/= (logand (arm-bus-read32 #x0D800038) sys.gc::+hw-irq-ohci0+) 0) 1 0)))
        (arm-bus-write32 #x0D050010 #x80000000) ; re-enable OHCI0 MIE
        (arm-bus-write32 #x0D060010 #x80000002) ; enable OHCI1 MIE + WDH
        (let ((both (if (and (/= (logand (arm-bus-read32 #x0D800038) sys.gc::+hw-irq-ohci0+) 0)
                             (/= (logand (arm-bus-read32 #x0D800038) sys.gc::+hw-irq-ohci1+) 0))
                        1 0)))
          (arm-bus-write32 #x0D060008 #x00000001) ; HCR resets OHCI1 only
          (let ((iso (if (and (= (arm-bus-read32 #x0D060010) 0)
                              (= (arm-bus-read32 #x0D06000C) 0)
                              (= (logand (arm-bus-read32 #x0D800038) sys.gc::+hw-irq-ohci1+) 0)
                              (= (arm-bus-read32 #x0D050010) #x80000004)
                              (/= (logand (arm-bus-read32 #x0D800038) sys.gc::+hw-irq-ohci0+) 0))
                         1 0)))
            (arm-bus-write32 #x0D05000C #x00000004) ; W1C OHCI0 SF
            (let ((q4 (if (/= (logand (arm-bus-read32 #x0D800038) sys.gc::+hw-irq-ohci0+) 0) 1 0)))
              (format t "ohci-irq: e ~8,'0X/~8,'0X/~8,'0X/~8,'0X q ~D/~D/~D/~D/~D/~D iso ~D~%"
                      e0 e1 e2 e3 q0 q1 q2 q3 both q4 iso))))))))

;; 3. Hollywood HW_GPIO (#x0D8000E0..#x0D8000F0): DIR muxing on HW_GPIO_IN and
;;    subword/word W1C on HW_GPIO_INTFLAG.
;; UNVERIFIED against live Hollywood hardware.
(arm-bus-write32 #x0D8000E0 #x00000055) ; OUT
(arm-bus-write32 #x0D8000E8 #x000000AA) ; external input latch
(arm-bus-write32 #x0D8000E4 #x0000000F) ; low nibble out, high nibble in
(let ((in1 (arm-bus-read32 #x0D8000E8)))
  (arm-bus-write32 #x0D8000E4 #x000000F0) ; high nibble out, low nibble in
  (let ((in2 (arm-bus-read32 #x0D8000E8)))
    (setf (aref sys.gc::*hw-gpio* 12) #x0000003C)
    (arm-bus-write8 #x0D8000F0 #x14) ; W1C bits 4 & 2
    (let ((fl1 (arm-bus-read32 #x0D8000F0)))
      (arm-bus-write32 #x0D8000F0 #x28)
      (format t "gpio-dir: in ~8,'0X/~8,'0X flg ~8,'0X/~8,'0X~%"
              in1 in2 fl1 (arm-bus-read32 #x0D8000F0)))))

;; 4. Starlet CP15 SCTLR.B (bit 7) big-endian bus byte-order swap + HW_SRNPROT bit 5
;;    high SRAM mirror selection across 16/32-bit accesses.
;; UNVERIFIED against live Hollywood hardware.
(arm-bus-write32 #x0D80018C #x00001000) ; disable boot0 ROM
(arm-bus-write32 #x0D800060 #x00000000) ; SRNPROT bit 5 = 0 -> high SRAM (offset 10000h)
(arm-bus-write32 #xFFFF0000 #x11223344)
(let ((hi-ok (if (and (= (starlet-sram-read32 #x10000) #x11223344)
                      (= (starlet-sram-read32 #x00000) #x00000000))
                 1 0)))
  (arm-bus-write32 #x0D800060 #x00000020) ; SRNPROT bit 5 = 1 -> low SRAM (offset 00000h)
  (arm-bus-write32 #xFFFF0000 #xAABBCCDD)
  (let ((lo-ok (if (and (= (starlet-sram-read32 #x00000) #xAABBCCDD)
                        (= (starlet-sram-read32 #x10000) #x11223344))
                   1 0)))
    ;; Enable SCTLR.B (bit 7) temporarily to verify BE byte order on MEM1, SRAM, and high mirror.
    (let ((old-sctlr (aref (arm-cp15 *starlet*) +cp15-control+)))
      (setf (aref (arm-cp15 *starlet*) +cp15-control+) (logior old-sctlr #x80))
      (arm-bus-write32 #x00013000 #x12345678)
      (arm-bus-write16 #x0D400900 #xBEEF)
      (arm-bus-write32 #xFFFF0004 #xCAFEBABE)
      (let ((be32 (arm-bus-read32 #x00013000))
            (b0   (arm-bus-read8  #x00013000))
            (b3   (arm-bus-read8  #x00013003))
            (be16 (arm-bus-read16 #x0D400900))
            (sb0  (arm-bus-read8  #x0D400900))
            (behi (arm-bus-read32 #xFFFF0004)))
        (setf (aref (arm-cp15 *starlet*) +cp15-control+) old-sctlr)
        (format t "be-srn: hi ~D lo ~D m32 ~8,'0X b ~2,'0X/~2,'0X s16 ~4,'0X sb0 ~2,'0X mir ~8,'0X/~8,'0X~%"
                hi-ok lo-ok be32 b0 b3 be16 sb0 behi (arm-bus-read32 #xFFFF0004))))))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
