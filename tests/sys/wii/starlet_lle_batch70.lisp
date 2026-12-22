;;;; starlet_lle_batch70.lisp - Wii LLE Batch 70: Hollywood GPIOB edge/level IRQ
;;;; & W1C re-assertion, 93C56 SEEPROM bit-bang write-protect/erase, USB EHCI/OHCI0
;;;; RO/W1C/reset & level IRQ, HW_TIMER/HW_ALARM 32-bit wrap-around, OTP/BOOT0/DDR
;;;; sticky guards, and NAND ReadID/Status/Program-AND/ECC-Read/Erase lifecycle.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

;; UNVERIFIED against live Hollywood silicon timing and register edge behavior.
(gc-reset)
(starlet-reset)
(arm-bus-write32 #x0D000030 #xFFFFFFFF)
(arm-bus-write32 #x0D000038 #xFFFFFFFF)

;; 1. GPIOB RO IN guard, external pin drive, edge/level IRQ, W1C re-assertion,
;;    and 93C56 SEEPROM bit-bang (EWEN, WRITE, EWDS, blocked WRITE, ERASE).
(arm-bus-write32 #x0D0000C4 #x0000000F) ; pins 0..3 out, 4..31 in
(arm-bus-write32 #x0D0000C0 #x0000000A) ; OUT = 0Ah
(arm-bus-write32 #x0D0000C8 #xFFFFFFFF) ; HW_GPIOB_IN is RO (must be ignored)
(let ((in0 (arm-bus-read32 #x0D0000C8)))
  (sys.gc::hw-gpiob-drive #x000000F0 #x00000050)
  (let ((in1 (arm-bus-read32 #x0D0000C8)))
    (arm-bus-write32 #x0D0000CC #x00000020) ; INTLVL: pin 5 high
    (arm-bus-write32 #x0D0000D4 #x00000020) ; INTMASK: pin 5
    (sys.gc::hw-gpiob-drive #x00000020 #x00000020)
    (let ((fl0 (arm-bus-read32 #x0D0000D0))
          (pi0 (if (/= (logand sys.gc::*hw-ppc-irq-flag* sys.gc::+hw-irq-gpio+) 0) 1 0))
          (ai0 (if (/= (logand sys.gc::*hw-arm-irq-flag* sys.gc::+hw-irq-gpio+) 0) 1 0)))
      ;; W1C both IRQ flags while INTFLAG remains active -> level re-assertion.
      (arm-bus-write32 #x0D000030 sys.gc::+hw-irq-gpio+)
      (arm-bus-write32 #x0D000038 sys.gc::+hw-irq-gpio+)
      (let ((pi1 (if (/= (logand sys.gc::*hw-ppc-irq-flag* sys.gc::+hw-irq-gpio+) 0) 1 0))
            (ai1 (if (/= (logand sys.gc::*hw-arm-irq-flag* sys.gc::+hw-irq-gpio+) 0) 1 0)))
        (arm-bus-write32 #x0D0000D0 #x00000020) ; W1C INTFLAG
        (let ((fl2 (arm-bus-read32 #x0D0000D0))
              (pi2 (if (/= (logand sys.gc::*hw-ppc-irq-flag* sys.gc::+hw-irq-gpio+) 0) 1 0))
              (ai2 (if (/= (logand sys.gc::*hw-arm-irq-flag* sys.gc::+hw-irq-gpio+) 0) 1 0))
              (w1 0)
              (w2 0)
              (w3 0))
          ;; 93C56 SEEPROM bit-bang over HW_GPIO_OUT (0D0000E0h) / HW_GPIO_IN (0D0000E8h).
          (arm-bus-write32 #x0D0000E4 #x00001C00) ; CS/CLK/MOSI out, MISO in
          ;; EWEN (260h)
          (arm-bus-write32 #x0D0000E0 0)
          (dotimes (b 10)
            (let ((base (if (/= (logand (ash #x260 (- b 9)) 1) 0) #x1400 #x0400)))
              (arm-bus-write32 #x0D0000E0 base)
              (arm-bus-write32 #x0D0000E0 (logior base #x0800))))
          ;; WRITE[5] (285h) = BEEFh
          (arm-bus-write32 #x0D0000E0 0)
          (dotimes (b 10)
            (let ((base (if (/= (logand (ash #x285 (- b 9)) 1) 0) #x1400 #x0400)))
              (arm-bus-write32 #x0D0000E0 base)
              (arm-bus-write32 #x0D0000E0 (logior base #x0800))))
          (dotimes (b 16)
            (let ((base (if (/= (logand (ash #xBEEF (- b 15)) 1) 0) #x1400 #x0400)))
              (arm-bus-write32 #x0D0000E0 base)
              (arm-bus-write32 #x0D0000E0 (logior base #x0800))))
          ;; READ[5] (305h) -> w1
          (arm-bus-write32 #x0D0000E0 0)
          (dotimes (b 10)
            (let ((base (if (/= (logand (ash #x305 (- b 9)) 1) 0) #x1400 #x0400)))
              (arm-bus-write32 #x0D0000E0 base)
              (arm-bus-write32 #x0D0000E0 (logior base #x0800))))
          (dotimes (b 16)
            (arm-bus-write32 #x0D0000E0 #x0400)
            (arm-bus-write32 #x0D0000E0 #x0C00)
            (setq w1 (logior (ash w1 1)
                             (if (/= (logand (arm-bus-read32 #x0D0000E8) #x2000) 0) 1 0))))
          ;; EWDS (200h) -> blocked WRITE[5] = 1234h -> READ[5] -> w2 (must stay BEEFh)
          (arm-bus-write32 #x0D0000E0 0)
          (dotimes (b 10)
            (let ((base (if (/= (logand (ash #x200 (- b 9)) 1) 0) #x1400 #x0400)))
              (arm-bus-write32 #x0D0000E0 base)
              (arm-bus-write32 #x0D0000E0 (logior base #x0800))))
          (arm-bus-write32 #x0D0000E0 0)
          (dotimes (b 10)
            (let ((base (if (/= (logand (ash #x285 (- b 9)) 1) 0) #x1400 #x0400)))
              (arm-bus-write32 #x0D0000E0 base)
              (arm-bus-write32 #x0D0000E0 (logior base #x0800))))
          (dotimes (b 16)
            (let ((base (if (/= (logand (ash #x1234 (- b 15)) 1) 0) #x1400 #x0400)))
              (arm-bus-write32 #x0D0000E0 base)
              (arm-bus-write32 #x0D0000E0 (logior base #x0800))))
          (arm-bus-write32 #x0D0000E0 0)
          (dotimes (b 10)
            (let ((base (if (/= (logand (ash #x305 (- b 9)) 1) 0) #x1400 #x0400)))
              (arm-bus-write32 #x0D0000E0 base)
              (arm-bus-write32 #x0D0000E0 (logior base #x0800))))
          (dotimes (b 16)
            (arm-bus-write32 #x0D0000E0 #x0400)
            (arm-bus-write32 #x0D0000E0 #x0C00)
            (setq w2 (logior (ash w2 1)
                             (if (/= (logand (arm-bus-read32 #x0D0000E8) #x2000) 0) 1 0))))
          ;; EWEN (260h) -> ERASE[5] (385h) -> READ[5] -> w3 (must be FFFFh)
          (arm-bus-write32 #x0D0000E0 0)
          (dotimes (b 10)
            (let ((base (if (/= (logand (ash #x260 (- b 9)) 1) 0) #x1400 #x0400)))
              (arm-bus-write32 #x0D0000E0 base)
              (arm-bus-write32 #x0D0000E0 (logior base #x0800))))
          (arm-bus-write32 #x0D0000E0 0)
          (dotimes (b 10)
            (let ((base (if (/= (logand (ash #x385 (- b 9)) 1) 0) #x1400 #x0400)))
              (arm-bus-write32 #x0D0000E0 base)
              (arm-bus-write32 #x0D0000E0 (logior base #x0800))))
          (arm-bus-write32 #x0D0000E0 0)
          (dotimes (b 10)
            (let ((base (if (/= (logand (ash #x305 (- b 9)) 1) 0) #x1400 #x0400)))
              (arm-bus-write32 #x0D0000E0 base)
              (arm-bus-write32 #x0D0000E0 (logior base #x0800))))
          (dotimes (b 16)
            (arm-bus-write32 #x0D0000E0 #x0400)
            (arm-bus-write32 #x0D0000E0 #x0C00)
            (setq w3 (logior (ash w3 1)
                             (if (/= (logand (arm-bus-read32 #x0D0000E8) #x2000) 0) 1 0))))
          (arm-bus-write32 #x0D0000E0 0)
          (format t "gpio-eep: in ~X/~X fl ~X/~X irq ~D/~D->~D/~D->~D/~D eep ~4,'0X/~4,'0X/~4,'0X~%"
                  in0 in1 fl0 fl2 pi0 ai0 pi1 ai1 pi2 ai2 w1 w2 w3))))))

;; 2. USB EHCI + OHCI0 RO capability guards, W1C status/ports, level IRQ, HCRESET/HCR.
(arm-bus-write32 #x0D040000 #xDEADBEEF)
(arm-bus-write32 #x0D040004 #xDEADBEEF)
(arm-bus-write32 #x0D040008 #xDEADBEEF)
(let ((ecap0 (arm-bus-read32 #x0D040000))
      (ecap1 (arm-bus-read32 #x0D040004))
      (ecap2 (arm-bus-read32 #x0D040008)))
  (setq sys.gc::*hw-ehci-sts* #x01)
  (arm-bus-write32 #x0D040018 #x01) ; USBINTR bit 0
  (let ((ests0 (arm-bus-read32 #x0D040014)) ; HCHalted (1000h) | USBINT (1h)
        (ei0 (if (and (/= (logand sys.gc::*hw-ppc-irq-flag* sys.gc::+hw-irq-ehci+) 0)
                      (/= (logand sys.gc::*hw-arm-irq-flag* sys.gc::+hw-irq-ehci+) 0))
                 1 0)))
    (arm-bus-write32 #x0D000030 sys.gc::+hw-irq-ehci+)
    (arm-bus-write32 #x0D000038 sys.gc::+hw-irq-ehci+)
    (let ((ei1 (if (and (/= (logand sys.gc::*hw-ppc-irq-flag* sys.gc::+hw-irq-ehci+) 0)
                        (/= (logand sys.gc::*hw-arm-irq-flag* sys.gc::+hw-irq-ehci+) 0))
                   1 0)))
      (arm-bus-write32 #x0D040010 #x01) ; RS = 1 -> clears HCHalted
      (let ((ests1 (arm-bus-read32 #x0D040014)))
        (arm-bus-write32 #x0D040054 #x0000002B) ; CCS|CSC|PEC|OCC
        (arm-bus-write32 #x0D040054 #x00000003) ; keep CCS, W1C CSC
        (let ((psc (arm-bus-read32 #x0D040054)))
          (arm-bus-write32 #x0D040010 #x02) ; HCRESET self-clears
          (let ((ecmd (arm-bus-read32 #x0D040010))
                (eint (arm-bus-read32 #x0D040018))
                (epsc (arm-bus-read32 #x0D040054))
                (ei2 (if (or (/= (logand sys.gc::*hw-ppc-irq-flag* sys.gc::+hw-irq-ehci+) 0)
                             (/= (logand sys.gc::*hw-arm-irq-flag* sys.gc::+hw-irq-ehci+) 0))
                         1 0)))
            ;; OHCI0 RO caps, HcRhStatus DRWE/CRWE, HcInterruptEnable/Disable, HCR.
            (arm-bus-write32 #x0D050000 #xDEADBEEF)
            (arm-bus-write32 #x0D050048 #xDEADBEEF)
            (let ((orev (arm-bus-read32 #x0D050000))
                  (oda (arm-bus-read32 #x0D050048)))
              (arm-bus-write32 #x0D050050 #x00008000) ; DRWE = 1
              (let ((ors0 (arm-bus-read32 #x0D050050)))
                (arm-bus-write32 #x0D050050 #x80000000) ; CRWE clears DRWE
                (let ((ors1 (arm-bus-read32 #x0D050050)))
                  (arm-bus-write32 #x0D050010 #x80000001) ; W1S MIE | SO
                  (arm-bus-write32 #x0D050014 #x00000001) ; W1C SO
                  (let ((oie (arm-bus-read32 #x0D050010)))
                    (arm-bus-write32 #x0D050008 #x00000001) ; HCR
                    (let ((ocmd (arm-bus-read32 #x0D050008))
                          (oie2 (arm-bus-read32 #x0D050010)))
                      (format t "usb: e ~8,'0X/~X/~X st ~X/~X iq ~D->~D->~D p ~X rst ~X/~X/~X o ~X/~X rs ~X/~X ie ~8,'0X/~X cmd ~X~%"
                              ecap0 ecap1 ecap2 ests0 ests1 ei0 ei1 ei2 psc
                              ecmd eint epsc orev oda ors0 ors1 oie oie2 ocmd))))))))))))

;; 3. HW_TIMER/HW_ALARM 32-bit wrap-around, OTP RO, BOOT0 sticky-1, DDR ready bits.
(arm-bus-write32 #x0D000030 #xFFFFFFFF)
(arm-bus-write32 #x0D000038 #xFFFFFFFF)
(arm-bus-write32 #x0D000010 #xFFFFFFF0)
(arm-bus-write32 #x0D000014 #x00000004)
(let ((t0 (if (or (/= (logand sys.gc::*hw-ppc-irq-flag* sys.gc::+hw-irq-timer+) 0)
                  (/= (logand sys.gc::*hw-arm-irq-flag* sys.gc::+hw-irq-timer+) 0))
              1 0)))
  (arm-bus-write32 #x0D000010 #x00000004) ; wraps past FFFFFFFFh -> fires alarm
  (let ((t1 (if (and (/= (logand sys.gc::*hw-ppc-irq-flag* sys.gc::+hw-irq-timer+) 0)
                     (/= (logand sys.gc::*hw-arm-irq-flag* sys.gc::+hw-irq-timer+) 0))
                1 0)))
    (arm-bus-write32 #x0D000030 sys.gc::+hw-irq-timer+)
    (arm-bus-write32 #x0D000038 sys.gc::+hw-irq-timer+)
    (let ((t2 (if (or (/= (logand sys.gc::*hw-ppc-irq-flag* sys.gc::+hw-irq-timer+) 0)
                      (/= (logand sys.gc::*hw-arm-irq-flag* sys.gc::+hw-irq-timer+) 0))
                  1 0)))
      (arm-bus-write32 #x0D0001EC #x80000009) ; OTP word 9 (NG ID)
      (arm-bus-write32 #x0D0001F0 #xDEADBEEF) ; RO
      (let ((otp (arm-bus-read32 #x0D0001F0)))
        (arm-bus-write32 #x0D00018C #x00001000) ; set sticky boot0 disable bit
        (arm-bus-write32 #x0D00018C #x00000000) ; attempt clear
        (let ((b0 (arm-bus-read32 #x0D00018C)))
          (arm-bus-write32 #x0D8B4220 #x00000000)
          (arm-bus-write32 #x0D8B4288 #x00000000)
          (format t "tmr-otp: iq ~D->~D->~D otp ~8,'0X b0 ~X ddr ~X/~X~%"
                  t0 t1 t2 otp b0
                  (arm-bus-read32 #x0D8B4220)
                  (arm-bus-read32 #x0D8B4288)))))))

;; 4. NAND ReadID, ReadStatus, Program (flash ANDing), ECC Read, Erase, and IRQ pulse.
(let ((idbuf #x10001000)
      (stbuf #x10001010)
      (wbuf  #x10002000)
      (rbuf  #x10003000)
      (ebuf  #x10004000))
  (arm-bus-write32 #x0D000030 #xFFFFFFFF)
  (arm-bus-write32 #x0D000038 #xFFFFFFFF)
  (arm-bus-write32 #x0D010010 idbuf)
  (arm-bus-write32 #x0D010000 #x90900004) ; Read ID (4B)
  (let ((nid (logior (ash (sys.gc::gc-read8 idbuf) 24)
                     (ash (sys.gc::gc-read8 (+ idbuf 1)) 16)
                     (ash (sys.gc::gc-read8 (+ idbuf 2)) 8)
                     (sys.gc::gc-read8 (+ idbuf 3)))))
    (arm-bus-write32 #x0D010010 stbuf)
    (arm-bus-write32 #x0D010000 #x90700001) ; Read Status (1B)
    (let ((nst (sys.gc::gc-read8 stbuf)))
      (dotimes (i 2048) (sys.gc::gc-write8 (+ wbuf i) #xAA))
      (dotimes (i 64)   (sys.gc::gc-write8 (+ wbuf 2048 i) #x55))
      (arm-bus-write32 #x0D01000C 3)         ; page 3
      (arm-bus-write32 #x0D010010 wbuf)
      (arm-bus-write32 #x0D010000 #xC8100840) ; EXEC|IRQ|WR|cmd=10h|len=2112
      (let ((niq (if (and (/= (logand sys.gc::*hw-ppc-irq-flag* sys.gc::+hw-irq-nand+) 0)
                          (/= (logand sys.gc::*hw-arm-irq-flag* sys.gc::+hw-irq-nand+) 0))
                     1 0)))
        ;; Flash ANDing: re-program page 3 data with 0Fh -> AAh & 0Fh = 0Ah.
        (dotimes (i 2048) (sys.gc::gc-write8 (+ wbuf i) #x0F))
        (arm-bus-write32 #x0D010000 #x88100800) ; EXEC|WR|cmd=10h|len=2048
        ;; Read page 3 with ECC=1 into rbuf (data) & ebuf (spare).
        (arm-bus-write32 #x0D010010 rbuf)
        (arm-bus-write32 #x0D010014 ebuf)
        (arm-bus-write32 #x0D010000 #xB0300800) ; EXEC|ECC|RD|cmd=30h|len=2048
        (let ((d0 (sys.gc::gc-read8 rbuf))
              (s0 (sys.gc::gc-read8 ebuf)))
          ;; Block erase -> page 3 reads back FFh / FFh.
          (arm-bus-write32 #x0D010000 #x80D00000)
          (arm-bus-write32 #x0D010000 #xB0300800)
          (format t "nand: id ~8,'0X st ~2,'0X iq ~D prog ~2,'0X/~2,'0X er ~2,'0X/~2,'0X faults ~D unknown ~D~%"
                  nid nst niq d0 s0
                  (sys.gc::gc-read8 rbuf)
                  (sys.gc::gc-read8 ebuf)
                  *starlet-mmu-faults*
                  sys.gc::*io-unknown-count*))))))
