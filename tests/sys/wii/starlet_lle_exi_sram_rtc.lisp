;;;; starlet_lle_exi_sram_rtc.lisp - Wii LLE Slice 17: Starlet/Broadway EXI IPL ROM/RTC/SRAM, ch0/1/2 immediate+DMA & IRQ.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; Disable boot0 ROM so FFFF0000h exposes Starlet SRAM offset 0.
(sys.gc::hw-write32 #x18C #x1000)
;; Clear initial PI causes so only EXI drives +INT-EXI+.
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)

;; Vector table at FFFF0000h (Starlet SRAM offset 0):
(starlet-sram-write32 #x000 #xEA000006) ; Reset -> B 0x20
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UNDEF -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; SVC   -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; DABT  -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; RSVD  -> B .
(starlet-sram-write32 #x018 #xEAFFFFFE) ; IRQ   -> B .
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ   -> B .

;; Main Starlet ARM926EJ-S program at FFFF0020h:
;;   1. EXI ch0 IPL ROM read (0x000000) via 0D806800h -> 00000000 (emits no-image notice once).
;;   2. EXI ch0 RTC read (0x800000) via mirror 0D006810h -> 00000000 at t=0.
;;   3. EXI ch0 SRAM immediate read (0x800004) -> 002CFFD0, CSR mirror 0000010C.
;;   4. EXI ch0 SRAM 64B DMA read -> MEM1 00010000h, CR=02, CSR=010C -> W1C -> 0004.
;;   5. EXI ch1 & ch2 32B DMA reads -> MEM1 00011000h / 00012000h, CSR=000C (leaves +INT-EXI+ asserted).
(starlet-sram-write32 #x020 #xE59FA138) ; LDR R10, =0D806800h (EXI_BASE)
(starlet-sram-write32 #x024 #xE59FB138) ; LDR R11, =0D006800h (EXI_MIRROR)
(starlet-sram-write32 #x028 #xE59F9138) ; LDR R9,  =0D400400h (SRAM_OUT)
(starlet-sram-write32 #x02C #xE59F0138) ; LDR R0,  =00000104h (CS1|TCINTMSK)
(starlet-sram-write32 #x030 #xE58A0000) ; STR R0, [R10, #0x00] (EXI0_CSR)
(starlet-sram-write32 #x034 #xE3A00000) ; MOV R0, #0 (CMD_ROM 00000000h)
(starlet-sram-write32 #x038 #xE58A0010) ; STR R0, [R10, #0x10] (EXI0_DATA)
(starlet-sram-write32 #x03C #xE3A00035) ; MOV R0, #0x35 (TSTART|RW=1|TLEN=3)
(starlet-sram-write32 #x040 #xE58A000C) ; STR R0, [R10, #0x0C] (EXI0_CR write cmd)
(starlet-sram-write32 #x044 #xE3A00031) ; MOV R0, #0x31 (TSTART|RW=0|TLEN=3)
(starlet-sram-write32 #x048 #xE58A000C) ; STR R0, [R10, #0x0C] (EXI0_CR read 4B)
(starlet-sram-write32 #x04C #xE59A1010) ; LDR R1, [R10, #0x10] (IPL ROM -> 00000000)
(starlet-sram-write32 #x050 #xE3A0000C) ; MOV R0, #0x0C (desel|TCINT W1C|TCINTMSK)
(starlet-sram-write32 #x054 #xE58A0000) ; STR R0, [R10, #0x00] (EXI0_CSR)
(starlet-sram-write32 #x058 #xE59F010C) ; LDR R0,  =00000104h
(starlet-sram-write32 #x05C #xE58A0000) ; STR R0, [R10, #0x00] (EXI0_CSR)
(starlet-sram-write32 #x060 #xE59F0108) ; LDR R0,  =20000000h (CMD_RTC)
(starlet-sram-write32 #x064 #xE58A0010) ; STR R0, [R10, #0x10] (EXI0_DATA)
(starlet-sram-write32 #x068 #xE3A00035) ; MOV R0, #0x35
(starlet-sram-write32 #x06C #xE58A000C) ; STR R0, [R10, #0x0C] (write cmd)
(starlet-sram-write32 #x070 #xE3A00031) ; MOV R0, #0x31
(starlet-sram-write32 #x074 #xE58A000C) ; STR R0, [R10, #0x0C] (read 4B)
(starlet-sram-write32 #x078 #xE59B2010) ; LDR R2, [R11, #0x10] (RTC mirror -> 00000000)
(starlet-sram-write32 #x07C #xE3A0000C) ; MOV R0, #0x0C
(starlet-sram-write32 #x080 #xE58A0000) ; STR R0, [R10, #0x00] (desel|W1C)
(starlet-sram-write32 #x084 #xE59F00E0) ; LDR R0,  =00000104h
(starlet-sram-write32 #x088 #xE58A0000) ; STR R0, [R10, #0x00] (EXI0_CSR)
(starlet-sram-write32 #x08C #xE59F00E0) ; LDR R0,  =20000100h (CMD_SRAM)
(starlet-sram-write32 #x090 #xE58A0010) ; STR R0, [R10, #0x10] (EXI0_DATA)
(starlet-sram-write32 #x094 #xE3A00035) ; MOV R0, #0x35
(starlet-sram-write32 #x098 #xE58A000C) ; STR R0, [R10, #0x0C] (write cmd)
(starlet-sram-write32 #x09C #xE3A00031) ; MOV R0, #0x31
(starlet-sram-write32 #x0A0 #xE58A000C) ; STR R0, [R10, #0x0C] (read 4B)
(starlet-sram-write32 #x0A4 #xE59A3010) ; LDR R3, [R10, #0x10] (SRAM hdr -> 002CFFD0)
(starlet-sram-write32 #x0A8 #xE59B4000) ; LDR R4, [R11, #0x00] (CSR mirror -> 0000010C)
(starlet-sram-write32 #x0AC #xE3A0000C) ; MOV R0, #0x0C
(starlet-sram-write32 #x0B0 #xE58A0000) ; STR R0, [R10, #0x00] (desel|W1C)
(starlet-sram-write32 #x0B4 #xE59F00B0) ; LDR R0,  =00000104h
(starlet-sram-write32 #x0B8 #xE58A0000) ; STR R0, [R10, #0x00] (EXI0_CSR)
(starlet-sram-write32 #x0BC #xE59F00B0) ; LDR R0,  =20000100h (CMD_SRAM)
(starlet-sram-write32 #x0C0 #xE58A0010) ; STR R0, [R10, #0x10] (EXI0_DATA)
(starlet-sram-write32 #x0C4 #xE3A00035) ; MOV R0, #0x35
(starlet-sram-write32 #x0C8 #xE58A000C) ; STR R0, [R10, #0x0C] (write cmd)
(starlet-sram-write32 #x0CC #xE59F00A4) ; LDR R0,  =00010000h (MEM1_SRAM)
(starlet-sram-write32 #x0D0 #xE58A0004) ; STR R0, [R10, #0x04] (EXI0_MAR)
(starlet-sram-write32 #x0D4 #xE3A00040) ; MOV R0, #64
(starlet-sram-write32 #x0D8 #xE58A0008) ; STR R0, [R10, #0x08] (EXI0_LENGTH)
(starlet-sram-write32 #x0DC #xE3A00003) ; MOV R0, #0x03 (TSTART|DMA|RW=0)
(starlet-sram-write32 #x0E0 #xE58A000C) ; STR R0, [R10, #0x0C] (EXI0_CR DMA read)
(starlet-sram-write32 #x0E4 #xE59A500C) ; LDR R5, [R10, #0x0C] (CR -> 00000002)
(starlet-sram-write32 #x0E8 #xE59B6000) ; LDR R6, [R11, #0x00] (CSR -> 0000010C)
(starlet-sram-write32 #x0EC #xE3A0000C) ; MOV R0, #0x0C
(starlet-sram-write32 #x0F0 #xE58A0000) ; STR R0, [R10, #0x00] (desel|W1C)
(starlet-sram-write32 #x0F4 #xE59A7000) ; LDR R7, [R10, #0x00] (CSR -> 00000004)
(starlet-sram-write32 #x0F8 #xE3A00004) ; MOV R0, #0x04 (TCINTMSK)
(starlet-sram-write32 #x0FC #xE58A0014) ; STR R0, [R10, #0x14] (EXI1_CSR)
(starlet-sram-write32 #x100 #xE59F0074) ; LDR R0,  =00011000h (MEM1_CH1)
(starlet-sram-write32 #x104 #xE58A0018) ; STR R0, [R10, #0x18] (EXI1_MAR)
(starlet-sram-write32 #x108 #xE3A00020) ; MOV R0, #32
(starlet-sram-write32 #x10C #xE58A001C) ; STR R0, [R10, #0x1C] (EXI1_LENGTH)
(starlet-sram-write32 #x110 #xE3A00003) ; MOV R0, #0x03 (TSTART|DMA|RW=0)
(starlet-sram-write32 #x114 #xE58A0020) ; STR R0, [R10, #0x20] (EXI1_CR DMA read)
(starlet-sram-write32 #x118 #xE59A8014) ; LDR R8, [R10, #0x14] (EXI1_CSR -> 0000000C)
(starlet-sram-write32 #x11C #xE3A00004) ; MOV R0, #0x04 (TCINTMSK)
(starlet-sram-write32 #x120 #xE58A0028) ; STR R0, [R10, #0x28] (EXI2_CSR)
(starlet-sram-write32 #x124 #xE59F0054) ; LDR R0,  =00012000h (MEM1_CH2)
(starlet-sram-write32 #x128 #xE58A002C) ; STR R0, [R10, #0x2C] (EXI2_MAR)
(starlet-sram-write32 #x12C #xE3A00020) ; MOV R0, #32
(starlet-sram-write32 #x130 #xE58A0030) ; STR R0, [R10, #0x30] (EXI2_LENGTH)
(starlet-sram-write32 #x134 #xE3A00003) ; MOV R0, #0x03 (TSTART|DMA|RW=0)
(starlet-sram-write32 #x138 #xE58A0034) ; STR R0, [R10, #0x34] (EXI2_CR DMA read)
(starlet-sram-write32 #x13C #xE59B0028) ; LDR R0, [R11, #0x28] (EXI2_CSR mirror -> 0000000C)
(starlet-sram-write32 #x140 #xE5890000) ; STR R0, [R9,  #0x00] (SRAM_OUT)
(starlet-sram-write32 #x144 #xEAFFFFFE) ; B . (done)
(starlet-sram-write32 #x160 #x0D806800) ; EXI_BASE
(starlet-sram-write32 #x164 #x0D006800) ; EXI_MIRROR
(starlet-sram-write32 #x168 #x0D400400) ; SRAM_OUT
(starlet-sram-write32 #x16C #x00000104) ; CSR_SEL_IPL
(starlet-sram-write32 #x170 #x20000000) ; CMD_RTC
(starlet-sram-write32 #x174 #x20000100) ; CMD_SRAM
(starlet-sram-write32 #x178 #x00010000) ; MEM1_SRAM
(starlet-sram-write32 #x17C #x00011000) ; MEM1_CH1
(starlet-sram-write32 #x180 #x00012000) ; MEM1_CH2

(starlet-step 90)

(defun pi-exi () (ldb (byte 1 4) (sys.gc::gc-read32 #x0C003000)))

(let ((pi0 (pi-exi)))
  (starlet-phys-write32 #x0D806814 #x00C) ; W1C ch1 TCINT (ch2 still active)
  (let ((pi1 (pi-exi)))
    (starlet-phys-write32 #x0D806828 #x00C) ; W1C ch2 TCINT (PI +INT-EXI+ drops)
    (let ((pi2 (pi-exi)))
      (format t "exi-imm: rom ~8,'0X rtc ~8,'0X sram ~8,'0X csr ~4,'0X~%"
              (aref (arm-r *starlet*) 1)
              (aref (arm-r *starlet*) 2)
              (aref (arm-r *starlet*) 3)
              (aref (arm-r *starlet*) 4))
      (format t "exi-dma: cr ~2,'0X csr ~4,'0X/~4,'0X hdr ~8,'0X flags ~2,'0X~%"
              (aref (arm-r *starlet*) 5)
              (aref (arm-r *starlet*) 6)
              (aref (arm-r *starlet*) 7)
              (sys.gc::gc-read32 #x00010000)
              (sys.gc::gc-read8 #x00010013))
      (format t "exi-irq: ch1 ~4,'0X ch2 ~4,'0X pi ~D/~D/~D~%"
              (aref (arm-r *starlet*) 8)
              (starlet-sram-read32 #x400)
              pi0 pi1 pi2))))

;; SRAM DMA write from MEM2 (0x10004000) -> read-back into MEM2 (0x10004100) via Broadway 0C006800h.
(dotimes (i 64)
  (sys.gc::gc-write8 (+ #x10004000 i) (sys.gc::gc-read8 (+ #x00010000 i))))
(sys.gc::gc-write8 #x10004014 #xA5)
(starlet-phys-write32 #x0D806800 #x104)
(starlet-phys-write32 #x0D806810 #xA0000100)
(starlet-phys-write32 #x0D80680C #x35)
(starlet-phys-write32 #x0D806804 #x10004000)
(starlet-phys-write32 #x0D806808 64)
(starlet-phys-write32 #x0D80680C #x07) ; TSTART|DMA|RW=1 (write)
(starlet-phys-write32 #x0D806800 #x00C)
(sys.gc::gc-write32 #x0C006800 #x104)
(sys.gc::gc-write32 #x0C006810 #x20000100)
(sys.gc::gc-write32 #x0C00680C #x35)
(sys.gc::gc-write32 #x0C006804 #x10004100)
(sys.gc::gc-write32 #x0C006808 64)
(sys.gc::gc-write32 #x0C00680C #x03) ; TSTART|DMA|RW=0 (read)
(let ((pi-wr (pi-exi)))
  (sys.gc::gc-write32 #x0C006800 #x00C)
  (format t "exi-mem2: hdr ~8,'0X flags ~2,'0X byte ~2,'0X pi ~D/~D~%"
          (sys.gc::gc-read32 #x10004100)
          (sys.gc::gc-read8 #x10004113)
          (sys.gc::gc-read8 #x10004114)
          pi-wr (pi-exi)))

;; RTC advance by 3 seconds, read via Starlet 0D806800h and mirror 0D006810h.
(incf sys.gc::*now* (* 3 sys.gc::+cpu-hz+))
(starlet-phys-write32 #x0D806800 #x104)
(starlet-phys-write32 #x0D806810 #x20000000)
(starlet-phys-write32 #x0D80680C #x35)
(starlet-phys-write32 #x0D80680C #x31)
(let ((rtc1 (starlet-phys-read32 #x0D006810)))
  (starlet-phys-write32 #x0D806800 #x00C)
  (format t "exi-rtc: t1 ~8,'0X pi ~D~%" rtc1 (pi-exi)))

(format t "err: starlet-unmapped ~D gc-unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*gc-unmapped* sys.gc::*io-unknown-count*)
