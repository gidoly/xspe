;;;; starlet_lle_sdhc_dma.lisp - Wii LLE Slice 13: Starlet SD0 SDHC block DMA & IRQ bringup.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; Disable boot0 ROM so FFFF0000h exposes Starlet SRAM offset 0.
(sys.gc::hw-write32 #x18C #x1000)

;; Seed SD0 sector 1 (offset 512) with deterministic 512-byte pattern.
(dotimes (i 512)
  (starlet-sdhc-poke8 0 (+ 512 i) (logand (+ #x41 i) #xFF)))

;; Seed MEM2 write staging buffer at 10004400h for CMD24 -> sector 2 roundtrip.
(dotimes (i 512)
  (sys.gc::gc-write8 (+ #x10004400 i) (logand (+ #xA0 i) #xFF)))

;; Vector table at FFFF0000h (Starlet SRAM offset 0):
(starlet-sram-write32 #x00 #xEA000006) ; Reset -> B 0x20
(starlet-sram-write32 #x04 #xEAFFFFFE) ; UNDEF -> B .
(starlet-sram-write32 #x08 #xEAFFFFFE) ; SVC   -> B .
(starlet-sram-write32 #x0C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x10 #xEAFFFFFE) ; DABT  -> B .
(starlet-sram-write32 #x14 #xEAFFFFFE)
(starlet-sram-write32 #x18 #xEAFFFFFE) ; IRQ   -> B .
(starlet-sram-write32 #x1C #xEAFFFFFE) ; FIQ   -> B .

;; Starlet ARM926EJ-S SD0 SDHC init, CMD17 DMA read (sector 1), CMD24 DMA write (sector 2),
;; CMD17 DMA readback (sector 2), HW_ARMIRQFLAG (+hw-irq-sd0+) check & W1C ack.
(starlet-sram-write32 #x020 #xE59FA0D8) ; LDR R10, =0D800000h (HW_BASE)
(starlet-sram-write32 #x024 #xE59F90D8) ; LDR R9,  =0D070000h (SD0_BASE)
(starlet-sram-write32 #x028 #xE59F00D8) ; LDR R0,  =FFFFFFFFh
(starlet-sram-write32 #x02C #xE58A0038) ; STR R0, [R10, #0x38] (clear HW_ARMIRQFLAG)
(starlet-sram-write32 #x030 #xE3A00080) ; MOV R0, #0x80 (+hw-irq-sd0+)
(starlet-sram-write32 #x034 #xE58A003C) ; STR R0, [R10, #0x3C] (HW_ARMIRQMASK)
(starlet-sram-write32 #x038 #xE59F00CC) ; LDR R0,  =000E0101h (CLK_EN)
(starlet-sram-write32 #x03C #xE589002C) ; STR R0, [R9, #0x2C] (CLOCK_CONTROL)
(starlet-sram-write32 #x040 #xE599102C) ; LDR R1, [R9, #0x2C] (CLK -> 000E0103)
(starlet-sram-write32 #x044 #xE3A00003) ; MOV R0, #0x03 (CMD|XFER_COMPLETE)
(starlet-sram-write32 #x048 #xE5890034) ; STR R0, [R9, #0x34] (INT_STATUS_EN)
(starlet-sram-write32 #x04C #xE5890038) ; STR R0, [R9, #0x38] (INT_SIGNAL_EN)
;; CMD17 read sector 1 -> 10004000h
(starlet-sram-write32 #x050 #xE59F00B8) ; LDR R0,  =10004000h (BUF_R1)
(starlet-sram-write32 #x054 #xE5890000) ; STR R0, [R9, #0x00] (SDMA_SYSADDR)
(starlet-sram-write32 #x058 #xE59F00B4) ; LDR R0,  =00010200h (1x512)
(starlet-sram-write32 #x05C #xE5890004) ; STR R0, [R9, #0x04] (BLKSIZE_BLKCNT)
(starlet-sram-write32 #x060 #xE3A00001) ; MOV R0, #1 (sector 1)
(starlet-sram-write32 #x064 #xE5890008) ; STR R0, [R9, #0x08] (ARGUMENT)
(starlet-sram-write32 #x068 #xE59F00A8) ; LDR R0,  =11200013h (CMD17 DMA READ)
(starlet-sram-write32 #x06C #xE589000C) ; STR R0, [R9, #0x0C] (COMMAND = CMD17)
(starlet-sram-write32 #x070 #xE5992030) ; LDR R2, [R9, #0x30] (INT_STATUS -> 00000003)
(starlet-sram-write32 #x074 #xE59A3038) ; LDR R3, [R10, #0x38] (HW_ARMIRQFLAG -> 00000080)
(starlet-sram-write32 #x078 #xE5994000) ; LDR R4, [R9, #0x00] (SDMA_SYSADDR -> 10004200)
(starlet-sram-write32 #x07C #xE5995004) ; LDR R5, [R9, #0x04] (BLKSIZE_BLKCNT -> 00000200)
(starlet-sram-write32 #x080 #xE3A00003) ; MOV R0, #0x03
(starlet-sram-write32 #x084 #xE5890030) ; STR R0, [R9, #0x30] (INT_STATUS W1C)
(starlet-sram-write32 #x088 #xE3A00080) ; MOV R0, #0x80
(starlet-sram-write32 #x08C #xE58A0038) ; STR R0, [R10, #0x38] (HW_ARMIRQFLAG W1C)
(starlet-sram-write32 #x090 #xE59A6038) ; LDR R6, [R10, #0x38] (HW_ARMIRQFLAG -> 00000000)
;; CMD24 write 10004400h -> sector 2
(starlet-sram-write32 #x094 #xE59F0080) ; LDR R0,  =10004400h (BUF_W2)
(starlet-sram-write32 #x098 #xE5890000) ; STR R0, [R9, #0x00] (SDMA_SYSADDR)
(starlet-sram-write32 #x09C #xE59F0070) ; LDR R0,  =00010200h (1x512)
(starlet-sram-write32 #x0A0 #xE5890004) ; STR R0, [R9, #0x04] (BLKSIZE_BLKCNT)
(starlet-sram-write32 #x0A4 #xE3A00002) ; MOV R0, #2 (sector 2)
(starlet-sram-write32 #x0A8 #xE5890008) ; STR R0, [R9, #0x08] (ARGUMENT)
(starlet-sram-write32 #x0AC #xE59F006C) ; LDR R0,  =18200003h (CMD24 DMA WRITE)
(starlet-sram-write32 #x0B0 #xE589000C) ; STR R0, [R9, #0x0C] (COMMAND = CMD24)
(starlet-sram-write32 #x0B4 #xE59A7038) ; LDR R7, [R10, #0x38] (HW_ARMIRQFLAG -> 00000080)
(starlet-sram-write32 #x0B8 #xE3A00003) ; MOV R0, #0x03
(starlet-sram-write32 #x0BC #xE5890030) ; STR R0, [R9, #0x30] (INT_STATUS W1C)
(starlet-sram-write32 #x0C0 #xE3A00080) ; MOV R0, #0x80
(starlet-sram-write32 #x0C4 #xE58A0038) ; STR R0, [R10, #0x38] (HW_ARMIRQFLAG W1C)
;; CMD17 read sector 2 -> 10004800h
(starlet-sram-write32 #x0C8 #xE59F0054) ; LDR R0,  =10004800h (BUF_R2)
(starlet-sram-write32 #x0CC #xE5890000) ; STR R0, [R9, #0x00] (SDMA_SYSADDR)
(starlet-sram-write32 #x0D0 #xE59F003C) ; LDR R0,  =00010200h (1x512)
(starlet-sram-write32 #x0D4 #xE5890004) ; STR R0, [R9, #0x04] (BLKSIZE_BLKCNT)
(starlet-sram-write32 #x0D8 #xE3A00002) ; MOV R0, #2 (sector 2)
(starlet-sram-write32 #x0DC #xE5890008) ; STR R0, [R9, #0x08] (ARGUMENT)
(starlet-sram-write32 #x0E0 #xE59F0030) ; LDR R0,  =11200013h (CMD17 DMA READ)
(starlet-sram-write32 #x0E4 #xE589000C) ; STR R0, [R9, #0x0C] (COMMAND = CMD17)
(starlet-sram-write32 #x0E8 #xE3A00003) ; MOV R0, #0x03
(starlet-sram-write32 #x0EC #xE5890030) ; STR R0, [R9, #0x30] (INT_STATUS W1C)
(starlet-sram-write32 #x0F0 #xE3A00080) ; MOV R0, #0x80
(starlet-sram-write32 #x0F4 #xE58A0038) ; STR R0, [R10, #0x38] (HW_ARMIRQFLAG W1C)
(starlet-sram-write32 #x0F8 #xE59A8038) ; LDR R8, [R10, #0x38] (HW_ARMIRQFLAG -> 00000000)
(starlet-sram-write32 #x0FC #xEAFFFFFE) ; B .

;; Literal pool at FFFF0100h:
(starlet-sram-write32 #x100 #x0D800000) ; HW_BASE
(starlet-sram-write32 #x104 #x0D070000) ; SD0_BASE
(starlet-sram-write32 #x108 #xFFFFFFFF) ; ALL_ONES
(starlet-sram-write32 #x10C #x000E0101) ; CLK_EN
(starlet-sram-write32 #x110 #x10004000) ; BUF_R1
(starlet-sram-write32 #x114 #x00010200) ; BLK_1X512
(starlet-sram-write32 #x118 #x11200013) ; CMD17 DMA READ
(starlet-sram-write32 #x11C #x10004400) ; BUF_W2
(starlet-sram-write32 #x120 #x18200003) ; CMD24 DMA WRITE
(starlet-sram-write32 #x124 #x10004800) ; BUF_R2

(starlet-step 64)

(format t "sd0-init: clk ~8,'0X sts ~8,'0X irq ~8,'0X ack ~8,'0X~%"
        (aref (arm-r *starlet*) 1)
        (aref (arm-r *starlet*) 2)
        (aref (arm-r *starlet*) 3)
        (aref (arm-r *starlet*) 6))
(format t "sd0-dma: sysaddr ~8,'0X blk ~8,'0X r1 ~8,'0X/~8,'0X~%"
        (aref (arm-r *starlet*) 4)
        (aref (arm-r *starlet*) 5)
        (sys.gc::gc-read32 #x10004000)
        (sys.gc::gc-read32 #x100041FC))
(format t "sd0-wr: irq ~8,'0X ack ~8,'0X r2 ~8,'0X/~8,'0X line ~D~%"
        (aref (arm-r *starlet*) 7)
        (aref (arm-r *starlet*) 8)
        (sys.gc::gc-read32 #x10004800)
        (sys.gc::gc-read32 #x100049FC)
        (arm-irq-line *starlet*))
(format t "err: starlet-unmapped ~D gc-unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*gc-unmapped* sys.gc::*io-unknown-count*)
