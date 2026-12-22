;;;; starlet_lle_batch89.lisp - Wii LLE Batch 89: 93C56 SEEPROM all 7 opcodes (incl. WRAL) +
;;;; OTP -> AES-128-CBC chained IV -> passthrough DMA -> SHA-1 -> NAND live Starlet pipeline.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; Disable boot0 ROM so FFFF0000h exposes Starlet SRAM offset 0.
(sys.gc::hw-write32 #x18C #x1000)

;; Seed 64-byte plaintext payload at SRAM offset #x800 (0D400800h).
(dotimes (i 16)
  (starlet-sram-write32 (+ #x800 (ash i 2)) (wrap 32 (+ #xB8900000 (ash i 4) i))))

;; Pre-compute expected SHA-1 digest of the 64-byte plaintext into OTP slots 16..20.
(sys.gc::hw-write32 #x30008 #x67452301)
(sys.gc::hw-write32 #x3000C #xEFCDAB89)
(sys.gc::hw-write32 #x30010 #x98BADCFE)
(sys.gc::hw-write32 #x30014 #x10325476)
(sys.gc::hw-write32 #x30018 #xC3D2E1F0)
(sys.gc::hw-write32 #x30004 #x0D400800)
(sys.gc::hw-write32 #x30000 #x80000000) ; EXEC | 1 block (64B)
(dotimes (i 5)
  (starlet-set-otp-word (+ 16 i) (sys.gc::hw-read32 (+ #x30008 (ash i 2)))))

;; Scrub HW_SHA state so Starlet must recompute SHA-1 over decrypted output.
(dotimes (i 5)
  (sys.gc::hw-write32 (+ #x30008 (ash i 2)) 0))

;; Seed AES-128 key into OTP slots 12..15.
(starlet-set-otp-word 12 #x2B7E1516)
(starlet-set-otp-word 13 #x28AED2A6)
(starlet-set-otp-word 14 #xABF71588)
(starlet-set-otp-word 15 #x09CF4F3C)

;; Emit assembled Starlet ARM926EJ-S program at FFFF0000h (SRAM 0x000..0x4B0).
(starlet-sram-write32 #x000 #xEA000006) ; Reset -> main
(starlet-sram-write32 #x004 #xEAFFFFFE) ; vec 0x04 -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; vec 0x08 -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; vec 0x0C -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; vec 0x10 -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; vec 0x14 -> B .
(starlet-sram-write32 #x018 #xEAFFFFFE) ; vec 0x18 -> B .
(starlet-sram-write32 #x01C #xEAFFFFFE) ; vec 0x1C -> B .
(starlet-sram-write32 #x020 #xE59FA3E8) ; LDR R10, =HW_BASE
(starlet-sram-write32 #x024 #xE59F93E8) ; LDR R9,  =OUT_BASE (clear of code 0x000..0x4B0)
(starlet-sram-write32 #x028 #xE3A00B07) ; MOV R0, #0x1C00 (CS/CLK/MOSI out)
(starlet-sram-write32 #x02C #xE58A00E4) ; STR R0, [R10, #0xE4] (HW_GPIO_DIR)
(starlet-sram-write32 #x030 #xE59F23E0) ; LDR R2, =0x260 (EWEN)
(starlet-sram-write32 #x034 #xEB0000B9) ; BL seeprom_send10
(starlet-sram-write32 #x038 #xE59F53DC) ; LDR R5, =0x1234
(starlet-sram-write32 #x03C #xEB0000EE) ; BL seeprom_wral
(starlet-sram-write32 #x040 #xE5896000) ; STR R6, [R9, #0x00] (wral-miso)
(starlet-sram-write32 #x044 #xE3A04000) ; MOV R4, #0
(starlet-sram-write32 #x048 #xEB0000D3) ; BL seeprom_read
(starlet-sram-write32 #x04C #xE5895004) ; STR R5, [R9, #0x04] (w0)
(starlet-sram-write32 #x050 #xE3A0403F) ; MOV R4, #63
(starlet-sram-write32 #x054 #xEB0000D0) ; BL seeprom_read
(starlet-sram-write32 #x058 #xE5895008) ; STR R5, [R9, #0x08] (w63)
(starlet-sram-write32 #x05C #xE3A0407F) ; MOV R4, #127
(starlet-sram-write32 #x060 #xEB0000CD) ; BL seeprom_read
(starlet-sram-write32 #x064 #xE589500C) ; STR R5, [R9, #0x0C] (w127)
(starlet-sram-write32 #x068 #xE59F23B0) ; LDR R2, =0x200 (EWDS)
(starlet-sram-write32 #x06C #xEB0000AB) ; BL seeprom_send10
(starlet-sram-write32 #x070 #xE59F53AC) ; LDR R5, =0xDEAD
(starlet-sram-write32 #x074 #xEB0000E0) ; BL seeprom_wral
(starlet-sram-write32 #x078 #xE3A04000) ; MOV R4, #0
(starlet-sram-write32 #x07C #xEB0000C6) ; BL seeprom_read
(starlet-sram-write32 #x080 #xE5895010) ; STR R5, [R9, #0x10] (lock w0)
(starlet-sram-write32 #x084 #xE3A0407F) ; MOV R4, #127
(starlet-sram-write32 #x088 #xEB0000C3) ; BL seeprom_read
(starlet-sram-write32 #x08C #xE5895014) ; STR R5, [R9, #0x14] (lock w127)
(starlet-sram-write32 #x090 #xE59F2380) ; LDR R2, =0x260 (EWEN)
(starlet-sram-write32 #x094 #xEB0000A1) ; BL seeprom_send10
(starlet-sram-write32 #x098 #xE3A04005) ; MOV R4, #5
(starlet-sram-write32 #x09C #xE59F5384) ; LDR R5, =0xA55A
(starlet-sram-write32 #x0A0 #xEB0000D0) ; BL seeprom_write
(starlet-sram-write32 #x0A4 #xE3A04005) ; MOV R4, #5
(starlet-sram-write32 #x0A8 #xEB0000BB) ; BL seeprom_read
(starlet-sram-write32 #x0AC #xE5895018) ; STR R5, [R9, #0x18] (wr w5)
(starlet-sram-write32 #x0B0 #xE3A04006) ; MOV R4, #6
(starlet-sram-write32 #x0B4 #xEB0000B8) ; BL seeprom_read
(starlet-sram-write32 #x0B8 #xE589501C) ; STR R5, [R9, #0x1C] (wr w6)
(starlet-sram-write32 #x0BC #xE59F235C) ; LDR R2, =0x200 (EWDS)
(starlet-sram-write32 #x0C0 #xEB000096) ; BL seeprom_send10
(starlet-sram-write32 #x0C4 #xE59F2360) ; LDR R2, =0x240 (ERAL)
(starlet-sram-write32 #x0C8 #xEB000094) ; BL seeprom_send10
(starlet-sram-write32 #x0CC #xE3A04000) ; MOV R4, #0
(starlet-sram-write32 #x0D0 #xEB0000B1) ; BL seeprom_read
(starlet-sram-write32 #x0D4 #xE5895020) ; STR R5, [R9, #0x20] (eral-lock w0)
(starlet-sram-write32 #x0D8 #xE3A04005) ; MOV R4, #5
(starlet-sram-write32 #x0DC #xEB0000AE) ; BL seeprom_read
(starlet-sram-write32 #x0E0 #xE5895024) ; STR R5, [R9, #0x24] (eral-lock w5)
(starlet-sram-write32 #x0E4 #xE59F232C) ; LDR R2, =0x260 (EWEN)
(starlet-sram-write32 #x0E8 #xEB00008C) ; BL seeprom_send10
(starlet-sram-write32 #x0EC #xE59F2338) ; LDR R2, =0x240 (ERAL)
(starlet-sram-write32 #x0F0 #xEB00008A) ; BL seeprom_send10
(starlet-sram-write32 #x0F4 #xE3A04000) ; MOV R4, #0
(starlet-sram-write32 #x0F8 #xEB0000A7) ; BL seeprom_read
(starlet-sram-write32 #x0FC #xE5895028) ; STR R5, [R9, #0x28] (eral w0)
(starlet-sram-write32 #x100 #xE3A04005) ; MOV R4, #5
(starlet-sram-write32 #x104 #xEB0000A4) ; BL seeprom_read
(starlet-sram-write32 #x108 #xE589502C) ; STR R5, [R9, #0x2C] (eral w5)
(starlet-sram-write32 #x10C #xE3A0407F) ; MOV R4, #127
(starlet-sram-write32 #x110 #xEB0000A1) ; BL seeprom_read
(starlet-sram-write32 #x114 #xE5895030) ; STR R5, [R9, #0x30] (eral w127)
(starlet-sram-write32 #x118 #xE3A04000) ; MOV R4, #0
(starlet-sram-write32 #x11C #xE3A05001) ; MOV R5, #1
(starlet-sram-write32 #x120 #xEB0000B0) ; BL seeprom_write
(starlet-sram-write32 #x124 #xE3A04001) ; MOV R4, #1
(starlet-sram-write32 #x128 #xE3A05002) ; MOV R5, #2
(starlet-sram-write32 #x12C #xEB0000AD) ; BL seeprom_write
(starlet-sram-write32 #x130 #xE59F22F8) ; LDR R2, =0x380 (ERASE w0)
(starlet-sram-write32 #x134 #xEB000079) ; BL seeprom_send10
(starlet-sram-write32 #x138 #xE3A04000) ; MOV R4, #0
(starlet-sram-write32 #x13C #xEB000096) ; BL seeprom_read
(starlet-sram-write32 #x140 #xE5895034) ; STR R5, [R9, #0x34] (erase w0)
(starlet-sram-write32 #x144 #xE3A04001) ; MOV R4, #1
(starlet-sram-write32 #x148 #xEB000093) ; BL seeprom_read
(starlet-sram-write32 #x14C #xE5895038) ; STR R5, [R9, #0x38] (erase w1)
(starlet-sram-write32 #x150 #xE59FB2DC) ; LDR R11, =NAND_BASE
(starlet-sram-write32 #x154 #xE59FC2DC) ; LDR R12, =AES_BASE
(starlet-sram-write32 #x158 #xE59F82DC) ; LDR R8,  =SHA_BASE
(starlet-sram-write32 #x15C #xE3A0200C) ; MOV R2, #12
(starlet-sram-write32 #x160 #xE3820102) ; ORR R0, R2, #0x80000000
(starlet-sram-write32 #x164 #xE58A01EC) ; STR R0, [R10, #0x1EC] (HW_OTP_CMD)
(starlet-sram-write32 #x168 #xE59A11F0) ; LDR R1, [R10, #0x1F0] (HW_OTP_DATA)
(starlet-sram-write32 #x16C #xE58C100C) ; STR R1, [R12, #0x0C] (HW_AES_KEY)
(starlet-sram-write32 #x170 #xE2822001) ; ADD R2, R2, #1
(starlet-sram-write32 #x174 #xE3520010) ; CMP R2, #16
(starlet-sram-write32 #x178 #xBAFFFFF8) ; BLT otp_key_loop
(starlet-sram-write32 #x17C #xE59C000C) ; LDR R0, [R12, #0x0C]
(starlet-sram-write32 #x180 #xE589003C) ; STR R0, [R9, #0x3C] (aes-key-ro0)
(starlet-sram-write32 #x184 #xE59F02B4) ; LDR R0, =0x01020304
(starlet-sram-write32 #x188 #xE58C0010) ; STR R0, [R12, #0x10] (HW_AES_IV)
(starlet-sram-write32 #x18C #xE59F02B0) ; LDR R0, =0x05060708
(starlet-sram-write32 #x190 #xE58C0010) ; STR R0, [R12, #0x10] (HW_AES_IV)
(starlet-sram-write32 #x194 #xE59F02AC) ; LDR R0, =0x090A0B0C
(starlet-sram-write32 #x198 #xE58C0010) ; STR R0, [R12, #0x10] (HW_AES_IV)
(starlet-sram-write32 #x19C #xE59F02A8) ; LDR R0, =0x0D0E0F10
(starlet-sram-write32 #x1A0 #xE58C0010) ; STR R0, [R12, #0x10] (HW_AES_IV)
(starlet-sram-write32 #x1A4 #xE59F02A4) ; LDR R0, =0xFFFFFFFF
(starlet-sram-write32 #x1A8 #xE58A0038) ; clear HW_ARMIRQFLAG
(starlet-sram-write32 #x1AC #xE59F02A0) ; LDR R0, =0x0D400800
(starlet-sram-write32 #x1B0 #xE58C0004) ; HW_AES_SRC = plain
(starlet-sram-write32 #x1B4 #xE59F029C) ; LDR R0, =0x0D400880
(starlet-sram-write32 #x1B8 #xE58C0008) ; HW_AES_DST = ct_chained
(starlet-sram-write32 #x1BC #xE59F0298) ; LDR R0, =0xD0000001
(starlet-sram-write32 #x1C0 #xE58C0000) ; EXEC|IRQ|EN|ENC|2 blk
(starlet-sram-write32 #x1C4 #xE59A1038) ; read HW_ARMIRQFLAG
(starlet-sram-write32 #x1C8 #xE2011004) ; mask AES IRQ bit
(starlet-sram-write32 #x1CC #xE5891040) ; STR R1, [R9, #0x40] (aes-irq)
(starlet-sram-write32 #x1D0 #xE58A1038) ; W1C AES IRQ
(starlet-sram-write32 #x1D4 #xE59C1004) ; read advanced SRC
(starlet-sram-write32 #x1D8 #xE5891044) ; STR R1, [R9, #0x44] (aes-src-adv1)
(starlet-sram-write32 #x1DC #xE59F027C) ; LDR R0, =0xD4000001
(starlet-sram-write32 #x1E0 #xE58C0000) ; EXEC|IRQ|EN|ENC|CHAIN_IV|2 blk
(starlet-sram-write32 #x1E4 #xE59C1008) ; read advanced DST
(starlet-sram-write32 #x1E8 #xE5891048) ; STR R1, [R9, #0x48] (aes-dst-adv2)
(starlet-sram-write32 #x1EC #xE59F0260) ; LDR R0, =0x0D400800
(starlet-sram-write32 #x1F0 #xE58C0004) ; HW_AES_SRC = plain
(starlet-sram-write32 #x1F4 #xE59F0268) ; LDR R0, =0x0D400900
(starlet-sram-write32 #x1F8 #xE58C0008) ; HW_AES_DST = ct_1shot
(starlet-sram-write32 #x1FC #xE59F0264) ; LDR R0, =0xD0000003
(starlet-sram-write32 #x200 #xE58C0000) ; EXEC|IRQ|EN|ENC|4 blk
(starlet-sram-write32 #x204 #xE59F024C) ; LDR R0, =0x0D400880
(starlet-sram-write32 #x208 #xE58C0004) ; HW_AES_SRC = ct_chained
(starlet-sram-write32 #x20C #xE59F0258) ; LDR R0, =0x0D400980
(starlet-sram-write32 #x210 #xE58C0008) ; HW_AES_DST = dec_out
(starlet-sram-write32 #x214 #xE59F0254) ; LDR R0, =0xD8000001
(starlet-sram-write32 #x218 #xE58C0000) ; EXEC|IRQ|EN|DEC|2 blk
(starlet-sram-write32 #x21C #xE59F0250) ; LDR R0, =0xDC000001
(starlet-sram-write32 #x220 #xE58C0000) ; EXEC|IRQ|EN|DEC|CHAIN_IV|2 blk
(starlet-sram-write32 #x224 #xE59F0228) ; LDR R0, =0x0D400800
(starlet-sram-write32 #x228 #xE58C0004) ; HW_AES_SRC = plain
(starlet-sram-write32 #x22C #xE59F0244) ; LDR R0, =0x0D400A00
(starlet-sram-write32 #x230 #xE58C0008) ; HW_AES_DST = dma_copy
(starlet-sram-write32 #x234 #xE59F0240) ; LDR R0, =0xC0000003
(starlet-sram-write32 #x238 #xE58C0000) ; EXEC|IRQ|4 blk (passthrough)
(starlet-sram-write32 #x23C #xE59F023C) ; LDR R0, =0x67452301
(starlet-sram-write32 #x240 #xE5880008) ; SHA H0
(starlet-sram-write32 #x244 #xE59F0238) ; LDR R0, =0xEFCDAB89
(starlet-sram-write32 #x248 #xE588000C) ; SHA H1
(starlet-sram-write32 #x24C #xE59F0234) ; LDR R0, =0x98BADCFE
(starlet-sram-write32 #x250 #xE5880010) ; SHA H2
(starlet-sram-write32 #x254 #xE59F0230) ; LDR R0, =0x10325476
(starlet-sram-write32 #x258 #xE5880014) ; SHA H3
(starlet-sram-write32 #x25C #xE59F022C) ; LDR R0, =0xC3D2E1F0
(starlet-sram-write32 #x260 #xE5880018) ; SHA H4
(starlet-sram-write32 #x264 #xE59F01E4) ; LDR R0, =0xFFFFFFFF
(starlet-sram-write32 #x268 #xE58A0038) ; clear HW_ARMIRQFLAG
(starlet-sram-write32 #x26C #xE59F01F8) ; LDR R0, =0x0D400980
(starlet-sram-write32 #x270 #xE5880004) ; HW_SHA_SRC = dec_out
(starlet-sram-write32 #x274 #xE59F0218) ; LDR R0, =0xC0000000
(starlet-sram-write32 #x278 #xE5880000) ; HW_SHA_CTRL = EXEC|IRQ|1 blk
(starlet-sram-write32 #x27C #xE59A1038) ; read HW_ARMIRQFLAG
(starlet-sram-write32 #x280 #xE2011008) ; mask SHA IRQ bit
(starlet-sram-write32 #x284 #xE589104C) ; STR R1, [R9, #0x4C] (sha-irq)
(starlet-sram-write32 #x288 #xE3A03000) ; match count = 0
(starlet-sram-write32 #x28C #xE3A02000) ; i = 0
(starlet-sram-write32 #x290 #xE2820010) ; slot = 16 + i
(starlet-sram-write32 #x294 #xE3800102) ; latch bit 31
(starlet-sram-write32 #x298 #xE58A01EC) ; HW_OTP_CMD
(starlet-sram-write32 #x29C #xE59A11F0) ; HW_OTP_DATA
(starlet-sram-write32 #x2A0 #xE0884102) ; R4 = SHA_BASE + (i<<2)
(starlet-sram-write32 #x2A4 #xE5945008) ; R5 = H[i]
(starlet-sram-write32 #x2A8 #xE1510005) ; CMP OTP, H[i]
(starlet-sram-write32 #x2AC #x02833001) ; ADDEQ R3, R3, #1
(starlet-sram-write32 #x2B0 #xE2822001) ; ADD R2, R2, #1
(starlet-sram-write32 #x2B4 #xE3520005) ; CMP R2, #5
(starlet-sram-write32 #x2B8 #xBAFFFFF4) ; BLT sha_cmp_loop
(starlet-sram-write32 #x2BC #xE5893050) ; STR R3, [R9, #0x50] (sha-otp-match)
(starlet-sram-write32 #x2C0 #xE59F0188) ; LDR R0, =0xFFFFFFFF
(starlet-sram-write32 #x2C4 #xE58A0038) ; clear HW_ARMIRQFLAG
(starlet-sram-write32 #x2C8 #xE3A00000) ; ADDR0 = 0
(starlet-sram-write32 #x2CC #xE58B0008) ; HW_NAND_ADDR0
(starlet-sram-write32 #x2D0 #xE3A00002) ; ADDR1 = 2
(starlet-sram-write32 #x2D4 #xE58B000C) ; HW_NAND_ADDR1
(starlet-sram-write32 #x2D8 #xE59F0178) ; LDR R0, =0x0D400880
(starlet-sram-write32 #x2DC #xE58B0010) ; DATABUF = ct_chained
(starlet-sram-write32 #x2E0 #xE59F01B0) ; LDR R0, =0x80800000
(starlet-sram-write32 #x2E4 #xE58B0000) ; NAND Page Program setup (80h)
(starlet-sram-write32 #x2E8 #xE59F01AC) ; LDR R0, =0xC8100040
(starlet-sram-write32 #x2EC #xE58B0000) ; NAND Page Program exec (10h, IRQ, 64B)
(starlet-sram-write32 #x2F0 #xE59A1038) ; read HW_ARMIRQFLAG
(starlet-sram-write32 #x2F4 #xE2011002) ; mask NAND IRQ bit
(starlet-sram-write32 #x2F8 #xE5891054) ; STR R1, [R9, #0x54] (nand-irq)
(starlet-sram-write32 #x2FC #xE59F019C) ; LDR R0, =0x0D400A80
(starlet-sram-write32 #x300 #xE58B0010) ; DATABUF = nand_rb
(starlet-sram-write32 #x304 #xE59F0198) ; LDR R0, =0x80000000
(starlet-sram-write32 #x308 #xE58B0000) ; NAND Page Read setup (00h)
(starlet-sram-write32 #x30C #xE59F0194) ; LDR R0, =0xD0300040
(starlet-sram-write32 #x310 #xE58B0000) ; NAND Page Read exec (30h, IRQ, 64B)
(starlet-sram-write32 #x314 #xE59F0190) ; LDR R0, =0x89CAFE01
(starlet-sram-write32 #x318 #xE5890058) ; STR R0, [R9, #0x58] (done)
(starlet-sram-write32 #x31C #xEAFFFFFE) ; B . (halt)
(starlet-sram-write32 #x320 #xE3A01000) ; CS=0
(starlet-sram-write32 #x324 #xE58A10E0) ; HW_GPIO_OUT=0
(starlet-sram-write32 #x328 #xE3A0300A) ; 10 bits
(starlet-sram-write32 #x32C #xE3A01B01) ; CS=1
(starlet-sram-write32 #x330 #xE2437001) ; shift = R3 - 1
(starlet-sram-write32 #x334 #xE1A00732) ; MOV R0, R2, LSR R7
(starlet-sram-write32 #x338 #xE3100001) ; TST R0, #1
(starlet-sram-write32 #x33C #x13811A01) ; ORRNE R1, R1, #0x1000 (MOSI=1)
(starlet-sram-write32 #x340 #xE58A10E0) ; CLK=0, MOSI
(starlet-sram-write32 #x344 #xE3811B02) ; CLK=1
(starlet-sram-write32 #x348 #xE58A10E0) ; rising CLK edge
(starlet-sram-write32 #x34C #xE2533001) ; SUBS R3, R3, #1
(starlet-sram-write32 #x350 #x1AFFFFF5) ; BNE s10_loop
(starlet-sram-write32 #x354 #xE12FFF1E) ; BX LR
(starlet-sram-write32 #x358 #xE3A03010) ; 16 bits
(starlet-sram-write32 #x35C #xE3A01B01) ; CS=1
(starlet-sram-write32 #x360 #xE2437001) ; shift = R3 - 1
(starlet-sram-write32 #x364 #xE1A00735) ; MOV R0, R5, LSR R7
(starlet-sram-write32 #x368 #xE3100001) ; TST R0, #1
(starlet-sram-write32 #x36C #x13811A01) ; ORRNE R1, R1, #0x1000 (MOSI=1)
(starlet-sram-write32 #x370 #xE58A10E0) ; CLK=0, MOSI
(starlet-sram-write32 #x374 #xE3811B02) ; CLK=1
(starlet-sram-write32 #x378 #xE58A10E0) ; rising CLK edge
(starlet-sram-write32 #x37C #xE2533001) ; SUBS R3, R3, #1
(starlet-sram-write32 #x380 #x1AFFFFF5) ; BNE s16_loop
(starlet-sram-write32 #x384 #xE59A60E8) ; LDR R6, [R10, #0xE8] (HW_GPIO_IN)
(starlet-sram-write32 #x388 #xE1A066A6) ; LSR R6, R6, #13 (MISO)
(starlet-sram-write32 #x38C #xE2066001) ; AND R6, R6, #1
(starlet-sram-write32 #x390 #xE3A01000) ; CS=0
(starlet-sram-write32 #x394 #xE58A10E0) ; HW_GPIO_OUT=0
(starlet-sram-write32 #x398 #xE12FFF1E) ; BX LR
(starlet-sram-write32 #x39C #xE1A0B00E) ; save LR in R11
(starlet-sram-write32 #x3A0 #xE3842C03) ; READ = 0x300 | addr
(starlet-sram-write32 #x3A4 #xEBFFFFDD) ; BL seeprom_send10
(starlet-sram-write32 #x3A8 #xE3A05000) ; result = 0
(starlet-sram-write32 #x3AC #xE3A03010) ; 16 bits
(starlet-sram-write32 #x3B0 #xE3A01B01) ; CS=1, CLK=0
(starlet-sram-write32 #x3B4 #xE58A10E0) ; CLK=0
(starlet-sram-write32 #x3B8 #xE3811B02) ; CLK=1
(starlet-sram-write32 #x3BC #xE58A10E0) ; rising CLK edge
(starlet-sram-write32 #x3C0 #xE59A00E8) ; read HW_GPIO_IN
(starlet-sram-write32 #x3C4 #xE1A006A0) ; LSR #13
(starlet-sram-write32 #x3C8 #xE2000001) ; mask MISO
(starlet-sram-write32 #x3CC #xE1A05085) ; LSL R5, #1
(starlet-sram-write32 #x3D0 #xE1855000) ; ORR R5, R5, R0
(starlet-sram-write32 #x3D4 #xE2533001) ; SUBS R3, #1
(starlet-sram-write32 #x3D8 #x1AFFFFF4) ; BNE sr_loop
(starlet-sram-write32 #x3DC #xE3A01000) ; CS=0
(starlet-sram-write32 #x3E0 #xE58A10E0) ; HW_GPIO_OUT=0
(starlet-sram-write32 #x3E4 #xE12FFF1B) ; BX R11
(starlet-sram-write32 #x3E8 #xE1A0B00E) ; save LR in R11
(starlet-sram-write32 #x3EC #xE3842D0A) ; WRITE = 0x280 | addr
(starlet-sram-write32 #x3F0 #xEBFFFFCA) ; BL seeprom_send10
(starlet-sram-write32 #x3F4 #xEBFFFFD7) ; BL seeprom_send16
(starlet-sram-write32 #x3F8 #xE12FFF1B) ; BX R11
(starlet-sram-write32 #x3FC #xE1A0B00E) ; save LR in R11
(starlet-sram-write32 #x400 #xE59F20A8) ; WRAL = 0x220 (100 01 00000)
(starlet-sram-write32 #x404 #xEBFFFFC5) ; BL seeprom_send10
(starlet-sram-write32 #x408 #xEBFFFFD2) ; BL seeprom_send16
(starlet-sram-write32 #x40C #xE12FFF1B) ; BX R11
(starlet-sram-write32 #x410 #x0D800000) ; lit 0x0D800000
(starlet-sram-write32 #x414 #x0D400600) ; lit 0x0D400600
(starlet-sram-write32 #x418 #x00000260) ; lit 0x00000260
(starlet-sram-write32 #x41C #x00001234) ; lit 0x00001234
(starlet-sram-write32 #x420 #x00000200) ; lit 0x00000200
(starlet-sram-write32 #x424 #x0000DEAD) ; lit 0x0000DEAD
(starlet-sram-write32 #x428 #x0000A55A) ; lit 0x0000A55A
(starlet-sram-write32 #x42C #x00000240) ; lit 0x00000240
(starlet-sram-write32 #x430 #x00000380) ; lit 0x00000380
(starlet-sram-write32 #x434 #x0D010000) ; lit 0x0D010000
(starlet-sram-write32 #x438 #x0D020000) ; lit 0x0D020000
(starlet-sram-write32 #x43C #x0D030000) ; lit 0x0D030000
(starlet-sram-write32 #x440 #x01020304) ; lit 0x01020304
(starlet-sram-write32 #x444 #x05060708) ; lit 0x05060708
(starlet-sram-write32 #x448 #x090A0B0C) ; lit 0x090A0B0C
(starlet-sram-write32 #x44C #x0D0E0F10) ; lit 0x0D0E0F10
(starlet-sram-write32 #x450 #xFFFFFFFF) ; lit 0xFFFFFFFF
(starlet-sram-write32 #x454 #x0D400800) ; lit 0x0D400800
(starlet-sram-write32 #x458 #x0D400880) ; lit 0x0D400880
(starlet-sram-write32 #x45C #xD0000001) ; lit 0xD0000001
(starlet-sram-write32 #x460 #xD4000001) ; lit 0xD4000001
(starlet-sram-write32 #x464 #x0D400900) ; lit 0x0D400900
(starlet-sram-write32 #x468 #xD0000003) ; lit 0xD0000003
(starlet-sram-write32 #x46C #x0D400980) ; lit 0x0D400980
(starlet-sram-write32 #x470 #xD8000001) ; lit 0xD8000001
(starlet-sram-write32 #x474 #xDC000001) ; lit 0xDC000001
(starlet-sram-write32 #x478 #x0D400A00) ; lit 0x0D400A00
(starlet-sram-write32 #x47C #xC0000003) ; lit 0xC0000003
(starlet-sram-write32 #x480 #x67452301) ; lit 0x67452301
(starlet-sram-write32 #x484 #xEFCDAB89) ; lit 0xEFCDAB89
(starlet-sram-write32 #x488 #x98BADCFE) ; lit 0x98BADCFE
(starlet-sram-write32 #x48C #x10325476) ; lit 0x10325476
(starlet-sram-write32 #x490 #xC3D2E1F0) ; lit 0xC3D2E1F0
(starlet-sram-write32 #x494 #xC0000000) ; lit 0xC0000000
(starlet-sram-write32 #x498 #x80800000) ; lit 0x80800000
(starlet-sram-write32 #x49C #xC8100040) ; lit 0xC8100040
(starlet-sram-write32 #x4A0 #x0D400A80) ; lit 0x0D400A80
(starlet-sram-write32 #x4A4 #x80000000) ; lit 0x80000000
(starlet-sram-write32 #x4A8 #xD0300040) ; lit 0xD0300040
(starlet-sram-write32 #x4AC #x89CAFE01) ; lit 0x89CAFE01
(starlet-sram-write32 #x4B0 #x00000220) ; lit 0x00000220

;; Run Starlet until done sentinel appears or budget expires.
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 60000)
                   (/= (starlet-sram-read32 #x658) #x89CAFE01))
        do (starlet-step 500)
           (setq steps (+ steps 500))))

;; Verify 64-byte buffer equalities between SRAM offsets.
(let ((ct-match 0) (dec-match 0) (dma-match 0) (nand-match 0))
  (declare (type u32 ct-match dec-match dma-match nand-match))
  (dotimes (i 16)
    (let ((off (ash i 2)))
      (declare (type u32 off))
      (when (= (starlet-sram-read32 (+ #x880 off)) (starlet-sram-read32 (+ #x900 off)))
        (setq ct-match (+ ct-match 1)))
      (when (= (starlet-sram-read32 (+ #x800 off)) (starlet-sram-read32 (+ #x980 off)))
        (setq dec-match (+ dec-match 1)))
      (when (= (starlet-sram-read32 (+ #x800 off)) (starlet-sram-read32 (+ #xA00 off)))
        (setq dma-match (+ dma-match 1)))
      (when (= (starlet-sram-read32 (+ #x880 off)) (starlet-sram-read32 (+ #xA80 off)))
        (setq nand-match (+ nand-match 1)))))
  (format t "seeprom-wral: miso=~D w0=~4,'0X w63=~4,'0X w127=~4,'0X~%"
          (starlet-sram-read32 #x600)
          (starlet-sram-read32 #x604)
          (starlet-sram-read32 #x608)
          (starlet-sram-read32 #x60C))
  (format t "seeprom-wral-lock: w0=~4,'0X w127=~4,'0X~%"
          (starlet-sram-read32 #x610)
          (starlet-sram-read32 #x614))
  (format t "seeprom-wr-eral: w5=~4,'0X w6=~4,'0X lock0=~4,'0X lock5=~4,'0X e0=~4,'0X e5=~4,'0X e127=~4,'0X~%"
          (starlet-sram-read32 #x618)
          (starlet-sram-read32 #x61C)
          (starlet-sram-read32 #x620)
          (starlet-sram-read32 #x624)
          (starlet-sram-read32 #x628)
          (starlet-sram-read32 #x62C)
          (starlet-sram-read32 #x630))
  (format t "seeprom-erase: w0=~4,'0X w1=~4,'0X~%"
          (starlet-sram-read32 #x634)
          (starlet-sram-read32 #x638))
  (format t "crypto-pipe: key-ro=~D aes-irq=~D src1=~8,'0X dst2=~8,'0X sha-irq=~D sha-otp=~D nand-irq=~D~%"
          (starlet-sram-read32 #x63C)
          (starlet-sram-read32 #x640)
          (starlet-sram-read32 #x644)
          (starlet-sram-read32 #x648)
          (starlet-sram-read32 #x64C)
          (starlet-sram-read32 #x650)
          (starlet-sram-read32 #x654))
  (format t "verify: ct=~D dec=~D dma=~D nand=~D done=~8,'0X unk=~D~%"
          ct-match dec-match dma-match nand-match
          (starlet-sram-read32 #x658)
          sys.gc::*io-unknown-count*))
