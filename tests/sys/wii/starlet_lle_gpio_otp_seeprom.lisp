;;;; starlet_lle_gpio_otp_seeprom.lisp - Wii LLE Slice 16: Hollywood GPIO/GPIOB, 93C56 SEEPROM bit-bang write/lockout, OTP & clock/reset/version verification.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; Disable boot0 ROM so FFFF0000h exposes Starlet SRAM offset 0.
(sys.gc::hw-write32 #x18C #x1000)

;; Seed SEEPROM word 3 and OTP slot 10 before Starlet runs.
(starlet-set-seeprom-word 3 #xCAFE)
(starlet-set-otp-word 10 #xA1B2C3D4)

;; Vector table at FFFF0000h (Starlet SRAM offset 0):
(starlet-sram-write32 #x000 #xEA000006) ; Reset -> B 0x20
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UNDEF -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; SVC -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; DABT -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; RSVD -> B .
(starlet-sram-write32 #x018 #xEAFFFFFE) ; IRQ -> B .
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ -> B .

;; Main Starlet ARM926EJ-S program at FFFF0020h:
;;   1. SEEPROM (HW_GPIO 0D8000E0h-0D8000E8h): read w3 (CAFE), locked write DEAD (still CAFE),
;;      EWEN + write 5AA5 -> read 5AA5, EWDS + locked ERASE (still 5AA5), EWEN + ERASE -> FFFF.
;;   2. OTP (0D8001ECh/0D8001F0h): read NG ID slot 9 (04030201), RO write ignored,
;;      CMD without bit 31 does not latch, read slot 10 (A1B2C3D4).
;;   3. HW_VERSION (0D800214h RO 00000021), HW_RESETS (0D800194h default FFFFFFFF), HW_CLOCKS (0D800190h).
(starlet-sram-write32 #x020 #xE59FA238) ; LDR R10, =0D800000h (HW_BASE)
(starlet-sram-write32 #x024 #xE59F9238) ; LDR R9,  =0D400400h (SRAM_OUT)
(starlet-sram-write32 #x028 #xE3A00C1C) ; MOV R0, #0x1C00
(starlet-sram-write32 #x02C #xE58A00E4) ; STR R0, [R10, #0xE4] (HW_GPIO_DIR)
(starlet-sram-write32 #x030 #xE3A04003) ; MOV R4, #3
(starlet-sram-write32 #x034 #xEB00004A) ; BL seeprom_read
(starlet-sram-write32 #x038 #xE5895000) ; STR R5, [R9, #0x00] (w3 init -> CAFE)
(starlet-sram-write32 #x03C #xE3A04003) ; MOV R4, #3
(starlet-sram-write32 #x040 #xE59F5220) ; LDR R5, =0000DEADh
(starlet-sram-write32 #x044 #xEB000064) ; BL seeprom_write (locked)
(starlet-sram-write32 #x048 #xEB000045) ; BL seeprom_read
(starlet-sram-write32 #x04C #xE5895004) ; STR R5, [R9, #0x04] (w3 lock -> CAFE)
(starlet-sram-write32 #x050 #xE59F2214) ; LDR R2, =00000260h (EWEN)
(starlet-sram-write32 #x054 #xEB000031) ; BL seeprom_send10 (EWEN)
(starlet-sram-write32 #x058 #xE3A04003) ; MOV R4, #3
(starlet-sram-write32 #x05C #xE59F520C) ; LDR R5, =00005AA5h
(starlet-sram-write32 #x060 #xEB00005D) ; BL seeprom_write (5AA5)
(starlet-sram-write32 #x064 #xEB00003E) ; BL seeprom_read
(starlet-sram-write32 #x068 #xE5895008) ; STR R5, [R9, #0x08] (w3 wr -> 5AA5)
(starlet-sram-write32 #x06C #xE59F2200) ; LDR R2, =00000200h (EWDS)
(starlet-sram-write32 #x070 #xEB00002A) ; BL seeprom_send10 (EWDS)
(starlet-sram-write32 #x074 #xE59F21FC) ; LDR R2, =00000383h (ERASE 3)
(starlet-sram-write32 #x078 #xEB000028) ; BL seeprom_send10 (ERASE locked)
(starlet-sram-write32 #x07C #xEB000038) ; BL seeprom_read
(starlet-sram-write32 #x080 #xE589500C) ; STR R5, [R9, #0x0C] (w3 erase-lock -> 5AA5)
(starlet-sram-write32 #x084 #xE59F21E0) ; LDR R2, =00000260h (EWEN)
(starlet-sram-write32 #x088 #xEB000024) ; BL seeprom_send10 (EWEN)
(starlet-sram-write32 #x08C #xE59F21E4) ; LDR R2, =00000383h (ERASE 3)
(starlet-sram-write32 #x090 #xEB000022) ; BL seeprom_send10 (ERASE 3)
(starlet-sram-write32 #x094 #xEB000032) ; BL seeprom_read
(starlet-sram-write32 #x098 #xE5895010) ; STR R5, [R9, #0x10] (w3 erased -> FFFF)
(starlet-sram-write32 #x09C #xE59F01D8) ; LDR R0, =80000009h (OTP slot 9 NG ID)
(starlet-sram-write32 #x0A0 #xE58A01EC) ; STR R0, [R10, #0x1EC] (HW_OTP_CMD)
(starlet-sram-write32 #x0A4 #xE59A11F0) ; LDR R1, [R10, #0x1F0] (HW_OTP_DATA -> 04030201)
(starlet-sram-write32 #x0A8 #xE5891014) ; STR R1, [R9, #0x14] (otp9)
(starlet-sram-write32 #x0AC #xE59F01CC) ; LDR R0, =CAFEBABEh
(starlet-sram-write32 #x0B0 #xE58A01F0) ; STR R0, [R10, #0x1F0] (OTP_DATA RO write ignored)
(starlet-sram-write32 #x0B4 #xE59A21F0) ; LDR R2, [R10, #0x1F0] (still 04030201)
(starlet-sram-write32 #x0B8 #xE5892018) ; STR R2, [R9, #0x18] (otp-ro)
(starlet-sram-write32 #x0BC #xE3A0000A) ; MOV R0, #0x0A (bit 31 = 0, no latch)
(starlet-sram-write32 #x0C0 #xE58A01EC) ; STR R0, [R10, #0x1EC]
(starlet-sram-write32 #x0C4 #xE59A31F0) ; LDR R3, [R10, #0x1F0] (still 04030201)
(starlet-sram-write32 #x0C8 #xE589301C) ; STR R3, [R9, #0x1C] (otp-nolatch)
(starlet-sram-write32 #x0CC #xE59F01B0) ; LDR R0, =8000000Ah (OTP slot 10)
(starlet-sram-write32 #x0D0 #xE58A01EC) ; STR R0, [R10, #0x1EC]
(starlet-sram-write32 #x0D4 #xE59A61F0) ; LDR R6, [R10, #0x1F0] (A1B2C3D4)
(starlet-sram-write32 #x0D8 #xE5896020) ; STR R6, [R9, #0x20] (otp10)
(starlet-sram-write32 #x0DC #xE59A0214) ; LDR R0, [R10, #0x214] (HW_VERSION -> 00000021)
(starlet-sram-write32 #x0E0 #xE5890024) ; STR R0, [R9, #0x24] (ver-pre)
(starlet-sram-write32 #x0E4 #xE59F019C) ; LDR R0, =DEADBEEFh
(starlet-sram-write32 #x0E8 #xE58A0214) ; STR R0, [R10, #0x214] (HW_VERSION RO ignored)
(starlet-sram-write32 #x0EC #xE59A0214) ; LDR R0, [R10, #0x214] (still 00000021)
(starlet-sram-write32 #x0F0 #xE5890028) ; STR R0, [R9, #0x28] (ver-post)
(starlet-sram-write32 #x0F4 #xE59A0194) ; LDR R0, [R10, #0x194] (HW_RESETS default -> FFFFFFFF)
(starlet-sram-write32 #x0F8 #xE589002C) ; STR R0, [R9, #0x2C] (rst-def)
(starlet-sram-write32 #x0FC #xE3A00043) ; MOV R0, #0x43
(starlet-sram-write32 #x100 #xE58A0190) ; STR R0, [R10, #0x190] (HW_CLOCKS)
(starlet-sram-write32 #x104 #xE59A0190) ; LDR R0, [R10, #0x190]
(starlet-sram-write32 #x108 #xE5890030) ; STR R0, [R9, #0x30] (clk)
(starlet-sram-write32 #x10C #xE59F0178) ; LDR R0, =FFFFFFDFh
(starlet-sram-write32 #x110 #xE58A0194) ; STR R0, [R10, #0x194] (HW_RESETS)
(starlet-sram-write32 #x114 #xE59A0194) ; LDR R0, [R10, #0x194]
(starlet-sram-write32 #x118 #xE5890034) ; STR R0, [R9, #0x34] (rst)
(starlet-sram-write32 #x11C #xEAFFFFFE) ; B . (done)
;; Subroutine seeprom_send10 (R2 = 10-bit cmd)
(starlet-sram-write32 #x120 #xE3A01000) ; MOV R1, #0 (CS=0)
(starlet-sram-write32 #x124 #xE58A10E0) ; STR R1, [R10, #0xE0]
(starlet-sram-write32 #x128 #xE3A0300A) ; MOV R3, #10 bits
(starlet-sram-write32 #x12C #xE3A01C04) ; MOV R1, #0x400 (CS=1)
(starlet-sram-write32 #x130 #xE3120C02) ; TST R2, #0x200
(starlet-sram-write32 #x134 #x13811C10) ; ORRNE R1, R1, #0x1000 (MOSI=1)
(starlet-sram-write32 #x138 #xE58A10E0) ; STR R1, [R10, #0xE0] (CLK=0)
(starlet-sram-write32 #x13C #xE3811C08) ; ORR R1, R1, #0x800 (CLK=1)
(starlet-sram-write32 #x140 #xE58A10E0) ; STR R1, [R10, #0xE0] (rising CLK)
(starlet-sram-write32 #x144 #xE3C11C08) ; BIC R1, R1, #0x800 (CLK=0)
(starlet-sram-write32 #x148 #xE58A10E0) ; STR R1, [R10, #0xE0] (falling CLK)
(starlet-sram-write32 #x14C #xE1A02082) ; LSL R2, R2, #1
(starlet-sram-write32 #x150 #xE2533001) ; SUBS R3, R3, #1
(starlet-sram-write32 #x154 #x1AFFFFF4) ; BNE send10_loop
(starlet-sram-write32 #x158 #xE3A01000) ; MOV R1, #0 (CS=0)
(starlet-sram-write32 #x15C #xE58A10E0) ; STR R1, [R10, #0xE0]
(starlet-sram-write32 #x160 #xE12FFF1E) ; BX LR
;; Subroutine seeprom_read (R4 = addr -> R5 = 16-bit word)
(starlet-sram-write32 #x164 #xE3A01000) ; MOV R1, #0 (CS=0)
(starlet-sram-write32 #x168 #xE58A10E0) ; STR R1, [R10, #0xE0]
(starlet-sram-write32 #x16C #xE3842C03) ; ORR R2, R4, #0x300 (READ)
(starlet-sram-write32 #x170 #xE3A0300A) ; MOV R3, #10
(starlet-sram-write32 #x174 #xE3A01C04) ; MOV R1, #0x400 (CS=1)
(starlet-sram-write32 #x178 #xE3120C02) ; TST R2, #0x200
(starlet-sram-write32 #x17C #x13811C10) ; ORRNE R1, R1, #0x1000
(starlet-sram-write32 #x180 #xE58A10E0) ; STR R1, [R10, #0xE0]
(starlet-sram-write32 #x184 #xE3811C08) ; ORR R1, R1, #0x800
(starlet-sram-write32 #x188 #xE58A10E0) ; STR R1, [R10, #0xE0]
(starlet-sram-write32 #x18C #xE3C11C08) ; BIC R1, R1, #0x800
(starlet-sram-write32 #x190 #xE58A10E0) ; STR R1, [R10, #0xE0]
(starlet-sram-write32 #x194 #xE1A02082) ; LSL R2, R2, #1
(starlet-sram-write32 #x198 #xE2533001) ; SUBS R3, R3, #1
(starlet-sram-write32 #x19C #x1AFFFFF4) ; BNE rd_cmd
(starlet-sram-write32 #x1A0 #xE3A05000) ; MOV R5, #0
(starlet-sram-write32 #x1A4 #xE3A03010) ; MOV R3, #16
(starlet-sram-write32 #x1A8 #xE3A01C0C) ; MOV R1, #0xC00 (CS=1, CLK=1)
(starlet-sram-write32 #x1AC #xE58A10E0) ; STR R1, [R10, #0xE0]
(starlet-sram-write32 #x1B0 #xE59A60E8) ; LDR R6, [R10, #0xE8] (HW_GPIO_IN)
(starlet-sram-write32 #x1B4 #xE1A05085) ; LSL R5, R5, #1
(starlet-sram-write32 #x1B8 #xE3160C20) ; TST R6, #0x2000 (MISO)
(starlet-sram-write32 #x1BC #x13855001) ; ORRNE R5, R5, #1
(starlet-sram-write32 #x1C0 #xE3A01C04) ; MOV R1, #0x400 (CS=1, CLK=0)
(starlet-sram-write32 #x1C4 #xE58A10E0) ; STR R1, [R10, #0xE0]
(starlet-sram-write32 #x1C8 #xE2533001) ; SUBS R3, R3, #1
(starlet-sram-write32 #x1CC #x1AFFFFF5) ; BNE rd_data
(starlet-sram-write32 #x1D0 #xE3A01000) ; MOV R1, #0 (CS=0)
(starlet-sram-write32 #x1D4 #xE58A10E0) ; STR R1, [R10, #0xE0]
(starlet-sram-write32 #x1D8 #xE12FFF1E) ; BX LR
;; Subroutine seeprom_write (R4 = addr, R5 = 16-bit word)
(starlet-sram-write32 #x1DC #xE3A01000) ; MOV R1, #0 (CS=0)
(starlet-sram-write32 #x1E0 #xE58A10E0) ; STR R1, [R10, #0xE0]
(starlet-sram-write32 #x1E4 #xE3842D0A) ; ORR R2, R4, #0x280 (WRITE)
(starlet-sram-write32 #x1E8 #xE3A0300A) ; MOV R3, #10
(starlet-sram-write32 #x1EC #xE3A01C04) ; MOV R1, #0x400 (CS=1)
(starlet-sram-write32 #x1F0 #xE3120C02) ; TST R2, #0x200
(starlet-sram-write32 #x1F4 #x13811C10) ; ORRNE R1, R1, #0x1000
(starlet-sram-write32 #x1F8 #xE58A10E0) ; STR R1, [R10, #0xE0]
(starlet-sram-write32 #x1FC #xE3811C08) ; ORR R1, R1, #0x800
(starlet-sram-write32 #x200 #xE58A10E0) ; STR R1, [R10, #0xE0]
(starlet-sram-write32 #x204 #xE3C11C08) ; BIC R1, R1, #0x800
(starlet-sram-write32 #x208 #xE58A10E0) ; STR R1, [R10, #0xE0]
(starlet-sram-write32 #x20C #xE1A02082) ; LSL R2, R2, #1
(starlet-sram-write32 #x210 #xE2533001) ; SUBS R3, R3, #1
(starlet-sram-write32 #x214 #x1AFFFFF4) ; BNE wr_cmd
(starlet-sram-write32 #x218 #xE3A03010) ; MOV R3, #16
(starlet-sram-write32 #x21C #xE3A01C04) ; MOV R1, #0x400 (CS=1)
(starlet-sram-write32 #x220 #xE3150C80) ; TST R5, #0x8000
(starlet-sram-write32 #x224 #x13811C10) ; ORRNE R1, R1, #0x1000
(starlet-sram-write32 #x228 #xE58A10E0) ; STR R1, [R10, #0xE0]
(starlet-sram-write32 #x22C #xE3811C08) ; ORR R1, R1, #0x800
(starlet-sram-write32 #x230 #xE58A10E0) ; STR R1, [R10, #0xE0]
(starlet-sram-write32 #x234 #xE3C11C08) ; BIC R1, R1, #0x800
(starlet-sram-write32 #x238 #xE58A10E0) ; STR R1, [R10, #0xE0]
(starlet-sram-write32 #x23C #xE1A05085) ; LSL R5, R5, #1
(starlet-sram-write32 #x240 #xE2533001) ; SUBS R3, R3, #1
(starlet-sram-write32 #x244 #x1AFFFFF4) ; BNE wr_data
(starlet-sram-write32 #x248 #xE3A01000) ; MOV R1, #0 (CS=0)
(starlet-sram-write32 #x24C #xE58A10E0) ; STR R1, [R10, #0xE0]
(starlet-sram-write32 #x250 #xE12FFF1E) ; BX LR
(starlet-sram-write32 #x254 #xE1A00000) ; NOP
(starlet-sram-write32 #x258 #xE1A00000) ; NOP
(starlet-sram-write32 #x25C #xE1A00000) ; NOP
;; Literal pool at FFFF0260h:
(starlet-sram-write32 #x260 #x0D800000) ; HW_BASE
(starlet-sram-write32 #x264 #x0D400400) ; SRAM_OUT
(starlet-sram-write32 #x268 #x0000DEAD) ; LOCKED_WR
(starlet-sram-write32 #x26C #x00000260) ; CMD_EWEN
(starlet-sram-write32 #x270 #x00005AA5) ; NEW_WORD
(starlet-sram-write32 #x274 #x00000200) ; CMD_EWDS
(starlet-sram-write32 #x278 #x00000383) ; CMD_ERASE3
(starlet-sram-write32 #x27C #x80000009) ; OTP_CMD_9
(starlet-sram-write32 #x280 #xCAFEBABE) ; OTP_RO_WR
(starlet-sram-write32 #x284 #x8000000A) ; OTP_CMD_10
(starlet-sram-write32 #x288 #xDEADBEEF) ; VER_RO_WR
(starlet-sram-write32 #x28C #xFFFFFFDF) ; RST_NEW

(starlet-step 3000)

;; HW_GPIOB (0D8000C0h-0D8000D4h) direction masking, RO IN, external edge IRQ & W1C ack.
(starlet-phys-write32 #x0D800038 #xFFFFFFFF)
(starlet-phys-write32 #x0D80003C #x00000400) ; +hw-irq-gpio+
(starlet-phys-write32 #x0D8000C4 #x00000002) ; pin 1 output, pin 0 input
(starlet-phys-write32 #x0D8000C0 #x00000003) ; OUT bits 0 & 1
(starlet-phys-write32 #x0D8000C8 #xDEADBEEF) ; RO IN write ignored
(let ((in0 (starlet-phys-read32 #x0D8000C8)))
  (starlet-phys-write32 #x0D8000CC #x00000001) ; INTLVL active high on pin 0
  (starlet-phys-write32 #x0D8000D4 #x00000001) ; INTMASK pin 0
  (sys.gc::hw-gpiob-drive #x00000001 #x00000001)
  (let ((in1 (starlet-phys-read32 #x0D8000C8))
        (flg (starlet-phys-read32 #x0D8000D0))
        (irq (starlet-phys-read32 #x0D800038)))
    (starlet-phys-write32 #x0D8000D0 #x00000001) ; W1C INTFLAG
    (format t "gpiob: in0 ~8,'0X in1 ~8,'0X flg ~8,'0X irq ~8,'0X ack ~8,'0X~%"
            in0 in1 flg irq (starlet-phys-read32 #x0D800038))))

(format t "seeprom: init ~4,'0X lock ~4,'0X wr ~4,'0X elock ~4,'0X er ~4,'0X~%"
        (starlet-sram-read32 #x400)
        (starlet-sram-read32 #x404)
        (starlet-sram-read32 #x408)
        (starlet-sram-read32 #x40C)
        (starlet-sram-read32 #x410))
(format t "otp: ng ~8,'0X ro ~8,'0X nolatch ~8,'0X s10 ~8,'0X~%"
        (starlet-sram-read32 #x414)
        (starlet-sram-read32 #x418)
        (starlet-sram-read32 #x41C)
        (starlet-sram-read32 #x420))
(format t "sys: ver ~8,'0X/~8,'0X rst-def ~8,'0X clk ~8,'0X rst ~8,'0X~%"
        (starlet-sram-read32 #x424)
        (starlet-sram-read32 #x428)
        (starlet-sram-read32 #x42C)
        (starlet-sram-read32 #x430)
        (starlet-sram-read32 #x434))
(format t "err: starlet-unmapped ~D gc-unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*gc-unmapped* sys.gc::*io-unknown-count*)
