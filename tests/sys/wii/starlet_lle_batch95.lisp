;;;; starlet_lle_batch95.lisp - Wii LLE Batch 95: Coupled live Starlet + Broadway end-to-end
;;;; encrypted disc-cluster read -> HW_AES-128-CBC decrypt -> HW_SHA-1 verify over HW_IPC.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED against live Hollywood hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Release Broadway and configure BATs:
;;   IBAT0/DBAT0: 80000000h -> MEM1 00000000h (256 MiB)
;;   DBAT1:       90000000h -> MEM2 10000000h (256 MiB)
;;   DBAT2:       CD000000h -> Hollywood MMIO 0D000000h (16 MiB, CI/G)
(sys.gc::hw-write32-raw #x194 #xFFFFFFFF)
(sys.gc::hw-write32-raw #x004 #x00000010) ; HW_IPC_PPCCTRL.IY1 = 1
(sys.gc::hw-write32-raw #x034 sys.gc::+hw-irq-ipc+) ; HW_PPCIRQMASK = IPC
(let ((cpu sys.gc::*cpu*))
  (setf (aref (sys.gc::ppu-spr cpu) 528) #x80001FFF  ; IBAT0U
        (aref (sys.gc::ppu-spr cpu) 529) #x00000002  ; IBAT0L
        (aref (sys.gc::ppu-spr cpu) 536) #x80001FFF  ; DBAT0U
        (aref (sys.gc::ppu-spr cpu) 537) #x00000002  ; DBAT0L
        (aref (sys.gc::ppu-spr cpu) 538) #x90001FFF  ; DBAT1U
        (aref (sys.gc::ppu-spr cpu) 539) #x10000002  ; DBAT1L
        (aref (sys.gc::ppu-spr cpu) 540) #xCD0001FF  ; DBAT2U
        (aref (sys.gc::ppu-spr cpu) 541) #x0D00002A  ; DBAT2L
        (sys.gc::ppu-msr cpu) #x00000030             ; IR | DR
        (sys.gc::ppu-pc cpu)  #x80003100
        (aref (sys.gc::ppu-gpr cpu) 3) 0
        (aref (sys.gc::ppu-gpr cpu) 4) 0
        (aref (sys.gc::ppu-gpr cpu) 5) 0
        (aref (sys.gc::ppu-gpr cpu) 6) 0
        (aref (sys.gc::ppu-gpr cpu) 7) #xFFFFFFFF))

;; === Broadway PPC32 program at 80003100h (PA 00003100h) ===
(sys.gc::gc-write32 #x00003100 #x3D409001) ; lis r10, 0x9001 (IPC_REQ 90010000h)
(sys.gc::gc-write32 #x00003104 #x3D60CD80) ; lis r11, 0xCD80 (HW_IPC CD800000h)
(sys.gc::gc-write32 #x00003108 #x3D809002) ; lis r12, 0x9002
(sys.gc::gc-write32 #x0000310C #x618C1000) ; ori r12, r12, 0x1000 (DST 90021000h)
(sys.gc::gc-write32 #x00003110 #x39000006) ; li r8, 6
(sys.gc::gc-write32 #x00003114 #x910A0000) ; stw r8, 0(r10)
(sys.gc::gc-write32 #x00003118 #x3D001002) ; lis r8, 0x1002
(sys.gc::gc-write32 #x0000311C #x910A0004) ; stw r8, 4(r10)
(sys.gc::gc-write32 #x00003120 #x61081000) ; ori r8, r8, 0x1000
(sys.gc::gc-write32 #x00003124 #x910A0008) ; stw r8, 8(r10)
(sys.gc::gc-write32 #x00003128 #x3D005DB8) ; lis r8, 0x5DB8
(sys.gc::gc-write32 #x0000312C #x6108BF84) ; ori r8, r8, 0xBF84
(sys.gc::gc-write32 #x00003130 #x910A000C) ; stw r8, 12(r10)
(sys.gc::gc-write32 #x00003134 #x3D001001) ; lis r8, 0x1001
(sys.gc::gc-write32 #x00003138 #x910B0000) ; stw r8, 0(r11) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x0000313C #x39000011) ; li r8, 0x11
(sys.gc::gc-write32 #x00003140 #x910B0004) ; stw r8, 4(r11) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003144 #x810B0004) ; lwz r8, 4(r11) (poll Y1)
(sys.gc::gc-write32 #x00003148 #x71080004) ; andi. r8, r8, 4
(sys.gc::gc-write32 #x0000314C #x4182FFF8) ; beq poll_y1
(sys.gc::gc-write32 #x00003150 #x806C0000) ; lwz r3, 0(r12) (PT[0] = 57494944h)
(sys.gc::gc-write32 #x00003154 #x808C0004) ; lwz r4, 4(r12) (PT[1] = 49534330h)
(sys.gc::gc-write32 #x00003158 #x80AC000C) ; lwz r5, 12(r12) (PT[3] = DEADBEEFh)
(sys.gc::gc-write32 #x0000315C #x80CA0104) ; lwz r6, 0x104(r10) (reply H0 = 5DB8BF84h)
(sys.gc::gc-write32 #x00003160 #x80EA0100) ; lwz r7, 0x100(r10) (reply status = 0)
(sys.gc::gc-write32 #x00003164 #x48000000) ; b .

;; === Starlet high vector table (HIVECS FFFF0000h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x10000000) ; INIT
(starlet-sram-write32  #x18 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x38
(starlet-sram-write32  #x38 #x10000100) ; IRQ_HANDLER

;; === Clear IPC descriptor / reply / stats / output staging in MEM2 ===
(dotimes (i #x100)
  (mem-write 32 (+ #x10010000 (ash i 2)) 0 :le))
(dotimes (i #x20)
  (mem-write 32 (+ #x10021000 (ash i 2)) 0 :le))

;; === Starlet L1 MMU page table at 10008000h (1 MiB identity sections, AP=11 RW, domain 0) ===
(dotimes (i 4096)
  (mem-write 32 (+ #x10008000 (ash i 2)) 0 :le))
(mem-write 32 (+ #x10008000 (ash #x0D0 2)) #x0D000C12 :le) ; HW_AES / HW_SHA MMIO
(mem-write 32 (+ #x10008000 (ash #x0D8 2)) #x0D800C12 :le) ; HW_IPC / HW_ARMIRQ MMIO
(mem-write 32 (+ #x10008000 (ash #x100 2)) #x10000C12 :le) ; MEM2 code/stack/IPC/payload
(mem-write 32 (+ #x10008000 (ash #xFFF 2)) #xFFF00C12 :le) ; HIVECS Boot0/SRAM

;; === Seed encrypted 2-block (32B) disc cluster @ 10020000h (AES-128-CBC) ===
;; Plaintext (BE): 57494944 49534330 00000001 DEADBEEF C0DECAFE 11223344 55667788 CAFEBABE
;; SHA-1 H0..H4:   5DB8BF84 01CEC6DB 8A0C6A1B B1F8667F 33F4AEA9
(sys.gc::gc-write8 #x10020000 #x1C)
(sys.gc::gc-write8 #x10020001 #xAC)
(sys.gc::gc-write8 #x10020002 #xDE)
(sys.gc::gc-write8 #x10020003 #x60)
(sys.gc::gc-write8 #x10020004 #x03)
(sys.gc::gc-write8 #x10020005 #x40)
(sys.gc::gc-write8 #x10020006 #x37)
(sys.gc::gc-write8 #x10020007 #xEE)
(sys.gc::gc-write8 #x10020008 #xEC)
(sys.gc::gc-write8 #x10020009 #x0E)
(sys.gc::gc-write8 #x1002000A #x2B)
(sys.gc::gc-write8 #x1002000B #x06)
(sys.gc::gc-write8 #x1002000C #x7E)
(sys.gc::gc-write8 #x1002000D #x03)
(sys.gc::gc-write8 #x1002000E #xA8)
(sys.gc::gc-write8 #x1002000F #xCB)
(sys.gc::gc-write8 #x10020010 #x77)
(sys.gc::gc-write8 #x10020011 #xD3)
(sys.gc::gc-write8 #x10020012 #xC8)
(sys.gc::gc-write8 #x10020013 #x59)
(sys.gc::gc-write8 #x10020014 #x09)
(sys.gc::gc-write8 #x10020015 #xCB)
(sys.gc::gc-write8 #x10020016 #xE1)
(sys.gc::gc-write8 #x10020017 #x87)
(sys.gc::gc-write8 #x10020018 #xE1)
(sys.gc::gc-write8 #x10020019 #x9C)
(sys.gc::gc-write8 #x1002001A #x4F)
(sys.gc::gc-write8 #x1002001B #xEF)
(sys.gc::gc-write8 #x1002001C #xE1)
(sys.gc::gc-write8 #x1002001D #x39)
(sys.gc::gc-write8 #x1002001E #xFE)
(sys.gc::gc-write8 #x1002001F #x46)

;; === Seed AES-128 title key & IV @ 10020100h (LE u32 words matching BE FIFO push order) ===
(mem-write 32 #x10020100 #x2B7E1516 :le) ; key[0]
(mem-write 32 #x10020104 #x28AED2A6 :le) ; key[1]
(mem-write 32 #x10020108 #xABF71588 :le) ; key[2]
(mem-write 32 #x1002010C #x09CF4F3C :le) ; key[3]
(mem-write 32 #x10020110 #x00010203 :le) ; iv[0]
(mem-write 32 #x10020114 #x04050607 :le) ; iv[1]
(mem-write 32 #x10020118 #x08090A0B :le) ; iv[2]
(mem-write 32 #x1002011C #x0C0D0E0F :le) ; iv[3]

;; === Starlet INIT (10000000h) ===
(mem-write 32 #x10000000 #xE59F0044 :le) ; LDR R0, =HW_BASE
(mem-write 32 #x10000004 #xE59F1044 :le) ; LDR R1, =0x00001000 (HW_BOOT0 disable)
(mem-write 32 #x10000008 #xE580118C :le) ; STR R1, [R0, #0x18C]
(mem-write 32 #x1000000C #xE59F1040 :le) ; LDR R1, =L1_TABLE (10008000h)
(mem-write 32 #x10000010 #xEE021F10 :le) ; MCR p15, 0, R1, c2, c0, 0 (TTBR0)
(mem-write 32 #x10000014 #xE3A01001 :le) ; MOV R1, #1 (Domain 0 Client)
(mem-write 32 #x10000018 #xEE031F10 :le) ; MCR p15, 0, R1, c3, c0, 0 (DACR)
(mem-write 32 #x1000001C #xE59F1034 :le) ; LDR R1, =0x00002001 (HIVECS | MMU)
(mem-write 32 #x10000020 #xEE011F10 :le) ; MCR p15, 0, R1, c1, c0, 0 (SCTLR)
(mem-write 32 #x10000024 #xE321F0D2 :le) ; MSR CPSR_c, #0xD2 (IRQ, I=1, F=1)
(mem-write 32 #x10000028 #xE59FD02C :le) ; LDR SP, =SP_IRQ
(mem-write 32 #x1000002C #xE321F0D3 :le) ; MSR CPSR_c, #0xD3 (SVC, I=1, F=1)
(mem-write 32 #x10000030 #xE59FD028 :le) ; LDR SP, =SP_SVC
(mem-write 32 #x10000034 #xE3A01010 :le) ; MOV R1, #0x10 (IY1)
(mem-write 32 #x10000038 #xE580100C :le) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(mem-write 32 #x1000003C #xE59F1020 :le) ; LDR R1, =0x40000000 (HW_IRQ_IPC)
(mem-write 32 #x10000040 #xE580103C :le) ; STR R1, [R0, #0x03C] (HW_ARMIRQMASK)
(mem-write 32 #x10000044 #xE321F053 :le) ; MSR CPSR_c, #0x53 (SVC, I=0, F=1)
(mem-write 32 #x10000048 #xEAFFFFFE :le) ; B . (wait for HW_IPC IX1 IRQ)
(mem-write 32 #x1000004C #x0D800000 :le) ; .word 0X0D800000
(mem-write 32 #x10000050 #x00001000 :le) ; .word 0X00001000
(mem-write 32 #x10000054 #x10008000 :le) ; .word 0X10008000
(mem-write 32 #x10000058 #x00002001 :le) ; .word 0X00002001
(mem-write 32 #x1000005C #x10004000 :le) ; .word 0X10004000
(mem-write 32 #x10000060 #x10004100 :le) ; .word 0X10004100
(mem-write 32 #x10000064 #x40000000 :le) ; .word 0X40000000

;; === Starlet IRQ_HANDLER (10000100h) ===
(mem-write 32 #x10000100 #xE59F0168 :le) ; LDR R0, =HW_BASE
(mem-write 32 #x10000104 #xE59F1168 :le) ; LDR R1, =IRQ_STATS
(mem-write 32 #x10000108 #xE5912000 :le) ; LDR R2, [R1, #0] (ipc_irq_count)
(mem-write 32 #x1000010C #xE2822001 :le) ; ADD R2, R2, #1
(mem-write 32 #x10000110 #xE5812000 :le) ; STR R2, [R1, #0]
(mem-write 32 #x10000114 #xE5902038 :le) ; LDR R2, [R0, #0x038] (HW_ARMIRQFLAG)
(mem-write 32 #x10000118 #xE5812004 :le) ; STR R2, [R1, #4] (last_armirqflag)
(mem-write 32 #x1000011C #xE5903000 :le) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG = req_pa)
(mem-write 32 #x10000120 #xE5934004 :le) ; LDR R4, [R3, #4] (src_pa BE)
(mem-write 32 #x10000124 #xE024C864 :le) ; EOR R12, R4, R4, ROR #16
(mem-write 32 #x10000128 #xE3CCC8FF :le) ; BIC R12, R12, #0x00FF0000
(mem-write 32 #x1000012C #xE1A04464 :le) ; MOV R4, R4, ROR #8
(mem-write 32 #x10000130 #xE024442C :le) ; EOR R4, R4, R12, LSR #8
(mem-write 32 #x10000134 #xE5935008 :le) ; LDR R5, [R3, #8] (dst_pa BE)
(mem-write 32 #x10000138 #xE025C865 :le) ; EOR R12, R5, R5, ROR #16
(mem-write 32 #x1000013C #xE3CCC8FF :le) ; BIC R12, R12, #0x00FF0000
(mem-write 32 #x10000140 #xE1A05465 :le) ; MOV R5, R5, ROR #8
(mem-write 32 #x10000144 #xE025542C :le) ; EOR R5, R5, R12, LSR #8
(mem-write 32 #x10000148 #xE593800C :le) ; LDR R8, [R3, #12] (exp_h0 BE)
(mem-write 32 #x1000014C #xE028C868 :le) ; EOR R12, R8, R8, ROR #16
(mem-write 32 #x10000150 #xE3CCC8FF :le) ; BIC R12, R12, #0x00FF0000
(mem-write 32 #x10000154 #xE1A08468 :le) ; MOV R8, R8, ROR #8
(mem-write 32 #x10000158 #xE028842C :le) ; EOR R8, R8, R12, LSR #8
(mem-write 32 #x1000015C #xE3A02011 :le) ; MOV R2, #0x11 (IY1 | X1 W1C)
(mem-write 32 #x10000160 #xE580200C :le) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(mem-write 32 #x10000164 #xE59F210C :le) ; LDR R2, =0x40000000 (HW_IRQ_IPC)
(mem-write 32 #x10000168 #xE5802038 :le) ; STR R2, [R0, #0x038] (W1C HW_ARMIRQFLAG.IPC)
(mem-write 32 #x1000016C #xE59F6108 :le) ; LDR R6, =HW_AES_BASE
(mem-write 32 #x10000170 #xE59FB108 :le) ; LDR R11, =KEY_IV_BASE
(mem-write 32 #x10000174 #xE59B2000 :le) ; LDR R2, [R11, #0] (key[0])
(mem-write 32 #x10000178 #xE586200C :le) ; STR R2, [R6, #0x0C] (HW_AES_KEY)
(mem-write 32 #x1000017C #xE59B2004 :le) ; LDR R2, [R11, #4] (key[1])
(mem-write 32 #x10000180 #xE586200C :le) ; STR R2, [R6, #0x0C] (HW_AES_KEY)
(mem-write 32 #x10000184 #xE59B2008 :le) ; LDR R2, [R11, #8] (key[2])
(mem-write 32 #x10000188 #xE586200C :le) ; STR R2, [R6, #0x0C] (HW_AES_KEY)
(mem-write 32 #x1000018C #xE59B200C :le) ; LDR R2, [R11, #12] (key[3])
(mem-write 32 #x10000190 #xE586200C :le) ; STR R2, [R6, #0x0C] (HW_AES_KEY)
(mem-write 32 #x10000194 #xE59B2010 :le) ; LDR R2, [R11, #16] (iv[0])
(mem-write 32 #x10000198 #xE5862010 :le) ; STR R2, [R6, #0x10] (HW_AES_IV)
(mem-write 32 #x1000019C #xE59B2014 :le) ; LDR R2, [R11, #20] (iv[1])
(mem-write 32 #x100001A0 #xE5862010 :le) ; STR R2, [R6, #0x10] (HW_AES_IV)
(mem-write 32 #x100001A4 #xE59B2018 :le) ; LDR R2, [R11, #24] (iv[2])
(mem-write 32 #x100001A8 #xE5862010 :le) ; STR R2, [R6, #0x10] (HW_AES_IV)
(mem-write 32 #x100001AC #xE59B201C :le) ; LDR R2, [R11, #28] (iv[3])
(mem-write 32 #x100001B0 #xE5862010 :le) ; STR R2, [R6, #0x10] (HW_AES_IV)
(mem-write 32 #x100001B4 #xE5864004 :le) ; STR R4, [R6, #0x04] (HW_AES_SRC)
(mem-write 32 #x100001B8 #xE5865008 :le) ; STR R5, [R6, #0x08] (HW_AES_DST)
(mem-write 32 #x100001BC #xE59F20C0 :le) ; LDR R2, =0x98000001 (EXEC|AES|DEC|2blk)
(mem-write 32 #x100001C0 #xE5862000 :le) ; STR R2, [R6, #0x00] (HW_AES_CTRL)
(mem-write 32 #x100001C4 #xE3A02080 :le) ; MOV R2, #0x80
(mem-write 32 #x100001C8 #xE5852020 :le) ; STR R2, [R5, #0x20] (pad 0x80)
(mem-write 32 #x100001CC #xE3A02000 :le) ; MOV R2, #0
(mem-write 32 #x100001D0 #xE5852024 :le) ; STR R2, [R5, #0x24]
(mem-write 32 #x100001D4 #xE5852028 :le) ; STR R2, [R5, #0x28]
(mem-write 32 #x100001D8 #xE585202C :le) ; STR R2, [R5, #0x2c]
(mem-write 32 #x100001DC #xE5852030 :le) ; STR R2, [R5, #0x30]
(mem-write 32 #x100001E0 #xE5852034 :le) ; STR R2, [R5, #0x34]
(mem-write 32 #x100001E4 #xE5852038 :le) ; STR R2, [R5, #0x38]
(mem-write 32 #x100001E8 #xE3A02801 :le) ; MOV R2, #0x00010000 (BE 256 bits)
(mem-write 32 #x100001EC #xE585203C :le) ; STR R2, [R5, #0x3C]
(mem-write 32 #x100001F0 #xE59F6090 :le) ; LDR R6, =HW_SHA_BASE
(mem-write 32 #x100001F4 #xE59F2090 :le) ; LDR R2, =0X67452301 (SHA1 H0)
(mem-write 32 #x100001F8 #xE5862008 :le) ; STR R2, [R6, #0x8]
(mem-write 32 #x100001FC #xE59F208C :le) ; LDR R2, =0XEFCDAB89 (SHA1 H1)
(mem-write 32 #x10000200 #xE586200C :le) ; STR R2, [R6, #0xc]
(mem-write 32 #x10000204 #xE59F2088 :le) ; LDR R2, =0X98BADCFE (SHA1 H2)
(mem-write 32 #x10000208 #xE5862010 :le) ; STR R2, [R6, #0x10]
(mem-write 32 #x1000020C #xE59F2084 :le) ; LDR R2, =0X10325476 (SHA1 H3)
(mem-write 32 #x10000210 #xE5862014 :le) ; STR R2, [R6, #0x14]
(mem-write 32 #x10000214 #xE59F2080 :le) ; LDR R2, =0XC3D2E1F0 (SHA1 H4)
(mem-write 32 #x10000218 #xE5862018 :le) ; STR R2, [R6, #0x18]
(mem-write 32 #x1000021C #xE5865004 :le) ; STR R5, [R6, #0x04] (HW_SHA_SRC)
(mem-write 32 #x10000220 #xE59F2078 :le) ; LDR R2, =0x80000000 (EXEC|1blk)
(mem-write 32 #x10000224 #xE5862000 :le) ; STR R2, [R6, #0x00] (HW_SHA_CTRL)
(mem-write 32 #x10000228 #xE5967008 :le) ; LDR R7, [R6, #0x08] (computed H0)
(mem-write 32 #x1000022C #xE1570008 :le) ; CMP R7, R8
(mem-write 32 #x10000230 #x03A09000 :le) ; MOVEQ R9, #0 (OK)
(mem-write 32 #x10000234 #x13A09001 :le) ; MOVNE R9, #1 (FAIL)
(mem-write 32 #x10000238 #xE59FB064 :le) ; LDR R11, =IPC_REPLY
(mem-write 32 #x1000023C #xE58B9000 :le) ; STR R9, [R11, #0] (status)
(mem-write 32 #x10000240 #xE1A0A007 :le) ; MOV R10, R7
(mem-write 32 #x10000244 #xE02AC86A :le) ; EOR R12, R10, R10, ROR #16
(mem-write 32 #x10000248 #xE3CCC8FF :le) ; BIC R12, R12, #0x00FF0000
(mem-write 32 #x1000024C #xE1A0A46A :le) ; MOV R10, R10, ROR #8
(mem-write 32 #x10000250 #xE02AA42C :le) ; EOR R10, R10, R12, LSR #8
(mem-write 32 #x10000254 #xE58BA004 :le) ; STR R10, [R11, #4] (H0 BE)
(mem-write 32 #x10000258 #xE59F2048 :le) ; LDR R2, =0xCAFEBABE (done marker)
(mem-write 32 #x1000025C #xE58B2008 :le) ; STR R2, [R11, #8]
(mem-write 32 #x10000260 #xE580B008 :le) ; STR R11, [R0, #0x008] (HW_IPC_ARMMSG)
(mem-write 32 #x10000264 #xE3A02014 :le) ; MOV R2, #0x14 (IY1 | Y1 W1S)
(mem-write 32 #x10000268 #xE580200C :le) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(mem-write 32 #x1000026C #xE25EF004 :le) ; SUBS PC, LR, #4
(mem-write 32 #x10000270 #x0D800000 :le) ; .word 0X0D800000
(mem-write 32 #x10000274 #x10010200 :le) ; .word 0X10010200
(mem-write 32 #x10000278 #x40000000 :le) ; .word 0X40000000
(mem-write 32 #x1000027C #x0D020000 :le) ; .word 0X0D020000
(mem-write 32 #x10000280 #x10020100 :le) ; .word 0X10020100
(mem-write 32 #x10000284 #x98000001 :le) ; .word 0X98000001
(mem-write 32 #x10000288 #x0D030000 :le) ; .word 0X0D030000
(mem-write 32 #x1000028C #x67452301 :le) ; .word 0X67452301
(mem-write 32 #x10000290 #xEFCDAB89 :le) ; .word 0XEFCDAB89
(mem-write 32 #x10000294 #x98BADCFE :le) ; .word 0X98BADCFE
(mem-write 32 #x10000298 #x10325476 :le) ; .word 0X10325476
(mem-write 32 #x1000029C #xC3D2E1F0 :le) ; .word 0XC3D2E1F0
(mem-write 32 #x100002A0 #x80000000 :le) ; .word 0X80000000
(mem-write 32 #x100002A4 #x10010100 :le) ; .word 0X10010100
(mem-write 32 #x100002A8 #xCAFEBABE :le) ; .word 0XCAFEBABE

;; Phase 1: Boot Starlet through INIT (enables MMU + HIVECS + HW_IPC IX1 IRQ).
(starlet-step 30)
;; Phase 2: Coupled dual-CPU execution:
;;   Broadway writes IPC req & rings X1 -> Starlet IRQ decrypts via HW_AES,
;;   hashes via HW_SHA, verifies H0, writes reply & rings Y1 -> Broadway loads r3..r7.
(starlet-step-dual 80 6)

(let ((cpu sys.gc::*cpu*))
  (format t "broadway: r3=~8,'0X r4=~8,'0X r5=~8,'0X r6=~8,'0X r7=~8,'0X~%"
          (aref (sys.gc::ppu-gpr cpu) 3)
          (aref (sys.gc::ppu-gpr cpu) 4)
          (aref (sys.gc::ppu-gpr cpu) 5)
          (aref (sys.gc::ppu-gpr cpu) 6)
          (aref (sys.gc::ppu-gpr cpu) 7))
  (format t "starlet: irq-count=~D irq-flag=~8,'0X sctlr=~8,'0X sha-h0=~8,'0X~%"
          (mem-read 32 #x10010200 :le)
          (mem-read 32 #x10010204 :le)
          (aref (arm-cp15 *starlet*) +cp15-control+)
          (sys.gc::hw-read32-raw #x30008))
  (format t "ipc: reply-status=~D reply-h0=~8,'0X done=~8,'0X armmsg=~8,'0X ppcctrl=~8,'0X~%"
          (mem-read 32 #x10010100 :le)
          (sys.gc::gc-read32 #x10010104)
          (mem-read 32 #x10010108 :le)
          (sys.gc::hw-read32-raw #x008)
          (sys.gc::hw-read32-raw #x004))
  (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*))
