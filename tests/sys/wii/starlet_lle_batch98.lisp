;;;; starlet_lle_batch98.lisp - Wii LLE Batch 98: Coupled live Starlet + Broadway
;;;; HW_SDHC0 (0D070000h) multi-block CMD25 write / CMD18 readback DMA,
;;;; HW_NAND (0D010000h) erase (CMD60/D0), 2-phase program (CMD80 WR+LEN -> CMD10 IRQ),
;;;; page readback (CMD00/30), HW_SDHC0 & HW_NAND IRQ W1C, and HW_IPC handshake.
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
        (aref (sys.gc::ppu-gpr cpu) 7) 0))

;; === Broadway PPC32 program at 80003100h (PA 00003100h) ===
(sys.gc::gc-write32 #x00003100 #x3D409001) ; lis r10, 0x9001 (IPC_REQ 90010000h)
(sys.gc::gc-write32 #x00003104 #x3D60CD80) ; lis r11, 0xCD80 (HW_IPC CD800000h)
(sys.gc::gc-write32 #x00003108 #x3D809002) ; lis r12, 0x9002 (DMA buffers 90020000h)
(sys.gc::gc-write32 #x0000310C #x39200001) ; li r9, 1 (SD_NAND_REQ)
(sys.gc::gc-write32 #x00003110 #x912A0000) ; stw r9, 0(r10)
(sys.gc::gc-write32 #x00003114 #x3D201001) ; lis r9, 0x1001
(sys.gc::gc-write32 #x00003118 #x912B0000) ; stw r9, 0(r11) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x0000311C #x39200011) ; li r9, 0x11 (IY1 | X1)
(sys.gc::gc-write32 #x00003120 #x912B0004) ; stw r9, 4(r11) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003124 #x812B0004) ; lwz r9, 4(r11) (poll Y1)
(sys.gc::gc-write32 #x00003128 #x71290004) ; andi. r9, r9, 4
(sys.gc::gc-write32 #x0000312C #x4182FFF8) ; beq poll_y1
(sys.gc::gc-write32 #x00003130 #x806C1000) ; lwz r3, 0x1000(r12) (SD blk0 word0 -> 53443030h)
(sys.gc::gc-write32 #x00003134 #x808C1200) ; lwz r4, 0x1200(r12) (SD blk1 word0 -> 53443031h)
(sys.gc::gc-write32 #x00003138 #x80AC3000) ; lwz r5, 0x3000(r12) (NAND page5 word0 -> 4E414E44h)
(sys.gc::gc-write32 #x0000313C #x80CC3400) ; lwz r6, 0x3400(r12) (NAND page5 +0x400 -> 424C4B38h)
(sys.gc::gc-write32 #x00003140 #x80EA0104) ; lwz r7, 0x0104(r10) (IPC_REPLY+4 -> CAFEBABEh)
(sys.gc::gc-write32 #x00003144 #x48000000) ; b .

;; === Starlet high vector table (HIVECS FFFF0000h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x10000000) ; INIT
(starlet-sram-write32  #x18 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x38
(starlet-sram-write32  #x38 #x10000100) ; IRQ_HANDLER

;; === Clear IPC descriptor / reply / stats in MEM2 ===
(dotimes (i #x100)
  (mem-write 32 (+ #x10010000 (ash i 2)) 0 :le))

;; === Seed SDHC0 & NAND DMA buffers in MEM2 (big-endian words for Broadway) ===
(dotimes (i #x1000)
  (mem-write 32 (+ #x10020000 (ash i 2)) 0 :le))
(sys.gc::gc-write32 #x10020000 #x53443030) ; "SD00" (SDHC0 block 0)
(sys.gc::gc-write32 #x10020200 #x53443031) ; "SD01" (SDHC0 block 1)
(sys.gc::gc-write32 #x10022000 #x4E414E44) ; "NAND" (NAND page 5 +0x000)
(sys.gc::gc-write32 #x10022400 #x424C4B38) ; "BLK8" (NAND page 5 +0x400)

;; === Starlet L1 MMU page table at 10008000h (1 MiB identity sections, AP=11 RW, domain 0) ===
(dotimes (i 4096)
  (mem-write 32 (+ #x10008000 (ash i 2)) 0 :le))
(mem-write 32 (+ #x10008000 (ash #x0D0 2)) #x0D000C12 :le) ; HW mirror MMIO (NAND/SDHC0)
(mem-write 32 (+ #x10008000 (ash #x0D8 2)) #x0D800C12 :le) ; HW_IPC / HW_GPIO / HW_TIMER / HW_ARMIRQ
(mem-write 32 (+ #x10008000 (ash #x100 2)) #x10000C12 :le) ; MEM2 code/stack/IPC/DMA buffers
(mem-write 32 (+ #x10008000 (ash #xFFF 2)) #xFFF00C12 :le) ; HIVECS Boot0/SRAM

;; === Starlet INIT (10000000h) ===
(mem-write 32 #x10000000 #xE59F0060 :le) ; LDR R0, =HW_BASE
(mem-write 32 #x10000004 #xE59F1060 :le) ; LDR R1, =0x00001000 (HW_BOOT0 disable)
(mem-write 32 #x10000008 #xE580118C :le) ; STR R1, [R0, #0x18C]
(mem-write 32 #x1000000C #xE59F105C :le) ; LDR R1, =L1_TABLE (10008000h)
(mem-write 32 #x10000010 #xEE021F10 :le) ; MCR p15, 0, R1, c2, c0, 0 (TTBR0)
(mem-write 32 #x10000014 #xE3A01001 :le) ; MOV R1, #1 (Domain 0 Client)
(mem-write 32 #x10000018 #xEE031F10 :le) ; MCR p15, 0, R1, c3, c0, 0 (DACR)
(mem-write 32 #x1000001C #xE59F1050 :le) ; LDR R1, =0x00002001 (HIVECS | MMU)
(mem-write 32 #x10000020 #xEE011F10 :le) ; MCR p15, 0, R1, c1, c0, 0 (SCTLR)
(mem-write 32 #x10000024 #xE321F0D2 :le) ; MSR CPSR_c, #0xD2 (IRQ, I=1, F=1)
(mem-write 32 #x10000028 #xE59FD048 :le) ; LDR SP, =SP_IRQ
(mem-write 32 #x1000002C #xE321F0D3 :le) ; MSR CPSR_c, #0xD3 (SVC, I=1, F=1)
(mem-write 32 #x10000030 #xE59FD044 :le) ; LDR SP, =SP_SVC
(mem-write 32 #x10000034 #xE3A01020 :le) ; MOV R1, #0x20 (disc slot LED pin)
(mem-write 32 #x10000038 #xE58010E4 :le) ; STR R1, [R0, #0x0E4] (HW_GPIO_DIR)
(mem-write 32 #x1000003C #xE58010E0 :le) ; STR R1, [R0, #0x0E0] (HW_GPIO_OUT)
(mem-write 32 #x10000040 #xE3A01000 :le) ; MOV R1, #0
(mem-write 32 #x10000044 #xE5801010 :le) ; STR R1, [R0, #0x010] (HW_TIMER)
(mem-write 32 #x10000048 #xE3A01801 :le) ; MOV R1, #0x00010000
(mem-write 32 #x1000004C #xE5801014 :le) ; STR R1, [R0, #0x014] (HW_ALARM watchdog)
(mem-write 32 #x10000050 #xE3A01010 :le) ; MOV R1, #0x10 (IY1)
(mem-write 32 #x10000054 #xE580100C :le) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(mem-write 32 #x10000058 #xE59F1020 :le) ; LDR R1, =0x40000082 (IPC | SD0 | NAND)
(mem-write 32 #x1000005C #xE580103C :le) ; STR R1, [R0, #0x03C] (HW_ARMIRQMASK)
(mem-write 32 #x10000060 #xE321F053 :le) ; MSR CPSR_c, #0x53 (SVC, I=0, F=1)
(mem-write 32 #x10000064 #xEAFFFFFE :le) ; B . (wait for HW_IPC IX1 IRQ)
(mem-write 32 #x10000068 #x0D800000 :le) ; .word 0x0D800000 (HW_BASE)
(mem-write 32 #x1000006C #x00001000 :le) ; .word 0x00001000 (BOOT0_DIS)
(mem-write 32 #x10000070 #x10008000 :le) ; .word 0x10008000 (L1_TABLE)
(mem-write 32 #x10000074 #x00002001 :le) ; .word 0x00002001 (SCTLR)
(mem-write 32 #x10000078 #x10004000 :le) ; .word 0x10004000 (SP_IRQ)
(mem-write 32 #x1000007C #x10004100 :le) ; .word 0x10004100 (SP_SVC)
(mem-write 32 #x10000080 #x40000082 :le) ; .word 0x40000082 (IRQ_MASK)

;; === Starlet IRQ_HANDLER (10000100h) ===
(mem-write 32 #x10000100 #xE59F015C :le) ; LDR R0, =HW_BASE (0D800000h)
(mem-write 32 #x10000104 #xE59F115C :le) ; LDR R1, =IRQ_STATS (10010200h)
(mem-write 32 #x10000108 #xE5912000 :le) ; LDR R2, [R1, #0] (irq_count)
(mem-write 32 #x1000010C #xE2822001 :le) ; ADD R2, R2, #1
(mem-write 32 #x10000110 #xE5812000 :le) ; STR R2, [R1, #0]
(mem-write 32 #x10000114 #xE5902038 :le) ; LDR R2, [R0, #0x038] (HW_ARMIRQFLAG)
(mem-write 32 #x10000118 #xE5812004 :le) ; STR R2, [R1, #4] (ipc_irq_flag)
(mem-write 32 #x1000011C #xE3A02011 :le) ; MOV R2, #0x11 (IY1 | X1 W1C)
(mem-write 32 #x10000120 #xE580200C :le) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(mem-write 32 #x10000124 #xE59F2140 :le) ; LDR R2, =0x40000000 (HW_IRQ_IPC)
(mem-write 32 #x10000128 #xE5802038 :le) ; STR R2, [R0, #0x038] (W1C HW_ARMIRQFLAG.IPC)
(mem-write 32 #x1000012C #xE59F613C :le) ; LDR R6, =SDHC0_BASE (0D070000h)
(mem-write 32 #x10000130 #xE3A02003 :le) ; MOV R2, #0x03 (CMD_COMPLETE | XFER_COMPLETE)
(mem-write 32 #x10000134 #xE5862034 :le) ; STR R2, [R6, #0x34] (INT_STATUS_EN)
(mem-write 32 #x10000138 #xE5862038 :le) ; STR R2, [R6, #0x38] (INT_SIGNAL_EN)
(mem-write 32 #x1000013C #xE59F2130 :le) ; LDR R2, =0x10020000 (SD_WR_BUF)
(mem-write 32 #x10000140 #xE5862000 :le) ; STR R2, [R6, #0x00] (SDMA_SYSTEM_ADDRESS)
(mem-write 32 #x10000144 #xE59F212C :le) ; LDR R2, =0x00020200 (2 blocks * 512B)
(mem-write 32 #x10000148 #xE5862004 :le) ; STR R2, [R6, #0x04] (BLOCK_SIZE_COUNT)
(mem-write 32 #x1000014C #xE3A02002 :le) ; MOV R2, #2 (sector 2)
(mem-write 32 #x10000150 #xE5862008 :le) ; STR R2, [R6, #0x08] (ARGUMENT)
(mem-write 32 #x10000154 #xE59F2120 :le) ; LDR R2, =0x19200023 (CMD25 multi-block DMA write)
(mem-write 32 #x10000158 #xE586200C :le) ; STR R2, [R6, #0x0C] (TRANSFER_MODE_COMMAND)
(mem-write 32 #x1000015C #xE5962000 :le) ; LDR R2, [R6, #0x00] (sd_wr_sysaddr=10020400h)
(mem-write 32 #x10000160 #xE5812008 :le) ; STR R2, [R1, #0x08]
(mem-write 32 #x10000164 #xE5962004 :le) ; LDR R2, [R6, #0x04] (sd_wr_blkreg=00000200h)
(mem-write 32 #x10000168 #xE581200C :le) ; STR R2, [R1, #0x0C]
(mem-write 32 #x1000016C #xE5962030 :le) ; LDR R2, [R6, #0x30] (sd_wr_sts=00000003h)
(mem-write 32 #x10000170 #xE5812010 :le) ; STR R2, [R1, #0x10]
(mem-write 32 #x10000174 #xE5902038 :le) ; LDR R2, [R0, #0x38] (HW_ARMIRQFLAG)
(mem-write 32 #x10000178 #xE2022080 :le) ; AND R2, R2, #0x80 (HW_IRQ_SD0)
(mem-write 32 #x1000017C #xE5812014 :le) ; STR R2, [R1, #0x14] (sd_armirq_set=00000080h)
(mem-write 32 #x10000180 #xE3A02003 :le) ; MOV R2, #0x03
(mem-write 32 #x10000184 #xE5862030 :le) ; STR R2, [R6, #0x30] (W1C INT_STATUS)
(mem-write 32 #x10000188 #xE5902038 :le) ; LDR R2, [R0, #0x38] (HW_ARMIRQFLAG)
(mem-write 32 #x1000018C #xE2022080 :le) ; AND R2, R2, #0x80
(mem-write 32 #x10000190 #xE5812018 :le) ; STR R2, [R1, #0x18] (sd_armirq_clr=00000000h)
(mem-write 32 #x10000194 #xE59F20E4 :le) ; LDR R2, =0x10021000 (SD_RD_BUF)
(mem-write 32 #x10000198 #xE5862000 :le) ; STR R2, [R6, #0x00] (SDMA_SYSTEM_ADDRESS)
(mem-write 32 #x1000019C #xE59F20D4 :le) ; LDR R2, =0x00020200 (2 blocks * 512B)
(mem-write 32 #x100001A0 #xE5862004 :le) ; STR R2, [R6, #0x04] (BLOCK_SIZE_COUNT)
(mem-write 32 #x100001A4 #xE3A02002 :le) ; MOV R2, #2 (sector 2)
(mem-write 32 #x100001A8 #xE5862008 :le) ; STR R2, [R6, #0x08] (ARGUMENT)
(mem-write 32 #x100001AC #xE59F20D0 :le) ; LDR R2, =0x12200033 (CMD18 multi-block DMA read)
(mem-write 32 #x100001B0 #xE586200C :le) ; STR R2, [R6, #0x0C] (TRANSFER_MODE_COMMAND)
(mem-write 32 #x100001B4 #xE5962000 :le) ; LDR R2, [R6, #0x00] (sd_rd_sysaddr=10021400h)
(mem-write 32 #x100001B8 #xE581201C :le) ; STR R2, [R1, #0x1C]
(mem-write 32 #x100001BC #xE3A02003 :le) ; MOV R2, #0x03
(mem-write 32 #x100001C0 #xE5862030 :le) ; STR R2, [R6, #0x30] (W1C INT_STATUS)
(mem-write 32 #x100001C4 #xE59F60BC :le) ; LDR R6, =NAND_BASE (0D010000h)
(mem-write 32 #x100001C8 #xE3A02000 :le) ; MOV R2, #0
(mem-write 32 #x100001CC #xE586200C :le) ; STR R2, [R6, #0x0C] (NAND_ADDR1=0)
(mem-write 32 #x100001D0 #xE59F20B4 :le) ; LDR R2, =0x80600000 (EXEC | CMD60 erase setup)
(mem-write 32 #x100001D4 #xE5862000 :le) ; STR R2, [R6, #0x00] (NAND_CTRL)
(mem-write 32 #x100001D8 #xE59F20B0 :le) ; LDR R2, =0x80D00000 (EXEC | CMDD0 erase exec)
(mem-write 32 #x100001DC #xE5862000 :le) ; STR R2, [R6, #0x00] (NAND_CTRL)
(mem-write 32 #x100001E0 #xE3A02005 :le) ; MOV R2, #5 (page 5)
(mem-write 32 #x100001E4 #xE586200C :le) ; STR R2, [R6, #0x0C] (NAND_ADDR1=5)
(mem-write 32 #x100001E8 #xE59F20A4 :le) ; LDR R2, =0x10022000 (NAND_WR_BUF)
(mem-write 32 #x100001EC #xE5862010 :le) ; STR R2, [R6, #0x10] (NAND_DATABUF)
(mem-write 32 #x100001F0 #xE59F20A0 :le) ; LDR R2, =0x88800800 (EXEC | WR | CMD80 | 2048B)
(mem-write 32 #x100001F4 #xE5862000 :le) ; STR R2, [R6, #0x00] (NAND_CTRL)
(mem-write 32 #x100001F8 #xE59F209C :le) ; LDR R2, =0xC0100000 (EXEC | IRQ | CMD10 commit)
(mem-write 32 #x100001FC #xE5862000 :le) ; STR R2, [R6, #0x00] (NAND_CTRL)
(mem-write 32 #x10000200 #xE5902038 :le) ; LDR R2, [R0, #0x38] (HW_ARMIRQFLAG)
(mem-write 32 #x10000204 #xE2022002 :le) ; AND R2, R2, #0x02 (HW_IRQ_NAND)
(mem-write 32 #x10000208 #xE5812020 :le) ; STR R2, [R1, #0x20] (nand_armirq_set=00000002h)
(mem-write 32 #x1000020C #xE3A02002 :le) ; MOV R2, #0x02
(mem-write 32 #x10000210 #xE5802038 :le) ; STR R2, [R0, #0x38] (W1C HW_ARMIRQFLAG.NAND)
(mem-write 32 #x10000214 #xE5902038 :le) ; LDR R2, [R0, #0x38] (HW_ARMIRQFLAG)
(mem-write 32 #x10000218 #xE2022002 :le) ; AND R2, R2, #0x02
(mem-write 32 #x1000021C #xE5812024 :le) ; STR R2, [R1, #0x24] (nand_armirq_clr=00000000h)
(mem-write 32 #x10000220 #xE59F2078 :le) ; LDR R2, =0x10023000 (NAND_RD_BUF)
(mem-write 32 #x10000224 #xE5862010 :le) ; STR R2, [R6, #0x10] (NAND_DATABUF)
(mem-write 32 #x10000228 #xE59F2074 :le) ; LDR R2, =0x80000000 (EXEC | CMD00 read setup)
(mem-write 32 #x1000022C #xE5862000 :le) ; STR R2, [R6, #0x00] (NAND_CTRL)
(mem-write 32 #x10000230 #xE59F2070 :le) ; LDR R2, =0xD0300800 (EXEC | IRQ | RD | CMD30 | 2048B)
(mem-write 32 #x10000234 #xE5862000 :le) ; STR R2, [R6, #0x00] (NAND_CTRL)
(mem-write 32 #x10000238 #xE3A02002 :le) ; MOV R2, #0x02
(mem-write 32 #x1000023C #xE5802038 :le) ; STR R2, [R0, #0x38] (W1C HW_ARMIRQFLAG.NAND)
(mem-write 32 #x10000240 #xE59FB064 :le) ; LDR R11, =IPC_REPLY (10010100h)
(mem-write 32 #x10000244 #xE3A02000 :le) ; MOV R2, #0 (status OK)
(mem-write 32 #x10000248 #xE58B2000 :le) ; STR R2, [R11, #0]
(mem-write 32 #x1000024C #xE59F205C :le) ; LDR R2, =0xCAFEBABE
(mem-write 32 #x10000250 #xE58B2004 :le) ; STR R2, [R11, #4]
(mem-write 32 #x10000254 #xE580B008 :le) ; STR R11, [R0, #0x008] (HW_IPC_ARMMSG)
(mem-write 32 #x10000258 #xE3A02014 :le) ; MOV R2, #0x14 (IY1 | Y1 W1S)
(mem-write 32 #x1000025C #xE580200C :le) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(mem-write 32 #x10000260 #xE25EF004 :le) ; SUBS PC, LR, #4
(mem-write 32 #x10000264 #x0D800000 :le) ; .word 0x0D800000 (HW_BASE)
(mem-write 32 #x10000268 #x10010200 :le) ; .word 0x10010200 (IRQ_STATS)
(mem-write 32 #x1000026C #x40000000 :le) ; .word 0x40000000 (IRQ_IPC)
(mem-write 32 #x10000270 #x0D070000 :le) ; .word 0x0D070000 (SDHC0_BASE)
(mem-write 32 #x10000274 #x10020000 :le) ; .word 0x10020000 (SD_WR_BUF)
(mem-write 32 #x10000278 #x00020200 :le) ; .word 0x00020200 (BLK_2X512)
(mem-write 32 #x1000027C #x19200023 :le) ; .word 0x19200023 (CMD25_WR)
(mem-write 32 #x10000280 #x10021000 :le) ; .word 0x10021000 (SD_RD_BUF)
(mem-write 32 #x10000284 #x12200033 :le) ; .word 0x12200033 (CMD18_RD)
(mem-write 32 #x10000288 #x0D010000 :le) ; .word 0x0D010000 (NAND_BASE)
(mem-write 32 #x1000028C #x80600000 :le) ; .word 0x80600000 (NAND_CMD60)
(mem-write 32 #x10000290 #x80D00000 :le) ; .word 0x80D00000 (NAND_CMDD0)
(mem-write 32 #x10000294 #x10022000 :le) ; .word 0x10022000 (NAND_WR_BUF)
(mem-write 32 #x10000298 #x88800800 :le) ; .word 0x88800800 (NAND_CMD80)
(mem-write 32 #x1000029C #xC0100000 :le) ; .word 0xC0100000 (NAND_CMD10)
(mem-write 32 #x100002A0 #x10023000 :le) ; .word 0x10023000 (NAND_RD_BUF)
(mem-write 32 #x100002A4 #x80000000 :le) ; .word 0x80000000 (NAND_CMD00)
(mem-write 32 #x100002A8 #xD0300800 :le) ; .word 0xD0300800 (NAND_CMD30)
(mem-write 32 #x100002AC #x10010100 :le) ; .word 0x10010100 (IPC_REPLY)
(mem-write 32 #x100002B0 #xCAFEBABE :le) ; .word 0xCAFEBABE (DONE)

;; Phase 1: Boot Starlet through INIT (enables MMU + HIVECS + GPIO LED + HW_TIMER watchdog + IPC/SD0/NAND IRQs).
(starlet-step 36)
;; Phase 2: Coupled dual-CPU execution:
;;   Broadway submits IPC req -> Starlet IRQ runs SDHC0 CMD25 write + CMD18 readback,
;;   NAND erase (CMD60/D0) + 2-phase program (CMD80 WR+LEN -> CMD10 IRQ) + readback (CMD00/30),
;;   W1C clears SD0 & NAND IRQs, replies via IPC -> Broadway reads verified MEM2 words and halts.
(starlet-step-dual 180 6)

(let ((cpu sys.gc::*cpu*))
  (format t "broadway: r3=~8,'0X r4=~8,'0X r5=~8,'0X r6=~8,'0X r7=~8,'0X~%"
          (aref (sys.gc::ppu-gpr cpu) 3)
          (aref (sys.gc::ppu-gpr cpu) 4)
          (aref (sys.gc::ppu-gpr cpu) 5)
          (aref (sys.gc::ppu-gpr cpu) 6)
          (aref (sys.gc::ppu-gpr cpu) 7))
  (format t "starlet: irq-count=~D ipc-flag=~8,'0X sctlr=~8,'0X armirq=~8,'0X done=~8,'0X~%"
          (mem-read 32 #x10010200 :le)
          (mem-read 32 #x10010204 :le)
          (aref (arm-cp15 *starlet*) +cp15-control+)
          (sys.gc::hw-read32-raw #x038)
          (mem-read 32 #x10010104 :le))
  (format t "sdhc0: wr-addr=~8,'0X wr-blk=~8,'0X wr-sts=~8,'0X irq-set=~8,'0X irq-clr=~8,'0X rd-addr=~8,'0X~%"
          (mem-read 32 #x10010208 :le)
          (mem-read 32 #x1001020C :le)
          (mem-read 32 #x10010210 :le)
          (mem-read 32 #x10010214 :le)
          (mem-read 32 #x10010218 :le)
          (mem-read 32 #x1001021C :le))
  (format t "nand: irq-set=~8,'0X irq-clr=~8,'0X~%"
          (mem-read 32 #x10010220 :le)
          (mem-read 32 #x10010224 :le))
  (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*))
