;;;; starlet_lle_batch149.lisp - Wii LLE Milestone Batch 149: Coupled Live Dual-CPU
;;;; Starlet Hollywood NAND controller (HW_NAND 0D010000h: Program 0x80/0x10 ->
;;;; Read 0x30 -> Erase 0x60/0xD0 -> Read-Erased 0x30 on page 64 with
;;;; HW_ARMIRQFLAG.NAND W1C) paired with Broadway bitfield/arith (rlwimi /
;;;; rlwinm / cntlzw / mulhwu / divwu), fused multiply-add (fmadd / fmsub),
;;;; and HW_IPC doorbell handshake.
;;;;   Starlet (ARM926EJ-S, telemetry 10004100h LE): Boot0 -> SRAM, locks
;;;;     HW_BOOT0, releases Broadway, handles start X1, executes the full
;;;;     HW_NAND Program -> Read -> Erase -> Read-Erased lifecycle on page 64
;;;;     (10050000h -> 10051000h -> 10052000h), verifies both readbacks and
;;;;     HW_ARMIRQFLAG.NAND W1C, notifies Broadway via HW_IPC_ARMMSG=10051000h,
;;;;     waits for final X1 ACK (B149AC00h), writes arm_done=CAFEBABEh, and parks.
;;;;   Broadway (PPC32, telemetry 10004000h BE): exercises rlwinm/rlwimi/
;;;;     cntlzw/mulhwu/divwu and fmadd/fmsub, verifies Starlet's NAND readback
;;;;     (90051000h == 90050000h) and erased readback (90052000h == FFFFFFFFh),
;;;;     sends final X1 ACK (B149AC00h), writes ppc_done=B149D00Eh, and halts.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Hold Broadway in reset until Starlet locks HW_BOOT0, enables IY1, and releases HW_RESETS.
(sys.gc::hw-write32-raw #x194 #xFFFFFFCF)

;; Clear non-overlapping MEM2 telemetry blocks (Broadway 10004000h-100040FFh,
;; Starlet 10004100h-100041FFh) and NAND source/readback/erased buffers.
(dotimes (i 128)
  (sys.gc::gc-write32 (+ #x10004000 (ash i 2)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x10050000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x10051000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x10052000 (ash i 2)) 0))

;; Seed 16-byte NAND source pattern at MEM2 10050000h (VA 90050000h).
(sys.gc::gc-write32 #x10050000 #xDEADBEEF)
(sys.gc::gc-write32 #x10050004 #xCAFE1234)
(sys.gc::gc-write32 #x10050008 #x55AA33CC)
(sys.gc::gc-write32 #x1005000C #x01234567)

;; Seed IEEE-754 double-precision FP constants at PA 00005300h (VA 80005300h).
(sys.gc::gc-write32 #x00005300 #x400C0000) ; 3.5 hi
(sys.gc::gc-write32 #x00005304 #x00000000) ; 3.5 lo
(sys.gc::gc-write32 #x00005308 #x40100000) ; 4.0 hi
(sys.gc::gc-write32 #x0000530C #x00000000) ; 4.0 lo
(sys.gc::gc-write32 #x00005310 #x40020000) ; 2.25 hi
(sys.gc::gc-write32 #x00005314 #x00000000) ; 2.25 lo
(sys.gc::gc-write32 #x00005318 #x00000000) ; fmadd scratch hi
(sys.gc::gc-write32 #x0000531C #x00000000) ; fmadd scratch lo
(sys.gc::gc-write32 #x00005320 #x00000000) ; fmsub scratch hi
(sys.gc::gc-write32 #x00005324 #x00000000) ; fmsub scratch lo

;; Clear initial PI_INTSR causes and mask all PI IRQs before Broadway enables them.
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)
(sys.gc::gc-write32 #x0C003004 0)

;; Configure Broadway BATs; MSR = EE | FP | IR | DR (0xA030) at VA 0x80003100.
(let ((cpu sys.gc::*cpu*))
  (setf (aref (sys.gc::ppu-spr cpu) 528) #x80001FFF  ; IBAT0U
        (aref (sys.gc::ppu-spr cpu) 529) #x00000002  ; IBAT0L
        (aref (sys.gc::ppu-spr cpu) 536) #x80001FFF  ; DBAT0U
        (aref (sys.gc::ppu-spr cpu) 537) #x00000002  ; DBAT0L
        (aref (sys.gc::ppu-spr cpu) 538) #x90001FFF  ; DBAT1U
        (aref (sys.gc::ppu-spr cpu) 539) #x10000002  ; DBAT1L
        (aref (sys.gc::ppu-spr cpu) 540) #xCD0001FF  ; DBAT2U
        (aref (sys.gc::ppu-spr cpu) 541) #x0D00002A  ; DBAT2L
        (aref (sys.gc::ppu-spr cpu) 542) #xCC0001FF  ; DBAT3U
        (aref (sys.gc::ppu-spr cpu) 543) #x0C00002A  ; DBAT3L
        (sys.gc::ppu-msr cpu) #x0000A030             ; EE | FP | IR | DR
        (sys.gc::ppu-pc cpu)  #x80003100))

;; === Broadway real-mode exception vector 0x500: ACR/IPC IRQ handler ===
(sys.gc::gc-write32 #x00000500 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000504 #x3D400C00) ; lis r10, 0x0C00 (GC MMIO PA)
(sys.gc::gc-write32 #x00000508 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x0000050C #x618C4000) ; ori r12, r12, 0x4000 (telemetry PA 10004000h)
(sys.gc::gc-write32 #x00000510 #x816A3000) ; lwz r11, 0x3000(r10) (PI_INTSR)
(sys.gc::gc-write32 #x00000514 #x71694000) ; andi. r9, r11, 0x4000 (ACR/IPC)
(sys.gc::gc-write32 #x00000518 #x4182002C) ; beq done
(sys.gc::gc-write32 #x0000051C #x3D400D00) ; lis r10, 0x0D00 (Hollywood MMIO PA)
(sys.gc::gc-write32 #x00000520 #x812A0008) ; lwz r9, 0x0008(r10) (HW_IPC_ARMMSG)
(sys.gc::gc-write32 #x00000524 #x912C0004) ; stw r9, 0x04(r12) (last_armmsg)
(sys.gc::gc-write32 #x00000528 #x39200016) ; li r9, 0x0016 (IY1 | Y1_W1C | Y2_W1C)
(sys.gc::gc-write32 #x0000052C #x912A0004) ; stw r9, 0x0004(r10) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00000530 #x3D204000) ; lis r9, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x00000534 #x912A0030) ; stw r9, 0x0030(r10) (W1C HW_PPCIRQFLAG.IPC)
(sys.gc::gc-write32 #x00000538 #x812C0000) ; lwz r9, 0x00(r12) (ipc_irq_cnt)
(sys.gc::gc-write32 #x0000053C #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000540 #x912C0000) ; stw r9, 0x00(r12)
(sys.gc::gc-write32 #x00000544 #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x00000548 #x4C000064) ; rfi

;; === Broadway PPC32 main program (VA 0x80003100 / PA 0x00003100) ===
(sys.gc::gc-write32 #x00003100 #x3DC09000) ; lis r14, 0x9000
(sys.gc::gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000 (telemetry VA 90004000h)
(sys.gc::gc-write32 #x00003108 #x3DE09005) ; lis r15, 0x9005 (shared MEM2 VA 90050000h)
(sys.gc::gc-write32 #x0000310C #x3E00CC00) ; lis r16, 0xCC00 (GC MMIO VA)
(sys.gc::gc-write32 #x00003110 #x3E20CD00) ; lis r17, 0xCD00 (Hollywood MMIO VA)
(sys.gc::gc-write32 #x00003114 #x3A604000) ; li r19, 0x4000 (PI_INTMR ACR/IPC)
(sys.gc::gc-write32 #x00003118 #x92703004) ; stw r19, 0x3004(r16) (PI_INTMR)
(sys.gc::gc-write32 #x0000311C #x3E604000) ; lis r19, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x00003120 #x92710034) ; stw r19, 0x0034(r17) (HW_PPCIRQMASK)
(sys.gc::gc-write32 #x00003124 #x3E60B149) ; lis r19, 0xB149
(sys.gc::gc-write32 #x00003128 #x62730001) ; ori r19, r19, 0x0001
(sys.gc::gc-write32 #x0000312C #x92710000) ; stw r19, 0x00(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003130 #x3A600011) ; li r19, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x00003134 #x92710004) ; stw r19, 0x04(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003138 #x3E601234) ; lis r19, 0x1234
(sys.gc::gc-write32 #x0000313C #x6273ABCD) ; ori r19, r19, 0xABCD
(sys.gc::gc-write32 #x00003140 #x5674422E) ; rlwinm r20, r19, 8, 8, 23
(sys.gc::gc-write32 #x00003144 #x928E0008) ; stw r20, 0x08(r14) (rlwinm_res)
(sys.gc::gc-write32 #x00003148 #x3EA0F000) ; lis r21, 0xF000
(sys.gc::gc-write32 #x0000314C #x62B5000F) ; ori r21, r21, 0x000F
(sys.gc::gc-write32 #x00003150 #x3AC05A3C) ; li r22, 0x5A3C
(sys.gc::gc-write32 #x00003154 #x52D5422E) ; rlwimi r21, r22, 8, 8, 23
(sys.gc::gc-write32 #x00003158 #x92AE000C) ; stw r21, 0x0C(r14) (rlwimi_res)
(sys.gc::gc-write32 #x0000315C #x3F000008) ; lis r24, 0x0008
(sys.gc::gc-write32 #x00003160 #x7F170034) ; cntlzw r23, r24
(sys.gc::gc-write32 #x00003164 #x92EE0010) ; stw r23, 0x10(r14) (cntlzw_res)
(sys.gc::gc-write32 #x00003168 #x3F401234) ; lis r26, 0x1234
(sys.gc::gc-write32 #x0000316C #x635A5678) ; ori r26, r26, 0x5678
(sys.gc::gc-write32 #x00003170 #x3F609ABC) ; lis r27, 0x9ABC
(sys.gc::gc-write32 #x00003174 #x637BDEF0) ; ori r27, r27, 0xDEF0
(sys.gc::gc-write32 #x00003178 #x7F3AD816) ; mulhwu r25, r26, r27
(sys.gc::gc-write32 #x0000317C #x932E0014) ; stw r25, 0x14(r14) (mulhwu_res)
(sys.gc::gc-write32 #x00003180 #x3FA00010) ; lis r29, 0x0010
(sys.gc::gc-write32 #x00003184 #x63BD0005) ; ori r29, r29, 0x0005
(sys.gc::gc-write32 #x00003188 #x3BC00100) ; li r30, 0x0100
(sys.gc::gc-write32 #x0000318C #x7F9DF396) ; divwu r28, r29, r30
(sys.gc::gc-write32 #x00003190 #x938E0018) ; stw r28, 0x18(r14) (divwu_res)
(sys.gc::gc-write32 #x00003194 #x3E608000) ; lis r19, 0x8000
(sys.gc::gc-write32 #x00003198 #x62735300) ; ori r19, r19, 0x5300 (FP constants VA)
(sys.gc::gc-write32 #x0000319C #xC8330000) ; lfd f1, 0x00(r19) (3.5)
(sys.gc::gc-write32 #x000031A0 #xC8530008) ; lfd f2, 0x08(r19) (4.0)
(sys.gc::gc-write32 #x000031A4 #xC8730010) ; lfd f3, 0x10(r19) (2.25)
(sys.gc::gc-write32 #x000031A8 #xFC8118BA) ; fmadd f4, f1, f2, f3 (16.25)
(sys.gc::gc-write32 #x000031AC #xD8930018) ; stfd f4, 0x18(r19)
(sys.gc::gc-write32 #x000031B0 #x82930018) ; lwz r20, 0x18(r19) (hi32 of 16.25)
(sys.gc::gc-write32 #x000031B4 #x928E001C) ; stw r20, 0x1C(r14) (fmadd_hi)
(sys.gc::gc-write32 #x000031B8 #xFCA118B8) ; fmsub f5, f1, f2, f3 (11.75)
(sys.gc::gc-write32 #x000031BC #xD8B30020) ; stfd f5, 0x20(r19)
(sys.gc::gc-write32 #x000031C0 #x82930020) ; lwz r20, 0x20(r19) (hi32 of 11.75)
(sys.gc::gc-write32 #x000031C4 #x928E0020) ; stw r20, 0x20(r14) (fmsub_hi)
(sys.gc::gc-write32 #x000031C8 #x826E0000) ; lwz r19, 0x00(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x000031CC #x2C130001) ; cmpwi r19, 1
(sys.gc::gc-write32 #x000031D0 #x4082FFF8) ; bne wait_ipc
(sys.gc::gc-write32 #x000031D4 #x828F1000) ; lwz r20, 0x1000(r15) (rd w0)
(sys.gc::gc-write32 #x000031D8 #x928E002C) ; stw r20, 0x2C(r14) (ppc_rd_w0)
(sys.gc::gc-write32 #x000031DC #x3AE00000) ; li r23, 0 (prog_ok=0)
(sys.gc::gc-write32 #x000031E0 #x828F0000) ; lwz r20, 0x0(r15) (src w0)
(sys.gc::gc-write32 #x000031E4 #x82AF1000) ; lwz r21, 0x1000(r15) (rd w0)
(sys.gc::gc-write32 #x000031E8 #x7C14A800) ; cmpw r20, r21 (w0)
(sys.gc::gc-write32 #x000031EC #x4082003C) ; bne check_erase
(sys.gc::gc-write32 #x000031F0 #x828F0004) ; lwz r20, 0x4(r15) (src w1)
(sys.gc::gc-write32 #x000031F4 #x82AF1004) ; lwz r21, 0x1004(r15) (rd w1)
(sys.gc::gc-write32 #x000031F8 #x7C14A800) ; cmpw r20, r21 (w1)
(sys.gc::gc-write32 #x000031FC #x4082002C) ; bne check_erase
(sys.gc::gc-write32 #x00003200 #x828F0008) ; lwz r20, 0x8(r15) (src w2)
(sys.gc::gc-write32 #x00003204 #x82AF1008) ; lwz r21, 0x1008(r15) (rd w2)
(sys.gc::gc-write32 #x00003208 #x7C14A800) ; cmpw r20, r21 (w2)
(sys.gc::gc-write32 #x0000320C #x4082001C) ; bne check_erase
(sys.gc::gc-write32 #x00003210 #x828F000C) ; lwz r20, 0xc(r15) (src w3)
(sys.gc::gc-write32 #x00003214 #x82AF100C) ; lwz r21, 0x100c(r15) (rd w3)
(sys.gc::gc-write32 #x00003218 #x7C14A800) ; cmpw r20, r21 (w3)
(sys.gc::gc-write32 #x0000321C #x4082000C) ; bne check_erase
(sys.gc::gc-write32 #x00003220 #x3AE00001) ; li r23, 1 (prog_ok=1)
(sys.gc::gc-write32 #x00003224 #x92EE0024) ; stw r23, 0x24(r14) (ppc_prog_ok)
(sys.gc::gc-write32 #x00003228 #x828F2000) ; lwz r20, 0x2000(r15) (er w0)
(sys.gc::gc-write32 #x0000322C #x928E0030) ; stw r20, 0x30(r14) (ppc_er_w0)
(sys.gc::gc-write32 #x00003230 #x3AC0FFFF) ; li r22, -1 (FFFFFFFFh)
(sys.gc::gc-write32 #x00003234 #x82AF2000) ; lwz r21, 0x2000(r15) (er w0)
(sys.gc::gc-write32 #x00003238 #x7C15B000) ; cmpw r21, r22 (er w0)
(sys.gc::gc-write32 #x0000323C #x40820030) ; bne send_ack
(sys.gc::gc-write32 #x00003240 #x82AF2004) ; lwz r21, 0x2004(r15) (er w1)
(sys.gc::gc-write32 #x00003244 #x7C15B000) ; cmpw r21, r22 (er w1)
(sys.gc::gc-write32 #x00003248 #x40820024) ; bne send_ack
(sys.gc::gc-write32 #x0000324C #x82AF2008) ; lwz r21, 0x2008(r15) (er w2)
(sys.gc::gc-write32 #x00003250 #x7C15B000) ; cmpw r21, r22 (er w2)
(sys.gc::gc-write32 #x00003254 #x40820018) ; bne send_ack
(sys.gc::gc-write32 #x00003258 #x82AF200C) ; lwz r21, 0x200c(r15) (er w3)
(sys.gc::gc-write32 #x0000325C #x7C15B000) ; cmpw r21, r22 (er w3)
(sys.gc::gc-write32 #x00003260 #x4082000C) ; bne send_ack
(sys.gc::gc-write32 #x00003264 #x3AE00001) ; li r23, 1 (erase_ok=1)
(sys.gc::gc-write32 #x00003268 #x92EE0028) ; stw r23, 0x28(r14) (ppc_erase_ok)
(sys.gc::gc-write32 #x0000326C #x3E60B149) ; lis r19, 0xB149
(sys.gc::gc-write32 #x00003270 #x6273AC00) ; ori r19, r19, 0xAC00
(sys.gc::gc-write32 #x00003274 #x92710000) ; stw r19, 0x00(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003278 #x3A600011) ; li r19, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x0000327C #x92710004) ; stw r19, 0x04(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003280 #x3E60B149) ; lis r19, 0xB149
(sys.gc::gc-write32 #x00003284 #x6273D00E) ; ori r19, r19, 0xD00E
(sys.gc::gc-write32 #x00003288 #x926E0034) ; stw r19, 0x34(r14) (ppc_done LAST)
(sys.gc::gc-write32 #x0000328C #x48000000) ; b . (halt)

;; === Starlet Boot0 reset vector (FFFF0000h) -> SRAM main (0D400040h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x0D400040) ; jump to Starlet SRAM main

;; === Starlet ARM926EJ-S main program in internal SRAM (0D400040h) ===
(starlet-sram-write32 #x0040 #xE59F01A0) ; LDR R0, =HW_BASE (0x0D800000)
(starlet-sram-write32 #x0044 #xE59F41A0) ; LDR R4, =NAND_BASE (0x0D010000)
(starlet-sram-write32 #x0048 #xE59F81A0) ; LDR R8, =ARM_STATS (0x10004100)
(starlet-sram-write32 #x004C #xE59F91A0) ; LDR R9, =SRC_BUF (0x10050000)
(starlet-sram-write32 #x0050 #xE59FA1A0) ; LDR R10, =RD_BUF (0x10051000)
(starlet-sram-write32 #x0054 #xE59FB1A0) ; LDR R11, =ER_BUF (0x10052000)
(starlet-sram-write32 #x0058 #xE59F11A0) ; LDR R1, =BOOT0_LOCK (0x00001000)
(starlet-sram-write32 #x005C #xE580118C) ; STR R1, [R0, #0x18C] (HW_BOOT0)
(starlet-sram-write32 #x0060 #xE3A01010) ; MOV R1, #0x10 (IY1)
(starlet-sram-write32 #x0064 #xE580100C) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x0068 #xE3E02000) ; MVN R2, #0 (0xFFFFFFFF)
(starlet-sram-write32 #x006C #xE5802194) ; STR R2, [R0, #0x194] (HW_RESETS release Broadway)
(starlet-sram-write32 #x0070 #xE590100C) ; LDR R1, [R0, #0x00C]
(starlet-sram-write32 #x0074 #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x0078 #x0AFFFFFC) ; BEQ poll_x1_start
(starlet-sram-write32 #x007C #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x0080 #xE5883000) ; STR R3, [R8, #0x000] (arm_start_ppcmsg)
(starlet-sram-write32 #x0084 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x0088 #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x008C #xE5802038) ; STR R2, [R0, #0x038] (clear HW_ARMIRQFLAG)
(starlet-sram-write32 #x0090 #xE3A0C000) ; MOV R12, #0 (nand_irq_cnt)
(starlet-sram-write32 #x0094 #xE3A01040) ; MOV R1, #64 (NAND page 64)
(starlet-sram-write32 #x0098 #xE584100C) ; STR R1, [R4, #0x00C] (HW_NAND_ADDR1 = 64)
(starlet-sram-write32 #x009C #xE5849010) ; STR R9, [R4, #0x010] (HW_NAND_DATABUF = SRC_BUF)
(starlet-sram-write32 #x00A0 #xE59F115C) ; LDR R1, =0xC8800010 (EXEC|IRQ|WR|CMD=0x80|LEN=16)
(starlet-sram-write32 #x00A4 #xE5841000) ; STR R1, [R4, #0x000] (HW_NAND_CTRL)
(starlet-sram-write32 #x00A8 #xEB000048) ; BL nand_irq_ack
(starlet-sram-write32 #x00AC #xE59F1154) ; LDR R1, =0xC8100010 (EXEC|IRQ|WR|CMD=0x10|LEN=16)
(starlet-sram-write32 #x00B0 #xE5841000) ; STR R1, [R4, #0x000] (HW_NAND_CTRL)
(starlet-sram-write32 #x00B4 #xEB000045) ; BL nand_irq_ack
(starlet-sram-write32 #x00B8 #xE584A010) ; STR R10, [R4, #0x010] (HW_NAND_DATABUF = RD_BUF)
(starlet-sram-write32 #x00BC #xE59F1148) ; LDR R1, =0xD0300010 (EXEC|IRQ|RD|CMD=0x30|LEN=16)
(starlet-sram-write32 #x00C0 #xE5841000) ; STR R1, [R4, #0x000] (HW_NAND_CTRL)
(starlet-sram-write32 #x00C4 #xEB000041) ; BL nand_irq_ack
(starlet-sram-write32 #x00C8 #xE59A5000) ; LDR R5, [R10, #0] (rd w0)
(starlet-sram-write32 #x00CC #xE5885014) ; STR R5, [R8, #0x014] (arm_rd_w0)
(starlet-sram-write32 #x00D0 #xE3A03000) ; MOV R3, #0 (prog_match=0)
(starlet-sram-write32 #x00D4 #xE5995000) ; LDR R5, [R9, #0] (src w0)
(starlet-sram-write32 #x00D8 #xE59A6000) ; LDR R6, [R10, #0] (rd w0)
(starlet-sram-write32 #x00DC #xE1550006) ; CMP R5, R6 (w0)
(starlet-sram-write32 #x00E0 #x1A00000C) ; BNE prog_done
(starlet-sram-write32 #x00E4 #xE5995004) ; LDR R5, [R9, #4] (src w1)
(starlet-sram-write32 #x00E8 #xE59A6004) ; LDR R6, [R10, #4] (rd w1)
(starlet-sram-write32 #x00EC #xE1550006) ; CMP R5, R6 (w1)
(starlet-sram-write32 #x00F0 #x1A000008) ; BNE prog_done
(starlet-sram-write32 #x00F4 #xE5995008) ; LDR R5, [R9, #8] (src w2)
(starlet-sram-write32 #x00F8 #xE59A6008) ; LDR R6, [R10, #8] (rd w2)
(starlet-sram-write32 #x00FC #xE1550006) ; CMP R5, R6 (w2)
(starlet-sram-write32 #x0100 #x1A000004) ; BNE prog_done
(starlet-sram-write32 #x0104 #xE599500C) ; LDR R5, [R9, #12] (src w3)
(starlet-sram-write32 #x0108 #xE59A600C) ; LDR R6, [R10, #12] (rd w3)
(starlet-sram-write32 #x010C #xE1550006) ; CMP R5, R6 (w3)
(starlet-sram-write32 #x0110 #x1A000000) ; BNE prog_done
(starlet-sram-write32 #x0114 #xE3A03001) ; MOV R3, #1 (prog_match=1)
(starlet-sram-write32 #x0118 #xE5883004) ; STR R3, [R8, #0x004] (arm_prog_match)
(starlet-sram-write32 #x011C #xE59F10EC) ; LDR R1, =0xC0600000 (EXEC|IRQ|CMD=0x60)
(starlet-sram-write32 #x0120 #xE5841000) ; STR R1, [R4, #0x000] (HW_NAND_CTRL)
(starlet-sram-write32 #x0124 #xEB000029) ; BL nand_irq_ack
(starlet-sram-write32 #x0128 #xE59F10E4) ; LDR R1, =0xC0D00000 (EXEC|IRQ|CMD=0xD0)
(starlet-sram-write32 #x012C #xE5841000) ; STR R1, [R4, #0x000] (HW_NAND_CTRL)
(starlet-sram-write32 #x0130 #xEB000026) ; BL nand_irq_ack
(starlet-sram-write32 #x0134 #xE584B010) ; STR R11, [R4, #0x010] (HW_NAND_DATABUF = ER_BUF)
(starlet-sram-write32 #x0138 #xE59F10CC) ; LDR R1, =0xD0300010 (EXEC|IRQ|RD|CMD=0x30|LEN=16)
(starlet-sram-write32 #x013C #xE5841000) ; STR R1, [R4, #0x000] (HW_NAND_CTRL)
(starlet-sram-write32 #x0140 #xEB000022) ; BL nand_irq_ack
(starlet-sram-write32 #x0144 #xE588C00C) ; STR R12, [R8, #0x00C] (arm_nand_irq_cnt)
(starlet-sram-write32 #x0148 #xE5901038) ; LDR R1, [R0, #0x038] (HW_ARMIRQFLAG)
(starlet-sram-write32 #x014C #xE2011002) ; AND R1, R1, #2 (NAND bit)
(starlet-sram-write32 #x0150 #xE5881010) ; STR R1, [R8, #0x010] (arm_irq_post)
(starlet-sram-write32 #x0154 #xE59B5000) ; LDR R5, [R11, #0] (er w0)
(starlet-sram-write32 #x0158 #xE5885018) ; STR R5, [R8, #0x018] (arm_er_w0)
(starlet-sram-write32 #x015C #xE3A03000) ; MOV R3, #0 (erase_ok=0)
(starlet-sram-write32 #x0160 #xE3E07000) ; MVN R7, #0 (0xFFFFFFFF)
(starlet-sram-write32 #x0164 #xE59B5000) ; LDR R5, [R11, #0] (er w0)
(starlet-sram-write32 #x0168 #xE1550007) ; CMP R5, R7 (er w0)
(starlet-sram-write32 #x016C #x1A000009) ; BNE erase_done
(starlet-sram-write32 #x0170 #xE59B5004) ; LDR R5, [R11, #4] (er w1)
(starlet-sram-write32 #x0174 #xE1550007) ; CMP R5, R7 (er w1)
(starlet-sram-write32 #x0178 #x1A000006) ; BNE erase_done
(starlet-sram-write32 #x017C #xE59B5008) ; LDR R5, [R11, #8] (er w2)
(starlet-sram-write32 #x0180 #xE1550007) ; CMP R5, R7 (er w2)
(starlet-sram-write32 #x0184 #x1A000003) ; BNE erase_done
(starlet-sram-write32 #x0188 #xE59B500C) ; LDR R5, [R11, #12] (er w3)
(starlet-sram-write32 #x018C #xE1550007) ; CMP R5, R7 (er w3)
(starlet-sram-write32 #x0190 #x1A000000) ; BNE erase_done
(starlet-sram-write32 #x0194 #xE3A03001) ; MOV R3, #1 (erase_ok=1)
(starlet-sram-write32 #x0198 #xE5883008) ; STR R3, [R8, #0x008] (arm_erase_ok)
(starlet-sram-write32 #x019C #xE580A008) ; STR R10, [R0, #0x008] (HW_IPC_ARMMSG=10051000h)
(starlet-sram-write32 #x01A0 #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x01A4 #xE580200C) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x01A8 #xE590100C) ; LDR R1, [R0, #0x00C]
(starlet-sram-write32 #x01AC #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x01B0 #x0AFFFFFC) ; BEQ poll_x1_ack
(starlet-sram-write32 #x01B4 #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x01B8 #xE588301C) ; STR R3, [R8, #0x01C] (arm_ack_ppcmsg)
(starlet-sram-write32 #x01BC #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x01C0 #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x01C4 #xE59F204C) ; LDR R2, =ARM_DONE (0xCAFEBABE)
(starlet-sram-write32 #x01C8 #xE5882020) ; STR R2, [R8, #0x020] (arm_done LE)
(starlet-sram-write32 #x01CC #xEAFFFFFE) ; B . (halt)
(starlet-sram-write32 #x01D0 #xE5905038) ; LDR R5, [R0, #0x038] (HW_ARMIRQFLAG)
(starlet-sram-write32 #x01D4 #xE3150002) ; TST R5, #2 (+hw-irq-nand+)
(starlet-sram-write32 #x01D8 #x128CC001) ; ADDNE R12, R12, #1
(starlet-sram-write32 #x01DC #xE3A05002) ; MOV R5, #2 (+hw-irq-nand+)
(starlet-sram-write32 #x01E0 #xE5805038) ; STR R5, [R0, #0x038] (W1C HW_ARMIRQFLAG.NAND)
(starlet-sram-write32 #x01E4 #xE12FFF1E) ; BX LR
(starlet-sram-write32 #x01E8 #x0D800000) ; .word 0X0D800000
(starlet-sram-write32 #x01EC #x0D010000) ; .word 0X0D010000
(starlet-sram-write32 #x01F0 #x10004100) ; .word 0X10004100
(starlet-sram-write32 #x01F4 #x10050000) ; .word 0X10050000
(starlet-sram-write32 #x01F8 #x10051000) ; .word 0X10051000
(starlet-sram-write32 #x01FC #x10052000) ; .word 0X10052000
(starlet-sram-write32 #x0200 #x00001000) ; .word 0X00001000
(starlet-sram-write32 #x0204 #xC8800010) ; .word 0XC8800010
(starlet-sram-write32 #x0208 #xC8100010) ; .word 0XC8100010
(starlet-sram-write32 #x020C #xD0300010) ; .word 0XD0300010
(starlet-sram-write32 #x0210 #xC0600000) ; .word 0XC0600000
(starlet-sram-write32 #x0214 #xC0D00000) ; .word 0XC0D00000
(starlet-sram-write32 #x0218 #xCAFEBABE) ; .word 0XCAFEBABE

;; Bounded coupled dual-CPU execution until both CPUs write done markers.
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 6000)
                   (or (/= (sys.gc::gc-read32 #x10004034) #xB149D00E)
                       (/= (mem-read 32 #x10004120 :le) #xCAFEBABE)))
        do (starlet-step-dual 1 4)
           (setq steps (+ steps 1)))
  (format t "ipc: irq-cnt=~D armmsg=~8,'0X start=~8,'0X ack=~8,'0X arm-done=~8,'0X ppc-done=~8,'0X~%"
          (sys.gc::gc-read32 #x10004000)
          (sys.gc::gc-read32 #x10004004)
          (mem-read 32 #x10004100 :le)
          (mem-read 32 #x1000411C :le)
          (mem-read 32 #x10004120 :le)
          (sys.gc::gc-read32 #x10004034))
  (format t "nand: arm-prog=~D arm-erase=~D irq-cnt=~D irq-post=~D ppc-prog=~D ppc-erase=~D rd0=~8,'0X er0=~8,'0X~%"
          (mem-read 32 #x10004104 :le)
          (mem-read 32 #x10004108 :le)
          (mem-read 32 #x1000410C :le)
          (mem-read 32 #x10004110 :le)
          (sys.gc::gc-read32 #x10004024)
          (sys.gc::gc-read32 #x10004028)
          (sys.gc::gc-read32 #x1000402C)
          (sys.gc::gc-read32 #x10004030))
  (format t "ppc-bits: rlwinm=~8,'0X rlwimi=~8,'0X cntlzw=~D mulhwu=~8,'0X divwu=~8,'0X~%"
          (sys.gc::gc-read32 #x10004008)
          (sys.gc::gc-read32 #x1000400C)
          (sys.gc::gc-read32 #x10004010)
          (sys.gc::gc-read32 #x10004014)
          (sys.gc::gc-read32 #x10004018))
  (format t "ppc-fma: fmadd-hi=~8,'0X fmsub-hi=~8,'0X~%"
          (sys.gc::gc-read32 #x1000401C)
          (sys.gc::gc-read32 #x10004020))
  (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*)
  (format t "lle-batch149: done~%"))
