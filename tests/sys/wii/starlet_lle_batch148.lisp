;;;; starlet_lle_batch148.lisp - Wii LLE Milestone Batch 148: Coupled Live Dual-CPU
;;;; Starlet Hollywood 93C56 SEEPROM (HW_GPIO_OUT/IN 0D8000E0h/0D8000E8h 3-wire
;;;; EWEN -> WRITE -> READ -> EWDS) paired with Broadway lwarx/stwcx. atomic
;;;; reservation (success CR0.EQ=1 & cleared-reservation fail CR0.EQ=0),
;;;; FPSCR (mtfsf / mffs / fdiv inexact FR/FI/XX/FX & divzero ZX),
;;;; and HW_IPC doorbell handshake.
;;;;   Starlet (ARM926EJ-S, telemetry 10004100h LE): Boot0 -> SRAM, locks
;;;;     HW_BOOT0, releases Broadway, handles start X1, bit-bangs 93C56 SEEPROM
;;;;     slot 7 (EWEN, WRITE A5C3h, READ back via MISO, EWDS), writes readback
;;;;     word and match status big-endian into MEM2 10050000h, notifies Broadway
;;;;     via HW_IPC_ARMMSG=10050000h, waits for final X1 ACK (B148AC00h), writes
;;;;     arm_done=CAFEBABEh, and parks.
;;;;   Broadway (PPC32, telemetry 10004000h BE): exercises lwarx/stwcx. CAS
;;;;     (success + intervening different-address clear failure), mtfsf/mffs and
;;;;     fdiv (1.0/5.0 inexact, 1.0/0.0 divzero), verifies Starlet SEEPROM readback
;;;;     in MEM2 90050000h, sends final X1 ACK (B148AC00h), writes ppc_done=B148D00Eh,
;;;;     and halts.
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
;; Starlet 10004100h-100041FFh) and shared SEEPROM buffer (10050000h-100500FFh).
(dotimes (i 128)
  (sys.gc::gc-write32 (+ #x10004000 (ash i 2)) 0))
(dotimes (i 64)
  (sys.gc::gc-write32 (+ #x10050000 (ash i 2)) 0))

;; Seed Broadway lwarx/stwcx. target word (80005100h) and different-address granule (80005200h).
(sys.gc::gc-write32 #x00005100 #x11223344)
(sys.gc::gc-write32 #x00005200 #x00000000)

;; Seed IEEE-754 double-precision FP constants at PA 00005300h (VA 80005300h).
(sys.gc::gc-write32 #x00005300 #x3FF00000) ; 1.0 hi
(sys.gc::gc-write32 #x00005304 #x00000000) ; 1.0 lo
(sys.gc::gc-write32 #x00005308 #x40140000) ; 5.0 hi
(sys.gc::gc-write32 #x0000530C #x00000000) ; 5.0 lo
(sys.gc::gc-write32 #x00005310 #x00000000) ; 0.0 hi
(sys.gc::gc-write32 #x00005314 #x00000000) ; 0.0 lo
(sys.gc::gc-write32 #x00005318 #x00000000) ; scratch hi
(sys.gc::gc-write32 #x0000531C #x00000000) ; scratch lo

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
(sys.gc::gc-write32 #x00003124 #x3E60B148) ; lis r19, 0xB148
(sys.gc::gc-write32 #x00003128 #x62730001) ; ori r19, r19, 0x0001
(sys.gc::gc-write32 #x0000312C #x92710000) ; stw r19, 0x00(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003130 #x3A600011) ; li r19, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x00003134 #x92710004) ; stw r19, 0x04(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003138 #x3E608000) ; lis r19, 0x8000
(sys.gc::gc-write32 #x0000313C #x62735100) ; ori r19, r19, 0x5100 (CAS target VA)
(sys.gc::gc-write32 #x00003140 #x3F008000) ; lis r24, 0x8000
(sys.gc::gc-write32 #x00003144 #x63185200) ; ori r24, r24, 0x5200 (other VA)
(sys.gc::gc-write32 #x00003148 #x7E809828) ; lwarx r20, 0, r19 (reserve 80005100h)
(sys.gc::gc-write32 #x0000314C #x3EA05A5A) ; lis r21, 0x5A5A
(sys.gc::gc-write32 #x00003150 #x62B51234) ; ori r21, r21, 0x1234
(sys.gc::gc-write32 #x00003154 #x7EA0992D) ; stwcx. r21, 0, r19 (expect CR0.EQ=1)
(sys.gc::gc-write32 #x00003158 #x7EC00026) ; mfcr r22
(sys.gc::gc-write32 #x0000315C #x56D6273E) ; rlwinm r22, r22, 4, 28, 31 (CR0 nibble)
(sys.gc::gc-write32 #x00003160 #x82F30000) ; lwz r23, 0(r19) (read back 5A5A1234h)
(sys.gc::gc-write32 #x00003164 #x92EE0008) ; stw r23, 0x08(r14) (cas_ok_val)
(sys.gc::gc-write32 #x00003168 #x92CE000C) ; stw r22, 0x0C(r14) (cas_ok_cr0)
(sys.gc::gc-write32 #x0000316C #x7E809828) ; lwarx r20, 0, r19 (re-reserve 80005100h)
(sys.gc::gc-write32 #x00003170 #x7E80C12D) ; stwcx. r20, 0, r24 (different addr clears reserve)
(sys.gc::gc-write32 #x00003174 #x3EA0BAD0) ; lis r21, 0xBAD0
(sys.gc::gc-write32 #x00003178 #x62B5BEEF) ; ori r21, r21, 0xBEEF
(sys.gc::gc-write32 #x0000317C #x7EA0992D) ; stwcx. r21, 0, r19 (expect CR0.EQ=0, no write)
(sys.gc::gc-write32 #x00003180 #x7EC00026) ; mfcr r22
(sys.gc::gc-write32 #x00003184 #x56D6273E) ; rlwinm r22, r22, 4, 28, 31 (CR0 nibble)
(sys.gc::gc-write32 #x00003188 #x82F30000) ; lwz r23, 0(r19) (must remain 5A5A1234h)
(sys.gc::gc-write32 #x0000318C #x92EE0010) ; stw r23, 0x10(r14) (cas_fail_mem)
(sys.gc::gc-write32 #x00003190 #x92CE0014) ; stw r22, 0x14(r14) (cas_fail_cr0)
(sys.gc::gc-write32 #x00003194 #x3E608000) ; lis r19, 0x8000
(sys.gc::gc-write32 #x00003198 #x62735300) ; ori r19, r19, 0x5300 (FP constants VA)
(sys.gc::gc-write32 #x0000319C #xC8330000) ; lfd f1, 0x00(r19) (1.0)
(sys.gc::gc-write32 #x000031A0 #xC8530008) ; lfd f2, 0x08(r19) (5.0)
(sys.gc::gc-write32 #x000031A4 #xC8730010) ; lfd f3, 0x10(r19) (0.0)
(sys.gc::gc-write32 #x000031A8 #xFDFE1D8E) ; mtfsf 0xFF, f3 (clear FPSCR to 0)
(sys.gc::gc-write32 #x000031AC #xFC80048E) ; mffs f4
(sys.gc::gc-write32 #x000031B0 #xD8930018) ; stfd f4, 0x18(r19)
(sys.gc::gc-write32 #x000031B4 #x8293001C) ; lwz r20, 0x1C(r19) (low 32 = FPSCR)
(sys.gc::gc-write32 #x000031B8 #x928E0018) ; stw r20, 0x18(r14) (fpscr_clear)
(sys.gc::gc-write32 #x000031BC #xFCA11024) ; fdiv f5, f1, f2 (1.0 / 5.0)
(sys.gc::gc-write32 #x000031C0 #xFC80048E) ; mffs f4
(sys.gc::gc-write32 #x000031C4 #xD8930018) ; stfd f4, 0x18(r19)
(sys.gc::gc-write32 #x000031C8 #x8293001C) ; lwz r20, 0x1C(r19) (low 32 = FPSCR)
(sys.gc::gc-write32 #x000031CC #x928E001C) ; stw r20, 0x1C(r14) (fpscr_inexact)
(sys.gc::gc-write32 #x000031D0 #xFCC11824) ; fdiv f6, f1, f3 (1.0 / 0.0)
(sys.gc::gc-write32 #x000031D4 #xFC80048E) ; mffs f4
(sys.gc::gc-write32 #x000031D8 #xD8930018) ; stfd f4, 0x18(r19)
(sys.gc::gc-write32 #x000031DC #x8293001C) ; lwz r20, 0x1C(r19) (low 32 = FPSCR)
(sys.gc::gc-write32 #x000031E0 #x928E0020) ; stw r20, 0x20(r14) (fpscr_divzero)
(sys.gc::gc-write32 #x000031E4 #x826E0000) ; lwz r19, 0x00(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x000031E8 #x2C130001) ; cmpwi r19, 1
(sys.gc::gc-write32 #x000031EC #x4082FFF8) ; bne wait_ipc
(sys.gc::gc-write32 #x000031F0 #x828F0000) ; lwz r20, 0x00(r15) (seeprom_rb_word)
(sys.gc::gc-write32 #x000031F4 #x928E0028) ; stw r20, 0x28(r14) (store seeprom_rb_word)
(sys.gc::gc-write32 #x000031F8 #x82AF0004) ; lwz r21, 0x04(r15) (seeprom_rb_status)
(sys.gc::gc-write32 #x000031FC #x3AC00000) ; li r22, 0
(sys.gc::gc-write32 #x00003200 #x62D6A5C3) ; ori r22, r22, 0xA5C3
(sys.gc::gc-write32 #x00003204 #x7C14B000) ; cmpw r20, r22
(sys.gc::gc-write32 #x00003208 #x40820014) ; bne send_ack
(sys.gc::gc-write32 #x0000320C #x2C150001) ; cmpwi r21, 1
(sys.gc::gc-write32 #x00003210 #x4082000C) ; bne send_ack
(sys.gc::gc-write32 #x00003214 #x3A600001) ; li r19, 1
(sys.gc::gc-write32 #x00003218 #x926E0024) ; stw r19, 0x24(r14) (seeprom_rb_ok=1)
(sys.gc::gc-write32 #x0000321C #x3E60B148) ; lis r19, 0xB148
(sys.gc::gc-write32 #x00003220 #x6273AC00) ; ori r19, r19, 0xAC00
(sys.gc::gc-write32 #x00003224 #x92710000) ; stw r19, 0x00(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003228 #x3A600011) ; li r19, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x0000322C #x92710004) ; stw r19, 0x04(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003230 #x3E60B148) ; lis r19, 0xB148
(sys.gc::gc-write32 #x00003234 #x6273D00E) ; ori r19, r19, 0xD00E
(sys.gc::gc-write32 #x00003238 #x926E002C) ; stw r19, 0x2C(r14) (ppc_done LAST)
(sys.gc::gc-write32 #x0000323C #x48000000) ; b . (halt)

;; === Starlet Boot0 reset vector (FFFF0000h) -> SRAM main (0D400040h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x0D400040) ; jump to Starlet SRAM main

;; === Starlet ARM926EJ-S main program in internal SRAM (0D400040h) ===
(starlet-sram-write32 #x0040 #xE59F0190) ; LDR R0, =HW_BASE (0x0D800000)
(starlet-sram-write32 #x0044 #xE59F8190) ; LDR R8, =ARM_STATS (0x10004100)
(starlet-sram-write32 #x0048 #xE59F9190) ; LDR R9, =SHARED_MEM2 (0x10050000)
(starlet-sram-write32 #x004C #xE59F1190) ; LDR R1, =BOOT0_LOCK (0x00001000)
(starlet-sram-write32 #x0050 #xE580118C) ; STR R1, [R0, #0x18C] (HW_BOOT0)
(starlet-sram-write32 #x0054 #xE3A01010) ; MOV R1, #0x10 (IY1)
(starlet-sram-write32 #x0058 #xE580100C) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x005C #xE3E02000) ; MVN R2, #0 (0xFFFFFFFF)
(starlet-sram-write32 #x0060 #xE5802194) ; STR R2, [R0, #0x194] (HW_RESETS release Broadway)
(starlet-sram-write32 #x0064 #xE590100C) ; LDR R1, [R0, #0x00C]
(starlet-sram-write32 #x0068 #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x006C #x0AFFFFFC) ; BEQ poll_x1_start
(starlet-sram-write32 #x0070 #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x0074 #xE5883000) ; STR R3, [R8, #0x000] (arm_start_ppcmsg)
(starlet-sram-write32 #x0078 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x007C #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x0080 #xE5802038) ; STR R2, [R0, #0x038] (clear HW_ARMIRQFLAG)
(starlet-sram-write32 #x0084 #xE3A0AC04) ; MOV R10, #0x0400 (CS)
(starlet-sram-write32 #x0088 #xE3A0BC08) ; MOV R11, #0x0800 (CLK)
(starlet-sram-write32 #x008C #xE3A0CC10) ; MOV R12, #0x1000 (MOSI)
(starlet-sram-write32 #x0090 #xE3A06C20) ; MOV R6, #0x2000 (MISO)
(starlet-sram-write32 #x0094 #xE18A100B) ; ORR R1, R10, R11
(starlet-sram-write32 #x0098 #xE181100C) ; ORR R1, R1, R12 (0x1C00)
(starlet-sram-write32 #x009C #xE58010E4) ; STR R1, [R0, #0x0E4] (HW_GPIO_DIR)
(starlet-sram-write32 #x00A0 #xE3A01000) ; MOV R1, #0
(starlet-sram-write32 #x00A4 #xE58010E0) ; STR R1, [R0, #0x0E0] (CS low)
(starlet-sram-write32 #x00A8 #xE59F4138) ; LDR R4, =0x260 (EWEN)
(starlet-sram-write32 #x00AC #xE3A0500A) ; MOV R5, #10
(starlet-sram-write32 #x00B0 #xEB00003C) ; BL send_bits
(starlet-sram-write32 #x00B4 #xE3A01000) ; MOV R1, #0
(starlet-sram-write32 #x00B8 #xE58010E0) ; STR R1, [R0, #0x0E0] (CS low)
(starlet-sram-write32 #x00BC #xE59F4128) ; LDR R4, =0x287 (WRITE slot 7)
(starlet-sram-write32 #x00C0 #xE3A0500A) ; MOV R5, #10
(starlet-sram-write32 #x00C4 #xEB000037) ; BL send_bits
(starlet-sram-write32 #x00C8 #xE59F4120) ; LDR R4, =0xA5C3
(starlet-sram-write32 #x00CC #xE5884004) ; STR R4, [R8, #0x004] (seeprom_word_wr)
(starlet-sram-write32 #x00D0 #xE3A05010) ; MOV R5, #16
(starlet-sram-write32 #x00D4 #xEB000033) ; BL send_bits
(starlet-sram-write32 #x00D8 #xE3A01000) ; MOV R1, #0
(starlet-sram-write32 #x00DC #xE58010E0) ; STR R1, [R0, #0x0E0] (CS low)
(starlet-sram-write32 #x00E0 #xE59F410C) ; LDR R4, =0x307 (READ slot 7)
(starlet-sram-write32 #x00E4 #xE3A0500A) ; MOV R5, #10
(starlet-sram-write32 #x00E8 #xEB00002E) ; BL send_bits
(starlet-sram-write32 #x00EC #xE3A07000) ; MOV R7, #0 (readback accum)
(starlet-sram-write32 #x00F0 #xE3A05010) ; MOV R5, #16
(starlet-sram-write32 #x00F4 #xE580A0E0) ; STR R10, [R0, #0x0E0] (CS, CLK=0)
(starlet-sram-write32 #x00F8 #xE18A100B) ; ORR R1, R10, R11 (CS | CLK)
(starlet-sram-write32 #x00FC #xE58010E0) ; STR R1, [R0, #0x0E0] (rising edge)
(starlet-sram-write32 #x0100 #xE59020E8) ; LDR R2, [R0, #0x0E8] (HW_GPIO_IN)
(starlet-sram-write32 #x0104 #xE1A07087) ; LSL R7, R7, #1
(starlet-sram-write32 #x0108 #xE1120006) ; TST R2, R6 (MISO bit 13)
(starlet-sram-write32 #x010C #x13877001) ; ORRNE R7, R7, #1
(starlet-sram-write32 #x0110 #xE2555001) ; SUBS R5, R5, #1
(starlet-sram-write32 #x0114 #x1AFFFFF6) ; BNE read_loop
(starlet-sram-write32 #x0118 #xE3A01000) ; MOV R1, #0
(starlet-sram-write32 #x011C #xE58010E0) ; STR R1, [R0, #0x0E0] (CS low)
(starlet-sram-write32 #x0120 #xE5887008) ; STR R7, [R8, #0x008] (seeprom_word_rd)
(starlet-sram-write32 #x0124 #xE59F40CC) ; LDR R4, =0x200 (EWDS)
(starlet-sram-write32 #x0128 #xE3A0500A) ; MOV R5, #10
(starlet-sram-write32 #x012C #xEB00001D) ; BL send_bits
(starlet-sram-write32 #x0130 #xE3A01000) ; MOV R1, #0
(starlet-sram-write32 #x0134 #xE58010E0) ; STR R1, [R0, #0x0E0] (CS low)
(starlet-sram-write32 #x0138 #xE59F40B0) ; LDR R4, =0xA5C3
(starlet-sram-write32 #x013C #xE3A03000) ; MOV R3, #0 (seeprom_match)
(starlet-sram-write32 #x0140 #xE1570004) ; CMP R7, R4
(starlet-sram-write32 #x0144 #x03A03001) ; MOVEQ R3, #1
(starlet-sram-write32 #x0148 #xE588300C) ; STR R3, [R8, #0x00C] (seeprom_match)
(starlet-sram-write32 #x014C #xE3A01000) ; MOV R1, #0
(starlet-sram-write32 #x0150 #xE5C91000) ; STRB R1, [R9, #0] (00h)
(starlet-sram-write32 #x0154 #xE5C91001) ; STRB R1, [R9, #1] (00h)
(starlet-sram-write32 #x0158 #xE1A02427) ; LSR R2, R7, #8 (hi byte of R7)
(starlet-sram-write32 #x015C #xE5C92002) ; STRB R2, [R9, #2]
(starlet-sram-write32 #x0160 #xE5C97003) ; STRB R7, [R9, #3] (lo byte of R7)
(starlet-sram-write32 #x0164 #xE5C91004) ; STRB R1, [R9, #4]
(starlet-sram-write32 #x0168 #xE5C91005) ; STRB R1, [R9, #5]
(starlet-sram-write32 #x016C #xE5C91006) ; STRB R1, [R9, #6]
(starlet-sram-write32 #x0170 #xE5C93007) ; STRB R3, [R9, #7] (status byte)
(starlet-sram-write32 #x0174 #xE5809008) ; STR R9, [R0, #0x008] (HW_IPC_ARMMSG=10050000h)
(starlet-sram-write32 #x0178 #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x017C #xE580200C) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x0180 #xE590100C) ; LDR R1, [R0, #0x00C]
(starlet-sram-write32 #x0184 #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x0188 #x0AFFFFFC) ; BEQ poll_x1_ack
(starlet-sram-write32 #x018C #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x0190 #xE5883010) ; STR R3, [R8, #0x010] (arm_ack_ppcmsg)
(starlet-sram-write32 #x0194 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x0198 #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x019C #xE59F2058) ; LDR R2, =ARM_DONE (0xCAFEBABE)
(starlet-sram-write32 #x01A0 #xE5882014) ; STR R2, [R8, #0x014] (arm_done LE)
(starlet-sram-write32 #x01A4 #xEAFFFFFE) ; B . (halt)
(starlet-sram-write32 #x01A8 #xE2555001) ; SUBS R5, R5, #1 (bit index = nbits-1)
(starlet-sram-write32 #x01AC #xE3A03001) ; MOV R3, #1
(starlet-sram-write32 #x01B0 #xE1A03513) ; LSL R3, R3, R5 (mask = 1 << idx)
(starlet-sram-write32 #x01B4 #xE1A0100A) ; MOV R1, R10 (CS)
(starlet-sram-write32 #x01B8 #xE1140003) ; TST R4, R3
(starlet-sram-write32 #x01BC #x1181100C) ; ORRNE R1, R1, R12 (| MOSI)
(starlet-sram-write32 #x01C0 #xE58010E0) ; STR R1, [R0, #0x0E0] (CLK=0)
(starlet-sram-write32 #x01C4 #xE181200B) ; ORR R2, R1, R11 (| CLK)
(starlet-sram-write32 #x01C8 #xE58020E0) ; STR R2, [R0, #0x0E0] (CLK=1 rising edge)
(starlet-sram-write32 #x01CC #xE3550000) ; CMP R5, #0
(starlet-sram-write32 #x01D0 #x1AFFFFF4) ; BNE send_bits
(starlet-sram-write32 #x01D4 #xE12FFF1E) ; BX LR
(starlet-sram-write32 #x01D8 #x0D800000) ; .word HW_BASE
(starlet-sram-write32 #x01DC #x10004100) ; .word ARM_STATS
(starlet-sram-write32 #x01E0 #x10050000) ; .word SHARED_MEM2
(starlet-sram-write32 #x01E4 #x00001000) ; .word BOOT0_LOCK
(starlet-sram-write32 #x01E8 #x00000260) ; .word EWEN (10b)
(starlet-sram-write32 #x01EC #x00000287) ; .word WRITE_CMD slot 7 (10b)
(starlet-sram-write32 #x01F0 #x0000A5C3) ; .word SEEPROM_VAL (A5C3h)
(starlet-sram-write32 #x01F4 #x00000307) ; .word READ_CMD slot 7 (10b)
(starlet-sram-write32 #x01F8 #x00000200) ; .word EWDS (10b)
(starlet-sram-write32 #x01FC #xCAFEBABE) ; .word ARM_DONE

;; Bounded coupled dual-CPU execution until both CPUs write done markers.
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 6000)
                   (or (/= (sys.gc::gc-read32 #x1000402C) #xB148D00E)
                       (/= (mem-read 32 #x10004114 :le) #xCAFEBABE)))
        do (starlet-step-dual 1 4)
           (setq steps (+ steps 1)))
  (format t "ipc: irq-cnt=~D armmsg=~8,'0X start=~8,'0X ack=~8,'0X arm-done=~8,'0X ppc-done=~8,'0X~%"
          (sys.gc::gc-read32 #x10004000)
          (sys.gc::gc-read32 #x10004004)
          (mem-read 32 #x10004100 :le)
          (mem-read 32 #x10004110 :le)
          (mem-read 32 #x10004114 :le)
          (sys.gc::gc-read32 #x1000402C))
  (format t "seeprom: wr=~4,'0X rd=~4,'0X arm-match=~D ppc-rb=~4,'0X ppc-ok=~D slot7=~4,'0X~%"
          (mem-read 32 #x10004104 :le)
          (mem-read 32 #x10004108 :le)
          (mem-read 32 #x1000410C :le)
          (sys.gc::gc-read32 #x10004028)
          (sys.gc::gc-read32 #x10004024)
          (sys.gc::hw-get-seeprom-word 7))
  (format t "ppc-cas: ok-val=~8,'0X ok-cr0=~D fail-mem=~8,'0X fail-cr0=~D~%"
          (sys.gc::gc-read32 #x10004008)
          (sys.gc::gc-read32 #x1000400C)
          (sys.gc::gc-read32 #x10004010)
          (sys.gc::gc-read32 #x10004014))
  (format t "ppc-fpscr: clr=~8,'0X inexact=~8,'0X divzero=~8,'0X~%"
          (sys.gc::gc-read32 #x10004018)
          (sys.gc::gc-read32 #x1000401C)
          (sys.gc::gc-read32 #x10004020))
  (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*)
  (format t "lle-batch148: done~%"))
