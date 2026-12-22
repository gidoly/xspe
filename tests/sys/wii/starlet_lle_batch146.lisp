;;;; starlet_lle_batch146.lisp - Wii LLE Milestone Batch 146: Coupled Live Dual-CPU
;;;; Starlet HW_AES-128-CBC (0D020000h) Encrypt -> HW_SDHC0 (0D070000h) CMD24 SDMA
;;;; write (sector 4) -> CMD17 SDMA readback -> HW_AES-128-CBC Decrypt round-trip
;;;; paired with Broadway mfspr/mtspr (L2CR/HID0/HID2/WPAR), dcbz cache-line zeroing,
;;;; and HW_IPC doorbell handshake.
;;;;   Starlet (ARM926EJ-S, telemetry 10004100h LE): Boot0 -> SRAM, locks
;;;;     HW_BOOT0, releases Broadway, handles start X1, encrypts 16B plaintext
;;;;     at 10050000h into 10050100h, writes sector 4 via CMD24, reads sector 4
;;;;     into 10050200h via CMD17, decrypts into 10050300h, notifies Broadway via
;;;;     HW_IPC_ARMMSG=10050300h, waits for final X1 ACK (B146AC00h), writes
;;;;     arm_done=CAFEBABEh, and parks.
;;;;   Broadway (PPC32, telemetry 10004000h BE): exercises mfspr/mtspr on
;;;;     L2CR/HID0/HID2/WPAR and dcbz (32B zero at 80005000h), verifies ct_diff,
;;;;     sd_match, and pt_match across 90050000h..9005030Fh, sends final X1 ACK
;;;;     (B146AC00h), writes ppc_done=B146D00Eh, and halts.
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
;; Starlet 10004100h-100041FFh) and shared crypto/SDHC0 buffers (10050000h-100504FFh).
(dotimes (i 128)
  (sys.gc::gc-write32 (+ #x10004000 (ash i 2)) 0))
(dotimes (i 320)
  (sys.gc::gc-write32 (+ #x10050000 (ash i 2)) 0))

;; Seed 16-byte plaintext at 10050000h (30313233 .. 3C3D3E3F).
(dotimes (i 16)
  (mem-write 8 (+ #x10050000 i) (logand (+ #x30 i) #xFF)))

;; Seed 32-byte line at PA 00005000h (VA 80005000h) with non-zero pattern for dcbz test.
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) #xDEADBEEF))

;; Clear initial PI_INTSR causes and mask all PI IRQs before Broadway enables them.
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)
(sys.gc::gc-write32 #x0C003004 0)

;; Configure Broadway BATs; MSR = EE | IR | DR (0x8030) at VA 0x80003100.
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
        (sys.gc::ppu-msr cpu) #x00008030             ; EE | IR | DR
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
(sys.gc::gc-write32 #x00003124 #x3E60B146) ; lis r19, 0xB146
(sys.gc::gc-write32 #x00003128 #x62730001) ; ori r19, r19, 0x0001
(sys.gc::gc-write32 #x0000312C #x92710000) ; stw r19, 0x00(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003130 #x3A600011) ; li r19, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x00003134 #x92710004) ; stw r19, 0x04(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003138 #x3E608000) ; lis r19, 0x8000 (L2CR L2E)
(sys.gc::gc-write32 #x0000313C #x7E79FBA6) ; mtspr L2CR, r19
(sys.gc::gc-write32 #x00003140 #x7E99FAA6) ; mfspr r20, L2CR
(sys.gc::gc-write32 #x00003144 #x928E0014) ; stw r20, 0x14(r14) (l2cr_rb)
(sys.gc::gc-write32 #x00003148 #x3E600011) ; lis r19, 0x0011 (HID0)
(sys.gc::gc-write32 #x0000314C #x6273C464) ; ori r19, r19, 0xC464
(sys.gc::gc-write32 #x00003150 #x7E70FBA6) ; mtspr HID0, r19
(sys.gc::gc-write32 #x00003154 #x7E90FAA6) ; mfspr r20, HID0
(sys.gc::gc-write32 #x00003158 #x928E0018) ; stw r20, 0x18(r14) (hid0_rb)
(sys.gc::gc-write32 #x0000315C #x3E60E080) ; lis r19, 0xE080 (HID2)
(sys.gc::gc-write32 #x00003160 #x7E78E3A6) ; mtspr HID2, r19
(sys.gc::gc-write32 #x00003164 #x7E98E2A6) ; mfspr r20, HID2
(sys.gc::gc-write32 #x00003168 #x928E001C) ; stw r20, 0x1C(r14) (hid2_rb)
(sys.gc::gc-write32 #x0000316C #x3E600C00) ; lis r19, 0x0C00 (WPAR)
(sys.gc::gc-write32 #x00003170 #x62738000) ; ori r19, r19, 0x8000
(sys.gc::gc-write32 #x00003174 #x7E79E3A6) ; mtspr WPAR, r19
(sys.gc::gc-write32 #x00003178 #x7E99E2A6) ; mfspr r20, WPAR
(sys.gc::gc-write32 #x0000317C #x928E0020) ; stw r20, 0x20(r14) (wpar_rb)
(sys.gc::gc-write32 #x00003180 #x3E608000) ; lis r19, 0x8000
(sys.gc::gc-write32 #x00003184 #x62735000) ; ori r19, r19, 0x5000
(sys.gc::gc-write32 #x00003188 #x7C009FEC) ; dcbz 0, r19 (zero 32B line)
(sys.gc::gc-write32 #x0000318C #x82930000) ; lwz r20, 0x00(r19)
(sys.gc::gc-write32 #x00003190 #x2C140000) ; cmpwi r20, 0
(sys.gc::gc-write32 #x00003194 #x40820060) ; bne dcbz_fail
(sys.gc::gc-write32 #x00003198 #x82930004) ; lwz r20, 0x04(r19)
(sys.gc::gc-write32 #x0000319C #x2C140000) ; cmpwi r20, 0
(sys.gc::gc-write32 #x000031A0 #x40820054) ; bne dcbz_fail
(sys.gc::gc-write32 #x000031A4 #x82930008) ; lwz r20, 0x08(r19)
(sys.gc::gc-write32 #x000031A8 #x2C140000) ; cmpwi r20, 0
(sys.gc::gc-write32 #x000031AC #x40820048) ; bne dcbz_fail
(sys.gc::gc-write32 #x000031B0 #x8293000C) ; lwz r20, 0x0C(r19)
(sys.gc::gc-write32 #x000031B4 #x2C140000) ; cmpwi r20, 0
(sys.gc::gc-write32 #x000031B8 #x4082003C) ; bne dcbz_fail
(sys.gc::gc-write32 #x000031BC #x82930010) ; lwz r20, 0x10(r19)
(sys.gc::gc-write32 #x000031C0 #x2C140000) ; cmpwi r20, 0
(sys.gc::gc-write32 #x000031C4 #x40820030) ; bne dcbz_fail
(sys.gc::gc-write32 #x000031C8 #x82930014) ; lwz r20, 0x14(r19)
(sys.gc::gc-write32 #x000031CC #x2C140000) ; cmpwi r20, 0
(sys.gc::gc-write32 #x000031D0 #x40820024) ; bne dcbz_fail
(sys.gc::gc-write32 #x000031D4 #x82930018) ; lwz r20, 0x18(r19)
(sys.gc::gc-write32 #x000031D8 #x2C140000) ; cmpwi r20, 0
(sys.gc::gc-write32 #x000031DC #x40820018) ; bne dcbz_fail
(sys.gc::gc-write32 #x000031E0 #x8293001C) ; lwz r20, 0x1C(r19)
(sys.gc::gc-write32 #x000031E4 #x2C140000) ; cmpwi r20, 0
(sys.gc::gc-write32 #x000031E8 #x4082000C) ; bne dcbz_fail
(sys.gc::gc-write32 #x000031EC #x3A800001) ; li r20, 1
(sys.gc::gc-write32 #x000031F0 #x928E0024) ; stw r20, 0x24(r14) (dcbz_ok=1)
(sys.gc::gc-write32 #x000031F4 #x826E0000) ; lwz r19, 0x00(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x000031F8 #x2C130001) ; cmpwi r19, 1
(sys.gc::gc-write32 #x000031FC #x4082FFF8) ; bne wait_ipc
(sys.gc::gc-write32 #x00003200 #x828F0100) ; lwz r20, 0x0100(r15) (ct_w0)
(sys.gc::gc-write32 #x00003204 #x928E0028) ; stw r20, 0x28(r14)
(sys.gc::gc-write32 #x00003208 #x82AF0300) ; lwz r21, 0x0300(r15) (pt_w0)
(sys.gc::gc-write32 #x0000320C #x92AE002C) ; stw r21, 0x2C(r14)
(sys.gc::gc-write32 #x00003210 #x82CF0000) ; lwz r22, 0x0000(r15) (orig_w0)
(sys.gc::gc-write32 #x00003214 #x7C14B000) ; cmpw r20, r22
(sys.gc::gc-write32 #x00003218 #x4182000C) ; beq chk_sd
(sys.gc::gc-write32 #x0000321C #x3A600001) ; li r19, 1
(sys.gc::gc-write32 #x00003220 #x926E0008) ; stw r19, 0x08(r14) (ct_diff=1)
(sys.gc::gc-write32 #x00003224 #x828F0100) ; lwz r20, 0x0100(r15)
(sys.gc::gc-write32 #x00003228 #x82AF0200) ; lwz r21, 0x0200(r15)
(sys.gc::gc-write32 #x0000322C #x7C14A800) ; cmpw r20, r21
(sys.gc::gc-write32 #x00003230 #x4082003C) ; bne chk_pt
(sys.gc::gc-write32 #x00003234 #x828F0104) ; lwz r20, 0x0104(r15)
(sys.gc::gc-write32 #x00003238 #x82AF0204) ; lwz r21, 0x0204(r15)
(sys.gc::gc-write32 #x0000323C #x7C14A800) ; cmpw r20, r21
(sys.gc::gc-write32 #x00003240 #x4082002C) ; bne chk_pt
(sys.gc::gc-write32 #x00003244 #x828F0108) ; lwz r20, 0x0108(r15)
(sys.gc::gc-write32 #x00003248 #x82AF0208) ; lwz r21, 0x0208(r15)
(sys.gc::gc-write32 #x0000324C #x7C14A800) ; cmpw r20, r21
(sys.gc::gc-write32 #x00003250 #x4082001C) ; bne chk_pt
(sys.gc::gc-write32 #x00003254 #x828F010C) ; lwz r20, 0x010C(r15)
(sys.gc::gc-write32 #x00003258 #x82AF020C) ; lwz r21, 0x020C(r15)
(sys.gc::gc-write32 #x0000325C #x7C14A800) ; cmpw r20, r21
(sys.gc::gc-write32 #x00003260 #x4082000C) ; bne chk_pt
(sys.gc::gc-write32 #x00003264 #x3A600001) ; li r19, 1
(sys.gc::gc-write32 #x00003268 #x926E000C) ; stw r19, 0x0C(r14) (sd_match=1)
(sys.gc::gc-write32 #x0000326C #x828F0000) ; lwz r20, 0x0000(r15)
(sys.gc::gc-write32 #x00003270 #x82AF0300) ; lwz r21, 0x0300(r15)
(sys.gc::gc-write32 #x00003274 #x7C14A800) ; cmpw r20, r21
(sys.gc::gc-write32 #x00003278 #x4082003C) ; bne send_ack
(sys.gc::gc-write32 #x0000327C #x828F0004) ; lwz r20, 0x0004(r15)
(sys.gc::gc-write32 #x00003280 #x82AF0304) ; lwz r21, 0x0304(r15)
(sys.gc::gc-write32 #x00003284 #x7C14A800) ; cmpw r20, r21
(sys.gc::gc-write32 #x00003288 #x4082002C) ; bne send_ack
(sys.gc::gc-write32 #x0000328C #x828F0008) ; lwz r20, 0x0008(r15)
(sys.gc::gc-write32 #x00003290 #x82AF0308) ; lwz r21, 0x0308(r15)
(sys.gc::gc-write32 #x00003294 #x7C14A800) ; cmpw r20, r21
(sys.gc::gc-write32 #x00003298 #x4082001C) ; bne send_ack
(sys.gc::gc-write32 #x0000329C #x828F000C) ; lwz r20, 0x000C(r15)
(sys.gc::gc-write32 #x000032A0 #x82AF030C) ; lwz r21, 0x030C(r15)
(sys.gc::gc-write32 #x000032A4 #x7C14A800) ; cmpw r20, r21
(sys.gc::gc-write32 #x000032A8 #x4082000C) ; bne send_ack
(sys.gc::gc-write32 #x000032AC #x3A600001) ; li r19, 1
(sys.gc::gc-write32 #x000032B0 #x926E0010) ; stw r19, 0x10(r14) (pt_match=1)
(sys.gc::gc-write32 #x000032B4 #x3E60B146) ; lis r19, 0xB146
(sys.gc::gc-write32 #x000032B8 #x6273AC00) ; ori r19, r19, 0xAC00
(sys.gc::gc-write32 #x000032BC #x92710000) ; stw r19, 0x00(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x000032C0 #x3A600011) ; li r19, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x000032C4 #x92710004) ; stw r19, 0x04(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x000032C8 #x3E60B146) ; lis r19, 0xB146
(sys.gc::gc-write32 #x000032CC #x6273D00E) ; ori r19, r19, 0xD00E
(sys.gc::gc-write32 #x000032D0 #x926E0030) ; stw r19, 0x30(r14) (ppc_done LAST)
(sys.gc::gc-write32 #x000032D4 #x48000000) ; b . (halt)

;; === Starlet Boot0 reset vector (FFFF0000h) -> SRAM main (0D400040h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x0D400040) ; jump to Starlet SRAM main

;; === Starlet ARM926EJ-S main program in internal SRAM (0D400040h) ===
(starlet-sram-write32 #x0040 #xE59F0180) ; LDR R0, =HW_BASE (0x0D800000)
(starlet-sram-write32 #x0044 #xE59F8180) ; LDR R8, =ARM_STATS (0x10004100)
(starlet-sram-write32 #x0048 #xE59F9180) ; LDR R9, =SD0_BASE (0x0D070000)
(starlet-sram-write32 #x004C #xE59FA180) ; LDR R10, =AES_BASE (0x0D020000)
(starlet-sram-write32 #x0050 #xE59F4180) ; LDR R4, =PT_BUF (0x10050000)
(starlet-sram-write32 #x0054 #xE59F5180) ; LDR R5, =CT_BUF (0x10050100)
(starlet-sram-write32 #x0058 #xE59F6180) ; LDR R6, =SD_RD_BUF (0x10050200)
(starlet-sram-write32 #x005C #xE59F7180) ; LDR R7, =DEC_BUF (0x10050300)
(starlet-sram-write32 #x0060 #xE59F1180) ; LDR R1, =BOOT0_LOCK (0x00001000)
(starlet-sram-write32 #x0064 #xE580118C) ; STR R1, [R0, #0x18C] (HW_BOOT0)
(starlet-sram-write32 #x0068 #xE3A01010) ; MOV R1, #0x10 (IY1)
(starlet-sram-write32 #x006C #xE580100C) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x0070 #xE3E02000) ; MVN R2, #0 (0xFFFFFFFF)
(starlet-sram-write32 #x0074 #xE5802194) ; STR R2, [R0, #0x194] (HW_RESETS release Broadway)
(starlet-sram-write32 #x0078 #xE590100C) ; LDR R1, [R0, #0x00C]
(starlet-sram-write32 #x007C #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x0080 #x0AFFFFFC) ; BEQ poll_x1_start
(starlet-sram-write32 #x0084 #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x0088 #xE5883000) ; STR R3, [R8, #0x000] (arm_start_ppcmsg)
(starlet-sram-write32 #x008C #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x0090 #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x0094 #xE5802038) ; STR R2, [R0, #0x038] (clear HW_ARMIRQFLAG)
(starlet-sram-write32 #x0098 #xE59F114C) ; LDR R1, =KEY0
(starlet-sram-write32 #x009C #xE58A100C) ; STR R1, [R10, #0x00C] (HW_AES_KEY FIFO)
(starlet-sram-write32 #x00A0 #xE59F1148) ; LDR R1, =KEY1
(starlet-sram-write32 #x00A4 #xE58A100C) ; STR R1, [R10, #0x00C]
(starlet-sram-write32 #x00A8 #xE59F1144) ; LDR R1, =KEY2
(starlet-sram-write32 #x00AC #xE58A100C) ; STR R1, [R10, #0x00C]
(starlet-sram-write32 #x00B0 #xE59F1140) ; LDR R1, =KEY3
(starlet-sram-write32 #x00B4 #xE58A100C) ; STR R1, [R10, #0x00C]
(starlet-sram-write32 #x00B8 #xE59F113C) ; LDR R1, =IV0
(starlet-sram-write32 #x00BC #xE58A1010) ; STR R1, [R10, #0x010] (HW_AES_IV FIFO)
(starlet-sram-write32 #x00C0 #xE59F1138) ; LDR R1, =IV1
(starlet-sram-write32 #x00C4 #xE58A1010) ; STR R1, [R10, #0x010]
(starlet-sram-write32 #x00C8 #xE59F1134) ; LDR R1, =IV2
(starlet-sram-write32 #x00CC #xE58A1010) ; STR R1, [R10, #0x010]
(starlet-sram-write32 #x00D0 #xE59F1130) ; LDR R1, =IV3
(starlet-sram-write32 #x00D4 #xE58A1010) ; STR R1, [R10, #0x010]
(starlet-sram-write32 #x00D8 #xE58A4004) ; STR R4, [R10, #0x004] (HW_AES_SRC=10050000h)
(starlet-sram-write32 #x00DC #xE58A5008) ; STR R5, [R10, #0x008] (HW_AES_DST=10050100h)
(starlet-sram-write32 #x00E0 #xE59F1124) ; LDR R1, =AES_ENC_EXEC (0x90000000)
(starlet-sram-write32 #x00E4 #xE58A1000) ; STR R1, [R10, #0x000] (HW_AES_CTRL encrypt 1 blk)
(starlet-sram-write32 #x00E8 #xE59A1000) ; LDR R1, [R10, #0x000]
(starlet-sram-write32 #x00EC #xE5881004) ; STR R1, [R8, #0x004] (aes_enc_ctrl)
(starlet-sram-write32 #x00F0 #xE59A1004) ; LDR R1, [R10, #0x004]
(starlet-sram-write32 #x00F4 #xE5881008) ; STR R1, [R8, #0x008] (aes_enc_src)
(starlet-sram-write32 #x00F8 #xE59A1008) ; LDR R1, [R10, #0x008]
(starlet-sram-write32 #x00FC #xE588100C) ; STR R1, [R8, #0x00C] (aes_enc_dst)
(starlet-sram-write32 #x0100 #xE59F110C) ; LDR R1, =SD0_CLK_EN (0x000E0101)
(starlet-sram-write32 #x0104 #xE589102C) ; STR R1, [R9, #0x02C] (CLOCK_CONTROL)
(starlet-sram-write32 #x0108 #xE3A01003) ; MOV R1, #0x03 (CMD | XFER_COMPLETE)
(starlet-sram-write32 #x010C #xE5891034) ; STR R1, [R9, #0x034] (INT_STATUS_EN)
(starlet-sram-write32 #x0110 #xE5891038) ; STR R1, [R9, #0x038] (INT_SIGNAL_EN)
(starlet-sram-write32 #x0114 #xE5895000) ; STR R5, [R9, #0x000] (SDMA_SYSADDR=10050100h)
(starlet-sram-write32 #x0118 #xE59F10F8) ; LDR R1, =BLK_1X512 (0x00010200)
(starlet-sram-write32 #x011C #xE5891004) ; STR R1, [R9, #0x004] (BLKSIZE_BLKCNT)
(starlet-sram-write32 #x0120 #xE3A01004) ; MOV R1, #4 (sector 4)
(starlet-sram-write32 #x0124 #xE5891008) ; STR R1, [R9, #0x008] (ARGUMENT)
(starlet-sram-write32 #x0128 #xE59F10EC) ; LDR R1, =CMD24_WRITE (0x18200003)
(starlet-sram-write32 #x012C #xE589100C) ; STR R1, [R9, #0x00C] (COMMAND = CMD24)
(starlet-sram-write32 #x0130 #xE5991030) ; LDR R1, [R9, #0x030] (INT_STATUS)
(starlet-sram-write32 #x0134 #xE5881010) ; STR R1, [R8, #0x010] (sd0_wr_sts)
(starlet-sram-write32 #x0138 #xE5991000) ; LDR R1, [R9, #0x000] (SDMA_SYSADDR after)
(starlet-sram-write32 #x013C #xE5881014) ; STR R1, [R8, #0x014] (sd0_wr_sysaddr)
(starlet-sram-write32 #x0140 #xE3A01003) ; MOV R1, #0x03
(starlet-sram-write32 #x0144 #xE5891030) ; STR R1, [R9, #0x030] (INT_STATUS W1C)
(starlet-sram-write32 #x0148 #xE5896000) ; STR R6, [R9, #0x000] (SDMA_SYSADDR=10050200h)
(starlet-sram-write32 #x014C #xE59F10C4) ; LDR R1, =BLK_1X512 (0x00010200)
(starlet-sram-write32 #x0150 #xE5891004) ; STR R1, [R9, #0x004] (BLKSIZE_BLKCNT)
(starlet-sram-write32 #x0154 #xE3A01004) ; MOV R1, #4 (sector 4)
(starlet-sram-write32 #x0158 #xE5891008) ; STR R1, [R9, #0x008] (ARGUMENT)
(starlet-sram-write32 #x015C #xE59F10BC) ; LDR R1, =CMD17_READ (0x11200013)
(starlet-sram-write32 #x0160 #xE589100C) ; STR R1, [R9, #0x00C] (COMMAND = CMD17)
(starlet-sram-write32 #x0164 #xE5991030) ; LDR R1, [R9, #0x030] (INT_STATUS)
(starlet-sram-write32 #x0168 #xE5881018) ; STR R1, [R8, #0x018] (sd0_rd_sts)
(starlet-sram-write32 #x016C #xE5991000) ; LDR R1, [R9, #0x000] (SDMA_SYSADDR after)
(starlet-sram-write32 #x0170 #xE588101C) ; STR R1, [R8, #0x01C] (sd0_rd_sysaddr)
(starlet-sram-write32 #x0174 #xE3A01003) ; MOV R1, #0x03
(starlet-sram-write32 #x0178 #xE5891030) ; STR R1, [R9, #0x030] (INT_STATUS W1C)
(starlet-sram-write32 #x017C #xE58A6004) ; STR R6, [R10, #0x004] (HW_AES_SRC=10050200h)
(starlet-sram-write32 #x0180 #xE58A7008) ; STR R7, [R10, #0x008] (HW_AES_DST=10050300h)
(starlet-sram-write32 #x0184 #xE59F1084) ; LDR R1, =AES_DEC_EXEC (0x98000000)
(starlet-sram-write32 #x0188 #xE58A1000) ; STR R1, [R10, #0x000] (HW_AES_CTRL decrypt 1 blk)
(starlet-sram-write32 #x018C #xE59A1000) ; LDR R1, [R10, #0x000]
(starlet-sram-write32 #x0190 #xE5881020) ; STR R1, [R8, #0x020] (aes_dec_ctrl)
(starlet-sram-write32 #x0194 #xE5807008) ; STR R7, [R0, #0x008] (HW_IPC_ARMMSG=10050300h)
(starlet-sram-write32 #x0198 #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x019C #xE580200C) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x01A0 #xE590100C) ; LDR R1, [R0, #0x00C]
(starlet-sram-write32 #x01A4 #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x01A8 #x0AFFFFFC) ; BEQ poll_x1_ack
(starlet-sram-write32 #x01AC #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x01B0 #xE5883024) ; STR R3, [R8, #0x024] (arm_ack_ppcmsg)
(starlet-sram-write32 #x01B4 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x01B8 #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x01BC #xE59F2060) ; LDR R2, =ARM_DONE (0xCAFEBABE)
(starlet-sram-write32 #x01C0 #xE5882028) ; STR R2, [R8, #0x028] (arm_done LE)
(starlet-sram-write32 #x01C4 #xEAFFFFFE) ; B . (halt)
(starlet-sram-write32 #x01C8 #x0D800000) ; .word HW_BASE
(starlet-sram-write32 #x01CC #x10004100) ; .word ARM_STATS
(starlet-sram-write32 #x01D0 #x0D070000) ; .word SD0_BASE
(starlet-sram-write32 #x01D4 #x0D020000) ; .word AES_BASE
(starlet-sram-write32 #x01D8 #x10050000) ; .word PT_BUF
(starlet-sram-write32 #x01DC #x10050100) ; .word CT_BUF
(starlet-sram-write32 #x01E0 #x10050200) ; .word SD_RD_BUF
(starlet-sram-write32 #x01E4 #x10050300) ; .word DEC_BUF
(starlet-sram-write32 #x01E8 #x00001000) ; .word BOOT0_LOCK
(starlet-sram-write32 #x01EC #x00112233) ; .word KEY0
(starlet-sram-write32 #x01F0 #x44556677) ; .word KEY1
(starlet-sram-write32 #x01F4 #x8899AABB) ; .word KEY2
(starlet-sram-write32 #x01F8 #xCCDDEEFF) ; .word KEY3
(starlet-sram-write32 #x01FC #x01020304) ; .word IV0
(starlet-sram-write32 #x0200 #x05060708) ; .word IV1
(starlet-sram-write32 #x0204 #x090A0B0C) ; .word IV2
(starlet-sram-write32 #x0208 #x0D0E0F10) ; .word IV3
(starlet-sram-write32 #x020C #x90000000) ; .word AES_ENC_EXEC
(starlet-sram-write32 #x0210 #x98000000) ; .word AES_DEC_EXEC
(starlet-sram-write32 #x0214 #x000E0101) ; .word SD0_CLK_EN
(starlet-sram-write32 #x0218 #x00010200) ; .word BLK_1X512
(starlet-sram-write32 #x021C #x18200003) ; .word CMD24_WRITE
(starlet-sram-write32 #x0220 #x11200013) ; .word CMD17_READ
(starlet-sram-write32 #x0224 #xCAFEBABE) ; .word ARM_DONE

;; Bounded coupled dual-CPU execution until both CPUs write done markers.
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 6000)
                   (or (/= (sys.gc::gc-read32 #x10004030) #xB146D00E)
                       (/= (mem-read 32 #x10004128 :le) #xCAFEBABE)))
        do (starlet-step-dual 1 4)
           (setq steps (+ steps 1)))
  (format t "ipc: irq-cnt=~D armmsg=~8,'0X start=~8,'0X ack=~8,'0X arm-done=~8,'0X ppc-done=~8,'0X~%"
          (sys.gc::gc-read32 #x10004000)
          (sys.gc::gc-read32 #x10004004)
          (mem-read 32 #x10004100 :le)
          (mem-read 32 #x10004124 :le)
          (mem-read 32 #x10004128 :le)
          (sys.gc::gc-read32 #x10004030))
  (format t "aes-sd-rt: enc-ctrl=~8,'0X enc-src=~8,'0X enc-dst=~8,'0X dec-ctrl=~8,'0X ct-w0=~8,'0X pt-w0=~8,'0X diff=~D sd-match=~D match=~D~%"
          (mem-read 32 #x10004104 :le)
          (mem-read 32 #x10004108 :le)
          (mem-read 32 #x1000410C :le)
          (mem-read 32 #x10004120 :le)
          (sys.gc::gc-read32 #x10004028)
          (sys.gc::gc-read32 #x1000402C)
          (sys.gc::gc-read32 #x10004008)
          (sys.gc::gc-read32 #x1000400C)
          (sys.gc::gc-read32 #x10004010))
  (format t "sdhc0: wr-sts=~8,'0X wr-sa=~8,'0X rd-sts=~8,'0X rd-sa=~8,'0X~%"
          (mem-read 32 #x10004110 :le)
          (mem-read 32 #x10004114 :le)
          (mem-read 32 #x10004118 :le)
          (mem-read 32 #x1000411C :le))
  (format t "ppc-spr: l2cr=~8,'0X hid0=~8,'0X hid2=~8,'0X wpar=~8,'0X dcbz-ok=~D~%"
          (sys.gc::gc-read32 #x10004014)
          (sys.gc::gc-read32 #x10004018)
          (sys.gc::gc-read32 #x1000401C)
          (sys.gc::gc-read32 #x10004020)
          (sys.gc::gc-read32 #x10004024))
  (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*)
  (format t "lle-batch146: done~%"))
