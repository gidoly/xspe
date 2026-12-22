;;;; starlet_lle_batch151.lisp - Wii LLE Batch 151: Coupled Live Dual-CPU
;;;; Broadway AI/DSP Audio DMA + Starlet Hollywood OHCI1 (BT) & PLLAI/VERSION/COMPAT.
;;;;   Broadway (PPC32, telemetry 10004000h BE): exercises Audio Interface (AI
;;;;     0CC006C00h: AICR streaming/48kHz/reset, AIVR, AISCNT, AIIT -> PI_INTSR
;;;;     AI bit 0x0020) + DSP Audio DMA (0CC005030h AID_MADRR/AID_LEN -> AIDINT +
;;;;     PI_INTSR DSP bit 0x0040) inside a live 0x500 handler alongside HW_IPC,
;;;;     verifies Starlet MEM2 summary @ 90050000h, sends final X1 ACK (B151AC00h),
;;;;     writes ppc_done=B151D00Eh, and halts cleanly.
;;;;   Starlet (ARM926EJ-S, telemetry 10004100h LE): Boot0 -> SRAM, locks HW_BOOT0,
;;;;     releases Broadway, handles start X1 (B1510001h), probes HW_VERSION /
;;;;     HW_COMPAT / HW_PLLAIEXT / HW_PLLAI, resets and exercises Hollywood HW_OHCI1
;;;;     (0D060000h Bluetooth USB HCI) capability & port0 W1C status readback, writes
;;;;     big-endian summary to MEM2 10050000h, notifies Broadway via HW_IPC_ARMMSG,
;;;;     waits for final X1 ACK (B151AC00h), writes arm_done=CAFEBABEh, and parks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Hold Broadway in reset until Starlet locks HW_BOOT0 and releases HW_RESETS.
(sys.gc::hw-write32-raw #x194 #xFFFFFFCF)

;; Clear non-overlapping MEM2 telemetry blocks (Broadway 10004000h-100040FFh,
;; Starlet 10004100h-100041FFh) and shared MEM2 summary buffer (10050000h-1005003Fh).
(dotimes (i 128)
  (sys.gc::gc-write32 (+ #x10004000 (ash i 2)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x10050000 (ash i 2)) 0))

;; Clear initial PI_INTSR causes and mask all PI IRQs before Broadway enables them.
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)
(sys.gc::gc-write32 #x0C003004 0)

;; Configure Broadway BATs (EA 80000000h->MEM1, 90000000h->MEM2, CC000000h->GC, CD000000h->HW).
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

;; === Broadway real-mode exception vector 0x500: AI + DSP AID + HW_IPC handler ===
(sys.gc::gc-write32 #x00000500 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000504 #x3D400C00) ; lis r10, 0x0C00 (GC MMIO)
(sys.gc::gc-write32 #x00000508 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x0000050C #x618C4000) ; ori r12, r12, 0x4000 (telemetry 10004000h)
(sys.gc::gc-write32 #x00000510 #x816A3000) ; lwz r11, 0x3000(r10) (PI_INTSR)
(sys.gc::gc-write32 #x00000514 #x812C0010) ; lwz r9, 0x0010(r12) (total_irqs)
(sys.gc::gc-write32 #x00000518 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x0000051C #x912C0010) ; stw r9, 0x0010(r12)
(sys.gc::gc-write32 #x00000520 #x71690020) ; andi. r9, r11, 0x0020 (AI)
(sys.gc::gc-write32 #x00000524 #x41820030) ; beq check_dsp
(sys.gc::gc-write32 #x00000528 #x812A6C00) ; lwz r9, 0x6C00(r10) (AICR)
(sys.gc::gc-write32 #x0000052C #x912C0014) ; stw r9, 0x0014(r12) (ai_cr_irq)
(sys.gc::gc-write32 #x00000530 #x812A6C08) ; lwz r9, 0x6C08(r10) (AISCNT)
(sys.gc::gc-write32 #x00000534 #x912C0020) ; stw r9, 0x0020(r12) (ai_scnt)
(sys.gc::gc-write32 #x00000538 #x3920000E) ; li r9, 0x000E (AIINTMSK|AIINT_W1C|AISFR, stop PSTAT)
(sys.gc::gc-write32 #x0000053C #x912A6C00) ; stw r9, 0x6C00(r10) (AICR ack)
(sys.gc::gc-write32 #x00000540 #x812A6C00) ; lwz r9, 0x6C00(r10) (AICR after ack)
(sys.gc::gc-write32 #x00000544 #x912C0024) ; stw r9, 0x0024(r12) (ai_cr_ack)
(sys.gc::gc-write32 #x00000548 #x812C0008) ; lwz r9, 0x0008(r12) (ai_cnt)
(sys.gc::gc-write32 #x0000054C #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000550 #x912C0008) ; stw r9, 0x0008(r12)
(sys.gc::gc-write32 #x00000554 #x71690040) ; andi. r9, r11, 0x0040 (DSP)
(sys.gc::gc-write32 #x00000558 #x41820030) ; beq check_ipc
(sys.gc::gc-write32 #x0000055C #xA12A500A) ; lhz r9, 0x500A(r10) (DSPCR)
(sys.gc::gc-write32 #x00000560 #x912C0028) ; stw r9, 0x0028(r12) (dsp_csr_irq)
(sys.gc::gc-write32 #x00000564 #x39200000) ; li r9, 0x0000 (disable AID)
(sys.gc::gc-write32 #x00000568 #xB12A5036) ; sth r9, 0x5036(r10) (AID_LEN)
(sys.gc::gc-write32 #x0000056C #x39200018) ; li r9, 0x0018 (AIDINTMSK | AIDINT_W1C)
(sys.gc::gc-write32 #x00000570 #xB12A500A) ; sth r9, 0x500A(r10) (DSPCR ack)
(sys.gc::gc-write32 #x00000574 #xA12A500A) ; lhz r9, 0x500A(r10) (DSPCR after ack)
(sys.gc::gc-write32 #x00000578 #x912C002C) ; stw r9, 0x002C(r12) (dsp_csr_ack)
(sys.gc::gc-write32 #x0000057C #x812C000C) ; lwz r9, 0x000C(r12) (aid_cnt)
(sys.gc::gc-write32 #x00000580 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000584 #x912C000C) ; stw r9, 0x000C(r12)
(sys.gc::gc-write32 #x00000588 #x71694000) ; andi. r9, r11, 0x4000 (ACR/IPC)
(sys.gc::gc-write32 #x0000058C #x4182002C) ; beq irq_done
(sys.gc::gc-write32 #x00000590 #x3D400D00) ; lis r10, 0x0D00 (Hollywood MMIO)
(sys.gc::gc-write32 #x00000594 #x812A0008) ; lwz r9, 0x0008(r10) (HW_IPC_ARMMSG)
(sys.gc::gc-write32 #x00000598 #x912C0004) ; stw r9, 0x0004(r12) (last_armmsg)
(sys.gc::gc-write32 #x0000059C #x39200016) ; li r9, 0x0016 (IY1 | Y1_W1C | Y2_W1C)
(sys.gc::gc-write32 #x000005A0 #x912A0004) ; stw r9, 0x0004(r10) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x000005A4 #x3D204000) ; lis r9, 0x4000
(sys.gc::gc-write32 #x000005A8 #x912A0030) ; stw r9, 0x0030(r10) (HW_PPCIRQFLAG W1C)
(sys.gc::gc-write32 #x000005AC #x812C0000) ; lwz r9, 0x0000(r12) (ipc_cnt)
(sys.gc::gc-write32 #x000005B0 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x000005B4 #x912C0000) ; stw r9, 0x0000(r12)
(sys.gc::gc-write32 #x000005B8 #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x000005BC #x4C000064) ; rfi

;; === Broadway PPC32 main program (VA 0x80003100 / PA 0x00003100) ===
(sys.gc::gc-write32 #x00003100 #x3DC09000) ; lis r14, 0x9000
(sys.gc::gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000 (telemetry VA 90004000h)
(sys.gc::gc-write32 #x00003108 #x3DE09005) ; lis r15, 0x9005 (shared MEM2 VA 90050000h)
(sys.gc::gc-write32 #x0000310C #x3E00CC00) ; lis r16, 0xCC00 (GC MMIO VA)
(sys.gc::gc-write32 #x00003110 #x3E20CD00) ; lis r17, 0xCD00 (Hollywood MMIO VA)
(sys.gc::gc-write32 #x00003114 #x3A604060) ; li r19, 0x4060 (AI|DSP|IPC)
(sys.gc::gc-write32 #x00003118 #x92703004) ; stw r19, 0x3004(r16) (PI_INTMR)
(sys.gc::gc-write32 #x0000311C #x3E604000) ; lis r19, 0x4000 (IPC)
(sys.gc::gc-write32 #x00003120 #x92710034) ; stw r19, 0x0034(r17) (HW_PPCIRQMASK)
(sys.gc::gc-write32 #x00003124 #x3E60B151) ; lis r19, 0xB151
(sys.gc::gc-write32 #x00003128 #x62730001) ; ori r19, r19, 0x0001
(sys.gc::gc-write32 #x0000312C #x92710000) ; stw r19, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003130 #x3A600011) ; li r19, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x00003134 #x92710004) ; stw r19, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003138 #x3A605678) ; li r19, 0x5678
(sys.gc::gc-write32 #x0000313C #x92706C04) ; stw r19, 0x6C04(r16) (AIVR)
(sys.gc::gc-write32 #x00003140 #x82706C04) ; lwz r19, 0x6C04(r16) (read back AIVR)
(sys.gc::gc-write32 #x00003144 #x926E0018) ; stw r19, 0x0018(r14) (ai_vr)
(sys.gc::gc-write32 #x00003148 #x3A600004) ; li r19, 0x0004
(sys.gc::gc-write32 #x0000314C #x92706C0C) ; stw r19, 0x6C0C(r16) (AIIT=4)
(sys.gc::gc-write32 #x00003150 #x82706C0C) ; lwz r19, 0x6C0C(r16) (read back AIIT)
(sys.gc::gc-write32 #x00003154 #x926E001C) ; stw r19, 0x001C(r14) (ai_it)
(sys.gc::gc-write32 #x00003158 #x3A600027) ; li r19, 0x0027 (SCRESET|AIINTMSK|AISFR|PSTAT)
(sys.gc::gc-write32 #x0000315C #x92706C00) ; stw r19, 0x6C00(r16) (AICR)
(sys.gc::gc-write32 #x00003160 #x3A600000) ; li r19, 0x0000
(sys.gc::gc-write32 #x00003164 #xB2705030) ; sth r19, 0x5030(r16) (AID_MADRR hi)
(sys.gc::gc-write32 #x00003168 #x3A604000) ; li r19, 0x4000
(sys.gc::gc-write32 #x0000316C #xB2705032) ; sth r19, 0x5032(r16) (AID_MADRR lo)
(sys.gc::gc-write32 #x00003170 #xA2705032) ; lhz r19, 0x5032(r16) (read back AID_MADRR lo)
(sys.gc::gc-write32 #x00003174 #x926E0030) ; stw r19, 0x0030(r14) (aid_madrr)
(sys.gc::gc-write32 #x00003178 #x3A600010) ; li r19, 0x0010 (AIDINTMSK)
(sys.gc::gc-write32 #x0000317C #xB270500A) ; sth r19, 0x500A(r16) (DSPCR)
(sys.gc::gc-write32 #x00003180 #x3A608001) ; li r19, 0x8001 (EN | len=1 32B block)
(sys.gc::gc-write32 #x00003184 #xB2705036) ; sth r19, 0x5036(r16) (AID_LEN)
(sys.gc::gc-write32 #x00003188 #xA2705036) ; lhz r19, 0x5036(r16) (read back AID_LEN)
(sys.gc::gc-write32 #x0000318C #x926E0034) ; stw r19, 0x0034(r14) (aid_len_arm)
(sys.gc::gc-write32 #x00003190 #x3A600001) ; li r19, 0x0001
(sys.gc::gc-write32 #x00003194 #x926E0038) ; stw r19, 0x0038(r14) (ppc_wait_flag=1)
(sys.gc::gc-write32 #x00003198 #x826E0008) ; lwz r19, 0x0008(r14) (ai_cnt)
(sys.gc::gc-write32 #x0000319C #x2C130000) ; cmpwi r19, 0
(sys.gc::gc-write32 #x000031A0 #x4182FFF8) ; beq wait_ai
(sys.gc::gc-write32 #x000031A4 #x826E000C) ; lwz r19, 0x000C(r14) (aid_cnt)
(sys.gc::gc-write32 #x000031A8 #x2C130000) ; cmpwi r19, 0
(sys.gc::gc-write32 #x000031AC #x4182FFF8) ; beq wait_aid
(sys.gc::gc-write32 #x000031B0 #x3A600000) ; li r19, 0x0000
(sys.gc::gc-write32 #x000031B4 #x926E0038) ; stw r19, 0x0038(r14) (ppc_wait_flag=0)
(sys.gc::gc-write32 #x000031B8 #x826E0000) ; lwz r19, 0x0000(r14) (ipc_cnt)
(sys.gc::gc-write32 #x000031BC #x2C130000) ; cmpwi r19, 0
(sys.gc::gc-write32 #x000031C0 #x4182FFF8) ; beq wait_ipc
(sys.gc::gc-write32 #x000031C4 #x828F0000) ; lwz r20, 0x0000(r15) (HW_VERSION)
(sys.gc::gc-write32 #x000031C8 #x3A600021) ; li r19, 0x0021
(sys.gc::gc-write32 #x000031CC #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x000031D0 #x4082007C) ; bne send_ack
(sys.gc::gc-write32 #x000031D4 #x828F0004) ; lwz r20, 0x0004(r15) (HW_COMPAT)
(sys.gc::gc-write32 #x000031D8 #x3A600003) ; li r19, 0x0003
(sys.gc::gc-write32 #x000031DC #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x000031E0 #x4082006C) ; bne send_ack
(sys.gc::gc-write32 #x000031E4 #x828F0008) ; lwz r20, 0x0008(r15) (HW_PLLAIEXT)
(sys.gc::gc-write32 #x000031E8 #x3A6011CC) ; li r19, 0x11CC
(sys.gc::gc-write32 #x000031EC #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x000031F0 #x4082005C) ; bne send_ack
(sys.gc::gc-write32 #x000031F4 #x828F000C) ; lwz r20, 0x000C(r15) (HW_PLLAI)
(sys.gc::gc-write32 #x000031F8 #x3A6011D0) ; li r19, 0x11D0
(sys.gc::gc-write32 #x000031FC #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x00003200 #x4082004C) ; bne send_ack
(sys.gc::gc-write32 #x00003204 #x828F0010) ; lwz r20, 0x0010(r15) (OHCI1 HcRevision)
(sys.gc::gc-write32 #x00003208 #x3A600010) ; li r19, 0x0010
(sys.gc::gc-write32 #x0000320C #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x00003210 #x4082003C) ; bne send_ack
(sys.gc::gc-write32 #x00003214 #x828F0014) ; lwz r20, 0x0014(r15) (OHCI1 HcRhDescriptorA)
(sys.gc::gc-write32 #x00003218 #x3A600002) ; li r19, 0x0002
(sys.gc::gc-write32 #x0000321C #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x00003220 #x4082002C) ; bne send_ack
(sys.gc::gc-write32 #x00003224 #x828F0018) ; lwz r20, 0x0018(r15) (OHCI1 HcRhPortStatus[0])
(sys.gc::gc-write32 #x00003228 #x3A600000) ; li r19, 0x0000 (hollywood.lisp clears non-W1C bits on CSC W1C write)
(sys.gc::gc-write32 #x0000322C #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x00003230 #x4082001C) ; bne send_ack
(sys.gc::gc-write32 #x00003234 #x828F001C) ; lwz r20, 0x001C(r15) (OHCI1 HcCommandStatus rst)
(sys.gc::gc-write32 #x00003238 #x3A600000) ; li r19, 0x0000
(sys.gc::gc-write32 #x0000323C #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x00003240 #x4082000C) ; bne send_ack
(sys.gc::gc-write32 #x00003244 #x3A600001) ; li r19, 0x0001
(sys.gc::gc-write32 #x00003248 #x926E003C) ; stw r19, 0x003C(r14) (ppc_verify_ok=1)
(sys.gc::gc-write32 #x0000324C #x3E60B151) ; lis r19, 0xB151
(sys.gc::gc-write32 #x00003250 #x6273AC00) ; ori r19, r19, 0xAC00
(sys.gc::gc-write32 #x00003254 #x92710000) ; stw r19, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003258 #x3A600011) ; li r19, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x0000325C #x92710004) ; stw r19, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003260 #x3E60B151) ; lis r19, 0xB151
(sys.gc::gc-write32 #x00003264 #x6273D00E) ; ori r19, r19, 0xD00E
(sys.gc::gc-write32 #x00003268 #x926E0040) ; stw r19, 0x0040(r14) (ppc_done)
(sys.gc::gc-write32 #x0000326C #x48000000) ; b 12908

;; === Starlet Boot0 reset vector (FFFF0000h) -> SRAM main (0D400040h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x0D400040) ; jump to Starlet SRAM main

;; === Starlet ARM926EJ-S main program in internal SRAM (0D400040h) ===
(starlet-sram-write32 #x0040 #xE59F0168) ; LDR R0, =0x0D800000 (HW_BASE)
(starlet-sram-write32 #x0044 #xE59F8168) ; LDR R8, =0x10004100 (ARM_STATS)
(starlet-sram-write32 #x0048 #xE59F9168) ; LDR R9, =0x10050000 (SHARED_MEM2)
(starlet-sram-write32 #x004C #xE59FA168) ; LDR R10, =0x0D060000 (HW_OHCI1_BASE)
(starlet-sram-write32 #x0050 #xE59F1168) ; LDR R1, =0x00001000
(starlet-sram-write32 #x0054 #xE580118C) ; STR R1, [R0, #0x18C] (HW_BOOT0)
(starlet-sram-write32 #x0058 #xE3A01010) ; MOV R1, #0x10 (IY1)
(starlet-sram-write32 #x005C #xE580100C) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x0060 #xE3E02000) ; MVN R2, #0x0 (0xFFFFFFFF)
(starlet-sram-write32 #x0064 #xE5802194) ; STR R2, [R0, #0x194] (HW_RESETS release Broadway)
(starlet-sram-write32 #x0068 #xE590100C) ; LDR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x006C #xE3110001) ; TST R1, #0x1 (X1)
(starlet-sram-write32 #x0070 #x0AFFFFFC) ; BEQ poll_x1_start
(starlet-sram-write32 #x0074 #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x0078 #xE5883000) ; STR R3, [R8, #0x000] (arm_start_ppcmsg)
(starlet-sram-write32 #x007C #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x0080 #xE580100C) ; STR R1, [R0, #0x00C]
(starlet-sram-write32 #x0084 #xE5802038) ; STR R2, [R0, #0x038] (clear HW_ARMIRQFLAG)
(starlet-sram-write32 #x0088 #xE5904214) ; LDR R4, [R0, #0x214] (HW_VERSION)
(starlet-sram-write32 #x008C #xE5884004) ; STR R4, [R8, #0x004] (arm_hw_ver)
(starlet-sram-write32 #x0090 #xEB000041) ; BL bswap_r4
(starlet-sram-write32 #x0094 #xE5894000) ; STR R4, [R9, #0x000] (MEM2 HW_VERSION BE)
(starlet-sram-write32 #x0098 #xE3A01003) ; MOV R1, #0x3
(starlet-sram-write32 #x009C #xE5801198) ; STR R1, [R0, #0x198] (HW_COMPAT)
(starlet-sram-write32 #x00A0 #xE5904198) ; LDR R4, [R0, #0x198]
(starlet-sram-write32 #x00A4 #xE5884008) ; STR R4, [R8, #0x008] (arm_hw_compat)
(starlet-sram-write32 #x00A8 #xEB00003B) ; BL bswap_r4
(starlet-sram-write32 #x00AC #xE5894004) ; STR R4, [R9, #0x004] (MEM2 HW_COMPAT BE)
(starlet-sram-write32 #x00B0 #xE59F110C) ; LDR R1, =0x000011CC
(starlet-sram-write32 #x00B4 #xE58011CC) ; STR R1, [R0, #0x1CC] (HW_PLLAIEXT)
(starlet-sram-write32 #x00B8 #xE59041CC) ; LDR R4, [R0, #0x1CC]
(starlet-sram-write32 #x00BC #xE588400C) ; STR R4, [R8, #0x00C] (arm_pllai_ext)
(starlet-sram-write32 #x00C0 #xEB000035) ; BL bswap_r4
(starlet-sram-write32 #x00C4 #xE5894008) ; STR R4, [R9, #0x008] (MEM2 HW_PLLAIEXT BE)
(starlet-sram-write32 #x00C8 #xE59F10F8) ; LDR R1, =0x000011D0
(starlet-sram-write32 #x00CC #xE58011D0) ; STR R1, [R0, #0x1D0] (HW_PLLAI)
(starlet-sram-write32 #x00D0 #xE59041D0) ; LDR R4, [R0, #0x1D0]
(starlet-sram-write32 #x00D4 #xE5884010) ; STR R4, [R8, #0x010] (arm_pllai)
(starlet-sram-write32 #x00D8 #xEB00002F) ; BL bswap_r4
(starlet-sram-write32 #x00DC #xE589400C) ; STR R4, [R9, #0x00C] (MEM2 HW_PLLAI BE)
(starlet-sram-write32 #x00E0 #xE3A01080) ; MOV R1, #0x80
(starlet-sram-write32 #x00E4 #xE58A1004) ; STR R1, [R10, #0x004] (HcControl=0x80)
(starlet-sram-write32 #x00E8 #xE59F10DC) ; LDR R1, =0x10060000
(starlet-sram-write32 #x00EC #xE58A1018) ; STR R1, [R10, #0x018] (HcHCCA)
(starlet-sram-write32 #x00F0 #xE59F10D8) ; LDR R1, =0x00010101
(starlet-sram-write32 #x00F4 #xE58A1054) ; STR R1, [R10, #0x054] (HcRhPortStatus[0] CSC|PES|CCS)
(starlet-sram-write32 #x00F8 #xE3A01001) ; MOV R1, #0x1
(starlet-sram-write32 #x00FC #xE58A1008) ; STR R1, [R10, #0x008] (HcCommandStatus HCR=1)
(starlet-sram-write32 #x0100 #xE59A4000) ; LDR R4, [R10, #0x000] (HcRevision)
(starlet-sram-write32 #x0104 #xE5884014) ; STR R4, [R8, #0x014] (arm_ohci1_rev)
(starlet-sram-write32 #x0108 #xEB000023) ; BL bswap_r4
(starlet-sram-write32 #x010C #xE5894010) ; STR R4, [R9, #0x010] (MEM2 HcRevision BE)
(starlet-sram-write32 #x0110 #xE59A4008) ; LDR R4, [R10, #0x008] (HcCommandStatus rst)
(starlet-sram-write32 #x0114 #xE5884018) ; STR R4, [R8, #0x018] (arm_ohci1_cmd_rst)
(starlet-sram-write32 #x0118 #xEB00001F) ; BL bswap_r4
(starlet-sram-write32 #x011C #xE589401C) ; STR R4, [R9, #0x01C] (MEM2 HcCommandStatus BE)
(starlet-sram-write32 #x0120 #xE59A4004) ; LDR R4, [R10, #0x004] (HcControl rst)
(starlet-sram-write32 #x0124 #xE588401C) ; STR R4, [R8, #0x01C] (arm_ohci1_ctrl_rst)
(starlet-sram-write32 #x0128 #xE59A4048) ; LDR R4, [R10, #0x048] (HcRhDescriptorA)
(starlet-sram-write32 #x012C #xE5884020) ; STR R4, [R8, #0x020] (arm_ohci1_rhdesc)
(starlet-sram-write32 #x0130 #xEB000019) ; BL bswap_r4
(starlet-sram-write32 #x0134 #xE5894014) ; STR R4, [R9, #0x014] (MEM2 HcRhDescriptorA BE)
(starlet-sram-write32 #x0138 #xE59F1090) ; LDR R1, =0x00010101
(starlet-sram-write32 #x013C #xE58A1054) ; STR R1, [R10, #0x054] (HcRhPortStatus[0] set)
(starlet-sram-write32 #x0140 #xE3A01801) ; MOV R1, #0x10000 (CSC W1C)
(starlet-sram-write32 #x0144 #xE58A1054) ; STR R1, [R10, #0x054] (HcRhPortStatus[0] W1C CSC)
(starlet-sram-write32 #x0148 #xE59A4054) ; LDR R4, [R10, #0x054] (HcRhPortStatus[0] read)
(starlet-sram-write32 #x014C #xE5884024) ; STR R4, [R8, #0x024] (arm_ohci1_port0)
(starlet-sram-write32 #x0150 #xEB000011) ; BL bswap_r4
(starlet-sram-write32 #x0154 #xE5894018) ; STR R4, [R9, #0x018] (MEM2 HcRhPortStatus[0] BE)
(starlet-sram-write32 #x0158 #xE3A01080) ; MOV R1, #0x80
(starlet-sram-write32 #x015C #xE58A1004) ; STR R1, [R10, #0x004] (HcControl=0x80)
(starlet-sram-write32 #x0160 #xE59F106C) ; LDR R1, =0xA7782EDF
(starlet-sram-write32 #x0164 #xE58A1034) ; STR R1, [R10, #0x034] (HcFmInterval)
(starlet-sram-write32 #x0168 #xE5809008) ; STR R9, [R0, #0x008] (HW_IPC_ARMMSG=10050000h)
(starlet-sram-write32 #x016C #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x0170 #xE580200C) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x0174 #xE590100C) ; LDR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x0178 #xE3110001) ; TST R1, #0x1 (X1)
(starlet-sram-write32 #x017C #x0AFFFFFC) ; BEQ poll_x1_ack
(starlet-sram-write32 #x0180 #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x0184 #xE5883028) ; STR R3, [R8, #0x028] (arm_ack_ppcmsg)
(starlet-sram-write32 #x0188 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x018C #xE580100C) ; STR R1, [R0, #0x00C]
(starlet-sram-write32 #x0190 #xE59F2040) ; LDR R2, =0xCAFEBABE
(starlet-sram-write32 #x0194 #xE588202C) ; STR R2, [R8, #0x02C] (arm_done)
(starlet-sram-write32 #x0198 #xEAFFFFFE) ; B . (park)
(starlet-sram-write32 #x019C #xE024C864) ; EOR R12, R4, R4, ROR #16
(starlet-sram-write32 #x01A0 #xE3CCC8FF) ; BIC R12, R12, #0xFF ROR 16
(starlet-sram-write32 #x01A4 #xE1A04464) ; MOV R4, R4, ROR #8
(starlet-sram-write32 #x01A8 #xE024442C) ; EOR R4, R4, R12, LSR #8
(starlet-sram-write32 #x01AC #xE12FFF1E) ; BX LR
(starlet-sram-write32 #x01B0 #x0D800000) ; .word 0x0D800000 (hw_base)
(starlet-sram-write32 #x01B4 #x10004100) ; .word 0x10004100 (arm_stats)
(starlet-sram-write32 #x01B8 #x10050000) ; .word 0x10050000 (shared)
(starlet-sram-write32 #x01BC #x0D060000) ; .word 0x0D060000 (ohci1)
(starlet-sram-write32 #x01C0 #x00001000) ; .word 0x00001000 (boot0_lock)
(starlet-sram-write32 #x01C4 #x000011CC) ; .word 0x000011CC (pllai_ext)
(starlet-sram-write32 #x01C8 #x000011D0) ; .word 0x000011D0 (pllai)
(starlet-sram-write32 #x01CC #x10060000) ; .word 0x10060000 (hcca_val)
(starlet-sram-write32 #x01D0 #x00010101) ; .word 0x00010101 (port_csc)
(starlet-sram-write32 #x01D4 #xA7782EDF) ; .word 0xA7782EDF (fm_int)
(starlet-sram-write32 #x01D8 #xCAFEBABE) ; .word 0xCAFEBABE (arm_done)

;; Bounded coupled dual-CPU execution until both CPUs write done markers.
;; When Broadway is waiting for scheduled AI/AID events (ppc_wait_flag=1),
;; fast-forward *now* to *next-event* deterministically so real 48 kHz AI
;; (60750 cycles) and DSP AID (121500 cycles) fire inside the 0x500 handler.
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 12000)
                   (or (/= (sys.gc::gc-read32 #x10004040) #xB151D00E)
                       (/= (mem-read 32 #x1000412C :le) #xCAFEBABE)))
        do (when (and (= (sys.gc::gc-read32 #x10004038) 1)
                      (logbitp 15 (sys.gc::ppu-msr sys.gc::*cpu*))
                      (> sys.gc::*next-event* sys.gc::*now*)
                      (< sys.gc::*next-event* (+ sys.gc::*now* 200000)))
             (setq sys.gc::*now* sys.gc::*next-event*))
           (starlet-step-dual 1 4)
           (setq steps (+ steps 1)))
  (format t "arm-boot: start=~8,'0X ver=~8,'0X compat=~8,'0X pllai-ext=~8,'0X pllai=~8,'0X ack=~8,'0X arm-done=~8,'0X~%"
          (mem-read 32 #x10004100 :le)
          (mem-read 32 #x10004104 :le)
          (mem-read 32 #x10004108 :le)
          (mem-read 32 #x1000410C :le)
          (mem-read 32 #x10004110 :le)
          (mem-read 32 #x10004128 :le)
          (mem-read 32 #x1000412C :le))
  (format t "arm-ohci1: rev=~8,'0X cmd-rst=~8,'0X ctrl-rst=~8,'0X rhdesc=~8,'0X port0=~8,'0X~%"
          (mem-read 32 #x10004114 :le)
          (mem-read 32 #x10004118 :le)
          (mem-read 32 #x1000411C :le)
          (mem-read 32 #x10004120 :le)
          (mem-read 32 #x10004124 :le))
  (format t "ppc-ai: irq=~D cr=~8,'0X vr=~8,'0X it=~D scnt=~D ack=~8,'0X~%"
          (sys.gc::gc-read32 #x10004008)
          (sys.gc::gc-read32 #x10004014)
          (sys.gc::gc-read32 #x10004018)
          (sys.gc::gc-read32 #x1000401C)
          (sys.gc::gc-read32 #x10004020)
          (sys.gc::gc-read32 #x10004024))
  (format t "ppc-dsp: irq=~D csr=~8,'0X ack=~8,'0X madrr=~8,'0X len=~8,'0X~%"
          (sys.gc::gc-read32 #x1000400C)
          (sys.gc::gc-read32 #x10004028)
          (sys.gc::gc-read32 #x1000402C)
          (sys.gc::gc-read32 #x10004030)
          (sys.gc::gc-read32 #x10004034))
  (format t "ppc-ipc: total=~D ipc=~D msg=~8,'0X verify=~D ppc-done=~8,'0X~%"
          (sys.gc::gc-read32 #x10004010)
          (sys.gc::gc-read32 #x10004000)
          (sys.gc::gc-read32 #x10004004)
          (sys.gc::gc-read32 #x1000403C)
          (sys.gc::gc-read32 #x10004040))
  (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*)
  (format t "lle-batch151: done~%"))
