;;;; starlet_lle_batch152.lisp - Wii LLE Batch 152: Coupled Live Dual-CPU
;;;; Starlet Live FIQ Vector (banked R8_fiq..R12_fiq) + Broadway Program 0x700 & sc 0xC00.
;;;;   Broadway (PPC32, telemetry 10004000h BE): exercises Program 0x700 Trap
;;;;     (twi -> SRR1 #x00020000), Program 0x700 Illegal (00000000h -> SRR1
;;;;     #x00080000), and System Call 0xC00 (sc), handles HW_IPC inside 0x500,
;;;;     verifies Starlet FIQ & SVC-register-preservation summary in MEM2
;;;;     @ 90050000h, sends final X1 ACK (B152AC00h), writes ppc_done=B152D00Eh,
;;;;     and halts cleanly.
;;;;   Starlet (ARM926EJ-S, telemetry 10004100h LE): Boot0 -> SRAM, locks HW_BOOT0
;;;;     (exposing live FIQ vector at FFFF001Ch -> SRAM 0D40001Ch via HW_SRNPROT.5),
;;;;     releases Broadway, handles start X1 (B1520001h), seeds SVC R10..R12, unmasks
;;;;     HW_ARMFIQMASK (0D800040h) for HW_TIMER|HW_ARM_GPIO and CPSR.F=0, takes a
;;;;     live HW_TIMER FIQ using banked R8_fiq..R12_fiq, returns via SUBS PC, LR, #4,
;;;;     proves SVC R8..R12 are uncorrupted, writes BE summary to MEM2 10050000h,
;;;;     notifies Broadway via HW_IPC_ARMMSG, waits for X1 ACK (B152AC00h), writes
;;;;     arm_done=CAFEBABEh, and parks.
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

;; === Broadway real-mode exception vector 0x500: HW_IPC handler ===
(sys.gc::gc-write32 #x00000500 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000504 #x3D400D00) ; lis r10, 0x0D00 (Hollywood MMIO)
(sys.gc::gc-write32 #x00000508 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x0000050C #x618C4000) ; ori r12, r12, 0x4000 (telemetry 10004000h)
(sys.gc::gc-write32 #x00000510 #x812A0008) ; lwz r9, 0x0008(r10) (HW_IPC_ARMMSG)
(sys.gc::gc-write32 #x00000514 #x912C0004) ; stw r9, 0x0004(r12) (last_armmsg)
(sys.gc::gc-write32 #x00000518 #x39200016) ; li r9, 0x0016 (IY1 | Y1_W1C | Y2_W1C)
(sys.gc::gc-write32 #x0000051C #x912A0004) ; stw r9, 0x0004(r10) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00000520 #x3D204000) ; lis r9, 0x4000
(sys.gc::gc-write32 #x00000524 #x912A0030) ; stw r9, 0x0030(r10) (HW_PPCIRQFLAG W1C)
(sys.gc::gc-write32 #x00000528 #x812C0000) ; lwz r9, 0x0000(r12) (ipc_cnt)
(sys.gc::gc-write32 #x0000052C #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000530 #x912C0000) ; stw r9, 0x0000(r12)
(sys.gc::gc-write32 #x00000534 #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x00000538 #x4C000064) ; rfi

;; === Broadway real-mode exception vector 0x700: Program (twi trap + illegal) ===
(sys.gc::gc-write32 #x00000700 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000704 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x00000708 #x618C4000) ; ori r12, r12, 0x4000 (telemetry 10004000h)
(sys.gc::gc-write32 #x0000070C #x812C0020) ; lwz r9, 0x0020(r12) (total_prog_cnt)
(sys.gc::gc-write32 #x00000710 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000714 #x912C0020) ; stw r9, 0x0020(r12)
(sys.gc::gc-write32 #x00000718 #x7D3B02A6) ; mfsrr1 r9
(sys.gc::gc-write32 #x0000071C #x752A0002) ; andis. r10, r9, 0x0002 (trap bit)
(sys.gc::gc-write32 #x00000720 #x41820018) ; beq check_ill
(sys.gc::gc-write32 #x00000724 #x912C000C) ; stw r9, 0x000C(r12) (trap_srr1)
(sys.gc::gc-write32 #x00000728 #x812C0008) ; lwz r9, 0x0008(r12) (trap_cnt)
(sys.gc::gc-write32 #x0000072C #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000730 #x912C0008) ; stw r9, 0x0008(r12)
(sys.gc::gc-write32 #x00000734 #x4800001C) ; b prog_done
(sys.gc::gc-write32 #x00000738 #x752A0008) ; andis. r10, r9, 0x0008 (illegal bit)
(sys.gc::gc-write32 #x0000073C #x41820014) ; beq prog_done
(sys.gc::gc-write32 #x00000740 #x912C0014) ; stw r9, 0x0014(r12) (ill_srr1)
(sys.gc::gc-write32 #x00000744 #x812C0010) ; lwz r9, 0x0010(r12) (ill_cnt)
(sys.gc::gc-write32 #x00000748 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x0000074C #x912C0010) ; stw r9, 0x0010(r12)
(sys.gc::gc-write32 #x00000750 #x7D3A02A6) ; mfsrr0 r9
(sys.gc::gc-write32 #x00000754 #x39290004) ; addi r9, r9, 4 (advance past faulting insn)
(sys.gc::gc-write32 #x00000758 #x7D3A03A6) ; mtsrr0 r9
(sys.gc::gc-write32 #x0000075C #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x00000760 #x4C000064) ; rfi

;; === Broadway real-mode exception vector 0xC00: System Call (sc) ===
(sys.gc::gc-write32 #x00000C00 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000C04 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x00000C08 #x618C4000) ; ori r12, r12, 0x4000 (telemetry 10004000h)
(sys.gc::gc-write32 #x00000C0C #x7D3B02A6) ; mfsrr1 r9
(sys.gc::gc-write32 #x00000C10 #x912C001C) ; stw r9, 0x001C(r12) (sc_srr1)
(sys.gc::gc-write32 #x00000C14 #x812C0018) ; lwz r9, 0x0018(r12) (sc_cnt)
(sys.gc::gc-write32 #x00000C18 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000C1C #x912C0018) ; stw r9, 0x0018(r12)
(sys.gc::gc-write32 #x00000C20 #x3D200C00) ; lis r9, 0x0C00
(sys.gc::gc-write32 #x00000C24 #x6129CAFE) ; ori r9, r9, 0xCAFE
(sys.gc::gc-write32 #x00000C28 #x912C002C) ; stw r9, 0x002C(r12) (sc_tag)
(sys.gc::gc-write32 #x00000C2C #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x00000C30 #x4C000064) ; rfi

;; === Broadway PPC32 main program (VA 0x80003100 / PA 0x00003100) ===
(sys.gc::gc-write32 #x00003100 #x3DC09000) ; lis r14, 0x9000
(sys.gc::gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000 (telemetry VA 90004000h)
(sys.gc::gc-write32 #x00003108 #x3DE09005) ; lis r15, 0x9005 (shared MEM2 VA 90050000h)
(sys.gc::gc-write32 #x0000310C #x3E00CC00) ; lis r16, 0xCC00 (GC MMIO VA)
(sys.gc::gc-write32 #x00003110 #x3E20CD00) ; lis r17, 0xCD00 (Hollywood MMIO VA)
(sys.gc::gc-write32 #x00003114 #x3A604000) ; li r19, 0x4000 (ACR/IPC)
(sys.gc::gc-write32 #x00003118 #x92703004) ; stw r19, 0x3004(r16) (PI_INTMR)
(sys.gc::gc-write32 #x0000311C #x3E604000) ; lis r19, 0x4000 (IPC)
(sys.gc::gc-write32 #x00003120 #x92710034) ; stw r19, 0x0034(r17) (HW_PPCIRQMASK)
(sys.gc::gc-write32 #x00003124 #x3E60B152) ; lis r19, 0xB152
(sys.gc::gc-write32 #x00003128 #x62730001) ; ori r19, r19, 0x0001
(sys.gc::gc-write32 #x0000312C #x92710000) ; stw r19, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003130 #x3A600011) ; li r19, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x00003134 #x92710004) ; stw r19, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003138 #x0FE00000) ; twi 31, r0, 0 -> Program 0x700 (SRR1 #x00020000)
(sys.gc::gc-write32 #x0000313C #x00000000) ; .word 0x00000000 (illegal) -> Program 0x700 (SRR1 #x00080000)
(sys.gc::gc-write32 #x00003140 #x44000002) ; sc -> System Call 0xC00
(sys.gc::gc-write32 #x00003144 #x826E0000) ; lwz r19, 0x0000(r14) (ipc_cnt)
(sys.gc::gc-write32 #x00003148 #x2C130000) ; cmpwi r19, 0
(sys.gc::gc-write32 #x0000314C #x4182FFF8) ; beq wait_ipc
(sys.gc::gc-write32 #x00003150 #x828F0000) ; lwz r20, 0x0000(r15) (fiq_cnt)
(sys.gc::gc-write32 #x00003154 #x3A600001) ; li r19, 1
(sys.gc::gc-write32 #x00003158 #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x0000315C #x4082005C) ; bne send_ack
(sys.gc::gc-write32 #x00003160 #x828F0004) ; lwz r20, 0x0004(r15) (fiq_r11_tag)
(sys.gc::gc-write32 #x00003164 #x3E60F19B) ; lis r19, 0xF19B
(sys.gc::gc-write32 #x00003168 #x62730001) ; ori r19, r19, 0x0001
(sys.gc::gc-write32 #x0000316C #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x00003170 #x40820048) ; bne send_ack
(sys.gc::gc-write32 #x00003174 #x828F0008) ; lwz r20, 0x0008(r15) (svc_r10_chk)
(sys.gc::gc-write32 #x00003178 #x3E605EC1) ; lis r19, 0x5EC1
(sys.gc::gc-write32 #x0000317C #x62730A10) ; ori r19, r19, 0x0A10
(sys.gc::gc-write32 #x00003180 #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x00003184 #x40820034) ; bne send_ack
(sys.gc::gc-write32 #x00003188 #x828F000C) ; lwz r20, 0x000C(r15) (svc_r11_chk)
(sys.gc::gc-write32 #x0000318C #x3E605EC1) ; lis r19, 0x5EC1
(sys.gc::gc-write32 #x00003190 #x62731B11) ; ori r19, r19, 0x1B11
(sys.gc::gc-write32 #x00003194 #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x00003198 #x40820020) ; bne send_ack
(sys.gc::gc-write32 #x0000319C #x828F0010) ; lwz r20, 0x0010(r15) (svc_r12_chk)
(sys.gc::gc-write32 #x000031A0 #x3E605EC1) ; lis r19, 0x5EC1
(sys.gc::gc-write32 #x000031A4 #x62732C12) ; ori r19, r19, 0x2C12
(sys.gc::gc-write32 #x000031A8 #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x000031AC #x4082000C) ; bne send_ack
(sys.gc::gc-write32 #x000031B0 #x3A600001) ; li r19, 1
(sys.gc::gc-write32 #x000031B4 #x926E0024) ; stw r19, 0x0024(r14) (ppc_verify_ok=1)
(sys.gc::gc-write32 #x000031B8 #x3E60B152) ; lis r19, 0xB152
(sys.gc::gc-write32 #x000031BC #x6273AC00) ; ori r19, r19, 0xAC00
(sys.gc::gc-write32 #x000031C0 #x92710000) ; stw r19, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x000031C4 #x3A600011) ; li r19, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x000031C8 #x92710004) ; stw r19, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x000031CC #x3E60B152) ; lis r19, 0xB152
(sys.gc::gc-write32 #x000031D0 #x6273D00E) ; ori r19, r19, 0xD00E
(sys.gc::gc-write32 #x000031D4 #x926E0028) ; stw r19, 0x0028(r14) (ppc_done)
(sys.gc::gc-write32 #x000031D8 #x48000000) ; b .

;; === Starlet Boot0 reset vector (FFFF0000h) -> SRAM main (0D400040h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x0D400040) ; jump to Starlet SRAM main

;; === Starlet SRAM FIQ vector (0D40001Ch, mirrored at FFFF001Ch once HW_BOOT0 locked) ===
(starlet-sram-write32 #x001C #xEA00004B) ; B fiq_handler (0x0150)

;; === Starlet ARM926EJ-S main program & FIQ handler in SRAM (0D400040h) ===
(starlet-sram-write32 #x0040 #xE59F0150) ; LDR R0, =0x0D800000 (HW_BASE)
(starlet-sram-write32 #x0044 #xE59F8150) ; LDR R8, =0x10004100 (ARM_STATS)
(starlet-sram-write32 #x0048 #xE59F9150) ; LDR R9, =0x10050000 (SHARED_MEM2)
(starlet-sram-write32 #x004C #xE59F1150) ; LDR R1, =0x00001000 (HW_BOOT0 lock)
(starlet-sram-write32 #x0050 #xE580118C) ; STR R1, [R0, #0x18C] (HW_BOOT0)
(starlet-sram-write32 #x0054 #xE3A01010) ; MOV R1, #0x10 (IY1)
(starlet-sram-write32 #x0058 #xE580100C) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x005C #xE3E02000) ; MVN R2, #0x0 (0xFFFFFFFF)
(starlet-sram-write32 #x0060 #xE5802194) ; STR R2, [R0, #0x194] (HW_RESETS release Broadway)
(starlet-sram-write32 #x0064 #xE590100C) ; LDR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x0068 #xE3110001) ; TST R1, #0x1 (X1)
(starlet-sram-write32 #x006C #x0AFFFFFC) ; BEQ poll_x1_start
(starlet-sram-write32 #x0070 #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x0074 #xE5883000) ; STR R3, [R8, #0x000] (arm_start_ppcmsg)
(starlet-sram-write32 #x0078 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x007C #xE580100C) ; STR R1, [R0, #0x00C]
(starlet-sram-write32 #x0080 #xE5802038) ; STR R2, [R0, #0x038] (clear HW_ARMIRQFLAG)
(starlet-sram-write32 #x0084 #xE59FA11C) ; LDR R10, =0x5EC10A10 (SVC sentinel R10)
(starlet-sram-write32 #x0088 #xE59FB11C) ; LDR R11, =0x5EC11B11 (SVC sentinel R11)
(starlet-sram-write32 #x008C #xE59FC11C) ; LDR R12, =0x5EC12C12 (SVC sentinel R12)
(starlet-sram-write32 #x0090 #xE59F111C) ; LDR R1, =0x00000801 (HW_TIMER | HW_ARM_GPIO)
(starlet-sram-write32 #x0094 #xE5801040) ; STR R1, [R0, #0x040] (HW_ARMFIQMASK)
(starlet-sram-write32 #x0098 #xE3A01001) ; MOV R1, #1
(starlet-sram-write32 #x009C #xE5881028) ; STR R1, [R8, #0x028] (arm_fiq_wait=1)
(starlet-sram-write32 #x00A0 #xE5901010) ; LDR R1, [R0, #0x010] (HW_TIMER)
(starlet-sram-write32 #x00A4 #xE2911001) ; ADDS R1, R1, #1
(starlet-sram-write32 #x00A8 #x02811001) ; ADDEQ R1, R1, #1 (avoid 0 which disarms)
(starlet-sram-write32 #x00AC #xE5801014) ; STR R1, [R0, #0x014] (HW_ALARM)
(starlet-sram-write32 #x00B0 #xE10F1000) ; MRS R1, CPSR
(starlet-sram-write32 #x00B4 #xE3C11040) ; BIC R1, R1, #0x40 (CPSR.F=0)
(starlet-sram-write32 #x00B8 #xE121F001) ; MSR CPSR_c, R1
(starlet-sram-write32 #x00BC #xE5981004) ; LDR R1, [R8, #0x004] (arm_fiq_cnt)
(starlet-sram-write32 #x00C0 #xE3510000) ; CMP R1, #0
(starlet-sram-write32 #x00C4 #x0AFFFFFC) ; BEQ wait_fiq
(starlet-sram-write32 #x00C8 #xE588800C) ; STR R8,  [R8, #0x00C] (arm_svc_r8_chk)
(starlet-sram-write32 #x00CC #xE5889010) ; STR R9,  [R8, #0x010] (arm_svc_r9_chk)
(starlet-sram-write32 #x00D0 #xE588A014) ; STR R10, [R8, #0x014] (arm_svc_r10_chk)
(starlet-sram-write32 #x00D4 #xE588B018) ; STR R11, [R8, #0x018] (arm_svc_r11_chk)
(starlet-sram-write32 #x00D8 #xE588C01C) ; STR R12, [R8, #0x01C] (arm_svc_r12_chk)
(starlet-sram-write32 #x00DC #xE1A0600C) ; MOV R6, R12 (preserve svc R12)
(starlet-sram-write32 #x00E0 #xE5984004) ; LDR R4, [R8, #0x004] (fiq_cnt)
(starlet-sram-write32 #x00E4 #xEB000026) ; BL bswap_r4
(starlet-sram-write32 #x00E8 #xE5894000) ; STR R4, [R9, #0x000] (MEM2 fiq_cnt BE)
(starlet-sram-write32 #x00EC #xE5984008) ; LDR R4, [R8, #0x008] (fiq_r11_tag)
(starlet-sram-write32 #x00F0 #xEB000023) ; BL bswap_r4
(starlet-sram-write32 #x00F4 #xE5894004) ; STR R4, [R9, #0x004] (MEM2 fiq_r11_tag BE)
(starlet-sram-write32 #x00F8 #xE1A0400A) ; MOV R4, R10 (svc_r10_chk)
(starlet-sram-write32 #x00FC #xEB000020) ; BL bswap_r4
(starlet-sram-write32 #x0100 #xE5894008) ; STR R4, [R9, #0x008] (MEM2 svc_r10_chk BE)
(starlet-sram-write32 #x0104 #xE1A0400B) ; MOV R4, R11 (svc_r11_chk)
(starlet-sram-write32 #x0108 #xEB00001D) ; BL bswap_r4
(starlet-sram-write32 #x010C #xE589400C) ; STR R4, [R9, #0x00C] (MEM2 svc_r11_chk BE)
(starlet-sram-write32 #x0110 #xE1A04006) ; MOV R4, R6 (svc_r12_chk)
(starlet-sram-write32 #x0114 #xEB00001A) ; BL bswap_r4
(starlet-sram-write32 #x0118 #xE5894010) ; STR R4, [R9, #0x010] (MEM2 svc_r12_chk BE)
(starlet-sram-write32 #x011C #xE5809008) ; STR R9, [R0, #0x008] (HW_IPC_ARMMSG=10050000h)
(starlet-sram-write32 #x0120 #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x0124 #xE580200C) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x0128 #xE590100C) ; LDR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x012C #xE3110001) ; TST R1, #0x1 (X1)
(starlet-sram-write32 #x0130 #x0AFFFFFC) ; BEQ poll_x1_ack
(starlet-sram-write32 #x0134 #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x0138 #xE5883020) ; STR R3, [R8, #0x020] (arm_ack_ppcmsg)
(starlet-sram-write32 #x013C #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x0140 #xE580100C) ; STR R1, [R0, #0x00C]
(starlet-sram-write32 #x0144 #xE59F206C) ; LDR R2, =0xCAFEBABE
(starlet-sram-write32 #x0148 #xE5882024) ; STR R2, [R8, #0x024] (arm_done)
(starlet-sram-write32 #x014C #xEAFFFFFE) ; B . (park)
(starlet-sram-write32 #x0150 #xE59F8040) ; LDR R8_fiq, =0x0D800000 (HW_BASE)
(starlet-sram-write32 #x0154 #xE59F9040) ; LDR R9_fiq, =0x10004100 (ARM_STATS)
(starlet-sram-write32 #x0158 #xE598A038) ; LDR R10_fiq, [R8_fiq, #0x038] (HW_ARMIRQFLAG)
(starlet-sram-write32 #x015C #xE589A02C) ; STR R10_fiq, [R9_fiq, #0x02C] (arm_fiq_flag_seen)
(starlet-sram-write32 #x0160 #xE588A038) ; STR R10_fiq, [R8_fiq, #0x038] (W1C clear HW_ARMIRQFLAG)
(starlet-sram-write32 #x0164 #xE59FB050) ; LDR R11_fiq, =0xF19B0001 (FIQ banked sentinel)
(starlet-sram-write32 #x0168 #xE589B008) ; STR R11_fiq, [R9_fiq, #0x008] (arm_fiq_r11_tag)
(starlet-sram-write32 #x016C #xE599C004) ; LDR R12_fiq, [R9_fiq, #0x004] (arm_fiq_cnt)
(starlet-sram-write32 #x0170 #xE28CC001) ; ADD R12_fiq, R12_fiq, #1
(starlet-sram-write32 #x0174 #xE589C004) ; STR R12_fiq, [R9_fiq, #0x004] (arm_fiq_cnt)
(starlet-sram-write32 #x0178 #xE3A0A000) ; MOV R10_fiq, #0
(starlet-sram-write32 #x017C #xE589A028) ; STR R10_fiq, [R9_fiq, #0x028] (arm_fiq_wait=0)
(starlet-sram-write32 #x0180 #xE25EF004) ; SUBS PC, LR, #4 (FIQ return -> SVC)
(starlet-sram-write32 #x0184 #xE024C864) ; EOR R12, R4, R4, ROR #16
(starlet-sram-write32 #x0188 #xE3CCC8FF) ; BIC R12, R12, #0xFF ROR 16
(starlet-sram-write32 #x018C #xE1A04464) ; MOV R4, R4, ROR #8
(starlet-sram-write32 #x0190 #xE024442C) ; EOR R4, R4, R12, LSR #8
(starlet-sram-write32 #x0194 #xE12FFF1E) ; BX LR
(starlet-sram-write32 #x0198 #x0D800000) ; .word 0x0D800000
(starlet-sram-write32 #x019C #x10004100) ; .word 0x10004100
(starlet-sram-write32 #x01A0 #x10050000) ; .word 0x10050000
(starlet-sram-write32 #x01A4 #x00001000) ; .word 0x00001000
(starlet-sram-write32 #x01A8 #x5EC10A10) ; .word 0x5EC10A10
(starlet-sram-write32 #x01AC #x5EC11B11) ; .word 0x5EC11B11
(starlet-sram-write32 #x01B0 #x5EC12C12) ; .word 0x5EC12C12
(starlet-sram-write32 #x01B4 #x00000801) ; .word 0x00000801
(starlet-sram-write32 #x01B8 #xCAFEBABE) ; .word 0xCAFEBABE
(starlet-sram-write32 #x01BC #xF19B0001) ; .word 0xF19B0001

;; Bounded coupled dual-CPU execution until both CPUs write done markers.
;; When Starlet is waiting for HW_TIMER FIQ (arm_fiq_wait=1), gently advance
;; *now* so HW_TIMER ticks past HW_ALARM deterministically.
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 12000)
                   (or (/= (sys.gc::gc-read32 #x10004028) #xB152D00E)
                       (/= (mem-read 32 #x10004124 :le) #xCAFEBABE)))
        do (when (and (= (mem-read 32 #x10004128 :le) 1)
                      (= (mem-read 32 #x10004104 :le) 0))
             (setq sys.gc::*now* (+ sys.gc::*now* 64)))
           (starlet-step-dual 1 4)
           (setq steps (+ steps 1)))
  (format t "arm-fiq: start=~8,'0X fiq-cnt=~D flag=~8,'0X r11-tag=~8,'0X ack=~8,'0X arm-done=~8,'0X~%"
          (mem-read 32 #x10004100 :le)
          (mem-read 32 #x10004104 :le)
          (mem-read 32 #x1000412C :le)
          (mem-read 32 #x10004108 :le)
          (mem-read 32 #x10004120 :le)
          (mem-read 32 #x10004124 :le))
  (format t "arm-svc-chk: r8=~8,'0X r9=~8,'0X r10=~8,'0X r11=~8,'0X r12=~8,'0X~%"
          (mem-read 32 #x1000410C :le)
          (mem-read 32 #x10004110 :le)
          (mem-read 32 #x10004114 :le)
          (mem-read 32 #x10004118 :le)
          (mem-read 32 #x1000411C :le))
  (format t "ppc-exc: total=~D trap=~D trap-srr1=~8,'0X ill=~D ill-srr1=~8,'0X sc=~D sc-srr1=~8,'0X sc-tag=~8,'0X~%"
          (sys.gc::gc-read32 #x10004020)
          (sys.gc::gc-read32 #x10004008)
          (sys.gc::gc-read32 #x1000400C)
          (sys.gc::gc-read32 #x10004010)
          (sys.gc::gc-read32 #x10004014)
          (sys.gc::gc-read32 #x10004018)
          (sys.gc::gc-read32 #x1000401C)
          (sys.gc::gc-read32 #x1000402C))
  (format t "ppc-ipc: ipc=~D msg=~8,'0X verify=~D ppc-done=~8,'0X~%"
          (sys.gc::gc-read32 #x10004000)
          (sys.gc::gc-read32 #x10004004)
          (sys.gc::gc-read32 #x10004024)
          (sys.gc::gc-read32 #x10004028))
  (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*)
  (format t "lle-batch152: done~%"))
