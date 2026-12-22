;;;; starlet_lle_batch154.lisp - Wii LLE Batch 154: Coupled Live Dual-CPU
;;;; Broadway Branch Trace (MSR.BE=1 -> 0xD00) + Starlet Thumb-1 SWI (0xDF54).
;;;;   Broadway (PPC32, telemetry 10004000h BE): enables MSR.BE=1, MSR.SE=0
;;;;     (00008230h) via rfi into a sequence containing non-branch instructions
;;;;     (addi / ori / add) plus a bl call and blr return; verifies non-branch
;;;;     instructions do NOT trace while bl and blr DO fire Trace 0xD00 (be_cnt=2,
;;;;     recording exact target SRR0s & SRR1=00008230h), clears BE=0 on step 2,
;;;;     waits for HW_IPC inside 0x500, verifies Starlet Thumb-1 SWI summary in
;;;;     MEM2 @ 90050000h, sends final X1 ACK (B154AC00h), writes ppc_done=B154D00Eh,
;;;;     and halts cleanly.
;;;;   Starlet (ARM926EJ-S, telemetry 10004100h LE): Boot0 -> SRAM, locks HW_BOOT0
;;;;     (exposing live vector at FFFF0008h -> SRAM 0D400008h), releases Broadway,
;;;;     handles start X1 (B1540001h), enters Thumb-1 mode via BX, executes a live
;;;;     Thumb-1 SWI #0x54 (DF54h) -> SWI handler checks SPSR.T=1 (20h), extracts
;;;;     the 8-bit immediate from [LR_svc - 2], returns to Thumb via MOVS pc, lr,
;;;;     interworks back to ARM via BX LR, writes BE summary to MEM2 10050000h,
;;;;     notifies Broadway via HW_IPC_ARMMSG, waits for X1 ACK (B154AC00h), writes
;;;;     arm_done=CAFEBABEh, and parks cleanly.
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

;; === Broadway real-mode exception vector 0xD00: Branch Trace (MSR.BE=1) ===
(sys.gc::gc-write32 #x00000D00 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000D04 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x00000D08 #x618C4000) ; ori r12, r12, 0x4000 (telemetry 10004000h)
(sys.gc::gc-write32 #x00000D0C #x812C0008) ; lwz r9, 0x0008(r12) (old be_cnt)
(sys.gc::gc-write32 #x00000D10 #x39490001) ; addi r10, r9, 1 (new be_cnt)
(sys.gc::gc-write32 #x00000D14 #x914C0008) ; stw r10, 0x0008(r12) (be_cnt)
(sys.gc::gc-write32 #x00000D18 #x552B103A) ; slwi r11, r9, 2
(sys.gc::gc-write32 #x00000D1C #x7D6C5A14) ; add r11, r12, r11
(sys.gc::gc-write32 #x00000D20 #x7D3A02A6) ; mfsrr0 r9
(sys.gc::gc-write32 #x00000D24 #x912B000C) ; stw r9, 0x000C(r11) (be_srr0[old_cnt])
(sys.gc::gc-write32 #x00000D28 #x7D3B02A6) ; mfsrr1 r9
(sys.gc::gc-write32 #x00000D2C #x912B0014) ; stw r9, 0x0014(r11) (be_srr1[old_cnt])
(sys.gc::gc-write32 #x00000D30 #x2C0A0002) ; cmpwi r10, 2
(sys.gc::gc-write32 #x00000D34 #x40820010) ; bne trace_done (keep BE=1 on step 1)
(sys.gc::gc-write32 #x00000D38 #x39600200) ; li r11, 0x0200 (MSR.BE mask)
(sys.gc::gc-write32 #x00000D3C #x7D295878) ; andc r9, r9, r11 (clear BE=0 on step 2)
(sys.gc::gc-write32 #x00000D40 #x7D3B03A6) ; mtsrr1 r9
(sys.gc::gc-write32 #x00000D44 #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x00000D48 #x4C000064) ; rfi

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
(sys.gc::gc-write32 #x00003124 #x3E60B154) ; lis r19, 0xB154
(sys.gc::gc-write32 #x00003128 #x62730001) ; ori r19, r19, 0x0001
(sys.gc::gc-write32 #x0000312C #x92710000) ; stw r19, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003130 #x3A600011) ; li r19, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x00003134 #x92710004) ; stw r19, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003138 #x3E608000) ; lis r19, 0x8000
(sys.gc::gc-write32 #x0000313C #x62733154) ; ori r19, r19, 0x3154 (first insn of BE sequence)
(sys.gc::gc-write32 #x00003140 #x7E7A03A6) ; mtsrr0 r19
(sys.gc::gc-write32 #x00003144 #x60138230) ; ori r19, r0, 0x8230 (EE | BE | IR | DR; SE=0)
(sys.gc::gc-write32 #x00003148 #x7E7B03A6) ; mtsrr1 r19
(sys.gc::gc-write32 #x0000314C #x38600000) ; li r3, 0
(sys.gc::gc-write32 #x00003150 #x4C000064) ; rfi -> enter sequence with MSR.BE=1, MSR.SE=0
(sys.gc::gc-write32 #x00003154 #x38630012) ; addi r3, r3, 0x0012 (non-branch: must NOT trace)
(sys.gc::gc-write32 #x00003158 #x60630020) ; ori  r3, r3, 0x0020 (non-branch: must NOT trace)
(sys.gc::gc-write32 #x0000315C #x48000015) ; bl   0x80003170     (Trace #1 -> SRR0=80003170h)
(sys.gc::gc-write32 #x00003160 #x7E6000A6) ; mfmsr r19 (verify BE=0 after step 2)
(sys.gc::gc-write32 #x00003164 #x926E0028) ; stw r19, 0x0028(r14) (post_trace_msr)
(sys.gc::gc-write32 #x00003168 #x906E001C) ; stw r3, 0x001C(r14)  (ppc_seq_val=64h)
(sys.gc::gc-write32 #x0000316C #x4800000C) ; b    0x80003178      (skip subroutine; BE=0)
(sys.gc::gc-write32 #x00003170 #x7C631A14) ; add  r3, r3, r3      (non-branch: must NOT trace)
(sys.gc::gc-write32 #x00003174 #x4E800020) ; blr                  (Trace #2 -> SRR0=80003160h)
(sys.gc::gc-write32 #x00003178 #x826E0000) ; lwz r19, 0x0000(r14) (ipc_cnt)
(sys.gc::gc-write32 #x0000317C #x2C130000) ; cmpwi r19, 0
(sys.gc::gc-write32 #x00003180 #x4182FFF8) ; beq wait_ipc
(sys.gc::gc-write32 #x00003184 #x828F0000) ; lwz r20, 0x0000(r15) (swi_cnt)
(sys.gc::gc-write32 #x00003188 #x2C140001) ; cmpwi r20, 1
(sys.gc::gc-write32 #x0000318C #x40820024) ; bne send_ack
(sys.gc::gc-write32 #x00003190 #x828F0004) ; lwz r20, 0x0004(r15) (swi_imm)
(sys.gc::gc-write32 #x00003194 #x2C140054) ; cmpwi r20, 0x54
(sys.gc::gc-write32 #x00003198 #x40820018) ; bne send_ack
(sys.gc::gc-write32 #x0000319C #x828F0008) ; lwz r20, 0x0008(r15) (swi_spsr)
(sys.gc::gc-write32 #x000031A0 #x2C1400F3) ; cmpwi r20, 0xF3
(sys.gc::gc-write32 #x000031A4 #x4082000C) ; bne send_ack
(sys.gc::gc-write32 #x000031A8 #x3A600001) ; li r19, 1
(sys.gc::gc-write32 #x000031AC #x926E0024) ; stw r19, 0x0024(r14) (ppc_verify_ok=1)
(sys.gc::gc-write32 #x000031B0 #x3E60B154) ; lis r19, 0xB154
(sys.gc::gc-write32 #x000031B4 #x6273AC00) ; ori r19, r19, 0xAC00
(sys.gc::gc-write32 #x000031B8 #x92710000) ; stw r19, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x000031BC #x3A600011) ; li r19, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x000031C0 #x92710004) ; stw r19, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x000031C4 #x3E60B154) ; lis r19, 0xB154
(sys.gc::gc-write32 #x000031C8 #x6273D00E) ; ori r19, r19, 0xD00E
(sys.gc::gc-write32 #x000031CC #x926E0020) ; stw r19, 0x0020(r14) (ppc_done)
(sys.gc::gc-write32 #x000031D0 #x48000000) ; b .

;; === Starlet Boot0 reset vector (FFFF0000h) -> SRAM main (0D400040h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x0D400040) ; jump to Starlet SRAM main

;; === Starlet SRAM vector (0D400008h, mirrored at FFFF0008h once HW_BOOT0 locked) ===
(starlet-sram-write32 #x0008 #xEA00003E) ; B swi_handler (0x0108)

;; === Starlet ARM926EJ-S main program, Thumb-1 block & SWI handler in SRAM (0D400040h) ===
(starlet-sram-write32 #x0040 #xE59F0110) ; LDR R0, =0x0D800000 (HW_BASE)
(starlet-sram-write32 #x0044 #xE59F8110) ; LDR R8, =0x10004100 (ARM_STATS)
(starlet-sram-write32 #x0048 #xE59F9110) ; LDR R9, =0x10050000 (SHARED_MEM2)
(starlet-sram-write32 #x004C #xE59F1110) ; LDR R1, =0x00001000 (HW_BOOT0 lock)
(starlet-sram-write32 #x0050 #xE580118C) ; STR R1, [R0, #0x18C] (HW_BOOT0)
(starlet-sram-write32 #x0054 #xE3A01010) ; MOV R1, #0x10 (IY1)
(starlet-sram-write32 #x0058 #xE580100C) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x005C #xE3E02000) ; MVN R2, #0x0 (0xFFFFFFFF)
(starlet-sram-write32 #x0060 #xE5802194) ; STR R2, [R0, #0x194] (HW_RESETS release Broadway)
(starlet-sram-write32 #x0064 #xE590100C) ; LDR R1, [R0, #0x00C] (poll_x1_start)
(starlet-sram-write32 #x0068 #xE3110001) ; TST R1, #0x1 (X1)
(starlet-sram-write32 #x006C #x0AFFFFFC) ; BEQ poll_x1_start
(starlet-sram-write32 #x0070 #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x0074 #xE5883000) ; STR R3, [R8, #0x000] (arm_start_ppcmsg)
(starlet-sram-write32 #x0078 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x007C #xE580100C) ; STR R1, [R0, #0x00C]
(starlet-sram-write32 #x0080 #xE5802038) ; STR R2, [R0, #0x038] (clear HW_ARMIRQFLAG)
(starlet-sram-write32 #x0084 #xE28F4005) ; ADD R4, PC, #5  -> 0x0D400091 (Thumb entry)
(starlet-sram-write32 #x0088 #xE28F6010) ; ADD R6, PC, #16 -> 0x0D4000A0 (ARM return, preserved across SVC SWI)
(starlet-sram-write32 #x008C #xE12FFF14) ; BX R4 (enter Thumb-1 mode)
;; Thumb-1 block (0x0090..0x009B):
(starlet-sram-write32 #x0090 #x35022540) ; MOV R5, #0x40 (2540h) ; ADD R5, #0x02 (3502h)
(starlet-sram-write32 #x0094 #x3500DF54) ; SWI #0x54     (DF54h) ; ADD R5, #0x00 (3500h)
(starlet-sram-write32 #x0098 #x46C04730) ; BX R6         (4730h) ; NOP           (46C0h)
(starlet-sram-write32 #x009C #x00000000) ; pad
;; after_thumb (0x00A0, ARM mode):
(starlet-sram-write32 #x00A0 #xE5885014) ; STR R5, [R8, #0x014] (arm_thumb_val=42h)
(starlet-sram-write32 #x00A4 #xE5984004) ; LDR R4, [R8, #0x004] (swi_cnt)
(starlet-sram-write32 #x00A8 #xEB000025) ; BL bswap_r4
(starlet-sram-write32 #x00AC #xE5894000) ; STR R4, [R9, #0x000] (MEM2 swi_cnt BE)
(starlet-sram-write32 #x00B0 #xE5984008) ; LDR R4, [R8, #0x008] (swi_imm)
(starlet-sram-write32 #x00B4 #xEB000022) ; BL bswap_r4
(starlet-sram-write32 #x00B8 #xE5894004) ; STR R4, [R9, #0x004] (MEM2 swi_imm BE)
(starlet-sram-write32 #x00BC #xE5984010) ; LDR R4, [R8, #0x010] (swi_spsr)
(starlet-sram-write32 #x00C0 #xEB00001F) ; BL bswap_r4
(starlet-sram-write32 #x00C4 #xE5894008) ; STR R4, [R9, #0x008] (MEM2 swi_spsr BE)
(starlet-sram-write32 #x00C8 #xE1A04005) ; MOV R4, R5           (thumb_val)
(starlet-sram-write32 #x00CC #xEB00001C) ; BL bswap_r4
(starlet-sram-write32 #x00D0 #xE589400C) ; STR R4, [R9, #0x00C] (MEM2 thumb_val BE)
(starlet-sram-write32 #x00D4 #xE5809008) ; STR R9, [R0, #0x008] (HW_IPC_ARMMSG=10050000h)
(starlet-sram-write32 #x00D8 #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x00DC #xE580200C) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x00E0 #xE590100C) ; LDR R1, [R0, #0x00C] (poll_x1_ack)
(starlet-sram-write32 #x00E4 #xE3110001) ; TST R1, #0x1 (X1)
(starlet-sram-write32 #x00E8 #x0AFFFFFC) ; BEQ poll_x1_ack
(starlet-sram-write32 #x00EC #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x00F0 #xE5883018) ; STR R3, [R8, #0x018] (arm_ack_ppcmsg)
(starlet-sram-write32 #x00F4 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x00F8 #xE580100C) ; STR R1, [R0, #0x00C]
(starlet-sram-write32 #x00FC #xE59F2064) ; LDR R2, =0xCAFEBABE
(starlet-sram-write32 #x0100 #xE588201C) ; STR R2, [R8, #0x01C] (arm_done)
(starlet-sram-write32 #x0104 #xEAFFFFFE) ; B . (park)
;; swi_handler (0x0108):
(starlet-sram-write32 #x0108 #xE588E00C) ; STR LR, [R8, #0x00C] (arm_swi_lr)
(starlet-sram-write32 #x010C #xE14F4000) ; MRS R4, SPSR
(starlet-sram-write32 #x0110 #xE5884010) ; STR R4, [R8, #0x010] (arm_swi_spsr)
(starlet-sram-write32 #x0114 #xE3140020) ; TST R4, #0x20 (SPSR.T)
(starlet-sram-write32 #x0118 #x1A000002) ; BNE thumb_swi (0x0128)
(starlet-sram-write32 #x011C #xE51E4004) ; LDR R4, [LR, #-4] (ARM SWI)
(starlet-sram-write32 #x0120 #xE3C444FF) ; BIC R4, R4, #0xFF000000
(starlet-sram-write32 #x0124 #xEA000001) ; B swi_store (0x0130)
;; thumb_swi (0x0128):
(starlet-sram-write32 #x0128 #xE15E40B2) ; LDRH R4, [LR, #-2] (Thumb SWI)
(starlet-sram-write32 #x012C #xE20440FF) ; AND R4, R4, #0xFF (8-bit imm)
;; swi_store (0x0130):
(starlet-sram-write32 #x0130 #xE5884008) ; STR R4, [R8, #0x008] (arm_swi_imm)
(starlet-sram-write32 #x0134 #xE5984004) ; LDR R4, [R8, #0x004] (arm_swi_cnt)
(starlet-sram-write32 #x0138 #xE2844001) ; ADD R4, R4, #1
(starlet-sram-write32 #x013C #xE5884004) ; STR R4, [R8, #0x004] (arm_swi_cnt)
(starlet-sram-write32 #x0140 #xE1B0F00E) ; MOVS PC, LR (restores CPSR=SPSR incl. T=1)
;; bswap_r4 (0x0144):
(starlet-sram-write32 #x0144 #xE024C864) ; EOR R12, R4, R4, ROR #16
(starlet-sram-write32 #x0148 #xE3CCC8FF) ; BIC R12, R12, #0xFF ROR 16
(starlet-sram-write32 #x014C #xE1A04464) ; MOV R4, R4, ROR #8
(starlet-sram-write32 #x0150 #xE024442C) ; EOR R4, R4, R12, LSR #8
(starlet-sram-write32 #x0154 #xE12FFF1E) ; BX LR
;; literal pool (0x0158):
(starlet-sram-write32 #x0158 #x0D800000) ; .word 0x0D800000
(starlet-sram-write32 #x015C #x10004100) ; .word 0x10004100
(starlet-sram-write32 #x0160 #x10050000) ; .word 0x10050000
(starlet-sram-write32 #x0164 #x00001000) ; .word 0x00001000
(starlet-sram-write32 #x0168 #xCAFEBABE) ; .word 0xCAFEBABE

;; Bounded coupled dual-CPU execution until both CPUs write done markers.
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 12000)
                   (or (/= (sys.gc::gc-read32 #x10004020) #xB154D00E)
                       (/= (mem-read 32 #x1000411C :le) #xCAFEBABE)))
        do (starlet-step-dual 1 4)
           (setq steps (+ steps 1)))
  (format t "arm-tswi: start=~8,'0X swi-cnt=~D swi-imm=~8,'0X swi-lr=~8,'0X swi-spsr=~8,'0X tval=~8,'0X ack=~8,'0X arm-done=~8,'0X~%"
          (mem-read 32 #x10004100 :le)
          (mem-read 32 #x10004104 :le)
          (mem-read 32 #x10004108 :le)
          (mem-read 32 #x1000410C :le)
          (mem-read 32 #x10004110 :le)
          (mem-read 32 #x10004114 :le)
          (mem-read 32 #x10004118 :le)
          (mem-read 32 #x1000411C :le))
  (format t "ppc-btrace: cnt=~D srr0-1=~8,'0X srr0-2=~8,'0X srr1-1=~8,'0X srr1-2=~8,'0X seq=~8,'0X post-msr=~8,'0X~%"
          (sys.gc::gc-read32 #x10004008)
          (sys.gc::gc-read32 #x1000400C)
          (sys.gc::gc-read32 #x10004010)
          (sys.gc::gc-read32 #x10004014)
          (sys.gc::gc-read32 #x10004018)
          (sys.gc::gc-read32 #x1000401C)
          (sys.gc::gc-read32 #x10004028))
  (format t "ppc-ipc: ipc=~D msg=~8,'0X verify=~D ppc-done=~8,'0X~%"
          (sys.gc::gc-read32 #x10004000)
          (sys.gc::gc-read32 #x10004004)
          (sys.gc::gc-read32 #x10004024)
          (sys.gc::gc-read32 #x10004020))
  (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*)
  (format t "lle-batch154: done~%"))
