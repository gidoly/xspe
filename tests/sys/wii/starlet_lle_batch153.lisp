;;;; starlet_lle_batch153.lisp - Wii LLE Batch 153: Coupled Live Dual-CPU
;;;; Broadway Single-Step Trace (MSR.SE=1 -> 0xD00) + Starlet UNDEF (0x04) & SWI (0x08).
;;;;   Broadway (PPC32, telemetry 10004000h BE): enables MSR.SE=1 via rfi into a
;;;;     3-instruction traced sequence (addi / ori / add), takes 3 consecutive
;;;;     Trace 0xD00 exceptions (recording each SRR0 & SRR1, keeping SE=1 for
;;;;     steps 1 & 2, clearing SE=0 in SRR1 on step 3), verifies post-trace
;;;;     MSR.SE=0 and sequence result, waits for HW_IPC inside 0x500, verifies
;;;;     Starlet UNDEF/SWI summary in MEM2 @ 90050000h, sends final X1 ACK
;;;;     (B153AC00h), writes ppc_done=B153D00Eh, and halts cleanly.
;;;;   Starlet (ARM926EJ-S, telemetry 10004100h LE): Boot0 -> SRAM, locks HW_BOOT0
;;;;     (exposing live vectors at FFFF0004h/FFFF0008h -> SRAM 0D400004h/0D400008h),
;;;;     releases Broadway, handles start X1 (B1530001h), takes a live UNDEF
;;;;     (E7F000F0h, recording LR_und & SPSR_und and returning via MOVS pc, lr)
;;;;     and a live SWI #0x53 (EF000053h, extracting imm24 & recording LR_svc &
;;;;     SPSR_svc), writes BE summary to MEM2 10050000h, notifies Broadway via
;;;;     HW_IPC_ARMMSG, waits for X1 ACK (B153AC00h), writes arm_done=CAFEBABEh,
;;;;     and parks cleanly.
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

;; === Broadway real-mode exception vector 0xD00: Single-Step Trace (MSR.SE=1) ===
(sys.gc::gc-write32 #x00000D00 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000D04 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x00000D08 #x618C4000) ; ori r12, r12, 0x4000 (telemetry 10004000h)
(sys.gc::gc-write32 #x00000D0C #x812C0008) ; lwz r9, 0x0008(r12) (old trace_cnt)
(sys.gc::gc-write32 #x00000D10 #x39490001) ; addi r10, r9, 1 (new trace_cnt)
(sys.gc::gc-write32 #x00000D14 #x914C0008) ; stw r10, 0x0008(r12) (trace_cnt)
(sys.gc::gc-write32 #x00000D18 #x552B103A) ; slwi r11, r9, 2
(sys.gc::gc-write32 #x00000D1C #x7D6C5A14) ; add r11, r12, r11
(sys.gc::gc-write32 #x00000D20 #x7D3A02A6) ; mfsrr0 r9
(sys.gc::gc-write32 #x00000D24 #x912B000C) ; stw r9, 0x000C(r11) (trace_srr0[old_cnt])
(sys.gc::gc-write32 #x00000D28 #x7D3B02A6) ; mfsrr1 r9
(sys.gc::gc-write32 #x00000D2C #x912B0018) ; stw r9, 0x0018(r11) (trace_srr1[old_cnt])
(sys.gc::gc-write32 #x00000D30 #x2C0A0003) ; cmpwi r10, 3
(sys.gc::gc-write32 #x00000D34 #x40820010) ; bne trace_done (keep SE=1 for steps 1 & 2)
(sys.gc::gc-write32 #x00000D38 #x39600400) ; li r11, 0x0400 (MSR.SE mask)
(sys.gc::gc-write32 #x00000D3C #x7D295878) ; andc r9, r9, r11 (clear SE=0 on step 3)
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
(sys.gc::gc-write32 #x00003124 #x3E60B153) ; lis r19, 0xB153
(sys.gc::gc-write32 #x00003128 #x62730001) ; ori r19, r19, 0x0001
(sys.gc::gc-write32 #x0000312C #x92710000) ; stw r19, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003130 #x3A600011) ; li r19, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x00003134 #x92710004) ; stw r19, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003138 #x3E608000) ; lis r19, 0x8000
(sys.gc::gc-write32 #x0000313C #x62733154) ; ori r19, r19, 0x3154 (first traced insn)
(sys.gc::gc-write32 #x00003140 #x7E7A03A6) ; mtsrr0 r19
(sys.gc::gc-write32 #x00003144 #x60138430) ; ori r19, r0, 0x8430 (EE | SE | IR | DR)
(sys.gc::gc-write32 #x00003148 #x7E7B03A6) ; mtsrr1 r19
(sys.gc::gc-write32 #x0000314C #x38600000) ; li r3, 0
(sys.gc::gc-write32 #x00003150 #x4C000064) ; rfi -> enter traced sequence with MSR.SE=1
(sys.gc::gc-write32 #x00003154 #x38630012) ; addi r3, r3, 0x0012  (Trace #1 -> SRR0=80003158h)
(sys.gc::gc-write32 #x00003158 #x60630020) ; ori  r3, r3, 0x0020  (Trace #2 -> SRR0=8000315Ch)
(sys.gc::gc-write32 #x0000315C #x7C631A14) ; add  r3, r3, r3      (Trace #3 -> SRR0=80003160h)
(sys.gc::gc-write32 #x00003160 #x7E6000A6) ; mfmsr r19 (verify SE=0 after step 3)
(sys.gc::gc-write32 #x00003164 #x926E0030) ; stw r19, 0x0030(r14) (post_trace_msr)
(sys.gc::gc-write32 #x00003168 #x906E0024) ; stw r3, 0x0024(r14) (ppc_seq_val=64h)
(sys.gc::gc-write32 #x0000316C #x826E0000) ; lwz r19, 0x0000(r14) (ipc_cnt)
(sys.gc::gc-write32 #x00003170 #x2C130000) ; cmpwi r19, 0
(sys.gc::gc-write32 #x00003174 #x4182FFF8) ; beq wait_ipc
(sys.gc::gc-write32 #x00003178 #x828F0000) ; lwz r20, 0x0000(r15) (undef_cnt)
(sys.gc::gc-write32 #x0000317C #x2C140001) ; cmpwi r20, 1
(sys.gc::gc-write32 #x00003180 #x40820024) ; bne send_ack
(sys.gc::gc-write32 #x00003184 #x828F0008) ; lwz r20, 0x0008(r15) (swi_cnt)
(sys.gc::gc-write32 #x00003188 #x2C140001) ; cmpwi r20, 1
(sys.gc::gc-write32 #x0000318C #x40820018) ; bne send_ack
(sys.gc::gc-write32 #x00003190 #x828F000C) ; lwz r20, 0x000C(r15) (swi_imm)
(sys.gc::gc-write32 #x00003194 #x2C140053) ; cmpwi r20, 0x53
(sys.gc::gc-write32 #x00003198 #x4082000C) ; bne send_ack
(sys.gc::gc-write32 #x0000319C #x3A600001) ; li r19, 1
(sys.gc::gc-write32 #x000031A0 #x926E002C) ; stw r19, 0x002C(r14) (ppc_verify_ok=1)
(sys.gc::gc-write32 #x000031A4 #x3E60B153) ; lis r19, 0xB153
(sys.gc::gc-write32 #x000031A8 #x6273AC00) ; ori r19, r19, 0xAC00
(sys.gc::gc-write32 #x000031AC #x92710000) ; stw r19, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x000031B0 #x3A600011) ; li r19, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x000031B4 #x92710004) ; stw r19, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x000031B8 #x3E60B153) ; lis r19, 0xB153
(sys.gc::gc-write32 #x000031BC #x6273D00E) ; ori r19, r19, 0xD00E
(sys.gc::gc-write32 #x000031C0 #x926E0028) ; stw r19, 0x0028(r14) (ppc_done)
(sys.gc::gc-write32 #x000031C4 #x48000000) ; b .

;; === Starlet Boot0 reset vector (FFFF0000h) -> SRAM main (0D400040h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x0D400040) ; jump to Starlet SRAM main

;; === Starlet SRAM vectors (0D400004h/08h, mirrored at FFFF0004h/08h once HW_BOOT0 locked) ===
(starlet-sram-write32 #x0004 #xEA000039) ; B undef_handler (0x00F0)
(starlet-sram-write32 #x0008 #xEA000040) ; B swi_handler   (0x0110)

;; === Starlet ARM926EJ-S main program & UNDEF/SWI handlers in SRAM (0D400040h) ===
(starlet-sram-write32 #x0040 #xE59F0108) ; LDR R0, =0x0D800000 (HW_BASE)
(starlet-sram-write32 #x0044 #xE59F8108) ; LDR R8, =0x10004100 (ARM_STATS)
(starlet-sram-write32 #x0048 #xE59F9108) ; LDR R9, =0x10050000 (SHARED_MEM2)
(starlet-sram-write32 #x004C #xE59F1108) ; LDR R1, =0x00001000 (HW_BOOT0 lock)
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
(starlet-sram-write32 #x0084 #xE7F000F0) ; UDF #0 (live UNDEF -> 0x04, LR_und=0D400088h)
(starlet-sram-write32 #x0088 #xEF000053) ; SWI #0x53 (live SWI -> 0x08, LR_svc=0D40008Ch)
(starlet-sram-write32 #x008C #xE5984004) ; LDR R4, [R8, #0x004] (undef_cnt)
(starlet-sram-write32 #x0090 #xEB000028) ; BL bswap_r4
(starlet-sram-write32 #x0094 #xE5894000) ; STR R4, [R9, #0x000] (MEM2 undef_cnt BE)
(starlet-sram-write32 #x0098 #xE5984008) ; LDR R4, [R8, #0x008] (undef_lr)
(starlet-sram-write32 #x009C #xEB000025) ; BL bswap_r4
(starlet-sram-write32 #x00A0 #xE5894004) ; STR R4, [R9, #0x004] (MEM2 undef_lr BE)
(starlet-sram-write32 #x00A4 #xE5984010) ; LDR R4, [R8, #0x010] (swi_cnt)
(starlet-sram-write32 #x00A8 #xEB000022) ; BL bswap_r4
(starlet-sram-write32 #x00AC #xE5894008) ; STR R4, [R9, #0x008] (MEM2 swi_cnt BE)
(starlet-sram-write32 #x00B0 #xE5984014) ; LDR R4, [R8, #0x014] (swi_imm)
(starlet-sram-write32 #x00B4 #xEB00001F) ; BL bswap_r4
(starlet-sram-write32 #x00B8 #xE589400C) ; STR R4, [R9, #0x00C] (MEM2 swi_imm BE)
(starlet-sram-write32 #x00BC #xE5809008) ; STR R9, [R0, #0x008] (HW_IPC_ARMMSG=10050000h)
(starlet-sram-write32 #x00C0 #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x00C4 #xE580200C) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x00C8 #xE590100C) ; LDR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x00CC #xE3110001) ; TST R1, #0x1 (X1)
(starlet-sram-write32 #x00D0 #x0AFFFFFC) ; BEQ poll_x1_ack
(starlet-sram-write32 #x00D4 #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x00D8 #xE5883020) ; STR R3, [R8, #0x020] (arm_ack_ppcmsg)
(starlet-sram-write32 #x00DC #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x00E0 #xE580100C) ; STR R1, [R0, #0x00C]
(starlet-sram-write32 #x00E4 #xE59F2074) ; LDR R2, =0xCAFEBABE
(starlet-sram-write32 #x00E8 #xE5882024) ; STR R2, [R8, #0x024] (arm_done)
(starlet-sram-write32 #x00EC #xEAFFFFFE) ; B . (park)
;; undef_handler (0x00F0)
(starlet-sram-write32 #x00F0 #xE588E008) ; STR LR, [R8, #0x008] (arm_undef_lr)
(starlet-sram-write32 #x00F4 #xE14F4000) ; MRS R4, SPSR
(starlet-sram-write32 #x00F8 #xE588400C) ; STR R4, [R8, #0x00C] (arm_undef_spsr)
(starlet-sram-write32 #x00FC #xE5984004) ; LDR R4, [R8, #0x004] (arm_undef_cnt)
(starlet-sram-write32 #x0100 #xE2844001) ; ADD R4, R4, #1
(starlet-sram-write32 #x0104 #xE5884004) ; STR R4, [R8, #0x004] (arm_undef_cnt)
(starlet-sram-write32 #x0108 #xE1B0F00E) ; MOVS PC, LR
(starlet-sram-write32 #x010C #xE1A00000) ; NOP
;; swi_handler (0x0110)
(starlet-sram-write32 #x0110 #xE588E018) ; STR LR, [R8, #0x018] (arm_swi_lr)
(starlet-sram-write32 #x0114 #xE14F4000) ; MRS R4, SPSR
(starlet-sram-write32 #x0118 #xE588401C) ; STR R4, [R8, #0x01C] (arm_swi_spsr)
(starlet-sram-write32 #x011C #xE51E4004) ; LDR R4, [LR, #-4] (SWI opcode)
(starlet-sram-write32 #x0120 #xE3C444FF) ; BIC R4, R4, #0xFF000000 (imm24)
(starlet-sram-write32 #x0124 #xE5884014) ; STR R4, [R8, #0x014] (arm_swi_imm)
(starlet-sram-write32 #x0128 #xE5984010) ; LDR R4, [R8, #0x010] (arm_swi_cnt)
(starlet-sram-write32 #x012C #xE2844001) ; ADD R4, R4, #1
(starlet-sram-write32 #x0130 #xE5884010) ; STR R4, [R8, #0x010] (arm_swi_cnt)
(starlet-sram-write32 #x0134 #xE1B0F00E) ; MOVS PC, LR
;; bswap_r4 (0x0138)
(starlet-sram-write32 #x0138 #xE024C864) ; EOR R12, R4, R4, ROR #16
(starlet-sram-write32 #x013C #xE3CCC8FF) ; BIC R12, R12, #0xFF ROR 16
(starlet-sram-write32 #x0140 #xE1A04464) ; MOV R4, R4, ROR #8
(starlet-sram-write32 #x0144 #xE024442C) ; EOR R4, R4, R12, LSR #8
(starlet-sram-write32 #x0148 #xE12FFF1E) ; BX LR
(starlet-sram-write32 #x014C #x00000000) ; .word 0x00000000 (pad)
;; literal pool (0x0150)
(starlet-sram-write32 #x0150 #x0D800000) ; .word 0x0D800000
(starlet-sram-write32 #x0154 #x10004100) ; .word 0x10004100
(starlet-sram-write32 #x0158 #x10050000) ; .word 0x10050000
(starlet-sram-write32 #x015C #x00001000) ; .word 0x00001000
(starlet-sram-write32 #x0160 #xCAFEBABE) ; .word 0xCAFEBABE

;; Bounded coupled dual-CPU execution until both CPUs write done markers.
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 12000)
                   (or (/= (sys.gc::gc-read32 #x10004028) #xB153D00E)
                       (/= (mem-read 32 #x10004124 :le) #xCAFEBABE)))
        do (starlet-step-dual 1 4)
           (setq steps (+ steps 1)))
  (format t "arm-exc: start=~8,'0X undef-cnt=~D undef-lr=~8,'0X undef-spsr=~8,'0X swi-cnt=~D swi-imm=~8,'0X swi-lr=~8,'0X swi-spsr=~8,'0X ack=~8,'0X arm-done=~8,'0X~%"
          (mem-read 32 #x10004100 :le)
          (mem-read 32 #x10004104 :le)
          (mem-read 32 #x10004108 :le)
          (mem-read 32 #x1000410C :le)
          (mem-read 32 #x10004110 :le)
          (mem-read 32 #x10004114 :le)
          (mem-read 32 #x10004118 :le)
          (mem-read 32 #x1000411C :le)
          (mem-read 32 #x10004120 :le)
          (mem-read 32 #x10004124 :le))
  (format t "ppc-trace: cnt=~D srr0-1=~8,'0X srr0-2=~8,'0X srr0-3=~8,'0X srr1-1=~8,'0X srr1-2=~8,'0X srr1-3=~8,'0X seq=~8,'0X post-msr=~8,'0X~%"
          (sys.gc::gc-read32 #x10004008)
          (sys.gc::gc-read32 #x1000400C)
          (sys.gc::gc-read32 #x10004010)
          (sys.gc::gc-read32 #x10004014)
          (sys.gc::gc-read32 #x10004018)
          (sys.gc::gc-read32 #x1000401C)
          (sys.gc::gc-read32 #x10004020)
          (sys.gc::gc-read32 #x10004024)
          (sys.gc::gc-read32 #x10004030))
  (format t "ppc-ipc: ipc=~D msg=~8,'0X verify=~D ppc-done=~8,'0X~%"
          (sys.gc::gc-read32 #x10004000)
          (sys.gc::gc-read32 #x10004004)
          (sys.gc::gc-read32 #x1000402C)
          (sys.gc::gc-read32 #x10004028))
  (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*)
  (format t "lle-batch153: done~%"))
