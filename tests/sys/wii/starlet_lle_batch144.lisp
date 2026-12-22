;;;; starlet_lle_batch144.lisp - Wii LLE Milestone Batch 144: Coupled Live Dual-CPU
;;;; Broadway Decrementer (DEC 0x900) periodic timer interrupts (2 ticks) with
;;;; monotonic Time Base (mftb) verification and dynamic HW_MEM_PROT enforcement
;;;; over MEM2 10060000h..1006FFFFh, paired with Starlet Boot0 -> SRAM, HW_BOOT0
;;;; lock, live HW_TIMER (0D800010h/0D800014h, ARM IRQ 0) tick, and HW_IPC
;;;; handshake.
;;;;   Starlet (ARM926EJ-S, telemetry 10004100h LE): Boot0 -> SRAM, locks
;;;;     HW_BOOT0, protects 10060000h..1006FFFFh via HW_MEM_PROT, arms HW_TIMER /
;;;;     HW_ALARM (IRQ 0), releases Broadway, handles start X1, receives first X1
;;;;     confirming protected region intact, waits for HW_ARMIRQFLAG.TIMER, W1Cs
;;;;     it, disables HW_MEM_PROT, notifies Broadway via HW_IPC_ARMMSG, waits for
;;;;     second X1 ACK, verifies 10060000h holds Broadway's magic value, writes
;;;;     arm_done = 0xCAFEBABE, and parks cleanly.
;;;;   Broadway (PPC32, telemetry 10004000h BE): takes 2 periodic DEC (0x900)
;;;;     ticks verifying monotonic mftb advancement, probes blocked MEM2 90060000h
;;;;     under HW_MEM_PROT (write dropped, read returns 0), sends first X1, waits
;;;;     for Starlet unlock IPC, reads 0xDEADBEEF, writes/verifies 0xCAFE1440 at
;;;;     90060000h, sends second X1 ACK, writes ppc_done = 0xB144D00E, and halts.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Hold Broadway in reset until Starlet locks HW_BOOT0, enables IY1, configures
;; HW_MEM_PROT over 10060000h..1006FFFFh, arms HW_TIMER, and releases HW_RESETS.
(sys.gc::hw-write32-raw #x194 #xFFFFFFCF)

;; Clear non-overlapping MEM2 telemetry blocks (Broadway 10004000h-100040FFh,
;; Starlet 10004100h-100041FFh) and pre-seed protected MEM2 word at PA 10060000h
;; (VA 90060000h) with BE 0xDEADBEEF (Starlet LE view: 0xEFBEADDE).
(dotimes (i 128)
  (sys.gc::gc-write32 (+ #x10004000 (ash i 2)) 0))
(sys.gc::gc-write32 #x10060000 #xDEADBEEF)

;; Clear initial PI_INTSR causes and mask all PI IRQs before Broadway enables +int-acr+.
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)
(sys.gc::gc-write32 #x0C003004 0)

;; Configure Broadway BATs; MSR = EE | IR | DR (0x8030) at VA 0x80003100.
;;   IBAT0/DBAT0: 80000000h -> MEM1 00000000h (256 MiB)
;;   DBAT1:       90000000h -> MEM2 10000000h (256 MiB)
;;   DBAT2:       CD000000h -> Hollywood MMIO 0D000000h (16 MiB, CI/G)
;;   DBAT3:       CC000000h -> GC MMIO 0C000000h (16 MiB, CI/G)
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

;; === Broadway real-mode exception vector 0x500: Hollywood IPC IRQ handler ===
(sys.gc::gc-write32 #x00000500 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000504 #x3D400C00) ; lis r10, 0x0C00 (GC MMIO PA)
(sys.gc::gc-write32 #x00000508 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x0000050C #x618C4000) ; ori r12, r12, 0x4000 (MEM2 telemetry PA 10004000h)
(sys.gc::gc-write32 #x00000510 #x816A3000) ; lwz r11, 0x3000(r10) (PI_INTSR)
(sys.gc::gc-write32 #x00000514 #x71694000) ; andi. r9, r11, 0x4000 (PI +int-acr+)
(sys.gc::gc-write32 #x00000518 #x4182002C) ; beq done_irq
(sys.gc::gc-write32 #x0000051C #x3D400D00) ; lis r10, 0x0D00 (Hollywood MMIO PA)
(sys.gc::gc-write32 #x00000520 #x812A0008) ; lwz r9, 0x0008(r10) (HW_IPC_ARMMSG)
(sys.gc::gc-write32 #x00000524 #x912C0008) ; stw r9, 0x0008(r12) (last_armmsg)
(sys.gc::gc-write32 #x00000528 #x39200016) ; li r9, 0x0016 (IY1 | Y1_W1C | Y2_W1C)
(sys.gc::gc-write32 #x0000052C #x912A0004) ; stw r9, 0x0004(r10) (ack HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00000530 #x3D204000) ; lis r9, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x00000534 #x912A0030) ; stw r9, 0x0030(r10) (W1C HW_PPCIRQFLAG.IPC)
(sys.gc::gc-write32 #x00000538 #x812C0000) ; lwz r9, 0x0000(r12) (ipc_irq_cnt)
(sys.gc::gc-write32 #x0000053C #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000540 #x912C0000) ; stw r9, 0x0000(r12)
(sys.gc::gc-write32 #x00000544 #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x00000548 #x4C000064) ; rfi

;; === Broadway real-mode exception vector 0x900: periodic Decrementer (DEC) handler ===
;; Takes 2 ticks, captures mftb on each tick, then disarms DEC to 0x7FFFFFFF.
(sys.gc::gc-write32 #x00000900 #x7D600026) ; mfcr r11
(sys.gc::gc-write32 #x00000904 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x00000908 #x618C4000) ; ori r12, r12, 0x4000 (MEM2 telemetry PA 10004000h)
(sys.gc::gc-write32 #x0000090C #x812C0004) ; lwz r9, 0x0004(r12) (dec_cnt)
(sys.gc::gc-write32 #x00000910 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000914 #x912C0004) ; stw r9, 0x0004(r12)
(sys.gc::gc-write32 #x00000918 #x2C090001) ; cmpwi r9, 1
(sys.gc::gc-write32 #x0000091C #x40820018) ; bne tick2
(sys.gc::gc-write32 #x00000920 #x7D2C42E6) ; mftb r9 (tick 1 timebase)
(sys.gc::gc-write32 #x00000924 #x912C0020) ; stw r9, 0x0020(r12) (tb_tick1)
(sys.gc::gc-write32 #x00000928 #x39200001) ; li r9, 1 (reload DEC for periodic tick 2)
(sys.gc::gc-write32 #x0000092C #x7D3603A6) ; mtdec r9
(sys.gc::gc-write32 #x00000930 #x48000020) ; b dec_done
(sys.gc::gc-write32 #x00000934 #x2C090002) ; cmpwi r9, 2
(sys.gc::gc-write32 #x00000938 #x4082000C) ; bne dec_stop
(sys.gc::gc-write32 #x0000093C #x7D2C42E6) ; mftb r9 (tick 2 timebase)
(sys.gc::gc-write32 #x00000940 #x912C0024) ; stw r9, 0x0024(r12) (tb_tick2)
(sys.gc::gc-write32 #x00000944 #x3D207FFF) ; lis r9, 0x7FFF
(sys.gc::gc-write32 #x00000948 #x6129FFFF) ; ori r9, r9, 0xFFFF (0x7FFFFFFF)
(sys.gc::gc-write32 #x0000094C #x7D3603A6) ; mtdec r9 (disarm DEC)
(sys.gc::gc-write32 #x00000950 #x7D6FF120) ; mtcrf 0xFF, r11
(sys.gc::gc-write32 #x00000954 #x4C000064) ; rfi

;; === Broadway PPC32 main program (VA 0x80003100 / PA 0x00003100) ===
(sys.gc::gc-write32 #x00003100 #x3DC09000) ; lis r14, 0x9000
(sys.gc::gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000 (telemetry VA 90004000h)
(sys.gc::gc-write32 #x00003108 #x3DE09006) ; lis r15, 0x9006 (protected MEM2 VA -> PA 10060000h)
(sys.gc::gc-write32 #x0000310C #x3E00CC00) ; lis r16, 0xCC00 (GC MMIO VA)
(sys.gc::gc-write32 #x00003110 #x3E20CD00) ; lis r17, 0xCD00 (Hollywood MMIO VA)
(sys.gc::gc-write32 #x00003114 #x3A404000) ; li r18, 0x4000 (PI +int-acr+)
(sys.gc::gc-write32 #x00003118 #x92503004) ; stw r18, 0x3004(r16) (PI_INTMR)
(sys.gc::gc-write32 #x0000311C #x3E404000) ; lis r18, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x00003120 #x92510034) ; stw r18, 0x0034(r17) (HW_PPCIRQMASK)
(sys.gc::gc-write32 #x00003124 #x3A400001) ; li r18, 1
(sys.gc::gc-write32 #x00003128 #x7E5603A6) ; mtdec r18 (arm short DEC for 2 periodic ticks)
(sys.gc::gc-write32 #x0000312C #x3E401000) ; lis r18, 0x1000
(sys.gc::gc-write32 #x00003130 #x62526401) ; ori r18, r18, 0x6401 (TX1 start)
(sys.gc::gc-write32 #x00003134 #x92510000) ; stw r18, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003138 #x3A400011) ; li r18, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x0000313C #x92510004) ; stw r18, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003140 #x824E0000) ; lwz r18, 0x0000(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x00003144 #x2C120001) ; cmpwi r18, 1
(sys.gc::gc-write32 #x00003148 #x4082FFF8) ; bne wait_tx1
(sys.gc::gc-write32 #x0000314C #x824E0008) ; lwz r18, 0x0008(r14) (last_armmsg)
(sys.gc::gc-write32 #x00003150 #x924E000C) ; stw r18, 0x000C(r14) (tx1_armmsg)
(sys.gc::gc-write32 #x00003154 #x3E40BAD0) ; lis r18, 0xBAD0 (0xBAD00000)
(sys.gc::gc-write32 #x00003158 #x924F0000) ; stw r18, 0x0000(r15) (blocked write to 0x90060000)
(sys.gc::gc-write32 #x0000315C #x824F0000) ; lwz r18, 0x0000(r15) (blocked read -> 0)
(sys.gc::gc-write32 #x00003160 #x924E0010) ; stw r18, 0x0010(r14) (lock_read)
(sys.gc::gc-write32 #x00003164 #x824E0004) ; lwz r18, 0x0004(r14) (dec_cnt)
(sys.gc::gc-write32 #x00003168 #x2C120002) ; cmpwi r18, 2
(sys.gc::gc-write32 #x0000316C #x4180FFF8) ; blt wait_dec
(sys.gc::gc-write32 #x00003170 #x3E401000) ; lis r18, 0x1000
(sys.gc::gc-write32 #x00003174 #x62526402) ; ori r18, r18, 0x6402 (TX2 lock-checked + DEC ok)
(sys.gc::gc-write32 #x00003178 #x92510000) ; stw r18, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x0000317C #x3A400011) ; li r18, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x00003180 #x92510004) ; stw r18, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003184 #x824E0000) ; lwz r18, 0x0000(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x00003188 #x2C120002) ; cmpwi r18, 2
(sys.gc::gc-write32 #x0000318C #x4082FFF8) ; bne wait_tx2
(sys.gc::gc-write32 #x00003190 #x824E0008) ; lwz r18, 0x0008(r14) (last_armmsg)
(sys.gc::gc-write32 #x00003194 #x924E0014) ; stw r18, 0x0014(r14) (tx2_armmsg)
(sys.gc::gc-write32 #x00003198 #x824F0000) ; lwz r18, 0x0000(r15) (unlocked read -> 0xDEADBEEF)
(sys.gc::gc-write32 #x0000319C #x924E0018) ; stw r18, 0x0018(r14) (unlock_read_before)
(sys.gc::gc-write32 #x000031A0 #x3E40CAFE) ; lis r18, 0xCAFE
(sys.gc::gc-write32 #x000031A4 #x62521440) ; ori r18, r18, 0x1440 (0xCAFE1440)
(sys.gc::gc-write32 #x000031A8 #x924F0000) ; stw r18, 0x0000(r15) (unlocked write to 0x90060000)
(sys.gc::gc-write32 #x000031AC #x824F0000) ; lwz r18, 0x0000(r15) (readback -> 0xCAFE1440)
(sys.gc::gc-write32 #x000031B0 #x924E001C) ; stw r18, 0x001C(r14) (unlock_read_after)
(sys.gc::gc-write32 #x000031B4 #x824E0020) ; lwz r18, 0x0020(r14) (tb_tick1)
(sys.gc::gc-write32 #x000031B8 #x28120000) ; cmplwi r18, 0
(sys.gc::gc-write32 #x000031BC #x41820018) ; beq tb_bad
(sys.gc::gc-write32 #x000031C0 #x828E0024) ; lwz r20, 0x0024(r14) (tb_tick2)
(sys.gc::gc-write32 #x000031C4 #x7C149040) ; cmplw r20, r18
(sys.gc::gc-write32 #x000031C8 #x4081000C) ; ble tb_bad
(sys.gc::gc-write32 #x000031CC #x3A400001) ; li r18, 1 (tb_mono=1)
(sys.gc::gc-write32 #x000031D0 #x924E0028) ; stw r18, 0x0028(r14)
(sys.gc::gc-write32 #x000031D4 #x824E0000) ; lwz r18, 0x0000(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x000031D8 #x2C120002) ; cmpwi r18, 2
(sys.gc::gc-write32 #x000031DC #x40820058) ; bne done_snap
(sys.gc::gc-write32 #x000031E0 #x824E0004) ; lwz r18, 0x0004(r14) (dec_cnt)
(sys.gc::gc-write32 #x000031E4 #x2C120002) ; cmpwi r18, 2
(sys.gc::gc-write32 #x000031E8 #x4082004C) ; bne done_snap
(sys.gc::gc-write32 #x000031EC #x824E0028) ; lwz r18, 0x0028(r14) (tb_mono)
(sys.gc::gc-write32 #x000031F0 #x2C120001) ; cmpwi r18, 1
(sys.gc::gc-write32 #x000031F4 #x40820040) ; bne done_snap
(sys.gc::gc-write32 #x000031F8 #x824E0010) ; lwz r18, 0x0010(r14) (lock_read)
(sys.gc::gc-write32 #x000031FC #x2C120000) ; cmpwi r18, 0
(sys.gc::gc-write32 #x00003200 #x40820034) ; bne done_snap
(sys.gc::gc-write32 #x00003204 #x824E0018) ; lwz r18, 0x0018(r14) (unlock_read_before)
(sys.gc::gc-write32 #x00003208 #x3E80DEAD) ; lis r20, 0xDEAD
(sys.gc::gc-write32 #x0000320C #x6294BEEF) ; ori r20, r20, 0xBEEF
(sys.gc::gc-write32 #x00003210 #x7C12A000) ; cmpw r18, r20
(sys.gc::gc-write32 #x00003214 #x40820020) ; bne done_snap
(sys.gc::gc-write32 #x00003218 #x824E001C) ; lwz r18, 0x001C(r14) (unlock_read_after)
(sys.gc::gc-write32 #x0000321C #x3E80CAFE) ; lis r20, 0xCAFE
(sys.gc::gc-write32 #x00003220 #x62941440) ; ori r20, r20, 0x1440
(sys.gc::gc-write32 #x00003224 #x7C12A000) ; cmpw r18, r20
(sys.gc::gc-write32 #x00003228 #x4082000C) ; bne done_snap
(sys.gc::gc-write32 #x0000322C #x3A400001) ; li r18, 1 (all_match=1)
(sys.gc::gc-write32 #x00003230 #x924E002C) ; stw r18, 0x002C(r14)
(sys.gc::gc-write32 #x00003234 #x3E401000) ; lis r18, 0x1000
(sys.gc::gc-write32 #x00003238 #x625264AC) ; ori r18, r18, 0x64AC (TX3 final ACK)
(sys.gc::gc-write32 #x0000323C #x92510000) ; stw r18, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003240 #x3A400011) ; li r18, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x00003244 #x92510004) ; stw r18, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003248 #x824E0000) ; lwz r18, 0x0000(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x0000324C #x924E0030) ; stw r18, 0x0030(r14) (ipc_irq_cnt_snap)
(sys.gc::gc-write32 #x00003250 #x824E0004) ; lwz r18, 0x0004(r14) (dec_cnt)
(sys.gc::gc-write32 #x00003254 #x924E0034) ; stw r18, 0x0034(r14) (dec_cnt_snap)
(sys.gc::gc-write32 #x00003258 #x3E40B144) ; lis r18, 0xB144
(sys.gc::gc-write32 #x0000325C #x6252D00E) ; ori r18, r18, 0xD00E (0xB144D00E)
(sys.gc::gc-write32 #x00003260 #x924E0038) ; stw r18, 0x0038(r14) (ppc_done LAST)
(sys.gc::gc-write32 #x00003264 #x48000000) ; b . (halt)

;; === Starlet Boot0 reset vector (FFFF0000h) -> SRAM main (0D400040h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x0D400040) ; jump to Starlet SRAM main

;; === Starlet ARM926EJ-S main program in internal SRAM (0D400040h) ===
(starlet-sram-write32 #x0040 #xE59F0138) ; LDR R0, =HW_BASE (0x0D800000)
(starlet-sram-write32 #x0044 #xE59F8138) ; LDR R8, =ARM_STATS (0x10004100)
(starlet-sram-write32 #x0048 #xE59F5138) ; LDR R5, =MEM_DDR_BASE (0x0D8B4200)
(starlet-sram-write32 #x004C #xE59F6138) ; LDR R6, =MEM2_SEC_PA (0x10060000)
(starlet-sram-write32 #x0050 #xE59F1138) ; LDR R1, =BOOT0_LOCK (0x1000)
(starlet-sram-write32 #x0054 #xE580118C) ; STR R1, [R0, #0x18C] (HW_BOOT0)
(starlet-sram-write32 #x0058 #xE3A01010) ; MOV R1, #0x10 (IY1)
(starlet-sram-write32 #x005C #xE580100C) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x0060 #xE59F212C) ; LDR R2, =MEM_PROT_RANGE (0x10061006)
(starlet-sram-write32 #x0064 #xE585200C) ; STR R2, [R5, #0x00C] (HW_MEM_PROT_START/END)
(starlet-sram-write32 #x0068 #xE595200C) ; LDR R2, [R5, #0x00C] (readback)
(starlet-sram-write32 #x006C #xE5882008) ; STR R2, [R8, #0x008] (arm_memprot_range)
(starlet-sram-write32 #x0070 #xE59F2120) ; LDR R2, =MEM_PROT_ON (0x00010055)
(starlet-sram-write32 #x0074 #xE5852008) ; STR R2, [R5, #0x008] (HW_MEM_PROT enable)
(starlet-sram-write32 #x0078 #xE5952008) ; LDR R2, [R5, #0x008] (readback)
(starlet-sram-write32 #x007C #xE5882004) ; STR R2, [R8, #0x004] (arm_memprot_on)
(starlet-sram-write32 #x0080 #xE59F2114) ; LDR R2, =TMR_START (0x1000)
(starlet-sram-write32 #x0084 #xE5802010) ; STR R2, [R0, #0x010] (HW_TIMER)
(starlet-sram-write32 #x0088 #xE59F2110) ; LDR R2, =TMR_ALARM (0x1001)
(starlet-sram-write32 #x008C #xE5802014) ; STR R2, [R0, #0x014] (HW_ALARM)
(starlet-sram-write32 #x0090 #xE3E02000) ; MVN R2, #0 (0xFFFFFFFF)
(starlet-sram-write32 #x0094 #xE5802194) ; STR R2, [R0, #0x194] (HW_RESETS release Broadway)
(starlet-sram-write32 #x0098 #xE590100C) ; LDR R1, [R0, #0x00C] (poll X1)
(starlet-sram-write32 #x009C #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x00A0 #x0AFFFFFC) ; BEQ poll_x1_tx1
(starlet-sram-write32 #x00A4 #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x00A8 #xE5883000) ; STR R3, [R8, #0x000] (arm_tx1_ppcmsg)
(starlet-sram-write32 #x00AC #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x00B0 #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x00B4 #xE59F70E8) ; LDR R7, =TX1_REPLY (0x10006401)
(starlet-sram-write32 #x00B8 #xE5807008) ; STR R7, [R0, #0x008] (HW_IPC_ARMMSG)
(starlet-sram-write32 #x00BC #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x00C0 #xE580200C) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x00C4 #xE590100C) ; LDR R1, [R0, #0x00C] (poll X1)
(starlet-sram-write32 #x00C8 #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x00CC #x0AFFFFFC) ; BEQ poll_x1_tx2
(starlet-sram-write32 #x00D0 #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x00D4 #xE588300C) ; STR R3, [R8, #0x00C] (arm_tx2_ppcmsg)
(starlet-sram-write32 #x00D8 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x00DC #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x00E0 #xE5962000) ; LDR R2, [R6] (read 0x10060000 LE)
(starlet-sram-write32 #x00E4 #xE5882010) ; STR R2, [R8, #0x010] (arm_sec_check)
(starlet-sram-write32 #x00E8 #xE5901038) ; LDR R1, [R0, #0x038] (HW_ARMIRQFLAG)
(starlet-sram-write32 #x00EC #xE3110001) ; TST R1, #1 (+hw-irq-timer+)
(starlet-sram-write32 #x00F0 #x0AFFFFFC) ; BEQ poll_tmr
(starlet-sram-write32 #x00F4 #xE5881018) ; STR R1, [R8, #0x018] (arm_irq_flag)
(starlet-sram-write32 #x00F8 #xE5902010) ; LDR R2, [R0, #0x010] (HW_TIMER)
(starlet-sram-write32 #x00FC #xE5882014) ; STR R2, [R8, #0x014] (arm_tmr_val)
(starlet-sram-write32 #x0100 #xE3A01001) ; MOV R1, #1 (W1C timer IRQ)
(starlet-sram-write32 #x0104 #xE5801038) ; STR R1, [R0, #0x038] (HW_ARMIRQFLAG W1C)
(starlet-sram-write32 #x0108 #xE3A02000) ; MOV R2, #0
(starlet-sram-write32 #x010C #xE5852008) ; STR R2, [R5, #0x008] (HW_MEM_PROT disable)
(starlet-sram-write32 #x0110 #xE5952008) ; LDR R2, [R5, #0x008] (readback)
(starlet-sram-write32 #x0114 #xE588201C) ; STR R2, [R8, #0x01C] (arm_memprot_off)
(starlet-sram-write32 #x0118 #xE59F7088) ; LDR R7, =TX2_REPLY (0x10006402)
(starlet-sram-write32 #x011C #xE5807008) ; STR R7, [R0, #0x008] (HW_IPC_ARMMSG)
(starlet-sram-write32 #x0120 #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x0124 #xE580200C) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x0128 #xE590100C) ; LDR R1, [R0, #0x00C] (poll X1 ACK)
(starlet-sram-write32 #x012C #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x0130 #x0AFFFFFC) ; BEQ poll_x1_tx3
(starlet-sram-write32 #x0134 #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x0138 #xE5883020) ; STR R3, [R8, #0x020] (arm_tx3_ppcmsg)
(starlet-sram-write32 #x013C #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x0140 #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x0144 #xE5962000) ; LDR R2, [R6] (read 0x10060000 LE)
(starlet-sram-write32 #x0148 #xE5882024) ; STR R2, [R8, #0x024] (arm_final_mem)
(starlet-sram-write32 #x014C #xE59F2058) ; LDR R2, =ARM_DONE (0xCAFEBABE)
(starlet-sram-write32 #x0150 #xE5882028) ; STR R2, [R8, #0x028] (arm_done LE)
(starlet-sram-write32 #x0154 #xEAFFFFFE) ; B . (halt)
;; Literal pool
(starlet-sram-write32 #x0180 #x0D800000) ; .word HW_BASE (0x0D800000)
(starlet-sram-write32 #x0184 #x10004100) ; .word ARM_STATS (0x10004100)
(starlet-sram-write32 #x0188 #x0D8B4200) ; .word MEM_DDR_BASE (0x0D8B4200)
(starlet-sram-write32 #x018C #x10060000) ; .word MEM2_SEC_PA (0x10060000)
(starlet-sram-write32 #x0190 #x00001000) ; .word BOOT0_LOCK (0x00001000)
(starlet-sram-write32 #x0194 #x10061006) ; .word MEM_PROT_RANGE (0x10060000..0x1006FFFF)
(starlet-sram-write32 #x0198 #x00010055) ; .word MEM_PROT_ON (0x00010055)
(starlet-sram-write32 #x019C #x00001000) ; .word TMR_START (0x00001000)
(starlet-sram-write32 #x01A0 #x00001001) ; .word TMR_ALARM (0x00001001)
(starlet-sram-write32 #x01A4 #x10006401) ; .word TX1_REPLY (0x10006401)
(starlet-sram-write32 #x01A8 #x10006402) ; .word TX2_REPLY (0x10006402)
(starlet-sram-write32 #x01AC #xCAFEBABE) ; .word ARM_DONE (0xCAFEBABE)

;; Bounded coupled dual-CPU execution until both CPUs write done markers.
(let ((rst-before (if (sys.gc::hw-ppc-in-reset-p) 1 0))
      (steps 0))
  (declare (type u32 rst-before steps))
  (loop while (and (< steps 4000)
                   (or (/= (sys.gc::gc-read32 #x10004038) #xB144D00E)
                       (/= (mem-read 32 #x10004128 :le) #xCAFEBABE)))
        do (starlet-step-dual 1 4)
           (setq steps (+ steps 1)))
  (let ((tb1 (sys.gc::gc-read32 #x10004020))
        (tb2 (sys.gc::gc-read32 #x10004024))
        (tmr-val (mem-read 32 #x10004114 :le))
        (irq-flag (mem-read 32 #x10004118 :le)))
    (declare (type u32 tb1 tb2 tmr-val irq-flag))
    (format t "ipc: irq-cnt=~D tx1-armmsg=~8,'0X tx2-armmsg=~8,'0X tx3-ppcmsg=~8,'0X rst-before=~D rst-after=~D arm-done=~8,'0X ppc-done=~8,'0X~%"
            (sys.gc::gc-read32 #x10004030)
            (sys.gc::gc-read32 #x1000400C)
            (sys.gc::gc-read32 #x10004014)
            (mem-read 32 #x10004120 :le)
            rst-before
            (if (sys.gc::hw-ppc-in-reset-p) 1 0)
            (mem-read 32 #x10004128 :le)
            (sys.gc::gc-read32 #x10004038))
    (format t "dec: cnt=~D tb-mono=~D tb-adv=~D match=~D~%"
            (sys.gc::gc-read32 #x10004034)
            (sys.gc::gc-read32 #x10004028)
            (if (and (> tb1 0) (> tb2 tb1)) 1 0)
            (sys.gc::gc-read32 #x1000402C))
    (format t "mem-prot: range=~8,'0X on=~8,'0X off=~8,'0X lock-read=~8,'0X arm-sec=~8,'0X~%"
            (mem-read 32 #x10004108 :le)
            (mem-read 32 #x10004104 :le)
            (mem-read 32 #x1000411C :le)
            (sys.gc::gc-read32 #x10004010)
            (mem-read 32 #x10004110 :le))
    (format t "starlet-tmr: fired=~D adv=~D~%"
            (if (/= (logand irq-flag 1) 0) 1 0)
            (if (>= tmr-val #x1001) 1 0))
    (format t "mem-sync: unlock-before=~8,'0X unlock-after=~8,'0X arm-final=~8,'0X phys=~8,'0X~%"
            (sys.gc::gc-read32 #x10004018)
            (sys.gc::gc-read32 #x1000401C)
            (mem-read 32 #x10004124 :le)
            (sys.gc::gc-read32 #x10060000))
    (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
            *starlet-unmapped*
            sys.gc::*gc-unmapped*
            sys.gc::*io-unknown-count*)
    (format t "lle-batch144: done~%")))
