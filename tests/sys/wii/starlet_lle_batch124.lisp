;;;; starlet_lle_batch124.lisp - Wii LLE Batch 124: Coupled Live Broadway PPC32 +
;;;; Starlet ARM926EJ-S Dual-CPU LLE HW_MEM_PROT Dynamic MEM2 Isolation,
;;;; Starlet HW_TIMER Alarm IRQ, and Broadway DEC (0x900) Concurrent Execution.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Release Broadway, clear MEM2 mailbox/stats (10004000h-100041FFh), and pre-seed
;; protected MEM2 word at PA 13F00000h (VA 93F00000h) with 0xDEADBEEF.
(sys.gc::hw-write32-raw #x194 #xFFFFFFFF)
(dotimes (i 128)
  (sys.gc::gc-write32 (+ #x10004000 (ash i 2)) 0))
(sys.gc::gc-write32 #x13F00000 #xDEADBEEF)

;; Clear initial PI_INTSR causes and mask all PI IRQs before Broadway enables +int-acr+.
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)
(sys.gc::gc-write32 #x0C003004 0)

;; Configure Broadway BATs and start with MSR.EE|IR|DR = 0x8030 at VA 0x80003100.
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
;; Saves HW_IPC_ARMMSG to MEM2 10004008h, acks HW_IPC_PPCCTRL (IY1|Y1_W1C|Y2_W1C),
;; W1Cs HW_PPCIRQFLAG.IPC, increments ipc_irq_cnt at MEM2 10004000h, and returns via rfi.
(sys.gc::gc-write32 #x00000500 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000504 #x3D400C00) ; lis r10, 0x0C00 (GC MMIO PA)
(sys.gc::gc-write32 #x00000508 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x0000050C #x618C4000) ; ori r12, r12, 0x4000 (MEM2 mailbox PA 10004000h)
(sys.gc::gc-write32 #x00000510 #x816A3000) ; lwz r11, 0x3000(r10) (PI_INTSR)
(sys.gc::gc-write32 #x00000514 #x71694000) ; andi. r9, r11, 0x4000 (PI +int-acr+)
(sys.gc::gc-write32 #x00000518 #x4182002C) ; beq done_irq (+44)
(sys.gc::gc-write32 #x0000051C #x3D400D00) ; lis r10, 0x0D00 (Hollywood MMIO PA)
(sys.gc::gc-write32 #x00000520 #x812A0008) ; lwz r9, 0x0008(r10) (HW_IPC_ARMMSG)
(sys.gc::gc-write32 #x00000524 #x912C0008) ; stw r9, 0x0008(r12) (last_armmsg)
(sys.gc::gc-write32 #x00000528 #x39200016) ; li r9, 0x0016 (IY1|Y1_W1C|Y2_W1C)
(sys.gc::gc-write32 #x0000052C #x912A0004) ; stw r9, 0x0004(r10) (ack HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00000530 #x3D204000) ; lis r9, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x00000534 #x912A0030) ; stw r9, 0x0030(r10) (W1C HW_PPCIRQFLAG.IPC)
(sys.gc::gc-write32 #x00000538 #x812C0000) ; lwz r9, 0x0000(r12) (ipc_irq_cnt)
(sys.gc::gc-write32 #x0000053C #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000540 #x912C0000) ; stw r9, 0x0000(r12)
(sys.gc::gc-write32 #x00000544 #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x00000548 #x4C000064) ; rfi

;; === Broadway real-mode exception vector 0x900: Decrementer (DEC) IRQ handler ===
;; Reloads DEC to 0x7FFFFFFF, increments dec_cnt at MEM2 10004004h, returns via rfi.
(sys.gc::gc-write32 #x00000900 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x00000904 #x618C4000) ; ori r12, r12, 0x4000 (MEM2 mailbox PA 10004000h)
(sys.gc::gc-write32 #x00000908 #x3D207FFF) ; lis r9, 0x7FFF
(sys.gc::gc-write32 #x0000090C #x6129FFFF) ; ori r9, r9, 0xFFFF (0x7FFFFFFF)
(sys.gc::gc-write32 #x00000910 #x7D3603A6) ; mtdec r9 (reload DEC)
(sys.gc::gc-write32 #x00000914 #x812C0004) ; lwz r9, 0x0004(r12) (dec_cnt)
(sys.gc::gc-write32 #x00000918 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x0000091C #x912C0004) ; stw r9, 0x0004(r12)
(sys.gc::gc-write32 #x00000920 #x4C000064) ; rfi

;; === Broadway PPC32 main routine at VA 0x80003100 (PA 0x00003100) ===
;; Arms DEC=1, sends IPC #1 (0x10006201) -> probes locked MEM2 0x93F00000 (write 0xBAD00000,
;; read back 0) -> sends IPC #2 (0x10006202) -> verifies unlocked MEM2 read (0xDEADBEEF)
;; and write/readback (0xCAFE1234) -> snapshots counters -> writes 0xB124D00E LAST.
(sys.gc::gc-write32 #x00003100 #x3DC09000) ; lis r14, 0x9000
(sys.gc::gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000 (mailbox VA)
(sys.gc::gc-write32 #x00003108 #x3DE093F0) ; lis r15, 0x93F0 (protected MEM2 VA -> PA 13F00000h)
(sys.gc::gc-write32 #x0000310C #x3E00CC00) ; lis r16, 0xCC00 (GC MMIO VA)
(sys.gc::gc-write32 #x00003110 #x3E20CD00) ; lis r17, 0xCD00 (Hollywood MMIO VA)
(sys.gc::gc-write32 #x00003114 #x3A404000) ; li r18, 0x4000 (PI +int-acr+)
(sys.gc::gc-write32 #x00003118 #x92503004) ; stw r18, 0x3004(r16) (PI_INTMR)
(sys.gc::gc-write32 #x0000311C #x3E404000) ; lis r18, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x00003120 #x92510034) ; stw r18, 0x0034(r17) (HW_PPCIRQMASK)
(sys.gc::gc-write32 #x00003124 #x3A400001) ; li r18, 1
(sys.gc::gc-write32 #x00003128 #x7E5603A6) ; mtdec r18 (arm short DEC)
(sys.gc::gc-write32 #x0000312C #x3E401000) ; lis r18, 0x1000
(sys.gc::gc-write32 #x00003130 #x62526201) ; ori r18, r18, 0x6201 (TX1 lock+timer req)
(sys.gc::gc-write32 #x00003134 #x92510000) ; stw r18, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003138 #x3A400011) ; li r18, 0x0011 (IY1 | X1)
(sys.gc::gc-write32 #x0000313C #x92510004) ; stw r18, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003140 #x824E0000) ; lwz r18, 0x0000(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x00003144 #x2C120001) ; cmpwi r18, 1
(sys.gc::gc-write32 #x00003148 #x4082FFF8) ; bne wait_tx1 (-8)
(sys.gc::gc-write32 #x0000314C #x824E0008) ; lwz r18, 0x0008(r14) (last_armmsg)
(sys.gc::gc-write32 #x00003150 #x924E000C) ; stw r18, 0x000C(r14) (tx1_armmsg)
(sys.gc::gc-write32 #x00003154 #x3E40BAD0) ; lis r18, 0xBAD0 (0xBAD00000)
(sys.gc::gc-write32 #x00003158 #x924F0000) ; stw r18, 0x0000(r15) (blocked write to 0x93F00000)
(sys.gc::gc-write32 #x0000315C #x824F0000) ; lwz r18, 0x0000(r15) (blocked read -> 0)
(sys.gc::gc-write32 #x00003160 #x924E0010) ; stw r18, 0x0010(r14) (lock_read)
(sys.gc::gc-write32 #x00003164 #x3E401000) ; lis r18, 0x1000
(sys.gc::gc-write32 #x00003168 #x62526202) ; ori r18, r18, 0x6202 (TX2 unlock+verify req)
(sys.gc::gc-write32 #x0000316C #x92510000) ; stw r18, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003170 #x3A400011) ; li r18, 0x0011 (IY1 | X1)
(sys.gc::gc-write32 #x00003174 #x92510004) ; stw r18, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003178 #x824E0000) ; lwz r18, 0x0000(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x0000317C #x2C120002) ; cmpwi r18, 2
(sys.gc::gc-write32 #x00003180 #x4082FFF8) ; bne wait_tx2 (-8)
(sys.gc::gc-write32 #x00003184 #x824E0008) ; lwz r18, 0x0008(r14) (last_armmsg)
(sys.gc::gc-write32 #x00003188 #x924E0014) ; stw r18, 0x0014(r14) (tx2_armmsg)
(sys.gc::gc-write32 #x0000318C #x824F0000) ; lwz r18, 0x0000(r15) (unlocked read -> 0xDEADBEEF)
(sys.gc::gc-write32 #x00003190 #x924E0018) ; stw r18, 0x0018(r14) (unlock_read_before)
(sys.gc::gc-write32 #x00003194 #x3E40CAFE) ; lis r18, 0xCAFE
(sys.gc::gc-write32 #x00003198 #x62521234) ; ori r18, r18, 0x1234 (0xCAFE1234)
(sys.gc::gc-write32 #x0000319C #x924F0000) ; stw r18, 0x0000(r15) (unlocked write)
(sys.gc::gc-write32 #x000031A0 #x824F0000) ; lwz r18, 0x0000(r15) (readback -> 0xCAFE1234)
(sys.gc::gc-write32 #x000031A4 #x924E001C) ; stw r18, 0x001C(r14) (unlock_read_after)
(sys.gc::gc-write32 #x000031A8 #x824E0000) ; lwz r18, 0x0000(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x000031AC #x2C120002) ; cmpwi r18, 2
(sys.gc::gc-write32 #x000031B0 #x4082004C) ; bne done_snap (+76)
(sys.gc::gc-write32 #x000031B4 #x824E0004) ; lwz r18, 0x0004(r14) (dec_cnt)
(sys.gc::gc-write32 #x000031B8 #x2C120001) ; cmpwi r18, 1
(sys.gc::gc-write32 #x000031BC #x40820040) ; bne done_snap (+64)
(sys.gc::gc-write32 #x000031C0 #x824E0010) ; lwz r18, 0x0010(r14) (lock_read)
(sys.gc::gc-write32 #x000031C4 #x2C120000) ; cmpwi r18, 0
(sys.gc::gc-write32 #x000031C8 #x40820034) ; bne done_snap (+52)
(sys.gc::gc-write32 #x000031CC #x824E0018) ; lwz r18, 0x0018(r14) (unlock_read_before)
(sys.gc::gc-write32 #x000031D0 #x3E80DEAD) ; lis r20, 0xDEAD
(sys.gc::gc-write32 #x000031D4 #x6294BEEF) ; ori r20, r20, 0xBEEF
(sys.gc::gc-write32 #x000031D8 #x7C12A000) ; cmpw r18, r20
(sys.gc::gc-write32 #x000031DC #x40820020) ; bne done_snap (+32)
(sys.gc::gc-write32 #x000031E0 #x824E001C) ; lwz r18, 0x001C(r14) (unlock_read_after)
(sys.gc::gc-write32 #x000031E4 #x3E80CAFE) ; lis r20, 0xCAFE
(sys.gc::gc-write32 #x000031E8 #x62941234) ; ori r20, r20, 0x1234
(sys.gc::gc-write32 #x000031EC #x7C12A000) ; cmpw r18, r20
(sys.gc::gc-write32 #x000031F0 #x4082000C) ; bne done_snap (+12)
(sys.gc::gc-write32 #x000031F4 #x3A400001) ; li r18, 1 (all_match)
(sys.gc::gc-write32 #x000031F8 #x924E0020) ; stw r18, 0x0020(r14)
(sys.gc::gc-write32 #x000031FC #x824E0000) ; lwz r18, 0x0000(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x00003200 #x924E0024) ; stw r18, 0x0024(r14) (ipc_irq_cnt_snap)
(sys.gc::gc-write32 #x00003204 #x824E0004) ; lwz r18, 0x0004(r14) (dec_cnt)
(sys.gc::gc-write32 #x00003208 #x924E0028) ; stw r18, 0x0028(r14) (dec_cnt_snap)
(sys.gc::gc-write32 #x0000320C #x3E40B124) ; lis r18, 0xB124
(sys.gc::gc-write32 #x00003210 #x6252D00E) ; ori r18, r18, 0xD00E (0xB124D00E)
(sys.gc::gc-write32 #x00003214 #x924E002C) ; stw r18, 0x002C(r14) (done marker LAST)
(sys.gc::gc-write32 #x00003218 #x48000000) ; b . (done)

;; === Starlet boot0 reset vector (FFFF0000h) -> internal SRAM (0D400000h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x0D400000) ; jump to Starlet SRAM code

;; === Starlet ARM926EJ-S program in internal SRAM (0D400000h) ===
;; TX1: enables HW_MEM_PROT over 0x13F00000..0x13FFFFFF, arms HW_TIMER=0x1000/HW_ALARM=0x1001,
;;      replies 0x10006201 + Y1.
;; TX2: verifies 0x13F00000 uncorrupted (Starlet LE read of BE 0xDEADBEEF = 0xEFBEADDE),
;;      waits for real HW_ARMIRQFLAG.TIMER (bit 0), W1Cs it, disables HW_MEM_PROT,
;;      writes 0xCAFEBABE, replies 0x10006202 + Y1, and halts cleanly.
(starlet-sram-write32 #x0000 #xE59F00F8) ; LDR R0, =HW_BASE (0x0D800000)
(starlet-sram-write32 #x0004 #xE59F80F8) ; LDR R8, =ARM_STATS (0x10004100)
(starlet-sram-write32 #x0008 #xE59F50F8) ; LDR R5, =MEM_DDR_BASE (0x0D8B4200)
(starlet-sram-write32 #x000C #xE59F60F8) ; LDR R6, =MEM2_SEC_PA (0x13F00000)
(starlet-sram-write32 #x0010 #xE3A01010) ; MOV R1, #0x10 (IY1)
(starlet-sram-write32 #x0014 #xE580100C) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x0018 #xE590100C) ; LDR R1, [R0, #0x00C] (poll X1)
(starlet-sram-write32 #x001C #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x0020 #x0AFFFFFC) ; BEQ poll_x1_tx1
(starlet-sram-write32 #x0024 #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x0028 #xE5883000) ; STR R3, [R8, #0x00] (arm_tx1_ppcmsg)
(starlet-sram-write32 #x002C #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x0030 #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x0034 #xE59F20D4) ; LDR R2, =MEM_PROT_RANGE (0x13FF13F0)
(starlet-sram-write32 #x0038 #xE585200C) ; STR R2, [R5, #0x0C] (HW_MEM_PROT_START/END)
(starlet-sram-write32 #x003C #xE59F20D0) ; LDR R2, =MEM_PROT_ON (0x00010055)
(starlet-sram-write32 #x0040 #xE5852008) ; STR R2, [R5, #0x08] (HW_MEM_PROT enable)
(starlet-sram-write32 #x0044 #xE5952008) ; LDR R2, [R5, #0x08] (readback)
(starlet-sram-write32 #x0048 #xE5882004) ; STR R2, [R8, #0x04] (arm_memprot_on)
(starlet-sram-write32 #x004C #xE59F20C4) ; LDR R2, =TMR_START (0x00001000)
(starlet-sram-write32 #x0050 #xE5802010) ; STR R2, [R0, #0x010] (HW_TIMER)
(starlet-sram-write32 #x0054 #xE59F20C0) ; LDR R2, =TMR_ALARM (0x00001001)
(starlet-sram-write32 #x0058 #xE5802014) ; STR R2, [R0, #0x014] (HW_ALARM)
(starlet-sram-write32 #x005C #xE59F70BC) ; LDR R7, =TX1_REPLY (0x10006201)
(starlet-sram-write32 #x0060 #xE5807008) ; STR R7, [R0, #0x008] (HW_IPC_ARMMSG)
(starlet-sram-write32 #x0064 #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x0068 #xE580200C) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x006C #xE590100C) ; LDR R1, [R0, #0x00C] (poll X1)
(starlet-sram-write32 #x0070 #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x0074 #x0AFFFFFC) ; BEQ poll_x1_tx2
(starlet-sram-write32 #x0078 #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x007C #xE5883008) ; STR R3, [R8, #0x08] (arm_tx2_ppcmsg)
(starlet-sram-write32 #x0080 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x0084 #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x0088 #xE5962000) ; LDR R2, [R6] (read 0x13F00000 LE)
(starlet-sram-write32 #x008C #xE588200C) ; STR R2, [R8, #0x0C] (arm_sec_check)
(starlet-sram-write32 #x0090 #xE5901038) ; LDR R1, [R0, #0x038] (HW_ARMIRQFLAG)
(starlet-sram-write32 #x0094 #xE3110001) ; TST R1, #1 (+hw-irq-timer+)
(starlet-sram-write32 #x0098 #x0AFFFFFC) ; BEQ poll_tmr
(starlet-sram-write32 #x009C #xE5881014) ; STR R1, [R8, #0x14] (arm_irq_flag)
(starlet-sram-write32 #x00A0 #xE5902010) ; LDR R2, [R0, #0x010] (HW_TIMER)
(starlet-sram-write32 #x00A4 #xE5882010) ; STR R2, [R8, #0x10] (arm_tmr_val)
(starlet-sram-write32 #x00A8 #xE3A01001) ; MOV R1, #1 (W1C timer IRQ)
(starlet-sram-write32 #x00AC #xE5801038) ; STR R1, [R0, #0x038] (HW_ARMIRQFLAG)
(starlet-sram-write32 #x00B0 #xE3A02000) ; MOV R2, #0
(starlet-sram-write32 #x00B4 #xE5852008) ; STR R2, [R5, #0x08] (HW_MEM_PROT disable)
(starlet-sram-write32 #x00B8 #xE5952008) ; LDR R2, [R5, #0x08] (readback)
(starlet-sram-write32 #x00BC #xE5882018) ; STR R2, [R8, #0x18] (arm_memprot_off)
(starlet-sram-write32 #x00C0 #xE59F205C) ; LDR R2, =DONE_MAGIC (0xCAFEBABE)
(starlet-sram-write32 #x00C4 #xE588201C) ; STR R2, [R8, #0x1C] (arm_done)
(starlet-sram-write32 #x00C8 #xE59F7058) ; LDR R7, =TX2_REPLY (0x10006202)
(starlet-sram-write32 #x00CC #xE5807008) ; STR R7, [R0, #0x008] (HW_IPC_ARMMSG)
(starlet-sram-write32 #x00D0 #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x00D4 #xE580200C) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x00D8 #xEAFFFFFE) ; B halt
(starlet-sram-write32 #x0100 #x0D800000) ; .word 0x0D800000 (HW_BASE)
(starlet-sram-write32 #x0104 #x10004100) ; .word 0x10004100 (ARM_STATS)
(starlet-sram-write32 #x0108 #x0D8B4200) ; .word 0x0D8B4200 (MEM_DDR_BASE)
(starlet-sram-write32 #x010C #x13F00000) ; .word 0x13F00000 (MEM2_SEC_PA)
(starlet-sram-write32 #x0110 #x13FF13F0) ; .word 0x13FF13F0 (MEM_PROT_RANGE)
(starlet-sram-write32 #x0114 #x00010055) ; .word 0x00010055 (MEM_PROT_ON)
(starlet-sram-write32 #x0118 #x00001000) ; .word 0x00001000 (TMR_START)
(starlet-sram-write32 #x011C #x00001001) ; .word 0x00001001 (TMR_ALARM)
(starlet-sram-write32 #x0120 #x10006201) ; .word 0x10006201 (TX1_REPLY)
(starlet-sram-write32 #x0124 #xCAFEBABE) ; .word 0xCAFEBABE (DONE_MAGIC)
(starlet-sram-write32 #x0128 #x10006202) ; .word 0x10006202 (TX2_REPLY)

;; Bounded coupled dual-CPU execution until Broadway writes MEM2 done marker 0xB124D00E.
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 600)
                   (/= (sys.gc::gc-read32 #x1000402C) #xB124D00E))
        do (starlet-step-dual 1 4)
           (setq steps (+ steps 1))))

(format t "ipc: irq-cnt=~D tx1-armmsg=~8,'0X tx2-armmsg=~8,'0X arm-done=~8,'0X ppc-done=~8,'0X~%"
        (sys.gc::gc-read32 #x10004024)
        (sys.gc::gc-read32 #x1000400C)
        (sys.gc::gc-read32 #x10004014)
        (mem-read 32 #x1000411C :le)
        (sys.gc::gc-read32 #x1000402C))
(format t "dec: cnt=~D match=~D~%"
        (sys.gc::gc-read32 #x10004028)
        (sys.gc::gc-read32 #x10004020))
(format t "mem-prot: on=~8,'0X off=~8,'0X lock-read=~8,'0X arm-sec=~8,'0X~%"
        (mem-read 32 #x10004104 :le)
        (mem-read 32 #x10004118 :le)
        (sys.gc::gc-read32 #x10004010)
        (mem-read 32 #x1000410C :le))
(format t "starlet-tmr: val=~8,'0X irq-flag=~8,'0X~%"
        (mem-read 32 #x10004110 :le)
        (mem-read 32 #x10004114 :le))
(format t "mem-sync: unlock-before=~8,'0X unlock-after=~8,'0X phys=~8,'0X~%"
        (sys.gc::gc-read32 #x10004018)
        (sys.gc::gc-read32 #x1000401C)
        (sys.gc::gc-read32 #x13F00000))
(format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
(format t "lle-batch124: done~%")
