;;;; starlet_lle_batch126.lisp - Wii LLE Batch 126: Coupled Live Broadway PPC32 +
;;;; Starlet ARM926EJ-S Dual-CPU LLE IOS Reload Handshake (Stage-1 SRAM ->
;;;; Stage-2 MEM2 -> Broadway IPC Reconnect).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Hold Broadway in reset until Starlet Boot0/SRAM locks HW_BOOT0, enables HW_MEM_PROT,
;; enables HW_IPC_ARMCTRL.IY1, and releases HW_RESETS.
(sys.gc::hw-write32-raw #x194 #xFFFFFFCF)

;; Clear MEM2 mailbox (10004000h) and pre-seed protected IOS MEM2 word at PA 13F00000h.
(dotimes (i 64)
  (sys.gc::gc-write32 (+ #x10004000 (ash i 2)) 0))
(sys.gc::gc-write32 #x13F00000 #xDEADBEEF)

;; Clear initial PI_INTSR causes and mask all PI IRQs before Broadway enables them.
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
(sys.gc::gc-write32 #x00000500 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000504 #x3D400C00) ; lis r10, 0x0C00 (GC MMIO PA)
(sys.gc::gc-write32 #x00000508 #x3D801000) ; lis r12, 0x1000 (MEM2 mailbox PA 10004000h)
(sys.gc::gc-write32 #x0000050C #x618C4000) ; ori r12, r12, 0x4000
(sys.gc::gc-write32 #x00000510 #x816A3000) ; lwz r11, 0x3000(r10) (PI_INTSR)
(sys.gc::gc-write32 #x00000514 #x71694000) ; andi. r9, r11, 0x4000 (PI +int-acr+)
(sys.gc::gc-write32 #x00000518 #x4182002C) ; beq done_irq
(sys.gc::gc-write32 #x0000051C #x3D400D00) ; lis r10, 0x0D00 (Hollywood MMIO PA)
(sys.gc::gc-write32 #x00000520 #x812A0008) ; lwz r9, 0x0008(r10) (HW_IPC_ARMMSG)
(sys.gc::gc-write32 #x00000524 #x912C0004) ; stw r9, 0x04(r12) (last_armmsg)
(sys.gc::gc-write32 #x00000528 #x39200016) ; li r9, 0x0016 (IY1|Y1_W1C|Y2_W1C)
(sys.gc::gc-write32 #x0000052C #x912A0004) ; stw r9, 0x0004(r10) (ack HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00000530 #x3D204000) ; lis r9, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x00000534 #x912A0030) ; stw r9, 0x0030(r10) (W1C HW_PPCIRQFLAG.IPC)
(sys.gc::gc-write32 #x00000538 #x812C0000) ; lwz r9, 0x00(r12) (ipc_irq_cnt)
(sys.gc::gc-write32 #x0000053C #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000540 #x912C0000) ; stw r9, 0x00(r12)
(sys.gc::gc-write32 #x00000544 #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x00000548 #x4C000064) ; rfi

;; === Broadway PPC32 main routine at VA 0x80003100 (PA 0x00003100) ===
(sys.gc::gc-write32 #x00003100 #x3DC09000) ; lis r14, 0x9000 (MEM2 mailbox VA 90004000h)
(sys.gc::gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000
(sys.gc::gc-write32 #x00003108 #x3E00CC00) ; lis r16, 0xCC00 (GC MMIO VA via DBAT3)
(sys.gc::gc-write32 #x0000310C #x3E20CD00) ; lis r17, 0xCD00 (Hollywood MMIO VA via DBAT2)
(sys.gc::gc-write32 #x00003110 #x3EA093F0) ; lis r21, 0x93F0 (protected IOS MEM2 VA -> PA 13F00000h)
(sys.gc::gc-write32 #x00003114 #x3A404000) ; li r18, 0x4000 (PI +int-acr+)
(sys.gc::gc-write32 #x00003118 #x92503004) ; stw r18, 0x3004(r16) (PI_INTMR)
(sys.gc::gc-write32 #x0000311C #x3E404000) ; lis r18, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x00003120 #x92510034) ; stw r18, 0x0034(r17) (HW_PPCIRQMASK)
(sys.gc::gc-write32 #x00003124 #x3E401000) ; lis r18, 0x1000 (TX1 req)
(sys.gc::gc-write32 #x00003128 #x62526001) ; ori r18, r18, 0x6001
(sys.gc::gc-write32 #x0000312C #x92510000) ; stw r18, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003130 #x3A400011) ; li r18, 0x0011 (IY1 | X1)
(sys.gc::gc-write32 #x00003134 #x92510004) ; stw r18, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003138 #x824E0000) ; lwz r18, 0x00(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x0000313C #x2C120001) ; cmpwi r18, 1
(sys.gc::gc-write32 #x00003140 #x4082FFF8) ; bne wait_tx1
(sys.gc::gc-write32 #x00003144 #x824E0004) ; lwz r18, 0x04(r14) (last_armmsg)
(sys.gc::gc-write32 #x00003148 #x924E0008) ; stw r18, 0x08(r14) (msg1)
(sys.gc::gc-write32 #x0000314C #x3E801000) ; lis r20, 0x1000 (expected TX1 ack)
(sys.gc::gc-write32 #x00003150 #x62946101) ; ori r20, r20, 0x6101
(sys.gc::gc-write32 #x00003154 #x7C12A000) ; cmpw r18, r20
(sys.gc::gc-write32 #x00003158 #x408200D8) ; bne fail
(sys.gc::gc-write32 #x0000315C #x824E0050) ; lwz r18, 0x50(r14) (arm_ver1 BE)
(sys.gc::gc-write32 #x00003160 #x924E000C) ; stw r18, 0x0C(r14) (ppc_ver1)
(sys.gc::gc-write32 #x00003164 #x3E800024) ; lis r20, 0x0024 (expected IOS36 v1.0)
(sys.gc::gc-write32 #x00003168 #x62940100) ; ori r20, r20, 0x0100
(sys.gc::gc-write32 #x0000316C #x7C12A000) ; cmpw r18, r20
(sys.gc::gc-write32 #x00003170 #x408200C0) ; bne fail
(sys.gc::gc-write32 #x00003174 #x3E401000) ; lis r18, 0x1000 (TX2 reload req)
(sys.gc::gc-write32 #x00003178 #x62526002) ; ori r18, r18, 0x6002
(sys.gc::gc-write32 #x0000317C #x92510000) ; stw r18, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003180 #x3A400011) ; li r18, 0x0011 (IY1 | X1)
(sys.gc::gc-write32 #x00003184 #x92510004) ; stw r18, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003188 #x824E0000) ; lwz r18, 0x00(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x0000318C #x2C120002) ; cmpwi r18, 2
(sys.gc::gc-write32 #x00003190 #x4082FFF8) ; bne wait_tx2
(sys.gc::gc-write32 #x00003194 #x824E0004) ; lwz r18, 0x04(r14) (last_armmsg)
(sys.gc::gc-write32 #x00003198 #x924E0010) ; stw r18, 0x10(r14) (msg2)
(sys.gc::gc-write32 #x0000319C #x3E801000) ; lis r20, 0x1000 (expected TX2 ack)
(sys.gc::gc-write32 #x000031A0 #x62946102) ; ori r20, r20, 0x6102
(sys.gc::gc-write32 #x000031A4 #x7C12A000) ; cmpw r18, r20
(sys.gc::gc-write32 #x000031A8 #x40820088) ; bne fail
(sys.gc::gc-write32 #x000031AC #x824E0054) ; lwz r18, 0x54(r14) (arm_ver2 BE)
(sys.gc::gc-write32 #x000031B0 #x924E0014) ; stw r18, 0x14(r14) (ppc_ver2)
(sys.gc::gc-write32 #x000031B4 #x3E80003A) ; lis r20, 0x003A (expected IOS58 v2.0)
(sys.gc::gc-write32 #x000031B8 #x62940200) ; ori r20, r20, 0x0200
(sys.gc::gc-write32 #x000031BC #x7C12A000) ; cmpw r18, r20
(sys.gc::gc-write32 #x000031C0 #x40820070) ; bne fail
(sys.gc::gc-write32 #x000031C4 #x82550000) ; lwz r18, 0x00(r21) (protected read -> 0)
(sys.gc::gc-write32 #x000031C8 #x924E003C) ; stw r18, 0x3C(r14) (lock_read)
(sys.gc::gc-write32 #x000031CC #x2C120000) ; cmpwi r18, 0
(sys.gc::gc-write32 #x000031D0 #x40820060) ; bne fail
(sys.gc::gc-write32 #x000031D4 #x3E401000) ; lis r18, 0x1000 (TX3 ping)
(sys.gc::gc-write32 #x000031D8 #x62526003) ; ori r18, r18, 0x6003
(sys.gc::gc-write32 #x000031DC #x92510000) ; stw r18, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x000031E0 #x3A400011) ; li r18, 0x0011 (IY1 | X1)
(sys.gc::gc-write32 #x000031E4 #x92510004) ; stw r18, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x000031E8 #x824E0000) ; lwz r18, 0x00(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x000031EC #x2C120003) ; cmpwi r18, 3
(sys.gc::gc-write32 #x000031F0 #x4082FFF8) ; bne wait_tx3
(sys.gc::gc-write32 #x000031F4 #x824E0004) ; lwz r18, 0x04(r14) (last_armmsg)
(sys.gc::gc-write32 #x000031F8 #x924E0018) ; stw r18, 0x18(r14) (msg3)
(sys.gc::gc-write32 #x000031FC #x3E801000) ; lis r20, 0x1000 (expected TX3 ack)
(sys.gc::gc-write32 #x00003200 #x62946103) ; ori r20, r20, 0x6103
(sys.gc::gc-write32 #x00003204 #x7C12A000) ; cmpw r18, r20
(sys.gc::gc-write32 #x00003208 #x40820028) ; bne fail
(sys.gc::gc-write32 #x0000320C #x824E0000) ; lwz r18, 0x00(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x00003210 #x2C120003) ; cmpwi r18, 3
(sys.gc::gc-write32 #x00003214 #x4082001C) ; bne fail
(sys.gc::gc-write32 #x00003218 #x3A400001) ; li r18, 1 (match)
(sys.gc::gc-write32 #x0000321C #x924E0040) ; stw r18, 0x40(r14) (match)
(sys.gc::gc-write32 #x00003220 #x3E40B126) ; lis r18, 0xB126 (done marker)
(sys.gc::gc-write32 #x00003224 #x6252D00E) ; ori r18, r18, 0xD00E
(sys.gc::gc-write32 #x00003228 #x924E0048) ; stw r18, 0x48(r14) (done marker LAST)
(sys.gc::gc-write32 #x0000322C #x48000000) ; b . (done)
(sys.gc::gc-write32 #x00003230 #x3A400000) ; li r18, 0 (match fail)
(sys.gc::gc-write32 #x00003234 #x924E0040) ; stw r18, 0x40(r14)
(sys.gc::gc-write32 #x00003238 #x3E40B126) ; lis r18, 0xB126 (fail marker)
(sys.gc::gc-write32 #x0000323C #x6252FA11) ; ori r18, r18, 0xFA11
(sys.gc::gc-write32 #x00003240 #x924E0048) ; stw r18, 0x48(r14)
(sys.gc::gc-write32 #x00003244 #x48000000) ; b . (fail)

;; === Starlet Boot0 reset vector (FFFF0000h) -> Stage-1 internal SRAM (0D400000h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x0D400000) ; jump to Stage-1 Starlet SRAM code

;; === Stage-1 Starlet ARM926EJ-S in internal SRAM (0D400000h) ===
(starlet-sram-write32 #x0000 #xE59F00D0) ; LDR R0, =0x0D800000
(starlet-sram-write32 #x0004 #xE59F50D0) ; LDR R5, =0x0D8B4200
(starlet-sram-write32 #x0008 #xE59F60D0) ; LDR R6, =0x10004000
(starlet-sram-write32 #x000C #xE59F10D0) ; LDR R1, =0x00001000
(starlet-sram-write32 #x0010 #xE580118C) ; STR R1, [R0, #0x18C] (HW_BOOT0 lock)
(starlet-sram-write32 #x0014 #xE59F20CC) ; LDR R2, =0x13FF13F0
(starlet-sram-write32 #x0018 #xE585200C) ; STR R2, [R5, #0x0C] (HW_MEM_PROT_START/END)
(starlet-sram-write32 #x001C #xE59F20C8) ; LDR R2, =0x00010055
(starlet-sram-write32 #x0020 #xE5852008) ; STR R2, [R5, #0x08] (HW_MEM_PROT enable)
(starlet-sram-write32 #x0024 #xE3A01010) ; MOV R1, #0x10 (IY1)
(starlet-sram-write32 #x0028 #xE580100C) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x002C #xE59F20BC) ; LDR R2, =0xFFFFFFFF
(starlet-sram-write32 #x0030 #xE5802194) ; STR R2, [R0, #0x194] (HW_RESETS release Broadway)
(starlet-sram-write32 #x0034 #xE590100C) ; LDR R1, [R0, #0x00C] (poll X1 for TX1)
(starlet-sram-write32 #x0038 #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x003C #x0AFFFFFC) ; BEQ poll_tx1
(starlet-sram-write32 #x0040 #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x0044 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x0048 #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x004C #xE59F40A0) ; LDR R4, =0x10006001
(starlet-sram-write32 #x0050 #xE1530004) ; CMP R3, R4
(starlet-sram-write32 #x0054 #x1A00001E) ; BNE fail_s1
(starlet-sram-write32 #x0058 #xE59F20A0) ; LDR R2, =0x00240100 (IOS36 v1.0)
(starlet-sram-write32 #x005C #xE022C862) ; bswap IOS_VER1 -> BE (bswap 0)
(starlet-sram-write32 #x0060 #xE3CCC8FF) ; 
(starlet-sram-write32 #x0064 #xE1A02462) ; 
(starlet-sram-write32 #x0068 #xE022242C) ; 
(starlet-sram-write32 #x006C #xE5862050) ; STR R2, [R6, #0x50] (arm_ver1 BE)
(starlet-sram-write32 #x0070 #xE59F2080) ; LDR R2, =0x10006101
(starlet-sram-write32 #x0074 #xE5802008) ; STR R2, [R0, #0x008] (HW_IPC_ARMMSG)
(starlet-sram-write32 #x0078 #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x007C #xE580200C) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x0080 #xE590100C) ; LDR R1, [R0, #0x00C] (poll X1 for TX2)
(starlet-sram-write32 #x0084 #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x0088 #x0AFFFFFC) ; BEQ poll_tx2
(starlet-sram-write32 #x008C #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x0090 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x0094 #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x0098 #xE59F405C) ; LDR R4, =0x10006002
(starlet-sram-write32 #x009C #xE1530004) ; CMP R3, R4
(starlet-sram-write32 #x00A0 #x1A00000B) ; BNE fail_s1
(starlet-sram-write32 #x00A4 #xE3A02000) ; MOV R2, #0
(starlet-sram-write32 #x00A8 #xE5852008) ; STR R2, [R5, #0x08] (clear HW_MEM_PROT)
(starlet-sram-write32 #x00AC #xE59F2050) ; LDR R2, =0x10500001
(starlet-sram-write32 #x00B0 #xE022C862) ; bswap RELOAD_MARK -> BE (bswap 0)
(starlet-sram-write32 #x00B4 #xE3CCC8FF) ; 
(starlet-sram-write32 #x00B8 #xE1A02462) ; 
(starlet-sram-write32 #x00BC #xE022242C) ; 
(starlet-sram-write32 #x00C0 #xE5862058) ; STR R2, [R6, #0x58] (reload_marker BE)
(starlet-sram-write32 #x00C4 #xE59F203C) ; LDR R2, =0xFFFFFFFF
(starlet-sram-write32 #x00C8 #xE5802064) ; STR R2, [R0, #0x064] (HW_AHBPROT = FFFFFFFFh)
(starlet-sram-write32 #x00CC #xE59FB038) ; LDR R11, =0x13800000
(starlet-sram-write32 #x00D0 #xE12FFF1B) ; BX R11 (branch to Stage-2 IOS in MEM2)
(starlet-sram-write32 #x00D4 #xEAFFFFFE) ; B . (Stage-1 fail)
(starlet-sram-write32 #x00D8 #x0D800000) ; .word 0x0D800000 ; HW_BASE
(starlet-sram-write32 #x00DC #x0D8B4200) ; .word 0x0D8B4200 ; MEM_DDR_BASE
(starlet-sram-write32 #x00E0 #x10004000) ; .word 0x10004000 ; MBOX_BASE
(starlet-sram-write32 #x00E4 #x00001000) ; .word 0x00001000 ; BOOT0_LOCK
(starlet-sram-write32 #x00E8 #x13FF13F0) ; .word 0x13FF13F0 ; MEM_PROT_RANGE
(starlet-sram-write32 #x00EC #x00010055) ; .word 0x00010055 ; MEM_PROT_ON
(starlet-sram-write32 #x00F0 #xFFFFFFFF) ; .word 0xFFFFFFFF ; HW_RESETS_REL
(starlet-sram-write32 #x00F4 #x10006001) ; .word 0x10006001 ; TX1_REQ
(starlet-sram-write32 #x00F8 #x10006101) ; .word 0x10006101 ; TX1_ACK
(starlet-sram-write32 #x00FC #x10006002) ; .word 0x10006002 ; TX2_REQ
(starlet-sram-write32 #x0100 #x00240100) ; .word 0x00240100 ; IOS_VER1
(starlet-sram-write32 #x0104 #x10500001) ; .word 0x10500001 ; RELOAD_MARK
(starlet-sram-write32 #x0108 #xFFFFFFFF) ; .word 0xFFFFFFFF ; AHBPROT_OPEN
(starlet-sram-write32 #x010C #x13800000) ; .word 0x13800000 ; STAGE2_ENTRY

;; === Stage-2 Starlet ARM926EJ-S in MEM2 (13800000h) ===
(mem-write 32 #x13800000 #xE59F0080 :le) ; LDR R0, =0x0D800000
(mem-write 32 #x13800004 #xE59F5080 :le) ; LDR R5, =0x0D8B4200
(mem-write 32 #x13800008 #xE59F6080 :le) ; LDR R6, =0x10004000
(mem-write 32 #x1380000C #xE59F2080 :le) ; LDR R2, =0x13FF13F0
(mem-write 32 #x13800010 #xE585200C :le) ; STR R2, [R5, #0x0C] (HW_MEM_PROT_START/END)
(mem-write 32 #x13800014 #xE59F207C :le) ; LDR R2, =0x00010055
(mem-write 32 #x13800018 #xE5852008 :le) ; STR R2, [R5, #0x08] (HW_MEM_PROT enable)
(mem-write 32 #x1380001C #xE59F2078 :le) ; LDR R2, =0x003A0200 (IOS58 v2.0)
(mem-write 32 #x13800020 #xE022C862 :le) ; bswap IOS_VER2 -> BE (bswap 0)
(mem-write 32 #x13800024 #xE3CCC8FF :le) ; 
(mem-write 32 #x13800028 #xE1A02462 :le) ; 
(mem-write 32 #x1380002C #xE022242C :le) ; 
(mem-write 32 #x13800030 #xE5862054 :le) ; STR R2, [R6, #0x54] (arm_ver2 BE)
(mem-write 32 #x13800034 #xE59F2064 :le) ; LDR R2, =0x10006102
(mem-write 32 #x13800038 #xE5802008 :le) ; STR R2, [R0, #0x008] (HW_IPC_ARMMSG)
(mem-write 32 #x1380003C #xE3A02014 :le) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(mem-write 32 #x13800040 #xE580200C :le) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(mem-write 32 #x13800044 #xE590100C :le) ; LDR R1, [R0, #0x00C] (poll X1 for TX3)
(mem-write 32 #x13800048 #xE3110001 :le) ; TST R1, #1 (X1)
(mem-write 32 #x1380004C #x0AFFFFFC :le) ; BEQ poll_tx3
(mem-write 32 #x13800050 #xE5903000 :le) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(mem-write 32 #x13800054 #xE3A01011 :le) ; MOV R1, #0x11 (IY1 | X1_W1C)
(mem-write 32 #x13800058 #xE580100C :le) ; STR R1, [R0, #0x00C] (ack X1)
(mem-write 32 #x1380005C #xE59F4040 :le) ; LDR R4, =0x10006003
(mem-write 32 #x13800060 #xE1530004 :le) ; CMP R3, R4
(mem-write 32 #x13800064 #x1A000006 :le) ; BNE fail_s2
(mem-write 32 #x13800068 #xE59F2038 :le) ; LDR R2, =0x10006103
(mem-write 32 #x1380006C #xE5802008 :le) ; STR R2, [R0, #0x008] (HW_IPC_ARMMSG)
(mem-write 32 #x13800070 #xE3A02014 :le) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(mem-write 32 #x13800074 #xE580200C :le) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(mem-write 32 #x13800078 #xE59F202C :le) ; LDR R2, =0xCAFEBABE
(mem-write 32 #x1380007C #xE586205C :le) ; STR R2, [R6, #0x5C] (arm_done LE)
(mem-write 32 #x13800080 #xEAFFFFFE :le) ; B . (halt)
(mem-write 32 #x13800084 #xEAFFFFFE :le) ; B . (Stage-2 fail)
(mem-write 32 #x13800088 #x0D800000 :le) ; .word 0x0D800000 ; HW_BASE
(mem-write 32 #x1380008C #x0D8B4200 :le) ; .word 0x0D8B4200 ; MEM_DDR_BASE
(mem-write 32 #x13800090 #x10004000 :le) ; .word 0x10004000 ; MBOX_BASE
(mem-write 32 #x13800094 #x13FF13F0 :le) ; .word 0x13FF13F0 ; MEM_PROT_RANGE
(mem-write 32 #x13800098 #x00010055 :le) ; .word 0x00010055 ; MEM_PROT_ON
(mem-write 32 #x1380009C #x003A0200 :le) ; .word 0x003A0200 ; IOS_VER2
(mem-write 32 #x138000A0 #x10006102 :le) ; .word 0x10006102 ; TX2_ACK
(mem-write 32 #x138000A4 #x10006003 :le) ; .word 0x10006003 ; TX3_REQ
(mem-write 32 #x138000A8 #x10006103 :le) ; .word 0x10006103 ; TX3_ACK
(mem-write 32 #x138000AC #xCAFEBABE :le) ; .word 0xCAFEBABE ; ARM_DONE

(let ((rst-before (if (sys.gc::hw-ppc-in-reset-p) 1 0))
      (steps 0))
  (declare (type u32 rst-before steps))
  ;; Bounded coupled dual-CPU execution until Broadway writes MEM2 done marker 0xB126D00E.
  (loop while (and (< steps 800)
                   (/= (sys.gc::gc-read32 #x10004048) #xB126D00E))
        do (starlet-step-dual 1 4)
           (setq steps (+ steps 1)))
  (format t "ipc: irq-cnt=~D msg1=~8,'0X msg2=~8,'0X msg3=~8,'0X arm-done=~8,'0X ppc-done=~8,'0X match=~D~%"
          (sys.gc::gc-read32 #x10004000)
          (sys.gc::gc-read32 #x10004008)
          (sys.gc::gc-read32 #x10004010)
          (sys.gc::gc-read32 #x10004018)
          (mem-read 32 #x1000405C :le)
          (sys.gc::gc-read32 #x10004048)
          (sys.gc::gc-read32 #x10004040))
  (format t "ios-reload: rst-before=~D rst-after=~D marker=~8,'0X ver1=~8,'0X ver2=~8,'0X ahbprot=~8,'0X~%"
          rst-before
          (if (sys.gc::hw-ppc-in-reset-p) 1 0)
          (sys.gc::gc-read32 #x10004058)
          (sys.gc::gc-read32 #x1000400C)
          (sys.gc::gc-read32 #x10004014)
          (sys.gc::hw-read32-raw #x064))
  (format t "mem-prot: reg=~8,'0X range=~8,'0X lock-read=~8,'0X~%"
          (sys.gc::hw-read32-raw #xB4208)
          (sys.gc::hw-read32-raw #xB420C)
          (sys.gc::gc-read32 #x1000403C))
  (format t "mem-sync: arm-ver1=~8,'0X ppc-ver1=~8,'0X arm-ver2=~8,'0X ppc-ver2=~8,'0X~%"
          (sys.gc::gc-read32 #x10004050)
          (sys.gc::gc-read32 #x1000400C)
          (sys.gc::gc-read32 #x10004054)
          (sys.gc::gc-read32 #x10004014))
  (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*)
  (format t "lle-batch126: done~%"))
