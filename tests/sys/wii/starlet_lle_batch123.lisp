;;;; starlet_lle_batch123.lisp - Wii LLE Batch 123: Coupled Live Broadway PPC32 +
;;;; Starlet ARM926EJ-S Dual-CPU LLE HW_AHBPROT Privilege Escalation &
;;;; HW_DI / HW_GPIO / OHCI0 IPC Service.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Release Broadway, clear MEM2 mailbox/stats (10004000h-100041FFh), and pre-seed
;; non-zero DI_CMDBUF0 and OHCI0 HcControl values so locked reads returning 0 prove
;; active HW_AHBPROT gating.
(sys.gc::hw-write32-raw #x194 #xFFFFFFFF)
(dotimes (i 128)
  (sys.gc::gc-write32 (+ #x10004000 (ash i 2)) 0))
(sys.gc::hw-write32-raw #x6008 #x11223344)
(sys.gc::hw-write32-raw #x50004 #x000000C0)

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
;; Reads HW_IPC_ARMMSG, saves to MEM2 10004004h, acks HW_IPC_PPCCTRL (IY1|Y1_W1C|Y2_W1C),
;; W1Cs HW_PPCIRQFLAG.IPC, increments ipc_irq_cnt at MEM2 10004000h, and returns via rfi.
(sys.gc::gc-write32 #x00000500 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000504 #x3D400C00) ; lis r10, 0x0C00 (GC MMIO PA)
(sys.gc::gc-write32 #x00000508 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x0000050C #x618C4000) ; ori r12, r12, 0x4000 (MEM2 mailbox PA 10004000h)
(sys.gc::gc-write32 #x00000510 #x816A3000) ; lwz r11, 0x3000(r10) (PI_INTSR)
(sys.gc::gc-write32 #x00000514 #x71694000) ; andi. r9, r11, 0x4000 (PI +int-acr+)
(sys.gc::gc-write32 #x00000518 #x4182002C) ; beq done_irq
(sys.gc::gc-write32 #x0000051C #x3D400D00) ; lis r10, 0x0D00 (Hollywood MMIO PA)
(sys.gc::gc-write32 #x00000520 #x812A0008) ; lwz r9, 0x0008(r10) (HW_IPC_ARMMSG)
(sys.gc::gc-write32 #x00000524 #x912C0004) ; stw r9, 0x0004(r12) (save last_armmsg)
(sys.gc::gc-write32 #x00000528 #x39200016) ; li r9, 0x0016 (IY1|Y1_W1C|Y2_W1C)
(sys.gc::gc-write32 #x0000052C #x912A0004) ; stw r9, 0x0004(r10) (ack HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00000530 #x3D204000) ; lis r9, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x00000534 #x912A0030) ; stw r9, 0x0030(r10) (W1C HW_PPCIRQFLAG.IPC)
(sys.gc::gc-write32 #x00000538 #x812C0000) ; lwz r9, 0x0000(r12) (ipc_irq_cnt)
(sys.gc::gc-write32 #x0000053C #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000540 #x912C0000) ; stw r9, 0x0000(r12)
(sys.gc::gc-write32 #x00000544 #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x00000548 #x4C000064) ; rfi

;; === Broadway PPC32 main routine at VA 0x80003100 (PA 0x00003100) ===
;; TX1: sends 0x10006001 -> waits for 0x500 IRQ -> probes HW_DI & OHCI0 while AHBPROT=0.
;; TX2: sends 0x10006002 -> waits for 0x500 IRQ -> re-probes HW_DI & OHCI0 unlocked ->
;;      verifies all 6 probes -> stores ipc_irq_cnt & done marker 0xB123D00E LAST.
(sys.gc::gc-write32 #x00003100 #x3DC09000) ; lis r14, 0x9000
(sys.gc::gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000 (mailbox VA)
(sys.gc::gc-write32 #x00003108 #x3E00CC00) ; lis r16, 0xCC00 (GC MMIO VA)
(sys.gc::gc-write32 #x0000310C #x3E20CD00) ; lis r17, 0xCD00 (Hollywood MMIO VA)
(sys.gc::gc-write32 #x00003110 #x3E60CD05) ; lis r19, 0xCD05 (OHCI0 VA)
(sys.gc::gc-write32 #x00003114 #x3A404000) ; li r18, 0x4000 (PI +int-acr+)
(sys.gc::gc-write32 #x00003118 #x92503004) ; stw r18, 0x3004(r16) (PI_INTMR)
(sys.gc::gc-write32 #x0000311C #x3E404000) ; lis r18, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x00003120 #x92510034) ; stw r18, 0x0034(r17) (HW_PPCIRQMASK)
(sys.gc::gc-write32 #x00003124 #x3E401000) ; lis r18, 0x1000
(sys.gc::gc-write32 #x00003128 #x62526001) ; ori r18, r18, 0x6001 (TX1 lock req)
(sys.gc::gc-write32 #x0000312C #x92510000) ; stw r18, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003130 #x3A400011) ; li r18, 0x0011 (IY1 | X1)
(sys.gc::gc-write32 #x00003134 #x92510004) ; stw r18, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003138 #x824E0000) ; lwz r18, 0x0000(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x0000313C #x2C120001) ; cmpwi r18, 1
(sys.gc::gc-write32 #x00003140 #x4082FFF8) ; bne wait_tx1
(sys.gc::gc-write32 #x00003144 #x824E0004) ; lwz r18, 0x0004(r14) (last_armmsg)
(sys.gc::gc-write32 #x00003148 #x924E0008) ; stw r18, 0x0008(r14) (tx1_armmsg)
(sys.gc::gc-write32 #x0000314C #x82516008) ; lwz r18, 0x6008(r17) (DI_CMDBUF0 locked)
(sys.gc::gc-write32 #x00003150 #x924E000C) ; stw r18, 0x000C(r14) (lock_di_cmd0)
(sys.gc::gc-write32 #x00003154 #x82530000) ; lwz r18, 0x0000(r19) (OHCI0 HcRevision locked)
(sys.gc::gc-write32 #x00003158 #x924E0010) ; stw r18, 0x0010(r14) (lock_ohci0_rev)
(sys.gc::gc-write32 #x0000315C #x82530004) ; lwz r18, 0x0004(r19) (OHCI0 HcControl locked)
(sys.gc::gc-write32 #x00003160 #x924E0014) ; stw r18, 0x0014(r14) (lock_ohci0_ctrl)
(sys.gc::gc-write32 #x00003164 #x3E401000) ; lis r18, 0x1000
(sys.gc::gc-write32 #x00003168 #x62526002) ; ori r18, r18, 0x6002 (TX2 unlock req)
(sys.gc::gc-write32 #x0000316C #x92510000) ; stw r18, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003170 #x3A400011) ; li r18, 0x0011 (IY1 | X1)
(sys.gc::gc-write32 #x00003174 #x92510004) ; stw r18, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003178 #x824E0000) ; lwz r18, 0x0000(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x0000317C #x2C120002) ; cmpwi r18, 2
(sys.gc::gc-write32 #x00003180 #x4082FFF8) ; bne wait_tx2
(sys.gc::gc-write32 #x00003184 #x824E0004) ; lwz r18, 0x0004(r14) (last_armmsg)
(sys.gc::gc-write32 #x00003188 #x924E0018) ; stw r18, 0x0018(r14) (tx2_armmsg)
(sys.gc::gc-write32 #x0000318C #x82516008) ; lwz r18, 0x6008(r17) (DI_CMDBUF0 unlocked)
(sys.gc::gc-write32 #x00003190 #x924E001C) ; stw r18, 0x001C(r14) (unlock_di_cmd0)
(sys.gc::gc-write32 #x00003194 #x82530000) ; lwz r18, 0x0000(r19) (OHCI0 HcRevision unlocked)
(sys.gc::gc-write32 #x00003198 #x924E0020) ; stw r18, 0x0020(r14) (unlock_ohci0_rev)
(sys.gc::gc-write32 #x0000319C #x82530004) ; lwz r18, 0x0004(r19) (OHCI0 HcControl unlocked)
(sys.gc::gc-write32 #x000031A0 #x924E0024) ; stw r18, 0x0024(r14) (unlock_ohci0_ctrl)
(sys.gc::gc-write32 #x000031A4 #x824E000C) ; lwz r18, 0x000C(r14) (lock_di_cmd0)
(sys.gc::gc-write32 #x000031A8 #x2C120000) ; cmpwi r18, 0
(sys.gc::gc-write32 #x000031AC #x40820050) ; bne done_snap
(sys.gc::gc-write32 #x000031B0 #x824E0010) ; lwz r18, 0x0010(r14) (lock_ohci0_rev)
(sys.gc::gc-write32 #x000031B4 #x2C120000) ; cmpwi r18, 0
(sys.gc::gc-write32 #x000031B8 #x40820044) ; bne done_snap
(sys.gc::gc-write32 #x000031BC #x824E0014) ; lwz r18, 0x0014(r14) (lock_ohci0_ctrl)
(sys.gc::gc-write32 #x000031C0 #x2C120000) ; cmpwi r18, 0
(sys.gc::gc-write32 #x000031C4 #x40820038) ; bne done_snap
(sys.gc::gc-write32 #x000031C8 #x824E001C) ; lwz r18, 0x001C(r14) (unlock_di_cmd0)
(sys.gc::gc-write32 #x000031CC #x3E80A800) ; lis r20, 0xA800
(sys.gc::gc-write32 #x000031D0 #x62940123) ; ori r20, r20, 0x0123
(sys.gc::gc-write32 #x000031D4 #x7C12A000) ; cmpw r18, r20
(sys.gc::gc-write32 #x000031D8 #x40820024) ; bne done_snap
(sys.gc::gc-write32 #x000031DC #x824E0020) ; lwz r18, 0x0020(r14) (unlock_ohci0_rev)
(sys.gc::gc-write32 #x000031E0 #x2C120010) ; cmpwi r18, 0x10
(sys.gc::gc-write32 #x000031E4 #x40820018) ; bne done_snap
(sys.gc::gc-write32 #x000031E8 #x824E0024) ; lwz r18, 0x0024(r14) (unlock_ohci0_ctrl)
(sys.gc::gc-write32 #x000031EC #x2C120080) ; cmpwi r18, 0x80
(sys.gc::gc-write32 #x000031F0 #x4082000C) ; bne done_snap
(sys.gc::gc-write32 #x000031F4 #x3A400001) ; li r18, 1 (all probes matched)
(sys.gc::gc-write32 #x000031F8 #x924E0028) ; stw r18, 0x0028(r14) (tx_match)
(sys.gc::gc-write32 #x000031FC #x824E0000) ; lwz r18, 0x0000(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x00003200 #x924E002C) ; stw r18, 0x002C(r14) (ipc_irq_cnt_snap)
(sys.gc::gc-write32 #x00003204 #x3E40B123) ; lis r18, 0xB123
(sys.gc::gc-write32 #x00003208 #x6252D00E) ; ori r18, r18, 0xD00E
(sys.gc::gc-write32 #x0000320C #x924E0030) ; stw r18, 0x0030(r14) (done 0xB123D00E)
(sys.gc::gc-write32 #x00003210 #x48000000) ; b . (done)

;; === Starlet boot0 reset vector (FFFF0000h) -> internal SRAM (0D400000h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x0D400000) ; jump to Starlet SRAM code

;; === Starlet ARM926EJ-S program in internal SRAM (0D400000h) ===
;; TX1: polls HW_IPC_ARMCTRL.X1, reads 0x10006001, locks HW_AHBPROT=0, toggles
;;      HW_GPIO slot LED (0x0D8000E4/E0 = 0x20), replies 0x10006101 + Y1.
;; TX2: polls HW_IPC_ARMCTRL.X1, reads 0x10006002, restores HW_AHBPROT=0xFFFFFFFF,
;;      writes DI_CMDBUF0 (0x0D006008) = 0xA8000123 and OHCI0 HcControl (0x0D050004) = 0x80,
;;      writes 0xCAFEBABE, replies 0x10006102 + Y1, and halts cleanly.
(starlet-sram-write32 #x0000 #xE59F00D8) ; LDR R0, =0x0D800000
(starlet-sram-write32 #x0004 #xE59F80D8) ; LDR R8, =0x10004100
(starlet-sram-write32 #x0008 #xE3A01010) ; MOV R1, #0x10 (IY1)
(starlet-sram-write32 #x000C #xE580100C) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x0010 #xE590100C) ; LDR R1, [R0, #0x00C] (poll X1)
(starlet-sram-write32 #x0014 #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x0018 #x0AFFFFFC) ; BEQ poll_x1_tx1
(starlet-sram-write32 #x001C #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG = 0x10006001)
(starlet-sram-write32 #x0020 #xE5883000) ; STR R3, [R8, #0x00] (arm_tx1_ppcmsg)
(starlet-sram-write32 #x0024 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x0028 #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x002C #xE3A02000) ; MOV R2, #0
(starlet-sram-write32 #x0030 #xE5802064) ; STR R2, [R0, #0x064] (HW_AHBPROT = 0)
(starlet-sram-write32 #x0034 #xE5902064) ; LDR R2, [R0, #0x064] (readback HW_AHBPROT)
(starlet-sram-write32 #x0038 #xE5882004) ; STR R2, [R8, #0x04] (arm_tx1_ahbprot)
(starlet-sram-write32 #x003C #xE3A02020) ; MOV R2, #0x20 (slot LED pin)
(starlet-sram-write32 #x0040 #xE58020E4) ; STR R2, [R0, #0x0E4] (HW_GPIO_DIR)
(starlet-sram-write32 #x0044 #xE58020E0) ; STR R2, [R0, #0x0E0] (HW_GPIO_OUT)
(starlet-sram-write32 #x0048 #xE59020E4) ; LDR R2, [R0, #0x0E4] (readback HW_GPIO_DIR)
(starlet-sram-write32 #x004C #xE5882008) ; STR R2, [R8, #0x08] (arm_tx1_gpio_dir)
(starlet-sram-write32 #x0050 #xE59020E0) ; LDR R2, [R0, #0x0E0] (readback HW_GPIO_OUT)
(starlet-sram-write32 #x0054 #xE588200C) ; STR R2, [R8, #0x0C] (arm_tx1_gpio_out)
(starlet-sram-write32 #x0058 #xE59F7088) ; LDR R7, =0x10006101
(starlet-sram-write32 #x005C #xE5807008) ; STR R7, [R0, #0x008] (HW_IPC_ARMMSG)
(starlet-sram-write32 #x0060 #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x0064 #xE580200C) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x0068 #xE590100C) ; LDR R1, [R0, #0x00C] (poll X1)
(starlet-sram-write32 #x006C #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x0070 #x0AFFFFFC) ; BEQ poll_x1_tx2
(starlet-sram-write32 #x0074 #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG = 0x10006002)
(starlet-sram-write32 #x0078 #xE5883010) ; STR R3, [R8, #0x10] (arm_tx2_ppcmsg)
(starlet-sram-write32 #x007C #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x0080 #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x0084 #xE59F2060) ; LDR R2, =0xFFFFFFFF
(starlet-sram-write32 #x0088 #xE5802064) ; STR R2, [R0, #0x064] (HW_AHBPROT = 0xFFFFFFFF)
(starlet-sram-write32 #x008C #xE5902064) ; LDR R2, [R0, #0x064] (readback HW_AHBPROT)
(starlet-sram-write32 #x0090 #xE5882014) ; STR R2, [R8, #0x14] (arm_tx2_ahbprot)
(starlet-sram-write32 #x0094 #xE59F6054) ; LDR R6, =0x0D006000 (HW_DI)
(starlet-sram-write32 #x0098 #xE59F2054) ; LDR R2, =0xA8000123 (DI_MARKER)
(starlet-sram-write32 #x009C #xE5862008) ; STR R2, [R6, #0x08] (DI_CMDBUF0)
(starlet-sram-write32 #x00A0 #xE5962008) ; LDR R2, [R6, #0x08] (readback DI_CMDBUF0)
(starlet-sram-write32 #x00A4 #xE5882018) ; STR R2, [R8, #0x18] (arm_tx2_di_cmd0)
(starlet-sram-write32 #x00A8 #xE59F6048) ; LDR R6, =0x0D050000 (OHCI0)
(starlet-sram-write32 #x00AC #xE3A02080) ; MOV R2, #0x80 (USBOPERATIONAL)
(starlet-sram-write32 #x00B0 #xE5862004) ; STR R2, [R6, #0x04] (OHCI0 HcControl)
(starlet-sram-write32 #x00B4 #xE5962004) ; LDR R2, [R6, #0x04] (readback OHCI0 HcControl)
(starlet-sram-write32 #x00B8 #xE588201C) ; STR R2, [R8, #0x1C] (arm_tx2_ohci0_ctrl)
(starlet-sram-write32 #x00BC #xE59F2038) ; LDR R2, =0xCAFEBABE
(starlet-sram-write32 #x00C0 #xE5882020) ; STR R2, [R8, #0x20] (arm_done)
(starlet-sram-write32 #x00C4 #xE59F7034) ; LDR R7, =0x10006102
(starlet-sram-write32 #x00C8 #xE5807008) ; STR R7, [R0, #0x008] (HW_IPC_ARMMSG)
(starlet-sram-write32 #x00CC #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x00D0 #xE580200C) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x00D4 #xEAFFFFFE) ; B . (halt)
(starlet-sram-write32 #x00E0 #x0D800000) ; .word 0x0D800000 (HW_BASE)
(starlet-sram-write32 #x00E4 #x10004100) ; .word 0x10004100 (ARM_STATS)
(starlet-sram-write32 #x00E8 #x10006101) ; .word 0x10006101 (TX1_REPLY)
(starlet-sram-write32 #x00EC #xFFFFFFFF) ; .word 0xFFFFFFFF (AHB_ALL)
(starlet-sram-write32 #x00F0 #x0D006000) ; .word 0x0D006000 (HW_DI_BASE)
(starlet-sram-write32 #x00F4 #xA8000123) ; .word 0xA8000123 (DI_MARKER)
(starlet-sram-write32 #x00F8 #x0D050000) ; .word 0x0D050000 (OHCI0_BASE)
(starlet-sram-write32 #x00FC #xCAFEBABE) ; .word 0xCAFEBABE (DONE_MAGIC)
(starlet-sram-write32 #x0100 #x10006102) ; .word 0x10006102 (TX2_REPLY)

;; Bounded coupled dual-CPU execution until Broadway writes MEM2 done marker 0xB123D00E.
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 300)
                   (/= (sys.gc::gc-read32 #x10004030) #xB123D00E))
        do (starlet-step-dual 1 4)
           (setq steps (+ steps 1))))

(format t "ipc: irq-cnt=~D tx1-armmsg=~8,'0X tx2-armmsg=~8,'0X arm-done=~8,'0X ppc-done=~8,'0X~%"
        (sys.gc::gc-read32 #x1000402C)
        (sys.gc::gc-read32 #x10004008)
        (sys.gc::gc-read32 #x10004018)
        (mem-read 32 #x10004120 :le)
        (sys.gc::gc-read32 #x10004030))
(format t "ahbprot-locked: arm=~8,'0X di-cmd0=~8,'0X ohci0-rev=~8,'0X ohci0-ctrl=~8,'0X~%"
        (mem-read 32 #x10004104 :le)
        (sys.gc::gc-read32 #x1000400C)
        (sys.gc::gc-read32 #x10004010)
        (sys.gc::gc-read32 #x10004014))
(format t "ahbprot-unlocked: arm=~8,'0X di-cmd0=~8,'0X ohci0-rev=~8,'0X ohci0-ctrl=~8,'0X match=~D~%"
        (mem-read 32 #x10004114 :le)
        (sys.gc::gc-read32 #x1000401C)
        (sys.gc::gc-read32 #x10004020)
        (sys.gc::gc-read32 #x10004024)
        (sys.gc::gc-read32 #x10004028))
(format t "gpio: dir=~8,'0X out=~8,'0X~%"
        (mem-read 32 #x10004108 :le)
        (mem-read 32 #x1000410C :le))
(format t "mem-sync: arm-di=~8,'0X ppc-di=~8,'0X arm-ohci0=~8,'0X ppc-ohci0=~8,'0X~%"
        (mem-read 32 #x10004118 :le)
        (sys.gc::gc-read32 #x1000401C)
        (mem-read 32 #x1000411C :le)
        (sys.gc::gc-read32 #x10004024))
(format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
(format t "lle-batch123: done~%")
