;;;; starlet_lle_batch97.lisp - Wii LLE Batch 97: Coupled live Starlet + Broadway
;;;; Hollywood USB EHCI (0D040000h) + OHCI0 (0D050000h) + OHCI1 (0D060000h)
;;;; controller reset/init, port status W1C, IRQ masking/W1C, HW_IPC reply, and HW_AHBPROT USB gate.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED against live Hollywood hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Clear HW_AHBPROT EHCI/OHCI0/OHCI1 (bits 0..2) so Broadway direct reads return 0 before Starlet unlocks them.
(sys.gc::hw-write32-raw #x064 #xFFFFFFF8)

;; Release Broadway and configure BATs:
;;   IBAT0/DBAT0: 80000000h -> MEM1 00000000h (256 MiB)
;;   DBAT1:       90000000h -> MEM2 10000000h (256 MiB)
;;   DBAT2:       CD000000h -> Hollywood MMIO 0D000000h (16 MiB, CI/G)
(sys.gc::hw-write32-raw #x194 #xFFFFFFFF)
(sys.gc::hw-write32-raw #x004 #x00000010) ; HW_IPC_PPCCTRL.IY1 = 1
(sys.gc::hw-write32-raw #x034 sys.gc::+hw-irq-ipc+) ; HW_PPCIRQMASK = IPC
(let ((cpu sys.gc::*cpu*))
  (setf (aref (sys.gc::ppu-spr cpu) 528) #x80001FFF  ; IBAT0U
        (aref (sys.gc::ppu-spr cpu) 529) #x00000002  ; IBAT0L
        (aref (sys.gc::ppu-spr cpu) 536) #x80001FFF  ; DBAT0U
        (aref (sys.gc::ppu-spr cpu) 537) #x00000002  ; DBAT0L
        (aref (sys.gc::ppu-spr cpu) 538) #x90001FFF  ; DBAT1U
        (aref (sys.gc::ppu-spr cpu) 539) #x10000002  ; DBAT1L
        (aref (sys.gc::ppu-spr cpu) 540) #xCD0001FF  ; DBAT2U
        (aref (sys.gc::ppu-spr cpu) 541) #x0D00002A  ; DBAT2L
        (sys.gc::ppu-msr cpu) #x00000030             ; IR | DR
        (sys.gc::ppu-pc cpu)  #x80003100
        (aref (sys.gc::ppu-gpr cpu) 3) 0
        (aref (sys.gc::ppu-gpr cpu) 4) 0
        (aref (sys.gc::ppu-gpr cpu) 5) 0
        (aref (sys.gc::ppu-gpr cpu) 6) #xFFFFFFFF
        (aref (sys.gc::ppu-gpr cpu) 7) #xFFFFFFFF
        (aref (sys.gc::ppu-gpr cpu) 8) #xFFFFFFFF))

;; === Broadway PPC32 program at 80003100h (PA 00003100h) ===
(sys.gc::gc-write32 #x00003100 #x3D409001) ; lis r10, 0x9001 (IPC_REQ 90010000h)
(sys.gc::gc-write32 #x00003104 #x3D60CD80) ; lis r11, 0xCD80 (HW_IPC CD800000h)
(sys.gc::gc-write32 #x00003108 #x3D80CD04) ; lis r12, 0xCD04 (EHCI CD040000h)
(sys.gc::gc-write32 #x0000310C #x3DA0CD05) ; lis r13, 0xCD05 (OHCI0 CD050000h)
(sys.gc::gc-write32 #x00003110 #x3DC0CD06) ; lis r14, 0xCD06 (OHCI1 CD060000h)
(sys.gc::gc-write32 #x00003114 #x80CC0000) ; lwz r6, 0(r12) (EHCI CAPLENGTH gated -> 0)
(sys.gc::gc-write32 #x00003118 #x80ED0000) ; lwz r7, 0(r13) (OHCI0 HcRevision gated -> 0)
(sys.gc::gc-write32 #x0000311C #x810E0000) ; lwz r8, 0(r14) (OHCI1 HcRevision gated -> 0)
(sys.gc::gc-write32 #x00003120 #x39200001) ; li r9, 1 (USB_INIT_REQ)
(sys.gc::gc-write32 #x00003124 #x912A0000) ; stw r9, 0(r10)
(sys.gc::gc-write32 #x00003128 #x3D201001) ; lis r9, 0x1001
(sys.gc::gc-write32 #x0000312C #x912B0000) ; stw r9, 0(r11) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003130 #x39200011) ; li r9, 0x11 (IY1 | X1)
(sys.gc::gc-write32 #x00003134 #x912B0004) ; stw r9, 4(r11) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003138 #x812B0004) ; lwz r9, 4(r11) (poll Y1)
(sys.gc::gc-write32 #x0000313C #x71290004) ; andi. r9, r9, 4
(sys.gc::gc-write32 #x00003140 #x4182FFF8) ; beq poll_y1
(sys.gc::gc-write32 #x00003144 #x806C0000) ; lwz r3, 0(r12) (EHCI CAPLENGTH unlocked -> 01000010h)
(sys.gc::gc-write32 #x00003148 #x808D0000) ; lwz r4, 0(r13) (OHCI0 HcRevision unlocked -> 00000010h)
(sys.gc::gc-write32 #x0000314C #x80AE0000) ; lwz r5, 0(r14) (OHCI1 HcRevision unlocked -> 00000010h)
(sys.gc::gc-write32 #x00003150 #x48000000) ; b .

;; === Starlet high vector table (HIVECS FFFF0000h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x10000000) ; INIT
(starlet-sram-write32  #x18 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x38
(starlet-sram-write32  #x38 #x10000100) ; IRQ_HANDLER

;; === Clear IPC descriptor / reply / stats in MEM2 ===
(dotimes (i #x100)
  (mem-write 32 (+ #x10010000 (ash i 2)) 0 :le))

;; === Starlet L1 MMU page table at 10008000h (1 MiB identity sections, AP=11 RW, domain 0) ===
(dotimes (i 4096)
  (mem-write 32 (+ #x10008000 (ash i 2)) 0 :le))
(mem-write 32 (+ #x10008000 (ash #x0D0 2)) #x0D000C12 :le) ; HW mirror MMIO (EHCI/OHCI0/OHCI1)
(mem-write 32 (+ #x10008000 (ash #x0D8 2)) #x0D800C12 :le) ; HW_IPC / HW_GPIO / HW_TIMER / HW_AHBPROT
(mem-write 32 (+ #x10008000 (ash #x100 2)) #x10000C12 :le) ; MEM2 code/stack/IPC
(mem-write 32 (+ #x10008000 (ash #xFFF 2)) #xFFF00C12 :le) ; HIVECS Boot0/SRAM

;; === Starlet INIT (10000000h) ===
(mem-write 32 #x10000000 #xE59F0060 :le) ; LDR R0, =HW_BASE
(mem-write 32 #x10000004 #xE59F1060 :le) ; LDR R1, =0x00001000 (HW_BOOT0 disable)
(mem-write 32 #x10000008 #xE580118C :le) ; STR R1, [R0, #0x18C]
(mem-write 32 #x1000000C #xE59F105C :le) ; LDR R1, =L1_TABLE (10008000h)
(mem-write 32 #x10000010 #xEE021F10 :le) ; MCR p15, 0, R1, c2, c0, 0 (TTBR0)
(mem-write 32 #x10000014 #xE3A01001 :le) ; MOV R1, #1 (Domain 0 Client)
(mem-write 32 #x10000018 #xEE031F10 :le) ; MCR p15, 0, R1, c3, c0, 0 (DACR)
(mem-write 32 #x1000001C #xE59F1050 :le) ; LDR R1, =0x00002001 (HIVECS | MMU)
(mem-write 32 #x10000020 #xEE011F10 :le) ; MCR p15, 0, R1, c1, c0, 0 (SCTLR)
(mem-write 32 #x10000024 #xE321F0D2 :le) ; MSR CPSR_c, #0xD2 (IRQ, I=1, F=1)
(mem-write 32 #x10000028 #xE59FD048 :le) ; LDR SP, =SP_IRQ
(mem-write 32 #x1000002C #xE321F0D3 :le) ; MSR CPSR_c, #0xD3 (SVC, I=1, F=1)
(mem-write 32 #x10000030 #xE59FD044 :le) ; LDR SP, =SP_SVC
(mem-write 32 #x10000034 #xE3A01020 :le) ; MOV R1, #0x20 (disc slot LED pin)
(mem-write 32 #x10000038 #xE58010E4 :le) ; STR R1, [R0, #0x0E4] (HW_GPIO_DIR)
(mem-write 32 #x1000003C #xE58010E0 :le) ; STR R1, [R0, #0x0E0] (HW_GPIO_OUT)
(mem-write 32 #x10000040 #xE3A01000 :le) ; MOV R1, #0
(mem-write 32 #x10000044 #xE5801010 :le) ; STR R1, [R0, #0x010] (HW_TIMER)
(mem-write 32 #x10000048 #xE3A01801 :le) ; MOV R1, #0x00010000
(mem-write 32 #x1000004C #xE5801014 :le) ; STR R1, [R0, #0x014] (HW_ALARM watchdog)
(mem-write 32 #x10000050 #xE3A01010 :le) ; MOV R1, #0x10 (IY1)
(mem-write 32 #x10000054 #xE580100C :le) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(mem-write 32 #x10000058 #xE59F1020 :le) ; LDR R1, =0x40000070 (IPC | EHCI | OHCI0 | OHCI1)
(mem-write 32 #x1000005C #xE580103C :le) ; STR R1, [R0, #0x03C] (HW_ARMIRQMASK)
(mem-write 32 #x10000060 #xE321F053 :le) ; MSR CPSR_c, #0x53 (SVC, I=0, F=1)
(mem-write 32 #x10000064 #xEAFFFFFE :le) ; B . (wait for HW_IPC IX1 IRQ)
(mem-write 32 #x10000068 #x0D800000 :le) ; .word 0x0D800000 (HW_BASE)
(mem-write 32 #x1000006C #x00001000 :le) ; .word 0x00001000 (BOOT0_DIS)
(mem-write 32 #x10000070 #x10008000 :le) ; .word 0x10008000 (L1_TABLE)
(mem-write 32 #x10000074 #x00002001 :le) ; .word 0x00002001 (SCTLR)
(mem-write 32 #x10000078 #x10004000 :le) ; .word 0x10004000 (SP_IRQ)
(mem-write 32 #x1000007C #x10004100 :le) ; .word 0x10004100 (SP_SVC)
(mem-write 32 #x10000080 #x40000070 :le) ; .word 0x40000070 (IRQ_MASK)

;; === Starlet IRQ_HANDLER (10000100h) ===
(mem-write 32 #x10000100 #xE59F0104 :le) ; LDR R0, =HW_BASE (0D800000h)
(mem-write 32 #x10000104 #xE59F1104 :le) ; LDR R1, =IRQ_STATS (10010200h)
(mem-write 32 #x10000108 #xE5912000 :le) ; LDR R2, [R1, #0] (irq_count)
(mem-write 32 #x1000010C #xE2822001 :le) ; ADD R2, R2, #1
(mem-write 32 #x10000110 #xE5812000 :le) ; STR R2, [R1, #0]
(mem-write 32 #x10000114 #xE5902038 :le) ; LDR R2, [R0, #0x038] (HW_ARMIRQFLAG)
(mem-write 32 #x10000118 #xE5812004 :le) ; STR R2, [R1, #4] (ipc_irq_flag)
(mem-write 32 #x1000011C #xE3A02011 :le) ; MOV R2, #0x11 (IY1 | X1 W1C)
(mem-write 32 #x10000120 #xE580200C :le) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(mem-write 32 #x10000124 #xE59F20E8 :le) ; LDR R2, =0x40000000 (HW_IRQ_IPC)
(mem-write 32 #x10000128 #xE5802038 :le) ; STR R2, [R0, #0x038] (W1C HW_ARMIRQFLAG.IPC)
(mem-write 32 #x1000012C #xE59F60E4 :le) ; LDR R6, =EHCI_BASE (0D040000h)
(mem-write 32 #x10000130 #xE3A02002 :le) ; MOV R2, #2 (HCRESET)
(mem-write 32 #x10000134 #xE5862010 :le) ; STR R2, [R6, #0x10] (USBCMD reset)
(mem-write 32 #x10000138 #xE5962014 :le) ; LDR R2, [R6, #0x14] (USBSTS halted=00001000h)
(mem-write 32 #x1000013C #xE5812008 :le) ; STR R2, [R1, #8] (ehci_sts_halted)
(mem-write 32 #x10000140 #xE3A02001 :le) ; MOV R2, #1 (RS=1 / CONFIGFLAG / USBINT)
(mem-write 32 #x10000144 #xE5862050 :le) ; STR R2, [R6, #0x50] (CONFIGFLAG)
(mem-write 32 #x10000148 #xE5862018 :le) ; STR R2, [R6, #0x18] (USBINTR)
(mem-write 32 #x1000014C #xE5862010 :le) ; STR R2, [R6, #0x10] (USBCMD RS=1)
(mem-write 32 #x10000150 #xE5962014 :le) ; LDR R2, [R6, #0x14] (USBSTS running=00000000h)
(mem-write 32 #x10000154 #xE581200C :le) ; STR R2, [R1, #12] (ehci_sts_run)
(mem-write 32 #x10000158 #xE59F20C4 :le) ; LDR R2, =0x00001102 (PP | PR | CSC)
(mem-write 32 #x1000015C #xE5862054 :le) ; STR R2, [R6, #0x54] (PORTSC[0] set)
(mem-write 32 #x10000160 #xE5862054 :le) ; STR R2, [R6, #0x54] (PORTSC[0] W1C CSC)
(mem-write 32 #x10000164 #xE5962054 :le) ; LDR R2, [R6, #0x54] (PORTSC[0] after=00001100h)
(mem-write 32 #x10000168 #xE5812010 :le) ; STR R2, [R1, #16] (ehci_portsc)
(mem-write 32 #x1000016C #xE59F60A8 :le) ; LDR R6, =OHCI0_BASE (0D050000h)
(mem-write 32 #x10000170 #xE3A02001 :le) ; MOV R2, #1 (HCR)
(mem-write 32 #x10000174 #xE5862008 :le) ; STR R2, [R6, #0x08] (OHCI0 HCR reset)
(mem-write 32 #x10000178 #xE59F20A8 :le) ; LDR R2, =0x10040000 (OHCI0 HCCA)
(mem-write 32 #x1000017C #xE5862018 :le) ; STR R2, [R6, #0x18] (OHCI0 HcHCCA)
(mem-write 32 #x10000180 #xE3A02080 :le) ; MOV R2, #0x80 (USBOPERATIONAL)
(mem-write 32 #x10000184 #xE5862004 :le) ; STR R2, [R6, #0x04] (OHCI0 HcControl)
(mem-write 32 #x10000188 #xE59F20A0 :le) ; LDR R2, =0x80000040 (MIE | RHSC)
(mem-write 32 #x1000018C #xE5862010 :le) ; STR R2, [R6, #0x10] (OHCI0 HcInterruptEnable)
(mem-write 32 #x10000190 #xE59F209C :le) ; LDR R2, =0x00010101 (CSC | PPS | CCS)
(mem-write 32 #x10000194 #xE5862054 :le) ; STR R2, [R6, #0x54] (OHCI0 HcRhPortStatus[0] set)
(mem-write 32 #x10000198 #xE5862054 :le) ; STR R2, [R6, #0x54] (OHCI0 HcRhPortStatus[0] W1C CSC)
(mem-write 32 #x1000019C #xE5962054 :le) ; LDR R2, [R6, #0x54] (OHCI0 portsc after=00000101h)
(mem-write 32 #x100001A0 #xE5812014 :le) ; STR R2, [R1, #20] (ohci0_portsc)
(mem-write 32 #x100001A4 #xE3A02040 :le) ; MOV R2, #0x40 (RHSC disable)
(mem-write 32 #x100001A8 #xE5862014 :le) ; STR R2, [R6, #0x14] (OHCI0 HcInterruptDisable)
(mem-write 32 #x100001AC #xE5962010 :le) ; LDR R2, [R6, #0x10] (OHCI0 HcInterruptEnable=80000000h)
(mem-write 32 #x100001B0 #xE5812018 :le) ; STR R2, [R1, #24] (ohci0_intena)
(mem-write 32 #x100001B4 #xE59F6064 :le) ; LDR R6, =OHCI1_BASE (0D060000h)
(mem-write 32 #x100001B8 #xE3A02001 :le) ; MOV R2, #1 (HCR)
(mem-write 32 #x100001BC #xE5862008 :le) ; STR R2, [R6, #0x08] (OHCI1 HCR reset)
(mem-write 32 #x100001C0 #xE59F2064 :le) ; LDR R2, =0x10041000 (OHCI1 HCCA)
(mem-write 32 #x100001C4 #xE5862018 :le) ; STR R2, [R6, #0x18] (OHCI1 HcHCCA)
(mem-write 32 #x100001C8 #xE3A02080 :le) ; MOV R2, #0x80 (USBOPERATIONAL)
(mem-write 32 #x100001CC #xE5862004 :le) ; STR R2, [R6, #0x04] (OHCI1 HcControl)
(mem-write 32 #x100001D0 #xE59F2058 :le) ; LDR R2, =0x80000040 (MIE | RHSC)
(mem-write 32 #x100001D4 #xE5862010 :le) ; STR R2, [R6, #0x10] (OHCI1 HcInterruptEnable)
(mem-write 32 #x100001D8 #xE5962018 :le) ; LDR R2, [R6, #0x18] (OHCI1 HcHCCA readback)
(mem-write 32 #x100001DC #xE581201C :le) ; STR R2, [R1, #28] (ohci1_hcca)
(mem-write 32 #x100001E0 #xE59F2050 :le) ; LDR R2, =0xFFFFFFFF
(mem-write 32 #x100001E4 #xE5802064 :le) ; STR R2, [R0, #0x064] (HW_AHBPROT)
(mem-write 32 #x100001E8 #xE59FB04C :le) ; LDR R11, =IPC_REPLY (10010100h)
(mem-write 32 #x100001EC #xE3A02000 :le) ; MOV R2, #0 (status OK)
(mem-write 32 #x100001F0 #xE58B2000 :le) ; STR R2, [R11, #0]
(mem-write 32 #x100001F4 #xE59F2044 :le) ; LDR R2, =0xCAFEBABE
(mem-write 32 #x100001F8 #xE58B2004 :le) ; STR R2, [R11, #4]
(mem-write 32 #x100001FC #xE580B008 :le) ; STR R11, [R0, #0x008] (HW_IPC_ARMMSG)
(mem-write 32 #x10000200 #xE3A02014 :le) ; MOV R2, #0x14 (IY1 | Y1 W1S)
(mem-write 32 #x10000204 #xE580200C :le) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(mem-write 32 #x10000208 #xE25EF004 :le) ; SUBS PC, LR, #4
(mem-write 32 #x1000020C #x0D800000 :le) ; .word 0x0D800000 (HW_BASE)
(mem-write 32 #x10000210 #x10010200 :le) ; .word 0x10010200 (IRQ_STATS)
(mem-write 32 #x10000214 #x40000000 :le) ; .word 0x40000000 (IRQ_IPC)
(mem-write 32 #x10000218 #x0D040000 :le) ; .word 0x0D040000 (EHCI_BASE)
(mem-write 32 #x1000021C #x0D050000 :le) ; .word 0x0D050000 (OHCI0_BASE)
(mem-write 32 #x10000220 #x0D060000 :le) ; .word 0x0D060000 (OHCI1_BASE)
(mem-write 32 #x10000224 #x00001102 :le) ; .word 0x00001102 (PORTSC_SET)
(mem-write 32 #x10000228 #x10040000 :le) ; .word 0x10040000 (HCCA0)
(mem-write 32 #x1000022C #x10041000 :le) ; .word 0x10041000 (HCCA1)
(mem-write 32 #x10000230 #x80000040 :le) ; .word 0x80000040 (OHCI_IE)
(mem-write 32 #x10000234 #x00010101 :le) ; .word 0x00010101 (OHCI_PS_SET)
(mem-write 32 #x10000238 #xFFFFFFFF :le) ; .word 0xFFFFFFFF (AHB_ALL)
(mem-write 32 #x1000023C #x10010100 :le) ; .word 0x10010100 (IPC_REPLY)
(mem-write 32 #x10000240 #xCAFEBABE :le) ; .word 0xCAFEBABE (DONE)

;; Phase 1: Boot Starlet through INIT (enables MMU + HIVECS + GPIO LED + HW_TIMER watchdog + IPC/USB IRQs).
(starlet-step 36)
;; Phase 2: Coupled dual-CPU execution:
;;   Broadway checks gated EHCI/OHCI0/OHCI1=0 -> submits IPC req -> Starlet IRQ resets/inits
;;   EHCI + OHCI0 + OHCI1, tests port W1C & HcInterruptDisable, unlocks HW_AHBPROT, replies via IPC
;;   -> Broadway reads unlocked EHCI CAPLENGTH (01000010h), OHCI0/OHCI1 HcRevision (00000010h).
(starlet-step-dual 140 6)

;; Phase 3: Inject EHCI/OHCI0/OHCI1 IRQ events and verify level assertion + W1C clearing.
(let ((irq-asserted 0)
      (irq-cleared 0)
      (ppc-cleared 0))
  (declare (type u32 irq-asserted irq-cleared ppc-cleared))
  (setq sys.gc::*hw-ehci-sts* #x00000001)
  (sys.gc::hw-ehci-update-irq)
  (setf (aref sys.gc::*hw-ohci-intsts* 0) #x00000040
        (aref sys.gc::*hw-ohci-intsts* 1) #x00000040)
  (sys.gc::hw-write32-raw #x50010 #x80000040)
  (sys.gc::hw-write32-raw #x60010 #x80000040)
  (setq irq-asserted (logand (sys.gc::hw-read32-raw #x038) #x70))
  (sys.gc::hw-write32-raw #x40014 #x00000001)
  (sys.gc::hw-write32-raw #x5000C #x00000040)
  (sys.gc::hw-write32-raw #x6000C #x00000040)
  (setq irq-cleared (logand (sys.gc::hw-read32-raw #x038) #x70)
        ppc-cleared (logand (sys.gc::hw-read32-raw #x030) #x70))
  (let ((cpu sys.gc::*cpu*))
    (format t "broadway: r3=~8,'0X r4=~8,'0X r5=~8,'0X r6=~8,'0X r7=~8,'0X r8=~8,'0X~%"
            (aref (sys.gc::ppu-gpr cpu) 3)
            (aref (sys.gc::ppu-gpr cpu) 4)
            (aref (sys.gc::ppu-gpr cpu) 5)
            (aref (sys.gc::ppu-gpr cpu) 6)
            (aref (sys.gc::ppu-gpr cpu) 7)
            (aref (sys.gc::ppu-gpr cpu) 8))
    (format t "starlet: irq-count=~D ipc-flag=~8,'0X ehci-halt=~8,'0X ehci-run=~8,'0X ehci-ps=~8,'0X sctlr=~8,'0X~%"
            (mem-read 32 #x10010200 :le)
            (mem-read 32 #x10010204 :le)
            (mem-read 32 #x10010208 :le)
            (mem-read 32 #x1001020C :le)
            (mem-read 32 #x10010210 :le)
            (aref (arm-cp15 *starlet*) +cp15-control+))
    (format t "usb: oh0-ps=~8,'0X oh0-ie=~8,'0X oh1-hcca=~8,'0X irq-set=~8,'0X irq-clr=~8,'0X ppc-clr=~8,'0X~%"
            (mem-read 32 #x10010214 :le)
            (mem-read 32 #x10010218 :le)
            (mem-read 32 #x1001021C :le)
            irq-asserted
            irq-cleared
            ppc-cleared)
    (format t "periph: gpio-out=~8,'0X ahbprot=~8,'0X armirq=~8,'0X done=~8,'0X~%"
            (sys.gc::hw-read32-raw #x0E0)
            (sys.gc::hw-read32-raw #x064)
            (sys.gc::hw-read32-raw #x038)
            (mem-read 32 #x10010104 :le))
    (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
            *starlet-unmapped*
            sys.gc::*gc-unmapped*
            sys.gc::*io-unknown-count*)))
