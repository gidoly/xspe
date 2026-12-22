;;;; starlet_lle_batch99.lisp - Wii LLE Batch 99: Coupled live Starlet + Broadway
;;;; Hollywood HW_AIPPROT / HW_AHBPROT gating, HW_AI (0D006C00h), DSP mailbox / AID_START (0C005000h),
;;;; HW_EXI (0D006800h), HW_SI (0D006400h), and HW_IPC handshake.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED against live Hollywood hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Release Broadway and configure BATs:
;;   IBAT0/DBAT0: 80000000h -> MEM1 00000000h (256 MiB)
;;   DBAT1:       90000000h -> MEM2 10000000h (256 MiB)
;;   DBAT2:       CD000000h -> Hollywood MMIO 0D000000h (16 MiB, CI/G)
;;   DBAT3:       CC000000h -> GC/DSP MMIO 0C000000h (16 MiB, CI/G)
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
        (aref (sys.gc::ppu-spr cpu) 542) #xCC0001FF  ; DBAT3U
        (aref (sys.gc::ppu-spr cpu) 543) #x0C00002A  ; DBAT3L
        (sys.gc::ppu-msr cpu) #x00000030             ; IR | DR
        (sys.gc::ppu-pc cpu)  #x80003100
        (aref (sys.gc::ppu-gpr cpu) 3) 0
        (aref (sys.gc::ppu-gpr cpu) 4) 0
        (aref (sys.gc::ppu-gpr cpu) 5) 0
        (aref (sys.gc::ppu-gpr cpu) 6) 0
        (aref (sys.gc::ppu-gpr cpu) 7) 0))

;; === Broadway PPC32 program at 80003100h (PA 00003100h) ===
(sys.gc::gc-write32 #x00003100 #x3D409001) ; lis r10, 0x9001 (IPC_REQ 90010000h)
(sys.gc::gc-write32 #x00003104 #x3D60CD80) ; lis r11, 0xCD80 (HW_IPC CD800000h)
(sys.gc::gc-write32 #x00003108 #x3D80CD00) ; lis r12, 0xCD00 (Hollywood mirror CD000000h)
(sys.gc::gc-write32 #x0000310C #x3D00CC00) ; lis r8,  0xCC00 (GC/DSP MMIO CC000000h)
(sys.gc::gc-write32 #x00003110 #x39200001) ; li r9, 1 (AIPPROT_AI_DSP_EXI_SI_REQ)
(sys.gc::gc-write32 #x00003114 #x912A0000) ; stw r9, 0(r10)
(sys.gc::gc-write32 #x00003118 #x3D201001) ; lis r9, 0x1001
(sys.gc::gc-write32 #x0000311C #x912B0000) ; stw r9, 0(r11) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003120 #x39200011) ; li r9, 0x11 (IY1 | X1)
(sys.gc::gc-write32 #x00003124 #x912B0004) ; stw r9, 4(r11) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003128 #x812B0004) ; lwz r9, 4(r11) (poll Y1)
(sys.gc::gc-write32 #x0000312C #x71290004) ; andi. r9, r9, 4
(sys.gc::gc-write32 #x00003130 #x4182FFF8) ; beq poll_y1
(sys.gc::gc-write32 #x00003134 #x39201234) ; li r9, 0x1234
(sys.gc::gc-write32 #x00003138 #xB1285000) ; sth r9, 0x5000(r8) (DSP CPU->DSP mbox hi)
(sys.gc::gc-write32 #x0000313C #x39205678) ; li r9, 0x5678
(sys.gc::gc-write32 #x00003140 #xB1285002) ; sth r9, 0x5002(r8) (DSP CPU->DSP mbox lo)
(sys.gc::gc-write32 #x00003144 #x39201002) ; li r9, 0x1002
(sys.gc::gc-write32 #x00003148 #xB1285030) ; sth r9, 0x5030(r8) (DSP AID_START hi)
(sys.gc::gc-write32 #x0000314C #x39200000) ; li r9, 0
(sys.gc::gc-write32 #x00003150 #xB1285032) ; sth r9, 0x5032(r8) (DSP AID_START lo)
(sys.gc::gc-write32 #x00003154 #x806C6C04) ; lwz r3, 0x6C04(r12) (AI AIVR -> 00005A5Ah)
(sys.gc::gc-write32 #x00003158 #x80885000) ; lwz r4, 0x5000(r8) (DSP mbox -> 12345678h)
(sys.gc::gc-write32 #x0000315C #x80AC6814) ; lwz r5, 0x6814(r12) (EXI1_CSR -> 00000400h)
(sys.gc::gc-write32 #x00003160 #x80CC6430) ; lwz r6, 0x6430(r12) (SI SIPOLL -> 00F701F0h)
(sys.gc::gc-write32 #x00003164 #x80EA0104) ; lwz r7, 0x0104(r10) (IPC_REPLY+4 -> BEBAFECAh)
(sys.gc::gc-write32 #x00003168 #x48000000) ; b .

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
(mem-write 32 (+ #x10008000 (ash #x0D0 2)) #x0D000C12 :le) ; HW mirror MMIO (SI/EXI/AI)
(mem-write 32 (+ #x10008000 (ash #x0D8 2)) #x0D800C12 :le) ; HW_IPC / HW_AIPPROT / HW_AHBPROT / HW_ARMIRQ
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
(mem-write 32 #x10000058 #xE59F1020 :le) ; LDR R1, =0x40000000 (HW_IRQ_IPC)
(mem-write 32 #x1000005C #xE580103C :le) ; STR R1, [R0, #0x03C] (HW_ARMIRQMASK)
(mem-write 32 #x10000060 #xE321F053 :le) ; MSR CPSR_c, #0x53 (SVC, I=0, F=1)
(mem-write 32 #x10000064 #xEAFFFFFE :le) ; B . (wait for HW_IPC IX1 IRQ)
(mem-write 32 #x10000068 #x0D800000 :le) ; .word 0x0D800000 (HW_BASE)
(mem-write 32 #x1000006C #x00001000 :le) ; .word 0x00001000 (BOOT0_DIS)
(mem-write 32 #x10000070 #x10008000 :le) ; .word 0x10008000 (L1_TABLE)
(mem-write 32 #x10000074 #x00002001 :le) ; .word 0x00002001 (SCTLR)
(mem-write 32 #x10000078 #x10004000 :le) ; .word 0x10004000 (SP_IRQ)
(mem-write 32 #x1000007C #x10004100 :le) ; .word 0x10004100 (SP_SVC)
(mem-write 32 #x10000080 #x40000000 :le) ; .word 0x40000000 (IRQ_MASK)

;; === Starlet IRQ_HANDLER (10000100h) ===
(mem-write 32 #x10000100 #xE59F00CC :le) ; LDR R0, =HW_BASE (0D800000h)
(mem-write 32 #x10000104 #xE59F10CC :le) ; LDR R1, =IRQ_STATS (10010200h)
(mem-write 32 #x10000108 #xE5912000 :le) ; LDR R2, [R1, #0] (irq_count)
(mem-write 32 #x1000010C #xE2822001 :le) ; ADD R2, R2, #1
(mem-write 32 #x10000110 #xE5812000 :le) ; STR R2, [R1, #0]
(mem-write 32 #x10000114 #xE5902038 :le) ; LDR R2, [R0, #0x038] (HW_ARMIRQFLAG)
(mem-write 32 #x10000118 #xE5812004 :le) ; STR R2, [R1, #4] (ipc_irq_flag)
(mem-write 32 #x1000011C #xE3A02011 :le) ; MOV R2, #0x11 (IY1 | X1 W1C)
(mem-write 32 #x10000120 #xE580200C :le) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(mem-write 32 #x10000124 #xE59F20B0 :le) ; LDR R2, =0x40000000 (HW_IRQ_IPC)
(mem-write 32 #x10000128 #xE5802038 :le) ; STR R2, [R0, #0x038] (W1C HW_ARMIRQFLAG.IPC)
(mem-write 32 #x1000012C #xE3A02001 :le) ; MOV R2, #1
(mem-write 32 #x10000130 #xE5802070 :le) ; STR R2, [R0, #0x070] (HW_AIPPROT)
(mem-write 32 #x10000134 #xE5902070 :le) ; LDR R2, [R0, #0x070] (readback HW_AIPPROT)
(mem-write 32 #x10000138 #xE5812008 :le) ; STR R2, [R1, #0x08]
(mem-write 32 #x1000013C #xE59F209C :le) ; LDR R2, =0xFFFFFFFF (HW_AHBPROT all open)
(mem-write 32 #x10000140 #xE5802064 :le) ; STR R2, [R0, #0x064] (HW_AHBPROT)
(mem-write 32 #x10000144 #xE5902064 :le) ; LDR R2, [R0, #0x064] (readback HW_AHBPROT)
(mem-write 32 #x10000148 #xE581200C :le) ; STR R2, [R1, #0x0C]
(mem-write 32 #x1000014C #xE59F6090 :le) ; LDR R6, =0x0D006000 (Hollywood SI/EXI/AI mirror)
(mem-write 32 #x10000150 #xE3A02000 :le) ; MOV R2, #0
(mem-write 32 #x10000154 #xE5862800 :le) ; STR R2, [R6, #0x800] (EXI0_CSR=0)
(mem-write 32 #x10000158 #xE3A02C04 :le) ; MOV R2, #0x400 (EXTINTMASK)
(mem-write 32 #x1000015C #xE5862814 :le) ; STR R2, [R6, #0x814] (EXI1_CSR)
(mem-write 32 #x10000160 #xE5962800 :le) ; LDR R2, [R6, #0x800] (readback EXI0_CSR)
(mem-write 32 #x10000164 #xE5812010 :le) ; STR R2, [R1, #0x10]
(mem-write 32 #x10000168 #xE5962814 :le) ; LDR R2, [R6, #0x814] (readback EXI1_CSR)
(mem-write 32 #x1000016C #xE5812014 :le) ; STR R2, [R1, #0x14]
(mem-write 32 #x10000170 #xE59F2070 :le) ; LDR R2, =0x00F701F0 (SIPOLL)
(mem-write 32 #x10000174 #xE5862430 :le) ; STR R2, [R6, #0x430] (SIPOLL)
(mem-write 32 #x10000178 #xE5962430 :le) ; LDR R2, [R6, #0x430] (readback SIPOLL)
(mem-write 32 #x1000017C #xE5812018 :le) ; STR R2, [R1, #0x18]
(mem-write 32 #x10000180 #xE5962438 :le) ; LDR R2, [R6, #0x438] (SISR)
(mem-write 32 #x10000184 #xE581201C :le) ; STR R2, [R1, #0x1C]
(mem-write 32 #x10000188 #xE3A02022 :le) ; MOV R2, #0x22 (AISFR=48kHz | SCRESET)
(mem-write 32 #x1000018C #xE5862C00 :le) ; STR R2, [R6, #0xC00] (AICR)
(mem-write 32 #x10000190 #xE59F2054 :le) ; LDR R2, =0x00005A5A (AIVR)
(mem-write 32 #x10000194 #xE5862C04 :le) ; STR R2, [R6, #0xC04] (AIVR)
(mem-write 32 #x10000198 #xE5962C00 :le) ; LDR R2, [R6, #0xC00] (readback AICR)
(mem-write 32 #x1000019C #xE5812020 :le) ; STR R2, [R1, #0x20]
(mem-write 32 #x100001A0 #xE5962C04 :le) ; LDR R2, [R6, #0xC04] (readback AIVR)
(mem-write 32 #x100001A4 #xE5812024 :le) ; STR R2, [R1, #0x24]
(mem-write 32 #x100001A8 #xE5962C08 :le) ; LDR R2, [R6, #0xC08] (AISCNT)
(mem-write 32 #x100001AC #xE5812028 :le) ; STR R2, [R1, #0x28]
(mem-write 32 #x100001B0 #xE59FB038 :le) ; LDR R11, =IPC_REPLY (10010100h)
(mem-write 32 #x100001B4 #xE3A02000 :le) ; MOV R2, #0 (status OK)
(mem-write 32 #x100001B8 #xE58B2000 :le) ; STR R2, [R11, #0]
(mem-write 32 #x100001BC #xE59F2030 :le) ; LDR R2, =0xCAFEBABE
(mem-write 32 #x100001C0 #xE58B2004 :le) ; STR R2, [R11, #4]
(mem-write 32 #x100001C4 #xE580B008 :le) ; STR R11, [R0, #0x008] (HW_IPC_ARMMSG)
(mem-write 32 #x100001C8 #xE3A02014 :le) ; MOV R2, #0x14 (IY1 | Y1 W1S)
(mem-write 32 #x100001CC #xE580200C :le) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(mem-write 32 #x100001D0 #xE25EF004 :le) ; SUBS PC, LR, #4
(mem-write 32 #x100001D4 #x0D800000 :le) ; .word 0x0D800000 (HW_BASE)
(mem-write 32 #x100001D8 #x10010200 :le) ; .word 0x10010200 (IRQ_STATS)
(mem-write 32 #x100001DC #x40000000 :le) ; .word 0x40000000 (IRQ_IPC)
(mem-write 32 #x100001E0 #xFFFFFFFF :le) ; .word 0xFFFFFFFF (AHB_ALL)
(mem-write 32 #x100001E4 #x0D006000 :le) ; .word 0x0D006000 (HW_MIRROR)
(mem-write 32 #x100001E8 #x00F701F0 :le) ; .word 0x00F701F0 (SIPOLL_VAL)
(mem-write 32 #x100001EC #x00005A5A :le) ; .word 0x00005A5A (AIVR_VAL)
(mem-write 32 #x100001F0 #x10010100 :le) ; .word 0x10010100 (IPC_REPLY)
(mem-write 32 #x100001F4 #xCAFEBABE :le) ; .word 0xCAFEBABE (DONE_VAL)

;; Phase 1: Boot Starlet through INIT (enables MMU + HIVECS + GPIO LED + HW_TIMER watchdog + IPC IRQ).
(starlet-step 36)
;; Phase 2: Coupled dual-CPU execution:
;;   Broadway submits IPC req -> Starlet IRQ configures HW_AIPPROT / HW_AHBPROT,
;;   verifies HW_EXI / HW_SI / HW_AI registers, replies via IPC -> Broadway writes/reads
;;   DSP mailbox/AID_START (0C005000h) and Hollywood AI/EXI/SI (0D006xxx), halts.
(starlet-step-dual 180 6)

(let ((cpu sys.gc::*cpu*))
  (format t "broadway: r3=~8,'0X r4=~8,'0X r5=~8,'0X r6=~8,'0X r7=~8,'0X~%"
          (aref (sys.gc::ppu-gpr cpu) 3)
          (aref (sys.gc::ppu-gpr cpu) 4)
          (aref (sys.gc::ppu-gpr cpu) 5)
          (aref (sys.gc::ppu-gpr cpu) 6)
          (aref (sys.gc::ppu-gpr cpu) 7))
  (format t "starlet: irq-count=~D ipc-flag=~8,'0X sctlr=~8,'0X armirq=~8,'0X done=~8,'0X~%"
          (mem-read 32 #x10010200 :le)
          (mem-read 32 #x10010204 :le)
          (aref (arm-cp15 *starlet*) +cp15-control+)
          (sys.gc::hw-read32-raw #x038)
          (mem-read 32 #x10010104 :le))
  (format t "prot: aipprot=~8,'0X ahbprot=~8,'0X~%"
          (mem-read 32 #x10010208 :le)
          (mem-read 32 #x1001020C :le))
  (format t "hollywood: exi0=~8,'0X exi1=~8,'0X sipoll=~8,'0X sisr=~8,'0X aicr=~8,'0X aivr=~8,'0X aiscnt=~8,'0X aid=~8,'0X~%"
          (mem-read 32 #x10010210 :le)
          (mem-read 32 #x10010214 :le)
          (mem-read 32 #x10010218 :le)
          (mem-read 32 #x1001021C :le)
          (mem-read 32 #x10010220 :le)
          (mem-read 32 #x10010224 :le)
          (mem-read 32 #x10010228 :le)
          sys.gc::*aid-start*)
  (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*))
