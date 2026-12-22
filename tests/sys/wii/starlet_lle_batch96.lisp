;;;; starlet_lle_batch96.lisp - Wii LLE Batch 96: Coupled live Starlet + Broadway
;;;; DVD Interface (HW_DI 0D806000h) + HW_IPC + HW_GPIO LED + HW_TIMER watchdog + HW_AHBPROT DI gate.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED against live Hollywood hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Mount a synthetic 4 KiB Wii disc image with recognizable header words.
;; Offset 0x00 = 'RSBE' (52534245h), 0x04 = '01\0\0' (30310000h), 0x18 = Wii magic (5D1C9EA3h).
(let ((img (make-array #x1000 :element-type '(unsigned-byte 8) :initial-element 0)))
  (setf (aref img #x00) #x52 (aref img #x01) #x53 (aref img #x02) #x42 (aref img #x03) #x45
        (aref img #x04) #x30 (aref img #x05) #x31 (aref img #x06) #x00 (aref img #x07) #x00
        (aref img #x18) #x5D (aref img #x19) #x1C (aref img #x1A) #x9E (aref img #x1B) #xA3)
  (ref-host-file-put "starlet_batch96.wii" img)
  (setq *ref-host-args* '("starlet_batch96.wii")))
(let* ((name (stage-alloc 64))
       (nlen (host-arg 0 name 64))
       (h (host-file-open name (wrap 32 nlen))))
  (sys.gc::di-mount-handle h #x1000))

;; Clear HW_AHBPROT.DI (bit 16) so Broadway direct 0D806024h read is gated to 0 before Starlet unlocks it.
(sys.gc::hw-write32-raw #x064 #xFFFEFFFF)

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
        (aref (sys.gc::ppu-gpr cpu) 8) 0))

;; === Broadway PPC32 program at 80003100h (PA 00003100h) ===
(sys.gc::gc-write32 #x00003100 #x3D409001) ; lis r10, 0x9001 (IPC_REQ 90010000h)
(sys.gc::gc-write32 #x00003104 #x3D60CD80) ; lis r11, 0xCD80 (HW_IPC CD800000h)
(sys.gc::gc-write32 #x00003108 #x3D809003) ; lis r12, 0x9003 (DI_DST 90030000h)
(sys.gc::gc-write32 #x0000310C #x3DA0CD80) ; lis r13, 0xCD80
(sys.gc::gc-write32 #x00003110 #x61AD6000) ; ori r13, r13, 0x6000 (HW_DI CD806000h)
(sys.gc::gc-write32 #x00003114 #x80ED0024) ; lwz r7, 0x24(r13) (DICFG gated -> 00000000h)
(sys.gc::gc-write32 #x00003118 #x39000001) ; li r8, 1 (DI_READ_DISC_ID)
(sys.gc::gc-write32 #x0000311C #x910A0000) ; stw r8, 0(r10)
(sys.gc::gc-write32 #x00003120 #x3D001003) ; lis r8, 0x1003 (dst_pa 10030000h)
(sys.gc::gc-write32 #x00003124 #x910A0004) ; stw r8, 4(r10)
(sys.gc::gc-write32 #x00003128 #x39000020) ; li r8, 0x20 (len 32)
(sys.gc::gc-write32 #x0000312C #x910A0008) ; stw r8, 8(r10)
(sys.gc::gc-write32 #x00003130 #x3D001001) ; lis r8, 0x1001
(sys.gc::gc-write32 #x00003134 #x910B0000) ; stw r8, 0(r11) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003138 #x39000011) ; li r8, 0x11
(sys.gc::gc-write32 #x0000313C #x910B0004) ; stw r8, 4(r11) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003140 #x810B0004) ; lwz r8, 4(r11) (poll Y1)
(sys.gc::gc-write32 #x00003144 #x71080004) ; andi. r8, r8, 4
(sys.gc::gc-write32 #x00003148 #x4182FFF8) ; beq poll_y1
(sys.gc::gc-write32 #x0000314C #x806C0000) ; lwz r3, 0(r12) (disc ID 'RSBE' = 52534245h)
(sys.gc::gc-write32 #x00003150 #x808C0004) ; lwz r4, 4(r12) (word1 = 30310000h)
(sys.gc::gc-write32 #x00003154 #x80AC0018) ; lwz r5, 0x18(r12) (Wii magic = 5D1C9EA3h)
(sys.gc::gc-write32 #x00003158 #x80CA0100) ; lwz r6, 0x100(r10) (reply status = 0)
(sys.gc::gc-write32 #x0000315C #x810D0024) ; lwz r8, 0x24(r13) (DICFG allowed -> 00000001h)
(sys.gc::gc-write32 #x00003160 #x48000000) ; b .

;; === Starlet high vector table (HIVECS FFFF0000h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x10000000) ; INIT
(starlet-sram-write32  #x18 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x38
(starlet-sram-write32  #x38 #x10000100) ; IRQ_HANDLER

;; === Clear IPC descriptor / reply / stats / DI DMA staging in MEM2 ===
(dotimes (i #x100)
  (mem-write 32 (+ #x10010000 (ash i 2)) 0 :le))
(dotimes (i #x10)
  (mem-write 32 (+ #x10030000 (ash i 2)) 0 :le))

;; === Starlet L1 MMU page table at 10008000h (1 MiB identity sections, AP=11 RW, domain 0) ===
(dotimes (i 4096)
  (mem-write 32 (+ #x10008000 (ash i 2)) 0 :le))
(mem-write 32 (+ #x10008000 (ash #x0D0 2)) #x0D000C12 :le) ; HW mirror MMIO
(mem-write 32 (+ #x10008000 (ash #x0D8 2)) #x0D800C12 :le) ; HW_IPC / HW_DI / HW_GPIO / HW_TIMER MMIO
(mem-write 32 (+ #x10008000 (ash #x100 2)) #x10000C12 :le) ; MEM2 code/stack/IPC/DI DMA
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
(mem-write 32 #x10000058 #xE59F1020 :le) ; LDR R1, =0x40000004 (HW_IRQ_IPC | HW_IRQ_DI)
(mem-write 32 #x1000005C #xE580103C :le) ; STR R1, [R0, #0x03C] (HW_ARMIRQMASK)
(mem-write 32 #x10000060 #xE321F053 :le) ; MSR CPSR_c, #0x53 (SVC, I=0, F=1)
(mem-write 32 #x10000064 #xEAFFFFFE :le) ; B . (wait for HW_IPC IX1 IRQ)
(mem-write 32 #x10000068 #x0D800000 :le) ; .word 0x0D800000 (HW_BASE)
(mem-write 32 #x1000006C #x00001000 :le) ; .word 0x00001000 (BOOT0_DIS)
(mem-write 32 #x10000070 #x10008000 :le) ; .word 0x10008000 (L1_TABLE)
(mem-write 32 #x10000074 #x00002001 :le) ; .word 0x00002001 (SCTLR)
(mem-write 32 #x10000078 #x10004000 :le) ; .word 0x10004000 (SP_IRQ)
(mem-write 32 #x1000007C #x10004100 :le) ; .word 0x10004100 (SP_SVC)
(mem-write 32 #x10000080 #x40000004 :le) ; .word 0x40000004 (IRQ_MASK)

;; === Starlet IRQ_HANDLER (10000100h) ===
(mem-write 32 #x10000100 #xE59F00A8 :le) ; LDR R0, =HW_BASE
(mem-write 32 #x10000104 #xE59F10A8 :le) ; LDR R1, =IRQ_STATS (10010200h)
(mem-write 32 #x10000108 #xE5912000 :le) ; LDR R2, [R1, #0] (irq_count)
(mem-write 32 #x1000010C #xE2822001 :le) ; ADD R2, R2, #1
(mem-write 32 #x10000110 #xE5812000 :le) ; STR R2, [R1, #0]
(mem-write 32 #x10000114 #xE5902038 :le) ; LDR R2, [R0, #0x038] (HW_ARMIRQFLAG)
(mem-write 32 #x10000118 #xE5812004 :le) ; STR R2, [R1, #4] (ipc_irq_flag)
(mem-write 32 #x1000011C #xE3A02011 :le) ; MOV R2, #0x11 (IY1 | X1 W1C)
(mem-write 32 #x10000120 #xE580200C :le) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(mem-write 32 #x10000124 #xE59F208C :le) ; LDR R2, =0x40000000 (HW_IRQ_IPC)
(mem-write 32 #x10000128 #xE5802038 :le) ; STR R2, [R0, #0x038] (W1C HW_ARMIRQFLAG.IPC)
(mem-write 32 #x1000012C #xE59F6088 :le) ; LDR R6, =HW_DI_BASE (0D806000h)
(mem-write 32 #x10000130 #xE3A02008 :le) ; MOV R2, #0x08 (DISR.TCINTMASK)
(mem-write 32 #x10000134 #xE5862000 :le) ; STR R2, [R6, #0x00] (DISR)
(mem-write 32 #x10000138 #xE59F2080 :le) ; LDR R2, =0xA8000040 (READ_ID sub-40h)
(mem-write 32 #x1000013C #xE5862008 :le) ; STR R2, [R6, #0x08] (DICMDBUF0)
(mem-write 32 #x10000140 #xE3A02000 :le) ; MOV R2, #0
(mem-write 32 #x10000144 #xE586200C :le) ; STR R2, [R6, #0x0C] (DICMDBUF1)
(mem-write 32 #x10000148 #xE3A02020 :le) ; MOV R2, #0x20
(mem-write 32 #x1000014C #xE5862010 :le) ; STR R2, [R6, #0x10] (DICMDBUF2)
(mem-write 32 #x10000150 #xE59F506C :le) ; LDR R5, =0x10030000 (DIMAR)
(mem-write 32 #x10000154 #xE5865014 :le) ; STR R5, [R6, #0x14] (DIMAR)
(mem-write 32 #x10000158 #xE5862018 :le) ; STR R2, [R6, #0x18] (DILENGTH)
(mem-write 32 #x1000015C #xE3A02003 :le) ; MOV R2, #0x03 (DICR DMA | TSTART)
(mem-write 32 #x10000160 #xE586201C :le) ; STR R2, [R6, #0x1C] (DICR)
(mem-write 32 #x10000164 #xE5962000 :le) ; LDR R2, [R6, #0x00] (DISR after DMA)
(mem-write 32 #x10000168 #xE5812008 :le) ; STR R2, [R1, #8] (di_sr_latched)
(mem-write 32 #x1000016C #xE5902038 :le) ; LDR R2, [R0, #0x038] (HW_ARMIRQFLAG with DI)
(mem-write 32 #x10000170 #xE581200C :le) ; STR R2, [R1, #12] (di_irq_flag)
(mem-write 32 #x10000174 #xE3A02018 :le) ; MOV R2, #0x18 (TCINT W1C | TCINTMASK)
(mem-write 32 #x10000178 #xE5862000 :le) ; STR R2, [R6, #0x00] (DISR)
(mem-write 32 #x1000017C #xE3A02004 :le) ; MOV R2, #0x04 (HW_IRQ_DI W1C)
(mem-write 32 #x10000180 #xE5802038 :le) ; STR R2, [R0, #0x038] (HW_ARMIRQFLAG)
(mem-write 32 #x10000184 #xE59F203C :le) ; LDR R2, =0xFFFFFFFF
(mem-write 32 #x10000188 #xE5802064 :le) ; STR R2, [R0, #0x064] (HW_AHBPROT)
(mem-write 32 #x1000018C #xE59FB038 :le) ; LDR R11, =IPC_REPLY (10010100h)
(mem-write 32 #x10000190 #xE3A02000 :le) ; MOV R2, #0 (status OK)
(mem-write 32 #x10000194 #xE58B2000 :le) ; STR R2, [R11, #0]
(mem-write 32 #x10000198 #xE59F2030 :le) ; LDR R2, =0xCAFEBABE
(mem-write 32 #x1000019C #xE58B2004 :le) ; STR R2, [R11, #4]
(mem-write 32 #x100001A0 #xE580B008 :le) ; STR R11, [R0, #0x008] (HW_IPC_ARMMSG)
(mem-write 32 #x100001A4 #xE3A02014 :le) ; MOV R2, #0x14 (IY1 | Y1 W1S)
(mem-write 32 #x100001A8 #xE580200C :le) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(mem-write 32 #x100001AC #xE25EF004 :le) ; SUBS PC, LR, #4
(mem-write 32 #x100001B0 #x0D800000 :le) ; .word 0x0D800000 (HW_BASE)
(mem-write 32 #x100001B4 #x10010200 :le) ; .word 0x10010200 (IRQ_STATS)
(mem-write 32 #x100001B8 #x40000000 :le) ; .word 0x40000000 (IRQ_IPC)
(mem-write 32 #x100001BC #x0D806000 :le) ; .word 0x0D806000 (HW_DI_BASE)
(mem-write 32 #x100001C0 #xA8000040 :le) ; .word 0xA8000040 (DI_CMD0)
(mem-write 32 #x100001C4 #x10030000 :le) ; .word 0x10030000 (DI_DST)
(mem-write 32 #x100001C8 #xFFFFFFFF :le) ; .word 0xFFFFFFFF (AHB_ALL)
(mem-write 32 #x100001CC #x10010100 :le) ; .word 0x10010100 (IPC_REPLY)
(mem-write 32 #x100001D0 #xCAFEBABE :le) ; .word 0xCAFEBABE (DONE)

;; Phase 1: Boot Starlet through INIT (enables MMU + HIVECS + GPIO LED + HW_TIMER watchdog + IPC/DI IRQs).
(starlet-step 36)
;; Phase 2: Coupled dual-CPU execution:
;;   Broadway checks gated DICFG=0 -> submits IPC req -> Starlet IRQ executes HW_DI READ_ID DMA
;;   into 10030000h, checks+W1Cs DISR.TCINT and HW_ARMIRQFLAG.DI, unlocks HW_AHBPROT, replies via IPC
;;   -> Broadway reads disc header from 90030000h and unlocked DICFG=1.
(starlet-step-dual 100 6)

(let ((cpu sys.gc::*cpu*))
  (format t "broadway: r3=~8,'0X r4=~8,'0X r5=~8,'0X r6=~8,'0X r7=~8,'0X r8=~8,'0X~%"
          (aref (sys.gc::ppu-gpr cpu) 3)
          (aref (sys.gc::ppu-gpr cpu) 4)
          (aref (sys.gc::ppu-gpr cpu) 5)
          (aref (sys.gc::ppu-gpr cpu) 6)
          (aref (sys.gc::ppu-gpr cpu) 7)
          (aref (sys.gc::ppu-gpr cpu) 8))
  (format t "starlet: irq-count=~D ipc-flag=~8,'0X di-sr=~8,'0X di-flag=~8,'0X di-sr-after=~8,'0X sctlr=~8,'0X~%"
          (mem-read 32 #x10010200 :le)
          (mem-read 32 #x10010204 :le)
          (mem-read 32 #x10010208 :le)
          (mem-read 32 #x1001020C :le)
          (sys.gc::hw-read32-raw #x6000)
          (aref (arm-cp15 *starlet*) +cp15-control+))
  (format t "periph: gpio-out=~8,'0X ahbprot=~8,'0X armirq=~8,'0X done=~8,'0X~%"
          (sys.gc::hw-read32-raw #x0E0)
          (sys.gc::hw-read32-raw #x064)
          (sys.gc::hw-read32-raw #x038)
          (mem-read 32 #x10010104 :le))
  (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*))
