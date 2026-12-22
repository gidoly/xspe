;;;; starlet_lle_batch81.lisp - Wii LLE Batch 81: Broadway<->Starlet Coupled
;;;; Multi-Device Interrupt & DMA Arbitration.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Exercises live coupled execution of Broadway PPC32 (0x500 real-mode external
;;;; IRQ handler, MSR.EE=1, rfi) and Starlet ARM926EJ-S (2-level MMU + HIVECS
;;;; FFFF0018h IRQ and FFFF001Ch FIQ handlers) via starlet-step-dual:
;;;;   - HW_PPCIRQFLAG / HW_PPCIRQMASK (IPC bit 30 -> PI +INT-ACR+ bit 14)
;;;;   - HW_ARMIRQFLAG / HW_ARMIRQMASK (NAND bit 1, AES bit 2, SHA bit 3,
;;;;     SDHC1 bit 8, IPC bit 30) + HW_ARMFIQMASK (Timer bit 0)
;;;;   - Starlet HW_TIMER alarm -> FIQ preemption mid-IRQ handler while
;;;;     servicing IPC/NAND/AES/SHA/SDHC1 DMA engines
;;;;   - Broadway 0x500 real-mode IRQ handler reading HW_IPC_ARMMSG/PPCCTRL,
;;;;     verifying SDMA payload, acknowledging Y1/Y2 and ringing X2 doorbell
;;;;   - Note: hollywood.lisp models +hw-irq-ipc+ as bit 30 (40000000h) on both
;;;;     HW_PPCIRQFLAG and HW_ARMIRQFLAG (UNVERIFIED live; real HW uses bit 31
;;;;     on ARM), and shares bit 2 for AES/DI (UNVERIFIED live).

(in-package :sys.wii.lle)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)
(sys.gc::hw-write32 #x194 (logandc2 #xFFFFFFFF #x30)) ; hold Broadway in reset
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)

(let ((l1      #x10004000)
      (l2      #x10008000)
      (kern-pa #x10001000)
      (irq-pa  #x10001100)
      (fiq-pa  #x10001300)
      (log-pa  #x10002000)
      (nand-pa #x10002400)
      (sdma-pa #x10002500)
      (aes-src #x10002600)
      (aes-dst #x10002700)
      (sha-src #x10002800)
      (exp-h0  0)
      (exp-aes 0))
  (declare (type u32 l1 l2 kern-pa irq-pa fiq-pa log-pa nand-pa sdma-pa
                 aes-src aes-dst sha-src exp-h0 exp-aes))

  ;; (gc-reset) does not clear MEM2: explicitly zero L1/L2 regions we use,
  ;; shared mailbox/log buffer, DMA targets, and crypto input/output buffers.
  (dotimes (i 16)
    (arm-bus-write32 (+ l2 (ash i 2)) 0)
    (arm-bus-write32 (+ log-pa (ash i 2)) 0)
    (arm-bus-write32 (+ nand-pa (ash i 2)) 0)
    (arm-bus-write32 (+ sdma-pa (ash i 2)) 0)
    (arm-bus-write32 (+ sha-src (ash i 2)) 0))
  (dotimes (i 4)
    (arm-bus-write32 (+ aes-src (ash i 2)) 0)
    (arm-bus-write32 (+ aes-dst (ash i 2)) 0))

  ;; Little-endian L1 sections + L2 coarse 4 KiB page descriptors.
  (arm-bus-write32 (+ l1 (ash #x0D0 2)) #x0D000C02) ; 1 MiB identity Hollywood NAND/AES/SHA/SDHC
  (arm-bus-write32 (+ l1 (ash #x0D4 2)) #x0D400C02) ; 1 MiB identity Starlet SRAM
  (arm-bus-write32 (+ l1 (ash #x0D8 2)) #x0D800C02) ; 1 MiB identity Hollywood IPC/IRQ/timer
  (arm-bus-write32 (+ l1 (ash #x100 2)) #x10000C02) ; 1 MiB identity MEM2
  (arm-bus-write32 (+ l1 (ash #xFFF 2)) #xFFF00C02) ; 1 MiB identity HIVECS
  (arm-bus-write32 (+ l1 (ash #x400 2)) (logior l2 #x001)) ; coarse L2 for 40000000h..400FFFFFh
  (arm-bus-write32 (+ l2 4)  #x10001FF2) ; VA 40001000h -> PA 10001000h (kernel/IRQ/FIQ)
  (arm-bus-write32 (+ l2 8)  #x10002FF2) ; VA 40002000h -> PA 10002000h (log + DMA buffers)
  (arm-bus-write32 (+ l2 12) #x10003FF2) ; VA 40003000h -> PA 10003000h (banked stacks)

  ;; Disable boot0 ROM so FFFF0018h (IRQ) and FFFF001Ch (FIQ) execute from SRAM.
  (sys.gc::hw-write32 #x18C #x1000)

  ;; High vectors in SRAM: use LDR PC, [PC, #0x20] so IRQ (0x18) and FIQ (0x1C)
  ;; read distinct literal slots at 0x40 and 0x44 instead of colliding.
  (starlet-sram-write32 #x18 #xE59FF020) ; IRQ -> LDR PC, [FFFF0040h]
  (starlet-sram-write32 #x1C #xE59FF020) ; FIQ -> LDR PC, [FFFF0044h]
  (starlet-sram-write32 #x40 #x40001100) ; IRQ handler VA
  (starlet-sram-write32 #x44 #x40001300) ; FIQ handler VA

  ;; Seed NAND page 3 (64B) and SDHC1 sector 0 (64B) with distinct patterns.
  (dotimes (i 64)
    (starlet-nand-poke8 3 i (logand (+ #xA0 i) #xFF))
    (starlet-sdhc-poke8 1 i (logand (+ #x51 i) #xFF))
    (arm-bus-write8 (+ sha-src i) (logand (+ #x10 i) #xFF)))
  (dotimes (i 16)
    (arm-bus-write8 (+ aes-src i) (logand (+ #x30 i) #xFF)))

  ;; Precompute expected SHA-1 H0 and AES-128-CBC output word 0.
  (starlet-mmio-write32 #x0D030004 sha-src)
  (starlet-mmio-write32 #x0D030008 #x67452301)
  (starlet-mmio-write32 #x0D03000C #xEFCDAB89)
  (starlet-mmio-write32 #x0D030010 #x98BADCFE)
  (starlet-mmio-write32 #x0D030014 #x10325476)
  (starlet-mmio-write32 #x0D030018 #xC3D2E1F0)
  (starlet-mmio-write32 #x0D030000 #x80000000)
  (setq exp-h0 (starlet-mmio-read32 #x0D030008))

  (dotimes (i 4)
    (starlet-mmio-write32 #x0D02000C (logior #x01020304 (ash i 24)))
    (starlet-mmio-write32 #x0D020010 (logior #x11223340 i)))
  (starlet-mmio-write32 #x0D020004 aes-src)
  (starlet-mmio-write32 #x0D020008 aes-dst)
  (starlet-mmio-write32 #x0D020000 #x90000000) ; EXEC|CRYPT|ENC|16B
  (setq exp-aes (arm-bus-read32 aes-dst))

  ;; Reset AES output buffer and SHA-1 IVs before the live coupled run.
  (dotimes (i 4)
    (arm-bus-write32 (+ aes-dst (ash i 2)) 0))
  (starlet-mmio-write32 #x0D030008 #x67452301)
  (starlet-mmio-write32 #x0D03000C #xEFCDAB89)
  (starlet-mmio-write32 #x0D030010 #x98BADCFE)
  (starlet-mmio-write32 #x0D030014 #x10325476)
  (starlet-mmio-write32 #x0D030018 #xC3D2E1F0)
  (sys.gc::hw-write32 #x038 #xFFFFFFFF)
  (sys.gc::hw-write32 #x030 #xFFFFFFFF)

  ;; Starlet kernel (VA 40001000h, PA 10001000h): enable MMU, set banked
  ;; IRQ/FIQ/SVC stacks, arm HW_ARMIRQMASK (NAND|AES|SHA|SD1|IPC) and
  ;; HW_ARMFIQMASK (Timer), release Broadway, enable I=0 F=0, WFI loop.
  (arm-bus-write32 (+ kern-pa #x000) #xE59F0060) ; LDR R0, =TTBR0 (10004000h)
  (arm-bus-write32 (+ kern-pa #x004) #xEE020F10) ; MCR p15, 0, R0, c2, c0, 0
  (arm-bus-write32 (+ kern-pa #x008) #xE3A00001) ; MOV R0, #1 (domain 0 client)
  (arm-bus-write32 (+ kern-pa #x00C) #xEE030F10) ; MCR p15, 0, R0, c3, c0, 0
  (arm-bus-write32 (+ kern-pa #x010) #xEE110F10) ; MRC p15, 0, R0, c1, c0, 0
  (arm-bus-write32 (+ kern-pa #x014) #xE3800001) ; ORR R0, R0, #1 (SCTLR.M=1)
  (arm-bus-write32 (+ kern-pa #x018) #xEE010F10) ; MCR p15, 0, R0, c1, c0, 0
  (arm-bus-write32 (+ kern-pa #x01C) #xE321F0D2) ; MSR CPSR_c, #0xD2 (IRQ, I=F=1)
  (arm-bus-write32 (+ kern-pa #x020) #xE59FD044) ; LDR SP, =40003800h
  (arm-bus-write32 (+ kern-pa #x024) #xE321F0D1) ; MSR CPSR_c, #0xD1 (FIQ, I=F=1)
  (arm-bus-write32 (+ kern-pa #x028) #xE59FD040) ; LDR SP, =40003400h
  (arm-bus-write32 (+ kern-pa #x02C) #xE321F0D3) ; MSR CPSR_c, #0xD3 (SVC, I=F=1)
  (arm-bus-write32 (+ kern-pa #x030) #xE59FD03C) ; LDR SP, =40003F00h
  (arm-bus-write32 (+ kern-pa #x034) #xE59F003C) ; LDR R0, =0D800000h (HW_BASE)
  (arm-bus-write32 (+ kern-pa #x038) #xE3A01030) ; MOV R1, #0x30 (IY1|IY2)
  (arm-bus-write32 (+ kern-pa #x03C) #xE580100C) ; STR R1, [R0, #0x0C] (HW_IPC_ARMCTRL)
  (arm-bus-write32 (+ kern-pa #x040) #xE59F1034) ; LDR R1, =4000010Eh (IPC|SD1|SHA|AES|NAND)
  (arm-bus-write32 (+ kern-pa #x044) #xE580103C) ; STR R1, [R0, #0x3C] (HW_ARMIRQMASK)
  (arm-bus-write32 (+ kern-pa #x048) #xE3A01001) ; MOV R1, #1 (TIMER -> FIQ)
  (arm-bus-write32 (+ kern-pa #x04C) #xE5801040) ; STR R1, [R0, #0x40] (HW_ARMFIQMASK)
  (arm-bus-write32 (+ kern-pa #x050) #xE5901194) ; LDR R1, [R0, #0x194] (HW_RESETS)
  (arm-bus-write32 (+ kern-pa #x054) #xE3811030) ; ORR R1, R1, #0x30 (release PPC)
  (arm-bus-write32 (+ kern-pa #x058) #xE5801194) ; STR R1, [R0, #0x194]
  (arm-bus-write32 (+ kern-pa #x05C) #xE321F013) ; MSR CPSR_c, #0x13 (SVC, I=0, F=0)
  (arm-bus-write32 (+ kern-pa #x060) #xEE070F90) ; WFI
  (arm-bus-write32 (+ kern-pa #x064) #xEAFFFFFD) ; B wfi_loop
  (arm-bus-write32 (+ kern-pa #x068) #x10004000) ; lit_ttbr
  (arm-bus-write32 (+ kern-pa #x06C) #x40003800) ; lit_sp_irq
  (arm-bus-write32 (+ kern-pa #x070) #x40003400) ; lit_sp_fiq
  (arm-bus-write32 (+ kern-pa #x074) #x40003F00) ; lit_sp_svc
  (arm-bus-write32 (+ kern-pa #x078) #x0D800000) ; lit_hw
  (arm-bus-write32 (+ kern-pa #x07C) #x4000010E) ; lit_irqmask

  ;; Starlet IRQ handler (VA 40001100h, PA 10001100h): saves R0-R10 on SP_irq.
  (arm-bus-write32 (+ irq-pa #x000) #xE92D07FF) ; STMFD SP!, {R0-R10}
  (arm-bus-write32 (+ irq-pa #x004) #xE59F0174) ; LDR R0, =0D800000h (HW_BASE)
  (arm-bus-write32 (+ irq-pa #x008) #xE59F2174) ; LDR R2, =40002000h (log VA)
  (arm-bus-write32 (+ irq-pa #x00C) #xE5903038) ; LDR R3, [R0, #0x38] (HW_ARMIRQFLAG)
  (arm-bus-write32 (+ irq-pa #x010) #xE590403C) ; LDR R4, [R0, #0x3C] (HW_ARMIRQMASK)
  (arm-bus-write32 (+ irq-pa #x014) #xE0031004) ; AND R1, R3, R4 (active IRQ bits)
  (arm-bus-write32 (+ irq-pa #x018) #xE592501C) ; LDR R5, [R2, #0x1C] (seen bits)
  (arm-bus-write32 (+ irq-pa #x01C) #xE1855001) ; ORR R5, R5, R1
  (arm-bus-write32 (+ irq-pa #x020) #xE582501C) ; STR R5, [R2, #0x1C]
  (arm-bus-write32 (+ irq-pa #x024) #xE592500C) ; LDR R5, [R2, #0x0C] (arm_irq_cnt)
  (arm-bus-write32 (+ irq-pa #x028) #xE2855001) ; ADD R5, R5, #1
  (arm-bus-write32 (+ irq-pa #x02C) #xE582500C) ; STR R5, [R2, #0x0C]
  (arm-bus-write32 (+ irq-pa #x030) #xE3A05001) ; MOV R5, #1
  (arm-bus-write32 (+ irq-pa #x034) #xE5825018) ; STR R5, [R2, #0x18] (arm_in_irq=1)
  (arm-bus-write32 (+ irq-pa #x038) #xE3110101) ; TST R1, #0x40000000
  (arm-bus-write32 (+ irq-pa #x03C) #x0A000038) ; BEQ chk_nand
  (arm-bus-write32 (+ irq-pa #x040) #xE592503C) ; LDR R5, [R2, #0x3C] (irq_phase)
  (arm-bus-write32 (+ irq-pa #x044) #xE3550000) ; CMP R5, #0
  (arm-bus-write32 (+ irq-pa #x048) #x1A000031) ; BNE ipc_x2_ack
  (arm-bus-write32 (+ irq-pa #x04C) #xE3A05001) ; MOV R5, #1
  (arm-bus-write32 (+ irq-pa #x050) #xE582503C) ; STR R5, [R2, #0x3C] (irq_phase=1)
  (arm-bus-write32 (+ irq-pa #x054) #xE5906000) ; LDR R6, [R0, #0x00] (HW_IPC_PPCMSG)
  (arm-bus-write32 (+ irq-pa #x058) #xE5826000) ; STR R6, [R2, #0x00] (ipc_req_seen)
  (arm-bus-write32 (+ irq-pa #x05C) #xE3A05020) ; MOV R5, #0x20
  (arm-bus-write32 (+ irq-pa #x060) #xE5805010) ; STR R5, [R0, #0x10] (HW_TIMER)
  (arm-bus-write32 (+ irq-pa #x064) #xE5805014) ; STR R5, [R0, #0x14] (HW_ALARM -> FIQ)
  (arm-bus-write32 (+ irq-pa #x068) #xE59F7118) ; LDR R7, =0D010000h (HW_NAND)
  (arm-bus-write32 (+ irq-pa #x06C) #xE3A05003) ; MOV R5, #3 (page 3)
  (arm-bus-write32 (+ irq-pa #x070) #xE587500C) ; STR R5, [R7, #0x0C] (NAND_ADDR1)
  (arm-bus-write32 (+ irq-pa #x074) #xE59F5110) ; LDR R5, =10002400h (nand-pa)
  (arm-bus-write32 (+ irq-pa #x078) #xE5875010) ; STR R5, [R7, #0x10] (NAND_DATABUF)
  (arm-bus-write32 (+ irq-pa #x07C) #xE59F510C) ; LDR R5, =D0300040h (EXEC|IRQ|RD|0x30|64B)
  (arm-bus-write32 (+ irq-pa #x080) #xE5875000) ; STR R5, [R7, #0x00] (NAND_CTRL)
  (arm-bus-write32 (+ irq-pa #x084) #xE5925400) ; LDR R5, [R2, #0x400] (nand word 0)
  (arm-bus-write32 (+ irq-pa #x088) #xE5825008) ; STR R5, [R2, #0x08] (log nand_word)
  (arm-bus-write32 (+ irq-pa #x08C) #xE59F7100) ; LDR R7, =0D020000h (HW_AES)
  (arm-bus-write32 (+ irq-pa #x090) #xE59F5100) ; LDR R5, =10002600h (aes-src)
  (arm-bus-write32 (+ irq-pa #x094) #xE5875004) ; STR R5, [R7, #0x04] (AES_SRC)
  (arm-bus-write32 (+ irq-pa #x098) #xE59F50FC) ; LDR R5, =10002700h (aes-dst)
  (arm-bus-write32 (+ irq-pa #x09C) #xE5875008) ; STR R5, [R7, #0x08] (AES_DST)
  (arm-bus-write32 (+ irq-pa #x0A0) #xE59F50F8) ; LDR R5, =D0000000h (EXEC|IRQ|CRYPT|ENC|16B)
  (arm-bus-write32 (+ irq-pa #x0A4) #xE5875000) ; STR R5, [R7, #0x00] (AES_CTRL)
  (arm-bus-write32 (+ irq-pa #x0A8) #xE5925700) ; LDR R5, [R2, #0x700] (aes dst word 0)
  (arm-bus-write32 (+ irq-pa #x0AC) #xE5825038) ; STR R5, [R2, #0x38] (log aes_word)
  (arm-bus-write32 (+ irq-pa #x0B0) #xE59F70EC) ; LDR R7, =0D030000h (HW_SHA)
  (arm-bus-write32 (+ irq-pa #x0B4) #xE59F50EC) ; LDR R5, =10002800h (sha-src)
  (arm-bus-write32 (+ irq-pa #x0B8) #xE5875004) ; STR R5, [R7, #0x04] (SHA_SRC)
  (arm-bus-write32 (+ irq-pa #x0BC) #xE59F50E8) ; LDR R5, =C0000000h (EXEC|IRQ|1blk)
  (arm-bus-write32 (+ irq-pa #x0C0) #xE5875000) ; STR R5, [R7, #0x00] (SHA_CTRL)
  (arm-bus-write32 (+ irq-pa #x0C4) #xE5975008) ; LDR R5, [R7, #0x08] (SHA_H0)
  (arm-bus-write32 (+ irq-pa #x0C8) #xE5825034) ; STR R5, [R2, #0x34] (log sha_h0)
  (arm-bus-write32 (+ irq-pa #x0CC) #xE59F70DC) ; LDR R7, =0D080000h (HW_SDHC1)
  (arm-bus-write32 (+ irq-pa #x0D0) #xE3A05003) ; MOV R5, #3
  (arm-bus-write32 (+ irq-pa #x0D4) #xE5875034) ; STR R5, [R7, #0x34] (INT_STATUS_EN)
  (arm-bus-write32 (+ irq-pa #x0D8) #xE5875038) ; STR R5, [R7, #0x38] (INT_SIGNAL_EN)
  (arm-bus-write32 (+ irq-pa #x0DC) #xE59F50D0) ; LDR R5, =10002500h (sdma-pa)
  (arm-bus-write32 (+ irq-pa #x0E0) #xE5875000) ; STR R5, [R7, #0x00] (SYSADDR)
  (arm-bus-write32 (+ irq-pa #x0E4) #xE59F50CC) ; LDR R5, =00017040h (BLKCNT=1|BOUND=7|BLKSZ=64)
  (arm-bus-write32 (+ irq-pa #x0E8) #xE5875004) ; STR R5, [R7, #0x04] (BLOCK_SIZE_CNT)
  (arm-bus-write32 (+ irq-pa #x0EC) #xE3A05000) ; MOV R5, #0 (sector 0)
  (arm-bus-write32 (+ irq-pa #x0F0) #xE5875008) ; STR R5, [R7, #0x08] (ARG)
  (arm-bus-write32 (+ irq-pa #x0F4) #xE59F50C0) ; LDR R5, =113A0013h (CMD17 READ|DMA)
  (arm-bus-write32 (+ irq-pa #x0F8) #xE587500C) ; STR R5, [R7, #0x0C] (CMD)
  (arm-bus-write32 (+ irq-pa #x0FC) #xE5925500) ; LDR R5, [R2, #0x500] (sd0 word)
  (arm-bus-write32 (+ irq-pa #x100) #xE5825004) ; STR R5, [R2, #0x04] (log sd0_word)
  (arm-bus-write32 (+ irq-pa #x104) #xE5806008) ; STR R6, [R0, #0x08] (HW_IPC_ARMMSG)
  (arm-bus-write32 (+ irq-pa #x108) #xE3A05035) ; MOV R5, #0x35 (IY1|IY2|Y1|W1C X1)
  (arm-bus-write32 (+ irq-pa #x10C) #xE580500C) ; STR R5, [R0, #0x0C] (HW_IPC_ARMCTRL)
  (arm-bus-write32 (+ irq-pa #x110) #xEA000001) ; B ipc_clr
  (arm-bus-write32 (+ irq-pa #x114) #xE3A05039) ; MOV R5, #0x39 (IY1|IY2|W1C X1|W1C X2)
  (arm-bus-write32 (+ irq-pa #x118) #xE580500C) ; STR R5, [R0, #0x0C] (HW_IPC_ARMCTRL)
  (arm-bus-write32 (+ irq-pa #x11C) #xE3A05101) ; MOV R5, #0x40000000 (+hw-irq-ipc+)
  (arm-bus-write32 (+ irq-pa #x120) #xE5805038) ; STR R5, [R0, #0x38] (W1C HW_ARMIRQFLAG)
  (arm-bus-write32 (+ irq-pa #x124) #xE3110002) ; TST R1, #0x02 (NAND)
  (arm-bus-write32 (+ irq-pa #x128) #x0A000001) ; BEQ chk_aes
  (arm-bus-write32 (+ irq-pa #x12C) #xE3A05002) ; MOV R5, #0x02
  (arm-bus-write32 (+ irq-pa #x130) #xE5805038) ; STR R5, [R0, #0x38] (W1C NAND)
  (arm-bus-write32 (+ irq-pa #x134) #xE3110004) ; TST R1, #0x04 (AES)
  (arm-bus-write32 (+ irq-pa #x138) #x0A000001) ; BEQ chk_sha
  (arm-bus-write32 (+ irq-pa #x13C) #xE3A05004) ; MOV R5, #0x04
  (arm-bus-write32 (+ irq-pa #x140) #xE5805038) ; STR R5, [R0, #0x38] (W1C AES)
  (arm-bus-write32 (+ irq-pa #x144) #xE3110008) ; TST R1, #0x08 (SHA)
  (arm-bus-write32 (+ irq-pa #x148) #x0A000001) ; BEQ chk_sha_done
  (arm-bus-write32 (+ irq-pa #x14C) #xE3A05008) ; MOV R5, #0x08
  (arm-bus-write32 (+ irq-pa #x150) #xE5805038) ; STR R5, [R0, #0x38] (W1C SHA)
  (arm-bus-write32 (+ irq-pa #x154) #xE3110C01) ; TST R1, #0x100 (SDHC1)
  (arm-bus-write32 (+ irq-pa #x158) #x0A000004) ; BEQ irq_exit
  (arm-bus-write32 (+ irq-pa #x15C) #xE59F704C) ; LDR R7, =0D080000h (HW_SDHC1)
  (arm-bus-write32 (+ irq-pa #x160) #xE3A05003) ; MOV R5, #3
  (arm-bus-write32 (+ irq-pa #x164) #xE5875030) ; STR R5, [R7, #0x30] (W1C SDHC1_INT_STATUS)
  (arm-bus-write32 (+ irq-pa #x168) #xE3A05C01) ; MOV R5, #0x100
  (arm-bus-write32 (+ irq-pa #x16C) #xE5805038) ; STR R5, [R0, #0x38] (W1C SDHC1)
  (arm-bus-write32 (+ irq-pa #x170) #xE3A05000) ; MOV R5, #0
  (arm-bus-write32 (+ irq-pa #x174) #xE5825018) ; STR R5, [R2, #0x18] (arm_in_irq=0)
  (arm-bus-write32 (+ irq-pa #x178) #xE8BD07FF) ; LDMFD SP!, {R0-R10}
  (arm-bus-write32 (+ irq-pa #x17C) #xE25EF004) ; SUBS PC, LR, #4
  (arm-bus-write32 (+ irq-pa #x180) #x0D800000) ; lit_hw
  (arm-bus-write32 (+ irq-pa #x184) #x40002000) ; lit_log
  (arm-bus-write32 (+ irq-pa #x188) #x0D010000) ; lit_nand
  (arm-bus-write32 (+ irq-pa #x18C) #x10002400) ; lit_nand_pa
  (arm-bus-write32 (+ irq-pa #x190) #xD0300040) ; lit_nand_cmd
  (arm-bus-write32 (+ irq-pa #x194) #x0D020000) ; lit_aes
  (arm-bus-write32 (+ irq-pa #x198) #x10002600) ; lit_aes_src
  (arm-bus-write32 (+ irq-pa #x19C) #x10002700) ; lit_aes_dst
  (arm-bus-write32 (+ irq-pa #x1A0) #xD0000000) ; lit_aes_cmd
  (arm-bus-write32 (+ irq-pa #x1A4) #x0D030000) ; lit_sha
  (arm-bus-write32 (+ irq-pa #x1A8) #x10002800) ; lit_sha_src
  (arm-bus-write32 (+ irq-pa #x1AC) #xC0000000) ; lit_sha_cmd
  (arm-bus-write32 (+ irq-pa #x1B0) #x0D080000) ; lit_sdhc1
  (arm-bus-write32 (+ irq-pa #x1B4) #x10002500) ; lit_sdma_pa
  (arm-bus-write32 (+ irq-pa #x1B8) #x00017040) ; lit_sd_blk
  (arm-bus-write32 (+ irq-pa #x1BC) #x113A0013) ; lit_sd_cmd

  ;; Starlet FIQ handler (VA 40001300h, PA 10001300h): uses banked R8-R10.
  (arm-bus-write32 (+ fiq-pa #x000) #xE59F802C) ; LDR R8, =0D800000h (HW_BASE)
  (arm-bus-write32 (+ fiq-pa #x004) #xE59F902C) ; LDR R9, =40002000h (log VA)
  (arm-bus-write32 (+ fiq-pa #x008) #xE599A010) ; LDR R10, [R9, #0x10] (arm_fiq_cnt)
  (arm-bus-write32 (+ fiq-pa #x00C) #xE28AA001) ; ADD R10, R10, #1
  (arm-bus-write32 (+ fiq-pa #x010) #xE589A010) ; STR R10, [R9, #0x10]
  (arm-bus-write32 (+ fiq-pa #x014) #xE599A018) ; LDR R10, [R9, #0x18] (arm_in_irq)
  (arm-bus-write32 (+ fiq-pa #x018) #xE35A0000) ; CMP R10, #0
  (arm-bus-write32 (+ fiq-pa #x01C) #x0A000001) ; BEQ fiq_clr
  (arm-bus-write32 (+ fiq-pa #x020) #xE3A0A001) ; MOV R10, #1
  (arm-bus-write32 (+ fiq-pa #x024) #xE589A014) ; STR R10, [R9, #0x14] (fiq_preempt_flag=1)
  (arm-bus-write32 (+ fiq-pa #x028) #xE3A0A001) ; MOV R10, #1 (+hw-irq-timer+)
  (arm-bus-write32 (+ fiq-pa #x02C) #xE588A038) ; STR R10, [R8, #0x38] (W1C HW_ARMIRQFLAG)
  (arm-bus-write32 (+ fiq-pa #x030) #xE25EF004) ; SUBS PC, LR, #4
  (arm-bus-write32 (+ fiq-pa #x034) #x0D800000) ; lit_hw
  (arm-bus-write32 (+ fiq-pa #x038) #x40002000) ; lit_log

  ;; Broadway PPC32 external IRQ handler at PA 00000500h (real mode: MSR.DR=0).
  (sys.gc::gc-write32 #x00000500 #x3D400D00) ; lis r10, 0x0D00 (Hollywood PA)
  (sys.gc::gc-write32 #x00000504 #x816A0008) ; lwz r11, 8(r10) (HW_IPC_ARMMSG)
  (sys.gc::gc-write32 #x00000508 #x3D801000) ; lis r12, 0x1000 (MEM2 PA)
  (sys.gc::gc-write32 #x0000050C #x618C2000) ; ori r12, r12, 0x2000
  (sys.gc::gc-write32 #x00000510 #x916C0024) ; stw r11, 0x24(r12) (ppc_armmsg_seen)
  (sys.gc::gc-write32 #x00000514 #x81AA0004) ; lwz r13, 4(r10) (HW_IPC_PPCCTRL)
  (sys.gc::gc-write32 #x00000518 #x91AC002C) ; stw r13, 0x2C(r12) (ppc_ipc_ctrl_seen)
  (sys.gc::gc-write32 #x0000051C #x81AC0004) ; lwz r13, 4(r12) (sd0_word)
  (sys.gc::gc-write32 #x00000520 #x91AC0028) ; stw r13, 0x28(r12) (ppc_reply_sd0)
  (sys.gc::gc-write32 #x00000524 #x81CC0020) ; lwz r14, 0x20(r12) (ppc_irq_cnt)
  (sys.gc::gc-write32 #x00000528 #x39CE0001) ; addi r14, r14, 1
  (sys.gc::gc-write32 #x0000052C #x91CC0020) ; stw r14, 0x20(r12)
  (sys.gc::gc-write32 #x00000530 #x39A00001) ; li r13, 1
  (sys.gc::gc-write32 #x00000534 #x91AC0030) ; stw r13, 0x30(r12) (ppc_done=1)
  (sys.gc::gc-write32 #x00000538 #x39A0003E) ; li r13, 0x3E (IY1|IY2|X2|W1C Y1|Y2)
  (sys.gc::gc-write32 #x0000053C #x91AA0004) ; stw r13, 4(r10) (HW_IPC_PPCCTRL)
  (sys.gc::gc-write32 #x00000540 #x3DA04000) ; lis r13, 0x4000 (+hw-irq-ipc+)
  (sys.gc::gc-write32 #x00000544 #x91AA0030) ; stw r13, 0x30(r10) (W1C HW_PPCIRQFLAG)
  (sys.gc::gc-write32 #x00000548 #x4C000064) ; rfi

  ;; Broadway PPC32 main program at PA 00004000h (VA 80004000h).
  (sys.gc::gc-write32 #x00004000 #x3C60CD00) ; lis r3, 0xCD00
  (sys.gc::gc-write32 #x00004004 #x3C80CC00) ; lis r4, 0xCC00
  (sys.gc::gc-write32 #x00004008 #x3CA04000) ; lis r5, 0x4000 (+hw-irq-ipc+)
  (sys.gc::gc-write32 #x0000400C #x90A30034) ; stw r5, 0x34(r3) (HW_PPCIRQMASK)
  (sys.gc::gc-write32 #x00004010 #x38A04000) ; li r5, 0x4000 (+int-acr+)
  (sys.gc::gc-write32 #x00004014 #x90A43004) ; stw r5, 0x3004(r4) (PI_INTMR)
  (sys.gc::gc-write32 #x00004018 #x3CC0D000) ; lis r6, 0xD000
  (sys.gc::gc-write32 #x0000401C #x60C62000) ; ori r6, r6, 0x2000 (log VA)
  (sys.gc::gc-write32 #x00004020 #x3CE01000) ; lis r7, 0x1000
  (sys.gc::gc-write32 #x00004024 #x60E72000) ; ori r7, r7, 0x2000 (log PA)
  (sys.gc::gc-write32 #x00004028 #x7CA000A6) ; mfmsr r5
  (sys.gc::gc-write32 #x0000402C #x60A58000) ; ori r5, r5, 0x8000 (MSR.EE)
  (sys.gc::gc-write32 #x00004030 #x7CA00124) ; mtmsr r5
  (sys.gc::gc-write32 #x00004034 #x90E30000) ; stw r7, 0(r3) (HW_IPC_PPCMSG)
  (sys.gc::gc-write32 #x00004038 #x38A00031) ; li r5, 0x31 (IY1|IY2|X1)
  (sys.gc::gc-write32 #x0000403C #x90A30004) ; stw r5, 4(r3) (HW_IPC_PPCCTRL)
  (sys.gc::gc-write32 #x00004040 #x81260030) ; lwz r9, 0x30(r6) (poll ppc_done != 0)
  (sys.gc::gc-write32 #x00004044 #x2C090000) ; cmpwi r9, 0
  (sys.gc::gc-write32 #x00004048 #x4182FFF8) ; beq -8
  (sys.gc::gc-write32 #x0000404C #x48000000) ; b .

  ;; Start Starlet directly at kernel PA 10001000h (MMU off, 10000000h identity-mapped).
  (setf (arm-cpsr *starlet*) #xD3
        (arm-pc *starlet*) kern-pa
        (arm-npc *starlet*) (+ kern-pa 4)
        (sys.gc::ppu-pc sys.gc::*cpu*) #x80004000)
  (starlet-step-dual 400 2)

  (let ((sha-ok (if (= (arm-bus-read32 (+ log-pa #x34)) exp-h0) 1 0))
        (aes-ok (if (= (arm-bus-read32 (+ log-pa #x38)) exp-aes) 1 0))
        (pflag  sys.gc::*hw-ppc-irq-flag*)
        (aflag  sys.gc::*hw-arm-irq-flag*))
    (declare (type u32 sha-ok aes-ok pflag aflag))
    (format t "batch81: airq ~D afiq ~D preempt ~D seen ~8,'0X pirq ~D done ~D m ~8,'0X nand ~8,'0X sd0 ~8,'0X aes ~D sha ~D pflag ~X aflag ~X acr ~D h ~D faults ~D unknown ~D~%"
            (arm-bus-read32 (+ log-pa #x0C))
            (arm-bus-read32 (+ log-pa #x10))
            (arm-bus-read32 (+ log-pa #x14))
            (arm-bus-read32 (+ log-pa #x1C))
            (sys.gc::gc-read32 (+ log-pa #x20))
            (sys.gc::gc-read32 (+ log-pa #x30))
            (sys.gc::gc-read32 (+ log-pa #x24))
            (arm-bus-read32 (+ log-pa #x08))
            (arm-bus-read32 (+ log-pa #x04))
            aes-ok
            sha-ok
            pflag
            aflag
            (if (/= (logand sys.gc::*pi-cause* sys.gc::+int-acr+) 0) 1 0)
            (arm-halted *starlet*)
            *starlet-mmu-faults*
            sys.gc::*io-unknown-count*)))
