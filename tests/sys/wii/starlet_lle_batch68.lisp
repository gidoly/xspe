;;;; starlet_lle_batch68.lisp - Wii LLE Batch 68: full end-to-end coupled
;;;; Broadway PPC32 <-> Starlet ARM926EJ-S boot0 (FFFF0000h) -> NAND page read ->
;;;; AES-128-CBC decrypt -> SHA-1 verify -> boot1 (SRAM, locks out boot0) ->
;;;; boot2 (MEM2, 2-level MMU, HIVECS, WFI) -> Broadway release -> PPC 0x500
;;;; external IPC IRQ (real mode) -> Starlet MMU-mapped IRQ handler SDHC1 SDMA
;;;; read via starlet-step-dual; plus SDHC BLOCK_SIZE SDMA boundary retention.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

;; 1. Full coupled boot0 -> NAND -> AES -> SHA -> boot1 -> boot2 -> PPC release
;;    -> PPC 0x500 IPC IRQ -> Starlet SDHC1 SDMA read chain via starlet-step-dual.
;;    UNVERIFIED against live Hollywood boot0/dual-CPU cycle timing and SDMA.
(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)
(sys.gc::hw-write32 #x194 (logandc2 #xFFFFFFFF #x30)) ; hold Broadway in reset
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)

(let ((l1 #x10004000)
      (l2 #x10008000)
      (kern-pa #x10001000)
      (irq-pa #x10001100)
      (ipc-pa #x10002000)
      (sdma-pa #x10002400)
      (stage-pa #x10003000)
      (enc-pa #x10003080)
      (exp-h0 0))
  ;; Clear MEM2 L1/L2 page-table descriptors and mailbox/SDMA buffers.
  (dotimes (i 16)
    (sys.gc::gc-write32 (+ ipc-pa (ash i 2)) 0)
    (sys.gc::gc-write32 (+ sdma-pa (ash i 2)) 0))

  ;; Little-endian L1 sections + L2 coarse 4 KiB page table descriptors.
  (arm-bus-write32 (+ l1 (ash #x0D0 2)) #x0D000C02) ; 1 MiB identity Hollywood AES/SHA/SDHC MMIO
  (arm-bus-write32 (+ l1 (ash #x0D4 2)) #x0D400C02) ; 1 MiB identity SRAM
  (arm-bus-write32 (+ l1 (ash #x0D8 2)) #x0D800C02) ; 1 MiB identity Hollywood IPC/IRQ MMIO
  (arm-bus-write32 (+ l1 (ash #x100 2)) #x10000C02) ; 1 MiB identity MEM2
  (arm-bus-write32 (+ l1 (ash #xFFF 2)) #xFFF00C02) ; 1 MiB identity high vectors
  (arm-bus-write32 (+ l1 (ash #x400 2)) (logior l2 #x001)) ; coarse L2 for 40000000h..400FFFFFh
  (arm-bus-write32 (+ l2 4) #x10001FF2) ; VA 40001000h -> PA 10001000h (AP=3 RW)
  (arm-bus-write32 (+ l2 8) #x10002FF2) ; VA 40002000h -> PA 10002000h (AP=3 RW)

  ;; High IRQ vector in SRAM offset 18h (exposed at FFFF0018h after boot1 locks out boot0).
  (starlet-sram-write32 #x18 #xE51FF004) ; LDR PC, [PC, #-4]
  (starlet-sram-write32 #x1C #x40001100) ; IRQ handler VA

  ;; Build 64-byte plaintext boot1 payload (16 ARM words):
  ;; disables boot0 (HW_BOOT0 |= 1000h), enables 2-level MMU, jumps to boot2 VA 40001000h.
  (arm-bus-write32 (+ stage-pa #x00) #xE59F0030) ; LDR R0, =0D80018Ch (HW_BOOT0)
  (arm-bus-write32 (+ stage-pa #x04) #xE3A01A01) ; MOV R1, #0x1000
  (arm-bus-write32 (+ stage-pa #x08) #xE5801000) ; STR R1, [R0, #0x00]
  (arm-bus-write32 (+ stage-pa #x0C) #xE59F0020) ; LDR R0, =10004000h (TTBR0)
  (arm-bus-write32 (+ stage-pa #x10) #xEE020F10) ; MCR p15, 0, R0, c2, c0, 0
  (arm-bus-write32 (+ stage-pa #x14) #xE3A00001) ; MOV R0, #1 (domain 0 client)
  (arm-bus-write32 (+ stage-pa #x18) #xEE030F10) ; MCR p15, 0, R0, c3, c0, 0
  (arm-bus-write32 (+ stage-pa #x1C) #xEE110F10) ; MRC p15, 0, R0, c1, c0, 0
  (arm-bus-write32 (+ stage-pa #x20) #xE3800001) ; ORR R0, R0, #1 (SCTLR.M = 1)
  (arm-bus-write32 (+ stage-pa #x24) #xEE010F10) ; MCR p15, 0, R0, c1, c0, 0
  (arm-bus-write32 (+ stage-pa #x28) #xE59F000C) ; LDR R0, =40001000h (boot2 VA)
  (arm-bus-write32 (+ stage-pa #x2C) #xE12FFF10) ; BX R0
  (arm-bus-write32 (+ stage-pa #x30) #xEAFFFFFE) ; B .
  (arm-bus-write32 (+ stage-pa #x34) #x10004000) ; literal: TTBR0
  (arm-bus-write32 (+ stage-pa #x38) #x0D80018C) ; literal: HW_BOOT0
  (arm-bus-write32 (+ stage-pa #x3C) #x40001000) ; literal: boot2 VA

  ;; Precompute expected SHA-1 H0 of plaintext boot1 using Hollywood SHA-1.
  (starlet-mmio-write32 #x0D030004 stage-pa)
  (starlet-mmio-write32 #x0D030008 #x67452301)
  (starlet-mmio-write32 #x0D03000C #xEFCDAB89)
  (starlet-mmio-write32 #x0D030010 #x98BADCFE)
  (starlet-mmio-write32 #x0D030014 #x10325476)
  (starlet-mmio-write32 #x0D030018 #xC3D2E1F0)
  (starlet-mmio-write32 #x0D030000 #x80000000)
  (setq exp-h0 (starlet-mmio-read32 #x0D030008))

  ;; Reset SHA-1 IVs for boot0's runtime verification.
  (starlet-mmio-write32 #x0D030008 #x67452301)
  (starlet-mmio-write32 #x0D03000C #xEFCDAB89)
  (starlet-mmio-write32 #x0D030010 #x98BADCFE)
  (starlet-mmio-write32 #x0D030014 #x10325476)
  (starlet-mmio-write32 #x0D030018 #xC3D2E1F0)

  ;; Encrypt plaintext boot1 (64 bytes) with Hollywood AES-128-CBC and poke into NAND page 5.
  (dotimes (i 4)
    (starlet-mmio-write32 #x0D02000C (logior #x00010203 (ash i 24)))
    (starlet-mmio-write32 #x0D020010 (logior #x10203040 i)))
  (starlet-mmio-write32 #x0D020004 stage-pa)
  (starlet-mmio-write32 #x0D020008 enc-pa)
  (starlet-mmio-write32 #x0D020000 #x90000003) ; EXEC|CRYPT|encrypt|64B (4 blocks)
  (dotimes (i 64)
    (starlet-nand-poke8 5 i (arm-bus-read8 (+ enc-pa i))))

  ;; Seed SDHC1 card sector 0 with known 64-byte pattern (#x44533130 = "DS10" LE / "01SD" BE).
  (dotimes (i 64)
    (starlet-sdhc-poke8 1 i (logand (+ #x51 i) #xFF)))

  ;; Load boot0 ROM at FFFF0000h: NAND read page 5 -> AES decrypt -> SHA-1 verify -> BX boot1.
  (starlet-boot0-write32 #x00 #xE59F0068) ; LDR R0, =0D010000h (HW_NAND)
  (starlet-boot0-write32 #x04 #xE3A01005) ; MOV R1, #5 (page 5)
  (starlet-boot0-write32 #x08 #xE580100C) ; STR R1, [R0, #0x0C] (HW_NAND_ADDR1)
  (starlet-boot0-write32 #x0C #xE3A01201) ; MOV R1, #0x10000000 (MEM2 base)
  (starlet-boot0-write32 #x10 #xE5801010) ; STR R1, [R0, #0x10] (HW_NAND_DATABUF)
  (starlet-boot0-write32 #x14 #xE59F1058) ; LDR R1, =90300040h (EXEC|RD|0x30|64B)
  (starlet-boot0-write32 #x18 #xE5801000) ; STR R1, [R0, #0x00] (HW_NAND_CTRL)
  (starlet-boot0-write32 #x1C #xE59F0054) ; LDR R0, =0D020000h (HW_AES)
  (starlet-boot0-write32 #x20 #xE3A01201) ; MOV R1, #0x10000000 (src)
  (starlet-boot0-write32 #x24 #xE5801004) ; STR R1, [R0, #0x04] (HW_AES_SRC)
  (starlet-boot0-write32 #x28 #xE59F204C) ; LDR R2, =0D400200h (boot1 SRAM dst)
  (starlet-boot0-write32 #x2C #xE5802008) ; STR R2, [R0, #0x08] (HW_AES_DST)
  (starlet-boot0-write32 #x30 #xE59F1048) ; LDR R1, =98000003h (EXEC|CRYPT|DEC|64B)
  (starlet-boot0-write32 #x34 #xE5801000) ; STR R1, [R0, #0x00] (HW_AES_CTRL)
  (starlet-boot0-write32 #x38 #xE59F0044) ; LDR R0, =0D030000h (HW_SHA)
  (starlet-boot0-write32 #x3C #xE5802004) ; STR R2, [R0, #0x04] (HW_SHA_SRC)
  (starlet-boot0-write32 #x40 #xE3A01102) ; MOV R1, #0x80000000 (EXEC|1 block)
  (starlet-boot0-write32 #x44 #xE5801000) ; STR R1, [R0, #0x00] (HW_SHA_CTRL)
  (starlet-boot0-write32 #x48 #xE5903008) ; LDR R3, [R0, #0x08] (HW_SHA_H0)
  (starlet-boot0-write32 #x4C #xE59F4034) ; LDR R4, =exp-h0
  (starlet-boot0-write32 #x50 #xE1530004) ; CMP R3, R4
  (starlet-boot0-write32 #x54 #x1AFFFFFE) ; BNE . (halt on hash mismatch)
  (starlet-boot0-write32 #x58 #xE12FFF12) ; BX R2 (jump to boot1 at 0D400200h)
  (starlet-boot0-write32 #x5C #xEAFFFFFE) ; B .
  (starlet-boot0-write32 #x70 #x0D010000) ; literal: HW_NAND
  (starlet-boot0-write32 #x74 #x90300040) ; literal: NAND read 64B
  (starlet-boot0-write32 #x78 #x0D020000) ; literal: HW_AES
  (starlet-boot0-write32 #x7C #x0D400200) ; literal: boot1 SRAM PA
  (starlet-boot0-write32 #x80 #x98000003) ; literal: AES decrypt 64B
  (starlet-boot0-write32 #x84 #x0D030000) ; literal: HW_SHA
  (starlet-boot0-write32 #x88 exp-h0)     ; literal: expected SHA-1 H0

  ;; boot2 kernel at PA 10001000h (VA 40001000h): enable IPC IRQ, release Broadway, WFI.
  (arm-bus-write32 (+ kern-pa #x00) #xE59F0028) ; LDR R0, =0D800000h (HW_IPC base)
  (arm-bus-write32 (+ kern-pa #x04) #xE3A01030) ; MOV R1, #0x30 (IY1|IY2)
  (arm-bus-write32 (+ kern-pa #x08) #xE580100C) ; STR R1, [R0, #0x0C] (HW_IPC_ARMCTRL)
  (arm-bus-write32 (+ kern-pa #x0C) #xE3A01101) ; MOV R1, #0x40000000 (+hw-irq-ipc+)
  (arm-bus-write32 (+ kern-pa #x10) #xE580103C) ; STR R1, [R0, #0x3C] (HW_ARMIRQMASK)
  (arm-bus-write32 (+ kern-pa #x14) #xE321F053) ; MSR CPSR_c, #0x53 (SVC, IRQ enabled)
  (arm-bus-write32 (+ kern-pa #x18) #xE5901194) ; LDR R1, [R0, #0x194] (HW_RESETS)
  (arm-bus-write32 (+ kern-pa #x1C) #xE3811030) ; ORR R1, R1, #0x30 (release Broadway)
  (arm-bus-write32 (+ kern-pa #x20) #xE5801194) ; STR R1, [R0, #0x194]
  (arm-bus-write32 (+ kern-pa #x24) #xEE070F90) ; WFI
  (arm-bus-write32 (+ kern-pa #x28) #xEAFFFFFD) ; B 40001024h
  (arm-bus-write32 (+ kern-pa #x2C) #xE1A00000) ; NOP
  (arm-bus-write32 (+ kern-pa #x30) #x0D800000) ; literal: HW_IPC base

  ;; Starlet MMU-mapped IRQ handler at PA 10001100h (VA 40001100h): SDHC1 SDMA read + IPC reply.
  (arm-bus-write32 (+ irq-pa #x00) #xE59F0054) ; LDR R0, =0D800000h (HW_IPC base)
  (arm-bus-write32 (+ irq-pa #x04) #xE5901000) ; LDR R1, [R0, #0x00] (HW_IPC_PPCMSG)
  (arm-bus-write32 (+ irq-pa #x08) #xE59F2050) ; LDR R2, =40002000h (IPC VA)
  (arm-bus-write32 (+ irq-pa #x0C) #xE59F4050) ; LDR R4, =0D080000h (HW_SDHC1 base)
  (arm-bus-write32 (+ irq-pa #x10) #xE59F5050) ; LDR R5, =10002400h (SDMA dst PA)
  (arm-bus-write32 (+ irq-pa #x14) #xE5845000) ; STR R5, [R4, #0x00] (SDHC1_SYSADDR)
  (arm-bus-write32 (+ irq-pa #x18) #xE59F504C) ; LDR R5, =00017040h (BLKCNT=1|BOUND=7|BLKSZ=64)
  (arm-bus-write32 (+ irq-pa #x1C) #xE5845004) ; STR R5, [R4, #0x04] (SDHC1_BLOCK_SIZE_CNT)
  (arm-bus-write32 (+ irq-pa #x20) #xE3A05000) ; MOV R5, #0 (sector 0)
  (arm-bus-write32 (+ irq-pa #x24) #xE5845008) ; STR R5, [R4, #0x08] (SDHC1_ARG)
  (arm-bus-write32 (+ irq-pa #x28) #xE59F5040) ; LDR R5, =113A0013h (CMD17|DATA|READ|BLKCNT|DMA)
  (arm-bus-write32 (+ irq-pa #x2C) #xE584500C) ; STR R5, [R4, #0x0C] (SDHC1_CMD)
  (arm-bus-write32 (+ irq-pa #x30) #xE5926400) ; LDR R6, [R2, #0x400] (first SDMA word)
  (arm-bus-write32 (+ irq-pa #x34) #xE5826004) ; STR R6, [R2, #0x04] (mailbox reply)
  (arm-bus-write32 (+ irq-pa #x38) #xE592800C) ; LDR R8, [R2, #0x0C] (arm_cnt)
  (arm-bus-write32 (+ irq-pa #x3C) #xE2888001) ; ADD R8, R8, #1
  (arm-bus-write32 (+ irq-pa #x40) #xE582800C) ; STR R8, [R2, #0x0C]
  (arm-bus-write32 (+ irq-pa #x44) #xE5801008) ; STR R1, [R0, #0x08] (HW_IPC_ARMMSG)
  (arm-bus-write32 (+ irq-pa #x48) #xE3A09035) ; MOV R9, #0x35 (IY1|IY2|Y1|W1C X1)
  (arm-bus-write32 (+ irq-pa #x4C) #xE580900C) ; STR R9, [R0, #0x0C] (HW_IPC_ARMCTRL)
  (arm-bus-write32 (+ irq-pa #x50) #xE3A09101) ; MOV R9, #0x40000000 (+hw-irq-ipc+)
  (arm-bus-write32 (+ irq-pa #x54) #xE5809038) ; STR R9, [R0, #0x38] (W1C HW_ARMIRQFLAG)
  (arm-bus-write32 (+ irq-pa #x58) #xE25EF004) ; SUBS PC, LR, #4
  (arm-bus-write32 (+ irq-pa #x5C) #x0D800000) ; literal: HW_IPC base
  (arm-bus-write32 (+ irq-pa #x60) #x40002000) ; literal: IPC VA
  (arm-bus-write32 (+ irq-pa #x64) #x0D080000) ; literal: HW_SDHC1 base
  (arm-bus-write32 (+ irq-pa #x68) #x10002400) ; literal: SDMA dst PA
  (arm-bus-write32 (+ irq-pa #x6C) #x00017040) ; literal: BLKCNT=1|BOUND=7|BLKSZ=64
  (arm-bus-write32 (+ irq-pa #x70) #x113A0013) ; literal: CMD17 READ|DMA

  ;; Broadway PPC32 external interrupt handler at PA 00000500h (real mode: MSR.DR=0).
  (sys.gc::gc-write32 #x00000500 #x3D400D00) ; lis r10, 0x0D00 (Hollywood PA)
  (sys.gc::gc-write32 #x00000504 #x816A0008) ; lwz r11, 8(r10) (HW_IPC_ARMMSG)
  (sys.gc::gc-write32 #x00000508 #x3D801000) ; lis r12, 0x1000 (MEM2 PA)
  (sys.gc::gc-write32 #x0000050C #x618C2000) ; ori r12, r12, 0x2000
  (sys.gc::gc-write32 #x00000510 #x81AC0004) ; lwz r13, 4(r12) (SDMA reply word)
  (sys.gc::gc-write32 #x00000514 #x91AC0020) ; stw r13, 0x20(r12) (log reply)
  (sys.gc::gc-write32 #x00000518 #x916C0030) ; stw r11, 0x30(r12) (log armmsg)
  (sys.gc::gc-write32 #x0000051C #x81CC0010) ; lwz r14, 0x10(r12) (irq_cnt)
  (sys.gc::gc-write32 #x00000520 #x39CE0001) ; addi r14, r14, 1
  (sys.gc::gc-write32 #x00000524 #x91CC0010) ; stw r14, 0x10(r12)
  (sys.gc::gc-write32 #x00000528 #x39A00036) ; li r13, 0x36 (IY1|IY2|W1C Y1|Y2)
  (sys.gc::gc-write32 #x0000052C #x91AA0004) ; stw r13, 4(r10) (HW_IPC_PPCCTRL)
  (sys.gc::gc-write32 #x00000530 #x3DA04000) ; lis r13, 0x4000 (+hw-irq-ipc+)
  (sys.gc::gc-write32 #x00000534 #x91AA0030) ; stw r13, 0x30(r10) (W1C HW_PPCIRQFLAG)
  (sys.gc::gc-write32 #x00000538 #x4C000064) ; rfi

  ;; Broadway PPC32 main program at PA 00004000h (VA 80004000h).
  (sys.gc::gc-write32 #x00004000 #x3C60CD00) ; lis r3, 0xCD00
  (sys.gc::gc-write32 #x00004004 #x3C80CC00) ; lis r4, 0xCC00
  (sys.gc::gc-write32 #x00004008 #x3CA04000) ; lis r5, 0x4000 (+hw-irq-ipc+)
  (sys.gc::gc-write32 #x0000400C #x90A30034) ; stw r5, 0x34(r3) (HW_PPCIRQMASK)
  (sys.gc::gc-write32 #x00004010 #x38A04000) ; li r5, 0x4000 (+int-acr+)
  (sys.gc::gc-write32 #x00004014 #x90A43004) ; stw r5, 0x3004(r4) (PI_INTMR)
  (sys.gc::gc-write32 #x00004018 #x3CC0D000) ; lis r6, 0xD000
  (sys.gc::gc-write32 #x0000401C #x60C62000) ; ori r6, r6, 0x2000 (mailbox VA)
  (sys.gc::gc-write32 #x00004020 #x3CE01000) ; lis r7, 0x1000
  (sys.gc::gc-write32 #x00004024 #x60E72000) ; ori r7, r7, 0x2000 (mailbox PA)
  (sys.gc::gc-write32 #x00004028 #x7CA000A6) ; mfmsr r5
  (sys.gc::gc-write32 #x0000402C #x60A58000) ; ori r5, r5, 0x8000 (MSR.EE)
  (sys.gc::gc-write32 #x00004030 #x7CA00124) ; mtmsr r5
  (sys.gc::gc-write32 #x00004034 #x90E30000) ; stw r7, 0(r3) (HW_IPC_PPCMSG)
  (sys.gc::gc-write32 #x00004038 #x38A00031) ; li r5, 0x31 (IY1|IY2|X1)
  (sys.gc::gc-write32 #x0000403C #x90A30004) ; stw r5, 4(r3) (HW_IPC_PPCCTRL)
  (sys.gc::gc-write32 #x00004040 #x81260010) ; lwz r9, 0x10(r6) (poll irq_cnt != 0)
  (sys.gc::gc-write32 #x00004044 #x2C090000) ; cmpwi r9, 0
  (sys.gc::gc-write32 #x00004048 #x4182FFF8) ; beq -8
  (sys.gc::gc-write32 #x0000404C #x48000000) ; b .

  ;; Boot Starlet from reset vector FFFF0000h (boot0 ROM active).
  (setf (arm-cpsr *starlet*) #xD3
        (arm-pc *starlet*) #xFFFF0000
        (arm-npc *starlet*) #xFFFF0004
        (sys.gc::ppu-pc sys.gc::*cpu*) #x80004000)
  (starlet-step-dual 320 2)

  (let ((sha-ok (if (= (starlet-mmio-read32 #x0D030008) exp-h0) 1 0))
        (boot0-off (if (= (starlet-boot0-active-p) 0) 1 0))
        (sd-blkreg (starlet-mmio-read32 #x0D080004)))
    (format t "full-chain: sha ~D boot0off ~D arm ~D irq ~D sd0 ~8,'0X blkreg ~8,'0X m ~8,'0X pflag ~X acr ~D h ~D faults ~D unknown ~D~%"
            sha-ok
            boot0-off
            (arm-bus-read32 (+ ipc-pa #x0C))
            (sys.gc::gc-read32 (+ ipc-pa #x10))
            (arm-bus-read32 (+ ipc-pa #x20))
            sd-blkreg
            (sys.gc::gc-read32 (+ ipc-pa #x30))
            sys.gc::*hw-ppc-irq-flag*
            (if (/= (logand sys.gc::*pi-cause* sys.gc::+int-acr+) 0) 1 0)
            (arm-halted *starlet*)
            *starlet-mmu-faults*
            sys.gc::*io-unknown-count*)))
