;;;; starlet_lle_batch65.lisp - Wii LLE Batch 65: Starlet IRQ-driven 4-device
;;;; Hollywood DMA pipeline (NAND + AES-128-CBC + SHA-1 + SDHC1) under 2-level
;;;; MMU, SDHC1 CMD17 readback verification, Broadway PPC <-> Starlet ARM926EJ-S
;;;; dual-CPU coupled IPC execution (starlet-step-dual), /dev/aes & /dev/sha
;;;; streaming/wrap guards, /dev/sdio/slot0 & /dev/usb/{ven,oh0,kbd} guards,
;;;; and HW_SRNPROT reset invariant.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

;; 1. Starlet IRQ-driven 4-device Hollywood DMA pipeline under 2-level MMU:
;;    NAND page 3 read -> AES-128-CBC encrypt -> SHA-1 compress -> SDHC1 CMD24 write
;;    all dispatched from inside Starlet's IRQ handler at VA 40001100h (L2 coarse).
;;    UNVERIFIED against live Hollywood boot/MMU/IRQ/NAND/AES/SHA/SDHC1 timing.
(gc-reset)
(starlet-reset)
(starlet-set-ipc-lle 1)
(sys.gc::hw-write32 #x034 sys.gc::+hw-irq-ipc+)
(starlet-mmio-write32 #x0D80018C #x1000) ; disable boot0 overlay at FFFF0000h

(let ((l1 #x10004000)
      (l2 #x10008000)
      (kern-pa #x10001000)
      (irq-pa #x10001100)
      (ipc-pa #x10002000)
      (nand-buf #x10002400)
      (aes-dst #x10002C00)
      (aes-dec #x10002C40)
      (sd-dst #x10003000)
      (b1 #x0D400100))
  ;; Little-endian L1 section + L2 coarse 4 KiB page table descriptors.
  (arm-bus-write32 (+ l1 (ash #x0D0 2)) #x0D000C02) ; 1 MiB identity Hollywood NAND/AES/SHA/SDHC MMIO
  (arm-bus-write32 (+ l1 (ash #x0D4 2)) #x0D400C02) ; 1 MiB identity SRAM
  (arm-bus-write32 (+ l1 (ash #x0D8 2)) #x0D800C02) ; 1 MiB identity Hollywood IPC/IRQ MMIO
  (arm-bus-write32 (+ l1 (ash #x100 2)) #x10000C02) ; 1 MiB identity MEM2
  (arm-bus-write32 (+ l1 (ash #xFFF 2)) #xFFF00C02) ; 1 MiB identity high vectors
  (arm-bus-write32 (+ l1 (ash #x400 2)) (logior l2 #x001)) ; coarse L2 for 40000000h..400FFFFFh
  (arm-bus-write32 (+ l2 4) #x10001FF2) ; VA 40001000h -> PA 10001000h (AP=3 RW)
  (arm-bus-write32 (+ l2 8) #x10002FF2) ; VA 40002000h -> PA 10002000h (AP=3 RW)

  ;; High IRQ vector at FFFF0018h (low SRAM offset 18h) -> VA 40001100h.
  (starlet-sram-write32 #x18 #xE51FF004) ; LDR PC, [PC, #-4]
  (starlet-sram-write32 #x1C #x40001100) ; IRQ handler VA

  ;; Seed NAND page 3 with 2048 deterministic bytes, clear destination buffers.
  (dotimes (i 2048)
    (starlet-nand-poke8 3 i (logand (+ #x50 i) #xFF))
    (arm-bus-write8 (+ nand-buf i) 0))
  (dotimes (i 16)
    (arm-bus-write8 (+ aes-dst i) 0)
    (arm-bus-write8 (+ aes-dec i) 0))
  (dotimes (i 512)
    (arm-bus-write8 (+ sd-dst i) 0))

  ;; Configure Hollywood NAND, AES, SHA, and SDHC1 DMA engines before IRQ.
  (starlet-mmio-write32 #x0D010008 0)        ; HW_NAND_ADDR0
  (starlet-mmio-write32 #x0D01000C 3)        ; HW_NAND_ADDR1 (page 3)
  (starlet-mmio-write32 #x0D010010 nand-buf) ; HW_NAND_DATABUF
  (dotimes (i 4)
    (starlet-mmio-write32 #x0D02000C (logior #x00010203 (ash i 24)))
    (starlet-mmio-write32 #x0D020010 (logior #x10203040 i)))
  (starlet-mmio-write32 #x0D020004 nand-buf) ; HW_AES_SRC
  (starlet-mmio-write32 #x0D020008 aes-dst)  ; HW_AES_DEST
  (starlet-mmio-write32 #x0D030004 nand-buf) ; HW_SHA_SRC
  (starlet-mmio-write32 #x0D030008 #x67452301)
  (starlet-mmio-write32 #x0D03000C #xEFCDAB89)
  (starlet-mmio-write32 #x0D030010 #x98BADCFE)
  (starlet-mmio-write32 #x0D030014 #x10325476)
  (starlet-mmio-write32 #x0D030018 #xC3D2E1F0)
  (starlet-mmio-write32 #x0D080000 nand-buf) ; HW_SDHC1_SYSADDR
  (starlet-mmio-write32 #x0D080004 #x00010200) ; 1 block x 512 bytes
  (starlet-mmio-write32 #x0D080008 0)        ; sector 0
  (starlet-mmio-write32 #x0D080034 #x03)     ; INT_STATUS_EN = CC|TC

  ;; Clear IPC dispatch counter at PA 10002100h.
  (arm-bus-write32 (+ ipc-pa #x100) 0)

  ;; Kernel idle loop at PA 10001000h (VA 40001000h).
  (arm-bus-write32 (+ kern-pa #x00) #xE3A00000) ; MOV R0, #0
  (arm-bus-write32 (+ kern-pa #x04) #xEE070F90) ; MCR p15, 0, R0, c7, c0, 4 (WFI)
  (arm-bus-write32 (+ kern-pa #x08) #xEAFFFFFD) ; B 40001000h

  ;; Multi-device DMA IRQ handler at PA 10001100h (VA 40001100h).
  (arm-bus-write32 (+ irq-pa #x00) #xE59F0088) ; LDR R0, =0D800000h (HW_IPC base)
  (arm-bus-write32 (+ irq-pa #x04) #xE5901000) ; LDR R1, [R0, #0x00] (HW_IPC_PPCMSG)
  (arm-bus-write32 (+ irq-pa #x08) #xE59F2084) ; LDR R2, =40002000h (IPC VA via L2)
  (arm-bus-write32 (+ irq-pa #x0C) #xE5923000) ; LDR R3, [R2, #0x00] (cmd)
  (arm-bus-write32 (+ irq-pa #x10) #xE59F4080) ; LDR R4, =0D010000h (HW_NAND base)
  (arm-bus-write32 (+ irq-pa #x14) #xE59F5080) ; LDR R5, =90300800h (EXEC|RD|CMD30|2048B)
  (arm-bus-write32 (+ irq-pa #x18) #xE5845000) ; STR R5, [R4, #0x00] (NAND page 3 read)
  (arm-bus-write32 (+ irq-pa #x1C) #xE59F407C) ; LDR R4, =0D020000h (HW_AES base)
  (arm-bus-write32 (+ irq-pa #x20) #xE59F507C) ; LDR R5, =90000000h (EXEC|CRYPT|enc|16B)
  (arm-bus-write32 (+ irq-pa #x24) #xE5845000) ; STR R5, [R4, #0x00] (AES encrypt DMA)
  (arm-bus-write32 (+ irq-pa #x28) #xE59F4078) ; LDR R4, =0D030000h (HW_SHA base)
  (arm-bus-write32 (+ irq-pa #x2C) #xE3A05102) ; MOV R5, #0x80000000 (EXEC|1 block)
  (arm-bus-write32 (+ irq-pa #x30) #xE5845000) ; STR R5, [R4, #0x00] (SHA-1 compress DMA)
  (arm-bus-write32 (+ irq-pa #x34) #xE5946008) ; LDR R6, [R4, #0x08] (HW_SHA_H0)
  (arm-bus-write32 (+ irq-pa #x38) #xE59F406C) ; LDR R4, =0D080000h (HW_SDHC1 base)
  (arm-bus-write32 (+ irq-pa #x3C) #xE59F506C) ; LDR R5, =18200001h (CMD24|DATA|DMA_EN)
  (arm-bus-write32 (+ irq-pa #x40) #xE584500C) ; STR R5, [R4, #0x0C] (SDHC1 write DMA)
  (arm-bus-write32 (+ irq-pa #x44) #xE592A400) ; LDR R10, [R2, #0x400] (nand-buf word 0)
  (arm-bus-write32 (+ irq-pa #x48) #xE3A07008) ; MOV R7, #8 (IPC_REPLY)
  (arm-bus-write32 (+ irq-pa #x4C) #xE5827000) ; STR R7, [R2, #0x00] (reply header)
  (arm-bus-write32 (+ irq-pa #x50) #xE5826004) ; STR R6, [R2, #0x04] (reply result = H0)
  (arm-bus-write32 (+ irq-pa #x54) #xE582A008) ; STR R10, [R2, #0x08] (nand word 0)
  (arm-bus-write32 (+ irq-pa #x58) #xE5928100) ; LDR R8, [R2, #0x100] (dispatch cnt)
  (arm-bus-write32 (+ irq-pa #x5C) #xE2888001) ; ADD R8, R8, #1
  (arm-bus-write32 (+ irq-pa #x60) #xE5828100) ; STR R8, [R2, #0x100]
  (arm-bus-write32 (+ irq-pa #x64) #xE5801008) ; STR R1, [R0, #0x08] (HW_IPC_ARMMSG)
  (arm-bus-write32 (+ irq-pa #x68) #xE3A09037) ; MOV R9, #0x37 (IY1|IY2|Y1|Y2|W1C X1)
  (arm-bus-write32 (+ irq-pa #x6C) #xE580900C) ; STR R9, [R0, #0x0C] (HW_IPC_ARMCTRL)
  (arm-bus-write32 (+ irq-pa #x70) #xE3A09101) ; MOV R9, #0x40000000 (+hw-irq-ipc+)
  (arm-bus-write32 (+ irq-pa #x74) #xE5809038) ; STR R9, [R0, #0x38] (W1C HW_ARMIRQFLAG)
  (arm-bus-write32 (+ irq-pa #x78) #xE25EF004) ; SUBS PC, LR, #4
  (arm-bus-write32 (+ irq-pa #x7C) #xE1A00000) ; NOP
  (arm-bus-write32 (+ irq-pa #x80) #xE1A00000) ; NOP
  (arm-bus-write32 (+ irq-pa #x84) #xE1A00000) ; NOP
  (arm-bus-write32 (+ irq-pa #x88) #xE1A00000) ; NOP
  (arm-bus-write32 (+ irq-pa #x8C) #xE1A00000) ; NOP
  (arm-bus-write32 (+ irq-pa #x90) #x0D800000) ; literal: HW_IPC base
  (arm-bus-write32 (+ irq-pa #x94) #x40002000) ; literal: IPC VA
  (arm-bus-write32 (+ irq-pa #x98) #x0D010000) ; literal: HW_NAND base
  (arm-bus-write32 (+ irq-pa #x9C) #x90300800) ; literal: NAND EXEC|RD|CMD30|2048B
  (arm-bus-write32 (+ irq-pa #xA0) #x0D020000) ; literal: HW_AES base
  (arm-bus-write32 (+ irq-pa #xA4) #x90000000) ; literal: AES EXEC|CRYPT|enc|16B
  (arm-bus-write32 (+ irq-pa #xA8) #x0D030000) ; literal: HW_SHA base
  (arm-bus-write32 (+ irq-pa #xAC) #x0D080000) ; literal: HW_SDHC1 base
  (arm-bus-write32 (+ irq-pa #xB0) #x18200001) ; literal: SDHC1 CMD24|DATA|DMA_EN

  ;; Boot trampoline in SRAM (0D400100h): enable MMU, IPC IRQ, unmask CPSR.I, BX VA 40001000h.
  (arm-bus-write32 (+ b1 #x00) #xE59F0038) ; LDR R0, =10004000h (TTBR0)
  (arm-bus-write32 (+ b1 #x04) #xEE020F10) ; MCR p15, 0, R0, c2, c0, 0
  (arm-bus-write32 (+ b1 #x08) #xE3A00001) ; MOV R0, #1 (domain 0 client)
  (arm-bus-write32 (+ b1 #x0C) #xEE030F10) ; MCR p15, 0, R0, c3, c0, 0
  (arm-bus-write32 (+ b1 #x10) #xEE110F10) ; MRC p15, 0, R0, c1, c0, 0
  (arm-bus-write32 (+ b1 #x14) #xE3800001) ; ORR R0, R0, #1 (SCTLR.M = 1)
  (arm-bus-write32 (+ b1 #x18) #xEE010F10) ; MCR p15, 0, R0, c1, c0, 0
  (arm-bus-write32 (+ b1 #x1C) #xE59F0020) ; LDR R0, =0D800000h (HW_IPC base)
  (arm-bus-write32 (+ b1 #x20) #xE3A01030) ; MOV R1, #0x30 (IY1|IY2)
  (arm-bus-write32 (+ b1 #x24) #xE580100C) ; STR R1, [R0, #0x0C] (HW_IPC_ARMCTRL)
  (arm-bus-write32 (+ b1 #x28) #xE3A01101) ; MOV R1, #0x40000000 (+hw-irq-ipc+)
  (arm-bus-write32 (+ b1 #x2C) #xE580103C) ; STR R1, [R0, #0x3C] (HW_ARMIRQMASK)
  (arm-bus-write32 (+ b1 #x30) #xE321F053) ; MSR CPSR_c, #0x53 (SVC, IRQ enabled)
  (arm-bus-write32 (+ b1 #x34) #xE59F000C) ; LDR R0, =40001000h (kernel idle VA)
  (arm-bus-write32 (+ b1 #x38) #xE12FFF10) ; BX R0
  (arm-bus-write32 (+ b1 #x3C) #xEAFFFFFE) ; B .
  (arm-bus-write32 (+ b1 #x40) #x10004000) ; literal: TTBR0
  (arm-bus-write32 (+ b1 #x44) #x0D800000) ; literal: HW_IPC base
  (arm-bus-write32 (+ b1 #x48) #x40001000) ; literal: kernel idle VA

  (setf (arm-cpsr *starlet*) #xD3
        (arm-pc *starlet*) b1
        (arm-npc *starlet*) (+ b1 4))
  (starlet-step 17)
  (let ((hpre (arm-halted *starlet*)))
    ;; Trigger IPC request -> Starlet runs NAND + AES + SHA + SDHC1 inside IRQ.
    (arm-bus-write32 (+ ipc-pa #x00) 6)
    (arm-bus-write32 (+ ipc-pa #x04) 0)
    (arm-bus-write32 (+ ipc-pa #x08) 0)
    (sys.gc::hw-write32 #x000 ipc-pa)
    (sys.gc::hw-write32 #x004 #x31)
    (starlet-step 48)
    (let ((r-hdr (arm-bus-read32 (+ ipc-pa #x00)))
          (r-sha (arm-bus-read32 (+ ipc-pa #x04)))
          (r-nw0 (arm-bus-read32 (+ ipc-pa #x08)))
          (r-cnt (arm-bus-read32 (+ ipc-pa #x100)))
          (aes-chg (if (/= (arm-bus-read32 aes-dst) (arm-bus-read32 nand-buf)) 1 0))
          (sha-chg (if (/= (arm-bus-read32 (+ ipc-pa #x04)) #x67452301) 1 0))
          (sd-ist (starlet-mmio-read32 #x0D080030)))
      ;; 2. Verify SDHC1 CMD17 readback, AES-128-CBC decrypt, and SHA-1 repeatability.
      (starlet-mmio-write32 #x0D080000 sd-dst)
      (starlet-mmio-write32 #x0D080004 #x00010200)
      (starlet-mmio-write32 #x0D080008 0)
      (starlet-mmio-write32 #x0D08000C #x11200011) ; CMD17|DATA|DIR_READ|DMA_EN
      (let ((sd-diff 0)
            (dec-diff 0))
        (dotimes (i 512)
          (when (/= (arm-bus-read8 (+ sd-dst i)) (arm-bus-read8 (+ nand-buf i)))
            (setq sd-diff 1)))
        (starlet-mmio-write32 #x0D020004 aes-dst)
        (starlet-mmio-write32 #x0D020008 aes-dec)
        (starlet-mmio-write32 #x0D020000 #x98000000) ; EXEC|CRYPT|DECRYPT|16B
        (dotimes (i 16)
          (when (/= (arm-bus-read8 (+ aes-dec i)) (arm-bus-read8 (+ nand-buf i)))
            (setq dec-diff 1)))
        (starlet-mmio-write32 #x0D030004 nand-buf)
        (starlet-mmio-write32 #x0D030008 #x67452301)
        (starlet-mmio-write32 #x0D03000C #xEFCDAB89)
        (starlet-mmio-write32 #x0D030010 #x98BADCFE)
        (starlet-mmio-write32 #x0D030014 #x10325476)
        (starlet-mmio-write32 #x0D030018 #xC3D2E1F0)
        (starlet-mmio-write32 #x0D030000 #x80000000)
        (let ((sha-same (if (= (starlet-mmio-read32 #x0D030008) r-sha) 1 0)))
          (format t "multi-dma-pipe: h ~D/~D hdr ~D cnt ~D nw0 ~8,'0X aes ~D dec ~D sha ~D/~D sd ~D ist ~X cpsr ~X~%"
                  hpre (arm-halted *starlet*) r-hdr r-cnt r-nw0
                  aes-chg dec-diff sha-chg sha-same sd-diff sd-ist (arm-cpsr *starlet*)))))))

;; 3. Real Broadway PPC <-> Starlet ARM926EJ-S dual-CPU coupled IPC via starlet-step-dual.
;;    Starlet releases Broadway from reset, enables IPC IRQ, enters WFI.
;;    Broadway writes PPCMSG=10004000h, rings PPCCTRL=31h, polls reply done flag.
;;    UNVERIFIED against live Hollywood dual-CPU cycle ratio.
(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)
(sys.gc::hw-write32 #x18C #x1000) ; disable boot0 overlay
(setf (aref (arm-cp15 *starlet*) +cp15-control+)
      (logior (aref (arm-cp15 *starlet*) +cp15-control+) #x80)) ; SCTLR.B = 1 (BE)
(sys.gc::hw-write32 #x194 (logandc2 #xFFFFFFFF #x30)) ; hold Broadway in reset
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)

;; Starlet vectors + reset release + IRQ XOR reply handler in SRAM.
(starlet-sram-write32 #x00 #xEA00000E) ; B #x40
(starlet-sram-write32 #x18 #xEA000018) ; B #x80
(starlet-sram-write32 #x40 #xE59F0028) ; LDR R0, =0D800000h
(starlet-sram-write32 #x44 #xE3A01030) ; MOV R1, #0x30
(starlet-sram-write32 #x48 #xE580100C) ; STR R1, [R0, #0x0C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x4C #xE3A01101) ; MOV R1, #0x40000000
(starlet-sram-write32 #x50 #xE580103C) ; STR R1, [R0, #0x3C] (HW_ARMIRQMASK)
(starlet-sram-write32 #x54 #xE321F053) ; MSR CPSR_c, #0x53
(starlet-sram-write32 #x58 #xE5901194) ; LDR R1, [R0, #0x194] (HW_RESETS)
(starlet-sram-write32 #x5C #xE3811030) ; ORR R1, R1, #0x30 (release Broadway)
(starlet-sram-write32 #x60 #xE5801194) ; STR R1, [R0, #0x194]
(starlet-sram-write32 #x64 #xE3A00000) ; MOV R0, #0
(starlet-sram-write32 #x68 #xEE070F90) ; WFI
(starlet-sram-write32 #x6C #xEAFFFFFD) ; B #x68
(starlet-sram-write32 #x70 #x0D800000) ; literal: HW_IPC base

(starlet-sram-write32 #x80 #xE59F0038) ; LDR R0, =0D800000h
(starlet-sram-write32 #x84 #xE5901000) ; LDR R1, [R0, #0x00] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x88 #xE5912000) ; LDR R2, [R1, #0x00] (payload)
(starlet-sram-write32 #x8C #xE59F3030) ; LDR R3, =CAFEBABEh
(starlet-sram-write32 #x90 #xE0222003) ; EOR R2, R2, R3
(starlet-sram-write32 #x94 #xE5812004) ; STR R2, [R1, #0x04] (reply)
(starlet-sram-write32 #x98 #xE3A02001) ; MOV R2, #1
(starlet-sram-write32 #x9C #xE5812008) ; STR R2, [R1, #0x08] (done = 1)
(starlet-sram-write32 #xA0 #xE5801008) ; STR R1, [R0, #0x08] (HW_IPC_ARMMSG)
(starlet-sram-write32 #xA4 #xE3A03037) ; MOV R3, #0x37
(starlet-sram-write32 #xA8 #xE580300C) ; STR R3, [R0, #0x0C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #xAC #xE3A03101) ; MOV R3, #0x40000000
(starlet-sram-write32 #xB0 #xE5803038) ; STR R3, [R0, #0x38] (W1C HW_ARMIRQFLAG)
(starlet-sram-write32 #xB4 #xE25EF004) ; SUBS PC, LR, #4
(starlet-sram-write32 #xB8 #xE1A00000) ; NOP
(starlet-sram-write32 #xBC #xE1A00000) ; NOP
(starlet-sram-write32 #xC0 #x0D800000) ; literal: HW_IPC base
(starlet-sram-write32 #xC4 #xCAFEBABE) ; literal: XOR key

;; MEM2 IPC mailbox.
(sys.gc::gc-write32 #x10004000 #x12345678)
(sys.gc::gc-write32 #x10004004 0)
(sys.gc::gc-write32 #x10004008 0)

;; Broadway PPC32 program at PA 00004000h (VA 80004000h) — pure static-Lisp machine words.
(sys.gc::gc-write32 #x00004000 #x3C60CD00) ; lis r3, 0xCD00 (Hollywood uncached)
(sys.gc::gc-write32 #x00004004 #x3C801000) ; lis r4, 0x1000
(sys.gc::gc-write32 #x00004008 #x60844000) ; ori r4, r4, 0x4000 (IPC PA)
(sys.gc::gc-write32 #x0000400C #x90830000) ; stw r4, 0(r3) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00004010 #x38A00031) ; li  r5, 0x31 (IY1|IY2|X1)
(sys.gc::gc-write32 #x00004014 #x90A30004) ; stw r5, 4(r3) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00004018 #x3CC0D000) ; lis r6, 0xD000 (MEM2 uncached)
(sys.gc::gc-write32 #x0000401C #x60C64000) ; ori r6, r6, 0x4000
(sys.gc::gc-write32 #x00004020 #x80E60008) ; lwz r7, 8(r6) (poll done flag)
(sys.gc::gc-write32 #x00004024 #x2C070000) ; cmpwi r7, 0
(sys.gc::gc-write32 #x00004028 #x4182FFF8) ; beq -8
(sys.gc::gc-write32 #x0000402C #x48000000) ; b .

(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80004000)
(starlet-step-dual 128 2)
(format t "dual-cpu-ipc: rst ~D reply ~8,'0X done ~D armmsg ~8,'0X halted ~D~%"
        (if (sys.gc::hw-ppc-in-reset-p) 1 0)
        (sys.gc::gc-read32 #x10004004)
        (sys.gc::gc-read32 #x10004008)
        (sys.gc::hw-read32 #x008)
        (arm-halted *starlet*))

;; 4. /dev/aes & /dev/sha streaming & wrap/alignment guards.
;; UNVERIFIED exact hardware error codes for wrapping/unaligned crypto IPC pointers.
(gc-reset)
(sys.gc::ios-crypto-reset)
(let ((vec #x10047000)
      (src #x10047100)
      (key #x10047140)
      (dst #x10047180)
      (iv  #x100471C0)
      (ctx #x10047200)
      (dig #x10047240))
  (dotimes (i 16)
    (sys.gc::gc-write8 (+ src i) (logand (+ #x21 i) #xFF))
    (sys.gc::gc-write8 (+ key i) (logand (+ #x77 i) #xFF))
    (sys.gc::gc-write8 (+ iv i) (logand (+ #x11 i) #xFF)))
  (sys.gc::gc-write32 vec src)
  (sys.gc::gc-write32 (+ vec 4) 15) ; unaligned length
  (sys.gc::gc-write32 (+ vec 8) key)
  (sys.gc::gc-write32 (+ vec 12) 16)
  (sys.gc::gc-write32 (+ vec 16) dst)
  (sys.gc::gc-write32 (+ vec 20) 16)
  (sys.gc::gc-write32 (+ vec 24) iv)
  (sys.gc::gc-write32 (+ vec 28) 16)
  (let ((a-badlen (sys.gc::ios-aes-ioctlv 2 2 2 vec)))
    (sys.gc::gc-write32 (+ vec 4) 16)
    (sys.gc::gc-write32 (+ vec 8) #xFFFFFFF8) ; wrap key ptr
    (let ((a-wrapk (sys.gc::ios-aes-ioctlv 2 2 2 vec)))
      (sys.gc::gc-write32 (+ vec 8) key)
      (sys.gc::gc-write32 (+ vec 24) #xFFFFFFF8) ; wrap iv ptr
      (let ((a-wrapiv (sys.gc::ios-aes-ioctlv 2 2 2 vec)))
        ;; SHA init -> bad align update -> wrap ctx -> wrap digest
        (sys.gc::gc-write32 vec ctx)
        (sys.gc::gc-write32 (+ vec 4) 28)
        (let ((s-init (sys.gc::ios-sha-ioctlv 0 0 1 vec)))
          (sys.gc::gc-write32 vec src)
          (sys.gc::gc-write32 (+ vec 4) 10) ; not multiple of 64
          (sys.gc::gc-write32 (+ vec 8) ctx)
          (sys.gc::gc-write32 (+ vec 12) 28)
          (let ((s-badlen (sys.gc::ios-sha-ioctlv 1 1 1 vec)))
            (sys.gc::gc-write32 (+ vec 8) #xFFFFFFF0) ; wrap ctx
            (let ((s-wrapc (sys.gc::ios-sha-ioctlv 0 0 1 vec)))
              (sys.gc::gc-write32 (+ vec 8) ctx)
              (sys.gc::gc-write32 (+ vec 16) #xFFFFFFF0) ; wrap dig
              (sys.gc::gc-write32 (+ vec 20) 20)
              (let ((s-wrapd (sys.gc::ios-sha-ioctlv 2 1 2 vec)))
                (format t "ios-crypto-guards: aes ~X/~X/~X sha ~D/~X/~X/~X~%"
                        a-badlen a-wrapk a-wrapiv
                        s-init s-badlen s-wrapc s-wrapd)))))))))

;; 5. /dev/sdio/slot0, /dev/usb/ven (USBv5), /dev/usb/oh0 & /dev/usb/kbd guards.
(gc-reset)
(sys.gc::ios-sdio-reset)
(let ((in #x10048000)
      (out #x10048040))
  (let ((sd-st-r (sys.gc::ios-sdio-ioctl #x0B 0 0 out 4))
        (sd-st-v (sys.gc::gc-read32 out))
        (sd-cmd (sys.gc::ios-sdio-ioctl #x07 0 0 0 0))
        (sd-wrap (sys.gc::ios-sdio-ioctl #x0B 0 0 #xFFFFFFFE 4)))
    (sys.gc::gc-write32 in #x2C)
    (sys.gc::gc-write32 (+ in 12) 4)
    (let ((sd-clk-r (sys.gc::ios-sdio-ioctl #x02 in 16 out 4))
          (sd-clk-bit (if (/= (logand (sys.gc::gc-read32 out) 2) 0) 1 0))
          (v5-ver-r (sys.gc::ios-usbv5-ioctl 0 #x00 out 4))
          (v5-ver (sys.gc::gc-read32 out))
          (v5-dc1 (sys.gc::ios-usbv5-ioctl 0 #x01 out 16))
          (v5-dc2 (sys.gc::ios-usbv5-ioctl 0 #x01 out 16))
          (v5-wrap (sys.gc::ios-usbv5-ioctl 0 #x00 #xFFFFFFFE 4))
          (kbd-q (sys.gc::ios-kbd-push-event 2 1 #x04 0))
          (kbd-r (sys.gc::ios-kbd-read out 16))
          (kbd-short (sys.gc::ios-kbd-read out 8)))
      (format t "ios-sdio-usb: sd ~D/~D/~X/~X/~D/~D v5 ~D/~8,'0X/~D/~X/~X kbd ~D/~D/~X~%"
              sd-st-r sd-st-v sd-cmd sd-wrap sd-clk-r sd-clk-bit
              v5-ver-r v5-ver v5-dc1 v5-dc2 v5-wrap
              kbd-q kbd-r kbd-short))))

;; 6. HW_SRNPROT reset invariant (bit 5 = 1 = low SRAM bank) and zero unknown IO errors.
(gc-reset)
(starlet-reset)
(format t "srnprot-err: srnprot ~X bank ~D unknown ~D~%"
        sys.gc::*hw-srnprot*
        (if (/= (logand sys.gc::*hw-srnprot* #x20) 0) 1 0)
        sys.gc::*io-unknown-count*)
