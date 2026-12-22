;;;; starlet_lle_batch67.lisp - Wii LLE Batch 67: coupled Broadway PPC <-> Starlet
;;;; ARM926EJ-S dual-CPU IPC with BOTH Starlet 2-level MMU (SCTLR.M=1, high vector
;;;; FFFF0018h, L1 sections + L2 coarse 4 KiB pages, WFI) AND Broadway external IRQ
;;;; (0x500 real mode, rfi) plus Hollywood AES-128-CBC + SHA-1 DMA offload inside
;;;; Starlet's MMU-mapped IRQ handler via starlet-step-dual; ARMv5TEJ Fine L2 1 KiB
;;;; tiny page (uncached in 4 KiB TLB) & translation fault; SCTLR.A alignment abort;
;;;; boot0 ROM read-only protection; and starlet-reset invariants.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

;; 1. Coupled Broadway PPC32 <-> Starlet ARM926EJ-S with 2-level MMU enabled,
;;    real Broadway 0x500 external IRQ (MSR.DR=0 real mode), and Hollywood
;;    AES-128-CBC + SHA-1 DMA offload executed inside Starlet's MMU-mapped IRQ
;;    handler at VA 40001100h -> PA 10001100h.
;;    UNVERIFIED against live Hollywood dual-CPU cycle ratio and IRQ latency.
(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)
(sys.gc::hw-write32 #x18C #x1000) ; disable boot0 overlay at FFFF0000h
(sys.gc::hw-write32 #x194 (logandc2 #xFFFFFFFF #x30)) ; hold Broadway in reset
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)

(let ((l1 #x10004000)
      (l2 #x10008000)
      (kern-pa #x10001000)
      (irq-pa #x10001100)
      (ipc-pa #x10002000)
      (aes-src #x10002200)
      (aes-dst #x10002240)
      (aes-dec #x10002280)
      (sha-src #x10002300)
      (b1 #x0D400100))
  ;; Little-endian L1 section + L2 coarse 4 KiB page table descriptors.
  (arm-bus-write32 (+ l1 (ash #x0D0 2)) #x0D000C02) ; 1 MiB identity Hollywood AES/SHA MMIO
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

  ;; Seed AES key, IV, plaintext (16 bytes), and SHA-1 block (64 bytes).
  (dotimes (i 4)
    (starlet-mmio-write32 #x0D02000C (logior #x00010203 (ash i 24)))
    (starlet-mmio-write32 #x0D020010 (logior #x10203040 i)))
  (dotimes (i 16)
    (arm-bus-write8 (+ aes-src i) (logand (+ #xA0 i) #xFF))
    (arm-bus-write8 (+ aes-dst i) 0)
    (arm-bus-write8 (+ aes-dec i) 0))
  (dotimes (i 64)
    (arm-bus-write8 (+ sha-src i) (logand (+ #x30 i) #xFF)))
  (starlet-mmio-write32 #x0D020004 aes-src)
  (starlet-mmio-write32 #x0D020008 aes-dst)
  (starlet-mmio-write32 #x0D030004 sha-src)
  (starlet-mmio-write32 #x0D030008 #x67452301)
  (starlet-mmio-write32 #x0D03000C #xEFCDAB89)
  (starlet-mmio-write32 #x0D030010 #x98BADCFE)
  (starlet-mmio-write32 #x0D030014 #x10325476)
  (starlet-mmio-write32 #x0D030018 #xC3D2E1F0)

  ;; Clear IPC mailbox & logs at PA 10002000h..1000203Fh.
  (dotimes (i 16)
    (sys.gc::gc-write32 (+ ipc-pa (ash i 2)) 0))

  ;; Starlet kernel idle loop at PA 10001000h (VA 40001000h).
  (arm-bus-write32 (+ kern-pa #x00) #xE3A00000) ; MOV R0, #0
  (arm-bus-write32 (+ kern-pa #x04) #xEE070F90) ; WFI
  (arm-bus-write32 (+ kern-pa #x08) #xEAFFFFFD) ; B 40001000h

  ;; Starlet MMU-mapped IRQ handler at PA 10001100h (VA 40001100h).
  (arm-bus-write32 (+ irq-pa #x00) #xE59F0058) ; LDR R0, =0D800000h (HW_IPC base)
  (arm-bus-write32 (+ irq-pa #x04) #xE5901000) ; LDR R1, [R0, #0x00] (HW_IPC_PPCMSG)
  (arm-bus-write32 (+ irq-pa #x08) #xE59F2054) ; LDR R2, =40002000h (IPC VA via L2)
  (arm-bus-write32 (+ irq-pa #x0C) #xE59F4054) ; LDR R4, =0D020000h (HW_AES base)
  (arm-bus-write32 (+ irq-pa #x10) #xE59F5054) ; LDR R5, =90000000h (EXEC|CRYPT|enc|16B)
  (arm-bus-write32 (+ irq-pa #x14) #xE5845000) ; STR R5, [R4, #0x00] (HW_AES_CTRL)
  (arm-bus-write32 (+ irq-pa #x18) #xE59F4050) ; LDR R4, =0D030000h (HW_SHA base)
  (arm-bus-write32 (+ irq-pa #x1C) #xE3A05102) ; MOV R5, #0x80000000 (EXEC|1 block)
  (arm-bus-write32 (+ irq-pa #x20) #xE5845000) ; STR R5, [R4, #0x00] (HW_SHA_CTRL)
  (arm-bus-write32 (+ irq-pa #x24) #xE5946008) ; LDR R6, [R4, #0x08] (HW_SHA_H0)
  (arm-bus-write32 (+ irq-pa #x28) #xE5826004) ; STR R6, [R2, #0x04] (reply = H0)
  (arm-bus-write32 (+ irq-pa #x2C) #xE592800C) ; LDR R8, [R2, #0x0C] (arm_cnt)
  (arm-bus-write32 (+ irq-pa #x30) #xE2888001) ; ADD R8, R8, #1
  (arm-bus-write32 (+ irq-pa #x34) #xE582800C) ; STR R8, [R2, #0x0C]
  (arm-bus-write32 (+ irq-pa #x38) #xE5801008) ; STR R1, [R0, #0x08] (HW_IPC_ARMMSG)
  (arm-bus-write32 (+ irq-pa #x3C) #xE3A09035) ; MOV R9, #0x35 (IY1|IY2|Y1|W1C X1)
  (arm-bus-write32 (+ irq-pa #x40) #xE580900C) ; STR R9, [R0, #0x0C] (HW_IPC_ARMCTRL)
  (arm-bus-write32 (+ irq-pa #x44) #xE3A09101) ; MOV R9, #0x40000000 (+hw-irq-ipc+)
  (arm-bus-write32 (+ irq-pa #x48) #xE5809038) ; STR R9, [R0, #0x38] (W1C HW_ARMIRQFLAG)
  (arm-bus-write32 (+ irq-pa #x4C) #xE25EF004) ; SUBS PC, LR, #4
  (arm-bus-write32 (+ irq-pa #x50) #xE1A00000) ; NOP
  (arm-bus-write32 (+ irq-pa #x54) #xE1A00000) ; NOP
  (arm-bus-write32 (+ irq-pa #x58) #xE1A00000) ; NOP
  (arm-bus-write32 (+ irq-pa #x5C) #xE1A00000) ; NOP
  (arm-bus-write32 (+ irq-pa #x60) #x0D800000) ; literal: HW_IPC base
  (arm-bus-write32 (+ irq-pa #x64) #x40002000) ; literal: IPC VA
  (arm-bus-write32 (+ irq-pa #x68) #x0D020000) ; literal: HW_AES base
  (arm-bus-write32 (+ irq-pa #x6C) #x90000000) ; literal: HW_AES_CTRL
  (arm-bus-write32 (+ irq-pa #x70) #x0D030000) ; literal: HW_SHA base

  ;; Boot trampoline in SRAM (0D400100h): enable MMU, IPC IRQ, unmask CPSR.I,
  ;; release Broadway from reset, and jump to VA 40001000h.
  (arm-bus-write32 (+ b1 #x00) #xE59F0048) ; LDR R0, =10004000h (TTBR0)
  (arm-bus-write32 (+ b1 #x04) #xEE020F10) ; MCR p15, 0, R0, c2, c0, 0
  (arm-bus-write32 (+ b1 #x08) #xE3A00001) ; MOV R0, #1 (domain 0 client)
  (arm-bus-write32 (+ b1 #x0C) #xEE030F10) ; MCR p15, 0, R0, c3, c0, 0
  (arm-bus-write32 (+ b1 #x10) #xEE110F10) ; MRC p15, 0, R0, c1, c0, 0
  (arm-bus-write32 (+ b1 #x14) #xE3800001) ; ORR R0, R0, #1 (SCTLR.M = 1)
  (arm-bus-write32 (+ b1 #x18) #xEE010F10) ; MCR p15, 0, R0, c1, c0, 0
  (arm-bus-write32 (+ b1 #x1C) #xE59F0030) ; LDR R0, =0D800000h (HW_IPC base)
  (arm-bus-write32 (+ b1 #x20) #xE3A01030) ; MOV R1, #0x30 (IY1|IY2)
  (arm-bus-write32 (+ b1 #x24) #xE580100C) ; STR R1, [R0, #0x0C] (HW_IPC_ARMCTRL)
  (arm-bus-write32 (+ b1 #x28) #xE3A01101) ; MOV R1, #0x40000000 (+hw-irq-ipc+)
  (arm-bus-write32 (+ b1 #x2C) #xE580103C) ; STR R1, [R0, #0x3C] (HW_ARMIRQMASK)
  (arm-bus-write32 (+ b1 #x30) #xE321F053) ; MSR CPSR_c, #0x53 (SVC, IRQ enabled)
  (arm-bus-write32 (+ b1 #x34) #xE5901194) ; LDR R1, [R0, #0x194] (HW_RESETS)
  (arm-bus-write32 (+ b1 #x38) #xE3811030) ; ORR R1, R1, #0x30 (release Broadway)
  (arm-bus-write32 (+ b1 #x3C) #xE5801194) ; STR R1, [R0, #0x194]
  (arm-bus-write32 (+ b1 #x40) #xE59F0010) ; LDR R0, =40001000h (kernel idle VA)
  (arm-bus-write32 (+ b1 #x44) #xE12FFF10) ; BX R0
  (arm-bus-write32 (+ b1 #x48) #xEAFFFFFE) ; B .
  (arm-bus-write32 (+ b1 #x4C) #xE1A00000) ; NOP
  (arm-bus-write32 (+ b1 #x50) #x10004000) ; literal: TTBR0
  (arm-bus-write32 (+ b1 #x54) #x0D800000) ; literal: HW_IPC base
  (arm-bus-write32 (+ b1 #x58) #x40001000) ; literal: kernel idle VA

  ;; Broadway PPC32 external interrupt handler at PA 00000500h (real mode: MSR.DR=0).
  (sys.gc::gc-write32 #x00000500 #x3D400D00) ; lis r10, 0x0D00 (Hollywood PA)
  (sys.gc::gc-write32 #x00000504 #x816A0008) ; lwz r11, 8(r10) (HW_IPC_ARMMSG)
  (sys.gc::gc-write32 #x00000508 #x3D801000) ; lis r12, 0x1000 (MEM2 PA)
  (sys.gc::gc-write32 #x0000050C #x618C2000) ; ori r12, r12, 0x2000
  (sys.gc::gc-write32 #x00000510 #x81AC0004) ; lwz r13, 4(r12) (reply bytes)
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

  (setf (arm-cpsr *starlet*) #xD3
        (arm-pc *starlet*) b1
        (arm-npc *starlet*) (+ b1 4)
        (sys.gc::ppu-pc sys.gc::*cpu*) #x80004000)
  (starlet-step-dual 256 2)

  ;; Decrypt aes-dst -> aes-dec with the same key/IV and verify round-trip.
  (let ((aes-chg (if (/= (arm-bus-read32 aes-dst) (arm-bus-read32 aes-src)) 1 0))
        (decdiff 0))
    (starlet-mmio-write32 #x0D020004 aes-dst)
    (starlet-mmio-write32 #x0D020008 aes-dec)
    (starlet-mmio-write32 #x0D020000 #x98000000) ; EXEC|CRYPT|decrypt|16B
    (dotimes (i 16)
      (when (/= (arm-bus-read8 (+ aes-src i)) (arm-bus-read8 (+ aes-dec i)))
        (setq decdiff (+ decdiff 1))))
    (format t "dual-mmu-crypto: arm ~D irq ~D h0 ~8,'0X m ~8,'0X aes ~D decdiff ~D pflag ~X acr ~D h ~D faults ~D~%"
            (arm-bus-read32 (+ ipc-pa #x0C))
            (sys.gc::gc-read32 (+ ipc-pa #x10))
            (arm-bus-read32 (+ ipc-pa #x20))
            (sys.gc::gc-read32 (+ ipc-pa #x30))
            aes-chg
            decdiff
            sys.gc::*hw-ppc-irq-flag*
            (if (/= (logand sys.gc::*pi-cause* sys.gc::+int-acr+) 0) 1 0)
            (arm-halted *starlet*)
            *starlet-mmu-faults*)))

;; 2. ARMv5TEJ Fine L2 1 KiB tiny page (never cached in 4 KiB TLB) & translation fault.
;;    UNVERIFIED against live ARM926EJ-S hardware.
(gc-reset)
(starlet-reset)
(let ((l1 #x10004000)
      (l2 #x10008000))
  (arm-bus-write32 (+ l1 (ash #x400 2)) (logior l2 #x003)) ; Fine L2 for 40000000h..400FFFFFh
  (arm-bus-write32 (+ l2 4) #x10001033)                    ; 1 KiB tiny 40000400h -> 10001000h (AP=3)
  (arm-bus-write32 (+ l2 8) 0)                             ; explicitly unmap 40000800h (clear stale L2 from test 1)
  (arm-bus-write32 #x10001000 #x1234ABCD)
  (setf (aref (arm-cp15 *starlet*) +cp15-ttbr0+) l1
        (aref (arm-cp15 *starlet*) +cp15-dacr+) 1
        (aref (arm-cp15 *starlet*) +cp15-control+) #x2001)
  (starlet-tlb-flush)
  (let ((val (starlet-read32 #x40000400))
        (tlb (aref *starlet-tlb-valid* 0)))
    (starlet-read32 #x40000800) ; unmapped Fine L2 entry -> DFSR 07h
    (format t "mmu-fine-tiny: val ~8,'0X tlb ~D dfsr ~X faults ~D~%"
            val tlb (aref (arm-cp15 *starlet*) +cp15-dfsr+) *starlet-mmu-faults*)))

;; 3. CP15 SCTLR.A alignment check Data Abort (DFSR=01h, FAR=addr).
;;    UNVERIFIED against live ARM926EJ-S hardware.
(gc-reset)
(starlet-reset)
(setf (aref (arm-cp15 *starlet*) +cp15-control+) #x2002) ; HIVECS + A
(let ((v (starlet-read32 #x10001002)))
  (format t "align-abort: v ~D dfsr ~X far ~8,'0X faults ~D~%"
          v
          (aref (arm-cp15 *starlet*) +cp15-dfsr+)
          (aref (arm-cp15 *starlet*) +cp15-far+)
          *starlet-mmu-faults*))

;; 4. boot0 ROM read-only protection while HW_BOOT0 bit 12 is clear.
;;    UNVERIFIED against live Hollywood boot0 masking hardware.
(gc-reset)
(starlet-reset)
(starlet-boot0-write32 #x00 #xDEADBEEF)
(starlet-sram-write32 #x00 #x11223344)
(let ((v0 (starlet-read32 #xFFFF0000)))
  (starlet-write32 #xFFFF0000 #x55667788)
  (let ((v1 (starlet-read32 #xFFFF0000)))
    (sys.gc::hw-write32 #x18C #x1000) ; disable boot0 overlay
    (let ((v2 (starlet-read32 #xFFFF0000)))
      (format t "boot0-ro: before ~8,'0X after ~8,'0X sram ~8,'0X~%" v0 v1 v2))))

;; 5. starlet-reset invariants & zero unknown IO count.
(gc-reset)
(setf (arm-halted *starlet*) 1
      (arm-pc *starlet*) #x12345678
      (arm-npc *starlet*) #x1234567C)
(starlet-reset)
(format t "reset-err: pc ~8,'0X npc ~8,'0X halted ~D srnprot ~X faults ~D unknown ~D~%"
        (arm-pc *starlet*)
        (arm-npc *starlet*)
        (arm-halted *starlet*)
        sys.gc::*hw-srnprot*
        *starlet-mmu-faults*
        sys.gc::*io-unknown-count*)
