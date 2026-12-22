;;;; starlet_lle_batch66.lisp - Wii LLE Batch 66: coupled Broadway PPC <-> Starlet
;;;; ARM926EJ-S multi-exchange IPC with real Broadway external IRQ (HW_PPCIRQFLAG.IPC
;;;; -> PI +INT-ACR+ -> Broadway exception 0x500 -> rfi) via starlet-step-dual,
;;;; bidirectional level-sensitive IPC W1C IRQ re-assertion, ARMv5TEJ 2-level MMU
;;;; TLB MVA invalidation (1 MiB section, 64 KiB large, 4 KiB small), HW_SRNPROT
;;;; high-SRAM bank switching, and starlet-reset invariants.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

;; 1. Coupled Broadway PPC <-> Starlet ARM926EJ-S multi-exchange IPC with real
;;    Broadway external IRQ (HW_PPCIRQFLAG.IPC -> PI +INT-ACR+ -> exception 0x500).
;;    Starlet releases Broadway, enters WFI, handles two sequential IPC requests
;;    by XORing with A5A5A5A5h and raising Y1 (HW_IPC_ARMCTRL=35h).
;;    Broadway handles both 0x500 IRQs, logs replies & ARMMSG, W1Cs Y1/Y2 and
;;    HW_PPCIRQFLAG.IPC, and returns via rfi.
;;    UNVERIFIED against live Hollywood dual-CPU cycle ratio and IRQ latency.
(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)
(sys.gc::hw-write32 #x18C #x1000) ; disable boot0 overlay at FFFF0000h
(setf (aref (arm-cp15 *starlet*) +cp15-control+)
      (logior (aref (arm-cp15 *starlet*) +cp15-control+) #x80)) ; SCTLR.B = 1 (BE)
(sys.gc::hw-write32 #x194 (logandc2 #xFFFFFFFF #x30)) ; hold Broadway in reset
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)

;; Starlet vectors + reset release + IRQ XOR reply handler in SRAM.
(starlet-sram-write32 #x00 #xEA00000E) ; B #x40
(starlet-sram-write32 #x18 #xEA000018) ; B #x80
(starlet-sram-write32 #x40 #xE59F0028) ; LDR R0, =0D800000h
(starlet-sram-write32 #x44 #xE3A01030) ; MOV R1, #0x30 (IY1|IY2)
(starlet-sram-write32 #x48 #xE580100C) ; STR R1, [R0, #0x0C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x4C #xE3A01101) ; MOV R1, #0x40000000 (+hw-irq-ipc+)
(starlet-sram-write32 #x50 #xE580103C) ; STR R1, [R0, #0x3C] (HW_ARMIRQMASK)
(starlet-sram-write32 #x54 #xE321F053) ; MSR CPSR_c, #0x53 (SVC, IRQ enabled)
(starlet-sram-write32 #x58 #xE5901194) ; LDR R1, [R0, #0x194] (HW_RESETS)
(starlet-sram-write32 #x5C #xE3811030) ; ORR R1, R1, #0x30 (release Broadway)
(starlet-sram-write32 #x60 #xE5801194) ; STR R1, [R0, #0x194]
(starlet-sram-write32 #x64 #xE3A00000) ; MOV R0, #0
(starlet-sram-write32 #x68 #xEE070F90) ; WFI
(starlet-sram-write32 #x6C #xEAFFFFFD) ; B #x68
(starlet-sram-write32 #x70 #x0D800000) ; literal: HW_IPC base

(starlet-sram-write32 #x80 #xE59F0038) ; LDR R0, =0D800000h
(starlet-sram-write32 #x84 #xE5901000) ; LDR R1, [R0, #0x00] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x88 #xE5912000) ; LDR R2, [R1, #0x00] (req payload)
(starlet-sram-write32 #x8C #xE59F3030) ; LDR R3, =A5A5A5A5h
(starlet-sram-write32 #x90 #xE0222003) ; EOR R2, R2, R3
(starlet-sram-write32 #x94 #xE5812004) ; STR R2, [R1, #0x04] (reply)
(starlet-sram-write32 #x98 #xE591200C) ; LDR R2, [R1, #0x0C] (arm_cnt)
(starlet-sram-write32 #x9C #xE2822001) ; ADD R2, R2, #1
(starlet-sram-write32 #xA0 #xE581200C) ; STR R2, [R1, #0x0C]
(starlet-sram-write32 #xA4 #xE5801008) ; STR R1, [R0, #0x08] (HW_IPC_ARMMSG)
(starlet-sram-write32 #xA8 #xE3A03035) ; MOV R3, #0x35 (IY1|IY2|Y1|W1C X1)
(starlet-sram-write32 #xAC #xE580300C) ; STR R3, [R0, #0x0C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #xB0 #xE3A03101) ; MOV R3, #0x40000000 (+hw-irq-ipc+)
(starlet-sram-write32 #xB4 #xE5803038) ; STR R3, [R0, #0x38] (W1C HW_ARMIRQFLAG)
(starlet-sram-write32 #xB8 #xE25EF004) ; SUBS PC, LR, #4
(starlet-sram-write32 #xBC #xE1A00000) ; NOP
(starlet-sram-write32 #xC0 #x0D800000) ; literal: HW_IPC base
(starlet-sram-write32 #xC4 #xA5A5A5A5) ; literal: XOR key

;; Clear MEM2 IPC mailbox & reply log at PA 10004000h..1000403Fh.
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x10004000 (ash i 2)) 0))

;; Broadway PPC32 external interrupt handler at PA 00000500h (real mode: MSR.DR=0).
(sys.gc::gc-write32 #x00000500 #x3D400D00) ; lis r10, 0x0D00 (Hollywood PA)
(sys.gc::gc-write32 #x00000504 #x816A0008) ; lwz r11, 8(r10) (HW_IPC_ARMMSG)
(sys.gc::gc-write32 #x00000508 #x3D801000) ; lis r12, 0x1000 (MEM2 PA)
(sys.gc::gc-write32 #x0000050C #x618C4000) ; ori r12, r12, 0x4000
(sys.gc::gc-write32 #x00000510 #x81AC0004) ; lwz r13, 4(r12) (reply)
(sys.gc::gc-write32 #x00000514 #x81CC0010) ; lwz r14, 0x10(r12) (irq_cnt)
(sys.gc::gc-write32 #x00000518 #x55CF103A) ; slwi r15, r14, 2
(sys.gc::gc-write32 #x0000051C #x7DEC7A14) ; add r15, r12, r15
(sys.gc::gc-write32 #x00000520 #x91AF0020) ; stw r13, 0x20(r15) (log reply)
(sys.gc::gc-write32 #x00000524 #x916F0030) ; stw r11, 0x30(r15) (log armmsg)
(sys.gc::gc-write32 #x00000528 #x39CE0001) ; addi r14, r14, 1
(sys.gc::gc-write32 #x0000052C #x91CC0010) ; stw r14, 0x10(r12)
(sys.gc::gc-write32 #x00000530 #x39A00036) ; li r13, 0x36 (IY1|IY2|W1C Y1|Y2)
(sys.gc::gc-write32 #x00000534 #x91AA0004) ; stw r13, 4(r10) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00000538 #x3DA04000) ; lis r13, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x0000053C #x91AA0030) ; stw r13, 0x30(r10) (W1C HW_PPCIRQFLAG)
(sys.gc::gc-write32 #x00000540 #x4C000064) ; rfi

;; Broadway PPC32 main program at PA 00004000h (VA 80004000h).
(sys.gc::gc-write32 #x00004000 #x3C60CD00) ; lis r3, 0xCD00
(sys.gc::gc-write32 #x00004004 #x3C80CC00) ; lis r4, 0xCC00
(sys.gc::gc-write32 #x00004008 #x3CA04000) ; lis r5, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x0000400C #x90A30034) ; stw r5, 0x34(r3) (HW_PPCIRQMASK)
(sys.gc::gc-write32 #x00004010 #x38A04000) ; li r5, 0x4000 (+int-acr+)
(sys.gc::gc-write32 #x00004014 #x90A43004) ; stw r5, 0x3004(r4) (PI_INTMR)
(sys.gc::gc-write32 #x00004018 #x3CC0D000) ; lis r6, 0xD000
(sys.gc::gc-write32 #x0000401C #x60C64000) ; ori r6, r6, 0x4000 (mailbox VA)
(sys.gc::gc-write32 #x00004020 #x3CE01000) ; lis r7, 0x1000
(sys.gc::gc-write32 #x00004024 #x60E74000) ; ori r7, r7, 0x4000 (mailbox PA)
(sys.gc::gc-write32 #x00004028 #x7CA000A6) ; mfmsr r5
(sys.gc::gc-write32 #x0000402C #x60A58000) ; ori r5, r5, 0x8000 (MSR.EE)
(sys.gc::gc-write32 #x00004030 #x7CA00124) ; mtmsr r5
(sys.gc::gc-write32 #x00004034 #x3D001122) ; lis r8, 0x1122
(sys.gc::gc-write32 #x00004038 #x61083344) ; ori r8, r8, 0x3344 (req1)
(sys.gc::gc-write32 #x0000403C #x91060000) ; stw r8, 0(r6)
(sys.gc::gc-write32 #x00004040 #x90E30000) ; stw r7, 0(r3) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00004044 #x38A00031) ; li r5, 0x31 (IY1|IY2|X1)
(sys.gc::gc-write32 #x00004048 #x90A30004) ; stw r5, 4(r3) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x0000404C #x81260010) ; lwz r9, 0x10(r6) (poll irq_cnt != 0)
(sys.gc::gc-write32 #x00004050 #x2C090000) ; cmpwi r9, 0
(sys.gc::gc-write32 #x00004054 #x4182FFF8) ; beq -8
(sys.gc::gc-write32 #x00004058 #x3D005566) ; lis r8, 0x5566
(sys.gc::gc-write32 #x0000405C #x61087788) ; ori r8, r8, 0x7788 (req2)
(sys.gc::gc-write32 #x00004060 #x91060000) ; stw r8, 0(r6)
(sys.gc::gc-write32 #x00004064 #x90E30000) ; stw r7, 0(r3) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00004068 #x38A00031) ; li r5, 0x31 (IY1|IY2|X1)
(sys.gc::gc-write32 #x0000406C #x90A30004) ; stw r5, 4(r3) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00004070 #x81260010) ; lwz r9, 0x10(r6) (poll irq_cnt == 2)
(sys.gc::gc-write32 #x00004074 #x2C090002) ; cmpwi r9, 2
(sys.gc::gc-write32 #x00004078 #x4082FFF8) ; bne -8
(sys.gc::gc-write32 #x0000407C #x48000000) ; b .

(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80004000)
(starlet-step-dual 256 2)
(format t "dual-irq-ipc: arm ~D irq ~D r0 ~8,'0X r1 ~8,'0X m0 ~8,'0X m1 ~8,'0X pflag ~X acr ~D h ~D~%"
        (sys.gc::gc-read32 #x1000400C)
        (sys.gc::gc-read32 #x10004010)
        (sys.gc::gc-read32 #x10004020)
        (sys.gc::gc-read32 #x10004024)
        (sys.gc::gc-read32 #x10004030)
        (sys.gc::gc-read32 #x10004034)
        sys.gc::*hw-ppc-irq-flag*
        (if (/= (logand sys.gc::*pi-cause* sys.gc::+int-acr+) 0) 1 0)
        (arm-halted *starlet*))

;; 2. Bidirectional level-sensitive IPC IRQ W1C re-assertion in LLE mode.
;;    UNVERIFIED against live Hollywood level-sensitive IRQ hardware.
(gc-reset)
(starlet-reset)
(starlet-set-ipc-lle 1)
(sys.gc::hw-write32 #x034 sys.gc::+hw-irq-ipc+)
(starlet-mmio-write32 #x0D80003C sys.gc::+hw-irq-ipc+)
(starlet-mmio-write32 #x0D80000C #x30) ; ARMCTRL IY1|IY2
(sys.gc::hw-write32 #x004 #x31)       ; PPCCTRL IY1|IY2|X1 -> assert ARM IPC IRQ
(let ((a1 (if (/= (logand sys.gc::*hw-arm-irq-flag* sys.gc::+hw-irq-ipc+) 0) 1 0)))
  (starlet-mmio-write32 #x0D800038 sys.gc::+hw-irq-ipc+) ; W1C while X1 latched -> reassert
  (let ((a2 (if (/= (logand sys.gc::*hw-arm-irq-flag* sys.gc::+hw-irq-ipc+) 0) 1 0)))
    (starlet-mmio-write32 #x0D80000C #x31) ; clear X1
    (starlet-mmio-write32 #x0D800038 sys.gc::+hw-irq-ipc+) ; W1C now stays clear
    (let ((a3 (if (/= (logand sys.gc::*hw-arm-irq-flag* sys.gc::+hw-irq-ipc+) 0) 1 0)))
      (starlet-mmio-write32 #x0D80000C #x34) ; set Y1 -> assert PPC IPC IRQ + PI +int-acr+
      (let ((p1 (if (/= (logand sys.gc::*hw-ppc-irq-flag* sys.gc::+hw-irq-ipc+) 0) 1 0))
            (c1 (if (/= (logand sys.gc::*pi-cause* sys.gc::+int-acr+) 0) 1 0)))
        (sys.gc::hw-write32 #x030 sys.gc::+hw-irq-ipc+) ; W1C while Y1 latched -> reassert
        (let ((p2 (if (/= (logand sys.gc::*hw-ppc-irq-flag* sys.gc::+hw-irq-ipc+) 0) 1 0)))
          (sys.gc::hw-write32 #x004 #x34) ; clear Y1
          (sys.gc::hw-write32 #x030 sys.gc::+hw-irq-ipc+) ; W1C now stays clear
          (let ((p3 (if (/= (logand sys.gc::*hw-ppc-irq-flag* sys.gc::+hw-irq-ipc+) 0) 1 0))
                (c3 (if (/= (logand sys.gc::*pi-cause* sys.gc::+int-acr+) 0) 1 0)))
            (format t "level-w1c-reassert: arm ~D/~D/~D ppc ~D/~D/~D acr ~D/~D~%"
                    a1 a2 a3 p1 p2 p3 c1 c3)))))))

;; 3. ARMv5TEJ 2-level MMU TLB MVA invalidation (4 KiB small, 64 KiB large, 1 MiB section).
;;    Direct-mapped 64-entry TLB hashes (ash va -12) mod 64.
(gc-reset)
(starlet-reset)
(let ((l1 #x10004000)
      (l2 #x10008000))
  (arm-bus-write32 (+ l1 (ash #x400 2)) (logior l2 #x001)) ; coarse L2 for 40000000h..400FFFFFh
  (arm-bus-write32 (+ l1 (ash #x401 2)) #x10100C02)        ; 1 MiB section 40100000h -> 10100000h
  (arm-bus-write32 (+ l2 4) #x10001FF2)                    ; 4 KiB small 40001000h -> 10001000h
  (dotimes (i 16)
    (arm-bus-write32 (+ l2 (ash (+ #x10 i) 2)) #x10010FF1)) ; 64 KiB large 40010000h -> 10010000h
  (arm-bus-write32 #x10001000 #x1111AAAA)
  (arm-bus-write32 #x10010000 #x2222BBBB)
  (arm-bus-write32 #x10100000 #x3333CCCC)
  (setf (aref (arm-cp15 *starlet*) +cp15-ttbr0+) l1
        (aref (arm-cp15 *starlet*) +cp15-dacr+) 1
        (aref (arm-cp15 *starlet*) +cp15-control+) #x2001)
  (starlet-tlb-flush)
  (let* ((v4k (starlet-read32 #x40001000))
         (v64 (starlet-read32 #x40010000))
         (v1m (starlet-read32 #x40100000))
         (s4k (aref *starlet-tlb-valid* 1))
         (s64 (aref *starlet-tlb-valid* 16))
         (s1m (aref *starlet-tlb-valid* 0)))
    (starlet-tlb-flush-mva #x40001000)
    (starlet-tlb-flush-mva #x4001F000) ; different 4 KiB page inside same 64 KiB large page
    (starlet-tlb-flush-mva #x401F0000) ; different 4 KiB page inside same 1 MiB section
    (format t "mmu-tlb-mva: 4k ~8,'0X:~D/~D 64k ~8,'0X:~D/~D 1m ~8,'0X:~D/~D faults ~D~%"
            v4k s4k (aref *starlet-tlb-valid* 1)
            v64 s64 (aref *starlet-tlb-valid* 16)
            v1m s1m (aref *starlet-tlb-valid* 0)
            *starlet-mmu-faults*)))

;; 4. HW_SRNPROT high-SRAM mirror bank switch (bit 5 = 1 low / bit 5 = 0 high).
(gc-reset)
(starlet-reset)
(sys.gc::hw-write32 #x18C #x1000) ; disable boot0 overlay
(starlet-sram-write32 #x00020 #x11223344)
(starlet-sram-write32 #x10020 #x55667788)
(let ((v-low (starlet-read32 #xFFFF0020)))
  (sys.gc::hw-write32 #x060 (logandc2 #xFFFFFFFF #x20))
  (let ((v-high (starlet-read32 #xFFFF0020)))
    (format t "srnprot-bank: low ~8,'0X high ~8,'0X~%" v-low v-high)))

;; 5. starlet-reset invariants & zero unknown IO count.
(gc-reset)
(setf (arm-halted *starlet*) 1
      (arm-pc *starlet*) #x12345678
      (arm-npc *starlet*) #x1234567C)
(starlet-reset)
(format t "reset-err: pc ~8,'0X npc ~8,'0X halted ~D srnprot ~X unknown ~D~%"
        (arm-pc *starlet*)
        (arm-npc *starlet*)
        (arm-halted *starlet*)
        sys.gc::*hw-srnprot*
        sys.gc::*io-unknown-count*)
