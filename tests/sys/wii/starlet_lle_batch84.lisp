;;;; starlet_lle_batch84.lisp - Wii LLE Batch 84: Broadway PPC32 + Hollywood
;;;; Audio/Video/EXI/SI/PI Bridge coupled with Starlet via starlet-step-dual.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Covers:
;;;;   1. Bridge coherence across Broadway 0C006xxx/0D006xxx and Starlet
;;;;      0D806xxx MMIO windows for AI (AIVR), SI (SIEXILK), and EXI (ch0 MAR).
;;;;   2. EXI ch0 IPL device RTC read, SRAM default flags (#x2C), and SRAM
;;;;      immediate write/readback across the Broadway/Starlet bridge, plus
;;;;      TCINT -> PI +int-exi+ mask/W1C.
;;;;   3. Live coupled execution via starlet-step-dual: Broadway PPC32 runs at
;;;;      80004000h with MSR.EE=1 and a real-mode 0x500 external IRQ handler
;;;;      while Starlet ARM926EJ-S runs from low SRAM (FFFF0000h, boot0 locked
;;;;      out). Exercises all 6 PI interrupt lines end-to-end:
;;;;        - +int-acr+ (bit 14): Starlet->Broadway IPC doorbell + echo reply
;;;;        - +int-vi+  (bit 8):  VI DI0 display interrupt
;;;;        - +int-ai+  (bit 5):  AI sample-counter AIINT interrupt
;;;;        - +int-dsp+ (bit 6):  DSP ARAM DMA completion ARINT interrupt
;;;;        - +int-exi+ (bit 4):  EXI ch0 immediate transfer TCINT interrupt
;;;;        - +int-si+  (bit 3):  SI controller transfer TCINT interrupt
;;;;
;;;; UNVERIFIED against live Hollywood hardware.

(in-package :sys.wii.lle)

;; ---- Part 1: Bridge coherence (0C006xxx / 0D006xxx / 0D806xxx) & EXI IPL ----
(gc-reset)
(starlet-reset)

(sys.gc::gc-write32 #x0C006C04 #x0000AB12) ; AI AIVR via GC compat
(sys.gc::gc-write32 #x0D00643C #x000055AA) ; SI SIEXILK via Wii mirror
(arm-bus-write32    #x0D806804 #x00123440) ; EXI0 MAR via Starlet primary

(let ((ai-m  (sys.gc::gc-read32 #x0D006C04))
      (ai-s  (arm-bus-read32    #x0D806C04))
      (si-g  (sys.gc::gc-read32 #x0C00643C))
      (si-s  (arm-bus-read32    #x0D80643C))
      (exi-g (sys.gc::gc-read32 #x0C006804))
      (exi-m (sys.gc::gc-read32 #x0D006804)))
  (declare (type u32 ai-m ai-s si-g si-s exi-g exi-m))
  (format t "bridge: ai ~8,'0X/~8,'0X si ~8,'0X/~8,'0X exi ~8,'0X/~8,'0X~%"
          ai-m ai-s si-g si-s exi-g exi-m))

;; EXI ch0 IPL: read SRAM flags byte 19 (addr 800017h -> cmd 200005C0h),
;; write 2 bytes 5A3Ch to SRAM offset 20 (addr 800018h -> cmd A0000600h),
;; read back via Starlet 0D806800h mirror, then read RTC (addr 800000h).
(sys.gc::gc-write32 #x0C006800 #x00000104) ; CS1 | TCINTMASK
(sys.gc::gc-write32 #x0C006810 #x200005C0) ; cmd: read SRAM[19]
(sys.gc::gc-write32 #x0C00680C #x00000035) ; TSTART | RW=write | TLEN=4B
(sys.gc::gc-write32 #x0C00680C #x00000001) ; TSTART | RW=read  | TLEN=1B
(let ((sram-flag (ash (sys.gc::gc-read32 #x0C006810) -24))
      (pi-exi-hi (if (/= (logand sys.gc::*pi-cause* sys.gc::+int-exi+) 0) 1 0)))
  (declare (type u32 sram-flag pi-exi-hi))
  (sys.gc::gc-write32 #x0C006800 #x00000008) ; deselect CS1 + W1C TCINT
  (let ((pi-exi-lo (if (/= (logand sys.gc::*pi-cause* sys.gc::+int-exi+) 0) 1 0)))
    (declare (type u32 pi-exi-lo))
    ;; Write 2 bytes 5A3Ch to SRAM[20..21]
    (sys.gc::gc-write32 #x0C006800 #x00000100) ; CS1
    (sys.gc::gc-write32 #x0C006810 #xA0000600) ; cmd: write SRAM[20]
    (sys.gc::gc-write32 #x0C00680C #x00000035) ; 4B write
    (sys.gc::gc-write32 #x0C006810 #x5A3C0000) ; payload
    (sys.gc::gc-write32 #x0C00680C #x00000015) ; 2B write
    (sys.gc::gc-write32 #x0C006800 #x00000008) ; deselect + W1C
    ;; Read back SRAM[20..21] via Starlet 0D806800h
    (arm-bus-write32 #x0D806800 #x00000100)
    (arm-bus-write32 #x0D806810 #x20000600)
    (arm-bus-write32 #x0D80680C #x00000035)
    (arm-bus-write32 #x0D80680C #x00000011)    ; 2B read
    (let ((sram-rb (ash (arm-bus-read32 #x0D806810) -16)))
      (declare (type u32 sram-rb))
      (arm-bus-write32 #x0D806800 #x00000008)
      ;; Read RTC (4B at 800000h)
      (sys.gc::gc-write32 #x0C006800 #x00000100)
      (sys.gc::gc-write32 #x0C006810 #x20000000)
      (sys.gc::gc-write32 #x0C00680C #x00000035)
      (sys.gc::gc-write32 #x0C00680C #x00000031) ; 4B read
      (let ((rtc (sys.gc::gc-read32 #x0C006810)))
        (declare (type u32 rtc))
        (sys.gc::gc-write32 #x0C006800 #x00000008)
        (format t "exi-ipl: flag ~2,'0X rb ~4,'0X rtc ~8,'0X irq ~D/~D~%"
                sram-flag sram-rb rtc pi-exi-hi pi-exi-lo)))))

;; ---- Part 2: Coupled Broadway 0x500 IRQ handler <-> Starlet IPC + 5 devs ----
(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)
;; Hold Broadway in reset while staging handlers and SRAM.
(sys.gc::hw-write32 #x194 (logandc2 #xFFFFFFFF #x30))
;; Clear any reset-default PI cause bits (e.g., +int-vi+) and enable PPC IPC IY1|IY2.
(sys.gc::vi-update-interrupts)
(sys.gc::pi-write32 #x00 #xFFFF)
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x004 #x00000030) ; HW_IPC_PPCCTRL: IY1 | IY2
;; Disable boot0 ROM so Starlet executes from low SRAM (0D400000h -> FFFF0000h).
(sys.gc::hw-write32 #x18C #x00001000)

;; Clear MEM2 log area (10002000h..1000202Fh).
(dotimes (i 12)
  (sys.gc::gc-write32 (+ #x10002000 (ash i 2)) 0))

;; Broadway PPC32 external IRQ handler at PA 00000500h (real mode: MSR.DR=0).
;; Logs seen PI bitmask at 10002000h, IRQ count at 10002004h, ARMMSG at 10002008h.
(sys.gc::gc-write32 #x00000500 #x3D400C00) ; lis r10, 0x0C00
(sys.gc::gc-write32 #x00000504 #x3D600D00) ; lis r11, 0x0D00
(sys.gc::gc-write32 #x00000508 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x0000050C #x618C2000) ; ori r12, r12, 0x2000
(sys.gc::gc-write32 #x00000510 #x81AA3000) ; lwz r13, 0x3000(r10) (PI_INTSR)
(sys.gc::gc-write32 #x00000514 #x81CA3004) ; lwz r14, 0x3004(r10) (PI_INTMR)
(sys.gc::gc-write32 #x00000518 #x7DAD7038) ; and r13, r13, r14
(sys.gc::gc-write32 #x0000051C #x71ADFFFF) ; andi. r13, r13, 0xFFFF
(sys.gc::gc-write32 #x00000520 #x81CC0000) ; lwz r14, 0x00(r12)
(sys.gc::gc-write32 #x00000524 #x7DCE6B78) ; or r14, r14, r13
(sys.gc::gc-write32 #x00000528 #x91CC0000) ; stw r14, 0x00(r12)
(sys.gc::gc-write32 #x0000052C #x81CC0004) ; lwz r14, 0x04(r12)
(sys.gc::gc-write32 #x00000530 #x39CE0001) ; addi r14, r14, 1
(sys.gc::gc-write32 #x00000534 #x91CC0004) ; stw r14, 0x04(r12)
(sys.gc::gc-write32 #x00000538 #x71AE0100) ; andi. r14, r13, 0x100 (+int-vi+)
(sys.gc::gc-write32 #x0000053C #x4182001C) ; beq skip_vi
(sys.gc::gc-write32 #x00000540 #xA1CA2030) ; lhz r14, 0x2030(r10) (VI DI0)
(sys.gc::gc-write32 #x00000544 #x71CE7FFF) ; andi. r14, r14, 0x7FFF
(sys.gc::gc-write32 #x00000548 #xB1CA2030) ; sth r14, 0x2030(r10)
(sys.gc::gc-write32 #x0000054C #xA1CA2034) ; lhz r14, 0x2034(r10) (VI DI1)
(sys.gc::gc-write32 #x00000550 #x71CE7FFF) ; andi. r14, r14, 0x7FFF
(sys.gc::gc-write32 #x00000554 #xB1CA2034) ; sth r14, 0x2034(r10)
(sys.gc::gc-write32 #x00000558 #x71AE0020) ; andi. r14, r13, 0x020 (+int-ai+)
(sys.gc::gc-write32 #x0000055C #x41820010) ; beq skip_ai
(sys.gc::gc-write32 #x00000560 #x81CA6C00) ; lwz r14, 0x6C00(r10) (AICR)
(sys.gc::gc-write32 #x00000564 #x61CE0008) ; ori r14, r14, 0x0008 (W1C AIINT)
(sys.gc::gc-write32 #x00000568 #x91CA6C00) ; stw r14, 0x6C00(r10)
(sys.gc::gc-write32 #x0000056C #x71AE0040) ; andi. r14, r13, 0x040 (+int-dsp+)
(sys.gc::gc-write32 #x00000570 #x41820010) ; beq skip_dsp
(sys.gc::gc-write32 #x00000574 #xA1CA500A) ; lhz r14, 0x500A(r10) (DSPCR)
(sys.gc::gc-write32 #x00000578 #x61CE0028) ; ori r14, r14, 0x0028 (W1C ARINT|AIDINT)
(sys.gc::gc-write32 #x0000057C #xB1CA500A) ; sth r14, 0x500A(r10)
(sys.gc::gc-write32 #x00000580 #x71AE0010) ; andi. r14, r13, 0x010 (+int-exi+)
(sys.gc::gc-write32 #x00000584 #x41820010) ; beq skip_exi
(sys.gc::gc-write32 #x00000588 #x81CA6800) ; lwz r14, 0x6800(r10) (EXI0CSR)
(sys.gc::gc-write32 #x0000058C #x61CE0008) ; ori r14, r14, 0x0008 (W1C TCINT)
(sys.gc::gc-write32 #x00000590 #x91CA6800) ; stw r14, 0x6800(r10)
(sys.gc::gc-write32 #x00000594 #x71AE0008) ; andi. r14, r13, 0x008 (+int-si+)
(sys.gc::gc-write32 #x00000598 #x41820010) ; beq skip_si
(sys.gc::gc-write32 #x0000059C #x81CA6434) ; lwz r14, 0x6434(r10) (SICOMCSR)
(sys.gc::gc-write32 #x000005A0 #x65CE8000) ; oris r14, r14, 0x8000 (W1C TCINT)
(sys.gc::gc-write32 #x000005A4 #x91CA6434) ; stw r14, 0x6434(r10)
(sys.gc::gc-write32 #x000005A8 #x71AE4000) ; andi. r14, r13, 0x4000 (+int-acr+)
(sys.gc::gc-write32 #x000005AC #x41820024) ; beq skip_ipc
(sys.gc::gc-write32 #x000005B0 #x81CB0008) ; lwz r14, 0x0008(r11) (HW_IPC_ARMMSG)
(sys.gc::gc-write32 #x000005B4 #x91CC0008) ; stw r14, 0x0008(r12)
(sys.gc::gc-write32 #x000005B8 #x6DCEA5A5) ; xoris r14, r14, 0xA5A5
(sys.gc::gc-write32 #x000005BC #x91CB0000) ; stw r14, 0x0000(r11) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x000005C0 #x39C00035) ; li r14, 0x0035 (IY1|IY2|W1C Y1|X1)
(sys.gc::gc-write32 #x000005C4 #x91CB0004) ; stw r14, 0x0004(r11) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x000005C8 #x3DC04000) ; lis r14, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x000005CC #x91CB0030) ; stw r14, 0x0030(r11) (W1C HW_PPCIRQFLAG)
(sys.gc::gc-write32 #x000005D0 #x4C000064) ; rfi

;; Broadway PPC32 main loop at PA 00004000h (VA 80004000h).
(sys.gc::gc-write32 #x00004000 #x3C60CD00) ; lis r3, 0xCD00
(sys.gc::gc-write32 #x00004004 #x3C80CC00) ; lis r4, 0xCC00
(sys.gc::gc-write32 #x00004008 #x3CA04000) ; lis r5, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x0000400C #x90A30034) ; stw r5, 0x0034(r3) (HW_PPCIRQMASK)
(sys.gc::gc-write32 #x00004010 #x38A04178) ; li r5, 0x4178 (ACR|VI|DSP|AI|EXI|SI)
(sys.gc::gc-write32 #x00004014 #x90A43004) ; stw r5, 0x3004(r4) (PI_INTMR)
(sys.gc::gc-write32 #x00004018 #x3CC0D000) ; lis r6, 0xD000
(sys.gc::gc-write32 #x0000401C #x60C62000) ; ori r6, r6, 0x2000 (log VA)
(sys.gc::gc-write32 #x00004020 #x7CE000A6) ; mfmsr r7
(sys.gc::gc-write32 #x00004024 #x60E78000) ; ori r7, r7, 0x8000 (MSR.EE=1)
(sys.gc::gc-write32 #x00004028 #x7CE00124) ; mtmsr r7
(sys.gc::gc-write32 #x0000402C #x81060010) ; lwz r8, 0x10(r6) (heartbeat)
(sys.gc::gc-write32 #x00004030 #x39080001) ; addi r8, r8, 1
(sys.gc::gc-write32 #x00004034 #x91060010) ; stw r8, 0x10(r6)
(sys.gc::gc-write32 #x00004038 #x4BFFFFF4) ; b -0x0C

;; Starlet ARM32 program in low SRAM (0D400000h -> FFFF0000h).
(starlet-sram-write32 #x00 #xE59F0038) ; LDR R0, lit_hw
(starlet-sram-write32 #x04 #xE59F1038) ; LDR R1, lit_req
(starlet-sram-write32 #x08 #xE5801008) ; STR R1, [R0, #0x08] (HW_IPC_ARMMSG)
(starlet-sram-write32 #x0C #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1)
(starlet-sram-write32 #x10 #xE580200C) ; STR R2, [R0, #0x0C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x14 #xE590200C) ; LDR R2, [R0, #0x0C] (poll X1)
(starlet-sram-write32 #x18 #xE3120001) ; TST R2, #0x01
(starlet-sram-write32 #x1C #x0AFFFFFC) ; BEQ poll_x1
(starlet-sram-write32 #x20 #xE5903000) ; LDR R3, [R0, #0x00] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x24 #xE59F401C) ; LDR R4, lit_log
(starlet-sram-write32 #x28 #xE5843000) ; STR R3, [R4, #0x00]
(starlet-sram-write32 #x2C #xE3A02011) ; MOV R2, #0x11 (IY1 | W1C X1)
(starlet-sram-write32 #x30 #xE580200C) ; STR R2, [R0, #0x0C]
(starlet-sram-write32 #x34 #xE59F5010) ; LDR R5, lit_done
(starlet-sram-write32 #x38 #xE5845004) ; STR R5, [R4, #0x04]
(starlet-sram-write32 #x3C #xEAFFFFFE) ; B .
(starlet-sram-write32 #x40 #x0D800000) ; lit_hw
(starlet-sram-write32 #x44 #xC0DE0084) ; lit_req
(starlet-sram-write32 #x48 #x10002020) ; lit_log
(starlet-sram-write32 #x4C #xB84D0001) ; lit_done

;; Release Broadway from reset and run coupled IPC round-trip.
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80004000)
(sys.gc::hw-write32 #x194 #xFFFFFFFF)
(starlet-step-dual 128 2)

;; Fire VI DI0 display interrupt (bit 8).
(sys.gc::vi-write16 #x30 #x9107)
(starlet-step-dual 32 1)

;; Fire AI sample-counter interrupt (bit 5).
(sys.gc::ai-write32 #x00 #x00000005)
(sys.gc::ai-event)
(starlet-step-dual 32 1)

;; Fire DSP ARAM DMA completion interrupt (bit 6).
(sys.gc::gc-write16 #x0C00500A #x0040) ; ARINTMSK
(sys.gc::gc-write32 #x0C005020 #x00010000)
(sys.gc::gc-write32 #x0C005024 #x00000100)
(sys.gc::gc-write32 #x0C005028 #x00000020) ; 32B MRAM->ARAM
(starlet-step-dual 64 1)

;; Fire EXI ch0 transfer complete interrupt (bit 4).
(sys.gc::exi-write32 #x00 #x00000104) ; CS1 | TCINTMASK
(sys.gc::exi-write32 #x0C #x00000001) ; immediate 1B read
(starlet-step-dual 32 1)

;; Fire SI transfer complete interrupt (bit 3).
(sys.gc::si-write32 #x34 #x40000001)  ; TCINTMSK | TSTART
(starlet-step-dual 32 1)

(format t "dual-bridge: seen ~4,'0X cnt ~D req ~8,'0X rep ~8,'0X done ~8,'0X hb ~D ah ~D pend ~4,'0X unknown ~D~%"
        (sys.gc::gc-read32 #x10002000)
        (sys.gc::gc-read32 #x10002004)
        (sys.gc::gc-read32 #x10002008)
        (arm-bus-read32 #x10002020)
        (arm-bus-read32 #x10002024)
        (if (> (sys.gc::gc-read32 #x10002010) 0) 1 0)
        (arm-halted *starlet*)
        (logand sys.gc::*pi-cause* sys.gc::*pi-mask* #xFFFF)
        sys.gc::*io-unknown-count*)
