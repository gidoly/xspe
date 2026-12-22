;;;; starlet_lle_batch83.lisp - Wii LLE Batch 83: Starlet Boot0 -> Boot1/2 ->
;;;; IOS Reload / Starlet Reset + Hollywood HW_RESETS / HW_BOOT0 / HW_SRNPROT.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Covers:
;;;;   1. Boot0 ROM visibility at FFFF0000h, write-protection while active,
;;;;      HW_BOOT0 bit 12 one-way sticky lock until reset, and SRAM unmasking
;;;;      via HW_SRNPROT/HW_MEMIRR (0D800060h) bit 5 bank selection.
;;;;   2. HW_RESETS (0D800194h) active-low Broadway reset hold/release across
;;;;      RSTB_CPU (bit 4) and SRSTB_CPU (bit 5), plus clean starlet-reset
;;;;      re-entry (arm-halted=0, arm-pc=FFFF0000h, arm-npc=FFFF0004h, and
;;;;      HW_BOOT0 bit 12 cleared so boot0 ROM is re-exposed).
;;;;   3. Coupled Broadway<->Starlet IOS-reload handoff: Starlet executes boot0
;;;;      ROM -> locks HW_BOOT0 -> selects SRAM mirror -> branches to boot1/2
;;;;      in MEM2 -> enables ARM926EJ-S MMU (non-identity VA 40001040h -> PA
;;;;      10001040h) -> signals reload over IPC -> releases Broadway from
;;;;      HW_RESETS -> completes bidirectional post-reload IPC round-trip.
;;;;
;;;; UNVERIFIED against live Hollywood hardware.

(in-package :sys.wii.lle)

;; ---- Part 1: Boot0 ROM visibility, sticky HW_BOOT0 lock & SRAM mirror ----
(gc-reset)
(starlet-reset)
(starlet-boot0-write32 0 #xB0070001)
(let ((act0 (starlet-boot0-active-p))
      (rom0 (arm-bus-read32 #xFFFF0000)))
  (declare (type u32 act0 rom0))
  ;; Writes to FFFF0000h-FFFF0FFFh must be ignored while boot0 ROM is active.
  (arm-bus-write32 #xFFFF0000 #xDEADBEEF)
  (let ((rom1 (arm-bus-read32 #xFFFF0000)))
    (declare (type u32 rom1))
    ;; Lock boot0 ROM out via HW_BOOT0 bit 12 (sticky-1 until reset).
    (sys.gc::hw-write32 #x18C #x1000)
    (let ((act1 (starlet-boot0-active-p)))
      (declare (type u32 act1))
      ;; Attempting to clear bit 12 via software write must keep it set.
      (sys.gc::hw-write32 #x18C 0)
      (let ((boot0-reg sys.gc::*hw-boot0*))
        (declare (type u32 boot0-reg))
        ;; HW_SRNPROT/HW_MEMIRR bit 5 clear -> FFFF0000h mirrors 0D410000h.
        (sys.gc::hw-write32 #x060 0)
        (arm-bus-write32 #xFFFF0000 #x55AA1122)
        (let ((hi-sram (arm-bus-read32 #x0D410000))
              (lo-sram (arm-bus-read32 #x0D400000)))
          (declare (type u32 hi-sram lo-sram))
          ;; HW_SRNPROT/HW_MEMIRR bit 5 set -> FFFF0000h mirrors 0D400000h.
          (sys.gc::hw-write32 #x060 #x20)
          (arm-bus-write32 #x0D400000 #x33447788)
          (let ((mir-lo (arm-bus-read32 #xFFFF0000)))
            (declare (type u32 mir-lo))
            (format t "boot0-lock: act ~D/~D rom ~8,'0X/~8,'0X reg ~4,'0X hi ~8,'0X lo ~8,'0X mir ~8,'0X~%"
                    act0 act1 rom0 rom1 boot0-reg hi-sram lo-sram mir-lo)))))))

;; ---- Part 2: HW_RESETS Broadway hold/release & starlet-reset re-entry ----
(let ((r-def (if (sys.gc::hw-ppc-in-reset-p) 1 0)))
  (declare (type u32 r-def))
  (sys.gc::hw-write32 #x194 (logandc2 #xFFFFFFFF #x10)) ; clear RSTB_CPU (bit 4)
  (let ((r-b4 (if (sys.gc::hw-ppc-in-reset-p) 1 0)))
    (declare (type u32 r-b4))
    (sys.gc::hw-write32 #x194 (logandc2 #xFFFFFFFF #x20)) ; clear SRSTB_CPU (bit 5)
    (let ((r-b5 (if (sys.gc::hw-ppc-in-reset-p) 1 0)))
      (declare (type u32 r-b5))
      (sys.gc::hw-write32 #x194 (logandc2 #xFFFFFFFF #x30)) ; clear both
      (let ((r-both (if (sys.gc::hw-ppc-in-reset-p) 1 0)))
        (declare (type u32 r-both))
        (sys.gc::hw-write32 #x194 #xFFFFFFFF) ; release both
        (let ((r-rel (if (sys.gc::hw-ppc-in-reset-p) 1 0)))
          (declare (type u32 r-rel))
          ;; Halt Starlet and move PC away; call starlet-reset WITHOUT gc-reset.
          (setf (arm-halted *starlet*) 1
                (arm-pc *starlet*) #x10001000
                (arm-npc *starlet*) #x10001004)
          (starlet-reset)
          (format t "resets: seq ~D/~D/~D/~D/~D arm-h ~D arm-pc ~8,'0X arm-npc ~8,'0X boot0-re ~D reg ~4,'0X~%"
                  r-def r-b4 r-b5 r-both r-rel
                  (arm-halted *starlet*)
                  (arm-pc *starlet*)
                  (arm-npc *starlet*)
                  (starlet-boot0-active-p)
                  sys.gc::*hw-boot0*))))))

;; ---- Part 3: Coupled boot0 -> boot1/2 -> MMU/IPC reload -> Broadway IPC ----
(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)
(sys.gc::hw-write32 #x194 (logandc2 #xFFFFFFFF #x30)) ; hold Broadway in reset

(let ((l1     #x10004000)
      (b1-pa  #x10001000)
      (log-pa #x10002000))
  (declare (type u32 l1 b1-pa log-pa))

  ;; Clear mailbox/log buffer in MEM2 (gc-reset does not zero MEM2).
  (dotimes (i 16)
    (arm-bus-write32 (+ log-pa (ash i 2)) 0))

  ;; L1 section table: identity map Hollywood/SRAM/MEM2/HIVECS + VA 40000000h -> PA 10000000h.
  (arm-bus-write32 (+ l1 (ash #x0D0 2)) #x0D000C02)
  (arm-bus-write32 (+ l1 (ash #x0D4 2)) #x0D400C02)
  (arm-bus-write32 (+ l1 (ash #x0D8 2)) #x0D800C02)
  (arm-bus-write32 (+ l1 (ash #x100 2)) #x10000C02)
  (arm-bus-write32 (+ l1 (ash #xFFF 2)) #xFFF00C02)
  (arm-bus-write32 (+ l1 (ash #x400 2)) #x10000C02)

  ;; Boot0 ROM at FFFF0000h: set HW_SRNPROT bit 5 (low SRAM at FFFF0000h),
  ;; write B0070001h to log+0x00, load R4=10001000h, lock HW_BOOT0 bit 12 at +0x20,
  ;; then fall through into low SRAM +0x24 where BX R4 trampoline lives!
  (arm-bus-write32 #x0D400024 #xE12FFF14) ; SRAM trampoline: BX R4
  (starlet-boot0-write32 #x00 #xE59F0020) ; LDR R0, =0D800000h
  (starlet-boot0-write32 #x04 #xE3A01020) ; MOV R1, #0x20
  (starlet-boot0-write32 #x08 #xE5801060) ; STR R1, [R0, #0x060] (HW_SRNPROT)
  (starlet-boot0-write32 #x0C #xE59F2018) ; LDR R2, =10002000h (log)
  (starlet-boot0-write32 #x10 #xE59F3018) ; LDR R3, =B0070001h
  (starlet-boot0-write32 #x14 #xE5823000) ; STR R3, [R2, #0x00]
  (starlet-boot0-write32 #x18 #xE59F4014) ; LDR R4, =10001000h (boot1/2)
  (starlet-boot0-write32 #x1C #xE3A01C10) ; MOV R1, #0x1000
  (starlet-boot0-write32 #x20 #xE580118C) ; STR R1, [R0, #0x18C] (HW_BOOT0 lock -> falls into SRAM +0x24 BX R4)
  (starlet-boot0-write32 #x24 #xEAFFFFFE) ; unreachable if HW_BOOT0 locked
  (starlet-boot0-write32 #x28 #x0D800000) ; lit_hw
  (starlet-boot0-write32 #x2C #x10002000) ; lit_log
  (starlet-boot0-write32 #x30 #xB0070001) ; lit_magic
  (starlet-boot0-write32 #x34 #x10001000) ; lit_b1

  ;; Boot1/2 at PA 10001000h (continues at VA 40001040h after MMU enable).
  (arm-bus-write32 (+ b1-pa #x00) #xE59F0098) ; LDR R0, =0D800000h (hw)
  (arm-bus-write32 (+ b1-pa #x04) #xE59F1098) ; LDR R1, =10002000h (log)
  (arm-bus-write32 (+ b1-pa #x08) #xE59F2098) ; LDR R2, =B0072002h
  (arm-bus-write32 (+ b1-pa #x0C) #xE5812004) ; STR R2, [R1, #0x04] (boot2 magic)
  (arm-bus-write32 (+ b1-pa #x10) #xE3A02001) ; MOV R2, #1
  (arm-bus-write32 (+ b1-pa #x14) #xE5812008) ; STR R2, [R1, #0x08] (reload_req=1)
  (arm-bus-write32 (+ b1-pa #x18) #xE59F308C) ; LDR R3, =10004000h (TTBR0)
  (arm-bus-write32 (+ b1-pa #x1C) #xEE023F10) ; MCR p15, 0, R3, c2, c0, 0
  (arm-bus-write32 (+ b1-pa #x20) #xE3A03001) ; MOV R3, #1 (domain 0 client)
  (arm-bus-write32 (+ b1-pa #x24) #xEE033F10) ; MCR p15, 0, R3, c3, c0, 0
  (arm-bus-write32 (+ b1-pa #x28) #xEE113F10) ; MRC p15, 0, R3, c1, c0, 0
  (arm-bus-write32 (+ b1-pa #x2C) #xE3833001) ; ORR R3, R3, #1 (MMU enable)
  (arm-bus-write32 (+ b1-pa #x30) #xEE013F10) ; MCR p15, 0, R3, c1, c0, 0
  (arm-bus-write32 (+ b1-pa #x34) #xE59F4080) ; LDR R4, =40001040h (va_cont)
  (arm-bus-write32 (+ b1-pa #x38) #xE12FFF14) ; BX R4
  (arm-bus-write32 (+ b1-pa #x3C) #xE1A00000) ; NOP
  (arm-bus-write32 (+ b1-pa #x40) #xE3A02001) ; MOV R2, #1
  (arm-bus-write32 (+ b1-pa #x44) #xE581200C) ; STR R2, [R1, #0x0C] (reload_mmu=1)
  (arm-bus-write32 (+ b1-pa #x48) #xE59F2060) ; LDR R2, =10550001h (reload ready)
  (arm-bus-write32 (+ b1-pa #x4C) #xE5802008) ; STR R2, [R0, #0x08] (HW_IPC_ARMMSG)
  (arm-bus-write32 (+ b1-pa #x50) #xE3A02034) ; MOV R2, #0x34 (IY1|IY2|Y1)
  (arm-bus-write32 (+ b1-pa #x54) #xE580200C) ; STR R2, [R0, #0x0C] (HW_IPC_ARMCTRL)
  (arm-bus-write32 (+ b1-pa #x58) #xE59F2058) ; LDR R2, =FFFFFFFFh
  (arm-bus-write32 (+ b1-pa #x5C) #xE5802194) ; STR R2, [R0, #0x194] (release Broadway)
  (arm-bus-write32 (+ b1-pa #x60) #xE590200C) ; LDR R2, [R0, #0x0C] (HW_IPC_ARMCTRL)
  (arm-bus-write32 (+ b1-pa #x64) #xE3120001) ; TST R2, #1 (X1)
  (arm-bus-write32 (+ b1-pa #x68) #x0AFFFFFC) ; BEQ 0x60
  (arm-bus-write32 (+ b1-pa #x6C) #xE5902000) ; LDR R2, [R0, #0x00] (HW_IPC_PPCMSG)
  (arm-bus-write32 (+ b1-pa #x70) #xE581201C) ; STR R2, [R1, #0x1C] (arm_post_req)
  (arm-bus-write32 (+ b1-pa #x74) #xE59F2038) ; LDR R2, =10550083h (post reply)
  (arm-bus-write32 (+ b1-pa #x78) #xE5802008) ; STR R2, [R0, #0x08] (HW_IPC_ARMMSG)
  (arm-bus-write32 (+ b1-pa #x7C) #xE3A02035) ; MOV R2, #0x35 (IY1|IY2|Y1|W1C X1)
  (arm-bus-write32 (+ b1-pa #x80) #xE580200C) ; STR R2, [R0, #0x0C] (HW_IPC_ARMCTRL)
  (arm-bus-write32 (+ b1-pa #x84) #xE3A02001) ; MOV R2, #1
  (arm-bus-write32 (+ b1-pa #x88) #xE5812020) ; STR R2, [R1, #0x20] (arm_done=1)
  (arm-bus-write32 (+ b1-pa #x8C) #xE3A02000) ; MOV R2, #0
  (arm-bus-write32 (+ b1-pa #x90) #xEE072F90) ; MCR p15, 0, R2, c7, c0, 4 (WFI)
  (arm-bus-write32 (+ b1-pa #x94) #xEAFFFFFD) ; B 0x90
  (arm-bus-write32 (+ b1-pa #xA0) #x0D800000) ; lit_hw
  (arm-bus-write32 (+ b1-pa #xA4) #x10002000) ; lit_log
  (arm-bus-write32 (+ b1-pa #xA8) #xB0072002) ; lit_m2
  (arm-bus-write32 (+ b1-pa #xAC) #x10004000) ; lit_ttbr
  (arm-bus-write32 (+ b1-pa #xB0) #x10550001) ; lit_rel_tok
  (arm-bus-write32 (+ b1-pa #xB4) #x10550083) ; lit_post_tok
  (arm-bus-write32 (+ b1-pa #xB8) #xFFFFFFFF) ; lit_all_ones
  (arm-bus-write32 (+ b1-pa #xBC) #x40001040) ; lit_va_cont

  ;; Broadway PPC32 program at PA 00004000h (VA 80004000h).
  (sys.gc::gc-write32 #x00004000 #x3C60CD00) ; lis r3, 0xCD00 (Hollywood VA)
  (sys.gc::gc-write32 #x00004004 #x3C80D000) ; lis r4, 0xD000
  (sys.gc::gc-write32 #x00004008 #x60842000) ; ori r4, r4, 0x2000 (log VA)
  (sys.gc::gc-write32 #x0000400C #x80A30004) ; lwz r5, 0x04(r3) (HW_IPC_PPCCTRL)
  (sys.gc::gc-write32 #x00004010 #x70A60004) ; andi. r6, r5, 0x04 (Y1)
  (sys.gc::gc-write32 #x00004014 #x4182FFF8) ; beq 0x0C
  (sys.gc::gc-write32 #x00004018 #x80A30008) ; lwz r5, 0x08(r3) (HW_IPC_ARMMSG)
  (sys.gc::gc-write32 #x0000401C #x90A40010) ; stw r5, 0x10(r4) (ppc_seen_reload)
  (sys.gc::gc-write32 #x00004020 #x38A00034) ; li r5, 0x34 (IY1|IY2|W1C Y1)
  (sys.gc::gc-write32 #x00004024 #x90A30004) ; stw r5, 0x04(r3)
  (sys.gc::gc-write32 #x00004028 #x3CA0CAFE) ; lis r5, 0xCAFE
  (sys.gc::gc-write32 #x0000402C #x60A50083) ; ori r5, r5, 0x0083
  (sys.gc::gc-write32 #x00004030 #x90A30000) ; stw r5, 0x00(r3) (HW_IPC_PPCMSG)
  (sys.gc::gc-write32 #x00004034 #x38A00031) ; li r5, 0x31 (IY1|IY2|X1)
  (sys.gc::gc-write32 #x00004038 #x90A30004) ; stw r5, 0x04(r3)
  (sys.gc::gc-write32 #x0000403C #x80A30004) ; lwz r5, 0x04(r3)
  (sys.gc::gc-write32 #x00004040 #x70A60004) ; andi. r6, r5, 0x04 (Y1)
  (sys.gc::gc-write32 #x00004044 #x4182FFF8) ; beq 0x3C
  (sys.gc::gc-write32 #x00004048 #x80A30008) ; lwz r5, 0x08(r3) (HW_IPC_ARMMSG)
  (sys.gc::gc-write32 #x0000404C #x90A40014) ; stw r5, 0x14(r4) (ppc_post_reply)
  (sys.gc::gc-write32 #x00004050 #x38A00034) ; li r5, 0x34 (IY1|IY2|W1C Y1)
  (sys.gc::gc-write32 #x00004054 #x90A30004) ; stw r5, 0x04(r3)
  (sys.gc::gc-write32 #x00004058 #x38A00001) ; li r5, 1
  (sys.gc::gc-write32 #x0000405C #x90A40018) ; stw r5, 0x18(r4) (ppc_done=1)
  (sys.gc::gc-write32 #x00004060 #x48000000) ; b .

  ;; Start Broadway at 80004000h (held in reset until Starlet releases HW_RESETS);
  ;; Starlet starts at FFFF0000h (boot0 ROM).
  (setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80004000)
  (starlet-step-dual 256 2)

  (format t "reload: b0 ~8,'0X b2 ~8,'0X rreq ~D rmmu ~D boot0 ~4,'0X srn ~X inrst ~D pseen ~8,'0X areq ~8,'0X preply ~8,'0X pdone ~D adone ~D ah ~D faults ~D unknown ~D~%"
          (arm-bus-read32 (+ log-pa #x00))
          (arm-bus-read32 (+ log-pa #x04))
          (arm-bus-read32 (+ log-pa #x08))
          (arm-bus-read32 (+ log-pa #x0C))
          sys.gc::*hw-boot0*
          sys.gc::*hw-srnprot*
          (if (sys.gc::hw-ppc-in-reset-p) 1 0)
          (sys.gc::gc-read32 (+ log-pa #x10))
          (arm-bus-read32 (+ log-pa #x1C))
          (sys.gc::gc-read32 (+ log-pa #x14))
          (sys.gc::gc-read32 (+ log-pa #x18))
          (arm-bus-read32 (+ log-pa #x20))
          (arm-halted *starlet*)
          *starlet-mmu-faults*
          sys.gc::*io-unknown-count*))
