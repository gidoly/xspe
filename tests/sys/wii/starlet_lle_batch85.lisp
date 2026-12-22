;;;; starlet_lle_batch85.lisp - Wii LLE Batch 85: Starlet ARM926EJ-S CP15 ID/Cache/TLB,
;;;; MMU Self-Modifying Code Coherency, and Thumb BL/BLX/PUSH/POP-PC/LDMIA/STMIA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Covers:
;;;;   1. CP15 c0 ID/CacheType/TCM reads (MIDR=41069265h, CTR=1D112152h, TCM=00000000h),
;;;;      c7 test-and-clean D-cache (c7,c10,3 & c7,c14,3 -> 40000000h), c7 cache/DWB
;;;;      maintenance MCRs (c7,c5,0 / c7,c6,0 / c7,c10,4), c8 full TLB invalidate MCRs
;;;;      (c8,c5,0 / c8,c6,0 / c8,c7,0), and User-mode CP15 access UND trap (FFFF0004h).
;;;;   2. MMU-enabled self-modifying code over a remapped 4 KiB coarse L2 page
;;;;      (VA 40000000h -> PA 00102000h): execute stub (0x11), patch instruction in
;;;;      place to MOV R0,#0x77, issue MVA D-cache clean / DWB / I-cache invalidate
;;;;      (c7,c10,1 / c7,c10,4 / c7,c5,1), re-execute (0x77), then remap L2[0] to
;;;;      PA 00103000h and invalidate unified TLB by MVA (c8,c7,1) and execute (0x22).
;;;;   3. Thumb interworking & block transfer under MMU: BLX into Thumb at 00104001h,
;;;;      PUSH {R4,R5,LR}, BL Thumb helper (+0x30), STMIA R2!, {R4,R5}, SUB R2,#8,
;;;;      LDMIA R2!, {R0,R1}, ADD R0,R0,R1, POP {R4,R5,PC} returning to ARM mode.
;;;;
;;;; UNVERIFIED against live Hollywood hardware.

(in-package :sys.wii.lle)

;; ---- Part 1: CP15 c0/c7/c8 + User-mode CP15 UND trap ----
(gc-reset)
(starlet-reset)
(sys.gc::hw-write32 #x18C #x00001000) ; HW_BOOT0: map low SRAM at FFFF0000h

(starlet-sram-write32 #x00 #xEA000002) ; B 0x10 (start)
(starlet-sram-write32 #x04 #xEA000015) ; B 0x60 (und_handler)
(starlet-sram-write32 #x10 #xEE100F10) ; MRC p15,0,R0,c0,c0,0 (MIDR)
(starlet-sram-write32 #x14 #xEE101F30) ; MRC p15,0,R1,c0,c0,1 (Cache Type)
(starlet-sram-write32 #x18 #xEE102F50) ; MRC p15,0,R2,c0,c0,2 (TCM Status)
(starlet-sram-write32 #x1C #xEE173F7A) ; MRC p15,0,R3,c7,c10,3 (Test & Clean D$)
(starlet-sram-write32 #x20 #xEE174F7E) ; MRC p15,0,R4,c7,c14,3 (Test, Clean & Inv D$)
(starlet-sram-write32 #x24 #xE3A05000) ; MOV R5, #0
(starlet-sram-write32 #x28 #xEE075F15) ; MCR p15,0,R5,c7,c5,0 (Inv I$)
(starlet-sram-write32 #x2C #xEE075F16) ; MCR p15,0,R5,c7,c6,0 (Inv D$)
(starlet-sram-write32 #x30 #xEE075F9A) ; MCR p15,0,R5,c7,c10,4 (Drain WB)
(starlet-sram-write32 #x34 #xEE085F15) ; MCR p15,0,R5,c8,c5,0 (Inv I-TLB)
(starlet-sram-write32 #x38 #xEE085F16) ; MCR p15,0,R5,c8,c6,0 (Inv D-TLB)
(starlet-sram-write32 #x3C #xEE085F17) ; MCR p15,0,R5,c8,c7,0 (Inv Unified TLB)
(starlet-sram-write32 #x40 #xE59F6028) ; LDR R6, lit_log (0x70)
(starlet-sram-write32 #x44 #xE5860000) ; STR R0, [R6, #0]
(starlet-sram-write32 #x48 #xE5861004) ; STR R1, [R6, #4]
(starlet-sram-write32 #x4C #xE5862008) ; STR R2, [R6, #8]
(starlet-sram-write32 #x50 #xE586300C) ; STR R3, [R6, #12]
(starlet-sram-write32 #x54 #xE5864010) ; STR R4, [R6, #16]
(starlet-sram-write32 #x58 #xE321F0D0) ; MSR CPSR_c, #0xD0 (User mode, IRQ/FIQ masked)
(starlet-sram-write32 #x5C #xEE100F10) ; MRC p15,0,R0,c0,c0,0 (traps to UND)
(starlet-sram-write32 #x60 #xE59F6008) ; und_handler: LDR R6, lit_log (0x70)
(starlet-sram-write32 #x64 #xE59F7008) ; LDR R7, lit_und (0x74)
(starlet-sram-write32 #x68 #xE5867014) ; STR R7, [R6, #20]
(starlet-sram-write32 #x6C #xEAFFFFFE) ; B .
(starlet-sram-write32 #x70 #x00100000) ; lit_log
(starlet-sram-write32 #x74 #xD15E0085) ; lit_und

(starlet-step 48)

(let ((midr (arm-bus-read32 #x00100000))
      (ctr  (arm-bus-read32 #x00100004))
      (tcm  (arm-bus-read32 #x00100008))
      (tcd  (arm-bus-read32 #x0010000C))
      (tci  (arm-bus-read32 #x00100010))
      (und  (arm-bus-read32 #x00100014)))
  (declare (type u32 midr ctr tcm tcd tci und))
  (format t "cp15: midr ~8,'0X ctr ~8,'0X tcm ~8,'0X tc ~8,'0X/~8,'0X und ~8,'0X~%"
          midr ctr tcm tcd tci und))

;; ---- Part 2 & 3: MMU SMC + TLB MVA Remap + Thumb BL/BLX/PUSH/POP-PC/LDMIA/STMIA ----
(gc-reset)
(starlet-reset)
(sys.gc::hw-write32 #x18C #x00001000) ; HW_BOOT0: map low SRAM at FFFF0000h

;; L1 table at 00004000h (1 MiB sections, domain 0, AP=3 RW)
(arm-bus-write32 #x00004000 #x00000C02) ; VA 00000000h -> PA 00000000h
(arm-bus-write32 #x00004004 #x00100C02) ; VA 00100000h -> PA 00100000h
(arm-bus-write32 #x00004360 #x0D800C02) ; VA 0D800000h -> PA 0D800000h
(arm-bus-write32 #x00007FFC #xFFF00C02) ; VA FFF00000h -> PA FFF00000h
(arm-bus-write32 #x00005000 #x00008001) ; VA 40000000h -> Coarse L2 at 00008000h

;; Coarse L2 table at 00008000h (4 KiB small pages, uniform AP=3 RW -> FF2h)
(arm-bus-write32 #x00008000 #x00102FF2) ; VA 40000000h -> PA 00102000h

;; Stub A at PA 00102000h: MOV R0, #0x11 ; BX LR
(arm-bus-write32 #x00102000 #xE3A00011)
(arm-bus-write32 #x00102004 #xE12FFF1E)

;; Stub B at PA 00103000h: MOV R0, #0x22 ; BX LR
(arm-bus-write32 #x00103000 #xE3A00022)
(arm-bus-write32 #x00103004 #xE12FFF1E)

;; Thumb function at PA 00104000h (entry 00104001h)
(arm-bus-write32 #x00104000 #xF000B530) ; PUSH {R4,R5,LR} ; BL +0x1A (hi)
(arm-bus-write32 #x00104004 #x1C04F80D) ; BL +0x1A (lo)   ; MOV R4, R0
(arm-bus-write32 #x00104008 #xC230255A) ; MOV R5, #0x5A    ; STMIA R2!, {R4,R5}
(arm-bus-write32 #x0010400C #xCA033A08) ; SUB R2, #8       ; LDMIA R2!, {R0,R1}
(arm-bus-write32 #x00104010 #xBD301840) ; ADD R0, R0, R1   ; POP {R4,R5,PC}

;; Thumb helper at PA 00104020h: ADD R0, #0x30 ; BX LR
(arm-bus-write32 #x00104020 #x47703030)

;; Starlet ARM program at high SRAM (FFFF0000h)
(starlet-sram-write32 #x00 #xE59F8078) ; LDR R8, lit_log (0x80)
(starlet-sram-write32 #x04 #xE59FD078) ; LDR SP, lit_sp (0x84)
(starlet-sram-write32 #x08 #xE59F1078) ; LDR R1, lit_va (0x88)
(starlet-sram-write32 #x0C #xE12FFF31) ; BLX R1 (1st call -> 0x11)
(starlet-sram-write32 #x10 #xE5880000) ; STR R0, [R8, #0]
(starlet-sram-write32 #x14 #xE59F2070) ; LDR R2, lit_patch (0x8C)
(starlet-sram-write32 #x18 #xE5812000) ; STR R2, [R1, #0] (patch to MOV R0,#0x77)
(starlet-sram-write32 #x1C #xE3A06000) ; MOV R6, #0
(starlet-sram-write32 #x20 #xEE071F3A) ; MCR p15,0,R1,c7,c10,1 (Clean D$ MVA)
(starlet-sram-write32 #x24 #xEE076F9A) ; MCR p15,0,R6,c7,c10,4 (Drain WB)
(starlet-sram-write32 #x28 #xEE071F35) ; MCR p15,0,R1,c7,c5,1  (Inv I$ MVA)
(starlet-sram-write32 #x2C #xE12FFF31) ; BLX R1 (SMC call -> 0x77)
(starlet-sram-write32 #x30 #xE5880004) ; STR R0, [R8, #4]
(starlet-sram-write32 #x34 #xE59F3054) ; LDR R3, lit_l2 (0x90)
(starlet-sram-write32 #x38 #xE59F4054) ; LDR R4, lit_l2_new (0x94)
(starlet-sram-write32 #x3C #xE5834000) ; STR R4, [R3, #0] (remap VA 40000000h -> PA 00103000h)
(starlet-sram-write32 #x40 #xEE081F37) ; MCR p15,0,R1,c8,c7,1 (Inv U-TLB MVA)
(starlet-sram-write32 #x44 #xE12FFF31) ; BLX R1 (remapped call -> 0x22)
(starlet-sram-write32 #x48 #xE5880008) ; STR R0, [R8, #8]
(starlet-sram-write32 #x4C #xE3A00011) ; MOV R0, #0x11
(starlet-sram-write32 #x50 #xE59F2040) ; LDR R2, lit_buf (0x98)
(starlet-sram-write32 #x54 #xE59F3040) ; LDR R3, lit_thumb (0x9C)
(starlet-sram-write32 #x58 #xE12FFF33) ; BLX R3 (Thumb: ((0x11+0x30)+0x5A) = 0x9B)
(starlet-sram-write32 #x5C #xE588000C) ; STR R0, [R8, #12]
(starlet-sram-write32 #x60 #xE5882010) ; STR R2, [R8, #16]
(starlet-sram-write32 #x64 #xE59F5034) ; LDR R5, lit_done (0xA0)
(starlet-sram-write32 #x68 #xE5885014) ; STR R5, [R8, #20]
(starlet-sram-write32 #x6C #xEAFFFFFE) ; B .
(starlet-sram-write32 #x80 #x00100100) ; lit_log
(starlet-sram-write32 #x84 #x00106000) ; lit_sp
(starlet-sram-write32 #x88 #x40000000) ; lit_va
(starlet-sram-write32 #x8C #xE3A00077) ; lit_patch (MOV R0, #0x77)
(starlet-sram-write32 #x90 #x00008000) ; lit_l2
(starlet-sram-write32 #x94 #x00103FF2) ; lit_l2_new
(starlet-sram-write32 #x98 #x00105000) ; lit_buf
(starlet-sram-write32 #x9C #x00104001) ; lit_thumb
(starlet-sram-write32 #xA0 #xB85B0001) ; lit_done

;; Enable MMU: TTBR0=00004000h, DACR=1 (domain 0 client), SCTLR=2001h (HIVECS + MMU)
(setf (aref (arm-cp15 *starlet*) +cp15-ttbr0+) #x00004000
      (aref (arm-cp15 *starlet*) +cp15-dacr+)  #x00000001
      (aref (arm-cp15 *starlet*) +cp15-control+) #x00002001)
(arm-cp15-written *starlet* #x0100 #x00002001)

(starlet-step 96)

(let ((r1     (arm-bus-read32 #x00100100))
      (r2     (arm-bus-read32 #x00100104))
      (r3     (arm-bus-read32 #x00100108))
      (tsum   (arm-bus-read32 #x0010010C))
      (tend   (arm-bus-read32 #x00100110))
      (done   (arm-bus-read32 #x00100114))
      (b0     (arm-bus-read32 #x00105000))
      (b1     (arm-bus-read32 #x00105004))
      (tmode  (if (/= (logand (arm-cpsr *starlet*) #x20) 0) 1 0)))
  (declare (type u32 r1 r2 r3 tsum tend done b0 b1 tmode))
  (format t "smc-thumb: r ~2,'0X/~2,'0X/~2,'0X sum ~2,'0X ptr ~8,'0X buf ~2,'0X/~2,'0X t ~D faults ~D done ~8,'0X unknown ~D~%"
          r1 r2 r3 tsum tend b0 b1 tmode *starlet-mmu-faults* done sys.gc::*io-unknown-count*))
