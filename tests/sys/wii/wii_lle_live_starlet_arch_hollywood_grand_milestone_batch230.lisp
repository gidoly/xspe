;;;; wii_lle_live_starlet_arch_hollywood_grand_milestone_batch230.lisp - Wii LLE Batch 230:
;;;; Unified Live Dual-CPU Grand Milestone combining Batches 226-229:
;;;; Starlet ARM926EJ-S CP15 MMU + L2 4 KiB Coarse Page Tables + Domain/Permission Faults +
;;;; TLBIALL Remap + Thumb-1 BX Interworking + UND + Hollywood HW_ALARM FIQ +
;;;; ARMv5TEJ ISA Suite (QADD/QSUB/SMULBB/SMLABB/CLZ, UMULL/UMLAL/SMULL/SMLAL,
;;;; SWP/SWPB, STMDB/LDMIA) + Broadway PPC32 Release & Full Hollywood IPC Verification.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(defun write-ppc-words (pa words)
  (let ((a pa))
    (dolist (w words)
      (sys.gc::gc-write32 a w)
      (setq a (+ a 4)))))

(defun mem1-read32-le (pa)
  (logior (sys.gc::gc-read8 pa)
          (ash (sys.gc::gc-read8 (+ pa 1)) 8)
          (ash (sys.gc::gc-read8 (+ pa 2)) 16)
          (ash (sys.gc::gc-read8 (+ pa 3)) 24)))

;;; Shared MEM1 mailbox layout (PA 0000A000h, Starlet VA 0000A000h, Broadway EA 8000A000h):
;;;   +00h: dom_dfsr      (0000001Bh: Domain 1 Coarse L2 Page Domain Fault)
;;;   +04h: dom_far       (22000000h)
;;;   +08h: dom_val       (D0AA0230h: loaded after DACR upgrade + TLBIALL + retry)
;;;   +0Ch: perm_ro_val   (524F0230h: User-mode RO load succeeded)
;;;   +10h: perm_dfsr     (0000000Fh: Domain 0 Page Permission Fault)
;;;   +14h: perm_far      (23000000h)
;;;   +18h: l2_remap_val  (66660230h: loaded after L2 remap + TLBIALL)
;;;   +1Ch: thumb_res     (740B0230h: Thumb-1 BLX/BX subroutine return)
;;;   +20h: und_cnt       (00000001h: live UND #xFFFF0004 recovered)
;;;   +24h: fiq_cnt       (00000001h: live Hollywood HW_ALARM FIQ #xFFFF001C handled)
;;;   +28h: qadd_res      (7FFFFFFFh: QADD(70000000h, 20000000h))
;;;   +2Ch: qsub_res      (80000000h: QSUB(90000000h, 20000000h))
;;;   +30h: smulbb_res    (FFFFFFDDh: SMULBB(-5, 7) = -35)
;;;   +34h: smlabb_res    (00000041h: SMLABB(-5, 7, 100) = 65)
;;;   +38h: clz_res       (0000000Bh: CLZ(00100000h) = 11)
;;;   +3Ch: umull_lo      (8000000Fh)
;;;   +40h: umull_hi      (00000002h)
;;;   +44h: umlal_lo      (A000000Fh)
;;;   +48h: umlal_hi      (00000003h)
;;;   +4Ch: smull_lo      (5203D300h)
;;;   +50h: smull_hi      (FFFFFFE9h)
;;;   +54h: smlal_lo      (51B787C0h)
;;;   +58h: smlal_hi      (FFFFFFE9h)
;;;   +5Ch: swp_old       (11223344h)
;;;   +60h: swp_new       (AABBCCDDh)
;;;   +64h: swpb_old      (00000055h)
;;;   +68h: swpb_new      (000000EEh)
;;;   +6Ch: stack_sum     (AAAAAAAAh)
;;;   +70h: sctlr_saved   (00002079h: M=1, V=1)
;;;   +74h: ack_status    (A5A50230h)
;;;   +78h: ipc_done      (00000001h)
;;;   +7Ch: status_irq    (A5A50230h)
;;;   +80h: verify (BE)   (600D0230h)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear shared MEM1 mailbox words.
(dotimes (i 36)
  (sys.gc::gc-write32 (+ #x0000A000 (* i 4)) 0))

;; Seed SWP / SWPB targets and three 4 KiB MEM1 backing pages (little-endian).
(mem-write 32 #x0000B000 #x11223344 :le)
(mem-write 32 #x0000B004 #x00000055 :le)
(mem-write 32 #x0000C000 #xD0AA0230 :le) ; Domain 1 initial page
(mem-write 32 #x0000D000 #x524F0230 :le) ; User-RO page
(mem-write 32 #x0000E000 #x66660230 :le) ; L2 remap target page

;; Build ARMv5TEJ L1 table at PA 00004000h and L2 coarse tables at PA 00008000h / 00009000h.
;; Away from Broadway code at PA 00010000h (EA 80010000h).
(mem-write 32 #x00004000 #x00000C02 :le) ; L1[0x000]: VA 00000000h -> PA 00000000h (MEM1 / mailbox / L2 tables / SWP)
(mem-write 32 #x00004350 #x0D400C02 :le) ; L1[0x0D4]: VA 0D400000h -> PA 0D400000h (low SRAM, Thumb-1 sub)
(mem-write 32 #x00004360 #x0D800C02 :le) ; L1[0x0D8]: VA 0D800000h -> PA 0D800000h (Hollywood MMIO)
(mem-write 32 #x00004880 #x00008021 :le) ; L1[0x220]: VA 22000000h -> Coarse L2 at PA 00008000h (Dom 1, type 01)
(mem-write 32 #x000048C0 #x00009001 :le) ; L1[0x230]: VA 23000000h -> Coarse L2 at PA 00009000h (Dom 0, type 01)
(mem-write 32 #x00007FFC #xFFF00C02 :le) ; L1[0xFFF]: VA FFF00000h -> PA FFF00000h (high SRAM vectors & code)

;; Coarse L2 tables:
;;   PA 00008000h[0]: 4 KiB Small page (type 10), AP=3 (FFh), PA 0000C000h (Domain 1; later remapped to 0000E000h).
;;   PA 00009000h[0]: 4 KiB Small page (type 10), AP=2 (AAh: Priv RW / User RO), PA 0000D000h (Domain 0).
(mem-write 32 #x00008000 #x0000CFF2 :le)
(mem-write 32 #x00009000 #x0000DAA2 :le)

;; Clear pending Starlet/PI IRQs and hold Broadway in reset until Starlet tests finish.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)

;; 1. Starlet SRAM vectors, handlers, Thumb-1 subroutine, and main entry.
(starlet-sram-write32 #x000 #xEA00007E) ; 000: Reset -> main (200h)
(starlet-sram-write32 #x004 #xEA00000D) ; 004: UND -> und (040h)
(starlet-sram-write32 #x008 #xEA000014) ; 008: SVC -> svc (060h)
(starlet-sram-write32 #x00C #xEAFFFFFE) ; 00C: PABT -> B .
(starlet-sram-write32 #x010 #xEA00001A) ; 010: DABT -> dabt (080h)
(starlet-sram-write32 #x014 #xEAFFFFFE) ; 014: rsvd -> B .
(starlet-sram-write32 #x018 #xEA000030) ; 018: IRQ -> irq (0E0h)
(starlet-sram-write32 #x01C #xEA00003F) ; 01C: FIQ -> fiq (120h)
(starlet-sram-write32 #x040 #xE3A02001) ; 040: MOV R2, #1
(starlet-sram-write32 #x044 #xE5892020) ; 044: STR R2, [R9, #0x20] ; und_cnt
(starlet-sram-write32 #x048 #xE1B0F00E) ; 048: MOVS PC, LR (return after UND)
(starlet-sram-write32 #x060 #xE3A030D3) ; 060: MOV R3, #0xD3 (SVC, I=1, F=1)
(starlet-sram-write32 #x064 #xE16FF003) ; 064: MSR SPSR_cxsf, R3
(starlet-sram-write32 #x068 #xE1B0F00E) ; 068: MOVS PC, LR (return to SVC)
(starlet-sram-write32 #x080 #xEE152F10) ; 080: MRC p15, 0, R2, c5, c0, 0 ; DFSR
(starlet-sram-write32 #x084 #xE352001B) ; 084: CMP R2, #0x1B (Dom1 page domain fault?)
(starlet-sram-write32 #x088 #x1A000007) ; 088: BNE dabt_perm (0ACh)
(starlet-sram-write32 #x08C #xE5892000) ; 08C: STR R2, [R9, #0x00] ; dom_dfsr
(starlet-sram-write32 #x090 #xEE162F10) ; 090: MRC p15, 0, R2, c6, c0, 0 ; FAR
(starlet-sram-write32 #x094 #xE5892004) ; 094: STR R2, [R9, #0x04] ; dom_far
(starlet-sram-write32 #x098 #xE3A02005) ; 098: MOV R2, #0x05 (Dom0=Client, Dom1=Client)
(starlet-sram-write32 #x09C #xEE032F10) ; 09C: MCR p15, 0, R2, c3, c0, 0 ; DACR
(starlet-sram-write32 #x0A0 #xE3A02000) ; 0A0: MOV R2, #0
(starlet-sram-write32 #x0A4 #xEE082F17) ; 0A4: MCR p15, 0, R2, c8, c7, 0 ; TLBIALL
(starlet-sram-write32 #x0A8 #xE25EF008) ; 0A8: SUBS PC, LR, #8 (retry faulting load)
(starlet-sram-write32 #x0AC #xE5892010) ; 0AC: STR R2, [R9, #0x10] ; perm_dfsr
(starlet-sram-write32 #x0B0 #xEE162F10) ; 0B0: MRC p15, 0, R2, c6, c0, 0 ; FAR
(starlet-sram-write32 #x0B4 #xE5892014) ; 0B4: STR R2, [R9, #0x14] ; perm_far
(starlet-sram-write32 #x0B8 #xE25EF004) ; 0B8: SUBS PC, LR, #4 (skip faulting store)
(starlet-sram-write32 #x0E0 #xE59FA028) ; 0E0: LDR R10, =0D800000h (110h)
(starlet-sram-write32 #x0E4 #xE59A8000) ; 0E4: LDR R8, [R10, #0x00] ; HW_IPC_PPCMSG
(starlet-sram-write32 #x0E8 #xE59F2024) ; 0E8: LDR R2, =A5A50230h (114h)
(starlet-sram-write32 #x0EC #xE5892074) ; 0EC: STR R2, [R9, #0x74] ; ack_status
(starlet-sram-write32 #x0F0 #xE58A8008) ; 0F0: STR R8, [R10, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x0F4 #xE3A04015) ; 0F4: MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x0F8 #xE58A400C) ; 0F8: STR R4, [R10, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x0FC #xE3A04101) ; 0FC: MOV R4, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x100 #xE58A4038) ; 100: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x104 #xE25EF004) ; 104: SUBS PC, LR, #4
(starlet-sram-write32 #x110 #x0D800000) ; 110: LIT hw_base
(starlet-sram-write32 #x114 #xA5A50230) ; 114: LIT ack_status
(starlet-sram-write32 #x120 #xE59FA028) ; 120: LDR R10, =0D800000h (150h)
(starlet-sram-write32 #x124 #xE59F1028) ; 124: LDR R1,  =0000A000h (154h)
(starlet-sram-write32 #x128 #xE5912024) ; 128: LDR R2, [R1, #0x24] ; fiq_cnt
(starlet-sram-write32 #x12C #xE2822001) ; 12C: ADD R2, R2, #1 ; fiq_cnt++
(starlet-sram-write32 #x130 #xE5812024) ; 130: STR R2, [R1, #0x24] ; save fiq_cnt
(starlet-sram-write32 #x134 #xE3A04001) ; 134: MOV R4, #1 ; +hw-irq-timer+
(starlet-sram-write32 #x138 #xE58A4038) ; 138: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.TIMER
(starlet-sram-write32 #x13C #xE3A04000) ; 13C: MOV R4, #0 ; disarm HW_ALARM & clear FIQ mask
(starlet-sram-write32 #x140 #xE58A4014) ; 140: STR R4, [R10, #0x14] ; HW_ALARM = 0
(starlet-sram-write32 #x144 #xE58A4040) ; 144: STR R4, [R10, #0x40] ; HW_ARMFIQMASK = 0
(starlet-sram-write32 #x148 #xE25EF004) ; 148: SUBS PC, LR, #4
(starlet-sram-write32 #x150 #x0D800000) ; 150: LIT hw_base
(starlet-sram-write32 #x154 #x0000A000) ; 154: LIT mb_va
(starlet-sram-write32 #x1C0 #x02002074) ; 1C0: MOVS R0, #0x74; LSLS R0, R0, #8
(starlet-sram-write32 #x1C4 #x0200300B) ; 1C4: ADDS R0, #0x0B; LSLS R0, R0, #8
(starlet-sram-write32 #x1C8 #x02003002) ; 1C8: ADDS R0, #0x02; LSLS R0, R0, #8
(starlet-sram-write32 #x1CC #x47703030) ; 1CC: ADDS R0, #0x30; BX LR
(starlet-sram-write32 #x200 #xE59F01E8) ; 200: LDR R0, =0D800000h
(starlet-sram-write32 #x204 #xE3A02A01) ; 204: MOV R2, #0x1000
(starlet-sram-write32 #x208 #xE580218C) ; 208: STR R2, [R0, #0x18C] ; HW_BOOT0
(starlet-sram-write32 #x20C #xE59F21E0) ; 20C: LDR R2, =00004000h
(starlet-sram-write32 #x210 #xEE022F10) ; 210: MCR p15, 0, R2, c2, c0, 0 ; TTBR0
(starlet-sram-write32 #x214 #xE3A02001) ; 214: MOV R2, #1 (Dom0=Client, Dom1=NoAccess)
(starlet-sram-write32 #x218 #xEE032F10) ; 218: MCR p15, 0, R2, c3, c0, 0 ; DACR
(starlet-sram-write32 #x21C #xEE112F10) ; 21C: MRC p15, 0, R2, c1, c0, 0 ; SCTLR
(starlet-sram-write32 #x220 #xE3822001) ; 220: ORR R2, R2, #1 ; SCTLR.M = 1
(starlet-sram-write32 #x224 #xEE012F10) ; 224: MCR p15, 0, R2, c1, c0, 0 ; MMU ON
(starlet-sram-write32 #x228 #xE59F91C8) ; 228: LDR R9, =0000A000h ; MEM1 mailbox
(starlet-sram-write32 #x22C #xE59FD1C8) ; 22C: LDR SP, =FFFF0E00h ; SRAM stack
(starlet-sram-write32 #x230 #xEE116F10) ; 230: MRC p15, 0, R6, c1, c0, 0 ; SCTLR
(starlet-sram-write32 #x234 #xE5896070) ; 234: STR R6, [R9, #0x70] ; sctlr_saved
(starlet-sram-write32 #x238 #xE59F41C0) ; 238: LDR R4, =22000000h ; Dom1 L2 page VA
(starlet-sram-write32 #x23C #xE5945000) ; 23C: LDR R5, [R4] -> DABT(DFSR=1B), upgraded, retried!
(starlet-sram-write32 #x240 #xE5895008) ; 240: STR R5, [R9, #0x08] ; dom_val (D0AA0230h)
(starlet-sram-write32 #x244 #xE321F0D0) ; 244: MSR CPSR_c, #0xD0 (User mode, I=1, F=1)
(starlet-sram-write32 #x248 #xE59F41B4) ; 248: LDR R4, =23000000h ; User-RO L2 page VA
(starlet-sram-write32 #x24C #xE5945000) ; 24C: LDR R5, [R4] ; User-RO load succeeds (524F0230h)
(starlet-sram-write32 #x250 #xE589500C) ; 250: STR R5, [R9, #0x0C] ; perm_ro_val
(starlet-sram-write32 #x254 #xE59F61AC) ; 254: LDR R6, =BAD00230h
(starlet-sram-write32 #x258 #xE5846000) ; 258: STR R6, [R4] -> DABT(DFSR=0F), skipped!
(starlet-sram-write32 #x25C #xEF000030) ; 25C: SWI #0x30 (return to SVC, CPSR=D3h)
(starlet-sram-write32 #x260 #xE59F51A4) ; 260: LDR R5, =00008000h ; L2 table VA
(starlet-sram-write32 #x264 #xE59F61A4) ; 264: LDR R6, =0000EFF2h ; PA 0000E000h AP=3 4K
(starlet-sram-write32 #x268 #xE5856000) ; 268: STR R6, [R5] ; remap L2[0] -> PA 0000E000h
(starlet-sram-write32 #x26C #xE3A02000) ; 26C: MOV R2, #0
(starlet-sram-write32 #x270 #xEE082F17) ; 270: MCR p15, 0, R2, c8, c7, 0 ; TLBIALL
(starlet-sram-write32 #x274 #xE59F4184) ; 274: LDR R4, =22000000h ; remapped VA
(starlet-sram-write32 #x278 #xE5946000) ; 278: LDR R6, [R4] ; read 66660230h
(starlet-sram-write32 #x27C #xE5896018) ; 27C: STR R6, [R9, #0x18] ; l2_remap_val
(starlet-sram-write32 #x280 #xE59F418C) ; 280: LDR R4, =0D4001C1h ; Thumb-1 sub (bit0=1)
(starlet-sram-write32 #x284 #xE12FFF34) ; 284: BLX R4 ; R0 = 740B0230h
(starlet-sram-write32 #x288 #xE589001C) ; 288: STR R0, [R9, #0x1C] ; thumb_res
(starlet-sram-write32 #x28C #xE7F000F0) ; 28C: UND #0 -> #xFFFF0004, returns via MOVS PC, LR
(starlet-sram-write32 #x290 #xE59F0158) ; 290: LDR R0, =0D800000h
(starlet-sram-write32 #x294 #xE3A02C01) ; 294: MOV R2, #0x100
(starlet-sram-write32 #x298 #xE5802010) ; 298: STR R2, [R0, #0x10] ; HW_TIMER = 0x100
(starlet-sram-write32 #x29C #xE5902010) ; 29C: LDR R2, [R0, #0x10] ; read HW_TIMER
(starlet-sram-write32 #x2A0 #xE2822002) ; 2A0: ADD R2, R2, #2 ; alarm = HW_TIMER + 2
(starlet-sram-write32 #x2A4 #xE5802014) ; 2A4: STR R2, [R0, #0x14] ; HW_ALARM
(starlet-sram-write32 #x2A8 #xE3A02001) ; 2A8: MOV R2, #1 ; +hw-irq-timer+
(starlet-sram-write32 #x2AC #xE5802040) ; 2AC: STR R2, [R0, #0x40] ; HW_ARMFIQMASK = TIMER
(starlet-sram-write32 #x2B0 #xE321F093) ; 2B0: MSR CPSR_c, #0x93 (SVC, I=1, F=0)
(starlet-sram-write32 #x2B4 #xE5992024) ; 2B4: LDR R2, [R9, #0x24] ; fiq_cnt
(starlet-sram-write32 #x2B8 #xE3520000) ; 2B8: CMP R2, #0
(starlet-sram-write32 #x2BC #x0AFFFFFC) ; 2BC: BEQ wait_fiq
(starlet-sram-write32 #x2C0 #xE321F0D3) ; 2C0: MSR CPSR_c, #0xD3 (SVC, I=1, F=1)
(starlet-sram-write32 #x2C4 #xE328F000) ; 2C4: MSR CPSR_f, #0
(starlet-sram-write32 #x2C8 #xE59F1148) ; 2C8: LDR R1, =70000000h
(starlet-sram-write32 #x2CC #xE59F2148) ; 2CC: LDR R2, =20000000h
(starlet-sram-write32 #x2D0 #xE1023051) ; 2D0: QADD R3, R1, R2 -> 7FFFFFFFh
(starlet-sram-write32 #x2D4 #xE5893028) ; 2D4: STR R3, [R9, #0x28] ; qadd_res
(starlet-sram-write32 #x2D8 #xE59F1140) ; 2D8: LDR R1, =90000000h
(starlet-sram-write32 #x2DC #xE1224051) ; 2DC: QSUB R4, R1, R2 -> 80000000h
(starlet-sram-write32 #x2E0 #xE589402C) ; 2E0: STR R4, [R9, #0x2C] ; qsub_res
(starlet-sram-write32 #x2E4 #xE59F1138) ; 2E4: LDR R1, =0000FFFBh (-5)
(starlet-sram-write32 #x2E8 #xE3A02007) ; 2E8: MOV R2, #7
(starlet-sram-write32 #x2EC #xE1650281) ; 2EC: SMULBB R5, R1, R2 -> FFFFFFDDh (-35)
(starlet-sram-write32 #x2F0 #xE5895030) ; 2F0: STR R5, [R9, #0x30] ; smulbb_res
(starlet-sram-write32 #x2F4 #xE3A03064) ; 2F4: MOV R3, #100
(starlet-sram-write32 #x2F8 #xE1063281) ; 2F8: SMLABB R6, R1, R2, R3 -> 00000041h (65)
(starlet-sram-write32 #x2FC #xE5896034) ; 2FC: STR R6, [R9, #0x34] ; smlabb_res
(starlet-sram-write32 #x300 #xE3A01601) ; 300: MOV R1, #0x00100000
(starlet-sram-write32 #x304 #xE16F7F11) ; 304: CLZ R7, R1 -> 0000000Bh (11)
(starlet-sram-write32 #x308 #xE5897038) ; 308: STR R7, [R9, #0x38] ; clz_res
(starlet-sram-write32 #x30C #xE59F1114) ; 30C: LDR R1, =80000003h
(starlet-sram-write32 #x310 #xE3A02005) ; 310: MOV R2, #5
(starlet-sram-write32 #x314 #xE0854291) ; 314: UMULL R4, R5, R1, R2
(starlet-sram-write32 #x318 #xE589403C) ; 318: STR R4, [R9, #0x3C] ; umull_lo
(starlet-sram-write32 #x31C #xE5895040) ; 31C: STR R5, [R9, #0x40] ; umull_hi
(starlet-sram-write32 #x320 #xE59F1104) ; 320: LDR R1, =10000000h
(starlet-sram-write32 #x324 #xE3A02012) ; 324: MOV R2, #0x12
(starlet-sram-write32 #x328 #xE0A54291) ; 328: UMLAL R4, R5, R1, R2
(starlet-sram-write32 #x32C #xE5894044) ; 32C: STR R4, [R9, #0x44] ; umlal_lo
(starlet-sram-write32 #x330 #xE5895048) ; 330: STR R5, [R9, #0x48] ; umlal_hi
(starlet-sram-write32 #x334 #xE59F10F4) ; 334: LDR R1, =-123456
(starlet-sram-write32 #x338 #xE59F20F4) ; 338: LDR R2, =789012
(starlet-sram-write32 #x33C #xE0C54291) ; 33C: SMULL R4, R5, R1, R2
(starlet-sram-write32 #x340 #xE589404C) ; 340: STR R4, [R9, #0x4C] ; smull_lo
(starlet-sram-write32 #x344 #xE5895050) ; 344: STR R5, [R9, #0x50] ; smull_hi
(starlet-sram-write32 #x348 #xE59F10E8) ; 348: LDR R1, =-1000
(starlet-sram-write32 #x34C #xE59F20E8) ; 34C: LDR R2, =5000
(starlet-sram-write32 #x350 #xE0E54291) ; 350: SMLAL R4, R5, R1, R2
(starlet-sram-write32 #x354 #xE5894054) ; 354: STR R4, [R9, #0x54] ; smlal_lo
(starlet-sram-write32 #x358 #xE5895058) ; 358: STR R5, [R9, #0x58] ; smlal_hi
(starlet-sram-write32 #x35C #xE59F40DC) ; 35C: LDR R4, =0000B000h
(starlet-sram-write32 #x360 #xE59F60DC) ; 360: LDR R6, =AABBCCDDh
(starlet-sram-write32 #x364 #xE1045096) ; 364: SWP R5, R6, [R4]
(starlet-sram-write32 #x368 #xE589505C) ; 368: STR R5, [R9, #0x5C] ; swp_old
(starlet-sram-write32 #x36C #xE5947000) ; 36C: LDR R7, [R4, #0]
(starlet-sram-write32 #x370 #xE5897060) ; 370: STR R7, [R9, #0x60] ; swp_new
(starlet-sram-write32 #x374 #xE2844004) ; 374: ADD R4, R4, #4 ; 0000B004h
(starlet-sram-write32 #x378 #xE3A060EE) ; 378: MOV R6, #0xEE
(starlet-sram-write32 #x37C #xE1445096) ; 37C: SWPB R5, R6, [R4]
(starlet-sram-write32 #x380 #xE5895064) ; 380: STR R5, [R9, #0x64] ; swpb_old
(starlet-sram-write32 #x384 #xE5947000) ; 384: LDR R7, [R4, #0]
(starlet-sram-write32 #x388 #xE5897068) ; 388: STR R7, [R9, #0x68] ; swpb_new
(starlet-sram-write32 #x38C #xE59F40B4) ; 38C: LDR R4, =11111111h
(starlet-sram-write32 #x390 #xE59F50B4) ; 390: LDR R5, =22222222h
(starlet-sram-write32 #x394 #xE59F60B4) ; 394: LDR R6, =33333333h
(starlet-sram-write32 #x398 #xE59F70B4) ; 398: LDR R7, =44444444h
(starlet-sram-write32 #x39C #xE92D00F0) ; 39C: STMDB SP!, {R4-R7}
(starlet-sram-write32 #x3A0 #xE3A04000) ; 3A0: MOV R4, #0
(starlet-sram-write32 #x3A4 #xE3A05000) ; 3A4: MOV R5, #0
(starlet-sram-write32 #x3A8 #xE3A06000) ; 3A8: MOV R6, #0
(starlet-sram-write32 #x3AC #xE3A07000) ; 3AC: MOV R7, #0
(starlet-sram-write32 #x3B0 #xE8BD00F0) ; 3B0: LDMIA SP!, {R4-R7}
(starlet-sram-write32 #x3B4 #xE0844005) ; 3B4: ADD R4, R4, R5
(starlet-sram-write32 #x3B8 #xE0844006) ; 3B8: ADD R4, R4, R6
(starlet-sram-write32 #x3BC #xE0844007) ; 3BC: ADD R4, R4, R7
(starlet-sram-write32 #x3C0 #xE589406C) ; 3C0: STR R4, [R9, #0x6C] ; stack_sum
(starlet-sram-write32 #x3C4 #xE59F0024) ; 3C4: LDR R0, =0D800000h
(starlet-sram-write32 #x3C8 #xE3A02010) ; 3C8: MOV R2, #0x10 ; IY1
(starlet-sram-write32 #x3CC #xE580200C) ; 3CC: STR R2, [R0, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x3D0 #xE3A02101) ; 3D0: MOV R2, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x3D4 #xE580203C) ; 3D4: STR R2, [R0, #0x3C] ; HW_ARMIRQMASK
(starlet-sram-write32 #x3D8 #xE3E02000) ; 3D8: MVN R2, #0 ; FFFFFFFFh
(starlet-sram-write32 #x3DC #xE5802194) ; 3DC: STR R2, [R0, #0x194] ; HW_RESETS (release Broadway)
(starlet-sram-write32 #x3E0 #xE321F053) ; 3E0: MSR CPSR_c, #0x53 (SVC, I=0, F=1)
(starlet-sram-write32 #x3E4 #xE3A02000) ; 3E4: MOV R2, #0
(starlet-sram-write32 #x3E8 #xEE072F90) ; 3E8: MCR p15, 0, R2, c7, c0, 4 ; WFI
(starlet-sram-write32 #x3EC #xEAFFFFFC) ; 3EC: B wfi_loop
(starlet-sram-write32 #x3F0 #x0D800000) ; 3F0: LIT hw_base
(starlet-sram-write32 #x3F4 #x00004000) ; 3F4: LIT l1_pa
(starlet-sram-write32 #x3F8 #x0000A000) ; 3F8: LIT mb_va
(starlet-sram-write32 #x3FC #xFFFF0E00) ; 3FC: LIT sp_top
(starlet-sram-write32 #x400 #x22000000) ; 400: LIT dom1_va
(starlet-sram-write32 #x404 #x23000000) ; 404: LIT ro_va
(starlet-sram-write32 #x408 #xBAD00230) ; 408: LIT bad_val
(starlet-sram-write32 #x40C #x00008000) ; 40C: LIT l2_tbl
(starlet-sram-write32 #x410 #x0000EFF2) ; 410: LIT l2_new
(starlet-sram-write32 #x414 #x0D4001C1) ; 414: LIT thumb_sub
(starlet-sram-write32 #x418 #x70000000) ; 418: LIT qadd_a
(starlet-sram-write32 #x41C #x20000000) ; 41C: LIT q_b
(starlet-sram-write32 #x420 #x90000000) ; 420: LIT qsub_a
(starlet-sram-write32 #x424 #x0000FFFB) ; 424: LIT neg5
(starlet-sram-write32 #x428 #x80000003) ; 428: LIT umull_a
(starlet-sram-write32 #x42C #x10000000) ; 42C: LIT umlal_a
(starlet-sram-write32 #x430 #xFFFE1DC0) ; 430: LIT smull_a
(starlet-sram-write32 #x434 #x000C0A14) ; 434: LIT smull_b
(starlet-sram-write32 #x438 #xFFFFFC18) ; 438: LIT smlal_a
(starlet-sram-write32 #x43C #x00001388) ; 43C: LIT smlal_b
(starlet-sram-write32 #x440 #x0000B000) ; 440: LIT swp_addr
(starlet-sram-write32 #x444 #xAABBCCDD) ; 444: LIT swp_new
(starlet-sram-write32 #x448 #x11111111) ; 448: LIT r4_val
(starlet-sram-write32 #x44C #x22222222) ; 44C: LIT r5_val
(starlet-sram-write32 #x450 #x33333333) ; 450: LIT r6_val
(starlet-sram-write32 #x454 #x44444444) ; 454: LIT r7_val

;; 2. Broadway external interrupt handler at physical 00000500h (real mode, MSR[DR]=0):
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (0000A000h)
    (li 8 #x74)
    (lwbrx 12 11 8)                      ; ack_status (LE->BE) = A5A50230h
    (li 8 #x7C) (stwbrx 12 11 8)         ; status_irq = A5A50230h
    (li 9 1)
    (li 8 #x78) (stwbrx 9 11 8)          ; ipc_done = 1
    (li 9 #x14)
    (stw 9 #x04 10)                      ; HW_IPC_PPCCTRL = IY1|Y1 (ack Y1)
    (lis 9 #x4000)
    (stw 9 #x30 10)                      ; W1C HW_PPCIRQFLAG.IPC
    (lis 10 #x0C00) (ori 10 10 #x3000)
    (li 9 #x4000)
    (stw 9 0 10)                         ; W1C PI_INTSR (+int-acr+)
    (rfi))
  #x500))

;; 3. Broadway main at physical 00010000h (EA 80010000h):
(let ((prog
       '((lis 3 #xCC00) (ori 3 3 #x3000)
         (li 4 -1) (stw 4 0 3)               ; clear PI_INTSR
         (li 4 #x4000) (stw 4 4 3)           ; PI_INTMR = +int-acr+
         (lis 3 #xCD00)
         (lis 4 #x4000) (stw 4 #x34 3)       ; HW_PPCIRQMASK = +hw-irq-ipc+
         (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4) ; MSR[EE] = 1
         (lis 5 #x8000) (ori 5 5 #xA000)     ; r5 = MB_EA (8000A000h, MEM1)
         ;; Send IPC ping to Starlet SRAM IRQ handler (FFFF0018h)
         (lis 6 #x0000) (ori 6 6 #xA000)
         (stw 6 0 3)                         ; HW_IPC_PPCMSG = 0000A000h
         (li 6 #x11) (stw 6 4 3)             ; HW_IPC_PPCCTRL = IY1|X1
         wait_ipc
         (li 8 #x78) (lwbrx 7 5 8)
         (cmpwi 7 0)
         (beq wait_ipc)
         ;; Verify MMU Domain Fault, Permission Fault, and L2 Remap
         (li 8 #x00) (lwbrx 7 5 8) (cmpwi 7 #x1B) (bne fail)
         (li 8 #x04) (lwbrx 7 5 8) (lis 9 #x2200) (cmpw 7 9) (bne fail)
         (li 8 #x08) (lwbrx 7 5 8) (lis 9 #xD0AA) (ori 9 9 #x0230) (cmpw 7 9) (bne fail)
         (li 8 #x0C) (lwbrx 7 5 8) (lis 9 #x524F) (ori 9 9 #x0230) (cmpw 7 9) (bne fail)
         (li 8 #x10) (lwbrx 7 5 8) (cmpwi 7 #x0F) (bne fail)
         (li 8 #x14) (lwbrx 7 5 8) (lis 9 #x2300) (cmpw 7 9) (bne fail)
         (li 8 #x18) (lwbrx 7 5 8) (lis 9 #x6666) (ori 9 9 #x0230) (cmpw 7 9) (bne fail)
         ;; Verify Thumb-1, UND, and FIQ
         (li 8 #x1C) (lwbrx 7 5 8) (lis 9 #x740B) (ori 9 9 #x0230) (cmpw 7 9) (bne fail)
         (li 8 #x20) (lwbrx 7 5 8) (cmpwi 7 1) (bne fail)
         (li 8 #x24) (lwbrx 7 5 8) (cmpwi 7 1) (bne fail)
         ;; Verify ARMv5TEJ DSP/Saturating suite
         (li 8 #x28) (lwbrx 7 5 8) (lis 9 #x7FFF) (ori 9 9 #xFFFF) (cmpw 7 9) (bne fail)
         (li 8 #x2C) (lwbrx 7 5 8) (lis 9 #x8000) (cmpw 7 9) (bne fail)
         (li 8 #x30) (lwbrx 7 5 8) (lis 9 #xFFFF) (ori 9 9 #xFFDD) (cmpw 7 9) (bne fail)
         (li 8 #x34) (lwbrx 7 5 8) (cmpwi 7 #x41) (bne fail)
         (li 8 #x38) (lwbrx 7 5 8) (cmpwi 7 #x0B) (bne fail)
         ;; Verify 64-bit Multiply-Long suite
         (li 8 #x3C) (lwbrx 7 5 8) (lis 9 #x8000) (ori 9 9 #x000F) (cmpw 7 9) (bne fail)
         (li 8 #x40) (lwbrx 7 5 8) (cmpwi 7 2) (bne fail)
         (li 8 #x44) (lwbrx 7 5 8) (lis 9 #xA000) (ori 9 9 #x000F) (cmpw 7 9) (bne fail)
         (li 8 #x48) (lwbrx 7 5 8) (cmpwi 7 3) (bne fail)
         (li 8 #x4C) (lwbrx 7 5 8) (lis 9 #x5203) (ori 9 9 #xD300) (cmpw 7 9) (bne fail)
         (li 8 #x50) (lwbrx 7 5 8) (lis 9 #xFFFF) (ori 9 9 #xFFE9) (cmpw 7 9) (bne fail)
         (li 8 #x54) (lwbrx 7 5 8) (lis 9 #x51B7) (ori 9 9 #x87C0) (cmpw 7 9) (bne fail)
         (li 8 #x58) (lwbrx 7 5 8) (lis 9 #xFFFF) (ori 9 9 #xFFE9) (cmpw 7 9) (bne fail)
         ;; Verify SWP/SWPB & STMDB/LDMIA stack round-trip
         (li 8 #x5C) (lwbrx 7 5 8) (lis 9 #x1122) (ori 9 9 #x3344) (cmpw 7 9) (bne fail)
         (li 8 #x60) (lwbrx 7 5 8) (lis 9 #xAABB) (ori 9 9 #xCCDD) (cmpw 7 9) (bne fail)
         (li 8 #x64) (lwbrx 7 5 8) (cmpwi 7 #x55) (bne fail)
         (li 8 #x68) (lwbrx 7 5 8) (cmpwi 7 #xEE) (bne fail)
         (li 8 #x6C) (lwbrx 7 5 8) (lis 9 #xAAAA) (ori 9 9 #xAAAA) (cmpw 7 9) (bne fail)
         ;; Verify IPC ack
         (li 8 #x7C) (lwbrx 7 5 8) (lis 9 #xA5A5) (ori 9 9 #x0230) (cmpw 7 9) (bne fail)
         (lis 9 #x600D) (ori 9 9 #x0230)
         (stw 9 #x80 5)
         (b spin)
         fail
         (lis 9 #xDEAD) (ori 9 9 #x0230)
         (stw 9 #x80 5)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway PC at 80010000h (held in reset until Starlet releases it).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 4096 4)

(let ((sctlr (mem1-read32-le #x0000A070)))
  (format t "mmu: dom-dfsr ~8,'0X dom-far ~8,'0X dom-val ~8,'0X ro ~8,'0X perm-dfsr ~8,'0X perm-far ~8,'0X remap ~8,'0X mmu-faults ~D~%"
          (mem1-read32-le #x0000A000)
          (mem1-read32-le #x0000A004)
          (mem1-read32-le #x0000A008)
          (mem1-read32-le #x0000A00C)
          (mem1-read32-le #x0000A010)
          (mem1-read32-le #x0000A014)
          (mem1-read32-le #x0000A018)
          *starlet-mmu-faults*)
  (format t "mode: thumb ~8,'0X und-cnt ~D fiq-cnt ~D fiqmask ~8,'0X sctlr ~8,'0X~%"
          (mem1-read32-le #x0000A01C)
          (mem1-read32-le #x0000A020)
          (mem1-read32-le #x0000A024)
          (sys.gc::hw-read32 #x040)
          sctlr)
  (format t "dsp: qadd ~8,'0X qsub ~8,'0X smulbb ~8,'0X smlabb ~8,'0X clz ~8,'0X~%"
          (mem1-read32-le #x0000A028)
          (mem1-read32-le #x0000A02C)
          (mem1-read32-le #x0000A030)
          (mem1-read32-le #x0000A034)
          (mem1-read32-le #x0000A038))
  (format t "mull: umull ~8,'0X:~8,'0X umlal ~8,'0X:~8,'0X smull ~8,'0X:~8,'0X smlal ~8,'0X:~8,'0X~%"
          (mem1-read32-le #x0000A040)
          (mem1-read32-le #x0000A03C)
          (mem1-read32-le #x0000A048)
          (mem1-read32-le #x0000A044)
          (mem1-read32-le #x0000A050)
          (mem1-read32-le #x0000A04C)
          (mem1-read32-le #x0000A058)
          (mem1-read32-le #x0000A054))
  (format t "mem: swp ~8,'0X->~8,'0X swpb ~8,'0X->~8,'0X stack-sum ~8,'0X~%"
          (mem1-read32-le #x0000A05C)
          (mem1-read32-le #x0000A060)
          (mem1-read32-le #x0000A064)
          (mem1-read32-le #x0000A068)
          (mem1-read32-le #x0000A06C))
  (format t "ipc: ack ~8,'0X irq ~8,'0X done ~D verify ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
          (mem1-read32-le #x0000A074)
          (mem1-read32-le #x0000A07C)
          (mem1-read32-le #x0000A078)
          (sys.gc::gc-read32 #x0000A080)
          (sys.gc::hw-read32 #x038)
          (sys.gc::hw-read32 #x030))
  (format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*))
