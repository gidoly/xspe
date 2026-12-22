;;;; wii_lle_live_starlet_mmu_perm_armv5te_batch228.lisp - Wii LLE Batch 228:
;;;; Live Starlet ARM926EJ-S CP15 Domain/Permission Faults (DACR Domain Fault +
;;;; User-Mode RO Page Permission Fault) + ARMv5TEJ DSP/Saturating Instructions
;;;; (QADD/QSUB/SMULBB/SMLABB/CLZ) + Broadway IPC.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(defun write-ppc-words (pa words)
  (let ((a pa))
    (dolist (w words)
      (sys.gc::gc-write32 a w)
      (setq a (+ a 4)))))

(defun mem2-read32-le (pa)
  (logior (sys.gc::gc-read8 pa)
          (ash (sys.gc::gc-read8 (+ pa 1)) 8)
          (ash (sys.gc::gc-read8 (+ pa 2)) 16)
          (ash (sys.gc::gc-read8 (+ pa 3)) 24)))

;;; Shared MEM2 mailbox layout (PA 10004000h, Starlet VA 20004000h, Broadway EA D0004000h):
;;;   +00h: dom_dfsr        (0000001Bh: Domain 1 Coarse L2 Page Domain Fault)
;;;   +04h: dom_far         (22000000h)
;;;   +08h: dom_spsr        (000000D3h)
;;;   +0Ch: dom_lr          (FFFF0240h)
;;;   +10h: dom_val         (D0AA0228h: loaded after DACR upgrade + TLBIALL + retry)
;;;   +14h: perm_ro_val     (524F0228h: User-mode RO load succeeded)
;;;   +18h: perm_dfsr       (0000000Fh: Domain 0 Page Permission Fault)
;;;   +1Ch: perm_far        (23000000h)
;;;   +20h: perm_spsr       (000000D0h)
;;;   +24h: perm_lr         (FFFF025Ch)
;;;   +28h: qadd_res        (7FFFFFFFh: QADD(70000000h, 20000000h))
;;;   +2Ch: qsub_res        (80000000h: QSUB(90000000h, 20000000h))
;;;   +30h: smulbb_res      (FFFFFFDDh: SMULBB(-5, 7) = -35)
;;;   +34h: smlabb_res      (00000041h: SMLABB(-5, 7, 100) = 65)
;;;   +38h: clz_res         (0000000Bh: CLZ(00100000h) = 11)
;;;   +3Ch: dsp_q_flag      (08000000h: CPSR.Q sticky flag set)
;;;   +40h: sctlr_saved     (00002079h: M=1, V=1)
;;;   +44h: ack_status      (A5A50228h)
;;;   +48h: done            (00000001h)
;;;   +4Ch: status_irq      (A5A50228h)
;;;   +50h: verify_ok (BE)  (600D0228h)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear shared mailbox words.
(dotimes (i 24)
  (sys.gc::gc-write32 (+ #x10004000 (* i 4)) 0))

;; Seed two 4 KiB physical pages in MEM2 for Domain 1 and User-RO permission tests.
(mem-write 32 #x10007000 #xD0AA0228 :le)
(mem-write 32 #x10008000 #x524F0228 :le)

;; Build ARMv5TEJ L1 table at PA 00004000h and L2 coarse page tables at PA 00008000h / 00009000h.
;; Away from Broadway code at PA 00010000h (EA 80010000h).
(mem-write 32 #x00004350 #x0D400C02 :le) ; L1[0x0D4]: VA 0D400000h -> PA 0D400000h (low SRAM)
(mem-write 32 #x00004360 #x0D800C02 :le) ; L1[0x0D8]: VA 0D800000h -> PA 0D800000h (Hollywood MMIO)
(mem-write 32 #x00004800 #x10000C02 :le) ; L1[0x200]: VA 20000000h -> PA 10000000h (MEM2 alias, dom 0, AP=3)
(mem-write 32 #x00004880 #x00008021 :le) ; L1[0x220]: VA 22000000h -> Coarse L2 at PA 00008000h (dom 1, type 01)
(mem-write 32 #x000048C0 #x00009001 :le) ; L1[0x230]: VA 23000000h -> Coarse L2 at PA 00009000h (dom 0, type 01)
(mem-write 32 #x00007FFC #xFFF00C02 :le) ; L1[0xFFF]: VA FFF00000h -> PA FFF00000h (high SRAM vectors, dom 0, AP=3)

;; Coarse L2 tables:
;;   PA 00008000h[0]: 4 KiB Small page (type 10), uniform AP=3 (FFh), PA 10007000h (in Domain 1).
;;   PA 00009000h[0]: 4 KiB Small page (type 10), uniform AP=2 (AAh: Priv RW / User RO), PA 10008000h (in Domain 0).
(mem-write 32 #x00008000 #x10007FF2 :le)
(mem-write 32 #x00009000 #x10008AA2 :le)

;; Clear pending Starlet/PI IRQs and hold Broadway in reset until Starlet tests finish.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)

;; 1. Starlet SRAM vectors (000h..01Ch), SVC (080h), DABT (0C0h), IRQ (120h), and main entry (200h).
(starlet-sram-write32 #x000 #xEA00007E) ; 000: Reset -> main (200h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; 004: UND -> B .
(starlet-sram-write32 #x008 #xEA00001C) ; 008: SVC -> svc (080h)
(starlet-sram-write32 #x00C #xEAFFFFFE) ; 00C: PABT -> B .
(starlet-sram-write32 #x010 #xEA00002A) ; 010: DABT -> dabt (0C0h)
(starlet-sram-write32 #x014 #xEAFFFFFE) ; 014: rsvd -> B .
(starlet-sram-write32 #x018 #xEA000040) ; 018: IRQ -> irq (120h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; 01C: FIQ -> B .

;; SVC handler (080h): return to SVC mode (CPSR=D3h)
(starlet-sram-write32 #x080 #xE3A030D3) ; 080: MOV R3, #0xD3 (SVC, I=1, F=1)
(starlet-sram-write32 #x084 #xE16FF003) ; 084: MSR SPSR_cxsf, R3
(starlet-sram-write32 #x088 #xE1B0F00E) ; 088: MOVS PC, LR (return to SVC)

;; DABT handler (0C0h): straight-line, never clobbers LR_abt
(starlet-sram-write32 #x0C0 #xEE152F10) ; 0C0: MRC p15, 0, R2, c5, c0, 0 ; DFSR
(starlet-sram-write32 #x0C4 #xE352001B) ; 0C4: CMP R2, #0x1B (Dom1 page domain fault?)
(starlet-sram-write32 #x0C8 #x1A00000A) ; 0C8: BNE dabt_perm (0F8h)
(starlet-sram-write32 #x0CC #xE5892000) ; 0CC: STR R2, [R9, #0x00] ; dom_dfsr
(starlet-sram-write32 #x0D0 #xEE162F10) ; 0D0: MRC p15, 0, R2, c6, c0, 0 ; FAR
(starlet-sram-write32 #x0D4 #xE5892004) ; 0D4: STR R2, [R9, #0x04] ; dom_far
(starlet-sram-write32 #x0D8 #xE14F2000) ; 0D8: MRS R2, SPSR
(starlet-sram-write32 #x0DC #xE5892008) ; 0DC: STR R2, [R9, #0x08] ; dom_spsr
(starlet-sram-write32 #x0E0 #xE589E00C) ; 0E0: STR LR, [R9, #0x0C] ; dom_lr
(starlet-sram-write32 #x0E4 #xE3A02005) ; 0E4: MOV R2, #0x05 (Dom0=Client, Dom1=Client)
(starlet-sram-write32 #x0E8 #xEE032F10) ; 0E8: MCR p15, 0, R2, c3, c0, 0 ; DACR
(starlet-sram-write32 #x0EC #xE3A02000) ; 0EC: MOV R2, #0
(starlet-sram-write32 #x0F0 #xEE082F17) ; 0F0: MCR p15, 0, R2, c8, c7, 0 ; TLBIALL
(starlet-sram-write32 #x0F4 #xE25EF008) ; 0F4: SUBS PC, LR, #8 (retry faulting load)
;; dabt_perm (0F8h)
(starlet-sram-write32 #x0F8 #xE5892018) ; 0F8: STR R2, [R9, #0x18] ; perm_dfsr
(starlet-sram-write32 #x0FC #xEE162F10) ; 0FC: MRC p15, 0, R2, c6, c0, 0 ; FAR
(starlet-sram-write32 #x100 #xE589201C) ; 100: STR R2, [R9, #0x1C] ; perm_far
(starlet-sram-write32 #x104 #xE14F2000) ; 104: MRS R2, SPSR
(starlet-sram-write32 #x108 #xE5892020) ; 108: STR R2, [R9, #0x20] ; perm_spsr
(starlet-sram-write32 #x10C #xE589E024) ; 10C: STR LR, [R9, #0x24] ; perm_lr
(starlet-sram-write32 #x110 #xE25EF004) ; 110: SUBS PC, LR, #4 (skip faulting store)

;; IRQ handler (120h): straight-line, never clobbers LR_irq
(starlet-sram-write32 #x120 #xE59FA024) ; 120: LDR R10, =0D800000h (14Ch)
(starlet-sram-write32 #x124 #xE59A8000) ; 124: LDR R8, [R10, #0x00] ; HW_IPC_PPCMSG
(starlet-sram-write32 #x128 #xE59F2020) ; 128: LDR R2, =A5A50228h (150h)
(starlet-sram-write32 #x12C #xE5892044) ; 12C: STR R2, [R9, #0x44] ; ack_status
(starlet-sram-write32 #x130 #xE58A8008) ; 130: STR R8, [R10, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x134 #xE3A04015) ; 134: MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x138 #xE58A400C) ; 138: STR R4, [R10, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x13C #xE3A04101) ; 13C: MOV R4, #0x40000000 (+hw-irq-ipc+)
(starlet-sram-write32 #x140 #xE58A4038) ; 140: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x144 #xE25EF004) ; 144: SUBS PC, LR, #4
(starlet-sram-write32 #x14C #x0D800000) ; 14C: LIT hw_base
(starlet-sram-write32 #x150 #xA5A50228) ; 150: LIT ack_status

;; Main entry (200h)
(starlet-sram-write32 #x200 #xE59F00F8) ; 200: LDR R0, =0D800000h (300h)
(starlet-sram-write32 #x204 #xE3A02A01) ; 204: MOV R2, #0x1000
(starlet-sram-write32 #x208 #xE580218C) ; 208: STR R2, [R0, #0x18C] ; HW_BOOT0
(starlet-sram-write32 #x20C #xE59F20F0) ; 20C: LDR R2, =00004000h (304h) ; l1_pa
(starlet-sram-write32 #x210 #xEE022F10) ; 210: MCR p15, 0, R2, c2, c0, 0 ; TTBR0
(starlet-sram-write32 #x214 #xE3A02001) ; 214: MOV R2, #1 (Dom0=Client, Dom1=NoAccess)
(starlet-sram-write32 #x218 #xEE032F10) ; 218: MCR p15, 0, R2, c3, c0, 0 ; DACR
(starlet-sram-write32 #x21C #xEE112F10) ; 21C: MRC p15, 0, R2, c1, c0, 0 ; SCTLR
(starlet-sram-write32 #x220 #xE3822001) ; 220: ORR R2, R2, #1 ; SCTLR.M = 1
(starlet-sram-write32 #x224 #xEE012F10) ; 224: MCR p15, 0, R2, c1, c0, 0 ; MMU ON
(starlet-sram-write32 #x228 #xE59F90D8) ; 228: LDR R9, =20004000h (308h) ; mb_va
(starlet-sram-write32 #x22C #xEE116F10) ; 22C: MRC p15, 0, R6, c1, c0, 0 ; SCTLR
(starlet-sram-write32 #x230 #xE5896040) ; 230: STR R6, [R9, #0x40] ; sctlr_saved
;; Domain Fault & Recovery: VA 22000000h (Domain 1, initially NoAccess -> DACR upgrade -> retry)
(starlet-sram-write32 #x234 #xE59F40D0) ; 234: LDR R4, =22000000h (30Ch) ; dom1_va
(starlet-sram-write32 #x238 #xE5945000) ; 238: LDR R5, [R4] -> DABT(DFSR=1B, FAR=22000000h), upgraded, retried!
(starlet-sram-write32 #x23C #xE5895010) ; 23C: STR R5, [R9, #0x10] ; dom_val (D0AA0228h)
;; User-Mode RO Page Permission Fault & Recovery: VA 23000000h (AP=2, Priv RW / User RO)
(starlet-sram-write32 #x240 #xE321F0D0) ; 240: MSR CPSR_c, #0xD0 (User mode, I=1, F=1)
(starlet-sram-write32 #x244 #xE59F40C4) ; 244: LDR R4, =23000000h (310h) ; ro_va
(starlet-sram-write32 #x248 #xE5945000) ; 248: LDR R5, [R4] ; User RO load succeeds (524F0228h)
(starlet-sram-write32 #x24C #xE5895014) ; 24C: STR R5, [R9, #0x14] ; perm_ro_val
(starlet-sram-write32 #x250 #xE59F60BC) ; 250: LDR R6, =BAD00228h (314h) ; poison store value
(starlet-sram-write32 #x254 #xE5846000) ; 254: STR R6, [R4] -> DABT(DFSR=0F, FAR=23000000h), skipped!
(starlet-sram-write32 #x258 #xEF000001) ; 258: SWI #0x01 (return to SVC mode, CPSR=D3h)
;; ARMv5TEJ DSP/Saturating Suite
(starlet-sram-write32 #x25C #xE328F000) ; 25C: MSR CPSR_f, #0 (clear N,Z,C,V,Q)
(starlet-sram-write32 #x260 #xE59F10B0) ; 260: LDR R1, =70000000h (318h)
(starlet-sram-write32 #x264 #xE59F20B0) ; 264: LDR R2, =20000000h (31Ch)
(starlet-sram-write32 #x268 #xE1023051) ; 268: QADD R3, R1, R2 -> 7FFFFFFFh, Q=1
(starlet-sram-write32 #x26C #xE5893028) ; 26C: STR R3, [R9, #0x28] ; qadd_res
(starlet-sram-write32 #x270 #xE59F10A8) ; 270: LDR R1, =90000000h (320h)
(starlet-sram-write32 #x274 #xE1224051) ; 274: QSUB R4, R1, R2 -> 80000000h, Q=1
(starlet-sram-write32 #x278 #xE589402C) ; 278: STR R4, [R9, #0x2C] ; qsub_res
(starlet-sram-write32 #x27C #xE59F10A0) ; 27C: LDR R1, =0000FFFBh (324h) ; -5
(starlet-sram-write32 #x280 #xE3A02007) ; 280: MOV R2, #7
(starlet-sram-write32 #x284 #xE1650281) ; 284: SMULBB R5, R1, R2 -> FFFFFFDDh (-35)
(starlet-sram-write32 #x288 #xE5895030) ; 288: STR R5, [R9, #0x30] ; smulbb_res
(starlet-sram-write32 #x28C #xE3A03064) ; 28C: MOV R3, #100
(starlet-sram-write32 #x290 #xE1063281) ; 290: SMLABB R6, R1, R2, R3 -> 00000041h (65)
(starlet-sram-write32 #x294 #xE5896034) ; 294: STR R6, [R9, #0x34] ; smlabb_res
(starlet-sram-write32 #x298 #xE3A01601) ; 298: MOV R1, #0x00100000
(starlet-sram-write32 #x29C #xE16F7F11) ; 29C: CLZ R7, R1 -> 0000000Bh (11)
(starlet-sram-write32 #x2A0 #xE5897038) ; 2A0: STR R7, [R9, #0x38] ; clz_res
(starlet-sram-write32 #x2A4 #xE10F8000) ; 2A4: MRS R8, CPSR
(starlet-sram-write32 #x2A8 #xE2088302) ; 2A8: AND R8, R8, #0x08000000 (CPSR.Q sticky bit)
(starlet-sram-write32 #x2AC #xE589803C) ; 2AC: STR R8, [R9, #0x3C] ; dsp_q_flag
;; Arm Hollywood IPC IRQ & release Broadway
(starlet-sram-write32 #x2B0 #xE59F0048) ; 2B0: LDR R0, =0D800000h (300h)
(starlet-sram-write32 #x2B4 #xE3A02010) ; 2B4: MOV R2, #0x10 ; IY1
(starlet-sram-write32 #x2B8 #xE580200C) ; 2B8: STR R2, [R0, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x2BC #xE3A02101) ; 2BC: MOV R2, #0x40000000 (+hw-irq-ipc+)
(starlet-sram-write32 #x2C0 #xE580203C) ; 2C0: STR R2, [R0, #0x3C] ; HW_ARMIRQMASK = IPC
(starlet-sram-write32 #x2C4 #xE3E02000) ; 2C4: MVN R2, #0 (FFFFFFFFh)
(starlet-sram-write32 #x2C8 #xE5802194) ; 2C8: STR R2, [R0, #0x194] ; HW_RESETS (release Broadway)
(starlet-sram-write32 #x2CC #xE321F053) ; 2CC: MSR CPSR_c, #0x53 (SVC, I=0, F=1)
(starlet-sram-write32 #x2D0 #xE3A02000) ; 2D0: MOV R2, #0
(starlet-sram-write32 #x2D4 #xEE072F90) ; 2D4: MCR p15, 0, R2, c7, c0, 4 ; WFI
(starlet-sram-write32 #x2D8 #xEAFFFFFC) ; 2D8: B wfi_loop (2D0h)
;; Literal pool (300h)
(starlet-sram-write32 #x300 #x0D800000) ; 300: LIT hw_base
(starlet-sram-write32 #x304 #x00004000) ; 304: LIT l1_pa
(starlet-sram-write32 #x308 #x20004000) ; 308: LIT mb_va
(starlet-sram-write32 #x30C #x22000000) ; 30C: LIT dom1_va
(starlet-sram-write32 #x310 #x23000000) ; 310: LIT ro_va
(starlet-sram-write32 #x314 #xBAD00228) ; 314: LIT bad_val
(starlet-sram-write32 #x318 #x70000000) ; 318: LIT qadd_a
(starlet-sram-write32 #x31C #x20000000) ; 31C: LIT q_b
(starlet-sram-write32 #x320 #x90000000) ; 320: LIT qsub_a
(starlet-sram-write32 #x324 #x0000FFFB) ; 324: LIT neg5

;; 2. Broadway external interrupt handler at physical 00000500h (real mode, MSR[DR]=0):
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (10004000h)
    (li 8 #x44)
    (lwbrx 12 11 8)                      ; ack_status (LE->BE) = A5A50228h
    (li 8 #x4C) (stwbrx 12 11 8)         ; status_irq = A5A50228h
    (li 9 1)
    (li 8 #x48) (stwbrx 9 11 8)          ; done = 1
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
         (lis 5 #xD000) (ori 5 5 #x4000)     ; r5 = MB_EA (D0004000h)
         ;; Send IPC ping to Starlet SRAM IRQ handler (FFFF0018h)
         (lis 6 #x1000) (ori 6 6 #x4000)
         (stw 6 0 3)                         ; HW_IPC_PPCMSG = 10004000h
         (li 6 #x11) (stw 6 4 3)             ; HW_IPC_PPCCTRL = IY1|X1
         wait_ack
         (li 8 #x48) (lwbrx 7 5 8)
         (cmpwi 7 0)
         (beq wait_ack)
         ;; Verify Domain Fault & Recovery
         (li 8 #x00) (lwbrx 7 5 8)
         (cmpwi 7 #x1B) (bne fail)           ; dom_dfsr == 1Bh
         (li 8 #x04) (lwbrx 7 5 8)
         (lis 9 #x2200)
         (cmpw 7 9) (bne fail)               ; dom_far == 22000000h
         (li 8 #x08) (lwbrx 7 5 8)
         (cmpwi 7 #xD3) (bne fail)           ; dom_spsr == D3h
         (li 8 #x0C) (lwbrx 7 5 8)
         (lis 9 #xFFFF) (ori 9 9 #x0240)
         (cmpw 7 9) (bne fail)               ; dom_lr == FFFF0240h
         (li 8 #x10) (lwbrx 7 5 8)
         (lis 9 #xD0AA) (ori 9 9 #x0228)
         (cmpw 7 9) (bne fail)               ; dom_val == D0AA0228h
         ;; Verify User-Mode RO Page Permission Fault & Recovery
         (li 8 #x14) (lwbrx 7 5 8)
         (lis 9 #x524F) (ori 9 9 #x0228)
         (cmpw 7 9) (bne fail)               ; perm_ro_val == 524F0228h
         (li 8 #x18) (lwbrx 7 5 8)
         (cmpwi 7 #x0F) (bne fail)           ; perm_dfsr == 0Fh
         (li 8 #x1C) (lwbrx 7 5 8)
         (lis 9 #x2300)
         (cmpw 7 9) (bne fail)               ; perm_far == 23000000h
         (li 8 #x20) (lwbrx 7 5 8)
         (cmpwi 7 #xD0) (bne fail)           ; perm_spsr == D0h
         (li 8 #x24) (lwbrx 7 5 8)
         (lis 9 #xFFFF) (ori 9 9 #x025C)
         (cmpw 7 9) (bne fail)               ; perm_lr == FFFF025Ch
         ;; Verify ARMv5TEJ DSP/Saturating results
         (li 8 #x28) (lwbrx 7 5 8)
         (lis 9 #x7FFF) (ori 9 9 #xFFFF)
         (cmpw 7 9) (bne fail)               ; qadd_res == 7FFFFFFFh
         (li 8 #x2C) (lwbrx 7 5 8)
         (lis 9 #x8000)
         (cmpw 7 9) (bne fail)               ; qsub_res == 80000000h
         (li 8 #x30) (lwbrx 7 5 8)
         (lis 9 #xFFFF) (ori 9 9 #xFFDD)
         (cmpw 7 9) (bne fail)               ; smulbb_res == FFFFFFDDh
         (li 8 #x34) (lwbrx 7 5 8)
         (cmpwi 7 #x41) (bne fail)           ; smlabb_res == 41h
         (li 8 #x38) (lwbrx 7 5 8)
         (cmpwi 7 #x0B) (bne fail)           ; clz_res == 0Bh
         (li 8 #x3C) (lwbrx 7 5 8)
         (lis 9 #x0800)
         (cmpw 7 9) (bne fail)               ; dsp_q_flag == 08000000h
         ;; Verify IPC ack
         (li 8 #x4C) (lwbrx 7 5 8)
         (lis 9 #xA5A5) (ori 9 9 #x0228)
         (cmpw 7 9) (bne fail)               ; status_irq == A5A50228h
         (lis 9 #x600D) (ori 9 9 #x0228)
         (stw 9 #x50 5)
         (b spin)
         fail
         (lis 9 #xDEAD) (ori 9 9 #x0228)
         (stw 9 #x50 5)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway PC at 80010000h (held in reset until Starlet releases it).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 2048 4)

(let ((sctlr (mem2-read32-le #x10004040)))
  (format t "dom: dfsr ~8,'0X far ~8,'0X spsr ~8,'0X lr ~8,'0X val ~8,'0X~%"
          (mem2-read32-le #x10004000)
          (mem2-read32-le #x10004004)
          (mem2-read32-le #x10004008)
          (mem2-read32-le #x1000400C)
          (mem2-read32-le #x10004010))
  (format t "perm: ro ~8,'0X dfsr ~8,'0X far ~8,'0X spsr ~8,'0X lr ~8,'0X pa ~8,'0X mmu-faults ~D~%"
          (mem2-read32-le #x10004014)
          (mem2-read32-le #x10004018)
          (mem2-read32-le #x1000401C)
          (mem2-read32-le #x10004020)
          (mem2-read32-le #x10004024)
          (mem2-read32-le #x10008000)
          *starlet-mmu-faults*)
  (format t "dsp: qadd ~8,'0X qsub ~8,'0X smulbb ~8,'0X smlabb ~8,'0X clz ~8,'0X q ~8,'0X~%"
          (mem2-read32-le #x10004028)
          (mem2-read32-le #x1000402C)
          (mem2-read32-le #x10004030)
          (mem2-read32-le #x10004034)
          (mem2-read32-le #x10004038)
          (mem2-read32-le #x1000403C))
  (format t "ipc: ack ~8,'0X irq ~8,'0X done ~D verify ~8,'0X~%"
          (mem2-read32-le #x10004044)
          (mem2-read32-le #x1000404C)
          (mem2-read32-le #x10004048)
          (sys.gc::gc-read32 #x10004050))
  (format t "mmu-irqs: sctlr ~8,'0X sctlr-m ~D sctlr-v ~D armirq ~8,'0X ppcirq ~8,'0X~%"
          sctlr
          (logand sctlr 1)
          (logand (ash sctlr -13) 1)
          (sys.gc::hw-read32 #x038)
          (sys.gc::hw-read32 #x030))
  (format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*))
