;;;; wii_lle_live_starlet_l2page_und_pabt_fiq_batch227.lisp - Wii LLE Batch 227:
;;;; Live Starlet ARM926EJ-S CP15 L2 Coarse Page Table (4 KiB Small Pages + TLBIALL Remap),
;;;; Undefined Instruction (#xFFFF0004), Prefetch Abort (#xFFFF000C), and Hollywood FIQ
;;;; (HW_ARMFIQMASK #x0D800040, #xFFFF001C) + Broadway IPC Handshake.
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
;;;   +00h: l2_old_val      (11112227h)
;;;   +04h: l2_wr_echo      (55552227h)
;;;   +08h: l2_remap_val    (66662227h)
;;;   +0Ch: und_spsr        (000000D3h)
;;;   +10h: und_lr          (FFFF0270h)
;;;   +14h: und_recovered   (00000001h)
;;;   +18h: pabt_ifsr       (00000005h)
;;;   +1Ch: pabt_far        (31000000h)
;;;   +20h: pabt_spsr       (000000D3h)
;;;   +24h: pabt_lr         (31000004h)
;;;   +28h: pabt_recovered  (00000001h)
;;;   +2Ch: fiq_spsr        (00000013h)
;;;   +30h: fiq_lr          (FFFF02B8h)
;;;   +34h: sctlr_saved     (00002079h: M=1, V=1)
;;;   +38h: ack_status      (A5A50227h)
;;;   +3Ch: done            (00000001h)
;;;   +40h: status_irq      (A5A50227h)
;;;   +44h: verify_ok (BE)  (600D0227h)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear shared mailbox words.
(dotimes (i 24)
  (sys.gc::gc-write32 (+ #x10004000 (* i 4)) 0))

;; Seed two 4 KiB physical pages in MEM2 for L2 coarse page table + TLBIALL remap test.
(mem-write 32 #x10005000 #x11112227 :le)
(mem-write 32 #x10006000 #x66662227 :le)

;; Build ARMv5TEJ L1 table at PA 00004000h and L2 coarse page table at PA 00008000h (little-endian).
;; Away from Broadway code at PA 00010000h (EA 80010000h).
(mem-write 32 #x00004000 #x00000C02 :le) ; L1[0x000]: VA 00000000h -> PA 00000000h (MEM1 / L2 table access)
(mem-write 32 #x00004350 #x0D400C02 :le) ; L1[0x0D4]: VA 0D400000h -> PA 0D400000h (low SRAM)
(mem-write 32 #x00004360 #x0D800C02 :le) ; L1[0x0D8]: VA 0D800000h -> PA 0D800000h (Hollywood MMIO)
(mem-write 32 #x00004800 #x10000C02 :le) ; L1[0x200]: VA 20000000h -> PA 10000000h (MEM2 alias)
(mem-write 32 #x00004840 #x00008001 :le) ; L1[0x210]: VA 21000000h -> Coarse L2 table at PA 00008000h (dom 0, type 01)
(mem-write 32 #x00004C40 #x00000000 :le) ; L1[0x310]: VA 31000000h -> UNMAPPED (PABT test)
(mem-write 32 #x00007FFC #xFFF00C02 :le) ; L1[0xFFF]: VA FFF00000h -> PA FFF00000h (high SRAM vectors)

;; Coarse L2[0x00] at PA 00008000h: 4 KiB Small page (type 10), uniform AP=3 (FFh), initially PA 10005000h.
(mem-write 32 #x00008000 #x10005FF2 :le)

;; Clear pending Starlet/PI IRQs and hold Broadway in reset until Starlet tests finish.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)

;; 1. Starlet SRAM vectors (000h..01Ch), UND (080h), PABT (0C0h), FIQ (120h), and main entry (200h).
;; Vectors (000h..01Ch)
(starlet-sram-write32 #x000 #xEA00007E) ; 000: Reset -> main (200h)
(starlet-sram-write32 #x004 #xEA00001D) ; 004: UND -> und (080h)
(starlet-sram-write32 #x008 #xEAFFFFFE) ; 008: SVC -> B .
(starlet-sram-write32 #x00C #xEA00002B) ; 00C: PABT -> pabt (0C0h)
(starlet-sram-write32 #x010 #xEAFFFFFE) ; 010: DABT -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; 014: rsvd -> B .
(starlet-sram-write32 #x018 #xEAFFFFFE) ; 018: IRQ -> B .
(starlet-sram-write32 #x01C #xEA00003F) ; 01C: FIQ -> fiq (120h)

;; UND handler (080h)
(starlet-sram-write32 #x080 #xE14F2000) ; 080: MRS R2, SPSR
(starlet-sram-write32 #x084 #xE589200C) ; 084: STR R2, [R9, #0x0C] ; und_spsr
(starlet-sram-write32 #x088 #xE589E010) ; 088: STR LR, [R9, #0x10] ; und_lr
(starlet-sram-write32 #x08C #xE3A02001) ; 08C: MOV R2, #1
(starlet-sram-write32 #x090 #xE5892014) ; 090: STR R2, [R9, #0x14] ; und_recovered
(starlet-sram-write32 #x094 #xE1B0F00E) ; 094: MOVS PC, LR (return after UND)

;; PABT handler (0C0h)
(starlet-sram-write32 #x0C0 #xEE152F30) ; 0C0: MRC p15, 0, R2, c5, c0, 1 ; IFSR
(starlet-sram-write32 #x0C4 #xE5892018) ; 0C4: STR R2, [R9, #0x18] ; pabt_ifsr
(starlet-sram-write32 #x0C8 #xEE162F10) ; 0C8: MRC p15, 0, R2, c6, c0, 0 ; FAR
(starlet-sram-write32 #x0CC #xE589201C) ; 0CC: STR R2, [R9, #0x1C] ; pabt_far
(starlet-sram-write32 #x0D0 #xE14F2000) ; 0D0: MRS R2, SPSR
(starlet-sram-write32 #x0D4 #xE5892020) ; 0D4: STR R2, [R9, #0x20] ; pabt_spsr
(starlet-sram-write32 #x0D8 #xE589E024) ; 0D8: STR LR, [R9, #0x24] ; pabt_lr
(starlet-sram-write32 #x0DC #xE1B0F007) ; 0DC: MOVS PC, R7 (redirect to recover)

;; FIQ handler (120h, straight-line, uses banked R10/R14 + unbanked R1..R4; NEVER reads R9 or clobbers LR_fiq)
(starlet-sram-write32 #x120 #xE59FA030) ; 120: LDR R10, =0D800000h (158h)
(starlet-sram-write32 #x124 #xE59F1030) ; 124: LDR R1,  =20004000h (15Ch)
(starlet-sram-write32 #x128 #xE14F2000) ; 128: MRS R2, SPSR
(starlet-sram-write32 #x12C #xE581202C) ; 12C: STR R2, [R1, #0x2C] ; fiq_spsr
(starlet-sram-write32 #x130 #xE581E030) ; 130: STR LR, [R1, #0x30] ; fiq_lr
(starlet-sram-write32 #x134 #xE59A3000) ; 134: LDR R3, [R10, #0x00] ; HW_IPC_PPCMSG
(starlet-sram-write32 #x138 #xE59F2020) ; 138: LDR R2, =A5A50227h (160h)
(starlet-sram-write32 #x13C #xE5812038) ; 13C: STR R2, [R1, #0x38] ; ack_status
(starlet-sram-write32 #x140 #xE58A3008) ; 140: STR R3, [R10, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x144 #xE3A04015) ; 144: MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x148 #xE58A400C) ; 148: STR R4, [R10, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x14C #xE3A04101) ; 14C: MOV R4, #0x40000000 (+hw-irq-ipc+)
(starlet-sram-write32 #x150 #xE58A4038) ; 150: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x154 #xE25EF004) ; 154: SUBS PC, LR, #4
(starlet-sram-write32 #x158 #x0D800000) ; 158: LIT hw_base
(starlet-sram-write32 #x15C #x20004000) ; 15C: LIT mb_va
(starlet-sram-write32 #x160 #xA5A50227) ; 160: LIT ack_status

;; Main entry (200h)
(starlet-sram-write32 #x200 #xE59F00B8) ; 200: LDR R0, =0D800000h (2C0h)
(starlet-sram-write32 #x204 #xE3A02A01) ; 204: MOV R2, #0x1000
(starlet-sram-write32 #x208 #xE580218C) ; 208: STR R2, [R0, #0x18C] ; HW_BOOT0
(starlet-sram-write32 #x20C #xE59F20B0) ; 20C: LDR R2, =00004000h (2C4h) ; l1_pa
(starlet-sram-write32 #x210 #xEE022F10) ; 210: MCR p15, 0, R2, c2, c0, 0 ; TTBR0
(starlet-sram-write32 #x214 #xE3A02001) ; 214: MOV R2, #1 ; domain 0 client
(starlet-sram-write32 #x218 #xEE032F10) ; 218: MCR p15, 0, R2, c3, c0, 0 ; DACR
(starlet-sram-write32 #x21C #xEE112F10) ; 21C: MRC p15, 0, R2, c1, c0, 0 ; SCTLR
(starlet-sram-write32 #x220 #xE3822001) ; 220: ORR R2, R2, #1 ; SCTLR.M = 1
(starlet-sram-write32 #x224 #xEE012F10) ; 224: MCR p15, 0, R2, c1, c0, 0 ; MMU ON
(starlet-sram-write32 #x228 #xE59F9098) ; 228: LDR R9, =20004000h (2C8h) ; mb_va
(starlet-sram-write32 #x22C #xEE116F10) ; 22C: MRC p15, 0, R6, c1, c0, 0 ; SCTLR
(starlet-sram-write32 #x230 #xE5896034) ; 230: STR R6, [R9, #0x34] ; sctlr_saved
;; L2 coarse 4 KiB page read, write, remap + TLBIALL
(starlet-sram-write32 #x234 #xE59F4090) ; 234: LDR R4, =21000000h (2CCh) ; l2_page_va
(starlet-sram-write32 #x238 #xE5945000) ; 238: LDR R5, [R4] ; read initial PA 10005000h
(starlet-sram-write32 #x23C #xE5895000) ; 23C: STR R5, [R9, #0x00] ; l2_old_val
(starlet-sram-write32 #x240 #xE59F5088) ; 240: LDR R5, =55552227h (2D0h)
(starlet-sram-write32 #x244 #xE5845000) ; 244: STR R5, [R4] ; write PA 10005000h
(starlet-sram-write32 #x248 #xE5946000) ; 248: LDR R6, [R4] ; read back PA 10005000h
(starlet-sram-write32 #x24C #xE5896004) ; 24C: STR R6, [R9, #0x04] ; l2_wr_echo
(starlet-sram-write32 #x250 #xE59F507C) ; 250: LDR R5, =00008000h (2D4h) ; l2_tbl_va
(starlet-sram-write32 #x254 #xE59F607C) ; 254: LDR R6, =10006FF2h (2D8h) ; PA 10006000h AP=3 4K
(starlet-sram-write32 #x258 #xE5856000) ; 258: STR R6, [R5] ; remap L2[0] -> PA 10006000h
(starlet-sram-write32 #x25C #xE3A00000) ; 25C: MOV R0, #0
(starlet-sram-write32 #x260 #xEE080F17) ; 260: MCR p15, 0, R0, c8, c7, 0 ; TLBIALL
(starlet-sram-write32 #x264 #xE5946000) ; 264: LDR R6, [R4] ; read remapped PA 10006000h
(starlet-sram-write32 #x268 #xE5896008) ; 268: STR R6, [R9, #0x08] ; l2_remap_val
;; Undefined Instruction (#xFFFF0004)
(starlet-sram-write32 #x26C #xE7F000F0) ; 26C: UND #0 (LR_und = FFFF0270h)
;; Prefetch Abort (#xFFFF000C)
(starlet-sram-write32 #x270 #xE59F5064) ; 270: LDR R5, =31000000h (2DCh) ; unmapped
(starlet-sram-write32 #x274 #xE59F7064) ; 274: LDR R7, =FFFF027Ch (2E0h) ; recover_va
(starlet-sram-write32 #x278 #xE12FFF15) ; 278: BX R5 -> PABT (FAR=31000000h, LR_abt=31000004h)
(starlet-sram-write32 #x27C #xE3A02001) ; 27C: MOV R2, #1 (recover_va)
(starlet-sram-write32 #x280 #xE5892028) ; 280: STR R2, [R9, #0x28] ; pabt_recovered
;; Arm Hollywood FIQ for IPC & release Broadway
(starlet-sram-write32 #x284 #xE59F0034) ; 284: LDR R0, =0D800000h (2C0h)
(starlet-sram-write32 #x288 #xE3A02010) ; 288: MOV R2, #0x10 ; IY1
(starlet-sram-write32 #x28C #xE580200C) ; 28C: STR R2, [R0, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x290 #xE3A02000) ; 290: MOV R2, #0
(starlet-sram-write32 #x294 #xE580203C) ; 294: STR R2, [R0, #0x3C] ; HW_ARMIRQMASK = 0
(starlet-sram-write32 #x298 #xE3A02101) ; 298: MOV R2, #0x40000000 (+hw-irq-ipc+)
(starlet-sram-write32 #x29C #xE5802040) ; 29C: STR R2, [R0, #0x40] ; HW_ARMFIQMASK = IPC
(starlet-sram-write32 #x2A0 #xE3E02000) ; 2A0: MVN R2, #0 (FFFFFFFFh)
(starlet-sram-write32 #x2A4 #xE5802194) ; 2A4: STR R2, [R0, #0x194] ; HW_RESETS (release Broadway)
(starlet-sram-write32 #x2A8 #xE321F013) ; 2A8: MSR CPSR_c, #0x13 (SVC, I=0, F=0)
(starlet-sram-write32 #x2AC #xE3A02000) ; 2AC: MOV R2, #0
(starlet-sram-write32 #x2B0 #xEE070F90) ; 2B0: MCR p15, 0, R0, c7, c0, 4 ; WFI
(starlet-sram-write32 #x2B4 #xEAFFFFFD) ; 2B4: B wfi_loop (2B0h)
;; Literal pool (2C0h)
(starlet-sram-write32 #x2C0 #x0D800000) ; 2C0: LIT hw_base
(starlet-sram-write32 #x2C4 #x00004000) ; 2C4: LIT l1_pa
(starlet-sram-write32 #x2C8 #x20004000) ; 2C8: LIT mb_va
(starlet-sram-write32 #x2CC #x21000000) ; 2CC: LIT l2_page_va
(starlet-sram-write32 #x2D0 #x55552227) ; 2D0: LIT l2_wr_val
(starlet-sram-write32 #x2D4 #x00008000) ; 2D4: LIT l2_tbl_va
(starlet-sram-write32 #x2D8 #x10006FF2) ; 2D8: LIT l2_new_ent
(starlet-sram-write32 #x2DC #x31000000) ; 2DC: LIT pabt_va
(starlet-sram-write32 #x2E0 #xFFFF027C) ; 2E0: LIT recover_va

;; 2. Broadway external interrupt handler at physical 00000500h (real mode, MSR[DR]=0):
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (10004000h)
    (li 8 #x38)
    (lwbrx 12 11 8)                      ; ack_status (LE->BE) = A5A50227h
    (li 8 #x40) (stwbrx 12 11 8)         ; status_irq = A5A50227h
    (li 9 1)
    (li 8 #x3C) (stwbrx 9 11 8)          ; done = 1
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
         ;; Send IPC ping to Starlet SRAM FIQ handler (FFFF001Ch)
         (lis 6 #x1000) (ori 6 6 #x4000)
         (stw 6 0 3)                         ; HW_IPC_PPCMSG = 10004000h
         (li 6 #x11) (stw 6 4 3)             ; HW_IPC_PPCCTRL = IY1|X1
         wait_ack
         (li 8 #x3C) (lwbrx 7 5 8)
         (cmpwi 7 0)
         (beq wait_ack)
         ;; Verify all Starlet ARM926EJ-S L2/UND/PABT/FIQ results
         (li 8 #x00) (lwbrx 7 5 8)
         (lis 9 #x1111) (ori 9 9 #x2227)
         (cmpw 7 9) (bne fail)               ; l2_old_val == 11112227h
         (li 8 #x04) (lwbrx 7 5 8)
         (lis 9 #x5555) (ori 9 9 #x2227)
         (cmpw 7 9) (bne fail)               ; l2_wr_echo == 55552227h
         (li 8 #x08) (lwbrx 7 5 8)
         (lis 9 #x6666) (ori 9 9 #x2227)
         (cmpw 7 9) (bne fail)               ; l2_remap_val == 66662227h
         (li 8 #x0C) (lwbrx 7 5 8)
         (cmpwi 7 #xD3) (bne fail)           ; und_spsr == D3h
         (li 8 #x10) (lwbrx 7 5 8)
         (lis 9 #xFFFF) (ori 9 9 #x0270)
         (cmpw 7 9) (bne fail)               ; und_lr == FFFF0270h
         (li 8 #x14) (lwbrx 7 5 8)
         (cmpwi 7 1) (bne fail)              ; und_recovered == 1
         (li 8 #x18) (lwbrx 7 5 8)
         (cmpwi 7 #x05) (bne fail)           ; pabt_ifsr == 05h
         (li 8 #x1C) (lwbrx 7 5 8)
         (lis 9 #x3100) (ori 9 9 #x0000)
         (cmpw 7 9) (bne fail)               ; pabt_far == 31000000h
         (li 8 #x20) (lwbrx 7 5 8)
         (cmpwi 7 #xD3) (bne fail)           ; pabt_spsr == D3h
         (li 8 #x24) (lwbrx 7 5 8)
         (lis 9 #x3100) (ori 9 9 #x0004)
         (cmpw 7 9) (bne fail)               ; pabt_lr == 31000004h
         (li 8 #x28) (lwbrx 7 5 8)
         (cmpwi 7 1) (bne fail)              ; pabt_recovered == 1
         (li 8 #x2C) (lwbrx 7 5 8)
         (cmpwi 7 #x13) (bne fail)           ; fiq_spsr == 13h
         (li 8 #x30) (lwbrx 7 5 8)
         (lis 9 #xFFFF) (ori 9 9 #x02B8)
         (cmpw 7 9) (bne fail)               ; fiq_lr == FFFF02B8h
         (li 8 #x40) (lwbrx 7 5 8)
         (lis 9 #xA5A5) (ori 9 9 #x0227)
         (cmpw 7 9) (bne fail)               ; status_irq == A5A50227h
         (lis 9 #x600D) (ori 9 9 #x0227)
         (stw 9 #x44 5)
         (b spin)
         fail
         (lis 9 #xDEAD) (ori 9 9 #x0227)
         (stw 9 #x44 5)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway PC at 80010000h (held in reset until Starlet releases it).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 2048 4)

(let ((sctlr (mem2-read32-le #x10004034)))
  (format t "l2: old ~8,'0X wr ~8,'0X remap ~8,'0X~%"
          (mem2-read32-le #x10004000)
          (mem2-read32-le #x10004004)
          (mem2-read32-le #x10004008))
  (format t "und: spsr ~8,'0X lr ~8,'0X recovered ~D~%"
          (mem2-read32-le #x1000400C)
          (mem2-read32-le #x10004010)
          (mem2-read32-le #x10004014))
  (format t "pabt: ifsr ~8,'0X far ~8,'0X spsr ~8,'0X lr ~8,'0X recovered ~D mmu-faults ~D~%"
          (mem2-read32-le #x10004018)
          (mem2-read32-le #x1000401C)
          (mem2-read32-le #x10004020)
          (mem2-read32-le #x10004024)
          (mem2-read32-le #x10004028)
          *starlet-mmu-faults*)
  (format t "fiq: spsr ~8,'0X lr ~8,'0X fiqmask ~8,'0X~%"
          (mem2-read32-le #x1000402C)
          (mem2-read32-le #x10004030)
          (sys.gc::hw-read32 #x040))
  (format t "ipc: ack ~8,'0X irq ~8,'0X done ~D verify ~8,'0X~%"
          (mem2-read32-le #x10004038)
          (mem2-read32-le #x10004040)
          (mem2-read32-le #x1000403C)
          (sys.gc::gc-read32 #x10004044))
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
