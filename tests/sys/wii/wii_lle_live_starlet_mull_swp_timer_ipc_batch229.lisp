;;;; wii_lle_live_starlet_mull_swp_timer_ipc_batch229.lisp - Wii LLE Batch 229:
;;;; Live Starlet ARM926EJ-S 64-bit Multiply-Long (UMULL/UMLAL/SMULL/SMLAL),
;;;; Atomic Swap (SWP/SWPB), Stack Block Transfer (STMDB/LDMIA), Barrel Shifter
;;;; (ROR/RRX), Hollywood HW_TIMER/HW_ALARM Multi-Tick Periodic IRQ, and
;;;; Broadway PPC32 Release + IPC Round-Trip Verification.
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

;;; Shared MEM1 mailbox layout (PA 00004000h, Starlet 00004000h, Broadway EA 80004000h):
;;;   +00h: umull_lo    (8000000Fh: 80000003h * 5 low)
;;;   +04h: umull_hi    (00000002h: 80000003h * 5 high)
;;;   +08h: umlal_lo    (A000000Fh: + 10000000h * 12h low)
;;;   +0Ch: umlal_hi    (00000003h: + 10000000h * 12h high)
;;;   +10h: smull_lo    (5203D300h: -123456 * 789012 low)
;;;   +14h: smull_hi    (FFFFFFE9h: -123456 * 789012 high)
;;;   +18h: smlal_lo    (51B787C0h: + (-1000 * 5000) low)
;;;   +1Ch: smlal_hi    (FFFFFFE9h: + (-1000 * 5000) high)
;;;   +20h: swp_old     (11223344h)
;;;   +24h: swp_new     (AABBCCDDh)
;;;   +28h: swpb_old    (00000055h)
;;;   +2Ch: swpb_new    (000000EEh)
;;;   +30h: stack_sum   (AAAAAAAAh: STMDB/LDMIA R4-R7 round-trip sum)
;;;   +34h: ror_res     (67812345h: 12345678h ROR 12)
;;;   +38h: rrx_res     (80000001h: 00000003h RRX with C=1)
;;;   +3Ch: rrx_c       (20000000h: CPSR.C sticky from MOVS RRX)
;;;   +40h: timer_cnt   (00000002h: two periodic HW_ALARM ticks handled)
;;;   +44h: alarm1      (00000102h: first armed HW_ALARM)
;;;   +48h: alarm2      (00000104h: second re-armed HW_ALARM)
;;;   +4Ch: ack_status  (A5A50229h)
;;;   +50h: ipc_done    (00000001h)
;;;   +54h: status_irq  (A5A50229h)
;;;   +58h: verify (BE) (600D0229h)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear shared MEM1 mailbox words.
(dotimes (i 24)
  (sys.gc::gc-write32 (+ #x00004000 (* i 4)) 0))

;; Seed SWP / SWPB target words in MEM1 (little-endian).
(mem-write 32 #x00005000 #x11223344 :le)
(mem-write 32 #x00005004 #x00000055 :le)

;; Clear pending Starlet/PI IRQs and hold Broadway in reset until Starlet tests finish.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)

;; 1. Starlet SRAM vectors (000h..01Ch), IRQ handler (080h..0F4h), and main (200h..37Ch).
(starlet-sram-write32 #x000 #xEA00007E) ; 000: Reset -> main (200h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; 004: UND -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; 008: SVC -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; 00C: PABT -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; 010: DABT -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; 014: rsvd -> B .
(starlet-sram-write32 #x018 #xEA000018) ; 018: IRQ -> irq (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; 01C: FIQ -> B .

;; IRQ handler (080h): straight-line, NO BL so LR_irq is never clobbered; preserves R0 and R9.
(starlet-sram-write32 #x080 #xE59FA068) ; 080: LDR R10, =0D800000h (0F0h)
(starlet-sram-write32 #x084 #xE59A4038) ; 084: LDR R4, [R10, #0x38] ; HW_ARMIRQFLAG
(starlet-sram-write32 #x088 #xE3140001) ; 088: TST R4, #1 ; +hw-irq-timer+?
(starlet-sram-write32 #x08C #x1A000009) ; 08C: BNE timer_irq (0B8h)
;; IPC IRQ (090h..0B0h)
(starlet-sram-write32 #x090 #xE59A8000) ; 090: LDR R8, [R10, #0x00] ; HW_IPC_PPCMSG
(starlet-sram-write32 #x094 #xE59F2058) ; 094: LDR R2, =A5A50229h (0F4h)
(starlet-sram-write32 #x098 #xE589204C) ; 098: STR R2, [R9, #0x4C] ; ack_status
(starlet-sram-write32 #x09C #xE58A8008) ; 09C: STR R8, [R10, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x0A0 #xE3A04015) ; 0A0: MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x0A4 #xE58A400C) ; 0A4: STR R4, [R10, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x0A8 #xE3A04101) ; 0A8: MOV R4, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x0AC #xE58A4038) ; 0AC: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x0B0 #xE25EF004) ; 0B0: SUBS PC, LR, #4
(starlet-sram-write32 #x0B4 #xE1A00000) ; 0B4: NOP
;; timer_irq (0B8h..0ECh)
(starlet-sram-write32 #x0B8 #xE5992040) ; 0B8: LDR R2, [R9, #0x40] ; timer_cnt
(starlet-sram-write32 #x0BC #xE2822001) ; 0BC: ADD R2, R2, #1 ; timer_cnt++
(starlet-sram-write32 #x0C0 #xE5892040) ; 0C0: STR R2, [R9, #0x40] ; save timer_cnt
(starlet-sram-write32 #x0C4 #xE3A04001) ; 0C4: MOV R4, #1 ; +hw-irq-timer+
(starlet-sram-write32 #x0C8 #xE58A4038) ; 0C8: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.TIMER
(starlet-sram-write32 #x0CC #xE3520002) ; 0CC: CMP R2, #2 ; 2 ticks reached?
(starlet-sram-write32 #x0D0 #xAA000003) ; 0D0: BGE timer_done (0E4h)
(starlet-sram-write32 #x0D4 #xE59A4010) ; 0D4: LDR R4, [R10, #0x10] ; HW_TIMER
(starlet-sram-write32 #x0D8 #xE2844002) ; 0D8: ADD R4, R4, #2 ; alarm2 = HW_TIMER + 2
(starlet-sram-write32 #x0DC #xE5894048) ; 0DC: STR R4, [R9, #0x48] ; save alarm2
(starlet-sram-write32 #x0E0 #xEA000000) ; 0E0: B timer_set_alarm (0E8h)
(starlet-sram-write32 #x0E4 #xE3A04000) ; 0E4: MOV R4, #0 ; disarm HW_ALARM
(starlet-sram-write32 #x0E8 #xE58A4014) ; 0E8: STR R4, [R10, #0x14] ; HW_ALARM
(starlet-sram-write32 #x0EC #xE25EF004) ; 0EC: SUBS PC, LR, #4
;; IRQ literal pool (0F0h..0F4h)
(starlet-sram-write32 #x0F0 #x0D800000) ; 0F0: LIT hw_base
(starlet-sram-write32 #x0F4 #xA5A50229) ; 0F4: LIT ack_status

;; Main entry (200h..334h)
(starlet-sram-write32 #x200 #xE59F0138) ; 200: LDR R0, =0D800000h
(starlet-sram-write32 #x204 #xE3A02A01) ; 204: MOV R2, #0x1000
(starlet-sram-write32 #x208 #xE580218C) ; 208: STR R2, [R0, #0x18C] ; HW_BOOT0
(starlet-sram-write32 #x20C #xE59F9130) ; 20C: LDR R9, =00004000h ; MEM1 mailbox
(starlet-sram-write32 #x210 #xE59FD130) ; 210: LDR SP, =FFFF0E00h ; SRAM stack
;; 64-bit Multiply-Long Suite: UMULL, UMLAL, SMULL, SMLAL
(starlet-sram-write32 #x214 #xE59F1130) ; 214: LDR R1, =80000003h
(starlet-sram-write32 #x218 #xE3A02005) ; 218: MOV R2, #5
(starlet-sram-write32 #x21C #xE0854291) ; 21C: UMULL R4, R5, R1, R2
(starlet-sram-write32 #x220 #xE5894000) ; 220: STR R4, [R9, #0x00] ; umull_lo
(starlet-sram-write32 #x224 #xE5895004) ; 224: STR R5, [R9, #0x04] ; umull_hi
(starlet-sram-write32 #x228 #xE59F1120) ; 228: LDR R1, =10000000h
(starlet-sram-write32 #x22C #xE3A02012) ; 22C: MOV R2, #0x12
(starlet-sram-write32 #x230 #xE0A54291) ; 230: UMLAL R4, R5, R1, R2
(starlet-sram-write32 #x234 #xE5894008) ; 234: STR R4, [R9, #0x08] ; umlal_lo
(starlet-sram-write32 #x238 #xE589500C) ; 238: STR R5, [R9, #0x0C] ; umlal_hi
(starlet-sram-write32 #x23C #xE59F1110) ; 23C: LDR R1, =-123456
(starlet-sram-write32 #x240 #xE59F2110) ; 240: LDR R2, =789012
(starlet-sram-write32 #x244 #xE0C54291) ; 244: SMULL R4, R5, R1, R2
(starlet-sram-write32 #x248 #xE5894010) ; 248: STR R4, [R9, #0x10] ; smull_lo
(starlet-sram-write32 #x24C #xE5895014) ; 24C: STR R5, [R9, #0x14] ; smull_hi
(starlet-sram-write32 #x250 #xE59F1104) ; 250: LDR R1, =-1000
(starlet-sram-write32 #x254 #xE59F2104) ; 254: LDR R2, =5000
(starlet-sram-write32 #x258 #xE0E54291) ; 258: SMLAL R4, R5, R1, R2
(starlet-sram-write32 #x25C #xE5894018) ; 25C: STR R4, [R9, #0x18] ; smlal_lo
(starlet-sram-write32 #x260 #xE589501C) ; 260: STR R5, [R9, #0x1C] ; smlal_hi
;; Atomic Swap Suite: SWP and SWPB in MEM1
(starlet-sram-write32 #x264 #xE59F40F8) ; 264: LDR R4, =00005000h
(starlet-sram-write32 #x268 #xE59F60F8) ; 268: LDR R6, =AABBCCDDh
(starlet-sram-write32 #x26C #xE1045096) ; 26C: SWP R5, R6, [R4]
(starlet-sram-write32 #x270 #xE5895020) ; 270: STR R5, [R9, #0x20] ; swp_old
(starlet-sram-write32 #x274 #xE5947000) ; 274: LDR R7, [R4, #0]
(starlet-sram-write32 #x278 #xE5897024) ; 278: STR R7, [R9, #0x24] ; swp_new
(starlet-sram-write32 #x27C #xE2844004) ; 27C: ADD R4, R4, #4 ; 00005004h
(starlet-sram-write32 #x280 #xE3A060EE) ; 280: MOV R6, #0xEE
(starlet-sram-write32 #x284 #xE1445096) ; 284: SWPB R5, R6, [R4]
(starlet-sram-write32 #x288 #xE5895028) ; 288: STR R5, [R9, #0x28] ; swpb_old
(starlet-sram-write32 #x28C #xE5947000) ; 28C: LDR R7, [R4, #0]
(starlet-sram-write32 #x290 #xE589702C) ; 290: STR R7, [R9, #0x2C] ; swpb_new
;; Block Transfer Stack Round-Trip: STMDB SP!, {R4-R7} / LDMIA SP!, {R4-R7}
(starlet-sram-write32 #x294 #xE59F40D0) ; 294: LDR R4, =11111111h
(starlet-sram-write32 #x298 #xE59F50D0) ; 298: LDR R5, =22222222h
(starlet-sram-write32 #x29C #xE59F60D0) ; 29C: LDR R6, =33333333h
(starlet-sram-write32 #x2A0 #xE59F70D0) ; 2A0: LDR R7, =44444444h
(starlet-sram-write32 #x2A4 #xE92D00F0) ; 2A4: STMDB SP!, {R4-R7}
(starlet-sram-write32 #x2A8 #xE3A04000) ; 2A8: MOV R4, #0
(starlet-sram-write32 #x2AC #xE3A05000) ; 2AC: MOV R5, #0
(starlet-sram-write32 #x2B0 #xE3A06000) ; 2B0: MOV R6, #0
(starlet-sram-write32 #x2B4 #xE3A07000) ; 2B4: MOV R7, #0
(starlet-sram-write32 #x2B8 #xE8BD00F0) ; 2B8: LDMIA SP!, {R4-R7}
(starlet-sram-write32 #x2BC #xE0844005) ; 2BC: ADD R4, R4, R5
(starlet-sram-write32 #x2C0 #xE0844006) ; 2C0: ADD R4, R4, R6
(starlet-sram-write32 #x2C4 #xE0844007) ; 2C4: ADD R4, R4, R7
(starlet-sram-write32 #x2C8 #xE5894030) ; 2C8: STR R4, [R9, #0x30] ; stack_sum
;; Barrel Shifter: ROR and RRX (with carry-in & carry-out)
(starlet-sram-write32 #x2CC #xE59F10A8) ; 2CC: LDR R1, =12345678h
(starlet-sram-write32 #x2D0 #xE1A02661) ; 2D0: MOV R2, R1, ROR #12
(starlet-sram-write32 #x2D4 #xE5892034) ; 2D4: STR R2, [R9, #0x34] ; ror_res
(starlet-sram-write32 #x2D8 #xE328F202) ; 2D8: MSR CPSR_f, #0x20000000 (C=1)
(starlet-sram-write32 #x2DC #xE3A01003) ; 2DC: MOV R1, #3
(starlet-sram-write32 #x2E0 #xE1B02061) ; 2E0: MOVS R2, R1, RRX
(starlet-sram-write32 #x2E4 #xE5892038) ; 2E4: STR R2, [R9, #0x38] ; rrx_res
(starlet-sram-write32 #x2E8 #xE10F3000) ; 2E8: MRS R3, CPSR
(starlet-sram-write32 #x2EC #xE2033202) ; 2EC: AND R3, R3, #0x20000000 (C flag)
(starlet-sram-write32 #x2F0 #xE589303C) ; 2F0: STR R3, [R9, #0x3C] ; rrx_c
;; Seed HW_TIMER = 0x100, arm HW_ALARM = HW_TIMER + 2 (0x102)
(starlet-sram-write32 #x2F4 #xE3A02C01) ; 2F4: MOV R2, #0x100
(starlet-sram-write32 #x2F8 #xE5802010) ; 2F8: STR R2, [R0, #0x10] ; HW_TIMER = 0x100
(starlet-sram-write32 #x2FC #xE5902010) ; 2FC: LDR R2, [R0, #0x10] ; read HW_TIMER
(starlet-sram-write32 #x300 #xE2822002) ; 300: ADD R2, R2, #2 ; alarm1 = HW_TIMER + 2
(starlet-sram-write32 #x304 #xE5892044) ; 304: STR R2, [R9, #0x44] ; save alarm1
(starlet-sram-write32 #x308 #xE5802014) ; 308: STR R2, [R0, #0x14] ; HW_ALARM
;; Enable Hollywood IPC (bit 30) + Timer (bit 0) IRQs, release Broadway, enable Starlet IRQ
(starlet-sram-write32 #x30C #xE3A02010) ; 30C: MOV R2, #0x10 ; IY1
(starlet-sram-write32 #x310 #xE580200C) ; 310: STR R2, [R0, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x314 #xE3A02101) ; 314: MOV R2, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x318 #xE3822001) ; 318: ORR R2, R2, #1 ; | +hw-irq-timer+
(starlet-sram-write32 #x31C #xE580203C) ; 31C: STR R2, [R0, #0x3C] ; HW_ARMIRQMASK
(starlet-sram-write32 #x320 #xE3E02000) ; 320: MVN R2, #0 ; FFFFFFFFh
(starlet-sram-write32 #x324 #xE5802194) ; 324: STR R2, [R0, #0x194] ; HW_RESETS (release Broadway)
(starlet-sram-write32 #x328 #xE321F053) ; 328: MSR CPSR_c, #0x53 (SVC, I=0, F=1)
;; WFI loop (32Ch..334h)
(starlet-sram-write32 #x32C #xE3A02000) ; 32C: MOV R2, #0
(starlet-sram-write32 #x330 #xEE072F90) ; 330: MCR p15, 0, R2, c7, c0, 4 ; WFI
(starlet-sram-write32 #x334 #xEAFFFFFC) ; 334: B wfi_loop (32Ch)
;; Main literal pool (340h..37Ch)
(starlet-sram-write32 #x340 #x0D800000) ; 340: LIT hw_base
(starlet-sram-write32 #x344 #x00004000) ; 344: LIT mb_mem1
(starlet-sram-write32 #x348 #xFFFF0E00) ; 348: LIT sp_top
(starlet-sram-write32 #x34C #x80000003) ; 34C: LIT umull_a
(starlet-sram-write32 #x350 #x10000000) ; 350: LIT umlal_a
(starlet-sram-write32 #x354 #xFFFE1DC0) ; 354: LIT smull_a (-123456)
(starlet-sram-write32 #x358 #x000C0A14) ; 358: LIT smull_b (789012)
(starlet-sram-write32 #x35C #xFFFFFC18) ; 35C: LIT smlal_a (-1000)
(starlet-sram-write32 #x360 #x00001388) ; 360: LIT smlal_b (5000)
(starlet-sram-write32 #x364 #x00005000) ; 364: LIT swp_addr
(starlet-sram-write32 #x368 #xAABBCCDD) ; 368: LIT swp_new
(starlet-sram-write32 #x36C #x11111111) ; 36C: LIT r4_val
(starlet-sram-write32 #x370 #x22222222) ; 370: LIT r5_val
(starlet-sram-write32 #x374 #x33333333) ; 374: LIT r6_val
(starlet-sram-write32 #x378 #x44444444) ; 378: LIT r7_val
(starlet-sram-write32 #x37C #x12345678) ; 37C: LIT ror_src

;; 2. Broadway external interrupt handler at physical 00000500h (real mode, MSR[DR]=0):
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (00004000h)
    (li 8 #x4C)
    (lwbrx 12 11 8)                      ; ack_status (LE->BE) = A5A50229h
    (li 8 #x54) (stwbrx 12 11 8)         ; status_irq = A5A50229h
    (li 9 1)
    (li 8 #x50) (stwbrx 9 11 8)          ; ipc_done = 1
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
         (lis 5 #x8000) (ori 5 5 #x4000)     ; r5 = MB_EA (80004000h, MEM1)
         ;; Send IPC ping to Starlet SRAM IRQ handler (FFFF0018h)
         (lis 6 #x0000) (ori 6 6 #x4000)
         (stw 6 0 3)                         ; HW_IPC_PPCMSG = 00004000h
         (li 6 #x11) (stw 6 4 3)             ; HW_IPC_PPCCTRL = IY1|X1
         wait_ipc
         (li 8 #x50) (lwbrx 7 5 8)
         (cmpwi 7 0)
         (beq wait_ipc)
         wait_timer
         (li 8 #x40) (lwbrx 7 5 8)
         (cmpwi 7 2)
         (blt wait_timer)
         ;; Verify 64-bit Multiply-Long results
         (li 8 #x00) (lwbrx 7 5 8)
         (lis 9 #x8000) (ori 9 9 #x000F)
         (cmpw 7 9) (bne fail)               ; umull_lo == 8000000Fh
         (li 8 #x04) (lwbrx 7 5 8)
         (cmpwi 7 2) (bne fail)              ; umull_hi == 00000002h
         (li 8 #x08) (lwbrx 7 5 8)
         (lis 9 #xA000) (ori 9 9 #x000F)
         (cmpw 7 9) (bne fail)               ; umlal_lo == A000000Fh
         (li 8 #x0C) (lwbrx 7 5 8)
         (cmpwi 7 3) (bne fail)              ; umlal_hi == 00000003h
         (li 8 #x10) (lwbrx 7 5 8)
         (lis 9 #x5203) (ori 9 9 #xD300)
         (cmpw 7 9) (bne fail)               ; smull_lo == 5203D300h
         (li 8 #x14) (lwbrx 7 5 8)
         (lis 9 #xFFFF) (ori 9 9 #xFFE9)
         (cmpw 7 9) (bne fail)               ; smull_hi == FFFFFFE9h
         (li 8 #x18) (lwbrx 7 5 8)
         (lis 9 #x51B7) (ori 9 9 #x87C0)
         (cmpw 7 9) (bne fail)               ; smlal_lo == 51B787C0h
         (li 8 #x1C) (lwbrx 7 5 8)
         (lis 9 #xFFFF) (ori 9 9 #xFFE9)
         (cmpw 7 9) (bne fail)               ; smlal_hi == FFFFFFE9h
         ;; Verify SWP / SWPB
         (li 8 #x20) (lwbrx 7 5 8)
         (lis 9 #x1122) (ori 9 9 #x3344)
         (cmpw 7 9) (bne fail)               ; swp_old == 11223344h
         (li 8 #x24) (lwbrx 7 5 8)
         (lis 9 #xAABB) (ori 9 9 #xCCDD)
         (cmpw 7 9) (bne fail)               ; swp_new == AABBCCDDh
         (li 8 #x28) (lwbrx 7 5 8)
         (cmpwi 7 #x55) (bne fail)           ; swpb_old == 00000055h
         (li 8 #x2C) (lwbrx 7 5 8)
         (cmpwi 7 #xEE) (bne fail)           ; swpb_new == 000000EEh
         ;; Verify STMDB/LDMIA stack round-trip & ROR/RRX
         (li 8 #x30) (lwbrx 7 5 8)
         (lis 9 #xAAAA) (ori 9 9 #xAAAA)
         (cmpw 7 9) (bne fail)               ; stack_sum == AAAAAAAAh
         (li 8 #x34) (lwbrx 7 5 8)
         (lis 9 #x6781) (ori 9 9 #x2345)
         (cmpw 7 9) (bne fail)               ; ror_res == 67812345h
         (li 8 #x38) (lwbrx 7 5 8)
         (lis 9 #x8000) (ori 9 9 #x0001)
         (cmpw 7 9) (bne fail)               ; rrx_res == 80000001h
         (li 8 #x3C) (lwbrx 7 5 8)
         (lis 9 #x2000)
         (cmpw 7 9) (bne fail)               ; rrx_c == 20000000h
         ;; Verify periodic timer alarms & IPC ack
         (li 8 #x40) (lwbrx 7 5 8)
         (cmpwi 7 2) (bne fail)              ; timer_cnt == 2
         (li 8 #x44) (lwbrx 7 5 8)
         (lis 9 #x0000) (ori 9 9 #x0102)
         (cmpw 7 9) (bne fail)               ; alarm1 == 00000102h
         (li 8 #x48) (lwbrx 7 5 8)
         (lis 9 #x0000) (ori 9 9 #x0104)
         (cmpw 7 9) (bne fail)               ; alarm2 == 00000104h
         (li 8 #x54) (lwbrx 7 5 8)
         (lis 9 #xA5A5) (ori 9 9 #x0229)
         (cmpw 7 9) (bne fail)               ; status_irq == A5A50229h
         (lis 9 #x600D) (ori 9 9 #x0229)
         (stw 9 #x58 5)
         (b spin)
         fail
         (lis 9 #xDEAD) (ori 9 9 #x0229)
         (stw 9 #x58 5)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway PC at 80010000h (held in reset until Starlet releases it).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 2560 4)

(format t "mull: umull ~8,'0X:~8,'0X umlal ~8,'0X:~8,'0X smull ~8,'0X:~8,'0X smlal ~8,'0X:~8,'0X~%"
        (mem1-read32-le #x00004004)
        (mem1-read32-le #x00004000)
        (mem1-read32-le #x0000400C)
        (mem1-read32-le #x00004008)
        (mem1-read32-le #x00004014)
        (mem1-read32-le #x00004010)
        (mem1-read32-le #x0000401C)
        (mem1-read32-le #x00004018))
(format t "swp: old ~8,'0X new ~8,'0X swpb-old ~8,'0X swpb-new ~8,'0X~%"
        (mem1-read32-le #x00004020)
        (mem1-read32-le #x00004024)
        (mem1-read32-le #x00004028)
        (mem1-read32-le #x0000402C))
(format t "blk-sh: sum ~8,'0X ror ~8,'0X rrx ~8,'0X c ~8,'0X~%"
        (mem1-read32-le #x00004030)
        (mem1-read32-le #x00004034)
        (mem1-read32-le #x00004038)
        (mem1-read32-le #x0000403C))
(format t "timer: cnt ~D alarm1 ~8,'0X alarm2 ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
        (mem1-read32-le #x00004040)
        (mem1-read32-le #x00004044)
        (mem1-read32-le #x00004048)
        (sys.gc::hw-read32 #x038)
        (sys.gc::hw-read32 #x030))
(format t "ipc: ack ~8,'0X irq ~8,'0X done ~D verify ~8,'0X~%"
        (mem1-read32-le #x0000404C)
        (mem1-read32-le #x00004054)
        (mem1-read32-le #x00004050)
        (sys.gc::gc-read32 #x00004058))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
