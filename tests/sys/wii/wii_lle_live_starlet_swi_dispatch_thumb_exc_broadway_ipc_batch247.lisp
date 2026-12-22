;;;; wii_lle_live_starlet_swi_dispatch_thumb_exc_broadway_ipc_batch247.lisp - Wii LLE Batch 247:
;;;; Live Dual-CPU Starlet Multi-SWI Syscall Dispatcher (#xFFFF0008, User -> SVC),
;;;; Thumb-1 Multi-Instruction Subroutine (PUSH {R4, LR}, LSLS, ADDS, EORS, POP {R4, PC}),
;;;; UND (#xFFFF0004) Recovery + Broadway Hollywood IPC Handshake & On-CPU Verify.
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

;;; Shared MEM2 mailbox layout (PA 10004000h, Starlet PA 10004000h, Broadway EA D0004000h):
;;;   +00h: thumb_res       (000124C0h)
;;;   +04h: thumb_lr        (FFFF0224h)
;;;   +08h: swi10_res       (10002247h = 10002000h + 00000247h)
;;;   +0Ch: swi11_res       (AAAA0247h = A5A50000h ^ 0F0F0247h)
;;;   +10h: swi_cnt         (00000003h)
;;;   +14h: swi_last_num    (00000012h)
;;;   +18h: usr_cpsr        (000000D0h)
;;;   +1Ch: svc_cpsr_post   (000000D3h: mode 13h via MOV PC, LR)
;;;   +20h: und_cnt         (00000001h)
;;;   +24h: und_spsr        (000000D3h)
;;;   +28h: und_lr          (FFFF0230h)
;;;   +2Ch: ack_status      (A5A50247h)
;;;   +30h: done            (00000001h)
;;;   +34h: status_irq      (A5A50247h)
;;;   +38h: verify_ok (BE)  (600D0247h)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear shared mailbox words.
(dotimes (i 24)
  (sys.gc::gc-write32 (+ #x10004000 (* i 4)) 0))

;; Clear pending Starlet/PI IRQs and hold Broadway in reset until Starlet finishes setup.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)

;; 1. Starlet SRAM vectors (000h..01Ch), UND (060h), SVC (090h), IRQ (120h),
;;    Thumb-1 subroutine (180h), and main entry (200h).
;; Vectors (000h..01Ch)
(starlet-sram-write32 #x000 #xEA00007E) ; 000: Reset -> main (200h)
(starlet-sram-write32 #x004 #xEA000015) ; 004: UND -> und (060h)
(starlet-sram-write32 #x008 #xEA000020) ; 008: SVC -> svc (090h)
(starlet-sram-write32 #x00C #xEAFFFFFE) ; 00C: PABT -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; 010: DABT -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; 014: rsvd -> B .
(starlet-sram-write32 #x018 #xEA000040) ; 018: IRQ -> irq (120h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; 01C: FIQ -> B .

;; UND handler (060h)
(starlet-sram-write32 #x060 #xE14F2000) ; 060: MRS R2, SPSR
(starlet-sram-write32 #x064 #xE5892024) ; 064: STR R2, [R9, #0x24] ; und_spsr
(starlet-sram-write32 #x068 #xE589E028) ; 068: STR LR, [R9, #0x28] ; und_lr
(starlet-sram-write32 #x06C #xE5992020) ; 06C: LDR R2, [R9, #0x20] ; und_cnt
(starlet-sram-write32 #x070 #xE2822001) ; 070: ADD R2, R2, #1
(starlet-sram-write32 #x074 #xE5892020) ; 074: STR R2, [R9, #0x20] ; und_cnt++
(starlet-sram-write32 #x078 #xE1B0F00E) ; 078: MOVS PC, LR (return after UND)

;; Multi-syscall SVC dispatcher (090h)
;; Reads SWI immediate from [LR, #-4] & 0xFF and dispatches 0x10, 0x11, 0x12.
(starlet-sram-write32 #x090 #xE51E4004) ; 090: LDR R4, [LR, #-4] (SWI insn)
(starlet-sram-write32 #x094 #xE3C444FF) ; 094: BIC R4, R4, #0xFF000000 (swi_num)
(starlet-sram-write32 #x098 #xE5894014) ; 098: STR R4, [R9, #0x14] ; swi_last_num
(starlet-sram-write32 #x09C #xE5993010) ; 09C: LDR R3, [R9, #0x10] ; swi_cnt
(starlet-sram-write32 #x0A0 #xE2833001) ; 0A0: ADD R3, R3, #1
(starlet-sram-write32 #x0A4 #xE5893010) ; 0A4: STR R3, [R9, #0x10] ; swi_cnt++
(starlet-sram-write32 #x0A8 #xE3540010) ; 0A8: CMP R4, #0x10
(starlet-sram-write32 #x0AC #x0A000004) ; 0AC: BEQ swi_10 (0C4h)
(starlet-sram-write32 #x0B0 #xE3540011) ; 0B0: CMP R4, #0x11
(starlet-sram-write32 #x0B4 #x0A000004) ; 0B4: BEQ swi_11 (0CCh)
(starlet-sram-write32 #x0B8 #xE3540012) ; 0B8: CMP R4, #0x12
(starlet-sram-write32 #x0BC #x0A000004) ; 0BC: BEQ swi_12 (0D4h)
(starlet-sram-write32 #x0C0 #xE1B0F00E) ; 0C0: MOVS PC, LR (default return)
(starlet-sram-write32 #x0C4 #xE0800001) ; 0C4: swi_10: ADD R0, R0, R1
(starlet-sram-write32 #x0C8 #xE1B0F00E) ; 0C8: MOVS PC, LR (return to User)
(starlet-sram-write32 #x0CC #xE0200001) ; 0CC: swi_11: EOR R0, R0, R1
(starlet-sram-write32 #x0D0 #xE1B0F00E) ; 0D0: MOVS PC, LR (return to User)
(starlet-sram-write32 #x0D4 #xE1A0F00E) ; 0D4: swi_12: MOV PC, LR (elevate to SVC 13h)

;; IRQ handler (120h, straight-line, NO BL, NEVER clobbers LR_irq)
(starlet-sram-write32 #x120 #xE59FA024) ; 120: LDR R10, =0D800000h (14Ch)
(starlet-sram-write32 #x124 #xE59A8000) ; 124: LDR R8, [R10, #0x00] ; HW_IPC_PPCMSG
(starlet-sram-write32 #x128 #xE59F2020) ; 128: LDR R2, =A5A50247h (150h)
(starlet-sram-write32 #x12C #xE589202C) ; 12C: STR R2, [R9, #0x2C] ; ack_status
(starlet-sram-write32 #x130 #xE58A8008) ; 130: STR R8, [R10, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x134 #xE3A04015) ; 134: MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x138 #xE58A400C) ; 138: STR R4, [R10, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x13C #xE3A04101) ; 13C: MOV R4, #0x40000000 (+hw-irq-ipc+)
(starlet-sram-write32 #x140 #xE58A4038) ; 140: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x144 #xE25EF004) ; 144: SUBS PC, LR, #4
(starlet-sram-write32 #x148 #xE1A00000) ; 148: NOP align
(starlet-sram-write32 #x14C #x0D800000) ; 14C: LIT hw_base
(starlet-sram-write32 #x150 #xA5A50247) ; 150: LIT ack_status

;; Thumb-1 subroutine (180h):
;;   PUSH {R4, LR}; LSLS R4, R0, #4; ADDS R0, R4, R1; EORS R0, R1; POP {R4, PC}
;; With R0 = 00001234h, R1 = 000000FFh -> R4 = 00012340h, ADD = 0001243Fh, EOR = 000124C0h
(starlet-sram-write32 #x180 #x0104B510) ; 180: PUSH {R4, LR}; LSLS R4, R0, #4
(starlet-sram-write32 #x184 #x40481860) ; 184: ADDS R0, R4, R1; EORS R0, R1
(starlet-sram-write32 #x188 #x46C0BD10) ; 188: POP {R4, PC}; NOP

;; Main entry (200h)
(starlet-sram-write32 #x200 #xE59F00B8) ; 200: LDR R0, =0D800000h (2C0h)
(starlet-sram-write32 #x204 #xE3A02A01) ; 204: MOV R2, #0x1000
(starlet-sram-write32 #x208 #xE580218C) ; 208: STR R2, [R0, #0x18C] ; HW_BOOT0
(starlet-sram-write32 #x20C #xE59FD0B0) ; 20C: LDR SP, =FFFF0E00h (2C4h)
(starlet-sram-write32 #x210 #xE59F90B0) ; 210: LDR R9, =10004000h (2C8h) ; mb_pa
(starlet-sram-write32 #x214 #xE59F00B0) ; 214: LDR R0, =00001234h (2CCh)
(starlet-sram-write32 #x218 #xE3A010FF) ; 218: MOV R1, #0xFF
(starlet-sram-write32 #x21C #xE59F40AC) ; 21C: LDR R4, =0D400181h (2D0h) ; thumb_sub
(starlet-sram-write32 #x220 #xE12FFF34) ; 220: BLX R4 (LR = FFFF0224h)
(starlet-sram-write32 #x224 #xE5890000) ; 224: STR R0, [R9, #0x00] ; thumb_res
(starlet-sram-write32 #x228 #xE589E004) ; 228: STR LR, [R9, #0x04] ; thumb_lr
(starlet-sram-write32 #x22C #xE7F000F0) ; 22C: UND #0 (LR_und = FFFF0230h)
(starlet-sram-write32 #x230 #xE321F0D0) ; 230: MSR CPSR_c, #0xD0 (User mode)
(starlet-sram-write32 #x234 #xE59F0098) ; 234: LDR R0, =10002000h (2D4h)
(starlet-sram-write32 #x238 #xE59F1098) ; 238: LDR R1, =00000247h (2D8h)
(starlet-sram-write32 #x23C #xEF000010) ; 23C: SWI #0x10 (R0 = R0 + R1 = 10002247h)
(starlet-sram-write32 #x240 #xE5890008) ; 240: STR R0, [R9, #0x08] ; swi10_res
(starlet-sram-write32 #x244 #xE59F0090) ; 244: LDR R0, =A5A50000h (2DCh)
(starlet-sram-write32 #x248 #xE59F1090) ; 248: LDR R1, =0F0F0247h (2E0h)
(starlet-sram-write32 #x24C #xEF000011) ; 24C: SWI #0x11 (R0 = R0 ^ R1 = AAAA0247h)
(starlet-sram-write32 #x250 #xE589000C) ; 250: STR R0, [R9, #0x0C] ; swi11_res
(starlet-sram-write32 #x254 #xE10F2000) ; 254: MRS R2, CPSR (usr_cpsr = D0h)
(starlet-sram-write32 #x258 #xE5892018) ; 258: STR R2, [R9, #0x18] ; usr_cpsr
(starlet-sram-write32 #x25C #xEF000012) ; 25C: SWI #0x12 (elevate to SVC via MOV PC, LR)
(starlet-sram-write32 #x260 #xE10F2000) ; 260: MRS R2, CPSR (svc_cpsr_post = D3h)
(starlet-sram-write32 #x264 #xE589201C) ; 264: STR R2, [R9, #0x1C] ; svc_cpsr_post
(starlet-sram-write32 #x268 #xE59F0050) ; 268: LDR R0, =0D800000h (2C0h)
(starlet-sram-write32 #x26C #xE3A02010) ; 26C: MOV R2, #0x10 ; IY1
(starlet-sram-write32 #x270 #xE580200C) ; 270: STR R2, [R0, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x274 #xE3A02101) ; 274: MOV R2, #0x40000000 (+hw-irq-ipc+)
(starlet-sram-write32 #x278 #xE580203C) ; 278: STR R2, [R0, #0x3C] ; HW_ARMIRQMASK
(starlet-sram-write32 #x27C #xE3E02000) ; 27C: MVN R2, #0 (FFFFFFFFh)
(starlet-sram-write32 #x280 #xE5802194) ; 280: STR R2, [R0, #0x194] ; HW_RESETS (release Broadway)
(starlet-sram-write32 #x284 #xE321F053) ; 284: MSR CPSR_c, #0x53 (SVC, I=0, F=1)
(starlet-sram-write32 #x288 #xE3A02000) ; 288: MOV R2, #0
(starlet-sram-write32 #x28C #xEE070F90) ; 28C: MCR p15, 0, R2, c7, c0, 4 ; WFI
(starlet-sram-write32 #x290 #xEAFFFFFD) ; 290: B wfi_loop (28Ch)
;; Literal pool (2C0h)
(starlet-sram-write32 #x2C0 #x0D800000) ; 2C0: LIT hw_base
(starlet-sram-write32 #x2C4 #xFFFF0E00) ; 2C4: LIT sp_init
(starlet-sram-write32 #x2C8 #x10004000) ; 2C8: LIT mb_pa
(starlet-sram-write32 #x2CC #x00001234) ; 2CC: LIT thumb_in_r0
(starlet-sram-write32 #x2D0 #x0D400181) ; 2D0: LIT thumb_sub (bit 0 = 1)
(starlet-sram-write32 #x2D4 #x10002000) ; 2D4: LIT swi10_r0
(starlet-sram-write32 #x2D8 #x00000247) ; 2D8: LIT swi10_r1
(starlet-sram-write32 #x2DC #xA5A50000) ; 2DC: LIT swi11_r0
(starlet-sram-write32 #x2E0 #x0F0F0247) ; 2E0: LIT swi11_r1

;; 2. Broadway external interrupt handler at physical 00000500h (real mode, MSR[DR]=0):
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (10004000h)
    (li 8 #x2C)
    (lwbrx 12 11 8)                      ; ack_status (LE->BE) = A5A50247h
    (li 8 #x34) (stwbrx 12 11 8)         ; status_irq = A5A50247h
    (li 9 1)
    (li 8 #x30) (stwbrx 9 11 8)          ; done = 1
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
         (li 8 #x30) (lwbrx 7 5 8)
         (cmpwi 7 0)
         (beq wait_ack)
         ;; Reload base reg after 0x500 interrupt handler
         (lis 5 #xD000) (ori 5 5 #x4000)     ; r5 = MB_EA (D0004000h)
         ;; Verify Thumb-1 output and return LR
         (li 8 #x00) (lwbrx 7 5 8)
         (lis 9 #x0001) (ori 9 9 #x24C0)
         (cmpw 7 9) (bne fail)               ; thumb_res == 000124C0h
         (li 8 #x04) (lwbrx 7 5 8)
         (lis 9 #xFFFF) (ori 9 9 #x0224)
         (cmpw 7 9) (bne fail)               ; thumb_lr == FFFF0224h
         ;; Verify all 3 SWI dispatch results and User->SVC transition
         (li 8 #x08) (lwbrx 7 5 8)
         (lis 9 #x1000) (ori 9 9 #x2247)
         (cmpw 7 9) (bne fail)               ; swi10_res == 10002247h
         (li 8 #x0C) (lwbrx 7 5 8)
         (lis 9 #xAAAA) (ori 9 9 #x0247)
         (cmpw 7 9) (bne fail)               ; swi11_res == AAAA0247h
         (li 8 #x10) (lwbrx 7 5 8)
         (cmpwi 7 3) (bne fail)              ; swi_cnt == 3
         (li 8 #x14) (lwbrx 7 5 8)
         (cmpwi 7 #x12) (bne fail)           ; swi_last_num == 12h
         (li 8 #x18) (lwbrx 7 5 8)
         (cmpwi 7 #xD0) (bne fail)           ; usr_cpsr == D0h
         (li 8 #x1C) (lwbrx 7 5 8)
         (andi. 7 7 #xFF)
         (cmpwi 7 #xD3) (bne fail)           ; svc_cpsr_post low byte == D3h (mode 13h)
         ;; Verify UND count, SPSR, and LR
         (li 8 #x20) (lwbrx 7 5 8)
         (cmpwi 7 1) (bne fail)              ; und_cnt == 1
         (li 8 #x24) (lwbrx 7 5 8)
         (cmpwi 7 #xD3) (bne fail)           ; und_spsr == D3h
         (li 8 #x28) (lwbrx 7 5 8)
         (lis 9 #xFFFF) (ori 9 9 #x0230)
         (cmpw 7 9) (bne fail)               ; und_lr == FFFF0230h
         ;; Verify Hollywood IPC ACK
         (li 8 #x34) (lwbrx 7 5 8)
         (lis 9 #xA5A5) (ori 9 9 #x0247)
         (cmpw 7 9) (bne fail)               ; status_irq == A5A50247h
         (lis 9 #x600D) (ori 9 9 #x0247)
         (stw 9 #x38 5)
         (b spin)
         fail
         (lis 9 #xDEAD) (ori 9 9 #x0247)
         (stw 9 #x38 5)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway PC at 80010000h (held in reset until Starlet releases it).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 2048 4)

(format t "thumb: res ~8,'0X lr ~8,'0X~%"
        (mem2-read32-le #x10004000)
        (mem2-read32-le #x10004004))
(format t "swi: r10 ~8,'0X r11 ~8,'0X cnt ~D last ~8,'0X usr ~8,'0X svc-post ~8,'0X~%"
        (mem2-read32-le #x10004008)
        (mem2-read32-le #x1000400C)
        (mem2-read32-le #x10004010)
        (mem2-read32-le #x10004014)
        (mem2-read32-le #x10004018)
        (mem2-read32-le #x1000401C))
(format t "und: cnt ~D spsr ~8,'0X lr ~8,'0X~%"
        (mem2-read32-le #x10004020)
        (mem2-read32-le #x10004024)
        (mem2-read32-le #x10004028))
(format t "ipc: ack ~8,'0X irq ~8,'0X done ~D verify ~8,'0X~%"
        (mem2-read32-le #x1000402C)
        (mem2-read32-le #x10004034)
        (mem2-read32-le #x10004030)
        (sys.gc::gc-read32 #x10004038))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
