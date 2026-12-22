;;;; wii_lle_live_broadway_ps_adv_sel_cmp_starlet_ipc_batch249.lisp - Wii LLE Batch 249:
;;;; Live Dual-CPU Starlet ARM926EJ-S + Broadway PPC32 Advanced Paired-Singles
;;;; (ps_abs, ps_nabs, ps_neg, ps_sel, ps_msub, ps_nmadd, ps_nmsub, ps_muls0,
;;;; ps_muls1, ps_merge01, ps_merge10, ps_sum1, ps_cmpu0, ps_cmpu1 + mfcr)
;;;; and Hollywood IPC Ping/ACK Verification via starlet-step-dual.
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

;;; Shared MEM1 IPC mailbox (PA 00004000h, Starlet 00004000h, Broadway EA 80004000h):
;;;   +00h: ack_status  (A5A50249h LE from Starlet IRQ handler)
;;;   +04h: ipc_done    (00000001h LE from Broadway IRQ handler)
;;;   +08h: status_irq  (A5A50249h LE copied from ack_status by Broadway IRQ handler)
;;;   +0Ch: verify (BE) (600D0249h if all checks pass, DEAD0249h on failure)
;;;
;;; Advanced Paired-Singles buffer (PA 00005000h, Broadway EA 80005000h):
;;;   Inputs (seeded BE):
;;;     +00h..+07h: f1 = (-1.5f, 2.5f)  = BFC00000 40200000
;;;     +08h..+0Fh: f2 = ( 3.0f, -4.0f) = 40400000 C0800000
;;;     +10h..+17h: f3 = (10.0f, 20.0f) = 41200000 41A00000
;;;   Outputs (stored by Broadway via psq_st / stw, BE):
;;;     +30h..+37h: ps_abs f1           = ( 1.5f,  2.5f)   = 3FC00000 40200000
;;;     +38h..+3Fh: ps_nabs f1          = (-1.5f, -2.5f)   = BFC00000 C0200000
;;;     +40h..+47h: ps_neg f1           = ( 1.5f, -2.5f)   = 3FC00000 C0200000
;;;     +48h..+4Fh: ps_sel f1, f3, f2   = ( 3.0f, 20.0f)   = 40400000 41A00000
;;;     +50h..+57h: ps_msub f1, f2, f3  = (-14.5f, -30.0f) = C1680000 C1F00000
;;;     +58h..+5Fh: ps_nmadd f1, f2, f3 = (-5.5f, -10.0f)  = C0B00000 C1200000
;;;     +60h..+67h: ps_nmsub f1, f2, f3 = (14.5f,  30.0f)  = 41680000 41F00000
;;;     +68h..+6Fh: ps_muls0 f1, f2     = (-4.5f,   7.5f)  = C0900000 40F00000
;;;     +70h..+77h: ps_muls1 f1, f2     = ( 6.0f, -10.0f)  = 40C00000 C1200000
;;;     +78h..+7Fh: ps_merge01 f1, f2   = (-1.5f,  -4.0f)  = BFC00000 C0800000
;;;     +80h..+87h: ps_merge10 f1, f2   = ( 2.5f,   3.0f)  = 40200000 40400000
;;;     +88h..+8Fh: ps_sum1 f1, f3, f2  = (10.0f,  -5.5f)  = 41200000 C0B00000
;;;     +90h..+93h: mfcr after ps_cmpu0 0,f1,f2 & ps_cmpu1 1,f1,f2 = 84000000

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear shared MEM1 mailbox and PS output region.
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00004000 (* i 4)) 0))
(dotimes (i 40)
  (sys.gc::gc-write32 (+ #x00005000 (* i 4)) 0))

;; Seed Paired-Singles float32 inputs in MEM1 (big-endian).
(write-ppc-words #x00005000
                 '(#xBFC00000 #x40200000   ; f1 = (-1.5f, 2.5f)
                   #x40400000 #xC0800000   ; f2 = ( 3.0f, -4.0f)
                   #x41200000 #x41A00000)) ; f3 = (10.0f, 20.0f)

;; Clear pending Starlet/PI IRQs and hold Broadway in reset until Starlet enables IPC.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)

;; 1. Starlet SRAM vectors (000h..01Ch), straight-line IRQ handler (080h..0B0h), main (200h..244h).
(starlet-sram-write32 #x000 #xEA00007E) ; 000: Reset -> main (200h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; 004: UND -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; 008: SVC -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; 00C: PABT -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; 010: DABT -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; 014: rsvd -> B .
(starlet-sram-write32 #x018 #xEA000018) ; 018: IRQ -> irq (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; 01C: FIQ -> B .

;; IRQ handler (080h): straight-line, NO BL so LR_irq is never clobbered.
(starlet-sram-write32 #x080 #xE59FA024) ; 080: LDR R10, =0D800000h (0ACh)
(starlet-sram-write32 #x084 #xE59A8000) ; 084: LDR R8, [R10, #0x00] ; HW_IPC_PPCMSG
(starlet-sram-write32 #x088 #xE59F2020) ; 088: LDR R2, =A5A50249h (0B0h)
(starlet-sram-write32 #x08C #xE5882000) ; 08C: STR R2, [R8, #0x00] ; ack_status
(starlet-sram-write32 #x090 #xE58A8008) ; 090: STR R8, [R10, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x094 #xE3A04015) ; 094: MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x098 #xE58A400C) ; 098: STR R4, [R10, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x09C #xE3A04101) ; 09C: MOV R4, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x0A0 #xE58A4038) ; 0A0: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x0A4 #xE25EF004) ; 0A4: SUBS PC, LR, #4
(starlet-sram-write32 #x0A8 #xE1A00000) ; 0A8: NOP
(starlet-sram-write32 #x0AC #x0D800000) ; 0AC: LIT hw_base
(starlet-sram-write32 #x0B0 #xA5A50249) ; 0B0: LIT ack_status

;; Main entry (200h..244h): disable Boot0, enable IPC IRQ, release Broadway, WFI.
(starlet-sram-write32 #x200 #xE59F0038) ; 200: LDR R0, =0D800000h (240h)
(starlet-sram-write32 #x204 #xE3A02A01) ; 204: MOV R2, #0x1000
(starlet-sram-write32 #x208 #xE580218C) ; 208: STR R2, [R0, #0x18C] ; HW_BOOT0
(starlet-sram-write32 #x20C #xE59FD030) ; 20C: LDR SP, =FFFF0E00h (244h)
(starlet-sram-write32 #x210 #xE3A02010) ; 210: MOV R2, #0x10 ; IY1
(starlet-sram-write32 #x214 #xE580200C) ; 214: STR R2, [R0, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x218 #xE3A02101) ; 218: MOV R2, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x21C #xE580203C) ; 21C: STR R2, [R0, #0x3C] ; HW_ARMIRQMASK
(starlet-sram-write32 #x220 #xE3E02000) ; 220: MVN R2, #0 ; FFFFFFFFh
(starlet-sram-write32 #x224 #xE5802194) ; 224: STR R2, [R0, #0x194] ; HW_RESETS (release Broadway)
(starlet-sram-write32 #x228 #xE321F053) ; 228: MSR CPSR_c, #0x53 (SVC, I=0, F=1)
(starlet-sram-write32 #x22C #xE3A02000) ; 22C: MOV R2, #0
(starlet-sram-write32 #x230 #xEE072F90) ; 230: MCR p15, 0, R2, c7, c0, 4 ; WFI
(starlet-sram-write32 #x234 #xEAFFFFFC) ; 234: B wfi_loop (22Ch)
(starlet-sram-write32 #x240 #x0D800000) ; 240: LIT hw_base
(starlet-sram-write32 #x244 #xFFFF0E00) ; 244: LIT sp_top

;; 2. Broadway external interrupt handler at physical 00000500h (real mode, MSR[DR]=0):
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (00004000h)
    (li 8 #x00)
    (lwbrx 12 11 8)                      ; ack_status (LE->BE) = A5A50249h
    (li 8 #x08) (stwbrx 12 11 8)         ; status_irq = A5A50249h
    (li 9 1)
    (li 8 #x04) (stwbrx 9 11 8)          ; ipc_done = 1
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
;;    Enables MSR.FP + HID2.LSQE|HID2.PSE, configures GQR0 = 0,
;;    executes advanced Paired-Singles sign/sel/fma/muls/merge/sum1/cmpu suite,
;;    exchanges IPC ping/ACK with Starlet, then verifies results on-CPU.
(let ((prog
       '(;; Enable MSR.FP (0x2000) and MSR.EE (0x8000)
         (mfmsr 4) (ori 4 4 #xA000) (mtmsr 4)
         ;; Enable HID2.LSQE (bit 31, 0x80000000) | HID2.PSE (bit 29, 0x20000000) = 0xA0000000
         (lis 4 #xA000)
         (mtspr 920 4)
         ;; Configure GQR0 (SPR 912) = 0 (float32)
         (li 4 0)
         (mtspr 912 4)
         ;; r12 = PS buffer EA (80005000h)
         (lis 12 #x8000) (ori 12 12 #x5000)
         ;; Load f1 = (-1.5, 2.5), f2 = (3.0, -4.0), f3 = (10.0, 20.0) using GQR0
         (psq_l 1 #x00 12 0 0)
         (psq_l 2 #x08 12 0 0)
         (psq_l 3 #x10 12 0 0)
         ;; Sign operations
         (ps_abs 4 1)                     ; (1.5, 2.5)
         (psq_st 4 #x30 12 0 0)
         (ps_nabs 5 1)                    ; (-1.5, -2.5)
         (psq_st 5 #x38 12 0 0)
         (ps_neg 6 1)                     ; (1.5, -2.5)
         (psq_st 6 #x40 12 0 0)
         ;; Select: (ps_sel frt fra frc frb) -> fa >= -0 ? fc : fb
         (ps_sel 7 1 3 2)                 ; (-1.5<0 -> f2[0]=3.0, 2.5>=0 -> f3[1]=20.0)
         (psq_st 7 #x48 12 0 0)
         ;; FMA variants: (ps_{msub,nmadd,nmsub} frt fra frc frb)
         (ps_msub 8 1 2 3)                ; f1*f2 - f3    = (-14.5, -30.0)
         (psq_st 8 #x50 12 0 0)
         (ps_nmadd 9 1 2 3)               ; -(f1*f2 + f3) = (-5.5, -10.0)
         (psq_st 9 #x58 12 0 0)
         (ps_nmsub 10 1 2 3)              ; -(f1*f2 - f3) = (14.5, 30.0)
         (psq_st 10 #x60 12 0 0)
         ;; Scalar multiplies: (ps_muls{0,1} frt fra frc)
         (ps_muls0 11 1 2)                ; (f1*f2[0]) = (-4.5, 7.5)
         (psq_st 11 #x68 12 0 0)
         (ps_muls1 12 1 2)                ; (f1*f2[1]) = (6.0, -10.0)
         (psq_st 12 #x70 12 0 0)
         ;; Merges and sum1
         (ps_merge01 13 1 2)              ; (f1[0], f2[1]) = (-1.5, -4.0)
         (psq_st 13 #x78 12 0 0)
         (ps_merge10 14 1 2)              ; (f1[1], f2[0]) = (2.5, 3.0)
         (psq_st 14 #x80 12 0 0)
         (ps_sum1 15 1 3 2)               ; (f3[0], f1[0]+f2[1]) = (10.0, -5.5)
         (psq_st 15 #x88 12 0 0)
         ;; Clear CR, run ps_cmpu0 (CR0: -1.5 < 3.0 -> LT=8) and ps_cmpu1 (CR1: 2.5 > -4.0 -> GT=4)
         (li 4 0)
         (mtcrf #xFF 4)
         (ps_cmpu0 0 1 2)
         (ps_cmpu1 1 1 2)
         (mfcr 4)
         (stw 4 #x90 12)                  ; 84000000h
         ;; Set up PI & Hollywood IPC interrupts
         (lis 3 #xCC00) (ori 3 3 #x3000)
         (li 4 -1) (stw 4 0 3)            ; clear PI_INTSR
         (li 4 #x4000) (stw 4 4 3)        ; PI_INTMR = +int-acr+
         (lis 3 #xCD00)
         (lis 4 #x4000) (stw 4 #x34 3)    ; HW_PPCIRQMASK = +hw-irq-ipc+
         (lis 5 #x8000) (ori 5 5 #x4000)  ; r5 = IPC mailbox EA (80004000h)
         ;; Send IPC ping to Starlet SRAM IRQ handler (FFFF0018h)
         (lis 6 #x0000) (ori 6 6 #x4000)
         (stw 6 0 3)                      ; HW_IPC_PPCMSG = 00004000h
         (li 6 #x11) (stw 6 4 3)          ; HW_IPC_PPCCTRL = IY1|X1
         wait_ipc
         (li 8 #x04) (lwbrx 7 5 8)
         (cmpwi 7 0)
         (beq wait_ipc)
         ;; Verify IPC ACK status
         (li 8 #x08) (lwbrx 7 5 8)
         (lis 9 #xA5A5) (ori 9 9 #x0249)
         (cmpw 7 9) (bne fail)
         ;; Spot-check key IEEE-754 outputs and CR in MEM1 (reload r12 since IRQ handler uses r12)
         (lis 12 #x8000) (ori 12 12 #x5000)
         (lwz 7 #x48 12) (lis 9 #x4040) (cmpw 7 9) (bne fail) ; ps_sel[0] = 3.0f
         (lwz 7 #x4C 12) (lis 9 #x41A0) (cmpw 7 9) (bne fail) ; ps_sel[1] = 20.0f
         (lwz 7 #x50 12) (lis 9 #xC168) (cmpw 7 9) (bne fail) ; ps_msub[0] = -14.5f
         (lwz 7 #x5C 12) (lis 9 #xC120) (cmpw 7 9) (bne fail) ; ps_nmadd[1] = -10.0f
         (lwz 7 #x64 12) (lis 9 #x41F0) (cmpw 7 9) (bne fail) ; ps_nmsub[1] = 30.0f
         (lwz 7 #x68 12) (lis 9 #xC090) (cmpw 7 9) (bne fail) ; ps_muls0[0] = -4.5f
         (lwz 7 #x70 12) (lis 9 #x40C0) (cmpw 7 9) (bne fail) ; ps_muls1[0] = 6.0f
         (lwz 7 #x8C 12) (lis 9 #xC0B0) (cmpw 7 9) (bne fail) ; ps_sum1[1] = -5.5f
         (lwz 7 #x90 12) (lis 9 #x8400) (cmpw 7 9) (bne fail) ; mfcr = 84000000h
         (lis 9 #x600D) (ori 9 9 #x0249)
         (stw 9 #x0C 5)
         (b spin)
         fail
         (lis 9 #xDEAD) (ori 9 9 #x0249)
         (stw 9 #x0C 5)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway PC at 80010000h (held in reset until Starlet releases it).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 2048 4)

(format t "ps-sign: abs ~8,'0X:~8,'0X nabs ~8,'0X:~8,'0X neg ~8,'0X:~8,'0X sel ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005030)
        (sys.gc::gc-read32 #x00005034)
        (sys.gc::gc-read32 #x00005038)
        (sys.gc::gc-read32 #x0000503C)
        (sys.gc::gc-read32 #x00005040)
        (sys.gc::gc-read32 #x00005044)
        (sys.gc::gc-read32 #x00005048)
        (sys.gc::gc-read32 #x0000504C))
(format t "ps-fma: msub ~8,'0X:~8,'0X nmadd ~8,'0X:~8,'0X nmsub ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005050)
        (sys.gc::gc-read32 #x00005054)
        (sys.gc::gc-read32 #x00005058)
        (sys.gc::gc-read32 #x0000505C)
        (sys.gc::gc-read32 #x00005060)
        (sys.gc::gc-read32 #x00005064))
(format t "ps-muls: s0 ~8,'0X:~8,'0X s1 ~8,'0X:~8,'0X m01 ~8,'0X:~8,'0X m10 ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005068)
        (sys.gc::gc-read32 #x0000506C)
        (sys.gc::gc-read32 #x00005070)
        (sys.gc::gc-read32 #x00005074)
        (sys.gc::gc-read32 #x00005078)
        (sys.gc::gc-read32 #x0000507C)
        (sys.gc::gc-read32 #x00005080)
        (sys.gc::gc-read32 #x00005084))
(format t "ps-cmp: sum1 ~8,'0X:~8,'0X cr ~8,'0X~%"
        (sys.gc::gc-read32 #x00005088)
        (sys.gc::gc-read32 #x0000508C)
        (sys.gc::gc-read32 #x00005090))
(format t "ipc: ack ~8,'0X irq ~8,'0X done ~D verify ~8,'0X~%"
        (mem1-read32-le #x00004000)
        (mem1-read32-le #x00004008)
        (mem1-read32-le #x00004004)
        (sys.gc::gc-read32 #x0000400C))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
