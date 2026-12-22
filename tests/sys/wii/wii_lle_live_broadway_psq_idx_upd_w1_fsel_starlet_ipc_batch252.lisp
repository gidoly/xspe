;;;; wii_lle_live_broadway_psq_idx_upd_w1_fsel_starlet_ipc_batch252.lisp - Wii LLE Batch 252:
;;;; Live Dual-CPU Starlet ARM926EJ-S + Broadway PPC32 Quantized W=1 Single-Element
;;;; Load (psq_l W=1 -> ps1 = 1.0f), Update-Form Load/Store (psq_lu / psq_stu with
;;;; +8 displacement), Indexed-Form Load/Store (psq_lx / psq_stx), Scalar Double-
;;;; Precision fsel/fres/frsqrte (Gekko/Broadway g750 estimate tables), and Hollywood
;;;; IPC Ping/ACK Verification via starlet-step-dual.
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
;;;   +00h: ack_status  (A5A50252h LE from Starlet IRQ handler)
;;;   +04h: ipc_done    (00000001h LE from Broadway IRQ handler)
;;;   +08h: status_irq  (A5A50252h LE copied from ack_status by Broadway IRQ handler)
;;;   +0Ch: verify (BE) (600D0252h if all checks pass, DEAD0252h on failure)
;;;
;;; PSQ / FPU buffer (PA 00005000h, Broadway EA 80005000h):
;;;   Inputs (seeded BE):
;;;     +00h..+03h: w1_in   = 7.5f             = 40F00000
;;;     +04h..+07h: guard   = DEADCAFE (ignored by W=1 load)
;;;     +08h..+0Fh: upd_in  = (3.25f, -4.5f)   = 40500000 C0900000
;;;     +10h..+17h: idx_in  = (9.0f, 12.5f)    = 41100000 41480000
;;;     +18h..+1Fh: d_two   = 2.0              = 40000000 00000000
;;;     +20h..+27h: d_four  = 4.0              = 40100000 00000000
;;;     +28h..+2Fh: d_neg   = -1.5             = BFF80000 00000000
;;;     +30h..+37h: d_a     = 11.25            = 40268000 00000000
;;;     +38h..+3Fh: d_b     = -22.5            = C0368000 00000000
;;;   Outputs (stored by Broadway, BE):
;;;     +40h..+47h: psq_l W=1 result           = (7.5f, 1.0f)   = 40F00000 3F800000
;;;     +48h..+4Fh: psq_stu stored pair        = (3.25f, -4.5f) = 40500000 C0900000
;;;     +50h..+53h: r14 after psq_lu (+8)      = 80005008
;;;     +54h..+57h: r14 after psq_stu (+8)     = 80005048
;;;     +58h..+5Fh: psq_stx stored pair        = (9.0f, 12.5f)  = 41100000 41480000
;;;     +60h..+67h: fsel(2.0, 11.25, -22.5)    = 40268000 00000000
;;;     +68h..+6Fh: fsel(-1.5, 11.25, -22.5)   = C0368000 00000000
;;;     +70h..+77h: fres(2.0)                  = 3FDFFF00 00000000
;;;     +78h..+7Fh: frsqrte(4.0)               = 3FDFFE80 00000000

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear shared MEM1 mailbox and PSQ/FPU buffer.
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00004000 (* i 4)) 0))
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00005000 (* i 4)) 0))

;; Seed float32 and double-precision inputs in MEM1 (big-endian).
(write-ppc-words #x00005000
                 '(#x40F00000 #xDEADCAFE  ; w1_in = 7.5f, guard sentinel
                   #x40500000 #xC0900000  ; upd_in = (3.25f, -4.5f)
                   #x41100000 #x41480000  ; idx_in = (9.0f, 12.5f)
                   #x40000000 #x00000000  ; d_two  = 2.0
                   #x40100000 #x00000000  ; d_four = 4.0
                   #xBFF80000 #x00000000  ; d_neg  = -1.5
                   #x40268000 #x00000000  ; d_a    = 11.25
                   #xC0368000 #x00000000)) ; d_b   = -22.5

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
(starlet-sram-write32 #x088 #xE59F2020) ; 088: LDR R2, =A5A50252h (0B0h)
(starlet-sram-write32 #x08C #xE5882000) ; 08C: STR R2, [R8, #0x00] ; ack_status
(starlet-sram-write32 #x090 #xE58A8008) ; 090: STR R8, [R10, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x094 #xE3A04015) ; 094: MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x098 #xE58A400C) ; 098: STR R4, [R10, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x09C #xE3A04101) ; 09C: MOV R4, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x0A0 #xE58A4038) ; 0A0: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x0A4 #xE25EF004) ; 0A4: SUBS PC, LR, #4
(starlet-sram-write32 #x0A8 #xE1A00000) ; 0A8: NOP
(starlet-sram-write32 #x0AC #x0D800000) ; 0AC: LIT hw_base
(starlet-sram-write32 #x0B0 #xA5A50252) ; 0B0: LIT ack_status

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
    (lwbrx 12 11 8)                      ; ack_status (LE->BE) = A5A50252h
    (li 8 #x08) (stwbrx 12 11 8)         ; status_irq = A5A50252h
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
;;    Enables MSR.FP + MSR.EE + HID2.LSQE|HID2.PSE, configures GQR0 = 0 (float32),
;;    runs psq_l W=1 (ps1 = 1.0f), psq_lu/psq_stu update-form (+8), psq_lx/psq_stx
;;    indexed-form, scalar fsel/fres/frsqrte, then exchanges IPC ping/ACK with
;;    Starlet and verifies all results on-CPU.
(let ((prog
       '(;; Enable MSR.FP (0x2000) and MSR.EE (0x8000)
         (mfmsr 4) (ori 4 4 #xA000) (mtmsr 4)
         ;; Enable HID2.LSQE (0x80000000) | HID2.PSE (0x20000000) = 0xA0000000
         (lis 4 #xA000)
         (mtspr 920 4)
         ;; Configure GQR0 (SPR 912) = 0 (float32)
         (li 4 0)
         (mtspr 912 4)
         ;; r12 = buffer EA (80005000h)
         (lis 12 #x8000) (ori 12 12 #x5000)
         ;; 1a. psq_l W=1: load single float32 (7.5f) -> ps0 = 7.5f, ps1 = 1.0f
         (psq_l 1 #x00 12 1 0)
         (psq_st 1 #x40 12 0 0)
         ;; 1b. psq_lu / psq_stu with +8 displacement: verify pair & base reg r14 update
         (lis 14 #x8000) (ori 14 14 #x5000)
         (psq_lu 2 #x08 14 0 0)          ; EA = 80005008h, r14 -> 80005008h
         (stw 14 #x50 12)
         (lis 14 #x8000) (ori 14 14 #x5040)
         (psq_stu 2 #x08 14 0 0)         ; EA = 80005048h, r14 -> 80005048h
         (stw 14 #x54 12)
         ;; 1c. psq_lx / psq_stx indexed form: r15 = #x10 load, r15 = #x58 store
         (li 15 #x10)
         (psq_lx 3 12 15 0 0)            ; EA = 80005010h
         (li 15 #x58)
         (psq_stx 3 12 15 0 0)           ; EA = 80005058h
         ;; 2. Scalar double-precision fsel, fres, frsqrte
         (lfd 10 #x18 12)                ; f10 = 2.0
         (lfd 15 #x28 12)                ; f15 = -1.5
         (lfd 11 #x30 12)                ; f11 = 11.25
         (lfd 12 #x38 12)                ; f12 = -22.5
         (fsel 13 10 11 12)              ; 2.0 >= 0  -> f11 (11.25)
         (stfd 13 #x60 12)
         (fsel 14 15 11 12)              ; -1.5 < 0  -> f12 (-22.5)
         (stfd 14 #x68 12)
         (fres 16 10)                    ; g750-fres(2.0) = 3FDFFF0000000000
         (stfd 16 #x70 12)
         (lfd 17 #x20 12)                ; f17 = 4.0
         (frsqrte 18 17)                 ; g750-frsqrte(4.0) = 3FDFFE8000000000
         (stfd 18 #x78 12)
         ;; 3. Set up PI & Hollywood IPC interrupts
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
         (lis 9 #xA5A5) (ori 9 9 #x0252)
         (cmpw 7 9) (bne fail)
         ;; Reload r12 (clobbered by 0x500 IRQ handler) and verify all outputs on-CPU
         (lis 12 #x8000) (ori 12 12 #x5000)
         (lwz 7 #x40 12) (lis 9 #x40F0) (cmpw 7 9) (bne fail) ; W=1 ps0 = 7.5f
         (lwz 7 #x44 12) (lis 9 #x3F80) (cmpw 7 9) (bne fail) ; W=1 ps1 = 1.0f
         (lwz 7 #x48 12) (lis 9 #x4050) (cmpw 7 9) (bne fail) ; psq_stu ps0 = 3.25f
         (lwz 7 #x4C 12) (lis 9 #xC090) (cmpw 7 9) (bne fail) ; psq_stu ps1 = -4.5f
         (lwz 7 #x50 12) (lis 9 #x8000) (ori 9 9 #x5008) (cmpw 7 9) (bne fail) ; psq_lu r14
         (lwz 7 #x54 12) (lis 9 #x8000) (ori 9 9 #x5048) (cmpw 7 9) (bne fail) ; psq_stu r14
         (lwz 7 #x58 12) (lis 9 #x4110) (cmpw 7 9) (bne fail) ; psq_stx ps0 = 9.0f
         (lwz 7 #x5C 12) (lis 9 #x4148) (cmpw 7 9) (bne fail) ; psq_stx ps1 = 12.5f
         (lwz 7 #x60 12) (lis 9 #x4026) (ori 9 9 #x8000) (cmpw 7 9) (bne fail) ; fsel(+) hi
         (lwz 7 #x64 12) (cmpwi 7 0) (bne fail)                                ; fsel(+) lo
         (lwz 7 #x68 12) (lis 9 #xC036) (ori 9 9 #x8000) (cmpw 7 9) (bne fail) ; fsel(-) hi
         (lwz 7 #x6C 12) (cmpwi 7 0) (bne fail)                                ; fsel(-) lo
         (lwz 7 #x70 12) (lis 9 #x3FDF) (ori 9 9 #xFF00) (cmpw 7 9) (bne fail) ; fres(2.0) hi
         (lwz 7 #x74 12) (cmpwi 7 0) (bne fail)                                ; fres(2.0) lo
         (lwz 7 #x78 12) (lis 9 #x3FDF) (ori 9 9 #xFE80) (cmpw 7 9) (bne fail) ; frsqrte(4.0) hi
         (lwz 7 #x7C 12) (cmpwi 7 0) (bne fail)                                ; frsqrte(4.0) lo
         (lis 9 #x600D) (ori 9 9 #x0252)
         (stw 9 #x0C 5)
         (b spin)
         fail
         (lis 9 #xDEAD) (ori 9 9 #x0252)
         (stw 9 #x0C 5)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway PC at 80010000h (held in reset until Starlet releases it).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 2048 4)

(format t "psq-w1: ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005040)
        (sys.gc::gc-read32 #x00005044))
(format t "psq-upd: ~8,'0X:~8,'0X r14lu ~8,'0X r14stu ~8,'0X~%"
        (sys.gc::gc-read32 #x00005048)
        (sys.gc::gc-read32 #x0000504C)
        (sys.gc::gc-read32 #x00005050)
        (sys.gc::gc-read32 #x00005054))
(format t "psq-idx: ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005058)
        (sys.gc::gc-read32 #x0000505C))
(format t "fpu: fsel+ ~8,'0X~8,'0X fsel- ~8,'0X~8,'0X fres ~8,'0X~8,'0X rsqrte ~8,'0X~8,'0X~%"
        (sys.gc::gc-read32 #x00005060)
        (sys.gc::gc-read32 #x00005064)
        (sys.gc::gc-read32 #x00005068)
        (sys.gc::gc-read32 #x0000506C)
        (sys.gc::gc-read32 #x00005070)
        (sys.gc::gc-read32 #x00005074)
        (sys.gc::gc-read32 #x00005078)
        (sys.gc::gc-read32 #x0000507C))
(format t "ipc: ack ~8,'0X irq ~8,'0X done ~D verify ~8,'0X~%"
        (mem1-read32-le #x00004000)
        (mem1-read32-le #x00004008)
        (mem1-read32-le #x00004004)
        (sys.gc::gc-read32 #x0000400C))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
