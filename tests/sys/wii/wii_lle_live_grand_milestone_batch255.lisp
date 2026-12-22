;;;; wii_lle_live_grand_milestone_batch255.lisp - Wii LLE Grand Milestone Batch 255:
;;;; Unified Live Dual-CPU Starlet ARM926EJ-S + Broadway PPC32 End-to-End Suite
;;;; combining Batches 251-254:
;;;;   - Batch 251: GQR3 (u16, scale=1) & GQR4 (s8, scale=0) quantized load/store,
;;;;                ps_res/ps_rsqrte Gekko lookup estimates, FPSCR mtfsb1/mffs/mtfsb0/stfiwx
;;;;   - Batch 252: psq_l W=1 single-lane, psq_lu/psq_stu update-form, psq_lx/psq_stx
;;;;                indexed-form, scalar double-precision fsel/fres/frsqrte
;;;;   - Batch 253: ps_div, ps_madds0, ps_madds1, ps_cmpo0/1, CR logic ops + mcrf
;;;;   - Batch 254: ps_merge00..11, ps_sum0/1, ps_abs/nabs/neg/mr, cache maintenance
;;;;                (dcbst/dcbf/dcbi/icbi/sync/isync) on 32-byte aligned MEM1 line,
;;;;                full 60-word XOR digest sent over Hollywood IPC to Starlet,
;;;;                Starlet XOR reply (digest ^ 57494955h) verified on-CPU.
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
;;;   +00h: ack_status  (A5A50255h LE from Starlet IRQ handler)
;;;   +04h: ipc_done    (00000001h LE from Broadway IRQ handler)
;;;   +08h: ipc_reply   (digest XOR 57494955h LE copied from HW_IPC_ARMMSG by Broadway IRQ handler)
;;;   +0Ch: verify (BE) (600D0255h if all checks pass, DEAD0255h on failure)
;;;
;;; Inputs buffer (PA 00005000h, Broadway EA 80005000h, BE):
;;;   +00h:       q3_u16_in = (100, 400)         = 00640190
;;;   +04h:       q4_s8_in  = (-10, 42)          = F62A0000
;;;   +08h..+0Fh: f_res_in  = (2.0f, 4.0f)       = 40000000 40800000
;;;   +10h..+17h: f_rsq_in  = (4.0f, 16.0f)      = 40800000 41800000
;;;   +18h..+1Fh: w1_in     = 7.5f, guard        = 40F00000 DEADCAFE
;;;   +20h..+27h: upd_in    = (3.25f, -4.5f)     = 40500000 C0900000
;;;   +28h..+2Fh: idx_in    = (9.0f, 12.5f)      = 41100000 41480000
;;;   +30h..+37h: d_two     = 2.0                = 40000000 00000000
;;;   +38h..+3Fh: d_four    = 4.0                = 40100000 00000000
;;;   +40h..+47h: d_neg     = -1.5               = BFF80000 00000000
;;;   +48h..+4Fh: d_a       = 11.25              = 40268000 00000000
;;;   +50h..+57h: d_b       = -22.5              = C0368000 00000000
;;;   +58h..+5Fh: f1        = (9.0f, -12.0f)     = 41100000 C1400000
;;;   +60h..+67h: f2        = (2.0f, 3.0f)       = 40000000 40400000
;;;   +68h..+6Fh: f3_253    = (1.5f, -2.5f)      = 3FC00000 C0200000
;;;   +70h..+77h: f3_254    = (-1.5f, 2.5f)      = BFC00000 40200000
;;;
;;; Outputs buffer (PA 00005100h, Broadway EA 80005100h, BE):
;;;   +00h..+07h: gqr3-u16 ld                    = 42480000 43480000
;;;   +08h..+0Bh: gqr3-u16 raw                   = 00640190
;;;   +10h..+17h: gqr4-s8 ld                     = C1200000 42280000
;;;   +18h..+19h: gqr4-s8 raw                    = F62A (word F62A0000)
;;;   +20h..+27h: ps_res                         = 3EFFF800 3E7FF800
;;;   +28h..+2Fh: ps_rsqrte                      = 3EFFF400 3E7FF400
;;;   +30h..+37h: fpscr set / clr                = 00004001 00004000
;;;   +38h..+3Fh: psq_l W=1                      = 40F00000 3F800000
;;;   +40h..+47h: psq_stu pair                   = 40500000 C0900000
;;;   +48h..+4Fh: psq_lu r14 / psq_stu r14       = 80005020 80005140
;;;   +50h..+57h: psq_lx/psq_stx pair            = 41100000 41480000
;;;   +58h..+67h: fsel(+) / fsel(-)              = 4026800000000000 / C036800000000000
;;;   +68h..+77h: fres(2.0) / frsqrte(4.0)       = 3FDFFF0000000000 / 3FDFFE8000000000
;;;   +78h..+7Fh: ps_div                         = 40900000 C0800000
;;;   +80h..+87h: ps_madds0                      = 41780000 C1700000
;;;   +88h..+8Fh: ps_madds1                      = C1A40000 42040000
;;;   +90h..+97h: ps_cmpo CR / cr_ops CR         = 48000000 A55BA000
;;;   +98h..+B7h: ps_merge00..11
;;;   +B8h..+C7h: ps_sum0 / ps_sum1              = 41400000 40200000 / BFC00000 41400000
;;;   +C8h..+E7h: ps_abs / ps_nabs / ps_neg / ps_mr
;;;   +E8h..+EFh: cache flush / inv readback     = CAFE0255 BEEF0255
;;;   +F0h..+F3h: XOR digest over +00h..+EFh     = EEACA171 (60 words)
;;;   PA 00005200h (EA 80005200h): 32-byte aligned scratch cache line

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear shared MEM1 mailbox, inputs (5000h), outputs (5100h), and cache scratch line (5200h).
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00004000 (* i 4)) 0))
(dotimes (i 40)
  (sys.gc::gc-write32 (+ #x00005000 (* i 4)) 0))
(dotimes (i 64)
  (sys.gc::gc-write32 (+ #x00005100 (* i 4)) 0))
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00005200 (* i 4)) 0))

;; Seed all Batch 251-254 inputs in MEM1 (big-endian).
(write-ppc-words #x00005000
                 '(#x00640190             ; +00: q3_u16_in = (100, 400)
                   #xF62A0000             ; +04: q4_s8_in  = (-10, 42)
                   #x40000000 #x40800000  ; +08: f_res_in  = (2.0f, 4.0f)
                   #x40800000 #x41800000  ; +10: f_rsq_in  = (4.0f, 16.0f)
                   #x40F00000 #xDEADCAFE  ; +18: w1_in     = 7.5f, guard
                   #x40500000 #xC0900000  ; +20: upd_in    = (3.25f, -4.5f)
                   #x41100000 #x41480000  ; +28: idx_in    = (9.0f, 12.5f)
                   #x40000000 #x00000000  ; +30: d_two     = 2.0
                   #x40100000 #x00000000  ; +38: d_four    = 4.0
                   #xBFF80000 #x00000000  ; +40: d_neg     = -1.5
                   #x40268000 #x00000000  ; +48: d_a       = 11.25
                   #xC0368000 #x00000000  ; +50: d_b       = -22.5
                   #x41100000 #xC1400000  ; +58: f1        = (9.0f, -12.0f)
                   #x40000000 #x40400000  ; +60: f2        = (2.0f, 3.0f)
                   #x3FC00000 #xC0200000  ; +68: f3_253    = (1.5f, -2.5f)
                   #xBFC00000 #x40200000)) ; +70: f3_254   = (-1.5f, 2.5f)

;; Clear pending Starlet/PI IRQs and hold Broadway in reset until Starlet enables IPC.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)

;; 1. Starlet SRAM vectors (000h..01Ch), straight-line IRQ handler (080h..0C0h), main (200h..244h).
(starlet-sram-write32 #x000 #xEA00007E) ; 000: Reset -> main (200h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; 004: UND -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; 008: SVC -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; 00C: PABT -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; 010: DABT -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; 014: rsvd -> B .
(starlet-sram-write32 #x018 #xEA000018) ; 018: IRQ -> irq (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; 01C: FIQ -> B .

;; IRQ handler (080h): straight-line, NO BL so LR_irq is never clobbered.
;; Reads digest from HW_IPC_PPCMSG, logs ack_status to mailbox, replies with (digest ^ 57494955h).
(starlet-sram-write32 #x080 #xE59FA02C) ; 080: LDR R10, =0D800000h (0B4h)
(starlet-sram-write32 #x084 #xE59A8000) ; 084: LDR R8, [R10, #0x00] ; HW_IPC_PPCMSG (digest)
(starlet-sram-write32 #x088 #xE59F9028) ; 088: LDR R9, =00004000h (0B8h)
(starlet-sram-write32 #x08C #xE59F2028) ; 08C: LDR R2, =A5A50255h (0BCh)
(starlet-sram-write32 #x090 #xE5892000) ; 090: STR R2, [R9, #0x00] ; ack_status
(starlet-sram-write32 #x094 #xE59F3024) ; 094: LDR R3, =57494955h (0C0h)
(starlet-sram-write32 #x098 #xE0282003) ; 098: EOR R2, R8, R3 ; reply = digest ^ 57494955h
(starlet-sram-write32 #x09C #xE58A2008) ; 09C: STR R2, [R10, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x0A0 #xE3A04015) ; 0A0: MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x0A4 #xE58A400C) ; 0A4: STR R4, [R10, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x0A8 #xE3A04101) ; 0A8: MOV R4, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x0AC #xE58A4038) ; 0AC: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x0B0 #xE25EF004) ; 0B0: SUBS PC, LR, #4
(starlet-sram-write32 #x0B4 #x0D800000) ; 0B4: LIT hw_base
(starlet-sram-write32 #x0B8 #x00004000) ; 0B8: LIT mailbox_pa
(starlet-sram-write32 #x0BC #xA5A50255) ; 0BC: LIT ack_status
(starlet-sram-write32 #x0C0 #x57494955) ; 0C0: LIT xor_key

;; Main entry (200h..244h): disable Boot0, enable IPC IRQ, release Broadway, unmask IRQ, WFI.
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
;;    Uses physical PA #x4000 (NOT #x80004000); clobbers r8..r12.
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 12 #x08 10)                     ; HW_IPC_ARMMSG = reply (digest ^ 57494955h)
    (li 11 #x4000)                       ; mailbox physical PA (00004000h, MSR[DR]=0)
    (li 8 #x08) (stwbrx 12 11 8)         ; ipc_reply (LE)
    (li 9 1)
    (li 8 #x04) (stwbrx 9 11 8)          ; ipc_done = 1 (LE)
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
       '(;; Enable MSR.FP (0x2000) and MSR.EE (0x8000)
         (mfmsr 4) (ori 4 4 #xA000) (mtmsr 4)
         ;; Enable HID2.LSQE (0x80000000) | HID2.PSE (0x20000000) = 0xA0000000
         (lis 4 #xA000)
         (mtspr 920 4)
         ;; Configure GQR0 (SPR 912) = 0 (float32),
         ;; GQR3 (SPR 915) = 0x01050105 (u16, scale=1),
         ;; GQR4 (SPR 916) = 0x00060006 (s8, scale=0)
         (li 4 0)
         (mtspr 912 4)
         (lis 4 #x0105) (ori 4 4 #x0105)
         (mtspr 915 4)
         (lis 4 #x0006) (ori 4 4 #x0006)
         (mtspr 916 4)
         ;; r12 = inputs EA (80005000h), r13 = outputs EA (80005100h)
         (lis 12 #x8000) (ori 12 12 #x5000)
         (lis 13 #x8000) (ori 13 13 #x5100)

         ;; === Group 1 (Batch 251): GQR3 u16, GQR4 s8, ps_res, ps_rsqrte, FPSCR ===
         (psq_l 1 #x00 12 0 3)           ; u16 (100,400) -> (50.0f, 200.0f)
         (psq_st 1 #x00 13 0 0)
         (psq_st 1 #x08 13 0 3)          ; raw -> 00640190
         (psq_l 2 #x04 12 0 4)           ; s8 (-10,42) -> (-10.0f, 42.0f)
         (psq_st 2 #x10 13 0 0)
         (psq_st 2 #x18 13 0 4)          ; raw -> F62A (bytes +18h..+19h)
         (psq_l 3 #x08 12 0 0)           ; (2.0f, 4.0f)
         (ps_res 4 3)                    ; (3EFFF800, 3E7FF800)
         (psq_st 4 #x20 13 0 0)
         (psq_l 5 #x10 12 0 0)           ; (4.0f, 16.0f)
         (ps_rsqrte 6 5)                 ; (3EFFF400, 3E7FF400)
         (psq_st 6 #x28 13 0 0)
         (mtfsb1 31)
         (mffs 7)
         (li 8 #x30)
         (stfiwx 7 13 8)                 ; 00004001
         (mtfsb0 31)
         (mffs 7)
         (li 8 #x34)
         (stfiwx 7 13 8)                 ; 00004000

         ;; === Group 2 (Batch 252): psq_l W=1, psq_lu/stu, psq_lx/stx, fsel/fres/frsqrte ===
         (psq_l 1 #x18 12 1 0)           ; W=1: (7.5f, 1.0f)
         (psq_st 1 #x38 13 0 0)
         (lis 14 #x8000) (ori 14 14 #x5018)
         (psq_lu 2 #x08 14 0 0)          ; EA = 80005020h, r14 -> 80005020h
         (stw 14 #x48 13)
         (lis 14 #x8000) (ori 14 14 #x5138)
         (psq_stu 2 #x08 14 0 0)         ; EA = 80005140h, r14 -> 80005140h
         (stw 14 #x4C 13)
         (li 15 #x28)
         (psq_lx 3 12 15 0 0)            ; EA = 80005028h
         (li 15 #x50)
         (psq_stx 3 13 15 0 0)           ; EA = 80005150h
         (lfd 10 #x30 12)                ; 2.0
         (lfd 15 #x40 12)                ; -1.5
         (lfd 11 #x48 12)                ; 11.25
         (lfd 12 #x50 12)                ; -22.5
         (fsel 13 10 11 12)              ; 11.25
         (stfd 13 #x58 13)
         (fsel 14 15 11 12)              ; -22.5
         (stfd 14 #x60 13)
         (fres 16 10)                    ; 3FDFFF0000000000
         (stfd 16 #x68 13)
         (lfd 17 #x38 12)                ; 4.0
         (frsqrte 18 17)                 ; 3FDFFE8000000000
         (stfd 18 #x70 13)

         ;; === Group 3 (Batch 253): ps_div, ps_madds0/1, ps_cmpo0/1, CR logic ops ===
         (psq_l 1 #x58 12 0 0)           ; f1 = (9.0f, -12.0f)
         (psq_l 2 #x60 12 0 0)           ; f2 = (2.0f, 3.0f)
         (psq_l 3 #x68 12 0 0)           ; f3_253 = (1.5f, -2.5f)
         (ps_div 4 1 2)                  ; (4.5f, -4.0f)
         (psq_st 4 #x78 13 0 0)
         (ps_madds0 5 1 3 2)             ; (15.5f, -15.0f)
         (psq_st 5 #x80 13 0 0)
         (ps_madds1 6 1 3 2)             ; (-20.5f, 33.0f)
         (psq_st 6 #x88 13 0 0)
         (li 4 0)
         (mtcrf #xFF 4)
         (ps_cmpo0 0 1 2)
         (ps_cmpo1 1 1 2)
         (mfcr 4)
         (stw 4 #x90 13)                 ; 48000000h
         (lis 4 #xA500)
         (mtcrf #xFF 4)
         (crand  8 0 4)
         (cror   9 0 4)
         (crxor  10 0 5)
         (crnand 11 0 4)
         (crnor  12 1 6)
         (creqv  13 0 6)
         (crand  14 2 5)
         (crxor  15 0 4)
         (mcrf   4 0)
         (mfcr 4)
         (stw 4 #x94 13)                 ; A55BA000h

         ;; === Group 4 (Batch 254): ps_merge00..11, ps_sum0/1, ps_abs/nabs/neg/mr ===
         (psq_l 3 #x70 12 0 0)           ; f3_254 = (-1.5f, 2.5f)
         (ps_merge00 4 1 2)              ; (9.0f, 2.0f)
         (psq_st 4 #x98 13 0 0)
         (ps_merge01 5 1 2)              ; (9.0f, 3.0f)
         (psq_st 5 #xA0 13 0 0)
         (ps_merge10 6 1 2)              ; (-12.0f, 2.0f)
         (psq_st 6 #xA8 13 0 0)
         (ps_merge11 7 1 2)              ; (-12.0f, 3.0f)
         (psq_st 7 #xB0 13 0 0)
         (ps_sum0 8 1 3 2)               ; (12.0f, 2.5f)
         (psq_st 8 #xB8 13 0 0)
         (ps_sum1 9 1 3 2)               ; (-1.5f, 12.0f)
         (psq_st 9 #xC0 13 0 0)
         (ps_abs 10 3)                   ; (1.5f, 2.5f)
         (psq_st 10 #xC8 13 0 0)
         (ps_nabs 11 3)                  ; (-1.5f, -2.5f)
         (psq_st 11 #xD0 13 0 0)
         (ps_neg 12 3)                   ; (1.5f, -2.5f)
         (psq_st 12 #xD8 13 0 0)
         (ps_mr 13 3)                    ; (-1.5f, 2.5f)
         (psq_st 13 #xE0 13 0 0)

         ;; === Cache maintenance ops + barriers on 32-byte aligned line 80005200h ===
         (lis 14 #x8000) (ori 14 14 #x5200)
         (li 8 0)
         (lis 4 #xCAFE) (ori 4 4 #x0255)
         (stw 4 0 14)
         (dcbst 14 8)
         (sync)
         (lwz 7 0 14)
         (dcbf 14 8)
         (sync)
         (lwz 7 0 14)
         (stw 7 #xE8 13)                 ; CAFE0255h
         (dcbi 14 8)
         (sync)
         (lis 4 #xBEEF) (ori 4 4 #x0255)
         (stw 4 0 14)
         (dcbst 14 8)
         (sync)
         (lwz 7 0 14)
         (stw 7 #xEC 13)                 ; BEEF0255h
         (icbi 14 8)
         (isync)

         ;; === Compute XOR digest over all 60 output words (80005100h..800051EFh) ===
         (li 6 0)
         (mr 4 13)
         (li 9 60)
         (mtctr 9)
         digest_loop
         (lwz 7 0 4)
         (xor 6 6 7)
         (addi 4 4 4)
         (bdnz digest_loop)
         (stw 6 #xF0 13)                 ; digest = EEACA171h

         ;; === Hollywood IPC handshake with Starlet ===
         (lis 3 #xCC00) (ori 3 3 #x3000)
         (li 4 -1) (stw 4 0 3)            ; clear PI_INTSR
         (li 4 #x4000) (stw 4 4 3)        ; PI_INTMR = +int-acr+
         (lis 3 #xCD00)
         (lis 4 #x4000) (stw 4 #x34 3)    ; HW_PPCIRQMASK = +hw-irq-ipc+
         (lis 5 #x8000) (ori 5 5 #x4000)  ; r5 = IPC mailbox EA (80004000h)
         (stw 6 0 3)                      ; HW_IPC_PPCMSG = digest
         (li 6 #x11) (stw 6 4 3)          ; HW_IPC_PPCCTRL = IY1|X1
         wait_ipc
         (li 8 #x04) (lwbrx 7 5 8)
         (cmpwi 7 0)
         (beq wait_ipc)

         ;; Verify Starlet ACK (A5A50255h) and XOR reply (EEACA171h ^ 57494955h = B9E5E824h)
         (li 8 #x00) (lwbrx 7 5 8)
         (lis 9 #xA5A5) (ori 9 9 #x0255)
         (cmpw 7 9) (bne fail)
         (li 8 #x08) (lwbrx 7 5 8)
         (lis 9 #xB9E5) (ori 9 9 #xE824)
         (cmpw 7 9) (bne fail)

         ;; Reload r12/r13 (0x500 IRQ handler clobbers r8..r12) and verify all outputs on-CPU
         (lis 12 #x8000) (ori 12 12 #x5000)
         (lis 13 #x8000) (ori 13 13 #x5100)
         ;; Group 1
         (lwz 7 #x00 13) (lis 9 #x4248) (cmpw 7 9) (bne fail)
         (lwz 7 #x04 13) (lis 9 #x4348) (cmpw 7 9) (bne fail)
         (lwz 7 #x08 13) (lis 9 #x0064) (ori 9 9 #x0190) (cmpw 7 9) (bne fail)
         (lwz 7 #x10 13) (lis 9 #xC120) (cmpw 7 9) (bne fail)
         (lwz 7 #x14 13) (lis 9 #x4228) (cmpw 7 9) (bne fail)
         (lhz 7 #x18 13) (li 9 0) (ori 9 9 #xF62A) (cmpw 7 9) (bne fail)
         (lwz 7 #x20 13) (lis 9 #x3EFF) (ori 9 9 #xF800) (cmpw 7 9) (bne fail)
         (lwz 7 #x24 13) (lis 9 #x3E7F) (ori 9 9 #xF800) (cmpw 7 9) (bne fail)
         (lwz 7 #x28 13) (lis 9 #x3EFF) (ori 9 9 #xF400) (cmpw 7 9) (bne fail)
         (lwz 7 #x2C 13) (lis 9 #x3E7F) (ori 9 9 #xF400) (cmpw 7 9) (bne fail)
         (lwz 7 #x30 13) (li 9 #x4001) (cmpw 7 9) (bne fail)
         (lwz 7 #x34 13) (li 9 #x4000) (cmpw 7 9) (bne fail)
         ;; Group 2
         (lwz 7 #x38 13) (lis 9 #x40F0) (cmpw 7 9) (bne fail)
         (lwz 7 #x3C 13) (lis 9 #x3F80) (cmpw 7 9) (bne fail)
         (lwz 7 #x40 13) (lis 9 #x4050) (cmpw 7 9) (bne fail)
         (lwz 7 #x44 13) (lis 9 #xC090) (cmpw 7 9) (bne fail)
         (lwz 7 #x48 13) (lis 9 #x8000) (ori 9 9 #x5020) (cmpw 7 9) (bne fail)
         (lwz 7 #x4C 13) (lis 9 #x8000) (ori 9 9 #x5140) (cmpw 7 9) (bne fail)
         (lwz 7 #x50 13) (lis 9 #x4110) (cmpw 7 9) (bne fail)
         (lwz 7 #x54 13) (lis 9 #x4148) (cmpw 7 9) (bne fail)
         (lwz 7 #x58 13) (lis 9 #x4026) (ori 9 9 #x8000) (cmpw 7 9) (bne fail)
         (lwz 7 #x5C 13) (cmpwi 7 0) (bne fail)
         (lwz 7 #x60 13) (lis 9 #xC036) (ori 9 9 #x8000) (cmpw 7 9) (bne fail)
         (lwz 7 #x64 13) (cmpwi 7 0) (bne fail)
         (lwz 7 #x68 13) (lis 9 #x3FDF) (ori 9 9 #xFF00) (cmpw 7 9) (bne fail)
         (lwz 7 #x6C 13) (cmpwi 7 0) (bne fail)
         (lwz 7 #x70 13) (lis 9 #x3FDF) (ori 9 9 #xFE80) (cmpw 7 9) (bne fail)
         (lwz 7 #x74 13) (cmpwi 7 0) (bne fail)
         ;; Group 3
         (lwz 7 #x78 13) (lis 9 #x4090) (cmpw 7 9) (bne fail)
         (lwz 7 #x7C 13) (lis 9 #xC080) (cmpw 7 9) (bne fail)
         (lwz 7 #x80 13) (lis 9 #x4178) (cmpw 7 9) (bne fail)
         (lwz 7 #x84 13) (lis 9 #xC170) (cmpw 7 9) (bne fail)
         (lwz 7 #x88 13) (lis 9 #xC1A4) (cmpw 7 9) (bne fail)
         (lwz 7 #x8C 13) (lis 9 #x4204) (cmpw 7 9) (bne fail)
         (lwz 7 #x90 13) (lis 9 #x4800) (cmpw 7 9) (bne fail)
         (lwz 7 #x94 13) (lis 9 #xA55B) (ori 9 9 #xA000) (cmpw 7 9) (bne fail)
         ;; Group 4 + cache + digest
         (lwz 7 #x98 13) (lis 9 #x4110) (cmpw 7 9) (bne fail)
         (lwz 7 #x9C 13) (lis 9 #x4000) (cmpw 7 9) (bne fail)
         (lwz 7 #xA0 13) (lis 9 #x4110) (cmpw 7 9) (bne fail)
         (lwz 7 #xA4 13) (lis 9 #x4040) (cmpw 7 9) (bne fail)
         (lwz 7 #xA8 13) (lis 9 #xC140) (cmpw 7 9) (bne fail)
         (lwz 7 #xAC 13) (lis 9 #x4000) (cmpw 7 9) (bne fail)
         (lwz 7 #xB0 13) (lis 9 #xC140) (cmpw 7 9) (bne fail)
         (lwz 7 #xB4 13) (lis 9 #x4040) (cmpw 7 9) (bne fail)
         (lwz 7 #xB8 13) (lis 9 #x4140) (cmpw 7 9) (bne fail)
         (lwz 7 #xBC 13) (lis 9 #x4020) (cmpw 7 9) (bne fail)
         (lwz 7 #xC0 13) (lis 9 #xBFC0) (cmpw 7 9) (bne fail)
         (lwz 7 #xC4 13) (lis 9 #x4140) (cmpw 7 9) (bne fail)
         (lwz 7 #xC8 13) (lis 9 #x3FC0) (cmpw 7 9) (bne fail)
         (lwz 7 #xCC 13) (lis 9 #x4020) (cmpw 7 9) (bne fail)
         (lwz 7 #xD0 13) (lis 9 #xBFC0) (cmpw 7 9) (bne fail)
         (lwz 7 #xD4 13) (lis 9 #xC020) (cmpw 7 9) (bne fail)
         (lwz 7 #xD8 13) (lis 9 #x3FC0) (cmpw 7 9) (bne fail)
         (lwz 7 #xDC 13) (lis 9 #xC020) (cmpw 7 9) (bne fail)
         (lwz 7 #xE0 13) (lis 9 #xBFC0) (cmpw 7 9) (bne fail)
         (lwz 7 #xE4 13) (lis 9 #x4020) (cmpw 7 9) (bne fail)
         (lwz 7 #xE8 13) (lis 9 #xCAFE) (ori 9 9 #x0255) (cmpw 7 9) (bne fail)
         (lwz 7 #xEC 13) (lis 9 #xBEEF) (ori 9 9 #x0255) (cmpw 7 9) (bne fail)
         (lwz 7 #xF0 13) (lis 9 #xEEAC) (ori 9 9 #xA171) (cmpw 7 9) (bne fail)

         (lis 9 #x600D) (ori 9 9 #x0255)
         (stw 9 #x0C 5)
         (b spin)
         fail
         (lis 9 #xDEAD) (ori 9 9 #x0255)
         (stw 9 #x0C 5)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway PC at 80010000h (held in reset until Starlet releases it).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 4096 4)

(format t "gqr3-u16: ld ~8,'0X:~8,'0X raw ~8,'0X~%"
        (sys.gc::gc-read32 #x00005100)
        (sys.gc::gc-read32 #x00005104)
        (sys.gc::gc-read32 #x00005108))
(format t "gqr4-s8: ld ~8,'0X:~8,'0X raw ~2,'0X~2,'0X~%"
        (sys.gc::gc-read32 #x00005110)
        (sys.gc::gc-read32 #x00005114)
        (sys.gc::gc-read8 #x00005118)
        (sys.gc::gc-read8 #x00005119))
(format t "ps-est: res ~8,'0X:~8,'0X rsqrte ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005120)
        (sys.gc::gc-read32 #x00005124)
        (sys.gc::gc-read32 #x00005128)
        (sys.gc::gc-read32 #x0000512C))
(format t "fpscr: set ~8,'0X clr ~8,'0X~%"
        (sys.gc::gc-read32 #x00005130)
        (sys.gc::gc-read32 #x00005134))
(format t "psq-w1: ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005138)
        (sys.gc::gc-read32 #x0000513C))
(format t "psq-upd: ~8,'0X:~8,'0X r14lu ~8,'0X r14stu ~8,'0X~%"
        (sys.gc::gc-read32 #x00005140)
        (sys.gc::gc-read32 #x00005144)
        (sys.gc::gc-read32 #x00005148)
        (sys.gc::gc-read32 #x0000514C))
(format t "psq-idx: ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005150)
        (sys.gc::gc-read32 #x00005154))
(format t "fpu: fsel+ ~8,'0X~8,'0X fsel- ~8,'0X~8,'0X fres ~8,'0X~8,'0X rsqrte ~8,'0X~8,'0X~%"
        (sys.gc::gc-read32 #x00005158) (sys.gc::gc-read32 #x0000515C)
        (sys.gc::gc-read32 #x00005160) (sys.gc::gc-read32 #x00005164)
        (sys.gc::gc-read32 #x00005168) (sys.gc::gc-read32 #x0000516C)
        (sys.gc::gc-read32 #x00005170) (sys.gc::gc-read32 #x00005174))
(format t "ps-div: ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005178)
        (sys.gc::gc-read32 #x0000517C))
(format t "ps-madds0: ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005180)
        (sys.gc::gc-read32 #x00005184))
(format t "ps-madds1: ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005188)
        (sys.gc::gc-read32 #x0000518C))
(format t "ps-cmpo: cr ~8,'0X~%"
        (sys.gc::gc-read32 #x00005190))
(format t "cr-ops: cr ~8,'0X~%"
        (sys.gc::gc-read32 #x00005194))
(format t "ps-merge00: ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005198)
        (sys.gc::gc-read32 #x0000519C))
(format t "ps-merge01: ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x000051A0)
        (sys.gc::gc-read32 #x000051A4))
(format t "ps-merge10: ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x000051A8)
        (sys.gc::gc-read32 #x000051AC))
(format t "ps-merge11: ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x000051B0)
        (sys.gc::gc-read32 #x000051B4))
(format t "ps-sum0: ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x000051B8)
        (sys.gc::gc-read32 #x000051BC))
(format t "ps-sum1: ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x000051C0)
        (sys.gc::gc-read32 #x000051C4))
(format t "ps-abs: ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x000051C8)
        (sys.gc::gc-read32 #x000051CC))
(format t "ps-nabs: ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x000051D0)
        (sys.gc::gc-read32 #x000051D4))
(format t "ps-neg: ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x000051D8)
        (sys.gc::gc-read32 #x000051DC))
(format t "ps-mr: ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x000051E0)
        (sys.gc::gc-read32 #x000051E4))
(format t "cache: flush ~8,'0X inv ~8,'0X digest ~8,'0X~%"
        (sys.gc::gc-read32 #x000051E8)
        (sys.gc::gc-read32 #x000051EC)
        (sys.gc::gc-read32 #x000051F0))
(format t "ipc: ack ~8,'0X reply ~8,'0X done ~D verify ~8,'0X~%"
        (mem1-read32-le #x00004000)
        (mem1-read32-le #x00004008)
        (mem1-read32-le #x00004004)
        (sys.gc::gc-read32 #x0000400C))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
