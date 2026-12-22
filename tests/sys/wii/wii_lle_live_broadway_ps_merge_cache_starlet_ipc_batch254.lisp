;;;; wii_lle_live_broadway_ps_merge_cache_starlet_ipc_batch254.lisp - Wii LLE Batch 254:
;;;; Live Dual-CPU Starlet ARM926EJ-S + Broadway PPC32 Paired-Single Merges
;;;; (ps_merge00, ps_merge01, ps_merge10, ps_merge11), Vector Sums (ps_sum0,
;;;; ps_sum1), Sign/Move Ops (ps_abs, ps_nabs, ps_neg, ps_mr), Cache Maintenance
;;;; & Barriers (dcbst, dcbf, dcbi, icbi, sync, isync), and Hollywood IPC Digest
;;;; XOR Reply (57494954h) Verification via starlet-step-dual.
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
;;;   +00h: ack_status  (A5A50254h LE from Starlet IRQ handler)
;;;   +04h: ipc_done    (00000001h LE from Broadway IRQ handler)
;;;   +08h: ipc_reply   (digest XOR 57494954h LE copied from HW_IPC_ARMMSG by Broadway IRQ handler)
;;;   +0Ch: verify (BE) (600D0254h if all checks pass, DEAD0254h on failure)
;;;
;;; PS / cache buffer (PA 00005000h, Broadway EA 80005000h):
;;;   Inputs (seeded BE):
;;;     +00h..+07h: f1 = (9.0f, -12.0f)  = 41100000 C1400000
;;;     +08h..+0Fh: f2 = (2.0f, 3.0f)    = 40000000 40400000
;;;     +10h..+17h: f3 = (-1.5f, 2.5f)   = BFC00000 40200000
;;;   Outputs (stored by Broadway, BE):
;;;     +40h..+47h: ps_merge00 f1, f2    = (9.0f, 2.0f)   = 41100000 40000000
;;;     +48h..+4Fh: ps_merge01 f1, f2    = (9.0f, 3.0f)   = 41100000 40400000
;;;     +50h..+57h: ps_merge10 f1, f2    = (-12.0f, 2.0f) = C1400000 40000000
;;;     +58h..+5Fh: ps_merge11 f1, f2    = (-12.0f, 3.0f) = C1400000 40400000
;;;     +60h..+67h: ps_sum0 f1, f3, f2   = (12.0f, 2.5f)  = 41400000 40200000
;;;     +68h..+6Fh: ps_sum1 f1, f3, f2   = (-1.5f, 12.0f) = BFC00000 41400000
;;;     +70h..+77h: ps_abs f3            = (1.5f, 2.5f)   = 3FC00000 40200000
;;;     +78h..+7Fh: ps_nabs f3           = (-1.5f, -2.5f) = BFC00000 C0200000
;;;     +80h..+87h: ps_neg f3            = (1.5f, -2.5f)  = 3FC00000 C0200000
;;;     +88h..+8Fh: ps_mr f3             = (-1.5f, 2.5f)  = BFC00000 40200000
;;;     +90h..+93h: cache dcbst/dcbf rd  = CAFE0254h
;;;     +94h..+97h: cache dcbi/icbi rd   = BEEF0254h
;;;     +98h..+9Bh: computed XOR digest  = 410F0254h
;;;     +A0h..+BFh: 32-byte scratch cache line for dcbst/dcbf/dcbi/icbi

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear shared MEM1 mailbox and PS/cache buffer.
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00004000 (* i 4)) 0))
(dotimes (i 48)
  (sys.gc::gc-write32 (+ #x00005000 (* i 4)) 0))

;; Seed paired-single float32 inputs in MEM1 (big-endian).
(write-ppc-words #x00005000
                 '(#x41100000 #xC1400000  ; f1 = (9.0f, -12.0f)
                   #x40000000 #x40400000  ; f2 = (2.0f, 3.0f)
                   #xBFC00000 #x40200000)) ; f3 = (-1.5f, 2.5f)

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
;; Reads digest from HW_IPC_PPCMSG, logs ack_status to mailbox, replies with (digest ^ 57494954h).
(starlet-sram-write32 #x080 #xE59FA02C) ; 080: LDR R10, =0D800000h (0B4h)
(starlet-sram-write32 #x084 #xE59A8000) ; 084: LDR R8, [R10, #0x00] ; HW_IPC_PPCMSG (digest)
(starlet-sram-write32 #x088 #xE59F9028) ; 088: LDR R9, =00004000h (0B8h)
(starlet-sram-write32 #x08C #xE59F2028) ; 08C: LDR R2, =A5A50254h (0BCh)
(starlet-sram-write32 #x090 #xE5892000) ; 090: STR R2, [R9, #0x00] ; ack_status
(starlet-sram-write32 #x094 #xE59F3024) ; 094: LDR R3, =57494954h (0C0h)
(starlet-sram-write32 #x098 #xE0282003) ; 098: EOR R2, R8, R3 ; reply = digest ^ 57494954h
(starlet-sram-write32 #x09C #xE58A2008) ; 09C: STR R2, [R10, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x0A0 #xE3A04015) ; 0A0: MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x0A4 #xE58A400C) ; 0A4: STR R4, [R10, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x0A8 #xE3A04101) ; 0A8: MOV R4, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x0AC #xE58A4038) ; 0AC: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x0B0 #xE25EF004) ; 0B0: SUBS PC, LR, #4
(starlet-sram-write32 #x0B4 #x0D800000) ; 0B4: LIT hw_base
(starlet-sram-write32 #x0B8 #x00004000) ; 0B8: LIT mailbox_pa
(starlet-sram-write32 #x0BC #xA5A50254) ; 0BC: LIT ack_status
(starlet-sram-write32 #x0C0 #x57494954) ; 0C0: LIT xor_key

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
    (lwz 12 #x08 10)                     ; HW_IPC_ARMMSG = reply (digest ^ 57494954h)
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
;;    Enables MSR.FP + MSR.EE + HID2.LSQE|HID2.PSE, configures GQR0 = 0 (float32),
;;    runs ps_merge00/01/10/11, ps_sum0/1, ps_abs/nabs/neg/mr, exercises
;;    dcbst/dcbf/dcbi/icbi/sync/isync on a MEM1 scratch line, sends XOR digest
;;    over Hollywood IPC, verifies Starlet's (digest ^ 57494954h) reply and all
;;    stored outputs on-CPU.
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
         ;; Load paired-single inputs f1, f2, f3
         (psq_l 1 #x00 12 0 0)           ; f1 = (9.0f, -12.0f)
         (psq_l 2 #x08 12 0 0)           ; f2 = (2.0f, 3.0f)
         (psq_l 3 #x10 12 0 0)           ; f3 = (-1.5f, 2.5f)
         ;; 1a. ps_merge00/01/10/11
         (ps_merge00 4 1 2)              ; (9.0f, 2.0f)
         (psq_st 4 #x40 12 0 0)
         (ps_merge01 5 1 2)              ; (9.0f, 3.0f)
         (psq_st 5 #x48 12 0 0)
         (ps_merge10 6 1 2)              ; (-12.0f, 2.0f)
         (psq_st 6 #x50 12 0 0)
         (ps_merge11 7 1 2)              ; (-12.0f, 3.0f)
         (psq_st 7 #x58 12 0 0)
         ;; 1b. ps_sum0 / ps_sum1 (operand order: frt fra frc frb)
         (ps_sum0 8 1 3 2)               ; (f1.0 + f2.1, f3.1) = (12.0f, 2.5f)
         (psq_st 8 #x60 12 0 0)
         (ps_sum1 9 1 3 2)               ; (f3.0, f1.0 + f2.1) = (-1.5f, 12.0f)
         (psq_st 9 #x68 12 0 0)
         ;; 1c. ps_abs / ps_nabs / ps_neg / ps_mr on mixed-sign f3 = (-1.5f, 2.5f)
         (ps_abs 10 3)                   ; (1.5f, 2.5f)
         (psq_st 10 #x70 12 0 0)
         (ps_nabs 11 3)                  ; (-1.5f, -2.5f)
         (psq_st 11 #x78 12 0 0)
         (ps_neg 12 3)                   ; (1.5f, -2.5f)
         (psq_st 12 #x80 12 0 0)
         (ps_mr 13 3)                    ; (-1.5f, 2.5f)
         (psq_st 13 #x88 12 0 0)
         ;; 2. Cache maintenance ops + barriers on scratch line 800050A0h
         (li 8 #xA0)
         (lis 4 #xCAFE) (ori 4 4 #x0254)
         (stw 4 #xA0 12)
         (dcbst 12 8)
         (sync)
         (lwz 7 #xA0 12)
         (dcbf 12 8)
         (sync)
         (lwz 7 #xA0 12)
         (stw 7 #x90 12)                 ; saved dcbst/dcbf readback = CAFE0254h
         (dcbi 12 8)
         (sync)
         (lis 4 #xBEEF) (ori 4 4 #x0254)
         (stw 4 #xA0 12)
         (dcbst 12 8)
         (sync)
         (lwz 7 #xA0 12)
         (stw 7 #x94 12)                 ; saved dcbi/reload readback = BEEF0254h
         (icbi 12 8)
         (isync)
         ;; 3. Compute deterministic XOR digest over +40h..+8Ch (20 words) + cache word (+94h)
         (li 6 0)
         (addi 4 12 #x40)
         (li 9 20)
         (mtctr 9)
         digest_loop
         (lwz 7 0 4)
         (xor 6 6 7)
         (addi 4 4 4)
         (bdnz digest_loop)
         (lwz 7 #x94 12)
         (xor 6 6 7)
         (stw 6 #x98 12)                 ; digest = 410F0254h
         ;; 4. Set up PI & Hollywood IPC interrupts and send digest to Starlet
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
         ;; Verify Starlet ACK and XOR reply (410F0254h ^ 57494954h = 16464B00h)
         (li 8 #x00) (lwbrx 7 5 8)
         (lis 9 #xA5A5) (ori 9 9 #x0254)
         (cmpw 7 9) (bne fail)
         (li 8 #x08) (lwbrx 7 5 8)
         (lis 9 #x1646) (ori 9 9 #x4B00)
         (cmpw 7 9) (bne fail)
         ;; Reload r12 (clobbered by 0x500 IRQ handler) and verify all outputs on-CPU
         (lis 12 #x8000) (ori 12 12 #x5000)
         (lwz 7 #x40 12) (lis 9 #x4110) (cmpw 7 9) (bne fail)
         (lwz 7 #x44 12) (lis 9 #x4000) (cmpw 7 9) (bne fail)
         (lwz 7 #x48 12) (lis 9 #x4110) (cmpw 7 9) (bne fail)
         (lwz 7 #x4C 12) (lis 9 #x4040) (cmpw 7 9) (bne fail)
         (lwz 7 #x50 12) (lis 9 #xC140) (cmpw 7 9) (bne fail)
         (lwz 7 #x54 12) (lis 9 #x4000) (cmpw 7 9) (bne fail)
         (lwz 7 #x58 12) (lis 9 #xC140) (cmpw 7 9) (bne fail)
         (lwz 7 #x5C 12) (lis 9 #x4040) (cmpw 7 9) (bne fail)
         (lwz 7 #x60 12) (lis 9 #x4140) (cmpw 7 9) (bne fail)
         (lwz 7 #x64 12) (lis 9 #x4020) (cmpw 7 9) (bne fail)
         (lwz 7 #x68 12) (lis 9 #xBFC0) (cmpw 7 9) (bne fail)
         (lwz 7 #x6C 12) (lis 9 #x4140) (cmpw 7 9) (bne fail)
         (lwz 7 #x70 12) (lis 9 #x3FC0) (cmpw 7 9) (bne fail)
         (lwz 7 #x74 12) (lis 9 #x4020) (cmpw 7 9) (bne fail)
         (lwz 7 #x78 12) (lis 9 #xBFC0) (cmpw 7 9) (bne fail)
         (lwz 7 #x7C 12) (lis 9 #xC020) (cmpw 7 9) (bne fail)
         (lwz 7 #x80 12) (lis 9 #x3FC0) (cmpw 7 9) (bne fail)
         (lwz 7 #x84 12) (lis 9 #xC020) (cmpw 7 9) (bne fail)
         (lwz 7 #x88 12) (lis 9 #xBFC0) (cmpw 7 9) (bne fail)
         (lwz 7 #x8C 12) (lis 9 #x4020) (cmpw 7 9) (bne fail)
         (lwz 7 #x90 12) (lis 9 #xCAFE) (ori 9 9 #x0254) (cmpw 7 9) (bne fail)
         (lwz 7 #x94 12) (lis 9 #xBEEF) (ori 9 9 #x0254) (cmpw 7 9) (bne fail)
         (lwz 7 #x98 12) (lis 9 #x410F) (ori 9 9 #x0254) (cmpw 7 9) (bne fail)
         (lis 9 #x600D) (ori 9 9 #x0254)
         (stw 9 #x0C 5)
         (b spin)
         fail
         (lis 9 #xDEAD) (ori 9 9 #x0254)
         (stw 9 #x0C 5)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway PC at 80010000h (held in reset until Starlet releases it).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 2048 4)

(format t "ps-merge00: ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005040)
        (sys.gc::gc-read32 #x00005044))
(format t "ps-merge01: ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005048)
        (sys.gc::gc-read32 #x0000504C))
(format t "ps-merge10: ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005050)
        (sys.gc::gc-read32 #x00005054))
(format t "ps-merge11: ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005058)
        (sys.gc::gc-read32 #x0000505C))
(format t "ps-sum0: ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005060)
        (sys.gc::gc-read32 #x00005064))
(format t "ps-sum1: ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005068)
        (sys.gc::gc-read32 #x0000506C))
(format t "ps-abs: ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005070)
        (sys.gc::gc-read32 #x00005074))
(format t "ps-nabs: ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005078)
        (sys.gc::gc-read32 #x0000507C))
(format t "ps-neg: ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005080)
        (sys.gc::gc-read32 #x00005084))
(format t "ps-mr: ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005088)
        (sys.gc::gc-read32 #x0000508C))
(format t "cache: flush ~8,'0X inv ~8,'0X digest ~8,'0X~%"
        (sys.gc::gc-read32 #x00005090)
        (sys.gc::gc-read32 #x00005094)
        (sys.gc::gc-read32 #x00005098))
(format t "ipc: ack ~8,'0X reply ~8,'0X done ~D verify ~8,'0X~%"
        (mem1-read32-le #x00004000)
        (mem1-read32-le #x00004008)
        (mem1-read32-le #x00004004)
        (sys.gc::gc-read32 #x0000400C))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
