;;;; wii_lle_live_broadway_gqr_u16_s8_res_fpscr_starlet_ipc_batch251.lisp - Wii LLE Batch 251:
;;;; Live Dual-CPU Starlet ARM926EJ-S + Broadway PPC32 Quantized Load/Store
;;;; (GQR3 u16 scale=1 round-trip, GQR4 s8 scale=0 round-trip), Paired-Singles
;;;; Reciprocal Estimates (ps_res, ps_rsqrte), FPSCR Rounding Bit Toggle
;;;; (mtfsb1 31 / mtfsb0 31 / mffs / stfiwx), and Hollywood IPC Ping/ACK
;;;; Verification via starlet-step-dual.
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
;;;   +00h: ack_status  (A5A50251h LE from Starlet IRQ handler)
;;;   +04h: ipc_done    (00000001h LE from Broadway IRQ handler)
;;;   +08h: status_irq  (A5A50251h LE copied from ack_status by Broadway IRQ handler)
;;;   +0Ch: verify (BE) (600D0251h if all checks pass, DEAD0251h on failure)
;;;
;;; GQR, Estimate & FPSCR buffer (PA 00005000h, Broadway EA 80005000h):
;;;   Inputs (seeded BE):
;;;     +00h..+03h: q3_u16_in = (100, 400)     = 00640190
;;;     +04h..+05h: q4_s8_in  = (-10, 42)      = F6 2A
;;;     +08h..+0Fh: f_res_in  = (2.0f, 4.0f)   = 40000000 40800000
;;;     +10h..+17h: f_rsq_in  = (4.0f, 16.0f)  = 40800000 41800000
;;;   Outputs (stored by Broadway, BE):
;;;     +30h..+37h: GQR3 u16 scale=1 psq_l     = (50.0f, 200.0f) = 42480000 43480000
;;;     +38h..+3Bh: GQR3 u16 scale=1 psq_st    = (100, 400)      = 00640190
;;;     +40h..+47h: GQR4 s8 scale=0 psq_l      = (-10.0f, 42.0f) = C1200000 42280000
;;;     +48h..+49h: GQR4 s8 scale=0 psq_st     = (-10, 42)       = F6 2A
;;;     +50h..+57h: ps_res (2.0f, 4.0f)        = 3EFFF800 3E7FF800
;;;     +58h..+5Fh: ps_rsqrte (4.0f, 16.0f)    = 3EFFF400 3E7FF400
;;;     +60h..+63h: FPSCR after mtfsb1 31      = 00004001 (FPRF=+normal, RN=01 RZ)
;;;     +64h..+67h: FPSCR after mtfsb0 31      = 00004000 (FPRF=+normal, RN=00 RNE)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear shared MEM1 mailbox and GQR/PS/FPSCR buffer.
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00004000 (* i 4)) 0))
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00005000 (* i 4)) 0))

;; Seed quantized integer and float32 inputs in MEM1 (big-endian).
(write-ppc-words #x00005000
                 '(#x00640190             ; q3_u16_in = (100, 400)
                   #xF62A0000             ; q4_s8_in  = (-10, 42)
                   #x40000000 #x40800000  ; f_res_in  = (2.0f, 4.0f)
                   #x40800000 #x41800000)) ; f_rsq_in = (4.0f, 16.0f)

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
(starlet-sram-write32 #x088 #xE59F2020) ; 088: LDR R2, =A5A50251h (0B0h)
(starlet-sram-write32 #x08C #xE5882000) ; 08C: STR R2, [R8, #0x00] ; ack_status
(starlet-sram-write32 #x090 #xE58A8008) ; 090: STR R8, [R10, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x094 #xE3A04015) ; 094: MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x098 #xE58A400C) ; 098: STR R4, [R10, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x09C #xE3A04101) ; 09C: MOV R4, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x0A0 #xE58A4038) ; 0A0: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x0A4 #xE25EF004) ; 0A4: SUBS PC, LR, #4
(starlet-sram-write32 #x0A8 #xE1A00000) ; 0A8: NOP
(starlet-sram-write32 #x0AC #x0D800000) ; 0AC: LIT hw_base
(starlet-sram-write32 #x0B0 #xA5A50251) ; 0B0: LIT ack_status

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
    (lwbrx 12 11 8)                      ; ack_status (LE->BE) = A5A50251h
    (li 8 #x08) (stwbrx 12 11 8)         ; status_irq = A5A50251h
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
;;    Enables MSR.FP + MSR.EE + HID2.LSQE|HID2.PSE, configures GQR0/GQR3/GQR4,
;;    runs u16/s8 quantized load/store round-trips, ps_res/ps_rsqrte estimates,
;;    and mtfsb1/mffs/mtfsb0/stfiwx checks, then exchanges IPC ping/ACK with
;;    Starlet and verifies all results on-CPU.
(let ((prog
       '(;; Enable MSR.FP (0x2000) and MSR.EE (0x8000)
         (mfmsr 4) (ori 4 4 #xA000) (mtmsr 4)
         ;; Enable HID2.LSQE (0x80000000) | HID2.PSE (0x20000000) = 0xA0000000
         (lis 4 #xA000)
         (mtspr 920 4)
         ;; Configure GQR0 (SPR 912) = 0 (float32),
         ;; GQR3 (SPR 915) = 0x01050105 (u16, scale=1 -> load / 2.0, store * 2.0),
         ;; GQR4 (SPR 916) = 0x00060006 (s8, scale=0)
         (li 4 0)
         (mtspr 912 4)
         (lis 4 #x0105) (ori 4 4 #x0105)
         (mtspr 915 4)
         (lis 4 #x0006) (ori 4 4 #x0006)
         (mtspr 916 4)
         ;; r12 = buffer EA (80005000h)
         (lis 12 #x8000) (ori 12 12 #x5000)
         ;; GQR3 (u16, scale=1): load (100, 400) -> (50.0f, 200.0f), store back -> 00640190
         (psq_l 1 #x00 12 0 3)
         (psq_st 1 #x30 12 0 0)
         (psq_st 1 #x38 12 0 3)
         ;; GQR4 (s8, scale=0): load (-10, 42) -> (-10.0f, 42.0f), store back -> F62A
         (psq_l 2 #x04 12 0 4)
         (psq_st 2 #x40 12 0 0)
         (psq_st 2 #x48 12 0 4)
         ;; ps_res on (2.0f, 4.0f) -> (3EFFF800, 3E7FF800)
         (psq_l 3 #x08 12 0 0)
         (ps_res 4 3)
         (psq_st 4 #x50 12 0 0)
         ;; ps_rsqrte on (4.0f, 16.0f) -> (3EFFF400, 3E7FF400)
         (psq_l 5 #x10 12 0 0)
         (ps_rsqrte 6 5)
         (psq_st 6 #x58 12 0 0)
         ;; Toggle FPSCR bit 31 (RN bit 0 -> RZ): set, read back, clear, read back
         (mtfsb1 31)
         (mffs 7)
         (li 8 #x60)
         (stfiwx 7 12 8)
         (mtfsb0 31)
         (mffs 7)
         (li 8 #x64)
         (stfiwx 7 12 8)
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
         (lis 9 #xA5A5) (ori 9 9 #x0251)
         (cmpw 7 9) (bne fail)
         ;; Reload r12 (clobbered by 0x500 IRQ handler) and verify all outputs on-CPU
         (lis 12 #x8000) (ori 12 12 #x5000)
         (lwz 7 #x30 12) (lis 9 #x4248) (cmpw 7 9) (bne fail) ; GQR3 ld[0] = 50.0f
         (lwz 7 #x34 12) (lis 9 #x4348) (cmpw 7 9) (bne fail) ; GQR3 ld[1] = 200.0f
         (lwz 7 #x38 12) (lis 9 #x0064) (ori 9 9 #x0190) (cmpw 7 9) (bne fail) ; GQR3 raw u16
         (lwz 7 #x40 12) (lis 9 #xC120) (cmpw 7 9) (bne fail) ; GQR4 ld[0] = -10.0f
         (lwz 7 #x44 12) (lis 9 #x4228) (cmpw 7 9) (bne fail) ; GQR4 ld[1] = 42.0f
         (lhz 7 #x48 12) (li 9 0) (ori 9 9 #xF62A) (cmpw 7 9) (bne fail) ; GQR4 raw s8 (0x0000F62A)
         (lwz 7 #x50 12) (lis 9 #x3EFF) (ori 9 9 #xF800) (cmpw 7 9) (bne fail) ; ps_res[0]
         (lwz 7 #x54 12) (lis 9 #x3E7F) (ori 9 9 #xF800) (cmpw 7 9) (bne fail) ; ps_res[1]
         (lwz 7 #x58 12) (lis 9 #x3EFF) (ori 9 9 #xF400) (cmpw 7 9) (bne fail) ; ps_rsqrte[0]
         (lwz 7 #x5C 12) (lis 9 #x3E7F) (ori 9 9 #xF400) (cmpw 7 9) (bne fail) ; ps_rsqrte[1]
         (lwz 7 #x60 12) (li 9 #x4001) (cmpw 7 9) (bne fail)  ; FPSCR after mtfsb1 31
         (lwz 7 #x64 12) (li 9 #x4000) (cmpw 7 9) (bne fail)  ; FPSCR after mtfsb0 31
         (lis 9 #x600D) (ori 9 9 #x0251)
         (stw 9 #x0C 5)
         (b spin)
         fail
         (lis 9 #xDEAD) (ori 9 9 #x0251)
         (stw 9 #x0C 5)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway PC at 80010000h (held in reset until Starlet releases it).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 2048 4)

(format t "gqr3-u16: ld ~8,'0X:~8,'0X raw ~8,'0X~%"
        (sys.gc::gc-read32 #x00005030)
        (sys.gc::gc-read32 #x00005034)
        (sys.gc::gc-read32 #x00005038))
(format t "gqr4-s8: ld ~8,'0X:~8,'0X raw ~2,'0X~2,'0X~%"
        (sys.gc::gc-read32 #x00005040)
        (sys.gc::gc-read32 #x00005044)
        (sys.gc::gc-read8 #x00005048)
        (sys.gc::gc-read8 #x00005049))
(format t "ps-est: res ~8,'0X:~8,'0X rsqrte ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005050)
        (sys.gc::gc-read32 #x00005054)
        (sys.gc::gc-read32 #x00005058)
        (sys.gc::gc-read32 #x0000505C))
(format t "fpscr: set ~8,'0X clr ~8,'0X~%"
        (sys.gc::gc-read32 #x00005060)
        (sys.gc::gc-read32 #x00005064))
(format t "ipc: ack ~8,'0X irq ~8,'0X done ~D verify ~8,'0X~%"
        (mem1-read32-le #x00004000)
        (mem1-read32-le #x00004008)
        (mem1-read32-le #x00004004)
        (sys.gc::gc-read32 #x0000400C))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
