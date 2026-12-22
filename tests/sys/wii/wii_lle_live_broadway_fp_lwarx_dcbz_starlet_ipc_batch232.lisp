;;;; wii_lle_live_broadway_fp_lwarx_dcbz_starlet_ipc_batch232.lisp - Wii LLE Batch 232:
;;;; Live Dual-CPU Starlet ARM926EJ-S + Broadway PPC32 Double-Precision IEEE-754
;;;; Floating-Point Suite (lfd, fadd, fmul, fmadd, fsub, stfd, stfs, fctiwz,
;;;; stfiwx, fcmpu, mfcr), Cache-Line Zero (dcbz), Atomic Reservation
;;;; (lwarx / stwcx.), and Hollywood IPC Ping/ACK Verification via starlet-step-dual.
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
;;;   +00h: ack_status  (A5A50232h LE from Starlet IRQ handler)
;;;   +04h: ipc_done    (00000001h LE from Broadway IRQ handler)
;;;   +08h: status_irq  (A5A50232h LE copied from ack_status by Broadway IRQ handler)
;;;   +0Ch: verify (BE) (600D0232h if all checks pass, DEAD0232h on failure)
;;;
;;; Double-Precision FP buffer (PA 00005000h, Broadway EA 80005000h):
;;;   Inputs (seeded BE):
;;;     +00h..+07h: f1 = 3.5   = 400C0000 00000000
;;;     +08h..+0Fh: f2 = -2.25 = C0020000 00000000
;;;     +10h..+17h: f3 = 10.0  = 40240000 00000000
;;;   Outputs (stored by Broadway, BE):
;;;     +20h..+27h: fadd f1, f2       = 1.25   = 3FF40000 00000000
;;;     +28h..+2Fh: fmul f1, f2       = -7.875 = C01F8000 00000000
;;;     +30h..+37h: fmadd f1, f2, f3  = 2.125  = 40010000 00000000
;;;     +38h..+3Fh: fsub f1, f2       = 5.75   = 40170000 00000000
;;;     +40h..+43h: stfs fmadd        = 2.125f = 40080000
;;;     +44h..+47h: fctiwz fmul       = -7     = FFFFFFF9 (stored via stfiwx)
;;;     +48h..+4Bh: fcmpu CR snapshot = 84200000 (CR0=LT, CR1=GT, CR2=EQ)
;;;
;;; dcbz & lwarx/stwcx. buffer (PA 00005100h, Broadway EA 80005100h):
;;;   +00h..+1Fh: 32-byte cache line pre-filled with DEADBEEFh, zeroed by dcbz
;;;   +20h..+23h: atomic word seeded 12340000h -> lwarx/addi 7/stwcx. -> 12340007h
;;;   +24h..+27h: first stwcx. CR (mfcr)  = 20000000 (CR0.EQ = 1)
;;;   +28h..+2Bh: second stwcx. CR (mfcr) = 00000000 (CR0.EQ = 0, no new lwarx)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear shared MEM1 mailbox, FP buffer, and atomic/dcbz buffer.
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00004000 (* i 4)) 0))
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00005000 (* i 4)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00005100 (* i 4)) 0))

;; Seed IEEE-754 double-precision inputs in MEM1 (big-endian).
(write-ppc-words #x00005000
                 '(#x400C0000 #x00000000   ; f1 = 3.5
                   #xC0020000 #x00000000   ; f2 = -2.25
                   #x40240000 #x00000000)) ; f3 = 10.0

;; Pre-fill 32-byte aligned block at 00005100h..0000511Fh with DEADBEEFh and seed atomic word.
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00005100 (* i 4)) #xDEADBEEF))
(sys.gc::gc-write32 #x00005120 #x12340000)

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
(starlet-sram-write32 #x088 #xE59F2020) ; 088: LDR R2, =A5A50232h (0B0h)
(starlet-sram-write32 #x08C #xE5882000) ; 08C: STR R2, [R8, #0x00] ; ack_status
(starlet-sram-write32 #x090 #xE58A8008) ; 090: STR R8, [R10, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x094 #xE3A04015) ; 094: MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x098 #xE58A400C) ; 098: STR R4, [R10, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x09C #xE3A04101) ; 09C: MOV R4, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x0A0 #xE58A4038) ; 0A0: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x0A4 #xE25EF004) ; 0A4: SUBS PC, LR, #4
(starlet-sram-write32 #x0A8 #xE1A00000) ; 0A8: NOP
(starlet-sram-write32 #x0AC #x0D800000) ; 0AC: LIT hw_base
(starlet-sram-write32 #x0B0 #xA5A50232) ; 0B0: LIT ack_status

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
    (lwbrx 12 11 8)                      ; ack_status (LE->BE) = A5A50232h
    (li 8 #x08) (stwbrx 12 11 8)         ; status_irq = A5A50232h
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
;;    Enables MSR.FP + MSR.EE, runs double-precision IEEE-754 FP suite,
;;    executes dcbz on a 32-byte cache line and lwarx/stwcx. reservation tests,
;;    exchanges IPC ping/ACK with Starlet, reloads r12, and verifies results.
(let ((prog
       '(;; Enable MSR.FP (0x2000) and MSR.EE (0x8000)
         (mfmsr 4) (ori 4 4 #xA000) (mtmsr 4)
         ;; r12 = FP buffer EA (80005000h)
         (lis 12 #x8000) (ori 12 12 #x5000)
         ;; Load double-precision floats: f1 = 3.5, f2 = -2.25, f3 = 10.0
         (lfd 1 #x00 12)
         (lfd 2 #x08 12)
         (lfd 3 #x10 12)
         ;; Double-precision arithmetic & stores
         (fadd 4 1 2)                     ; 1.25   = 3FF40000 00000000
         (stfd 4 #x20 12)
         (fmul 5 1 2)                     ; -7.875 = C01F8000 00000000
         (stfd 5 #x28 12)
         (fmadd 6 1 2 3)                  ; 2.125  = 40010000 00000000 (f1*f2+f3)
         (stfd 6 #x30 12)
         (fsub 7 1 2)                     ; 5.75   = 40170000 00000000
         (stfd 7 #x38 12)
         (stfs 6 #x40 12)                 ; 2.125f = 40080000
         ;; Truncate -7.875 toward zero -> -7 (FFFFFFF9h)
         (fctiwz 8 5)
         (li 8 #x44)
         (stfiwx 8 12 8)
         ;; Compare unordered: CR0=LT (f2<f1), CR1=GT (f1>f2), CR2=EQ (f1==f1)
         (fcmpu 0 2 1)
         (fcmpu 1 1 2)
         (fcmpu 2 1 1)
         (mfcr 7)
         (stw 7 #x48 12)                  ; expect 84200000h
         ;; dcbz on 32-byte aligned block at EA 80005100h (pre-filled DEADBEEFh)
         (lis 12 #x8000) (ori 12 12 #x5100)
         (dcbz 0 12)
         ;; lwarx / stwcx. atomic reservation at EA 80005120h (seeded 12340000h)
         (addi 11 12 #x20)
         (lwarx 7 0 11)                   ; r7 = 12340000h, set reservation
         (addi 7 7 7)                     ; r7 = 12340007h
         (stwcx. 7 0 11)                  ; succeeds: CR0.EQ=1, mem=12340007h
         (mfcr 15)
         (stw 15 #x24 12)                 ; expect 20000000h
         (addi 7 7 1)                     ; r7 = 12340008h
         (stwcx. 7 0 11)                  ; fails (no lwarx): CR0.EQ=0, mem stays 12340007h
         (mfcr 16)
         (stw 16 #x28 12)                 ; expect 00000000h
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
         (lis 9 #xA5A5) (ori 9 9 #x0232)
         (cmpw 7 9) (bne fail)
         ;; Reload r12 after IPC (Broadway #x500 IRQ handler clobbers r12)
         (lis 12 #x8000) (ori 12 12 #x5000)
         (lwz 7 #x20 12) (lis 9 #x3FF4) (cmpw 7 9) (bne fail) ; fadd hi = 1.25
         (lwz 7 #x28 12) (lis 9 #xC01F) (ori 9 9 #x8000) (cmpw 7 9) (bne fail) ; fmul hi = -7.875
         (lwz 7 #x30 12) (lis 9 #x4001) (cmpw 7 9) (bne fail) ; fmadd hi = 2.125
         (lwz 7 #x38 12) (lis 9 #x4017) (cmpw 7 9) (bne fail) ; fsub hi = 5.75
         (lwz 7 #x40 12) (lis 9 #x4008) (cmpw 7 9) (bne fail) ; stfs = 2.125f
         (lwz 7 #x44 12) (lis 9 #xFFFF) (ori 9 9 #xFFF9) (cmpw 7 9) (bne fail) ; fctiwz = -7
         (lwz 7 #x48 12) (lis 9 #x8420) (cmpw 7 9) (bne fail) ; fcmpu CR = 84200000h
         ;; Verify dcbz cleared all 8 words and lwarx/stwcx. behaved correctly
         (lis 11 #x8000) (ori 11 11 #x5100)
         (lwz 7 #x00 11) (cmpwi 7 0) (bne fail)
         (lwz 7 #x04 11) (cmpwi 7 0) (bne fail)
         (lwz 7 #x08 11) (cmpwi 7 0) (bne fail)
         (lwz 7 #x0C 11) (cmpwi 7 0) (bne fail)
         (lwz 7 #x10 11) (cmpwi 7 0) (bne fail)
         (lwz 7 #x14 11) (cmpwi 7 0) (bne fail)
         (lwz 7 #x18 11) (cmpwi 7 0) (bne fail)
         (lwz 7 #x1C 11) (cmpwi 7 0) (bne fail)
         (lwz 7 #x20 11) (lis 9 #x1234) (ori 9 9 #x0007) (cmpw 7 9) (bne fail)
         (lwz 7 #x24 11) (lis 9 #x2420) (cmpw 7 9) (bne fail)
         (lwz 7 #x28 11) (lis 9 #x0420) (cmpw 7 9) (bne fail)
         (lis 9 #x600D) (ori 9 9 #x0232)
         (stw 9 #x0C 5)
         (b spin)
         fail
         (lis 9 #xDEAD) (ori 9 9 #x0232)
         (stw 9 #x0C 5)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway PC at 80010000h (held in reset until Starlet releases it).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 2048 4)

(format t "fp: fadd ~8,'0X:~8,'0X fmul ~8,'0X:~8,'0X fmadd ~8,'0X:~8,'0X fsub ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005020)
        (sys.gc::gc-read32 #x00005024)
        (sys.gc::gc-read32 #x00005028)
        (sys.gc::gc-read32 #x0000502C)
        (sys.gc::gc-read32 #x00005030)
        (sys.gc::gc-read32 #x00005034)
        (sys.gc::gc-read32 #x00005038)
        (sys.gc::gc-read32 #x0000503C))
(format t "fp-cvt: stfs ~8,'0X fctiwz ~8,'0X cr ~8,'0X~%"
        (sys.gc::gc-read32 #x00005040)
        (sys.gc::gc-read32 #x00005044)
        (sys.gc::gc-read32 #x00005048))
(format t "dcbz: ~8,'0X:~8,'0X:~8,'0X:~8,'0X:~8,'0X:~8,'0X:~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005100)
        (sys.gc::gc-read32 #x00005104)
        (sys.gc::gc-read32 #x00005108)
        (sys.gc::gc-read32 #x0000510C)
        (sys.gc::gc-read32 #x00005110)
        (sys.gc::gc-read32 #x00005114)
        (sys.gc::gc-read32 #x00005118)
        (sys.gc::gc-read32 #x0000511C))
(format t "resv: val ~8,'0X cr1 ~8,'0X cr2 ~8,'0X~%"
        (sys.gc::gc-read32 #x00005120)
        (sys.gc::gc-read32 #x00005124)
        (sys.gc::gc-read32 #x00005128))
(format t "ipc: ack ~8,'0X irq ~8,'0X done ~D verify ~8,'0X~%"
        (mem1-read32-le #x00004000)
        (mem1-read32-le #x00004008)
        (mem1-read32-le #x00004004)
        (sys.gc::gc-read32 #x0000400C))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
