;;;; wii_lle_live_broadway_prog_fpu_isi_tlbie_starlet_ipc_batch237.lisp - Wii LLE Batch 237:
;;;; Live Dual-CPU Starlet ARM926EJ-S + Broadway PPC32 Exceptions & tlbie Remap:
;;;;   1. Broadway Program Trap (twi 31, 0, 0 -> 0x00000700): handler records SRR1
;;;;      trap bit (00020000h), increments prog_cnt, advances SRR0 += 4, rfi.
;;;;   2. Broadway FP Unavailable (0x00000800) lazy-enable recovery: clear MSR.FP
;;;;      (0x2000), execute fmr f1, f2 -> traps to 0x00000800; handler increments
;;;;      fpu_cnt, saves SRR1, sets MSR.FP in SRR1, and rfis to re-execute fmr f1, f2
;;;;      (verified by storing f1 and comparing against the seeded doubleword).
;;;;   3. Broadway ISI No-Execute Segment (SR6.N=1, EA 60000000h -> 0x00000400):
;;;;      bctrl to EA 60000000h triggers ISI with SRR1 no-execute bit (10000000h);
;;;;      handler increments isi_cnt, saves SRR0/SRR1, sets SRR0 = LR, and rfis.
;;;;   4. Broadway tlbie live hashed PTE remap (SDR1=00100000h, SR5):
;;;;      read EA 50002000h -> PA 00042000h (AAAA0237h), update PTE in HTAB to
;;;;      PA 00043000h (BBBB0237h), execute tlbie + sync + isync, read again -> BBBB0237h.
;;;;   5. Starlet SRAM IRQ handler (no BL) sends Hollywood IPC ACK A5A50237h; Broadway
;;;;      enables MSR.EE, completes handshake, verifies all fields on-CPU, and stamps
;;;;      verify = 600D0237h.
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

(defun pte-addr (sdr1 vsid ea hbit)
  (let* ((htaborg (logand sdr1 #xFFFF0000))
         (htabmask (ldb (byte 9 0) sdr1))
         (page-idx (ldb (byte 16 12) ea))
         (h1 (logxor (logand vsid #x7FFFF) page-idx))
         (h (if (= hbit 1) (logand (lognot h1) #x7FFFF) h1))
         (mid9 (logand (ldb (byte 9 10) h) htabmask))
         (lo10 (logand h #x3FF)))
    (logior htaborg (ash mid9 16) (ash lo10 6))))

(defun install-pte (sdr1 vsid ea hbit pa pp)
  (let* ((pte (pte-addr sdr1 vsid ea hbit))
         (api (ldb (byte 6 22) ea))
         (w0 (logior #x80000000 (ash (logand vsid #xFFFFFF) 7) (ash (logand hbit 1) 6) api))
         (w1 (logior (logand pa #xFFFFF000) (logand pp 3))))
    (sys.gc::gc-write32 pte w0)
    (sys.gc::gc-write32 (+ pte 4) w1)
    pte))

;;; Shared MEM1 layout:
;;;   IPC mailbox      (PA 00004000h, EA 80004000h):
;;;     +00h: ack_status (A5A50237h LE from Starlet IRQ handler)
;;;     +04h: ipc_done   (00000001h LE from Broadway IRQ handler)
;;;     +08h: status_irq (A5A50237h LE copied by Broadway IRQ handler)
;;;     +0Ch: verify     (BE: 600D0237h pass / DEAD0237h fail)
;;;
;;;   Exc / MMU buf    (PA 00005000h, EA 80005000h):
;;;     +00h: prog_cnt    (1)
;;;     +04h: prog_srr1   (00022032h = MSR | SRR1_PROG_TRAP)
;;;     +08h: fpu_cnt     (1)
;;;     +0Ch: fpu_srr1    (00000032h = MSR with FP=0)
;;;     +10h: isi_cnt     (1)
;;;     +14h: isi_srr0    (60000000h)
;;;     +18h: isi_srr1    (10002032h = MSR | SRR1_ISI_NOEXEC)
;;;     +1Ch: pte_before  (AAAA0237h from EA 50002000h -> PA 00042000h)
;;;     +20h: pte_after   (BBBB0237h from EA 50002000h -> PA 00043000h)
;;;     +28h: fpu_hi      (400921FBh stored from f1 after lazy fmr re-exec)
;;;     +2Ch: fpu_lo      (54442D18h stored from f1 after lazy fmr re-exec)
;;;     +30h: seed_hi     (400921FBh pre-seeded for lfd f2)
;;;     +34h: seed_lo     (54442D18h pre-seeded for lfd f2)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear shared MEM1 buffers and 64 KiB Hashed Page Table (PA 00100000h).
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00004000 (* i 4)) 0))
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00005000 (* i 4)) 0))
(dotimes (i 16384)
  (sys.gc::gc-write32 (+ #x00100000 (* i 4)) 0))

;; Seed FP doubleword (pi) for lfd/fmr/stfd lazy-enable verification.
(sys.gc::gc-write32 #x00005030 #x400921FB)
(sys.gc::gc-write32 #x00005034 #x54442D18)

;; Seed target physical pages for live tlbie PTE remap.
(sys.gc::gc-write32 #x00042000 #xAAAA0237)
(sys.gc::gc-write32 #x00043000 #xBBBB0237)

;; Install RW (PP=2) primary PTE mapping EA 50002000h -> PA 00042000h under SR5.
(defparameter *htab* #x00100000)
(defparameter *vsid5* #x000105)
(defparameter *pte5* (install-pte *htab* *vsid5* #x50002000 0 #x00042000 2))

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
(starlet-sram-write32 #x088 #xE59F2020) ; 088: LDR R2, =A5A50237h (0B0h)
(starlet-sram-write32 #x08C #xE5882000) ; 08C: STR R2, [R8, #0x00] ; ack_status
(starlet-sram-write32 #x090 #xE58A8008) ; 090: STR R8, [R10, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x094 #xE3A04015) ; 094: MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x098 #xE58A400C) ; 098: STR R4, [R10, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x09C #xE3A04101) ; 09C: MOV R4, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x0A0 #xE58A4038) ; 0A0: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x0A4 #xE25EF004) ; 0A4: SUBS PC, LR, #4
(starlet-sram-write32 #x0A8 #xE1A00000) ; 0A8: NOP
(starlet-sram-write32 #x0AC #x0D800000) ; 0AC: LIT hw_base
(starlet-sram-write32 #x0B0 #xA5A50237) ; 0B0: LIT ack_status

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

;; 2. Broadway real-mode exception vectors (MSR[DR]=0, scratch regs r14/r15 only for 400/700/800):

;; 0x400 ISI handler: record SRR0/SRR1, increment isi_cnt, return to caller via SRR0 = LR.
(write-ppc-words
 #x00000400
 (sys.gc::ppu-assemble
  '((li 14 #x5000)
    (lwz 15 #x10 14) (addi 15 15 1) (stw 15 #x10 14) ; isi_cnt++
    (mfspr 15 26) (stw 15 #x14 14)                   ; isi_srr0 = SRR0
    (mfspr 15 27) (stw 15 #x18 14)                   ; isi_srr1 = SRR1
    (mflr 15) (mtspr 26 15)                          ; SRR0 = LR (return to caller)
    (rfi))
  #x400))

;; 0x500 External interrupt handler (Hollywood IPC ACK from Starlet).
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (00004000h)
    (li 8 #x00)
    (lwbrx 12 11 8)                      ; ack_status (LE->BE) = A5A50237h
    (li 8 #x08) (stwbrx 12 11 8)         ; status_irq = A5A50237h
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

;; 0x700 Program handler: increment prog_cnt, save SRR1, advance SRR0 += 4, rfi.
(write-ppc-words
 #x00000700
 (sys.gc::ppu-assemble
  '((li 14 #x5000)
    (lwz 15 #x00 14) (addi 15 15 1) (stw 15 #x00 14) ; prog_cnt++
    (mfspr 15 27) (stw 15 #x04 14)                   ; prog_srr1 = SRR1
    (mfspr 15 26) (addi 15 15 4) (mtspr 26 15)       ; SRR0 += 4
    (rfi))
  #x700))

;; 0x800 FP Unavailable handler: increment fpu_cnt, save SRR1, set MSR.FP (2000h) in SRR1, rfi.
(write-ppc-words
 #x00000800
 (sys.gc::ppu-assemble
  '((li 14 #x5000)
    (lwz 15 #x08 14) (addi 15 15 1) (stw 15 #x08 14) ; fpu_cnt++
    (mfspr 15 27) (stw 15 #x0C 14)                   ; fpu_srr1 = SRR1
    (ori 15 15 #x2000) (mtspr 27 15)                ; enable MSR.FP in SRR1
    (rfi))
  #x800))

;; 3. Broadway main at physical 00010000h (EA 80010000h):
(let* ((pte-w1-ea (logior #x80000000 (+ *pte5* 4)))
       (pte-w1-hi (ldb (byte 16 16) pte-w1-ea))
       (pte-w1-lo (ldb (byte 16 0) pte-w1-ea))
       (prog
        `(;; r12 = Exc / MMU result buffer EA (80005000h)
          (lis 12 #x8000) (ori 12 12 #x5000)
          ;; === 1. Program Trap (twi 31, 0, 0 -> 0x00000700) ===
          (twi 31 0 0)                      ; SRR1 has 00020000h; handler advances SRR0 += 4
          ;; === 2. FP Unavailable (0x00000800) lazy-enable recovery ===
          (lfd 2 #x30 12)                   ; seed f2 = 400921FB_54442D18h while MSR.FP=1
          (mfmsr 4) (xori 4 4 #x2000) (mtmsr 4) ; clear MSR.FP
          (fmr 1 2)                         ; triggers 0x00000800, lazy-enables FP, re-executes!
          (stfd 1 #x28 12)                  ; store f1 to prove fmr re-executed
          ;; === 3. ISI No-Execute Segment (SR6.N=1, EA 60000000h -> 0x00000400) ===
          (lis 4 #x1000) (ori 4 4 #x0106)
          (mtsr 6 4)                        ; SR6: T=0, N=1, VSID=000106h
          (lis 4 #x6000)
          (mtctr 4)
          (bctrl)                           ; fetch EA 60000000h -> ISI 0x400 (returns via LR)
          ;; === 4. Hashed Page Table live tlbie remap (SDR1=00100000h, SR5) ===
          (lis 4 #x0010) (mtspr 25 4)       ; SDR1 = 00100000h (HTABMASK = 0)
          (li 4 #x0105) (mtsr 5 4)          ; SR5: T=0, Ks=0, Kp=0, N=0, VSID=000105h
          (lis 4 #x5000) (ori 4 4 #x2000)
          (lwz 7 0 4)                       ; read PA 00042000h -> AAAA0237h
          (stw 7 #x1C 12)                   ; pte_before
          ;; Remap PTE word 1 to PA 00043000h, RW (PP=2), then tlbie + sync + isync.
          (lis 6 ,pte-w1-hi) (ori 6 6 ,pte-w1-lo)
          (lis 7 #x0004) (ori 7 7 #x3002)
          (stw 7 0 6)
          (tlbie 4)
          (sync)
          (isync)
          (lwz 7 0 4)                       ; read PA 00043000h -> BBBB0237h
          (stw 7 #x20 12)                   ; pte_after
          ;; === 5. Hollywood IPC Handshake + Full On-CPU Verification ===
          (lis 3 #xCC00) (ori 3 3 #x3000)
          (li 4 -1) (stw 4 0 3)             ; clear PI_INTSR
          (li 4 #x4000) (stw 4 4 3)         ; PI_INTMR = +int-acr+
          (lis 3 #xCD00)
          (lis 4 #x4000) (stw 4 #x34 3)     ; HW_PPCIRQMASK = +hw-irq-ipc+
          (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4) ; enable MSR.EE for IPC IRQ
          (lis 5 #x8000) (ori 5 5 #x4000)   ; r5 = IPC mailbox EA
          (lis 6 #x0000) (ori 6 6 #x4000)
          (stw 6 0 3)                       ; HW_IPC_PPCMSG = 00004000h
          (li 6 #x11) (stw 6 4 3)           ; HW_IPC_PPCCTRL = IY1|X1
          wait_ipc
          (li 8 #x04) (lwbrx 7 5 8)
          (cmpwi 7 0)
          (beq wait_ipc)
          ;; Verify IPC ACK status
          (li 8 #x08) (lwbrx 7 5 8)
          (lis 9 #xA5A5) (ori 9 9 #x0237)
          (cmpw 7 9) (bne fail)
          ;; Reload r12 after 0x500 IRQ handler clobbered r8..r12
          (lis 12 #x8000) (ori 12 12 #x5000)
          (lwz 7 #x00 12) (cmpwi 7 1) (bne fail) ; prog_cnt == 1
          (lwz 7 #x04 12) (lis 9 #x0002) (ori 9 9 #x2032) (cmpw 7 9) (bne fail) ; prog_srr1
          (lwz 7 #x08 12) (cmpwi 7 1) (bne fail) ; fpu_cnt == 1
          (lwz 7 #x0C 12) (li 9 #x0032) (cmpw 7 9) (bne fail) ; fpu_srr1
          (lwz 7 #x10 12) (cmpwi 7 1) (bne fail) ; isi_cnt == 1
          (lwz 7 #x14 12) (lis 9 #x6000) (cmpw 7 9) (bne fail) ; isi_srr0
          (lwz 7 #x18 12) (lis 9 #x1000) (ori 9 9 #x2032) (cmpw 7 9) (bne fail) ; isi_srr1
          (lwz 7 #x1C 12) (lis 9 #xAAAA) (ori 9 9 #x0237) (cmpw 7 9) (bne fail) ; pte_before
          (lwz 7 #x20 12) (lis 9 #xBBBB) (ori 9 9 #x0237) (cmpw 7 9) (bne fail) ; pte_after
          (lwz 7 #x28 12) (lis 9 #x4009) (ori 9 9 #x21FB) (cmpw 7 9) (bne fail) ; fpu_hi
          (lwz 7 #x2C 12) (lis 9 #x5444) (ori 9 9 #x2D18) (cmpw 7 9) (bne fail) ; fpu_lo
          (lis 9 #x600D) (ori 9 9 #x0237)
          (stw 9 #x0C 5)
          (b spin)
          fail
          (lis 9 #xDEAD) (ori 9 9 #x0237)
          (stw 9 #x0C 5)
          spin
          (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway PC at 80010000h (held in reset until Starlet releases it).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 6144 4)

(format t "prog: cnt ~D srr1 ~8,'0X~%"
        (sys.gc::gc-read32 #x00005000)
        (sys.gc::gc-read32 #x00005004))
(format t "fpu: cnt ~D srr1 ~8,'0X f1 ~8,'0X~8,'0X~%"
        (sys.gc::gc-read32 #x00005008)
        (sys.gc::gc-read32 #x0000500C)
        (sys.gc::gc-read32 #x00005028)
        (sys.gc::gc-read32 #x0000502C))
(format t "isi: cnt ~D srr0 ~8,'0X srr1 ~8,'0X~%"
        (sys.gc::gc-read32 #x00005010)
        (sys.gc::gc-read32 #x00005014)
        (sys.gc::gc-read32 #x00005018))
(format t "tlbie: before ~8,'0X after ~8,'0X~%"
        (sys.gc::gc-read32 #x0000501C)
        (sys.gc::gc-read32 #x00005020))
(format t "ipc: ack ~8,'0X irq ~8,'0X done ~D verify ~8,'0X~%"
        (mem1-read32-le #x00004000)
        (mem1-read32-le #x00004008)
        (mem1-read32-le #x00004004)
        (sys.gc::gc-read32 #x0000400C))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
