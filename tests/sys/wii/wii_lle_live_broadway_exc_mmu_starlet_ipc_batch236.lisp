;;;; wii_lle_live_broadway_exc_mmu_starlet_ipc_batch236.lisp - Wii LLE Batch 236:
;;;; Live Dual-CPU Starlet ARM926EJ-S + Broadway PPC32 Exceptions, BAT/PTE MMU & IPC:
;;;;   1. Broadway System Call (sc -> 0x00000C00): passes r3 = 00000236h, handler
;;;;      records SRR0/arg and returns r3 + 0x100 = 00000336h via rfi.
;;;;   2. Broadway Decrementer (DEC -> 0x00000900): sets DEC = 8 with MSR.EE = 1,
;;;;      waits for dec_cnt == 1; handler reloads DEC = 7FFFFFFFh so it does not re-fire.
;;;;   3. Broadway DBAT3 remap: EA 90000000h (128 KiB, BL=0, Vs=1, PP=3) -> PA 00020000h
;;;;      (seeded BA730236h), overriding default DBAT4 for the first 128 KiB.
;;;;   4. Broadway Hashed Page Table RO PTE (SDR1=00100000h, SR5, PP=3) at EA 50002000h
;;;;      -> PA 00042000h (seeded BA730236h): load succeeds, store BAD00236h triggers
;;;;      live DSI 0x00000300 (DAR=50002000h, DSISR=0A000000h); handler skips store
;;;;      (SRR0 += 4) and PA 00042000h stays BA730236h.
;;;;      Note: src/isa/ppc/oea.lisp ppc-bat-lookup does not enforce BATL.PP, so live
;;;;      read-only DSI protection is verified via the hashed page table entry.
;;;;   5. Starlet SRAM IRQ handler (no BL) sends Hollywood IPC ACK A5A50236h; Broadway
;;;;      verifies all results on-CPU and stamps verify = 600D0236h.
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
;;;     +00h: ack_status (A5A50236h LE from Starlet IRQ handler)
;;;     +04h: ipc_done   (00000001h LE from Broadway IRQ handler)
;;;     +08h: status_irq (A5A50236h LE copied by Broadway IRQ handler)
;;;     +0Ch: verify     (BE: 600D0236h pass / DEAD0236h fail)
;;;
;;;   Exc / MMU buf    (PA 00005000h, EA 80005000h):
;;;     +00h: sc_cnt      (1)
;;;     +04h: sc_srr0     (80010010h)
;;;     +08h: sc_arg      (00000236h)
;;;     +0Ch: sc_ret      (00000336h)
;;;     +10h: dec_cnt     (1)
;;;     +14h: dec_srr0    (saved by 0900h handler)
;;;     +18h: dec_srr1    (0000A032h)
;;;     +1Ch: dbat3_val   (BA730236h from EA 90000000h -> PA 00020000h)
;;;     +20h: pte_ro_read (BA730236h from EA 50002000h -> PA 00042000h)
;;;     +24h: dsi_cnt     (1)
;;;     +28h: dsi_dar     (50002000h)
;;;     +2Ch: dsi_dsisr   (0A000000h = DSISR_PROTECT | DSISR_STORE)
;;;     +30h: dsi_srr1    (saved by 0300h handler)
;;;     +34h: ro_after    (BA730236h read back from PA 00042000h)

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

;; Seed target physical pages for DBAT3 remap and RO hashed PTE.
(sys.gc::gc-write32 #x00020000 #xBA730236)
(sys.gc::gc-write32 #x00042000 #xBA730236)

;; Install RO (PP=3) primary PTE mapping EA 50002000h -> PA 00042000h under SR5.
(defparameter *htab* #x00100000)
(defparameter *vsid5* #x000105)
(install-pte *htab* *vsid5* #x50002000 0 #x00042000 3)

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
(starlet-sram-write32 #x088 #xE59F2020) ; 088: LDR R2, =A5A50236h (0B0h)
(starlet-sram-write32 #x08C #xE5882000) ; 08C: STR R2, [R8, #0x00] ; ack_status
(starlet-sram-write32 #x090 #xE58A8008) ; 090: STR R8, [R10, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x094 #xE3A04015) ; 094: MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x098 #xE58A400C) ; 098: STR R4, [R10, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x09C #xE3A04101) ; 09C: MOV R4, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x0A0 #xE58A4038) ; 0A0: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x0A4 #xE25EF004) ; 0A4: SUBS PC, LR, #4
(starlet-sram-write32 #x0A8 #xE1A00000) ; 0A8: NOP
(starlet-sram-write32 #x0AC #x0D800000) ; 0AC: LIT hw_base
(starlet-sram-write32 #x0B0 #xA5A50236) ; 0B0: LIT ack_status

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

;; 2. Broadway real-mode exception vectors (MSR[DR]=0, scratch regs r14/r15 only for 300/900/C00):

;; 0x300 DSI handler: record DAR/DSISR/SRR1, advance SRR0 += 4 to skip faulting store.
(write-ppc-words
 #x00000300
 (sys.gc::ppu-assemble
  '((li 14 #x5000)
    (lwz 15 #x24 14) (addi 15 15 1) (stw 15 #x24 14) ; dsi_cnt++
    (mfspr 15 19) (stw 15 #x28 14)                   ; dsi_dar = DAR
    (mfspr 15 18) (stw 15 #x2C 14)                   ; dsi_dsisr = DSISR
    (mfspr 15 27) (stw 15 #x30 14)                   ; dsi_srr1 = SRR1
    (mfspr 15 26) (addi 15 15 4) (mtspr 26 15)       ; SRR0 += 4
    (rfi))
  #x300))

;; 0x500 External interrupt handler (Hollywood IPC ACK from Starlet).
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (00004000h)
    (li 8 #x00)
    (lwbrx 12 11 8)                      ; ack_status (LE->BE) = A5A50236h
    (li 8 #x08) (stwbrx 12 11 8)         ; status_irq = A5A50236h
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

;; 0x900 Decrementer handler: increment dec_cnt, save SRR0/SRR1, reload DEC = 7FFFFFFFh.
(write-ppc-words
 #x00000900
 (sys.gc::ppu-assemble
  '((li 14 #x5000)
    (lwz 15 #x10 14) (addi 15 15 1) (stw 15 #x10 14) ; dec_cnt++
    (mfspr 15 26) (stw 15 #x14 14)                   ; dec_srr0 = SRR0
    (mfspr 15 27) (stw 15 #x18 14)                   ; dec_srr1 = SRR1
    (lis 15 #x7FFF) (ori 15 15 #xFFFF)
    (mtspr 22 15)                                    ; DEC = 7FFFFFFFh (no re-fire)
    (rfi))
  #x900))

;; 0xC00 System Call handler: record SRR0/r3 arg, return r3 + 0x100 via rfi.
(write-ppc-words
 #x00000C00
 (sys.gc::ppu-assemble
  '((li 14 #x5000)
    (lwz 15 #x00 14) (addi 15 15 1) (stw 15 #x00 14) ; sc_cnt++
    (mfspr 15 26) (stw 15 #x04 14)                   ; sc_srr0 = SRR0
    (stw 3 #x08 14)                                  ; sc_arg = r3
    (addi 3 3 #x100)                                 ; return r3 + 0x100
    (rfi))
  #xC00))

;; 3. Broadway main at physical 00010000h (EA 80010000h):
(let ((prog
       '(;; r12 = Exc / MMU result buffer EA (80005000h)
         (lis 12 #x8000) (ori 12 12 #x5000)
         ;; === 1. System Call (sc -> 0x00000C00) with MSR.EE still 0 ===
         (li 3 #x0236)
         (sc 0)                            ; PC=8001000Ch -> SRR0=80010010h, returns r3=00000336h
         (stw 3 #x0C 12)                   ; sc_ret = 00000336h
         ;; === 2. Decrementer (DEC -> 0x00000900) with MSR.EE = 1 ===
         (li 4 8)
         (mtspr 22 4)                      ; DEC = 8 (fires after 9 timebase ticks = 108 cycles)
         (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4) ; MSR = 0000A032h (EE=1)
         wait_dec
         (lwz 7 #x10 12)
         (cmpwi 7 0)
         (beq wait_dec)
         ;; === 3. Custom DBAT3 remap: EA 90000000h -> PA 00020000h (128 KiB, Vs=1, PP=3) ===
         (lis 4 #x9000) (ori 4 4 #x0002)
         (mtspr 542 4)                     ; DBAT3U
         (lis 4 #x0002) (ori 4 4 #x0003)
         (mtspr 543 4)                     ; DBAT3L
         (lis 4 #x9000)
         (lwz 7 0 4)                       ; read PA 00020000h via DBAT3 -> BA730236h
         (stw 7 #x1C 12)                   ; dbat3_val
         ;; === 4. Hashed Page Table RO PTE (PP=3) + Live DSI (0x00000300) recovery ===
         (lis 4 #x0010) (mtspr 25 4)       ; SDR1 = 00100000h (HTABMASK = 0)
         (li 4 #x0105) (mtsr 5 4)          ; SR5: T=0, Ks=0, Kp=0, N=0, VSID=000105h
         (lis 4 #x5000) (ori 4 4 #x2000)
         (lwz 7 0 4)                       ; read RO PTE -> BA730236h
         (stw 7 #x20 12)                   ; pte_ro_read
         (lis 6 #xBAD0) (ori 6 6 #x0236)
         (stw 6 0 4)                       ; store to RO PTE -> DSI 0x300 (handler skips store)
         (lis 4 #x8004) (ori 4 4 #x2000)
         (lwz 7 0 4)                       ; verify PA 00042000h stayed intact -> BA730236h
         (stw 7 #x34 12)                   ; ro_after
         ;; === 5. Hollywood IPC Handshake + Full On-CPU Verification ===
         (lis 3 #xCC00) (ori 3 3 #x3000)
         (li 4 -1) (stw 4 0 3)             ; clear PI_INTSR
         (li 4 #x4000) (stw 4 4 3)         ; PI_INTMR = +int-acr+
         (lis 3 #xCD00)
         (lis 4 #x4000) (stw 4 #x34 3)     ; HW_PPCIRQMASK = +hw-irq-ipc+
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
         (lis 9 #xA5A5) (ori 9 9 #x0236)
         (cmpw 7 9) (bne fail)
         ;; Reload r12 after 0x500 IRQ handler clobbered r8..r12
         (lis 12 #x8000) (ori 12 12 #x5000)
         (lwz 7 #x00 12) (cmpwi 7 1) (bne fail) ; sc_cnt == 1
         (lwz 7 #x08 12) (cmpwi 7 #x0236) (bne fail) ; sc_arg == 0236h
         (lwz 7 #x0C 12) (cmpwi 7 #x0336) (bne fail) ; sc_ret == 0336h
         (lwz 7 #x10 12) (cmpwi 7 1) (bne fail) ; dec_cnt == 1
         (lwz 7 #x1C 12) (lis 9 #xBA73) (ori 9 9 #x0236) (cmpw 7 9) (bne fail) ; dbat3_val
         (lwz 7 #x20 12) (cmpw 7 9) (bne fail) ; pte_ro_read
         (lwz 7 #x24 12) (cmpwi 7 1) (bne fail) ; dsi_cnt == 1
         (lwz 7 #x28 12) (lis 9 #x5000) (ori 9 9 #x2000) (cmpw 7 9) (bne fail) ; dsi_dar
         (lwz 7 #x2C 12) (lis 9 #x0A00) (cmpw 7 9) (bne fail) ; dsi_dsisr
         (lwz 7 #x34 12) (lis 9 #xBA73) (ori 9 9 #x0236) (cmpw 7 9) (bne fail) ; ro_after
         (lis 9 #x600D) (ori 9 9 #x0236)
         (stw 9 #x0C 5)
         (b spin)
         fail
         (lis 9 #xDEAD) (ori 9 9 #x0236)
         (stw 9 #x0C 5)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway PC at 80010000h (held in reset until Starlet releases it).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 6144 4)

(format t "sc: cnt ~D arg ~8,'0X ret ~8,'0X srr0 ~8,'0X~%"
        (sys.gc::gc-read32 #x00005000)
        (sys.gc::gc-read32 #x00005008)
        (sys.gc::gc-read32 #x0000500C)
        (sys.gc::gc-read32 #x00005004))
(format t "dec: cnt ~D srr1 ~8,'0X~%"
        (sys.gc::gc-read32 #x00005010)
        (sys.gc::gc-read32 #x00005018))
(format t "mmu-dsi: dbat3 ~8,'0X ro ~8,'0X cnt ~D dar ~8,'0X dsisr ~8,'0X after ~8,'0X~%"
        (sys.gc::gc-read32 #x0000501C)
        (sys.gc::gc-read32 #x00005020)
        (sys.gc::gc-read32 #x00005024)
        (sys.gc::gc-read32 #x00005028)
        (sys.gc::gc-read32 #x0000502C)
        (sys.gc::gc-read32 #x00005034))
(format t "ipc: ack ~8,'0X irq ~8,'0X done ~D verify ~8,'0X~%"
        (mem1-read32-le #x00004000)
        (mem1-read32-le #x00004008)
        (mem1-read32-le #x00004004)
        (sys.gc::gc-read32 #x0000400C))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
