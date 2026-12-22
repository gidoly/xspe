;;;; wii_lle_live_broadway_rot_muldiv_lmw_brx_starlet_ipc_batch238.lisp - Wii LLE Batch 238:
;;;; Live Dual-CPU Starlet ARM926EJ-S + Broadway PPC32 Integer ISA Suite:
;;;;   1. Rotate-and-Mask & Bit Count: rlwinm, rlwimi (bitfield insert preserving
;;;;      other bits), rlwnm (register rotate amount), and cntlzw (nonzero and zero).
;;;;   2. Multiply-High, Divide & 64-bit Extended Carry/Borrow: mulhw (signed high 32),
;;;;      mulhwu (unsigned high 32), divw (signed truncate), divwu (unsigned),
;;;;      64-bit add (addc / adde) with XER.CA carry, and 64-bit subtract
;;;;      (subfc / subfe) with XER.CA borrow.
;;;;   3. Load/Store Multiple (stmw / lmw) round-trip of r28..r31 after clobbering,
;;;;      and Byte-Reversed Indexed memory accesses (sthbrx / lhbrx, stwbrx / lwbrx).
;;;;   4. Starlet straight-line SRAM IRQ handler (no BL) responds with A5A50238h;
;;;;      Broadway reloads base regs after 0x500 IRQ, verifies all outputs on-CPU,
;;;;      and stamps verify = 600D0238h.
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

;;; Shared MEM1 layout:
;;;   IPC mailbox      (PA 00004000h, Starlet 00004000h, Broadway EA 80004000h):
;;;     +00h: ack_status (A5A50238h LE from Starlet IRQ handler)
;;;     +04h: ipc_done   (00000001h LE from Broadway IRQ handler)
;;;     +08h: status_irq (A5A50238h LE copied from ack_status by Broadway IRQ handler)
;;;     +0Ch: verify     (BE: 600D0238h pass / DEAD0238h fail)
;;;
;;;   Integer ISA buf  (PA 00005000h, Broadway EA 80005000h):
;;;     +00h: rlwinm(12345678h, 8, 8, 23)                = 00567800h
;;;     +04h: rlwimi(A500005Ah, 0000ABCDh, 8, 8, 23)     = A5ABCD5Ah
;;;     +08h: rlwnm(12345678h, 12, 8, 27)                = 00678120h
;;;     +0Ch: cntlzw(00012345h)                          = 0000000Fh (15)
;;;     +10h: cntlzw(00000000h)                          = 00000020h (32)
;;;     +14h: mulhw(-50000, 100000)                      = FFFFFFFEh
;;;     +18h: mulhwu(FFFF3CB0h, 000186A0h)               = 0001869Eh
;;;     +1Ch: divw(-1000000, 7)                          = FFFDD1F7h (-142857)
;;;     +20h: divwu(FFFFFFF0h, 16)                       = 0FFFFFFFh
;;;     +24h: add64 lo (00000002_FFFFFF00 + 00000003_00000200) = 00000100h
;;;     +28h: add64 hi                                         = 00000006h
;;;     +2Ch: sub64 lo (00000005_00000010 - 00000002_00000020) = FFFFFFF0h
;;;     +30h: sub64 hi                                         = 00000002h
;;;     +40h..+4Fh: stmw r28..r31 save area (11110238h, 22220238h, 33330238h, 44440238h)
;;;     +50h..+5Fh: restored r28..r31 after clobber + lmw r28..r31
;;;     +60h: sthbrx(1234h) raw BE word                  = 34120000h
;;;     +64h: lhbrx readback                             = 00001234h
;;;     +68h: stwbrx(11223344h) raw BE word              = 44332211h
;;;     +6Ch: lwbrx readback                             = 11223344h

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear shared MEM1 mailbox and integer ISA result buffer.
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00004000 (* i 4)) 0))
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00005000 (* i 4)) 0))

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
(starlet-sram-write32 #x088 #xE59F2020) ; 088: LDR R2, =A5A50238h (0B0h)
(starlet-sram-write32 #x08C #xE5882000) ; 08C: STR R2, [R8, #0x00] ; ack_status
(starlet-sram-write32 #x090 #xE58A8008) ; 090: STR R8, [R10, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x094 #xE3A04015) ; 094: MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x098 #xE58A400C) ; 098: STR R4, [R10, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x09C #xE3A04101) ; 09C: MOV R4, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x0A0 #xE58A4038) ; 0A0: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x0A4 #xE25EF004) ; 0A4: SUBS PC, LR, #4
(starlet-sram-write32 #x0A8 #xE1A00000) ; 0A8: NOP
(starlet-sram-write32 #x0AC #x0D800000) ; 0AC: LIT hw_base
(starlet-sram-write32 #x0B0 #xA5A50238) ; 0B0: LIT ack_status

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
    (lwbrx 12 11 8)                      ; ack_status (LE->BE) = A5A50238h
    (li 8 #x08) (stwbrx 12 11 8)         ; status_irq = A5A50238h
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

;; 3. Broadway main at physical 00010000h (EA 80010000h).
(let ((prog
       '(;; Enable MSR.EE (0x8000)
         (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4)
         ;; r12 = result buffer EA (80005000h)
         (lis 12 #x8000) (ori 12 12 #x5000)

         ;; --- 1. Rotate-and-Mask & Bit Count ---
         (lis 13 #x1234) (ori 13 13 #x5678)
         (rlwinm 7 13 8 8 23)             ; 00567800h
         (stw 7 #x00 12)

         (lis 14 #xA500) (ori 14 14 #x005A)
         (li 15 0) (ori 15 15 #xABCD)
         (rlwimi 14 15 8 8 23)            ; A5ABCD5Ah (preserves top A5h, bottom 5Ah)
         (stw 14 #x04 12)

         (li 16 12)
         (rlwnm 7 13 16 8 27)             ; 00678120h (rotl32(12345678h, 12) & 00FFFFF0h)
         (stw 7 #x08 12)

         (lis 13 #x0001) (ori 13 13 #x2345)
         (cntlzw 7 13)                    ; 15 (0000000Fh)
         (stw 7 #x0C 12)

         (li 13 0)
         (cntlzw 7 13)                    ; 32 (00000020h)
         (stw 7 #x10 12)

         ;; --- 2. Multiply-High, Divide & 64-bit Extended Carry/Borrow ---
         (lis 13 #xFFFF) (ori 13 13 #x3CB0) ; -50000 signed / FFFF3CB0h unsigned
         (lis 14 #x0001) (ori 14 14 #x86A0) ; 100000
         (mulhw 7 13 14)                    ; FFFFFFFEh
         (stw 7 #x14 12)
         (mulhwu 7 13 14)                   ; 0001869Eh
         (stw 7 #x18 12)

         (lis 13 #xFFF0) (ori 13 13 #xBDC0) ; -1000000
         (li 14 7)
         (divw 7 13 14)                     ; FFFDD1F7h (-142857)
         (stw 7 #x1C 12)

         (lis 13 #xFFFF) (ori 13 13 #xFFF0) ; FFFFFFF0h
         (li 14 16)
         (divwu 7 13 14)                    ; 0FFFFFFFh
         (stw 7 #x20 12)

         ;; 64-bit add: 00000002_FFFFFF00 + 00000003_00000200 = 00000006_00000100 (CA=1)
         (li 13 2)
         (lis 14 #xFFFF) (ori 14 14 #xFF00)
         (li 15 3)
         (li 16 #x0200)
         (addc 7 14 16)                     ; lo = 00000100h, CA = 1
         (adde 8 13 15)                     ; hi = 00000006h, CA = 0
         (stw 7 #x24 12)
         (stw 8 #x28 12)

         ;; 64-bit sub: 00000005_00000010 - 00000002_00000020 = 00000002_FFFFFFF0 (CA=0)
         ;; PPC subfc rt, ra, rb computes rb - ra; subfe rt, ra, rb computes ~ra + rb + CA.
         (li 13 2)                          ; A_hi = 2
         (li 14 #x20)                       ; A_lo = 20h
         (li 15 5)                          ; B_hi = 5
         (li 16 #x10)                       ; B_lo = 10h
         (subfc 7 14 16)                    ; lo = 10h - 20h = FFFFFFF0h, CA = 0
         (subfe 8 13 15)                    ; hi = 5 - 2 - 1 = 00000002h, CA = 1
         (stw 7 #x2C 12)
         (stw 8 #x30 12)

         ;; --- 3. Load/Store Multiple (stmw / lmw) round-trip ---
         (lis 28 #x1111) (ori 28 28 #x0238)
         (lis 29 #x2222) (ori 29 29 #x0238)
         (lis 30 #x3333) (ori 30 30 #x0238)
         (lis 31 #x4444) (ori 31 31 #x0238)
         (stmw 28 #x40 12)
         (li 28 0) (li 29 0) (li 30 0) (li 31 0)
         (lmw 28 #x40 12)
         (stw 28 #x50 12)
         (stw 29 #x54 12)
         (stw 30 #x58 12)
         (stw 31 #x5C 12)

         ;; --- 4. Byte-Reversed (sthbrx / lhbrx, stwbrx / lwbrx) ---
         (li 13 #x1234)
         (li 8 #x60)
         (sthbrx 13 12 8)                   ; stores LE bytes 34 12 at +60h (BE word 34120000h)
         (lhbrx 14 12 8)                    ; loads 00001234h
         (stw 14 #x64 12)

         (lis 15 #x1122) (ori 15 15 #x3344)
         (li 8 #x68)
         (stwbrx 15 12 8)                   ; stores LE bytes 44 33 22 11 at +68h (BE word 44332211h)
         (lwbrx 16 12 8)                    ; loads 11223344h
         (stw 16 #x6C 12)

         ;; --- 5. Hollywood IPC Handshake with Starlet ---
         (lis 3 #xCC00) (ori 3 3 #x3000)
         (li 4 -1) (stw 4 0 3)              ; clear PI_INTSR
         (li 4 #x4000) (stw 4 4 3)          ; PI_INTMR = +int-acr+
         (lis 3 #xCD00)
         (lis 4 #x4000) (stw 4 #x34 3)      ; HW_PPCIRQMASK = +hw-irq-ipc+
         (lis 5 #x8000) (ori 5 5 #x4000)    ; r5 = IPC mailbox EA (80004000h)
         (lis 6 #x0000) (ori 6 6 #x4000)
         (stw 6 0 3)                        ; HW_IPC_PPCMSG = 00004000h
         (li 6 #x11) (stw 6 4 3)            ; HW_IPC_PPCCTRL = IY1|X1
         wait_ipc
         (li 8 #x04) (lwbrx 7 5 8)
         (cmpwi 7 0)
         (beq wait_ipc)

         ;; Verify IPC ACK status
         (li 8 #x08) (lwbrx 7 5 8)
         (lis 9 #xA5A5) (ori 9 9 #x0238)
         (cmpw 7 9) (bne fail)

         ;; Reload r12 after IPC (Broadway #x500 IRQ handler clobbers r12)
         (lis 12 #x8000) (ori 12 12 #x5000)

         ;; Verify rotate-and-mask & cntlzw
         (lwz 7 #x00 12) (lis 9 #x0056) (ori 9 9 #x7800) (cmpw 7 9) (bne fail)
         (lwz 7 #x04 12) (lis 9 #xA5AB) (ori 9 9 #xCD5A) (cmpw 7 9) (bne fail)
         (lwz 7 #x08 12) (lis 9 #x0067) (ori 9 9 #x8120) (cmpw 7 9) (bne fail)
         (lwz 7 #x0C 12) (cmpwi 7 15) (bne fail)
         (lwz 7 #x10 12) (cmpwi 7 32) (bne fail)

         ;; Verify mulhw / mulhwu / divw / divwu / add64 / sub64
         (lwz 7 #x14 12) (lis 9 #xFFFF) (ori 9 9 #xFFFE) (cmpw 7 9) (bne fail)
         (lwz 7 #x18 12) (lis 9 #x0001) (ori 9 9 #x869E) (cmpw 7 9) (bne fail)
         (lwz 7 #x1C 12) (lis 9 #xFFFD) (ori 9 9 #xD1F7) (cmpw 7 9) (bne fail)
         (lwz 7 #x20 12) (lis 9 #x0FFF) (ori 9 9 #xFFFF) (cmpw 7 9) (bne fail)
         (lwz 7 #x24 12) (cmpwi 7 #x0100) (bne fail)
         (lwz 7 #x28 12) (cmpwi 7 6) (bne fail)
         (lwz 7 #x2C 12) (cmpwi 7 -16) (bne fail)
         (lwz 7 #x30 12) (cmpwi 7 2) (bne fail)

         ;; Verify lmw restored r28..r31
         (lwz 7 #x50 12) (lis 9 #x1111) (ori 9 9 #x0238) (cmpw 7 9) (bne fail)
         (lwz 7 #x54 12) (lis 9 #x2222) (ori 9 9 #x0238) (cmpw 7 9) (bne fail)
         (lwz 7 #x58 12) (lis 9 #x3333) (ori 9 9 #x0238) (cmpw 7 9) (bne fail)
         (lwz 7 #x5C 12) (lis 9 #x4444) (ori 9 9 #x0238) (cmpw 7 9) (bne fail)

         ;; Verify byte-reversed stores and loads
         (lwz 7 #x60 12) (lis 9 #x3412) (cmpw 7 9) (bne fail)
         (lwz 7 #x64 12) (cmpwi 7 #x1234) (bne fail)
         (lwz 7 #x68 12) (lis 9 #x4433) (ori 9 9 #x2211) (cmpw 7 9) (bne fail)
         (lwz 7 #x6C 12) (lis 9 #x1122) (ori 9 9 #x3344) (cmpw 7 9) (bne fail)

         (lis 9 #x600D) (ori 9 9 #x0238)
         (stw 9 #x0C 5)
         (b spin)
         fail
         (lis 9 #xDEAD) (ori 9 9 #x0238)
         (stw 9 #x0C 5)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway PC at 80010000h (held in reset until Starlet releases it).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 2048 4)

(format t "rot: rlwinm ~8,'0X rlwimi ~8,'0X rlwnm ~8,'0X clz ~D/~D~%"
        (sys.gc::gc-read32 #x00005000)
        (sys.gc::gc-read32 #x00005004)
        (sys.gc::gc-read32 #x00005008)
        (sys.gc::gc-read32 #x0000500C)
        (sys.gc::gc-read32 #x00005010))
(format t "muldiv: mulhw ~8,'0X mulhwu ~8,'0X divw ~8,'0X divwu ~8,'0X~%"
        (sys.gc::gc-read32 #x00005014)
        (sys.gc::gc-read32 #x00005018)
        (sys.gc::gc-read32 #x0000501C)
        (sys.gc::gc-read32 #x00005020))
(format t "ext64: add ~8,'0X:~8,'0X sub ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005028)
        (sys.gc::gc-read32 #x00005024)
        (sys.gc::gc-read32 #x00005030)
        (sys.gc::gc-read32 #x0000502C))
(format t "lmw: ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
        (sys.gc::gc-read32 #x00005050)
        (sys.gc::gc-read32 #x00005054)
        (sys.gc::gc-read32 #x00005058)
        (sys.gc::gc-read32 #x0000505C))
(format t "brx: hraw ~8,'0X h ~8,'0X wraw ~8,'0X w ~8,'0X~%"
        (sys.gc::gc-read32 #x00005060)
        (sys.gc::gc-read32 #x00005064)
        (sys.gc::gc-read32 #x00005068)
        (sys.gc::gc-read32 #x0000506C))
(format t "ipc: ack ~8,'0X irq ~8,'0X done ~D verify ~8,'0X~%"
        (mem1-read32-le #x00004000)
        (mem1-read32-le #x00004008)
        (mem1-read32-le #x00004004)
        (sys.gc::gc-read32 #x0000400C))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
