;;;; wii_lle_live_full_system_exc_crypto_grand_milestone_batch240.lisp - Wii LLE Batch 240:
;;;; Grand Milestone — Unified Live Dual-CPU Starlet ARM926EJ-S + Broadway PPC32 Full-System Test:
;;;;   1. Starlet Hardware Crypto + Storage Pipeline:
;;;;      - NAND DMA Read (#x0D010000): page 3 (2048B) -> MEM1 #x00006000
;;;;        (first 16B = NIST SP 800-38A F.2.2 AES-128-CBC ciphertext; words 4..511 = 4E414E00h + i)
;;;;      - AES-128-CBC Decrypt DMA (#x0D020000): 16B #x00006000 -> #x00007000
;;;;        (exact NIST plaintext 6BC1BEE2 2E409F96 E93D7E11 7393172A)
;;;;      - SHA-1 DMA (#x0D030000): 64B from #x00006000
;;;;        (exact digest E801B0BA 5A550F92 D4179229 D9CD0B4A A0EB7CAE)
;;;;      - DI INQUIRY (#x0D806000): 32B DMA -> MEM1 #x00004020
;;;;        (device code 00000002h, drive date 20010608h, DI_SR 00000018h)
;;;;      - W1C all IRQs, then release Broadway (#x00010000 / EA #x80010000).
;;;;   2. Broadway Live Exceptions & Hashed PTE MMU:
;;;;      - sc 0 (0xC00): 0240h -> 0340h (SRR0 = 80010010h)
;;;;      - twi 31,0,0 (0x700): Program trap (SRR1 = 00022032h)
;;;;      - FP Unavailable (0x800): lazy MSR.FP enable + fmr re-execute (pi = 400921FB_54442D18h)
;;;;      - ISI (0x400): SR6.N=1 no-execute segment (SRR0 = 60000000h, SRR1 = 10002032h)
;;;;      - Hashed PTE RO DSI (0x300): DAR=50002000h, DSISR=0A000000h, page stays AAAA0240h
;;;;      - tlbie remap: same PTE remapped to PA 00043000h RW -> reads BBBB0240h
;;;;   3. Broadway Integer ISA & Timebase:
;;;;      - rlwimi, mulhw, divw, 64-bit addc/adde, stmw/lmw, stwbrx/lwbrx, mftb monotonicity.
;;;;   4. Hollywood IPC Handshake & Full On-CPU Verification:
;;;;      - Starlet straight-line SRAM IRQ handler (no BL) responds with A5A50240h.
;;;;      - Broadway reloads base regs after 0x500, verifies every subsystem result on-CPU,
;;;;        and stamps verify = 600D0240h.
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

(defun nand-poke-be32 (page off w)
  (starlet-nand-poke8 page off       (logand (ash w -24) #xFF))
  (starlet-nand-poke8 page (+ off 1) (logand (ash w -16) #xFF))
  (starlet-nand-poke8 page (+ off 2) (logand (ash w -8) #xFF))
  (starlet-nand-poke8 page (+ off 3) (logand w #xFF)))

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
;;;   Mailbox & Starlet pipeline results (PA 00004000h, Broadway EA 80004000h):
;;;     +00h: ack_status    (A5A50240h LE from Starlet IPC IRQ handler)
;;;     +04h: ipc_done      (00000001h LE from Broadway 0x500 IRQ handler)
;;;     +08h: status_irq    (A5A50240h LE copied from ack_status by Broadway IRQ handler)
;;;     +0Ch: verify        (BE: 600D0240h pass / DEAD0240h fail)
;;;     +10h: nand_irq_seen (LE: 00000002h)
;;;     +14h: aes_irq_seen  (LE: 00000004h)
;;;     +18h: sha_irq_seen  (LE: 00000008h)
;;;     +1Ch: di_irq_seen   (LE: 00000004h)
;;;     +20h..+3Fh: 32B DI INQUIRY DMA buffer (BE: +20h=00000002h, +24h=20010608h)
;;;     +40h..+50h: SHA-1 digest H0..H4 (LE words from Starlet)
;;;     +54h: di_sr         (LE: 00000018h)
;;;     +60h: tb1_lo        (BE: Broadway mftb before spin)
;;;     +64h: tb2_lo        (BE: Broadway mftb after spin)
;;;     +68h: tb1_hi        (BE: Broadway mftbu before spin)
;;;     +6Ch: tb2_hi        (BE: Broadway mftbu after spin)
;;;
;;;   Broadway Exc / MMU / Integer ISA results (PA 00005000h, Broadway EA 80005000h):
;;;     +00h: sc_cnt        (1)
;;;     +04h: sc_srr0       (80010010h)
;;;     +08h: sc_arg        (00000240h)
;;;     +0Ch: sc_ret        (00000340h)
;;;     +10h: prog_cnt      (1)
;;;     +14h: prog_srr1     (00022032h)
;;;     +18h: fpu_cnt       (1)
;;;     +1Ch: fpu_srr1      (00000032h)
;;;     +20h: fpu_out_hi    (400921FBh)
;;;     +24h: fpu_out_lo    (54442D18h)
;;;     +28h: fpu_seed_hi   (400921FBh)
;;;     +2Ch: fpu_seed_lo   (54442D18h)
;;;     +30h: isi_cnt       (1)
;;;     +34h: isi_srr0      (60000000h)
;;;     +38h: isi_srr1      (10002032h)
;;;     +3Ch: dsi_cnt       (1)
;;;     +40h: dsi_dar       (50002000h)
;;;     +44h: dsi_dsisr     (0A000000h)
;;;     +48h: pte_ro_read   (AAAA0240h)
;;;     +4Ch: ro_after      (AAAA0240h)
;;;     +50h: pte_after     (BBBB0240h)
;;;     +54h: rlwimi_res    (A5ABCD5Ah)
;;;     +58h: mulhw_res     (FFFFFFFEh)
;;;     +5Ch: divw_res      (FFFDD1F7h)
;;;     +60h: add64_lo      (00000100h)
;;;     +64h: add64_hi      (00000006h)
;;;     +68h..+77h: stmw r28..r31 save area (11110240h..44440240h)
;;;     +78h..+87h: restored r28..r31 after clobber + lmw
;;;     +88h: stwbrx raw BE (44332211h)
;;;     +8Ch: lwbrx readback (11223344h)
;;;
;;;   NAND DMA buffer (PA 00006000h..000067FFh, 2048B)
;;;   AES  DMA buffer (PA 00007000h..0000700Fh, 16B)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Mount synthetic 512-byte disc image so DI INQUIRY executes cleanly.
(let ((img (make-array #x200 :element-type '(unsigned-byte 8) :initial-element 0)))
  (ref-host-file-put "batch240_di.gcm" img)
  (setq *ref-host-args* '("batch240_di.gcm")))
(let* ((name (stage-alloc 64))
       (nlen (host-arg 0 name 64))
       (h (host-file-open name (wrap 32 nlen))))
  (sys.gc::di-mount-handle h #x200))

;; Seed NAND page 3 (2048 bytes):
;;   words 0..3: NIST SP 800-38A F.2.2 AES-128-CBC ciphertext block 0
;;   words 4..511: pattern 4E414E00h + i (last word at +7FCh = 4E414FFFh)
(nand-poke-be32 3 #x00 #x7649ABAC)
(nand-poke-be32 3 #x04 #x8119B246)
(nand-poke-be32 3 #x08 #xCEE98E9B)
(nand-poke-be32 3 #x0C #x12E9197D)
(dotimes (i 508)
  (let ((idx (+ i 4)))
    (nand-poke-be32 3 (ash idx 2) (+ #x4E414E00 idx))))

;; Clear shared MEM1 buffers, NAND/AES DMA buffers, and 64 KiB Hashed Page Table (PA 00100000h).
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00004000 (* i 4)) 0))
(dotimes (i 48)
  (sys.gc::gc-write32 (+ #x00005000 (* i 4)) 0))
(dotimes (i 512)
  (sys.gc::gc-write32 (+ #x00006000 (* i 4)) 0))
(dotimes (i 4)
  (sys.gc::gc-write32 (+ #x00007000 (* i 4)) 0))
(dotimes (i 16384)
  (sys.gc::gc-write32 (+ #x00100000 (* i 4)) 0))

;; Seed FP doubleword (pi) for lfd/fmr/stfd lazy-enable verification.
(sys.gc::gc-write32 #x00005028 #x400921FB)
(sys.gc::gc-write32 #x0000502C #x54442D18)

;; Seed target physical pages for RO DSI protection and live tlbie PTE remap.
(sys.gc::gc-write32 #x00042000 #xAAAA0240)
(sys.gc::gc-write32 #x00043000 #xBBBB0240)

;; Install RO (PP=3) primary PTE mapping EA 50002000h -> PA 00042000h under SR5.
(defparameter *htab* #x00100000)
(defparameter *vsid5* #x000105)
(defparameter *pte5* (install-pte *htab* *vsid5* #x50002000 0 #x00042000 3))

;; Clear pending Starlet/PI IRQs and hold Broadway in reset until pipeline finishes.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)

;; 1. Starlet SRAM vectors (000h..01Ch), straight-line IRQ handler (080h..0B0h),
;;    main hardware pipeline + Broadway release (200h..390h), literals (3C0h..428h).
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
(starlet-sram-write32 #x088 #xE59F2020) ; 088: LDR R2, =A5A50240h (0B0h)
(starlet-sram-write32 #x08C #xE5882000) ; 08C: STR R2, [R8, #0x00] ; ack_status
(starlet-sram-write32 #x090 #xE58A8008) ; 090: STR R8, [R10, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x094 #xE3A04015) ; 094: MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x098 #xE58A400C) ; 098: STR R4, [R10, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x09C #xE3A04101) ; 09C: MOV R4, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x0A0 #xE58A4038) ; 0A0: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x0A4 #xE25EF004) ; 0A4: SUBS PC, LR, #4
(starlet-sram-write32 #x0A8 #xE1A00000) ; 0A8: NOP
(starlet-sram-write32 #x0AC #x0D800000) ; 0AC: LIT hw_base
(starlet-sram-write32 #x0B0 #xA5A50240) ; 0B0: LIT ack_status

;; Main entry (200h..390h): NAND DMA -> AES-128-CBC Decrypt -> SHA-1 -> DI INQUIRY -> release Broadway -> WFI.
(starlet-sram-write32 #x200 #xE59F01B8) ; 200: LDR R0, =HW_BASE (3C0h)
(starlet-sram-write32 #x204 #xE3A02A01) ; 204: MOV R2, #0x1000
(starlet-sram-write32 #x208 #xE580218C) ; 208: STR R2, [R0, #0x18C] ; HW_BOOT0
(starlet-sram-write32 #x20C #xE59FD1B0) ; 20C: LDR R13, =SP_TOP (3C4h)
(starlet-sram-write32 #x210 #xE59F11B0) ; 210: LDR R1, =MAILBOX (3C8h)
(starlet-sram-write32 #x214 #xE59F41B0) ; 214: LDR R4, =NAND_BASE (3CCh)
(starlet-sram-write32 #x218 #xE3A02003) ; 218: MOV R2, #3 ; page 3
(starlet-sram-write32 #x21C #xE584200C) ; 21C: STR R2, [R4, #0x0C] ; HW_NAND_ADDR1
(starlet-sram-write32 #x220 #xE59F21A8) ; 220: LDR R2, =NAND_BUF (3D0h)
(starlet-sram-write32 #x224 #xE5842010) ; 224: STR R2, [R4, #0x10] ; HW_NAND_DATABUF
(starlet-sram-write32 #x228 #xE59F21A4) ; 228: LDR R2, =NAND_CMD (3D4h)
(starlet-sram-write32 #x22C #xE5842000) ; 22C: STR R2, [R4, #0x00] ; HW_NAND_CTRL
(starlet-sram-write32 #x230 #xE5906038) ; 230: LDR R6, [R0, #0x38] ; HW_ARMIRQFLAG
(starlet-sram-write32 #x234 #xE5816010) ; 234: STR R6, [R1, #0x10] ; nand_irq_seen
(starlet-sram-write32 #x238 #xE3A06002) ; 238: MOV R6, #0x02 ; +hw-irq-nand+
(starlet-sram-write32 #x23C #xE5806038) ; 23C: STR R6, [R0, #0x38] ; W1C NAND IRQ
(starlet-sram-write32 #x240 #xE59F4190) ; 240: LDR R4, =AES_BASE (3D8h)
(starlet-sram-write32 #x244 #xE59F6198) ; 244: LDR R6, =KEY0 (3E4h)
(starlet-sram-write32 #x248 #xE584600C) ; 248: STR R6, [R4, #0x0C] ; HW_AES_KEY KEY0
(starlet-sram-write32 #x24C #xE59F6194) ; 24C: LDR R6, =KEY1 (3E8h)
(starlet-sram-write32 #x250 #xE584600C) ; 250: STR R6, [R4, #0x0C] ; HW_AES_KEY KEY1
(starlet-sram-write32 #x254 #xE59F6190) ; 254: LDR R6, =KEY2 (3ECh)
(starlet-sram-write32 #x258 #xE584600C) ; 258: STR R6, [R4, #0x0C] ; HW_AES_KEY KEY2
(starlet-sram-write32 #x25C #xE59F618C) ; 25C: LDR R6, =KEY3 (3F0h)
(starlet-sram-write32 #x260 #xE584600C) ; 260: STR R6, [R4, #0x0C] ; HW_AES_KEY KEY3
(starlet-sram-write32 #x264 #xE59F6188) ; 264: LDR R6, =IV0 (3F4h)
(starlet-sram-write32 #x268 #xE5846010) ; 268: STR R6, [R4, #0x10] ; HW_AES_IV IV0
(starlet-sram-write32 #x26C #xE59F6184) ; 26C: LDR R6, =IV1 (3F8h)
(starlet-sram-write32 #x270 #xE5846010) ; 270: STR R6, [R4, #0x10] ; HW_AES_IV IV1
(starlet-sram-write32 #x274 #xE59F6180) ; 274: LDR R6, =IV2 (3FCh)
(starlet-sram-write32 #x278 #xE5846010) ; 278: STR R6, [R4, #0x10] ; HW_AES_IV IV2
(starlet-sram-write32 #x27C #xE59F617C) ; 27C: LDR R6, =IV3 (400h)
(starlet-sram-write32 #x280 #xE5846010) ; 280: STR R6, [R4, #0x10] ; HW_AES_IV IV3
(starlet-sram-write32 #x284 #xE59F2144) ; 284: LDR R2, =NAND_BUF (3D0h)
(starlet-sram-write32 #x288 #xE5842004) ; 288: STR R2, [R4, #0x04] ; HW_AES_SRC
(starlet-sram-write32 #x28C #xE59F3148) ; 28C: LDR R3, =AES_BUF (3DCh)
(starlet-sram-write32 #x290 #xE5843008) ; 290: STR R3, [R4, #0x08] ; HW_AES_DST
(starlet-sram-write32 #x294 #xE59F6144) ; 294: LDR R6, =AES_CMD (3E0h)
(starlet-sram-write32 #x298 #xE5846000) ; 298: STR R6, [R4, #0x00] ; HW_AES_CTRL
(starlet-sram-write32 #x29C #xE5906038) ; 29C: LDR R6, [R0, #0x38] ; HW_ARMIRQFLAG
(starlet-sram-write32 #x2A0 #xE5816014) ; 2A0: STR R6, [R1, #0x14] ; aes_irq_seen
(starlet-sram-write32 #x2A4 #xE3A06004) ; 2A4: MOV R6, #0x04 ; +hw-irq-aes+
(starlet-sram-write32 #x2A8 #xE5806038) ; 2A8: STR R6, [R0, #0x38] ; W1C AES IRQ
(starlet-sram-write32 #x2AC #xE59F5150) ; 2AC: LDR R5, =SHA_BASE (404h)
(starlet-sram-write32 #x2B0 #xE59F6154) ; 2B0: LDR R6, =SHA_H0 (40Ch)
(starlet-sram-write32 #x2B4 #xE5856008) ; 2B4: STR R6, [R5, #0x08] ; HW_SHA_H0
(starlet-sram-write32 #x2B8 #xE59F6150) ; 2B8: LDR R6, =SHA_H1 (410h)
(starlet-sram-write32 #x2BC #xE585600C) ; 2BC: STR R6, [R5, #0x0C] ; HW_SHA_H1
(starlet-sram-write32 #x2C0 #xE59F614C) ; 2C0: LDR R6, =SHA_H2 (414h)
(starlet-sram-write32 #x2C4 #xE5856010) ; 2C4: STR R6, [R5, #0x10] ; HW_SHA_H2
(starlet-sram-write32 #x2C8 #xE59F6148) ; 2C8: LDR R6, =SHA_H3 (418h)
(starlet-sram-write32 #x2CC #xE5856014) ; 2CC: STR R6, [R5, #0x14] ; HW_SHA_H3
(starlet-sram-write32 #x2D0 #xE59F6144) ; 2D0: LDR R6, =SHA_H4 (41Ch)
(starlet-sram-write32 #x2D4 #xE5856018) ; 2D4: STR R6, [R5, #0x18] ; HW_SHA_H4
(starlet-sram-write32 #x2D8 #xE59F20F0) ; 2D8: LDR R2, =NAND_BUF (3D0h)
(starlet-sram-write32 #x2DC #xE5852004) ; 2DC: STR R2, [R5, #0x04] ; HW_SHA_SRC
(starlet-sram-write32 #x2E0 #xE59F6120) ; 2E0: LDR R6, =SHA_CMD (408h)
(starlet-sram-write32 #x2E4 #xE5856000) ; 2E4: STR R6, [R5, #0x00] ; HW_SHA_CTRL
(starlet-sram-write32 #x2E8 #xE5906038) ; 2E8: LDR R6, [R0, #0x38] ; HW_ARMIRQFLAG
(starlet-sram-write32 #x2EC #xE5816018) ; 2EC: STR R6, [R1, #0x18] ; sha_irq_seen
(starlet-sram-write32 #x2F0 #xE3A06008) ; 2F0: MOV R6, #0x08 ; +hw-irq-sha+
(starlet-sram-write32 #x2F4 #xE5806038) ; 2F4: STR R6, [R0, #0x38] ; W1C SHA IRQ
(starlet-sram-write32 #x2F8 #xE5956008) ; 2F8: LDR R6, [R5, #0x08] ; HW_SHA_H0
(starlet-sram-write32 #x2FC #xE5816040) ; 2FC: STR R6, [R1, #0x40] ; save sha_h0
(starlet-sram-write32 #x300 #xE595600C) ; 300: LDR R6, [R5, #0x0C] ; HW_SHA_H1
(starlet-sram-write32 #x304 #xE5816044) ; 304: STR R6, [R1, #0x44] ; save sha_h1
(starlet-sram-write32 #x308 #xE5956010) ; 308: LDR R6, [R5, #0x10] ; HW_SHA_H2
(starlet-sram-write32 #x30C #xE5816048) ; 30C: STR R6, [R1, #0x48] ; save sha_h2
(starlet-sram-write32 #x310 #xE5956014) ; 310: LDR R6, [R5, #0x14] ; HW_SHA_H3
(starlet-sram-write32 #x314 #xE581604C) ; 314: STR R6, [R1, #0x4C] ; save sha_h3
(starlet-sram-write32 #x318 #xE5956018) ; 318: LDR R6, [R5, #0x18] ; HW_SHA_H4
(starlet-sram-write32 #x31C #xE5816050) ; 31C: STR R6, [R1, #0x50] ; save sha_h4
(starlet-sram-write32 #x320 #xE59F40F8) ; 320: LDR R4, =DI_BASE (420h)
(starlet-sram-write32 #x324 #xE3A06008) ; 324: MOV R6, #0x08 ; TCINTMSK
(starlet-sram-write32 #x328 #xE5846000) ; 328: STR R6, [R4, #0x00] ; DI_SR
(starlet-sram-write32 #x32C #xE59F60F0) ; 32C: LDR R6, =DI_INQ (424h)
(starlet-sram-write32 #x330 #xE5846008) ; 330: STR R6, [R4, #0x08] ; DI_CMDBUF0
(starlet-sram-write32 #x334 #xE59F20EC) ; 334: LDR R2, =DI_MAR (428h)
(starlet-sram-write32 #x338 #xE5842014) ; 338: STR R2, [R4, #0x14] ; DI_MAR
(starlet-sram-write32 #x33C #xE3A06020) ; 33C: MOV R6, #0x20 ; 32 bytes
(starlet-sram-write32 #x340 #xE5846018) ; 340: STR R6, [R4, #0x18] ; DI_LENGTH
(starlet-sram-write32 #x344 #xE3A06003) ; 344: MOV R6, #0x03 ; DMA|TSTART
(starlet-sram-write32 #x348 #xE584601C) ; 348: STR R6, [R4, #0x1C] ; DI_CR
(starlet-sram-write32 #x34C #xE5946000) ; 34C: LDR R6, [R4, #0x00] ; DI_SR
(starlet-sram-write32 #x350 #xE5816054) ; 350: STR R6, [R1, #0x54] ; save di_sr
(starlet-sram-write32 #x354 #xE5906038) ; 354: LDR R6, [R0, #0x38] ; HW_ARMIRQFLAG
(starlet-sram-write32 #x358 #xE581601C) ; 358: STR R6, [R1, #0x1C] ; di_irq_seen
(starlet-sram-write32 #x35C #xE3A06018) ; 35C: MOV R6, #0x18 ; W1C TCINT|TCINTMSK
(starlet-sram-write32 #x360 #xE5846000) ; 360: STR R6, [R4, #0x00] ; DI_SR ack
(starlet-sram-write32 #x364 #xE3A06004) ; 364: MOV R6, #0x04 ; +hw-irq-di+
(starlet-sram-write32 #x368 #xE5806038) ; 368: STR R6, [R0, #0x38] ; W1C DI IRQ
(starlet-sram-write32 #x36C #xE3A02010) ; 36C: MOV R2, #0x10 ; IY1
(starlet-sram-write32 #x370 #xE580200C) ; 370: STR R2, [R0, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x374 #xE3A02101) ; 374: MOV R2, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x378 #xE580203C) ; 378: STR R2, [R0, #0x3C] ; HW_ARMIRQMASK
(starlet-sram-write32 #x37C #xE3E02000) ; 37C: MVN R2, #0 ; FFFFFFFFh
(starlet-sram-write32 #x380 #xE5802194) ; 380: STR R2, [R0, #0x194] ; HW_RESETS (release Broadway)
(starlet-sram-write32 #x384 #xE321F053) ; 384: MSR CPSR_c, #0x53 ; SVC, I=0, F=1
(starlet-sram-write32 #x388 #xE3A02000) ; 388: MOV R2, #0
(starlet-sram-write32 #x38C #xEE072F90) ; 38C: MCR p15, 0, R2, c7, c0, 4 ; WFI
(starlet-sram-write32 #x390 #xEAFFFFFC) ; 390: B wfi_loop (388h)

;; Literal pool (3C0h..428h):
(starlet-sram-write32 #x3C0 #x0D800000) ; 3C0: LIT HW_BASE
(starlet-sram-write32 #x3C4 #xFFFF0E00) ; 3C4: LIT SP_TOP
(starlet-sram-write32 #x3C8 #x00004000) ; 3C8: LIT MAILBOX
(starlet-sram-write32 #x3CC #x0D010000) ; 3CC: LIT NAND_BASE
(starlet-sram-write32 #x3D0 #x00006000) ; 3D0: LIT NAND_BUF
(starlet-sram-write32 #x3D4 #xD0000800) ; 3D4: LIT NAND_CMD (EXEC|IRQ|RD|CMD=00h|LEN=2048)
(starlet-sram-write32 #x3D8 #x0D020000) ; 3D8: LIT AES_BASE
(starlet-sram-write32 #x3DC #x00007000) ; 3DC: LIT AES_BUF
(starlet-sram-write32 #x3E0 #xD8000000) ; 3E0: LIT AES_CMD (EXEC|IRQ|ENABLE|DECRYPT|1 blk=16B)
(starlet-sram-write32 #x3E4 #x2B7E1516) ; 3E4: LIT KEY0 (FIPS-197)
(starlet-sram-write32 #x3E8 #x28AED2A6) ; 3E8: LIT KEY1
(starlet-sram-write32 #x3EC #xABF71588) ; 3EC: LIT KEY2
(starlet-sram-write32 #x3F0 #x09CF4F3C) ; 3F0: LIT KEY3
(starlet-sram-write32 #x3F4 #x00010203) ; 3F4: LIT IV0 (NIST SP 800-38A F.2.2)
(starlet-sram-write32 #x3F8 #x04050607) ; 3F8: LIT IV1
(starlet-sram-write32 #x3FC #x08090A0B) ; 3FC: LIT IV2
(starlet-sram-write32 #x400 #x0C0D0E0F) ; 400: LIT IV3
(starlet-sram-write32 #x404 #x0D030000) ; 404: LIT SHA_BASE
(starlet-sram-write32 #x408 #xC0000000) ; 408: LIT SHA_CMD (EXEC|IRQ|1 blk=64B)
(starlet-sram-write32 #x40C #x67452301) ; 40C: LIT SHA_H0
(starlet-sram-write32 #x410 #xEFCDAB89) ; 410: LIT SHA_H1
(starlet-sram-write32 #x414 #x98BADCFE) ; 414: LIT SHA_H2
(starlet-sram-write32 #x418 #x10325476) ; 418: LIT SHA_H3
(starlet-sram-write32 #x41C #xC3D2E1F0) ; 41C: LIT SHA_H4
(starlet-sram-write32 #x420 #x0D806000) ; 420: LIT DI_BASE
(starlet-sram-write32 #x424 #x12000000) ; 424: LIT DI_INQ
(starlet-sram-write32 #x428 #x00004020) ; 428: LIT DI_MAR

;; 2. Broadway real-mode exception vectors (MSR[DR]=0, scratch regs r14/r15 only for 300/400/700/800/C00):

;; 0x300 DSI handler: record DAR/DSISR, advance SRR0 += 4 to skip faulting store.
(write-ppc-words
 #x00000300
 (sys.gc::ppu-assemble
  '((li 14 #x5000)
    (lwz 15 #x3C 14) (addi 15 15 1) (stw 15 #x3C 14) ; dsi_cnt++
    (mfspr 15 19) (stw 15 #x40 14)                   ; dsi_dar = DAR
    (mfspr 15 18) (stw 15 #x44 14)                   ; dsi_dsisr = DSISR
    (mfspr 15 26) (addi 15 15 4) (mtspr 26 15)       ; SRR0 += 4
    (rfi))
  #x300))

;; 0x400 ISI handler: record SRR0/SRR1, increment isi_cnt, return to caller via SRR0 = LR.
(write-ppc-words
 #x00000400
 (sys.gc::ppu-assemble
  '((li 14 #x5000)
    (lwz 15 #x30 14) (addi 15 15 1) (stw 15 #x30 14) ; isi_cnt++
    (mfspr 15 26) (stw 15 #x34 14)                   ; isi_srr0 = SRR0
    (mfspr 15 27) (stw 15 #x38 14)                   ; isi_srr1 = SRR1
    (mflr 15) (mtspr 26 15)                          ; SRR0 = LR
    (rfi))
  #x400))

;; 0x500 External interrupt handler (Hollywood IPC ACK from Starlet).
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (00004000h)
    (li 8 #x00)
    (lwbrx 12 11 8)                      ; ack_status (LE->BE) = A5A50240h
    (li 8 #x08) (stwbrx 12 11 8)         ; status_irq = A5A50240h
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
    (lwz 15 #x10 14) (addi 15 15 1) (stw 15 #x10 14) ; prog_cnt++
    (mfspr 15 27) (stw 15 #x14 14)                   ; prog_srr1 = SRR1
    (mfspr 15 26) (addi 15 15 4) (mtspr 26 15)       ; SRR0 += 4
    (rfi))
  #x700))

;; 0x800 FP Unavailable handler: increment fpu_cnt, save SRR1, set MSR.FP (2000h) in SRR1, rfi.
(write-ppc-words
 #x00000800
 (sys.gc::ppu-assemble
  '((li 14 #x5000)
    (lwz 15 #x18 14) (addi 15 15 1) (stw 15 #x18 14) ; fpu_cnt++
    (mfspr 15 27) (stw 15 #x1C 14)                   ; fpu_srr1 = SRR1
    (ori 15 15 #x2000) (mtspr 27 15)                ; enable MSR.FP in SRR1
    (rfi))
  #x800))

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
(let* ((pte-w1-ea (logior #x80000000 (+ *pte5* 4)))
       (pte-w1-hi (ldb (byte 16 16) pte-w1-ea))
       (pte-w1-lo (ldb (byte 16 0) pte-w1-ea))
       (prog
        `(;; r12 = Exc / MMU / Integer ISA result buffer EA (80005000h)
          (lis 12 #x8000) (ori 12 12 #x5000)

          ;; === 1. System Call (sc 0 -> 0xC00): 0240h -> 0340h ===
          (li 3 #x0240)
          (sc 0)                            ; PC=8001000Ch -> SRR0=80010010h, returns r3=00000340h
          (stw 3 #x0C 12)                   ; sc_ret = 00000340h

          ;; === 2. Program Trap (twi 31, 0, 0 -> 0x700) ===
          (twi 31 0 0)                      ; SRR1 = 00022032h; handler advances SRR0 += 4

          ;; === 3. FP Unavailable (0x800) lazy MSR.FP enable + fmr ===
          (lfd 2 #x28 12)                   ; seed f2 = 400921FB_54442D18h while MSR.FP=1
          (mfmsr 4) (xori 4 4 #x2000) (mtmsr 4) ; clear MSR.FP
          (fmr 1 2)                         ; triggers 0x800, lazy-enables FP, re-executes
          (stfd 1 #x20 12)                  ; store f1 to prove fmr re-executed

          ;; === 4. ISI No-Execute Segment (SR6.N=1, EA 60000000h -> 0x400) ===
          (lis 4 #x1000) (ori 4 4 #x0106)
          (mtsr 6 4)                        ; SR6: T=0, N=1, VSID=000106h
          (lis 4 #x6000)
          (mtctr 4)
          (bctrl)                           ; fetch EA 60000000h -> ISI 0x400 (returns via LR)

          ;; === 5. Hashed PTE RO DSI (0x300) + tlbie remap ===
          (lis 4 #x0010) (mtspr 25 4)       ; SDR1 = 00100000h (HTABMASK = 0)
          (li 4 #x0105) (mtsr 5 4)          ; SR5: T=0, Ks=0, Kp=0, N=0, VSID=000105h
          (lis 4 #x5000) (ori 4 4 #x2000)
          (lwz 7 0 4)                       ; read RO PTE -> AAAA0240h
          (stw 7 #x48 12)                   ; pte_ro_read
          (lis 6 #xBAD0) (ori 6 6 #x0240)
          (stw 6 0 4)                       ; store to RO PTE -> DSI 0x300 (handler skips store)
          (lis 6 #x8004) (ori 6 6 #x2000)
          (lwz 7 0 6)                       ; verify PA 00042000h stayed AAAA0240h
          (stw 7 #x4C 12)                   ; ro_after
          ;; Remap PTE word 1 to PA 00043000h, RW (PP=2), then tlbie + sync + isync.
          (lis 6 ,pte-w1-hi) (ori 6 6 ,pte-w1-lo)
          (lis 7 #x0004) (ori 7 7 #x3002)
          (stw 7 0 6)
          (tlbie 4)
          (sync)
          (isync)
          (lwz 7 0 4)                       ; read PA 00043000h -> BBBB0240h
          (stw 7 #x50 12)                   ; pte_after

          ;; === 6. Integer ISA Suite ===
          (lis 14 #xA500) (ori 14 14 #x005A)
          (li 15 0) (ori 15 15 #xABCD)
          (rlwimi 14 15 8 8 23)             ; A5ABCD5Ah
          (stw 14 #x54 12)

          (lis 13 #xFFFF) (ori 13 13 #x3CB0) ; -50000
          (lis 14 #x0001) (ori 14 14 #x86A0) ; 100000
          (mulhw 7 13 14)                    ; FFFFFFFEh
          (stw 7 #x58 12)

          (lis 13 #xFFF0) (ori 13 13 #xBDC0) ; -1000000
          (li 14 7)
          (divw 7 13 14)                     ; FFFDD1F7h
          (stw 7 #x5C 12)

          ;; 64-bit add: 00000002_FFFFFF00 + 00000003_00000200 = 00000006_00000100
          (li 13 2)
          (lis 14 #xFFFF) (ori 14 14 #xFF00)
          (li 15 3)
          (li 16 #x0200)
          (addc 7 14 16)
          (adde 8 13 15)
          (stw 7 #x60 12)
          (stw 8 #x64 12)

          ;; stmw / lmw round-trip of r28..r31
          (lis 28 #x1111) (ori 28 28 #x0240)
          (lis 29 #x2222) (ori 29 29 #x0240)
          (lis 30 #x3333) (ori 30 30 #x0240)
          (lis 31 #x4444) (ori 31 31 #x0240)
          (stmw 28 #x68 12)
          (li 28 0) (li 29 0) (li 30 0) (li 31 0)
          (lmw 28 #x68 12)
          (stw 28 #x78 12)
          (stw 29 #x7C 12)
          (stw 30 #x80 12)
          (stw 31 #x84 12)

          ;; stwbrx / lwbrx
          (lis 15 #x1122) (ori 15 15 #x3344)
          (li 8 #x88)
          (stwbrx 15 12 8)                   ; raw BE 44332211h
          (lwbrx 16 12 8)                    ; 11223344h
          (stw 16 #x8C 12)

          ;; === 7. Timebase (mftb / mftbu) monotonicity ===
          (lis 5 #x8000) (ori 5 5 #x4000)    ; r5 = mailbox EA (80004000h)
          (mftb 14 269)                      ; TBU before
          (mftb 15)                          ; TBL before
          (stw 14 #x68 5)
          (stw 15 #x60 5)
          (li 13 48) (mtctr 13)
          tb_spin
          (nop)
          (bdnz tb_spin)
          (mftb 16 269)                      ; TBU after
          (mftb 17)                          ; TBL after
          (stw 16 #x6C 5)
          (stw 17 #x64 5)

          ;; === 8. Hollywood IPC Handshake with Starlet ===
          (lis 3 #xCC00) (ori 3 3 #x3000)
          (li 4 -1) (stw 4 0 3)              ; clear PI_INTSR
          (li 4 #x4000) (stw 4 4 3)          ; PI_INTMR = +int-acr+
          (lis 3 #xCD00)
          (lis 4 #x4000) (stw 4 #x34 3)      ; HW_PPCIRQMASK = +hw-irq-ipc+
          (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4) ; enable MSR.EE for IPC IRQ
          (lis 6 #x0000) (ori 6 6 #x4000)
          (stw 6 0 3)                        ; HW_IPC_PPCMSG = 00004000h
          (li 6 #x11) (stw 6 4 3)            ; HW_IPC_PPCCTRL = IY1|X1
          wait_ipc
          (li 8 #x04) (lwbrx 7 5 8)
          (cmpwi 7 0)
          (beq wait_ipc)

          ;; Reload base registers after 0x500 IRQ handler clobbered r8..r12
          (lis 5 #x8000) (ori 5 5 #x4000)    ; r5 = mailbox EA (80004000h)
          (lis 6 #x8000) (ori 6 6 #x6000)    ; r6 = NAND buf EA (80006000h)
          (lis 11 #x8000) (ori 11 11 #x7000) ; r11 = AES PT buf EA (80007000h)
          (lis 12 #x8000) (ori 12 12 #x5000) ; r12 = Exc/MMU/ISA buf EA (80005000h)

          ;; === 9. Full On-CPU Verification ===
          ;; IPC ACK == A5A50240h
          (li 8 #x08) (lwbrx 7 5 8)
          (lis 9 #xA5A5) (ori 9 9 #x0240)
          (cmpw 7 9) (bne fail)

          ;; Starlet NAND, AES-128-CBC, SHA-1 H0, DI INQUIRY + DI_SR
          (lwz 7 #x000 6) (lis 9 #x7649) (ori 9 9 #xABAC) (cmpw 7 9) (bne fail)
          (lwz 7 #x7FC 6) (lis 9 #x4E41) (ori 9 9 #x4FFF) (cmpw 7 9) (bne fail)
          (lwz 7 #x00 11) (lis 9 #x6BC1) (ori 9 9 #xBEE2) (cmpw 7 9) (bne fail)
          (lwz 7 #x04 11) (lis 9 #x2E40) (ori 9 9 #x9F96) (cmpw 7 9) (bne fail)
          (lwz 7 #x08 11) (lis 9 #xE93D) (ori 9 9 #x7E11) (cmpw 7 9) (bne fail)
          (lwz 7 #x0C 11) (lis 9 #x7393) (ori 9 9 #x172A) (cmpw 7 9) (bne fail)
          (li 8 #x40) (lwbrx 7 5 8) (lis 9 #xE801) (ori 9 9 #xB0BA) (cmpw 7 9) (bne fail)
          (lwz 7 #x20 5) (cmpwi 7 2) (bne fail)
          (lwz 7 #x24 5) (lis 9 #x2001) (ori 9 9 #x0608) (cmpw 7 9) (bne fail)
          (li 8 #x54) (lwbrx 7 5 8) (cmpwi 7 #x18) (bne fail)

          ;; Exceptions & Hashed PTE MMU
          (lwz 7 #x00 12) (cmpwi 7 1) (bne fail) ; sc_cnt
          (lwz 7 #x04 12) (lis 9 #x8001) (ori 9 9 #x0010) (cmpw 7 9) (bne fail) ; sc_srr0
          (lwz 7 #x08 12) (cmpwi 7 #x0240) (bne fail) ; sc_arg
          (lwz 7 #x0C 12) (cmpwi 7 #x0340) (bne fail) ; sc_ret
          (lwz 7 #x10 12) (cmpwi 7 1) (bne fail) ; prog_cnt
          (lwz 7 #x14 12) (lis 9 #x0002) (ori 9 9 #x2032) (cmpw 7 9) (bne fail) ; prog_srr1
          (lwz 7 #x18 12) (cmpwi 7 1) (bne fail) ; fpu_cnt
          (lwz 7 #x1C 12) (li 9 #x0032) (cmpw 7 9) (bne fail) ; fpu_srr1
          (lwz 7 #x20 12) (lis 9 #x4009) (ori 9 9 #x21FB) (cmpw 7 9) (bne fail) ; fpu_out_hi
          (lwz 7 #x24 12) (lis 9 #x5444) (ori 9 9 #x2D18) (cmpw 7 9) (bne fail) ; fpu_out_lo
          (lwz 7 #x30 12) (cmpwi 7 1) (bne fail) ; isi_cnt
          (lwz 7 #x34 12) (lis 9 #x6000) (cmpw 7 9) (bne fail) ; isi_srr0
          (lwz 7 #x38 12) (lis 9 #x1000) (ori 9 9 #x2032) (cmpw 7 9) (bne fail) ; isi_srr1
          (lwz 7 #x3C 12) (cmpwi 7 1) (bne fail) ; dsi_cnt
          (lwz 7 #x40 12) (lis 9 #x5000) (ori 9 9 #x2000) (cmpw 7 9) (bne fail) ; dsi_dar
          (lwz 7 #x44 12) (lis 9 #x0A00) (cmpw 7 9) (bne fail) ; dsi_dsisr
          (lwz 7 #x48 12) (lis 9 #xAAAA) (ori 9 9 #x0240) (cmpw 7 9) (bne fail) ; pte_ro_read
          (lwz 7 #x4C 12) (cmpw 7 9) (bne fail) ; ro_after
          (lwz 7 #x50 12) (lis 9 #xBBBB) (ori 9 9 #x0240) (cmpw 7 9) (bne fail) ; pte_after

          ;; Integer ISA & Timebase
          (lwz 7 #x54 12) (lis 9 #xA5AB) (ori 9 9 #xCD5A) (cmpw 7 9) (bne fail) ; rlwimi
          (lwz 7 #x58 12) (lis 9 #xFFFF) (ori 9 9 #xFFFE) (cmpw 7 9) (bne fail) ; mulhw
          (lwz 7 #x5C 12) (lis 9 #xFFFD) (ori 9 9 #xD1F7) (cmpw 7 9) (bne fail) ; divw
          (lwz 7 #x60 12) (cmpwi 7 #x0100) (bne fail) ; add64_lo
          (lwz 7 #x64 12) (cmpwi 7 6) (bne fail) ; add64_hi
          (lwz 7 #x78 12) (lis 9 #x1111) (ori 9 9 #x0240) (cmpw 7 9) (bne fail) ; r28
          (lwz 7 #x7C 12) (lis 9 #x2222) (ori 9 9 #x0240) (cmpw 7 9) (bne fail) ; r29
          (lwz 7 #x80 12) (lis 9 #x3333) (ori 9 9 #x0240) (cmpw 7 9) (bne fail) ; r30
          (lwz 7 #x84 12) (lis 9 #x4444) (ori 9 9 #x0240) (cmpw 7 9) (bne fail) ; r31
          (lwz 7 #x88 12) (lis 9 #x4433) (ori 9 9 #x2211) (cmpw 7 9) (bne fail) ; stwbrx raw
          (lwz 7 #x8C 12) (lis 9 #x1122) (ori 9 9 #x3344) (cmpw 7 9) (bne fail) ; lwbrx
          (lwz 7 #x60 5) (lwz 9 #x64 5) (cmplw 9 7) (ble fail) ; tb2 > tb1

          (lis 9 #x600D) (ori 9 9 #x0240)
          (stw 9 #x0C 5)
          (b spin)
          fail
          (lis 9 #xDEAD) (ori 9 9 #x0240)
          (stw 9 #x0C 5)
          spin
          (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway PC at 80010000h (held in reset until Starlet finishes pipeline).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 6144 4)

(let ((tb1 (sys.gc::gc-read32 #x00004060))
      (tb2 (sys.gc::gc-read32 #x00004064))
      (tbu1 (sys.gc::gc-read32 #x00004068))
      (tbu2 (sys.gc::gc-read32 #x0000406C)))
  (format t "nand: w0 ~8,'0X w511 ~8,'0X irq ~8,'0X~%"
          (sys.gc::gc-read32 #x00006000)
          (sys.gc::gc-read32 #x000067FC)
          (mem1-read32-le #x00004010))
  (format t "aes: ~8,'0X ~8,'0X ~8,'0X ~8,'0X irq ~8,'0X~%"
          (sys.gc::gc-read32 #x00007000)
          (sys.gc::gc-read32 #x00007004)
          (sys.gc::gc-read32 #x00007008)
          (sys.gc::gc-read32 #x0000700C)
          (mem1-read32-le #x00004014))
  (format t "sha1: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X irq ~8,'0X~%"
          (mem1-read32-le #x00004040)
          (mem1-read32-le #x00004044)
          (mem1-read32-le #x00004048)
          (mem1-read32-le #x0000404C)
          (mem1-read32-le #x00004050)
          (mem1-read32-le #x00004018))
  (format t "di: id ~8,'0X date ~8,'0X sr ~8,'0X irq ~8,'0X~%"
          (sys.gc::gc-read32 #x00004020)
          (sys.gc::gc-read32 #x00004024)
          (mem1-read32-le #x00004054)
          (mem1-read32-le #x0000401C))
  (format t "exc: sc ~D ~8,'0X->~8,'0X srr0 ~8,'0X prog ~D/~8,'0X fpu ~D/~8,'0X/~8,'0X~8,'0X isi ~D/~8,'0X/~8,'0X~%"
          (sys.gc::gc-read32 #x00005000)
          (sys.gc::gc-read32 #x00005008)
          (sys.gc::gc-read32 #x0000500C)
          (sys.gc::gc-read32 #x00005004)
          (sys.gc::gc-read32 #x00005010)
          (sys.gc::gc-read32 #x00005014)
          (sys.gc::gc-read32 #x00005018)
          (sys.gc::gc-read32 #x0000501C)
          (sys.gc::gc-read32 #x00005020)
          (sys.gc::gc-read32 #x00005024)
          (sys.gc::gc-read32 #x00005030)
          (sys.gc::gc-read32 #x00005034)
          (sys.gc::gc-read32 #x00005038))
  (format t "mmu: dsi ~D dar ~8,'0X dsisr ~8,'0X ro ~8,'0X after ~8,'0X tlbie ~8,'0X~%"
          (sys.gc::gc-read32 #x0000503C)
          (sys.gc::gc-read32 #x00005040)
          (sys.gc::gc-read32 #x00005044)
          (sys.gc::gc-read32 #x00005048)
          (sys.gc::gc-read32 #x0000504C)
          (sys.gc::gc-read32 #x00005050))
  (format t "isa: rlwimi ~8,'0X mulhw ~8,'0X divw ~8,'0X add64 ~8,'0X:~8,'0X lmw ~8,'0X/~8,'0X brx ~8,'0X/~8,'0X tb ~D ~D/~D~%"
          (sys.gc::gc-read32 #x00005054)
          (sys.gc::gc-read32 #x00005058)
          (sys.gc::gc-read32 #x0000505C)
          (sys.gc::gc-read32 #x00005064)
          (sys.gc::gc-read32 #x00005060)
          (sys.gc::gc-read32 #x00005078)
          (sys.gc::gc-read32 #x00005084)
          (sys.gc::gc-read32 #x00005088)
          (sys.gc::gc-read32 #x0000508C)
          (if (> tb2 tb1) 1 0) tbu1 tbu2)
  (format t "ipc: ack ~8,'0X irq ~8,'0X done ~D verify ~8,'0X~%"
          (mem1-read32-le #x00004000)
          (mem1-read32-le #x00004008)
          (mem1-read32-le #x00004004)
          (sys.gc::gc-read32 #x0000400C))
  (format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*))
