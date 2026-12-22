;;;; wii_lle_live_starlet_nand_aes_sha_di_broadway_tb_batch239.lisp - Wii LLE Batch 239:
;;;; Live Dual-CPU Starlet ARM926EJ-S + Broadway PPC32 Hardware Crypto/Storage Pipeline & Timebase:
;;;;   1. Starlet NAND DMA Read (#x0D010000): page 3 (2048B) -> MEM1 #x00006000;
;;;;      first 16 bytes carry NIST SP 800-38A F.2.2 AES-128-CBC ciphertext,
;;;;      remaining words 4..511 carry pattern 4E414E00h + i.
;;;;   2. Starlet AES-128-CBC Decrypt DMA (#x0D020000): 16B from #x00006000 -> #x00007000;
;;;;      yields exact NIST plaintext 6BC1BEE2 2E409F96 E93D7E11 7393172A.
;;;;   3. Starlet SHA-1 DMA (#x0D030000): 64B (1 block) from #x00006000;
;;;;      yields exact 5-word digest E801B0BA 5A550F92 D4179229 D9CD0B4A A0EB7CAE.
;;;;   4. Starlet DI INQUIRY (#x0D806000): 32B DMA -> MEM1 #x00004020
;;;;      (device code 00000002h, drive date 20010608h, DI_SR 00000018h).
;;;;   5. Starlet releases Broadway (#x00010000 / EA #x80010000) AFTER the pipeline completes.
;;;;      Broadway reads mftb/mftbu across a spin loop (tb2 > tb1), exchanges Hollywood IPC
;;;;      ping/ACK (A5A50239h) with Starlet's straight-line IRQ handler (no BL), reloads base
;;;;      regs after 0x500, verifies NAND, AES plaintext, SHA-1 H0, DI inquiry, and tb2 > tb1,
;;;;      and stamps verify = 600D0239h.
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

;;; Shared MEM1 layout:
;;;   Mailbox & results (PA 00004000h, Broadway EA 80004000h):
;;;     +00h: ack_status    (A5A50239h LE from Starlet IPC IRQ handler)
;;;     +04h: ipc_done      (00000001h LE from Broadway 0x500 IRQ handler)
;;;     +08h: status_irq    (A5A50239h LE copied from ack_status by Broadway IRQ handler)
;;;     +0Ch: verify        (BE: 600D0239h pass / DEAD0239h fail)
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
  (ref-host-file-put "batch239_di.gcm" img)
  (setq *ref-host-args* '("batch239_di.gcm")))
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

;; Clear shared MEM1 mailbox, NAND buffer, and AES buffer.
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00004000 (* i 4)) 0))
(dotimes (i 512)
  (sys.gc::gc-write32 (+ #x00006000 (* i 4)) 0))
(dotimes (i 4)
  (sys.gc::gc-write32 (+ #x00007000 (* i 4)) 0))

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
(starlet-sram-write32 #x088 #xE59F2020) ; 088: LDR R2, =A5A50239h (0B0h)
(starlet-sram-write32 #x08C #xE5882000) ; 08C: STR R2, [R8, #0x00] ; ack_status
(starlet-sram-write32 #x090 #xE58A8008) ; 090: STR R8, [R10, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x094 #xE3A04015) ; 094: MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x098 #xE58A400C) ; 098: STR R4, [R10, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x09C #xE3A04101) ; 09C: MOV R4, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x0A0 #xE58A4038) ; 0A0: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x0A4 #xE25EF004) ; 0A4: SUBS PC, LR, #4
(starlet-sram-write32 #x0A8 #xE1A00000) ; 0A8: NOP
(starlet-sram-write32 #x0AC #x0D800000) ; 0AC: LIT hw_base
(starlet-sram-write32 #x0B0 #xA5A50239) ; 0B0: LIT ack_status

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

;; 2. Broadway external interrupt handler at physical 00000500h (real mode, MSR[DR]=0):
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (00004000h)
    (li 8 #x00)
    (lwbrx 12 11 8)                      ; ack_status (LE->BE) = A5A50239h
    (li 8 #x08) (stwbrx 12 11 8)         ; status_irq = A5A50239h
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

         ;; --- 1. Broadway Timebase (mftb / mftbu) across a short spin loop ---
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

         ;; --- 2. Hollywood IPC Handshake with Starlet ---
         (lis 3 #xCC00) (ori 3 3 #x3000)
         (li 4 -1) (stw 4 0 3)              ; clear PI_INTSR
         (li 4 #x4000) (stw 4 4 3)          ; PI_INTMR = +int-acr+
         (lis 3 #xCD00)
         (lis 4 #x4000) (stw 4 #x34 3)      ; HW_PPCIRQMASK = +hw-irq-ipc+
         (lis 6 #x0000) (ori 6 6 #x4000)
         (stw 6 0 3)                        ; HW_IPC_PPCMSG = 00004000h
         (li 6 #x11) (stw 6 4 3)            ; HW_IPC_PPCCTRL = IY1|X1
         wait_ipc
         (li 8 #x04) (lwbrx 7 5 8)
         (cmpwi 7 0)
         (beq wait_ipc)

         ;; Reload base registers after 0x500 IRQ handler
         (lis 5 #x8000) (ori 5 5 #x4000)    ; r5 = mailbox EA (80004000h)
         (lis 6 #x8000) (ori 6 6 #x6000)    ; r6 = NAND buf EA (80006000h)
         (lis 12 #x8000) (ori 12 12 #x7000) ; r12 = AES PT buf EA (80007000h)

         ;; --- 3. On-CPU Verification ---
         ;; IPC ACK status == A5A50239h
         (li 8 #x08) (lwbrx 7 5 8)
         (lis 9 #xA5A5) (ori 9 9 #x0239)
         (cmpw 7 9) (bne fail)

         ;; NAND page 3 first word == 7649ABACh, last word (511) == 4E414FFFh
         (lwz 7 #x000 6)
         (lis 9 #x7649) (ori 9 9 #xABAC)
         (cmpw 7 9) (bne fail)
         (lwz 7 #x7FC 6)
         (lis 9 #x4E41) (ori 9 9 #x4FFF)
         (cmpw 7 9) (bne fail)

         ;; AES-128-CBC NIST plaintext (6BC1BEE2 2E409F96 E93D7E11 7393172A)
         (lwz 7 #x00 12) (lis 9 #x6BC1) (ori 9 9 #xBEE2) (cmpw 7 9) (bne fail)
         (lwz 7 #x04 12) (lis 9 #x2E40) (ori 9 9 #x9F96) (cmpw 7 9) (bne fail)
         (lwz 7 #x08 12) (lis 9 #xE93D) (ori 9 9 #x7E11) (cmpw 7 9) (bne fail)
         (lwz 7 #x0C 12) (lis 9 #x7393) (ori 9 9 #x172A) (cmpw 7 9) (bne fail)

         ;; SHA-1 H0 == E801B0BAh
         (li 8 #x40) (lwbrx 7 5 8)
         (lis 9 #xE801) (ori 9 9 #xB0BA)
         (cmpw 7 9) (bne fail)

         ;; DI INQUIRY words (00000002h, 20010608h) & DI_SR (00000018h)
         (lwz 7 #x20 5) (cmpwi 7 2) (bne fail)
         (lwz 7 #x24 5) (lis 9 #x2001) (ori 9 9 #x0608) (cmpw 7 9) (bne fail)
         (li 8 #x54) (lwbrx 7 5 8) (cmpwi 7 #x18) (bne fail)

         ;; Timebase monotonicity: tb2_lo > tb1_lo (unsigned)
         (lwz 7 #x60 5)
         (lwz 9 #x64 5)
         (cmplw 9 7)
         (ble fail)

         (lis 9 #x600D) (ori 9 9 #x0239)
         (stw 9 #x0C 5)
         (b spin)
         fail
         (lis 9 #xDEAD) (ori 9 9 #x0239)
         (stw 9 #x0C 5)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway PC at 80010000h (held in reset until Starlet finishes pipeline).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 2048 4)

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
  (format t "tb: mono ~D hi ~D/~D~%"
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
