;;;; wii_lle_live_starlet_chained_aes_sha_sdhc1_ohci1_broadway_ipc_batch243.lisp - Wii LLE Batch 243:
;;;; Live dual-CPU Starlet ARM926EJ-S chained crypto + secondary buses + Broadway IPC:
;;;;   1. Starlet executes live Hollywood chained crypto & secondary bus probes into MEM1 (PA 00020000h):
;;;;      - 2-part chained AES-128-CBC encrypt & decrypt (NIST SP 800-38A F.2.1/F.2.2) at #x0D020000
;;;;        using CHAIN_IV=1 on Block 2 (no IV reload), capturing HW_ARMIRQFLAG.AES (00000004h).
;;;;      - 2-block (128-byte) chained SHA-1 DMA at #x0D030000 (preserving H0..H4 between blocks),
;;;;        verifying SRC auto-advance to 00020180h and capturing HW_ARMIRQFLAG.SHA (00000008h).
;;;;      - SDHC1 (#x0D080000) capabilities/clock enable + readback.
;;;;      - OHCI1 (#x0D060000) HcRevision / HcRhDescriptorA probe.
;;;;      - Releases Broadway via HW_RESETS (#x0D800194 = FFFFFFFFh) and enters WFI.
;;;;   2. Broadway wakes at PA 00010000h (EA 80010000h), exchanges Hollywood IPC ping/ACK (A5A50243h)
;;;;      with Starlet's straight-line IRQ handler (no BL), reloads base regs after 0x500, verifies
;;;;      every chained AES CT/PT word, all 5 SHA-1 digest words, SDHC1/OHCI1 readbacks, and stamps
;;;;      verify = 600D0243h.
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

;;; Shared MEM1 layout (PA 00020000h / Broadway cached EA 80020000h):
;;;   00020000h..0002001Fh: 32B AES-128-CBC plaintext (NIST SP 800-38A F.2.1 blocks 1 & 2, BE)
;;;   00020020h..0002003Fh: 32B AES-128-CBC chained ciphertext output (BE)
;;;   00020040h..0002005Fh: 32B AES-128-CBC chained decrypted plaintext output (BE)
;;;   00020100h..0002017Fh: 128B (2x64B) SHA-1 input payload ((0x40 + i) & 0xFF)
;;;   00020400h..00020410h: SHA-1 digest H0..H4 (LE from Starlet)
;;;   00020414h: sha_src_post   (LE: 00020180h)
;;;   00020418h: sha_irq        (LE: 00000008h)
;;;   0002041Ch: aes_src_post   (LE: 00020040h)
;;;   00020420h: aes_dst_post   (LE: 00020060h)
;;;   00020424h: aes_irq        (LE: 00000004h)
;;;   00020428h: sdhc1_caps     (LE: 010032B2h)
;;;   0002042Ch: sdhc1_clk      (LE: 000E0103h)
;;;   00020430h: ohci1_rev      (LE: 00000010h)
;;;   00020434h: ohci1_rha      (LE: 00000002h)
;;;   00020500h: ipc_ack        (LE: A5A50243h from Starlet IRQ handler)
;;;   00020504h: ipc_done       (LE: 00000001h from Broadway 0x500 IRQ handler)
;;;   00020508h: status_irq     (LE: A5A50243h copied by Broadway 0x500 IRQ handler)
;;;   0002050Ch: verify         (BE: 600D0243h pass / DEAD0243h fail)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Seed NIST SP 800-38A F.2.1 2-block plaintext (32B, BE words) at PA 00020000h.
(write-ppc-words #x00020000
                 '(#x6BC1BEE2 #x2E409F96 #xE93D7E11 #x7393172A
                   #xAE2D8A57 #x1E03AC9C #x9EB76FAC #x45AF8E51))

;; Clear AES ciphertext & decrypt output buffers (00020020h..0002005Fh).
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00020020 (ash i 2)) 0))

;; Seed 128-byte (2x64B) SHA-1 input payload at PA 00020100h.
(dotimes (i 128)
  (sys.gc::gc-write8 (+ #x00020100 i) (logand (+ #x40 i) #xFF)))

;; Clear MEM1 status/output words.
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00020400 (ash i 2)) 0))
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00020500 (ash i 2)) 0))

;; Clear pending Starlet/PI IRQs and hold Broadway in reset until Starlet finishes.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)

;; 1. Starlet SRAM vectors (000h..01Ch), straight-line IRQ handler (080h..0B0h),
;;    main chained AES/SHA/SDHC1/OHCI1 + Broadway release (200h..38Ch), literals (3C0h..434h).
(starlet-sram-write32 #x000 #xEA00007E) ; 000: Reset -> main (200h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; 004: UND -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; 008: SVC -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; 00C: PABT -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; 010: DABT -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; 014: rsvd -> B .
(starlet-sram-write32 #x018 #xEA000018) ; 018: IRQ -> irq (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; 01C: FIQ -> B .

;; Straight-line IPC IRQ handler (080h): NO BL so LR_irq is never clobbered.
(starlet-sram-write32 #x080 #xE59FA024) ; 080: LDR R10, =HW_BASE (0ACh)
(starlet-sram-write32 #x084 #xE59A8000) ; 084: LDR R8, [R10, #0x00] ; HW_IPC_PPCMSG
(starlet-sram-write32 #x088 #xE59F2020) ; 088: LDR R2, =A5A50243h (0B0h)
(starlet-sram-write32 #x08C #xE5882000) ; 08C: STR R2, [R8, #0x00] ; ipc_ack
(starlet-sram-write32 #x090 #xE58A8008) ; 090: STR R8, [R10, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x094 #xE3A04015) ; 094: MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x098 #xE58A400C) ; 098: STR R4, [R10, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x09C #xE3A04101) ; 09C: MOV R4, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x0A0 #xE58A4038) ; 0A0: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x0A4 #xE25EF004) ; 0A4: SUBS PC, LR, #4
(starlet-sram-write32 #x0A8 #xE1A00000) ; 0A8: NOP
(starlet-sram-write32 #x0AC #x0D800000) ; 0AC: LIT HW_BASE
(starlet-sram-write32 #x0B0 #xA5A50243) ; 0B0: LIT ipc_ack

;; Main entry (200h..38Ch): AES chained enc/dec -> SHA-1 2-blk chained -> SDHC1 -> OHCI1 -> release Broadway -> WFI.
(starlet-sram-write32 #x200 #xE59F01B8) ; 200: LDR R0, =HW_BASE (3C0h)
(starlet-sram-write32 #x204 #xE3A02A01) ; 204: MOV R2, #0x1000
(starlet-sram-write32 #x208 #xE580218C) ; 208: STR R2, [R0, #0x18C] ; HW_BOOT0
(starlet-sram-write32 #x20C #xE59F11B0) ; 20C: LDR R1, =MEM1_DATA (3C4h)
(starlet-sram-write32 #x210 #xE59F41B0) ; 210: LDR R4, =AES_BASE (3C8h)
(starlet-sram-write32 #x214 #xE59F21CC) ; 214: LDR R2, =AES_K0 (3E8h)
(starlet-sram-write32 #x218 #xE584200C) ; 218: STR R2, [R4, #0x0C] ; push AES_KEY[0]
(starlet-sram-write32 #x21C #xE59F21C8) ; 21C: LDR R2, =AES_K1 (3ECh)
(starlet-sram-write32 #x220 #xE584200C) ; 220: STR R2, [R4, #0x0C] ; push AES_KEY[1]
(starlet-sram-write32 #x224 #xE59F21C4) ; 224: LDR R2, =AES_K2 (3F0h)
(starlet-sram-write32 #x228 #xE584200C) ; 228: STR R2, [R4, #0x0C] ; push AES_KEY[2]
(starlet-sram-write32 #x22C #xE59F21C0) ; 22C: LDR R2, =AES_K3 (3F4h)
(starlet-sram-write32 #x230 #xE584200C) ; 230: STR R2, [R4, #0x0C] ; push AES_KEY[3]
(starlet-sram-write32 #x234 #xE59F21BC) ; 234: LDR R2, =AES_IV0 (3F8h)
(starlet-sram-write32 #x238 #xE5842010) ; 238: STR R2, [R4, #0x10] ; push AES_IV[0]
(starlet-sram-write32 #x23C #xE59F21B8) ; 23C: LDR R2, =AES_IV1 (3FCh)
(starlet-sram-write32 #x240 #xE5842010) ; 240: STR R2, [R4, #0x10] ; push AES_IV[1]
(starlet-sram-write32 #x244 #xE59F21B4) ; 244: LDR R2, =AES_IV2 (400h)
(starlet-sram-write32 #x248 #xE5842010) ; 248: STR R2, [R4, #0x10] ; push AES_IV[2]
(starlet-sram-write32 #x24C #xE59F21B0) ; 24C: LDR R2, =AES_IV3 (404h)
(starlet-sram-write32 #x250 #xE5842010) ; 250: STR R2, [R4, #0x10] ; push AES_IV[3]
(starlet-sram-write32 #x254 #xE59F217C) ; 254: LDR R2, =AES_PT_PA (3D8h)
(starlet-sram-write32 #x258 #xE5842004) ; 258: STR R2, [R4, #0x04] ; AES_SRC = 00020000h
(starlet-sram-write32 #x25C #xE59F2178) ; 25C: LDR R2, =AES_CT_PA (3DCh)
(starlet-sram-write32 #x260 #xE5842008) ; 260: STR R2, [R4, #0x08] ; AES_DST = 00020020h
(starlet-sram-write32 #x264 #xE59F219C) ; 264: LDR R2, =AES_ENC1 (408h)
(starlet-sram-write32 #x268 #xE5842000) ; 268: STR R2, [R4, #0x00] ; 1-blk enc (reload IV)
(starlet-sram-write32 #x26C #xE59F2198) ; 26C: LDR R2, =AES_ENC1_CHAIN_IRQ (40Ch)
(starlet-sram-write32 #x270 #xE5842000) ; 270: STR R2, [R4, #0x00] ; 1-blk enc CHAIN_IV|IRQ
(starlet-sram-write32 #x274 #xE5906038) ; 274: LDR R6, [R0, #0x38] ; HW_ARMIRQFLAG
(starlet-sram-write32 #x278 #xE5816024) ; 278: STR R6, [R1, #0x24] ; save aes_irq (00000004h)
(starlet-sram-write32 #x27C #xE3A06004) ; 27C: MOV R6, #0x04 ; +hw-irq-aes+
(starlet-sram-write32 #x280 #xE5806038) ; 280: STR R6, [R0, #0x38] ; W1C HW_ARMIRQFLAG.AES
(starlet-sram-write32 #x284 #xE59F2150) ; 284: LDR R2, =AES_CT_PA (3DCh)
(starlet-sram-write32 #x288 #xE5842004) ; 288: STR R2, [R4, #0x04] ; AES_SRC = 00020020h
(starlet-sram-write32 #x28C #xE59F214C) ; 28C: LDR R2, =AES_DEC_PA (3E0h)
(starlet-sram-write32 #x290 #xE5842008) ; 290: STR R2, [R4, #0x08] ; AES_DST = 00020040h
(starlet-sram-write32 #x294 #xE59F2174) ; 294: LDR R2, =AES_DEC1 (410h)
(starlet-sram-write32 #x298 #xE5842000) ; 298: STR R2, [R4, #0x00] ; 1-blk dec (reload IV)
(starlet-sram-write32 #x29C #xE59F2170) ; 29C: LDR R2, =AES_DEC1_CHAIN (414h)
(starlet-sram-write32 #x2A0 #xE5842000) ; 2A0: STR R2, [R4, #0x00] ; 1-blk dec CHAIN_IV
(starlet-sram-write32 #x2A4 #xE5946004) ; 2A4: LDR R6, [R4, #0x04] ; AES_SRC post
(starlet-sram-write32 #x2A8 #xE581601C) ; 2A8: STR R6, [R1, #0x1C] ; save aes_src_post
(starlet-sram-write32 #x2AC #xE5946008) ; 2AC: LDR R6, [R4, #0x08] ; AES_DST post
(starlet-sram-write32 #x2B0 #xE5816020) ; 2B0: STR R6, [R1, #0x20] ; save aes_dst_post
(starlet-sram-write32 #x2B4 #xE59F4110) ; 2B4: LDR R4, =SHA_BASE (3CCh)
(starlet-sram-write32 #x2B8 #xE59F2158) ; 2B8: LDR R2, =SHA_H0 (418h)
(starlet-sram-write32 #x2BC #xE5842008) ; 2BC: STR R2, [R4, #0x08] ; HW_SHA_H0
(starlet-sram-write32 #x2C0 #xE59F2154) ; 2C0: LDR R2, =SHA_H1 (41Ch)
(starlet-sram-write32 #x2C4 #xE584200C) ; 2C4: STR R2, [R4, #0x0C] ; HW_SHA_H1
(starlet-sram-write32 #x2C8 #xE59F2150) ; 2C8: LDR R2, =SHA_H2 (420h)
(starlet-sram-write32 #x2CC #xE5842010) ; 2CC: STR R2, [R4, #0x10] ; HW_SHA_H2
(starlet-sram-write32 #x2D0 #xE59F214C) ; 2D0: LDR R2, =SHA_H3 (424h)
(starlet-sram-write32 #x2D4 #xE5842014) ; 2D4: STR R2, [R4, #0x14] ; HW_SHA_H3
(starlet-sram-write32 #x2D8 #xE59F2148) ; 2D8: LDR R2, =SHA_H4 (428h)
(starlet-sram-write32 #x2DC #xE5842018) ; 2DC: STR R2, [R4, #0x18] ; HW_SHA_H4
(starlet-sram-write32 #x2E0 #xE59F20FC) ; 2E0: LDR R2, =SHA_SRC_PA (3E4h)
(starlet-sram-write32 #x2E4 #xE5842004) ; 2E4: STR R2, [R4, #0x04] ; HW_SHA_SRC = 00020100h
(starlet-sram-write32 #x2E8 #xE59F213C) ; 2E8: LDR R2, =SHA_CTRL0 (42Ch)
(starlet-sram-write32 #x2EC #xE5842000) ; 2EC: STR R2, [R4, #0x00] ; block 0 (64B, no IRQ)
(starlet-sram-write32 #x2F0 #xE59F2138) ; 2F0: LDR R2, =SHA_CTRL1_IRQ (430h)
(starlet-sram-write32 #x2F4 #xE5842000) ; 2F4: STR R2, [R4, #0x00] ; block 1 (64B, chained, IRQ)
(starlet-sram-write32 #x2F8 #xE5946008) ; 2F8: LDR R6, [R4, #0x08] ; HW_SHA_H0
(starlet-sram-write32 #x2FC #xE5816000) ; 2FC: STR R6, [R1, #0x00] ; save sha_h0
(starlet-sram-write32 #x300 #xE594600C) ; 300: LDR R6, [R4, #0x0C] ; HW_SHA_H1
(starlet-sram-write32 #x304 #xE5816004) ; 304: STR R6, [R1, #0x04] ; save sha_h1
(starlet-sram-write32 #x308 #xE5946010) ; 308: LDR R6, [R4, #0x10] ; HW_SHA_H2
(starlet-sram-write32 #x30C #xE5816008) ; 30C: STR R6, [R1, #0x08] ; save sha_h2
(starlet-sram-write32 #x310 #xE5946014) ; 310: LDR R6, [R4, #0x14] ; HW_SHA_H3
(starlet-sram-write32 #x314 #xE581600C) ; 314: STR R6, [R1, #0x0C] ; save sha_h3
(starlet-sram-write32 #x318 #xE5946018) ; 318: LDR R6, [R4, #0x18] ; HW_SHA_H4
(starlet-sram-write32 #x31C #xE5816010) ; 31C: STR R6, [R1, #0x10] ; save sha_h4
(starlet-sram-write32 #x320 #xE5946004) ; 320: LDR R6, [R4, #0x04] ; HW_SHA_SRC post
(starlet-sram-write32 #x324 #xE5816014) ; 324: STR R6, [R1, #0x14] ; save sha_src_post
(starlet-sram-write32 #x328 #xE5906038) ; 328: LDR R6, [R0, #0x38] ; HW_ARMIRQFLAG
(starlet-sram-write32 #x32C #xE5816018) ; 32C: STR R6, [R1, #0x18] ; save sha_irq
(starlet-sram-write32 #x330 #xE3A06008) ; 330: MOV R6, #0x08 ; +hw-irq-sha+
(starlet-sram-write32 #x334 #xE5806038) ; 334: STR R6, [R0, #0x38] ; W1C HW_ARMIRQFLAG.SHA
(starlet-sram-write32 #x338 #xE59F4090) ; 338: LDR R4, =SD1_BASE (3D0h)
(starlet-sram-write32 #x33C #xE5946040) ; 33C: LDR R6, [R4, #0x40] ; SDHC1 CAPABILITIES
(starlet-sram-write32 #x340 #xE5816028) ; 340: STR R6, [R1, #0x28] ; save sdhc1_caps
(starlet-sram-write32 #x344 #xE59F60E8) ; 344: LDR R6, =SD_CLK_EN (434h)
(starlet-sram-write32 #x348 #xE584602C) ; 348: STR R6, [R4, #0x2C] ; SDHC1 CLOCK_CONTROL
(starlet-sram-write32 #x34C #xE594602C) ; 34C: LDR R6, [R4, #0x2C] ; readback SDHC1 CLOCK_CONTROL
(starlet-sram-write32 #x350 #xE581602C) ; 350: STR R6, [R1, #0x2C] ; save sdhc1_clk
(starlet-sram-write32 #x354 #xE59F4078) ; 354: LDR R4, =OHCI1_BASE (3D4h)
(starlet-sram-write32 #x358 #xE5946000) ; 358: LDR R6, [R4, #0x00] ; OHCI1 HcRevision
(starlet-sram-write32 #x35C #xE5816030) ; 35C: STR R6, [R1, #0x30] ; save ohci1_rev
(starlet-sram-write32 #x360 #xE5946048) ; 360: LDR R6, [R4, #0x48] ; OHCI1 HcRhDescriptorA
(starlet-sram-write32 #x364 #xE5816034) ; 364: STR R6, [R1, #0x34] ; save ohci1_rha
(starlet-sram-write32 #x368 #xE3A02010) ; 368: MOV R2, #0x10 ; IY1
(starlet-sram-write32 #x36C #xE580200C) ; 36C: STR R2, [R0, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x370 #xE3A02101) ; 370: MOV R2, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x374 #xE580203C) ; 374: STR R2, [R0, #0x3C] ; HW_ARMIRQMASK
(starlet-sram-write32 #x378 #xE3E02000) ; 378: MVN R2, #0 ; FFFFFFFFh
(starlet-sram-write32 #x37C #xE5802194) ; 37C: STR R2, [R0, #0x194] ; HW_RESETS (release Broadway)
(starlet-sram-write32 #x380 #xE321F053) ; 380: MSR CPSR_c, #0x53 ; SVC, I=0, F=1
(starlet-sram-write32 #x384 #xE3A02000) ; 384: MOV R2, #0
(starlet-sram-write32 #x388 #xEE072F90) ; 388: MCR p15, 0, R2, c7, c0, 4 ; WFI
(starlet-sram-write32 #x38C #xEAFFFFFC) ; 38C: B wfi_loop (384h)

;; Literal pool (3C0h..434h):
(starlet-sram-write32 #x3C0 #x0D800000) ; 3C0: LIT HW_BASE
(starlet-sram-write32 #x3C4 #x00020400) ; 3C4: LIT MEM1_DATA
(starlet-sram-write32 #x3C8 #x0D020000) ; 3C8: LIT AES_BASE
(starlet-sram-write32 #x3CC #x0D030000) ; 3CC: LIT SHA_BASE
(starlet-sram-write32 #x3D0 #x0D080000) ; 3D0: LIT SD1_BASE
(starlet-sram-write32 #x3D4 #x0D060000) ; 3D4: LIT OHCI1_BASE
(starlet-sram-write32 #x3D8 #x00020000) ; 3D8: LIT AES_PT_PA
(starlet-sram-write32 #x3DC #x00020020) ; 3DC: LIT AES_CT_PA
(starlet-sram-write32 #x3E0 #x00020040) ; 3E0: LIT AES_DEC_PA
(starlet-sram-write32 #x3E4 #x00020100) ; 3E4: LIT SHA_SRC_PA
(starlet-sram-write32 #x3E8 #x2B7E1516) ; 3E8: LIT AES_K0
(starlet-sram-write32 #x3EC #x28AED2A6) ; 3EC: LIT AES_K1
(starlet-sram-write32 #x3F0 #xABF71588) ; 3F0: LIT AES_K2
(starlet-sram-write32 #x3F4 #x09CF4F3C) ; 3F4: LIT AES_K3
(starlet-sram-write32 #x3F8 #x00010203) ; 3F8: LIT AES_IV0
(starlet-sram-write32 #x3FC #x04050607) ; 3FC: LIT AES_IV1
(starlet-sram-write32 #x400 #x08090A0B) ; 400: LIT AES_IV2
(starlet-sram-write32 #x404 #x0C0D0E0F) ; 404: LIT AES_IV3
(starlet-sram-write32 #x408 #x90000000) ; 408: LIT AES_ENC1
(starlet-sram-write32 #x40C #xD4000000) ; 40C: LIT AES_ENC1_CHAIN_IRQ
(starlet-sram-write32 #x410 #x98000000) ; 410: LIT AES_DEC1
(starlet-sram-write32 #x414 #x9C000000) ; 414: LIT AES_DEC1_CHAIN
(starlet-sram-write32 #x418 #x67452301) ; 418: LIT SHA_H0
(starlet-sram-write32 #x41C #xEFCDAB89) ; 41C: LIT SHA_H1
(starlet-sram-write32 #x420 #x98BADCFE) ; 420: LIT SHA_H2
(starlet-sram-write32 #x424 #x10325476) ; 424: LIT SHA_H3
(starlet-sram-write32 #x428 #xC3D2E1F0) ; 428: LIT SHA_H4
(starlet-sram-write32 #x42C #x80000000) ; 42C: LIT SHA_CTRL0
(starlet-sram-write32 #x430 #xC0000000) ; 430: LIT SHA_CTRL1_IRQ
(starlet-sram-write32 #x434 #x000E0101) ; 434: LIT SD_CLK_EN

;; 2. Broadway external interrupt handler at physical 00000500h (real mode, MSR[DR]=0):
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (00020500h)
    (li 8 0)
    (lwbrx 12 11 8)                      ; ipc_ack (LE->BE) = [00020500h]
    (li 8 8)
    (stwbrx 12 11 8)                     ; save status_irq at 00020508h (LE)
    (li 9 1)
    (li 8 4)
    (stwbrx 9 11 8)                      ; ipc_done = 1 at 00020504h (LE)
    (li 9 #x14)
    (stw 9 #x04 10)                      ; HW_IPC_PPCCTRL = IY1|Y1 (ack Y1)
    (lis 9 #x4000)
    (stw 9 #x30 10)                      ; W1C HW_PPCIRQFLAG (+hw-irq-ipc+)
    (lis 10 #x0C00) (ori 10 10 #x3000)
    (li 9 #x4000)
    (stw 9 0 10)                         ; W1C PI_INTSR (+int-acr+)
    (rfi))
  #x500))

;; 3. Broadway main at PA 00010000h (EA 80010000h):
(let ((prog
       '((lis 3 #xCC00) (ori 3 3 #x3000)
         (li 4 -1) (stw 4 0 3)               ; clear PI_INTSR
         (li 4 #x4000) (stw 4 4 3)           ; PI_INTMR = +int-acr+
         (lis 3 #xCD00)
         (lis 4 #x4000) (stw 4 #x34 3)       ; HW_PPCIRQMASK = +hw-irq-ipc+
         (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4) ; MSR[EE] = 1
         ;; Send IPC ping pointing to MEM1 mailbox PA 00020500h.
         (lis 6 #x0002) (ori 6 6 #x0500)
         (stw 6 0 3)                         ; HW_IPC_PPCMSG = 00020500h
         (li 6 #x11) (stw 6 4 3)             ; HW_IPC_PPCCTRL = IY1|X1
         ;; Cached MEM1 base (EA 80020000h -> PA 00020000h).
         (lis 5 #x8002)
         wait
         (li 8 #x504)
         (lwbrx 7 5 8)
         (cmpwi 7 0)
         (beq wait)
         ;; Reload base reg after 0x500 external interrupt.
         (lis 5 #x8002)
         ;; Verify IPC ACK and status_irq == A5A50243h.
         (li 8 #x500) (lwbrx 7 5 8)
         (lis 9 #xA5A5) (ori 9 9 #x0243)
         (cmpw 7 9) (bne fail)
         (li 8 #x508) (lwbrx 7 5 8)
         (cmpw 7 9) (bne fail)
         ;; Verify NIST SP 800-38A F.2.1 2-block chained AES-128-CBC ciphertext (BE).
         (lwz 7 #x020 5) (lis 9 #x7649) (ori 9 9 #xABAC) (cmpw 7 9) (bne fail)
         (lwz 7 #x024 5) (lis 9 #x8119) (ori 9 9 #xB246) (cmpw 7 9) (bne fail)
         (lwz 7 #x028 5) (lis 9 #xCEE9) (ori 9 9 #x8E9B) (cmpw 7 9) (bne fail)
         (lwz 7 #x02C 5) (lis 9 #x12E9) (ori 9 9 #x197D) (cmpw 7 9) (bne fail)
         (lwz 7 #x030 5) (lis 9 #x5086) (ori 9 9 #xCB9B) (cmpw 7 9) (bne fail)
         (lwz 7 #x034 5) (lis 9 #x5072) (ori 9 9 #x19EE) (cmpw 7 9) (bne fail)
         (lwz 7 #x038 5) (lis 9 #x95DB) (ori 9 9 #x113A) (cmpw 7 9) (bne fail)
         (lwz 7 #x03C 5) (lis 9 #x9176) (ori 9 9 #x78B2) (cmpw 7 9) (bne fail)
         ;; Verify NIST SP 800-38A F.2.2 2-block chained AES-128-CBC decrypted plaintext (BE).
         (lwz 7 #x040 5) (lis 9 #x6BC1) (ori 9 9 #xBEE2) (cmpw 7 9) (bne fail)
         (lwz 7 #x044 5) (lis 9 #x2E40) (ori 9 9 #x9F96) (cmpw 7 9) (bne fail)
         (lwz 7 #x048 5) (lis 9 #xE93D) (ori 9 9 #x7E11) (cmpw 7 9) (bne fail)
         (lwz 7 #x04C 5) (lis 9 #x7393) (ori 9 9 #x172A) (cmpw 7 9) (bne fail)
         (lwz 7 #x050 5) (lis 9 #xAE2D) (ori 9 9 #x8A57) (cmpw 7 9) (bne fail)
         (lwz 7 #x054 5) (lis 9 #x1E03) (ori 9 9 #xAC9C) (cmpw 7 9) (bne fail)
         (lwz 7 #x058 5) (lis 9 #x9EB7) (ori 9 9 #x6FAC) (cmpw 7 9) (bne fail)
         (lwz 7 #x05C 5) (lis 9 #x45AF) (ori 9 9 #x8E51) (cmpw 7 9) (bne fail)
         ;; Verify AES post-DMA SRC/DST & IRQ flag (LE).
         (li 8 #x41C) (lwbrx 7 5 8)
         (lis 9 #x0002) (ori 9 9 #x0040) (cmpw 7 9) (bne fail)
         (li 8 #x420) (lwbrx 7 5 8)
         (lis 9 #x0002) (ori 9 9 #x0060) (cmpw 7 9) (bne fail)
         (li 8 #x424) (lwbrx 7 5 8)
         (cmpwi 7 4) (bne fail)
         ;; Verify 2-block chained SHA-1 digest H0..H4, SRC post & IRQ flag (LE).
         (li 8 #x400) (lwbrx 7 5 8) (lis 9 #x349E) (ori 9 9 #xAB84) (cmpw 7 9) (bne fail)
         (li 8 #x404) (lwbrx 7 5 8) (lis 9 #xC316) (ori 9 9 #x2C39) (cmpw 7 9) (bne fail)
         (li 8 #x408) (lwbrx 7 5 8) (lis 9 #x0E42) (ori 9 9 #xAEB8) (cmpw 7 9) (bne fail)
         (li 8 #x40C) (lwbrx 7 5 8) (lis 9 #xF660) (ori 9 9 #x3ADB) (cmpw 7 9) (bne fail)
         (li 8 #x410) (lwbrx 7 5 8) (lis 9 #x933C) (ori 9 9 #x63BA) (cmpw 7 9) (bne fail)
         (li 8 #x414) (lwbrx 7 5 8)
         (lis 9 #x0002) (ori 9 9 #x0180) (cmpw 7 9) (bne fail)
         (li 8 #x418) (lwbrx 7 5 8)
         (cmpwi 7 8) (bne fail)
         ;; Verify SDHC1 capabilities/clock & OHCI1 HcRevision/HcRhDescriptorA (LE).
         (li 8 #x428) (lwbrx 7 5 8) (lis 9 #x0100) (ori 9 9 #x32B2) (cmpw 7 9) (bne fail)
         (li 8 #x42C) (lwbrx 7 5 8) (lis 9 #x000E) (ori 9 9 #x0103) (cmpw 7 9) (bne fail)
         (li 8 #x430) (lwbrx 7 5 8) (cmpwi 7 #x10) (bne fail)
         (li 8 #x434) (lwbrx 7 5 8) (cmpwi 7 2) (bne fail)
         ;; Stamp verify = 600D0243h.
         (lis 9 #x600D) (ori 9 9 #x0243)
         (stw 9 #x50C 5)
         (b spin)
         fail
         (lis 9 #xDEAD) (ori 9 9 #x0243)
         (stw 9 #x50C 5)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway PC at 80010000h (held in reset until Starlet completes chained crypto & probes).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 4096 4)

(format t "aes-ct: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
        (sys.gc::gc-read32 #x00020020)
        (sys.gc::gc-read32 #x00020024)
        (sys.gc::gc-read32 #x00020028)
        (sys.gc::gc-read32 #x0002002C)
        (sys.gc::gc-read32 #x00020030)
        (sys.gc::gc-read32 #x00020034)
        (sys.gc::gc-read32 #x00020038)
        (sys.gc::gc-read32 #x0002003C))
(format t "aes-pt: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X src ~8,'0X dst ~8,'0X irq ~8,'0X~%"
        (sys.gc::gc-read32 #x00020040)
        (sys.gc::gc-read32 #x00020044)
        (sys.gc::gc-read32 #x00020048)
        (sys.gc::gc-read32 #x0002004C)
        (sys.gc::gc-read32 #x00020050)
        (sys.gc::gc-read32 #x00020054)
        (sys.gc::gc-read32 #x00020058)
        (sys.gc::gc-read32 #x0002005C)
        (mem1-read32-le #x0002041C)
        (mem1-read32-le #x00020420)
        (mem1-read32-le #x00020424))
(format t "sha1: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X src ~8,'0X irq ~8,'0X~%"
        (mem1-read32-le #x00020400)
        (mem1-read32-le #x00020404)
        (mem1-read32-le #x00020408)
        (mem1-read32-le #x0002040C)
        (mem1-read32-le #x00020410)
        (mem1-read32-le #x00020414)
        (mem1-read32-le #x00020418))
(format t "buses: sdhc1-caps ~8,'0X sdhc1-clk ~8,'0X ohci1-rev ~8,'0X ohci1-rha ~8,'0X~%"
        (mem1-read32-le #x00020428)
        (mem1-read32-le #x0002042C)
        (mem1-read32-le #x00020430)
        (mem1-read32-le #x00020434))
(format t "ipc: ack ~8,'0X irq ~8,'0X done ~D verify ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
        (mem1-read32-le #x00020500)
        (mem1-read32-le #x00020508)
        (mem1-read32-le #x00020504)
        (sys.gc::gc-read32 #x0002050C)
        (sys.gc::hw-read32 #x038)
        (sys.gc::hw-read32 #x030))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
