;;;; wii_lle_live_coldboot_full_system_grand_milestone_batch225.lisp - Wii LLE Grand Milestone Batch 225:
;;;; Unified Live Cold-Boot Boot0 ROM -> Stage-1 SRAM -> Starlet MMU/DDR/SEEPROM/Crypto/SDHC1/OHCI1/GPIO-IRQ
;;;; -> Broadway Release -> Broadway GX->XFB + EXI + Hollywood IPC (Combines Batches 221-224)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(defun write-ppc-words (pa words)
  (let ((a pa))
    (dolist (w words)
      (sys.gc::gc-write32 a w)
      (setq a (+ a 4)))))

(defun mem2-read32-le (pa)
  (logior (sys.gc::gc-read8 pa)
          (ash (sys.gc::gc-read8 (+ pa 1)) 8)
          (ash (sys.gc::gc-read8 (+ pa 2)) 16)
          (ash (sys.gc::gc-read8 (+ pa 3)) 24)))

(defun gx-bp-insns (reg val)
  (let ((hi (logior (ash (logand reg #xFF) 8) (logand (ash val -16) #xFF)))
        (lo (logand val #xFFFF)))
    `((li 4 #x61) (stb 4 0 18)
      (lis 4 ,hi) (ori 4 4 ,lo) (stw 4 0 18))))

(defun gx-xf-insns (addr val)
  (let ((hi (logand (ash val -16) #xFFFF))
        (lo (logand val #xFFFF)))
    `((li 4 #x10) (stb 4 0 18)
      (li 4 0) (sth 4 0 18)
      (li 4 ,(logand addr #xFFFF)) (sth 4 0 18)
      (lis 4 ,hi) (ori 4 4 ,lo) (stw 4 0 18))))

(defun gx-cp-insns (reg val)
  (let ((hi (logand (ash val -16) #xFFFF))
        (lo (logand val #xFFFF)))
    `((li 4 #x08) (stb 4 0 18)
      (li 4 ,(logand reg #xFF)) (stb 4 0 18)
      (lis 4 ,hi) (ori 4 4 ,lo) (stw 4 0 18))))

(defun gx-vtx-r20-insns (x y z)
  `((li 4 ,x) (sth 4 0 18)
    (li 4 ,y) (sth 4 0 18)
    (li 4 ,z) (sth 4 0 18)
    (stw 20 0 18)))

;;; Shared MEM2 mailbox layout (PA 10004000h, Starlet VA 20004000h, Broadway EA D0004000h):
;;;   +00h: otp0           (57494925h)   +54h: ddr_prot      (00001234h)
;;;   +04h: boot0_magic    (B0070000h)   +58h: clk_val       (00000043h)
;;;   +08h: stage1_magic   (B0070225h)   +5Ch: pll_ai        (12345678h)
;;;   +0Ch: boot0_post     (00001000h)   +60h: pll_ai_ext    (0000BEEFh)
;;;   +10h: vec_irq_post   (EA000040h)   +64h: seeprom_w3    (0000CAFEh)
;;;   +14h: req_va_saved   (20004000h)   +68h: sdhc1_caps    (010032B2h)
;;;   +18h: sctlr_saved    (M=1, V=1)    +6Ch: sdhc1_resp0   (000001AAh)
;;;   +1Ch: gpio_irq_seen  (00000800h)   +70h: sdhc1_intsts  (00000001h)
;;;   +20h: sha_h0         (93897D92h)   +74h: ohci1_rev     (00000010h)
;;;   +24h: sha_h1         (BA71BE70h)   +78h: ohci1_rhdesca (00000002h)
;;;   +28h: sha_h2         (21007E6Dh)   +7Ch: ohci1_ctrl    (00000080h)
;;;   +2Ch: sha_h3         (93266A12h)   +80h: rst_post      (FFFFFFFFh)
;;;   +30h: sha_h4         (8F653C38h)   +84h: gx_color      (2080E0FFh)
;;;   +34h: sha_src_post   (10004180h)   +88h: ack_status    (A5A50225h)
;;;   +38h: sha_irq_seen   (00000008h)   +8Ch: done          (1)
;;;   +3Ch: aes_chain_ok   (1)           +90h: status_irq    (A5A50225h)
;;;   +40h: aes_dec_ok     (1)           +94h: sram_hdr (BE) (002CFFD0h)
;;;   +44h: ddr_init_pre   (00000001h)   +98h: exi_csr  (BE) (0000010Ch)
;;;   +48h: ddr_phy_pre    (00000001h)   +9Ch: efb_px   (BE) (FF2080E0h)
;;;   +4Ch: ddr_init_post  (000000A1h)   +A0h: xfb_px   (BE) (6FB86F4Fh)
;;;   +50h: ddr_phy_post   (00000055h)   +A4h: verify_ok(BE) (600D0225h)
;;;
;;; DMA buffers in MEM2:
;;;   10004100h..17Fh: 128-byte SHA-1 boot payload
;;;   10004180h..19Fh: 32-byte AES-128-CBC plaintext
;;;   10004200h..21Fh: 32-byte single-shot 2-block ciphertext
;;;   10004220h..23Fh: 32-byte chained 1+1-block ciphertext
;;;   10004240h..25Fh: 32-byte chained 1+1-block decrypted output

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)
(starlet-set-otp-word 0 #x57494925)
(starlet-set-seeprom-word 3 #xCAFE)

;; Clear shared mailbox words.
(dotimes (i 48)
  (sys.gc::gc-write32 (+ #x10004000 (* i 4)) 0))

;; Seed 128-byte (2 x 64B) SHA-1 boot payload at PA 10004100h.
(dotimes (i 128)
  (sys.gc::gc-write8 (+ #x10004100 i) (logand (+ #x30 i) #xFF)))

;; Seed 32-byte AES plaintext at PA 10004180h and zero ciphertext/output buffers.
(dotimes (i 32)
  (sys.gc::gc-write8 (+ #x10004180 i) (logand (+ #x40 i) #xFF))
  (sys.gc::gc-write8 (+ #x10004200 i) 0)
  (sys.gc::gc-write8 (+ #x10004220 i) 0)
  (sys.gc::gc-write8 (+ #x10004240 i) 0))

;; Clear MEM1 XFB target word at PA 00020000h.
(sys.gc::gc-write32 #x00020000 0)

;; Enable GX CP linked FIFO and PE alpha read mode 2; clear EFB [0..15]x[0..15].
(sys.gc::gc-write16 #x0C000002 #x0011)
(sys.gc::gc-write16 #x0C001008 #x0002)
(dotimes (y 16)
  (dotimes (x 16)
    (sys.gc::gc-write32 (+ #x08000000 (* y 4096) (* x 4)) #x00000000)
    (sys.gc::gc-write32 (+ #x08400000 (* y 4096) (* x 4)) #x00FFFFFF)))

;; Build ARMv5TEJ L1 section table in MEM1 at PA 00004000h (little-endian descriptors):
;; Away from Broadway code at PA 00010000h (EA 80010000h).
(mem-write 32 #x00004340 #x0D000C02 :le) ; L1[0x0D0]: VA 0D000000h -> PA 0D000000h (AES/SHA/OHCI1/SDHC1)
(mem-write 32 #x00004350 #x0D400C02 :le) ; L1[0x0D4]: VA 0D400000h -> PA 0D400000h (low SRAM Stage-1 code)
(mem-write 32 #x00004360 #x0D800C02 :le) ; L1[0x0D8]: VA 0D800000h -> PA 0D800000h (Hollywood MMIO + DDR)
(mem-write 32 #x00004800 #x10000C02 :le) ; L1[0x200]: VA 20000000h -> PA 10000000h (MEM2 virtual alias)
(mem-write 32 #x00007FFC #xFFF00C02 :le) ; L1[0xFFF]: VA FFF00000h -> PA FFF00000h (high SRAM vectors)

;; Clear pending Starlet/PI IRQs and prime Hollywood GPIO IRQ.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x0EC #x00000001) ; HW_GPIO_INTLVL bit 0 = high/rising
(sys.gc::hw-write32 #x0F4 #x00000001) ; HW_GPIO_INTMASK bit 0 enable
(sys.gc::hw-gpio-drive #x00000001 #x00000001)

;; Hold Broadway in hardware reset (HW_RESETS bit 5 SRSTB_CPU = 0).
(sys.gc::hw-write32 #x194 #xFFFFFFDF)

;; 1. Boot0 ROM image at FFFF0000h (active while HW_BOOT0 bit 12 == 0).
(starlet-boot0-write32 #x000 #xEA00000E) ; Reset -> boot0_start (040h)
(starlet-boot0-write32 #x004 #xEAFFFFFE) ; UND -> B .
(starlet-boot0-write32 #x008 #xEAFFFFFE) ; SVC -> B .
(starlet-boot0-write32 #x00C #xEAFFFFFE) ; PABT -> B .
(starlet-boot0-write32 #x010 #xEAFFFFFE) ; DABT -> B .
(starlet-boot0-write32 #x014 #xEAFFFFFE) ; rsvd -> B .
(starlet-boot0-write32 #x018 #xEAFFFFFE) ; IRQ -> B .
(starlet-boot0-write32 #x01C #xEAFFFFFE) ; FIQ -> B .
(starlet-boot0-write32 #x040 #xE59F0028) ; LDR R0, =0D800000 ; hw_base
(starlet-boot0-write32 #x044 #xE59F1028) ; LDR R1, =10004000 ; mb_pa
(starlet-boot0-write32 #x048 #xE3A02102) ; R2 = 80000000h (OTP read slot 0)
(starlet-boot0-write32 #x04C #xE58021EC) ; HW_OTP_CMD = 80000000h
(starlet-boot0-write32 #x050 #xE59031F0) ; R3 = HW_OTP_DATA (57494925h)
(starlet-boot0-write32 #x054 #xE5813000) ; save otp0 at +00h
(starlet-boot0-write32 #x058 #xE59F2018) ; LDR R2, =B0070000 ; boot0_magic
(starlet-boot0-write32 #x05C #xE5812004) ; save boot0_magic at +04h
(starlet-boot0-write32 #x060 #xE59F4014) ; LDR R4, =0D400200 ; stage1_entry
(starlet-boot0-write32 #x064 #xE12FFF14) ; BX R4 -> Stage-1 SRAM 0D400200h
(starlet-boot0-write32 #x068 #xE1A00000) ; NOP align
(starlet-boot0-write32 #x06C #xE1A00000) ; NOP align
(starlet-boot0-write32 #x070 #x0D800000) ; LIT hw_base
(starlet-boot0-write32 #x074 #x10004000) ; LIT mb_pa
(starlet-boot0-write32 #x078 #xB0070000) ; LIT boot0_magic
(starlet-boot0-write32 #x07C #x0D400200) ; LIT stage1_entry

;; 2. Stage-1 SRAM vectors (000h..01Ch), straight-line IRQ handler (120h), and Stage-1 entry (200h).
;;    IRQ handler @ 120h NEVER clobbers LR_irq with BL.
(starlet-sram-write32 #x000 #xEAFFFFFE) ; Reset -> B .
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UND -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; SVC -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; DABT -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; rsvd -> B .
(starlet-sram-write32 #x018 #xEA000040) ; IRQ -> irq (120h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ -> B .
;; IRQ handler @ 120h (straight-line, no BL)
(starlet-sram-write32 #x120 #xE59FA028) ; LDR R10, =0D800000 ; hw_base
(starlet-sram-write32 #x124 #xE59A8000) ; R8 = HW_IPC_PPCMSG (10004000h)
(starlet-sram-write32 #x128 #xE59F2024) ; LDR R2, =2080E0FF ; gx_color (RGBA8)
(starlet-sram-write32 #x12C #xE5892084) ; save gx_color at +84h via VA R9 (20004000h)
(starlet-sram-write32 #x130 #xE59F2020) ; LDR R2, =A5A50225 ; ack_status
(starlet-sram-write32 #x134 #xE5892088) ; save ack_status at +88h via VA R9 (20004000h)
(starlet-sram-write32 #x138 #xE58A8008) ; HW_IPC_ARMMSG = 10004000h
(starlet-sram-write32 #x13C #xE3A04015) ; R4 = IY1|Y1|X1
(starlet-sram-write32 #x140 #xE58A400C) ; HW_IPC_ARMCTRL = IY1|Y1|X1
(starlet-sram-write32 #x144 #xE3A04101) ; R4 = 40000000h (+hw-irq-ipc+)
(starlet-sram-write32 #x148 #xE58A4038) ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x14C #xE25EF004) ; SUBS PC, LR, #4
(starlet-sram-write32 #x150 #x0D800000) ; LIT hw_base
(starlet-sram-write32 #x154 #x2080E0FF) ; LIT gx_color (RGBA8)
(starlet-sram-write32 #x158 #xA5A50225) ; LIT ack_status
;; Stage-1 SRAM entry @ 200h (physical 0D400200h)
(starlet-sram-write32 #x200 #xE59F0368) ; LDR R0, =0D800000 ; hw_base
(starlet-sram-write32 #x204 #xE3A02A01) ; R2 = 00001000h (disable Boot0)
(starlet-sram-write32 #x208 #xE580218C) ; HW_BOOT0 = 1000h
(starlet-sram-write32 #x20C #xE590318C) ; R3 = HW_BOOT0 readback
(starlet-sram-write32 #x210 #xE59F435C) ; LDR R4, =FFFF0018 ; high_irq_vec
(starlet-sram-write32 #x214 #xE5945000) ; R5 = [FFFF0018h]
(starlet-sram-write32 #x218 #xE59F2358) ; LDR R2, =00004000 ; l1_pa
(starlet-sram-write32 #x21C #xEE022F10) ; MCR p15, 0, R2, c2, c0, 0 ; TTBR0
(starlet-sram-write32 #x220 #xE3A02003) ; R2 = 3 (domain 0 manager)
(starlet-sram-write32 #x224 #xEE032F10) ; MCR p15, 0, R2, c3, c0, 0 ; DACR
(starlet-sram-write32 #x228 #xEE112F10) ; MRC p15, 0, R2, c1, c0, 0 ; SCTLR
(starlet-sram-write32 #x22C #xE3822001) ; SCTLR.M = 1
(starlet-sram-write32 #x230 #xEE012F10) ; MCR p15, 0, R2, c1, c0, 0 ; enable MMU
(starlet-sram-write32 #x234 #xE59F9340) ; LDR R9, =20004000 ; mb_va
(starlet-sram-write32 #x238 #xE589300C) ; save boot0_post at +0Ch
(starlet-sram-write32 #x23C #xE5895010) ; save vec_irq_post at +10h
(starlet-sram-write32 #x240 #xE5899014) ; save req_va_saved (20004000h) at +14h
(starlet-sram-write32 #x244 #xEE116F10) ; MRC p15, 0, R6, c1, c0, 0 ; SCTLR
(starlet-sram-write32 #x248 #xE5896018) ; save sctlr_saved at +18h
(starlet-sram-write32 #x24C #xE5902038) ; R2 = HW_ARMIRQFLAG
(starlet-sram-write32 #x250 #xE589201C) ; save gpio_irq_seen at +1Ch
(starlet-sram-write32 #x254 #xE3A02001) ; R2 = 1
(starlet-sram-write32 #x258 #xE58020F0) ; W1C HW_GPIO_INTFLAG bit 0
(starlet-sram-write32 #x25C #xE3A02B02) ; R2 = 00000800h (+hw-irq-arm-gpio+)
(starlet-sram-write32 #x260 #xE5802038) ; W1C HW_ARMIRQFLAG.GPIO
(starlet-sram-write32 #x264 #xE59F4314) ; LDR R4, =0D030000 ; sha_base
(starlet-sram-write32 #x268 #xE59F2314) ; LDR R2, =67452301 ; sha_h0
(starlet-sram-write32 #x26C #xE5842008) ; HW_SHA_H0
(starlet-sram-write32 #x270 #xE59F2310) ; LDR R2, =EFCDAB89 ; sha_h1
(starlet-sram-write32 #x274 #xE584200C) ; HW_SHA_H1
(starlet-sram-write32 #x278 #xE59F230C) ; LDR R2, =98BADCFE ; sha_h2
(starlet-sram-write32 #x27C #xE5842010) ; HW_SHA_H2
(starlet-sram-write32 #x280 #xE59F2308) ; LDR R2, =10325476 ; sha_h3
(starlet-sram-write32 #x284 #xE5842014) ; HW_SHA_H3
(starlet-sram-write32 #x288 #xE59F2304) ; LDR R2, =C3D2E1F0 ; sha_h4
(starlet-sram-write32 #x28C #xE5842018) ; HW_SHA_H4
(starlet-sram-write32 #x290 #xE59F2300) ; LDR R2, =10004100 ; sha_src
(starlet-sram-write32 #x294 #xE5842004) ; HW_SHA_SRC = 10004100h
(starlet-sram-write32 #x298 #xE59F22FC) ; LDR R2, =80000000 ; sha_ctrl0
(starlet-sram-write32 #x29C #xE5842000) ; HW_SHA_CTRL blk 0 (EXEC, 1 blk, no IRQ)
(starlet-sram-write32 #x2A0 #xE59F22F8) ; LDR R2, =C0000000 ; sha_ctrl1
(starlet-sram-write32 #x2A4 #xE5842000) ; HW_SHA_CTRL blk 1 (EXEC|IRQ, 1 blk chained)
(starlet-sram-write32 #x2A8 #xE5942008) ; R2 = HW_SHA_H0
(starlet-sram-write32 #x2AC #xE5892020) ; save sha_h0 at +20h
(starlet-sram-write32 #x2B0 #xE594200C) ; R2 = HW_SHA_H1
(starlet-sram-write32 #x2B4 #xE5892024) ; save sha_h1 at +24h
(starlet-sram-write32 #x2B8 #xE5942010) ; R2 = HW_SHA_H2
(starlet-sram-write32 #x2BC #xE5892028) ; save sha_h2 at +28h
(starlet-sram-write32 #x2C0 #xE5942014) ; R2 = HW_SHA_H3
(starlet-sram-write32 #x2C4 #xE589202C) ; save sha_h3 at +2Ch
(starlet-sram-write32 #x2C8 #xE5942018) ; R2 = HW_SHA_H4
(starlet-sram-write32 #x2CC #xE5892030) ; save sha_h4 at +30h
(starlet-sram-write32 #x2D0 #xE5942004) ; R2 = HW_SHA_SRC post (10004180h)
(starlet-sram-write32 #x2D4 #xE5892034) ; save sha_src_post at +34h
(starlet-sram-write32 #x2D8 #xE5902038) ; R2 = HW_ARMIRQFLAG
(starlet-sram-write32 #x2DC #xE5892038) ; save sha_irq_seen at +38h
(starlet-sram-write32 #x2E0 #xE3A02008) ; R2 = 8 (+hw-irq-sha+)
(starlet-sram-write32 #x2E4 #xE5802038) ; W1C HW_ARMIRQFLAG.SHA
(starlet-sram-write32 #x2E8 #xE59FB2B4) ; LDR R11, =0D020000 ; aes_base
(starlet-sram-write32 #x2EC #xE59F22B4) ; LDR R2, =00112233 ; aes_key 00112233
(starlet-sram-write32 #x2F0 #xE58B200C) ; push AES_KEY
(starlet-sram-write32 #x2F4 #xE59F22B0) ; LDR R2, =44556677 ; aes_key 44556677
(starlet-sram-write32 #x2F8 #xE58B200C) ; push AES_KEY
(starlet-sram-write32 #x2FC #xE59F22AC) ; LDR R2, =8899AABB ; aes_key 8899AABB
(starlet-sram-write32 #x300 #xE58B200C) ; push AES_KEY
(starlet-sram-write32 #x304 #xE59F22A8) ; LDR R2, =CCDDEEFF ; aes_key CCDDEEFF
(starlet-sram-write32 #x308 #xE58B200C) ; push AES_KEY
(starlet-sram-write32 #x30C #xE59F22A4) ; LDR R2, =01020304 ; aes_iv 01020304
(starlet-sram-write32 #x310 #xE58B2010) ; push AES_IV
(starlet-sram-write32 #x314 #xE59F22A0) ; LDR R2, =05060708 ; aes_iv 05060708
(starlet-sram-write32 #x318 #xE58B2010) ; push AES_IV
(starlet-sram-write32 #x31C #xE59F229C) ; LDR R2, =090A0B0C ; aes_iv 090A0B0C
(starlet-sram-write32 #x320 #xE58B2010) ; push AES_IV
(starlet-sram-write32 #x324 #xE59F2298) ; LDR R2, =0D0E0F10 ; aes_iv 0D0E0F10
(starlet-sram-write32 #x328 #xE58B2010) ; push AES_IV
(starlet-sram-write32 #x32C #xE59F2294) ; LDR R2, =10004180 ; aes_pt_pa
(starlet-sram-write32 #x330 #xE58B2004) ; AES_SRC = pt (10004180h)
(starlet-sram-write32 #x334 #xE59F2290) ; LDR R2, =10004200 ; aes_ct1_pa
(starlet-sram-write32 #x338 #xE58B2008) ; AES_DST = ct_one (10004200h)
(starlet-sram-write32 #x33C #xE59F228C) ; LDR R2, =90000001 ; aes_enc2
(starlet-sram-write32 #x340 #xE58B2000) ; AES_CTRL = enc2
(starlet-sram-write32 #x344 #xE59F227C) ; LDR R2, =10004180 ; aes_pt_pa
(starlet-sram-write32 #x348 #xE58B2004) ; AES_SRC = pt0
(starlet-sram-write32 #x34C #xE59F2280) ; LDR R2, =10004220 ; aes_ct2_pa
(starlet-sram-write32 #x350 #xE58B2008) ; AES_DST = ct_two0 (10004220h)
(starlet-sram-write32 #x354 #xE59F227C) ; LDR R2, =90000000 ; aes_enc1
(starlet-sram-write32 #x358 #xE58B2000) ; AES_CTRL = enc1
(starlet-sram-write32 #x35C #xE59F2278) ; LDR R2, =94000000 ; aes_enc1c
(starlet-sram-write32 #x360 #xE58B2000) ; AES_CTRL = enc1c (CHAIN_IV)
(starlet-sram-write32 #x364 #xE59F5274) ; LDR R5, =20004200 ; aes_ct1_va
(starlet-sram-write32 #x368 #xE59F6274) ; LDR R6, =20004220 ; aes_ct2_va
(starlet-sram-write32 #x36C #xE3A03008) ; R3 = 8 words
(starlet-sram-write32 #x370 #xE3A02001) ; R2 = 1 (match)
(starlet-sram-write32 #x374 #xE4954004) ; LDR R4, [R5], #4
(starlet-sram-write32 #x378 #xE4967004) ; LDR R7, [R6], #4
(starlet-sram-write32 #x37C #xE1540007) ; CMP R4, R7
(starlet-sram-write32 #x380 #x13A02000) ; MOVNE R2, #0
(starlet-sram-write32 #x384 #xE2533001) ; SUBS R3, R3, #1
(starlet-sram-write32 #x388 #x1AFFFFF9) ; BNE cmp_enc
(starlet-sram-write32 #x38C #xE589203C) ; save aes_chain_ok at +3Ch
(starlet-sram-write32 #x390 #xE59F223C) ; LDR R2, =10004220 ; aes_ct2_pa
(starlet-sram-write32 #x394 #xE58B2004) ; AES_SRC = ct_two0
(starlet-sram-write32 #x398 #xE59F2248) ; LDR R2, =10004240 ; aes_out_pa
(starlet-sram-write32 #x39C #xE58B2008) ; AES_DST = pt_out0 (10004240h)
(starlet-sram-write32 #x3A0 #xE59F2244) ; LDR R2, =98000000 ; aes_dec1
(starlet-sram-write32 #x3A4 #xE58B2000) ; AES_CTRL = dec1
(starlet-sram-write32 #x3A8 #xE59F2240) ; LDR R2, =9C000000 ; aes_dec1c
(starlet-sram-write32 #x3AC #xE58B2000) ; AES_CTRL = dec1c (CHAIN_IV)
(starlet-sram-write32 #x3B0 #xE59F523C) ; LDR R5, =20004180 ; aes_pt_va
(starlet-sram-write32 #x3B4 #xE59F623C) ; LDR R6, =20004240 ; aes_out_va
(starlet-sram-write32 #x3B8 #xE3A03008) ; R3 = 8 words
(starlet-sram-write32 #x3BC #xE3A02001) ; R2 = 1 (match)
(starlet-sram-write32 #x3C0 #xE4954004) ; LDR R4, [R5], #4
(starlet-sram-write32 #x3C4 #xE4967004) ; LDR R7, [R6], #4
(starlet-sram-write32 #x3C8 #xE1540007) ; CMP R4, R7
(starlet-sram-write32 #x3CC #x13A02000) ; MOVNE R2, #0
(starlet-sram-write32 #x3D0 #xE2533001) ; SUBS R3, R3, #1
(starlet-sram-write32 #x3D4 #x1AFFFFF9) ; BNE cmp_dec
(starlet-sram-write32 #x3D8 #xE5892040) ; save aes_dec_ok at +40h
(starlet-sram-write32 #x3DC #xE59FB218) ; LDR R11, =0D8B4000 ; ddr_base
(starlet-sram-write32 #x3E0 #xE59B2220) ; MEM_DDR_INIT pre
(starlet-sram-write32 #x3E4 #xE5892044) ; save ddr_init_pre at +44h
(starlet-sram-write32 #x3E8 #xE59B2288) ; DDR PHY pre
(starlet-sram-write32 #x3EC #xE5892048) ; save ddr_phy_pre at +48h
(starlet-sram-write32 #x3F0 #xE3A020A0) ; R2 = A0h
(starlet-sram-write32 #x3F4 #xE58B2220) ; write MEM_DDR_INIT = A0h
(starlet-sram-write32 #x3F8 #xE59B2220) ; readback MEM_DDR_INIT -> A1h
(starlet-sram-write32 #x3FC #xE589204C) ; save ddr_init_post at +4Ch
(starlet-sram-write32 #x400 #xE3A02054) ; R2 = 54h
(starlet-sram-write32 #x404 #xE58B2288) ; write DDR PHY = 54h
(starlet-sram-write32 #x408 #xE59B2288) ; readback DDR PHY -> 55h
(starlet-sram-write32 #x40C #xE5892050) ; save ddr_phy_post at +50h
(starlet-sram-write32 #x410 #xE3A02C12) ; R2 = 1200h
(starlet-sram-write32 #x414 #xE3822034) ; R2 = 1234h
(starlet-sram-write32 #x418 #xE58B2200) ; write 0D8B4200h = 1234h
(starlet-sram-write32 #x41C #xE59B2200) ; readback 0D8B4200h
(starlet-sram-write32 #x420 #xE5892054) ; save ddr_prot at +54h
(starlet-sram-write32 #x424 #xE3A02043) ; R2 = 43h
(starlet-sram-write32 #x428 #xE5802190) ; write HW_CLOCKS = 43h
(starlet-sram-write32 #x42C #xE5902190) ; readback HW_CLOCKS
(starlet-sram-write32 #x430 #xE5892058) ; save clk_val at +58h
(starlet-sram-write32 #x434 #xE59F21C4) ; LDR R2, =12345678 ; pll_ai_val
(starlet-sram-write32 #x438 #xE58021D0) ; write HW_PLLAI
(starlet-sram-write32 #x43C #xE59021D0) ; readback HW_PLLAI
(starlet-sram-write32 #x440 #xE589205C) ; save pll_ai at +5Ch
(starlet-sram-write32 #x444 #xE59F21B8) ; LDR R2, =0000BEEF ; pll_ext_val
(starlet-sram-write32 #x448 #xE58021CC) ; write HW_PLLAIEXT
(starlet-sram-write32 #x44C #xE59021CC) ; readback HW_PLLAIEXT
(starlet-sram-write32 #x450 #xE5892060) ; save pll_ai_ext at +60h
(starlet-sram-write32 #x454 #xE3A02B07) ; CS|CLK|MOSI outputs
(starlet-sram-write32 #x458 #xE58020E4) ; HW_GPIO_DIR = 1C00h
(starlet-sram-write32 #x45C #xE3A01000) ; CS=0
(starlet-sram-write32 #x460 #xE58010E0) ; HW_GPIO_OUT = 0
(starlet-sram-write32 #x464 #xE3A02003) ; addr 3
(starlet-sram-write32 #x468 #xE3822C03) ; READ cmd | addr 3
(starlet-sram-write32 #x46C #xE3A0300A) ; 10 cmd bits
(starlet-sram-write32 #x470 #xE3A01B01) ; CS=1
(starlet-sram-write32 #x474 #xE3120C02) ; test MSB
(starlet-sram-write32 #x478 #x13811A01) ; ORRNE MOSI
(starlet-sram-write32 #x47C #xE58010E0) ; HW_GPIO_OUT
(starlet-sram-write32 #x480 #xE3811B02) ; CLK=1
(starlet-sram-write32 #x484 #xE58010E0) ; HW_GPIO_OUT
(starlet-sram-write32 #x488 #xE3C11B02) ; CLK=0
(starlet-sram-write32 #x48C #xE58010E0) ; HW_GPIO_OUT
(starlet-sram-write32 #x490 #xE1A02082) ; shift cmd left
(starlet-sram-write32 #x494 #xE2533001) ; decrement count
(starlet-sram-write32 #x498 #x1AFFFFF4) ; BNE seep_cmd
(starlet-sram-write32 #x49C #xE3A05000) ; data = 0
(starlet-sram-write32 #x4A0 #xE3A03010) ; 16 data bits
(starlet-sram-write32 #x4A4 #xE3A01B03) ; CS=1, CLK=1
(starlet-sram-write32 #x4A8 #xE58010E0) ; HW_GPIO_OUT
(starlet-sram-write32 #x4AC #xE59060E8) ; HW_GPIO_IN
(starlet-sram-write32 #x4B0 #xE1A05085) ; shift data left
(starlet-sram-write32 #x4B4 #xE3160A02) ; test MISO
(starlet-sram-write32 #x4B8 #x13855001) ; ORRNE bit 0
(starlet-sram-write32 #x4BC #xE3A01B01) ; CS=1, CLK=0
(starlet-sram-write32 #x4C0 #xE58010E0) ; HW_GPIO_OUT
(starlet-sram-write32 #x4C4 #xE2533001) ; decrement count
(starlet-sram-write32 #x4C8 #x1AFFFFF5) ; BNE seep_data
(starlet-sram-write32 #x4CC #xE3A01000) ; CS=0
(starlet-sram-write32 #x4D0 #xE58010E0) ; HW_GPIO_OUT
(starlet-sram-write32 #x4D4 #xE5895064) ; save seeprom_w3 (CAFEh) at +64h
(starlet-sram-write32 #x4D8 #xE59FB128) ; LDR R11, =0D080000 ; sdhc1_base
(starlet-sram-write32 #x4DC #xE59B2040) ; SDHC1_CAPS
(starlet-sram-write32 #x4E0 #xE5892068) ; save sdhc1_caps at +68h
(starlet-sram-write32 #x4E4 #xE3A02003) ; CMD_COMPLETE|XFER_COMPLETE
(starlet-sram-write32 #x4E8 #xE58B2034) ; SDHC1_INT_STATUS_EN = 03h
(starlet-sram-write32 #x4EC #xE59F2118) ; LDR R2, =000001AA ; sdhc1_arg
(starlet-sram-write32 #x4F0 #xE58B2008) ; SDHC1_ARG = 01AAh
(starlet-sram-write32 #x4F4 #xE3A02302) ; CMD8
(starlet-sram-write32 #x4F8 #xE58B200C) ; SDHC1_CMD = CMD8
(starlet-sram-write32 #x4FC #xE59B2010) ; SDHC1_RESP0
(starlet-sram-write32 #x500 #xE589206C) ; save sdhc1_resp0 at +6Ch
(starlet-sram-write32 #x504 #xE59B2030) ; SDHC1_INT_STATUS
(starlet-sram-write32 #x508 #xE5892070) ; save sdhc1_intsts at +70h
(starlet-sram-write32 #x50C #xE3A02003) ; W1C 03h
(starlet-sram-write32 #x510 #xE58B2030) ; W1C SDHC1_INT_STATUS
(starlet-sram-write32 #x514 #xE59FB0F4) ; LDR R11, =0D060000 ; ohci1_base
(starlet-sram-write32 #x518 #xE59B2000) ; HcRevision
(starlet-sram-write32 #x51C #xE5892074) ; save ohci1_rev at +74h
(starlet-sram-write32 #x520 #xE59B2048) ; HcRhDescriptorA
(starlet-sram-write32 #x524 #xE5892078) ; save ohci1_rhdesca at +78h
(starlet-sram-write32 #x528 #xE3A02080) ; Operational
(starlet-sram-write32 #x52C #xE58B2004) ; HcControl = 80h
(starlet-sram-write32 #x530 #xE59B2004) ; readback HcControl
(starlet-sram-write32 #x534 #xE589207C) ; save ohci1_ctrl at +7Ch
(starlet-sram-write32 #x538 #xE59F20D4) ; LDR R2, =B0070225 ; stage1_magic
(starlet-sram-write32 #x53C #xE5892008) ; save stage1_magic at +08h
(starlet-sram-write32 #x540 #xE3A02010) ; IY1
(starlet-sram-write32 #x544 #xE580200C) ; HW_IPC_ARMCTRL = IY1
(starlet-sram-write32 #x548 #xE3A02101) ; +hw-irq-ipc+
(starlet-sram-write32 #x54C #xE580203C) ; HW_ARMIRQMASK = +hw-irq-ipc+
(starlet-sram-write32 #x550 #xE321F053) ; MSR CPSR_c, #0x53 ; SVC, IRQ enabled
(starlet-sram-write32 #x554 #xE5902194) ; R2 = HW_RESETS (FFFFFFDFh)
(starlet-sram-write32 #x558 #xE3822020) ; ORR R2, R2, #0x20 (SRSTB_CPU = 1)
(starlet-sram-write32 #x55C #xE5802194) ; HW_RESETS = FFFFFFFFh (release Broadway)
(starlet-sram-write32 #x560 #xE5892080) ; save rst_post at +80h
(starlet-sram-write32 #x564 #xE3A02000) ; R2 = 0
(starlet-sram-write32 #x568 #xEE070F90) ; WFI
(starlet-sram-write32 #x56C #xEAFFFFFD) ; B wfi_loop
(starlet-sram-write32 #x570 #x0D800000) ; LIT hw_base
(starlet-sram-write32 #x574 #xFFFF0018) ; LIT high_irq_vec
(starlet-sram-write32 #x578 #x00004000) ; LIT l1_pa
(starlet-sram-write32 #x57C #x20004000) ; LIT mb_va
(starlet-sram-write32 #x580 #x0D030000) ; LIT sha_base
(starlet-sram-write32 #x584 #x67452301) ; LIT sha_h0
(starlet-sram-write32 #x588 #xEFCDAB89) ; LIT sha_h1
(starlet-sram-write32 #x58C #x98BADCFE) ; LIT sha_h2
(starlet-sram-write32 #x590 #x10325476) ; LIT sha_h3
(starlet-sram-write32 #x594 #xC3D2E1F0) ; LIT sha_h4
(starlet-sram-write32 #x598 #x10004100) ; LIT sha_src
(starlet-sram-write32 #x59C #x80000000) ; LIT sha_ctrl0
(starlet-sram-write32 #x5A0 #xC0000000) ; LIT sha_ctrl1
(starlet-sram-write32 #x5A4 #x0D020000) ; LIT aes_base
(starlet-sram-write32 #x5A8 #x00112233) ; LIT aes_key 00112233
(starlet-sram-write32 #x5AC #x44556677) ; LIT aes_key 44556677
(starlet-sram-write32 #x5B0 #x8899AABB) ; LIT aes_key 8899AABB
(starlet-sram-write32 #x5B4 #xCCDDEEFF) ; LIT aes_key CCDDEEFF
(starlet-sram-write32 #x5B8 #x01020304) ; LIT aes_iv 01020304
(starlet-sram-write32 #x5BC #x05060708) ; LIT aes_iv 05060708
(starlet-sram-write32 #x5C0 #x090A0B0C) ; LIT aes_iv 090A0B0C
(starlet-sram-write32 #x5C4 #x0D0E0F10) ; LIT aes_iv 0D0E0F10
(starlet-sram-write32 #x5C8 #x10004180) ; LIT aes_pt_pa
(starlet-sram-write32 #x5CC #x10004200) ; LIT aes_ct1_pa
(starlet-sram-write32 #x5D0 #x90000001) ; LIT aes_enc2
(starlet-sram-write32 #x5D4 #x10004220) ; LIT aes_ct2_pa
(starlet-sram-write32 #x5D8 #x90000000) ; LIT aes_enc1
(starlet-sram-write32 #x5DC #x94000000) ; LIT aes_enc1c
(starlet-sram-write32 #x5E0 #x20004200) ; LIT aes_ct1_va
(starlet-sram-write32 #x5E4 #x20004220) ; LIT aes_ct2_va
(starlet-sram-write32 #x5E8 #x10004240) ; LIT aes_out_pa
(starlet-sram-write32 #x5EC #x98000000) ; LIT aes_dec1
(starlet-sram-write32 #x5F0 #x9C000000) ; LIT aes_dec1c
(starlet-sram-write32 #x5F4 #x20004180) ; LIT aes_pt_va
(starlet-sram-write32 #x5F8 #x20004240) ; LIT aes_out_va
(starlet-sram-write32 #x5FC #x0D8B4000) ; LIT ddr_base
(starlet-sram-write32 #x600 #x12345678) ; LIT pll_ai_val
(starlet-sram-write32 #x604 #x0000BEEF) ; LIT pll_ext_val
(starlet-sram-write32 #x608 #x0D080000) ; LIT sdhc1_base
(starlet-sram-write32 #x60C #x000001AA) ; LIT sdhc1_arg
(starlet-sram-write32 #x610 #x0D060000) ; LIT ohci1_base
(starlet-sram-write32 #x614 #xB0070225) ; LIT stage1_magic

;; 3. Broadway external interrupt handler at physical 00000500h (real mode, MSR[DR]=0):
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (10004000h)
    (li 8 #x88)
    (lwbrx 12 11 8)                      ; ack_status (LE->BE) = A5A50225h
    (li 8 #x90) (stwbrx 12 11 8)         ; status_irq = A5A50225h
    (li 9 1)
    (li 8 #x8C) (stwbrx 9 11 8)          ; done = 1
    (li 9 #x14)
    (stw 9 #x04 10)                      ; HW_IPC_PPCCTRL = IY1|Y1 (ack Y1)
    (lis 9 #x4000) (ori 9 9 #x0008)
    (stw 9 #x30 10)                      ; W1C HW_PPCIRQFLAG (IPC|SHA)
    (lis 10 #x0C00) (ori 10 10 #x3000)
    (li 9 #x4000)
    (stw 9 0 10)                         ; W1C PI_INTSR (+int-acr+)
    (rfi))
  #x500))

;; 4. Broadway main at physical 00010000h (EA 80010000h):
(let ((prog
       (append
        '((lis 3 #xCC00) (ori 3 3 #x3000)
          (li 4 -1) (stw 4 0 3)               ; clear PI_INTSR
          (li 4 #x4000) (stw 4 4 3)           ; PI_INTMR = +int-acr+
          (lis 3 #xCD00)
          (lis 4 #x4000) (stw 4 #x34 3)       ; HW_PPCIRQMASK = +hw-irq-ipc+
          (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4) ; MSR[EE] = 1
          (lis 5 #xD000) (ori 5 5 #x4000)     ; r5 = MB_EA (D0004000h)
          ;; Read EXI Ch0Dev1 SRAM header (CC006800h)
          (lis 17 #xCC00) (ori 17 17 #x6800)
          (li 4 #x0104) (stw 4 #x00 17)       ; EXI0_CSR = CS1|TCINTMSK
          (lis 4 #x2000) (ori 4 4 #x0100)
          (stw 4 #x10 17)                     ; EXI0_DATA = CMD_SRAM (20000100h)
          (li 4 #x35) (stw 4 #x0C 17)         ; EXI0_CR = TSTART|RW=1|TLEN=3
          (li 4 #x31) (stw 4 #x0C 17)         ; EXI0_CR = TSTART|RW=0|TLEN=3
          (lwz 21 #x10 17)                    ; sram_hdr = 002CFFD0h
          (lwz 22 #x00 17)                    ; exi_csr  = 0000010Ch
          (stw 21 #x94 5)                     ; save sram_hdr (BE) at +94h
          (stw 22 #x98 5)                     ; save exi_csr  (BE) at +98h
          (li 4 #x0C) (stw 4 #x00 17)         ; EXI0_CSR = desel|W1C
          ;; Send IPC ping to Starlet SRAM IRQ handler (FFFF0018h)
          (lis 6 #x1000) (ori 6 6 #x4000)
          (stw 6 0 3)                         ; HW_IPC_PPCMSG = 10004000h
          (li 6 #x11) (stw 6 4 3)             ; HW_IPC_PPCCTRL = IY1|X1
          wait_ack
          (li 8 #x8C) (lwbrx 7 5 8)
          (cmpwi 7 0)
          (beq wait_ack)
          ;; Load Starlet RGBA8 color from MEM2 (+84h) into r20
          (li 8 #x84) (lwbrx 20 5 8)
          ;; Set up GX WGP base in r18 (CC008000h)
          (lis 18 #xCC00) (ori 18 18 #x8000))
        ;; Identity position matrix 0 (XF 0..11) + pos mtx index 0
        (gx-xf-insns 0 #x3F800000)
        (gx-xf-insns 1 0) (gx-xf-insns 2 0) (gx-xf-insns 3 0)
        (gx-xf-insns 4 0) (gx-xf-insns 5 #x3F800000) (gx-xf-insns 6 0) (gx-xf-insns 7 0)
        (gx-xf-insns 8 0) (gx-xf-insns 9 0) (gx-xf-insns 10 #x3F800000) (gx-xf-insns 11 0)
        (gx-xf-insns #x1018 0)
        ;; Ortho projection
        (gx-xf-insns #x1020 #x3F800000) (gx-xf-insns #x1021 0)
        (gx-xf-insns #x1022 #x3F800000) (gx-xf-insns #x1023 0)
        (gx-xf-insns #x1024 #x3F800000) (gx-xf-insns #x1025 0)
        (gx-xf-insns #x1026 1)
        ;; Viewport
        (gx-xf-insns #x101A #x3F800000) (gx-xf-insns #x101B #x3F800000)
        (gx-xf-insns #x101C #x3F800000) (gx-xf-insns #x101D #x43AB0000)
        (gx-xf-insns #x101E #x43AB0000) (gx-xf-insns #x101F 0)
        ;; Color channel 0: unlit vertex color
        (gx-xf-insns #x1009 1) (gx-xf-insns #x100E 1) (gx-xf-insns #x1010 1)
        ;; BP scissor, genmode, PE_CONTROL, ZMODE, blend, alpha compare, TEV0
        (gx-bp-insns #x59 #x02ACAB)
        (gx-bp-insns #x20 #x156156)
        (gx-bp-insns #x21 #x165165)
        (gx-bp-insns #x00 #x000000)
        (gx-bp-insns #x43 #x000000)
        (gx-bp-insns #x40 #x000017)
        (gx-bp-insns #x41 #x000018)
        (gx-bp-insns #xF3 #x3F0000)
        (gx-bp-insns #x28 #x000000)
        (gx-bp-insns #xF6 #x000004)
        (gx-bp-insns #xF7 #x00000E)
        (gx-bp-insns #xC0 #x08FFFA)
        (gx-bp-insns #xC1 #x08FFD0)
        ;; CP VCD_LO/HI, VAT0 A/B/C (pos s16 XYZ, col0 RGBA8)
        (gx-cp-insns #x50 #x00002200)
        (gx-cp-insns #x60 #x00000000)
        (gx-cp-insns #x70 #x00014007)
        (gx-cp-insns #x80 #x00000000)
        (gx-cp-insns #x90 #x00000000)
        ;; Draw 0x90 TRIANGLES count=3: (0,0)-(15,0)-(0,15) at z=100 using Starlet color r20
        '((li 4 #x90) (stb 4 0 18)
          (li 4 3) (sth 4 0 18))
        (gx-vtx-r20-insns 0 0 100)
        (gx-vtx-r20-insns 15 0 100)
        (gx-vtx-r20-insns 0 15 100)
        ;; EFB-to-XFB copy (8x8 starting at (2, 2)) into MEM1 XFB PA 00020000h
        (gx-bp-insns #x49 #x000802)
        (gx-bp-insns #x4A #x001C07)
        (gx-bp-insns #x4B #x001000)
        (gx-bp-insns #x4D #x000001)
        (gx-bp-insns #x4E #x000100)
        (gx-bp-insns #x53 #x000000)
        (gx-bp-insns #x54 #x000000)
        (gx-bp-insns #x52 #x004003)
        ;; Set VI_TFBL (CC00201Ch) = 00020000h
        '((lis 23 #xCC00) (ori 23 23 #x201C)
          (li 4 2) (sth 4 0 23)
          (li 4 0) (sth 4 2 23)
          ;; Peek EFB color pixel (5, 5) at C8005014h -> +9Ch (BE)
          (lis 23 #xC800)
          (lwz 24 #x5014 23)
          (stw 24 #x9C 5)
          (lis 9 #xFF20) (ori 9 9 #x80E0)
          (cmpw 24 9) (bne fail)               ; efb == FF2080E0h
          ;; Read copied YUYV XFB pixel pair at EA 80020000h -> +A0h (BE)
          (lis 23 #x8002)
          (lwz 25 0 23)
          (stw 25 #xA0 5)
          (lis 9 #x6FB8) (ori 9 9 #x6F4F)
          (cmpw 25 9) (bne fail)               ; xfb == 6FB86F4Fh
          ;; Verify Boot0/Stage-1/MMU/GPIO/SHA/AES/DDR/CLK/SEEPROM/SDHC1/OHCI1/EXI/IPC
          (li 8 #x00) (lwbrx 7 5 8)
          (lis 9 #x5749) (ori 9 9 #x4925)
          (cmpw 7 9) (bne fail)                ; otp0 == 57494925h
          (li 8 #x04) (lwbrx 7 5 8)
          (lis 9 #xB007)
          (cmpw 7 9) (bne fail)                ; boot0_magic == B0070000h
          (li 8 #x08) (lwbrx 7 5 8)
          (lis 9 #xB007) (ori 9 9 #x0225)
          (cmpw 7 9) (bne fail)                ; stage1_magic == B0070225h
          (li 8 #x0C) (lwbrx 7 5 8)
          (cmpwi 7 #x1000) (bne fail)         ; boot0_post == 00001000h
          (li 8 #x10) (lwbrx 7 5 8)
          (lis 9 #xEA00) (ori 9 9 #x0040)
          (cmpw 7 9) (bne fail)                ; vec18 == EA000040h
          (li 8 #x14) (lwbrx 7 5 8)
          (lis 9 #x2000) (ori 9 9 #x4000)
          (cmpw 7 9) (bne fail)                ; req_va == 20004000h
          (li 8 #x1C) (lwbrx 7 5 8)
          (cmpwi 7 #x0800) (bne fail)         ; gpio_irq == 00000800h
          (li 8 #x34) (lwbrx 7 5 8)
          (lis 9 #x1000) (ori 9 9 #x4180)
          (cmpw 7 9) (bne fail)                ; sha_src_post == 10004180h
          (li 8 #x38) (lwbrx 7 5 8)
          (cmpwi 7 #x08) (bne fail)            ; sha_irq == 00000008h
          (li 8 #x3C) (lwbrx 7 5 8)
          (cmpwi 7 1) (bne fail)               ; aes_chain_ok == 1
          (li 8 #x40) (lwbrx 7 5 8)
          (cmpwi 7 1) (bne fail)               ; aes_dec_ok == 1
          (li 8 #x4C) (lwbrx 7 5 8)
          (cmpwi 7 #xA1) (bne fail)            ; ddr_init_post == 000000A1h
          (li 8 #x50) (lwbrx 7 5 8)
          (cmpwi 7 #x55) (bne fail)            ; ddr_phy_post == 00000055h
          (li 8 #x54) (lwbrx 7 5 8)
          (cmpwi 7 #x1234) (bne fail)          ; ddr_prot == 00001234h
          (li 8 #x58) (lwbrx 7 5 8)
          (cmpwi 7 #x43) (bne fail)            ; clk_val == 00000043h
          (li 8 #x5C) (lwbrx 7 5 8)
          (lis 9 #x1234) (ori 9 9 #x5678)
          (cmpw 7 9) (bne fail)                ; pll_ai == 12345678h
          (li 8 #x60) (lwbrx 7 5 8)
          (lis 9 #x0000) (ori 9 9 #xBEEF)
          (cmpw 7 9) (bne fail)                ; pll_ai_ext == 0000BEEFh
          (li 8 #x64) (lwbrx 7 5 8)
          (lis 9 #x0000) (ori 9 9 #xCAFE)
          (cmpw 7 9) (bne fail)                ; seeprom_w3 == 0000CAFEh
          (li 8 #x68) (lwbrx 7 5 8)
          (lis 9 #x0100) (ori 9 9 #x32B2)
          (cmpw 7 9) (bne fail)                ; sdhc1_caps == 010032B2h
          (li 8 #x6C) (lwbrx 7 5 8)
          (cmpwi 7 #x1AA) (bne fail)           ; sdhc1_resp0 == 000001AAh
          (li 8 #x70) (lwbrx 7 5 8)
          (cmpwi 7 1) (bne fail)               ; sdhc1_intsts == 1
          (li 8 #x74) (lwbrx 7 5 8)
          (cmpwi 7 #x10) (bne fail)            ; ohci1_rev == 10h
          (li 8 #x78) (lwbrx 7 5 8)
          (cmpwi 7 2) (bne fail)               ; ohci1_rhdesca == 2
          (li 8 #x7C) (lwbrx 7 5 8)
          (cmpwi 7 #x80) (bne fail)            ; ohci1_ctrl == 80h
          (li 8 #x80) (lwbrx 7 5 8)
          (cmpwi 7 -1) (bne fail)              ; rst_post == FFFFFFFFh
          (lis 9 #x002C) (ori 9 9 #xFFD0)
          (cmpw 21 9) (bne fail)               ; sram_hdr == 002CFFD0h
          (cmpwi 22 #x010C) (bne fail)         ; exi_csr == 0000010Ch
          (li 8 #x90) (lwbrx 7 5 8)
          (lis 9 #xA5A5) (ori 9 9 #x0225)
          (cmpw 7 9) (bne fail)                ; status_irq == A5A50225h
          (lis 9 #x600D) (ori 9 9 #x0225)
          (stw 9 #xA4 5)
          (b spin)
          fail
          (lis 9 #xDEAD) (ori 9 9 #x0225)
          (stw 9 #xA4 5)
          spin
          (b spin)))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 5. Start Broadway PC at 80010000h while held in reset with Boot0 ROM active at FFFF0000h.
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(let ((boot0-pre (sys.gc::hw-read32 #x18C))
      (boot0-act-pre (starlet-boot0-active-p))
      (boot0-w0 (arm-bus-read32 #xFFFF0000))
      (rst-pre (sys.gc::hw-read32 #x194))
      (held-pre (if (sys.gc::hw-ppc-in-reset-p) 1 0)))
  ;; Run 16 dual-CPU steps with arm_per_ppc=0: Broadway must stay frozen at 80010000h.
  (starlet-step-dual 16 0)
  (let ((pc-held (sys.gc::ppu-pc sys.gc::*cpu*))
        (was-reset *starlet-ppc-was-reset*))
    ;; Run live dual-CPU interleaved execution:
    ;; Boot0 -> Stage-1 SRAM (MMU/GPIO/SHA/AES/DDR/SEEPROM/SDHC1/OHCI1) -> Broadway -> GX/XFB/EXI/IPC.
    (starlet-step-dual 8192 4)
    (let ((sctlr (mem2-read32-le #x10004018)))
      (format t "boot0-pre: reg ~8,'0X active ~D w0 ~8,'0X~%"
              boot0-pre boot0-act-pre boot0-w0)
      (format t "cold-reset: pre ~8,'0X held ~D pc-held ~8,'0X was-reset ~D post ~8,'0X~%"
              rst-pre held-pre pc-held was-reset (mem2-read32-le #x10004080))
      (format t "boot0-handoff: otp0 ~8,'0X boot0-magic ~8,'0X stage1-magic ~8,'0X reg ~8,'0X active ~D vec18 ~8,'0X~%"
              (mem2-read32-le #x10004000)
              (mem2-read32-le #x10004004)
              (mem2-read32-le #x10004008)
              (mem2-read32-le #x1000400C)
              (starlet-boot0-active-p)
              (mem2-read32-le #x10004010))
      (format t "gpio-sha: gpio-irq ~8,'0X sha-irq ~8,'0X sha-src ~8,'0X~%"
              (mem2-read32-le #x1000401C)
              (mem2-read32-le #x10004038)
              (mem2-read32-le #x10004034))
      (format t "sha1-2blk: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
              (mem2-read32-le #x10004020)
              (mem2-read32-le #x10004024)
              (mem2-read32-le #x10004028)
              (mem2-read32-le #x1000402C)
              (mem2-read32-le #x10004030))
      (format t "aes-cbc: chain-ok ~D dec-ok ~D~%"
              (mem2-read32-le #x1000403C)
              (mem2-read32-le #x10004040))
      (format t "ddr-clks: init ~8,'0X->~8,'0X phy ~8,'0X->~8,'0X prot ~8,'0X clk ~8,'0X pll-ai ~8,'0X pll-ext ~8,'0X seeprom ~8,'0X~%"
              (mem2-read32-le #x10004044)
              (mem2-read32-le #x1000404C)
              (mem2-read32-le #x10004048)
              (mem2-read32-le #x10004050)
              (mem2-read32-le #x10004054)
              (mem2-read32-le #x10004058)
              (mem2-read32-le #x1000405C)
              (mem2-read32-le #x10004060)
              (mem2-read32-le #x10004064))
      (format t "sdhc1-ohci1: caps ~8,'0X resp0 ~8,'0X intsts ~8,'0X rev ~8,'0X rhda ~8,'0X ctrl ~8,'0X~%"
              (mem2-read32-le #x10004068)
              (mem2-read32-le #x1000406C)
              (mem2-read32-le #x10004070)
              (mem2-read32-le #x10004074)
              (mem2-read32-le #x10004078)
              (mem2-read32-le #x1000407C))
      (format t "gx-xfb-exi: color ~8,'0X efb ~8,'0X xfb ~8,'0X vi-fb ~8,'0X hdr ~8,'0X csr ~8,'0X~%"
              (mem2-read32-le #x10004084)
              (sys.gc::gc-read32 #x1000409C)
              (sys.gc::gc-read32 #x100040A0)
              (sys.gc::vi-xfb-address 0)
              (sys.gc::gc-read32 #x10004094)
              (sys.gc::gc-read32 #x10004098))
      (format t "boot-ipc: ack ~8,'0X irq ~8,'0X done ~D verify ~8,'0X~%"
              (mem2-read32-le #x10004088)
              (mem2-read32-le #x10004090)
              (mem2-read32-le #x1000408C)
              (sys.gc::gc-read32 #x100040A4))
      (format t "mmu-irqs: va ~8,'0X sctlr-m ~D sctlr-v ~D faults-mmu ~D armirq ~8,'0X ppcirq ~8,'0X~%"
              (mem2-read32-le #x10004014)
              (logand sctlr 1)
              (logand (ash sctlr -13) 1)
              *starlet-mmu-faults*
              (sys.gc::hw-read32 #x038)
              (sys.gc::hw-read32 #x030))
      (format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
              *starlet-unmapped*
              sys.gc::*gc-unmapped*
              sys.gc::*io-unknown-count*))))
