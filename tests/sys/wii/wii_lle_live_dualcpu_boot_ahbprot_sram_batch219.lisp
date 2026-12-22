;;;; wii_lle_live_dualcpu_boot_ahbprot_sram_batch219.lisp - Wii LLE Batch 219:
;;;; Live dual-CPU Broadway PPC32 + Starlet ARM926EJ-S Hollywood boot/config
;;;; (HW_VERSION, HW_SRNPROT, HW_COMPAT, HW_AHBPROT), SRAM aliasing
;;;; (0D400000h/0D410000h <-> FFFF0000h), and 2-round Hollywood IPC verifying an
;;;; OTP-keyed AES-128-CBC + SHA-1 payload DMA'd from NAND page 5 before
;;;; unlocking HW_AHBPROT for Broadway.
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

;;; Shared MEM2 mailbox layout (PA 10004000h, Broadway EA D0004000h):
;;;   +00h: cmd            (Broadway -> Starlet: 1=load/decrypt/verify, 2=unlock AHBPROT)
;;;   +04h: status         (Starlet  -> Broadway: A5A50001h / A5A50002h)
;;;   +08h: hw_ver         (00000021h)
;;;   +0Ch: hw_srnprot     (FFFFFFFFh)
;;;   +10h: hw_compat      (00000001h)
;;;   +14h: hw_ahbprot_pre (00000000h)
;;;   +18h: sram_alias_lo  (5352414Dh via FFFF0800h with SRNPROT.5=1)
;;;   +1Ch: sram_alias_hi  (414C5431h via FFFF0800h with SRNPROT.5=0)
;;;   +20h: sha_ok         (1 when H0..H4 match OTP words 0..4)
;;;   +24h: sha_h0         (first word of SHA-1 digest)
;;;   +28h: receipt        (B0070219h written in Round 2)
;;;   +2Ch: nand_irq       (HW_ARMIRQFLAG with NAND bit set)
;;;   +30h: aes_irq        (HW_ARMIRQFLAG with AES bit set)
;;;   +34h: sha_irq        (HW_ARMIRQFLAG with SHA bit set)
;;;   +38h: done_r1        (Broadway IRQ handler sets 1 on Round 1)
;;;   +3Ch: verify_ok      (Broadway main writes BE 600D0219h on pass)
;;;   +40h: status_r1      (Broadway IRQ handler saves Round 1 status)
;;;   +44h: status_r2      (Broadway IRQ handler saves Round 2 status)
;;;   +48h: done_r2        (Broadway IRQ handler sets 1 on Round 2)
;;;   +100h..13Fh:         64B encrypted NAND page 5 buffer
;;;   +200h..23Fh:         64B decrypted payload buffer

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)
;; Disable boot0 ROM so Starlet executes internal SRAM at FFFF0000h.
(sys.gc::hw-write32 #x18C #x1000)

;; 1. Seed 64B plaintext payload (16 BE words B0070219h..B0070228h) at MEM2 10008000h.
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x10008000 (ash i 2)) (+ #xB0070219 i)))

;; Compute expected SHA-1 digest (raw 1-block) and store H0..H4 in OTP words 0..4.
(sys.gc::hw-write32 #x30008 #x67452301)
(sys.gc::hw-write32 #x3000C #xEFCDAB89)
(sys.gc::hw-write32 #x30010 #x98BADCFE)
(sys.gc::hw-write32 #x30014 #x10325476)
(sys.gc::hw-write32 #x30018 #xC3D2E1F0)
(sys.gc::hw-write32 #x30004 #x10008000)
(sys.gc::hw-write32 #x30000 #x80000000)
(dotimes (i 5)
  (starlet-set-otp-word i (sys.gc::hw-read32 (+ #x30008 (ash i 2)))))

;; Seed AES-128 key into OTP words 5..8, encrypt payload (zero IV), poke into NAND page 5.
(let ((key-words '(#x00112233 #x44556677 #x8899AABB #xCCDDEEFF))
      (slot 5))
  (dolist (k key-words)
    (starlet-set-otp-word slot k)
    (sys.gc::hw-write32 #x2000C k)
    (setq slot (+ slot 1))))
(dotimes (i 4) (sys.gc::hw-write32 #x20010 0))
(sys.gc::hw-write32 #x20004 #x10008000)
(sys.gc::hw-write32 #x20008 #x10008100)
(sys.gc::hw-write32 #x20000 #x90000003)
(dotimes (i 64)
  (starlet-nand-poke8 5 i (sys.gc::gc-read8 (+ #x10008100 i))))

;; Scrub AES key/IV and SHA state so Starlet must load from OTP and compute live.
(dotimes (i 4)
  (sys.gc::hw-write32 #x2000C 0)
  (sys.gc::hw-write32 #x20010 0))
(dotimes (i 5)
  (sys.gc::hw-write32 (+ #x30008 (ash i 2)) 0))
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
;; Lock HW_AHBPROT after host setup; Starlet unlocks it after Round 1 verification.
(sys.gc::hw-write32 #x064 #x00000000)

;; 2. Install Starlet ARM926EJ-S program in internal SRAM (FFFF0000h):
(starlet-sram-write32 #x000 #xEA00000E) ; Reset -> FFFF0040h
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UND -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; SVC -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; DABT -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; rsvd -> B .
(starlet-sram-write32 #x018 #xEA000030) ; IRQ -> FFFF00B0h
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ -> B .
(starlet-sram-write32 #x040 #xE59F0208) ; R0 = 0D800000h (HW_BASE)
(starlet-sram-write32 #x044 #xE59F1208) ; R1 = 10004000h (shared MEM2 mailbox)
(starlet-sram-write32 #x048 #xE5902214) ; R2 = HW_VERSION (00000021h)
(starlet-sram-write32 #x04C #xE5812008) ; save hw_ver at +08h
(starlet-sram-write32 #x050 #xE5902060) ; R2 = HW_SRNPROT (FFFFFFFFh)
(starlet-sram-write32 #x054 #xE581200C) ; save hw_srnprot at +0Ch
(starlet-sram-write32 #x058 #xE3A03001) ; R3 = 1
(starlet-sram-write32 #x05C #xE5803198) ; HW_COMPAT = 1
(starlet-sram-write32 #x060 #xE5902198) ; R2 = HW_COMPAT readback (1)
(starlet-sram-write32 #x064 #xE5812010) ; save hw_compat at +10h
(starlet-sram-write32 #x068 #xE5902064) ; R2 = HW_AHBPROT initial (00000000h)
(starlet-sram-write32 #x06C #xE5812014) ; save hw_ahbprot_pre at +14h
(starlet-sram-write32 #x070 #xE59F41E0) ; R4 = 0D400800h
(starlet-sram-write32 #x074 #xE59F51E0) ; R5 = FFFF0800h
(starlet-sram-write32 #x078 #xE59F61E4) ; R6 = 5352414Dh ('SRAM')
(starlet-sram-write32 #x07C #xE5846000) ; write 'SRAM' to 0D400800h
(starlet-sram-write32 #x080 #xE5952000) ; read back from FFFF0800h (SRNPROT.5=1)
(starlet-sram-write32 #x084 #xE5812018) ; save sram_alias_lo at +18h
(starlet-sram-write32 #x088 #xE59F71D0) ; R7 = 0D410800h
(starlet-sram-write32 #x08C #xE59F61D4) ; R6 = 414C5431h ('ALT1')
(starlet-sram-write32 #x090 #xE5876000) ; write 'ALT1' to 0D410800h
(starlet-sram-write32 #x094 #xE5908060) ; R8 = HW_SRNPROT
(starlet-sram-write32 #x098 #xE3C89020) ; clear bit 5 (SRAM_MIRROR)
(starlet-sram-write32 #x09C #xE5809060) ; write HW_SRNPROT (bit 5=0 -> FFFF0000h now aliases Bank 1!)
;; Mirror the 3 bank-switch trampoline instructions into Bank 1 (0D4100A0h..0D4100A8h)
(starlet-sram-write32 #x100A0 #xE5952000) ; read back from FFFF0800h (SRNPROT.5=0 -> Bank 1 'ALT1')
(starlet-sram-write32 #x100A4 #xE581201C) ; save sram_alias_hi at +1Ch
(starlet-sram-write32 #x100A8 #xE5808060) ; restore HW_SRNPROT (bit 5=1 -> FFFF0000h returns to Bank 0)
(starlet-sram-write32 #x0A0 #xE5952000) ; read back from FFFF0800h (SRNPROT.5=0)
(starlet-sram-write32 #x0A4 #xE581201C) ; save sram_alias_hi at +1Ch
(starlet-sram-write32 #x0A8 #xE5808060) ; restore HW_SRNPROT (bit 5=1)
(starlet-sram-write32 #x0AC #xE3A02010) ; R2 = IY1
(starlet-sram-write32 #x0B0 #xE580200C) ; HW_IPC_ARMCTRL = IY1
(starlet-sram-write32 #x0B4 #xE3A02101) ; R2 = 40000000h (+hw-irq-ipc+)
(starlet-sram-write32 #x0B8 #xE580203C) ; HW_ARMIRQMASK = +hw-irq-ipc+
(starlet-sram-write32 #x0BC #xE321F053) ; MSR CPSR_c, #0x53 (SVC, IRQ enabled)
(starlet-sram-write32 #x0C0 #xE3A02000) ; R2 = 0
(starlet-sram-write32 #x0C4 #xEE070F90) ; MCR p15, 0, R2, c7, c0, 4 (WFI)
(starlet-sram-write32 #x0C8 #xEAFFFFFC) ; B wfi_loop
(starlet-sram-write32 #x0E0 #xE59F0168) ; R0 = 0D800000h (HW_BASE)
(starlet-sram-write32 #x0E4 #xE5901000) ; R1 = HW_IPC_PPCMSG (10004000h)
(starlet-sram-write32 #x0E8 #xE5912000) ; R2 = cmd (1 or 2)
(starlet-sram-write32 #x0EC #xE3520002) ; cmd == 2?
(starlet-sram-write32 #x0F0 #x0A000049) ; BEQ round2
(starlet-sram-write32 #x0F4 #xE59F8170) ; R8 = 0D010000h (NAND_BASE)
(starlet-sram-write32 #x0F8 #xE59F9170) ; R9 = 0D020000h (AES_BASE)
(starlet-sram-write32 #x0FC #xE59FA170) ; R10 = 0D030000h (SHA_BASE)
(starlet-sram-write32 #x100 #xE3A03005) ; R3 = OTP slot 5
(starlet-sram-write32 #x104 #xE3834102) ; R4 = 80000000h | slot
(starlet-sram-write32 #x108 #xE58041EC) ; HW_OTP_CMD = 80000000h | slot
(starlet-sram-write32 #x10C #xE59041F0) ; R4 = HW_OTP_DATA
(starlet-sram-write32 #x110 #xE589400C) ; push HW_AES_KEY
(starlet-sram-write32 #x114 #xE2833001) ; slot++
(starlet-sram-write32 #x118 #xE3530009) ; slot < 9?
(starlet-sram-write32 #x11C #xBAFFFFF8) ; BLT otp_key_loop
(starlet-sram-write32 #x120 #xE3A04000) ; R4 = 0
(starlet-sram-write32 #x124 #xE5894010) ; IV[0]=0
(starlet-sram-write32 #x128 #xE5894010) ; IV[1]=0
(starlet-sram-write32 #x12C #xE5894010) ; IV[2]=0
(starlet-sram-write32 #x130 #xE5894010) ; IV[3]=0
(starlet-sram-write32 #x134 #xE3A04005) ; R4 = page 5
(starlet-sram-write32 #x138 #xE588400C) ; HW_NAND_ADDR1 = 5
(starlet-sram-write32 #x13C #xE2815C01) ; R5 = 10004100h (ct buf)
(starlet-sram-write32 #x140 #xE5885010) ; HW_NAND_DATABUF = 10004100h
(starlet-sram-write32 #x144 #xE59F412C) ; R4 = D0300040h (EXEC|IRQ|RD|CMD=30h|LEN=64)
(starlet-sram-write32 #x148 #xE5884000) ; HW_NAND_CTRL
(starlet-sram-write32 #x14C #xE5904038) ; R4 = HW_ARMIRQFLAG (nand seen)
(starlet-sram-write32 #x150 #xE581402C) ; save nand_irq at +2Ch
(starlet-sram-write32 #x154 #xE3A04002) ; R4 = +hw-irq-nand+
(starlet-sram-write32 #x158 #xE5804038) ; W1C HW_ARMIRQFLAG.NAND
(starlet-sram-write32 #x15C #xE5895004) ; HW_AES_SRC = 10004100h
(starlet-sram-write32 #x160 #xE2816C02) ; R6 = 10004200h (pt buf)
(starlet-sram-write32 #x164 #xE5896008) ; HW_AES_DST = 10004200h
(starlet-sram-write32 #x168 #xE59F410C) ; R4 = D8000003h (EXEC|IRQ|CRYPT|DEC|4blk-1)
(starlet-sram-write32 #x16C #xE5894000) ; HW_AES_CTRL
(starlet-sram-write32 #x170 #xE5904038) ; R4 = HW_ARMIRQFLAG (aes seen)
(starlet-sram-write32 #x174 #xE5814030) ; save aes_irq at +30h
(starlet-sram-write32 #x178 #xE3A04004) ; R4 = +hw-irq-aes+
(starlet-sram-write32 #x17C #xE5804038) ; W1C HW_ARMIRQFLAG.AES
(starlet-sram-write32 #x180 #xE59F40F8) ; R4 = 67452301h
(starlet-sram-write32 #x184 #xE58A4008) ; H0
(starlet-sram-write32 #x188 #xE59F40F4) ; R4 = EFCDAB89h
(starlet-sram-write32 #x18C #xE58A400C) ; H1
(starlet-sram-write32 #x190 #xE59F40F0) ; R4 = 98BADCFEh
(starlet-sram-write32 #x194 #xE58A4010) ; H2
(starlet-sram-write32 #x198 #xE59F40EC) ; R4 = 10325476h
(starlet-sram-write32 #x19C #xE58A4014) ; H3
(starlet-sram-write32 #x1A0 #xE59F40E8) ; R4 = C3D2E1F0h
(starlet-sram-write32 #x1A4 #xE58A4018) ; H4
(starlet-sram-write32 #x1A8 #xE58A6004) ; HW_SHA_SRC = 10004200h
(starlet-sram-write32 #x1AC #xE59F40E0) ; R4 = C0000000h (EXEC|IRQ|1blk-1)
(starlet-sram-write32 #x1B0 #xE58A4000) ; HW_SHA_CTRL
(starlet-sram-write32 #x1B4 #xE5904038) ; R4 = HW_ARMIRQFLAG (sha seen)
(starlet-sram-write32 #x1B8 #xE5814034) ; save sha_irq at +34h
(starlet-sram-write32 #x1BC #xE3A04008) ; R4 = +hw-irq-sha+
(starlet-sram-write32 #x1C0 #xE5804038) ; W1C HW_ARMIRQFLAG.SHA
(starlet-sram-write32 #x1C4 #xE59A4008) ; R4 = H0
(starlet-sram-write32 #x1C8 #xE5814024) ; save sha_h0 at +24h
(starlet-sram-write32 #x1CC #xE3A03000) ; R3 = slot 0
(starlet-sram-write32 #x1D0 #xE3A07000) ; R7 = diff acc = 0
(starlet-sram-write32 #x1D4 #xE28AB008) ; R11 = &HW_SHA_H0
(starlet-sram-write32 #x1D8 #xE3834102) ; R4 = 80000000h | slot
(starlet-sram-write32 #x1DC #xE58041EC) ; HW_OTP_CMD
(starlet-sram-write32 #x1E0 #xE59041F0) ; R4 = expected H[slot]
(starlet-sram-write32 #x1E4 #xE79B5103) ; R5 = actual H[slot]
(starlet-sram-write32 #x1E8 #xE0244005) ; R4 = expected ^ actual
(starlet-sram-write32 #x1EC #xE1877004) ; R7 |= R4
(starlet-sram-write32 #x1F0 #xE2833001) ; slot++
(starlet-sram-write32 #x1F4 #xE3530005) ; slot < 5?
(starlet-sram-write32 #x1F8 #xBAFFFFF6) ; BLT sha_chk_loop
(starlet-sram-write32 #x1FC #xE3570000) ; diff == 0?
(starlet-sram-write32 #x200 #x03A04001) ; MOVEQ R4, #1
(starlet-sram-write32 #x204 #x13A04000) ; MOVNE R4, #0
(starlet-sram-write32 #x208 #xE5814020) ; save sha_ok at +20h
(starlet-sram-write32 #x20C #xE59F4084) ; R4 = A5A50000h
(starlet-sram-write32 #x210 #xE0222004) ; R2 = A5A50001h
(starlet-sram-write32 #x214 #xE5812004) ; write status at +04h
(starlet-sram-write32 #x218 #xEA000006) ; B ipc_reply
(starlet-sram-write32 #x21C #xE3E04000) ; MVN R4, #0 (FFFFFFFFh)
(starlet-sram-write32 #x220 #xE5804064) ; HW_AHBPROT = FFFFFFFFh
(starlet-sram-write32 #x224 #xE59F4070) ; R4 = B0070219h
(starlet-sram-write32 #x228 #xE5814028) ; save receipt at +28h
(starlet-sram-write32 #x22C #xE59F4064) ; R4 = A5A50000h
(starlet-sram-write32 #x230 #xE0222004) ; R2 = A5A50002h
(starlet-sram-write32 #x234 #xE5812004) ; write status at +04h
(starlet-sram-write32 #x238 #xE5801008) ; HW_IPC_ARMMSG = 10004000h
(starlet-sram-write32 #x23C #xE3A04015) ; R4 = IY1|Y1|X1
(starlet-sram-write32 #x240 #xE580400C) ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x244 #xE3A04101) ; R4 = 40000000h (+hw-irq-ipc+)
(starlet-sram-write32 #x248 #xE5804038) ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x24C #xE25EF004) ; SUBS PC, LR, #4
(starlet-sram-write32 #x250 #x0D800000) ; HW_BASE
(starlet-sram-write32 #x254 #x10004000) ; REQ_PA
(starlet-sram-write32 #x258 #x0D400800) ; SRAM_LO
(starlet-sram-write32 #x25C #xFFFF0800) ; SRAM_HI
(starlet-sram-write32 #x260 #x0D410800) ; SRAM_ALT
(starlet-sram-write32 #x264 #x5352414D) ; 'SRAM'
(starlet-sram-write32 #x268 #x414C5431) ; 'ALT1'
(starlet-sram-write32 #x26C #x0D010000) ; NAND_BASE
(starlet-sram-write32 #x270 #x0D020000) ; AES_BASE
(starlet-sram-write32 #x274 #x0D030000) ; SHA_BASE
(starlet-sram-write32 #x278 #xD0300040) ; NAND_CTRL (EXEC|IRQ|RD|30h|64)
(starlet-sram-write32 #x27C #xD8000003) ; AES_DEC (EXEC|IRQ|CRYPT|DEC|4blk)
(starlet-sram-write32 #x280 #x67452301) ; SHA_IV_H0
(starlet-sram-write32 #x284 #xEFCDAB89) ; SHA_IV_H1
(starlet-sram-write32 #x288 #x98BADCFE) ; SHA_IV_H2
(starlet-sram-write32 #x28C #x10325476) ; SHA_IV_H3
(starlet-sram-write32 #x290 #xC3D2E1F0) ; SHA_IV_H4
(starlet-sram-write32 #x294 #xC0000000) ; SHA_CTRL (EXEC|IRQ|1blk)
(starlet-sram-write32 #x298 #xA5A50000) ; STAT_MASK
(starlet-sram-write32 #x29C #xB0070219) ; RECEIPT_MAGIC

;; 3. Broadway external interrupt handler at physical 00000500h (real mode, MSR[DR]=0):
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (10004000h)
    (li 8 4)
    (lwbrx 12 11 8)                      ; status (LE->BE) = [req_pa + 4]
    (andi. 9 12 #x000F)
    (cmpwi 9 1)
    (bne r2_irq)
    (li 8 #x40) (stwbrx 12 11 8)         ; status_r1 = A5A50001h
    (li 9 1)
    (li 8 #x38) (stwbrx 9 11 8)          ; done_r1 = 1
    (b ack_irq)
    r2_irq
    (li 8 #x44) (stwbrx 12 11 8)         ; status_r2 = A5A50002h
    (li 9 1)
    (li 8 #x48) (stwbrx 9 11 8)          ; done_r2 = 1
    ack_irq
    (li 9 #x14)
    (stw 9 #x04 10)                      ; HW_IPC_PPCCTRL = IY1|Y1 (ack Y1)
    (lis 9 #x4000)
    (stw 9 #x30 10)                      ; W1C HW_PPCIRQFLAG (+hw-irq-ipc+)
    (lis 10 #x0C00) (ori 10 10 #x3000)
    (li 9 #x4000)
    (stw 9 0 10)                         ; W1C PI_INTSR (+int-acr+)
    (rfi))
  #x500))

;; 4. Broadway main at physical 00004000h (EA 80004000h):
(write-ppc-words
 #x00004000
 (sys.gc::ppu-assemble
  '((lis 3 #xCC00) (ori 3 3 #x3000)
    (li 4 -1) (stw 4 0 3)               ; clear PI_INTSR
    (li 4 #x4000) (stw 4 4 3)           ; PI_INTMR = +int-acr+
    (lis 3 #xCD00)
    (lis 4 #x4000) (stw 4 #x34 3)       ; HW_PPCIRQMASK = +hw-irq-ipc+
    (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4) ; MSR[EE] = 1
    (lis 5 #xD000) (ori 5 5 #x4000)     ; r5 = REQ_EA (D0004000h)
    (li 6 0)
    (li 8 #x38) (stwbrx 6 5 8)          ; done_r1 = 0
    (li 8 #x48) (stwbrx 6 5 8)          ; done_r2 = 0
    (stw 6 #x3C 5)                      ; verify_ok = 0
    ;; Round 1 IPC: cmd = 1 (NAND page 5 -> AES-128-CBC decrypt -> SHA-1 verify)
    (li 6 1) (li 8 0) (stwbrx 6 5 8)
    (lis 6 #x1000) (ori 6 6 #x4000)
    (stw 6 0 3)                         ; HW_IPC_PPCMSG = 10004000h
    (li 6 #x11) (stw 6 4 3)             ; HW_IPC_PPCCTRL = IY1|X1
    wait_r1
    (li 8 #x38) (lwbrx 7 5 8)
    (cmpwi 7 0)
    (beq wait_r1)
    ;; Round 2 IPC: cmd = 2 (unlock HW_AHBPROT + write receipt)
    (li 6 2) (li 8 0) (stwbrx 6 5 8)
    (lis 6 #x1000) (ori 6 6 #x4000)
    (stw 6 0 3)                         ; HW_IPC_PPCMSG = 10004000h
    (li 6 #x11) (stw 6 4 3)             ; HW_IPC_PPCCTRL = IY1|X1
    wait_r2
    (li 8 #x48) (lwbrx 7 5 8)
    (cmpwi 7 0)
    (beq wait_r2)
    ;; Verify sha_ok, receipt, decrypted payload w0 & w15, and HW_AHBPROT == FFFFFFFFh.
    (li 8 #x20) (lwbrx 7 5 8)
    (cmpwi 7 1) (bne fail)
    (li 8 #x28) (lwbrx 7 5 8)
    (lis 9 #xB007) (ori 9 9 #x0219)
    (cmpw 7 9) (bne fail)
    (lwz 7 #x200 5)
    (cmpw 7 9) (bne fail)
    (lwz 7 #x23C 5)
    (lis 9 #xB007) (ori 9 9 #x0228)
    (cmpw 7 9) (bne fail)
    (lwz 7 #x64 3)
    (cmpwi 7 -1) (bne fail)
    (lis 9 #x600D) (ori 9 9 #x0219)
    (stw 9 #x3C 5)
    (b spin)
    fail
    (lis 9 #xDEAD) (ori 9 9 #x0219)
    (stw 9 #x3C 5)
    spin
    (b spin))
  #x80004000))

;; 5. Start Broadway at 80004000h and step Starlet boot init into WFI.
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80004000)
(starlet-step 64)
(let ((halted-pre (arm-halted *starlet*)))
  ;; Run live dual-CPU interleaved execution across both IPC rounds.
  (starlet-step-dual 1024 4)
  (format t "boot-regs: ver ~8,'0X srnprot ~8,'0X compat ~8,'0X ahb-pre ~8,'0X ahb-post ~8,'0X~%"
          (mem2-read32-le #x10004008)
          (mem2-read32-le #x1000400C)
          (mem2-read32-le #x10004010)
          (mem2-read32-le #x10004014)
          (sys.gc::hw-read32 #x064))
  (format t "sram-alias: lo ~8,'0X hi ~8,'0X boot0 ~8,'0X~%"
          (mem2-read32-le #x10004018)
          (mem2-read32-le #x1000401C)
          (sys.gc::hw-read32 #x18C))
  (format t "dual-ipc: halted-pre ~D r1 ~8,'0X done1 ~D r2 ~8,'0X done2 ~D receipt ~8,'0X verify ~8,'0X~%"
          halted-pre
          (mem2-read32-le #x10004040)
          (mem2-read32-le #x10004038)
          (mem2-read32-le #x10004044)
          (mem2-read32-le #x10004048)
          (mem2-read32-le #x10004028)
          (sys.gc::gc-read32 #x1000403C))
  (format t "payload-sha: w0 ~8,'0X w15 ~8,'0X sha-ok ~D h0 ~8,'0X~%"
          (sys.gc::gc-read32 #x10004200)
          (sys.gc::gc-read32 #x1000423C)
          (mem2-read32-le #x10004020)
          (mem2-read32-le #x10004024))
  (format t "hw-irqs: nand ~8,'0X aes ~8,'0X sha ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
          (mem2-read32-le #x1000402C)
          (mem2-read32-le #x10004030)
          (mem2-read32-le #x10004034)
          (sys.gc::hw-read32 #x038)
          (sys.gc::hw-read32 #x030))
  (format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*))
