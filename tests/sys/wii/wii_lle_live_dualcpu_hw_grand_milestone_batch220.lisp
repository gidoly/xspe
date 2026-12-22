;;;; wii_lle_live_dualcpu_hw_grand_milestone_batch220.lisp - Wii LLE Batch 220:
;;;; Unified Live Dual-CPU Broadway PPC32 + Starlet ARM926EJ-S Hollywood
;;;; Full-Hardware Grand Milestone combining Batches 216-219:
;;;;   - Starlet boot/config (HW_VERSION, HW_SRNPROT, HW_COMPAT, HW_AHBPROT),
;;;;     SRAM Bank 0/1 aliasing, and CP15 MMU (VA 20004000h -> PA 10004000h)
;;;;   - Round 1 IPC: OTP key + NAND page 5 DMA + AES-128-CBC decrypt + SHA-1
;;;;     + OTP digest verify + HW_AHBPROT unlock
;;;;   - Round 2 IPC: SDHC0 CMD17 SDMA + USB EHCI/OHCI0 + DI INQUIRY + GPIO
;;;;   - Broadway dual-round IRQ handler and full subsystem verification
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

;;; Shared MEM2 mailbox layout (PA 10004000h, Starlet VA 20004000h, Broadway EA D0004000h):
;;;   +00h: cmd            (Broadway -> Starlet: 1=crypto/NAND/OTP/AHBPROT, 2=SDHC/USB/DI/GPIO)
;;;   +04h: status         (Starlet  -> Broadway: A5A50001h / A5A50002h)
;;;   +08h: hw_ver         (00000021h)
;;;   +0Ch: hw_srnprot     (FFFFFFFFh)
;;;   +10h: hw_compat      (00000001h)
;;;   +14h: hw_ahbprot_pre (00000000h)
;;;   +18h: sram_alias_lo  (5352414Dh via FFFF0800h with SRNPROT.5=1)
;;;   +1Ch: sram_alias_hi  (414C5431h via FFFF0800h with SRNPROT.5=0)
;;;   +20h: sha_ok         (1 when H0..H4 match OTP words 0..4)
;;;   +24h: sha_h0         (390C0008h)
;;;   +28h: receipt        (B0070220h written in Round 2)
;;;   +2Ch: nand_irq       (40000002h)
;;;   +30h: aes_irq        (40000004h)
;;;   +34h: sha_irq        (40000008h)
;;;   +38h: done_r1        (Broadway IRQ handler sets 1 on Round 1)
;;;   +3Ch: verify_ok      (Broadway main writes BE 600D0220h on pass)
;;;   +40h: status_r1      (Broadway IRQ handler saves Round 1 status)
;;;   +44h: status_r2      (Broadway IRQ handler saves Round 2 status)
;;;   +48h: done_r2        (Broadway IRQ handler sets 1 on Round 2)
;;;   +4Ch: sdhc_caps      (010032B2h)
;;;   +50h: sdhc_clk       (000E0103h)
;;;   +54h: sdhc_int       (00000003h)
;;;   +58h: sdhc_irq       (40000080h)
;;;   +5Ch: ehci_ver       (01000010h)
;;;   +60h: ehci_hcs       (00001114h)
;;;   +64h: ohci_rev       (00000010h)
;;;   +68h: ohci_rha       (00000002h)
;;;   +6Ch: di_cvr         (00000000h)
;;;   +70h: di_sr          (00000018h)
;;;   +74h: di_irq         (40000004h)
;;;   +78h: gpio_out       (0000005Ah)
;;;   +7Ch: gpio_dir       (000000FFh)
;;;   +80h: gpio_in        (0000035Ah)
;;;   +84h: sctlr_saved    (Starlet SCTLR readback with M=1, V=1)
;;;   +88h: req_va_saved   (Starlet aliased VA: 20004000h)
;;;   +100h..13Fh:         64B encrypted NAND page 5 buffer
;;;   +200h..23Fh:         64B decrypted payload buffer (B0070220h..B007022Fh)
;;;   +300h..33Fh:         64B SDHC0 CMD17 SDMA buffer (53443137h..53443146h)
;;;   +400h..41Fh:         32B DI INQUIRY DMA buffer

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)
;; Disable boot0 ROM so Starlet executes internal SRAM at FFFF0000h.
(sys.gc::hw-write32 #x18C #x1000)

;; Mount tiny synthetic 512-byte disc image so DI INQUIRY executes and DI_CVR reads closed (0).
(let ((img (make-array #x200 :element-type '(unsigned-byte 8) :initial-element 0)))
  (ref-host-file-put "batch220_di.gcm" img)
  (setq *ref-host-args* '("batch220_di.gcm")))
(let* ((name (stage-alloc 64))
       (nlen (host-arg 0 name 64))
       (h (host-file-open name (wrap 32 nlen))))
  (sys.gc::di-mount-handle h #x200))

;; Seed SDHC0 card sector 1 (offset 200h) with 16 big-endian words (53443137h + i, "SD17"..).
(dotimes (i 16)
  (let ((w (+ #x53443137 i))
        (off (+ #x200 (ash i 2))))
    (starlet-sdhc-poke8 0 off       (logand (ash w -24) #xFF))
    (starlet-sdhc-poke8 0 (+ off 1) (logand (ash w -16) #xFF))
    (starlet-sdhc-poke8 0 (+ off 2) (logand (ash w -8) #xFF))
    (starlet-sdhc-poke8 0 (+ off 3) (logand w #xFF))))

;; Drive external input pins bits 8..9 (mask 00000300h) high on Starlet GPIO.
(sys.gc::hw-gpio-drive #x300 #x300)

;; Build ARMv5TEJ L1 section table in MEM1 at PA 00004000h (little-endian descriptors):
(mem-write 32 #x00007FFC #xFFF00C02 :le) ; L1[0xFFF]: VA FFF00000h -> PA FFF00000h (high SRAM vectors)
(mem-write 32 #x00004340 #x0D000C02 :le) ; L1[0x0D0]: VA 0D000000h -> PA 0D000000h (Hollywood MMIO mirror)
(mem-write 32 #x00004360 #x0D800C02 :le) ; L1[0x0D8]: VA 0D800000h -> PA 0D800000h (Hollywood MMIO primary)
(mem-write 32 #x00004800 #x10000C02 :le) ; L1[0x200]: VA 20000000h -> PA 10000000h (MEM2 virtual alias)

;; 1. Seed 64B plaintext payload (16 BE words B0070220h..B007022Fh) at MEM2 10008000h.
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x10008000 (ash i 2)) (+ #xB0070220 i)))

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
;; Lock HW_AHBPROT AFTER host setup; Starlet unlocks it after Round 1 verification.
(sys.gc::hw-write32 #x064 #x00000000)

;; 2. Install Starlet ARM926EJ-S program in internal SRAM (FFFF0000h):
(starlet-sram-write32 #x000 #xEA00000E) ; Reset -> reset
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UND -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; SVC -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; DABT -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; rsvd -> B .
(starlet-sram-write32 #x018 #xEA000032) ; IRQ -> irq_handler
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ -> B .
(starlet-sram-write32 #x020 #x00000000) ; pad
(starlet-sram-write32 #x024 #x00000000) ; pad
(starlet-sram-write32 #x028 #x00000000) ; pad
(starlet-sram-write32 #x02C #x00000000) ; pad
(starlet-sram-write32 #x030 #x00000000) ; pad
(starlet-sram-write32 #x034 #x00000000) ; pad
(starlet-sram-write32 #x038 #x00000000) ; pad
(starlet-sram-write32 #x03C #x00000000) ; pad
(starlet-sram-write32 #x040 #xE59F032C) ; R0 = HW_BASE (0D800000h)
(starlet-sram-write32 #x044 #xE59F132C) ; R1 = REQ_PA (10004000h)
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
(starlet-sram-write32 #x070 #xE59F4304) ; R4 = SRAM Bank 0 (0D400800h)
(starlet-sram-write32 #x074 #xE59F5304) ; R5 = SRAM high alias (FFFF0800h)
(starlet-sram-write32 #x078 #xE59F6304) ; R6 = 'SRAM' (5352414Dh)
(starlet-sram-write32 #x07C #xE5846000) ; write 'SRAM' to 0D400800h
(starlet-sram-write32 #x080 #xE5952000) ; read back from FFFF0800h (SRNPROT.5=1)
(starlet-sram-write32 #x084 #xE5812018) ; save sram_alias_lo at +18h
(starlet-sram-write32 #x088 #xE59F72F8) ; R7 = SRAM Bank 1 (0D410800h)
(starlet-sram-write32 #x08C #xE59F62F8) ; R6 = 'ALT1' (414C5431h)
(starlet-sram-write32 #x090 #xE5876000) ; write 'ALT1' to 0D410800h
(starlet-sram-write32 #x094 #xE5908060) ; R8 = HW_SRNPROT
(starlet-sram-write32 #x098 #xE3C89020) ; clear bit 5 (SRAM_MIRROR)
(starlet-sram-write32 #x09C #xE5809060) ; write HW_SRNPROT (bit 5=0 -> FFFF0000h aliases Bank 1!)
;; Mirror the 3 bank-switch trampoline instructions into Bank 1 (0D4100xxh)
(starlet-sram-write32 #x100A0 #xE5952000) ; read back from FFFF0800h (SRNPROT.5=0 -> Bank 1 'ALT1')
(starlet-sram-write32 #x100A4 #xE581201C) ; save sram_alias_hi at +1Ch
(starlet-sram-write32 #x100A8 #xE5808060) ; restore HW_SRNPROT (bit 5=1 -> FFFF0000h returns to Bank 0)
(starlet-sram-write32 #x0A0 #xE5952000) ; read back from FFFF0800h (SRNPROT.5=0 -> Bank 1 'ALT1')
(starlet-sram-write32 #x0A4 #xE581201C) ; save sram_alias_hi at +1Ch
(starlet-sram-write32 #x0A8 #xE5808060) ; restore HW_SRNPROT (bit 5=1 -> FFFF0000h returns to Bank 0)
(starlet-sram-write32 #x0AC #xE59F22DC) ; R2 = L1 table PA (00004000h)
(starlet-sram-write32 #x0B0 #xEE022F10) ; MCR p15, 0, R2, c2, c0, 0 ; TTBR0
(starlet-sram-write32 #x0B4 #xE3A02003) ; R2 = 3 (domain 0 manager)
(starlet-sram-write32 #x0B8 #xEE032F10) ; MCR p15, 0, R2, c3, c0, 0 ; DACR
(starlet-sram-write32 #x0BC #xEE112F10) ; MRC p15, 0, R2, c1, c0, 0 ; SCTLR
(starlet-sram-write32 #x0C0 #xE3822001) ; SCTLR.M = 1
(starlet-sram-write32 #x0C4 #xEE012F10) ; MCR p15, 0, R2, c1, c0, 0 ; enable MMU
(starlet-sram-write32 #x0C8 #xE3A02010) ; R2 = IY1
(starlet-sram-write32 #x0CC #xE580200C) ; HW_IPC_ARMCTRL = IY1
(starlet-sram-write32 #x0D0 #xE3A02101) ; R2 = 40000000h (+hw-irq-ipc+)
(starlet-sram-write32 #x0D4 #xE580203C) ; HW_ARMIRQMASK = +hw-irq-ipc+
(starlet-sram-write32 #x0D8 #xE321F053) ; MSR CPSR_c, #0x53 ; SVC, IRQ enabled
(starlet-sram-write32 #x0DC #xE3A02000) ; R2 = 0
(starlet-sram-write32 #x0E0 #xEE070F90) ; MCR p15, 0, R2, c7, c0, 4 ; WFI
(starlet-sram-write32 #x0E4 #xEAFFFFFD) ; B wfi_loop
(starlet-sram-write32 #x0E8 #xE59F0284) ; R0 = HW_BASE (0D800000h)
(starlet-sram-write32 #x0EC #xE5905000) ; R5 = HW_IPC_PPCMSG (10004000h)
(starlet-sram-write32 #x0F0 #xE2851410) ; R1 = VA 20004000h (MMU alias of PA 10004000h)
(starlet-sram-write32 #x0F4 #xE5811088) ; save req_va_saved at +88h
(starlet-sram-write32 #x0F8 #xEE116F10) ; MRC p15, 0, R6, c1, c0, 0 ; read SCTLR
(starlet-sram-write32 #x0FC #xE5816084) ; save sctlr_saved at +84h
(starlet-sram-write32 #x100 #xE5912000) ; R2 = cmd (1 or 2) via MMU alias
(starlet-sram-write32 #x104 #xE3520002) ; cmd == 2?
(starlet-sram-write32 #x108 #x0A00004B) ; BEQ round2
(starlet-sram-write32 #x10C #xE59F8280) ; R8 = NAND_BASE (0D010000h)
(starlet-sram-write32 #x110 #xE59F9280) ; R9 = AES_BASE (0D020000h)
(starlet-sram-write32 #x114 #xE59FA280) ; R10 = SHA_BASE (0D030000h)
(starlet-sram-write32 #x118 #xE3A03005) ; R3 = OTP slot 5
(starlet-sram-write32 #x11C #xE3834102) ; R4 = 80000000h | slot
(starlet-sram-write32 #x120 #xE58041EC) ; HW_OTP_CMD = 80000000h | slot
(starlet-sram-write32 #x124 #xE59041F0) ; R4 = HW_OTP_DATA
(starlet-sram-write32 #x128 #xE589400C) ; push HW_AES_KEY
(starlet-sram-write32 #x12C #xE2833001) ; slot++
(starlet-sram-write32 #x130 #xE3530009) ; slot < 9?
(starlet-sram-write32 #x134 #xBAFFFFF8) ; BLT otp_key_loop
(starlet-sram-write32 #x138 #xE3A04000) ; R4 = 0
(starlet-sram-write32 #x13C #xE5894010) ; IV[0]=0
(starlet-sram-write32 #x140 #xE5894010) ; IV[1]=0
(starlet-sram-write32 #x144 #xE5894010) ; IV[2]=0
(starlet-sram-write32 #x148 #xE5894010) ; IV[3]=0
(starlet-sram-write32 #x14C #xE3A04005) ; R4 = page 5
(starlet-sram-write32 #x150 #xE588400C) ; HW_NAND_ADDR1 = 5
(starlet-sram-write32 #x154 #xE2856C01) ; R6 = PA 10004100h (ct buf)
(starlet-sram-write32 #x158 #xE5886010) ; HW_NAND_DATABUF = 10004100h
(starlet-sram-write32 #x15C #xE59F423C) ; R4 = D0300040h (EXEC|IRQ|RD|CMD=30h|LEN=64)
(starlet-sram-write32 #x160 #xE5884000) ; HW_NAND_CTRL
(starlet-sram-write32 #x164 #xE5904038) ; R4 = HW_ARMIRQFLAG (nand seen)
(starlet-sram-write32 #x168 #xE581402C) ; save nand_irq at +2Ch
(starlet-sram-write32 #x16C #xE3A04002) ; R4 = +hw-irq-nand+
(starlet-sram-write32 #x170 #xE5804038) ; W1C HW_ARMIRQFLAG.NAND
(starlet-sram-write32 #x174 #xE5896004) ; HW_AES_SRC = 10004100h
(starlet-sram-write32 #x178 #xE2857C02) ; R7 = PA 10004200h (pt buf)
(starlet-sram-write32 #x17C #xE5897008) ; HW_AES_DST = 10004200h
(starlet-sram-write32 #x180 #xE59F421C) ; R4 = D8000003h (EXEC|IRQ|CRYPT|DEC|4blk-1)
(starlet-sram-write32 #x184 #xE5894000) ; HW_AES_CTRL
(starlet-sram-write32 #x188 #xE5904038) ; R4 = HW_ARMIRQFLAG (aes seen)
(starlet-sram-write32 #x18C #xE5814030) ; save aes_irq at +30h
(starlet-sram-write32 #x190 #xE3A04004) ; R4 = +hw-irq-aes+
(starlet-sram-write32 #x194 #xE5804038) ; W1C HW_ARMIRQFLAG.AES
(starlet-sram-write32 #x198 #xE59F4208) ; R4 = 67452301h (SHA H0)
(starlet-sram-write32 #x19C #xE58A4008) ; H0
(starlet-sram-write32 #x1A0 #xE59F4204) ; R4 = EFCDAB89h (SHA H1)
(starlet-sram-write32 #x1A4 #xE58A400C) ; H1
(starlet-sram-write32 #x1A8 #xE59F4200) ; R4 = 98BADCFEh (SHA H2)
(starlet-sram-write32 #x1AC #xE58A4010) ; H2
(starlet-sram-write32 #x1B0 #xE59F41FC) ; R4 = 10325476h (SHA H3)
(starlet-sram-write32 #x1B4 #xE58A4014) ; H3
(starlet-sram-write32 #x1B8 #xE59F41F8) ; R4 = C3D2E1F0h (SHA H4)
(starlet-sram-write32 #x1BC #xE58A4018) ; H4
(starlet-sram-write32 #x1C0 #xE58A7004) ; HW_SHA_SRC = 10004200h
(starlet-sram-write32 #x1C4 #xE59F41F0) ; R4 = C0000000h (EXEC|IRQ|1blk-1)
(starlet-sram-write32 #x1C8 #xE58A4000) ; HW_SHA_CTRL
(starlet-sram-write32 #x1CC #xE5904038) ; R4 = HW_ARMIRQFLAG (sha seen)
(starlet-sram-write32 #x1D0 #xE5814034) ; save sha_irq at +34h
(starlet-sram-write32 #x1D4 #xE3A04008) ; R4 = +hw-irq-sha+
(starlet-sram-write32 #x1D8 #xE5804038) ; W1C HW_ARMIRQFLAG.SHA
(starlet-sram-write32 #x1DC #xE59A4008) ; R4 = H0
(starlet-sram-write32 #x1E0 #xE5814024) ; save sha_h0 at +24h
(starlet-sram-write32 #x1E4 #xE3A03000) ; R3 = slot 0
(starlet-sram-write32 #x1E8 #xE3A07000) ; R7 = diff acc = 0
(starlet-sram-write32 #x1EC #xE28AB008) ; R11 = &HW_SHA_H0
(starlet-sram-write32 #x1F0 #xE3834102) ; R4 = 80000000h | slot
(starlet-sram-write32 #x1F4 #xE58041EC) ; HW_OTP_CMD
(starlet-sram-write32 #x1F8 #xE59041F0) ; R4 = expected H[slot]
(starlet-sram-write32 #x1FC #xE79B6103) ; R6 = actual H[slot]
(starlet-sram-write32 #x200 #xE0244006) ; R4 = expected ^ actual
(starlet-sram-write32 #x204 #xE1877004) ; R7 |= R4
(starlet-sram-write32 #x208 #xE2833001) ; slot++
(starlet-sram-write32 #x20C #xE3530005) ; slot < 5?
(starlet-sram-write32 #x210 #xBAFFFFF6) ; BLT sha_chk_loop
(starlet-sram-write32 #x214 #xE3570000) ; diff == 0?
(starlet-sram-write32 #x218 #x03A04001) ; MOVEQ R4, #1
(starlet-sram-write32 #x21C #x13A04000) ; MOVNE R4, #0
(starlet-sram-write32 #x220 #xE5814020) ; save sha_ok at +20h
(starlet-sram-write32 #x224 #xE3E04000) ; MVN R4, #0 (FFFFFFFFh)
(starlet-sram-write32 #x228 #xE5804064) ; HW_AHBPROT = FFFFFFFFh
(starlet-sram-write32 #x22C #xE59F418C) ; R4 = A5A50000h
(starlet-sram-write32 #x230 #xE0222004) ; R2 = A5A50001h
(starlet-sram-write32 #x234 #xE5812004) ; write status at +04h
(starlet-sram-write32 #x238 #xEA000047) ; B ipc_reply
(starlet-sram-write32 #x23C #xE59F4180) ; R4 = SD0_BASE (0D070000h)
(starlet-sram-write32 #x240 #xE5946040) ; CAPABILITIES
(starlet-sram-write32 #x244 #xE581604C) ; save sdhc_caps at +4Ch
(starlet-sram-write32 #x248 #xE59F6178) ; SD_CLK_EN
(starlet-sram-write32 #x24C #xE584602C) ; CLOCK_CONTROL
(starlet-sram-write32 #x250 #xE594602C) ; readback CLOCK_CONTROL
(starlet-sram-write32 #x254 #xE5816050) ; save sdhc_clk at +50h
(starlet-sram-write32 #x258 #xE3A06003) ; CMD_COMPLETE | TRANSFER_COMPLETE
(starlet-sram-write32 #x25C #xE5846034) ; INT_STATUS_EN
(starlet-sram-write32 #x260 #xE5846038) ; INT_SIGNAL_EN
(starlet-sram-write32 #x264 #xE2857C03) ; R7 = PA 10004300h (SDMA dest)
(starlet-sram-write32 #x268 #xE5847000) ; SDMA_SYSADDR
(starlet-sram-write32 #x26C #xE59F6158) ; 1 blk x 64B
(starlet-sram-write32 #x270 #xE5846004) ; BLOCK_SIZE_CNT
(starlet-sram-write32 #x274 #xE3A06001) ; sector 1 (offset 200h)
(starlet-sram-write32 #x278 #xE5846008) ; ARGUMENT
(starlet-sram-write32 #x27C #xE59F614C) ; CMD17 DMA read
(starlet-sram-write32 #x280 #xE584600C) ; COMMAND
(starlet-sram-write32 #x284 #xE5946030) ; INT_STATUS
(starlet-sram-write32 #x288 #xE5816054) ; save sdhc_int at +54h
(starlet-sram-write32 #x28C #xE5906038) ; HW_ARMIRQFLAG
(starlet-sram-write32 #x290 #xE5816058) ; save sdhc_irq at +58h
(starlet-sram-write32 #x294 #xE3A06003) ; W1C SDHC INT_STATUS
(starlet-sram-write32 #x298 #xE5846030) ; W1C SDHC INT_STATUS
(starlet-sram-write32 #x29C #xE3A06080) ; +hw-irq-sdhc+
(starlet-sram-write32 #x2A0 #xE5806038) ; W1C HW_ARMIRQFLAG.SDHC
(starlet-sram-write32 #x2A4 #xE59F4128) ; R4 = EHCI_BASE (0D040000h)
(starlet-sram-write32 #x2A8 #xE5946000) ; CAPLENGTH/HCIVERSION
(starlet-sram-write32 #x2AC #xE581605C) ; save ehci_ver at +5Ch
(starlet-sram-write32 #x2B0 #xE5946004) ; HCSPARAMS
(starlet-sram-write32 #x2B4 #xE5816060) ; save ehci_hcs at +60h
(starlet-sram-write32 #x2B8 #xE59F4118) ; R4 = OHCI0_BASE (0D050000h)
(starlet-sram-write32 #x2BC #xE5946000) ; HcRevision
(starlet-sram-write32 #x2C0 #xE5816064) ; save ohci_rev at +64h
(starlet-sram-write32 #x2C4 #xE5946048) ; HcRhDescriptorA
(starlet-sram-write32 #x2C8 #xE5816068) ; save ohci_rha at +68h
(starlet-sram-write32 #x2CC #xE59F4108) ; R4 = DI_BASE (0D006000h)
(starlet-sram-write32 #x2D0 #xE5946004) ; DI_CVR
(starlet-sram-write32 #x2D4 #xE581606C) ; save di_cvr at +6Ch
(starlet-sram-write32 #x2D8 #xE3A06008) ; TCINTMSK
(starlet-sram-write32 #x2DC #xE5846000) ; DI_SR
(starlet-sram-write32 #x2E0 #xE59F60F8) ; INQUIRY
(starlet-sram-write32 #x2E4 #xE5846008) ; DI_CMDBUF0
(starlet-sram-write32 #x2E8 #xE2857C04) ; R7 = PA 10004400h (DI_MAR)
(starlet-sram-write32 #x2EC #xE5847014) ; DI_MAR
(starlet-sram-write32 #x2F0 #xE3A06020) ; 32 bytes
(starlet-sram-write32 #x2F4 #xE5846018) ; DI_LENGTH
(starlet-sram-write32 #x2F8 #xE3A06003) ; DMA | TSTART
(starlet-sram-write32 #x2FC #xE584601C) ; DI_CR
(starlet-sram-write32 #x300 #xE5946000) ; DI_SR
(starlet-sram-write32 #x304 #xE5816070) ; save di_sr at +70h
(starlet-sram-write32 #x308 #xE5906038) ; HW_ARMIRQFLAG
(starlet-sram-write32 #x30C #xE5816074) ; save di_irq at +74h
(starlet-sram-write32 #x310 #xE3A06018) ; W1C TCINT, keep TCINTMSK
(starlet-sram-write32 #x314 #xE5846000) ; DI_SR ack
(starlet-sram-write32 #x318 #xE3A06004) ; +hw-irq-di+
(starlet-sram-write32 #x31C #xE5806038) ; W1C HW_ARMIRQFLAG.DI
(starlet-sram-write32 #x320 #xE3A060FF) ; GPIO_DIR = FFh
(starlet-sram-write32 #x324 #xE58060E4) ; HW_GPIO_DIR
(starlet-sram-write32 #x328 #xE3A0605A) ; GPIO_OUT = 5Ah
(starlet-sram-write32 #x32C #xE58060E0) ; HW_GPIO_OUT
(starlet-sram-write32 #x330 #xE59060E0) ; readback HW_GPIO_OUT
(starlet-sram-write32 #x334 #xE5816078) ; save gpio_out at +78h
(starlet-sram-write32 #x338 #xE59060E4) ; readback HW_GPIO_DIR
(starlet-sram-write32 #x33C #xE581607C) ; save gpio_dir at +7Ch
(starlet-sram-write32 #x340 #xE59060E8) ; read HW_GPIO_IN
(starlet-sram-write32 #x344 #xE5816080) ; save gpio_in at +80h
(starlet-sram-write32 #x348 #xE59F4094) ; R4 = B0070220h
(starlet-sram-write32 #x34C #xE5814028) ; save receipt at +28h
(starlet-sram-write32 #x350 #xE59F4068) ; R4 = A5A50000h
(starlet-sram-write32 #x354 #xE0222004) ; R2 = A5A50002h
(starlet-sram-write32 #x358 #xE5812004) ; write status at +04h
(starlet-sram-write32 #x35C #xE5805008) ; HW_IPC_ARMMSG = 10004000h
(starlet-sram-write32 #x360 #xE3A04015) ; IY1|Y1|X1
(starlet-sram-write32 #x364 #xE580400C) ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x368 #xE3A04101) ; 40000000h (+hw-irq-ipc+)
(starlet-sram-write32 #x36C #xE5804038) ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x370 #xE25EF004) ; SUBS PC, LR, #4
(starlet-sram-write32 #x374 #x0D800000) ; 0D800000h
(starlet-sram-write32 #x378 #x10004000) ; 10004000h
(starlet-sram-write32 #x37C #x0D400800) ; 0D400800h
(starlet-sram-write32 #x380 #xFFFF0800) ; FFFF0800h
(starlet-sram-write32 #x384 #x5352414D) ; 5352414Dh
(starlet-sram-write32 #x388 #x0D410800) ; 0D410800h
(starlet-sram-write32 #x38C #x414C5431) ; 414C5431h
(starlet-sram-write32 #x390 #x00004000) ; 00004000h
(starlet-sram-write32 #x394 #x0D010000) ; 0D010000h
(starlet-sram-write32 #x398 #x0D020000) ; 0D020000h
(starlet-sram-write32 #x39C #x0D030000) ; 0D030000h
(starlet-sram-write32 #x3A0 #xD0300040) ; D0300040h
(starlet-sram-write32 #x3A4 #xD8000003) ; D8000003h
(starlet-sram-write32 #x3A8 #x67452301) ; 67452301h
(starlet-sram-write32 #x3AC #xEFCDAB89) ; EFCDAB89h
(starlet-sram-write32 #x3B0 #x98BADCFE) ; 98BADCFEh
(starlet-sram-write32 #x3B4 #x10325476) ; 10325476h
(starlet-sram-write32 #x3B8 #xC3D2E1F0) ; C3D2E1F0h
(starlet-sram-write32 #x3BC #xC0000000) ; C0000000h
(starlet-sram-write32 #x3C0 #xA5A50000) ; A5A50000h
(starlet-sram-write32 #x3C4 #x0D070000) ; 0D070000h
(starlet-sram-write32 #x3C8 #x000E0101) ; 000E0101h
(starlet-sram-write32 #x3CC #x00010040) ; 00010040h
(starlet-sram-write32 #x3D0 #x11200011) ; 11200011h
(starlet-sram-write32 #x3D4 #x0D040000) ; 0D040000h
(starlet-sram-write32 #x3D8 #x0D050000) ; 0D050000h
(starlet-sram-write32 #x3DC #x0D006000) ; 0D006000h
(starlet-sram-write32 #x3E0 #x12000000) ; 12000000h
(starlet-sram-write32 #x3E4 #xB0070220) ; B0070220h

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
    ;; Round 1 IPC: cmd = 1 (NAND page 5 -> AES-128-CBC -> SHA-1 -> OTP -> unlock AHBPROT)
    (li 6 1) (li 8 0) (stwbrx 6 5 8)
    (lis 6 #x1000) (ori 6 6 #x4000)
    (stw 6 0 3)                         ; HW_IPC_PPCMSG = 10004000h
    (li 6 #x11) (stw 6 4 3)             ; HW_IPC_PPCCTRL = IY1|X1
    wait_r1
    (li 8 #x38) (lwbrx 7 5 8)
    (cmpwi 7 0)
    (beq wait_r1)
    ;; Round 2 IPC: cmd = 2 (SDHC0 CMD17 SDMA + USB EHCI/OHCI + DI INQUIRY + GPIO)
    (li 6 2) (li 8 0) (stwbrx 6 5 8)
    (lis 6 #x1000) (ori 6 6 #x4000)
    (stw 6 0 3)                         ; HW_IPC_PPCMSG = 10004000h
    (li 6 #x11) (stw 6 4 3)             ; HW_IPC_PPCCTRL = IY1|X1
    wait_r2
    (li 8 #x48) (lwbrx 7 5 8)
    (cmpwi 7 0)
    (beq wait_r2)
    ;; Verify Round 1 + Round 2 subsystem results and HW_AHBPROT == FFFFFFFFh.
    (li 8 #x20) (lwbrx 7 5 8)
    (cmpwi 7 1) (bne fail)              ; sha_ok == 1
    (li 8 #x28) (lwbrx 7 5 8)
    (lis 9 #xB007) (ori 9 9 #x0220)
    (cmpw 7 9) (bne fail)               ; receipt == B0070220h
    (lwz 7 #x200 5)
    (cmpw 7 9) (bne fail)               ; decrypted w0 == B0070220h
    (lwz 7 #x23C 5)
    (lis 9 #xB007) (ori 9 9 #x022F)
    (cmpw 7 9) (bne fail)               ; decrypted w15 == B007022Fh
    (lwz 7 #x64 3)
    (cmpwi 7 -1) (bne fail)             ; HW_AHBPROT == FFFFFFFFh
    (li 8 #x4C) (lwbrx 7 5 8)
    (lis 9 #x0100) (ori 9 9 #x32B2)
    (cmpw 7 9) (bne fail)               ; sdhc_caps
    (li 8 #x54) (lwbrx 7 5 8)
    (cmpwi 7 3) (bne fail)              ; sdhc_int
    (lwz 7 #x300 5)
    (lis 9 #x5344) (ori 9 9 #x3137)
    (cmpw 7 9) (bne fail)               ; sdhc_w0 ("SD17")
    (li 8 #x5C) (lwbrx 7 5 8)
    (lis 9 #x0100) (ori 9 9 #x0010)
    (cmpw 7 9) (bne fail)               ; ehci_ver
    (li 8 #x64) (lwbrx 7 5 8)
    (cmpwi 7 #x10) (bne fail)           ; ohci_rev
    (li 8 #x70) (lwbrx 7 5 8)
    (cmpwi 7 #x18) (bne fail)           ; di_sr
    (li 8 #x80) (lwbrx 7 5 8)
    (li 9 #x35A)
    (cmpw 7 9) (bne fail)               ; gpio_in
    (li 8 #x88) (lwbrx 7 5 8)
    (lis 9 #x2000) (ori 9 9 #x4000)
    (cmpw 7 9) (bne fail)               ; req_va_saved == 20004000h
    (lis 9 #x600D) (ori 9 9 #x0220)
    (stw 9 #x3C 5)
    (b spin)
    fail
    (lis 9 #xDEAD) (ori 9 9 #x0220)
    (stw 9 #x3C 5)
    spin
    (b spin))
  #x80004000))

;; 5. Start Broadway at 80004000h and step Starlet boot init (config/SRAM/MMU) into WFI.
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80004000)
(starlet-step 96)
(let ((halted-pre (arm-halted *starlet*)))
  ;; Run live dual-CPU interleaved execution across both IPC rounds.
  (starlet-step-dual 2048 4)
  (let ((sctlr (mem2-read32-le #x10004084)))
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
    (format t "payload-sha: w0 ~8,'0X w15 ~8,'0X sha-ok ~D h0 ~8,'0X nand ~8,'0X aes ~8,'0X sha ~8,'0X~%"
            (sys.gc::gc-read32 #x10004200)
            (sys.gc::gc-read32 #x1000423C)
            (mem2-read32-le #x10004020)
            (mem2-read32-le #x10004024)
            (mem2-read32-le #x1000402C)
            (mem2-read32-le #x10004030)
            (mem2-read32-le #x10004034))
    (format t "sdhc0: caps ~8,'0X clk ~8,'0X int ~8,'0X irq ~8,'0X w0 ~8,'0X w15 ~8,'0X~%"
            (mem2-read32-le #x1000404C)
            (mem2-read32-le #x10004050)
            (mem2-read32-le #x10004054)
            (mem2-read32-le #x10004058)
            (sys.gc::gc-read32 #x10004300)
            (sys.gc::gc-read32 #x1000433C))
    (format t "usb: ehci-ver ~8,'0X ehci-hcs ~8,'0X ohci-rev ~8,'0X ohci-rha ~8,'0X~%"
            (mem2-read32-le #x1000405C)
            (mem2-read32-le #x10004060)
            (mem2-read32-le #x10004064)
            (mem2-read32-le #x10004068))
    (format t "di-gpio: cvr ~8,'0X sr ~8,'0X di-irq ~8,'0X out ~8,'0X dir ~8,'0X in ~8,'0X~%"
            (mem2-read32-le #x1000406C)
            (mem2-read32-le #x10004070)
            (mem2-read32-le #x10004074)
            (mem2-read32-le #x10004078)
            (mem2-read32-le #x1000407C)
            (mem2-read32-le #x10004080))
    (format t "mmu-irqs: va ~8,'0X sctlr-m ~D sctlr-v ~D faults-mmu ~D armirq ~8,'0X ppcirq ~8,'0X~%"
            (mem2-read32-le #x10004088)
            (logand sctlr 1)
            (logand (ash sctlr -13) 1)
            *starlet-mmu-faults*
            (sys.gc::hw-read32 #x038)
            (sys.gc::hw-read32 #x030))
    (format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
            *starlet-unmapped*
            sys.gc::*gc-unmapped*
            sys.gc::*io-unknown-count*)))
