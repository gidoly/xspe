;;;; wii_lle_live_coldboot_hollywood_full_grand_milestone_batch245.lisp - Wii LLE Batch 245:
;;;; Unified Live Dual-CPU Cold-Boot Hollywood Full Grand Milestone (combining Batches 241-244):
;;;;   1. Cold-Boot Boot0 ROM (FFFF0000h, HW_BOOT0 = 0, HW_RESETS = FFFFFFDFh, HW_AHBPROT = 0):
;;;;        - Confirms Broadway stays frozen at 80010000h across (starlet-step-dual 16 0).
;;;;        - Live Starlet executes Boot0 ROM -> writes boot_seed (B0070245h) & stage1_marker
;;;;          ('STG1') -> jumps (BX R4) to Stage-1 SRAM (0D400200h).
;;;;   2. Stage-1 SRAM Full Hollywood I/O, Security & Chained Crypto Suite:
;;;;        - Disables Boot0 ROM (HW_BOOT0 = 1000h), verifies FFFF0018h aliases SRAM IRQ vector,
;;;;          unlocks HW_AHBPROT (0 -> FFFFFFFFh).
;;;;        - SDHC0 CMD17 SDMA 512B read directly into MEM2 (PA 10010000h) + OTP words 0..1 +
;;;;          EHCI/OHCI0/OHCI1/SDHC1 caps/version probes into MEM2 (PA 10010400h).
;;;;        - 93C56 SEEPROM bit-bang read words 0..1 (5345h, 0245h) + SRAM Bank 0/1 alias
;;;;          trampoline check ('SRAM' / 'ALT1').
;;;;        - 2-Part Chained AES-128-CBC encrypt+decrypt + 2-Block Chained SHA-1 DMA
;;;;          (exact NIST SP 800-38A / SHA-1 vectors into MEM1 PA 00020000h).
;;;;        - Releases Broadway via HW_RESETS.RSTB_CPU (FFFFFFFFh) and enters WFI.
;;;;   3. Live Broadway PPC32 Wakeup, VI/GX/EFB->XFB, MEM2 Verify & Hollywood IPC:
;;;;        - Configures VI (TFBL = 00100000h, DCR = 0005h), renders GX triangle via WGP,
;;;;          copies EFB->XFB into 00100000h.
;;;;        - Exchanges IPC ping/ACK (A5A50245h) with Starlet's straight-line SRAM IRQ handler.
;;;;        - Reloads base regs after 0x500, verifies Boot0 seed, Stage-1 handoff, AHBPROT,
;;;;          MEM2 SDHC0/OTP/USB/SDHC1, SEEPROM, SRAM alias, chained AES/SHA-1, VI/GX/XFB,
;;;;          and IPC ACK on-CPU, then stamps verify = 600D0245h.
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

;;; Shared MEM1 boot/handoff & security block (PA 00005000h, Broadway EA 80005000h):
;;;   +00h: boot_seed     (B0070245h LE)
;;;   +04h: stage1_marker (53544731h 'STG1' LE)
;;;   +08h: stage1_ok     (00000001h LE)
;;;   +0Ch: boot0_post    (00001000h LE)
;;;   +10h: vec_irq_post  (EA000018h LE)
;;;   +14h: ahbprot_pre   (00000000h LE)
;;;   +18h: ahbprot_post  (FFFFFFFFh LE)
;;;   +1Ch: rst_post      (FFFFFFFFh LE)
;;;   +20h: seeprom0      (00005345h LE)
;;;   +24h: seeprom1      (00000245h LE)
;;;   +28h: sram_bank0    (5352414Dh 'SRAM' LE)
;;;   +2Ch: sram_bank1    (414C5431h 'ALT1' LE)
;;;
;;; Shared MEM1 IPC mailbox (PA 00004000h, Broadway EA 80004000h):
;;;   +00h: ack_status    (A5A50245h LE)
;;;   +04h: ipc_done      (00000001h LE)
;;;   +08h: status_irq    (A5A50245h LE)
;;;   +0Ch: verify        (600D0245h BE pass / DEAD0245h BE fail)
;;;
;;; GX / VI readback buffer (PA 00005100h, Broadway EA 80005100h):
;;;   +00h: vi_tfbl       (00100000h BE)
;;;   +04h: vi_dcr        (00000005h BE)
;;;   +08h: efb_px        (FF2080E0h BE)
;;;   +0Ch: xfb_px        (6FB86F4Fh BE)
;;;
;;; MEM1 crypto buffers (PA 00020000h, Broadway EA 80020000h):
;;;   00020000h..0002001Fh: 32B AES-128-CBC plaintext (NIST SP 800-38A F.2.1 blocks 1 & 2, BE)
;;;   00020020h..0002003Fh: 32B AES-128-CBC ciphertext output (BE)
;;;   00020040h..0002005Fh: 32B AES-128-CBC decrypted plaintext output (BE)
;;;   00020100h..0002017Fh: 128B (2x64B) SHA-1 input payload ((0x40 + i) & 0xFF)
;;;   00020400h..00020410h: SHA-1 digest H0..H4 (LE)
;;;   00020414h: sha_src_post (00020180h LE)  00020418h: sha_irq (00000008h LE)
;;;   0002041Ch: aes_src_post (00020040h LE)  00020420h: aes_dst_post (00020060h LE)
;;;   00020424h: aes_irq      (00000004h LE)
;;;
;;; MEM2 SDHC0/OTP/USB/SDHC1 buffer (PA 10010000h, Broadway EA 90010000h):
;;;   10010000h..100101FFh: 512B SDHC0 CMD17 SDMA sector 1 (53444800h + i, BE)
;;;   10010400h: otp0       10010404h: otp1
;;;   10010408h: ehci_ver   1001040Ch: ehci_hcs
;;;   10010410h: ohci0_rev  10010414h: ohci0_rha
;;;   10010418h: ohci1_rev  1001041Ch: ohci1_rha
;;;   10010420h: sdhc0_int  10010424h: sdhc0_irq  10010428h: sdhc0_addr_post
;;;   1001042Ch: sdhc0_caps 10010430h: sdhc0_clk
;;;   10010434h: sdhc1_caps 10010438h: sdhc1_clk

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Seed synthetic 512-byte SD sector 1 (offset 200h) with 128 big-endian words (53444800h + i).
(dotimes (i 128)
  (let ((w (+ #x53444800 i))
        (off (+ #x200 (ash i 2))))
    (starlet-sdhc-poke8 0 off       (logand (ash w -24) #xFF))
    (starlet-sdhc-poke8 0 (+ off 1) (logand (ash w -16) #xFF))
    (starlet-sdhc-poke8 0 (+ off 2) (logand (ash w -8) #xFF))
    (starlet-sdhc-poke8 0 (+ off 3) (logand w #xFF))))

;; Seed Hollywood OTP words 0..1 and 93C56 SEEPROM words 0..1.
(starlet-set-otp-word 0 #x11223344)
(starlet-set-otp-word 1 #x55667788)
(starlet-set-seeprom-word 0 #x5345)
(starlet-set-seeprom-word 1 #x0245)

;; Seed NIST SP 800-38A F.2.1 2-block plaintext (32B, BE words) at PA 00020000h.
(write-ppc-words #x00020000
                 '(#x6BC1BEE2 #x2E409F96 #xE93D7E11 #x7393172A
                   #xAE2D8A57 #x1E03AC9C #x9EB76FAC #x45AF8E51))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00020020 (ash i 2)) 0))

;; Seed 128-byte (2x64B) SHA-1 input payload at PA 00020100h.
(dotimes (i 128)
  (sys.gc::gc-write8 (+ #x00020100 i) (logand (+ #x40 i) #xFF)))

;; Clear shared MEM1/MEM2 buffers and XFB target.
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00005100 (ash i 2)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00020400 (ash i 2)) 0))
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00100000 (ash i 2)) 0))
(dotimes (i 128)
  (sys.gc::gc-write32 (+ #x10010000 (ash i 2)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x10010400 (ash i 2)) 0))

;; Enable GX CP linked FIFO and PE alpha read mode 2; clear EFB [0..15]x[0..15].
(sys.gc::gc-write16 #x0C000002 #x0011)
(sys.gc::gc-write16 #x0C001008 #x0002)
(dotimes (y 16)
  (dotimes (x 16)
    (sys.gc::gc-write32 (+ #x08000000 (* y 4096) (* x 4)) #x00000000)
    (sys.gc::gc-write32 (+ #x08400000 (* y 4096) (* x 4)) #x00FFFFFF)))

;; Clear pending Starlet/PI IRQs, hold Broadway in reset, THEN lock HW_AHBPROT.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)
(sys.gc::hw-write32 #x064 #x00000000)

;; 1. Install Boot0 ROM image at FFFF0000h (active while HW_BOOT0 bit 12 == 0).
(starlet-boot0-write32 #x000 #xEA00000E) ; 000: Reset -> boot0_start (040h)
(starlet-boot0-write32 #x004 #xEAFFFFFE) ; 004: UND -> B .
(starlet-boot0-write32 #x008 #xEAFFFFFE) ; 008: SVC -> B .
(starlet-boot0-write32 #x00C #xEAFFFFFE) ; 00C: PABT -> B .
(starlet-boot0-write32 #x010 #xEAFFFFFE) ; 010: DABT -> B .
(starlet-boot0-write32 #x014 #xEAFFFFFE) ; 014: rsvd -> B .
(starlet-boot0-write32 #x018 #xEAFFFFFE) ; 018: IRQ -> B . (replaced by SRAM after disable)
(starlet-boot0-write32 #x01C #xEAFFFFFE) ; 01C: FIQ -> B .
;; boot0_start @ 040h
(starlet-boot0-write32 #x040 #xE59F0018) ; 040: LDR R0, =MEM1_BOOT (060h)
(starlet-boot0-write32 #x044 #xE59F1018) ; 044: LDR R1, =boot_seed (064h)
(starlet-boot0-write32 #x048 #xE5801000) ; 048: STR R1, [R0, #0x00] ; boot_seed = B0070245h
(starlet-boot0-write32 #x04C #xE59F2014) ; 04C: LDR R2, =stage1_marker (068h)
(starlet-boot0-write32 #x050 #xE5802004) ; 050: STR R2, [R0, #0x04] ; stage1_marker = 'STG1'
(starlet-boot0-write32 #x054 #xE59F4010) ; 054: LDR R4, =stage1_entry (06Ch)
(starlet-boot0-write32 #x058 #xE12FFF14) ; 058: BX R4
;; Boot0 literal pool @ 060h
(starlet-boot0-write32 #x060 #x00005000) ; 060: mem1_boot
(starlet-boot0-write32 #x064 #xB0070245) ; 064: boot_seed
(starlet-boot0-write32 #x068 #x53544731) ; 068: stage1_marker ('STG1')
(starlet-boot0-write32 #x06C #x0D400200) ; 06C: stage1_entry

;; 2. Install Stage-1 SRAM vectors (000h..01Ch), straight-line IRQ handler (080h..0B0h),
;;    and full Stage-1 Hollywood suite (200h..620h). Once HW_BOOT0 bit 12 is set,
;;    FFFF0000h aliases these.
(starlet-sram-write32 #x000 #xEAFFFFFE) ; 000: Reset -> B .
(starlet-sram-write32 #x004 #xEAFFFFFE) ; 004: UND -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; 008: SVC -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; 00C: PABT -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; 010: DABT -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; 014: rsvd -> B .
(starlet-sram-write32 #x018 #xEA000018) ; 018: IRQ -> irq (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; 01C: FIQ -> B .

;; Straight-line IPC IRQ handler (080h): NO BL so LR_irq is never clobbered.
(starlet-sram-write32 #x080 #xE59FA024) ; 080: LDR R10, =0D800000h (0ACh)
(starlet-sram-write32 #x084 #xE59A8000) ; 084: LDR R8, [R10, #0x00] ; HW_IPC_PPCMSG
(starlet-sram-write32 #x088 #xE59F2020) ; 088: LDR R2, =A5A50245h (0B0h)
(starlet-sram-write32 #x08C #xE5882000) ; 08C: STR R2, [R8, #0x00] ; ack_status
(starlet-sram-write32 #x090 #xE58A8008) ; 090: STR R8, [R10, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x094 #xE3A04015) ; 094: MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x098 #xE58A400C) ; 098: STR R4, [R10, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x09C #xE3A04101) ; 09C: MOV R4, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x0A0 #xE58A4038) ; 0A0: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x0A4 #xE25EF004) ; 0A4: SUBS PC, LR, #4
(starlet-sram-write32 #x0A8 #xE1A00000) ; 0A8: NOP
(starlet-sram-write32 #x0AC #x0D800000) ; 0AC: LIT hw_base
(starlet-sram-write32 #x0B0 #xA5A50245) ; 0B0: LIT ack_status

;; Stage-1 SRAM entry @ 200h (physical 0D400200h)
(starlet-sram-write32 #x200 #xE59F0368) ; 200: LDR R0, =0D800000h (HW_BASE)
(starlet-sram-write32 #x204 #xE59F1368) ; 204: LDR R1, =00005000h (MEM1_BOOT)
(starlet-sram-write32 #x208 #xE5912004) ; 208: LDR R2, [R1, #0x04] ; stage1_marker
(starlet-sram-write32 #x20C #xE59F3364) ; 20C: LDR R3, ='STG1'
(starlet-sram-write32 #x210 #xE1520003) ; 210: CMP R2, R3
(starlet-sram-write32 #x214 #xE3A02000) ; 214: MOV R2, #0x0
(starlet-sram-write32 #x218 #x03A02001) ; 218: MOVEQ R2, #0x1
(starlet-sram-write32 #x21C #xE5812008) ; 21C: STR R2, [R1, #0x08] ; save stage1_ok
(starlet-sram-write32 #x220 #xE3A02A01) ; 220: MOV R2, #0x1000
(starlet-sram-write32 #x224 #xE580218C) ; 224: STR R2, [R0, #0x18C] ; HW_BOOT0 = 1000h
(starlet-sram-write32 #x228 #xE590318C) ; 228: LDR R3, [R0, #0x18C] ; readback HW_BOOT0
(starlet-sram-write32 #x22C #xE581300C) ; 22C: STR R3, [R1, #0x0C] ; save boot0_post
(starlet-sram-write32 #x230 #xE59F4344) ; 230: LDR R4, =FFFF0018h (high IRQ vec)
(starlet-sram-write32 #x234 #xE5943000) ; 234: LDR R3, [R4, #0x00] ; now SRAM EA000018h
(starlet-sram-write32 #x238 #xE5813010) ; 238: STR R3, [R1, #0x10] ; save vec_irq_post
(starlet-sram-write32 #x23C #xE5903064) ; 23C: LDR R3, [R0, #0x64] ; HW_AHBPROT pre (0)
(starlet-sram-write32 #x240 #xE5813014) ; 240: STR R3, [R1, #0x14] ; save ahbprot_pre
(starlet-sram-write32 #x244 #xE3E02000) ; 244: MVN R2, #0 ; FFFFFFFFh
(starlet-sram-write32 #x248 #xE5802064) ; 248: STR R2, [R0, #0x64] ; unlock HW_AHBPROT
(starlet-sram-write32 #x24C #xE5903064) ; 24C: LDR R3, [R0, #0x64] ; readback FFFFFFFFh
(starlet-sram-write32 #x250 #xE5813018) ; 250: STR R3, [R1, #0x18] ; save ahbprot_post
(starlet-sram-write32 #x254 #xE59FC324) ; 254: LDR R12, =10010400h (MEM2_DATA)
(starlet-sram-write32 #x258 #xE59F4324) ; 258: LDR R4, =0D070000h (SD0_BASE)
(starlet-sram-write32 #x25C #xE5946040) ; 25C: LDR R6, [R4, #0x40] ; SDHC0 CAPABILITIES
(starlet-sram-write32 #x260 #xE58C602C) ; 260: STR R6, [R12, #0x2C] ; save sdhc0_caps
(starlet-sram-write32 #x264 #xE59F631C) ; 264: LDR R6, =000E0101h (SD_CLK_EN)
(starlet-sram-write32 #x268 #xE584602C) ; 268: STR R6, [R4, #0x2C] ; CLOCK_CONTROL
(starlet-sram-write32 #x26C #xE594602C) ; 26C: LDR R6, [R4, #0x2C] ; readback CLOCK_CONTROL
(starlet-sram-write32 #x270 #xE58C6030) ; 270: STR R6, [R12, #0x30] ; save sdhc0_clk
(starlet-sram-write32 #x274 #xE3A06003) ; 274: MOV R6, #0x3
(starlet-sram-write32 #x278 #xE5846034) ; 278: STR R6, [R4, #0x34] ; INT_STATUS_EN
(starlet-sram-write32 #x27C #xE5846038) ; 27C: STR R6, [R4, #0x38] ; INT_SIGNAL_EN
(starlet-sram-write32 #x280 #xE59F2304) ; 280: LDR R2, =10010000h (MEM2_SD_BUF)
(starlet-sram-write32 #x284 #xE5842000) ; 284: STR R2, [R4, #0x00] ; SDMA_SYSADDR
(starlet-sram-write32 #x288 #xE59F6300) ; 288: LDR R6, =00010200h (SD_BLK_1x512)
(starlet-sram-write32 #x28C #xE5846004) ; 28C: STR R6, [R4, #0x04] ; BLOCK_SIZE_CNT
(starlet-sram-write32 #x290 #xE3A06001) ; 290: MOV R6, #0x1
(starlet-sram-write32 #x294 #xE5846008) ; 294: STR R6, [R4, #0x08] ; ARGUMENT = sector 1
(starlet-sram-write32 #x298 #xE59F62F4) ; 298: LDR R6, =11200011h (SD_CMD17)
(starlet-sram-write32 #x29C #xE584600C) ; 29C: STR R6, [R4, #0x0C] ; COMMAND (CMD17 DMA)
(starlet-sram-write32 #x2A0 #xE5946000) ; 2A0: LDR R6, [R4, #0x00] ; SDMA_SYSADDR post
(starlet-sram-write32 #x2A4 #xE58C6028) ; 2A4: STR R6, [R12, #0x28] ; save sdhc0_addr_post
(starlet-sram-write32 #x2A8 #xE5946030) ; 2A8: LDR R6, [R4, #0x30] ; INT_STATUS
(starlet-sram-write32 #x2AC #xE58C6020) ; 2AC: STR R6, [R12, #0x20] ; save sdhc0_int
(starlet-sram-write32 #x2B0 #xE5906038) ; 2B0: LDR R6, [R0, #0x38] ; HW_ARMIRQFLAG
(starlet-sram-write32 #x2B4 #xE58C6024) ; 2B4: STR R6, [R12, #0x24] ; save sdhc0_irq
(starlet-sram-write32 #x2B8 #xE3A06003) ; 2B8: MOV R6, #0x3
(starlet-sram-write32 #x2BC #xE5846030) ; 2BC: STR R6, [R4, #0x30] ; W1C SDHC0 INT_STATUS
(starlet-sram-write32 #x2C0 #xE3A06080) ; 2C0: MOV R6, #0x80
(starlet-sram-write32 #x2C4 #xE5806038) ; 2C4: STR R6, [R0, #0x38] ; W1C HW_ARMIRQFLAG.SDHC0
(starlet-sram-write32 #x2C8 #xE3A02000) ; 2C8: MOV R2, #0x0
(starlet-sram-write32 #x2CC #xE3826102) ; 2CC: ORR R6, R2, #0x80000000 ; OTP_READ
(starlet-sram-write32 #x2D0 #xE58061EC) ; 2D0: STR R6, [R0, #0x1EC] ; HW_OTP_CMD
(starlet-sram-write32 #x2D4 #xE59061F0) ; 2D4: LDR R6, [R0, #0x1F0] ; HW_OTP_DATA
(starlet-sram-write32 #x2D8 #xE78C6102) ; 2D8: STR R6, [R12, R2, LSL #2] ; save otp[i]
(starlet-sram-write32 #x2DC #xE2822001) ; 2DC: ADD R2, R2, #0x1
(starlet-sram-write32 #x2E0 #xE3520002) ; 2E0: CMP R2, #2
(starlet-sram-write32 #x2E4 #xBAFFFFF8) ; 2E4: BLT otp_loop
(starlet-sram-write32 #x2E8 #xE59F42A8) ; 2E8: LDR R4, =0D040000h (EHCI_BASE)
(starlet-sram-write32 #x2EC #xE5946000) ; 2EC: LDR R6, [R4, #0x00] ; EHCI CAPLEN/VER
(starlet-sram-write32 #x2F0 #xE58C6008) ; 2F0: STR R6, [R12, #0x08] ; save ehci_ver
(starlet-sram-write32 #x2F4 #xE5946004) ; 2F4: LDR R6, [R4, #0x04] ; EHCI HCSPARAMS
(starlet-sram-write32 #x2F8 #xE58C600C) ; 2F8: STR R6, [R12, #0x0C] ; save ehci_hcs
(starlet-sram-write32 #x2FC #xE59F4298) ; 2FC: LDR R4, =0D050000h (OHCI0_BASE)
(starlet-sram-write32 #x300 #xE5946000) ; 300: LDR R6, [R4, #0x00] ; OHCI0 HcRevision
(starlet-sram-write32 #x304 #xE58C6010) ; 304: STR R6, [R12, #0x10] ; save ohci0_rev
(starlet-sram-write32 #x308 #xE5946048) ; 308: LDR R6, [R4, #0x48] ; OHCI0 HcRhDescriptorA
(starlet-sram-write32 #x30C #xE58C6014) ; 30C: STR R6, [R12, #0x14] ; save ohci0_rha
(starlet-sram-write32 #x310 #xE59F4288) ; 310: LDR R4, =0D060000h (OHCI1_BASE)
(starlet-sram-write32 #x314 #xE5946000) ; 314: LDR R6, [R4, #0x00] ; OHCI1 HcRevision
(starlet-sram-write32 #x318 #xE58C6018) ; 318: STR R6, [R12, #0x18] ; save ohci1_rev
(starlet-sram-write32 #x31C #xE5946048) ; 31C: LDR R6, [R4, #0x48] ; OHCI1 HcRhDescriptorA
(starlet-sram-write32 #x320 #xE58C601C) ; 320: STR R6, [R12, #0x1C] ; save ohci1_rha
(starlet-sram-write32 #x324 #xE59F4278) ; 324: LDR R4, =0D080000h (SD1_BASE)
(starlet-sram-write32 #x328 #xE5946040) ; 328: LDR R6, [R4, #0x40] ; SDHC1 CAPABILITIES
(starlet-sram-write32 #x32C #xE58C6034) ; 32C: STR R6, [R12, #0x34] ; save sdhc1_caps
(starlet-sram-write32 #x330 #xE59F6250) ; 330: LDR R6, =000E0101h (SD_CLK_EN)
(starlet-sram-write32 #x334 #xE584602C) ; 334: STR R6, [R4, #0x2C] ; SDHC1 CLOCK_CONTROL
(starlet-sram-write32 #x338 #xE594602C) ; 338: LDR R6, [R4, #0x2C] ; readback SDHC1 CLOCK_CONTROL
(starlet-sram-write32 #x33C #xE58C6038) ; 33C: STR R6, [R12, #0x38] ; save sdhc1_clk
(starlet-sram-write32 #x340 #xE3A02B07) ; 340: MOV R2, #0x1C00
(starlet-sram-write32 #x344 #xE58020E4) ; 344: STR R2, [R0, #0xE4] ; HW_GPIO_DIR (CS|CLK|MOSI)
(starlet-sram-write32 #x348 #xE3A04000) ; 348: MOV R4, #0x0
(starlet-sram-write32 #x34C #xEB000069) ; 34C: BL seeprom_read
(starlet-sram-write32 #x350 #xE5815020) ; 350: STR R5, [R1, #0x20] ; save seeprom[0]
(starlet-sram-write32 #x354 #xE3A04001) ; 354: MOV R4, #0x1
(starlet-sram-write32 #x358 #xEB000066) ; 358: BL seeprom_read
(starlet-sram-write32 #x35C #xE5815024) ; 35C: STR R5, [R1, #0x24] ; save seeprom[1]
(starlet-sram-write32 #x360 #xE5908060) ; 360: LDR R8, [R0, #0x60] ; HW_SRNPROT pre (FFFFFFFFh)
(starlet-sram-write32 #x364 #xE59F423C) ; 364: LDR R4, =0D400800h (SRAM Bank 0)
(starlet-sram-write32 #x368 #xE59F523C) ; 368: LDR R5, =FFFF0800h (high alias)
(starlet-sram-write32 #x36C #xE59F623C) ; 36C: LDR R6, ='SRAM'
(starlet-sram-write32 #x370 #xE5846000) ; 370: STR R6, [R4, #0] ; Bank 0 sentinel
(starlet-sram-write32 #x374 #xE5952000) ; 374: LDR R2, [R5, #0] ; read via FFFF0800h (Bank 0)
(starlet-sram-write32 #x378 #xE5812028) ; 378: STR R2, [R1, #0x28] ; save sram_bank0
(starlet-sram-write32 #x37C #xE59F7230) ; 37C: LDR R7, =0D410800h (SRAM Bank 1)
(starlet-sram-write32 #x380 #xE59F6230) ; 380: LDR R6, ='ALT1'
(starlet-sram-write32 #x384 #xE5876000) ; 384: STR R6, [R7, #0] ; Bank 1 sentinel
(starlet-sram-write32 #x388 #xE3C89020) ; 388: BIC R9, R8, #0x20 ; clear SRNPROT.5
(starlet-sram-write32 #x38C #xE5809060) ; 38C: STR R9, [R0, #0x60] ; switch FFFF0000h -> Bank 1
;; Mirror the 3 bank-switch trampoline instructions into Bank 1 (10390h..10398h).
(starlet-sram-write32 #x10390 #xE5952000) ; Bank 1 390: TRAMP: LDR R2, [R5, #0] ; read via FFFF0800h (Bank 1)
(starlet-sram-write32 #x10394 #xE581202C) ; Bank 1 394: TRAMP: STR R2, [R1, #0x2C] ; save sram_bank1
(starlet-sram-write32 #x10398 #xE5808060) ; Bank 1 398: TRAMP: STR R8, [R0, #0x60] ; restore HW_SRNPROT (Bank 0)
(starlet-sram-write32 #x390 #xE5952000) ; 390: TRAMP: LDR R2, [R5, #0] ; read via FFFF0800h (Bank 1)
(starlet-sram-write32 #x394 #xE581202C) ; 394: TRAMP: STR R2, [R1, #0x2C] ; save sram_bank1
(starlet-sram-write32 #x398 #xE5808060) ; 398: TRAMP: STR R8, [R0, #0x60] ; restore HW_SRNPROT (Bank 0)
(starlet-sram-write32 #x39C #xE59FB218) ; 39C: LDR R11, =00020400h (MEM1_CRYPTO_STAT)
(starlet-sram-write32 #x3A0 #xE59F4218) ; 3A0: LDR R4, =0D020000h (AES_BASE)
(starlet-sram-write32 #x3A4 #xE59F2218) ; 3A4: LDR R2, =AES_K0
(starlet-sram-write32 #x3A8 #xE584200C) ; 3A8: STR R2, [R4, #0x0C] ; push AES_KEY[0]
(starlet-sram-write32 #x3AC #xE59F2214) ; 3AC: LDR R2, =AES_K1
(starlet-sram-write32 #x3B0 #xE584200C) ; 3B0: STR R2, [R4, #0x0C] ; push AES_KEY[1]
(starlet-sram-write32 #x3B4 #xE59F2210) ; 3B4: LDR R2, =AES_K2
(starlet-sram-write32 #x3B8 #xE584200C) ; 3B8: STR R2, [R4, #0x0C] ; push AES_KEY[2]
(starlet-sram-write32 #x3BC #xE59F220C) ; 3BC: LDR R2, =AES_K3
(starlet-sram-write32 #x3C0 #xE584200C) ; 3C0: STR R2, [R4, #0x0C] ; push AES_KEY[3]
(starlet-sram-write32 #x3C4 #xE59F2208) ; 3C4: LDR R2, =AES_IV0
(starlet-sram-write32 #x3C8 #xE5842010) ; 3C8: STR R2, [R4, #0x10] ; push AES_IV[0]
(starlet-sram-write32 #x3CC #xE59F2204) ; 3CC: LDR R2, =AES_IV1
(starlet-sram-write32 #x3D0 #xE5842010) ; 3D0: STR R2, [R4, #0x10] ; push AES_IV[1]
(starlet-sram-write32 #x3D4 #xE59F2200) ; 3D4: LDR R2, =AES_IV2
(starlet-sram-write32 #x3D8 #xE5842010) ; 3D8: STR R2, [R4, #0x10] ; push AES_IV[2]
(starlet-sram-write32 #x3DC #xE59F21FC) ; 3DC: LDR R2, =AES_IV3
(starlet-sram-write32 #x3E0 #xE5842010) ; 3E0: STR R2, [R4, #0x10] ; push AES_IV[3]
(starlet-sram-write32 #x3E4 #xE59F21F8) ; 3E4: LDR R2, =00020000h (AES_PT_PA)
(starlet-sram-write32 #x3E8 #xE5842004) ; 3E8: STR R2, [R4, #0x04] ; AES_SRC
(starlet-sram-write32 #x3EC #xE59F21F4) ; 3EC: LDR R2, =00020020h (AES_CT_PA)
(starlet-sram-write32 #x3F0 #xE5842008) ; 3F0: STR R2, [R4, #0x08] ; AES_DST
(starlet-sram-write32 #x3F4 #xE59F21F0) ; 3F4: LDR R2, =90000000h (AES_ENC1)
(starlet-sram-write32 #x3F8 #xE5842000) ; 3F8: STR R2, [R4, #0x00] ; 1-blk enc (reload IV)
(starlet-sram-write32 #x3FC #xE59F21EC) ; 3FC: LDR R2, =D4000000h (AES_ENC1_CHAIN_IRQ)
(starlet-sram-write32 #x400 #xE5842000) ; 400: STR R2, [R4, #0x00] ; 1-blk enc CHAIN_IV|IRQ
(starlet-sram-write32 #x404 #xE5906038) ; 404: LDR R6, [R0, #0x38] ; HW_ARMIRQFLAG
(starlet-sram-write32 #x408 #xE58B6024) ; 408: STR R6, [R11, #0x24] ; save aes_irq
(starlet-sram-write32 #x40C #xE3A06004) ; 40C: MOV R6, #0x4
(starlet-sram-write32 #x410 #xE5806038) ; 410: STR R6, [R0, #0x38] ; W1C HW_ARMIRQFLAG.AES
(starlet-sram-write32 #x414 #xE59F21CC) ; 414: LDR R2, =00020020h (AES_CT_PA)
(starlet-sram-write32 #x418 #xE5842004) ; 418: STR R2, [R4, #0x04] ; AES_SRC
(starlet-sram-write32 #x41C #xE59F21D0) ; 41C: LDR R2, =00020040h (AES_DEC_PA)
(starlet-sram-write32 #x420 #xE5842008) ; 420: STR R2, [R4, #0x08] ; AES_DST
(starlet-sram-write32 #x424 #xE59F21CC) ; 424: LDR R2, =98000000h (AES_DEC1)
(starlet-sram-write32 #x428 #xE5842000) ; 428: STR R2, [R4, #0x00] ; 1-blk dec (reload IV)
(starlet-sram-write32 #x42C #xE59F21C8) ; 42C: LDR R2, =9C000000h (AES_DEC1_CHAIN)
(starlet-sram-write32 #x430 #xE5842000) ; 430: STR R2, [R4, #0x00] ; 1-blk dec CHAIN_IV
(starlet-sram-write32 #x434 #xE5946004) ; 434: LDR R6, [R4, #0x04] ; AES_SRC post
(starlet-sram-write32 #x438 #xE58B601C) ; 438: STR R6, [R11, #0x1C] ; save aes_src_post
(starlet-sram-write32 #x43C #xE5946008) ; 43C: LDR R6, [R4, #0x08] ; AES_DST post
(starlet-sram-write32 #x440 #xE58B6020) ; 440: STR R6, [R11, #0x20] ; save aes_dst_post
(starlet-sram-write32 #x444 #xE59F41B4) ; 444: LDR R4, =0D030000h (SHA_BASE)
(starlet-sram-write32 #x448 #xE59F21B4) ; 448: LDR R2, =SHA_H0
(starlet-sram-write32 #x44C #xE5842008) ; 44C: STR R2, [R4, #0x08] ; HW_SHA_H0
(starlet-sram-write32 #x450 #xE59F21B0) ; 450: LDR R2, =SHA_H1
(starlet-sram-write32 #x454 #xE584200C) ; 454: STR R2, [R4, #0x0C] ; HW_SHA_H1
(starlet-sram-write32 #x458 #xE59F21AC) ; 458: LDR R2, =SHA_H2
(starlet-sram-write32 #x45C #xE5842010) ; 45C: STR R2, [R4, #0x10] ; HW_SHA_H2
(starlet-sram-write32 #x460 #xE59F21A8) ; 460: LDR R2, =SHA_H3
(starlet-sram-write32 #x464 #xE5842014) ; 464: STR R2, [R4, #0x14] ; HW_SHA_H3
(starlet-sram-write32 #x468 #xE59F21A4) ; 468: LDR R2, =SHA_H4
(starlet-sram-write32 #x46C #xE5842018) ; 46C: STR R2, [R4, #0x18] ; HW_SHA_H4
(starlet-sram-write32 #x470 #xE59F21A0) ; 470: LDR R2, =00020100h (SHA_SRC_PA)
(starlet-sram-write32 #x474 #xE5842004) ; 474: STR R2, [R4, #0x04] ; HW_SHA_SRC
(starlet-sram-write32 #x478 #xE59F219C) ; 478: LDR R2, =80000000h (SHA_CTRL0)
(starlet-sram-write32 #x47C #xE5842000) ; 47C: STR R2, [R4, #0x00] ; block 0 (64B)
(starlet-sram-write32 #x480 #xE59F2198) ; 480: LDR R2, =C0000000h (SHA_CTRL1_IRQ)
(starlet-sram-write32 #x484 #xE5842000) ; 484: STR R2, [R4, #0x00] ; block 1 (64B, chained, IRQ)
(starlet-sram-write32 #x488 #xE5946008) ; 488: LDR R6, [R4, #0x08] ; HW_SHA_H0
(starlet-sram-write32 #x48C #xE58B6000) ; 48C: STR R6, [R11, #0x00] ; save sha_h0
(starlet-sram-write32 #x490 #xE594600C) ; 490: LDR R6, [R4, #0x0C] ; HW_SHA_H1
(starlet-sram-write32 #x494 #xE58B6004) ; 494: STR R6, [R11, #0x04] ; save sha_h1
(starlet-sram-write32 #x498 #xE5946010) ; 498: LDR R6, [R4, #0x10] ; HW_SHA_H2
(starlet-sram-write32 #x49C #xE58B6008) ; 49C: STR R6, [R11, #0x08] ; save sha_h2
(starlet-sram-write32 #x4A0 #xE5946014) ; 4A0: LDR R6, [R4, #0x14] ; HW_SHA_H3
(starlet-sram-write32 #x4A4 #xE58B600C) ; 4A4: STR R6, [R11, #0x0C] ; save sha_h3
(starlet-sram-write32 #x4A8 #xE5946018) ; 4A8: LDR R6, [R4, #0x18] ; HW_SHA_H4
(starlet-sram-write32 #x4AC #xE58B6010) ; 4AC: STR R6, [R11, #0x10] ; save sha_h4
(starlet-sram-write32 #x4B0 #xE5946004) ; 4B0: LDR R6, [R4, #0x04] ; HW_SHA_SRC post
(starlet-sram-write32 #x4B4 #xE58B6014) ; 4B4: STR R6, [R11, #0x14] ; save sha_src_post
(starlet-sram-write32 #x4B8 #xE5906038) ; 4B8: LDR R6, [R0, #0x38] ; HW_ARMIRQFLAG
(starlet-sram-write32 #x4BC #xE58B6018) ; 4BC: STR R6, [R11, #0x18] ; save sha_irq
(starlet-sram-write32 #x4C0 #xE3A06008) ; 4C0: MOV R6, #0x8
(starlet-sram-write32 #x4C4 #xE5806038) ; 4C4: STR R6, [R0, #0x38] ; W1C HW_ARMIRQFLAG.SHA
(starlet-sram-write32 #x4C8 #xE3A02010) ; 4C8: MOV R2, #0x10
(starlet-sram-write32 #x4CC #xE580200C) ; 4CC: STR R2, [R0, #0x0C] ; HW_IPC_ARMCTRL = IY1
(starlet-sram-write32 #x4D0 #xE3A02101) ; 4D0: MOV R2, #0x40000000
(starlet-sram-write32 #x4D4 #xE580203C) ; 4D4: STR R2, [R0, #0x3C] ; HW_ARMIRQMASK = IPC
(starlet-sram-write32 #x4D8 #xE321F053) ; 4D8: MSR CPSR_c, #0x53 ; SVC, IRQ enabled
(starlet-sram-write32 #x4DC #xE5902194) ; 4DC: LDR R2, [R0, #0x194] ; HW_RESETS (FFFFFFDFh)
(starlet-sram-write32 #x4E0 #xE3822020) ; 4E0: ORR R2, R2, #0x20 ; set SRSTB_CPU = 1
(starlet-sram-write32 #x4E4 #xE5802194) ; 4E4: STR R2, [R0, #0x194] ; release Broadway
(starlet-sram-write32 #x4E8 #xE581201C) ; 4E8: STR R2, [R1, #0x1C] ; save rst_post
(starlet-sram-write32 #x4EC #xE3A02000) ; 4EC: MOV R2, #0x0
(starlet-sram-write32 #x4F0 #xEE072F90) ; 4F0: WFI (MCR p15,0,R2,c7,c0,4)
(starlet-sram-write32 #x4F4 #xEAFFFFFD) ; 4F4: B wfi_loop
(starlet-sram-write32 #x4F8 #xE3A06000) ; 4F8: MOV R6, #0 ; CS=0
(starlet-sram-write32 #x4FC #xE58060E0) ; 4FC: STR R6, [R0, #0xE0] ; HW_GPIO_OUT
(starlet-sram-write32 #x500 #xE3842C03) ; 500: ORR R2, R4, #0x300 ; READ cmd
(starlet-sram-write32 #x504 #xE3A0300A) ; 504: MOV R3, #10
(starlet-sram-write32 #x508 #xE3A06C04) ; 508: MOV R6, #0x400 ; CS=1
(starlet-sram-write32 #x50C #xE3120C02) ; 50C: TST R2, #0x200
(starlet-sram-write32 #x510 #x13866C10) ; 510: ORRNE R6, R6, #0x1000 ; MOSI=1
(starlet-sram-write32 #x514 #xE58060E0) ; 514: STR R6, [R0, #0xE0] ; CLK=0
(starlet-sram-write32 #x518 #xE3866C08) ; 518: ORR R6, R6, #0x800 ; CLK=1
(starlet-sram-write32 #x51C #xE58060E0) ; 51C: STR R6, [R0, #0xE0] ; rising CLK
(starlet-sram-write32 #x520 #xE3C66C08) ; 520: BIC R6, R6, #0x800 ; CLK=0
(starlet-sram-write32 #x524 #xE58060E0) ; 524: STR R6, [R0, #0xE0] ; falling CLK
(starlet-sram-write32 #x528 #xE1A02082) ; 528: LSL R2, R2, #1
(starlet-sram-write32 #x52C #xE2533001) ; 52C: SUBS R3, R3, #1
(starlet-sram-write32 #x530 #x1AFFFFF4) ; 530: BNE rd_cmd
(starlet-sram-write32 #x534 #xE3A05000) ; 534: MOV R5, #0
(starlet-sram-write32 #x538 #xE3A03010) ; 538: MOV R3, #16
(starlet-sram-write32 #x53C #xE3A06C0C) ; 53C: MOV R6, #0xC00 ; CS=1, CLK=1
(starlet-sram-write32 #x540 #xE58060E0) ; 540: STR R6, [R0, #0xE0]
(starlet-sram-write32 #x544 #xE59070E8) ; 544: LDR R7, [R0, #0xE8] ; HW_GPIO_IN
(starlet-sram-write32 #x548 #xE1A05085) ; 548: LSL R5, R5, #1
(starlet-sram-write32 #x54C #xE3170C20) ; 54C: TST R7, #0x2000 ; MISO
(starlet-sram-write32 #x550 #x13855001) ; 550: ORRNE R5, R5, #1
(starlet-sram-write32 #x554 #xE3A06C04) ; 554: MOV R6, #0x400 ; CS=1, CLK=0
(starlet-sram-write32 #x558 #xE58060E0) ; 558: STR R6, [R0, #0xE0]
(starlet-sram-write32 #x55C #xE2533001) ; 55C: SUBS R3, R3, #1
(starlet-sram-write32 #x560 #x1AFFFFF5) ; 560: BNE rd_data
(starlet-sram-write32 #x564 #xE3A06000) ; 564: MOV R6, #0 ; CS=0
(starlet-sram-write32 #x568 #xE58060E0) ; 568: STR R6, [R0, #0xE0]
(starlet-sram-write32 #x56C #xE12FFF1E) ; 56C: BX LR
;; Stage-1 literal pool (570h..620h):
(starlet-sram-write32 #x570 #x0D800000) ; 570: LIT LIT_0D800000 (0x0D800000)
(starlet-sram-write32 #x574 #x00005000) ; 574: LIT LIT_00005000 (0x00005000)
(starlet-sram-write32 #x578 #x53544731) ; 578: LIT LIT_53544731 (0x53544731)
(starlet-sram-write32 #x57C #xFFFF0018) ; 57C: LIT LIT_FFFF0018 (0xFFFF0018)
(starlet-sram-write32 #x580 #x10010400) ; 580: LIT LIT_10010400 (0x10010400)
(starlet-sram-write32 #x584 #x0D070000) ; 584: LIT LIT_0D070000 (0x0D070000)
(starlet-sram-write32 #x588 #x000E0101) ; 588: LIT LIT_000E0101 (0x000E0101)
(starlet-sram-write32 #x58C #x10010000) ; 58C: LIT LIT_10010000 (0x10010000)
(starlet-sram-write32 #x590 #x00010200) ; 590: LIT LIT_00010200 (0x00010200)
(starlet-sram-write32 #x594 #x11200011) ; 594: LIT LIT_11200011 (0x11200011)
(starlet-sram-write32 #x598 #x0D040000) ; 598: LIT LIT_0D040000 (0x0D040000)
(starlet-sram-write32 #x59C #x0D050000) ; 59C: LIT LIT_0D050000 (0x0D050000)
(starlet-sram-write32 #x5A0 #x0D060000) ; 5A0: LIT LIT_0D060000 (0x0D060000)
(starlet-sram-write32 #x5A4 #x0D080000) ; 5A4: LIT LIT_0D080000 (0x0D080000)
(starlet-sram-write32 #x5A8 #x0D400800) ; 5A8: LIT LIT_0D400800 (0x0D400800)
(starlet-sram-write32 #x5AC #xFFFF0800) ; 5AC: LIT LIT_FFFF0800 (0xFFFF0800)
(starlet-sram-write32 #x5B0 #x5352414D) ; 5B0: LIT LIT_5352414D (0x5352414D)
(starlet-sram-write32 #x5B4 #x0D410800) ; 5B4: LIT LIT_0D410800 (0x0D410800)
(starlet-sram-write32 #x5B8 #x414C5431) ; 5B8: LIT LIT_414C5431 (0x414C5431)
(starlet-sram-write32 #x5BC #x00020400) ; 5BC: LIT LIT_00020400 (0x00020400)
(starlet-sram-write32 #x5C0 #x0D020000) ; 5C0: LIT LIT_0D020000 (0x0D020000)
(starlet-sram-write32 #x5C4 #x2B7E1516) ; 5C4: LIT LIT_2B7E1516 (0x2B7E1516)
(starlet-sram-write32 #x5C8 #x28AED2A6) ; 5C8: LIT LIT_28AED2A6 (0x28AED2A6)
(starlet-sram-write32 #x5CC #xABF71588) ; 5CC: LIT LIT_ABF71588 (0xABF71588)
(starlet-sram-write32 #x5D0 #x09CF4F3C) ; 5D0: LIT LIT_09CF4F3C (0x09CF4F3C)
(starlet-sram-write32 #x5D4 #x00010203) ; 5D4: LIT LIT_00010203 (0x00010203)
(starlet-sram-write32 #x5D8 #x04050607) ; 5D8: LIT LIT_04050607 (0x04050607)
(starlet-sram-write32 #x5DC #x08090A0B) ; 5DC: LIT LIT_08090A0B (0x08090A0B)
(starlet-sram-write32 #x5E0 #x0C0D0E0F) ; 5E0: LIT LIT_0C0D0E0F (0x0C0D0E0F)
(starlet-sram-write32 #x5E4 #x00020000) ; 5E4: LIT LIT_00020000 (0x00020000)
(starlet-sram-write32 #x5E8 #x00020020) ; 5E8: LIT LIT_00020020 (0x00020020)
(starlet-sram-write32 #x5EC #x90000000) ; 5EC: LIT LIT_90000000 (0x90000000)
(starlet-sram-write32 #x5F0 #xD4000000) ; 5F0: LIT LIT_D4000000 (0xD4000000)
(starlet-sram-write32 #x5F4 #x00020040) ; 5F4: LIT LIT_00020040 (0x00020040)
(starlet-sram-write32 #x5F8 #x98000000) ; 5F8: LIT LIT_98000000 (0x98000000)
(starlet-sram-write32 #x5FC #x9C000000) ; 5FC: LIT LIT_9C000000 (0x9C000000)
(starlet-sram-write32 #x600 #x0D030000) ; 600: LIT LIT_0D030000 (0x0D030000)
(starlet-sram-write32 #x604 #x67452301) ; 604: LIT LIT_67452301 (0x67452301)
(starlet-sram-write32 #x608 #xEFCDAB89) ; 608: LIT LIT_EFCDAB89 (0xEFCDAB89)
(starlet-sram-write32 #x60C #x98BADCFE) ; 60C: LIT LIT_98BADCFE (0x98BADCFE)
(starlet-sram-write32 #x610 #x10325476) ; 610: LIT LIT_10325476 (0x10325476)
(starlet-sram-write32 #x614 #xC3D2E1F0) ; 614: LIT LIT_C3D2E1F0 (0xC3D2E1F0)
(starlet-sram-write32 #x618 #x00020100) ; 618: LIT LIT_00020100 (0x00020100)
(starlet-sram-write32 #x61C #x80000000) ; 61C: LIT LIT_80000000 (0x80000000)
(starlet-sram-write32 #x620 #xC0000000) ; 620: LIT LIT_C0000000 (0xC0000000)

;; 3. Broadway external interrupt handler at physical 00000500h (real mode, MSR[DR]=0):
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (00004000h)
    (li 8 #x00)
    (lwbrx 12 11 8)                      ; ack_status (LE->BE) = A5A50245h
    (li 8 #x08) (stwbrx 12 11 8)         ; status_irq = A5A50245h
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

;; 4. Broadway main at physical 00010000h (EA 80010000h):
(let ((prog
       (append
        '(;; Enable MSR.EE (0x8000)
          (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4)
          ;; r11 = GX/VI readback buffer EA (80005100h)
          (lis 11 #x8000) (ori 11 11 #x5100)
          ;; --- VI configuration (CC002000h) ---
          (lis 22 #xCC00) (ori 22 22 #x2000)
          (li 4 #x0005) (sth 4 #x02 22)    ; VI_DCR = ENB | NIN
          (lis 4 #x0010) (stw 4 #x1C 22)   ; VI_TFBL = 00100000h
          (lwz 7 #x1C 22) (stw 7 #x00 11)  ; [5100h] = VI_TFBL
          (lhz 7 #x02 22) (stw 7 #x04 11)  ; [5104h] = VI_DCR
          ;; --- Clear PI_INTSR ---
          (lis 3 #xCC00) (ori 3 3 #x3000)
          (li 4 -1) (stw 4 0 3)
          ;; --- Load vertex color RGBA8 = 2080E0FFh into r20; WGP base in r18 ---
          (lis 20 #x2080) (ori 20 20 #xE0FF)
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
        ;; Draw 0x90 TRIANGLES count=3: (0,0)-(15,0)-(0,15) at z=100 with color r20
        '((li 4 #x90) (stb 4 0 18)
          (li 4 3) (sth 4 0 18))
        (gx-vtx-r20-insns 0 0 100)
        (gx-vtx-r20-insns 15 0 100)
        (gx-vtx-r20-insns 0 15 100)
        ;; EFB-to-XFB copy (8x8 starting at (2, 2)) into MEM1 XFB PA 00100000h (00100000h >> 5 = 008000h)
        (gx-bp-insns #x49 #x000802)
        (gx-bp-insns #x4A #x001C07)
        (gx-bp-insns #x4B #x008000)
        (gx-bp-insns #x4D #x000001)
        (gx-bp-insns #x4E #x000100)
        (gx-bp-insns #x53 #x000000)
        (gx-bp-insns #x54 #x000000)
        (gx-bp-insns #x52 #x004003)
        '(;; Peek EFB color pixel (5, 5) at C8005014h and read XFB YUYV pair at EA 80100000h
          (lis 22 #xC800)
          (lwz 21 #x5014 22) (stw 21 #x08 11) ; [5108h] = FF2080E0h
          (lis 22 #x8010)
          (lwz 23 0 22) (stw 23 #x0C 11)      ; [510Ch] = 6FB86F4Fh
          ;; --- Set up PI & Hollywood IPC interrupts ---
          (lis 3 #xCC00) (ori 3 3 #x3000)
          (li 4 -1) (stw 4 0 3)               ; clear PI_INTSR
          (li 4 #x4000) (stw 4 4 3)           ; PI_INTMR = +int-acr+
          (lis 3 #xCD00)
          (lis 4 #x4000) (stw 4 #x34 3)       ; HW_PPCIRQMASK = +hw-irq-ipc+
          (lis 5 #x8000) (ori 5 5 #x4000)     ; r5 = IPC mailbox EA (80004000h)
          ;; Send IPC ping to Starlet SRAM IRQ handler (FFFF0018h)
          (lis 6 #x0000) (ori 6 6 #x4000)
          (stw 6 0 3)                         ; HW_IPC_PPCMSG = 00004000h
          (li 6 #x11) (stw 6 4 3)             ; HW_IPC_PPCCTRL = IY1|X1
          wait_ipc
          (li 8 #x04) (lwbrx 7 5 8)
          (cmpwi 7 0)
          (beq wait_ipc)
          ;; Reload ALL base regs after 0x500 IRQ handler clobbered r8..r12
          (lis 5 #x8000) (ori 5 5 #x4000)     ; IPC mailbox EA
          (lis 11 #x8000) (ori 11 11 #x5100)  ; GX/VI readback buffer EA
          (lis 12 #x8010)                     ; XFB EA (80100000h)
          (lis 14 #x8000) (ori 14 14 #x5000)  ; Boot/handoff + security block EA
          (lis 15 #x9001)                     ; MEM2 SDHC0/OTP/USB/SDHC1 EA (PA 10010000h)
          (lis 16 #x8002)                     ; MEM1 crypto base EA (PA 00020000h)
          ;; Verify Boot0 seed, Stage-1 marker check, HW_BOOT0 == 1000h, FFFF0018h alias,
          ;; HW_AHBPROT (0 -> FFFFFFFFh), HW_RESETS == FFFFFFFFh
          (li 8 #x00) (lwbrx 7 14 8)
          (lis 9 #xB007) (ori 9 9 #x0245)
          (cmpw 7 9) (bne fail)               ; boot_seed == B0070245h
          (li 8 #x08) (lwbrx 7 14 8)
          (cmpwi 7 1) (bne fail)              ; stage1_ok == 1
          (li 8 #x0C) (lwbrx 7 14 8)
          (cmpwi 7 #x1000) (bne fail)        ; boot0_post == 00001000h
          (li 8 #x10) (lwbrx 7 14 8)
          (lis 9 #xEA00) (ori 9 9 #x0018)
          (cmpw 7 9) (bne fail)               ; vec_irq_post == EA000018h
          (li 8 #x14) (lwbrx 7 14 8)
          (cmpwi 7 0) (bne fail)              ; ahbprot_pre == 00000000h
          (li 8 #x18) (lwbrx 7 14 8)
          (cmpwi 7 -1) (bne fail)             ; ahbprot_post == FFFFFFFFh
          (li 8 #x1C) (lwbrx 7 14 8)
          (cmpwi 7 -1) (bne fail)             ; rst_post == FFFFFFFFh
          ;; Verify 93C56 SEEPROM words 0..1 & SRAM Bank 0/1 alias
          (li 8 #x20) (lwbrx 7 14 8)
          (cmpwi 7 #x5345) (bne fail)         ; seeprom0
          (li 8 #x24) (lwbrx 7 14 8)
          (cmpwi 7 #x0245) (bne fail)         ; seeprom1
          (li 8 #x28) (lwbrx 7 14 8)
          (lis 9 #x5352) (ori 9 9 #x414D)
          (cmpw 7 9) (bne fail)               ; sram_bank0 == 'SRAM'
          (li 8 #x2C) (lwbrx 7 14 8)
          (lis 9 #x414C) (ori 9 9 #x5431)
          (cmpw 7 9) (bne fail)               ; sram_bank1 == 'ALT1'
          ;; Verify MEM2 SDHC0 SDMA sector 1 w0/w127 + OTP0..1 + USB EHCI/OHCI0/OHCI1 + SDHC1
          (lwz 7 #x000 15)
          (lis 9 #x5344) (ori 9 9 #x4800)
          (cmpw 7 9) (bne fail)               ; sdhc0 w0 == 53444800h
          (lwz 7 #x1FC 15)
          (lis 9 #x5344) (ori 9 9 #x487F)
          (cmpw 7 9) (bne fail)               ; sdhc0 w127 == 5344487Fh
          (li 8 #x400) (lwbrx 7 15 8)
          (lis 9 #x1122) (ori 9 9 #x3344)
          (cmpw 7 9) (bne fail)               ; otp0
          (li 8 #x404) (lwbrx 7 15 8)
          (lis 9 #x5566) (ori 9 9 #x7788)
          (cmpw 7 9) (bne fail)               ; otp1
          (li 8 #x408) (lwbrx 7 15 8)
          (lis 9 #x0100) (ori 9 9 #x0010)
          (cmpw 7 9) (bne fail)               ; ehci_ver
          (li 8 #x410) (lwbrx 7 15 8)
          (cmpwi 7 #x0010) (bne fail)         ; ohci0_rev
          (li 8 #x418) (lwbrx 7 15 8)
          (cmpwi 7 #x0010) (bne fail)         ; ohci1_rev
          (li 8 #x428) (lwbrx 7 15 8)
          (lis 9 #x1001) (ori 9 9 #x0200)
          (cmpw 7 9) (bne fail)               ; sdhc0_addr_post
          (li 8 #x434) (lwbrx 7 15 8)
          (lis 9 #x0100) (ori 9 9 #x32B2)
          (cmpw 7 9) (bne fail)               ; sdhc1_caps
          ;; Verify chained AES-128-CBC ciphertext w0/w7 & decrypted plaintext w0/w7
          (lwz 7 #x020 16) (lis 9 #x7649) (ori 9 9 #xABAC) (cmpw 7 9) (bne fail)
          (lwz 7 #x03C 16) (lis 9 #x9176) (ori 9 9 #x78B2) (cmpw 7 9) (bne fail)
          (lwz 7 #x040 16) (lis 9 #x6BC1) (ori 9 9 #xBEE2) (cmpw 7 9) (bne fail)
          (lwz 7 #x05C 16) (lis 9 #x45AF) (ori 9 9 #x8E51) (cmpw 7 9) (bne fail)
          ;; Verify chained 2-block SHA-1 digest H0/H4 & auto-advance SRC
          (li 8 #x400) (lwbrx 7 16 8)
          (lis 9 #x349E) (ori 9 9 #xAB84) (cmpw 7 9) (bne fail)
          (li 8 #x410) (lwbrx 7 16 8)
          (lis 9 #x933C) (ori 9 9 #x63BA) (cmpw 7 9) (bne fail)
          (li 8 #x414) (lwbrx 7 16 8)
          (lis 9 #x0002) (ori 9 9 #x0180) (cmpw 7 9) (bne fail)
          ;; Verify VI_TFBL, VI_DCR, EFB pixel, non-zero XFB pixel (saved + live)
          (lwz 7 #x00 11) (lis 9 #x0010) (cmpw 7 9) (bne fail)
          (lwz 7 #x04 11) (cmpwi 7 #x0005) (bne fail)
          (lwz 7 #x08 11) (lis 9 #xFF20) (ori 9 9 #x80E0) (cmpw 7 9) (bne fail)
          (lwz 7 #x0C 11) (lis 9 #x6FB8) (ori 9 9 #x6F4F) (cmpw 7 9) (bne fail)
          (lwz 7 0 12) (cmpwi 7 0) (beq fail)
          (lis 9 #x6FB8) (ori 9 9 #x6F4F) (cmpw 7 9) (bne fail)
          ;; Verify IPC ACK status
          (li 8 #x08) (lwbrx 7 5 8)
          (lis 9 #xA5A5) (ori 9 9 #x0245)
          (cmpw 7 9) (bne fail)
          (lis 9 #x600D) (ori 9 9 #x0245)
          (stw 9 #x0C 5)
          (b spin)
          fail
          (lis 9 #xDEAD) (ori 9 9 #x0245)
          (stw 9 #x0C 5)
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
    ;; Run live dual-CPU execution with generous budget: Boot0 -> Stage-1 full suite -> Broadway VI/GX/XFB -> IPC.
    (starlet-step-dual 12288 4)
    (format t "coldboot: boot0 ~8,'0X act ~D w0 ~8,'0X rst-pre ~8,'0X held ~D pc-held ~8,'0X was-reset ~D rst-post ~8,'0X~%"
            boot0-pre boot0-act-pre boot0-w0 rst-pre held-pre pc-held was-reset (mem1-read32-le #x0000501C))
    (format t "handoff: seed ~8,'0X ok ~D boot0 ~8,'0X act ~D vec18 ~8,'0X ahb ~8,'0X->~8,'0X~%"
            (mem1-read32-le #x00005000)
            (mem1-read32-le #x00005008)
            (mem1-read32-le #x0000500C)
            (starlet-boot0-active-p)
            (mem1-read32-le #x00005010)
            (mem1-read32-le #x00005014)
            (mem1-read32-le #x00005018))
    (format t "mem2-io: w0 ~8,'0X w127 ~8,'0X addr ~8,'0X int ~8,'0X irq ~8,'0X otp ~8,'0X ~8,'0X ehci ~8,'0X ohci0 ~8,'0X ohci1 ~8,'0X sdhc1 ~8,'0X~%"
            (sys.gc::gc-read32 #x10010000)
            (sys.gc::gc-read32 #x100101FC)
            (mem1-read32-le #x10010428)
            (mem1-read32-le #x10010420)
            (mem1-read32-le #x10010424)
            (mem1-read32-le #x10010400)
            (mem1-read32-le #x10010404)
            (mem1-read32-le #x10010408)
            (mem1-read32-le #x10010410)
            (mem1-read32-le #x10010418)
            (mem1-read32-le #x10010434))
    (format t "sec-sram: seep ~4,'0X ~4,'0X bank0 ~8,'0X bank1 ~8,'0X~%"
            (mem1-read32-le #x00005020)
            (mem1-read32-le #x00005024)
            (mem1-read32-le #x00005028)
            (mem1-read32-le #x0000502C))
    (format t "crypto: aes-ct ~8,'0X ~8,'0X aes-pt ~8,'0X ~8,'0X aes-irq ~8,'0X sha ~8,'0X ~8,'0X src ~8,'0X sha-irq ~8,'0X~%"
            (sys.gc::gc-read32 #x00020020)
            (sys.gc::gc-read32 #x0002003C)
            (sys.gc::gc-read32 #x00020040)
            (sys.gc::gc-read32 #x0002005C)
            (mem1-read32-le #x00020424)
            (mem1-read32-le #x00020400)
            (mem1-read32-le #x00020410)
            (mem1-read32-le #x00020414)
            (mem1-read32-le #x00020418))
    (format t "gx-vi-xfb: tfbl ~8,'0X dcr ~8,'0X xfb-addr ~8,'0X efb ~8,'0X xfb ~8,'0X~%"
            (sys.gc::gc-read32 #x00005100)
            (sys.gc::gc-read32 #x00005104)
            (sys.gc::vi-xfb-address 0)
            (sys.gc::gc-read32 #x00005108)
            (sys.gc::gc-read32 #x0000510C))
    (format t "ipc: ack ~8,'0X irq ~8,'0X done ~D verify ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
            (mem1-read32-le #x00004000)
            (mem1-read32-le #x00004008)
            (mem1-read32-le #x00004004)
            (sys.gc::gc-read32 #x0000400C)
            (sys.gc::hw-read32 #x038)
            (sys.gc::hw-read32 #x030))
    (format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
            *starlet-unmapped*
            sys.gc::*gc-unmapped*
            sys.gc::*io-unknown-count*)))
