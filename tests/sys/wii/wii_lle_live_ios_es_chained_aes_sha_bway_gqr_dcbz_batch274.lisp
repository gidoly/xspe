;;;; wii_lle_live_ios_es_chained_aes_sha_bway_gqr_dcbz_batch274.lisp - Wii LLE Batch 274:
;;;; Live Dual-CPU Starlet Mini-IOS /dev/es (fd=3) Chained 2-Block AES-128-CBC +
;;;; 2-Block Raw HW SHA-1 + Broadway GQR3 (u16) / GQR4 (s8) Quantized Paired-Singles
;;;; + dcbz 32B Cache-Line Zero + 3-Round Live IPC Verify.
;;;;
;;;;   Final slice before Grand Milestone Batch 275:
;;;;     - Round 1: IOS_OPEN (cmd=1, tag="/dev/es" 45530001h) @ 00006000h
;;;;                -> Starlet assigns fd=3, sets result=3, replies 00006000h via Y1.
;;;;     - Round 2: IOS_IOCTL (cmd=6, fd=3, ioctl=0Ch ES_SignEncrypt,
;;;;                in=00006200h, in_len=128, out=00006400h, out_len=128) @ 00006040h
;;;;                -> Starlet loads OTP title key (slots 24..27) and non-zero IV
;;;;                   (00010203h..0C0D0E0Fh), encrypts Broadway's 128B GQR/PS buffer
;;;;                   (8 AES blocks, ctrl=D0000007h) into scratch 00006300h, reloads
;;;;                   key + IV, decrypts back into 00006400h (ctrl=D8000007h), computes
;;;;                   2-block raw HW SHA-1 (ctrl=C0000001h) over 00006400h, stores H0
;;;;                   in MEM1[4020h] and H0..H4 in MEM1[5030h..5040h], W1C clears
;;;;                   AES/SHA IRQs, sets result=128, replies 00006040h.
;;;;     - Round 3: IOS_CLOSE (cmd=2, fd=3) @ 00006080h
;;;;                -> Starlet closes fd=3, clears fd_open=0, sets result=0, replies 00006080h.
;;;;   Broadway PPC32:
;;;;     - Executes dcbz + sync on a 32-byte MEM1 line (00005200h) pre-filled with
;;;;       DEADBEEFh and verifies all 8 words are zeroed.
;;;;     - Uses GQR3 (u16, scale=1) and GQR4 (s8, scale=0) psq_l/psq_st to generate
;;;;       quantized paired-single float32 values into MEM1[6200h..627Ch], sends them
;;;;       through Starlet's /dev/es AES-128-CBC encrypt->decrypt->SHA-1 round-trip,
;;;;       verifies all 32 words match, ciphertext differs from plaintext, SHA-1 H0
;;;;       matches FF17F9FBh, and stamps verify = 600D0274h into MEM1[4010h].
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

;;; Shared MEM1 layout (Broadway EA = PA | 80000000h):
;;;   00004000h: IPC mailbox & crypto summary
;;;     +00h: reply_ptr      (LE, #x500)
;;;     +04h: ipc_done       (LE, #x500)
;;;     +08h: round_count    (LE, #x500)
;;;     +10h: verify         (BE, 600D0274h pass / DEAD0274h fail)
;;;     +20h: sha1_h0        (LE, Starlet HW SHA-1 H0 of 128B decrypted buffer)
;;;   00005000h: Starlet telemetry block (LE)
;;;     +00h: ios_boot       (B0070274h)     +24h: enc_aes_irq
;;;     +04h: rst_post       (FFFFFFFFh)     +28h: dec_aes_irq
;;;     +08h: ahbprot_pre    (00000000h)     +2Ch: sha_irq
;;;     +0Ch: ahbprot_post   (FFFFFFFFh)     +30h..+40h: sha1_h0..h4
;;;     +10h: open_count
;;;     +14h: ioctl_count
;;;     +18h: close_count
;;;     +1Ch: fd_open
;;;     +20h: last_cmd
;;;   00005200h..0000521Ch: Broadway dcbz 32B scratch line (pre-filled DEADBEEFh)
;;;   00005300h: Broadway GQR3/GQR4 input & raw store readback buffer (BE)
;;;     +00h: q3_u16_in = (100, 400) = 00640190h
;;;     +04h: q4_s8_in  = (-10, 42)  = F62A0000h
;;;     +10h: q3_raw    = 00640190h
;;;     +18h: q4_raw    = F62Ah
;;;   00006000h: Round 1 IOS_OPEN struct (LE)
;;;   00006040h: Round 2 IOS_IOCTL struct (LE)
;;;   00006080h: Round 3 IOS_CLOSE struct (LE)
;;;   00006200h..0000627Ch: Broadway 128B GQR/PS plaintext buffer (BE words)
;;;   00006300h..0000637Ch: Starlet 128B AES-128-CBC ciphertext scratch
;;;   00006400h..0000647Ch: Starlet 128B AES-128-CBC decrypted output buffer

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear MEM1 mailbox (4000h), telemetry (5000h), dcbz (5200h), GQR (5300h), IPC/buffers (6000h..64FFh).
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00005200 (ash i 2)) #xDEADBEEF))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00005300 (ash i 2)) 0))
(dotimes (i 320)
  (sys.gc::gc-write32 (+ #x00006000 (ash i 2)) 0))

;; Seed quantized integer inputs for GQR3 (u16, scale=1) and GQR4 (s8, scale=0).
(write-ppc-words #x00005300
                 '(#x00640190   ; q3_u16_in = (100, 400)
                   #xF62A0000)) ; q4_s8_in  = (-10, 42)

;; Program AES-128 title key into OTP slots 24..27.
(let ((slot 24))
  (dolist (k '(#x10203040 #x50607080 #x90A0B0C0 #xD0E0F001))
    (starlet-set-otp-word slot k)
    (setq slot (+ slot 1))))

;; Scrub AES/SHA hardware state so Starlet must execute live OTP key load, encrypt, decrypt, and hash.
(dotimes (i 4)
  (sys.gc::hw-write32 #x2000C 0)
  (sys.gc::hw-write32 #x20010 0))
(dotimes (i 16)
  (setf (aref sys.gc::*hw-aes-cur-iv* i) 0))
(dotimes (i 5)
  (sys.gc::hw-write32 (+ #x30008 (ash i 2)) 0))

;; Clear pending Starlet/PI IRQs, lock HW_AHBPROT = 0, and hold Broadway in reset.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)
(sys.gc::hw-write32 #x064 #x00000000)

;; 1. Install Starlet SRAM vector table (000h..01Ch).
(starlet-sram-write32 #x000 #xEA0000FE) ; Reset -> main (400h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UND   -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; SVC   -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; DABT  -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; rsvd  -> B .
(starlet-sram-write32 #x018 #xEA000018) ; IRQ   -> irq  (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ   -> B .

;; 2. Install Starlet mini-IOS /dev/es IRQ handler @ SRAM 080h..32Fh:
;;    Handles cmd=1 (IOS_OPEN "/dev/es" -> fd=3),
;;            cmd=6 (IOS_IOCTL 0Ch: AES-128-CBC encrypt -> decrypt -> 2-blk raw SHA-1),
;;            cmd=2 (IOS_CLOSE fd=3).
(let ((irq-words
       '(#xE59FA25C #xE59F725C #xE59A8000 #xE5981000 #xE5871020 #xE3510001 #x0A000004 #xE3510006
         #x0A00000F #xE3510002 #x0A000078 #xEA000084 #xE598200C #xE59F3230 #xE1520003 #x1A000080
         #xE3A02003 #xE5882008 #xE5882004 #xE3A02001 #xE587201C #xE5972010 #xE2822001 #xE5872010
         #xEA000079 #xE597201C #xE3520001 #x1A000074 #xE5982008 #xE3520003 #x1A000071 #xE598200C
         #xE352000C #x1A00006E #xE5985010 #xE5986014 #xE3560080 #x1A00006A #xE5989018 #xE3A0200C
         #xE58A2038 #xE58A2030 #xE59FB1C0 #xE3A02018 #xE3821102 #xE58A11EC #xE59A11F0 #xE58B100C
         #xE2822001 #xE352001C #xBAFFFFF8 #xE59F11A0 #xE58B1010 #xE59F119C #xE58B1010 #xE59F1198
         #xE58B1010 #xE59F1194 #xE58B1010 #xE59F4190 #xE58B5004 #xE58B4008 #xE59F1188 #xE58B1000
         #xE59A1038 #xE5871024 #xE3A01004 #xE58A1038 #xE58A1030 #xE3A02018 #xE3821102 #xE58A11EC
         #xE59A11F0 #xE58B100C #xE2822001 #xE352001C #xBAFFFFF8 #xE59F1138 #xE58B1010 #xE59F1134
         #xE58B1010 #xE59F1130 #xE58B1010 #xE59F112C #xE58B1010 #xE58B4004 #xE58B9008 #xE59F1128
         #xE58B1000 #xE59A1038 #xE5871028 #xE3A01004 #xE58A1038 #xE58A1030 #xE59FC110 #xE59F1110
         #xE58C1008 #xE59F110C #xE58C100C #xE59F1108 #xE58C1010 #xE59F1104 #xE58C1014 #xE59F1100
         #xE58C1018 #xE58C9004 #xE59F10F8 #xE58C1000 #xE59A1038 #xE587102C #xE3A01008 #xE58A1038
         #xE58A1030 #xE59F40E0 #xE59C1008 #xE5841000 #xE59C1008 #xE5871030 #xE59C100C #xE5871034
         #xE59C1010 #xE5871038 #xE59C1014 #xE587103C #xE59C1018 #xE5871040 #xE3A02080 #xE5882004
         #xE5972014 #xE2822001 #xE5872014 #xEA00000E #xE597201C #xE3520001 #x1A000009 #xE5982008
         #xE3520003 #x1A000006 #xE3A02000 #xE587201C #xE5882004 #xE5972018 #xE2822001 #xE5872018
         #xEA000001 #xE3E02000 #xE5882004 #xE58A8008 #xE3A04015 #xE58A400C #xE3A04101 #xE58A4038
         #xE25EF004 #x0D800000 #x00005000 #x45530001 #x0D020000 #x00010203 #x04050607 #x08090A0B
         #x0C0D0E0F #x00006300 #xD0000007 #xD8000007 #x0D030000 #x67452301 #xEFCDAB89 #x98BADCFE
         #x10325476 #xC3D2E1F0 #xC0000001 #x00004020))
      (off #x080))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Starlet main @ SRAM 400h..45Fh:
;;    Write ios_boot (B0070274h), enable IPC IRQ, unmask CPSR (0x53),
;;    release Broadway via HW_RESETS BEFORE unlocking HW_AHBPROT, enter WFI loop.
(let ((main-words
       '(#xE59FA04C #xE59F704C #xE59F104C #xE5871000 #xE3A02010 #xE58A200C #xE3A02101 #xE58A203C
         #xE321F053 #xE59A2194 #xE3822020 #xE58A2194 #xE5872004 #xE59A3064 #xE5873008 #xE3E02000
         #xE58A2064 #xE59A3064 #xE587300C #xEE070F90 #xEAFFFFFD #x0D800000 #x00005000 #xB0070274))
      (off #x400))
  (dolist (w main-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 4. Broadway real-mode external interrupt handler @ physical 00000500h (MSR[DR]=0).
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG = reply struct PA
    (lis 12 #x0000) (ori 12 12 #x4000)   ; physical PA 00004000h (MSR[DR]=0)
    (li 8 #x00) (stwbrx 11 12 8)         ; mailbox.reply_ptr = reply_ptr (LE)
    (li 8 #x08) (lwbrx 9 12 8)           ; mailbox.round_count++
    (addi 9 9 1)
    (stwbrx 9 12 8)
    (li 9 1)
    (li 8 #x04) (stwbrx 9 12 8)          ; mailbox.ipc_done = 1 (LE)
    (li 9 #x14)
    (stw 9 #x04 10)                      ; HW_IPC_PPCCTRL = IY1|Y1 (ack Y1)
    (lis 9 #x4000)
    (stw 9 #x30 10)                      ; W1C HW_PPCIRQFLAG.IPC
    (lis 10 #x0C00) (ori 10 10 #x3000)
    (li 9 #x4000)
    (stw 9 0 10)                         ; W1C PI_INTSR (+int-acr+)
    (rfi))
  #x500))

;; 5. Broadway main at physical 00010000h (EA 80010000h).
;;    Long-lived regs (survive #x500 clobbering r8..r12):
;;      r14=telem(80005000h), r15=mb(80004000h), r16=gqr_buf(80005300h),
;;      r17=in_buf(80006200h), r18=ct_buf(80006300h), r19=out_buf(80006400h),
;;      r20=ipc_base(80006000h), r21=dcbz_buf(80005200h).
(write-ppc-words
 #x00010000
 (sys.gc::ppu-assemble
  '(;; Enable MSR.FP (0x2000) and MSR.EE (0x8000)
    (mfmsr 4) (ori 4 4 #xA000) (mtmsr 4)
    ;; Enable HID2.LSQE (0x80000000) | HID2.PSE (0x20000000) = 0xA0000000
    (lis 4 #xA000) (mtspr 920 4)
    ;; Configure GQR0 (SPR 912) = 0 (float32),
    ;; GQR3 (SPR 915) = 01050105h (u16, scale=1 -> load / 2.0, store * 2.0),
    ;; GQR4 (SPR 916) = 00060006h (s8, scale=0)
    (li 4 0) (mtspr 912 4)
    (lis 4 #x0105) (ori 4 4 #x0105) (mtspr 915 4)
    (lis 4 #x0006) (ori 4 4 #x0006) (mtspr 916 4)
    ;; Base pointers
    (lis 14 #x8000) (ori 14 14 #x5000)
    (lis 15 #x8000) (ori 15 15 #x4000)
    (lis 16 #x8000) (ori 16 16 #x5300)
    (lis 17 #x8000) (ori 17 17 #x6200)
    (lis 18 #x8000) (ori 18 18 #x6300)
    (lis 19 #x8000) (ori 19 19 #x6400)
    (lis 20 #x8000) (ori 20 20 #x6000)
    (lis 21 #x8000) (ori 21 21 #x5200)

    ;; === dcbz 32-byte cache-line zero at 80005200h (pre-filled DEADBEEFh) ===
    (dcbz 0 21)
    (sync)
    (lwz 7 #x00 21) (cmpwi 7 0) (bne fail)
    (lwz 7 #x04 21) (cmpwi 7 0) (bne fail)
    (lwz 7 #x08 21) (cmpwi 7 0) (bne fail)
    (lwz 7 #x0C 21) (cmpwi 7 0) (bne fail)
    (lwz 7 #x10 21) (cmpwi 7 0) (bne fail)
    (lwz 7 #x14 21) (cmpwi 7 0) (bne fail)
    (lwz 7 #x18 21) (cmpwi 7 0) (bne fail)
    (lwz 7 #x1C 21) (cmpwi 7 0) (bne fail)

    ;; === GQR3 (u16, scale=1) & GQR4 (s8, scale=0) -> 128B plaintext buffer ===
    ;; GQR3: load (100, 400) -> (50.0f, 200.0f) = (42480000h, 43480000h), store raw -> 00640190h
    (psq_l 1 #x00 16 0 3)
    (psq_st 1 #x00 17 0 0)
    (psq_st 1 #x10 16 0 3)
    ;; GQR4: load (-10, 42) -> (-10.0f, 42.0f) = (C1200000h, 42280000h), store raw -> F62Ah
    (psq_l 2 #x04 16 0 4)
    (psq_st 2 #x08 17 0 0)
    (psq_st 2 #x18 16 0 4)
    ;; Fill words 4..31 (offset 10h..7Ch) with (word0 ^ word2) + word_idx (83680004h..8368001Fh)
    (lwz 4 #x00 17)
    (lwz 5 #x08 17)
    (xor 6 4 5)
    (addi 6 6 4)
    (li 8 #x10)
    fill_loop
    (stwx 6 17 8)
    (addi 6 6 1)
    (addi 8 8 4)
    (cmpwi 8 128) (blt fill_loop)

    ;; Clear PI_INTSR, enable +int-acr+ (0x4000), enable HW_PPCIRQMASK.IPC
    (lis 3 #xCC00) (ori 3 3 #x3000)
    (li 4 -1) (stw 4 0 3)
    (li 4 #x4000) (stw 4 4 3)
    (lis 3 #xCD00)
    (lis 4 #x4000) (stw 4 #x34 3)

    ;; === Round 1: IOS_OPEN (cmd=1, tag="/dev/es" 45530001h) @ 00006000h ===
    (li 6 1) (li 8 #x00) (stwbrx 6 20 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 20 8)
    (li 6 0) (li 8 #x08) (stwbrx 6 20 8)
    (lis 6 #x4553) (ori 6 6 #x0001)
    (li 8 #x0C) (stwbrx 6 20 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
    (lis 6 #x0000) (ori 6 6 #x6000) (stw 6 0 3)
    (li 6 #x11) (stw 6 4 3)
    wait_r1
    (li 8 #x04) (lwbrx 7 15 8)
    (cmpwi 7 0) (beq wait_r1)
    (lis 3 #xCD00)
    (li 8 #x00) (lwbrx 7 15 8)
    (lis 9 #x0000) (ori 9 9 #x6000) (cmpw 7 9) (bne fail)
    (li 8 #x04) (lwbrx 7 20 8) (cmpwi 7 3) (bne fail)
    (li 8 #x08) (lwbrx 7 20 8) (cmpwi 7 3) (bne fail)

    ;; === Round 2: IOS_IOCTL (cmd=6, fd=3, ioctl=0Ch, in=6200h, out=6400h, len=128) @ 00006040h ===
    (addi 22 20 #x40)
    (li 6 6) (li 8 #x00) (stwbrx 6 22 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 22 8)
    (li 6 3) (li 8 #x08) (stwbrx 6 22 8)
    (li 6 #x0C) (li 8 #x0C) (stwbrx 6 22 8)
    (lis 6 #x0000) (ori 6 6 #x6200) (li 8 #x10) (stwbrx 6 22 8)
    (li 6 128) (li 8 #x14) (stwbrx 6 22 8)
    (lis 6 #x0000) (ori 6 6 #x6400) (li 8 #x18) (stwbrx 6 22 8)
    (li 6 128) (li 8 #x1C) (stwbrx 6 22 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
    (lis 6 #x0000) (ori 6 6 #x6040) (stw 6 0 3)
    (li 6 #x11) (stw 6 4 3)
    wait_r2
    (li 8 #x04) (lwbrx 7 15 8)
    (cmpwi 7 0) (beq wait_r2)
    (lis 3 #xCD00)
    (li 8 #x00) (lwbrx 7 15 8)
    (lis 9 #x0000) (ori 9 9 #x6040) (cmpw 7 9) (bne fail)
    (li 8 #x04) (lwbrx 7 22 8) (cmpwi 7 128) (bne fail)

    ;; === Round 3: IOS_CLOSE (cmd=2, fd=3) @ 00006080h ===
    (addi 22 20 #x80)
    (li 6 2) (li 8 #x00) (stwbrx 6 22 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 22 8)
    (li 6 3) (li 8 #x08) (stwbrx 6 22 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
    (lis 6 #x0000) (ori 6 6 #x6080) (stw 6 0 3)
    (li 6 #x11) (stw 6 4 3)
    wait_r3
    (li 8 #x04) (lwbrx 7 15 8)
    (cmpwi 7 0) (beq wait_r3)
    (li 8 #x00) (lwbrx 7 15 8)
    (lis 9 #x0000) (ori 9 9 #x6080) (cmpw 7 9) (bne fail)
    (li 8 #x04) (lwbrx 7 22 8) (cmpwi 7 0) (bne fail)

    ;; === Verify ciphertext != plaintext, all 32 words match, SHA-1 H0, and GQR raw stores ===
    (lwz 4 #x00 17) (lwz 5 #x00 18) (cmpw 4 5) (beq fail)
    (lwz 4 #x40 17) (lwz 5 #x40 18) (cmpw 4 5) (beq fail)
    (li 8 0)
    cmp_loop
    (lwzx 4 17 8)
    (lwzx 5 19 8)
    (cmpw 4 5) (bne fail)
    (addi 8 8 4)
    (cmpwi 8 128) (blt cmp_loop)

    (li 8 #x20) (lwbrx 7 15 8)
    (lis 9 #xFF17) (ori 9 9 #xF9FB) (cmpw 7 9) (bne fail)
    (lwz 7 #x10 16) (lis 9 #x0064) (ori 9 9 #x0190) (cmpw 7 9) (bne fail)
    (lhz 7 #x18 16) (li 9 0) (ori 9 9 #xF62A) (cmpw 7 9) (bne fail)

    ;; Stamp pass verify = 600D0274h (BE) into MEM1[4010h]
    (lis 9 #x600D) (ori 9 9 #x0274)
    (stw 9 #x10 15)
    (b spin)
    fail
    (lis 9 #xDEAD) (ori 9 9 #x0274)
    (stw 9 #x10 15)
    spin
    (b spin))
  #x80010000))

;; 6. Run live dual-CPU execution.
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 49152 4)

(format t "ios-boot: marker ~8,'0X rst ~8,'0X ahb ~8,'0X->~8,'0X~%"
        (mem1-read32-le #x00005000)
        (mem1-read32-le #x00005004)
        (mem1-read32-le #x00005008)
        (mem1-read32-le #x0000500C))
(format t "dcbz: ~8,'0X:~8,'0X:~8,'0X:~8,'0X:~8,'0X:~8,'0X:~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005200)
        (sys.gc::gc-read32 #x00005204)
        (sys.gc::gc-read32 #x00005208)
        (sys.gc::gc-read32 #x0000520C)
        (sys.gc::gc-read32 #x00005210)
        (sys.gc::gc-read32 #x00005214)
        (sys.gc::gc-read32 #x00005218)
        (sys.gc::gc-read32 #x0000521C))
(format t "bway-gqr: u16 ~8,'0X:~8,'0X raw ~8,'0X s8 ~8,'0X:~8,'0X raw ~2,'0X~2,'0X tail ~8,'0X~%"
        (sys.gc::gc-read32 #x00006200)
        (sys.gc::gc-read32 #x00006204)
        (sys.gc::gc-read32 #x00005310)
        (sys.gc::gc-read32 #x00006208)
        (sys.gc::gc-read32 #x0000620C)
        (sys.gc::gc-read8 #x00005318)
        (sys.gc::gc-read8 #x00005319)
        (sys.gc::gc-read32 #x0000627C))
(format t "round1-open: cmd ~D tag ~8,'0X fd ~D result ~D reply ~8,'0X~%"
        (mem1-read32-le #x00006000)
        (mem1-read32-le #x0000600C)
        (mem1-read32-le #x00006008)
        (mem1-read32-le #x00006004)
        #x00006000)
(format t "round2-ioctl: cmd ~D fd ~D ioctl ~2,'0X len ~D result ~D irq ~8,'0X/~8,'0X/~8,'0X ct-diff ~D/~D match ~D~%"
        (mem1-read32-le #x00006040)
        (mem1-read32-le #x00006048)
        (mem1-read32-le #x0000604C)
        (mem1-read32-le #x00006054)
        (mem1-read32-le #x00006044)
        (mem1-read32-le #x00005024)
        (mem1-read32-le #x00005028)
        (mem1-read32-le #x0000502C)
        (if (/= (sys.gc::gc-read32 #x00006300) (sys.gc::gc-read32 #x00006200)) 1 0)
        (if (/= (sys.gc::gc-read32 #x00006340) (sys.gc::gc-read32 #x00006240)) 1 0)
        (let ((ok 1))
          (dotimes (i 32)
            (when (/= (sys.gc::gc-read32 (+ #x00006400 (ash i 2)))
                      (sys.gc::gc-read32 (+ #x00006200 (ash i 2))))
              (setq ok 0)))
          ok))
(format t "round2-sha1: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X mbox ~8,'0X~%"
        (mem1-read32-le #x00005030)
        (mem1-read32-le #x00005034)
        (mem1-read32-le #x00005038)
        (mem1-read32-le #x0000503C)
        (mem1-read32-le #x00005040)
        (mem1-read32-le #x00004020))
(format t "round3-close: cmd ~D fd ~D result ~D reply ~8,'0X fd-open ~D~%"
        (mem1-read32-le #x00006080)
        (mem1-read32-le #x00006088)
        (mem1-read32-le #x00006084)
        #x00006080
        (mem1-read32-le #x0000501C))
(format t "ipc-summary: rounds ~D open ~D ioctl ~D close ~D last ~D verify ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
        (mem1-read32-le #x00004008)
        (mem1-read32-le #x00005010)
        (mem1-read32-le #x00005014)
        (mem1-read32-le #x00005018)
        (mem1-read32-le #x00005020)
        (sys.gc::gc-read32 #x00004010)
        (sys.gc::hw-read32 #x038)
        (sys.gc::hw-read32 #x030))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
