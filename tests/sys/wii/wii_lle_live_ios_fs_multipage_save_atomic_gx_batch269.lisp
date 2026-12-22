;;;; wii_lle_live_ios_fs_multipage_save_atomic_gx_batch269.lisp - Wii LLE Batch 269:
;;;; Live Dual-CPU Starlet Mini-IOS /dev/fs Multi-Page (128B, NAND Page 4 + Page 5)
;;;; Encrypted Save Update (2-Block Chained AES-128-CBC + 2-Block Raw HW SHA-1)
;;;; + Broadway lwarx/stwcx. Atomic Save-Generation Commit + GX/VI Display.
;;;;
;;;;   Final slice before Grand Milestone Batch 270:
;;;;     - Round 1: IOS_OPEN (cmd=1, tag="/dev/fs" 46530001h) @ 00006000h
;;;;                -> Starlet assigns fd=4, sets result=4, replies 00006000h via Y1.
;;;;     - Round 2: IOS_WRITE (cmd=4, fd=4, buf=00006200h, len=128) @ 00006040h
;;;;                -> Broadway writes 128-byte "SAV2" save payload (2x 64B blocks)
;;;;                   into MEM1[6200h..627Ch].
;;;;                -> Starlet loads OTP title key (slots 24..27), encrypts all 128B
;;;;                   (8 AES blocks, ctrl=D0000007h) via HW AES-128-CBC (0D020000h)
;;;;                   into scratch 00006300h, programs NAND page 4 (first 64B) AND
;;;;                   NAND page 5 (second 64B) via Hollywood NAND (0D010000h, cmd=80h),
;;;;                   computes 2-block raw HW SHA-1 (ctrl=C0000001h) over the 128B
;;;;                   plaintext (H0_write), W1C clears AES/NAND/SHA IRQs, sets
;;;;                   result=128, replies 00006040h.
;;;;     - Round 3: IOS_READ (cmd=3, fd=4, buf=00006400h, len=128) @ 00006080h
;;;;                -> Starlet DMAs NAND page 4 (-> 00006380h) AND NAND page 5
;;;;                   (-> 000063C0h), reloads OTP title key, decrypts all 128B
;;;;                   (ctrl=D8000007h) via HW AES-128-CBC directly into MEM1[6400h],
;;;;                   computes 2-block raw HW SHA-1 (ctrl=C0000001h) over the 128B
;;;;                   decrypted readback (H0_read), W1C clears NAND/AES/SHA IRQs,
;;;;                   sets result=128, replies 00006080h.
;;;;     - Round 4: IOS_CLOSE (cmd=2, fd=4) @ 000060C0h
;;;;                -> Starlet closes fd=4, clears fd_open=0, sets result=0, replies 000060C0h.
;;;;   Broadway verifies all 4 IPC rounds, confirms ciphertext differs from plaintext,
;;;;   verifies all 32 words MEM1[6400h..647Ch] == MEM1[6200h..627Ch] and H0_read == H0_write,
;;;;   performs a lwarx/stwcx. atomic save-generation bump (0 -> 1, plus unreserved stwcx.
;;;;   fail check), configures VI, draws a live GX colored triangle, copies EFB->XFB
;;;;   (MEM1 00100000h), emits PE_TOKEN (0269h) and PE_FINISH, verifies non-zero XFB pixels,
;;;;   and stamps verify = 600D0269h into MEM1[4010h].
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

;;; Shared MEM1 layout (Broadway EA = PA | 80000000h):
;;;   00004000h: IPC mailbox & Broadway atomic save-generation results
;;;     +00h: reply_ptr      (LE, #x500)
;;;     +04h: ipc_done       (LE, #x500)
;;;     +08h: round_count    (LE, #x500)
;;;     +10h: verify         (BE, 600D0269h pass / DEAD0269h fail)
;;;     +20h: sha1_h0_write  (LE, Starlet HW SHA-1 H0 of 128B plaintext)
;;;     +24h: sha1_h0_read   (LE, Starlet HW SHA-1 H0 of 128B readback)
;;;     +30h: save_gen       (BE, seeded 0 -> lwarx/addi 1/stwcx. -> 1)
;;;     +34h: save_gen_cr1   (BE, mfcr after succeeding stwcx. = 20000000h)
;;;     +38h: save_gen_cr2   (BE, mfcr after unreserved stwcx. = 00000000h)
;;;   00005000h: Starlet telemetry block (LE)
;;;     +00h: ios_boot       (B0070269h)     +28h: wr_aes_irq
;;;     +04h: rst_post       (FFFFFFFFh)     +2Ch: wr_nand_irq
;;;     +08h: ahbprot_pre    (00000000h)     +30h: wr_sha_irq
;;;     +0Ch: ahbprot_post   (FFFFFFFFh)     +34h: rd_nand_irq
;;;     +10h: open_count                     +38h: rd_aes_irq
;;;     +14h: write_count                    +3Ch: rd_sha_irq
;;;     +18h: read_count                     +40h..+50h: wr_sha1_h0..h4
;;;     +1Ch: close_count                    +54h..+64h: rd_sha1_h0..h4
;;;     +20h: fd_open
;;;     +24h: last_cmd
;;;   00005100h: Broadway GX / PE / VI readback buffer (BE)
;;;     +00h: VI_TFBL        (00100000h)     +14h: EFB pixel (5,5) (FF2080E0h)
;;;     +04h: VI_DCR         (00000005h)     +18h: XFB YUYV @100000 (6FB86F4Fh)
;;;     +08h: PE_SR (pre)    (0000000Fh)     +1Ch: CP_SR          (0000000Ch)
;;;     +0Ch: PE_TOKEN       (00000269h)     +20h: PI_INTSR&0600h (00000600h)
;;;     +10h: PE_SR (W1C)    (00000003h)
;;;   00006000h: Round 1 IOS_OPEN struct (LE)
;;;   00006040h: Round 2 IOS_WRITE struct (LE)
;;;   00006080h: Round 3 IOS_READ struct (LE)
;;;   000060C0h: Round 4 IOS_CLOSE struct (LE)
;;;   00006200h: Broadway 128B plaintext save payload ("SAV2", 32 words)
;;;   00006300h: Starlet encrypt scratch buffer (128B ciphertext -> NAND pages 4+5)
;;;   00006380h: Starlet NAND readback scratch buffer (128B ciphertext <- NAND pages 4+5)
;;;   00006400h: Broadway 128B decrypted readback buffer (32 words)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear MEM1 mailbox (4000h), telemetry (5000h), GX readback (5100h), and IPC/buffers (6000h..64FFh).
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00005100 (ash i 2)) 0))
(dotimes (i 320)
  (sys.gc::gc-write32 (+ #x00006000 (ash i 2)) 0))

;; Program AES-128 title key into OTP slots 24..27 (same slots used by Starlet).
(let ((slot 24))
  (dolist (k '(#x10203040 #x50607080 #x90A0B0C0 #xD0E0F001))
    (starlet-set-otp-word slot k)
    (setq slot (+ slot 1))))

;; Scrub AES/SHA hardware state so Starlet must load OTP key, encrypt, write NAND pages 4+5,
;; read back, decrypt, and hash live.
(dotimes (i 4)
  (sys.gc::hw-write32 #x2000C 0)
  (sys.gc::hw-write32 #x20010 0))
(dotimes (i 16)
  (setf (aref sys.gc::*hw-aes-cur-iv* i) 0))
(dotimes (i 5)
  (sys.gc::hw-write32 (+ #x30008 (ash i 2)) 0))

;; Clear pending Starlet/PI IRQs, lock HW_AHBPROT = 0, and hold Broadway in reset.
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00100000 (ash i 2)) 0))

;; Enable GX CP linked FIFO and PE alpha read mode 2; clear EFB [0..15]x[0..15].
(sys.gc::gc-write16 #x0C000002 #x0011)
(sys.gc::gc-write16 #x0C001008 #x0002)
(dotimes (y 16)
  (dotimes (x 16)
    (sys.gc::gc-write32 (+ #x08000000 (* y 4096) (* x 4)) #x00000000)
    (sys.gc::gc-write32 (+ #x08400000 (* y 4096) (* x 4)) #x00FFFFFF)))

(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)
(sys.gc::hw-write32 #x064 #x00000000)

;; 1. Install Starlet SRAM vector table (000h..01Ch).
(starlet-sram-write32 #x000 #xEA00013E) ; Reset -> main (500h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UND   -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; SVC   -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; DABT  -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; rsvd  -> B .
(starlet-sram-write32 #x018 #xEA000018) ; IRQ   -> irq (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ   -> B .

;; 2. Install Starlet mini-IOS Resource Manager IRQ handler @ SRAM 080h..494h.
;;    Handles cmd=1 (IOS_OPEN "/dev/fs" -> fd=4),
;;            cmd=4 (IOS_WRITE 128B: AES-128-CBC 8-blk encrypt -> NAND pages 4+5 -> 2-blk SHA-1),
;;            cmd=3 (IOS_READ  128B: NAND pages 4+5 -> AES-128-CBC 8-blk decrypt -> 2-blk SHA-1),
;;            cmd=2 (IOS_CLOSE fd=4).
(let ((irq-words
       '(
         #xE59FA3C0 #xE59F73C0 #xE59A8000 #xE5981000
         #xE5871024 #xE3510001 #x0A000006 #xE3510004
         #x0A000011 #xE3510003 #x0A000070 #xE3510002
         #x0A0000CF #xEA0000DB #xE598200C #xE59F338C
         #xE1520003 #x1A0000D7 #xE3A02004 #xE5882008
         #xE5882004 #xE3A02001 #xE5872020 #xE5972010
         #xE2822001 #xE5872010 #xEA0000D0 #xE5972020
         #xE3520001 #x1A0000CB #xE5982008 #xE3520004
         #x1A0000C8 #xE598500C #xE5986010 #xE3560080
         #x1A0000C4 #xE3A0200E #xE58A2038 #xE58A2030
         #xE59FB32C #xE3A02018 #xE3821102 #xE58A11EC
         #xE59A11F0 #xE58B100C #xE2822001 #xE352001C
         #xBAFFFFF8 #xE3A01000 #xE58B1010 #xE58B1010
         #xE58B1010 #xE58B1010 #xE59F92F8 #xE58B5004
         #xE58B9008 #xE59F12F0 #xE58B1000 #xE59A1038
         #xE5871028 #xE3A01004 #xE58A1038 #xE58A1030
         #xE59FC2D8 #xE3A01000 #xE58C1008 #xE3A01004
         #xE58C100C #xE58C9010 #xE59F12C4 #xE58C1000
         #xE59A1038 #xE587102C #xE3A01002 #xE58A1038
         #xE58A1030 #xE3A01005 #xE58C100C #xE2899040
         #xE58C9010 #xE59F1298 #xE58C1000 #xE3A01002
         #xE58A1038 #xE58A1030 #xE59FC288 #xE59F1288
         #xE58C1008 #xE59F1284 #xE58C100C #xE59F1280
         #xE58C1010 #xE59F127C #xE58C1014 #xE59F1278
         #xE58C1018 #xE58C5004 #xE59F1270 #xE58C1000
         #xE59A1038 #xE5871030 #xE3A01008 #xE58A1038
         #xE58A1030 #xE59F4258 #xE59C1008 #xE5841000
         #xE59C1008 #xE5871040 #xE59C100C #xE5871044
         #xE59C1010 #xE5871048 #xE59C1014 #xE587104C
         #xE59C1018 #xE5871050 #xE3A02080 #xE5882004
         #xE5972014 #xE2822001 #xE5872014 #xEA00006F
         #xE5972020 #xE3520001 #x1A00006A #xE5982008
         #xE3520004 #x1A000067 #xE598500C #xE5986010
         #xE3560080 #x1A000063 #xE3A0200E #xE58A2038
         #xE58A2030 #xE59FC1B4 #xE59F91D8 #xE3A01000
         #xE58C1008 #xE3A01004 #xE58C100C #xE58C9010
         #xE59F11C4 #xE58C1000 #xE59A1038 #xE5871034
         #xE3A01002 #xE58A1038 #xE58A1030 #xE3A01005
         #xE58C100C #xE2894040 #xE58C4010 #xE59F1198
         #xE58C1000 #xE3A01002 #xE58A1038 #xE58A1030
         #xE59FB14C #xE3A02018 #xE3821102 #xE58A11EC
         #xE59A11F0 #xE58B100C #xE2822001 #xE352001C
         #xBAFFFFF8 #xE3A01000 #xE58B1010 #xE58B1010
         #xE58B1010 #xE58B1010 #xE58B9004 #xE58B5008
         #xE59F1148 #xE58B1000 #xE59A1038 #xE5871038
         #xE3A01004 #xE58A1038 #xE58A1030 #xE59FC104
         #xE59F1104 #xE58C1008 #xE59F1100 #xE58C100C
         #xE59F10FC #xE58C1010 #xE59F10F8 #xE58C1014
         #xE59F10F4 #xE58C1018 #xE58C5004 #xE59F10EC
         #xE58C1000 #xE59A1038 #xE587103C #xE3A01008
         #xE58A1038 #xE58A1030 #xE59F40E4 #xE59C1008
         #xE5841000 #xE59C1008 #xE5871054 #xE59C100C
         #xE5871058 #xE59C1010 #xE587105C #xE59C1014
         #xE5871060 #xE59C1018 #xE5871064 #xE3A02080
         #xE5882004 #xE5972018 #xE2822001 #xE5872018
         #xEA00000E #xE5972020 #xE3520001 #x1A000009
         #xE5982008 #xE3520004 #x1A000006 #xE3A02000
         #xE5872020 #xE5882004 #xE597201C #xE2822001
         #xE587201C #xEA000001 #xE3E02000 #xE5882004
         #xE58A8008 #xE3A04015 #xE58A400C #xE3A04101
         #xE58A4038 #xE25EF004 #x0D800000 #x00005000
         #x46530001 #x0D020000 #x00006300 #xD0000007
         #x0D010000 #xC8800040 #x0D030000 #x67452301
         #xEFCDAB89 #x98BADCFE #x10325476 #xC3D2E1F0
         #xC0000001 #x00004020 #x00006380 #xD0300040
         #xD8000007 #x00004024))
      (off #x080))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Starlet main @ SRAM 500h..55Ch:
;;    Write ios_boot marker (B0070269h), enable IPC IRQ, unmask CPSR (0x53),
;;    release Broadway via HW_RESETS BEFORE unlocking HW_AHBPROT, then enter WFI loop.
(let ((main-words
       '(
         #xE59FA04C #xE59F704C #xE59F104C #xE5871000
         #xE3A02010 #xE58A200C #xE3A02101 #xE58A203C
         #xE321F053 #xE59A2194 #xE3822020 #xE58A2194
         #xE5872004 #xE59A3064 #xE5873008 #xE3E02000
         #xE58A2064 #xE59A3064 #xE587300C #xEE070F90
         #xEAFFFFFD #x0D800000 #x00005000 #xB0070269))
      (off #x500))
  (dolist (w main-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 4. Broadway external interrupt handler at physical 00000500h (real mode, MSR[DR]=0).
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
(let ((prog
       (append
        '(;; Enable MSR.EE (0x8000)
          (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4)
          ;; Clear PI_INTSR, enable +int-acr+ (0x4000), enable HW_PPCIRQMASK.IPC
          (lis 3 #xCC00) (ori 3 3 #x3000)
          (li 4 -1) (stw 4 0 3)
          (li 4 #x4000) (stw 4 4 3)
          (lis 3 #xCD00)
          (lis 4 #x4000) (stw 4 #x34 3)

          ;; === Round 1: IOS_OPEN (cmd=1, tag="/dev/fs" 46530001h) @ 00006000h ===
          (lis 15 #x8000) (ori 15 15 #x6000)
          (li 6 1) (li 8 #x00) (stwbrx 6 15 8) ; cmd = 1
          (li 6 0) (li 8 #x04) (stwbrx 6 15 8) ; result = 0
          (li 6 0) (li 8 #x08) (stwbrx 6 15 8) ; fd = 0
          (lis 6 #x4653) (ori 6 6 #x0001)
          (li 8 #x0C) (stwbrx 6 15 8)          ; arg0 = "/dev/fs" tag
          (lis 5 #x8000) (ori 5 5 #x4000)
          (li 6 0) (li 8 #x04) (stwbrx 6 5 8)  ; ipc_done = 0
          (lis 6 #x0000) (ori 6 6 #x6000)
          (stw 6 0 3)                          ; HW_IPC_PPCMSG = 00006000h
          (li 6 #x11) (stw 6 4 3)              ; HW_IPC_PPCCTRL = IY1|X1
          wait_r1
          (li 8 #x04) (lwbrx 7 5 8)
          (cmpwi 7 0) (beq wait_r1)
          ;; Reload base regs after #x500 clobbered r8..r12
          (lis 3 #xCD00)
          (lis 5 #x8000) (ori 5 5 #x4000)
          (lis 15 #x8000) (ori 15 15 #x6000)
          ;; Verify Round 1: reply==6000h, fd==4, result==4
          (li 8 #x00) (lwbrx 7 5 8)
          (lis 9 #x0000) (ori 9 9 #x6000) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 4) (bne fail)
          (li 8 #x08) (lwbrx 7 15 8) (cmpwi 7 4) (bne fail)

          ;; === Round 2: IOS_WRITE (cmd=4, fd=4, buf=6200h, len=128) @ 00006040h ===
          ;; Write 128-byte "SAV2" multi-page save payload into MEM1[6200h..627Ch] (LE).
          (lis 17 #x8000) (ori 17 17 #x6200)
          (lis 6 #x5341) (ori 6 6 #x5632) (li 8 #x00) (stwbrx 6 17 8) ; "SAV2"
          (li 6 #x0002)                    (li 8 #x04) (stwbrx 6 17 8) ; 2 pages
          (li 6 #x0269)                    (li 8 #x08) (stwbrx 6 17 8) ; batch tag
          (li 6 #x0080)                    (li 8 #x0C) (stwbrx 6 17 8) ; len = 128
          (lis 6 #x5A5A) (ori 6 6 #x0004)
          (li 8 #x10)
          fill_loop
          (stwbrx 6 17 8)
          (addi 6 6 1)
          (addi 8 8 4)
          (cmpwi 8 128) (blt fill_loop)

          (lis 16 #x8000) (ori 16 16 #x6040)
          (li 6 4) (li 8 #x00) (stwbrx 6 16 8)       ; cmd = 4 (IOS_WRITE)
          (li 6 0) (li 8 #x04) (stwbrx 6 16 8)       ; result = 0
          (li 6 4) (li 8 #x08) (stwbrx 6 16 8)       ; fd = 4
          (lis 6 #x0000) (ori 6 6 #x6200)
          (li 8 #x0C) (stwbrx 6 16 8)                ; buf = 00006200h
          (li 6 128) (li 8 #x10) (stwbrx 6 16 8)     ; len = 128
          (li 6 0) (li 8 #x04) (stwbrx 6 5 8)        ; ipc_done = 0
          (lis 6 #x0000) (ori 6 6 #x6040)
          (stw 6 0 3)                                ; HW_IPC_PPCMSG = 00006040h
          (li 6 #x11) (stw 6 4 3)                    ; HW_IPC_PPCCTRL = IY1|X1
          wait_r2
          (li 8 #x04) (lwbrx 7 5 8)
          (cmpwi 7 0) (beq wait_r2)
          ;; Reload base regs
          (lis 3 #xCD00)
          (lis 5 #x8000) (ori 5 5 #x4000)
          (lis 16 #x8000) (ori 16 16 #x6040)
          (lis 17 #x8000) (ori 17 17 #x6200)
          (lis 19 #x8000) (ori 19 19 #x6300)
          ;; Verify Round 2: reply==6040h, result==128, ciphertext!=plaintext (both pages), H0==3849B396h
          (li 8 #x00) (lwbrx 7 5 8)
          (lis 9 #x0000) (ori 9 9 #x6040) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 16 8) (cmpwi 7 128) (bne fail)
          (li 8 #x00) (lwbrx 7 17 8)
          (lwbrx 9 19 8) (cmpw 7 9) (beq fail)       ; page 4 ciphertext must differ
          (li 8 #x40) (lwbrx 7 17 8)
          (lwbrx 9 19 8) (cmpw 7 9) (beq fail)       ; page 5 ciphertext must differ
          (li 8 #x20) (lwbrx 7 5 8)
          (lis 9 #x3849) (ori 9 9 #xB396) (cmpw 7 9) (bne fail)

          ;; === Round 3: IOS_READ (cmd=3, fd=4, buf=6400h, len=128) @ 00006080h ===
          (lis 18 #x8000) (ori 18 18 #x6080)
          (li 6 3) (li 8 #x00) (stwbrx 6 18 8)       ; cmd = 3 (IOS_READ)
          (li 6 0) (li 8 #x04) (stwbrx 6 18 8)       ; result = 0
          (li 6 4) (li 8 #x08) (stwbrx 6 18 8)       ; fd = 4
          (lis 6 #x0000) (ori 6 6 #x6400)
          (li 8 #x0C) (stwbrx 6 18 8)                ; buf = 00006400h
          (li 6 128) (li 8 #x10) (stwbrx 6 18 8)     ; len = 128
          (li 6 0) (li 8 #x04) (stwbrx 6 5 8)        ; ipc_done = 0
          (lis 6 #x0000) (ori 6 6 #x6080)
          (stw 6 0 3)                                ; HW_IPC_PPCMSG = 00006080h
          (li 6 #x11) (stw 6 4 3)                    ; HW_IPC_PPCCTRL = IY1|X1
          wait_r3
          (li 8 #x04) (lwbrx 7 5 8)
          (cmpwi 7 0) (beq wait_r3)
          ;; Reload base regs
          (lis 3 #xCD00)
          (lis 5 #x8000) (ori 5 5 #x4000)
          (lis 17 #x8000) (ori 17 17 #x6200)
          (lis 18 #x8000) (ori 18 18 #x6080)
          (lis 20 #x8000) (ori 20 20 #x6400)
          ;; Verify Round 3: reply==6080h, result==128, all 32 words match, H0_read==H0_write
          (li 8 #x00) (lwbrx 7 5 8)
          (lis 9 #x0000) (ori 9 9 #x6080) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 18 8) (cmpwi 7 128) (bne fail)
          (li 8 0)
          cmp_loop
          (lwbrx 7 17 8)
          (lwbrx 9 20 8)
          (cmpw 7 9) (bne fail)
          (addi 8 8 4)
          (cmpwi 8 128) (blt cmp_loop)
          (li 8 #x20) (lwbrx 7 5 8)
          (li 8 #x24) (lwbrx 9 5 8)
          (cmpw 7 9) (bne fail)

          ;; === Round 4: IOS_CLOSE (cmd=2, fd=4) @ 000060C0h ===
          (lis 21 #x8000) (ori 21 21 #x60C0)
          (li 6 2) (li 8 #x00) (stwbrx 6 21 8)       ; cmd = 2 (IOS_CLOSE)
          (li 6 0) (li 8 #x04) (stwbrx 6 21 8)       ; result = 0
          (li 6 4) (li 8 #x08) (stwbrx 6 21 8)       ; fd = 4
          (li 6 0) (li 8 #x04) (stwbrx 6 5 8)        ; ipc_done = 0
          (lis 6 #x0000) (ori 6 6 #x60C0)
          (stw 6 0 3)                                ; HW_IPC_PPCMSG = 000060C0h
          (li 6 #x11) (stw 6 4 3)                    ; HW_IPC_PPCCTRL = IY1|X1
          wait_r4
          (li 8 #x04) (lwbrx 7 5 8)
          (cmpwi 7 0) (beq wait_r4)
          ;; Reload base regs
          (lis 5 #x8000) (ori 5 5 #x4000)
          (lis 14 #x8000) (ori 14 14 #x5000)
          (lis 21 #x8000) (ori 21 21 #x60C0)
          ;; Verify Round 4: reply==60C0h, result==0, round_count==4, fd_open==0
          (li 8 #x00) (lwbrx 7 5 8)
          (lis 9 #x0000) (ori 9 9 #x60C0) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 21 8) (cmpwi 7 0) (bne fail)
          (li 8 #x08) (lwbrx 7 5 8) (cmpwi 7 4) (bne fail)
          (li 8 #x20) (lwbrx 7 14 8) (cmpwi 7 0) (bne fail)

          ;; === Broadway lwarx/stwcx. Atomic Save-Generation Bump (0 -> 1) ===
          (addi 11 5 #x30)
          (lwarx 7 0 11)                   ; r7 = 0, set reservation
          (addi 7 7 1)                     ; r7 = 1
          (stwcx. 7 0 11)                  ; succeeds: CR0.EQ=1, mem=1
          (mfcr 15) (stw 15 #x34 5)        ; save_gen_cr1 = 20000000h
          (addi 7 7 1)                     ; r7 = 2
          (stwcx. 7 0 11)                  ; fails (no lwarx): CR0.EQ=0, mem stays 1
          (mfcr 16) (stw 16 #x38 5)        ; save_gen_cr2 = 00000000h
          (lwz 7 #x30 5) (cmpwi 7 1) (bne fail)
          (lwz 7 #x34 5) (lis 9 #x2000) (cmpw 7 9) (bne fail)
          (lwz 7 #x38 5) (cmpwi 7 0) (bne fail)

          ;; === Live Broadway GX Triangle + EFB->XFB + VI Display ===
          (lis 11 #x8000) (ori 11 11 #x5100)
          ;; VI configuration (CC002000h)
          (lis 22 #xCC00) (ori 22 22 #x2000)
          (li 4 #x0005) (sth 4 #x02 22)    ; VI_DCR = ENB | NIN
          (lis 4 #x0010) (stw 4 #x1C 22)   ; VI_TFBL = 00100000h
          (lwz 7 #x1C 22) (stw 7 #x00 11)  ; [5100h] = VI_TFBL
          (lhz 7 #x02 22) (stw 7 #x04 11)  ; [5104h] = VI_DCR
          ;; Clear PI_INTSR and enable PE_TOKEN/PE_FINISH in PE_SR (CC00100Ah)
          (lis 3 #xCC00) (ori 3 3 #x3000)
          (li 4 -1) (stw 4 0 3)
          (lis 22 #xCC00) (ori 22 22 #x1000)
          (li 4 #x0003) (sth 4 #x0A 22)
          ;; Load vertex color RGBA8 = 2080E0FFh into r20; WGP base in r18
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
        ;; EFB-to-XFB copy (8x8 starting at (2, 2)) into MEM1 XFB PA 00100000h
        (gx-bp-insns #x49 #x000802)
        (gx-bp-insns #x4A #x001C07)
        (gx-bp-insns #x4B #x008000)
        (gx-bp-insns #x4D #x000001)
        (gx-bp-insns #x4E #x000100)
        (gx-bp-insns #x53 #x000000)
        (gx-bp-insns #x54 #x000000)
        (gx-bp-insns #x52 #x004003)
        ;; Emit PE_TOKEN (BP 48h = 0269h) and PE_FINISH (BP 45h = 0002h)
        (gx-bp-insns #x48 #x000269)
        (gx-bp-insns #x45 #x000002)
        '(;; Read PE_SR, PE_TOKEN, PI_INTSR PE bits, W1C PE_SR status bits
          (lis 22 #xCC00) (ori 22 22 #x1000)
          (lhz 7 #x0A 22) (stw 7 #x08 11)  ; [5108h] = PE_SR (expect 000Fh)
          (lhz 7 #x0E 22) (stw 7 #x0C 11)  ; [510Ch] = PE_TOKEN (expect 0269h)
          (lis 3 #xCC00) (ori 3 3 #x3000)
          (lwz 7 0 3) (andi. 7 7 #x0600)
          (stw 7 #x20 11)                  ; [5120h] = PI_INTSR & 0600h (expect 0600h)
          (li 4 #x000F) (sth 4 #x0A 22)    ; W1C bits 2..3, keep enables 0..1
          (lhz 7 #x0A 22) (stw 7 #x10 11)  ; [5110h] = PE_SR after W1C (expect 0003h)
          ;; Read CP_SR (CC000000h)
          (lis 22 #xCC00)
          (lhz 7 #x00 22) (stw 7 #x1C 11)  ; [511Ch] = CP_SR (expect 000Ch)
          ;; Peek EFB color pixel (5, 5) at C8005014h
          (lis 22 #xC800)
          (lwz 21 #x5014 22) (stw 21 #x14 11) ; [5114h] = FF2080E0h
          ;; Read copied YUYV XFB pixel pair at EA 80100000h
          (lis 22 #x8010)
          (lwz 23 0 22) (stw 23 #x18 11)   ; [5118h] = 6FB86F4Fh
          ;; Verify VI/PE/CP/EFB/XFB and live non-zero XFB pixel
          (lwz 7 #x00 11) (lis 9 #x0010) (cmpw 7 9) (bne fail)
          (lwz 7 #x04 11) (cmpwi 7 #x0005) (bne fail)
          (lwz 7 #x08 11) (cmpwi 7 #x000F) (bne fail)
          (lwz 7 #x0C 11) (cmpwi 7 #x0269) (bne fail)
          (lwz 7 #x10 11) (cmpwi 7 #x0003) (bne fail)
          (lwz 7 #x20 11) (cmpwi 7 #x0600) (bne fail)
          (lwz 7 #x1C 11) (cmpwi 7 #x000C) (bne fail)
          (lwz 7 #x14 11) (lis 9 #xFF20) (ori 9 9 #x80E0) (cmpw 7 9) (bne fail)
          (lwz 7 #x18 11) (lis 9 #x6FB8) (ori 9 9 #x6F4F) (cmpw 7 9) (bne fail)
          (cmpwi 23 0) (beq fail)
          ;; Stamp pass verify = 600D0269h (BE) into MEM1[4010h]
          (lis 9 #x600D) (ori 9 9 #x0269)
          (stw 9 #x10 5)
          (b spin)
          fail
          (lis 9 #xDEAD) (ori 9 9 #x0269)
          (stw 9 #x10 5)
          spin
          (b spin)))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 6. Run live dual-CPU execution: Starlet init -> 4-round 128B multi-page save -> lwarx/stwcx. -> GX/VI.
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 49152 4)

(format t "ios-boot: marker ~8,'0X rst ~8,'0X ahb ~8,'0X->~8,'0X~%"
        (mem1-read32-le #x00005000)
        (mem1-read32-le #x00005004)
        (mem1-read32-le #x00005008)
        (mem1-read32-le #x0000500C))
(format t "round1-open: cmd ~D tag ~8,'0X fd ~D result ~D reply ~8,'0X~%"
        (mem1-read32-le #x00006000)
        (mem1-read32-le #x0000600C)
        (mem1-read32-le #x00006008)
        (mem1-read32-le #x00006004)
        #x00006000)
(format t "round2-write: cmd ~D fd ~D buf ~8,'0X len ~D result ~D irq ~8,'0X/~8,'0X/~8,'0X ct-diff ~D/~D~%"
        (mem1-read32-le #x00006040)
        (mem1-read32-le #x00006048)
        (mem1-read32-le #x0000604C)
        (mem1-read32-le #x00006050)
        (mem1-read32-le #x00006044)
        (mem1-read32-le #x00005028)
        (mem1-read32-le #x0000502C)
        (mem1-read32-le #x00005030)
        (if (/= (mem1-read32-le #x00006300) (mem1-read32-le #x00006200)) 1 0)
        (if (/= (mem1-read32-le #x00006340) (mem1-read32-le #x00006240)) 1 0))
(format t "round2-sha1: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X mbox ~8,'0X~%"
        (mem1-read32-le #x00005040)
        (mem1-read32-le #x00005044)
        (mem1-read32-le #x00005048)
        (mem1-read32-le #x0000504C)
        (mem1-read32-le #x00005050)
        (mem1-read32-le #x00004020))
(format t "round3-read: cmd ~D fd ~D buf ~8,'0X len ~D result ~D irq ~8,'0X/~8,'0X/~8,'0X match ~D~%"
        (mem1-read32-le #x00006080)
        (mem1-read32-le #x00006088)
        (mem1-read32-le #x0000608C)
        (mem1-read32-le #x00006090)
        (mem1-read32-le #x00006084)
        (mem1-read32-le #x00005034)
        (mem1-read32-le #x00005038)
        (mem1-read32-le #x0000503C)
        (let ((ok 1))
          (dotimes (i 32 ok)
            (when (/= (mem1-read32-le (+ #x00006200 (ash i 2)))
                      (mem1-read32-le (+ #x00006400 (ash i 2))))
              (setq ok 0)))))
(format t "round3-payload: ~8,'0X ~8,'0X ~8,'0X ~8,'0X p5 ~8,'0X tail ~8,'0X~%"
        (mem1-read32-le #x00006400)
        (mem1-read32-le #x00006404)
        (mem1-read32-le #x00006408)
        (mem1-read32-le #x0000640C)
        (mem1-read32-le #x00006440)
        (mem1-read32-le #x0000647C))
(format t "round3-sha1: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X mbox ~8,'0X eq ~D~%"
        (mem1-read32-le #x00005054)
        (mem1-read32-le #x00005058)
        (mem1-read32-le #x0000505C)
        (mem1-read32-le #x00005060)
        (mem1-read32-le #x00005064)
        (mem1-read32-le #x00004024)
        (if (= (mem1-read32-le #x00004020) (mem1-read32-le #x00004024)) 1 0))
(format t "round4-close: cmd ~D fd ~D result ~D reply ~8,'0X fd-open ~D~%"
        (mem1-read32-le #x000060C0)
        (mem1-read32-le #x000060C8)
        (mem1-read32-le #x000060C4)
        (mem1-read32-le #x00004000)
        (mem1-read32-le #x00005020))
(format t "atomic-commit: gen ~D cr1 ~8,'0X cr2 ~8,'0X~%"
        (sys.gc::gc-read32 #x00004030)
        (sys.gc::gc-read32 #x00004034)
        (sys.gc::gc-read32 #x00004038))
(format t "gx-vi: tfbl ~8,'0X dcr ~4,'0X pe-sr ~4,'0X->~4,'0X tok ~4,'0X pi ~4,'0X cp ~4,'0X efb ~8,'0X xfb ~8,'0X~%"
        (sys.gc::gc-read32 #x00005100)
        (sys.gc::gc-read32 #x00005104)
        (sys.gc::gc-read32 #x00005108)
        (sys.gc::gc-read32 #x00005110)
        (sys.gc::gc-read32 #x0000510C)
        (sys.gc::gc-read32 #x00005120)
        (sys.gc::gc-read32 #x0000511C)
        (sys.gc::gc-read32 #x00005114)
        (sys.gc::gc-read32 #x00005118))
(format t "ipc-summary: rounds ~D open ~D write ~D read ~D close ~D last ~D verify ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
        (mem1-read32-le #x00004008)
        (mem1-read32-le #x00005010)
        (mem1-read32-le #x00005014)
        (mem1-read32-le #x00005018)
        (mem1-read32-le #x0000501C)
        (mem1-read32-le #x00005024)
        (sys.gc::gc-read32 #x00004010)
        (sys.gc::hw-read32 #x038)
        (sys.gc::hw-read32 #x030))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
