;;;; wii_lle_live_ios_ioctlv_fs_nand_aes_di_gx_batch258.lisp - Wii LLE Batch 258:
;;;; Live Dual-CPU Starlet Mini-IOS IOS_IOCTLV Scatter-Gather + NAND/AES-128-CBC/SHA-1
;;;; + Broadway Verification & XFB Marker.
;;;;
;;;;   3-round IOS-style IPC scatter-gather workflow running on Starlet ARM926EJ-S
;;;;   serving Broadway PPC32 requests using real IOS IPC command structs in MEM1:
;;;;     - Round 1: IOS_OPEN (cmd=1, tag="/dev/fs" 46530001h) @ 00006000h
;;;;                -> Starlet assigns fd=4, writes result=4, replies 00006000h via Y1.
;;;;     - Round 2: IOS_IOCTLV (cmd=7, fd=4, ioctl=03h ISFS_Read, in_cnt=1, io_cnt=1,
;;;;                vec_ptr=00006100h) @ 00006040h
;;;;                -> vec[0] = descriptor @ 00006140h (page=0, blocks=4 = 64 bytes)
;;;;                -> vec[1] = dst buffer @ 00006200h (64 bytes plaintext)
;;;;                -> Starlet loads OTP title key (slots 24..27), DMAs 64B encrypted
;;;;                   payload from NAND page 0 into scratch 00006300h, decrypts via
;;;;                   HW AES-128-CBC (0D020000h) into vec[1], computes HW SHA-1
;;;;                   (0D030000h) over decrypted 64 bytes, stores H0 into MEM1[4020h]
;;;;                   and H0..H4 into MEM1[5040h..5050h], clears NAND/AES/SHA IRQs,
;;;;                   sets result=64, and replies 00006040h via Y1.
;;;;     - Round 3: IOS_CLOSE (cmd=2, fd=4) @ 00006080h
;;;;                -> Starlet closes fd=4, clears fd_open=0, sets result=0, replies 00006080h.
;;;;   Broadway verifies all 3 round replies, decrypted "DOL1" payload words, HW SHA-1
;;;;   H0, writes a live XFB marker word at MEM1[7000h], and stamps verify = 600D0258h
;;;;   into MEM1[4010h].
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

(defun mem-write32-le (pa w)
  (sys.gc::gc-write8 pa       (logand w #xFF))
  (sys.gc::gc-write8 (+ pa 1) (logand (ash w -8) #xFF))
  (sys.gc::gc-write8 (+ pa 2) (logand (ash w -16) #xFF))
  (sys.gc::gc-write8 (+ pa 3) (logand (ash w -24) #xFF)))

(defun stage-encrypted-nand-payload (page plain-words key-words key-otp-base)
  (let ((pt-pa #x10008000)
        (ct-pa #x10008400)
        (nbytes (* (length plain-words) 4))
        (aes-blks (truncate (* (length plain-words) 4) 16))
        (off 0))
    (dolist (w plain-words)
      (mem-write32-le (+ pt-pa off) w)
      (setq off (+ off 4)))
    ;; Store AES-128 title key in OTP slots key-otp-base..+3 and encrypt with IV=0.
    (let ((slot key-otp-base))
      (dolist (k key-words)
        (starlet-set-otp-word slot k)
        (sys.gc::hw-write32 #x2000C k)
        (setq slot (+ slot 1))))
    (dotimes (i 4) (sys.gc::hw-write32 #x20010 0))
    (sys.gc::hw-write32 #x20004 pt-pa)
    (sys.gc::hw-write32 #x20008 ct-pa)
    (sys.gc::hw-write32 #x20000 (logior #x90000000 (- aes-blks 1)))
    ;; Poke encrypted bytes into NAND page.
    (dotimes (i nbytes)
      (starlet-nand-poke8 page i (sys.gc::gc-read8 (+ ct-pa i))))))

;;; Shared MEM1 layout (Broadway EA = PA | 80000000h):
;;;   00004000h: IPC mailbox (LE except verify BE)
;;;     +00h: reply_ptr    (last HW_IPC_ARMMSG saved by Broadway #x500 IRQ handler)
;;;     +04h: ipc_done     (Broadway #x500 IRQ handler sets 1)
;;;     +08h: round_count  (Broadway #x500 IRQ handler increments)
;;;     +10h: verify       (Broadway main writes BE 600D0258h pass / DEAD0258h fail)
;;;     +20h: sha1_h0      (Starlet writes HW SHA-1 H0 of decrypted 64B payload)
;;;   00005000h: Starlet telemetry block (LE)
;;;     +00h: ios_boot     (B0070258h)     +20h: last_cmd
;;;     +04h: rst_post     (FFFFFFFFh)     +24h: nand_irq
;;;     +08h: ahbprot_pre  (00000000h)     +28h: aes_irq
;;;     +0Ch: ahbprot_post (FFFFFFFFh)     +2Ch: in_page
;;;     +10h: open_count                   +30h: in_blocks
;;;     +14h: ioctlv_count                 +34h: out_ptr
;;;     +18h: close_count                  +40h..+50h: sha1_h0..h4
;;;     +1Ch: fd_open
;;;   00006000h: Round 1 IOS_OPEN struct (LE)
;;;   00006040h: Round 2 IOS_IOCTLV struct (LE)
;;;   00006080h: Round 3 IOS_CLOSE struct (LE)
;;;   00006100h: ioctlv vector table (vec[0] input desc @ 6140h, vec[1] dst @ 6200h)
;;;   00006140h: vec[0] descriptor (page=0, blocks=4)
;;;   00006200h: vec[1] decrypted 64B System Menu / DOL payload
;;;   00006300h: Starlet NAND DMA scratch buffer (64B ciphertext)
;;;   00007000h: Broadway XFB marker (BE 00FF0258h written after verification)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear MEM1 mailbox (4000h), telemetry (5000h), IPC/ioctlv/buffers (6000h..63FFh), XFB (7000h).
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 24)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 256)
  (sys.gc::gc-write32 (+ #x00006000 (ash i 2)) 0))
(sys.gc::gc-write32 #x00007000 0)

;; Stage AES-128-CBC encrypted 64-byte "DOL1" payload in NAND page 0 (OTP key slots 24..27).
(stage-encrypted-nand-payload
 0
 '(#x444F4C31 #x80010000 #x00000040 #x00000258
   #xCAFE0004 #xCAFE0005 #xCAFE0006 #xCAFE0007
   #xCAFE0008 #xCAFE0009 #xCAFE000A #xCAFE000B
   #xCAFE000C #xCAFE000D #xCAFE000E #xCAFE000F)
 '(#x10203040 #x50607080 #x90A0B0C0 #xD0E0F001)
 24)

;; Scrub staging RAM and AES/SHA state so Starlet must load OTP key, DMA NAND, decrypt & hash live.
(dotimes (i 32)
  (mem-write32-le (+ #x10008000 (ash i 2)) 0)
  (mem-write32-le (+ #x10008400 (ash i 2)) 0))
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
(starlet-sram-write32 #x000 #xEA0000BE) ; Reset -> main (300h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UND   -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; SVC   -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; DABT  -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; rsvd  -> B .
(starlet-sram-write32 #x018 #xEA000018) ; IRQ   -> irq (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ   -> B .

;; 2. Install Starlet mini-IOS Resource Manager IRQ handler @ SRAM 080h..2F0h.
;;    Handles cmd=1 (IOS_OPEN "/dev/fs" -> fd=4),
;;            cmd=7 (IOS_IOCTLV ISFS_Read: NAND DMA -> HW AES-128-CBC -> HW SHA-1),
;;            cmd=2 (IOS_CLOSE fd=4).
(let ((irq-words
       '(
         #xE59FA230 #xE59F7230 #xE59A8000 #xE5981000
         #xE5871020 #xE3510001 #x0A000004 #xE3510007
         #x0A00000F #xE3510002 #x0A00006D #xEA000079
         #xE598200C #xE59F3204 #xE1520003 #x1A000075
         #xE3A02004 #xE5882008 #xE5882004 #xE3A02001
         #xE587201C #xE5972010 #xE2822001 #xE5872010
         #xEA00006E #xE597201C #xE3520001 #x1A000069
         #xE5982008 #xE3520004 #x1A000066 #xE598200C
         #xE3520003 #x1A000063 #xE5982010 #xE3520001
         #x1A000060 #xE5982014 #xE3520001 #x1A00005D
         #xE5985018 #xE5954000 #xE5956008 #xE5876034
         #xE5940000 #xE587002C #xE5943004 #xE5873030
         #xE3A0200E #xE58A2038 #xE58A2030 #xE59FB170
         #xE3A02018 #xE3821102 #xE58A11EC #xE59A11F0
         #xE58B100C #xE2822001 #xE352001C #xBAFFFFF8
         #xE3A01000 #xE58B1010 #xE58B1010 #xE58B1010
         #xE58B1010 #xE59F913C #xE59F513C #xE5891008
         #xE589000C #xE5895010 #xE59F1130 #xE5891000
         #xE59A1038 #xE5871024 #xE3A01002 #xE58A1038
         #xE58A1030 #xE58B5004 #xE58B6008 #xE59F1110
         #xE58B1000 #xE59A1038 #xE5871028 #xE3A01004
         #xE58A1038 #xE58A1030 #xE59FC0F8 #xE59F10F8
         #xE58C1008 #xE59F10F4 #xE58C100C #xE59F10F0
         #xE58C1010 #xE59F10EC #xE58C1014 #xE59F10E8
         #xE58C1018 #xE58C6004 #xE3A01102 #xE58C1000
         #xE59F40D8 #xE59C1008 #xE5841000 #xE5871040
         #xE59C100C #xE5871044 #xE59C1010 #xE5871048
         #xE59C1014 #xE587104C #xE59C1018 #xE5871050
         #xE3A0100E #xE58A1038 #xE58A1030 #xE3A02040
         #xE5882004 #xE5972014 #xE2822001 #xE5872014
         #xEA00000E #xE597201C #xE3520001 #x1A000009
         #xE5982008 #xE3520004 #x1A000006 #xE3A02000
         #xE587201C #xE5882004 #xE5972018 #xE2822001
         #xE5872018 #xEA000001 #xE3E02000 #xE5882004
         #xE58A8008 #xE3A04015 #xE58A400C #xE3A04101
         #xE58A4038 #xE25EF004 #x0D800000 #x00005000
         #x46530001 #x0D020000 #x0D010000 #x00006300
         #xD0300040 #xD8000003 #x0D030000 #x67452301
         #xEFCDAB89 #x98BADCFE #x10325476 #xC3D2E1F0
         #x00004020))
      (off #x080))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Starlet main @ SRAM 300h..35Ch:
;;    Write ios_boot marker (B0070258h), enable IPC IRQ, unmask CPSR (0x53),
;;    release Broadway via HW_RESETS BEFORE unlocking HW_AHBPROT, then enter WFI loop.
(let ((main-words
       '(
         #xE59FA04C #xE59F704C #xE59F104C #xE5871000
         #xE3A02010 #xE58A200C #xE3A02101 #xE58A203C
         #xE321F053 #xE59A2194 #xE3822020 #xE58A2194
         #xE5872004 #xE59A3064 #xE5873008 #xE3E02000
         #xE58A2064 #xE59A3064 #xE587300C #xEE070F90
         #xEAFFFFFD #x0D800000 #x00005000 #xB0070258))
      (off #x300))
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
(write-ppc-words
 #x00010000
 (sys.gc::ppu-assemble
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

    ;; === Round 2: IOS_IOCTLV (cmd=7, fd=4, ioctl=03h, in=1, io=1, vec=6100h) @ 00006040h ===
    (lis 16 #x8000) (ori 16 16 #x6040)
    (lis 17 #x8000) (ori 17 17 #x6100)
    (lis 18 #x8000) (ori 18 18 #x6140)
    ;; Build vec[0] descriptor (page=0, blocks=4) @ 00006140h
    (li 6 0) (li 8 #x00) (stwbrx 6 18 8)       ; page = 0
    (li 6 4) (li 8 #x04) (stwbrx 6 18 8)       ; blocks = 4 (64 bytes)
    ;; Build ioctlv vector array @ 00006100h
    (lis 6 #x0000) (ori 6 6 #x6140)
    (li 8 #x00) (stwbrx 6 17 8)                ; vec[0].ptr = 00006140h
    (li 6 8) (li 8 #x04) (stwbrx 6 17 8)       ; vec[0].len = 8
    (lis 6 #x0000) (ori 6 6 #x6200)
    (li 8 #x08) (stwbrx 6 17 8)                ; vec[1].ptr = 00006200h
    (li 6 64) (li 8 #x0C) (stwbrx 6 17 8)      ; vec[1].len = 64
    ;; Build IOS_IOCTLV command struct @ 00006040h
    (li 6 7) (li 8 #x00) (stwbrx 6 16 8)       ; cmd = 7
    (li 6 0) (li 8 #x04) (stwbrx 6 16 8)       ; result = 0
    (li 6 4) (li 8 #x08) (stwbrx 6 16 8)       ; fd = 4
    (li 6 3) (li 8 #x0C) (stwbrx 6 16 8)       ; ioctl = 03h
    (li 6 1) (li 8 #x10) (stwbrx 6 16 8)       ; in_cnt = 1
    (li 6 1) (li 8 #x14) (stwbrx 6 16 8)       ; io_cnt = 1
    (lis 6 #x0000) (ori 6 6 #x6100)
    (li 8 #x18) (stwbrx 6 16 8)                ; vec_ptr = 00006100h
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
    ;; Verify Round 2: reply==6040h, result==64, decrypted "DOL1" payload, SHA-1 H0
    (li 8 #x00) (lwbrx 7 5 8)
    (lis 9 #x0000) (ori 9 9 #x6040) (cmpw 7 9) (bne fail)
    (li 8 #x04) (lwbrx 7 16 8) (cmpwi 7 64) (bne fail)
    (li 8 #x00) (lwbrx 7 17 8)
    (lis 9 #x444F) (ori 9 9 #x4C31) (cmpw 7 9) (bne fail)
    (li 8 #x04) (lwbrx 7 17 8)
    (lis 9 #x8001) (ori 9 9 #x0000) (cmpw 7 9) (bne fail)
    (li 8 #x08) (lwbrx 7 17 8)
    (cmpwi 7 #x40) (bne fail)
    (li 8 #x0C) (lwbrx 7 17 8)
    (cmpwi 7 #x258) (bne fail)
    (li 8 #x3C) (lwbrx 7 17 8)
    (lis 9 #xCAFE) (ori 9 9 #x000F) (cmpw 7 9) (bne fail)
    (li 8 #x20) (lwbrx 7 5 8)
    (lis 9 #xA5FB) (ori 9 9 #x5E52) (cmpw 7 9) (bne fail)

    ;; === Round 3: IOS_CLOSE (cmd=2, fd=4) @ 00006080h ===
    (lis 18 #x8000) (ori 18 18 #x6080)
    (li 6 2) (li 8 #x00) (stwbrx 6 18 8)       ; cmd = 2
    (li 6 0) (li 8 #x04) (stwbrx 6 18 8)       ; result = 0
    (li 6 4) (li 8 #x08) (stwbrx 6 18 8)       ; fd = 4
    (li 6 0) (li 8 #x04) (stwbrx 6 5 8)        ; ipc_done = 0
    (lis 6 #x0000) (ori 6 6 #x6080)
    (stw 6 0 3)                                ; HW_IPC_PPCMSG = 00006080h
    (li 6 #x11) (stw 6 4 3)                    ; HW_IPC_PPCCTRL = IY1|X1
    wait_r3
    (li 8 #x04) (lwbrx 7 5 8)
    (cmpwi 7 0) (beq wait_r3)
    ;; Reload base regs
    (lis 5 #x8000) (ori 5 5 #x4000)
    (lis 14 #x8000) (ori 14 14 #x5000)
    (lis 18 #x8000) (ori 18 18 #x6080)
    ;; Verify Round 3: reply==6080h, result==0, round_count==3, fd_open==0
    (li 8 #x00) (lwbrx 7 5 8)
    (lis 9 #x0000) (ori 9 9 #x6080) (cmpw 7 9) (bne fail)
    (li 8 #x04) (lwbrx 7 18 8) (cmpwi 7 0) (bne fail)
    (li 8 #x08) (lwbrx 7 5 8) (cmpwi 7 3) (bne fail)
    (li 8 #x1C) (lwbrx 7 14 8) (cmpwi 7 0) (bne fail)

    ;; Write live XFB marker word at MEM1[7000h] and stamp pass verify = 600D0258h (BE)
    (lis 19 #x8000) (ori 19 19 #x7000)
    (lis 9 #x00FF) (ori 9 9 #x0258)
    (stw 9 0 19)
    (lis 9 #x600D) (ori 9 9 #x0258)
    (stw 9 #x10 5)
    (b spin)
    fail
    (lis 9 #xDEAD) (ori 9 9 #x0258)
    (stw 9 #x10 5)
    spin
    (b spin))
  #x80010000))

;; 6. Run live dual-CPU execution: Starlet init -> Broadway 3-round IOS_IOCTLV IPC.
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 24576 4)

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
(format t "round2-ioctlv: cmd ~D fd ~D ioctl ~2,'0X in ~D io ~D page ~D blocks ~D dst ~8,'0X result ~D irq ~8,'0X/~8,'0X~%"
        (mem1-read32-le #x00006040)
        (mem1-read32-le #x00006048)
        (mem1-read32-le #x0000604C)
        (mem1-read32-le #x00006050)
        (mem1-read32-le #x00006054)
        (mem1-read32-le #x0000502C)
        (mem1-read32-le #x00005030)
        (mem1-read32-le #x00005034)
        (mem1-read32-le #x00006044)
        (mem1-read32-le #x00005024)
        (mem1-read32-le #x00005028))
(format t "round2-payload: ~8,'0X ~8,'0X ~8,'0X ~8,'0X tail ~8,'0X~%"
        (mem1-read32-le #x00006200)
        (mem1-read32-le #x00006204)
        (mem1-read32-le #x00006208)
        (mem1-read32-le #x0000620C)
        (mem1-read32-le #x0000623C))
(format t "round2-sha1: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X mbox ~8,'0X~%"
        (mem1-read32-le #x00005040)
        (mem1-read32-le #x00005044)
        (mem1-read32-le #x00005048)
        (mem1-read32-le #x0000504C)
        (mem1-read32-le #x00005050)
        (mem1-read32-le #x00004020))
(format t "round3-close: cmd ~D fd ~D result ~D reply ~8,'0X fd-open ~D~%"
        (mem1-read32-le #x00006080)
        (mem1-read32-le #x00006088)
        (mem1-read32-le #x00006084)
        (mem1-read32-le #x00004000)
        (mem1-read32-le #x0000501C))
(format t "ipc-summary: rounds ~D open ~D ioctlv ~D close ~D last ~D xfb ~8,'0X verify ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
        (mem1-read32-le #x00004008)
        (mem1-read32-le #x00005010)
        (mem1-read32-le #x00005014)
        (mem1-read32-le #x00005018)
        (mem1-read32-le #x00005020)
        (sys.gc::gc-read32 #x00007000)
        (sys.gc::gc-read32 #x00004010)
        (sys.gc::hw-read32 #x038)
        (sys.gc::hw-read32 #x030))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
