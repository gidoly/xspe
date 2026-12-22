;;;; wii_lle_live_ios_fs_nand_save_write_read_aes_sha_batch268.lisp - Wii LLE Batch 268:
;;;; Live Dual-CPU Starlet Mini-IOS /dev/fs Encrypted Save-File Write + NAND Page Program
;;;; + Read-Back Decrypt + HW SHA-1 Verification Round-Trip.
;;;;
;;;;   4-round IOS-style IPC workflow running on Starlet ARM926EJ-S serving Broadway PPC32
;;;;   requests using real IOS IPC command structs in MEM1:
;;;;     - Round 1: IOS_OPEN (cmd=1, tag="/dev/fs" 46530001h) @ 00006000h
;;;;                -> Starlet assigns fd=4, sets result=4, replies 00006000h via Y1.
;;;;     - Round 2: IOS_WRITE (cmd=4, fd=4, buf=00006200h, len=64) @ 00006040h
;;;;                -> Broadway writes 64-byte "SAV1" save payload into MEM1[6200h].
;;;;                -> Starlet loads OTP title key (slots 24..27), encrypts via HW
;;;;                   AES-128-CBC (0D020000h) into scratch 00006300h, programs NAND
;;;;                   page 3 via Hollywood NAND controller (0D010000h, cmd=80h WR),
;;;;                   computes HW SHA-1 (0D030000h) over plaintext (H0_write),
;;;;                   W1C clears AES/NAND/SHA IRQs, sets result=64, replies 00006040h.
;;;;     - Round 3: IOS_READ (cmd=3, fd=4, buf=00006400h, len=64) @ 00006080h
;;;;                -> Starlet DMAs 64B ciphertext back from NAND page 3 into scratch
;;;;                   00006380h, reloads OTP title key, decrypts via HW AES-128-CBC
;;;;                   directly into MEM1[6400h], computes HW SHA-1 over decrypted
;;;;                   readback (H0_read), W1C clears NAND/AES/SHA IRQs, sets result=64,
;;;;                   replies 00006080h.
;;;;     - Round 4: IOS_CLOSE (cmd=2, fd=4) @ 000060C0h
;;;;                -> Starlet closes fd=4, clears fd_open=0, sets result=0, replies 000060C0h.
;;;;   Broadway verifies all 4 IPC rounds, confirms scratch ciphertext differs from
;;;;   plaintext, compares MEM1[6400h..643Ch] == MEM1[6200h..623Ch] word-for-word,
;;;;   verifies H0_read == H0_write, and stamps verify = 600D0268h into MEM1[4010h].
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

;;; Shared MEM1 layout (Broadway EA = PA | 80000000h):
;;;   00004000h: IPC mailbox (LE except verify BE)
;;;     +00h: reply_ptr      (last HW_IPC_ARMMSG saved by Broadway #x500 IRQ handler)
;;;     +04h: ipc_done       (Broadway #x500 IRQ handler sets 1)
;;;     +08h: round_count    (Broadway #x500 IRQ handler increments)
;;;     +10h: verify         (Broadway main writes BE 600D0268h pass / DEAD0268h fail)
;;;     +20h: sha1_h0_write  (Starlet writes HW SHA-1 H0 of plaintext during IOS_WRITE)
;;;     +24h: sha1_h0_read   (Starlet writes HW SHA-1 H0 of readback during IOS_READ)
;;;   00005000h: Starlet telemetry block (LE)
;;;     +00h: ios_boot       (B0070268h)     +28h: wr_aes_irq
;;;     +04h: rst_post       (FFFFFFFFh)     +2Ch: wr_nand_irq
;;;     +08h: ahbprot_pre    (00000000h)     +30h: wr_sha_irq
;;;     +0Ch: ahbprot_post   (FFFFFFFFh)     +34h: rd_nand_irq
;;;     +10h: open_count                     +38h: rd_aes_irq
;;;     +14h: write_count                    +3Ch: rd_sha_irq
;;;     +18h: read_count                     +40h..+50h: wr_sha1_h0..h4
;;;     +1Ch: close_count                    +54h..+64h: rd_sha1_h0..h4
;;;     +20h: fd_open
;;;     +24h: last_cmd
;;;   00006000h: Round 1 IOS_OPEN struct (LE)
;;;   00006040h: Round 2 IOS_WRITE struct (LE)
;;;   00006080h: Round 3 IOS_READ struct (LE)
;;;   000060C0h: Round 4 IOS_CLOSE struct (LE)
;;;   00006200h: Broadway 64B plaintext save payload ("SAV1")
;;;   00006300h: Starlet encrypt scratch buffer (64B ciphertext -> NAND page 3)
;;;   00006380h: Starlet NAND readback scratch buffer (64B ciphertext <- NAND page 3)
;;;   00006400h: Broadway 64B decrypted readback buffer

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear MEM1 mailbox (4000h), telemetry (5000h), and IPC/buffers (6000h..64FFh).
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 320)
  (sys.gc::gc-write32 (+ #x00006000 (ash i 2)) 0))

;; Program AES-128 title key into OTP slots 24..27 (same slots used by Starlet).
(let ((slot 24))
  (dolist (k '(#x10203040 #x50607080 #x90A0B0C0 #xD0E0F001))
    (starlet-set-otp-word slot k)
    (setq slot (+ slot 1))))

;; Scrub AES/SHA hardware state so Starlet must load OTP key, encrypt, write NAND,
;; read back, decrypt, and hash live.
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
(starlet-sram-write32 #x000 #xEA00011E) ; Reset -> main (480h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UND   -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; SVC   -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; DABT  -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; rsvd  -> B .
(starlet-sram-write32 #x018 #xEA000018) ; IRQ   -> irq (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ   -> B .

;; 2. Install Starlet mini-IOS Resource Manager IRQ handler @ SRAM 080h..444h.
;;    Handles cmd=1 (IOS_OPEN "/dev/fs" -> fd=4),
;;            cmd=4 (IOS_WRITE: AES-128-CBC encrypt -> NAND page 3 program -> SHA-1),
;;            cmd=3 (IOS_READ:  NAND page 3 read -> AES-128-CBC decrypt -> SHA-1),
;;            cmd=2 (IOS_CLOSE fd=4).
(let ((irq-words
       '(
         #xE59FA370 #xE59F7370 #xE59A8000 #xE5981000
         #xE5871024 #xE3510001 #x0A000006 #xE3510004
         #x0A000011 #xE3510003 #x0A000066 #xE3510002
         #x0A0000BB #xEA0000C7 #xE598200C #xE59F333C
         #xE1520003 #x1A0000C3 #xE3A02004 #xE5882008
         #xE5882004 #xE3A02001 #xE5872020 #xE5972010
         #xE2822001 #xE5872010 #xEA0000BC #xE5972020
         #xE3520001 #x1A0000B7 #xE5982008 #xE3520004
         #x1A0000B4 #xE598500C #xE5986010 #xE3560040
         #x1A0000B0 #xE3A0200E #xE58A2038 #xE58A2030
         #xE59FB2DC #xE3A02018 #xE3821102 #xE58A11EC
         #xE59A11F0 #xE58B100C #xE2822001 #xE352001C
         #xBAFFFFF8 #xE3A01000 #xE58B1010 #xE58B1010
         #xE58B1010 #xE58B1010 #xE59F92A8 #xE58B5004
         #xE58B9008 #xE59F12A0 #xE58B1000 #xE59A1038
         #xE5871028 #xE3A01004 #xE58A1038 #xE58A1030
         #xE59FC288 #xE3A01000 #xE58C1008 #xE3A01003
         #xE58C100C #xE58C9010 #xE59F1274 #xE58C1000
         #xE59A1038 #xE587102C #xE3A01002 #xE58A1038
         #xE58A1030 #xE59FC25C #xE59F125C #xE58C1008
         #xE59F1258 #xE58C100C #xE59F1254 #xE58C1010
         #xE59F1250 #xE58C1014 #xE59F124C #xE58C1018
         #xE58C5004 #xE59F1244 #xE58C1000 #xE59A1038
         #xE5871030 #xE3A01008 #xE58A1038 #xE58A1030
         #xE59F422C #xE59C1008 #xE5841000 #xE5871040
         #xE59C100C #xE5871044 #xE59C1010 #xE5871048
         #xE59C1014 #xE587104C #xE59C1018 #xE5871050
         #xE3A02040 #xE5882004 #xE5972014 #xE2822001
         #xE5872014 #xEA000065 #xE5972020 #xE3520001
         #x1A000060 #xE5982008 #xE3520004 #x1A00005D
         #xE598500C #xE5986010 #xE3560040 #x1A000059
         #xE3A0200E #xE58A2038 #xE58A2030 #xE59FC18C
         #xE59F91B0 #xE3A01000 #xE58C1008 #xE3A01003
         #xE58C100C #xE58C9010 #xE59F119C #xE58C1000
         #xE59A1038 #xE5871034 #xE3A01002 #xE58A1038
         #xE58A1030 #xE59FB148 #xE3A02018 #xE3821102
         #xE58A11EC #xE59A11F0 #xE58B100C #xE2822001
         #xE352001C #xBAFFFFF8 #xE3A01000 #xE58B1010
         #xE58B1010 #xE58B1010 #xE58B1010 #xE58B9004
         #xE58B5008 #xE59F1144 #xE58B1000 #xE59A1038
         #xE5871038 #xE3A01004 #xE58A1038 #xE58A1030
         #xE59FC100 #xE59F1100 #xE58C1008 #xE59F10FC
         #xE58C100C #xE59F10F8 #xE58C1010 #xE59F10F4
         #xE58C1014 #xE59F10F0 #xE58C1018 #xE58C5004
         #xE59F10E8 #xE58C1000 #xE59A1038 #xE587103C
         #xE3A01008 #xE58A1038 #xE58A1030 #xE59F40E0
         #xE59C1008 #xE5841000 #xE5871054 #xE59C100C
         #xE5871058 #xE59C1010 #xE587105C #xE59C1014
         #xE5871060 #xE59C1018 #xE5871064 #xE3A02040
         #xE5882004 #xE5972018 #xE2822001 #xE5872018
         #xEA00000E #xE5972020 #xE3520001 #x1A000009
         #xE5982008 #xE3520004 #x1A000006 #xE3A02000
         #xE5872020 #xE5882004 #xE597201C #xE2822001
         #xE587201C #xEA000001 #xE3E02000 #xE5882004
         #xE58A8008 #xE3A04015 #xE58A400C #xE3A04101
         #xE58A4038 #xE25EF004 #x0D800000 #x00005000
         #x46530001 #x0D020000 #x00006300 #xD0000003
         #x0D010000 #xC8800040 #x0D030000 #x67452301
         #xEFCDAB89 #x98BADCFE #x10325476 #xC3D2E1F0
         #xC0000000 #x00004020 #x00006380 #xD0300040
         #xD8000003 #x00004024))
      (off #x080))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Starlet main @ SRAM 480h..4DCh:
;;    Write ios_boot marker (B0070268h), enable IPC IRQ, unmask CPSR (0x53),
;;    release Broadway via HW_RESETS BEFORE unlocking HW_AHBPROT, then enter WFI loop.
(let ((main-words
       '(
         #xE59FA04C #xE59F704C #xE59F104C #xE5871000
         #xE3A02010 #xE58A200C #xE3A02101 #xE58A203C
         #xE321F053 #xE59A2194 #xE3822020 #xE58A2194
         #xE5872004 #xE59A3064 #xE5873008 #xE3E02000
         #xE58A2064 #xE59A3064 #xE587300C #xEE070F90
         #xEAFFFFFD #x0D800000 #x00005000 #xB0070268))
      (off #x480))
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

    ;; === Round 2: IOS_WRITE (cmd=4, fd=4, buf=6200h, len=64) @ 00006040h ===
    ;; Write 64-byte "SAV1" save payload into MEM1[6200h..623Ch] (LE).
    (lis 17 #x8000) (ori 17 17 #x6200)
    (lis 6 #x5341) (ori 6 6 #x5631) (li 8 #x00) (stwbrx 6 17 8) ; "SAV1"
    (li 6 #x0001)                    (li 8 #x04) (stwbrx 6 17 8) ; slot 1
    (li 6 #x0268)                    (li 8 #x08) (stwbrx 6 17 8) ; batch tag
    (li 6 #x0040)                    (li 8 #x0C) (stwbrx 6 17 8) ; len = 64
    (lis 6 #x5A5A) (ori 6 6 #x0004) (li 8 #x10) (stwbrx 6 17 8)
    (lis 6 #x5A5A) (ori 6 6 #x0005) (li 8 #x14) (stwbrx 6 17 8)
    (lis 6 #x5A5A) (ori 6 6 #x0006) (li 8 #x18) (stwbrx 6 17 8)
    (lis 6 #x5A5A) (ori 6 6 #x0007) (li 8 #x1C) (stwbrx 6 17 8)
    (lis 6 #x5A5A) (ori 6 6 #x0008) (li 8 #x20) (stwbrx 6 17 8)
    (lis 6 #x5A5A) (ori 6 6 #x0009) (li 8 #x24) (stwbrx 6 17 8)
    (lis 6 #x5A5A) (ori 6 6 #x000A) (li 8 #x28) (stwbrx 6 17 8)
    (lis 6 #x5A5A) (ori 6 6 #x000B) (li 8 #x2C) (stwbrx 6 17 8)
    (lis 6 #x5A5A) (ori 6 6 #x000C) (li 8 #x30) (stwbrx 6 17 8)
    (lis 6 #x5A5A) (ori 6 6 #x000D) (li 8 #x34) (stwbrx 6 17 8)
    (lis 6 #x5A5A) (ori 6 6 #x000E) (li 8 #x38) (stwbrx 6 17 8)
    (lis 6 #x5A5A) (ori 6 6 #x000F) (li 8 #x3C) (stwbrx 6 17 8)

    (lis 16 #x8000) (ori 16 16 #x6040)
    (li 6 4) (li 8 #x00) (stwbrx 6 16 8)       ; cmd = 4 (IOS_WRITE)
    (li 6 0) (li 8 #x04) (stwbrx 6 16 8)       ; result = 0
    (li 6 4) (li 8 #x08) (stwbrx 6 16 8)       ; fd = 4
    (lis 6 #x0000) (ori 6 6 #x6200)
    (li 8 #x0C) (stwbrx 6 16 8)                ; buf = 00006200h
    (li 6 64) (li 8 #x10) (stwbrx 6 16 8)      ; len = 64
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
    ;; Verify Round 2: reply==6040h, result==64, ciphertext!=plaintext, H0_write==07FEF868h
    (li 8 #x00) (lwbrx 7 5 8)
    (lis 9 #x0000) (ori 9 9 #x6040) (cmpw 7 9) (bne fail)
    (li 8 #x04) (lwbrx 7 16 8) (cmpwi 7 64) (bne fail)
    (li 8 #x00) (lwbrx 7 17 8)
    (lwbrx 9 19 8) (cmpw 7 9) (beq fail)       ; scratch ciphertext must differ from plaintext
    (li 8 #x20) (lwbrx 7 5 8)
    (lis 9 #x07FE) (ori 9 9 #xF868) (cmpw 7 9) (bne fail)

    ;; === Round 3: IOS_READ (cmd=3, fd=4, buf=6400h, len=64) @ 00006080h ===
    (lis 18 #x8000) (ori 18 18 #x6080)
    (li 6 3) (li 8 #x00) (stwbrx 6 18 8)       ; cmd = 3 (IOS_READ)
    (li 6 0) (li 8 #x04) (stwbrx 6 18 8)       ; result = 0
    (li 6 4) (li 8 #x08) (stwbrx 6 18 8)       ; fd = 4
    (lis 6 #x0000) (ori 6 6 #x6400)
    (li 8 #x0C) (stwbrx 6 18 8)                ; buf = 00006400h
    (li 6 64) (li 8 #x10) (stwbrx 6 18 8)      ; len = 64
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
    ;; Verify Round 3: reply==6080h, result==64, word-for-word match, H0_read==H0_write
    (li 8 #x00) (lwbrx 7 5 8)
    (lis 9 #x0000) (ori 9 9 #x6080) (cmpw 7 9) (bne fail)
    (li 8 #x04) (lwbrx 7 18 8) (cmpwi 7 64) (bne fail)
    (li 8 0)
    cmp_loop
    (lwbrx 7 17 8)
    (lwbrx 9 20 8)
    (cmpw 7 9) (bne fail)
    (addi 8 8 4)
    (cmpwi 8 64) (blt cmp_loop)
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

    ;; Stamp pass verify = 600D0268h (BE)
    (lis 9 #x600D) (ori 9 9 #x0268)
    (stw 9 #x10 5)
    (b spin)
    fail
    (lis 9 #xDEAD) (ori 9 9 #x0268)
    (stw 9 #x10 5)
    spin
    (b spin))
  #x80010000))

;; 6. Run live dual-CPU execution: Starlet init -> Broadway 4-round save-file round-trip.
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 32768 4)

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
(format t "round2-write: cmd ~D fd ~D buf ~8,'0X len ~D result ~D irq ~8,'0X/~8,'0X/~8,'0X ct-diff ~D~%"
        (mem1-read32-le #x00006040)
        (mem1-read32-le #x00006048)
        (mem1-read32-le #x0000604C)
        (mem1-read32-le #x00006050)
        (mem1-read32-le #x00006044)
        (mem1-read32-le #x00005028)
        (mem1-read32-le #x0000502C)
        (mem1-read32-le #x00005030)
        (if (/= (mem1-read32-le #x00006300) (mem1-read32-le #x00006200)) 1 0))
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
          (dotimes (i 16 ok)
            (when (/= (mem1-read32-le (+ #x00006200 (ash i 2)))
                      (mem1-read32-le (+ #x00006400 (ash i 2))))
              (setq ok 0)))))
(format t "round3-payload: ~8,'0X ~8,'0X ~8,'0X ~8,'0X tail ~8,'0X~%"
        (mem1-read32-le #x00006400)
        (mem1-read32-le #x00006404)
        (mem1-read32-le #x00006408)
        (mem1-read32-le #x0000640C)
        (mem1-read32-le #x0000643C))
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
