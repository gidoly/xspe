;;;; wii_lle_live_boot0_boot1_boot2_chain_of_trust_batch256.lisp - Wii LLE Batch 256:
;;;; Live Dual-CPU Full Retail Chain-of-Trust Cold-Boot:
;;;;   boot0 ROM (FFFF0000h) -> boot1 SRAM (0D400400h) -> boot2 MEM2 (13F00000h) ->
;;;;   Broadway PPC32 Wakeup (80010000h) & IOS-Style Hollywood IPC Handshake.
;;;;
;;;;   1. Cold reset with HW_BOOT0 = 0 (Boot0 ROM overlay active at FFFF0000h),
;;;;      HW_AHBPROT = 0 (locked), and Broadway held in reset (HW_RESETS = FFFFFFDFh).
;;;;   2. Stage 0 (Boot0 ROM @ FFFF0000h):
;;;;        - Writes boot0_seed = B0070256h to MEM1[5000h].
;;;;        - Reads boot1 AES-128 key from OTP slots 5..8 (HW_OTPCMD/HW_OTPDATA).
;;;;        - DMAs encrypted boot1 (512B) from NAND page 0 into SRAM 0D400400h.
;;;;        - Decrypts boot1 in-place via HW AES-128-CBC (32 blocks, IV=0).
;;;;        - Computes HW SHA-1 digest (8 blocks) and verifies against OTP slots 0..4.
;;;;        - Disables Boot0 ROM (HW_BOOT0 = 00001000h) and branches (BX R8) to boot1.
;;;;   3. Stage 1 (boot1 @ SRAM 0D400400h):
;;;;        - Writes boot1_marker = B0071256h to MEM1[5018h].
;;;;        - Reads boot2 AES-128 key from OTP slots 14..17.
;;;;        - DMAs encrypted boot2 (256B) from NAND page 1 into MEM2 13F00000h.
;;;;        - Decrypts boot2 in-place via HW AES-128-CBC (16 blocks, IV=0).
;;;;        - Computes HW SHA-1 digest (4 blocks) and verifies against OTP slots 9..13.
;;;;        - Branches (BX R8) to boot2 in MEM2.
;;;;   4. Stage 2 (boot2 mini-IOS @ MEM2 13F00000h):
;;;;        - Writes boot2_marker = B0072256h to MEM1[502Ch].
;;;;        - Verifies FFFF0018h now aliases SRAM IRQ vector EA000018h.
;;;;        - Enables IPC IRQ + unmasks CPSR IRQ (MSR CPSR_c, #0x53).
;;;;        - Releases Broadway via HW_RESETS (0D800194h |= 20h) BEFORE touching HW_AHBPROT.
;;;;        - Records HW_AHBPROT pre (0), unlocks to FFFFFFFFh, records post.
;;;;        - Enters WFI waiting for Broadway IPC.
;;;;   5. Stage 3 (Broadway @ PA 00010000h / EA 80010000h):
;;;;        - Verifies Boot0/Boot1/Boot2 stage markers, SHA-1 ok flags, digests,
;;;;          HW_BOOT0 == 1000h, FFFF0018h == EA000018h, HW_RESETS == FFFFFFFFh,
;;;;          and HW_AHBPROT (0 -> FFFFFFFFh).
;;;;        - Sends IOS-style open/ioctl request 494F5301h over MEM1[4000h] + HW_IPC_PPCMSG + X1.
;;;;        - Starlet IRQ handler computes reply = req ^ A5A50256h (ECEA5157h), writes it to
;;;;          MEM1[4008h] and HW_IPC_ARMMSG, signals Y1.
;;;;        - Broadway #x500 IRQ handler (real mode, PA 00004000h) records reply and sets done=1.
;;;;        - Broadway verifies reply == ECEA5157h and stamps verify = 600D0256h.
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

(defun mem2-write32-le (pa w)
  (sys.gc::gc-write8 pa       (logand w #xFF))
  (sys.gc::gc-write8 (+ pa 1) (logand (ash w -8) #xFF))
  (sys.gc::gc-write8 (+ pa 2) (logand (ash w -16) #xFF))
  (sys.gc::gc-write8 (+ pa 3) (logand (ash w -24) #xFF)))

(defun stage-encrypted-nand-image (page plain-words key-words sha-otp-base key-otp-base)
  (let ((pt-pa #x10008000)
        (ct-pa #x10008400)
        (nbytes (* (length plain-words) 4))
        (sha-blks (truncate (* (length plain-words) 4) 64))
        (aes-blks (truncate (* (length plain-words) 4) 16))
        (off 0))
    (dolist (w plain-words)
      (mem2-write32-le (+ pt-pa off) w)
      (setq off (+ off 4)))
    ;; Compute raw HW SHA-1 digest and store in OTP slots sha-otp-base..+4.
    (sys.gc::hw-write32 #x30008 #x67452301)
    (sys.gc::hw-write32 #x3000C #xEFCDAB89)
    (sys.gc::hw-write32 #x30010 #x98BADCFE)
    (sys.gc::hw-write32 #x30014 #x10325476)
    (sys.gc::hw-write32 #x30018 #xC3D2E1F0)
    (sys.gc::hw-write32 #x30004 pt-pa)
    (sys.gc::hw-write32 #x30000 (logior #x80000000 (- sha-blks 1)))
    (dotimes (i 5)
      (starlet-set-otp-word (+ sha-otp-base i)
                            (sys.gc::hw-read32 (+ #x30008 (ash i 2)))))
    ;; Store AES-128 key in OTP slots key-otp-base..+3 and encrypt with IV=0.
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

;;; Shared MEM1 telemetry block (PA 00005000h, Broadway EA 80005000h):
;;;   +00h: boot0_seed     (B0070256h)   +20h: boot2_nand_irq (02h)
;;;   +04h: boot1_sha_ok   (1)           +24h: boot2_aes_irq  (04h)
;;;   +08h: boot1_nand_irq (02h)         +28h: boot2_sha_irq  (08h)
;;;   +0Ch: boot1_aes_irq  (04h)         +2Ch: boot2_marker   (B0072256h)
;;;   +10h: boot1_sha_irq  (08h)         +30h: rst_post       (FFFFFFFFh)
;;;   +14h: boot0_post     (00001000h)   +34h: ahbprot_pre    (00000000h)
;;;   +18h: boot1_marker   (B0071256h)   +38h: ahbprot_post   (FFFFFFFFh)
;;;   +1Ch: boot2_sha_ok   (1)           +3Ch: vec_irq_post   (EA000018h)
;;;   +40h..+50h: boot1 SHA-1 digest     +54h..+64h: boot2 SHA-1 digest
;;;
;;; Shared MEM1 IPC mailbox (PA 00004000h, Broadway EA 80004000h):
;;;   +00h: req_cmd    (Broadway -> Starlet: 494F5301h LE)
;;;   +04h: ipc_done   (Broadway IRQ handler sets 1 LE)
;;;   +08h: ipc_reply  (Starlet IRQ handler writes req_cmd ^ A5A50256h = ECEA5157h LE)
;;;   +0Ch: status_irq (Broadway IRQ handler saves HW_IPC_ARMMSG = ECEA5157h LE)
;;;   +10h: verify     (Broadway main writes BE 600D0256h pass / DEAD0256h fail)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Clear MEM1 telemetry and IPC mailbox.
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))

;; 1. Stage encrypted boot1 (512B) in NAND page 0 and encrypted boot2 (256B) in NAND page 1.
(let ((boot1-words
       '(
     #xE59FA140 #xE59FB140 #xE59FC140 #xE59F9140
     #xE59F8140 #xE59F7140 #xE59F1140 #xE5871018
     #xE3E00000 #xE58A0038 #xE3A0200E #xE3820102
     #xE58A01EC #xE59A11F0 #xE58C100C #xE2822001
     #xE3520012 #xBAFFFFF8 #xE3A00000 #xE58C0010
     #xE58C0010 #xE58C0010 #xE58C0010 #xE58B0008
     #xE3A01001 #xE58B100C #xE58B8010 #xE59F10F0
     #xE58B1000 #xE59A1038 #xE5871020 #xE3A01002
     #xE58A1038 #xE58C8004 #xE58C8008 #xE59F10D4
     #xE58C1000 #xE59A1038 #xE5871024 #xE3A01004
     #xE58A1038 #xE59F10C0 #xE5891008 #xE59F10BC
     #xE589100C #xE59F10B8 #xE5891010 #xE59F10B4
     #xE5891014 #xE59F10B0 #xE5891018 #xE5898004
     #xE59F10A8 #xE5891000 #xE59A1038 #xE5871028
     #xE3A01008 #xE58A1038 #xE3A02000 #xE3A04000
     #xE2895008 #xE2876054 #xE2820009 #xE3800102
     #xE58A01EC #xE59A11F0 #xE7953102 #xE5863000
     #xE2866004 #xE0211003 #xE1844001 #xE2822001
     #xE3520005 #xBAFFFFF3 #xE3540000 #x1A000002
     #xE3A01001 #xE587101C #xE12FFF18 #xE3A01000
     #xE587101C #xEAFFFFFE #x0D800000 #x0D010000
     #x0D020000 #x0D030000 #x13F00000 #x00005000
     #xB0071256 #xD0300100 #xD800000F #x67452301
     #xEFCDAB89 #x98BADCFE #x10325476 #xC3D2E1F0
     #xC0000003 #x00000000 #x00000000 #x00000000
     #x00000000 #x00000000 #x00000000 #x00000000
     #x00000000 #x00000000 #x00000000 #x00000000
     #x00000000 #x00000000 #x00000000 #x00000000
     #x00000000 #x00000000 #x00000000 #x00000000
     #x00000000 #x00000000 #x00000000 #x00000000
     #x00000000 #x00000000 #x00000000 #x00000000
     #x00000000 #x00000000 #x00000000 #x00000000))
      (boot2-words
       '(
     #xE59FA058 #xE59F7058 #xE59F1058 #xE587102C
     #xE59F4054 #xE5943000 #xE587303C #xE3A02010
     #xE58A200C #xE3A02101 #xE58A203C #xE321F053
     #xE59A2194 #xE3822020 #xE58A2194 #xE5872030
     #xE59A3064 #xE5873034 #xE3E02000 #xE58A2064
     #xE59A3064 #xE5873038 #xEE070F90 #xEAFFFFFD
     #x0D800000 #x00005000 #xB0072256 #xFFFF0018
     #x00000000 #x00000000 #x00000000 #x00000000
     #x00000000 #x00000000 #x00000000 #x00000000
     #x00000000 #x00000000 #x00000000 #x00000000
     #x00000000 #x00000000 #x00000000 #x00000000
     #x00000000 #x00000000 #x00000000 #x00000000
     #x00000000 #x00000000 #x00000000 #x00000000
     #x00000000 #x00000000 #x00000000 #x00000000
     #x00000000 #x00000000 #x00000000 #x00000000
     #x00000000 #x00000000 #x00000000 #x00000000)))
  (stage-encrypted-nand-image 0 boot1-words
                              '(#x00112233 #x44556677 #x8899AABB #xCCDDEEFF) 0 5)
  (stage-encrypted-nand-image 1 boot2-words
                              '(#x11223344 #x55667788 #x99AABBCC #xDDEEFF00) 9 14))

;; Scrub staging RAM, AES/SHA state, and IRQs so Boot0/Boot1 must decrypt & verify live.
(dotimes (i 256)
  (mem2-write32-le (+ #x10008000 (ash i 2)) 0)
  (mem2-write32-le (+ #x13F00000 (ash i 2)) 0))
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

;; 2. Install Boot0 ROM image at FFFF0000h (active while HW_BOOT0 bit 12 == 0).
(let ((boot0-words
       '(
     #xEA00000E #xEAFFFFFE #xEAFFFFFE #xEAFFFFFE
     #xEAFFFFFE #xEAFFFFFE #xEAFFFFFE #xEAFFFFFE
     #x00000000 #x00000000 #x00000000 #x00000000
     #x00000000 #x00000000 #x00000000 #x00000000
     #xE59FA148 #xE59FB148 #xE59FC148 #xE59F9148
     #xE59F8148 #xE59F7148 #xE59F1148 #xE5871000
     #xE3E00000 #xE58A0038 #xE3A02005 #xE3820102
     #xE58A01EC #xE59A11F0 #xE58C100C #xE2822001
     #xE3520009 #xBAFFFFF8 #xE3A00000 #xE58C0010
     #xE58C0010 #xE58C0010 #xE58C0010 #xE58B0008
     #xE58B000C #xE58B8010 #xE59F10FC #xE58B1000
     #xE59A1038 #xE5871008 #xE3A01002 #xE58A1038
     #xE58C8004 #xE58C8008 #xE59F10E0 #xE58C1000
     #xE59A1038 #xE587100C #xE3A01004 #xE58A1038
     #xE59F10CC #xE5891008 #xE59F10C8 #xE589100C
     #xE59F10C4 #xE5891010 #xE59F10C0 #xE5891014
     #xE59F10BC #xE5891018 #xE5898004 #xE59F10B4
     #xE5891000 #xE59A1038 #xE5871010 #xE3A01008
     #xE58A1038 #xE3A02000 #xE3A04000 #xE2895008
     #xE2876040 #xE3820102 #xE58A01EC #xE59A11F0
     #xE7953102 #xE5863000 #xE2866004 #xE0211003
     #xE1844001 #xE2822001 #xE3520005 #xBAFFFFF4
     #xE3540000 #x1A000006 #xE3A01001 #xE5871004
     #xE3A00A01 #xE5870014 #xE58A018C #xE12FFF18
     #xE12FFF18 #xE3A01000 #xE5871004 #xEAFFFFFE
     #x0D800000 #x0D010000 #x0D020000 #x0D030000
     #x0D400400 #x00005000 #xB0070256 #xD0300200
     #xD800001F #x67452301 #xEFCDAB89 #x98BADCFE
     #x10325476 #xC3D2E1F0 #xC0000007))
      (off 0))
  (dolist (w boot0-words)
    (starlet-boot0-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Starlet SRAM vector table (000h..01Ch) and straight-line IPC IRQ handler (080h..0B4h).
(starlet-sram-write32 #x000 #xEAFFFFFE) ; Reset -> B .
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UND   -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; SVC   -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; DABT  -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; rsvd  -> B .
(starlet-sram-write32 #x018 #xEA000018) ; IRQ   -> irq (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ   -> B .
(let ((irq-words
       '(
     #xE59FA028 #xE59A8000 #xE5981000 #xE59F2020
     #xE0211002 #xE5881008 #xE58A1008 #xE3A04015
     #xE58A400C #xE3A04101 #xE58A4038 #xE25EF004
     #x0D800000 #xA5A50256))
      (off #x080))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 4. Broadway external interrupt handler at physical 00000500h (real mode, MSR[DR]=0).
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG = reply (ECEA5157h)
    (lwz 12 #x00 10)                     ; HW_IPC_PPCMSG = mailbox PA (00004000h)
    (li 8 #x0C) (stwbrx 11 12 8)         ; status_irq = reply (LE)
    (li 9 1)
    (li 8 #x04) (stwbrx 9 12 8)          ; ipc_done = 1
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
    ;; Write IOS-style request command 494F5301h into MEM1[4000h] (LE) and send over IPC
    (lis 5 #x8000) (ori 5 5 #x4000)
    (lis 6 #x494F) (ori 6 6 #x5301)
    (li 8 #x00) (stwbrx 6 5 8)
    (lis 6 #x0000) (ori 6 6 #x4000)
    (stw 6 0 3)                          ; HW_IPC_PPCMSG = 00004000h
    (li 6 #x11) (stw 6 4 3)              ; HW_IPC_PPCCTRL = IY1|X1
    wait_ipc
    (li 8 #x04) (lwbrx 7 5 8)
    (cmpwi 7 0)
    (beq wait_ipc)
    ;; Reload base regs after 0x500 handler clobbered r8..r12
    (lis 5 #x8000) (ori 5 5 #x4000)
    (lis 14 #x8000) (ori 14 14 #x5000)
    ;; Verify Boot0 -> Boot1 -> Boot2 markers, SHA-1 ok flags, HW_BOOT0, vec18, HW_RESETS, HW_AHBPROT
    (li 8 #x00) (lwbrx 7 14 8)
    (lis 9 #xB007) (ori 9 9 #x0256) (cmpw 7 9) (bne fail)
    (li 8 #x04) (lwbrx 7 14 8) (cmpwi 7 1) (bne fail)
    (li 8 #x14) (lwbrx 7 14 8) (cmpwi 7 #x1000) (bne fail)
    (li 8 #x18) (lwbrx 7 14 8)
    (lis 9 #xB007) (ori 9 9 #x1256) (cmpw 7 9) (bne fail)
    (li 8 #x1C) (lwbrx 7 14 8) (cmpwi 7 1) (bne fail)
    (li 8 #x2C) (lwbrx 7 14 8)
    (lis 9 #xB007) (ori 9 9 #x2256) (cmpw 7 9) (bne fail)
    (li 8 #x30) (lwbrx 7 14 8) (cmpwi 7 -1) (bne fail)
    (li 8 #x34) (lwbrx 7 14 8) (cmpwi 7 0) (bne fail)
    (li 8 #x38) (lwbrx 7 14 8) (cmpwi 7 -1) (bne fail)
    (li 8 #x3C) (lwbrx 7 14 8)
    (lis 9 #xEA00) (ori 9 9 #x0018) (cmpw 7 9) (bne fail)
    ;; Verify boot1 digest word 0 & boot2 digest word 0 match Python-verified SHA-1
    (li 8 #x40) (lwbrx 7 14 8)
    (lis 9 #xB0B2) (ori 9 9 #x5083) (cmpw 7 9) (bne fail)
    (li 8 #x54) (lwbrx 7 14 8)
    (lis 9 #xE256) (ori 9 9 #x5FA9) (cmpw 7 9) (bne fail)
    ;; Verify Starlet IPC reply (both mailbox +08h and IRQ status +0Ch == ECEA5157h)
    (li 8 #x08) (lwbrx 7 5 8)
    (lis 9 #xECEA) (ori 9 9 #x5157) (cmpw 7 9) (bne fail)
    (li 8 #x0C) (lwbrx 7 5 8)
    (lis 9 #xECEA) (ori 9 9 #x5157) (cmpw 7 9) (bne fail)
    (lis 9 #x600D) (ori 9 9 #x0256)
    (stw 9 #x10 5)
    (b spin)
    fail
    (lis 9 #xDEAD) (ori 9 9 #x0256)
    (stw 9 #x10 5)
    spin
    (b spin))
  #x80010000))

;; 6. Start Broadway PC at 80010000h while held in reset with Boot0 ROM active at FFFF0000h.
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(let ((boot0-pre (sys.gc::hw-read32 #x18C))
      (boot0-act-pre (starlet-boot0-active-p))
      (boot0-w0 (arm-bus-read32 #xFFFF0000))
      (rst-pre (sys.gc::hw-read32 #x194))
      (held-pre (if (sys.gc::hw-ppc-in-reset-p) 1 0)))
  (starlet-step-dual 16 0)
  (let ((pc-held (sys.gc::ppu-pc sys.gc::*cpu*))
        (was-reset *starlet-ppc-was-reset*))
    ;; Run live dual-CPU execution: Boot0 -> Boot1 -> Boot2 -> Broadway IPC.
    (starlet-step-dual 16384 4)
    (format t "boot0-pre: reg ~8,'0X active ~D w0 ~8,'0X rst ~8,'0X held ~D pc ~8,'0X was-reset ~D~%"
            boot0-pre boot0-act-pre boot0-w0 rst-pre held-pre pc-held was-reset)
    (format t "stage0-boot0: seed ~8,'0X sha-ok ~D irq ~2,'0X/~2,'0X/~2,'0X boot0 ~8,'0X active ~D~%"
            (mem1-read32-le #x00005000)
            (mem1-read32-le #x00005004)
            (mem1-read32-le #x00005008)
            (mem1-read32-le #x0000500C)
            (mem1-read32-le #x00005010)
            (mem1-read32-le #x00005014)
            (starlet-boot0-active-p))
    (format t "stage1-boot1: marker ~8,'0X sha-ok ~D irq ~2,'0X/~2,'0X/~2,'0X~%"
            (mem1-read32-le #x00005018)
            (mem1-read32-le #x0000501C)
            (mem1-read32-le #x00005020)
            (mem1-read32-le #x00005024)
            (mem1-read32-le #x00005028))
    (format t "boot1-sha1: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
            (mem1-read32-le #x00005040)
            (mem1-read32-le #x00005044)
            (mem1-read32-le #x00005048)
            (mem1-read32-le #x0000504C)
            (mem1-read32-le #x00005050))
    (format t "boot2-sha1: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
            (mem1-read32-le #x00005054)
            (mem1-read32-le #x00005058)
            (mem1-read32-le #x0000505C)
            (mem1-read32-le #x00005060)
            (mem1-read32-le #x00005064))
    (format t "stage2-boot2: marker ~8,'0X vec18 ~8,'0X rst ~8,'0X ahb ~8,'0X->~8,'0X~%"
            (mem1-read32-le #x0000502C)
            (mem1-read32-le #x0000503C)
            (mem1-read32-le #x00005030)
            (mem1-read32-le #x00005034)
            (mem1-read32-le #x00005038))
    (format t "ipc: req ~8,'0X reply ~8,'0X irq ~8,'0X done ~D verify ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
            (mem1-read32-le #x00004000)
            (mem1-read32-le #x00004008)
            (mem1-read32-le #x0000400C)
            (mem1-read32-le #x00004004)
            (sys.gc::gc-read32 #x00004010)
            (sys.gc::hw-read32 #x038)
            (sys.gc::hw-read32 #x030))
    (format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
            *starlet-unmapped*
            sys.gc::*gc-unmapped*
            sys.gc::*io-unknown-count*)))
