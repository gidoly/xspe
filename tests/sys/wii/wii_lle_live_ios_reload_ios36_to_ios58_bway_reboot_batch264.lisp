;;;; wii_lle_live_ios_reload_ios36_to_ios58_bway_reboot_batch264.lisp - Wii LLE Batch 264:
;;;; Live Dual-CPU Starlet IOS Reload (IOS36 -> IOS58 in MEM2 13F00000h via NAND DMA +
;;;; HW AES-128-CBC + HW SHA-1 + SRAM IRQ Trampoline Update + BX into Decrypted IOS58)
;;;; + Dual-CPU IPC Verification Across the Live Kernel Handoff.
;;;;
;;;;   Phase 1 — IOS36 (MEM1[3140h] = 00240001h) + Broadway requests IOS_Reload(58):
;;;;     - Starlet boots IOS36 in SRAM (380h), writes ios36_boot = 1036B007h and
;;;;       MEM1[3140h] = 00240001h (IOS36 v1), releases Broadway via HW_RESETS BEFORE
;;;;       unlocking HW_AHBPROT (0 -> FFFFFFFFh), enables IPC IRQ, and enters WFI.
;;;;     - Broadway boots at 80010000h, verifies MEM1[3140h] == 00240001h (IOS36),
;;;;       sends Round 1 IOS_OPEN (cmd=1, tag="/dev/es" 45530001h) -> fd=3,
;;;;       then sends Round 2 IOS_IOCTL (cmd=6, fd=3, ioctl=08h, target_ios=58).
;;;;   Phase 2 — Live Starlet IOS36 -> IOS58 Reload in MEM2 (13F00000h):
;;;;     - IOS36 IRQ handler loads OTP title key (slots 24..27), DMAs 512B encrypted
;;;;       IOS58 ARMv5TE kernel image from NAND page 0 into scratch 00006300h,
;;;;       decrypts via HW AES-128-CBC (0D020000h) directly into MEM2[13F00000h],
;;;;       verifies HW SHA-1 (0D030000h) storing H0 into MEM1[4020h] and H0..H4 into
;;;;       MEM1[5040h..5050h], updates SRAM IRQ trampoline at 0D400084h to point to
;;;;       IOS58's IRQ handler at MEM2[13F00100h], stamps MEM1[3140h] = 003A0001h
;;;;       (IOS58 v1), sends IOS_RELOAD_ACK (10580264h) over HW_IPC_ARMMSG + Y1,
;;;;       and branches (BX) straight into freshly decrypted IOS58 at MEM2[13F00000h].
;;;;   Phase 3 — Live IOS58 Running in MEM2 Serving Broadway:
;;;;     - IOS58 writes ios58_boot = 1058B007h to MEM1[5004h], enables IPC IRQ,
;;;;       switches to SVC mode with IRQ unmasked (MSR CPSR_c, #0x53), enters WFI.
;;;;     - Broadway waits for IOS_RELOAD_ACK (10580264h) and ios58_boot (1058B007h),
;;;;       verifies 00240001h -> 003A0001h and SHA-1 H0, then sends Round 3
;;;;       IOS_IOCTL (cmd=6, fd=3, ioctl=0Bh ES_GetVersion) which is served live by
;;;;       IOS58's IRQ handler at MEM2[13F00100h] returning 003A0001h.
;;;;     - Broadway verifies ES_GetVersion == 003A0001h and stamps verify = 600D0264h.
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

(defun stage-encrypted-nand-arm-image (page plain-words key-words key-otp-base)
  (let ((pt-pa #x10008000)
        (ct-pa #x10008400)
        (nbytes (* (length plain-words) 4))
        (aes-blks (truncate (* (length plain-words) 4) 16))
        (off 0))
    ;; Stage little-endian ARMv5TE instruction bytes so HW AES decrypts executable LE code.
    (dolist (w plain-words)
      (mem2-write32-le (+ pt-pa off) w)
      (setq off (+ off 4)))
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

;;; Shared MEM1 layout (Broadway EA = PA | 80000000h):
;;;   00003140h: Wii OS global IOS version (LE: 00240001h IOS36 -> 003A0001h IOS58)
;;;   00004000h: IPC mailbox (Broadway/Starlet shared)
;;;     +00h: reply_ptr    (LE, #x500)      +24h: ios_pre      (BE, 00240001h)
;;;     +04h: ipc_done     (LE, #x500)      +28h: ios_post     (BE, 003A0001h)
;;;     +08h: round_count  (LE, #x500)      +2Ch: reload_ack   (BE, 10580264h)
;;;     +10h: verify       (BE, 600D0264h)  +30h: es_ver       (BE, 003A0001h)
;;;     +20h: sha1_h0      (LE, Starlet)
;;;   00005000h: Starlet telemetry block (LE)
;;;     +00h: ios36_boot      (1036B007h)   +20h: fd_open         (1)
;;;     +04h: ios58_boot      (1058B007h)   +24h: nand_irq        (40000002h)
;;;     +08h: rst_post        (FFFFFFFFh)   +28h: aes_irq         (40000004h)
;;;     +0Ch: ahbprot_pre     (00000000h)   +2Ch: sha_irq         (40000008h)
;;;     +10h: ahbprot_post    (FFFFFFFFh)   +30h: tramp_target    (13F00100h)
;;;     +14h: open_count      (1)           +34h: target_ios      (58)
;;;     +18h: reload_count    (1)           +40h..+50h: sha1_h0..h4
;;;     +1Ch: ios58_serve_cnt (1)
;;;   00006000h: Round 1 IOS_OPEN  "/dev/es" (tag 45530001h, LE)
;;;   00006040h: Round 2 IOS_IOCTL fd=3, ioctl=08h IOS_Reload(58) (LE)
;;;   00006080h: Round 3 IOS_IOCTL fd=3, ioctl=0Bh ES_GetVersion (LE)
;;;   00006140h: in_ptr  (target_ios = 58, LE)
;;;   00006200h: out_ptr (ES_GetVersion = 003A0001h, LE)
;;;   00006300h: Starlet NAND DMA scratch buffer (512B ciphertext)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear OS global, mailbox, telemetry, IPC buffers, and MEM2 IOS58 destination.
(sys.gc::gc-write32 #x00003140 0)
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 24)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 256)
  (sys.gc::gc-write32 (+ #x00006000 (ash i 2)) 0))
(dotimes (i 128)
  (mem2-write32-le (+ #x13F00000 (ash i 2)) 0))

;; 1. Stage AES-128-CBC encrypted 512-byte IOS58 ARMv5TE kernel in NAND page 0.
;;    Entry @ 13F00000h (offset 000h): writes ios58_boot = 1058B007h, enables IPC IRQ,
;;      switches to SVC mode with IRQ unmasked (MSR CPSR_c, #0x53), enters WFI loop.
;;    IRQ   @ 13F00100h (offset 100h): handles cmd=6, fd=3, ioctl=0Bh (ES_GetVersion),
;;      writes 003A0001h to out_ptr, result=0, ios58_serve_cnt++, replies via Y1.
;;    Python-verified raw SHA-1: 5FBA0224 3D8FAEEF 49FEE8D8 86DECD05 CACE02E9
(let ((ios58-words
       '(#xE59FA024 #xE59F7024 #xE59F1024 #xE5871004 #xE3A02010 #xE58A200C #xE3A02101 #xE58A203C
         #xE321F053 #xEE070F90 #xEAFFFFFD #x0D800000 #x00005000 #x1058B007 #x00000000 #x00000000
         #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
         #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
         #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
         #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
         #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
         #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
         #xE59FA06C #xE59F706C #xE59A8000 #xE5981000 #xE3510006 #x1A00000E #xE5982008 #xE3520003
         #x1A00000B #xE598200C #xE352000B #x1A000008 #xE5986018 #xE59F1040 #xE5861000 #xE3A02000
         #xE5882004 #xE597201C #xE2822001 #xE587201C #xEA000001 #xE3E02000 #xE5882004 #xE58A8008
         #xE3A04015 #xE58A400C #xE3A04101 #xE58A4038 #xE25EF004 #x0D800000 #x00005000 #x003A0001
         #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
         #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
         #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
         #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000)))
  (stage-encrypted-nand-arm-image
   0 ios58-words '(#x10203040 #x50607080 #x90A0B0C0 #xD0E0F002) 24))

;; Scrub staging RAM and AES/SHA state so Starlet must load OTP key, DMA NAND, decrypt & hash live.
(dotimes (i 128)
  (sys.gc::gc-write32 (+ #x10008000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x10008400 (ash i 2)) 0))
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

;; 2. Install Starlet SRAM vector table (000h..01Ch) and indirect IRQ trampoline (080h..084h).
(starlet-sram-write32 #x000 #xEA0000DE) ; Reset -> IOS36 main (380h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UND   -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; SVC   -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; DABT  -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; rsvd  -> B .
(starlet-sram-write32 #x018 #xEA000018) ; IRQ   -> trampoline (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ   -> B .
(starlet-sram-write32 #x080 #xE51FF004) ; LDR PC, [PC, #-4]
(starlet-sram-write32 #x084 #x0D400100) ; initially IOS36 IRQ handler @ SRAM 100h

;; 3. Install IOS36 IRQ handler @ SRAM 100h..378h.
(let ((irq-words
       '(#xE59FA218 #xE59F7218 #xE59A8000 #xE5981000 #xE3510001 #x0A000002 #xE3510006 #x0A00000D
         #xEA000076 #xE598200C #xE59F31F8 #xE1520003 #x1A000072 #xE3A02003 #xE5882008 #xE5882004
         #xE3A02001 #xE5872020 #xE5972014 #xE2822001 #xE5872014 #xEA00006B #xE5972020 #xE3520001
         #x1A000066 #xE5982008 #xE3520003 #x1A000063 #xE598200C #xE3520008 #x1A000060 #xE5984010
         #xE5940000 #xE5870034 #xE350003A #x1A00005B #xE3A0200E #xE58A2038 #xE58A2030 #xE59FB188
         #xE3A02018 #xE3821102 #xE58A11EC #xE59A11F0 #xE58B100C #xE2822001 #xE352001C #xBAFFFFF8
         #xE3A01000 #xE58B1010 #xE58B1010 #xE58B1010 #xE58B1010 #xE59F9154 #xE59F5154 #xE5891008
         #xE589100C #xE5895010 #xE59F1148 #xE5891000 #xE59A1038 #xE5871024 #xE3A01002 #xE58A1038
         #xE58A1030 #xE59F4130 #xE58B5004 #xE58B4008 #xE59F1128 #xE58B1000 #xE59A1038 #xE5871028
         #xE3A01004 #xE58A1038 #xE58A1030 #xE59FC110 #xE59F1110 #xE58C1008 #xE59F110C #xE58C100C
         #xE59F1108 #xE58C1010 #xE59F1104 #xE58C1014 #xE59F1100 #xE58C1018 #xE58C4004 #xE59F10F8
         #xE58C1000 #xE59A1038 #xE587102C #xE3A01008 #xE58A1038 #xE58A1030 #xE59F90E0 #xE59C1008
         #xE5891000 #xE59F30D8 #xE1510003 #x1A00001B #xE5871040 #xE59C100C #xE5871044 #xE59C1010
         #xE5871048 #xE59C1014 #xE587104C #xE59C1018 #xE5871050 #xE59F90AC #xE59F10AC #xE5891000
         #xE5871030 #xE59F90A4 #xE59F10A4 #xE5891000 #xE3A02000 #xE5882004 #xE5972018 #xE2822001
         #xE5872018 #xE59F108C #xE58A1008 #xE3A05015 #xE58A500C #xE3A05101 #xE58A5038 #xE12FFF14
         #xE3E02000 #xE5882004 #xE58A8008 #xE3A04015 #xE58A400C #xE3A04101 #xE58A4038 #xE25EF004
         #x0D800000 #x00005000 #x45530001 #x0D020000 #x0D010000 #x00006300 #xD0300200 #x13F00000
         #xD800001F #x0D030000 #x67452301 #xEFCDAB89 #x98BADCFE #x10325476 #xC3D2E1F0 #xC0000007
         #x00004020 #x5FBA0224 #x0D400084 #x13F00100 #x00003140 #x003A0001 #x10580264))
      (off #x100))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 4. Install IOS36 main @ SRAM 380h..3F0h:
;;    Write ios36_boot (1036B007h) & MEM1[3140h] = 00240001h (IOS36 v1), enable IPC IRQ,
;;    unmask CPSR (0x53), release Broadway via HW_RESETS BEFORE unlocking HW_AHBPROT, WFI.
(let ((main-words
       '(#xE59FA058 #xE59F7058 #xE59F1058 #xE5871000 #xE59F9054 #xE59F1054 #xE5891000 #xE3A02010
         #xE58A200C #xE3A02101 #xE58A203C #xE321F053 #xE59A2194 #xE3822020 #xE58A2194 #xE5872008
         #xE59A3064 #xE587300C #xE3E02000 #xE58A2064 #xE59A3064 #xE5873010 #xEE070F90 #xEAFFFFFD
         #x0D800000 #x00005000 #x1036B007 #x00003140 #x00240001))
      (off #x380))
  (dolist (w main-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 5. Broadway real-mode external interrupt handler @ 00000500h (MSR[DR]=0, PA 00004000h).
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (reply_ptr or IOS_RELOAD_ACK)
    (lis 12 #x0000) (ori 12 12 #x4000)   ; physical PA 00004000h (MSR[DR]=0)
    (li 8 #x00) (stwbrx 11 12 8)         ; mailbox.reply_ptr = HW_IPC_ARMMSG (LE)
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

;; 6. Broadway main at physical 00010000h (EA 80010000h).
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

    ;; Verify initial IOS36 version in MEM1[3140h] == 00240001h
    (lis 5 #x8000) (ori 5 5 #x4000)
    (lis 18 #x8000) (ori 18 18 #x3140)
    (li 8 #x00) (lwbrx 7 18 8)
    (stw 7 #x24 5)                       ; mailbox.ios_pre (BE)
    (lis 9 #x0024) (ori 9 9 #x0001) (cmpw 7 9) (bne fail)

    ;; === Round 1: IOS_OPEN (cmd=1, tag="/dev/es" 45530001h) @ 00006000h ===
    (lis 15 #x8000) (ori 15 15 #x6000)
    (li 6 1) (li 8 #x00) (stwbrx 6 15 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
    (li 6 0) (li 8 #x08) (stwbrx 6 15 8)
    (lis 6 #x4553) (ori 6 6 #x0001)
    (li 8 #x0C) (stwbrx 6 15 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
    (lis 6 #x0000) (ori 6 6 #x6000)
    (stw 6 0 3)
    (li 6 #x11) (stw 6 4 3)
    wait_r1
    (li 8 #x04) (lwbrx 7 5 8)
    (cmpwi 7 0) (beq wait_r1)
    (lis 3 #xCD00)
    (lis 5 #x8000) (ori 5 5 #x4000)
    (lis 15 #x8000) (ori 15 15 #x6000)
    (li 8 #x00) (lwbrx 7 5 8)
    (lis 9 #x0000) (ori 9 9 #x6000) (cmpw 7 9) (bne fail)
    (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 3) (bne fail)
    (li 8 #x08) (lwbrx 7 15 8) (cmpwi 7 3) (bne fail)

    ;; === Round 2: IOS_IOCTL (cmd=6, fd=3, ioctl=08h, target_ios=58) @ 00006040h ===
    (lis 16 #x8000) (ori 16 16 #x6040)
    (lis 17 #x8000) (ori 17 17 #x6140)
    (li 6 58) (li 8 #x00) (stwbrx 6 17 8)
    (li 6 6) (li 8 #x00) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
    (li 6 3) (li 8 #x08) (stwbrx 6 16 8)
    (li 6 8) (li 8 #x0C) (stwbrx 6 16 8)
    (lis 6 #x0000) (ori 6 6 #x6140) (li 8 #x10) (stwbrx 6 16 8)
    (li 6 4) (li 8 #x14) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x18) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x1C) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
    (lis 6 #x0000) (ori 6 6 #x6040)
    (stw 6 0 3)
    (li 6 #x11) (stw 6 4 3)
    wait_r2
    (li 8 #x04) (lwbrx 7 5 8)
    (cmpwi 7 0) (beq wait_r2)
    (lis 14 #x8000) (ori 14 14 #x5000)
    wait_ios58
    (li 8 #x04) (lwbrx 7 14 8)
    (cmpwi 7 0) (beq wait_ios58)
    ;; Reload base regs after 0x500 handler clobbered r8..r12
    (lis 3 #xCD00)
    (lis 5 #x8000) (ori 5 5 #x4000)
    (lis 14 #x8000) (ori 14 14 #x5000)
    (lis 16 #x8000) (ori 16 16 #x6040)
    (lis 18 #x8000) (ori 18 18 #x3140)
    ;; Verify IOS_RELOAD_ACK (10580264h), result==0, IOS58 global, ios58_boot, SHA-1 H0
    (li 8 #x00) (lwbrx 7 5 8)
    (stw 7 #x2C 5)                       ; mailbox.reload_ack (BE)
    (lis 9 #x1058) (ori 9 9 #x0264) (cmpw 7 9) (bne fail)
    (li 8 #x04) (lwbrx 7 16 8) (cmpwi 7 0) (bne fail)
    (li 8 #x00) (lwbrx 7 18 8)
    (stw 7 #x28 5)                       ; mailbox.ios_post (BE)
    (lis 9 #x003A) (ori 9 9 #x0001) (cmpw 7 9) (bne fail)
    (li 8 #x04) (lwbrx 7 14 8)
    (lis 9 #x1058) (ori 9 9 #xB007) (cmpw 7 9) (bne fail)
    (li 8 #x20) (lwbrx 7 5 8)
    (lis 9 #x5FBA) (ori 9 9 #x0224) (cmpw 7 9) (bne fail)

    ;; === Round 3: IOS_IOCTL (cmd=6, fd=3, ioctl=0Bh ES_GetVersion) served by live IOS58 ===
    (lis 16 #x8000) (ori 16 16 #x6080)
    (li 6 6) (li 8 #x00) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
    (li 6 3) (li 8 #x08) (stwbrx 6 16 8)
    (li 6 11) (li 8 #x0C) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x10) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x14) (stwbrx 6 16 8)
    (lis 6 #x0000) (ori 6 6 #x6200) (li 8 #x18) (stwbrx 6 16 8)
    (li 6 4) (li 8 #x1C) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
    (lis 6 #x0000) (ori 6 6 #x6080)
    (stw 6 0 3)
    (li 6 #x11) (stw 6 4 3)
    wait_r3
    (li 8 #x04) (lwbrx 7 5 8)
    (cmpwi 7 0) (beq wait_r3)
    (lis 5 #x8000) (ori 5 5 #x4000)
    (lis 16 #x8000) (ori 16 16 #x6080)
    (lis 17 #x8000) (ori 17 17 #x6200)
    ;; Verify Round 3 reply_ptr, result==0, and ES_GetVersion == 003A0001h
    (li 8 #x00) (lwbrx 7 5 8)
    (lis 9 #x0000) (ori 9 9 #x6080) (cmpw 7 9) (bne fail)
    (li 8 #x04) (lwbrx 7 16 8) (cmpwi 7 0) (bne fail)
    (li 8 #x00) (lwbrx 7 17 8)
    (stw 7 #x30 5)                       ; mailbox.es_ver (BE)
    (lis 9 #x003A) (ori 9 9 #x0001) (cmpw 7 9) (bne fail)

    ;; Stamp pass verify = 600D0264h (BE) into MEM1[4010h]
    (lis 9 #x600D) (ori 9 9 #x0264)
    (stw 9 #x10 5)
    (b spin)
    fail
    (lis 9 #xDEAD) (ori 9 9 #x0264)
    (stw 9 #x10 5)
    spin
    (b spin))
  #x80010000))

;; 7. Run live dual-CPU execution.
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 32768 4)

(format t "ios36-boot: marker ~8,'0X ios ~8,'0X rst ~8,'0X ahb ~8,'0X->~8,'0X~%"
        (mem1-read32-le #x00005000)
        (sys.gc::gc-read32 #x00004024)
        (mem1-read32-le #x00005008)
        (mem1-read32-le #x0000500C)
        (mem1-read32-le #x00005010))
(format t "round1-open: cmd ~D tag ~8,'0X fd ~D result ~D~%"
        (mem1-read32-le #x00006000)
        (mem1-read32-le #x0000600C)
        (mem1-read32-le #x00006008)
        (mem1-read32-le #x00006004))
(format t "round2-reload: cmd ~D fd ~D ioctl ~2,'0X target ~D result ~D ack ~8,'0X irq ~8,'0X/~8,'0X/~8,'0X~%"
        (mem1-read32-le #x00006040)
        (mem1-read32-le #x00006048)
        (mem1-read32-le #x0000604C)
        (mem1-read32-le #x00005034)
        (mem1-read32-le #x00006044)
        (sys.gc::gc-read32 #x0000402C)
        (mem1-read32-le #x00005024)
        (mem1-read32-le #x00005028)
        (mem1-read32-le #x0000502C))
(format t "ios58-handoff: ios ~8,'0X->~8,'0X boot ~8,'0X tramp ~8,'0X~%"
        (sys.gc::gc-read32 #x00004024)
        (sys.gc::gc-read32 #x00004028)
        (mem1-read32-le #x00005004)
        (mem1-read32-le #x00005030))
(format t "ios58-sha1: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X mbox ~8,'0X~%"
        (mem1-read32-le #x00005040)
        (mem1-read32-le #x00005044)
        (mem1-read32-le #x00005048)
        (mem1-read32-le #x0000504C)
        (mem1-read32-le #x00005050)
        (mem1-read32-le #x00004020))
(format t "round3-esver: cmd ~D fd ~D ioctl ~2,'0X ver ~8,'0X result ~D reply ~8,'0X~%"
        (mem1-read32-le #x00006080)
        (mem1-read32-le #x00006088)
        (mem1-read32-le #x0000608C)
        (sys.gc::gc-read32 #x00004030)
        (mem1-read32-le #x00006084)
        (mem1-read32-le #x00004000))
(format t "ipc-summary: rounds ~D open ~D reload ~D serve ~D verify ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
        (mem1-read32-le #x00004008)
        (mem1-read32-le #x00005014)
        (mem1-read32-le #x00005018)
        (mem1-read32-le #x0000501C)
        (sys.gc::gc-read32 #x00004010)
        (sys.gc::hw-read32 #x038)
        (sys.gc::hw-read32 #x030))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
